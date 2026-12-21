package bluesky.protocol

import bluesky.core.model.Tick
import bluesky.core.sim.PlayerCommand
import java.io.DataOutputStream

/** Self-contained persistent match replay serialized as `.bsrep` binary files. */
final case class ReplayFile(
  formatVersion: Int,
  scenarioId: String,
  seed: Long,
  rulesHash: Long,
  totalTicks: Long,
  finalStateHash: Option[Long],
  commandsByTick: Map[Tick, Vector[PlayerCommand]],
):
  def commandCount: Int = commandsByTick.valuesIterator.map(_.size).sum
  def nonEmptyTurnCount: Int = commandsByTick.size
end ReplayFile

/** Pure, deterministic big-endian binary codec for BlueSky `.bsrep` replay files.
  *
  * Layout:
  *   - `[4 bytes]` ASCII magic `"BSRP"`
  *   - `[4 bytes]` `formatVersion` (currently `1`)
  *   - `[String]`  `scenarioId`
  *   - `[8 bytes]` `seed`
  *   - `[8 bytes]` `rulesHash`
  *   - `[8 bytes]` `totalTicks`
  *   - `[Option[Long]]` `finalStateHash`
  *   - `[Int]`     number of non-empty turns (written in strict ascending `Tick` order)
  *   - For each turn: `[8 bytes tick][Vector[PlayerCommand]]`
  */
object ReplayCodec:
  inline val FileExtension = ".bsrep"
  inline val FormatVersion = 1
  inline val MaxReplayBytes = 64 * 1024 * 1024
  inline val MaxReplayTurns = 1_000_000

  private inline val MagicByte0 = 'B'.toInt
  private inline val MagicByte1 = 'S'.toInt
  private inline val MagicByte2 = 'R'.toInt
  private inline val MagicByte3 = 'P'.toInt
  private inline val MinTurnBytes = 12 // 8-byte tick + 4-byte vector size

  private val LeftInvalidMagic: Either[CodecError, Nothing] = Left(CodecError.InvalidMagic)

  /** Encodes a `ReplayFile` deterministically into `.bsrep` binary bytes. */
  def encode(replay: ReplayFile): Array[Byte] =
    BinaryCodec.writePayload: out =>
      writeReplay(out, replay)
  end encode

  /** Decodes a `.bsrep` binary payload with strict bounds checking and zero exceptions. */
  def decode(bytes: Array[Byte]): Either[CodecError, ReplayFile] =
    if bytes.isEmpty then Left(CodecError.EmptyFrame)
    else if bytes.length > MaxReplayBytes then Left(CodecError.FrameTooLarge(bytes.length, MaxReplayBytes))
    else
      val reader: BinaryCodec.ByteReader = BinaryCodec.ByteReader(bytes, 0, bytes.length)
      val result: Either[CodecError, ReplayFile] = readReplay(reader)
      if result.isRight && reader.remaining > 0 then Left(CodecError.TrailingBytes(reader.remaining))
      else result
  end decode

  private def writeReplay(out: DataOutputStream, replay: ReplayFile): Unit =
    out.writeByte(MagicByte0)
    out.writeByte(MagicByte1)
    out.writeByte(MagicByte2)
    out.writeByte(MagicByte3)
    out.writeInt(replay.formatVersion)
    BinaryCodec.writeString(out, replay.scenarioId)
    out.writeLong(replay.seed)
    out.writeLong(replay.rulesHash)
    out.writeLong(replay.totalTicks)
    replay.finalStateHash match
      case None =>
        out.writeByte(BinaryCodec.NoneTag)
      case Some(hash) =>
        out.writeByte(BinaryCodec.SomeTag)
        out.writeLong(hash)

    val sortedTurns: Vector[(Tick, Vector[PlayerCommand])] =
      replay.commandsByTick.iterator
        .filter((_, cmds) => cmds.nonEmpty)
        .toVector
        .sortBy((tick, _) => tick.value)

    out.writeInt(sortedTurns.size)
    sortedTurns.foreach: (tick, cmds) =>
      out.writeLong(tick.value)
      BinaryCodec.writeVector(out, cmds)(BinaryCodec.writePlayerCommand)
  end writeReplay

  private def readReplay(in: BinaryCodec.ByteReader): Either[CodecError, ReplayFile] =
    for
      _ <- readMagic(in)
      version <- readFormatVersion(in)
      scenarioId <- in.readString("ReplayFile.scenarioId")
      seed <- in.readLong("ReplayFile.seed")
      rulesHash <- in.readLong("ReplayFile.rulesHash")
      totalTicks <- readNonNegativeLong(in, "ReplayFile.totalTicks")
      finalStateHash <- in.readOptionLong("ReplayFile.finalStateHash")
      turns <- readTurns(in)
    yield ReplayFile(
      formatVersion = version,
      scenarioId = scenarioId,
      seed = seed,
      rulesHash = rulesHash,
      totalTicks = totalTicks,
      finalStateHash = finalStateHash,
      commandsByTick = turns,
    )
  end readReplay

  private def readMagic(in: BinaryCodec.ByteReader): Either[CodecError, Unit] =
    for
      b0 <- in.readUnsignedByte("ReplayFile.magic[0]")
      b1 <- in.readUnsignedByte("ReplayFile.magic[1]")
      b2 <- in.readUnsignedByte("ReplayFile.magic[2]")
      b3 <- in.readUnsignedByte("ReplayFile.magic[3]")
      _ <-
        if b0 == MagicByte0 && b1 == MagicByte1 && b2 == MagicByte2 && b3 == MagicByte3 then Right(())
        else LeftInvalidMagic
    yield ()
  end readMagic

  private def readFormatVersion(in: BinaryCodec.ByteReader): Either[CodecError, Int] =
    in.readInt("ReplayFile.formatVersion").flatMap: found =>
      if found == FormatVersion then Right(found)
      else Left(CodecError.UnsupportedFormatVersion(found, FormatVersion))
  end readFormatVersion

  private def readNonNegativeLong(in: BinaryCodec.ByteReader, context: String): Either[CodecError, Long] =
    in.readLong(context).flatMap: value =>
      if value < 0L then Left(CodecError.NegativeLength(value.toInt))
      else Right(value)
  end readNonNegativeLong

  private def readTurns(in: BinaryCodec.ByteReader): Either[CodecError, Map[Tick, Vector[PlayerCommand]]] =
    in.readInt("ReplayFile.turns").flatMap: count =>
      if count < 0 then Left(CodecError.NegativeLength(count))
      else if count > MaxReplayTurns then Left(CodecError.CollectionTooLarge(count, MaxReplayTurns))
      else if count == 0 then Right(Map.empty)
      else if count.toLong * MinTurnBytes.toLong > in.remaining.toLong then
        Left(CodecError.UnexpectedEof("ReplayFile.turns"))
      else
        val builder = Map.newBuilder[Tick, Vector[PlayerCommand]]
        var i: Int = 0
        var error: Option[CodecError] = None
        while i < count && error.isEmpty do
          val entry: Either[CodecError, (Tick, Vector[PlayerCommand])] =
            for
              rawTick <- readNonNegativeLong(in, "ReplayFile.turn.tick")
              cmds <- in.readVector("ReplayFile.turn.commands", BinaryCodec.MinCommandBytes)(
                BinaryCodec.readPlayerCommand,
              )
            yield (Tick(rawTick), cmds)
          entry match
            case Right((tick, cmds)) =>
              if cmds.nonEmpty then builder += (tick -> cmds)
            case Left(err) =>
              error = Some(err)
          i += 1
        error match
          case Some(err) => Left(err)
          case None      => Right(builder.result())
  end readTurns

end ReplayCodec
