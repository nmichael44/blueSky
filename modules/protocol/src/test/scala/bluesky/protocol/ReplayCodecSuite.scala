package bluesky.protocol

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityId, PlayerId, ResourceKind, Tick, TileCoord, UnitKindId, UnitOrder }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import java.io.{ ByteArrayOutputStream, DataOutputStream }
import munit.ScalaCheckSuite
import org.scalacheck.{ Arbitrary, Gen }
import org.scalacheck.Prop.forAll

final class ReplayCodecSuite extends ScalaCheckSuite:
  private inline val MaxGenTurns = 8
  private inline val MaxGenCmdsPerTurn = 4
  private inline val MaxGenIds = 4
  private inline val UnsupportedVersion = 99
  private inline val ExtraTrailingByte = 7

  private val genFixed: Gen[Fixed] = Arbitrary.arbitrary[Long].map(Fixed.fromRaw)
  private val genVec2: Gen[Vec2] =
    for
      x <- genFixed
      y <- genFixed
    yield Vec2(x, y)

  private val genUnitOrder: Gen[UnitOrder] =
    Gen.oneOf(
      Gen.const(UnitOrder.Stop),
      genVec2.map(UnitOrder.MoveTo(_)),
      Arbitrary.arbitrary[Int].map(id => UnitOrder.Attack(EntityId(id))),
      genVec2.map(UnitOrder.AttackMove(_)),
      Arbitrary.arbitrary[Int].map(id => UnitOrder.Gather(EntityId(id))),
      for
        kind <- Arbitrary.arbitrary[Int]
        x <- Arbitrary.arbitrary[Int]
        y <- Arbitrary.arbitrary[Int]
      yield UnitOrder.Build(UnitKindId(kind), TileCoord(x, y)),
      Gen.const(UnitOrder.HoldPosition),
      for
        target <- genVec2
        ret <- Gen.option(genVec2)
      yield UnitOrder.Patrol(target, ret),
      Arbitrary.arbitrary[Int].map(id => UnitOrder.Construct(EntityId(id))),
    )

  private val genCommandPayload: Gen[CommandPayload] =
    Gen.oneOf(
      for
        kind <- Arbitrary.arbitrary[Int]
        pos <- genVec2
      yield CommandPayload.SpawnUnit(UnitKindId(kind), pos),
      for
        kind <- Gen.oneOf(ResourceKind.Minerals, ResourceKind.Gas)
        pos <- genVec2
        amount <- Arbitrary.arbitrary[Int]
      yield CommandPayload.SpawnResourceNode(kind, pos, amount),
      for
        n <- Gen.chooseNum(0, MaxGenIds)
        ids <- Gen.listOfN(n, Arbitrary.arbitrary[Int].map(EntityId(_))).map(_.toVector)
        order <- genUnitOrder
        queued <- Arbitrary.arbitrary[Boolean]
      yield CommandPayload.IssueOrder(ids, order, queued),
      for
        n <- Gen.chooseNum(0, MaxGenIds)
        ids <- Gen.listOfN(n, Arbitrary.arbitrary[Int].map(EntityId(_))).map(_.toVector)
      yield CommandPayload.StopUnits(ids),
      for
        bId <- Arbitrary.arbitrary[Int]
        uKind <- Arbitrary.arbitrary[Int]
      yield CommandPayload.TrainUnit(EntityId(bId), UnitKindId(uKind)),
      for
        wId <- Arbitrary.arbitrary[Int]
        bKind <- Arbitrary.arbitrary[Int]
        x <- Arbitrary.arbitrary[Int]
        y <- Arbitrary.arbitrary[Int]
        queued <- Arbitrary.arbitrary[Boolean]
      yield CommandPayload.PlaceBuilding(EntityId(wId), UnitKindId(bKind), TileCoord(x, y), queued),
      for
        target <- Arbitrary.arbitrary[Int]
        amount <- genFixed
      yield CommandPayload.DebugDealDamage(EntityId(target), amount),
      for
        bId <- Arbitrary.arbitrary[Int]
        slot <- Arbitrary.arbitrary[Int]
      yield CommandPayload.CancelProduction(EntityId(bId), slot),
      Arbitrary.arbitrary[Int].map(id => CommandPayload.CancelConstruction(EntityId(id))),
      Arbitrary.arbitrary[Int].map(id => CommandPayload.ReturnCargo(Vector(EntityId(id)))),
      Arbitrary.arbitrary[Int].map(id => CommandPayload.HaltConstruction(Vector(EntityId(id)))),
    )

  private val genReplayFile: Gen[ReplayFile] =
    for
      scenarioLen <- Gen.chooseNum(1, 24)
      scenarioChars <- Gen.listOfN(scenarioLen, Gen.alphaNumChar)
      seed <- Arbitrary.arbitrary[Long]
      rulesHash <- Arbitrary.arbitrary[Long]
      totalTicks <- Gen.chooseNum(0L, 100_000L)
      finalHash <- Gen.option(Arbitrary.arbitrary[Long])
      turnCount <- Gen.chooseNum(0, MaxGenTurns)
      tickNums <- Gen.listOfN(turnCount, Gen.chooseNum(0L, 100_000L)).map(_.distinct)
      turnEntries <- Gen.sequence[List[(Tick, Vector[PlayerCommand])], (Tick, Vector[PlayerCommand])](
        tickNums.map: t =>
          for
            cmdCount <- Gen.chooseNum(1, MaxGenCmdsPerTurn)
            cmds <- Gen.listOfN(
              cmdCount,
              for
                pid <- Gen.chooseNum(1, 8)
                payload <- genCommandPayload
              yield PlayerCommand(Tick(t), PlayerId(pid), payload),
            )
          yield (Tick(t), cmds.toVector),
      )
    yield ReplayFile(
      formatVersion = ReplayCodec.FormatVersion,
      scenarioId = scenarioChars.mkString,
      seed = seed,
      rulesHash = rulesHash,
      totalTicks = totalTicks,
      finalStateHash = finalHash,
      commandsByTick = turnEntries.toMap,
    )

  property("ReplayFile round-trips bit-identically through ReplayCodec"):
    forAll(genReplayFile): replay =>
      val encoded: Array[Byte] = ReplayCodec.encode(replay)
      val decoded: Either[CodecError, ReplayFile] = ReplayCodec.decode(encoded)
      assertEquals(decoded, Right(replay))

  test("ReplayCodec produces byte-identical output regardless of turn Map order and strips empty turns"):
    val cmdA: PlayerCommand = PlayerCommand(Tick(2L), PlayerId(1), CommandPayload.StopUnits(Vector(EntityId(1))))
    val cmdB: PlayerCommand = PlayerCommand(Tick(9L), PlayerId(2), CommandPayload.StopUnits(Vector(EntityId(2))))
    val replay1: ReplayFile = ReplayFile(
      formatVersion = ReplayCodec.FormatVersion,
      scenarioId = "skirmish-80x56",
      seed = 42L,
      rulesHash = 12345L,
      totalTicks = 20L,
      finalStateHash = Some(999L),
      commandsByTick = Map(Tick(9L) -> Vector(cmdB), Tick(2L) -> Vector(cmdA), Tick(5L) -> Vector.empty),
    )
    val replay2: ReplayFile = replay1.copy(
      commandsByTick = Map(Tick(2L) -> Vector(cmdA), Tick(9L) -> Vector(cmdB)),
    )

    val bytes1: Array[Byte] = ReplayCodec.encode(replay1)
    val bytes2: Array[Byte] = ReplayCodec.encode(replay2)
    assert(bytes1.sameElements(bytes2))
    assertEquals(ReplayCodec.decode(bytes1), Right(replay2))

  test("ReplayCodec rejects empty, bad magic, unsupported version, trailing bytes, and truncated payloads"):
    assertEquals(ReplayCodec.decode(Array.emptyByteArray), Left(CodecError.EmptyFrame))
    assertEquals(ReplayCodec.decode(Array[Byte](1, 2, 3, 4)), Left(CodecError.InvalidMagic))

    val sample: ReplayFile = ReplayFile(
      formatVersion = ReplayCodec.FormatVersion,
      scenarioId = "skirmish-80x56",
      seed = 1L,
      rulesHash = 2L,
      totalTicks = 10L,
      finalStateHash = Some(3L),
      commandsByTick = Map(
        Tick(1L) -> Vector(
          PlayerCommand(
            Tick(1L),
            PlayerId(1),
            CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.HoldPosition, queued = false),
          ),
        ),
      ),
    )
    val validBytes: Array[Byte] = ReplayCodec.encode(sample)

    // Truncated at every prefix returns UnexpectedEof without throwing
    var len: Int = 1
    while len < validBytes.length do
      val slice: Array[Byte] = java.util.Arrays.copyOf(validBytes, len).nn
      val err = ReplayCodec.decode(slice)
      assert(err.left.exists(_.tag == CodecError.UnexpectedEofTag), s"Expected UnexpectedEof at len=$len, got $err")
      len += 1

    // Trailing byte rejected
    assertEquals(
      ReplayCodec.decode(validBytes :+ ExtraTrailingByte.toByte),
      Left(CodecError.TrailingBytes(1)),
    )

    // Unsupported version rejected
    val badVer: Array[Byte] = ReplayCodec.encode(sample.copy(formatVersion = UnsupportedVersion))
    assertEquals(
      ReplayCodec.decode(badVer),
      Left(CodecError.UnsupportedFormatVersion(UnsupportedVersion, ReplayCodec.FormatVersion)),
    )

    // Oversized turn count rejected without over-allocation
    val baos: ByteArrayOutputStream = ByteArrayOutputStream()
    val out: DataOutputStream = DataOutputStream(baos)
    out.writeBytes("BSRP")
    out.writeInt(ReplayCodec.FormatVersion)
    out.writeInt(0)
    out.writeLong(0L)
    out.writeLong(0L)
    out.writeLong(0L)
    out.writeByte(0)
    out.writeInt(ReplayCodec.MaxReplayTurns + 1)
    out.flush()
    assertEquals(
      ReplayCodec.decode(baos.toByteArray.nn),
      Left(CodecError.CollectionTooLarge(ReplayCodec.MaxReplayTurns + 1, ReplayCodec.MaxReplayTurns)),
    )

end ReplayCodecSuite
