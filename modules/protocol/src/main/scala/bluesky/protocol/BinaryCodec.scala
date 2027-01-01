package bluesky.protocol

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityId, PlayerId, ResourceKind, Tick, TileCoord, UnitKindId, UnitOrder }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import java.io.{ ByteArrayOutputStream, DataOutputStream }
import java.nio.charset.StandardCharsets
import scala.annotation.switch

/** Structured failure returned when decoding a malformed or unsupported wire frame. */
enum CodecError(val tag: Int, val message: String):
  case EmptyFrame extends CodecError(CodecError.EmptyFrameTag, "Frame payload is empty")
  case FrameTooLarge(size: Int, maxAllowed: Int)
      extends CodecError(CodecError.FrameTooLargeTag, s"Frame size $size exceeds maximum allowed $maxAllowed bytes")
  case NegativeLength(length: Int)
      extends CodecError(CodecError.NegativeLengthTag, s"Negative length prefix: $length")
  case FrameLengthMismatch(expected: Int, actual: Int)
      extends CodecError(
        CodecError.FrameLengthMismatchTag,
        s"Frame length header $expected does not match payload size $actual",
      )
  case CollectionTooLarge(size: Int, maxAllowed: Int)
      extends CodecError(CodecError.CollectionTooLargeTag, s"Collection size $size exceeds maximum allowed $maxAllowed")
  case UnknownTag(context: String, unknownTag: Int)
      extends CodecError(CodecError.UnknownTagTag, s"Unknown $context tag: $unknownTag")
  case UnexpectedEof(context: String)
      extends CodecError(CodecError.UnexpectedEofTag, s"Unexpected end of input while reading $context")
  case TrailingBytes(remaining: Int)
      extends CodecError(CodecError.TrailingBytesTag, s"Unexpected $remaining trailing bytes in frame")
  case InvalidMagic
      extends CodecError(CodecError.InvalidMagicTag, "Invalid replay file header magic (expected 'BSRP')")
  case UnsupportedFormatVersion(found: Int, expected: Int)
      extends CodecError(
        CodecError.UnsupportedFormatVersionTag,
        s"Unsupported replay format version $found (expected $expected)",
      )
end CodecError

object CodecError:
  inline val EmptyFrameTag = 0
  inline val FrameTooLargeTag = 1
  inline val NegativeLengthTag = 2
  inline val FrameLengthMismatchTag = 3
  inline val CollectionTooLargeTag = 4
  inline val UnknownTagTag = 5
  inline val UnexpectedEofTag = 6
  inline val TrailingBytesTag = 7
  inline val InvalidMagicTag = 8
  inline val UnsupportedFormatVersionTag = 9
end CodecError

/** Pure, deterministic, length-prefixed big-endian binary codec for BlueSky wire messages.
  *
  * Frame layout: `[4-byte big-endian payload length][1-byte message tag][payload bytes]`.
  * Uses `@switch` dispatch over integer enum tags for O(1) JVM `tableswitch` encoding/decoding,
  * and decodes via a bounds-checked `ByteReader` cursor with zero `try/catch` and zero frame copies.
  */
object BinaryCodec:
  inline val FrameHeaderBytes = 4
  inline val MaxFrameBytes = 1024 * 1024
  inline val MaxCollectionSize = 65536
  inline val MaxStringBytes = 4096

  private inline val Zero = 0
  private inline val Step = 1
  private inline val ByteSize = 1
  private inline val IntBytes = 4
  private inline val LongBytes = 8
  private inline val MinSlotBytes = 9
  private[protocol] inline val MinCommandBytes = 13
  private inline val HashEntryBytes = 12
  private[protocol] inline val NoneTag = 0
  private[protocol] inline val SomeTag = 1
  private inline val InitialBufferBytes = 128
  private inline val ByteMask = 0xff
  private inline val UnsignedIntMask = 0xffffffffL
  private inline val Shift32 = 32
  private inline val Shift24 = 24
  private inline val Shift16 = 16
  private inline val Shift8 = 8
  private inline val Idx0 = 0
  private inline val Idx1 = 1
  private inline val Idx2 = 2
  private inline val Idx3 = 3

  private val RightEmptyVector: Either[CodecError, Vector[Nothing]] = Right(Vector.empty)
  private val RightNone: Either[CodecError, Option[Long]] = Right(None)
  private val RightNoneVec2: Either[CodecError, Option[Vec2]] = Right(None)
  private val RightTrue: Either[CodecError, Boolean] = Right(true)
  private val RightFalse: Either[CodecError, Boolean] = Right(false)
  private val RightEmptyString: Either[CodecError, String] = Right("")
  private val RightSetReadyTrue: Either[CodecError, ClientMessage] = Right(ClientMessage.SetReady(true))
  private val RightSetReadyFalse: Either[CodecError, ClientMessage] = Right(ClientMessage.SetReady(false))
  private val RightUnitOrderStop: Either[CodecError, UnitOrder] = Right(UnitOrder.Stop)
  private val RightUnitOrderHoldPosition: Either[CodecError, UnitOrder] = Right(UnitOrder.HoldPosition)
  private val RightMinerals: Either[CodecError, ResourceKind] = Right(ResourceKind.Minerals)
  private val RightGas: Either[CodecError, ResourceKind] = Right(ResourceKind.Gas)
  private val RightClientClosed: Either[CodecError, DisconnectReason] = Right(DisconnectReason.ClientClosed)
  private val RightTurnTimeout: Either[CodecError, DisconnectReason] = Right(DisconnectReason.TurnTimeout)
  private val RightProtocolError: Either[CodecError, DisconnectReason] = Right(DisconnectReason.ProtocolError)
  private val RightRoomClosed: Either[CodecError, DisconnectReason] = Right(DisconnectReason.RoomClosed)
  private val LeftEmptyFrame: Either[CodecError, Nothing] = Left(CodecError.EmptyFrame)
  private val LeftFrameHeaderEof: Either[CodecError, Nothing] = Left(CodecError.UnexpectedEof("frame header"))

  /** Encodes a `ClientMessage` as payload bytes (without the 4-byte length prefix). */
  def encodeClientPayload(message: ClientMessage): Array[Byte] =
    writePayload(writeClientMessage(_, message))
  end encodeClientPayload

  /** Encodes a `ServerMessage` as payload bytes (without the 4-byte length prefix). */
  def encodeServerPayload(message: ServerMessage): Array[Byte] =
    writePayload(writeServerMessage(_, message))
  end encodeServerPayload

  /** Encodes a `ClientMessage` as a complete length-prefixed wire frame in a single pass. */
  def encodeClientFrame(message: ClientMessage): Array[Byte] =
    writeFrame(writeClientMessage(_, message))
  end encodeClientFrame

  /** Encodes a `ServerMessage` as a complete length-prefixed wire frame in a single pass. */
  def encodeServerFrame(message: ServerMessage): Array[Byte] =
    writeFrame(writeServerMessage(_, message))
  end encodeServerFrame

  /** Decodes a `ClientMessage` from raw payload bytes (without the 4-byte length prefix). */
  def decodeClientPayload(payload: Array[Byte]): Either[CodecError, ClientMessage] =
    readPayload(payload, readClientMessage)
  end decodeClientPayload

  /** Decodes a `ServerMessage` from raw payload bytes (without the 4-byte length prefix). */
  def decodeServerPayload(payload: Array[Byte]): Either[CodecError, ServerMessage] =
    readPayload(payload, readServerMessage)
  end decodeServerPayload

  /** Decodes a `ClientMessage` from a complete length-prefixed wire frame with zero payload copy. */
  def decodeClientFrame(frame: Array[Byte]): Either[CodecError, ClientMessage] =
    readFrame(frame, readClientMessage)
  end decodeClientFrame

  /** Decodes a `ServerMessage` from a complete length-prefixed wire frame with zero payload copy. */
  def decodeServerFrame(frame: Array[Byte]): Either[CodecError, ServerMessage] =
    readFrame(frame, readServerMessage)
  end decodeServerFrame

  /** Decodes and validates a 4-byte big-endian frame length header before allocating a payload buffer. */
  def decodeFrameHeader(header: Array[Byte]): Either[CodecError, Int] =
    if header.length < FrameHeaderBytes then LeftFrameHeaderEof
    else if header.length > FrameHeaderBytes then Left(CodecError.TrailingBytes(header.length - FrameHeaderBytes))
    else validateFrameLength(readBigEndianInt(header, Zero))
  end decodeFrameHeader

  /** Validates a 4-byte big-endian frame length prefix before allocating a payload buffer. */
  def validateFrameLength(length: Int): Either[CodecError, Int] =
    if length < Zero then Left(CodecError.NegativeLength(length))
    else if length == Zero then LeftEmptyFrame
    else if length > MaxFrameBytes then Left(CodecError.FrameTooLarge(length, MaxFrameBytes))
    else Right(length)
  end validateFrameLength

  private[protocol] def writePayload(write: DataOutputStream => Unit): Array[Byte] =
    val baos: ByteArrayOutputStream = ByteArrayOutputStream(InitialBufferBytes)
    val out: DataOutputStream = DataOutputStream(baos)
    write(out)
    out.flush()
    baos.toByteArray.nn
  end writePayload

  private def writeFrame(write: DataOutputStream => Unit): Array[Byte] =
    val baos: ByteArrayOutputStream = ByteArrayOutputStream(InitialBufferBytes)
    val out: DataOutputStream = DataOutputStream(baos)
    out.writeInt(Zero)
    write(out)
    out.flush()
    val bytes: Array[Byte] = baos.toByteArray.nn
    writeBigEndianInt(bytes, Zero, bytes.length - FrameHeaderBytes)
    bytes
  end writeFrame

  private def readBigEndianInt(bytes: Array[Byte], offset: Int): Int = ((bytes(offset + Idx0) & ByteMask) << Shift24) |
    ((bytes(offset + Idx1) & ByteMask) << Shift16) |
    ((bytes(offset + Idx2) & ByteMask) << Shift8) |
    (bytes(offset + Idx3) & ByteMask)
  end readBigEndianInt

  private def writeBigEndianInt(bytes: Array[Byte], offset: Int, value: Int): Unit =
    bytes(offset + Idx0) = ((value >>> Shift24) & ByteMask).toByte
    bytes(offset + Idx1) = ((value >>> Shift16) & ByteMask).toByte
    bytes(offset + Idx2) = ((value >>> Shift8) & ByteMask).toByte
    bytes(offset + Idx3) = (value & ByteMask).toByte
  end writeBigEndianInt

  private def readFrame[A](
    frame: Array[Byte],
    read: ByteReader => Either[CodecError, A],
  ): Either[CodecError, A] =
    if frame.length < FrameHeaderBytes then LeftFrameHeaderEof
    else
      val declaredLength: Int = readBigEndianInt(frame, Zero)
      validateFrameLength(declaredLength).flatMap: validLength =>
        val actualLength: Int = frame.length - FrameHeaderBytes
        if actualLength != validLength then Left(CodecError.FrameLengthMismatch(validLength, actualLength))
        else readSlice(frame, FrameHeaderBytes, frame.length, read)
  end readFrame

  private def readPayload[A](
    payload: Array[Byte],
    read: ByteReader => Either[CodecError, A],
  ): Either[CodecError, A] =
    validateFrameLength(payload.length).flatMap(_ => readSlice(payload, Zero, payload.length, read))
  end readPayload

  private def readSlice[A](
    bytes: Array[Byte],
    start: Int,
    end: Int,
    read: ByteReader => Either[CodecError, A],
  ): Either[CodecError, A] =
    val reader: ByteReader = ByteReader(bytes, start, end)
    val result: Either[CodecError, A] = read(reader)
    if result.isRight && reader.remaining > Zero then Left(CodecError.TrailingBytes(reader.remaining))
    else result
  end readSlice

  /** Bounds-checked, exception-free cursor over a slice of an `Array[Byte]`. */
  private[protocol] final class ByteReader(bytes: Array[Byte], private var pos: Int, end: Int):
    def remaining: Int = end - pos

    def readUnsignedByte(context: String): Either[CodecError, Int] =
      if remaining < ByteSize then Left(CodecError.UnexpectedEof(context))
      else
        val value: Int = bytes(pos) & ByteMask
        pos += ByteSize
        Right(value)
    end readUnsignedByte

    def readBoolean(context: String): Either[CodecError, Boolean] =
      if remaining < ByteSize then Left(CodecError.UnexpectedEof(context))
      else
        val value: Byte = bytes(pos)
        pos += ByteSize
        if value != Zero then RightTrue else RightFalse
    end readBoolean

    def readInt(context: String): Either[CodecError, Int] =
      if remaining < IntBytes then Left(CodecError.UnexpectedEof(context))
      else
        val value: Int = readBigEndianInt(bytes, pos)
        pos += IntBytes
        Right(value)
    end readInt

    def readLong(context: String): Either[CodecError, Long] =
      if remaining < LongBytes then Left(CodecError.UnexpectedEof(context))
      else
        val hi: Long = readBigEndianInt(bytes, pos).toLong
        val lo: Long = readBigEndianInt(bytes, pos + IntBytes).toLong & UnsignedIntMask
        pos += LongBytes
        Right((hi << Shift32) | lo)
    end readLong

    def readString(context: String): Either[CodecError, String] =
      readInt(context).flatMap: len =>
        if len < Zero then Left(CodecError.NegativeLength(len))
        else if len > MaxStringBytes then Left(CodecError.CollectionTooLarge(len, MaxStringBytes))
        else if len > remaining then Left(CodecError.UnexpectedEof(context))
        else if len == Zero then RightEmptyString
        else
          val value: String = String(bytes, pos, len, StandardCharsets.UTF_8)
          pos += len
          Right(value)
    end readString

    def readOptionLong(context: String): Either[CodecError, Option[Long]] =
      readUnsignedByte(context).flatMap: tag =>
        (tag: @switch) match
          case NoneTag => RightNone
          case SomeTag => readLong(context).map(Some(_))
          case other   => Left(CodecError.UnknownTag("Option[Long]", other))
    end readOptionLong

    def readVec2(context: String): Either[CodecError, Vec2] =
      for
        x <- readLong(context)
        y <- readLong(context)
      yield Vec2(Fixed.fromRaw(x), Fixed.fromRaw(y))
    end readVec2

    def readTileCoord(context: String): Either[CodecError, TileCoord] =
      for
        x <- readInt(context)
        y <- readInt(context)
      yield TileCoord(x, y)
    end readTileCoord

    def readVector[A](
      context: String,
      minElemBytes: Int,
    )(
      readElem: ByteReader => Either[CodecError, A],
    ): Either[CodecError, Vector[A]] =
      readInt(context).flatMap: size =>
        if size < Zero then Left(CodecError.NegativeLength(size))
        else if size > MaxCollectionSize then Left(CodecError.CollectionTooLarge(size, MaxCollectionSize))
        else if size == Zero then RightEmptyVector
        else if size.toLong * minElemBytes.toLong > remaining.toLong then Left(CodecError.UnexpectedEof(context))
        else
          val builder = Vector.newBuilder[A]
          builder.sizeHint(size)
          var i: Int = Zero
          var error: Option[CodecError] = None
          while i < size && error.isEmpty do
            readElem(this) match
              case Right(value) => builder += value
              case Left(err)    => error = Some(err)
            i += Step
          error match
            case Some(err) => Left(err)
            case None      => Right(builder.result())
    end readVector

  end ByteReader

  private def writeClientMessage(out: DataOutputStream, message: ClientMessage): Unit =
    out.writeByte(message.tag)
    (message.tag: @switch) match
      case ClientMessage.HelloTag =>
        val m: ClientMessage.Hello = message.asInstanceOf[ClientMessage.Hello]
        out.writeInt(m.protocolVersion)
        writeString(out, m.playerName)
        out.writeLong(m.rulesHash)

      case ClientMessage.CreateRoomTag =>
        val m: ClientMessage.CreateRoom = message.asInstanceOf[ClientMessage.CreateRoom]
        writeString(out, m.scenarioId)
        out.writeInt(m.maxPlayers)

      case ClientMessage.JoinRoomTag =>
        val m: ClientMessage.JoinRoom = message.asInstanceOf[ClientMessage.JoinRoom]
        writeString(out, m.roomCode.value)

      case ClientMessage.SetReadyTag =>
        val m: ClientMessage.SetReady = message.asInstanceOf[ClientMessage.SetReady]
        out.writeBoolean(m.ready)

      case ClientMessage.SubmitTurnTag =>
        val m: ClientMessage.SubmitTurn = message.asInstanceOf[ClientMessage.SubmitTurn]
        out.writeLong(m.tick.value)
        writeVector(out, m.commands)(writePlayerCommand)
        m.stateHash match
          case None       => out.writeByte(NoneTag)
          case Some(hash) =>
            out.writeByte(SomeTag)
            out.writeLong(hash)

      case ClientMessage.PingTag =>
        val m: ClientMessage.Ping = message.asInstanceOf[ClientMessage.Ping]
        out.writeLong(m.nonce)

      case other =>
        throw IllegalStateException(s"Unhandled ClientMessage tag: $other")
  end writeClientMessage

  private def readClientMessage(in: ByteReader): Either[CodecError, ClientMessage] =
    in.readUnsignedByte("ClientMessage tag").flatMap: tag =>
      (tag: @switch) match
        case ClientMessage.HelloTag      => readHello(in)
        case ClientMessage.CreateRoomTag => readCreateRoom(in)
        case ClientMessage.JoinRoomTag   => readJoinRoom(in)
        case ClientMessage.SetReadyTag   => readSetReady(in)
        case ClientMessage.SubmitTurnTag => readSubmitTurn(in)
        case ClientMessage.PingTag       => readPing(in)
        case other                       => Left(CodecError.UnknownTag("ClientMessage", other))
  end readClientMessage

  private def readHello(in: ByteReader): Either[CodecError, ClientMessage] =
    for
      version <- in.readInt("Hello.protocolVersion")
      playerName <- in.readString("Hello.playerName")
      rulesHash <- in.readLong("Hello.rulesHash")
    yield ClientMessage.Hello(version, playerName, rulesHash)
  end readHello

  private def readCreateRoom(in: ByteReader): Either[CodecError, ClientMessage] =
    for
      scenarioId <- in.readString("CreateRoom.scenarioId")
      maxPlayers <- in.readInt("CreateRoom.maxPlayers")
    yield ClientMessage.CreateRoom(scenarioId, maxPlayers)
  end readCreateRoom

  private def readJoinRoom(in: ByteReader): Either[CodecError, ClientMessage] =
    in.readString("JoinRoom.roomCode").map(raw => ClientMessage.JoinRoom(RoomCode(raw)))
  end readJoinRoom

  private def readSetReady(in: ByteReader): Either[CodecError, ClientMessage] =
    in.readBoolean("SetReady.ready") match
      case Right(ready) => if ready then RightSetReadyTrue else RightSetReadyFalse
      case Left(err)    => Left(err)
  end readSetReady

  private def readSubmitTurn(in: ByteReader): Either[CodecError, ClientMessage] =
    for
      rawTick <- in.readLong("SubmitTurn.tick")
      commands <- in.readVector("SubmitTurn.commands", MinCommandBytes)(readPlayerCommand)
      stateHash <- in.readOptionLong("SubmitTurn.stateHash")
    yield ClientMessage.SubmitTurn(Tick(rawTick), commands, stateHash)
  end readSubmitTurn

  private def readPing(in: ByteReader): Either[CodecError, ClientMessage] =
    in.readLong("Ping.nonce").map(ClientMessage.Ping(_))
  end readPing

  private def writeServerMessage(out: DataOutputStream, message: ServerMessage): Unit =
    out.writeByte(message.tag)
    (message.tag: @switch) match
      case ServerMessage.WelcomeTag =>
        val m: ServerMessage.Welcome = message.asInstanceOf[ServerMessage.Welcome]
        out.writeInt(m.protocolVersion)

      case ServerMessage.RoomCreatedTag =>
        val m: ServerMessage.RoomCreated = message.asInstanceOf[ServerMessage.RoomCreated]
        writeString(out, m.roomCode.value)
        out.writeInt(m.assignedPlayerId.value)

      case ServerMessage.RoomUpdatedTag =>
        val m: ServerMessage.RoomUpdated = message.asInstanceOf[ServerMessage.RoomUpdated]
        writeString(out, m.roomCode.value)
        writeString(out, m.scenarioId)
        out.writeInt(m.maxPlayers)
        writeVector(out, m.slots): (o, slot) =>
          o.writeInt(slot.playerId.value)
          writeString(o, slot.playerName)
          o.writeBoolean(slot.ready)

      case ServerMessage.MatchStartTag =>
        val m: ServerMessage.MatchStart = message.asInstanceOf[ServerMessage.MatchStart]
        writeString(out, m.roomCode.value)
        writeString(out, m.scenarioId)
        out.writeLong(m.seed)
        out.writeLong(m.rulesHash)
        out.writeInt(m.assignedPlayerId.value)
        writeVector(out, m.playerIds)((o, pid) => o.writeInt(pid.value))
        out.writeInt(m.inputDelayTicks)
        out.writeInt(m.hashIntervalTicks)

      case ServerMessage.TurnBundleTag =>
        val m: ServerMessage.TurnBundle = message.asInstanceOf[ServerMessage.TurnBundle]
        out.writeLong(m.tick.value)
        writeVector(out, m.commands)(writePlayerCommand)

      case ServerMessage.DesyncDetectedTag =>
        val m: ServerMessage.DesyncDetected = message.asInstanceOf[ServerMessage.DesyncDetected]
        out.writeLong(m.tick.value)
        writeVector(out, m.hashesByPlayer): (o, entry) =>
          o.writeInt(entry._1.value)
          o.writeLong(entry._2)

      case ServerMessage.PlayerDisconnectedTag =>
        val m: ServerMessage.PlayerDisconnected = message.asInstanceOf[ServerMessage.PlayerDisconnected]
        out.writeInt(m.playerId.value)
        out.writeByte(m.reason.tag)

      case ServerMessage.PongTag =>
        val m: ServerMessage.Pong = message.asInstanceOf[ServerMessage.Pong]
        out.writeLong(m.nonce)

      case ServerMessage.ProtocolErrorTag =>
        val m: ServerMessage.ProtocolError = message.asInstanceOf[ServerMessage.ProtocolError]
        out.writeInt(m.code)
        writeString(out, m.message)

      case other =>
        throw IllegalStateException(s"Unhandled ServerMessage tag: $other")
  end writeServerMessage

  private def readServerMessage(in: ByteReader): Either[CodecError, ServerMessage] =
    in.readUnsignedByte("ServerMessage tag").flatMap: tag =>
      (tag: @switch) match
        case ServerMessage.WelcomeTag            => readWelcome(in)
        case ServerMessage.RoomCreatedTag        => readRoomCreated(in)
        case ServerMessage.RoomUpdatedTag        => readRoomUpdated(in)
        case ServerMessage.MatchStartTag         => readMatchStart(in)
        case ServerMessage.TurnBundleTag         => readTurnBundle(in)
        case ServerMessage.DesyncDetectedTag     => readDesyncDetected(in)
        case ServerMessage.PlayerDisconnectedTag => readPlayerDisconnected(in)
        case ServerMessage.PongTag               => readPong(in)
        case ServerMessage.ProtocolErrorTag      => readProtocolError(in)
        case other                               => Left(CodecError.UnknownTag("ServerMessage", other))
  end readServerMessage

  private def readWelcome(in: ByteReader): Either[CodecError, ServerMessage] =
    in.readInt("Welcome.protocolVersion").map(ServerMessage.Welcome(_))
  end readWelcome

  private def readRoomCreated(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      roomCode <- in.readString("RoomCreated.roomCode")
      assignedId <- in.readInt("RoomCreated.assignedPlayerId")
    yield ServerMessage.RoomCreated(RoomCode(roomCode), PlayerId(assignedId))
  end readRoomCreated

  private def readRoomUpdated(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      roomCode <- in.readString("RoomUpdated.roomCode")
      scenarioId <- in.readString("RoomUpdated.scenarioId")
      maxPlayers <- in.readInt("RoomUpdated.maxPlayers")
      slots <- in.readVector("RoomUpdated.slots", MinSlotBytes)(readRoomSlot)
    yield ServerMessage.RoomUpdated(RoomCode(roomCode), scenarioId, maxPlayers, slots)
  end readRoomUpdated

  private def readMatchStart(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      roomCode <- in.readString("MatchStart.roomCode")
      scenarioId <- in.readString("MatchStart.scenarioId")
      seed <- in.readLong("MatchStart.seed")
      rulesHash <- in.readLong("MatchStart.rulesHash")
      assignedId <- in.readInt("MatchStart.assignedPlayerId")
      playerIds <- in.readVector("MatchStart.playerIds", IntBytes)(_.readInt("PlayerId").map(PlayerId(_)))
      inputDelayTicks <- in.readInt("MatchStart.inputDelayTicks")
      hashIntervalTicks <- in.readInt("MatchStart.hashIntervalTicks")
    yield ServerMessage.MatchStart(
      RoomCode(roomCode),
      scenarioId,
      seed,
      rulesHash,
      PlayerId(assignedId),
      playerIds,
      inputDelayTicks,
      hashIntervalTicks,
    )
  end readMatchStart

  private def readTurnBundle(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      rawTick <- in.readLong("TurnBundle.tick")
      commands <- in.readVector("TurnBundle.commands", MinCommandBytes)(readPlayerCommand)
    yield ServerMessage.TurnBundle(Tick(rawTick), commands)
  end readTurnBundle

  private def readDesyncDetected(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      rawTick <- in.readLong("DesyncDetected.tick")
      hashes <- in.readVector("DesyncDetected.hashesByPlayer", HashEntryBytes)(readHashEntry)
    yield ServerMessage.DesyncDetected(Tick(rawTick), hashes)
  end readDesyncDetected

  private def readPlayerDisconnected(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      rawPlayerId <- in.readInt("PlayerDisconnected.playerId")
      reason <- readDisconnectReason(in)
    yield ServerMessage.PlayerDisconnected(PlayerId(rawPlayerId), reason)
  end readPlayerDisconnected

  private def readPong(in: ByteReader): Either[CodecError, ServerMessage] =
    in.readLong("Pong.nonce").map(ServerMessage.Pong(_))
  end readPong

  private def readProtocolError(in: ByteReader): Either[CodecError, ServerMessage] =
    for
      code <- in.readInt("ProtocolError.code")
      message <- in.readString("ProtocolError.message")
    yield ServerMessage.ProtocolError(code, message)
  end readProtocolError

  private def readRoomSlot(in: ByteReader): Either[CodecError, RoomSlot] =
    for
      rawPlayerId <- in.readInt("RoomSlot.playerId")
      name <- in.readString("RoomSlot.playerName")
      ready <- in.readBoolean("RoomSlot.ready")
    yield RoomSlot(PlayerId(rawPlayerId), name, ready)
  end readRoomSlot

  private def readHashEntry(in: ByteReader): Either[CodecError, (PlayerId, Long)] =
    for
      rawPlayerId <- in.readInt("DesyncDetected.playerId")
      hash <- in.readLong("DesyncDetected.hash")
    yield (PlayerId(rawPlayerId), hash)
  end readHashEntry

  private[protocol] def writePlayerCommand(out: DataOutputStream, command: PlayerCommand): Unit =
    out.writeLong(command.tick.value)
    out.writeInt(command.playerId.value)
    writeCommandPayload(out, command.payload)
  end writePlayerCommand

  private[protocol] def readPlayerCommand(in: ByteReader): Either[CodecError, PlayerCommand] =
    for
      rawTick <- in.readLong("PlayerCommand.tick")
      rawPlayerId <- in.readInt("PlayerCommand.playerId")
      payload <- readCommandPayload(in)
    yield PlayerCommand(Tick(rawTick), PlayerId(rawPlayerId), payload)
  end readPlayerCommand

  private def writeCommandPayload(out: DataOutputStream, payload: CommandPayload): Unit =
    out.writeByte(payload.tag)
    (payload.tag: @switch) match
      case CommandPayload.SpawnUnitTag =>
        val p: CommandPayload.SpawnUnit = payload.asInstanceOf[CommandPayload.SpawnUnit]
        out.writeInt(p.kind.value)
        writeVec2(out, p.position)

      case CommandPayload.SpawnResourceNodeTag =>
        val p: CommandPayload.SpawnResourceNode = payload.asInstanceOf[CommandPayload.SpawnResourceNode]
        out.writeByte(p.kind.tag)
        writeVec2(out, p.position)
        out.writeInt(p.amount)

      case CommandPayload.IssueOrderTag =>
        val p: CommandPayload.IssueOrder = payload.asInstanceOf[CommandPayload.IssueOrder]
        writeVector(out, p.entityIds)((o, eid) => o.writeInt(eid.value))
        writeUnitOrder(out, p.order)
        out.writeBoolean(p.queued)

      case CommandPayload.StopUnitsTag =>
        val p: CommandPayload.StopUnits = payload.asInstanceOf[CommandPayload.StopUnits]
        writeVector(out, p.entityIds)((o, eid) => o.writeInt(eid.value))

      case CommandPayload.TrainUnitTag =>
        val p: CommandPayload.TrainUnit = payload.asInstanceOf[CommandPayload.TrainUnit]
        out.writeInt(p.buildingId.value)
        out.writeInt(p.unitKind.value)

      case CommandPayload.PlaceBuildingTag =>
        val p: CommandPayload.PlaceBuilding = payload.asInstanceOf[CommandPayload.PlaceBuilding]
        out.writeInt(p.workerId.value)
        out.writeInt(p.buildingKind.value)
        writeTileCoord(out, p.anchor)
        out.writeBoolean(p.queued)

      case CommandPayload.DebugDealDamageTag =>
        val p: CommandPayload.DebugDealDamage = payload.asInstanceOf[CommandPayload.DebugDealDamage]
        out.writeInt(p.target.value)
        out.writeLong(p.amount.raw)

      case CommandPayload.CancelProductionTag =>
        val p: CommandPayload.CancelProduction = payload.asInstanceOf[CommandPayload.CancelProduction]
        out.writeInt(p.buildingId.value)
        out.writeInt(p.queueIndex)

      case CommandPayload.CancelConstructionTag =>
        out.writeInt(payload.asInstanceOf[CommandPayload.CancelConstruction].buildingId.value)

      case CommandPayload.ReturnCargoTag =>
        val p: CommandPayload.ReturnCargo = payload.asInstanceOf[CommandPayload.ReturnCargo]
        writeVector(out, p.entityIds)((o, eid) => o.writeInt(eid.value))

      case CommandPayload.HaltConstructionTag =>
        val p: CommandPayload.HaltConstruction = payload.asInstanceOf[CommandPayload.HaltConstruction]
        writeVector(out, p.entityIds)((o, eid) => o.writeInt(eid.value))

      case other =>
        throw IllegalStateException(s"Unhandled CommandPayload tag: $other")
  end writeCommandPayload

  private def readCommandPayload(in: ByteReader): Either[CodecError, CommandPayload] =
    in.readUnsignedByte("CommandPayload tag").flatMap: tag =>
      (tag: @switch) match
        case CommandPayload.SpawnUnitTag          => readSpawnUnit(in)
        case CommandPayload.SpawnResourceNodeTag  => readSpawnResourceNode(in)
        case CommandPayload.IssueOrderTag         => readIssueOrder(in)
        case CommandPayload.StopUnitsTag          => readStopUnits(in)
        case CommandPayload.TrainUnitTag          => readTrainUnit(in)
        case CommandPayload.PlaceBuildingTag      => readPlaceBuilding(in)
        case CommandPayload.DebugDealDamageTag    => readDebugDealDamage(in)
        case CommandPayload.CancelProductionTag   => readCancelProduction(in)
        case CommandPayload.CancelConstructionTag => readCancelConstruction(in)
        case CommandPayload.ReturnCargoTag        => readReturnCargo(in)
        case CommandPayload.HaltConstructionTag   => readHaltConstruction(in)
        case other                                => Left(CodecError.UnknownTag("CommandPayload", other))
  end readCommandPayload

  private def readSpawnUnit(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      kind <- in.readInt("SpawnUnit.kind")
      pos <- in.readVec2("SpawnUnit.position")
    yield CommandPayload.SpawnUnit(UnitKindId(kind), pos)
  end readSpawnUnit

  private def readSpawnResourceNode(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      kind <- readResourceKind(in)
      pos <- in.readVec2("SpawnResourceNode.position")
      amount <- in.readInt("SpawnResourceNode.amount")
    yield CommandPayload.SpawnResourceNode(kind, pos, amount)
  end readSpawnResourceNode

  private def readIssueOrder(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      entityIds <- in.readVector("IssueOrder.entityIds", IntBytes)(_.readInt("EntityId").map(EntityId(_)))
      order <- readUnitOrder(in)
      queued <- in.readBoolean("IssueOrder.queued")
    yield CommandPayload.IssueOrder(entityIds, order, queued)
  end readIssueOrder

  private def readStopUnits(in: ByteReader): Either[CodecError, CommandPayload] =
    in.readVector("StopUnits.entityIds", IntBytes)(_.readInt("EntityId").map(EntityId(_)))
      .map(CommandPayload.StopUnits(_))
  end readStopUnits

  private def readTrainUnit(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      buildingId <- in.readInt("TrainUnit.buildingId")
      unitKind <- in.readInt("TrainUnit.unitKind")
    yield CommandPayload.TrainUnit(EntityId(buildingId), UnitKindId(unitKind))
  end readTrainUnit

  private def readPlaceBuilding(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      workerId <- in.readInt("PlaceBuilding.workerId")
      buildingKind <- in.readInt("PlaceBuilding.buildingKind")
      anchor <- in.readTileCoord("PlaceBuilding.anchor")
      queued <- in.readBoolean("PlaceBuilding.queued")
    yield CommandPayload.PlaceBuilding(EntityId(workerId), UnitKindId(buildingKind), anchor, queued)
  end readPlaceBuilding

  private def readDebugDealDamage(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      target <- in.readInt("DebugDealDamage.target")
      rawAmount <- in.readLong("DebugDealDamage.amount")
    yield CommandPayload.DebugDealDamage(EntityId(target), Fixed.fromRaw(rawAmount))
  end readDebugDealDamage

  private def readCancelProduction(in: ByteReader): Either[CodecError, CommandPayload] =
    for
      buildingId <- in.readInt("CancelProduction.buildingId")
      queueIndex <- in.readInt("CancelProduction.queueIndex")
    yield CommandPayload.CancelProduction(EntityId(buildingId), queueIndex)
  end readCancelProduction

  private def readCancelConstruction(in: ByteReader): Either[CodecError, CommandPayload] =
    in.readInt("CancelConstruction.buildingId").map(id => CommandPayload.CancelConstruction(EntityId(id)))
  end readCancelConstruction

  private def readReturnCargo(in: ByteReader): Either[CodecError, CommandPayload] =
    in.readVector("ReturnCargo.entityIds", IntBytes)(_.readInt("EntityId").map(EntityId(_)))
      .map(CommandPayload.ReturnCargo(_))
  end readReturnCargo

  private def readHaltConstruction(in: ByteReader): Either[CodecError, CommandPayload] =
    in.readVector("HaltConstruction.entityIds", IntBytes)(_.readInt("EntityId").map(EntityId(_)))
      .map(CommandPayload.HaltConstruction(_))
  end readHaltConstruction

  private def writeUnitOrder(out: DataOutputStream, order: UnitOrder): Unit =
    out.writeByte(order.tag)
    (order.tag: @switch) match
      case UnitOrder.StopTag   => ()
      case UnitOrder.MoveToTag =>
        writeVec2(out, order.asInstanceOf[UnitOrder.MoveTo].target)
      case UnitOrder.AttackTag =>
        out.writeInt(order.asInstanceOf[UnitOrder.Attack].targetId.value)
      case UnitOrder.AttackMoveTag =>
        writeVec2(out, order.asInstanceOf[UnitOrder.AttackMove].target)
      case UnitOrder.GatherTag =>
        out.writeInt(order.asInstanceOf[UnitOrder.Gather].resourceId.value)
      case UnitOrder.BuildTag =>
        val b: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
        out.writeInt(b.buildingKind.value)
        writeTileCoord(out, b.anchor)
      case UnitOrder.HoldPositionTag => ()
      case UnitOrder.PatrolTag       =>
        val p: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
        writeVec2(out, p.target)
        p.returnPoint match
          case None         => out.writeByte(NoneTag)
          case Some(origin) =>
            out.writeByte(SomeTag)
            writeVec2(out, origin)
      case UnitOrder.ConstructTag =>
        out.writeInt(order.asInstanceOf[UnitOrder.Construct].buildingId.value)
      case other =>
        throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
  end writeUnitOrder

  private def readUnitOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    in.readUnsignedByte("UnitOrder tag").flatMap: tag =>
      (tag: @switch) match
        case UnitOrder.StopTag         => RightUnitOrderStop
        case UnitOrder.MoveToTag       => readMoveToOrder(in)
        case UnitOrder.AttackTag       => readAttackOrder(in)
        case UnitOrder.AttackMoveTag   => readAttackMoveOrder(in)
        case UnitOrder.GatherTag       => readGatherOrder(in)
        case UnitOrder.BuildTag        => readBuildOrder(in)
        case UnitOrder.HoldPositionTag => RightUnitOrderHoldPosition
        case UnitOrder.PatrolTag       => readPatrolOrder(in)
        case UnitOrder.ConstructTag    => readConstructOrder(in)
        case other                     => Left(CodecError.UnknownTag("UnitOrder", other))
  end readUnitOrder

  private def readMoveToOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    in.readVec2("UnitOrder.MoveTo").map(UnitOrder.MoveTo(_))
  end readMoveToOrder

  private def readAttackOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    in.readInt("UnitOrder.Attack").map(id => UnitOrder.Attack(EntityId(id)))
  end readAttackOrder

  private def readAttackMoveOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    in.readVec2("UnitOrder.AttackMove").map(UnitOrder.AttackMove(_))
  end readAttackMoveOrder

  private def readGatherOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    in.readInt("UnitOrder.Gather").map(id => UnitOrder.Gather(EntityId(id)))
  end readGatherOrder

  private def readBuildOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    for
      buildingKind <- in.readInt("UnitOrder.Build.buildingKind")
      anchor <- in.readTileCoord("UnitOrder.Build.anchor")
    yield UnitOrder.Build(UnitKindId(buildingKind), anchor)
  end readBuildOrder

  private def readConstructOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    in.readInt("UnitOrder.Construct").map(id => UnitOrder.Construct(EntityId(id)))
  end readConstructOrder

  private def readPatrolOrder(in: ByteReader): Either[CodecError, UnitOrder] =
    for
      target <- in.readVec2("UnitOrder.Patrol.target")
      returnPoint <- readOptionVec2(in, "UnitOrder.Patrol.returnPoint")
    yield UnitOrder.Patrol(target, returnPoint)
  end readPatrolOrder

  private def readOptionVec2(in: ByteReader, context: String): Either[CodecError, Option[Vec2]] =
    in.readUnsignedByte(context).flatMap: tag =>
      (tag: @switch) match
        case NoneTag => RightNoneVec2
        case SomeTag => in.readVec2(context).map(Some(_))
        case other   => Left(CodecError.UnknownTag("Option[Vec2]", other))
  end readOptionVec2

  private def readResourceKind(in: ByteReader): Either[CodecError, ResourceKind] =
    in.readUnsignedByte("ResourceKind tag").flatMap: tag =>
      (tag: @switch) match
        case ResourceKind.MineralsTag => RightMinerals
        case ResourceKind.GasTag      => RightGas
        case other                    => Left(CodecError.UnknownTag("ResourceKind", other))
  end readResourceKind

  private def readDisconnectReason(in: ByteReader): Either[CodecError, DisconnectReason] =
    in.readUnsignedByte("DisconnectReason tag").flatMap: tag =>
      (tag: @switch) match
        case DisconnectReason.ClientClosedTag  => RightClientClosed
        case DisconnectReason.TurnTimeoutTag   => RightTurnTimeout
        case DisconnectReason.ProtocolErrorTag => RightProtocolError
        case DisconnectReason.RoomClosedTag    => RightRoomClosed
        case other                             => Left(CodecError.UnknownTag("DisconnectReason", other))
  end readDisconnectReason

  private def writeVec2(out: DataOutputStream, vec: Vec2): Unit =
    out.writeLong(vec.x.raw)
    out.writeLong(vec.y.raw)
  end writeVec2

  private def writeTileCoord(out: DataOutputStream, coord: TileCoord): Unit =
    out.writeInt(coord.x)
    out.writeInt(coord.y)
  end writeTileCoord

  private[protocol] def writeString(out: DataOutputStream, value: String): Unit =
    val bytes: Array[Byte] = value.getBytes(StandardCharsets.UTF_8).nn
    out.writeInt(bytes.length)
    out.write(bytes)
  end writeString

  private[protocol] def writeVector[A](
    out: DataOutputStream,
    items: Vector[A],
  )(write: (DataOutputStream, A) => Unit): Unit =
    out.writeInt(items.size)
    items.foreach(item => write(out, item))
  end writeVector

end BinaryCodec
