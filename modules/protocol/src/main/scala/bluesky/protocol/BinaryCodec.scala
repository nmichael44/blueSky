package bluesky.protocol

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityId, PlayerId, ResourceKind, Tick, TileCoord, UnitKindId, UnitOrder }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import java.io.{ ByteArrayInputStream, ByteArrayOutputStream, DataInputStream, DataOutputStream, EOFException }
import java.nio.charset.StandardCharsets
import scala.annotation.switch

/** Structured failure returned when decoding a malformed or unsupported wire frame. */
enum CodecError(val tag: Int, val message: String):
  case EmptyFrame extends CodecError(CodecError.TagEmptyFrame, "Frame payload is empty")
  case FrameTooLarge(size: Int, maxAllowed: Int)
      extends CodecError(CodecError.TagFrameTooLarge, s"Frame size $size exceeds maximum allowed $maxAllowed bytes")
  case NegativeLength(length: Int)
      extends CodecError(CodecError.TagNegativeLength, s"Negative length prefix: $length")
  case FrameLengthMismatch(expected: Int, actual: Int)
      extends CodecError(
        CodecError.TagFrameLengthMismatch,
        s"Frame length header $expected does not match payload size $actual",
      )
  case CollectionTooLarge(size: Int, maxAllowed: Int)
      extends CodecError(CodecError.TagCollectionTooLarge, s"Collection size $size exceeds maximum allowed $maxAllowed")
  case UnknownTag(context: String, unknownTag: Int)
      extends CodecError(CodecError.TagUnknownTag, s"Unknown $context tag: $unknownTag")
  case UnexpectedEof(context: String)
      extends CodecError(CodecError.TagUnexpectedEof, s"Unexpected end of input while reading $context")
  case TrailingBytes(remaining: Int)
      extends CodecError(CodecError.TagTrailingBytes, s"Unexpected $remaining trailing bytes in frame")
end CodecError

object CodecError:
  inline val TagEmptyFrame = 0
  inline val TagFrameTooLarge = 1
  inline val TagNegativeLength = 2
  inline val TagFrameLengthMismatch = 3
  inline val TagCollectionTooLarge = 4
  inline val TagUnknownTag = 5
  inline val TagUnexpectedEof = 6
  inline val TagTrailingBytes = 7
end CodecError

/** Pure, deterministic, length-prefixed big-endian binary codec for BlueSky wire messages.
  *
  * Frame layout: `[4-byte big-endian payload length][1-byte message tag][payload bytes]`.
  * Uses `@switch` dispatch over integer enum tags for O(1) JVM `tableswitch` encoding/decoding,
  * and enforces strict bounds on frame and collection sizes to prevent OOM on malformed inputs.
  */
object BinaryCodec:
  inline val FrameHeaderBytes = 4
  inline val MaxFrameBytes = 1024 * 1024
  inline val MaxCollectionSize = 65536
  inline val MaxStringBytes = 4096

  private inline val Zero = 0
  private inline val Step = 1
  private inline val TagNone = 0
  private inline val TagSome = 1
  private inline val InitialBufferBytes = 128
  private inline val ByteMask = 0xff
  private inline val Shift24 = 24
  private inline val Shift16 = 16
  private inline val Shift8 = 8
  private inline val Idx0 = 0
  private inline val Idx1 = 1
  private inline val Idx2 = 2
  private inline val Idx3 = 3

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

  /** Decodes a `ClientMessage` from a complete length-prefixed wire frame. */
  def decodeClientFrame(frame: Array[Byte]): Either[CodecError, ClientMessage] =
    unwrapFrame(frame).flatMap(decodeClientPayload)
  end decodeClientFrame

  /** Decodes a `ServerMessage` from a complete length-prefixed wire frame. */
  def decodeServerFrame(frame: Array[Byte]): Either[CodecError, ServerMessage] =
    unwrapFrame(frame).flatMap(decodeServerPayload)
  end decodeServerFrame

  /** Decodes and validates a 4-byte big-endian frame length header before allocating a payload buffer. */
  def decodeFrameHeader(header: Array[Byte]): Either[CodecError, Int] =
    if header.length < FrameHeaderBytes then Left(CodecError.UnexpectedEof("frame header"))
    else if header.length > FrameHeaderBytes then Left(CodecError.TrailingBytes(header.length - FrameHeaderBytes))
    else validateFrameLength(readBigEndianInt(header, Zero))
  end decodeFrameHeader

  /** Validates a 4-byte big-endian frame length prefix before allocating a payload buffer. */
  def validateFrameLength(length: Int): Either[CodecError, Int] =
    if length < Zero then Left(CodecError.NegativeLength(length))
    else if length == Zero then Left(CodecError.EmptyFrame)
    else if length > MaxFrameBytes then Left(CodecError.FrameTooLarge(length, MaxFrameBytes))
    else Right(length)
  end validateFrameLength

  private def writePayload(write: DataOutputStream => Unit): Array[Byte] =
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

  private def readBigEndianInt(bytes: Array[Byte], offset: Int): Int =
    ((bytes(offset + Idx0) & ByteMask) << Shift24) |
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

  private def unwrapFrame(frame: Array[Byte]): Either[CodecError, Array[Byte]] =
    if frame.length < FrameHeaderBytes then Left(CodecError.UnexpectedEof("frame header"))
    else
      val declaredLength: Int = readBigEndianInt(frame, Zero)
      validateFrameLength(declaredLength).flatMap: validLength =>
        val actualLength: Int = frame.length - FrameHeaderBytes
        if actualLength != validLength then Left(CodecError.FrameLengthMismatch(validLength, actualLength))
        else
          val payload: Array[Byte] = new Array[Byte](validLength)
          System.arraycopy(frame, FrameHeaderBytes, payload, Zero, validLength)
          Right(payload)
  end unwrapFrame

  private def readPayload[A](
    payload: Array[Byte],
    read: DataInputStream => Either[CodecError, A],
  ): Either[CodecError, A] =
    validateFrameLength(payload.length).flatMap: _ =>
      val bais: ByteArrayInputStream = ByteArrayInputStream(payload)
      val in: DataInputStream = DataInputStream(bais)
      try
        read(in).flatMap: decoded =>
          val remaining: Int = bais.available()
          if remaining > Zero then Left(CodecError.TrailingBytes(remaining))
          else Right(decoded)
      catch
        case _: EOFException => Left(CodecError.UnexpectedEof("payload"))
  end readPayload

  private def writeClientMessage(out: DataOutputStream, message: ClientMessage): Unit =
    out.writeByte(message.tag)
    (message.tag: @switch) match
      case ClientMessage.TagHello =>
        val m: ClientMessage.Hello = message.asInstanceOf[ClientMessage.Hello]
        out.writeInt(m.protocolVersion)
        writeString(out, m.playerName)
        out.writeLong(m.rulesHash)

      case ClientMessage.TagCreateRoom =>
        val m: ClientMessage.CreateRoom = message.asInstanceOf[ClientMessage.CreateRoom]
        writeString(out, m.scenarioId)
        out.writeInt(m.maxPlayers)

      case ClientMessage.TagJoinRoom =>
        val m: ClientMessage.JoinRoom = message.asInstanceOf[ClientMessage.JoinRoom]
        writeString(out, m.roomCode.value)

      case ClientMessage.TagSetReady =>
        val m: ClientMessage.SetReady = message.asInstanceOf[ClientMessage.SetReady]
        out.writeBoolean(m.ready)

      case ClientMessage.TagSubmitTurn =>
        val m: ClientMessage.SubmitTurn = message.asInstanceOf[ClientMessage.SubmitTurn]
        out.writeLong(m.tick.value)
        writeVector(out, m.commands)(writePlayerCommand)
        m.stateHash match
          case None => out.writeByte(TagNone)
          case Some(hash) =>
            out.writeByte(TagSome)
            out.writeLong(hash)

      case ClientMessage.TagPing =>
        val m: ClientMessage.Ping = message.asInstanceOf[ClientMessage.Ping]
        out.writeLong(m.nonce)

      case other =>
        throw IllegalStateException(s"Unhandled ClientMessage tag: $other")
  end writeClientMessage

  private def readClientMessage(in: DataInputStream): Either[CodecError, ClientMessage] =
    val tag: Int = in.readUnsignedByte()
    (tag: @switch) match
      case ClientMessage.TagHello =>
        val version: Int = in.readInt()
        for
          playerName <- readString(in)
          rulesHash = in.readLong()
        yield ClientMessage.Hello(version, playerName, rulesHash)

      case ClientMessage.TagCreateRoom =>
        for
          scenarioId <- readString(in)
          maxPlayers = in.readInt()
        yield ClientMessage.CreateRoom(scenarioId, maxPlayers)

      case ClientMessage.TagJoinRoom =>
        readString(in).map(raw => ClientMessage.JoinRoom(RoomCode(raw)))

      case ClientMessage.TagSetReady =>
        Right(ClientMessage.SetReady(in.readBoolean()))

      case ClientMessage.TagSubmitTurn =>
        val tick: Tick = Tick(in.readLong())
        for
          commands <- readVector(in)(readPlayerCommand)
          stateHash <- readOptionLong(in)
        yield ClientMessage.SubmitTurn(tick, commands, stateHash)

      case ClientMessage.TagPing =>
        Right(ClientMessage.Ping(in.readLong()))

      case other =>
        Left(CodecError.UnknownTag("ClientMessage", other))
  end readClientMessage

  private def writeServerMessage(out: DataOutputStream, message: ServerMessage): Unit =
    out.writeByte(message.tag)
    (message.tag: @switch) match
      case ServerMessage.TagWelcome =>
        val m: ServerMessage.Welcome = message.asInstanceOf[ServerMessage.Welcome]
        out.writeInt(m.protocolVersion)

      case ServerMessage.TagRoomCreated =>
        val m: ServerMessage.RoomCreated = message.asInstanceOf[ServerMessage.RoomCreated]
        writeString(out, m.roomCode.value)
        out.writeInt(m.assignedPlayerId.value)

      case ServerMessage.TagRoomUpdated =>
        val m: ServerMessage.RoomUpdated = message.asInstanceOf[ServerMessage.RoomUpdated]
        writeString(out, m.roomCode.value)
        writeString(out, m.scenarioId)
        out.writeInt(m.maxPlayers)
        writeVector(out, m.slots): (o, slot) =>
          o.writeInt(slot.playerId.value)
          writeString(o, slot.playerName)
          o.writeBoolean(slot.ready)

      case ServerMessage.TagMatchStart =>
        val m: ServerMessage.MatchStart = message.asInstanceOf[ServerMessage.MatchStart]
        writeString(out, m.roomCode.value)
        writeString(out, m.scenarioId)
        out.writeLong(m.seed)
        out.writeLong(m.rulesHash)
        out.writeInt(m.assignedPlayerId.value)
        writeVector(out, m.playerIds)((o, pid) => o.writeInt(pid.value))
        out.writeInt(m.inputDelayTicks)
        out.writeInt(m.hashIntervalTicks)

      case ServerMessage.TagTurnBundle =>
        val m: ServerMessage.TurnBundle = message.asInstanceOf[ServerMessage.TurnBundle]
        out.writeLong(m.tick.value)
        writeVector(out, m.commands)(writePlayerCommand)

      case ServerMessage.TagDesyncDetected =>
        val m: ServerMessage.DesyncDetected = message.asInstanceOf[ServerMessage.DesyncDetected]
        out.writeLong(m.tick.value)
        writeVector(out, m.hashesByPlayer): (o, entry) =>
          o.writeInt(entry._1.value)
          o.writeLong(entry._2)

      case ServerMessage.TagPlayerDisconnected =>
        val m: ServerMessage.PlayerDisconnected = message.asInstanceOf[ServerMessage.PlayerDisconnected]
        out.writeInt(m.playerId.value)
        out.writeByte(m.reason.tag)

      case ServerMessage.TagPong =>
        val m: ServerMessage.Pong = message.asInstanceOf[ServerMessage.Pong]
        out.writeLong(m.nonce)

      case ServerMessage.TagProtocolError =>
        val m: ServerMessage.ProtocolError = message.asInstanceOf[ServerMessage.ProtocolError]
        out.writeInt(m.code)
        writeString(out, m.message)

      case other =>
        throw IllegalStateException(s"Unhandled ServerMessage tag: $other")
  end writeServerMessage

  private def readServerMessage(in: DataInputStream): Either[CodecError, ServerMessage] =
    val tag: Int = in.readUnsignedByte()
    (tag: @switch) match
      case ServerMessage.TagWelcome =>
        Right(ServerMessage.Welcome(in.readInt()))

      case ServerMessage.TagRoomCreated =>
        for
          roomCode <- readString(in)
          assignedPlayerId = PlayerId(in.readInt())
        yield ServerMessage.RoomCreated(RoomCode(roomCode), assignedPlayerId)

      case ServerMessage.TagRoomUpdated =>
        for
          roomCode <- readString(in)
          scenarioId <- readString(in)
          maxPlayers = in.readInt()
          slots <- readVector(in): i =>
            val pid: PlayerId = PlayerId(i.readInt())
            readString(i).map(name => RoomSlot(pid, name, i.readBoolean()))
        yield ServerMessage.RoomUpdated(RoomCode(roomCode), scenarioId, maxPlayers, slots)

      case ServerMessage.TagMatchStart =>
        for
          roomCode <- readString(in)
          scenarioId <- readString(in)
          seed = in.readLong()
          rulesHash = in.readLong()
          assignedPlayerId = PlayerId(in.readInt())
          playerIds <- readVector(in)(i => Right(PlayerId(i.readInt())))
          inputDelayTicks = in.readInt()
          hashIntervalTicks = in.readInt()
        yield ServerMessage.MatchStart(
          RoomCode(roomCode),
          scenarioId,
          seed,
          rulesHash,
          assignedPlayerId,
          playerIds,
          inputDelayTicks,
          hashIntervalTicks,
        )

      case ServerMessage.TagTurnBundle =>
        val tick: Tick = Tick(in.readLong())
        readVector(in)(readPlayerCommand).map(ServerMessage.TurnBundle(tick, _))

      case ServerMessage.TagDesyncDetected =>
        val tick: Tick = Tick(in.readLong())
        readVector(in)(i => Right((PlayerId(i.readInt()), i.readLong())))
          .map(ServerMessage.DesyncDetected(tick, _))

      case ServerMessage.TagPlayerDisconnected =>
        val playerId: PlayerId = PlayerId(in.readInt())
        readDisconnectReason(in).map(ServerMessage.PlayerDisconnected(playerId, _))

      case ServerMessage.TagPong =>
        Right(ServerMessage.Pong(in.readLong()))

      case ServerMessage.TagProtocolError =>
        val code: Int = in.readInt()
        readString(in).map(ServerMessage.ProtocolError(code, _))

      case other =>
        Left(CodecError.UnknownTag("ServerMessage", other))
  end readServerMessage

  private def writePlayerCommand(out: DataOutputStream, command: PlayerCommand): Unit =
    out.writeLong(command.tick.value)
    out.writeInt(command.playerId.value)
    writeCommandPayload(out, command.payload)
  end writePlayerCommand

  private def readPlayerCommand(in: DataInputStream): Either[CodecError, PlayerCommand] =
    val tick: Tick = Tick(in.readLong())
    val playerId: PlayerId = PlayerId(in.readInt())
    readCommandPayload(in).map(PlayerCommand(tick, playerId, _))
  end readPlayerCommand

  private def writeCommandPayload(out: DataOutputStream, payload: CommandPayload): Unit =
    out.writeByte(payload.tag)
    (payload.tag: @switch) match
      case CommandPayload.TagSpawnUnit =>
        val p: CommandPayload.SpawnUnit = payload.asInstanceOf[CommandPayload.SpawnUnit]
        out.writeInt(p.kind.value)
        writeVec2(out, p.position)

      case CommandPayload.TagSpawnResourceNode =>
        val p: CommandPayload.SpawnResourceNode = payload.asInstanceOf[CommandPayload.SpawnResourceNode]
        out.writeByte(p.kind.tag)
        writeVec2(out, p.position)
        out.writeInt(p.amount)

      case CommandPayload.TagIssueOrder =>
        val p: CommandPayload.IssueOrder = payload.asInstanceOf[CommandPayload.IssueOrder]
        writeVector(out, p.entityIds)((o, eid) => o.writeInt(eid.value))
        writeUnitOrder(out, p.order)
        out.writeBoolean(p.queued)

      case CommandPayload.TagStopUnits =>
        val p: CommandPayload.StopUnits = payload.asInstanceOf[CommandPayload.StopUnits]
        writeVector(out, p.entityIds)((o, eid) => o.writeInt(eid.value))

      case CommandPayload.TagTrainUnit =>
        val p: CommandPayload.TrainUnit = payload.asInstanceOf[CommandPayload.TrainUnit]
        out.writeInt(p.buildingId.value)
        out.writeInt(p.unitKind.value)

      case CommandPayload.TagPlaceBuilding =>
        val p: CommandPayload.PlaceBuilding = payload.asInstanceOf[CommandPayload.PlaceBuilding]
        out.writeInt(p.workerId.value)
        out.writeInt(p.buildingKind.value)
        writeTileCoord(out, p.anchor)

      case CommandPayload.TagDebugDealDamage =>
        val p: CommandPayload.DebugDealDamage = payload.asInstanceOf[CommandPayload.DebugDealDamage]
        out.writeInt(p.target.value)
        out.writeLong(p.amount.raw)

      case other =>
        throw IllegalStateException(s"Unhandled CommandPayload tag: $other")
  end writeCommandPayload

  private def readCommandPayload(in: DataInputStream): Either[CodecError, CommandPayload] =
    val tag: Int = in.readUnsignedByte()
    (tag: @switch) match
      case CommandPayload.TagSpawnUnit =>
        val kind: UnitKindId = UnitKindId(in.readInt())
        val pos: Vec2 = readVec2(in)
        Right(CommandPayload.SpawnUnit(kind, pos))

      case CommandPayload.TagSpawnResourceNode =>
        readResourceKind(in).map: kind =>
          val pos: Vec2 = readVec2(in)
          val amount: Int = in.readInt()
          CommandPayload.SpawnResourceNode(kind, pos, amount)

      case CommandPayload.TagIssueOrder =>
        for
          entityIds <- readVector(in)(i => Right(EntityId(i.readInt())))
          order <- readUnitOrder(in)
          queued = in.readBoolean()
        yield CommandPayload.IssueOrder(entityIds, order, queued)

      case CommandPayload.TagStopUnits =>
        readVector(in)(i => Right(EntityId(i.readInt()))).map(CommandPayload.StopUnits(_))

      case CommandPayload.TagTrainUnit =>
        val buildingId: EntityId = EntityId(in.readInt())
        val unitKind: UnitKindId = UnitKindId(in.readInt())
        Right(CommandPayload.TrainUnit(buildingId, unitKind))

      case CommandPayload.TagPlaceBuilding =>
        val workerId: EntityId = EntityId(in.readInt())
        val buildingKind: UnitKindId = UnitKindId(in.readInt())
        val anchor: TileCoord = readTileCoord(in)
        Right(CommandPayload.PlaceBuilding(workerId, buildingKind, anchor))

      case CommandPayload.TagDebugDealDamage =>
        val target: EntityId = EntityId(in.readInt())
        val amount: Fixed = Fixed.fromRaw(in.readLong())
        Right(CommandPayload.DebugDealDamage(target, amount))

      case other =>
        Left(CodecError.UnknownTag("CommandPayload", other))
  end readCommandPayload

  private def writeUnitOrder(out: DataOutputStream, order: UnitOrder): Unit =
    out.writeByte(order.tag)
    (order.tag: @switch) match
      case UnitOrder.TagStop => ()
      case UnitOrder.TagMoveTo =>
        writeVec2(out, order.asInstanceOf[UnitOrder.MoveTo].target)
      case UnitOrder.TagAttack =>
        out.writeInt(order.asInstanceOf[UnitOrder.Attack].targetId.value)
      case UnitOrder.TagAttackMove =>
        writeVec2(out, order.asInstanceOf[UnitOrder.AttackMove].target)
      case UnitOrder.TagGather =>
        out.writeInt(order.asInstanceOf[UnitOrder.Gather].resourceId.value)
      case UnitOrder.TagBuild =>
        val b: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
        out.writeInt(b.buildingKind.value)
        writeTileCoord(out, b.anchor)
      case other =>
        throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
  end writeUnitOrder

  private def readUnitOrder(in: DataInputStream): Either[CodecError, UnitOrder] =
    val tag: Int = in.readUnsignedByte()
    (tag: @switch) match
      case UnitOrder.TagStop => Right(UnitOrder.Stop)
      case UnitOrder.TagMoveTo => Right(UnitOrder.MoveTo(readVec2(in)))
      case UnitOrder.TagAttack => Right(UnitOrder.Attack(EntityId(in.readInt())))
      case UnitOrder.TagAttackMove => Right(UnitOrder.AttackMove(readVec2(in)))
      case UnitOrder.TagGather => Right(UnitOrder.Gather(EntityId(in.readInt())))
      case UnitOrder.TagBuild =>
        val buildingKind: UnitKindId = UnitKindId(in.readInt())
        val anchor: TileCoord = readTileCoord(in)
        Right(UnitOrder.Build(buildingKind, anchor))
      case other =>
        Left(CodecError.UnknownTag("UnitOrder", other))
  end readUnitOrder

  private def readResourceKind(in: DataInputStream): Either[CodecError, ResourceKind] =
    (in.readUnsignedByte(): @switch) match
      case ResourceKind.TagMinerals => Right(ResourceKind.Minerals)
      case ResourceKind.TagGas => Right(ResourceKind.Gas)
      case other => Left(CodecError.UnknownTag("ResourceKind", other))
  end readResourceKind

  private def readDisconnectReason(in: DataInputStream): Either[CodecError, DisconnectReason] =
    (in.readUnsignedByte(): @switch) match
      case DisconnectReason.TagClientClosed => Right(DisconnectReason.ClientClosed)
      case DisconnectReason.TagTurnTimeout => Right(DisconnectReason.TurnTimeout)
      case DisconnectReason.TagProtocolError => Right(DisconnectReason.ProtocolError)
      case DisconnectReason.TagRoomClosed => Right(DisconnectReason.RoomClosed)
      case other => Left(CodecError.UnknownTag("DisconnectReason", other))
  end readDisconnectReason

  private def writeVec2(out: DataOutputStream, vec: Vec2): Unit =
    out.writeLong(vec.x.raw)
    out.writeLong(vec.y.raw)
  end writeVec2

  private def readVec2(in: DataInputStream): Vec2 =
    val x: Fixed = Fixed.fromRaw(in.readLong())
    val y: Fixed = Fixed.fromRaw(in.readLong())
    Vec2(x, y)
  end readVec2

  private def writeTileCoord(out: DataOutputStream, coord: TileCoord): Unit =
    out.writeInt(coord.x)
    out.writeInt(coord.y)
  end writeTileCoord

  private def readTileCoord(in: DataInputStream): TileCoord =
    TileCoord(in.readInt(), in.readInt())
  end readTileCoord

  private def writeString(out: DataOutputStream, value: String): Unit =
    val bytes: Array[Byte] = value.getBytes(StandardCharsets.UTF_8).nn
    out.writeInt(bytes.length)
    out.write(bytes)
  end writeString

  private def readString(in: DataInputStream): Either[CodecError, String] =
    val len: Int = in.readInt()
    if len < Zero then Left(CodecError.NegativeLength(len))
    else if len > MaxStringBytes then Left(CodecError.CollectionTooLarge(len, MaxStringBytes))
    else
      val bytes: Array[Byte] = new Array[Byte](len)
      in.readFully(bytes)
      Right(String(bytes, StandardCharsets.UTF_8))
  end readString

  private def readOptionLong(in: DataInputStream): Either[CodecError, Option[Long]] =
    (in.readUnsignedByte(): @switch) match
      case TagNone => Right(None)
      case TagSome => Right(Some(in.readLong()))
      case other => Left(CodecError.UnknownTag("Option[Long]", other))
  end readOptionLong

  private def writeVector[A](out: DataOutputStream, items: Vector[A])(write: (DataOutputStream, A) => Unit): Unit =
    out.writeInt(items.size)
    items.foreach(item => write(out, item))
  end writeVector

  private def readVector[A](
    in: DataInputStream,
  )(
    read: DataInputStream => Either[CodecError, A],
  ): Either[CodecError, Vector[A]] =
    val size: Int = in.readInt()
    if size < Zero then Left(CodecError.NegativeLength(size))
    else if size > MaxCollectionSize then Left(CodecError.CollectionTooLarge(size, MaxCollectionSize))
    else
      val builder = Vector.newBuilder[A]
      builder.sizeHint(size)
      var i: Int = Zero
      var error: Option[CodecError] = None
      while i < size && error.isEmpty do
        read(in) match
          case Right(value) => builder += value
          case Left(err) => error = Some(err)
        i += Step
      error match
        case Some(err) => Left(err)
        case None => Right(builder.result())
  end readVector

end BinaryCodec
