package bluesky.protocol

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityId, PlayerId, ResourceKind, Tick, TileCoord, UnitKindId, UnitOrder }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import java.io.{ ByteArrayInputStream, ByteArrayOutputStream, DataInputStream, DataOutputStream, EOFException }
import java.nio.charset.StandardCharsets

/** Structured failure returned when decoding a malformed or unsupported wire frame. */
enum CodecError(val message: String) derives CanEqual:
  case EmptyFrame extends CodecError("Frame payload is empty")
  case FrameTooLarge(size: Int, maxAllowed: Int)
      extends CodecError(s"Frame size $size exceeds maximum allowed $maxAllowed bytes")
  case NegativeLength(length: Int) extends CodecError(s"Negative length prefix: $length")
  case FrameLengthMismatch(expected: Int, actual: Int)
      extends CodecError(s"Frame length header $expected does not match payload size $actual")
  case CollectionTooLarge(size: Int, maxAllowed: Int)
      extends CodecError(s"Collection size $size exceeds maximum allowed $maxAllowed")
  case UnknownTag(context: String, tag: Int) extends CodecError(s"Unknown $context tag: $tag")
  case UnexpectedEof(context: String) extends CodecError(s"Unexpected end of input while reading $context")
  case TrailingBytes(remaining: Int) extends CodecError(s"Unexpected $remaining trailing bytes in frame")
end CodecError

/** Pure, deterministic, length-prefixed big-endian binary codec for BlueSky wire messages.
  *
  * Frame layout: `[4-byte big-endian payload length][1-byte message tag][payload bytes]`.
  * Enforces strict bounds on frame and collection sizes to prevent OOM on malformed inputs.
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

  // ClientMessage tags
  private inline val TagClientHello = 1
  private inline val TagClientCreateRoom = 2
  private inline val TagClientJoinRoom = 3
  private inline val TagClientSetReady = 4
  private inline val TagClientSubmitTurn = 5
  private inline val TagClientPing = 6

  // ServerMessage tags
  private inline val TagServerWelcome = 1
  private inline val TagServerRoomCreated = 2
  private inline val TagServerRoomUpdated = 3
  private inline val TagServerMatchStart = 4
  private inline val TagServerTurnBundle = 5
  private inline val TagServerDesyncDetected = 6
  private inline val TagServerPlayerDisconnected = 7
  private inline val TagServerPong = 8
  private inline val TagServerProtocolError = 9

  // DisconnectReason tags
  private inline val TagReasonClientClosed = 1
  private inline val TagReasonTurnTimeout = 2
  private inline val TagReasonProtocolError = 3
  private inline val TagReasonRoomClosed = 4

  // ResourceKind tags
  private inline val TagResourceMinerals = 1
  private inline val TagResourceGas = 2

  // UnitOrder tags
  private inline val TagOrderStop = 1
  private inline val TagOrderMoveTo = 2
  private inline val TagOrderAttack = 3
  private inline val TagOrderAttackMove = 4
  private inline val TagOrderGather = 5
  private inline val TagOrderBuild = 6

  // CommandPayload tags
  private inline val TagCmdSpawnUnit = 1
  private inline val TagCmdSpawnResourceNode = 2
  private inline val TagCmdIssueOrder = 3
  private inline val TagCmdStopUnits = 4
  private inline val TagCmdTrainUnit = 5
  private inline val TagCmdPlaceBuilding = 6
  private inline val TagCmdDebugDealDamage = 7

  /** Encodes a `ClientMessage` as payload bytes (without the 4-byte length prefix). */
  def encodeClientPayload(message: ClientMessage): Array[Byte] =
    writePayload(out => writeClientMessage(out, message))
  end encodeClientPayload

  /** Encodes a `ServerMessage` as payload bytes (without the 4-byte length prefix). */
  def encodeServerPayload(message: ServerMessage): Array[Byte] =
    writePayload(out => writeServerMessage(out, message))
  end encodeServerPayload

  /** Encodes a `ClientMessage` as a complete length-prefixed wire frame. */
  def encodeClientFrame(message: ClientMessage): Array[Byte] =
    wrapFrame(encodeClientPayload(message))
  end encodeClientFrame

  /** Encodes a `ServerMessage` as a complete length-prefixed wire frame. */
  def encodeServerFrame(message: ServerMessage): Array[Byte] =
    wrapFrame(encodeServerPayload(message))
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

  private def wrapFrame(payload: Array[Byte]): Array[Byte] =
    val baos: ByteArrayOutputStream = ByteArrayOutputStream(FrameHeaderBytes + payload.length)
    val out: DataOutputStream = DataOutputStream(baos)
    out.writeInt(payload.length)
    out.write(payload)
    out.flush()
    baos.toByteArray.nn
  end wrapFrame

  private def unwrapFrame(frame: Array[Byte]): Either[CodecError, Array[Byte]] =
    if frame.length < FrameHeaderBytes then Left(CodecError.UnexpectedEof("frame header"))
    else
      val in: DataInputStream = DataInputStream(ByteArrayInputStream(frame))
      val declaredLength: Int = in.readInt()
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
    message match
      case ClientMessage.Hello(version, playerName, rulesHash) =>
        out.writeByte(TagClientHello)
        out.writeInt(version)
        writeString(out, playerName)
        out.writeLong(rulesHash)

      case ClientMessage.CreateRoom(scenarioId, maxPlayers) =>
        out.writeByte(TagClientCreateRoom)
        writeString(out, scenarioId)
        out.writeInt(maxPlayers)

      case ClientMessage.JoinRoom(roomCode) =>
        out.writeByte(TagClientJoinRoom)
        writeString(out, roomCode.value)

      case ClientMessage.SetReady(ready) =>
        out.writeByte(TagClientSetReady)
        out.writeBoolean(ready)

      case ClientMessage.SubmitTurn(tick, commands, stateHash) =>
        out.writeByte(TagClientSubmitTurn)
        out.writeLong(tick.value)
        writeVector(out, commands)(writePlayerCommand)
        stateHash match
          case None => out.writeByte(TagNone)
          case Some(hash) =>
            out.writeByte(TagSome)
            out.writeLong(hash)

      case ClientMessage.Ping(nonce) =>
        out.writeByte(TagClientPing)
        out.writeLong(nonce)
  end writeClientMessage

  private def readClientMessage(in: DataInputStream): Either[CodecError, ClientMessage] =
    val tag: Int = in.readUnsignedByte()
    tag match
      case TagClientHello =>
        val version: Int = in.readInt()
        for
          playerName <- readString(in)
          rulesHash = in.readLong()
        yield ClientMessage.Hello(version, playerName, rulesHash)

      case TagClientCreateRoom =>
        for
          scenarioId <- readString(in)
          maxPlayers = in.readInt()
        yield ClientMessage.CreateRoom(scenarioId, maxPlayers)

      case TagClientJoinRoom =>
        readString(in).map(raw => ClientMessage.JoinRoom(RoomCode(raw)))

      case TagClientSetReady =>
        Right(ClientMessage.SetReady(in.readBoolean()))

      case TagClientSubmitTurn =>
        val tick: Tick = Tick(in.readLong())
        for
          commands <- readVector(in)(readPlayerCommand)
          stateHash <- readOptionLong(in)
        yield ClientMessage.SubmitTurn(tick, commands, stateHash)

      case TagClientPing =>
        Right(ClientMessage.Ping(in.readLong()))

      case other =>
        Left(CodecError.UnknownTag("ClientMessage", other))
  end readClientMessage

  private def writeServerMessage(out: DataOutputStream, message: ServerMessage): Unit =
    message match
      case ServerMessage.Welcome(version) =>
        out.writeByte(TagServerWelcome)
        out.writeInt(version)

      case ServerMessage.RoomCreated(roomCode, assignedPlayerId) =>
        out.writeByte(TagServerRoomCreated)
        writeString(out, roomCode.value)
        out.writeInt(assignedPlayerId.value)

      case ServerMessage.RoomUpdated(roomCode, scenarioId, maxPlayers, slots) =>
        out.writeByte(TagServerRoomUpdated)
        writeString(out, roomCode.value)
        writeString(out, scenarioId)
        out.writeInt(maxPlayers)
        writeVector(out, slots): (o, slot) =>
          o.writeInt(slot.playerId.value)
          writeString(o, slot.playerName)
          o.writeBoolean(slot.ready)

      case ServerMessage.MatchStart(
            roomCode,
            scenarioId,
            seed,
            rulesHash,
            assignedPlayerId,
            playerIds,
            inputDelayTicks,
            hashIntervalTicks,
          ) =>
        out.writeByte(TagServerMatchStart)
        writeString(out, roomCode.value)
        writeString(out, scenarioId)
        out.writeLong(seed)
        out.writeLong(rulesHash)
        out.writeInt(assignedPlayerId.value)
        writeVector(out, playerIds)((o, pid) => o.writeInt(pid.value))
        out.writeInt(inputDelayTicks)
        out.writeInt(hashIntervalTicks)

      case ServerMessage.TurnBundle(tick, commands) =>
        out.writeByte(TagServerTurnBundle)
        out.writeLong(tick.value)
        writeVector(out, commands)(writePlayerCommand)

      case ServerMessage.DesyncDetected(tick, hashesByPlayer) =>
        out.writeByte(TagServerDesyncDetected)
        out.writeLong(tick.value)
        writeVector(out, hashesByPlayer): (o, entry) =>
          o.writeInt(entry._1.value)
          o.writeLong(entry._2)

      case ServerMessage.PlayerDisconnected(playerId, reason) =>
        out.writeByte(TagServerPlayerDisconnected)
        out.writeInt(playerId.value)
        writeDisconnectReason(out, reason)

      case ServerMessage.Pong(nonce) =>
        out.writeByte(TagServerPong)
        out.writeLong(nonce)

      case ServerMessage.ProtocolError(code, msg) =>
        out.writeByte(TagServerProtocolError)
        out.writeInt(code)
        writeString(out, msg)
  end writeServerMessage

  private def readServerMessage(in: DataInputStream): Either[CodecError, ServerMessage] =
    val tag: Int = in.readUnsignedByte()
    tag match
      case TagServerWelcome =>
        Right(ServerMessage.Welcome(in.readInt()))

      case TagServerRoomCreated =>
        for
          roomCode <- readString(in)
          assignedPlayerId = PlayerId(in.readInt())
        yield ServerMessage.RoomCreated(RoomCode(roomCode), assignedPlayerId)

      case TagServerRoomUpdated =>
        for
          roomCode <- readString(in)
          scenarioId <- readString(in)
          maxPlayers = in.readInt()
          slots <- readVector(in): i =>
            val pid: PlayerId = PlayerId(i.readInt())
            readString(i).map(name => RoomSlot(pid, name, i.readBoolean()))
        yield ServerMessage.RoomUpdated(RoomCode(roomCode), scenarioId, maxPlayers, slots)

      case TagServerMatchStart =>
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

      case TagServerTurnBundle =>
        val tick: Tick = Tick(in.readLong())
        readVector(in)(readPlayerCommand).map(ServerMessage.TurnBundle(tick, _))

      case TagServerDesyncDetected =>
        val tick: Tick = Tick(in.readLong())
        readVector(in)(i => Right((PlayerId(i.readInt()), i.readLong())))
          .map(ServerMessage.DesyncDetected(tick, _))

      case TagServerPlayerDisconnected =>
        val playerId: PlayerId = PlayerId(in.readInt())
        readDisconnectReason(in).map(ServerMessage.PlayerDisconnected(playerId, _))

      case TagServerPong =>
        Right(ServerMessage.Pong(in.readLong()))

      case TagServerProtocolError =>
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
    payload match
      case CommandPayload.SpawnUnit(kind, pos) =>
        out.writeByte(TagCmdSpawnUnit)
        out.writeInt(kind.value)
        writeVec2(out, pos)

      case CommandPayload.SpawnResourceNode(kind, pos, amount) =>
        out.writeByte(TagCmdSpawnResourceNode)
        writeResourceKind(out, kind)
        writeVec2(out, pos)
        out.writeInt(amount)

      case CommandPayload.IssueOrder(entityIds, order, queued) =>
        out.writeByte(TagCmdIssueOrder)
        writeVector(out, entityIds)((o, eid) => o.writeInt(eid.value))
        writeUnitOrder(out, order)
        out.writeBoolean(queued)

      case CommandPayload.StopUnits(entityIds) =>
        out.writeByte(TagCmdStopUnits)
        writeVector(out, entityIds)((o, eid) => o.writeInt(eid.value))

      case CommandPayload.TrainUnit(buildingId, unitKind) =>
        out.writeByte(TagCmdTrainUnit)
        out.writeInt(buildingId.value)
        out.writeInt(unitKind.value)

      case CommandPayload.PlaceBuilding(workerId, buildingKind, anchor) =>
        out.writeByte(TagCmdPlaceBuilding)
        out.writeInt(workerId.value)
        out.writeInt(buildingKind.value)
        writeTileCoord(out, anchor)

      case CommandPayload.DebugDealDamage(target, amount) =>
        out.writeByte(TagCmdDebugDealDamage)
        out.writeInt(target.value)
        out.writeLong(amount.raw)
  end writeCommandPayload

  private def readCommandPayload(in: DataInputStream): Either[CodecError, CommandPayload] =
    val tag: Int = in.readUnsignedByte()
    tag match
      case TagCmdSpawnUnit =>
        val kind: UnitKindId = UnitKindId(in.readInt())
        val pos: Vec2 = readVec2(in)
        Right(CommandPayload.SpawnUnit(kind, pos))

      case TagCmdSpawnResourceNode =>
        readResourceKind(in).map: kind =>
          val pos: Vec2 = readVec2(in)
          val amount: Int = in.readInt()
          CommandPayload.SpawnResourceNode(kind, pos, amount)

      case TagCmdIssueOrder =>
        for
          entityIds <- readVector(in)(i => Right(EntityId(i.readInt())))
          order <- readUnitOrder(in)
          queued = in.readBoolean()
        yield CommandPayload.IssueOrder(entityIds, order, queued)

      case TagCmdStopUnits =>
        readVector(in)(i => Right(EntityId(i.readInt()))).map(CommandPayload.StopUnits(_))

      case TagCmdTrainUnit =>
        val buildingId: EntityId = EntityId(in.readInt())
        val unitKind: UnitKindId = UnitKindId(in.readInt())
        Right(CommandPayload.TrainUnit(buildingId, unitKind))

      case TagCmdPlaceBuilding =>
        val workerId: EntityId = EntityId(in.readInt())
        val buildingKind: UnitKindId = UnitKindId(in.readInt())
        val anchor: TileCoord = readTileCoord(in)
        Right(CommandPayload.PlaceBuilding(workerId, buildingKind, anchor))

      case TagCmdDebugDealDamage =>
        val target: EntityId = EntityId(in.readInt())
        val amount: Fixed = Fixed.fromRaw(in.readLong())
        Right(CommandPayload.DebugDealDamage(target, amount))

      case other =>
        Left(CodecError.UnknownTag("CommandPayload", other))
  end readCommandPayload

  private def writeUnitOrder(out: DataOutputStream, order: UnitOrder): Unit =
    order match
      case UnitOrder.Stop =>
        out.writeByte(TagOrderStop)
      case UnitOrder.MoveTo(target) =>
        out.writeByte(TagOrderMoveTo)
        writeVec2(out, target)
      case UnitOrder.Attack(targetId) =>
        out.writeByte(TagOrderAttack)
        out.writeInt(targetId.value)
      case UnitOrder.AttackMove(target) =>
        out.writeByte(TagOrderAttackMove)
        writeVec2(out, target)
      case UnitOrder.Gather(resourceId) =>
        out.writeByte(TagOrderGather)
        out.writeInt(resourceId.value)
      case UnitOrder.Build(buildingKind, anchor) =>
        out.writeByte(TagOrderBuild)
        out.writeInt(buildingKind.value)
        writeTileCoord(out, anchor)
  end writeUnitOrder

  private def readUnitOrder(in: DataInputStream): Either[CodecError, UnitOrder] =
    val tag: Int = in.readUnsignedByte()
    tag match
      case TagOrderStop => Right(UnitOrder.Stop)
      case TagOrderMoveTo => Right(UnitOrder.MoveTo(readVec2(in)))
      case TagOrderAttack => Right(UnitOrder.Attack(EntityId(in.readInt())))
      case TagOrderAttackMove => Right(UnitOrder.AttackMove(readVec2(in)))
      case TagOrderGather => Right(UnitOrder.Gather(EntityId(in.readInt())))
      case TagOrderBuild =>
        val buildingKind: UnitKindId = UnitKindId(in.readInt())
        val anchor: TileCoord = readTileCoord(in)
        Right(UnitOrder.Build(buildingKind, anchor))
      case other =>
        Left(CodecError.UnknownTag("UnitOrder", other))
  end readUnitOrder

  private def writeResourceKind(out: DataOutputStream, kind: ResourceKind): Unit =
    kind match
      case ResourceKind.Minerals => out.writeByte(TagResourceMinerals)
      case ResourceKind.Gas => out.writeByte(TagResourceGas)
  end writeResourceKind

  private def readResourceKind(in: DataInputStream): Either[CodecError, ResourceKind] =
    in.readUnsignedByte() match
      case TagResourceMinerals => Right(ResourceKind.Minerals)
      case TagResourceGas => Right(ResourceKind.Gas)
      case other => Left(CodecError.UnknownTag("ResourceKind", other))
  end readResourceKind

  private def writeDisconnectReason(out: DataOutputStream, reason: DisconnectReason): Unit =
    reason match
      case DisconnectReason.ClientClosed => out.writeByte(TagReasonClientClosed)
      case DisconnectReason.TurnTimeout => out.writeByte(TagReasonTurnTimeout)
      case DisconnectReason.ProtocolError => out.writeByte(TagReasonProtocolError)
      case DisconnectReason.RoomClosed => out.writeByte(TagReasonRoomClosed)
  end writeDisconnectReason

  private def readDisconnectReason(in: DataInputStream): Either[CodecError, DisconnectReason] =
    in.readUnsignedByte() match
      case TagReasonClientClosed => Right(DisconnectReason.ClientClosed)
      case TagReasonTurnTimeout => Right(DisconnectReason.TurnTimeout)
      case TagReasonProtocolError => Right(DisconnectReason.ProtocolError)
      case TagReasonRoomClosed => Right(DisconnectReason.RoomClosed)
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
    in.readUnsignedByte() match
      case TagNone => Right(None)
      case TagSome => Right(Some(in.readLong()))
      case other => Left(CodecError.UnknownTag("Option[Long]", other))
  end readOptionLong

  private def writeVector[A](out: DataOutputStream, items: Vector[A])(write: (DataOutputStream, A) => Unit): Unit =
    out.writeInt(items.size)
    items.foreach(item => write(out, item))
  end writeVector

  private def readVector[A](in: DataInputStream)(read: DataInputStream => Either[CodecError, A]): Either[CodecError, Vector[A]] =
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
