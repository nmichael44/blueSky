package bluesky.protocol

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.{ EntityId, PlayerId, ResourceKind, Tick, TileCoord, UnitKindId, UnitOrder }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import java.io.{ ByteArrayOutputStream, DataOutputStream }
import munit.ScalaCheckSuite
import org.scalacheck.{ Arbitrary, Gen }
import org.scalacheck.Prop.forAll

final class BinaryCodecSuite extends ScalaCheckSuite:
  private inline val MaxGenVecSize = 6
  private inline val MaxGenStrLen = 32
  private inline val InvalidTagByte = 99
  private inline val NegativeFrameLen = -4
  private inline val ZeroFrameLen = 0
  private inline val DeclaredSmallLen = 10
  private inline val OneExtraByte = 42

  private val genFixed: Gen[Fixed] =
    Arbitrary.arbitrary[Long].map(Fixed.fromRaw)

  private val genVec2: Gen[Vec2] =
    for
      x <- genFixed
      y <- genFixed
    yield Vec2(x, y)

  private val genTileCoord: Gen[TileCoord] =
    for
      x <- Arbitrary.arbitrary[Int]
      y <- Arbitrary.arbitrary[Int]
    yield TileCoord(x, y)

  private val genEntityId: Gen[EntityId] = Arbitrary.arbitrary[Int].map(EntityId(_))
  private val genPlayerId: Gen[PlayerId] = Arbitrary.arbitrary[Int].map(PlayerId(_))
  private val genUnitKindId: Gen[UnitKindId] = Arbitrary.arbitrary[Int].map(UnitKindId(_))
  private val genTick: Gen[Tick] = Arbitrary.arbitrary[Long].map(Tick(_))

  private val genSmallString: Gen[String] =
    Gen.chooseNum(0, MaxGenStrLen).flatMap(n => Gen.listOfN(n, Arbitrary.arbitrary[Char]).map(_.mkString))

  private def genSmallVector[A](g: Gen[A]): Gen[Vector[A]] =
    Gen.chooseNum(0, MaxGenVecSize).flatMap(n => Gen.listOfN(n, g).map(_.toVector))
  end genSmallVector

  private val genResourceKind: Gen[ResourceKind] =
    Gen.oneOf(ResourceKind.Minerals, ResourceKind.Gas)

  private val genDisconnectReason: Gen[DisconnectReason] =
    Gen.oneOf(
      DisconnectReason.ClientClosed,
      DisconnectReason.TurnTimeout,
      DisconnectReason.ProtocolError,
      DisconnectReason.RoomClosed,
    )

  private val genUnitOrder: Gen[UnitOrder] =
    Gen.oneOf(
      Gen.const(UnitOrder.Stop),
      genVec2.map(UnitOrder.MoveTo(_)),
      genEntityId.map(UnitOrder.Attack(_)),
      genVec2.map(UnitOrder.AttackMove(_)),
      genEntityId.map(UnitOrder.Gather(_)),
      for
        kind <- genUnitKindId
        anchor <- genTileCoord
      yield UnitOrder.Build(kind, anchor),
      Gen.const(UnitOrder.HoldPosition),
      for
        target <- genVec2
        returnPoint <- Gen.option(genVec2)
      yield UnitOrder.Patrol(target, returnPoint),
      genEntityId.map(UnitOrder.Construct(_)),
    )

  private val genCommandPayload: Gen[CommandPayload] =
    Gen.oneOf(
      for
        kind <- genUnitKindId
        pos <- genVec2
      yield CommandPayload.SpawnUnit(kind, pos),
      for
        kind <- genResourceKind
        pos <- genVec2
        amount <- Arbitrary.arbitrary[Int]
      yield CommandPayload.SpawnResourceNode(kind, pos, amount),
      for
        ids <- genSmallVector(genEntityId)
        order <- genUnitOrder
        queued <- Arbitrary.arbitrary[Boolean]
      yield CommandPayload.IssueOrder(ids, order, queued),
      genSmallVector(genEntityId).map(CommandPayload.StopUnits(_)),
      for
        buildingId <- genEntityId
        unitKind <- genUnitKindId
      yield CommandPayload.TrainUnit(buildingId, unitKind),
      for
        workerId <- genEntityId
        buildingKind <- genUnitKindId
        anchor <- genTileCoord
        queued <- Arbitrary.arbitrary[Boolean]
      yield CommandPayload.PlaceBuilding(workerId, buildingKind, anchor, queued),
      for
        target <- genEntityId
        amount <- genFixed
      yield CommandPayload.DebugDealDamage(target, amount),
      for
        buildingId <- genEntityId
        queueIndex <- Arbitrary.arbitrary[Int]
      yield CommandPayload.CancelProduction(buildingId, queueIndex),
      genEntityId.map(CommandPayload.CancelConstruction(_)),
      genSmallVector(genEntityId).map(CommandPayload.ReturnCargo(_)),
      genSmallVector(genEntityId).map(CommandPayload.HaltConstruction(_)),
    )

  private val genPlayerCommand: Gen[PlayerCommand] =
    for
      tick <- genTick
      playerId <- genPlayerId
      payload <- genCommandPayload
    yield PlayerCommand(tick, playerId, payload)

  private val genRoomSlot: Gen[RoomSlot] =
    for
      pid <- genPlayerId
      name <- genSmallString
      ready <- Arbitrary.arbitrary[Boolean]
    yield RoomSlot(pid, name, ready)

  private val genClientMessage: Gen[ClientMessage] =
    Gen.oneOf(
      for
        version <- Arbitrary.arbitrary[Int]
        name <- genSmallString
        rulesHash <- Arbitrary.arbitrary[Long]
      yield ClientMessage.Hello(version, name, rulesHash),
      for
        scenario <- genSmallString
        maxPlayers <- Arbitrary.arbitrary[Int]
      yield ClientMessage.CreateRoom(scenario, maxPlayers),
      genSmallString.map(s => ClientMessage.JoinRoom(RoomCode(s))),
      Arbitrary.arbitrary[Boolean].map(ClientMessage.SetReady(_)),
      for
        tick <- genTick
        commands <- genSmallVector(genPlayerCommand)
        hash <- Gen.option(Arbitrary.arbitrary[Long])
      yield ClientMessage.SubmitTurn(tick, commands, hash),
      Arbitrary.arbitrary[Long].map(ClientMessage.Ping(_)),
    )

  private val genServerMessage: Gen[ServerMessage] =
    Gen.oneOf(
      Arbitrary.arbitrary[Int].map(ServerMessage.Welcome(_)),
      for
        code <- genSmallString
        pid <- genPlayerId
      yield ServerMessage.RoomCreated(RoomCode(code), pid),
      for
        code <- genSmallString
        scenario <- genSmallString
        maxPlayers <- Arbitrary.arbitrary[Int]
        slots <- genSmallVector(genRoomSlot)
      yield ServerMessage.RoomUpdated(RoomCode(code), scenario, maxPlayers, slots),
      for
        code <- genSmallString
        scenario <- genSmallString
        seed <- Arbitrary.arbitrary[Long]
        rulesHash <- Arbitrary.arbitrary[Long]
        assigned <- genPlayerId
        players <- genSmallVector(genPlayerId)
        delay <- Arbitrary.arbitrary[Int]
        interval <- Arbitrary.arbitrary[Int]
      yield ServerMessage.MatchStart(
        RoomCode(code),
        scenario,
        seed,
        rulesHash,
        assigned,
        players,
        delay,
        interval,
      ),
      for
        tick <- genTick
        commands <- genSmallVector(genPlayerCommand)
      yield ServerMessage.TurnBundle(tick, commands),
      for
        tick <- genTick
        hashes <- genSmallVector(for pid <- genPlayerId; h <- Arbitrary.arbitrary[Long] yield (pid, h))
      yield ServerMessage.DesyncDetected(tick, hashes),
      for
        pid <- genPlayerId
        reason <- genDisconnectReason
      yield ServerMessage.PlayerDisconnected(pid, reason),
      Arbitrary.arbitrary[Long].map(ServerMessage.Pong(_)),
      for
        code <- Arbitrary.arbitrary[Int]
        msg <- genSmallString
      yield ServerMessage.ProtocolError(code, msg),
    )

  property("ClientMessage round-trips through binary payload and length-prefixed frame"):
    forAll(genClientMessage): msg =>
      val payload: Array[Byte] = BinaryCodec.encodeClientPayload(msg)
      val frame: Array[Byte] = BinaryCodec.encodeClientFrame(msg)
      val header: Array[Byte] = frame.take(BinaryCodec.FrameHeaderBytes)
      assertEquals(BinaryCodec.decodeFrameHeader(header), Right(payload.length))
      assertEquals(BinaryCodec.decodeClientPayload(payload), Right(msg))
      assertEquals(BinaryCodec.decodeClientFrame(frame), Right(msg))

  property("ServerMessage round-trips through binary payload and length-prefixed frame"):
    forAll(genServerMessage): msg =>
      val payload: Array[Byte] = BinaryCodec.encodeServerPayload(msg)
      val frame: Array[Byte] = BinaryCodec.encodeServerFrame(msg)
      val header: Array[Byte] = frame.take(BinaryCodec.FrameHeaderBytes)
      assertEquals(BinaryCodec.decodeFrameHeader(header), Right(payload.length))
      assertEquals(BinaryCodec.decodeServerPayload(payload), Right(msg))
      assertEquals(BinaryCodec.decodeServerFrame(frame), Right(msg))

  test("decodeFrameHeader validates header size, endianness, and length bounds"):
    assertEquals(BinaryCodec.decodeFrameHeader(Array.emptyByteArray), Left(CodecError.UnexpectedEof("frame header")))
    assertEquals(
      BinaryCodec.decodeFrameHeader(Array(0.toByte, 0.toByte, 1.toByte)),
      Left(CodecError.UnexpectedEof("frame header")),
    )
    assertEquals(
      BinaryCodec.decodeFrameHeader(Array(0.toByte, 0.toByte, 0.toByte, 1.toByte, OneExtraByte.toByte)),
      Left(CodecError.TrailingBytes(1)),
    )
    assertEquals(
      BinaryCodec.decodeFrameHeader(Array(0.toByte, 0.toByte, 0.toByte, 0.toByte)),
      Left(CodecError.EmptyFrame),
    )
    assertEquals(
      BinaryCodec.decodeFrameHeader(Array(0xff.toByte, 0xff.toByte, 0xff.toByte, 0xfc.toByte)),
      Left(CodecError.NegativeLength(NegativeFrameLen)),
    )
    assertEquals(
      BinaryCodec.decodeFrameHeader(Array(0.toByte, 0x10.toByte, 0.toByte, 1.toByte)),
      Left(CodecError.FrameTooLarge(BinaryCodec.MaxFrameBytes + 1, BinaryCodec.MaxFrameBytes)),
    )
    assertEquals(
      BinaryCodec.decodeFrameHeader(Array(0.toByte, 0.toByte, 1.toByte, 0x02.toByte)),
      Right(258),
    )

  test("validateFrameLength rejects negative, zero, and oversized lengths"):
    assertEquals(BinaryCodec.validateFrameLength(NegativeFrameLen), Left(CodecError.NegativeLength(NegativeFrameLen)))
    assertEquals(BinaryCodec.validateFrameLength(ZeroFrameLen), Left(CodecError.EmptyFrame))
    val tooBig: Int = BinaryCodec.MaxFrameBytes + 1
    assertEquals(
      BinaryCodec.validateFrameLength(tooBig),
      Left(CodecError.FrameTooLarge(tooBig, BinaryCodec.MaxFrameBytes)),
    )
    assertEquals(BinaryCodec.validateFrameLength(BinaryCodec.MaxFrameBytes), Right(BinaryCodec.MaxFrameBytes))

  test("decode rejects malformed headers, length mismatches, unknown tags, and trailing bytes"):
    assertEquals(BinaryCodec.decodeClientFrame(Array.emptyByteArray), Left(CodecError.UnexpectedEof("frame header")))
    assertEquals(BinaryCodec.decodeClientPayload(Array.emptyByteArray), Left(CodecError.EmptyFrame))
    assertEquals(
      BinaryCodec.decodeClientPayload(Array(InvalidTagByte.toByte)),
      Left(CodecError.UnknownTag("ClientMessage", InvalidTagByte)),
    )
    assertEquals(
      BinaryCodec.decodeServerPayload(Array(InvalidTagByte.toByte)),
      Left(CodecError.UnknownTag("ServerMessage", InvalidTagByte)),
    )

    val validPayload: Array[Byte] = BinaryCodec.encodeClientPayload(ClientMessage.Ping(123L))
    val withTrailing: Array[Byte] = validPayload :+ OneExtraByte.toByte
    assertEquals(BinaryCodec.decodeClientPayload(withTrailing), Left(CodecError.TrailingBytes(1)))

    val baos: ByteArrayOutputStream = ByteArrayOutputStream()
    val out: DataOutputStream = DataOutputStream(baos)
    out.writeInt(DeclaredSmallLen)
    out.writeByte(OneExtraByte)
    out.flush()
    assertEquals(
      BinaryCodec.decodeClientFrame(baos.toByteArray.nn),
      Left(CodecError.FrameLengthMismatch(DeclaredSmallLen, 1)),
    )

  test("truncated payloads at every byte prefix return UnexpectedEof without throwing"):
    val complexClient: ClientMessage = ClientMessage.SubmitTurn(
      Tick(42L),
      Vector(
        PlayerCommand(
          Tick(42L),
          PlayerId(1),
          CommandPayload.IssueOrder(
            Vector(EntityId(7), EntityId(8)),
            UnitOrder.AttackMove(Vec2.fromInts(10, 20)),
            queued = true,
          ),
        ),
      ),
      Some(0x123456789abcdef0L),
    )
    val clientBytes: Array[Byte] = BinaryCodec.encodeClientPayload(complexClient)
    for len <- 1 until clientBytes.length do
      val decoded = BinaryCodec.decodeClientPayload(clientBytes.take(len))
      assert(
        decoded.left.exists(_.tag == CodecError.UnexpectedEofTag),
        s"Expected UnexpectedEof at len=$len, got $decoded",
      )

    val complexServer: ServerMessage = ServerMessage.MatchStart(
      roomCode = RoomCode("ABC123"),
      scenarioId = "skirmish-80x56",
      seed = 99L,
      rulesHash = 0xdeadbeefcafebabeL,
      assignedPlayerId = PlayerId(1),
      playerIds = Vector(PlayerId(1), PlayerId(2)),
      inputDelayTicks = 3,
      hashIntervalTicks = 20,
    )
    val serverBytes: Array[Byte] = BinaryCodec.encodeServerPayload(complexServer)
    for len <- 1 until serverBytes.length do
      val decoded = BinaryCodec.decodeServerPayload(serverBytes.take(len))
      assert(
        decoded.left.exists(_.tag == CodecError.UnexpectedEofTag),
        s"Expected UnexpectedEof at len=$len, got $decoded",
      )

  test("rejects oversized, negative, and truncated declared string/vector lengths without over-allocating"):
    def bytesOf(write: DataOutputStream => Unit): Array[Byte] =
      val baos: ByteArrayOutputStream = ByteArrayOutputStream()
      val out: DataOutputStream = DataOutputStream(baos)
      write(out)
      out.flush()
      baos.toByteArray.nn
    end bytesOf

    // JoinRoom claiming MaxStringBytes string length with 0 remaining bytes -> UnexpectedEof
    val truncStr: Array[Byte] = bytesOf: o =>
      o.writeByte(ClientMessage.JoinRoomTag)
      o.writeInt(BinaryCodec.MaxStringBytes)
    assert(BinaryCodec.decodeClientPayload(truncStr).left.exists(_.tag == CodecError.UnexpectedEofTag))

    // JoinRoom claiming > MaxStringBytes -> CollectionTooLarge
    val bigStr: Array[Byte] = bytesOf: o =>
      o.writeByte(ClientMessage.JoinRoomTag)
      o.writeInt(BinaryCodec.MaxStringBytes + 1)
    assertEquals(
      BinaryCodec.decodeClientPayload(bigStr),
      Left(CodecError.CollectionTooLarge(BinaryCodec.MaxStringBytes + 1, BinaryCodec.MaxStringBytes)),
    )

    // JoinRoom claiming negative string length -> NegativeLength
    val negStr: Array[Byte] = bytesOf: o =>
      o.writeByte(ClientMessage.JoinRoomTag)
      o.writeInt(NegativeFrameLen)
    assertEquals(BinaryCodec.decodeClientPayload(negStr), Left(CodecError.NegativeLength(NegativeFrameLen)))

    // SubmitTurn claiming MaxCollectionSize commands in a tiny payload -> UnexpectedEof (no 65536 pre-allocation)
    val truncVec: Array[Byte] = bytesOf: o =>
      o.writeByte(ClientMessage.SubmitTurnTag)
      o.writeLong(1L)
      o.writeInt(BinaryCodec.MaxCollectionSize)
    assert(BinaryCodec.decodeClientPayload(truncVec).left.exists(_.tag == CodecError.UnexpectedEofTag))

  test("reuses cached constant Either results without allocating duplicates"):
    val readyTrueFrame: Array[Byte] = BinaryCodec.encodeClientFrame(ClientMessage.SetReady(true))
    val readyFalseFrame: Array[Byte] = BinaryCodec.encodeClientFrame(ClientMessage.SetReady(false))
    assert(BinaryCodec.decodeClientFrame(readyTrueFrame) eq BinaryCodec.decodeClientFrame(readyTrueFrame))
    assert(BinaryCodec.decodeClientFrame(readyFalseFrame) eq BinaryCodec.decodeClientFrame(readyFalseFrame))

    assert(BinaryCodec.validateFrameLength(ZeroFrameLen) eq BinaryCodec.validateFrameLength(ZeroFrameLen))
    assert(BinaryCodec.decodeFrameHeader(Array.emptyByteArray) eq BinaryCodec.decodeClientFrame(Array.emptyByteArray))

    val emptyTurn: ClientMessage = ClientMessage.SubmitTurn(Tick(5L), Vector.empty, None)
    val decodedTurn = BinaryCodec.decodeClientFrame(BinaryCodec.encodeClientFrame(emptyTurn))
    assertEquals(decodedTurn, Right(emptyTurn))

    val emptyRoom: ClientMessage = ClientMessage.JoinRoom(RoomCode(""))
    val decodedRoom = BinaryCodec.decodeClientFrame(BinaryCodec.encodeClientFrame(emptyRoom))
    assertEquals(decodedRoom, Right(emptyRoom))

    val holdCmd: PlayerCommand = PlayerCommand(
      Tick(1L),
      PlayerId(1),
      CommandPayload.IssueOrder(Vector(EntityId(1)), UnitOrder.HoldPosition, queued = false),
    )
    val holdMsg: ClientMessage = ClientMessage.SubmitTurn(Tick(1L), Vector(holdCmd), None)
    val holdFrame: Array[Byte] = BinaryCodec.encodeClientFrame(holdMsg)
    val decodedHoldA = BinaryCodec.decodeClientFrame(holdFrame)
    val decodedHoldB = BinaryCodec.decodeClientFrame(holdFrame)
    assertEquals(decodedHoldA, Right(holdMsg))
    val orderA = decodedHoldA.toOption.get.asInstanceOf[ClientMessage.SubmitTurn].commands.head.payload
      .asInstanceOf[CommandPayload.IssueOrder].order
    val orderB = decodedHoldB.toOption.get.asInstanceOf[ClientMessage.SubmitTurn].commands.head.payload
      .asInstanceOf[CommandPayload.IssueOrder].order
    assert(orderA eq orderB)

end BinaryCodecSuite
