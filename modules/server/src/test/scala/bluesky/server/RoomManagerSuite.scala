package bluesky.server

import bluesky.protocol.*
import cats.effect.{ IO, Ref }
import munit.CatsEffectSuite

final class RoomManagerSuite extends CatsEffectSuite:
  private inline val ScenarioId = "skirmish-80x56"
  private inline val RulesHash = 0x1122334455667788L
  private inline val TwoPlayers = 2
  private inline val ZeroRetained = 0
  private inline val OneRetained = 1
  private inline val TwoRetained = 2
  private inline val NegativeRetained = -1

  private val recordingSink: IO[(ClientSink[IO], Ref[IO, Vector[ServerMessage]])] =
    Ref.of[IO, Vector[ServerMessage]](Vector.empty).map: ref =>
      val sink: ClientSink[IO] = new ClientSink[IO]:
        override def send(message: ServerMessage): IO[Unit] = ref.update(_ :+ message)
      (sink, ref)

  /** Registers two players, creates & joins a room, readies both to start the match, and returns `(code, p1, p2)`. */
  private def startMatch(manager: RoomManager[IO]): IO[(RoomCode, ConnectionId, ConnectionId)] =
    for
      (sink1, msgs1) <- recordingSink
      (sink2, _) <- recordingSink
      c1 <- manager.registerConnection(sink1)
      c2 <- manager.registerConnection(sink2)
      _ <- manager.handleMessage(c1, ClientMessage.Hello(ProtocolVersion.Current, "P1", RulesHash))
      _ <- manager.handleMessage(c2, ClientMessage.Hello(ProtocolVersion.Current, "P2", RulesHash))
      _ <- manager.handleMessage(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
      out1 <- msgs1.get
      code = out1.collectFirst:
        case ServerMessage.RoomCreated(rc, _) => rc
      .get
      _ <- manager.handleMessage(c2, ClientMessage.JoinRoom(code))
      _ <- manager.handleMessage(c1, ClientMessage.SetReady(true))
      _ <- manager.handleMessage(c2, ClientMessage.SetReady(true))
    yield (code, c1, c2)
  end startMatch

  private def finishMatch(manager: RoomManager[IO], c1: ConnectionId, c2: ConnectionId): IO[Unit] =
    manager.handleDisconnect(c1, DisconnectReason.ClientClosed) >>
      manager.handleDisconnect(c2, DisconnectReason.ClientClosed)
  end finishMatch

  test("evicts oldest completed RecordedMatch entries in FIFO order when cap is exceeded"):
    val settings: RelaySettings = RelaySettings(maxCompletedRecordedMatches = TwoRetained)
    for
      manager <- RoomManager.create[IO](settings)
      (code1, c1a, c1b) <- startMatch(manager)
      _ <- finishMatch(manager, c1a, c1b)
      (code2, c2a, c2b) <- startMatch(manager)
      _ <- finishMatch(manager, c2a, c2b)
      (code3, c3a, c3b) <- startMatch(manager)
      _ <- finishMatch(manager, c3a, c3b)
      r1 <- manager.recordedMatch(code1)
      r2 <- manager.recordedMatch(code2)
      r3 <- manager.recordedMatch(code3)
      count <- manager.recordedMatchCount
    yield
      assertEquals(r1, None)
      assert(r2.isDefined)
      assert(r3.isDefined)
      assertEquals(count, TwoRetained)

  test("evicts completed RecordedMatch immediately when maxCompletedRecordedMatches is 0"):
    val settings: RelaySettings = RelaySettings(maxCompletedRecordedMatches = ZeroRetained)
    for
      manager <- RoomManager.create[IO](settings)
      (code, c1, c2) <- startMatch(manager)
      duringMatch <- manager.recordedMatch(code)
      _ <- manager.handleDisconnect(c1, DisconnectReason.ClientClosed)
      withOnePlayerLeft <- manager.recordedMatch(code)
      _ <- manager.handleDisconnect(c2, DisconnectReason.ClientClosed)
      afterAllDisconnected <- manager.recordedMatch(code)
      count <- manager.recordedMatchCount
    yield
      assert(duringMatch.isDefined)
      assert(withOnePlayerLeft.isDefined)
      assertEquals(afterAllDisconnected, None)
      assertEquals(count, ZeroRetained)

  test("never evicts active match recordings while evicting older completed matches"):
    val settings: RelaySettings = RelaySettings(maxCompletedRecordedMatches = OneRetained)
    for
      manager <- RoomManager.create[IO](settings)
      (activeCode, _, _) <- startMatch(manager)
      (done1Code, d1a, d1b) <- startMatch(manager)
      _ <- finishMatch(manager, d1a, d1b)
      (done2Code, d2a, d2b) <- startMatch(manager)
      _ <- finishMatch(manager, d2a, d2b)
      activeRec <- manager.recordedMatch(activeCode)
      done1Rec <- manager.recordedMatch(done1Code)
      done2Rec <- manager.recordedMatch(done2Code)
      count <- manager.recordedMatchCount
    yield
      assert(activeRec.isDefined)
      assertEquals(done1Rec, None)
      assert(done2Rec.isDefined)
      assertEquals(count, TwoRetained)

  test("rejects negative maxCompletedRecordedMatches in RelaySettings"):
    intercept[IllegalArgumentException]:
      RelaySettings(maxCompletedRecordedMatches = NegativeRetained)

end RoomManagerSuite
