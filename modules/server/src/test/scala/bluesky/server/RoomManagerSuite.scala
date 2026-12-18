package bluesky.server

import bluesky.core.model.{ EntityId, PlayerId, Tick }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.protocol.*
import cats.effect.{ IO, Ref }
import cats.effect.testkit.TestControl
import munit.CatsEffectSuite
import scala.concurrent.duration.{ Duration, DurationLong, FiniteDuration }

final class RoomManagerSuite extends CatsEffectSuite:
  private inline val ScenarioId = "skirmish-80x56"
  private inline val RulesHash = 0x1122334455667788L
  private inline val MatchingStateHash = 0xdeadbeefcafebabeL
  private inline val DivergentStateHash = 0x9999888877776666L
  private inline val TwoPlayers = 2
  private inline val ThreePlayers = 3
  private inline val ZeroRetained = 0
  private inline val OneRetained = 1
  private inline val TwoRetained = 2
  private inline val NegativeRetained = -1
  private inline val FirstTurnTick = 3L
  private inline val SecondTurnTick = 4L
  private inline val ThirdTurnTick = 5L
  private inline val Player1Raw = 1
  private inline val Player2Raw = 2
  private inline val Player3Raw = 3
  private inline val ShortTimeoutSeconds = 10L
  private inline val HalfTimeoutSeconds = 5L
  private inline val JustUnderTimeoutSeconds = 9L
  private inline val TwoSeconds = 2L

  private val ShortTurnTimeout: FiniteDuration = ShortTimeoutSeconds.seconds
  private val HalfTurnTimeout: FiniteDuration = HalfTimeoutSeconds.seconds
  private val JustUnderTimeout: FiniteDuration = JustUnderTimeoutSeconds.seconds
  private val PastTimeoutStep: FiniteDuration = TwoSeconds.seconds

  private final case class RecordingPeer(
    sink: ClientSink[IO],
    messages: Ref[IO, Vector[ServerMessage]],
    closed: Ref[IO, Boolean],
  )

  private val recordingPeer: IO[RecordingPeer] =
    for
      msgs <- Ref.of[IO, Vector[ServerMessage]](Vector.empty)
      closed <- Ref.of[IO, Boolean](false)
      sink: ClientSink[IO] = new ClientSink[IO]:
        override def send(message: ServerMessage): IO[Unit] = msgs.update(_ :+ message)
        override def close: IO[Unit] = closed.set(true)
    yield RecordingPeer(sink, msgs, closed)

  private val recordingSink: IO[(ClientSink[IO], Ref[IO, Vector[ServerMessage]])] =
    recordingPeer.map(p => (p.sink, p.messages))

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

  private def startThreePlayerMatch(
    manager: RoomManager[IO],
  ): IO[
    (
      RoomCode,
      ConnectionId,
      Ref[IO, Vector[ServerMessage]],
      ConnectionId,
      Ref[IO, Vector[ServerMessage]],
      ConnectionId,
    ),
  ] =
    for
      (sink1, msgs1) <- recordingSink
      (sink2, msgs2) <- recordingSink
      (sink3, _) <- recordingSink
      c1 <- manager.registerConnection(sink1)
      c2 <- manager.registerConnection(sink2)
      c3 <- manager.registerConnection(sink3)
      _ <- manager.handleMessage(c1, ClientMessage.Hello(ProtocolVersion.Current, "P1", RulesHash))
      _ <- manager.handleMessage(c2, ClientMessage.Hello(ProtocolVersion.Current, "P2", RulesHash))
      _ <- manager.handleMessage(c3, ClientMessage.Hello(ProtocolVersion.Current, "P3", RulesHash))
      _ <- manager.handleMessage(c1, ClientMessage.CreateRoom(ScenarioId, ThreePlayers))
      out1 <- msgs1.get
      code = out1.collectFirst:
        case ServerMessage.RoomCreated(rc, _) => rc
      .get
      _ <- manager.handleMessage(c2, ClientMessage.JoinRoom(code))
      _ <- manager.handleMessage(c3, ClientMessage.JoinRoom(code))
      _ <- manager.handleMessage(c1, ClientMessage.SetReady(true))
      _ <- manager.handleMessage(c2, ClientMessage.SetReady(true))
      _ <- manager.handleMessage(c3, ClientMessage.SetReady(true))
      _ <- msgs1.set(Vector.empty)
      _ <- msgs2.set(Vector.empty)
    yield (code, c1, msgs1, c2, msgs2, c3)
  end startThreePlayerMatch

  test("rejects negative maxCompletedRecordedMatches in RelaySettings"):
    intercept[IllegalArgumentException]:
      RelaySettings(maxCompletedRecordedMatches = NegativeRetained)

  test("1v1 mid-match disconnect halts the match and ignores late SubmitTurn frames"):
    val tick3: Tick = Tick(FirstTurnTick)
    val tick4: Tick = Tick(SecondTurnTick)
    val p1Cmd3: PlayerCommand =
      PlayerCommand(tick3, PlayerId(Player1Raw), CommandPayload.StopUnits(Vector(EntityId(1))))
    val p1Cmd4: PlayerCommand =
      PlayerCommand(tick4, PlayerId(Player1Raw), CommandPayload.StopUnits(Vector(EntityId(1))))

    for
      manager <- RoomManager.create[IO]()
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
      _ <- msgs1.set(Vector.empty)

      // P1 submits tick 3, then P2 disconnects before submitting tick 3
      _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick3, Vector(p1Cmd3), Some(MatchingStateHash)))
      _ <- manager.handleDisconnect(c2, DisconnectReason.ClientClosed)
      // Late in-flight turn submitted by P1 after P2 already disconnected
      _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick4, Vector(p1Cmd4), None))
      receivedByP1 <- msgs1.get
      recordedOpt <- manager.recordedMatch(code)
    yield
      assertEquals(
        receivedByP1,
        Vector(ServerMessage.PlayerDisconnected(PlayerId(Player2Raw), DisconnectReason.ClientClosed)),
      )
      assertEquals(recordedOpt.map(_.commandsByTick), Some(Map.empty[Tick, Vector[PlayerCommand]]))

  test("3-player mid-match disconnect drains ready turns without deadlocking, then halts when below 2 players"):
    val tick3: Tick = Tick(FirstTurnTick)
    val tick4: Tick = Tick(SecondTurnTick)
    val tick5: Tick = Tick(ThirdTurnTick)
    val p1Cmd3: PlayerCommand =
      PlayerCommand(tick3, PlayerId(Player1Raw), CommandPayload.StopUnits(Vector(EntityId(1))))
    val p2Cmd3: PlayerCommand =
      PlayerCommand(tick3, PlayerId(Player2Raw), CommandPayload.StopUnits(Vector(EntityId(2))))

    for
      manager <- RoomManager.create[IO]()
      (code, c1, msgs1, c2, msgs2, c3) <- startThreePlayerMatch(manager)

      // P1 and P2 submit ticks 3 and 4; waiting on P3
      _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick3, Vector(p1Cmd3), Some(MatchingStateHash)))
      _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick3, Vector(p2Cmd3), Some(MatchingStateHash)))
      _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
      _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
      beforeDisc <- msgs1.get
      _ = assertEquals(beforeDisc, Vector.empty)

      // P3 disconnects -> ticks 3 and 4 drain immediately for P1 and P2
      _ <- manager.handleDisconnect(c3, DisconnectReason.ClientClosed)
      afterP3Disc1 <- msgs1.get
      afterP3Disc2 <- msgs2.get
      expectedAfterP3 = Vector(
        ServerMessage.PlayerDisconnected(PlayerId(Player3Raw), DisconnectReason.ClientClosed),
        ServerMessage.TurnBundle(tick3, Vector(p1Cmd3, p2Cmd3)),
        ServerMessage.TurnBundle(tick4, Vector.empty),
      )
      _ = assertEquals(afterP3Disc1, expectedAfterP3)
      _ = assertEquals(afterP3Disc2, expectedAfterP3)

      // Now P2 disconnects (only P1 remains) -> match halts and ignores tick 5
      _ <- msgs1.set(Vector.empty)
      _ <- manager.handleDisconnect(c2, DisconnectReason.ClientClosed)
      _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick5, Vector.empty, None))
      afterP2Disc1 <- msgs1.get
      recordedOpt <- manager.recordedMatch(code)
    yield
      assertEquals(
        afterP2Disc1,
        Vector(ServerMessage.PlayerDisconnected(PlayerId(Player2Raw), DisconnectReason.ClientClosed)),
      )
      assertEquals(recordedOpt.map(_.commandsByTick), Some(Map(tick3 -> Vector(p1Cmd3, p2Cmd3))))

  test("3-player mid-match disconnect ignores stale pending stateHash from disconnected player"):
    val tick3: Tick = Tick(FirstTurnTick)

    for
      manager <- RoomManager.create[IO]()
      (_, c1, msgs1, c2, msgs2, c3) <- startThreePlayerMatch(manager)

      // P3 submits a divergent hash for tick 3, then disconnects before P1/P2 submit
      _ <- manager.handleMessage(c3, ClientMessage.SubmitTurn(tick3, Vector.empty, Some(DivergentStateHash)))
      _ <- manager.handleDisconnect(c3, DisconnectReason.ClientClosed)
      _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick3, Vector.empty, Some(MatchingStateHash)))
      _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick3, Vector.empty, Some(MatchingStateHash)))
      out1 <- msgs1.get
      out2 <- msgs2.get
      expected = Vector(
        ServerMessage.PlayerDisconnected(PlayerId(Player3Raw), DisconnectReason.ClientClosed),
        ServerMessage.TurnBundle(tick3, Vector.empty),
      )
    yield
      assertEquals(out1, expected)
      assertEquals(out2, expected)

  test("rejects non-positive turnTimeout and timeoutSweepInterval in RelaySettings"):
    intercept[IllegalArgumentException]:
      RelaySettings(turnTimeout = Duration.Zero)
    intercept[IllegalArgumentException]:
      RelaySettings(timeoutSweepInterval = Duration.Zero)

  test("1v1 turn timeout disconnects stalled player, closes its sink, and halts match"):
    val tick3: Tick = Tick(FirstTurnTick)
    val tick4: Tick = Tick(SecondTurnTick)
    val settings: RelaySettings = RelaySettings(turnTimeout = ShortTurnTimeout)

    TestControl.executeEmbed:
      for
        manager <- RoomManager.create[IO](settings)
        p1 <- recordingPeer
        p2 <- recordingPeer
        c1 <- manager.registerConnection(p1.sink)
        c2 <- manager.registerConnection(p2.sink)
        _ <- manager.handleMessage(c1, ClientMessage.Hello(ProtocolVersion.Current, "P1", RulesHash))
        _ <- manager.handleMessage(c2, ClientMessage.Hello(ProtocolVersion.Current, "P2", RulesHash))
        _ <- manager.handleMessage(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        out1 <- p1.messages.get
        code = out1.collectFirst:
          case ServerMessage.RoomCreated(rc, _) => rc
        .get
        _ <- manager.handleMessage(c2, ClientMessage.JoinRoom(code))
        _ <- manager.handleMessage(c1, ClientMessage.SetReady(true))
        _ <- manager.handleMessage(c2, ClientMessage.SetReady(true))
        _ <- p1.messages.set(Vector.empty)

        // P1 submits tick 3; P2 stalls
        _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick3, Vector.empty, None))
        _ <- IO.sleep(JustUnderTimeout)
        _ <- manager.sweepTimedOutTurns
        beforeTimeoutMsgs <- p1.messages.get
        p2ClosedBefore <- p2.closed.get
        _ = assertEquals(beforeTimeoutMsgs, Vector.empty)
        _ = assertEquals(p2ClosedBefore, false)

        // Advance past timeout -> P2 timed out, match halted
        _ <- IO.sleep(PastTimeoutStep)
        _ <- manager.sweepTimedOutTurns
        _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
        afterTimeoutMsgs <- p1.messages.get
        p1Closed <- p1.closed.get
        p2ClosedAfter <- p2.closed.get
      yield
        assertEquals(
          afterTimeoutMsgs,
          Vector(ServerMessage.PlayerDisconnected(PlayerId(Player2Raw), DisconnectReason.TurnTimeout)),
        )
        assertEquals(p1Closed, false)
        assertEquals(p2ClosedAfter, true)

  test("advancing turns resets the turn-timeout clock so active matches never time out"):
    val tick3: Tick = Tick(FirstTurnTick)
    val tick4: Tick = Tick(SecondTurnTick)
    val tick5: Tick = Tick(ThirdTurnTick)
    val settings: RelaySettings = RelaySettings(turnTimeout = ShortTurnTimeout)

    TestControl.executeEmbed:
      for
        manager <- RoomManager.create[IO](settings)
        p1 <- recordingPeer
        p2 <- recordingPeer
        c1 <- manager.registerConnection(p1.sink)
        c2 <- manager.registerConnection(p2.sink)
        _ <- manager.handleMessage(c1, ClientMessage.Hello(ProtocolVersion.Current, "P1", RulesHash))
        _ <- manager.handleMessage(c2, ClientMessage.Hello(ProtocolVersion.Current, "P2", RulesHash))
        _ <- manager.handleMessage(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        out1 <- p1.messages.get
        code = out1.collectFirst:
          case ServerMessage.RoomCreated(rc, _) => rc
        .get
        _ <- manager.handleMessage(c2, ClientMessage.JoinRoom(code))
        _ <- manager.handleMessage(c1, ClientMessage.SetReady(true))
        _ <- manager.handleMessage(c2, ClientMessage.SetReady(true))
        _ <- p1.messages.set(Vector.empty)

        // Advance turns every 5s (total 15s > 10s turnTimeout)
        _ <- IO.sleep(HalfTurnTimeout)
        _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick3, Vector.empty, None))
        _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick3, Vector.empty, None))
        _ <- manager.sweepTimedOutTurns

        _ <- IO.sleep(HalfTurnTimeout)
        _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
        _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
        _ <- manager.sweepTimedOutTurns

        _ <- IO.sleep(HalfTurnTimeout)
        _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick5, Vector.empty, None))
        _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick5, Vector.empty, None))
        _ <- manager.sweepTimedOutTurns

        msgs1 <- p1.messages.get
        p1Closed <- p1.closed.get
        p2Closed <- p2.closed.get
      yield
        assertEquals(
          msgs1,
          Vector(
            ServerMessage.TurnBundle(tick3, Vector.empty),
            ServerMessage.TurnBundle(tick4, Vector.empty),
            ServerMessage.TurnBundle(tick5, Vector.empty),
          ),
        )
        assertEquals(p1Closed, false)
        assertEquals(p2Closed, false)

  test("3-player turn timeout drops stalled player and immediately drains ready turns"):
    val tick3: Tick = Tick(FirstTurnTick)
    val p1Cmd3: PlayerCommand =
      PlayerCommand(tick3, PlayerId(Player1Raw), CommandPayload.StopUnits(Vector(EntityId(1))))
    val p2Cmd3: PlayerCommand =
      PlayerCommand(tick3, PlayerId(Player2Raw), CommandPayload.StopUnits(Vector(EntityId(2))))
    val settings: RelaySettings = RelaySettings(turnTimeout = ShortTurnTimeout)

    TestControl.executeEmbed:
      for
        manager <- RoomManager.create[IO](settings)
        p1 <- recordingPeer
        p2 <- recordingPeer
        p3 <- recordingPeer
        c1 <- manager.registerConnection(p1.sink)
        c2 <- manager.registerConnection(p2.sink)
        c3 <- manager.registerConnection(p3.sink)
        _ <- manager.handleMessage(c1, ClientMessage.Hello(ProtocolVersion.Current, "P1", RulesHash))
        _ <- manager.handleMessage(c2, ClientMessage.Hello(ProtocolVersion.Current, "P2", RulesHash))
        _ <- manager.handleMessage(c3, ClientMessage.Hello(ProtocolVersion.Current, "P3", RulesHash))
        _ <- manager.handleMessage(c1, ClientMessage.CreateRoom(ScenarioId, ThreePlayers))
        out1 <- p1.messages.get
        code = out1.collectFirst:
          case ServerMessage.RoomCreated(rc, _) => rc
        .get
        _ <- manager.handleMessage(c2, ClientMessage.JoinRoom(code))
        _ <- manager.handleMessage(c3, ClientMessage.JoinRoom(code))
        _ <- manager.handleMessage(c1, ClientMessage.SetReady(true))
        _ <- manager.handleMessage(c2, ClientMessage.SetReady(true))
        _ <- manager.handleMessage(c3, ClientMessage.SetReady(true))
        _ <- p1.messages.set(Vector.empty)
        _ <- p2.messages.set(Vector.empty)

        _ <- manager.handleMessage(c1, ClientMessage.SubmitTurn(tick3, Vector(p1Cmd3), None))
        _ <- manager.handleMessage(c2, ClientMessage.SubmitTurn(tick3, Vector(p2Cmd3), None))
        _ <- IO.sleep(ShortTurnTimeout)
        _ <- manager.sweepTimedOutTurns
        out1After <- p1.messages.get
        out2After <- p2.messages.get
        p3Closed <- p3.closed.get
        expected = Vector(
          ServerMessage.PlayerDisconnected(PlayerId(Player3Raw), DisconnectReason.TurnTimeout),
          ServerMessage.TurnBundle(tick3, Vector(p1Cmd3, p2Cmd3)),
        )
      yield
        assertEquals(out1After, expected)
        assertEquals(out2After, expected)
        assertEquals(p3Closed, true)

  test("simultaneous stall by all players closes all sinks and archives/evicts the room"):
    val settings: RelaySettings = RelaySettings(
      maxCompletedRecordedMatches = ZeroRetained,
      turnTimeout = ShortTurnTimeout,
    )

    TestControl.executeEmbed:
      for
        manager <- RoomManager.create[IO](settings)
        p1 <- recordingPeer
        p2 <- recordingPeer
        c1 <- manager.registerConnection(p1.sink)
        c2 <- manager.registerConnection(p2.sink)
        _ <- manager.handleMessage(c1, ClientMessage.Hello(ProtocolVersion.Current, "P1", RulesHash))
        _ <- manager.handleMessage(c2, ClientMessage.Hello(ProtocolVersion.Current, "P2", RulesHash))
        _ <- manager.handleMessage(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        out1 <- p1.messages.get
        code = out1.collectFirst:
          case ServerMessage.RoomCreated(rc, _) => rc
        .get
        _ <- manager.handleMessage(c2, ClientMessage.JoinRoom(code))
        _ <- manager.handleMessage(c1, ClientMessage.SetReady(true))
        _ <- manager.handleMessage(c2, ClientMessage.SetReady(true))

        // Neither player submits tick 3 before timeout
        _ <- IO.sleep(ShortTurnTimeout)
        _ <- manager.sweepTimedOutTurns
        p1Closed <- p1.closed.get
        p2Closed <- p2.closed.get
        rec <- manager.recordedMatch(code)
        count <- manager.recordedMatchCount
      yield
        assertEquals(p1Closed, true)
        assertEquals(p2Closed, true)
        assertEquals(rec, None)
        assertEquals(count, ZeroRetained)

end RoomManagerSuite
