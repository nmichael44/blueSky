package bluesky.server

import bluesky.core.math.Vec2
import bluesky.core.model.{ EntityId, PlayerId, Tick, UnitOrder }
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.protocol.*
import bluesky.transport.FramedSocket
import cats.effect.{ IO, Resource }
import cats.syntax.apply.*
import com.comcast.ip4s.{ Host, SocketAddress, host, port }
import fs2.io.net.{ Network, Socket, SocketOption }
import java.nio.file.{ Files, Path }
import munit.CatsEffectSuite
import scala.concurrent.duration.DurationLong
import scala.jdk.CollectionConverters.*

final class RelayServerSuite extends CatsEffectSuite:
  private inline val ScenarioId = "skirmish-64x64"
  private inline val RulesHash = 0x1234abcd5678ef01L
  private inline val WrongRulesHash = 0x9999999999999999L
  private inline val WrongProtocolVersion = 999
  private inline val InputDelay = 3
  private inline val HashInterval = 20
  private inline val TwoPlayers = 2
  private inline val MatchingStateHash = 0xdeadbeefcafebabeL
  private inline val DivergentStateHash = 0x1111222233334444L
  private inline val PingNonce = 7777L
  private inline val FastTurnTimeoutMillis = 150L
  private inline val FastSweepMillis = 30L

  private val loopbackConfig: RelayServerConfig = RelayServerConfig(
    host = host"127.0.0.1",
    port = port"0",
    settings = RelaySettings(inputDelayTicks = InputDelay, hashIntervalTicks = HashInterval),
  )

  private def connect(address: SocketAddress[Host]): Resource[IO, Socket[IO]] =
    Network[IO].client(address, options = List(SocketOption.noDelay(true)))
  end connect

  private def send(socket: Socket[IO], msg: ClientMessage): IO[Unit] =
    FramedSocket.writeClientMessage(socket, msg)
  end send

  private def expectServer(socket: Socket[IO]): IO[ServerMessage] =
    FramedSocket.readServerMessage(socket).flatMap:
      case Some(Right(msg)) => IO.pure(msg)
      case Some(Left(err))  => IO.raiseError(AssertionError(s"Unexpected codec error: ${err.message}"))
      case None             => IO.raiseError(AssertionError("Unexpected EOF from server"))
  end expectServer

  private def handshake(socket: Socket[IO], name: String, rulesHash: Long = RulesHash): IO[Unit] =
    for
      _ <- send(socket, ClientMessage.Hello(ProtocolVersion.Current, name, rulesHash))
      welcome <- expectServer(socket)
    yield assertEquals(welcome, ServerMessage.Welcome(ProtocolVersion.Current))
  end handshake

  test("full 1v1 room lobby, MatchStart, lookahead turns, anti-spoofing, and server-side RecordedMatch"):
    val resources =
      for
        bound <- RelayServer.resource[IO](loopbackConfig)
        c1 <- connect(bound.address)
        c2 <- connect(bound.address)
      yield (bound, c1, c2)

    resources.use: (bound, c1, c2) =>
      val tick3: Tick = Tick(InputDelay.toLong)
      val tick4: Tick = tick3.next
      val moveOrder: UnitOrder = UnitOrder.MoveTo(Vec2.fromInts(10, 12))
      val p1Cmd: PlayerCommand =
        PlayerCommand(tick3, PlayerId(1), CommandPayload.IssueOrder(Vector(EntityId(1)), moveOrder, queued = false))
      // Player 2 attempts to spoof PlayerId(1) and a bogus tick
      val spoofedP2Cmd: PlayerCommand =
        PlayerCommand(Tick(999L), PlayerId(1), CommandPayload.StopUnits(Vector(EntityId(2))))
      val expectedSanitizedP2Cmd: PlayerCommand =
        PlayerCommand(tick3, PlayerId(2), CommandPayload.StopUnits(Vector(EntityId(2))))

      for
        _ <- handshake(c1, "Alice")
        _ <- handshake(c2, "Bob")

        // Ping / Pong check
        _ <- send(c1, ClientMessage.Ping(PingNonce))
        pong <- expectServer(c1)
        _ = assertEquals(pong, ServerMessage.Pong(PingNonce))

        // Alice creates room
        _ <- send(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        created <- expectServer(c1)
        roomCode = created.asInstanceOf[ServerMessage.RoomCreated].roomCode
        _ = assertEquals(created.asInstanceOf[ServerMessage.RoomCreated].assignedPlayerId, PlayerId(1))
        _ <- expectServer(c1) // RoomUpdated (1 slot)

        // Bob joins room
        _ <- send(c2, ClientMessage.JoinRoom(roomCode))
        u1 <- expectServer(c1)
        u2 <- expectServer(c2)
        _ = assertEquals(u1, u2)
        _ = assertEquals(u1.asInstanceOf[ServerMessage.RoomUpdated].slots.size, TwoPlayers)

        // Both ready up -> MatchStart
        _ <- send(c1, ClientMessage.SetReady(true))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- send(c2, ClientMessage.SetReady(true))
        _ <- expectServer(c1) // RoomUpdated (both ready)
        _ <- expectServer(c2)
        start1 <- expectServer(c1)
        start2 <- expectServer(c2)
        ms1 = start1.asInstanceOf[ServerMessage.MatchStart]
        ms2 = start2.asInstanceOf[ServerMessage.MatchStart]
        _ = assertEquals(ms1.seed, ms2.seed)
        _ = assertEquals(ms1.rulesHash, RulesHash)
        _ = assertEquals(ms1.assignedPlayerId, PlayerId(1))
        _ = assertEquals(ms2.assignedPlayerId, PlayerId(2))
        _ = assertEquals(ms1.playerIds, Vector(PlayerId(1), PlayerId(2)))

        // Alice submits tick 3 AND lookahead tick 4 before Bob submits tick 3
        _ <- send(c1, ClientMessage.SubmitTurn(tick3, Vector(p1Cmd), Some(MatchingStateHash)))
        _ <- send(c1, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
        // Bob submits tick 3 with spoofed PlayerId(1)
        _ <- send(c2, ClientMessage.SubmitTurn(tick3, Vector(spoofedP2Cmd), Some(MatchingStateHash)))

        b1t3 <- expectServer(c1)
        b2t3 <- expectServer(c2)
        expectedBundle3 = ServerMessage.TurnBundle(tick3, Vector(p1Cmd, expectedSanitizedP2Cmd))
        _ = assertEquals(b1t3, expectedBundle3)
        _ = assertEquals(b2t3, expectedBundle3)

        // Bob submits tick 4 -> triggers buffered tick 4 immediately
        _ <- send(c2, ClientMessage.SubmitTurn(tick4, Vector.empty, None))
        b1t4 <- expectServer(c1)
        b2t4 <- expectServer(c2)
        _ = assertEquals(b1t4, ServerMessage.TurnBundle(tick4, Vector.empty))
        _ = assertEquals(b2t4, ServerMessage.TurnBundle(tick4, Vector.empty))

        // Verify server-side RecordedMatch captured tick 3 commands and omitted empty tick 4
        recordedOpt <- bound.manager.recordedMatch(roomCode)
        _ = assert(recordedOpt.isDefined)
        recorded = recordedOpt.get
        _ = assertEquals(recorded.seed, ms1.seed)
        _ = assertEquals(recorded.commandsByTick, Map(tick3 -> Vector(p1Cmd, expectedSanitizedP2Cmd)))
      yield ()

  test("rejects protocol version mismatch and rulesHash mismatch"):
    val resources =
      for
        bound <- RelayServer.resource[IO](loopbackConfig)
        badVer <- connect(bound.address)
        hostClient <- connect(bound.address)
        badRules <- connect(bound.address)
      yield (badVer, hostClient, badRules)

    resources.use: (badVer, hostClient, badRules) =>
      for
        _ <- send(badVer, ClientMessage.Hello(WrongProtocolVersion, "OldClient", RulesHash))
        verErr <- expectServer(badVer)
        _ = assertEquals(verErr.asInstanceOf[ServerMessage.ProtocolError].code, ErrorCodes.ProtocolVersionMismatch)

        _ <- handshake(hostClient, "Host", RulesHash)
        _ <- send(hostClient, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        created <- expectServer(hostClient)
        roomCode = created.asInstanceOf[ServerMessage.RoomCreated].roomCode
        _ <- expectServer(hostClient)

        _ <- handshake(badRules, "ModdedClient", WrongRulesHash)
        _ <- send(badRules, ClientMessage.JoinRoom(roomCode))
        rulesErr <- expectServer(badRules)
        _ = assertEquals(rulesErr.asInstanceOf[ServerMessage.ProtocolError].code, ErrorCodes.RulesHashMismatch)
      yield ()

  test("broadcasts DesyncDetected when players submit divergent state hashes"):
    val resources =
      for
        bound <- RelayServer.resource[IO](loopbackConfig)
        c1 <- connect(bound.address)
        c2 <- connect(bound.address)
      yield (c1, c2)

    resources.use: (c1, c2) =>
      val tick3: Tick = Tick(InputDelay.toLong)
      for
        _ <- handshake(c1, "P1")
        _ <- handshake(c2, "P2")
        _ <- send(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        created <- expectServer(c1)
        roomCode = created.asInstanceOf[ServerMessage.RoomCreated].roomCode
        _ <- expectServer(c1)
        _ <- send(c2, ClientMessage.JoinRoom(roomCode))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- send(c1, ClientMessage.SetReady(true))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- send(c2, ClientMessage.SetReady(true))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- expectServer(c1) // MatchStart
        _ <- expectServer(c2) // MatchStart

        _ <- send(c1, ClientMessage.SubmitTurn(tick3, Vector.empty, Some(MatchingStateHash)))
        _ <- send(c2, ClientMessage.SubmitTurn(tick3, Vector.empty, Some(DivergentStateHash)))

        d1 <- expectServer(c1)
        d2 <- expectServer(c2)
        expected = ServerMessage.DesyncDetected(
          tick3,
          Vector((PlayerId(1), MatchingStateHash), (PlayerId(2), DivergentStateHash)),
        )
        _ = assertEquals(d1, expected)
        _ = assertEquals(d2, expected)
      yield ()

  test("notifies remaining player on disconnect while concurrent rooms stay isolated"):
    RelayServer.resource[IO](loopbackConfig).use: bound =>
      connect(bound.address).use: roomA1 =>
        connect(bound.address).use: roomB1 =>
          connect(bound.address).use: roomB2 =>
            for
              _ <- handshake(roomA1, "A1")
              _ <- send(roomA1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
              createdA <- expectServer(roomA1)
              codeA = createdA.asInstanceOf[ServerMessage.RoomCreated].roomCode
              _ <- expectServer(roomA1)

              // Start Room B concurrently
              _ <- handshake(roomB1, "B1")
              _ <- handshake(roomB2, "B2")
              _ <- send(roomB1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
              createdB <- expectServer(roomB1)
              codeB = createdB.asInstanceOf[ServerMessage.RoomCreated].roomCode
              _ <- expectServer(roomB1)
              _ <- send(roomB2, ClientMessage.JoinRoom(codeB))
              _ <- expectServer(roomB1)
              _ <- expectServer(roomB2)

              // Player A2 joins Room A and then closes its socket
              _ <- connect(bound.address).use: roomA2 =>
                for
                  _ <- handshake(roomA2, "A2")
                  _ <- send(roomA2, ClientMessage.JoinRoom(codeA))
                  _ <- expectServer(roomA1)
                  _ <- expectServer(roomA2)
                yield ()

              // Room A1 receives PlayerDisconnected for PlayerId(2)
              disc <- expectServer(roomA1)
              _ = assertEquals(disc, ServerMessage.PlayerDisconnected(PlayerId(2), DisconnectReason.ClientClosed))

              // Room B continues unaffected
              _ <- send(roomB1, ClientMessage.Ping(PingNonce))
              pongB <- expectServer(roomB1)
              _ = assertEquals(pongB, ServerMessage.Pong(PingNonce))
            yield ()

  test("watchdog disconnects a silently stalled TCP peer with TurnTimeout and closes its socket"):
    val fastTimeoutConfig: RelayServerConfig = RelayServerConfig(
      host = host"127.0.0.1",
      port = port"0",
      settings = RelaySettings(
        inputDelayTicks = InputDelay,
        hashIntervalTicks = HashInterval,
        turnTimeout = FastTurnTimeoutMillis.millis,
        timeoutSweepInterval = FastSweepMillis.millis,
      ),
    )

    val resources =
      for
        bound <- RelayServer.resource[IO](fastTimeoutConfig)
        c1 <- connect(bound.address)
        c2 <- connect(bound.address)
      yield (c1, c2)

    resources.use: (c1, c2) =>
      val tick3: Tick = Tick(InputDelay.toLong)
      for
        _ <- handshake(c1, "ActivePlayer")
        _ <- handshake(c2, "FrozenPlayer")
        _ <- send(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
        created <- expectServer(c1)
        roomCode = created.asInstanceOf[ServerMessage.RoomCreated].roomCode
        _ <- expectServer(c1)
        _ <- send(c2, ClientMessage.JoinRoom(roomCode))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- send(c1, ClientMessage.SetReady(true))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- send(c2, ClientMessage.SetReady(true))
        _ <- expectServer(c1)
        _ <- expectServer(c2)
        _ <- expectServer(c1) // MatchStart
        _ <- expectServer(c2) // MatchStart

        // P1 submits tick 3; P2 keeps socket open silently without sending anything
        _ <- send(c1, ClientMessage.SubmitTurn(tick3, Vector.empty, None))
        disc <- expectServer(c1)
        frozenRead <- FramedSocket.readServerMessage(c2)
      yield
        assertEquals(disc, ServerMessage.PlayerDisconnected(PlayerId(2), DisconnectReason.TurnTimeout))
        assertEquals(frozenRead, None)

  test("server disables replay saving by default and writes .bsrep only when replayDir is configured"):
    assertEquals(RelayServerConfig().replayDir, None)

    def listDir(dir: Path): IO[List[Path]] =
      Resource
        .fromAutoCloseable(IO.blocking(Files.list(dir).nn))
        .use(s => IO.blocking(s.iterator().nn.asScala.toList))
    end listDir

    val tempDirRes: Resource[IO, Path] =
      Resource.make(IO.blocking(Files.createTempDirectory("bluesky-server-replay-test").nn)): dir =>
        listDir(dir).flatMap(paths => IO.blocking(paths.foreach(Files.deleteIfExists))) >>
          IO.blocking(Files.deleteIfExists(dir)).void

    tempDirRes.use: dir =>
      val cfg: RelayServerConfig = RelayServerConfig(
        host = host"127.0.0.1",
        port = port"0",
        settings = RelaySettings(inputDelayTicks = InputDelay, hashIntervalTicks = HashInterval),
        replayDir = Some(dir),
      )

      val moveOrder: UnitOrder = UnitOrder.MoveTo(Vec2.fromInts(10, 12))
      val tick3: Tick = Tick(InputDelay.toLong)
      val p1Cmd: PlayerCommand =
        PlayerCommand(tick3, PlayerId(1), CommandPayload.IssueOrder(Vector(EntityId(1)), moveOrder, queued = false))

      RelayServer.resource[IO](cfg).use: bound =>
        for
          roomCode <- (connect(bound.address), connect(bound.address)).tupled.use: (c1, c2) =>
            for
              _ <- handshake(c1, "Alice")
              _ <- handshake(c2, "Bob")
              _ <- send(c1, ClientMessage.CreateRoom(ScenarioId, TwoPlayers))
              created <- expectServer(c1)
              code = created.asInstanceOf[ServerMessage.RoomCreated].roomCode
              _ <- expectServer(c1)
              _ <- send(c2, ClientMessage.JoinRoom(code))
              _ <- expectServer(c1)
              _ <- expectServer(c2)
              _ <- send(c1, ClientMessage.SetReady(true))
              _ <- expectServer(c1)
              _ <- expectServer(c2)
              _ <- send(c2, ClientMessage.SetReady(true))
              _ <- expectServer(c1)
              _ <- expectServer(c2)
              _ <- expectServer(c1) // MatchStart
              _ <- expectServer(c2) // MatchStart
              _ <- send(c1, ClientMessage.SubmitTurn(tick3, Vector(p1Cmd), None))
              _ <- send(c2, ClientMessage.SubmitTurn(tick3, Vector.empty, None))
              _ <- expectServer(c1) // TurnBundle
              _ <- expectServer(c2) // TurnBundle
            yield code
          files <-
            def waitForFiles(attemptsLeft: Int): IO[List[Path]] =
              listDir(dir).flatMap: found =>
                if found.nonEmpty || attemptsLeft <= 0 then IO.pure(found)
                else IO.sleep(25.millis) >> waitForFiles(attemptsLeft - 1)
            end waitForFiles
            waitForFiles(40)
          _ = assertEquals(files.size, 1)
          _ = assert(files.head.getFileName.toString.endsWith(ReplayCodec.FileExtension))
          rawBytes <- IO.blocking(Files.readAllBytes(files.head).nn)
          decoded = ReplayCodec.decode(rawBytes)
          recordedOpt <- bound.manager.recordedMatch(roomCode)
        yield
          assert(recordedOpt.isDefined)
          assertEquals(decoded, Right(recordedOpt.get.toReplayFile))

end RelayServerSuite
