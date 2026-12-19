package bluesky.server

import bluesky.protocol.{ DisconnectReason, ReplayCodec, ServerMessage }
import bluesky.transport.FramedSocket
import cats.effect.{ Async, Deferred, Ref, Resource }
import cats.effect.std.{ Queue, Supervisor }
import cats.effect.syntax.monadCancel.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import com.comcast.ip4s.{ Host, Port, SocketAddress, host, port }
import fs2.io.net.{ Network, Socket, SocketOption }
import java.nio.file.{ Files, Path }
import java.time.{ Instant, ZoneOffset }
import java.time.format.DateTimeFormatter

/** Startup configuration for the headless TCP Lightweight Relay Server. */
final case class RelayServerConfig(
  host: Host = RelayServerConfig.DefaultHost,
  port: Port = RelayServerConfig.DefaultPort,
  settings: RelaySettings = RelaySettings(),
  replayDir: Option[Path] = None,
)

object RelayServerConfig:
  val DefaultHost: Host = host"0.0.0.0"
  val DefaultPort: Port = port"7777"
end RelayServerConfig

/** Handle to a running Relay Server bound to a concrete local `SocketAddress`. */
final case class BoundRelayServer[F[_]](
  address: SocketAddress[Host],
  manager: RoomManager[F],
)

/** Headless, lock-free Cats Effect 3 + `fs2-io` TCP (`TCP_NODELAY`) Lightweight Relay Server. */
object RelayServer:
  private inline val CodecErrorCode = 100
  private inline val MaxConcurrentClients = 1024
  private val TimestampFormatter: DateTimeFormatter =
    DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss").nn.withZone(ZoneOffset.UTC).nn

  /** Starts the Relay Server inside a structured-concurrency `Resource`.
    *
    * Releasing the `Resource` closes the listening socket and cleanly cancels all client fibers.
    */
  def resource[F[_]: { Async as async, Network as network }](
    config: RelayServerConfig = RelayServerConfig(),
  ): Resource[F, BoundRelayServer[F]] =
    val archiveHandler: Option[RecordedMatch => F[Unit]] =
      config.replayDir.map(dir => recorded => saveRecordedMatch[F](dir, recorded).handleError(_ => ()))

    for
      manager <- Resource.eval(RoomManager.create[F](config.settings, onMatchArchivedOpt = archiveHandler))
      supervisor <- Supervisor[F](await = false)
      bound <- network.serverResource(
        address = Some(config.host),
        port = Some(config.port),
        options = List(SocketOption.noDelay(true)),
      )
      (boundAddress, clientStream) = bound
      _ <- Resource.eval:
        supervisor.supervise:
          (async.sleep(config.settings.timeoutSweepInterval) >> manager.sweepTimedOutTurns).foreverM
      _ <- Resource.eval:
        supervisor.supervise:
          clientStream
            .map(socket => handleClient(socket, manager))
            .parJoin(MaxConcurrentClients)
            .compile
            .drain
    yield BoundRelayServer(boundAddress, manager)
  end resource

  private def handleClient[F[_]: { Async as async }](
    socket: Socket[F],
    manager: RoomManager[F],
  ): fs2.Stream[F, Unit] =
    fs2.Stream.eval:
      for
        outbound <- Queue.unbounded[F, Option[ServerMessage]]
        kicked <- Deferred[F, Unit]
        reasonRef <- Ref.of[F, DisconnectReason](DisconnectReason.ClientClosed)
        sink: ClientSink[F] = new ClientSink[F]:
          override def send(message: ServerMessage): F[Unit] = outbound.offer(Some(message))
          override def close: F[Unit] = kicked.complete(()).void
        connId <- manager.registerConnection(sink)
        _ <- runClientSession(socket, connId, outbound, kicked, reasonRef, manager)
          .guarantee:
            reasonRef.get.flatMap(reason => manager.handleDisconnect(connId, reason))
      yield ()
  end handleClient

  private def runClientSession[F[_]: { Async as async }](
    socket: Socket[F],
    connId: ConnectionId,
    outbound: Queue[F, Option[ServerMessage]],
    kicked: Deferred[F, Unit],
    reasonRef: Ref[F, DisconnectReason],
    manager: RoomManager[F],
  ): F[Unit] =
    def writeLoop: F[Unit] =
      outbound.take.flatMap:
        case None =>
          async.unit
        case Some(msg) =>
          FramedSocket.writeServerMessage(socket, msg) >> writeLoop
    end writeLoop

    def readLoop: F[Unit] =
      FramedSocket.readClientMessage(socket).flatMap:
        case None =>
          async.unit
        case Some(Left(codecErr)) =>
          reasonRef.set(DisconnectReason.ProtocolError) >>
            outbound.offer(Some(ServerMessage.ProtocolError(CodecErrorCode, codecErr.message)))
        case Some(Right(msg)) =>
          manager.handleMessage(connId, msg) >> readLoop
    end readLoop

    val managedWriter: Resource[F, Unit] =
      Resource.make(async.start(writeLoop.handleError(_ => ())))(fiber => outbound.offer(None) >> fiber.join.void).void

    managedWriter.use(_ => async.race(readLoop.handleError(_ => ()), kicked.get).void)
  end runClientSession

  private def saveRecordedMatch[F[_]: { Async as async }](dir: Path, recorded: RecordedMatch): F[Unit] =
    val bytes: Array[Byte] = ReplayCodec.encode(recorded.toReplayFile)
    async.blocking:
      val ts: String = TimestampFormatter.format(Instant.now()).nn
      val safeScenario: String = recorded.scenarioId.replaceAll("[^A-Za-z0-9_-]", "_").nn
      val safeRoom: String = recorded.roomCode.value.replaceAll("[^A-Za-z0-9_-]", "_").nn
      val fileName: String = s"$ts-$safeScenario-$safeRoom${ReplayCodec.FileExtension}"
      Files.createDirectories(dir)
      Files.write(dir.resolve(fileName).nn, bytes)
      ()
  end saveRecordedMatch

end RelayServer
