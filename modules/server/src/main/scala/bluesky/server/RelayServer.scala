package bluesky.server

import bluesky.protocol.{ DisconnectReason, ServerMessage }
import bluesky.transport.FramedSocket
import cats.effect.{ Async, Deferred, Ref, Resource }
import cats.effect.std.{ Queue, Supervisor }
import cats.effect.syntax.monadCancel.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import com.comcast.ip4s.{ Host, Port, SocketAddress, host, port }
import fs2.io.net.{ Network, Socket, SocketOption }

/** Startup configuration for the headless TCP Lightweight Relay Server. */
final case class RelayServerConfig(
  host: Host = RelayServerConfig.DefaultHost,
  port: Port = RelayServerConfig.DefaultPort,
  settings: RelaySettings = RelaySettings(),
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

  /** Starts the Relay Server inside a structured-concurrency `Resource`.
    *
    * Releasing the `Resource` closes the listening socket and cleanly cancels all client fibers.
    */
  def resource[F[_]: { Async as async, Network as network }](
    config: RelayServerConfig = RelayServerConfig(),
  ): Resource[F, BoundRelayServer[F]] =
    for
      manager <- Resource.eval(RoomManager.create[F](config.settings))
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

end RelayServer
