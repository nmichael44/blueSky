package bluesky.engine

import bluesky.core.model.{ GameState, Tick }
import bluesky.core.sim.{ PlayerCommand, StateHash }
import bluesky.protocol.*
import cats.effect.{ Async, Deferred, Ref, Resource }
import cats.effect.std.{ Queue, Supervisor }
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import com.comcast.ip4s.{ Host, SocketAddress }
import fs2.concurrent.SignallingRef
import fs2.io.net.{ Network, Socket, SocketOption }
import scala.annotation.switch

/** Lockstep network `CommandSource[F]` backed by a TCP (`TCP_NODELAY`) connection to a Lightweight Relay Server.
  *
  * Pre-seeds empty turns `0 .. inputDelayTicks - 1`, buffers local player commands for `tick + inputDelayTicks`,
  * attaches periodic `StateHash` checksums every `hashIntervalTicks`, and semantically suspends the simulation
  * fiber (without busy-waiting) whenever a remote `TurnBundle` has not yet arrived.
  */
final class NetworkCommandSource[F[_]: { Async as async }] private (
  val session: MatchSessionInfo,
  val status: SignallingRef[F, NetworkStatus],
  outbound: Queue[F, Option[ClientMessage]],
  stateRef: Ref[F, NetworkCommandSource.LockstepState[F]],
) extends CommandSource[F]:
  import NetworkCommandSource.*

  /** Enqueues a local player command to be sent on the next outgoing lockstep turn. */
  def submit(command: PlayerCommand): F[Unit] =
    val owned: PlayerCommand = command.copy(playerId = session.localPlayerId)
    stateRef.update(st => st.copy(localCommands = st.localCommands :+ owned))
  end submit

  /** Hook for `SimulationEngine` to record a deterministic `StateHash` every `hashIntervalTicks`. */
  def onStateAdvanced(state: GameState): F[Unit] =
    val shouldHash: Boolean =
      session.hashIntervalTicks > ZeroInt &&
        state.tick.value > ZeroLong &&
        (state.tick.value % session.hashIntervalTicks.toLong) == ZeroLong
    if shouldHash then
      val hash: Long = StateHash.compute(state)
      stateRef.update(_.copy(pendingStateHash = Some(hash)))
    else async.unit
  end onStateAdvanced

  override def commandsForTick(tick: Tick): F[Vector[PlayerCommand]] =
    val outgoingTick: Tick = Tick(tick.value + session.inputDelayTicks.toLong)
    for
      drained <- stateRef.modify: st =>
        val cmds: Vector[PlayerCommand] = st.localCommands.map(_.copy(tick = outgoingTick))
        val hash: Option[Long] = st.pendingStateHash
        (st.copy(localCommands = Vector.empty, pendingStateHash = None), (cmds, hash, st.terminated))
      (localCmds, stateHashOpt, alreadyTerminated) = drained
      _ <- alreadyTerminated match
        case Some(termStatus) => async.raiseError[Unit](NetworkMatchTerminated(termStatus))
        case None             => outbound.offer(Some(ClientMessage.SubmitTurn(outgoingTick, localCmds, stateHashOpt)))
      commands <- awaitTurnBundle(tick)
    yield commands
  end commandsForTick

  private def awaitTurnBundle(tick: Tick): F[Vector[PlayerCommand]] =
    Deferred[F, Either[NetworkStatus, Vector[PlayerCommand]]].flatMap: deferred =>
      stateRef
        .modify: st =>
          st.terminated match
            case Some(termStatus) =>
              (st, WaitOutcome.Failed(termStatus))
            case None =>
              st.receivedBundles.get(tick) match
                case Some(cmds) =>
                  (st.copy(receivedBundles = st.receivedBundles - tick), WaitOutcome.Ready(cmds))
                case None =>
                  (st.copy(waiters = st.waiters.updated(tick, deferred)), WaitOutcome.Suspend(deferred))
        .flatMap: outcome =>
          (outcome.tag: @switch) match
            case WaitOutcome.TagReady =>
              val cmds: Vector[PlayerCommand] = outcome.asInstanceOf[WaitOutcome.Ready].commands
              setNonTerminalStatus(NetworkStatus.Running).as(cmds)
            case WaitOutcome.TagFailed =>
              val term: NetworkStatus = outcome.asInstanceOf[WaitOutcome.Failed].status
              async.raiseError(NetworkMatchTerminated(term))
            case WaitOutcome.TagSuspend =>
              val d: Deferred[F, Either[NetworkStatus, Vector[PlayerCommand]]] =
                outcome.asInstanceOf[WaitOutcome.Suspend[F]].deferred
              for
                _ <- setNonTerminalStatus(NetworkStatus.WaitingForTurn(tick))
                res <- d.get
                cmds <- res match
                  case Right(c)   => setNonTerminalStatus(NetworkStatus.Running).as(c)
                  case Left(term) => async.raiseError[Vector[PlayerCommand]](NetworkMatchTerminated(term))
              yield cmds
            case other =>
              async.raiseError(IllegalStateException(s"Unhandled WaitOutcome tag: $other"))
  end awaitTurnBundle

  private[engine] def handleServerMessage(message: ServerMessage): F[Boolean] =
    (message.tag: @switch) match
      case ServerMessage.TagTurnBundle =>
        val bundle: ServerMessage.TurnBundle = message.asInstanceOf[ServerMessage.TurnBundle]
        deliverTurnBundle(bundle.tick, bundle.commands).as(true)

      case ServerMessage.TagDesyncDetected =>
        val desync: ServerMessage.DesyncDetected = message.asInstanceOf[ServerMessage.DesyncDetected]
        terminate(NetworkStatus.Desynced(desync.tick, desync.hashesByPlayer)).as(false)

      case ServerMessage.TagPlayerDisconnected =>
        val disc: ServerMessage.PlayerDisconnected = message.asInstanceOf[ServerMessage.PlayerDisconnected]
        terminate(NetworkStatus.Disconnected(s"Player ${disc.playerId.value} disconnected (${disc.reason})")).as(false)

      case ServerMessage.TagProtocolError =>
        val err: ServerMessage.ProtocolError = message.asInstanceOf[ServerMessage.ProtocolError]
        terminate(NetworkStatus.Disconnected(s"Protocol error ${err.code}: ${err.message}")).as(false)

      case ServerMessage.TagPong | ServerMessage.TagRoomUpdated | ServerMessage.TagWelcome |
          ServerMessage.TagRoomCreated | ServerMessage.TagMatchStart =>
        async.pure(true)

      case other =>
        terminate(NetworkStatus.Disconnected(s"Unexpected ServerMessage tag: $other")).as(false)
  end handleServerMessage

  private def setNonTerminalStatus(next: NetworkStatus): F[Unit] =
    status.update: current =>
      if current.tag == NetworkStatus.TagDesynced || current.tag == NetworkStatus.TagDisconnected then current
      else next
  end setNonTerminalStatus

  private[engine] def terminate(termStatus: NetworkStatus): F[Unit] =
    for
      _ <- status.set(termStatus)
      pendingWaiters <- stateRef.modify: st =>
        val existing: Vector[Deferred[F, Either[NetworkStatus, Vector[PlayerCommand]]]] =
          st.waiters.valuesIterator.toVector
        (st.copy(terminated = Some(termStatus), waiters = Map.empty), existing)
      _ <- pendingWaiters.traverse_(_.complete(Left(termStatus)).void)
    yield ()
  end terminate

  private def deliverTurnBundle(tick: Tick, commands: Vector[PlayerCommand]): F[Unit] =
    stateRef
      .modify: st =>
        st.waiters.get(tick) match
          case Some(waiter) =>
            (st.copy(waiters = st.waiters - tick), Some(waiter))
          case None =>
            (st.copy(receivedBundles = st.receivedBundles.updated(tick, commands)), None)
      .flatMap:
        case Some(waiter) => waiter.complete(Right(commands)).void
        case None         => async.unit
  end deliverTurnBundle

end NetworkCommandSource

object NetworkCommandSource:
  private inline val ZeroInt = 0
  private inline val ZeroLong = 0L

  private[engine] final case class LockstepState[F[_]](
    receivedBundles: Map[Tick, Vector[PlayerCommand]],
    waiters: Map[Tick, Deferred[F, Either[NetworkStatus, Vector[PlayerCommand]]]],
    localCommands: Vector[PlayerCommand],
    pendingStateHash: Option[Long],
    terminated: Option[NetworkStatus],
  )

  private enum WaitOutcome[+F[_]](val tag: Int):
    case Ready(commands: Vector[PlayerCommand]) extends WaitOutcome[Nothing](WaitOutcome.TagReady)
    case Failed(status: NetworkStatus) extends WaitOutcome[Nothing](WaitOutcome.TagFailed)
    case Suspend[G[_]](deferred: Deferred[G, Either[NetworkStatus, Vector[PlayerCommand]]])
        extends WaitOutcome[G](WaitOutcome.TagSuspend)
  end WaitOutcome

  private object WaitOutcome:
    inline val TagReady = 0
    inline val TagFailed = 1
    inline val TagSuspend = 2
  end WaitOutcome

  private[engine] def create[F[_]: { Async }](
    session: MatchSessionInfo,
    status: SignallingRef[F, NetworkStatus],
    outbound: Queue[F, Option[ClientMessage]],
  ): F[NetworkCommandSource[F]] =
    val preSeeded: Map[Tick, Vector[PlayerCommand]] =
      (ZeroInt until session.inputDelayTicks).iterator.map(i => Tick(i.toLong) -> Vector.empty[PlayerCommand]).toMap
    val initial: LockstepState[F] = LockstepState(
      receivedBundles = preSeeded,
      waiters = Map.empty,
      localCommands = Vector.empty,
      pendingStateHash = None,
      terminated = None,
    )
    Ref.of[F, LockstepState[F]](initial).map(NetworkCommandSource(session, status, outbound, _))
  end create

end NetworkCommandSource

/** Active lobby connection to a Lightweight Relay Server before a match starts. */
final class RelayLobbyConnection[F[_]: { Async as async }] private[engine] (
  socket: Socket[F],
  supervisor: Supervisor[F],
  val status: SignallingRef[F, NetworkStatus],
):
  private val readExpectedServerMessage: F[ServerMessage] =
    EngineFramedSocket.readServerMessage(socket).flatMap:
      case Some(Right(msg)) => async.pure(msg)
      case Some(Left(err))  => async.raiseError(IllegalStateException(s"Codec error: ${err.message}"))
      case None             => async.raiseError(NetworkMatchTerminated(NetworkStatus.Disconnected("Server closed connection")))
  end readExpectedServerMessage

  /** Creates a new room on the Relay Server and returns the assigned `RoomCode`. */
  def createRoom(scenarioId: String, maxPlayers: Int): F[RoomCode] =
    for
      _ <- EngineFramedSocket.writeClientMessage(socket, ClientMessage.CreateRoom(scenarioId, maxPlayers))
      msg <- readExpectedServerMessage
      code <- (msg.tag: @switch) match
        case ServerMessage.TagRoomCreated =>
          async.pure(msg.asInstanceOf[ServerMessage.RoomCreated].roomCode)
        case ServerMessage.TagProtocolError =>
          val err: ServerMessage.ProtocolError = msg.asInstanceOf[ServerMessage.ProtocolError]
          async.raiseError[RoomCode](IllegalStateException(s"CreateRoom rejected (${err.code}): ${err.message}"))
        case other =>
          async.raiseError[RoomCode](IllegalStateException(s"Unexpected response to CreateRoom (tag=$other)"))
      _ <- awaitRoomUpdate
    yield code
  end createRoom

  /** Joins an existing room by `RoomCode`. */
  def joinRoom(roomCode: RoomCode): F[Unit] =
    EngineFramedSocket.writeClientMessage(socket, ClientMessage.JoinRoom(roomCode)) >> awaitRoomUpdate
  end joinRoom

  /** Marks this player ready (or not ready) in the current room. */
  def setReady(ready: Boolean): F[Unit] =
    EngineFramedSocket.writeClientMessage(socket, ClientMessage.SetReady(ready))
  end setReady

  /** Waits for `ServerMessage.MatchStart`, starts background socket I/O fibers, and returns `NetworkCommandSource[F]`. */
  val awaitMatchStart: F[NetworkCommandSource[F]] =
    def waitLoop: F[ServerMessage.MatchStart] =
      readExpectedServerMessage.flatMap: msg =>
        (msg.tag: @switch) match
          case ServerMessage.TagMatchStart =>
            async.pure(msg.asInstanceOf[ServerMessage.MatchStart])
          case ServerMessage.TagRoomUpdated =>
            val upd: ServerMessage.RoomUpdated = msg.asInstanceOf[ServerMessage.RoomUpdated]
            status.set(NetworkStatus.InLobby(upd.roomCode, upd.slots)) >> waitLoop
          case ServerMessage.TagProtocolError =>
            val err: ServerMessage.ProtocolError = msg.asInstanceOf[ServerMessage.ProtocolError]
            async.raiseError(IllegalStateException(s"Relay protocol error (${err.code}): ${err.message}"))
          case ServerMessage.TagPlayerDisconnected =>
            val disc: ServerMessage.PlayerDisconnected = msg.asInstanceOf[ServerMessage.PlayerDisconnected]
            val term: NetworkStatus =
              NetworkStatus.Disconnected(s"Player ${disc.playerId.value} disconnected (${disc.reason})")
            status.set(term) >> async.raiseError(NetworkMatchTerminated(term))
          case _ =>
            waitLoop
    end waitLoop

    for
      ms <- waitLoop
      session = MatchSessionInfo(
        roomCode = ms.roomCode,
        scenarioId = ms.scenarioId,
        seed = ms.seed,
        rulesHash = ms.rulesHash,
        localPlayerId = ms.assignedPlayerId,
        playerIds = ms.playerIds,
        inputDelayTicks = ms.inputDelayTicks,
        hashIntervalTicks = ms.hashIntervalTicks,
      )
      outbound <- Queue.unbounded[F, Option[ClientMessage]]
      source <- NetworkCommandSource.create[F](session, status, outbound)
      _ <- status.set(NetworkStatus.Running)
      _ <- supervisor.supervise(runWriter(outbound))
      _ <- supervisor.supervise(runReader(source))
    yield source
  end awaitMatchStart

  private def awaitRoomUpdate: F[Unit] =
    readExpectedServerMessage.flatMap: msg =>
      (msg.tag: @switch) match
        case ServerMessage.TagRoomUpdated =>
          val upd: ServerMessage.RoomUpdated = msg.asInstanceOf[ServerMessage.RoomUpdated]
          status.set(NetworkStatus.InLobby(upd.roomCode, upd.slots))
        case ServerMessage.TagProtocolError =>
          val err: ServerMessage.ProtocolError = msg.asInstanceOf[ServerMessage.ProtocolError]
          async.raiseError(IllegalStateException(s"Lobby error (${err.code}): ${err.message}"))
        case other =>
          async.raiseError(IllegalStateException(s"Expected RoomUpdated, got tag=$other"))
  end awaitRoomUpdate

  private def runWriter(outbound: Queue[F, Option[ClientMessage]]): F[Unit] =
    def loop: F[Unit] =
      outbound.take.flatMap:
        case None => async.unit
        case Some(msg) =>
          EngineFramedSocket.writeClientMessage(socket, msg) >> loop
    end loop

    loop.handleError(_ => ())
  end runWriter

  private def runReader(source: NetworkCommandSource[F]): F[Unit] =
    def loop: F[Unit] =
      EngineFramedSocket.readServerMessage(socket).flatMap:
        case None =>
          source.terminate(NetworkStatus.Disconnected("Server closed connection"))
        case Some(Left(codecErr)) =>
          source.terminate(NetworkStatus.Disconnected(s"Codec error: ${codecErr.message}"))
        case Some(Right(msg)) =>
          source.handleServerMessage(msg).flatMap(continue => loop.whenA(continue))
    end loop

    loop.handleErrorWith(err => source.terminate(NetworkStatus.Disconnected(s"Socket error: ${err.getMessage}")))
  end runReader

end RelayLobbyConnection

/** Entry point for connecting a game client to a BlueSky Lightweight Relay Server over TCP (`TCP_NODELAY`). */
object RelayClient:

  /** Connects to the Relay Server, completes the `Hello`/`Welcome` handshake, and yields a `RelayLobbyConnection[F]`. */
  def connect[F[_]: { Async as async, Network as network }](
    address: SocketAddress[Host],
    playerName: String,
    rulesHash: Long,
  ): Resource[F, RelayLobbyConnection[F]] =
    for
      supervisor <- Supervisor[F](await = false)
      socket <- network.client(address, options = List(SocketOption.noDelay(true)))
      status <- Resource.eval(SignallingRef.of[F, NetworkStatus](NetworkStatus.Connecting))
      _ <- Resource.eval:
        for
          _ <- EngineFramedSocket.writeClientMessage(
            socket,
            ClientMessage.Hello(ProtocolVersion.Current, playerName, rulesHash),
          )
          resp <- EngineFramedSocket.readServerMessage(socket)
          _ <- resp match
            case Some(Right(msg)) if msg.tag == ServerMessage.TagWelcome =>
              async.unit
            case Some(Right(msg)) if msg.tag == ServerMessage.TagProtocolError =>
              val err: ServerMessage.ProtocolError = msg.asInstanceOf[ServerMessage.ProtocolError]
              async.raiseError[Unit](IllegalStateException(s"Handshake rejected (${err.code}): ${err.message}"))
            case Some(Left(err)) =>
              async.raiseError[Unit](IllegalStateException(s"Handshake codec error: ${err.message}"))
            case _ =>
              async.raiseError[Unit](IllegalStateException("Unexpected handshake response from Relay Server"))
        yield ()
    yield RelayLobbyConnection(socket, supervisor, status)
  end connect

end RelayClient
