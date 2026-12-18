package bluesky.server

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.core.sim.PlayerCommand
import bluesky.protocol.*
import cats.effect.{ Ref, Sync }
import cats.effect.std.Random
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import scala.annotation.switch
import scala.collection.immutable.{ IntMap, Queue }
import scala.concurrent.duration.{ Duration, DurationLong, FiniteDuration }

/** Standardized protocol error codes returned inside `ServerMessage.ProtocolError`. */
object ErrorCodes:
  inline val ProtocolVersionMismatch = 1
  inline val NotAuthenticated = 2
  inline val AlreadyInRoom = 3
  inline val NotInRoom = 4
  inline val RoomNotFound = 5
  inline val RoomFull = 6
  inline val RulesHashMismatch = 7
  inline val MatchAlreadyStarted = 8
  inline val InvalidTurnTick = 9
  inline val DuplicateTurnSubmission = 10
  inline val InvalidMaxPlayers = 11
  inline val MatchNotStarted = 12
end ErrorCodes

/** Compact server-side record of every non-empty turn broadcast in a match. */
final case class RecordedMatch(
  roomCode: RoomCode,
  scenarioId: String,
  seed: Long,
  rulesHash: Long,
  playerIds: Vector[PlayerId],
  commandsByTick: Map[Tick, Vector[PlayerCommand]],
)

/** Configuration controlling Relay Server match parameters. */
final case class RelaySettings(
  inputDelayTicks: Int = RelaySettings.DefaultInputDelayTicks,
  hashIntervalTicks: Int = RelaySettings.DefaultHashIntervalTicks,
  maxPlayersPerRoom: Int = RelaySettings.DefaultMaxPlayersPerRoom,
  maxCompletedRecordedMatches: Int = RelaySettings.DefaultMaxCompletedRecordedMatches,
  turnTimeout: FiniteDuration = RelaySettings.DefaultTurnTimeout,
  timeoutSweepInterval: FiniteDuration = RelaySettings.DefaultTimeoutSweepInterval,
):
  require(
    maxCompletedRecordedMatches >= RelaySettings.MinCompletedRecordedMatches,
    s"maxCompletedRecordedMatches must be >= ${RelaySettings.MinCompletedRecordedMatches}, got $maxCompletedRecordedMatches",
  )
  require(turnTimeout > Duration.Zero, s"turnTimeout must be > 0, got $turnTimeout")
  require(timeoutSweepInterval > Duration.Zero, s"timeoutSweepInterval must be > 0, got $timeoutSweepInterval")
end RelaySettings

object RelaySettings:
  inline val DefaultInputDelayTicks = 3
  inline val DefaultHashIntervalTicks = 20
  inline val DefaultMaxPlayersPerRoom = 8
  inline val MinPlayersPerRoom = 2
  inline val DefaultMaxCompletedRecordedMatches = 256
  inline val MinCompletedRecordedMatches = 0
  private inline val DefaultTurnTimeoutSeconds = 15L
  private inline val DefaultTimeoutSweepSeconds = 1L

  val DefaultTurnTimeout: FiniteDuration = DefaultTurnTimeoutSeconds.seconds
  val DefaultTimeoutSweepInterval: FiniteDuration = DefaultTimeoutSweepSeconds.seconds
end RelaySettings

/** Opaque identifier for a connected client session on the Relay Server. */
opaque type ConnectionId = Long

object ConnectionId:
  def apply(value: Long): ConnectionId = value

  extension (id: ConnectionId)
    def value: Long = id
  end extension
end ConnectionId

/** Outbound sink for delivering `ServerMessage` frames to a connected client without blocking `RoomManager`. */
trait ClientSink[F[_]]:
  def send(message: ServerMessage): F[Unit]
  def close: F[Unit]
end ClientSink

/** Concurrent, lock-free room lobby & deterministic lockstep turn aggregator backed by `Ref[F, ...]`.
  *
  * Never executes simulation logic: only manages Room-Code lobbies, validates socket-bound `PlayerId`s
  * (anti-spoofing), bundles per-tick `PlayerCommand`s in canonical ascending `PlayerId` order, detects
  * `StateHash` desyncs, and records match commands.
  */
final class RoomManager[F[_]: { Sync as sync }] private (
  settings: RelaySettings,
  random: Random[F],
  stateRef: Ref[F, RoomManager.ServerState[F]],
):
  import RoomManager.*

  /** Registers a new TCP client connection and returns its unique `ConnectionId`. */
  def registerConnection(sink: ClientSink[F]): F[ConnectionId] =
    stateRef.modify: st =>
      val id: ConnectionId = ConnectionId(st.nextConnId)
      val conn: ClientSession[F] = ClientSession(
        id = id,
        sink = sink,
        authenticated = false,
        playerName = DefaultPlayerName,
        rulesHash = ZeroLong,
        roomCode = None,
        playerId = None,
      )
      (st.copy(nextConnId = st.nextConnId + OneLong, sessions = st.sessions.updated(id, conn)), id)
  end registerConnection

  /** Handles one decoded `ClientMessage` from `connId` and dispatches resulting outbound frames. */
  def handleMessage(connId: ConnectionId, message: ClientMessage): F[Unit] =
    (message.tag: @switch) match
      case ClientMessage.TagPing =>
        val ping: ClientMessage.Ping = message.asInstanceOf[ClientMessage.Ping]
        sendTo(connId, ServerMessage.Pong(ping.nonce))

      case ClientMessage.TagHello =>
        val hello: ClientMessage.Hello = message.asInstanceOf[ClientMessage.Hello]
        handleHello(connId, hello)

      case ClientMessage.TagCreateRoom =>
        val create: ClientMessage.CreateRoom = message.asInstanceOf[ClientMessage.CreateRoom]
        handleCreateRoom(connId, create)

      case ClientMessage.TagJoinRoom =>
        val join: ClientMessage.JoinRoom = message.asInstanceOf[ClientMessage.JoinRoom]
        handleJoinRoom(connId, join)

      case ClientMessage.TagSetReady =>
        val ready: ClientMessage.SetReady = message.asInstanceOf[ClientMessage.SetReady]
        handleSetReady(connId, ready)

      case ClientMessage.TagSubmitTurn =>
        val turn: ClientMessage.SubmitTurn = message.asInstanceOf[ClientMessage.SubmitTurn]
        handleSubmitTurn(connId, turn)

      case other =>
        sync.raiseError(IllegalStateException(s"Unhandled ClientMessage tag: $other"))
  end handleMessage

  /** Cleans up a disconnected client, notifies remaining players in their room, and removes empty rooms. */
  def handleDisconnect(connId: ConnectionId, reason: DisconnectReason): F[Unit] =
    sync.monotonic.flatMap: now =>
      val nowNanos: Long = now.toNanos
      stateRef
        .modify: st =>
          st.sessions.get(connId) match
            case None =>
              (st, Vector.empty[Outbound[F]])
            case Some(session) =>
              val remainingSessions: Map[ConnectionId, ClientSession[F]] = st.sessions - connId
              session.roomCode match
                case None =>
                  (st.copy(sessions = remainingSessions), Vector.empty[Outbound[F]])
                case Some(code) =>
                  st.rooms.get(code) match
                    case None =>
                      (st.copy(sessions = remainingSessions), Vector.empty[Outbound[F]])
                    case Some(room) =>
                      val pidOpt: Option[PlayerId] = session.playerId
                      val updatedMembers: IntMap[RoomMember[F]] =
                        pidOpt.fold(room.members)(pid => room.members - pid.value)
                      val notifications: Vector[Outbound[F]] =
                        pidOpt match
                          case None => Vector.empty
                          case Some(pid) =>
                            val msg: ServerMessage = ServerMessage.PlayerDisconnected(pid, reason)
                            updatedMembers.valuesIterator.map(m => Outbound(m.sink, msg)).toVector
                      val baseState: ServerState[F] = st.copy(sessions = remainingSessions)
                      if updatedMembers.isEmpty then
                        val (updatedRecorded, updatedCompletedOrder, updatedCompletedCount) =
                          if st.recordedMatches.contains(code) then
                            archiveCompletedMatch(code, st.recordedMatches, st.completedMatchOrder, st.completedMatchCount)
                          else (st.recordedMatches, st.completedMatchOrder, st.completedMatchCount)
                        (
                          baseState.copy(
                            rooms = st.rooms - code,
                            recordedMatches = updatedRecorded,
                            completedMatchOrder = updatedCompletedOrder,
                            completedMatchCount = updatedCompletedCount,
                          ),
                          notifications,
                        )
                      else if !room.inMatch then
                        val updatedRoom: Room[F] = room.copy(members = updatedMembers)
                        (
                          baseState.copy(rooms = st.rooms.updated(code, updatedRoom)),
                          notifications ++ broadcastRoomUpdated(updatedRoom),
                        )
                      else if updatedMembers.size < RelaySettings.MinPlayersPerRoom then
                        val haltedRoom: Room[F] = room.copy(
                          members = updatedMembers,
                          halted = true,
                          pendingTurns = Map.empty,
                        )
                        (
                          baseState.copy(rooms = st.rooms.updated(code, haltedRoom)),
                          notifications,
                        )
                      else
                        val updatedRoom: Room[F] = room.copy(members = updatedMembers)
                        if updatedRoom.desynced || updatedRoom.halted then
                          (baseState.copy(rooms = st.rooms.updated(code, updatedRoom)), notifications)
                        else
                          val (drainedState, drainedOutbound) = drainReadyTurns(baseState, code, updatedRoom, nowNanos)
                          (drainedState, notifications ++ drainedOutbound)
        .flatMap(dispatchAll)
  end handleDisconnect

  /** Scans active matches and disconnects players whose current turn has stalled past `settings.turnTimeout`. */
  val sweepTimedOutTurns: F[Unit] =
    sync.monotonic.flatMap: now =>
      val nowNanos: Long = now.toNanos
      val timeoutNanos: Long = settings.turnTimeout.toNanos
      stateRef
        .modify(sweepTimedOutState(_, nowNanos, timeoutNanos))
        .flatMap: (outbound, toClose) =>
          dispatchAll(outbound) >> toClose.traverse_(_.close)
  end sweepTimedOutTurns

  /** Returns the server-recorded match log for `roomCode`, if still retained. */
  def recordedMatch(roomCode: RoomCode): F[Option[RecordedMatch]] =
    stateRef.get.map(_.recordedMatches.get(roomCode))
  end recordedMatch

  /** Returns the current number of active and archived `RecordedMatch` entries retained in memory. */
  val recordedMatchCount: F[Int] =
    stateRef.get.map(_.recordedMatches.size)
  end recordedMatchCount

  private def handleHello(connId: ConnectionId, hello: ClientMessage.Hello): F[Unit] =
    stateRef
      .modify: st =>
        st.sessions.get(connId) match
          case None =>
            (st, Vector.empty[Outbound[F]])
          case Some(session) =>
            if hello.protocolVersion != ProtocolVersion.Current then
              val err: ServerMessage = ServerMessage.ProtocolError(
                ErrorCodes.ProtocolVersionMismatch,
                s"Unsupported protocol version ${hello.protocolVersion}; expected ${ProtocolVersion.Current}",
              )
              (st, Vector(Outbound(session.sink, err)))
            else
              val updated: ClientSession[F] = session.copy(
                authenticated = true,
                playerName = hello.playerName,
                rulesHash = hello.rulesHash,
              )
              (
                st.copy(sessions = st.sessions.updated(connId, updated)),
                Vector(Outbound(session.sink, ServerMessage.Welcome(ProtocolVersion.Current))),
              )
      .flatMap(dispatchAll)
  end handleHello

  private def handleCreateRoom(connId: ConnectionId, req: ClientMessage.CreateRoom): F[Unit] =
    generateRoomCode.flatMap: generatedCode =>
      stateRef
        .modify: st =>
          st.sessions.get(connId) match
            case None =>
              (st, Vector.empty[Outbound[F]])
            case Some(session) if !session.authenticated =>
              (st, Vector(Outbound(session.sink, errNotAuthenticated)))
            case Some(session) if session.roomCode.isDefined =>
              (st, Vector(Outbound(session.sink, errAlreadyInRoom)))
            case Some(session)
                if req.maxPlayers < RelaySettings.MinPlayersPerRoom || req.maxPlayers > settings.maxPlayersPerRoom =>
              val err: ServerMessage = ServerMessage.ProtocolError(
                ErrorCodes.InvalidMaxPlayers,
                s"maxPlayers must be between ${RelaySettings.MinPlayersPerRoom} and ${settings.maxPlayersPerRoom}",
              )
              (st, Vector(Outbound(session.sink, err)))
            case Some(session) =>
              val code: RoomCode = ensureUniqueCode(generatedCode, st.rooms, st.recordedMatches)
              val assignedId: PlayerId = PlayerId(FirstPlayerId)
              val member: RoomMember[F] = RoomMember(connId, assignedId, session.playerName, ready = false, session.sink)
              val room: Room[F] = Room(
                code = code,
                scenarioId = req.scenarioId,
                rulesHash = session.rulesHash,
                maxPlayers = req.maxPlayers,
                nextPlayerId = FirstPlayerId + OneInt,
                members = IntMap(assignedId.value -> member),
                inMatch = false,
                desynced = false,
                halted = false,
                nextBroadcastTick = Tick(settings.inputDelayTicks.toLong),
                lastProgressNanos = ZeroLong,
                pendingTurns = Map.empty,
              )
              val updatedSession: ClientSession[F] = session.copy(roomCode = Some(code), playerId = Some(assignedId))
              val outbound: Vector[Outbound[F]] =
                Vector(Outbound(session.sink, ServerMessage.RoomCreated(code, assignedId))) ++
                  broadcastRoomUpdated(room)
              (
                st.copy(
                  sessions = st.sessions.updated(connId, updatedSession),
                  rooms = st.rooms.updated(code, room),
                ),
                outbound,
              )
        .flatMap(dispatchAll)
  end handleCreateRoom

  private def handleJoinRoom(connId: ConnectionId, req: ClientMessage.JoinRoom): F[Unit] =
    stateRef
      .modify: st =>
        st.sessions.get(connId) match
          case None =>
            (st, Vector.empty[Outbound[F]])
          case Some(session) if !session.authenticated =>
            (st, Vector(Outbound(session.sink, errNotAuthenticated)))
          case Some(session) if session.roomCode.isDefined =>
            (st, Vector(Outbound(session.sink, errAlreadyInRoom)))
          case Some(session) =>
            st.rooms.get(req.roomCode) match
              case None =>
                val err: ServerMessage =
                  ServerMessage.ProtocolError(ErrorCodes.RoomNotFound, s"Room ${req.roomCode.value} not found")
                (st, Vector(Outbound(session.sink, err)))
              case Some(room) if room.inMatch =>
                val err: ServerMessage =
                  ServerMessage.ProtocolError(ErrorCodes.MatchAlreadyStarted, "Match already started")
                (st, Vector(Outbound(session.sink, err)))
              case Some(room) if room.members.size >= room.maxPlayers =>
                val err: ServerMessage = ServerMessage.ProtocolError(ErrorCodes.RoomFull, "Room is full")
                (st, Vector(Outbound(session.sink, err)))
              case Some(room) if room.rulesHash != session.rulesHash =>
                val err: ServerMessage = ServerMessage.ProtocolError(
                  ErrorCodes.RulesHashMismatch,
                  s"Rules hash mismatch: expected ${room.rulesHash}, got ${session.rulesHash}",
                )
                (st, Vector(Outbound(session.sink, err)))
              case Some(room) =>
                val assignedId: PlayerId = PlayerId(room.nextPlayerId)
                val member: RoomMember[F] =
                  RoomMember(connId, assignedId, session.playerName, ready = false, session.sink)
                val updatedRoom: Room[F] = room.copy(
                  nextPlayerId = room.nextPlayerId + OneInt,
                  members = room.members.updated(assignedId.value, member),
                )
                val updatedSession: ClientSession[F] =
                  session.copy(roomCode = Some(room.code), playerId = Some(assignedId))
                (
                  st.copy(
                    sessions = st.sessions.updated(connId, updatedSession),
                    rooms = st.rooms.updated(room.code, updatedRoom),
                  ),
                  broadcastRoomUpdated(updatedRoom),
                )
      .flatMap(dispatchAll)
  end handleJoinRoom

  private def handleSetReady(connId: ConnectionId, req: ClientMessage.SetReady): F[Unit] =
    for
      generatedSeed <- random.nextLong
      now <- sync.monotonic
      nowNanos: Long = now.toNanos
      outbound <- stateRef.modify: st =>
        st.sessions.get(connId) match
          case None =>
            (st, Vector.empty[Outbound[F]])
          case Some(session) =>
            (session.roomCode, session.playerId) match
              case (Some(code), Some(pid)) =>
                st.rooms.get(code) match
                  case None =>
                    (st, Vector(Outbound(session.sink, errNotInRoom)))
                  case Some(room) if room.inMatch =>
                    val err: ServerMessage =
                      ServerMessage.ProtocolError(ErrorCodes.MatchAlreadyStarted, "Match already started")
                    (st, Vector(Outbound(session.sink, err)))
                  case Some(room) =>
                    room.members.get(pid.value) match
                      case None =>
                        (st, Vector(Outbound(session.sink, errNotInRoom)))
                      case Some(member) =>
                        val updatedMembers: IntMap[RoomMember[F]] =
                          room.members.updated(pid.value, member.copy(ready = req.ready))
                        val allReady: Boolean =
                          updatedMembers.size == room.maxPlayers && updatedMembers.valuesIterator.forall(_.ready)
                        val updatedRoom: Room[F] = room.copy(
                          members = updatedMembers,
                          inMatch = allReady,
                          lastProgressNanos = if allReady then nowNanos else room.lastProgressNanos,
                        )
                        val roomUpdates: Vector[Outbound[F]] = broadcastRoomUpdated(updatedRoom)
                        if allReady then
                          val playerIds: Vector[PlayerId] =
                            updatedMembers.keysIterator.map(PlayerId(_)).toVector
                          val matchStarts: Vector[Outbound[F]] =
                            updatedMembers.valuesIterator.map: m =>
                              Outbound(
                                m.sink,
                                ServerMessage.MatchStart(
                                  roomCode = code,
                                  scenarioId = updatedRoom.scenarioId,
                                  seed = generatedSeed,
                                  rulesHash = updatedRoom.rulesHash,
                                  assignedPlayerId = m.playerId,
                                  playerIds = playerIds,
                                  inputDelayTicks = settings.inputDelayTicks,
                                  hashIntervalTicks = settings.hashIntervalTicks,
                                ),
                              )
                            .toVector
                          val initialRecord: RecordedMatch = RecordedMatch(
                            roomCode = code,
                            scenarioId = updatedRoom.scenarioId,
                            seed = generatedSeed,
                            rulesHash = updatedRoom.rulesHash,
                            playerIds = playerIds,
                            commandsByTick = Map.empty,
                          )
                          (
                            st.copy(
                              rooms = st.rooms.updated(code, updatedRoom),
                              recordedMatches = st.recordedMatches.updated(code, initialRecord),
                            ),
                            roomUpdates ++ matchStarts,
                          )
                        else
                          (st.copy(rooms = st.rooms.updated(code, updatedRoom)), roomUpdates)
              case _ =>
                (st, Vector(Outbound(session.sink, errNotInRoom)))
      _ <- dispatchAll(outbound)
    yield ()
  end handleSetReady

  private def handleSubmitTurn(connId: ConnectionId, turn: ClientMessage.SubmitTurn): F[Unit] =
    sync.monotonic.flatMap: now =>
      val nowNanos: Long = now.toNanos
      stateRef
        .modify: st =>
          st.sessions.get(connId) match
            case None =>
              (st, Vector.empty[Outbound[F]])
            case Some(session) =>
              (session.roomCode, session.playerId) match
                case (Some(code), Some(pid)) =>
                  st.rooms.get(code) match
                    case None =>
                      (st, Vector(Outbound(session.sink, errNotInRoom)))
                    case Some(room) if !room.inMatch =>
                      val err: ServerMessage =
                        ServerMessage.ProtocolError(ErrorCodes.MatchNotStarted, "Match has not started yet")
                      (st, Vector(Outbound(session.sink, err)))
                    case Some(room) if room.desynced || room.halted =>
                      (st, Vector.empty[Outbound[F]])
                    case Some(room) =>
                      val minTick: Long = room.nextBroadcastTick.value
                      val maxTick: Long = minTick + MaxLookaheadTicks
                      if turn.tick.value < minTick || turn.tick.value > maxTick then
                        val err: ServerMessage = ServerMessage.ProtocolError(
                          ErrorCodes.InvalidTurnTick,
                          s"Turn tick ${turn.tick.value} outside allowed window [$minTick, $maxTick]",
                        )
                        (st, Vector(Outbound(session.sink, err)))
                      else
                        val pending: PendingTurn = room.pendingTurns.getOrElse(turn.tick, PendingTurn.Empty)
                        if pending.commandsByPlayer.contains(pid.value) then
                          val err: ServerMessage = ServerMessage.ProtocolError(
                            ErrorCodes.DuplicateTurnSubmission,
                            s"Duplicate turn submission for tick ${turn.tick.value}",
                          )
                          (st, Vector(Outbound(session.sink, err)))
                        else
                          // Anti-spoofing: stamp authenticated PlayerId and canonical tick onto every command
                          val sanitizedCommands: Vector[PlayerCommand] =
                            turn.commands.map(cmd => cmd.copy(tick = turn.tick, playerId = pid))
                          val updatedPending: PendingTurn = pending.record(pid, sanitizedCommands, turn.stateHash)
                          val roomWithSubmission: Room[F] =
                            room.copy(pendingTurns = room.pendingTurns.updated(turn.tick, updatedPending))
                          drainReadyTurns(st, code, roomWithSubmission, nowNanos)
                case _ =>
                  (st, Vector(Outbound(session.sink, errNotInRoom)))
        .flatMap(dispatchAll)
  end handleSubmitTurn

  private def sweepTimedOutState(
    initialState: ServerState[F],
    nowNanos: Long,
    timeoutNanos: Long,
  ): (ServerState[F], (Vector[Outbound[F]], Vector[ClientSink[F]])) =
    var state: ServerState[F] = initialState
    val outboundBuilder = Vector.newBuilder[Outbound[F]]
    val closeBuilder = Vector.newBuilder[ClientSink[F]]

    val codes: Vector[RoomCode] = initialState.rooms.keysIterator.toVector
    codes.foreach: code =>
      state.rooms.get(code).foreach: room =>
        val isStalled: Boolean =
          room.inMatch &&
            !room.desynced &&
            !room.halted &&
            (nowNanos - room.lastProgressNanos) >= timeoutNanos
        if isStalled then
          val pending: PendingTurn = room.pendingTurns.getOrElse(room.nextBroadcastTick, PendingTurn.Empty)
          val timedOut: Vector[RoomMember[F]] =
            room.members.valuesIterator
              .filterNot(m => pending.commandsByPlayer.contains(m.playerId.value))
              .toVector
          if timedOut.nonEmpty then
            var sessions: Map[ConnectionId, ClientSession[F]] = state.sessions
            var updatedMembers: IntMap[RoomMember[F]] = room.members
            timedOut.foreach: member =>
              sessions = sessions - member.connId
              updatedMembers = updatedMembers - member.playerId.value
              closeBuilder += member.sink

            timedOut.foreach: member =>
              val msg: ServerMessage = ServerMessage.PlayerDisconnected(member.playerId, DisconnectReason.TurnTimeout)
              updatedMembers.valuesIterator.foreach(other => outboundBuilder += Outbound(other.sink, msg))

            val baseState: ServerState[F] = state.copy(sessions = sessions)
            if updatedMembers.isEmpty then
              val (updatedRecorded, updatedOrder, updatedCount) =
                if baseState.recordedMatches.contains(code) then
                  archiveCompletedMatch(code, baseState.recordedMatches, baseState.completedMatchOrder, baseState.completedMatchCount)
                else (baseState.recordedMatches, baseState.completedMatchOrder, baseState.completedMatchCount)
              state = baseState.copy(
                rooms = baseState.rooms - code,
                recordedMatches = updatedRecorded,
                completedMatchOrder = updatedOrder,
                completedMatchCount = updatedCount,
              )
            else if updatedMembers.size < RelaySettings.MinPlayersPerRoom then
              val haltedRoom: Room[F] = room.copy(
                members = updatedMembers,
                halted = true,
                pendingTurns = Map.empty,
              )
              state = baseState.copy(rooms = baseState.rooms.updated(code, haltedRoom))
            else
              val updatedRoom: Room[F] = room.copy(members = updatedMembers)
              val (drainedState, drainedOutbound) = drainReadyTurns(baseState, code, updatedRoom, nowNanos)
              state = drainedState
              outboundBuilder ++= drainedOutbound

    (state, (outboundBuilder.result(), closeBuilder.result()))
  end sweepTimedOutState

  private def drainReadyTurns(
    st: ServerState[F],
    code: RoomCode,
    initialRoom: Room[F],
    nowNanos: Long,
  ): (ServerState[F], Vector[Outbound[F]]) =
    var room: Room[F] = initialRoom
    var recorded: Option[RecordedMatch] = st.recordedMatches.get(code)
    val outboundBuilder = Vector.newBuilder[Outbound[F]]

    var continue: Boolean = true
    while continue && !room.desynced && !room.halted do
      val tick: Tick = room.nextBroadcastTick
      room.pendingTurns.get(tick) match
        case Some(pending) if isTurnComplete(pending, room.members) =>
          val hashes: Vector[(PlayerId, Long)] =
            room.members.keysIterator
              .flatMap(rawId => pending.hashesByPlayer.get(rawId).map(h => (PlayerId(rawId), h)))
              .toVector
          val distinctHashes: Set[Long] = hashes.iterator.map(_._2).toSet

          if distinctHashes.size > OneInt then
            val desyncMsg: ServerMessage = ServerMessage.DesyncDetected(tick, hashes)
            room.members.valuesIterator.foreach(m => outboundBuilder += Outbound(m.sink, desyncMsg))
            room = room.copy(desynced = true, pendingTurns = room.pendingTurns - tick)
            continue = false
          else
            val canonicalCommands: Vector[PlayerCommand] =
              room.members.keysIterator.flatMap(rawId => pending.commandsByPlayer.getOrElse(rawId, Vector.empty)).toVector
            val bundle: ServerMessage = ServerMessage.TurnBundle(tick, canonicalCommands)
            room.members.valuesIterator.foreach(m => outboundBuilder += Outbound(m.sink, bundle))

            if canonicalCommands.nonEmpty then
              recorded = recorded.map(r => r.copy(commandsByTick = r.commandsByTick.updated(tick, canonicalCommands)))

            room = room.copy(
              nextBroadcastTick = tick.next,
              lastProgressNanos = nowNanos,
              pendingTurns = room.pendingTurns - tick,
            )
        case _ =>
          continue = false

    val updatedRecords: Map[RoomCode, RecordedMatch] =
      recorded.fold(st.recordedMatches)(r => st.recordedMatches.updated(code, r))
    (
      st.copy(rooms = st.rooms.updated(code, room), recordedMatches = updatedRecords),
      outboundBuilder.result(),
    )
  end drainReadyTurns

  private def isTurnComplete(pending: PendingTurn, members: IntMap[RoomMember[F]]): Boolean =
    members.size >= RelaySettings.MinPlayersPerRoom && members.keysIterator.forall(pending.commandsByPlayer.contains)
  end isTurnComplete

  private def broadcastRoomUpdated(room: Room[F]): Vector[Outbound[F]] =
    val slots: Vector[RoomSlot] =
      room.members.valuesIterator.map(m => RoomSlot(m.playerId, m.playerName, m.ready)).toVector
    val msg: ServerMessage = ServerMessage.RoomUpdated(room.code, room.scenarioId, room.maxPlayers, slots)
    room.members.valuesIterator.map(m => Outbound(m.sink, msg)).toVector
  end broadcastRoomUpdated

  private def sendTo(connId: ConnectionId, msg: ServerMessage): F[Unit] =
    stateRef.get.flatMap: st =>
      st.sessions.get(connId).fold(sync.unit)(_.sink.send(msg))
  end sendTo

  private def dispatchAll(outbound: Vector[Outbound[F]]): F[Unit] =
    outbound.traverse_(o => o.sink.send(o.message))
  end dispatchAll

  private val generateRoomCode: F[RoomCode] =
    def build(remaining: Int, acc: List[Char]): F[RoomCode] =
      if remaining <= ZeroInt then sync.pure(RoomCode(acc.mkString))
      else
        random.nextIntBounded(RoomCodeAlphabet.length).flatMap: idx =>
          build(remaining - OneInt, RoomCodeAlphabet.charAt(idx) :: acc)
    end build

    build(RoomCodeLength, Nil)
  end generateRoomCode

  private def archiveCompletedMatch(
    code: RoomCode,
    recorded: Map[RoomCode, RecordedMatch],
    order: Queue[RoomCode],
    count: Int,
  ): (Map[RoomCode, RecordedMatch], Queue[RoomCode], Int) =
    val cap: Int = settings.maxCompletedRecordedMatches
    if cap <= ZeroInt then
      (recorded - code, order, count)
    else
      var nextRecorded: Map[RoomCode, RecordedMatch] = recorded
      var nextOrder: Queue[RoomCode] = order.enqueue(code)
      var nextCount: Int = count + OneInt
      while nextCount > cap do
        val (evicted, rest) = nextOrder.dequeue
        nextRecorded = nextRecorded - evicted
        nextOrder = rest
        nextCount -= OneInt
      (nextRecorded, nextOrder, nextCount)
  end archiveCompletedMatch

  private def ensureUniqueCode(
    candidate: RoomCode,
    rooms: Map[RoomCode, Room[F]],
    recordedMatches: Map[RoomCode, RecordedMatch],
  ): RoomCode =
    if !rooms.contains(candidate) && !recordedMatches.contains(candidate) then candidate
    else
      var suffix: Int = OneInt
      var current: RoomCode = RoomCode(s"${candidate.value}$suffix")
      while rooms.contains(current) || recordedMatches.contains(current) do
        suffix += OneInt
        current = RoomCode(s"${candidate.value}$suffix")
      current
  end ensureUniqueCode

end RoomManager

object RoomManager:
  private inline val ZeroInt = 0
  private inline val OneInt = 1
  private inline val ZeroLong = 0L
  private inline val OneLong = 1L
  private inline val FirstPlayerId = 1
  private inline val RoomCodeLength = 6
  private inline val MaxLookaheadTicks = 32L
  private inline val DefaultPlayerName = ""
  private inline val RoomCodeAlphabet = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"

  private val errNotAuthenticated: ServerMessage =
    ServerMessage.ProtocolError(ErrorCodes.NotAuthenticated, "Must send Hello before room operations")
  private val errAlreadyInRoom: ServerMessage =
    ServerMessage.ProtocolError(ErrorCodes.AlreadyInRoom, "Already in a room")
  private val errNotInRoom: ServerMessage =
    ServerMessage.ProtocolError(ErrorCodes.NotInRoom, "Not currently in a room")

  private final case class Outbound[F[_]](sink: ClientSink[F], message: ServerMessage)

  private final case class ClientSession[F[_]](
    id: ConnectionId,
    sink: ClientSink[F],
    authenticated: Boolean,
    playerName: String,
    rulesHash: Long,
    roomCode: Option[RoomCode],
    playerId: Option[PlayerId],
  )

  private final case class RoomMember[F[_]](
    connId: ConnectionId,
    playerId: PlayerId,
    playerName: String,
    ready: Boolean,
    sink: ClientSink[F],
  )

  private final case class PendingTurn(
    commandsByPlayer: IntMap[Vector[PlayerCommand]],
    hashesByPlayer: IntMap[Long],
  ):
    def record(playerId: PlayerId, commands: Vector[PlayerCommand], stateHash: Option[Long]): PendingTurn =
      val nextCmds: IntMap[Vector[PlayerCommand]] = commandsByPlayer.updated(playerId.value, commands)
      val nextHashes: IntMap[Long] = stateHash.fold(hashesByPlayer)(h => hashesByPlayer.updated(playerId.value, h))
      PendingTurn(nextCmds, nextHashes)
    end record
  end PendingTurn

  private object PendingTurn:
    val Empty: PendingTurn = PendingTurn(IntMap.empty, IntMap.empty)
  end PendingTurn

  private final case class Room[F[_]](
    code: RoomCode,
    scenarioId: String,
    rulesHash: Long,
    maxPlayers: Int,
    nextPlayerId: Int,
    members: IntMap[RoomMember[F]],
    inMatch: Boolean,
    desynced: Boolean,
    halted: Boolean,
    nextBroadcastTick: Tick,
    lastProgressNanos: Long,
    pendingTurns: Map[Tick, PendingTurn],
  )

  private final case class ServerState[F[_]](
    nextConnId: Long,
    sessions: Map[ConnectionId, ClientSession[F]],
    rooms: Map[RoomCode, Room[F]],
    recordedMatches: Map[RoomCode, RecordedMatch],
    completedMatchOrder: Queue[RoomCode],
    completedMatchCount: Int,
  )

  private def emptyState[F[_]]: ServerState[F] =
    ServerState(
      nextConnId = OneLong,
      sessions = Map.empty,
      rooms = Map.empty,
      recordedMatches = Map.empty,
      completedMatchOrder = Queue.empty,
      completedMatchCount = ZeroInt,
    )
  end emptyState

  def create[F[_]: { Sync }](
    settings: RelaySettings = RelaySettings(),
    randomOpt: Option[Random[F]] = None,
  ): F[RoomManager[F]] =
    for
      rng <- randomOpt.fold(Random.scalaUtilRandom[F])(Sync[F].pure)
      ref <- Ref.of[F, ServerState[F]](emptyState[F])
    yield RoomManager(settings, rng, ref)
  end create

end RoomManager
