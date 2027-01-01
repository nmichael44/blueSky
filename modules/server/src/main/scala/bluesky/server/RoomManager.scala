package bluesky.server

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.core.sim.PlayerCommand
import bluesky.core.util.VectorConcat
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
):
  def totalTicks: Long =
    commandsByTick.keysIterator.map(_.value + 1L).maxOption.getOrElse(0L)
  end totalTicks

  def toReplayFile: ReplayFile =
    ReplayFile(
      formatVersion = ReplayCodec.FormatVersion,
      scenarioId = scenarioId,
      seed = seed,
      rulesHash = rulesHash,
      totalTicks = totalTicks,
      finalStateHash = None,
      commandsByTick = commandsByTick,
    )
  end toReplayFile
end RecordedMatch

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
    s"maxCompletedRecordedMatches must be >= ${RelaySettings.MinCompletedRecordedMatches}, " +
      s"got $maxCompletedRecordedMatches",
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
  onMatchArchived: RecordedMatch => F[Unit],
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
      case ClientMessage.PingTag =>
        val ping: ClientMessage.Ping = message.asInstanceOf[ClientMessage.Ping]
        sendTo(connId, ServerMessage.Pong(ping.nonce))

      case ClientMessage.HelloTag =>
        val hello: ClientMessage.Hello = message.asInstanceOf[ClientMessage.Hello]
        handleHello(connId, hello)

      case ClientMessage.CreateRoomTag =>
        val create: ClientMessage.CreateRoom = message.asInstanceOf[ClientMessage.CreateRoom]
        handleCreateRoom(connId, create)

      case ClientMessage.JoinRoomTag =>
        val join: ClientMessage.JoinRoom = message.asInstanceOf[ClientMessage.JoinRoom]
        handleJoinRoom(connId, join)

      case ClientMessage.SetReadyTag =>
        val ready: ClientMessage.SetReady = message.asInstanceOf[ClientMessage.SetReady]
        handleSetReady(connId, ready)

      case ClientMessage.SubmitTurnTag =>
        val turn: ClientMessage.SubmitTurn = message.asInstanceOf[ClientMessage.SubmitTurn]
        handleSubmitTurn(connId, turn)

      case other =>
        sync.raiseError(IllegalStateException(s"Unhandled ClientMessage tag: $other"))
  end handleMessage

  /** Cleans up a disconnected client, notifies remaining players in their room, and removes empty rooms. */
  def handleDisconnect(connId: ConnectionId, reason: DisconnectReason): F[Unit] =
    sync.monotonic.flatMap: now =>
      stateRef
        .modify(disconnectState(_, connId, reason, now.toNanos))
        .flatMap: (outbound, archivedOpt) =>
          dispatchAll(outbound) >> archivedOpt.traverse_(onMatchArchived)
  end handleDisconnect

  /** Scans active matches and disconnects players whose current turn has stalled past `settings.turnTimeout`. */
  val sweepTimedOutTurns: F[Unit] =
    sync.monotonic.flatMap: now =>
      stateRef
        .modify(sweepTimedOutState(_, now.toNanos, settings.turnTimeout.toNanos))
        .flatMap: (outbound, toClose, archived) =>
          dispatchAll(outbound) >> toClose.traverse_(_.close) >> archived.traverse_(onMatchArchived)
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
    stateRef.modify(helloState(_, connId, hello)).flatMap(dispatchAll)
  end handleHello

  private def handleCreateRoom(connId: ConnectionId, req: ClientMessage.CreateRoom): F[Unit] =
    generateRoomCode.flatMap: generatedCode =>
      stateRef.modify(createRoomState(_, connId, req, generatedCode)).flatMap(dispatchAll)
  end handleCreateRoom

  private def handleJoinRoom(connId: ConnectionId, req: ClientMessage.JoinRoom): F[Unit] =
    stateRef.modify(joinRoomState(_, connId, req)).flatMap(dispatchAll)
  end handleJoinRoom

  private def handleSetReady(connId: ConnectionId, req: ClientMessage.SetReady): F[Unit] =
    for
      seed <- random.nextLong
      now <- sync.monotonic
      outbound <- stateRef.modify(setReadyState(_, connId, req.ready, seed, now.toNanos))
      _ <- dispatchAll(outbound)
    yield ()
  end handleSetReady

  private def handleSubmitTurn(connId: ConnectionId, turn: ClientMessage.SubmitTurn): F[Unit] =
    sync.monotonic.flatMap: now =>
      stateRef.modify(submitTurnState(_, connId, turn, now.toNanos)).flatMap(dispatchAll)
  end handleSubmitTurn

  private def helloState(
    st: ServerState[F],
    connId: ConnectionId,
    hello: ClientMessage.Hello,
  ): (ServerState[F], Vector[Outbound[F]]) =
    runTransition(st):
      for
        session <- st.sessions.get(connId).toRight(Vector.empty)
        _ <- Either.cond(
          hello.protocolVersion == ProtocolVersion.Current,
          (),
          reply(
            session,
            ServerMessage.ProtocolError(
              ErrorCodes.ProtocolVersionMismatch,
              s"Unsupported protocol version ${hello.protocolVersion}; expected ${ProtocolVersion.Current}",
            ),
          ),
        )
      yield
        val updated: ClientSession[F] = session.copy(
          authenticated = true,
          playerName = hello.playerName,
          rulesHash = hello.rulesHash,
        )
        (
          st.copy(sessions = st.sessions.updated(connId, updated)),
          reply(session, ServerMessage.Welcome(ProtocolVersion.Current)),
        )
  end helloState

  private def createRoomState(
    st: ServerState[F],
    connId: ConnectionId,
    req: ClientMessage.CreateRoom,
    generatedCode: RoomCode,
  ): (ServerState[F], Vector[Outbound[F]]) =
    runTransition(st):
      for
        session <- resolveUnassignedSession(st, connId)
        _ <- Either.cond(
          req.maxPlayers >= RelaySettings.MinPlayersPerRoom && req.maxPlayers <= settings.maxPlayersPerRoom,
          (),
          reply(
            session,
            ServerMessage.ProtocolError(
              ErrorCodes.InvalidMaxPlayers,
              s"maxPlayers must be between ${RelaySettings.MinPlayersPerRoom} and ${settings.maxPlayersPerRoom}",
            ),
          ),
        )
      yield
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
          VectorConcat.concat(reply(session, ServerMessage.RoomCreated(code, assignedId)), broadcastRoomUpdated(room))
        (
          st.copy(sessions = st.sessions.updated(connId, updatedSession), rooms = st.rooms.updated(code, room)),
          outbound,
        )
  end createRoomState

  private def joinRoomState(
    st: ServerState[F],
    connId: ConnectionId,
    req: ClientMessage.JoinRoom,
  ): (ServerState[F], Vector[Outbound[F]]) =
    runTransition(st):
      for
        session <- resolveUnassignedSession(st, connId)
        room <- st.rooms
          .get(req.roomCode)
          .toRight:
            val err: ServerMessage =
              ServerMessage.ProtocolError(ErrorCodes.RoomNotFound, s"Room ${req.roomCode.value} not found")
            reply(session, err)
        _ <- Either.cond(!room.inMatch, (), reply(session, errMatchAlreadyStarted))
        _ <- Either.cond(room.members.size < room.maxPlayers, (), reply(session, errRoomFull))
        _ <- Either.cond(
          room.rulesHash == session.rulesHash,
          (),
          reply(
            session,
            ServerMessage.ProtocolError(
              ErrorCodes.RulesHashMismatch,
              s"Rules hash mismatch: expected ${room.rulesHash}, got ${session.rulesHash}",
            ),
          ),
        )
      yield
        val assignedId: PlayerId = PlayerId(room.nextPlayerId)
        val member: RoomMember[F] = RoomMember(connId, assignedId, session.playerName, ready = false, session.sink)
        val updatedRoom: Room[F] = room.copy(
          nextPlayerId = room.nextPlayerId + OneInt,
          members = room.members.updated(assignedId.value, member),
        )
        val updatedSession: ClientSession[F] = session.copy(roomCode = Some(room.code), playerId = Some(assignedId))
        (
          st.copy(
            sessions = st.sessions.updated(connId, updatedSession),
            rooms = st.rooms.updated(room.code, updatedRoom),
          ),
          broadcastRoomUpdated(updatedRoom),
        )
  end joinRoomState

  private def setReadyState(
    st: ServerState[F],
    connId: ConnectionId,
    ready: Boolean,
    seed: Long,
    nowNanos: Long,
  ): (ServerState[F], Vector[Outbound[F]]) =
    runTransition(st):
      for
        (session, code, pid, room) <- resolveActiveRoom(st, connId)
        _ <- Either.cond(!room.inMatch, (), reply(session, errMatchAlreadyStarted))
        member <- room.members.get(pid.value).toRight(reply(session, errNotInRoom))
      yield applyReadyChange(st, code, room, member, ready, seed, nowNanos)
  end setReadyState

  private def applyReadyChange(
    st: ServerState[F],
    code: RoomCode,
    room: Room[F],
    member: RoomMember[F],
    ready: Boolean,
    seed: Long,
    nowNanos: Long,
  ): (ServerState[F], Vector[Outbound[F]]) =
    val updatedMembers: IntMap[RoomMember[F]] = room.members.updated(member.playerId.value, member.copy(ready = ready))
    val allReady: Boolean = updatedMembers.size == room.maxPlayers && updatedMembers.valuesIterator.forall(_.ready)
    val updatedRoom: Room[F] = room.copy(
      members = updatedMembers,
      inMatch = allReady,
      lastProgressNanos = if allReady then nowNanos else room.lastProgressNanos,
    )
    val roomUpdates: Vector[Outbound[F]] = broadcastRoomUpdated(updatedRoom)
    if allReady then startMatch(st, code, updatedRoom, seed, roomUpdates)
    else (st.copy(rooms = st.rooms.updated(code, updatedRoom)), roomUpdates)
  end applyReadyChange

  private def startMatch(
    st: ServerState[F],
    code: RoomCode,
    room: Room[F],
    seed: Long,
    roomUpdates: Vector[Outbound[F]],
  ): (ServerState[F], Vector[Outbound[F]]) =
    val playerIds: Vector[PlayerId] = room.members.keysIterator.map(PlayerId(_)).toVector
    val matchStarts: Vector[Outbound[F]] =
      room.members.valuesIterator.map: m =>
        Outbound(
          m.sink,
          ServerMessage.MatchStart(
            roomCode = code,
            scenarioId = room.scenarioId,
            seed = seed,
            rulesHash = room.rulesHash,
            assignedPlayerId = m.playerId,
            playerIds = playerIds,
            inputDelayTicks = settings.inputDelayTicks,
            hashIntervalTicks = settings.hashIntervalTicks,
          ),
        )
      .toVector
    val initialRecord: RecordedMatch = RecordedMatch(
      roomCode = code,
      scenarioId = room.scenarioId,
      seed = seed,
      rulesHash = room.rulesHash,
      playerIds = playerIds,
      commandsByTick = Map.empty,
    )
    (
      st.copy(
        rooms = st.rooms.updated(code, room),
        recordedMatches = st.recordedMatches.updated(code, initialRecord),
      ),
      VectorConcat.concat(roomUpdates, matchStarts),
    )
  end startMatch

  private def submitTurnState(
    st: ServerState[F],
    connId: ConnectionId,
    turn: ClientMessage.SubmitTurn,
    nowNanos: Long,
  ): (ServerState[F], Vector[Outbound[F]]) =
    runTransition(st):
      for
        (session, code, pid, room) <- resolveActiveRoom(st, connId)
        _ <- Either.cond(room.inMatch, (), reply(session, errMatchNotStarted))
        _ <- Either.cond(!room.desynced && !room.halted, (), Vector.empty)
        minTick = room.nextBroadcastTick.value
        maxTick = minTick + MaxLookaheadTicks
        _ <- Either.cond(
          turn.tick.value >= minTick && turn.tick.value <= maxTick,
          (),
          reply(
            session,
            ServerMessage.ProtocolError(
              ErrorCodes.InvalidTurnTick,
              s"Turn tick ${turn.tick.value} outside allowed window [$minTick, $maxTick]",
            ),
          ),
        )
        pending = room.pendingTurns.getOrElse(turn.tick, PendingTurn.Empty)
        _ <- Either.cond(
          !pending.commandsByPlayer.contains(pid.value),
          (),
          reply(
            session,
            ServerMessage.ProtocolError(
              ErrorCodes.DuplicateTurnSubmission,
              s"Duplicate turn submission for tick ${turn.tick.value}",
            ),
          ),
        )
      yield
        // Anti-spoofing: stamp authenticated PlayerId and canonical tick onto every command
        val sanitizedCommands: Vector[PlayerCommand] =
          turn.commands.map(cmd => cmd.copy(tick = turn.tick, playerId = pid))
        val updatedPending: PendingTurn = pending.record(pid, sanitizedCommands, turn.stateHash)
        val roomWithSubmission: Room[F] = room.copy(pendingTurns = room.pendingTurns.updated(turn.tick, updatedPending))
        drainReadyTurns(st, code, roomWithSubmission, nowNanos)
  end submitTurnState

  private def disconnectState(
    st: ServerState[F],
    connId: ConnectionId,
    reason: DisconnectReason,
    nowNanos: Long,
  ): (ServerState[F], (Vector[Outbound[F]], Option[RecordedMatch])) =
    st.sessions.get(connId) match
      case None =>
        (st, (Vector.empty, None))
      case Some(session) =>
        val baseState: ServerState[F] = st.copy(sessions = st.sessions - connId)
        session.roomCode.flatMap(code => st.rooms.get(code).map(code -> _)) match
          case None =>
            (baseState, (Vector.empty, None))
          case Some((code, room)) =>
            val updatedMembers: IntMap[RoomMember[F]] =
              session.playerId.fold(room.members)(pid => room.members - pid.value)
            val notifications: Vector[Outbound[F]] =
              session.playerId match
                case None      => Vector.empty
                case Some(pid) =>
                  val msg: ServerMessage = ServerMessage.PlayerDisconnected(pid, reason)
                  updatedMembers.valuesIterator.map(m => Outbound(m.sink, msg)).toVector
            val (nextState, outbound, archivedOpt) =
              applyMemberDeparture(baseState, code, room, updatedMembers, notifications, nowNanos)
            (nextState, (outbound, archivedOpt))
  end disconnectState

  private def sweepTimedOutState(
    initialState: ServerState[F],
    nowNanos: Long,
    timeoutNanos: Long,
  ): (ServerState[F], (Vector[Outbound[F]], Vector[ClientSink[F]], Vector[RecordedMatch])) =
    var state: ServerState[F] = initialState
    val outboundBuilder = Vector.newBuilder[Outbound[F]]
    val closeBuilder = Vector.newBuilder[ClientSink[F]]
    val archivedBuilder = Vector.newBuilder[RecordedMatch]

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
            val sessions: Map[ConnectionId, ClientSession[F]] =
              timedOut.foldLeft(state.sessions)((acc, m) => acc - m.connId)
            val updatedMembers: IntMap[RoomMember[F]] =
              timedOut.foldLeft(room.members)((acc, m) => acc - m.playerId.value)
            timedOut.foreach(m => closeBuilder += m.sink)

            val notifications: Vector[Outbound[F]] =
              timedOut.flatMap: member =>
                val msg: ServerMessage = ServerMessage.PlayerDisconnected(member.playerId, DisconnectReason.TurnTimeout)
                updatedMembers.valuesIterator.map(other => Outbound(other.sink, msg))

            val (nextState, roomOutbound, archivedOpt) =
              applyMemberDeparture(state.copy(sessions = sessions), code, room, updatedMembers, notifications, nowNanos)
            state = nextState
            outboundBuilder ++= roomOutbound
            archivedOpt.foreach(archivedBuilder += _)

    (state, (outboundBuilder.result(), closeBuilder.result(), archivedBuilder.result()))
  end sweepTimedOutState

  private def applyMemberDeparture(
    baseState: ServerState[F],
    code: RoomCode,
    room: Room[F],
    updatedMembers: IntMap[RoomMember[F]],
    notifications: Vector[Outbound[F]],
    nowNanos: Long,
  ): (ServerState[F], Vector[Outbound[F]], Option[RecordedMatch]) =
    if updatedMembers.isEmpty then
      val archivedRecord: Option[RecordedMatch] = baseState.recordedMatches.get(code)
      val (updatedRecorded, updatedOrder, updatedCount) =
        if archivedRecord.isDefined then
          archiveCompletedMatch(
            code,
            baseState.recordedMatches,
            baseState.completedMatchOrder,
            baseState.completedMatchCount,
          )
        else (baseState.recordedMatches, baseState.completedMatchOrder, baseState.completedMatchCount)
      (
        baseState.copy(
          rooms = baseState.rooms - code,
          recordedMatches = updatedRecorded,
          completedMatchOrder = updatedOrder,
          completedMatchCount = updatedCount,
        ),
        notifications,
        archivedRecord,
      )
    else if !room.inMatch then
      val updatedRoom: Room[F] = room.copy(members = updatedMembers)
      (
        baseState.copy(rooms = baseState.rooms.updated(code, updatedRoom)),
        VectorConcat.concat(notifications, broadcastRoomUpdated(updatedRoom)),
        None,
      )
    else if updatedMembers.size < RelaySettings.MinPlayersPerRoom then
      val haltedRoom: Room[F] = room.copy(members = updatedMembers, halted = true, pendingTurns = Map.empty)
      (baseState.copy(rooms = baseState.rooms.updated(code, haltedRoom)), notifications, None)
    else
      val updatedRoom: Room[F] = room.copy(members = updatedMembers)
      if updatedRoom.desynced || updatedRoom.halted then
        (baseState.copy(rooms = baseState.rooms.updated(code, updatedRoom)), notifications, None)
      else
        val (drainedState, drainedOutbound) = drainReadyTurns(baseState, code, updatedRoom, nowNanos)
        (drainedState, VectorConcat.concat(notifications, drainedOutbound), None)
  end applyMemberDeparture

  private def resolveUnassignedSession(
    st: ServerState[F],
    connId: ConnectionId,
  ): Either[Vector[Outbound[F]], ClientSession[F]] =
    for
      session <- st.sessions.get(connId).toRight(Vector.empty)
      _ <- Either.cond(session.authenticated, (), reply(session, errNotAuthenticated))
      _ <- Either.cond(session.roomCode.isEmpty, (), reply(session, errAlreadyInRoom))
    yield session
  end resolveUnassignedSession

  private def resolveActiveRoom(
    st: ServerState[F],
    connId: ConnectionId,
  ): Either[Vector[Outbound[F]], (ClientSession[F], RoomCode, PlayerId, Room[F])] =
    for
      session <- st.sessions.get(connId).toRight(Vector.empty)
      (code, pid) <- session.roomCode.zip(session.playerId).toRight(reply(session, errNotInRoom))
      room <- st.rooms.get(code).toRight(reply(session, errNotInRoom))
    yield (session, code, pid, room)
  end resolveActiveRoom

  private def runTransition(
    st: ServerState[F],
  )(
    transition: Either[Vector[Outbound[F]], (ServerState[F], Vector[Outbound[F]])],
  ): (ServerState[F], Vector[Outbound[F]]) =
    transition.fold(errOutbound => (st, errOutbound), identity)
  end runTransition

  private def reply(session: ClientSession[F], message: ServerMessage): Vector[Outbound[F]] =
    Vector(Outbound(session.sink, message))
  end reply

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
              room.members.keysIterator
                .flatMap(rawId => pending.commandsByPlayer.getOrElse(rawId, Vector.empty))
                .toVector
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
  private val errRoomFull: ServerMessage =
    ServerMessage.ProtocolError(ErrorCodes.RoomFull, "Room is full")
  private val errMatchAlreadyStarted: ServerMessage =
    ServerMessage.ProtocolError(ErrorCodes.MatchAlreadyStarted, "Match already started")
  private val errMatchNotStarted: ServerMessage =
    ServerMessage.ProtocolError(ErrorCodes.MatchNotStarted, "Match has not started yet")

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

  def create[F[_]: { Sync as sync }](
    settings: RelaySettings = RelaySettings(),
    randomOpt: Option[Random[F]] = None,
    onMatchArchivedOpt: Option[RecordedMatch => F[Unit]] = None,
  ): F[RoomManager[F]] =
    val onMatchArchived: RecordedMatch => F[Unit] = onMatchArchivedOpt.getOrElse(_ => sync.unit)
    for
      rng <- randomOpt.fold(Random.scalaUtilRandom[F])(sync.pure)
      ref <- Ref.of[F, ServerState[F]](emptyState[F])
    yield RoomManager(settings, rng, ref, onMatchArchived)
  end create

end RoomManager
