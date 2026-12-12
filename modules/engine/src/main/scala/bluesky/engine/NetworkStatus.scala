package bluesky.engine

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.protocol.{ RoomCode, RoomSlot }

/** Observable multiplayer connection & lockstep synchronization state for UI/HUD rendering. */
enum NetworkStatus(val tag: Int) derives CanEqual:
  case Connecting extends NetworkStatus(NetworkStatus.TagConnecting)
  case InLobby(roomCode: RoomCode, slots: Vector[RoomSlot])
      extends NetworkStatus(NetworkStatus.TagInLobby)
  case Running extends NetworkStatus(NetworkStatus.TagRunning)
  case WaitingForTurn(tick: Tick) extends NetworkStatus(NetworkStatus.TagWaitingForTurn)
  case Desynced(tick: Tick, hashesByPlayer: Vector[(PlayerId, Long)])
      extends NetworkStatus(NetworkStatus.TagDesynced)
  case Disconnected(reason: String) extends NetworkStatus(NetworkStatus.TagDisconnected)
end NetworkStatus

object NetworkStatus:
  inline val TagConnecting = 0
  inline val TagInLobby = 1
  inline val TagRunning = 2
  inline val TagWaitingForTurn = 3
  inline val TagDesynced = 4
  inline val TagDisconnected = 5
end NetworkStatus

/** Authoritative match startup metadata assigned by the Relay Server in `ServerMessage.MatchStart`. */
final case class MatchSessionInfo(
  roomCode: RoomCode,
  scenarioId: String,
  seed: Long,
  rulesHash: Long,
  localPlayerId: PlayerId,
  playerIds: Vector[PlayerId],
  inputDelayTicks: Int,
  hashIntervalTicks: Int,
) derives CanEqual

/** Typed exception raised by `NetworkCommandSource.commandsForTick` when the match terminates due to desync or disconnect. */
final case class NetworkMatchTerminated(status: NetworkStatus) extends RuntimeException(s"Network match terminated: $status")
