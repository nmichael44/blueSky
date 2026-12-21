package bluesky.engine

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.protocol.{ RoomCode, RoomSlot }

/** Observable multiplayer connection & lockstep synchronization state for UI/HUD rendering. */
enum NetworkStatus(val tag: Int):
  case Connecting extends NetworkStatus(NetworkStatus.ConnectingTag)
  case InLobby(roomCode: RoomCode, slots: Vector[RoomSlot])
      extends NetworkStatus(NetworkStatus.InLobbyTag)
  case Running extends NetworkStatus(NetworkStatus.RunningTag)
  case WaitingForTurn(tick: Tick) extends NetworkStatus(NetworkStatus.WaitingForTurnTag)
  case Desynced(tick: Tick, hashesByPlayer: Vector[(PlayerId, Long)])
      extends NetworkStatus(NetworkStatus.DesyncedTag)
  case Disconnected(reason: String) extends NetworkStatus(NetworkStatus.DisconnectedTag)
end NetworkStatus

object NetworkStatus:
  inline val ConnectingTag = 0
  inline val InLobbyTag = 1
  inline val RunningTag = 2
  inline val WaitingForTurnTag = 3
  inline val DesyncedTag = 4
  inline val DisconnectedTag = 5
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
)

/** Typed exception raised by `NetworkCommandSource.commandsForTick` on desync or disconnect. */
final case class NetworkMatchTerminated(status: NetworkStatus)
    extends RuntimeException(s"Network match terminated: $status")
