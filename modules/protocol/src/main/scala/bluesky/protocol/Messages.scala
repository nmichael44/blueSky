package bluesky.protocol

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.core.sim.PlayerCommand

/** Wire protocol version constant checked during client/server handshake. */
object ProtocolVersion:
  inline val Current = 1
end ProtocolVersion

/** Identifier for a Relay Server match room. */
opaque type RoomCode = String

object RoomCode:
  def apply(value: String): RoomCode = value

  given CanEqual[RoomCode, RoomCode] = CanEqual.derived

  extension (code: RoomCode)
    def value: String = code
  end extension
end RoomCode

/** Current state of a single player slot inside a match lobby room. */
final case class RoomSlot(
  playerId: PlayerId,
  playerName: String,
  ready: Boolean,
) derives CanEqual

/** Reason why a player disconnected from a match or lobby. */
enum DisconnectReason derives CanEqual:
  case ClientClosed
  case TurnTimeout
  case ProtocolError
  case RoomClosed
end DisconnectReason

/** Messages sent from a game client to the Lightweight Relay Server. */
enum ClientMessage derives CanEqual:
  case Hello(protocolVersion: Int, playerName: String, rulesHash: Long)
  case CreateRoom(scenarioId: String, maxPlayers: Int)
  case JoinRoom(roomCode: RoomCode)
  case SetReady(ready: Boolean)
  case SubmitTurn(tick: Tick, commands: Vector[PlayerCommand], stateHash: Option[Long])
  case Ping(nonce: Long)
end ClientMessage

/** Messages sent from the Lightweight Relay Server to a game client. */
enum ServerMessage derives CanEqual:
  case Welcome(protocolVersion: Int)
  case RoomCreated(roomCode: RoomCode, assignedPlayerId: PlayerId)
  case RoomUpdated(roomCode: RoomCode, scenarioId: String, maxPlayers: Int, slots: Vector[RoomSlot])
  case MatchStart(
    roomCode: RoomCode,
    scenarioId: String,
    seed: Long,
    rulesHash: Long,
    assignedPlayerId: PlayerId,
    playerIds: Vector[PlayerId],
    inputDelayTicks: Int,
    hashIntervalTicks: Int,
  )
  case TurnBundle(tick: Tick, commands: Vector[PlayerCommand])
  case DesyncDetected(tick: Tick, hashesByPlayer: Vector[(PlayerId, Long)])
  case PlayerDisconnected(playerId: PlayerId, reason: DisconnectReason)
  case Pong(nonce: Long)
  case ProtocolError(code: Int, message: String)
end ServerMessage
