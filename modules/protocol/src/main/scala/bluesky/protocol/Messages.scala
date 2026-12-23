package bluesky.protocol

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.core.sim.PlayerCommand

/** Wire protocol version constant checked during client/server handshake. */
object ProtocolVersion:
  inline val Current = 0
end ProtocolVersion

/** Identifier for a Relay Server match room. */
opaque type RoomCode = String

object RoomCode:
  def apply(value: String): RoomCode = value

  extension (code: RoomCode)
    def value: String = code
  end extension
end RoomCode

/** Current state of a single player slot inside a match lobby room. */
final case class RoomSlot(
  playerId: PlayerId,
  playerName: String,
  ready: Boolean,
)

/** Reason why a player disconnected from a match or lobby. */
enum DisconnectReason(val tag: Int):
  case ClientClosed extends DisconnectReason(DisconnectReason.ClientClosedTag)
  case TurnTimeout extends DisconnectReason(DisconnectReason.TurnTimeoutTag)
  case ProtocolError extends DisconnectReason(DisconnectReason.ProtocolErrorTag)
  case RoomClosed extends DisconnectReason(DisconnectReason.RoomClosedTag)
end DisconnectReason

object DisconnectReason:
  inline val ClientClosedTag = 0
  inline val TurnTimeoutTag = 1
  inline val ProtocolErrorTag = 2
  inline val RoomClosedTag = 3
end DisconnectReason

/** Messages sent from a game client to the Lightweight Relay Server. */
enum ClientMessage(val tag: Int):
  case Hello(protocolVersion: Int, playerName: String, rulesHash: Long)
      extends ClientMessage(ClientMessage.HelloTag)
  case CreateRoom(scenarioId: String, maxPlayers: Int)
      extends ClientMessage(ClientMessage.CreateRoomTag)
  case JoinRoom(roomCode: RoomCode)
      extends ClientMessage(ClientMessage.JoinRoomTag)
  case SetReady(ready: Boolean)
      extends ClientMessage(ClientMessage.SetReadyTag)
  case SubmitTurn(tick: Tick, commands: Vector[PlayerCommand], stateHash: Option[Long])
      extends ClientMessage(ClientMessage.SubmitTurnTag)
  case Ping(nonce: Long)
      extends ClientMessage(ClientMessage.PingTag)
end ClientMessage

object ClientMessage:
  inline val HelloTag = 0
  inline val CreateRoomTag = 1
  inline val JoinRoomTag = 2
  inline val SetReadyTag = 3
  inline val SubmitTurnTag = 4
  inline val PingTag = 5
end ClientMessage

/** Messages sent from the Lightweight Relay Server to a game client. */
enum ServerMessage(val tag: Int):
  case Welcome(protocolVersion: Int)
      extends ServerMessage(ServerMessage.WelcomeTag)
  case RoomCreated(roomCode: RoomCode, assignedPlayerId: PlayerId)
      extends ServerMessage(ServerMessage.RoomCreatedTag)
  case RoomUpdated(roomCode: RoomCode, scenarioId: String, maxPlayers: Int, slots: Vector[RoomSlot])
      extends ServerMessage(ServerMessage.RoomUpdatedTag)
  case MatchStart(
    roomCode: RoomCode,
    scenarioId: String,
    seed: Long,
    rulesHash: Long,
    assignedPlayerId: PlayerId,
    playerIds: Vector[PlayerId],
    inputDelayTicks: Int,
    hashIntervalTicks: Int,
  ) extends ServerMessage(ServerMessage.MatchStartTag)
  case TurnBundle(tick: Tick, commands: Vector[PlayerCommand])
      extends ServerMessage(ServerMessage.TurnBundleTag)
  case DesyncDetected(tick: Tick, hashesByPlayer: Vector[(PlayerId, Long)])
      extends ServerMessage(ServerMessage.DesyncDetectedTag)
  case PlayerDisconnected(playerId: PlayerId, reason: DisconnectReason)
      extends ServerMessage(ServerMessage.PlayerDisconnectedTag)
  case Pong(nonce: Long)
      extends ServerMessage(ServerMessage.PongTag)
  case ProtocolError(code: Int, message: String)
      extends ServerMessage(ServerMessage.ProtocolErrorTag)
end ServerMessage

object ServerMessage:
  inline val WelcomeTag = 0
  inline val RoomCreatedTag = 1
  inline val RoomUpdatedTag = 2
  inline val MatchStartTag = 3
  inline val TurnBundleTag = 4
  inline val DesyncDetectedTag = 5
  inline val PlayerDisconnectedTag = 6
  inline val PongTag = 7
  inline val ProtocolErrorTag = 8
end ServerMessage
