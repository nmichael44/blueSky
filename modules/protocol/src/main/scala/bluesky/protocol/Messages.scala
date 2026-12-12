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
enum DisconnectReason(val tag: Int) derives CanEqual:
  case ClientClosed extends DisconnectReason(DisconnectReason.TagClientClosed)
  case TurnTimeout extends DisconnectReason(DisconnectReason.TagTurnTimeout)
  case ProtocolError extends DisconnectReason(DisconnectReason.TagProtocolError)
  case RoomClosed extends DisconnectReason(DisconnectReason.TagRoomClosed)
end DisconnectReason

object DisconnectReason:
  inline val TagClientClosed = 0
  inline val TagTurnTimeout = 1
  inline val TagProtocolError = 2
  inline val TagRoomClosed = 3
end DisconnectReason

/** Messages sent from a game client to the Lightweight Relay Server. */
enum ClientMessage(val tag: Int) derives CanEqual:
  case Hello(protocolVersion: Int, playerName: String, rulesHash: Long)
      extends ClientMessage(ClientMessage.TagHello)
  case CreateRoom(scenarioId: String, maxPlayers: Int)
      extends ClientMessage(ClientMessage.TagCreateRoom)
  case JoinRoom(roomCode: RoomCode)
      extends ClientMessage(ClientMessage.TagJoinRoom)
  case SetReady(ready: Boolean)
      extends ClientMessage(ClientMessage.TagSetReady)
  case SubmitTurn(tick: Tick, commands: Vector[PlayerCommand], stateHash: Option[Long])
      extends ClientMessage(ClientMessage.TagSubmitTurn)
  case Ping(nonce: Long)
      extends ClientMessage(ClientMessage.TagPing)
end ClientMessage

object ClientMessage:
  inline val TagHello = 0
  inline val TagCreateRoom = 1
  inline val TagJoinRoom = 2
  inline val TagSetReady = 3
  inline val TagSubmitTurn = 4
  inline val TagPing = 5
end ClientMessage

/** Messages sent from the Lightweight Relay Server to a game client. */
enum ServerMessage(val tag: Int) derives CanEqual:
  case Welcome(protocolVersion: Int)
      extends ServerMessage(ServerMessage.TagWelcome)
  case RoomCreated(roomCode: RoomCode, assignedPlayerId: PlayerId)
      extends ServerMessage(ServerMessage.TagRoomCreated)
  case RoomUpdated(roomCode: RoomCode, scenarioId: String, maxPlayers: Int, slots: Vector[RoomSlot])
      extends ServerMessage(ServerMessage.TagRoomUpdated)
  case MatchStart(
    roomCode: RoomCode,
    scenarioId: String,
    seed: Long,
    rulesHash: Long,
    assignedPlayerId: PlayerId,
    playerIds: Vector[PlayerId],
    inputDelayTicks: Int,
    hashIntervalTicks: Int,
  ) extends ServerMessage(ServerMessage.TagMatchStart)
  case TurnBundle(tick: Tick, commands: Vector[PlayerCommand])
      extends ServerMessage(ServerMessage.TagTurnBundle)
  case DesyncDetected(tick: Tick, hashesByPlayer: Vector[(PlayerId, Long)])
      extends ServerMessage(ServerMessage.TagDesyncDetected)
  case PlayerDisconnected(playerId: PlayerId, reason: DisconnectReason)
      extends ServerMessage(ServerMessage.TagPlayerDisconnected)
  case Pong(nonce: Long)
      extends ServerMessage(ServerMessage.TagPong)
  case ProtocolError(code: Int, message: String)
      extends ServerMessage(ServerMessage.TagProtocolError)
end ServerMessage

object ServerMessage:
  inline val TagWelcome = 0
  inline val TagRoomCreated = 1
  inline val TagRoomUpdated = 2
  inline val TagMatchStart = 3
  inline val TagTurnBundle = 4
  inline val TagDesyncDetected = 5
  inline val TagPlayerDisconnected = 6
  inline val TagPong = 7
  inline val TagProtocolError = 8
end ServerMessage
