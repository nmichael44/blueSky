package bluesky.app

import bluesky.protocol.RoomCode
import com.comcast.ip4s.{ Host, SocketAddress, host, port }

/** Client startup mode parsed from command-line arguments. */
enum LaunchMode(val tag: Int):
  case LocalSkirmish extends LaunchMode(LaunchMode.TagLocalSkirmish)
  case HostRoom(serverAddress: SocketAddress[Host], playerName: String)
      extends LaunchMode(LaunchMode.TagHostRoom)
  case JoinRoom(serverAddress: SocketAddress[Host], roomCode: RoomCode, playerName: String)
      extends LaunchMode(LaunchMode.TagJoinRoom)
end LaunchMode

object LaunchMode:
  inline val TagLocalSkirmish = 0
  inline val TagHostRoom = 1
  inline val TagJoinRoom = 2
end LaunchMode

/** Pure command-line argument parser for `bluesky.app.Main`. */
object ClientCliConfig:
  private inline val FlagServer = "--server"
  private inline val FlagCreate = "--create"
  private inline val FlagJoin = "--join"
  private inline val FlagName = "--name"
  private inline val DefaultPlayerName = "Player"

  val DefaultServerAddress: SocketAddress[Host] = SocketAddress(host"127.0.0.1", port"7777")

  private final case class RawArgs(
    server: Option[SocketAddress[Host]] = None,
    create: Boolean = false,
    join: Option[RoomCode] = None,
    name: String = DefaultPlayerName,
  )

  def parse(args: List[String]): Either[String, LaunchMode] =
    def loop(remaining: List[String], acc: RawArgs): Either[String, RawArgs] =
      remaining match
        case Nil =>
          Right(acc)
        case FlagCreate :: tail =>
          loop(tail, acc.copy(create = true))
        case FlagJoin :: value :: tail =>
          val trimmed: String = value.trim.nn.toUpperCase.nn
          if trimmed.isEmpty then Left("Room code for --join cannot be empty")
          else loop(tail, acc.copy(join = Some(RoomCode(trimmed))))
        case FlagName :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("Player name for --name cannot be empty")
          else loop(tail, acc.copy(name = trimmed))
        case FlagServer :: value :: tail =>
          parseAddress(value).flatMap(addr => loop(tail, acc.copy(server = Some(addr))))
        case other :: _ =>
          Left(s"Unrecognized or incomplete flag: $other")
    end loop

    loop(args, RawArgs()).flatMap: parsed =>
      if parsed.create && parsed.join.isDefined then
        Left("Cannot specify both --create and --join")
      else if parsed.create then
        Right(LaunchMode.HostRoom(parsed.server.getOrElse(DefaultServerAddress), parsed.name))
      else
        parsed.join match
          case Some(code) =>
            Right(LaunchMode.JoinRoom(parsed.server.getOrElse(DefaultServerAddress), code, parsed.name))
          case None =>
            if parsed.server.isDefined then Left("Specify --create or --join when using --server")
            else Right(LaunchMode.LocalSkirmish)
  end parse

  private def parseAddress(raw: String): Either[String, SocketAddress[Host]] =
    SocketAddress.fromString(raw).toRight(s"Invalid host:port for --server: $raw")
  end parseAddress

end ClientCliConfig
