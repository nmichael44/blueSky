package bluesky.app

import bluesky.core.scenario.ScenarioRegistry
import bluesky.protocol.RoomCode
import com.comcast.ip4s.{ Host, SocketAddress, host, port }
import java.nio.file.Path

/** Client startup mode parsed from command-line arguments. */
enum LaunchMode(val tag: Int):
  case LocalSkirmish(
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = Some(ClientCliConfig.DefaultReplayDir),
  ) extends LaunchMode(LaunchMode.TagLocalSkirmish)
  case HostRoom(
    serverAddress: SocketAddress[Host],
    playerName: String,
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = Some(ClientCliConfig.DefaultReplayDir),
  ) extends LaunchMode(LaunchMode.TagHostRoom)
  case JoinRoom(
    serverAddress: SocketAddress[Host],
    roomCode: RoomCode,
    playerName: String,
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = Some(ClientCliConfig.DefaultReplayDir),
  ) extends LaunchMode(LaunchMode.TagJoinRoom)
  case VerifyReplay(replayPath: Path) extends LaunchMode(LaunchMode.TagVerifyReplay)
end LaunchMode

object LaunchMode:
  inline val TagLocalSkirmish = 0
  inline val TagHostRoom = 1
  inline val TagJoinRoom = 2
  inline val TagVerifyReplay = 3
end LaunchMode

/** Pure command-line argument parser for `bluesky.app.Main`. */
object ClientCliConfig:
  private inline val FlagServer = "--server"
  private inline val FlagCreate = "--create"
  private inline val FlagJoin = "--join"
  private inline val FlagName = "--name"
  private inline val FlagScenario = "--scenario"
  private inline val FlagReplayDir = "--replay-dir"
  private inline val FlagNoReplay = "--no-replay"
  private inline val FlagVerify = "--verify"
  private inline val DefaultPlayerName = "Player"

  val DefaultServerAddress: SocketAddress[Host] = SocketAddress(host"127.0.0.1", port"7777")
  val DefaultReplayDir: Path = Path.of("replays").nn

  private final case class RawArgs(
    server: Option[SocketAddress[Host]] = None,
    create: Boolean = false,
    join: Option[RoomCode] = None,
    name: String = DefaultPlayerName,
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = None,
    noReplay: Boolean = false,
    verify: Option[Path] = None,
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
        case FlagScenario :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("Scenario id for --scenario cannot be empty")
          else loop(tail, acc.copy(scenarioId = trimmed))
        case FlagServer :: value :: tail =>
          parseAddress(value).flatMap(addr => loop(tail, acc.copy(server = Some(addr))))
        case FlagReplayDir :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("Directory for --replay-dir cannot be empty")
          else loop(tail, acc.copy(replayDir = Some(Path.of(trimmed).nn)))
        case FlagNoReplay :: tail =>
          loop(tail, acc.copy(noReplay = true))
        case FlagVerify :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("File path for --verify cannot be empty")
          else loop(tail, acc.copy(verify = Some(Path.of(trimmed).nn)))
        case other :: _ =>
          Left(s"Unrecognized or incomplete flag: $other")
    end loop

    loop(args, RawArgs()).flatMap: parsed =>
      if parsed.replayDir.isDefined && parsed.noReplay then
        Left("Cannot specify both --replay-dir and --no-replay")
      else
        parsed.verify match
          case Some(path) =>
            if parsed.create || parsed.join.isDefined || parsed.server.isDefined || parsed.replayDir.isDefined ||
              parsed.noReplay
            then
              Left("--verify cannot be combined with match launch or replay-saving flags")
            else Right(LaunchMode.VerifyReplay(path))
          case None =>
            val effectiveReplayDir: Option[Path] =
              if parsed.noReplay then None
              else Some(parsed.replayDir.getOrElse(DefaultReplayDir))
            if parsed.create && parsed.join.isDefined then
              Left("Cannot specify both --create and --join")
            else if parsed.create then
              Right(
                LaunchMode.HostRoom(
                  parsed.server.getOrElse(DefaultServerAddress),
                  parsed.name,
                  parsed.scenarioId,
                  effectiveReplayDir,
                ),
              )
            else
              parsed.join match
                case Some(code) =>
                  Right(
                    LaunchMode.JoinRoom(
                      parsed.server.getOrElse(DefaultServerAddress),
                      code,
                      parsed.name,
                      parsed.scenarioId,
                      effectiveReplayDir,
                    ),
                  )
                case None =>
                  if parsed.server.isDefined then Left("Specify --create or --join when using --server")
                  else Right(LaunchMode.LocalSkirmish(parsed.scenarioId, effectiveReplayDir))
  end parse

  private def parseAddress(raw: String): Either[String, SocketAddress[Host]] =
    SocketAddress.fromString(raw).toRight(s"Invalid host:port for --server: $raw")
  end parseAddress

end ClientCliConfig
