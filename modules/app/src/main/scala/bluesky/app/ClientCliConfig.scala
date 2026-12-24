package bluesky.app

import bluesky.core.scenario.ScenarioRegistry
import bluesky.protocol.RoomCode
import bluesky.ui.VoiceLanguage
import com.comcast.ip4s.{ Host, SocketAddress, host, port }
import java.nio.file.Path

/** Client startup mode parsed from command-line arguments. */
enum LaunchMode(val tag: Int):
  case LocalSkirmish(
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = None,
    glDebug: Boolean = false,
    windowed: Boolean = false,
    voice: Option[VoiceLanguage] = LaunchMode.DefaultVoice,
  ) extends LaunchMode(LaunchMode.LocalSkirmishTag)
  case HostRoom(
    serverAddress: SocketAddress[Host],
    playerName: String,
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = None,
    glDebug: Boolean = false,
    windowed: Boolean = false,
    voice: Option[VoiceLanguage] = LaunchMode.DefaultVoice,
  ) extends LaunchMode(LaunchMode.HostRoomTag)
  case JoinRoom(
    serverAddress: SocketAddress[Host],
    roomCode: RoomCode,
    playerName: String,
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = None,
    glDebug: Boolean = false,
    windowed: Boolean = false,
    voice: Option[VoiceLanguage] = LaunchMode.DefaultVoice,
  ) extends LaunchMode(LaunchMode.JoinRoomTag)
  case VerifyReplay(replayPath: Path) extends LaunchMode(LaunchMode.VerifyReplayTag)
  case InspectReplay(replayPath: Path) extends LaunchMode(LaunchMode.InspectReplayTag)
end LaunchMode

object LaunchMode:
  inline val LocalSkirmishTag = 0
  inline val HostRoomTag = 1
  inline val JoinRoomTag = 2
  inline val VerifyReplayTag = 3
  inline val InspectReplayTag = 4

  val DefaultVoice: Option[VoiceLanguage] = Some(VoiceLanguage.English)
end LaunchMode

/** Pure command-line argument parser for `bluesky.app.Main`. */
object ClientCliConfig:
  private inline val FlagServer = "--server"
  private inline val FlagCreate = "--create"
  private inline val FlagJoin = "--join"
  private inline val FlagName = "--name"
  private inline val FlagScenario = "--scenario"
  private inline val FlagReplayDir = "--replay-dir"
  private inline val FlagGlDebug = "--gl-debug"
  private inline val FlagWindow = "--window"
  private inline val FlagVoice = "--voice"
  private inline val VoiceOff = "off"
  private inline val FlagVerify = "--verify"
  private inline val FlagInspect = "--inspect"
  private inline val DefaultPlayerName = "Player"

  val DefaultServerAddress: SocketAddress[Host] = SocketAddress(host"127.0.0.1", port"7777")

  private final case class RawArgs(
    server: Option[SocketAddress[Host]] = None,
    create: Boolean = false,
    join: Option[RoomCode] = None,
    name: String = DefaultPlayerName,
    scenarioId: String = ScenarioRegistry.Default.id,
    replayDir: Option[Path] = None,
    glDebug: Boolean = false,
    windowed: Boolean = false,
    voice: Option[Option[VoiceLanguage]] = None,
    verify: Option[Path] = None,
    inspect: Option[Path] = None,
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
        case FlagGlDebug :: tail =>
          loop(tail, acc.copy(glDebug = true))
        case FlagWindow :: tail =>
          loop(tail, acc.copy(windowed = true))
        case FlagVoice :: value :: tail =>
          parseVoice(value).flatMap(voice => loop(tail, acc.copy(voice = Some(voice))))
        case FlagVerify :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("File path for --verify cannot be empty")
          else loop(tail, acc.copy(verify = Some(Path.of(trimmed).nn)))
        case FlagInspect :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("File path for --inspect cannot be empty")
          else loop(tail, acc.copy(inspect = Some(Path.of(trimmed).nn)))
        case other :: _ =>
          Left(s"Unrecognized or incomplete flag: $other")
    end loop

    loop(args, RawArgs()).flatMap: parsed =>
      val hasMatchFlags: Boolean =
        parsed.create || parsed.join.isDefined || parsed.server.isDefined ||
          parsed.replayDir.isDefined || parsed.glDebug || parsed.windowed || parsed.voice.isDefined
      val voice: Option[VoiceLanguage] = parsed.voice.getOrElse(LaunchMode.DefaultVoice)
      if parsed.verify.isDefined && parsed.inspect.isDefined then
        Left("Cannot specify both --verify and --inspect")
      else
        parsed.verify match
          case Some(path) =>
            if hasMatchFlags then Left("--verify cannot be combined with match launch or replay-saving flags")
            else Right(LaunchMode.VerifyReplay(path))
          case None =>
            parsed.inspect match
              case Some(path) =>
                if hasMatchFlags then Left("--inspect cannot be combined with match launch or replay-saving flags")
                else Right(LaunchMode.InspectReplay(path))
              case None =>
                if parsed.create && parsed.join.isDefined then
                  Left("Cannot specify both --create and --join")
                else if parsed.create then
                  Right(
                    LaunchMode.HostRoom(
                      parsed.server.getOrElse(DefaultServerAddress),
                      parsed.name,
                      parsed.scenarioId,
                      parsed.replayDir,
                      parsed.glDebug,
                      parsed.windowed,
                      voice,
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
                          parsed.replayDir,
                          parsed.glDebug,
                          parsed.windowed,
                          voice,
                        ),
                      )
                    case None =>
                      if parsed.server.isDefined then Left("Specify --create or --join when using --server")
                      else
                        Right(
                          LaunchMode.LocalSkirmish(
                            parsed.scenarioId,
                            parsed.replayDir,
                            parsed.glDebug,
                            parsed.windowed,
                            voice,
                          ),
                        )
  end parse

  private def parseAddress(raw: String): Either[String, SocketAddress[Host]] =
    SocketAddress.fromString(raw).toRight(s"Invalid host:port for --server: $raw")
  end parseAddress

  private def parseVoice(raw: String): Either[String, Option[VoiceLanguage]] =
    if raw == VoiceOff then Right(None)
    else
      val languages: String = VoiceLanguage.values.map(_.code).mkString(", ")
      VoiceLanguage.fromCode(raw).map(Some(_)).toRight(s"Unknown --voice $raw. Available: $languages, $VoiceOff")
  end parseVoice

end ClientCliConfig
