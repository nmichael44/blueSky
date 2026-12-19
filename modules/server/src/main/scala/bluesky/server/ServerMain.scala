package bluesky.server

import cats.effect.{ ExitCode, IO, IOApp }
import com.comcast.ip4s.{ Host, Port }
import java.nio.file.Path

/** Standalone headless entry point for the BlueSky Lightweight Relay Server.
  *
  * Usage: `sbt "server/run --host 0.0.0.0 --port 7777 --input-delay 3 --hash-interval 20 [--replay-dir replays]"`
  */
object ServerMain extends IOApp:
  private inline val Zero = 0
  private inline val FlagHost = "--host"
  private inline val FlagPort = "--port"
  private inline val FlagInputDelay = "--input-delay"
  private inline val FlagHashInterval = "--hash-interval"
  private inline val FlagReplayDir = "--replay-dir"

  override def run(args: List[String]): IO[ExitCode] =
    parseConfig(args) match
      case Left(error) =>
        IO.consoleForIO.errorln(s"Invalid arguments: $error").as(ExitCode.Error)
      case Right(config) =>
        RelayServer.resource[IO](config).use: bound =>
          IO.println(
            s"BlueSky Lightweight Relay Server listening on ${bound.address} " +
              s"(inputDelay=${config.settings.inputDelayTicks} ticks, " +
              s"hashInterval=${config.settings.hashIntervalTicks} ticks)",
          ) >> IO.never.as(ExitCode.Success)
  end run

  private def parseConfig(args: List[String]): Either[String, RelayServerConfig] =
    def loop(remaining: List[String], acc: RelayServerConfig): Either[String, RelayServerConfig] =
      remaining match
        case Nil =>
          Right(acc)
        case FlagHost :: value :: tail =>
          Host.fromString(value) match
            case Some(h) => loop(tail, acc.copy(host = h))
            case None    => Left(s"Invalid host: $value")
        case FlagPort :: value :: tail =>
          value.toIntOption.flatMap(Port.fromInt) match
            case Some(p) => loop(tail, acc.copy(port = p))
            case None    => Left(s"Invalid port: $value")
        case FlagInputDelay :: value :: tail =>
          value.toIntOption.filter(_ >= Zero) match
            case Some(d) => loop(tail, acc.copy(settings = acc.settings.copy(inputDelayTicks = d)))
            case None    => Left(s"Invalid input-delay: $value")
        case FlagHashInterval :: value :: tail =>
          value.toIntOption.filter(_ > Zero) match
            case Some(i) => loop(tail, acc.copy(settings = acc.settings.copy(hashIntervalTicks = i)))
            case None    => Left(s"Invalid hash-interval: $value")
        case FlagReplayDir :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left("Replay directory for --replay-dir cannot be empty")
          else loop(tail, acc.copy(replayDir = Some(Path.of(trimmed).nn)))
        case other :: _ =>
          Left(s"Unrecognized or incomplete flag: $other")
    end loop

    loop(args, RelayServerConfig())
  end parseConfig

end ServerMain
