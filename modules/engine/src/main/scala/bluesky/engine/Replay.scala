package bluesky.engine

import bluesky.core.model.{ GameRules, GameState, Tick }
import bluesky.core.scenario.{ Scenario, ScenarioRegistry }
import bluesky.core.sim.{ PlayerCommand, Simulation, StateHash }
import bluesky.protocol.{ CodecError, ReplayCodec, ReplayFile }
import cats.Applicative
import cats.effect.{ Ref, Sync }
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import java.nio.file.{ Files, Path }
import java.time.{ Instant, ZoneOffset }
import java.time.format.DateTimeFormatter

/** Compact, deterministic match replay storing only the initial seed, tick count, and non-empty command ticks. */
final case class ReplayLog(
  seed: Long,
  totalTicks: Long,
  commandsByTick: Map[Tick, Vector[PlayerCommand]],
):
  def commandCount: Int = commandsByTick.valuesIterator.map(_.size).sum

  def record(tick: Tick, commands: Vector[PlayerCommand]): ReplayLog =
    val updatedMap: Map[Tick, Vector[PlayerCommand]] =
      if commands.isEmpty then commandsByTick
      else commandsByTick.updated(tick, commands)
    copy(totalTicks = math.max(totalTicks, tick.value + 1L), commandsByTick = updatedMap)
  end record

  def toCommandSource[F[_]: { Applicative }]: ScriptedCommandSource[F] =
    ScriptedCommandSource[F](commandsByTick)
  end toCommandSource

  def toReplayFile(scenarioId: String, rulesHash: Long, finalStateHash: Option[Long]): ReplayFile =
    ReplayFile(
      formatVersion = ReplayCodec.FormatVersion,
      scenarioId = scenarioId,
      seed = seed,
      rulesHash = rulesHash,
      totalTicks = totalTicks,
      finalStateHash = finalStateHash,
      commandsByTick = commandsByTick,
    )
  end toReplayFile

end ReplayLog

object ReplayLog:
  def empty(seed: Long): ReplayLog = ReplayLog(seed = seed, totalTicks = 0L, commandsByTick = Map.empty)

  def fromReplayFile(file: ReplayFile): ReplayLog =
    ReplayLog(seed = file.seed, totalTicks = file.totalTicks, commandsByTick = file.commandsByTick)
  end fromReplayFile
end ReplayLog

/** Decorator around any `CommandSource[F]` that records every executed tick's commands into a `ReplayLog`. */
final class RecordingCommandSource[F[_]: { Sync }] private (
  underlying: CommandSource[F],
  logRef: Ref[F, ReplayLog],
) extends CommandSource[F]:

  val snapshotLog: F[ReplayLog] = logRef.get

  override def commandsForTick(tick: Tick): F[Vector[PlayerCommand]] =
    for
      commands <- underlying.commandsForTick(tick)
      _ <- logRef.update(_.record(tick, commands))
    yield commands
  end commandsForTick

end RecordingCommandSource

object RecordingCommandSource:
  def wrap[F[_]: { Sync }](seed: Long, underlying: CommandSource[F]): F[RecordingCommandSource[F]] =
    Ref.of[F, ReplayLog](ReplayLog.empty(seed)).map(RecordingCommandSource(underlying, _))
  end wrap
end RecordingCommandSource

/** Structured outcome of replaying and verifying a `.bsrep` `ReplayFile` headlessly. */
enum ReplayVerificationResult(val tag: Int) derives CanEqual:
  case Verified(scenarioId: String, totalTicks: Long, commandCount: Int, computedHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.TagVerified)
  case ReplayedWithoutExpectedHash(scenarioId: String, totalTicks: Long, commandCount: Int, computedHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.TagReplayedWithoutExpectedHash)
  case RulesHashMismatch(scenarioId: String, expectedRulesHash: Long, actualRulesHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.TagRulesHashMismatch)
  case StateHashMismatch(scenarioId: String, totalTicks: Long, expectedHash: Long, computedHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.TagStateHashMismatch)
  case UnknownScenario(scenarioId: String)
      extends ReplayVerificationResult(ReplayVerificationResult.TagUnknownScenario)

  def isSuccess: Boolean =
    tag == ReplayVerificationResult.TagVerified ||
      tag == ReplayVerificationResult.TagReplayedWithoutExpectedHash
  end isSuccess
end ReplayVerificationResult

object ReplayVerificationResult:
  inline val TagVerified = 0
  inline val TagReplayedWithoutExpectedHash = 1
  inline val TagRulesHashMismatch = 2
  inline val TagStateHashMismatch = 3
  inline val TagUnknownScenario = 4
end ReplayVerificationResult

/** Pure file I/O helpers for saving and loading `.bsrep` binary replay files on disk. */
object ReplayStorage:
  private val TimestampFormatter: DateTimeFormatter =
    DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss").nn.withZone(ZoneOffset.UTC).nn

  /** Builds a filesystem-safe `.bsrep` filename incorporating UTC timestamp, scenario ID, and label. */
  def defaultFileName(scenarioId: String, label: String, timestamp: Instant = Instant.now().nn): String =
    val ts: String = TimestampFormatter.format(timestamp).nn
    val safeScenario: String = sanitizeSegment(scenarioId, fallback = "match")
    val safeLabel: String = sanitizeSegment(label, fallback = "replay")
    s"$ts-$safeScenario-$safeLabel${ReplayCodec.FileExtension}"
  end defaultFileName

  /** Writes `replay` to `path`, creating parent directories automatically. */
  def save[F[_]: { Sync as sync }](path: Path, replay: ReplayFile): F[Path] =
    val bytes: Array[Byte] = ReplayCodec.encode(replay)
    sync.blocking:
      Option(path.getParent).foreach(Files.createDirectories(_))
      Files.write(path, bytes).nn
  end save

  /** Reads and decodes a `.bsrep` replay file from `path`. */
  def load[F[_]: { Sync as sync }](path: Path): F[Either[CodecError, ReplayFile]] =
    sync.blocking(Files.readAllBytes(path).nn).map(ReplayCodec.decode)
  end load

  private def sanitizeSegment(raw: String, fallback: String): String =
    val cleaned: String = raw.trim.nn.replaceAll("[^A-Za-z0-9_-]", "_").nn
    if cleaned.isEmpty then fallback else cleaned
  end sanitizeSegment

end ReplayStorage

/** Verifies that replaying a `ReplayLog` or `.bsrep` `ReplayFile` reproduces deterministic state bit-for-bit. */
object ReplayVerifier:

  def replay(initialState: GameState, rules: GameRules, log: ReplayLog): GameState =
    val (replayedState, _) = Simulation.runScript(initialState, rules, log.commandsByTick, log.totalTicks)
    replayedState
  end replay

  def verify(
    initialState: GameState,
    rules: GameRules,
    log: ReplayLog,
    expectedFinalState: GameState,
  ): Boolean =
    replay(initialState, rules, log) == expectedFinalState
  end verify

  /** Headlessly replays `file` at max CPU speed and validates both `rulesHash` and `finalStateHash`. */
  def verifyFile(file: ReplayFile): ReplayVerificationResult =
    ScenarioRegistry.find(file.scenarioId) match
      case None =>
        ReplayVerificationResult.UnknownScenario(file.scenarioId)
      case Some(scenario: Scenario) =>
        if scenario.rulesHash != file.rulesHash then
          ReplayVerificationResult.RulesHashMismatch(
            scenarioId = file.scenarioId,
            expectedRulesHash = file.rulesHash,
            actualRulesHash = scenario.rulesHash,
          )
        else
          val initialState: GameState = scenario.buildInitialState(file.seed)
          val log: ReplayLog = ReplayLog.fromReplayFile(file)
          val finalState: GameState = replay(initialState, scenario.rules, log)
          val computedHash: Long = StateHash.compute(finalState)
          file.finalStateHash match
            case None =>
              ReplayVerificationResult.ReplayedWithoutExpectedHash(
                scenarioId = file.scenarioId,
                totalTicks = file.totalTicks,
                commandCount = file.commandCount,
                computedHash = computedHash,
              )
            case Some(expected) if expected == computedHash =>
              ReplayVerificationResult.Verified(
                scenarioId = file.scenarioId,
                totalTicks = file.totalTicks,
                commandCount = file.commandCount,
                computedHash = computedHash,
              )
            case Some(expected) =>
              ReplayVerificationResult.StateHashMismatch(
                scenarioId = file.scenarioId,
                totalTicks = file.totalTicks,
                expectedHash = expected,
                computedHash = computedHash,
              )
  end verifyFile

end ReplayVerifier
