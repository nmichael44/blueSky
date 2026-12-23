package bluesky.engine

import bluesky.core.math.Vec2
import bluesky.core.model.{ GameRules, GameState, Tick, UnitOrder }
import bluesky.core.scenario.{ Scenario, ScenarioRegistry }
import bluesky.core.sim.{ CommandPayload, PlayerCommand, Simulation, StateHash }
import bluesky.protocol.{ CodecError, ReplayCodec, ReplayFile }
import cats.Applicative
import cats.effect.{ Ref, Sync }
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import java.nio.file.{ Files, Path }
import java.time.{ Instant, ZoneOffset }
import java.time.format.DateTimeFormatter
import java.util.Locale
import scala.annotation.switch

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
      extends ReplayVerificationResult(ReplayVerificationResult.VerifiedTag)
  case ReplayedWithoutExpectedHash(scenarioId: String, totalTicks: Long, commandCount: Int, computedHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.ReplayedWithoutExpectedHashTag)
  case RulesHashMismatch(scenarioId: String, expectedRulesHash: Long, actualRulesHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.RulesHashMismatchTag)
  case StateHashMismatch(scenarioId: String, totalTicks: Long, expectedHash: Long, computedHash: Long)
      extends ReplayVerificationResult(ReplayVerificationResult.StateHashMismatchTag)
  case UnknownScenario(scenarioId: String)
      extends ReplayVerificationResult(ReplayVerificationResult.UnknownScenarioTag)

  def isSuccess: Boolean =
    tag == ReplayVerificationResult.VerifiedTag ||
      tag == ReplayVerificationResult.ReplayedWithoutExpectedHashTag
  end isSuccess
end ReplayVerificationResult

object ReplayVerificationResult:
  inline val VerifiedTag = 0
  inline val ReplayedWithoutExpectedHashTag = 1
  inline val RulesHashMismatchTag = 2
  inline val StateHashMismatchTag = 3
  inline val UnknownScenarioTag = 4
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

/** Renders a decoded `.bsrep` `ReplayFile` into a human-readable summary and chronological command log. */
object ReplayFormatter:

  def format(file: ReplayFile): String =
    val sb: StringBuilder = StringBuilder()
    val durationSec: Double = file.totalTicks.toDouble / Tick.TicksPerSecond.toDouble
    val durationStr: String = String.format(Locale.ROOT, "%.1f", durationSec).nn
    val hashStr: String = file.finalStateHash.fold("(none)")(_.toString)

    sb.append(s"=== BlueSky Replay (.bsrep v${file.formatVersion}) ===\n")
      .append(s"Scenario:        ${file.scenarioId}\n")
      .append(s"Seed:            ${file.seed}\n")
      .append(s"RulesHash:       ${file.rulesHash}\n")
      .append(s"TotalTicks:      ${file.totalTicks} (${durationStr}s @ ${Tick.TicksPerSecond} Hz)\n")
      .append(s"FinalStateHash:  $hashStr\n")
      .append(s"NonEmptyTurns:   ${file.nonEmptyTurnCount} (${file.commandCount} commands)\n")

    val sortedTurns: Vector[(Tick, Vector[PlayerCommand])] =
      file.commandsByTick.iterator
        .filter((_, cmds) => cmds.nonEmpty)
        .toVector
        .sortBy((tick, _) => tick.value)

    if sortedTurns.nonEmpty then
      sb.append("\n--- Commands ---\n")
      sortedTurns.foreach: (tick, cmds) =>
        val tickLabel: String = String.format(Locale.ROOT, "%05d", tick.value).nn
        cmds.foreach: cmd =>
          sb.append(s"  t=$tickLabel  P${cmd.playerId.value}  ${formatPayload(cmd.payload)}\n")

    sb.toString
  end format

  private def formatPayload(payload: CommandPayload): String =
    (payload.tag: @switch) match
      case CommandPayload.SpawnUnitTag =>
        val p: CommandPayload.SpawnUnit = payload.asInstanceOf[CommandPayload.SpawnUnit]
        s"SpawnUnit(kind=${p.kind.value}, pos=${formatVec2(p.position)})"
      case CommandPayload.SpawnResourceNodeTag =>
        val p: CommandPayload.SpawnResourceNode = payload.asInstanceOf[CommandPayload.SpawnResourceNode]
        s"SpawnResourceNode(kind=${p.kind}, pos=${formatVec2(p.position)}, amount=${p.amount})"
      case CommandPayload.IssueOrderTag =>
        val p: CommandPayload.IssueOrder = payload.asInstanceOf[CommandPayload.IssueOrder]
        val ids: String = p.entityIds.map(_.value).mkString("[", ", ", "]")
        val qSuffix: String = if p.queued then ", queued=true" else ""
        s"IssueOrder(entities=$ids, order=${formatOrder(p.order)}$qSuffix)"
      case CommandPayload.StopUnitsTag =>
        val p: CommandPayload.StopUnits = payload.asInstanceOf[CommandPayload.StopUnits]
        s"StopUnits(entities=${p.entityIds.map(_.value).mkString("[", ", ", "]")})"
      case CommandPayload.TrainUnitTag =>
        val p: CommandPayload.TrainUnit = payload.asInstanceOf[CommandPayload.TrainUnit]
        s"TrainUnit(building=${p.buildingId.value}, unitKind=${p.unitKind.value})"
      case CommandPayload.PlaceBuildingTag =>
        val p: CommandPayload.PlaceBuilding = payload.asInstanceOf[CommandPayload.PlaceBuilding]
        val qSuffix: String = if p.queued then ", queued=true" else ""
        s"PlaceBuilding(worker=${p.workerId.value}, kind=${p.buildingKind.value}, " +
          s"anchor=(${p.anchor.x}, ${p.anchor.y})$qSuffix)"
      case CommandPayload.DebugDealDamageTag =>
        val p: CommandPayload.DebugDealDamage = payload.asInstanceOf[CommandPayload.DebugDealDamage]
        s"DebugDealDamage(target=${p.target.value}, amount=${formatFixed(p.amount.toDouble)})"
      case CommandPayload.CancelProductionTag =>
        val p: CommandPayload.CancelProduction = payload.asInstanceOf[CommandPayload.CancelProduction]
        s"CancelProduction(building=${p.buildingId.value}, slot=${p.queueIndex})"
      case CommandPayload.CancelConstructionTag =>
        s"CancelConstruction(building=${payload.asInstanceOf[CommandPayload.CancelConstruction].buildingId.value})"
      case CommandPayload.ReturnCargoTag =>
        val p: CommandPayload.ReturnCargo = payload.asInstanceOf[CommandPayload.ReturnCargo]
        s"ReturnCargo(entities=${p.entityIds.map(_.value).mkString("[", ", ", "]")})"
      case CommandPayload.HaltConstructionTag =>
        val p: CommandPayload.HaltConstruction = payload.asInstanceOf[CommandPayload.HaltConstruction]
        s"HaltConstruction(entities=${p.entityIds.map(_.value).mkString("[", ", ", "]")})"
      case other =>
        s"UnknownCommand(tag=$other)"
  end formatPayload

  private def formatOrder(order: UnitOrder): String =
    (order.tag: @switch) match
      case UnitOrder.StopTag =>
        "Stop"
      case UnitOrder.MoveToTag =>
        s"MoveTo(${formatVec2(order.asInstanceOf[UnitOrder.MoveTo].target)})"
      case UnitOrder.AttackTag =>
        s"Attack(target=${order.asInstanceOf[UnitOrder.Attack].targetId.value})"
      case UnitOrder.AttackMoveTag =>
        s"AttackMove(${formatVec2(order.asInstanceOf[UnitOrder.AttackMove].target)})"
      case UnitOrder.GatherTag =>
        s"Gather(resource=${order.asInstanceOf[UnitOrder.Gather].resourceId.value})"
      case UnitOrder.BuildTag =>
        val b: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
        s"Build(kind=${b.buildingKind.value}, anchor=(${b.anchor.x}, ${b.anchor.y}))"
      case UnitOrder.HoldPositionTag =>
        "HoldPosition"
      case UnitOrder.PatrolTag =>
        val p: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
        val ret: String = p.returnPoint.fold("")(r => s", return=${formatVec2(r)}")
        s"Patrol(target=${formatVec2(p.target)}$ret)"
      case UnitOrder.ConstructTag =>
        s"Construct(building=${order.asInstanceOf[UnitOrder.Construct].buildingId.value})"
      case other =>
        s"UnknownOrder(tag=$other)"
  end formatOrder

  private def formatVec2(v: Vec2): String =
    s"(${formatFixed(v.x.toDouble)}, ${formatFixed(v.y.toDouble)})"
  end formatVec2

  private def formatFixed(value: Double): String =
    String.format(Locale.ROOT, "%.2f", value).nn
  end formatFixed

end ReplayFormatter
