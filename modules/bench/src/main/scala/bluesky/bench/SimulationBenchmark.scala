package bluesky.bench

import bluesky.core.model.{ GameRules, GameState, TileCoord }
import bluesky.core.sim.*
import bluesky.core.world.FlowField
import bluesky.engine.{ ParallelStepper, SequentialStepper, SimulationStepper }
import cats.effect.{ ExitCode, IO, IOApp }
import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import java.util.Locale
import scala.collection.immutable.IntMap

/** Reproducible headless SC2-scale (`160x160`, 500-unit) simulation benchmark.
  *
  * Usage: `sbt "bench/run"` or `sbt "bench/run --warmup 60 --ticks 120 --json bench.json"`
  */
object SimulationBenchmark extends IOApp:
  private inline val DefaultWarmupTicks = 60
  private inline val DefaultMeasuredTicks = 120
  private inline val JitWarmupRounds = 2
  private inline val TickBudgetMs = 50.0
  private inline val NanosPerMs = 1_000_000.0
  private inline val PercentScale = 100.0
  private inline val P50Quantile = 0.50
  private inline val P95Quantile = 0.95
  private inline val P99Quantile = 0.99
  private inline val Zero = 0
  private inline val ZeroLong = 0L
  private inline val One = 1
  private inline val FlagWarmup = "--warmup"
  private inline val FlagTicks = "--ticks"
  private inline val FlagJson = "--json"

  private final case class BenchConfig(
    warmupTicks: Int,
    measuredTicks: Int,
    jsonOutput: Option[Path],
  )

  private final case class StepStats(
    label: String,
    tickNanos: Array[Long],
    finalState: GameState,
    finalHash: Long,
  ):
    val sortedNanos: Array[Long] =
      val copy: Array[Long] = tickNanos.clone()
      java.util.Arrays.sort(copy)
      copy

    val avgMs: Double =
      if tickNanos.isEmpty then 0.0
      else tickNanos.sum.toDouble / tickNanos.length.toDouble / NanosPerMs

    val p50Ms: Double = percentileMs(P50Quantile)
    val p95Ms: Double = percentileMs(P95Quantile)
    val p99Ms: Double = percentileMs(P99Quantile)
    val maxMs: Double = if sortedNanos.isEmpty then 0.0 else sortedNanos(sortedNanos.length - One).toDouble / NanosPerMs

    private def percentileMs(q: Double): Double =
      if sortedNanos.isEmpty then 0.0
      else
        val idx: Int = math.min(sortedNanos.length - One, math.max(Zero, (q * (sortedNanos.length - One)).round.toInt))
        sortedNanos(idx).toDouble / NanosPerMs
    end percentileMs
  end StepStats

  private final case class PhaseTotals(
    commandNanos: Long,
    economyNanos: Long,
    flowFieldNanos: Long,
    movementNanos: Long,
    combatNanos: Long,
    resolutionNanos: Long,
    spatialNanos: Long,
    visionNanos: Long,
    goalSamples: Long,
    ticks: Int,
  ):
    val totalNanos: Long =
      commandNanos + economyNanos + flowFieldNanos + movementNanos +
        combatNanos + resolutionNanos + spatialNanos + visionNanos
  end PhaseTotals

  override def run(args: List[String]): IO[ExitCode] =
    parseArgs(args) match
      case Left(err) =>
        IO.consoleForIO.errorln(s"Invalid arguments: $err").as(ExitCode.Error)
      case Right(cfg) =>
        runBenchmark(cfg)
  end run

  private def parseArgs(args: List[String]): Either[String, BenchConfig] =
    def loop(rem: List[String], acc: BenchConfig): Either[String, BenchConfig] =
      rem match
        case Nil                         => Right(acc)
        case FlagWarmup :: value :: tail =>
          value.toIntOption.filter(_ >= Zero) match
            case Some(n) => loop(tail, acc.copy(warmupTicks = n))
            case None    => Left(s"Invalid integer for $FlagWarmup: $value")
        case FlagTicks :: value :: tail =>
          value.toIntOption.filter(_ > Zero) match
            case Some(n) => loop(tail, acc.copy(measuredTicks = n))
            case None    => Left(s"Invalid positive integer for $FlagTicks: $value")
        case FlagJson :: value :: tail =>
          val trimmed: String = value.trim.nn
          if trimmed.isEmpty then Left(s"Path for $FlagJson cannot be empty")
          else loop(tail, acc.copy(jsonOutput = Some(Path.of(trimmed).nn)))
        case other :: _ =>
          Left(s"Unrecognized or incomplete flag: $other")
    end loop

    loop(args, BenchConfig(DefaultWarmupTicks, DefaultMeasuredTicks, None))
  end parseArgs

  private def runBenchmark(cfg: BenchConfig): IO[ExitCode] =
    val (initialState, _) = StressScenario.buildInitial()
    val rules: GameRules = StressScenario.rules
    val cores: Int = Runtime.getRuntime.nn.availableProcessors()
    val javaVer: String = System.getProperty("java.version").nn

    val seqStepper: SimulationStepper[IO] = SequentialStepper[IO]()
    val parStepper: SimulationStepper[IO] = ParallelStepper[IO]()

    for
      _ <- IO.println("=== BlueSky SC2-Scale Simulation Benchmark ===")
      _ <- IO.println(
        s"Map: ${StressScenario.ArenaWidth}x${StressScenario.ArenaHeight} " +
          s"(${StressScenario.ArenaWidth * StressScenario.ArenaHeight} tiles) | " +
          s"Initial entities: ${initialState.entityCount} " +
          s"(${StressScenario.TotalCombatUnits} combat, ${StressScenario.TotalWorkers} workers)",
      )
      _ <- IO.println(
        s"JVM: Java $javaVer | CPU cores: $cores | " +
          s"Warmup: ${cfg.warmupTicks} ticks | Measured: ${cfg.measuredTicks} ticks | Budget: ${TickBudgetMs} ms/tick",
      )
      _ <- IO.println("")

      // Untimed C2 JIT warmup so per-phase breakdown and both steppers measure steady-state compiled code
      _ <- warmupJvm(seqStepper, parStepper, initialState, rules, cfg)

      // End-to-end Sequential vs Parallel measurements + warm per-phase breakdown
      seqStats <- measureStepper("SequentialStepper", seqStepper, initialState, rules, cfg)
      parStats <- measureStepper("ParallelStepper", parStepper, initialState, rules, cfg)
      phaseTotals <- IO.blocking(measurePhaseBreakdown(initialState, rules, cfg))
      _ <- printPhaseBreakdown(phaseTotals)
      _ <- printComparison(seqStats, parStats)
      _ <- cfg.jsonOutput match
        case Some(path) => writeJsonReport(path, cfg, initialState.entityCount, cores, phaseTotals, seqStats, parStats)
        case None       => IO.unit
    yield
      if seqStats.finalHash == parStats.finalHash then ExitCode.Success
      else ExitCode.Error
  end runBenchmark

  private def warmupJvm(
    seqStepper: SimulationStepper[IO],
    parStepper: SimulationStepper[IO],
    initial: GameState,
    rules: GameRules,
    cfg: BenchConfig,
  ): IO[Unit] =
    def runRound(remaining: Int): IO[Unit] =
      if remaining <= 0 then IO.unit
      else
        for
          _ <- IO.blocking(measurePhaseBreakdown(initial, rules, cfg))
          _ <- measureStepper("WarmupSeq", seqStepper, initial, rules, cfg)
          _ <- measureStepper("WarmupPar", parStepper, initial, rules, cfg)
          _ <- runRound(remaining - 1)
        yield ()
    end runRound

    runRound(JitWarmupRounds)
  end warmupJvm

  private def measureStepper(
    label: String,
    stepper: SimulationStepper[IO],
    initial: GameState,
    rules: GameRules,
    cfg: BenchConfig,
  ): IO[StepStats] =
    def advance(state: GameState, remaining: Int, collect: Option[Array[Long]], idx: Int): IO[GameState] =
      if remaining <= Zero then IO.pure(state)
      else
        val cmds: Vector[PlayerCommand] = StressScenario.commandsForTick(state)
        for
          t0 <- IO.monotonic
          (next, _) <- stepper.step(state, cmds, rules)
          t1 <- IO.monotonic
          _ = collect.foreach(arr => arr(idx) = (t1 - t0).toNanos)
          res <- advance(next, remaining - One, collect, idx + One)
        yield res
    end advance

    for
      warmed <- advance(initial, cfg.warmupTicks, None, Zero)
      samples = new Array[Long](cfg.measuredTicks)
      finished <- advance(warmed, cfg.measuredTicks, Some(samples), Zero)
    yield StepStats(label, samples, finished, StateHash.compute(finished))
  end measureStepper

  private def measurePhaseBreakdown(
    initial: GameState,
    rules: GameRules,
    cfg: BenchConfig,
  ): PhaseTotals =
    var state: GameState = initial
    var i: Int = Zero
    while i < cfg.warmupTicks do
      val cmds: Vector[PlayerCommand] = StressScenario.commandsForTick(state)
      state = Simulation.step(state, cmds, rules)._1
      i += One

    var cmdNs: Long = ZeroLong
    var econNs: Long = ZeroLong
    var flowNs: Long = ZeroLong
    var moveNs: Long = ZeroLong
    var combatNs: Long = ZeroLong
    var resNs: Long = ZeroLong
    var spatialNs: Long = ZeroLong
    var visionNs: Long = ZeroLong
    var goalCountSum: Long = ZeroLong

    var m: Int = Zero
    while m < cfg.measuredTicks do
      val cmds: Vector[PlayerCommand] = StressScenario.commandsForTick(state)

      val t0: Long = System.nanoTime()
      val (cmdDeltas, _) = CommandPhase.run(state, cmds, rules)
      val (afterCmd, _) = Reducer.applyDeltas(state, cmdDeltas, rules)
      val t1: Long = System.nanoTime()

      val (econDeltas, _) = EconomyPhase.run(afterCmd, rules)
      val (afterEcon, _) = Reducer.applyDeltas(afterCmd, econDeltas, rules)
      val t2: Long = System.nanoTime()

      val standing: StandingUnits = StandingUnits.of(afterEcon)
      val goals: IntMap[Vector[TileCoord]] = MovementPhase.collectGoals(afterEcon, standing, rules)
      goalCountSum += goals.valuesIterator.map(_.size.toLong).sum
      val (routes, updatedCachesOpt) = MovementPhase.resolveRoutesSequential(goals, afterEcon, standing, rules)
      val t3: Long = System.nanoTime()

      val allEntities: EntityShard = EntityShard.allOf(afterEcon.entities)
      val moveRes: MovementShardResult = MovementPhase.runShard(allEntities, afterEcon, standing, rules, routes)
      val moveDeltas: Vector[WorldDelta] = MovementPhase.mergeShards(Vector(moveRes))
      val allMoveDeltas: Vector[WorldDelta] = moveDeltas ++ updatedCachesOpt.map(WorldDelta.SetFlowFieldCaches(_))
      val (afterMove, _) = Reducer.applyDeltas(afterEcon, allMoveDeltas, rules)
      val t4: Long = System.nanoTime()

      val (combatDeltas, _) = CombatPhase.run(afterMove, rules, moveRes.acquiredTargets)
      val (afterCombat, _) = Reducer.applyDeltas(afterMove, combatDeltas, rules)
      val t5: Long = System.nanoTime()

      val (resDeltas, _) = ResolutionPhase.run(afterCombat, rules)
      val (afterRes, _) = Reducer.applyDeltas(afterCombat, resDeltas, rules)
      val t6: Long = System.nanoTime()

      val (spatialDeltas, _) = SpatialPhase.run(afterRes, rules)
      val (afterSpatial, _) = Reducer.applyDeltas(afterRes, spatialDeltas, rules)
      val t7: Long = System.nanoTime()

      val (visionDeltas, _) = VisionPhase.run(afterSpatial, rules)
      val (afterVision, _) = Reducer.applyDeltas(afterSpatial, visionDeltas, rules)
      val (finalState, _) = Reducer.applyDeltas(afterVision, Vector(WorldDelta.AdvanceTick), rules)
      val t8: Long = System.nanoTime()

      cmdNs += (t1 - t0)
      econNs += (t2 - t1)
      flowNs += (t3 - t2)
      moveNs += (t4 - t3)
      combatNs += (t5 - t4)
      resNs += (t6 - t5)
      spatialNs += (t7 - t6)
      visionNs += (t8 - t7)

      state = finalState
      m += One

    PhaseTotals(
      commandNanos = cmdNs,
      economyNanos = econNs,
      flowFieldNanos = flowNs,
      movementNanos = moveNs,
      combatNanos = combatNs,
      resolutionNanos = resNs,
      spatialNanos = spatialNs,
      visionNanos = visionNs,
      goalSamples = goalCountSum,
      ticks = cfg.measuredTicks,
    )
  end measurePhaseBreakdown

  private def printPhaseBreakdown(p: PhaseTotals): IO[Unit] =
    val avgGoals: Double = p.goalSamples.toDouble / p.ticks.toDouble
    val totalMs: Double = p.totalNanos.toDouble / p.ticks.toDouble / NanosPerMs

    def fmtRow(name: String, nanos: Long): String =
      val ms: Double = nanos.toDouble / p.ticks.toDouble / NanosPerMs
      val pct: Double = if p.totalNanos > ZeroLong then nanos.toDouble / p.totalNanos.toDouble * PercentScale else 0.0
      f"  $name%-14s $ms%7.3f ms/tick  ($pct%5.1f%%)"
    end fmtRow

    val lines: Vector[String] = Vector(
      f"--- Sequential Per-Phase Breakdown (avg active flow-field goals/tick: $avgGoals%.1f) ---",
      fmtRow("Command", p.commandNanos),
      fmtRow("Economy", p.economyNanos),
      fmtRow("FlowFields", p.flowFieldNanos),
      fmtRow("Movement", p.movementNanos),
      fmtRow("Combat", p.combatNanos),
      fmtRow("Resolution", p.resolutionNanos),
      fmtRow("SpatialGrid", p.spatialNanos),
      fmtRow("VisionGrid", p.visionNanos),
      f"  ${"TOTAL"}%-14s $totalMs%7.3f ms/tick  (100.0%%)",
      "",
    )
    IO.println(lines.mkString(System.lineSeparator().nn))
  end printPhaseBreakdown

  private def printComparison(seq: StepStats, par: StepStats): IO[Unit] =
    def fmtStats(s: StepStats): String =
      val budgetPct: Double = (s.avgMs / TickBudgetMs) * PercentScale
      f"  ${s.label}%-18s avg=${s.avgMs}%6.2f ms | p50=${s.p50Ms}%6.2f | p95=${s.p95Ms}%6.2f | " +
        f"p99=${s.p99Ms}%6.2f | max=${s.maxMs}%6.2f ms  (${budgetPct}%5.1f%% of 50ms budget)"
    end fmtStats

    val speedup: Double = if par.avgMs > 0.0 then seq.avgMs / par.avgMs else 0.0
    val bitIdentical: Boolean = seq.finalHash == par.finalHash
    val lines: Vector[String] = Vector(
      "--- End-to-End Stepper Comparison ---",
      fmtStats(seq),
      fmtStats(par),
      f"  Parallel speedup: ${speedup}%.2fx | Surviving entities: ${par.finalState.entityCount} | " +
        s"Bit-identical StateHash: $bitIdentical (${par.finalHash})",
    )
    IO.println(lines.mkString(System.lineSeparator().nn))
  end printComparison

  private def writeJsonReport(
    path: Path,
    cfg: BenchConfig,
    initialEntities: Int,
    cores: Int,
    p: PhaseTotals,
    seq: StepStats,
    par: StepStats,
  ): IO[Unit] =
    def fmtNum(v: Double): String = String.format(Locale.US, "%.4f", Double.box(v)).nn
    def phaseMs(ns: Long): String = fmtNum(ns.toDouble / p.ticks.toDouble / NanosPerMs)

    val avgGoals: Double = p.goalSamples.toDouble / p.ticks.toDouble
    val bitIdentical: Boolean = seq.finalHash == par.finalHash
    val json: String =
      s"""{
         |  "mapWidth": ${StressScenario.ArenaWidth},
         |  "mapHeight": ${StressScenario.ArenaHeight},
         |  "initialEntities": $initialEntities,
         |  "survivingEntities": ${par.finalState.entityCount},
         |  "warmupTicks": ${cfg.warmupTicks},
         |  "measuredTicks": ${cfg.measuredTicks},
         |  "avgGoals": ${fmtNum(avgGoals)},
         |  "cores": $cores,
         |  "bitIdentical": $bitIdentical,
         |  "stateHash": "${par.finalHash}",
         |  "phasesMs": {
         |    "command": ${phaseMs(p.commandNanos)},
         |    "economy": ${phaseMs(p.economyNanos)},
         |    "flowFields": ${phaseMs(p.flowFieldNanos)},
         |    "movement": ${phaseMs(p.movementNanos)},
         |    "combat": ${phaseMs(p.combatNanos)},
         |    "resolution": ${phaseMs(p.resolutionNanos)},
         |    "spatialGrid": ${phaseMs(p.spatialNanos)},
         |    "visionGrid": ${phaseMs(p.visionNanos)},
         |    "total": ${phaseMs(p.totalNanos)}
         |  },
         |  "sequential": {
         |    "avgMs": ${fmtNum(seq.avgMs)},
         |    "p50Ms": ${fmtNum(seq.p50Ms)},
         |    "p95Ms": ${fmtNum(seq.p95Ms)},
         |    "p99Ms": ${fmtNum(seq.p99Ms)},
         |    "maxMs": ${fmtNum(seq.maxMs)}
         |  },
         |  "parallel": {
         |    "avgMs": ${fmtNum(par.avgMs)},
         |    "p50Ms": ${fmtNum(par.p50Ms)},
         |    "p95Ms": ${fmtNum(par.p95Ms)},
         |    "p99Ms": ${fmtNum(par.p99Ms)},
         |    "maxMs": ${fmtNum(par.maxMs)}
         |  }
         |}
         |""".stripMargin

    IO.blocking:
      Option(path.toAbsolutePath.nn.getParent).foreach(Files.createDirectories(_))
      Files.writeString(path, json, StandardCharsets.UTF_8)
      ()
  end writeJsonReport

end SimulationBenchmark
