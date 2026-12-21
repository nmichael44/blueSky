package bluesky.engine

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }
import cats.effect.IO
import munit.CatsEffectSuite

final class ParallelStepperSuite extends CatsEffectSuite:

  private inline val Seed = 2026L
  private inline val MapSize = 32
  private inline val WallX = 16
  private inline val GapY = 24
  private inline val UnitsPerGroup = 60
  private inline val TotalTicks = 60L
  private inline val TestShardSize = 16
  private inline val UnitSpeed = 4
  private inline val UnitHp = 50

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineKind: UnitKindId = UnitKindId(1)

  private val walledMap: StaticMap =
    StaticMap.fromBuilder(MapSize, MapSize): (x, y) =>
      if x == WallX && y != GapY then Tile.Wall else Tile.Open

  private val rules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(UnitHp),
        moveSpeed = Fixed.fromInt(UnitSpeed),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
        weapon = Some(WeaponSpec(damage = Fixed.fromInt(6), range = Fixed.fromInt(5), cooldownTicks = 12)),
        sightRange = Fixed.fromInt(8),
      ),
    ),
    map = walledMap,
  )

  private def initialMatch: GameState =
    GameState.initial(
      seed = Seed,
      players = Vector(
        PlayerState(player1, 50, 0, 0, 200, 0),
        PlayerState(player2, 50, 0, 0, 200, 0),
      ),
    )
  end initialMatch

  test("ParallelStepper with multi-core parTraverse matches pure sequential Simulation bit-for-bit"):
    val p1Spawns: Vector[PlayerCommand] = (0 until UnitsPerGroup).map: i =>
      val x: Int = 2 + (i % 6)
      val y: Int = 2 + (i / 6)
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    val p2Spawns: Vector[PlayerCommand] = (0 until UnitsPerGroup).map: i =>
      val x: Int = 22 + (i % 6)
      val y: Int = 2 + (i / 6)
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    val p1Ids: Vector[EntityId] = (1 to UnitsPerGroup).map(EntityId(_)).toVector
    val p2Ids: Vector[EntityId] = ((UnitsPerGroup + 1) to (UnitsPerGroup * 2)).map(EntityId(_)).toVector

    val script: Map[Tick, Vector[PlayerCommand]] = Map(
      Tick(0L) -> (p1Spawns ++ p2Spawns),
      Tick(1L) -> Vector(
        PlayerCommand(
          Tick(1L),
          player1,
          CommandPayload.IssueOrder(p1Ids, UnitOrder.MoveTo(Vec2.fromInts(26, 10)), queued = false),
        ),
        PlayerCommand(
          Tick(1L),
          player2,
          CommandPayload.IssueOrder(p2Ids, UnitOrder.MoveTo(Vec2.fromInts(6, 10)), queued = false),
        ),
      ),
    )

    val (expectedState, _) = Simulation.runScript(initialMatch, rules, script, TotalTicks)

    val parallelProgram: IO[GameState] =
      for
        source = ScriptedCommandSource[IO](script)
        engine <- SimulationEngine.createParallel[IO](
          initialState = initialMatch,
          rules = rules,
          commandSource = source,
          shardSize = TestShardSize,
        )
        result <- (1L to TotalTicks).foldLeft(IO.pure(initialMatch))((acc, _) => acc.flatMap(_ => engine.stepOnce))
      yield result

    parallelProgram.map: parallelState =>
      assertEquals(parallelState, expectedState)
      assertEquals(parallelState.entityCount, UnitsPerGroup * 2)

end ParallelStepperSuite
