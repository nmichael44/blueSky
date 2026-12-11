package bluesky.app

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.{ CommandPayload, PlayerCommand }
import bluesky.core.world.{ StaticMap, Tile }
import bluesky.engine.{ LocalCommandQueue, SimulationEngine }
import bluesky.renderer.JavaFxClient
import cats.effect.{ IO, IOApp }
import cats.syntax.foldable.*

object Main extends IOApp.Simple:

  private inline val MatchSeed = 2026L
  private inline val ArenaWidth = 40
  private inline val ArenaHeight = 28
  private inline val CenterWallX = 20
  private inline val TopGapStartY = 6
  private inline val TopGapEndY = 9
  private inline val BottomGapStartY = 18
  private inline val BottomGapEndY = 21
  private inline val MarineHp = 45
  private inline val ScoutHp = 75
  private inline val MarineSpeed = 4
  private inline val ScoutSpeed = 6
  private inline val Player1Marines = 20
  private inline val Player1Scouts = 4
  private inline val Player2Marines = 15
  private inline val SquadCols = 5
  private inline val InitialMinerals = 50
  private inline val InitialSupplyCap = 100

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)
  private val marineKind: UnitKindId = UnitKindId(1)
  private val scoutKind: UnitKindId = UnitKindId(2)

  private val demoMap: StaticMap =
    StaticMap.fromBuilder(ArenaWidth, ArenaHeight): (x, y) =>
      val inTopGap: Boolean = y >= TopGapStartY && y <= TopGapEndY
      val inBottomGap: Boolean = y >= BottomGapStartY && y <= BottomGapEndY
      if x == CenterWallX && !inTopGap && !inBottomGap then Tile.Wall
      else if x == CenterWallX then Tile.Ramp
      else Tile.Open

  private val demoRules: GameRules = GameRules.fromSpecs(
    specs = Seq(
      UnitSpec(
        kind = marineKind,
        name = "Marine",
        maxHp = Fixed.fromInt(MarineHp),
        moveSpeed = Fixed.fromInt(MarineSpeed),
        radius = Fixed.fromRatio(3L, 8L),
        supplyCost = 1,
        layer = MovementLayer.Ground,
      ),
      UnitSpec(
        kind = scoutKind,
        name = "Scout",
        maxHp = Fixed.fromInt(ScoutHp),
        moveSpeed = Fixed.fromInt(ScoutSpeed),
        radius = Fixed.fromRatio(2L, 5L),
        supplyCost = 2,
        layer = MovementLayer.Air,
      ),
    ),
    map = demoMap,
  )

  private val initialState: GameState =
    GameState.initial(
      seed = MatchSeed,
      players = Vector(
        PlayerState(player1, InitialMinerals, 0, 0, InitialSupplyCap),
        PlayerState(player2, InitialMinerals, 0, 0, InitialSupplyCap),
      ),
    )

  private val initialSpawns: Vector[PlayerCommand] =
    val p1Marines: Vector[PlayerCommand] = (0 until Player1Marines).map: i =>
      val x: Int = 4 + (i % SquadCols)
      val y: Int = 8 + (i / SquadCols)
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    val p1Scouts: Vector[PlayerCommand] = (0 until Player1Scouts).map: i =>
      PlayerCommand(Tick.Zero, player1, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(5 + i, 15)))
    .toVector

    val p2Marines: Vector[PlayerCommand] = (0 until Player2Marines).map: i =>
      val x: Int = 30 + (i % SquadCols)
      val y: Int = 10 + (i / SquadCols)
      PlayerCommand(Tick.Zero, player2, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))
    .toVector

    p1Marines ++ p1Scouts ++ p2Marines

  val run: IO[Unit] =
    for
      queue <- LocalCommandQueue.create[IO]
      _ <- initialSpawns.traverse_(queue.submit)
      engine <- SimulationEngine.createParallel[IO](initialState, demoRules, queue)
      simFiber <- engine.runForever.start
      _ <- JavaFxClient.run[IO](engine, queue, demoRules, player1).guarantee(simFiber.cancel)
    yield ()
  end run

end Main
