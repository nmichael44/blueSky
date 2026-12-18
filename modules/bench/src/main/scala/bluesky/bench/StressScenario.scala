package bluesky.bench

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }

/** SC2 1v1 scale benchmark scenario: `160x160` multi-lane arena with 500 active combat units across 8 goal tiles. */
object StressScenario:
  inline val ArenaWidth = 160
  inline val ArenaHeight = 160
  inline val DefaultSeed = 2026L
  inline val UnitsPerPlayer = 250
  inline val TotalCombatUnits = UnitsPerPlayer * 2
  inline val LaneCount = 4

  private inline val MarinesPerPlayer = 180
  private inline val ScoutsPerPlayer = 40
  private inline val TanksPerPlayer = 30
  private inline val Zero = 0
  private inline val One = 1
  private inline val InitialMinerals = 500
  private inline val InitialGas = 250
  private inline val InitialSupplyCap = 600
  private inline val MineralPatchAmount = 1500
  private inline val MineralPatchCount = 5
  private inline val CenterWallStartX = 79
  private inline val CenterWallEndX = 80
  private inline val LeftRidgeX = 44
  private inline val RightRidgeX = 115
  private inline val RidgeStartY = 36
  private inline val RidgeEndY = 124
  private inline val GapHalfSpan = 4
  private inline val P1BaseX = 16
  private inline val P2BaseX = 144
  private inline val BaseY = 80
  private inline val P1SquadStartX = 56
  private inline val P2SquadStartX = 104
  private inline val P1GoalX = 104
  private inline val P2GoalX = 56
  private inline val MarineCols = 9
  private inline val ScoutCols = 5
  private inline val TankCols = 4
  private inline val TankSpacing = 2
  private inline val ScoutOffsetY = 6
  private inline val TankOffsetX = 6

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  private val marineKind: UnitKindId = UnitKindId(2)
  private val scoutKind: UnitKindId = UnitKindId(3)
  private val tankKind: UnitKindId = UnitKindId(4)
  private val baseKind: UnitKindId = UnitKindId(10)

  private val LaneCentersY: IArray[Int] = IArray(24, 60, 100, 136)

  val arenaMap: StaticMap =
    StaticMap.fromBuilder(ArenaWidth, ArenaHeight): (x, y) =>
      val inCenterWall: Boolean = x >= CenterWallStartX && x <= CenterWallEndX
      val inAnyCenterGap: Boolean = isInLaneGap(y)
      val inRidgeX: Boolean = x == LeftRidgeX || x == RightRidgeX
      val inRidgeY: Boolean = y >= RidgeStartY && y <= RidgeEndY
      val inMidGap: Boolean = isInMidLaneGap(y)

      if inCenterWall then
        if inAnyCenterGap then Tile.Ramp
        else Tile.Wall
      else if inRidgeX && inRidgeY then
        if inMidGap then Tile.Ramp
        else Tile.Wall
      else Tile.Open

  val rules: GameRules = GameRules(
    unitSpecs = Skirmish80x56.rules.unitSpecs,
    map = arenaMap,
  )

  /** Builds the initial `160x160` 500-unit state along with tick-0 `AttackMove` orders across 8 distinct goals. */
  def buildInitial(seed: Long = DefaultSeed): (GameState, Vector[PlayerCommand]) =
    val empty: GameState = GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(Player1, InitialMinerals, InitialGas, Zero, InitialSupplyCap),
        PlayerState(Player2, InitialMinerals, InitialGas, Zero, InitialSupplyCap),
      ),
    )

    val spawns: Vector[PlayerCommand] = buildSpawnCommands
    val (spawnDeltas, _) = CommandPhase.run(empty, spawns, rules)
    val (withUnits, _) = Reducer.applyDeltas(empty, spawnDeltas, rules)
    val (spatialDeltas, _) = SpatialPhase.run(withUnits, rules)
    val (withSpatial, _) = Reducer.applyDeltas(withUnits, spatialDeltas, rules)
    val (visionDeltas, _) = VisionPhase.run(withSpatial, rules)
    val (readyState, _) = Reducer.applyDeltas(withSpatial, visionDeltas, rules)

    val orders: Vector[PlayerCommand] = buildInitialOrders(readyState)
    (readyState, orders)
  end buildInitial

  private def isInLaneGap(y: Int): Boolean =
    var i: Int = Zero
    var found: Boolean = false
    while i < LaneCentersY.length && !found do
      val center: Int = LaneCentersY(i)
      if y >= center - GapHalfSpan && y < center + GapHalfSpan then found = true
      i += One
    found
  end isInLaneGap

  private def isInMidLaneGap(y: Int): Boolean =
    val mid1: Int = LaneCentersY(1)
    val mid2: Int = LaneCentersY(2)
    (y >= mid1 - GapHalfSpan && y < mid1 + GapHalfSpan) ||
      (y >= mid2 - GapHalfSpan && y < mid2 + GapHalfSpan)
  end isInMidLaneGap

  private def buildSpawnCommands: Vector[PlayerCommand] =
    val builder = Vector.newBuilder[PlayerCommand]

    // Base minerals + Command Bases for both players
    for i <- Zero until MineralPatchCount do
      val y: Int = BaseY - MineralPatchCount + i * TankSpacing
      val p1MinPos: Vec2 = Vec2.fromInts(P1BaseX - TankOffsetX, y)
      val p2MinPos: Vec2 = Vec2.fromInts(P2BaseX + TankOffsetX, y)
      builder += PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, p1MinPos, MineralPatchAmount),
      )
      builder += PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, p2MinPos, MineralPatchAmount),
      )

    builder += PlayerCommand(Tick.Zero, Player1, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(P1BaseX, BaseY)))
    builder += PlayerCommand(Tick.Zero, Player2, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(P2BaseX, BaseY)))

    appendArmy(builder, Player1, P1SquadStartX, dirSign = One)
    appendArmy(builder, Player2, P2SquadStartX, dirSign = -One)
    builder.result()
  end buildSpawnCommands

  private def appendArmy(
    builder: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
    owner: PlayerId,
    startX: Int,
    dirSign: Int,
  ): Unit =
    val marinesPerLane: Int = MarinesPerPlayer / LaneCount
    val scoutsPerLane: Int = ScoutsPerPlayer / LaneCount
    val tanksPerLane: Int = TanksPerPlayer / LaneCount
    val extraTanks: Int = TanksPerPlayer % LaneCount

    for lane <- Zero until LaneCount do
      val centerY: Int = LaneCentersY(lane)

      for i <- Zero until marinesPerLane do
        val col: Int = i % MarineCols
        val row: Int = i / MarineCols
        val x: Int = startX + dirSign * col
        val y: Int = centerY - 2 + row
        builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(marineKind, Vec2.fromInts(x, y)))

      for i <- Zero until scoutsPerLane do
        val col: Int = i % ScoutCols
        val row: Int = i / ScoutCols
        val x: Int = startX + dirSign * col
        val y: Int = centerY + ScoutOffsetY + row
        builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(scoutKind, Vec2.fromInts(x, y)))

      val laneTanks: Int = tanksPerLane + (if lane < extraTanks then One else Zero)
      for i <- Zero until laneTanks do
        val col: Int = i % TankCols
        val row: Int = i / TankCols
        val x: Int = startX - dirSign * (TankOffsetX + col * TankSpacing)
        val y: Int = centerY - 2 + row * TankSpacing
        builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(x, y)))
  end appendArmy

  private def buildInitialOrders(state: GameState): Vector[PlayerCommand] =
    val byPlayerAndLane = Array.fill(2, LaneCount)(Vector.newBuilder[EntityId])

    state.entities.foreach: (rawId, base) =>
      if !base.owner.isNeutral && rules.specOf(base.kind).exists(_.moveSpeed.isPositive) then
        val pIdx: Int = if base.owner == Player1 then Zero else One
        val lane: Int = nearestLaneIndex(base.transform.position.y.roundInt)
        byPlayerAndLane(pIdx)(lane) += EntityId(rawId)

    val cmds = Vector.newBuilder[PlayerCommand]
    for lane <- Zero until LaneCount do
      val targetY: Int = LaneCentersY(lane)
      val p1Ids: Vector[EntityId] = byPlayerAndLane(Zero)(lane).result()
      val p2Ids: Vector[EntityId] = byPlayerAndLane(One)(lane).result()
      if p1Ids.nonEmpty then
        cmds += PlayerCommand(
          Tick.Zero,
          Player1,
          CommandPayload.IssueOrder(p1Ids, UnitOrder.AttackMove(Vec2.fromInts(P1GoalX, targetY)), queued = false),
        )
      if p2Ids.nonEmpty then
        cmds += PlayerCommand(
          Tick.Zero,
          Player2,
          CommandPayload.IssueOrder(p2Ids, UnitOrder.AttackMove(Vec2.fromInts(P2GoalX, targetY)), queued = false),
        )
    cmds.result()
  end buildInitialOrders

  private def nearestLaneIndex(y: Int): Int =
    var bestIdx: Int = Zero
    var bestDist: Int = math.abs(y - LaneCentersY(Zero))
    var i: Int = One
    while i < LaneCentersY.length do
      val dist: Int = math.abs(y - LaneCentersY(i))
      if dist < bestDist then
        bestDist = dist
        bestIdx = i
      i += One
    bestIdx
  end nearestLaneIndex

end StressScenario
