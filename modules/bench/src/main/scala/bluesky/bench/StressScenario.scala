package bluesky.bench

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.scenario.Skirmish80x56
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }

/** SC2 1v1 full-game benchmark scenario: `160x160` 4-lane arena with 500 combat units, 48 active workers mining
  * minerals and gas, continuous base/barracks/factory production, mid-game tactical retargeting, and building
  * construction.
  */
object StressScenario:
  inline val ArenaWidth = 160
  inline val ArenaHeight = 160
  inline val DefaultSeed = 2026L
  inline val UnitsPerPlayer = 250
  inline val TotalCombatUnits = UnitsPerPlayer * 2
  inline val WorkersPerPlayer = 24
  inline val TotalWorkers = WorkersPerPlayer * 2
  inline val LaneCount = 4

  private inline val MarinesPerPlayer = 180
  private inline val ScoutsPerPlayer = 40
  private inline val TanksPerPlayer = 30
  private inline val MineralWorkersPerPlayer = 18
  private inline val Zero = 0
  private inline val ZeroLong = 0L
  private inline val One = 1
  private inline val Two = 2
  private inline val InitialMinerals = 2500
  private inline val InitialGas = 1200
  private inline val InitialSupplyCap = 800
  private inline val MineralPatchAmount = 1500
  private inline val GasGeyserAmount = 2000
  private inline val MineralPatchCount = 5
  private inline val MineralSpacing = 3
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
  private inline val P1MineralX = 8
  private inline val P2MineralX = 152
  private inline val P1GasX = 10
  private inline val P2GasX = 149
  private inline val GasTopY = 70
  private inline val GasBottomY = 89
  private inline val P1WorkerX = 11
  private inline val P2WorkerX = 148
  private inline val WorkerCols = 2
  private inline val WorkerRows = 12
  private inline val WorkerStartY = 74
  private inline val P1BarracksX = 24
  private inline val P2BarracksX = 136
  private inline val P1FactoryX = 31
  private inline val P2FactoryX = 129
  private inline val P1DepotX = 20
  private inline val P2DepotX = 140
  private inline val P1SquadStartX = 56
  private inline val P2SquadStartX = 104
  private inline val P1GoalX = 104
  private inline val P2GoalX = 56
  private inline val P1DeepPushX = 118
  private inline val P2DeepPushX = 42
  private inline val P1DefendX = 52
  private inline val P2DefendX = 108
  private inline val MarineCols = 9
  private inline val ScoutCols = 5
  private inline val TankCols = 4
  private inline val TankSpacing = 2
  private inline val ScoutOffsetY = 6
  private inline val TankOffsetX = 6
  private inline val MacroIntervalTicks = 20L
  private inline val BuildIntervalTicks = 40L
  private inline val TacticalCycleLen = 4
  private inline val MidMapX = 80

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  private val workerKind: UnitKindId = UnitKinds.Worker
  private val marineKind: UnitKindId = UnitKinds.Marine
  private val scoutKind: UnitKindId = UnitKinds.Scout
  private val tankKind: UnitKindId = UnitKinds.ArtilleryTank
  private val baseKind: UnitKindId = UnitKinds.CommandBase
  private val barracksKind: UnitKindId = UnitKinds.Barracks
  private val depotKind: UnitKindId = UnitKinds.SupplyDepot
  private val factoryKind: UnitKindId = UnitKinds.Factory
  private val refineryKind: UnitKindId = UnitKinds.Refinery

  private val LaneCentersY: IArray[Int] = IArray(24, 60, 100, 136)
  private val BarracksYOffsets: IArray[Int] = IArray(68, 74, 86, 92)
  private val FactoryYOffsets: IArray[Int] = IArray(74, 86)
  private val DepotYOffsets: IArray[Int] = IArray(64, 96)

  private val P1BuildAnchors: IArray[TileCoord] = IArray(
    TileCoord(20, 56),
    TileCoord(25, 56),
    TileCoord(30, 56),
    TileCoord(20, 102),
    TileCoord(25, 102),
    TileCoord(30, 102),
    TileCoord(14, 56),
    TileCoord(14, 102),
  )

  private val P2BuildAnchors: IArray[TileCoord] = IArray(
    TileCoord(138, 56),
    TileCoord(133, 56),
    TileCoord(128, 56),
    TileCoord(138, 102),
    TileCoord(133, 102),
    TileCoord(128, 102),
    TileCoord(144, 56),
    TileCoord(144, 102),
  )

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

  /** Builds the initial `160x160` full-game state along with tick-0 opening commands. */
  def buildInitial(seed: Long = DefaultSeed): (GameState, Vector[PlayerCommand]) =
    val empty: GameState = GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(Player1, InitialMinerals, InitialGas, Zero, InitialSupplyCap, Zero),
        PlayerState(Player2, InitialMinerals, InitialGas, Zero, InitialSupplyCap, Zero),
      ),
    )

    val spawns: Vector[PlayerCommand] = buildSpawnCommands
    val (spawnDeltas, _) = CommandPhase.run(empty, spawns, rules)
    val (withUnits, _) = Reducer.applyDeltas(empty, spawnDeltas, rules)
    val (spatialDeltas, _) = SpatialPhase.run(withUnits, rules)
    val (withSpatial, _) = Reducer.applyDeltas(withUnits, spatialDeltas, rules)
    val (visionDeltas, _) = VisionPhase.run(withSpatial, rules)
    val (readyState, _) = Reducer.applyDeltas(withSpatial, visionDeltas, rules)

    val tick0Cmds: Vector[PlayerCommand] = commandsForTick(readyState)
    (readyState, tick0Cmds)
  end buildInitial

  /** Pure deterministic scripted player actions simulating a real match (mining, production, tactics, building). */
  def commandsForTick(state: GameState): Vector[PlayerCommand] =
    val tickVal: Long = state.tick.value
    if tickVal == ZeroLong then buildTick0Commands(state)
    else if tickVal % MacroIntervalTicks == ZeroLong then buildMacroAndTacticalCommands(state, tickVal)
    else Vector.empty
  end commandsForTick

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
    val mid1: Int = LaneCentersY(One)
    val mid2: Int = LaneCentersY(Two)
    (y >= mid1 - GapHalfSpan && y < mid1 + GapHalfSpan) ||
      (y >= mid2 - GapHalfSpan && y < mid2 + GapHalfSpan)
  end isInMidLaneGap

  private def buildSpawnCommands: Vector[PlayerCommand] =
    val builder = Vector.newBuilder[PlayerCommand]

    // Mineral patches + Gas geysers for both bases
    val firstMineralY: Int = BaseY - (MineralPatchCount / Two) * MineralSpacing
    for i <- Zero until MineralPatchCount do
      val y: Int = firstMineralY + i * MineralSpacing
      builder += PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(P1MineralX, y), MineralPatchAmount),
      )
      builder += PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Minerals, Vec2.fromInts(P2MineralX, y), MineralPatchAmount),
      )

    for
      gasX <- Vector(P1GasX, P2GasX)
      gasY <- Vector(GasTopY, GasBottomY)
    do
      builder += PlayerCommand(
        Tick.Zero,
        PlayerId.Neutral,
        CommandPayload.SpawnResourceNode(ResourceKind.Gas, tileCenter(gasX, gasY), GasGeyserAmount),
      )

    // Base infrastructure (Command Base, 4 Barracks, 2 Factories, 2 Supply Depots, 2 Refineries per player)
    appendBaseInfrastructure(builder, Player1, P1BaseX, P1BarracksX, P1FactoryX, P1DepotX, P1GasX)
    appendBaseInfrastructure(builder, Player2, P2BaseX, P2BarracksX, P2FactoryX, P2DepotX, P2GasX)

    // 24 Workers per player positioned between base and mineral/gas line
    appendWorkers(builder, Player1, P1WorkerX)
    appendWorkers(builder, Player2, P2WorkerX)

    // 250 combat units per player across 4 lanes
    appendArmy(builder, Player1, P1SquadStartX, dirSign = One)
    appendArmy(builder, Player2, P2SquadStartX, dirSign = -One)
    builder.result()
  end buildSpawnCommands

  private def tileCenter(tileX: Int, tileY: Int): Vec2 =
    Vec2(Fixed.fromInt(tileX) + Fixed.Half, Fixed.fromInt(tileY) + Fixed.Half)
  end tileCenter

  private def appendBaseInfrastructure(
    builder: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
    owner: PlayerId,
    baseX: Int,
    barracksX: Int,
    factoryX: Int,
    depotX: Int,
    gasX: Int,
  ): Unit =
    builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(baseKind, Vec2.fromInts(baseX, BaseY)))
    for i <- Zero until BarracksYOffsets.length do
      val y: Int = BarracksYOffsets(i)
      builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(barracksKind, Vec2.fromInts(barracksX, y)))
    for i <- Zero until FactoryYOffsets.length do
      val y: Int = FactoryYOffsets(i)
      builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(factoryKind, Vec2.fromInts(factoryX, y)))
    for i <- Zero until DepotYOffsets.length do
      val y: Int = DepotYOffsets(i)
      builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(depotKind, Vec2.fromInts(depotX, y)))
    Vector(GasTopY, GasBottomY).foreach: y =>
      builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(refineryKind, tileCenter(gasX, y)))
  end appendBaseInfrastructure

  private def appendWorkers(
    builder: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
    owner: PlayerId,
    startX: Int,
  ): Unit =
    for i <- Zero until WorkersPerPlayer do
      val col: Int = i % WorkerCols
      val row: Int = (i / WorkerCols) % WorkerRows
      val x: Int = startX + col
      val y: Int = WorkerStartY + row
      builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(workerKind, Vec2.fromInts(x, y)))
  end appendWorkers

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
        val y: Int = centerY - Two + row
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
        val y: Int = centerY - Two + row * TankSpacing
        builder += PlayerCommand(Tick.Zero, owner, CommandPayload.SpawnUnit(tankKind, Vec2.fromInts(x, y)))
  end appendArmy

  private def buildTick0Commands(state: GameState): Vector[PlayerCommand] =
    val cmds = Vector.newBuilder[PlayerCommand]

    // 1. Assign workers to mineral patches and gas geysers
    appendInitialWorkerOrders(state, Player1, isLeftSide = true, cmds)
    appendInitialWorkerOrders(state, Player2, isLeftSide = false, cmds)

    // 2. Set rally points on Barracks & Factories and start initial production queues
    appendInitialProductionAndRallies(state, Player1, P1GoalX, cmds)
    appendInitialProductionAndRallies(state, Player2, P2GoalX, cmds)

    // 3. Launch 4-lane AttackMove battle across all 500 combat units
    appendInitialArmyOrders(state, cmds)

    cmds.result()
  end buildTick0Commands

  private def appendInitialWorkerOrders(
    state: GameState,
    owner: PlayerId,
    isLeftSide: Boolean,
    cmds: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
  ): Unit =
    val minerals: Vector[EntityId] = playerSideResources(state, ResourceKind.Minerals, isLeftSide)
    val gas: Vector[EntityId] = playerSideResources(state, ResourceKind.Gas, isLeftSide)
    val workers: Vector[EntityId] =
      state.entities.iterator
        .collect:
          case (rawId, base) if base.owner == owner && base.kind == workerKind => EntityId(rawId)
        .toVector

    workers.zipWithIndex.foreach: (workerId, idx) =>
      val targetOpt: Option[EntityId] =
        if idx < MineralWorkersPerPlayer && minerals.nonEmpty then Some(minerals(idx % minerals.size))
        else if gas.nonEmpty then Some(gas((idx - MineralWorkersPerPlayer) % gas.size))
        else minerals.headOption
      targetOpt.foreach: resId =>
        cmds += PlayerCommand(
          state.tick,
          owner,
          CommandPayload.IssueOrder(Vector(workerId), UnitOrder.Gather(resId), queued = false),
        )
  end appendInitialWorkerOrders

  private def appendInitialProductionAndRallies(
    state: GameState,
    owner: PlayerId,
    goalX: Int,
    cmds: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
  ): Unit =
    var barrackIdx: Int = Zero
    var factoryIdx: Int = Zero

    state.entities.foreach: (rawId, base) =>
      if base.owner == owner then
        val id: EntityId = EntityId(rawId)
        if base.kind == baseKind then
          cmds += PlayerCommand(state.tick, owner, CommandPayload.TrainUnit(id, workerKind))
        else if base.kind == barracksKind then
          val laneY: Int = LaneCentersY(barrackIdx % LaneCount)
          val rally: UnitOrder = UnitOrder.AttackMove(Vec2.fromInts(goalX, laneY))
          cmds += PlayerCommand(state.tick, owner, CommandPayload.IssueOrder(Vector(id), rally, queued = false))
          cmds += PlayerCommand(state.tick, owner, CommandPayload.TrainUnit(id, marineKind))
          barrackIdx += One
        else if base.kind == factoryKind then
          val laneY: Int = LaneCentersY((factoryIdx + One) % LaneCount)
          val rally: UnitOrder = UnitOrder.AttackMove(Vec2.fromInts(goalX, laneY))
          val unitKind: UnitKindId = if factoryIdx % Two == Zero then scoutKind else tankKind
          cmds += PlayerCommand(state.tick, owner, CommandPayload.IssueOrder(Vector(id), rally, queued = false))
          cmds += PlayerCommand(state.tick, owner, CommandPayload.TrainUnit(id, unitKind))
          factoryIdx += One
  end appendInitialProductionAndRallies

  private def appendInitialArmyOrders(
    state: GameState,
    cmds: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
  ): Unit =
    val byPlayerAndLane = Array.fill(Two, LaneCount)(Vector.newBuilder[EntityId])

    state.entities.foreach: (rawId, base) =>
      if !base.owner.isNeutral && isCombatUnit(base.kind) then
        val pIdx: Int = if base.owner == Player1 then Zero else One
        val lane: Int = nearestLaneIndex(base.transform.position.y.roundInt)
        byPlayerAndLane(pIdx)(lane) += EntityId(rawId)

    for lane <- Zero until LaneCount do
      val targetY: Int = LaneCentersY(lane)
      val p1Ids: Vector[EntityId] = byPlayerAndLane(Zero)(lane).result()
      val p2Ids: Vector[EntityId] = byPlayerAndLane(One)(lane).result()
      if p1Ids.nonEmpty then
        cmds += PlayerCommand(
          state.tick,
          Player1,
          CommandPayload.IssueOrder(p1Ids, UnitOrder.AttackMove(Vec2.fromInts(P1GoalX, targetY)), queued = false),
        )
      if p2Ids.nonEmpty then
        cmds += PlayerCommand(
          state.tick,
          Player2,
          CommandPayload.IssueOrder(p2Ids, UnitOrder.AttackMove(Vec2.fromInts(P2GoalX, targetY)), queued = false),
        )
  end appendInitialArmyOrders

  private def buildMacroAndTacticalCommands(state: GameState, tickVal: Long): Vector[PlayerCommand] =
    val cmds = Vector.newBuilder[PlayerCommand]
    val macroStep: Long = tickVal / MacroIntervalTicks

    appendPlayerMacroAndMicro(state, Player1, isLeftSide = true, macroStep, tickVal, cmds)
    appendPlayerMacroAndMicro(state, Player2, isLeftSide = false, macroStep, tickVal, cmds)
    cmds.result()
  end buildMacroAndTacticalCommands

  private def appendPlayerMacroAndMicro(
    state: GameState,
    owner: PlayerId,
    isLeftSide: Boolean,
    macroStep: Long,
    tickVal: Long,
    cmds: scala.collection.mutable.Builder[PlayerCommand, Vector[PlayerCommand]],
  ): Unit =
    val playerOpt: Option[PlayerState] = state.playerOf(owner)
    var budgetMinerals: Int = playerOpt.map(_.minerals).getOrElse(Zero)
    var budgetGas: Int = playerOpt.map(_.gas).getOrElse(Zero)
    val minerals: Vector[EntityId] = playerSideResources(state, ResourceKind.Minerals, isLeftSide)

    val activeLane: Int = (macroStep % TacticalCycleLen).toInt
    val nextLane: Int = (activeLane + One) % LaneCount
    val retargetIds = Vector.newBuilder[EntityId]
    val idleCombatIds = Vector.newBuilder[EntityId]
    var firstWorkerOpt: Option[EntityId] = None
    var idleWorkerIdx: Int = Zero

    state.entities.foreach: (rawId, base) =>
      if base.owner == owner then
        val id: EntityId = EntityId(rawId)
        if base.kind == workerKind then
          val hasBuildingToDo: Boolean = state.orders
            .get(rawId)
            .exists(_.orders.exists(o => o.tag == UnitOrder.BuildTag || o.tag == UnitOrder.ConstructTag))
          if firstWorkerOpt.isEmpty && !hasBuildingToDo then firstWorkerOpt = Some(id)
          val isIdle: Boolean = !state.harvesters.contains(rawId) && state.orders.get(rawId).forall(_.isEmpty)
          if isIdle && minerals.nonEmpty then
            val targetRes: EntityId = minerals(idleWorkerIdx % minerals.size)
            cmds += PlayerCommand(
              state.tick,
              owner,
              CommandPayload.IssueOrder(Vector(id), UnitOrder.Gather(targetRes), queued = false),
            )
            idleWorkerIdx += One
        else if isCombatUnit(base.kind) then
          val isIdleCombat: Boolean = state.orders.get(rawId).forall(_.isEmpty)
          if isIdleCombat then idleCombatIds += id
          else if nearestLaneIndex(base.transform.position.y.roundInt) == activeLane then retargetIds += id
        else if !state.underConstruction.contains(rawId) && state.producers.get(rawId).exists(_.isEmpty) then
          val trainKindOpt: Option[UnitKindId] =
            if base.kind == baseKind then Some(workerKind)
            else if base.kind == barracksKind then Some(marineKind)
            else if base.kind == factoryKind then
              Some(if (macroStep.toInt + rawId) % Two == Zero then scoutKind else tankKind)
            else None

          trainKindOpt.flatMap(rules.specOf).foreach: spec =>
            if budgetMinerals >= spec.mineralCost && budgetGas >= spec.gasCost then
              budgetMinerals -= spec.mineralCost
              budgetGas -= spec.gasCost
              cmds += PlayerCommand(state.tick, owner, CommandPayload.TrainUnit(id, spec.kind))

    // Tactical squad retargeting (flank / push / defend cycle) to create realistic FlowField turnover
    val flankTargetX: Int =
      if macroStep % Two == ZeroLong then
        if isLeftSide then P1DeepPushX else P2DeepPushX
      else if isLeftSide then P1DefendX
      else P2DefendX
    val flankTarget: Vec2 = Vec2.fromInts(flankTargetX, LaneCentersY(nextLane))
    val squadToRetarget: Vector[EntityId] = retargetIds.result()
    if squadToRetarget.nonEmpty then
      cmds += PlayerCommand(
        state.tick,
        owner,
        CommandPayload.IssueOrder(squadToRetarget, UnitOrder.AttackMove(flankTarget), queued = false),
      )

    val idleSquad: Vector[EntityId] = idleCombatIds.result()
    if idleSquad.nonEmpty then
      val rallyX: Int = if isLeftSide then P1GoalX else P2GoalX
      val rallyTarget: Vec2 = Vec2.fromInts(rallyX, LaneCentersY(activeLane))
      cmds += PlayerCommand(
        state.tick,
        owner,
        CommandPayload.IssueOrder(idleSquad, UnitOrder.AttackMove(rallyTarget), queued = false),
      )

    // Mid-game building construction every 40 ticks (exercises construction + dynamic obstacle changes)
    if tickVal % BuildIntervalTicks == ZeroLong then
      val buildSlot: Int = ((tickVal / BuildIntervalTicks) - One).toInt
      val anchors: IArray[TileCoord] = if isLeftSide then P1BuildAnchors else P2BuildAnchors
      if buildSlot >= Zero && buildSlot < anchors.length then
        val anchor: TileCoord = anchors(buildSlot)
        val buildKind: UnitKindId = if buildSlot % Two == Zero then depotKind else barracksKind
        (firstWorkerOpt, rules.specOf(buildKind)) match
          case (Some(workerId), Some(spec))
              if budgetMinerals >= spec.mineralCost &&
                budgetGas >= spec.gasCost &&
                Placement.canPlace(state, rules.map, spec, anchor) =>
            val place: CommandPayload = CommandPayload.PlaceBuilding(workerId, buildKind, anchor, queued = false)
            cmds += PlayerCommand(state.tick, owner, place)
          case _ => ()
  end appendPlayerMacroAndMicro

  private def playerSideResources(
    state: GameState,
    kind: ResourceKind,
    isLeftSide: Boolean,
  ): Vector[EntityId] =
    state.resources.iterator
      .collect:
        case (rawId, node) if node.kind == kind && !node.isDepleted =>
          state.entities
            .get(rawId)
            .filter: base =>
              val x: Int = base.transform.position.x.roundInt
              if isLeftSide then x < MidMapX else x >= MidMapX
            .map(_ => EntityId(rawId))
      .flatten
      .toVector
  end playerSideResources

  private def isCombatUnit(kind: UnitKindId): Boolean =
    kind == marineKind || kind == scoutKind || kind == tankKind
  end isCombatUnit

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
