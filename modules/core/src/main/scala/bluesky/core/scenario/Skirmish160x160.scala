package bluesky.core.scenario

import bluesky.core.math.{ Fixed, Vec2 }
import bluesky.core.model.*
import bluesky.core.sim.*
import bluesky.core.world.{ StaticMap, Tile }
import scala.annotation.switch
import scala.collection.immutable.IntMap

/** Full SC2-scale 1v1 map (`160x160`) with exact 180-degree rotational symmetry.
  *
  * Layout (Player 1 bottom-left SW, Player 2 top-right NE):
  * - High-ground main bases with narrow 6-tile ramps descending into natural expansions.
  * - 5 base locations per player (main, natural, linear third, forward third, outer corner fourth), each with an
  *   8-patch mineral crescent and 2 gas geysers at >= 3 tiles clearance from the 4x4 Command Base footprint.
  * - Wide contested central battlefield flanked by two elevated high-ground watchplateaus and tactical lane dividers.
  */
object Skirmish160x160 extends Scenario:
  inline val ScenarioId = "skirmish-160x160"
  inline val ArenaWidth = 160
  inline val ArenaHeight = 160
  inline val DefaultSeed = Scenario.DefaultSeed

  private inline val TwoPlayers = 2
  private inline val HighGroundElevation = 1
  private inline val BaseFootprint = 4
  private inline val MineralPatchAmount = 1500
  private inline val GasGeyserAmount = 2000
  private inline val InitialMinerals = 200
  private inline val InitialGas = 75
  private inline val InitialSupplyCap = 0

  // Main plateau (SW corner for P1; mirrored to NE corner for P2)
  private inline val MainCliffOuterX = 40
  private inline val MainCliffInnerX = 39
  private inline val MainCliffOuterY = 117
  private inline val MainCliffInnerY = 118
  private inline val MainRampStartX = 24
  private inline val MainRampEndX = 29

  // Natural pocket walls (immediately north of P1's main ramp)
  private inline val NatWallInnerX = 43
  private inline val NatWallOuterX = 44
  private inline val NatNorthWallOuterY = 80
  private inline val NatNorthWallInnerY = 81
  private inline val NatChokeStartY = 96
  private inline val NatChokeEndY = 105
  private inline val NatNorthGapStartX = 14
  private inline val NatNorthGapEndX = 23

  // Central high-ground watchplateau (west-center for P1; mirrored to east-center for P2)
  private inline val WatchMinX = 54
  private inline val WatchMaxX = 69
  private inline val WatchMinY = 56
  private inline val WatchMaxY = 71
  private inline val WatchWallThickness = 2
  private inline val WatchSouthRampStartX = 59
  private inline val WatchSouthRampEndX = 64
  private inline val WatchEastRampStartY = 61
  private inline val WatchEastRampEndY = 66

  // Tactical lane dividers (low-ground cliff walls separating center from side lanes)
  private inline val SouthDividerStartX = 54
  private inline val SouthDividerEndX = 85
  private inline val SouthDividerStartY = 118
  private inline val SouthDividerEndY = 120
  private inline val WestDividerStartX = 39
  private inline val WestDividerEndX = 41
  private inline val WestDividerStartY = 50
  private inline val WestDividerEndY = 67

  // P1 base 4x4 anchors (P2 mirrors automatically by 180 degrees)
  private val P1MainAnchor: TileCoord = TileCoord(14, 138)
  private val P1NaturalAnchor: TileCoord = TileCoord(14, 96)
  private val P1LinearThirdAnchor: TileCoord = TileCoord(14, 56)
  private val P1ForwardThirdAnchor: TileCoord = TileCoord(64, 142)
  private val P1FourthAnchor: TileCoord = TileCoord(18, 16)

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  private enum ResourceSide(val tag: Int):
    case West extends ResourceSide(ResourceSide.WestTag)
    case South extends ResourceSide(ResourceSide.SouthTag)
  end ResourceSide

  private object ResourceSide:
    inline val WestTag = 0
    inline val SouthTag = 1
  end ResourceSide

  /** Base site specification (4x4 Command Base anchor and which side its mineral crescent faces). */
  private final case class BaseSite(anchor: TileCoord, side: ResourceSide)

  private val P1BaseSites: Vector[BaseSite] = Vector(
    BaseSite(P1MainAnchor, ResourceSide.West),
    BaseSite(P1NaturalAnchor, ResourceSide.West),
    BaseSite(P1LinearThirdAnchor, ResourceSide.West),
    BaseSite(P1ForwardThirdAnchor, ResourceSide.South),
    BaseSite(P1FourthAnchor, ResourceSide.West),
  )

  /** All 4x4 Command Base expansion anchors (8 empty expansions, 4 per player). */
  val ExpansionAnchors: Vector[TileCoord] =
    val p1Expansions: Vector[TileCoord] = P1BaseSites.drop(1).map(_.anchor)
    p1Expansions ++ p1Expansions.map(mirrorAnchor(_, BaseFootprint))

  /** All 10 Command Base anchors (2 starting mains + 8 empty expansions). */
  val AllBaseAnchors: Vector[TileCoord] =
    Vector(P1MainAnchor, mirrorAnchor(P1MainAnchor, BaseFootprint)) ++ ExpansionAnchors

  // 8-patch semicircular mineral offsets relative to a 4x4 Command Base anchor (all >= 3 free tiles clear)
  private val WestMineralOffsets: Vector[(Int, Int)] = Vector(
    (-2, -5),
    (-4, -4),
    (-5, -2),
    (-5, 0),
    (-5, 3),
    (-5, 5),
    (-4, 7),
    (-2, 8),
  )
  private val WestGeyserOffsets: Vector[(Int, Int)] = Vector((2, -5), (2, 8))

  private val SouthMineralOffsets: Vector[(Int, Int)] = Vector(
    (-5, 5),
    (-4, 7),
    (-2, 8),
    (0, 8),
    (3, 8),
    (5, 8),
    (7, 7),
    (8, 5),
  )
  private val SouthGeyserOffsets: Vector[(Int, Int)] = Vector((-5, 1), (8, 1))

  private inline val InitialMarines = 10
  private inline val InitialScouts = 4
  private inline val MarineSquadCols = 5
  private inline val OpeningPatchIndex = 3

  private val P1BarracksTile: TileCoord = TileCoord(24, 130)
  private val P1WorkerTiles: Vector[TileCoord] = Vector(
    TileCoord(12, 138),
    TileCoord(12, 139),
    TileCoord(12, 140),
    TileCoord(12, 141),
    TileCoord(11, 138),
    TileCoord(11, 139),
    TileCoord(11, 140),
    TileCoord(11, 141),
  )
  private val P1MarineTiles: Vector[TileCoord] = Vector.tabulate(InitialMarines): i =>
    TileCoord(21 + (i % MarineSquadCols), 124 + (i / MarineSquadCols))
  private val P1ScoutTiles: Vector[TileCoord] = Vector.tabulate(InitialScouts)(i => TileCoord(28 + i, 136))
  private val P1TankTiles: Vector[TileCoord] = Vector(TileCoord(28, 124), TileCoord(31, 124))

  override val id: String = ScenarioId
  override val name: String = "Twin Plateaus (160x160)"
  override val maxPlayers: Int = TwoPlayers

  override val basePositions: IntMap[Vec2] = IntMap(
    Player1.value -> anchorCenter(P1MainAnchor, BaseFootprint),
    Player2.value -> anchorCenter(mirrorAnchor(P1MainAnchor, BaseFootprint), BaseFootprint),
  )

  private def mirrorTile(tile: TileCoord): TileCoord =
    TileCoord(ArenaWidth - 1 - tile.x, ArenaHeight - 1 - tile.y)
  end mirrorTile

  private def mirrorAnchor(anchor: TileCoord, footprint: Int): TileCoord =
    TileCoord(ArenaWidth - footprint - anchor.x, ArenaHeight - footprint - anchor.y)
  end mirrorAnchor

  private def tileCenter(tile: TileCoord): Vec2 =
    Vec2(Fixed.fromInt(tile.x) + Fixed.Half, Fixed.fromInt(tile.y) + Fixed.Half)
  end tileCenter

  private def anchorCenter(anchor: TileCoord, footprint: Int): Vec2 =
    val halfSpan: Fixed = Fixed.fromRatio(footprint.toLong, 2L)
    Vec2(Fixed.fromInt(anchor.x) + halfSpan, Fixed.fromInt(anchor.y) + halfSpan)
  end anchorCenter

  /** Terrain contribution of Player 1's half-map features at `(x, y)`; `arenaMap` mirrors this by 180 degrees. */
  private def halfMapFeature(x: Int, y: Int): Option[Tile] =
    val inMainExtent: Boolean = x <= MainCliffOuterX && y >= MainCliffOuterY
    val onMainCliffEdge: Boolean =
      (y >= MainCliffOuterY && y <= MainCliffInnerY && x <= MainCliffOuterX) ||
        (x >= MainCliffInnerX && x <= MainCliffOuterX && y >= MainCliffOuterY)
    val onMainRamp: Boolean =
      y >= MainCliffOuterY && y <= MainCliffInnerY && x >= MainRampStartX && x <= MainRampEndX

    val onMainCornerSeal: Boolean =
      x > MainCliffOuterX && x <= NatWallOuterX && y >= MainCliffOuterY && y <= MainCliffInnerY
    val onNatEastWall: Boolean =
      x >= NatWallInnerX && x <= NatWallOuterX && y >= NatNorthWallOuterY && y <= MainCliffInnerY &&
        !(y >= NatChokeStartY && y <= NatChokeEndY)
    val onNatNorthWall: Boolean =
      y >= NatNorthWallOuterY && y <= NatNorthWallInnerY && x <= NatWallOuterX &&
        !(x >= NatNorthGapStartX && x <= NatNorthGapEndX)

    val inWatchExtent: Boolean = x >= WatchMinX && x <= WatchMaxX && y >= WatchMinY && y <= WatchMaxY
    val onWatchSouthEdge: Boolean = y > WatchMaxY - WatchWallThickness && y <= WatchMaxY
    val onWatchEastEdge: Boolean = x > WatchMaxX - WatchWallThickness && x <= WatchMaxX
    val onWatchBorder: Boolean =
      x < WatchMinX + WatchWallThickness || onWatchEastEdge ||
        y < WatchMinY + WatchWallThickness || onWatchSouthEdge
    val onWatchRamp: Boolean =
      (onWatchSouthEdge && x >= WatchSouthRampStartX && x <= WatchSouthRampEndX) ||
        (onWatchEastEdge && y >= WatchEastRampStartY && y <= WatchEastRampEndY)

    val onSouthDivider: Boolean =
      x >= SouthDividerStartX && x <= SouthDividerEndX && y >= SouthDividerStartY && y <= SouthDividerEndY
    val onWestDivider: Boolean =
      x >= WestDividerStartX && x <= WestDividerEndX && y >= WestDividerStartY && y <= WestDividerEndY

    if inMainExtent then
      if onMainRamp then Some(Tile.rampAt(HighGroundElevation))
      else if onMainCliffEdge then Some(Tile.wallAt(HighGroundElevation))
      else Some(Tile.openAt(HighGroundElevation))
    else if inWatchExtent then
      if onWatchRamp then Some(Tile.rampAt(HighGroundElevation))
      else if onWatchBorder then Some(Tile.wallAt(HighGroundElevation))
      else Some(Tile.openAt(HighGroundElevation))
    else if onMainCornerSeal || onNatEastWall || onNatNorthWall || onSouthDivider || onWestDivider then
      Some(Tile.Wall)
    else None
  end halfMapFeature

  private val arenaMap: StaticMap =
    StaticMap.fromBuilder(ArenaWidth, ArenaHeight): (x, y) =>
      halfMapFeature(x, y)
        .orElse(halfMapFeature(ArenaWidth - 1 - x, ArenaHeight - 1 - y))
        .getOrElse(Tile.Open)

  override val rules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, arenaMap)

  override val rulesHash: Long = StateHash.rulesHash(rules)

  private def spawnResourceTile(kind: ResourceKind, tile: TileCoord, amount: Int): PlayerCommand =
    PlayerCommand(Tick.Zero, PlayerId.Neutral, CommandPayload.SpawnResourceNode(kind, tileCenter(tile), amount))
  end spawnResourceTile

  private def spawnUnitAt(player: PlayerId, kind: UnitKindId, pos: Vec2): PlayerCommand =
    PlayerCommand(Tick.Zero, player, CommandPayload.SpawnUnit(kind, pos))
  end spawnUnitAt

  private def mineralTilesFor(site: BaseSite): Vector[TileCoord] =
    val offsets: Vector[(Int, Int)] = (site.side.tag: @switch) match
      case ResourceSide.WestTag  => WestMineralOffsets
      case ResourceSide.SouthTag => SouthMineralOffsets
      case other                 => throw IllegalStateException(s"Unhandled ResourceSide tag: $other")
    offsets.map((dx, dy) => TileCoord(site.anchor.x + dx, site.anchor.y + dy))
  end mineralTilesFor

  private def geyserTilesFor(site: BaseSite): Vector[TileCoord] =
    val offsets: Vector[(Int, Int)] = (site.side.tag: @switch) match
      case ResourceSide.WestTag  => WestGeyserOffsets
      case ResourceSide.SouthTag => SouthGeyserOffsets
      case other                 => throw IllegalStateException(s"Unhandled ResourceSide tag: $other")
    offsets.map((dx, dy) => TileCoord(site.anchor.x + dx, site.anchor.y + dy))
  end geyserTilesFor

  private val p1OpeningPatchTile: TileCoord = mineralTilesFor(P1BaseSites.head)(OpeningPatchIndex)
  private val p2OpeningPatchTile: TileCoord = mirrorTile(p1OpeningPatchTile)

  private val initialSpawns: Vector[PlayerCommand] =
    val resourceSpawns: Vector[PlayerCommand] = P1BaseSites.flatMap: site =>
      val p1Mins: Vector[TileCoord] = mineralTilesFor(site)
      val p1Gas: Vector[TileCoord] = geyserTilesFor(site)
      val p2Mins: Vector[TileCoord] = p1Mins.map(mirrorTile)
      val p2Gas: Vector[TileCoord] = p1Gas.map(mirrorTile)
      p1Mins.map(spawnResourceTile(ResourceKind.Minerals, _, MineralPatchAmount)) ++
        p1Gas.map(spawnResourceTile(ResourceKind.Gas, _, GasGeyserAmount)) ++
        p2Mins.map(spawnResourceTile(ResourceKind.Minerals, _, MineralPatchAmount)) ++
        p2Gas.map(spawnResourceTile(ResourceKind.Gas, _, GasGeyserAmount))

    val p1Spawns: Vector[PlayerCommand] =
      Vector(
        spawnUnitAt(Player1, UnitKinds.CommandBase, anchorCenter(P1MainAnchor, BaseFootprint)),
        spawnUnitAt(Player1, UnitKinds.Barracks, tileCenter(P1BarracksTile)),
      ) ++
        P1WorkerTiles.map(t => spawnUnitAt(Player1, UnitKinds.Worker, tileCenter(t))) ++
        P1MarineTiles.map(t => spawnUnitAt(Player1, UnitKinds.Marine, tileCenter(t))) ++
        P1ScoutTiles.map(t => spawnUnitAt(Player1, UnitKinds.Scout, tileCenter(t))) ++
        P1TankTiles.map(t => spawnUnitAt(Player1, UnitKinds.ArtilleryTank, tileCenter(t)))

    val p2BasePos: Vec2 = anchorCenter(mirrorAnchor(P1MainAnchor, BaseFootprint), BaseFootprint)
    val p2Spawns: Vector[PlayerCommand] =
      Vector(
        spawnUnitAt(Player2, UnitKinds.CommandBase, p2BasePos),
        spawnUnitAt(Player2, UnitKinds.Barracks, tileCenter(mirrorTile(P1BarracksTile))),
      ) ++
        P1WorkerTiles.map(t => spawnUnitAt(Player2, UnitKinds.Worker, tileCenter(mirrorTile(t)))) ++
        P1MarineTiles.map(t => spawnUnitAt(Player2, UnitKinds.Marine, tileCenter(mirrorTile(t)))) ++
        P1ScoutTiles.map(t => spawnUnitAt(Player2, UnitKinds.Scout, tileCenter(mirrorTile(t)))) ++
        P1TankTiles.map(t => spawnUnitAt(Player2, UnitKinds.ArtilleryTank, tileCenter(mirrorTile(t))))

    resourceSpawns ++ p1Spawns ++ p2Spawns

  /** Sends every starting worker of `player` to a central mineral patch so they fan out naturally, as SC2 does. */
  private def openingGather(state: GameState, player: PlayerId, targetTile: TileCoord): PlayerCommand =
    val targetPos: Vec2 = tileCenter(targetTile)
    val patchId: EntityId = state.resources.keysIterator
      .map(EntityId(_))
      .find(id => state.entityOf(id).exists(_.transform.position == targetPos))
      .getOrElse(throw IllegalStateException(s"No opening mineral patch for player ${player.value}"))
    val workerIds: Vector[EntityId] = state.entities.iterator
      .collect:
        case (rawId, base) if base.owner == player && base.spec.isWorker => EntityId(rawId)
      .toVector
    PlayerCommand(
      Tick.Zero,
      player,
      CommandPayload.IssueOrder(workerIds, UnitOrder.Gather(patchId), queued = false),
    )
  end openingGather

  override def buildInitialState(seed: Long): GameState =
    val empty: GameState = GameState.initial(
      seed = seed,
      players = Vector(
        PlayerState(Player1, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
        PlayerState(Player2, InitialMinerals, InitialGas, 0, InitialSupplyCap, 0),
      ),
    )
    val (spawnDeltas, _) = CommandPhase.run(empty, initialSpawns, rules)
    val (withUnits, _) = Reducer.applyDeltas(empty, spawnDeltas, rules)
    val openingOrders: Vector[PlayerCommand] = Vector(
      openingGather(withUnits, Player1, p1OpeningPatchTile),
      openingGather(withUnits, Player2, p2OpeningPatchTile),
    )
    val (orderDeltas, _) = CommandPhase.run(withUnits, openingOrders, rules)
    val (withOrders, _) = Reducer.applyDeltas(withUnits, orderDeltas, rules)
    val (spatialDeltas, _) = SpatialPhase.run(withOrders, rules)
    val (withSpatial, _) = Reducer.applyDeltas(withOrders, spatialDeltas, rules)
    val (visionDeltas, _) = VisionPhase.run(withSpatial, rules)
    val (readyState, _) = Reducer.applyDeltas(withSpatial, visionDeltas, rules)
    readyState
  end buildInitialState

end Skirmish160x160
