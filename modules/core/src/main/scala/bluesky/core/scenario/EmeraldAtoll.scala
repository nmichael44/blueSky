package bluesky.core.scenario

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.{ PlayerCommand, StateHash }
import bluesky.core.util.VectorConcat
import bluesky.core.world.{ StaticMap, Tile }
import scala.collection.immutable.IntMap

/** Lush island-archipelago 1v1 map (`160x160`, exact 180-degree rotational symmetry).
  *
  * Inspired by classic tropical/emerald SC2 maps:
  * - NW & SE 45-degree beveled octagonal armored main base citadels overlooking coastal turquoise water bays.
  * - Curved natural expansion coves framed by organic tree-crowned cliffs and rocky coastal dome islets.
  * - Four organic interior turquoise lagoons, two diagonal central forest-rock spines, rounded flank woodland islands,
  *   and two elevated emerald-grass watchplateaus overlooking sunlit pale-sand combat lanes.
  */
object EmeraldAtoll extends Scenario:
  import OrganicMapHelper.*

  inline val ScenarioId = "emerald-atoll"
  inline val ArenaWidth = ArenaSize
  inline val ArenaHeight = ArenaSize

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  // P1 base 4x4 anchors (NW main; P2 mirrors by 180 degrees to SE)
  private val P1MainAnchor: TileCoord = TileCoord(18, 16)
  private val P1NaturalAnchor: TileCoord = TileCoord(18, 66)
  private val P1ThirdAnchor: TileCoord = TileCoord(86, 18)
  private val P1FourthAnchor: TileCoord = TileCoord(18, 108)
  private val P1CornerAnchor: TileCoord = TileCoord(48, 138)

  private val P1BaseSites: Vector[BaseSite] = Vector(
    BaseSite(P1MainAnchor, ResourceSide.West),
    BaseSite(P1NaturalAnchor, ResourceSide.West),
    BaseSite(P1ThirdAnchor, ResourceSide.North),
    BaseSite(P1FourthAnchor, ResourceSide.West),
    BaseSite(P1CornerAnchor, ResourceSide.South),
  )

  val ExpansionAnchors: Vector[TileCoord] =
    val p1Exp: Vector[TileCoord] = P1BaseSites.drop(1).map(_.anchor)
    VectorConcat.concat(p1Exp, p1Exp.map(mirrorAnchor(_, BaseFootprint)))

  val AllBaseAnchors: Vector[TileCoord] =
    VectorConcat.concat(Vector(P1MainAnchor, mirrorAnchor(P1MainAnchor, BaseFootprint)), ExpansionAnchors)

  private val clearBaseOrRes: (Int, Int) => Boolean = buildClearanceMask(P1BaseSites)

  private val P1Landmarks: Vector[MapLandmark] = Vector(
    MapLandmark(TileCoord(146, 12), LandmarkKind.OutpostDome),
    MapLandmark(TileCoord(134, 18), LandmarkKind.OutpostDome),
    MapLandmark(TileCoord(69, 71), LandmarkKind.WatchBeacon),
  )

  override val id: String = ScenarioId
  override val name: String = "Emerald Atoll (160x160)"
  override val maxPlayers: Int = TwoPlayers
  override val theme: MapTheme = MapTheme.EmeraldArchipelago
  override val landmarks: Vector[MapLandmark] =
    VectorConcat.concat(P1Landmarks, P1Landmarks.map(l => MapLandmark(mirrorTile(l.tile), l.kind)))

  override val basePositions: IntMap[Vec2] = IntMap(
    Player1.value -> anchorCenter(P1MainAnchor, BaseFootprint),
    Player2.value -> anchorCenter(mirrorAnchor(P1MainAnchor, BaseFootprint), BaseFootprint),
  )

  private def halfMapFeature(x: Int, y: Int): Option[Tile] =
    val waveA: Int = organicWave(x, y, 10, 2, 11)
    val waveB: Int = organicWave(x, y, 14, 3, 29)
    val wx: Int = x + waveA
    val wy: Int = y + organicWave(x, y, 10, 2, 47)

    // 1. NW Beveled Octagonal Armored Main Base Citadel (elevation 1)
    val inMainOuter: Boolean = inOctagon(x, y, 22, 22, 20, 20, 12)
    val inMainInner: Boolean = inOctagon(x, y, 22, 22, 18, 18, 11)
    val onMainRamp: Boolean = y >= 40 && y <= 42 && x >= 25 && x <= 30

    // 2. Sculpted Mid-Map High-Ground Watchplateau (rounded octagon with north & east ramps)
    val inWatchOuter: Boolean = inOctagon(x, y, 46, 82, 9, 9, 5)
    val inWatchInner: Boolean = inOctagon(x, y, 46, 82, 7, 7, 4)
    val onWatchNorthRamp: Boolean = y >= 73 && y <= 75 && x >= 44 && x <= 48
    val onWatchEastRamp: Boolean = x >= 53 && x <= 55 && y >= 80 && y <= 84

    // 3. Coastal Turquoise Ocean Bays & Scenic Dome Islets
    val inNwCornerSea: Boolean = (x + y) <= 13 + waveA
    val inNorthSeaBay: Boolean = inEllipse(x, y + waveA, 56, 2, 15, 10)
    val inWestSeaBay: Boolean = inEllipse(x + waveA, y, 2, 50, 10, 11)
    val inNeDomeIslandA: Boolean = inEllipse(x, y, 146, 12, 4, 4)
    val inNeDomeIslandB: Boolean = inEllipse(x, y, 134, 18, 3, 3)
    val inNeCornerSea: Boolean = (159 - x + y) <= 34 + waveB && !inNeDomeIslandA && !inNeDomeIslandB

    // 4. Organic Interior Turquoise Lagoons (2 per half -> 4 total on the map)
    val inNorthLagoon: Boolean = inDiagEllipse(wx, wy, 64, 39, 10, 6, antiDiag = false)
    val inEastLagoon: Boolean = inDiagEllipse(wx, wy, 104, 57, 11, 6, antiDiag = true)

    // 5. Curved Natural Cove Cliffs, Diagonal Central Forest Spines & Rounded Woodland Islands
    val onNatEastUpperArc: Boolean = inCapsule(wx, wy, 41, 44, 45, 55, 3)
    val onNatSouthArc: Boolean = inCapsule(wx, wy, 14, 86, 28, 88, 3)
    val onCenterDiagSpine: Boolean = inCapsule(x, y, 64, 76, 74, 66, 3)
    val onNorthForestIsland: Boolean = inDiagEllipse(wx, wy, 114, 35, 6, 4, antiDiag = true)
    val onSouthForestIsland: Boolean = inDiagEllipse(wx, wy, 65, 117, 7, 4, antiDiag = false)
    val onWestShoreCrag: Boolean = inEllipse(wx, wy, 7, 90, 5, 4)

    if inMainOuter then
      if onMainRamp then Some(Tile.rampAt(HighGroundElevation))
      else if inMainInner then Some(Tile.openAt(HighGroundElevation))
      else Some(Tile.wallAt(HighGroundElevation))
    else if inWatchOuter then
      if onWatchNorthRamp || onWatchEastRamp then Some(Tile.rampAt(HighGroundElevation))
      else if inWatchInner then Some(Tile.openAt(HighGroundElevation))
      else Some(Tile.wallAt(HighGroundElevation))
    else if clearBaseOrRes(x, y) then None
    else if inNeDomeIslandA || inNeDomeIslandB || onCenterDiagSpine || onNatEastUpperArc || onNatSouthArc ||
      onNorthForestIsland || onSouthForestIsland || onWestShoreCrag
    then Some(Tile.Wall)
    else if inNwCornerSea || inNorthSeaBay || inWestSeaBay || inNeCornerSea || inNorthLagoon || inEastLagoon then
      Some(Tile.Water)
    else None
  end halfMapFeature

  private val arenaMap: StaticMap = buildSymmetricMap(halfMapFeature)

  override val rules: GameRules = GameRules.fromSpecs(StandardUnits.Specs, arenaMap)
  override val rulesHash: Long = StateHash.rulesHash(rules)

  private val p1OpeningPatch: TileCoord = mineralTilesFor(P1BaseSites.head)(OpeningPatchIndex)
  private val p2OpeningPatch: TileCoord = mirrorTile(p1OpeningPatch)

  private val initialSpawns: Vector[PlayerCommand] = buildInitialSpawns(
    p1Sites = P1BaseSites,
    p1MainAnchor = P1MainAnchor,
    p1BarracksTile = TileCoord(26, 26),
    p1WorkerTiles = workersForSide(P1MainAnchor, ResourceSide.West),
    p1MarineOrigin = TileCoord(28, 19),
    p1ScoutOrigin = TileCoord(26, 13),
    p1TankTiles = Vector(TileCoord(30, 29), TileCoord(33, 29)),
  )

  override def buildInitialState(seed: Long): GameState =
    Scenario.buildMatchState(
      seed = seed,
      players = initialPlayers,
      initialSpawns = initialSpawns,
      openingGatherTargets = Vector(
        Player1 -> tileCenter(p1OpeningPatch),
        Player2 -> tileCenter(p2OpeningPatch),
      ),
      rules = rules,
    )
  end buildInitialState

end EmeraldAtoll
