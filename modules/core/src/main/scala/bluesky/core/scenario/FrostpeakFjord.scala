package bluesky.core.scenario

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.{ PlayerCommand, StateHash }
import bluesky.core.util.VectorConcat
import bluesky.core.world.{ StaticMap, Tile }
import scala.collection.immutable.IntMap

/** Alpine snow-and-glacial-fjord 1v1 map (`160x160`, exact 180-degree rotational symmetry).
  *
  * Features NW/SE brushed-steel alpine citadels expanding horizontally along snowy northern/southern ledges, sweeping
  * icy turquoise glacial fjords, crescent pine-forested slate ridges, and wide sunlit ice-and-snow central lanes.
  */
object FrostpeakFjord extends Scenario:
  import OrganicMapHelper.*

  inline val ScenarioId = "frostpeak-fjord"
  inline val ArenaWidth = ArenaSize
  inline val ArenaHeight = ArenaSize

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  // P1 base 4x4 anchors (NW main with east-facing ramp into a horizontal northern expansion!)
  private val P1MainAnchor: TileCoord = TileCoord(18, 22)
  private val P1NaturalAnchor: TileCoord = TileCoord(62, 18)
  private val P1ThirdAnchor: TileCoord = TileCoord(18, 70)
  private val P1FourthAnchor: TileCoord = TileCoord(112, 18)
  private val P1CornerAnchor: TileCoord = TileCoord(22, 118)

  private val P1BaseSites: Vector[BaseSite] = Vector(
    BaseSite(P1MainAnchor, ResourceSide.West),
    BaseSite(P1NaturalAnchor, ResourceSide.North),
    BaseSite(P1ThirdAnchor, ResourceSide.West),
    BaseSite(P1FourthAnchor, ResourceSide.North),
    BaseSite(P1CornerAnchor, ResourceSide.West),
  )

  val ExpansionAnchors: Vector[TileCoord] =
    val p1Exp: Vector[TileCoord] = P1BaseSites.drop(1).map(_.anchor)
    VectorConcat.concat(p1Exp, p1Exp.map(mirrorAnchor(_, BaseFootprint)))

  val AllBaseAnchors: Vector[TileCoord] =
    VectorConcat.concat(Vector(P1MainAnchor, mirrorAnchor(P1MainAnchor, BaseFootprint)), ExpansionAnchors)

  private val clearBaseOrRes: (Int, Int) => Boolean = buildClearanceMask(P1BaseSites)

  private val P1Landmarks: Vector[MapLandmark] = Vector(
    MapLandmark(TileCoord(146, 14), LandmarkKind.WatchBeacon),
    MapLandmark(TileCoord(81, 62), LandmarkKind.WatchBeacon),
  )

  override val id: String = ScenarioId
  override val name: String = "Frostpeak Fjord (160x160)"
  override val maxPlayers: Int = TwoPlayers
  override val theme: MapTheme = MapTheme.AlpineFjord
  override val landmarks: Vector[MapLandmark] =
    VectorConcat.concat(P1Landmarks, P1Landmarks.map(l => MapLandmark(mirrorTile(l.tile), l.kind)))

  override val basePositions: IntMap[Vec2] = IntMap(
    Player1.value -> anchorCenter(P1MainAnchor, BaseFootprint),
    Player2.value -> anchorCenter(mirrorAnchor(P1MainAnchor, BaseFootprint), BaseFootprint),
  )

  private def halfMapFeature(x: Int, y: Int): Option[Tile] =
    val waveA: Int = organicWave(x, y, 10, 2, 137)
    val waveB: Int = organicWave(x, y, 14, 3, 163)
    val wx: Int = x + waveA
    val wy: Int = y + organicWave(x, y, 10, 2, 191)

    // 1. NW Steel Alpine Main Citadel (elevation 1) with an EAST-facing ramp toward the northern ridge natural
    val inMainOuter: Boolean = inOctagon(x, y, 22, 24, 20, 20, 12)
    val inMainInner: Boolean = inOctagon(x, y, 22, 24, 18, 18, 11)
    val onMainEastRamp: Boolean = x >= 40 && x <= 42 && y >= 22 && y <= 27

    // 2. Elevated Alpine Ridge Plateau (elevation 1) overlooking the central glacial valley
    val inRidgeOuter: Boolean = inOctagon(x, y, 56, 94, 10, 8, 5)
    val inRidgeInner: Boolean = inOctagon(x, y, 56, 94, 8, 6, 4)
    val onRidgeNorthRamp: Boolean = y >= 86 && y <= 88 && x >= 54 && x <= 58
    val onRidgeEastRamp: Boolean = x >= 64 && x <= 66 && y >= 92 && y <= 96

    // 3. Coastal Glacial Fjords & Outer Beacon Crag
    val inNwFjordCorner: Boolean = (x + y) <= 14 + waveA
    val inWestFjordBay: Boolean = inEllipse(x + waveA, y, 2, 50, 10, 10)
    val inNeBeaconCrag: Boolean = inEllipse(x, y, 146, 14, 4, 4)
    val inNeFjordSea: Boolean = (159 - x + y) <= 28 + waveB && !inNeBeaconCrag

    // 4. Curved Interior Glacial Lakes (2 per half -> 4 total)
    val inWestGlacialLake: Boolean = inDiagEllipse(wx, wy, 48, 56, 12, 6, antiDiag = false)
    val inNorthGlacialLake: Boolean = inDiagEllipse(wx, wy, 94, 42, 10, 5, antiDiag = true)

    // 5. Snow-Dusted Pine Forest Ridges & Alpine Crags
    val onNatSouthRidge: Boolean = inCapsule(wx, wy, 48, 38, 66, 38, 3)
    val onCenterPineSpine: Boolean = inCapsule(x, y, 76, 66, 86, 58, 3)
    val onWestPineIsland: Boolean = inDiagEllipse(wx, wy, 36, 92, 6, 4, antiDiag = false)
    val onNorthPineIsland: Boolean = inDiagEllipse(wx, wy, 90, 22, 5, 4, antiDiag = false)

    if inMainOuter then
      if onMainEastRamp then Some(Tile.rampAt(HighGroundElevation))
      else if inMainInner then Some(Tile.openAt(HighGroundElevation))
      else Some(Tile.wallAt(HighGroundElevation))
    else if inRidgeOuter then
      if onRidgeNorthRamp || onRidgeEastRamp then Some(Tile.rampAt(HighGroundElevation))
      else if inRidgeInner then Some(Tile.openAt(HighGroundElevation))
      else Some(Tile.wallAt(HighGroundElevation))
    else if clearBaseOrRes(x, y) then None
    else if inNeBeaconCrag || onNatSouthRidge || onCenterPineSpine || onWestPineIsland || onNorthPineIsland then
      Some(Tile.Wall)
    else if inNwFjordCorner || inWestFjordBay || inNeFjordSea || inWestGlacialLake || inNorthGlacialLake then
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
    p1BarracksTile = TileCoord(26, 30),
    p1WorkerTiles = workersForSide(P1MainAnchor, ResourceSide.West),
    p1MarineOrigin = TileCoord(30, 22),
    p1ScoutOrigin = TileCoord(26, 14),
    p1TankTiles = Vector(TileCoord(31, 28), TileCoord(34, 28)),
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

end FrostpeakFjord
