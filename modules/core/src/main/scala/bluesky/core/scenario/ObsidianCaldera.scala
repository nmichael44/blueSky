package bluesky.core.scenario

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.{ PlayerCommand, StateHash }
import bluesky.core.util.VectorConcat
import bluesky.core.world.{ StaticMap, Tile }
import scala.collection.immutable.IntMap

/** Volcanic highland 1v1 map (`160x160`, exact 180-degree rotational symmetry).
  *
  * Features iron-plated SW/NE octagonal main fortresses, glowing molten lava fissures & caldera pools spanned by wide
  * volcanic rock bridges, elevated basalt overlook mesas, jagged obsidian spire ridges, and monolith landmarks.
  */
object ObsidianCaldera extends Scenario:
  import OrganicMapHelper.*

  inline val ScenarioId = "obsidian-caldera"
  inline val ArenaWidth = ArenaSize
  inline val ArenaHeight = ArenaSize

  val Player1: PlayerId = PlayerId(1)
  val Player2: PlayerId = PlayerId(2)

  // P1 base 4x4 anchors (SW main; P2 mirrors by 180 degrees to NE)
  private val P1MainAnchor: TileCoord = TileCoord(18, 138)
  private val P1NaturalAnchor: TileCoord = TileCoord(18, 92)
  private val P1ThirdAnchor: TileCoord = TileCoord(72, 138)
  private val P1FourthAnchor: TileCoord = TileCoord(20, 48)
  private val P1CornerAnchor: TileCoord = TileCoord(48, 18)

  private val P1BaseSites: Vector[BaseSite] = Vector(
    BaseSite(P1MainAnchor, ResourceSide.West),
    BaseSite(P1NaturalAnchor, ResourceSide.West),
    BaseSite(P1ThirdAnchor, ResourceSide.South),
    BaseSite(P1FourthAnchor, ResourceSide.West),
    BaseSite(P1CornerAnchor, ResourceSide.North),
  )

  val ExpansionAnchors: Vector[TileCoord] =
    val p1Exp: Vector[TileCoord] = P1BaseSites.drop(1).map(_.anchor)
    VectorConcat.concat(p1Exp, p1Exp.map(mirrorAnchor(_, BaseFootprint)))

  val AllBaseAnchors: Vector[TileCoord] =
    VectorConcat.concat(Vector(P1MainAnchor, mirrorAnchor(P1MainAnchor, BaseFootprint)), ExpansionAnchors)

  private val clearBaseOrRes: (Int, Int) => Boolean = buildClearanceMask(P1BaseSites)

  private val P1Landmarks: Vector[MapLandmark] = Vector(
    MapLandmark(TileCoord(13, 14), LandmarkKind.Monolith),
    MapLandmark(TileCoord(78, 56), LandmarkKind.Monolith),
    MapLandmark(TileCoord(146, 146), LandmarkKind.Monolith),
  )

  override val id: String = ScenarioId
  override val name: String = "Obsidian Caldera (160x160)"
  override val maxPlayers: Int = TwoPlayers
  override val theme: MapTheme = MapTheme.VolcanicCaldera
  override val landmarks: Vector[MapLandmark] =
    VectorConcat.concat(P1Landmarks, P1Landmarks.map(l => MapLandmark(mirrorTile(l.tile), l.kind)))

  override val basePositions: IntMap[Vec2] = IntMap(
    Player1.value -> anchorCenter(P1MainAnchor, BaseFootprint),
    Player2.value -> anchorCenter(mirrorAnchor(P1MainAnchor, BaseFootprint), BaseFootprint),
  )

  private def halfMapFeature(x: Int, y: Int): Option[Tile] =
    val waveA: Int = organicWave(x, y, 10, 2, 71)
    val waveB: Int = organicWave(x, y, 14, 3, 97)
    val wx: Int = x + waveA
    val wy: Int = y + organicWave(x, y, 10, 2, 113)

    // 1. SW Iron-Plated Octagonal Main Fortress (elevation 1)
    val inMainOuter: Boolean = inOctagon(x, y, 22, 136, 20, 20, 12)
    val inMainInner: Boolean = inOctagon(x, y, 22, 136, 18, 18, 11)
    val onMainRamp: Boolean = y >= 116 && y <= 118 && x >= 25 && x <= 30

    // 2. Elevated Volcanic Overlook Mesa (elevation 1) commanding the mid-map lava bridges
    val inMesaOuter: Boolean = inOctagon(x, y, 56, 75, 9, 9, 5)
    val inMesaInner: Boolean = inOctagon(x, y, 56, 75, 7, 7, 4)
    val onMesaSouthRamp: Boolean = y >= 82 && y <= 84 && x >= 54 && x <= 58
    val onMesaEastRamp: Boolean = x >= 63 && x <= 65 && y >= 73 && y <= 77

    // 3. Outer Caldera Magma Rim & Monolith Islets (Tile.Water renders as glowing molten lava!)
    val inSwRimLava: Boolean = (x + (159 - y)) <= 13 + waveA
    val inNwIslet: Boolean = inEllipse(x, y, 13, 14, 4, 4)
    val inNwCalderaLava: Boolean = (x + y) <= 32 + waveB && !inNwIslet
    val inSouthBayLava: Boolean = inEllipse(x, y + waveA, 50, 158, 14, 10)

    // 4. Sweeping Interior Molten Lava Chasms (leaving wide traversable rock bridges between them)
    val inSouthLavaPool: Boolean = inDiagEllipse(wx, wy, 52, 116, 11, 5, antiDiag = false)
    val inNorthLavaPool: Boolean = inDiagEllipse(wx, wy, 63, 45, 12, 5, antiDiag = true)
    val inWestFissureLava: Boolean = inEllipse(wx, wy, 4, 72, 10, 9)

    // 5. Jagged Obsidian Spire Ridges framing chokes and bases
    val onNatWallArc: Boolean = inCapsule(wx, wy, 42, 104, 46, 92, 3)
    val onNorthSpireRidge: Boolean = inCapsule(x, y, 72, 60, 84, 52, 3)
    val onWestCraterRidge: Boolean = inCapsule(wx, wy, 36, 60, 42, 48, 3)
    val onSouthCragIsland: Boolean = inDiagEllipse(wx, wy, 98, 126, 7, 4, antiDiag = true)

    if inMainOuter then
      if onMainRamp then Some(Tile.rampAt(HighGroundElevation))
      else if inMainInner then Some(Tile.openAt(HighGroundElevation))
      else Some(Tile.wallAt(HighGroundElevation))
    else if inMesaOuter then
      if onMesaSouthRamp || onMesaEastRamp then Some(Tile.rampAt(HighGroundElevation))
      else if inMesaInner then Some(Tile.openAt(HighGroundElevation))
      else Some(Tile.wallAt(HighGroundElevation))
    else if clearBaseOrRes(x, y) then None
    else if inNwIslet || onNatWallArc || onNorthSpireRidge || onWestCraterRidge || onSouthCragIsland then
      Some(Tile.Wall)
    else if inSwRimLava || inNwCalderaLava || inSouthBayLava || inSouthLavaPool || inNorthLavaPool ||
      inWestFissureLava
    then Some(Tile.Water)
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
    p1BarracksTile = TileCoord(26, 130),
    p1WorkerTiles = workersForSide(P1MainAnchor, ResourceSide.West),
    p1MarineOrigin = TileCoord(28, 134),
    p1ScoutOrigin = TileCoord(27, 144),
    p1TankTiles = Vector(TileCoord(29, 125), TileCoord(32, 125)),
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

end ObsidianCaldera
