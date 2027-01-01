package bluesky.renderergl

import bluesky.core.scenario.{ MapLandmark, MapTheme }
import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.{ DistanceField, TerrainHeight }
import scala.annotation.switch
import scala.collection.mutable

/** One decoration standing on the map; its tint multiplies the model's leaf and stone colors. */
final case class Doodad(
  model: Int,
  x: Float,
  y: Float,
  z: Float,
  scale: Float,
  heading: Float,
  tintR: Float,
  tintG: Float,
  tintB: Float,
)

/** Decides where trees, rocks, cliff pieces and landmarks stand. Pure, and the same for every run on a map.
  *
  * Anything that looks solid stands on blocked tiles, so that what looks passable is passable. Open ground only gets
  * the small plants and gravel of `DoodadLibrary.isGroundClutter`.
  */
object DoodadLayout:
  // How far tiles are from others, measured between tile centers
  private inline val EdgeTile = 1.45
  private inline val CliffFootTiles = 1.6
  private inline val ShoreTiles = 5.0
  private inline val LandmarkClearance = 2.6
  private inline val MainClearance = 4.0

  // Where pieces stand relative to the middle of the cliff face, positive toward the open ground
  private inline val CliffPieceOffset = -0.05
  private inline val CliffPieceSink = 0.06
  private inline val ButtressOffset = 0.05
  private inline val LampOffset = -0.55
  private inline val FaceSearchStart = -1.0
  private inline val FaceSearchEnd = 1.5
  private inline val FaceSearchStep = 0.05
  private inline val OutlookRadius = 2
  private inline val WallPieceSpacing = 4
  private inline val WallPieceClearance = 1.7
  private inline val MaxTreeOverhang = 0.55
  private inline val TreeSpacing = 1.05
  private inline val TurfEnough = 0.45f
  private inline val FlowerPatchFrequency = 0.19
  private inline val FlowerPatchStart = 0.66

  private inline val Tau = math.Pi * 2.0
  private inline val HashMulX = 374761393
  private inline val HashMulY = 668265263
  private inline val HashMulSalt = 1442695041
  private inline val HashMixMul = 1274126177
  private inline val HashMask = 0x7fffffff
  private inline val HashRange = 2147483647.0

  /** What grows and lies around on a kind of map. Shares are per tile, and models are picked evenly from the lists. */
  private final case class Flora(
    trees: Vector[Int],
    shoreTrees: Vector[Int],
    treeShare: Double,
    shrubs: Vector[Int],
    shrubShare: Double,
    rocks: Vector[Int],
    rockShare: Double,
    cliffs: Vector[Int],
    cliffShare: Double,
    turf: Vector[Int],
    turfShare: Double,
    flowers: Vector[Int],
    soil: Vector[Int],
    soilShare: Double,
    leafTint: (Double, Double, Double),
    stoneTint: (Double, Double, Double),
  )

  import DoodadLibrary.*

  private val FrontierFlora: Flora = Flora(
    trees = Vector(DeadTree, RockSpire, BroadleafB),
    shoreTrees = Vector(PalmA, PalmB),
    treeShare = 0.20,
    shrubs = Vector(Bush, GrassDry, GrassDry),
    shrubShare = 0.34,
    rocks = Vector(RockA, RockB, RockSpire),
    rockShare = 0.26,
    cliffs = Vector(CliffA, CliffB),
    cliffShare = 0.52,
    turf = Vector(GrassDry, GrassDry, GrassGreen),
    turfShare = 0.42,
    flowers = Vector(FlowersGold),
    soil = Vector(Pebbles, Pebbles, GrassDry),
    soilShare = 0.10,
    leafTint = (1.55, 1.12, 0.80),
    stoneTint = (1.02, 0.70, 0.46),
  )

  private val EmeraldFlora: Flora = Flora(
    trees = Vector(BroadleafA, BroadleafB, BroadleafA, PalmB),
    shoreTrees = Vector(PalmA, PalmB, PalmA, BroadleafB),
    treeShare = 0.62,
    shrubs = Vector(Bush, Bush, Fern, Fern, FlowersGold),
    shrubShare = 0.66,
    rocks = Vector(RockA, RockB),
    rockShare = 0.16,
    cliffs = Vector(CliffA, CliffB),
    cliffShare = 0.56,
    turf = Vector(GrassGreen),
    turfShare = 0.62,
    flowers = Vector(FlowersGold, FlowersPale, Fern),
    soil = Vector(Pebbles, GrassDry, GrassGreen),
    soilShare = 0.12,
    leafTint = (1.0, 1.0, 1.0),
    stoneTint = (0.92, 0.86, 0.70),
  )

  private val VolcanicFlora: Flora = Flora(
    trees = Vector(DeadTree, BasaltColumns, RockSpire, BasaltColumns),
    shoreTrees = Vector(BasaltColumns, RockSpire, EmberShards),
    treeShare = 0.40,
    shrubs = Vector(EmberShards, RockB, Pebbles, GrassDry),
    shrubShare = 0.32,
    rocks = Vector(RockA, RockB, BasaltColumns),
    rockShare = 0.26,
    cliffs = Vector(CliffA, BasaltColumns, CliffB, BasaltColumns),
    cliffShare = 0.58,
    turf = Vector(Pebbles, GrassDry),
    turfShare = 0.09,
    flowers = Vector.empty,
    soil = Vector(Pebbles, Pebbles, Pebbles, GrassDry),
    soilShare = 0.18,
    leafTint = (0.62, 0.42, 0.34),
    stoneTint = (0.46, 0.39, 0.38),
  )

  private val AlpineFlora: Flora = Flora(
    trees = Vector(PineA, PineB, PineA, PineB, DeadTree),
    shoreTrees = Vector(PineB, IceShards, PineA),
    treeShare = 0.66,
    shrubs = Vector(RockB, Bush, IceShards, GrassDry),
    shrubShare = 0.30,
    rocks = Vector(RockA, RockB, RockSpire),
    rockShare = 0.20,
    cliffs = Vector(CliffA, CliffB, CliffA, IceShards),
    cliffShare = 0.54,
    turf = Vector(Pebbles, GrassDry),
    turfShare = 0.06,
    flowers = Vector.empty,
    soil = Vector(Pebbles, Pebbles, GrassDry, GrassDry),
    soilShare = 0.24,
    leafTint = (0.92, 1.0, 1.05),
    stoneTint = (0.62, 0.68, 0.78),
  )

  private def floraOf(theme: MapTheme): Flora =
    (theme.tag: @switch) match
      case MapTheme.FrontierCanyonTag     => FrontierFlora
      case MapTheme.EmeraldArchipelagoTag => EmeraldFlora
      case MapTheme.VolcanicCalderaTag    => VolcanicFlora
      case MapTheme.AlpineFjordTag        => AlpineFlora
      case other                          => throw IllegalStateException(s"Unhandled MapTheme tag: $other")
  end floraOf

  def build(
    map: StaticMap,
    terrain: TerrainHeight,
    theme: MapTheme,
    mainBasePositions: Vector[(Double, Double)],
    landmarks: Vector[MapLandmark],
  ): Vector[Doodad] =
    new Builder(map, terrain, theme, mainBasePositions, landmarks).run()
  end build

  def isSolid(tile: Tile): Boolean = tile.terrain.tag == TerrainKind.BlockedTag && !tile.isWater

  private final class Builder(
    map: StaticMap,
    terrain: TerrainHeight,
    theme: MapTheme,
    mainBasePositions: Vector[(Double, Double)],
    landmarks: Vector[MapLandmark],
  ):
    private val flora: Flora = floraOf(theme)
    private val out: mutable.Builder[Doodad, Vector[Doodad]] = Vector.newBuilder[Doodad]
    private val treeAt: Array[Option[(Double, Double)]] = Array.fill(map.width * map.height)(None)

    private var wallPieces: Vector[(Double, Double)] = Vector.empty

    private def fieldTo(inSet: Tile => Boolean): DistanceField.Nearest =
      DistanceField.nearest(map.width, map.height, i => inSet(map.tiles(i)))
    end fieldTo

    private val toOpen: DistanceField.Nearest = fieldTo(!isSolid(_))
    private val toSolid: DistanceField.Nearest = fieldTo(isSolid)
    private val toWater: DistanceField.Nearest = fieldTo(_.isWater)
    private val toRamp: DistanceField.Nearest = fieldTo(_.terrain.tag == TerrainKind.UnbuildableTag)
    // Where the ground in front of a cliff is lower than the cliff
    private val toLow: DistanceField.Nearest = fieldTo: tile =>
      tile.isWater || (tile.terrain.tag == TerrainKind.WalkableTag && tile.elevation <= 0)

    def run(): Vector[Doodad] =
      landmarks.foreach: landmark =>
        val x: Double = landmark.tile.x + 0.5
        val y: Double = landmark.tile.y + 0.5
        add(DoodadLibrary.modelFor(landmark.kind), x, y, 1.0, 0.0, sink = 0.05, salt = 0)
      var ty: Int = 0
      while ty < map.height do
        var tx: Int = 0
        while tx < map.width do
          if !nearLandmark(tx, ty) then
            val index: Int = map.indexOf(tx, ty)
            val tile: Tile = map.tiles(index)
            if isSolid(tile) then
              if toRamp.distances(index) > EdgeTile then
                if tile.elevation <= 0 then decorateRidge(tx, ty, index)
                else decoratePlateauWall(tx, ty, index)
            else if tile.terrain.tag == TerrainKind.WalkableTag then decorateOpenGround(tx, ty, index)
          tx += 1
        ty += 1
      out.result()
    end run

    /** Natural ridges: broken cliff faces at the border, woods and rocks on top. */
    private def decorateRidge(tx: Int, ty: Int, index: Int): Unit =
      val depth: Double = toOpen.distances(index).toDouble
      if depth < EdgeTile && roll(tx, ty, 1) < flora.cliffShare then
        addCliffPiece(tx, ty)
      if !tryTree(tx, ty, index, depth, flora.treeShare) then
        val r: Double = roll(tx, ty, 5)
        if r < flora.shrubShare then scatter(flora.shrubs, tx, ty, 6, 0.75, 1.25, 0.03)
        else if r < flora.shrubShare + flora.rockShare then scatter(flora.rocks, tx, ty, 7, 0.65, 1.15, 0.08)
    end decorateRidge

    /** The strip of blocked tiles around raised ground: armor on bases, sparse nature elsewhere. */
    private def decoratePlateauWall(tx: Int, ty: Int, index: Int): Unit =
      val outer: Boolean = toLow.distances(index) < EdgeTile
      if TerrainMesh.hasArmoredBases(theme) && baseDistance(tx, ty) <= TerrainMesh.MainBaseRadius then
        if outer then
          val (outX, outY) = outlook(tx, ty)
          // Counting along the wall keeps the pieces evenly spaced on straight stretches
          val along: Int = if math.abs(outX) > math.abs(outY) then ty else tx
          val step: Int = Math.floorMod(along, WallPieceSpacing)
          if (step == 0 || step == 2) && wallPieces.forall((x, y) => math.hypot(tx - x, ty - y) > WallPieceClearance)
          then
            val placed: Boolean =
              if step == 0 then addToFace(Buttress, tx, ty, ButtressOffset, 0.02, 1.0, 0.0)
              else addToFace(Lamp, tx, ty, LampOffset, 0.0, 1.0, 0.0)
            if placed then wallPieces = wallPieces :+ (tx.toDouble, ty.toDouble)
      else
        if outer && roll(tx, ty, 1) < flora.cliffShare * 0.6 then addCliffPiece(tx, ty)
        val r: Double = roll(tx, ty, 5)
        if r < 0.07 && outer then scatter(Vector(RuinPillar), tx, ty, 8, 0.80, 1.0, 0.03)
        else if r < 0.07 + flora.shrubShare * 0.5 then scatter(flora.shrubs, tx, ty, 6, 0.65, 1.05, 0.03)
        else if r < 0.13 + flora.shrubShare * 0.5 then scatter(flora.rocks, tx, ty, 7, 0.5, 0.8, 0.08)
    end decoratePlateauWall

    /** Small plants and gravel between the armies, denser at the foot of cliffs. */
    private def decorateOpenGround(tx: Int, ty: Int, index: Int): Unit =
      val inMainBase: Boolean = tileAt(tx, ty).elevation > 0 && TerrainMesh.hasArmoredBases(theme) &&
        baseDistance(tx, ty) <= TerrainMesh.MainBaseRadius
      if !inMainBase && baseDistance(tx, ty) > MainClearance then
        val overgrown: Boolean = GroundCover.vegetationAt(tx + 0.5, ty + 0.5) > TurfEnough
        val paved: Double = GroundCover.pavingAt(tx + 0.5, ty + 0.5).toDouble
        val (models, share) = if overgrown then (flora.turf, flora.turfShare) else (flora.soil, flora.soilShare)
        val atFoot: Double = if toSolid.distances(index) < CliffFootTiles then 1.6 else 1.0
        val chance: Double = share * atFoot * (1.0 - 0.7 * paved)
        var tuft: Int = 0
        while tuft < 2 do
          if roll(tx, ty, 20 + tuft) < chance then scatter(models, tx, ty, 30 + tuft * 10, 0.85, 1.45, 0.0)
          tuft += 1
        // Flowers grow in patches
        val patch: Double = TerrainHeight.smoothNoise(tx * FlowerPatchFrequency, ty * FlowerPatchFrequency)
        if overgrown && patch > FlowerPatchStart && flora.flowers.nonEmpty && roll(tx, ty, 50) < 0.45 then
          scatter(flora.flowers, tx, ty, 51, 0.7, 1.05, 0.0)
    end decorateOpenGround

    /** Plants a tree if there is room for its crown, and says whether it did. */
    private def tryTree(tx: Int, ty: Int, index: Int, depth: Double, share: Double): Boolean =
      val x: Double = tx + 0.5 + (roll(tx, ty, 11) - 0.5) * 0.7
      val y: Double = ty + 0.5 + (roll(tx, ty, 12) - 0.5) * 0.7
      val wanted: Boolean = depth >= EdgeTile || roll(tx, ty, 13) < 0.35
      if !wanted || roll(tx, ty, 10) >= share || !hasRoom(tx, ty, x, y) then false
      else
        val nearShore: Boolean = toWater.distances(index) < ShoreTiles
        val model: Int = pick(if nearShore then flora.shoreTrees else flora.trees, tx, ty, 14)
        // Trees at the edge stay smaller, so their crowns hardly hang over ground that units use
        val largest: Double = if depth < EdgeTile then MaxTreeOverhang + 0.30 else 1.15
        val scale: Double = math.min(largest, 0.82 + roll(tx, ty, 15) * 0.36)
        treeAt(index) = Some((x, y))
        add(model, x, y, scale, roll(tx, ty, 16) * Tau, sink = 0.04, salt = tx * 31 + ty)
        true
    end tryTree

    private def hasRoom(tx: Int, ty: Int, x: Double, y: Double): Boolean =
      val neighbors =
        for
          ny <- math.max(0, ty - 1) to math.min(map.height - 1, ty + 1)
          nx <- math.max(0, tx - 1) to math.min(map.width - 1, tx + 1)
        yield treeAt(map.indexOf(nx, ny))
      neighbors.flatten.forall((ox, oy) => math.hypot(x - ox, y - oy) >= TreeSpacing)
    end hasRoom

    private def scatter(
      models: Vector[Int],
      tx: Int,
      ty: Int,
      salt: Int,
      min: Double,
      max: Double,
      sink: Double,
    ): Unit =
      val x: Double = tx + 0.2 + roll(tx, ty, salt + 1) * 0.6
      val y: Double = ty + 0.2 + roll(tx, ty, salt + 2) * 0.6
      val scale: Double = min + (max - min) * roll(tx, ty, salt + 3)
      add(pick(models, tx, ty, salt + 4), x, y, scale, roll(tx, ty, salt + 5) * Tau, sink, tx * 31 + ty + salt)
    end scatter

    private def addCliffPiece(tx: Int, ty: Int): Unit =
      val scale: Double = 0.85 + roll(tx, ty, 4) * 0.25
      val turn: Double = (roll(tx, ty, 3) - 0.5) * 0.5
      addToFace(pick(flora.cliffs, tx, ty, 2), tx, ty, CliffPieceOffset, CliffPieceSink, scale, turn)
    end addCliffPiece

    /** Stands a piece at the cliff face passing through or near a tile, looking out over the open ground, and says
      * whether there was a place for it.
      */
    private def addToFace(
      model: Int,
      tx: Int,
      ty: Int,
      offset: Double,
      sink: Double,
      scale: Double,
      turn: Double,
    ): Boolean =
      val (dirX, dirY) = outlook(tx, ty)
      def heightAlong(t: Double): Double = terrain.heightAt(tx + 0.5 + dirX * t, ty + 0.5 + dirY * t)
      val middle: Double = TerrainHeight.ElevationStepHeight * 0.5
      val spot: Option[(Double, Double)] = Iterator
        .iterate(FaceSearchStart)(_ + FaceSearchStep)
        .takeWhile(_ < FaceSearchEnd)
        .sliding(2)
        .collectFirst:
          case Seq(before, face) if heightAlong(before) >= middle && heightAlong(face) < middle =>
            (tx + 0.5 + dirX * (face + offset), ty + 0.5 + dirY * (face + offset))
        .filter((x, y) => map.tileAt(math.floor(x).toInt, math.floor(y).toInt).exists(isSolid))
      spot.foreach: (x, y) =>
        // Lamps stand on top of the wall, everything else at its foot
        val z: Double = if model == Lamp then terrain.heightAt(x, y) else 0.0
        push(model, x, y, z - sink, scale, math.atan2(dirY, dirX) + turn, tx * 31 + ty)
      spot.isDefined
    end addToFace

    /** Direction from a cliff's edge toward the lower ground around it. */
    private def outlook(tx: Int, ty: Int): (Double, Double) =
      val offsets =
        for
          dy <- -OutlookRadius to OutlookRadius
          dx <- -OutlookRadius to OutlookRadius
          if map.inBounds(tx + dx, ty + dy) && toLow.distances(map.indexOf(tx + dx, ty + dy)) == 0.0f
        yield (dx, dy)
      val sumX: Double = offsets.map(_(0)).sum.toDouble
      val sumY: Double = offsets.map(_(1)).sum.toDouble
      val length: Double = math.hypot(sumX, sumY)
      if length < 0.5 then (0.0, 1.0) else (sumX / length, sumY / length)
    end outlook

    private def add(model: Int, x: Double, y: Double, scale: Double, heading: Double, sink: Double, salt: Int): Unit =
      push(model, x, y, terrain.heightAt(x, y) - sink, scale, heading, salt)
    end add

    private def push(model: Int, x: Double, y: Double, z: Double, scale: Double, heading: Double, salt: Int): Unit =
      val (r, g, b) = tintOf(model)
      val light: Double = 0.82 + roll(salt, model, 40) * 0.36
      val warmth: Double = 0.90 + roll(salt, model, 41) * 0.24
      out += Doodad(
        model = model,
        x = x.toFloat,
        y = y.toFloat,
        z = z.toFloat,
        scale = scale.toFloat,
        heading = heading.toFloat,
        tintR = (r * light * warmth).toFloat,
        tintG = (g * light).toFloat,
        tintB = (b * light / warmth).toFloat,
      )
    end push

    private def tintOf(model: Int): (Double, Double, Double) =
      (model: @switch) match
        case BroadleafA | BroadleafB | PalmA | PalmB | PineA | PineB | DeadTree | Bush | Fern | GrassGreen =>
          flora.leafTint
        case GrassDry | FlowersGold | FlowersPale => (1.0, 1.0, 1.0)
        case _                                    => flora.stoneTint
    end tintOf

    private def tileAt(tx: Int, ty: Int): Tile = map.tiles(map.indexOf(tx, ty))

    private def baseDistance(tx: Int, ty: Int): Double =
      mainBasePositions.iterator
        .map((bx, by) => math.hypot(tx + 0.5 - bx, ty + 0.5 - by))
        .foldLeft(Double.MaxValue)(math.min)
    end baseDistance

    private def nearLandmark(tx: Int, ty: Int): Boolean =
      landmarks.exists(l => math.hypot(tx - l.tile.x, ty - l.tile.y) < LandmarkClearance)
    end nearLandmark

    private def pick(models: Vector[Int], tx: Int, ty: Int, salt: Int): Int =
      models(math.min(models.length - 1, (roll(tx, ty, salt) * models.length).toInt))
    end pick
  end Builder

  /** Repeatable random number in `[0, 1]`. */
  private def roll(x: Int, y: Int, salt: Int): Double =
    var n: Int = x * HashMulX + y * HashMulY + salt * HashMulSalt
    n = (n ^ (n >>> 13)) * HashMixMul
    n = n ^ (n >>> 16)
    (n & HashMask).toDouble / HashRange
  end roll

end DoodadLayout
