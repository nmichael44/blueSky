package bluesky.renderer

import bluesky.core.world.{ StaticMap, TerrainKind, VisionGrid }
import javafx.scene.SnapshotParameters
import javafx.scene.canvas.{ Canvas, GraphicsContext }
import javafx.scene.image.{ Image, PixelFormat, PixelWriter, WritableImage }
import javafx.scene.paint.Color
import scala.annotation.switch

/** Pre-baked GPU textures for static terrain + zero-allocation tick-cached Fog of War.
  *
  * Replaces ~16,000 per-frame `fillRect`/`strokeRect` calls on an 80x56 map with 4 single `drawImage` blits.
  */
final class MapTextureCache private (
  val mapWidth: Int,
  val mapHeight: Int,
  val terrainImage: Image,
  val minimapTerrainImage: Image,
  val fogImage: WritableImage,
  private val fogPixels: Array[Int],
):
  private inline val UninitializedTick = -1L
  private inline val Zero = 0

  private var lastFogTick: Long = UninitializedTick

  /** Updates `fogImage` in-place only when `tick` has advanced (20 Hz instead of every render frame). */
  def updateFogIfNeeded(tick: Long, vision: VisionGrid): Unit =
    if tick != lastFogTick then
      MapTextureCache.encodeFogPixels(vision, fogPixels)
      val writer: PixelWriter = fogImage.getPixelWriter.nn
      writer.setPixels(Zero, Zero, mapWidth, mapHeight, PixelFormat.getIntArgbInstance.nn, fogPixels, Zero, mapWidth)
      lastFogTick = tick
  end updateFogIfNeeded

end MapTextureCache

object MapTextureCache:
  inline val BakedTilePx = 32
  private inline val Zero = 0
  private inline val Step = 1

  // ARGB packed colors for fast single-pass pixel buffer encoding
  inline val ArgbWalkable = 0xff26303e
  inline val ArgbHighGround = 0xff364558
  inline val ArgbRamp = 0xff4e483a
  inline val ArgbBlocked = 0xff12161e
  inline val ArgbUnexploredFog = 0xeb080a0e
  inline val ArgbShroudFog = 0x85080a0e
  inline val ArgbVisibleFog = 0x00000000

  // Indexed by VisionGrid cell byte (`0 = Unexplored`, `1 = Shroud`, `2 = Visible`).
  private val FogArgbLut: IArray[Int] = IArray(ArgbUnexploredFog, ArgbShroudFog, ArgbVisibleFog)

  /** Encodes `StaticMap` tiles into a flat ARGB pixel buffer for the minimap terrain texture. */
  def encodeMinimapTerrainPixels(map: StaticMap): Array[Int] =
    val len: Int = map.width * map.height
    val pixels: Array[Int] = new Array[Int](len)
    var i: Int = Zero
    while i < len do
      val tile = map.tiles(i)
      val argb: Int = (tile.terrain.tag: @switch) match
        case TerrainKind.WalkableTag    => if tile.elevation > 0 then ArgbHighGround else ArgbWalkable
        case TerrainKind.UnbuildableTag => ArgbRamp
        case TerrainKind.BlockedTag     => ArgbBlocked
        case other                      => throw IllegalStateException(s"Unhandled TerrainKind tag: $other")
      pixels(i) = argb
      i += Step
    pixels
  end encodeMinimapTerrainPixels

  /** Encodes a `VisionGrid` into a reusable ARGB pixel buffer (`Unexplored`, `Shroud`, `Visible`). */
  def encodeFogPixels(vision: VisionGrid, target: Array[Int]): Unit =
    val w: Int = vision.width
    val h: Int = vision.height
    val maxLen: Int = target.length
    var ty: Int = Zero
    while ty < h do
      val rowOffset: Int = ty * w
      var tx: Int = Zero
      while tx < w do
        val idx: Int = rowOffset + tx
        if idx < maxLen then
          val vis: Int = vision.visibilityAt(tx, ty).toInt
          target(idx) = if vis >= 0 && vis < FogArgbLut.length then FogArgbLut(vis) else ArgbUnexploredFog
        tx += Step
      ty += Step
  end encodeFogPixels

  /** Builds a headless `WritableImage` for minimap terrain directly from `StaticMap`. */
  def buildMinimapTerrainImage(map: StaticMap): WritableImage =
    val pixels: Array[Int] = encodeMinimapTerrainPixels(map)
    val img: WritableImage = new WritableImage(map.width, map.height)
    img.getPixelWriter.nn.setPixels(
      Zero,
      Zero,
      map.width,
      map.height,
      PixelFormat.getIntArgbInstance.nn,
      pixels,
      Zero,
      map.width,
    )
    img
  end buildMinimapTerrainImage

  /** Creates a full `MapTextureCache` on the JavaFX Application Thread by baking static terrain once. */
  def createOnFxThread(map: StaticMap): MapTextureCache =
    val terrainImg: WritableImage = bakeTerrainImage(map)
    val minimapImg: WritableImage = buildMinimapTerrainImage(map)
    val fogImg: WritableImage = new WritableImage(map.width, map.height)
    val fogBuf: Array[Int] = Array.fill(map.width * map.height)(ArgbUnexploredFog)
    fogImg.getPixelWriter.nn.setPixels(
      Zero,
      Zero,
      map.width,
      map.height,
      PixelFormat.getIntArgbInstance.nn,
      fogBuf,
      Zero,
      map.width,
    )
    MapTextureCache(
      mapWidth = map.width,
      mapHeight = map.height,
      terrainImage = terrainImg,
      minimapTerrainImage = minimapImg,
      fogImage = fogImg,
      fogPixels = fogBuf,
    )
  end createOnFxThread

  private def bakeTerrainImage(map: StaticMap): WritableImage =
    val imgW: Int = map.width * BakedTilePx
    val imgH: Int = map.height * BakedTilePx
    val offscreen: Canvas = new Canvas(imgW.toDouble, imgH.toDouble)
    val gc: GraphicsContext = offscreen.getGraphicsContext2D.nn
    val tilePx: Double = BakedTilePx.toDouble

    var ty: Int = Zero
    while ty < map.height do
      var tx: Int = Zero
      while tx < map.width do
        val tile = map.tiles(map.indexOf(tx, ty))
        SpriteRenderer.drawTile(gc, tx, ty, tx * tilePx, ty * tilePx, tilePx, tile.terrain, tile.elevation)
        tx += Step
      ty += Step

    val params: SnapshotParameters = new SnapshotParameters()
    params.setFill(Color.TRANSPARENT)
    val target: WritableImage = new WritableImage(imgW, imgH)
    offscreen.snapshot(params, target).nn
  end bakeTerrainImage

end MapTextureCache
