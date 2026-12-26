package bluesky.renderergl

import bluesky.core.model.{ EntityBase, GameRules, GameState, PlayerId, ResourceKind }
import bluesky.core.sim.PlayerKnowledge
import bluesky.core.world.VisionGrid
import bluesky.ui.{ Camera, Minimap, MinimapRect }

/** Packs minimap blips (resources, visible units, visible or remembered buildings) and the camera viewport frame into
  * an `InstanceBatch`.
  */
object MinimapPacker:
  private inline val UnitBlipHalfPx = 2.0f
  private inline val ResourceBlipHalfPx = 1.4f
  private inline val MinBuildingHalfPx = 1.8f
  private inline val ViewportStrokePx = 2.4f

  private final case class Rgb(r: Float, g: Float, b: Float)

  private val Player1Color: Rgb = Rgb(0.25f, 0.77f, 1.0f)
  private val Player2Color: Rgb = Rgb(1.0f, 0.36f, 0.36f)
  private val NeutralColor: Rgb = Rgb(0.82f, 0.82f, 0.47f)
  private val MineralColor: Rgb = Rgb(0.33f, 0.91f, 1.0f)
  private val GasColor: Rgb = Rgb(0.37f, 0.96f, 0.57f)

  /** Packs screen-space blips and the camera footprint outline for `rect` into `batch`. */
  def pack(
    batch: InstanceBatch,
    rect: MinimapRect,
    camera: Camera,
    state: GameState,
    rules: GameRules,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Unit =
    batch.clear()
    val uiScale: Float = math.max(1.0, math.max(rect.mapW, rect.mapH) / Minimap.ReferenceExtent).toFloat
    val resourceHalfPx: Float = ResourceBlipHalfPx * uiScale
    val unitHalfPx: Float = UnitBlipHalfPx * uiScale
    val minBuildingHalfPx: Float = MinBuildingHalfPx * uiScale
    val viewportStrokePx: Float = ViewportStrokePx * uiScale

    // Resource blips
    state.resources.foreach: (rawId, resNode) =>
      state.entities.get(rawId).foreach: base =>
        val (mx, my) = Minimap.worldToMinimap(
          base.transform.position.x.toDouble,
          base.transform.position.y.toDouble,
          rect,
        )
        val col: Rgb = if resNode.kind.tag == ResourceKind.MineralsTag then MineralColor else GasColor
        batch.push(
          mx.toFloat,
          my.toFloat,
          resourceHalfPx,
          resourceHalfPx,
          col.r,
          col.g,
          col.b,
          0.95f,
          0.0f,
          InstanceBatch.SolidRectShape,
          0.0f,
          0.0f,
        )

    // Visible buildings & mobile units
    state.entities.foreach: (rawId, base) =>
      if !base.spec.isResource then
        val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
        val visible: Boolean =
          !isHostile ||
            visionOpt.forall(_.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
        if visible then packBlip(batch, rect, base, unitHalfPx, minBuildingHalfPx)

    // Enemy buildings in the fog of war, as last seen
    if visionOpt.isDefined then
      PlayerKnowledge
        .buildingsInFog(state, controlledPlayer)
        .valuesIterator
        .foreach(remembered => packBlip(batch, rect, remembered.base, unitHalfPx, minBuildingHalfPx))

    // White outline of the ground the camera sees: a trapezoid, clipped to the map
    val outline: Vector[(Double, Double)] =
      Minimap
        .clipToMap(camera.groundFootprint, rules.map.width, rules.map.height)
        .map((wx, wy) => Minimap.worldToMinimap(wx, wy, rect))
    outline.indices.foreach: i =>
      val (x0, y0) = outline(i)
      val (x1, y1) = outline((i + 1) % outline.size)
      batch.pushLine(
        x0.toFloat,
        y0.toFloat,
        x1.toFloat,
        y1.toFloat,
        viewportStrokePx,
        0.96f,
        0.98f,
        1.0f,
        0.94f,
        0.0f,
        0.0f,
      )
  end pack

  private def packBlip(
    batch: InstanceBatch,
    rect: MinimapRect,
    base: EntityBase,
    unitHalfPx: Float,
    minBuildingHalfPx: Float,
  ): Unit =
    val (mx, my) = Minimap.worldToMinimap(
      base.transform.position.x.toDouble,
      base.transform.position.y.toDouble,
      rect,
    )
    val col: Rgb = base.owner.value match
      case 1 => Player1Color
      case 2 => Player2Color
      case _ => NeutralColor
    val halfSize: Float =
      if base.spec.isBuilding then
        math.max(minBuildingHalfPx, base.spec.footprintTiles.toFloat * rect.pxPerTile.toFloat * 0.5f)
      else unitHalfPx
    batch.push(
      mx.toFloat,
      my.toFloat,
      halfSize,
      halfSize,
      col.r,
      col.g,
      col.b,
      1.0f,
      0.0f,
      InstanceBatch.SolidRectShape,
      0.0f,
      0.0f,
    )
  end packBlip

end MinimapPacker
