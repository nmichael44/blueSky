package bluesky.renderergl

import bluesky.core.model.{ GameRules, GameState, PlayerId, ResourceKind }
import bluesky.core.world.VisionGrid
import bluesky.ui.{ Camera, Minimap, MinimapRect }

/** Packs minimap blips (resources, visible buildings/units) and the camera viewport frame into an `InstanceBatch`. */
object MinimapPacker:
  private inline val UnitBlipHalfPx = 2.0f
  private inline val ResourceBlipHalfPx = 1.4f
  private inline val MinBuildingHalfPx = 1.8f
  private inline val ViewportStrokePx = 1.6f

  private final case class Rgb(r: Float, g: Float, b: Float)

  private val Player1Color: Rgb = Rgb(0.25f, 0.77f, 1.0f)
  private val Player2Color: Rgb = Rgb(1.0f, 0.36f, 0.36f)
  private val NeutralColor: Rgb = Rgb(0.82f, 0.82f, 0.47f)
  private val MineralColor: Rgb = Rgb(0.33f, 0.91f, 1.0f)
  private val GasColor: Rgb = Rgb(0.37f, 0.96f, 0.57f)

  /** Packs screen-space blips and camera viewport rectangle for `rect` into `batch`. */
  def pack(
    batch: InstanceBatch,
    rect: MinimapRect,
    canvasWidth: Double,
    canvasHeight: Double,
    hudTopInsetPx: Double,
    camera: Camera,
    state: GameState,
    rules: GameRules,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Unit =
    batch.clear()
    val cellPx: Float = rect.pxPerTile.toFloat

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
          ResourceBlipHalfPx,
          ResourceBlipHalfPx,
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
        if visible then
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
            if base.spec.isBuilding then math.max(MinBuildingHalfPx, base.spec.footprintTiles.toFloat * cellPx * 0.5f)
            else UnitBlipHalfPx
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

    // White camera viewport outline clamped to map bounds
    val mapW: Double = rules.map.width.toDouble
    val mapH: Double = rules.map.height.toDouble
    val (vw0, vh0) = camera.screenToWorld(0.0, hudTopInsetPx)
    val (vw1, vh1) = camera.screenToWorld(canvasWidth, canvasHeight)
    val (rx0, ry0) = Minimap.worldToMinimap(Math.clamp(vw0, 0.0, mapW), Math.clamp(vh0, 0.0, mapH), rect)
    val (rx1, ry1) = Minimap.worldToMinimap(Math.clamp(vw1, 0.0, mapW), Math.clamp(vh1, 0.0, mapH), rect)
    val hw: Float = math.max(1.0f, ((rx1 - rx0) * 0.5).toFloat)
    val hh: Float = math.max(1.0f, ((ry1 - ry0) * 0.5).toFloat)
    val strokeNorm: Float = ViewportStrokePx / math.max(1.0f, math.min(hw, hh))
    batch.push(
      ((rx0 + rx1) * 0.5).toFloat,
      ((ry0 + ry1) * 0.5).toFloat,
      hw,
      hh,
      0.96f,
      0.98f,
      1.0f,
      0.94f,
      0.0f,
      InstanceBatch.HollowRectShape,
      strokeNorm,
      0.0f,
    )
  end pack

end MinimapPacker
