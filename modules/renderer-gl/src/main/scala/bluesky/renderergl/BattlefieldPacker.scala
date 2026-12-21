package bluesky.renderergl

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.world.VisionGrid
import bluesky.engine.RenderFrame
import bluesky.ui.{ CommandCard, Interpolation, SpriteKind }
import scala.annotation.switch
import scala.collection.immutable.IntMap

/** Transient visual weapon tracer beam tracked in renderer-local state. */
final case class GlTracer(fromX: Float, fromY: Float, toX: Float, toY: Float, expiresAtNanos: Long)

/** Transient visual AoE explosion ring tracked in renderer-local state. */
final case class GlSplash(x: Float, y: Float, radiusTiles: Float, startedAtNanos: Long, expiresAtNanos: Long)

/** Packs an entire `RenderFrame` (resources, buildings, units, bars, order lines, VFX) into one `InstanceBatch`. */
object BattlefieldPacker:
  private inline val VelocityHeadingEps = 1e-4
  private inline val SelectionExpandTiles = 0.14f
  private inline val HpBarHeightTiles = 0.13f
  private inline val HpBarOffsetTiles = 0.22f
  private inline val ProgressBarOffsetTiles = 0.16f
  private inline val OrderLineThickness = 0.08f
  private inline val WaypointRadiusTiles = 0.14f
  private inline val TracerThickness = 0.13f
  private inline val ProjectileRadiusTiles = 0.24f
  private inline val MinResourceScale = 0.65f
  private inline val MaxResourceAmount = 1500.0f
  private inline val GroundShadowScale = 1.05f
  private inline val GroundShadowOffsetX = 0.10f
  private inline val GroundShadowOffsetY = 0.12f
  private inline val AirShadowOffsetX = 0.32f
  private inline val AirShadowOffsetY = 0.38f
  private inline val ConstructionAlpha = 0.62f
  private inline val GhostAlpha = 0.55f
  private inline val RingStrokeUnit = 0.18f
  private inline val RingStrokeSplash = 0.14f
  private inline val BorderStrokeBuilding = 0.06f

  private final case class Rgb(r: Float, g: Float, b: Float)

  private val Player1Color: Rgb = Rgb(0.25f, 0.77f, 1.0f)
  private val Player2Color: Rgb = Rgb(1.0f, 0.36f, 0.36f)
  private val NeutralColor: Rgb = Rgb(0.82f, 0.82f, 0.47f)
  private val PlacementOkColor: Rgb = Rgb(0.25f, 0.92f, 0.45f)
  private val PlacementBlockedColor: Rgb = Rgb(1.0f, 0.28f, 0.28f)

  def pack(
    batch: InstanceBatch,
    frame: RenderFrame,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    selected: Set[EntityId],
    pendingBuildKind: Option[UnitKindId],
    cursorWorld: (Double, Double),
    alpha: Double,
    timeSeconds: Float,
    nowNanos: Long,
    tracers: Vector[GlTracer],
    splashes: Vector[GlSplash],
    lastHeadings: scala.collection.mutable.HashMap[Int, Double],
  ): Unit =
    batch.clear()
    val state: GameState = frame.current

    packResources(batch, state, timeSeconds)
    packBuildings(batch, state, spriteKinds, controlledPlayer, visionOpt, selected, timeSeconds)
    packPlacementPreview(batch, state, rules, spriteKinds, controlledPlayer, pendingBuildKind, cursorWorld, timeSeconds)
    packOrderLines(batch, frame, alpha, selected, timeSeconds)
    packUnits(batch, frame, spriteKinds, controlledPlayer, visionOpt, selected, alpha, timeSeconds, lastHeadings, false)
    packUnits(batch, frame, spriteKinds, controlledPlayer, visionOpt, selected, alpha, timeSeconds, lastHeadings, true)
    packCombatVfx(batch, state, tracers, splashes, nowNanos, timeSeconds)
  end pack

  private def isVisibleTo(base: EntityBase, controlledPlayer: PlayerId, visionOpt: Option[VisionGrid]): Boolean =
    val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
    !isHostile ||
      visionOpt.forall(v => v.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
  end isVisibleTo

  private def teamRgb(owner: PlayerId): Rgb =
    owner.value match
      case 1 => Player1Color
      case 2 => Player2Color
      case _ => NeutralColor
  end teamRgb

  private def packResources(batch: InstanceBatch, state: GameState, timeSeconds: Float): Unit =
    state.resources.foreach: (rawId, resNode) =>
      state.entities.get(rawId).foreach: base =>
        val wx: Float = base.transform.position.x.toFloat
        val wy: Float = base.transform.position.y.toFloat
        val ratio: Float = Math.clamp(resNode.remaining.toFloat / MaxResourceAmount, 0.0f, 1.0f)
        val scale: Float = MinResourceScale + (1.0f - MinResourceScale) * ratio
        val r: Float = base.transform.radius.toFloat * scale
        batch.push(
          wx + GroundShadowOffsetX,
          wy + GroundShadowOffsetY,
          r * 1.1f,
          r * 0.9f,
          0.02f,
          0.03f,
          0.05f,
          0.42f,
          0.0f,
          InstanceBatch.SoftShadowShape,
          0.0f,
          timeSeconds,
        )
        if resNode.kind.tag == ResourceKind.MineralsTag then
          batch.push(
            wx,
            wy,
            r * 1.15f,
            r * 1.15f,
            0.33f,
            0.91f,
            1.0f,
            1.0f,
            0.0f,
            InstanceBatch.MineralCrystalShape,
            ratio,
            timeSeconds,
          )
        else
          batch.push(
            wx,
            wy,
            r * 1.15f,
            r * 1.15f,
            0.35f,
            0.96f,
            0.57f,
            1.0f,
            0.0f,
            InstanceBatch.GasGeyserShape,
            ratio,
            timeSeconds,
          )
  end packResources

  private def packBuildings(
    batch: InstanceBatch,
    state: GameState,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    selected: Set[EntityId],
    timeSeconds: Float,
  ): Unit =
    state.entities.foreach: (rawId, base) =>
      val spec: UnitSpec = base.spec
      if !spec.isResource && spec.isBuilding && isVisibleTo(base, controlledPlayer, visionOpt) then
        val entityId: EntityId = EntityId(rawId)
        val wx: Float = base.transform.position.x.toFloat
        val wy: Float = base.transform.position.y.toFloat
        val halfSide: Float = spec.footprintTiles.toFloat * 0.5f
        val isSelected: Boolean = selected.contains(entityId)
        val underBuild: Boolean = state.underConstruction.contains(rawId)
        val team: Rgb = teamRgb(base.owner)
        val shapeId: Int = InstanceBatch.shapeIdFor(SpriteKind.require(spriteKinds, base.kind))
        val buildFlag: Float = if underBuild then 1.0f else 0.0f
        val bodyAlpha: Float = if underBuild then ConstructionAlpha else 1.0f

        batch.push(
          wx + halfSide * 0.1f,
          wy + halfSide * 0.1f,
          halfSide * 1.04f,
          halfSide * 1.04f,
          0.02f,
          0.03f,
          0.05f,
          0.45f,
          0.0f,
          InstanceBatch.SolidRectShape,
          0.0f,
          timeSeconds,
        )
        batch.push(wx, wy, halfSide, halfSide, team.r, team.g, team.b, bodyAlpha, 0.0f, shapeId, buildFlag, timeSeconds)

        if isSelected then
          val pad: Float = halfSide + SelectionExpandTiles
          batch.push(
            wx,
            wy,
            pad,
            pad,
            0.31f,
            1.0f,
            0.47f,
            0.95f,
            0.0f,
            InstanceBatch.HollowRectShape,
            BorderStrokeBuilding,
            timeSeconds,
          )

        state.vitals.get(rawId).foreach: vitals =>
          if vitals.hp < vitals.maxHp || isSelected then
            val hpRatio: Float =
              if vitals.maxHp.isPositive then vitals.hp.raw.toFloat / vitals.maxHp.raw.toFloat else 0.0f
            packBar(batch, wx, wy - halfSide - HpBarOffsetTiles, halfSide * 2.0f, hpRatio, 0.31f, 0.86f, 0.39f)

        state.underConstruction.get(rawId).foreach: c =>
          val pct: Float =
            if c.totalTicks > 0 then 1.0f - (c.ticksRemaining.toFloat / c.totalTicks.toFloat) else 1.0f
          packBar(batch, wx, wy + halfSide + ProgressBarOffsetTiles, halfSide * 2.0f, pct, 1.0f, 0.77f, 0.25f)

        state.producers.get(rawId).flatMap(_.items.headOption).foreach: item =>
          val pct: Float =
            if item.totalTicks > 0 then 1.0f - (item.ticksRemaining.toFloat / item.totalTicks.toFloat) else 1.0f
          packBar(batch, wx, wy + halfSide + ProgressBarOffsetTiles, halfSide * 2.0f, pct, 0.31f, 0.82f, 1.0f)
  end packBuildings

  private def packPlacementPreview(
    batch: InstanceBatch,
    state: GameState,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    pendingBuildKind: Option[UnitKindId],
    cursorWorld: (Double, Double),
    timeSeconds: Float,
  ): Unit =
    pendingBuildKind.flatMap(rules.specOf).foreach: bSpec =>
      val anchor: TileCoord = CommandCard.placementAnchorFor(cursorWorld._1, cursorWorld._2, bSpec.footprintTiles)
      val fp: Int = bSpec.footprintTiles
      val shapeId: Int = InstanceBatch.shapeIdFor(SpriteKind.require(spriteKinds, bSpec.kind))
      val team: Rgb = teamRgb(controlledPlayer)
      val cx: Float = anchor.x.toFloat + fp.toFloat * 0.5f
      val cy: Float = anchor.y.toFloat + fp.toFloat * 0.5f

      var dy: Int = 0
      while dy < fp do
        val ty: Int = anchor.y + dy
        val tileCy: Float = ty.toFloat + 0.5f
        var dx: Int = 0
        while dx < fp do
          val tx: Int = anchor.x + dx
          val ok: Boolean = rules.map.isBuildable(tx, ty) && !state.dynamicBlocked.contains(rules.map.indexOf(tx, ty))
          val col: Rgb = if ok then PlacementOkColor else PlacementBlockedColor
          batch.push(
            tx.toFloat + 0.5f,
            tileCy,
            0.47f,
            0.47f,
            col.r,
            col.g,
            col.b,
            0.35f,
            0.0f,
            InstanceBatch.SolidRectShape,
            0.0f,
            timeSeconds,
          )
          dx += 1
        dy += 1

      val halfFp: Float = fp.toFloat * 0.5f
      batch.push(cx, cy, halfFp, halfFp, team.r, team.g, team.b, GhostAlpha, 0.0f, shapeId, 1.0f, timeSeconds)
  end packPlacementPreview

  private def packOrderLines(
    batch: InstanceBatch,
    frame: RenderFrame,
    alpha: Double,
    selected: Set[EntityId],
    timeSeconds: Float,
  ): Unit =
    val state: GameState = frame.current
    selected.foreach: id =>
      state.entities.get(id.value).foreach: base =>
        val ordersToDraw: Vector[UnitOrder] =
          state.producers.get(id.value) match
            case Some(prodQueue) => prodQueue.rallyOrders
            case None            => state.orders.get(id.value).map(_.orders).getOrElse(Vector.empty)
        if ordersToDraw.nonEmpty then
          val (startWx, startWy) = Interpolation.interpolatedPosition(id.value, base, frame, alpha)
          var prevX: Float = startWx.toFloat
          var prevY: Float = startWy.toFloat
          ordersToDraw.foreach: order =>
            (order.tag: @switch) match
              case UnitOrder.MoveToTag =>
                val target: Vec2 = order.asInstanceOf[UnitOrder.MoveTo].target
                val nx: Float = target.x.toFloat
                val ny: Float = target.y.toFloat
                batch.pushLine(prevX, prevY, nx, ny, OrderLineThickness, 0.43f, 1.0f, 0.55f, 0.65f, 0.0f, timeSeconds)
                batch.push(
                  nx,
                  ny,
                  WaypointRadiusTiles,
                  WaypointRadiusTiles,
                  0.43f,
                  1.0f,
                  0.55f,
                  0.85f,
                  0.0f,
                  InstanceBatch.RingShape,
                  0.45f,
                  timeSeconds,
                )
                prevX = nx
                prevY = ny
              case UnitOrder.AttackMoveTag =>
                val target: Vec2 = order.asInstanceOf[UnitOrder.AttackMove].target
                val nx: Float = target.x.toFloat
                val ny: Float = target.y.toFloat
                batch.pushLine(prevX, prevY, nx, ny, OrderLineThickness, 1.0f, 0.35f, 0.35f, 0.75f, 0.0f, timeSeconds)
                batch.push(
                  nx,
                  ny,
                  WaypointRadiusTiles,
                  WaypointRadiusTiles,
                  1.0f,
                  0.35f,
                  0.35f,
                  0.9f,
                  0.0f,
                  InstanceBatch.RingShape,
                  0.45f,
                  timeSeconds,
                )
                prevX = nx
                prevY = ny
              case UnitOrder.AttackTag =>
                val targetId: EntityId = order.asInstanceOf[UnitOrder.Attack].targetId
                state.entityOf(targetId).foreach: targetBase =>
                  val nx: Float = targetBase.transform.position.x.toFloat
                  val ny: Float = targetBase.transform.position.y.toFloat
                  batch.pushLine(prevX, prevY, nx, ny, OrderLineThickness, 1.0f, 0.35f, 0.35f, 0.78f, 0.0f, timeSeconds)
                  prevX = nx
                  prevY = ny
              case UnitOrder.GatherTag =>
                val resourceId: EntityId = order.asInstanceOf[UnitOrder.Gather].resourceId
                state.entityOf(resourceId).foreach: resBase =>
                  val nx: Float = resBase.transform.position.x.toFloat
                  val ny: Float = resBase.transform.position.y.toFloat
                  batch.pushLine(prevX, prevY, nx, ny, OrderLineThickness, 0.45f, 0.95f, 1.0f, 0.75f, 0.0f, timeSeconds)
                  prevX = nx
                  prevY = ny
              case UnitOrder.PatrolTag =>
                val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
                val nx: Float = patrol.target.x.toFloat
                val ny: Float = patrol.target.y.toFloat
                batch.pushLine(prevX, prevY, nx, ny, OrderLineThickness, 0.37f, 0.75f, 1.0f, 0.78f, 0.0f, timeSeconds)
                patrol.returnPoint.foreach: origin =>
                  val rx: Float = origin.x.toFloat
                  val ry: Float = origin.y.toFloat
                  batch.pushLine(nx, ny, rx, ry, OrderLineThickness, 0.37f, 0.75f, 1.0f, 0.55f, 0.0f, timeSeconds)
                prevX = nx
                prevY = ny
              case UnitOrder.StopTag | UnitOrder.BuildTag | UnitOrder.HoldPositionTag => ()
              case other => throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
  end packOrderLines

  private def packUnits(
    batch: InstanceBatch,
    frame: RenderFrame,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    selected: Set[EntityId],
    alpha: Double,
    timeSeconds: Float,
    lastHeadings: scala.collection.mutable.HashMap[Int, Double],
    airLayer: Boolean,
  ): Unit =
    val state: GameState = frame.current
    state.entities.foreach: (rawId, base) =>
      val spec: UnitSpec = base.spec
      val isAir: Boolean = spec.layer == MovementLayer.Air
      if !spec.isResource && !spec.isBuilding && isAir == airLayer && isVisibleTo(base, controlledPlayer, visionOpt)
      then
        val entityId: EntityId = EntityId(rawId)
        val (wxD, wyD) = Interpolation.interpolatedPosition(rawId, base, frame, alpha)
        val wx: Float = wxD.toFloat
        val wy: Float = wyD.toFloat
        val radius: Float = base.transform.radius.toFloat
        val isSelected: Boolean = selected.contains(entityId)
        val team: Rgb = teamRgb(base.owner)
        val heading: Float = resolveHeading(rawId, base, state, lastHeadings).toFloat
        val shapeId: Int = InstanceBatch.shapeIdFor(SpriteKind.require(spriteKinds, base.kind))

        // Selection ring
        if isSelected then
          val ringR: Float = radius + SelectionExpandTiles
          batch.push(wx, wy, ringR, ringR, 0.31f, 1.0f, 0.47f, 0.95f, 0.0f, InstanceBatch.RingShape, RingStrokeUnit, 0f)

        // Drop shadow
        val shadowOx: Float = if isAir then AirShadowOffsetX else GroundShadowOffsetX
        val shadowOy: Float = if isAir then AirShadowOffsetY else GroundShadowOffsetY
        val shadowAlpha: Float = if isAir then 0.32f else 0.44f
        batch.push(
          wx + shadowOx,
          wy + shadowOy,
          radius * GroundShadowScale,
          radius * 0.92f,
          0.02f,
          0.03f,
          0.05f,
          shadowAlpha,
          0.0f,
          InstanceBatch.SoftShadowShape,
          0.0f,
          timeSeconds,
        )

        // Unit SDF sprite
        val cargoParam: Float =
          state.harvesters.get(rawId).filter(_.carryingAmount > 0).flatMap(_.carryingKind) match
            case Some(ResourceKind.Minerals) => 1.0f
            case Some(ResourceKind.Gas)      => 2.0f
            case None                        => 0.0f
        val spriteR: Float = radius * 1.15f
        batch.push(wx, wy, spriteR, spriteR, team.r, team.g, team.b, 1.0f, heading, shapeId, cargoParam, timeSeconds)

        // HP bar when damaged or selected
        state.vitals.get(rawId).foreach: vitals =>
          if vitals.hp < vitals.maxHp || isSelected then
            val hpRatio: Float =
              if vitals.maxHp.isPositive then vitals.hp.raw.toFloat / vitals.maxHp.raw.toFloat else 0.0f
            packBar(batch, wx, wy - radius - HpBarOffsetTiles, radius * 2.1f, hpRatio, 0.31f, 0.86f, 0.39f)
  end packUnits

  private def packCombatVfx(
    batch: InstanceBatch,
    state: GameState,
    tracers: Vector[GlTracer],
    splashes: Vector[GlSplash],
    nowNanos: Long,
    timeSeconds: Float,
  ): Unit =
    tracers.foreach: t =>
      batch.pushLine(t.fromX, t.fromY, t.toX, t.toY, TracerThickness, 1.0f, 0.92f, 0.48f, 0.95f, 1.0f, timeSeconds)

    state.projectiles.valuesIterator.foreach: proj =>
      val sx: Float = proj.position.x.toFloat
      val sy: Float = proj.position.y.toFloat
      val tx: Float = proj.targetPos.x.toFloat
      val ty: Float = proj.targetPos.y.toFloat
      val heading: Float = math.atan2((ty - sy).toDouble, (tx - sx).toDouble).toFloat
      batch.push(
        sx,
        sy,
        ProjectileRadiusTiles * 1.4f,
        ProjectileRadiusTiles,
        1.0f,
        0.65f,
        0.22f,
        1.0f,
        heading,
        InstanceBatch.ProjectileShape,
        1.0f,
        timeSeconds,
      )

    splashes.foreach: s =>
      val span: Float = math.max(1L, s.expiresAtNanos - s.startedAtNanos).toFloat
      val progress: Float = Math.clamp((nowNanos - s.startedAtNanos).toFloat / span, 0.0f, 1.0f)
      val r: Float = s.radiusTiles * (0.35f + 0.65f * progress)
      val alpha: Float = (1.0f - progress) * 0.9f
      batch.push(s.x, s.y, r, r, 1.0f, 0.56f, 0.18f, alpha, 0.0f, InstanceBatch.RingShape, RingStrokeSplash, progress)
  end packCombatVfx

  private def packBar(
    batch: InstanceBatch,
    cx: Float,
    cy: Float,
    width: Float,
    ratio: Float,
    r: Float,
    g: Float,
    b: Float,
  ): Unit =
    val clamped: Float = Math.clamp(ratio, 0.0f, 1.0f)
    val hw: Float = width * 0.5f
    val hh: Float = HpBarHeightTiles * 0.5f
    batch.push(cx, cy, hw, hh, 0.10f, 0.11f, 0.14f, 0.88f, 0.0f, InstanceBatch.SolidRectShape, 0.0f, 0.0f)
    if clamped > 0.0f then
      val fillW: Float = width * clamped
      val fillCx: Float = cx - hw + fillW * 0.5f
      batch.push(fillCx, cy, fillW * 0.5f, hh, r, g, b, 0.96f, 0.0f, InstanceBatch.SolidRectShape, 0.0f, 0.0f)
  end packBar

  private def resolveHeading(
    rawId: Int,
    base: EntityBase,
    state: GameState,
    lastHeadings: scala.collection.mutable.HashMap[Int, Double],
  ): Double =
    val targetHeadingOpt: Option[Double] =
      state.combat.get(rawId).flatMap(_.targetId).flatMap(state.entityOf).map: targetBase =>
        math.atan2(
          targetBase.transform.position.y.toDouble - base.transform.position.y.toDouble,
          targetBase.transform.position.x.toDouble - base.transform.position.x.toDouble,
        )
    val velocityHeadingOpt: Option[Double] =
      state.velocities.get(rawId).flatMap: vel =>
        val vx: Double = vel.x.toDouble
        val vy: Double = vel.y.toDouble
        if vx * vx + vy * vy > VelocityHeadingEps then Some(math.atan2(vy, vx)) else None

    val heading: Double = targetHeadingOpt
      .orElse(velocityHeadingOpt)
      .orElse(lastHeadings.get(rawId))
      .getOrElse(if base.owner.value == 2 then math.Pi else 0.0)
    lastHeadings.update(rawId, heading)
    heading
  end resolveHeading

end BattlefieldPacker
