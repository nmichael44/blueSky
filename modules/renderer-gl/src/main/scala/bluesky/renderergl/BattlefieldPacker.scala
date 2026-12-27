package bluesky.renderergl

import bluesky.core.math.Vec2
import bluesky.core.model.*
import bluesky.core.sim.{ Placement, PlayerKnowledge }
import bluesky.core.world.VisionGrid
import bluesky.engine.RenderFrame
import bluesky.ui.*
import scala.annotation.switch
import scala.collection.immutable.{ BitSet, IntMap }

/** Transient visual weapon tracer beam tracked in renderer-local state; heights are in tiles above the ground. */
final case class GlTracer(
  fromX: Float,
  fromY: Float,
  fromZ: Float,
  toX: Float,
  toY: Float,
  toZ: Float,
  expiresAtNanos: Long,
)

/** Transient visual AoE explosion ring tracked in renderer-local state. */
final case class GlSplash(x: Float, y: Float, radiusTiles: Float, startedAtNanos: Long, expiresAtNanos: Long)

/** Packs a `RenderFrame` for the GPU: 3D models, flat markings on the ground, and overlays placed in screen pixels.
  *
  * Overlays (health bars, shots) are projected with the camera on the CPU, so they face the viewer at any height.
  */
object BattlefieldPacker:
  private inline val SelectionExpandTiles = 0.14f
  private inline val BarHalfHeightPx = 2.6f
  private inline val BarSpacingPx = 7.0f
  private inline val BarBorderPx = 1.0f
  private inline val ReferenceWindowHeightPx = 1080.0
  private inline val UnitBarWidthPerRadius = 2.1f
  private inline val BuildingBarWidthShare = 0.8f
  private inline val OrderLineThickness = 0.08f
  // With the 10-cell subdivided ground decal mesh, 2.5-tile segments sample terrain height every 0.25 tiles.
  private inline val MaxOrderSegmentTiles = 2.5f
  private inline val WaypointRadiusTiles = 0.14f
  private inline val TracerThicknessTiles = 0.09f
  private inline val ProjectileRadiusTiles = 0.24f
  private inline val MinResourceScale = 0.65f
  private inline val MaxResourceAmount = 1500.0f
  private inline val GoldenAngleRad = 2.399963
  private inline val DecorativeRotationCount = 64
  private inline val GhostOpacity = 0.8f
  private inline val PlacementTileAlpha = 0.32f
  private inline val RingStrokeUnit = 0.14f
  private inline val RingStrokeSplash = 0.14f
  private inline val BorderStrokeBuildingTiles = 0.07f
  private inline val RadarRadPerSec = 0.9
  private inline val FullyBuilt = 1.0f
  // Worker cargo: a miniature resource model on the rear tray
  private inline val CargoBackOffsetTiles = 0.15f
  private inline val CargoHeight = 0.24f
  private inline val MineralCargoScale = 0.24f
  private inline val GasCargoScale = 0.17f

  private final case class Rgb(r: Float, g: Float, b: Float)

  /** Evenly spread rotations: consecutive entries are a golden angle (about 137.5 degrees) apart. */
  private val DecorativeRotations: IArray[Rotation] =
    IArray.tabulate(DecorativeRotationCount)(i => Rotation.ofAngle(i * GoldenAngleRad))

  private val Player1Team: TeamColor = TeamColor(0.008f, 0.15f, 0.80f)
  private val Player2Team: TeamColor = TeamColor(0.80f, 0.045f, 0.03f)
  private val NeutralTeam: TeamColor = TeamColor(0.55f, 0.55f, 0.25f)
  private val PlacementOkColor: Rgb = Rgb(0.25f, 0.92f, 0.45f)
  private val PlacementBlockedColor: Rgb = Rgb(1.0f, 0.28f, 0.28f)
  private val HealthColor: Rgb = Rgb(0.31f, 0.86f, 0.39f)
  private val ConstructionColor: Rgb = Rgb(1.0f, 0.77f, 0.25f)
  private val ProductionColor: Rgb = Rgb(0.31f, 0.82f, 1.0f)

  /** Clears `ground` and `models` and packs them; appends to `overlay`, which the caller clears. */
  def pack(
    ground: InstanceBatch,
    models: ModelBatches,
    overlay: InstanceBatch,
    camera: Camera,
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
    headings: HeadingCache,
    terrain: TerrainHeight = TerrainHeight.Flat,
    projectileArcs: ProjectileArcCache,
  ): Unit =
    ground.clear()
    models.clear()
    val state: GameState = frame.current
    val inFog: IntMap[RememberedBuilding] =
      if visionOpt.isDefined then PlayerKnowledge.buildingsInFog(state, controlledPlayer) else IntMap.empty

    packResources(models, state, controlledPlayer, visionOpt, inFog, terrain)
    packBuildings(
      ground,
      models,
      overlay,
      camera,
      state,
      spriteKinds,
      controlledPlayer,
      visionOpt,
      selected,
      timeSeconds,
      terrain,
    )
    packRememberedBuildings(models, spriteKinds, inFog, terrain)
    packPlacementPreview(
      ground,
      models,
      state,
      rules,
      spriteKinds,
      controlledPlayer,
      pendingBuildKind,
      cursorWorld,
      terrain,
    )
    packPlannedBuildings(models, state, rules, spriteKinds, controlledPlayer, terrain)
    packOrderLines(ground, frame, rules, controlledPlayer, visionOpt, alpha, selected, timeSeconds, terrain)
    packUnits(
      ground,
      models,
      overlay,
      camera,
      frame,
      spriteKinds,
      controlledPlayer,
      visionOpt,
      selected,
      alpha,
      headings,
      terrain,
    )
    packCombatVfx(
      ground,
      overlay,
      camera,
      frame,
      visionOpt,
      alpha,
      tracers,
      splashes,
      nowNanos,
      timeSeconds,
      terrain,
      projectileArcs,
    )
  end pack

  private def isVisibleTo(base: EntityBase, controlledPlayer: PlayerId, visionOpt: Option[VisionGrid]): Boolean =
    val isHostile: Boolean = !base.owner.isNeutral && base.owner != controlledPlayer
    !isHostile ||
      visionOpt.forall(v => v.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
  end isVisibleTo

  private def teamColor(owner: PlayerId): TeamColor =
    owner.value match
      case 1 => Player1Team
      case 2 => Player2Team
      case _ => NeutralTeam
  end teamColor

  /** Buildings have a front: player 2 starts in the east, so theirs faces west. */
  private def buildingHeading(owner: PlayerId): Rotation =
    if owner.value == 2 then Rotation.West else Rotation.East
  end buildingHeading

  /** Fixed, arbitrary-looking rotation so that neighboring resources do not look like copies of each other.
    *
    * The id only serves as a seed: it never changes, and neighbors have different ones.
    */
  private def decorativeRotation(rawId: Int): Rotation =
    DecorativeRotations(Math.floorMod(rawId, DecorativeRotationCount))
  end decorativeRotation

  private def packResources(
    models: ModelBatches,
    state: GameState,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    inFog: IntMap[RememberedBuilding],
    terrain: TerrainHeight,
  ): Unit =
    // A finished refinery replaces the geyser under it, but one in the fog of war only as the player remembers it.
    def isCovered(node: ResourceNode, geyser: EntityBase): Boolean =
      node.refineryId.exists: refineryId =>
        !state.underConstruction.contains(refineryId.value) &&
          state.entityOf(refineryId).exists(isVisibleTo(_, controlledPlayer, visionOpt))
      || PlayerKnowledge.refineryAt(inFog, geyser.transform.position).exists((_, seen) => seen.construction.isEmpty)
    end isCovered

    state.resources.foreach: (rawId, resNode) =>
      state.entities.get(rawId).filterNot(isCovered(resNode, _)).foreach: base =>
        val wx: Double = base.transform.position.x.toDouble
        val wy: Double = base.transform.position.y.toDouble
        val ratio: Float = Math.clamp(resNode.remaining.toFloat / MaxResourceAmount, 0.0f, 1.0f)
        models.push(
          model = ModelLibrary.modelForResource(resNode.kind, rawId),
          x = wx.toFloat,
          y = wy.toFloat,
          z = terrain.heightAt(wx, wy).toFloat,
          scale = MinResourceScale + (1.0f - MinResourceScale) * ratio,
          team = NeutralTeam,
          opacity = 1.0f,
          heading = decorativeRotation(rawId),
          partYaw = Rotation.Unturned,
          built = FullyBuilt,
        )
  end packResources

  private def packBuildings(
    ground: InstanceBatch,
    models: ModelBatches,
    overlay: InstanceBatch,
    camera: Camera,
    state: GameState,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    selected: Set[EntityId],
    timeSeconds: Float,
    terrain: TerrainHeight,
  ): Unit =
    // Shared by all buildings; only models with a turning part (the command base's radar) react to it
    val radarYaw: Rotation = Rotation.ofAngle(timeSeconds * RadarRadPerSec)
    val scale: Float = barScale(camera.viewport.height)
    state.entities.foreach: (rawId, base) =>
      val spec: UnitSpec = base.spec
      if !spec.isResource && spec.isBuilding && isVisibleTo(base, controlledPlayer, visionOpt) then
        val wxD: Double = base.transform.position.x.toDouble
        val wyD: Double = base.transform.position.y.toDouble
        val wx: Float = wxD.toFloat
        val wy: Float = wyD.toFloat
        val groundZ: Double = terrain.heightAt(wxD, wyD)
        val kind: SpriteKind = SpriteKind.require(spriteKinds, base.kind)
        val halfSide: Float = spec.footprintTiles.toFloat * 0.5f
        val isSelected: Boolean = selected.contains(EntityId(rawId))
        val built: Float = builtShare(state.underConstruction.get(rawId))
        packBuildingModel(
          models,
          kind,
          base,
          built,
          if built < FullyBuilt then Rotation.Unturned else radarYaw,
          groundZ.toFloat,
        )

        if isSelected then
          val pad: Float = halfSide + SelectionExpandTiles
          ground.push(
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
            BorderStrokeBuildingTiles,
            timeSeconds,
          )

        val barWidth: Float = spec.footprintTiles.toFloat * BuildingBarWidthShare
        val barAt: ScreenPoint = camera.project(wxD, wyD, groundZ + BodyHeight.top(base, kind))
        state.vitals.get(rawId).foreach: vitals =>
          if vitals.hp < vitals.maxHp || isSelected then
            packBar(overlay, barAt, 0, barWidth, hpRatio(vitals), HealthColor, scale)

        if built < FullyBuilt then packBar(overlay, barAt, 1, barWidth, built, ConstructionColor, scale)
        else
          state.producers.get(rawId).flatMap(_.items.headOption).foreach: item =>
            val done: Float =
              if item.totalTicks > 0 then 1.0f - (item.ticksRemaining.toFloat / item.totalTicks.toFloat) else 1.0f
            packBar(overlay, barAt, 1, barWidth, done, ProductionColor, scale)
  end packBuildings

  /** Draws enemy buildings in the fog of war as last seen, standing still and without bars, which would be outdated. */
  private def packRememberedBuildings(
    models: ModelBatches,
    spriteKinds: IntMap[SpriteKind],
    inFog: IntMap[RememberedBuilding],
    terrain: TerrainHeight,
  ): Unit =
    inFog.valuesIterator.foreach: remembered =>
      val kind: SpriteKind = SpriteKind.require(spriteKinds, remembered.base.kind)
      val wz: Float = terrain
        .heightAt(remembered.base.transform.position.x.toDouble, remembered.base.transform.position.y.toDouble)
        .toFloat
      packBuildingModel(models, kind, remembered.base, builtShare(remembered.construction), Rotation.Unturned, wz)
  end packRememberedBuildings

  private def packBuildingModel(
    models: ModelBatches,
    kind: SpriteKind,
    base: EntityBase,
    built: Float,
    partYaw: Rotation,
    groundZ: Float,
  ): Unit =
    models.push(
      model = ModelLibrary.modelFor(kind),
      x = base.transform.position.x.toFloat,
      y = base.transform.position.y.toFloat,
      z = groundZ,
      scale = 1.0f,
      team = teamColor(base.owner),
      opacity = 1.0f,
      heading = buildingHeading(base.owner),
      partYaw = partYaw,
      built = built,
    )
  end packBuildingModel

  private def builtShare(construction: Option[ConstructionState]): Float =
    construction match
      case Some(c) if c.totalTicks > 0 => 1.0f - c.ticksRemaining.toFloat / c.totalTicks.toFloat
      case _                           => FullyBuilt
  end builtShare

  private def packPlacementPreview(
    ground: InstanceBatch,
    models: ModelBatches,
    state: GameState,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    pendingBuildKind: Option[UnitKindId],
    cursorWorld: (Double, Double),
    terrain: TerrainHeight,
  ): Unit =
    pendingBuildKind.flatMap(rules.specOf).foreach: bSpec =>
      val anchor: TileCoord = CommandCard.placementAnchor(state, bSpec, cursorWorld._1, cursorWorld._2)
      val fp: Int = bSpec.footprintTiles
      val isOnGeyser: Boolean =
        bSpec.isRefinery && PlayerKnowledge.canPlace(state, rules.map, bSpec, anchor, controlledPlayer)
      val blocked: BitSet = PlayerKnowledge.blockedTiles(state, rules.map, controlledPlayer)

      var dy: Int = 0
      while dy < fp do
        val ty: Int = anchor.y + dy
        var dx: Int = 0
        while dx < fp do
          val tx: Int = anchor.x + dx
          val ok: Boolean =
            if bSpec.isRefinery then isOnGeyser
            else
              rules.map.isBuildable(tx, ty) && !blocked.contains(rules.map.indexOf(tx, ty)) &&
              Placement.isTileClearOfResources(state, tx, ty)
          val col: Rgb = if ok then PlacementOkColor else PlacementBlockedColor
          ground.push(
            tx.toFloat + 0.5f,
            ty.toFloat + 0.5f,
            0.47f,
            0.47f,
            col.r,
            col.g,
            col.b,
            PlacementTileAlpha,
            0.0f,
            InstanceBatch.SolidRectShape,
            0.0f,
            0.0f,
          )
          dx += 1
        dy += 1

      packGhost(models, SpriteKind.require(spriteKinds, bSpec.kind), anchor, fp, controlledPlayer, terrain)
  end packPlacementPreview

  /** Shows the player's own buildings that are paid for but whose worker has not arrived yet. */
  private def packPlannedBuildings(
    models: ModelBatches,
    state: GameState,
    rules: GameRules,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    terrain: TerrainHeight,
  ): Unit =
    state.orders.foreach: (rawId, queue) =>
      if queue.orders.exists(_.tag == UnitOrder.BuildTag) &&
        state.entities.get(rawId).exists(_.owner == controlledPlayer)
      then
        queue.orders.foreach:
          case UnitOrder.Build(kind, anchor) =>
            rules.specOf(kind).foreach: spec =>
              packGhost(
                models,
                SpriteKind.require(spriteKinds, kind),
                anchor,
                spec.footprintTiles,
                controlledPlayer,
                terrain,
              )
          case _ => ()
  end packPlannedBuildings

  private def packGhost(
    models: ModelBatches,
    kind: SpriteKind,
    anchor: TileCoord,
    footprint: Int,
    owner: PlayerId,
    terrain: TerrainHeight,
  ): Unit =
    val cx: Double = anchor.x.toDouble + footprint.toDouble * 0.5
    val cy: Double = anchor.y.toDouble + footprint.toDouble * 0.5
    models.push(
      model = ModelLibrary.modelFor(kind),
      x = cx.toFloat,
      y = cy.toFloat,
      z = terrain.surfaceHeightAt(cx, cy).toFloat,
      scale = 1.0f,
      team = teamColor(owner),
      opacity = GhostOpacity,
      heading = buildingHeading(owner),
      partYaw = Rotation.Unturned,
      built = FullyBuilt,
    )
  end packGhost

  /** Subdivides long ground lines when terrain has elevation so order lines drape smoothly over ramps and cliffs. */
  private def pushDrapedLine(
    batch: InstanceBatch,
    terrain: TerrainHeight,
    x0: Float,
    y0: Float,
    x1: Float,
    y1: Float,
    thickness: Float,
    r: Float,
    g: Float,
    b: Float,
    a: Float,
    timeSeconds: Float,
  ): Unit =
    val len: Float = math.hypot((x1 - x0).toDouble, (y1 - y0).toDouble).toFloat
    if terrain.isFlat || len <= MaxOrderSegmentTiles then
      batch.pushLine(x0, y0, x1, y1, thickness, r, g, b, a, 0.0f, timeSeconds)
    else
      val segs: Int = math.ceil((len / MaxOrderSegmentTiles).toDouble).toInt
      val inv: Float = 1.0f / segs.toFloat
      var i: Int = 0
      while i < segs do
        val t0: Float = i * inv
        val t1: Float = (i + 1) * inv
        batch.pushLine(
          x0 + (x1 - x0) * t0,
          y0 + (y1 - y0) * t0,
          x0 + (x1 - x0) * t1,
          y0 + (y1 - y0) * t1,
          thickness,
          r,
          g,
          b,
          a,
          0.0f,
          timeSeconds,
        )
        i += 1
  end pushDrapedLine

  private def packOrderLines(
    batch: InstanceBatch,
    frame: RenderFrame,
    rules: GameRules,
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    alpha: Double,
    selected: Set[EntityId],
    timeSeconds: Float,
    terrain: TerrainHeight,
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
            def line(x0: Float, y0: Float, x1: Float, y1: Float, r: Float, g: Float, b: Float, a: Float): Unit =
              pushDrapedLine(batch, terrain, x0, y0, x1, y1, OrderLineThickness, r, g, b, a, timeSeconds)
            end line
            (order.tag: @switch) match
              case UnitOrder.MoveToTag =>
                val target: Vec2 = order.asInstanceOf[UnitOrder.MoveTo].target
                val nx: Float = target.x.toFloat
                val ny: Float = target.y.toFloat
                line(prevX, prevY, nx, ny, 0.43f, 1.0f, 0.55f, 0.65f)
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
                line(prevX, prevY, nx, ny, 1.0f, 0.35f, 0.35f, 0.75f)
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
                state.entityOf(targetId).filter(isVisibleTo(_, controlledPlayer, visionOpt)).foreach: targetBase =>
                  val nx: Float = targetBase.transform.position.x.toFloat
                  val ny: Float = targetBase.transform.position.y.toFloat
                  line(prevX, prevY, nx, ny, 1.0f, 0.35f, 0.35f, 0.78f)
                  prevX = nx
                  prevY = ny
              case UnitOrder.GatherTag =>
                val resourceId: EntityId = order.asInstanceOf[UnitOrder.Gather].resourceId
                state.entityOf(resourceId).foreach: resBase =>
                  val nx: Float = resBase.transform.position.x.toFloat
                  val ny: Float = resBase.transform.position.y.toFloat
                  line(prevX, prevY, nx, ny, 0.45f, 0.95f, 1.0f, 0.75f)
                  prevX = nx
                  prevY = ny
              case UnitOrder.PatrolTag =>
                val patrol: UnitOrder.Patrol = order.asInstanceOf[UnitOrder.Patrol]
                val nx: Float = patrol.target.x.toFloat
                val ny: Float = patrol.target.y.toFloat
                line(prevX, prevY, nx, ny, 0.37f, 0.75f, 1.0f, 0.78f)
                patrol.returnPoint.foreach: origin =>
                  line(nx, ny, origin.x.toFloat, origin.y.toFloat, 0.37f, 0.75f, 1.0f, 0.55f)
                prevX = nx
                prevY = ny
              case UnitOrder.BuildTag =>
                val build: UnitOrder.Build = order.asInstanceOf[UnitOrder.Build]
                rules.specOf(build.buildingKind).foreach: spec =>
                  val nx: Float = build.anchor.x.toFloat + spec.footprintTiles.toFloat * 0.5f
                  val ny: Float = build.anchor.y.toFloat + spec.footprintTiles.toFloat * 0.5f
                  line(prevX, prevY, nx, ny, 1.0f, 0.77f, 0.25f, 0.75f)
                  prevX = nx
                  prevY = ny
              case UnitOrder.ConstructTag =>
                state.entityOf(order.asInstanceOf[UnitOrder.Construct].buildingId).foreach: building =>
                  val nx: Float = building.transform.position.x.toFloat
                  val ny: Float = building.transform.position.y.toFloat
                  // A builder already at work needs no line, but its queued orders start from the building.
                  if !state.isConstructing(id) then line(prevX, prevY, nx, ny, 1.0f, 0.77f, 0.25f, 0.75f)
                  prevX = nx
                  prevY = ny
              case UnitOrder.StopTag | UnitOrder.HoldPositionTag => ()
              case other => throw IllegalStateException(s"Unhandled UnitOrder tag: $other")
  end packOrderLines

  private def packUnits(
    ground: InstanceBatch,
    models: ModelBatches,
    overlay: InstanceBatch,
    camera: Camera,
    frame: RenderFrame,
    spriteKinds: IntMap[SpriteKind],
    controlledPlayer: PlayerId,
    visionOpt: Option[VisionGrid],
    selected: Set[EntityId],
    alpha: Double,
    headings: HeadingCache,
    terrain: TerrainHeight,
  ): Unit =
    val state: GameState = frame.current
    val scale: Float = barScale(camera.viewport.height)
    state.entities.foreach: (rawId, base) =>
      val spec: UnitSpec = base.spec
      if !spec.isResource && !spec.isBuilding && isVisibleTo(base, controlledPlayer, visionOpt) then
        val (wxD, wyD) = Interpolation.interpolatedPosition(rawId, base, frame, alpha)
        val wx: Float = wxD.toFloat
        val wy: Float = wyD.toFloat
        val surfaceZ: Double = BodyHeight.surfaceZ(base, wxD, wyD, terrain)
        val kind: SpriteKind = SpriteKind.require(spriteKinds, base.kind)
        val radius: Float = base.transform.radius.toFloat
        val isSelected: Boolean = selected.contains(EntityId(rawId))
        val heading: Rotation = headings.resolve(rawId, base, state)

        models.push(
          model = ModelLibrary.modelFor(kind),
          x = wx,
          y = wy,
          z = (surfaceZ + BodyHeight.base(base)).toFloat,
          scale = 1.0f,
          team = teamColor(base.owner),
          opacity = 1.0f,
          heading = heading,
          partYaw = Rotation.Unturned,
          built = FullyBuilt,
        )
        state.cargo.get(rawId).foreach: cargo =>
          packCargo(models, cargo.kind, rawId, wx, wy, surfaceZ.toFloat, heading)

        if isSelected then
          if spec.layer == MovementLayer.Air then packAirRing(overlay, camera, base, wxD, wyD, surfaceZ, radius)
          else
            val ringR: Float = radius + SelectionExpandTiles
            ground
              .push(wx, wy, ringR, ringR, 0.31f, 1.0f, 0.47f, 0.95f, 0.0f, InstanceBatch.RingShape, RingStrokeUnit, 0f)

        state.vitals.get(rawId).foreach: vitals =>
          if vitals.hp < vitals.maxHp || isSelected then
            val barAt: ScreenPoint = camera.project(wxD, wyD, surfaceZ + BodyHeight.top(base, kind))
            packBar(overlay, barAt, 0, radius * UnitBarWidthPerRadius, hpRatio(vitals), HealthColor, scale)
  end packUnits

  private def packCargo(
    models: ModelBatches,
    kind: ResourceKind,
    rawId: Int,
    wx: Float,
    wy: Float,
    surfaceZ: Float,
    heading: Rotation,
  ): Unit =
    models.push(
      model = ModelLibrary.modelForResource(kind, rawId),
      x = wx - heading.cos * CargoBackOffsetTiles,
      y = wy - heading.sin * CargoBackOffsetTiles,
      z = surfaceZ + CargoHeight,
      scale = if kind.tag == ResourceKind.GasTag then GasCargoScale else MineralCargoScale,
      team = NeutralTeam,
      opacity = 1.0f,
      heading = heading,
      partYaw = Rotation.Unturned,
      built = FullyBuilt,
    )
  end packCargo

  /** Selection ring around a flying unit, at its altitude rather than on the ground below it. */
  private def packAirRing(
    overlay: InstanceBatch,
    camera: Camera,
    base: EntityBase,
    wx: Double,
    wy: Double,
    surfaceZ: Double,
    radius: Float,
  ): Unit =
    val at: ScreenPoint = camera.project(wx, wy, surfaceZ + BodyHeight.center(base))
    val halfWidth: Float = ((radius + SelectionExpandTiles) * at.pixelsPerTile).toFloat
    overlay.push(
      at.x.toFloat,
      at.y.toFloat,
      halfWidth,
      halfWidth * Camera.GroundForeshortening.toFloat,
      0.31f,
      1.0f,
      0.47f,
      0.95f,
      0.0f,
      InstanceBatch.RingShape,
      RingStrokeUnit,
      0.0f,
    )
  end packAirRing

  private def packCombatVfx(
    ground: InstanceBatch,
    overlay: InstanceBatch,
    camera: Camera,
    frame: RenderFrame,
    visionOpt: Option[VisionGrid],
    alpha: Double,
    tracers: Vector[GlTracer],
    splashes: Vector[GlSplash],
    nowNanos: Long,
    timeSeconds: Float,
    terrain: TerrainHeight,
    projectileArcs: ProjectileArcCache,
  ): Unit =
    tracers.foreach: t =>
      if FogFilter.isSegmentVisible(visionOpt, t.fromX, t.fromY, t.toX, t.toY) then
        val from: ScreenPoint = camera.project(t.fromX.toDouble, t.fromY.toDouble, t.fromZ.toDouble)
        val to: ScreenPoint = camera.project(t.toX.toDouble, t.toY.toDouble, t.toZ.toDouble)
        overlay.pushLine(
          from.x.toFloat,
          from.y.toFloat,
          to.x.toFloat,
          to.y.toFloat,
          TracerThicknessTiles * from.pixelsPerTile.toFloat,
          1.0f,
          0.92f,
          0.48f,
          0.95f,
          1.0f,
          timeSeconds,
        )

    frame.current.projectiles.foreach: (rawId, proj) =>
      val (sx, sy) = Interpolation.interpolatedProjectilePosition(rawId, proj, frame, alpha)
      val tx: Double = proj.targetPos.x.toDouble
      val ty: Double = proj.targetPos.y.toDouble
      projectileArcs.recordLaunch(rawId, sx, sy, tx, ty, terrain)
      if FogFilter.isPointVisible(visionOpt, sx, sy) then
        val (zNow, nx, ny, zNext) = projectileArcs.sampleArc(rawId, sx, sy, tx, ty, terrain)
        val at: ScreenPoint = camera.project(sx, sy, zNow)
        val ahead: ScreenPoint = camera.project(nx, ny, zNext)
        val radiusPx: Float = ProjectileRadiusTiles * at.pixelsPerTile.toFloat
        overlay.push(
          at.x.toFloat,
          at.y.toFloat,
          radiusPx * 1.4f,
          radiusPx,
          1.0f,
          0.65f,
          0.22f,
          1.0f,
          math.atan2(ahead.y - at.y, ahead.x - at.x).toFloat,
          InstanceBatch.ProjectileShape,
          1.0f,
          timeSeconds,
        )

    splashes.foreach: s =>
      if FogFilter.isPointVisible(visionOpt, s.x, s.y) then
        val span: Float = math.max(1L, s.expiresAtNanos - s.startedAtNanos).toFloat
        val progress: Float = Math.clamp((nowNanos - s.startedAtNanos).toFloat / span, 0.0f, 1.0f)
        val r: Float = s.radiusTiles * (0.35f + 0.65f * progress)
        val fade: Float = (1.0f - progress) * 0.9f
        ground.push(s.x, s.y, r, r, 1.0f, 0.56f, 0.18f, fade, 0.0f, InstanceBatch.RingShape, RingStrokeSplash, progress)
  end packCombatVfx

  private def hpRatio(vitals: Vitals): Float =
    if vitals.maxHp.isPositive then vitals.hp.raw.toFloat / vitals.maxHp.raw.toFloat else 0.0f
  end hpRatio

  /** Scale factor for screen-space bars relative to a 1080p window height, never below 1. */
  private[renderergl] def barScale(viewportHeightPx: Double): Float =
    math.max(1.0, viewportHeightPx / ReferenceWindowHeightPx).toFloat
  end barScale

  /** Distance in pixels from a bar's center line to the outer edge of its border at `viewportHeightPx`. */
  private[renderergl] def barOuterHalfHeightPx(viewportHeightPx: Double): Float =
    (BarHalfHeightPx + BarBorderPx) * barScale(viewportHeightPx)
  end barOuterHalfHeightPx

  /** Horizontal bar in screen pixels; `row` 0 is at the anchor, later rows go below it. */
  private def packBar(
    overlay: InstanceBatch,
    anchor: ScreenPoint,
    row: Int,
    widthTiles: Float,
    ratio: Float,
    color: Rgb,
    scale: Float,
  ): Unit =
    val clamped: Float = Math.clamp(ratio, 0.0f, 1.0f)
    val halfHeight: Float = BarHalfHeightPx * scale
    val border: Float = BarBorderPx * scale
    val cx: Float = anchor.x.toFloat
    val cy: Float = anchor.y.toFloat + row * BarSpacingPx * scale
    val hw: Float = widthTiles * anchor.pixelsPerTile.toFloat * 0.5f
    overlay.push(
      cx,
      cy,
      hw + border,
      halfHeight + border,
      0.05f,
      0.06f,
      0.08f,
      0.88f,
      0.0f,
      InstanceBatch.SolidRectShape,
      0.0f,
      0.0f,
    )
    if clamped > 0.0f then
      overlay.push(
        cx - hw * (1.0f - clamped),
        cy,
        hw * clamped,
        halfHeight,
        color.r,
        color.g,
        color.b,
        0.96f,
        0.0f,
        InstanceBatch.SolidRectShape,
        0.0f,
        0.0f,
      )
  end packBar

end BattlefieldPacker
