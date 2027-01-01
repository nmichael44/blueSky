package bluesky.ui

import bluesky.core.math.Fixed
import bluesky.core.model.{ EntityBase, EntityId, GameState, PlayerId }
import bluesky.core.world.VisionGrid
import bluesky.engine.{ NetworkStatus, RenderFrame }
import scala.annotation.switch

/** Presentation-agnostic world entity picking, coordinate conversion, and HUD formatting helpers. */
object WorldPicking:
  inline val ClickSelectPaddingTiles = 0.25
  inline val MinUnitPickRadiusTiles = 0.75
  private inline val FixedScaleDouble = 65536.0
  private inline val FullInterpolationAlpha = 1.0

  /** Selects the closest friendly entity under screen coordinate `(sx, sy)` at its interpolated drawn position. */
  def selectSingleAt(
    sx: Double,
    sy: Double,
    camera: Camera,
    frame: RenderFrame,
    alpha: Double,
    player: PlayerId,
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Set[EntityId] =
    closest(
      frame.current.entities.iterator.filter((_, base) => base.owner == player),
      screenDistance(sx, sy, camera, frame, alpha, terrain),
    ).toSet
  end selectSingleAt

  /** Selects the closest friendly entity under screen coordinate `(sx, sy)`, if within its padded radius. */
  def selectSingleAt(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
  ): Set[EntityId] =
    selectSingleAt(sx, sy, camera, staticFrame(state), FullInterpolationAlpha, player, TerrainHeight.Flat)
  end selectSingleAt

  /** Selects friendly entities whose interpolated projected position is inside screen drag box `(x0, y0)..(x1, y1)`.
    *
    * Testing on screen matters: under perspective, a screen rectangle covers a trapezoid of ground.
    * Follows standard RTS priority: if any mobile units are inside the box, only mobile units are selected;
    * buildings are selected by a drag box only when no mobile units are enclosed.
    */
  def selectInBox(
    x0: Double,
    y0: Double,
    x1: Double,
    y1: Double,
    camera: Camera,
    frame: RenderFrame,
    alpha: Double,
    player: PlayerId,
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Set[EntityId] =
    val left: Double = math.min(x0, x1)
    val right: Double = math.max(x0, x1)
    val top: Double = math.min(y0, y1)
    val bottom: Double = math.max(y0, y1)
    val units = Set.newBuilder[EntityId]
    val buildings = Set.newBuilder[EntityId]
    var hasUnits: Boolean = false
    frame.current.entities.foreach: (id, base) =>
      if base.owner == player && !base.spec.isResource then
        val p: ScreenPoint = projectBody(id, base, camera, frame, alpha, terrain)
        if p.x >= left && p.x <= right && p.y >= top && p.y <= bottom then
          if base.spec.isBuilding then buildings += EntityId(id)
          else
            hasUnits = true
            units += EntityId(id)
    if hasUnits then units.result() else buildings.result()
  end selectInBox

  /** Selects friendly entities whose projected position is inside screen drag box `(x0, y0)..(x1, y1)`. */
  def selectInBox(
    x0: Double,
    y0: Double,
    x1: Double,
    y1: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
  ): Set[EntityId] =
    selectInBox(x0, y0, x1, y1, camera, staticFrame(state), FullInterpolationAlpha, player, TerrainHeight.Flat)
  end selectInBox

  /** Returns the closest visible enemy under screen coordinate `(sx, sy)` at its interpolated drawn position. */
  def findEnemyAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    frame: RenderFrame,
    alpha: Double,
    player: PlayerId,
    visionOpt: Option[VisionGrid],
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Option[EntityId] =
    closest(visibleEnemies(frame.current, player, visionOpt), screenDistance(sx, sy, camera, frame, alpha, terrain))
  end findEnemyAtScreen

  /** Returns the closest visible enemy under screen coordinate `(sx, sy)`, if within its padded radius. */
  def findEnemyAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Option[EntityId] =
    findEnemyAtScreen(sx, sy, camera, staticFrame(state), FullInterpolationAlpha, player, visionOpt, TerrainHeight.Flat)
  end findEnemyAtScreen

  /** Returns the closest visible enemy entity under world coordinate `(wx, wy)`, if within its padded radius. */
  def findEnemyAt(
    wx: Double,
    wy: Double,
    state: GameState,
    player: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Option[EntityId] =
    closest(visibleEnemies(state, player, visionOpt), worldDistance(wx, wy))
  end findEnemyAt

  /** Returns the closest resource node under screen coordinate `(sx, sy)`, if within its padded radius. */
  def findResourceAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Option[EntityId] =
    closest(resourceNodes(state), staticScreenDistance(sx, sy, camera, terrain))
  end findResourceAtScreen

  /** Returns the closest node under screen coordinate `(sx, sy)` that workers of `player` can harvest. Gas is picked by
    * clicking anywhere on its refinery.
    */
  def findGatherTargetAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Option[EntityId] =
    val targets: Iterator[(Int, EntityBase)] =
      state.resources.iterator
        .filter((id, _) => state.isHarvestableBy(player, EntityId(id)))
        .flatMap((id, node) => state.entityOf(node.refineryId.getOrElse(EntityId(id))).map(id -> _))
    closest(targets, staticScreenDistance(sx, sy, camera, terrain))
  end findGatherTargetAtScreen

  /** Returns the closest paused building of `player` under screen coordinate `(sx, sy)` that a worker can resume. */
  def findPausedBuildingAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
    terrain: TerrainHeight = TerrainHeight.Flat,
  ): Option[EntityId] =
    val paused: Iterator[(Int, EntityBase)] =
      state.underConstruction.keysIterator
        .filter(id => state.isPausedConstruction(player, EntityId(id)))
        .flatMap(id => state.entities.get(id).map(id -> _))
    closest(paused, staticScreenDistance(sx, sy, camera, terrain))
  end findPausedBuildingAtScreen

  private def staticFrame(state: GameState): RenderFrame =
    RenderFrame(state, state, 0L)
  end staticFrame

  private def visibleEnemies(
    state: GameState,
    player: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Iterator[(Int, EntityBase)] =
    state.entities.iterator.filter: (_, base) =>
      !base.owner.isNeutral && base.owner != player &&
        visionOpt.forall(_.isVisible(base.transform.position.x.floorInt, base.transform.position.y.floorInt))
  end visibleEnemies

  private def resourceNodes(state: GameState): Iterator[(Int, EntityBase)] =
    state.resources.keysIterator.flatMap(id => state.entities.get(id).map(id -> _))
  end resourceNodes

  private def pickRadius(base: EntityBase): Double =
    val padded: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
    if base.spec.isBuilding || base.spec.isResource then padded
    else math.max(padded, MinUnitPickRadiusTiles)
  end pickRadius

  /** The candidate nearest by `distanceTiles`, among those within their own padded radius. */
  private def closest(
    candidates: Iterator[(Int, EntityBase)],
    distanceTiles: (Int, EntityBase) => Double,
  ): Option[EntityId] =
    candidates
      .map((id, base) => (id, distanceTiles(id, base), pickRadius(base)))
      .filter((_, distance, radius) => distance <= radius)
      .minByOption((_, distance, _) => distance)
      .map((id, _, _) => EntityId(id))
  end closest

  private def worldDistance(wx: Double, wy: Double)(id: Int, base: EntityBase): Double =
    math.hypot(base.transform.position.x.toDouble - wx, base.transform.position.y.toDouble - wy)
  end worldDistance

  /** On-screen distance from the cursor to a stationary entity, in tiles at the entity's depth. */
  private def staticScreenDistance(
    sx: Double,
    sy: Double,
    camera: Camera,
    terrain: TerrainHeight,
  )(id: Int, base: EntityBase): Double =
    val wx: Double = base.transform.position.x.toDouble
    val wy: Double = base.transform.position.y.toDouble
    val wz: Double = BodyHeight.surfaceZ(base, wx, wy, terrain) + BodyHeight.center(base)
    val p: ScreenPoint = camera.project(wx, wy, wz)
    math.hypot(p.x - sx, p.y - sy) / p.pixelsPerTile
  end staticScreenDistance

  /** On-screen distance from the cursor to the entity's interpolated position, in tiles at the entity's depth. */
  private def screenDistance(
    sx: Double,
    sy: Double,
    camera: Camera,
    frame: RenderFrame,
    alpha: Double,
    terrain: TerrainHeight,
  )(id: Int, base: EntityBase): Double =
    val p: ScreenPoint = projectBody(id, base, camera, frame, alpha, terrain)
    math.hypot(p.x - sx, p.y - sy) / p.pixelsPerTile
  end screenDistance

  private def projectBody(
    id: Int,
    base: EntityBase,
    camera: Camera,
    frame: RenderFrame,
    alpha: Double,
    terrain: TerrainHeight,
  ): ScreenPoint =
    val (wx, wy) =
      if base.spec.isBuilding || base.spec.isResource then
        (base.transform.position.x.toDouble, base.transform.position.y.toDouble)
      else Interpolation.interpolatedPosition(id, base, frame, alpha)
    camera.project(wx, wy, BodyHeight.surfaceZ(base, wx, wy, terrain) + BodyHeight.center(base))
  end projectBody

  /** Converts a continuous world coordinate `Double` to 48.16 `Fixed`. */
  def doubleToFixed(value: Double): Fixed =
    Fixed.fromRaw(math.round(value * FixedScaleDouble))
  end doubleToFixed

  /** Formats a compact top-bar network status badge string for any renderer HUD. */
  def formatNetBadge(status: NetworkStatus): String =
    (status.tag: @switch) match
      case NetworkStatus.ConnectingTag     => "[NET: CONNECTING]"
      case NetworkStatus.InLobbyTag        => "[NET: LOBBY]"
      case NetworkStatus.RunningTag        => "[NET: SYNC]"
      case NetworkStatus.WaitingForTurnTag =>
        val waitTick: Long = status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
        s"[NET: WAIT T$waitTick]"
      case NetworkStatus.DesyncedTag     => "[NET: DESYNC!]"
      case NetworkStatus.DisconnectedTag => "[NET: DISCONNECTED]"
      case other                         => throw IllegalStateException(s"Unhandled NetworkStatus tag: $other")
  end formatNetBadge

end WorldPicking
