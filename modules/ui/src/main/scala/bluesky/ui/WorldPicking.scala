package bluesky.ui

import bluesky.core.math.Fixed
import bluesky.core.model.{ EntityBase, EntityId, GameState, PlayerId }
import bluesky.core.world.VisionGrid
import bluesky.engine.NetworkStatus
import scala.annotation.switch

/** Presentation-agnostic world entity picking, coordinate conversion, and HUD formatting helpers. */
object WorldPicking:
  inline val ClickSelectPaddingTiles = 0.25
  private inline val FixedScaleDouble = 65536.0

  /** Selects the closest friendly entity under screen coordinate `(sx, sy)`, if within its padded radius. */
  def selectSingleAt(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
  ): Set[EntityId] =
    closest(state.entities.iterator.filter((_, base) => base.owner == player), screenDistance(sx, sy, camera)).toSet
  end selectSingleAt

  /** Selects friendly entities whose projected position is inside screen drag box `(x0, y0)..(x1, y1)`.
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
    state: GameState,
    player: PlayerId,
  ): Set[EntityId] =
    val left: Double = math.min(x0, x1)
    val right: Double = math.max(x0, x1)
    val top: Double = math.min(y0, y1)
    val bottom: Double = math.max(y0, y1)
    val units = Set.newBuilder[EntityId]
    val buildings = Set.newBuilder[EntityId]
    var hasUnits: Boolean = false
    state.entities.foreach: (id, base) =>
      if base.owner == player && !base.spec.isResource then
        val p: ScreenPoint = projectBody(base, camera)
        if p.x >= left && p.x <= right && p.y >= top && p.y <= bottom then
          if base.spec.isBuilding then buildings += EntityId(id)
          else
            hasUnits = true
            units += EntityId(id)
    if hasUnits then units.result() else buildings.result()
  end selectInBox

  /** Returns the closest visible enemy under screen coordinate `(sx, sy)`, if within its padded radius. */
  def findEnemyAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
    visionOpt: Option[VisionGrid],
  ): Option[EntityId] =
    closest(visibleEnemies(state, player, visionOpt), screenDistance(sx, sy, camera))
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
  def findResourceAtScreen(sx: Double, sy: Double, camera: Camera, state: GameState): Option[EntityId] =
    closest(resourceNodes(state), screenDistance(sx, sy, camera))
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
  ): Option[EntityId] =
    val targets: Iterator[(Int, EntityBase)] =
      state.resources.iterator
        .filter((id, _) => state.isHarvestableBy(player, EntityId(id)))
        .flatMap((id, node) => state.entityOf(node.refineryId.getOrElse(EntityId(id))).map(id -> _))
    closest(targets, screenDistance(sx, sy, camera))
  end findGatherTargetAtScreen

  /** Returns the closest paused building of `player` under screen coordinate `(sx, sy)` that a worker can resume. */
  def findPausedBuildingAtScreen(
    sx: Double,
    sy: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
  ): Option[EntityId] =
    val paused: Iterator[(Int, EntityBase)] =
      state.underConstruction.keysIterator
        .filter(id => state.isPausedConstruction(player, EntityId(id)))
        .flatMap(id => state.entities.get(id).map(id -> _))
    closest(paused, screenDistance(sx, sy, camera))
  end findPausedBuildingAtScreen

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

  /** The candidate nearest by `distanceTiles`, among those within their own padded radius. */
  private def closest(
    candidates: Iterator[(Int, EntityBase)],
    distanceTiles: EntityBase => Double,
  ): Option[EntityId] =
    candidates
      .map((id, base) => (id, distanceTiles(base), base.transform.radius.toDouble + ClickSelectPaddingTiles))
      .filter((_, distance, pickRadius) => distance <= pickRadius)
      .minByOption((_, distance, _) => distance)
      .map((id, _, _) => EntityId(id))
  end closest

  private def worldDistance(wx: Double, wy: Double)(base: EntityBase): Double =
    math.hypot(base.transform.position.x.toDouble - wx, base.transform.position.y.toDouble - wy)
  end worldDistance

  /** On-screen distance from the cursor to the entity, in tiles at the entity's depth. */
  private def screenDistance(sx: Double, sy: Double, camera: Camera)(base: EntityBase): Double =
    val p: ScreenPoint = projectBody(base, camera)
    math.hypot(p.x - sx, p.y - sy) / p.pixelsPerTile
  end screenDistance

  private def projectBody(base: EntityBase, camera: Camera): ScreenPoint =
    camera.project(base.transform.position.x.toDouble, base.transform.position.y.toDouble, BodyHeight.center(base))
  end projectBody
  /** Converts a continuous world coordinate `Double` to 48.16 `Fixed`. */
  def doubleToFixed(value: Double): Fixed =
    Fixed.fromRaw(math.round(value * FixedScaleDouble))
  end doubleToFixed

  /** Formats a compact top-bar network status badge string for any renderer HUD. */
  def formatNetBadge(status: NetworkStatus): String =
    (status.tag: @switch) match
      case NetworkStatus.ConnectingTag => "[NET: CONNECTING]"
      case NetworkStatus.InLobbyTag    => "[NET: LOBBY]"
      case NetworkStatus.RunningTag    => "[NET: SYNC]"
      case NetworkStatus.WaitingForTurnTag =>
        val waitTick: Long = status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
        s"[NET: WAIT T$waitTick]"
      case NetworkStatus.DesyncedTag     => "[NET: DESYNC!]"
      case NetworkStatus.DisconnectedTag => "[NET: DISCONNECTED]"
      case other                         => throw IllegalStateException(s"Unhandled NetworkStatus tag: $other")
  end formatNetBadge

end WorldPicking
