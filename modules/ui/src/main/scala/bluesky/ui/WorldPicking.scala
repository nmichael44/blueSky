package bluesky.ui

import bluesky.core.math.Fixed
import bluesky.core.model.{ EntityId, GameState, PlayerId }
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
    val (wx, wy) = camera.screenToWorld(sx, sy)
    val hit: Option[EntityId] =
      state.entities.iterator
        .collect:
          case (id, base) if base.owner == player =>
            val dx: Double = base.transform.position.x.toDouble - wx
            val dy: Double = base.transform.position.y.toDouble - wy
            val distSq: Double = dx * dx + dy * dy
            val pickR: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
            (id, distSq, pickR * pickR)
        .filter((_, distSq, rSq) => distSq <= rSq)
        .minByOption((_, distSq, _) => distSq)
        .map((id, _, _) => EntityId(id))
    hit.toSet
  end selectSingleAt

  /** Selects all friendly entities whose world centers lie inside the screen drag box `(x0, y0)..(x1, y1)`. */
  def selectInBox(
    x0: Double,
    y0: Double,
    x1: Double,
    y1: Double,
    camera: Camera,
    state: GameState,
    player: PlayerId,
  ): Set[EntityId] =
    val (wx0, wy0) = camera.screenToWorld(math.min(x0, x1), math.min(y0, y1))
    val (wx1, wy1) = camera.screenToWorld(math.max(x0, x1), math.max(y0, y1))
    state.entities.iterator
      .collect:
        case (id, base)
            if base.owner == player &&
              base.transform.position.x.toDouble >= wx0 &&
              base.transform.position.x.toDouble <= wx1 &&
              base.transform.position.y.toDouble >= wy0 &&
              base.transform.position.y.toDouble <= wy1 =>
          EntityId(id)
      .toSet
  end selectInBox

  /** Returns the closest enemy entity under world coordinate `(wx, wy)`, if within its padded radius. */
  def findEnemyAt(wx: Double, wy: Double, state: GameState, player: PlayerId): Option[EntityId] =
    state.entities.iterator
      .collect:
        case (id, base) if !base.owner.isNeutral && base.owner != player =>
          val dx: Double = base.transform.position.x.toDouble - wx
          val dy: Double = base.transform.position.y.toDouble - wy
          val pickR: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
          (id, dx * dx + dy * dy, pickR * pickR)
      .filter((_, distSq, rSq) => distSq <= rSq)
      .minByOption((_, distSq, _) => distSq)
      .map((id, _, _) => EntityId(id))
  end findEnemyAt

  /** Returns the closest resource node under world coordinate `(wx, wy)`, if within its padded radius. */
  def findResourceAt(wx: Double, wy: Double, state: GameState): Option[EntityId] =
    state.resources.keysIterator
      .flatMap(id => state.entities.get(id).map(id -> _))
      .collect:
        case (id, base) =>
          val dx: Double = base.transform.position.x.toDouble - wx
          val dy: Double = base.transform.position.y.toDouble - wy
          val pickR: Double = base.transform.radius.toDouble + ClickSelectPaddingTiles
          (id, dx * dx + dy * dy, pickR * pickR)
      .filter((_, distSq, rSq) => distSq <= rSq)
      .minByOption((_, distSq, _) => distSq)
      .map((id, _, _) => EntityId(id))
  end findResourceAt

  /** Converts a continuous world coordinate `Double` to 48.16 `Fixed`. */
  def doubleToFixed(value: Double): Fixed =
    Fixed.fromRaw(math.round(value * FixedScaleDouble))
  end doubleToFixed

  /** Formats a compact top-bar network status badge string for any renderer HUD. */
  def formatNetBadge(status: NetworkStatus): String =
    (status.tag: @switch) match
      case NetworkStatus.TagConnecting => "[NET: CONNECTING]"
      case NetworkStatus.TagInLobby    => "[NET: LOBBY]"
      case NetworkStatus.TagRunning    => "[NET: SYNC]"
      case NetworkStatus.TagWaitingForTurn =>
        val waitTick: Long = status.asInstanceOf[NetworkStatus.WaitingForTurn].tick.value
        s"[NET: WAIT T$waitTick]"
      case NetworkStatus.TagDesynced     => "[NET: DESYNC!]"
      case NetworkStatus.TagDisconnected => "[NET: DISCONNECTED]"
      case other                         => throw IllegalStateException(s"Unhandled NetworkStatus tag: $other")
  end formatNetBadge

end WorldPicking
