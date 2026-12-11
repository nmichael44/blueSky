package bluesky.engine

import bluesky.core.model.GameState

/** Immutable pair of consecutive simulation states published for lock-free render interpolation. */
final case class RenderFrame(
  previous: GameState,
  current: GameState,
  tickTimeNanos: Long,
) derives CanEqual
