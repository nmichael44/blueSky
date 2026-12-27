package bluesky.core.scenario

import bluesky.core.model.TileCoord

/** Visual biome theme carried by a `Scenario` for render-only terrain, liquid, vegetation, and minimap styling. */
enum MapTheme(val tag: Int) derives CanEqual:
  case FrontierCanyon extends MapTheme(MapTheme.FrontierCanyonTag)
  case EmeraldArchipelago extends MapTheme(MapTheme.EmeraldArchipelagoTag)
  case VolcanicCaldera extends MapTheme(MapTheme.VolcanicCalderaTag)
  case AlpineFjord extends MapTheme(MapTheme.AlpineFjordTag)
end MapTheme

object MapTheme:
  inline val FrontierCanyonTag = 0
  inline val EmeraldArchipelagoTag = 1
  inline val VolcanicCalderaTag = 2
  inline val AlpineFjordTag = 3
end MapTheme

/** Render-only architectural/geological landmark placed on non-playable `Blocked` tiles for visual character. */
enum LandmarkKind(val tag: Int) derives CanEqual:
  case OutpostDome extends LandmarkKind(LandmarkKind.OutpostDomeTag)
  case Monolith extends LandmarkKind(LandmarkKind.MonolithTag)
  case WatchBeacon extends LandmarkKind(LandmarkKind.WatchBeaconTag)
end LandmarkKind

object LandmarkKind:
  inline val OutpostDomeTag = 0
  inline val MonolithTag = 1
  inline val WatchBeaconTag = 2
end LandmarkKind

final case class MapLandmark(tile: TileCoord, kind: LandmarkKind)
