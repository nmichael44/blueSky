package bluesky.ui

import bluesky.core.model.{ EntityBase, MovementLayer }
import scala.annotation.switch

/** Render-only heights in tiles, used to place models, health bars, shots and clicks. The simulation stays flat. */
object BodyHeight:
  inline val FlightAltitude = 1.3
  private inline val AirCenterOffset = 0.15
  private inline val AirTopOffset = 0.35
  private inline val GroundUnitCenter = 0.35
  private inline val WorkerTop = 0.6
  private inline val TankTop = 0.85
  private inline val MarineTop = 1.05
  private inline val ResourceCenter = 0.35
  private inline val BuildingBaseTop = 0.35
  private inline val BuildingTopPerTile = 0.4
  private inline val BuildingCenterShare = 0.35

  /** Ground reference height in world tiles under `entity` (smoothed over cliffs for air units). */
  def surfaceZ(entity: EntityBase, wx: Double, wy: Double, terrain: TerrainHeight): Double =
    if entity.spec.layer == MovementLayer.Air then terrain.airFloorAt(wx, wy)
    else terrain.heightAt(wx, wy)
  end surfaceZ

  /** Height of the entity's model origin above the ground. */
  def base(entity: EntityBase): Double =
    if entity.spec.layer == MovementLayer.Air then FlightAltitude else 0.0
  end base

  /** Height of the middle of the body: where clicks aim and shots start and land. */
  def center(entity: EntityBase): Double =
    if entity.spec.isResource then ResourceCenter
    else if entity.spec.isBuilding then buildingTop(entity) * BuildingCenterShare
    else if entity.spec.layer == MovementLayer.Air then FlightAltitude + AirCenterOffset
    else GroundUnitCenter
  end center

  /** Height just above the body, where its health bar goes. */
  def top(entity: EntityBase, kind: SpriteKind): Double =
    (kind.tag: @switch) match
      case SpriteKind.WorkerTag        => WorkerTop
      case SpriteKind.MarineTag        => MarineTop
      case SpriteKind.ScoutTag         => FlightAltitude + AirTopOffset
      case SpriteKind.ArtilleryTankTag => TankTop
      case _                           => buildingTop(entity)
  end top

  private def buildingTop(entity: EntityBase): Double =
    BuildingBaseTop + BuildingTopPerTile * entity.spec.footprintTiles
  end buildingTop

end BodyHeight
