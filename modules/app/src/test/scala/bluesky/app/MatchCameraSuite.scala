package bluesky.app

import bluesky.core.model.{ EntityBase, GameState, PlayerId, UnitKinds }
import bluesky.core.scenario.{ Scenario, ScenarioRegistry }
import bluesky.core.world.StaticMap
import bluesky.ui.{ Camera, ScreenPoint, TerrainHeight }
import munit.FunSuite

final class MatchCameraSuite extends FunSuite:
  private inline val Tolerance = 1e-9
  private inline val ZoomOutFactor = 0.5
  private val players: Vector[PlayerId] = Vector(PlayerId(1), PlayerId(2))

  test("every scenario starts both players at the largest clamped distance with their Command Base below the HUD"):
    for
      scenario <- ScenarioRegistry.All
      playerId <- players
    do
      val cam: Camera = MatchCamera.forPlayer(scenario, playerId)
      val map: StaticMap = scenario.rules.map
      val terrain: TerrainHeight = TerrainHeight.fromMap(map)

      // Independently derive the largest distance that fits the map from observable camera spans at MaxDistance.
      val probe: Camera = Camera(0.0, 0.0, Camera.MaxDistance, cam.viewport)
      val groundWidthAtMax: Double = probe.viewport.width / probe.pixelsPerTile
      val footprintAtMax: Vector[(Double, Double)] = probe.groundFootprint
      val groundHeightAtMax: Double = footprintAtMax(2)._2 - footprintAtMax(0)._2
      val fitScale: Double = math.min(
        1.0,
        math.min(map.width.toDouble / groundWidthAtMax, map.height.toDouble / groundHeightAtMax),
      )
      val maxAllowedDistance: Double = math.max(Camera.MinDistance, Camera.MaxDistance * fitScale)
      assertEqualsDouble(cam.distance, maxAllowedDistance, Tolerance)

      val zoomedOut: Camera = cam
        .zoomAt(ZoomOutFactor, cam.viewport.width * 0.5, cam.viewport.height * 0.5)
        .clampedToMap(map.width, map.height, terrain.maxHeight)
      assertEqualsDouble(zoomedOut.distance, cam.distance, Tolerance)

      val state: GameState = scenario.buildInitialState(Scenario.DefaultSeed)
      val baseOpt: Option[EntityBase] = state.entities.valuesIterator.find: entity =>
        entity.owner == playerId && entity.spec.kind == UnitKinds.CommandBase
      val base: EntityBase = baseOpt.getOrElse(
        fail(s"No Command Base for player ${playerId.value} in scenario '${scenario.id}'"),
      )
      val halfFootprint: Double = base.spec.footprintTiles.toDouble * 0.5
      val bx: Double = base.transform.position.x.toDouble
      val by: Double = base.transform.position.y.toDouble
      val corners: Vector[(Double, Double)] = Vector(
        (bx - halfFootprint, by - halfFootprint),
        (bx + halfFootprint, by - halfFootprint),
        (bx + halfFootprint, by + halfFootprint),
        (bx - halfFootprint, by + halfFootprint),
      )
      corners.foreach: (cx, cy) =>
        val groundZ: Double = terrain.heightAt(cx, cy)
        val projected: ScreenPoint = cam.project(cx, cy, groundZ)
        val label: String = s"${scenario.id} P${playerId.value} corner ($cx, $cy, z=$groundZ)"
        assert(projected.x >= 0.0 && projected.x <= cam.viewport.width, s"$label x=${projected.x} out of view")
        assert(
          projected.y >= cam.viewport.topInsetPx && projected.y <= cam.viewport.height,
          s"$label y=${projected.y} not below HUD (${cam.viewport.topInsetPx}..${cam.viewport.height})",
        )

end MatchCameraSuite
