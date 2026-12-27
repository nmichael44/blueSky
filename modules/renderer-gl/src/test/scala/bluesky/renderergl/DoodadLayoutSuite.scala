package bluesky.renderergl

import bluesky.core.scenario.{ LandmarkKind, Scenario, ScenarioRegistry }
import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.TerrainHeight
import munit.FunSuite

final class DoodadLayoutSuite extends FunSuite:
  private inline val ClutterMaxHeight = 0.62

  private val meshes: Vector[ModelMesh] = DoodadLibrary.loadAll()

  private def layoutOf(scenario: Scenario): Vector[Doodad] =
    val map: StaticMap = scenario.rules.map
    val bases: Vector[(Double, Double)] =
      scenario.basePositions.valuesIterator.map(p => (p.x.toDouble, p.y.toDouble)).toVector
    DoodadLayout.build(map, TerrainHeight.fromMap(map), scenario.theme, bases, scenario.landmarks)
  end layoutOf

  test("every decoration model loads with valid indices and fits below the shadow caster limit"):
    assertEquals(meshes.size, DoodadLibrary.Count)
    meshes.zipWithIndex.foreach: (mesh, i) =>
      assert(mesh.indices.nonEmpty && mesh.indices.length % 3 == 0, s"model $i")
      assert(mesh.indices.forall(index => index >= 0 && index < mesh.vertexCount), s"model $i")
      assert(mesh.height > 0.05f && mesh.height < 3.4f, s"model $i is ${mesh.height} tiles high")

  test("solid decoration stands only on blocked land, and walkable ground only gets low clutter"):
    ScenarioRegistry.All.foreach: scenario =>
      val map: StaticMap = scenario.rules.map
      val layout: Vector[Doodad] = layoutOf(scenario)
      assert(layout.nonEmpty, scenario.id)
      layout.foreach: d =>
        val tile: Tile = map.tileAt(math.floor(d.x).toInt, math.floor(d.y).toInt).getOrElse(fail(s"$d is off the map"))
        assert(!tile.isWater, s"${scenario.id}: $d stands in water")
        assertNotEquals(tile.terrain, TerrainKind.Unbuildable, s"${scenario.id}: $d stands on a ramp")
        if tile.isWalkable then
          assert(DoodadLibrary.isGroundClutter(d.model), s"${scenario.id}: $d looks like an obstacle")
          val height: Float = meshes(d.model).height * d.scale
          assert(height < ClutterMaxHeight, s"${scenario.id}: $d is $height tiles high")

  test("the layout is repeatable and contains every landmark"):
    ScenarioRegistry.All.foreach: scenario =>
      val layout: Vector[Doodad] = layoutOf(scenario)
      assertEquals(layoutOf(scenario), layout)
      LandmarkKind.values.foreach: kind =>
        val expected: Int = scenario.landmarks.count(_.kind == kind)
        assertEquals(layout.count(_.model == DoodadLibrary.modelFor(kind)), expected, s"${scenario.id}: $kind")

end DoodadLayoutSuite
