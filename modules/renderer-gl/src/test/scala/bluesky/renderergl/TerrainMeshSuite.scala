package bluesky.renderergl

import bluesky.core.scenario.{ MapTheme, Scenario, ScenarioRegistry, Skirmish80x56 }
import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.TerrainHeight
import munit.FunSuite

final class TerrainMeshSuite extends FunSuite:
  private inline val Tol = 1e-4
  private inline val Sub = TerrainHeight.Subdivisions

  private def basesOf(scenario: Scenario): Vector[(Double, Double)] =
    scenario.basePositions.valuesIterator.map(p => (p.x.toDouble, p.y.toDouble)).toVector
  end basesOf

  /** First float of the vertex at tile coordinates `(x, y)`. */
  private def vertexAt(terrain: TerrainHeight, x: Double, y: Double): Int =
    ((y * Sub).toInt * terrain.gridWidth + (x * Sub).toInt) * TerrainMesh.FloatsPerVertex
  end vertexAt

  test("TerrainMesh produces unit normals, material weights and distances to cliffs and ramps"):
    val map: StaticMap = StaticMap.fromBuilder(12, 8): (x, y) =>
      if x < 4 then Tile.openAt(1)
      else if x == 4 || x == 5 then
        if y >= 3 && y <= 4 then Tile.rampAt(1) else Tile.wallAt(1)
      else if x >= 8 && x <= 9 && y >= 2 && y <= 5 then Tile.Wall
      else Tile.Open

    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    val mesh: TerrainMesh = TerrainMesh.build(map, terrain, MapTheme.FrontierCanyon, Vector.empty)
    assertEquals(mesh.vertexCount, terrain.gridWidth * terrain.gridHeight)
    assert(mesh.vertices.forall(value => !value.isNaN && !value.isInfinite))
    (0 until mesh.vertexCount).foreach: v =>
      val n: Int = v * TerrainMesh.FloatsPerVertex + TerrainMesh.NormalOffset
      val (nx, ny, nz) = (mesh.vertices(n), mesh.vertices(n + 1), mesh.vertices(n + 2))
      assertEqualsDouble(math.sqrt((nx * nx + ny * ny + nz * nz).toDouble), 1.0, Tol)

    def at(x: Double, y: Double, offset: Int): Double = mesh.vertices(vertexAt(terrain, x, y) + offset).toDouble

    // Walkable high ground: straight-up normal, high-ground material, behind the cliff's edge
    assertEqualsDouble(at(2.0, 2.0, TerrainMesh.NormalOffset + 2), 1.0, Tol)
    assertEqualsDouble(at(2.0, 2.0, TerrainMesh.WeightsOffset + 1), 1.0, Tol)
    assert(at(2.0, 2.0, TerrainMesh.EdgesOffset) > 0.5)
    // Low ground lies in front of it
    assertEqualsDouble(at(7.0, 1.0, TerrainMesh.WeightsOffset), 1.0, Tol)
    assert(at(7.0, 1.0, TerrainMesh.EdgesOffset) < 0.0)
    // The ramp leans east, down toward the low ground
    assertEqualsDouble(at(5.0, 4.0, TerrainMesh.WeightsOffset + 2), 1.0, Tol)
    assert(at(5.0, 4.0, TerrainMesh.EdgesOffset + 2) > 0.3)
    assert(at(5.0, 4.0, TerrainMesh.NormalOffset) > 0.4)

  test("the armor of a main base reaches down to the foot of its walls, but not onto the ground in front"):
    val map: StaticMap = StaticMap.fromBuilder(12, 8): (x, _) =>
      if x < 4 then Tile.openAt(1) else if x < 6 then Tile.wallAt(1) else Tile.Open
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)

    def armorAt(theme: MapTheme, x: Double): Float =
      val mesh: TerrainMesh = TerrainMesh.build(map, terrain, theme, Vector((2.0, 4.0)))
      mesh.vertices(vertexAt(terrain, x, 4.0) + TerrainMesh.CoverOffset + 1)
    end armorAt

    // The wall ends where the low ground starts, at x = 6
    Vector(2.0, 4.5, 5.75, 6.0).foreach(x => assertEquals(armorAt(MapTheme.EmeraldArchipelago, x), 1.0f, s"x = $x"))
    Vector(6.25, 9.0).foreach(x => assertEquals(armorAt(MapTheme.EmeraldArchipelago, x), 0.0f, s"x = $x"))
    assertEquals(armorAt(MapTheme.FrontierCanyon, 5.0), 0.0f)

  test("chunks cover every cell of every scenario's map exactly once and stay inside their area"):
    ScenarioRegistry.All.foreach: scenario =>
      val map: StaticMap = scenario.rules.map
      val terrain: TerrainHeight = TerrainHeight.fromMap(map)
      val mesh: TerrainMesh = TerrainMesh.build(map, terrain, scenario.theme, basesOf(scenario))
      assertEquals(mesh.indices.length, (terrain.gridWidth - 1) * (terrain.gridHeight - 1) * 6)
      val ends: Vector[Int] = mesh.chunks.map(c => c.firstIndex + c.indexCount)
      assertEquals(mesh.chunks.map(_.firstIndex), 0 +: ends.init)
      assertEquals(ends.last, mesh.indices.length)
      mesh.chunks.foreach: chunk =>
        val inside: Boolean = (chunk.firstIndex until chunk.firstIndex + chunk.indexCount).forall: i =>
          val v: Int = mesh.indices(i) * TerrainMesh.FloatsPerVertex
          val (x, y) = (mesh.vertices(v), mesh.vertices(v + 1))
          x >= chunk.area.minX && x <= chunk.area.maxX && y >= chunk.area.minY && y <= chunk.area.maxY
        assert(inside, s"${scenario.id}: $chunk")

  test("flat unbuildable chokes stay level"):
    val map: StaticMap = Skirmish80x56.rules.map
    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    val mesh: TerrainMesh = TerrainMesh.build(map, terrain, Skirmish80x56.theme, basesOf(Skirmish80x56))
    assertEquals(map.tiles(map.indexOf(40, 28)).terrain, TerrainKind.Unbuildable)
    val normalZ: Float = mesh.vertices(vertexAt(terrain, 40.0, 28.0) + TerrainMesh.NormalOffset + 2)
    assertEqualsDouble(normalZ.toDouble, 1.0, Tol)

end TerrainMeshSuite
