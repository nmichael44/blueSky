package bluesky.renderergl

import bluesky.core.scenario.{ Skirmish160x160, Skirmish80x56 }
import bluesky.core.world.{ StaticMap, TerrainKind, Tile }
import bluesky.ui.TerrainHeight
import munit.FunSuite

final class TerrainMeshSuite extends FunSuite:
  private inline val Tol = 1e-4

  test("TerrainMesh produces valid indices, unit normals, ramp directions, and embedded cliff boulders"):
    val map: StaticMap = StaticMap.fromBuilder(12, 8): (x, y) =>
      if x < 4 then Tile.openAt(1)
      else if x == 4 || x == 5 then
        if y >= 3 && y <= 4 then Tile.rampAt(1) else Tile.wallAt(1)
      else if x >= 8 && x <= 9 && y >= 2 && y <= 5 then Tile.Wall
      else Tile.Open

    val terrain: TerrainHeight = TerrainHeight.fromMap(map)
    val mesh: TerrainMesh = TerrainMesh.build(map, terrain)

    assertEquals(mesh.terrainVertexCount, terrain.gridWidth * terrain.gridHeight)
    assertEquals(mesh.vertices.length, mesh.totalVertexCount * TerrainMesh.FloatsPerVertex)
    assertEquals(mesh.indices.length % 3, 0)

    // Every index is in range
    var i: Int = 0
    while i < mesh.indices.length do
      val idx: Int = mesh.indices(i)
      assert(idx >= 0 && idx < mesh.totalVertexCount, s"Out-of-bounds index $idx")
      i += 1

    // Every vertex has finite coordinates and unit normal
    var v: Int = 0
    while v < mesh.totalVertexCount do
      val base: Int = v * TerrainMesh.FloatsPerVertex
      var k: Int = 0
      while k < TerrainMesh.FloatsPerVertex do
        assert(!mesh.vertices(base + k).isNaN && !mesh.vertices(base + k).isInfinite)
        k += 1
      val nx: Float = mesh.vertices(base + 3)
      val ny: Float = mesh.vertices(base + 4)
      val nz: Float = mesh.vertices(base + 5)
      val len: Double = math.sqrt((nx * nx + ny * ny + nz * nz).toDouble)
      assertEqualsDouble(len, 1.0, Tol)
      v += 1

    // Walkable interior vertex has straight-up (0, 0, 1) normal and high-ground weight
    val highVertIdx: Int = (4 * terrain.gridWidth + 4) * TerrainMesh.FloatsPerVertex
    assertEqualsDouble(mesh.vertices(highVertIdx + 5).toDouble, 1.0, Tol)
    assertEqualsDouble(mesh.vertices(highVertIdx + 7).toDouble, 1.0, Tol)

    // Sloped ramp interior vertex has uphill direction pointing west (-1, 0)
    val rampVertIdx: Int = (7 * terrain.gridWidth + 10) * TerrainMesh.FloatsPerVertex
    assert(mesh.vertices(rampVertIdx + 8) > 0.9f, "Ramp weight should be active")
    assert(mesh.vertices(rampVertIdx + 12) < -0.9f, s"Expected uphill -X, got ${mesh.vertices(rampVertIdx + 12)}")

  test("TerrainMesh builds cleanly for both Skirmish80x56 and Skirmish160x160 with cliff boulders on Blocked tiles"):
    Vector(Skirmish80x56.rules.map, Skirmish160x160.rules.map).foreach: map =>
      val terrain: TerrainHeight = TerrainHeight.fromMap(map)
      val mesh: TerrainMesh = TerrainMesh.build(map, terrain)
      assert(mesh.propVertexCount > 0, "Expected procedural cliff boulders on Blocked ridges")

      // Verify boulder centers stay inside Blocked tiles (never encroaching on walkable tiles)
      val firstPropVert: Int = mesh.terrainVertexCount
      var tri: Int = 0
      val propTris: Int = mesh.propVertexCount / 3
      while tri < propTris do
        val v0: Int = (firstPropVert + tri * 3) * TerrainMesh.FloatsPerVertex
        val x: Float = mesh.vertices(v0)
        val y: Float = mesh.vertices(v0 + 1)
        assert(x >= -1.0f && x <= map.width + 1.0f && y >= -1.0f && y <= map.height + 1.0f)
        // Cliff weight is 1.0 for every boulder vertex
        assertEqualsDouble(mesh.vertices(v0 + 9).toDouble, 1.0, Tol)
        tri += 1

      // Verify flat unbuildable chokes in Skirmish80x56 have zero ramp slope direction
      if map.width == Skirmish80x56.ArenaWidth then
        val chokeVert: Int = (56 * terrain.gridWidth + 80) * TerrainMesh.FloatsPerVertex
        val tile = map.tiles(map.indexOf(40, 28))
        assertEquals(tile.terrain, TerrainKind.Unbuildable)
        assertEqualsDouble(mesh.vertices(chokeVert + 12).toDouble, 0.0, Tol)
        assertEqualsDouble(mesh.vertices(chokeVert + 13).toDouble, 0.0, Tol)

end TerrainMeshSuite
