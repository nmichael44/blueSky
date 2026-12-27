package bluesky.renderergl

import bluesky.core.scenario.{ EmeraldAtoll, FrostpeakFjord, ObsidianCaldera, Scenario, Skirmish160x160, Skirmish80x56 }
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

    // Sloped ramp interior vertex has active ramp weight and tilted surface normal pointing east (+X)
    val rampVertIdx: Int = (7 * terrain.gridWidth + 10) * TerrainMesh.FloatsPerVertex
    assert(mesh.vertices(rampVertIdx + 8) > 0.9f, "Ramp weight should be active")
    assert(mesh.vertices(rampVertIdx + 3) > 0.4f, s"Expected downhill +X normal, got ${mesh.vertices(rampVertIdx + 3)}")

  test("TerrainMesh builds cleanly for all 5 scenarios with every 3D prop strictly on solid Blocked tiles"):
    val scenarios: Vector[Scenario] =
      Vector(Skirmish80x56, Skirmish160x160, EmeraldAtoll, ObsidianCaldera, FrostpeakFjord)
    scenarios.foreach: scenario =>
      val map: StaticMap = scenario.rules.map
      val terrain: TerrainHeight = TerrainHeight.fromMap(map)
      val basePos: Vector[(Double, Double)] =
        scenario.basePositions.valuesIterator.map(p => (p.x.toDouble, p.y.toDouble)).toVector
      val mesh: TerrainMesh = TerrainMesh.build(map, terrain, scenario.theme, basePos, scenario.landmarks)
      assert(mesh.propVertexCount > 0, s"Expected 3D props on ${scenario.id}")

      // No terrain vertex may ever match the shader's prop predicate (wCliff > 0.99 && metaZ >= 0.9)
      var tv: Int = 0
      while tv < mesh.terrainVertexCount do
        val off: Int = tv * TerrainMesh.FloatsPerVertex
        val wCliff: Float = mesh.vertices(off + 9)
        val metaZ: Float = mesh.vertices(off + 12)
        assert(
          !(wCliff > 0.99f && metaZ >= 0.9f),
          s"${scenario.id}: terrain vertex $tv matches prop check (wCliff=$wCliff, metaZ=$metaZ)",
        )
        tv += 1

      // Verify every boulder, tree, spire, and landmark vertex lies strictly inside a solid non-water Blocked tile
      var pv: Int = mesh.terrainVertexCount
      while pv < mesh.totalVertexCount do
        val off: Int = pv * TerrainMesh.FloatsPerVertex
        val x: Float = mesh.vertices(off)
        val y: Float = mesh.vertices(off + 1)
        val tx: Int = math.floor(x.toDouble).toInt
        val ty: Int = math.floor(y.toDouble).toInt
        assert(map.inBounds(tx, ty), s"${scenario.id}: prop vertex ($x, $y) outside map bounds")
        val tile: Tile = map.tiles(map.indexOf(tx, ty))
        assertEquals(
          tile.terrain,
          TerrainKind.Blocked,
          s"${scenario.id}: prop vertex ($x, $y) encroaches on non-Blocked tile ($tx, $ty)",
        )
        assert(!tile.isWater, s"${scenario.id}: prop vertex ($x, $y) sits on Water tile ($tx, $ty)")
        assertEqualsDouble(mesh.vertices(off + 9).toDouble, 1.0, Tol)
        pv += 1

      // Verify flat unbuildable chokes in Skirmish80x56 have straight-up normals
      if map.width == Skirmish80x56.ArenaWidth then
        val chokeVert: Int = (56 * terrain.gridWidth + 80) * TerrainMesh.FloatsPerVertex
        val tile = map.tiles(map.indexOf(40, 28))
        assertEquals(tile.terrain, TerrainKind.Unbuildable)
        assertEqualsDouble(mesh.vertices(chokeVert + 5).toDouble, 1.0, Tol)

end TerrainMeshSuite
