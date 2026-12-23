package bluesky.renderergl

import bluesky.core.model.ResourceKind
import bluesky.ui.SpriteKind
import munit.FunSuite

final class ModelLoadingSuite extends FunSuite:
  private inline val Tolerance = 1e-3
  private val meshes: Vector[ModelMesh] = ModelLibrary.loadAll()

  test("every model loads with valid indices, stands on the ground and has a sensible size"):
    assertEquals(meshes.size, ModelLibrary.Count)
    meshes.zipWithIndex.foreach: (mesh, i) =>
      assert(mesh.indices.nonEmpty && mesh.indices.length % 3 == 0, s"model $i")
      assert(mesh.indices.forall(index => index >= 0 && index < mesh.vertexCount), s"model $i")
      assert(mesh.height > 0.2f && mesh.height < 4.0f, s"model $i is ${mesh.height} tiles high")

  test("team material, forward axis and turning parts survive the import"):
    val tank: ModelMesh = meshes(ModelLibrary.ArtilleryTank)
    def column(offset: Int): Vector[Float] =
      Vector.tabulate(tank.vertexCount)(v => tank.vertices(v * ModelMesh.FloatsPerVertex + offset))
    assert(column(9).contains(1.0f), "has team-colored faces")
    assert(column(9).contains(0.0f), "has ordinary faces")
    assert(column(13).contains(1.0f), "turret turns")
    assert(column(13).contains(0.0f), "hull does not")
    assertEqualsDouble(tank.yawPivotX.toDouble, -0.06, Tolerance)
    // The gun points along +x, well past the hull's rear
    assert(column(0).max > 1.2f)
    assert(column(0).min > -0.9f)

  test("models are not mirrored: the radar stays on the command base's right side"):
    // Blender has it at (0.46, -0.52) with +y to the left; in the game +y is to the right
    val base: ModelMesh = meshes(ModelLibrary.CommandBase)
    assertEqualsDouble(base.yawPivotX.toDouble, 0.46, Tolerance)
    assertEqualsDouble(base.yawPivotY.toDouble, 0.52, Tolerance)

  test("every sprite kind and resource maps to a model"):
    val kinds: Vector[Int] = SpriteKind.DefaultCatalog.valuesIterator.map(ModelLibrary.modelFor).toVector
    assertEquals(kinds.distinct.size, SpriteKind.DefaultCatalog.size)
    val minerals: Set[Int] = (0 until 6).map(ModelLibrary.modelForResource(ResourceKind.Minerals, _)).toSet
    assertEquals(minerals.size, ModelLibrary.MineralVariants)
    assertEquals(ModelLibrary.modelForResource(ResourceKind.Gas, 3), ModelLibrary.GasGeyser)

  test("Json parses nested values, escapes and numbers, and rejects malformed input"):
    val json: Json = Json.parse("""{"a": [1, -2.5e1, true, null], "b": {"c": "x\n\u0041"}}""")
    assertEqualsDouble(json("a").asVector(1).asDouble, -25.0, Tolerance)
    assertEquals(json("b")("c").asString, "x\nA")
    intercept[IllegalStateException](Json.parse("[1, 2"))
    intercept[IllegalStateException](Json.parse("{} extra"))

  test("SunLight covers the footprint and everything standing on it"):
    val corners: Vector[(Double, Double)] = Vector((10.0, 10.0), (50.0, 10.0), (44.0, 32.0), (16.0, 32.0))
    val m: Array[Float] = SunLight.viewProjection(corners)
    for
      (x, y) <- corners
      z <- Vector(0.0, 3.0)
      row <- 0 until 3
    do
      val clip: Double = m(row) * x + m(4 + row) * y + m(8 + row) * z + m(12 + row)
      assert(math.abs(clip) <= 1.0, s"($x, $y, $z) row $row is at $clip")

end ModelLoadingSuite
