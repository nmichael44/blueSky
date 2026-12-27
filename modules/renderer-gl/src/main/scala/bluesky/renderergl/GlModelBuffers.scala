package bluesky.renderergl

import org.lwjgl.opengl.GL46C.*

/** One shared vertex and index buffer for a set of models, drawn with one instanced call per model. */
final class GlModelBuffers private (
  vao: Int,
  vertexBuffer: Int,
  indexBuffer: Int,
  slices: Vector[GlModelBuffers.MeshSlice],
):
  import GlModelBuffers.*

  /** Attaches this frame's instance buffer; must run before drawing. */
  def attachInstances(instanceVbo: Int): Unit =
    glVertexArrayVertexBuffer(vao, InstanceBinding, instanceVbo, 0L, InstanceBatch.BytesPerInstance)
  end attachInstances

  /** Draws all instances; uniform `shapeLoc` receives each model's yaw pivot and height. */
  def drawAll(program: Int, shapeLoc: Int, batchFor: Int => InstanceBatch, baseInstanceOf: Int => Int): Unit =
    glEnable(GL_DEPTH_TEST)
    glDepthFunc(GL_LESS)
    glDisable(GL_BLEND)
    glUseProgram(program)
    glBindVertexArray(vao)
    slices.indices.foreach: model =>
      val count: Int = batchFor(model).count
      if count > 0 then
        val slice: MeshSlice = slices(model)
        glProgramUniform3f(program, shapeLoc, slice.yawPivotX, slice.yawPivotY, slice.height)
        glDrawElementsInstancedBaseVertexBaseInstance(
          GL_TRIANGLES,
          slice.indexCount,
          GL_UNSIGNED_INT,
          slice.firstIndex.toLong * IndexBytes,
          count,
          slice.baseVertex,
          baseInstanceOf(model),
        )
    glBindVertexArray(0)
    glDisable(GL_DEPTH_TEST)
  end drawAll

  def dispose(): Unit =
    glDeleteVertexArrays(vao)
    glDeleteBuffers(vertexBuffer)
    glDeleteBuffers(indexBuffer)
  end dispose

end GlModelBuffers

object GlModelBuffers:
  private inline val VertexBinding = 0
  private inline val InstanceBinding = 1
  private inline val FirstInstanceAttrib = 4
  private inline val InstanceVec4s = 4
  private inline val FloatBytes = 4
  private inline val IndexBytes = 4

  /** Float count of each vertex attribute, by location: position, normal, color + tint mask, material + yaw weight. */
  private val VertexAttribSizes: Vector[Int] = Vector(3, 3, 4, 4)

  /** Where one model sits in the shared buffers, plus its shape constants. */
  private final case class MeshSlice(
    baseVertex: Int,
    firstIndex: Int,
    indexCount: Int,
    yawPivotX: Float,
    yawPivotY: Float,
    height: Float,
  )

  def create(meshes: Vector[ModelMesh]): GlModelBuffers =
    val baseVertices: Vector[Int] = meshes.scanLeft(0)(_ + _.vertexCount)
    val firstIndices: Vector[Int] = meshes.scanLeft(0)(_ + _.indices.length)
    val slices: Vector[MeshSlice] = meshes.zipWithIndex.map: (mesh, i) =>
      MeshSlice(
        baseVertices(i),
        firstIndices(i),
        mesh.indices.length,
        mesh.yawPivotX,
        mesh.yawPivotY,
        mesh.height,
      )

    val vertexBuffer: Int = glCreateBuffers()
    glNamedBufferStorage(vertexBuffer, Array.concat(meshes.map(_.vertices)*), 0)
    val indexBuffer: Int = glCreateBuffers()
    glNamedBufferStorage(indexBuffer, Array.concat(meshes.map(_.indices)*), 0)

    val vao: Int = glCreateVertexArrays()
    glVertexArrayElementBuffer(vao, indexBuffer)
    glVertexArrayVertexBuffer(vao, VertexBinding, vertexBuffer, 0L, ModelMesh.BytesPerVertex)
    VertexAttribSizes.indices.foreach: attrib =>
      val offset: Int = VertexAttribSizes.take(attrib).sum * FloatBytes
      defineAttrib(vao, attrib, VertexBinding, VertexAttribSizes(attrib), offset)
    glVertexArrayBindingDivisor(vao, InstanceBinding, 1)
    (0 until InstanceVec4s).foreach: i =>
      defineAttrib(vao, FirstInstanceAttrib + i, InstanceBinding, 4, i * 4 * FloatBytes)
    new GlModelBuffers(vao, vertexBuffer, indexBuffer, slices)
  end create

  private def defineAttrib(vao: Int, attrib: Int, binding: Int, size: Int, offsetBytes: Int): Unit =
    glEnableVertexArrayAttrib(vao, attrib)
    glVertexArrayAttribFormat(vao, attrib, size, GL_FLOAT, false, offsetBytes)
    glVertexArrayAttribBinding(vao, attrib, binding)
  end defineAttrib

end GlModelBuffers
