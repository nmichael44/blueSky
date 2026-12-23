package bluesky.renderergl

import java.nio.{ ByteBuffer, ByteOrder, FloatBuffer }
import org.lwjgl.opengl.GL46C.*

/** Triple-buffered, persistently mapped streaming instance buffer with explicit GPU fences (OpenGL 4.6 Core).
  *
  * Why: the CPU only queues draw calls, and the GPU executes them one to three frames later. Overwriting memory that
  * a queued draw has not read yet is a data race; the driver can no longer protect us because the buffer is mapped
  * permanently, so fences are mandatory here, not an optimization.
  *
  * How: one immutable buffer (`glNamedBufferStorage`) is split into `RegionCount` equal regions, one per frame in
  * flight, and mapped exactly once with `GL_MAP_PERSISTENT_BIT | GL_MAP_COHERENT_BIT`:
  * {{{
  *   [ region 0 | region 1 | region 2 ]   frame N writes region N % 3
  * }}}
  *   1. `uploadFrame` waits on the fence of this frame's region (normally already signalled, so free) and copies all
  *      of the frame's batches back-to-back straight from their `Array[Float]`s into the mapped memory. There is no
  *      map/unmap per frame and no staging copy; with a coherent mapping the writes are visible to later GL commands.
  *   2. Draws pass each batch's first instance index (`baseInstanceOf`) to `glDrawElementsInstancedBaseInstance`, so
  *      the vertex attribute setup never changes.
  *   3. `endFrame` inserts a fence after the last draw that reads the region and advances to the next region.
  *
  * Immutable storage cannot be resized, so growing creates a new, larger buffer. Deleting the old one is safe even
  * while queued draws still read it: GL defers the actual release until the GPU is done. `vbo` therefore changes on
  * growth, and callers re-attach it each frame. The mapped memory is typically write-combined: it is only ever written
  * sequentially, never read back. `stallCount` counts frames where the CPU actually waited for the GPU.
  */
final class InstanceRingBuffer private (
  private var buffer: Int,
  private var mapped: FloatBuffer,
  private var regionInstances: Int,
):
  import InstanceRingBuffer.*

  private val fences: Array[Long] = new Array[Long](RegionCount)
  private val baseInstances: Array[Int] = new Array[Int](MaxBatchesPerFrame)
  private var frameIndex: Long = 0L
  private var stalls: Long = 0L

  /** Current GL buffer name; changes when the ring grows. */
  def vbo: Int = buffer

  /** Number of frames where the CPU had to block on the GPU before writing its region. */
  def stallCount: Long = stalls

  /** Current capacity of one region (one frame's worth of instances). */
  def regionCapacityInstances: Int = regionInstances

  /** First instance index of batch `batchIndex` from the last `uploadFrame` call (the draw's `baseinstance`). */
  def baseInstanceOf(batchIndex: Int): Int = baseInstances(batchIndex)

  /** Waits for this frame's region, then copies `batches` back-to-back into the persistently mapped memory. */
  def uploadFrame(batches: Array[InstanceBatch]): Unit =
    require(batches.length <= MaxBatchesPerFrame, s"At most $MaxBatchesPerFrame batches per frame")

    var neededInstances: Int = 0
    var i: Int = 0
    while i < batches.length do
      neededInstances += batches(i).count
      i += 1
    if neededInstances > regionInstances then grow(neededInstances)

    waitForRegion(regionIndex(frameIndex))

    var cursor: Int = regionBaseInstance(frameIndex, regionInstances)
    mapped.position(cursor * InstanceBatch.FloatsPerInstance)
    i = 0
    while i < batches.length do
      baseInstances(i) = cursor
      batches(i).appendTo(mapped)
      cursor += batches(i).count
      i += 1
  end uploadFrame

  /** Fences this frame's region after the last draw that reads it, then advances to the next region. */
  def endFrame(): Unit =
    fences(regionIndex(frameIndex)) = glFenceSync(GL_SYNC_GPU_COMMANDS_COMPLETE, 0)
    frameIndex += 1L
  end endFrame

  def dispose(): Unit =
    deleteAllFences()
    releaseBuffer()
  end dispose

  private def waitForRegion(region: Int): Unit =
    val fence: Long = fences(region)
    if fence != 0L then
      // Cheap poll first: with 3 regions the GPU has almost always finished this region already.
      var status: Int = glClientWaitSync(fence, 0, 0L)
      if status == GL_TIMEOUT_EXPIRED then
        stalls += 1L
        // The flush bit makes sure the fence has actually been submitted to the GPU; without it we could wait forever.
        status = glClientWaitSync(fence, GL_SYNC_FLUSH_COMMANDS_BIT, FenceWaitSliceNanos)
        while status == GL_TIMEOUT_EXPIRED do status = glClientWaitSync(fence, 0, FenceWaitSliceNanos)
      glDeleteSync(fence)
      fences(region) = 0L
      if status == GL_WAIT_FAILED then
        throw IllegalStateException(s"glClientWaitSync failed (GL error ${glGetError()})")
  end waitForRegion

  private def grow(neededInstances: Int): Unit =
    // The old buffer's fences guard memory we will never write again; GL keeps that storage alive for queued draws.
    deleteAllFences()
    releaseBuffer()
    regionInstances = grownRegionInstances(regionInstances, neededInstances)
    val (newBuffer, newMapped) = allocate(regionInstances)
    buffer = newBuffer
    mapped = newMapped
  end grow

  private def releaseBuffer(): Unit =
    glUnmapNamedBuffer(buffer)
    glDeleteBuffers(buffer)
  end releaseBuffer

  private def deleteAllFences(): Unit =
    var i: Int = 0
    while i < RegionCount do
      if fences(i) != 0L then
        glDeleteSync(fences(i))
        fences(i) = 0L
      i += 1
  end deleteAllFences

end InstanceRingBuffer

object InstanceRingBuffer:
  /** Frames in flight: the CPU may run this many frames ahead of the GPU before reusing a region. */
  inline val RegionCount = 3
  inline val MaxBatchesPerFrame = 16
  private inline val FenceWaitSliceNanos = 100_000_000L
  private val PersistentFlags: Int = GL_MAP_WRITE_BIT | GL_MAP_PERSISTENT_BIT | GL_MAP_COHERENT_BIT

  /** Allocates and persistently maps the ring with room for `initialInstancesPerFrame` instances per region. */
  def create(initialInstancesPerFrame: Int): InstanceRingBuffer =
    val (buffer, mapped) = allocate(initialInstancesPerFrame)
    new InstanceRingBuffer(buffer, mapped, initialInstancesPerFrame)
  end create

  /** Creates immutable storage for `RegionCount` regions and maps all of it once, for the buffer's whole lifetime. */
  private def allocate(regionInstances: Int): (Int, FloatBuffer) =
    val totalBytes: Long = regionInstances.toLong * RegionCount * InstanceBatch.BytesPerInstance
    val buffer: Int = glCreateBuffers()
    glNamedBufferStorage(buffer, totalBytes, PersistentFlags)
    val bytes: ByteBuffer | Null = glMapNamedBufferRange(buffer, 0L, totalBytes, PersistentFlags)
    if bytes eq null then
      glDeleteBuffers(buffer)
      throw IllegalStateException(s"glMapNamedBufferRange failed (GL error ${glGetError()})")
    (buffer, bytes.order(ByteOrder.nativeOrder()).nn.asFloatBuffer().nn)
  end allocate

  /** Region written by frame `frameIndex`. */
  def regionIndex(frameIndex: Long): Int = (frameIndex % RegionCount).toInt

  /** First instance index of the region written by frame `frameIndex`. */
  def regionBaseInstance(frameIndex: Long, regionInstances: Int): Int = regionIndex(frameIndex) * regionInstances

  /** New region size when a frame needs `neededInstances`: at least double the current size. */
  def grownRegionInstances(currentInstances: Int, neededInstances: Int): Int =
    math.max(neededInstances, currentInstances * 2)
  end grownRegionInstances

end InstanceRingBuffer
