package bluesky.renderergl

import java.nio.{ ByteBuffer, ByteOrder, FloatBuffer }
import org.lwjgl.opengl.GL33C.*

/** Triple-buffered streaming instance VBO with explicit GPU fences (OpenGL 3.3 Core).
  *
  * Why: the CPU only queues draw calls, and the GPU executes them one to three frames later. Overwriting a buffer that
  * a queued draw has not read yet forces the driver to either stall the CPU or make a hidden copy (implicit sync).
  *
  * How: one GL buffer is split into `RegionCount` equal regions, one per frame in flight:
  * {{{
  *   [ region 0 | region 1 | region 2 ]   frame N writes region N % 3
  * }}}
  *   1. `uploadFrame` waits on the fence of this frame's region (normally already signalled, so free), maps exactly
  *      that range with `GL_MAP_UNSYNCHRONIZED_BIT` (the driver performs no synchronization: we guarantee safety with
  *      fences) and copies all of the frame's batches back-to-back from their `Array[Float]`s, with no staging buffer.
  *   2. Draws read the region at per-batch byte offsets (`offsetOf`).
  *   3. `endFrame` inserts a fence after the last draw that reads the region and advances to the next region.
  *
  * Growing re-allocates with `glBufferData`, which orphans the old storage: in-flight draws keep reading the old memory
  * and the driver frees it when they finish, so growth needs no wait either. `stallCount` counts frames where the CPU
  * actually had to wait for the GPU; it should stay at 0 when VSync limits the frame rate.
  */
final class InstanceRingBuffer private (val vbo: Int, initialRegionBytes: Long):
  import InstanceRingBuffer.*

  private val fences: Array[Long] = new Array[Long](RegionCount)
  private val offsets: Array[Long] = new Array[Long](MaxBatchesPerFrame)
  private var regionBytes: Long = initialRegionBytes
  private var frameIndex: Long = 0L
  private var stalls: Long = 0L

  /** Number of frames where the CPU had to block on the GPU before writing its region. */
  def stallCount: Long = stalls

  /** Current byte capacity of one region (one frame's worth of instances). */
  def regionCapacityBytes: Long = regionBytes

  /** Byte offset into `vbo` where batch `batchIndex` of the last `uploadFrame` call starts. */
  def offsetOf(batchIndex: Int): Long = offsets(batchIndex)

  /** Waits for this frame's region, then copies `batches` back-to-back into it with one unsynchronized map. */
  def uploadFrame(batches: Array[InstanceBatch]): Unit =
    require(batches.length <= MaxBatchesPerFrame, s"At most $MaxBatchesPerFrame batches per frame")
    glBindBuffer(GL_ARRAY_BUFFER, vbo)

    var neededBytes: Long = 0L
    var i: Int = 0
    while i < batches.length do
      neededBytes += batches(i).count.toLong * InstanceBatch.BytesPerInstance
      i += 1
    if neededBytes > regionBytes then grow(neededBytes)

    val region: Int = regionIndex(frameIndex)
    waitForRegion(region)

    val base: Long = regionBase(frameIndex, regionBytes)
    var cursor: Long = base
    i = 0
    while i < batches.length do
      offsets(i) = cursor
      cursor += batches(i).count.toLong * InstanceBatch.BytesPerInstance
      i += 1

    if neededBytes > 0L then
      val mapped: ByteBuffer | Null = glMapBufferRange(GL_ARRAY_BUFFER, base, neededBytes, MapAccessFlags)
      if mapped eq null then throw IllegalStateException(s"glMapBufferRange failed (GL error ${glGetError()})")
      val floats: FloatBuffer = mapped.order(ByteOrder.nativeOrder()).nn.asFloatBuffer().nn
      i = 0
      while i < batches.length do
        batches(i).appendTo(floats)
        i += 1
      // `false` means the store was corrupted (e.g. a display mode switch); this frame may draw garbage once, and the
      // next frame rewrites its region from scratch, so it is safe to carry on.
      glUnmapBuffer(GL_ARRAY_BUFFER)
  end uploadFrame

  /** Fences this frame's region after the last draw that reads it, then advances to the next region. */
  def endFrame(): Unit =
    fences(regionIndex(frameIndex)) = glFenceSync(GL_SYNC_GPU_COMMANDS_COMPLETE, 0)
    frameIndex += 1L
  end endFrame

  def dispose(): Unit =
    deleteAllFences()
    glDeleteBuffers(vbo)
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

  private def grow(neededBytes: Long): Unit =
    // Orphaning: glBufferData hands us fresh storage while queued draws keep the old one alive, so the old fences no
    // longer guard anything we will write.
    deleteAllFences()
    regionBytes = grownRegionBytes(regionBytes, neededBytes)
    glBufferData(GL_ARRAY_BUFFER, regionBytes * RegionCount, GL_STREAM_DRAW)
  end grow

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
  inline val MaxBatchesPerFrame = 4
  private inline val FenceWaitSliceNanos = 100_000_000L
  private val MapAccessFlags: Int = GL_MAP_WRITE_BIT | GL_MAP_INVALIDATE_RANGE_BIT | GL_MAP_UNSYNCHRONIZED_BIT

  /** Allocates the ring with room for `initialInstancesPerFrame` instances in each region. */
  def create(initialInstancesPerFrame: Int): InstanceRingBuffer =
    val regionBytes: Long = initialInstancesPerFrame.toLong * InstanceBatch.BytesPerInstance
    val vbo: Int = glGenBuffers()
    glBindBuffer(GL_ARRAY_BUFFER, vbo)
    glBufferData(GL_ARRAY_BUFFER, regionBytes * RegionCount, GL_STREAM_DRAW)
    new InstanceRingBuffer(vbo, regionBytes)
  end create

  /** Region written by frame `frameIndex`. */
  def regionIndex(frameIndex: Long): Int = (frameIndex % RegionCount).toInt

  /** Byte offset of the region written by frame `frameIndex`. */
  def regionBase(frameIndex: Long, regionBytes: Long): Long = regionIndex(frameIndex) * regionBytes

  /** New region size when a frame needs `neededBytes`: at least double, rounded up to whole instances. */
  def grownRegionBytes(currentBytes: Long, neededBytes: Long): Long =
    val target: Long = math.max(neededBytes, currentBytes * 2L)
    val perInstance: Long = InstanceBatch.BytesPerInstance.toLong
    ((target + perInstance - 1L) / perInstance) * perInstance
  end grownRegionBytes

end InstanceRingBuffer
