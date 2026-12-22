package bluesky.renderergl

import munit.FunSuite

/** Headless tests for the pure region arithmetic of `InstanceRingBuffer` (the GL calls need a live context). */
final class InstanceRingBufferSuite extends FunSuite:

  private val instanceBytes: Long = InstanceBatch.BytesPerInstance.toLong

  test("frames rotate through RegionCount regions in order"):
    val regions: Vector[Int] = Vector.tabulate(7)(i => InstanceRingBuffer.regionIndex(i.toLong))
    assertEquals(regions, Vector(0, 1, 2, 0, 1, 2, 0))

  test("region bases are disjoint, back-to-back slices of the buffer"):
    val regionBytes: Long = 100L * instanceBytes
    assertEquals(InstanceRingBuffer.regionBase(0L, regionBytes), 0L)
    assertEquals(InstanceRingBuffer.regionBase(1L, regionBytes), regionBytes)
    assertEquals(InstanceRingBuffer.regionBase(2L, regionBytes), 2L * regionBytes)
    assertEquals(InstanceRingBuffer.regionBase(3L, regionBytes), 0L)

  test("growth at least doubles and stays a whole number of instances"):
    val current: Long = 10L * instanceBytes
    assertEquals(InstanceRingBuffer.grownRegionBytes(current, current + 1L), 2L * current)

    val huge: Long = 1000L * instanceBytes + 5L
    val grown: Long = InstanceRingBuffer.grownRegionBytes(current, huge)
    assert(grown >= huge)
    assertEquals(grown % instanceBytes, 0L)
    assertEquals(grown, 1001L * instanceBytes)

end InstanceRingBufferSuite
