package bluesky.renderergl

import munit.FunSuite

/** Headless tests for the pure region arithmetic of `InstanceRingBuffer` (the GL calls need a live context). */
final class InstanceRingBufferSuite extends FunSuite:

  test("frames rotate through RegionCount regions in order"):
    val regions: Vector[Int] = Vector.tabulate(7)(i => InstanceRingBuffer.regionIndex(i.toLong))
    assertEquals(regions, Vector(0, 1, 2, 0, 1, 2, 0))

  test("region base instances are disjoint, back-to-back slices of the buffer"):
    val regionInstances: Int = 100
    assertEquals(InstanceRingBuffer.regionBaseInstance(0L, regionInstances), 0)
    assertEquals(InstanceRingBuffer.regionBaseInstance(1L, regionInstances), 100)
    assertEquals(InstanceRingBuffer.regionBaseInstance(2L, regionInstances), 200)
    assertEquals(InstanceRingBuffer.regionBaseInstance(3L, regionInstances), 0)

  test("growth at least doubles and always fits the frame"):
    assertEquals(InstanceRingBuffer.grownRegionInstances(10, 11), 20)
    assertEquals(InstanceRingBuffer.grownRegionInstances(10, 1001), 1001)

end InstanceRingBufferSuite
