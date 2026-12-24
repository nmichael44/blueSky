package bluesky.ui

import munit.FunSuite

final class AnnouncerQueueSuite extends FunSuite:
  private inline val Second = 1_000_000_000L

  test("an alarm cuts off a notice, but not another alarm"):
    val queue: AnnouncerQueue = new AnnouncerQueue()
    queue.request(VoiceLine.BuildingComplete, 0L)
    assertEquals(queue.next(0L, isPlaying = false), Some(VoiceLine.BuildingComplete))
    queue.request(VoiceLine.BaseUnderAttack, 0L)
    queue.request(VoiceLine.BuildingLost, 0L)
    assertEquals(queue.next(0L, isPlaying = true), Some(VoiceLine.BaseUnderAttack))
    assertEquals(queue.next(0L, isPlaying = true), None)
    assertEquals(queue.next(Second, isPlaying = false), Some(VoiceLine.BuildingLost))

  test("the most important line goes first, and a line is not said twice"):
    val queue: AnnouncerQueue = new AnnouncerQueue()
    Vector(VoiceLine.BuildingComplete, VoiceLine.ArmyUnderAttack, VoiceLine.Victory, VoiceLine.BuildingComplete)
      .foreach(queue.request(_, 0L))
    val spoken: Vector[VoiceLine] = Vector.fill(4)(queue.next(0L, isPlaying = false)).flatten
    assertEquals(spoken, Vector(VoiceLine.Victory, VoiceLine.ArmyUnderAttack, VoiceLine.BuildingComplete))

  test("a refusal replaces the one before it, but waits for nothing else"):
    val queue: AnnouncerQueue = new AnnouncerQueue()
    queue.request(VoiceLine.NotEnoughGas, 0L)
    assertEquals(queue.next(0L, isPlaying = false), Some(VoiceLine.NotEnoughGas))
    queue.request(VoiceLine.NotEnoughGas, 0L)
    assertEquals(queue.next(0L, isPlaying = true), None)
    queue.request(VoiceLine.CannotBuildHere, 0L)
    assertEquals(queue.next(0L, isPlaying = true), Some(VoiceLine.CannotBuildHere))

    queue.request(VoiceLine.BuildingComplete, Second)
    assertEquals(queue.next(Second, isPlaying = false), Some(VoiceLine.BuildingComplete))
    queue.request(VoiceLine.NotEnoughGas, Second)
    assertEquals(queue.next(Second, isPlaying = true), None)
    assertEquals(queue.next(2L * Second, isPlaying = false), None, "The refusal came too late")

  test("notices wait their turn, and are dropped when they are old"):
    val queue: AnnouncerQueue = new AnnouncerQueue()
    queue.request(VoiceLine.BuildingComplete, 0L)
    queue.request(VoiceLine.GeyserDepleted, 0L)
    queue.request(VoiceLine.WorkersIdle, 0L)
    assertEquals(queue.next(0L, isPlaying = false), Some(VoiceLine.BuildingComplete))
    assertEquals(queue.next(Second, isPlaying = true), None)
    assertEquals(queue.next(2L * Second, isPlaying = false), Some(VoiceLine.GeyserDepleted))
    assertEquals(queue.next(20L * Second, isPlaying = false), None)

end AnnouncerQueueSuite
