package bluesky.renderergl

import bluesky.core.model.Tick
import bluesky.engine.NetworkStatus
import munit.FunSuite

final class GlClientSuite extends FunSuite:
  private inline val Tol = 1e-9
  private inline val Frame10MsNanos = 10_000_000L
  private inline val Frame50MsNanos = 50_000_000L
  private inline val Frame100MsNanos = 100_000_000L
  private inline val Grace500MsNanos = 500_000_000L

  test("stepFrameTiming advances dt and smooths FPS on normal frames, clamping large dt"):
    val t0: GlClient.FrameTiming = GlClient.FrameTiming(1_000_000_000L, 60.0, wasMinimized = false)
    // 10 ms frame => instant 100 FPS; smoothed = 60 * 0.92 + 100 * 0.08 = 55.2 + 8.0 = 63.2
    val (t1, dt1) = GlClient.stepFrameTiming(t0, 1_000_000_000L + Frame10MsNanos, minimized = false)
    assertEquals(t1.lastFrameNanos, 1_010_000_000L)
    assertEquals(t1.wasMinimized, false)
    assertEqualsDouble(t1.smoothedFps, 63.2, Tol)
    assertEqualsDouble(dt1, 0.01, Tol)

    // 100 ms stall => instant 10 FPS; dtSec clamped to 0.05 s
    val (t2, dt2) = GlClient.stepFrameTiming(t1, t1.lastFrameNanos + Frame100MsNanos, minimized = false)
    assertEqualsDouble(t2.smoothedFps, 63.2 * 0.92 + 10.0 * 0.08, Tol)
    assertEqualsDouble(dt2, 0.05, Tol)

  test("stepFrameTiming freezes FPS and returns zero dt while minimized and on the restore frame"):
    val t0: GlClient.FrameTiming = GlClient.FrameTiming(1_000_000_000L, 120.0, wasMinimized = false)
    // Minimized for two 50 ms wait cycles
    val (t1, dt1) = GlClient.stepFrameTiming(t0, 1_000_000_000L + Frame50MsNanos, minimized = true)
    assertEquals(t1, GlClient.FrameTiming(1_050_000_000L, 120.0, wasMinimized = true))
    assertEqualsDouble(dt1, 0.0, Tol)

    val (t2, dt2) = GlClient.stepFrameTiming(t1, t1.lastFrameNanos + Frame50MsNanos, minimized = true)
    assertEquals(t2, GlClient.FrameTiming(1_100_000_000L, 120.0, wasMinimized = true))
    assertEqualsDouble(dt2, 0.0, Tol)

    // Restore frame 30 ms later: wait interval does not distort FPS or pan dt
    val (t3, dt3) = GlClient.stepFrameTiming(t2, t2.lastFrameNanos + 30_000_000L, minimized = false)
    assertEquals(t3, GlClient.FrameTiming(1_130_000_000L, 120.0, wasMinimized = false))
    assertEqualsDouble(dt3, 0.0, Tol)

    // Next normal frame (10 ms later => 100 FPS): resumes smoothing from 120.0 -> 120 * 0.92 + 100 * 0.08 = 118.4
    val (t4, dt4) = GlClient.stepFrameTiming(t3, t3.lastFrameNanos + Frame10MsNanos, minimized = false)
    assertEquals(t4.lastFrameNanos, 1_140_000_000L)
    assertEquals(t4.wasMinimized, false)
    assertEqualsDouble(t4.smoothedFps, 118.4, Tol)
    assertEqualsDouble(dt4, 0.01, Tol)

  test("isAudioMuted always mutes while minimized, when user-muted, or when unfocused"):
    assertEquals(GlClient.isAudioMuted(minimized = true, soundMuted = false, isFocused = true), true)
    assertEquals(GlClient.isAudioMuted(minimized = false, soundMuted = true, isFocused = true), true)
    assertEquals(GlClient.isAudioMuted(minimized = false, soundMuted = false, isFocused = false), true)
    assertEquals(GlClient.isAudioMuted(minimized = false, soundMuted = false, isFocused = true), false)

  test("updateWaitingOverlay tracks grace period across frames and resets on new tick or non-waiting status"):
    val waitingTick10: Option[NetworkStatus] = Some(NetworkStatus.WaitingForTurn(Tick(10L)))
    val (s1, show1) = GlClient.updateWaitingOverlay(waitingTick10, None, 1_000_000_000L)
    assertEquals(s1, Some((10L, 1_000_000_000L)))
    assertEquals(show1, false)

    val (s2, show2) = GlClient.updateWaitingOverlay(waitingTick10, s1, 1_000_000_000L + Grace500MsNanos - 1L)
    assertEquals(s2, s1)
    assertEquals(show2, false)

    val (s3, show3) = GlClient.updateWaitingOverlay(waitingTick10, s2, 1_000_000_000L + Grace500MsNanos)
    assertEquals(s3, s1)
    assertEquals(show3, true)

    // Advancing to tick 11 restarts the grace timer
    val waitingTick11: Option[NetworkStatus] = Some(NetworkStatus.WaitingForTurn(Tick(11L)))
    val (s4, show4) = GlClient.updateWaitingOverlay(waitingTick11, s3, 2_000_000_000L)
    assertEquals(s4, Some((11L, 2_000_000_000L)))
    assertEquals(show4, false)

    // Returning to Running clears the timer
    val (s5, show5) = GlClient.updateWaitingOverlay(Some(NetworkStatus.Running), s4, 2_100_000_000L)
    assertEquals(s5, None)
    assertEquals(show5, false)

end GlClientSuite
