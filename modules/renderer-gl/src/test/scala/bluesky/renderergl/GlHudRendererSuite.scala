package bluesky.renderergl

import munit.FunSuite

final class GlHudRendererSuite extends FunSuite:
  private inline val Tol = 1e-6
  private inline val PadX = 14.0
  private inline val Gap = 20.0

  // Representative Consolas Bold widths at scale 1 (1080p and below), rounded to exact integers.
  private inline val RequiredW = 379.0 // P1 + MIN: 500 + GAS: 250 + SUP: 12/40 with gaps
  private inline val FullStatusW = 337.0 // Tick: 1234  FPS: 60  Sel: 12  Fog:ON
  private inline val ShortStatusW = 150.0 // FPS: 60  Sel: 12
  private inline val NetBadgeW = 103.0 // [NET: SYNC]
  private inline val HintsW = 485.0 // A+LMB:Attack  RMB:Act  F:Fog  V:VSync  L:Lock  M:Mute  F11:Full

  test("barHeightFor clamps to HudBarHeight at 1080p and below, and scales linearly above 1080p"):
    assertEqualsDouble(GlHudRenderer.HudBarHeight, 48.0, Tol)
    assertEqualsDouble(GlHudRenderer.barHeightFor(0.0), 48.0, Tol)
    assertEqualsDouble(GlHudRenderer.barHeightFor(600.0), 48.0, Tol)
    assertEqualsDouble(GlHudRenderer.barHeightFor(820.0), 48.0, Tol)
    assertEqualsDouble(GlHudRenderer.barHeightFor(1080.0), 48.0, Tol)
    assertEqualsDouble(GlHudRenderer.barHeightFor(1440.0), 64.0, Tol)
    assertEqualsDouble(GlHudRenderer.barHeightFor(2160.0), 96.0, Tol)

    assertEqualsDouble(GlHudRenderer.topBarScaleFor(820.0), 1.0, Tol)
    assertEqualsDouble(GlHudRenderer.topBarScaleFor(1080.0), 1.0, Tol)
    assertEqualsDouble(GlHudRenderer.topBarScaleFor(1440.0), 4.0 / 3.0, Tol)
    assertEqualsDouble(GlHudRenderer.topBarScaleFor(2160.0), 2.0, Tol)

  test("planTopBarLayout shows all segments at 1080p and drops hints at 1280x820 with a network badge"):
    val full1080: TopBarLayout = GlHudRenderer.planTopBarLayout(
      viewportWidth = 1920.0,
      horizontalPadding = PadX,
      segmentGap = Gap,
      requiredWidth = RequiredW,
      fullStatusWidth = FullStatusW,
      shortStatusWidth = ShortStatusW,
      networkBadgeWidth = NetBadgeW,
      hintsWidth = HintsW,
    )
    assertEquals(full1080, TopBarLayout(TopBarStatusMode.Full, showNetworkBadge = true, showHints = true))

    val layout1280: TopBarLayout = GlHudRenderer.planTopBarLayout(
      viewportWidth = 1280.0,
      horizontalPadding = PadX,
      segmentGap = Gap,
      requiredWidth = RequiredW,
      fullStatusWidth = FullStatusW,
      shortStatusWidth = ShortStatusW,
      networkBadgeWidth = NetBadgeW,
      hintsWidth = HintsW,
    )
    assertEquals(layout1280, TopBarLayout(TopBarStatusMode.Full, showNetworkBadge = true, showHints = false))

  test("planTopBarLayout drops hints first, then shortens status, then hides status and badge in narrow windows"):
    // Exact fit for all segments: 2 * 14 + 379 + 20 + 337 + 20 + 103 + 20 + 485 = 1392
    val exactAll: Double = PadX * 2.0 + RequiredW + Gap + FullStatusW + Gap + NetBadgeW + Gap + HintsW
    assertEquals(
      GlHudRenderer.planTopBarLayout(exactAll, PadX, Gap, RequiredW, FullStatusW, ShortStatusW, NetBadgeW, HintsW),
      TopBarLayout(TopBarStatusMode.Full, showNetworkBadge = true, showHints = true),
    )
    assertEquals(
      GlHudRenderer.planTopBarLayout(
        exactAll - 1.0,
        PadX,
        Gap,
        RequiredW,
        FullStatusW,
        ShortStatusW,
        NetBadgeW,
        HintsW,
      ),
      TopBarLayout(TopBarStatusMode.Full, showNetworkBadge = true, showHints = false),
    )

    // Narrower than full status + net (887), wider than short status + net (700)
    assertEquals(
      GlHudRenderer.planTopBarLayout(800.0, PadX, Gap, RequiredW, FullStatusW, ShortStatusW, NetBadgeW, HintsW),
      TopBarLayout(TopBarStatusMode.Short, showNetworkBadge = true, showHints = false),
    )

    // Narrower than short status + net (700), wider than required + net (530)
    assertEquals(
      GlHudRenderer.planTopBarLayout(560.0, PadX, Gap, RequiredW, FullStatusW, ShortStatusW, NetBadgeW, HintsW),
      TopBarLayout(TopBarStatusMode.Hidden, showNetworkBadge = true, showHints = false),
    )

    // Ultra-narrow: drops optional status and badge while keeping resources
    assertEquals(
      GlHudRenderer.planTopBarLayout(420.0, PadX, Gap, RequiredW, FullStatusW, ShortStatusW, NetBadgeW, HintsW),
      TopBarLayout(TopBarStatusMode.Hidden, showNetworkBadge = false, showHints = false),
    )

  test("planTopBarLayout omits absent network badge and hints without reserving space for them"):
    // Without net badge: 2 * 14 + 379 + 20 + 337 + 20 + 485 = 1269 <= 1280
    val singlePlayer1280: TopBarLayout = GlHudRenderer.planTopBarLayout(
      viewportWidth = 1280.0,
      horizontalPadding = PadX,
      segmentGap = Gap,
      requiredWidth = RequiredW,
      fullStatusWidth = FullStatusW,
      shortStatusWidth = ShortStatusW,
      networkBadgeWidth = 0.0,
      hintsWidth = HintsW,
    )
    assertEquals(singlePlayer1280, TopBarLayout(TopBarStatusMode.Full, showNetworkBadge = false, showHints = true))

    val noHints: TopBarLayout = GlHudRenderer.planTopBarLayout(
      viewportWidth = 1920.0,
      horizontalPadding = PadX,
      segmentGap = Gap,
      requiredWidth = RequiredW,
      fullStatusWidth = FullStatusW,
      shortStatusWidth = ShortStatusW,
      networkBadgeWidth = 0.0,
      hintsWidth = 0.0,
    )
    assertEquals(noHints, TopBarLayout(TopBarStatusMode.Full, showNetworkBadge = false, showHints = false))

end GlHudRendererSuite
