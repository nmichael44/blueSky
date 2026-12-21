package bluesky.renderergl

import munit.FunSuite

final class EdgeScrollSuite extends FunSuite:
  private inline val Tol = 1e-6
  private inline val Width = 1280.0
  private inline val Height = 820.0

  test("direction returns zero inside viewport interior or when cursor is outside window"):
    assertEquals(EdgeScroll.direction(640.0, 410.0, Width, Height, cursorInsideWindow = true), (0.0, 0.0))
    assertEquals(EdgeScroll.direction(2.0, 2.0, Width, Height, cursorInsideWindow = false), (0.0, 0.0))

  test("direction returns cardinal and normalized diagonal vectors along viewport margins"):
    assertEquals(EdgeScroll.direction(5.0, 400.0, Width, Height, cursorInsideWindow = true), (-1.0, 0.0))
    assertEquals(EdgeScroll.direction(Width - 5.0, 400.0, Width, Height, cursorInsideWindow = true), (1.0, 0.0))
    assertEquals(EdgeScroll.direction(600.0, 4.0, Width, Height, cursorInsideWindow = true), (0.0, -1.0))
    assertEquals(EdgeScroll.direction(600.0, Height - 4.0, Width, Height, cursorInsideWindow = true), (0.0, 1.0))

    val (dx, dy) = EdgeScroll.direction(2.0, Height - 2.0, Width, Height, cursorInsideWindow = true)
    assertEqualsDouble(dx, -1.0 / math.sqrt(2.0), Tol)
    assertEqualsDouble(dy, 1.0 / math.sqrt(2.0), Tol)
    assertEqualsDouble(math.hypot(dx, dy), 1.0, Tol)

  test("deltaTiles scales direction by pan speed and frame delta time"):
    val (dx, dy) = EdgeScroll.deltaTiles(
      cursorX = Width - 1.0,
      cursorY = 400.0,
      viewportWidth = Width,
      viewportHeight = Height,
      cursorInsideWindow = true,
      dtSec = 0.05,
      panTilesPerSec = 30.0,
    )
    assertEqualsDouble(dx, 1.5, Tol)
    assertEqualsDouble(dy, 0.0, Tol)

end EdgeScrollSuite
