package bluesky.renderergl

import munit.FunSuite
import org.lwjgl.opengl.GL46C.*

final class GlDebugSuite extends FunSuite:

  test("debug enums map to readable names, with hex fallback for unknown values"):
    assertEquals(GlDebug.severityName(GL_DEBUG_SEVERITY_HIGH), "HIGH")
    assertEquals(GlDebug.typeName(GL_DEBUG_TYPE_PERFORMANCE), "Performance")
    assertEquals(GlDebug.sourceName(GL_DEBUG_SOURCE_SHADER_COMPILER), "shader compiler")
    assertEquals(GlDebug.severityName(0x1234), "0x1234")

end GlDebugSuite
