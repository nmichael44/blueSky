package bluesky.renderergl

import java.io.PrintStream
import org.lwjgl.opengl.GL46C.*
import org.lwjgl.opengl.GLDebugMessageCallback
import org.lwjgl.system.MemoryUtil.NULL
import scala.annotation.switch

/** OpenGL 4.3+ debug output (`KHR_debug`): the driver reports errors, misuse, and performance warnings to a callback.
  *
  * Installed only with `--gl-debug`, which also requests a debug context (drivers emit far more detail there).
  * Output is synchronous, so the callback runs inside the offending GL call and the printed stack trace points straight
  * at the Scala line that caused it. Notification-severity chatter (e.g. "buffer will use video memory") is dropped.
  */
object GlDebug:

  /** Enables synchronous debug output and installs a printing callback; free the result after the context is gone. */
  def install(out: PrintStream): GLDebugMessageCallback =
    val callback: GLDebugMessageCallback = GLDebugMessageCallback.create:
      (source: Int, msgType: Int, id: Int, severity: Int, length: Int, message: Long, _: Long) =>
        if severity != GL_DEBUG_SEVERITY_NOTIFICATION then
          val text: String = GLDebugMessageCallback.getMessage(length, message)
          out.println(
            s"[GL ${severityName(severity)}] ${typeName(msgType)} from ${sourceName(source)} (id $id): $text",
          )
          if msgType == GL_DEBUG_TYPE_ERROR || severity == GL_DEBUG_SEVERITY_HIGH then
            Exception("OpenGL debug message origin").printStackTrace(out)
    glEnable(GL_DEBUG_OUTPUT)
    glEnable(GL_DEBUG_OUTPUT_SYNCHRONOUS)
    glDebugMessageCallback(callback, NULL)
    callback
  end install

  def severityName(severity: Int): String =
    (severity: @switch) match
      case GL_DEBUG_SEVERITY_HIGH         => "HIGH"
      case GL_DEBUG_SEVERITY_MEDIUM       => "MEDIUM"
      case GL_DEBUG_SEVERITY_LOW          => "LOW"
      case GL_DEBUG_SEVERITY_NOTIFICATION => "NOTE"
      case other                          => s"0x${other.toHexString}"
  end severityName

  def typeName(msgType: Int): String =
    (msgType: @switch) match
      case GL_DEBUG_TYPE_ERROR               => "Error"
      case GL_DEBUG_TYPE_DEPRECATED_BEHAVIOR => "Deprecated behavior"
      case GL_DEBUG_TYPE_UNDEFINED_BEHAVIOR  => "Undefined behavior"
      case GL_DEBUG_TYPE_PORTABILITY         => "Portability"
      case GL_DEBUG_TYPE_PERFORMANCE         => "Performance"
      case GL_DEBUG_TYPE_MARKER              => "Marker"
      case GL_DEBUG_TYPE_PUSH_GROUP          => "Push group"
      case GL_DEBUG_TYPE_POP_GROUP           => "Pop group"
      case GL_DEBUG_TYPE_OTHER               => "Other"
      case other                             => s"0x${other.toHexString}"
  end typeName

  def sourceName(source: Int): String =
    (source: @switch) match
      case GL_DEBUG_SOURCE_API             => "API"
      case GL_DEBUG_SOURCE_WINDOW_SYSTEM   => "window system"
      case GL_DEBUG_SOURCE_SHADER_COMPILER => "shader compiler"
      case GL_DEBUG_SOURCE_THIRD_PARTY     => "third party"
      case GL_DEBUG_SOURCE_APPLICATION     => "application"
      case GL_DEBUG_SOURCE_OTHER           => "other"
      case other                           => s"0x${other.toHexString}"
  end sourceName

end GlDebug
