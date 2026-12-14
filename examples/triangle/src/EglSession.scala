package wayland4s.examples

import cats.effect.IO
import cats.effect.Resource
import cats.effect.ResourceIO
import cps.async
import cps.await
import cps.monads.catsEffect.given
import org.lwjgl.BufferUtils
import org.lwjgl.egl.EGL10.*
import org.lwjgl.egl.EGL12.*
import org.lwjgl.egl.EGL13.*
import org.lwjgl.egl.EGL15.*
import org.lwjgl.egl.KHRPlatformWayland.EGL_PLATFORM_WAYLAND_KHR
import org.lwjgl.opengles.GLES

private final class EglSession private (display: Long, surface: Long) {
  def swapBuffers(): Unit = EglSession.check(eglSwapBuffers(display, surface))
}

private object EglSession {
  private def check(ok: Boolean): Unit =
    if (!ok) sys.error(f"EGL error 0x${eglGetError()}%04x")

  private def windowConfig(display: Long): Long = {
    val attrs = Array(
      EGL_SURFACE_TYPE,
      EGL_WINDOW_BIT,
      EGL_RENDERABLE_TYPE,
      EGL_OPENGL_ES2_BIT,
      EGL_RED_SIZE,
      8,
      EGL_GREEN_SIZE,
      8,
      EGL_BLUE_SIZE,
      8,
      EGL_NONE,
    )
    val configs = BufferUtils.createPointerBuffer(1)
    val count = Array(0)
    check(eglChooseConfig(display, attrs, configs, count))
    if (count(0) == 0) sys.error("No EGL window config for OpenGL ES 2")
    configs.get(0)
  }

  def open(displayPtr: Long, windowPtr: Long): ResourceIO[EglSession] =
    async[ResourceIO] {
      // This window owns the entire EGL display. Unbind the context before
      // eglTerminate destroys the display's context and surface together.
      val display = Resource
        .make(IO {
          val d =
            eglGetPlatformDisplay(EGL_PLATFORM_WAYLAND_KHR, displayPtr, null)
          check(d != EGL_NO_DISPLAY)
          check(eglInitialize(d, null: Array[Int], null))
          d
        })(d => IO(check(eglTerminate(d))))
        .await
      Resource.onFinalize(IO(check(eglReleaseThread()))).await

      check(eglBindAPI(EGL_OPENGL_ES_API))
      val config = windowConfig(display)
      val attrs = Array(EGL_CONTEXT_CLIENT_VERSION, 2, EGL_NONE)
      val context = eglCreateContext(display, config, EGL_NO_CONTEXT, attrs)
      check(context != EGL_NO_CONTEXT)
      val surface =
        eglCreatePlatformWindowSurface(display, config, windowPtr, null)
      check(surface != EGL_NO_SURFACE)
      check(eglMakeCurrent(display, surface, surface, context))

      val caps = IO(GLES.createCapabilities())
      Resource.make(caps)(_ => IO(GLES.setCapabilities(null))).await
      new EglSession(display, surface)
    }
}
