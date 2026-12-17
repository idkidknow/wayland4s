package wayland4s.egl

import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlSurface
import wayland4s.egl.internal.NativeWindow

/** Finish using the window with EGL before closing it. */
final class EglWindow private (surfaceAddress: Long, width: Int, height: Int)
    extends AutoCloseable {
  private val window = new NativeWindow(surfaceAddress, width, height)
  if (window.address == 0L)
    throw new RuntimeException("wl_egl_window_create failed")

  private var open = true

  private def checkOpen(): Unit =
    if (!open) throw new IllegalStateException("EGL window has been closed")

  /** Borrow the native `wl_egl_window *` until close.
   *
   *  @throws java.lang.IllegalStateException
   *    if the window is closed.
   */
  def unsafeAddress: Long = synchronized {
    checkOpen()
    window.address
  }

  /** For `wl_surface` version 5 or later, prefer `wl_surface.offset`. When
   *  using it, leave `dx` and `dy` at zero.
   *
   *  @throws IllegalArgumentException
   *    if either dimension is non-positive.
   *  @throws java.lang.IllegalStateException
   *    if the window is closed.
   */
  def resize(width: Int, height: Int, dx: Int = 0, dy: Int = 0): Unit =
    synchronized {
      checkOpen()
      EglWindow.checkDimensions(width, height)
      window.resize(width, height, dx, dy)
    }

  /** Dimensions of the attached buffer.
   *
   *  @throws java.lang.IllegalStateException
   *    if the window is closed.
   */
  def attachedSize: (width: Int, height: Int) = synchronized {
    checkOpen()
    window.attachedSize
  }

  override def close(): Unit = synchronized {
    if (open) {
      open = false
      window.destroy()
    }
  }
}

object EglWindow {

  private def checkDimensions(width: Int, height: Int): Unit =
    require(width > 0 && height > 0, "EGL window dimensions must be positive")

  /** Supply positive dimensions. Keep the surface and its connection alive
   *  until the window closes.
   */
  def create(surface: Proxy[WlSurface], width: Int, height: Int): EglWindow =
    unsafeCreate(surface.unsafeAddress, width, height)

  /** Supply positive dimensions and a `wl_surface *` from the same libwayland.
   *  Keep the surface and display alive until the window closes.
   */
  def unsafeCreate(surfaceAddress: Long, width: Int, height: Int): EglWindow = {
    require(surfaceAddress != 0L, "null wl_surface")
    checkDimensions(width, height)
    new EglWindow(surfaceAddress, width, height)
  }
}
