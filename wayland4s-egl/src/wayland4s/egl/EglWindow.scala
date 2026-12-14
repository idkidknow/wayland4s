package wayland4s.egl

import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlSurface
import wayland4s.egl.internal.NativeWindow

/** An owned `wl_egl_window` borrowing a Wayland surface. Finish using the
 *  window with EGL before closing it.
 */
final class EglWindow private (surfaceAddress: Long, width: Int, height: Int)
    extends AutoCloseable {
  private val window = new NativeWindow(surfaceAddress, width, height)
  if (window.address == 0L)
    throw new RuntimeException("wl_egl_window_create failed")

  private var open = true

  private def checkOpen(): Unit =
    if (!open) throw new IllegalStateException("EGL window has been closed")

  /** Borrow the native `wl_egl_window *`.
   *
   *  @throws IllegalStateException
   *    if the window has been closed.
   */
  def unsafeAddress: Long = synchronized {
    checkOpen()
    window.address
  }

  /** Resize the window with an optional buffer offset. For `wl_surface` version
   *  5 or later, prefer `wl_surface.offset`. When using that request, both `dx`
   *  and `dy` must be zero.
   *
   *  @throws IllegalArgumentException
   *    if either dimension is non-positive.
   *  @throws IllegalStateException
   *    if the window has been closed.
   */
  def resize(width: Int, height: Int, dx: Int = 0, dy: Int = 0): Unit =
    synchronized {
      checkOpen()
      EglWindow.checkDimensions(width, height)
      window.resize(width, height, dx, dy)
    }

  /** Query the dimensions of the attached buffer.
   *
   *  @throws IllegalStateException
   *    if the window has been closed.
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

  /** Borrow a live surface. Keep it and its connection alive until the window
   *  closes. Both dimensions must be positive.
   */
  def create(surface: Proxy[WlSurface], width: Int, height: Int): EglWindow =
    unsafeCreate(surface.unsafeAddress, width, height)

  /** Borrow a native `wl_surface *`. The caller must supply a valid pointer
   *  from the same libwayland and keep the surface and display alive until the
   *  window closes. Both dimensions must be positive.
   */
  def unsafeCreate(surfaceAddress: Long, width: Int, height: Int): EglWindow = {
    require(surfaceAddress != 0L, "null wl_surface")
    checkDimensions(width, height)
    new EglWindow(surfaceAddress, width, height)
  }
}
