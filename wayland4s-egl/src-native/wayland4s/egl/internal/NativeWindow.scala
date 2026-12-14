package wayland4s.egl.internal

import scala.scalanative.unsafe.*

private[egl] final class NativeWindow(surface: Long, width: Int, height: Int) {
  private val ptr =
    WaylandEgl.wl_egl_window_create(surface.toPtr[Byte], width, height)

  def address: Long = if (ptr == null) 0L else ptr.toLong

  def resize(width: Int, height: Int, dx: Int, dy: Int): Unit =
    WaylandEgl.wl_egl_window_resize(ptr, width, height, dx, dy)

  def attachedSize: (Int, Int) = {
    val w = stackalloc[CInt]()
    val h = stackalloc[CInt]()
    WaylandEgl.wl_egl_window_get_attached_size(ptr, w, h)
    (!w, !h)
  }

  def destroy(): Unit = WaylandEgl.wl_egl_window_destroy(ptr)
}

@link("wayland-egl")
@extern
private object WaylandEgl {
  def wl_egl_window_create(
      surface: Ptr[Byte],
      width: CInt,
      height: CInt,
  ): Ptr[Byte] = extern
  def wl_egl_window_resize(
      window: Ptr[Byte],
      width: CInt,
      height: CInt,
      dx: CInt,
      dy: CInt,
  ): Unit = extern
  def wl_egl_window_get_attached_size(
      window: Ptr[Byte],
      width: Ptr[CInt],
      height: Ptr[CInt],
  ): Unit = extern
  def wl_egl_window_destroy(window: Ptr[Byte]): Unit = extern
}
