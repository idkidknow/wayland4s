package wayland4s.egl.internal

import java.lang.foreign.Arena
import java.lang.foreign.MemorySegment
import java.lang.foreign.ValueLayout.JAVA_INT
import scala.util.Using

private[egl] final class NativeWindow(surface: Long, width: Int, height: Int) {
  private val ptr =
    c.wl_egl_window_create(MemorySegment.ofAddress(surface), width, height)

  def address: Long = ptr.address()

  def resize(width: Int, height: Int, dx: Int, dy: Int): Unit =
    c.wl_egl_window_resize(ptr, width, height, dx, dy)

  def attachedSize: (Int, Int) = Using.resource(Arena.ofConfined()) { arena =>
    val w = arena.allocate(JAVA_INT)
    val h = arena.allocate(JAVA_INT)
    c.wl_egl_window_get_attached_size(ptr, w, h)
    (w.get(JAVA_INT, 0L), h.get(JAVA_INT, 0L))
  }

  def destroy(): Unit = c.wl_egl_window_destroy(ptr)
}
