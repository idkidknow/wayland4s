package fs2wl.internal

import java.lang.foreign.*
import scala.util.Using

private[internal] object Platform extends PlatformAPI {
  opaque type Proxy <: AnyRef = MemorySegment
  opaque type ClientDisplay <: Proxy = MemorySegment

  private lazy val wl_display_connect_handle = Linker
    .nativeLinker()
    .downcallHandle(
      wayland_client_core_h.wl_display_connect$address(),
      wayland_client_core_h.wl_display_connect$descriptor(),
      Linker.Option.captureCallState("errno"),
    )

  private def wl_display_connect_invoke(
      name: MemorySegment
  ): Either[Int, ClientDisplay] = {
    val display =
      wl_display_connect_handle.invokeExact(Errno.buffer, name): MemorySegment
    if (display.address() == 0) Left(Errno.value) else Right(display)
  }

  def wl_display_connect(
      name: String | Null
  ): Either[Int, ClientDisplay] = {
    if (name == null) wl_display_connect_invoke(MemorySegment.NULL)
    else {
      Using(Arena.ofConfined()) { arena =>
        wl_display_connect_invoke(arena.allocateFrom(name))
      }.get
    }
  }

  def wl_display_disconnect(display: ClientDisplay): Unit =
    wayland_client_core_h.wl_display_disconnect(display)

  def wl_proxy_get_id(proxy: Proxy): Int =
    wayland_client_core_h.wl_proxy_get_id(proxy)
  def wl_proxy_get_version(proxy: Proxy): Int =
    wayland_client_core_h.wl_proxy_get_version(proxy)
  def wl_proxy_destroy(proxy: Proxy): Unit =
    wayland_client_core_h.wl_proxy_destroy(proxy)
}
