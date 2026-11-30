package fs2wl.internal

import fs2wl.Message
import fs2wl.ProtocolInterface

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

  opaque type Interface <: AnyRef = MemorySegment

  def buildInterface(interface: ProtocolInterface): Interface = {
    val arena = Arena.ofAuto()

    def types(targets: Vector[Option[ProtocolInterface]]): MemorySegment = {
      if (targets.isEmpty) return MemorySegment.NULL
      val array = arena.allocate(ValueLayout.ADDRESS, targets.size)
      for ((target, i) <- targets.zipWithIndex)
        array.setAtIndex(
          ValueLayout.ADDRESS,
          i,
          target.fold(MemorySegment.NULL)(_.native),
        )
      array
    }

    def messages(ms: Vector[Message]): MemorySegment = {
      if (ms.isEmpty) return MemorySegment.NULL
      val array = wl_message.allocateArray(ms.size, arena)
      for ((m, i) <- ms.zipWithIndex) {
        val entry = wl_message.asSlice(array, i)
        val (signature, targets) = m.wireSignature
        wl_message.name(entry, arena.allocateFrom(m.name))
        wl_message.signature(entry, arena.allocateFrom(signature))
        wl_message.types(entry, types(targets))
      }
      array
    }

    val ptr = wl_interface.allocate(arena)
    wl_interface.name(ptr, arena.allocateFrom(interface.name))
    wl_interface.version(ptr, interface.version)
    wl_interface.method_count(ptr, interface.requests.size)
    wl_interface.methods(ptr, messages(interface.requests))
    wl_interface.event_count(ptr, interface.events.size)
    wl_interface.events(ptr, messages(interface.events))
    ptr
  }

  def wl_proxy_get_id(proxy: Proxy): Int =
    wayland_client_core_h.wl_proxy_get_id(proxy)
  def wl_proxy_get_version(proxy: Proxy): Int =
    wayland_client_core_h.wl_proxy_get_version(proxy)
  def wl_proxy_destroy(proxy: Proxy): Unit =
    wayland_client_core_h.wl_proxy_destroy(proxy)
}
