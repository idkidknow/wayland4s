package wayland4s.internal

import wayland4s.Message
import wayland4s.ProtocolInterface

import java.lang.foreign.*
import java.lang.invoke.MethodHandle
import scala.util.Using

private[internal] object Platform extends PlatformAPI {
  opaque type Address <: AnyRef = MemorySegment
  opaque type CString <: AnyRef = MemorySegment
  opaque type WlInterface <: AnyRef = MemorySegment
  opaque type WlMessage <: AnyRef = MemorySegment
  opaque type WlArgumentArray <: AnyRef = MemorySegment
  opaque type WlProxy <: Address = MemorySegment
  opaque type WlDisplay <: WlProxy = MemorySegment

  private def capturing(
      address: MemorySegment,
      descriptor: FunctionDescriptor,
  ): MethodHandle =
    Linker
      .nativeLinker()
      .downcallHandle(
        address,
        descriptor,
        Linker.Option.captureCallState("errno"),
      )

  private lazy val wl_display_connect_handle = capturing(
    WaylandClient.wl_display_connect$address(),
    WaylandClient.wl_display_connect$descriptor(),
  )

  def wl_display_connect(name: CString | Null): Either[Int, WlDisplay] = {
    val display =
      wl_display_connect_handle.invokeExact(
        Errno.buffer,
        cPointer(name),
      ): MemorySegment
    if (display.address() == 0) Left(Errno.value) else Right(display)
  }

  def wl_display_disconnect(display: WlDisplay): Unit =
    WaylandClient.wl_display_disconnect(display)

  def buildWlInterface(interface: ProtocolInterface): WlInterface = {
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

    def messages(ms: Vector[Message]): WlMessage = {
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

  opaque type Allocator <: AnyRef = Arena

  def withMemory[A](use: Allocator => A): A =
    Using.resource(Arena.ofConfined())(use)

  extension (arena: Allocator) {
    def allocateWlArgumentArray(count: Int): WlArgumentArray =
      wl_argument.allocateArray(count, arena)
    def utf8(value: String | Null): CString | Null =
      if (value == null) null else arena.allocateFrom(value)
  }

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit =
      wl_argument.i(wl_argument.asSlice(args, index), value)
    def setString(index: Int, value: CString | Null): Unit =
      wl_argument.s(wl_argument.asSlice(args, index), cPointer(value))
    def setObject(index: Int, value: WlProxy | Null): Unit =
      wl_argument.o(wl_argument.asSlice(args, index), cPointer(value))
    def setFd(index: Int, value: Int): Unit =
      wl_argument.h(wl_argument.asSlice(args, index), value)
  }

  private def cPointer(p: MemorySegment | Null): MemorySegment =
    if (p == null) MemorySegment.NULL else p

  private def nullable(p: MemorySegment): MemorySegment | Null =
    if (p.address() == 0) null else p

  def allocateDispatcherMarker(): (Address, () => Unit) = {
    val arena = Arena.ofShared()
    (arena.allocate(1), () => arena.close())
  }

  def fromAddress(address: Long): Address | Null =
    if (address == 0) null else MemorySegment.ofAddress(address)
  def addressOf(p: Address | Null): Long = if (p == null) 0L else p.address()

  def argumentInt(args: WlArgumentArray, i: Int): Int =
    wl_argument.i(wl_argument.asSlice(args, i))
  def argumentString(args: WlArgumentArray, i: Int): String | Null = {
    val value = wl_argument.s(wl_argument.asSlice(args, i))
    if (value.address() == 0) null else value.getString(0)
  }
  def argumentArray(args: WlArgumentArray, i: Int): Array[Byte] | Null = {
    val a = wl_argument.a(wl_argument.asSlice(args, i))
    if (a.address() == 0) null
    else {
      val size = Math.toIntExact(wl_array.size(a))
      if (size == 0) Array.emptyByteArray
      else wl_array.data(a).asSlice(0, size).toArray(ValueLayout.JAVA_BYTE)
    }
  }

  private lazy val wl_display_flush_handle = capturing(
    WaylandClient.wl_display_flush$address(),
    WaylandClient.wl_display_flush$descriptor(),
  )
  def wl_display_flush(display: WlDisplay): Either[Int, Int] =
    displayCall(wl_display_flush_handle, display)

  private def displayCall(
      handle: MethodHandle,
      display: WlDisplay,
  ): Either[Int, Int] = {
    val result = handle.invokeExact(Errno.buffer, display): Int
    if (result < 0) Left(Errno.value) else Right(result)
  }

  def wl_proxy_get_id(proxy: WlProxy): Int =
    WaylandClient.wl_proxy_get_id(proxy)
  def wl_proxy_get_version(proxy: WlProxy): Int =
    WaylandClient.wl_proxy_get_version(proxy)
  def wl_proxy_destroy(proxy: WlProxy): Unit =
    WaylandClient.wl_proxy_destroy(proxy)

  private lazy val wl_proxy_marshal_array_flags_handle = capturing(
    WaylandClient.wl_proxy_marshal_array_flags$address(),
    WaylandClient.wl_proxy_marshal_array_flags$descriptor(),
  )
  def wl_proxy_marshal_array_flags(
      proxy: WlProxy,
      opcode: Int,
      interface: WlInterface | Null,
      version: Int,
      flags: Int,
      args: WlArgumentArray | Null,
  ): Either[Int, WlProxy | Null] = {
    val result = wl_proxy_marshal_array_flags_handle.invokeExact(
      Errno.buffer,
      proxy,
      opcode,
      cPointer(interface),
      version,
      flags,
      cPointer(args),
    ): MemorySegment
    if (result.address() == 0 && interface != null) Left(Errno.value)
    else Right(nullable(result))
  }

  def isWouldBlock(errno: Int): Boolean =
    errno == WaylandClient.EAGAIN() || errno == WaylandClient.EWOULDBLOCK()

  private lazy val wl_display_dispatch_pending_handle = capturing(
    WaylandClient.wl_display_dispatch_pending$address(),
    WaylandClient.wl_display_dispatch_pending$descriptor(),
  )
  private lazy val dispatchHandle = capturing(
    WaylandClient.wl_display_dispatch$address(),
    WaylandClient.wl_display_dispatch$descriptor(),
  )
  def wl_display_dispatch(display: WlDisplay): Either[Int, Int] =
    displayCall(dispatchHandle, display)
  def wl_display_dispatch_pending(display: WlDisplay): Either[Int, Int] =
    displayCall(wl_display_dispatch_pending_handle, display)

  private lazy val dispatcherEntry = wl_dispatcher_func_t.allocate(
    (marker, target, opcode, message, args) =>
      Dispatcher.dispatch(marker, target, opcode, message, nullable(args)),
    Arena.global(),
  )

  def installDispatcher(
      proxy: WlProxy,
      marker: Address,
      userData: Address | Null,
  ): Int =
    WaylandClient.wl_proxy_add_dispatcher(
      proxy,
      dispatcherEntry,
      marker,
      cPointer(userData),
    )
  def wl_proxy_get_listener(proxy: WlProxy): Address | Null =
    nullable(WaylandClient.wl_proxy_get_listener(proxy))
  def wl_proxy_get_user_data(proxy: WlProxy): Address | Null =
    nullable(WaylandClient.wl_proxy_get_user_data(proxy))
}
