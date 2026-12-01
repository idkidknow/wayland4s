package fs2wl.internal

import fs2wl.Message
import fs2wl.ProtocolInterface

import java.lang.foreign.*
import java.lang.invoke.MethodHandle
import scala.util.Using

private[internal] object Platform extends PlatformAPI {
  opaque type Proxy <: AnyRef = MemorySegment
  opaque type ClientDisplay <: Proxy = MemorySegment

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
    wayland_client_core_h.wl_display_connect$address(),
    wayland_client_core_h.wl_display_connect$descriptor(),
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

  opaque type Pointer[A] <: AnyRef = MemorySegment
  type Argument = wl_argument
  opaque type Allocator <: AnyRef = Arena

  def withMemory[A](use: Allocator => A): A =
    Using.resource(Arena.ofConfined())(use)

  extension (arena: Allocator) {
    def allocateArguments(count: Int): Arguments =
      wl_argument.allocateArray(count, arena)
    def utf8(value: String | Null): CString | Null =
      if (value == null) null else arena.allocateFrom(value)
  }

  extension (args: Arguments) {
    def setInt(index: Int, value: Int): Unit =
      wl_argument.i(wl_argument.asSlice(args, index), value)
    def setString(index: Int, value: CString | Null): Unit =
      wl_argument.s(wl_argument.asSlice(args, index), cPointer(value))
    def setObject(index: Int, value: Proxy | Null): Unit =
      wl_argument.o(wl_argument.asSlice(args, index), cPointer(value))
    def setFd(index: Int, value: Int): Unit =
      wl_argument.h(wl_argument.asSlice(args, index), value)
  }

  private def cPointer(p: MemorySegment | Null): MemorySegment =
    if (p == null) MemorySegment.NULL else p

  private def nullable(p: MemorySegment): MemorySegment | Null =
    if (p.address() == 0) null else p

  private lazy val wl_display_flush_handle = capturing(
    wayland_client_core_h.wl_display_flush$address(),
    wayland_client_core_h.wl_display_flush$descriptor(),
  )
  def wl_display_flush(display: ClientDisplay): Either[Int, Int] = {
    val result = wl_display_flush_handle.invokeExact(Errno.buffer, display): Int
    if (result < 0) Left(Errno.value) else Right(result)
  }

  def wl_proxy_get_id(proxy: Proxy): Int =
    wayland_client_core_h.wl_proxy_get_id(proxy)
  def wl_proxy_get_version(proxy: Proxy): Int =
    wayland_client_core_h.wl_proxy_get_version(proxy)
  def wl_proxy_destroy(proxy: Proxy): Unit =
    wayland_client_core_h.wl_proxy_destroy(proxy)

  private lazy val wl_proxy_marshal_array_flags_handle = capturing(
    wayland_client_core_h.wl_proxy_marshal_array_flags$address(),
    wayland_client_core_h.wl_proxy_marshal_array_flags$descriptor(),
  )
  def wl_proxy_marshal_array_flags(
      proxy: Proxy,
      opcode: Int,
      interface: Interface | Null,
      version: Int,
      flags: Int,
      args: Arguments | Null,
  ): Either[Int, Proxy | Null] = {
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
    errno == libc.errno_h.EAGAIN() || errno == libc.errno_h.EWOULDBLOCK()
}
