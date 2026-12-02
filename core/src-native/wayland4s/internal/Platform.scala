package wayland4s.internal

import wayland4s.Message
import wayland4s.ProtocolInterface

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string.memcpy
import scala.scalanative.posix.errno.EAGAIN
import scala.scalanative.posix.errno.EWOULDBLOCK
import scala.scalanative.posix.errno.errno
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import wayland.aliases.wl_dispatcher_func_t
import wayland.functions as wl
import wayland.structs.wl_display
import wayland.structs.wl_interface
import wayland.structs.wl_message
import wayland.unions.wl_argument

private[internal] object Platform extends PlatformAPI {
  opaque type Address <: AnyRef = Ptr[?]
  opaque type CString <: AnyRef = Ptr[CChar]
  opaque type WlInterface <: AnyRef = Ptr[wl_interface]
  opaque type WlMessage <: AnyRef = Ptr[wl_message]
  opaque type WlArgumentArray <: AnyRef = Ptr[wl_argument]
  opaque type WlProxy <: Address = Ptr[?]
  opaque type WlDisplay <: WlProxy = Ptr[wl_display]

  def wl_display_connect(name: CString | Null): Either[Int, WlDisplay] = {
    val display = wl.wl_display_connect(name)
    if (display == null) Left(errno) else Right(display)
  }

  def wl_display_disconnect(display: WlDisplay): Unit =
    wl.wl_display_disconnect(display)

  private lazy val interfaceCleaner = java.lang.ref.Cleaner.create()

  def buildWlInterface(interface: ProtocolInterface): WlInterface = {
    given zone: Zone = Zone.open()

    def types(
        targets: Vector[Option[ProtocolInterface]]
    ): Ptr[WlInterface] = {
      if (targets.isEmpty) return null
      val array = alloc[WlInterface](targets.size)
      for ((target, i) <- targets.zipWithIndex)
        array(i) = target.map(_.native).orNull
      array
    }

    def messages(ms: Vector[Message]): WlMessage = {
      if (ms.isEmpty) return null
      val array = alloc[wl_message](ms.size)
      for ((m, i) <- ms.zipWithIndex) {
        val entry = array(i)
        val (signature, targets) = m.wireSignature
        entry.name = toCString(m.name, UTF_8)
        entry.signature = toCString(signature, UTF_8)
        entry.types = types(targets)
      }
      array
    }

    var ready = false
    try {
      val ptr = wl_interface(
        toCString(interface.name, UTF_8),
        interface.version,
        interface.requests.size,
        messages(interface.requests),
        interface.events.size,
        messages(interface.events),
      )
      if (scala.scalanative.meta.LinktimeInfo.isWeakReferenceSupported)
        interfaceCleaner.register(interface, () => zone.close())
      ready = true
      ptr
    } finally if (!ready) zone.close()
  }

  private inline def cast[A](p: Ptr[?]): Ptr[A] = p.asInstanceOf[Ptr[A]]

  opaque type Allocator <: AnyRef = Zone

  def withMemory[A](use: Allocator => A): A =
    Zone.acquire(use)

  extension (zone: Allocator) {
    def allocateWlArgumentArray(count: Int): WlArgumentArray =
      alloc[wl_argument](count)(using zone)
    def utf8(value: String | Null): CString | Null =
      toCString(value, UTF_8)(using zone)
  }

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit = args(index).i = value
    def setString(index: Int, value: CString | Null): Unit =
      args(index).s = value
    def setObject(index: Int, value: WlProxy | Null): Unit =
      args(index).o = cast(value)
    def setFd(index: Int, value: Int): Unit = args(index).h = value
  }

  def allocateDispatcherMarker(): (Address, () => Unit) = {
    val marker = stdlib.malloc(1.toUSize)
    if (marker == null) throw new OutOfMemoryError()
    (marker, () => stdlib.free(marker))
  }

  def fromAddress(address: Long): Address | Null =
    address.toPtr[Byte]
  def addressOf(p: Address | Null): Long = if (p == null) 0L else p.toLong

  def argumentInt(args: WlArgumentArray, i: Int): Int = args(i).i
  def argumentString(args: WlArgumentArray, i: Int): String | Null =
    fromCString(args(i).s, UTF_8)
  def argumentArray(args: WlArgumentArray, i: Int): Array[Byte] | Null = {
    val a = args(i).a
    if (a == null) null
    else {
      val bytes = new Array[Byte](Math.toIntExact((!a).size.toLong))
      if (bytes.nonEmpty) memcpy(bytes.at(0), (!a).data, bytes.length.toUSize)
      bytes
    }
  }

  def wl_display_flush(display: WlDisplay): Either[Int, Int] = {
    val result = wl.wl_display_flush(display)
    if (result < 0) Left(errno) else Right(result)
  }

  def wl_proxy_get_id(proxy: WlProxy): Int =
    wl.wl_proxy_get_id(cast(proxy)).toInt
  def wl_proxy_get_version(proxy: WlProxy): Int =
    wl.wl_proxy_get_version(cast(proxy)).toInt
  def wl_proxy_destroy(proxy: WlProxy): Unit = wl.wl_proxy_destroy(cast(proxy))

  def wl_proxy_marshal_array_flags(
      proxy: WlProxy,
      opcode: Int,
      interface: WlInterface | Null,
      version: Int,
      flags: Int,
      args: WlArgumentArray | Null,
  ): Either[Int, WlProxy | Null] = {
    val result = wl.wl_proxy_marshal_array_flags(
      cast(proxy),
      opcode.toUInt,
      interface,
      version.toUInt,
      flags.toUInt,
      args,
    )
    if (result == null && interface != null) Left(errno) else Right(result)
  }

  def isWouldBlock(errno: Int): Boolean =
    errno == EAGAIN || errno == EWOULDBLOCK

  def wl_display_dispatch(display: WlDisplay): Either[Int, Int] = {
    val result = wl.wl_display_dispatch(display)
    if (result < 0) Left(errno) else Right(result)
  }
  def wl_display_dispatch_pending(display: WlDisplay): Either[Int, Int] = {
    val result = wl.wl_display_dispatch_pending(display)
    if (result < 0) Left(errno) else Right(result)
  }

  private val dispatcherEntry = wl_dispatcher_func_t(
    CFuncPtr5.fromScalaFunction((marker, target, opcode, message, args) =>
      Dispatcher.dispatch(marker, target, opcode.toInt, message, args)
    )
  )

  def installDispatcher(
      proxy: WlProxy,
      marker: Address,
      userData: Address | Null,
  ): Int =
    wl.wl_proxy_add_dispatcher(
      cast(proxy),
      dispatcherEntry,
      cast(marker),
      cast(userData),
    )
  def wl_proxy_get_listener(proxy: WlProxy): Address | Null =
    wl.wl_proxy_get_listener(cast(proxy))
  def wl_proxy_get_user_data(proxy: WlProxy): Address | Null =
    wl.wl_proxy_get_user_data(cast(proxy))
}
