package fs2wl.internal

import fs2wl.Message
import fs2wl.ProtocolInterface

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.posix.errno.EAGAIN
import scala.scalanative.posix.errno.EWOULDBLOCK
import scala.scalanative.posix.errno.errno
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import wayland.functions as wl
import wayland.structs.wl_display
import wayland.structs.wl_interface
import wayland.structs.wl_message
import wayland.unions.wl_argument

private[internal] object Platform extends PlatformAPI {
  opaque type Proxy <: AnyRef = Ptr[?]
  opaque type ClientDisplay <: Proxy = Ptr[wl_display]

  private def wl_display_connect_invoke(
      name: CString
  ): Either[Int, ClientDisplay] = {
    val display = wl.wl_display_connect(name)
    if (display == null) Left(errno) else Right(display)
  }

  def wl_display_connect(
      name: String | Null
  ): Either[Int, ClientDisplay] =
    if (name == null) wl_display_connect_invoke(null)
    else Zone { wl_display_connect_invoke(toCString(name, UTF_8)) }

  def wl_display_disconnect(display: ClientDisplay): Unit =
    wl.wl_display_disconnect(display)

  opaque type Interface <: AnyRef = Ptr[wl_interface]

  private lazy val interfaceCleaner = java.lang.ref.Cleaner.create()

  def buildInterface(interface: ProtocolInterface): Interface = {
    given zone: Zone = Zone.open()

    def types(
        targets: Vector[Option[ProtocolInterface]]
    ): Ptr[Ptr[wl_interface]] = {
      if (targets.isEmpty) return null
      val array = alloc[Ptr[wl_interface]](targets.size)
      for ((target, i) <- targets.zipWithIndex)
        array(i) = target.map(_.native).orNull
      array
    }

    def messages(ms: Vector[Message]): Ptr[wl_message] = {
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

  opaque type Pointer[A] <: AnyRef = Ptr[A]
  type Argument = wl_argument
  opaque type Allocator <: AnyRef = Zone

  def withMemory[A](use: Allocator => A): A =
    Zone.acquire(use)

  extension (zone: Allocator) {
    def allocateArguments(count: Int): Arguments =
      alloc[wl_argument](count)(using zone)
    def utf8(value: String | Null): CString | Null =
      toCString(value, UTF_8)(using zone)
  }

  extension (args: Arguments) {
    def setInt(index: Int, value: Int): Unit = args(index).i = value
    def setString(index: Int, value: CString | Null): Unit =
      args(index).s = value
    def setObject(index: Int, value: Proxy | Null): Unit =
      args(index).o = cast(value)
    def setFd(index: Int, value: Int): Unit = args(index).h = value
  }

  def wl_display_flush(display: ClientDisplay): Either[Int, Int] = {
    val result = wl.wl_display_flush(display)
    if (result < 0) Left(errno) else Right(result)
  }

  def wl_proxy_get_id(proxy: Proxy): Int = wl.wl_proxy_get_id(cast(proxy)).toInt
  def wl_proxy_get_version(proxy: Proxy): Int =
    wl.wl_proxy_get_version(cast(proxy)).toInt
  def wl_proxy_destroy(proxy: Proxy): Unit = wl.wl_proxy_destroy(cast(proxy))

  def wl_proxy_marshal_array_flags(
      proxy: Proxy,
      opcode: Int,
      interface: Interface | Null,
      version: Int,
      flags: Int,
      args: Arguments | Null,
  ): Either[Int, Proxy | Null] = {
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
}
