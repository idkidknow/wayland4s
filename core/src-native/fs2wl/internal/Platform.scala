package fs2wl.internal

import fs2wl.Message
import fs2wl.ProtocolInterface

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.posix.errno.errno
import scala.scalanative.unsafe.*

import wayland.functions as wl
import wayland.structs.wl_display
import wayland.structs.wl_interface
import wayland.structs.wl_message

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

  def wl_proxy_get_id(proxy: Proxy): Int = wl.wl_proxy_get_id(cast(proxy)).toInt
  def wl_proxy_get_version(proxy: Proxy): Int =
    wl.wl_proxy_get_version(cast(proxy)).toInt
  def wl_proxy_destroy(proxy: Proxy): Unit = wl.wl_proxy_destroy(cast(proxy))
}
