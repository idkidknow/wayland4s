package fs2wl.internal

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.posix.errno.errno
import scala.scalanative.unsafe.CString
import scala.scalanative.unsafe.Ptr
import scala.scalanative.unsafe.Zone
import scala.scalanative.unsafe.toCString

import wayland.functions as wl
import wayland.structs.wl_display

private[internal] object Platform extends PlatformAPI {
  opaque type ClientDisplay <: AnyRef = Ptr[wl_display]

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
}
