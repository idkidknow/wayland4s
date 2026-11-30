package fs2wl.internal

import fs2wl.ProtocolInterface

private[internal] trait PlatformAPI {

  /** `struct wl_interface *` */
  type Interface <: AnyRef

  def buildInterface(interface: ProtocolInterface): Interface

  /** `struct wl_proxy *` */
  type Proxy <: AnyRef

  /** `struct wl_display *` (client) */
  type ClientDisplay <: Proxy

  /** Return the connected display, or the errno from the failed call. */
  def wl_display_connect(name: String | Null): Either[Int, ClientDisplay]
  def wl_display_disconnect(display: ClientDisplay): Unit

  def wl_proxy_get_id(proxy: Proxy): Int
  def wl_proxy_get_version(proxy: Proxy): Int
  def wl_proxy_destroy(proxy: Proxy): Unit
}

export Platform.*
