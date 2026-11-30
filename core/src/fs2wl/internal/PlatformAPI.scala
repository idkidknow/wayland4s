package fs2wl.internal

private[internal] trait PlatformAPI {

  /** `struct wl_display *` (client) */
  type ClientDisplay <: AnyRef

  /** Return the connected display, or the errno from the failed call. */
  def wl_display_connect(name: String | Null): Either[Int, ClientDisplay]
  def wl_display_disconnect(display: ClientDisplay): Unit
}

export Platform.*
