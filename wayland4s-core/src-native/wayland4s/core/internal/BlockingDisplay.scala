package wayland4s.core.internal

import scala.scalanative.unsafe.*
import c.structs.wl_display

/** sn-bindgen emits plain externs without `@blocking`. */
@extern
private[internal] object BlockingDisplay {
  @blocking def wl_display_connect(name: Ptr[CChar]): Ptr[wl_display] = extern
  @blocking def wl_display_read_events(display: Ptr[wl_display]): CInt = extern
}
