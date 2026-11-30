package fs2wl.client.protocol

import fs2wl.client.ClientInterface

sealed trait WlDisplay
object WlDisplay extends ClientInterface[WlDisplay] {
  val name = "wl_display"
}
