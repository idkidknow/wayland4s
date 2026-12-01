package fs2wl.client.protocol

import fs2wl.client.ClientInterface

sealed trait WlRegistry
object WlRegistry extends ClientInterface[WlRegistry] {
  val name = "wl_registry"
}
