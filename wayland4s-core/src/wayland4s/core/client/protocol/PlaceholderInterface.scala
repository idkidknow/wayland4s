package wayland4s.core.client.protocol

import wayland4s.core.Message
import wayland4s.core.ProtocolInterface

// A wire type for an interface referenced by a signature but not bound here.
private final class PlaceholderInterface(val name: String)
    extends ProtocolInterface {
  val version = 1
  val requests = Vector.empty[Message]
  val events = Vector.empty[Message]
}
