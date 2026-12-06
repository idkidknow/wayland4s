package wayland4s.core.client

import wayland4s.core.ProtocolInterface

trait ClientInterface[I] extends ProtocolInterface {
  def decode(opcode: Int, args: EventArgsReader): ClientEvent[I] & EventOf[I]
}
