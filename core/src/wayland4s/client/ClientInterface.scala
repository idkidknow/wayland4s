package wayland4s.client

import wayland4s.ProtocolInterface

trait ClientInterface[I] extends ProtocolInterface {
  def decode[F[_]](opcode: Int, args: EventArgs[F]): ClientEvent[F, I]
}
