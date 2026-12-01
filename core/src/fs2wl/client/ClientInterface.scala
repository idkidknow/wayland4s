package fs2wl.client

import fs2wl.ProtocolInterface

trait ClientInterface[I] extends ProtocolInterface {
  def decode[F[_]](opcode: Int, args: EventArgs[F]): ClientEvent[F, I]
}
