package wayland4s.core.client

import wayland4s.core.ProtocolInterface

trait ClientInterface[I] extends ProtocolInterface {

  /** Decode the captured arguments. On success the event owns the fd fields and
   *  its discard method closes them. On failure the queue closes them.
   */
  def decode(opcode: Int, args: EventArgsReader): ClientEvent[I] & EventOf[I]
}
