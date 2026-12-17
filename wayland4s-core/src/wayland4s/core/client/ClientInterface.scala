package wayland4s.core.client

import wayland4s.core.ProtocolInterface

trait ClientInterface[I] extends ProtocolInterface {

  /** The decoded event owns its file descriptors. If decoding throws during
   *  dispatch, the queue closes them and wraps the cause in
   *  [[ClientException.BindingError]].
   *
   *  @throws ClientException.InvalidArgument
   *    for an unknown event opcode.
   *  @throws ClientException.InvalidState
   *    if a required argument is missing.
   */
  def decode(opcode: Int, args: EventArgsReader): ClientEvent[I] & EventOf[I]
}
