package wayland4s.core.client

import wayland4s.core.internal.*

/** Consumes the arguments of one event in one call to ClientInterface.decode.
 *  Read each index once, during the native callback. libwayland lends the
 *  argument storage for that callback. Integers are values, strings and arrays
 *  are copied, and any received file descriptor belongs to the receiver.
 */
final class EventArgsReader private[client] (
    args: WlArgumentArray | Null,
    fds: Map[Int, ReceivedFd],
) {
  def int(index: Int): Int = args.nn.argumentInt(index)
  def string(index: Int): Option[String] = Option(args.nn.argumentString(index))
  def array(index: Int): Option[IArray[Byte]] =
    Option(args.nn.argumentArray(index)).map(IArray.unsafeFromArray)

  /** The batch owns this descriptor until the consumer takes it. */
  def fd(index: Int): ReceivedFd = fds(index)
}
