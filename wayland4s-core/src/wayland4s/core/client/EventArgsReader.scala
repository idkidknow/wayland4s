package wayland4s.core.client

/** The arguments copied by the native dispatcher, indexed by wire position.
 *
 *  Callers must match the index, accessor, and type to the event signature.
 */
final class EventArgsReader private[client] (args: Array[EventArg]) {
  def int(index: Int): Int = args(index).asInstanceOf[EventArg.Bits].value
  def string(index: Int): Option[String] =
    args(index).asInstanceOf[EventArg.Str].value
  def array(index: Int): Option[IArray[Byte]] =
    args(index).asInstanceOf[EventArg.Arr].value

  def obj[I](index: Int): Option[Proxy[I]] =
    args(index).asInstanceOf[EventArg.Obj].value.asInstanceOf[Option[Proxy[I]]]

  def newId[I](index: Int): Proxy[I] =
    args(index).asInstanceOf[EventArg.NewId].value.asInstanceOf[Proxy[I]]

  /** The queue holds this descriptor until the handler returns or claims it. */
  def fd(index: Int): ReceivedFd = args(index).asInstanceOf[EventArg.Fd].value
}

private[client] enum EventArg {
  case Bits(value: Int)
  case Str(value: Option[String])
  case Arr(value: Option[IArray[Byte]])
  case Obj(value: Option[Proxy[?]])
  case NewId(value: Proxy[?])
  case Fd(value: ReceivedFd)
}
