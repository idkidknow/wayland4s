package wayland4s.core.client

/** The arguments copied by the native dispatcher, indexed by wire position. */
final class EventArgsReader private[client] (args: Array[EventArg]) {
  def int(index: Int): Int = args(index).asInstanceOf[EventArg.Bits].value
  def string(index: Int): Option[String] =
    args(index).asInstanceOf[EventArg.Str].value
  def array(index: Int): Option[IArray[Byte]] =
    args(index).asInstanceOf[EventArg.Arr].value

  def obj(index: Int): Option[Proxy[?]] =
    args(index).asInstanceOf[EventArg.Obj].value

  /** The queue holds this descriptor until the handler returns or claims it. */
  def fd(index: Int): ReceivedFd = args(index).asInstanceOf[EventArg.Fd].value
}

private[client] enum EventArg {
  case Bits(value: Int)
  case Str(value: Option[String])
  case Arr(value: Option[IArray[Byte]])
  case Obj(value: Option[Proxy[?]])
  case Fd(value: ReceivedFd)
}
