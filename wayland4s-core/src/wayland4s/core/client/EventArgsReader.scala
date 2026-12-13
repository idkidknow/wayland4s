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

  def obj[I](index: Int): ObjectRef[Proxy[I]] =
    args(index)
      .asInstanceOf[EventArg.Obj]
      .value
      .asInstanceOf[ObjectRef[Proxy[I]]]

  def newId[I](index: Int): Proxy[I] =
    args(index).asInstanceOf[EventArg.NewId].value.asInstanceOf[Proxy[I]]

  def fd(index: Int): Fd = args(index).asInstanceOf[EventArg.Descriptor].value
}

private[client] enum EventArg {
  case Bits(value: Int)
  case Str(value: Option[String])
  case Arr(value: Option[IArray[Byte]])
  case Obj(value: ObjectRef[Proxy[?]])
  case NewId(value: Proxy[?])
  case Descriptor(value: Fd)
}
