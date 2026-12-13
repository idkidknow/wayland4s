package wayland4s.core.client

import wayland4s.core.ArgType
import wayland4s.core.internal
import wayland4s.core.internal.*

private[client] final class PendingEvent[I] private (
    val sender: Proxy[I],
    opcode: Int,
    args: Array[EventArg],
) {
  def decode(): Incoming = {
    var delivered = false
    try {
      val incoming = Incoming.From(
        sender,
        sender.interface.decode(opcode, new EventArgsReader(args)),
      )
      delivered = true
      incoming
    } finally if (!delivered) release()
  }

  def release(): Unit = PendingEvent.releaseFds(args)
}

private[client] object PendingEvent {
  private def releaseFds(args: Array[EventArg]): Unit =
    args.foreach {
      case EventArg.Descriptor(fd) => fd.close()
      case _ => ()
    }

  def receive(
      sender: => ObjectRef[Proxy[?]],
      opcode: Int,
      signature: String,
      args: WlArgumentArray | Null,
  )(enqueue: PendingEvent[?] => Unit): Unit = {
    val kinds = signature.filter("iufsonah".contains(_))
    val slots = new Array[EventArg](kinds.length)
    var next = 0
    var enqueued = false
    try {
      val proxy = sender match {
        case ObjectRef.Known(p) => p
        case ObjectRef.Missing => return
        case ObjectRef.Foreign(id) =>
          throw new IllegalArgumentException(s"foreign Wayland sender $id")
      }
      while (next < kinds.length) {
        val i = next
        slots(i) = kinds(i) match {
          case 'i' | 'u' | 'f' => EventArg.Bits(args.nn.argumentInt(i))
          case 's' => EventArg.Str(Option(args.nn.argumentString(i)))
          case 'a' =>
            EventArg.Arr(
              Option(args.nn.argumentArray(i)).map(IArray.unsafeFromArray)
            )
          case 'o' =>
            EventArg.Obj(proxy.connection.recover(args.nn.argumentObject(i)))
          case 'n' =>
            proxy.interface.events(opcode).args(i) match {
              case ArgType.NewId(interface: ClientInterface[?]) =>
                // libwayland has already created the proxy in the object slot.
                val ptr = args.nn.argumentObject(i).nn
                EventArg.NewId(
                  proxy.connection.register(ptr, interface, proxy.queue)
                )
              case _ =>
                throw new IllegalArgumentException(
                  s"missing new_id interface for ${proxy.interface.name} opcode $opcode argument $i"
                )
            }
          case 'h' => EventArg.Descriptor(new Fd(args.nn.argumentFd(i)))
          case kind =>
            throw new IllegalArgumentException(
              s"unsupported event argument $kind"
            )
        }
        next = i + 1
      }
      enqueue(new PendingEvent(proxy, opcode, slots))
      enqueued = true
    } finally
      if (!enqueued) {
        releaseFds(slots)
        // File descriptors in unread slots still belong to the callback.
        while (next < kinds.length) {
          if (kinds(next) == 'h') internal.closeFd(args.nn.argumentFd(next))
          next += 1
        }
      }
  }
}
