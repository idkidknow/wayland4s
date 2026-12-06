package wayland4s.core.client

import wayland4s.core.internal
import wayland4s.core.internal.*

private[wayland4s] final class PendingEvent[I] private (
    val target: Proxy[I],
    opcode: Int,
    args: Array[EventArg],
) {
  def decode(): Incoming =
    Incoming.From(
      target,
      target.interface.decode(opcode, new EventArgsReader(args)),
    )

  def release(): Unit = PendingEvent.releaseFds(args)
}

private[client] object PendingEvent {
  private def releaseFds(args: Array[EventArg]): Unit =
    args.foreach {
      case EventArg.Fd(fd) => fd.discard()
      case _ => ()
    }

  def receive(
      target: => Option[Proxy[?]],
      opcode: Int,
      signature: String,
      args: WlArgumentArray | Null,
  )(enqueue: PendingEvent[?] => Unit): Unit = {
    val kinds = signature.filter("iufsonah".contains(_))
    val slots = new Array[EventArg](kinds.length)
    var next = 0
    var enqueued = false
    try {
      target.foreach { proxy =>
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
              EventArg.Obj(
                Option(args.nn.argumentObject(i))
                  .flatMap(proxy.connection.recover)
              )
            case 'h' => EventArg.Fd(new ReceivedFd(args.nn.argumentFd(i)))
            case kind =>
              throw new IllegalArgumentException(
                s"unsupported event argument $kind"
              )
          }
          next = i + 1
        }
        enqueue(new PendingEvent(proxy, opcode, slots))
        enqueued = true
      }
    } finally
      if (!enqueued) {
        releaseFds(slots)
        // The native callback owns even the arguments we never reached.
        while (next < kinds.length) {
          kinds(next) match {
            case 'h' => internal.closeFd(args.nn.argumentFd(next))
            case 'n' =>
              Option(args.nn.argumentObject(next))
                .foreach(internal.wlProxyDestroy)
            case _ => ()
          }
          next += 1
        }
      }
  }
}
