package wayland4s.core.client

import wayland4s.core.internal
import wayland4s.core.internal.*

private[client] final class Queued private (
    val event: Incoming,
    fds: Map[Int, ReceivedFd],
) {
  def release(): Unit = fds.valuesIterator.foreach(_.discard())
}

private[client] object Queued {
  def receive(
      signature: String,
      args: internal.WlArgumentArray | Null,
  )(
      decode: EventArgsReader => Option[Incoming]
  )(enqueue: Queued => Unit): Unit = {
    var fds = Map.empty[Int, ReceivedFd]
    try {
      signature.iterator.filter("iufsonah".contains(_)).zipWithIndex.foreach {
        case ('h', i) =>
          fds = fds.updated(i, new ReceivedFd(args.nn.argumentFd(i)))
        case _ => ()
      }
      decode(new EventArgsReader(args, fds)).foreach { event =>
        enqueue(new Queued(event, fds))
        fds = Map.empty // The queued event now owns the descriptors.
      }
    } finally fds.valuesIterator.foreach(_.discard())
  }
}
