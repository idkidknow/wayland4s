package wayland4s.core.client

import scala.annotation.tailrec
import scala.collection.mutable

/** Events for the proxies assigned to this queue, in native dispatch order. */
final class EventQueue private[client] (val connection: ClientConnection)
    extends AutoCloseable {

  /** notifyAll when becoming non-empty or stopping. */
  private val pending = mutable.ArrayDeque.empty[PendingEvent[?]]

  /** Guarded by `pending`. */
  private var stopped: Option[Throwable] = None

  private[client] def enqueue(entry: PendingEvent[?]): Unit =
    pending.synchronized {
      stopped match {
        case Some(_) => entry.release()
        case None =>
          pending.append(entry)
          if (pending.size == 1) pending.notifyAll()
      }
    }

  private[client] def stop(cause: Throwable): Unit = pending.synchronized {
    if (stopped.isEmpty) {
      stopped = Some(cause)
      pending.foreach(_.release())
      pending.clear()
      pending.notifyAll()
    }
  }

  private[client] def hasPending: Boolean =
    pending.synchronized(pending.nonEmpty)

  /** Wait for a reader to collect events for this queue. Closing the queue or a
   *  connection failure wakes the waiter with an error.
   */
  def awaitPending(): Unit = pending.synchronized {
    while (pending.isEmpty && stopped.isEmpty) pending.wait()
    stopped.foreach(throw _)
  }

  @tailrec
  private[client] def nextPending(): Option[Incoming] = {
    val next = pending.synchronized {
      stopped.foreach(throw _)
      pending.removeHeadOption()
    }
    next match {
      case Some(entry) if !connection.isLive(entry.sender) =>
        entry.release()
        nextPending()
      case _ => next.map(_.decode())
    }
  }

  /** Reserve this queue for a single consumer until the session is closed. */
  def openDispatch(): DispatchSession = {
    val session = new DispatchSession(this)
    connection.beginDispatch(this)
    session
  }

  /** Collect native events, then dispatch this Scala queue until empty. The
   *  dispatcher takes ownership of each event, including if it throws.
   */
  def dispatchPending(dispatcher: Incoming => Unit): Int = {
    val session = openDispatch()
    try {
      connection.collectPending()
      var count = 0
      var next = session.next()
      while (next.nonEmpty) {
        dispatcher(next.get)
        count += 1
        next = session.next()
      }
      count
    } finally session.close()
  }

  def prepareRead(): Option[PreparedRead] = connection.prepareRead(this)

  override def close(): Unit = connection.closeQueue(this)
}
