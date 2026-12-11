package wayland4s.core.client

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.control.NonFatal

/** Events for the proxies assigned to this queue, in native dispatch order. */
final class EventQueue private[client] (val connection: ClientConnection)
    extends AutoCloseable {

  private val pending = mutable.ArrayDeque.empty[PendingEvent[?]]

  /** Guarded by `pending`. */
  private var stopped: Option[Throwable] = None
  private var waiters = Set.empty[Waiter]

  private final class Waiter(wake: Either[Throwable, Unit] => Unit)
      extends AutoCloseable {
    def close(): Unit = pending.synchronized { waiters -= this }

    def signal(result: Either[Throwable, Unit]): Unit =
      try wake(result)
      catch { case NonFatal(t) => t.printStackTrace() }
  }

  /** Register a one-shot wakeup for pending events or queue termination. May
   *  run immediately if already ready. Readiness reserves no event. Closing the
   *  registration removes it unless a wakeup was already selected. The callback
   *  runs inline outside internal locks and should return promptly. Non-fatal
   *  callback errors are reported to stderr so other waiters still run.
   */
  def onPending(wake: Either[Throwable, Unit] => Unit): AutoCloseable = {
    val waiter = new Waiter(wake)
    val immediate = pending.synchronized {
      if (pending.nonEmpty || stopped.isDefined) Some(stopped.toLeft(()))
      else {
        waiters += waiter
        None
      }
    }
    immediate.foreach(waiter.signal)
    waiter
  }

  /** Called with the dispatch and queue locks held. */
  private def wakeWaiters(): Unit =
    if (waiters.nonEmpty) {
      val ready = waiters
      waiters = Set.empty
      connection.deferWake { () =>
        // A later event in the same native dispatch may have failed.
        val result = pending.synchronized(stopped.toLeft(()))
        ready.foreach(_.signal(result))
      }
    }

  private[client] def enqueue(entry: PendingEvent[?]): Unit =
    pending.synchronized {
      stopped match {
        case Some(_) => entry.release()
        case None =>
          pending.append(entry)
          if (pending.size == 1) wakeWaiters()
      }
    }

  private[client] def stop(cause: Throwable): Unit = pending.synchronized {
    if (stopped.isEmpty) {
      stopped = Some(cause)
      pending.foreach(_.release())
      pending.clear()
      wakeWaiters()
    }
  }

  private[client] def hasPending: Boolean =
    pending.synchronized(pending.nonEmpty)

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

  /** Also require this Scala queue to be empty before reserving a read. */
  def prepareRead(): Option[PreparedRead] = connection.prepareRead(this)

  override def close(): Unit = connection.closeQueue(this)
}
