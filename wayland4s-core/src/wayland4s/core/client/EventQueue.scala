package wayland4s.core.client

import scala.collection.mutable
import scala.util.control.NonFatal

/** Events for the proxies assigned to this queue, in native dispatch order.
 *
 *  Destroying a sender leaves its collected events in the queue, including
 *  those that introduce new proxies.
 */
final class EventQueue private[client] (val connection: ClientConnection)
    extends AutoCloseable {

  private val pending = mutable.ArrayDeque.empty[PendingEvent[?]]

  /** Guarded by `pending`. */
  private var stopped: Option[
    ClientException.ConnectionFailure | ClientException.InvalidState
  ] = None
  private var pendingWaiters = Set.empty[Waiter]

  private final class Waiter(wake: Either[Throwable, Unit] => Unit)
      extends AutoCloseable {
    def close(): Unit = pending.synchronized { pendingWaiters -= this }

    def signal(result: Either[Throwable, Unit]): Unit =
      try wake(result)
      catch { case NonFatal(t) => t.printStackTrace() }
  }

  /** Register a one-shot wakeup for pending events or queue termination. May
   *  run immediately if already ready. A closed queue signals
   *  [[ClientException.InvalidState]] and a failed connection signals its
   *  [[ClientException.ConnectionFailure]] through `Left`. Readiness reserves
   *  no event. Closing the registration removes it unless a wakeup was already
   *  selected. The callback runs inline outside internal locks and should
   *  return promptly. Non-fatal callback errors are reported to stderr so other
   *  waiters still run.
   */
  def onPending(wake: Either[Throwable, Unit] => Unit): AutoCloseable = {
    val waiter = new Waiter(wake)
    val immediate = pending.synchronized {
      if (pending.nonEmpty || stopped.isDefined) Some(stopped.toLeft(()))
      else {
        pendingWaiters += waiter
        None
      }
    }
    immediate.foreach(waiter.signal)
    waiter
  }

  /** Called with the dispatch and queue locks held. */
  private def notifyPendingWaiters(): Unit =
    if (pendingWaiters.nonEmpty) {
      val ready = pendingWaiters
      pendingWaiters = Set.empty
      connection.dispatchLock.afterUnlock {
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
          if (pending.size == 1) notifyPendingWaiters()
      }
    }

  private[client] def stop(
      cause: ClientException.ConnectionFailure | ClientException.InvalidState
  ): Unit = pending.synchronized {
    if (stopped.isEmpty) {
      stopped = Some(cause)
      pending.foreach(_.release())
      pending.clear()
      notifyPendingWaiters()
    }
  }

  private[client] def hasPending: Boolean =
    pending.synchronized(pending.nonEmpty)

  private[client] def nextPending(): Option[Incoming] = {
    val next = pending.synchronized {
      stopped.foreach(throw _)
      pending.removeHeadOption()
    }
    next.map { entry =>
      try entry.decode()
      catch { case NonFatal(t) => throw connection.failDecode(t) }
    }
  }

  /** Reserve this queue for a single consumer until the session is closed.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or another dispatch session is
   *    active on this queue.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def openDispatch(): DispatchSession = {
    val session = new DispatchSession(this)
    connection.beginDispatch(this)
    session
  }

  /** Collect native events, then dispatch this Scala queue until empty. The
   *  dispatcher takes ownership of each event, including if it throws. Its
   *  exception propagates unchanged and the remaining events stay queued.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or another dispatch session is
   *    active on this queue.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or collecting or decoding events fails.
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

  /** Also require this Scala queue to be empty before reserving a read.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or read preparation fails.
   */
  def prepareRead(): Option[PreparedRead] = connection.prepareRead(this)

  /** Close this queue after ending its dispatch session and destroying its
   *  proxies.
   *
   *  @throws ClientException.InvalidArgument
   *    if this is the connection's default queue.
   *  @throws ClientException.InvalidState
   *    if the queue still has live proxies or an active dispatch session.
   */
  override def close(): Unit = connection.closeQueue(this)
}
