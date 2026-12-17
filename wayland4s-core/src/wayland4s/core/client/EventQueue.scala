package wayland4s.core.client

import wayland4s.core.client.ClientConnection.TryFlushResult

import scala.collection.mutable
import scala.util.Using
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
  private val pendingWakers = new Wakers

  /** Check for collected events without consuming one. If the queue is empty,
   *  register a one-shot wakeup for new events or queue termination. Poll again
   *  when woken.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def pollPending(waker: Waker): Readiness[Unit] = pending.synchronized {
    stopped.foreach(throw _)
    if (pending.nonEmpty) Readiness.Ready(())
    else Readiness.Waiting(pendingWakers.add(waker))
  }

  private[client] def enqueue(entry: PendingEvent[?]): Unit =
    pending.synchronized {
      stopped match {
        case Some(_) => entry.release()
        case None =>
          pending.append(entry)
          if (pending.size == 1)
            connection.dispatchLock.wakeAfterUnlock(pendingWakers)
      }
    }

  private[client] def stop(
      cause: ClientException.ConnectionFailure | ClientException.InvalidState
  ): Unit = pending.synchronized {
    if (stopped.isEmpty) {
      stopped = Some(cause)
      pending.foreach(_.release())
      pending.clear()
      connection.dispatchLock.wakeAfterUnlock(pendingWakers)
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
  def dispatchPending(dispatcher: Incoming => Unit): Int =
    Using.resource(openDispatch()) { session =>
      connection.collectPending()
      session.drain(dispatcher)
    }

  private def flush(): TryFlushResult =
    connection.tryFlush() match {
      case TryFlushResult.Err(cause) => throw cause
      case result => result
    }

  private def awaitReadable(fd: Int): Unit = {
    var readable = false
    while (!readable) {
      val watchWritable = flush() == TryFlushResult.WouldBlock
      // Another thread can fail the connection without any socket activity.
      // Subscribe before blocking, then recheck after a wakeup.
      readable = Using.resource(new SocketPoll(fd, watchWritable)) { poll =>
        connection.pollFailure(poll) match {
          case Readiness.Ready(cause) => throw cause
          case Readiness.Waiting(registration) =>
            Using.resource(registration)(_ => poll.awaitReadable())
        }
      }
    }
  }

  private def readOrCollect(prepared: Option[PreparedRead]): Unit =
    prepared match {
      case None =>
        connection.collectPending()
        flush()
      case Some(read) =>
        Using.resource(read) { reservation =>
          awaitReadable(reservation.fd)
          reservation.read()
        }
    }

  /** Dispatch pending events or block the calling thread for one read. Input
   *  for other queues alone may result in a count of zero. The dispatcher owns
   *  each event and its exceptions propagate unchanged as in
   *  [[dispatchPending]].
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or the queue is already
   *    dispatching.
   *  @throws ClientException.OperationFailed
   *    if flushing or waiting for socket readiness fails.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or fails during dispatch.
   */
  def blockingDispatch(dispatcher: Incoming => Unit): Int =
    Using.resource(openDispatch()) { session =>
      connection.collectPending()
      session.drain(dispatcher) match {
        case 0 =>
          readOrCollect(prepareRead())
          session.drain(dispatcher)
        case count =>
          flush()
          count
      }
    }

  /** Dispatch this queue until the server replies to a sync request. If the
   *  dispatcher throws, its exception propagates unchanged.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or the queue is already
   *    dispatching.
   *  @throws ClientException.OperationFailed
   *    if creating the callback, flushing or waiting for socket readiness
   *    fails.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or fails during the roundtrip.
   */
  def roundtrip(dispatcher: Incoming => Unit): Unit =
    Using.resources(openDispatch(), connection.newEventQueue()) {
      (session, replies) =>
        val callback = connection.display.createOn(replies).sync()
        try {
          connection.collectPending()
          // Only wl_callback.done can arrive on the private queue.
          while (!replies.hasPending) {
            session.drain(dispatcher)
            readOrCollect(connection.prepareRead(this, replies))
          }
          // The same read may have collected user events before the reply.
          session.drain(dispatcher)
          ()
        } finally callback.destroyLocal()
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
