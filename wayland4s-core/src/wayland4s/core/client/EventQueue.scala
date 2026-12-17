package wayland4s.core.client

import wayland4s.core.client.ClientConnection.TryFlushResult

import scala.collection.mutable
import scala.util.Using
import scala.util.control.NonFatal

/** Events retain native dispatch order within a queue. Destroying a sender
 *  leaves its collected events queued, including those that create proxies.
 */
final class EventQueue private[client] (val connection: ClientConnection)
    extends AutoCloseable {

  private val pending = mutable.ArrayDeque.empty[PendingEvent[?]]

  // The pending lock guards both the queue and its terminal state.
  private var stopped: Option[
    ClientException.ConnectionFailure | ClientException.InvalidState
  ] = None
  private val pendingWakers = new Wakers

  /** Check for events without consuming one. If empty, register for arrivals,
   *  failure or close. Another consumer may drain the queue before you repoll.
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

  /** Reserve exclusive dispatch until the session closes.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or dispatch is already active.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def openDispatch(): DispatchSession = {
    val session = new DispatchSession(this)
    connection.beginDispatch(this)
    session
  }

  /** Collect and drain pending events without reading or flushing the socket.
   *  The dispatcher owns each delivery even if it throws. Its exception
   *  propagates unchanged and later events stay queued.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or dispatch is already active.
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

  /** Dispatch pending events or block for one read. The count can be zero when
   *  only other queues receive events. Ownership and handler errors follow
   *  [[dispatchPending]].
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or dispatch is already active.
   *  @throws ClientException.OperationFailed
   *    if flushing or polling fails.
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

  /** Dispatch until the server replies to a sync request, then drain this queue
   *  once more. The reply stays private. Ownership and handler errors follow
   *  [[dispatchPending]].
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed or dispatch is already active.
   *  @throws ClientException.OperationFailed
   *    if creating the sync callback, flushing or polling fails.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or fails during the roundtrip.
   */
  def roundtrip(dispatcher: Incoming => Unit): Unit =
    Using.resources(openDispatch(), connection.newEventQueue()) {
      (session, replies) =>
        val callback = connection.display.createOn(replies).sync()
        try {
          connection.collectPending()
          while (!replies.hasPending) {
            session.drain(dispatcher)
            // Another reader can collect the reply between the check and sleep.
            readOrCollect(connection.prepareRead(this, replies))
          }
          // The same read may have collected user events before the reply.
          session.drain(dispatcher)
          ()
        } finally callback.destroyLocal()
    }

  /** Return `None` if this queue or the native queue has pending events.
   *
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or read preparation fails.
   */
  def prepareRead(): Option[PreparedRead] = connection.prepareRead(this)

  /** Closing the queue discards pending events and closes their descriptors.
   *
   *  @throws ClientException.InvalidArgument
   *    if this is the connection's default queue.
   *  @throws ClientException.InvalidState
   *    if the queue still has live proxies or an active dispatch session.
   */
  override def close(): Unit = connection.closeQueue(this)
}
