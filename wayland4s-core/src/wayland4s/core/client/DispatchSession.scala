package wayland4s.core.client

/** Exclusive access to consume events from one Scala queue. */
final class DispatchSession private[client] (queue: EventQueue)
    extends AutoCloseable {
  private var open = true

  /** Take ownership of the next collected event, or None if the queue is empty.
   *  Forward it, handle its file descriptors, or discard the whole event.
   *  Delivered events can outlive the session.
   *
   *  @throws ClientException.InvalidState
   *    if this session is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or the next event cannot be decoded.
   */
  def next(): Option[Incoming] = synchronized {
    if (!open)
      throw new ClientException.InvalidState("dispatch session is closed")
    queue.nextPending()
  }

  private[client] def drain(dispatcher: Incoming => Unit): Int = {
    var count = 0
    var event = next()
    while (event.nonEmpty) {
      dispatcher(event.get)
      count += 1
      event = next()
    }
    count
  }

  override def close(): Unit = synchronized {
    if (open) {
      queue.connection.endDispatch(queue)
      open = false
    }
  }
}
