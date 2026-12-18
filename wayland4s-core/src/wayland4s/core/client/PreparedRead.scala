package wayland4s.core.client

import java.util.concurrent.atomic.AtomicBoolean

/** One libwayland read reservation. Borrow fd to poll the display until this
 *  reservation is read or closed. The display owns the descriptor.
 *
 *  If another thread can fail the connection, use
 *  [[ClientConnection.pollFailure]] to wake the event loop even if the display
 *  stays idle. Close the reservation if the wait ends without a read.
 */
final class PreparedRead private[client] (
    val fd: Int,
    connection: ClientConnection,
) extends AutoCloseable {
  private val pending = new AtomicBoolean(true)

  /** Read from the socket into the native queue.
   *
   *  @throws ClientException.InvalidState
   *    if this reservation was read or closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or reading events fails.
   */
  def readInner(): Unit = consume(())

  /** Read from the socket and collect native events into the senders' Scala
   *  queues.
   *
   *  @throws ClientException.InvalidState
   *    if this reservation was read or closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or reading or collecting events fails.
   */
  def read(): Unit = consume(connection.collectPending())

  private def consume(afterRead: => Unit): Unit = {
    if (!pending.getAndSet(false))
      throw new ClientException.InvalidState(
        "read reservation already consumed"
      )
    try {
      connection.readEvents()
      afterRead
    } finally connection.finishRead()
  }

  /** Cancel an unconsumed reservation. Safe to call after either read method.
   */
  override def close(): Unit =
    if (pending.getAndSet(false)) {
      try connection.cancelRead()
      finally connection.finishRead()
    }
}
