package wayland4s.core.client

import java.util.concurrent.atomic.AtomicBoolean

/** Poll the borrowed `fd` until you read or close this reservation. Close
 *  unused reservations promptly so other readers can proceed. For a shared
 *  connection, also watch [[ClientConnection.pollFailure]].
 */
final class PreparedRead private[client] (
    val fd: Int,
    connection: ClientConnection,
) extends AutoCloseable {
  private val pending = new AtomicBoolean(true)

  /** Read into the native queue. Call [[ClientConnection.collectPending]]
   *  separately to route events to Scala queues.
   *
   *  @throws ClientException.InvalidState
   *    if this reservation was read or closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or reading events fails.
   */
  def readInner(): Unit = consume(())

  /** Read and route events to their senders' Scala queues.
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
