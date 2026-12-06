package wayland4s.core.client

import java.util.concurrent.atomic.AtomicBoolean

/** One libwayland read reservation. Borrow fd to poll the display until this
 *  reservation is read or closed. The display owns the descriptor.
 */
final class PreparedRead private[client] (
    val fd: Int,
    connection: ClientConnection,
) extends AutoCloseable {
  private val pending = new AtomicBoolean(true)

  /** Read from the socket into the native queue. */
  def readInner(): Unit = consume(())

  /** Read from the socket and collect native events into the senders' Scala
   *  queues.
   */
  def read(): Unit = consume(connection.collectPending())

  private def consume(afterRead: => Unit): Unit = {
    require(pending.getAndSet(false), "read reservation already consumed")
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
