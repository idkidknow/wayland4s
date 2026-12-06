package wayland4s.core.client

import wayland4s.core.internal

import java.io.IOException
import java.util.concurrent.atomic.AtomicBoolean

/** One libwayland read reservation. Borrow fd to poll the display until this
 *  reservation is read or closed. The display owns the descriptor.
 */
final class PreparedRead private[client] (
    display: internal.WlDisplay,
    connection: ClientConnection,
) extends AutoCloseable {
  val fd: Int = internal.wlDisplayGetFd(display)
  private val pending = new AtomicBoolean(true)

  /** Read from the socket into libwayland's queues only. */
  def readInner(): Unit = consume(())

  /** Read from the socket and collect native events into the Scala queue. */
  def read(): Unit = consume(connection.collectPending())

  // Keep the reservation counted through collection. The socket read itself
  // may wait for other prepared readers and must run outside the connection lock.
  private def consume(afterRead: => Unit): Unit = {
    require(pending.getAndSet(false), "read reservation already consumed")
    try {
      internal.wlDisplayReadEvents(display).left.foreach { errno =>
        throw new IOException(s"read_events failed (errno=$errno)")
      }
      afterRead
    } finally connection.finishRead()
  }

  /** Cancel an unconsumed reservation. Safe to call after either read method.
   */
  override def close(): Unit =
    if (pending.getAndSet(false)) {
      try internal.wlDisplayCancelRead(display)
      finally connection.finishRead()
    }
}
