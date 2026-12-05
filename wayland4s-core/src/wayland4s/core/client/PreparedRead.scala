package wayland4s.core.client

import wayland4s.core.internal

import java.io.IOException
import java.util.concurrent.atomic.AtomicBoolean

/** One libwayland read reservation. Borrow fd to poll the display until this
 *  reservation is read or closed. The display owns the descriptor.
 */
final class PreparedRead private[client] (
    display: internal.WlDisplay,
    release: () => Unit,
) extends AutoCloseable {
  val fd: Int = internal.wlDisplayGetFd(display)
  private val pending = new AtomicBoolean(true)

  /** Consume this reservation even if reading fails. May block until other
   *  prepared readers have read or canceled.
   */
  def read(): Unit = {
    require(pending.getAndSet(false), "read reservation already consumed")
    try
      internal.wlDisplayReadEvents(display).left.foreach { errno =>
        throw new IOException(s"read_events failed (errno=$errno)")
      }
    finally release()
  }

  /** Cancel an unconsumed reservation. Safe to call after read(). */
  override def close(): Unit =
    if (pending.getAndSet(false)) {
      try internal.wlDisplayCancelRead(display)
      finally release()
    }
}
