package wayland4s.core.client

import wayland4s.core.internal

/** An owned event file descriptor. Copies of an event share this handle. */
final class Fd private[client] (private var descriptor: Int)
    extends AutoCloseable {

  /** Borrows the descriptor. Finish using it before closing this owner. */
  def value: Int = synchronized {
    if (descriptor < 0)
      throw new IllegalStateException("fd already closed")
    descriptor
  }

  override def close(): Unit = synchronized {
    if (descriptor >= 0) {
      val fd = descriptor
      descriptor = -1
      internal.closeFd(fd)
    }
  }
}
