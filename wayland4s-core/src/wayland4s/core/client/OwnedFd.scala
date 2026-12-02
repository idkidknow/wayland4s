package wayland4s.core.client

import wayland4s.core.internal

/** Owns a file descriptor until closed. */
final class OwnedFd private[client] (private var descriptor: Int)
    extends AutoCloseable {

  /** Borrows the descriptor. Finish using it before closing this owner, and
   *  leave closing the descriptor to the owner.
   */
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
