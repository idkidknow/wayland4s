package wayland4s.core.client

import wayland4s.core.internal

/** An owned event file descriptor. Copies of an event share this handle. */
final class Fd private[client] (private var descriptor: Int)
    extends AutoCloseable {

  /** Borrow the descriptor. Finish using it before closing or moving it.
   *
   *  @throws ClientException.InvalidState
   *    if this handle was closed or moved.
   */
  def value: Int = synchronized {
    if (descriptor < 0)
      throw new ClientException.InvalidState("fd already closed or moved")
    descriptor
  }

  /** Transfer ownership without duplicating. Closing this handle (including via
   *  event discard) no longer affects the new owner.
   *
   *  @throws ClientException.InvalidState
   *    if this handle was closed or moved.
   */
  def move(): Fd = synchronized {
    val owner = new Fd(value)
    descriptor = -1
    owner
  }

  override def close(): Unit = synchronized {
    if (descriptor >= 0) {
      val fd = descriptor
      descriptor = -1
      internal.closeFd(fd)
    }
  }
}
