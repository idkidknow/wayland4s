package wayland4s.core.client

import scala.collection.mutable

/** The connection's default event queue. */
final class EventQueue private[client] (val connection: ClientConnection) {
  // Accessed only under the connection lock.
  private[client] var dispatching = false
  private[client] val pending = mutable.ArrayDeque.empty[PendingEvent[?]]

  private[client] def discardPending(): Unit = {
    pending.foreach(_.release())
    pending.clear()
  }

  private[wayland4s] def beginDispatch(): Unit = connection.synchronized {
    require(!dispatching, "queue already dispatching")
    dispatching = true
  }

  private[wayland4s] def endDispatch(): Unit = connection.synchronized {
    dispatching = false
  }

  private[wayland4s] def nextPending(): Option[PendingEvent[?]] =
    connection.synchronized {
      while (pending.nonEmpty) {
        val entry = pending.removeHead()
        if (connection.isLive(entry.sender)) return Some(entry)
        entry.release()
      }
      None
    }

  /** Collect native events, then dispatch the Scala queue until empty. */
  def dispatchPending(dispatcher: Incoming => Unit): Int = {
    beginDispatch()
    try {
      connection.collectPending()
      var count = 0
      var next = nextPending()
      while (next.nonEmpty) {
        val entry = next.get
        try dispatcher(entry.decode())
        finally entry.release()
        count += 1
        next = nextPending()
      }
      count
    } finally endDispatch()
  }

  def prepareRead(): Option[PreparedRead] = connection.prepareRead()
}
