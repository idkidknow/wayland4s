package wayland4s.core.client

/** Decoded events in dispatch order. The batch owns unclaimed event fds. */
final class EventBatch private[client] (entries: Vector[Queued])
    extends AutoCloseable {
  val events: Vector[Incoming] = entries.map(_.event)

  override def close(): Unit = entries.foreach(_.release())
}
