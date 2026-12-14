package wayland4s.core.client

/** A request target and the event queue for proxies created by its requests. */
sealed trait CreationRequests[I] {
  private[client] def target: Proxy[I]
  private[client] def queue: EventQueue
}

final class Proxy[I] private[client] (
    val queue: EventQueue,
    val interface: ClientInterface[I],
    private[client] val token: Long,
) extends CreationRequests[I] {
  private[client] def target: Proxy[I] = this
  private[client] def connection: ClientConnection = queue.connection

  /** Send creation requests through this proxy with new proxies on the selected
   *  queue.
   */
  def createOn(selectedQueue: EventQueue): CreationRequests[I] =
    new CreationRequests[I] {
      def target: Proxy[I] = Proxy.this
      def queue: EventQueue = selectedQueue
    }

  /** Whether this proxy is still registered on its connection. Another thread
   *  may destroy it before the next operation. Queued events retain the same
   *  proxy after destruction, but requests, `id`, `version` and `unsafeAddress`
   *  require a live proxy.
   */
  def isAlive: Boolean = connection.isAlive(this)

  def id: Int = connection.id(this)
  def version: Int = connection.version(this)

  /** Borrow the native proxy pointer for use with the same libwayland. For the
   *  display this is the original `wl_display *`.
   *
   *  Lookup throws `IllegalStateException` if the proxy has been destroyed or
   *  the connection has been closed. It does not extend either lifetime. Keep
   *  both alive until all native users have finished, including any that retain
   *  the pointer.
   *
   *  Native users must never destroy the proxy, disconnect the display or
   *  change the proxy's event queue, dispatcher or user data.
   */
  def unsafeAddress: Long = connection.unsafeAddress(this)

  def destroyLocal(): Unit = connection.destroyLocal(this)
}
