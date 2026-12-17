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

  /** The Wayland object ID.
   *
   *  @throws ClientException.InvalidState
   *    if the proxy was destroyed or the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def id: Int = connection.id(this)

  /** The protocol version of this proxy.
   *
   *  @throws ClientException.InvalidState
   *    if the proxy was destroyed or the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def version: Int = connection.version(this)

  /** Borrow the native proxy pointer for use with the same libwayland. For the
   *  display this is the original `wl_display *`.
   *
   *  Lookup does not extend either lifetime. Keep both alive until all native
   *  users have finished, including any that retain the pointer.
   *
   *  Native users must never destroy the proxy, disconnect the display or
   *  change the proxy's event queue, dispatcher or user data.
   *
   *  @throws ClientException.InvalidState
   *    if the proxy was destroyed or the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def unsafeAddress: Long = connection.unsafeAddress(this)

  /** Destroy the local proxy without sending a protocol request. This remains
   *  available after a connection failure.
   *
   *  @throws ClientException.InvalidArgument
   *    if this is the display proxy.
   *  @throws ClientException.InvalidState
   *    if the proxy was destroyed or the connection is closed.
   */
  def destroyLocal(): Unit = connection.destroyLocal(this)
}
