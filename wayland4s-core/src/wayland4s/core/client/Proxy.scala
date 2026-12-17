package wayland4s.core.client

/** Constructor requests on this target assign new proxies to its queue. */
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

  /** Route new proxies to `selectedQueue`. This proxy keeps its own queue.
   */
  def createOn(selectedQueue: EventQueue): CreationRequests[I] =
    new CreationRequests[I] {
      def target: Proxy[I] = Proxy.this
      def queue: EventQueue = selectedQueue
    }

  /** A snapshot of local registration. Another thread may destroy the proxy
   *  before the next call. Queued events retain the sender's identity.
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

  /** Borrow the proxy pointer for the same libwayland. The display returns the
   *  original `wl_display *`. Keep the proxy and connection alive until all
   *  native users finish with the pointer.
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

  /** Destroy the proxy without sending a request, even after connection
   *  failure.
   *
   *  @throws ClientException.InvalidArgument
   *    if this is the display proxy.
   *  @throws ClientException.InvalidState
   *    if the proxy was destroyed or the connection is closed.
   */
  def destroyLocal(): Unit = connection.destroyLocal(this)
}
