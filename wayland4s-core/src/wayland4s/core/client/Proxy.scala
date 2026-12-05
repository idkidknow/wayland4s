package wayland4s.core.client

final class Proxy[I] private[client] (
    private[client] val connection: ClientConnection,
    val interface: ClientInterface[I],
    private[client] val token: Long,
) {
  def id: Int = connection.id(this)
  def version: Int = connection.version(this)
  def destroyLocal(): Unit = connection.destroyLocal(this)
}
