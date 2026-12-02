package wayland4s.client

final class Proxy[F[_], I] private[client] (
    private[client] val connection: ClientConnection[F],
    private[client] val interface: ClientInterface[I],
)

object Proxy {
  def interfaceOf[F[_], I](p: Proxy[F, I]): ClientInterface[I] = p.interface
  def id[F[_], I](p: Proxy[F, I]): F[Int] =
    p.connection.id(p)
  def version[F[_], I](p: Proxy[F, I]): F[Int] =
    p.connection.version(p)
  def destroyLocal[F[_], I](p: Proxy[F, I]): F[Unit] =
    p.connection.destroyLocal(p)
}
