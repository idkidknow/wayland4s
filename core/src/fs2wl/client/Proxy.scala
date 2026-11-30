package fs2wl.client

final class Proxy[F[_], I] private[client] (
    private[client] val interface: ClientInterface[I]
)

object Proxy {
  def interfaceOf[F[_], I](p: Proxy[F, I]): ClientInterface[I] = p.interface
  def destroyLocal[F[_], I](p: Proxy[F, I]): F[Unit] = ???
}
