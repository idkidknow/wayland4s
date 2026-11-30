package fs2wl.client

import fs2wl.internal

final class Proxy[F[_], I] private[client] (
    private[client] val connection: ClientConnection[F],
    private[client] val interface: ClientInterface[I],
    private[client] var ptr: internal.Proxy | Null,
)

object Proxy {
  def interfaceOf[F[_], I](p: Proxy[F, I]): ClientInterface[I] = p.interface
  def id[F[_], I](p: Proxy[F, I]): F[Int] =
    p.connection.inspect(p)(internal.wl_proxy_get_id)
  def version[F[_], I](p: Proxy[F, I]): F[Int] =
    p.connection.inspect(p)(internal.wl_proxy_get_version)
  def destroyLocal[F[_], I](p: Proxy[F, I]): F[Unit] = ???
}
