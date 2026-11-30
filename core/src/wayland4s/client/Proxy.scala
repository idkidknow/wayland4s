package wayland4s.client

import cats.effect.Resource
import cats.effect.Sync

final class Proxy[F[_], I] private[client] (
    private[client] val connection: ClientConnection[F],
    private[client] val interface: ClientInterface[I],
    private[client] val token: Long,
)

object Proxy {

  /** Acquire a proxy whose lifetime ends with local destruction. */
  def local[F[_]: Sync, I](acquire: F[Proxy[F, I]]): Resource[F, Proxy[F, I]] =
    Resource.make(acquire)(destroyLocal(_))

  def interfaceOf[F[_], I](p: Proxy[F, I]): ClientInterface[I] = p.interface
  def id[F[_], I](p: Proxy[F, I]): F[Int] =
    p.connection.id(p)
  def version[F[_], I](p: Proxy[F, I]): F[Int] =
    p.connection.version(p)
  def destroyLocal[F[_], I](p: Proxy[F, I]): F[Unit] =
    p.connection.destroyLocal(p)
}
