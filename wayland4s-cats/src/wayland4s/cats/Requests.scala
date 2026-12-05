package wayland4s.cats

import cats.effect.Resource
import cats.effect.Sync
import wayland4s.core.client.Proxy

/** Suspend proxy requests. */
final class Requests[F[_], I] private[cats] (val proxy: Proxy[I])(using
    F: Sync[F]
) {
  def run[A](f: Proxy[I] => A): F[A] = F.delay(f(proxy))
  def id: F[Int] = run(_.id)
  def version: F[Int] = run(_.version)
  def destroyLocal: F[Unit] = run(_.destroyLocal())
}

extension [I](proxy: Proxy[I])
  def requests[F[_]: Sync]: Requests[F, I] = new Requests(proxy)

/** Scope a proxy whose owner chooses local destruction as its finalizer. */
def localProxy[F[_]: Sync, I](acquire: F[Proxy[I]]): Resource[F, Proxy[I]] =
  Resource.make(acquire)(p => p.requests[F].destroyLocal)
