package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource

/** A reusable constructor request. Each execution creates a new object. Use
 *  acquire directly only when managing the object's lifetime yourself.
 */
final class Creation[F[_], I] private[client] (val acquire: F[Proxy[F, I]])(
    using F: Async[F]
) {
  def resource(release: Proxy[F, I] => F[Unit]): Resource[F, Proxy[F, I]] =
    Resource.make(acquire)(release)

  /** For objects that need only local destruction. */
  def local: Resource[F, Proxy[F, I]] = resource(_.destroyLocal)
}
