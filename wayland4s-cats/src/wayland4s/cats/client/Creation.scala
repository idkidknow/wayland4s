package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*

/** Each acquisition sends the request and creates a new proxy. Running
 *  `acquire` directly makes you responsible for releasing it.
 *
 *  `managed` sends the sole parameterless destructor on release. Cleanup is
 *  local if the interface has no destructor, the proxy version is too old or
 *  the connection has failed. For multiple destructors or a destructor with
 *  arguments, use `managedBy`.
 */
final class Creation[F[_], I] private[client] (val acquire: F[Proxy[F, I]])(
    using F: Async[F]
) {

  /** Select a destructor by name, e.g. `creation.managedBy.release`. */
  def managedBy: ManagedBy[F, I] = new ManagedBy(acquire)

  /** Release the proxy locally without sending a destructor request. */
  def local: Resource[F, Proxy[F, I]] = Resource.make(acquire)(_.destroyLocal)
}

/** Release sends the selected destructor unless the connection has already
 *  failed. If the proxy version is too old, release destroys the proxy locally
 *  and fails with `InvalidArgument`.
 */
final class ManagedBy[F[_], I] private[client] (acquire: F[Proxy[F, I]])(using
    F: Async[F]
) {
  private[client] def resource(
      destroy: Proxy[F, I] => F[Unit]
  ): Resource[F, Proxy[F, I]] =
    Resource.make(acquire) { proxy =>
      destroy(proxy).recoverWith {
        // libwayland can consume the proxy even when the request fails.
        case _: ClientException.ConnectionFailure if proxy.toInner.isAlive =>
          proxy.destroyLocal
        case e: ClientException if proxy.toInner.isAlive =>
          proxy.destroyLocal *> F.raiseError[Unit](e)
      }
    }
}
