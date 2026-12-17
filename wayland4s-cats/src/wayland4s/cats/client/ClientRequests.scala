package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import wayland4s.core.client as Inner

/** Entry points for generated bindings, including third-party protocols. */
object ClientRequests {

  /** Use the selected destructor on release. Generated defaults supply
   *  `localBefore` to release older proxies locally.
   */
  def manage[F[_], I](
      target: ManagedBy[F, I],
      localBefore: Int = 1,
  )(destroy: Proxy[F, I] => F[Unit]): Resource[F, Proxy[F, I]] =
    if (localBefore == 1) target.resource(destroy)
    else
      target.resource { proxy =>
        proxy.effect.flatMap(proxy.version) { version =>
          if (version == 0 || version >= localBefore) destroy(proxy)
          else proxy.destroyLocal
        }
      }

  def send[F[_], I](target: Proxy[F, I])(
      request: Inner.Proxy[I] => Unit
  ): F[Unit] =
    target.effect.delay(request(target.toInner))

  def construct[F[_], I, J](target: CreationRequests[F, I])(
      request: Inner.CreationRequests[I] => Inner.Proxy[J]
  ): Creation[F, J] = {
    given Async[F] = target.effect
    new Creation(
      target.effect.delay(Proxy.fromInner[F](request(target.toInner)))
    )
  }
}
