package wayland4s.cats.client

import cats.effect.Async
import wayland4s.core.client as Inner

/** Entry points for generated bindings, including third-party protocols. */
object ClientRequests {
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
