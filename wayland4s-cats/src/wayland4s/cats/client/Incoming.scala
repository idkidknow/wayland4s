package wayland4s.cats.client

import cats.effect.Async
import wayland4s.core.client as Inner

export Inner.ObjectRef

/** One delivery. Use an Events extractor to recover the typed sender and event.
 */
final class Incoming[F[_]] private[client] (
    private[client] val inner: Inner.Incoming
)(using private[client] val effect: Async[F]) {
  def sender: Proxy[F, ?] = Proxy.fromInner[F](inner.sender)
}
