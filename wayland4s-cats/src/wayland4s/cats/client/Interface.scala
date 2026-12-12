package wayland4s.cats.client

import cats.effect.Async
import wayland4s.core.client as Inner

abstract class Interface[A](val descriptor: Inner.ClientInterface[A]) {
  val name: String = descriptor.name
  val version: Int = descriptor.version

  type Event[F[_]]
  protected def view[F[_]: Async](raw: Inner.EventOf[A]): Event[F]

  /** Match any sender of this interface, including newly introduced objects. */
  final def events[F[_]]: Events[F, (Proxy[F, A], Event[F])] =
    new Events(in =>
      Option.when(in.inner.sender.interface eq descriptor) {
        val typed = in.inner.asInstanceOf[Inner.Incoming { type I = A }]
        given Async[F] = in.effect
        (Proxy.fromInner[F](typed.sender), view[F](typed.event))
      }
    )

  /** Match by identity, even if the sender has since been destroyed. */
  final def events[F[_]](sender: Proxy[F, A]): Events[F, Event[F]] =
    new Events(in =>
      Option.when(in.inner.sender eq sender.toInner) {
        val typed = in.inner.asInstanceOf[Inner.Incoming { type I = A }]
        view[F](typed.event)(using in.effect)
      }
    )
}
