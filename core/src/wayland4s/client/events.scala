package wayland4s.client

sealed trait Incoming[F[_]] {
  type I
  def target: Proxy[F, I]
  def event: ClientEvent[F, I]
}

object Incoming {
  final case class From[F[_], A](target: Proxy[F, A], event: ClientEvent[F, A])
      extends Incoming[F] {
    type I = A
  }
}

trait ClientEvent[F[_], I]
