package wayland4s.core.client

sealed trait Incoming {
  type I
  def sender: Proxy[I]
  def event: ClientEvent[I]
}

object Incoming {
  final case class From[A](sender: Proxy[A], event: ClientEvent[A])
      extends Incoming {
    type I = A
  }
}

trait ClientEvent[I]
