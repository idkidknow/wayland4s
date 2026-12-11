package wayland4s.core.client

sealed trait Incoming {
  type I
  def sender: Proxy[I]
  def event: ClientEvent[I] & EventOf[I]

  /** Discard this delivery and close all of its file descriptors. */
  final def discard(): Unit = event.discard()
}

object Incoming {
  final case class From[A](sender: Proxy[A], event: ClientEvent[A] & EventOf[A])
      extends Incoming {
    type I = A
  }

  object From {
    def unapply[A](in: From[A]): (Proxy[A], ClientEvent[A]) =
      (in.sender, in.event)
  }
}

trait ClientEvent[I] {

  /** Close all fd fields. */
  def discard(): Unit = ()
}

/** Associates a protocol interface with its sealed family of events. */
trait Emits[E]
type EventOf[I] = I match {
  case Emits[e] => e
}
