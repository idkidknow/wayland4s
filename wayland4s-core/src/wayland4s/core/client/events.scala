package wayland4s.core.client

sealed trait Incoming {
  type I
  def sender: Proxy[I]
  def event: ClientEvent[I] & EventOf[I]

  /** Close the delivery's file descriptors without destroying any proxies. */
  final def discard(): Unit = event.discard()

  /** Match the sender by identity, even after its destruction. */
  final def eventFrom[J](proxy: Proxy[J]): Option[EventOf[J]] =
    // Proxy is invariant, so identical sender handles have the same interface.
    Option.when(sender eq proxy)(event.asInstanceOf[EventOf[J]])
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
