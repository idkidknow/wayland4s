package wayland4s.cats.client

import cats.effect.Async
import wayland4s.core.client as Inner

sealed abstract class CreationRequests[F[_], I](using
    private[client] val effect: Async[F]
) {
  private[client] def toInner: Inner.CreationRequests[I]
}

/** A handle to a registered object. */
final class Proxy[F[_], I] private (val toInner: Inner.Proxy[I])(using
    F: Async[F]
) extends CreationRequests[F, I] {
  def queue: EventQueue[F] = EventQueue.fromInner[F](toInner.queue)

  /** Send constructor requests on this proxy, routing new objects to queue. */
  def createOn(queue: EventQueue[F]): CreationRequests[F, I] = {
    val factory = toInner.createOn(queue.toInner)
    new CreationRequests[F, I] {
      val toInner = factory
    }
  }

  /** A snapshot of the local object table. Does not guard subsequent calls. */
  def isAlive: F[Boolean] = F.delay(toInner.isAlive)
  def id: F[Int] = F.delay(toInner.id)
  def version: F[Int] = F.delay(toInner.version)

  /** Borrow the native proxy pointer for use with the same libwayland. For the
   *  display this is the original `wl_display *`.
   *
   *  Each run fails with `IllegalStateException` if the proxy has been
   *  destroyed or the connection has been closed. Keep both alive until all
   *  native users have finished, including any that retain the pointer.
   *
   *  Native users must never destroy the proxy, disconnect the display or
   *  change the proxy's event queue, dispatcher or user data.
   */
  def unsafeAddress: F[Long] = F.delay(toInner.unsafeAddress)

  def destroyLocal: F[Unit] = F.delay(toInner.destroyLocal())

  override def equals(other: Any): Boolean = other match {
    case p: Proxy[?, ?] => toInner eq p.toInner
    case _ => false
  }
  override def hashCode(): Int = System.identityHashCode(toInner)
}

object Proxy {

  /** Borrow an existing proxy. Its owner remains responsible for release. */
  def fromInner[F[_]: Async]: [I] => Inner.Proxy[I] => Proxy[F, I] =
    [I] => (proxy: Inner.Proxy[I]) => new Proxy[F, I](proxy)
}
