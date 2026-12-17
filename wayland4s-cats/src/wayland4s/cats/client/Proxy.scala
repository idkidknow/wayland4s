package wayland4s.cats.client

import cats.effect.Async
import wayland4s.core.client as Inner

sealed abstract class CreationRequests[F[_], I](using
    private[client] val effect: Async[F]
) {
  private[client] def toInner: Inner.CreationRequests[I]
}

final class Proxy[F[_], I] private (val toInner: Inner.Proxy[I])(using
    F: Async[F]
) extends CreationRequests[F, I] {
  def queue: EventQueue[F] = EventQueue.fromInner[F](toInner.queue)

  /** Route new proxies to `queue`. This proxy keeps its own queue. */
  def createOn(queue: EventQueue[F]): CreationRequests[F, I] = {
    val factory = toInner.createOn(queue.toInner)
    new CreationRequests[F, I] {
      val toInner = factory
    }
  }

  /** A snapshot of local registration. Another thread may destroy the proxy
   *  before the next call.
   */
  def isAlive: F[Boolean] = F.delay(toInner.isAlive)

  /** The Wayland object ID.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the proxy
   *      was destroyed or the connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def id: F[Int] = F.delay(toInner.id)

  /** The protocol version of this proxy.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the proxy
   *      was destroyed or the connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def version: F[Int] = F.delay(toInner.version)

  /** Borrow the proxy pointer for the same libwayland. The display returns the
   *  original `wl_display *`. Keep the proxy and connection alive until all
   *  native users finish with the pointer.
   *
   *  Native users must never destroy the proxy, disconnect the display or
   *  change the proxy's event queue, dispatcher or user data.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the proxy
   *      was destroyed or the connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def unsafeAddress: F[Long] = F.delay(toInner.unsafeAddress)

  /** Destroy the proxy without sending a request, even after connection
   *  failure.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidArgument]] if this is
   *      the display proxy.
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the proxy
   *      was destroyed or the connection is closed.
   */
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
