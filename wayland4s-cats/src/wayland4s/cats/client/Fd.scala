package wayland4s.cats.client

import cats.effect.Resource
import cats.effect.Sync
import wayland4s.core.client as Inner

/** A descriptor borrowed for one event delivery. The dispatcher closes all
 *  descriptors still owned by the event when the handler exits.
 */
final class Fd[F[_]] private (inner: Inner.Fd)(using F: Sync[F]) {

  /** Keep the number within the callback. Do not race a borrow with take. */
  def use[A](f: Int => F[A]): F[A] = F.flatMap(F.delay(inner.value))(f)

  /** Acquire during delivery to transfer ownership to this resource. All
   *  aliases of the original descriptor become invalid on acquisition.
   */
  def take: Resource[F, Int] =
    Resource
      .make(F.delay(inner.move()))(owned => F.delay(owned.close()))
      .map(_.value)
}

object Fd {

  /** Borrow a field of the original event without moving it. */
  def fromInner[F[_]: Sync](fd: Inner.Fd): Fd[F] = new Fd(fd)
}
