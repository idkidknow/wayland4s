package wayland4s.cats.client

import cats.effect.Resource
import cats.effect.Sync
import wayland4s.core.client as Inner

/** The dispatcher closes this descriptor when the handler exits unless [[take]]
 *  has transferred ownership.
 */
final class Fd[F[_]] private (inner: Inner.Fd)(using F: Sync[F]) {

  /** Keep the fd within the callback and finish using it before [[take]].
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      descriptor was closed or transferred.
   */
  def use[A](f: Int => F[A]): F[A] = F.flatMap(F.delay(inner.value))(f)

  /** Acquire during delivery to transfer ownership to the resource. Acquisition
   *  invalidates all aliases of the original handle.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      descriptor was closed or transferred.
   */
  def take: Resource[F, Int] =
    Resource
      .make(F.delay(inner.move()))(owned => F.delay(owned.close()))
      .map(_.value)
}

object Fd {

  /** The original event retains ownership. */
  def fromInner[F[_]: Sync](fd: Inner.Fd): Fd[F] = new Fd(fd)
}
