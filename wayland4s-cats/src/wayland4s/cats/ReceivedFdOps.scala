package wayland4s.cats

import cats.effect.Resource
import cats.effect.Sync
import wayland4s.core.client.ReceivedFd

extension (fd: ReceivedFd)
  /** Takes ownership on acquisition and lends the descriptor until release. */
  def takeAsResource[F[_]: Sync]: Resource[F, Int] =
    Resource.fromAutoCloseable(Sync[F].delay(fd.take())).map(_.value)
