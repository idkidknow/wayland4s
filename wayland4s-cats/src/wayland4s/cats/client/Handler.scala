package wayland4s.cats.client

import cats.Monoid
import cats.effect.kernel.Poll

final class Handler[F[_]] private[client] (
    private[client] val select: Incoming[F] => Option[Poll[F] => F[Unit]]
) {
  def orElse(other: Handler[F]): Handler[F] =
    new Handler(in => select(in).orElse(other.select(in)))
}

object Handler {
  def empty[F[_]]: Handler[F] = new Handler(_ => None)

  given [F[_]]: Monoid[Handler[F]] with {
    def empty: Handler[F] = Handler.empty
    def combine(x: Handler[F], y: Handler[F]): Handler[F] = x.orElse(y)
  }
}
