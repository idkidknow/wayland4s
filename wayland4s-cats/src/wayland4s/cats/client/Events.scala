package wayland4s.cats.client

import cats.effect.kernel.Poll

/** A pure event selector, usable both as a pattern and as a handler builder.
 *  Matching does not take ownership of any event field.
 */
final class Events[F[_], E] private[client] (
    extract: Incoming[F] => Option[E]
) {
  def unapply(in: Incoming[F]): Option[E] = extract(in)

  def handle(f: E => F[Unit]): Handler[F] =
    handleMasked(poll => e => poll(f(e)))

  /** Leave unmatched cases for the next handler. */
  def collect(f: PartialFunction[E, F[Unit]]): Handler[F] = {
    val select = f.lift
    new Handler(in =>
      extract(in).flatMap(select).map(action => poll => poll(action))
    )
  }

  /** Start masked. Use poll to restore cancellation around interruptible work.
   */
  def handleMasked(f: Poll[F] => E => F[Unit]): Handler[F] =
    new Handler(in => extract(in).map(e => poll => f(poll)(e)))

  /** Start masked. Use poll to restore cancellation around interruptible work.
   */
  def collectMasked(f: PartialFunction[E, Poll[F] => F[Unit]]): Handler[F] = {
    val select = f.lift
    new Handler(in => extract(in).flatMap(select))
  }
}

object Events {
  def all[F[_]]: Events[F, Incoming[F]] = new Events(in => Some(in))
}
