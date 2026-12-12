package wayland4s.cats.client

import cats.effect.Async
import cats.syntax.all.*
import wayland4s.core.client as Inner

/** A queue's exclusive consumer. Run its operations sequentially. */
final class DispatchSession[F[_]] private[client] (
    inner: Inner.DispatchSession
)(using F: Async[F]) {

  /** False only when the queue was empty. An event is consumed even if it was
   *  unmatched or its handler failed or was canceled.
   */
  def dispatchNext(handler: Handler[F]): F[Boolean] =
    F.uncancelable { poll =>
      F.delay(inner.next()).flatMap {
        case None => F.pure(false)
        case Some(raw) =>
          // Protect even view construction, guards and the handler's first
          // application. Only the chosen handler may restore cancellation.
          val deliver = F.defer {
            handler.select(new Incoming(raw)) match {
              case Some(run) => run(poll)
              case None => F.unit
            }
          }
          F.guarantee(deliver, F.delay(raw.discard())).as(true)
      }
    }

  /** Consume already collected events without reading the socket. */
  def drain(handler: Handler[F]): F[Int] =
    F.tailRecM(0) { count =>
      dispatchNext(handler).map {
        case true => Left(count + 1)
        case false => Right(count)
      }
    }
}
