package wayland4s.cats.client

import cats.effect.Async
import cats.syntax.all.*
import wayland4s.core.client as Inner

/** A queue's exclusive consumer. Run its operations sequentially. */
final class DispatchSession[F[_]] private[client] (
    inner: Inner.DispatchSession
)(using F: Async[F]) {

  /** Return `false` only for an empty queue. A miss, failure or cancellation
   *  consumes the current event. Handler errors propagate unchanged and later
   *  events stay queued.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if this session
   *      is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or the next event cannot be decoded.
   */
  def dispatchNext(handler: Handler[F]): F[Boolean] =
    F.uncancelable { poll =>
      F.delay(inner.next()).flatMap {
        case None => F.pure(false)
        case Some(raw) =>
          // Install cleanup before selection because a pattern guard can throw.
          val deliver = F.defer {
            handler.select(new Incoming(raw)) match {
              case Some(run) => run(poll)
              case None => F.unit
            }
          }
          F.guarantee(deliver, F.delay(raw.discard())).as(true)
      }
    }

  /** Drain collected events without reading the socket. The count includes
   *  unmatched events.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if this session
   *      is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or an event cannot be decoded.
   */
  def drain(handler: Handler[F]): F[Int] =
    F.tailRecM(0) { count =>
      dispatchNext(handler).map {
        case true => Left(count + 1)
        case false => Right(count)
      }
    }
}
