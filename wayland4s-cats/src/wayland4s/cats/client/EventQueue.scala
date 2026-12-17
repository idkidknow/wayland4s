package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.protocol.sync
import wayland4s.core.client as Inner

final class EventQueue[F[_]] private (val toInner: Inner.EventQueue)(using
    F: Async[F]
) {
  private val connection = ClientConnection.fromInner[F](toInner.connection)

  /** Yield `None` if this queue or the native queue has pending events.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the queue or
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or read preparation fails.
   */
  def prepareRead: Resource[F, Option[PreparedRead[F]]] =
    PreparedRead.reserve[F](toInner.prepareRead())

  /** Wait for pending events without reading the socket. Another consumer may
   *  take them before the next dispatch.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the queue or
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def awaitPending: F[Unit] = awaitReadiness(toInner.pollPending)

  /** Reserve exclusive dispatch for the resource scope.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the queue or
   *      connection is closed or the queue is already dispatching.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def openDispatch: Resource[F, DispatchSession[F]] =
    Resource
      .make(F.delay(toInner.openDispatch()))(session =>
        F.delay(session.close())
      )
      .map(new DispatchSession(_))

  /** Drain pending events without reading or flushing the socket. Count every
   *  delivery, including unmatched events. Handler errors propagate unchanged.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the queue or
   *      connection is closed or the queue is already dispatching.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or collecting or decoding events fails.
   */
  def dispatchPending(handler: Handler[F]): F[Int] =
    openDispatch.use { session =>
      connection.collectPending *> session.drain(handler)
    }

  private def turn(session: DispatchSession[F], handler: Handler[F]): F[Int] =
    (connection.collectPending *> session.drain(handler)).flatMap {
      case 0 =>
        prepareRead.use(connection.readOrCollect) *> session.drain(handler)
      case count =>
        PreparedRead.flush(connection).as(count)
    }

  /** Dispatch pending events or wait for one read. The count includes misses
   *  and can be zero when only other queues receive events.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the queue or
   *      connection is closed or the queue is already dispatching.
   *    - [[wayland4s.core.client.ClientException.OperationFailed]] if flushing
   *      or polling fails.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or fails during dispatch.
   */
  def dispatch(handler: Handler[F]): F[Int] =
    openDispatch.use(turn(_, handler))

  /** Dispatch until the server replies to a sync request, then drain this queue
   *  once more. The handler never receives the reply.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the queue or
   *      connection is closed or the queue is already dispatching.
   *    - [[wayland4s.core.client.ClientException.OperationFailed]] if creating
   *      the sync callback, flushing or polling fails.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or fails during the roundtrip.
   */
  def roundtrip(handler: Handler[F]): F[Unit] = {
    val resources = for {
      session <- openDispatch
      replies <- connection.newEventQueue
      reply <- replies.openDispatch
      _ <- connection.display.createOn(replies).sync.local
    } yield (session, replies, reply)

    resources.use { (session, replies, reply) =>
      val read =
        connection.prepareRead(this, replies).use(connection.readOrCollect)
      val step = connection.collectPending *> session.drain(handler) *>
        reply.dispatchNext(Handler.empty).flatMap {
          case true => F.pure(true)
          case false => read.as(false)
        }
      // Another reader may have collected user events just before the reply.
      step.iterateUntil(identity) *> session.drain(handler).void
    }
  }
}

object EventQueue {

  /** Borrow a registered queue without taking over its lifetime. */
  def fromInner[F[_]: Async](queue: Inner.EventQueue): EventQueue[F] =
    new EventQueue(queue)
}
