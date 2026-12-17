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

  /** Reserve a read only when both this queue and the native queue are empty.
   */
  def prepareRead: Resource[F, Option[PreparedRead[F]]] =
    PreparedRead.reserve[F](toInner.prepareRead())

  /** Wait for a reader to collect events for this queue. */
  def awaitPending: F[Unit] = awaitReadiness(toInner.pollPending)

  /** Reserve the queue for one consumer across successive deliveries. */
  def openDispatch: Resource[F, DispatchSession[F]] =
    Resource
      .make(F.delay(toInner.openDispatch()))(session =>
        F.delay(session.close())
      )
      .map(new DispatchSession(_))

  /** Collect pending events and drain this queue, without reading the socket.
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

  /** Handle pending events, or wait for one read turn. Input for other queues
   *  alone may result in a count of zero.
   */
  def dispatch(handler: Handler[F]): F[Int] =
    openDispatch.use(turn(_, handler))

  /** Dispatch this queue until the server replies to a sync request. */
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
