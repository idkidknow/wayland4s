package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.protocol.WlCallback
import wayland4s.cats.client.protocol.events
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
  def awaitPending: F[Unit] =
    F.async[Unit] { wake =>
      F.delay {
        val registration = toInner.onPending(wake)
        Some(F.delay(registration.close()))
      }
    }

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
        connection.readOrCollect(prepareRead) *> session.drain(handler)
      case count =>
        PreparedRead.flush(connection).as(count)
    }

  /** Handle pending events, or wait for one read turn. Input for other queues
   *  alone may result in a count of zero.
   */
  def dispatch(handler: Handler[F]): F[Int] =
    openDispatch.use(turn(_, handler))

  /** Dispatch whole turns until this queue's sync callback is delivered. */
  def roundtrip(handler: Handler[F]): F[Unit] =
    openDispatch.use { session =>
      connection.display.createOn(this).sync.local.use { callback =>
        F.ref(false).flatMap { done =>
          val ack = callback.events.handle { case WlCallback.Event.Done(_) =>
            done.set(true)
          }
          val step = turn(session, ack.orElse(handler)) *> done.get
          step.iterateUntil(identity).void
        }
      }
    }
}

object EventQueue {

  /** Borrow a registered queue without taking over its lifetime. */
  def fromInner[F[_]: Async](queue: Inner.EventQueue): EventQueue[F] =
    new EventQueue(queue)
}
