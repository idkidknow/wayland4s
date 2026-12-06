package wayland4s.cats

import cats.effect.Async
import cats.effect.Resource
import cats.effect.Sync
import cats.syntax.all.*
import wayland4s.cats.protocol.sync
import wayland4s.core.client.EventQueue as CoreEventQueue
import wayland4s.core.client.Incoming
import wayland4s.core.client.protocol.WlCallback
import wayland4s.core.client.ClientConnection.TryFlushResult

import java.io.IOException
import scala.util.Try

final class EventQueue[F[_]](val underlying: CoreEventQueue)(using F: Sync[F]) {
  def prepareRead: Resource[F, Option[PreparedRead[F]]] =
    Resource
      .make(F.delay(underlying.prepareRead()))(
        _.traverse_(r => F.delay(r.close()))
      )
      .map(
        _.map(r =>
          new PreparedRead(
            r.fd,
            F.blocking(r.readInner()),
            F.blocking(r.read()),
          )
        )
      )

  /** Wait for another reader to collect an event for this queue. */
  def awaitPending: F[Unit] = F.interruptible(underlying.awaitPending())

  private def dispatchScope: Resource[F, Unit] =
    Resource.make(F.delay(underlying.connection.beginDispatch(underlying)))(_ =>
      F.delay(underlying.connection.endDispatch(underlying))
    )

  private def collectPending: F[Unit] =
    F.delay(underlying.connection.collectPending())

  private def nextEvent: Resource[F, Option[Incoming]] =
    Resource
      .make(F.delay(underlying.nextPending()))(entry =>
        F.delay(entry.foreach(_.release()))
      )
      .evalMap(entry => F.delay(entry.map(_.decode())))

  private def drain(dispatcher: Incoming => F[Unit]): F[Int] =
    F.tailRecM(0) { count =>
      nextEvent.use[Either[Int, Int]] {
        case None => F.pure(Right(count))
        case Some(event) => F.defer(dispatcher(event)).as(Left(count + 1))
      }
    }

  def dispatchPending(dispatcher: Incoming => F[Unit]): F[Int] =
    dispatchScope.use(_ => collectPending *> drain(dispatcher))

  private def awaitEvents(using F: Async[F]): F[Unit] = prepareRead.use {
    case None => F.cede *> collectPending
    case Some(r) => awaitReadable(r.fd) *> r.read
  }

  private def blockingTurn(
      dispatcher: Incoming => F[Unit]
  )(using F: Async[F]): F[Int] =
    (collectPending *> drain(dispatcher)).flatMap {
      case 0 => awaitEvents *> drain(dispatcher)
      case count => F.pure(count)
    }

  def blockingDispatch(dispatcher: Incoming => F[Unit])(using
      Async[F]
  ): F[Int] =
    dispatchScope.use(_ => blockingTurn(dispatcher))

  /** Dispatch whole turns until the compositor acknowledges the sync request.
   */
  def roundtrip(dispatcher: Incoming => F[Unit])(using F: Async[F]): F[Unit] =
    dispatchScope.use { _ =>
      localProxy(underlying.connection.display.requests[F].createOn(this).sync)
        .use { callback =>
          F.ref(false).flatMap { done =>
            val turn = blockingTurn {
              case Incoming.From(`callback`, WlCallback.Event.Done(_)) =>
                done.set(true)
              case event => dispatcher(event)
            }
            (turn *> done.get).iterateUntil(identity).void
          }
        }
    }

  private def awaitReadable(fd: Int)(using F: Async[F]): F[Unit] =
    F.tailRecM(()) { _ =>
      F.delay(underlying.connection.tryFlush()).flatMap {
        case TryFlushResult.Err(errno) if !internal.isBrokenPipe(errno) =>
          F.raiseError(new IOException(s"flush failed (errno=$errno)"))
        case result =>
          // After EPIPE the server may still have sent a protocol error.
          val events =
            if (result == TryFlushResult.WouldBlock)
              (internal.POLLIN | internal.POLLOUT).toShort
            else internal.POLLIN
          pollSocket(fd, events)
            .map(readable => if (readable) Right(()) else Left(()))
      }
    }

  private def pollSocket(fd: Int, events: Short)(using
      F: Async[F]
  ): F[Boolean] =
    F.bracket(F.delay(internal.openEventFd())) { wake =>
      F.async[Boolean] { cb =>
        F.delay {
          val thread = new Thread(() =>
            cb(Try(internal.simplePoll(fd, wake, events)).toEither)
          )
          thread.start()
          Some(F.blocking {
            internal.signalEventFd(wake)
            thread.join()
          })
        }
      }
    }(wake => F.delay(internal.closeFd(wake)))
}

final class PreparedRead[F[_]] private[cats] (
    val fd: Int,
    val readInner: F[Unit],
    val read: F[Unit],
)
