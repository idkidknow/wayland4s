package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.ClientConnection.TryFlushResult
import wayland4s.cats.internal
import wayland4s.core.client as Inner

import scala.util.Try

/** A single read reservation. After polling fd for input, call one read method
 *  at most once. Release the reservation before running application handlers.
 */
final class PreparedRead[F[_]] private (inner: Inner.PreparedRead)(using
    F: Async[F]
) {
  val fd: Int = inner.fd

  /** Read into the native queue. Call collectPending separately. */
  def readInner: F[Unit] = F.blocking(inner.readInner())

  /** Read and collect events into the senders' Scala queues. */
  def read: F[Unit] = F.blocking(inner.read())

  private[client] def awaitReadable(connection: ClientConnection[F]): F[Unit] =
    F.race(connection.awaitFailure, waitForInput(connection)).void

  private def waitForInput(connection: ClientConnection[F]): F[Unit] =
    F.tailRecM(()) { _ =>
      PreparedRead.flush(connection).flatMap { result =>
        val events =
          if (result == TryFlushResult.WouldBlock)
            (internal.POLLIN | internal.POLLOUT).toShort
          else internal.POLLIN
        pollSocket(events)
          .map(readable => if (readable) Right(()) else Left(()))
      }
    }

  private def pollSocket(events: Short): F[Boolean] =
    F.bracket(F.delay(internal.openEventFd())) { wake =>
      F.async[Boolean] { complete =>
        F.delay {
          val thread = new Thread(() =>
            complete(Try(internal.simplePoll(fd, wake, events)).toEither)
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

private[client] object PreparedRead {
  def reserve[F[_]](
      prepare: => Option[Inner.PreparedRead]
  )(using F: Async[F]): Resource[F, Option[PreparedRead[F]]] =
    Resource
      .make(F.delay(prepare))(_.traverse_(r => F.delay(r.close())))
      .map(_.map(new PreparedRead(_)))

  def flush[F[_]](
      connection: ClientConnection[F]
  )(using F: Async[F]): F[TryFlushResult] =
    connection.tryFlush.flatMap {
      case TryFlushResult.Err(cause) => F.raiseError(cause)
      case result => F.pure(result)
    }
}
