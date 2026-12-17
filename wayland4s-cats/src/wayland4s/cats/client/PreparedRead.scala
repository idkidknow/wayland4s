package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.ClientConnection.TryFlushResult
import wayland4s.core.client as Inner

import scala.util.Try

/** Poll the borrowed `fd` for input, then read at most once. Leave the resource
 *  scope before running handlers. Release cancels an unused read.
 */
final class PreparedRead[F[_]] private (inner: Inner.PreparedRead)(using
    F: Async[F]
) {
  val fd: Int = inner.fd

  /** Read into the native queue. Call [[ClientConnection.collectPending]]
   *  separately to route events to Scala queues.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if this
   *      reservation was read or closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or reading events fails.
   */
  def readInner: F[Unit] = F.blocking(inner.readInner())

  /** Read and route events to their senders' Scala queues.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if this
   *      reservation was read or closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or reading or collecting events fails.
   */
  def read: F[Unit] = F.blocking(inner.read())

  private[client] def awaitReadable(connection: ClientConnection[F]): F[Unit] =
    F.race(connection.awaitFailure, waitForInput(connection)).void

  private def waitForInput(connection: ClientConnection[F]): F[Unit] =
    F.tailRecM(()) { _ =>
      PreparedRead.flush(connection).flatMap { result =>
        pollSocket(watchWritable = result == TryFlushResult.WouldBlock)
          .map(readable => if (readable) Right(()) else Left(()))
      }
    }

  private def pollSocket(watchWritable: Boolean): F[Boolean] =
    F.bracket(F.delay(new Inner.SocketPoll(fd, watchWritable))) { poll =>
      F.async[Boolean] { complete =>
        F.delay {
          val thread =
            new Thread(() => complete(Try(poll.awaitReadable()).toEither))
          thread.start()
          Some(F.blocking {
            poll.wake()
            thread.join()
          })
        }
      }
    }(poll => F.delay(poll.close()))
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
