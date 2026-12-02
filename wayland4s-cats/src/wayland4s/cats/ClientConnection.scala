package wayland4s.cats

import cats.effect.Async
import cats.effect.Resource
import cats.effect.Sync
import cats.syntax.all.*
import wayland4s.core.client.ClientConnection as CoreClientConnection
import wayland4s.core.client.ClientConnection.TryFlushResult
import wayland4s.core.client.EventBatch
import wayland4s.core.client.PreparedRead
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlDisplay

import java.io.IOException
import scala.util.Try

final class ClientConnection[F[_]](val underlying: CoreClientConnection)(using
    F: Sync[F]
) {
  val display: Proxy[WlDisplay] = underlying.display
  def tryFlush: F[TryFlushResult] =
    F.delay(underlying.tryFlush())
  def dispatchPending: Resource[F, EventBatch] =
    Resource.fromAutoCloseable(F.delay(underlying.dispatchPending()))

  def prepareRead: Resource[F, Option[PreparedRead]] =
    Resource.make(F.delay(underlying.prepareRead()))(
      _.traverse_(r => F.delay(r.close()))
    )

  /** Return pending events immediately, or dispatch once more after trying to
   *  read.
   */
  def blockingDispatch(using F: Async[F]): Resource[F, EventBatch] =
    Resource.makeFull[F, EventBatch] { poll =>
      F.delay(underlying.dispatchPending()).flatMap { batch =>
        if (batch.events.nonEmpty) F.pure(batch)
        else
          F.delay(batch.close()) *>
            prepareRead.use {
              case None => F.unit
              case Some(r) => poll(awaitReadable(r.fd)) *> F.blocking(r.read())
            } *> F.delay(underlying.dispatchPending())
      }
    }(batch => F.blocking(batch.close()))

  private def awaitReadable(fd: Int)(using F: Async[F]): F[Unit] =
    F.tailRecM(()) { _ =>
      tryFlush.flatMap {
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

object ClientConnection {
  def connect[F[_]: Sync](
      name: Option[String] = None
  ): Resource[F, ClientConnection[F]] =
    Resource
      .fromAutoCloseable(Sync[F].blocking(CoreClientConnection.connect(name)))
      .map(new ClientConnection(_))
}
