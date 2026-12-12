package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import wayland4s.cats.client.protocol.WlDisplay
import wayland4s.core.client as Inner

final class ClientConnection[F[_]] private (
    val toInner: Inner.ClientConnection
)(using F: Async[F]) {
  def display: Proxy[F, WlDisplay] = Proxy.fromInner[F](toInner.display)
  def defaultQueue: EventQueue[F] =
    EventQueue.fromInner[F](toInner.defaultQueue)

  def newEventQueue: Resource[F, EventQueue[F]] =
    Resource
      .fromAutoCloseable(F.delay(toInner.newEventQueue()))
      .map(EventQueue.fromInner[F])

  def tryFlush: F[ClientConnection.TryFlushResult] = F.delay(toInner.tryFlush())

  /** Collect native pending events into their respective queues without
   *  invoking application handlers or waiting for input.
   */
  def collectPending: F[Unit] = F.delay(toInner.collectPending())
}

object ClientConnection {
  export Inner.ClientConnection.TryFlushResult

  def connect[F[_]: Async](
      name: Option[String] = None
  ): Resource[F, ClientConnection[F]] =
    Resource
      .fromAutoCloseable(
        Async[F].blocking(Inner.ClientConnection.connect(name))
      )
      .map(fromInner[F])

  /** Borrow the connection for the lifetime of its core owner. */
  def fromInner[F[_]: Async](
      connection: Inner.ClientConnection
  ): ClientConnection[F] =
    new ClientConnection(connection)
}
