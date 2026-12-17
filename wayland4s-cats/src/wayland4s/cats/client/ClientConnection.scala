package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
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

  /** Borrow the display fd for readiness notification only. */
  def fd: F[Int] = F.delay(toInner.fd)

  def tryFlush: F[ClientConnection.TryFlushResult] = F.delay(toInner.tryFlush())

  private[client] def awaitFailure: F[Unit] =
    awaitReadiness(toInner.pollFailure).flatMap(F.raiseError[Unit])

  /** Reserve a read if the native queue is empty. */
  def prepareRead: Resource[F, Option[PreparedRead[F]]] =
    prepareRead()

  /** Reserve a read only if the native queue and all supplied Scala queues are
   *  empty. Each queue must be open and belong to this connection.
   */
  def prepareRead(
      queues: EventQueue[F]*
  ): Resource[F, Option[PreparedRead[F]]] =
    PreparedRead.reserve[F](toInner.prepareRead(queues.map(_.toInner)*))

  /** Collect native pending events into their respective queues without
   *  invoking application handlers or waiting for input.
   */
  def collectPending: F[Unit] = F.delay(toInner.collectPending())

  /** Collect native pending events or flush, wait for input and read once. This
   *  never invokes application handlers.
   */
  def readOnce: F[Unit] = prepareRead.use(readOrCollect)

  private[client] def readOrCollect(
      reservation: Option[PreparedRead[F]]
  ): F[Unit] =
    reservation match {
      case None => collectPending <* PreparedRead.flush(this)
      case Some(read) => read.awaitReadable(this) *> read.read
    }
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

  /** Each acquisition creates a private queue on the host's display.
   *
   *  The host must keep the supplied `wl_display *` from the same libwayland
   *  valid throughout the resource scope. Send any required protocol
   *  destructors before leaving the scope. Only the host disconnects the
   *  display.
   */
  def unsafeBorrowDisplay[F[_]: Async](
      address: Long
  ): Resource[F, ClientConnection[F]] =
    Resource
      .fromAutoCloseable(
        Async[F].delay(Inner.ClientConnection.unsafeBorrowDisplay(address))
      )
      .map(fromInner[F])

  /** Borrow the connection for the lifetime of its core owner. */
  def fromInner[F[_]: Async](
      connection: Inner.ClientConnection
  ): ClientConnection[F] =
    new ClientConnection(connection)
}
