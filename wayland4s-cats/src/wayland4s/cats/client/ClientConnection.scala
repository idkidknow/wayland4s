package wayland4s.cats.client

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.protocol.WlDisplay
import wayland4s.core.client as Inner

export Inner.ClientException

final class ClientConnection[F[_]] private (
    val toInner: Inner.ClientConnection
)(using F: Async[F]) {
  def display: Proxy[F, WlDisplay] = Proxy.fromInner[F](toInner.display)
  def defaultQueue: EventQueue[F] =
    EventQueue.fromInner[F](toInner.defaultQueue)

  /** Finish dispatch and release the queue's proxies before leaving its scope.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def newEventQueue: Resource[F, EventQueue[F]] =
    Resource
      .fromAutoCloseable(F.delay(toInner.newEventQueue()))
      .map(EventQueue.fromInner[F])

  /** Borrow the display fd for polling only.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed.
   */
  def fd: F[Int] = F.delay(toInner.fd)

  /** Flush without waiting. Client errors arrive in `TryFlushResult.Err`. After
   *  `BrokenPipe`, read to obtain any pending protocol error.
   */
  def tryFlush: F[ClientConnection.TryFlushResult] = F.delay(toInner.tryFlush())

  private[client] def awaitFailure: F[Unit] =
    awaitReadiness(toInner.pollFailure).flatMap(F.raiseError[Unit])

  /** Yield `None` if the native queue has events. Scala queues are ignored.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or read preparation fails.
   */
  def prepareRead: Resource[F, Option[PreparedRead[F]]] =
    prepareRead()

  /** Yield `None` if the native queue or any supplied Scala queue has events.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidArgument]] if any queue
   *      belongs to another connection.
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      connection or any supplied queue is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or read preparation fails.
   */
  def prepareRead(
      queues: EventQueue[F]*
  ): Resource[F, Option[PreparedRead[F]]] =
    PreparedRead.reserve[F](toInner.prepareRead(queues.map(_.toInner)*))

  /** Route pending events to their senders' queues without reading the socket
   *  or running handlers.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or native dispatch or event capture fails.
   */
  def collectPending: F[Unit] = F.delay(toInner.collectPending())

  /** Collect pending events or wait for one read. Flush outgoing requests in
   *  either case. Handlers run separately.
   *
   *  The effect can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidState]] if the
   *      connection is closed.
   *    - [[wayland4s.core.client.ClientException.OperationFailed]] if flushing
   *      or polling fails.
   *    - [[wayland4s.core.client.ClientException.ConnectionFailure]] if the
   *      connection has failed or fails during the operation.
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

  /** Connect to a named display or the default display. Finish reads and
   *  dispatches before leaving the scope.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidArgument]] if the
   *      display name contains an embedded NUL.
   *    - [[wayland4s.core.client.ClientException.OperationFailed]] if
   *      connection setup fails.
   */
  def connect[F[_]: Async](
      name: Option[String] = None
  ): Resource[F, ClientConnection[F]] =
    Resource
      .fromAutoCloseable(
        Async[F].blocking(Inner.ClientConnection.connect(name))
      )
      .map(fromInner[F])

  /** Each acquisition creates a private queue on a borrowed `wl_display *` from
   *  the same libwayland. The host keeps the display alive throughout the
   *  scope. Only the host disconnects it. Send required destructors before
   *  leaving the scope.
   *
   *  Acquisition can fail with
   *    - [[wayland4s.core.client.ClientException.InvalidArgument]] if the
   *      address is zero.
   *    - [[wayland4s.core.client.ClientException.OperationFailed]] if binding
   *      setup fails.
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
