package wayland4s.cats

import cats.effect.Resource
import cats.effect.Sync
import wayland4s.core.client.ClientConnection as CoreClientConnection
import wayland4s.core.client.ClientConnection.TryFlushResult
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlDisplay

final class ClientConnection[F[_]](val underlying: CoreClientConnection)(using
    F: Sync[F]
) {
  val display: Proxy[WlDisplay] = underlying.display
  def tryFlush: F[TryFlushResult] =
    F.delay(underlying.tryFlush())
  val defaultQueue: EventQueue[F] = new EventQueue(underlying.defaultQueue)
  def prepareRead: Resource[F, Option[PreparedRead[F]]] =
    defaultQueue.prepareRead
  def newEventQueue: Resource[F, EventQueue[F]] =
    Resource
      .fromAutoCloseable(F.delay(underlying.newEventQueue()))
      .map(new EventQueue(_))
}

object ClientConnection {
  def connect[F[_]: Sync](
      name: Option[String] = None
  ): Resource[F, ClientConnection[F]] =
    Resource
      .fromAutoCloseable(Sync[F].blocking(CoreClientConnection.connect(name)))
      .map(new ClientConnection(_))
}
