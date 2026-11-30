package fs2wl.client

import cats.effect.Async
import cats.effect.Resource
import fs2.Stream
import fs2wl.internal

import java.io.IOException

final class ClientConnection[F[_]] private (
    displayPtr: internal.ClientDisplay
) {
  def display[I](interface: ClientInterface[I]): Proxy[F, I] = ???
  def events: Stream[F, Incoming[F]] = ???

  private def disconnect(): Unit = internal.wl_display_disconnect(displayPtr)
}

object ClientConnection {
  def connect[F[_]: Async](
      name: Option[String] = None
  ): Resource[F, ClientConnection[F]] =
    Resource.make(Async[F].blocking {
      internal
        .wl_display_connect(name.orNull)
        .fold(
          errno =>
            throw new IOException(s"wl_display_connect failed (errno=$errno)"),
          display => new ClientConnection[F](display),
        )
    })(c => Async[F].blocking(c.disconnect()))
}
