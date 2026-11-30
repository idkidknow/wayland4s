package fs2wl.client

import cats.effect.Async
import cats.effect.Resource
import fs2.Stream

final class ClientConnection[F[_]] private () {
  def display[I](interface: ClientInterface[I]): Proxy[F, I] = ???
  def events: Stream[F, Incoming[F]] = ???
}

object ClientConnection {
  def connect[F[_]: Async](): Resource[F, ClientConnection[F]] = ???
}
