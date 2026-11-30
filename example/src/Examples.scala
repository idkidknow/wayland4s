package fs2wl.example

import cats.effect.IO
import cats.effect.IOApp
import fs2wl.client.ClientConnection

object Examples extends IOApp.Simple {
  def run: IO[Unit] =
    ClientConnection.connect[IO]().use(_ => IO.println("Connected to wl_display"))
}
