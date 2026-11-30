package fs2wl.example

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp
import fs2wl.client.*

object Examples extends IOApp {
  private def inspect(connection: ClientConnection[IO]): IO[Unit] = {
    val display = connection.display
    for {
      id <- Proxy.id(display)
      version <- Proxy.version(display)
      _ <- IO.println(s"wl_display id=$id version=$version")
    } yield ()
  }

  def run(args: List[String]): IO[ExitCode] = args match {
    case Nil | List("connect") =>
      ClientConnection.connect[IO]().use(inspect).as(ExitCode.Success)
    case _ =>
      IO.consoleForIO.errorln("Usage: example [connect]").as(ExitCode.Error)
  }
}
