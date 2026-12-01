package fs2wl.example

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp
import cats.effect.Resource
import fs2wl.client.*
import fs2wl.client.protocol.*

object Examples extends IOApp {
  private def inspect(connection: ClientConnection[IO]): IO[Unit] = {
    val display = connection.display
    for {
      id <- Proxy.id(display)
      version <- Proxy.version(display)
      _ <- IO.println(s"wl_display id=$id version=$version")
    } yield ()
  }

  private def requestRegistry(connection: ClientConnection[IO]): IO[Unit] =
    Resource
      .make(connection.display.getRegistry)(p => Proxy.destroyLocal(p))
      .use { p =>
        Proxy.id(p).flatMap(id => IO.println(s"Allocated wl_registry id=$id"))
      }

  def run(args: List[String]): IO[ExitCode] = {
    val connection =
      ClientConnection.connect[IO]()
    args match {
      case Nil | List("connect") => connection.use(inspect).as(ExitCode.Success)
      case List("request-registry") =>
        connection.use(requestRegistry).as(ExitCode.Success)
      case _ =>
        IO.consoleForIO
          .errorln("Usage: example [connect | request-registry]")
          .as(ExitCode.Error)
    }
  }
}
