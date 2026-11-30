package wayland4s.example

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp
import wayland4s.client.*
import wayland4s.client.protocol.*

import java.io.IOException
import scala.concurrent.duration.*

object Examples extends IOApp {
  private def inspect(connection: ClientConnection[IO]): IO[Unit] = {
    val display = connection.display
    for {
      id <- Proxy.id(display)
      version <- Proxy.version(display)
      _ <- IO.println(s"wl_display id=$id version=$version")
    } yield ()
  }

  private def flush(connection: ClientConnection[IO]): IO[Unit] = {
    import ClientConnection.TryFlushResult.*
    connection.tryFlush.flatMap {
      case Ok(n) => IO.println(s"Flushed $n bytes")
      case WouldBlock => IO.sleep(10.millis) *> flush(connection) // TODO
      case Err(errno) =>
        IO.raiseError(
          new IOException(s"wl_display_flush failed (errno=$errno)")
        )
    }
  }

  private def requestRegistry(connection: ClientConnection[IO]): IO[Unit] =
    Proxy
      .local(connection.display.getRegistry)
      .use { p =>
        Proxy.id(p).flatMap { id =>
          IO.println(s"Allocated wl_registry id=$id")
        } *> flush(connection)
      }

  def run(args: List[String]): IO[ExitCode] = {
    val connection =
      ClientConnection.connect[IO]()
    args match {
      case Nil | List("connect") => connection.use(inspect).as(ExitCode.Success)
      case List("request-registry") =>
        connection.use(requestRegistry).as(ExitCode.Success)
      case List("roundtrip") => connection.use(roundtrip).as(ExitCode.Success)
      case _ =>
        IO.consoleForIO
          .errorln("Usage: example [connect | request-registry | roundtrip]")
          .as(ExitCode.Error)
    }
  }
  private def roundtrip(c: ClientConnection[IO]): IO[Unit] =
    Proxy.local(c.display.sync).use { callback =>
      def next: IO[Unit] = c.blockingDispatch.flatMap { events =>
        if (events.exists(_.target eq callback)) IO.unit else next
      }
      next
    }
}
