package wayland4s.examples

import cats.effect.IO
import cats.effect.IOApp
import wayland4s.cats.client.ClientConnection
import wayland4s.cats.client.protocol.*

object ShmFormats extends IOApp.Simple {
  def run: IO[Unit] = ClientConnection.connect[IO]().use { c =>
    c.display.getRegistry.managed.use { registry =>
      for {
        names <- IO.ref(Vector.empty[Int])
        _ <- c.defaultQueue.roundtrip(registry.events.collect {
          case WlRegistry.Event.Global(name, WlShm.name, _) =>
            names.update(_ :+ name)
          case WlRegistry.Event.GlobalRemove(name) =>
            names.update(_.filterNot(_ == name))
        })
        available <- names.get
        name <- IO.fromOption(available.headOption)(
          new NoSuchElementException("Compositor did not advertise wl_shm")
        )
        _ <- registry.bind(name, WlShm, 1).managed.use { shm =>
          c.defaultQueue.roundtrip(shm.events.handle {
            case WlShm.Event.Format(format) =>
              val label = format match {
                case WlShm.Format.Argb8888 => "ARGB8888"
                case WlShm.Format.Xrgb8888 => "XRGB8888"
                case _ =>
                  (0 until 4)
                    .map(i => ((format.bits >>> (8 * i)) & 0xff).toChar)
                    .mkString
              }
              IO.println(f"0x${format.bits}%08x  $label")
          })
        }
      } yield ()
    }
  }
}
