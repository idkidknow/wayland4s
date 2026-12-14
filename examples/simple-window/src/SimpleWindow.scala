package wayland4s.examples

import cats.effect.IO
import cats.effect.IOApp
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.*
import wayland4s.cats.client.protocol.*
import wayland4s.protocols.cats.client.xdg.shell.*

import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path

object SimpleWindow extends IOApp.Simple {
  private final class Canvas(val width: Int, val height: Int) {
    val stride = Math.multiplyExact(width, 4)
    val length = Math.multiplyExact(stride, height)
    private val pixels = new Array[Byte](length)
    private val row = new Array[Byte](stride)

    def resized(w: Int, h: Int): Canvas = {
      val nextWidth = if (w > 0) w else width
      val nextHeight = if (h > 0) h else height
      if (nextWidth == width && nextHeight == height) this
      else new Canvas(nextWidth, nextHeight)
    }

    def render(time: Double): Array[Byte] = {
      def channel(phase: Double): Byte =
        math.round(127.5 * (1.0 + math.cos(time + phase))).toByte

      for (x <- 0 until width) {
        val u = (x + 0.5) / width
        row(4 * x) = channel(u + 4)
        row(4 * x + 2) = channel(u)
        row(4 * x + 3) = 0xff.toByte
      }
      for (y <- 0 until height) {
        val v = 1.0 - (y + 0.5) / height
        val green = channel(v + 2)
        if (green != row(1)) {
          for (x <- 0 until width) row(4 * x + 1) = green
        }
        System.arraycopy(row, 0, pixels, y * stride, stride)
      }
      pixels
    }
  }

  private def draw(
      shm: Proxy[IO, WlShm],
      surface: Proxy[IO, WlSurface],
      canvas: Canvas,
      time: Double,
  ): IO[Unit] = {
    import canvas.*
    val buffer = for {
      fd <- Resource.make(IO.blocking {
        val fd = MemFd.create()
        if (fd < 0) throw new IOException("memfd_create failed")
        fd
      })(fd => IO.blocking(MemFd.close(fd)))
      _ <- Resource.eval(IO.blocking {
        Files.write(Path.of(s"/proc/self/fd/$fd"), render(time))
      })
      pool <- shm.createPool(fd, length).resource(_.destroy)
      buf <- pool
        .createBuffer(0, width, height, stride, WlShm.Format.Xrgb8888)
        .resource(_.destroy)
    } yield buf

    // Each commit has fresh, immutable storage. The compositor keeps its own fd.
    buffer.use { buf =>
      for {
        _ <- surface.attach(Some(buf), 0, 0)
        _ <- surface.damage(0, 0, width, height)
        _ <- surface.commit
      } yield ()
    }
  }

  def run: IO[Unit] = ClientConnection.connect[IO]().use(runExample)

  private def runExample(c: ClientConnection[IO]): IO[Unit] =
    c.display.getRegistry.local.use { registry =>
      val required = Set(WlCompositor.name, WlShm.name, XdgWmBase.name)
      val objects = for {
        globals <- Resource.eval(IO.ref(Vector.empty[WlRegistry.Event.Global]))
        _ <- Resource.eval(c.defaultQueue.roundtrip(registry.events.collect {
          case g: WlRegistry.Event.Global if required(g.interface) =>
            globals.update(_ :+ g)
          case WlRegistry.Event.GlobalRemove(name) =>
            globals.update(_.filterNot(_.name == name))
        }))
        (compositorName, shmName, wmName) <- Resource.eval(globals.get.flatMap {
          available =>
            def find(interface: String): IO[Int] =
              IO.fromOption(
                available.find(_.interface == interface).map(_.name)
              )(
                new NoSuchElementException(
                  s"Compositor did not advertise $interface"
                )
              )
            (
              find(WlCompositor.name),
              find(WlShm.name),
              find(XdgWmBase.name),
            ).tupled
        })
        compositor <- registry.bind(compositorName, WlCompositor, 1).local
        shm <- registry.bind(shmName, WlShm, 1).local
        wm <- registry.bind(wmName, XdgWmBase, 1).resource(_.destroy)
        surface <- compositor.createSurface.resource(_.destroy)
        xdg <- wm.getXdgSurface(surface).resource(_.destroy)
        top <- xdg.getToplevel.resource(_.destroy)
      } yield (shm, wm, surface, xdg, top)

      objects.use { (shm, wm, surface, xdg, top) =>
        val queue = c.defaultQueue
        for {
          canvas <- IO.ref(new Canvas(420, 280))
          pendingSize <- IO.ref((0, 0))
          running <- IO.ref(true)
          redraw <- IO.ref(false)
          _ <- top.setAppId("wayland4s.examples.simple-window")
          _ <- top.setTitle("wayland4s example")
          _ <- surface.commit
          handler = Events.all[IO].collectMasked {
            case wm.events(XdgWmBase.Event.Ping(serial)) =>
              _ => wm.pong(serial)
            case top.events(XdgToplevel.Event.Close()) =>
              _ => running.set(false)
            case top.events(XdgToplevel.Event.Configure(w, h, _)) =>
              _ => pendingSize.set((w, h))
            case xdg.events(XdgSurface.Event.Configure(serial)) =>
              _ =>
                // A frame callback can arrive before the configure sequence ends.
                for {
                  (w, h) <- pendingSize.get
                  _ <- canvas.update(_.resized(w, h))
                  _ <- xdg.ackConfigure(serial)
                  _ <- redraw.set(true)
                } yield ()
          }
          awaitRedraw = (events: Handler[IO]) =>
            queue
              .dispatch(events)
              .whileM_(
                (running.get, redraw.get).mapN((open, ready) => open && !ready)
              )
          _ <- awaitRedraw(handler)
          start <- IO.monotonic
          _ <- surface.frame.local
            .use { callback =>
              val tick = callback.events.handle {
                case WlCallback.Event.Done(_) =>
                  redraw.set(true)
              }
              for {
                _ <- redraw.set(false)
                current <- canvas.get
                now <- IO.monotonic
                _ <- draw(shm, surface, current, (now - start).toNanos / 1e9)
                _ <- awaitRedraw(handler.orElse(tick))
              } yield ()
            }
            .whileM_(running.get)
        } yield ()
      }
    }
}
