package wayland4s.examples

import cats.effect.IO
import cats.effect.IOApp
import cps.await
import cps.monads.catsEffect.asyncScope
import cps.monads.catsEffect.given
import wayland4s.cats.client.*
import wayland4s.cats.client.protocol.*
import wayland4s.egl.cats.EglWindow
import wayland4s.protocols.cats.client.xdg.shell.*

object Triangle extends IOApp.Simple {
  private type Size = (width: Int, height: Int)

  private final case class WindowState(
      size: Size = (640, 480),
      pending: Size = (0, 0),
      redraw: Boolean = false,
      closed: Boolean = false,
  ) {
    def configure: WindowState = {
      val (w, h) = pending
      val next = (if (w > 0) w else size.width, if (h > 0) h else size.height)
      copy(size = next, redraw = true)
    }
  }

  def run: IO[Unit] = showWindow.evalOn(MainThread)

  private def showWindow: IO[Unit] = asyncScope[IO] {
    val connection = ClientConnection.connect[IO]().await
    val registry = connection.display.getRegistry.local.await
    val queue = connection.defaultQueue
    var globals = Map.empty[String, Int]
    queue
      .roundtrip(registry.events.collect {
        case WlRegistry.Event.Global(name, interface, _) =>
          IO { globals += interface -> name }
        case WlRegistry.Event.GlobalRemove(name) =>
          IO { globals = globals.filterNot(_._2 == name) }
      })
      .await
    def bind[I](interface: Interface[I]): Creation[IO, I] = {
      val name = globals.getOrElse(
        interface.name,
        sys.error(s"Compositor did not advertise ${interface.name}"),
      )
      registry.bind(name, interface, 1)
    }

    val compositor = bind(WlCompositor).local.await
    val wm = bind(XdgWmBase).resource(_.destroy).await
    val surface = compositor.createSurface.resource(_.destroy).await
    val xdg = wm.getXdgSurface(surface).resource(_.destroy).await
    val top = xdg.getToplevel.resource(_.destroy).await

    top.setAppId("wayland4s.examples.triangle").await
    top.setTitle("Triangle").await
    // The initial empty commit asks the compositor to configure the window.
    surface.commit.await

    val state = IO.ref(WindowState()).await
    val handler = Events.all[IO].collect {
      case wm.events(XdgWmBase.Event.Ping(serial)) => wm.pong(serial)
      case top.events(XdgToplevel.Event.Close()) =>
        state.update(_.copy(closed = true))
      case top.events(XdgToplevel.Event.Configure(w, h, _)) =>
        state.update(_.copy(pending = (w, h)))
      case xdg.events(XdgSurface.Event.Configure(serial)) =>
        xdg.ackConfigure(serial) *> state.update(_.configure)
    }

    // Consume one redraw per dispatch batch. Close takes precedence.
    val dispatch =
      queue.dispatch(handler) *> state.getAndUpdate(_.copy(redraw = false))
    val nextSize: IO[Option[Size]] = dispatch
      .iterateUntil(s => s.closed || s.redraw)
      .map(s => Option.unless(s.closed)(s.size))

    nextSize.await match {
      case None => ()
      case Some(initial) =>
        val window =
          EglWindow.create(surface, initial.width, initial.height).await
        val displayPtr = connection.display.unsafeAddress.await
        val windowPtr = window.unsafeAddress.await
        val egl = EglSession.open(displayPtr, windowPtr).await
        IO(Renderer.init()).await

        def draw(size: Size): IO[Unit] = IO {
          Renderer.draw(size.width, size.height)
          egl.swapBuffers()
        }

        def loop(size: Size): IO[Unit] =
          draw(size) *> nextSize.flatMap {
            case None => IO.unit
            case Some(next) =>
              window.resize(next.width, next.height) *> loop(next)
          }

        loop(initial).await
    }
  }
}
