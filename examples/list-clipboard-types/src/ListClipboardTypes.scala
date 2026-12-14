package wayland4s.examples

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.client.ClientConnection
import wayland4s.cats.client.ObjectRef
import wayland4s.cats.client.Proxy
import wayland4s.cats.client.protocol.*
import wayland4s.protocols.cats.client.ext.data_control.v1.*
import wayland4s.protocols.cats.client.ext.data_control.v1.ExtDataControlDeviceV1.Event.*
import wayland4s.protocols.cats.client.ext.data_control.v1.ExtDataControlOfferV1.Event.Offer

import java.io.IOException

object ListClipboardTypes extends IOApp {
  private type OfferProxy = Proxy[IO, ExtDataControlOfferV1]

  def run(args: List[String]): IO[ExitCode] = {
    val session = for {
      c <- ClientConnection.connect[IO]()
      registry <- c.display.getRegistry.local
      globals <- Resource.eval(IO.ref(Vector.empty[WlRegistry.Event.Global]))
      _ <- Resource.eval(c.defaultQueue.roundtrip(registry.events.collect {
        case g: WlRegistry.Event.Global
            if g.interface == WlSeat.name || g.interface == ExtDataControlManagerV1.name =>
          globals.update(_ :+ g)
        case WlRegistry.Event.GlobalRemove(name) =>
          globals.update(_.filterNot(_.name == name))
      }))
      (seatName, managerName) <- Resource.eval(globals.get.flatMap {
        available =>
          def find(interface: String): IO[Int] =
            IO.fromOption(available.find(_.interface == interface).map(_.name))(
              new NoSuchElementException(
                s"Compositor did not advertise $interface"
              )
            )
          (find(WlSeat.name), find(ExtDataControlManagerV1.name)).tupled
      })
      seat <- registry.bind(seatName, WlSeat, 1).local
      manager <- registry
        .bind(managerName, ExtDataControlManagerV1, 1)
        .resource(_.destroy)
      device <- manager.getDataDevice(seat).resource(_.destroy)
      // An offer may still be waiting for its selection when dispatch exits.
      pending <- Resource.make(IO.ref(Map.empty[OfferProxy, Vector[String]]))(
        _.get.flatMap(_.keys.toList.traverse_(_.destroy))
      )
    } yield (c, device, pending)

    session
      .use { (c, device, pending) =>
        def finish(offer: ObjectRef[OfferProxy]): IO[Vector[String]] =
          offer match {
            case ObjectRef.Known(p) =>
              pending.modify(all => (all - p, all.get(p))).flatMap {
                case Some(types) => p.destroy.as(types)
                case None => IO.pure(Vector.empty)
              }
            case ObjectRef.Foreign(_) | ObjectRef.Missing =>
              IO.pure(Vector.empty)
          }

        for {
          selection <- IO.ref(Option.empty[Vector[String]])
          // Keep ownership changes masked from delivery through registration
          // or destruction. Each offer sends its own MIME type events.
          announcements = device.events.handleMasked { _ => event =>
            event match {
              case DataOffer(offer) =>
                pending.update(_.updated(offer, Vector.empty))
              case PrimarySelection(offer) => finish(offer).void
              case Selection(offer) =>
                finish(offer).flatMap(types =>
                  selection.update(_.orElse(Some(types)))
                )
              case Finished() =>
                selection.get.flatMap(first =>
                  IO.raiseWhen(first.isEmpty)(
                    new IOException(
                      "Data control device finished before announcing the clipboard"
                    )
                  )
                )
            }
          }
          types = ExtDataControlOfferV1.events[IO].handle {
            case (sender, Offer(mimeType)) =>
              pending.update(_.updatedWith(sender)(_.map(_ :+ mimeType)))
          }
          _ <- c.defaultQueue.roundtrip(announcements.orElse(types))
          result <- selection.get.flatMap(
            IO.fromOption(_)(
              new IOException(
                "No initial clipboard selection from the compositor"
              )
            )
          )
        } yield result
      }
      .flatMap(_.traverse_(IO.println))
      .as(ExitCode.Success)
      .recoverWith { case e @ (_: IOException | _: NoSuchElementException) =>
        IO.consoleForIO
          .errorln(s"list-clipboard-types: ${e.getMessage}")
          .as(ExitCode.Error)
      }
  }
}
