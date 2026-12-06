package wayland4s.example

import cats.effect.IO
import cats.effect.IOApp
import cats.effect.Resource
import cats.syntax.all.*
import wayland4s.cats.ClientConnection
import wayland4s.cats.EventQueue
import wayland4s.cats.localProxy
import wayland4s.cats.protocol.getRegistry
import wayland4s.cats.protocol.release
import wayland4s.cats.protocol.bind
import wayland4s.cats.requests
import wayland4s.core.client.Incoming
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlOutput
import wayland4s.core.client.protocol.WlOutput.Event
import wayland4s.core.client.protocol.WlRegistry
import wayland4s.core.client.protocol.WlRegistry.Event.Global
import wayland4s.core.client.protocol.WlRegistry.Event.GlobalRemove

object OutputMonitor extends IOApp.Simple {
  def run: IO[Unit] = {
    val session = for {
      connection <- ClientConnection.connect[IO]()
      main = connection.defaultQueue
      query <- connection.newEventQueue
      registry <- localProxy(
        connection.display.requests[IO].getRegistry
      )
    } yield (main, query, registry)

    session.use { (main, query, registry) =>
      IO.ref(Set.empty[Int]).flatMap { outputs =>
        main.blockingDispatch {
          case Incoming.From(
                `registry`,
                Global(name, WlOutput.name, version),
              ) =>
            outputs.update(_ + name) *>
              IO.println(s"Output ${Integer.toUnsignedString(name)} added") *>
              queryOutput(registry, query, name, version).flatMap(IO.println)
          case Incoming.From(`registry`, GlobalRemove(name)) =>
            outputs
              .modify(known => (known - name, known.contains(name)))
              .flatMap { removed =>
                IO.println(s"Output ${Integer.toUnsignedString(name)} removed")
                  .whenA(removed)
              }
          case _ => IO.unit
        }.foreverM
      }
    }
  }

  private def queryOutput(
      registry: Proxy[WlRegistry],
      query: EventQueue[IO],
      name: Int,
      advertisedVersion: Int,
  ): IO[String] = {
    val version = Integer
      .toUnsignedLong(advertisedVersion)
      .min(WlOutput.version.toLong)
      .toInt
    val output = Resource.make(
      registry.requests[IO].createOn(query).bind(name, WlOutput, version)
    ) { p =>
      if (version >= 3) p.requests[IO].release else p.requests[IO].destroyLocal
    }
    output.use { sender =>
      for {
        lines <- IO.ref(Vector.empty[String])
        _ <- query.roundtrip {
          case Incoming.From(`sender`, event: Event) =>
            describe(event).traverse_(line => lines.update(_ :+ line))
          case _ => IO.unit
        }
        details <- lines.get
      } yield
        if (details.isEmpty) "  No output details received"
        else details.map("  " + _).mkString("\n")
    }
  }

  private def describe(event: Event): Option[String] = event match {
    case Event.Geometry(x, y, width, height, _, make, model, _) =>
      Some(s"$make $model, $width × $height mm at ($x, $y)")
    case Event.Mode(flags, width, height, refresh) =>
      val rate = if (refresh > 0) f" @ ${refresh / 1000.0}%.3f Hz" else ""
      val current =
        if (flags.contains(WlOutput.Mode.Current)) " (current)" else ""
      val preferred =
        if (flags.contains(WlOutput.Mode.Preferred)) " (preferred)" else ""
      Some(s"Mode: $width × $height$rate$current$preferred")
    case Event.Scale(factor) => Some(s"Scale: $factor")
    case Event.Name(value) => Some(s"Name: $value")
    case Event.Description(value) => Some(s"Description: $value")
    case Event.Done() => None
  }
}
