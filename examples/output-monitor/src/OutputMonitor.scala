package wayland4s.examples

import cats.effect.IO
import cats.effect.IOApp
import cats.syntax.all.*
import wayland4s.cats.client.*
import wayland4s.cats.client.protocol.*
import wayland4s.cats.client.protocol.WlOutput.Event
import wayland4s.cats.client.protocol.WlRegistry.Event.Global
import wayland4s.cats.client.protocol.WlRegistry.Event.GlobalRemove

object OutputMonitor extends IOApp.Simple {
  def run: IO[Unit] = {
    val session = for {
      connection <- ClientConnection.connect[IO]()
      main = connection.defaultQueue
      query <- connection.newEventQueue
      registry <- connection.display.getRegistry.local
    } yield (main, query, registry)

    session.use { (main, query, registry) =>
      IO.ref(Set.empty[Int]).flatMap { outputs =>
        val handler = registry.events.collectMasked {
          case Global(name, WlOutput.name, version) =>
            poll =>
              outputs.update(_ + name) *>
                poll(
                  IO.println(
                    s"Output ${Integer.toUnsignedString(name)} added"
                  ) *>
                    queryOutput(registry, query, name, version)
                      .flatMap(IO.println)
                )
          case GlobalRemove(name) =>
            poll =>
              outputs
                .modify(known => (known - name, known.contains(name)))
                .flatMap { removed =>
                  poll(
                    IO.println(
                      s"Output ${Integer.toUnsignedString(name)} removed"
                    ).whenA(removed)
                  )
                }
        }
        main.dispatch(handler).foreverM
      }
    }
  }

  private def queryOutput(
      registry: Proxy[IO, WlRegistry],
      query: EventQueue[IO],
      name: Int,
      advertisedVersion: Int,
  ): IO[String] = {
    val version = Integer
      .toUnsignedLong(advertisedVersion)
      .min(WlOutput.version.toLong)
      .toInt
    val output =
      registry.createOn(query).bind(name, WlOutput, version).resource { p =>
        if (version >= 3) p.release else p.destroyLocal
      }
    output.use { sender =>
      for {
        lines <- IO.ref(Vector.empty[String])
        _ <- query.roundtrip(sender.events.handle { event =>
          describe(event).traverse_(line => lines.update(_ :+ line))
        })
        details <- lines.get
      } yield
        if (details.isEmpty) "  No output details received"
        else details.map("  " + _).mkString("\n")
    }
  }

  private def describe(event: Event[IO]): Option[String] = event match {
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
