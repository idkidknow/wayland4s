package wayland4s.examples

import cats.effect.IO
import cats.effect.IOApp
import wayland4s.cats.client.*
import wayland4s.cats.client.protocol.*
import wayland4s.cats.client.protocol.WlRegistry.Event.Global
import wayland4s.cats.client.protocol.WlRegistry.Event.GlobalRemove

import scala.collection.immutable.VectorMap

object ListGlobals extends IOApp.Simple {
  def run: IO[Unit] = discover.flatMap { globals =>
    val rows = ("NAME", "INTERFACE", "VERSION") +: globals.map { g =>
      (
        Integer.toUnsignedString(g.name),
        g.interface,
        Integer.toUnsignedString(g.version),
      )
    }
    val w1 = rows.map(_._1.length).max
    val w2 = rows.map(_._2.length).max
    val w3 = rows.map(_._3.length).max
    val fmt = s"%${w1}s  %-${w2}s  %${w3}s"
    val out = rows.map(fmt.format(_, _, _)).mkString("\n")
    IO.println(out)
  }

  private def discover: IO[Vector[Global]] = {
    val session = for {
      connection <- ClientConnection.connect[IO]()
      registry <- connection.display.getRegistry.managed
    } yield (connection, registry)

    session.use { (connection, registry) =>
      for {
        found <- IO.ref(VectorMap.empty[Int, Global])
        _ <- connection.defaultQueue.roundtrip(registry.events.handle {
          case g: Global =>
            found.update(_.updated(g.name, g))
          case GlobalRemove(name) =>
            found.update(_.removed(name))
        })
        globals <- found.get
      } yield globals.values.toVector
    }
  }
}
