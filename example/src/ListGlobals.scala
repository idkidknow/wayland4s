package wayland4s.example

import cats.effect.IO
import wayland4s.client.ClientConnection
import wayland4s.client.Incoming
import wayland4s.client.Proxy
import wayland4s.client.protocol.WlRegistry.Event.Global
import wayland4s.client.protocol.WlRegistry.Event.GlobalRemove
import wayland4s.client.protocol.getRegistry
import wayland4s.client.protocol.sync

import scala.collection.immutable.VectorMap

object ListGlobals {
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

  private def discover: IO[Vector[Global[IO]]] = {
    val session = for {
      connection <- ClientConnection.connect[IO]()
      registry <- Proxy.local(connection.display.getRegistry)
      callback <- Proxy.local(connection.display.sync)
    } yield (connection, registry, callback)

    session.use { (connection, registry, callback) =>
      def collect(globals: VectorMap[Int, Global[IO]]): IO[Vector[Global[IO]]] =
        connection.blockingDispatch.flatMap { events =>
          val updated = events.foldLeft(globals) {
            case (acc, Incoming.From(`registry`, g: Global[IO])) =>
              acc.updated(g.name, g)
            case (acc, Incoming.From(`registry`, GlobalRemove(name))) =>
              acc.removed(name)
            case (acc, _) => acc
          }
          if (events.exists(_.target eq callback)) // done
            IO.pure(updated.values.toVector)
          else collect(updated)
        }

      collect(VectorMap.empty)
    }
  }
}
