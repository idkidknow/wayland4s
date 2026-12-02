package wayland4s.example

import cats.effect.IO
import cats.effect.IOApp
import wayland4s.cats.ClientConnection
import wayland4s.cats.localProxy
import wayland4s.cats.protocol.getRegistry
import wayland4s.cats.protocol.sync
import wayland4s.cats.requests
import wayland4s.core.client.Incoming
import wayland4s.core.client.protocol.WlRegistry.Event.Global
import wayland4s.core.client.protocol.WlRegistry.Event.GlobalRemove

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
      registry <- localProxy(connection.display.requests[IO].getRegistry)
      callback <- localProxy(connection.display.requests[IO].sync)
    } yield (connection, registry, callback)

    session.use { (connection, registry, callback) =>
      def collect(globals: VectorMap[Int, Global]): IO[Vector[Global]] =
        connection.blockingDispatch
          .use { batch =>
            IO {
              val updated = batch.events.foldLeft(globals) {
                case (acc, Incoming.From(`registry`, g: Global)) =>
                  acc.updated(g.name, g)
                case (acc, Incoming.From(`registry`, GlobalRemove(name))) =>
                  acc.removed(name)
                case (acc, _) => acc
              }
              (updated, batch.events.exists(_.target eq callback))
            }
          }
          .flatMap { (updated, done) =>
            if (done) IO.pure(updated.values.toVector)
            else collect(updated)
          }

      collect(VectorMap.empty)
    }
  }
}
