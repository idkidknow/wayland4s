package wayland4s.example

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp
import cats.effect.Resource
import cats.effect.std.NonEmptyHotswap
import cats.syntax.all.*
import wayland4s.cats.ClientConnection
import wayland4s.cats.localProxy
import wayland4s.cats.protocol.bindSeat
import wayland4s.cats.protocol.getKeyboard
import wayland4s.cats.protocol.getRegistry
import wayland4s.cats.protocol.sync
import wayland4s.cats.requests
import wayland4s.cats.takeAsResource
import wayland4s.core.client.Incoming
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlKeyboard
import wayland4s.core.client.protocol.WlRegistry
import wayland4s.core.client.protocol.WlRegistry.Event.Global
import wayland4s.core.client.protocol.WlRegistry.Event.GlobalRemove
import wayland4s.core.client.protocol.WlSeat

import java.io.FileInputStream
import java.io.IOException
import scala.collection.immutable.VectorMap
import scala.util.Using

object DumpKeymap extends IOApp {
  def run(args: List[String]): IO[ExitCode] =
    ClientConnection
      .connect[IO]()
      .use(dumpKeymap)
      .as(ExitCode.Success)
      .recoverWith { case e: IOException =>
        IO.consoleForIO
          .errorln(s"dump-keymap: ${e.getMessage}")
          .as(ExitCode.Error)
      }

  private def dumpKeymap(c: ClientConnection[IO]): IO[Unit] = {
    val keyboard = for {
      registry <- localProxy(c.display.requests[IO].getRegistry)
      globals <- Resource.eval {
        foldRoundtrip(c, VectorMap.empty[Int, Global]) { (globals, events) =>
          IO(events.foldLeft(globals) {
            case (acc, Incoming.From(`registry`, g: Global)) =>
              acc.updated(g.name, g)
            case (acc, Incoming.From(`registry`, GlobalRemove(name))) =>
              acc.removed(name)
            case (acc, _) => acc
          })
        }.map(_.values.toVector)
      }
      seats <- globals.filter(_.interface == WlSeat.name).traverse { global =>
        localProxy(registry.requests[IO].bindSeat(global.name))
      }
      seat <- Resource.eval {
        foldRoundtrip(c, Set.empty[Proxy[?]]) { (available, events) =>
          IO(events.foldLeft(available) {
            case (acc, Incoming.From(seat, caps: WlSeat.Capabilities)) =>
              if (caps.hasKeyboard) acc + seat else acc - seat
            case (acc, _) => acc
          })
        }.flatMap { available =>
          IO.fromOption(seats.find(available.contains))(
            new IOException("No Wayland seat has a keyboard")
          )
        }
      }
      keyboard <- localProxy(seat.requests[IO].getKeyboard)
    } yield keyboard

    keyboard.use { kbd =>
      NonEmptyHotswap.empty[IO, (Int, Long)].use { keymap =>
        foldRoundtrip(c, ()) { (_, events) =>
          events.traverse_ {
            case Incoming.From(`kbd`, WlKeyboard.Keymap(format, fd, size)) =>
              format match {
                case WlKeyboard.XkbV1 =>
                  keymap.swap(fd.takeAsResource[IO].map(n => Some((n, size))))
                case WlKeyboard.NoKeymap => keymap.clear
                case other =>
                  IO.raiseError(
                    new IOException(s"Unknown keymap format $other")
                  )
              }
            case _ => IO.unit
          }
        } *> keymap.get.use {
          case None =>
            IO.raiseError(
              new IOException("The compositor did not supply an XKB keymap")
            )
          case Some((fd, size)) =>
            IO.blocking {
              if (size == 0) throw new IOException("Empty XKB keymap")
              Using.resource(new FileInputStream(s"/proc/self/fd/$fd")) { in =>
                val buffer = new Array[Byte](8192)
                var remaining = size
                while (remaining > 0) {
                  val count =
                    in.read(
                      buffer,
                      0,
                      remaining.min(buffer.length.toLong).toInt,
                    )
                  if (count < 0)
                    throw new IOException(
                      s"Keymap fd contains fewer than $size bytes"
                    )
                  remaining -= count
                  // Some compositors count the terminating NUL in size, others omit it.
                  val hasTerminator = remaining == 0 && buffer(count - 1) == 0
                  System.out.write(
                    buffer,
                    0,
                    if (hasTerminator) count - 1 else count,
                  )
                }
                System.out.flush()
              }
            }
        }
      }
    }
  }

  def foldRoundtrip[A](c: ClientConnection[IO], initial: A)(
      handle: (A, Vector[Incoming]) => IO[A]
  ): IO[A] =
    localProxy(c.display.requests[IO].sync).use { callback =>
      def next(state: A): IO[A] =
        c.blockingDispatch
          .use { batch =>
            handle(state, batch.events).map(updated =>
              (updated, batch.events.exists(_.target eq callback))
            )
          }
          .flatMap { (updated, done) =>
            if (done) IO.pure(updated) else next(updated)
          }
      next(initial)
    }
}
