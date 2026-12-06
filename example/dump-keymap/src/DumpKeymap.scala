package wayland4s.example

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp
import cats.effect.Resource
import cats.effect.std.NonEmptyHotswap
import cats.syntax.all.*
import wayland4s.cats.ClientConnection
import wayland4s.cats.localProxy
import wayland4s.cats.protocol.bind
import wayland4s.cats.protocol.getKeyboard
import wayland4s.cats.requests
import wayland4s.cats.takeAsResource
import wayland4s.cats.protocol.getRegistry
import wayland4s.core.client.protocol.WlRegistry.Event.Global
import wayland4s.core.client.protocol.WlRegistry.Event.GlobalRemove
import scala.collection.immutable.VectorMap
import wayland4s.core.client.Incoming
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlKeyboard
import wayland4s.core.client.protocol.WlSeat

import java.io.FileInputStream
import java.io.IOException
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
      found <- Resource.eval(IO.ref(VectorMap.empty[Int, Global]))
      _ <- Resource.eval(c.defaultQueue.roundtrip {
        case Incoming.From(`registry`, g: Global) =>
          found.update(_.updated(g.name, g))
        case Incoming.From(`registry`, GlobalRemove(name)) =>
          found.update(_.removed(name))
        case _ => IO.unit
      })
      globals <- Resource.eval(found.get.map(_.values.toVector))
      seats <- globals.filter(_.interface == WlSeat.name).traverse { global =>
        localProxy(
          registry
            .requests[IO]
            .createOn(c.defaultQueue)
            .bind(global.name, WlSeat, 1)
        )
      }
      seat <- Resource.eval {
        for {
          available <- IO.ref(Set.empty[Proxy[?]])
          _ <- c.defaultQueue.roundtrip {
            case Incoming.From(seat, WlSeat.Event.Capabilities(caps)) =>
              available.update(active =>
                if (caps.contains(WlSeat.Capability.Keyboard)) active + seat
                else active - seat
              )
            case _ => IO.unit
          }
          active <- available.get
          seat <- IO.fromOption(seats.find(active.contains))(
            new IOException("No Wayland seat has a keyboard")
          )
        } yield seat
      }
      keyboard <- localProxy(seat.requests[IO].getKeyboard)
    } yield keyboard

    keyboard.use { kbd =>
      NonEmptyHotswap.empty[IO, (Int, Long)].use { keymap =>
        c.defaultQueue.roundtrip {
          case Incoming.From(
                `kbd`,
                WlKeyboard.Event.Keymap(format, fd, size),
              ) =>
            format match {
              case WlKeyboard.KeymapFormat.XkbV1 =>
                keymap.swap(
                  fd.takeAsResource[IO]
                    .map(n => Some((n, Integer.toUnsignedLong(size))))
                )
              case WlKeyboard.KeymapFormat.NoKeymap => keymap.clear
              case other =>
                IO.raiseError(
                  new IOException(s"Unknown keymap format ${other.bits}")
                )
            }
          case _ => IO.unit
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
}
