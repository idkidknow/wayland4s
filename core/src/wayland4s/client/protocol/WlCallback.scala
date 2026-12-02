package wayland4s.client.protocol

import wayland4s.ArgType.*
import wayland4s.Message
import wayland4s.client.*

sealed trait WlCallback
object WlCallback extends ClientInterface[WlCallback] {
  val name = "wl_callback"
  val version = 1
  lazy val requests: Vector[Message] = Vector.empty
  lazy val events: Vector[Message] = Vector(
    Message("done", Vector(UInt), destructor = true)
  )

  sealed trait Event[F[_]] extends ClientEvent[F, WlCallback]
  object Event {
    final case class Done[F[_]](callbackData: Int) extends Event[F]
  }

  def decode[F[_]](opcode: Int, args: EventArgs[F]): Event[F] = opcode match {
    case 0 => Event.Done[F](args.int(0))
    case _ =>
      throw new IllegalArgumentException(
        s"unknown wl_callback event opcode $opcode"
      )
  }
}
