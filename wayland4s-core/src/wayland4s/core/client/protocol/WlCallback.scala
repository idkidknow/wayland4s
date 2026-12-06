package wayland4s.core.client.protocol

import wayland4s.core.ArgType.*
import wayland4s.core.Message
import wayland4s.core.client.*

sealed trait WlCallback extends Emits[WlCallback.Event]
object WlCallback extends ClientInterface[WlCallback] {
  val name = "wl_callback"
  val version = 1
  lazy val requests: Vector[Message] = Vector.empty
  lazy val events: Vector[Message] = Vector(
    Message("done", Vector(UInt), destructor = true)
  )

  sealed trait Event extends ClientEvent[WlCallback]
  object Event {
    final case class Done(callbackData: Int) extends Event
  }

  def decode(opcode: Int, args: EventArgsReader): Event = opcode match {
    case 0 => Event.Done(args.int(0))
    case _ =>
      throw new IllegalArgumentException(
        s"unknown wl_callback event opcode $opcode"
      )
  }
}
