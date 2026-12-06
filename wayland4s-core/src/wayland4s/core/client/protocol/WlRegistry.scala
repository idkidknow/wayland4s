package wayland4s.core.client.protocol

import wayland4s.core.ArgType.*
import wayland4s.core.Message
import wayland4s.core.client.*

sealed trait WlRegistry extends Emits[WlRegistry.Event]
object WlRegistry extends ClientInterface[WlRegistry] {
  val name = "wl_registry"
  val version = 1
  lazy val requests: Vector[Message] = Vector(
    Message("bind", Vector(UInt, DynamicNewId))
  )
  lazy val events: Vector[Message] = Vector(
    Message("global", Vector(UInt, Str(), UInt)),
    Message("global_remove", Vector(UInt)),
  )

  sealed trait Event extends ClientEvent[WlRegistry]
  object Event {
    final case class Global(name: Int, interface: String, version: Int)
        extends Event
    final case class GlobalRemove(name: Int) extends Event
  }

  def decode(opcode: Int, args: EventArgsReader): Event = opcode match {
    case 0 => Event.Global(args.int(0), args.string(1).get, args.int(2))
    case 1 => Event.GlobalRemove(args.int(0))
    case _ =>
      throw new IllegalArgumentException(
        s"unknown wl_registry event opcode $opcode"
      )
  }
}
