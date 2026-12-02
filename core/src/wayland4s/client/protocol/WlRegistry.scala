package wayland4s.client.protocol

import wayland4s.ArgType.*
import wayland4s.Message
import wayland4s.client.*

sealed trait WlRegistry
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

  sealed trait Event[F[_]] extends ClientEvent[F, WlRegistry]
  object Event {
    final case class Global[F[_]](name: Int, interface: String, version: Int)
        extends Event[F]
    final case class GlobalRemove[F[_]](name: Int) extends Event[F]
  }

  def decode[F[_]](opcode: Int, args: EventArgs[F]): Event[F] = opcode match {
    case 0 => Event.Global[F](args.int(0), args.string(1).get, args.int(2))
    case 1 => Event.GlobalRemove[F](args.int(0))
    case _ =>
      throw new IllegalArgumentException(
        s"unknown wl_registry event opcode $opcode"
      )
  }
}
