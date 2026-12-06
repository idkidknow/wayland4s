package wayland4s.core.client.protocol

import wayland4s.core.ArgType.*
import wayland4s.core.Message
import wayland4s.core.client.*

sealed trait WlDisplay extends Emits[Nothing]
object WlDisplay extends ClientInterface[WlDisplay] {
  val name = "wl_display"
  val version = 1
  lazy val requests: Vector[Message] = Vector(
    Message("sync", Vector(NewId(WlCallback))),
    Message("get_registry", Vector(NewId(WlRegistry))),
  )
  lazy val events: Vector[Message] = Vector(
    Message("error", Vector(Obj(None), UInt, Str())),
    Message("delete_id", Vector(UInt)),
  )

  // libwayland owns the display listener and handles its events internally.
  def decode(opcode: Int, args: EventArgsReader): Nothing =
    throw new IllegalStateException(
      "wl_display events are handled by libwayland"
    )
}
