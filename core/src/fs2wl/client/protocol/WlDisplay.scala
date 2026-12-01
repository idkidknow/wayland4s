package fs2wl.client.protocol

import fs2wl.ArgType.*
import fs2wl.Message
import fs2wl.client.*

sealed trait WlDisplay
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
  def decode[F[_]](opcode: Int, args: EventArgs[F]): ClientEvent[F, WlDisplay] =
    throw new IllegalStateException("wl_display events are handled by libwayland")
}
