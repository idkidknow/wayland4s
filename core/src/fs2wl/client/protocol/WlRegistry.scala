package fs2wl.client.protocol

import fs2wl.ArgType.*
import fs2wl.Message
import fs2wl.client.ClientInterface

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
}
