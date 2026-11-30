package fs2wl.client.protocol

import fs2wl.ArgType.*
import fs2wl.Message
import fs2wl.client.ClientInterface

sealed trait WlCallback
object WlCallback extends ClientInterface[WlCallback] {
  val name = "wl_callback"
  val version = 1
  lazy val requests: Vector[Message] = Vector.empty
  lazy val events: Vector[Message] = Vector(
    Message("done", Vector(UInt), destructor = true)
  )
}
