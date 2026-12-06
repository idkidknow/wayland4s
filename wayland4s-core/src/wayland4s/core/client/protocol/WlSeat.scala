package wayland4s.core.client.protocol

import wayland4s.core.ArgType.NewId
import wayland4s.core.ArgType.UInt
import wayland4s.core.Message
import wayland4s.core.client.ClientEvent
import wayland4s.core.client.ClientInterface
import wayland4s.core.client.ClientRequests
import wayland4s.core.client.CreationRequests
import wayland4s.core.client.Emits
import wayland4s.core.client.EventArgsReader
import wayland4s.core.client.Proxy
import wayland4s.core.client.RequestArg

sealed trait WlSeat extends Emits[WlSeat.Capabilities]
object WlSeat extends ClientInterface[WlSeat] {
  val name = "wl_seat"
  val version = 1
  lazy val requests = Vector(
    Message(
      "get_pointer",
      Vector(NewId(new PlaceholderInterface("wl_pointer"))),
    ),
    Message("get_keyboard", Vector(NewId(WlKeyboard))),
    Message("get_touch", Vector(NewId(new PlaceholderInterface("wl_touch")))),
  )
  val events = Vector(Message("capabilities", Vector(UInt)))

  final case class Capabilities(bits: Int) extends ClientEvent[WlSeat] {
    def hasKeyboard: Boolean = (bits & 2) != 0
  }

  def decode(opcode: Int, args: EventArgsReader): Capabilities = opcode match {
    case 0 => Capabilities(args.int(0))
    case _ =>
      throw new IllegalArgumentException(
        s"unknown wl_seat event opcode $opcode"
      )
  }

  def bind(
      registry: CreationRequests[WlRegistry],
      globalName: Int,
  ): Proxy[WlSeat] =
    ClientRequests.construct(
      registry,
      0,
      WlSeat,
      Some(version),
      RequestArg.UInt(globalName),
      RequestArg.Str(Some(name)),
      RequestArg.UInt(version),
      RequestArg.NewId,
    )

  def getKeyboard(seat: CreationRequests[WlSeat]): Proxy[WlKeyboard] =
    ClientRequests.construct(seat, 1, WlKeyboard, None, RequestArg.NewId)
}
