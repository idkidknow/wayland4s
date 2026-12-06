package wayland4s.core.client.protocol

import wayland4s.core.ArgType.Arr
import wayland4s.core.ArgType.Fd
import wayland4s.core.ArgType.Obj
import wayland4s.core.ArgType.UInt
import wayland4s.core.Message
import wayland4s.core.client.ClientEvent
import wayland4s.core.client.ClientInterface
import wayland4s.core.client.Emits
import wayland4s.core.client.EventArgsReader
import wayland4s.core.client.Proxy
import wayland4s.core.client.ReceivedFd

sealed trait WlKeyboard extends Emits[WlKeyboard.Event]
object WlKeyboard extends ClientInterface[WlKeyboard] {
  val name = "wl_keyboard"
  val version = 1
  val requests = Vector.empty[Message]
  private val surface = Obj(Some(new PlaceholderInterface("wl_surface")))
  val events = Vector(
    Message("keymap", Vector(UInt, Fd, UInt)),
    Message("enter", Vector(UInt, surface, Arr())),
    Message("leave", Vector(UInt, surface)),
    Message("key", Vector(UInt, UInt, UInt, UInt)),
    Message("modifiers", Vector(UInt, UInt, UInt, UInt, UInt)),
  )

  val NoKeymap = 0
  val XkbV1 = 1
  sealed trait Event extends ClientEvent[WlKeyboard]
  final case class Keymap(format: Int, fd: ReceivedFd, size: Long) extends Event
  final case class Enter(
      serial: Int,
      surface: Option[Proxy[?]],
      keys: IArray[Byte],
  ) extends Event
  private case object Ignored extends Event

  def decode(opcode: Int, args: EventArgsReader): Event =
    opcode match {
      case 0 =>
        Keymap(args.int(0), args.fd(1), Integer.toUnsignedLong(args.int(2)))
      case 1 => Enter(args.int(0), args.obj(1), args.array(2).get)
      case 2 | 3 | 4 => Ignored
      case _ =>
        throw new IllegalArgumentException(
          s"unknown wl_keyboard event opcode $opcode"
        )
    }
}
