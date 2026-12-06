package wayland4s.core.client.protocol

import wayland4s.core.ArgType.SInt
import wayland4s.core.ArgType.Str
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

sealed trait WlOutput extends Emits[WlOutput.Event]
object WlOutput extends ClientInterface[WlOutput] {
  val name = "wl_output"
  val version = 4
  val requests = Vector(
    Message("release", Vector.empty, since = 3, destructor = true)
  )
  val events = Vector(
    Message(
      "geometry",
      Vector(SInt, SInt, SInt, SInt, SInt, Str(), Str(), SInt),
    ),
    Message("mode", Vector(UInt, SInt, SInt, SInt)),
    Message("done", Vector.empty, since = 2),
    Message("scale", Vector(SInt), since = 2),
    Message("name", Vector(Str()), since = 4),
    Message("description", Vector(Str()), since = 4),
  )

  enum Event extends ClientEvent[WlOutput] {
    case Geometry(
        x: Int,
        y: Int,
        physicalWidth: Int,
        physicalHeight: Int,
        subpixel: Int,
        make: String,
        model: String,
        transform: Int,
    )
    case Mode(flags: Int, width: Int, height: Int, refresh: Int)
    case Done
    case Scale(factor: Int)
    case Name(value: String)
    case Description(value: String)
  }

  def decode(opcode: Int, args: EventArgsReader): Event = opcode match {
    case 0 =>
      Event.Geometry(
        args.int(0),
        args.int(1),
        args.int(2),
        args.int(3),
        args.int(4),
        args.string(5).get,
        args.string(6).get,
        args.int(7),
      )
    case 1 => Event.Mode(args.int(0), args.int(1), args.int(2), args.int(3))
    case 2 => Event.Done
    case 3 => Event.Scale(args.int(0))
    case 4 => Event.Name(args.string(0).get)
    case 5 => Event.Description(args.string(0).get)
    case _ =>
      throw new IllegalArgumentException(
        s"unknown wl_output event opcode $opcode"
      )
  }

  def bind(
      registry: CreationRequests[WlRegistry],
      globalName: Int,
      bindVersion: Int,
  ): Proxy[WlOutput] =
    ClientRequests.construct(
      registry,
      0,
      WlOutput,
      Some(bindVersion),
      RequestArg.UInt(globalName),
      RequestArg.Str(Some(name)),
      RequestArg.UInt(bindVersion),
      RequestArg.NewId,
    )

  def release(output: Proxy[WlOutput]): Unit = ClientRequests.send(output, 0)
}
