package wayland4s.core

import wayland4s.core.internal.allocateWlInterface

import scala.collection.mutable

trait ProtocolInterface {
  // Split allocation and population to break circular references.
  private lazy val allocator = internal.autoAllocator(this)
  private[core] final lazy val nativeUninitialized: internal.WlInterface =
    allocator.allocateWlInterface()

  private lazy val nativeDependencies =
    internal.populateWlInterface(this)(using allocator)

  private[core] final lazy val native: internal.WlInterface = {
    val seen = mutable.Set.empty[internal.WlInterface]
    val pending = mutable.Stack[ProtocolInterface](this)
    while (pending.nonEmpty) {
      val next = pending.pop()
      if (seen.add(next.nativeUninitialized))
        next.nativeDependencies.foreach(pending.push(_))
    }
    nativeUninitialized
  }

  def name: String
  def version: Int
  def frozen: Boolean
  def requests: Vector[Message]
  def events: Vector[Message]
}

enum ArgType {
  case SInt, UInt, Fixed, Fd
  case Str(nullable: Boolean = false)
  case Arr(nullable: Boolean = false)
  case Obj(interface: Option[ProtocolInterface], nullable: Boolean = false)
  case NewId(interface: ProtocolInterface)
  case DynamicNewId
}

final case class Message(
    name: String,
    args: Vector[ArgType],
    since: Int = 1,
    destructor: Boolean = false,
) {
  private[core] def wireSignature
      : (String, Vector[Option[ProtocolInterface]]) = {
    val signature = new StringBuilder
    if (since > 1) signature.append(since)
    val types = Vector.newBuilder[Option[ProtocolInterface]]

    def slot(code: String, target: Option[ProtocolInterface] = None): Unit = {
      signature.append(code)
      types += target
    }

    args.foreach {
      case ArgType.SInt => slot("i")
      case ArgType.UInt => slot("u")
      case ArgType.Fixed => slot("f")
      case ArgType.Fd => slot("h")
      case ArgType.Str(nullable) => slot(if (nullable) "?s" else "s")
      case ArgType.Arr(nullable) => slot(if (nullable) "?a" else "a")
      case ArgType.Obj(interface, nullable) =>
        slot(if (nullable) "?o" else "o", interface)
      case ArgType.NewId(interface) => slot("n", Some(interface))
      case ArgType.DynamicNewId =>
        slot("s")
        slot("u")
        slot("n")
    }
    (signature.result(), types.result())
  }
}
