package fs2wl

trait ProtocolInterface {
  def name: String
  def version: Int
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
)
