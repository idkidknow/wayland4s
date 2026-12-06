package wayland4s.scanner

import scala.meta.Term
import scala.meta.Type
import wayland4s.scanner.xml.Entry
import wayland4s.scanner.xml.Enum
import wayland4s.scanner.xml.Interface
import wayland4s.scanner.xml.Message

private[scanner] enum ValueType {
  case Int(enumeration: Option[QualifiedName])
  case Uint(enumeration: Option[QualifiedName])
  case Fixed
  case String(nullable: Boolean)
  case Object(interface: Option[Type.Name], nullable: Boolean)
  case Array(nullable: Boolean)
  case Fd
}

private[scanner] sealed trait Constructor
private[scanner] object Constructor {
  final case class Static(interface: Type.Name) extends Constructor
  case object Dynamic extends Constructor
}

private[scanner] type ArgumentType = ValueType | Constructor

private[scanner] final case class ClientMessage(
    xml: Message,
    args: List[ArgumentType],
)

private[scanner] final case class ClientEnum(
    xml: Enum,
    name: Type.Name,
    entries: List[(Entry, Term.Name)],
)

private[scanner] final case class ClientInterface(
    xml: Interface,
    name: Type.Name,
    requests: List[ClientMessage],
    events: List[ClientMessage],
    enums: List[ClientEnum],
)
