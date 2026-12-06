package wayland4s.scanner

import scala.meta.Term
import scala.meta.Type
import wayland4s.scanner.xml.Entry
import wayland4s.scanner.xml.Enum
import wayland4s.scanner.xml.Event
import wayland4s.scanner.xml.Interface
import wayland4s.scanner.xml.Message
import wayland4s.scanner.xml.Request

private[scanner] enum ValueType {
  case Int(enumeration: Option[QualifiedName])
  case Uint(enumeration: Option[QualifiedName])
  case Fixed
  case String(nullable: Boolean)
  case Object(interface: Option[QualifiedName], nullable: Boolean)
  case Array(nullable: Boolean)
  case Fd
}

/** A request can choose its new object's interface at runtime. An event must
 *  name the interface whose proxy libwayland will deliver.
 */
private[scanner] sealed trait Constructor
private[scanner] object Constructor {
  final case class Static(interface: QualifiedName) extends Constructor
  case object Dynamic extends Constructor
}

private[scanner] type RequestArgType = ValueType | Constructor
private[scanner] type EventArgType = ValueType | Constructor.Static

private[scanner] final case class Argument[+K <: RequestArgType](
    wireName: xml.Name,
    name: Term.Name,
    kind: K,
)

private[scanner] final case class ClientMessage[
    +M <: Message,
    +K <: RequestArgType,
](
    xml: M,
    args: List[Argument[K]],
)

private[scanner] final case class ClientRequest(
    name: Term.Name,
    message: ClientMessage[Request, RequestArgType],
    params: List[Term.Param],
    constructor: Option[Constructor],
)

private[scanner] final case class ClientEvent(
    name: Type.Name,
    message: ClientMessage[Event, EventArgType],
)

private[scanner] final case class ClientEnum(
    xml: Enum,
    name: Type.Name,
    entries: List[(Entry, Term.Name)],
)

private[scanner] final case class ClientInterface(
    xml: Interface,
    name: Type.Name,
    requests: List[ClientRequest],
    events: List[ClientEvent],
    enums: List[ClientEnum],
)
