package wayland4s.scanner.xml

import cats.data.NonEmptyVector
import cats.syntax.all.*
import scala.xml.Elem
import wayland4s.scanner.ParseError

final case class Protocol(
    name: Name,
    copyright: Option[Copyright],
    description: Option[Description],
    interfaces: NonEmptyVector[Interface],
)
object Protocol extends Element[Protocol]("protocol") {

  /** Decode the root element after ProtocolXML has checked the document against
   *  wayland.dtd.
   */
  protected def decoder: Decoder[Protocol] =
    (
      Name.required,
      Copyright.optional,
      Description.optional,
      Decoder.oneOrMore("<interface>")(Interface.fromElem),
    ).mapN(Protocol.apply)
}

final case class Copyright(text: String)
object Copyright extends Element[Copyright]("copyright") {
  protected def decoder: Decoder[Copyright] = Decoder.text.map(Copyright.apply)
}

final case class Description(summary: Summary, text: String)
object Description extends Element[Description]("description") {
  protected def decoder: Decoder[Description] =
    (Summary.required, Decoder.text).mapN(Description.apply)
}

final case class Interface(
    name: Name,
    version: Version,
    frozen: Option[Frozen],
    description: Option[Description],
    members: NonEmptyVector[Interface.Member],
) {
  lazy val requests: Vector[Request] = members.toVector.collect {
    case r: Request => r
  }
  lazy val events: Vector[Event] = members.toVector.collect { case e: Event =>
    e
  }
  lazy val enums: Vector[Enum] = members.toVector.collect { case e: Enum => e }
}
object Interface extends Element[Interface]("interface") {
  type Member = Request | Event | Enum
  private def member(elem: Elem): Parsed[Member] =
    elem.label match {
      case "request" => Request.fromElem(elem)
      case "event" => Event.fromElem(elem)
      case "enum" => Enum.fromElem(elem)
      case _ =>
        Left(ParseError.at(elem, "expected <request>, <event> or <enum>"))
    }
  protected def decoder: Decoder[Interface] =
    (
      Name.required,
      Version.required,
      Frozen.optional,
      Description.optional,
      Decoder.oneOrMore("<request>, <event> or <enum>")(member),
    ).mapN(Interface.apply)
}

sealed trait Message {
  def name: Name
  def `type`: Option[MessageType]
  def since: Option[Since]
  def deprecatedSince: Option[DeprecatedSince]
  def description: Option[Description]
  def args: Vector[Arg]
}

private[xml] abstract class MessageElement[A <: Message](label: String)
    extends Element[A](label) {
  protected def decodeMessage(
      make: (
          Name,
          Option[MessageType],
          Option[Since],
          Option[DeprecatedSince],
          Option[Description],
          Vector[Arg],
      ) => A
  ): Decoder[A] =
    (
      Name.required,
      MessageType.optional,
      Since.optional,
      DeprecatedSince.optional,
      Description.optional,
      Arg.many,
    ).mapN(make)
}

final case class Request(
    name: Name,
    `type`: Option[MessageType],
    since: Option[Since],
    deprecatedSince: Option[DeprecatedSince],
    description: Option[Description],
    args: Vector[Arg],
) extends Message
object Request extends MessageElement[Request]("request") {
  protected def decoder: Decoder[Request] = decodeMessage(Request.apply)
}

final case class Event(
    name: Name,
    `type`: Option[MessageType],
    since: Option[Since],
    deprecatedSince: Option[DeprecatedSince],
    description: Option[Description],
    args: Vector[Arg],
) extends Message
object Event extends MessageElement[Event]("event") {
  protected def decoder: Decoder[Event] = decodeMessage(Event.apply)
}

final case class Enum(
    name: Name,
    since: Option[Since],
    bitfield: Option[Bitfield],
    description: Option[Description],
    entries: Vector[Entry],
)
object Enum extends Element[Enum]("enum") {
  protected def decoder: Decoder[Enum] =
    (
      Name.required,
      Since.optional,
      Bitfield.optional,
      Description.optional,
      Entry.many,
    ).mapN(Enum.apply)
}

final case class Entry(
    name: Name,
    value: Value,
    summary: Option[Summary],
    since: Option[Since],
    deprecatedSince: Option[DeprecatedSince],
    description: Option[Description],
)
object Entry extends Element[Entry]("entry") {
  protected def decoder: Decoder[Entry] =
    (
      Name.required,
      Value.required,
      Summary.optional,
      Since.optional,
      DeprecatedSince.optional,
      Description.optional,
    ).mapN(Entry.apply)
}
