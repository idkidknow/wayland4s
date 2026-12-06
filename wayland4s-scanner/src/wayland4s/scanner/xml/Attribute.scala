package wayland4s.scanner.xml

import cats.syntax.all.*
import scala.util.Try
import scala.xml.Elem
import wayland4s.scanner.ParseError

private[xml] abstract class Attribute[A](val key: String, expected: String)(
    parse: String => Option[A]
) {
  def required: Decoder[A] = Decoder.inspect { elem =>
    parseOptional(elem).flatMap(
      _.toRight(ParseError.at(elem, s"missing @$key"))
    )
  }

  def optional: Decoder[Option[A]] = Decoder.inspect(parseOptional)

  private[xml] def parseOptional(elem: Elem): Parsed[Option[A]] =
    elem.attribute(key).traverse { nodes =>
      val raw = nodes.text
      parse(raw).toRight(
        ParseError.at(elem, s"@$key='$raw': expected $expected")
      )
    }
}

final case class Name private (value: String)
object Name
    extends Attribute[Name]("name", "a protocol identifier")(Name.parse) {
  private[xml] def parse(raw: String): Option[Name] =
    Option.when(raw.matches("[a-zA-Z0-9_]+"))(Name(raw))
}

final case class Summary(value: String)
object Summary
    extends Attribute[Summary]("summary", "text")(raw => Some(Summary(raw)))

private[xml] abstract class VersionAttribute[A](key: String)(make: Int => A)
    extends Attribute[A](key, "a positive version")(raw =>
      raw.toIntOption.filter(_ > 0).map(make)
    )

final case class Version private (value: Int)
object Version extends VersionAttribute[Version]("version")(Version(_))

final case class Since private (value: Int)
object Since extends VersionAttribute[Since]("since")(Since(_))

final case class DeprecatedSince private (value: Int)
object DeprecatedSince
    extends VersionAttribute[DeprecatedSince]("deprecated-since")(
      DeprecatedSince(_)
    )

private[xml] abstract class Flag[A](key: String)(make: Boolean => A)
    extends Attribute[A](key, "true or false")({
      case "true" => Some(make(true))
      case "false" => Some(make(false))
      case _ => None
    })

final case class Frozen(value: Boolean)
object Frozen extends Flag[Frozen]("frozen")(Frozen(_))

final case class Bitfield(value: Boolean)
object Bitfield extends Flag[Bitfield]("bitfield")(Bitfield(_))

final case class AllowNull(value: Boolean)
object AllowNull extends Flag[AllowNull]("allow-null")(AllowNull(_))

final case class Value private (bits: Int)
object Value
    extends Attribute[Value]("value", "a 32-bit enum value")(raw =>
      Try(java.lang.Long.decode(raw).longValue).toOption
        .filter(value => value >= Int.MinValue && value <= 0xffffffffL)
        .map(value => Value(value.toInt))
    )

enum MessageType {
  case Destructor
}
object MessageType
    extends Attribute[MessageType]("type", "destructor")(raw =>
      Option.when(raw == "destructor")(MessageType.Destructor)
    )

final case class InterfaceRef(name: Name)
object InterfaceRef
    extends Attribute[InterfaceRef]("interface", "an interface name")(raw =>
      Name.parse(raw).map(InterfaceRef(_))
    )

final case class EnumRef(interface: Option[Name], name: Name)
object EnumRef
    extends Attribute[EnumRef]("enum", "enum or interface.enum")(raw =>
      raw.split("\\.", -1) match {
        case Array(name) => Name.parse(name).map(EnumRef(None, _))
        case Array(interface, name) =>
          for {
            owner <- Name.parse(interface)
            member <- Name.parse(name)
          } yield EnumRef(Some(owner), member)
        case _ => None
      }
    )
