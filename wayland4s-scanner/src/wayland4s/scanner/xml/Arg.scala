package wayland4s.scanner.xml

import cats.syntax.all.*
import scala.xml.Elem
import wayland4s.scanner.ParseError

final case class Arg(
    name: Name,
    `type`: Arg.Type,
    summary: Option[Summary],
    description: Option[Description],
)
object Arg extends Element[Arg]("arg") {
  enum Type {
    case Int(`enum`: Option[EnumRef])
    case Uint(`enum`: Option[EnumRef])
    case Fixed
    case String(allowNull: Option[AllowNull])
    case Object(interface: Option[InterfaceRef], allowNull: Option[AllowNull])
    case NewId(interface: Option[InterfaceRef])
    case Array(allowNull: Option[AllowNull])
    case Fd
  }

  object Type {
    def fromElem(elem: Elem): Parsed[Type] =
      for {
        kind <- elem
          .attribute("type")
          .map(_.text)
          .toRight(ParseError.at(elem, "missing @type"))
        interface <- InterfaceRef.parseOptional(elem)
        enumeration <- EnumRef.parseOptional(elem)
        allowNull <- AllowNull.parseOptional(elem)
        result <- (kind, interface, enumeration, allowNull) match {
          case ("int", None, e, None) => Right(Int(e))
          case ("uint", None, e, None) => Right(Uint(e))
          case ("fixed", None, None, None) => Right(Fixed)
          case ("string", None, None, n) => Right(String(n))
          case ("object", i, None, n) => Right(Object(i, n))
          case ("new_id", i, None, None) => Right(NewId(i))
          case ("array", None, None, n) => Right(Array(n))
          case ("fd", None, None, None) => Right(Fd)
          case (_, Some(_), _, _) if kind != "object" && kind != "new_id" =>
            Left(
              ParseError.at(
                elem,
                s"@interface is only valid for object and new_id, found @type='$kind'",
              )
            )
          case (_, _, Some(_), _) if kind != "int" && kind != "uint" =>
            Left(
              ParseError.at(
                elem,
                s"@enum is only valid for int and uint, found @type='$kind'",
              )
            )
          case (_, _, _, Some(_))
              if kind != "object" && kind != "string" && kind != "array" =>
            Left(
              ParseError.at(
                elem,
                s"@allow-null is only valid for object, string and array, found @type='$kind'",
              )
            )
          case _ => Left(ParseError.at(elem, s"unknown argument @type='$kind'"))
        }
      } yield result
  }

  protected def decoder: Decoder[Arg] =
    (
      Name.required,
      Decoder.inspect(Type.fromElem),
      Summary.optional,
      Description.optional,
    ).mapN(Arg.apply)
}
