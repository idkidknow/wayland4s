package wayland4s.scanner

import scala.xml.Elem

final case class ParseError(
    element: String,
    name: Option[String],
    detail: String,
) {
  def message: String =
    s"<$element${name.fold("")(n => s" name='$n'")}>: $detail"
}

object ParseError {
  def at(elem: Elem, detail: String): ParseError =
    ParseError(elem.label, elem.attribute("name").map(_.text), detail)
}
