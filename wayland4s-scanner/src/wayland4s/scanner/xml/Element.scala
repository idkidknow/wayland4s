package wayland4s.scanner.xml

import cats.data.NonEmptyVector
import cats.data.StateT
import cats.syntax.all.*
import scala.xml.Elem
import wayland4s.scanner.ParseError

private[xml] type Parsed[A] = Either[ParseError, A]

/** Attributes are read from the current element. Child decoders consume its
 *  element children from left to right in DTD order.
 */
private[xml] final case class Cursor(parent: Elem, remaining: Vector[Elem])
private[xml] type Decoder[A] = StateT[Parsed, Cursor, A]

private[xml] object Decoder {
  def inspect[A](read: Elem => Parsed[A]): Decoder[A] =
    StateT.inspectF(cursor => read(cursor.parent))

  val text: Decoder[String] = StateT.inspect(_.parent.text)

  def oneOrMore[A](
      expected: String
  )(read: Elem => Parsed[A]): Decoder[NonEmptyVector[A]] =
    StateT { cursor =>
      NonEmptyVector
        .fromVector(cursor.remaining)
        .toRight(
          ParseError.at(cursor.parent, s"expected at least one $expected")
        )
        .flatMap(_.traverse(read))
        .tupleLeft(cursor.copy(remaining = Vector.empty))
    }
}

private[xml] abstract class Element[A](val label: String) {
  protected def decoder: Decoder[A]

  final def fromElem(elem: Elem): Parsed[A] =
    if (elem.namespace != null || elem.label != label)
      Left(ParseError.at(elem, s"expected <$label>"))
    else {
      val children = elem.child.collect { case child: Elem => child }.toVector
      decoder.run(Cursor(elem, children)).flatMap { (cursor, value) =>
        cursor.remaining.headOption
          .toLeft(value)
          .leftMap(child => ParseError.at(elem, s"unexpected <${child.label}>"))
      }
    }

  final def optional: Decoder[Option[A]] = StateT { cursor =>
    cursor.remaining match {
      case head +: tail if head.label == label =>
        fromElem(head).map(a => (cursor.copy(remaining = tail), Some(a)))
      case _ => Right((cursor, None))
    }
  }

  final def many: Decoder[Vector[A]] = StateT { cursor =>
    cursor.remaining
      .traverse(fromElem)
      .tupleLeft(cursor.copy(remaining = Vector.empty))
  }
}
