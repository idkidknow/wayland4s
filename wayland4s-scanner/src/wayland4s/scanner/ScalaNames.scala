package wayland4s.scanner

import cats.data.NonEmptyList
import cats.syntax.all.*
import scala.meta.Term
import scala.meta.Type

private[scanner] final case class QualifiedName(
    prefix: Term.Ref,
    name: Type.Name,
) {
  def term: Term.Select = Term.Select(prefix, Term.Name(name.value))
  def tpe: Type.Select = Type.Select(prefix, name)
}

private[scanner] final class PackageName private (parts: NonEmptyList[String]) {
  def ref: Term.Ref =
    parts.tail.foldLeft[Term.Ref](Term.Name(parts.head))(select)
  def rooted: Term.Ref =
    parts.toList.foldLeft[Term.Ref](Term.Name("_root_"))(select)
  private def select(prefix: Term.Ref, part: String): Term.Ref =
    Term.Select(prefix, Term.Name(part))
  def value: String = parts.toList.mkString(".")
}

private[scanner] object PackageName {
  def parse(raw: String): Either[String, PackageName] =
    NonEmptyList
      .fromList(raw.split("\\.", -1).toList)
      .filter(_.forall(_.matches("[a-zA-Z_][a-zA-Z0-9_]*")))
      .map(new PackageName(_))
      .toRight(s"invalid package: $raw")
}

private[scanner] object ScalaNames {
  private def stem(name: xml.Name): Checked[String] = {
    val word = name.value.split("_").map(_.capitalize).mkString
    Option
      .when(word.nonEmpty)(word)
      .toValidNec(s"empty Scala name for '${name.value}'")
  }

  private def identifier(word: String): String =
    if (word.headOption.exists(_.isDigit)) "_" + word else word

  def enumEntryName(name: xml.Name): Checked[Term.Name] =
    stem(name).map(word => Term.Name(identifier(word)))

  private val inherited = Set(
    "productArity",
    "productPrefix",
    "productIterator",
    "productElementNames",
    "clone",
    "eq",
    "equals",
    "finalize",
    "getClass",
    "hashCode",
    "ne",
    "notify",
    "notifyAll",
    "toString",
    "wait",
  )
  private val proxyMembers = inherited ++ Set(
    "connection",
    "interface",
    "token",
    "queue",
    "toInner",
    "events",
    "isAlive",
    "id",
    "version",
    "destroyLocal",
    "target",
    "createOn",
  )

  // global_remove -> globalRemove
  // to_string -> toString_
  private val eventMembers = inherited + "discard"
  def argumentName(name: xml.Name, message: xml.Message): Checked[Term.Name] =
    message match {
      case _: xml.Event => term(name, eventMembers)
      case _: xml.Request => term(name, inherited)
    }
  def requestName(name: xml.Name): Checked[Term.Name] = term(name, proxyMembers)
  private def term(name: xml.Name, reserved: Set[String]): Checked[Term.Name] =
    stem(name).map { n =>
      val word = n.take(1).toLowerCase(java.util.Locale.ROOT) + n.drop(1)
      Term.Name(if (reserved(word)) word + "_" else word)
    }

  private val reservedTypes = Set(
    "Proxy",
    "ClientInterface",
    "Message",
    "ClientEvent",
    "Emits",
    "EventOf",
    "EventArgsReader",
    "RequestArg",
    "ClientRequests",
    "CreationRequests",
    "Fixed",
    "Creation",
    "Handler",
    "Events",
    "Interface",
    "Incoming",
    "ClientConnection",
    "ClientException",
    "DispatchSession",
    "PreparedRead",
    "Nothing",
    "Fd",
    "EventQueue",
    "IArray",
    "Vector",
    "Int",
    "Option",
    "Byte",
    "String",
    "Unit",
    "Some",
    "None",
    "Boolean",
    "Event",
    "F",
    "J",
    "IllegalArgumentException",
    "IllegalStateException",
    "ProtocolInterface",
  )
  // wl_output -> WlOutput
  // 42 -> _42
  // message -> ProtocolMessage
  def typ(name: xml.Name): Checked[Type.Name] =
    stem(name).map { n =>
      Type.Name(if (reservedTypes(n)) "Protocol" + n else identifier(n))
    }
}
