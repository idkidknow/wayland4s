package wayland4s.scanner

import RuntimeRefs.*
import scala.meta.*
import scala.meta.dialects.Scala3
import ScalaSource.*

private[scanner] object CatsEvents {
  private def hasHandles(e: ClientEvent): Boolean =
    e.message.args.exists(_.kind match {
      case Constructor.Static(_) | ValueType.Object(_, _) | ValueType.Fd => true
      case _ => false
    })

  private def alias(
      member: QualifiedName,
      mods: List[Mod] = Nil,
  ): List[Stat] = {
    val name = member.name
    List(
      q"..$mods type $name = ${member.tpe}",
      q"..$mods val ${Pat.Var(Term.Name(name.value))} = ${member.term}",
    )
  }

  private def wrap(a: Argument[EventArgType]): Term = {
    val value = q"__event.${a.name}"
    a.kind match {
      case Constructor.Static(_) => q"${CatsProxy.term}.fromInner[F]($value)"
      case ValueType.Object(_, _) =>
        q"$value.map(p => ${CatsProxy.term}.fromInner[F](p))"
      case ValueType.Fd => q"${CatsFd.term}.fromInner[F]($value)"
      case _ => value
    }
  }

  private def views(core: QualifiedName, i: ClientInterface): List[Stat] = {
    val family = QualifiedName(core.term, Type.Name("Event"))
    val raw = family.tpe
    if (i.events.isEmpty) {
      val message = Lit.String(s"${i.xml.name.value} has no events")
      List(
        q"type Event[F[_]] = Nothing",
        q"protected def view[F[_]: _root_.cats.effect.Async](__raw: $raw): Event[F] = throw new _root_.java.lang.AssertionError($message)",
      )
    } else if (!i.events.exists(hasHandles))
      List(
        q"type Event[F[_]] = $raw",
        q"val Event = ${family.term}",
        q"protected def view[F[_]: _root_.cats.effect.Async](__raw: $raw): Event[F] = __raw",
      )
    else {
      // Keep data-only cases in the union so matches remain exhaustive without
      // wrapping or copying those values.
      val members = i.events.flatMap { e =>
        val mods = deprecated(e.message.xml.deprecatedSince)
        if (!hasHandles(e)) alias(QualifiedName(family.term, e.name), mods)
        else {
          val fields = e.message.args.map(ArgumentType.catsEventField)
          val wrapper = q"..$mods final case class ${e.name}[F[_]](..$fields)"
          List(wrapper.copyWithComments(begComment = messageDoc(e.message.xml)))
        }
      }
      val eventType = i.events
        .map { e =>
          val tpe = Type.Select(Term.Name("Event"), e.name)
          if (hasHandles(e)) t"$tpe[F]" else tpe
        }
        .reduceLeft[Type]((a, b) => t"$a | $b")
      val cases = i.events.map { e =>
        val cls = QualifiedName(family.term, e.name).tpe
        val body =
          if (!hasHandles(e)) q"__event"
          else {
            val args = e.message.args.map(wrap)
            q"Event.${Term.Name(e.name.value)}[F](..$args)"
          }
        p"case __event: $cls => $body"
      }
      val mods = Option
        .when(i.events.exists(_.message.xml.deprecatedSince.isDefined))(
          mod"""@_root_.scala.annotation.nowarn("cat=deprecation")"""
        )
        .toList
      List(
        q"..$mods type Event[F[_]] = $eventType",
        q"object Event { ..$members }",
        q"..$mods protected def view[F[_]: _root_.cats.effect.Async](__raw: $raw): Event[F] = __raw match { ..case $cases }",
      )
    }
  }

  def interface(core: QualifiedName, i: ClientInterface): List[Stat] = {
    val tpe = core.tpe
    val name = Term.Name(i.name.value)
    val enums = i.enums.flatMap(e => alias(QualifiedName(core.term, e.name)))
    val members = enums ++ views(core, i)
    val base = Init(
      t"$CatsInterface[$tpe]",
      Name.Anonymous(),
      List(Term.ArgClause(List(core.term))),
    )
    val events = Option.when(i.events.nonEmpty) {
      val target = Lit.String(s"${i.xml.name.value}_events")
      val event = Type.Select(name, Type.Name("Event"))
      val annotation = mod"@_root_.scala.annotation.targetName($target)"
      val method =
        q"$annotation def events: $CatsEventsType[F, $event[F]] = $name.events(__self)"
      q"extension [F[_]](__self: ${CatsProxy.tpe}[F, $tpe]) { $method }"
    }
    List(
      q"type ${i.name} = $tpe",
      q"object $name extends $base { ..$members }",
    ) ++ events
  }
}
