package wayland4s.scanner

import RuntimeRefs.*
import scala.meta.*
import scala.meta.dialects.Scala3
import ScalaSource.*

private[scanner] object ClientEvents {
  private def decode(
      i: ClientInterface,
      a: Argument[EventArgType],
      index: Int,
  ): Term = {
    val slot = Lit.Int(index)
    def integer(ref: Option[QualifiedName]): Term = {
      val bits = q"args.int($slot)"
      ref.fold[Term](bits)(r => q"${r.term}.fromBits($bits)")
    }
    def maybeNull(read: Term, nullable: Boolean): Term =
      if (nullable) read
      else {
        val error =
          Lit.String(
            s"missing ${i.xml.name.value} event argument ${a.wireName.value}"
          )
        q"$read.getOrElse(throw new IllegalStateException($error))"
      }

    a.kind match {
      case ValueType.Int(ref) => integer(ref)
      case ValueType.Uint(ref) => integer(ref)
      case ValueType.Fixed => q"${Fixed.term}.fromBits(args.int($slot))"
      case ValueType.Fd => q"args.fd($slot)"
      case ValueType.String(nullable) =>
        maybeNull(q"args.string($slot)", nullable)
      case ValueType.Array(nullable) =>
        maybeNull(q"args.array($slot)", nullable)
      case ValueType.Object(_, _) => q"args.obj($slot)"
      case Constructor.Static(ref) =>
        q"args.newId[${ref.tpe}]($slot)"
    }
  }

  def members(i: ClientInterface): List[Stat] = {
    val classes = i.events.map { event =>
      val fields = event.message.args.map(ArgumentType.eventField)
      val mods = deprecated(event.message.xml.deprecatedSince)
      val closeFds = event.message.args.collect {
        case Argument(_, name, ValueType.Fd) => q"$name.close()"
      }
      val members = Option
        .when(closeFds.nonEmpty)(
          q"override def discard(): Unit = { ..$closeFds }"
        )
        .toList
      val cls =
        q"..$mods final case class ${event.name}(..$fields) extends Event { ..$members }"
      cls.copyWithComments(begComment = messageDoc(event.message.xml))
    }
    val known = i.events.zipWithIndex.map { (event, opcode) =>
      val args =
        event.message.args.zipWithIndex.map((a, index) => decode(i, a, index))
      p"case ${Lit.Int(opcode)} => Event.${Term.Name(event.name.value)}(..$args)"
    }
    val error = Lit.String(s"unknown ${i.xml.name.value} event opcode ")
    val cases =
      known :+ p"case other => throw new IllegalArgumentException($error + other)"
    val mods = Option
      .when(i.events.exists(_.message.xml.deprecatedSince.isDefined))(
        mod"""@_root_.scala.annotation.nowarn("cat=deprecation")"""
      )
      .toList
    val eventParent = parent(t"${RuntimeRefs.ClientEvent}[${i.name}]")
    List(
      q"sealed trait Event extends $eventParent",
      q"object Event { ..$classes }",
      q"..$mods def decode(opcode: Int, args: $EventArgsReader): Event = opcode match { ..case $cases }",
    )
  }
}
