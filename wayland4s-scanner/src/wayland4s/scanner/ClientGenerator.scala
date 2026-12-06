package wayland4s.scanner

import wayland4s.scanner.xml.Message
import wayland4s.scanner.xml.MessageType
import scala.meta.*
import scala.meta.dialects.Scala3
import ScalaSource.*

private[scanner] object ClientGenerator {
  def generate(
      target: ProtocolInput,
      imports: List[ProtocolInput],
  ): Checked[Source] =
    ProtocolResolver.resolve(target, imports).map { interfaces =>
      ScalaSource(
        target.pkg.ref,
        target.protocol.copyright,
        interfaces.flatMap(interface),
      )
    }

  private def argument(a: Argument[RequestArgType]): Term = {
    val argType = q"_root_.wayland4s.core.ArgType"
    def nullableFlag(nullable: Boolean): Term =
      q"nullable = ${Lit.Boolean(nullable)}"
    a.kind match {
      case ValueType.Int(_) => q"$argType.SInt"
      case ValueType.Uint(_) => q"$argType.UInt"
      case ValueType.Fixed => q"$argType.Fixed"
      case ValueType.Fd => q"$argType.Fd"
      case ValueType.String(nullable) =>
        q"$argType.Str(${nullableFlag(nullable)})"
      case ValueType.Array(nullable) =>
        q"$argType.Arr(${nullableFlag(nullable)})"
      case ValueType.Object(ref, nullable) =>
        val interface =
          ref.fold[Term](q"None")(r => q"Some(${r.term})")
        if (nullable) q"$argType.Obj($interface, nullable = true)"
        else q"$argType.Obj($interface)"
      case Constructor.Static(ref) =>
        q"$argType.NewId(${ref.term})"
      case Constructor.Dynamic => q"$argType.DynamicNewId"
    }
  }

  private def message(bound: ClientMessage[Message, RequestArgType]): Term = {
    val m = bound.xml
    val args = bound.args.map(argument)
    val flags =
      m.since
        .filter(_.value != 1)
        .toList
        .map(v => q"since = ${Lit.Int(v.value)}") ++
        Option.when(m.`type`.contains(MessageType.Destructor))(
          q"destructor = true"
        )
    q"Message(${Lit.String(m.name.value)}, Vector(..$args), ..$flags)"
  }

  private def enumeration(bound: ClientEnum): List[Stat] = {
    val e = bound.xml
    val n = bound.name
    val alias = q"opaque type $n = Int"
    val bits = List(
      q"def fromBits(bits: Int): $n = bits",
      q"extension (value: $n) def bits: Int = value",
    )
    val masks =
      if (e.bitfield.exists(_.value))
        List(
          q"extension (value: $n) def |(mask: $n): $n = value | mask",
          q"extension (value: $n) def contains(mask: $n): Boolean = (value & mask) == mask",
        )
      else Nil
    val entries = bound.entries.map { (v, name) =>
      val mods = deprecated(v.deprecatedSince)
      val entry =
        q"..$mods val ${Pat.Var(name)}: $n = ${Lit.Int(v.value.bits)}"
      entry.copyWithComments(begComment =
        documentation(
          docText(v.description, v.summary),
          v.since.filter(_.value > 1),
        )
      )
    }
    val members = bits ++ masks ++ entries
    List(
      alias.copyWithComments(begComment =
        documentation(docText(e.description), e.since)
      ),
      q"object ${Term.Name(n.value)} { ..$members }",
    )
  }

  private def interface(bound: ClientInterface): List[Stat] = {
    val i = bound.xml
    val t = bound.name
    val obj = Term.Name(t.value)
    val eventType = Type.Select(obj, Type.Name("Event"))
    val marker = q"sealed trait $t extends Emits[$eventType]"
    val requests = bound.requests.map(r => message(r.message))
    val events = bound.events.map(e => message(e.message))
    val fields = List(
      q"val frozen = ${Lit.Boolean(i.frozen.exists(_.value))}",
      q"val name = ${Lit.String(i.name.value)}",
      q"val version = ${Lit.Int(i.version.value)}",
      q"lazy val requests: Vector[Message] = Vector(..$requests)",
      q"lazy val events: Vector[Message] = Vector(..$events)",
    )
    val members =
      fields ++ bound.enums.flatMap(enumeration) ++ ClientEvents.members(
        bound
      ) ++
        bound.requests.zipWithIndex.map((m, opcode) =>
          RequestMethod.synchronous(t, m, opcode)
        )
    List(
      marker.copyWithComments(begComment =
        documentation(docText(i.description))
      ),
      q"object $obj extends ClientInterface[$t] { ..$members }",
    )
  }
}
