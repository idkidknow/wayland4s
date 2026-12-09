package wayland4s.scanner

import scala.meta.*

private[scanner] object ArgumentType {
  def eventField(arg: Argument[EventArgType]): Term.Param = {
    val tpe = arg.kind match {
      case Constructor.Static(ref) => t"Proxy[${ref.tpe}]"
      case kind: ValueType => scalaType(kind)
    }
    param"${arg.name}: $tpe"
  }

  private def scalaType(kind: ValueType): Type = {
    def integer(ref: Option[QualifiedName]): Type =
      ref.fold[Type](t"Int")(_.tpe)
    def optional(base: Type, nullable: Boolean): Type =
      if (nullable) t"Option[$base]" else base

    kind match {
      case ValueType.Int(ref) => integer(ref)
      case ValueType.Uint(ref) => integer(ref)
      case ValueType.Fixed => t"Fixed"
      case ValueType.Fd => t"ReceivedFd"
      case ValueType.String(nullable) => optional(t"String", nullable)
      case ValueType.Array(nullable) =>
        optional(t"IArray[Byte]", nullable)
      case ValueType.Object(ref, _) =>
        val proxy = ref.fold[Type](t"Proxy[?]")(r => t"Proxy[${r.tpe}]")
        t"Option[$proxy]"
    }
  }
}
