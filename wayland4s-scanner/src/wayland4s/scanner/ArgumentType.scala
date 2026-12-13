package wayland4s.scanner

import RuntimeRefs.*
import scala.meta.*

private[scanner] object ArgumentType {
  def created(target: Constructor): Type = target match {
    case Constructor.Dynamic => t"J"
    case Constructor.Static(ref) => ref.tpe
  }

  def requestParameters(arg: Argument[RequestArgType]): List[Term.Param] =
    arg.kind match {
      case Constructor.Dynamic =>
        List(
          param"__interface: ${RuntimeRefs.ClientInterface}[J]",
          param"__version: Int",
        )
      case Constructor.Static(_) => Nil
      case kind: ValueType =>
        List(param"${arg.name}: ${scalaType(kind, event = false)}")
    }

  private def catsProxy(ref: Option[QualifiedName]): Type =
    t"${CatsProxy.tpe}[F, ${ref.fold[Type](t"?")(_.tpe)}]"

  def catsRequestParameters(arg: Argument[RequestArgType]): List[Term.Param] =
    arg.kind match {
      case Constructor.Dynamic =>
        List(param"__interface: $CatsInterface[J]", param"__version: Int")
      case ValueType.Object(ref, nullable) =>
        val proxy = catsProxy(ref)
        val tpe = if (nullable) t"Option[$proxy]" else proxy
        List(param"${arg.name}: $tpe")
      case _ => requestParameters(arg)
    }

  def catsEventField(arg: Argument[EventArgType]): Term.Param = {
    val tpe = arg.kind match {
      case Constructor.Static(ref) => catsProxy(Some(ref))
      case ValueType.Object(ref, _) => t"$ObjectRef[${catsProxy(ref)}]"
      case ValueType.Fd => t"${CatsFd.tpe}[F]"
      case kind: ValueType => scalaType(kind, event = true)
    }
    param"${arg.name}: $tpe"
  }

  def eventField(arg: Argument[EventArgType]): Term.Param = {
    val tpe = arg.kind match {
      case Constructor.Static(ref) => t"$Proxy[${ref.tpe}]"
      case kind: ValueType => scalaType(kind, event = true)
    }
    param"${arg.name}: $tpe"
  }

  private def scalaType(kind: ValueType, event: Boolean): Type = {
    def integer(ref: Option[QualifiedName]): Type =
      ref.fold[Type](t"Int")(_.tpe)
    def optional(base: Type, nullable: Boolean): Type =
      if (nullable) t"Option[$base]" else base

    kind match {
      case ValueType.Int(ref) => integer(ref)
      case ValueType.Uint(ref) => integer(ref)
      case ValueType.Fixed => Fixed.tpe
      case ValueType.Fd => if (event) Fd else t"Int"
      case ValueType.String(nullable) => optional(t"String", nullable)
      case ValueType.Array(nullable) =>
        optional(t"IArray[Byte]", nullable)
      case ValueType.Object(ref, nullable) =>
        val target = ref.fold[Type](t"?")(_.tpe)
        val proxy = t"$Proxy[$target]"
        if (event) t"$ObjectRef[$proxy]" else optional(proxy, nullable)
    }
  }
}
