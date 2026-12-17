package wayland4s.scanner

import RuntimeRefs.*
import scala.meta.*
import scala.meta.dialects.Scala3
import ScalaSource.*

private[scanner] object RequestMethod {
  private def definition(
      request: ClientRequest,
      returnType: Type,
      paramss: List[List[Term.Param]],
      body: Term,
      annotations: List[Mod] = Nil,
      tags: List[String] = Nil,
  ): Defn.Def = {
    val mods = annotations ++ deprecated(request.message.xml.deprecatedSince)
    val tparams = Option
      .when(request.constructor.contains(Constructor.Dynamic))(tparam"J")
      .toList
    val method =
      q"..$mods def ${request.name}[..$tparams](...$paramss): $returnType = $body"
    method.copyWithComments(begComment = messageDoc(request.message.xml, tags))
  }

  def suspended(owner: xml.Name, request: ClientRequest): Defn.Def = {
    val params =
      request.message.args.flatMap(ArgumentType.catsRequestParameters)
    val args = request.message.args.flatMap { arg =>
      val n = arg.name
      arg.kind match {
        case Constructor.Dynamic =>
          List(q"__interface.descriptor", q"__version")
        case Constructor.Static(_) => Nil
        case ValueType.Object(_, true) =>
          List(q"$n.map(_.toInner)")
        case ValueType.Object(_, false) =>
          List(q"$n.toInner")
        case _ => List(n)
      }
    }
    val call =
      if (request.constructor.contains(Constructor.Dynamic))
        q"_.${request.name}[J](..$args)"
      else q"_.${request.name}(..$args)"
    val (returnType, body) = request.constructor match {
      case None =>
        (t"F[Unit]", q"$CatsClientRequests.send(__self)($call)")
      case Some(constructor) =>
        val target = ArgumentType.created(constructor)
        (
          t"$CatsCreation[F, $target]",
          q"$CatsClientRequests.construct(__self)($call)",
        )
    }
    val targetName = Lit.String(s"${owner.value}_${request.name.value}")
    definition(
      request,
      returnType,
      Option.when(params.nonEmpty)(params).toList,
      body,
      List(mod"@_root_.scala.annotation.targetName($targetName)"),
      tags = requestErrors(request, suspended = true),
    )
  }

  def management(owner: Type, i: ClientInterface): List[Stat] = {
    val destructors = i.requests.filter(
      _.message.xml.`type`.contains(xml.MessageType.Destructor)
    )
    val result = t"_root_.cats.effect.Resource[F, ${CatsProxy.tpe}[F, $owner]]"
    def target(suffix: String): Mod = {
      val name = Lit.String(s"${i.xml.name.value}_managed_$suffix")
      mod"@_root_.scala.annotation.targetName($name)"
    }
    val explicit = destructors.collect {
      case r if r.constructor.isEmpty =>
        val params = r.message.args.flatMap(ArgumentType.catsRequestParameters)
        val args = r.message.args.map(_.name)
        val destroy =
          if (args.isEmpty) q"_.${r.name}" else q"_.${r.name}(..$args)"
        definition(
          r,
          result,
          Option.when(params.nonEmpty)(params).toList,
          q"$CatsClientRequests.manage(__self)($destroy)",
          List(target(r.name.value)),
          tags = "\nRelease sends this request or cleans up locally on a failed connection." ::
            r.message.xml.since.filter(_.value > 1).toList.map { v =>
              s"Below version ${v.value}, release fails with `InvalidArgument`."
            },
        )
    }
    val methods = Option.when(explicit.nonEmpty)(
      q"extension [F[_]](__self: $CatsManagedBy[F, $owner]) { ..$explicit }"
    )
    val default: Option[(Term, String)] = destructors match {
      case Nil =>
        Some((q"__self.local", "Release destroys the proxy locally."))
      case r :: Nil if r.message.args.isEmpty =>
        val body = r.message.xml.since.filter(_.value > 1) match {
          case None => q"__self.managedBy.${r.name}"
          case Some(since) =>
            q"$CatsClientRequests.manage(__self.managedBy, localBefore = ${Lit.Int(since.value)})(_.${r.name})"
        }
        Some(
          (
            body,
            s"Release sends `${r.name.value}`. Older proxy versions and failed connections use local cleanup.",
          )
        )
      case _ => None
    }
    val auto = default.map { case (body, doc) =>
      val mods = List(target("default"))
      val method = q"..$mods def managed: $result = $body"
        .copyWithComments(begComment = documentation(doc))
      q"extension [F[_]](__self: $CatsCreation[F, $owner]) { $method }"
    }
    List(auto, methods).flatten
  }

  private def encode(a: Argument[RequestArgType]): List[Term] = {
    val n = a.name
    def optional(nullable: Boolean): Term =
      if (nullable) n else q"Some($n)"
    def bits(ref: Option[QualifiedName]): Term =
      if (ref.isDefined) q"$n.bits" else n
    a.kind match {
      case ValueType.Int(ref) => List(q"$RequestArg.SInt(${bits(ref)})")
      case ValueType.Uint(ref) => List(q"$RequestArg.UInt(${bits(ref)})")
      case ValueType.Fixed => List(q"$RequestArg.Fixed($n.bits)")
      case ValueType.Fd => List(q"$RequestArg.Fd($n)")
      case ValueType.String(nullable) =>
        List(q"$RequestArg.Str(${optional(nullable)})")
      case ValueType.Array => List(q"$RequestArg.Arr($n)")
      case ValueType.Object(_, nullable) =>
        List(q"$RequestArg.Obj(${optional(nullable)})")
      case Constructor.Dynamic =>
        List(
          q"$RequestArg.Str(Some(__interface.name))",
          q"$RequestArg.UInt(__version)",
          q"$RequestArg.NewId",
        )
      case Constructor.Static(_) => List(q"$RequestArg.NewId")
    }
  }

  private def requestErrors(
      request: ClientRequest,
      suspended: Boolean = false,
  ): List[String] = {
    val m = request.message
    val creates = request.constructor.isDefined
    val invalid = List(
      Option
        .when(m.xml.since.exists(_.value > 1))("the proxy version is too low"),
      Option.when(creates)("the selected queue belongs to another connection"),
      Option.when(request.constructor.contains(Constructor.Dynamic))(
        "the bind version is invalid"
      ),
      Option.when(m.args.exists(_.kind.isInstanceOf[ValueType.Object]))(
        "a proxy belongs to another connection"
      ),
      Option.when(m.args.exists(_.kind.isInstanceOf[ValueType.String]))(
        "a string contains an embedded NUL"
      ),
    ).flatten
    val closed = if (creates) "connection or queue" else "connection"
    val error = ClientException.syntax.stripPrefix("_root_.")
    def entry(kind: String, reason: String): String =
      if (suspended) s"  - [[$error.$kind]] if $reason."
      else s"@throws $error.$kind if $reason."
    List(
      Option.when(suspended)(
        if (creates) "\nAcquisition can fail with"
        else "\nThe effect can fail with"
      ),
      Option.when(invalid.nonEmpty)(
        entry("InvalidArgument", invalid.mkString(" or "))
      ),
      Some(
        entry("InvalidState", s"a proxy was destroyed or the $closed is closed")
      ),
      Option.when(creates)(
        entry("OperationFailed", "libwayland cannot create the proxy")
      ),
      Some(
        entry(
          "ConnectionFailure",
          "the connection has failed or fails during the request",
        )
      ),
    ).flatten
  }

  def synchronous(
      owner: Type.Name,
      request: ClientRequest,
      opcode: Int,
  ): Stat = {
    val m = request.message
    val args = m.args.flatMap(encode)
    val slot = Lit.Int(opcode)
    val body = request.constructor match {
      case None => q"$ClientRequests.send(__self, $slot, ..$args)"
      case Some(Constructor.Static(ref)) =>
        q"$ClientRequests.construct(__self, $slot, ${ref.term}, None, ..$args)"
      case Some(Constructor.Dynamic) =>
        q"$ClientRequests.construct(__self, $slot, __interface, Some(__version), ..$args)"
    }
    val receiver =
      if (request.constructor.isDefined) t"$CreationRequests[$owner]"
      else t"$Proxy[$owner]"
    val method =
      definition(
        request,
        request.constructor.fold[Type](t"Unit")(c =>
          t"$Proxy[${ArgumentType.created(c)}]"
        ),
        List(request.params),
        body,
        tags = requestErrors(request),
      )
    q"extension (__self: $receiver) { $method }"
  }

}
