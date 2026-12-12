package wayland4s.scanner

import RuntimeRefs.*
import scala.meta.*
import scala.meta.dialects.Scala3

private[scanner] object CatsRequests {
  private def members(corePkg: PackageName, i: ClientInterface): List[Stat] = {
    val core = QualifiedName(corePkg.rooted, i.name)
    val t = core.tpe
    val (constructors, ordinary) =
      i.requests.partition(_.constructor.isDefined)
    def adapters(
        receiver: Type,
        methods: List[ClientRequest],
    ): Option[Stat] =
      Option.when(methods.nonEmpty) {
        val members = methods.map(RequestMethod.suspended(i.xml.name, _))
        q"extension [F[_]](__self: $receiver) { ..$members }"
      }

    CatsEvents.interface(core, i) ++ List(
      adapters(t"$CatsCreationRequests[F, $t]", constructors),
      adapters(t"${CatsProxy.tpe}[F, $t]", ordinary),
    ).flatten
  }

  def source(
      pkg: PackageName,
      target: ProtocolInput,
      interfaces: List[ClientInterface],
      objectName: Term.Name,
  ): Source = {
    val extensions = interfaces.flatMap(members(target.pkg, _))
    ScalaSource(
      pkg.ref,
      target.protocol.copyright,
      List(q"object $objectName { ..$extensions }"),
    )
  }
}
