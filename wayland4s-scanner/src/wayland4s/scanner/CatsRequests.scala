package wayland4s.scanner

import scala.meta.*
import scala.meta.dialects.Scala3

private[scanner] object CatsRequests {
  private def members(corePkg: PackageName, i: ClientInterface): List[Stat] = {
    val t = QualifiedName(corePkg.rooted, i.name).tpe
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

    List(
      adapters(t"CreationRequests[F, $t]", constructors),
      adapters(t"Requests[F, $t]", ordinary),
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
      List(
        q"import _root_.wayland4s.cats.CreationRequests",
        q"import _root_.wayland4s.cats.Requests",
        q"object $objectName { ..$extensions }",
      ),
    )
  }
}
