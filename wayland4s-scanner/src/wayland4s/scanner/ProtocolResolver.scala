package wayland4s.scanner

import cats.data.Validated
import cats.data.ValidatedNec
import cats.syntax.all.*
import scala.meta.Name
import wayland4s.scanner.xml.Arg
import wayland4s.scanner.xml.Enum
import wayland4s.scanner.xml.EnumRef
import wayland4s.scanner.xml.Event
import wayland4s.scanner.xml.Interface
import wayland4s.scanner.xml.InterfaceRef
import wayland4s.scanner.xml.Message
import wayland4s.scanner.xml.Protocol
import wayland4s.scanner.xml.Request

private[scanner] type Checked[A] = ValidatedNec[String, A]

private[scanner] final case class ProtocolInput(
    protocol: Protocol,
    pkg: PackageName,
)

private[scanner] object ProtocolResolver {
  private case class Binding(
      xml: Interface,
      pkg: PackageName,
      symbol: QualifiedName,
  )

  private def unique[A](items: List[A], key: A => String)(
      error: (String, List[A]) => String
  ): Checked[Unit] =
    items.groupBy(key).toList.sortBy(_._1).traverse_ { (name, group) =>
      Validated.condNec(group.size == 1, (), error(name, group))
    }

  private def named[A](items: List[A])(name: A => Name): Checked[List[A]] =
    unique(items, a => name(a).value)((key, _) => s"duplicate Scala name $key")
      .as(items)

  private def scoped[A](scope: String)(result: Checked[A]): Checked[A] =
    result.leftMap(_.map(detail => s"$scope: $detail"))

  def resolve(
      target: ProtocolInput,
      imports: List[ProtocolInput],
  ): Checked[List[ClientInterface]] = {
    def bindings(input: ProtocolInput) =
      input.protocol.interfaces.toVector.toList.traverse { i =>
        ScalaNames
          .typ(i.name)
          .map(n => Binding(i, input.pkg, QualifiedName(input.pkg.rooted, n)))
      }
    (bindings(target), imports.traverse(bindings)).tupled.andThen {
      (local, dependencies) =>
        val all = local ++ dependencies.flatten
        val wireNames = unique(all, _.xml.name.value)((name, group) =>
          s"duplicate interface $name in ${group.map(_.pkg.value).mkString(", ")}"
        )
        val scalaNames =
          all.groupBy(_.pkg.value).toList.sortBy(_._1).traverse_ {
            (pkg, group) =>
              scoped(s"interfaces in $pkg")(named(group)(_.symbol.name)).void
          }
        (wireNames, scalaNames)
          .mapN { (_, _) =>
            new Resolver(all.map(b => b.xml.name -> b).toMap)
          }
          .andThen(resolver => local.traverse(resolver.interface))
    }
  }

  private class Resolver(bindings: Map[xml.Name, Binding]) {
    def interface(binding: Binding): Checked[ClientInterface] = {
      val i = binding.xml
      val requests =
        i.requests.toList.traverse(m => scoped(m.name.value)(request(i, m)))
      val events =
        i.events.toList.traverse(m => scoped(m.name.value)(event(i, m)))
      val enums =
        i.enums.toList.traverse(e => scoped(e.name.value)(enumeration(e)))
      scoped(i.name.value)(
        (
          requests.andThen(rs => scoped("requests")(named(rs)(_.name))),
          events.andThen(es => scoped("events")(named(es)(_.name))),
          enums.andThen(es => scoped("enums")(named(es)(_.name))),
        ).mapN(ClientInterface(i, binding.symbol.name, _, _, _))
      )
    }

    private def enumeration(e: Enum): Checked[ClientEnum] = {
      val entries = e.entries.toList.traverse(v =>
        ScalaNames.enumEntryName(v.name).tupleLeft(v)
      )
      (ScalaNames.typ(e.name), entries.andThen(xs => named(xs)(_._2)))
        .mapN(ClientEnum(e, _, _))
    }

    private def request(i: Interface, m: Request): Checked[ClientRequest] = {
      val message = arguments(i, m)(ref =>
        ref
          .fold[Constructor](Constructor.Dynamic)(Constructor.Static(_))
          .validNec
      )
      (ScalaNames.requestName(m.name), message).tupled.andThen { (name, msg) =>
        val ids = msg.args.collect { case Argument(_, _, target: Constructor) =>
          target
        }
        val constructor = ids match {
          case Nil => Option.empty[Constructor].validNec
          case id :: Nil => Some(id).validNec
          case _ => "multiple request new_ids".invalidNec
        }
        val params = msg.args.flatMap(ArgumentType.requestParameters)
        (constructor, named(params)(_.name)).mapN((c, ps) =>
          ClientRequest(name, msg, ps, c)
        )
      }
    }

    private def event(i: Interface, m: Event): Checked[ClientEvent] = {
      val message = arguments(i, m)(ref =>
        ref
          .map(Constructor.Static.apply)
          .toValidNec("libwayland needs an interface for an event new_id")
      ).andThen(msg => named(msg.args)(_.name).as(msg))
      (ScalaNames.typ(m.name), message).mapN(ClientEvent.apply)
    }

    private def arguments[M <: Message, N <: Constructor](i: Interface, m: M)(
        newId: Option[QualifiedName] => Checked[N]
    ): Checked[ClientMessage[M, ValueType | N]] = {
      def interfaceRef(ref: InterfaceRef) = bindings
        .get(ref.name)
        .map(_.symbol)
        .toValidNec(
          s"missing interface ${ref.name.value} (use --import-protocol XML=PACKAGE)"
        )
      def enumRef(ref: EnumRef) = {
        val owner = ref.interface.getOrElse(i.name)
        bindings
          .get(owner)
          .filter(_.xml.enums.exists(_.name == ref.name))
          .toValidNec(s"unresolved enum ${owner.value}.${ref.name.value}")
          .andThen(b =>
            ScalaNames.typ(ref.name).map(QualifiedName(b.symbol.term, _))
          )
      }
      def resolve(
          kind: Arg.Type
      ): Checked[ValueType | N] = kind match {
        case Arg.Type.Int(ref) => ref.traverse(enumRef).map(ValueType.Int(_))
        case Arg.Type.Uint(ref) => ref.traverse(enumRef).map(ValueType.Uint(_))
        case Arg.Type.Object(ref, n) =>
          ref.traverse(interfaceRef).map(ValueType.Object(_, n.exists(_.value)))
        case Arg.Type.NewId(ref) =>
          ref.traverse(interfaceRef).andThen(newId)
        case Arg.Type.String(n) => ValueType.String(n.exists(_.value)).validNec
        case Arg.Type.Array(n) => ValueType.Array(n.exists(_.value)).validNec
        case Arg.Type.Fd => ValueType.Fd.validNec
        case Arg.Type.Fixed => ValueType.Fixed.validNec
      }
      m.args.toList
        .traverse { a =>
          scoped(a.name.value)(
            (ScalaNames.argumentName(a.name, m), resolve(a.`type`))
              .mapN(Argument(a.name, _, _))
          )
        }
        .map(ClientMessage(m, _))
    }
  }
}
