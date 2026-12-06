package wayland4s.scanner

import cats.data.NonEmptyList

import cats.data.Validated
import cats.data.ValidatedNec
import cats.syntax.all.*
import scala.meta.Name
import scala.meta.Term
import scala.meta.Type
import wayland4s.scanner.xml.Arg
import wayland4s.scanner.xml.Enum
import wayland4s.scanner.xml.EnumRef
import wayland4s.scanner.xml.Interface
import wayland4s.scanner.xml.InterfaceRef
import wayland4s.scanner.xml.Message
import wayland4s.scanner.xml.Protocol

private[scanner] type Checked[A] = ValidatedNec[String, A]

private[scanner] object ProtocolResolver {
  private case class Binding(
      xml: Interface,
      symbol: Type.Name,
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
      protocols: NonEmptyList[Protocol]
  ): Checked[List[ClientInterface]] = {
    val interfaces = protocols.toList.flatMap(_.interfaces.toVector)
    interfaces
      .traverse(i => ScalaNames.typ(i.name).map(Binding(i, _)))
      .andThen { bindings =>
        scoped("interfaces")(named(bindings)(_.symbol)).andThen { entries =>
          val resolver = new Resolver(entries.map(b => b.xml.name -> b).toMap)
          entries.traverse(resolver.interface)
        }
      }
  }

  private class Resolver(bindings: Map[xml.Name, Binding]) {
    def interface(binding: Binding): Checked[ClientInterface] = {
      val i = binding.xml
      val requests =
        i.requests.toList.traverse(m => scoped(m.name.value)(message(i, m)))
      val events =
        i.events.toList.traverse(m => scoped(m.name.value)(message(i, m)))
      val enums =
        i.enums.toList.traverse(e => scoped(e.name.value)(enumeration(e)))
      scoped(i.name.value)(
        (
          requests,
          events,
          enums.andThen(es => scoped("enums")(named(es)(_.name))),
        ).mapN(ClientInterface(i, binding.symbol, _, _, _))
      )
    }

    private def enumeration(e: Enum): Checked[ClientEnum] = {
      val entries = e.entries.toList.traverse(v =>
        ScalaNames.enumEntryName(v.name).tupleLeft(v)
      )
      (ScalaNames.typ(e.name), entries.andThen(xs => named(xs)(_._2)))
        .mapN(ClientEnum(e, _, _))
    }

    private def message(i: Interface, m: Message): Checked[ClientMessage] = {
      def interfaceRef(ref: InterfaceRef) = bindings
        .get(ref.name)
        .map(_.symbol)
        .toValidNec(
          s"missing interface ${ref.name.value} (supply its XML)"
        )
      def enumRef(ref: EnumRef) = {
        val owner = ref.interface.getOrElse(i.name)
        bindings
          .get(owner)
          .filter(_.xml.enums.exists(_.name == ref.name))
          .toValidNec(s"unresolved enum ${owner.value}.${ref.name.value}")
          .andThen(b =>
            ScalaNames
              .typ(ref.name)
              .map(QualifiedName(Term.Name(b.symbol.value), _))
          )
      }
      def resolve(
          kind: Arg.Type
      ): Checked[ArgumentType] = kind match {
        case Arg.Type.Int(ref) => ref.traverse(enumRef).map(ValueType.Int(_))
        case Arg.Type.Uint(ref) => ref.traverse(enumRef).map(ValueType.Uint(_))
        case Arg.Type.Object(ref, n) =>
          ref.traverse(interfaceRef).map(ValueType.Object(_, n.exists(_.value)))
        case Arg.Type.NewId(ref) =>
          ref
            .traverse(interfaceRef)
            .map(
              _.fold[Constructor](Constructor.Dynamic)(Constructor.Static(_))
            )
        case Arg.Type.String(n) => ValueType.String(n.exists(_.value)).validNec
        case Arg.Type.Array(n) => ValueType.Array(n.exists(_.value)).validNec
        case Arg.Type.Fd => ValueType.Fd.validNec
        case Arg.Type.Fixed => ValueType.Fixed.validNec
      }
      m.args.toList
        .traverse(a => scoped(a.name.value)(resolve(a.`type`)))
        .map(ClientMessage(m, _))
    }
  }
}
