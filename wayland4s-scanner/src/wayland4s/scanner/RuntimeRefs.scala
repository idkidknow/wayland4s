package wayland4s.scanner

import scala.meta.*

/** Runtime names spliced into generated client bindings. */
private[scanner] object RuntimeRefs {
  private val Core = q"_root_.wayland4s.core"
  private val Client = q"$Core.client"
  private val Cats = q"_root_.wayland4s.cats.client"

  private def ref(pkg: Term.Ref, name: String) =
    QualifiedName(pkg, Type.Name(name))

  val ArgType = ref(Core, "ArgType").term
  val Fixed = ref(Core, "Fixed")
  val ProtocolMessage = ref(Core, "Message")

  val ClientEvent = ref(Client, "ClientEvent").tpe
  val ClientException = ref(Client, "ClientException").term
  val ClientInterface = ref(Client, "ClientInterface").tpe
  val ClientRequests = ref(Client, "ClientRequests").term
  val CreationRequests = ref(Client, "CreationRequests").tpe
  val Emits = ref(Client, "Emits").tpe
  val EventArgsReader = ref(Client, "EventArgsReader").tpe
  val Fd = ref(Client, "Fd").tpe
  val ObjectRef = ref(Client, "ObjectRef").tpe
  val Proxy = ref(Client, "Proxy").tpe
  val RequestArg = ref(Client, "RequestArg").term

  val CatsCreationRequests = ref(Cats, "CreationRequests").tpe
  val CatsProxy = ref(Cats, "Proxy")
  val CatsFd = ref(Cats, "Fd")
  val CatsInterface = ref(Cats, "Interface").tpe
  val CatsEventsType = ref(Cats, "Events").tpe
  val CatsCreation = ref(Cats, "Creation").tpe
  val CatsClientRequests = ref(Cats, "ClientRequests").term
}
