package wayland4s.scanner

import scala.meta.*

/** Runtime names spliced into generated client bindings. */
private[scanner] object RuntimeRefs {
  private val Core = q"_root_.wayland4s.core"
  private val Client = q"$Core.client"
  private val Cats = q"_root_.wayland4s.cats"

  private def ref(pkg: Term.Ref, name: String) =
    QualifiedName(pkg, Type.Name(name))

  val ArgType = ref(Core, "ArgType").term
  val Fixed = ref(Core, "Fixed")
  val ProtocolMessage = ref(Core, "Message")

  val ClientEvent = ref(Client, "ClientEvent").tpe
  val ClientInterface = ref(Client, "ClientInterface").tpe
  val ClientRequests = ref(Client, "ClientRequests").term
  val CreationRequests = ref(Client, "CreationRequests").tpe
  val Emits = ref(Client, "Emits").tpe
  val EventArgsReader = ref(Client, "EventArgsReader").tpe
  val Proxy = ref(Client, "Proxy").tpe
  val ReceivedFd = ref(Client, "ReceivedFd").tpe
  val RequestArg = ref(Client, "RequestArg").term

  val CatsCreationRequests = ref(Cats, "CreationRequests").tpe
  val CatsRequests = ref(Cats, "Requests").tpe
}
