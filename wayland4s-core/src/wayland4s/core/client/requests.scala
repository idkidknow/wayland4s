package wayland4s.core.client

/** Low-level entry points for scanner-generated request methods. The caller
 *  must supply the target interface's request opcode and its arguments in wire
 *  order, with the types and nullability from the protocol signature. Use
 *  `construct` for a `new_id`, passing its interface and, for a dynamic
 *  `new_id`, the same version encoded in the arguments.
 */
object ClientRequests {
  def send[I](
      target: Proxy[I],
      opcode: Int,
      args: RequestArg*
  ): Unit =
    target.connection.send(target, opcode, args)

  def construct[I, J](
      factory: CreationRequests[I],
      opcode: Int,
      interface: ClientInterface[J],
      version: Option[Int],
      args: RequestArg*
  ): Proxy[J] = {
    val target = factory.target
    target.connection.construct(
      target,
      opcode,
      interface,
      version,
      args,
      factory.queue,
    )
  }
}

enum RequestArg {
  case SInt(bits: Int)
  case UInt(bits: Int)
  case Fixed(bits: Int)
  case Str(value: Option[String])
  case Obj(value: Option[Proxy[?]])
  case NewId
  case Arr(value: Option[IArray[Byte]])
  case Fd(value: Int)
}
