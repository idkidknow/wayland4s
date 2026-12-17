package wayland4s.core.client

/** Low-level entry points for scanner-generated request methods. The caller
 *  must supply the target interface's request opcode and its arguments in wire
 *  order, with the types and nullability from the protocol signature. Use
 *  `construct` for a `new_id`, passing its interface and, for a dynamic
 *  `new_id`, the same version encoded in the arguments.
 */
object ClientRequests {

  /** Send a request that does not create an object.
   *
   *  @throws ClientException.InvalidArgument
   *    for an unknown opcode, an unsupported request version, a foreign proxy,
   *    an embedded NUL or an attempt to destroy the display.
   *  @throws ClientException.InvalidState
   *    if the connection is closed or a proxy was destroyed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or libwayland reports a fatal error while
   *    sending the request.
   */
  def send[I](
      target: Proxy[I],
      opcode: Int,
      args: RequestArg*
  ): Unit =
    target.connection.send(target, opcode, args)

  /** Send a constructor request and register its new proxy.
   *
   *  @throws ClientException.InvalidArgument
   *    for an unknown opcode, an unsupported request or bind version, a foreign
   *    proxy or queue, or an embedded NUL.
   *  @throws ClientException.InvalidState
   *    if the connection or queue is closed or a proxy was destroyed.
   *  @throws ClientException.OperationFailed
   *    if libwayland cannot create the proxy.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed, libwayland reports a fatal error or proxy
   *    registration fails.
   */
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
  case Arr(value: IArray[Byte])
  case Fd(value: Int)
}
