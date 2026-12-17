package wayland4s.core.client

/** Supply the target's request opcode and arguments in wire order. Types and
 *  nullability must match the protocol signature.
 */
object ClientRequests {

  /** Send a request without a `new_id` argument.
   *
   *  @throws ClientException.InvalidArgument
   *    for an unknown opcode, an unsupported request version, a foreign proxy,
   *    an embedded NUL or an attempt to destroy the display.
   *  @throws ClientException.InvalidState
   *    if the connection is closed or a proxy was destroyed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or fails during the request.
   */
  def send[I](
      target: Proxy[I],
      opcode: Int,
      args: RequestArg*
  ): Unit =
    target.connection.send(target, opcode, args)

  /** Supply the interface of the `new_id`. For a dynamic `new_id`, pass the
   *  same version here and in the wire arguments.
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
