package wayland4s.client

/** Low-level entry points for scanner-generated request methods. The caller
 *  must supply the target interface's request opcode and its arguments in
 *  wire order, with the types and nullability from the protocol signature.
 *  Use `construct` for a `new_id`, passing its interface and, for a dynamic
 *  `new_id`, the same version encoded in the arguments.
 */
object ClientRequests {
  def send[F[_], I](
      target: Proxy[F, I],
      opcode: Int,
      args: RequestArg[F]*
  ): F[Unit] =
    target.connection.send(target, opcode, args)

  def construct[F[_], I, J](
      target: Proxy[F, I],
      opcode: Int,
      child: ClientInterface[J],
      version: Option[Int],
      args: RequestArg[F]*
  ): F[Proxy[F, J]] =
    target.connection.construct(target, opcode, child, version, args)
}

enum RequestArg[F[_]] {
  case SInt(bits: Int)
  case UInt(bits: Int)
  case Fixed(bits: Int)
  case Str(value: Option[String])
  case Obj(value: Option[Proxy[F, ?]])
  case NewId()
  // case Arr()
  case Fd(value: Int)
}
