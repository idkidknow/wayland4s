package fs2wl.client

/** Entry points used by generated request methods. */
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
