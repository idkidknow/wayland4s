package wayland4s.client

import wayland4s.internal

private[client] final class EventReader[F[_]](
    args: internal.WlArgumentArray | Null
) extends EventArgs[F] {
  def int(i: Int): Int = internal.argumentInt(args.nn, i)
  def string(i: Int): Option[String] = Option(
    internal.argumentString(args.nn, i)
  )
  def array(i: Int): Option[IArray[Byte]] =
    Option(internal.argumentArray(args.nn, i)).map(IArray.unsafeFromArray)
}
