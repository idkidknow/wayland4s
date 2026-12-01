package fs2wl.client

/** Read callback arguments. */
trait EventArgs[F[_]] {
  def int(index: Int): Int
  def string(index: Int): Option[String]
}
