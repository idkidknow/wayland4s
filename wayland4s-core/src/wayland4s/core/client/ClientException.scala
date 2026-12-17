package wayland4s.core.client

sealed trait ClientException extends Exception

object ClientException {

  final class InvalidArgument(message: String)
      extends IllegalArgumentException(message)
      with ClientException

  final class InvalidState(message: String)
      extends IllegalStateException(message)
      with ClientException

  /** The failure is local to one operation. Native calls may omit `errno`. */
  final class OperationFailed(
      val operation: String,
      val errno: Option[Int] = None,
  ) extends Exception(
        s"$operation failed" + errno.fold("")(n => s" (errno=$n)")
      )
      with ClientException

  /** The connection has stopped all its queues. Only local cleanup remains. */
  sealed trait ConnectionFailure extends ClientException

  /** A fatal error recorded by libwayland. */
  final class DisplayError(val errno: Int)
      extends Exception(s"Wayland display failed (errno=$errno)")
      with ConnectionFailure

  /** The object may already be gone. Interpret `objectId` and `code` as
   *  unsigned 32-bit values.
   */
  final class ProtocolError(
      val interface: Option[String],
      val objectId: Int,
      val code: Int,
  ) extends Exception(
        s"Wayland protocol error on ${interface.getOrElse("unknown")}@${Integer.toUnsignedString(objectId)} (code=${Integer.toUnsignedString(code)})"
      )
      with ConnectionFailure

  /** The binding could not register a proxy, capture an event or decode it. */
  final class BindingError(cause: Throwable)
      extends Exception("Wayland client binding failed", cause)
      with ConnectionFailure
}
