package wayland4s.core.client

/** A descriptor held by the event batch until claimed. */
final class ReceivedFd private[client] (descriptor: Int) {
  private var owner: Option[OwnedFd] = Some(new OwnedFd(descriptor))

  /** Claim the descriptor once, before the batch closes. Close the returned
   *  owner when finished with it.
   */
  def take(): OwnedFd = synchronized {
    val fd = owner.getOrElse(
      throw new IllegalStateException("fd already taken or discarded")
    )
    owner = None
    fd
  }

  private[client] def discard(): Unit = synchronized {
    owner.foreach(_.close())
    owner = None
  }
}
