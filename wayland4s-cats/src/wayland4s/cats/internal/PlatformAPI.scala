package wayland4s.cats.internal

private[internal] trait PlatformAPI {
  def isBrokenPipe(errno: Int): Boolean
  def openEventFd(): Int
  def signalEventFd(wake: Int): Unit
  def closeFd(fd: Int): Unit

  val POLLIN: Short
  val POLLOUT: Short

  def simplePoll(fd: Int, wake: Int, events: Short): Boolean
}

export Platform.*
