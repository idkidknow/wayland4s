package wayland4s.cats.internal

import wayland4s.core.internal.Errno

import java.io.IOException
import java.lang.foreign.Arena
import scala.util.Using

private[internal] object Platform extends PlatformAPI {
  def isBrokenPipe(errno: Int): Boolean = errno == c.EPIPE()

  def openEventFd(): Int = {
    val fd = c.eventfd(0, c.EFD_CLOEXEC() | c.EFD_NONBLOCK())
    if (fd < 0) throw new IOException("could not open readiness eventfd")
    fd
  }

  def closeFd(fd: Int): Unit = { c.close(fd); () }

  private val eventFdWrite = Errno.capturing(
    c.eventfd_write$address(),
    c.eventfd_write$descriptor(),
  )
  private val pollHandle =
    Errno.capturing(c.poll$address(), c.poll$descriptor())

  private def retryInterrupted(call: => Int): Unit = {
    var result = call
    while (result < 0 && Errno.value == c.EINTR()) result = call
    if (result < 0)
      throw new IOException(s"socket readiness failed (errno=${Errno.value})")
  }

  def signalEventFd(wake: Int): Unit =
    retryInterrupted(eventFdWrite.invokeExact(Errno.buffer, wake, 1L): Int)

  val POLLIN: Short = c.POLLIN().toShort
  val POLLOUT: Short = c.POLLOUT().toShort

  def simplePoll(fd: Int, wake: Int, events: Short): Boolean =
    Using.resource(Arena.ofConfined()) { arena =>
      val fds = pollfd.allocateArray(2L, arena)
      val control = pollfd.asSlice(fds, 1)
      pollfd.fd(fds, fd)
      pollfd.events(fds, events)
      pollfd.fd(control, wake)
      pollfd.events(control, POLLIN)
      retryInterrupted(pollHandle.invokeExact(Errno.buffer, fds, 2L, -1): Int)
      val revents = pollfd.revents(fds)
      (revents & (POLLIN | c.POLLERR() | c.POLLHUP() | c.POLLNVAL())) != 0
    }
}
