package wayland4s.cats.internal

import java.io.IOException
import scala.scalanative.posix.errno.EINTR
import scala.scalanative.posix.errno.EPIPE
import scala.scalanative.posix.errno.errno
import scala.scalanative.posix.fcntl.O_CLOEXEC
import scala.scalanative.posix.fcntl.O_NONBLOCK
import scala.scalanative.posix.poll
import scala.scalanative.posix.pollOps.*
import scala.scalanative.posix.unistd
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

private[internal] object Platform extends PlatformAPI {
  def isBrokenPipe(n: Int): Boolean = n == EPIPE

  def openEventFd(): Int = {
    val fd = EventFd.eventfd(0.toUInt, O_CLOEXEC | O_NONBLOCK)
    if (fd < 0) throw new IOException(s"eventfd failed (errno=$errno)")
    fd
  }

  def closeFd(fd: Int): Unit = { unistd.close(fd); () }

  private def retryInterrupted(call: => Int): Unit = {
    var result = call
    while (result < 0 && errno == EINTR) result = call
    if (result < 0)
      throw new IOException(s"socket readiness failed (errno=$errno)")
  }

  def signalEventFd(wake: Int): Unit =
    retryInterrupted(EventFd.eventfd_write(wake, 1.toULong))

  val POLLIN: Short = poll.POLLIN.toShort
  val POLLOUT: Short = poll.POLLOUT.toShort

  def simplePoll(fd: Int, wake: Int, events: Short): Boolean = {
    val fds = stackalloc[poll.struct_pollfd](2)
    val control = fds + 1
    fds.fd = fd
    fds.events = events
    control.fd = wake
    control.events = POLLIN
    retryInterrupted(poll.poll(fds, 2.toUInt, -1))
    val revents = fds.revents
    (revents & (POLLIN | poll.POLLERR | poll.POLLHUP | poll.POLLNVAL)) != 0
  }
}

@extern
private object EventFd {
  def eventfd(init: CUnsignedInt, flags: CInt): CInt = extern
  def eventfd_write(fd: CInt, value: CUnsignedLongLong): CInt = extern
}
