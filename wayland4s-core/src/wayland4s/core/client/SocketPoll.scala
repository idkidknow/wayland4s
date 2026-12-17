package wayland4s.core.client

import wayland4s.core.client.ClientException.OperationFailed
import wayland4s.core.internal.*

import scala.annotation.tailrec

// The control fd stays readable after a wakeup. Use a fresh one per wait.
private[wayland4s] final class SocketPoll(fd: Int, watchWritable: Boolean)
    extends Waker
    with AutoCloseable {
  private val control = retryInterrupted("eventfd") {
    eventFd(0, EFD_CLOEXEC | EFD_NONBLOCK)
  }
  private var open = true

  @tailrec
  private def retryInterrupted(
      operation: String
  )(call: => Either[Int, Int]): Int =
    call match {
      case Right(result) => result
      case Left(errno) if isInterrupted(errno) =>
        retryInterrupted(operation)(call)
      case Left(errno) => throw new OperationFailed(operation, Some(errno))
    }

  /** False for a wakeup or writability alone. */
  def awaitReadable(): Boolean =
    withMemory { memory =>
      val fds = memory.allocatePollFdArray(2)
      val events = if (watchWritable) (POLLIN | POLLOUT).toShort else POLLIN
      fds.setPollFd(0, fd, events)
      fds.setPollFd(1, control, POLLIN)
      retryInterrupted("poll")(poll(fds, 2, timeoutMs = -1))
      (fds.revents(0) & (POLLIN | POLLERR | POLLHUP | POLLNVAL)) != 0
    }

  // A late wakeup must not write to a descriptor reused after close.
  def wake(): Unit = synchronized {
    if (open) retryInterrupted("eventfd_write")(eventFdWrite(control, 1L))
  }

  def close(): Unit = synchronized {
    if (open) {
      open = false
      closeFd(control)
    }
  }
}
