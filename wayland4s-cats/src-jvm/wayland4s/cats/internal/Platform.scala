package wayland4s.cats.internal

import java.io.IOException
import java.lang.foreign.Arena
import java.lang.foreign.Linker
import java.lang.foreign.MemoryLayout
import java.lang.foreign.MemorySegment
import java.lang.foreign.ValueLayout
import scala.util.Using

private[internal] object Platform extends PlatformAPI {
  def isBrokenPipe(errno: Int): Boolean = errno == c.EPIPE()

  def openEventFd(): Int = {
    val fd = c.eventfd(0, c.EFD_CLOEXEC() | c.EFD_NONBLOCK())
    if (fd < 0) throw new IOException("could not open readiness eventfd")
    fd
  }

  def closeFd(fd: Int): Unit = { c.close(fd); () }

  private val linker = Linker.nativeLinker()
  private val captureErrno = Linker.Option.captureCallState("errno")
  private val stateLayout = Linker.Option.captureStateLayout()
  private val errnoOffset =
    stateLayout.byteOffset(MemoryLayout.PathElement.groupElement("errno"))
  private val eventFdWrite = linker.downcallHandle(
    c.eventfd_write$address(),
    c.eventfd_write$descriptor(),
    captureErrno,
  )
  private val pollHandle =
    linker.downcallHandle(c.poll$address(), c.poll$descriptor(), captureErrno)

  private def retryInterrupted(
      arena: Arena
  )(call: MemorySegment => Int): Unit = {
    val state = arena.allocate(stateLayout)
    def errno = state.get(ValueLayout.JAVA_INT, errnoOffset)
    var result = call(state)
    while (result < 0 && errno == c.EINTR()) result = call(state)
    if (result < 0)
      throw new IOException(s"socket readiness failed (errno=$errno)")
  }

  def signalEventFd(wake: Int): Unit =
    Using.resource(Arena.ofConfined()) { arena =>
      retryInterrupted(arena)(state =>
        eventFdWrite.invokeExact(state, wake, 1L): Int
      )
    }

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
      retryInterrupted(arena)(state =>
        pollHandle.invokeExact(state, fds, 2L, -1): Int
      )
      val revents = pollfd.revents(fds)
      (revents & (POLLIN | c.POLLERR() | c.POLLHUP() | c.POLLNVAL())) != 0
    }
}
