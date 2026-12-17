package wayland4s.core.internal

import wayland4s.core.Message
import wayland4s.core.ProtocolInterface

import java.lang.foreign.*
import java.lang.invoke.MethodHandle
import scala.util.Using

private[internal] object Platform extends PlatformAPI {
  opaque type Address <: AnyRef = MemorySegment
  opaque type CString <: AnyRef = MemorySegment
  opaque type WlInterface <: AnyRef = MemorySegment
  opaque type WlMessage <: AnyRef = MemorySegment
  opaque type WlArgumentArray <: AnyRef = MemorySegment
  opaque type WlArray <: AnyRef = MemorySegment
  opaque type WlProxy <: Address = MemorySegment
  opaque type WlDisplay <: WlProxy = MemorySegment
  opaque type WlEventQueue <: AnyRef = MemorySegment

  import Errno.capturing

  def wlDisplayConnect(name: CString | Null): Option[WlDisplay] =
    Option(nullable(c.wl_display_connect(cPointer(name))))

  def wlDisplayDisconnect(display: WlDisplay): Unit =
    c.wl_display_disconnect(display)

  def populateWlInterface(
      interface: ProtocolInterface
  )(using arena: Allocator): Vector[ProtocolInterface] = {
    val dependencies = Vector.newBuilder[ProtocolInterface]

    def types(targets: Vector[Option[ProtocolInterface]]): MemorySegment = {
      if (targets.isEmpty) return MemorySegment.NULL
      val array = arena.allocate(ValueLayout.ADDRESS, targets.size)
      for (case (Some(other), i) <- targets.zipWithIndex) {
        array.setAtIndex(ValueLayout.ADDRESS, i, other.nativeUninitialized)
        dependencies += other
      }
      array
    }

    def messages(ms: Vector[Message]): WlMessage = {
      if (ms.isEmpty) return MemorySegment.NULL
      val array = wl_message.allocateArray(ms.size, arena)
      for ((m, i) <- ms.zipWithIndex) {
        val entry = wl_message.asSlice(array, i)
        val (signature, targets) = m.wireSignature
        wl_message.name(entry, arena.allocateFrom(m.name))
        wl_message.signature(entry, arena.allocateFrom(signature))
        wl_message.types(entry, types(targets))
      }
      array
    }

    val ptr = interface.nativeUninitialized
    wl_interface.name(ptr, arena.allocateFrom(interface.name))
    wl_interface.version(ptr, interface.version)
    wl_interface.method_count(ptr, interface.requests.size)
    wl_interface.methods(ptr, messages(interface.requests))
    wl_interface.event_count(ptr, interface.events.size)
    wl_interface.events(ptr, messages(interface.events))
    dependencies.result()
  }

  opaque type Allocator <: AnyRef = Arena

  def autoAllocator(owner: AnyRef): Allocator = Arena.ofAuto()

  def withMemory[A](use: Allocator => A): A =
    Using.resource(Arena.ofConfined())(use)

  extension (arena: Allocator) {
    def allocatePollFdArray(count: Int): PollFdArray =
      pollfd.allocateArray(count, arena)
    def allocateWlInterface(): WlInterface = wl_interface.allocate(arena)
    def allocateWlArgumentArray(count: Int): WlArgumentArray =
      wl_argument.allocateArray(count, arena)
    def allocateWlArray(bytes: IArray[Byte]): WlArray = {
      val data = arena.allocate(math.max(1, bytes.length).toLong)
      data.copyFrom(MemorySegment.ofArray(bytes.unsafeArray))
      val array = wl_array.allocate(arena)
      wl_array.size(array, bytes.length)
      wl_array.alloc(array, bytes.length)
      wl_array.data(array, data)
      array
    }

    def utf8(value: String | Null): CString | Null =
      if (value == null) null else arena.allocateFrom(value)
  }

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit =
      wl_argument.i(wl_argument.asSlice(args, index), value)
    def setString(index: Int, value: CString | Null): Unit =
      wl_argument.s(wl_argument.asSlice(args, index), cPointer(value))
    def setObject(index: Int, value: WlProxy | Null): Unit =
      wl_argument.o(wl_argument.asSlice(args, index), cPointer(value))
    def setArray(index: Int, value: WlArray): Unit =
      wl_argument.a(wl_argument.asSlice(args, index), value)
    def setFd(index: Int, value: Int): Unit =
      wl_argument.h(wl_argument.asSlice(args, index), value)

    def argumentInt(i: Int): Int =
      wl_argument.i(wl_argument.asSlice(args, i))
    def argumentFd(i: Int): Int =
      wl_argument.h(wl_argument.asSlice(args, i))
    def argumentString(i: Int): String | Null = {
      val value = wl_argument.s(wl_argument.asSlice(args, i))
      if (value.address() == 0) null else value.getString(0)
    }
    def argumentArray(i: Int): Array[Byte] = {
      val a = wl_argument.a(wl_argument.asSlice(args, i))
      if (a.address() == 0)
        throw new IllegalStateException(s"null wl_array at argument $i")
      val size = Math.toIntExact(wl_array.size(a))
      if (size == 0) Array.emptyByteArray
      else wl_array.data(a).asSlice(0, size).toArray(ValueLayout.JAVA_BYTE)
    }
    def argumentObject(i: Int): WlProxy | Null =
      nullable(wl_argument.o(wl_argument.asSlice(args, i)))
  }

  private def cPointer(p: MemorySegment | Null): MemorySegment =
    if (p == null) MemorySegment.NULL else p

  private def nullable(p: MemorySegment): MemorySegment | Null =
    if (p.address() == 0) null else p

  def closeFd(fd: Int): Unit = { c.close(fd); () }
  def isInterrupted(errno: Int): Boolean = errno == c.EINTR()

  private def syscallResult(result: Int): Either[Int, Int] =
    if (result < 0) Left(Errno.value) else Right(result)

  val EFD_CLOEXEC: Int = c.EFD_CLOEXEC()
  val EFD_NONBLOCK: Int = c.EFD_NONBLOCK()

  private lazy val eventFdHandle =
    capturing(c.eventfd$address(), c.eventfd$descriptor())
  private lazy val eventFdWriteHandle =
    capturing(c.eventfd_write$address(), c.eventfd_write$descriptor())

  def eventFd(init: Int, flags: Int): Either[Int, Int] =
    syscallResult(eventFdHandle.invokeExact(Errno.buffer, init, flags): Int)

  def eventFdWrite(fd: Int, value: Long): Either[Int, Int] =
    syscallResult(eventFdWriteHandle.invokeExact(Errno.buffer, fd, value): Int)

  opaque type PollFdArray <: AnyRef = MemorySegment
  extension (fds: PollFdArray) {
    def setPollFd(index: Int, fd: Int, events: Short): Unit = {
      val entry = pollfd.asSlice(fds, index)
      pollfd.fd(entry, fd)
      pollfd.events(entry, events)
    }
    def revents(index: Int): Short = pollfd.revents(pollfd.asSlice(fds, index))
  }

  val POLLIN: Short = c.POLLIN().toShort
  val POLLOUT: Short = c.POLLOUT().toShort
  val POLLERR: Short = c.POLLERR().toShort
  val POLLHUP: Short = c.POLLHUP().toShort
  val POLLNVAL: Short = c.POLLNVAL().toShort

  private lazy val pollHandle = capturing(c.poll$address(), c.poll$descriptor())
  def poll(fds: PollFdArray, count: Int, timeoutMs: Int): Either[Int, Int] =
    syscallResult(
      pollHandle.invokeExact(Errno.buffer, fds, count.toLong, timeoutMs): Int
    )

  def allocateDispatcherMarker(): (Address, () => Unit) = {
    val arena = Arena.ofShared()
    (arena.allocate(1), () => arena.close())
  }

  def fromAddress(address: Long): Address | Null =
    if (address == 0) null else MemorySegment.ofAddress(address)
  def displayAt(address: Long): WlDisplay = MemorySegment.ofAddress(address)
  def addressOf(p: Address | Null): Long = if (p == null) 0L else p.address()

  def messageSignature(message: WlMessage): String =
    wl_message.signature(message).getString(0)
  private lazy val wl_display_flush_handle = capturing(
    c.wl_display_flush$address(),
    c.wl_display_flush$descriptor(),
  )
  def wlDisplayFlush(display: WlDisplay): Either[Int, Int] =
    displayCall(wl_display_flush_handle, display)

  def wlDisplayGetError(display: WlDisplay): Int =
    c.wl_display_get_error(display)

  def wlDisplayGetProtocolError(
      display: WlDisplay
  ): (Option[String], Int, Int) =
    withMemory { arena =>
      val pointer = ValueLayout.ADDRESS.withTargetLayout(wl_interface.layout())
      val interface = arena.allocate(pointer)
      val id = arena.allocate(ValueLayout.JAVA_INT)
      val code = c.wl_display_get_protocol_error(display, interface, id)
      val ptr = interface.get(pointer, 0)
      val name =
        Option(nullable(ptr)).map(p => wl_interface.name(p).getString(0))
      (name, id.get(ValueLayout.JAVA_INT, 0), code)
    }

  private def displayCall(
      handle: MethodHandle,
      display: WlDisplay,
  ): Either[Int, Int] = {
    val result = handle.invokeExact(Errno.buffer, display): Int
    if (result < 0) Left(Errno.value) else Right(result)
  }

  def wlProxyGetId(proxy: WlProxy): Int =
    c.wl_proxy_get_id(proxy)
  def wlProxyGetVersion(proxy: WlProxy): Int =
    c.wl_proxy_get_version(proxy)
  def wlProxyDestroy(proxy: WlProxy): Unit =
    c.wl_proxy_destroy(proxy)

  private lazy val wl_proxy_marshal_array_flags_handle = capturing(
    c.wl_proxy_marshal_array_flags$address(),
    c.wl_proxy_marshal_array_flags$descriptor(),
  )
  def wlProxyMarshalArrayFlags(
      proxy: WlProxy,
      opcode: Int,
      interface: WlInterface | Null,
      version: Int,
      flags: Int,
      args: WlArgumentArray | Null,
  ): Either[Int, WlProxy | Null] = {
    val result = wl_proxy_marshal_array_flags_handle.invokeExact(
      Errno.buffer,
      proxy,
      opcode,
      cPointer(interface),
      version,
      flags,
      cPointer(args),
    ): MemorySegment
    if (result.address() == 0 && interface != null) Left(Errno.value)
    else Right(nullable(result))
  }

  def isWouldBlock(errno: Int): Boolean =
    errno == c.EAGAIN() || errno == c.EWOULDBLOCK()

  def isBrokenPipe(errno: Int): Boolean = errno == c.EPIPE()
  def isProtocolError(errno: Int): Boolean = errno == c.EPROTO()

  def wlDisplayCreateQueue(display: WlDisplay): Option[WlEventQueue] =
    Option(nullable(c.wl_display_create_queue(display)))

  def wlEventQueueDestroy(queue: WlEventQueue): Unit =
    c.wl_event_queue_destroy(queue)

  def wlProxyCreateWrapper(proxy: WlProxy): Option[WlProxy] =
    Option(nullable(c.wl_proxy_create_wrapper(proxy)))

  def wlProxySetQueue(proxy: WlProxy, queue: WlEventQueue): Unit =
    c.wl_proxy_set_queue(proxy, queue)

  def wlProxyWrapperDestroy(wrapper: WlProxy): Unit =
    c.wl_proxy_wrapper_destroy(wrapper)

  private lazy val wl_display_dispatch_queue_pending_handle = capturing(
    c.wl_display_dispatch_queue_pending$address(),
    c.wl_display_dispatch_queue_pending$descriptor(),
  )
  def wlDisplayDispatchQueuePending(
      display: WlDisplay,
      queue: WlEventQueue,
  ): Either[Int, Int] = {
    val result = wl_display_dispatch_queue_pending_handle.invokeExact(
      Errno.buffer,
      display,
      queue,
    ): Int
    if (result < 0) Left(Errno.value) else Right(result)
  }

  private lazy val wl_display_prepare_read_queue_handle = capturing(
    c.wl_display_prepare_read_queue$address(),
    c.wl_display_prepare_read_queue$descriptor(),
  )
  def wlDisplayPrepareReadQueue(
      display: WlDisplay,
      queue: WlEventQueue,
  ): Either[Int, Int] = {
    val result = wl_display_prepare_read_queue_handle.invokeExact(
      Errno.buffer,
      display,
      queue,
    ): Int
    if (result < 0) Left(Errno.value) else Right(result)
  }
  def wlDisplayGetFd(display: WlDisplay): Int =
    c.wl_display_get_fd(display)

  def wlDisplayCancelRead(display: WlDisplay): Unit =
    c.wl_display_cancel_read(display)

  private lazy val wl_display_read_events_handle = capturing(
    c.wl_display_read_events$address(),
    c.wl_display_read_events$descriptor(),
  )
  def wlDisplayReadEvents(display: WlDisplay): Either[Int, Int] =
    displayCall(wl_display_read_events_handle, display)

  private lazy val dispatcherEntry = wl_dispatcher_func_t.allocate(
    (marker, sender, opcode, message, args) =>
      Dispatcher.dispatch(marker, sender, opcode, message, nullable(args)),
    Arena.global(),
  )

  def installDispatcher(
      proxy: WlProxy,
      marker: Address,
      userData: Address | Null,
  ): Int =
    c.wl_proxy_add_dispatcher(
      proxy,
      dispatcherEntry,
      marker,
      cPointer(userData),
    )
  def wlProxyGetListener(proxy: WlProxy): Address | Null =
    nullable(c.wl_proxy_get_listener(proxy))
  def wlProxyGetUserData(proxy: WlProxy): Address | Null =
    nullable(c.wl_proxy_get_user_data(proxy))
}
