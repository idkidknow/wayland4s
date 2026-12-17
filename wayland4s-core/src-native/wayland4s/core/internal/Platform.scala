package wayland4s.core.internal

import wayland4s.core.Message
import wayland4s.core.ProtocolInterface

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string.memcpy
import scala.scalanative.posix.errno.EAGAIN
import scala.scalanative.posix.errno.EINTR
import scala.scalanative.posix.errno.EPIPE
import scala.scalanative.posix.errno.EPROTO
import scala.scalanative.posix.errno.EWOULDBLOCK
import scala.scalanative.posix.errno.errno
import scala.scalanative.posix.fcntl.O_CLOEXEC
import scala.scalanative.posix.fcntl.O_NONBLOCK
import scala.scalanative.posix.poll as posixPoll
import scala.scalanative.posix.pollOps.*
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import c.aliases.wl_dispatcher_func_t
import c.functions as wl
import c.structs.wl_array
import c.structs.wl_display
import c.structs.wl_event_queue
import c.structs.wl_interface
import c.structs.wl_message
import c.unions.wl_argument

private[internal] object Platform extends PlatformAPI {
  opaque type Address <: AnyRef = Ptr[?]
  opaque type CString <: AnyRef = Ptr[CChar]
  opaque type WlInterface <: AnyRef = Ptr[wl_interface]
  opaque type WlMessage <: AnyRef = Ptr[wl_message]
  opaque type WlArgumentArray <: AnyRef = Ptr[wl_argument]
  opaque type WlArray <: AnyRef = Ptr[wl_array]
  opaque type WlProxy <: Address = Ptr[?]
  opaque type WlDisplay <: WlProxy = Ptr[wl_display]
  opaque type WlEventQueue <: AnyRef = Ptr[wl_event_queue]

  def wlDisplayConnect(name: CString | Null): Option[WlDisplay] =
    Option(BlockingDisplay.wl_display_connect(name))

  def wlDisplayDisconnect(display: WlDisplay): Unit =
    wl.wl_display_disconnect(display)

  def populateWlInterface(
      interface: ProtocolInterface
  )(using Allocator): Vector[ProtocolInterface] = {
    val dependencies = Vector.newBuilder[ProtocolInterface]

    def types(
        targets: Vector[Option[ProtocolInterface]]
    ): Ptr[WlInterface] = {
      if (targets.isEmpty) return null
      val array = alloc[WlInterface](targets.size)
      for ((target, i) <- targets.zipWithIndex)
        target match {
          case Some(other) =>
            array(i) = other.nativeUninitialized
            dependencies += other
          case None => array(i) = null
        }
      array
    }

    def messages(ms: Vector[Message]): WlMessage = {
      if (ms.isEmpty) return null
      val array = alloc[wl_message](ms.size)
      for ((m, i) <- ms.zipWithIndex) {
        val entry = array(i)
        val (signature, targets) = m.wireSignature
        entry.name = toCString(m.name, UTF_8)
        entry.signature = toCString(signature, UTF_8)
        entry.types = types(targets)
      }
      array
    }

    val ptr: WlInterface = interface.nativeUninitialized
    val entry = !ptr
    entry.name = toCString(interface.name, UTF_8)
    entry.version = interface.version
    entry.method_count = interface.requests.size
    entry.methods = messages(interface.requests)
    entry.event_count = interface.events.size
    entry.events = messages(interface.events)
    dependencies.result()
  }

  private inline def cast[A](p: Ptr[?]): Ptr[A] = p.asInstanceOf[Ptr[A]]

  opaque type Allocator <: AnyRef = Zone

  private lazy val allocatorCleaner = java.lang.ref.Cleaner.create()

  def autoAllocator(owner: AnyRef): Allocator = {
    val zone = Zone.open()
    var ready = false
    try {
      if (scala.scalanative.meta.LinktimeInfo.isWeakReferenceSupported)
        allocatorCleaner.register(owner, () => zone.close())
      ready = true
      zone
    } finally if (!ready) zone.close()
  }

  def withMemory[A](use: Allocator => A): A =
    Zone.acquire(use)

  extension (zone: Allocator) {
    def allocatePollFdArray(count: Int): PollFdArray =
      alloc[posixPoll.struct_pollfd](count)(using zone)
    def allocateWlInterface(): WlInterface = wl_interface()(using zone)
    def allocateWlArgumentArray(count: Int): WlArgumentArray =
      alloc[wl_argument](count)(using zone)
    def allocateWlArray(bytes: IArray[Byte]): WlArray = {
      val size = bytes.length.toUSize
      val data = alloc[Byte](math.max(1, bytes.length))(using zone)
      if (bytes.nonEmpty) memcpy(data, bytes.unsafeArray.at(0), size)
      wl_array(size, size, data)(using zone)
    }

    def utf8(value: String | Null): CString | Null =
      toCString(value, UTF_8)(using zone)
  }

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit = args(index).i = value
    def setString(index: Int, value: CString | Null): Unit =
      args(index).s = value
    def setObject(index: Int, value: WlProxy | Null): Unit =
      args(index).o = cast(value)
    def setArray(index: Int, value: WlArray): Unit =
      args(index).a = value
    def setFd(index: Int, value: Int): Unit = args(index).h = value

    def argumentInt(i: Int): Int = args(i).i
    def argumentFd(i: Int): Int = args(i).h
    def argumentString(i: Int): String | Null =
      fromCString(args(i).s, UTF_8)
    def argumentArray(i: Int): Array[Byte] = {
      val a = args(i).a
      if (a == null)
        throw new IllegalStateException(s"null wl_array at argument $i")
      val bytes = new Array[Byte](Math.toIntExact((!a).size.toLong))
      if (bytes.nonEmpty) memcpy(bytes.at(0), (!a).data, bytes.length.toUSize)
      bytes
    }
    def argumentObject(i: Int): WlProxy | Null = args(i).o
  }

  def closeFd(fd: Int): Unit = {
    scala.scalanative.posix.unistd.close(fd)
  }

  def isInterrupted(n: Int): Boolean = n == EINTR

  private def syscallResult(result: Int): Either[Int, Int] =
    if (result < 0) Left(errno) else Right(result)

  val EFD_CLOEXEC: Int = O_CLOEXEC
  val EFD_NONBLOCK: Int = O_NONBLOCK

  def eventFd(init: Int, flags: Int): Either[Int, Int] =
    syscallResult(EventFd.eventfd(init.toUInt, flags))

  def eventFdWrite(fd: Int, value: Long): Either[Int, Int] =
    syscallResult(EventFd.eventfd_write(fd, value.toULong))

  opaque type PollFdArray <: AnyRef = Ptr[posixPoll.struct_pollfd]
  extension (fds: PollFdArray) {
    def setPollFd(index: Int, fd: Int, events: Short): Unit = {
      val entry = fds + index
      entry.fd = fd
      entry.events = events
    }
    def revents(index: Int): Short = (fds + index).revents
  }

  val POLLIN: Short = posixPoll.POLLIN.toShort
  val POLLOUT: Short = posixPoll.POLLOUT.toShort
  val POLLERR: Short = posixPoll.POLLERR.toShort
  val POLLHUP: Short = posixPoll.POLLHUP.toShort
  val POLLNVAL: Short = posixPoll.POLLNVAL.toShort

  def poll(fds: PollFdArray, count: Int, timeoutMs: Int): Either[Int, Int] =
    syscallResult(posixPoll.poll(fds, count.toUInt, timeoutMs))

  def allocateDispatcherMarker(): (Address, () => Unit) = {
    val marker = stdlib.malloc(1.toUSize)
    if (marker == null) throw new OutOfMemoryError()
    (marker, () => stdlib.free(marker))
  }

  def fromAddress(address: Long): Address | Null =
    address.toPtr[Byte]
  def displayAt(address: Long): WlDisplay = address.toPtr[wl_display]
  def addressOf(p: Address | Null): Long = if (p == null) 0L else p.toLong

  def messageSignature(message: WlMessage): String =
    fromCString((!message).signature, UTF_8)
  def wlDisplayFlush(display: WlDisplay): Either[Int, Int] = {
    val result = wl.wl_display_flush(display)
    if (result < 0) Left(errno) else Right(result)
  }

  def wlDisplayGetError(display: WlDisplay): Int =
    wl.wl_display_get_error(display)

  def wlDisplayGetProtocolError(
      display: WlDisplay
  ): (Option[String], Int, Int) = {
    val interface = stackalloc[Ptr[wl_interface]]()
    val id = stackalloc[CUnsignedInt]()
    val code = wl.wl_display_get_protocol_error(display, interface, id)
    val name = Option(!interface).map(p => fromCString((!p).name, UTF_8))
    (name, (!id).toInt, code.toInt)
  }

  def wlProxyGetId(proxy: WlProxy): Int =
    wl.wl_proxy_get_id(cast(proxy)).toInt
  def wlProxyGetVersion(proxy: WlProxy): Int =
    wl.wl_proxy_get_version(cast(proxy)).toInt
  def wlProxyDestroy(proxy: WlProxy): Unit = wl.wl_proxy_destroy(cast(proxy))

  def wlProxyMarshalArrayFlags(
      proxy: WlProxy,
      opcode: Int,
      interface: WlInterface | Null,
      version: Int,
      flags: Int,
      args: WlArgumentArray | Null,
  ): Either[Int, WlProxy | Null] = {
    val result = wl.wl_proxy_marshal_array_flags(
      cast(proxy),
      opcode.toUInt,
      interface,
      version.toUInt,
      flags.toUInt,
      args,
    )
    if (result == null && interface != null) Left(errno) else Right(result)
  }

  def isWouldBlock(errno: Int): Boolean =
    errno == EAGAIN || errno == EWOULDBLOCK

  def isBrokenPipe(n: Int): Boolean = n == EPIPE
  def isProtocolError(n: Int): Boolean = n == EPROTO

  def wlDisplayCreateQueue(display: WlDisplay): Option[WlEventQueue] =
    Option(wl.wl_display_create_queue(display))

  def wlEventQueueDestroy(queue: WlEventQueue): Unit =
    wl.wl_event_queue_destroy(queue)

  def wlProxyCreateWrapper(proxy: WlProxy): Option[WlProxy] =
    Option(wl.wl_proxy_create_wrapper(cast(proxy)))

  def wlProxySetQueue(proxy: WlProxy, queue: WlEventQueue): Unit =
    wl.wl_proxy_set_queue(cast(proxy), queue)

  def wlProxyWrapperDestroy(wrapper: WlProxy): Unit =
    wl.wl_proxy_wrapper_destroy(cast(wrapper))

  def wlDisplayDispatchQueuePending(
      display: WlDisplay,
      queue: WlEventQueue,
  ): Either[Int, Int] = {
    val result = wl.wl_display_dispatch_queue_pending(display, queue)
    if (result < 0) Left(errno) else Right(result)
  }

  def wlDisplayPrepareReadQueue(
      display: WlDisplay,
      queue: WlEventQueue,
  ): Either[Int, Int] = {
    val result = wl.wl_display_prepare_read_queue(display, queue)
    if (result < 0) Left(errno) else Right(result)
  }
  def wlDisplayGetFd(display: WlDisplay): Int =
    wl.wl_display_get_fd(display)

  def wlDisplayCancelRead(display: WlDisplay): Unit =
    wl.wl_display_cancel_read(display)

  def wlDisplayReadEvents(display: WlDisplay): Either[Int, Int] = {
    val result = BlockingDisplay.wl_display_read_events(display)
    if (result < 0) Left(errno) else Right(result)
  }

  private val dispatcherEntry = wl_dispatcher_func_t(
    CFuncPtr5.fromScalaFunction((marker, sender, opcode, message, args) =>
      Dispatcher.dispatch(marker, sender, opcode.toInt, message, args)
    )
  )

  def installDispatcher(
      proxy: WlProxy,
      marker: Address,
      userData: Address | Null,
  ): Int =
    wl.wl_proxy_add_dispatcher(
      cast(proxy),
      dispatcherEntry,
      cast(marker),
      cast(userData),
    )
  def wlProxyGetListener(proxy: WlProxy): Address | Null =
    wl.wl_proxy_get_listener(cast(proxy))
  def wlProxyGetUserData(proxy: WlProxy): Address | Null =
    wl.wl_proxy_get_user_data(cast(proxy))
}

@extern
private object EventFd {
  def eventfd(init: CUnsignedInt, flags: CInt): CInt = extern
  def eventfd_write(fd: CInt, value: CUnsignedLongLong): CInt = extern
}
