package wayland4s.core.client

import wayland4s.core.client.ClientException.*
import wayland4s.core.client.protocol.WlDisplay
import wayland4s.core.internal

import scala.collection.mutable
import scala.util.control.NonFatal

/** A client binding and its event queues.
 *
 *  A [[ClientException.ConnectionFailure]] stops every queue. Subsequent
 *  protocol operations report that same failure until close. Local destruction
 *  and resource cleanup remain available.
 */
final class ClientConnection private (
    displayPtr: internal.WlDisplay,
    nativeQueue: internal.WlEventQueue,
    displayWrapper: internal.WlProxy,
    dispatcher: internal.Dispatcher,
    ownsDisplay: Boolean,
) extends AutoCloseable {
  import ClientConnection.TryFlushResult

  /** libwayland locks the display internally and unlocks it for each callback.
   *  Nested Scala locks follow dispatchLock -> stateLock -> the event queue.
   *  Only dispatchLock spans a C dispatch. User handlers run outside all three.
   */
  private[client] object dispatchLock {
    // A native dispatch can ready several queues. A waker may resume its
    // event loop inline, so wake each affected group after releasing the locks.
    private var deferred = Set.empty[Wakers]

    /** The caller must hold the dispatch lock. */
    def wakeAfterUnlock(wakers: Wakers): Unit =
      deferred += wakers

    def apply[A](body: => A): A = {
      var ready = Set.empty[Wakers]
      try
        synchronized {
          try body
          finally {
            ready = deferred
            deferred = Set.empty
          }
        }
      finally ready.foreach(_.wakeAll())
    }
  }

  private val stateLock = new Object

  val defaultQueue: EventQueue = new EventQueue(this)
  val display: Proxy[WlDisplay] = new Proxy(defaultQueue, WlDisplay, 0L)

  /** Guarded by `stateLock` */
  private val queues = mutable.Set(defaultQueue)

  /** Guarded by `stateLock` */
  private val activeDispatches = mutable.Set.empty[EventQueue]

  /** Guarded by `stateLock` */
  private var preparedReads = 0

  /** `ptr` identifies the object. Send requests through `receiver` so children
   *  inherit our private native queue.
   */
  private final case class ProxyEntry(
      handle: Proxy[?],
      ptr: internal.WlProxy,
      receiver: internal.WlProxy,
  )

  /** A handle is live as long as it has an entry in this connection's table. */
  private val knownProxies: mutable.LongMap[ProxyEntry] =
    mutable.LongMap(
      display.token -> ProxyEntry(display, displayPtr, displayWrapper)
    )
  private var lastToken: Long = display.token

  /** Guarded by stateLock. Keep the first failure, including its original
   *  cause.
   */
  private var failure: Option[ConnectionFailure] = None
  private val failureWakers = new Wakers

  // All Scala queues receive events from this one private libwayland queue.
  dispatcher.onEvent { (sender, opcode, message, args) =>
    try {
      stateLock.synchronized {
        PendingEvent.receive(
          recover(sender),
          opcode,
          internal.messageSignature(message),
          args,
        )(entry => entry.sender.queue.enqueue(entry))
      }
    } catch {
      case NonFatal(t) => fail(new BindingError(t))
    }
    0
  }

  /** The caller must hold stateLock. */
  private def resolve(p: Proxy[?]): ProxyEntry = {
    if (p.connection ne this)
      throw new InvalidArgument(
        "Wayland objects belong to different connections"
      )
    knownProxies.getOrElse(
      p.token,
      throw new InvalidState(s"${p.interface.name} has been destroyed"),
    )
  }

  /** The caller must hold stateLock. */
  private def writeWlArgumentArray(
      memory: internal.Allocator,
      args: Seq[RequestArg],
  ): internal.WlArgumentArray | Null = {
    import internal.*
    if (args.isEmpty) return null
    val array = memory.allocateWlArgumentArray(args.size)
    for ((arg, i) <- args.iterator.zipWithIndex) {
      arg match {
        case RequestArg.SInt(bits) => array.setInt(i, bits)
        case RequestArg.UInt(bits) => array.setInt(i, bits)
        case RequestArg.Fixed(bits) => array.setInt(i, bits)
        case RequestArg.Fd(fd) => array.setFd(i, fd)
        case RequestArg.NewId => array.setObject(i, null)
        case RequestArg.Obj(p) =>
          array.setObject(i, p.map(resolve(_).ptr).orNull)
        case RequestArg.Arr(value) =>
          array.setArray(i, memory.allocateWlArray(value))
        case RequestArg.Str(s) =>
          if (s.exists(_.contains('\u0000')))
            throw new InvalidArgument("embedded NUL in Wayland string")
          array.setString(i, memory.utf8(s.orNull))
      }
    }
    array
  }

  /** The caller must hold stateLock. */
  private def marshal(
      target: ProxyEntry,
      opcode: Int,
      interface: Option[ClientInterface[?]],
      version: Option[Int],
      args: Seq[RequestArg],
  ): internal.WlProxy | Null = {
    val msg = target.handle.interface.requests
      .lift(opcode)
      .getOrElse(
        throw new InvalidArgument(
          s"unknown ${target.handle.interface.name} request opcode $opcode"
        )
      )
    if (msg.destructor) checkDestroy(target)
    val targetVersion = internal.wlProxyGetVersion(target.ptr)
    if (targetVersion != 0 && targetVersion < msg.since)
      throw new InvalidArgument(
        s"${target.handle.interface.name}.${msg.name} requires version ${msg.since}"
      )
    val descriptor = interface.map(_.native).orNull
    internal.withMemory { mem =>
      val array = writeWlArgumentArray(mem, args)
      val result = internal.wlProxyMarshalArrayFlags(
        target.receiver,
        opcode,
        descriptor,
        version.getOrElse(targetVersion),
        if (msg.destructor) internal.WL_MARSHAL_FLAG_DESTROY else 0,
        array,
      )
      if (msg.destructor) knownProxies.remove(target.handle.token)
      // libwayland may allocate a proxy before encoding or sending fails.
      displayFailure().foreach { cause =>
        result.foreach { ptr =>
          if (ptr != null) internal.wlProxyDestroy(ptr.nn)
        }
        throw cause
      }
      result.fold(
        errno =>
          throw new OperationFailed(
            s"${target.handle.interface.name}.${msg.name}",
            Option.when(errno != 0)(errno),
          ),
        identity,
      )
    }
  }

  /** Take ownership of a new proxy from a request or event.
   *
   *  The caller must hold stateLock.
   *
   *  @throws IllegalStateException
   *    if the dispatcher cannot be installed.
   */
  private[client] def register[I](
      ptr: internal.WlProxy,
      interface: ClientInterface[I],
      queue: EventQueue,
  ): Proxy[I] = try {
    lastToken = Math.incrementExact(lastToken)
    val p = new Proxy(queue, interface, lastToken)
    if (dispatcher.install(ptr, internal.fromAddress(p.token)) != 0) {
      throw new IllegalStateException(
        s"could not install dispatcher for ${interface.name}"
      )
    }
    knownProxies.update(p.token, ProxyEntry(p, ptr, ptr))
    p
  } catch {
    case NonFatal(t) =>
      internal.wlProxyDestroy(ptr)
      throw t
  }

  /** The caller must hold stateLock. */
  private[client] def recover(
      value: internal.WlProxy | Null
  ): ObjectRef[Proxy[?]] = {
    if (value == null) return ObjectRef.Missing
    val ptr = value.nn
    // The bootstrap display uses libwayland's own listener and user_data.
    if (internal.addressOf(ptr) == internal.addressOf(displayPtr))
      return ObjectRef.Known(display)
    // The closure pins the proxy only during dispatch. Copy a foreign ID
    // here and interpret user_data as a token only for our own dispatcher.
    if (
      internal.addressOf(internal.wlProxyGetListener(ptr)) !=
        internal.addressOf(dispatcher.marker)
    ) return ObjectRef.Foreign(internal.wlProxyGetId(ptr))
    val data = internal.wlProxyGetUserData(ptr)
    if (data == null) return ObjectRef.Missing
    knownProxies.get(internal.addressOf(data)) match {
      case Some(entry) => ObjectRef.Known(entry.handle)
      case None => ObjectRef.Missing
    }
  }

  private[client] def isAlive(p: Proxy[?]): Boolean =
    stateLock.synchronized(knownProxies.contains(p.token))

  private[client] def id(p: Proxy[?]): Int = stateLock.synchronized {
    checkOpen()
    internal.wlProxyGetId(resolve(p).ptr)
  }
  private[client] def version(p: Proxy[?]): Int = stateLock.synchronized {
    checkOpen()
    internal.wlProxyGetVersion(resolve(p).ptr)
  }
  private[client] def unsafeAddress(p: Proxy[?]): Long =
    stateLock.synchronized {
      checkOpen()
      internal.addressOf(resolve(p).ptr)
    }

  private def checkDestroy(entry: ProxyEntry): Unit = {
    if (entry.handle eq display)
      throw new InvalidArgument("cannot destroy wl_display through a proxy")
  }
  private[client] def destroyLocal(p: Proxy[?]): Unit = stateLock.synchronized {
    val entry = resolve(p)
    checkDestroy(entry)
    internal.wlProxyDestroy(entry.ptr)
    knownProxies.remove(p.token)
    ()
  }

  private[client] def send(
      target: Proxy[?],
      opcode: Int,
      args: Seq[RequestArg],
  ): Unit = dispatchLock {
    stateLock.synchronized {
      checkOpen()
      marshal(resolve(target), opcode, None, None, args)
      ()
    }
  }

  private[client] def construct[J](
      target: Proxy[?],
      opcode: Int,
      interface: ClientInterface[J],
      version: Option[Int],
      args: Seq[RequestArg],
      queue: EventQueue,
  ): Proxy[J] = dispatchLock {
    // A reply can arrive as soon as marshal returns. Install the dispatcher
    // before another thread can dispatch that first event.
    stateLock.synchronized {
      checkQueue(queue)
      val entry = resolve(target)
      if (version.exists(v => v <= 0 || v > interface.version))
        throw new InvalidArgument(s"invalid bind version for ${interface.name}")
      val ptr = marshal(entry, opcode, Some(interface), version, args).nn
      try register(ptr, interface, queue)
      catch { case NonFatal(t) => throw fail(new BindingError(t)) }
    }
  }

  /** Try to flush buffered requests without waiting for the socket. All client
   *  errors, including a failed or closed connection, are returned as Err.
   */
  def tryFlush(): TryFlushResult = dispatchLock {
    stateLock.synchronized {
      unavailable match {
        case Some(cause) => TryFlushResult.Err(cause)
        case None =>
          internal
            .wlDisplayFlush(displayPtr)
            .fold(flushError, TryFlushResult.Ok(_))
      }
    }
  }

  private def flushError(errno: Int): TryFlushResult =
    displayFailure() match {
      case Some(cause) => TryFlushResult.Err(cause)
      case None if internal.isWouldBlock(errno) => TryFlushResult.WouldBlock
      // Keep reading after EPIPE to receive a pending wl_display.error.
      case None if internal.isBrokenPipe(errno) => TryFlushResult.BrokenPipe
      case None =>
        TryFlushResult.Err(new OperationFailed("wl_display_flush", Some(errno)))
    }

  /** Borrow the display descriptor for readiness notification only. Use
   *  [[pollFailure]] to interrupt a wait if another thread can fail the
   *  connection while the socket is idle.
   *
   *  @throws ClientException.InvalidState
   *    if the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def fd: Int = stateLock.synchronized {
    checkOpen()
    internal.wlDisplayGetFd(displayPtr)
  }

  /** Return the first connection failure or register a one-shot wakeup for
   *  failure or close. Poll again when woken. A local decoding failure can stop
   *  all queues without making the display descriptor readable.
   *
   *  @throws ClientException.InvalidState
   *    if the connection is closed.
   */
  def pollFailure(waker: Waker): Readiness[ConnectionFailure] =
    stateLock.synchronized {
      unavailable match {
        case Some(closed: InvalidState) => throw closed
        case Some(cause: ConnectionFailure) => Readiness.Ready(cause)
        case None => Readiness.Waiting(failureWakers.add(waker))
      }
    }

  /** The caller must hold stateLock. */
  private def unavailable: Option[ConnectionFailure | InvalidState] =
    if (knownProxies.contains(display.token)) failure
    else Some(new InvalidState("connection is closed"))

  private def checkOpen(): Unit = unavailable.foreach(throw _)

  /** The caller must hold stateLock. */
  private def checkQueue(queue: EventQueue): Unit = {
    checkOpen()
    if (queue.connection ne this)
      throw new InvalidArgument("queue belongs to a different connection")
    if (!queues.contains(queue)) throw new InvalidState("queue is closed")
  }

  /** Create a Scala queue for newly constructed proxies.
   *
   *  @throws ClientException.InvalidState
   *    if the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed.
   */
  def newEventQueue(): EventQueue = stateLock.synchronized {
    checkOpen()
    val queue = new EventQueue(this)
    queues += queue
    queue
  }

  /** Called under the dispatch lock, including from the native callback. */
  private def fail(cause: ConnectionFailure): ConnectionFailure =
    stateLock.synchronized {
      failure.getOrElse {
        failure = Some(cause)
        queues.foreach(_.stop(cause))
        dispatchLock.wakeAfterUnlock(failureWakers)
        cause
      }
    }

  private[client] def failDecode(cause: Throwable): ConnectionFailure =
    dispatchLock(fail(new BindingError(cause)))

  /** Called under the dispatch lock while the display is live. */
  private def failDisplay(errno: Int): ConnectionFailure =
    if (internal.isProtocolError(errno)) {
      val (interface, id, code) = internal.wlDisplayGetProtocolError(displayPtr)
      fail(new ProtocolError(interface, id, code))
    } else fail(new DisplayError(errno))

  private def displayFailure(): Option[ConnectionFailure] = {
    val errno = internal.wlDisplayGetError(displayPtr)
    Option.when(errno != 0)(failDisplay(errno))
  }

  /** Route events from our private native queue to the senders' Scala queues.
   *
   *  @throws ClientException.InvalidState
   *    if the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or native dispatch or event capture fails.
   */
  def collectPending(): Unit = dispatchLock {
    stateLock.synchronized(checkOpen())
    internal
      .wlDisplayDispatchQueuePending(displayPtr, nativeQueue)
      .left
      .foreach(errno => throw failDisplay(errno))
    stateLock.synchronized(failure.foreach(throw _))
  }

  /** Reserve a socket read when the native queue is empty, independently of
   *  events already collected into any Scala queue.
   *
   *  @throws ClientException.InvalidState
   *    if the connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or read preparation fails.
   */
  def prepareRead(): Option[PreparedRead] = reserveRead(None)

  /** Also require the selected Scala queue to be empty.
   *
   *  @throws ClientException.InvalidArgument
   *    if the queue belongs to another connection.
   *  @throws ClientException.InvalidState
   *    if the queue or connection is closed.
   *  @throws ClientException.ConnectionFailure
   *    if the connection has failed or read preparation fails.
   */
  def prepareRead(queue: EventQueue): Option[PreparedRead] =
    reserveRead(Some(queue))

  /** The dispatch lock excludes an event in transit to the selected queue. */
  private def reserveRead(queue: Option[EventQueue]): Option[PreparedRead] =
    dispatchLock {
      stateLock.synchronized {
        checkQueue(queue.getOrElse(defaultQueue))
        if (queue.exists(_.hasPending)) None
        else {
          val reservation =
            new PreparedRead(internal.wlDisplayGetFd(displayPtr), this)
          internal.wlDisplayPrepareReadQueue(displayPtr, nativeQueue) match {
            case Left(errno) if internal.isWouldBlock(errno) => None
            case Left(errno) => throw failDisplay(errno)
            case Right(_) =>
              preparedReads += 1
              Some(reservation)
          }
        }
      }
    }

  private[client] def readEvents(): Unit = {
    // A reservation predating a failure still needs to be consumed or canceled.
    stateLock.synchronized(failure).foreach { cause =>
      cancelRead()
      throw cause
    }
    internal.wlDisplayReadEvents(displayPtr).left.foreach { errno =>
      dispatchLock { throw failDisplay(errno) }
    }
    stateLock.synchronized(failure.foreach(throw _))
  }

  private[client] def cancelRead(): Unit =
    internal.wlDisplayCancelRead(displayPtr)

  private[client] def finishRead(): Unit = stateLock.synchronized {
    preparedReads -= 1
  }

  private[client] def beginDispatch(queue: EventQueue): Unit =
    stateLock.synchronized {
      checkQueue(queue)
      if (!activeDispatches.add(queue))
        throw new InvalidState("queue already dispatching")
    }

  private[client] def endDispatch(queue: EventQueue): Unit =
    stateLock.synchronized {
      activeDispatches -= queue
    }

  private[client] def closeQueue(queue: EventQueue): Unit = dispatchLock {
    stateLock.synchronized {
      if (queues.contains(queue)) {
        if (queue eq defaultQueue)
          throw new InvalidArgument("the connection owns its default queue")
        if (activeDispatches.contains(queue))
          throw new InvalidState("queue still dispatching")
        if (knownProxies.valuesIterator.exists(_.handle.queue eq queue))
          throw new InvalidState("queue still has live proxies")
        queues -= queue
        queue.stop(new InvalidState("queue is closed"))
      }
    }
  }

  /** Release remaining proxies locally and disconnect only an owned display.
   *  Send any required protocol destructors before closing a healthy
   *  connection.
   *
   *  @throws ClientException.InvalidState
   *    if any read or dispatch is outstanding.
   */
  override def close(): Unit = dispatchLock {
    stateLock.synchronized {
      if (preparedReads != 0 || activeDispatches.nonEmpty)
        throw new InvalidState(
          "finish outstanding reads and dispatches before closing the connection"
        )
      if (knownProxies.remove(display.token).isDefined) {
        dispatchLock.wakeAfterUnlock(failureWakers)
        try {
          queues.foreach(
            _.stop(new InvalidState("connection is closed"))
          )
          knownProxies.valuesIterator.foreach { entry =>
            internal.wlProxyDestroy(entry.ptr)
          }
        } finally {
          knownProxies.clear()
          queues.clear()
          internal.wlProxyWrapperDestroy(displayWrapper)
          internal.wlEventQueueDestroy(nativeQueue)
          if (ownsDisplay) internal.wlDisplayDisconnect(displayPtr)
          dispatcher.close()
        }
      }
    }
  }
}

object ClientConnection {
  import internal.utf8

  /** Connect to a named display or the default display.
   *
   *  @throws ClientException.InvalidArgument
   *    if the display name contains an embedded NUL.
   *  @throws ClientException.OperationFailed
   *    if connection setup fails.
   */
  def connect(
      name: Option[String] = None
  ): ClientConnection = {
    val connected = name match {
      case None => internal.wlDisplayConnect(null)
      case Some(value) =>
        if (value.contains('\u0000'))
          throw new InvalidArgument("embedded NUL in display name")
        internal
          .withMemory(mem => internal.wlDisplayConnect(mem.utf8(value)))
    }
    val ptr = connected.getOrElse(
      throw new OperationFailed("wl_display_connect")
    )
    releaseOnFailure(internal.wlDisplayDisconnect(ptr)) {
      open(ptr, ownsDisplay = true)
    }
  }

  /** Create a binding with its own event queue and proxy table.
   *
   *  The host must supply a valid `wl_display *` from the same libwayland and
   *  keep it alive until this connection closes. Only the host disconnects it.
   *
   *  @throws ClientException.InvalidArgument
   *    if the address is zero.
   *  @throws ClientException.OperationFailed
   *    if binding setup fails.
   */
  def unsafeBorrowDisplay(address: Long): ClientConnection = {
    if (address == 0L) throw new InvalidArgument("null wl_display")
    open(internal.displayAt(address), ownsDisplay = false)
  }

  private def open(
      ptr: internal.WlDisplay,
      ownsDisplay: Boolean,
  ): ClientConnection = {
    val queue = internal
      .wlDisplayCreateQueue(ptr)
      .getOrElse(
        throw new OperationFailed("wl_display_create_queue")
      )
    releaseOnFailure(internal.wlEventQueueDestroy(queue)) {
      val wrapper = internal
        .wlProxyCreateWrapper(ptr)
        .getOrElse(
          throw new OperationFailed("wl_proxy_create_wrapper")
        )
      releaseOnFailure(internal.wlProxyWrapperDestroy(wrapper)) {
        internal.wlProxySetQueue(wrapper, queue)
        val dispatcher = internal.Dispatcher.open()
        releaseOnFailure(dispatcher.close()) {
          new ClientConnection(ptr, queue, wrapper, dispatcher, ownsDisplay)
        }
      }
    }
  }

  private inline def releaseOnFailure(inline release: Unit)(
      inline open: ClientConnection
  ): ClientConnection = {
    var opened = false
    try {
      val connection = open
      opened = true
      connection
    } finally if (!opened) release
  }

  enum TryFlushResult {

    /** Number of bytes written. */
    case Ok(n: Int)

    /** Wait for writability before retrying. */
    case WouldBlock

    /** Read pending input to obtain any protocol error. */
    case BrokenPipe

    /** A failed operation, a failed connection or a closed connection. */
    case Err(cause: OperationFailed | ConnectionFailure | InvalidState)
  }
}
