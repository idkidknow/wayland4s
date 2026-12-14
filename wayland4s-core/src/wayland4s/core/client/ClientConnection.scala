package wayland4s.core.client

import wayland4s.core.client.protocol.WlDisplay
import wayland4s.core.internal

import java.io.IOException
import scala.collection.mutable
import scala.util.control.NonFatal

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
  private val dispatchLock = new Object
  private val stateLock = new Object

  /** Guarded by dispatchLock. A native dispatch may ready several queues.
   *  Detach the batch before unlocking so a wakeup may itself dispatch or close
   *  a queue.
   */
  private var wakes = List.empty[() => Unit]

  private[client] def deferWake(wake: () => Unit): Unit =
    wakes = wake :: wakes

  private def withWakeups[A](body: => A): A = {
    var ready = List.empty[() => Unit]
    try
      dispatchLock.synchronized {
        try body
        finally {
          ready = wakes
          wakes = Nil
        }
      }
    finally ready.foreach(_())
  }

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

  private var dispatchFailure: Option[Throwable] = None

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
      case NonFatal(t) => failDispatch(t)
    }
    0
  }

  /** The caller must hold stateLock. */
  private def resolve(p: Proxy[?]): ProxyEntry = {
    require(
      p.connection eq this,
      "Wayland objects belong to different connections",
    )
    knownProxies.getOrElse(
      p.token,
      throw new IllegalStateException(s"${p.interface.name} has been destroyed"),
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
          array.setArray(i, value.map(memory.allocateWlArray).orNull)
        case RequestArg.Str(s) =>
          require(
            !s.exists(_.contains('\u0000')),
            "embedded NUL in Wayland string",
          )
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
    val msg = target.handle.interface.requests(opcode)
    if (msg.destructor) checkDestroy(target)
    val targetVersion = internal.wlProxyGetVersion(target.ptr)
    require(
      targetVersion == 0 || targetVersion >= msg.since,
      s"${target.handle.interface.name}.${msg.name} requires version ${msg.since}",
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
      result.fold(
        errno =>
          throw new IOException(
            s"${target.handle.interface.name}.${msg.name} failed (errno=$errno)"
          ),
        identity,
      )
    }
  }

  /** Add a proxy created on this connection to `knownProxies`.
   *
   *  The caller must hold stateLock.
   */
  private[client] def register[I](
      ptr: internal.WlProxy,
      interface: ClientInterface[I],
      queue: EventQueue,
  ): Proxy[I] = {
    lastToken = Math.incrementExact(lastToken)
    val p = new Proxy(queue, interface, lastToken)
    if (dispatcher.install(ptr, internal.fromAddress(p.token)) != 0) {
      throw new IllegalStateException(
        s"could not install dispatcher for ${interface.name}"
      )
    }
    knownProxies.update(p.token, ProxyEntry(p, ptr, ptr))
    p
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
    internal.wlProxyGetId(resolve(p).ptr)
  }
  private[client] def version(p: Proxy[?]): Int = stateLock.synchronized {
    internal.wlProxyGetVersion(resolve(p).ptr)
  }
  private[client] def unsafeAddress(p: Proxy[?]): Long =
    stateLock.synchronized {
      internal.addressOf(resolve(p).ptr)
    }

  private def checkDestroy(entry: ProxyEntry): Unit = {
    require(
      entry.handle ne display,
      "cannot destroy wl_display through a proxy",
    )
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
  ): Unit = stateLock.synchronized {
    val entry = resolve(target)
    marshal(entry, opcode, None, None, args)
    ()
  }

  private[client] def construct[J](
      target: Proxy[?],
      opcode: Int,
      interface: ClientInterface[J],
      version: Option[Int],
      args: Seq[RequestArg],
      queue: EventQueue,
  ): Proxy[J] = dispatchLock.synchronized {
    // A reply can arrive as soon as marshal returns. Install the dispatcher
    // before another thread can dispatch that first event.
    stateLock.synchronized {
      val entry = resolve(target)
      checkQueue(queue)
      require(
        version.forall(v => v > 0 && v <= interface.version),
        s"invalid bind version for ${interface.name}",
      )
      val ptr = marshal(entry, opcode, Some(interface), version, args).nn
      try register(ptr, interface, queue)
      catch {
        case NonFatal(t) => internal.wlProxyDestroy(ptr); throw t
      }
    }
  }

  def tryFlush(): TryFlushResult = stateLock.synchronized {
    resolve(display)
    internal.wlDisplayFlush(displayPtr) match {
      case Right(num) => TryFlushResult.Ok(num)
      case Left(errno) if internal.isWouldBlock(errno) =>
        TryFlushResult.WouldBlock
      case Left(errno) => TryFlushResult.Err(errno)
    }
  }

  /** The display owns this descriptor. Only use it for readiness notification.
   */
  def fd: Int = stateLock.synchronized {
    resolve(display)
    internal.wlDisplayGetFd(displayPtr)
  }

  /** The caller must hold stateLock. */
  private def checkQueue(queue: EventQueue): Unit = {
    require(
      queues.contains(queue),
      "closed queue or queue from a different connection",
    )
    dispatchFailure.foreach(throw _)
  }

  /** Create a Scala queue for newly constructed proxies. */
  def newEventQueue(): EventQueue = stateLock.synchronized {
    checkQueue(defaultQueue)
    val queue = new EventQueue(this)
    queues += queue
    queue
  }

  /** Called under the dispatch lock, including from the native callback. */
  private def failDispatch(cause: Throwable): Throwable =
    stateLock.synchronized {
      dispatchFailure.getOrElse {
        dispatchFailure = Some(cause)
        queues.foreach(_.stop(cause))
        cause
      }
    }

  /** Route events from our private native queue to the senders' Scala queues.
   */
  def collectPending(): Unit = withWakeups {
    stateLock.synchronized(checkQueue(defaultQueue))
    internal
      .wlDisplayDispatchQueuePending(displayPtr, nativeQueue)
      .left
      .foreach { errno =>
        throw failDispatch(
          new IOException(s"Wayland dispatch failed (errno=$errno)")
        )
      }
    stateLock.synchronized(dispatchFailure.foreach(throw _))
  }

  /** Reserve a socket read when the native queue is empty, independently of
   *  events already collected into any Scala queue.
   */
  def prepareRead(): Option[PreparedRead] = reserveRead(None)

  /** Also require the selected Scala queue to be empty. */
  def prepareRead(queue: EventQueue): Option[PreparedRead] =
    reserveRead(Some(queue))

  /** The dispatch lock excludes an event in transit to the selected queue. */
  private def reserveRead(queue: Option[EventQueue]): Option[PreparedRead] =
    withWakeups {
      stateLock.synchronized {
        checkQueue(queue.getOrElse(defaultQueue))
        if (queue.exists(_.hasPending)) None
        else {
          val reservation =
            new PreparedRead(internal.wlDisplayGetFd(displayPtr), this)
          val prepared = try
            internal.wlDisplayPrepareReadQueue(displayPtr, nativeQueue)
          catch { case e: IOException => throw failDispatch(e) }
          Option.when(prepared) {
            preparedReads += 1
            reservation
          }
        }
      }
    }

  private[client] def readEvents(): Unit =
    internal.wlDisplayReadEvents(displayPtr).left.foreach { errno =>
      withWakeups {
        throw failDispatch(
          new IOException(s"read_events failed (errno=$errno)")
        )
      }
    }

  private[client] def cancelRead(): Unit =
    internal.wlDisplayCancelRead(displayPtr)

  private[client] def finishRead(): Unit = stateLock.synchronized {
    preparedReads -= 1
  }

  private[client] def beginDispatch(queue: EventQueue): Unit =
    stateLock.synchronized {
      checkQueue(queue)
      require(activeDispatches.add(queue), "queue already dispatching")
    }

  private[client] def endDispatch(queue: EventQueue): Unit =
    stateLock.synchronized {
      activeDispatches -= queue
    }

  private[client] def closeQueue(queue: EventQueue): Unit = withWakeups {
    stateLock.synchronized {
      if (queues.contains(queue)) {
        require(queue ne defaultQueue, "the connection owns its default queue")
        require(!activeDispatches.contains(queue), "queue still dispatching")
        require(
          !knownProxies.valuesIterator.exists(_.handle.queue eq queue),
          "queue still has live proxies",
        )
        queues -= queue
        queue.stop(new IllegalStateException("queue is closed"))
      }
    }
  }

  /** Release remaining proxies locally and disconnect only an owned display.
   *  Send any required protocol destructors before closing this connection.
   */
  override def close(): Unit = withWakeups {
    stateLock.synchronized {
      require(
        preparedReads == 0 && activeDispatches.isEmpty,
        "finish outstanding reads and dispatches before closing the connection",
      )
      if (knownProxies.remove(display.token).isDefined) {
        try {
          queues.foreach(
            _.stop(new IllegalStateException("connection is closed"))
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

  def connect(
      name: Option[String] = None
  ): ClientConnection = {
    val connected = name match {
      case None => internal.wlDisplayConnect(null)
      case Some(value) =>
        internal
          .withMemory(mem => internal.wlDisplayConnect(mem.utf8(value)))
    }
    val ptr = connected.getOrElse(
      throw new IOException("wl_display_connect failed")
    )
    onFailure(internal.wlDisplayDisconnect(ptr)) {
      open(ptr, ownsDisplay = true)
    }
  }

  /** Create a binding with its own event queue and proxy table.
   *
   *  The host must supply a valid `wl_display *` from the same libwayland and
   *  keep it alive until this connection closes. Only the host disconnects it.
   */
  def unsafeBorrowDisplay(address: Long): ClientConnection = {
    require(address != 0L, "null wl_display")
    open(internal.displayAt(address), ownsDisplay = false)
  }

  private def open(
      ptr: internal.WlDisplay,
      ownsDisplay: Boolean,
  ): ClientConnection = {
    val queue = internal
      .wlDisplayCreateQueue(ptr)
      .getOrElse(
        throw new IOException("wl_display_create_queue failed")
      )
    onFailure(internal.wlEventQueueDestroy(queue)) {
      val wrapper = internal
        .wlProxyCreateWrapper(ptr)
        .getOrElse(
          throw new IOException("wl_proxy_create_wrapper failed")
        )
      onFailure(internal.wlProxyWrapperDestroy(wrapper)) {
        internal.wlProxySetQueue(wrapper, queue)
        val dispatcher = internal.Dispatcher.open()
        onFailure(dispatcher.close()) {
          new ClientConnection(ptr, queue, wrapper, dispatcher, ownsDisplay)
        }
      }
    }
  }

  private inline def onFailure(inline release: Unit)(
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
    case WouldBlock
    case Err(errno: Int)
    case Ok(n: Int)
  }
}
