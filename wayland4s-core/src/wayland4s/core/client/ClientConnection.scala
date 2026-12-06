package wayland4s.core.client

import wayland4s.core.client.protocol.WlDisplay
import wayland4s.core.internal

import java.io.IOException
import scala.collection.mutable
import scala.util.control.NonFatal

final class ClientConnection private (
    displayPtr: internal.WlDisplay,
    dispatcher: internal.Dispatcher,
) extends AutoCloseable {
  // libwayland invokes this callback under the connection lock.
  dispatcher.onEvent { (sender, opcode, message, args) =>
    try {
      PendingEvent.receive(
        recover(sender),
        opcode,
        internal.messageSignature(message),
        args,
      )(entry => defaultQueue.pending.append(entry))
    } catch {
      case NonFatal(t) =>
        if (dispatchFailure.isEmpty) dispatchFailure = Some(t)
    }
    0
  }

  import ClientConnection.TryFlushResult

  val defaultQueue: EventQueue = new EventQueue(this)
  val display: Proxy[WlDisplay] = new Proxy(this, WlDisplay, 0L)

  private final case class ProxyEntry(handle: Proxy[?], ptr: internal.WlProxy)

  /** A handle is live as long as it has an entry in this connection's table. */
  private val knownProxies: mutable.LongMap[ProxyEntry] =
    mutable.LongMap(display.token -> ProxyEntry(display, displayPtr))
  private var lastToken: Long = display.token

  private var dispatchFailure: Option[Throwable] = None

  /** The caller must hold the connection lock. */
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

  /** The caller must hold the connection lock. */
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

  /** The caller must hold the connection lock. */
  private def marshal(
      target: ProxyEntry,
      opcode: Int,
      interface: Option[ClientInterface[?]],
      version: Option[Int],
      args: Seq[RequestArg],
  ): internal.WlProxy | Null = {
    val msg = target.handle.interface.requests(opcode)
    if (msg.destructor) checkDestroy(target)
    val ptr = target.ptr
    val targetVersion = internal.wlProxyGetVersion(ptr)
    require(
      targetVersion == 0 || targetVersion >= msg.since,
      s"${target.handle.interface.name}.${msg.name} requires version ${msg.since}",
    )
    val descriptor = interface.map(_.native).orNull
    internal.withMemory { mem =>
      val array = writeWlArgumentArray(mem, args)
      val result = internal.wlProxyMarshalArrayFlags(
        ptr,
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
   *  The caller must hold the connection lock.
   */
  private def adopt[I](
      ptr: internal.WlProxy,
      interface: ClientInterface[I],
  ): Proxy[I] = {
    try {
      lastToken = Math.incrementExact(lastToken)
      val p = new Proxy(this, interface, lastToken)
      if (dispatcher.install(ptr, internal.fromAddress(p.token)) != 0) {
        throw new IllegalStateException(
          s"could not install dispatcher for ${interface.name}"
        )
      }
      knownProxies.update(p.token, ProxyEntry(p, ptr))
      p
    } catch {
      case NonFatal(t) => internal.wlProxyDestroy(ptr); throw t
    }
  }

  /** The caller must hold the connection lock. */
  private[client] def recover(ptr: internal.WlProxy): Option[Proxy[?]] = {
    // The bootstrap display uses libwayland's own listener and user_data.
    if (internal.addressOf(ptr) == internal.addressOf(displayPtr))
      return Some(display)
    // The closure pins this C pointer during dispatch. Its marker and token
    // are installed once and stay immutable even while the object retires.
    require(
      internal.addressOf(internal.wlProxyGetListener(ptr)) == internal
        .addressOf(dispatcher.marker),
      "foreign Wayland proxy",
    )
    val token = internal.addressOf(internal.wlProxyGetUserData(ptr))
    knownProxies.get(token).map(_.handle)
  }

  private[client] def id(p: Proxy[?]): Int = synchronized {
    internal.wlProxyGetId(resolve(p).ptr)
  }
  private[client] def version(p: Proxy[?]): Int = synchronized {
    internal.wlProxyGetVersion(resolve(p).ptr)
  }

  private def checkDestroy(entry: ProxyEntry): Unit = {
    require(entry.handle ne display, "the connection owns wl_display")
  }
  private[client] def destroyLocal(p: Proxy[?]): Unit = synchronized {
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
  ): Unit = synchronized {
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
  ): Proxy[J] = synchronized {
    val entry = resolve(target)
    require(
      version.forall(v => v > 0 && v <= interface.version),
      s"invalid bind version for ${interface.name}",
    )
    val ptr = marshal(entry, opcode, Some(interface), version, args)
    adopt(ptr.nn, interface)
  }

  def tryFlush(): TryFlushResult = synchronized {
    resolve(display)
    internal.wlDisplayFlush(displayPtr) match {
      case Right(num) => TryFlushResult.Ok(num)
      case Left(errno) if internal.isWouldBlock(errno) =>
        TryFlushResult.WouldBlock
      case Left(errno) => TryFlushResult.Err(errno)
    }
  }

  /** The caller must hold the connection lock. */
  private[client] def isLive(p: Proxy[?]): Boolean =
    knownProxies.contains(p.token)

  /** Dispatch the native default queue into the Scala queue. */
  private[wayland4s] def collectPending(): Unit = synchronized {
    resolve(display)
    try {
      internal.wlDisplayDispatchPending(displayPtr).left.foreach { errno =>
        throw new IOException(s"Wayland dispatch failed (errno=$errno)")
      }
      dispatchFailure.foreach(throw _)
    } catch {
      case NonFatal(error) => defaultQueue.discardPending(); throw error
    }
  }

  // Includes readers blocked in wl_display_read_events waiting for their peers.
  private var preparedReads = 0

  /** Reserve a socket read */
  def prepareRead(): Option[PreparedRead] = synchronized {
    resolve(display)
    if (defaultQueue.pending.nonEmpty) return None
    val reservation = new PreparedRead(displayPtr, this)
    Option.when(internal.wlDisplayPrepareRead(displayPtr)) {
      preparedReads += 1
      reservation
    }
  }

  private[client] def finishRead(): Unit = synchronized { preparedReads -= 1 }

  /** Must finish all prepared reads and dispatches before closing. */
  override def close(): Unit = synchronized {
    require(
      preparedReads == 0 && !defaultQueue.dispatching,
      "finish outstanding queue operations before closing the connection",
    )
    if (knownProxies.remove(display.token).isDefined) {
      try {
        defaultQueue.discardPending()
        knownProxies.valuesIterator.foreach(entry =>
          internal.wlProxyDestroy(entry.ptr)
        )
      } finally {
        knownProxies.clear()
        internal.wlDisplayDisconnect(displayPtr)
        dispatcher.close()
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
    val ptr = connected.fold(
      errno =>
        throw new IOException(
          s"wl_display_connect failed (errno=$errno)"
        ),
      identity,
    )
    try {
      val dispatcher = internal.Dispatcher.open()
      try new ClientConnection(ptr, dispatcher)
      catch { case NonFatal(t) => dispatcher.close(); throw t }
    } catch {
      case NonFatal(t) => internal.wlDisplayDisconnect(ptr); throw t
    }
  }

  enum TryFlushResult {
    case WouldBlock
    case Err(errno: Int)
    case Ok(n: Int)
  }
}
