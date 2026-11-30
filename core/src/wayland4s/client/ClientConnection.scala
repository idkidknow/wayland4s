package wayland4s.client

import cats.effect.Async
import cats.effect.Resource
import cats.effect.std.Mutex
import cats.syntax.all.*
import wayland4s.client.protocol.WlDisplay
import wayland4s.internal

import java.io.IOException
import scala.collection.mutable
import scala.util.control.NonFatal

final class ClientConnection[F[_]] private (
    displayPtr: internal.WlDisplay,
    mutex: Mutex[F],
    dispatcher: internal.Dispatcher,
)(using F: Async[F]) {
  // libwayland invokes this callback during dispatch while the connection lock is held.
  dispatcher.onEvent { (target, opcode, _, args) =>
    try {
      recover(target).foreach { p =>
        pending.enqueue(deliver(p, opcode, new EventReader[F](args)))
      }
    } catch {
      case NonFatal(t) =>
        if (dispatchFailure.isEmpty) dispatchFailure = Some(t)
    }
    0
  }

  import ClientConnection.TryFlushResult

  val display: Proxy[F, WlDisplay] = new Proxy(this, WlDisplay, 0L)

  private final case class Entry(handle: Proxy[F, ?], ptr: internal.WlProxy)

  /** A handle is live as long as it has an entry in this connection's table. */
  private val knownProxies: mutable.LongMap[Entry] =
    mutable.LongMap(display.token -> Entry(display, displayPtr))
  private var lastToken: Long = display.token

  private val pending: mutable.Queue[Incoming[F]] =
    mutable.Queue.empty[Incoming[F]]
  private var dispatchFailure: Option[Throwable] = None

  private val locked: Resource[F, Locked] = mutex.lock.map(_ => new Locked)

  /** Each acquisition has its own Live and Arg types. */
  private final class Locked {
    final class Live[I] private[Locked] (
        val handle: Proxy[F, I],
        val ptr: internal.WlProxy,
    )

    enum Arg {
      case SInt(bits: Int)
      case UInt(bits: Int)
      case Fixed(bits: Int)
      case Str(value: Option[String])
      case Obj(value: Option[Live[?]])
      case NewId
      case Fd(value: Int)
    }

    def resolve[I](p: Proxy[F, I]): Either[RuntimeException, Live[I]] =
      if (p.connection ne ClientConnection.this)
        Left(
          new IllegalArgumentException(
            "Wayland objects belong to different connections"
          )
        )
      else
        knownProxies.get(p.token) match {
          case Some(entry) => Right(new Live(p, entry.ptr))
          case None =>
            Left(
              new IllegalStateException(
                s"${p.interface.name} has been destroyed"
              )
            )
        }

    private def resolveArg(arg: RequestArg[F]): Either[RuntimeException, Arg] =
      arg match {
        case RequestArg.SInt(bits) => Right(Arg.SInt(bits))
        case RequestArg.UInt(bits) => Right(Arg.UInt(bits))
        case RequestArg.Fixed(bits) => Right(Arg.Fixed(bits))
        case RequestArg.Str(value) => Right(Arg.Str(value))
        case RequestArg.Obj(value) =>
          value.traverse(p => resolve(p)).map(Arg.Obj(_))
        case RequestArg.NewId() => Right(Arg.NewId)
        case RequestArg.Fd(value) => Right(Arg.Fd(value))
      }

    def resolveRequest(
        target: Proxy[F, ?],
        args: Seq[RequestArg[F]],
    ): Either[RuntimeException, (Live[?], Vector[Arg])] =
      for {
        receiver <- resolve(target)
        arguments <- args.toVector.traverse(resolveArg)
      } yield (receiver, arguments)

    def retire(p: Live[?]): Unit = {
      knownProxies -= p.handle.token
      ()
    }

    private def writeWlArgumentArray(
        memory: internal.Allocator,
        args: Vector[Arg],
    ): internal.WlArgumentArray | Null = {
      import internal.*
      if (args.isEmpty) return null
      val array = memory.allocateWlArgumentArray(args.size)
      for ((arg, i) <- args.iterator.zipWithIndex) {
        arg match {
          case Arg.SInt(bits) => array.setInt(i, bits)
          case Arg.UInt(bits) => array.setInt(i, bits)
          case Arg.Fixed(bits) => array.setInt(i, bits)
          case Arg.Fd(fd) => array.setFd(i, fd)
          case Arg.NewId => array.setObject(i, null)
          case Arg.Obj(p) => array.setObject(i, p.map(_.ptr).orNull)
          case Arg.Str(s) =>
            require(
              !s.exists(_.contains('\u0000')),
              "embedded NUL in Wayland string",
            )
            array.setString(i, memory.utf8(s.orNull))
        }
      }
      array
    }

    def marshal(
        target: Live[?],
        opcode: Int,
        child: Option[ClientInterface[?]],
        version: Option[Int],
        args: Vector[Arg],
    ): internal.WlProxy | Null = {
      val msg = target.handle.interface.requests(opcode)
      val ptr = target.ptr
      val targetVersion = internal.wl_proxy_get_version(ptr)
      require(
        targetVersion == 0 || targetVersion >= msg.since,
        s"${target.handle.interface.name}.${msg.name} requires version ${msg.since}",
      )
      val descriptor = child.map(_.native).orNull
      internal.withMemory { mem =>
        val array = writeWlArgumentArray(mem, args)
        val result = internal.wl_proxy_marshal_array_flags(
          ptr,
          opcode,
          descriptor,
          version.getOrElse(targetVersion),
          if (msg.destructor) internal.WL_MARSHAL_FLAG_DESTROY else 0,
          array,
        )
        if (msg.destructor) retire(target)
        result.fold(
          errno =>
            throw new IOException(
              s"${target.handle.interface.name}.${msg.name} failed (errno=$errno)"
            ),
          identity,
        )
      }
    }
  }

  private def deliver[I](
      p: Proxy[F, I],
      opcode: Int,
      reader: EventReader[F],
  ): Incoming[F] =
    Incoming.From(p, p.interface.decode(opcode, reader))

  /** Add a proxy created on this connection to `knownProxies`. */
  private def adopt[I](
      ptr: internal.WlProxy,
      interface: ClientInterface[I],
  ): Proxy[F, I] = {
    try {
      lastToken = Math.incrementExact(lastToken)
      val p = new Proxy(this, interface, lastToken)
      if (dispatcher.install(ptr, internal.fromAddress(p.token)) != 0) {
        throw new IllegalStateException(
          s"could not install dispatcher for ${interface.name}"
        )
      }
      knownProxies.update(p.token, Entry(p, ptr))
      p
    } catch {
      case NonFatal(t) => internal.wl_proxy_destroy(ptr); throw t
    }
  }

  private def recover(ptr: internal.WlProxy): Option[Proxy[F, ?]] = {
    // The bootstrap display uses libwayland's own listener and user_data.
    if (internal.addressOf(ptr) == internal.addressOf(displayPtr))
      return Some(display)
    // The closure pins this C pointer during dispatch. Its marker and token
    // are installed once and stay immutable even while the object retires.
    require(
      internal.addressOf(internal.wl_proxy_get_listener(ptr)) == internal
        .addressOf(dispatcher.marker),
      "foreign Wayland proxy",
    )
    val token = internal.addressOf(internal.wl_proxy_get_user_data(ptr))
    knownProxies.get(token).map(_.handle)
  }

  private def inspect[A](p: Proxy[F, ?])(f: internal.WlProxy => A): F[A] =
    locked.use { scope =>
      F.delay(scope.resolve(p).map(live => f(live.ptr))).rethrow
    }

  private[client] def id(p: Proxy[F, ?]): F[Int] =
    inspect(p)(internal.wl_proxy_get_id)

  private[client] def version(p: Proxy[F, ?]): F[Int] =
    inspect(p)(internal.wl_proxy_get_version)

  private[client] def destroyLocal(p: Proxy[F, ?]): F[Unit] =
    locked.use { scope =>
      F.delay {
        require(p ne display, "the connection owns wl_display")
        scope.resolve(p).map { live =>
          internal.wl_proxy_destroy(live.ptr)
          scope.retire(live)
        }
      }.rethrow
    }

  private[client] def send(
      target: Proxy[F, ?],
      opcode: Int,
      args: Seq[RequestArg[F]],
  ): F[Unit] =
    locked.use { scope =>
      F.delay {
        scope.resolveRequest(target, args).map { (receiver, arguments) =>
          scope.marshal(receiver, opcode, None, None, arguments)
          ()
        }
      }.rethrow
    }

  private[client] def construct[J](
      target: Proxy[F, ?],
      opcode: Int,
      child: ClientInterface[J],
      version: Option[Int],
      args: Seq[RequestArg[F]],
  ): F[Proxy[F, J]] = locked.use { scope =>
    F.delay {
      scope.resolveRequest(target, args).map { (receiver, arguments) =>
        require(
          version.forall(v => v > 0 && v <= child.version),
          s"invalid bind version for ${child.name}",
        )
        val ptr =
          scope.marshal(receiver, opcode, Some(child), version, arguments)
        adopt(ptr.nn, child)
      }
    }.rethrow
  }

  def tryFlush: F[TryFlushResult] = locked.use { scope =>
    F.delay {
      scope.resolve(display).map { _ =>
        internal.wl_display_flush(displayPtr) match {
          case Right(num) => TryFlushResult.Ok(num)
          case Left(errno) if internal.isWouldBlock(errno) =>
            TryFlushResult.WouldBlock
          case Left(errno) => TryFlushResult.Err(errno)
        }
      }
    }.rethrow
  }

  private def dispatch(call: => Either[Int, Int]): Vector[Incoming[F]] = {
    require(knownProxies.contains(display.token), "closed connection")
    call.fold(
      n => throw new IOException(s"Wayland dispatch failed (errno=$n)"),
      identity,
    )
    dispatchFailure.foreach(throw _)
    pending.dequeueAll(_ => true).toVector
  }

  def dispatchPending: F[Vector[Incoming[F]]] =
    mutex.lock.surround(
      F.delay(dispatch(internal.wl_display_dispatch_pending(displayPtr)))
    )

  def blockingDispatch: F[Vector[Incoming[F]]] =
    mutex.lock.surround(
      F.blocking(dispatch(internal.wl_display_dispatch(displayPtr)))
    )

  private def disconnect: F[Unit] = mutex.lock.surround(F.blocking {
    if (knownProxies.remove(display.token).isDefined) {
      try {
        pending.clear()
        knownProxies.valuesIterator.foreach(entry =>
          internal.wl_proxy_destroy(entry.ptr)
        )
      } finally {
        knownProxies.clear()
        internal.wl_display_disconnect(displayPtr)
        dispatcher.close()
      }
    }
  })
}

object ClientConnection {
  import internal.utf8

  def connect[F[_]: Async](
      name: Option[String] = None
  ): Resource[F, ClientConnection[F]] =
    Resource.eval(Mutex[F]).flatMap { mutex =>
      Resource.make(Async[F].blocking {
        val connected = name match {
          case None => internal.wl_display_connect(null)
          case Some(value) =>
            internal
              .withMemory(mem => internal.wl_display_connect(mem.utf8(value)))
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
          try new ClientConnection[F](ptr, mutex, dispatcher)
          catch { case NonFatal(t) => dispatcher.close(); throw t }
        } catch {
          case NonFatal(t) => internal.wl_display_disconnect(ptr); throw t
        }
      })(_.disconnect)
    }

  enum TryFlushResult {
    case WouldBlock
    case Err(errno: Int)
    case Ok(n: Int)
  }
}
