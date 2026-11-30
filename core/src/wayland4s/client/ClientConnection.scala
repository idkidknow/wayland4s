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
)(using F: Async[F]) {
  import ClientConnection.TryFlushResult

  val display: Proxy[F, WlDisplay] = new Proxy(this, WlDisplay)

  /** A handle is live as long as it has an entry in this connection's table. */
  private val knownProxies =
    mutable.Map[Proxy[F, ?], internal.WlProxy](display -> displayPtr)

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
        knownProxies.get(p) match {
          case Some(ptr) => Right(new Live(p, ptr))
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
      knownProxies -= p.handle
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

  /** Add a proxy created on this connection to `knownProxies`. */
  private def adopt[I](
      ptr: internal.WlProxy,
      interface: ClientInterface[I],
  ): Proxy[F, I] = {
    try {
      val p = new Proxy(this, interface)
      knownProxies.update(p, ptr)
      p
    } catch {
      case NonFatal(t) => internal.wl_proxy_destroy(ptr); throw t
    }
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

  private def disconnect: F[Unit] = mutex.lock.surround(F.blocking {
    if (knownProxies.remove(display).isDefined) {
      try knownProxies.valuesIterator.foreach(internal.wl_proxy_destroy)
      finally {
        knownProxies.clear()
        internal.wl_display_disconnect(displayPtr)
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
        connected.fold(
          errno =>
            throw new IOException(
              s"wl_display_connect failed (errno=$errno)"
            ),
          display => new ClientConnection[F](display, mutex),
        )
      })(_.disconnect)
    }

  enum TryFlushResult {
    case WouldBlock
    case Err(errno: Int)
    case Ok(n: Int)
  }
}
