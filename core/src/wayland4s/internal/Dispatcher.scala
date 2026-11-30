package wayland4s.internal

import java.util.concurrent.ConcurrentHashMap

/** One connection's registration with the shared Wayland callback. */
private[wayland4s] final class Dispatcher private (
    val marker: Address,
    releaseMarker: () => Unit,
) extends AutoCloseable {
  private val key = Platform.addressOf(marker)
  private var closed = false

  def onEvent(handler: Dispatcher.Handler): Unit = synchronized {
    require(!closed, "dispatcher is closed")
    Dispatcher.handlers.put(key, handler)
    ()
  }

  def install(proxy: WlProxy, userData: Address | Null): Int = synchronized {
    require(!closed, "dispatcher is closed")
    Platform.installDispatcher(proxy, marker, userData)
  }

  def close(): Unit = synchronized {
    if (!closed) {
      closed = true
      Dispatcher.handlers.remove(key)
      releaseMarker()
    }
  }
}

private[wayland4s] object Dispatcher {
  type Handler = (WlProxy, Int, WlMessage, WlArgumentArray | Null) => Int

  private val handlers = new ConcurrentHashMap[Long, Handler]

  def open(): Dispatcher = {
    val (marker, release) = Platform.allocateDispatcherMarker()
    new Dispatcher(marker, release)
  }

  private[internal] def dispatch(
      marker: Address,
      target: WlProxy,
      opcode: Int,
      message: WlMessage,
      args: WlArgumentArray | Null,
  ): Int = {
    val handler = handlers.get(Platform.addressOf(marker))
    if (handler == null) -1 else handler(target, opcode, message, args)
  }
}
