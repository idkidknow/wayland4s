package wayland4s.core.internal

import wayland4s.core.ProtocolInterface

private[internal] trait PlatformAPI {

  /** `void *` */
  type Address <: AnyRef

  /** `char *` */
  type CString <: AnyRef

  /** `struct wl_interface *` */
  type WlInterface <: AnyRef

  /** `struct wl_message *` */
  type WlMessage <: AnyRef

  /** `union wl_argument *`. An event callback borrows the array and the storage
   *  behind its string and array entries. A received fd transfers ownership of
   *  the descriptor to the receiver.
   */
  type WlArgumentArray <: AnyRef

  /** `struct wl_array *` */
  type WlArray <: AnyRef

  /** `struct wl_proxy *` */
  type WlProxy <: Address

  /** `struct wl_display *` */
  type WlDisplay <: WlProxy

  /** `struct wl_event_queue *` */
  type WlEventQueue <: AnyRef

  /** Populate only this interface and return interface dependencies. */
  def populateWlInterface(interface: ProtocolInterface)(using
      Allocator
  ): Vector[ProtocolInterface]

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit
    def setString(index: Int, value: CString | Null): Unit
    def setObject(index: Int, value: WlProxy | Null): Unit
    def setArray(index: Int, value: WlArray): Unit
    def setFd(index: Int, value: Int): Unit

    /** Read a scalar by value. */
    def argumentInt(index: Int): Int

    /** Copy a borrowed UTF-8 string into a Scala string. */
    def argumentString(index: Int): String | Null

    /** Copy a borrowed wl_array into a byte array. */
    def argumentArray(index: Int): Array[Byte]

    /** Take the received descriptor. */
    def argumentFd(index: Int): Int

    def argumentObject(index: Int): WlProxy | Null
  }

  type Allocator <: AnyRef
  extension (memory: Allocator) {
    def allocateWlInterface(): WlInterface
    def allocateWlArgumentArray(count: Int): WlArgumentArray
    def allocateWlArray(bytes: IArray[Byte]): WlArray
    def utf8(value: String | Null): CString | Null
  }

  /** Long-lived allocations. The owner must retain the allocator while its
   *  memory is in use.
   */
  def autoAllocator(owner: AnyRef): Allocator

  /** Allocations are scoped to this call and its thread. */
  def withMemory[A](use: Allocator => A): A

  def closeFd(fd: Int): Unit

  /** A unique implementation pointer for a connection and the action that frees
   *  it.
   */
  def allocateDispatcherMarker(): (Address, () => Unit)

  def fromAddress(address: Long): Address | Null
  def displayAt(address: Long): WlDisplay
  def addressOf(p: Address | Null): Long

  def messageSignature(message: WlMessage): String

  def wlDisplayConnect(name: CString | Null): Option[WlDisplay]
  def wlDisplayDisconnect(display: WlDisplay): Unit
  def wlDisplayFlush(display: WlDisplay): Either[Int, Int]
  def wlDisplayGetError(display: WlDisplay): Int
  def wlDisplayGetProtocolError(display: WlDisplay): (Option[String], Int, Int)

  def wlProxyGetId(proxy: WlProxy): Int
  def wlProxyGetVersion(proxy: WlProxy): Int
  def wlProxyDestroy(proxy: WlProxy): Unit

  final val WL_MARSHAL_FLAG_DESTROY = 1

  def wlProxyMarshalArrayFlags(
      proxy: WlProxy,
      opcode: Int,
      interface: WlInterface | Null,
      version: Int,
      flags: Int,
      args: WlArgumentArray | Null,
  ): Either[Int, WlProxy | Null]

  def isWouldBlock(errno: Int): Boolean
  def isBrokenPipe(errno: Int): Boolean
  def isProtocolError(errno: Int): Boolean

  def wlDisplayCreateQueue(display: WlDisplay): Option[WlEventQueue]
  def wlEventQueueDestroy(queue: WlEventQueue): Unit

  def wlProxyCreateWrapper(proxy: WlProxy): Option[WlProxy]
  def wlProxySetQueue(proxy: WlProxy, queue: WlEventQueue): Unit
  def wlProxyWrapperDestroy(wrapper: WlProxy): Unit

  def wlDisplayDispatchQueuePending(
      display: WlDisplay,
      queue: WlEventQueue,
  ): Either[Int, Int]
  def wlDisplayPrepareReadQueue(
      display: WlDisplay,
      queue: WlEventQueue,
  ): Either[Int, Int]
  def wlDisplayGetFd(display: WlDisplay): Int
  def wlDisplayCancelRead(display: WlDisplay): Unit
  def wlDisplayReadEvents(display: WlDisplay): Either[Int, Int]

  /** wl_proxy_add_dispatcher with shared dispatcher C function. */
  def installDispatcher(
      proxy: WlProxy,
      marker: Address,
      userData: Address | Null,
  ): Int

  def wlProxyGetListener(proxy: WlProxy): Address | Null
  def wlProxyGetUserData(proxy: WlProxy): Address | Null
}

export Platform.*
