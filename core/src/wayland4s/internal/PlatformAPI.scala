package wayland4s.internal

import wayland4s.ProtocolInterface

private[internal] trait PlatformAPI {

  /** `void *` */
  type Address <: AnyRef

  /** `char *` */
  type CString <: AnyRef

  /** `struct wl_interface *` */
  type WlInterface <: AnyRef

  /** `struct wl_message *` */
  type WlMessage <: AnyRef

  /** `union wl_argument *` */
  type WlArgumentArray <: AnyRef

  /** `struct wl_proxy *` */
  type WlProxy <: Address

  /** `struct wl_display *` */
  type WlDisplay <: WlProxy

  def buildWlInterface(interface: ProtocolInterface): WlInterface

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit
    def setString(index: Int, value: CString | Null): Unit
    def setObject(index: Int, value: WlProxy | Null): Unit
    def setFd(index: Int, value: Int): Unit
  }

  def argumentInt(args: WlArgumentArray, i: Int): Int
  def argumentString(args: WlArgumentArray, i: Int): String | Null

  /** Copies the bytes and transfers ownership of the array to the caller. */
  def argumentArray(args: WlArgumentArray, i: Int): Array[Byte] | Null

  type Allocator <: AnyRef
  extension (memory: Allocator) {
    def allocateWlArgumentArray(count: Int): WlArgumentArray
    def utf8(value: String | Null): CString | Null
  }

  /** Allocations are scoped to this call and its thread. */
  def withMemory[A](use: Allocator => A): A

  /** A unique implementation pointer for a connection and the action that frees
   *  it.
   */
  def allocateDispatcherMarker(): (Address, () => Unit)

  def fromAddress(address: Long): Address | Null
  def addressOf(p: Address | Null): Long

  /** Return the connected display, or the errno from the failed call. */
  def wl_display_connect(name: CString | Null): Either[Int, WlDisplay]
  def wl_display_disconnect(display: WlDisplay): Unit
  def wl_display_flush(display: WlDisplay): Either[Int, Int]

  def wl_proxy_get_id(proxy: WlProxy): Int
  def wl_proxy_get_version(proxy: WlProxy): Int
  def wl_proxy_destroy(proxy: WlProxy): Unit

  final val WL_MARSHAL_FLAG_DESTROY = 1

  def wl_proxy_marshal_array_flags(
      proxy: WlProxy,
      opcode: Int,
      interface: WlInterface | Null,
      version: Int,
      flags: Int,
      args: WlArgumentArray | Null,
  ): Either[Int, WlProxy | Null]

  def isWouldBlock(errno: Int): Boolean

  def wl_display_dispatch(display: WlDisplay): Either[Int, Int]
  def wl_display_dispatch_pending(display: WlDisplay): Either[Int, Int]

  /** wl_proxy_add_dispatcher with shared dispatcher C function. */
  def installDispatcher(
      proxy: WlProxy,
      marker: Address,
      userData: Address | Null,
  ): Int

  def wl_proxy_get_listener(proxy: WlProxy): Address | Null
  def wl_proxy_get_user_data(proxy: WlProxy): Address | Null
}

export Platform.*
