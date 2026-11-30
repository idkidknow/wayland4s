package wayland4s.internal

import wayland4s.ProtocolInterface

private[internal] trait PlatformAPI {

  /** `char *` */
  type CString <: AnyRef

  /** `struct wl_interface *` */
  type WlInterface <: AnyRef

  /** `struct wl_message *` */
  type WlMessage <: AnyRef

  /** `union wl_argument *` */
  type WlArgumentArray <: AnyRef

  /** `struct wl_proxy *` */
  type WlProxy <: AnyRef

  /** `struct wl_display *` */
  type WlDisplay <: WlProxy

  def buildWlInterface(interface: ProtocolInterface): WlInterface

  extension (args: WlArgumentArray) {
    def setInt(index: Int, value: Int): Unit
    def setString(index: Int, value: CString | Null): Unit
    def setObject(index: Int, value: WlProxy | Null): Unit
    def setFd(index: Int, value: Int): Unit
  }

  type Allocator <: AnyRef
  extension (memory: Allocator) {
    def allocateWlArgumentArray(count: Int): WlArgumentArray
    def utf8(value: String | Null): CString | Null
  }

  /** Allocations are scoped to this call and its thread. */
  def withMemory[A](use: Allocator => A): A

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

}

export Platform.*
