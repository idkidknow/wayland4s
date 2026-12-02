package wayland4s.internal

import wayland4s.ProtocolInterface

private[internal] trait PlatformAPI {

  /** `struct wl_interface *` */
  type Interface <: AnyRef

  def buildInterface(interface: ProtocolInterface): Interface

  type Pointer[A] <: AnyRef
  type CString = Pointer[Byte]

  /** `union wl_argument` */
  type Argument
  type Arguments = Pointer[Argument]

  extension (args: Arguments) {
    def setInt(index: Int, value: Int): Unit
    def setString(index: Int, value: CString | Null): Unit
    def setObject(index: Int, value: Proxy | Null): Unit
    def setFd(index: Int, value: Int): Unit
  }

  type Allocator <: AnyRef
  extension (memory: Allocator) {
    def allocateArguments(count: Int): Arguments
    def utf8(value: String | Null): CString | Null
  }

  /** Allocations are scoped to this call and its thread. */
  def withMemory[A](use: Allocator => A): A

  /** `struct wl_proxy *` */
  type Proxy <: AnyRef

  /** `struct wl_display *` (client) */
  type ClientDisplay <: Proxy

  /** Return the connected display, or the errno from the failed call. */
  def wl_display_connect(name: CString | Null): Either[Int, ClientDisplay]
  def wl_display_disconnect(display: ClientDisplay): Unit
  def wl_display_flush(display: ClientDisplay): Either[Int, Int]

  def wl_proxy_get_id(proxy: Proxy): Int
  def wl_proxy_get_version(proxy: Proxy): Int
  def wl_proxy_destroy(proxy: Proxy): Unit

  final val WL_MARSHAL_FLAG_DESTROY = 1

  def wl_proxy_marshal_array_flags(
      proxy: Proxy,
      opcode: Int,
      interface: Interface | Null,
      version: Int,
      flags: Int,
      args: Arguments | Null,
  ): Either[Int, Proxy | Null]

  def isWouldBlock(errno: Int): Boolean
}

export Platform.*
