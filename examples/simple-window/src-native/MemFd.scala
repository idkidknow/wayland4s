package wayland4s.examples

import scala.scalanative.posix.unistd
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

@extern
private object LibC {
  def memfd_create(name: CString, flags: CUnsignedInt): CInt = extern
}

private object MemFd {
  def create(): Int =
    LibC.memfd_create(c"simple-window", 1.toUInt /* MFD_CLOEXEC */ )
  def close(fd: Int): Unit = { unistd.close(fd); () }
}
