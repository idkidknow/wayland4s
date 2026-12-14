package wayland4s.examples

import java.lang.foreign.Arena
import java.lang.foreign.FunctionDescriptor
import java.lang.foreign.Linker
import java.lang.foreign.ValueLayout
import scala.util.Using

import ValueLayout.ADDRESS
import ValueLayout.JAVA_INT

private object MemFd {
  private val libc = Linker.nativeLinker()
  private def bind(name: String, signature: FunctionDescriptor) =
    libc.downcallHandle(
      libc.defaultLookup().find(name).orElseThrow(),
      signature,
    )
  private val memfd =
    bind("memfd_create", FunctionDescriptor.of(JAVA_INT, ADDRESS, JAVA_INT))
  private val closeFd = bind("close", FunctionDescriptor.of(JAVA_INT, JAVA_INT))

  def create(): Int = Using.resource(Arena.ofConfined()) { arena =>
    val name = arena.allocateFrom("simple-window")
    memfd.invokeExact(name, 1 /* MFD_CLOEXEC */ ): Int
  }
  def close(fd: Int): Unit = { closeFd.invoke(fd); () }
}
