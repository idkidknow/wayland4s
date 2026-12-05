package wayland4s.core.internal

import java.lang.foreign.*
import java.lang.invoke.MethodHandle

private[wayland4s] object Errno {
  def capturing(
      address: MemorySegment,
      descriptor: FunctionDescriptor,
  ): MethodHandle =
    Linker
      .nativeLinker()
      .downcallHandle(
        address,
        descriptor,
        Linker.Option.captureCallState("errno"),
      )

  private val layout = Linker.Option.captureStateLayout()
  private val offset =
    layout.byteOffset(MemoryLayout.PathElement.groupElement("errno"))
  private val local =
    ThreadLocal.withInitial(() => Arena.ofAuto().allocate(layout))

  def buffer: MemorySegment = local.get()
  def value: Int = buffer.get(ValueLayout.JAVA_INT, offset)
}
