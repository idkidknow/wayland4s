package wayland4s.internal

import java.lang.foreign.*

private[internal] object Errno {
  private val layout = Linker.Option.captureStateLayout()
  private val offset =
    layout.byteOffset(MemoryLayout.PathElement.groupElement("errno"))
  private val local =
    ThreadLocal.withInitial(() => Arena.ofAuto().allocate(layout))

  def buffer: MemorySegment = local.get()
  def value: Int = buffer.get(ValueLayout.JAVA_INT, offset)
}
