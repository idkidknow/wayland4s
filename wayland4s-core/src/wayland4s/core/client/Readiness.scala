package wayland4s.core.client

import scala.util.control.NonFatal

/** A poll checks the condition and, if needed, registers a waker atomically. */
enum Readiness[+A] {

  /** The condition held when checked. No waker was registered. */
  case Ready(value: A)

  /** Poll again on wakeup. The next poll may still return `Waiting`. Close this
   *  registration to stop waiting. A wakeup already selected for delivery can
   *  still run.
   */
  case Waiting(registration: AutoCloseable)
}

/** Each registration can wake the loop once, even before the poll returns. The
 *  loop must remember early wakeups.
 */
trait Waker {

  /** Signal the loop and return promptly. Runs inline outside the connection
   *  and queue locks. Non-fatal exceptions go to stderr and leave other wakeups
   *  unaffected.
   */
  def wake(): Unit
}

// Hold the condition's lock across the check and add to avoid lost wakeups.
private[client] final class Wakers {
  private var entries = Map.empty[Object, Waker]

  def add(waker: Waker): AutoCloseable = synchronized {
    val token = new Object
    entries += token -> waker
    () => synchronized { entries -= token }
  }

  def wakeAll(): Unit = {
    val selected = synchronized {
      val batch = entries
      entries = Map.empty
      batch
    }
    selected.valuesIterator.foreach { waker =>
      try waker.wake()
      catch { case NonFatal(t) => t.printStackTrace() }
    }
  }
}
