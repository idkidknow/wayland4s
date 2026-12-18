package wayland4s.core.client

import scala.util.control.NonFatal

/** The result of checking a condition and registering for a wakeup if needed.
 */
enum Readiness[+A] {

  /** The condition held when checked. No waker was registered. */
  case Ready(value: A)

  /** Poll again after the waker fires. A wakeup may arrive before this result
   *  is returned, and the next poll may return Waiting again.
   *
   *  Close the registration if you stop waiting. This removes only this
   *  registration. A wakeup already selected for delivery can still run.
   */
  case Waiting(registration: AutoCloseable)
}

/** Ask an event loop to poll again. Each registration wakes at most once. The
 *  loop must remember a wakeup that arrives before it starts waiting.
 *
 *  Called inline outside the connection and queue locks. Return promptly.
 *  Non-fatal exceptions are reported to stderr so other wakers still run.
 */
trait Waker {
  def wake(): Unit
}

/** Callers check their condition and register under the same state lock.
 *  Cancellation and delivery only need the lock on this collection.
 */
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
