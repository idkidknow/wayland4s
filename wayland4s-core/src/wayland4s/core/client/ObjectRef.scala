package wayland4s.core.client

/** An event's `object` argument, resolved during the native callback. */
enum ObjectRef[+P] {
  case Known(proxy: P)

  /** An unregistered object's wire ID. */
  case Foreign(id: Int) extends ObjectRef[Nothing]

  /** A null argument or a local object already lost. */
  case Missing extends ObjectRef[Nothing]

  def map[Q](f: P => Q): ObjectRef[Q] = this match {
    case Known(p) => Known(f(p))
    case ref: Foreign => ref
    case Missing => Missing
  }
}
