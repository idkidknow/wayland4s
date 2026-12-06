package wayland4s.core

opaque type Fixed = Int

object Fixed {
  def fromBits(bits: Int): Fixed = bits
  extension (value: Fixed) {
    def bits: Int = value
    def toDouble: Double = value / 256.0
  }
}
