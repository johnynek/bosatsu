package dev.bosatsu

import dev.bosatsu.smt.SmtExpr.*

/** Signed values in the solver are mathematical integers. Constrain inputs and
  * opaque results to the signed interval and wrap each operation before
  * lowering its consumer. In particular a comparison or division observes the
  * wrapped intermediate, even when the final result would fit.
  */
private[bosatsu] object Int64Recursion {
  private val half = BigInt(1) << 63
  private val modulus = IntConst(half << 1)
  private val zero = IntConst(0)
  val min: IntConst = IntConst(-half)
  val max: IntConst = IntConst(half - 1)

  def inDomain(value: IntExpr): BoolExpr =
    And(Gte(value, min), Lte(value, max))

  def unsigned(value: IntExpr): IntExpr =
    Mod(value, modulus)

  def wrap(value: IntExpr): IntExpr =
    value match {
      case IntConst(n) => IntConst(n.toLong)
      case _           => Add(Vector(unsigned(Sub(Vector(value, min))), min))
    }

  // A negative count reverses direction. Keep it as BigInt until after
  // the range check, since negating Long.MinValue would overflow.
  private def left(value: IntExpr, count: BigInt): IntExpr =
    if (count >= 64) zero
    else wrap(Mul(Vector(value, IntConst(BigInt(1) << count.toInt))))

  private def right(value: IntExpr, count: BigInt): IntExpr =
    // Div is Euclidean. For a signed input, floor(value / 2^63) is
    // already its sign extension.
    Div(value, IntConst(BigInt(1) << count.min(63).toInt))

  enum Shift derives CanEqual {
    case Left, Right, RightUnsigned

    def apply(value: IntExpr, amount: BigInt): IntExpr =
      if (amount == 0) value
      else
        this match {
          case Left if amount < 0            => right(value, -amount)
          case Left                          => left(value, amount)
          case _ if amount < 0               => left(value, -amount)
          case Right                         => right(value, amount)
          case RightUnsigned if amount >= 64 => zero
          case RightUnsigned                 =>
            Div(unsigned(value), IntConst(BigInt(1) << amount.toInt))
        }
  }

  // Each order is strict on a finite domain. The same order must hold
  // at every call where this is the first changed lexicographic target.
  // Switching orders between calls could accept 0 -> -1 -> 0.
  enum Measure(val description: String) derives CanEqual {
    case SignedDown extends Measure("signed decreasing")
    case SignedUp extends Measure("signed increasing")
    case UnsignedDown extends Measure("unsigned decreasing")
    case UnsignedUp extends Measure("unsigned increasing")

    def progress(current: IntExpr, next: IntExpr): BoolExpr =
      this match {
        case SignedDown   => Lt(next, current)
        case SignedUp     => Gt(next, current)
        case UnsignedDown => Lt(unsigned(next), unsigned(current))
        case UnsignedUp   => Gt(unsigned(next), unsigned(current))
      }
  }
}
