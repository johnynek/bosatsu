package dev.bosatsu

import cats.Eq
import munit.Compare

/** Import these givens to make assertEquals and assertNotEquals use Eq. A
  * [[Value]] needs that, because it can be an array and `==` compares arrays by
  * reference.
  */
object EqCompare extends LowPriorityEqCompare {
  given valueCompare: [A <: Value, B <: Value] => Compare[A, B] {
    def isEqual(obtained: A, expected: B): Boolean =
      Eq[Value].eqv(obtained, expected)
  }
}

sealed trait LowPriorityEqCompare {
  given eqCompare: [A, B <: A] => (eqA: Eq[A]) => Compare[A, B] {
    def isEqual(obtained: A, expected: B): Boolean =
      eqA.eqv(obtained, expected)
  }
}
