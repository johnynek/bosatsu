package dev.bosatsu.smt

import dev.bosatsu.{Int64Recursion, PredefImpl}
import dev.bosatsu.Int64Recursion.Shift
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedMap

class Int64RecursionTest extends munit.ScalaCheckSuite {
  import SmtExpr.*

  private val empty = IntDecide.Model(SortedMap.empty, SortedMap.empty)

  private def checkShifts(x: Long, n: Long): Unit = {
    val value = IntConst(x)
    def check(shift: Shift, expected: Long): Unit =
      assertEquals(
        IntDecide.evalInt(shift(value, n), empty),
        Some(BigInt(expected)),
        (x, n, shift)
      )
    check(Shift.Left, PredefImpl.shiftLeftInt64(x, n))
    check(Shift.Right, PredefImpl.shiftRightInt64(x, n))
    check(Shift.RightUnsigned, PredefImpl.shiftRightUnsignedInt64(x, n))
  }

  test(
    "constant shifts agree with the runtime at both limits and every transition"
  ) {
    val values = List(Long.MinValue, -1L, 0L, 1L, Long.MaxValue)
    values.foreach(x => (values ++ (-65L to 65L)).foreach(checkShifts(x, _)))
  }

  property("wrapping, division, remainder and shifts agree with the runtime") {
    forAll { (x: Long, y: Long) =>
      checkShifts(x, y)
      val a = IntConst(x)
      val b = IntConst(y)
      def check(expr: IntExpr, expected: Long): Unit =
        assertEquals(
          IntDecide.evalInt(Int64Recursion.wrap(expr), empty),
          Some(BigInt(expected))
        )
      check(Add(Vector(a, b)), x + y)
      check(Sub(Vector(a, b)), x - y)
      check(Mul(Vector(a, b)), x * y)
      check(bosatsuDiv(a, b), PredefImpl.floorDivInt64(x, y))
      check(bosatsuMod(a, b), PredefImpl.floorModInt64(x, y))
      check(IntConst(BigInt(x) * y), x * y)
    }
  }
}
