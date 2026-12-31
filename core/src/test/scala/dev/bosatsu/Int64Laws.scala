package dev.bosatsu

import java.math.BigInteger
import EqCompare.given
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop.forAll

class Int64Laws extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(if (Platform.isScalaJvm) 5000 else 500)

  private val LongMinBI = BigInteger.valueOf(Long.MinValue)
  private val LongMaxBI = BigInteger.valueOf(Long.MaxValue)
  private val Int64UpperExclusiveDouble = java.lang.Math.scalb(1.0d, 63)
  private val Int64LowerInclusiveDouble = -Int64UpperExclusiveDouble

  private val genBoundaryBigInt: Gen[BigInteger] =
    Gen.choose(-4L, 4L).flatMap { offset =>
      Gen.oneOf(
        LongMinBI.add(BigInteger.valueOf(offset)),
        LongMaxBI.add(BigInteger.valueOf(offset))
      )
    }

  private val genWideBigInt: Gen[BigInteger] =
    for {
      sign <- Gen.oneOf(-1L, 1L)
      bits <- Gen.choose(64, 256)
      extra <- Gen.choose(0L, 2048L)
    } yield {
      val magnitude =
        BigInteger.ONE
          .shiftLeft(bits)
          .add(BigInteger.valueOf(extra))
      if (sign < 0L) magnitude.negate()
      else magnitude
    }

  private val genBigInt: Gen[BigInteger] =
    Gen.frequency(
      8 -> Arbitrary.arbitrary[Long].map(BigInteger.valueOf(_)),
      2 -> genBoundaryBigInt,
      1 -> genWideBigInt
    )

  // Counts near the width, both ends of the range, and counts that are
  // ordinary in-range shifts once wrongly narrowed to 32 bits.
  private val genShiftCount: Gen[Long] =
    Gen.frequency(
      8 -> Gen.choose(-200L, 200L),
      1 -> Gen.oneOf(64L, -64L, Long.MaxValue, Long.MinValue),
      2 -> (for {
        high <- Gen.choose(1L, Int.MaxValue.toLong)
        low <- Gen.choose(0L, 63L)
        sign <- Gen.oneOf(1L, -1L)
      } yield sign * ((high << 32) + low))
    )

  // A value below 2^64 in magnitude shifted 64 or more places has the same
  // low 64 bits as when it is shifted exactly 64, so the Int model only ever
  // shifts by at most 64.
  private def clampedShift(shift: Long): BigInteger =
    BigInteger.valueOf(math.max(-64L, math.min(64L, shift)))

  private def int64Value(value: Value): Long =
    value match {
      case Value.ExternalValue(v: java.lang.Long) => v.longValue
      case other => fail(s"expected Int64 value, found: ${other.show}")
    }

  private def int64OptionValue(value: Value): Option[Long] =
    value match {
      case Value.VOption(Some(v)) => Some(int64Value(v))
      case Value.VOption(None)    => None
      case other => fail(s"expected Option[Int64], found: ${other.show}")
    }

  private def valueInt64(v: Long): Value =
    Value.VInt64(v)

  private def valueInt(v: BigInteger): Value =
    Value.VInt(v)

  // Keep this model aligned with the documented Bosatsu contract:
  // IEEE-754 ties-to-even rounding via Math.rint, then clamp to [-2^63, 2^63).
  private def modelFloat64ToInt64(value: Double): Option[Long] =
    if (!java.lang.Double.isFinite(value)) None
    else {
      val rounded = java.lang.Math.rint(value)
      if (
        (rounded < Int64LowerInclusiveDouble) || (rounded >= Int64UpperExclusiveDouble)
      )
        None
      else Some(rounded.toLong)
    }

  private def assertBinaryLaw(
      left: Long,
      right: Long,
      fn: (Value, Value) => Value,
      model: (BigInteger, BigInteger) => BigInteger
  ): Unit = {
    val expected =
      model(BigInteger.valueOf(left), BigInteger.valueOf(right)).longValue()
    val actual = int64Value(fn(valueInt64(left), valueInt64(right)))
    assertEquals(actual, expected)
  }

  test("int_to_Int64 succeeds exactly on the signed 64-bit range") {
    forAll(genBigInt) { value =>
      val actual = int64OptionValue(PredefImpl.int_to_Int64(valueInt(value)))
      val expected =
        if (
          (value.compareTo(LongMinBI) >= 0) && (value.compareTo(LongMaxBI) <= 0)
        )
          Some(value.longValue())
        else None
      assertEquals(actual, expected)
    }
  }

  test("int_low_bits_to_Int64 matches low-bit truncation and is idempotent") {
    forAll(genBigInt, Arbitrary.arbitrary[Long]) { (value, seed) =>
      val truncated =
        int64Value(PredefImpl.int_low_bits_to_Int64(valueInt(value)))
      assertEquals(truncated, value.longValue())

      val roundTripped =
        PredefImpl.int_low_bits_to_Int64(
          PredefImpl.int64_to_Int(valueInt64(seed))
        )
      assertEquals(int64Value(roundTripped), seed)
    }
  }

  test("add_Int64 matches Int addition followed by truncation") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertBinaryLaw(left, right, PredefImpl.add_Int64, (a, b) => a.add(b))
    }
  }

  test("sub_Int64 matches Int subtraction followed by truncation") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertBinaryLaw(
          left,
          right,
          PredefImpl.sub_Int64,
          (a, b) => a.subtract(b)
        )
    }
  }

  test("mul_Int64 matches Int multiplication followed by truncation") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertBinaryLaw(
          left,
          right,
          PredefImpl.mul_Int64,
          (a, b) => a.multiply(b)
        )
    }
  }

  test("div_Int64 matches Int division followed by truncation") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertBinaryLaw(
          left,
          right,
          PredefImpl.div_Int64,
          PredefImpl.divBigInteger
        )
    }
  }

  test("div_Int64 and mod_Int64 satisfy the Int64 divmod law") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        val quot =
          int64Value(PredefImpl.div_Int64(valueInt64(left), valueInt64(right)))
        val rem =
          int64Value(PredefImpl.mod_Int64(valueInt64(left), valueInt64(right)))
        val recomposed =
          int64Value(
            PredefImpl.add_Int64(
              PredefImpl.mul_Int64(valueInt64(quot), valueInt64(right)),
              valueInt64(rem)
            )
          )
        assertEquals(recomposed, left)
    }
  }

  test(
    "div_Int64 and mod_Int64 follow the Int laws on every pair of edge values"
  ) {
    // Random values almost never pair the lowest value with -1, the one
    // quotient that does not fit, or divide by zero.
    val edges = List(
      Long.MinValue,
      Long.MinValue + 1L,
      -1000000007L,
      -3L,
      -2L,
      -1L,
      0L,
      1L,
      2L,
      3L,
      1000000007L,
      Long.MaxValue - 1L,
      Long.MaxValue
    )
    for {
      left <- edges
      right <- edges
    } {
      val quot =
        int64Value(PredefImpl.div_Int64(valueInt64(left), valueInt64(right)))
      val rem =
        int64Value(PredefImpl.mod_Int64(valueInt64(left), valueInt64(right)))
      val clue = s"left = $left, right = $right"
      // x = d * (x / d) + (x mod d) in wrapping arithmetic.
      assertEquals(right * quot + rem, left, clue)
      assertBinaryLaw(
        left,
        right,
        PredefImpl.div_Int64,
        PredefImpl.divBigInteger
      )
      assertBinaryLaw(
        left,
        right,
        PredefImpl.mod_Int64,
        PredefImpl.modBigInteger
      )
      if (right == 0L) {
        // Division by zero is zero and the remainder is the left value.
        assertEquals(quot, 0L, clue)
        assertEquals(rem, left, clue)
      } else if (right > 0L) assert((0L <= rem) && (rem < right), clue)
      else assert((right < rem) && (rem <= 0L), clue)
    }
  }

  test("mod_Int64 matches Int mod followed by truncation") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertBinaryLaw(
          left,
          right,
          PredefImpl.mod_Int64,
          PredefImpl.modBigInteger
        )
    }
  }

  test(
    "bitwise Int64 functions match Int bitwise operations followed by truncation"
  ) {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertEquals(
          int64Value(PredefImpl.and_Int64(valueInt64(left), valueInt64(right))),
          left & right
        )
        assertEquals(
          int64Value(PredefImpl.or_Int64(valueInt64(left), valueInt64(right))),
          left | right
        )
        assertEquals(
          int64Value(PredefImpl.xor_Int64(valueInt64(left), valueInt64(right))),
          left ^ right
        )
    }
  }

  // not_Int64 is this xor
  test("xor_Int64 with -1 matches Int bitwise not followed by truncation") {
    forAll(Arbitrary.arbitrary[Long]) { value =>
      val expected = BigInteger.valueOf(value).not().longValue()
      val actual =
        int64Value(PredefImpl.xor_Int64(valueInt64(value), valueInt64(-1L)))
      assertEquals(actual, expected)
    }
  }

  test("Int64 shifts match the Int shift model followed by truncation") {
    forAll(Arbitrary.arbitrary[Long], genShiftCount) { (value, shift) =>
      val count = clampedShift(shift)
      val leftExpected =
        PredefImpl.shiftLeft(BigInteger.valueOf(value), count).longValue()
      val rightExpected =
        PredefImpl.shiftRight(BigInteger.valueOf(value), count).longValue()

      val leftActual =
        int64Value(
          PredefImpl.shift_left_Int64(valueInt64(value), valueInt64(shift))
        )
      val rightActual =
        int64Value(
          PredefImpl.shift_right_Int64(valueInt64(value), valueInt64(shift))
        )

      assertEquals(leftActual, leftExpected)
      assertEquals(rightActual, rightExpected)
    }
  }

  test("Int64 unsigned right shifts match the raw-bit logical shift model") {
    forAll(Arbitrary.arbitrary[Long], genShiftCount) { (value, shift) =>
      val expected =
        if (shift >= 64L || shift <= -64L) 0L
        else if (shift >= 0L) value >>> shift.toInt
        else value << (-shift).toInt

      val actual =
        int64Value(
          PredefImpl.shift_right_unsigned_Int64(
            valueInt64(value),
            valueInt64(shift)
          )
        )

      assertEquals(actual, expected)
    }
  }

  test("popcount_Int64 counts set bits in the raw 64-bit payload") {
    forAll(Arbitrary.arbitrary[Long]) { value =>
      assertEquals(
        int64Value(PredefImpl.popcount_Int64(valueInt64(value))),
        java.lang.Long.bitCount(value).toLong
      )
    }
  }

  test(
    "Float64 bit conversions round trip and agree with the Int conversions"
  ) {
    val unsignedMask = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)
    forAll(Arbitrary.arbitrary[Long]) { bits =>
      val float = PredefImpl.int64_bits_to_Float64(valueInt64(bits))
      val back = int64Value(PredefImpl.float64_bits_to_Int64(float))
      // float64_bits_to_Int gives the same bits as an unsigned Int.
      assertEquals(
        PredefImpl.float64_bits_to_Int(float),
        valueInt(BigInteger.valueOf(back).and(unsignedMask))
      )
      // A platform may answer with a different NaN than it was given.
      if (!java.lang.Double.isNaN(java.lang.Double.longBitsToDouble(bits)))
        assertEquals(back, bits)
    }
  }

  test("eq_Int64 matches signed Long equality") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertEquals(
          PredefImpl.eq_Int64(valueInt64(left), valueInt64(right)),
          if (left == right) Value.True else Value.False
        )
    }
  }

  test("cmp_Int64 matches signed Long ordering") {
    forAll(Arbitrary.arbitrary[Long], Arbitrary.arbitrary[Long]) {
      (left, right) =>
        assertEquals(
          PredefImpl.cmp_Int64(valueInt64(left), valueInt64(right)),
          Value.Comparison.fromInt(java.lang.Long.compare(left, right))
        )
    }
  }

  test(
    "float64_to_Int64 matches the documented rounding and signed-range contract"
  ) {
    forAll(Arbitrary.arbitrary[Long]) { bits =>
      val input = java.lang.Double.longBitsToDouble(bits)
      val floatValue = Value.VFloat(input)
      val actual = int64OptionValue(PredefImpl.float64_to_Int64(floatValue))
      val expected = modelFloat64ToInt64(input)
      assertEquals(actual, expected)
    }
  }

  test("float64_to_Int64 rejects 2^63 and accepts -2^63") {
    assertEquals(
      int64OptionValue(
        PredefImpl.float64_to_Int64(Value.VFloat(Int64UpperExclusiveDouble))
      ),
      None
    )
    assertEquals(
      int64OptionValue(
        PredefImpl.float64_to_Int64(Value.VFloat(Int64LowerInclusiveDouble))
      ),
      Some(Long.MinValue)
    )
  }

  test("int64_to_Float64 agrees with int_to_Float64(int64_to_Int(x))") {
    forAll(Arbitrary.arbitrary[Long]) { value =>
      val input = valueInt64(value)
      assertEquals(
        PredefImpl.int64_to_Float64(input),
        PredefImpl.int_to_Float64(PredefImpl.int64_to_Int(input))
      )
    }
  }
}
