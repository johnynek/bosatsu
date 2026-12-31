package dev.bosatsu

import dev.bosatsu.Value.{Str, VInt}
import EqCompare.given
import java.lang.Double.doubleToLongBits
import munit.Location

class PredefImplTest extends munit.FunSuite {
  test("random_bytes checks the entire count and draws on each execution") {
    val draw = PredefImpl.prog_random_bytes(VInt(32))
    def sample(): String =
      UnownedEffect(draw) match {
        case Right(bytes) =>
          PredefImpl.bytes_to_hex_String(bytes) match {
            case Str(hex) => hex
            case other    => fail(s"expected hex string, got ${other.show}")
          }
        case Left(err) => fail(s"random_bytes failed: ${err.show}")
      }

    val first = sample()
    assertEquals(first.length, 64)
    assertNotEquals(first, sample())
    List(BigInt(-1), BigInt(1) << 31, BigInt(1) << 100).foreach { count =>
      val result = UnownedEffect(PredefImpl.prog_random_bytes(VInt(count)))
      assertEquals(result.left.toOption.map(_.asSum.variant), Some(12))
    }
  }

  private val Inf = Double.PositiveInfinity
  private val NegInf = Double.NegativeInfinity
  private val NaN = Double.NaN

  // got is expected, where any NaN is the same as any other and 0.0 is not
  // the same as -0.0
  private def assertSameDouble(got: Double, expected: Double, clue: String)(
      using Location
  ): Unit =
    if (expected.isNaN) assert(got.isNaN, s"$clue: got $got, expected NaN")
    else
      assertEquals(
        doubleToLongBits(got),
        doubleToLongBits(expected),
        s"$clue: got $got, expected $expected"
      )

  test(
    "powFloat64 follows C99 Annex F.9.4.4, as the Python and C backends do"
  ) {
    val cases: List[(Double, Double, Double)] = List(
      // pow(+1, y) is 1 for every y, NaN included: java.lang.Math.pow gives
      // NaN for a NaN or infinite y
      (1.0, NaN, 1.0),
      (1.0, Inf, 1.0),
      (1.0, NegInf, 1.0),
      (1.0, 0.5, 1.0),
      (1.0, -3.0, 1.0),
      // pow(-1, ±∞) is 1: java.lang.Math.pow gives NaN
      (-1.0, Inf, 1.0),
      (-1.0, NegInf, 1.0),
      // pow(x, ±0) is 1 for every x, NaN included
      (NaN, 0.0, 1.0),
      (NaN, -0.0, 1.0),
      (Inf, 0.0, 1.0),
      (-2.0, -0.0, 1.0),
      // pow(±0, y) is ±∞ for y a negative odd integer, and +∞ for y = -∞
      // or any other y < 0
      (0.0, -1.0, Inf),
      (-0.0, -1.0, NegInf),
      (-0.0, -3.0, NegInf),
      (0.0, NegInf, Inf),
      (-0.0, NegInf, Inf),
      (-0.0, -2.0, Inf),
      (-0.0, -0.5, Inf),
      // pow(±0, y) is ±0 for y a positive odd integer, and +0 for any other
      // y > 0
      (0.0, 3.0, 0.0),
      (-0.0, 3.0, -0.0),
      (-0.0, 2.0, 0.0),
      (-0.0, 0.5, 0.0),
      // pow(x, -∞) is +∞ for |x| < 1 and +0 for |x| > 1
      (0.5, NegInf, Inf),
      (-0.5, NegInf, Inf),
      (2.0, NegInf, 0.0),
      (-2.0, NegInf, 0.0),
      // pow(x, +∞) is +0 for |x| < 1 and +∞ for |x| > 1
      (0.5, Inf, 0.0),
      (-0.5, Inf, 0.0),
      (2.0, Inf, Inf),
      (-2.0, Inf, Inf),
      // pow(-∞, y) is -0 for y a negative odd integer, +0 for any other
      // y < 0, -∞ for y a positive odd integer, and +∞ for any other y > 0
      (NegInf, -1.0, -0.0),
      (NegInf, -2.0, 0.0),
      (NegInf, 3.0, NegInf),
      (NegInf, 2.0, Inf),
      (NegInf, 0.5, Inf),
      // pow(+∞, y) is +0 for y < 0 and +∞ for y > 0
      (Inf, -1.0, 0.0),
      (Inf, 0.5, Inf),
      // a finite x < 0 to a finite non-integer y is NaN
      (-8.0, 0.5, NaN),
      (-1.0, 0.5, NaN),
      // any other NaN argument gives NaN, -1 included
      (NaN, 1.0, NaN),
      (NaN, NaN, NaN),
      (2.0, NaN, NaN),
      (-1.0, NaN, NaN),
      // exact finite results
      (2.0, 10.0, 1024.0),
      (-2.0, 3.0, -8.0),
      (-1.0, 3.0, -1.0),
      (-1.0, 2.0, 1.0)
    )
    cases.foreach { case (x, y, expected) =>
      assertSameDouble(PredefImpl.powFloat64(x, y), expected, s"pow($x, $y)")
    }
  }
}
