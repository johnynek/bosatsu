package dev.bosatsu

import cats.Eq
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import org.scalacheck.Arbitrary
import org.typelevel.paiges.Document

class LitTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 1000 else 100
    )

  val genFloatNoNaN: Gen[Lit.Float64] =
    Gen
      .oneOf(
        Arbitrary.arbitrary[Long].map(Lit.Float64.fromRawLongBits),
        Gen.const(Lit.Float64.fromDouble(java.lang.Double.POSITIVE_INFINITY)),
        Gen.const(Lit.Float64.fromDouble(java.lang.Double.NEGATIVE_INFINITY)),
        Gen.const(Lit.Float64.fromDouble(-0.0d)),
        Gen.const(Lit.Float64.fromDouble(0.0d))
      )
      .suchThat(f => !java.lang.Double.isNaN(f.toDouble))

  // NaNs with any sign and payload
  val genNaN: Gen[Lit.Float64] =
    Arbitrary.arbitrary[Long].map { seed =>
      val frac = (seed & 0x000fffffffffffffL) | 0x1L
      val sign = seed & 0x8000000000000000L
      Lit.Float64.fromRawLongBits(sign | 0x7ff0000000000000L | frac)
    }

  val genFloat64: Gen[Lit.Float64] =
    Gen.oneOf(
      genFloatNoNaN,
      genNaN,
      Gen.const(Lit.Float64.fromDouble(Double.NaN))
    )

  val genLit: Gen[Lit] =
    Gen.oneOf(
      Gen.choose(-10000, 10000).map(Lit.fromInt),
      Arbitrary.arbitrary[Long].map(Lit.Int64(_)),
      Arbitrary.arbitrary[String].map(Lit(_)),
      genFloatNoNaN,
      Gen
        .frequency(
          (10, Gen.choose(0, 0xd7ff)),
          (1, Gen.choose(0xe000, 1000000))
        )
        .map(Lit.fromCodePoint)
    )

  test("we can convert from Char to Lit") {
    forAll(Gen.choose(Char.MinValue, Char.MaxValue)) { (c: Char) =>
      try {
        val chr = Lit.fromChar(c)
        assertEquals(chr.asInstanceOf[Lit.Chr].asStr, c.toString)
      } catch {
        case _: IllegalArgumentException =>
          // there are at least 1million valid codepoints
          val cp = c.toInt
          assert((0xd800 <= cp && cp < 0xe000))
      }
    }
  }

  test("we can convert from Codepoint to Lit") {
    forAll(Gen.choose(-1000, 1500000)) { (cp: Int) =>
      try {
        val chr = Lit.fromCodePoint(cp)
        assertEquals(chr.asInstanceOf[Lit.Chr].toCodePoint, cp)
      } catch {
        case _: IllegalArgumentException =>
          // there are at least 1million valid codepoints
          assert(cp < 0 || (0xd800 <= cp && cp < 0xe000) || (cp > 1000000))
      }
    }
  }

  test("Lit ordering is correct") {
    forAll(genLit, genLit, genLit) { (a, b, c) =>
      OrderingLaws.law(a, b, c)
    }
  }

  test("we can parse from document") {
    forAll(genLit) { l =>
      assertEquals(
        Lit.parser.parseAll(Document[Lit].document(l).render(80)),
        Right(l)
      )
    }
  }

  test("Float64 equality, hashing and ordering compare bits") {
    forAll(genFloat64, genFloat64) { (a, b) =>
      val sameBits = a.toRawLongBits == b.toRawLongBits
      // hash-keyed passes, such as value sharing, use equals and hashCode
      assertEquals(a.equals(b), sameBits)
      assertEquals(Eq[Lit].eqv(a, b), sameBits)
      assertEquals(Ordering[Lit].compare(a, b) == 0, sameBits)
      if (sameBits) assertEquals(a.hashCode, b.hashCode)
    }
  }

  test("Float64 ordering is lawful and sorts NaN first") {
    val laws = forAll(genFloat64, genFloat64, genFloat64) { (a, b, c) =>
      OrderingLaws.law[Lit](a, b, c)
    }
    val nanFirst = forAll(genNaN, genFloatNoNaN) { (nan, f) =>
      assert(Ordering[Lit].compare(nan, f) < 0)
    }

    assert(
      Ordering[Lit].compare(
        Lit.Float64.fromDouble(-0.0),
        Lit.Float64.fromDouble(0.0)
      ) < 0
    )
    laws && nanFirst
  }

  test("semanticEquals is the runtime equality literal patterns use") {
    val zero = Lit.Float64.fromDouble(0.0)
    val negZero = Lit.Float64.fromDouble(-0.0)
    assertNotEquals[Lit, Lit](zero, negZero)
    assert(Lit.semanticEquals(zero, negZero))

    val floats = forAll(genFloat64, genFloat64) { (a, b) =>
      assertEquals(
        Lit.semanticEquals(a, b),
        PredefImpl.compareFloat64Total(a.toDouble, b.toDouble) == 0
      )
    }
    val others = forAll(genLit, genLit) { (a, b) =>
      (a, b) match {
        case (_: Lit.Float64, _: Lit.Float64) => ()
        case _ => assertEquals(Lit.semanticEquals(a, b), Eq[Lit].eqv(a, b))
      }
    }
    floats && others
  }

  test(".NaN renders and parses") {
    val nan = Lit.Float64.fromDouble(java.lang.Double.NaN)
    assertEquals(Document[Lit].document(nan).render(80), ".NaN")
    assertEquals(Lit.float64Parser.parseAll(".NaN"), Right(nan))
  }
}
