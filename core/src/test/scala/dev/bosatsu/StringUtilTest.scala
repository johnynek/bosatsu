package dev.bosatsu

import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class StringUtilTest extends munit.ScalaCheckSuite {
  // code points next to the ones prefixUpperBound treats specially: the end
  // of the surrogate gap and the last code point
  private val boundaryCodePoint: Gen[Int] =
    Gen.oneOf(
      0,
      'a'.toInt,
      'b'.toInt,
      0xd7fe,
      0xd7ff,
      0xe000,
      0xffff,
      0x10000,
      0x10fffe,
      0x10ffff
    )

  private val scalarValue: Gen[Int] =
    Gen.oneOf(Gen.choose(0, 0xd7ff), Gen.choose(0xe000, 0x10ffff))

  private val genString: Gen[String] =
    Gen
      .listOf(Gen.frequency((4, boundaryCodePoint), (1, scalarValue)))
      .map(StringUtil.fromCodePoints(_))

  // strings near `prefix`: unrelated, extending it, or cut short with one
  // code point changed
  private def genNear(prefix: String): Gen[String] = {
    val cps = StringUtil.codePoints(prefix)
    Gen.oneOf(
      genString,
      genString.map(prefix + _),
      for {
        keep <- Gen.choose(0, cps.length)
        cp <- Gen.frequency((4, boundaryCodePoint), (1, scalarValue))
        rest <- genString
      } yield StringUtil.fromCodePoints(cps.take(keep) :+ cp) + rest
    )
  }

  private def inPrefixRange(prefix: String, s: String): Boolean =
    StringUtil.codePointCompare(prefix, s) <= 0 &&
      StringUtil
        .prefixUpperBound(prefix)
        .forall(upper => StringUtil.codePointCompare(s, upper) < 0)

  test("prefixUpperBound examples") {
    def cps(items: Int*): String = StringUtil.fromCodePoints(items)
    assertEquals(StringUtil.prefixUpperBound(""), None)
    assertEquals(StringUtil.prefixUpperBound(cps(0x10ffff, 0x10ffff)), None)
    assertEquals(StringUtil.prefixUpperBound("ab"), Some("ac"))
    assertEquals(
      StringUtil.prefixUpperBound(cps('a'.toInt, 0x10ffff)),
      Some("b")
    )
    assertEquals(StringUtil.prefixUpperBound(cps(0xd7ff)), Some(cps(0xe000)))
    assertEquals(StringUtil.prefixUpperBound(cps(0xffff)), Some(cps(0x10000)))
  }

  property(
    "a string starts with a prefix exactly when it is in the prefix range"
  ) {
    val genPair =
      for {
        prefix <- genString
        s <- genNear(prefix)
      } yield (prefix, s)

    forAll(genPair) { case (prefix, s) =>
      assertEquals(inPrefixRange(prefix, s), s.startsWith(prefix), (prefix, s))
    }
  }
}
