package dev.bosatsu

import dev.bosatsu.EqCompare.given
import dev.bosatsu.matchless.{BuiltinCompareDomain, CompareRel}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.ShowEdn
import org.scalacheck.Prop.forAll
import org.typelevel.paiges.Document

class Int64LiteralTest extends munit.ScalaCheckSuite {
  property(
    "signed values round-trip as Int64 through source, patterns and both codecs"
  ) {
    forAll { (n: Long) =>
      val lit = Lit.Int64(n)
      val text = n.toString + "i64"
      assertEquals(lit.repr, text)
      assertEquals(Document[Lit].document(lit).render(80), text)
      assertEquals(Lit.parser.parseAll(text), Right(lit))
      assertEquals(Type.getTypeOf(lit), Int64Intrinsics.int64Type)
      assertEquals(lit.unboxToAny, n: Any)
      assertEquals(Value.fromLit(lit), Value.VInt64(n))
      val encoded = ProtoConverter.litToProto(lit)
      assertNotEquals(encoded, ProtoConverter.litToProto(Lit.Integer(n)))
      assertEquals(ProtoConverter.litFromProto(encoded).get, lit)
      val codec = ShowEdn.patternCodec
      val pat = Pattern.Literal(lit)
      assertEquals(codec.decode(codec.encode(pat)), Right(pat))
    }
  }

  test("literal expressions and patterns need no conversion import") {
    TestUtils.runBosatsuTest(
      List("""package Client
        |test = Assertion(Some(42i64) matches Some(42i64), "round trip")
        |""".stripMargin),
      "Client",
      1
    )
  }

  test("rendering a full-width word as a power base preserves grouping") {
    val expr = Parser.unsafeParse(
      Declaration.nonBindingParser(""),
      "0xffff_ffff_ffff_ffffi64 ** 2i64"
    )
    assertEquals(expr.toDoc.render(80), "(-1i64) ** 2i64")
  }

  test("signed boundaries, word spellings and invalid literals") {
    List(
      "+42i64" -> 42L,
      "-0i64" -> 0L,
      "0b101_010i64" -> 42L,
      "0o52i64" -> 42L,
      "0x_2Ai64" -> 42L,
      "0xffff_ffff_ffff_ffffi64" -> -1L,
      "0x8000_0000_0000_0000i64" -> Long.MinValue,
      "-0x8000_0000_0000_0000i64" -> Long.MinValue,
      "-9_223_372_036_854_775_808i64" -> Long.MinValue,
      "9223372036854775807i64" -> Long.MaxValue
    ).foreach { case (text, n) =>
      assertEquals(Lit.parser.parseAll(text), Right(Lit.Int64(n)), text)
    }
    List(
      "9223372036854775808i64",
      "-9223372036854775809i64",
      "0x1_ffff_ffff_ffff_ffffi64",
      "-0xffff_ffff_ffff_ffffi64",
      "0i640",
      "42 i64",
      "1.0i64",
      "1e3i64",
      "0xi64",
      "1I64"
    ).foreach(text => assert(Lit.parser.parseAll(text).isLeft, text))
    assertEquals(Lit.parser.parseAll("42"), Right(Lit.Integer(42)))
  }

  test("EDN rejects out-of-range Int64 patterns") {
    val bad =
      ShowEdn.patternCodec.parse("""(plit (i64 "9223372036854775808"))""")
    assertEquals(bad, Left("invalid Int64 literal: 9223372036854775808"))
  }

  test("signed comparison, identity and cross-type isolation") {
    val min = Lit.Int64(Long.MinValue)
    val max = Lit.Int64(Long.MaxValue)
    val one = Lit.Int64(1)
    val integer = Lit.Integer(1)
    assert(
      Lit.semanticEquals(
        Lit.Int64(-1),
        Lit.parser.parseAll("0xffffffffffffffffi64").toOption.get
      )
    )
    assert(!Lit.semanticEquals(integer, one))
    assertEquals(CompareRel.Lt.compareLiterals(min, max), Some(true))
    assertEquals(CompareRel.Eq.compareLiterals(one, integer), None)
    assertEquals(
      BuiltinCompareDomain.ofLiteral(one),
      BuiltinCompareDomain.Int64Domain
    )
    val sorted =
      List[Lit](integer, min, one, max, Lit.Float64.fromDouble(1), Lit.Str("x"))
    assertEquals(sorted.reverse.sorted, sorted)
    sorted.foreach(a =>
      sorted.foreach { b =>
        assertEquals(Lit.litOrdering.compare(a, b) == 0, Lit.eqLit.eqv(a, b))
      }
    )
  }
}
