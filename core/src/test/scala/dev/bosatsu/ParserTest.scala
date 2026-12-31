package dev.bosatsu

import cats.data.NonEmptyList
import Parser.Combinators
import java.math.BigInteger
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll
import org.typelevel.paiges.{Doc, Document}

import cats.implicits._
import cats.parse.{Parser0 => P0, Parser => P}
import Parser.{optionParse, unsafeParse, Indy}
import scala.collection.immutable.SortedSet

import Generators.{shrinkDecl, shrinkStmt, genCodePoints}

trait ParseFns {
  def region(s0: String, idx: Int): String =
    if (s0.isEmpty) s"empty string, idx = $idx"
    else if (s0.length == idx) {
      val s = s0 + "*"
      ("...(" + s.drop(idx - 20).take(20) + ")...")
    } else {
      val s = s0.updated(idx, '*')
      ("...(" + s.drop(idx - 20).take(30) + ")...")
    }

  @annotation.tailrec
  final def firstDiff(s1: String, s2: String): String =
    if (s1 == s2) ""
    else if (s1.isEmpty) s2
    else if (s2.isEmpty) s1
    else if (s1(0) == s2(0)) firstDiff(s1.tail, s2.tail)
    else
      s"${s1(0).toInt}: ${s1.take(20)}... != ${s2(0).toInt}: ${s2.take(20)}..."

}

object TestParseUtils extends ParseFns

abstract class ParserTestBase extends munit.ScalaCheckSuite with ParseFns {

  // This is so we can make Declarations without the region
  implicit protected val emptyRegion: Region = Region(0, 0)

  def parseTest[T](p: P0[T], str: String, expected: T, exidx: Int) =
    p.parse(str) match {
      case Right((rest, t)) =>
        val idx = if (rest == "") str.length else str.indexOf(rest)
        lazy val message = firstDiff(t.toString, expected.toString)
        assertEquals(
          t,
          expected,
          s"difference: $message, input syntax:\n\n\n$str\n\n"
        )
        assertEquals(idx, exidx)
      case Left(err) =>
        val idx = err.failedAtOffset
        fail(
          s"failed to parse: $str: at $idx in region ${region(str, idx)} with err: ${err}"
        )
    }

  def parseTestAll[T](p: P0[T], str: String, expected: T) =
    parseTest(p, str, expected, str.length)

  def roundTrip[T: Document](p: P0[T], str: String, lax: Boolean = false) =
    p.parse(str) match {
      case Right((rest, t)) =>
        val idx = if (rest == "") str.length else str.indexOf(rest)
        if (!lax) {
          assertEquals(idx, str.length, s"parsed: $t from: $str")
        }
        val tstr = Document[T].document(t).render(80)
        p.parse(tstr) match {
          case Right((_, t1)) =>
            assertEquals(t1, t)
          case Left(err) =>
            val idx = err.failedAtOffset
            val diff = firstDiff(str, tstr)
            fail(
              s"Diff: $diff.\nfailed to reparse: $tstr: $idx in region ${region(tstr, idx)} with err: ${err}"
            )
        }
      case Left(err) =>
        val idx = err.failedAtOffset
        fail(
          s"failed to parse: $str: $idx in region ${region(str, idx)} with err: ${err}"
        )
    }

  def roundTripExact[T: Document](p: P0[T], str: String) =
    p.parse(str) match {
      case Right((rest, t)) =>
        val idx = if (rest == "") str.length else str.indexOf(rest)
        assertEquals(idx, str.length, s"parsed: $t from: $str")
        val tstr = Document[T].document(t).render(80)
        assertEquals(tstr, str)
      case Left(err) =>
        val idx = err.failedAtOffset
        fail(
          s"failed to parse: $str: $idx in region ${region(str, idx)} with err: ${err}"
        )
    }

  def law[T: Document](p: P0[T])(t: T) = {
    val syntax = Document[T].document(t).render(80)
    parseTestAll(p, syntax, t)
  }

  def expectFail[T](p: P0[T], str: String, atIdx: Int) =
    p.parse(str) match {
      case Right((rest, t)) =>
        val idx = if (rest == "") str.length else str.indexOf(rest)
        fail(s"parsed $t to: $idx: ${region(str, idx)}")
      case Left(err) =>
        val idx = err.failedAtOffset
        def msg =
          s"failed to parse: $str: at $idx in region ${region(str, idx)} with err: ${err}"
        assertEquals(idx, atIdx, msg)
    }

  protected def minSuccessfulTests: Int =
    if (Platform.isScalaJvm) 300 else 10

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(minSuccessfulTests)
}

class ParserTest extends ParserTestBase {

  test("we can parse integers") {
    val propInts = forAll { (b: BigInt) =>
      val bstr = b.toString
      parseTestAll(Parser.integerString, bstr, bstr)
    }

    // we can also add _ in between any two digits
    case class Opaque(toS: String) // no shrinking
    val strGen: Gen[Opaque] =
      Arbitrary.arbitrary[BigInt].flatMap { b =>
        val bstr = b.abs.toString.take(5) // don't go nuts in size
        // randomly put some _ in between
        val sep = Gen.frequency((10, Gen.const("")), (1, Gen.const("_")))

        def loop(b: String): Gen[String] =
          if (b.length <= 1) Gen.const(b)
          else
            for {
              s <- sep
              tail <- loop(b.tail)
            } yield s"${b.charAt(0)}$s$tail"

        loop(bstr).map(Opaque(_))
      }

    parseTestAll(Parser.integerString, "1_000", "1_000")
    val propWithUnderscore = forAll(strGen) { case Opaque(s) =>
      parseTestAll(Parser.integerString, s, s)
    }
    Prop.all(propInts, propWithUnderscore)
  }

  test("string escape/unescape round trips") {
    val propRoundTrip =
      forAll(Gen.oneOf('\'', '"'), Arbitrary.arbitrary[String]) { (c, str) =>
        val str1 = Parser.escape(c, str)
        try {
          Parser.unescape(str1) match {
            case Right(str2) => assertEquals(str2, str)
            case Left(idx)   =>
              fail(s"failed at idx: $idx in $str: ${region(str, idx)}")
          }
        } catch {
          case t: Throwable =>
            fail(s"failed to decode: $str1 from $str, exception: $t")
        }
      }

    assertEquals(Parser.escape('"', "\t"), "\\t")
    assertEquals(Parser.escape('"', "\n"), "\\n")

    // unescape never throws:
    assert(Parser.unescape("\\x0").isLeft)
    assert(Parser.unescape("\\o0").isLeft)
    assert(Parser.unescape("\\u0").isLeft)
    assert(Parser.unescape("\\u00").isLeft)
    assert(Parser.unescape("\\u000").isLeft)
    assert(Parser.unescape("\\U0000").isLeft)
    val propUnescape = forAll((s: String) => Parser.unescape(s): Unit)
    // more brutal tests
    val propPrefixes = forAll { (s: String) =>
      val prefixes = List('x', 'o', 'u', 'U').map(c => s"\\$c")
      prefixes.foreach { p =>
        Parser.unescape(s"$p$s"): Unit
        ()
      }
    }

    assertEquals(Parser.unescape("\\u0020"), Right(" "))
    Prop.all(propRoundTrip, propUnescape, propPrefixes)
  }

  test("we can parse quoted strings") {
    val qstr = for {
      qchar <- Gen.oneOf('\'', '"')
      str <- Arbitrary.arbitrary[String]
    } yield (str, qchar)

    def law(str: String, qchar: Char) = {
      // we have to do this here, or otherwise broken scalacheck shrinking gets us
      val qstr = qchar.toString
      val quoted = qstr + Parser.escape(qchar, str) + qstr
      parseTestAll(Parser.escapedString(qchar), quoted, str)
    }

    val prop = forAll(qstr) { case (s, c) => law(s, c) }

    parseTestAll(Parser.escapedString('\''), "''", "")
    parseTestAll(Parser.escapedString('\''), "'\\o44'", "$")
    parseTestAll(Parser.escapedString('\''), "'\\x24'", "$")
    parseTestAll(Parser.escapedString('\''), "'\\u0024'", "$")
    parseTestAll(Parser.escapedString('\''), "'\\U00000024'", "$")
    parseTestAll(Parser.escapedString('"'), "\"\"", "")
    parseTestAll(Parser.escapedString('\''), "'foo\\tbar'", "foo\tbar")
    parseTestAll(Parser.escapedString('\''), "'foo\tbar'", "foo\tbar")
    parseTestAll(Parser.escapedString('\''), "'foo\\\nbar'", "foobar")
    parseTestAll(Parser.escapedString('\''), "'\\\nfoo'", "foo")
    parseTestAll(Parser.escapedString('\''), "'\\\n'", "")
    parseTestAll(Parser.escapedString('"'), "\"foo\\\nbar\"", "foobar")
    parseTestAll(Parser.escapedString('\''), "'foo\\\n  bar'", "foo  bar")

    val regressions = List(("'", '\''))

    regressions.foreach { case (s, c) => law(s, c) }
    prop
  }

  test("string escapes must name Unicode scalar values") {
    val grin = new String(Character.toChars(0x1f600))
    parseTestAll(Parser.escapedString('"'), "\"\\U0001F600\"", grin)
    parseTestAll(
      Parser.escapedString('"'),
      "\"\\U0010FFFF\"",
      new String(Character.toChars(0x10ffff))
    )
    parseTestAll(
      Parser.escapedString('"'),
      "\"\\\n\\u0000\\U0010FFFF\\\n\"",
      "\u0000" + new String(Character.toChars(0x10ffff))
    )
    parseTestAll(
      Parser.escapedString('"'),
      "\"\\uD7FF\\uE000\"",
      "\uD7FF\uE000"
    )
    parseTestAll(Parser.escapedString('"'), "\"" + grin + "\"", grin)

    // a surrogate escape is half of a UTF-16 pair, not a character: on the
    // JVM "\ud83d" ++ "\ude00" would merge into one code point
    val surrogates =
      List(
        "\\ud83d",
        "\\ude00",
        "\\uD800",
        "\\uDFFF",
        "\\ud83d\\ude00",
        "\\U0000D83D"
      )
    surrogates.foreach { esc =>
      val str = "\"" + esc + "\""
      assert(Parser.escapedString('"').parseAll(str).isLeft, str)
      assert(Lit.parser.parseAll(str).isLeft, str)
      assert(Lit.parser.parseAll(".'" + esc + "'").isLeft, esc)
    }
    // above the last code point, and too large for an Int, fail without throwing
    List("\\U00110000", "\\UFFFFFFFF", "\\U80000000").foreach { esc =>
      val str = "\"" + esc + "\""
      assert(Parser.escapedString('"').parseAll(str).isLeft, str)
      assert(Parser.unescape(esc).isLeft, esc)
    }
    // raw lone surrogates are not characters either
    List("\"\ud83d\"", "\"\ude00\"", "\"\ude00\ude00\"", "\"a\ud83db\"")
      .foreach { str =>
        assert(Parser.escapedString('"').parseAll(str).isLeft, str)
      }
    List("\\ud83d", "\\ude00", "\\U0000DFFF").foreach { esc =>
      assert(Parser.unescape(esc).isLeft, esc)
    }
    assertEquals(Parser.unescape("\\U0001F600"), Right(grin))
  }

  test("string patterns reject surrogate escapes") {
    // "\ud83d${c}" used to match the high half of "😀" and bind c to the
    // lone low half
    val bad = List(
      "\"\\ud83d${c}\"",
      "\"\\ud83d$.{c}\"",
      "\"${a}\\ude00\""
    )
    bad.foreach { str =>
      assert(Pattern.matchParser.parseAll(str).isLeft, str)
      // the same pattern with a scalar value escape parses
      val ok = str.replace("\\ud83d", "\\u0041").replace("\\ude00", "\\u0041")
      assert(Pattern.matchParser.parseAll(ok).isRight, ok)
    }
  }

  test("we can parse interpolated strings") {
    def singleq(str1: String, res: List[Either[Json, String]]) =
      parseTestAll(
        StringUtil
          .interpolatedString(
            '\'',
            P.string("${").as((j: Json) => j),
            Json.parser,
            P.char('}')
          )
          .map(_.map {
            case Right((_, str)) => Right(str)
            case Left(l)         => Left(l)
          }),
        str1,
        res
      )

    // scala complains about things that look like interpolation strings that aren't interpolated
    val dollar = '$'.toString
    singleq("''", List())
    singleq("'foo\\\\qbar'", List(Right("foo\\qbar")))
    singleq("'foo\tbar'", List(Right("foo\tbar")))
    singleq("'foo\\\nbar'", List(Right("foobar")))
    singleq(s"'foo\\$dollar{bar}'", List(Right(s"foo$dollar{bar}")))
    // foo$bar is okay, it is only foo${bar} that needs to be escaped
    singleq(s"'foo${dollar}bar'", List(Right(s"foo${dollar}bar")))
    singleq(
      s"'foo$dollar{42}'",
      List(Right("foo"), Left(Json.JNumberStr("42")))
    )
    singleq(s"'$dollar{42}'", List(Left(Json.JNumberStr("42"))))
    singleq(
      s"'$dollar{42}bar'",
      List(Left(Json.JNumberStr("42")), Right("bar"))
    )
  }

  test("we can decode any utf16") {
    val p =
      StringUtil.utf16Codepoint.repAs(using StringUtil.codePointAccumulator) |
        P.pure("")

    forAll(Gen.listOf(genCodePoints)) { cps =>
      val strbuilder = new java.lang.StringBuilder
      cps.foreach(strbuilder.appendCodePoint(_))
      val str = strbuilder.toString
      val hex = cps.map(_.toHexString)

      val parsed = p.parseAll(str)
      assertEquals(parsed, Right(str))

      assertEquals(
        parsed.map(StringUtil.codePoints),
        Right(cps),
        s"hex = $hex, str = ${StringUtil.codePoints(str)} utf16 = ${str.toCharArray().toList.map(_.toInt.toHexString)}"
      )
    }
  }

  test("Identifier round trips") {
    val prop = forAll(Generators.identifierGen)(law(Identifier.parser))

    val examples =
      List("foo", "`bar`", "`bar foo`", "`with \\`internal`", "operator +")

    examples.foreach(roundTrip(Identifier.parser, _))
    prop
  }

  test("synthentics parse") {
    forAll { (str: String) =>
      if (str.nonEmpty) {
        val synth = Identifier.synthetic(str)
        val parsed =
          Identifier.bindableWithSynthetic.parseAll(synth.sourceCodeRepr)
        assertEquals(parsed, Right(synth))
      }
    }
  }

  test("bindableWithSynthetic distinguishes synthetic from backticked") {
    val synthetic = Identifier.bindableWithSynthetic.parseAll("_x")
    assertEquals(synthetic, Right(Identifier.synthetic("x")))

    val backticked = Identifier.bindableWithSynthetic.parseAll("`_x`")
    assertEquals(backticked, Right(Identifier.Backticked("_x")))
  }

  test("we can append to an identifier and parse it") {
    forAll(Generators.bindIdentGen, Arbitrary.arbitrary[String]) { (b, str) =>
      val i1 = Identifier.appendToName(b, str)

      val src = i1.sourceCodeRepr
      assertEquals(Identifier.unsafe(src).sourceCodeRepr, src)
    }
  }

  test("we can parse lists") {
    forAll { (ls: List[Long], spaceCnt0: Int) =>
      val spaceCount = spaceCnt0 & 7
      val str0 = ls.toString
      val str = str0.flatMap {
        case ',' => "," + (" " * spaceCount)
        case c   => c.toString
      }

      val listOfStr: P[List[String]] =
        P.string("List(") *>
          Parser.integerString.nonEmptyList
            .map(_.toList)
            .orElse(P.pure(Nil)) <*
          P.char(')')

      parseTestAll(listOfStr, str, ls.map(_.toString))
    }
  }

  test("we can parse dicts") {
    val strDict = Parser.dictLikeParser(
      Parser.escapedString('\''),
      Parser.escapedString('\'')
    )
    parseTestAll(strDict, "{}", Nil)
    parseTestAll(strDict, "{'a': 'b'}", List(("a", "b")))
    parseTestAll(strDict, "{ 'a' : 'b' }", List(("a", "b")))
    parseTestAll(strDict, "{'a' : 'b', 'c': 'd'}", List(("a", "b"), ("c", "d")))
    parseTestAll(
      strDict,
      "{'a' : 'b',\n'c': 'd'}",
      List(("a", "b"), ("c", "d"))
    )
    parseTestAll(
      strDict,
      "{'a' : 'b',\n\t'c': 'd'}",
      List(("a", "b"), ("c", "d"))
    )
    parseTestAll(
      strDict,
      "{'a' : 'b',\n  'c': 'd'}",
      List(("a", "b"), ("c", "d"))
    )

    case class WildDict(
        stringRepNoCurlies: List[String],
        original: List[(String, String)]
    ) {
      def stringRep: String = stringRepNoCurlies.mkString("{", "", "}")

      def addEntry(strings: List[String], k: String, v: String): WildDict =
        if (stringRepNoCurlies.isEmpty) WildDict(strings, (k, v) :: original)
        else
          WildDict(strings ::: ("," :: stringRepNoCurlies), (k, v) :: original)
    }

    val genString = Arbitrary.arbitrary[String]
    val wsGen = Gen.listOf(Gen.oneOf(' ', '\t', '\n')).map(_.mkString)
    def q(s: String): String = "'" + Parser.escape('\'', s) + "'"

    val genItem: Gen[(List[String], (String, String))] =
      for {
        preK <- wsGen
        k <- genString
        postK <- wsGen
        preV <- wsGen
        v <- genString
        postV <- wsGen
      } yield (List(preK, q(k), postK, ":", preV, q(v), postV), (k, v))

    val genWild: Gen[WildDict] =
      Gen.listOf(genItem).map { items =>
        items.foldLeft(WildDict(Nil, Nil)) { case (wd, (s, (k, v))) =>
          wd.addEntry(s, k, v)
        }
      }

    forAll(genWild) { wd =>
      parseTestAll(strDict, wd.stringRep, wd.original)
    }
  }

  test("we can parse RecordConstructors") {
    def check(str: String) =
      roundTrip[Declaration](
        Declaration.recordConstructorP(
          "",
          Declaration.varP,
          Declaration.varP.orElse(Declaration.lits)
        ),
        str
      )

    check("Foo { bar }")
    check("Foo{bar}")
    check("Foo {}")
    check("Foo{}")
    check("Foo(bar)")
    check("Foo(bar\n)")
    check("Foo {   bar   }")
    check("Foo {\nbar\n}")

    check("Foo { bar: baz }")
    check("Foo{bar:baz}")
    check("Foo {   bar : baz   }")
    check("Foo {\nbar:\n\tbaz}")
    check("Foo {\nbar:\n\n\tbaz}")

    check("Foo { bar, baz }")
    check("Foo{bar,baz}")
    check("Foo(bar,baz)")
    check("Foo {   bar , baz  }")
    check("Foo {\nbar,\n baz}")
    check("Foo {\nbar\n, baz}")

    check("Foo { bar, baz: 42 }")
    check("Foo{bar,baz:42}")
    check("Foo {   bar , baz : 42  }")
    check("Foo {\nbar,\n baz:\n 42}")
    check("Foo {\nbar\n, baz\n:\t42}")

    check("Foo { bar: baz, quux: 42 }")
    check("Foo{bar:baz,quux:42}")
    check("Foo {   bar : baz , quux : 42  }")
    check("Foo {\nbar:\n\tbaz, quux:\n\t42\n\t}")
    check("Foo {\nbar:\n\n\tbaz,\nquux\n:\n42\n}")

    check("Foo { bar: baz, ..base }")
    check("Foo{bar:baz,..base}")
    check("Foo { bar, ..base }")
    check("Foo { ..base }")
    check("Foo { .. base }")
    check("Foo { bar, ..base, }")
    check("Foo { ..base, }")
    check("Foo { .. .NaN }")
    check("Foo { .. .'x' }")

    val rp = Declaration.recordConstructorP(
      "",
      Declaration.varP,
      Declaration.varP.orElse(Declaration.lits)
    )
    assert(rp.parseAll("Foo { ..x, a: 1 }").isLeft)
    assert(rp.parseAll("Foo { ..x, ..y }").isLeft)
    assert(rp.parseAll("Foo { .. }").isLeft)
    assert(rp.parseAll("Foo { ... }").isLeft)

    check("Foo{x:1}")
    // from scalacheck
    // check("Ze8lujlrbo {wlqOvp: {}}")
  }

  test("dict bases round trip after entries or the entire comprehension") {
    val parser = Declaration.parser("").map(_.replaceRegions(emptyRegion))
    List(
      "{k: v, ..base}",
      "{k: v .. base}",
      "{x: a, y: b, ..empty_Dict(ord)}",
      "{k: v for (k, v) in pairs, ..base}",
      "{k: v for (k, v) in pairs if keep(k), ..base}",
      "{k: v, .. .NaN}"
    ).foreach(roundTripExact(parser, _))
    roundTrip(parser, "{x: a, # comment\n y: b,\n .. base,\n}", lax = false)
    roundTrip(
      parser,
      "{k: v for k in keys if keep(k),\n # comment\n ..base,}",
      lax = false
    )
    val parsed = unsafeParse(parser, "{k: v, ..base}")
    parsed match {
      case Declaration.DictDecl(_, Some(from)) =>
        assertEquals(from.region, emptyRegion)
      case other => fail(s"missing dict update source: $other")
    }
  }

  test("dict bases require entries and a single final update expression") {
    val parser = Declaration.parser("")
    List(
      "{..base}",
      "{..base, k: v}",
      "{k: v, ..}",
      "{k: v, ...base}",
      "{k: v, ..base, x: y}",
      "{k: v, ..base, ..other}",
      "{k: v, ..base for k in keys}",
      "{k: v for k in keys, ..base, ..other}",
      "[k for k in keys, ..base]"
    ).foreach(src => assert(parser.parseAll(src).isLeft, src))
  }

  test("set literals and comprehensions round trip, with or without a base") {
    val parser = Declaration.parser("").map(_.replaceRegions(emptyRegion))
    List(
      "{a}",
      "{a, b, c}",
      "{'red', 'green'}",
      "{f(a), [b], (c, d)}",
      "{{a}, {b: c}, {}}",
      "{a, ..base}",
      "{a .. base}",
      "{a, b, ..empty_Set(ord)}",
      "{x for x in xs}",
      "{f(x) for x in xs if keep(x)}",
      "{x for x in xs, ..base}",
      "{x for (x, _) in pairs if keep(x), ..base}",
      "{a, .. .NaN}"
    ).foreach(roundTripExact(parser, _))
    roundTrip(parser, "{a,}", lax = false)
    roundTrip(parser, "{a, # comment\n b,\n .. base,\n}", lax = false)
    roundTrip(
      parser,
      "{x for x in xs if keep(x),\n # comment\n ..base,}",
      lax = false
    )
  }

  test("braces with entries are a dict, with items a set, and empty a dict") {
    val parser = Declaration.parser("").map(_.replaceRegions(emptyRegion))
    def isSet(src: String): Boolean =
      unsafeParse(parser, src) match {
        case Declaration.SetDecl(_, _)  => true
        case Declaration.DictDecl(_, _) => false
        case other                      => fail(s"expected braces: $other")
      }

    List("{a}", "{a, b}", "{a for a in xs}", "{a, ..base}", "{a .. base}")
      .foreach(src => assert(isSet(src), src))
    List(
      "{}",
      "{ }",
      "{a: b}",
      "{a : b}",
      "{a: b for a in xs}",
      "{a: b, ..base}"
    )
      .foreach(src => assert(!isSet(src), src))

    unsafeParse(parser, "{a, b, ..base}") match {
      case Declaration.SetDecl(ListLang.NonEmpty.Items(items), Some(from)) =>
        assertEquals(items.length, 2)
        assertEquals(from.region, emptyRegion)
      case other => fail(s"missing set update source: $other")
    }
  }

  test("sets cannot mix with dict entries, splice, or repeat a base") {
    val parser = Declaration.parser("")
    List(
      "{a, b: c}",
      "{a: b, c}",
      "{a: b for a in xs, c}",
      "{a for a in xs, b: c}",
      "{a for a in xs, b}",
      "{*a}",
      "{a, *b}",
      "{a, ..}",
      "{a, ...base}",
      "{a, ..base, b}",
      "{a, ..base, ..other}",
      "{a, ..base for a in xs}",
      "{a for a in xs, ..base, ..other}"
    ).foreach(src => assert(parser.parseAll(src).isLeft, src))

    // The first element fixes the kind, and the error is at the element of
    // the other kind: the parser does not go back and try the whole literal
    // again as the other one.
    expectFail(parser, "{a, b: c}", 5)
    expectFail(parser, "{a: b, c}", 8)
    // Only a `..base` can follow a comprehension.
    expectFail(parser, "{a for a in xs, b}", 16)
  }

  test("Declaration.toPattern rejects record constructor updates") {
    val ordinary = unsafeParse(Declaration.parser(""), "Foo { a: 1 }")
      .asInstanceOf[Declaration.NonBinding]
    assert(Declaration.toPattern(ordinary).nonEmpty)

    val updated = unsafeParse(Declaration.parser(""), "Foo { a: 1, ..base }")
      .asInstanceOf[Declaration.NonBinding]
    assertEquals(Declaration.toPattern(updated), None)
  }

  test("record update docs disambiguate dot-leading literals") {
    val charUpdate = Declaration.RecordConstructor(
      Identifier.Constructor("Foo"),
      Nil,
      Some(Declaration.Literal(Lit.fromChar('x')))
    )
    val nanUpdate = Declaration.RecordConstructor(
      Identifier.Constructor("Foo"),
      Nil,
      Some(Declaration.Literal(Lit.Float64.fromDouble(Double.NaN)))
    )
    val matchesUpdate = Declaration.RecordConstructor(
      Identifier.Constructor("Foo"),
      Nil,
      Some(
        Declaration.Matches(
          Declaration.Literal(Lit.fromChar('x')),
          Pattern.Literal(Lit.fromInt(1)),
          None
        )
      )
    )

    assertEquals(charUpdate.toDoc.render(80), "Foo {.. .'x'}")
    assertEquals(nanUpdate.toDoc.render(80), "Foo {.. .NaN}")
    assertEquals(matchesUpdate.toDoc.render(80), "Foo {.. .'x' matches 1}")

    val pNoRegion = Declaration.parser("").map(_.replaceRegions(emptyRegion))
    law(pNoRegion)(charUpdate)
    law(pNoRegion)(nanUpdate)
    law(pNoRegion)(matchesUpdate)
  }

  test("record update docs roundtrip any non-binding update source") {
    val pNoRegion = Declaration.parser("").map(_.replaceRegions(emptyRegion))
    val prop = forAll(Generators.genNonBinding(5)) { update =>
      val recordUpdate = Declaration.RecordConstructor(
        Identifier.Constructor("Foo"),
        Nil,
        Some(update)
      )
      law(pNoRegion)(recordUpdate)
    }

    prop
  }

  test("Declaration.toPattern handles parens around non-bindings") {
    val wrapped = unsafeParse(Declaration.parser(""), "(x)")
      .asInstanceOf[Declaration.NonBinding]
    assert(Declaration.toPattern(wrapped).nonEmpty)
  }

  test("record constructor updateFrom defaults to None") {
    val rc = Declaration.RecordConstructor(Identifier.Constructor("Foo"), Nil)
    assertEquals(rc.updateFrom, None)
  }

  test("replaceRegions updates record constructor spread source regions") {
    val parsed = unsafeParse(Declaration.parser(""), "Foo { a: 1, ..base }")
      .asInstanceOf[Declaration.NonBinding]
    val replaced = parsed.replaceRegionsNB(emptyRegion)

    replaced match {
      case Declaration.RecordConstructor(_, _, Some(from)) =>
        assertEquals(replaced.region, emptyRegion)
        assertEquals(from.region, emptyRegion)
      case other =>
        fail(
          s"expected record constructor with update source after replaceRegions, got: $other"
        )
    }
  }

  test("we can parse tuples") {
    val propTuple = forAll { (ls: List[Long], spaceCnt0: Int) =>
      val spaceCount = spaceCnt0 & 7
      val pad = " " * spaceCount
      val str =
        ls match {
          case h :: Nil => s"($h,$pad)"
          case _        =>
            ls.mkString("(", "," + pad, ")")
        }
      parseTestAll(
        Parser.integerString.tupleOrParens,
        str,
        Right(ls.map(_.toString))
      )
    }

    // a single item is parsed as parens
    val propSingle = forAll { (it: Long, spaceCnt0: Int) =>
      val spaceCount = spaceCnt0 & 7
      val pad = " " * spaceCount
      val str = s"($it$pad)"
      parseTestAll(Parser.integerString.tupleOrParens, str, Left(it.toString))
    }
    Prop.all(propTuple, propSingle)
  }

  test("we can parse blocks") {
    val indy =
      OptIndent.block(Indy.lift(P.string("if foo")), Indy.lift(P.string("bar")))
    val p = indy.run("")
    parseTestAll(p, "if foo: bar", ((), OptIndent.same(())))
    parseTestAll(p, "if foo:\n\tbar", ((), OptIndent.paddedIndented(1, 4, ())))
    parseTestAll(
      p,
      "if foo:\n    bar",
      ((), OptIndent.paddedIndented(1, 4, ()))
    )
    parseTestAll(p, "if foo:\n  bar", ((), OptIndent.paddedIndented(1, 2, ())))

    import Indy.IndyMethods
    val repeated = indy.nonEmptyList(Indy.lift(Parser.toEOL1))

    val single = ((), OptIndent.notSame(Padding(1, Indented(2, ()))))
    parseTestAll(
      repeated.run(""),
      "if foo:\n  bar\nif foo:\n  bar",
      NonEmptyList.of(single, single)
    )

    // we can nest blocks
    parseTestAll(
      OptIndent.block(Indy.lift(P.string("nest")), indy)(""),
      "nest: if foo: bar",
      ((), OptIndent.same(((), OptIndent.same(()))))
    )
    parseTestAll(
      OptIndent.block(Indy.lift(P.string("nest")), indy)(""),
      "nest:\n  if foo: bar",
      ((), OptIndent.paddedIndented(1, 2, ((), OptIndent.same(()))))
    )
    parseTestAll(
      OptIndent.block(Indy.lift(P.string("nest")), indy)(""),
      "nest:\n  if foo:\n    bar",
      (
        (),
        OptIndent.paddedIndented(1, 2, ((), OptIndent.paddedIndented(1, 2, ())))
      )
    )

    val simpleBlock = OptIndent
      .block(
        Indy.lift(Parser.lowerIdent <* Parser.maybeSpace),
        Indy.lift(Parser.lowerIdent)
      )
      .nonEmptyList(Indy.toEOLIndent)

    val sbRes = NonEmptyList.of(
      ("x1", OptIndent.paddedIndented(1, 2, "x2")),
      ("y1", OptIndent.paddedIndented(1, 3, "y2"))
    )
    parseTestAll(simpleBlock(""), "x1:\n  x2\ny1:\n   y2", sbRes)

    parseTestAll(
      OptIndent.block(Indy.lift(Parser.lowerIdent), simpleBlock)(""),
      "block:\n  x1:\n    x2\n  y1:\n     y2",
      ("block", OptIndent.paddedIndented(1, 2, sbRes))
    )
  }

  def trName(s: String): TypeRef.TypeName =
    TypeRef.TypeName(TypeName(Identifier.Constructor(s)))

  test("we can parse TypeRefs") {
    parseTestAll(TypeRef.parser, "foo", TypeRef.TypeVar("foo"))
    parseTestAll(TypeRef.parser, "Foo", trName("Foo"))

    parseTestAll(
      TypeRef.parser,
      "forall a. a",
      TypeRef.TypeForAll(
        NonEmptyList.of((TypeRef.TypeVar("a"), None)),
        TypeRef.TypeVar("a")
      )
    )
    parseTestAll(
      TypeRef.parser,
      "forall a, b. f[a] -> f[b]",
      TypeRef.TypeForAll(
        NonEmptyList
          .of((TypeRef.TypeVar("a"), None), (TypeRef.TypeVar("b"), None)),
        TypeRef.TypeArrow(
          TypeRef.TypeApply(
            TypeRef.TypeVar("f"),
            NonEmptyList.of(TypeRef.TypeVar("a"))
          ),
          TypeRef.TypeApply(
            TypeRef.TypeVar("f"),
            NonEmptyList.of(TypeRef.TypeVar("b"))
          )
        )
      )
    )
    roundTrip(TypeRef.parser, "forall a, b. f[a] -> f[b]")
    roundTrip(TypeRef.parser, "(forall a, b. f[a]) -> f[b]")
    roundTrip(TypeRef.parser, "(forall a, b. f[a])[Int]") // apply a type

    parseTestAll(
      TypeRef.parser,
      "Foo -> Bar",
      TypeRef.TypeArrow(trName("Foo"), trName("Bar"))
    )
    parseTestAll(
      TypeRef.parser,
      "Foo -> Bar -> baz",
      TypeRef.TypeArrow(
        trName("Foo"),
        TypeRef.TypeArrow(trName("Bar"), TypeRef.TypeVar("baz"))
      )
    )
    parseTestAll(
      TypeRef.parser,
      "(Foo -> Bar) -> baz",
      TypeRef.TypeArrow(
        TypeRef.TypeArrow(trName("Foo"), trName("Bar")),
        TypeRef.TypeVar("baz")
      )
    )
    parseTestAll(
      TypeRef.parser,
      "Foo[Bar]",
      TypeRef.TypeApply(trName("Foo"), NonEmptyList.of(trName("Bar")))
    )

    forAll(Generators.typeRefGen) { tref =>
      parseTestAll(TypeRef.parser, tref.toDoc.render(80), tref)
    }
  }

  test("we can parse fully pathed types") {
    import rankn.Type
    import Type._

    def check(s: String, t: Type) = parseTestAll(Type.fullyResolvedParser, s, t)

    val varA = TyVar(Var.Bound("a"))
    val varB = TyVar(Var.Bound("b"))
    val FooBarBar = TyConst(
      Const.Defined(
        PackageName.parts("Foo", "Bar"),
        TypeName(Identifier.Constructor("Bar"))
      )
    )
    check("a", varA)
    check("Foo/Bar::Bar", FooBarBar)
    check("a -> Foo/Bar::Bar", Fun(varA, FooBarBar))
    check(
      "forall a, b. Foo/Bar::Bar[a, b]",
      Type.forAll(
        List((Var.Bound("a"), Kind.Type), (Var.Bound("b"), Kind.Type)),
        TyApply(TyApply(FooBarBar, varA), varB)
      )
    )
    check(
      "forall a. forall b. Foo/Bar::Bar[a, b]",
      Type.forAll(
        List((Var.Bound("a"), Kind.Type), (Var.Bound("b"), Kind.Type)),
        TyApply(TyApply(FooBarBar, varA), varB)
      )
    )
    check("(a)", varA)
    check("(a, b)", Tuple(List(varA, varB)))
  }

  test("we can parse python style list expressions") {
    val pident = Parser.lowerIdent
    implicit val stringDoc: Document[String] =
      Document.instance[String](Doc.text(_))

    val llp = ListLang.parser(pident, pident, pident)
    roundTrip(llp, "[a]")
    roundTrip(llp, "[\n    a\n  ]")
    roundTrip(llp, "[]")
    roundTrip(llp, "[  ]")
    roundTrip(llp, "[a , b]")
    roundTrip(llp, "[a , b]")
    roundTrip(llp, "[a , *b]")
    roundTrip(llp, "[a ,\n*b,\n c]")
    roundTrip(llp, "[  a ,\n*b ,  \n      c]")
    roundTrip(llp, "[x for y in z]")
    roundTrip(llp, "[x for y in z if w]")
    roundTrip(ListLang.SpliceOrItem.parser(pident), "a")
    roundTrip(ListLang.SpliceOrItem.parser(pident), "*a")
  }

  test("we can parse operators") {
    val singleToks = List(
      "+",
      "-",
      "*",
      "!",
      "$",
      "%",
      "^",
      "&",
      "*",
      "|",
      "?",
      "/",
      "<",
      ">",
      "~"
    )
    val withEq = "=" :: singleToks

    val allLen2 = (withEq, withEq).mapN(_ + _)
    val allLen3 = (allLen2, withEq).mapN(_ + _)

    (singleToks ::: allLen2 ::: allLen3).foreach { opStr =>
      if ((opStr != "<-") && (opStr != "->")) {
        roundTrip(Operators.operatorToken, opStr)
      }
    }

    expectFail(Operators.operatorToken, "=", 1)
    expectFail(Operators.operatorToken, "<-", 2)
  }

  test("test import statements") {
    roundTrip(Import.parser, "from Foo import bar, baz")
    roundTrip(Import.parser, "from Foo import bar as quux, baz")
    roundTrip(Import.parser, "from Foo import bar as quux, baz")
    roundTrip(Import.parser, "from Foo import (\nbar as quux,\nbaz)")
  }
}

/** This is a separate class since some of these are very slow
  */
class SyntaxParseTest extends ParserTestBase {

  def mkVar(n: String): Declaration.Var =
    Declaration.Var(Identifier.Name(n))

  test("we can parse comments") {
    val gen =
      Generators.commentGen(Generators.padding(Generators.genDeclaration(0), 1))
    val prop = forAll(gen) { comment =>
      parseTestAll(
        CommentStatement
          .parser(i => Padding.parser(Declaration.parser(i)))
          .run(""),
        Document[CommentStatement[Padding[Declaration]]]
          .document(comment)
          .render(80),
        comment
      )
    }

    val commentLit = """#foo
#bar

1"""
    parseTestAll(
      Declaration.parser(""),
      commentLit,
      Declaration.CommentNB(
        CommentStatement(
          NonEmptyList.of("foo", "bar"),
          Padding(1, Declaration.Literal(Lit.fromInt(1)))
        )
      )
    )

    val parensComment = """(#foo
#bar

1)"""
    parseTestAll(
      Declaration.parser(""),
      parensComment,
      Declaration.Parens(
        Declaration.CommentNB(
          CommentStatement(
            NonEmptyList.of("foo", "bar"),
            Padding(1, Declaration.Literal(Lit.fromInt(1)))
          )
        )
      )
    )
    prop
  }

  test("we can parse Lit.Integer") {
    forAll { (bi: BigInt) =>
      roundTrip(Lit.parser, bi.toString)
    }
  }

  test("we can parse Float64 literals") {
    def withUnderscores(raw: String): Gen[String] =
      if (raw.length <= 1) Gen.const(raw)
      else {
        val head = raw.head.toString
        raw.tail.toList.foldLeft(Gen.const(head)) { (gen, c) =>
          for {
            prefix <- gen
            sep <- Gen.oneOf("", "_")
          } yield s"$prefix$sep$c"
        }
      }

    def digits(min: Int, max: Int): Gen[String] =
      for {
        sz <- Gen.choose(min, max)
        ds <- Gen.listOfN(sz, Gen.choose('0', '9'))
        us <- withUnderscores(ds.mkString)
      } yield us

    val exponent =
      for {
        e <- Gen.oneOf("e", "E")
        sign <- Gen.oneOf("", "+", "-")
        ds <- digits(1, 5)
      } yield s"$e$sign$ds"

    val genFloatSyntax: Gen[String] =
      for {
        sign <- Gen.oneOf("", "+", "-")
        whole <- digits(1, 8)
        frac <- digits(1, 8)
        expReq <- exponent
        expOpt <- Gen.option(exponent)
        form <- Gen.oneOf(0, 1, 2, 3, 4)
      } yield {
        val body = form match {
          case 0 => s"$whole.$frac${expOpt.getOrElse("")}"
          case 1 => s"$whole$expReq"
          case 2 => s".$frac${expOpt.getOrElse("")}"
          case 3 => s"$whole.$expReq"
          case _ => s"$whole."
        }
        sign + body
      }

    val hardCases = List(
      "0.0",
      "-0.0",
      "+0.0",
      ".NaN",
      "∞",
      "-∞",
      "+∞",
      "1.",
      ".5",
      "1e309",
      "-1e309",
      "5e-324",
      "2.2250738585072014e-308",
      "1_234.5_6",
      ".0_0_0_1",
      "9_9_9e+3"
    )

    def expectedFloat(litStr: String): Lit.Float64 = {
      val clean = litStr.filter(_ != '_')
      val d =
        clean match {
          case ".NaN"     => java.lang.Double.NaN
          case "∞" | "+∞" => java.lang.Double.POSITIVE_INFINITY
          case "-∞"       => java.lang.Double.NEGATIVE_INFINITY
          case _          => java.lang.Double.parseDouble(clean)
        }
      Lit.Float64.fromDouble(d)
    }

    hardCases.foreach { litStr =>
      val expected = expectedFloat(litStr)
      parseTestAll(Lit.float64Parser, litStr, expected)
    }

    forAll(genFloatSyntax) { litStr =>
      val expected = expectedFloat(litStr)
      parseTestAll(Lit.float64Parser, litStr, expected)
    }
  }

  test("float parser does not consume dot-apply prefixes") {
    assert(Lit.float64Parser.parseAll("2.foo").isLeft)
    assert(Lit.float64Parser.parseAll("2.`foo`").isLeft)
    assert(Lit.float64Parser.parseAll("2.(3)").isLeft)
  }

  test("we can parse DefStatement") {
    val prop = forAll(
      Generators.defGen(Generators.optIndent(Generators.genDeclaration(0)))
    ) { defn =>
      parseTestAll[DefStatement[Pattern.Parsed, OptIndent[Declaration]]](
        DefStatement.parser(
          Pattern.bindParser,
          Parser.maybeSpace.with1 *> OptIndent.indy(Declaration.parser).run("")
        ),
        Document[DefStatement[Pattern.Parsed, OptIndent[Declaration]]]
          .document(defn)
          .render(80),
        defn
      )
    }

    val defWithComment = """def foo(a):
  # comment here
  a
foo"""
    parseTestAll(
      Declaration.parser(""),
      defWithComment,
      Declaration.DefFn(
        DefStatement(
          Identifier.Name("foo"),
          None,
          NonEmptyList.one(Pattern.Var(Identifier.Name("a")) :: Nil),
          None,
          (
            OptIndent.paddedIndented(
              1,
              2,
              Declaration.CommentNB(
                CommentStatement(
                  NonEmptyList.of(" comment here"),
                  Padding(0, mkVar("a"))
                )
              )
            ),
            Padding(0, mkVar("foo"))
          )
        )
      )
    )

    roundTrip(Declaration.parser(""), defWithComment)

    // Here is a pretty brutal randomly generated case
    roundTrip(
      Declaration.parser(""),
      """def uwr(dw: h6lmZhgg) -> forall lnNR. Z5syis -> Mhgm:
  -349743008

foo"""
    )

    prop
  }

  test("we can parse BindingStatement") {
    val dp = Declaration.parser("")
    parseTestAll(
      dp,
      """foo = 5

5""",
      Declaration.Binding(
        BindingStatement(
          Pattern.Var(Identifier.Name("foo")),
          Declaration.Literal(Lit.fromInt(5)),
          Padding(1, Declaration.Literal(Lit.fromInt(5)))
        )
      )
    )

    roundTrip(
      dp,
      """#
Pair(_, x) = z
x"""
    )
  }

  test("we can parse any Apply") {
    import Declaration._

    import ApplyKind.{Dot => ADot, Parens => AParens, Parens0 => AParens0}

    parseTestAll(
      parser(""),
      "x(f)",
      Apply(mkVar("x"), NonEmptyList.of(mkVar("f")), AParens)
    )

    parseTestAll(
      parser(""),
      "x()",
      Apply(mkVar("x"), NonEmptyList.of(TupleCons(Nil)), AParens0)
    )

    parseTestAll(
      parser(""),
      "x()()",
      Apply(
        Apply(mkVar("x"), NonEmptyList.of(TupleCons(Nil)), AParens0),
        NonEmptyList.of(TupleCons(Nil)),
        AParens0
      )
    )

    parseTestAll(
      parser(""),
      "f.x()",
      Apply(mkVar("x"), NonEmptyList.of(mkVar("f")), ADot)
    )

    parseTestAll(
      parser(""),
      "f(foo).x()",
      Apply(
        mkVar("x"),
        NonEmptyList.of(
          Apply(mkVar("f"), NonEmptyList.of(mkVar("foo")), AParens)
        ),
        ADot
      )
    )

    parseTestAll(
      parser(""),
      "f.foo(x)", // foo(f, x)
      Apply(mkVar("foo"), NonEmptyList.of(mkVar("f"), mkVar("x")), ADot)
    )

    parseTestAll(
      parser(""),
      "(x -> x)(f)",
      Apply(
        Parens(
          Lambda(NonEmptyList.of(Pattern.Var(Identifier.Name("x"))), mkVar("x"))
        ),
        NonEmptyList.of(mkVar("f")),
        AParens
      )
    )

    parseTestAll(
      parser(""),
      "((x -> x)(f))",
      Parens(
        Apply(
          Parens(
            Lambda(
              NonEmptyList.of(Pattern.Var(Identifier.Name("x"))),
              mkVar("x")
            )
          ),
          NonEmptyList.of(mkVar("f")),
          AParens
        )
      )
    )

    // bare lambda
    parseTestAll(
      parser(""),
      "((x -> x)(f))",
      Parens(
        Apply(
          Parens(
            Lambda(
              NonEmptyList.of(Pattern.Var(Identifier.Name("x"))),
              mkVar("x")
            )
          ),
          NonEmptyList.of(mkVar("f")),
          AParens
        )
      )
    )

    val expected = Apply(
      Parens(
        Parens(
          Lambda(NonEmptyList.of(Pattern.Var(Identifier.Name("x"))), mkVar("x"))
        )
      ),
      NonEmptyList.of(mkVar("f")),
      AParens
    )
    parseTestAll(parser(""), "((x -> x))(f)", expected)

    parseTestAll(parser(""), expected.toDoc.render(80), expected)

    assert(parser("").parseAll("Foo").isRight)
    parseTestAll(
      parser(""),
      "Foo()",
      Apply(
        Var(Identifier.Constructor("Foo")),
        NonEmptyList.of(TupleCons(Nil)),
        AParens0
      )
    )

  }

  test("bare style lambdas work") {
    roundTrip(Declaration.parser(""), "() -> 1")
    roundTrip(Declaration.parser(""), "(x, y) -> x.add(y)")
    roundTrip(Declaration.parser(""), "Foo(x, y) -> x.add(y)")
    roundTrip(Declaration.parser(""), "((x: Int, y: Int)) -> x.add(y)")
  }

  test("we can parse patterns") {
    roundTrip(Pattern.matchParser, "Foo([])")
    roundTrip(Pattern.matchParser, "Foo([], bar)")
    roundTrip(Pattern.matchParser, "Foo(...)")
    roundTrip(Pattern.matchParser, "Foo(a, ...)")
    roundTrip(Pattern.matchParser, "Foo { a: 12, b: 3, c }")
    roundTrip(Pattern.matchParser, "Foo { a: 12, b: 3, ... }")
    roundTrip(Pattern.bindParser, "Foo { first, ... }")
    roundTrip(Pattern.matchParser, "Foo{a: 12,b: 3,c}")
    roundTrip(Pattern.matchParser, "Foo{a: 12,b: 3,...}")
    roundTrip(Pattern.matchParser, "Foo{a}")
    roundTrip(Pattern.matchParser, "Foo { a }")
    roundTrip(Pattern.matchParser, "x")
    roundTrip(Pattern.matchParser, "_")
    roundTrip(Pattern.matchParser, "(a, b)")
    roundTrip(Pattern.matchParser, "(a, b) | _")
    roundTrip(Pattern.matchParser, "_ as foo")
    roundTrip(Pattern.matchParser, "Some(_) as foo | None")
    roundTrip(Pattern.matchParser, "Bar | Some(_) as foo | None")
    roundTrip(Pattern.matchParser, """"foo${bar}$.{codepoint}"""")
    roundTrip(Pattern.bindParser, "x: Int")

    implicit def docList[A: Document]: Document[NonEmptyList[A]] =
      Document.instance[NonEmptyList[A]] { nes =>
        Doc.intercalate(Doc.text(", "), nes.toList.map(Document[A].document(_)))
      }
    roundTrip(Pattern.bindParser.nonEmptyList, "x: Int")
    roundTrip(Pattern.bindParser.nonEmptyList, "x: Int, y, Foo(z: Int)")
  }

  test("Declaration.toPattern works for all Pattern-like declarations") {
    def law1(dec: Declaration.NonBinding) =
      Declaration.toPattern(dec) match {
        case None      => fail("expected to convert to pattern")
        case Some(pat) =>
          // if we convert to string this parses the same as a pattern:
          val decStr = dec.toDoc.render(80)
          val parsePat = unsafeParse(Pattern.bindParser, decStr)
          assertEquals(pat, parsePat)
      }
    val propLikePatterns = forAll(Generators.patternDecl(4))(law1(_))

    val regressions = {
      import Declaration._
      import Identifier.{Name, Operator, Constructor}
      // this operator application can be a pattern
      List(
        ApplyOp(Var(Name("q")), Operator("|"), Var(Name("npzma"))),
        ApplyOp(
          Parens(
            ApplyOp(
              Parens(Literal(Lit.Str("igyimc"))),
              Operator("|"),
              Var(Name("ncf5Eo9"))
            )
          ),
          Operator("|"),
          Var(Constructor("K"))
        )
      )
    }

    regressions.foreach(law1(_))

    def law2(dec: Declaration.NonBinding) = {
      val decStr = dec.toDoc.render(80)
      val parsePat = optionParse(Pattern.matchParser, decStr)
      (Declaration.toPattern(dec), parsePat) match {
        case (None, None)         => ()
        case (Some(p0), Some(p1)) => assertEquals(p0, p1)
        case (None, Some(_))      =>
          fail(s"toPattern failed, but parsed $decStr to: $parsePat")
        case (Some(p), None) =>
          fail(s"toPattern succeeded: $p but pattern parse failed")
      }
    }

    // for all Declarations, either it parses like a pattern or toPattern is None
    val propAllDecls = forAll(Generators.genNonBinding(5))(law2(_))
    regressions.foreach(law2(_))

    def testEqual(decl: String) = {
      val dec = unsafeParse(Declaration.parser(""), decl)
        .asInstanceOf[Declaration.NonBinding]
      val patt = unsafeParse(Pattern.matchParser, decl)
      Declaration.toPattern(dec) match {
        case Some(p2) => assertEquals(p2, patt)
        case None     => fail(s"could not convert $decl to pattern")
      }
    }

    testEqual("a")
    testEqual("Foo(a)")
    testEqual("[1, Foo, a]")
    testEqual("[*a, Foo([]), bar]")
    Prop.all(propLikePatterns, propAllDecls)
  }

  test("we can parse bind") {
    import Declaration._

    parseTestAll(
      parser(""),
      """x = 4
x""",
      Binding(
        BindingStatement(
          Pattern.Var(Identifier.Name("x")),
          Literal(Lit.fromInt(4)),
          Padding(0, mkVar("x"))
        )
      )
    )

    parseTestAll(
      parser(""),
      """x = foo(4)

x""",
      Binding(
        BindingStatement(
          Pattern.Var(Identifier.Name("x")),
          Apply(
            mkVar("foo"),
            NonEmptyList.of(Literal(Lit.fromInt(4))),
            ApplyKind.Parens
          ),
          Padding(1, mkVar("x"))
        )
      )
    )

    parseTestAll(
      parser(""),
      """x = foo(4)
# x is really great
x""",
      Binding(
        BindingStatement(
          Pattern.Var(Identifier.Name("x")),
          Apply(
            mkVar("foo"),
            NonEmptyList.of(Literal(Lit.fromInt(4))),
            ApplyKind.Parens
          ),
          Padding(
            0,
            CommentNB(
              CommentStatement(
                NonEmptyList.of(" x is really great"),
                Padding(0, mkVar("x"))
              )
            )
          )
        )
      )
    )

    // allow indentation after =
    roundTrip(
      parser(""),
      """x =
        |  foo
        |x""".stripMargin
    )
  }

  test("we can parse if") {
    import Declaration._

    val liftVar = Parser.Indy.lift(varP: P[Declaration])
    val liftVar0 = Parser.Indy.lift(varP: P[NonBinding])
    val parser0 = ifElseP(liftVar0, liftVar)("")

    roundTrip[Declaration](
      parser0,
      """if w:
      x
else:
      y"""
    )

    roundTrip[Declaration](
      parser0,
      """if w:
        |     x
        |else:
        |     y""".stripMargin
    )

    roundTrip(
      parser(""),
      """if eq_Int(x, 3):
      x
else:
      y"""
    )

    expectFail(
      parser0,
      """if x:
      x
else
      y""",
      18
    )

    expectFail(
      parser0,
      """if x: x
else y""",
      13
    )

    expectFail(
      parser(""),
      """if x:
      x
else
      y""",
      18
    )

    expectFail(
      parser(""),
      """if x: x
else y""",
      13
    )

    expectFail(
      parser(""),
      """if f: 0
else 1""",
      13
    )

    roundTrip(
      parser(""),
      """if eq_Int(x, 3):
      x
elif foo:
   z
else:
      y"""
    )

    roundTrip[Declaration](
      parser0,
      """if w: x
else: y"""
    )
    roundTrip(
      parser(""),
      """if eq_Int(x, 3): x
else: y"""
    )

    roundTrip(
      parser(""),
      """if eq_Int(x, 3): x
elif foo:
      z
else: y"""
    )
  }

  test("we can parse a match") {
    val liftVar = Parser.Indy.lift(Declaration.varP: P[Declaration])
    val liftVar0 = Parser.Indy.lift(Declaration.varP: P[Declaration.NonBinding])
    roundTrip[Declaration](
      Declaration.matchP(liftVar0, liftVar)(""),
      """match x:
  case y:
    z
  case w:
    r"""
    )
    roundTrip(
      Declaration.parser(""),
      """match 1:
  case Foo(a, b):
    a.plus(b)
  case Bar:
    42"""
    )
    roundTrip(
      Declaration.parser(""),
      """match 1:
  case (a, b):
    a.plus(b)
  case ():
    42"""
    )

    roundTrip(
      Declaration.parser(""),
      """match 1:
  case (a, (b, c)):
    a.plus(b).plus(e)
  case (1,):
    42"""
    )

    roundTrip(
      Declaration.parser(""),
      """match 1:
  case Foo(a, b):
    a.plus(b)
  case Bar:
    match x:
      case True:
        100
      case False:
        99"""
    )

    roundTrip(
      Declaration.parser(""),
      """foo(1, match 2:
  case Foo:

    foo
  case Bar:

    # this is the bar case
    bar, 100)"""
    )

    roundTrip(
      Declaration.parser(""),
      """if (match 2:
  case Foo:

    foo
  case Bar:

    # this is the bar case
    bar):
  1
else:
  2"""
    )

    roundTrip(
      Declaration.parser(""),
      """if True:
  match 1:
    case Foo(f):
      1
else:
  100"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case Bar(_, _):
    10"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case Bar(_, _):
      if True: 0
      else: 10"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case Bar(_, _):
      if True: 0
      else: 10"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case Bar(v) if v matches 0:
    1
  case _:
    2"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case []: 0
  case [x]: 1
  case _: 2"""
    )

    roundTrip(
      Declaration.parser(""),
      """Foo(x) = bar
x"""
    )

    roundTrip(
      Declaration.parser(""),
      """Foo { x } = bar
x"""
    )

    roundTrip(
      Declaration.parser(""),
      """Foo { x } = Foo{x:1}
x"""
    )

    roundTrip(
      Declaration.parser(""),
      """Foo { x, ... } = Foo{x:1}
x"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case Some(_) | None: 1"""
    )

    roundTrip(
      Declaration.parser(""),
      """match x:
  case Some(_) | None: 1
  case y: y
  case [x | y, _]: z"""
    )

    roundTrip(
      Declaration.parser(""),
      """match opt:
  case Some(v) if v matches 0:
    0
  case Some(v):
    v
  case None:
    1"""
    )

    roundTrip(
      Declaration.parser(""),
      "xs matches [*_, x, *_] if pred(x)"
    )

    roundTrip(
      Declaration.parser(""),
      "xs matches [1, 2] if ready"
    )

    roundTrip(
      Declaration.parser(""),
      "xs matches [*_, x, *_] if pred(x) else other"
    )

    unsafeParse(
      Declaration.parser(""),
      "xs matches [*_, x, *_] if pred(x) else other"
    ) match {
      case parsed @ Declaration.Ternary(
            Declaration.Var(Identifier.Constructor("True")),
            Declaration.Matches(
              Declaration.Var(Identifier.Name("xs")),
              _,
              Some(guard)
            ),
            Declaration.Var(Identifier.Name("other"))
          ) =>
        assertEquals(
          parsed.freeVars,
          SortedSet[Identifier.Bindable](
            Identifier.Name("other"),
            Identifier.Name("pred"),
            Identifier.Name("xs")
          )
        )
        assert(guard.freeVars(Identifier.Name("x")))
        assert(guard.allNames(Identifier.Name("x")))
      case other =>
        fail(s"expected guarded matches ternary, found: $other")
    }

    roundTrip(
      Declaration.parser(""),
      """if foo matches Some(a):
        |  fn(a)
        |elif bar matches Some(b):
        |  gn(b)
        |else:
        |  h""".stripMargin
    )

    unsafeParse(
      Declaration.parser(""),
      """if foo matches Some(a):
        |  fn(a)
        |elif bar matches Some(b):
        |  gn(b)
        |else:
        |  h""".stripMargin
    ) match {
      case parsed @ Declaration.IfElse(ifCases, _) =>
        assertEquals(ifCases.length, 2)
        assertEquals(
          parsed.freeVars,
          SortedSet[Identifier.Bindable](
            Identifier.Name("foo"),
            Identifier.Name("fn"),
            Identifier.Name("bar"),
            Identifier.Name("gn"),
            Identifier.Name("h")
          )
        )
        assert(parsed.allNames(Identifier.Name("a")))
        assert(parsed.allNames(Identifier.Name("b")))
      case other =>
        fail(s"expected conditional matches if/elif, found: $other")
    }

    roundTrip(
      Declaration.parser(""),
      "f(a) if foo matches Some(a) else g"
    )

    roundTrip(
      Declaration.parser(""),
      "f(a) if (foo matches Some(a)) else g"
    )

    unsafeParse(
      Declaration.parser(""),
      "f(a) if (foo matches Some(a)) else g"
    ) match {
      case parsed @ Declaration.Ternary(
            _,
            Declaration.Parens(Declaration.Matches(_, _, None)),
            Declaration.Var(Identifier.Name("g"))
          ) =>
        assertEquals(
          parsed.freeVars,
          SortedSet[Identifier.Bindable](
            Identifier.Name("f"),
            Identifier.Name("foo"),
            Identifier.Name("g")
          )
        )
        assert(parsed.allNames(Identifier.Name("a")))
      case other =>
        fail(
          s"expected parenthesized conditional matches ternary, found: $other"
        )
    }

    roundTrip(
      Declaration.parser(""),
      "x matches p if (gx matches gp if gg) else y"
    )

    roundTrip(
      Declaration.parser(""),
      "x matches p if (gx matches gp if gg else y)"
    )

    unsafeParse(
      Declaration.parser(""),
      "x matches p if (gx matches gp if gg) else y"
    ) match {
      case Declaration.Ternary(
            Declaration.Var(Identifier.Constructor("True")),
            Declaration.Matches(
              Declaration.Var(Identifier.Name("x")),
              _,
              Some(Declaration.Parens(Declaration.Matches(_, _, Some(_))))
            ),
            Declaration.Var(Identifier.Name("y"))
          ) =>
        ()
      case other =>
        fail(s"expected parenthesized outer ternary grouping, found: $other")
    }

    unsafeParse(
      Declaration.parser(""),
      "x matches p if (gx matches gp if gg else y)"
    ) match {
      case Declaration.Matches(
            Declaration.Var(Identifier.Name("x")),
            _,
            Some(
              Declaration.Ternary(
                Declaration.Var(Identifier.Constructor("True")),
                Declaration.Matches(_, _, Some(_)),
                Declaration.Var(Identifier.Name("y"))
              )
            )
          ) =>
        ()
      case other =>
        fail(s"expected parenthesized inner ternary grouping, found: $other")
    }

    val matchesNoSpaceBeforeIf = "xs matches [*_, x, *_]if pred(x)"
    assert(
      Declaration.parser("").parseAll(matchesNoSpaceBeforeIf).isLeft,
      "`matches` guards require at least one space before `if`"
    )

    val missingMatchesGuardExpr = "xs matches [*_, x, *_] if"
    Declaration.parser("").parse(missingMatchesGuardExpr) match {
      case Left(err) =>
        val guardIf = missingMatchesGuardExpr.indexOf("if")
        assert(err.failedAtOffset >= guardIf)
      case Right((rest, parsed)) =>
        fail(s"expected parse failure, got rest=$rest parsed=$parsed")
    }

    val noSpaceBeforeIf =
      """match x:
  case Foo(a)if a matches 0:
    a
  case _:
    0"""
    assert(
      Declaration.parser("").parseAll(noSpaceBeforeIf).isLeft,
      "pattern guards require at least one space before `if`"
    )

    val badGuardAfterIf =
      """match x:
  case y if:
    y
  case _:
    0"""
    assert(
      Declaration.parser("").parseAll(badGuardAfterIf).isLeft,
      "after parsing `if` we should be committed to parsing a guard expression"
    )

    roundTrip(
      Declaration.parser(""),
      """Foo(x) | Bar(x) = bar
x"""
    )

    roundTrip(
      Declaration.parser(""),
      """(x: Int) = bar
x"""
    )
    roundTrip(
      Declaration.parser(""),
      """x: Int = bar
x"""
    )

    roundTrip(
      Declaration.parser(""),
      """loop x:
  case []: 0
  case [_, *tail]: len(tail)"""
    )

    roundTrip(
      Declaration.parser(""),
      """loop (a, b):
  case (_, _): a"""
    )
  }

  test("loop stays a normal identifier outside recursion headers") {
    roundTrip(
      Statement.parser,
      """#
def loop(x): x

main = loop(12)
"""
    )

    roundTrip(
      Declaration.parser(""),
      """loop = x -> fn(x)
loop(12)"""
    )
  }

  test(
    "indented conditional branches retain their spelling in each match form"
  ) {
    val p = Declaration.parser("").map(_.replaceRegions(emptyRegion))
    List("match", "recur", "loop").foreach { kind =>
      roundTripExact(
        p,
        s"""$kind x:
           |  if x matches Some(value): value
           |  case _: 1
           |  if check(x):
           |    2
           |  case _ if other(x): 3
           |  else: 4""".stripMargin
      )
      roundTripExact(
        p,
        s"""$kind x:
                           |  else: 0""".stripMargin
      )
    }
  }

  test(
    "conditional branches accept the same intervening comments as case branches"
  ) {
    val p = Declaration.parser("")
    roundTrip(
      p,
      """loop x:
        |  # first test
        |  if test(x): 0
        |  # pattern branch
        |  case Some(v): v
        |  # fallback
        |  else: 1""".stripMargin
    )
  }

  test("inline match branches leave surrounding conditionals in scope") {
    val p = Declaration.parser("")
    roundTripExact(
      p,
      """if cond: match x: case _: x
        |else: 0""".stripMargin
    )
    roundTripExact(
      p,
      """value = match x: case _: x
        |if cond: value
        |else: 0""".stripMargin
    )
  }

  test("match fallbacks belong to their branch indentation") {
    val p = Declaration.parser("")
    roundTripExact(
      p,
      """if cond: match x:
        |  case 1:
        |    match y:
        |      case 2: x
        |      else: 1
        |  else: 2
        |else:
        |  match x:
        |    case 0: 3
        |    else: 4""".stripMargin
    )

    // An extra-indented outer else still works when it is outside the
    // inner match's branch list.
    roundTrip(
      p,
      """if cond: match x:
        |    case _: x
        |  else: 0""".stripMargin
    )

    val missingOuterElse =
      """if cond: match x:
        |  case _: x
        |  else: 0""".stripMargin
    assert(p.parseAll(missingOuterElse).isLeft)
  }

  test("match shorthand requires indentation and else ends the branch list") {
    val p = Declaration.parser("")
    List(
      "match x: if x: 1",
      "match x: else: 0",
      "match x:\n  if x: 1\n  elif y: 2\n  else: 0",
      "match x:\n  else: 0\n  case _: 1",
      "match x:\n  if x: 1\n  else: 0\n  if y: 2",
      "match x:\n  if x: 1\n  else: 0\n  else: 2"
    ).foreach { source =>
      assert(p.parseAll(source).isLeft, source)
    }
  }

  test("match branch guards require space before if and commit after if") {
    val noSpaceBeforeIf =
      """match x:
  case Bar(v)if v matches 0:
    1
  case _:
    2"""

    assert(Declaration.parser("").parse(noSpaceBeforeIf).isLeft)

    val missingGuardExpr =
      """match x:
  case Bar(v) if:
    1
  case _:
    2"""

    Declaration.parser("").parse(missingGuardExpr) match {
      case Left(err) =>
        val guardIf = missingGuardExpr.indexOf("if")
        val guardColon = missingGuardExpr.indexOf("if:") + 2
        assert(err.failedAtOffset >= guardIf)
        assert(err.failedAtOffset <= guardColon)
      case Right((rest, parsed)) =>
        fail(s"expected parse failure, got rest=$rest parsed=$parsed")
    }
  }

  test(
    "match branch guard conditional matches classify only at the whole guard"
  ) {
    val conditionalForms =
      List(
        """match foo:
          |  case (x, y) if as_even(x) matches Some(even_x):
          |    even_x
          |  case _:
          |    0""".stripMargin,
        """match foo:
          |  case (x, y) if (as_even(x) matches Some(even_x)):
          |    even_x
          |  case _:
          |    0""".stripMargin,
        """match foo:
          |  case (x, y) if ((as_even(x) matches Some(even_x)) : Bool):
          |    even_x
          |  case _:
          |    0""".stripMargin
      )

    conditionalForms.foreach { src =>
      roundTrip(Declaration.parser(""), src)
      val decl = unsafeParse(Declaration.parser(""), src)
      val branch = decl match {
        case Declaration.Match(_, _, cases) => cases.get.head
        case other => fail(s"expected match declaration, got: $other")
      }
      assert(
        branch.guard.flatMap(Declaration.ConditionalMatch.unapply(_)).nonEmpty,
        s"expected conditional guard classification for:\n$src"
      )
    }

    val nested =
      unsafeParse(
        Declaration.parser(""),
        """match foo:
          |  case x if not(x matches Some(even_x)):
          |    x
          |  case _:
          |    0""".stripMargin
      )
    val nestedBranch = nested match {
      case Declaration.Match(_, _, cases) => cases.get.head
      case other => fail(s"expected match declaration, got: $other")
    }
    assertEquals(
      nestedBranch.guard.flatMap(Declaration.ConditionalMatch.unapply(_)),
      None
    )
  }

  test("we allow extra indentation on elif and else for better alignment") {

    roundTrip(
      Declaration.parser(""),
      """z = if w:
        |      x
        |    else:
        |      y
        |z""".stripMargin
    )

    roundTrip(
      Declaration.parser(""),
      """z = if w: x
        |    elif y: z
        |    else: quux
        |z""".stripMargin
    )
  }

  test("we can parse declaration lists") {

    val ll = ListLang.parser(
      Declaration.parser(""),
      Declaration.nonBindingParserNoTern(""),
      Pattern.matchParser
    )

    roundTrip(Declaration.parser(""), "[]")
    roundTrip(Declaration.parser(""), "[1]")
    roundTrip(Declaration.parser(""), "[1, 2, 3]")
    roundTrip(Declaration.parser(""), "[1, *x, 3]")
    roundTrip(Declaration.parser(""), "[Foo(a, b), *acc]")
    roundTrip(ll, "[foo(a, b)]")
    roundTrip(ll, "[x for y in z]")
    roundTrip(ll, "[x for (y, z) in w]")
    roundTrip(ll, "[x for (y, z) in w if w1]")
    roundTrip(ll, "[*x for y in z]")
    roundTrip(ll, "[*x for (y, z) in w]")
    roundTrip(ll, "[*x for (y, z) in w if w1]")
    roundTrip(ll, "[x for x in range(4) if x.eq_Int(2)]")
    roundTrip(ListLang.SpliceOrItem.parser(Declaration.parser("")), "a")
    roundTrip(ListLang.SpliceOrItem.parser(Declaration.parser("")), "foo(a, b)")
    roundTrip(
      ListLang.SpliceOrItem.parser(Declaration.parser("")),
      "*foo(a, b)"
    )
    roundTrip(Declaration.parser(""), "[x for y in [1, 2]]")
    roundTrip(Declaration.parser(""), "[x for y in [1, 2] if foo]")
  }

  test("we can parse any Declaration") {
    val prop = forAll(Generators.genDeclaration(5))(
      law(Declaration.parser("").map(_.replaceRegions(emptyRegion)))
    )

    def decl(s: String) = roundTrip(Declaration.parser(""), s)

    decl("x: Bar")
    decl("x :Bar")
    decl("x : Bar")
    decl("(x: Bar)")
    decl("(x :Bar)")
    decl("(x : Bar)")
    decl("y if y < z else q")
    decl("[x for x in xs if x < y ]")
    decl("[x for x in (xs if x < y else xy) ]")
    decl("y = [x for x in xs if x < y ]\ny")

    decl("x.f(y).g(z)")
    decl("""|x.f(y) \
            | .g(z)""".stripMargin)
    decl("""|x.f(y) \
            | .g(z) \
            | .h(w)""".stripMargin)
    decl("""|x \
            | .g(z) \
            | .h(w)""".stripMargin)
    decl("""|(y = 1
            |_ = y
            |2)""".stripMargin)

    decl("""|(y = 1
            |# just ignore y
            |_ = y
            |2)""".stripMargin)

    decl("""|[1,
            |  (# comment in a list
            |2)]""".stripMargin)

    decl("""|[1,
            |  # comment in a list
            | 2]""".stripMargin)

    decl("""|[1,
            |  # comment in a list
            |    # 1.5
            |  2]""".stripMargin)
    prop
  }

  test("composed ternaries require parentheses") {
    assert(Declaration.parser("").parse("x if y else z if w else v").isLeft)
    assert(Declaration.parser("").parse("x if y if z else v else w").isLeft)

    roundTripExact(Declaration.parser(""), "x if y else (z if w else v)")
    roundTripExact(Declaration.parser(""), "(x if y else z) if w else v")
    roundTripExact(Declaration.parser(""), "x if (y if z else v) else w")
  }

  test("we can parse any Statement") {
    val prop = forAll(Generators.genStatements(4, 10))(
      law(Statement.parser.map(_.map(_.replaceRegions(emptyRegion))))
    )

    roundTrip(
      Statement.parser,
      """#
def foo(x): x"""
    )

    roundTrip(
      Statement.parser,
      """#
def foo(x):
  x"""
    )

    roundTrip(
      Statement.parser,
      """#
def usage():
  "usage"

main = usage()
"""
    )

    roundTrip(
      Statement.parser,
      """#
def outer(x):
  def usage():
    x
  usage()

main = outer(1)
"""
    )

    roundTrip(
      Statement.parser,
      """#
operator + = plus

x = 1+2
"""
    )

    roundTrip(
      Statement.parser,
      """# header
y = if eq_Int(x, 2):
  True
else:
  False

def foo(x: Integer, y: String) -> String:
  toString(x).append_str(y)

# here is a lambda
fn = (x, y) -> x.plus(y)

x = ( foo )

"""
    )

    roundTrip(
      Statement.parser,
      """# header
def foo(x: forall f. f[a] -> f[b], y: a) -> b:
  x(y)

# here is a lambda
fn = (x, y) -> x.plus(y)

x = ( foo )

"""
    )

    // we can add spaces at the end of the file
    roundTrip(
      Statement.parser,
      """# header
def foo(x: forall f. f[a] -> f[b], y: a) -> b:
  x(y)

# here is a lambda
fn = (x, y) -> x.plus(y)

x = ( foo )
      """
    )

    roundTrip(
      Statement.parser,
      """#

x = Pair([], b)
"""
    )

    roundTrip(
      Statement.parser,
      """#

Pair(x, _) = Pair([], b)
"""
    )

    roundTrip(
      Statement.parser,
      """# MONADS!!!!
struct Monad(pure: forall a. a -> f[a], flatMap: forall a, b. f[a] -> (a -> f[b]) -> f[b])
"""
    )

    // we can put new-lines in structs
    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """# MONADS!!!!
struct Monad(
  pure: forall a. a -> f[a],
  flatMap: forall a, b. f[a] -> (a -> f[b]) -> f[b])
"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """#
struct Defaults(
  a: Int,
  b: Int = 1,
  c = 2)
"""
    )

    // we can put type params in
    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """# MONADS!!!!
struct Monad[f](
  pure: forall a. a -> f[a],
  flatMap: forall a, b. f[a] -> (a -> f[b]) -> f[b])
"""
    )

    roundTrip(Statement.parser, "type Foo = Bar[Int]")
    roundTrip(Statement.parser, "type Baz[a] = List[a]")
    roundTrip(Statement.parser, "type Baz[a: +*] = List[a]")
    assert(Statement.parser.parseAll("type Foo =").isLeft)

    // we can put new-lines in defs
    roundTrip(
      Statement.parser,
      """#
def foo(
  x,
  y: Int): x.add(y)
"""
    )

    roundTrip(Statement.parser, """enum Option: None, Some(a)""")

    roundTrip(Statement.parser, """enum Option[a]: None, Some(a: a)""")

    roundTrip(
      Statement.parser,
      """enum Option:
  None
  Some(a)"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """enum E:
  A(a: Int = 1)
  B(b = 2)"""
    )

    roundTrip(
      Statement.parser,
      """enum Option[a]:
  None
  Some(a: a)"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """enum Option:
  None, Some(a)"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """enum Foo:
  A(x: Int),
  B(y: Int),"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """enum Foo:
  A(x: Int),
  B(y: Int), # trailing"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """enum Foo:
  A(x: Int),
  B(y: Int) # trailing"""
    )

    roundTrip(
      Statement.parser.map(_.map(_.replaceRegions(emptyRegion))),
      """enum Bool:
  False, True

"""
    )

    roundTripExact(
      Statement.parser,
      """def run(z):
  Err(y) | Good(y) = z
  y
"""
    )
    prop
  }

  def dropTrailingPadding(s: List[Statement]): List[Statement] =
    s.reverse.dropWhile {
      case Statement.PaddingStatement(_) => true
      case _                             => false
    }.reverse

  test("Any statement may append trailing whitespace and continue to parse") {
    forAll(Generators.genStatement(5), Generators.whiteSpace) { (s, ws) =>
      val str = Document[Statement].document(s).render(80) + ws
      roundTrip(Statement.parser.map(dropTrailingPadding(_)), str)
    }
  }

  test(
    "Any statement ending in a newline may have it removed and continue to parse"
  ) {
    forAll(Generators.genStatement(5)) { s =>
      val str = Document[Statement].document(s).render(80)

      roundTrip(
        Statement.parser.map(dropTrailingPadding(_)),
        str.reverse.dropWhile(_ == '\n').reverse
      )
    }
  }

  test(
    "Any declaration may append any whitespace and optionally a comma and parse"
  ) {
    forAll(
      Generators.genDeclaration(4),
      Gen.listOf(Gen.oneOf(' ', '\t')).map(_.mkString),
      Gen.oneOf(true, false)
    ) { case (s, ws, comma) =>
      val str =
        Document[Declaration].document(s).render(80) + ws + (if (comma) ","
                                                             else "")
      roundTrip(Declaration.parser(""), str, lax = true)
    }
  }

  test("external type spellings round trip to the same canonical statement") {
    forAll(Generators.genExternalStruct) { stmt =>
      val canonical = Document[Statement].document(stmt).render(80)
      assert(canonical.startsWith("external type "))
      val legacy = "external struct " + canonical.stripPrefix("external type ")
      val parser = Statement.parser1.map(_.replaceRegions(emptyRegion))
      val preferred = unsafeParse(parser, canonical)
      val compatible = unsafeParse(parser, legacy)

      assertEquals(preferred, stmt.replaceRegions(emptyRegion))
      assertEquals(compatible, preferred)
      assertEquals(
        Document[Statement].document(preferred).render(80),
        canonical
      )
      assertEquals(
        Document[Statement].document(compatible).render(80),
        canonical
      )
    }
  }

  test("parse opaque external types with parameters and kinds") {
    val name = Identifier.Constructor("Foo")
    val parser = Statement.parser1.map(_.replaceRegions(emptyRegion))
    val parameterless = Statement.ExternalStruct(name, Nil)(emptyRegion)
    parseTestAll(parser, "external type Foo", parameterless)
    parseTestAll(parser, "external struct Foo", parameterless)
    assertEquals(parameterless.constructors, Nil)

    val a = TypeRef.TypeVar("a")
    parseTestAll(
      parser,
      "external type Foo[a]",
      Statement.ExternalStruct(name, List((a, None)))(emptyRegion)
    )
    parseTestAll(
      parser,
      "external type Foo[a: *, b: +*, c: -*, d: 👻*, f: +* -> *]",
      Statement.ExternalStruct(
        name,
        List(
          (a, Some(Kind.Type.in)),
          (TypeRef.TypeVar("b"), Some(Kind.Type.co)),
          (TypeRef.TypeVar("c"), Some(Kind.Type.contra)),
          (TypeRef.TypeVar("d"), Some(Kind.Type.phantom)),
          (TypeRef.TypeVar("f"), Some(Kind(Kind.Type.co).in))
        )
      )(emptyRegion)
    )
  }

  test(
    "external type leaves values named type and transparent aliases distinct"
  ) {
    val parser = Statement.parser1.map(_.replaceRegions(emptyRegion))
    val value = Statement.ExternalDef(
      Identifier.Name("type"),
      None,
      Nil,
      TypeRef.TypeName(TypeName(Identifier.Constructor("Foo")))
    )(emptyRegion)
    parseTestAll(parser, "external type: Foo", value)
    parseTestAll(parser, "external type : Foo", value)
    parseTestAll(parser, "external type\t: Foo", value)
    parseTestAll(
      parser,
      "type Foo = Bar",
      Statement.TypeAlias(
        Identifier.Constructor("Foo"),
        None,
        TypeRef.TypeName(TypeName(Identifier.Constructor("Bar")))
      )(emptyRegion)
    )
  }

  test("malformed external type declarations fail at the declaration") {
    List(
      ("external type", 13),
      ("external type foo", 13),
      ("external type Foo[", 18),
      ("external type Foo[a: ]", 21),
      ("external type Foo = Bar", 18),
      ("external type Foo(value: Bar)", 17)
    ).foreach { case (source, offset) =>
      expectFail(Statement.parser1, source, offset)
    }
  }

  test("parse external defs") {
    roundTrip(
      Statement.parser,
      """# header
external foo: String
"""
    )
    roundTrip(
      Statement.parser,
      """# header
external def foo(i: Integer) -> String
"""
    )
    roundTrip(
      Statement.parser,
      """# header
external def foo(i: Integer, b: a) -> String

external def foo2(i: Integer, b: a) -> String
"""
    )
    roundTrip(
      Statement.parser,
      """# header
external def foo[a](i: Integer, b: a) -> String
external def foo_co[a: +* -> *](i: Integer, b: a) -> String
"""
    )

  }

  test("we can parse any package") {
    roundTrip(
      Package.parser,
      """
# we can comment the package
package Foo/Bar
# comments are allowed
from Baz import Bippy
# even here
export foo # or here

foo = 1
"""
    )

    val pp = Package.parser.map { pack =>
      pack.copy(program = pack.program.map(_.replaceRegions(emptyRegion)))
    }
    roundTripExact(
      Package.parser,
      """package Foo

enum Res[a, b]: Err(a: a), Good(a: a, b: b)

x = Err('good')

def run(z):
  Err(y) | Good(y, _) = z
  y

main = run(x)
"""
    )

    forAll(Generators.packageGen(4))(law(pp))
  }

  test("we can parse exposes declarations") {
    val inline = Parser.unsafeParse(
      Package.parser,
      """package Foo
        |export main
        |exposes Dep/One, Dep/Two
        |
        |main = 1
        |""".stripMargin
    )
    assertEquals(
      inline.exposes,
      List(
        List(
          PackageName.parts("Dep", "One"),
          PackageName.parts("Dep", "Two")
        )
      )
    )

    val multiline = Parser.unsafeParse(
      Package.parser,
      """package Foo
        |export main
        |exposes (
        |  Dep/One,
        |  Dep/Two,
        |)
        |
        |main = 1
        |""".stripMargin
    )
    assertEquals(
      multiline.exposes,
      List(
        List(
          PackageName.parts("Dep", "One"),
          PackageName.parts("Dep", "Two")
        )
      )
    )

    val empty = Parser.unsafeParse(
      Package.parser,
      """package Foo
        |export main
        |exposes ()
        |
        |main = 1
        |""".stripMargin
    )
    assertEquals(empty.exposes, List(List.empty[PackageName]))
  }

  test("parse errors point near where they occur") {
    expectFail(
      Statement.parser,
      """x = 1
z = 3
z = 4
y = {'x': 'x' : 'y'}
""",
      32
    )

    expectFail(
      Statement.parser,
      """x = 1
z = (
  x = 1
  x x)
""",
      24
    )

    expectFail(
      Statement.parser,
      """x = 1
z = (
  x = 1
  y = [1, 2, 3]
  x x)
""",
      40
    )

    expectFail(
      Statement.parser,
      """z = (
  if f: 0
  else 1)
""",
      23
    )

    expectFail(
      Package.parser,
      """package Foo
from Baz import a, , b

x = 1
""",
      31
    )

    expectFail(
      Package.parser,
      """package Foo
export x, , y

x = 1
""",
      22
    )

    expectFail(
      Package.parser,
      """package Foo
export x, ,

x = 1
""",
      22
    )
    expectFail(
      Package.parser,
      """package Foo

x = Foo(bar if bar)
""",
      31
    )

    expectFail(
      Package.parser,
      """package Foo

z = [x for x in xs if x < y else ]
""",
      41
    )
  }

  test("using parens to make blocks") {
    roundTrip(
      Package.parser,
      """package Foo

x = (
  y = 3
  y
)
""",
      lax = true
    )

    roundTrip(
      Package.parser,
      """package Foo

x = (
  # some pattern matching
  Foo(y, _) = foo
  y
)
""",
      lax = true
    )

    roundTrip(
      Package.parser,
      """package Foo

x = (
  # an if/else block
  if True: 1
  else: 0
)
""",
      lax = true
    )

    roundTrip(
      Package.parser,
      """package Foo

x = (
  def foo(x): x
  (
    foo(1)
  )
)
""",
      lax = true
    )

    roundTrip(
      Package.parser,
      """package Foo

x = (
  # here is foo
  def foo(x): x
  (
    # comment is okay
    foo(1)
  )
)
""",
      lax = true
    )

    roundTrip(
      Package.parser,
      """package Foo

x = ( y = 3
y
)
""",
      lax = true
    )
  }

  test("lambdas can have new lines") {

    roundTrip(
      Package.parser,
      """package Foo

x = z ->
  z
""",
      lax = true
    )

    roundTrip(
      Package.parser,
      """package Foo

x = z ->
  # we can comment here
  z
""",
      lax = true
    )
  }

  test("commenting out line patterns (issue 1635)") {
    def parses(src: String): Boolean =
      Package.parser.parseAll(src).isRight

    val cases = List(
      (
        "commented first list item",
        """package Probe
          |
          |x = [
          |  #1,
          |  2
          |]
          |""".stripMargin
      ),
      (
        "commented middle list item",
        """package Probe
          |
          |x = [
          |  1,
          |  #2,
          |  3
          |]
          |""".stripMargin
      ),
      (
        "commented binding in paren block",
        """package Probe
          |
          |x = (
          |  a = 1
          |  #b = 2
          |  a
          |)
          |""".stripMargin
      ),
      (
        "commented line in if branch",
        """package Probe
          |
          |x = if True:
          |  #1
          |  2
          |else:
          |  3
          |""".stripMargin
      ),
      (
        "issue 1635 shape: last list item commented out",
        """package Probe
          |
          |tests = TestSuite("Repro tests", [
          |  Assertion(True, "always"),
          |  #Assertion(False, "commented out"),
          |])
          |""".stripMargin
      ),
      (
        "only list item commented out",
        """package Probe
          |
          |x = [
          |  #1
          |]
          |""".stripMargin
      ),
      (
        "last tuple item commented out",
        """package Probe
          |
          |x = (
          |  1,
          |  #2,
          |)
          |""".stripMargin
      ),
      (
        "last call arg commented out",
        """package Probe
          |
          |def f(a): a
          |
          |x = f(
          |  1,
          |  #2,
          |)
          |""".stripMargin
      ),
      (
        "last dict pair commented out",
        """package Probe
          |
          |x = {
          |  "a": 1,
          |  #"b": 2,
          |}
          |""".stripMargin
      ),
      (
        "match case line commented out",
        """package Probe
          |
          |def f(x):
          |  match x:
          |    #case 1:
          |    #  1
          |    case _:
          |      2
          |
          |x = f(1)
          |""".stripMargin
      ),
      (
        "commented enum variant line",
        """package Probe
          |
          |enum X:
          |  A
          |  #B
          |  C
          |""".stripMargin
      ),
      (
        "commented elif line",
        """package Probe
          |
          |x = if False:
          |  1
          |#elif True:
          |#  2
          |else:
          |  3
          |""".stripMargin
      )
    )

    cases.foreach { case (name, src) =>
      assert(parses(src), s"expected to parse: $name")
    }
  }

  test("Parser.integerWithBase works") {
    case class Args(bi: BigInteger, asString: String, base: Int)
    def intersperse(str: String): Gen[String] =
      if (str.length <= 1) Gen.const(str)
      else {
        // 2 or longer:
        for {
          middle <- Gen.oneOf("", "_")
          tail <- intersperse(str.tail)
        } yield s"${str.head}$middle$tail"
      }
    val gen = for {
      (base, prefix0) <- Gen.oneOf((2, "0B"), (8, "0O"), (10, ""), (16, "0X"))
      prefix <- Gen.oneOf(prefix0, prefix0.toLowerCase)
      bi <- Gen.long.map(BigInteger.valueOf(_))
      biStr = bi.toString(base)
      withPrefix <-
        if (biStr(0) == '-') {
          intersperse(biStr.tail).map { t =>
            s"-$prefix$t"
          }
        } else intersperse(biStr).map(prefix + _)
    } yield Args(bi, withPrefix, base)

    forAll(gen) { case Args(bi, inBase, base) =>
      Parser.integerWithBase.parseAll(inBase) match {
        case Right((biP, b)) =>
          assertEquals(biP, bi)
          assertEquals(b, base)
        case Left(err) => fail(err.toString)
      }
    }
  }
}
