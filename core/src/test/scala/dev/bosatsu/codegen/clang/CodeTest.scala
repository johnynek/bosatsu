package dev.bosatsu.codegen.clang

import cats.data.NonEmptyList
import dev.bosatsu.StringUtil
import java.nio.charset.StandardCharsets
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.collection.mutable.ArrayBuffer
import Code._

class CodeTest extends munit.ScalaCheckSuite {

  def checkCode(c: Code, str: String)(implicit loc: munit.Location) =
    assertEquals(toDoc(c).renderTrim(80), str)

  // The bytes a C compiler reads from adjacent string literals separated by
  // spaces, with only the escapes StrLiteral emits. A \x escape takes every
  // hex digit that follows it, as in C.
  private def cLiteralBytes(rendered: String): Either[String, Vector[Byte]] = {
    val out = ArrayBuffer.empty[Byte]
    val len = rendered.length
    var idx = 0
    var err: Option[String] = None
    def isHex(c: Char): Boolean = Character.digit(c, 16) >= 0

    while (err.isEmpty && idx < len) {
      if (rendered.charAt(idx) == ' ') idx += 1
      else if (rendered.charAt(idx) != '"')
        err = Some(s"expected a quote at $idx")
      else {
        idx += 1
        var open = true
        while (err.isEmpty && open) {
          if (idx >= len) err = Some("unterminated literal")
          else {
            val c = rendered.charAt(idx)
            if (c == '"') {
              open = false
              idx += 1
            } else if (c == '\\') {
              if (idx + 1 >= len) err = Some("dangling escape")
              else
                rendered.charAt(idx + 1) match {
                  case esc @ ('\\' | '"' | '?') =>
                    out += esc.toByte
                    idx += 2
                  case 'x' =>
                    var end = idx + 2
                    while (end < len && isHex(rendered.charAt(end))) end += 1
                    val digits = rendered.substring(idx + 2, end)
                    // C reads every hex digit after \x into one escape
                    if (digits.isEmpty || BigInt(digits, 16) > 0xff)
                      err = Some(s"bad hex escape at $idx")
                    else out += BigInt(digits, 16).toByte
                    idx = end
                  case other =>
                    err = Some(s"unexpected escape \\$other at $idx")
                }
            } else if (32 <= c && c <= 126) {
              out += c.toByte
              idx += 1
            } else err = Some(s"unprintable character ${c.toInt} at $idx")
          }
        }
      }
    }

    err.toLeft(out.toVector)
  }

  test("C literals keep question marks out of trigraphs") {
    checkCode(StrLiteral("??=??/"), "\"\\?\\?=\\?\\?/\"")
  }

  property("C literals compile to the UTF-8 bytes of the string") {
    val interesting =
      Gen.oneOf(
        StringUtil.codePoints(
          "?=(/)'<!>-\\\"abcdefABCDEF0189 xX\u0000\u0007\u0019\u001f\u007f\u00e9\uffff"
        ) :+ 0x1f60a
      )
    val scalar =
      Gen.oneOf(Gen.choose(0, 0xd7ff), Gen.choose(0xe000, 0x10ffff))
    val genStr =
      Gen
        .listOf(Gen.frequency((4, interesting), (1, scalar)))
        .map(StringUtil.fromCodePoints)

    forAll(genStr) { str =>
      val rendered = toDoc(StrLiteral(str)).render(Int.MaxValue)
      assert(!rendered.contains("??"), rendered)
      assertEquals(
        cLiteralBytes(rendered),
        Right(str.getBytes(StandardCharsets.UTF_8).toVector),
        rendered
      )
    }
  }

  test("basic renders") {
    checkCode(Ident("foo"), "foo")
    checkCode(Ident("foo") := Ident("bar"), "foo = bar;")
    checkCode(
      DeclareVar(Nil, TypeIdent.Named("Foo"), Ident("bar"), None),
      "Foo bar;"
    )
    checkCode(
      DeclareVar(Nil, TypeIdent.Named("Foo"), Ident("bar"), Some(Ident("baz"))),
      "Foo bar = baz;"
    )
    checkCode(
      DeclareVar(Nil, TypeIdent.Named("Foo").ptr, Ident("bar"), None),
      "Foo* bar;"
    )
    checkCode(
      DeclareVar(
        Attr.Static :: Nil,
        TypeIdent.Named("Foo").ptr,
        Ident("bar"),
        None
      ),
      "static Foo* bar;"
    )

    checkCode(
      DeclareFn(Nil, TypeIdent.Named("Foo").ptr, Ident("bar"), Nil, None),
      "Foo* bar(void);"
    )
    checkCode(
      DeclareFn(
        Nil,
        TypeIdent.Named("Foo").ptr,
        Ident("bar"),
        List(Param(TypeIdent.Named("bar"), Ident("baz"))),
        Some(block(Ident("baz").ret))
      ),
      "Foo* bar(bar baz) {\n" +
        "    return baz;\n" +
        "}"
    )

    checkCode(
      TypeIdent.Named("Foo").typedefAs(Ident("Baz")),
      "typedef Foo Baz;"
    )
    checkCode(TypeIdent.Named("Foo").cast(Ident("Baz")), "(Foo)Baz")

    checkCode(
      DefineComplex(
        TypeIdent.StructType("Foo"),
        (TypeIdent.Named("int"), Ident("bar")) ::
          (TypeIdent.Named("float"), Ident("baz")) ::
          Nil
      ),
      "struct Foo {\n" +
        "    int bar;\n" +
        "    float baz;\n" +
        "};"
    )

    checkCode(returnVoid, "return;")
    checkCode(Ident("bar").ret, "return bar;")
    checkCode(
      block(Ident("bar").ret, Ident("baz").ret),
      "{\n" +
        "    return bar;\n" +
        "    return baz;\n" +
        "}"
    )

    checkCode(
      IfElse(
        NonEmptyList.of(
          Ident("foo") -> block(Ident("baz").ret),
          Ident("bar") -> block(Ident("quux").ret)
        ),
        None
      ),
      "if (foo) {\n" +
        "    return baz;\n" +
        "}\n" +
        "else if (bar) {\n" +
        "    return quux;\n" +
        "}"
    )

    checkCode(
      IfElse(
        NonEmptyList.of(
          Ident("bar") -> block(Ident("quux").ret)
        ),
        Some(block(returnVoid))
      ),
      "if (bar) {\n" +
        "    return quux;\n" +
        "}\n" +
        "else {\n" +
        "    return;\n" +
        "}"
    )

    checkCode(Break, "break;")
    checkCode(
      Switch(
        Ident("tag"),
        List(
          IntLiteral(0) -> block(Ident("x") := IntLiteral(1), Break),
          IntLiteral(2) -> block(Ident("x") := IntLiteral(3), Break)
        ),
        block(Ident("x") := IntLiteral(4), Break)
      ),
      "switch (tag) {\n" +
        "    case 0: {\n" +
        "        x = 1;\n" +
        "        break;\n" +
        "    }\n" +
        "    case 2: {\n" +
        "        x = 3;\n" +
        "        break;\n" +
        "    }\n" +
        "    default: {\n" +
        "        x = 4;\n" +
        "        break;\n" +
        "    }\n" +
        "}"
    )
    checkCode(
      Switch(Ident("tag"), Nil, block(Break)),
      "switch (tag) {\n" +
        "    default: {\n" +
        "        break;\n" +
        "    }\n" +
        "}"
    )

    checkCode(Ident("foo")(Ident("bar")), "foo(bar)")
    checkCode(Ident("foo")(Ident("bar"), Ident("baz")), "foo(bar, baz)")
    checkCode(Ident("foo")(), "foo()")
    checkCode(TypeIdent.Named("Foo").cast(Ident("foo"))(), "((Foo)foo)()")

    checkCode(
      block(Ident("foo")().stmt).doWhile(Ident("bar")),
      "do {\n" +
        "    foo();\n" +
        "} while(bar);"
    )

    checkCode(Ident("foo").deref, "*foo")
    checkCode(Ident("foo").select(Ident("bar")), "foo.bar")
    checkCode(Ident("foo").select(Ident("bar")).select("baz"), "foo.bar.baz")
    checkCode(Ident("foo").deref.select(Ident("bar")), "foo->bar")
    checkCode(Ident("foo")().select(Ident("bar")), "foo().bar")
    checkCode(Ident("foo")().deref.select(Ident("bar")), "foo()->bar")
    checkCode(Ident("foo").bracket(Ident("bar")), "foo[bar]")
    checkCode(Ident("foo").bracket(IntLiteral(BigInt(42))), "foo[42]")
    checkCode(
      DeclareArray(
        Nil,
        TypeIdent.Named("Foo"),
        "bar",
        Right(List(Ident("baz"), IntLiteral(BigInt(42))))
      ),
      "Foo bar[2] = { baz, 42 };"
    )
    checkCode(
      DeclareArray(Nil, TypeIdent.Named("Foo"), "bar", Left(42)),
      "Foo bar[42];"
    )
    checkCode(
      DeclareArray(
        Attr.Static :: Nil,
        TypeIdent.ConstUInt32,
        "words",
        Right(List(IntLiteral(BigInt(1)), IntLiteral(BigInt(2))))
      ),
      "static const uint32_t words[2] = { 1, 2 };"
    )
    checkCode(Ident("foo").addr, "&foo")
    checkCode(Ident("foo").select("bar").addr, "&foo.bar")
    checkCode(
      Ternary(Ident("foo"), Ident("bar"), Ident("baz")),
      "foo ? bar : baz"
    )
    checkCode(
      Ternary(Ident("foo").select("q"), Ident("bar"), Ident("baz")),
      "foo.q ? bar : baz"
    )
    checkCode(
      Ternary(Ident("foo").deref, Ident("bar"), Ident("baz")),
      "*foo ? bar : baz"
    )

    checkCode(
      While(Ident("foo"), block(Ident("bar").stmt)),
      "while (foo) {\n" +
        "    bar;\n" +
        "}"
    )

    checkCode(Ident("i").postInc, "i++")
    checkCode(Ident("i").postDec, "i--")
    checkCode(Ident("i") + Ident("j"), "i + j")
    checkCode(Ident("i") * Ident("j"), "i * j")
    checkCode(Ident("i") - Ident("j"), "i - j")
    checkCode(Ident("i") / Ident("j"), "i / j")

    checkCode(Include(true, "foo"), "#include \"foo\"")
    checkCode(Include(false, "foo"), "#include <foo>")
  }
}
