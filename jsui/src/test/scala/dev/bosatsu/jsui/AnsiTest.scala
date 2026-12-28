package dev.bosatsu.jsui

import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class AnsiTest extends munit.ScalaCheckSuite {
  import Ansi.{Segment, Style}

  private val esc = "\u001b"

  // Text with color codes scattered through it, some of them not ones the
  // compiler writes, and some cut short.
  private val colored: Gen[String] =
    Gen
      .listOf(
        Gen.oneOf(
          Gen.asciiPrintableStr,
          Gen.oneOf("0", "31", "32", "", "1", "31;1", "0;32", "38;5;200").map {
            codes => s"$esc[${codes}m"
          },
          Gen.oneOf(esc, s"$esc[", s"$esc[31", "m", "\n")
        )
      )
      .map(_.mkString)

  property("the runs, put back together, are the text without its codes") {
    forAll(colored) { str =>
      assertEquals(Ansi.parse(str).map(_.text).mkString, Ansi.plain(str))
    }
  }

  property("no run is empty and no two neighbors share a style") {
    forAll(colored) { str =>
      val runs = Ansi.parse(str)
      assert(runs.forall(_.text.nonEmpty))
      runs.zip(runs.drop(1)).foreach { case (a, b) =>
        assertNotEquals(a.style, b.style)
      }
    }
  }

  property("text with no escape in it is one plain run") {
    forAll(Gen.asciiPrintableStr) { str =>
      assertEquals(
        Ansi.parse(str),
        if (str.isEmpty) Nil else List(Segment(Style.Plain, str))
      )
    }
  }

  test("red and green last until a reset") {
    assertEquals(
      Ansi.parse(s"1 test, $esc[32m1 passed$esc[0m $esc[31m2 failed$esc[0m."),
      List(
        Segment(Style.Plain, "1 test, "),
        Segment(Style.Green, "1 passed"),
        Segment(Style.Plain, " "),
        Segment(Style.Red, "2 failed"),
        Segment(Style.Plain, ".")
      )
    )
  }

  test("a code the compiler does not write changes nothing") {
    assertEquals(
      Ansi.parse(s"a$esc[31mb$esc[1mc$esc[md"),
      List(
        Segment(Style.Plain, "a"),
        Segment(Style.Red, "bc"),
        Segment(Style.Plain, "d")
      )
    )
  }

  test("an empty code is a reset, wherever it is among the codes") {
    assertEquals(Ansi.parse(s"$esc[31;ma"), List(Segment(Style.Plain, "a")))
    assertEquals(Ansi.parse(s"$esc[;32ma"), List(Segment(Style.Green, "a")))
    assertEquals(
      Ansi.parse(s"$esc[31ma$esc[;mb"),
      List(Segment(Style.Red, "a"), Segment(Style.Plain, "b"))
    )
  }

  test("markup in the text is text") {
    val html = "<b onclick=\"x()\">bold</b>"
    assertEquals(Ansi.parse(html), List(Segment(Style.Plain, html)))
  }
}
