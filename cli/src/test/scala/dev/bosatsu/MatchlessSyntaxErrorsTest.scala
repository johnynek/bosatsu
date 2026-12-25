package dev.bosatsu

import dev.bosatsu.edn.MatchlessEdn
import scala.compiletime.testing.typeCheckErrors

// Run typeCheckErrors downstream so the macros are already compiled. Suspending
// these snippets in the same compilation as the macros breaks Zinc analysis.
class MatchlessSyntaxErrorsTest extends munit.FunSuite {
  import MatchlessSyntax.*

  test(
    "malformed forms fail at compile time with the runtime decoder's reason"
  ) {
    def reason[A](e: Either[String, A]): List[String] =
      List(e.swap.toOption.getOrElse(fail("expected invalid EDN")))
    assertEquals(
      typeCheckErrors("""ml("(if (= (f x) 1) x 0)")""").map(_.message),
      reason(MatchlessEdn.parseExpr[Unit]("(if (= (f x) 1) x 0)"))
    )
    assertEquals(
      typeCheckErrors("""mlBool("(let [x] true)")""").map(_.message),
      reason(MatchlessEdn.parseBool[Unit]("(let [x] true)"))
    )
    assert(typeCheckErrors("""ml("(let [x 1] x")""").nonEmpty)
    assert(typeCheckErrors("""mlLibrary("A/x")""").nonEmpty)
    assert(
      typeCheckErrors("""mlLibraryBool("(with-origins [] true)")""").nonEmpty
    )
    assert(typeCheckErrors("""matchless(0)("(at 0 A/x)")""").nonEmpty)
    assert(
      typeCheckErrors("""matchlessBool(0)("(with-origins [1] A/x)")""")
        .exists(_.message.contains("mlLibraryBool"))
    )
    assert(
      typeCheckErrors("""ml("(with-origins [1] A/x)")""")
        .exists(_.message.contains("mlLibrary"))
    )
  }

  test("dynamic strings direct callers to the corresponding runtime reader") {
    assert(
      typeCheckErrors("""def f(s: String) = matchless(0)(s)""")
        .exists(_.message.contains("MatchlessEdn.parseExpr"))
    )
    assert(
      typeCheckErrors("""def f(s: String) = mlBool(s)""")
        .exists(_.message.contains("MatchlessEdn.parseBool"))
    )
  }
}
