package example.backend

import dev.bosatsu.{Identifier, PackageName}
import dev.bosatsu.edn.MatchlessEdn
import dev.bosatsu.library.{Name, Version}
import dev.bosatsu.matchless.Syntax.*
import dev.bosatsu.matchless.{BoolExpr, Expr, Global}
import scala.compiletime.testing.typeCheckErrors

// Keep these call sites outside dev.bosatsu to check public visibility of
// both the macros and the constructors in their expansions.
class MatchlessSyntaxPublicApiTest extends munit.FunSuite {
  test("a backend can build expressions and predicates with each origin type") {
    def check[A](expr: Expr[A], pred: BoolExpr[A], origin: A): Unit = {
      val flag =
        Global(origin, PackageName.parts("Demo"), Identifier.Name("flag"))
      assertEquals(expr, flag)
      assertEquals(pred, Expr.isTrueExpr(flag))
    }

    check[Unit](ml("Demo/flag"), mlBool("Demo/flag"), ())
    check[Int](matchless(42)("Demo/flag"), matchlessBool(42)("Demo/flag"), 42)
    inline val body = """(with-origins [["demo" "1.2.3"]] Demo/flag)"""
    val scope = (Name("demo"), Version(1, 2, 3))
    check[LibraryScope](mlLibrary(body), mlLibraryBool(body), scope)
  }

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
