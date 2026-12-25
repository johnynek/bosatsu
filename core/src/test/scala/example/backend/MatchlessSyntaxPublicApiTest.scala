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
  test("embed trees read at runtime in a checked template") {
    def build(input: String, condition: String): scala.util.Try[Expr[Unit]] =
      for {
        value <- tryMl(input)
        guard <- tryMlBool(condition)
      } yield ml"(fn [x] (if $guard $value nil))"

    val result = build("(Demo/run x)", "(= x 0)")
    assertEquals(result.get, ml("(fn [x] (if (= x 0) (Demo/run x) nil))"))
    assert(build("()", "true").isFailure)
    val pred = mlBool"true"
    assertEquals(mlBool"(let [x ${ml"42"}] $pred)", mlBool("(let [x 42] true)"))
  }

  test(
    "the interpolator rejects malformed EDN and misplaced splices at compile time"
  ) {
    assert(typeCheckErrors("""ml"(fn [x]" """).nonEmpty)
    assert(typeCheckErrors("""mlBool"(let [x] true)" """).nonEmpty)
    assert(typeCheckErrors("""ml"(f ${42})" """).nonEmpty)
    assert(typeCheckErrors("""ml"(f ${"x"})" """).nonEmpty)
    assert(
      typeCheckErrors("""val p = mlBool("true"); ml"(f $p)" """)
        .exists(_.message.contains("Expr splice"))
    )
    assert(
      typeCheckErrors("""val e = ml("x"); ml"(if $e 1 0)" """)
        .exists(_.message.contains("BoolExpr splice"))
    )
    assert(
      typeCheckErrors("""val e = ml("(f x)"); mlBool"(= $e 0)" """)
        .exists(_.message.contains("CheapExpr splice"))
    )
    assert(typeCheckErrors("""val e = ml("x"); ml"(fn [$e] x)" """).nonEmpty)
    assert(typeCheckErrors("""val e = ml("x"); ml"(f prefix$e)" """).nonEmpty)
    assert(
      typeCheckErrors("val e = ml(\"x\"); ml\"\"\"(f \"$e\")\"\"\"")
        .exists(_.message.contains("whole Matchless node"))
    )
  }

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
      typeCheckErrors("""def f(s: String) = ml(s)""")
        .exists(_.message.contains("tryMl"))
    )
    assert(
      typeCheckErrors("""def f(s: String) = matchless(0)(s)""")
        .exists(_.message.contains("MatchlessEdn.parseExpr"))
    )
    assert(
      typeCheckErrors("""def f(s: String) = mlBool(s)""")
        .exists(e =>
          e.message.contains("tryMlBool") &&
            e.message.contains("MatchlessEdn.parseBool")
        )
    )
  }
}
