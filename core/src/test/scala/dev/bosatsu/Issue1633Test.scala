package dev.bosatsu

import dev.bosatsu.matchless.MatchlessFromTypedExpr
import cats.Order

class Issue1633Test extends munit.FunSuite with ParTest {
  private val reproSource = """
package MyLib/ReproMin8

export ParseStep, main

def drop_ws(s: String) -> String:
  loop s:
    case " ${tail}":
      drop_ws(tail)
    case "\n${tail}":
      drop_ws(tail)
    case "\t${tail}":
      drop_ws(tail)
    case "\r${tail}":
      drop_ws(tail)
    case _:
      s

enum ParseStep:
  ParseDone(result: Option[String])

# The lambda must capture a value for this repro. Sharing used to bind the
# repeated ParseDone(None) outside the lambda, but sharing never moves work
# out of a lambda body now, so the captured value is written out here.
parse_value = (
  not_null = ParseDone(None)
  (input: String) -> (
    rest = drop_ws(input)
    match rest:
      case "null${_}":
        ParseDone(Some("ok"))
      case "\"${_}":
        not_null
      case _:
        not_null
  )
)

tests = TestSuite("ReproMin8 tests", [
  Assertion(parse_value("null") matches ParseDone(Some("ok")), "no ws"),
  Assertion(parse_value(" null") matches ParseDone(Some("ok")), "leading ws"),
])

main = parse_value(" null")
"""

  private val reproPackage = PackageName.parts("MyLib", "ReproMin8")
  private val parseValueName = Identifier.Name("parse_value")
  private val mainName = Identifier.Name("main")
  private def withRepro[A](
      fn: (PackageMap.Compiled, PackageName) => A
  ): A = {
    var out: Option[A] = None
    TestUtils.testInferred(
      List(reproSource),
      reproPackage.asString,
      (pm, pn) => out = Some(fn(pm, pn))
    )
    out match {
      case Some(value) => value
      case None        => fail("failed to compute issue 1633 repro result")
    }
  }

  private def hasClosureSlotApply[A](expr: matchless.Expr[A]): Boolean = {
    def loopExpr(e: matchless.Expr[A]): Boolean =
      e match {
        case matchless.Lambda(captures, _, _, body) =>
          captures.exists(loopExpr) || loopExpr(body)
        case matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) || loopExpr(effectExpr)
        case matchless.App(matchless.ClosureSlot(_), _) =>
          true
        case matchless.App(fn, args) =>
          loopExpr(fn) || args.exists(loopExpr)
        case matchless.Let(_, value, in) =>
          loopExpr(value) || loopExpr(in)
        case matchless.LetMut(_, in) =>
          loopExpr(in)
        case matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) || loopExpr(thenExpr) || loopExpr(elseExpr)
        case matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on) || cases.exists { case (_, branch) =>
            loopExpr(branch)
          } || default.exists(loopExpr)
        case matchless.Always(cond, thenExpr) =>
          loopBool(cond) || loopExpr(thenExpr)
        case matchless.PrevNat(of) =>
          loopExpr(of)
        case matchless.GetEnumElement(arg, _, _, _, _) =>
          loopExpr(arg)
        case matchless.GetStructElement(arg, _, _) =>
          loopExpr(arg)
        case matchless.Local(_) | matchless.Global(_, _, _) |
            matchless.ClosureSlot(_) | matchless.LocalAnon(_) |
            matchless.LocalAnonMut(_) | matchless.Literal(_) |
            matchless.LitInt64(_) |
            matchless.MakeEnum(_, _, _) | matchless.MakeStruct(_) |
            matchless.ZeroNat | matchless.SuccNat =>
          false
      }

    def loopBool(b: matchless.BoolExpr[A]): Boolean =
      b match {
        case matchless.CompareLit(expr, _, _) =>
          loopExpr(expr)
        case matchless.CompareInt(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case matchless.CompareInt64(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case matchless.CompareFloat64(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case matchless.EqualsNat(expr, _) =>
          loopExpr(expr)
        case matchless.And(left, right) =>
          loopBool(left) || loopBool(right)
        case matchless.CheckVariant(expr, _, _, _) =>
          loopExpr(expr)
        case matchless.CheckVariantSet(expr, _, _, _) =>
          loopExpr(expr)
        case matchless.SetMut(_, expr) =>
          loopExpr(expr)
        case matchless.TrueConst =>
          false
        case matchless.LetBool(_, value, in) =>
          loopExpr(value) || loopBool(in)
        case matchless.LetMutBool(_, in) =>
          loopBool(in)
      }

    loopExpr(expr)
  }

  test(
    "issue 1633: loop+string-match lowering avoids captured non-function apply"
  ) {
    withRepro { (pm, _) =>
      given Order[Unit] = Order.fromOrdering
      val compiled =
        MatchlessFromTypedExpr.compile((), pm, matchless.LocalPassOptions.Default)
      val parseValueMatchless = compiled
        .getOrElse(
          reproPackage,
          fail(s"missing compiled package: ${reproPackage.asString}")
        )
        .find(_._1 == parseValueName) match {
        case Some((_, expr)) => expr
        case None            =>
          fail(s"missing ${parseValueName.sourceCodeRepr} in matchless lets")
      }
      parseValueMatchless match {
        case matchless.Let(
              Right(capturedName),
              _,
              matchless.Lambda(captures, _, _, _)
            ) =>
          assertEquals(captures, matchless.Local(capturedName) :: Nil)
        case other =>
          fail(s"unexpected parse_value lowering shape: $other")
      }

      assertEquals(
        hasClosureSlotApply(parseValueMatchless),
        false,
        parseValueMatchless.toString
      )
    }
  }

  test("issue 1633: eval main should produce successful parse payload") {
    withRepro { (pm, mainPack) =>
      val pack = pm.toMap.getOrElse(
        reproPackage,
        fail(s"missing inferred package: ${reproPackage.asString}")
      )
      assert(
        pack.lets.exists(_._1 == mainName),
        s"missing ${mainName.sourceCodeRepr}"
      )

      val ev = library.LibraryEvaluation.fromPackageMap(pm, Predef.jvmExternals)
      val (mainEval, _) =
        ev.evaluateMainValue(mainPack).fold(err => fail(err.toString), identity)

      val expected = Value.VOption.some(Value.Str("ok"))
      assertEquals(mainEval.value, expected)
    }
  }
}
