package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, Lit, matchless as Matchless, rankn}

import cats.data.NonEmptyList

import Identifier.Bindable
import Syntax.ml
import MatchlessEdnLaws.assertExpr

class MatchlessApplyArgsTest extends munit.FunSuite {
  private val expensive = ml"(expensive 1)"

  test("applying a closure cannot shadow an argument with a snapshot binder") {
    val fn = ml"(fn [x] {:captures [!0]} x)"
    val arg = ml"%0"
    val call = ml"($fn $arg)"
    val args = NonEmptyList.one(arg)
    assertExpr(ApplyArgs.applyArgs(fn, args), call)
    assertExpr(ApplyArgs.inlineApplyArgs(fn, args), call)
  }

  test("freshening allows direct capture substitution under an argument of the same name") {
    val fn = ml"(fn [x] {:captures [x]} [slot-0 x])"
    assertExpr(ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(ml"1")), ml"[x 1]")
  }

  test("inlining avoids argument IDs and still simplifies redundant lets") {
    val fn = ml"""
      (fn [a]
        (let [%9 (let [x (let [%0 a] %0)] x)]
          (let-mut [!0] (do (set! !0 %9) [a !0 %9]))))
    """
    assertExpr(
      ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(ml"%10")),
      ml"(let [%12 %10] (let-mut [!13] (do (set! !13 %12) [%10 !13 %12])))"
    )
  }

  test("inlining and anonymous refresh skip free IDs when the counter wraps") {
    val high = LocalAnon(Long.MaxValue)
    val low = LocalAnon(Long.MinValue)
    val fn = ml"(fn [a b] (let [%0 a] [%0 b]))"
    val input = ml"(let [%0 $high] [%0 $low])"
    val next = LocalAnon(Long.MinValue + 1L)
    val expected = Let(Left(next), high, ml"[$next $low]")
    assertExpr(ApplyArgs.inlineApplyArgs(fn, NonEmptyList.of(high, low)), expected)
    assertExpr(RefreshAnonBinders.refreshAnonBinders(input), expected)
  }

  test("nested captures distinguish outer slots from inner slots") {
    val fn = ml"""
      (fn [a] {:captures [outer]}
        (fn [x] {:captures [slot-0 a]} [slot-0 slot-1 x]))
    """
    val result = ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(expensive))
    result match {
      case Let(Left(id), `expensive`, Lambda(List(Local(name), cap), _, _, body)) =>
        assertEquals(name, Identifier.Name("outer"))
        assertEquals(cap, id: Capture)
        body match {
          case App(MakeStruct(3), NonEmptyList(ClosureSlot(0), List(ClosureSlot(1), Local(_)))) => ()
          case other => fail(s"unexpected inner body $other")
        }
      case other => fail(s"expected a materialized argument and two captures, found $other")
    }
  }

  test("ApplyArgs.inlineApplyArgs keeps non-cheap arguments inside If branches") {
    val lam = ml"(fn [deferred] (if true deferred 0))"
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)),
      ml"(if true $expensive 0)"
    )
  }

  test("ApplyArgs.inlineApplyArgs keeps non-cheap arguments inside SwitchVariant branches") {
    val lam = ml"""
      (fn [selector deferred]
        (case (tag selector [0 0])
          0 0
          1 deferred))
    """
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.of(ml"sel", expensive)),
      ml"(case (tag sel [0 0]) 0 0 1 $expensive)"
    )
  }

  test("ApplyArgs.inlineApplyArgs directly substitutes single eager non-cheap arguments") {
    val lam = ml"(fn [arg] (consume arg))"
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)),
      ml"(consume $expensive)"
    )
  }

  test("inlineApplyArgs binds a product once even for one branch-only use in a loop") {
    val pair = ml"[key value]"
    val lam = ml"""
      (fn [arg]
        (let-mut [!0]
          (do (while true (if true (consume arg) 0)) !0)))
    """

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
      case Let(Right(tmp), `pair`, LetMut(_, WhileExpr(_, If(_, call, _), _))) =>
        assertEquals(call, ml"(consume ${Local(tmp)})")
      case other => fail(s"expected one pair binding outside the loop, found: $other")
    }
  }

  test("inlineApplyArgs leaves a deferred product in place when its fields need work") {
    val lam = ml"(fn [arg] (let-mut [!0] (do (while true (if true arg 0)) !0)))"

    // A global can require initialization on its first use.
    List(ml"[(compute 0) 0]", ml"[Test/key 0]").foreach { pair =>
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
        case LetMut(_, WhileExpr(_, If(_, `pair`, _), _)) => ()
        case other => fail(s"expected the field computation inside the branch, found: $other")
      }
    }
  }

  test("inlineApplyArgs substitutes a product used only after a loop") {
    val pair = ml"[0 0]"
    val loop = ml"(let-mut [!0] (do (while true 0) !0))"
    val lam = ml"(fn [arg] (let [%1 $loop] arg))"
    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
      case Let(Left(_), LetMut(_, WhileExpr(_, _, _)), `pair`) => ()
      case other => fail(s"expected direct substitution after the loop, found: $other")
    }
  }

  test("ApplyArgs.inlineApplyArgs memoizes repeated eager non-cheap arguments once") {
    val consume = Identifier.Name("consume")
    val lam = ml"(fn [arg] (consume arg arg))"

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)) match {
      case Matchless.Let(
            Right(tmp),
            `expensive`,
            Matchless.App(Matchless.Local(`consume`), appliedArgs)
          ) =>
        assertEquals(
          appliedArgs.toList,
          List(Matchless.Local(tmp), Matchless.Local(tmp))
        )
      case other =>
        fail(s"expected repeated eager use to memoize once, found: $other")
    }
  }

  private def assertMemoizedNatTest(arg: Matchless.Expr[Unit]): Unit = {
    val lam = ml"(fn [arg] (if (nat/zero? arg) 1 2))"
    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(arg)) match {
      case Matchless.Let(
            Right(tmp),
            `arg`,
            Matchless.If(
              Matchless.EqualsNat(Matchless.Local(tmpRef), rankn.DataRepr.ZeroNat),
              Matchless.Literal(ifTrue),
              Matchless.Literal(ifFalse)
            )
          ) =>
        assertEquals(tmpRef, tmp)
        assertEquals(ifTrue, Lit.fromInt(1))
        assertEquals(ifFalse, Lit.fromInt(2))
      case other =>
        fail(s"expected $arg to be memoized once, found: $other")
    }
  }

  test("ApplyArgs.inlineApplyArgs memoizes eager non-cheap args for cheap positions") {
    assertMemoizedNatTest(expensive)
  }

  test(
    "ApplyArgs.inlineApplyArgs memoizes non-CheapExpr nullary constructors in cheap positions"
  ) {
    assertMemoizedNatTest(Matchless.ZeroNat)
  }

  test(
    "ApplyArgs.recoverTopLevelLambda beta-reduces let-bound lambda aliases"
  ) {
    val fnName1 = Identifier.Name("fn1")
    val fnName2 = Identifier.Name("fn2")
    val arg1 = Identifier.Name("arg1")
    val arg2 = Identifier.Name("arg2")

    val lam1 = ml"(fn [arg1] 0)"
    val lam2 = ml"(fn [arg2] 0)"
    val expr = ml"""
      (if true
        (let [fn1 $lam1] fn1)
        (let [fn2 $lam2] fn2))
    """

    ApplyArgs.recoverTopLevelLambda(expr) match {
      case Matchless.Lambda(Nil, None, args, body) =>
        val topArg: Matchless.Expr[Unit] = Matchless.Local(args.head)
        def assertReducedAliasCall(
            branch: Matchless.Expr[Unit],
            fnName: Bindable,
            lamExpr: Matchless.Expr[Unit],
            lamArg: Bindable
        ): Unit =
          branch match {
            case Matchless.Let(
                  Right(`fnName`),
                  `lamExpr`,
                  Matchless.Let(
                    Right(tmp),
                    `topArg`,
                    Matchless.Let(
                      Right(`lamArg`),
                      Matchless.Local(tmpRef),
                      Matchless.Literal(lit)
                    )
                  )
                ) =>
              assertEquals(lit, Lit(0))
              assertEquals(tmp, tmpRef)
            case Matchless.Let(
                  Right(`fnName`),
                  `lamExpr`,
                  trailing
                )
                if trailing == ml"(${Matchless.Local(fnName)} $topArg)" =>
              fail(
                s"expected beta-reduced let-bound lambda alias, found trailing apply: $branch"
              )
            case other =>
              fail(
                s"expected let-bound alias call to beta-reduce, found: $other"
              )
          }

        body match {
          case Matchless.If(Matchless.TrueConst, tBranch, fBranch) =>
            assertReducedAliasCall(tBranch, fnName1, lam1, arg1)
            assertReducedAliasCall(fBranch, fnName2, lam2, arg2)
          case other =>
            fail(s"expected recovered branch if, found: $other")
        }
      case other =>
        fail(s"expected recovered lambda, found: $other")
    }
  }
}
