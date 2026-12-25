package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, Lit, matchless as Matchless, rankn}

import cats.data.NonEmptyList

import Identifier.Bindable
import dev.bosatsu.MatchlessSyntax.ml
import dev.bosatsu.edn.MatchlessEdnLaws.assertExpr

class MatchlessApplyArgsTest extends munit.FunSuite {
  private val expensive = ml("(expensive 1)")

  test("ApplyArgs.inlineApplyArgs keeps non-cheap arguments inside If branches") {
    val lam = ml("(fn [deferred] (if true deferred 0))")
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)),
      ml("(if true (expensive 1) 0)")
    )
  }

  test("ApplyArgs.inlineApplyArgs keeps non-cheap arguments inside SwitchVariant branches") {
    val lam = ml("""
      (fn [selector deferred]
        (case (tag selector [0 0])
          0 0
          1 deferred))
    """)
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.of(ml("sel"), expensive)),
      ml("(case (tag sel [0 0]) 0 0 1 (expensive 1))")
    )
  }

  test("ApplyArgs.inlineApplyArgs directly substitutes single eager non-cheap arguments") {
    val lam = ml("(fn [arg] (consume arg))")
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)),
      ml("(consume (expensive 1))")
    )
  }

  test("inlineApplyArgs binds a product once even for one branch-only use in a loop") {
    val arg = Identifier.Name("arg")
    val consume = Identifier.Name("consume")
    val result = LocalAnonMut(0)
    val pair = App(
      MakeStruct(2),
      NonEmptyList.of(Local(Identifier.Name("key")), Local(Identifier.Name("value")))
    )
    val read = App(Local(consume), NonEmptyList.one(Local(arg)))
    val branch = If(TrueConst, read, Literal(Lit.fromInt(0)))
    val loop = LetMut(result, WhileExpr(TrueConst, branch, result))
    val lam = Lambda(Nil, None, NonEmptyList.one(arg), loop)

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
      case Let(Right(tmp), `pair`, LetMut(_, WhileExpr(_, If(_, call, _), _))) =>
        assertEquals(call, App(Local(consume), NonEmptyList.one(Local(tmp))))
      case other => fail(s"expected one pair binding outside the loop, found: $other")
    }
  }

  test("inlineApplyArgs leaves a deferred product in place when its fields need work") {
    val arg = Identifier.Name("arg")
    val result = LocalAnonMut(0)
    val zero = Literal(Lit.fromInt(0))
    val compute = App(Local(Identifier.Name("compute")), NonEmptyList.one(zero))
    val pair = App(MakeStruct(2), NonEmptyList.of(compute, zero))
    val branch = If(TrueConst, Local(arg), zero)
    val loop = LetMut(result, WhileExpr(TrueConst, branch, result))
    val lam = Lambda(Nil, None, NonEmptyList.one(arg), loop)

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
      case LetMut(_, WhileExpr(_, If(_, `pair`, _), _)) => ()
      case other => fail(s"expected the field computation inside the branch, found: $other")
    }
  }

  test("inlineApplyArgs substitutes a product used only after a loop") {
    val arg = Identifier.Name("arg")
    val result = LocalAnonMut(0)
    val zero = Literal(Lit.fromInt(0))
    val pair = App(MakeStruct(2), NonEmptyList.of(zero, zero))
    val loop = LetMut(result, WhileExpr(TrueConst, zero, result))
    val body = Let(LocalAnon(1), loop, Local(arg))
    val lam = Lambda(Nil, None, NonEmptyList.one(arg), body)
    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
      case Let(Left(_), LetMut(_, WhileExpr(_, _, _)), `pair`) => ()
      case other => fail(s"expected direct substitution after the loop, found: $other")
    }
  }

  test("ApplyArgs.inlineApplyArgs memoizes repeated eager non-cheap arguments once") {
    val consume = Identifier.Name("consume")
    val lam = ml("(fn [arg] (consume arg arg))")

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
    val lam = ml("(fn [arg] (if (nat/zero? arg) 1 2))")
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

    val lam1 = ml("(fn [arg1] 0)")
    val lam2 = ml("(fn [arg2] 0)")
    val expr = ml("""
      (if true
        (let [fn1 (fn [arg1] 0)] fn1)
        (let [fn2 (fn [arg2] 0)] fn2))
    """)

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
                if trailing == Matchless.App(
                  Matchless.Local(fnName),
                  NonEmptyList.one(topArg)
                ) =>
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
