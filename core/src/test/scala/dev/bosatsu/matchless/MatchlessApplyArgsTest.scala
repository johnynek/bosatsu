package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, Lit, matchless as Matchless, rankn}
import cats.data.NonEmptyList

import Identifier.Bindable

class MatchlessApplyArgsTest extends munit.FunSuite {
  test("ApplyArgs.inlineApplyArgs keeps non-cheap arguments inside If branches") {
    val deferred = Identifier.Name("deferred")
    val expensive = Identifier.Name("expensive")
    val actual: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(expensive),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(deferred),
        body = Matchless.If(
          Matchless.TrueConst,
          Matchless.Local(deferred),
          Matchless.Literal(Lit.fromInt(0))
        )
      )

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(actual)) match {
      case Matchless.If(Matchless.TrueConst, thenExpr, Matchless.Literal(lit)) =>
        assertEquals(thenExpr, actual)
        assertEquals(lit, Lit.fromInt(0))
      case Matchless.Let(_, `actual`, _) =>
        fail("expected deferred argument to stay in the branch body")
      case other =>
        fail(s"expected inlined If branch, found: $other")
    }
  }

  test("ApplyArgs.inlineApplyArgs keeps non-cheap arguments inside SwitchVariant branches") {
    val selector = Identifier.Name("selector")
    val deferred = Identifier.Name("deferred")
    val actual: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(Identifier.Name("expensive")),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.of(selector, deferred),
        body = Matchless.SwitchVariant(
          Matchless.Local(selector),
          0 :: 0 :: Nil,
          NonEmptyList.of(
            (0, Matchless.Literal(Lit.fromInt(0))),
            (1, Matchless.Local(deferred))
          ),
          None
        )
      )

    ApplyArgs.inlineApplyArgs(
      lam,
      NonEmptyList.of(Matchless.Local(Identifier.Name("sel")), actual)
    ) match {
      case Matchless.SwitchVariant(_, _, cases, None) =>
        assertEquals(cases.toList.last._2, actual)
        assertEquals(cases.toList.head._2, Matchless.Literal(Lit.fromInt(0)))
      case Matchless.Let(_, `actual`, _) =>
        fail("expected deferred argument to stay inside the switch branch")
      case Matchless.SwitchVariant(_, _, _, Some(_)) =>
        fail("expected switch branches without a default case")
      case other =>
        fail(s"expected inlined SwitchVariant branch, found: $other")
    }
  }

  test("ApplyArgs.inlineApplyArgs directly substitutes single eager non-cheap arguments") {
    val arg = Identifier.Name("arg")
    val consume = Identifier.Name("consume")
    val expensive = Identifier.Name("expensive")
    val actual: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(expensive),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(arg),
        body = Matchless.App(
          Matchless.Local(consume),
          NonEmptyList.one(Matchless.Local(arg))
        )
      )

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(actual)) match {
      case Matchless.App(Matchless.Local(`consume`), appliedArgs) =>
        assertEquals(appliedArgs.toList, actual :: Nil)
      case Matchless.Let(_, `actual`, _) =>
        fail("expected single eager use to substitute directly")
      case other =>
        fail(s"expected direct substitution for the eager argument, found: $other")
    }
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
    val arg = Identifier.Name("arg")
    val consume = Identifier.Name("consume")
    val expensive = Identifier.Name("expensive")
    val actual: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(expensive),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(arg),
        body = Matchless.App(
          Matchless.Local(consume),
          NonEmptyList.of(Matchless.Local(arg), Matchless.Local(arg))
        )
      )

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(actual)) match {
      case Matchless.Let(
            Right(tmp),
            `actual`,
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

  test("ApplyArgs.inlineApplyArgs memoizes eager non-cheap args for cheap positions") {
    val arg = Identifier.Name("arg")
    val expensive = Identifier.Name("expensive")
    val actual: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(expensive),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(arg),
        body = Matchless.If(
          Matchless.EqualsNat(Matchless.Local(arg), rankn.DataRepr.ZeroNat),
          Matchless.Literal(Lit.fromInt(1)),
          Matchless.Literal(Lit.fromInt(2))
        )
      )

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(actual)) match {
      case Matchless.Let(
            Right(tmp),
            `actual`,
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
        fail(s"expected eager cheap-position use to memoize once, found: $other")
    }
  }

  test(
    "ApplyArgs.inlineApplyArgs memoizes non-CheapExpr nullary constructors in cheap positions"
  ) {
    val arg = Identifier.Name("arg")
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(arg),
        body = Matchless.If(
          Matchless.EqualsNat(Matchless.Local(arg), rankn.DataRepr.ZeroNat),
          Matchless.Literal(Lit.fromInt(1)),
          Matchless.Literal(Lit.fromInt(2))
        )
      )

    ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(Matchless.ZeroNat)) match {
      case Matchless.Let(
            Right(tmp),
            Matchless.ZeroNat,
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
        fail(s"expected ZeroNat to be memoized for the cheap position, found: $other")
    }
  }

  test(
    "ApplyArgs.recoverTopLevelLambda beta-reduces let-bound lambda aliases"
  ) {
    val fnName1 = Identifier.Name("fn1")
    val fnName2 = Identifier.Name("fn2")
    val arg1 = Identifier.Name("arg1")
    val arg2 = Identifier.Name("arg2")

    val lam1: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(arg1),
        body = Matchless.Literal(Lit(0))
      )
    val lam2: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(arg2),
        body = Matchless.Literal(Lit(0))
      )

    val branch1: Matchless.Expr[Unit] =
      Matchless.Let(Right(fnName1), lam1, Matchless.Local(fnName1))
    val branch2: Matchless.Expr[Unit] =
      Matchless.Let(Right(fnName2), lam2, Matchless.Local(fnName2))
    val expr: Matchless.Expr[Unit] =
      Matchless.If(Matchless.TrueConst, branch1, branch2)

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
