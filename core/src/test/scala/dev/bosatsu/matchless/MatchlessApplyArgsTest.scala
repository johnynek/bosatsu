package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, Lit, Value, matchless as Matchless, rankn}
import dev.bosatsu.EqCompare.given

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

  test("inlined lets and memoized arguments retain their names without capturing inputs") {
    val fn = ml"""
      (fn [count] {:captures [total_1]}
        (let [total [slot-0 count]] [total count]))
    """
    val arg = ml"(compute count_1)"
    assertExpr(
      ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(arg)),
      ml"(let [count_2 $arg total_2 [total_1 count_2]] [total_2 count_2])"
    )
  }

  test("a recursive lambda and its inlined copy keep distinct binders") {
    val fn = ml"""
      (fn again [count]
        (let [next 0] (if (= count 0) count (again next))))
    """
    val arg = ml"((fn [value] value) 1)"
    val call = ml"($fn $arg)"
    val result = ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(arg))
    assertEquals(Binders.validate(call), Right(()))
    assertEquals(Binders.validate(result), Right(()))
    assertExpr(
      result,
      ml"""(let [count_1 $arg again_1 $fn next_1 0]
              (if (= count_1 0) count_1 (again_1 next_1)))"""
    )
    val values = ToValue.traverse(List(call, result)) { (_, _, _) =>
      fail("unexpected global")
    }
    assertEquals(values.map(_.value), List.fill(2)(Value.VInt(0)))
  }

  private def deep(leaf: Expr[Unit]): Expr[Unit] =
    (0 until 20000).foldLeft(leaf)((tail, _) => Always(TrueConst, tail))

  test("inlining substitutes a parameter through a deep expression") {
    val x = Identifier.Name("x")
    val fn = Lambda(Nil, None, NonEmptyList.one(x), deep(Local(x)))
    assertExpr(ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(ml"1")), deep(ml"1"))
  }

  test("both application paths reach a lambda under deep control flow") {
    val fn = deep(ml"(fn [x] x)")
    val args = NonEmptyList.one(ml"1")
    val expected = deep(args.head)
    assertExpr(ApplyArgs.inlineApplyArgs(fn, args), expected)
    assertExpr(ApplyArgs.applyArgs(fn, args), expected)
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

  test("inlineApplyArgs binds a product once outside a loop, whatever its fields need") {
    val lam = ml"(fn [arg] (let-mut [!0] (do (while true (if true arg 0)) !0)))"

    // The call computed the fields before the loop: a call, and a global
    // that its first use initializes.
    List(ml"[(compute 0) 0]", ml"[Test/key 0]").foreach { pair =>
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(pair)) match {
        case Let(Right(tmp), `pair`, LetMut(_, WhileExpr(_, If(_, use, _), _))) =>
          assertEquals(use, Local(tmp))
        case other => fail(s"expected one pair binding outside the loop, found: $other")
      }
    }
  }

  // A callee whose loop reads its parameter `arg` in a branch, and one
  // whose loop reads it on every pass. `read` is what the loop does with it.
  private def loopsReading(read: Expr[Unit]): List[Expr[Unit]] =
    List(
      ml"(fn [arg] (let-mut [!0] (do (while true (if true $read 0)) !0)))",
      ml"(fn [arg] (let-mut [!0] (do (while true $read) !0)))"
    )

  // What the loop of an inlined callee from loopsReading does on a pass.
  private def loopStep(inlined: Expr[Unit]): Expr[Unit] =
    inlined match {
      case LetMut(_, WhileExpr(_, If(_, step, _), _)) => step
      case LetMut(_, WhileExpr(_, step, _))           => step
      case other => fail(s"expected the callee's loop, found: $other")
    }

  test("inlineApplyArgs binds a call once when a loop repeats the use of its parameter") {
    loopsReading(ml"(consume arg)").foreach { lam =>
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)) match {
        case Let(Right(tmp), `expensive`, loop) =>
          assertEquals(loopStep(loop), ml"(consume ${Local(tmp)})")
        case other => fail(s"expected the call bound outside the loop, found: $other")
      }
    }
  }

  test("inlineApplyArgs leaves a call in the branch that ends a loop, and binds it for a pass") {
    // The shape Lowering gives a loop: !0 keeps it running, and the branch
    // that clears !0 runs once. That branch stores `atEnd`, and each pass
    // stores `onPass`.
    def lam(atEnd: Expr[Unit], onPass: Expr[Unit]): Expr[Unit] =
      ml"""
        (fn [arg tail]
          (let-mut [!0 !1 !2]
            (do
              (set! !1 tail)
              (set! !0 true)
              (while !0
                (if (variant? !1 0 [0 2])
                  (do (set! !0 false) (set! !2 $atEnd) nil)
                  (do
                    (set! !2 $onPass)
                    (set! !1 (get-enum !1 1 1 [0 2]))
                    nil)))
              !2)))
      """
    val args = NonEmptyList.of(expensive, ml"xs")

    // Read only where the loop ends, which runs at most once: the call
    // stays there, as if the callee had been written with it.
    val atEnd = ApplyArgs.inlineApplyArgs(lam(ml"(consume arg)", ml"0"), args)
    assertEquals(atEnd, ApplyArgs.inlineApplyArgs(lam(ml"(consume $expensive)", ml"0"), args))
    atEnd match {
      case Let(_, `expensive`, _) => fail(s"expected no binding, found: $atEnd")
      case _                      => ()
    }

    // Read on each pass: once in front of the loop.
    ApplyArgs.inlineApplyArgs(lam(ml"0", ml"(consume arg)"), args) match {
      case Let(Right(tmp), `expensive`, loop) =>
        assertEquals(
          loop,
          ApplyArgs.inlineApplyArgs(lam(ml"0", ml"(consume ${Local(tmp)})"), args)
        )
      case other => fail(s"expected the call bound outside the loop, found: $other")
    }
  }

  test("inlineApplyArgs leaves an argument that is free to repeat at its use in a loop") {
    val free = List[Expr[Unit]](
      ml"1",
      ml"x",
      ml"Test/key",
      ml"(get-struct x 0 2)",
      MakeStruct(2),
      ZeroNat,
      ml"(fn [y] (Test/add y 1))",
      ml"(fn go [y] (go (Test/add y 1)))"
    )
    for {
      lam <- loopsReading(ml"(consume arg)")
      arg <- free
    } assertEquals(
      loopStep(ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(arg))),
      ml"(consume $arg)"
    )
  }

  test("inlineApplyArgs binds a call once when its parameter has two uses") {
    // Both on one path, and one on each of two paths: the demand summary
    // does not tell these apart.
    List(
      (
        ml"(fn [arg] (if (variant? flag 0 [0 2]) (pair arg arg) 0))",
        (bound: Expr[Unit]) =>
          ml"(if (variant? flag 0 [0 2]) (pair $bound $bound) 0)"
      ),
      (
        ml"(fn [arg] (if (variant? flag 0 [0 2]) (consume arg) (keep arg)))",
        (bound: Expr[Unit]) =>
          ml"(if (variant? flag 0 [0 2]) (consume $bound) (keep $bound))"
      )
    ).foreach { case (lam, body) =>
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(expensive)) match {
        case Let(Right(tmp), `expensive`, in) => assertEquals(in, body(Local(tmp)))
        case other => fail(s"expected the call bound in front of the body, found: $other")
      }
    }
  }

  test("inlineApplyArgs leaves an argument that is free to repeat at both of two uses") {
    val lam = ml"(fn [arg] (if (variant? flag 0 [0 2]) (pair arg arg) 0))"
    List[Expr[Unit]](
      ml"x",
      ml"Test/key",
      MakeStruct(2)
    ).foreach { arg =>
      assertEquals(
        ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(arg)),
        ml"(if (variant? flag 0 [0 2]) (pair $arg $arg) 0)"
      )
    }
    val fn = ml"(fn [y] (Test/add y 1))"
    assertExpr(
      ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(fn)),
      ml"(if (variant? flag 0 [0 2]) (pair $fn (fn [y_1] (Test/add y_1 1))) 0)"
    )
  }

  test("pushing an argument through a branch copies only its internal binders") {
    val choose = ml"(if true (fn [a] a) (fn [b] b))"
    val arg = ml"(fn [x] {:captures [outer]} [x slot-0])"
    val result = ApplyArgs.inlineApplyArgs(choose, NonEmptyList.one(arg))
    assertExpr(result, ml"(if true $arg (fn [x_1] {:captures [outer]} [x_1 slot-0]))")
    assertEquals(Binders.validate(ml"(let [outer 1] $result)"), Right(()))
  }

  test("inlining a recursive alias retains the reference to the original lambda") {
    val fn = ml"(fn again [n] (if (= n 0) n (again 0)))"
    val alias = ml"(let [f $fn] f)"
    val result = ApplyArgs.inlineApplyArgs(alias, NonEmptyList.one(ml"1"))
    assertExpr(result, ml"(let [f $fn again_1 f] (if (= 1 0) 1 (again_1 0)))")
    assertEquals(Binders.validate(result), Right(()))
  }

  test("inlineApplyArgs leaves a lambda with captures in a loop only where the loop calls it") {
    val closure = ml"(fn [y] {:captures [k]} (Test/add y slot-0))"
    val recursive = ml"(fn go [y] {:captures [k]} (go (Test/add y slot-0)))"

    // Every use is the function of a call, which is reduced where it
    // stands: no closure is created.
    loopsReading(ml"(arg 1)").foreach { lam =>
      assertEquals(
        loopStep(ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(closure))),
        ml"($closure 1)"
      )
    }

    def assertBound(arg: Expr[Unit], read: Expr[Unit])(
        step: Expr[Unit] => Expr[Unit]
    ): Unit =
      loopsReading(read).foreach { lam =>
        ApplyArgs.inlineApplyArgs(lam, NonEmptyList.one(arg)) match {
          case Let(Right(tmp), `arg`, loop) =>
            assertEquals(loopStep(loop), step(Local(tmp)))
          case other => fail(s"expected the closure bound outside the loop, found: $other")
        }
      }

    // Passed on as a value, the closure would be created on every pass.
    assertBound(closure, ml"(consume arg)")(f => ml"(consume $f)")
    // So would a recursive one that is called: reducing its call binds the
    // closure in front of its body.
    assertBound(recursive, ml"(arg 1)")(f => ml"($f 1)")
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
