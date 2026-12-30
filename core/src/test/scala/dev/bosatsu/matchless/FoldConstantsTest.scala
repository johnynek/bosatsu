package dev.bosatsu.matchless

import cats.Eval
import dev.bosatsu.EqCompare.given
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, InlineBenefitModel, Lit, PackageName, Par, Value}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.graph.Toposort
import java.math.BigInteger
import munit.FunSuite
import scala.collection.immutable.SortedMap
import Syntax.ml

class FoldConstantsTest extends FunSuite {
  private val pack = PackageName.parts("Test")
  private val result = Identifier.Name("result")

  private def evaluateClosed(expr: Expr[Unit]): Value =
    ToValue.traverse(List(expr))((_, _, _) => fail("unexpected global")).head.value

  private def optimize(e: Expr[Unit]): Expr[Unit] =
    optimize(e, Nil)

  private def optimize(
      e: Expr[Unit],
      defs: List[(Bindable, Expr[Unit])]
  ): Expr[Unit] = {
    val raw = SortedMap(() -> Map(pack -> ((result -> e) :: defs)))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)
    Par.noParallelism {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.Default)
    }.apply(())(pack).toMap.apply(result)
  }

  test("pruning an inlined selector can bring the caller back under the inline limit") {
    val limit = InlineBenefitModel.MaxCallWeightBudget
    val large = (0 until limit / 2).foldLeft[Expr[Unit]](ml"x") { (arg, _) =>
      ml"(Test/unknown $arg)"
    }
    val select = ml"(fn [ignored] (enum 1 [0 0 0]))"
    val middle = ml"""
      (fn [x]
        (let [tag_value (Test/select x)]
          (case (tag tag_value [0 0 0]) 0 $large 1 x 2 0)))
    """
    val before = PostLoweringCleanup.postLoweringCleanup(
      middle, LocalPassOptions.Default, CleanupPhase.Local
    )
    assert(ExprAnalysis.exprWeight(before) > limit)
    val defs = List(Identifier.Name("middle") -> middle, Identifier.Name("select") -> select)
    // Only the post-inline summary of middle is small enough to publish.
    assertEquals(optimize(ml"(Test/middle 42)", defs), ml"42")
  }

  test("publish a folded value before rewriting its callers in either package") {
    val other = PackageName.parts("Other")
    val code = Identifier.Name("code")
    val offset = Identifier.Name("offset")
    val codeExpr = ml"""(Bosatsu.Predef/char_to_Int (char "😀"))"""
    val offsetExpr = ml"(Bosatsu.Predef/sub Test/code 128500)"
    val caller = ml"""
      (if (let [%0 (Bosatsu.Predef/mul Test/offset 3)
                x (Bosatsu.Predef/add %0 6)]
            (int/< x 42))
          0 1)
    """
    val raw = SortedMap(() -> Map(
      pack -> List(offset -> offsetExpr, code -> codeExpr),
      other -> List(result -> caller)
    ))
    val order = Toposort.sort(List(((), other), ((), pack))) {
      case (_, p) => if (p == other) List(((), pack)) else Nil
    }
    val compiled = Par.noParallelism {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.Default)
    }.apply(())
    assertEquals(compiled(pack).toMap.apply(code), ml"128512")
    assertEquals(compiled(pack).toMap.apply(offset), ml"12")
    assertEquals(compiled(other).toMap.apply(result), ml"1")
    assertEquals(
      PostLoweringCleanup.postLoweringCleanup(
        codeExpr,
        LocalPassOptions.Default,
        CleanupPhase.Local
      ),
      codeExpr
    )
  }

  test("substituting a literal for the last capture closes the lambda") {
    val make = ml"(fn [foo] (fn [x] {:captures [foo]} slot-0))"
    val inlined = ApplyArgs.inlineApplyArgs(make, NonEmptyList.one(ml"42"))
    optimize(inlined) match {
      case Lambda(Nil, None, _, body) => assertEquals(body, ml"42")
      case other => fail(s"expected a capture-free function, found $other")
    }
  }

  test("a captured closed lambda moves into the body, where its call is reduced") {
    val input = ml"""
      (fn [p]
        (let [f (fn [x] (Bosatsu.Predef/add x 1))]
          (Test/flat_map p (fn [a] {:captures [f]} (Test/pure (slot-0 a))))))
    """
    val expected =
      ml"(fn [p] (Test/flat_map p (fn [a] (Test/pure (Bosatsu.Predef/add a 1)))))"
    assertEquals(optimize(input), expected)
  }

  test("a small captured closed lambda is copied to each direct call") {
    val input = ml"""
      (fn [p]
        (let [f (fn [x] (Bosatsu.Predef/add x 1))]
          (Test/use p (fn [a] {:captures [f]} (slot-0 (slot-0 a))))))
    """
    val expected = ml"""
      (fn [p]
        (Test/use p (fn [a] (Bosatsu.Predef/add (Bosatsu.Predef/add a 1) 1))))
    """
    assertEquals(optimize(input), expected)
  }

  // `arg` passed through `calls` calls, which weighs 4 * calls + 1.
  private def nestedOn(arg: String, calls: Int): Expr[Unit] =
    (1 to calls).foldLeft[Expr[Unit]](Local(Identifier.Name(arg))) { (inner, _) =>
      ml"(Test/g $inner 1)"
    }

  // A closed lambda of weight 4 * calls + 2.
  private def nested(calls: Int): Expr[Unit] = {
    val body = nestedOn("x", calls)
    ml"(fn [x] $body)"
  }

  test("a closed lambda of any size moves when that copies nothing") {
    val f = nested(40)
    assert(ExprAnalysis.exprWeight(f) > InlineBenefitModel.MaxCallWeightBudget)
    val input = ml"""
      (fn [p]
        (let [f $f] (Test/use p (fn [a] {:captures [f]} (Test/pair a (slot-0 a))))))
    """
    // the code is in the closure now, and nowhere else
    val moved = nestedOn("a", 40)
    assertEquals(optimize(input), ml"(fn [p] (Test/use p (fn [a] (Test/pair a $moved))))")
  }

  test("a closed lambda that would be copied stays in its slot above the limit") {
    val large = nested(20)
    assertEquals(ExprAnalysis.exprWeight(large), InlineBenefitModel.MaxCallWeightBudget + 2)
    // the body reads the slot twice, so one copy would be new
    val twice = ml"""
      (fn [p]
        (let [f $large] (Test/use p (fn [a] {:captures [f]} (slot-0 (slot-0 a))))))
    """
    assertEquals(optimize(twice), twice)
    // two closures read it once each, so each would need its own
    def shared(f: Expr[Unit]): Expr[Unit] = ml"""
      (fn [p]
        (let [f $f]
          (Test/use
            (fn [a] {:captures [f]} (Test/pair a (slot-0 a)))
            (fn [b] {:captures [f]} (Test/pair (slot-0 b) b)))))
    """
    assertEquals(optimize(shared(large)), shared(large))
    // a reference that is not a capture counts as well
    val passed = ml"""
      (fn [p]
        (let [f $large] (Test/use f (fn [a] {:captures [f]} (Test/pair a (slot-0 a))))))
    """
    assertEquals(optimize(passed), passed)

    // up to the limit it is copied into both closures, and the original goes
    val small = nested(19)
    assertEquals(ExprAnalysis.exprWeight(small), InlineBenefitModel.MaxCallWeightBudget - 2)
    val onA = nestedOn("a", 19)
    val onB = nestedOn("b", 19)
    val expected = ml"""
      (fn [p]
        (Test/use
          (fn [a] (Test/pair a $onA))
          (fn [b] (Test/pair $onB b))))
    """
    assertEquals(optimize(shared(small)), expected)
  }

  test("a closed lambda with two references is called above the limit, not copied") {
    def calls(f: Expr[Unit]): Expr[Unit] =
      ml"(fn [p] (let [f $f] (Test/pair (f p) (f 1))))"

    val large = nested(20)
    assertEquals(optimize(calls(large)), calls(large))
    // with one reference the call is where the code goes
    val once = nestedOn("p", 20)
    assertEquals(optimize(ml"(fn [p] (let [f $large] (f p)))"), ml"(fn [p] $once)")

    // up to the limit each call gets its own copy
    val onP = nestedOn("p", 19)
    val onOne = (1 to 19).foldLeft[Expr[Unit]](ml"1")((inner, _) => ml"(Test/g $inner 1)")
    assertEquals(optimize(calls(nested(19))), ml"(fn [p] (Test/pair $onP $onOne))")
  }

  test("a reference that inlining a call duplicates makes its lambda shared") {
    val large = nested(20)
    // f has one reference until twice is reduced, and two after that
    val input = ml"""
      (fn [p]
        (let [twice (fn [g a] (g (g a)))
              f $large]
          (twice f p)))
    """
    assertEquals(optimize(input), ml"(fn [p] (let [f $large] (f (f p))))")
  }

  test("movesCheaply is free for the only reference read once, and a copy otherwise") {
    def closed(expr: Expr[Unit]): ClosedValue[Unit] =
      ClosedValue.fromExpr(expr).getOrElse(fail(s"expected a closed value: $expr"))

    val small = closed(nested(19))
    val large = closed(nested(20))
    assert(small.movesCheaply(1, false))
    assert(large.movesCheaply(1, false))
    // a second read in the body, or a reference outside it, is a copy
    assert(small.movesCheaply(2, false))
    assert(small.movesCheaply(1, true))
    assert(!large.movesCheaply(2, false))
    assert(!large.movesCheaply(1, true))
    // a constructor is no code
    assert(closed(ml"(make-enum 1 [0 1])").movesCheaply(2, true))
  }

  test("countReads counts captures and stops above the limit") {
    val body = ml"""
      (Test/pair (slot-0 slot-1)
        (fn [b] {:captures [slot-0 slot-0]} (slot-0 (slot-0 (slot-0 b)))))
    """
    // the nested body has its own slots
    assertEquals(ExprTraversal.countReads(body, ClosureSlot(0), 10), 3)
    assertEquals(ExprTraversal.countReads(body, ClosureSlot(1), 10), 1)
    assertEquals(ExprTraversal.countReads(body, ClosureSlot(2), 10), 0)
    assertEquals(ExprTraversal.countReads(body, ClosureSlot(0), 1), 2)
    val x = Identifier.Name("x")
    assertEquals(ExprTraversal.countReads(ml"(Test/pair x (let [y x] %0))", Local(x), 10), 2)
    assertEquals(ExprTraversal.countReads(ml"(Test/pair %0 x)", LocalAnon(0), 10), 1)
  }

  test("a captured closed lambda that is only passed on is bound once in the body") {
    val f = ml"(fn [x] (Bosatsu.Predef/add x 1))"
    val input = ml"""
      (fn [p]
        (let [f $f]
          (Test/use p (fn [a] {:captures [f]} (Test/twice slot-0 slot-0 a)))))
    """
    optimize(input) match {
      case Lambda(Nil, None, _, App(_, NonEmptyList(_, made :: Nil))) =>
        made match {
          case Lambda(Nil, None, NonEmptyList(a, Nil), Let(Left(bound), value, App(_, args))) =>
            // one function value, read twice
            assertEquals(value, f)
            assertEquals(args.toList, List(bound, bound, Local(a)))
          case other => fail(s"expected the lambda bound once in a closed function, found $other")
        }
      case other => fail(s"expected a call of Test/use, found $other")
    }
  }

  test("a closure that only forwards to a captured closed lambda is that lambda") {
    val input = ml"""
      (fn [p]
        (let [f (fn [x] (Bosatsu.Predef/add x 1))]
          (Test/use f (fn [a] {:captures [f]} (slot-0 a)))))
    """
    val expected = ml"""
      (fn [p]
        (let [f (fn [x] (Bosatsu.Predef/add x 1))] (Test/use f f)))
    """
    assertEquals(optimize(input), expected)
  }

  test("a captured constructor with no fields decides a branch in the body") {
    val input = ml"""
      (fn [p]
        (let [mode (enum 1 [0 0])]
          (Test/use p
            (fn [a] {:captures [mode]}
              (if (variant? slot-0 1 [0 0]) (Test/yes a 1) (Test/no a 2))))))
    """
    assertEquals(optimize(input), ml"(fn [p] (Test/use p (fn [a] (Test/yes a 1))))")
  }

  test("a captured constructor becomes a construction where the body calls it") {
    val input = ml"""
      (fn [p]
        (let [some (make-enum 1 [0 1])]
          (Test/flat_map p (fn [a] {:captures [some]} (Test/pure (slot-0 a))))))
    """
    val expected =
      ml"(fn [p] (Test/flat_map p (fn [a] (Test/pure (enum 1 [0 1] a)))))"
    assertEquals(optimize(input), expected)
  }

  test("a constructor called with the wrong number of arguments stays a call") {
    // App(cons, args) is a construction with one argument for each field.
    val input = ml"(fn [a b] (let [some (make-enum 1 [0 1])] (some a b)))"
    assertEquals(optimize(input), input)
  }

  test("a closed lambda reaches a nested closure through the slot that forwarded it") {
    val input = ml"""
      (fn [p]
        (let [f (fn [x y] (Bosatsu.Predef/add x y))]
          (Test/use p
            (fn [a] {:captures [f]}
              (fn [b] {:captures [slot-0 a]} (slot-0 slot-1 b))))))
    """
    val expected = ml"""
      (fn [p]
        (Test/use p
          (fn [a] (fn [b] {:captures [a]} (Bosatsu.Predef/add slot-0 b)))))
    """
    assertEquals(optimize(input), expected)
  }

  test("a closed value and a dynamic capture share a closure, which keeps one slot") {
    val input = ml"""
      (fn [p q]
        (let [f (fn [x] (Bosatsu.Predef/add x 1))]
          (Test/use p (fn [a] {:captures [q f]} (Test/pair slot-0 (slot-1 a))))))
    """
    val expected = ml"""
      (fn [p q]
        (Test/use p
          (fn [a] {:captures [q]} (Test/pair slot-0 (Bosatsu.Predef/add a 1)))))
    """
    assertEquals(optimize(input), expected)
  }

  test("a moved closed value is bound above every anonymous id of the body") {
    val f = ml"(fn [x] [x 1])"
    val closed = ClosedValue.fromExpr(f).getOrElse(fail(s"expected a closed value: $f"))
    val a = Identifier.Name("a")
    // %0 and !1 are taken, and the lambda's own %0 is in another scope
    val body = ml"(let [%0 [a a]] (let-mut [!1] (do (set! !1 %0) (slot-0 !1))))"
    val made = ClosureSlots.fromSlotValues(closed :: Nil, None, NonEmptyList.one(a), body)
    assertEquals(
      made,
      ml"(fn [a] (let [%2 $f] (let [%0 [a a]] (let-mut [!1] (do (set! !1 %0) (%2 !1))))))"
    )

    // The value of the closure is the same with and without its slot.
    val stored = ml"(let [f $f] ((fn [a] {:captures [f]} $body) 7))"
    val seven = Value.VInt(7)
    val expected = Value.Tuple(Value.Tuple(seven, seven), Value.VInt(1))
    assertEquals(evaluateClosed(stored), expected)
    assertEquals(evaluateClosed(optimize(stored)), expected)
  }

  test("a recursive lambda and a constructed value stay in their slots") {
    val recursive = ml"""
      (fn [p]
        (let [f (fn loop [x] (loop x))]
          (Test/use p (fn [a] {:captures [f]} (Test/pair a (slot-0 a))))))
    """
    assertEquals(optimize(recursive), recursive)

    val boxed = ml"""
      (fn [p]
        (let [some (enum 1 [0 1] 42)]
          (Test/use p (fn [a] {:captures [some]} (Test/pair a slot-0)))))
    """
    assertEquals(optimize(boxed), boxed)
  }

  test("a folded middle capture is resolved before the lambda argument shadows it") {
    val input = ml"""
      (fn [a b]
        (let [foo (Bosatsu.Predef/add 40 2)]
          (fn [foo] {:captures [a foo b]} [slot-0 slot-1 slot-2 foo slot-1])))
    """
    val expected = ml"(fn [a b] (fn [foo] {:captures [a b]} [slot-0 42 slot-1 foo 42]))"
    assertEquals(optimize(input), expected)
  }

  test("a forwarded literal and the inner slot with the same index have distinct scopes") {
    val input = ml"""
      (fn [a]
        (let [foo 42]
          (fn [x] {:captures [foo a]}
            (fn [y] {:captures [slot-1 x slot-0]} [slot-0 slot-1 slot-2 y]))))
    """
    val expected = ml"""
      (fn [a]
        (fn [x] {:captures [a]}
          (fn [y] {:captures [slot-0 x]} [slot-0 slot-1 42 y])))
    """
    assertEquals(optimize(input), expected)
  }

  test("an anonymous Int64 capture can decide a condition in a returned function") {
    val input = ml"""
      (let [%0 (i64 42)]
        (fn [x] {:captures [%0]} (if (i64/= slot-0 (i64 42)) 7 x)))
    """
    assertEquals(optimize(input), ml"(fn [x] 7)")
  }

  test("static substitution exposes a branch before dynamic slots are compacted") {
    // The example in ClosureSlots. Building the lambda substitutes 42 and
    // renumbers b, but both branches still refer to dynamic captures.
    val fn = ml"(fn [x] {:captures [a 42 b]} (if (int/= slot-1 42) slot-2 slot-0))"
    assertEquals(fn, ml"(fn [x] {:captures [a b]} (if (int/= 42 42) slot-1 slot-0))")

    // Once the branch folds, only b needs a slot.
    assertEquals(
      optimize(ml"(fn [a b] $fn)"),
      ml"(fn [a b] (fn [x] {:captures [b]} slot-0))"
    )
  }

  test("folding a condition drops the last dynamic capture of a returned function") {
    val input = ml"""
      (fn [a]
        (let [foo (Bosatsu.Predef/add 40 2)]
          (fn [x] {:captures [foo a]} (if (int/= slot-0 42) 7 slot-1))))
    """
    assertEquals(optimize(input), ml"(fn [a] (fn [x] 7))")
  }

  test("a slot used only by a nested capture survives removal of repeated and unused slots") {
    val input = ml"""
      (fn [a b c]
        (fn [x] {:captures [a b a c]}
          [slot-2 (fn [y] {:captures [slot-3 slot-0]} [slot-0 slot-1 y])]))
    """
    val expected = ml"""
      (fn [a b c]
        (fn [x] {:captures [a c]}
          [slot-0 (fn [y] {:captures [slot-1 slot-0]} [slot-0 slot-1 y])]))
    """
    assertEquals(optimize(input), expected)
  }

  test("an unknown argument hides the outer constant before capture") {
    val fn = ml"(fn [foo] (fn [x] {:captures [foo]} [x slot-0]))"
    assertEquals(optimize(ml"(let [foo 42] $fn)"), fn)
  }

  test("forwarded slots keep their values when each lambda reuses an outer name") {
    val make = ml"""
      (fn [x y]
        (let [%0 y tag 42]
          (fn [x] {:captures [x %0 tag x]}
            (let [%0 x]
              (fn [tag] {:captures [slot-1 %0 slot-2 slot-0 slot-3]}
                [slot-3 slot-0 slot-2 slot-4 slot-1 tag])))))
    """
    // The second x shadows the first, %0 is rebound, and the two
    // occurrences of the outer x can merge only within the same frame.
    val args = NonEmptyList.of(ml"11", ml"22")
    val calls = List(
      ml"($make 11 22)",
      ml"(${optimize(make)} 11 22)",
      optimize(ApplyArgs.applyArgs(make, args)),
      optimize(ApplyArgs.inlineApplyArgs(make, args))
    )
    val expected = evaluateClosed(ml"[11 22 42 11 33 44]")
    calls.foreach { call =>
      assertEquals(evaluateClosed(ml"(($call 33) 44)"), expected, call.toString)
    }
  }

  test("predicate lets shadow constants only inside the predicate") {
    val fn = ml"""
      (fn [a b]
        (let [x 11 %0 12]
          (if (let [saved x %1 %0 x a %0 b
                    g (fn [x] {:captures [x %0 saved %1]}
                        (if (and (int/= slot-0 9) (int/= slot-1 10)) slot-2 slot-3))
                    n (g 99)]
                (int/= n 11))
            [x %0 1] [x %0 0])))
    """
    val optimized = optimize(fn)
    for {
      a <- List(9, 11)
      b <- List(10, 12)
    } {
      val args = NonEmptyList.of(Value.VInt(a), Value.VInt(b))
      val expected = if (a == 9 && b == 10) ml"[11 12 1]" else ml"[11 12 0]"
      List(fn, optimized).foreach { expr =>
        assertEquals(evaluateClosed(expr).applyAll(args), evaluateClosed(expected))
      }
    }
  }

  test("a saved global, the shadowing local and a recursive callback stay distinct") {
    val fn = ml"""
      (fn loop [flag f]
        (if flag
          (let [saved loop loop f]
            (fn loop [n] {:captures [loop saved]}
              (if (int/= n 0)
                (let [next (slot-1 false slot-0)] (next 17))
                (loop 0))))
          f))
    """
    List(fn, optimize(fn)).foreach { expr =>
      // Resolving the rewritten Test/result must return this same function.
      lazy val self: Eval[Value] = ToValue.traverse(List(expr)) { (_, p, n) =>
        assertEquals(p, pack)
        assertEquals(n, result: Identifier)
        Eval.defer(self)
      }.head
      val callback = self.value.applyAll(NonEmptyList.of(Value.True, Value.FnValue.identity))
      assertEquals(callback.applyAll(NonEmptyList.one(Value.VInt(1))), Value.VInt(17))
    }
  }

  test("a discarded capture writes between snapshots before a shadowing argument runs") {
    val fn = ml"""
      (fn [v]
        (let-mut [!0]
          (do (set! !0 v)
            (let [%0 42
                  f (fn [v] {:captures [!0 %0 (do (set! !0 12) 0) !0]}
                      (let [%0 v]
                        (let-mut [!0]
                          (do (set! !0 %0) [slot-0 slot-1 slot-3 !0]))))]
              (f (do (set! !0 13) !0))))))
    """
    val expected = evaluateClosed(ml"[11 42 12 13]")
    List(fn, optimize(fn)).foreach { expr =>
      assertEquals(evaluateClosed(ml"($expr 11)"), expected)
    }
  }

  test("a scoped global alias is read inside a returned lambda") {
    val input = ml"(let [foo Other/value] (fn [x] {:captures [foo]} [x slot-0]))"
    assertEquals(optimize(input), ml"(fn [x] [x Other/value])")
  }

  test("only nested references to the top-level recursive binder become globals") {
    val input = ml"""
      (fn loop [a]
        (if a (loop false)
          (fn [x] {:captures [a loop]}
            (fn [y] {:captures [slot-1 x slot-0]} (slot-0 [slot-2 slot-1 y])))))
    """
    val expected = ml"""
      (fn loop [a]
        (if a (loop false)
          (fn [x] {:captures [a]}
            (fn [y] {:captures [x slot-0]} (Test/result [slot-1 slot-0 y])))))
    """
    assertEquals(optimize(input), expected)
  }

  test("an alias of the top-level function survives shadowing before capture") {
    val input = ml"""
      (fn loop [a]
        (let [saved loop loop a]
          (fn [x] {:captures [saved loop]} (slot-0 [x slot-1]))))
    """
    val expected = ml"""
      (fn loop [a]
        (let [loop a] (fn [x] {:captures [loop]} (Test/result [x slot-0]))))
    """
    assertEquals(optimize(input), expected)
  }

  test("a local recursive function must retain its own environment") {
    val input = ml"""
      (fn [a]
        (fn loop [b] {:captures [a]}
          (fn [c] {:captures [loop slot-0]} (slot-0 [c slot-1]))))
    """
    assertEquals(optimize(input), input)
  }

  test("a let hides a top-level recursive binder only in its continuation") {
    val input = ml"""
      (fn loop [a]
        (let [loop (a loop)]
          (fn [x] {:captures [loop]} (slot-0 [x x]))))
    """
    assertEquals(optimize(input), input)
  }

  test("selecting a closure with a folded condition runs its capture once") {
    val program = ml"""
      (let-mut [!0]
        (do (set! !0 0)
          ((let [f (fn [x] {:captures [(do (set! !0 (if (= !0 0) 1 2)) !0)]} slot-0)]
             (if (let [n (Bosatsu.Predef/add 1 2)] (int/= n 3)) f (fn [x] 9)))
           nil)))
    """
    assertEquals(evaluateClosed(optimize(program)), Value.VInt(1))
  }

  test("a discarded closure's capture runs before the selected function's argument") {
    val program = ml"""
      (let-mut [!0]
        (let [res ((let [f (fn [u] {:captures [(do (set! !0 1) 1)]} slot-0)]
                     (if (let [n (Bosatsu.Predef/add 1 2)] (int/= n 3))
                       (fn [x] x) f))
                   (do (set! !0 2) 2))]
          !0))
    """
    assertEquals(evaluateClosed(optimize(program)), Value.VInt(2))
  }

  private def checkPreservesOne(program: Expr[Unit]): Unit = {
    assertEquals(evaluateClosed(program), Value.VInt(1))
    assertEquals(evaluateClosed(optimize(program)), Value.VInt(1))
  }

  test("nested inlining cannot shadow the caller's capture temporary") {
    // Let lowering choose the temporary that carries 1 into k. The inner
    // call must still return x even when its first argument evaluates to 2.
    val outer = ml"(fn [u] {:captures [1 k]} (slot-1 slot-0))"
    val call = ApplyArgs.applyArgs(outer, NonEmptyList.one(ml"nil"))
    checkPreservesOne(ml"""
      (let [k (fn [x]
                (let-mut [!0]
                  (do (set! !0 2)
                    ((if (= !0 2) (fn [a b] b) (fn [a b] a)) !0 x))))]
        $call)
    """)
  }

  test("callee selection precedes an argument write") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 0)
          ((if (= !0 0) (fn [x] 1) (fn [x] 2))
           (do (set! !0 1) nil))))
    """)
  }

  test("callee writes precede an argument read") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 0)
          ((do (set! !0 1) (fn [x] x)) !0)))
    """)
  }

  test("a returned closure snapshots a mutable read before a later write") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 1)
          ((let [f (fn [x] {:captures [!0]} slot-0)]
             (do (set! !0 2) f))
           nil)))
    """)
  }

  test("a returned closure snapshots a projection of a mutable read") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 [1 2])
          ((let [f (fn [x] {:captures [(get-struct !0 0 2)]} slot-0)]
             (do (set! !0 [2 3]) f))
           nil)))
    """)
  }

  test("selecting a closure under a shadowing let keeps its original local") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 2)
          (let [a 1]
            ((let [f (fn [x] {:captures [a]} slot-0)
                   a !0]
               (if (= a 2) f (fn [x] 9)))
             nil))))
    """)
  }

  test("folding away the last use of a closure preserves its capture write") {
    // A skipped capture leaves the cell at zero. Repeating it sets the cell to two.
    val program = ml"""
      (let-mut [!0]
        (do (set! !0 0)
          (let [f (fn [x] {:captures [(do (set! !0 (if (= !0 0) 1 2)) 2)]} slot-0)
                p (if (let [n (Bosatsu.Predef/add 1 2)] (int/= n 3))
                       [!0 (fn [x] x)]
                       [!0 f])]
            (get-struct p 0 2))))
    """
    assertEquals(evaluateClosed(optimize(program)), Value.VInt(1))
  }

  test("a closure captures a mutable value before the write at its call site") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 1)
          (let [f (fn [x] {:captures [!0]} slot-0)]
            (do (set! !0 2) (f nil)))))
    """)
  }

  test("calling a closure twice does not repeat its capture write") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 0)
          (let [f (fn [x] {:captures [(do (set! !0 (if (= !0 0) 1 2)) 4)]} slot-0)
                pair [(f nil) (f nil)]]
            !0)))
    """)
  }

  test("a known closure keeps its capture across a shadowing let") {
    checkPreservesOne(ml"""
      (let [a 1 f (fn [x] {:captures [a]} slot-0)]
        (let [a 2] (f nil)))
    """)
  }

  test("a boolean let drops an unused pure call") {
    val input = ml"(fn [x] (if (let [f (Test/make x)] x) 1 0))"
    assertEquals(optimize(input), ml"(fn [x] (if x 1 0))")
  }

  test("a boolean let evaluates a closure capture even when its binding is unused") {
    checkPreservesOne(ml"""
      (let-mut [!0]
        (do (set! !0 0)
          (if (let [%0 (fn [x] {:captures [(do (set! !0 1) 2)]} slot-0)]
                (= !0 1))
              !0 0)))
    """)
  }

  test("folding a leaf and projecting a subtree preserves sharing and the value") {
    def tree(leaf: Expr[Unit], projection: Expr[Unit]): Expr[Unit] = ml"""
      (let [a (enum 0 [1 2] $leaf)
            %0 (enum 1 [1 2] a a)
            b (enum 1 [1 2] %0 %0)
            %1 (enum 1 [1 2] b b)
            c (enum 1 [1 2] %1 %1)
            pair [c a]
            node (enum 1 [1 2] a c)]
        $projection)
    """
    val expected = evaluateClosed(tree(ml"65", ml"c"))
    val code = ml"""(Bosatsu.Predef/char_to_Int (char "A"))"""
    List(ml"(get-struct pair 0 2)", ml"(get-enum node 1 1 [1 2])").foreach { field =>
      val input = tree(code, field)
      val folded = SimplifyKnownConditions.simplifyKnownConditions(
        input,
        CleanupPhase.AfterGlobalInlining
      )
      assertEquals(evaluateClosed(folded), expected)
      assert(ExprAnalysis.exprWeight(folded) <= ExprAnalysis.exprWeight(input), field)
      assertEquals(evaluateClosed(optimize(input)), expected)
    }

    // The analysis still sees through the projection to decide the tag.
    val check = ml"(if (variant? (get-struct pair 0 2) 1 [1 2]) 1 0)"
    assertEquals(optimize(tree(code, check)), ml"1")
  }

  test("an inlined Int64 operator wraps and selects the signed comparison branch") {
    val add = Identifier.Name("plus")
    val wrapper = ml"(fn [a b] (Bosatsu.Num.Int64/add_Int64 a b))"
    val caller = ml"""
      (let [one (Bosatsu.Num.Int64/int_low_bits_to_Int64 1)
            sum (Test/plus Bosatsu.Num.Int64/max_value_Int64 one)]
        (if (i64/< sum (i64 0))
          (Bosatsu.Num.Int64/int64_to_Int sum)
          0))
    """
    assertEquals(optimize(caller, List(add -> wrapper)), ml"-9223372036854775808")
  }

  test("fold through both Int64 conversions and decide an Option tag") {
    val power = ml"(Bosatsu.Predef/shift_left_Int 1 63)"
    val checked = ml"""
      (let [x (Bosatsu.Num.Int64/int_to_Int64 $power)]
        (if (variant? x 1 [0 1]) 1 0))
    """
    assertEquals(optimize(checked), ml"0")
    val wrapped = ml"""
      (let [x (Bosatsu.Num.Int64/int_low_bits_to_Int64 $power)
            y (Bosatsu.Num.Int64/mul_Int64 x (i64 -1))
            z (Bosatsu.Num.Int64/sub_Int64 y (i64 1))]
        (if (i64/= z Bosatsu.Num.Int64/max_value_Int64) 1 0))
    """
    assertEquals(optimize(wrapped), ml"1")
  }

  test("an Int comparison sees the converted result of Int64 arithmetic") {
    val caller = ml"""
      (let [opt (Bosatsu.Num.Int64/int_to_Int64 (Bosatsu.Predef/sub 7 5))]
        (if (variant? opt 1 [0 1])
          (if (let [x (get-enum opt 1 0 [0 1])
                    sum (Bosatsu.Num.Int64/add_Int64 x (i64 3))
                    n (Bosatsu.Num.Int64/int64_to_Int sum)]
                (int/= n 5))
            42 0)
          -1))
    """
    assertEquals(optimize(caller), ml"42")
  }

  test("Int arithmetic stays exact, with floor division and total zero divisors") {
    assertEquals(
      optimize(ml"(Bosatsu.Predef/mul 9223372036854775808N 2)"),
      ml"18446744073709551616N"
    )
    assertEquals(optimize(ml"(Bosatsu.Predef/div -5 3)"), ml"-2")
    assertEquals(optimize(ml"(Bosatsu.Predef/mod_Int 5 -3)"), ml"-1")
    assertEquals(optimize(ml"(Bosatsu.Predef/divmod -5 0)"), ml"[0 -5]")
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/div_Int64 Bosatsu.Num.Int64/min_value_Int64 (i64 -1))"),
      ml"(i64 -9223372036854775808)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/mod_Int64 (i64 -5) (i64 0))"),
      ml"(i64 -5)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/div_Int64 (i64 5) (i64 -3))"),
      ml"(i64 -2)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/mod_Int64 (i64 5) (i64 -3))"),
      ml"(i64 -1)"
    )
  }

  test("shifts check the count before narrowing and bound the size of Int results") {
    assertEquals(optimize(ml"(Bosatsu.Predef/shift_right_Int 3 -2)"), ml"12")
    assertEquals(optimize(ml"(Bosatsu.Predef/shift_left_Int -7 -1)"), ml"-4")
    assertEquals(
      optimize(ml"(Bosatsu.Predef/shift_left_Int 1 1023)"),
      Literal(Lit(BigInteger.ONE.shiftLeft(1023)))
    )
    val large = Literal(Lit(BigInteger.ONE.shiftLeft(3000)))
    val min = Literal(Lit(BigInteger.ONE.shiftLeft(4096).negate()))
    List(
      ml"(Bosatsu.Predef/divmod $min -1)",
      ml"(Bosatsu.Predef/shift_left_Int 1 1024)",
      ml"(Bosatsu.Predef/shift_right_Int 1 -1024)",
      ml"(Bosatsu.Predef/shift_left_Int 1 18446744073709551617N)",
      ml"(Bosatsu.Predef/mul $large $large)"
    ).foreach(e => assertEquals(optimize(e), e))
  }

  test("Int64 shift counts do not wrap modulo 64") {
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_left_Int64 (i64 1) (i64 64))"),
      ml"(i64 0)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_right_Int64 (i64 -1) (i64 65))"),
      ml"(i64 -1)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_right_unsigned_Int64 (i64 -1) (i64 1))"),
      ml"(i64 9223372036854775807)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_left_Int64 (i64 -4) (i64 -9223372036854775808))"),
      ml"(i64 -1)"
    )
  }

  test("unknown, mutable, effectful and unrelated operands stay at runtime") {
    List(
      ml"(Bosatsu.Predef/mul x 0)",
      ml"(Bosatsu.Predef/sub !0 2)",
      ml"(Bosatsu.Predef/add (do (set! !0 1) 2) 3)",
      ml"(Other/add 1 2)",
      ml"(Other/add_Int64 (i64 2) (i64 3))",
      ml"(Other/int64_to_Int (i64 3))",
      ml"(Bosatsu.Num.Int64/shift_left_Int64 (i64 1) 2)",
      ml"(Bosatsu.Predef/add 1)",
      ml"(Bosatsu.Predef/add 1 2 3)",
      ml"""(Bosatsu.Predef/char_to_Int "a")"""
    ).foreach(e => assertEquals(optimize(e), e))
    val shadowed = ml"(let [x 1] (fn [x] (Bosatsu.Predef/add x 2)))"
    assertEquals(optimize(shadowed), ml"(fn [x] (Bosatsu.Predef/add x 2))")
  }
}
