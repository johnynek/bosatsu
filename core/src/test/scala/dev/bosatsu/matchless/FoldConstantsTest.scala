package dev.bosatsu.matchless

import cats.Eval
import dev.bosatsu.EqCompare.given
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, InlineBenefitModel, Lit, PackageName, Par, PredefImpl, Value}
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

  test("stable anonymous ids survive cleanup and global publication until product splitting") {
    val input = ml"""
      (let-mut [!12]
        (do (set! !12 7) (let [%3 [!12 2]] (get-struct %3 0 2))))
    """
    // The first round removes the guard. Later rounds have no work left.
    CleanupPhase.values.foreach { phase =>
      def clean(e: Expr[Unit]): Expr[Unit] =
        PostLoweringCleanup.postLoweringCleanup(e, LocalPassOptions.Default, phase)

      val once = clean(ml"(if true $input 0)")
      assertEquals(once, input)
      assertEquals(clean(once), once)
    }
    val published = optimize(input)
    assertEquals(published, input)
    val split = SplitProducts.plan(published).expr
    assertEquals(Binders.validate(split), Right(()))
    assertEquals(split, ml"(let-mut [!12] (do (set! !12 7) (let [%13 !12 %14 2] %13)))")
    assertEquals(evaluateClosed(split), evaluateClosed(input))
  }

  test("cleanup keeps existing names at an alpha fixed point and in a cycle") {
    val original = ml"(let [answer (f x)] (g answer))"
    val renamed = ml"(let [%5 (f x)] (g %5))"
    val expanded = ml"(if true $original 0)"
    val reduced = ml"(g (f x))"

    // The iterator runs out if cleanup asks for one more round.
    def run(rounds: Expr[Unit]*): Expr[Unit] = {
      val steps = rounds.iterator
      PostLoweringCleanup.iterate(original)(_ => steps.next())
    }

    assertEquals(run(renamed), original)
    assertEquals(run(expanded, renamed), original)
    assertEquals(run(reduced, renamed), reduced)
  }

  test("constructor reuse skips occupied ids when allocation wraps") {
    val input = ml"""
      (let [%-9223372036854775808 42 %9223372036854775807 7]
        [[%9223372036854775807 3] [%9223372036854775807 3] %-9223372036854775808])
    """
    val reused = ReuseConstructors.reuseConstructors(input)
    assertEquals(Binders.validate(reused), Right(()))
    assertEquals(evaluateClosed(reused), evaluateClosed(input))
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

  // From here to the callback wrapper the captured function has captures
  // of its own, so it is a CalledLambda where the ones above are closed.

  test("a closure that only calls a captured lambda takes the captures of that lambda") {
    val input = ml"""
      (fn [p k]
        (let [f (fn [x] {:captures [k]} (Bosatsu.Predef/add x slot-0))]
          (Test/flat_map p (fn [a] {:captures [f]} (Test/pure (slot-0 a))))))
    """
    val expected = ml"""
      (fn [p k]
        (Test/flat_map p
          (fn [a] {:captures [k]} (Test/pure (Bosatsu.Predef/add a slot-0)))))
    """
    assertEquals(optimize(input), expected)
  }

  test("the captures of a moved lambda follow the ones that stay, and repeats share a slot") {
    // The closure of my_foldl, with a capture of its own before the function.
    val input = ml"""
      (fn [ary k q]
        (let [f (fn [acc x] {:captures [k q]} (Test/g acc x slot-0 slot-1))]
          (Test/foldl_idx ary 0
            (fn [acc x i] {:captures [q f]} (Test/h slot-0 (slot-1 acc x))))))
    """
    val expected = ml"""
      (fn [ary k q]
        (Test/foldl_idx ary 0
          (fn [acc x i] {:captures [q k]} (Test/h slot-0 (Test/g acc x slot-1 slot-0)))))
    """
    assertEquals(optimize(input), expected)
  }

  // `arg` and `last` passed to Test/g, and the result through calls - 1
  // more calls: 4 * calls + 1 when both are atoms.
  private def nestedWith(arg: Expr[Unit], last: Expr[Unit], calls: Int): Expr[Unit] =
    (2 to calls).foldLeft[Expr[Unit]](ml"(Test/g $arg $last)") { (inner, _) =>
      ml"(Test/g $inner 1)"
    }

  // A lambda that captures k, of weight 4 * calls + 3.
  private def capturing(calls: Int): Expr[Unit] = {
    val body = nestedWith(ml"x", ClosureSlot(0), calls)
    ml"(fn [x] {:captures [k]} $body)"
  }

  test("a lambda with captures of any size moves when that copies nothing") {
    val f = capturing(40)
    assert(ExprAnalysis.exprWeight(f) > InlineBenefitModel.MaxCallWeightBudget)
    val input = ml"""
      (fn [p k]
        (let [f $f] (Test/use p (fn [a] {:captures [f]} (Test/pair a (slot-0 a))))))
    """
    // the code is in the closure now, and nowhere else
    val moved = nestedWith(ml"a", ClosureSlot(0), 40)
    assertEquals(
      optimize(input),
      ml"(fn [p k] (Test/use p (fn [a] {:captures [k]} (Test/pair a $moved))))"
    )
  }

  test("a lambda with captures that would be copied stays in its slot above the limit") {
    val large = capturing(20)
    assertEquals(ExprAnalysis.exprWeight(large), InlineBenefitModel.MaxCallWeightBudget + 3)
    // the body calls the slot twice, so one copy would be new
    def twice(f: Expr[Unit]): Expr[Unit] = ml"""
      (fn [p k]
        (let [f $f] (Test/use p (fn [a] {:captures [f]} (slot-0 (slot-0 a))))))
    """
    assertEquals(optimize(twice(large)), twice(large))
    // two closures call it once each, so each would need its own
    def shared(f: Expr[Unit]): Expr[Unit] = ml"""
      (fn [p k]
        (let [f $f]
          (Test/use
            (fn [a] {:captures [f]} (Test/pair a (slot-0 a)))
            (fn [b] {:captures [f]} (Test/pair (slot-0 b) b)))))
    """
    assertEquals(optimize(shared(large)), shared(large))
    // a reference that is not a capture counts as well
    def passed(f: Expr[Unit]): Expr[Unit] = ml"""
      (fn [p k]
        (let [f $f] (Test/use f (fn [a] {:captures [f]} (Test/pair a (slot-0 a))))))
    """
    assertEquals(optimize(passed(large)), passed(large))

    // up to the limit each call gets a copy, and each closure the capture
    val small = capturing(19)
    assertEquals(ExprAnalysis.exprWeight(small), InlineBenefitModel.MaxCallWeightBudget - 1)
    val onA = nestedWith(ml"a", ClosureSlot(0), 19)
    val onB = nestedWith(ml"b", ClosureSlot(0), 19)
    val onOnA = nestedWith(onA, ClosureSlot(0), 19)
    assertEquals(
      optimize(twice(small)),
      ml"(fn [p k] (Test/use p (fn [a] {:captures [k]} $onOnA)))"
    )
    assertEquals(
      optimize(shared(small)),
      ml"""
        (fn [p k]
          (Test/use
            (fn [a] {:captures [k]} (Test/pair a $onA))
            (fn [b] {:captures [k]} (Test/pair $onB b))))
      """
    )
    // the reference that is not a call keeps the function it names
    assertEquals(
      optimize(passed(small)),
      ml"""
        (fn [p k]
          (let [f $small] (Test/use f (fn [a] {:captures [k]} (Test/pair a $onA)))))
      """
    )
  }

  test("a call of a local lambda with captures is reduced under the same limits") {
    def calls(f: Expr[Unit]): Expr[Unit] =
      ml"(fn [p k] (let [f $f] (Test/pair (f p) (f 1))))"

    val large = capturing(20)
    assertEquals(optimize(calls(large)), calls(large))
    // with one reference the call is where the code goes, and the function
    // is never created
    val once = nestedWith(ml"p", ml"k", 20)
    assertEquals(optimize(ml"(fn [p k] (let [f $large] (f p)))"), ml"(fn [p k] $once)")

    // up to the limit each call gets its own copy
    val onP = nestedWith(ml"p", ml"k", 19)
    val onOne = nestedWith(ml"1", ml"k", 19)
    assertEquals(optimize(calls(capturing(19))), ml"(fn [p k] (Test/pair $onP $onOne))")

    // A call with the wrong number of arguments is not a call of the body.
    val wrong = ml"(fn [p k] (let [f $large] (f p p)))"
    assertEquals(optimize(wrong), wrong)
  }

  private def countLambdas(expr: Expr[Unit]): Int =
    ExprTraversal.foldNodes(expr, 0) {
      case (count, _: Lambda[?]) => count + 1
      case (count, _)            => count
    }

  test("a lambda bound outside a loop and called inside it is not created at all") {
    // Three rounds of acc = f(acc), from 0.
    val program = ml"""
      (fn [k]
        (let [f (fn [x] {:captures [k]} [x slot-0])]
          (let-mut [!0 !1]
            (do (set! !0 3) (set! !1 0)
                (while (nat/succ? !0)
                  (do (set! !1 (f !1)) (set! !0 (nat/prev !0)) nil))
                !1))))
    """
    val optimized = optimize(program)
    // only the function of k is left: the loop runs the body of f in place
    assertEquals(countLambdas(optimized), 1, optimized.toString)
    val seven = NonEmptyList.one(Value.VInt(7))
    val expected = evaluateClosed(ml"[[[0 7] 7] 7]")
    assertEquals(evaluateClosed(program).applyAll(seven), expected)
    assertEquals(evaluateClosed(optimized).applyAll(seven), expected)
  }

  test("a closure created on each round of a loop takes a lambda bound outside it") {
    def program(f: Expr[Unit]): Expr[Unit] = ml"""
      (fn [k]
        (let [f $f]
          (let-mut [!0 !1]
            (do (set! !0 3)
                (set! !1 (enum 0 [0 2]))
                (while (nat/succ? !0)
                  (let [n !0 rest !1]
                    (do (set! !1 (enum 1 [0 2] (fn [a] {:captures [n f]} [slot-0 (slot-1 a)]) rest))
                        (set! !0 (nat/prev n))
                        nil)))
                !1))))
    """
    val small = ml"(fn [x] {:captures [k]} [x slot-0])"
    val optimized = optimize(program(small))
    // One closure a round, as before, which now holds n and k. The lambda
    // is no longer created: the closure was the one reference to it, and a
    // loop makes more closures, not more references.
    optimized match {
      case Lambda(Nil, None, _, body) =>
        val made = ExprTraversal.foldNodes(body, List.empty[Lambda[Unit]]) {
          case (acc, lam: Lambda[Unit]) => lam :: acc
          case (acc, _)                 => acc
        }
        made match {
          case Lambda(captures, None, _, _) :: Nil =>
            assertEquals(
              captures,
              List[Capture](Local(Identifier.Name("n")), Local(Identifier.Name("k")))
            )
          case other => fail(s"expected one closure in the loop, found: $other")
        }
      case other => fail(s"expected a function of k, found: $other")
    }

    val seven = NonEmptyList.one(Value.VInt(7))
    def run(expr: Expr[Unit]): List[Value] =
      Value.VList.unapply(evaluateClosed(expr).applyAll(seven)).get.map { made =>
        made.applyAll(NonEmptyList.one(Value.VInt(9)))
      }
    val expected = List(1, 2, 3).map { n =>
      Value.Tuple(Value.VInt(n), Value.Tuple(Value.VInt(9), Value.VInt(7)))
    }
    assertEquals(run(program(small)), expected)
    assertEquals(run(optimized), expected)

    // The move copies no code, so the size of the lambda does not matter.
    val large = capturing(20)
    val moved = optimize(program(large))
    assertEquals(countLambdas(moved), 2, moved.toString)
    assertEquals(
      ExprAnalysis.exprWeight(moved) < ExprAnalysis.exprWeight(program(large)),
      true
    )
  }

  test("a recursive lambda with captures stays in its slot and stays a call") {
    val captured = ml"""
      (fn [p k]
        (let [f (fn loop [x] {:captures [k]} (loop (Test/g x slot-0)))]
          (Test/use p (fn [a] {:captures [f]} (Test/pair a (slot-0 a))))))
    """
    assertEquals(optimize(captured), captured)

    val called = ml"""
      (fn [p k]
        (let [f (fn loop [x] {:captures [k]} (loop (Test/g x slot-0)))]
          (Test/pair (f p) (f k))))
    """
    assertEquals(optimize(called), called)
  }

  test("a lambda stays in its slot where a binder has shadowed one of its captures") {
    val seven = NonEmptyList.one(Value.VInt(7))
    val five = NonEmptyList.one(Value.VInt(5))
    def run(expr: Expr[Unit]): Value =
      evaluateClosed(expr).applyAll(seven).applyAll(five)

    // Where the closure is created, the name that f captured means another
    // value. The closure cannot store that name for f.
    val named = ml"""
      (fn [k]
        (let [f (fn [x] {:captures [k]} [x slot-0])]
          (let [k [k k]]
            (fn [a] {:captures [f k]} [slot-1 (slot-0 a)]))))
    """
    assertEquals(optimize(named), named)
    assertEquals(run(named), evaluateClosed(ml"[[7 7] [5 7]]"))

    // the binder of the lambda itself
    val self = ml"""
      (fn [k]
        (let [f [k k]]
          (let [f (fn [x] {:captures [f]} [x slot-0])]
            (fn [a] {:captures [f]} [a (slot-0 a)]))))
    """
    assertEquals(optimize(self), self)
    assertEquals(run(self), evaluateClosed(ml"[5 [5 [7 7]]]"))

    // An anonymous local is shadowed in the same way.
    val anon = ml"""
      (fn [k]
        (let [%0 [k 1]
              f (fn [x] {:captures [%0]} [x slot-0])]
          (let [%0 [k 2]]
            (fn [a] {:captures [f %0]} [slot-1 (slot-0 a)]))))
    """
    val expected = evaluateClosed(ml"[[7 2] [5 [7 1]]]")
    assertEquals(run(anon), expected)
    val simplified = SimplifyKnownConditions.simplifyKnownConditions(anon, CleanupPhase.Local)
    assertEquals(countLambdas(simplified), 3, simplified.toString)
    assertEquals(run(simplified), expected)
    // Cleanup respects shadowing in hand-written fragments. Lowering
    // gives the two binders distinct ids, so the lambda can then move.
    val shadowed = optimize(anon)
    assertEquals(shadowed, anon)
    assertEquals(run(shadowed), expected)
    val cleaned = optimize(Binders.uniquify(anon))
    assertEquals(Binders.validate(cleaned), Right(()))
    assertEquals(countLambdas(cleaned), 2, cleaned.toString)
    assertEquals(run(cleaned), expected)
  }

  test("a direct call is not reduced where a binder has shadowed a capture of the lambda") {
    val program = ml"""
      (fn [k]
        (let [f (fn [x] {:captures [k]} [x slot-0])]
          (let [k [k k]]
            [k (f 5)])))
    """
    assertEquals(optimize(program), program)
    val seven = NonEmptyList.one(Value.VInt(7))
    assertEquals(evaluateClosed(program).applyAll(seven), evaluateClosed(ml"[[7 7] [5 7]]"))

    // Reducing a call of the closure writes its captures where the body
    // read the slots, so f is called under the second k.
    val throughClosure = ml"""
      (fn [k]
        (let [f (fn [x] {:captures [k]} [x slot-0])]
          (let [k [k k]]
            ((fn [a] {:captures [f k]} [slot-1 (slot-0 a)]) 5))))
    """
    val optimized = optimize(throughClosure)
    assertEquals(optimized, program)
    assertEquals(
      evaluateClosed(throughClosure).applyAll(seven),
      evaluateClosed(ml"[[7 7] [5 7]]")
    )
  }

  test("a moved lambda reads its captures from slots, whatever the closure calls its arguments") {
    // The parameter k of the closure hides the k that f captured, but only
    // by name. The closure stores that value when it is created.
    val input = ml"""
      (fn [k]
        (let [f (fn [x] {:captures [k]} [x slot-0])]
          (fn [k] {:captures [f]} [k (slot-0 k)])))
    """
    val expected = ml"(fn [k] (fn [k] {:captures [k]} [k [k slot-0]]))"
    assertEquals(optimize(input), expected)
    val seven = NonEmptyList.one(Value.VInt(7))
    val five = NonEmptyList.one(Value.VInt(5))
    List(input, expected).foreach { expr =>
      assertEquals(
        evaluateClosed(expr).applyAll(seven).applyAll(five),
        evaluateClosed(ml"[5 [5 7]]")
      )
    }

    // A capture that is a slot of the enclosing closure is never shadowed.
    val inner = ml"""
      (fn [k]
        (fn [q] {:captures [k]}
          (let [f (fn [x] {:captures [slot-0 q]} [x slot-0 slot-1])]
            (Test/use q (fn [a] {:captures [f]} (Test/pair a (slot-0 a)))))))
    """
    val innerExpected = ml"""
      (fn [k]
        (fn [q] {:captures [k]}
          (Test/use q (fn [a] {:captures [slot-0 q]} (Test/pair a [a slot-0 slot-1])))))
    """
    assertEquals(optimize(inner), innerExpected)
  }

  test("a lambda with captures stays in a slot that the body does more with than call it") {
    def check(closure: Expr[Unit]): Unit = {
      val input = ml"""
        (fn [p k]
          (let [f (fn [x] {:captures [k]} (Test/g x slot-0))]
            (Test/use p $closure)))
      """
      assertEquals(optimize(input), input)
    }
    // passed on as a value
    check(ml"(fn [a] {:captures [f]} (Test/pair (slot-0 a) slot-0))")
    // returned
    check(ml"(fn [a] {:captures [f]} (if (int/< a 1) slot-0 (slot-0 a)))")
    // captured by a closure of the body
    check(ml"(fn [a] {:captures [f]} (fn [b] {:captures [slot-0 a]} (slot-0 slot-1 b)))")
    // called with the wrong number of arguments
    check(ml"(fn [a] {:captures [f]} (Test/pair a (slot-0 a a)))")
  }

  test("a closure that only forwards to a captured lambda is that lambda") {
    val input = ml"""
      (fn [p k]
        (let [f (fn [x] {:captures [k]} (Test/g x slot-0))]
          (Test/use p (fn [a] {:captures [f]} (slot-0 a)))))
    """
    val expected = ml"""
      (fn [p k]
        (let [f (fn [x] {:captures [k]} (Test/g x slot-0))] (Test/use p f)))
    """
    assertEquals(optimize(input), expected)
  }

  test("a lambda that a reduced call brings to a closure moves in if nothing else holds it") {
    val large = capturing(20)
    val p = Local(Identifier.Name("p"))
    val k = Local(Identifier.Name("k"))
    // g cannot take f at first: its body captures the slot again.
    def program(use: Expr[Unit]): Expr[Unit] = ml"""
      (fn [p k]
        (let [f $large
              g (fn [a] {:captures [f]} (fn [b] {:captures [slot-0 a]} (slot-0 [slot-1 b])))]
          $use))
    """
    // The one call of g is where g goes, and then one closure holds f.
    // Reducing the call renames the parameter of that closure.
    optimize(program(ml"(g p)")) match {
      case Lambda(Nil, None, _, Lambda(captures, None, NonEmptyList(b, Nil), body)) =>
        assertEquals(captures, List[Capture](p, k))
        assertEquals(body, nestedWith(ml"[slot-0 ${Local(b)}]", ClosureSlot(1), 20))
      case other => fail(s"expected one closure with the code of f, found: $other")
    }
    // Two calls of g are two copies of g, and g is gone. Each copy would
    // need a copy of f, which is above the limit, so each calls f.
    optimize(program(ml"(Test/pair (g p) (g 1))")) match {
      case Lambda(
            Nil,
            None,
            _,
            Let(Right(f), value, App(_, NonEmptyList(first: Lambda[Unit], (second: Lambda[Unit]) :: Nil)))
          ) =>
        assertEquals(value, large)
        assertEquals(first.captures, List[Capture](Local(f), p))
        assertEquals(first.body, ml"(slot-0 [slot-1 ${Local(first.args.head)}])")
        assertEquals(second.captures, List[Capture](Local(f)))
        assertEquals(second.body, ml"(slot-0 [1 ${Local(second.args.head)}])")
      case other => fail(s"expected f bound once and two closures that call it, found: $other")
    }
  }

  test("reducing a call that uses a captured lambda twice does not copy it above the limit") {
    val large = capturing(20)
    val input = ml"""
      (fn [p k]
        (let [f $large
              twice (fn [a] {:captures [f]} (slot-0 (slot-0 a)))]
          (twice p)))
    """
    assertEquals(optimize(input), ml"(fn [p k] (let [f $large] (f (f p))))")
  }

  test("fromSlotValues gives a called lambda slots after the captures that stay") {
    val a = Identifier.Name("a")
    val lam = ml"(fn [x] {:captures [k %0]} [x slot-0 slot-1])" match {
      case lam: Lambda[Unit] => lam
      case other             => fail(s"expected a lambda, found $other")
    }
    val called = CalledLambda
      .from(lam, Some(List(1)), shared = false)
      .getOrElse(fail(s"expected a called lambda: $lam"))
    // %0 of the body is another value than the %0 that the lambda captured
    val body = ml"(let [%0 [a a]] [slot-0 (slot-1 %0) slot-2])"
    val q = Local(Identifier.Name("q"))
    val r = Local(Identifier.Name("r"))
    val made = ClosureSlots.fromSlotValues(q :: called :: r :: Nil, None, NonEmptyList.one(a), body)
    assertEquals(
      made,
      ml"""
        (fn [a] {:captures [q r k %0]}
          (let [%1 (fn [x] {:captures [slot-2 slot-3]} [x slot-0 slot-1])]
            (let [%0 [a a]] [slot-0 (%1 %0) slot-1])))
      """
    )

    // The value of the closure is the same with the lambda in a slot.
    def run(expr: Expr[Unit]): Value =
      evaluateClosed(expr).applyAll(NonEmptyList.of(Value.VInt(1), Value.VInt(2), Value.VInt(3)))
    val stored = ml"""
      (fn [q r k]
        (let [%0 [k k]
              f (fn [x] {:captures [k %0]} [x slot-0 slot-1])]
          ((fn [a] {:captures [q f r]} $body) 7)))
    """
    val expected = evaluateClosed(ml"[1 [[7 7] 3 [3 3]] 2]")
    assertEquals(run(stored), expected)
    assertEquals(run(optimize(stored)), expected)
  }

  test("CalledLambda accepts a lambda with captures that is only called, under the copy limit") {
    def lambda(expr: Expr[Unit]): Lambda[Unit] =
      expr match {
        case lam: Lambda[Unit] => lam
        case other             => fail(s"expected a lambda, found $other")
      }
    val small = lambda(capturing(19))
    val large = lambda(capturing(20))
    def accepts(lam: Lambda[Unit], calls: Option[List[Int]], shared: Boolean): Boolean =
      CalledLambda.from(lam, calls, shared).nonEmpty

    // the only reference, called once: nothing is copied
    assert(accepts(small, Some(List(1)), false))
    assert(accepts(large, Some(List(1)), false))
    // never called: the slot is dead
    assert(accepts(large, Some(Nil), false))
    // a second call, or a reference outside the closure, is a copy
    assert(accepts(small, Some(List(1, 1)), false))
    assert(accepts(small, Some(List(1)), true))
    assert(!accepts(large, Some(List(1, 1)), false))
    assert(!accepts(large, Some(List(1)), true))
    // every call has to be a call of the body
    assert(!accepts(small, Some(List(2)), false))
    assert(!accepts(small, Some(List(1, 2)), false))
    // the slot is used as a value
    assert(!accepts(small, None, false))
    // a recursive lambda would be created again on each call of the closure
    assert(!accepts(lambda(ml"(fn loop [x] {:captures [k]} (loop slot-0))"), Some(List(1)), false))
    // a closed lambda is a ClosedValue
    assert(!accepts(lambda(ml"(fn [x] x)"), Some(List(1)), false))
  }

  test("directCalls is the arity of each call of a slot that is only called") {
    def calls(body: Expr[Unit]): Option[List[Int]] =
      ExprTraversal.directCalls(body, ClosureSlot(0)).map(_.sorted)

    assertEquals(calls(ml"(Test/pair (slot-0 a) (slot-0 a b))"), Some(List(1, 2)))
    assertEquals(calls(ml"(if (int/< a 1) (slot-0 a) (slot-1 b))"), Some(List(1)))
    // another slot, or none
    assertEquals(calls(ml"(Test/pair a slot-1)"), Some(Nil))
    // an argument, a result, a field and a capture are uses of the value
    assertEquals(calls(ml"(Test/pair (slot-0 a) slot-0)"), None)
    assertEquals(calls(ml"(slot-0 slot-0)"), None)
    assertEquals(calls(ml"(if (int/< a 1) slot-0 (slot-0 a))"), None)
    assertEquals(calls(ml"[(slot-0 a) slot-0]"), None)
    assertEquals(calls(ml"(fn [b] {:captures [slot-0]} (slot-0 b))"), None)
    // the body of a nested closure has slots of its own
    assertEquals(
      calls(ml"(Test/pair (slot-0 a) (fn [b] {:captures [a]} (Test/pair slot-0 b)))"),
      Some(List(1))
    )
  }

  private val myFoldl = Identifier.Name("my_foldl") ->
    ml"""
      (fn [ary init f]
        (Test/foldl_idx ary init (fn [acc x i] {:captures [f]} (slot-0 acc x))))
    """

  // The function that a definition passes last to Test/foldl_idx, applied
  // to acc, x and i. The parameters of an inlined closure have new names,
  // so two definitions are compared on the same arguments.
  private def foldlCallback(expr: Expr[Unit]): (List[Expr[Unit]], Expr[Unit]) =
    expr match {
      case Lambda(Nil, None, _, App(Global(_, `pack`, Identifier.Name("foldl_idx")), args)) =>
        args.last match {
          case lam: Lambda[Unit] =>
            val on = NonEmptyList.of[Expr[Unit]](ml"acc", ml"x", ml"i")
            (args.toList.init, ApplyArgs.inlineApplyArgs(lam, on))
          case other => fail(s"expected a function literal, found: $other")
        }
      case other => fail(s"expected a call of foldl_idx, found: $other")
    }

  test("a callback wrapper called with a capturing lambda is the wrapped call") {
    val wrapped = ml"""
      (fn [ary k]
        (Test/my_foldl ary 0
          (fn [acc x] {:captures [k]} (Test/g acc (Test/g x slot-0)))))
    """
    val direct = ml"""
      (fn [ary k]
        (Test/foldl_idx ary 0
          (fn [acc x i] {:captures [k]} (Test/g acc (Test/g x slot-0)))))
    """
    val optimized = optimize(wrapped, myFoldl :: Nil)
    // one closure, as in the direct call: the one that holds k
    assertEquals(countLambdas(optimized), 2, optimized.toString)
    assertEquals(foldlCallback(optimized), foldlCallback(direct))
    assertEquals(foldlCallback(optimized)._2, ml"(Test/g acc (Test/g x k))")
  }

  test("a callback wrapper called with a closed lambda is the wrapped call") {
    val wrapped = ml"(fn [ary] (Test/my_foldl ary 0 (fn [acc x] (Test/g acc x))))"
    val direct = ml"(fn [ary] (Test/foldl_idx ary 0 (fn [acc x i] (Test/g acc x))))"
    val optimized = optimize(wrapped, myFoldl :: Nil)
    assertEquals(foldlCallback(optimized), foldlCallback(direct))
  }

  test("a callback wrapper called with a function it cannot see stays a call") {
    // A parameter is a function value, not code. The closure of my_foldl
    // would need its slot wherever it is created.
    val variable = ml"(fn [ary f] (Test/my_foldl ary 0 f))"
    assertEquals(optimize(variable, myFoldl :: Nil), variable)
    // A recursive function has to exist as a value to call itself.
    val recursive = ml"""
      (fn [ary k]
        (Test/my_foldl ary 0
          (fn loop [acc x] {:captures [k]} (if (int/< acc 1) (loop x slot-0) acc))))
    """
    assertEquals(optimize(recursive, myFoldl :: Nil), recursive)
  }

  test("a wrapper above the inline limit is called, whatever the callback") {
    val limit = InlineBenefitModel.MaxCallWeightBudget
    val init = nestedWith(ml"init", ml"1", limit / 4)
    val big = ml"""
      (fn [ary init f]
        (Test/foldl_idx ary $init (fn [acc x i] {:captures [f]} (slot-0 acc x))))
    """
    assert(ExprAnalysis.exprWeight(big) > limit)
    val call = ml"""
      (fn [ary k]
        (Test/my_foldl ary 0 (fn [acc x] {:captures [k]} (Test/g acc (Test/g x slot-0)))))
    """
    assertEquals(optimize(call, (Identifier.Name("my_foldl") -> big) :: Nil), call)
  }

  test("a wrapper that also keeps the function as a value stays a call") {
    // An instance made from one function: the first field is the function
    // itself. Inlined, the caller would still create it, and the closure
    // would only gain a copy of its code.
    val both = Identifier.Name("both") ->
      ml"(fn [f] [f (fn [a b] {:captures [f]} (Test/not (slot-0 a b)))])"
    val call = ml"""
      (fn [k]
        (Test/both (fn [a b] {:captures [k]} (Test/g a (Test/g b slot-0)))))
    """
    assertEquals(optimize(call, both :: Nil), call)
  }

  test("a wrapper that calls the function itself and from a closure creates no lambda") {
    val scan = Identifier.Name("scan") ->
      ml"""
        (fn [init f]
          (Test/use (f init init) (fn [a b c] {:captures [f]} (slot-0 a b))))
      """
    val call = ml"""
      (fn [k]
        (Test/scan 0 (fn [a b] {:captures [k]} (Test/g a (Test/g b slot-0)))))
    """
    optimize(call, scan :: Nil) match {
      case Lambda(Nil, None, _, App(_, NonEmptyList(first, (closure: Lambda[Unit]) :: Nil))) =>
        // each use is a copy of the code, and the function is never a value
        assertEquals(first, ml"(Test/g 0 (Test/g 0 k))")
        assertEquals(closure.captures, List[Capture](Local(Identifier.Name("k"))))
        val on = NonEmptyList.of[Expr[Unit]](ml"a", ml"b", ml"c")
        assertEquals(ApplyArgs.inlineApplyArgs(closure, on), ml"(Test/g a (Test/g b k))")
      case other => fail(s"expected a call of Test/use with one closure, found: $other")
    }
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

  private def float64(bits: Long): Expr[Unit] =
    Literal(Lit.Float64.fromRawLongBits(bits))
  private def int64(bits: Long): Expr[Unit] =
    Literal(Lit.Int64(bits))

  // Every kind of value but the NaNs that no source literal writes.
  private val literalFloat64Bits: List[Long] =
    List(
      0.0, -0.0, 1.0, -1.5, 0.1, Double.MinPositiveValue, -Double.MinPositiveValue,
      2.2250738585072014e-308, Double.MaxValue, Double.MinValue,
      Double.PositiveInfinity, Double.NegativeInfinity, Double.NaN
    ).map(java.lang.Double.doubleToRawLongBits)

  // A negative NaN, a NaN with a payload and a signalling NaN.
  private val otherNaNBits: List[Long] =
    List(0xfff8000000000000L, 0x7ff80000000000abL, 0x7ff0000000000001L, -1L)

  test("the bits of a Float64 literal fold to an Int64 literal, and back") {
    literalFloat64Bits.foreach { bits =>
      val asFloat = float64(bits)
      val asInt64 = int64(bits)
      assertEquals(
        optimize(ml"(Bosatsu.Num.Int64/float64_bits_to_Int64 $asFloat)"),
        asInt64
      )
      assertEquals(
        optimize(ml"(Bosatsu.Num.Int64/int64_bits_to_Float64 $asInt64)"),
        asFloat
      )
      // The evaluator's externals give the same answers at runtime.
      assertEquals(
        PredefImpl.float64_bits_to_Int64(evaluateClosed(asFloat)),
        evaluateClosed(asInt64)
      )
      assertEquals(
        PredefImpl.float64_bits_to_Int64(
          PredefImpl.int64_bits_to_Float64(evaluateClosed(asInt64))
        ),
        evaluateClosed(asInt64)
      )
    }
    // The one NaN that is folded is the one that `.NaN` writes.
    assertEquals(
      Lit.float64Parser.parseAll(".NaN"),
      Right(Lit.Float64.fromRawLongBits(0x7ff8000000000000L))
    )
  }

  test("a NaN that no source literal writes is left to the runtime") {
    otherNaNBits.foreach { bits =>
      assert(java.lang.Double.isNaN(java.lang.Double.longBitsToDouble(bits)))
      val toFloat = ml"(Bosatsu.Num.Int64/int64_bits_to_Float64 ${int64(bits)})"
      assertEquals(optimize(toFloat), toFloat)
      val toBits = ml"(Bosatsu.Num.Int64/float64_bits_to_Int64 ${float64(bits)})"
      assertEquals(optimize(toBits), toBits)
    }
  }

  test("and_Int64 folds, and with it the definition of copysign on literals") {
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/and_Int64 (i64 -256) (i64 4095))"),
      ml"(i64 3840)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/and_Int64 (i64 -1) Bosatsu.Num.Int64/min_value_Int64)"),
      ml"(i64 -9223372036854775808)"
    )
    def bitsOf(d: Double): Long = java.lang.Double.doubleToRawLongBits(d)
    def copysign(x: Double, sign: Double): Expr[Unit] = {
      val xLit = float64(bitsOf(x))
      val signLit = float64(bitsOf(sign))
      optimize(ml"""
        (Bosatsu.Num.Int64/int64_bits_to_Float64
          (Bosatsu.Num.Int64/add_Int64
            (Bosatsu.Num.Int64/and_Int64
              (Bosatsu.Num.Int64/float64_bits_to_Int64 $xLit)
              Bosatsu.Num.Int64/max_value_Int64)
            (Bosatsu.Num.Int64/and_Int64
              (Bosatsu.Num.Int64/float64_bits_to_Int64 $signLit)
              Bosatsu.Num.Int64/min_value_Int64)))
      """)
    }
    for {
      x <- List(1.5, -1.5, 0.0, -0.0, Double.PositiveInfinity, Double.NegativeInfinity)
      sign <- List(2.0, -2.0, 0.0, -0.0, Double.NegativeInfinity, Double.NaN)
    } assertEquals(
      copysign(x, sign),
      // every bit of x but the sign, which is that of sign
      float64((bitsOf(x) & Long.MaxValue) | (bitsOf(sign) & Long.MinValue)),
      s"copysign($x, $sign)"
    )
  }

  test("the bit conversions fold in local cleanup too, and need the right literal") {
    val one = float64(java.lang.Double.doubleToRawLongBits(1.0))
    def local(e: Expr[Unit]): Expr[Unit] =
      PostLoweringCleanup.postLoweringCleanup(e, LocalPassOptions.Default, CleanupPhase.Local)
    assertEquals(
      local(ml"(Bosatsu.Num.Int64/float64_bits_to_Int64 $one)"),
      ml"(i64 4607182418800017408)"
    )
    assertEquals(
      local(ml"(Bosatsu.Num.Int64/int64_bits_to_Float64 (i64 4607182418800017408))"),
      one
    )
    // and_Int64 waits for global inlining, like the other arithmetic.
    val and = ml"(Bosatsu.Num.Int64/and_Int64 (i64 3) (i64 5))"
    assertEquals(local(and), and)
    List(
      ml"(Other/float64_bits_to_Int64 $one)",
      ml"(Other/int64_bits_to_Float64 (i64 1))",
      ml"(Other/and_Int64 (i64 3) (i64 5))",
      ml"(Bosatsu.Num.Int64/float64_bits_to_Int64 (i64 1))",
      ml"(Bosatsu.Num.Int64/float64_bits_to_Int64 1)",
      ml"(Bosatsu.Num.Int64/int64_bits_to_Float64 $one)",
      ml"(Bosatsu.Num.Int64/int64_bits_to_Float64 1)",
      ml"(Bosatsu.Num.Int64/float64_bits_to_Int64 x)",
      ml"(Bosatsu.Num.Int64/and_Int64 x (i64 0))"
    ).foreach(e => assertEquals(optimize(e), e))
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
