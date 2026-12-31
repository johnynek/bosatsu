package dev.bosatsu.matchless

import dev.bosatsu.Lit
import Syntax.{ml, mlBool}

class IntLoopTest extends munit.FunSuite {
  private val run = LocalAnonMut(0)
  private val rem = LocalAnonMut(2)
  private val count = LocalAnonMut(3)
  private val seed = ml"seed"
  private val zero = ml"0"
  private val one = ml"1"
  private val stop = mlBool"(int/<= $rem 0)"
  private val exit = ml"(do (set! !0 false) (set! !1 $count) nil)"
  private val decrement = ml"(Bosatsu.Predef/add $rem -1)"

  private def next(x: Expr[Unit], y: Expr[Unit]): Expr[Unit] =
    ml"(let [%4 $x %5 $y] (do (set! !2 %4) (set! !3 %5) nil))"

  private val step = next(decrement, ml"(Bosatsu.Predef/add $count 1)")
  private def untilZero(update: Expr[Unit]) = ml"(if $stop $exit $update)"

  private def loop(
      fuel: Expr[Unit],
      initial: Expr[Unit],
      body: Expr[Unit]
  ): LetMut[Unit] =
    LetMut(
      run,
      ml"""
      (let-mut [!1 !2 !3]
        (do (set! !2 $fuel)
            (set! !3 $initial)
            (set! !0 true)
            (while (true? $run) $body)
            !1))
    """
    )

  private def plan(l: LetMut[Unit]): Option[IntLoop.Plan[Unit]] =
    IntLoop.plan(l, IntLoop.compilationBudget)._1

  test("opposite unit updates share one guard or none for constant fuel") {
    val body = untilZero(step)
    val fixed = plan(loop(one, zero, body)).getOrElse(fail("no fixed plan"))
    assertEquals(fixed.constants, Map(rem -> 1L, count -> 0L))
    assertEquals(fixed.guard, None)
    val guarded =
      plan(loop(seed, zero, body)).getOrElse(fail("no guarded plan"))
    assertEquals(guarded.guard, Some(rem))
    assertEquals(guarded.slots, Set(rem, count))
    assertEquals(plan(loop(seed, seed, body)).map(_.slots), Some(Set(rem)))
    assertEquals(IntLoop.plan(loop(seed, zero, body), 1), (None, 0))
    assertEquals(IntLoop.plan(loop(one, zero, body), 0), (None, 0))
  }

  test(
    "an equality exit needs the nonnegative invariant, not just signed range"
  ) {
    val body = ml"(if (= $rem 0) $exit (do (set! !2 $decrement) nil))"
    assertEquals(plan(loop(one, zero, body)).map(_.slots), Some(Set(rem)))
    val tooBig = ml"18446744073709551616N" // 2^64
    assertEquals(plan(loop(tooBig, zero, body)), None)
    assertEquals(plan(loop(ml"-1", zero, body)), None)
  }

  test(
    "signed literal seeds include both endpoints and exclude their neighbors"
  ) {
    val body = untilZero(ml"(do (set! !2 $decrement) nil)")
    def initial(n: BigInt): Option[Map[LocalAnonMut, Long]] =
      plan(loop(Literal(Lit.Integer(n.bigInteger)), zero, body))
        .map(_.constants)

    val limit = BigInt(1) << 63
    assertEquals(initial(-limit - 1), None)
    assertEquals(initial(-limit), Some(Map(rem -> Long.MinValue)))
    assertEquals(initial(limit - 1), Some(Map(rem -> Long.MaxValue)))
    assertEquals(initial(limit), None)
  }

  test("a false conjunction cannot justify decrementing the counter") {
    val both = mlBool"(and $stop (int/= $count 0))"
    // After one step, rem is zero but count is one. Only the second
    // comparison fails, so the next decrement would take rem below zero.
    val unchecked = ml"(if $both $exit $step)"
    assertEquals(plan(loop(one, zero, unchecked)), None)
    val checked = untilZero(unchecked)
    assertEquals(
      plan(loop(one, zero, checked)).map(_.slots),
      Some(Set(rem, count))
    )
  }

  test("read-only checks descend into the callee and all arguments") {
    val fn = ml"work"
    def accepts(f: Expr[Unit], arg: Expr[Unit]): Boolean = {
      val call = ml"($f $count $arg)"
      val body = untilZero(next(decrement, call))
      plan(loop(one, zero, body)).isDefined
    }
    assert(
      accepts(fn, ml"""(if (str/next? :advance "a" str/zero nil nil) 1 0)""")
    )
    assert(
      !accepts(fn, ml"""(if (str/next? :advance "a" str/zero nil !2) 1 0)""")
    )
    assert(accepts(fn, one))
    assert(!accepts(ml"(do (set! !2 0) $fn)", one))
    assert(!accepts(fn, ml"(let-mut [!6] 1)"))
    assert(!accepts(fn, ml"(do (set! !2 0) 1)"))
  }

  test("the reset interval is checked on both back edges") {
    def reset(v: Expr[Unit]): Expr[Unit] =
      ml"""
        (let [next (Bosatsu.Predef/add $count 1)]
          (if (= next 8)
            (do (set! !3 $v) nil)
            (do (set! !3 next) nil)))
      """
    val safe = untilZero(reset(zero))
    assertEquals(plan(loop(seed, zero, safe)).map(_.slots), Some(Set(count)))
    assertEquals(plan(loop(seed, zero, untilZero(reset(ml"8")))), None)
    assertEquals(plan(loop(seed, zero, untilZero(reset(seed)))), None)
  }

  test("shadowing, hidden writes and a swap do not preserve the old facts") {
    val body = ml"""
      (let [current $rem current $seed]
        (if (int/<= current 0) $exit $step))
    """
    assertEquals(plan(loop(one, zero, body)), None)
    val hiddenWrite = ml"(do (set! !2 $seed) $step)"
    assertEquals(plan(loop(one, zero, untilZero(hiddenWrite))), None)
    // Distinct temporary IDs keep the shadowing check from masking a swap.
    def branch(x: Expr[Unit], y: Expr[Unit]): Option[IntLoop.Plan[Unit]] = {
      val write = ml"(let [%6 $x %7 $y] (do (set! !2 %6) (set! !3 %7) nil))"
      val either = ml"(if (int/= $count 0) $write $step)"
      plan(loop(one, zero, untilZero(either)))
    }
    assertEquals(branch(decrement, count).map(_.slots), Some(Set(rem, count)))
    assertEquals(branch(count, rem), None)
    val sequential = ml"(do (set! !2 $decrement) (set! !3 $rem) nil)"
    assertEquals(plan(loop(one, zero, untilZero(sequential))), None)
  }

  test(
    "reject unsafe intermediates even on exits and ignore unresolved operations"
  ) {
    val tooFar = ml"(let [tmp (Bosatsu.Predef/add $rem 1)] $exit)"
    val body = ml"(if (int/> $rem 0) (if (int/= $count 0) $tooFar $step) $exit)"
    val max = ml"9223372036854775807"
    assertEquals(plan(loop(max, zero, body)), None)
    val wrapped =
      next(ml"(Bosatsu.Predef/add (Bosatsu.Predef/add $rem 1) -1)", count)
    assertEquals(plan(loop(max, zero, untilZero(wrapped))), None)
    val unknown = ml"(Other/sub $rem 1)"
    assertEquals(plan(loop(one, zero, untilZero(next(unknown, count)))), None)
  }

  test(
    "guarded loops can construct their result but must not duplicate a builder"
  ) {
    val pair = ml"[$rem $count]"
    val build = untilZero(next(decrement, pair))
    assertEquals(plan(loop(seed, seed, build)), None)
    assertEquals(plan(loop(one, seed, build)).map(_.slots), Some(Set(rem)))
    val finish = ml"(do (set! !0 false) (set! !1 $pair) nil)"
    val body = ml"(if $stop $finish $step)"
    assertEquals(plan(loop(seed, zero, body)).flatMap(_.guard), Some(rem))
  }

  test("only small call-free bodies are copied, never nested loops") {
    val worker = ml"(work $count)"
    val body = untilZero(next(decrement, worker))
    assertEquals(plan(loop(seed, zero, body)), None)
    assertEquals(plan(loop(one, zero, body)).map(_.slots), Some(Set(rem)))
    val inner = loop(seed, zero, untilZero(step))
    val nested = untilZero(next(decrement, inner))
    assertEquals(plan(loop(seed, zero, nested)), None)
    def padded(n: Int): Expr[Unit] = {
      val large = (1 to n).foldLeft[Expr[Unit]](step) { (e, i) =>
        Let(LocalAnon(100 + i), zero, e)
      }
      untilZero(large)
    }
    // Too large to duplicate, still small enough to analyze once.
    assertEquals(plan(loop(seed, zero, padded(35))), None)
    assertEquals(
      plan(loop(one, zero, padded(35))).map(_.slots),
      Some(Set(rem, count))
    )
    assertEquals(plan(loop(one, zero, padded(20000))), None)
  }
}
