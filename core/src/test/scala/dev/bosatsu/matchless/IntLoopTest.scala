package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Lit, PackageName, PredefNames}
import Expr.{FalseExpr, TrueExpr, UnitExpr, isTrueExpr}

class IntLoopTest extends munit.FunSuite {
  private val run = LocalAnonMut(0)
  private val result = LocalAnonMut(1)
  private val rem = LocalAnonMut(2)
  private val count = LocalAnonMut(3)
  private val seed = Local(Identifier.Name("seed"))
  private val zero = Literal(Lit(0))
  private val one = Literal(Lit(1))
  private val stop = CompareInt(rem, CompareRel.Lte, zero)
  private val exit = Always.setAll(List(run -> FalseExpr, result -> count), UnitExpr)

  private def adjust(x: Expr[Unit], step: Int): Expr[Unit] =
    App(Global((), PackageName.PredefName, PredefNames.add), NonEmptyList.of(x, Literal(Lit(step))))

  private def next(x: Expr[Unit], y: Expr[Unit]): Expr[Unit] = {
    val a = LocalAnon(4)
    val b = LocalAnon(5)
    Let.bindAnons(
      List(a -> x, b -> y),
      Always.setAll(List(rem -> a, count -> b), UnitExpr)
    )
  }
  private val step = next(adjust(rem, -1), adjust(count, 1))

  private def loop(
      fuel: Expr[Unit],
      initial: Expr[Unit],
      body: Expr[Unit]
  ): LetMut[Unit] =
    LetMut(run, LetMut.bindAll(
      List(result, rem, count),
      Always.setAll(
        List(rem -> fuel, count -> initial, run -> TrueExpr),
        WhileExpr(isTrueExpr(run), body, result)
      )
    ))

  private def plan(l: LetMut[Unit]): Option[IntLoop.Plan[Unit]] =
    IntLoop.plan(l, IntLoop.compilationBudget)._1

  test("opposite unit updates share one guard or none for constant fuel") {
    val body = If(stop, exit, step)
    val fixed = plan(loop(one, zero, body)).getOrElse(fail("no fixed plan"))
    assertEquals(fixed.constants, Map(rem -> 1L, count -> 0L))
    assertEquals(fixed.guard, None)
    val guarded = plan(loop(seed, zero, body)).getOrElse(fail("no guarded plan"))
    assertEquals(guarded.guard, Some(rem))
    assertEquals(guarded.slots, Set(rem, count))
    assertEquals(plan(loop(seed, seed, body)).map(_.slots), Some(Set(rem)))
    assertEquals(IntLoop.plan(loop(seed, zero, body), 1), (None, 0))
    assertEquals(IntLoop.plan(loop(one, zero, body), 0), (None, 0))
  }

  test("an equality exit needs the nonnegative invariant, not just signed range") {
    val body = If(CompareLit(rem, CompareRel.Eq, Lit(0)), exit,
      Always(SetMut(rem, adjust(rem, -1)), UnitExpr))
    assertEquals(plan(loop(one, zero, body)).map(_.slots), Some(Set(rem)))
    val tooBig = Literal(Lit.Integer((BigInt(1) << 64).bigInteger))
    assertEquals(plan(loop(tooBig, zero, body)), None)
    assertEquals(plan(loop(Literal(Lit(-1)), zero, body)), None)
  }

  test("signed literal seeds include both endpoints and exclude their neighbors") {
    val body = If(stop, exit, Always(SetMut(rem, adjust(rem, -1)), UnitExpr))
    def initial(n: BigInt): Option[Map[LocalAnonMut, Long]] =
      plan(loop(Literal(Lit.Integer(n.bigInteger)), zero, body)).map(_.constants)

    val limit = BigInt(1) << 63
    assertEquals(initial(-limit - 1), None)
    assertEquals(initial(-limit), Some(Map(rem -> Long.MinValue)))
    assertEquals(initial(limit - 1), Some(Map(rem -> Long.MaxValue)))
    assertEquals(initial(limit), None)
  }

  test("a false conjunction cannot justify decrementing the counter") {
    val both = And(stop, CompareInt(count, CompareRel.Eq, zero))
    // After one step, rem is zero but count is one. Only the second
    // comparison fails, so the next decrement would take rem below zero.
    assertEquals(plan(loop(one, zero, If(both, exit, step))), None)
    val checked = If(stop, exit, If(both, exit, step))
    assertEquals(plan(loop(one, zero, checked)).map(_.slots), Some(Set(rem, count)))
  }

  test("read-only checks descend into the callee and all arguments") {
    val fn = Local(Identifier.Name("work"))
    def accepts(f: Expr[Unit], arg: Expr[Unit]): Boolean = {
      val call = App(f, NonEmptyList.of(count, arg))
      val body = If(stop, exit, next(adjust(rem, -1), call))
      plan(loop(one, zero, body)).isDefined
    }
    assert(accepts(fn, one))
    assert(!accepts(Always(SetMut(rem, zero), fn), one))
    assert(!accepts(fn, LetMut(LocalAnonMut(6), one)))
    assert(!accepts(fn, Always(SetMut(rem, zero), one)))
  }

  test("the reset interval is checked on both back edges") {
    val n = Identifier.Name("next")
    def reset(v: Expr[Unit]): Expr[Unit] =
      Let(n, adjust(count, 1),
        If(CompareLit(Local(n), CompareRel.Eq, Lit(8)),
          Always(SetMut(count, v), UnitExpr),
          Always(SetMut(count, Local(n)), UnitExpr)
        )
      )
    val safe = If(stop, exit, reset(zero))
    assertEquals(plan(loop(seed, zero, safe)).map(_.slots), Some(Set(count)))
    assertEquals(plan(loop(seed, zero, If(stop, exit, reset(Literal(Lit(8)))))), None)
    assertEquals(plan(loop(seed, zero, If(stop, exit, reset(seed)))), None)
  }

  test("shadowing, hidden writes and a swap do not preserve the old facts") {
    val alias = Identifier.Name("current")
    val body = Let(alias, rem, Let(alias, seed,
      If(CompareInt(Local(alias), CompareRel.Lte, zero), exit, step)
    ))
    assertEquals(plan(loop(one, zero, body)), None)
    assertEquals(plan(loop(one, zero, If(stop, exit, Always(SetMut(rem, seed), step)))), None)
    // Distinct temporary IDs keep the shadowing check from masking a swap.
    def branch(x: Expr[Unit], y: Expr[Unit]): Option[IntLoop.Plan[Unit]] = {
      val a = LocalAnon(6)
      val b = LocalAnon(7)
      val write = Let.bindAnons(List(a -> x, b -> y),
        Always.setAll(List(rem -> a, count -> b), UnitExpr))
      val either = If(CompareInt(count, CompareRel.Eq, zero), write, step)
      plan(loop(one, zero, If(stop, exit, either)))
    }
    assertEquals(branch(adjust(rem, -1), count).map(_.slots), Some(Set(rem, count)))
    assertEquals(branch(count, rem), None)
    val sequential = Always.setAll(List(rem -> adjust(rem, -1), count -> rem), UnitExpr)
    assertEquals(plan(loop(one, zero, If(stop, exit, sequential))), None)
  }

  test("reject unsafe intermediates even on exits and ignore unresolved operations") {
    val tooFar = Let(Identifier.Name("tmp"), adjust(rem, 1), exit)
    val body = If(CompareInt(rem, CompareRel.Gt, zero),
      If(CompareInt(count, CompareRel.Eq, zero), tooFar, step), exit)
    val max = Literal(Lit.Integer(BigInt(Long.MaxValue).bigInteger))
    assertEquals(plan(loop(max, zero, body)), None)
    val wrapped = next(adjust(adjust(rem, 1), -1), count)
    assertEquals(plan(loop(max, zero, If(stop, exit, wrapped))), None)
    val unknown = App(Global((), PackageName.parts("Other"), PredefNames.sub),
      NonEmptyList.of(rem, one))
    assertEquals(plan(loop(one, zero, If(stop, exit, next(unknown, count)))), None)
  }

  test("guarded loops can construct their result but must not duplicate a builder") {
    val pair = App(MakeStruct(2), NonEmptyList.of(rem, count))
    val build = If(stop, exit, next(adjust(rem, -1), pair))
    assertEquals(plan(loop(seed, seed, build)), None)
    assertEquals(plan(loop(one, seed, build)).map(_.slots), Some(Set(rem)))
    val finish = Always.setAll(List(run -> FalseExpr, result -> pair), UnitExpr)
    val body = If(stop, finish, step)
    assertEquals(plan(loop(seed, zero, body)).flatMap(_.guard), Some(rem))
  }

  test("only small call-free bodies are copied, never nested loops") {
    val worker = App(Local(Identifier.Name("work")), NonEmptyList.one(count))
    val body = If(stop, exit, next(adjust(rem, -1), worker))
    assertEquals(plan(loop(seed, zero, body)), None)
    assertEquals(plan(loop(one, zero, body)).map(_.slots), Some(Set(rem)))
    val inner = loop(seed, zero, If(stop, exit, step))
    val nested = If(stop, exit, next(adjust(rem, -1), inner))
    assertEquals(plan(loop(seed, zero, nested)), None)
    def padded(n: Int): Expr[Unit] = {
      val large = (1 to n).foldLeft[Expr[Unit]](step) { (e, i) =>
        Let(LocalAnon(100 + i), zero, e)
      }
      If(stop, exit, large)
    }
    // Too large to duplicate, still small enough to analyze once.
    assertEquals(plan(loop(seed, zero, padded(35))), None)
    assertEquals(plan(loop(one, zero, padded(35))).map(_.slots), Some(Set(rem, count)))
    assertEquals(plan(loop(one, zero, padded(20000))), None)
  }
}
