package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Lit, Par, TestUtils, Value}
import dev.bosatsu.graph.Toposort
import scala.collection.immutable.SortedMap

class InlineProductsTest extends munit.FunSuite {
  private val x = Identifier.Name("x")
  private val f = Identifier.Name("f")
  private val tick = Identifier.Name("tick")
  private val pack = TestUtils.testPackage
  private val p = LocalAnon(0)
  private val q = LocalAnon(1)
  private val zero = Literal(Lit(0))
  private val one = Literal(Lit(1))

  private def pair(a: Expr[Unit], b: Expr[Unit]): Expr[Unit] =
    App(MakeStruct(2), NonEmptyList.of(a, b))

  private def first(v: CheapExpr[Unit]) = GetStructElement(v, 0, 2)
  private def second(v: CheapExpr[Unit]) = GetStructElement(v, 1, 2)
  private def fn(body: Expr[Unit]) = Lambda(Nil, None, NonEmptyList.one(x), body)
  private def call(arg: Expr[Unit]) =
    App(Global((), pack, f), NonEmptyList.one(arg))

  private val producer = fn(pair(pair(Local(x), zero), pair(one, Local(x))))

  private def rewrite(caller: Expr[Unit], callee: Expr[Unit] = producer) =
    InlineProducts(caller) { (_, _, name) =>
      if (name == f) InlineProducts.candidate(callee) else None
    }

  private def constructors(e: Expr[Unit]): Int =
    ExprTraversal.foldNodes(e, 0) {
      case (n, MakeStruct(2)) => n + 1
      case (n, _)             => n
    }

  private def evaluate(e: Expr[Unit], arg: Value = Value.VInt(42)): Value =
    ToValue.traverse(List(e))((_, _, _) => fail("unexpected global"))
      .head.value.applyAll(NonEmptyList.one(arg))

  test("follow projected aliases between calls and freshen each callee's lets") {
    val bodies = pair(
      Let(x, one, pair(p, Local(x))),
      Let(x, zero, pair(Local(x), p))
    )
    val callee = fn(Let(p, Local(x), bodies))
    val caller = fn(
      Let(
        p,
        call(Local(x)),
        Let(q, second(p), Let(p, call(second(q)), first(first(p))))
      )
    )
    val out = rewrite(caller, callee)
    assertEquals(constructors(out), 0)
    assertEquals(evaluate(out), Value.VInt(42))
  }

  test("an opaque input keeps its projection and an escaping sibling keeps its box") {
    val mixed = fn(pair(Local(x), pair(one, zero)))
    val reads = pair(second(first(p)), first(second(p)))
    val caller = fn(Let(p, call(Local(x)), reads))
    val out = rewrite(caller, mixed)
    assertEquals(constructors(out), 1)
    val arg = Value.ProductValue.fromList(List(Value.VInt(2), Value.VInt(3)))
    val expected = Value.ProductValue.fromList(List(Value.VInt(3), Value.VInt(1)))
    assertEquals(evaluate(out, arg), expected)

    val whole = Let(q, first(p), pair(q, second(second(p))))
    val escape = fn(Let(p, call(Local(x)), whole))
    val retained = rewrite(escape)
    assertEquals(constructors(retained), 2)
    val result = evaluate(retained).asProduct
    assertEquals(result.get(0).asProduct.get(0), Value.VInt(42))
    assertEquals(result.get(1), Value.VInt(42))
  }

  test("evaluate actuals and fields once in order, including unobserved fields") {
    def mark(v: Expr[Unit]) = App(Global((), pack, tick), NonEmptyList.one(v))
    val callee = fn(pair(pair(mark(Local(x)), mark(one)), mark(zero)))
    val twice = pair(first(first(p)), first(first(p)))
    val out = rewrite(fn(Let(p, call(mark(Local(x))), twice)), callee)
    val seen = List.newBuilder[Value]
    val run = ToValue.traverse(List(out)) { (_, _, name) =>
      assertEquals(name, tick)
      Eval.now(Value.FnValue { args =>
        seen += args.head
        args.head
      })
    }
    val arg = Value.VInt(3)
    val result = run.head.value.applyAll(NonEmptyList.one(arg))
    assertEquals(result, Value.ProductValue.fromList(List(arg, arg)))
    assertEquals(seen.result(), List(arg, arg, Value.VInt(1), Value.VInt(0)))
  }

  test("an opaque call gets one box even if an alias is also projected") {
    val consume = App(
      Global((), pack, tick),
      NonEmptyList.of(q, first(p), second(second(p)))
    )
    val alias = Let(q, first(p), pair(first(q), consume))
    val out = rewrite(fn(Let(p, call(Local(x)), alias)))
    assertEquals(constructors(out), 2)
    val run = ToValue.traverse(List(out)) { (_, _, name) =>
      assertEquals(name, tick)
      Eval.now(Value.FnValue { args =>
        assert(args.head eq args.tail.head)
        args.tail.last
      })
    }
    val arg = Value.VInt(3)
    val result = run.head.value.applyAll(NonEmptyList.one(arg))
    assertEquals(result, Value.ProductValue.fromList(List(arg, arg)))
  }

  test("keep the original when a copy would not eliminate a nested constructor") {
    val callee = fn(pair(one, Local(x)))
    assertEquals(InlineProducts.candidate(callee), None)
    val recursive = producer.copy(recursiveName = Some(f))
    val closure = producer.copy(captures = List(zero))
    assertEquals(InlineProducts.candidate(recursive), None)
    assertEquals(InlineProducts.candidate(closure), None)
    val use = first(first(p))
    val wrongArity = App(Global((), pack, f), NonEmptyList.of(one, zero))
    val calls = List(
      Let(p, call(one), first(p)),
      Let(p, call(one), pair(p, use)),
      Let(p, wrongArity, use),
      Let(p, call(one), GetStructElement(first(p), 0, 3)),
      Let(p, call(one), If(TrueConst, use, zero)),
      Let(p, call(one), LetMut(LocalAnonMut(2), use))
    )
    calls.foreach { body =>
      val caller = fn(body)
      assert(rewrite(caller) eq caller)
    }
  }

  test("abandon the entire expansion when the work or output gets too large") {
    val use = first(first(p))
    val ids = (1 to 5000).foldLeft[Expr[Unit]](use) { (rest, _) =>
      Let(q, Local(x), rest)
    }
    val calls = (1 to 600).foldLeft[Expr[Unit]](use) { (rest, _) =>
      Let(q, App(Global((), pack, tick), NonEmptyList.one(one)), rest)
    }
    val deep = (1 to 100).foldLeft[Expr[Unit]](use) { (v, _) => pair(v, one) }
    List(ids, calls, deep).foreach { body =>
      val caller = fn(Let(p, call(Local(x)), body))
      assert(rewrite(caller) eq caller)
    }
  }

  test("global inlining splits projections beyond the ordinary inline budget") {
    val use = Identifier.Name("use")
    val compute = (1 to 24).foldLeft[Expr[Unit]](Local(x)) { (v, _) =>
      App(Global((), pack, tick), NonEmptyList.one(v))
    }
    val callee = fn(pair(pair(compute, zero), pair(zero, one)))
    val caller = fn(Let(p, call(Local(x)), first(first(p))))
    val raw = SortedMap(() -> Map(pack -> List(f -> callee, use -> caller)))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)
    val optimized = Par.withEC {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.None)
    }
    val values = optimized(())(pack).toMap
    assertEquals(constructors(values(f)), 3)
    assertEquals(ExprTraversal.foldNodes(values(use), 0) {
      case (i, Global(_, _, name)) if name == tick => i + 1
      case (i, _)                                 => i
    }, 24)
    assertEquals(constructors(values(use)), 0)
  }
}
