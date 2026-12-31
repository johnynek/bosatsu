package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Par, TestUtils, Value}
import dev.bosatsu.EqCompare.given
import dev.bosatsu.graph.Toposort
import scala.collection.immutable.SortedMap
import Syntax.ml

class InlineProductsTest extends munit.FunSuite {
  private val f = Identifier.Name("f")
  private val tick = Identifier.Name("tick")
  private val pack = TestUtils.testPackage
  private val fields = ml"[[x 0] [1 x]]"
  private val producer = ml"(fn [x] $fields)"
  private val firstField = ml"(get-struct (get-struct %0 0 2) 0 2)"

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
    ToValue
      .traverse(List(e))((_, _, _) => fail("unexpected global"))
      .head
      .value
      .applyAll(NonEmptyList.one(arg))

  test(
    "follow projected aliases between calls and freshen each callee's lets"
  ) {
    val callee = ml"""
      (fn [x]
        (let [%0 x]
          [(let [x 1] [%0 x]) (let [x 0] [x %0])]))
    """
    val caller = ml"""
      (fn [x]
        (let [%0 (Test/f x)
              %1 (get-struct %0 1 2)
              %0 (Test/f (get-struct %1 1 2))]
          $firstField))
    """
    val out = rewrite(caller, callee)
    assertEquals(constructors(out), 0)
    assertEquals(evaluate(out), Value.VInt(42))
  }

  test(
    "an opaque input keeps its projection and an escaping sibling keeps its box"
  ) {
    val mixed = ml"(fn [x] [x [1 0]])"
    val caller = ml"""
      (fn [x]
        (let [%0 (Test/f x)]
          [(get-struct (get-struct %0 0 2) 1 2)
           (get-struct (get-struct %0 1 2) 0 2)]))
    """
    val out = rewrite(caller, mixed)
    assertEquals(constructors(out), 1)
    val arg = Value.ProductValue.fromList(List(Value.VInt(2), Value.VInt(3)))
    val expected =
      Value.ProductValue.fromList(List(Value.VInt(3), Value.VInt(1)))
    assertEquals(evaluate(out, arg), expected)

    val escape = ml"""
      (fn [x]
        (let [%0 (Test/f x)
              %1 (get-struct %0 0 2)]
          [%1 (get-struct (get-struct %0 1 2) 1 2)]))
    """
    val retained = rewrite(escape)
    assertEquals(constructors(retained), 2)
    val result = evaluate(retained).asProduct
    assertEquals(result.get(0).asProduct.get(0), Value.VInt(42))
    assertEquals(result.get(1), Value.VInt(42))
  }

  test(
    "evaluate actuals and fields once in order, including unobserved fields"
  ) {
    val callee = ml"(fn [x] [[(Test/tick x) (Test/tick 1)] (Test/tick 0)])"
    val caller =
      ml"(fn [x] (let [%0 (Test/f (Test/tick x))] [$firstField $firstField]))"
    val out = rewrite(caller, callee)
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
    val caller = ml"""
      (fn [x]
        (let [%0 (Test/f x)
              %1 (get-struct %0 0 2)]
          [(get-struct %1 0 2)
           (Test/tick %1 (get-struct %0 0 2) (get-struct (get-struct %0 1 2) 1 2))]))
    """
    val out = rewrite(caller)
    assertEquals(constructors(out), 2)
    val run = ToValue.traverse(List(out)) { (_, _, name) =>
      assertEquals(name, tick)
      Eval.now(Value.FnValue { args =>
        // One box means that both arguments are the same object.
        assert(
          args.head.asInstanceOf[AnyRef] eq args.tail.head.asInstanceOf[AnyRef]
        )
        args.tail.last
      })
    }
    val arg = Value.VInt(3)
    val result = run.head.value.applyAll(NonEmptyList.one(arg))
    assertEquals(result, Value.ProductValue.fromList(List(arg, arg)))
  }

  test(
    "keep the original when a copy would not eliminate a nested constructor"
  ) {
    val callee = ml"(fn [x] [1 x])"
    assertEquals(InlineProducts.candidate(callee), None)
    val recursive = ml"(fn f [x] $fields)"
    val closure = ml"(fn [x] {:captures [k]} $fields)"
    assertEquals(InlineProducts.candidate(recursive), None)
    assertEquals(InlineProducts.candidate(closure), None)
    val calls = List(
      ml"(let [%0 (Test/f 1)] (get-struct %0 0 2))",
      ml"(let [%0 (Test/f 1)] [%0 $firstField])",
      ml"(let [%0 (Test/f 1 0)] $firstField)",
      ml"(let [%0 (Test/f 1)] (get-struct (get-struct %0 0 2) 0 3))",
      ml"(let [%0 (Test/f 1)] (if true $firstField 0))",
      ml"(let [%0 (Test/f 1)] (let-mut [!2] $firstField))"
    )
    calls.foreach { body =>
      val caller = ml"(fn [x] $body)"
      assert(rewrite(caller) eq caller)
    }
  }

  test("abandon the entire expansion when the work or output gets too large") {
    val ids = (1 to 5000).foldLeft[Expr[Unit]](firstField) { (rest, _) =>
      ml"(let [%1 x] $rest)"
    }
    val calls = (1 to 600).foldLeft[Expr[Unit]](firstField) { (rest, _) =>
      ml"(let [%1 (Test/tick 1)] $rest)"
    }
    val deep = (1 to 100).foldLeft[Expr[Unit]](firstField)((v, _) => ml"[$v 1]")
    List(ids, calls, deep).foreach { body =>
      val caller = ml"(fn [x] (let [%0 (Test/f x)] $body))"
      assert(rewrite(caller) eq caller)
    }
  }

  test("global inlining splits projections beyond the ordinary inline budget") {
    val use = Identifier.Name("use")
    val compute = (1 to 24).foldLeft[Expr[Unit]](ml"x") { (v, _) =>
      ml"(Test/tick $v)"
    }
    val callee = ml"(fn [x] [[$compute 0] [0 1]])"
    val caller = ml"(fn [x] (let [%0 (Test/f x)] $firstField))"
    val raw = SortedMap(() -> Map(pack -> List(f -> callee, use -> caller)))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)
    val optimized = Par.withEC {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.None)
    }
    val values = optimized(())(pack).toMap
    assertEquals(constructors(values(f)), 3)
    assertEquals(
      ExprTraversal.foldNodes(values(use), 0) {
        case (i, Global(_, _, name)) if name == tick => i + 1
        case (i, _)                                  => i
      },
      24
    )
    assertEquals(constructors(values(use)), 0)
  }
}
