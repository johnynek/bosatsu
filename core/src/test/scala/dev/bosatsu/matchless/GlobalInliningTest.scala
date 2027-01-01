package dev.bosatsu.matchless

import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Par, TestUtils}
import dev.bosatsu.EqCompare.given
import dev.bosatsu.graph.Toposort
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedMap
import MatchlessEdnLaws.assertExpr
import Syntax.ml

class GlobalInliningTest extends munit.ScalaCheckSuite {
  // Check the rewrite before cleanup can erase a collision. Reuse the
  // same summary at every site.
  private def rewrite(input: Expr[Unit], helper: Expr[Unit]): Expr[Unit] = {
    val key = GlobalInlining.SummaryKey((), TestUtils.testPackage, Identifier.Name("helper"))
    val summary = GlobalInlining.summarize(helper).getOrElse(fail("expected an inline summary"))
    val result = GlobalInlining.rewriteExpr(input, SortedMap(key -> summary), (_, _) => ())
    assertEquals(Binders.validate(input), Right(()))
    assertEquals(Binders.validate(result), Right(()))
    result
  }

  test("sibling references keep the first name and skip a later destination binder") {
    val input = ml"[Test/helper Test/helper (fn [x_1] x_1)]"
    val expected = ml"[(fn [x] x) (fn [x_2] x_2) (fn [x_1] x_1)]"
    assertExpr(rewrite(input, ml"(fn [x] x)"), expected)
  }

  test("copied operator parameters still use the same bare names as their references") {
    val helper = Binders.forLowering(ml"""(fn [+] (backtick "+"))""")
    val input = ml"(fn [op__plus] [Test/helper Test/helper op__plus])"
    val expected = ml"""
      (fn [op__plus] [(fn [op__plus_1] op__plus_1) (fn [op__plus_2] op__plus_2) op__plus])
    """
    assertExpr(rewrite(input, helper), expected)
  }

  test("global references resolve scopes by the supplied Order") {
    // Distinct instances represent the same scope. Reference equality
    // would miss the summary and leave the global unresolved.
    final class Scope(val id: Int)
    given Order[Scope] = Order.by(_.id)
    given Ordering[Scope] = Order[Scope].toOrdering
    val scope = new Scope(1)
    val pack = TestUtils.testPackage
    val helper = Identifier.Name("helper")
    val use = Identifier.Name("use")
    val ref = Global(new Scope(1), pack, helper)
    val defs = List(helper -> Expr.Identity, use -> ref)
    val raw = SortedMap(scope -> Map(pack -> defs))
    val order = Toposort.sort(List((scope, pack)))(_ => Nil)
    val result = Par.noParallelism {
      GlobalInlining.optimize(raw, order, (from, _) => from, LocalPassOptions.None)
    }
    assert(Expr.isIdentity(result(scope)(pack).toMap.apply(use)))
  }

  test("deep control flow can inline sibling references without overflowing") {
    val depth = 20000
    def deep(leaf: Expr[Unit]): Expr[Unit] =
      (0 until depth).foldLeft(leaf)((tail, _) => Always(TrueConst, tail))

    val input = deep(ml"[Test/helper Test/helper]")
    assertEquals(ExprAnalysis.exprWeight(input), depth * 2 + 5)
    assertExpr(rewrite(input, ml"(fn [x] x)"), deep(ml"[(fn [x] x) (fn [x_1] x_1)]"))
  }

  test("a deep field read remains one cheap operand in the inline budget") {
    val field = (0 until 20000).foldLeft[CheapExpr[Unit]](Local(Identifier.Name("p"))) {
      (arg, _) => GetStructElement(arg, 0, 2)
    }
    val input = ml"(fn [p] (if (= $field 0) 1 2))"
    assertEquals(ExprAnalysis.exprWeight(input), 7)
    assertExpr(rewrite(input, ml"0"), input)
  }

  test("a known constructor can feed another projection without entering a cheap position") {
    val helper = ml"(enum 1 [0 1] [1 2])"
    val pair = ml"(get-enum Test/helper 1 0 [0 1])"
    val read = ml"(get-struct $pair 0 2)"
    val input = ml"(if (= $read 1) $pair [0 0])"
    assertExpr(rewrite(input, helper), ml"(if (= 1 1) [1 2] [0 0])")
  }

  test("sibling calls avoid the caller and each other without changing evaluation") {
    val helper = ml"(fn [x] (let [count x] [count count]))"
    val input = ml"(let [count 1] [(Test/helper count) (Test/helper 2)])"
    val result = rewrite(input, helper)
    assertExpr(
      result,
      ml"""(let [count 1]
              [(let [count_1 count] [count_1 count_1])
               (let [count_2 2] [count_2 count_2])])"""
    )
    val values = ToValue.traverse(List(result, ml"[[1 1] [2 2]]")) { (_, _, _) =>
      fail("unexpected global")
    }
    assertEquals(values.head.value, values.last.value)
  }

  property("calls and references share one supply for names, locals and cells") {
    // Dropping the unused parameter makes a call profitable to inline.
    val helper = ml"""
      (fn [x unused] (let [count x %0 count] (let-mut [!1] (do (set! !1 %0) !1))))
    """
    val expanded = ml"(let [count 1 %0 count] (let-mut [!1] (do (set! !1 %0) !1)))"
    val sites = Gen.choose(2, 10).flatMap(n => Gen.listOfN(n, Gen.oneOf(true, false)))
    forAll(sites) { calls =>
      def build(call: Expr[Unit], ref: Expr[Unit]): Expr[Unit] = {
        val items = calls.map(isCall => if (isCall) call else ref)
        val fields = NonEmptyList(ml"count", call :: ref :: items)
        ml"(let [count 0 %1 count] ${App(MakeStruct(fields.length), fields)})"
      }

      val input = build(ml"(Test/helper 1 0)", ml"Test/helper")
      val expected = build(expanded, helper)
      val result = rewrite(input, helper)
      val hash = Alpha.exprHash[Unit]
      assert(hash.eqv(result, expected))
      assertEquals(hash.hash(result), hash.hash(expected))
      assertExpr(rewrite(input, helper), result)
    }
  }

  test("calls exposed by inlining use the same supply as their siblings") {
    val helper = ml"""
      (fn [a unused] (fn [x] {:captures [a]} (let [value slot-0] [value x])))
    """
    val input = ml"[((Test/helper 1 0) 2) ((Test/helper 3 0) 4)]"
    val expanded = ml"[(let [value 1] [value 2]) (let [value 3] [value 4])]"
    assert(Alpha.eqv[Unit](rewrite(input, helper), expanded))
  }

  test("capture snapshots use the destination's anonymous namespace") {
    val helper = ml"(fn [a unused] (fn [x] {:captures [a]} [slot-0 x]))"
    val input = ml"""
      (let-mut [!0]
        (do (set! !0 1) [(Test/helper [1 2] 0) (Test/helper [3 4] 0) !0]))
    """
    assertExpr(
      rewrite(input, helper),
      ml"""(let-mut [!0]
              (do (set! !0 1)
                [(let [%1 [1 2]] (fn [x] {:captures [%1]} [slot-0 x]))
                 (let [%2 [3 4]] (fn [x_1] {:captures [%2]} [slot-0 x_1]))
                 !0]))"""
    )
  }
}
