package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.EqCompare.given
import dev.bosatsu.Lit
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import MatchlessEdnLaws.assertExpr
import SimplifyKnownConditions.simplifyKnownConditions
import Syntax.ml

class SimplifyKnownConditionsTest extends munit.ScalaCheckSuite {
  // Inspect the pass itself. Cleanup can hide an anonymous collision by
  // renumbering the definition before the next round.
  private def check(input: Expr[Unit])(verify: Expr[Unit] => Unit): Unit = {
    assertEquals(Binders.validate(input), Right(()))
    CleanupPhase.values.foreach { phase =>
      val result = simplifyKnownConditions(input, phase)
      assertEquals(Binders.validate(result), Right(()), phase)
      verify(result)
    }
  }

  test("sibling calls reserve names in later branches of the destination") {
    val input = ml"""
      (let [f (fn [x] (let [count x] [count count]))]
        [(f 1) (f 2) (let [count_1 3] [count_1 count_1])])
    """
    val expected = ml"""
      [(let [count_2 1] [count_2 count_2])
       (let [count_3 2] [count_3 count_3])
       (let [count_1 3] [count_1 count_1])]
    """
    check(input)(assertExpr(_, expected))
  }

  property("calls through aliases preserve evaluation and freshen locals and cells") {
    val inputs = Gen.choose(2, 8).flatMap(n => Gen.listOfN(n, Gen.choose(-20, 20)))
    forAll(inputs) { values =>
      val args = NonEmptyList.fromListUnsafe(values).map(n => Literal(Lit.fromInt(n)))
      val calls = args.zipWithIndex.map { case (arg, i) =>
        if (i % 2 == 0) ml"(f $arg)" else ml"(alias $arg)"
      }
      val input = ml"""
        (let [f (fn [x] (let [%0 x] (let-mut [!1] (do (set! !1 %0) !1))))
              alias f]
          ${App(MakeStruct(calls.length), calls)})
      """
      val expanded = App(MakeStruct(args.length), args.map { arg =>
        ml"(let [%0 $arg] (let-mut [!1] (do (set! !1 %0) !1)))"
      })
      check(input) { result =>
        assert(Alpha.eqv[Unit](result, expanded))
        val evaluated = ToValue.traverse(List(input, result)) { (_, _, _) =>
          fail("unexpected global")
        }
        assertEquals(evaluated.head.value, evaluated.last.value)
      }
    }
  }

  test("a call inside a moved closure shares names with calls outside it") {
    val input = ml"""
      (fn [k]
        (let [f (fn [x] {:captures [k]} (let [pair [x slot-0]] [pair pair]))]
          [(f 1) (fn [y] {:captures [f]} (slot-0 2))]))
    """
    val expected = ml"""
      (fn [k]
        [(let [pair_1 [1 k]] [pair_1 pair_1])
         (fn [y] {:captures [k]} (let [pair_2 [2 slot-0]] [pair_2 pair_2]))])
    """
    check(input)(assertExpr(_, expected))
  }

  test("a call that cannot reduce keeps its function reference") {
    val input = ml"(let [f (fn [x y] [x y])] [f (f 1)])"
    check(input)(assertExpr(_, input))
  }

  test("a shared closed lambda copied into sibling closures leaves its original intact") {
    val input = ml"""
      (let [f (fn [x] [x x])]
        [f (fn [a] {:captures [f]} [a slot-0])
           (fn [b] {:captures [f]} [b slot-0])
           (let-mut [!0] (do (set! !0 1) !0))])
    """
    val expected = ml"""
      (let [f (fn [x] [x x])]
        [f (fn [a] (let [%1 (fn [x_1] [x_1 x_1])] [a %1]))
           (fn [b] (let [%2 (fn [x_2] [x_2 x_2])] [b %2]))
           (let-mut [!0] (do (set! !0 1) !0))])
    """
    check(input)(assertExpr(_, expected))
  }

  test("moving a projected function cannot reuse the binders of the stored function") {
    val input = ml"""
      (let [pair [(fn [x] [x x]) 0] f (get-struct pair 0 2)]
        [pair (fn [a] {:captures [f]} [a slot-0])])
    """
    val expected = ml"""
      (let [pair [(fn [x] [x x]) 0]]
        [pair (fn [a] (let [%0 (fn [x_1] [x_1 x_1])] [a %0]))])
    """
    check(input)(assertExpr(_, expected))
  }
}
