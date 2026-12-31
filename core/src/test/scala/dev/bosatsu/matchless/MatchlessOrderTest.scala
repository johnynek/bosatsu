package dev.bosatsu.matchless

import cats.{Eq, Order}
import dev.bosatsu.{Lit, OrderingLaws}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class MatchlessOrderTest extends munit.ScalaCheckSuite {
  import Syntax.{matchless, matchlessBool, ml, mlBool}

  // With ordinary Int origins, case class equality is an independent
  // structural reference, including the identity rules for identifiers.
  private val exprEq = Eq.fromUniversalEquals[Expr[Int]]
  private val boolEq = Eq.fromUniversalEquals[BoolExpr[Int]]
  private val generated = new MatchlessEdnGen(Gen.chooseNum(-2, 2))

  // Draw all three roots from the same constructor to exercise the fields
  // even for nodes that rarely survive lowering.
  generated.exprRoots(4).foreach { case (kind, gen) =>
    property(s"Expr order is lawful and agrees with equality for $kind") {
      forAll(gen, gen, gen) { (a, b, c) =>
        OrderingLaws.forOrderWithEq(a, b, c)(exprEq)
        assertEquals(MatchlessTreeDiff.eqv(a, b), exprEq.eqv(a, b))
      }
    }
  }

  generated.boolRoots(4).foreach { case (kind, gen) =>
    property(s"BoolExpr order is lawful and agrees with equality for $kind") {
      forAll(gen, gen, gen) { (a, b, c) =>
        OrderingLaws.forOrderWithEq(a, b, c)(boolEq)
        assertEquals(MatchlessTreeDiff.eqv(a, b), boolEq.eqv(a, b))
      }
    }
  }

  property("order tracks changes to the arity of an unselected variant") {
    val arity = Gen.choose(0, 4)
    forAll(arity, arity, arity) { (a, b, c) =>
      def field(n: Int): CheapExpr[Int] =
        GetEnumElement(LocalAnon(0), 1, 0, 1, List(n, 1))
      def predicate(n: Int): BoolExpr[Int] =
        Compare.literal(field(n), CompareRel.Eq, Lit(0))

      OrderingLaws.forOrderWithEq[Expr[Int]](field(a), field(b), field(c))(
        exprEq
      )
      OrderingLaws.forOrderWithEq(predicate(a), predicate(b), predicate(c))(
        boolEq
      )
    }
  }

  test("order distinguishes domains and explicit sizes for mixed tags") {
    val order = Order[BoolExpr[Unit]]
    assert(!order.eqv(mlBool"(str/< x y)", mlBool"(char/< x y)"))
    assert(
      !order.eqv(
        mlBool"(variant-set? x [0 1] [0 2])",
        mlBool"(variant-set? x [0 1] 0 [0 2])"
      )
    )
    assert(order.eqv(mlBool"(= x 0)", mlBool"(int/= x 0)"))
    assert(
      order.eqv(
        mlBool"(variant-set? x [0] [0 2])",
        mlBool"(variant? x 0 [0 2])"
      )
    )
  }

  test("cursor zero is distinct from every numeric zero") {
    val order = Order[Expr[Unit]]
    assert(order.eqv(CursorZero, ml"str/zero"))
    List(ml"0", ml"(i64 0)", ml"nat/zero").foreach { n =>
      assert(!order.eqv(CursorZero, n))
    }
  }

  test("otherwise identical string predicates distinguish their modes") {
    val order = Order[BoolExpr[Unit]]
    val finds = List(
      mlBool"""(str/find? :prefix s str/zero nil "a" !0 !1)""",
      mlBool"""(str/find? :suffix s str/zero nil "a" !0 !1)""",
      mlBool"""(str/find? :anywhere s str/zero nil "a" !0 !1)"""
    )
    finds
      .combinations(2)
      .foreach(pair => assert(!order.eqv(pair.head, pair.last)))
    assert(
      !order.eqv(
        mlBool"(str/next? :advance s str/zero !0 !1)",
        mlBool"(str/next? :require-end s str/zero !0 !1)"
      )
    )
  }

  test("GetEnumElement distinguishes tagless and tagged field reads") {
    val tagless = ml"(get-enum x 1 0 [0 1])"
    val tagged = ml"(get-enum x 1 0 [1 1])"
    val order = Order[Expr[Unit]]
    assert(order.lt(tagless, tagged))
    assert(order.gt(tagged, tagless))
    assert(!order.eqv(tagless, tagged))

    // A different size still takes precedence over the rest of the family.
    assert(order.lt(tagged, ml"(get-enum x 1 0 [0 2])"))
  }

  test("predicates distinguish tagless and tagged field reads") {
    val tagless = mlBool"(= (get-enum x 1 0 [0 1]) 0)"
    val tagged = mlBool"(= (get-enum x 1 0 [1 1]) 0)"
    val order = Order[BoolExpr[Unit]]
    assert(order.lt(tagless, tagged))
    assert(order.gt(tagged, tagless))
    assert(!order.eqv(tagless, tagged))
  }

  test(
    "branch equality uses binding identity while round trips preserve spelling"
  ) {
    val plain = ml"Test/x"
    val quoted = ml"""(global "Test" (backtick "x"))"""
    assert(MatchlessTreeDiff.eqv(plain, quoted))
    assert(MatchlessTreeDiff(plain, quoted).nonEmpty)
    assert(!MatchlessTreeDiff.eqv(plain, ml"Other/x"))
    assert(!MatchlessTreeDiff.eqv(plain, ml"Test/y"))
  }

  test("the supplied origin order determines equality inside projections") {
    given Order[String] = Order.by(_.length)
    def field(origin: String) =
      matchless(origin)("(get-enum OrderTest/x 1 0 [0 1])")
    def predicate(origin: String) =
      matchlessBool(origin)("(= (get-enum OrderTest/x 1 0 [0 1]) 0)")

    assert(Eq[Expr[String]].eqv(field("a"), field("b")))
    assert(Eq[BoolExpr[String]].eqv(predicate("a"), predicate("b")))
    assert(!Eq[Expr[String]].eqv(field("a"), field("aa")))
    assert(!Eq[BoolExpr[String]].eqv(predicate("a"), predicate("aa")))
  }
}
