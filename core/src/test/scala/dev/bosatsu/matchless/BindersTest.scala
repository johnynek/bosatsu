package dev.bosatsu.matchless

import cats.Hash
import Name.NameOrId
import dev.bosatsu.{Identifier, Lit, Operators, Value}
import dev.bosatsu.EqCompare.given
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class BindersTest extends munit.ScalaCheckSuite {
  import Binders.{Supply, Violation, freshen, uniquify, validate}
  import Syntax.{ml, mlBool}

  private val raw = new MatchlessEdnGen(Gen.chooseNum(-2, 2))

  // Count occurrences, including multiple appearances of a shared subtree.
  // The validator also checks scope, which raw generated trees need not obey.
  private def binders[A](root: ExprOrBool[A]): List[NameOrId] =
    ExprTraversal.foldNodes(root, List.empty[NameOrId]) {
      case (acc, Lambda(_, rec, args, _)) => rec.toList ::: args.toList ::: acc
      case (acc, Let(n, _, _)) => n.fold(_.ident, identity) :: acc
      case (acc, LetBool(n, _, _)) => n.fold(_.ident, identity) :: acc
      case (acc, LetMut(m, _)) => m.ident :: acc
      case (acc, LetMutBool(m, _)) => m.ident :: acc
      case (acc, _) => acc
    }

  private def laws[E <: ExprOrBool[Int]](
      root: E,
      hash: Hash[E],
      unique: E => E,
      fresh: (E, Supply) => (E, Supply)
  ): Unit = {
    val once = unique(root)
    if (validate[Int](root).isRight) assert(MatchlessTreeDiff.eqv(root, once))
    assertEquals(MatchlessTreeDiff(once, unique(once)), None)
    assert(MatchlessTreeDiff.eqv(once, unique(root)))
    val names = binders(once)
    assertEquals(names.distinct.size, names.size)

    val (first, supply) = fresh(root, Supply.empty)
    val (second, _) = fresh(root, supply)
    val copies = binders(first) ::: binders(second)
    assertEquals(copies.distinct.size, copies.size)
    assertEquals(copies.size, 2 * names.size)
    val original = binders(root)
    assertEquals(names.size, original.size)
    assert(!copies.exists(original.toSet))
    assert(MatchlessTreeDiff.eqv(first, fresh(root, Supply.empty)._1))
    List(once, first, second).foreach { result =>
      assert(hash.eqv(root, result))
      assertEquals(hash.hash(root), hash.hash(result))
    }
  }

  raw.exprRoots(4).foreach { case (kind, gen) =>
    property(s"uniquify is idempotent and fresh copies are disjoint for $kind") {
      forAll(gen)(e => laws[Expr[Int]](e, Alpha.exprHash[Int], uniquify, freshen))
    }
  }

  raw.boolRoots(4).foreach { case (kind, gen) =>
    property(s"uniquify is idempotent and fresh copies are disjoint for predicate $kind") {
      forAll(gen)(b => laws[BoolExpr[Int]](b, Alpha.boolHash[Int], uniquify, freshen))
    }
  }

  test("disjoint branches and every occurrence of Identity need distinct binders") {
    val identity = Expr.Identity
    val repeated = ml"(if true $identity $identity)"
    assertEquals(validate(repeated), Left(Violation.Duplicate(Local(identity.args.head))))
    val unique = uniquify(repeated)
    assertEquals(validate(unique), Right(()))
    assert(Alpha.eqv[Unit](repeated, unique))
    val unchanged = ml"(fn f [x y] (let [%4 x] (let-mut [!5] (do (set! !5 %4) [f !5 y]))))"
    MatchlessEdnLaws.assertExpr(uniquify(unchanged), unchanged)
  }

  test("anonymous renumbering visits initializers first and preserves named bindings") {
    val input = ml"""
      (let [x 0 %8 (let [%9 x] %9)]
        (if (let [%7 (let-mut [!4] (do (set! !4 %8) !4))] (= %7 0))
          (fn [a] {:captures [%8 x]} [slot-0 slot-1 a])
          (fn [y] y)))
    """
    val expected = ml"""
      (let [x 0 %1 (let [%0 x] %0)]
        (if (let [%3 (let-mut [!2] (do (set! !2 %1) !2))] (= %3 0))
          (fn [a] {:captures [%1 x]} [slot-0 slot-1 a])
          (fn [y] y)))
    """
    val once = RefreshAnonBinders.refreshAnonBindersFrom(input, 0L)
    MatchlessEdnLaws.assertExpr(once, expected)
    MatchlessEdnLaws.assertExpr(RefreshAnonBinders.refreshAnonBindersFrom(once, 0L), once)
  }

  test("an unchanged anonymous binder shadows an earlier replacement") {
    val input = ml"(let [%1 10 %1 %1] %1)"
    val expected = ml"(let [%0 10 %1 %0] %1)"
    MatchlessEdnLaws.assertExpr(RefreshAnonBinders.refreshAnonBindersFrom(input, 0L), expected)
  }

  test("a binder is absent from its own value, sibling branches and predicate continuations") {
    val missing = Left(Violation.Unbound(Local(TestName("x"))))
    assertEquals(validate(ml"(let [x x] x)"), missing)
    assertEquals(validate(ml"(if true (let [x 0] x) x)"), missing)
    assertEquals(validate(ml"(if (let [x 1] (= x 1)) x 0)"), missing)
    assertEquals(validate(mlBool"(let [x x] (= x 0))"), missing)
    assertEquals(validate(mlBool"(and (let-mut [!0] (set! !0 1)) (= !0 1))"),
      Left(Violation.Unbound(LocalAnonMut(0))))
  }

  test("cells and immutable locals share binder IDs but cannot resolve each other") {
    val both = ml"(let [%0 1] (let-mut [!0] (do (set! !0 %0) [!0 %0])))"
    assertEquals(validate(both), Left(Violation.Duplicate(LocalAnonMut(0))))
    val result = uniquify(both)
    assertEquals(validate(result), Right(()))
    assert(Alpha.eqv[Unit](both, result))
    assertEquals(validate(ml"(let-mut [!0] %0)"), Left(Violation.Unbound(LocalAnon(0))))
    assertEquals(validate(ml"(let [%0 1] !0)"), Left(Violation.Unbound(LocalAnonMut(0))))
  }

  test("captures use the enclosing scope and each lambda starts a new frame") {
    val x = Local(TestName("x"))
    assertEquals(validate(ml"(fn [x] {:captures [x]} slot-0)"), Left(Violation.Unbound(x)))
    assertEquals(validate(ml"(let [x 1] (fn [y] x))"), Left(Violation.Unbound(x)))
    assertEquals(validate(ClosureSlot(-1)), Left(Violation.InvalidSlot(-1, 0)))
    assertEquals(validate(ml"(fn [x] (fn [y] {:captures [x]} slot-1))"),
      Left(Violation.InvalidSlot(1, 1)))
    val nested = ml"(fn f [x] (fn [y] {:captures [x f]} (fn [z] {:captures [slot-1]} slot-0)))"
    assertEquals(validate(nested), Right(()))
    val (copy, _) = freshen(nested, Supply.empty)
    assertEquals(validate(copy), Right(()))
    assert(Alpha.eqv[Unit](nested, copy))
  }

  test("mutable destinations and loop results are references") {
    val missing = Left(Violation.Unbound(LocalAnonMut(3)))
    assertEquals(validate(mlBool"(set! !3 0)"), missing)
    assertEquals(validate(ml"(let-mut [!2] (do (while !2 nil) !3))"), missing)
    assertEquals(validate(mlBool"""(str/next? :advance "x" str/zero !3 nil)"""), missing)
    val loop = ml"(let-mut [!0 !1] (do (while !0 (do (set! !1 !0) nil)) !1))"
    val (freshLoop, _) = freshen(loop, Supply.empty)
    assertEquals(validate(freshLoop), Right(()))
    assert(Alpha.eqv[Unit](loop, freshLoop))
    val pred = mlBool"""
      (let-mut [!1 !2]
        (let [%1 0]
          (and (set! !1 %1) (str/find? :prefix "x" str/zero nil "x" !1 !2))))
    """
    val unique = uniquify(pred)
    assertEquals(validate(unique), Right(()))
    assert(Alpha.eqv[Unit](pred, unique))
    val (copy, _) = freshen(pred, Supply.empty)
    assertEquals(validate(copy), Right(()))
    assert(Alpha.eqv[Unit](pred, copy))
  }

  property("uniquify changes the minimum number of names in a closed let chain") {
    val names = Gen.oneOf("count", "count_1", "total", "total_1", "total_2")
    forAll(Gen.nonEmptyListOf(names)) { ns =>
      val input = ns.foldLeft[Expr[Unit]](Expr.UnitExpr) { (body, n) =>
        Let(Right(TestName(n)), Expr.UnitExpr, body)
      }
      val result = uniquify(input)
      given CanEqual[NameOrId, NameOrId] = CanEqual.derived
      val kept = binders(input).zip(binders(result)).count { case (a, b) => a == b }
      assertEquals(kept, ns.distinct.size)
      assertEquals(validate(result), Right(()))
    }
  }

  test("uniquify keeps original names and skips suffixes reserved anywhere in the tree") {
    val input = ml"""
      (fn [count total]
        [(let [count count total total] [count total])
         (fn [count] count)
         (fn [count_1] count_1)])
    """
    val expected = ml"""
      (fn [count total]
        [(let [count_2 count total_1 total] [count_2 total_1])
         (fn [count_3] count_3)
         (fn [count_1] count_1)])
    """
    val result = uniquify(input)
    MatchlessEdnLaws.assertExpr(result, expected)
    assertEquals(validate(result), Right(()))
    assert(Alpha.eqv[Unit](input, result))
  }

  test("successive copies keep independent suffixes for each original name") {
    val input = ml"(fn [x y] [x y])"
    val (one, next) = freshen(input, Supply.empty.reserve(ml"x_1"))
    val (two, _) = freshen(input, next)
    MatchlessEdnLaws.assertExpr(one, ml"(fn [x_2 y_1] [x_2 y_1])")
    MatchlessEdnLaws.assertExpr(two, ml"(fn [x_3 y_2] [x_3 y_2])")
    val (third, _) = freshen(two, Supply.empty)
    MatchlessEdnLaws.assertExpr(third, ml"(fn [x_4 y_3] [x_4 y_3])")
  }

  test("only canonical unsigned suffixes advance when a rename is needed") {
    val input = ml"(fn [x_8 x_9 v_0 v_01 v_999999999999] [x_8 x_9 v_0 v_01 v_999999999999])"
    MatchlessEdnLaws.assertExpr(uniquify(input), input)
    val (copy, _) = freshen(input, Supply.empty)
    MatchlessEdnLaws.assertExpr(
      copy,
      ml"(fn [x_10 x_11 v_1 v_01_1 v_1000000000000] [x_10 x_11 v_1 v_01_1 v_1000000000000])"
    )
  }

  test("freshening skips reserved suffixes across the signed and unsigned limits") {
    val input = ml"(fn [x_9223372036854775807 x y_18446744073709551615] [x y_18446744073709551615])"
    val supply = Supply.empty.reserve(ml"[x_9223372036854775808 y_0]")
    val (copy, _) = freshen(input, supply)
    MatchlessEdnLaws.assertExpr(
      copy,
      ml"(fn [x_9223372036854775809 x_9223372036854775810 y_1] [x_9223372036854775810 y_1])"
    )
  }

  test("freshening adds suffixes to encoded keys exactly once") {
    val input = ml"""(fn [(backtick "two words") _tmp +] [(backtick "two words") _tmp +])"""
    val (copy, _) = freshen(input, Supply.empty)
    MatchlessEdnLaws.assertExpr(copy, ml"""
      (fn [q__two_W_words_1 _tmp_1 op__plus_1] [q__two_W_words_1 _tmp_1 op__plus_1])
    """)
  }

  test("uniquify resolves alternate spellings in each scope before choosing names") {
    val input = ml"""
      (fn (backtick "self") [x]
        (if (let [(backtick "x") (backtick "x")] (= x 1))
          (fn [x] {:captures [(backtick "x") self]} [slot-0 slot-1 (backtick "x")])
          (let [(backtick "x") x] [x (backtick "self")])))
    """
    val expected = ml"""
      (fn self [x]
        (if (let [x_1 x] (= x_1 1))
          (fn [x_2] {:captures [x self]} [slot-0 slot-1 x_2])
          (let [x_3 x] [x_3 self])))
    """
    val result = uniquify(input)
    assertEquals(validate(result), Right(()))
    MatchlessEdnLaws.assertExpr(result, expected)
    assert(Alpha.eqv[Unit](input, result))
  }

  test("operator keys, literal prefix names and synthetics stay distinct") {
    val input = ml"""
      (fn [+ op_plus (name "op__plus") (backtick "_tmp") _tmp (operator ">>")]
        [(backtick "+") op_plus (name "op__plus") (backtick "_tmp") _tmp >>
         (global "Demo" (operator "/"))])
    """
    val expected = ml"""
      (fn [op__plus op_plus q__op____plus q____tmp _tmp op__gt_gt]
        [op__plus op_plus q__op____plus q____tmp _tmp op__gt_gt (global "Demo" (operator "/"))])
    """
    MatchlessEdnLaws.assertExpr(uniquify(input), expected)
    MatchlessEdnLaws.assertExpr(uniquify(expected), expected)
    val open = ml"""(fn [+] [+ (name "op__plus") (backtick "free")])"""
    MatchlessEdnLaws.assertExpr(
      uniquify(open),
      ml"(fn [op__plus] [op__plus q__op____plus free])"
    )
  }

  test("literal, anonymous and slot spellings cannot be mistaken for local keys") {
    val input = ml"""
      (fn [(name "true") (backtick "nil") (backtick "%0") (backtick "!0") (backtick "slot-0")]
        [(backtick "true") (name "nil") (backtick "%0") (backtick "!0") (backtick "slot-0")])
    """
    MatchlessEdnLaws.assertExpr(
      uniquify(input),
      ml"(fn [q__true q__nil q___b_0 q___X_0 q__slot_j_0] [q__true q__nil q___b_0 q___X_0 q__slot_j_0])"
    )
  }

  test("each operator character has a distinct bare spelling even at a quoted use") {
    val names = Operators.multiToks.map { token =>
      val op = Identifier.Operator(token + "+")
      val key = Name.fromBindable(op)
      assertEquals(key, Name.fromBindable(Identifier.Backticked(op.asString)))
      assert(key.asString.startsWith("op__"))
      MatchlessEdnLaws.expr[Unit](Let(Right(key), Expr.UnitExpr, Local(key)), 80)
      key
    }
    assertEquals(names.distinct.size, names.size)
  }

  test("free references and destination identities are reserved before allocation") {
    val open = ml"(let [x x %0 %0] (let-mut [!1] (do (set! !1 %0) [x !1])))"
    val result = uniquify(open)
    assert(Alpha.eqv[Unit](open, result))
    assert(!binders(result).contains(TestName("x")))
    assert(!binders(result).contains(0L))
    val reserved = TestName("x_1")
    val destination = ml"[%2 !3]"
    val supply = Supply.empty.reserve(destination).reserve(Local(reserved))
    val (copy, next) = freshen(open, supply)
    val (again, _) = freshen(open, next)
    val used = Set[NameOrId](TestName("x"), reserved, 0L, 1L, 2L, 3L)
    val allocated = binders(copy) ::: binders(again)
    assert(!allocated.exists(used))
    assertEquals(allocated.distinct.size, 6)
    assert(Alpha.eqv[Unit](open, copy))
    assert(Alpha.eqv[Unit](open, again))
  }

  test("fresh copies can coexist in their destination and still read its locals") {
    val destination = ml"(let [x 1 %0 2] [x %0])"
    val fragment = ml"(let [y x] (fn [z] {:captures [y %0]} [slot-0 slot-1 z]))"
    val (left, supply) = freshen(fragment, Supply.empty.reserve(destination))
    val (right, _) = freshen(fragment, supply)
    assertEquals(validate(ml"(let [x 1 %0 2] [$left $right])"), Right(()))
    assert(Alpha.eqv[Unit](left, right))
  }

  test("extreme IDs and IDs appearing later cannot be taken by earlier binders") {
    val high = LocalAnon(Long.MaxValue)
    val low = LocalAnonMut(Long.MinValue)
    val e = Let(Left(high), Expr.UnitExpr, Let(Left(high), high,
      LetMut(low, ml"(let [%0 1] %0)")))
    val u = uniquify(e)
    assertEquals(validate(u), Right(()))
    assert(Alpha.eqv[Unit](e, u))
    assertEquals(binders(u).toSet, Set[NameOrId](Long.MinValue, Long.MaxValue, 0L, 1L))
  }

  property("closed programs evaluate identically through shadowing, capture and assignment") {
    forAll(Gen.nonEmptyListOf(Gen.choose(-100, 100))) { ns =>
      // Each call captures the previous value, and its last x shadows
      // both the recursive name and the first argument.
      val program = ns.foldLeft[Expr[Unit]](ml"0") { (previous, n) =>
        val value = Literal(Lit.Integer(n.toLong))
        ml"""
          (let [(backtick "x") $previous %0 $value]
            (let-mut [!0]
              (do (set! !0 ((fn x [x (backtick "x")] {:captures [x]} (if (int/< x slot-0) x slot-0)) 0 %0))
                  !0)))
        """
      }
      val unique = uniquify(program)
      val (copy, _) = freshen(program, Supply.empty)
      List(unique, copy).foreach { e =>
        assertEquals(validate(e), Right(()))
        assert(Alpha.eqv[Unit](program, e))
      }
      val values = ToValue.traverse(List(program, unique, copy)) { (_, _, _) =>
        fail("unexpected global")
      }
      assertEquals(values.map(_.value), List.fill(3)(Value.VInt(ns.min.min(0))))
    }
  }

  test("deep mixed expressions and predicates are stack safe") {
    val v = LocalAnon(0)
    val m = LocalAnonMut(0)
    val deep = (0 until 20000).foldLeft[Expr[Unit]](Expr.UnitExpr) { (tail, _) =>
      Let(Left(v), Expr.UnitExpr, Always(LetMutBool(m, SetMut(m, v)), tail))
    }
    val unique = uniquify(deep)
    val (copy, _) = freshen(deep, Supply.empty)
    assertEquals(validate(unique), Right(()))
    assertEquals(validate(copy), Right(()))
    assert(Alpha.eqv[Unit](deep, unique))
    assert(Alpha.eqv[Unit](deep, copy))
    assertEquals(MatchlessTreeDiff[Unit](unique, uniquify(unique)), None)
  }
}
