package dev.bosatsu.matchless

import cats.{Eq, Hash}
import cats.collections.HashMap
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Lit, PackageName, Value}
import dev.bosatsu.EqCompare.given
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class AlphaTest extends munit.ScalaCheckSuite {
  import Syntax.{ml, mlBool}

  private val generated = new MatchlessEdnGen(Gen.chooseNum(-2, 2))
  private val expressions = Alpha.exprHash[Unit]
  private val predicates = Alpha.boolHash[Unit]

  private def laws[T](h: Hash[T], a: T, b: T, c: T): Unit = {
    assert(h.eqv(a, a))
    def check(x: T, y: T): Boolean = {
      val same = h.eqv(x, y)
      assertEquals(same, h.eqv(y, x))
      if (same) assertEquals(h.hash(x), h.hash(y))
      same
    }
    val ab = check(a, b)
    val bc = check(b, c)
    val ac = check(a, c)
    if (ab) assertEquals(ac, bc)
    if (bc) assertEquals(ab, ac)
    val map = HashMap.empty[T, Int](using h).updated(a, 1).updated(b, 2)
    assertEquals(map.get(a), Some(if (ab) 2 else 1))
    assertEquals(map.get(b), Some(2))
  }

  generated.exprRoots(4).foreach { case (kind, gen) =>
    property(s"alpha Hash laws for $kind") {
      forAll(gen, gen, gen)((a, b, c) => laws(Alpha.exprHash[Int], a, b, c))
    }

    property(s"renaming preserves equality and hash for $kind") {
      forAll(gen, AlphaRename.gen) { (e, r) =>
        checkRename(Alpha.exprHash[Int], e, r.expr(e))
        checkWithBindings(e, r)
      }
    }
  }

  generated.boolRoots(4).foreach { case (kind, gen) =>
    property(s"alpha Hash laws for predicate $kind") {
      forAll(gen, gen, gen)((a, b, c) => laws(Alpha.boolHash[Int], a, b, c))
    }

    property(s"renaming preserves equality and hash for predicate $kind") {
      forAll(gen, AlphaRename.gen) { (b, r) =>
        checkRename(Alpha.boolHash[Int], b, r.bool(b))
        checkWithBindings(Always(b, Expr.UnitExpr), r)
      }
    }
  }

  private def checkRename[T](h: Hash[T], original: T, renamed: T): Unit = {
    assert(h.eqv(original, renamed))
    assertEquals(h.hash(original), h.hash(renamed))
    assertEquals(HashMap.empty[T, Int](using h).updated(original, 1).get(renamed), Some(1))
  }

  // A raw tree often has no binders. Also test it with its references in
  // scope, including writes, string outputs and nested closure captures.
  private def checkWithBindings(e: Expr[Int], r: AlphaRename): Unit = {
    val bound = ExprTraversal.foldNodes(e, e) {
      case (in, Local(n)) => Let(Right(n), Expr.UnitExpr, in)
      case (in, a: LocalAnon) => Let(Left(a), Expr.UnitExpr, in)
      case (in, m: LocalAnonMut) => LetMut(m, in)
      case (in, _) => in
    }
    checkRename(Alpha.exprHash[Int], bound, r.expr(bound))
  }

  property("renaming preserves evaluation and distinct bindings stay distinguishable") {
    // Repeated names give shadowing. Each binder holds its position, so
    // reading a different binding always changes the observable result.
    type Variable = Local | LocalAnon | LocalAnonMut
    val variable: Gen[Variable] = Gen.oneOf(
      Local(Identifier.Name("x")),
      Local(Identifier.Name("y")),
      LocalAnon(0),
      LocalAnon(1),
      LocalAnonMut(0),
      LocalAnonMut(1)
    )
    val programs = for {
      bindings <- Gen.nonEmptyListOf(variable)
      x <- Gen.oneOf(bindings)
      y <- Gen.oneOf(bindings)
    } yield (bindings, x, y)

    forAll(programs, AlphaRename.gen) { case ((bindings, x, y), r) =>
      def read(target: Variable): Expr[Unit] =
        bindings.zipWithIndex.foldRight[Expr[Unit]](target) { case ((v, i), in) =>
          val value = Literal(Lit.Integer(i.toLong))
          v match {
            case Local(n) => Let(Right(n), value, in)
            case a: LocalAnon => Let(Left(a), value, in)
            case m: LocalAnonMut => LetMut(m, Always(SetMut(m, value), in))
          }
        }

      val original = read(x)
      val renamed = r.expr(original)
      val other = r.expr(read(y))
      assert(!Eq[Expr[Unit]].eqv(original, renamed))
      checkRename(expressions, original, renamed)
      val values = ToValue.traverse(List(original, renamed, other)) { (_, _, _) =>
        fail("unexpected global")
      }.map(_.value)
      val expected = Value.VInt(bindings.lastIndexOf(x))
      assertEquals(values, List(expected, expected, Value.VInt(bindings.lastIndexOf(y))))
      assertEquals(expressions.eqv(original, other), Eq[Value].eqv(values.head, values.last))
    }
  }

  // Generate equivalent triples deliberately. Independent random trees
  // almost never exercise the implication in transitivity or hash agreement.
  private def equivalent[T](h: Hash[T], a: T, b: T, c: T): Unit = {
    assert(h.eqv(a, b))
    assert(h.eqv(b, c))
    laws(h, a, b, c)
  }

  property("parameter positions determine the bindings in a nested capture list") {
    val indices = Gen.nonEmptyListOf(Gen.choose(0, 4))
    forAll(indices, indices) { (xs, ys) =>
      def fn(prefix: String, positions: List[Int]): Expr[Unit] = {
        val names = List.tabulate(5)(i => Identifier.Name(s"$prefix$i"))
        val captures = positions.map(i => Local(names(i)))
        val body = Lambda(captures, None, NonEmptyList.one(names.head), ClosureSlot(0))
        Lambda(Nil, Some(names.head), NonEmptyList.fromListUnsafe(names.tail), body)
      }
      val a = fn("a", xs)
      equivalent(expressions, a, fn("b", xs), fn("c", xs))
      assertEquals(expressions.eqv(a, fn("b", ys)), xs == ys)
    }
  }

  property("renaming nested immutable and mutable binders preserves both hashes") {
    val variable = Gen.oneOf("x", "y", "%0", "%7")
    val names = for {
      x <- variable
      y <- variable
      i <- Gen.choose(0, 7)
    } yield (x, y, i)

    forAll(names, names, names) { (a, b, c) =>
      def expr(ns: (String, String, Int)): Expr[Unit] = {
        val (x, y, i) = ns
        MatchlessEdnLaws.read(MatchlessEdn.parseExpr[Unit](
          s"(let [$x input $y (f $x)] (let-mut [!$i] (do (set! !$i $y) !$i)))"
        ))
      }
      def pred(ns: (String, String, Int)): BoolExpr[Unit] = {
        val (x, y, i) = ns
        MatchlessEdnLaws.read(MatchlessEdn.parseBool[Unit](
          s"(let [$x input $y (f $x)] (let-mut [!$i] (and (set! !$i $y) (= !$i 1))))"
        ))
      }
      equivalent(expressions, expr(a), expr(b), expr(c))
      equivalent(predicates, pred(a), pred(b), pred(c))
    }
  }

  test("parameters, recursive names and captures bind in different scopes") {
    equivalent(expressions, Expr.Identity, ml"(fn [x] x)", ml"(fn [y] y)")
    assert(!Eq[Expr[Unit]].eqv(ml"(fn [x] x)", ml"(fn [y] y)"))
    equivalent(
      expressions,
      ml"(fn f [a] (fn [a] {:captures [a f]} (slot-1 [slot-0 a])))",
      ml"(fn g [b] (fn [c] {:captures [b g]} (slot-1 [slot-0 c])))",
      ml"(fn h [b] (fn [h] {:captures [b h]} (slot-1 [slot-0 h])))"
    )
    assert(Alpha.eqv[Unit](ml"(fn f [f] f)", ml"(fn g [x] x)"))
    assert(!expressions.eqv(ml"(fn f [f] f)", ml"(fn g [x] g)"))
    assert(!expressions.eqv(ml"(fn [a b] a)", ml"(fn [a b] b)"))
    assert(!expressions.eqv(
      ml"(fn [x] {:captures [a]} slot-0)",
      ml"(fn [x] {:captures [b]} slot-0)"
    ))
    assert(!expressions.eqv(
      ml"(fn [x] {:captures [a b]} slot-0)",
      ml"(fn [x] {:captures [a b]} slot-1)"
    ))
  }

  test("shared subtrees, shadowing, free IDs and predicate scope") {
    val x = ml"x"
    assert(!expressions.eqv(ml"(let [x 0] $x)", ml"(let [y 0] $x)"))
    assert(!expressions.eqv(ml"(let [x x] x)", ml"(let [y y] y)"))
    assert(!expressions.eqv(ml"(let [%0 1] %0)", ml"(let [x 1] %0)"))
    assert(!expressions.eqv(ml"(let-mut [!0] !0)", ml"(let-mut [!1] !0)"))
    assert(!expressions.eqv(
      ml"(let [x 1 x 2 y 3] x)",
      ml"(let [x 1 x 2 y 3] y)"
    ))
    assert(!expressions.eqv(
      ml"(if (let [x 1] (= x 1)) x 0)",
      ml"(if (let [y 1] (= y 1)) y 0)"
    ))
    assert(!expressions.eqv(ml"%1", ml"!1"))
    assert(!expressions.eqv(ml"%1", ml"%2"))
    assert(!expressions.eqv(ml"!1", ml"!2"))
    assert(!expressions.eqv(x, Local(Identifier.Synthetic("x"))))
  }

  test("cell targets, loop results and optional string outputs count as references") {
    equivalent(
      expressions,
      ml"(let-mut [!1 !2] (do (while !1 (do (set! !2 !1) nil)) !2))",
      ml"(let-mut [!3 !4] (do (while !3 (do (set! !4 !3) nil)) !4))",
      ml"(let-mut [!2 !1] (do (while !2 (do (set! !1 !2) nil)) !1))"
    )
    assert(!expressions.eqv(
      ml"(let-mut [!1 !2] (do (while !1 nil) !2))",
      ml"(let-mut [!1 !2] (do (while !1 nil) !1))"
    ))
    assert(!predicates.eqv(mlBool"(set! !1 0)", mlBool"(set! !2 0)"))
    val find = mlBool"""(let-mut [!1] (str/find? :prefix s str/zero nil "a" !1 nil))"""
    assert(predicates.eqv(find,
      mlBool"""(let-mut [!2] (str/find? :prefix s str/zero nil "a" !2 nil))"""
    ))
    assert(!predicates.eqv(find,
      mlBool"""(let-mut [!1] (str/find? :prefix s str/zero nil "a" nil !1))"""
    ))
    assert(!predicates.eqv(
      mlBool"(str/next? :advance s str/zero !0 nil)",
      mlBool"(str/next? :advance s str/zero nil !0)"
    ))
  }

  test("global origins use the supplied Hash, including collisions") {
    given Hash[String] with {
      def hash(s: String): Int = 0
      def eqv(a: String, b: String): Boolean = a.length == b.length
    }
    def global(s: String): Expr[String] =
      Global(s, PackageName.parts("Test"), Identifier.Name("f"))
    val h = Alpha.exprHash[String]
    val a = global("a")
    val b = global("b")
    val c = global("cc")
    assert(h.eqv(a, b))
    assert(!h.eqv(a, c))
    assertEquals(h.hash(a), h.hash(c))
    val table = HashMap.empty[Expr[String], Int](using h).updated(a, 1).updated(c, 2)
    assertEquals(table.get(b), Some(1))
    assertEquals(table.get(c), Some(2))
    assert(!expressions.eqv(ml"Test/f", ml"Test/g"))
    assert(!expressions.eqv(ml"Test/f", ml"Other/f"))
  }

  test("literal identity includes all Float64 bits") {
    def lit(bits: Long) = Literal(Lit.Float64.fromRawLongBits(bits))
    assert(!expressions.eqv(lit(0L), lit(Long.MinValue)))
    assert(!expressions.eqv(lit(0x7ff8000000000000L), lit(0x7ff8000000000001L)))
  }

  test("deep alternating expressions and predicates are stack safe") {
    def deep(id: Long): Expr[Unit] = {
      val n = LocalAnon(id)
      (0 until 20000).foldLeft[Expr[Unit]](n) { (acc, _) =>
        Let(Left(n), Expr.UnitExpr, Always(SetMut(LocalAnonMut(0), acc), n))
      }
    }
    val a = deep(1)
    val b = deep(2)
    assert(expressions.eqv(a, b))
    assertEquals(expressions.hash(a), expressions.hash(b))
  }
}
