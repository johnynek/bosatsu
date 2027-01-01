package dev.bosatsu.matchless

import dev.bosatsu.{
  Identifier,
  Lit,
  matchless as Matchless,
  PackageName,
  Par,
  Platform,
  PredefImpl,
  RecursionKind,
  TestUtils,
  TypedExpr,
  Value
}
import dev.bosatsu.EqCompare.given
import cats.{Eq, Eval, Order}
import Syntax.{ml, mlBool}
import cats.data.NonEmptyList
import dev.bosatsu.graph.Toposort
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.rankn.Type
import scala.collection.immutable.SortedMap
import scala.concurrent.duration.DurationInt

class MatchlessRegressionTest extends munit.FunSuite {
  override val munitTimeout = 2.minutes

  private def nestedLetMut(depth: Int): Matchless.Expr[Unit] =
    (0 until depth).foldLeft[Matchless.Expr[Unit]](ml"nil") {
      case (acc, idx) =>
        Matchless.LetMut(Matchless.LocalAnonMut(idx.toLong), acc)
    }

  private def nestedLet(depth: Int): Matchless.Expr[Unit] =
    (0 until depth).foldLeft[Matchless.Expr[Unit]](ml"nil") {
      case (acc, idx) =>
        Matchless.Let(
          Identifier.synthetic(s"issue1652_$idx"),
          ml"nil",
          acc
        )
    }

  private def nestedLetMutBool(depth: Int): Matchless.BoolExpr[Unit] =
    (0 until depth).foldLeft[Matchless.BoolExpr[Unit]](mlBool"true") {
      case (acc, idx) =>
        Matchless.LetMutBool(Matchless.LocalAnonMut(idx.toLong), acc)
    }

  private def nestedTypedLet(depth: Int): TypedExpr[Unit] = {
    val intT = Type.IntType
    val base = TypedExpr.Literal(Lit.fromInt(0), intT, ())

    (0 until depth).foldRight(base: TypedExpr[Unit]) { (idx, in) =>
      val n = Identifier.synthetic(s"typed_let_$idx")
      TypedExpr.Let(
        n,
        TypedExpr.Literal(Lit.fromInt(idx), intT, ()),
        in,
        RecursionKind.NonRecursive,
        ()
      )
    }
  }

  private def assertMatchlessFromLetNoStackOverflow(
      te: TypedExpr[Unit],
      stackBytes: Long
  ): Unit = {
    val variantOf: (PackageName, Identifier.Constructor) => Option[DataRepr] = {
      case (PackageName.PredefName, Identifier.Constructor("EmptyList")) =>
        Some(DataRepr.Enum(0, 0, List(0, 1)))
      case (PackageName.PredefName, Identifier.Constructor("NonEmptyList")) =>
        Some(DataRepr.Enum(1, 2, List(0, 1)))
      case _ =>
        Some(DataRepr.Struct(0))
    }

    @volatile var failure: Option[Throwable] = None

    val thread = new Thread(
      null,
      new Runnable {
        def run(): Unit =
          try {
            Lowering.fromLet(
              (),
              Identifier.Name("out"),
              RecursionKind.NonRecursive,
              te
            )(variantOf): Unit
            ()
          } catch {
            case t: Throwable =>
              failure = Some(t)
          }
      },
      "matchless-fromLet-small-stack",
      stackBytes
    )

    thread.start()
    thread.join()

    failure match {
      case Some(_: StackOverflowError) =>
        fail("Lowering.fromLet should not overflow on deeply nested TypedExpr lets")
      case Some(other) =>
        fail(s"unexpected failure compiling deep TypedExpr let-chain: $other")
      case None =>
        ()
    }
  }

  private def assertReuseConstructorsNoStackOverflow(
      expr: Matchless.Expr[Unit]
  ): Unit =
    try {
      ReuseConstructors.reuseConstructors(expr): Unit
      ()
    } catch {
      case _: StackOverflowError =>
        fail(
          "reuseConstructors should not overflow on deeply nested expressions"
        )
    }

  private def assertToValueNoStackOverflow(
      expr: Matchless.Expr[Unit]
  ): Unit =
    try {
      val evaluated =
        ToValue
          .traverse(Vector(expr))((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)
      assertEquals(evaluated, Vector(Value.UnitValue))
    } catch {
      case _: StackOverflowError =>
        fail(
          "ToValue should not overflow on deeply nested expressions"
        )
    }

  private def countWhileExprs(e: Matchless.Expr[Unit]): Int =
    e match {
      case Matchless.WhileExpr(cond, effectExpr, _) =>
        1 + countBoolWhileExprs(cond) + countWhileExprs(effectExpr)
      case Matchless.Lambda(captures, _, _, body) =>
        captures.map(countWhileExprs).sum + countWhileExprs(body)
      case Matchless.App(fn, args) =>
        countWhileExprs(fn) + args.toList.map(countWhileExprs).sum
      case Matchless.Let(_, expr, in) =>
        countWhileExprs(expr) + countWhileExprs(in)
      case Matchless.LetMut(_, in) =>
        countWhileExprs(in)
      case Matchless.If(cond, t, f) =>
        countBoolWhileExprs(cond) + countWhileExprs(t) + countWhileExprs(f)
      case Matchless.Always(cond, thenExpr) =>
        countBoolWhileExprs(cond) + countWhileExprs(thenExpr)
      case v: Matchless.StringSlice[Unit] => v.inputs.map(countWhileExprs).sum
      case Matchless.PrevNat(of) =>
        countWhileExprs(of)
      case _ =>
        0
    }

  private def countBoolWhileExprs(b: Matchless.BoolExpr[Unit]): Int =
    b match {
      case Matchless.Compare(_, left, _, right) =>
        countWhileExprs(left) + countWhileExprs(right)
      case Matchless.EqualsNat(expr, _) =>
        countWhileExprs(expr)
      case Matchless.And(left, right) =>
        countBoolWhileExprs(left) + countBoolWhileExprs(right)
      case Matchless.CheckVariantSet(expr, _, _, _) =>
        countWhileExprs(expr)
      case v: Matchless.StringTest[Unit] => v.inputs.map(countWhileExprs).sum
      case Matchless.SetMut(_, expr) =>
        countWhileExprs(expr)
      case Matchless.LetBool(_, value, in) =>
        countWhileExprs(value) + countBoolWhileExprs(in)
      case Matchless.LetMutBool(_, in) =>
        countBoolWhileExprs(in)
      case Matchless.TrueConst =>
        0
    }

  private def countSelfRecursiveCalls(expr: Matchless.Expr[Unit]): Int = {
    def loopBool(
        b: Matchless.BoolExpr[Unit],
        activeRecNames: Set[Identifier.Bindable]
    ): Int =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          loopExpr(left, activeRecNames) + loopExpr(right, activeRecNames)
        case Matchless.EqualsNat(expr, _) =>
          loopExpr(expr, activeRecNames)
        case Matchless.And(left, right) =>
          loopBool(left, activeRecNames) + loopBool(right, activeRecNames)
        case Matchless.CheckVariantSet(expr, _, _, _) =>
          loopExpr(expr, activeRecNames)
        case v: Matchless.StringTest[Unit] => v.inputs.map(loopExpr(_, activeRecNames)).sum
        case Matchless.SetMut(_, expr) =>
          loopExpr(expr, activeRecNames)
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value, activeRecNames) + loopBool(in, activeRecNames)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in, activeRecNames)
        case Matchless.TrueConst =>
          0
      }

    def loopExpr(
        e: Matchless.Expr[Unit],
        activeRecNames: Set[Identifier.Bindable]
    ): Int =
      e match {
        case Matchless.Lambda(captures, recursiveName, args, body) =>
          val argNames = args.toList.toSet
          val recNamesInLambda = activeRecNames -- argNames
          val recNamesInBody =
            recursiveName match {
              case Some(fnName) if !argNames(fnName) => recNamesInLambda + fnName
              case _                                  => recNamesInLambda
            }
          captures.map(loopExpr(_, recNamesInLambda)).sum +
            loopExpr(body, recNamesInBody)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond, activeRecNames) + loopExpr(effectExpr, activeRecNames)
        case Matchless.App(fn, args) =>
          val headCallsSelf = fn match {
            case Matchless.Local(fnName) if activeRecNames(fnName) => 1
            case _                                                 => 0
          }
          headCallsSelf + loopExpr(fn, activeRecNames) + args.toList
            .map(loopExpr(_, activeRecNames))
            .sum
        case Matchless.Let(Right(name), value, in) =>
          loopExpr(value, activeRecNames) + loopExpr(in, activeRecNames - name)
        case Matchless.Let(_, value, in) =>
          loopExpr(value, activeRecNames) + loopExpr(in, activeRecNames)
        case Matchless.LetMut(_, in) =>
          loopExpr(in, activeRecNames)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond, activeRecNames) +
            loopExpr(thenExpr, activeRecNames) +
            loopExpr(elseExpr, activeRecNames)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on, activeRecNames) + cases.iterator.map {
            case (_, branch) =>
              loopExpr(branch, activeRecNames)
          }.sum + default.fold(0)(loopExpr(_, activeRecNames))
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond, activeRecNames) + loopExpr(thenExpr, activeRecNames)
        case v: Matchless.StringSlice[Unit] => v.inputs.map(loopExpr(_, activeRecNames)).sum
        case Matchless.PrevNat(of) =>
          loopExpr(of, activeRecNames)
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopExpr(arg, activeRecNames)
        case Matchless.GetStructElement(arg, _, _) =>
          loopExpr(arg, activeRecNames)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.ClosureSlot(_) | Matchless.LocalAnon(_) |
            Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.CursorZero |
            Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          0
      }

    loopExpr(expr, Set.empty)
  }

  private def collectBoolExprs(
      expr: Matchless.Expr[Unit]
  ): List[Matchless.BoolExpr[Unit]] = {
    def loopCheap(cheap: Matchless.CheapExpr[Unit]): List[Matchless.BoolExpr[Unit]] =
      cheap match {
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopCheap(arg)
        case Matchless.GetStructElement(arg, _, _) =>
          loopCheap(arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.ClosureSlot(_) | Matchless.LocalAnon(_) |
            Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.CursorZero =>
          Nil
      }

    def loopBool(boolExpr: Matchless.BoolExpr[Unit]): List[Matchless.BoolExpr[Unit]] = {
      val nested =
        boolExpr match {
          case Matchless.Compare(_, left, _, right) =>
            loopCheap(left) ++ loopCheap(right)
          case Matchless.EqualsNat(expr, _) =>
            loopCheap(expr)
          case Matchless.And(left, right) =>
            loopBool(left) ++ loopBool(right)
          case Matchless.CheckVariantSet(expr, _, _, _) =>
            loopCheap(expr)
          case v: Matchless.StringTest[Unit] => v.inputs.flatMap(loopExpr)
          case Matchless.SetMut(_, expr) =>
            loopExpr(expr)
          case Matchless.LetBool(_, value, in) =>
            loopExpr(value) ++ loopBool(in)
          case Matchless.LetMutBool(_, in) =>
            loopBool(in)
          case Matchless.TrueConst =>
            Nil
        }

      boolExpr :: nested
    }

    def loopExpr(e: Matchless.Expr[Unit]): List[Matchless.BoolExpr[Unit]] =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.toList.flatMap(loopExpr) ++ loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) ++ loopExpr(effectExpr)
        case Matchless.App(fn, args) =>
          loopExpr(fn) ++ args.toList.flatMap(loopExpr)
        case Matchless.Let(_, value, in) =>
          loopExpr(value) ++ loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) ++ loopExpr(thenExpr) ++ loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopCheap(on) ++ cases.toList.flatMap { case (_, branch) =>
            loopExpr(branch)
          } ++ default.toList.flatMap(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) ++ loopExpr(thenExpr)
        case v: Matchless.StringSlice[Unit] => v.inputs.flatMap(loopExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[Unit]) =>
          Nil
      }

    loopExpr(expr)
  }

  test("polymorphic recursion lowers to while in Matchless without self-calls") {
    TestUtils.checkMatchless("""
struct Box[a](box: a)

enum Nat: Z, S(n: Nat)

def box_more[a](n: Nat, b: Box[a]) -> Nat:
  loop n:
    case Z: Z
    case S(n): box_more(n, Box(b))
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("box_more"))
      val whileCount = countWhileExprs(expr)
      assertEquals(whileCount, 1, expr.toString)
      val selfCallCount = countSelfRecursiveCalls(expr)
      assertEquals(selfCallCount, 0, expr.toString)
    }
  }

  test("issue 2813: grouped polymorphic tail calls become a while after erasure") {
    TestUtils.checkMatchless("""
struct Box[a](value: a)

def poly[a](x: a)(xs: List[Int], acc: Int) -> Int:
  loop xs:
    case []: acc
    case [h, *t]: poly(Box(x))(t, acc.add(h))

# Normalizing the final lambda can move the match on xs outside it.
def earlier[a](xs: List[Int], x: a)(acc: Int) -> Int:
  loop xs:
    case []: acc
    case [h, *t]: earlier(t, Box(x))(acc.add(h))

def forward[a](xs: List[Int], x: a)(acc: Int) -> Int:
  loop xs:
    case []: acc
    case [h, *t]: (n -> forward(t, Box(x))(n))(acc.add(h))

def local(bias: Int, items: List[Int]) -> Int:
  def go[a](xs: List[Int], x: a)(acc: Int) -> Int:
    loop xs:
      case []: acc.add(bias)
      case [h, *t]: go(t, Box(x))(acc.add(h))
  go(items, 0)(0)

# The Unit lambda keeps incr between the groups after let floating.
# Lifting bias into the first group would make incr read a loop slot.
def captured(bias: Int, items: List[Int]) -> Int:
  def go[a](u: Unit)(xs: List[Int], x: a, acc: Int) -> Int:
    incr = bias.add(1)
    loop xs:
      case []: acc.add(incr)
      case [_, *t]: go(u)(t, Box(x), acc.add(incr).add(incr))
  go(())(items, 1, 0)

main = (poly, earlier, forward, local, captured)
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      List("poly", "earlier", "forward", "local", "captured").foreach { name =>
        val fn = Identifier.Name(name)
        val expr = byName(fn)
        assertEquals(countWhileExprs(expr), 1, expr.toString)
        assertEquals(countSelfRecursiveCalls(expr), 0, expr.toString)
        assert(!Matchless.Expr.referencesBindable(expr, fn), expr.toString)
      }
    }
  }

  test("issue 2813: the loop state can be wider than a single function") {
    val args = (1 until Type.FnType.MaxSize).map(i => s"n$i")
    val params = args.map(n => s"$n: Int").mkString(", ")
    TestUtils.checkMatchless(s"""
def wide(bias: Int, items: List[Int]) -> Int:
  def go[a](x: a, $params)(xs: List[Int]) -> Int:
    loop xs:
      case []: n1.add(bias)
      case [_, *t]: go((x, x), ${args.mkString(", ")})(t)
  go(0, ${args.indices.mkString(", ")})(items)

main = wide
""") { binds =>
      val expr = binds(TestUtils.testPackage).toMap.apply(Identifier.Name("wide"))
      assertEquals(countWhileExprs(expr), 1, expr.toString)
      assertEquals(countSelfRecursiveCalls(expr), 0, expr.toString)
    }
  }

  test("a string fold can only discard the suffix when the result ignores it") {
    TestUtils.checkMatchless("""
def count(rest: String, n: Int) -> Int:
  loop rest:
    case "": n
    case "$.{_}${tail}": count(tail, n.add(1))

def keep(rest: String, n: Int) -> (Int, String):
  loop rest:
    case "": (n, rest)
    case "$.{_}${tail}": keep(tail, n.add(1))

main = (count, keep)
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      def isFold(name: String): Boolean =
        byName(Identifier.Name(name)) match {
          case Matchless.Lambda(_, _, _, body) =>
            StringLoop.unapply(body).isDefined
          case other => fail(s"expected a lambda for $name, found $other")
        }

      assert(isFold("count"))
      assert(!isFold("keep"))
    }
  }

  test("a string fold must consume exactly the tail produced by its step") {
    def fold(slice: Expr[Unit]) = {
      val loop = ml"""
        (let-mut [!0 !1 !2 !3]
          (do (set! !2 s) (set! !3 0) (set! !0 true)
              (while !0
                (if (= !2 "")
                  (do (set! !0 false) (set! !1 !3) nil)
                  (let-mut [!4]
                    (do (assert (let-mut [!5]
                            (and (str/next? :advance !2 str/zero nil !5)
                                 (set! !4 $slice))))
                      (let [tail !4 %6 tail %7 (Bosatsu.Predef/add !3 1)]
                        (do (set! !2 %6) (set! !3 %7) nil))))))
              !1))
      """
      StringLoop.unapply(loop)
    }
    assert(fold(ml"(str/slice !2 !5 nil)").isDefined)
    assertEquals(fold(ml"(str/slice !2 str/zero nil)"), None)
  }

  test("string fold count analysis is stack safe and rejects hidden reads and writes") {
    val n = Matchless.LocalAnonMut(1L)
    val inc = ml"(Bosatsu.Predef/add $n 1)"
    def canCount(test: Matchless.BoolExpr[Unit]): Boolean = {
      val deep = (0 until 20000).foldLeft(test) { (prev, _) =>
        mlBool"(and $prev true)"
      }
      StringLoop.countWhen(n, ml"(if $deep $inc $n)").isDefined
    }

    assert(canCount(mlBool"true"))
    assert(!canCount(mlBool"(= $n 0)"))
    assert(!canCount(mlBool"(set! !2 1)"))
    assert(canCount(mlBool"""(str/next? :advance "x" str/zero nil nil)"""))
    assert(!canCount(mlBool"""(str/next? :advance "x" str/zero !2 nil)"""))
  }

  test("matrix match does not duplicate large terminal fallback") {
    TestUtils.checkMatchless("""
enum L:
  E
  M(tail: L)

enum Nat:
  Z
  S(prev: Nat)

def branch_blowup(args: L) -> Nat:
  match args:
    case M(M(E)): Z
    case _:
      (
        def loop(lst: L, acc: Nat) -> Nat:
          loop lst:
            case E: acc
            case M(tail): loop(tail, S(acc))
        loop(args, Z)
      )
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("branch_blowup"))
      val whileCount = countWhileExprs(expr)
      assertEquals(whileCount, 1, expr.toString)
    }
  }

  test(
    "issue 1652: deep LetMut chain with MakeStruct(0) does not overflow reuseConstructors"
  ) {
    assertReuseConstructorsNoStackOverflow(nestedLetMut(20000))
  }

  test(
    "issue 1652: deep Let chain with MakeStruct(0) does not overflow reuseConstructors"
  ) {
    assertReuseConstructorsNoStackOverflow(nestedLet(20000))
  }

  test(
    "issue 1652: deeply nested LetMutBool condition does not overflow reuseConstructors"
  ) {
    val expr = ml"(if ${nestedLetMutBool(20000)} nil nil)"
    assertReuseConstructorsNoStackOverflow(expr)
  }

  test(
    "issue 1942: deeply nested LetMutBool condition does not overflow ToValue"
  ) {
    val expr = ml"(if ${nestedLetMutBool(20000)} nil nil)"
    assertToValueNoStackOverflow(expr)
  }

  test(
    "issue 1942: deep LetMut chain with MakeStruct(0) does not overflow ToValue"
  ) {
    assertToValueNoStackOverflow(nestedLetMut(20000))
  }

  private def evaluateClosed(expr: Expr[Unit]): Value =
    ToValue.traverse(List(expr))((_, _, _) => fail("unexpected global")).head.value

  test("cursor substitutions preserve closure slots, parameter references and fresh outputs") {
    val fn = ml"""
      (fn [start] {:captures [s]}
        (let-mut [!0]
          (if (str/find? :prefix slot-0 start nil "a" nil !0)
              (str/slice slot-0 !0 nil)
              "")))
    """
    val args = NonEmptyList.one(ml"!0")
    val inlined = ApplyArgs.inlineApplyArgs(fn, args)
    val applied = ApplyArgs.applyArgs(fn, args)
    List(inlined, applied).foreach { expr =>
      val program = ml"""
        (let [s "a👋"]
          (let-mut [!0] (do (set! !0 str/zero) [$expr (str/slice s !0 nil)])))
      """
      assertEquals(evaluateClosed(program), Value.Tuple(Value.Str("👋"), Value.Str("a👋")))
    }
    val name = Identifier.Name("stop")
    val slice = ml"(str/slice s %7 stop)"
    val find = mlBool"""(str/find? :anywhere s %7 stop "a" nil nil)"""
    assert(Expr.referencesBindable(slice, name))
    assert(Expr.referencesLocalAnon(slice, 7L))
    assert(BoolExpr.referencesBindable(find, name))
    assert(BoolExpr.referencesLocalAnon(find, 7L))
    assertEquals(ExprAnalysis.allNames(ml"(if $find $slice nil)"), Set[Identifier.Bindable](Identifier.Name("s"), name))
  }

  test("private cursor programs compile and execute long conjunctions without recursion") {
    val step = mlBool"""(str/find? :prefix "abc" str/zero nil "a" nil !1)"""
    val last = mlBool"""(str/find? :suffix "abc" !1 nil "bc" nil nil)"""
    val checks = (0 until 20000).foldLeft[BoolExpr[Unit]](last) { (rest, _) =>
      mlBool"(and $step $rest)"
    }
    val program = ml"(if (let-mut [!1] $checks) 1 0)"
    assertEquals(evaluateClosed(program), Value.VInt(1))
  }

  test("private character and ordinary mutable cells use the general evaluator") {
    val ch = ml"""
      (if (let-mut [!0]
            (and (str/next? :advance "👋" str/zero !0 nil)
                 (= !0 (char "👋"))))
        1 0)
    """
    val value = ml"""
      (if (let-mut [!0]
            (and (str/next? :advance "👋" str/zero nil nil)
                 (set! !0 3)
                 (int/= !0 3)))
        1 0)
    """
    assertEquals(evaluateClosed(ch), Value.VInt(1))
    assertEquals(evaluateClosed(value), Value.VInt(1))
  }

  test("private cursor slots respect nested mutable scopes") {
    val expr = ml"""
      (let [s "ab"]
        (let-mut [!0]
          (if (let-mut [!1]
                (and (str/next? :advance s str/zero nil !1)
                     (let-mut [!1] (str/find? :prefix s str/zero nil "ab" nil !1))
                     (set! !0 (str/slice s !1 nil))))
              !0 "")))
    """
    assertEquals(evaluateClosed(expr), Value.Str("b"))
  }

  test("ill-typed cursor inputs in raw Matchless have descriptive interpreter errors") {
    def check(expr: Expr[Unit], message: String): Unit = {
      val error = intercept[RuntimeException](evaluateClosed(expr))
      assert(error.getMessage.contains(message), error.getMessage)
    }
    check(ml"(str/slice 1 str/zero nil)", "expected string")
    check(ml"""(let [i "x"] (str/slice "abc" i nil))""", "expected position")
    check(ml"""(let [i 0] (str/slice "abc" i nil))""", "expected position")
  }

  test("cursor failures preserve every output and short-circuit later writes") {
    val misses = List(
      mlBool"""(str/find? :prefix "ab" str/zero nil "b" nil !0)""",
      mlBool"""(and (str/find? :prefix "ab" str/zero nil "a" nil !2) (str/find? :suffix "ab" !2 nil "ab" !1 nil))""",
      mlBool"""(and (str/find? :prefix "a👋b" str/zero nil "a" nil !2) (str/find? :anywhere "a👋b" str/zero !2 "a👋" !0 !1))""",
      mlBool"""(and (str/find? :prefix "a👋b" str/zero nil "a" nil !2)
                    (str/find? :prefix "a👋b" str/zero !2 "a👋" !0 !1))""",
      mlBool"""(and (str/find? :prefix "a👋b" str/zero nil "a" nil !2)
                    (str/find? :suffix "a👋b" !2 str/zero "" !0 !1))""",
      mlBool"""(str/next? :advance "" str/zero !0 !1)""",
      mlBool"""(str/next? :require-end "" str/zero !0 !1)""",
      mlBool"""(str/next? :require-end "👋x" str/zero !0 !1)"""
    )
    misses.foreach { miss =>
      val program = ml"""
        (let-mut [!0 !1 !2]
          (do (set! !0 7) (set! !1 8)
              (if (and $miss (set! !0 9)) nil [!0 !1])))
      """
      assertEquals(evaluateClosed(program), Value.Tuple(Value.VInt(7), Value.VInt(8)))
    }
  }

  test("cursor reads precede writes and captures preserve code point boundaries") {
    val program = ml"""
      (let [s "a👋b"]
        (let-mut [!0 !1 !2 !3]
          (if (and (str/find? :prefix s str/zero nil "a" nil !0)
                   (str/find? :suffix s !0 nil "b" !1 !3)
                   (str/find? :anywhere s !0 !1 "👋" !0 !1)
                   (str/next? :advance s !0 !2 !0))
            [!2 (str/slice s !0 !3) (str/slice s !1 nil)]
            nil)))
    """
    assertEquals(evaluateClosed(program), Value.Tuple(Value.Str("👋"), Value.Str("b"), Value.Str("b")))
    val empty = ml"""
      (let [s "👋"]
        (let-mut [!0 !1]
          (if (and (str/next? :require-end s str/zero nil !0)
                   (str/find? :anywhere s !0 !0 "" !0 !1))
              [(str/slice s str/zero !0) (str/slice s !1 nil)] nil)))
    """
    assertEquals(evaluateClosed(empty), Value.Tuple(Value.Str("👋"), Value.Str("")))
  }

  test("anchored searches honor both bounds and exact steps can start inside a string") {
    val program = ml"""
      (let [s "a👋b"]
        (let-mut [!0 !1 !2 !3]
          (if (and (str/find? :prefix s str/zero nil "a" nil !0)
                   (str/find? :suffix s !0 nil "b" !1 nil)
                   (str/find? :prefix s !0 !1 "👋" !2 !3)
                   (str/find? :suffix s str/zero !3 "👋" !3 !0)
                   (str/next? :require-end s !0 !1 !0))
            [(str/slice s !2 !0) (str/slice s str/zero !3) !1]
            nil)))
    """
    assertEquals(evaluateClosed(program),
      Value.Tuple(Value.Str("👋b"), Value.Str("a"), Value.Str("b")))
  }

  test("private cursor slots can advance in place and preserve a capture on failure") {
    val fn = ml"""
      (fn [s]
        (let-mut [!0]
          (do (set! !0 "#")
              (if (let-mut [!1 !2]
                    (and (str/find? :prefix s str/zero nil "a" nil !1)
                         (str/next? :advance s !1 nil !1)
                         (str/find? :suffix s !1 nil "b" !2 nil)
                         (set! !0 (str/slice s !1 !2))
                         (str/find? :anywhere s !1 !2 "=" nil nil)))
                  [true !0]
                  [false !0]))))
    """
    val run = evaluateClosed(fn).asFn
    def check(s: String, hit: Boolean, capture: String): Unit =
      assertEquals(run(NonEmptyList.one(Value.Str(s))),
        Value.Tuple(evaluateClosed(if (hit) ml"true" else ml"false"), Value.Str(capture)))
    check("a👋x=yb", true, "x=y")
    check("a", false, "#")
    check("a👋xb", false, "x")
    check("ab", false, "#")
  }

  test("string output cells are writes, optional, and distinct") {
    val writes = mlBool"""(str/find? :anywhere s str/zero nil "x" !0 nil)"""
    val reads = mlBool"""(str/find? :anywhere s !0 nil "x" nil nil)"""
    assert(Expr.hasSideEffect(writes))
    assert(!Expr.readsMutable(ml"(when $writes nil)"))
    assert(!Expr.hasSideEffect(reads))
    assert(Expr.readsMutable(ml"(when $reads nil)"))
    assert(Syntax.tryMlBool("""(str/find? :anywhere s str/zero nil "x" !0 !0)""").isFailure)
    assert(Syntax.tryMlBool("(str/next? :advance s str/zero !1 !1)").isFailure)
    assert(Syntax.tryMlBool("(str/find? :prefix s str/zero nil x nil nil)").isFailure)
    assert(Syntax.tryMlBool("""(str/find? :unknown s str/zero nil "x" nil nil)""").isFailure)
    assert(Syntax.tryMlBool("(str/next? :unknown s str/zero nil nil)").isFailure)
    assert(Syntax.tryMlBool("(cursor/= !0 !1)").isFailure)
  }

  test("stability is stack safe and distinguishes cell binders, targets and reads") {
    val cell = LocalAnonMut(0L)
    val pure = nestedLetMut(20000)
    assert(Expr.isStable(pure))
    val write = ml"(do (set! !0 1) nil)"
    val deep = (0 until 20000).foldLeft(write) { (body, _) =>
      LetMut(cell, body)
    }
    assert(!Expr.readsMutable(deep))
    assert(Expr.hasSideEffect(deep))
    assert(!Expr.isStable(deep))
    val read = ml"(if (int/< 1 !0) nil nil)"
    assert(Expr.readsMutable(read))
    assert(!Expr.hasSideEffect(read))
    assert(!Expr.isStable(read))
  }

  test("lambdaDemand lists the closures that capture only parameters") {
    def closures(fn: Expr[Unit]): List[Map[Int, Int]] =
      fn match {
        case lam: Matchless.Lambda[Unit] =>
          ParamDemand.lambdaDemand(lam).closuresOverParams
        case other => fail(s"expected a lambda, found: $other")
      }

    // the shape of get_or: the fallback closure holds the default alone
    assertEquals(
      closures(ml"""
        (fn [xs idx default]
          (Helper/get_or_else xs idx (fn [i] {:captures [default]} slot-0)))
      """),
      List(Map(2 -> 1))
    )
    // every slot must be a parameter, however many there are
    assertEquals(
      closures(ml"""
        (fn [a b]
          (Helper/run (fn [i] {:captures [a b]} (Helper/pair slot-0 slot-1))))
      """),
      List(Map(0 -> 1, 1 -> 1))
    )
    // each parameter comes with the number of reads of its slot, counted
    // as far as two. Creating the inner closure is one read, whatever that
    // closure does with it
    assertEquals(
      closures(ml"""
        (fn [a b c]
          (Helper/run (fn [i] {:captures [a b c]}
            (Helper/pair (slot-0 (slot-0 (slot-0 i))) (fn [j] {:captures [slot-1]} (slot-0 (slot-0 j)))))))
      """),
      List(Map(0 -> 2, 1 -> 1, 2 -> 0))
    )
    // y keeps its slot whatever the caller passes for b
    assertEquals(
      closures(ml"""
        (fn [a b]
          (let [y (Helper/make a)]
            (Helper/run (fn [i] {:captures [b y]} slot-0))))
      """),
      Nil
    )
    // where the closure is created, a is the let and not the parameter
    assertEquals(
      closures(ml"""
        (fn [a]
          (let [a (Helper/make a)]
            (Helper/run (fn [i] {:captures [a]} slot-0))))
      """),
      Nil
    )
    // the inner closure reads the outer one's slot, so only the outer counts
    assertEquals(
      closures(ml"""
        (fn [a]
          (Helper/run (fn [i] {:captures [a]}
            (Helper/run (fn [j] {:captures [slot-0]} slot-0)))))
      """),
      List(Map(0 -> 1))
    )
    // a closure that captures nothing is static already
    assertEquals(closures(ml"(fn [a] (Helper/run (fn [i] i) a))"), Nil)
    // the per-parameter summary is unchanged: a capture is an eager use
    ml"(fn [a] (Helper/run (fn [i] {:captures [a]} slot-0)))" match {
      case lam: Matchless.Lambda[Unit] =>
        val demand = ParamDemand.lambdaDemand(lam)
        assertEquals(demand.params, ParamDemand.parameterDemandSummary(lam))
        assertEquals(demand.params.map(_.eagerUses), Vector(1))
      case other => fail(s"expected a lambda, found: $other")
    }
  }

  test("lambdaDemand lists the parameters that a closure of the body only calls") {
    def called(fn: Expr[Unit]): List[(Int, List[Int])] =
      fn match {
        case lam: Matchless.Lambda[Unit] =>
          ParamDemand.lambdaDemand(lam).calledCaptures.map { case (param, calls) =>
            (param, calls.sorted)
          }
        case other => fail(s"expected a lambda, found: $other")
      }

    // the shape of a callback wrapper: the closure calls the function with
    // two of its three arguments
    assertEquals(
      called(ml"""
        (fn [ary init f]
          (Helper/foldl_idx ary init (fn [acc x i] {:captures [f]} (slot-0 acc x))))
      """),
      List((2, List(2)))
    )
    // what else the closure captures does not matter, and each call counts
    assertEquals(
      called(ml"""
        (fn [f g]
          (Helper/run (fn [i] {:captures [g f]}
            (Helper/pair slot-0 (slot-1 (slot-1 i) i)))))
      """),
      List((0, List(1, 2)))
    )
    // one entry for each closure, so the caller can tell two copies from one
    assertEquals(
      called(ml"""
        (fn [f]
          (Helper/pair
            (fn [i] {:captures [f]} (Helper/run (slot-0 i)))
            (fn [j] {:captures [f]} (Helper/run (slot-0 j)))))
      """),
      List((0, List(1)), (0, List(1)))
    )
    // a function that the closure passes on, returns or captures again has
    // to exist as a value
    assertEquals(
      called(ml"(fn [f] (Helper/run (fn [i] {:captures [f]} (Helper/pair (slot-0 i) slot-0))))"),
      Nil
    )
    assertEquals(
      called(ml"""
        (fn [f]
          (Helper/run (fn [i] {:captures [f]}
            (fn [j] {:captures [slot-0]} (slot-0 j)))))
      """),
      Nil
    )
    // where the closure is created, f is the let and not the parameter
    assertEquals(
      called(ml"""
        (fn [f]
          (let [f (Helper/make f)]
            (Helper/run (fn [i] {:captures [f]} (Helper/run (slot-0 i))))))
      """),
      Nil
    )
    // a parameter that the body calls itself is in no closure
    assertEquals(called(ml"(fn [f a] (Helper/run (f a)))"), Nil)
  }

  test("lambdaDemand counts the uses of a parameter that a loop repeats") {
    // (direct calls, uses that a loop repeats) for each parameter
    def uses(fn: Expr[Unit]): Vector[(Int, Int)] =
      fn match {
        case lam: Matchless.Lambda[Unit] =>
          ParamDemand.lambdaDemand(lam).params.map { demand =>
            (demand.directCalleeUses, demand.loopUses)
          }
        case other => fail(s"expected a lambda, found: $other")
      }

    // The shape of a fold that maps each item: `f` is called for the head
    // before the loop and for each item in it, `combine` only in the loop.
    assertEquals(
      uses(ml"""
        (fn [combine head tail f]
          (let-mut [!0 !1 !2]
            (do
              (set! !1 tail)
              (set! !2 (f head))
              (set! !0 true)
              (while !0
                (if (variant? !1 0 [0 2])
                  (do (set! !0 false) nil)
                  (do
                    (set! !2 (combine !2 (f (get-enum !1 1 0 [0 2]))))
                    (set! !1 (get-enum !1 1 1 [0 2]))
                    nil)))
              !2)))
      """),
      Vector((1, 1), (0, 0), (0, 0), (2, 1))
    )
    // The branch that ends the loop is evaluated once: `finish` is called
    // there, and `step` in the branch that goes on, which also reads
    // `extra` on each pass.
    assertEquals(
      uses(ml"""
        (fn [finish step extra head tail]
          (let-mut [!0 !1 !2 !3]
            (do
              (set! !1 tail)
              (set! !2 head)
              (set! !0 true)
              (while !0
                (if (variant? !1 0 [0 2])
                  (do (set! !0 false) (set! !3 (finish !2)) nil)
                  (do
                    (set! !2 (step !2 extra (get-enum !1 1 0 [0 2])))
                    (set! !1 (get-enum !1 1 1 [0 2]))
                    nil)))
              !3)))
      """),
      Vector((1, 0), (1, 1), (0, 1), (0, 0), (0, 0))
    )
    // The same when the result is bound before the loop is told to end.
    assertEquals(
      uses(ml"""
        (fn [finish step tail]
          (let-mut [!0 !1 !2]
            (do
              (set! !1 tail)
              (set! !0 true)
              (while !0
                (if (variant? !1 0 [0 2])
                  (let [last (finish !1)] (do (set! !0 false) (set! !2 last) nil))
                  (do (set! !1 (step !1)) nil)))
              !2)))
      """),
      Vector((1, 0), (1, 1), (0, 0))
    )
    // A closure that each pass creates captures `f` on each pass, and
    // does not call it there.
    assertEquals(
      uses(ml"""
        (fn [f tail]
          (let-mut [!0 !1 !2]
            (do
              (set! !1 tail)
              (set! !0 true)
              (while !0
                (if (variant? !1 0 [0 2])
                  (do (set! !0 false) nil)
                  (do
                    (set! !2 (Helper/run (fn [i] {:captures [f]} (slot-0 i))))
                    (set! !1 (get-enum !1 1 1 [0 2]))
                    nil)))
              !2)))
      """),
      Vector((0, 1), (0, 0))
    )
    // A loop whose only branch ends it has one pass and repeats nothing.
    val onePass = ml"(do (set! !2 true) (while !2 (do (set! !3 (f x)) (set! !2 false) nil)) !3)"
    assertEquals(
      uses(ml"(fn [f x] (let-mut [!2 !3] $onePass))"),
      Vector((1, 0), (0, 0))
    )
    // In the branch of another loop that goes on, that loop is evaluated
    // on each pass, and so is what it calls.
    assertEquals(
      uses(ml"""
        (fn [f x tail]
          (let-mut [!0 !1 !2 !3 !4]
            (do
              (set! !1 tail)
              (set! !0 true)
              (while !0
                (if (variant? !1 0 [0 2])
                  (do (set! !0 false) nil)
                  (do
                    (set! !4 $onePass)
                    (set! !1 (get-enum !1 1 1 [0 2]))
                    nil)))
              !4)))
      """),
      Vector((1, 1), (0, 1), (0, 0))
    )
    // A condition is evaluated before each pass. Nothing says which
    // branch ends a loop with a condition like this one.
    assertEquals(
      uses(ml"(fn [f x] (let-mut [!0] (do (while (set! !0 (f x)) nil) !0)))"),
      Vector((1, 1), (0, 1))
    )
  }

  test("inlining keeps a recursive name distinct from a capture and argument of the same name") {
    val fn = ml"""
      (fn self [n] {:captures [self]}
        (if (= n 0) slot-0 (self 0)))
    """
    val inlined = ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(ml"self"))
    assertNotEquals(inlined, ml"($fn self)")
    assertEquals(evaluateClosed(ml"(let [self 42] ($fn self))"), Value.VInt(42))
    assertEquals(evaluateClosed(ml"(let [self 42] $inlined)"), Value.VInt(42))
  }

  test("inlining snapshots a pure projection and preserves an unused write") {
    val read = ml"(get-struct !0 0 2)"
    val write = ml"(do (set! !0 [2 3]) nil)"
    val fn = ml"(fn [a b] a)"
    val inlined = ApplyArgs.inlineApplyArgs(fn, NonEmptyList.of(read, write))
    assert(!Expr.hasSideEffect(read))
    assert(!Expr.isStable(read))
    assert(Expr.isStable(ml"(get-struct x 0 2)"))
    def check(call: Expr[Unit]): Unit = {
      val program = ml"""
        (let-mut [!0]
          (do (set! !0 [1 3])
              (let [x $call] (if (= (get-struct !0 0 2) 2) x 0))))
      """
      assertEquals(evaluateClosed(program), Value.VInt(1))
    }
    check(ml"($fn $read $write)")
    check(inlined)
  }

  test("a computed nat predecessor operand runs exactly once when inlined") {
    val prev = ml"(nat/prev (do (set! !0 (if (= !0 0) 1 2)) (nat/succ nat/zero)))"
    val fn = ml"(fn [n] (if (nat/zero? n) n nat/zero))"
    val inlined = ApplyArgs.inlineApplyArgs(fn, NonEmptyList.one(prev))
    val program = ml"(let-mut [!0] (do (set! !0 0) (let [x $inlined] !0)))"
    assert(!Expr.isStable(prev))
    assert(ExprAnalysis.isTriviallyCheap(ml"(nat/prev n)"))
    assert(!ExprAnalysis.isTriviallyCheap(prev))
    assertEquals(evaluateClosed(program), Value.VInt(1))
  }

  test("comparison lowering reads the left operand before a right operand write") {
    given Order[Unit] = Order.fromOrdering
    var id = 0L
    val fresh = Eval.always {
      id += 1L
      id
    }
    val compiler = new PatternCompiler[Eval, Unit]((), (_, _) => None, fresh)
    val result = compiler.lowerBooleanCompare(
      BuiltinCompareDomain.IntDomain,
      ml"!0",
      CompareRel.Lt,
      ml"(do (set! !0 2) 2)"
    ).value
    val program = ml"(let-mut [!0] (do (set! !0 1) (let [b $result] (if b !0 0))))"
    assertEquals(evaluateClosed(program), Value.VInt(2))
  }

  test("static let bodies still evaluate each initializer exactly once") {
    // The cell ends at zero if skipped and two if repeated.
    val tick = ml"(do (set! !0 (if (= !0 0) 1 2)) nil)"
    val effects = List(
      ml"(let [x $tick] nil)",
      ml"(let [%1 $tick] nil)",
      ml"(do (assert (let [x $tick] true)) nil)",
      ml"(do (assert (let [%1 $tick] true)) nil)"
    )
    effects.foreach { effect =>
      val program = ml"""
        (let-mut [!0]
          (do (set! !0 0) (let [unused $effect] !0)))
      """
      assertEquals(evaluateClosed(program), Value.VInt(1), effect)
    }
    val rejected = ml"""
      (let-mut [!0]
        (do (set! !0 0) (if (let [x $tick] (= 0 1)) 9 !0)))
    """
    assertEquals(evaluateClosed(rejected), Value.VInt(1))
    val skipped = ml"""
      (let-mut [!0]
        (do (set! !0 0)
            (if (and (= !0 1) (let [x $tick] true)) 9 !0)))
    """
    assertEquals(evaluateClosed(skipped), Value.VInt(0))
  }

  test("lambda capture writes happen before branch selection") {
    val fn = ml"(fn [x] {:captures [(do (set! !0 1) 2)]} slot-0)"
    val program = ml"""
      (let-mut [!0]
        (do (set! !0 0)
            (let [f $fn] (if (= !0 1) !0 (f nil)))))
    """
    assertEquals(evaluateClosed(program), Value.VInt(1))
    assertEquals(
      evaluateClosed(SinkBranchOnlyLets.sinkBranchOnlyLets(program)),
      Value.VInt(1)
    )
    assert(Expr.hasSideEffect(fn))
    assert(!Expr.hasSideEffect(ml"(fn [x] (let-mut [!0] (do (set! !0 x) !0)))"))
  }

  test("lambda capture reads keep the value from before a later write") {
    val fn = ml"(fn [x] {:captures [!0]} slot-0)"
    val program = ml"""
      (let-mut [!0]
        (do (set! !0 1)
            (let [f $fn] (if (set! !0 2) (f nil) 0))))
    """
    assert(Expr.readsMutable(fn))
    assert(!Expr.hasSideEffect(fn))
    assertEquals(
      evaluateClosed(SinkBranchOnlyLets.sinkBranchOnlyLets(program)),
      Value.VInt(1)
    )
  }

  test("a zero-iteration loop still reads its result cell") {
    val loop = ml"(do (while (= 1 2) nil) !0)"
    val program = ml"(let-mut [!0] (do (set! !0 42) $loop))"
    assertEquals(evaluateClosed(program), Value.VInt(42))
    assert(Expr.readsMutable(loop))
  }

  test("ToValue evaluates static If conditions without dynamic branching") {
    val trueIf = ml"(if true 1 2)"
    val falseIf = ml"(if (= 1 2) 3 4)"

    val evaluated =
      ToValue
        .traverse(Vector(trueIf, falseIf))((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)

    assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(4)))
  }

  test("ToValue names an unbound local and the ones that are bound") {
    def message(expr: Expr[Unit]): String =
      intercept[RuntimeException](evaluateClosed(expr)).getMessage

    val anon = message(ml"(let [x 1 %7 1 %3 2] %5)")
    assert(anon.contains("no binding for anon 5"), anon)
    assert(anon.contains("locals: List(x), anons: List(3, 7)"), anon)

    val mutable = message(ml"(let-mut [!4] !6)")
    assert(mutable.contains("no binding for mut 6"), mutable)
    assert(mutable.contains("muts: List(4)"), mutable)

    val local = message(ml"(fn [y] x)")
    assert(local.contains("no binding for x"), local)
    // not a variable that is bound where the function is made
    val slot = message(ml"(let [x 1] (fn [y] {:captures [x]} slot-1))")
    assert(slot.contains("no binding for closure slot 1"), slot)
  }

  // The slots of one frame hold different variables at different times, so
  // these check that no variable reads what another one left there.
  test("evaluator frames keep shadowed, nested and sibling bindings apart") {
    val x = Value.VInt
    List(
      // the outer x is still there after the inner one goes out of scope
      ml"(let [x 1] [(let [x 2 y x] y) x])" -> Value.Tuple(x(2), x(1)),
      // the initializer reads the binding that its own name shadows
      ml"(let [x 1 x [x 2] x [x 3]] x)" ->
        Value.Tuple(Value.Tuple(x(1), x(2)), x(3)),
      // sibling scopes share slots, also while a call collects its arguments
      ml"[(let [a 1 b 2] [a b]) (let [c 3] c) (let [%1 4 %2 5] [%2 %1])]" ->
        Value.Tuple(
          Value.Tuple(x(1), x(2)),
          x(3),
          Value.Tuple(x(5), x(4))
        ),
      // the initializer of an outer binding uses slots after that of the binding
      ml"(let [a (let [b 1 c 2] [c b]) d 3] [a d])" ->
        Value.Tuple(Value.Tuple(x(2), x(1)), x(3)),
      // an argument shadows the name of its function
      ml"((fn f [f] f) 5)" -> x(5),
      ml"((fn [a b c d e] [e d c b a]) 1 2 3 4 5)" ->
        Value.Tuple(x(5), x(4), x(3), x(2), x(1))
    ).foreach { case (expr, expected) =>
      assertEquals(evaluateClosed(expr), expected, expr)
    }
  }

  test("closures keep the values their captures had when they were made") {
    // Each iteration writes the same slots, and one closure per iteration
    // reads the value of its own.
    val program = ml"""
      (let-mut [!0 !1]
        (do (set! !0 3)
            (set! !1 (enum 0 [0 2]))
            (while (nat/succ? !0)
              (let [n !0 rest !1]
                (do (set! !1 (enum 1 [0 2] (fn [k] {:captures [n]} [slot-0 k]) rest))
                    (set! !0 (nat/prev n))
                    nil)))
            !1))
    """
    val fns = Value.VList.unapply(evaluateClosed(program)).get
    assertEquals(
      fns.map(f => f.applyAll(NonEmptyList.one(Value.VInt(9)))),
      List(1, 2, 3).map(n => Value.Tuple(Value.VInt(n), Value.VInt(9)))
    )
  }

  test("ToValue evaluates CheckVariantSet guards") {
    val enumGuard = ml"""
      (fn [v]
        (if (variant-set? v [0 2 4] [0 0 0 0 0]) 1 0))
    """
    val evalExprs = Vector(
      ml"($enumGuard (enum 0 [0 0 0 0 0]))",
      ml"($enumGuard (enum 1 [0 0 0 0 0]))"
    )

    val evaluated =
      ToValue
        .traverse[Vector, Unit](evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)
    assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(0)))
  }

  test("ToValue evaluates LtEqLit for Int and Char literals") {
    val evalExprs = Vector(
      ml"(if (<= -5 -1) 1 0)",
      ml"(if (<= 1099511627777 1099511627776) 1 0)",
      ml"""(if (<= (char "😀") (char "🙂")) 1 0)""",
      ml"""(if (<= (char "🙂") (char "😀")) 1 0)"""
    )

    val evaluated =
      ToValue
        .traverse[Vector, Unit](evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)
    assertEquals(
      evaluated,
      Vector(Value.VInt(1), Value.VInt(0), Value.VInt(1), Value.VInt(0))
    )
  }

  test("let-bound cmp_Int boolean observations lower to an Int comparison") {
    TestUtils.checkMatchless("""
def observe(i, j):
  cmp = cmp_Int(i, j)
  match cmp:
    case LT | EQ: True
    case GT: False

main = observe
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("observe"))
      val bools = collectBoolExprs(expr)
      val comparisonFamArities = 0 :: 0 :: 0 :: Nil

      assert(
        bools.exists {
          case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Lte, _) => true
          case _                                                             => false
        },
        expr.toString
      )
      assert(
        !bools.exists {
          case Matchless.CheckVariantSet(_, _, _, famArities) =>
            famArities == comparisonFamArities
          case _ =>
            false
        },
        expr.toString
      )
    }
  }

  test("let-bound cmp_Int observations memoize non-cheap operands once") {
    TestUtils.checkMatchless("""
def observe(i, j):
  cmp = cmp_Int(add(i, 1), sub(j, 2))
  match cmp:
    case LT: True
    case GT: True
    case _: False

main = observe
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("observe"))
      val compare =
        collectBoolExprs(expr).collectFirst {
          case c @ Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Ne, _) => c
        }

      def isMemoizedOperand(
          cheap: Matchless.CheapExpr[Unit]
      ): Boolean =
        cheap match {
          case Matchless.Local(_) | Matchless.LocalAnon(_) => true
          case _                                           => false
        }

      compare match {
        case Some(Matchless.Compare(BuiltinCompareDomain.IntDomain, left, _, right)) =>
          assert(isMemoizedOperand(left), expr.toString)
          assert(isMemoizedOperand(right), expr.toString)
        case _ =>
          fail(expr.toString)
      }
    }
  }

  private val comparisonVariantArities = 0 :: 0 :: 0 :: Nil

  private def readsComparisonVariant(expr: Matchless.Expr[Unit]): Boolean =
    collectBoolExprs(expr).exists {
      case Matchless.CheckVariantSet(_, _, _, famArities) =>
        famArities == comparisonVariantArities
      case _ =>
        false
    }

  test("a comparison that picks between two results lowers to one relation") {
    TestUtils.checkMatchless("""
def go(rem: Int, tr: Float64, ti: Float64) -> Int:
  loop rem:
    case _ if cmp_Float64(addf(tr, ti), 4.0) matches GT:
      rem
    case _ if cmp_Int(rem, 0) matches LT | EQ:
      0
    case _:
      go(rem.sub(1), mulf(tr, tr), mulf(ti, ti))

def pick(a: Float64, b: Float64, x: Int, y: Int) -> Int:
  match cmp_Float64(a, b):
    case GT: x
    case _: y

def same_twice(a: Int, b: Int, x: Int, y: Int) -> Int:
  match cmp_Int(a, b):
    case LT: x
    case EQ: x
    case GT: y

def all_same(a: Int, b: Int, x: Int) -> Int:
  match cmp_Int(a, b):
    case LT: x
    case EQ: x
    case GT: x

main = (go, pick, same_twice, all_same)
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap

      val go = byName(Identifier.Name("go"))
      val goBools = collectBoolExprs(go)
      assert(
        goBools.exists {
          case Compare(BuiltinCompareDomain.Float64Domain, _, CompareRel.Gt, _) => true
          case _                                                                => false
        },
        go.toString
      )
      assert(
        goBools.exists {
          case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Lte, _) => true
          case _                                                             => false
        },
        go.toString
      )
      assert(!readsComparisonVariant(go), go.toString)

      val pick = byName(Identifier.Name("pick"))
      assert(
        collectBoolExprs(pick).exists {
          case Compare(BuiltinCompareDomain.Float64Domain, _, CompareRel.Gt, _) => true
          case _                                                                => false
        },
        pick.toString
      )
      assert(!readsComparisonVariant(pick), pick.toString)

      val sameTwice = byName(Identifier.Name("same_twice"))
      assert(
        collectBoolExprs(sameTwice).exists {
          case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Lte, _) => true
          case _                                                             => false
        },
        sameTwice.toString
      )
      assert(!readsComparisonVariant(sameTwice), sameTwice.toString)

      // no variant changes the result, so nothing is compared
      val allSame = byName(Identifier.Name("all_same"))
      assertEquals(collectBoolExprs(allSame), Nil, allSame.toString)
    }
  }

  test("a comparison with three results still reads its three-way value once") {
    TestUtils.checkMatchless("""
def three(a: Int, b: Int, x: Int, y: Int, z: Int) -> Int:
  match cmp_Int(a, b):
    case LT: x
    case EQ: y
    case GT: z

main = three
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val three = byName(Identifier.Name("three"))
      assert(readsComparisonVariant(three), three.toString)
      assert(
        !collectBoolExprs(three).exists {
          case Matchless.Compare(BuiltinCompareDomain.IntDomain, _, _, _) => true
          case _                             => false
        },
        three.toString
      )
    }
  }

  private val compareAB = ml"(Bosatsu.Predef/cmp_Int a b)"
  private val addOne = ml"(Bosatsu.Predef/add a 1)"
  // The values a program of the Int locals a and b has for every way the two
  // can compare. The pass must not change any of them.
  private def valuesOverIntPairs(program: Matchless.Expr[Unit]): Vector[Value] = {
    val fn = ml"(fn [a b] $program)"
    val inputs = Vector(ml"-1", ml"0", ml"1")
    val calls = for {
      a <- inputs
      b <- inputs
    } yield ml"($fn $a $b)"

    ToValue
      .traverse[Vector, Unit](calls) {
        case (_, PackageName.PredefName, Identifier.Name("cmp_Int")) =>
          Eval.now(Value.FnValue {
            case NonEmptyList(left, right :: Nil) => PredefImpl.cmp_Int(left, right)
            case other                            => fail(s"cmp_Int takes two arguments: $other")
          })
        case (_, PackageName.PredefName, Identifier.Name("add")) =>
          Eval.now(Value.FnValue {
            case NonEmptyList(left, right :: Nil) => PredefImpl.add(left, right)
            case other                            => fail(s"add takes two arguments: $other")
          })
        case (_, pack, name) =>
          fail(s"unexpected global $pack::$name")
      }
      .map(_.value)
  }

  private def assertTestsDirectly(
      before: Matchless.Expr[Unit],
      after: Matchless.Expr[Unit],
      closed: Boolean
  ): Unit = {
    val actual = TestComparisonsDirectly.testComparisonsDirectly(before)
    assertEquals(actual, after)
    if (closed) assertEquals(valuesOverIntPairs(actual), valuesOverIntPairs(before))
  }

  test("comparison temporaries skip occupied ids when allocation wraps") {
    val before = ml"""
      (let [%-9223372036854775808 42
            %9223372036854775807 (Bosatsu.Predef/cmp_Int $addOne (Bosatsu.Predef/add b 1))]
        (if (variant? %9223372036854775807 0 [0 0 0]) %-9223372036854775808 0))
    """
    val expected = ml"""
      (let [%-9223372036854775808 42
            %9223372036854775807 $addOne
            %-9223372036854775807 (Bosatsu.Predef/add b 1)]
        (if (int/< %9223372036854775807 %-9223372036854775807) %-9223372036854775808 0))
    """
    assertTestsDirectly(before, expected, closed = true)
  }

  test("comparison branches can share a result across named and anonymous lets") {
    val named = ml"(let [n $addOne] (Bosatsu.Predef/add n b))"
    val anon = ml"(let [%9223372036854775807 $addOne] (Bosatsu.Predef/add %9223372036854775807 b))"
    val input = ml"""
      (let [c $compareAB]
        (cond (variant? c 0 [0 0 0]) $named
              (variant? c 1 [0 0 0]) $anon
              :else 0))
    """
    assertTestsDirectly(input, ml"(if (int/<= a b) $named 0)", closed = true)
  }

  test("comparison branches keep enclosing references distinct from bound ones") {
    // Renumbering from Long.MaxValue + 1 would make both results read [min min],
    // although the two branches put the enclosing value in different fields.
    val input = ml"""
      (let [%-9223372036854775808 42]
        (cond (int/< a b) (let [%9223372036854775807 1] [%9223372036854775807 %-9223372036854775808])
              (int/= a b) (let [%8 1] [%-9223372036854775808 %8])
              :else [0 0]))
    """
    assertTestsDirectly(input, input, closed = true)
  }

  test("comparison branches that write different enclosing cells stay distinct") {
    val input = ml"""
      (let-mut [!0 !1]
        (do (set! !0 0) (set! !1 0)
          (cond (int/< a b) (do (set! !0 1) [!0 !1])
                (int/= a b) (do (set! !1 1) [!0 !1])
                :else [!0 !1])))
    """
    assertTestsDirectly(input, input, closed = true)
  }

  test("a comparison that is only tested becomes relations of its operands") {
    // Operands that read the same value everywhere are read by each test.
    assertTestsDirectly(
      ml"(let [c $compareAB] (if (variant? c 2 [0 0 0]) 1 2))",
      ml"(if (int/> a b) 1 2)",
      closed = true
    )

    // Compute the operand once, in the binding the Comparison had.
    assertTestsDirectly(
      ml"(let [c (Bosatsu.Predef/cmp_Int $addOne b)] (if (variant? c 0 [0 0 0]) 1 2))",
      ml"(let [c $addOne] (if (int/< c b) 1 2))",
      closed = true
    )

    // A mutable local may be assigned before a later test reads it.
    assertTestsDirectly(
      ml"""
        (let-mut [!1]
          (let [%7 (Bosatsu.Predef/cmp_Int a !1)]
            (if (variant-set? %7 [0 1] [0 0 0]) 1 2)))
      """,
      ml"(let-mut [!1] (let [%7 !1] (if (int/<= a %7) 1 2)))",
      closed = false
    )

    // Two computed operands need a second binding and keep their order.
    assertTestsDirectly(
      ml"""
        (let [%3 (Bosatsu.Predef/cmp_Float64 $addOne slot-0)]
          (if (variant? %3 2 [0 0 0]) 1 2))
      """,
      ml"(let [%3 $addOne %4 slot-0] (if (f64/> %3 %4) 1 2))",
      closed = false
    )

    // A local that is bound again before a test reads a different value there.
    assertTestsDirectly(
      ml"(let [c $compareAB a 3] (if (variant? c 2 [0 0 0]) a 2))",
      ml"(let [c a a 3] (if (int/> c b) a 2))",
      closed = true
    )

    // Every test of the binding is rewritten, wherever it is.
    assertTestsDirectly(
      ml"""
        (let [c $compareAB]
          (if (and (variant-set? c [0 1 2] [0 0 0]) (variant? c 1 [0 0 0]))
            (if (variant-set? c [0 2] [0 0 0]) 1 2)
            3))
      """,
      ml"(if (and true (int/= a b)) (if (int/not= a b) 1 2) 3)",
      closed = true
    )

    // A result that tests something else is a result like any other.
    val other = ml"(if (int/= b a) 1 2)"
    assertTestsDirectly(
      ml"(let [c $compareAB] (if (variant? c 2 [0 0 0]) $other 3))",
      ml"(if (int/> a b) $other 3)",
      closed = true
    )

    // The Int64 comparison is an intrinsic of its own package.
    assertTestsDirectly(
      ml"""
        (let [c (Bosatsu.Num.Int64/cmp_Int64 a b)]
          (if (variant-set? c [1 2] [0 0 0]) 1 2))
      """,
      ml"(if (i64/>= a b) 1 2)",
      closed = false
    )
  }

  test("Float64 runtime ties preserve distinct literal keys in predicates") {
    val pairs = List(
      (0L, Long.MinValue),
      (0x7ff8000000000001L, 0x7ff8000000000002L)
    )
    pairs.foreach { case (a, b) =>
      val left = Literal(Lit.Float64.fromRawLongBits(a))
      val right = Literal(Lit.Float64.fromRawLongBits(b))
      def predicate(rhs: Literal): BoolExpr[Unit] =
        Compare(BuiltinCompareDomain.Float64Domain, left, CompareRel.Eq, rhs)
      val test = predicate(right)
      assert(!Order[BoolExpr[Unit]].eqv(predicate(left), test))
      val program = ml"(if $test 1 0)"
      assertEquals(evaluateClosed(program), Value.VInt(1))
      assertEquals(
        SimplifyKnownConditions.simplifyKnownConditions(program, CleanupPhase.Local),
        ml"1"
      )
    }
  }

  test("swapping zero to the right preserves every relation") {
    CompareRel.values.foreach { rel =>
      List(-1, 0, 1).foreach { sign =>
        assertEquals(rel.swapped.holds(-sign), rel.holds(sign), (rel, sign))
      }
    }
  }

  test("String and Char observations use direct code point relations") {
    val isLt = mlBool"(variant? c 0 [0 0 0])"
    assertTestsDirectly(
      ml"(let [c (Bosatsu.Predef/cmp_String a b)] (if $isLt 1 2))",
      ml"(if (str/< a b) 1 2)",
      closed = false
    )
    assertTestsDirectly(
      ml"(let [c (Bosatsu.Predef/cmp_Char a b)] (if $isLt 1 2))",
      ml"(if (char/< a b) 1 2)",
      closed = false
    )

    // UTF-16 code unit order reverses this pair.
    val inputs = List(
      (BuiltinCompareDomain.StringDomain, ml""""x\ue000"""", ml""""x𐀀""""),
      (BuiltinCompareDomain.CharDomain, ml"""(char "\ue000")""", ml"""(char "𐀀")""")
    )
    inputs.foreach { case (domain, low, high) =>
      CompareRel.values.foreach { rel =>
        val cond = Compare(domain, Local(Identifier.Name("a")), rel, Local(Identifier.Name("b")))
        val fn = ml"(fn [a b] (if $cond 1 0))"
        def check(left: Expr[Unit], right: Expr[Unit], cmp: Int): Unit =
          assertEquals(
            evaluateClosed(ml"($fn $left $right)"),
            Value.VInt(if (rel.holds(cmp)) 1 else 0),
            (domain, rel, cmp)
          )
        check(low, high, -1)
        check(high, low, 1)
        check(high, high, 0)
      }
    }
  }

  test("a comparison that is used as a value is left as it is") {
    val isLt = mlBool"(variant? c 0 [0 0 0])"
    val threeWay = ml"(cond $isLt 1 (variant? c 1 [0 0 0]) 2 :else 3)"
    val kept = List(
      // The Comparison is also a result.
      ml"(let [c $compareAB] (if $isLt c (enum 1 [0 0 0])))",
      // Three results would require comparing the operands again.
      ml"(let [c $compareAB] $threeWay)",
      ml"(let [c $compareAB] (case (tag c [0 0 0]) 0 1 1 2 3))",
      // Never read.
      ml"(let [c $compareAB] 1)",
      // An operand under the binding's own name is the outer local.
      ml"(let [c (Bosatsu.Predef/cmp_Int c b)] (if $isLt 1 2))",
      // The name is bound again where a test would read it.
      ml"(let [c $compareAB] (if $isLt (let [c 1] (if $isLt 1 2)) 2))",
      // A different enum family.
      ml"(let [c $compareAB] (if (variant? c 3 [0 0 0 0]) 1 2))",
      // A user function with the same name as a builtin.
      ml"(let [c (Example/cmp_String a b)] (if $isLt 1 2))",
      // A single test is already one relation.
      ml"(if (int/> a b) 1 2)",
      // Nested tests of another comparison say nothing about this one.
      ml"(cond (int/< a b) 1 (int/= b a) 1 :else 2)",
      ml"(cond (int/< a b) 1 (i64/= a b) 1 :else 2)",
      // Nested tests with three results.
      ml"(cond (int/< a b) 1 (int/= a b) 2 :else 3)"
    )

    kept.foreach(program => assertTestsDirectly(program, program, closed = false))
  }

  test("nested tests of one comparison that reach two results are one relation") {
    // LT -> 1, EQ -> 1, GT -> 2
    assertTestsDirectly(
      ml"(cond (int/< a b) 1 (int/= a b) 1 :else 2)",
      ml"(if (int/<= a b) 1 2)",
      closed = true
    )
    // LT -> 1, EQ -> 2, GT -> 1
    assertTestsDirectly(
      ml"(cond (int/< a b) 1 (int/= a b) 2 :else 1)",
      ml"(if (int/not= a b) 1 2)",
      closed = true
    )
    // LT -> 1, EQ -> 2, GT -> 2: the inner test decides nothing
    assertTestsDirectly(
      ml"(cond (int/< a b) 1 (int/> a b) 2 :else 2)",
      ml"(if (int/< a b) 1 2)",
      closed = true
    )
    // every variant reaches the same result
    assertTestsDirectly(
      ml"(cond (int/< a b) 1 (int/= a b) 1 :else 1)",
      ml"1",
      closed = true
    )
    // the nested test is in the branch taken when the outer one holds
    assertTestsDirectly(
      ml"(if (int/>= a b) (if (int/= a b) 1 2) 1)",
      ml"(if (int/<= a b) 1 2)",
      closed = true
    )
    // lowering GT | EQ copies its branch, and each copy numbers its own
    // binders: the copies are one result
    val gt = ml"(let [%10 $addOne] (Bosatsu.Predef/add %10 b))"
    val eq = ml"(let [%11 $addOne] (Bosatsu.Predef/add %11 b))"
    assertTestsDirectly(
      ml"""
        (let [c $compareAB]
          (cond (variant? c 2 [0 0 0]) $gt
                (variant? c 1 [0 0 0]) $eq
                :else 2))
      """,
      ml"(if (int/< a b) 2 $eq)",
      closed = true
    )
    // the tests of a binding merge once they are relations
    assertTestsDirectly(
      ml"""
        (let [c $compareAB]
          (cond (variant? c 0 [0 0 0]) 1
                (variant? c 1 [0 0 0]) 1
                :else 2))
      """,
      ml"(if (int/<= a b) 1 2)",
      closed = true
    )
  }

  test("a comparison is judged by its own scope, whatever else has its name") {
    def bound(in: Matchless.Expr[Unit]) = ml"(let [c $compareAB] $in)"
    val isGt = mlBool"(variant? c 2 [0 0 0])"
    val tested = ml"(if $isGt 1 2)"
    val testedDirectly = ml"(if (int/> a b) 1 2)"
    val boundTest = bound(tested)
    val boundSwitch = bound(ml"(case (tag c [0 0 0]) 0 1 1 2 3)")

    // Two bindings of one name in separate branches. Only one is switched on.
    assertTestsDirectly(
      ml"(if (int/< a 1) $boundTest $boundSwitch)",
      ml"(if (int/< a 1) $testedDirectly $boundSwitch)",
      closed = true
    )
    assertTestsDirectly(
      ml"(if (int/< a 1) $boundSwitch $boundTest)",
      ml"(if (int/< a 1) $boundSwitch $testedDirectly)",
      closed = true
    )

    // A read before the binding refers to something else.
    assertTestsDirectly(
      ml"(let [c 1] (if (int/= c 1) $boundTest 3))",
      ml"(let [c 1] (if (int/= c 1) $testedDirectly 3))",
      closed = true
    )

    // Only the outer binding's scope binds the name again.
    assertTestsDirectly(
      bound(ml"(if $isGt $boundTest 3)"),
      bound(ml"(if $isGt $testedDirectly 3)"),
      closed = true
    )

    // An operand that binds the name for itself does not read the outer local.
    val applied = ml"((fn [c] c) a)"
    assertTestsDirectly(
      ml"(let [c (Bosatsu.Predef/cmp_Int $applied b)] $tested)",
      ml"(let [c $applied] (if (int/> c b) 1 2))",
      closed = true
    )

    // A function parameter shadows an operand.
    val shadowing = ml"((fn [b] b) 3)"
    assertTestsDirectly(
      bound(ml"(if $isGt $shadowing 2)"),
      ml"(let [c b] (if (int/> a c) $shadowing 2))",
      closed = true
    )
  }

  test("many comparisons in one expression are each tested directly") {
    val count = 200
    def total(i: Int): Matchless.CheapExpr[Unit] =
      if (i == 0) ml"b" else Matchless.Local(Identifier.Name(s"total$i"))
    def step(i: Int, cond: Matchless.BoolExpr[Unit]): Matchless.Expr[Unit] = {
      val previous = total(i - 1)
      ml"(if $cond (Bosatsu.Predef/add $previous 1) $previous)"
    }

    // total_i is total_(i - 1) plus one when a is above i - 100
    val (before, after) =
      (count to 1 by -1).foldLeft((total(count): Matchless.Expr[Unit], total(count): Matchless.Expr[Unit])) {
        case ((before, after), i) =>
          val result = Identifier.Name(s"total$i")
          val comparison = Matchless.LocalAnon(i.toLong)
          val limit = Matchless.Literal(Lit.fromInt(i - 100))
          val byTag = mlBool"(variant? $comparison 2 [0 0 0])"
          val directly = mlBool"(int/> a $limit)"
          (
            Matchless.Let(
              Left(comparison),
              ml"(Bosatsu.Predef/cmp_Int a $limit)",
              Matchless.Let(Right(result), step(i, byTag), before)
            ),
            Matchless.Let(Right(result), step(i, directly), after)
          )
      }

    assertTestsDirectly(before, after, closed = true)
  }

  test("comparison branches agree only when the whole binding structure matches") {
    val intOne = ml"1"
    val intTwo = ml"2"
    val intThree = ml"3"
    def chain(firstId: Long, length: Int, last: Matchless.Expr[Unit]): Matchless.Expr[Unit] =
      (0 until length).foldRight(last) { (i, in) =>
        Matchless.Let(Left(Matchless.LocalAnon(firstId + i)), addOne, in)
      }
    def threeWay(
        forLt: Matchless.Expr[Unit],
        forEq: Matchless.Expr[Unit],
        forGt: Matchless.Expr[Unit]
    ): Matchless.Expr[Unit] =
      ml"""
        (let [c $compareAB]
          (cond (variant? c 2 [0 0 0]) $forGt
                (variant? c 1 [0 0 0]) $forEq
                :else $forLt))
      """

    // large copies that differ only in the ids of their binders are one result
    assertTestsDirectly(
      threeWay(intTwo, chain(200, 20, intOne), chain(100, 20, intOne)),
      ml"(if (int/< a b) 2 ${chain(200, 20, intOne)})",
      closed = true
    )

    val kept = List(
      // as large as each other, and different at the end
      threeWay(intTwo, chain(200, 20, intThree), chain(100, 20, intOne)),
      // both large, one larger
      threeWay(intTwo, chain(200, 50, intOne), chain(100, 20, intOne)),
      // a large result before a small one, and after it
      threeWay(chain(100, 20, intOne), intThree, intTwo),
      threeWay(intTwo, intThree, chain(100, 20, intOne)),
      // small results of different sizes
      threeWay(intTwo, addOne, intThree)
    )
    kept.foreach(program => assertTestsDirectly(program, program, closed = true))
  }

  test("foldNodesWhile visits no node once its condition fails") {
    // App, Global, Local and Literal
    val expr = addOne
    def count(limit: Int): Int =
      ExprTraversal.foldNodesWhile(expr, 0)(_ < limit)((seen, _) => seen + 1)

    assertEquals(ExprTraversal.foldNodes(expr, 0)((seen, _) => seen + 1), 4)
    assertEquals(count(10), 4)
    assertEquals(count(4), 4)
    assertEquals(count(2), 2)
    assertEquals(count(0), 0)
  }

  test("a comparison imported through an alias is tested directly once inlining names it") {
    given Order[Unit] = Order.fromOrdering
    val helperPack = PackageName.parts("Compare", "Alias", "Helper")
    val callerPack = PackageName.parts("Compare", "Alias", "Caller")
    val aliasName = Identifier.Name("cmp_alias")
    val escapedName = Identifier.Name("escaped")
    val limit = ml"4.0"
    val caller = ml"""
      (fn [a b]
        (let [c (Compare.Alias.Helper/cmp_alias a $limit)]
          (if (variant? c 2 [0 0 0]) b 1)))
    """
    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((aliasName, ml"Bosatsu.Predef/cmp_Float64")),
          callerPack -> List((escapedName, caller))
        )
      )
    val topoSort =
      Toposort.sort(List(((), helperPack), ((), callerPack))) {
        case ((), pack) if pack == callerPack => ((), helperPack) :: Nil
        case _                                => Nil
      }

    val optimized =
      Par.withEC {
        GlobalInlining.optimize(
          rawCompiled,
          topoSort,
          (_, _) => (),
          Matchless.LocalPassOptions.Default
        )
      }

    assertEquals(
      optimized(())(callerPack).toMap.apply(escapedName),
      ml"(fn [a b] (if (f64/> a $limit) b 1))"
    )
  }

  Platform.onJvm(
    test("deep TypedExpr non-rec let chains lower to Matchless without stack overflow") {
      val depth = sys.props.get("repro.typedLetDepth").fold(10000)(_.toInt)
      val stackBytes = sys.props.get("repro.stackBytes").fold(96L * 1024L)(_.toLong)
      assertMatchlessFromLetNoStackOverflow(nestedTypedLet(depth), stackBytes)
    }
  )

  test("SwitchVariant.toIfElse compares nested global scopes using Eq") {
    final class Scope(val id: Int) {
      override def equals(other: Any): Boolean = sys.error("host equals")
      override def hashCode(): Int = sys.error("host hashCode")
    }
    given Eq[Scope] = Eq.by(_.id)

    val selector = LocalAnon(0L)
    val family = List.fill(4)(0)
    def arm(id: Int): Expr[Scope] = {
      val ref = Global(new Scope(id), PackageName.PredefName, Identifier.Name("f"))
      val local = LocalAnon(1L)
      Let(Left(local), ref, local)
    }

    def lower(a: Int, b: Int, c: Int, d: Int): Expr[Scope] =
      SwitchVariant(
        selector,
        family,
        NonEmptyList.of(0 -> arm(a), 1 -> arm(b), 2 -> arm(c)),
        Some(arm(d))
      ).toIfElse

    MatchlessEdnLaws.exact(lower(1, 1, 1, 1), arm(1))

    // Two uniform halves force comparison of the rebuilt branches too.
    def check(a: Int, b: Int, c: Int, d: Int): Unit = {
      val lowered = lower(a, b, c, d)
      val calls = family.indices.toVector.map { tag =>
        Let(selector, MakeEnum(tag, family), lowered)
      }
      val results = ToValue.traverse(calls) { (scope, _, _) =>
        Eval.now(Value.VInt(scope.id))
      }
      assertEquals(results.map(_.value), Vector(a, b, c, d).map(Value.VInt(_)))
    }
    check(1, 1, 2, 2)
    check(1, 2, 1, 2)
    check(1, 2, 3, 4)
  }

  test("SwitchVariant.toIfElse preserves ToValue semantics") {
    val switchExpr = ml"""
      (fn [v]
        (case (tag v [0 0 0 0 0])
          0 10
          2 20
          3 30
          4 40
          99))
    """
    val evalExprs = switchExpr match {
      case fn @ Matchless.Lambda(
            _,
            _,
            _,
            body @ Matchless.SwitchVariant(_, fam, _, _)
          ) =>
        val ifElseExpr = fn.copy(body = body.toIfElse)
        assertEquals(fam, List.fill(5)(0))
        Vector(
          ml"(enum 2 [0 0 0 0 0])",
          ml"(enum 1 [0 0 0 0 0])",
          ml"(enum 4 [0 0 0 0 0])"
        ).flatMap { arg =>
          Vector(ml"($fn $arg)", ml"($ifElseExpr $arg)")
        }
      case other =>
        fail(s"expected a lambda with a switch body, found: $other")
    }

    val evaluated =
      ToValue
        .traverse[Vector, Unit](evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)
    assertEquals(
      evaluated,
      Vector(
        Value.VInt(20),
        Value.VInt(20),
        Value.VInt(99),
        Value.VInt(99),
        Value.VInt(40),
        Value.VInt(40)
      )
    )
  }
}
