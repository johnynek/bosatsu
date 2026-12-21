package dev.bosatsu.matchless

import dev.bosatsu.{
  Identifier,
  Int64Intrinsics,
  Lit,
  matchless as Matchless,
  PackageName,
  Par,
  Platform,
  PredefImpl,
  PredefNames,
  RecursionKind,
  TestUtils,
  TypedExpr,
  Value
}
import cats.Eval
import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.graph.Toposort
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.rankn.Type
import java.math.BigInteger
import scala.collection.immutable.SortedMap
import scala.concurrent.duration.DurationInt

class MatchlessRegressionTest extends munit.FunSuite {
  override val munitTimeout = 2.minutes

  private def nestedLetMut(depth: Int): Matchless.Expr[Unit] =
    (0 until depth).foldLeft[Matchless.Expr[Unit]](Matchless.MakeStruct(0)) {
      case (acc, idx) =>
        Matchless.LetMut(Matchless.LocalAnonMut(idx.toLong), acc)
    }

  private def nestedLet(depth: Int): Matchless.Expr[Unit] =
    (0 until depth).foldLeft[Matchless.Expr[Unit]](Matchless.MakeStruct(0)) {
      case (acc, idx) =>
        Matchless.Let(
          Identifier.synthetic(s"issue1652_$idx"),
          Matchless.MakeStruct(0),
          acc
        )
    }

  private def nestedLetMutBool(depth: Int): Matchless.BoolExpr[Unit] =
    (0 until depth).foldLeft[Matchless.BoolExpr[Unit]](Matchless.TrueConst) {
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
            Matchless.fromLet(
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
        fail("Matchless.fromLet should not overflow on deeply nested TypedExpr lets")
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
      Matchless.reuseConstructors(expr): Unit
      ()
    } catch {
      case _: StackOverflowError =>
        fail(
          "reuseConstructors should not overflow on deeply nested expressions"
        )
    }

  private def assertMatchlessToValueNoStackOverflow(
      expr: Matchless.Expr[Unit]
  ): Unit =
    try {
      val evaluated =
        MatchlessToValue
          .traverse(Vector(expr))((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)
      assertEquals(evaluated, Vector(Value.UnitValue))
    } catch {
      case _: StackOverflowError =>
        fail(
          "MatchlessToValue should not overflow on deeply nested expressions"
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
      case Matchless.PrevNat(of) =>
        countWhileExprs(of)
      case _ =>
        0
    }

  private def countBoolWhileExprs(b: Matchless.BoolExpr[Unit]): Int =
    b match {
      case Matchless.CompareLit(expr, _, _) =>
        countWhileExprs(expr)
      case Matchless.CompareInt(left, _, right) =>
        countWhileExprs(left) + countWhileExprs(right)
      case Matchless.CompareInt64(left, _, right) =>
        countWhileExprs(left) + countWhileExprs(right)
      case Matchless.CompareFloat64(left, _, right) =>
        countWhileExprs(left) + countWhileExprs(right)
      case Matchless.EqualsNat(expr, _) =>
        countWhileExprs(expr)
      case Matchless.And(left, right) =>
        countBoolWhileExprs(left) + countBoolWhileExprs(right)
      case Matchless.CheckVariant(expr, _, _, _) =>
        countWhileExprs(expr)
      case Matchless.CheckVariantSet(expr, _, _, _) =>
        countWhileExprs(expr)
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
        case Matchless.CompareLit(expr, _, _) =>
          loopExpr(expr, activeRecNames)
        case Matchless.CompareInt(left, _, right) =>
          loopExpr(left, activeRecNames) + loopExpr(right, activeRecNames)
        case Matchless.CompareInt64(left, _, right) =>
          loopExpr(left, activeRecNames) + loopExpr(right, activeRecNames)
        case Matchless.CompareFloat64(left, _, right) =>
          loopExpr(left, activeRecNames) + loopExpr(right, activeRecNames)
        case Matchless.EqualsNat(expr, _) =>
          loopExpr(expr, activeRecNames)
        case Matchless.And(left, right) =>
          loopBool(left, activeRecNames) + loopBool(right, activeRecNames)
        case Matchless.CheckVariant(expr, _, _, _) =>
          loopExpr(expr, activeRecNames)
        case Matchless.CheckVariantSet(expr, _, _, _) =>
          loopExpr(expr, activeRecNames)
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
        case Matchless.PrevNat(of) =>
          loopExpr(of, activeRecNames)
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopExpr(arg, activeRecNames)
        case Matchless.GetStructElement(arg, _, _) =>
          loopExpr(arg, activeRecNames)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.ClosureSlot(_) | Matchless.LocalAnon(_) |
            Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) |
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
            Matchless.LitInt64(_) =>
          Nil
      }

    def loopBool(boolExpr: Matchless.BoolExpr[Unit]): List[Matchless.BoolExpr[Unit]] = {
      val nested =
        boolExpr match {
          case Matchless.CompareLit(expr, _, _) =>
            loopCheap(expr)
          case Matchless.CompareInt(left, _, right) =>
            loopCheap(left) ++ loopCheap(right)
          case Matchless.CompareInt64(left, _, right) =>
            loopCheap(left) ++ loopCheap(right)
          case Matchless.CompareFloat64(left, _, right) =>
            loopCheap(left) ++ loopCheap(right)
          case Matchless.EqualsNat(expr, _) =>
            loopCheap(expr)
          case Matchless.And(left, right) =>
            loopBool(left) ++ loopBool(right)
          case Matchless.CheckVariant(expr, _, _, _) =>
            loopCheap(expr)
          case Matchless.CheckVariantSet(expr, _, _, _) =>
            loopCheap(expr)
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
            MatchlessStringLoop.unapply(body).isDefined
          case other => fail(s"expected a lambda for $name, found $other")
        }

      assert(isFold("count"))
      assert(!isFold("keep"))
    }
  }

  test("string fold count analysis is stack safe and rejects hidden reads and writes") {
    val n = Matchless.LocalAnonMut(1L)
    val inc = Matchless.App(
      Matchless.Global((), PackageName.PredefName, PredefNames.add),
      NonEmptyList.of(n, Matchless.Literal(Lit(1)))
    )
    def canCount(test: Matchless.BoolExpr[Unit]): Boolean = {
      val deep = (0 until 20000).foldLeft(test) { (prev, _) =>
        Matchless.And(prev, Matchless.TrueConst)
      }
      MatchlessStringLoop.countWhen(n, Matchless.If(deep, inc, n)).isDefined
    }

    assert(canCount(Matchless.TrueConst))
    assert(!canCount(Matchless.CompareLit(n, Matchless.CompareRel.Eq, Lit(0))))
    val write = Matchless.SetMut(Matchless.LocalAnonMut(2L), Matchless.Literal(Lit(1)))
    assert(!canCount(write))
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
    val expr =
      Matchless.If(
        nestedLetMutBool(20000),
        Matchless.MakeStruct(0),
        Matchless.MakeStruct(0)
      )
    assertReuseConstructorsNoStackOverflow(expr)
  }

  test(
    "issue 1942: deeply nested LetMutBool condition does not overflow MatchlessToValue"
  ) {
    val expr =
      Matchless.If(
        nestedLetMutBool(20000),
        Matchless.MakeStruct(0),
        Matchless.MakeStruct(0)
      )
    assertMatchlessToValueNoStackOverflow(expr)
  }

  test(
    "issue 1942: deep LetMut chain with MakeStruct(0) does not overflow MatchlessToValue"
  ) {
    assertMatchlessToValueNoStackOverflow(nestedLetMut(20000))
  }

  test("MatchlessToValue evaluates static If conditions without dynamic branching") {
    val trueIf =
      Matchless.If(
        Matchless.TrueConst,
        Matchless.Literal(Lit(1)),
        Matchless.Literal(Lit(2))
      )
    val falseIf =
      Matchless.If(
        Matchless.EqualsLit(Matchless.Literal(Lit(1)), Lit(2)),
        Matchless.Literal(Lit(3)),
        Matchless.Literal(Lit(4))
      )

    val evaluated =
      MatchlessToValue
        .traverse(Vector(trueIf, falseIf))((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)

    assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(4)))
  }

  test("MatchlessToValue evaluates CheckVariantSet guards") {
    val famArities = 0 :: 0 :: 0 :: 0 :: 0 :: Nil
    val arg = Identifier.Name("v")
    val enumGuard: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(arg),
        Matchless.If(
          Matchless.CheckVariantSet(
            Matchless.Local(arg),
            NonEmptyList.of(0, 2, 4),
            0,
            famArities
          ),
          Matchless.Literal(Lit(1)),
          Matchless.Literal(Lit(0))
        )
      )

    val evalExprs = Vector(
      Matchless.App(
        enumGuard,
        NonEmptyList.one(Matchless.MakeEnum(0, 0, famArities))
      ),
      Matchless.App(
        enumGuard,
        NonEmptyList.one(Matchless.MakeEnum(1, 0, famArities))
      )
    )

    val evaluated =
      MatchlessToValue
        .traverse[Vector, Unit](evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)
    assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(0)))
  }

  test("MatchlessToValue evaluates LtEqLit for Int and Char literals") {
    val big = BigInteger("1099511627776")
    val bigger = BigInteger("1099511627777")
    val grin = Lit.fromCodePoint(0x1f600)
    val smile = Lit.fromCodePoint(0x1f642)

    val evalExprs = Vector(
      Matchless.If(
        Matchless.LtEqLit(
          Matchless.Literal(Lit.fromInt(-5)),
          Lit.fromInt(-1)
        ),
        Matchless.Literal(Lit(1)),
        Matchless.Literal(Lit(0))
      ),
      Matchless.If(
        Matchless.LtEqLit(
          Matchless.Literal(Lit(bigger)),
          Lit(big)
        ),
        Matchless.Literal(Lit(1)),
        Matchless.Literal(Lit(0))
      ),
      Matchless.If(
        Matchless.LtEqLit(
          Matchless.Literal(grin),
          smile
        ),
        Matchless.Literal(Lit(1)),
        Matchless.Literal(Lit(0))
      ),
      Matchless.If(
        Matchless.LtEqLit(
          Matchless.Literal(smile),
          grin
        ),
        Matchless.Literal(Lit(1)),
        Matchless.Literal(Lit(0))
      )
    )

    val evaluated =
      MatchlessToValue
        .traverse[Vector, Unit](evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
        .map(_.value)
    assertEquals(
      evaluated,
      Vector(Value.VInt(1), Value.VInt(0), Value.VInt(1), Value.VInt(0))
    )
  }

  test("let-bound cmp_Int boolean observations lower to CompareInt") {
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
          case Matchless.CompareInt(_, Matchless.CompareRel.Lte, _) => true
          case _                                                    => false
        },
        expr.toString
      )
      assert(
        !bools.exists {
          case Matchless.CheckVariant(_, _, _, famArities) =>
            famArities == comparisonFamArities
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
          case c @ Matchless.CompareInt(_, Matchless.CompareRel.Ne, _) => c
        }

      def isMemoizedOperand(
          cheap: Matchless.CheapExpr[Unit]
      ): Boolean =
        cheap match {
          case Matchless.Local(_) | Matchless.LocalAnon(_) => true
          case _                                           => false
        }

      compare match {
        case Some(Matchless.CompareInt(left, _, right)) =>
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
      case Matchless.CheckVariant(_, _, _, famArities) =>
        famArities == comparisonVariantArities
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
          case Matchless.CompareFloat64(_, Matchless.CompareRel.Gt, _) => true
          case _                                                       => false
        },
        go.toString
      )
      assert(
        goBools.exists {
          case Matchless.CompareInt(_, Matchless.CompareRel.Lte, _) => true
          case Matchless.CompareLit(_, Matchless.CompareRel.Lte, _) => true
          case _                                                    => false
        },
        go.toString
      )
      assert(!readsComparisonVariant(go), go.toString)

      val pick = byName(Identifier.Name("pick"))
      assert(
        collectBoolExprs(pick).exists {
          case Matchless.CompareFloat64(_, Matchless.CompareRel.Gt, _) => true
          case _                                                       => false
        },
        pick.toString
      )
      assert(!readsComparisonVariant(pick), pick.toString)

      val sameTwice = byName(Identifier.Name("same_twice"))
      assert(
        collectBoolExprs(sameTwice).exists {
          case Matchless.CompareInt(_, Matchless.CompareRel.Lte, _) => true
          case _                                                    => false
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
          case Matchless.CompareInt(_, _, _) => true
          case _                             => false
        },
        three.toString
      )
    }
  }

  // Hand-built programs, so each test meets the pass with an exact shape.
  private def predefFn(name: String): Matchless.Expr[Unit] =
    Matchless.Global((), PackageName.PredefName, Identifier.Name(name))

  private def compared(
      fn: Matchless.Expr[Unit],
      left: Matchless.Expr[Unit],
      right: Matchless.Expr[Unit]
  ): Matchless.Expr[Unit] =
    Matchless.App(fn, NonEmptyList.of(left, right))

  private def isVariant(
      subject: Matchless.CheapExpr[Unit],
      variant: Int
  ): Matchless.BoolExpr[Unit] =
    Matchless.CheckVariant(subject, variant, 0, comparisonVariantArities)

  private def isVariantIn(
      subject: Matchless.CheapExpr[Unit],
      variant: Int,
      rest: Int*
  ): Matchless.BoolExpr[Unit] =
    Matchless.CheckVariantSet(
      subject,
      NonEmptyList(variant, rest.toList),
      0,
      comparisonVariantArities
    )

  private val cmpA = Identifier.Name("a")
  private val cmpB = Identifier.Name("b")
  private val cmpC = Identifier.Name("c")
  private val localA: Matchless.CheapExpr[Unit] = Matchless.Local(cmpA)
  private val localB: Matchless.CheapExpr[Unit] = Matchless.Local(cmpB)
  private val localC: Matchless.CheapExpr[Unit] = Matchless.Local(cmpC)
  private val intOne: Matchless.Expr[Unit] = Matchless.Literal(Lit.fromInt(1))
  private val intTwo: Matchless.Expr[Unit] = Matchless.Literal(Lit.fromInt(2))
  private val intThree: Matchless.Expr[Unit] = Matchless.Literal(Lit.fromInt(3))

  private def intRel(
      left: Matchless.CheapExpr[Unit],
      rel: Matchless.CompareRel,
      right: Matchless.CheapExpr[Unit]
  ): Matchless.BoolExpr[Unit] =
    Matchless.CompareInt(left, rel, right)

  // The values a program of the Int locals a and b has for every way the two
  // can compare. The pass must not change any of them.
  private def valuesOverIntPairs(program: Matchless.Expr[Unit]): Vector[Value] = {
    val fn = Matchless.Lambda(Nil, None, NonEmptyList.of(cmpA, cmpB), program)
    val calls =
      for {
        a <- Vector(-1, 0, 1)
        b <- Vector(-1, 0, 1)
      } yield Matchless.App(
        fn,
        NonEmptyList.of(Matchless.Literal(Lit.fromInt(a)), Matchless.Literal(Lit.fromInt(b)))
      )

    MatchlessToValue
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
    given Order[Unit] = Order.fromOrdering
    assertEquals(Matchless.testComparisonsDirectly(before), after)
    if (closed) assertEquals(valuesOverIntPairs(after), valuesOverIntPairs(before))
  }

  test("a comparison that is only tested becomes relations of its operands") {
    val cmpInt = predefFn("cmp_Int")
    val anon3 = Matchless.LocalAnon(3)
    val anon7 = Matchless.LocalAnon(7)
    val mut1 = Matchless.LocalAnonMut(1)
    val sum = compared(predefFn("add"), localA, intOne)

    // operands that read the same value everywhere are read by each test
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(isVariant(localC, 2), intOne, intTwo)
      ),
      Matchless.If(intRel(localA, Matchless.CompareRel.Gt, localB), intOne, intTwo),
      closed = true
    )

    // an operand that is computed is computed once, in the binding the
    // Comparison had
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(cmpInt, sum, localB),
        Matchless.If(isVariant(localC, 0), intOne, intTwo)
      ),
      Matchless.Let(
        cmpC,
        sum,
        Matchless.If(intRel(localC, Matchless.CompareRel.Lt, localB), intOne, intTwo)
      ),
      closed = true
    )

    // a mutable local may be assigned before a later test reads it
    assertTestsDirectly(
      Matchless.LetMut(
        mut1,
        Matchless.Let(
          anon7,
          compared(cmpInt, localA, mut1),
          Matchless.If(isVariantIn(anon7, 0, 1), intOne, intTwo)
        )
      ),
      Matchless.LetMut(
        mut1,
        Matchless.Let(
          anon7,
          mut1,
          Matchless.If(intRel(localA, Matchless.CompareRel.Lte, anon7), intOne, intTwo)
        )
      ),
      closed = false
    )

    // two computed operands need a second binding, and keep their order
    assertTestsDirectly(
      Matchless.Let(
        anon3,
        compared(predefFn("cmp_Float64"), sum, Matchless.ClosureSlot(0)),
        Matchless.If(isVariant(anon3, 2), intOne, intTwo)
      ),
      Matchless.Let(
        anon3,
        sum,
        Matchless.Let(
          Matchless.LocalAnon(4),
          Matchless.ClosureSlot(0),
          Matchless.If(
            Matchless.CompareFloat64(anon3, Matchless.CompareRel.Gt, Matchless.LocalAnon(4)),
            intOne,
            intTwo
          )
        )
      ),
      closed = false
    )

    // a local that is bound again before a test does not read the same
    // value there
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.Let(cmpA, intThree, Matchless.If(isVariant(localC, 2), localA, intTwo))
      ),
      Matchless.Let(
        cmpC,
        localA,
        Matchless.Let(
          cmpA,
          intThree,
          Matchless.If(intRel(localC, Matchless.CompareRel.Gt, localB), localA, intTwo)
        )
      ),
      closed = true
    )

    // every test of the binding is rewritten, wherever it is
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(
          Matchless.And(isVariantIn(localC, 0, 1, 2), isVariant(localC, 1)),
          Matchless.If(isVariantIn(localC, 0, 2), intOne, intTwo),
          intThree
        )
      ),
      Matchless.If(
        Matchless.And(Matchless.TrueConst, intRel(localA, Matchless.CompareRel.Eq, localB)),
        Matchless.If(intRel(localA, Matchless.CompareRel.Ne, localB), intOne, intTwo),
        intThree
      ),
      closed = true
    )

    // a result that tests something else is a result like any other
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(
          isVariant(localC, 2),
          Matchless.If(intRel(localB, Matchless.CompareRel.Eq, localA), intOne, intTwo),
          intThree
        )
      ),
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Gt, localB),
        Matchless.If(intRel(localB, Matchless.CompareRel.Eq, localA), intOne, intTwo),
        intThree
      ),
      closed = true
    )

    // the Int64 comparison is an intrinsic of its own package
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(
          Matchless.Global((), Int64Intrinsics.packageName, Identifier.Name("cmp_Int64")),
          localA,
          localB
        ),
        Matchless.If(isVariantIn(localC, 1, 2), intOne, intTwo)
      ),
      Matchless.If(
        Matchless.CompareInt64(localA, Matchless.CompareRel.Gte, localB),
        intOne,
        intTwo
      ),
      closed = false
    )
  }

  test("a comparison that is used as a value is left as it is") {
    val cmpInt = predefFn("cmp_Int")
    val threeWay: Matchless.Expr[Unit] =
      Matchless.If(
        isVariant(localC, 0),
        intOne,
        Matchless.If(isVariant(localC, 1), intTwo, intThree)
      )

    val kept = List[Matchless.Expr[Unit]](
      // the Comparison is also a result
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(isVariant(localC, 0), localC, Matchless.MakeEnum(1, 0, comparisonVariantArities))
      ),
      // three results: one comparison, where each relation would compare again
      Matchless.Let(cmpC, compared(cmpInt, localA, localB), threeWay),
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.SwitchVariant(
          localC,
          comparisonVariantArities,
          NonEmptyList.of((0, intOne), (1, intTwo)),
          Some(intThree)
        )
      ),
      // never read
      Matchless.Let(cmpC, compared(cmpInt, localA, localB), intOne),
      // an operand under the binding's own name is the outer local
      Matchless.Let(
        cmpC,
        compared(cmpInt, localC, localB),
        Matchless.If(isVariant(localC, 0), intOne, intTwo)
      ),
      // the name is bound again where a test would read it
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(
          isVariant(localC, 0),
          Matchless.Let(cmpC, intOne, Matchless.If(isVariant(localC, 0), intOne, intTwo)),
          intTwo
        )
      ),
      // not a variant of Comparison
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(Matchless.CheckVariant(localC, 3, 0, 0 :: 0 :: 0 :: 0 :: Nil), intOne, intTwo)
      ),
      // not one of the built-in comparisons
      Matchless.Let(
        cmpC,
        compared(predefFn("cmp_String"), localA, localB),
        Matchless.If(isVariant(localC, 0), intOne, intTwo)
      ),
      // a single test is already one relation
      Matchless.If(intRel(localA, Matchless.CompareRel.Gt, localB), intOne, intTwo),
      // nested tests of another comparison say nothing about this one
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, localB),
        intOne,
        Matchless.If(intRel(localB, Matchless.CompareRel.Eq, localA), intOne, intTwo)
      ),
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, localB),
        intOne,
        Matchless.If(
          Matchless.CompareInt64(localA, Matchless.CompareRel.Eq, localB),
          intOne,
          intTwo
        )
      ),
      // nested tests with three results
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, localB),
        intOne,
        Matchless.If(intRel(localA, Matchless.CompareRel.Eq, localB), intTwo, intThree)
      )
    )

    kept.foreach(program => assertTestsDirectly(program, program, closed = false))
  }

  test("nested tests of one comparison that reach two results are one relation") {
    def nested(
        outer: Matchless.CompareRel,
        whenOuter: Matchless.Expr[Unit],
        inner: Matchless.CompareRel,
        whenInner: Matchless.Expr[Unit],
        otherwise: Matchless.Expr[Unit]
    ): Matchless.Expr[Unit] =
      Matchless.If(
        intRel(localA, outer, localB),
        whenOuter,
        Matchless.If(intRel(localA, inner, localB), whenInner, otherwise)
      )

    // LT -> 1, EQ -> 1, GT -> 2
    assertTestsDirectly(
      nested(Matchless.CompareRel.Lt, intOne, Matchless.CompareRel.Eq, intOne, intTwo),
      Matchless.If(intRel(localA, Matchless.CompareRel.Lte, localB), intOne, intTwo),
      closed = true
    )
    // LT -> 1, EQ -> 2, GT -> 1
    assertTestsDirectly(
      nested(Matchless.CompareRel.Lt, intOne, Matchless.CompareRel.Eq, intTwo, intOne),
      Matchless.If(intRel(localA, Matchless.CompareRel.Ne, localB), intOne, intTwo),
      closed = true
    )
    // LT -> 1, EQ -> 2, GT -> 2: the inner test decides nothing
    assertTestsDirectly(
      nested(Matchless.CompareRel.Lt, intOne, Matchless.CompareRel.Gt, intTwo, intTwo),
      Matchless.If(intRel(localA, Matchless.CompareRel.Lt, localB), intOne, intTwo),
      closed = true
    )
    // every variant reaches the same result
    assertTestsDirectly(
      nested(Matchless.CompareRel.Lt, intOne, Matchless.CompareRel.Eq, intOne, intOne),
      intOne,
      closed = true
    )
    // the nested test is in the branch taken when the outer one holds
    assertTestsDirectly(
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Gte, localB),
        Matchless.If(intRel(localA, Matchless.CompareRel.Eq, localB), intOne, intTwo),
        intOne
      ),
      Matchless.If(intRel(localA, Matchless.CompareRel.Lte, localB), intOne, intTwo),
      closed = true
    )
    // lowering `GT | EQ` copies its branch, and each copy numbers its own
    // binders: the copies are one result
    def copied(id: Long): Matchless.Expr[Unit] =
      Matchless.Let(
        Matchless.LocalAnon(id),
        compared(predefFn("add"), localA, intOne),
        compared(predefFn("add"), Matchless.LocalAnon(id), localB)
      )
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(predefFn("cmp_Int"), localA, localB),
        Matchless.If(
          isVariant(localC, 2),
          copied(10),
          Matchless.If(isVariant(localC, 1), copied(11), intTwo)
        )
      ),
      Matchless.If(intRel(localA, Matchless.CompareRel.Lt, localB), intTwo, copied(11)),
      closed = true
    )
    // the tests of a binding merge once they are relations
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        compared(predefFn("cmp_Int"), localA, localB),
        Matchless.If(
          isVariant(localC, 0),
          intOne,
          Matchless.If(isVariant(localC, 1), intOne, intTwo)
        )
      ),
      Matchless.If(intRel(localA, Matchless.CompareRel.Lte, localB), intOne, intTwo),
      closed = true
    )
  }

  test("a comparison is judged by its own scope, whatever else has its name") {
    val cmpInt = predefFn("cmp_Int")
    val cheapOne: Matchless.CheapExpr[Unit] = Matchless.Literal(Lit.fromInt(1))
    def bound(in: Matchless.Expr[Unit]): Matchless.Expr[Unit] =
      Matchless.Let(cmpC, compared(cmpInt, localA, localB), in)
    val tested: Matchless.Expr[Unit] =
      Matchless.If(isVariant(localC, 2), intOne, intTwo)
    val testedDirectly: Matchless.Expr[Unit] =
      Matchless.If(intRel(localA, Matchless.CompareRel.Gt, localB), intOne, intTwo)
    val switched: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        localC,
        comparisonVariantArities,
        NonEmptyList.of((0, intOne), (1, intTwo)),
        Some(intThree)
      )

    // two bindings of one name in separate branches: one is only tested,
    // the other is switched on
    assertTestsDirectly(
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, cheapOne),
        bound(tested),
        bound(switched)
      ),
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, cheapOne),
        testedDirectly,
        bound(switched)
      ),
      closed = true
    )
    assertTestsDirectly(
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, cheapOne),
        bound(switched),
        bound(tested)
      ),
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, cheapOne),
        bound(switched),
        testedDirectly
      ),
      closed = true
    )

    // a read of the name before the binding is a read of something else
    assertTestsDirectly(
      Matchless.Let(
        cmpC,
        intOne,
        Matchless.If(intRel(localC, Matchless.CompareRel.Eq, cheapOne), bound(tested), intThree)
      ),
      Matchless.Let(
        cmpC,
        intOne,
        Matchless.If(intRel(localC, Matchless.CompareRel.Eq, cheapOne), testedDirectly, intThree)
      ),
      closed = true
    )

    // the outer binding's scope binds the name again, the inner one's does not
    assertTestsDirectly(
      bound(Matchless.If(isVariant(localC, 2), bound(tested), intThree)),
      bound(Matchless.If(isVariant(localC, 2), testedDirectly, intThree)),
      closed = true
    )

    // an operand that binds the name for itself does not read the outer local
    val applied: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Lambda(Nil, None, NonEmptyList.of(cmpC), localC),
        NonEmptyList.of(localA)
      )
    assertTestsDirectly(
      Matchless.Let(cmpC, compared(cmpInt, applied, localB), tested),
      Matchless.Let(
        cmpC,
        applied,
        Matchless.If(intRel(localC, Matchless.CompareRel.Gt, localB), intOne, intTwo)
      ),
      closed = true
    )

    // a function in the scope that takes an operand's name as its argument
    // binds it again
    val shadowing: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Lambda(Nil, None, NonEmptyList.of(cmpB), localB),
        NonEmptyList.of(intThree)
      )
    assertTestsDirectly(
      bound(Matchless.If(isVariant(localC, 2), shadowing, intTwo)),
      Matchless.Let(
        cmpC,
        localB,
        Matchless.If(intRel(localA, Matchless.CompareRel.Gt, localC), shadowing, intTwo)
      ),
      closed = true
    )
  }

  test("many comparisons in one expression are each tested directly") {
    val cmpInt = predefFn("cmp_Int")
    val add = predefFn("add")
    val count = 200
    def literal(i: Int): Matchless.CheapExpr[Unit] = Matchless.Literal(Lit.fromInt(i))
    def total(i: Int): Matchless.CheapExpr[Unit] =
      if (i == 0) localB else Matchless.Local(Identifier.Name(s"total$i"))
    def step(i: Int, cond: Matchless.BoolExpr[Unit]): Matchless.Expr[Unit] =
      Matchless.If(cond, compared(add, total(i - 1), intOne), total(i - 1))

    // total_i is total_(i - 1) plus one when a is above i - 100
    val (before, after) =
      (count to 1 by -1).foldLeft((total(count): Matchless.Expr[Unit], total(count): Matchless.Expr[Unit])) {
        case ((before, after), i) =>
          val result = Identifier.Name(s"total$i")
          val comparison = Matchless.LocalAnon(i.toLong)
          (
            Matchless.Let(
              Left(comparison),
              compared(cmpInt, localA, literal(i - 100)),
              Matchless.Let(Right(result), step(i, isVariant(comparison, 2)), before)
            ),
            Matchless.Let(
              Right(result),
              step(i, intRel(localA, Matchless.CompareRel.Gt, literal(i - 100))),
              after
            )
          )
      }

    assertTestsDirectly(before, after, closed = true)
  }

  test("results are told apart by size before their binders are renumbered") {
    val cmpInt = predefFn("cmp_Int")
    // `length` bindings, five nodes each, around `last`
    def chain(firstId: Long, length: Int, last: Matchless.Expr[Unit]): Matchless.Expr[Unit] =
      (0 until length).foldRight(last) { (i, in) =>
        Matchless.Let(
          Left(Matchless.LocalAnon(firstId + i)),
          compared(predefFn("add"), localA, intOne),
          in
        )
      }
    def threeWay(
        forLt: Matchless.Expr[Unit],
        forEq: Matchless.Expr[Unit],
        forGt: Matchless.Expr[Unit]
    ): Matchless.Expr[Unit] =
      Matchless.Let(
        cmpC,
        compared(cmpInt, localA, localB),
        Matchless.If(
          isVariant(localC, 2),
          forGt,
          Matchless.If(isVariant(localC, 1), forEq, forLt)
        )
      )

    // large copies that differ only in the ids of their binders are one result
    assertTestsDirectly(
      threeWay(intTwo, chain(200, 20, intOne), chain(100, 20, intOne)),
      Matchless.If(
        intRel(localA, Matchless.CompareRel.Lt, localB),
        intTwo,
        chain(200, 20, intOne)
      ),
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
      threeWay(intTwo, compared(predefFn("add"), localA, intOne), intThree)
    )
    kept.foreach(program => assertTestsDirectly(program, program, closed = true))
  }

  test("foldNodesWhile visits no node once its condition fails") {
    // App, Global, Local and Literal
    val expr = compared(predefFn("add"), localA, intOne)
    def count(limit: Int): Int =
      Matchless.foldNodesWhile(expr, 0)(_ < limit)((seen, _) => seen + 1)

    assertEquals(Matchless.foldNodes(expr, 0)((seen, _) => seen + 1), 4)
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
    val limit: Matchless.CheapExpr[Unit] = Matchless.Literal(Lit.Float64.fromDouble(4.0))

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((aliasName, predefFn("cmp_Float64"))),
          callerPack -> List(
            (
              escapedName,
              Matchless.Lambda(
                Nil,
                None,
                NonEmptyList.of(cmpA, cmpB),
                Matchless.Let(
                  cmpC,
                  compared(Matchless.Global((), helperPack, aliasName), localA, limit),
                  Matchless.If(isVariant(localC, 2), localB, intOne)
                )
              )
            )
          )
        )
      )
    val topoSort =
      Toposort.sort(List(((), helperPack), ((), callerPack))) {
        case ((), pack) if pack == callerPack => ((), helperPack) :: Nil
        case _                                => Nil
      }

    val optimized =
      Par.withEC {
        MatchlessGlobalInlining.optimize(
          rawCompiled,
          topoSort,
          (_, _) => (),
          Matchless.LocalPassOptions.Default
        )
      }

    assertEquals(
      optimized(())(callerPack).toMap.apply(escapedName),
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.of(cmpA, cmpB),
        Matchless.If(
          Matchless.CompareFloat64(localA, Matchless.CompareRel.Gt, limit),
          localB,
          intOne
        )
      )
    )
  }

  Platform.onJvm(
    test("deep TypedExpr non-rec let chains lower to Matchless without stack overflow") {
      val depth = sys.props.get("repro.typedLetDepth").fold(10000)(_.toInt)
      val stackBytes = sys.props.get("repro.stackBytes").fold(96L * 1024L)(_.toLong)
      assertMatchlessFromLetNoStackOverflow(nestedTypedLet(depth), stackBytes)
    }
  )

  test("SwitchVariant.toIfElse preserves MatchlessToValue semantics") {
    val famArities = 0 :: 0 :: 0 :: 0 :: 0 :: Nil
    val arg = Identifier.Name("v")
    val switchBody: Matchless.SwitchVariant[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(arg),
        famArities,
        NonEmptyList.of(
          0 -> Matchless.Literal(Lit(10)),
          2 -> Matchless.Literal(Lit(20)),
          3 -> Matchless.Literal(Lit(30)),
          4 -> Matchless.Literal(Lit(40))
        ),
        Some(Matchless.Literal(Lit(99)))
      )
    val switchExpr: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(arg),
        switchBody
      )
    val ifElseExpr: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(arg),
        switchBody.toIfElse
      )

    val evalExprs = Vector(
      Matchless.App(
        switchExpr,
        NonEmptyList.one(Matchless.MakeEnum(2, 0, famArities))
      ),
      Matchless.App(
        ifElseExpr,
        NonEmptyList.one(Matchless.MakeEnum(2, 0, famArities))
      ),
      Matchless.App(
        switchExpr,
        NonEmptyList.one(Matchless.MakeEnum(1, 0, famArities))
      ),
      Matchless.App(
        ifElseExpr,
        NonEmptyList.one(Matchless.MakeEnum(1, 0, famArities))
      ),
      Matchless.App(
        switchExpr,
        NonEmptyList.one(Matchless.MakeEnum(4, 0, famArities))
      ),
      Matchless.App(
        ifElseExpr,
        NonEmptyList.one(Matchless.MakeEnum(4, 0, famArities))
      )
    )

    val evaluated =
      MatchlessToValue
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
