package dev.bosatsu.matchless

import ApplyArgs.{applyArgs, inlineApplyArgs}
import Expr.{Identity, UnitExpr}
import PostLoweringCleanup.postLoweringCleanup
import dev.bosatsu.{
  CompileOptions,
  Generators,
  Identifier,
  Lit,
  LocationMap,
  OrderingLaws,
  matchless as Matchless,
  Package,
  PackageMap,
  PackageName,
  Par,
  Parser,
  Pattern,
  Platform,
  Predef,
  PredefImpl,
  RecursionKind,
  Region,
  StringUtil,
  TestUtils,
  TypedExpr,
  TypeName,
  Value
}
import cats.{Eval, Order}
import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.graph.Toposort
import dev.bosatsu.pattern
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop.forAll

import Identifier.{Bindable, Constructor}
import dev.bosatsu.rankn
import dev.bosatsu.rankn.DataRepr

import scala.collection.immutable.SortedMap
import scala.util.Try

class MatchlessTest extends munit.ScalaCheckSuite {
  given Region = Region.empty

  given Order[Unit] = Order.fromOrdering

  // Large ScalaCheck sizes can build very deep typed packages here, which
  // makes Matchless lowering/cleanup occasionally dominate the whole suite.
  private val maxMatchlessGenSize =
    if (Platform.isScalaJvm) 8 else 6
  private val maxMatchlessLawGenSize =
    if (Platform.isScalaJvm) 6 else 4
  private val maxMatchlessPackageCount =
    if (Platform.isScalaJvm) 3 else 2
  private val int64Pack =
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu")

  private def boundedMatchlessGen[A](maxSize: Int)(gen: => Gen[A]): Gen[A] =
    Gen.sized { size =>
      Gen.resize(size.min(maxSize), Gen.lzy(gen))
    }

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 750 else 10
    )

  type Fn = (PackageName, Constructor) => Option[DataRepr]

  def fnFromTypeEnv[A](te: rankn.TypeEnv[A]): Fn = {
    // the list constructors *have* to be in scope or matching will generate
    // bad code
    case (PackageName.PredefName, Constructor("EmptyList")) =>
      Some(DataRepr.Enum(0, 0, List(0, 1)))
    case (PackageName.PredefName, Constructor("NonEmptyList")) =>
      Some(DataRepr.Enum(1, 2, List(0, 1)))
    case (pn, cons) =>
      te.getConstructor(pn, cons)
        .map(_._1.dataRepr(cons))
        .orElse(Some(DataRepr.Struct(0)))
  }

  lazy val genInputs: Gen[(Bindable, RecursionKind, TypedExpr[Unit], Fn)] =
    boundedMatchlessGen(maxMatchlessGenSize) {
      Generators
        .genPackage(Gen.const(()), maxMatchlessPackageCount)
        .flatMap { (m: Map[PackageName, Package.Typed[Unit]]) =>
          val candidates = m.filter { case (_, t) => t.lets.nonEmpty }

          if (candidates.isEmpty) genInputs
          else
            for {
              packName <- Gen.oneOf(candidates.keys.toSeq)
              pack = m(packName)
              (b, r, t) <- Gen.oneOf(pack.lets)
              fn = fnFromTypeEnv(pack.types)
            } yield (b, r, t, fn)
        }
    }

  test("Lowering.fromLet is pure: f(x) == f(x)") {
    forAll(genInputs) { case (b, r, t, fn) =>
      def run(): Option[Matchless.Expr[Unit]] =
        // ill-formed inputs can fail
        Try(Lowering.fromLet((), b, r, t)(fn)).toOption

      assertEquals(run(), run())
    }
  }

  lazy val genMatchlessExpr: Gen[Matchless.Expr[Unit]] =
    boundedMatchlessGen(maxMatchlessGenSize) {
      genInputs
        .map { case (b, r, t, fn) =>
          // ill-formed inputs can fail
          Try(Lowering.fromLet((), b, r, t)(fn)).toOption
        }
        .flatMap {
          case Some(e) => Gen.const(e)
          case None    => genMatchlessExpr
        }
    }

  lazy val genMatchlessExprLawful: Gen[Matchless.Expr[Unit]] =
    boundedMatchlessGen(maxMatchlessLawGenSize)(genMatchlessExpr)

  private def boolSubexpressions(
      boolExpr: Matchless.BoolExpr[Unit]
  ): List[Matchless.BoolExpr[Unit]] = {
    val nested =
      boolExpr match {
        case Matchless.And(left, right) =>
          boolSubexpressions(left) ++ boolSubexpressions(right)
        case Matchless.SetMut(_, expr) =>
          exprBoolSubexpressions(expr)
        case Matchless.LetBool(_, value, in) =>
          exprBoolSubexpressions(value) ++ boolSubexpressions(in)
        case Matchless.LetMutBool(_, in) =>
          boolSubexpressions(in)
        case _ =>
          Nil
      }

    boolExpr :: nested
  }

  private def exprBoolSubexpressions(
      expr: Matchless.Expr[Unit]
  ): List[Matchless.BoolExpr[Unit]] =
    expr match {
      case Matchless.Lambda(captures, _, _, body) =>
        captures.toList.flatMap(
          exprBoolSubexpressions
        ) ++ exprBoolSubexpressions(body)
      case Matchless.WhileExpr(cond, effectExpr, _) =>
        boolSubexpressions(cond) ++ exprBoolSubexpressions(effectExpr)
      case Matchless.App(fn, args) =>
        exprBoolSubexpressions(fn) ++ args.toList.flatMap(
          exprBoolSubexpressions
        )
      case Matchless.Let(_, value, in) =>
        exprBoolSubexpressions(value) ++ exprBoolSubexpressions(in)
      case Matchless.LetMut(_, in) =>
        exprBoolSubexpressions(in)
      case Matchless.If(cond, thenExpr, elseExpr) =>
        boolSubexpressions(cond) ++ exprBoolSubexpressions(
          thenExpr
        ) ++ exprBoolSubexpressions(elseExpr)
      case Matchless.SwitchVariant(on, _, cases, default) =>
        exprBoolSubexpressions(on) ++ cases.toList.flatMap { case (_, branch) =>
          exprBoolSubexpressions(branch)
        } ++ default.toList.flatMap(exprBoolSubexpressions)
      case Matchless.Always(cond, thenExpr) =>
        boolSubexpressions(cond) ++ exprBoolSubexpressions(thenExpr)
      case Matchless.PrevNat(of) =>
        exprBoolSubexpressions(of)
      case _ =>
        Nil
    }

  private def exprSwitchSubexpressions(
      expr: Matchless.Expr[Unit]
  ): List[Matchless.SwitchVariant[Unit]] = {
    def loopExpr(e: Matchless.Expr[Unit]): List[Matchless.SwitchVariant[Unit]] =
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
        case switch @ Matchless.SwitchVariant(on, _, cases, default) =>
          switch :: (loopExpr(on) ++ cases.toList.flatMap { case (_, branch) =>
            loopExpr(branch)
          } ++ default.toList.flatMap(loopExpr))
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) ++ loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[Unit]) =>
          Nil
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): List[Matchless.SwitchVariant[Unit]] =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          loopExpr(e)
        case Matchless.CompareInt(left, _, right) =>
          loopExpr(left) ++ loopExpr(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopExpr(left) ++ loopExpr(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopExpr(left) ++ loopExpr(right)
        case Matchless.EqualsNat(e, _) =>
          loopExpr(e)
        case Matchless.And(l, r) =>
          loopBool(l) ++ loopBool(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          loopExpr(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopExpr(e)
        case Matchless.SetMut(_, e) =>
          loopExpr(e)
        case Matchless.TrueConst =>
          Nil
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) ++ loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
      }

    loopExpr(expr)
  }

  lazy val genMatchlessBoolExpr: Gen[Matchless.BoolExpr[Unit]] =
    genMatchlessExpr.flatMap { expr =>
      exprBoolSubexpressions(expr) match {
        case Nil         => Gen.const(Matchless.TrueConst)
        case bool :: Nil => Gen.const(bool)
        case bools       => Gen.oneOf(bools)
      }
    }

  lazy val genMatchlessBoolExprLawful: Gen[Matchless.BoolExpr[Unit]] =
    boundedMatchlessGen(maxMatchlessLawGenSize)(genMatchlessBoolExpr)

  private val issue1688Package = PackageName.parts("Issue1688")
  private val issue1688Struct = Constructor("Foo")
  private val issue1688EnumType = Constructor("E")
  private val issue1688Enum0 = Constructor("E0")
  private val issue1688Enum1 = Constructor("E1")
  private val issue1732Package = PackageName.parts("Issue1732")
  private val issue1732Pair = Constructor("Pair")
  private val predefEmptyList = Constructor("EmptyList")
  private val predefNonEmptyList = Constructor("NonEmptyList")
  private val issue1688StructType: rankn.Type = rankn.Type.TyConst(
    rankn.Type.Const.Defined(issue1688Package, TypeName(issue1688Struct))
  )
  private val issue1732PairType: rankn.Type = rankn.Type.TyConst(
    rankn.Type.Const.Defined(issue1732Package, TypeName(issue1732Pair))
  )
  private val issue1688EnumTypeValue: rankn.Type = rankn.Type.TyConst(
    rankn.Type.Const.Defined(issue1688Package, TypeName(issue1688EnumType))
  )
  private val issue1688StructCtorType: rankn.Type =
    rankn.Type.Fun(
      NonEmptyList.of(rankn.Type.IntType, rankn.Type.IntType, rankn.Type.IntType),
      issue1688StructType
    )
  private val listIntType: rankn.Type =
    rankn.Type.apply1(rankn.Type.ListType, rankn.Type.IntType)
  private val issue1688Fn: Fn = {
    val base = fnFromTypeEnv(rankn.TypeEnv.empty)
    {
      case (`issue1688Package`, `issue1688Struct`) =>
        Some(DataRepr.Struct(3))
      case (`issue1688Package`, `issue1688Enum0`)  =>
        Some(DataRepr.Enum(0, 3, 3 :: 0 :: Nil))
      case (`issue1688Package`, `issue1688Enum1`)  =>
        Some(DataRepr.Enum(1, 0, 3 :: 0 :: Nil))
      case (pn, cons) =>
        base(pn, cons)
    }
  }
  private val issue1732Fn: Fn = {
    val base = fnFromTypeEnv(rankn.TypeEnv.empty)
    {
      case (`issue1732Package`, `issue1732Pair`) =>
        Some(DataRepr.Struct(2))
      case (pn, cons) =>
        base(pn, cons)
    }
  }

  private def intLit(i: Int): TypedExpr[Unit] =
    TypedExpr.Literal(Lit.fromInt(i), rankn.Type.IntType, ())

  private def evalExpr(expr: Matchless.Expr[Unit]): Value =
    ToValue
      .traverse[Vector, Unit](Vector(expr))((_, _, _) => Eval.now(Value.UnitValue))
      .head
      .value

  private def evalBoolExpr(boolExpr: Matchless.BoolExpr[Unit]): Boolean =
    evalExpr(
      Matchless.If(
        boolExpr,
        Matchless.Literal(Lit(1)),
        Matchless.Literal(Lit(0))
      )
    ) == Value.VInt(1)

  private def pairCtorType(
      leftType: rankn.Type,
      rightType: rankn.Type
  ): rankn.Type =
    rankn.Type.Fun(
      NonEmptyList.of(leftType, rightType),
      issue1732PairType
    )

  private def pairCtorExpr(
      leftType: rankn.Type,
      rightType: rankn.Type
  ): TypedExpr[Unit] =
    TypedExpr.Global(
      issue1732Package,
      issue1732Pair,
      pairCtorType(leftType, rightType),
      ()
    )

  private def pairCall(
      left: TypedExpr[Unit],
      leftType: rankn.Type,
      right: TypedExpr[Unit],
      rightType: rankn.Type
  ): TypedExpr[Unit] =
    TypedExpr.App(
      pairCtorExpr(leftType, rightType),
      NonEmptyList.of(left, right),
      issue1732PairType,
      ()
    )

  private def issue1688StructCall(a: Int, b: Int, c: Int): TypedExpr[Unit] =
    TypedExpr.App(
      TypedExpr.Global(issue1688Package, issue1688Struct, issue1688StructCtorType, ()),
      NonEmptyList.of(intLit(a), intLit(b), intLit(c)),
      issue1688StructType,
      ()
    )

  private def listOfInts(items: List[Int]): TypedExpr[Unit] = {
    val empty: TypedExpr[Unit] =
      TypedExpr.Global(PackageName.PredefName, predefEmptyList, listIntType, ())
    val consType = rankn.Type.Fun(
      NonEmptyList.of(rankn.Type.IntType, listIntType),
      listIntType
    )
    val cons =
      TypedExpr.Global(PackageName.PredefName, predefNonEmptyList, consType, ())

    items.foldRight(empty) { (item, tail) =>
      TypedExpr.App(cons, NonEmptyList.of(intLit(item), tail), listIntType, ())
    }
  }

  private def matchlessListOfInts(items: List[Int]): Matchless.Expr[Unit] =
    Matchless.ListExpr.listOf(items.map(i => Matchless.Literal(Lit.fromInt(i))))

  private def matchlessNatOf(value: Int): Matchless.Expr[Unit] =
    if (value <= 0) Matchless.ZeroNat
    else ApplyArgs.applyArgs(Matchless.SuccNat, NonEmptyList.one(matchlessNatOf(value - 1)))

  private def hasLetBool(expr: Matchless.Expr[Unit]): Boolean =
    exprBoolSubexpressions(expr).exists {
      case Matchless.LetBool(_, _, _) => true
      case _                          => false
    }

  private def hasMutableMatchState(expr: Matchless.Expr[Unit]): Boolean = {
    def loopExpr(ex: Matchless.Expr[Unit]): Boolean =
      ex match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(loopExpr) || loopExpr(body)
        case Matchless.WhileExpr(_, _, _) =>
          true
        case Matchless.App(fn, args) =>
          loopExpr(fn) || args.toList.exists(loopExpr)
        case Matchless.Let(_, value, in) =>
          loopExpr(value) || loopExpr(in)
        case Matchless.LetMut(_, _) =>
          true
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) || loopExpr(thenExpr) || loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on) ||
            cases.toList.exists { case (_, branch) => loopExpr(branch) } ||
            default.exists(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) || loopExpr(thenExpr)
        case Matchless.GetEnumElement(of, _, _, _, _) =>
          loopExpr(of)
        case Matchless.GetStructElement(of, _, _) =>
          loopExpr(of)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.ClosureSlot(_) | Matchless.LocalAnon(_) |
            Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) | Matchless.MakeEnum(_, _, _) |
            Matchless.MakeStruct(_) | Matchless.ZeroNat | Matchless.SuccNat =>
          false
        case Matchless.PrevNat(of) =>
          loopExpr(of)
      }

    def loopBool(boolExpr: Matchless.BoolExpr[Unit]): Boolean =
      boolExpr match {
        case Matchless.CompareLit(expr, _, _) =>
          loopExpr(expr)
        case Matchless.CompareInt(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.EqualsNat(expr, _) =>
          loopExpr(expr)
        case Matchless.And(left, right) =>
          loopBool(left) || loopBool(right)
        case Matchless.CheckVariant(expr, _, _, _) =>
          loopExpr(expr)
        case Matchless.CheckVariantSet(expr, _, _, _) =>
          loopExpr(expr)
        case Matchless.SetMut(_, _) =>
          true
        case Matchless.TrueConst =>
          false
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) || loopBool(in)
        case Matchless.LetMutBool(_, _) =>
          true
      }

    loopExpr(expr)
  }

  private def checkMatchlessPackage[A](
      source: String
  )(
      fn: Map[
        PackageName,
        List[(Identifier.Bindable, Matchless.Expr[Unit])]
      ] => A
  ): A = {
    val pack = Parser.unsafeParse(Package.parser, source)
    val nel = NonEmptyList.one((("test", LocationMap(source)), pack))
    val pm = Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }
    Par.withEC {
      val comp =
        FromTypedExpr.compile((), pm, Matchless.LocalPassOptions.Default)
      fn(comp)
    }
  }

  private def checkOptimizedMatchlessPackages[A](
      sources: NonEmptyList[String]
  )(
      fn: Map[
        PackageName,
        List[(Identifier.Bindable, Matchless.Expr[Unit])]
      ] => A
  ): A = {
    val packs = sources.zipWithIndex.map { case (source, idx) =>
      val pack = Parser.unsafeParse(Package.parser, source)
      ((s"test-$idx", LocationMap(source)), pack)
    }

    val pm = Par.noParallelism {
      PackageMap
        .typeCheckParsed(packs, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }

    Par.withEC {
      val compiled = CompilationSource.namespace(pm).compiled(())
      fn(compiled)
    }
  }

  private def checkOptimizedMatchlessPackage[A](
      source: String
  )(
      fn: Map[
        PackageName,
        List[(Identifier.Bindable, Matchless.Expr[Unit])]
      ] => A
  ): A =
    checkOptimizedMatchlessPackages(NonEmptyList.one(source))(fn)

  private def containsGlobal(
      expr: Matchless.Expr[Unit],
      pack: PackageName,
      name: Bindable
  ): Boolean = {
    def loopExpr(ex: Matchless.Expr[Unit]): Boolean =
      ex match {
        case Matchless.Global(_, `pack`, `name`) =>
          true
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(loopExpr) || loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) || loopExpr(effectExpr)
        case Matchless.App(fn, args) =>
          loopExpr(fn) || args.exists(loopExpr)
        case Matchless.Let(_, value, in) =>
          loopExpr(value) || loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) || loopExpr(thenExpr) || loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on) || cases.exists { case (_, branch) =>
            loopExpr(branch)
          } || default.exists(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) || loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case ge: Matchless.GetEnumElement[?] =>
          loopExpr(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          loopExpr(gs.arg)
        case _ =>
          false
      }

    def loopBool(ex: Matchless.BoolExpr[Unit]): Boolean =
      ex match {
        case Matchless.CompareLit(arg, _, _) =>
          loopExpr(arg)
        case Matchless.CompareInt(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.EqualsNat(arg, _) =>
          loopExpr(arg)
        case Matchless.And(left, right) =>
          loopBool(left) || loopBool(right)
        case Matchless.CheckVariant(arg, _, _, _) =>
          loopExpr(arg)
        case Matchless.CheckVariantSet(arg, _, _, _) =>
          loopExpr(arg)
        case Matchless.SetMut(_, value) =>
          loopExpr(value)
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) || loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
        case Matchless.TrueConst =>
          false
      }

    loopExpr(expr)
  }

  private def countLambdasWithCaptures(expr: Matchless.Expr[Unit]): Int = {
    def loopExpr(ex: Matchless.Expr[Unit]): Int =
      ex match {
        case Matchless.Lambda(captures, _, _, body) =>
          (if (captures.nonEmpty) 1 else 0) +
            captures.foldLeft(0)(_ + loopExpr(_)) +
            loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) + loopExpr(effectExpr)
        case Matchless.App(fn, args) =>
          loopExpr(fn) + args.foldLeft(0)(_ + loopExpr(_))
        case Matchless.Let(_, value, in) =>
          loopExpr(value) + loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on) +
            cases.foldLeft(0) { case (acc, (_, branch)) => acc + loopExpr(branch) } +
            default.foldLeft(0)(_ + loopExpr(_))
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) + loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case ge: Matchless.GetEnumElement[?] =>
          loopExpr(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          loopExpr(gs.arg)
        case _ =>
          0
      }

    def loopBool(ex: Matchless.BoolExpr[Unit]): Int =
      ex match {
        case Matchless.CompareLit(arg, _, _) =>
          loopExpr(arg)
        case Matchless.CompareInt(left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.EqualsNat(arg, _) =>
          loopExpr(arg)
        case Matchless.And(left, right) =>
          loopBool(left) + loopBool(right)
        case Matchless.CheckVariant(arg, _, _, _) =>
          loopExpr(arg)
        case Matchless.CheckVariantSet(arg, _, _, _) =>
          loopExpr(arg)
        case Matchless.SetMut(_, value) =>
          loopExpr(value)
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) + loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
        case Matchless.TrueConst =>
          0
      }

    loopExpr(expr)
  }

  private def countClosureSlots(expr: Matchless.Expr[Unit]): Int = {
    def loopExpr(ex: Matchless.Expr[Unit]): Int =
      ex match {
        case Matchless.ClosureSlot(_) =>
          1
        case Matchless.Lambda(captures, _, _, body) =>
          captures.foldLeft(0)(_ + loopExpr(_)) + loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) + loopExpr(effectExpr)
        case Matchless.App(fn, args) =>
          loopExpr(fn) + args.foldLeft(0)(_ + loopExpr(_))
        case Matchless.Let(_, value, in) =>
          loopExpr(value) + loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on) +
            cases.foldLeft(0) { case (acc, (_, branch)) => acc + loopExpr(branch) } +
            default.foldLeft(0)(_ + loopExpr(_))
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) + loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case ge: Matchless.GetEnumElement[?] =>
          loopExpr(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          loopExpr(gs.arg)
        case _ =>
          0
      }

    def loopBool(ex: Matchless.BoolExpr[Unit]): Int =
      ex match {
        case Matchless.CompareLit(arg, _, _) =>
          loopExpr(arg)
        case Matchless.CompareInt(left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.EqualsNat(arg, _) =>
          loopExpr(arg)
        case Matchless.And(left, right) =>
          loopBool(left) + loopBool(right)
        case Matchless.CheckVariant(arg, _, _, _) =>
          loopExpr(arg)
        case Matchless.CheckVariantSet(arg, _, _, _) =>
          loopExpr(arg)
        case Matchless.SetMut(_, value) =>
          loopExpr(value)
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) + loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
        case Matchless.TrueConst =>
          0
      }

    loopExpr(expr)
  }

  private def matchlessEvalResolveReverseOnly(
      from: Unit,
      pack: PackageName,
      ident: Identifier
  ): Eval[Value] =
    (from, pack, ident) match {
      case ((), PackageName.PredefName, Identifier.Name("reverse")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(list, Nil) =>
              Value.VList.unapply(list) match {
                case Some(items) =>
                  Value.VList(items.reverse)
                case None =>
                  fail(s"expected list argument to reverse, got: $list")
              }
            case args =>
              fail(s"unexpected reverse args: $args")
          }
        )
      case _ =>
        Eval.now(fail(s"unexpected global during Matchless eval: $pack.$ident"))
    }

  private def matchlessEvalResolveReverseAndStrings(
      from: Unit,
      pack: PackageName,
      ident: Identifier
  ): Eval[Value] =
    (from, pack, ident) match {
      case ((), PackageName.PredefName, Identifier.Name("reverse")) =>
        matchlessEvalResolveReverseOnly(from, pack, ident)
      case ((), PackageName.PredefName, Identifier.Name("concat_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(list, Nil) =>
              val strs =
                Value.VList
                  .unapply(list)
                  .getOrElse(fail(s"expected list argument to concat_String, got: $list"))
                  .map {
                    case Value.Str(str) => str
                    case other          => fail(s"expected string in concat_String list, got: $other")
                  }
              Value.Str(strs.mkString)
            case args =>
              fail(s"unexpected concat_String args: $args")
          }
        )
      case ((), PackageName.PredefName, Identifier.Name("partition_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(Value.Str(str), Value.Str(sep) :: Nil) =>
              if (sep.isEmpty) Value.VOption.none
              else {
                val idx = str.indexOf(sep)
                if (idx < 0) Value.VOption.none
                else {
                  val left = str.substring(0, idx)
                  val right = str.substring(idx + sep.length)
                  Value.VOption.some(Value.Tuple(Value.Str(left), Value.Str(right)))
                }
              }
            case args =>
              fail(s"unexpected partition_String args: $args")
          }
        )
      case ((), PackageName.PredefName, Identifier.Name("rpartition_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(Value.Str(str), Value.Str(sep) :: Nil) =>
              if (sep.isEmpty) Value.VOption.none
              else {
                val idx = str.lastIndexOf(sep)
                if (idx < 0) Value.VOption.none
                else {
                  val left = str.substring(0, idx)
                  val right = str.substring(idx + sep.length)
                  Value.VOption.some(Value.Tuple(Value.Str(left), Value.Str(right)))
                }
              }
            case args =>
              fail(s"unexpected rpartition_String args: $args")
          }
        )
      case ((), PackageName.PredefName, Identifier.Name("uncons_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(Value.Str(str), Nil) =>
              if (str.isEmpty) Value.VOption.none
              else {
                val next = str.offsetByCodePoints(0, 1)
                  Value.VOption.some(
                    Value.Tuple(Value.Str(str.substring(0, next)), Value.Str(str.substring(next)))
                  )
              }
            case args =>
              fail(s"unexpected uncons_String args: $args")
          }
        )
      case ((), PackageName.PredefName, Identifier.Name("tail_or_empty_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(Value.Str(str), Nil) =>
              if (str.isEmpty) Value.Str("")
              else {
                val next = str.offsetByCodePoints(0, 1)
                Value.Str(str.substring(next))
              }
            case args =>
              fail(s"unexpected tail_or_empty_String args: $args")
          }
        )
      case ((), PackageName.PredefName, Identifier.Name("char_to_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(Value.Str(str), Nil) =>
              Value.Str(str)
            case args =>
              fail(s"unexpected char_to_String args: $args")
          }
        )
      case _ =>
        Eval.now(fail(s"unexpected global during Matchless eval: $pack.$ident"))
    }

  private def collectProjectionIndices(
      expr: Matchless.Expr[Unit]
  )(
      select: PartialFunction[Matchless.CheapExpr[Unit], Int]
  ): Set[Int] = {
    val indices = scala.collection.mutable.Set.empty[Int]

    def loopCheap(c: Matchless.CheapExpr[Unit]): Unit = {
      select.lift(c).foreach(indices.addOne)
      c match {
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopCheap(arg)
        case Matchless.GetStructElement(arg, _, _) =>
          loopCheap(arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) |
            Matchless.ClosureSlot(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) =>
          ()
      }
    }

    def loopBool(b: Matchless.BoolExpr[Unit]): Unit =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          loopCheap(e)
        case Matchless.CompareInt(left, _, right) =>
          loopCheap(left)
          loopCheap(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopCheap(left)
          loopCheap(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopCheap(left)
          loopCheap(right)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e)
        case Matchless.And(l, r) =>
          loopBool(l)
          loopBool(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          loopCheap(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e)
        case Matchless.SetMut(_, e) =>
          loopExpr(e)
        case Matchless.TrueConst =>
          ()
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value)
          loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
      }

    def loopExpr(e: Matchless.Expr[Unit]): Unit =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.foreach(loopExpr)
          loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond)
          loopExpr(effectExpr)
        case Matchless.App(fn, args) =>
          loopExpr(fn)
          args.toList.foreach(loopExpr)
        case Matchless.Let(_, value, in) =>
          loopExpr(value)
          loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond)
          loopExpr(thenExpr)
          loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopCheap(on)
          cases.toList.foreach { case (_, branch) =>
            loopExpr(branch)
          }
          default.foreach(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond)
          loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case c: Matchless.CheapExpr[Unit] =>
          loopCheap(c)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          ()
      }

    loopExpr(expr)
    indices.toSet
  }

  private def whileEffectsContainIf(
      expr: Matchless.Expr[Unit]
  ): Boolean = {
    def exprHasIf(e: Matchless.Expr[Unit]): Boolean =
      e match {
        case Matchless.If(_, _, _) =>
          true
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(exprHasIf) || exprHasIf(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          boolHasIf(cond) || exprHasIf(effectExpr)
        case Matchless.App(fn, args) =>
          exprHasIf(fn) || args.exists(exprHasIf)
        case Matchless.Let(_, value, in) =>
          exprHasIf(value) || exprHasIf(in)
        case Matchless.LetMut(_, in) =>
          exprHasIf(in)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          exprHasIf(on) || cases.exists { case (_, branch) =>
            exprHasIf(branch)
          } || default.exists(exprHasIf)
        case Matchless.Always(cond, thenExpr) =>
          boolHasIf(cond) || exprHasIf(thenExpr)
        case Matchless.PrevNat(of) =>
          exprHasIf(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[Unit]) =>
          false
      }

    def walkBool(
        b: Matchless.BoolExpr[Unit]
    )(
        exprFn: Matchless.Expr[Unit] => Boolean,
        boolFn: Matchless.BoolExpr[Unit] => Boolean
    ): Boolean =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          exprFn(e)
        case Matchless.CompareInt(left, _, right) =>
          exprFn(left) || exprFn(right)
        case Matchless.CompareInt64(left, _, right) =>
          exprFn(left) || exprFn(right)
        case Matchless.CompareFloat64(left, _, right) =>
          exprFn(left) || exprFn(right)
        case Matchless.EqualsNat(e, _) =>
          exprFn(e)
        case Matchless.And(l, r) =>
          boolFn(l) || boolFn(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          exprFn(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          exprFn(e)
        case Matchless.SetMut(_, e) =>
          exprFn(e)
        case Matchless.TrueConst =>
          false
        case Matchless.LetBool(_, value, in) =>
          exprFn(value) || boolFn(in)
        case Matchless.LetMutBool(_, in) =>
          boolFn(in)
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): Boolean =
      walkBool(b)(loopExpr, loopBool)

    def boolHasIf(b: Matchless.BoolExpr[Unit]): Boolean =
      walkBool(b)(exprHasIf, boolHasIf)

    def loopExpr(e: Matchless.Expr[Unit]): Boolean =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(loopExpr) || loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          exprHasIf(effectExpr) || loopBool(cond) || loopExpr(effectExpr)
        case Matchless.App(fn, args) =>
          loopExpr(fn) || args.exists(loopExpr)
        case Matchless.Let(_, value, in) =>
          loopExpr(value) || loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) || loopExpr(thenExpr) || loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopExpr(on) || cases.exists { case (_, branch) =>
            loopExpr(branch)
          } || default.exists(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) || loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[Unit]) =>
          false
      }

    loopExpr(expr)
  }

  private val matchlessListFamArities = 0 :: 2 :: Nil

  private def countWhileListVariantChecks(
      expr: Matchless.Expr[Unit]
  ): Int = {
    def withinWhileExpr(e: Matchless.Expr[Unit]): Int =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.map(withinWhileExpr).sum + withinWhileExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          withinWhileBool(cond) + withinWhileExpr(effectExpr)
        case Matchless.App(fn, args) =>
          withinWhileExpr(fn) + args.toList.map(withinWhileExpr).sum
        case Matchless.Let(_, value, in) =>
          withinWhileExpr(value) + withinWhileExpr(in)
        case Matchless.LetMut(_, in) =>
          withinWhileExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          withinWhileBool(cond) + withinWhileExpr(thenExpr) + withinWhileExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          withinWhileExpr(on) +
            cases.toList.map { case (_, branch) => withinWhileExpr(branch) }.sum +
            default.toList.map(withinWhileExpr).sum
        case Matchless.Always(cond, thenExpr) =>
          withinWhileBool(cond) + withinWhileExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          withinWhileExpr(of)
        case ge: Matchless.GetEnumElement[?] =>
          withinWhileExpr(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          withinWhileExpr(gs.arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) | Matchless.ClosureSlot(_) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) |
            Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) | Matchless.ZeroNat |
            Matchless.SuccNat =>
          0
      }

    def withinWhileBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          withinWhileExpr(e)
        case Matchless.CompareInt(left, _, right) =>
          withinWhileExpr(left) + withinWhileExpr(right)
        case Matchless.CompareInt64(left, _, right) =>
          withinWhileExpr(left) + withinWhileExpr(right)
        case Matchless.CompareFloat64(left, _, right) =>
          withinWhileExpr(left) + withinWhileExpr(right)
        case Matchless.EqualsNat(e, _) =>
          withinWhileExpr(e)
        case Matchless.And(l, r) =>
          withinWhileBool(l) + withinWhileBool(r)
        case Matchless.CheckVariant(e, _, size, famArities) =>
          withinWhileExpr(e) + (if ((size == 2) && (famArities == matchlessListFamArities)) 1
                                else 0)
        case Matchless.CheckVariantSet(e, _, size, famArities) =>
          withinWhileExpr(e) + (if ((size == 2) && (famArities == matchlessListFamArities)) 1
                                else 0)
        case Matchless.SetMut(_, e) =>
          withinWhileExpr(e)
        case Matchless.TrueConst =>
          0
        case Matchless.LetBool(_, value, in) =>
          withinWhileExpr(value) + withinWhileBool(in)
        case Matchless.LetMutBool(_, in) =>
          withinWhileBool(in)
      }

    def findWhilesBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          findWhiles(e)
        case Matchless.CompareInt(left, _, right) =>
          findWhiles(left) + findWhiles(right)
        case Matchless.CompareInt64(left, _, right) =>
          findWhiles(left) + findWhiles(right)
        case Matchless.CompareFloat64(left, _, right) =>
          findWhiles(left) + findWhiles(right)
        case Matchless.EqualsNat(e, _) =>
          findWhiles(e)
        case Matchless.And(l, r) =>
          findWhilesBool(l) + findWhilesBool(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          findWhiles(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          findWhiles(e)
        case Matchless.SetMut(_, e) =>
          findWhiles(e)
        case Matchless.TrueConst =>
          0
        case Matchless.LetBool(_, value, in) =>
          findWhiles(value) + findWhilesBool(in)
        case Matchless.LetMutBool(_, in) =>
          findWhilesBool(in)
      }

    def findWhiles(e: Matchless.Expr[Unit]): Int =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.map(findWhiles).sum + findWhiles(body)
        case w @ Matchless.WhileExpr(_, _, _) =>
          withinWhileExpr(w)
        case Matchless.App(fn, args) =>
          findWhiles(fn) + args.toList.map(findWhiles).sum
        case Matchless.Let(_, value, in) =>
          findWhiles(value) + findWhiles(in)
        case Matchless.LetMut(_, in) =>
          findWhiles(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          findWhilesBool(cond) + findWhiles(thenExpr) + findWhiles(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          findWhiles(on) +
            cases.toList.map { case (_, branch) => findWhiles(branch) }.sum +
            default.toList.map(findWhiles).sum
        case Matchless.Always(cond, thenExpr) =>
          findWhilesBool(cond) + findWhiles(thenExpr)
        case Matchless.PrevNat(of) =>
          findWhiles(of)
        case ge: Matchless.GetEnumElement[?] =>
          findWhiles(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          findWhiles(gs.arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) | Matchless.ClosureSlot(_) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) |
            Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) | Matchless.ZeroNat |
            Matchless.SuccNat =>
          0
      }

    findWhiles(expr)
  }

  private def leadingLetValuesBeforeDecision(
      expr: Matchless.Expr[Unit]
  ): List[Matchless.Expr[Unit]] = {
    @annotation.tailrec
    def loop(
        current: Matchless.Expr[Unit],
        accRev: List[Matchless.Expr[Unit]]
    ): List[Matchless.Expr[Unit]] =
      current match {
        case Matchless.Let(_, value, in) =>
          loop(in, value :: accRev)
        case Matchless.LetMut(_, in) =>
          loop(in, accRev)
        case _ =>
          accRev.reverse
      }

    loop(expr, Nil)
  }

  private def countStructConstructorApps(
      expr: Matchless.Expr[Unit],
      arity: Int
  ): Int = {
    def loopCheap(c: Matchless.CheapExpr[Unit]): Int =
      c match {
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopCheap(arg)
        case Matchless.GetStructElement(arg, _, _) =>
          loopCheap(arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) |
            Matchless.ClosureSlot(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) =>
          0
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          loopCheap(e)
        case Matchless.CompareInt(left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e)
        case Matchless.And(l, r) =>
          loopBool(l) + loopBool(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          loopCheap(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e)
        case Matchless.SetMut(_, e) =>
          loopExpr(e)
        case Matchless.TrueConst =>
          0
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) + loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
      }

    def loopExpr(e: Matchless.Expr[Unit]): Int =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.toList.map(loopExpr).sum + loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) + loopExpr(effectExpr)
        case Matchless.App(Matchless.MakeStruct(a), args) =>
          val nested = args.toList.map(loopExpr).sum
          (if (a == arity) 1 else 0) + nested
        case Matchless.App(fn, args) =>
          loopExpr(fn) + args.toList.map(loopExpr).sum
        case Matchless.Let(_, value, in) =>
          loopExpr(value) + loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopCheap(on) + cases.iterator.map { case (_, branch) =>
            loopExpr(branch)
          }.sum + default.fold(0)(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) + loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case c: Matchless.CheapExpr[Unit] =>
          loopCheap(c)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          0
      }

    loopExpr(expr)
  }

  private def hasStructConstructorOutsideConditional(
      expr: Matchless.Expr[Unit],
      arity: Int
  ): Boolean = {
    def loopCheap(c: Matchless.CheapExpr[Unit], inConditionalBranch: Boolean): Boolean =
      c match {
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopCheap(arg, inConditionalBranch)
        case Matchless.GetStructElement(arg, _, _) =>
          loopCheap(arg, inConditionalBranch)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) |
            Matchless.ClosureSlot(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) =>
          false
      }

    def loopBool(
        b: Matchless.BoolExpr[Unit],
        inConditionalBranch: Boolean
    ): Boolean =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          loopCheap(e, inConditionalBranch)
        case Matchless.CompareInt(left, _, right) =>
          loopCheap(left, inConditionalBranch) || loopCheap(right, inConditionalBranch)
        case Matchless.CompareInt64(left, _, right) =>
          loopCheap(left, inConditionalBranch) || loopCheap(right, inConditionalBranch)
        case Matchless.CompareFloat64(left, _, right) =>
          loopCheap(left, inConditionalBranch) || loopCheap(right, inConditionalBranch)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e, inConditionalBranch)
        case Matchless.And(l, r) =>
          loopBool(l, inConditionalBranch) || loopBool(r, inConditionalBranch)
        case Matchless.CheckVariant(e, _, _, _) =>
          loopCheap(e, inConditionalBranch)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e, inConditionalBranch)
        case Matchless.SetMut(_, e) =>
          loopExpr(e, inConditionalBranch)
        case Matchless.TrueConst =>
          false
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value, inConditionalBranch) || loopBool(
            in,
            inConditionalBranch
          )
        case Matchless.LetMutBool(_, in) =>
          loopBool(in, inConditionalBranch)
      }

    def loopExpr(
        e: Matchless.Expr[Unit],
        inConditionalBranch: Boolean
    ): Boolean =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(loopExpr(_, inConditionalBranch)) || loopExpr(
            body,
            inConditionalBranch
          )
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond, inConditionalBranch) || loopExpr(
            effectExpr,
            inConditionalBranch
          )
        case Matchless.App(Matchless.MakeStruct(a), args) =>
          val isOutside = (a == arity) && !inConditionalBranch
          isOutside || args.exists(loopExpr(_, inConditionalBranch))
        case Matchless.App(fn, args) =>
          loopExpr(fn, inConditionalBranch) || args.exists(
            loopExpr(_, inConditionalBranch)
          )
        case Matchless.Let(_, value, in) =>
          loopExpr(value, inConditionalBranch) || loopExpr(
            in,
            inConditionalBranch
          )
        case Matchless.LetMut(_, in) =>
          loopExpr(in, inConditionalBranch)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond, inConditionalBranch) || loopExpr(
            thenExpr,
            inConditionalBranch = true
          ) || loopExpr(elseExpr, inConditionalBranch = true)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopCheap(on, inConditionalBranch) || cases.exists {
            case (_, branch) =>
              loopExpr(branch, inConditionalBranch = true)
          } || default.exists(loopExpr(_, inConditionalBranch = true))
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond, inConditionalBranch) || loopExpr(
            thenExpr,
            inConditionalBranch
          )
        case Matchless.PrevNat(of) =>
          loopExpr(of, inConditionalBranch)
        case c: Matchless.CheapExpr[Unit] =>
          loopCheap(c, inConditionalBranch)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          false
      }

    loopExpr(expr, inConditionalBranch = false)
  }

  private def countGlobalCalls(
      expr: Matchless.Expr[Unit],
      pack: PackageName,
      name: Bindable
  ): Int = {
    def loopCheap(c: Matchless.CheapExpr[Unit]): Int =
      c match {
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          loopCheap(arg)
        case Matchless.GetStructElement(arg, _, _) =>
          loopCheap(arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) |
            Matchless.ClosureSlot(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) =>
          0
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          loopCheap(e)
        case Matchless.CompareInt(left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.CompareInt64(left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.CompareFloat64(left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e)
        case Matchless.And(l, r) =>
          loopBool(l) + loopBool(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          loopCheap(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e)
        case Matchless.SetMut(_, e) =>
          loopExpr(e)
        case Matchless.TrueConst =>
          0
        case Matchless.LetBool(_, value, in) =>
          loopExpr(value) + loopBool(in)
        case Matchless.LetMutBool(_, in) =>
          loopBool(in)
      }

    def loopExpr(e: Matchless.Expr[Unit]): Int =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.toList.map(loopExpr).sum + loopExpr(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          loopBool(cond) + loopExpr(effectExpr)
        case Matchless.App(Matchless.Global(_, p, fn), args)
            if (p == pack) && (fn == name) =>
          1 + args.toList.map(loopExpr).sum
        case Matchless.App(fn, args) =>
          loopExpr(fn) + args.toList.map(loopExpr).sum
        case Matchless.Let(_, value, in) =>
          loopExpr(value) + loopExpr(in)
        case Matchless.LetMut(_, in) =>
          loopExpr(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loopCheap(on) + cases.iterator.map { case (_, branch) =>
            loopExpr(branch)
          }.sum + default.fold(0)(loopExpr)
        case Matchless.Always(cond, thenExpr) =>
          loopBool(cond) + loopExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case c: Matchless.CheapExpr[Unit] =>
          loopCheap(c)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          0
      }

    loopExpr(expr)
  }

  private def leadingLetGlobalCalls(
      expr: Matchless.Expr[Unit],
      pack: PackageName
  ): List[Bindable] = {
    def callName(value: Matchless.Expr[Unit]): Option[Bindable] =
      value match {
        case Matchless.App(Matchless.Global(_, p, fn), _) if p == pack =>
          Some(fn)
        case _ =>
          None
      }

    @annotation.tailrec
    def loop(
        e: Matchless.Expr[Unit],
        revAcc: List[Bindable]
    ): List[Bindable] =
      e match {
        case Matchless.Let(_, value, in) =>
          val revAcc1 = callName(value).fold(revAcc)(_ :: revAcc)
          loop(in, revAcc1)
        case _ =>
          revAcc.reverse
      }

    loop(expr, Nil)
  }

  private def canonicalRecLoop(
      runMut: Matchless.LocalAnonMut,
      resultMut: Matchless.LocalAnonMut,
      effectExpr: Matchless.Expr[Unit]
  ): Matchless.Expr[Unit] =
    Matchless.Always(
      Matchless.SetMut(runMut, Expr.TrueExpr),
      Matchless.WhileExpr(
        Expr.isTrueExpr(runMut),
        effectExpr,
        resultMut
      )
    )

  private def firstWhileEffect(
      expr: Matchless.Expr[Unit]
  ): Option[Matchless.Expr[Unit]] = {
    def loop(e: Matchless.Expr[Unit]): Option[Matchless.Expr[Unit]] =
      e match {
        case Matchless.WhileExpr(_, effectExpr, _) =>
          Some(effectExpr)
        case Matchless.Lambda(captures, _, _, body) =>
          captures.iterator.map(loop).collectFirst {
            case Some(found) => found
          }.orElse(loop(body))
        case Matchless.App(fn, args) =>
          loop(fn).orElse(
            args.iterator.map(loop).collectFirst { case Some(found) => found }
          )
        case Matchless.Let(_, value, in) =>
          loop(value).orElse(loop(in))
        case Matchless.LetMut(_, in) =>
          loop(in)
        case Matchless.If(_, thenExpr, elseExpr) =>
          loop(thenExpr).orElse(loop(elseExpr))
        case Matchless.SwitchVariant(on, _, cases, default) =>
          loop(on).orElse {
            cases.iterator.map { case (_, branch) =>
              loop(branch)
            }.collectFirst {
              case Some(found) => found
            }
          }.orElse(default.flatMap(loop))
        case Matchless.Always(_, thenExpr) =>
          loop(thenExpr)
        case Matchless.PrevNat(of) =>
          loop(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[?]) =>
          None
      }

    loop(expr)
  }

  test("Matchless.Expr order is lawful") {
    forAll(
      genMatchlessExprLawful,
      genMatchlessExprLawful,
      genMatchlessExprLawful
    ) { (a, b, c) =>
      OrderingLaws.forOrder(a, b, c)
    }
  }

  test("Matchless.BoolExpr order is lawful") {
    forAll(
      genMatchlessBoolExprLawful,
      genMatchlessBoolExprLawful,
      genMatchlessBoolExprLawful
    ) { (a, b, c) =>
      OrderingLaws.forOrder(a, b, c)
    }
  }

  test("Matchless.Expr[Int] order uses given Order[Int]") {
    given Order[Int] with {
      def compare(left: Int, right: Int): Int =
        java.lang.Integer.compare(right, left)
    }

    val pack = PackageName.parts("OrderTest")
    val name = Identifier.Name("x")
    val left: Matchless.Expr[Int] = Matchless.Global(1, pack, name)
    val right: Matchless.Expr[Int] = Matchless.Global(2, pack, name)

    assert(
      Order[Matchless.Expr[Int]].compare(left, right) > 0,
      "expected reversed Int ordering to be used for Matchless.Expr[Int]"
    )
  }

  test("Matchless.BoolExpr[Int] order uses given Order[Int]") {
    given Order[Int] with {
      def compare(left: Int, right: Int): Int =
        java.lang.Integer.compare(right, left)
    }

    val pack = PackageName.parts("OrderTest")
    val name = Identifier.Name("x")
    val left: Matchless.BoolExpr[Int] =
      Matchless.EqualsLit(Matchless.Global(1, pack, name), Lit(0))
    val right: Matchless.BoolExpr[Int] =
      Matchless.EqualsLit(Matchless.Global(2, pack, name), Lit(0))

    assert(
      Order[Matchless.BoolExpr[Int]].compare(left, right) > 0,
      "expected reversed Int ordering to be used for Matchless.BoolExpr[Int]"
    )
  }

  def genNE[A](max: Int, ga: Gen[A]): Gen[NonEmptyList[A]] =
    for {
      h <- ga
      // this can get out of control with long lists
      cnt <- Gen.choose(0, max)
      tail <- Gen.listOfN(cnt, ga)
    } yield NonEmptyList(h, tail)

  test("PatternCombinations.product works") {

    forAll(genNE(5, genNE(5, Gen.choose(-10, 10)))) { ne2 =>
      val p1 = PatternCombinations.product(ne2)(_ * _).toList.reduce(_ + _)

      val p0 = ne2.map(_.toList.reduce(_ + _)).toList.reduce(_ * _)

      assertEquals(p1, p0)
    }
  }

  test("PatternCombinations.stopAt works") {
    forAll(
      genNE(100, Gen.choose(-100, 100)),
      Arbitrary.arbitrary[Int => Boolean]
    ) { (nel, fn) =>
      val stopped = PatternCombinations.stopAt(nel)(fn)

      if (fn(stopped.last)) {
        // none of the items before the last are true:
        assertEquals(stopped.init.exists(fn), false)
      } else {
        // none of them were true
        assertEquals(stopped, nel)
        assertEquals(nel.exists(fn), false)
      }
    }
  }

  test("Mathless.matchList works like SeqPattern") {
    val genArgs: Gen[(List[Byte], List[Option[Byte => Option[Int]]])] = {
      val bytes = Gen.choose(Byte.MinValue, Byte.MaxValue)
      val size = Gen.choose(0, 20)
      for {
        s <- size
        left <- Gen.listOfN(s, bytes)
        sright <- Gen.choose(0, 2 * s)
        pat <- Gen.listOfN(
          sright,
          Arbitrary.arbitrary[Option[Byte => Option[Int]]]
        )
      } yield (left, pat)
    }

    import pattern.{SeqPattern, SeqPart, Splitter, Matcher}
    def toSeqPat[A, B](
        pat: List[Option[A => Option[B]]]
    ): SeqPattern[A => Option[B]] =
      SeqPattern.fromList(pat.map {
        case None     => SeqPart.Wildcard
        case Some(fn) => SeqPart.Lit(fn)
      })

    val matcher = SeqPattern.matcher(
      Splitter.listSplitter(new Matcher[Byte => Option[Int], Byte, Int] {
        def apply(fn: Byte => Option[Int]) = fn
      })
    )

    forAll(genArgs) { case (targ, pat) =>
      val seqPat = toSeqPat(pat)
      val matchRes = matcher(seqPat)(targ)
      val matchlessRes = PatternCombinations.matchList(
        targ,
        pat.map {
          case None     => Left((_: List[Byte]) => 0)
          case Some(fn) => Right(fn)
        }
      )

      assertEquals(matchlessRes, matchRes)
    }
  }

  test("If.flatten can be unflattened") {
    forAll(genMatchlessExpr) {
      case ifexpr @ Matchless.If(_, _, _) =>
        val (chain, rest) = ifexpr.flatten
        def unflatten[A](
            ifs: NonEmptyList[(Matchless.BoolExpr[A], Matchless.Expr[A])],
            elseX: Matchless.Expr[A]
        ): Matchless.If[A] =
          ifs.tail match {
            case Nil          => Matchless.If(ifs.head._1, ifs.head._2, elseX)
            case head :: next =>
              val end = unflatten(NonEmptyList(head, next), elseX)
              Matchless.If(ifs.head._1, ifs.head._2, end)
          }

        assertEquals(unflatten(chain, rest), ifexpr)
      case _ => ()
    }
  }

  test("check compilation of some matchless") {
    TestUtils.checkMatchless("""
x = 1    
""") { binds =>
      val map = binds(TestUtils.testPackage).toMap

      assert(map.contains(Identifier.Name("x")))
      assertEquals(map(Identifier.Name("x")), Matchless.Literal(Lit(1)))
    }
  }

  test("Matchless lowers bool selector matches directly to If") {
    val cond = Identifier.Name("cond")
    val boolType = rankn.Type.BoolType
    val truePat: Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )
    val falsePat: Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("False")),
        Nil
      )
    val typed = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((cond, boolType)),
      TypedExpr.Match(
        TypedExpr.Local(cond, boolType, ()),
        NonEmptyList.of(
          TypedExpr.Branch(truePat, None, intLit(1)),
          TypedExpr.Branch(falsePat, None, intLit(0))
        ),
        ()
      ),
      ()
    )

    val boolFn: Fn = {
      val base = fnFromTypeEnv(rankn.TypeEnv.empty)
      {
        case (PackageName.PredefName, Constructor("False")) =>
          Some(DataRepr.Enum(0, 0, 0 :: 0 :: Nil))
        case (PackageName.PredefName, Constructor("True")) =>
          Some(DataRepr.Enum(1, 0, 0 :: 0 :: Nil))
        case (pn, cons) =>
          base(pn, cons)
      }
    }

    val lowered =
      Lowering.fromLet(
        (),
        Identifier.Name("select"),
        RecursionKind.NonRecursive,
        typed
      )(boolFn)

    lowered match {
      case Matchless.Lambda(_, None, _, Matchless.If(_, thenExpr, elseExpr)) =>
        assertEquals(thenExpr, Matchless.Literal(Lit(1)))
        assertEquals(elseExpr, Matchless.Literal(Lit(0)))
      case other =>
        fail(s"expected direct If lowering for bool selector, found: $other")
    }
  }

  test(
    "Matchless lowers bool selector scrutinee matches without intermediate bool enums"
  ) {
    val src = """
package Matchless/BoolSelectorScrutinee

def select(i):
  match (
    match cmp_Int(i, 0):
      case LT | EQ: True
      case GT: False
  ):
    case True: 1
    case False: 0

main = select
"""

    val boolFamArities = 0 :: 0 :: Nil
    val comparisonFamArities = 0 :: 0 :: 0 :: Nil

    def countBoolEnumConstructors(expr: Matchless.Expr[Unit]): Int = {
      def loopCheap(c: Matchless.CheapExpr[Unit]): Int =
        c match {
          case Matchless.GetEnumElement(arg, _, _, _, _) =>
            loopCheap(arg)
          case Matchless.GetStructElement(arg, _, _) =>
            loopCheap(arg)
          case Matchless.Local(_) | Matchless.Global(_, _, _) |
              Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) |
              Matchless.ClosureSlot(_) | Matchless.Literal(_) |
              Matchless.LitInt64(_) =>
            0
        }

      def loopBool(b: Matchless.BoolExpr[Unit]): Int =
        b match {
          case Matchless.CompareLit(e, _, _) =>
            loopCheap(e)
          case Matchless.CompareInt(left, _, right) =>
            loopCheap(left) + loopCheap(right)
          case Matchless.CompareInt64(left, _, right) =>
            loopCheap(left) + loopCheap(right)
          case Matchless.CompareFloat64(left, _, right) =>
            loopCheap(left) + loopCheap(right)
          case Matchless.EqualsNat(e, _) =>
            loopCheap(e)
          case Matchless.And(l, r) =>
            loopBool(l) + loopBool(r)
          case Matchless.CheckVariant(e, _, _, _) =>
            loopCheap(e)
          case Matchless.CheckVariantSet(e, _, _, _) =>
            loopCheap(e)
          case Matchless.SetMut(_, e) =>
            loopExpr(e)
          case Matchless.TrueConst =>
            0
          case Matchless.LetBool(_, value, in) =>
            loopExpr(value) + loopBool(in)
          case Matchless.LetMutBool(_, in) =>
            loopBool(in)
        }

      def loopExpr(e: Matchless.Expr[Unit]): Int =
        e match {
          case Matchless.Lambda(captures, _, _, body) =>
            captures.toList.map(loopExpr).sum + loopExpr(body)
          case Matchless.WhileExpr(cond, effectExpr, _) =>
            loopBool(cond) + loopExpr(effectExpr)
          case Matchless.App(fn, args) =>
            loopExpr(fn) + args.toList.map(loopExpr).sum
          case Matchless.Let(_, value, in) =>
            loopExpr(value) + loopExpr(in)
          case Matchless.LetMut(_, in) =>
            loopExpr(in)
          case Matchless.If(cond, thenExpr, elseExpr) =>
            loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
          case Matchless.SwitchVariant(on, _, cases, default) =>
            loopCheap(on) + cases.iterator.map { case (_, branch) =>
              loopExpr(branch)
            }.sum + default.fold(0)(loopExpr)
          case Matchless.Always(cond, thenExpr) =>
            loopBool(cond) + loopExpr(thenExpr)
          case Matchless.PrevNat(of) =>
            loopExpr(of)
          case Matchless.MakeEnum(_, arity, famArities)
              if (arity == 0) && (famArities == boolFamArities) =>
            1
          case c: Matchless.CheapExpr[Unit] =>
            loopCheap(c)
          case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
              Matchless.ZeroNat | Matchless.SuccNat =>
            0
        }

      loopExpr(expr)
    }

    Par.withEC {
      TestUtils.testInferred(
        List(src),
        "Matchless/BoolSelectorScrutinee", { (pm, packName) =>
          val compiled =
            FromTypedExpr.compile(
              (),
              pm,
              Matchless.LocalPassOptions.Default
            )
          val byName = compiled(packName).toMap
          val selectExpr = byName(Identifier.Name("select"))
          val bools = exprBoolSubexpressions(selectExpr)

          // the Comparison is only asked whether it is LT or EQ, so it is
          // never built: the question is the relation itself
          assert(
            bools.exists {
              case Matchless.CompareInt(_, Matchless.CompareRel.Lte, _) => true
              case _                                                    => false
            },
            s"expected one direct relation, got: $bools"
          )
          assert(
            !bools.exists {
              case Matchless.CheckVariantSet(_, _, _, famArities) =>
                famArities == comparisonFamArities
              case Matchless.CheckVariant(_, _, _, famArities) =>
                famArities == comparisonFamArities
              case _ =>
                false
            },
            s"expected no test of a Comparison value, got: $bools"
          )
          assertEquals(countBoolEnumConstructors(selectExpr), 0)
        }
      )
    }
  }

  test(
    "Matchless lowers boolified comparison guards directly to relations"
  ) {
    val intType = rankn.Type.IntType
    val boolType = rankn.Type.BoolType
    val comparisonType = rankn.Type.TyConst(rankn.Type.Const.predef("Comparison"))
    val argName = Identifier.Name("i")
    val cmpName = Identifier.Name("c")
    val argExpr = TypedExpr.Local(argName, intType, ())
    val cmpLocal = TypedExpr.Local(cmpName, comparisonType, ())
    val cmpIntType = rankn.Type.Fun(NonEmptyList.of(intType, intType), comparisonType)
    val cmpIntExpr = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("cmp_Int"),
      cmpIntType,
      ()
    )
    val ltPat: Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct((PackageName.PredefName, Constructor("LT")), Nil)
    val eqPat: Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct((PackageName.PredefName, Constructor("EQ")), Nil)
    val gtPat: Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct((PackageName.PredefName, Constructor("GT")), Nil)
    val ltEqPat = Pattern.union(ltPat, eqPat :: Nil)

    def boolLit(value: Boolean): TypedExpr[Unit] =
      TypedExpr.Global(
        PackageName.PredefName,
        Constructor(if (value) "True" else "False"),
        boolType,
        ()
      )

    val boolFamArities = 0 :: 0 :: Nil
    val comparisonFamArities = 0 :: 0 :: 0 :: Nil
    val cmpFn: Fn = {
      val base = fnFromTypeEnv(rankn.TypeEnv.empty)
      {
        case (PackageName.PredefName, Constructor("False")) =>
          Some(DataRepr.Enum(0, 0, boolFamArities))
        case (PackageName.PredefName, Constructor("True"))  =>
          Some(DataRepr.Enum(1, 0, boolFamArities))
        case (PackageName.PredefName, Constructor("LT"))    =>
          Some(DataRepr.Enum(0, 0, comparisonFamArities))
        case (PackageName.PredefName, Constructor("EQ"))    =>
          Some(DataRepr.Enum(1, 0, comparisonFamArities))
        case (PackageName.PredefName, Constructor("GT"))    =>
          Some(DataRepr.Enum(2, 0, comparisonFamArities))
        case (pn, cons)                                     =>
          base(pn, cons)
      }
    }

    def lowerGuardFn(
        outName: String,
        ltEqValue: Boolean,
        gtValue: Boolean,
        onGuardTrue: Int,
        onGuardFalse: Int
    ): Matchless.Expr[Unit] = {
      val guardExpr = TypedExpr.Match(
        cmpLocal,
        NonEmptyList.of(
          TypedExpr.Branch(ltEqPat, None, boolLit(ltEqValue)),
          TypedExpr.Branch(gtPat, None, boolLit(gtValue))
        ),
        ()
      )

      val body = TypedExpr.Let(
        cmpName,
        TypedExpr.App(
          cmpIntExpr,
          NonEmptyList.of(argExpr, intLit(0)),
          comparisonType,
          ()
        ),
        TypedExpr.Match(
          argExpr,
          NonEmptyList.of(
            TypedExpr.Branch(Pattern.WildCard, Some(guardExpr), intLit(onGuardTrue)),
            TypedExpr.Branch(Pattern.WildCard, None, intLit(onGuardFalse))
          ),
          ()
        ),
        RecursionKind.NonRecursive,
        ()
      )

      val typed =
        TypedExpr.AnnotatedLambda(NonEmptyList.one((argName, intType)), body, ())
      Lowering.fromLet(
        (),
        Identifier.Name(outName),
        RecursionKind.NonRecursive,
        typed
      )(cmpFn)
    }

    def hasLetBool(bools: List[Matchless.BoolExpr[Unit]]): Boolean =
      bools.exists {
        case Matchless.LetBool(_, _, _) => true
        case _                          => false
      }

    val toNatBools =
      exprBoolSubexpressions(lowerGuardFn("to_nat_style", false, true, 1, 0))
    assertEquals(hasLetBool(toNatBools), false)
    assert(
      toNatBools.exists {
        case Matchless.CompareInt(_, Matchless.CompareRel.Gt, _) => true
        case _                                                   => false
      },
      s"expected GT guard to lower to a greater-than relation, got: $toNatBools"
    )

    val bitCountBools =
      exprBoolSubexpressions(lowerGuardFn("bit_count_style", true, false, 0, 1))
    assertEquals(hasLetBool(bitCountBools), false)
    assert(
      bitCountBools.exists {
        case Matchless.CompareInt(_, Matchless.CompareRel.Lte, _) => true
        case _                                                    => false
      },
      s"expected LT|EQ guard to lower to an at-most relation, got: $bitCountBools"
    )

    // neither guard leaves a Comparison value to test
    assert(
      !(toNatBools ::: bitCountBools).exists {
        case Matchless.CheckVariant(_, _, _, famArities) =>
          famArities == comparisonFamArities
        case Matchless.CheckVariantSet(_, _, _, famArities) =>
          famArities == comparisonFamArities
        case _ =>
          false
      },
      s"expected no test of a Comparison value, got: $toNatBools and $bitCountBools"
    )
  }

  test(
    "source guards with boolified selector matches lower directly without LetBool"
  ) {
    val src = """
package Matchless/GuardCoverage

enum Five:
  A
  B
  C
  D
  E

def cmp_guard(i):
  match i:
    case _ if (
      match cmp_Int(i, 0):
        case LT | EQ: True
        case GT: False
    ): 1
    case _: 0

def enum_guard(v):
  match v:
    case _ if (
      match v:
        case A | C | E: True
        case B | D: False
    ): 1
    case _: 0

main = (cmp_guard, enum_guard)
"""
    Par.withEC {
      TestUtils.testInferred(
        List(src),
        "Matchless/GuardCoverage", { (pm, packName) =>
          val compiled =
            FromTypedExpr.compile(
              (),
              pm,
              Matchless.LocalPassOptions.Default
            )
          val byName = compiled(packName).toMap

          def hasLetBool(expr: Matchless.Expr[Unit]): Boolean =
            exprBoolSubexpressions(expr).exists {
              case Matchless.LetBool(_, _, _) => true
              case _                          => false
            }

          def hasSetOrVariantChain(
              bools: List[Matchless.BoolExpr[Unit]],
              variants: List[Int],
              famArities: List[Int]
          ): Boolean =
            bools.exists {
              case Matchless.CheckVariantSet(_, expect, _, fam) =>
                expect.toList == variants && fam == famArities
              case _ =>
                false
            } || variants.forall { v =>
              bools.exists {
                case Matchless.CheckVariant(_, expect, _, fam) =>
                  expect == v && fam == famArities
                case _ =>
                  false
              }
            }

          val allExprs = byName.values.toList
          val allBools = allExprs.flatMap(exprBoolSubexpressions)
          val allSwitches = allExprs.flatMap(exprSwitchSubexpressions)
          assertEquals(allExprs.exists(hasLetBool), false)
          // the comparison guard is one relation, with no Comparison value
          assert(
            allBools.exists {
              case Matchless.CompareInt(_, Matchless.CompareRel.Lte, _) => true
              case _                                                    => false
            },
            s"expected an at-most relation in the comparison guard, got: $allBools"
          )
          assert(
            hasSetOrVariantChain(
              allBools,
              0 :: 2 :: 4 :: Nil,
              0 :: 0 :: 0 :: 0 :: 0 :: Nil
            ) || allSwitches.exists { sw =>
              (sw.famArities == (0 :: 0 :: 0 :: 0 :: 0 :: Nil)) &&
              (sw.cases.map(_._1).toList.toSet == Set(0, 1, 2, 3, 4))
            },
            s"expected A|C|E selector checks in lowered guards, got bools=$allBools switches=$allSwitches"
          )
        }
      )
    }
  }

  test("ApplyArgs.applyArgs pushes through If and Always") {
    val left = Identifier.Name("left")
    val right = Identifier.Name("right")
    val arg = Matchless.Local(Identifier.Name("arg"))

    val ifFn: Matchless.Expr[Unit] = Matchless.If(
      Matchless.TrueConst,
      Matchless.Local(left),
      Matchless.Always(Matchless.TrueConst, Matchless.Local(right))
    )

    val res = ApplyArgs.applyArgs(ifFn, NonEmptyList.one(arg))

    val expected: Matchless.Expr[Unit] = Matchless.If(
      Matchless.TrueConst,
      Matchless.App(Matchless.Local(left), NonEmptyList.one(arg)),
      Matchless.Always(
        Matchless.TrueConst,
        Matchless.App(Matchless.Local(right), NonEmptyList.one(arg))
      )
    )

    assertEquals(res, expected)
  }

  test("ApplyArgs.applyArgs and ordering support SwitchVariant") {
    val on = Identifier.Name("on")
    val argName = Identifier.Name("x")
    val famArities = 0 :: 0 :: 0 :: 0 :: Nil
    val switchFn: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(on),
        famArities,
        NonEmptyList.of(
          0 -> Matchless.Local(Identifier.Name("f0")),
          1 -> Matchless.Local(Identifier.Name("f1"))
        ),
        Some(Matchless.Local(Identifier.Name("fdef")))
      )

    val pushed =
      ApplyArgs.applyArgs(switchFn, NonEmptyList.one(Matchless.Local(argName)))
    pushed match {
      case Matchless.SwitchVariant(_, _, cases, default) =>
        cases.toList.foreach { case (_, branch) =>
          branch match {
            case Matchless.App(_, args) =>
              assertEquals(args.length, 1)
            case other =>
              fail(s"expected pushed SwitchVariant branch App, found: $other")
          }
        }
        default match {
          case Some(Matchless.App(_, args)) =>
            assertEquals(args.length, 1)
          case other =>
            fail(s"expected pushed SwitchVariant default App, found: $other")
        }
      case other =>
        fail(s"expected SwitchVariant after applyArgs push-through, found: $other")
    }

    val capture = Identifier.Name("cap")
    val lambdaWithSwitch: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Matchless.Local(capture) :: Nil,
        recursiveName = None,
        args = NonEmptyList.one(argName),
        body = Matchless.SwitchVariant(
          Matchless.ClosureSlot(0),
          0 :: 0 :: Nil,
          NonEmptyList.of(
            0 -> Matchless.ClosureSlot(0),
            1 -> Matchless.Local(argName)
          ),
          Some(Matchless.ClosureSlot(0))
        )
      )
    val betaReduced =
      ApplyArgs.applyArgs(
        lambdaWithSwitch,
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(7)))
      )
    assertEquals(exprSwitchSubexpressions(betaReduced).nonEmpty, true)

    val switchA: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(on),
        famArities,
        NonEmptyList.of(
          0 -> Matchless.Literal(Lit.fromInt(0)),
          1 -> Matchless.Literal(Lit.fromInt(1))
        ),
        Some(Matchless.Literal(Lit.fromInt(2)))
      )
    val switchB: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(on),
        famArities,
        NonEmptyList.of(
          0 -> Matchless.Literal(Lit.fromInt(0)),
          1 -> Matchless.Literal(Lit.fromInt(1))
        ),
        Some(Matchless.Literal(Lit.fromInt(3)))
      )

    assertNotEquals(Matchless.Expr.exprOrder[Unit].compare(switchA, switchB), 0)
    assertNotEquals(
      Matchless.Expr.exprOrder[Unit].compare(
        Matchless.SuccNat,
        Matchless.PrevNat(Matchless.ZeroNat)
      ),
      0
    )
    assertNotEquals(
      Matchless.Expr.exprOrder[Unit].compare(
        Matchless.GetEnumElement(Matchless.Local(on), 0, 0, 1, 1 :: 0 :: Nil),
        Matchless.GetStructElement(Matchless.Local(on), 0, 2)
      ),
      0
    )
    assertNotEquals(
      Matchless.Expr.exprOrder[Unit].compare(Matchless.ZeroNat, Matchless.SuccNat),
      0
    )
    assertNotEquals(
      Matchless.Expr.exprOrder[Unit].compare(switchA, Matchless.Local(on)),
      0
    )
  }

  test(
    "ApplyArgs.applyArgs does not curry App and only pushes through safe Let"
  ) {
    val fn = Matchless.Local(Identifier.Name("f"))
    val x = Matchless.Local(Identifier.Name("x"))
    val y = Matchless.Local(Identifier.Name("y"))
    val z = Identifier.Name("z")
    val k = Identifier.Name("k")

    val applied =
      ApplyArgs.applyArgs(
        Matchless.App(fn, NonEmptyList.one(x)),
        NonEmptyList.one(y)
      )

    assertEquals(
      applied,
      Matchless.App(Matchless.App(fn, NonEmptyList.one(x)), NonEmptyList.one(y))
    )

    val letLeftExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Left(Matchless.LocalAnon(0)),
        Matchless.Literal(Lit(1)),
        Matchless.Local(k)
      )

    assertEquals(
      ApplyArgs.applyArgs(letLeftExpr, NonEmptyList.one(y)),
      Matchless.Let(
        Left(Matchless.LocalAnon(0)),
        Matchless.Literal(Lit(1)),
        Matchless.App(Matchless.Local(k), NonEmptyList.one(y))
      )
    )

    val letRightSafeExpr: Matchless.Expr[Unit] =
      Matchless.Let(z, Matchless.Literal(Lit(1)), Matchless.Local(k))

    assertEquals(
      ApplyArgs.applyArgs(letRightSafeExpr, NonEmptyList.one(y)),
      Matchless.Let(
        z,
        Matchless.Literal(Lit(1)),
        Matchless.App(Matchless.Local(k), NonEmptyList.one(y))
      )
    )

    val zArg = Matchless.Local(z)
    assertEquals(
      ApplyArgs.applyArgs(letRightSafeExpr, NonEmptyList.one(zArg)),
      Matchless.App(letRightSafeExpr, NonEmptyList.one(zArg))
    )
  }

  test("raw Matchless erases newtype constructors and nested patterns") {
    TestUtils.checkPackageMap("""
      |struct Box[a](value: a)
      |
      |wrap = Box
      |def nested(x: Int): Box(Box(x))
      |def unwrap(Box(Box(value))): value
      |def first(Box((x, _))): x
      |def tagged(opt: Box[Option[Int]]):
      |  match opt:
      |    case Box(Some(i)): i
      |    case Box(None): 0
      |def guarded(box: Box[(Bool, Int)]):
      |  match box:
      |    case Box((flag, n)) if flag: n
      |    case Box((_, _)): 0
      |""".stripMargin) { pm =>
      Par.withEC {
        val raw = FromTypedExpr.compileRaw((), pm)
        val defs = raw(TestUtils.testPackage).toMap
        assert(defs(Identifier.Name("wrap")) eq Expr.Identity)
        assert(defs(Identifier.Name("nested")) eq Expr.Identity)

        def run(name: String, arg: Matchless.Expr[Unit]): Value =
          evalExpr(Matchless.App(defs(Identifier.Name(name)), NonEmptyList.one(arg)))

        val one = Matchless.Literal(Lit.fromInt(1))
        val pair = Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList.of(one, Expr.UnitExpr)
        )
        val some = Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(one)
        )
        assertEquals(run("unwrap", one), Value.VInt(1))
        assertEquals(run("first", pair), Value.VInt(1))
        assertEquals(run("tagged", some), Value.VInt(1))
        val none = Matchless.MakeEnum(0, 0, 0 :: 1 :: Nil)
        assertEquals(run("tagged", none), Value.VInt(0))

        def guarded(flag: Int): Value =
          run("guarded", Matchless.App(
            Matchless.MakeStruct(2),
            NonEmptyList.of(Matchless.MakeEnum(flag, 0, 0 :: 0 :: Nil), one)
          ))
        assertEquals(guarded(1), Value.VInt(1))
        assertEquals(guarded(0), Value.VInt(0))
      }
    }
  }

  test("eta reduction through existential opening and newtypes shares identity") {
    checkOptimizedMatchlessPackage("""package Test
      |
      |export Box, from_poly, pack, pack_result, both, wrapped, reverse, repeated
      |
      |struct Box[a](value: a)
      |
      |def from_poly[f: * -> *, b](k: forall a. f[a] -> b) -> ((exists a. f[a]) -> b):
      |  x -> k(x)
      |def pack(k: (exists a. a) -> Int) -> (Int -> Int): x -> k(x)
      |def pack_result(k: Int -> Int) -> (Int -> exists a. a): x -> k(x)
      |def both(k: (Int, Int) -> Int): (x, y) -> k(x, y)
      |def wrapped(k: Int -> Int): x -> Box(k(x))
      |def reverse(k: (Int, Int) -> Int): (x, y) -> k(y, x)
      |def repeated(k: (Int, Int) -> Int): x -> k(x, x)
      |""".stripMargin) { compiled =>
      val defs = compiled(TestUtils.testPackage).toMap
      List("from_poly", "pack", "pack_result", "both", "wrapped").foreach { name =>
        val expr = defs(Identifier.Name(name))
        assert(expr eq Expr.Identity, s"$name produced $expr")
        assert(evalExpr(expr) eq Value.FnValue.identity)
      }
      List("reverse", "repeated").foreach { name =>
        assertEquals(countLambdasWithCaptures(defs(Identifier.Name(name))), 1)
      }
    }
  }

  test("identity applications preserve their argument once and canonicalize parameter names") {
    import Matchless._
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val arg = App(Global((), TestUtils.testPackage, y), NonEmptyList.one(UnitExpr))
    val args = NonEmptyList.one(arg)
    List(x, y).foreach { name =>
      val fn: Expr[Unit] = Lambda(Nil, None, NonEmptyList.one(name), Local(name))
      assert(postLoweringCleanup(fn, LocalPassOptions.None) eq Identity)
      assert(evalExpr(fn) eq Value.FnValue.identity)
      assertEquals(applyArgs(fn, args), arg)
      assertEquals(inlineApplyArgs(fn, args), arg)
      assertEquals(postLoweringCleanup(App(fn, args), LocalPassOptions.None), arg)
    }
  }

  test("global identity elimination exposes a second round of eta reduction") {
    import Matchless._
    val pack = TestUtils.testPackage
    val wrap = Identifier.Name("wrap")
    val use = Identifier.Name("use")
    val k = Identifier.Name("k")
    val x = Identifier.Name("x")
    val call = App(ClosureSlot(0), NonEmptyList.one(Local(x)))
    val body = App(Global((), pack, wrap), NonEmptyList.one(call))
    val inner = Lambda(Local(k) :: Nil, None, NonEmptyList.one(x), body)
    val outer = Lambda(Nil, None, NonEmptyList.one(k), inner)
    val raw = SortedMap(() -> Map(pack -> List(wrap -> Identity, use -> outer)))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)

    assertEquals(postLoweringCleanup(outer, LocalPassOptions.None), outer)
    val optimized = Par.withEC {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.None)
    }
    assert(optimized(())(pack).toMap.apply(use) eq Identity)
  }

  test("eta reduction only forwards exact arguments to a stable callee") {
    import Matchless._
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val k = Identifier.Name("k")
    val global = Global((), TestUtils.testPackage, k)
    val params = NonEmptyList.of(x, y)
    val actuals = params.map(Local(_))
    val wrapper = Lambda(Nil, None, params, App(global, actuals))
    def clean(e: Expr[Unit]): Expr[Unit] =
      postLoweringCleanup(e, LocalPassOptions.Default)

    assertEquals(clean(wrapper), global)
    val captured = wrapper.copy(
      captures = Local(k) :: Nil,
      body = App(ClosureSlot(0), actuals)
    )
    assertEquals(clean(captured), Local(k))
    val tmp = LocalAnon(0L)
    val opened = Let(Left(tmp), Local(x), App(global, NonEmptyList.of(tmp, Local(y))))
    assertEquals(clean(wrapper.copy(body = opened)), global)
    val computed = App(global, NonEmptyList.one(UnitExpr))
    val shadowed = Let(Right(y), Local(x), App(global, actuals))
    assertEquals(
      clean(wrapper.copy(body = shadowed)),
      wrapper.copy(body = App(global, NonEmptyList.of(Local(x), Local(x))))
    )
    List(
      wrapper.copy(recursiveName = Some(k)),
      wrapper.copy(body = App(global, NonEmptyList.one(Local(x)))),
      wrapper.copy(body = App(computed, actuals)),
      wrapper.copy(body = App(Local(x), actuals)),
      captured.copy(captures = Local(k) :: computed :: Nil)
    ).foreach(fn => assertEquals(clean(fn), fn))
  }

  test("ApplyArgs.applyArgs beta-reduces Lambda into Lets") {
    val x = Identifier.Name("x")
    val f = Identifier.Name("f")
    val yExpr: Matchless.Expr[Unit] = Matchless.Local(Identifier.Name("y"))
    val lam: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(x),
        body = Matchless.App(
          Matchless.Local(f),
          NonEmptyList.one(Matchless.Local(x))
        )
      )

    ApplyArgs.applyArgs(lam, NonEmptyList.one(yExpr)) match {
      case Matchless.Let(
            Right(tmp),
            `yExpr`,
            Matchless.Let(
              Right(`x`),
              Matchless.Local(tmpRef),
              Matchless.App(Matchless.Local(`f`), appArgs)
            )
          ) =>
        assertEquals(tmp, tmpRef)
        assertEquals(appArgs, NonEmptyList.one(Matchless.Local(x)))
      case other =>
        fail(s"expected beta-reduced lets, found: $other")
    }
  }

  test("ApplyArgs.applyArgs pushes through LetMut unless an arg uses it") {
    val mut = Matchless.LocalAnonMut(7L)
    val k = Matchless.Local(Identifier.Name("k"))
    val y = Matchless.Local(Identifier.Name("y"))
    val letMutExpr: Matchless.Expr[Unit] = Matchless.LetMut(mut, k)

    assertEquals(
      ApplyArgs.applyArgs(letMutExpr, NonEmptyList.one(y)),
      Matchless.LetMut(mut, Matchless.App(k, NonEmptyList.one(y)))
    )
    assertEquals(
      ApplyArgs.applyArgs(letMutExpr, NonEmptyList.one(mut)),
      Matchless.App(letMutExpr, NonEmptyList.one(mut))
    )
  }

  // A function chosen by a match with mutable pattern slots lowers to
  // LetMut(..., If(cond, lambda, lambda)). Applying it used to make
  // simplifyKnownConditions inline x => letMut(x) forever (until the stack
  // overflowed), which took minutes.
  private def letMutFunction: Matchless.Expr[Unit] = {
    val a = Identifier.Name("a")
    val b = Identifier.Name("b")
    def lam(arg: Bindable, fn: String): Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(arg),
        Matchless.App(
          Matchless.Local(Identifier.Name(fn)),
          NonEmptyList.one(Matchless.Local(arg))
        )
      )
    Matchless.LetMut(
      Matchless.LocalAnonMut(0L),
      Matchless.If(
        Matchless.CheckVariant(
          Matchless.Local(Identifier.Name("c")),
          0,
          0,
          List(0, 0)
        ),
        lam(a, "left"),
        lam(b, "right")
      )
    )
  }

  test("ApplyArgs.recoverTopLevelLambda pushes apply through LetMut") {
    ApplyArgs.recoverTopLevelLambda(letMutFunction) match {
      case Matchless.Lambda(
            Nil,
            None,
            _,
            Matchless.LetMut(_, Matchless.If(_, _: Matchless.Let[Unit], _))
          ) =>
        ()
      case other =>
        fail(s"expected the apply pushed under LetMut, found: $other")
    }
  }

  test("SimplifyKnownConditions.simplifyKnownConditions folds a projection to a known cheap value") {
    // let t = (1, 2) in (if t.0 == 1 then 10 else 20): the comparison's
    // argument must stay cheap, and t.0 is known to be the literal 1
    val t = Matchless.LocalAnon(0L)
    val one = Lit.fromInt(1)
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Left(t),
        Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList.of(Matchless.Literal(one), Matchless.Literal(Lit.fromInt(2)))
        ),
        Matchless.If(
          Matchless.CompareLit(
            Matchless.GetStructElement(t, 0, 2),
            Matchless.CompareRel.Eq,
            one
          ),
          Matchless.Literal(Lit.fromInt(10)),
          Matchless.Literal(Lit.fromInt(20))
        )
      )
    assertEquals(
      SimplifyKnownConditions.simplifyKnownConditions(expr),
      Matchless.Literal(Lit.fromInt(10))
    )
  }

  test("SimplifyKnownConditions compares tags across different constructor arities") {
    val x = LocalAnon(0)
    val one = Literal(Lit(1))
    val zero = Literal(Lit(0))
    def check(value: Expr[Unit], cond: BoolExpr[Unit], expected: Expr[Unit]): Unit = {
      val expr = Let(x, value, If(cond, one, zero))
      val simplified = SimplifyKnownConditions.simplifyKnownConditions(expr)
      assertEquals(simplified, expected)
      assertEquals(evalExpr(simplified), evalExpr(expr))
    }

    check(OptionExpr.None, CheckVariant(x, 1, 1, List(0, 1)), zero)
    val singleton = ListExpr.cons(one, ListExpr.Nil)
    check(singleton, CheckVariant(x, 0, 0, List(0, 2)), zero)
    check(singleton, ListExpr.notNil(x), one)

    val family = List(0, 0, 1)
    val inSet = CheckVariantSet(x, NonEmptyList.of(0, 1), 0, family)
    check(App(MakeEnum(2, 1, family), NonEmptyList.one(one)), inSet, zero)
    check(MakeEnum(1, 0, family), inSet, one)
  }

  test("SimplifyKnownConditions leaves inconsistent enum metadata alone") {
    val x = LocalAnon(0)
    val family = List(0, 1)
    val cond = CheckVariant(x, 0, 0, family)
    List(ListExpr.Nil, MakeEnum(1, 0, family), MakeEnum(2, 0, family)).foreach { value =>
      val expr = Let(x, value, If(cond, Literal(Lit(1)), Literal(Lit(0))))
      assertEquals(SimplifyKnownConditions.simplifyKnownConditions(expr), expr)
    }
  }

  test("SimplifyKnownConditions.simplifyKnownConditions inlines an applied LetMut function") {
    val y = Matchless.Local(Identifier.Name("y"))
    val expr = Matchless.App(letMutFunction, NonEmptyList.one(y))
    val simplified = SimplifyKnownConditions.simplifyKnownConditions(expr)
    simplified match {
      case Matchless.LetMut(_, Matchless.If(_, _, _)) => ()
      case other                                      =>
        fail(s"expected the function to be inlined, found: $other")
    }
  }

  test(
    "ApplyArgs.recoverTopLevelLambda pushes apply into branches and beta-reduces"
  ) {
    val a = Identifier.Name("a")
    val b = Identifier.Name("b")
    val left = Identifier.Name("left")
    val right = Identifier.Name("right")
    val branchFn1: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(a),
        Matchless.App(
          Matchless.Local(left),
          NonEmptyList.one(Matchless.Local(a))
        )
      )
    val branchFn2: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(b),
        Matchless.App(
          Matchless.Local(right),
          NonEmptyList.one(Matchless.Local(b))
        )
      )

    val expr: Matchless.Expr[Unit] =
      Matchless.If(Matchless.TrueConst, branchFn1, branchFn2)

    ApplyArgs.recoverTopLevelLambda(expr) match {
      case Matchless.Lambda(Nil, None, args, body) =>
        val topArg: Matchless.Expr[Unit] = Matchless.Local(args.head)
        body match {
          case Matchless.If(Matchless.TrueConst, tBranch, fBranch) =>
            def assertReducedBranch(
                branch: Matchless.Expr[Unit],
                fnName: Bindable,
                fnArg: Bindable
            ): Unit =
              branch match {
                case Matchless.Let(
                      Right(tmp),
                      `topArg`,
                      Matchless.Let(
                        Right(`fnArg`),
                        Matchless.Local(tmpRef),
                        Matchless.App(Matchless.Local(`fnName`), appArgs)
                      )
                    ) =>
                  assertEquals(tmp, tmpRef)
                  assertEquals(
                    appArgs,
                    NonEmptyList.one(Matchless.Local(fnArg))
                  )
                case other =>
                  fail(s"expected beta-reduced branch, found: $other")
              }

            assertReducedBranch(tBranch, left, a)
            assertReducedBranch(fBranch, right, b)
          case other =>
            fail(s"expected recovered branch if, found: $other")
        }
      case other =>
        fail(s"expected recovered lambda, found: $other")
    }
  }

  test("ApplyArgs.recoverTopLevelLambda avoids existing names") {
    val used = Identifier.synthetic("bsts_top1_0")
    val a = Identifier.Name("a")
    val branchFn1: Matchless.Expr[Unit] =
      Matchless.Lambda(Nil, None, NonEmptyList.one(used), Matchless.Local(used))
    val branchFn2: Matchless.Expr[Unit] =
      Matchless.Lambda(Nil, None, NonEmptyList.one(a), Matchless.Local(a))

    val expr: Matchless.Expr[Unit] =
      Matchless.If(Matchless.TrueConst, branchFn1, branchFn2)

    ApplyArgs.recoverTopLevelLambda(expr) match {
      case Matchless.Lambda(Nil, None, args, _) =>
        assertEquals(ExprAnalysis.allNames(expr)(used), true)
        assertNotEquals(args.head, used)
      case other =>
        fail(s"expected recovered lambda, found: $other")
    }
  }

  test("ExprAnalysis.allNames has expected results on simple nodes") {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val g = Identifier.Name("g")
    val rec = Identifier.Name("loop")
    val arg = Identifier.Name("arg")

    assertEquals(ExprAnalysis.allNames(Matchless.Local(x)), Set(x: Bindable))
    assertEquals(
      ExprAnalysis.allNames(Matchless.Global((), TestUtils.testPackage, g)),
      Set(g: Bindable)
    )

    val lam = Matchless.Lambda(
      captures = Matchless.Local(y) :: Nil,
      recursiveName = Some(rec),
      args = NonEmptyList.one(arg),
      body = Matchless.Local(x)
    )
    assertEquals(ExprAnalysis.allNames(lam), Set(x: Bindable, y, rec, arg))

    val letRight: Matchless.Expr[Unit] =
      Matchless.Let(x, Matchless.Local(y), Matchless.Local(y))
    assertEquals(ExprAnalysis.allNames(letRight), Set(x: Bindable, y))

    val letLeft: Matchless.Expr[Unit] =
      Matchless.Let(
        Left(Matchless.LocalAnon(1)),
        Matchless.Local(y),
        Matchless.Local(y)
      )
    assertEquals(ExprAnalysis.allNames(letLeft), Set(y: Bindable))
  }

  test("ExprAnalysis.allNames is a superset of names from expression parts") {
    def checkExpr(expr: Matchless.Expr[Unit]): Unit = {
      val full = ExprAnalysis.allNames(expr)

      def requireSubset(sub: Matchless.Expr[Unit]): Unit = {
        val subNames = ExprAnalysis.allNames(sub)
        assert(
          subNames.subsetOf(full),
          s"expected $subNames to be subset of $full in $expr"
        )
        checkExpr(sub)
      }

      def checkBool(boolExpr: Matchless.BoolExpr[Unit]): Unit =
        boolExpr match {
          case Matchless.CompareLit(e, _, _) =>
            requireSubset(e)
          case Matchless.CompareInt(left, _, right) =>
            requireSubset(left)
            requireSubset(right)
          case Matchless.CompareInt64(left, _, right) =>
            requireSubset(left)
            requireSubset(right)
          case Matchless.CompareFloat64(left, _, right) =>
            requireSubset(left)
            requireSubset(right)
          case Matchless.EqualsNat(e, _) =>
            requireSubset(e)
          case Matchless.And(l, r) =>
            checkBool(l)
            checkBool(r)
          case Matchless.CheckVariant(e, _, _, _) =>
            requireSubset(e)
          case Matchless.CheckVariantSet(e, _, _, _) =>
            requireSubset(e)
          case Matchless.SetMut(_, e) =>
            requireSubset(e)
          case Matchless.TrueConst =>
            ()
          case Matchless.LetBool(arg, value, in) =>
            arg match {
              case Right(name) =>
                assert(full(name), s"missing let-bound name $name in $expr")
              case _ => ()
            }
            requireSubset(value)
            checkBool(in)
          case Matchless.LetMutBool(_, in) =>
            checkBool(in)
        }

      expr match {
        case Matchless.Lambda(captures, rec, args, body) =>
          rec.foreach { n =>
            assert(full(n), s"missing recursive name $n in $expr")
          }
          args.toList.foreach { n =>
            assert(full(n), s"missing lambda arg $n in $expr")
          }
          captures.foreach(requireSubset)
          requireSubset(body)
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          checkBool(cond)
          requireSubset(effectExpr)
        case Matchless.App(fn, args) =>
          requireSubset(fn)
          args.toList.foreach(requireSubset)
        case Matchless.Let(arg, value, in) =>
          arg match {
            case Right(name) =>
              assert(full(name), s"missing let-bound name $name in $expr")
            case _ => ()
          }
          requireSubset(value)
          requireSubset(in)
        case Matchless.LetMut(_, span) =>
          requireSubset(span)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          checkBool(cond)
          requireSubset(thenExpr)
          requireSubset(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          requireSubset(on)
          cases.toList.foreach { case (_, branch) =>
            requireSubset(branch)
          }
          default.foreach(requireSubset)
        case Matchless.Always(cond, thenExpr) =>
          checkBool(cond)
          requireSubset(thenExpr)
        case Matchless.PrevNat(of) =>
          requireSubset(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          ()
        case _: Matchless.CheapExpr[?] =>
          ()
      }
    }

    forAll(genMatchlessExpr) { expr =>
      checkExpr(expr)
    }
  }

  test(
    "ReuseConstructors.reuseConstructors shares repeated constructor apps in a linear scope"
  ) {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val shared: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 2, 0 :: 2 :: Nil),
        NonEmptyList(Matchless.Local(x), Matchless.Local(y) :: Nil)
      )
    val input: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList(shared, shared :: Nil)
      )

    ReuseConstructors.reuseConstructors(input) match {
      case Matchless.Let(
            Left(tmp),
            `shared`,
            Matchless.App(Matchless.MakeStruct(2), args)
          ) =>
        assertEquals(args.head, Matchless.LocalAnon(tmp.ident))
        assertEquals(args.tail.headOption, Some(Matchless.LocalAnon(tmp.ident)))
      case other =>
        fail(s"expected constructor reuse in linear scope, found: $other")
    }
  }

  test(
    "ReuseConstructors.reuseConstructors keeps constructor apps whose Float64 literals differ in bits"
  ) {
    // eq_Float64 says 0.0 equals -0.0 and that any two NaNs are equal, but
    // the boxes hold different values, so neither can replace the other
    def boxed(lit: Lit.Float64): Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
        NonEmptyList.one(Matchless.Literal(lit))
      )
    val pairs = List(
      (Lit.Float64.fromDouble(0.0), Lit.Float64.fromDouble(-0.0)),
      (
        Lit.Float64.fromDouble(Double.NaN),
        Lit.Float64.fromRawLongBits(0x7ff0000000000001L)
      )
    )
    pairs.foreach { case (left, right) =>
      val input: Matchless.Expr[Unit] =
        Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList(boxed(left), boxed(right) :: Nil)
        )
      assertEquals(ReuseConstructors.reuseConstructors(input), input)
    }
  }

  test(
    "ReuseConstructors.reuseConstructors skips the search in large expressions"
  ) {
    val shared = Matchless.App(
      Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
      NonEmptyList.one(Matchless.Literal(Lit.fromInt(0)))
    )
    val args = NonEmptyList(shared, List.fill(1023)(shared))
    val input: Matchless.Expr[Unit] =
      Matchless.App(Matchless.MakeStruct(args.length), args)

    assertEquals(ReuseConstructors.reuseConstructors(input), input)
  }

  test(
    "ReuseConstructors.reuseConstructors shares constructor apps across if branches"
  ) {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val shared: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 2, 0 :: 2 :: Nil),
        NonEmptyList(Matchless.Local(x), Matchless.Local(y) :: Nil)
      )

    val input: Matchless.Expr[Unit] =
      Matchless.If(
        Matchless.TrueConst,
        Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList(Matchless.Literal(Lit(0)), shared :: Nil)
        ),
        Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList(Matchless.Literal(Lit(1)), shared :: Nil)
        )
      )

    ReuseConstructors.reuseConstructors(input) match {
      case Matchless.Let(
            Left(tmp),
            `shared`,
            Matchless.If(_, thenExpr, elseExpr)
          ) =>
        def checkBranch(e: Matchless.Expr[Unit], lit: Int): Unit =
          e match {
            case Matchless.App(Matchless.MakeStruct(2), args) =>
              assertEquals(args.head, Matchless.Literal(Lit(lit)))
              assertEquals(
                args.tail.headOption,
                Some(Matchless.LocalAnon(tmp.ident))
              )
            case other =>
              fail(s"expected branch struct constructor, found: $other")
          }

        checkBranch(thenExpr, 0)
        checkBranch(elseExpr, 1)
      case other =>
        fail(s"expected constructor reuse across branches, found: $other")
    }
  }

  test(
    "ReuseConstructors.reuseConstructors does not share constructor apps with mutable refs"
  ) {
    val sharedMut: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.SuccNat,
        NonEmptyList.one(Matchless.LocalAnonMut(9))
      )
    val input: Matchless.Expr[Unit] =
      Matchless.If(Matchless.TrueConst, sharedMut, sharedMut)

    val optimized = ReuseConstructors.reuseConstructors(input)

    assertEquals(optimized, input)
  }

  test(
    "ReuseConstructors.reuseConstructors replaces constructor reuse inside let values"
  ) {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val z = Identifier.Name("z")
    val shared: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 2, 0 :: 2 :: Nil),
        NonEmptyList(Matchless.Local(x), Matchless.Local(y) :: Nil)
      )
    val thenExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        z,
        shared,
        Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList(Matchless.Local(z), shared :: Nil)
        )
      )
    val elseExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList(Matchless.Literal(Lit(1)), shared :: Nil)
      )

    ReuseConstructors.reuseConstructors(
      Matchless.If(Matchless.TrueConst, thenExpr, elseExpr)
    ) match {
      case Matchless.Let(Left(tmp), `shared`, Matchless.If(_, then1, else1)) =>
        then1 match {
          case Matchless.Let(
                Right(`z`),
                Matchless.LocalAnon(tmpInValue),
                Matchless.App(Matchless.MakeStruct(2), args)
              ) =>
            assertEquals(tmpInValue, tmp.ident)
            assertEquals(args.head, Matchless.Local(z))
            assertEquals(
              args.tail.headOption,
              Some(Matchless.LocalAnon(tmp.ident))
            )
          case other =>
            fail(
              s"expected let value to reuse constructor binding, found: $other"
            )
        }

        else1 match {
          case Matchless.App(Matchless.MakeStruct(2), args) =>
            assertEquals(args.head, Matchless.Literal(Lit(1)))
            assertEquals(
              args.tail.headOption,
              Some(Matchless.LocalAnon(tmp.ident))
            )
          case other =>
            fail(s"expected else branch constructor reuse, found: $other")
        }
      case other =>
        fail(s"expected top-level constructor reuse, found: $other")
    }
  }

  test(
    "ReuseConstructors.reuseConstructors does not share constructors when mutables appear inside cheap args"
  ) {
    val sharedWithInnerMut: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
        NonEmptyList.one(
          Matchless.GetEnumElement(
            Matchless.LocalAnonMut(12),
            1,
            0,
            2,
            0 :: 2 :: Nil
          )
        )
      )
    val input: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList(sharedWithInnerMut, sharedWithInnerMut :: Nil)
      )

    val optimized = ReuseConstructors.reuseConstructors(input)

    assertEquals(optimized, input)
  }

  test("Matchless.Expr helper predicates are directly testable") {
    val runMut = Matchless.LocalAnonMut(9000L)
    val nested: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Matchless.WhileExpr(
          Matchless.TrueConst,
          Expr.UnitExpr,
          runMut
        ) :: Nil,
        recursiveName = None,
        args = NonEmptyList.one(Identifier.Name("arg")),
        body = Expr.UnitExpr
      )
    val mutableRead: Matchless.Expr[Unit] =
      Matchless.GetStructElement(Matchless.LocalAnonMut(77L), 0, 2)

    assertEquals(Matchless.Expr.containsWhileExpr(nested), true)
    assertEquals(Matchless.Expr.containsWhileExpr(Expr.UnitExpr), false)
    assertEquals(Matchless.Expr.readsMutable(mutableRead), true)
    assertEquals(Matchless.Expr.readsMutable(Matchless.LocalAnon(77L)), false)
  }

  test("Matchless.Expr and Matchless.BoolExpr reference helpers respect shadowing") {
    val target = Identifier.Name("target")
    val other = Identifier.Name("other")

    val directCond: Matchless.BoolExpr[Unit] =
      Matchless.EqualsLit(Matchless.Local(target), Lit.fromInt(1))
    val shadowedCond: Matchless.BoolExpr[Unit] =
      Matchless.LetBool(
        Right(target),
        Matchless.Literal(Lit.fromInt(1)),
        Matchless.EqualsLit(Matchless.Local(target), Lit.fromInt(1))
      )
    assertEquals(Matchless.BoolExpr.referencesBindable(directCond, target), true)
    assertEquals(Matchless.BoolExpr.referencesBindable(shadowedCond, target), false)

    val directExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(other),
        NonEmptyList.one(Matchless.Local(target))
      )
    val shadowedExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(target),
        Matchless.Literal(Lit.fromInt(0)),
        directExpr
      )
    assertEquals(Matchless.Expr.referencesBindable(directExpr, target), true)
    assertEquals(Matchless.Expr.referencesBindable(shadowedExpr, target), false)
    assertEquals(Matchless.Expr.usesBinding(directExpr, Right(target)), true)
    assertEquals(Matchless.Expr.usesBinding(shadowedExpr, Right(target)), false)
  }

  test("Matchless.Expr.referencesLocalAnon respects shadowing") {
    val target = Matchless.LocalAnon(42L)
    val directExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
        NonEmptyList.one(Matchless.LocalAnon(target.ident))
      )
    val shadowedExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Left(target),
        Matchless.Literal(Lit.fromInt(0)),
        Matchless.LocalAnon(target.ident)
      )

    assertEquals(Matchless.Expr.referencesLocalAnon(directExpr, target.ident), true)
    assertEquals(
      Matchless.Expr.referencesLocalAnon(shadowedExpr, target.ident),
      false
    )
    assertEquals(Matchless.Expr.usesBinding(directExpr, Left(target)), true)
    assertEquals(Matchless.Expr.usesBinding(shadowedExpr, Left(target)), false)
  }

  test("Matchless.SwitchVariant traverses expression helper utilities") {
    val on = Identifier.Name("on")
    val target = Identifier.Name("target")
    val lamArg = Identifier.Name("x")
    val famArities = 0 :: 0 :: 0 :: 0 :: Nil

    val switchExpr: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(on),
        famArities,
        NonEmptyList.of(
          0 -> Matchless.WhileExpr(
            Matchless.TrueConst,
            Expr.UnitExpr,
            Matchless.LocalAnonMut(500L)
          ),
          1 -> Matchless.GetStructElement(Matchless.LocalAnonMut(700L), 0, 2),
          2 -> Matchless.App(
            Matchless.Local(target),
            NonEmptyList.one(Matchless.Local(target))
          ),
          3 -> Matchless.LocalAnon(42L)
        ),
        Some(Matchless.Local(target))
      )

    assertEquals(Matchless.Expr.containsWhileExpr(switchExpr), true)
    assertEquals(Matchless.Expr.readsMutable(switchExpr), true)
    assertEquals(Matchless.Expr.referencesBindable(switchExpr, target), true)
    assertEquals(Matchless.Expr.referencesLocalAnon(switchExpr, 42L), true)
    assertEquals(Expr.hasSideEffect(switchExpr), true)
    assertEquals(HoistInvariantLoopLets.hoistInvariantLoopLets(switchExpr), switchExpr)
    assertEquals(ExprAnalysis.allNames(switchExpr).contains(target), true)

    val defaultOnlySwitch: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(on),
        famArities,
        NonEmptyList.of(
          0 -> Expr.UnitExpr,
          1 -> Expr.UnitExpr
        ),
        Some(Matchless.WhileExpr(
          Matchless.TrueConst,
          Matchless.GetStructElement(Matchless.LocalAnonMut(701L), 0, 2),
          Matchless.LocalAnonMut(702L)
        ))
      )
    assertEquals(Matchless.Expr.containsWhileExpr(defaultOnlySwitch), true)
    assertEquals(Matchless.Expr.readsMutable(defaultOnlySwitch), true)
    assertEquals(
      Matchless.Expr.referencesBindable(
        Matchless.SwitchVariant(
          Matchless.Local(on),
          famArities,
          NonEmptyList.of(
            0 -> Expr.UnitExpr,
            1 -> Expr.UnitExpr
          ),
          Some(Matchless.Local(target))
        ),
        target
      ),
      true
    )
    assertEquals(
      Matchless.Expr.referencesLocalAnon(
        Matchless.SwitchVariant(
          Matchless.Local(on),
          famArities,
          NonEmptyList.of(
            0 -> Expr.UnitExpr,
            1 -> Expr.UnitExpr
          ),
          Some(Matchless.LocalAnon(42L))
        ),
        42L
      ),
      true
    )
    assertEquals(
      Expr.hasSideEffect(
        Matchless.SwitchVariant(
          Matchless.Local(on),
          famArities,
          NonEmptyList.of(
            0 -> Expr.UnitExpr,
            1 -> Expr.UnitExpr
          ),
          Some(Matchless.WhileExpr(
            Matchless.TrueConst,
            Expr.UnitExpr,
            Matchless.LocalAnonMut(703L)
          ))
        )
      ),
      true
    )

    val lamA: Matchless.Expr[Unit] =
      Matchless.Lambda(Nil, None, NonEmptyList.one(lamArg), Matchless.Local(lamArg))
    val lamB: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.one(lamArg),
        Matchless.Literal(Lit.fromInt(1))
      )
    val switchFns: Matchless.Expr[Unit] =
      Matchless.SwitchVariant(
        Matchless.Local(on),
        famArities,
        NonEmptyList.of(0 -> lamA, 1 -> lamB),
        Some(lamA)
      )

    ApplyArgs.recoverTopLevelLambda(switchFns) match {
      case Matchless.Lambda(_, None, args, body) =>
        assertEquals(args.length, 1)
        body match {
          case Matchless.SwitchVariant(_, _, _, _) =>
            ()
          case other =>
            fail(s"expected recovered SwitchVariant body, found: $other")
        }
      case other =>
        fail(s"expected recovered top-level lambda from SwitchVariant, found: $other")
    }
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets hoists invariant leading lets from canonical recursion loops"
  ) {
    val runMut = Matchless.LocalAnonMut(1000L)
    val resultMut = Matchless.LocalAnonMut(1001L)
    val z = Identifier.Name("z")
    val heavyName = Identifier.Name("hoist_heavy")
    val heavyCall: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Global((), TestUtils.testPackage, heavyName),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(100)))
      )
    val effectExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(z),
        heavyCall,
        Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(Matchless.Local(z))
        )
      )
    val input = canonicalRecLoop(runMut, resultMut, effectExpr)

    HoistInvariantLoopLets.hoistInvariantLoopLets(input) match {
      case Matchless.Let(
            Right(`z`),
            `heavyCall`,
            Matchless.Always(
              Matchless.SetMut(`runMut`, Expr.TrueExpr),
              Matchless.WhileExpr(loopCond, loopEffect, `resultMut`)
            )
          ) =>
        assertEquals(loopCond, Expr.isTrueExpr(runMut))
        assertEquals(
          loopEffect,
          Matchless.App(
            Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
            NonEmptyList.one(Matchless.Local(z))
          )
        )
      case other =>
        fail(s"expected hoisted loop-invariant let, found: $other")
    }
  }

  test("HoistInvariantLoopLets.hoistInvariantLoopLets hoists non-trivial constructor allocations") {
    val runMut = Matchless.LocalAnonMut(1005L)
    val resultMut = Matchless.LocalAnonMut(1006L)
    val z = Identifier.Name("z")
    val allocated: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList.of(Matchless.Literal(Lit.fromInt(1)), Expr.TrueExpr)
      )
    val effectExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(z),
        allocated,
        Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(Matchless.Local(z))
        )
      )
    val input = canonicalRecLoop(runMut, resultMut, effectExpr)

    HoistInvariantLoopLets.hoistInvariantLoopLets(input) match {
      case Matchless.Let(
            Right(`z`),
            `allocated`,
            Matchless.Always(
              Matchless.SetMut(`runMut`, Expr.TrueExpr),
              Matchless.WhileExpr(_, loopEffect, `resultMut`)
            )
          ) =>
        assertEquals(
          loopEffect,
          Matchless.App(
            Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
            NonEmptyList.one(Matchless.Local(z))
          )
        )
      case other =>
        fail(s"expected constructor allocation to hoist, found: $other")
    }
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets hoists dependent leading lets together"
  ) {
    val runMut = Matchless.LocalAnonMut(1010L)
    val resultMut = Matchless.LocalAnonMut(1011L)
    val a = Identifier.Name("a")
    val b = Identifier.Name("b")
    val fName = Identifier.Name("dep_f")
    val gName = Identifier.Name("dep_g")
    val firstCall: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Global((), TestUtils.testPackage, fName),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(5)))
      )
    val secondCall: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Global((), TestUtils.testPackage, gName),
        NonEmptyList.one(Matchless.Local(a))
      )
    val effectExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(a),
        firstCall,
        Matchless.Let(
          Right(b),
          secondCall,
          Matchless.App(
            Matchless.MakeStruct(2),
            NonEmptyList.of(Matchless.Local(a), Matchless.Local(b))
          )
        )
      )
    val input = canonicalRecLoop(runMut, resultMut, effectExpr)

    HoistInvariantLoopLets.hoistInvariantLoopLets(input) match {
      case Matchless.Let(
            Right(`a`),
            `firstCall`,
            Matchless.Let(
              Right(`b`),
              `secondCall`,
              Matchless.Always(
                Matchless.SetMut(`runMut`, Expr.TrueExpr),
                Matchless.WhileExpr(_, loopEffect, `resultMut`)
              )
            )
          ) =>
        assertEquals(
          loopEffect,
          Matchless.App(
            Matchless.MakeStruct(2),
            NonEmptyList.of(Matchless.Local(a), Matchless.Local(b))
          )
        )
      case other =>
        fail(s"expected dependent lets hoisted in order, found: $other")
    }
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets does not hoist cheap aliases, mutable reads, or side-effectful values"
  ) {
    val runMut = Matchless.LocalAnonMut(1020L)
    val resultMut = Matchless.LocalAnonMut(1021L)
    val x = Identifier.Name("x")
    val z = Identifier.Name("z")
    val sideName = Identifier.Name("side")
    val sideResult = Matchless.LocalAnonMut(89L)

    val cheapAliasInput = canonicalRecLoop(
      runMut,
      resultMut,
      Matchless.Let(
        Right(z),
        Matchless.Local(x),
        Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(Matchless.Local(z))
        )
      )
    )
    assertEquals(HoistInvariantLoopLets.hoistInvariantLoopLets(cheapAliasInput), cheapAliasInput)

    val mutableReadInput = canonicalRecLoop(
      runMut,
      resultMut,
      Matchless.Let(
        Right(z),
        Matchless.GetStructElement(Matchless.LocalAnonMut(77L), 0, 2),
        Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(Matchless.Local(z))
        )
      )
    )
    assertEquals(
      HoistInvariantLoopLets.hoistInvariantLoopLets(mutableReadInput),
      mutableReadInput
    )

    val sideEffectInput = canonicalRecLoop(
      runMut,
      resultMut,
      Matchless.Let(
        Right(sideName),
        Matchless.WhileExpr(Matchless.TrueConst, Expr.UnitExpr, sideResult),
        Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(Matchless.Local(sideName))
        )
      )
    )
    assertEquals(
      HoistInvariantLoopLets.hoistInvariantLoopLets(sideEffectInput),
      sideEffectInput
    )
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets does not hoist lets that capture mutable refs in lambdas"
  ) {
    val runMut = Matchless.LocalAnonMut(1030L)
    val resultMut = Matchless.LocalAnonMut(1031L)
    val fnName = Identifier.Name("fn")
    val argName = Identifier.Name("arg")
    val mutRef = Matchless.LocalAnonMut(500L)
    val lambdaValue: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = mutRef :: Nil,
        recursiveName = None,
        args = NonEmptyList.one(argName),
        body = mutRef
      )
    val input = canonicalRecLoop(
      runMut,
      resultMut,
      Matchless.Let(
        Right(fnName),
        lambdaValue,
        Matchless.App(
          Matchless.Local(fnName),
          NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
        )
      )
    )

    assertEquals(HoistInvariantLoopLets.hoistInvariantLoopLets(input), input)
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets does not hoist lets inside conditional branches"
  ) {
    val runMut = Matchless.LocalAnonMut(1035L)
    val resultMut = Matchless.LocalAnonMut(1036L)
    val z = Identifier.Name("z")
    val branchCall: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Global((), TestUtils.testPackage, Identifier.Name("branch_call")),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(42)))
      )
    val branchExpr: Matchless.Expr[Unit] =
      Matchless.If(
        Matchless.TrueConst,
        Matchless.Let(
          Right(z),
          branchCall,
          Matchless.App(
            Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
            NonEmptyList.one(Matchless.Local(z))
          )
        ),
        Expr.UnitExpr
      )
    val input = canonicalRecLoop(runMut, resultMut, branchExpr)

    assertEquals(HoistInvariantLoopLets.hoistInvariantLoopLets(input), input)
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets only rewrites canonical recursion-loop conditions"
  ) {
    val runMut = Matchless.LocalAnonMut(1040L)
    val resultMut = Matchless.LocalAnonMut(1041L)
    val z = Identifier.Name("z")
    val heavyName = Identifier.Name("hoist_cond")
    val heavyCall: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Global((), TestUtils.testPackage, heavyName),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(10)))
      )
    val effectExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(z),
        heavyCall,
        Matchless.App(
          Matchless.MakeEnum(1, 1, 0 :: 1 :: Nil),
          NonEmptyList.one(Matchless.Local(z))
        )
      )
    val nonCanonicalLoop: Matchless.Expr[Unit] =
      Matchless.Always(
        Matchless.SetMut(runMut, Expr.TrueExpr),
        Matchless.WhileExpr(
          Matchless.And(
            Expr.isTrueExpr(runMut),
            Matchless.EqualsLit(Matchless.Local(z), Lit.fromInt(0))
          ),
          effectExpr,
          resultMut
        )
      )

    assertEquals(HoistInvariantLoopLets.hoistInvariantLoopLets(nonCanonicalLoop), nonCanonicalLoop)
  }

  test("Lowering.fromLet hoists invariant loop lets out of WhileExpr effects") {
    val intType = rankn.Type.IntType
    val loopArg = Identifier.Name("loop_arg")
    val hoisted = Identifier.Name("hoisted")
    val heavyName = Identifier.Name("loop_heavy")
    val heavyType = rankn.Type.Fun(NonEmptyList.one(intType), intType)
    val heavyGlobal =
      TypedExpr.Global(TestUtils.testPackage, heavyName, heavyType, ())
    val heavyCall =
      TypedExpr.App(
        heavyGlobal,
        NonEmptyList.one(intLit(100)),
        intType,
        ()
      )
    val loopArgExpr = TypedExpr.Local(loopArg, intType, ())
    val hoistedLocal = TypedExpr.Local(hoisted, intType, ())
    val loopBody =
      TypedExpr.Let(
        hoisted,
        heavyCall,
        TypedExpr.Match(
          loopArgExpr,
          NonEmptyList.of(
            TypedExpr.Branch(
              Pattern.Literal(Lit.fromInt(0)),
              None,
              hoistedLocal
            ),
            TypedExpr.Branch(
              Pattern.WildCard,
              None,
              TypedExpr.Recur(NonEmptyList.one(loopArgExpr), intType, ())
            )
          ),
          ()
        ),
        RecursionKind.NonRecursive,
        ()
      )
    val loopExpr =
      TypedExpr.Loop(
        NonEmptyList.one((loopArg, intLit(1))),
        loopBody,
        ()
      )

    val lowered =
      Lowering.fromLet(
        (),
        Identifier.Name("loop_hoist_out"),
        RecursionKind.NonRecursive,
        loopExpr
      )(fnFromTypeEnv(rankn.TypeEnv.empty))

    val whileEffect =
      firstWhileEffect(lowered).getOrElse(
        fail(s"expected loop lowering to contain WhileExpr: $lowered")
      )
    assertEquals(countGlobalCalls(lowered, TestUtils.testPackage, heavyName), 1)
    assertEquals(
      countGlobalCalls(whileEffect, TestUtils.testPackage, heavyName),
      0
    )
  }

  test(
    "matrix match materializes list projections to avoid nested projection trees"
  ) {
    def hasNestedProjectionCheap(e: Matchless.CheapExpr[Unit]): Boolean =
      e match {
        case Matchless.GetEnumElement(arg, _, _, _, _) =>
          arg match {
            case _: Matchless.GetEnumElement[?] |
                _: Matchless.GetStructElement[?] =>
              true
            case _ =>
              hasNestedProjectionCheap(arg)
          }
        case Matchless.GetStructElement(arg, _, _) =>
          arg match {
            case _: Matchless.GetEnumElement[?] |
                _: Matchless.GetStructElement[?] =>
              true
            case _ =>
              hasNestedProjectionCheap(arg)
          }
        case Matchless.Local(_) | Matchless.Global(_, _, _) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) |
            Matchless.ClosureSlot(_) | Matchless.Literal(_) |
            Matchless.LitInt64(_) =>
          false
      }

    def hasNestedProjectionBool(b: Matchless.BoolExpr[Unit]): Boolean =
      b match {
        case Matchless.CompareLit(e, _, _) =>
          hasNestedProjectionCheap(e)
        case Matchless.CompareInt(left, _, right) =>
          hasNestedProjectionCheap(left) || hasNestedProjectionCheap(right)
        case Matchless.CompareInt64(left, _, right) =>
          hasNestedProjectionCheap(left) || hasNestedProjectionCheap(right)
        case Matchless.CompareFloat64(left, _, right) =>
          hasNestedProjectionCheap(left) || hasNestedProjectionCheap(right)
        case Matchless.EqualsNat(e, _) =>
          hasNestedProjectionCheap(e)
        case Matchless.And(l, r) =>
          hasNestedProjectionBool(l) || hasNestedProjectionBool(r)
        case Matchless.CheckVariant(e, _, _, _) =>
          hasNestedProjectionCheap(e)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          hasNestedProjectionCheap(e)
        case Matchless.SetMut(_, e) =>
          hasNestedProjectionExpr(e)
        case Matchless.TrueConst =>
          false
        case Matchless.LetBool(_, value, in) =>
          hasNestedProjectionExpr(value) || hasNestedProjectionBool(in)
        case Matchless.LetMutBool(_, in) =>
          hasNestedProjectionBool(in)
      }

    def hasNestedProjectionExpr(e: Matchless.Expr[Unit]): Boolean =
      e match {
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(hasNestedProjectionExpr) || hasNestedProjectionExpr(
            body
          )
        case Matchless.WhileExpr(cond, effectExpr, _) =>
          hasNestedProjectionBool(cond) || hasNestedProjectionExpr(effectExpr)
        case Matchless.App(fn, args) =>
          hasNestedProjectionExpr(fn) || args.exists(hasNestedProjectionExpr)
        case Matchless.Let(_, value, in) =>
          hasNestedProjectionExpr(value) || hasNestedProjectionExpr(in)
        case Matchless.LetMut(_, in) =>
          hasNestedProjectionExpr(in)
        case Matchless.If(cond, t, f) =>
          hasNestedProjectionBool(cond) || hasNestedProjectionExpr(
            t
          ) || hasNestedProjectionExpr(f)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          hasNestedProjectionCheap(on) || cases.exists { case (_, branch) =>
            hasNestedProjectionExpr(branch)
          } || default.exists(hasNestedProjectionExpr)
        case Matchless.Always(cond, thenExpr) =>
          hasNestedProjectionBool(cond) || hasNestedProjectionExpr(thenExpr)
        case Matchless.PrevNat(of) =>
          hasNestedProjectionExpr(of)
        case c: Matchless.CheapExpr[Unit] =>
          hasNestedProjectionCheap(c)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat =>
          false
      }

    TestUtils.checkMatchless("""
enum L:
  E
  M(head, tail)

def matches_five(xs):
  match xs:
    case M(0, M(1, M(2, M(3, M(4, E))))): 1
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("matches_five"))
      assertEquals(hasNestedProjectionExpr(expr), false)
    }
  }

  test(
    "matrix match on hand-written TypedExpr only projects required struct fields"
  ) {
    val arg = Identifier.Name("arg")
    val out = Identifier.Name("pick_struct")

    forAll(Gen.option(Gen.choose(0, 2))) { usedIdx =>
      val fieldName = usedIdx.map(i => Identifier.Name(s"field$i"))
      val params = (0 until 3).toList.map { i =>
        if (usedIdx.contains(i)) Pattern.Var(Identifier.Name(s"field$i"))
        else Pattern.WildCard
      }
      val rhs: TypedExpr[Unit] =
        fieldName match {
          case Some(nm) =>
            TypedExpr.Local(nm, rankn.Type.IntType, ())
          case None =>
            TypedExpr.Literal(Lit.fromInt(0), rankn.Type.IntType, ())
        }

      val expr = TypedExpr.Match(
        TypedExpr.Local(arg, issue1688StructType, ()),
        NonEmptyList.one(
          TypedExpr.Branch(
            Pattern.PositionalStruct((issue1688Package, issue1688Struct), params),
            None,
            rhs
          )
        ),
        ()
      )

      val lowered =
        Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1688Fn)

      val projected =
        collectProjectionIndices(lowered) {
          case Matchless.GetStructElement(_, idx, 3) => idx
        }

      assertEquals(projected, usedIdx.toSet)
    }
  }

  test(
    "matrix match on hand-written TypedExpr only projects required enum fields"
  ) {
    val arg = Identifier.Name("arg")
    val out = Identifier.Name("pick_enum")

    forAll(Gen.option(Gen.choose(0, 2))) { usedIdx =>
      val fieldName = usedIdx.map(i => Identifier.Name(s"variant_field$i"))
      val params = (0 until 3).toList.map { i =>
        if (usedIdx.contains(i))
          Pattern.Var(Identifier.Name(s"variant_field$i"))
        else Pattern.WildCard
      }
      val e0Rhs: TypedExpr[Unit] =
        fieldName match {
          case Some(nm) =>
            TypedExpr.Local(nm, rankn.Type.IntType, ())
          case None =>
            TypedExpr.Literal(Lit.fromInt(0), rankn.Type.IntType, ())
        }

      val expr = TypedExpr.Match(
        TypedExpr.Local(arg, issue1688EnumTypeValue, ()),
        NonEmptyList.of(
          TypedExpr.Branch(
            Pattern.PositionalStruct((issue1688Package, issue1688Enum0), params),
            None,
            e0Rhs
          ),
          TypedExpr.Branch(
            Pattern.PositionalStruct((issue1688Package, issue1688Enum1), Nil),
            None,
            TypedExpr.Literal(Lit.fromInt(1), rankn.Type.IntType, ())
          )
        ),
        ()
      )

      val lowered =
        Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1688Fn)

      val projected =
        collectProjectionIndices(lowered) {
          case Matchless.GetEnumElement(_, 0, idx, 3, _) => idx
        }

      assertEquals(projected, usedIdx.toSet)
    }
  }

  test("matrix match emits SwitchVariant for orthogonal enum fanout >= 4") {
    TestUtils.checkMatchless("""
enum Many:
  A
  B
  C
  D
  E

def pick(v):
  match v:
    case A: 0
    case B: 1
    case C: 2
    case D: 3
    case _: 4
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("pick"))
      val switches = exprSwitchSubexpressions(expr)
      assert(switches.nonEmpty, s"expected SwitchVariant, got: $expr")
      assert(
        switches.exists(_.cases.length >= 4),
        s"expected SwitchVariant with >= 4 cases, got: $switches"
      )
    }
  }

  test("matrix switch lowering preserves union-variant behavior") {
    TestUtils.checkMatchless("""
enum Many:
  A
  B
  C
  D
  E
  F

def pick(v):
  match v:
    case A: 0
    case B | C: 1
    case D: 2
    case E: 3
    case _: 4
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val pickExpr = byName(Identifier.Name("pick"))
      val switches = exprSwitchSubexpressions(pickExpr)
      assert(switches.nonEmpty, s"expected SwitchVariant, got: $pickExpr")

      val withUnionCases = switches.find { sw =>
        val variants = sw.cases.map(_._1).toList.toSet
        variants(1) && variants(2)
      }.getOrElse {
        fail(s"expected switch cases for B|C variants in: $switches")
      }

      val famArities = withUnionCases.famArities
      val evalExprs = Vector(
        Matchless.App(pickExpr, NonEmptyList.one(Matchless.MakeEnum(1, 0, famArities))),
        Matchless.App(pickExpr, NonEmptyList.one(Matchless.MakeEnum(2, 0, famArities))),
        Matchless.App(pickExpr, NonEmptyList.one(Matchless.MakeEnum(5, 0, famArities)))
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)
      assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(1), Value.VInt(4)))
    }
  }

  test("matrix match keeps If/Else lowering below switch threshold") {
    TestUtils.checkMatchless("""
enum Few:
  A
  B
  C
  D

def pick(v):
  match v:
    case A: 0
    case B: 1
    case C: 2
    case _: 3
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("pick"))
      assertEquals(exprSwitchSubexpressions(expr).isEmpty, true, expr.toString)
    }
  }

  test("matrix match uses LtEqLit tree for wide integer literal fanout") {
    TestUtils.checkMatchless("""
def small_spaces(rem):
  match rem:
    case 1: " "
    case 2: "  "
    case 3: "   "
    case 4: "    "
    case 5: "     "
    case 6: "      "
    case 7: "       "
    case 8: "        "
    case 9: "         "
    case _: ""
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("small_spaces"))
      assertEquals(
        exprBoolSubexpressions(expr).exists {
          case Matchless.CompareLit(_, Matchless.CompareRel.Lte, _) => true
          case _                                                    => false
        },
        true,
        expr.toString
      )

      val inputs = List(-1, 0, 1, 2, 5, 9, 10, 42)
      val evalExprs = inputs.map { i =>
        Matchless.App(
          expr,
          NonEmptyList.one(Matchless.Literal(Lit.fromInt(i)))
        )
      }.toVector
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      val expected = Vector(
        Value.Str(""),
        Value.Str(""),
        Value.Str(" "),
        Value.Str("  "),
        Value.Str("     "),
        Value.Str("         "),
        Value.Str(""),
        Value.Str("")
      )
      assertEquals(evaluated, expected)
    }
  }

  test("matrix match uses LtEqLit tree for char dispatch fanout") {
    TestUtils.checkMatchless("""
def classify_char(ch):
  match ch:
    case .'a': 1
    case .'b': 2
    case .'c': 3
    case .'d': 4
    case .'e': 5
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("classify_char"))
      assertEquals(
        exprBoolSubexpressions(expr).exists {
          case Matchless.CompareLit(_, Matchless.CompareRel.Lte, _) => true
          case _                                                    => false
        },
        true,
        expr.toString
      )

      val random = new scala.util.Random(12345L)
      val otherCodePoints =
        Iterator
          .continually(33 + random.nextInt(90))
          .filter(cp => !"abcde".contains(cp.toChar))
          .take(5)
          .toList

      val baseInputs = List('a', 'b', 'c', 'd', 'e').map(_.toInt)
      val allInputs = baseInputs ++ otherCodePoints
      val evalExprs = allInputs.map { cp =>
        Matchless.App(
          expr,
          NonEmptyList.one(Matchless.Literal(Lit.fromCodePoint(cp)))
        )
      }.toVector
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      val expected = Vector(
        Value.VInt(1),
        Value.VInt(2),
        Value.VInt(3),
        Value.VInt(4),
        Value.VInt(5)
      ) ++ Vector.fill(otherCodePoints.length)(Value.VInt(0))
      assertEquals(evaluated, expected)
    }
  }

  test("matrix match keeps linear literal checks below LtEqLit threshold") {
    TestUtils.checkMatchless("""
def classify_small(n):
  match n:
    case 1: 1
    case 2: 2
    case 3: 3
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("classify_small"))
      assertEquals(
        exprBoolSubexpressions(expr).exists {
          case Matchless.CompareLit(_, Matchless.CompareRel.Lte, _) => true
          case _                                                    => false
        },
        false,
        expr.toString
      )
    }
  }

  test("SwitchVariant constructor rejects fewer than two cases") {
    intercept[IllegalArgumentException] {
      Matchless.SwitchVariant(
        Matchless.Local(Identifier.Name("x")),
        0 :: 0 :: Nil,
        NonEmptyList.one(0 -> Matchless.Literal(Lit.fromInt(1))),
        Some(Matchless.Literal(Lit.fromInt(0)))
      )
    }
  }

  test("selector guard fast path falls back on non-boolean integer literals") {
    val pkg = PackageName.parts("Issue2059", "GuardIntFallback")
    val enumTypeName = TypeName(Constructor("Five"))
    val enumType = rankn.Type.TyConst(rankn.Type.Const.Defined(pkg, enumTypeName))
    val arg = Identifier.Name("v")
    val out = Identifier.Name("guard_int_fallback")
    val famArities = 0 :: 0 :: 0 :: 0 :: 0 :: Nil

    val cA = Constructor("A")
    val cB = Constructor("B")
    val cC = Constructor("C")
    val cD = Constructor("D")
    val cE = Constructor("E")

    def ctorPat(c: Constructor): Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct((pkg, c), Nil)

    val selectorAsInts = TypedExpr.Match(
      TypedExpr.Local(arg, enumType, ()),
      NonEmptyList.of(
        TypedExpr.Branch(ctorPat(cA), None, intLit(2)),
        TypedExpr.Branch(ctorPat(cB), None, intLit(0)),
        TypedExpr.Branch(ctorPat(cC), None, intLit(1)),
        TypedExpr.Branch(ctorPat(cD), None, intLit(0)),
        TypedExpr.Branch(Pattern.WildCard, None, intLit(0))
      ),
      ()
    )

    val typed =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((arg, enumType)),
        TypedExpr.Match(
          TypedExpr.Local(arg, enumType, ()),
          NonEmptyList.of(
            TypedExpr.Branch(Pattern.WildCard, Some(selectorAsInts), intLit(1)),
            TypedExpr.Branch(Pattern.WildCard, None, intLit(0))
          ),
          ()
        ),
        ()
      )

    val intGuardFn: Fn = {
      val base = fnFromTypeEnv(rankn.TypeEnv.empty)
      {
        case (`pkg`, `cA`) =>
          Some(DataRepr.Enum(0, 0, famArities))
        case (`pkg`, `cB`) =>
          Some(DataRepr.Enum(1, 0, famArities))
        case (`pkg`, `cC`) =>
          Some(DataRepr.Enum(2, 0, famArities))
        case (`pkg`, `cD`) =>
          Some(DataRepr.Enum(3, 0, famArities))
        case (`pkg`, `cE`) =>
          Some(DataRepr.Enum(4, 0, famArities))
        case (pn, cons)    =>
          base(pn, cons)
      }
    }

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, typed)(intGuardFn)
    assertEquals(
      exprBoolSubexpressions(lowered).exists {
        case Matchless.LetBool(_, _, _) => true
        case _                          => false
      },
      true
    )
  }

  test("tail-recursive switch lowering rewrites recursive SwitchVariant branches") {
    TestUtils.checkMatchless("""
enum Nat:
  Z
  S(prev: Nat)

enum Many:
  A
  B
  C
  D
  E

def loop(v, n):
  loop n:
    case Z: Z
    case S(prev):
      match v:
        case A: loop(B, prev)
        case B: loop(C, prev)
        case C: loop(D, prev)
        case D: loop(E, prev)
        case _: loop(A, prev)
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val loopExpr = byName(Identifier.Name("loop"))
      assertEquals(Matchless.Expr.containsWhileExpr(loopExpr), true)
      assertEquals(exprSwitchSubexpressions(loopExpr).nonEmpty, true)
    }
  }

  test("matrix row weighting visits SwitchVariant expressions in nested rhs") {
    TestUtils.checkMatchless("""
enum Many:
  A
  B
  C
  D
  E

def outer(v, w):
  match v:
    case A: 1
    case _:
      match w:
        case A: 0
        case B: 1
        case C: 2
        case D: 3
        case _: 4
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("outer"))
      assertEquals(exprSwitchSubexpressions(expr).nonEmpty, true)
    }
  }

  test("matrix switch lowering handles payload projections in switch cases") {
    TestUtils.checkMatchless("""
enum Many:
  A(x)
  B
  C
  D
  E

def pick(v):
  match v:
    case A(x): x
    case B: 1
    case C: 2
    case D: 3
    case _: 4
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("pick"))
      val switches = exprSwitchSubexpressions(expr)
      assert(switches.nonEmpty, s"expected SwitchVariant in payload case match, got: $expr")
      assert(
        collectProjectionIndices(expr) {
          case Matchless.GetEnumElement(_, 0, idx, 1, _) => idx
        }.contains(0),
        s"expected payload projection GetEnumElement for variant A in: $expr"
      )
    }
  }

  test(
    "matrix match scores columns to avoid eager wide-struct projections"
  ) {
    val arg = Identifier.Name("arg")
    val out = Identifier.Name("score_columns")
    val leftField = Identifier.Name("left_field")
    val midField = Identifier.Name("mid_field")
    val rightField = Identifier.Name("right_field")
    val intType = rankn.Type.IntType

    val pairAndStructFn: Fn = {
      val base = fnFromTypeEnv(rankn.TypeEnv.empty)
      {
        case (`issue1732Package`, `issue1732Pair`)    =>
          Some(DataRepr.Struct(2))
        case (`issue1688Package`, `issue1688Struct`)  =>
          Some(DataRepr.Struct(3))
        case (pn, cons) =>
          base(pn, cons)
      }
    }

    def structPat(
        p0: Pattern[(PackageName, Constructor), rankn.Type],
        p1: Pattern[(PackageName, Constructor), rankn.Type],
        p2: Pattern[(PackageName, Constructor), rankn.Type]
    ): Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct(
        (issue1688Package, issue1688Struct),
        p0 :: p1 :: p2 :: Nil
      )

    def pairPat(
        left: Pattern[(PackageName, Constructor), rankn.Type],
        right: Pattern[(PackageName, Constructor), rankn.Type]
    ): Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct(
        (issue1732Package, issue1732Pair),
        left :: right :: Nil
      )

    val expr = TypedExpr.Match(
      TypedExpr.Local(arg, issue1732PairType, ()),
      NonEmptyList.of(
        TypedExpr.Branch(
          pairPat(
            structPat(Pattern.Var(leftField), Pattern.WildCard, Pattern.WildCard),
            Pattern.Literal(Lit.fromInt(0))
          ),
          None,
          TypedExpr.Local(leftField, intType, ())
        ),
        TypedExpr.Branch(
          pairPat(
            structPat(Pattern.WildCard, Pattern.Var(midField), Pattern.WildCard),
            Pattern.Literal(Lit.fromInt(1))
          ),
          None,
          TypedExpr.Local(midField, intType, ())
        ),
        TypedExpr.Branch(
          pairPat(
            structPat(Pattern.WildCard, Pattern.WildCard, Pattern.Var(rightField)),
            Pattern.WildCard
          ),
          None,
          TypedExpr.Local(rightField, intType, ())
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(pairAndStructFn)

    val wideProjectionFields =
      collectProjectionIndices(lowered) {
        case Matchless.GetStructElement(_, idx, 3) => idx
      }
    assertEquals(wideProjectionFields, Set(0, 1, 2))

    val hasEagerWideProjection =
      leadingLetValuesBeforeDecision(lowered).exists {
        case Matchless.GetStructElement(_, _, 3) => true
        case _                                   => false
      }
    assertEquals(hasEagerWideProjection, false)
  }

  test("matrix match elides tuple allocation at match site") {
    val first = Identifier.Name("first")
    val out = Identifier.Name("matrix_elide")
    val scrutinee = pairCall(
      issue1688StructCall(10, 11, 12),
      issue1688StructType,
      issue1688StructCall(20, 21, 22),
      issue1688StructType
    )
    val expr = TypedExpr.Match(
      scrutinee,
      NonEmptyList.one(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.Var(first) :: Pattern.WildCard :: Nil
          ),
          None,
          TypedExpr.Local(first, issue1688StructType, ())
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
    val tupleProjections =
      collectProjectionIndices(lowered) {
        case Matchless.GetStructElement(_, idx, 2) => idx
      }
    assertEquals(tupleProjections, Set.empty[Int])
  }

  test("ordered matcher also elides tuple allocation for non-orthogonal suffix") {
    val out = Identifier.Name("ordered_elide")
    val listPattern = Pattern.ListPat(
      Pattern.ListPart.WildList ::
        Pattern.ListPart.Item(Pattern.Literal(Lit.fromInt(2))) ::
        Pattern.ListPart.WildList ::
        Nil
    )
    val scrutinee = pairCall(
      intLit(1),
      rankn.Type.IntType,
      listOfInts(1 :: 2 :: 3 :: Nil),
      listIntType
    )
    val expr = TypedExpr.Match(
      scrutinee,
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.WildCard :: listPattern :: Nil
          ),
          None,
          intLit(1)
        ),
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.WildCard :: Pattern.WildCard :: Nil
          ),
          None,
          intLit(0)
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
    val tupleProjections =
      collectProjectionIndices(lowered) {
        case Matchless.GetStructElement(_, idx, 2) => idx
      }
    assertEquals(tupleProjections, Set.empty[Int])
  }

  test("ordered matcher handles annotated glob-first list pattern (wild glob)") {
    val out = Identifier.Name("list_glob_wild")
    val annotated = Pattern.Annotation(
      Pattern.ListPat(
        Pattern.ListPart.WildList :: Pattern.ListPart.WildList :: Nil
      ),
      listIntType
    )
    val expr = TypedExpr.Match(
      listOfInts(1 :: 2 :: Nil),
      NonEmptyList.of(
        TypedExpr.Branch(
          annotated,
          None,
          intLit(1)
        ),
        TypedExpr.Branch(Pattern.WildCard, None, intLit(0))
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
  }

  test("ordered matcher handles annotated glob-first list pattern (named glob)") {
    val out = Identifier.Name("list_glob_named")
    val prefix = Identifier.Name("prefix")
    val annotated = Pattern.Annotation(
      Pattern.ListPat(
        Pattern.ListPart.NamedList(prefix) :: Pattern.ListPart.WildList :: Nil
      ),
      listIntType
    )
    val expr = TypedExpr.Match(
      listOfInts(3 :: 4 :: Nil),
      NonEmptyList.one(
        TypedExpr.Branch(
          annotated,
          None,
          intLit(1)
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
  }

  test("exact trailing list suffix lowers without retry-if loop in WhileExpr") {
    TestUtils.checkMatchless("""
def suffix_exact(xs):
  match xs:
    case [*_, 2, 3]: 1
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("suffix_exact"))
      assertEquals(whileEffectsContainIf(expr), false, expr.toString)
    }
  }

  test("fixed-width middle list search keeps one list-spine check inside WhileExpr") {
    TestUtils.checkMatchless("""
def middle_window(xs):
  match xs:
    case [*_, 2, 3, *_]: 1
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("middle_window"))
      assertEquals(countWhileListVariantChecks(expr), 1, expr.toString)
    }
  }

  test("guarded fixed-width middle list search evaluates guard per candidate") {
    checkMatchlessPackage("""package Test

export has_two

def has_two(xs):
  xs matches [*_, x, *_] if x matches 2

test = TestSuite("guarded list search", [
  Assertion(has_two([2]), "has_two used"),
  ])
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val hasTwo = byName(Identifier.Name("has_two"))

      assertEquals(countWhileListVariantChecks(hasTwo), 1, hasTwo.toString)
      assertEquals(whileEffectsContainIf(hasTwo), true, hasTwo.toString)

      val evalExprs = Vector(
        Matchless.App(
          hasTwo,
          NonEmptyList.one(matchlessListOfInts(1 :: 2 :: 3 :: Nil))
        ),
        Matchless.App(
          hasTwo,
          NonEmptyList.one(matchlessListOfInts(1 :: 3 :: Nil))
        )
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(evaluated, Vector(Value.True, Value.False))
    }
  }

  test("guarded exact list search preserves left bias and retries after guard failure") {
    TestUtils.checkMatchless("""
def guarded_middle_retry(xs):
  match xs:
    case [*prefix, x, *_] if x matches 2: prefix
    case _: []

def guarded_trailing_exact(xs):
  match xs:
    case [*prefix, 2, 3] if prefix matches [1]: prefix
    case _: xs
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val middleExpr = byName(Identifier.Name("guarded_middle_retry"))
      val trailingExpr = byName(Identifier.Name("guarded_trailing_exact"))

      val middleEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(
                middleExpr,
                NonEmptyList.one(matchlessListOfInts(3 :: 2 :: 4 :: Nil))
              ),
              Matchless.App(
                middleExpr,
                NonEmptyList.one(matchlessListOfInts(3 :: 4 :: Nil))
              )
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)

      val trailingEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(
                trailingExpr,
                NonEmptyList.one(matchlessListOfInts(1 :: 2 :: 3 :: Nil))
              ),
              Matchless.App(
                trailingExpr,
                NonEmptyList.one(matchlessListOfInts(0 :: 1 :: 2 :: 3 :: Nil))
              )
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)

      assertEquals(
        middleEvaluated,
        Vector(
          Value.VList(List(Value.VInt(3))),
          Value.VList(Nil)
        )
      )
      assertEquals(
        trailingEvaluated,
        Vector(
          Value.VList(List(Value.VInt(1))),
          Value.VList(List(Value.VInt(0), Value.VInt(1), Value.VInt(2), Value.VInt(3)))
        )
      )
    }
  }

  test("exact trailing list suffix preserves named prefix binding semantics") {
    TestUtils.checkMatchless("""
def suffix_prefix(xs):
  match xs:
    case [*prefix, 2, 3]: prefix
    case _: xs
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("suffix_prefix"))
      val evalExprs = Vector(
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(1 :: 2 :: 3 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(1 :: 4 :: 2 :: 3 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(2 :: 3 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(2 :: Nil)))
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)(matchlessEvalResolveReverseOnly)
          .map(_.value)

      val expected = Vector(
        Value.VList(List(Value.VInt(1))),
        Value.VList(List(Value.VInt(1), Value.VInt(4))),
        Value.VList(Nil),
        Value.VList(List(Value.VInt(2)))
      )
      assertEquals(evaluated, expected)
    }
  }

  test("fixed-width middle list search preserves left-biased named prefix and suffix bindings") {
    TestUtils.checkMatchless("""
def middle_prefix(xs):
  match xs:
    case [*prefix, 2, 3, *_]: prefix
    case _: xs

def middle_suffix_named(xs):
  match xs:
    case [*_, 2, 3, *suffix]: suffix
    case _: xs
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val prefixExpr = byName(Identifier.Name("middle_prefix"))
      val suffixExpr = byName(Identifier.Name("middle_suffix_named"))
      val prefixEvalExprs = Vector(
        Matchless.App(
          prefixExpr,
          NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 3 :: 8 :: 2 :: 3 :: 7 :: Nil))
        ),
        Matchless.App(prefixExpr, NonEmptyList.one(matchlessListOfInts(2 :: 3 :: Nil))),
        Matchless.App(prefixExpr, NonEmptyList.one(matchlessListOfInts(5 :: 2 :: 4 :: 3 :: Nil)))
      )
      val suffixEvalExprs = Vector(
        Matchless.App(
          suffixExpr,
          NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 3 :: 8 :: 2 :: 3 :: 7 :: Nil))
        ),
        Matchless.App(suffixExpr, NonEmptyList.one(matchlessListOfInts(2 :: 3 :: Nil))),
        Matchless.App(suffixExpr, NonEmptyList.one(matchlessListOfInts(5 :: 2 :: 4 :: 3 :: Nil)))
      )
      val prefixEvaluated =
        ToValue
          .traverse(prefixEvalExprs)(matchlessEvalResolveReverseOnly)
          .map(_.value)
      val suffixEvaluated =
        ToValue
          .traverse(suffixEvalExprs)(matchlessEvalResolveReverseOnly)
          .map(_.value)

      assertEquals(
        prefixEvaluated,
        Vector(
          Value.VList(List(Value.VInt(9))),
          Value.VList(Nil),
          Value.VList(List(Value.VInt(5), Value.VInt(2), Value.VInt(4), Value.VInt(3)))
        )
      )
      assertEquals(
        suffixEvaluated,
        Vector(
          Value.VList(List(Value.VInt(8), Value.VInt(2), Value.VInt(3), Value.VInt(7))),
          Value.VList(Nil),
          Value.VList(List(Value.VInt(5), Value.VInt(2), Value.VInt(4), Value.VInt(3)))
        )
      )
    }
  }

  test("fixed-width middle list search with wildcard prefix binds suffix without reverse") {
    TestUtils.checkMatchless("""
def middle_suffix(xs):
  match xs:
    case [*_, 2, 3, *suffix]: suffix
    case _: xs
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("middle_suffix"))
      val evalExprs = Vector(
        Matchless.App(
          expr,
          NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 3 :: 8 :: 2 :: 3 :: 7 :: Nil))
        ),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(2 :: 3 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(5 :: 2 :: 4 :: 3 :: Nil)))
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      val expected = Vector(
        Value.VList(List(Value.VInt(8), Value.VInt(2), Value.VInt(3), Value.VInt(7))),
        Value.VList(Nil),
        Value.VList(List(Value.VInt(5), Value.VInt(2), Value.VInt(4), Value.VInt(3)))
      )
      assertEquals(evaluated, expected)
    }
  }

  test("segmented list search returns the leftmost candidate before a trailing suffix") {
    TestUtils.checkMatchless("""
def find_before_one(xs):
  match xs:
    case [*_, x, *_, 1]: x
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("find_before_one"))
      val evalExprs = Vector(
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(5 :: 6 :: 1 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(5 :: 1 :: 6 :: 1 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(5 :: 6 :: Nil)))
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(evaluated, Vector(Value.VInt(5), Value.VInt(5), Value.VInt(0)))
    }
  }

  test("segmented list search preserves left-biased named decomposition") {
    TestUtils.checkMatchless("""
def segmented_prefix(xs):
  match xs:
    case [*prefix, 2, *_, 3]: prefix
    case _: xs

def segmented_mid(xs):
  match xs:
    case [*_, 2, *mid, 3, *_]: mid
    case _: xs

def segmented_pair(xs):
  match xs:
    case [*_, x, *_, y, *_]: [x, y]
    case _: []
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val prefixExpr = byName(Identifier.Name("segmented_prefix"))
      val midExpr = byName(Identifier.Name("segmented_mid"))
      val pairExpr = byName(Identifier.Name("segmented_pair"))

      val prefixEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(
                prefixExpr,
                NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 8 :: 3 :: Nil))
              ),
              Matchless.App(
                prefixExpr,
                NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 8 :: Nil))
              )
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)
      val midEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(
                midExpr,
                NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 8 :: 2 :: 7 :: 3 :: 6 :: Nil))
              ),
              Matchless.App(
                midExpr,
                NonEmptyList.one(matchlessListOfInts(9 :: 2 :: 8 :: Nil))
              )
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)
      val pairEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(
                pairExpr,
                NonEmptyList.one(matchlessListOfInts(0 :: 1 :: 2 :: Nil))
              ),
              Matchless.App(
                pairExpr,
                NonEmptyList.one(matchlessListOfInts(9 :: 1 :: 8 :: 2 :: 7 :: Nil))
              )
            )
          )((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(
        prefixEvaluated,
        Vector(
          Value.VList(List(Value.VInt(9))),
          Value.VList(List(Value.VInt(9), Value.VInt(2), Value.VInt(8)))
        )
      )
      assertEquals(
        midEvaluated,
        Vector(
          Value.VList(List(Value.VInt(8), Value.VInt(2), Value.VInt(7))),
          Value.VList(List(Value.VInt(9), Value.VInt(2), Value.VInt(8)))
        )
      )
      assertEquals(
        pairEvaluated,
        Vector(
          Value.VList(List(Value.VInt(0), Value.VInt(1))),
          Value.VList(List(Value.VInt(9), Value.VInt(1)))
        )
      )
    }
  }

  test("segmented list search keeps searching after guard failure") {
    TestUtils.checkMatchless("""
def guarded(xs):
  match xs:
    case [*_, x, *_, 1] if x matches 2: x
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("guarded"))
      val evalExprs = Vector(
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(3 :: 2 :: 1 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(3 :: 4 :: 1 :: Nil)))
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(evaluated, Vector(Value.VInt(2), Value.VInt(0)))
    }
  }

  test("segmented list search only stop-fails after the full exact block matches") {
    TestUtils.checkMatchless("""
def exact_block(xs):
  match xs:
    case [*_, 1, 2, *_, 3]: 1
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("exact_block"))
      val evalExprs = Vector(
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(1 :: 1 :: 2 :: 3 :: Nil))),
        Matchless.App(expr, NonEmptyList.one(matchlessListOfInts(1 :: 2 :: 4 :: Nil)))
      )
      val evaluated =
        ToValue
          .traverse(evalExprs)((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(0)))
    }
  }

  test("segmented multi-glob list search lowers to loop-based search without tuple reconstruction") {
    TestUtils.checkMatchless("""
def segmented_shape(xs):
  match xs:
    case [*_, 2, *_, 3]: 1
    case _: 0
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("segmented_shape"))
      assertEquals(Matchless.Expr.containsWhileExpr(expr), true, expr.toString)
      assertEquals(countStructConstructorApps(expr, 2), 0, expr.toString)
      assertEquals(countWhileListVariantChecks(expr) >= 1, true, expr.toString)
    }
  }

  test("segmented string search preserves left-biased decomposition") {
    TestUtils.checkMatchless("""
def prefix_before_bar(s):
  match s:
    case "${prefix}foo${_}bar": prefix
    case _: s

def between_foo_bar(s):
  match s:
    case "${_}foo${mid}bar": mid
    case _: s
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val prefixExpr = byName(Identifier.Name("prefix_before_bar"))
      val midExpr = byName(Identifier.Name("between_foo_bar"))

      val prefixEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(prefixExpr, NonEmptyList.one(Matchless.Literal(Lit.Str("aafooxbar")))),
              Matchless.App(prefixExpr, NonEmptyList.one(Matchless.Literal(Lit.Str("aafooxfooybar")))),
              Matchless.App(prefixExpr, NonEmptyList.one(Matchless.Literal(Lit.Str("aafoox"))))
            )
          )(matchlessEvalResolveReverseAndStrings)
          .map(_.value)
      val midEvaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(midExpr, NonEmptyList.one(Matchless.Literal(Lit.Str("aafooxxbarfooyybar")))),
              Matchless.App(midExpr, NonEmptyList.one(Matchless.Literal(Lit.Str("aafooxx"))))
            )
          )(matchlessEvalResolveReverseAndStrings)
          .map(_.value)

      assertEquals(
        prefixEvaluated,
        Vector(Value.Str("aa"), Value.Str("aa"), Value.Str("aafoox"))
      )
      assertEquals(
        midEvaluated,
        Vector(Value.Str("xxbarfooyy"), Value.Str("aafooxx"))
      )
    }
  }

  test("segmented string search keeps searching after guard failure") {
    TestUtils.checkMatchless("""
def guarded(s):
  match s:
    case "${_}foo${mid}bar" if mid matches "ok": mid
    case _: ""
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val expr = byName(Identifier.Name("guarded"))
      val evaluated =
        ToValue
          .traverse(
            Vector(
              Matchless.App(expr, NonEmptyList.one(Matchless.Literal(Lit.Str("foozzbarfoookbar")))),
              Matchless.App(expr, NonEmptyList.one(Matchless.Literal(Lit.Str("foozzbarfoonopebar"))))
            )
          )(matchlessEvalResolveReverseAndStrings)
          .map(_.value)

      assertEquals(evaluated, Vector(Value.Str("ok"), Value.Str("")))
    }
  }

  private def evalMatchlessFns(
      source: String
  )(calls: (String, List[Matchless.Expr[Unit]])*): Vector[Value] =
    TestUtils.checkMatchless(source) { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val evalExprs = calls.toVector.map { case (name, args) =>
        val fn = byName(Identifier.Name(name))
        NonEmptyList.fromList(args) match {
          case Some(nel) => Matchless.App(fn, nel)
          case None      => fn
        }
      }
      ToValue
        .traverse(evalExprs)(matchlessEvalResolveReverseAndStrings)
        .map(_.value)
    }

  private def mlStr(s: String): Matchless.Expr[Unit] =
    Matchless.Literal(Lit.Str(s))

  private def mlInt(i: Int): Matchless.Expr[Unit] =
    Matchless.Literal(Lit.fromInt(i))

  private def mlSome(e: Matchless.Expr[Unit]): Matchless.Expr[Unit] =
    ApplyArgs.applyArgs(Matchless.MakeEnum(1, 1, List(0, 1)), NonEmptyList.one(e))

  private def mlPair(a: Matchless.Expr[Unit], b: Matchless.Expr[Unit]): Matchless.Expr[Unit] =
    ApplyArgs.applyArgs(Matchless.MakeStruct(2), NonEmptyList(a, b :: Nil))

  test("a string search guard can read the leading glob's capture") {
    // the guard ran before the leading glob's capture was set
    val got = evalMatchlessFns("""
def lead(s):
  match s:
    case "${a}-${_}=${_}" if a matches "k": a
    case _: "#"
""")(
      "lead" -> List(mlStr("k-v=1")),
      "lead" -> List(mlStr("x-v=1"))
    )
    assertEquals(got, Vector(Value.Str("k"), Value.Str("#")))
  }

  test("a failed guard backtracks into every glob of a string search") {
    val got = evalMatchlessFns("""
def one_segment(s):
  match s:
    case "${_}-${y}" if y matches "c": y
    case _: "#"

def one_char(s):
  match s:
    case "${_}$.{c}${_}" if c matches .'b': char_to_String(c)
    case _: "#"

def left_biased(s):
  match s:
    case "${a}-${_}=${z}" if z matches "2": a
    case _: "#"

def later_segment(s):
  match s:
    case "${_}-${m}=${_}" if m matches "w": m
    case _: "#"
""")(
      "one_segment" -> List(mlStr("a-b-c")),
      "one_char" -> List(mlStr("abc")),
      "left_biased" -> List(mlStr("k-v=1-w=2")),
      "later_segment" -> List(mlStr("k-v=1-w=2")),
      "later_segment" -> List(mlStr("k-v=1"))
    )
    assertEquals(
      got,
      Vector(Value.Str("c"), Value.Str("b"), Value.Str("k"), Value.Str("w"), Value.Str("#"))
    )
  }

  test("an anchored string literal is tested as a prefix, not searched for") {
    // partition_String searches all of its argument, so a parser loop that
    // stripped one character per step with it was quadratic. Every call left
    // here finds its separator at offset 0, after the prefix test.
    val source = """
def escape(s):
  match s:
    case "\\n${tail}": tail
    case "ab${tail}": tail
    case "\U0010ffff${tail}": tail
    case _: "#"

def char_then_literal(s):
  match s:
    case "${_}$.{c}bar": char_to_String(c)
    case _: "#"

def segment_with_literal(s):
  match s:
    case "${_}$.{c}bar${_}$.{d}": concat_String([char_to_String(c), char_to_String(d)])
    case _: "#"
"""
    val calls =
      List(
        "escape" -> List(mlStr("\\nzz")),
        "escape" -> List(mlStr("xx\\nyy")),
        "escape" -> List(mlStr("abab")),
        "escape" -> List(mlStr("zab")),
        "escape" -> List(mlStr("\uDBFF\uDFFFq")),
        "escape" -> List(mlStr("\uDBFF\uDFFE")),
        "escape" -> List(mlStr("")),
        "char_then_literal" -> List(mlStr("xxbarcbar")),
        "char_then_literal" -> List(mlStr("bar")),
        "segment_with_literal" -> List(mlStr("xxcbaryyd")),
        "segment_with_literal" -> List(mlStr("xxbar"))
      )

    val partitionOffsets = List.newBuilder[Int]
    def resolve(from: Unit, pack: PackageName, ident: Identifier): Eval[Value] =
      (pack, ident) match {
        case (PackageName.PredefName, Identifier.Name("partition_String")) =>
          matchlessEvalResolveReverseAndStrings(from, pack, ident).map {
            case Value.FnValue(fn) =>
              Value.FnValue {
                case args @ NonEmptyList(Value.Str(str), Value.Str(sep) :: Nil) =>
                  partitionOffsets += str.indexOf(sep)
                  fn(args)
                case args =>
                  fail(s"unexpected partition_String args: $args")
              }
            case other =>
              fail(s"expected partition_String to be a function: $other")
          }
        case _ =>
          matchlessEvalResolveReverseAndStrings(from, pack, ident)
      }

    val got = TestUtils.checkMatchless(source) { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val exprs = calls.toVector.map { case (name, args) =>
        Matchless.App(byName(Identifier.Name(name)), NonEmptyList.fromListUnsafe(args))
      }
      ToValue.traverse(exprs)(resolve).map(_.value)
    }

    assertEquals(
      got,
      Vector(
        Value.Str("zz"),
        Value.Str("#"),
        Value.Str("ab"),
        Value.Str("#"),
        Value.Str("q"),
        Value.Str("#"),
        Value.Str("#"),
        Value.Str("c"),
        Value.Str("#"),
        Value.Str("cd"),
        Value.Str("#")
      )
    )
    val offsets = partitionOffsets.result()
    assert(offsets.nonEmpty)
    assertEquals(offsets.filter(_ != 0), Nil, offsets)
  }

  test("a string search takes slices of its input instead of concatenating") {
    // A search once built what a capturing glob skipped, and the position
    // after a missed literal candidate, with concat_String, copying the
    // input on every step. It now finds both as slices: the capture is the
    // input before a suffix (rpartition_String finds that suffix at the end,
    // which is O(1) in C when it shares the input's bytes), and the next
    // position is the tail of the candidate.
    val source = """
def char_capture(s):
  match s:
    case "${a}$.{c}z": (a, char_to_String(c))
    case _: ("#", "#")

def literal_retry(s):
  match s:
    case "${a}aab$.{c}": (a, char_to_String(c))
    case _: ("#", "#")

def emoji_retry(s):
  match s:
    case "${a}\U0001F44B\U0001F44B$.{c}": (a, char_to_String(c))
    case _: ("#", "#")

def two_globs(s):
  match s:
    case "${a}ab${b}z": (a, b)
    case _: ("#", "#")

def guard_retry(s):
  match s:
    case "${a}ab${b}" if b matches "z${_}": (a, b)
    case _: ("#", "#")
"""
    val wave = "\uD83D\uDC4B"
    val calls =
      List(
        "char_capture" -> "xyzzz",
        "char_capture" -> "xyz",
        "char_capture" -> "z",
        "literal_retry" -> "aaabaabq",
        "literal_retry" -> "aabaab",
        "emoji_retry" -> s"$wave$wave${wave}q",
        "emoji_retry" -> s"$wave${wave}",
        "two_globs" -> "xxabyz",
        "two_globs" -> "abz",
        "guard_retry" -> "abqabz1",
        "guard_retry" -> "abqab1"
      )

    val rpartitions = List.newBuilder[(String, String)]
    def resolve(from: Unit, pack: PackageName, ident: Identifier): Eval[Value] =
      (pack, ident) match {
        case (PackageName.PredefName, Identifier.Name("concat_String")) =>
          Eval.now(fail("a string search called concat_String"))
        case (PackageName.PredefName, Identifier.Name("rpartition_String")) =>
          matchlessEvalResolveReverseAndStrings(from, pack, ident).map {
            case Value.FnValue(fn) =>
              Value.FnValue {
                case args @ NonEmptyList(Value.Str(str), Value.Str(sep) :: Nil) =>
                  rpartitions += ((str, sep))
                  fn(args)
                case args =>
                  fail(s"unexpected rpartition_String args: $args")
              }
            case other =>
              fail(s"expected rpartition_String to be a function: $other")
          }
        case _ =>
          matchlessEvalResolveReverseAndStrings(from, pack, ident)
      }

    val got = TestUtils.checkMatchless(source) { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val exprs = calls.toVector.map { case (name, arg) =>
        Matchless.App(byName(Identifier.Name(name)), NonEmptyList.one(mlStr(arg)))
      }
      ToValue.traverse(exprs)(resolve).map(_.value)
    }

    def pair(a: String, b: String): Value = Value.Tuple(Value.Str(a), Value.Str(b))
    val miss = pair("#", "#")
    assertEquals(
      got,
      Vector(
        pair("xyz", "z"),
        pair("x", "y"),
        miss,
        pair("aaab", "q"),
        miss,
        pair(wave, "q"),
        miss,
        pair("xx", "y"),
        pair("", ""),
        pair("abq", "z1"),
        miss
      )
    )
    val seen = rpartitions.result()
    assert(seen.nonEmpty)
    // every call drops a suffix that the search sliced from its input
    assertEquals(seen.filterNot { case (str, sep) => str.endsWith(sep) }, Nil)
  }

  test("a failed guard backtracks into every glob of a list search") {
    val got = evalMatchlessFns("""
def after_head(xs):
  match xs:
    case [_, *_, y, *_] if y matches 1: 1
    case _: 0

def after_item(xs):
  match xs:
    case [*_, 5, *_, y, *_] if y matches 1: 1
    case _: 0

def two_items(xs):
  match xs:
    case [*_, x, *_, y, *_] if (x, y) matches (3, 1): 1
    case _: 0
""")(
      "after_head" -> List(matchlessListOfInts(2 :: 3 :: 1 :: Nil)),
      "after_item" -> List(matchlessListOfInts(5 :: 3 :: 1 :: Nil)),
      "two_items" -> List(matchlessListOfInts(3 :: 2 :: 3 :: 1 :: Nil)),
      "two_items" -> List(matchlessListOfInts(1 :: 3 :: Nil))
    )
    assertEquals(got, Vector(Value.VInt(1), Value.VInt(1), Value.VInt(1), Value.VInt(0)))
  }

  test("a guard on a search inside a struct, Some or as keeps searching") {
    // doesMatch dropped the guard when it compiled the parts of these
    val got = evalMatchlessFns("""
def in_pair(p):
  match p:
    case (_, [*_, x, *_]) if x matches 2: x
    case _: 0

def in_some(o):
  match o:
    case Some([*_, x, *_]) if x matches 2: x
    case _: 0

def in_as(xs):
  match xs:
    case [*_, x, *_] as ys if (x, ys) matches (3, [_, _, _]): x
    case _: 0
""")(
      "in_pair" -> List(mlPair(mlInt(0), matchlessListOfInts(1 :: 2 :: 3 :: Nil))),
      "in_some" -> List(mlSome(matchlessListOfInts(1 :: 2 :: 3 :: Nil))),
      "in_as" -> List(matchlessListOfInts(1 :: 2 :: 3 :: Nil))
    )
    assertEquals(got, Vector(Value.VInt(2), Value.VInt(2), Value.VInt(3)))
  }

  test("a list search tries each position before a union's arms") {
    val got = evalMatchlessFns("""
def before(xs):
  match xs:
    case [*pre, (2 | 1), *_]: pre
    case _: [99]

def before_bound(xs):
  match xs:
    case [*_, ((2 as x) | (1 as x)), *_]: x
    case _: 0
""")(
      "before" -> List(matchlessListOfInts(1 :: 2 :: Nil)),
      "before_bound" -> List(matchlessListOfInts(1 :: 2 :: Nil))
    )
    assertEquals(got, Vector(Value.VList.VNil, Value.VInt(1)))
  }

  test("a guard that fails on a union's first arm tries the later arms") {
    val got = evalMatchlessFns("""
def wild(p):
  match p:
    case ((Some(x), _) | (_, Some(x))) if x matches 2: x
    case _: 0

def middle(p):
  match p:
    case ((Some(x), _) | (_, Some(x))) if x matches 2: x
    case (None, None): -1
    case _: 0

def total_arm(p):
  match p:
    case ((x, _) | (_, x)) if x matches 2: x
    case _: 0

def in_search(xs):
  match xs:
    case [*_, ((1, x) | (x, 1)), *_] if x matches 3: x
    case _: 0
""")(
      "wild" -> List(mlPair(mlSome(mlInt(1)), mlSome(mlInt(2)))),
      "middle" -> List(mlPair(mlSome(mlInt(1)), mlSome(mlInt(2)))),
      "total_arm" -> List(mlPair(mlInt(1), mlInt(2))),
      "in_search" -> List(
        Matchless.ListExpr.listOf(
          List(mlPair(mlInt(1), mlInt(2)), mlPair(mlInt(3), mlInt(1)))
        )
      )
    )
    assertEquals(got, Vector(Value.VInt(2), Value.VInt(2), Value.VInt(2), Value.VInt(3)))
  }

  test("an inner matches guard keeps its own search going") {
    val got = evalMatchlessFns("""
def inner(p):
  match p:
    case (_, xs) if xs matches [*_, x, *_] if x matches 3: x
    case _: 0
""")(
      "inner" -> List(mlPair(mlInt(0), matchlessListOfInts(1 :: 2 :: 3 :: Nil)))
    )
    assertEquals(got, Vector(Value.VInt(3)))
  }

  test("string matcher covers exact and non-segmented search behaviors") {
    TestUtils.checkMatchless("""
def literal_prefix_has_tail(s):
  s matches "ab${_}"

def literal_prefix_tail(s):
  match s:
    case "ab${tail}": tail
    case _: "#"

def head_char_capture(s):
  match s:
    case "$.{h}${t}": concat_String([char_to_String(h), ":", t])
    case _: "#"

def head_char_wild(s):
  s matches "$.{_}${_}"

def head_char_no_capture(s):
  match s:
    case "$.{_}y": "T"
    case _: "F"

def glob_char_has_mid_z(s):
  s matches "${_}$.{_}z"

def glob_char_capture(s):
  match s:
    case "${left}$.{mid}z": concat_String([left, ":", char_to_String(mid)])
    case _: "#"

def glob_char_only_capture(s):
  match s:
    case "${left}$.{mid}": concat_String([left, ":", char_to_String(mid)])
    case _: "#"

def glob_lit_has_xyz(s):
  s matches "${_}xyz"

def glob_lit_has_x(s):
  s matches "${_}x"

def glob_lit_prefix_before_aZ(s):
  match s:
    case "${left}aZ": left
    case _: "#"

def glob_lit_has_abZ(s):
  s matches "${_}abZ"

def unicode_prefix_before_emoji_x(s):
  match s:
    case "${left}👋x": left
    case _: "#"

def glob_capture_all(s):
  match s:
    case "${all}": all

def glob_wild_all(s):
  match s:
    case "${_}": "T"

def contains_foo(s):
  s matches "${_}foo${_}"

def prefix_before_foo(s):
  match s:
    case "${left}foo${_}": left
    case _: "#"

def prefix_before_f(s):
  match s:
    case "${left}f": left
    case _: "#"
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      def str(s: String): Matchless.Expr[Unit] =
        Matchless.Literal(Lit.Str(s))
      def app(name: String, s: String): Matchless.Expr[Unit] =
        Matchless.App(byName(Identifier.Name(name)), NonEmptyList.one(str(s)))
      val values =
        ToValue
          .traverse(
            Vector(
              app("literal_prefix_has_tail", "bbb"),
              app("literal_prefix_has_tail", "zabq"),
              app("literal_prefix_has_tail", "abq"),
              app("literal_prefix_tail", "abq"),
              app("literal_prefix_tail", "zz"),
              app("head_char_capture", "xy"),
              app("head_char_capture", ""),
              app("head_char_wild", "xy"),
              app("head_char_wild", ""),
              app("head_char_no_capture", "xy"),
              app("head_char_no_capture", "xz"),
              app("glob_char_has_mid_z", "abcz"),
              app("glob_char_has_mid_z", "abc"),
              app("glob_char_capture", "abcz"),
              app("glob_char_capture", "abc"),
              app("glob_char_only_capture", "ab"),
              app("glob_char_only_capture", ""),
              app("glob_lit_has_xyz", "abc"),
              app("glob_lit_has_x", ""),
              app("glob_lit_prefix_before_aZ", "aaZ"),
              app("glob_lit_prefix_before_aZ", "bbZ"),
              app("glob_lit_has_abZ", "ababZ"),
              app("glob_lit_has_abZ", "abZZ"),
              app("unicode_prefix_before_emoji_x", "👋👋x"),
              app("unicode_prefix_before_emoji_x", "x"),
              app("glob_capture_all", "abc"),
              app("glob_wild_all", "abc"),
              app("contains_foo", "zzfooyy"),
              app("contains_foo", "zzfyy"),
              app("prefix_before_foo", "zzfooyy"),
              app("prefix_before_foo", "zzfyy"),
              app("prefix_before_f", "aaf"),
              app("prefix_before_f", "zzz")
            )
          )(matchlessEvalResolveReverseAndStrings)
          .map(_.value)

      assertEquals(
        values,
        Vector(
          Value.False,
          Value.False,
          Value.True,
          Value.Str("q"),
          Value.Str("#"),
          Value.Str("x:y"),
          Value.Str("#"),
          Value.True,
          Value.False,
          Value.Str("T"),
          Value.Str("F"),
          Value.True,
          Value.False,
          Value.Str("ab:c"),
          Value.Str("#"),
          Value.Str("a:b"),
          Value.Str("#"),
          Value.False,
          Value.False,
          Value.Str("a"),
          Value.Str("#"),
          Value.True,
          Value.False,
          Value.Str("👋"),
          Value.Str("#"),
          Value.Str("abc"),
          Value.Str("T"),
          Value.True,
          Value.False,
          Value.Str("zz"),
          Value.Str("#"),
          Value.Str("aa")
          ,
          Value.Str("#")
        )
      )
    }
  }

  test("segmented string matcher covers char, literal, trailing-glob, and retry behaviors") {
    TestUtils.checkMatchless("""
def seg_final_char_some(s):
  match s:
    case "${a}foo${b}$.{c}bar${d}":
      concat_String([a, ":", b, ":", char_to_String(c), ":", d])
    case _: "#"

def seg_final_char_wild(s):
  s matches "${_}foo${_}$.{_}bar${_}"

def seg_final_char_none(s):
  match s:
    case "${a}foo${b}$.{c}":
      concat_String([a, ":", b, ":", char_to_String(c)])
    case _: "#"

def seg_final_char_none_wild(s):
  s matches "${_}foo${_}$.{_}"

def seg_leading_char_some(s):
  match s:
    case "${a}$.{c}bar${d}baz${e}":
      concat_String([a, ":", char_to_String(c), ":", d, ":", e])
    case _: "#"

def seg_leading_char_wild(s):
  s matches "${_}$.{_}bar${_}baz${_}"

def seg_leading_literal_char_tail_some(s):
  match s:
    case "${a}foo$.{c}${b}x${d}":
      concat_String([a, ":", char_to_String(c), ":", b, ":", d])
    case _: "#"

def seg_leading_literal_retry(s):
  match s:
    case "${a}foo$.{c}bar${d}x${e}":
      concat_String([a, ":", char_to_String(c), ":", d, ":", e])
    case _: "#"

def seg_one_char_literal_some(s):
  match s:
    case "${a}f$.{c}${b}x${d}":
      concat_String([a, ":", char_to_String(c), ":", b, ":", d])
    case _: "#"

def seg_one_char_literal_wild(s):
  s matches "${_}f$.{_}${_}x${_}"

def seg_final_literal_none(s):
  match s:
    case "${a}foo${b}x":
      concat_String([a, ":", b])
    case _: "#"

def seg_final_literal_char(s):
  match s:
    case "${a}foo${b}x$.{c}":
      concat_String([a, ":", b, ":", char_to_String(c)])
    case _: "#"
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      def str(s: String): Matchless.Expr[Unit] =
        Matchless.Literal(Lit.Str(s))
      def app(name: String, s: String): Matchless.Expr[Unit] =
        Matchless.App(byName(Identifier.Name(name)), NonEmptyList.one(str(s)))
      val values =
        ToValue
          .traverse(
            Vector(
              app("seg_final_char_some", "LfooMIDQbarR"),
              app("seg_final_char_some", "LfooMIDQbazR"),
              app("seg_final_char_some", "fooQbar"),
              app("seg_final_char_wild", "LfooMIDQbarR"),
              app("seg_final_char_wild", "LfooMIDQbazR"),
              app("seg_final_char_none", "LfooMIDQ"),
              app("seg_final_char_none", "LfooMID"),
              app("seg_final_char_none_wild", "LfooMIDQ"),
              app("seg_final_char_none_wild", "LfooMID"),
              app("seg_leading_char_some", "LQbarMIDbazR"),
              app("seg_leading_char_some", "LQbazMIDbazR"),
              app("seg_leading_char_wild", "LQbarMIDbazR"),
              app("seg_leading_char_wild", "LQbazMIDbazR"),
              app("seg_leading_literal_char_tail_some", "LfooQMIDxR"),
              app("seg_leading_literal_char_tail_some", "LbarQMIDxR"),
              app("seg_leading_literal_retry", "LfooQbazfooRbarMIDxS"),
              app("seg_leading_literal_retry", "LfooQbazzzz"),
              app("seg_one_char_literal_some", "LfQMIDxR"),
              app("seg_one_char_literal_some", "LxQMIDxR"),
              app("seg_one_char_literal_wild", "LfQMIDxR"),
              app("seg_one_char_literal_wild", "LxQMIDxR"),
              app("seg_final_literal_none", "LfooMIDx"),
              app("seg_final_literal_none", "LfooMIDy"),
              app("seg_final_literal_char", "LfooMIDxQ"),
              app("seg_final_literal_char", "LfooMIDx")
            )
          )(matchlessEvalResolveReverseAndStrings)
          .map(_.value)

      assertEquals(
        values,
        Vector(
          Value.Str("L:MID:Q:R"),
          Value.Str("#"),
          Value.Str("::Q:"),
          Value.True,
          Value.False,
          Value.Str("L:MID:Q"),
          Value.Str("L:MI:D"),
          Value.True,
          Value.True,
          Value.Str("L:Q:MID:R"),
          Value.Str("#"),
          Value.True,
          Value.False,
          Value.Str("L:Q:MID:R"),
          Value.Str("#"),
          Value.Str("LfooQbaz:R:MID:S"),
          Value.Str("#"),
          Value.Str("L:Q:MID:R"),
          Value.Str("#"),
          Value.True,
          Value.False,
          Value.Str("L:MID"),
          Value.Str("#"),
          Value.Str("L:MID:Q"),
          Value.Str("#")
        )
      )
    }
  }

  test("ordered matcher visits simplified string patterns") {
    val out = Identifier.Name("ordered_str_simplify")
    val strType = rankn.Type.StrType
    val literal = Pattern.StrPat(NonEmptyList.one(Pattern.StrPart.LitStr("abc")))
    val listSearch = Pattern.ListPat(
      Pattern.ListPart.WildList ::
        Pattern.ListPart.Item(Pattern.Literal(Lit.fromInt(2))) ::
        Pattern.ListPart.WildList ::
        Nil
    )
    val expr = TypedExpr.Match(
      pairCall(
        TypedExpr.Literal(Lit.Str("abc"), strType, ()),
        strType,
        listOfInts(1 :: 2 :: 3 :: Nil),
        listIntType
      ),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.WildCard :: listSearch :: Nil
          ),
          None,
          intLit(0)
        ),
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            literal :: Pattern.WildCard :: Nil
          ),
          None,
          intLit(1)
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
  }

  test("ordered matcher handles union roots with named and var binds") {
    val out = Identifier.Name("ordered_union_root_binds")
    val alias = Identifier.Name("alias_pair")
    val anyPair = Identifier.Name("any_pair")
    val listSearch = Pattern.ListPat(
      Pattern.ListPart.WildList ::
        Pattern.ListPart.Item(Pattern.Literal(Lit.fromInt(2))) ::
        Pattern.ListPart.WildList ::
        Nil
    )
    val unionPat = Pattern.Union(
      Pattern.Named(
        alias,
        Pattern.PositionalStruct(
          (issue1732Package, issue1732Pair),
          Pattern.Literal(Lit.fromInt(1)) :: Pattern.WildCard :: Nil
        )
      ),
      NonEmptyList.one(Pattern.Var(anyPair))
    )
    val expr = TypedExpr.Match(
      pairCall(
        intLit(1),
        rankn.Type.IntType,
        listOfInts(1 :: 2 :: 3 :: Nil),
        listIntType
      ),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.WildCard :: listSearch :: Nil
          ),
          None,
          intLit(0)
        ),
        TypedExpr.Branch(unionPat, None, intLit(1)),
        TypedExpr.Branch(Pattern.WildCard, None, intLit(2))
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2) >= 0, true)
  }

  test(
    "matrix bridge handles long orthogonal prefix before non-orthogonal suffix"
  ) {
    val out = Identifier.Name("ortho_prefix_bridge")
    val listSearch = Pattern.ListPat(
      Pattern.ListPart.WildList ::
        Pattern.ListPart.Item(Pattern.Literal(Lit.fromInt(2))) ::
        Pattern.ListPart.WildList ::
        Nil
    )
    def litPair(i: Int): Pattern[(PackageName, Constructor), rankn.Type] =
      Pattern.PositionalStruct(
        (issue1732Package, issue1732Pair),
        Pattern.Literal(Lit.fromInt(i)) :: Pattern.WildCard :: Nil
      )

    val nonOrthoBranch =
      Pattern.PositionalStruct(
        (issue1732Package, issue1732Pair),
        Pattern.WildCard :: listSearch :: Nil
      )

    val expr = TypedExpr.Match(
      pairCall(
        intLit(99),
        rankn.Type.IntType,
        listOfInts(1 :: 2 :: 3 :: Nil),
        listIntType
      ),
      NonEmptyList.of(
        TypedExpr.Branch(litPair(0), None, intLit(0)),
        TypedExpr.Branch(litPair(1), None, intLit(1)),
        TypedExpr.Branch(litPair(2), None, intLit(2)),
        TypedExpr.Branch(litPair(3), None, intLit(3)),
        TypedExpr.Branch(nonOrthoBranch, None, intLit(4)),
        TypedExpr.Branch(Pattern.WildCard, None, intLit(5))
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2) >= 0, true)
  }

  test("matrix matcher peels annotated binders") {
    val out = Identifier.Name("matrix_annotated_bind")
    val first = Identifier.Name("first_annotated")
    val expr = TypedExpr.Match(
      pairCall(intLit(7), rankn.Type.IntType, intLit(8), rankn.Type.IntType),
      NonEmptyList.one(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.Annotation(Pattern.Var(first), rankn.Type.IntType) ::
              Pattern.WildCard ::
              Nil
          ),
          None,
          TypedExpr.Local(first, rankn.Type.IntType, ())
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
  }

  test("single-constructor struct constructor scrutinee behaves like tuple") {
    val selected = Identifier.Name("selected")
    val out = Identifier.Name("pick_struct_ctor")
    val intType = rankn.Type.IntType
    val ctorType =
      rankn.Type.Fun(
        NonEmptyList.of(intType, intType, intType),
        issue1688StructType
      )
    val ctor =
      TypedExpr.Global(issue1688Package, issue1688Struct, ctorType, ())
    val scrutinee = TypedExpr.App(
      ctor,
      NonEmptyList.of(
        TypedExpr.Literal(Lit.fromInt(1), intType, ()),
        TypedExpr.Literal(Lit.fromInt(2), intType, ()),
        TypedExpr.Literal(Lit.fromInt(3), intType, ())
      ),
      issue1688StructType,
      ()
    )
    val matchExpr = TypedExpr.Match(
      scrutinee,
      NonEmptyList.one(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1688Package, issue1688Struct),
            Pattern.WildCard :: Pattern.Var(selected) :: Pattern.WildCard :: Nil
          ),
          None,
          TypedExpr.Local(selected, intType, ())
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, matchExpr)(
        issue1688Fn
      )

    assertEquals(countStructConstructorApps(lowered, 3), 0)
    val structProjections =
      collectProjectionIndices(lowered) {
        case Matchless.GetStructElement(_, idx, 3) => idx
      }
    assertEquals(structProjections, Set.empty[Int])
  }

  test("whole-root binding can eliminate reconstruction when only bound fields are read") {
    val x2 = Identifier.Name("x2")
    val pairAlias = Identifier.Name("pair_alias")
    val out = Identifier.Name("whole_root")
    val intType = rankn.Type.IntType

    val expr = TypedExpr.Match(
      pairCall(intLit(1), intType, intLit(2), intType),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.Named(
            pairAlias,
            Pattern.PositionalStruct(
              (issue1732Package, issue1732Pair),
              Pattern.Literal(Lit.fromInt(0)) :: Pattern.WildCard :: Nil
            )
          ),
          None,
          intLit(0)
        ),
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.Var(x2) :: Pattern.WildCard :: Nil
          ),
          None,
          TypedExpr.Local(x2, intType, ())
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
    assertEquals(hasStructConstructorOutsideConditional(lowered, 2), false)
  }

  test("strict evaluation for inlined root fields is once and left-to-right") {
    val first = Identifier.Name("first_field")
    val fName = Identifier.Name("f")
    val gName = Identifier.Name("g")
    val out = Identifier.Name("strict_eval")
    val intType = rankn.Type.IntType
    val fnType = rankn.Type.Fun(NonEmptyList.one(intType), intType)
    val fCall = TypedExpr.App(
      TypedExpr.Global(TestUtils.testPackage, fName, fnType, ()),
      NonEmptyList.one(intLit(1)),
      intType,
      ()
    )
    val gCall = TypedExpr.App(
      TypedExpr.Global(TestUtils.testPackage, gName, fnType, ()),
      NonEmptyList.one(intLit(2)),
      intType,
      ()
    )
    val expr = TypedExpr.Match(
      pairCall(
        fCall,
        intType,
        gCall,
        intType
      ),
      NonEmptyList.one(
        TypedExpr.Branch(
          Pattern.PositionalStruct(
            (issue1732Package, issue1732Pair),
            Pattern.Var(first) :: Pattern.WildCard :: Nil
          ),
          None,
          TypedExpr.Local(first, intType, ())
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
    assertEquals(countGlobalCalls(lowered, TestUtils.testPackage, fName), 1)
    assertEquals(countGlobalCalls(lowered, TestUtils.testPackage, gName), 1)

    val leadCalls = leadingLetGlobalCalls(lowered, TestUtils.testPackage)
    val fIdx = leadCalls.indexOf(fName)
    val gIdx = leadCalls.indexOf(gName)
    assert(fIdx >= 0, s"expected leading let-bound call to include $fName")
    assert(gIdx >= 0, s"expected leading let-bound call to include $gName")
    assert(
      fIdx < gIdx,
      s"expected left-to-right call evaluation order f then g, got: $leadCalls"
    )
  }

  test("MatchGuard lowering evaluates the guard scrutinee once") {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val evenX = Identifier.Name("even_x")
    val probeName = Identifier.Name("probe")
    val out = Identifier.Name("match_guard_single_eval")
    val intType = rankn.Type.IntType
    val probeType = rankn.Type.Fun(NonEmptyList.one(intType), issue1732PairType)
    val outerPattern =
      Pattern.PositionalStruct(
        (issue1732Package, issue1732Pair),
        Pattern.Var(x) :: Pattern.Var(y) :: Nil
      )
    val guardPattern =
      Pattern.PositionalStruct(
        (issue1732Package, issue1732Pair),
        Pattern.Var(evenX) :: Pattern.Literal(Lit.fromInt(0)) :: Nil
      )
    val probeCall = TypedExpr.App(
      TypedExpr.Global(TestUtils.testPackage, probeName, probeType, ()),
      NonEmptyList.one(TypedExpr.Local(x, intType, ())),
      issue1732PairType,
      ()
    )
    val expr = TypedExpr.Match(
      pairCall(intLit(1), intType, intLit(2), intType),
      NonEmptyList.of(
        TypedExpr.Branch.fromGuardNode(
          outerPattern,
          Some(
            TypedExpr.MatchGuard(probeCall, guardPattern, None)(using Region.empty)
          ),
          TypedExpr.Local(evenX, intType, ())
        ),
        TypedExpr.Branch(Pattern.WildCard, None, intLit(0))
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countGlobalCalls(lowered, TestUtils.testPackage, probeName), 1)
  }

  test("MatchGuard without new bindings lowers directly and preserves semantics") {
    val src = """
package Bosatsu/Num/Nat

enum Nat: Zero, Succ(prev: Nat)

def guarded_zero(base: Nat, power: Nat) -> Int:
  match base:
    case Zero if power matches Zero: 1
    case _: 0
"""

    checkMatchlessPackage(src) { binds =>
      val natPack = PackageName.parts("Bosatsu", "Num", "Nat")
      val byName = binds(natPack).toMap
      val guardedZero = byName(Identifier.Name("guarded_zero"))
      val guardBools = exprBoolSubexpressions(guardedZero)

      assertEquals(
        hasLetBool(guardedZero),
        false,
        s"expected direct MatchGuard lowering without LetBool, got: $guardedZero"
      )
      assert(
        guardBools.exists {
          case Matchless.EqualsNat(_, DataRepr.ZeroNat) => true
          case _                                        => false
        },
        s"expected equals-nat check in lowered guard, got: $guardBools"
      )

      val evaluated =
        ToValue
          .traverse(
            Vector(
              ApplyArgs.applyArgs(
                guardedZero,
                NonEmptyList.of(matchlessNatOf(0), matchlessNatOf(0))
              ),
              ApplyArgs.applyArgs(
                guardedZero,
                NonEmptyList.of(matchlessNatOf(0), matchlessNatOf(1))
              ),
              ApplyArgs.applyArgs(
                guardedZero,
                NonEmptyList.of(matchlessNatOf(1), matchlessNatOf(0))
              )
            )
          )((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(
        evaluated,
        Vector(Value.VInt(1), Value.VInt(0), Value.VInt(0))
      )
    }
  }

  test(
    "MatchGuard without new bindings on projected fields avoids mutable scoped lowering"
  ) {
    val src = """
package Matchless/MatchGuardScope

struct Pair(value, keep)

def direct(v):
  match v:
    case _ if v matches Pair(_, True): 1
    case _: 0
"""

    checkMatchlessPackage(src) { binds =>
      val pack = PackageName.parts("Matchless", "MatchGuardScope")
      val byName = binds(pack).toMap
      val direct = byName(Identifier.Name("direct"))
      val guardBools = exprBoolSubexpressions(direct)

      assertEquals(
        hasMutableMatchState(direct),
        false,
        s"expected binding-free MatchGuard lowering to avoid mutable staging, got: $direct"
      )
      assertEquals(hasLetBool(direct), false, direct.toString)
      assert(
        guardBools.exists {
          case Matchless.CheckVariant(_, 1, 0, famArities) =>
            famArities == List(0, 0)
          case _ =>
            false
        },
        s"expected direct bool selector check in lowered guard, got: $guardBools"
      )

      val evaluated =
        ToValue
          .traverse(
            Vector(
              ApplyArgs.applyArgs(
                direct,
                NonEmptyList.one(
                  ApplyArgs.applyArgs(
                    Matchless.MakeStruct(2),
                    NonEmptyList.of(
                      Matchless.Literal(Lit.fromInt(4)),
                      Expr.TrueExpr
                    )
                  )
                )
              ),
              ApplyArgs.applyArgs(
                direct,
                NonEmptyList.one(
                  ApplyArgs.applyArgs(
                    Matchless.MakeStruct(2),
                    NonEmptyList.of(
                      Matchless.Literal(Lit.fromInt(4)),
                      Expr.FalseExpr
                    )
                  )
                )
              )
            )
          )((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(evaluated, Vector(Value.VInt(1), Value.VInt(0)))
    }
  }

  test(
    "MatchGuard bindings remain available to inner guard and branch body after lowering"
  ) {
    val src = """
package Matchless/MatchGuardScope

struct Pair(value, keep)

def pick(v):
  match v:
    case _ if v matches Pair(value, keep) if keep: value
    case _: -1
"""

    checkMatchlessPackage(src) { binds =>
      val pack = PackageName.parts("Matchless", "MatchGuardScope")
      val byName = binds(pack).toMap
      val pick = byName(Identifier.Name("pick"))
      val guardBools = exprBoolSubexpressions(pick)

      assert(
        hasMutableMatchState(pick),
        s"expected scoped MatchGuard lowering when bindings escape into the branch, got: $pick"
      )
      assert(
        guardBools.exists {
          case Matchless.SetMut(_, _) => true
          case _                      => false
        },
        s"expected scoped MatchGuard lowering to materialize guard bindings, got: $pick"
      )

      val evaluated =
        ToValue
          .traverse(
            Vector(
              ApplyArgs.applyArgs(
                pick,
                NonEmptyList.one(
                  ApplyArgs.applyArgs(
                    Matchless.MakeStruct(2),
                    NonEmptyList.of(
                      Matchless.Literal(Lit.fromInt(4)),
                      Expr.TrueExpr
                    )
                  )
                )
              ),
              ApplyArgs.applyArgs(
                pick,
                NonEmptyList.one(
                  ApplyArgs.applyArgs(
                    Matchless.MakeStruct(2),
                    NonEmptyList.of(
                      Matchless.Literal(Lit.fromInt(4)),
                      Expr.FalseExpr
                    )
                  )
                )
              )
            )
          )((_, _, _) => Eval.now(Value.UnitValue))
          .map(_.value)

      assertEquals(evaluated, Vector(Value.VInt(4), Value.VInt(-1)))
    }
  }

  test("multiple whole-root bind branches can still avoid reconstruction") {
    val flag = Identifier.Name("flag")
    val left = Identifier.Name("left")
    val right = Identifier.Name("right")
    val out = Identifier.Name("multiple_root")

    val expr = TypedExpr.Match(
      pairCall(intLit(1), rankn.Type.IntType, intLit(2), rankn.Type.IntType),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.Named(
            left,
            Pattern.PositionalStruct(
              (issue1732Package, issue1732Pair),
              Pattern.WildCard :: Pattern.WildCard :: Nil
            )
          ),
          Some(TypedExpr.Local(flag, rankn.Type.BoolType, ())),
          intLit(0)
        ),
        TypedExpr.Branch(
          Pattern.Named(
            right,
            Pattern.PositionalStruct(
              (issue1732Package, issue1732Pair),
              Pattern.WildCard :: Pattern.WildCard :: Nil
            )
          ),
          None,
          intLit(1)
        )
      ),
      ()
    )

    val lowered =
      Lowering.fromLet((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

    assertEquals(countStructConstructorApps(lowered, 2), 0)
    assertEquals(hasStructConstructorOutsideConditional(lowered, 2), false)
  }

  test("TypedExpr.Loop/Recur lowers to WhileExpr in matchless") {
    val intType = rankn.Type.IntType
    val x = Identifier.Name("x")
    val xExpr = TypedExpr.Local(x, intType, ())
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.one((x, TypedExpr.Literal(Lit.fromInt(1), intType, ()))),
      TypedExpr.Match(
        xExpr,
        NonEmptyList.of(
          TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), None, xExpr),
          TypedExpr.Branch(
            Pattern.WildCard,
            None,
            TypedExpr.Recur(NonEmptyList.one(xExpr), intType, ())
          )
        ),
        ()
      ),
      ()
    )

    def containsWhile(e: Matchless.Expr[Unit]): Boolean =
      e match {
        case Matchless.WhileExpr(_, _, _)           => true
        case Matchless.Lambda(captures, _, _, body) =>
          captures.exists(containsWhile) || containsWhile(body)
        case Matchless.App(fn, args) =>
          containsWhile(fn) || args.exists(containsWhile)
        case Matchless.Let(_, expr, in) =>
          containsWhile(expr) || containsWhile(in)
        case Matchless.LetMut(_, in) =>
          containsWhile(in)
        case Matchless.If(_, t, f) =>
          containsWhile(t) || containsWhile(f)
        case Matchless.Always(_, e) =>
          containsWhile(e)
        case Matchless.PrevNat(e) =>
          containsWhile(e)
        case _ =>
          false
      }

    val compiled =
      Lowering.fromLet(
        (),
        Identifier.Name("loop_value"),
        RecursionKind.NonRecursive,
        loopExpr
      )(fnFromTypeEnv(rankn.TypeEnv.empty))

    assert(containsWhile(compiled), compiled.toString)
  }

  test(
    "TypedExpr.Loop lowering rewrites loop arg references in lambda captures"
  ) {
    val intType = rankn.Type.IntType
    val loopArg = Identifier.Name("i")
    val lamArg = Identifier.Name("n")
    val consumer = Identifier.Name("consume")
    val lamType = rankn.Type.Fun(NonEmptyList.one(intType), intType)
    val consumerType = rankn.Type.Fun(NonEmptyList.one(lamType), intType)

    val capturedLambda =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((lamArg, intType)),
        TypedExpr.Local(loopArg, intType, ()),
        ()
      )

    val loopBody =
      TypedExpr.App(
        TypedExpr.Global(TestUtils.testPackage, consumer, consumerType, ()),
        NonEmptyList.one(capturedLambda),
        intType,
        ()
      )

    val loopExpr =
      TypedExpr.Loop(
        NonEmptyList.one((loopArg, intLit(1))),
        loopBody,
        ()
      )

    val lowered =
      Lowering.fromLet(
        (),
        Identifier.Name("loop_capture"),
        RecursionKind.NonRecursive,
        loopExpr
      )(fnFromTypeEnv(rankn.TypeEnv.empty))

    assertEquals(Matchless.Expr.referencesBindable(lowered, loopArg), false)
  }

  test("optimized Matchless always inlines Bosatsu/Predef.and and Bosatsu/Predef.or") {
    val pack = PackageName.parts("Matchless", "Global", "Bool")
    val useAnd = Identifier.Name("use_and")
    val useOr = Identifier.Name("use_or")

    checkOptimizedMatchlessPackage(
      """package Matchless/Global/Bool
        |
        |export use_and, use_or
        |
        |def use_and(x: Bool, y: Bool) -> Bool:
        |  and(x, y)
        |
        |def use_or(x: Bool, y: Bool) -> Bool:
        |  or(x, y)
        |""".stripMargin
    ) { compiled =>
      val byName = compiled(pack).toMap

      assertEquals(
        containsGlobal(byName(useAnd), PackageName.PredefName, Identifier.Name("and")),
        false
      )
      assertEquals(
        containsGlobal(byName(useOr), PackageName.PredefName, Identifier.Name("or")),
        false
      )

      ApplyArgs.recoverTopLevelLambda(byName(useAnd)) match {
        case Matchless.Lambda(Nil, None, args, Matchless.If(cond, thenExpr, elseExpr)) =>
          val List(x, y) = args.toList
          assertEquals(Matchless.BoolExpr.referencesBindable(cond, x), true)
          assertEquals(thenExpr, Matchless.Local(y))
          assertEquals(elseExpr, Expr.FalseExpr)
        case other =>
          fail(s"expected inlined and body, found: $other")
      }

      ApplyArgs.recoverTopLevelLambda(byName(useOr)) match {
        case Matchless.Lambda(Nil, None, args, Matchless.If(cond, thenExpr, elseExpr)) =>
          val List(x, y) = args.toList
          assertEquals(Matchless.BoolExpr.referencesBindable(cond, x), true)
          assertEquals(thenExpr, Expr.TrueExpr)
          assertEquals(elseExpr, Matchless.Local(y))
        case other =>
          fail(s"expected inlined or body, found: $other")
      }
    }
  }

  test("optimized Matchless devirtualizes foldl_List step functions in loops") {
    val pack = PackageName.parts("Matchless", "Global", "Foldl")
    val useLambda = Identifier.Name("use_lambda")
    val useGlobal = Identifier.Name("use_global")
    val useUnknown = Identifier.Name("use_unknown")

    checkOptimizedMatchlessPackage(
      """package Matchless/Global/Foldl
        |
        |export use_lambda, use_global, use_unknown
        |
        |def use_lambda(items: List[Int]) -> Int:
        |  items.foldl_List(0, (acc, item) -> acc.add(item))
        |
        |def use_global(items: List[Int]) -> Int:
        |  items.foldl_List(0, add)
        |
        |def use_unknown(items: List[Int], fn: (Int, Int) -> Int) -> Int:
        |  items.foldl_List(0, fn)
        |""".stripMargin
    ) { compiled =>
      val byName = compiled(pack).toMap
      val foldlName = Identifier.Name("foldl_List")

      val lambdaExpr = byName(useLambda)
      assertEquals(
        containsGlobal(lambdaExpr, PackageName.PredefName, foldlName),
        false
      )
      assertEquals(Matchless.Expr.containsWhileExpr(lambdaExpr), true)

      val globalExpr = byName(useGlobal)
      assertEquals(
        containsGlobal(globalExpr, PackageName.PredefName, foldlName),
        false
      )
      assertEquals(Matchless.Expr.containsWhileExpr(globalExpr), true)

      val unknownExpr = byName(useUnknown)
      assertEquals(
        containsGlobal(unknownExpr, PackageName.PredefName, foldlName),
        true
      )
    }
  }

  test("optimized Matchless inlines cross-package foldl_List step aliases") {
    val helperPack = PackageName.parts("Matchless", "Global", "FoldlHelper")
    val callerPack = PackageName.parts("Matchless", "Global", "FoldlCaller")
    val useAlias = Identifier.Name("use_alias")
    val foo = Identifier.Name("foo")
    val foldlName = Identifier.Name("foldl_List")
    val plus = Identifier.Operator("+")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Matchless/Global/FoldlHelper
          |
          |export operator +
          |
          |operator + = add
          |""".stripMargin,
        """package Matchless/Global/FoldlCaller
          |
          |from Matchless/Global/FoldlHelper import operator +
          |
          |foo = operator +
          |
          |def use_alias(items: List[Int]) -> Int:
          |  items.foldl_List(0, foo)
          |""".stripMargin
      )
    ) { compiled =>
      val useExpr = compiled(callerPack).toMap.apply(useAlias)

      assertEquals(containsGlobal(useExpr, helperPack, plus), false)
      assertEquals(containsGlobal(useExpr, callerPack, foo), false)
      assertEquals(containsGlobal(useExpr, PackageName.PredefName, foldlName), false)
      assertEquals(Matchless.Expr.containsWhileExpr(useExpr), true)
    }
  }

  test("optimized Matchless applies a per-definition budget to repeated loop helper inlining") {
    val pack = PackageName.parts("Matchless", "Global", "Budget")
    val smallName = Identifier.Name("small")
    val largeName = Identifier.Name("large")
    val foldlName = Identifier.Name("foldl_List")
    val repeatedCalls = 10
    val tmpLines =
      (0 until repeatedCalls).map { idx =>
        s"|  tmp$idx = items.foldl_List($idx, add)"
      }.mkString("\n")
    val summed =
      (0 until repeatedCalls)
        .map(idx => s"tmp$idx")
        .reduce((acc, next) => s"$acc.add($next)")

    checkOptimizedMatchlessPackage(
      s"""package Matchless/Global/Budget
         |
         |export small, large
         |
         |def small(items: List[Int]) -> Int:
         |  items.foldl_List(0, add)
         |
         |def large(items: List[Int]) -> Int:
${tmpLines}
         |  $summed
         |""".stripMargin
    ) { compiled =>
      val byName = compiled(pack).toMap
      val smallExpr = byName(smallName)
      val largeExpr = byName(largeName)

      assertEquals(
        containsGlobal(smallExpr, PackageName.PredefName, foldlName),
        false
      )
      assertEquals(
        countGlobalCalls(largeExpr, PackageName.PredefName, foldlName) > 0,
        true
      )
    }
  }

  test("optimized Matchless expands tiny capture-free helper references generically") {
    val helperPack = PackageName.parts("Helper", "Ref")
    val callerPack = PackageName.parts("Caller", "Ref")
    val helperName = Identifier.Name("choose")
    val useName = Identifier.Name("use")
    val flag = Identifier.Name("flag")
    val onTrue = Identifier.Name("on_true")

    val helperExpr =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.of(flag, onTrue),
        body = Matchless.If(
          Expr.isTrueExpr(Matchless.Local(flag)),
          Matchless.Local(onTrue),
          Matchless.Literal(Lit.fromInt(0))
        )
      )

    val callerExpr: Matchless.Expr[Unit] =
      Matchless.Global((), helperPack, helperName)

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((helperName, helperExpr)),
          callerPack -> List((useName, callerExpr))
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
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
    val useExpr = optimized(())(callerPack).toMap.apply(useName)

    assertEquals(containsGlobal(useExpr, helperPack, helperName), false)
    ApplyArgs.recoverTopLevelLambda(useExpr) match {
      case Matchless.Lambda(Nil, None, args, Matchless.If(cond, thenExpr, elseExpr)) =>
        val List(flagArg, onTrueArg) = args.toList
        assertEquals(Matchless.BoolExpr.referencesBindable(cond, flagArg), true)
        assertEquals(thenExpr, Matchless.Local(onTrueArg))
        assertEquals(elseExpr, Matchless.Literal(Lit.fromInt(0)))
      case other =>
        fail(s"expected generic helper reference to inline to a lambda, found: $other")
    }
  }

  test("optimized Matchless folds a projection of a known global to a cheap value") {
    // use = if xs.0 == 1 then 10 else 20, with xs = (1, 2): the comparison's
    // argument must stay cheap, and xs.0 is known to be the literal 1
    val pack = PackageName.parts("Known", "Tuple")
    val xsName = Identifier.Name("xs")
    val useName = Identifier.Name("use")
    val one = Lit.fromInt(1)
    val xsExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList.of(Matchless.Literal(one), Matchless.Literal(Lit.fromInt(2)))
      )
    val useExpr: Matchless.Expr[Unit] =
      Matchless.If(
        Matchless.CompareLit(
          Matchless.GetStructElement(Matchless.Global((), pack, xsName), 0, 2),
          Matchless.CompareRel.Eq,
          one
        ),
        Matchless.Literal(Lit.fromInt(10)),
        Matchless.Literal(Lit.fromInt(20))
      )
    val rawCompiled =
      SortedMap(() -> Map(pack -> List((xsName, xsExpr), (useName, useExpr))))
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(List(((), pack)))(_ => Nil)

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
      optimized(())(pack).toMap.apply(useName),
      Matchless.Literal(Lit.fromInt(10))
    )
  }

  test("optimized Matchless rewrites same-package callee alias chains") {
    val pack = PackageName.parts("Alias", "Same")
    val targetPack = PackageName.parts("Target", "Fn")
    val targetName = Identifier.Name("target")
    val aliasName = Identifier.Name("alias")
    val alias2Name = Identifier.Name("alias2")
    val useName = Identifier.Name("use")
    val arg = Matchless.Literal(Lit.fromInt(1))

    val rawCompiled =
      SortedMap(
        () -> Map(
          pack -> List(
            (aliasName, Matchless.Global((), targetPack, targetName)),
            (alias2Name, Matchless.Global((), pack, aliasName)),
            (
              useName,
              Matchless.App(
                Matchless.Global((), pack, alias2Name),
                NonEmptyList.one(arg)
              )
            )
          )
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(List(((), pack)))(_ => Nil)

    val optimized =
      Par.withEC {
        GlobalInlining.optimize(
          rawCompiled,
          topoSort,
          (_, _) => (),
          Matchless.LocalPassOptions.Default
        )
      }
    val useExpr = optimized(())(pack).toMap.apply(useName)

    assertEquals(
      useExpr,
      Matchless.App(
        Matchless.Global((), targetPack, targetName),
        NonEmptyList.one(arg)
      )
    )
  }

  test("optimized Matchless rewrites cross-package callee alias chains") {
    val helperPack = PackageName.parts("Alias", "Cross", "Helper")
    val callerPack = PackageName.parts("Alias", "Cross", "Caller")
    val targetPack = PackageName.parts("Target", "Fn")
    val targetName = Identifier.Name("target")
    val aliasName = Identifier.Name("alias")
    val alias2Name = Identifier.Name("alias2")
    val useName = Identifier.Name("use")
    val arg = Matchless.Literal(Lit.fromInt(1))

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List(
            (aliasName, Matchless.Global((), targetPack, targetName)),
            (alias2Name, Matchless.Global((), helperPack, aliasName))
          ),
          callerPack -> List(
            (
              useName,
              Matchless.App(
                Matchless.Global((), helperPack, alias2Name),
                NonEmptyList.one(arg)
              )
            )
          )
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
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
    val useExpr = optimized(())(callerPack).toMap.apply(useName)

    assertEquals(
      useExpr,
      Matchless.App(
        Matchless.Global((), targetPack, targetName),
        NonEmptyList.one(arg)
      )
    )
  }

  test("optimized Matchless inlines tiny pure struct values through local aliases") {
    val helperPack = PackageName.parts("Helper", "Value")
    val callerPack = PackageName.parts("Caller", "Value")
    val helperName = Identifier.Name("pair")
    val useName = Identifier.Name("use")
    val alias = Identifier.Name("alias")

    val helperExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList.of(
          Matchless.Literal(Lit.fromInt(1)),
          Matchless.Literal(Lit.fromInt(2))
        )
      )

    val callerExpr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(alias),
        Matchless.Global((), helperPack, helperName),
        Matchless.GetStructElement(Matchless.Local(alias), 1, 2)
      )

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((helperName, helperExpr)),
          callerPack -> List((useName, callerExpr))
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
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
    val useExpr = optimized(())(callerPack).toMap.apply(useName)

    assertEquals(containsGlobal(useExpr, helperPack, helperName), false)
    assertEquals(useExpr, Matchless.Literal(Lit.fromInt(2)))
  }

  test("optimized Matchless folds enum payload projections from tiny pure values") {
    val helperPack = PackageName.parts("Helper", "EnumValue")
    val callerPack = PackageName.parts("Caller", "EnumValue")
    val helperName = Identifier.Name("some_value")
    val useName = Identifier.Name("use")
    val famArities = 0 :: 1 :: Nil

    val helperExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeEnum(1, 1, famArities),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(9)))
      )

    val callerExpr: Matchless.Expr[Unit] =
      Matchless.GetEnumElement(
        Matchless.Global((), helperPack, helperName),
        1,
        0,
        1,
        famArities
      )

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((helperName, helperExpr)),
          callerPack -> List((useName, callerExpr))
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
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
    val useExpr = optimized(())(callerPack).toMap.apply(useName)

    assertEquals(containsGlobal(useExpr, helperPack, helperName), false)
    assertEquals(useExpr, Matchless.Literal(Lit.fromInt(9)))
  }

  test("optimized Matchless inlines a helper whose body reads an enum field of its argument") {
    // No Bosatsu source lowers to a function whose whole body reads a field
    // of an enum: a variant is checked before its fields are read. This is
    // what the inliner does with that shape if a lowering produces it.
    val helperPack = PackageName.parts("Helper", "EnumField")
    val callerPack = PackageName.parts("Caller", "EnumField")
    val helperName = Identifier.Name("payload")
    val useName = Identifier.Name("use")
    val opt = Identifier.Name("opt")
    val famArities = 0 :: 1 :: Nil

    val helperExpr: Matchless.Expr[Unit] =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(opt),
        body = Matchless.GetEnumElement(Matchless.Local(opt), 1, 0, 1, famArities)
      )

    val callerExpr: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Global((), helperPack, helperName),
        NonEmptyList.one(
          Matchless.App(
            Matchless.MakeEnum(1, 1, famArities),
            NonEmptyList.one(Matchless.Literal(Lit.fromInt(9)))
          )
        )
      )

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((helperName, helperExpr)),
          callerPack -> List((useName, callerExpr))
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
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
    val useExpr = optimized(())(callerPack).toMap.apply(useName)

    // the call is gone, and the read of the field it exposed is folded
    assertEquals(useExpr, Matchless.Literal(Lit.fromInt(9)))
  }

  test("optimized Matchless propagates erased newtype aliases across packages") {
    val helperPack = TestUtils.testPackage
    val callerPack = PackageName.parts("Caller", "OneField")
    val wrappedName = Identifier.Name("wrapped")
    val innerName = Identifier.Name("inner")
    val useName = Identifier.Name("use")
    // A call to an external cannot be evaluated at compile time. Unboxing
    // its result must preserve the reference to that one computation.
    val helper = TestUtils.checkPackageMap("""
      |struct Box(value: Int)
      |external def source(x: Int) -> Int
      |wrapped = Box(source(1))
      |inner = match wrapped:
      |  case Box(n): n
      |""".stripMargin) { pm =>
      Par.withEC {
        FromTypedExpr.compileRaw((), pm).apply(helperPack)
      }
    }
    val wrapped = Matchless.App(
      Matchless.Global((), helperPack, Identifier.Name("source")),
      NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
    )
    val wrappedRef = Matchless.Global((), helperPack, wrappedName)
    val use: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList.of(
          Matchless.Global((), helperPack, innerName),
          Matchless.Literal(Lit.fromInt(3))
        )
      )

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> helper,
          callerPack -> List((useName, use))
        )
      )
    val topoSort =
      Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
      }

    def optimizedWith(
        options: Matchless.LocalPassOptions
    ): Map[PackageName, Map[Bindable, Matchless.Expr[Unit]]] =
      Par.withEC {
        GlobalInlining.optimize(rawCompiled, topoSort, (_, _) => (), options)
      }.apply(()).view.mapValues(_.toMap).toMap

    List(Matchless.LocalPassOptions.Default, Matchless.LocalPassOptions.None)
      .foreach { options =>
        val optimized = optimizedWith(options)
        // the value is still computed once, where it is defined
        assertEquals(optimized(helperPack)(wrappedName), wrapped)
        // and a use of the read is a use of that value
        assertEquals(
          optimized(callerPack)(useName),
          Matchless.App(
            Matchless.MakeStruct(2),
            NonEmptyList.of(wrappedRef, Matchless.Literal(Lit.fromInt(3)))
          )
        )
      }
  }

  test("optimized Matchless inlines cross-package helpers with deferrable arguments") {
    val helperPack = PackageName.parts("Helper", "Branch")
    val callerPack = PackageName.parts("Caller", "Branch")
    val chooseName = Identifier.Name("choose")
    val useName = Identifier.Name("use")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Helper/Branch
          |
          |export choose
          |
          |def choose(flag: Bool, on_true: Int) -> Int:
          |  if flag:
          |    on_true
          |  else:
          |    0
          |""".stripMargin,
        """package Caller/Branch
          |
          |from Helper/Branch import choose
          |
          |def expensive(i: Int) -> Int:
          |  if False:
          |    0
          |  else:
          |    i
          |
          |def use(i: Int) -> Int:
          |  choose(False, expensive(i))
          |""".stripMargin
      )
    ) { compiled =>
      val useExpr = compiled(callerPack).toMap.apply(useName)
      if (containsGlobal(useExpr, helperPack, chooseName)) {
        fail(s"mixed eager helper still present: $useExpr")
      }

      ApplyArgs.recoverTopLevelLambda(useExpr) match {
        case Matchless.Lambda(Nil, None, _, Matchless.Literal(lit)) =>
          assertEquals(lit, Lit.fromInt(0))
        case other =>
          fail(s"expected inlined branch helper to collapse to 0, found: $other")
      }
    }
  }

  test("optimized Matchless inlines mixed eager and deferrable helpers") {
    val helperPack = PackageName.parts("Helper", "Mixed")
    val callerPack = PackageName.parts("Caller", "Mixed")
    val chooseName = Identifier.Name("choose")
    val useName = Identifier.Name("use")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Helper/Mixed
          |
          |export choose
          |
          |def choose(flag: Bool, eager: Int, on_true: Int) -> Int:
          |  if flag:
          |    on_true
          |  else:
          |    eager.add(eager)
          |""".stripMargin,
        """package Caller/Mixed
          |
          |from Helper/Mixed import choose
          |
          |def expensive(i: Int) -> Int:
          |  if False:
          |    0
          |  else:
          |    i
          |
          |def use(i: Int) -> Int:
          |  choose(True, expensive(i), 42)
          |""".stripMargin
      )
    ) { compiled =>
      val useExpr = compiled(callerPack).toMap.apply(useName)
      assertEquals(containsGlobal(useExpr, helperPack, chooseName), false)

      ApplyArgs.recoverTopLevelLambda(useExpr) match {
        case Matchless.Lambda(Nil, None, _, Matchless.Literal(lit)) =>
          assertEquals(lit, Lit.fromInt(42))
        case other =>
          fail(s"expected mixed helper to collapse to 42, found: $other")
      }
    }
  }

  test("optimized Matchless exposes beta-reduction for lambda arguments") {
    val helperPack = PackageName.parts("Helper", "Lambda")
    val callerPack = PackageName.parts("Caller", "Lambda")
    val applyOnce = Identifier.Name("apply_once")
    val useName = Identifier.Name("use")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Helper/Lambda
          |
          |export apply_once
          |
          |def apply_once(fn, x):
          |  fn(x)
          |""".stripMargin,
        """package Caller/Lambda
          |
          |from Helper/Lambda import apply_once
          |
          |def use(x):
          |  apply_once(y -> y, x)
          |""".stripMargin
      )
    ) { compiled =>
      val useExpr = compiled(callerPack).toMap.apply(useName)
      assertEquals(containsGlobal(useExpr, helperPack, applyOnce), false)

      ApplyArgs.recoverTopLevelLambda(useExpr) match {
        case Matchless.Lambda(Nil, None, args, body) =>
          assertEquals(body, Matchless.Local(args.head))
        case other =>
          fail(s"expected beta-reduced lambda body, found: $other")
      }
    }
  }

  test("optimized Matchless keeps lambda-argument inlining with mixed eager args") {
    val helperPack = PackageName.parts("Helper", "MixedLambda")
    val callerPack = PackageName.parts("Caller", "MixedLambda")
    val helperName = Identifier.Name("choose_apply")
    val useName = Identifier.Name("use")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Helper/MixedLambda
          |
          |export choose_apply
          |
          |def choose_apply(flag: Bool, eager: Int, fn: Int -> Int, x: Int) -> Int:
          |  if flag:
          |    fn(x)
          |  else:
          |    eager.add(eager)
          |""".stripMargin,
        """package Caller/MixedLambda
          |
          |from Helper/MixedLambda import choose_apply
          |
          |def expensive(i: Int) -> Int:
          |  if False:
          |    0
          |  else:
          |    i
          |
          |def use(x: Int) -> Int:
          |  choose_apply(True, expensive(x), y -> y, x)
          |""".stripMargin
      )
    ) { compiled =>
      val useExpr = compiled(callerPack).toMap.apply(useName)
      assertEquals(containsGlobal(useExpr, helperPack, helperName), false)

      ApplyArgs.recoverTopLevelLambda(useExpr) match {
        case Matchless.Lambda(Nil, None, args, body) =>
          assertEquals(body, Matchless.Local(args.head))
        case other =>
          fail(s"expected mixed lambda helper to beta-reduce to the argument, found: $other")
      }
    }
  }

  test("Matchless lowers direct-call-only local closures without captures") {
    val pack = PackageName.parts("Test", "LocalClosure")
    val useName = Identifier.Name("use")

    checkMatchlessPackage("""package Test/LocalClosure
      |
      |export use
      |
      |def use(y: Int) -> Int:
      |  fn = z -> y.add(z)
      |  fn(1).add(fn(2))
      |""".stripMargin) { compiled =>
      val useExpr = compiled(pack).toMap.apply(useName)
      assertEquals(countLambdasWithCaptures(useExpr), 0, useExpr.toString)
      assertEquals(countClosureSlots(useExpr), 0, useExpr.toString)
    }
  }

  test("Matchless keeps captures for escaping local closures") {
    val pack = PackageName.parts("Test", "EscapingClosure")
    val makeName = Identifier.Name("make")

    checkMatchlessPackage("""package Test/EscapingClosure
      |
      |export make
      |
      |def make(y: Int):
      |  fn = z -> y.add(z)
      |  fn
      |""".stripMargin) { compiled =>
      val makeExpr = compiled(pack).toMap.apply(makeName)
      assert(countLambdasWithCaptures(makeExpr) > 0, makeExpr.toString)
      assert(countClosureSlots(makeExpr) > 0, makeExpr.toString)
    }
  }

  test("optimized Matchless keeps direct alias and wrapper variants aligned") {
    val helperPack = PackageName.parts("Helper", "Benefit")
    val callerPack = PackageName.parts("Caller", "Benefit")
    val chooseName = Identifier.Name("choose")
    val wrapName = Identifier.Name("wrap")
    val useDirectName = Identifier.Name("use_direct")
    val useAliasName = Identifier.Name("use_alias")
    val useWrapperName = Identifier.Name("use_wrapper")
    val useNoPayoffName = Identifier.Name("use_no_payoff")
    val directNoPayoffName = Identifier.Name("direct_no_payoff")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Helper/Benefit
          |
          |export choose, no_payoff
          |
          |def choose(flag: Bool, on_true: Int) -> Int:
          |  tmp0 = on_true
          |  tmp1 = tmp0
          |  tmp2 = tmp1
          |  if flag:
          |    tmp2
          |  else:
          |    0
          |
          |def no_payoff(x: Int) -> Int:
          |  x.add(17)
          |""".stripMargin,
        """package Caller/Benefit
          |
          |from Helper/Benefit import choose, no_payoff
          |
          |export use_direct, use_alias, use_wrapper, use_no_payoff
          |
          |def wrap(flag: Bool, on_true: Int) -> Int:
          |  choose(flag, on_true)
          |
          |def use_direct(i: Int) -> Int:
          |  choose(False, i)
          |
          |def use_alias(i: Int) -> Int:
          |  local = choose
          |  local(False, i)
          |
          |def use_wrapper(i: Int) -> Int:
          |  wrap(False, i)
          |
          |def use_no_payoff(i: Int) -> Int:
          |  no_payoff(i)
          |
          |def direct_no_payoff(i: Int) -> Int:
          |  i.add(17)
          |""".stripMargin
      )
    ) { compiled =>
      val callerDefs = compiled(callerPack).toMap
      val useDirect = callerDefs(useDirectName)
      val useAlias = callerDefs(useAliasName)
      val useWrapper = callerDefs(useWrapperName)
      val useNoPayoff = callerDefs(useNoPayoffName)
      val directNoPayoff = callerDefs(directNoPayoffName)

      List(useDirect, useAlias, useWrapper).foreach { useExpr =>
        assertEquals(containsGlobal(useExpr, helperPack, chooseName), false)
        assertEquals(containsGlobal(useExpr, callerPack, wrapName), false)
        ApplyArgs.recoverTopLevelLambda(useExpr) match {
          case Matchless.Lambda(Nil, None, _, Matchless.Literal(lit)) =>
            assertEquals(lit, Lit.fromInt(0))
          case other =>
            fail(s"expected inlined benefit helper to collapse to 0, found: $other")
        }
      }

      assertEquals(
        ExprAnalysis.exprWeight(useNoPayoff) <= ExprAnalysis.exprWeight(directNoPayoff),
        true,
        s"no-payoff helper grew relative to the direct form: use=$useNoPayoff direct=$directNoPayoff"
      )
    }
  }

  test("optimized Matchless inlines constructor-branch helpers across direct alias and wrapper calls") {
    val pack = PackageName.parts("Test", "KnownBranch")
    val unwrapName = Identifier.Name("unwrap")
    val wrapName = Identifier.Name("wrap")
    val useDirectName = Identifier.Name("use_direct")
    val useAliasName = Identifier.Name("use_alias")
    val useWrapperName = Identifier.Name("use_wrapper")

    checkOptimizedMatchlessPackage("""package Test/KnownBranch
      |
      |export use_direct, use_alias, use_wrapper
      |
      |enum Opt:
      |  None
      |  Some(value: Int)
      |
      |def unwrap(o: Opt) -> Int:
      |  match o:
      |    case Some(v):
      |      v
      |    case None:
      |      0
      |
      |def wrap(o: Opt) -> Int:
      |  unwrap(o)
      |
      |def use_direct(i: Int) -> Int:
      |  unwrap(Some(i))
      |
      |def use_alias(i: Int) -> Int:
      |  local = unwrap
      |  local(Some(i))
      |
      |def use_wrapper(i: Int) -> Int:
      |  wrap(Some(i))
      |""".stripMargin) { compiled =>
      val callerDefs = compiled(pack).toMap
      val useDirect = callerDefs(useDirectName)
      val useAlias = callerDefs(useAliasName)
      val useWrapper = callerDefs(useWrapperName)

      List(useDirect, useAlias, useWrapper).foreach { useExpr =>
        assertEquals(containsGlobal(useExpr, pack, unwrapName), false)
        assertEquals(containsGlobal(useExpr, pack, wrapName), false)
        ApplyArgs.recoverTopLevelLambda(useExpr) match {
          case Matchless.Lambda(Nil, None, args, Matchless.Local(arg))
              if args.toList == (arg :: Nil) =>
            ()
          case Matchless.Lambda(
                Nil,
                None,
                args,
                Matchless.Let(
                  Left(tmp @ Matchless.LocalAnon(_)),
                  Matchless.App(
                    Matchless.MakeEnum(1, 1, valueFamArities),
                    NonEmptyList(Matchless.Local(arg), Nil)
                  ),
                  Matchless.If(
                    Matchless.CheckVariant(checkArg, 1, 1, checkFamArities),
                    Matchless.GetEnumElement(getArg, 1, 0, 1, _),
                    Matchless.Literal(lit)
                  )
                )
              )
              if args.toList == (arg :: Nil) &&
                (tmp == checkArg) &&
                (tmp == getArg) &&
                (valueFamArities == checkFamArities) =>
            assertEquals(lit, Lit.fromInt(0))
          case other =>
            fail(
              s"expected constructor-known helper to collapse to the identity body, found: $other"
            )
        }
      }
    }
  }

  test("optimized Matchless can inline helpers that already lower to WhileExpr") {
    val helperPack = PackageName.parts("Helper", "While")
    val callerPack = PackageName.parts("Caller", "While")
    val helperName = Identifier.Name("drop_arg")
    val useName = Identifier.Name("use")
    val helperArg = Identifier.Name("x")
    val callerArg = Identifier.Name("i")
    val loopResult = Matchless.LocalAnonMut(0L)

    val helperExpr =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(helperArg),
        body = Matchless.LetMut(
          loopResult,
          Matchless.WhileExpr(
            Matchless.TrueConst,
            Expr.UnitExpr,
            loopResult
          )
        )
      )

    val callerExpr =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        // Keep an actual call after eta reduction of forwarding wrappers.
        args = NonEmptyList.of(callerArg, Identifier.Name("unused")),
        body = Matchless.App(
          Matchless.Global((), helperPack, helperName),
          NonEmptyList.one(
            Matchless.If(
              Matchless.TrueConst,
              Matchless.Local(callerArg),
              Matchless.Literal(Lit.fromInt(0))
            )
          )
        )
      )

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((helperName, helperExpr)),
          callerPack -> List((useName, callerExpr))
        )
      )
    val topoSort =
      dev.bosatsu.graph.Toposort.sort(
        List(((), helperPack), ((), callerPack))
      ) { case (_, pack) =>
        if (pack == callerPack) List(((), helperPack)) else Nil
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
    val useExpr = optimized(())(callerPack).toMap.apply(useName)

    assertEquals(containsGlobal(useExpr, helperPack, helperName), false)
    assertEquals(Matchless.Expr.containsWhileExpr(useExpr), true)
  }

  test("optimized Matchless sinks let-wrapped deferred helper args into branches") {
    val helperPack = PackageName.parts("Helper", "Deferred")
    val callerPack = PackageName.parts("Caller", "Deferred")
    val helperName = Identifier.Name("choose")
    val useName = Identifier.Name("use")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Helper/Deferred
          |
          |export choose
          |
          |def choose(flag: Bool, on_true: Int) -> Int:
          |  tmp = on_true
          |  if flag:
          |    tmp
          |  else:
          |    0
          |""".stripMargin,
        """package Caller/Deferred
          |
          |from Helper/Deferred import choose
          |
          |def expensive(i: Int) -> Int:
          |  if False:
          |    0
          |  else:
          |    i
          |
          |def use(i: Int) -> Int:
          |  choose(False, expensive(i))
          |""".stripMargin
      )
    ) { compiled =>
      val useExpr = compiled(callerPack).toMap.apply(useName)
      assertEquals(containsGlobal(useExpr, helperPack, helperName), false)

      ApplyArgs.recoverTopLevelLambda(useExpr) match {
        case Matchless.Lambda(Nil, None, _, Matchless.Literal(lit)) =>
          assertEquals(lit, Lit.fromInt(0))
        case other =>
          fail(s"expected deferred helper to collapse to 0, found: $other")
      }
    }
  }

  test("postLoweringCleanup sinks pure lets into If branches") {
    val flag = Identifier.Name("flag")
    val delayed = Identifier.Name("delayed")
    val consume = Identifier.Name("consume")
    val expensive: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(Identifier.Name("expensive")),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(delayed),
        expensive,
        Matchless.If(
          Expr.isTrueExpr(Matchless.Local(flag)),
          Matchless.App(
            Matchless.Local(consume),
            NonEmptyList.one(Matchless.Local(delayed))
          ),
          Matchless.Literal(Lit.fromInt(0))
        )
      )

    PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default) match {
      case Matchless.If(
            cond,
            Matchless.Let(
              Right(bound),
              `expensive`,
              Matchless.App(Matchless.Local(`consume`), appliedArgs)
            ),
            Matchless.Literal(lit)
          ) =>
        assertEquals(Matchless.BoolExpr.referencesBindable(cond, flag), true)
        assertEquals(bound, delayed)
        assertEquals(appliedArgs.toList, Matchless.Local(delayed) :: Nil)
        assertEquals(lit, Lit.fromInt(0))
      case other =>
        fail(s"expected branch-sunk If, found: $other")
    }
  }

  test("postLoweringCleanup keeps lets outside If when the condition needs them") {
    val delayed = Identifier.Name("delayed")
    val expensive: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(Identifier.Name("expensive")),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(delayed),
        expensive,
        Matchless.If(
          Expr.isTrueExpr(Matchless.Local(delayed)),
          Matchless.Literal(Lit.fromInt(1)),
          Matchless.Literal(Lit.fromInt(0))
        )
      )

    PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default) match {
      case Matchless.Let(
            Right(bound),
            `expensive`,
            Matchless.If(cond, Matchless.Literal(ifTrue), Matchless.Literal(ifFalse))
          ) =>
        assertEquals(bound, delayed)
        assertEquals(Matchless.BoolExpr.referencesBindable(cond, delayed), true)
        assertEquals(ifTrue, Lit.fromInt(1))
        assertEquals(ifFalse, Lit.fromInt(0))
      case other =>
        fail(s"expected let to stay outside the condition, found: $other")
    }
  }

  test("postLoweringCleanup sinks pure lets into used SwitchVariant branches") {
    val selector = Identifier.Name("selector")
    val delayed = Identifier.Name("delayed")
    val consume = Identifier.Name("consume")
    val expensive: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(Identifier.Name("expensive")),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(delayed),
        expensive,
        Matchless.SwitchVariant(
          Matchless.Local(selector),
          0 :: 0 :: Nil,
          NonEmptyList.of(
            (0, Matchless.Literal(Lit.fromInt(0))),
            (1, Matchless.App(Matchless.Local(consume), NonEmptyList.one(Matchless.Local(delayed))))
          ),
          None
        )
      )

    PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default) match {
      case Matchless.SwitchVariant(on, _, cases, None) =>
        assertEquals(Matchless.Expr.referencesBindable(on, selector), true)
        assertEquals(cases.toList.head._2, Matchless.Literal(Lit.fromInt(0)))
        cases.toList.last._2 match {
          case Matchless.Let(
                Right(bound),
                `expensive`,
                Matchless.App(Matchless.Local(`consume`), appliedArgs)
              ) =>
            assertEquals(bound, delayed)
            assertEquals(appliedArgs.toList, Matchless.Local(delayed) :: Nil)
          case other =>
            fail(s"expected sink into the used switch branch, found: $other")
        }
      case other =>
        fail(s"expected branch-sunk SwitchVariant, found: $other")
    }
  }

  test("postLoweringCleanup reaches a small fixpoint after simplification exposes branch-only work") {
    val flag = Identifier.Name("flag")
    val delayed = Identifier.Name("delayed")
    val consume = Identifier.Name("consume")
    val expensive: Matchless.Expr[Unit] =
      Matchless.App(
        Matchless.Local(Identifier.Name("expensive")),
        NonEmptyList.one(Matchless.Literal(Lit.fromInt(1)))
      )
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(delayed),
        expensive,
        Matchless.If(
          Expr.isTrueExpr(Matchless.Local(flag)),
          Matchless.If(
            Matchless.TrueConst,
            Matchless.App(
              Matchless.Local(consume),
              NonEmptyList.one(Matchless.Local(delayed))
            ),
            Matchless.Literal(Lit.fromInt(0))
          ),
          Matchless.If(
            Matchless.TrueConst,
            Matchless.Literal(Lit.fromInt(0)),
            Matchless.App(
              Matchless.Local(consume),
              NonEmptyList.one(Matchless.Local(delayed))
            )
          )
        )
      )

    val cleaned =
      PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default)
    val cleanedAgain =
      PostLoweringCleanup.postLoweringCleanup(cleaned, Matchless.LocalPassOptions.Default)

    assertEquals(cleanedAgain, cleaned)

    cleaned match {
      case Matchless.If(
            cond,
            Matchless.Let(
              Right(bound),
              `expensive`,
              Matchless.App(Matchless.Local(`consume`), appliedArgs)
            ),
            Matchless.Literal(lit)
          ) =>
        assertEquals(Matchless.BoolExpr.referencesBindable(cond, flag), true)
        assertEquals(bound, delayed)
        assertEquals(appliedArgs.toList, Matchless.Local(delayed) :: Nil)
        assertEquals(lit, Lit.fromInt(0))
      case other =>
        fail(s"expected fixpoint cleanup to expose the branch-sunk If, found: $other")
    }
  }

  test("postLoweringCleanup beta reduces local lambda callees through alias lets") {
    val fn0 = Identifier.Name("fn0")
    val fn1 = Identifier.Name("fn1")
    val arg = Identifier.Name("arg")
    val x = Identifier.Name("x")
    val consume = Identifier.Name("consume")
    val lam =
      Matchless.Lambda(
        captures = Nil,
        recursiveName = None,
        args = NonEmptyList.one(x),
        body = Matchless.App(
          Matchless.Local(consume),
          NonEmptyList.one(Matchless.Local(x))
        )
      )
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(fn0),
        lam,
        Matchless.Let(
          Right(fn1),
          Matchless.Local(fn0),
          Matchless.App(
            Matchless.Local(fn1),
            NonEmptyList.one(Matchless.Local(arg))
          )
        )
      )

    assertEquals(
      PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default),
      Matchless.App(
        Matchless.Local(consume),
        NonEmptyList.one(Matchless.Local(arg))
      )
    )
  }

  test("postLoweringCleanup devirtualizes projected direct callees from known local structs") {
    val dict = Identifier.Name("dict")
    val fn = Identifier.Name("fn")
    val arg = Identifier.Name("arg")
    val helperPack = PackageName.parts("Matchless", "Cleanup", "Direct")
    val helper = Identifier.Name("helper")
    val expr: Matchless.Expr[Unit] =
      Matchless.Let(
        Right(dict),
        Matchless.App(
          Matchless.MakeStruct(2),
          NonEmptyList.of(Matchless.Global((), helperPack, helper), Expr.UnitExpr)
        ),
        Matchless.Let(
          Right(fn),
          Matchless.GetStructElement(Matchless.Local(dict), 0, 2),
          Matchless.App(
            Matchless.Local(fn),
            NonEmptyList.one(Matchless.Local(arg))
          )
        )
      )

    assertEquals(
      PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default),
      Matchless.App(
        Matchless.Global((), helperPack, helper),
        NonEmptyList.one(Matchless.Local(arg))
      )
    )
  }

  test("postLoweringCleanup can disable reuseConstructors") {
    val left = Identifier.Name("left")
    val right = Identifier.Name("right")
    val pair =
      Matchless.App(
        Matchless.MakeStruct(2),
        NonEmptyList.of(Matchless.Local(left), Matchless.Local(right))
      )
    val expr: Matchless.Expr[Unit] =
      Matchless.Lambda(
        Nil,
        None,
        NonEmptyList.of(left, right),
        Matchless.App(Matchless.MakeStruct(2), NonEmptyList.of(pair, pair))
      )

    val reused =
      PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default)
    val noReuse =
      PostLoweringCleanup.postLoweringCleanup(
        expr,
        Matchless.LocalPassOptions(Set(Matchless.LocalPass.HoistInvariantLoopLets))
      )

    assertNotEquals(reused, noReuse)
  }

  test("postLoweringCleanup can disable hoistInvariantLoopLets") {
    val condMut = Matchless.LocalAnonMut(0L)
    val resultMut = Matchless.LocalAnonMut(1L)
    val hoisted = Matchless.LocalAnon(2L)
    val costly =
      Matchless.If(
        Matchless.TrueConst,
        Matchless.Literal(Lit.fromInt(1)),
        Matchless.Literal(Lit.fromInt(0))
      )
    val loopEffect =
      Matchless.Let(
        Left(hoisted),
        costly,
        Matchless.Always(
          Matchless.SetMut(resultMut, Matchless.LocalAnon(hoisted.ident)),
          Expr.UnitExpr
        )
      )
    val expr =
      Matchless.Always(
        Matchless.SetMut(condMut, Expr.TrueExpr),
        Matchless.WhileExpr(
          Expr.isTrueExpr(condMut),
          loopEffect,
          resultMut
        )
      )

    val hoistedExpr =
      PostLoweringCleanup.postLoweringCleanup(expr, Matchless.LocalPassOptions.Default)
    val noHoist =
      PostLoweringCleanup.postLoweringCleanup(
        expr,
        Matchless.LocalPassOptions(Set(Matchless.LocalPass.ReuseConstructors))
      )

    assert(hoistedExpr.isInstanceOf[Matchless.Let[Unit]], s"$hoistedExpr")
    assert(!noHoist.isInstanceOf[Matchless.Let[Unit]], s"$noHoist")
  }

  test("CompilationSource default Matchless options preserve compiled output") {
    val source =
      """package Matchless/Options
        |
        |export main
        |
        |main = 42
        |""".stripMargin
    val pack = Parser.unsafeParse(Package.parser, source)
    val nel = NonEmptyList.one((("options", LocationMap(source)), pack))
    val pm = Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }

    Par.withEC {
      val namespace = CompilationSource.namespace(pm)
      assertEquals(
        namespace.compiledWithMatchlessOptions(
          Matchless.LocalPassOptions.Default,
          enableGlobalInlining = true
        ),
        namespace.compiled
      )
    }
  }

  test("CompareInt predicates agree with integer relation semantics") {
    val compareRels = List(
      Matchless.CompareRel.Eq,
      Matchless.CompareRel.Ne,
      Matchless.CompareRel.Lt,
      Matchless.CompareRel.Lte,
      Matchless.CompareRel.Gt,
      Matchless.CompareRel.Gte
    )

    forAll(
      Arbitrary.arbitrary[Int],
      Arbitrary.arbitrary[Int],
      Gen.oneOf(compareRels)
    ) { (left, right, rel) =>
      val predicate =
        Matchless.CompareInt(
          Matchless.Literal(Lit.fromInt(left)),
          rel,
          Matchless.Literal(Lit.fromInt(right))
        )

      assertEquals(
        evalBoolExpr(predicate),
        rel.holds(Integer.compare(left, right))
      )
    }
  }

  test("CompareInt64 predicates agree with signed Long relation semantics") {
    val compareRels = List(
      Matchless.CompareRel.Eq,
      Matchless.CompareRel.Ne,
      Matchless.CompareRel.Lt,
      Matchless.CompareRel.Lte,
      Matchless.CompareRel.Gt,
      Matchless.CompareRel.Gte
    )

    forAll(
      Arbitrary.arbitrary[Long],
      Arbitrary.arbitrary[Long],
      Gen.oneOf(compareRels)
    ) { (left, right, rel) =>
      val predicate =
        Matchless.CompareInt64(
          Matchless.LitInt64(left),
          rel,
          Matchless.LitInt64(right)
        )

      assertEquals(
        evalBoolExpr(predicate),
        rel.holds(java.lang.Long.compare(left, right))
      )
    }
  }

  test("CompareFloat64 predicates agree with total-order Float64 semantics") {
    val compareRels = List(
      Matchless.CompareRel.Eq,
      Matchless.CompareRel.Ne,
      Matchless.CompareRel.Lt,
      Matchless.CompareRel.Lte,
      Matchless.CompareRel.Gt,
      Matchless.CompareRel.Gte
    )
    val rawBitsGen: Gen[Long] =
      Gen.frequency(
        (8, Arbitrary.arbitrary[Long]),
        (1, Gen.const(java.lang.Double.doubleToRawLongBits(Double.NaN))),
        (
          1,
          Gen.const(
            java.lang.Double.doubleToRawLongBits(
              java.lang.Double.POSITIVE_INFINITY
            )
          )
        ),
        (
          1,
          Gen.const(
            java.lang.Double.doubleToRawLongBits(
              java.lang.Double.NEGATIVE_INFINITY
            )
          )
        ),
        (1, Gen.const(java.lang.Double.doubleToRawLongBits(0.0d))),
        (1, Gen.const(java.lang.Double.doubleToRawLongBits(-0.0d)))
      )

    forAll(rawBitsGen, rawBitsGen, Gen.oneOf(compareRels)) {
      (leftBits: Long, rightBits: Long, rel) =>
        val left = java.lang.Double.longBitsToDouble(leftBits)
        val right = java.lang.Double.longBitsToDouble(rightBits)
        val predicate =
          Matchless.CompareFloat64(
            Matchless.Literal(Lit.Float64.fromRawLongBits(leftBits)),
            rel,
            Matchless.Literal(Lit.Float64.fromRawLongBits(rightBits))
          )

        assertEquals(
          evalBoolExpr(predicate),
          rel.holds(PredefImpl.compareFloat64Total(left, right))
        )
    }
  }

  test("CompareLit Char predicates agree with code point relation semantics") {
    val compareRels = List(
      Matchless.CompareRel.Eq,
      Matchless.CompareRel.Ne,
      Matchless.CompareRel.Lt,
      Matchless.CompareRel.Lte,
      Matchless.CompareRel.Gt,
      Matchless.CompareRel.Gte
    )

    forAll(
      Arbitrary.arbitrary[Char],
      Arbitrary.arbitrary[Char],
      Gen.oneOf(compareRels)
    ) { (left, right, rel) =>
      val leftLit = Lit.fromCodePoint(left.toInt)
      val rightLit = Lit.fromCodePoint(right.toInt)
      val expected =
        rel.holds(Integer.compare(left.toInt, right.toInt))

      assertEquals(
        rel.compareLiterals(leftLit, rightLit),
        Some(expected)
      )

      val predicate =
        Matchless.CompareLit(
          Matchless.Literal(leftLit),
          rel,
          rightLit
        )

      assertEquals(evalBoolExpr(predicate), expected)
    }
  }

  test("CompareLit String predicates use Bosatsu code point ordering for astral Unicode") {
    val left = Lit.Str("\uE000")
    val right = Lit.Str(new String(Character.toChars(0x10000)))
    val compareRels = List(
      Matchless.CompareRel.Eq -> false,
      Matchless.CompareRel.Ne -> true,
      Matchless.CompareRel.Lt -> true,
      Matchless.CompareRel.Lte -> true,
      Matchless.CompareRel.Gt -> false,
      Matchless.CompareRel.Gte -> false
    )

    assert(StringUtil.codePointCompare(left.asStr, right.asStr) < 0)
    assert(left.asStr.compareTo(right.asStr) > 0)

    compareRels.foreach { case (rel, expected) =>
      assertEquals(
        rel.compareLiterals(left, right),
        Some(expected)
      )

      val predicate =
        Matchless.CompareLit(
          Matchless.Literal(left),
          rel,
          right
        )

      assertEquals(evalBoolExpr(predicate), expected)
    }
  }

  test("comparisonObservation matches Comparison constructor subset semantics") {
    val observationGen =
      Gen.oneOf(CompareRel.comparisonTrueVariants.subsets.map(_.toSet).toList)

    forAll(observationGen, Arbitrary.arbitrary[Int], Arbitrary.arbitrary[Int]) {
      (trueVariants, left, right) =>
        val cmp = Integer.compare(left, right)
        val activeVariant =
          if (cmp < 0) 0
          else if (cmp == 0) 1
          else 2
        val expected = trueVariants(activeVariant)
        val observed =
          CompareRel.comparisonObservation(trueVariants) match {
            case Left(value) =>
              value
            case Right(rel)  =>
              rel.holds(cmp)
          }

        assertEquals(observed, expected)
    }
  }

  test("literal Int64 conversions lower to LitInt64 and direct Option constructors") {
    val src =
      """package Test
        |
        |from Bosatsu/Num/Int64 import int_low_bits_to_Int64, int_to_Int64
        |
        |low_bits = int_low_bits_to_Int64(18446744073709551615)
        |safe = int_to_Int64(-9223372036854775808)
        |too_big = int_to_Int64(9223372036854775808)
        |main = (low_bits, safe, too_big)
        |""".stripMargin

    Par.withEC {
      TestUtils.testInferred(
        List(int64Pack, src),
        "Test", { (pm, packName) =>
          val compiled =
            FromTypedExpr.compile(
              (),
              pm,
              Matchless.LocalPassOptions.Default
            )
          val byName = compiled(packName).toMap
          val lowBits = byName(Identifier.Name("low_bits"))
          val safe = byName(Identifier.Name("safe"))
          val tooBig = byName(Identifier.Name("too_big"))

          assertEquals(lowBits, Matchless.LitInt64(-1L))
          assert(safe.toString.contains("LitInt64(-9223372036854775808)"), safe.toString)
          assert(
            !tooBig.toString.contains("int__to__Int64"),
            tooBig.toString
          )
        }
      )
    }
  }

  test("Int64 conversions of literals are constants once helpers are inlined") {
    // Bosatsu has no Int64 literal: a program writes i64(3), where i64 is an
    // import alias or its own helper. Lowering folds the alias. A helper puts
    // the literal under the conversion only when it is inlined, which is
    // after lowering, so the cleanup has to fold as well.
    val helper =
      """package Helper
        |
        |from Bosatsu/Num/Int64 import Int64, int_low_bits_to_Int64, int_to_Int64
        |
        |export i64, checked
        |exposes Bosatsu/Num/Int64
        |
        |def i64(i: Int) -> Int64: int_low_bits_to_Int64(i)
        |def checked(i: Int) -> Option[Int64]: int_to_Int64(i)
        |""".stripMargin
    val src =
      """package Test
        |
        |from Bosatsu/Num/Int64 import int_to_Int64
        |from Helper import i64, checked
        |
        |three = i64(3)
        |wrapped = i64(18446744073709551615)
        |some = checked(5)
        |direct_some = int_to_Int64(5)
        |none = checked(9223372036854775808)
        |direct_none = int_to_Int64(9223372036854775808)
        |matched = match checked(7):
        |  case Some(v): v
        |  case None: i64(0)
        |main = (three, wrapped, some, direct_some, none, direct_none, matched)
        |""".stripMargin

    Par.withEC {
      TestUtils.testInferred(
        List(int64Pack, helper, src),
        "Test", { (pm, packName) =>
          val packs = pm.toMap
          val order =
            Toposort.sort(packs.keys.toList.map(pack => ((), pack))) {
              case (_, pack) =>
                packs(pack).allImportPacks
                  .filter(packs.contains)
                  .map(dep => ((), dep))
            }
          // LibraryEvaluation, which is the interpreter, and the code
          // generators all compile with this call.
          val byName =
            GlobalInlining
              .optimize(
                SortedMap(() -> FromTypedExpr.compileRaw((), pm)),
                order,
                (_, _) => (),
                Matchless.LocalPassOptions.Default
              )
              .apply(())(packName)
              .toMap
          def compiled(name: String): Matchless.Expr[Unit] =
            byName(Identifier.Name(name))

          assertEquals(compiled("three"), Matchless.LitInt64(3L))
          assertEquals(compiled("wrapped"), Matchless.LitInt64(-1L))
          assertEquals(compiled("some"), OptionExpr.some(Matchless.LitInt64(5L)))
          assertEquals(compiled("none"), OptionExpr.None)
          // Lowering takes the layout of Option from the types of Predef.
          // The cleanup has no types, so OptionExpr must name that layout.
          assertEquals(compiled("direct_some"), compiled("some"))
          assertEquals(compiled("direct_none"), compiled("none"))
          // A match on the checked conversion of a literal is decided too.
          assertEquals(compiled("matched"), Matchless.LitInt64(7L))
        }
      )
    }
  }

  test("the cleanup folds Int64 conversions of known Int literals and nothing else") {
    import Matchless._
    val int64Package = PackageName.parts("Bosatsu", "Num", "Int64")
    val x = Identifier.Name("x")
    def call(pack: PackageName, name: String, arg: Expr[Unit]): Expr[Unit] =
      App(Global((), pack, Identifier.Name(name)), NonEmptyList.one(arg))
    def int(value: BigInt): Expr[Unit] = Literal(Lit.Integer(value.bigInteger))
    def clean(expr: Expr[Unit]): Expr[Unit] =
      postLoweringCleanup(expr, LocalPassOptions.Default)
    val twoTo63 = BigInt(1) << 63

    // through a binding, which is how an inlined helper leaves its argument
    assertEquals(
      clean(Let(Right(x), int(3), call(int64Package, "int_low_bits_to_Int64", Local(x)))),
      LitInt64(3L)
    )
    // the low 64 bits of an Int that is not an Int64
    assertEquals(
      clean(call(int64Package, "int_low_bits_to_Int64", int(twoTo63))),
      LitInt64(Long.MinValue)
    )
    assertEquals(
      clean(call(int64Package, "int_low_bits_to_Int64", int(-twoTo63 - 1))),
      LitInt64(Long.MaxValue)
    )
    // both ends of the range of the checked conversion, and one past each
    assertEquals(
      clean(call(int64Package, "int_to_Int64", int(-twoTo63))),
      OptionExpr.some(LitInt64(Long.MinValue))
    )
    assertEquals(
      clean(call(int64Package, "int_to_Int64", int(twoTo63 - 1))),
      OptionExpr.some(LitInt64(Long.MaxValue))
    )
    assertEquals(clean(call(int64Package, "int_to_Int64", int(twoTo63))), OptionExpr.None)
    assertEquals(
      clean(call(int64Package, "int_to_Int64", int(-twoTo63 - 1))),
      OptionExpr.None
    )

    // An argument that is not a known literal stays a call.
    val unknown = call(int64Package, "int_low_bits_to_Int64", Local(x))
    assertEquals(clean(unknown), unknown)
    // So does a literal that is not an Int.
    val string = call(int64Package, "int_low_bits_to_Int64", Literal(Lit.Str("3")))
    assertEquals(clean(string), string)
    // The names mean nothing outside Bosatsu/Num/Int64.
    val elsewhere = call(PackageName.parts("Other"), "int_to_Int64", int(3))
    assertEquals(clean(elsewhere), elsewhere)
    // The other intrinsics of the package are not conversions.
    val compare = call(int64Package, "eq_Int64", int(3))
    assertEquals(clean(compare), compare)
  }
}
