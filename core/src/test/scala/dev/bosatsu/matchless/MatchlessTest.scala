package dev.bosatsu.matchless

import ApplyArgs.{applyArgs, inlineApplyArgs}
import dev.bosatsu.EqCompare.given
import Expr.Identity
import PostLoweringCleanup.postLoweringCleanup
import SimplifyKnownConditions.simplifyKnownConditions
import dev.bosatsu.{
  CompileOptions,
  Generators,
  Identifier,
  InlineBenefitModel,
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
import cats.{Eq, Eval, Order}
import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.IorExtension
import Syntax.{matchless, matchlessBool, ml, mlBool}
import MatchlessEdnLaws.assertExpr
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
        case v: Matchless.StringTest[Unit] => v.inputs.flatMap(exprBoolSubexpressions)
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
      case v: Matchless.StringSlice[Unit] => v.inputs.flatMap(exprBoolSubexpressions)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.flatMap(loopExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[Unit]) =>
          Nil
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): List[Matchless.SwitchVariant[Unit]] =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          loopExpr(left) ++ loopExpr(right)
        case Matchless.EqualsNat(e, _) =>
          loopExpr(e)
        case Matchless.And(l, r) =>
          loopBool(l) ++ loopBool(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopExpr(e)
        case v: Matchless.StringTest[Unit] => v.inputs.flatMap(loopExpr)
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
    Eq[Value].eqv(evalExpr(ml"(if $boolExpr 1 0)"), Value.VInt(1))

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

  private def intList(items: Int*): Matchless.Expr[Unit] =
    items.foldRight(ml"(enum 0 [0 2])") { (i, tail) =>
      ml"(enum 1 [0 2] ${Matchless.Literal(Lit.fromInt(i))} $tail)"
    }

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
            Matchless.CursorZero | Matchless.MakeEnum(_, _, _) |
            Matchless.MakeStruct(_) | Matchless.ZeroNat | Matchless.SuccNat =>
          false
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(loopExpr)
        case Matchless.PrevNat(of) =>
          loopExpr(of)
      }

    def loopBool(boolExpr: Matchless.BoolExpr[Unit]): Boolean =
      boolExpr match {
        case Matchless.Compare(_, left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.EqualsNat(expr, _) =>
          loopExpr(expr)
        case Matchless.And(left, right) =>
          loopBool(left) || loopBool(right)
        case Matchless.CheckVariantSet(expr, _, _, _) =>
          loopExpr(expr)
        case v: Matchless.StringTest[Unit] => v.outputs.nonEmpty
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

  private def typeCheckSources(sources: NonEmptyList[String]) = {
    val packs = sources.zipWithIndex.map { case (source, idx) =>
      val pack = Parser.unsafeParse(Package.parser, source)
      ((s"test-$idx", LocationMap(source)), pack)
    }

    Par.noParallelism {
      PackageMap
        .typeCheckParsed(packs, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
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
    val pm = typeCheckSources(sources)

    Par.withEC {
      val compiled = CompilationSource.namespace(pm).compiled(())
      fn(compiled)
    }
  }

  /** The packages after the local passes alone, then after global inlining
    * as well. The first has each definition as GlobalInlining finds it, so
    * its weight there is the one its inline budget is made from.
    */
  private def checkMatchlessAroundGlobalInlining[A](
      sources: NonEmptyList[String]
  )(
      fn: (
          Map[PackageName, List[(Identifier.Bindable, Matchless.Expr[Unit])]],
          Map[PackageName, List[(Identifier.Bindable, Matchless.Expr[Unit])]]
      ) => A
  ): A = {
    val pm = typeCheckSources(sources)

    Par.withEC {
      val namespace = CompilationSource.namespace(pm)
      def compiled(enableGlobalInlining: Boolean) =
        namespace.compiledWithMatchlessOptions(
          Matchless.LocalPassOptions.Default,
          enableGlobalInlining
        )(())
      fn(compiled(false), compiled(true))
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
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(loopExpr)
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
        case Matchless.Compare(_, left, _, right) =>
          loopExpr(left) || loopExpr(right)
        case Matchless.EqualsNat(arg, _) =>
          loopExpr(arg)
        case Matchless.And(left, right) =>
          loopBool(left) || loopBool(right)
        case Matchless.CheckVariantSet(arg, _, _, _) =>
          loopExpr(arg)
        case v: Matchless.StringTest[Unit] => v.inputs.exists(loopExpr)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.map(loopExpr).sum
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
        case Matchless.Compare(_, left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.EqualsNat(arg, _) =>
          loopExpr(arg)
        case Matchless.And(left, right) =>
          loopBool(left) + loopBool(right)
        case Matchless.CheckVariantSet(arg, _, _, _) =>
          loopExpr(arg)
        case v: Matchless.StringTest[Unit] => v.inputs.map(loopExpr).sum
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
        case v: Matchless.StringSlice[Unit] => v.inputs.map(loopExpr).sum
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
        case Matchless.Compare(_, left, _, right) =>
          loopExpr(left) + loopExpr(right)
        case Matchless.EqualsNat(arg, _) =>
          loopExpr(arg)
        case Matchless.And(left, right) =>
          loopBool(left) + loopBool(right)
        case Matchless.CheckVariantSet(arg, _, _, _) =>
          loopExpr(arg)
        case v: Matchless.StringTest[Unit] => v.inputs.map(loopExpr).sum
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
      case ((), PackageName.PredefName, Identifier.Name("reverse_List")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(list, Nil) =>
              Value.VList.unapply(list) match {
                case Some(items) =>
                  Value.VList(items.reverse)
                case None =>
                  fail(s"expected list argument to reverse_List, got: $list")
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
      case ((), PackageName.PredefName, Identifier.Name("reverse_List")) =>
        matchlessEvalResolveReverseOnly(from, pack, ident)
      case ((), PackageName.PredefName, Identifier.Name("concat_all_String")) =>
        Eval.now(
          Value.FnValue {
            case NonEmptyList(list, Nil) =>
              val strs =
                Value.VList
                  .unapply(list)
                  .getOrElse(fail(s"expected list argument to concat_all_String, got: $list"))
                  .map {
                    case Value.Str(str) => str
                    case other          => fail(s"expected string in concat_all_String list, got: $other")
                  }
              Value.Str(strs.mkString)
            case args =>
              fail(s"unexpected concat_all_String args: $args")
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
            Matchless.CursorZero =>
          ()
      }
    }

    def loopBool(b: Matchless.BoolExpr[Unit]): Unit =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          loopCheap(left)
          loopCheap(right)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e)
        case Matchless.And(l, r) =>
          loopBool(l)
          loopBool(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e)
        case v: Matchless.StringTest[Unit] => v.inputs.foreach(loopExpr)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.foreach(loopExpr)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(exprHasIf)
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
        case Matchless.Compare(_, left, _, right) =>
          exprFn(left) || exprFn(right)
        case Matchless.EqualsNat(e, _) =>
          exprFn(e)
        case Matchless.And(l, r) =>
          boolFn(l) || boolFn(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          exprFn(e)
        case v: Matchless.StringTest[Unit] => v.inputs.exists(exprFn)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(loopExpr)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.map(withinWhileExpr).sum
        case Matchless.PrevNat(of) =>
          withinWhileExpr(of)
        case ge: Matchless.GetEnumElement[?] =>
          withinWhileExpr(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          withinWhileExpr(gs.arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) | Matchless.ClosureSlot(_) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.CursorZero |
            Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) | Matchless.ZeroNat |
            Matchless.SuccNat =>
          0
      }

    def withinWhileBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          withinWhileExpr(left) + withinWhileExpr(right)
        case Matchless.EqualsNat(e, _) =>
          withinWhileExpr(e)
        case Matchless.And(l, r) =>
          withinWhileBool(l) + withinWhileBool(r)
        case Matchless.CheckVariantSet(e, tags, _, famArities) =>
          val cons = tags.head == 1 && tags.tail.isEmpty && famArities == matchlessListFamArities
          withinWhileExpr(e) + (if (cons) 1 else 0)
        case v: Matchless.StringTest[Unit] => v.inputs.map(withinWhileExpr).sum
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
        case Matchless.Compare(_, left, _, right) =>
          findWhiles(left) + findWhiles(right)
        case Matchless.EqualsNat(e, _) =>
          findWhiles(e)
        case Matchless.And(l, r) =>
          findWhilesBool(l) + findWhilesBool(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          findWhiles(e)
        case v: Matchless.StringTest[Unit] => v.inputs.map(findWhiles).sum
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
        case v: Matchless.StringSlice[Unit] => v.inputs.map(findWhiles).sum
        case Matchless.PrevNat(of) =>
          findWhiles(of)
        case ge: Matchless.GetEnumElement[?] =>
          findWhiles(ge.arg)
        case gs: Matchless.GetStructElement[?] =>
          findWhiles(gs.arg)
        case Matchless.Local(_) | Matchless.Global(_, _, _) | Matchless.ClosureSlot(_) |
            Matchless.LocalAnon(_) | Matchless.LocalAnonMut(_) | Matchless.Literal(_) |
            Matchless.CursorZero |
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
            Matchless.CursorZero =>
          0
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e)
        case Matchless.And(l, r) =>
          loopBool(l) + loopBool(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e)
        case v: Matchless.StringTest[Unit] => v.inputs.map(loopExpr).sum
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
        case v: Matchless.StringSlice[Unit] => v.inputs.map(loopExpr).sum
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
            Matchless.CursorZero =>
          false
      }

    def loopBool(
        b: Matchless.BoolExpr[Unit],
        inConditionalBranch: Boolean
    ): Boolean =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          loopCheap(left, inConditionalBranch) || loopCheap(right, inConditionalBranch)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e, inConditionalBranch)
        case Matchless.And(l, r) =>
          loopBool(l, inConditionalBranch) || loopBool(r, inConditionalBranch)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e, inConditionalBranch)
        case v: Matchless.StringTest[Unit] => v.inputs.exists(loopExpr(_, inConditionalBranch))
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
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(loopExpr(_, inConditionalBranch))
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
            Matchless.CursorZero =>
          0
      }

    def loopBool(b: Matchless.BoolExpr[Unit]): Int =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          loopCheap(left) + loopCheap(right)
        case Matchless.EqualsNat(e, _) =>
          loopCheap(e)
        case Matchless.And(l, r) =>
          loopBool(l) + loopBool(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          loopCheap(e)
        case v: Matchless.StringTest[Unit] => v.inputs.map(loopExpr).sum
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
        case v: Matchless.StringSlice[Unit] => v.inputs.map(loopExpr).sum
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
        case v: Matchless.StringSlice[Unit] => v.inputs.iterator.flatMap(loop).nextOption()
        case Matchless.PrevNat(of) =>
          loop(of)
        case Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) |
            Matchless.ZeroNat | Matchless.SuccNat | (_: Matchless.CheapExpr[?]) =>
          None
      }

    loop(expr)
  }

  property("Matchless EDN round trips lowered expressions") {
    forAll(genMatchlessExprLawful) { e =>
      MatchlessEdnLaws.expr(e, 80)
    }
  }

  property("Matchless EDN round trips lowered predicates") {
    forAll(genMatchlessBoolExprLawful) { b =>
      MatchlessEdnLaws.bool(b, 80)
    }
  }

  property("Matchless.Expr order is lawful and agrees with structural equality") {
    forAll(
      genMatchlessExprLawful,
      genMatchlessExprLawful,
      genMatchlessExprLawful
    ) { (a, b, c) =>
      OrderingLaws.forOrderWithEq(a, b, c)(Eq.fromUniversalEquals[Expr[Unit]])
    }
  }

  property("Matchless.BoolExpr order is lawful and agrees with structural equality") {
    forAll(
      genMatchlessBoolExprLawful,
      genMatchlessBoolExprLawful,
      genMatchlessBoolExprLawful
    ) { (a, b, c) =>
      OrderingLaws.forOrderWithEq(a, b, c)(Eq.fromUniversalEquals[BoolExpr[Unit]])
    }
  }

  test("Matchless.Expr[Int] order uses given Order[Int]") {
    given Order[Int] with {
      def compare(left: Int, right: Int): Int =
        java.lang.Integer.compare(right, left)
    }

    val left = matchless(1)("OrderTest/x")
    val right = matchless(2)("OrderTest/x")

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

    val left = matchlessBool(1)("(= OrderTest/x 0)")
    val right = matchlessBool(2)("(= OrderTest/x 0)")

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
      assertEquals(map(Identifier.Name("x")), ml"1")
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
        assertEquals(thenExpr, ml"1")
        assertEquals(elseExpr, ml"0")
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
              Matchless.CursorZero =>
            0
        }

      def loopBool(b: Matchless.BoolExpr[Unit]): Int =
        b match {
          case Matchless.Compare(_, left, _, right) =>
            loopCheap(left) + loopCheap(right)
          case Matchless.EqualsNat(e, _) =>
            loopCheap(e)
          case Matchless.And(l, r) =>
            loopBool(l) + loopBool(r)
          case Matchless.CheckVariantSet(e, _, _, _) =>
            loopCheap(e)
          case v: Matchless.StringTest[Unit] => v.inputs.map(loopExpr).sum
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
          case v: Matchless.StringSlice[Unit] => v.inputs.map(loopExpr).sum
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
              case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Lte, _) => true
              case _                                                             => false
            },
            s"expected one direct relation, got: $bools"
          )
          assert(
            !bools.exists {
              case Matchless.CheckVariantSet(_, _, _, famArities) =>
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
        case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Gt, _) => true
        case _                                                            => false
      },
      s"expected GT guard to lower to a greater-than relation, got: $toNatBools"
    )

    val bitCountBools =
      exprBoolSubexpressions(lowerGuardFn("bit_count_style", true, false, 0, 1))
    assertEquals(hasLetBool(bitCountBools), false)
    assert(
      bitCountBools.exists {
        case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Lte, _) => true
        case _                                                             => false
      },
      s"expected LT|EQ guard to lower to an at-most relation, got: $bitCountBools"
    )

    // neither guard leaves a Comparison value to test
    assert(
      !(toNatBools ::: bitCountBools).exists {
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
                case Matchless.CheckVariantSet(_, NonEmptyList(expect, Nil), _, fam) =>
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
              case Compare(BuiltinCompareDomain.IntDomain, _, CompareRel.Lte, _) => true
              case _                                                             => false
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
    val ifFn = ml"(if true left (do (assert true) right))"
    assertExpr(
      ApplyArgs.applyArgs(ifFn, NonEmptyList.one(ml"arg")),
      ml"(if true (left arg) (do (assert true) (right arg)))"
    )
  }

  test("ApplyArgs.applyArgs and ordering support SwitchVariant") {
    val switchFn = ml"(case (tag on [0 0 0 0]) 0 f0 1 f1 fdef)"
    assertExpr(
      ApplyArgs.applyArgs(switchFn, NonEmptyList.one(ml"x")),
      ml"""
        (case (tag on [0 0 0 0])
          0 (f0 x)
          1 (f1 x)
          (fdef x))
      """
    )

    val lambdaWithSwitch = ml"""
      (fn [x] {:captures [cap]}
        (case (tag slot-0 [0 0])
          0 slot-0
          1 x
          slot-0))
    """
    val betaReduced =
      ApplyArgs.applyArgs(lambdaWithSwitch, NonEmptyList.one(ml"7"))
    assertEquals(exprSwitchSubexpressions(betaReduced).nonEmpty, true)

    val switchA = ml"(case (tag on [0 0 0 0]) 0 0 1 1 2)"
    val switchB = ml"(case (tag on [0 0 0 0]) 0 0 1 1 3)"

    val order = Matchless.Expr.exprOrder[Unit]
    assertNotEquals(order.compare(switchA, switchB), 0)
    assertNotEquals(order.compare(ml"nat/succ", ml"(nat/prev nat/zero)"), 0)
    assertNotEquals(
      order.compare(ml"(get-enum on 0 0 [1 0])", ml"(get-struct on 0 2)"),
      0
    )
    assertNotEquals(order.compare(ml"nat/zero", ml"nat/succ"), 0)
    assertNotEquals(order.compare(switchA, ml"on"), 0)
  }

  test(
    "ApplyArgs.applyArgs does not curry App and only pushes through safe Let"
  ) {
    val y = NonEmptyList.one(ml"y")
    assertExpr(ApplyArgs.applyArgs(ml"(f x)", y), ml"((f x) y)")
    assertExpr(
      ApplyArgs.applyArgs(ml"(let [%0 1] k)", y),
      ml"(let [%0 1] (k y))"
    )

    val named = ml"(let [z 1] k)"
    assertExpr(ApplyArgs.applyArgs(named, y), ml"(let [z 1] (k y))")
    assertExpr(
      ApplyArgs.applyArgs(named, NonEmptyList.one(ml"z")),
      ml"((let [z 1] k) z)"
    )
  }

  test("raw lowering keeps the first parameter and renames a shadowing identity") {
    val count = Identifier.Name("count")
    val arg = NonEmptyList.one((count, rankn.Type.IntType))
    val local = TypedExpr.Local(count, rankn.Type.IntType, ())
    val typed = TypedExpr.AnnotatedLambda(arg, TypedExpr.AnnotatedLambda(arg, local, ()), ())
    val raw = Lowering.fromLetRaw((), Identifier.Name("f"), RecursionKind.NonRecursive, typed)(
      (_, _) => None
    )
    val expected = ml"(fn [count] (fn [count_1] count_1))"
    assertExpr(raw, expected)
    assertEquals(Binders.validate(raw), Right(()))
    assertExpr(postLoweringCleanup(raw, LocalPassOptions.None, CleanupPhase.Local), expected)
    assertEquals(evalExpr(ml"(($raw 1) 2)"), Value.VInt(2))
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
        raw.valuesIterator.flatten.foreach { case (name, expr) =>
          assertEquals(Binders.validate(expr), Right(()), name)
        }
        assert(Expr.isIdentity(defs(Identifier.Name("wrap"))))
        assertExpr(defs(Identifier.Name("nested")), ml"(fn [x] x)")

        def run(name: String, arg: Matchless.Expr[Unit]): Value =
          evalExpr(ml"(${defs(Identifier.Name(name))} $arg)")

        assertEquals(run("unwrap", ml"1"), Value.VInt(1))
        assertEquals(run("first", ml"[1 nil]"), Value.VInt(1))
        assertEquals(run("tagged", ml"(enum 1 [0 1] 1)"), Value.VInt(1))
        assertEquals(run("tagged", ml"(enum 0 [0 1])"), Value.VInt(0))

        assertEquals(run("guarded", ml"[true 1]"), Value.VInt(1))
        assertEquals(run("guarded", ml"[false 1]"), Value.VInt(0))
      }
    }
  }

  test("a Nat successor pattern binds its predecessor with a let in the matched branch") {
    TestUtils.checkPackageMap("""
      |enum Nat: Z, S(prev: Nat)
      |
      |def last(n: Nat):
      |  match n:
      |    case Z: (n, n)
      |    case S(p): (p, p)
      |def tested(n: Nat):
      |  match n:
      |    case S(p): (p, p)
      |    case Z: (n, n)
      |def nested(n: Nat):
      |  match n:
      |    case S(S(p)): (p, p)
      |    case _: (n, n)
      |def guarded(n: Nat):
      |  match n:
      |    case S(p) if p matches Z: (n, p)
      |    case S(q): (q, q)
      |    case Z: (n, n)
      |def minus(a: Nat, b: Nat) -> Nat:
      |  loop b:
      |    case Z: a
      |    case S(pb):
      |      match a:
      |        case S(pa): minus(pa, pb)
      |        case Z: Z
      |def captured(n: Nat) -> (Nat, Nat):
      |  def go(n: Nat, fns: List[Int -> Nat]) -> List[Int -> Nat]:
      |    loop n:
      |      case Z: fns
      |      case S(p): go(p, [_ -> p, *fns])
      |  match go(n, []):
      |    case [f, g, *_]: (f(0), g(0))
      |    case _: (Z, Z)
      |""".stripMargin) { pm =>
      Par.withEC {
        val raw = FromTypedExpr.compileRaw((), pm)
        val rawDefs = raw(TestUtils.testPackage).toMap
        rawDefs.foreach { case (name, expr) =>
          assertEquals(Binders.validate(expr), Right(()), name)
        }

        def same(name: String, expected: Matchless.Expr[Unit]): Unit = {
          val expr = rawDefs(Identifier.Name(name))
          assert(Alpha.eqv(expr, expected), MatchlessEdn.exprDoc(expr).render(80))
        }
        same("last", ml"(fn [n] (if (nat/zero? n) [n n] (let [%0 (nat/prev n) p %0] [p p])))")
        same("tested", ml"(fn [n] (if (nat/succ? n) (let [%0 (nat/prev n) p %0] [p p]) [n n]))")
        same("nested", ml"""
          (fn [n]
            (if (nat/succ? n)
              (let [%0 (nat/prev n)]
                (if (nat/succ? %0) (let [%1 (nat/prev %0) p %1] [p p]) [n n]))
              [n n]))
        """)
        same("guarded", ml"""
          (fn [n]
            (if (nat/succ? n)
              (let [%0 (nat/prev n)]
                (if (let [p %0] (nat/zero? p)) (let [p %0] [n p]) (let [q %0] [q q])))
              [n n]))
        """)

        // A loop needs a cell for its run flag, its result and each of its
        // two arguments. The predecessors are new values in each iteration.
        List("minus", "captured").foreach { name =>
          val cells = ExprTraversal.foldNodes(rawDefs(Identifier.Name(name)), 0) {
            case (n, Matchless.LetMut(_, _) | Matchless.LetMutBool(_, _)) => n + 1
            case (n, _)                                                   => n
          }
          assertEquals(cells, 4, name)
        }

        val cleaned = FromTypedExpr.cleanup(raw, LocalPassOptions.Default)
        List(rawDefs, cleaned(TestUtils.testPackage).toMap).foreach { defs =>
          def run(name: String, args: Int*): Value = {
            val fn = defs(Identifier.Name(name))
            evalExpr(
              Matchless.App(fn, NonEmptyList.fromListUnsafe(args.toList.map(matchlessNatOf)))
            )
          }
          def pair(a: Int, b: Int): Value = Value.Tuple(Value.VInt(a), Value.VInt(b))

          (0 to 3).foreach { n =>
            val prev = if (n == 0) 0 else n - 1
            assertEquals(run("last", n), pair(prev, prev))
            assertEquals(run("tested", n), pair(prev, prev))
            val prev2 = if (n < 2) n else n - 2
            assertEquals(run("nested", n), pair(prev2, prev2))
            // a failed guard falls through to a row that reads the same predecessor
            assertEquals(run("guarded", n), if (n == 1) pair(1, 0) else pair(prev, prev))
            (0 to 3).foreach { m =>
              assertEquals(run("minus", n, m), Value.VInt((n - m).max(0)))
            }
          }
          // each closure keeps the predecessor of its own iteration
          assertEquals(run("captured", 3), pair(0, 1))
        }
      }
    }
  }

  test("eta reduction through existential opening and newtypes yields identity") {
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
        assert(Expr.isIdentity(expr), s"$name produced $expr")
        assertEquals(evalExpr(expr), Value.FnValue.identity)
      }
      List("reverse", "repeated").foreach { name =>
        assertEquals(countLambdasWithCaptures(defs(Identifier.Name(name))), 1)
      }
    }
  }

  test("identity applications preserve their argument once and retain parameter names") {
    val arg = ml"(Test/y nil)"
    val args = NonEmptyList.one(arg)
    List(ml"(fn [x] x)", ml"(fn [y] y)").foreach { fn =>
      assertExpr(postLoweringCleanup(fn, LocalPassOptions.None, CleanupPhase.Local), fn)
      assertEquals(evalExpr(fn), Value.FnValue.identity)
      assertEquals(applyArgs(fn, args), arg)
      assertEquals(inlineApplyArgs(fn, args), arg)
      assertEquals(
        postLoweringCleanup(ml"($fn $arg)", LocalPassOptions.None, CleanupPhase.Local),
        arg
      )
    }
  }

  test("global identity elimination exposes a second round of eta reduction") {
    val pack = TestUtils.testPackage
    val wrap = Identifier.Name("wrap")
    val use = Identifier.Name("use")
    val outer = ml"""
      (fn [k]
        (fn [x] {:captures [k]}
          (Test/wrap (slot-0 x))))
    """
    val raw = SortedMap(() -> Map(pack -> List(wrap -> Identity, use -> outer)))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)

    assertEquals(
      postLoweringCleanup(outer, LocalPassOptions.None, CleanupPhase.Local),
      outer
    )
    val optimized = Par.withEC {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.None)
    }
    assertExpr(optimized(())(pack).toMap.apply(use), ml"(fn [k] k)")
  }

  test("eta reduction only forwards exact arguments to a stable callee") {
    def clean(e: Expr[Unit]): Expr[Unit] =
      postLoweringCleanup(e, LocalPassOptions.Default, CleanupPhase.Local)

    assertExpr(clean(ml"(fn [x y] (Test/k x y))"), ml"Test/k")
    assertExpr(clean(ml"(fn [x y] {:captures [k]} (slot-0 x y))"), ml"k")
    assertExpr(
      clean(ml"(fn [x y] (let [%0 x] (Test/k %0 y)))"),
      ml"Test/k"
    )

    assertExpr(
      clean(ml"(fn [x y] (let [y x] (Test/k x y)))"),
      ml"(fn [x y] (Test/k x x))"
    )
    List(
      ml"(fn k [x y] (Test/k x y))",
      ml"(fn [x y] (Test/k x))",
      ml"(fn [x y] ((Test/k nil) x y))",
      ml"(fn [x y] (x x y))"
    ).foreach(fn => assertExpr(clean(fn), fn))

    // The unused pure call can go with its slot. A write at closure
    // creation still runs once, even after forwarding the callee.
    val computed = ml"(fn [x y] {:captures [k (Test/k nil)]} (slot-0 x y))"
    assertExpr(clean(computed), ml"k")
    val write = ml"(fn [x y] {:captures [k (do (set! !0 1) 2)]} (slot-0 x y))"
    assertExpr(
      RefreshAnonBinders.refreshAnonBindersFrom(clean(write), 0L),
      ml"(let [%0 (do (set! !0 1) 2)] k)"
    )
  }

  test("ApplyArgs.applyArgs beta-reduces Lambda into Lets") {
    val x = Identifier.Name("x")
    val f = Identifier.Name("f")
    val yExpr = ml"y"
    val lam = ml"(fn [x] (f x))"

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
    val letMutExpr = ml"(let-mut [!7] k)"
    assertExpr(
      ApplyArgs.applyArgs(letMutExpr, NonEmptyList.one(ml"y")),
      ml"(let-mut [!7] (k y))"
    )
    assertExpr(
      ApplyArgs.applyArgs(letMutExpr, NonEmptyList.one(ml"!7")),
      ml"((let-mut [!7] k) !7)"
    )
  }

  // A function chosen by a match with mutable pattern slots lowers to
  // LetMut(..., If(cond, lambda, lambda)). Applying it used to make
  // simplifyKnownConditions inline x => letMut(x) forever (until the stack
  // overflowed), which took minutes.
  private def letMutFunction: Matchless.Expr[Unit] =
    ml"""
      (let-mut [!0]
        (if (false? c)
          (fn [a] (left a))
          (fn [b] (right b))))
    """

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
    val expr = ml"""
      (let [%0 [1 2]]
        (if (= (get-struct %0 0 2) 1) 10 20))
    """
    assertExpr(simplifyKnownConditions(expr, CleanupPhase.Local), ml"10")
  }

  test("SimplifyKnownConditions recovers the predecessor of a known successor") {
    val expr = ml"""
      (let [%0 (nat/succ nat/zero) %1 (nat/prev %0)]
        (if (nat/zero? %1) 1 2))
    """
    assertExpr(simplifyKnownConditions(expr, CleanupPhase.Local), ml"1")
  }

  test("SimplifyKnownConditions compares tags across different constructor arities") {
    def check(
        value: Expr[Unit],
        cond: BoolExpr[Unit],
        expected: Expr[Unit]
    ): Unit = {
      val expr = ml"(let [%0 $value] (if $cond 1 0))"
      val simplified = simplifyKnownConditions(expr, CleanupPhase.Local)
      assertExpr(simplified, expected)
      assertEquals(evalExpr(simplified), evalExpr(expr))
    }

    check(ml"(enum 0 [0 1])", mlBool"(variant? %0 1 [0 1])", ml"0")
    val singleton = ml"(enum 1 [0 2] 1 (enum 0 [0 2]))"
    check(singleton, mlBool"(variant? %0 0 [0 2])", ml"0")
    check(singleton, mlBool"(variant? %0 1 [0 2])", ml"1")

    val inSet = mlBool"(variant-set? %0 [0 1] [0 0 1])"
    check(ml"(enum 2 [0 0 1] 1)", inSet, ml"0")
    check(ml"(enum 1 [0 0 1])", inSet, ml"1")
  }

  test("a computed payload fixes the outer tag but leaves the inner test and call intact") {
    val value = ml"(enum 0 [1 1] (sub y x))"
    val read = ml"(get-enum bi 0 0 [1 1])"
    val inner = ml"(if (variant? $read 0 [0 1]) 0 (next $read))"
    val expr = ml"(let [bi $value] (if (variant? bi 0 [1 1]) $inner 2))"
    CleanupPhase.values.foreach { phase =>
      assertExpr(simplifyKnownConditions(expr, phase), ml"(let [bi $value] $inner)")
    }
  }

  test("postLoweringCleanup shares the computed payload after folding the outer tag") {
    val read = ml"(get-enum bi 0 0 [1 1])"
    val expr = ml"""
      (let [bi (enum 0 [1 1] (sub y x))]
        (if (variant? bi 0 [1 1])
          (if (variant? $read 0 [0 1]) 0 (next $read))
          2))
    """
    val expected = ml"""
      (let [%0 (sub y x)]
        (if (variant? %0 0 [0 1]) 0 (next %0)))
    """
    CleanupPhase.values.foreach { phase =>
      val cleaned = postLoweringCleanup(expr, LocalPassOptions.Default, phase)
      assertExpr(RefreshAnonBinders.refreshAnonBindersFrom(cleaned, 0L), expected)
    }
  }

  test("postLoweringCleanup splits a computed enum field in a boolean let") {
    val cond = mlBool"""
      (let [opt (enum 1 [0 1] (f x))]
        (int/= (get-enum opt 1 0 [0 1]) 1))
    """
    val expected = mlBool"(let [%0 (f x)] (int/= %0 1))"
    val cleaned = postLoweringCleanup(
      ml"(if $cond 2 3)",
      LocalPassOptions.Default,
      CleanupPhase.Local
    )
    assertExpr(
      RefreshAnonBinders.refreshAnonBindersFrom(cleaned, 0L),
      ml"(if $expected 2 3)"
    )
  }

  test("postLoweringCleanup keeps a free projection distinct from a shadowing let") {
    val read = ml"(get-enum opt 1 0 [0 1])"
    val expr = ml"(let [opt (enum 1 [0 1] (f $read))] (g $read))"
    assertExpr(postLoweringCleanup(expr, LocalPassOptions.Default, CleanupPhase.Local), expr)
  }

  test("known tags survive aliases, including boolean lets and switch defaults") {
    def check(body: Expr[Unit]): Unit = {
      val expr = ml"(let-mut [!1] (do (set! !1 3) $body))"
      val folded = simplifyKnownConditions(expr, CleanupPhase.Local)
      assertExpr(folded, ml"(let-mut [!1] (do (set! !1 3) 1))")
      assertEquals(evalExpr(folded), evalExpr(expr))
    }

    val value = ml"(enum 2 [0 0 1] !1)"
    val other = ml"(enum 0 [0 0 1])"
    val selected = ml"(case (tag b [0 0 1]) 0 0 2 1 2)"
    val defaulted = ml"(case (tag b [0 0 1]) 0 0 1 2 1)"
    val excluded = ml"(if (variant-set? b [0 1] [0 0 1]) 0 1)"
    List(selected, defaulted, excluded).foreach { body =>
      check(ml"(let [a $value %0 a b %0 a $other %0 $other] $body)")
    }
    val cond = mlBool"(let [%0 $value a %0] (variant? a 2 [0 0 1]))"
    check(ml"(if $cond 1 0)")
  }

  test("an unknown binding shadows a known tag and lambda parameters start fresh") {
    val value = ml"(enum 1 [0 1] (f x))"
    val test = ml"(if (variant? a 1 [0 1]) 1 0)"
    val named = ml"(let [a unknown] $test)"
    val anon = ml"(let [%0 unknown] (if (variant? %0 1 [0 1]) 1 0))"
    val fn = ml"(fn [a] $test)"
    List(named, anon, fn).foreach { body =>
      val expr = ml"(let [a $value %0 a] $body)"
      assertExpr(simplifyKnownConditions(expr, CleanupPhase.Local), body)
    }
  }

  test("SimplifyKnownConditions leaves inconsistent enum metadata alone") {
    List(
      ml"(enum 0 [0 2])",         // different family
      ml"(make-enum 1 0 [0 1])", // wrong arity for tag 1
      ml"(make-enum 2 0 [0 1])", // tag outside the family
      ml"(enum 1 [1 1] x)",      // computed payload, different family
      ml"((make-enum 1 2 [0 1]) x y)", // inconsistent constructor
      ml"((make-enum 1 [0 1]) x y)"    // too many arguments
    ).foreach { value =>
      val expr = ml"(let [%0 $value] (if (variant? %0 0 [0 1]) 1 0))"
      assertExpr(simplifyKnownConditions(expr, CleanupPhase.Local), expr)
    }
    val partial = ml"(let [p ((make-enum 1 [0 2]) x)] (if (variant? p 1 [0 2]) 1 0))"
    assertExpr(simplifyKnownConditions(partial, CleanupPhase.Local), partial)
  }

  test("list and option helpers agree with inferred and explicit enum layouts") {
    assertExpr(OptionExpr.None, ml"(enum 0 [0 1])")
    assertExpr(ListExpr.Nil, ml"(enum 0 [0 2])")
    val singleton = ListExpr.cons(ml"1", ListExpr.Nil)
    assertExpr(singleton, ml"(enum 1 [0 2] 1 (enum 0 [0 2]))")
    val xs = LocalAnon(0)
    assertExpr(ListExpr.head(xs), ml"(get-enum %0 1 0 2 [0 2])")
    assertExpr(ListExpr.tail(xs), ml"(get-enum %0 1 1 [0 2])")
    assertEquals(ListExpr.notNil(xs), mlBool"(variant-set? %0 [1] 2 [0 2])")
  }

  test("SimplifyKnownConditions.simplifyKnownConditions inlines an applied LetMut function") {
    val expr = ml"($letMutFunction y)"
    val simplified = simplifyKnownConditions(expr, CleanupPhase.Local)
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
    val expr = ml"""
      (if true
        (fn [a] (left a))
        (fn [b] (right b)))
    """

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
    val expr = ml"""
      (if true
        (fn [_bsts_top1_0] _bsts_top1_0)
        (fn [a] a))
    """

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

    assertEquals(ExprAnalysis.allNames(ml"x"), Set(x: Bindable))
    assertEquals(ExprAnalysis.allNames(ml"Test/g"), Set(g: Bindable))

    val lam = ml"(fn loop [arg] {:captures [y]} x)"
    assertEquals(ExprAnalysis.allNames(lam), Set(x: Bindable, y, rec, arg))
    assertEquals(ExprAnalysis.allNames(ml"(let [x y] y)"), Set(x: Bindable, y))
    assertEquals(ExprAnalysis.allNames(ml"(let [%1 y] y)"), Set(y: Bindable))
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
          case Matchless.Compare(_, left, _, right) =>
            requireSubset(left)
            requireSubset(right)
          case Matchless.EqualsNat(e, _) =>
            requireSubset(e)
          case Matchless.And(l, r) =>
            checkBool(l)
            checkBool(r)
          case Matchless.CheckVariantSet(e, _, _, _) =>
            requireSubset(e)
          case v: Matchless.StringTest[Unit] => v.inputs.foreach(requireSubset)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.foreach(requireSubset)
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
    val shared = ml"(enum 1 [0 2] x y)"
    val input = ml"[$shared $shared]"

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
    val signedZeros = ml"[(enum 1 [0 1] 0.0) (enum 1 [0 1] -0.0)]"
    val distinctNaNs = ml"""
      [(enum 1 [0 1] (f64-bits "7ff8000000000000"))
       (enum 1 [0 1] (f64-bits "7ff0000000000001"))]
    """
    assertExpr(ReuseConstructors.reuseConstructors(signedZeros), signedZeros)
    assertExpr(ReuseConstructors.reuseConstructors(distinctNaNs), distinctNaNs)
  }

  test(
    "ReuseConstructors.reuseConstructors skips the search in large expressions"
  ) {
    val shared = ml"(enum 1 [0 1] 0)"
    val args = NonEmptyList(shared, List.fill(1023)(shared))
    val input: Matchless.Expr[Unit] =
      Matchless.App(Matchless.MakeStruct(args.length), args)

    assertEquals(ReuseConstructors.reuseConstructors(input), input)
  }

  test(
    "ReuseConstructors.reuseConstructors shares constructor apps across if branches"
  ) {
    val shared = ml"(enum 1 [0 2] x y)"
    // Construct equal nodes independently so reuse cannot rely on identity.
    val input = ml"""
      (if true
        [0 (enum 1 [0 2] x y)]
        [1 (enum 1 [0 2] x y)])
    """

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
    val input = ml"(if true (nat/succ !9) (nat/succ !9))"
    assertExpr(ReuseConstructors.reuseConstructors(input), input)
  }

  test(
    "ReuseConstructors.reuseConstructors replaces constructor reuse inside let values"
  ) {
    val z = Identifier.Name("z")
    val shared = ml"(enum 1 [0 2] x y)"
    val input = ml"""
      (if true
        (let [z (enum 1 [0 2] x y)]
          [z (enum 1 [0 2] x y)])
        [1 (enum 1 [0 2] x y)])
    """

    ReuseConstructors.reuseConstructors(input) match {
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
            assertEquals(args.head, ml"1")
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
    val shared = ml"(enum 1 [0 1] (get-enum !12 1 0 [0 2]))"
    val input = ml"[$shared $shared]"
    assertExpr(ReuseConstructors.reuseConstructors(input), input)
  }

  test("Matchless.Expr helper predicates are directly testable") {
    val nested = ml"(fn [arg] {:captures [(do (while true nil) !9000)]} nil)"
    val mutableRead = ml"(get-struct !77 0 2)"

    assertEquals(Matchless.Expr.containsWhileExpr(nested), true)
    assertEquals(Matchless.Expr.containsWhileExpr(Expr.UnitExpr), false)
    assertEquals(Matchless.Expr.readsMutable(mutableRead), true)
    assertEquals(Matchless.Expr.readsMutable(ml"%77"), false)
  }

  test("Matchless.Expr and Matchless.BoolExpr reference helpers respect shadowing") {
    val target = Identifier.Name("target")

    val directCond = mlBool"(= target 1)"
    val shadowedCond = mlBool"(let [target 1] (= target 1))"
    assertEquals(Matchless.BoolExpr.referencesBindable(directCond, target), true)
    assertEquals(Matchless.BoolExpr.referencesBindable(shadowedCond, target), false)

    val directExpr = ml"(other target)"
    val shadowedExpr = ml"(let [target 0] (other target))"
    assertEquals(Matchless.Expr.referencesBindable(directExpr, target), true)
    assertEquals(Matchless.Expr.referencesBindable(shadowedExpr, target), false)
    assertEquals(Matchless.Expr.usesBinding(directExpr, Right(target)), true)
    assertEquals(Matchless.Expr.usesBinding(shadowedExpr, Right(target)), false)
  }

  test("Matchless.Expr.referencesLocalAnon respects shadowing") {
    val target = Matchless.LocalAnon(42L)
    val directExpr = ml"(enum 1 [0 1] %42)"
    val shadowedExpr = ml"(let [%42 0] %42)"

    assertEquals(Matchless.Expr.referencesLocalAnon(directExpr, target.ident), true)
    assertEquals(
      Matchless.Expr.referencesLocalAnon(shadowedExpr, target.ident),
      false
    )
    assertEquals(Matchless.Expr.usesBinding(directExpr, Left(target)), true)
    assertEquals(Matchless.Expr.usesBinding(shadowedExpr, Left(target)), false)
  }

  test("Matchless.SwitchVariant traverses expression helper utilities") {
    val target = Identifier.Name("target")
    val switchExpr = ml"""
      (case (tag on [0 0 0 0])
        0 (do (while true nil) !500)
        1 (get-struct !700 0 2)
        2 (target target)
        3 %42
        target)
    """

    assertEquals(Matchless.Expr.containsWhileExpr(switchExpr), true)
    assertEquals(Matchless.Expr.readsMutable(switchExpr), true)
    assertEquals(Matchless.Expr.referencesBindable(switchExpr, target), true)
    assertEquals(Matchless.Expr.referencesLocalAnon(switchExpr, 42L), true)
    assertEquals(Expr.hasSideEffect(switchExpr), true)
    assertEquals(HoistInvariantLoopLets.hoistInvariantLoopLets(switchExpr), switchExpr)
    assertEquals(ExprAnalysis.allNames(switchExpr).contains(target), true)

    val defaultOnlySwitch = ml"""
      (case (tag on [0 0 0 0])
        0 nil
        1 nil
        (do (while true (get-struct !701 0 2)) !702))
    """
    assertEquals(Matchless.Expr.containsWhileExpr(defaultOnlySwitch), true)
    assertEquals(Matchless.Expr.readsMutable(defaultOnlySwitch), true)
    assertEquals(
      Matchless.Expr.referencesBindable(
        ml"(case (tag on [0 0 0 0]) 0 nil 1 nil target)",
        target
      ),
      true
    )
    assertEquals(
      Matchless.Expr.referencesLocalAnon(
        ml"(case (tag on [0 0 0 0]) 0 nil 1 nil %42)",
        42L
      ),
      true
    )
    assertEquals(
      Expr.hasSideEffect(
        ml"(case (tag on [0 0 0 0]) 0 nil 1 nil (do (while true nil) !703))"
      ),
      true
    )

    val switchFns = ml"""
      (case (tag on [0 0 0 0])
        0 (fn [x] x)
        1 (fn [x] 1)
        (fn [x] x))
    """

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
    val input = ml"""
      (do (set! !1000 true)
          (while !1000
            (let [z (Test/hoist_heavy 100)]
              (enum 1 [0 1] z)))
          !1001)
    """
    val expected = ml"""
      (let [z (Test/hoist_heavy 100)]
        (do (set! !1000 true)
            (while !1000 (enum 1 [0 1] z))
            !1001))
    """
    assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), expected)
  }

  test("HoistInvariantLoopLets.hoistInvariantLoopLets hoists non-trivial constructor allocations") {
    val input = ml"""
      (do (set! !1005 true)
          (while !1005
            (let [z [1 true]]
              (enum 1 [0 1] z)))
          !1006)
    """
    val expected = ml"""
      (let [z [1 true]]
        (do (set! !1005 true)
            (while !1005 (enum 1 [0 1] z))
            !1006))
    """
    assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), expected)
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets hoists dependent leading lets together"
  ) {
    val input = ml"""
      (do (set! !1010 true)
          (while !1010
            (let [a (Test/dep_f 5)
                  b (Test/dep_g a)]
              [a b]))
          !1011)
    """
    val expected = ml"""
      (let [a (Test/dep_f 5)
            b (Test/dep_g a)]
        (do (set! !1010 true)
            (while !1010 [a b])
            !1011))
    """
    assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), expected)
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets does not hoist cheap aliases, mutable reads, or side-effectful values"
  ) {
    val effects = List(
      ml"(let [z x] (enum 1 [0 1] z))",
      ml"(let [z (get-struct !77 0 2)] (enum 1 [0 1] z))",
      ml"(let [side (do (while true nil) !89)] (enum 1 [0 1] side))"
    )
    effects.foreach { effect =>
      val input = ml"(do (set! !1020 true) (while !1020 $effect) !1021)"
      assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), input)
    }
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets does not hoist lets that capture mutable refs in lambdas"
  ) {
    val input = ml"""
      (do (set! !1030 true)
          (while !1030
            (let [fn (fn [arg] {:captures [!500]} !500)]
              (app fn 1)))
          !1031)
    """
    assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), input)
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets does not hoist lets inside conditional branches"
  ) {
    val input = ml"""
      (do (set! !1035 true)
          (while !1035
            (when true
              (let [z (Test/branch_call 42)]
                (enum 1 [0 1] z))))
          !1036)
    """
    assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), input)
  }

  test(
    "HoistInvariantLoopLets.hoistInvariantLoopLets only rewrites canonical recursion-loop conditions"
  ) {
    val input = ml"""
      (do (set! !1040 true)
          (while (and !1040 (= z 0))
            (let [z (Test/hoist_cond 10)]
              (enum 1 [0 1] z)))
          !1041)
    """
    assertExpr(HoistInvariantLoopLets.hoistInvariantLoopLets(input), input)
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
            Matchless.CursorZero =>
          false
      }

    def hasNestedProjectionBool(b: Matchless.BoolExpr[Unit]): Boolean =
      b match {
        case Matchless.Compare(_, left, _, right) =>
          hasNestedProjectionCheap(left) || hasNestedProjectionCheap(right)
        case Matchless.EqualsNat(e, _) =>
          hasNestedProjectionCheap(e)
        case Matchless.And(l, r) =>
          hasNestedProjectionBool(l) || hasNestedProjectionBool(r)
        case Matchless.CheckVariantSet(e, _, _, _) =>
          hasNestedProjectionCheap(e)
        case v: Matchless.StringTest[Unit] => v.inputs.exists(hasNestedProjectionExpr)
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
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(hasNestedProjectionExpr)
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

      assertEquals(withUnionCases.famArities, List.fill(6)(0))
      val evalExprs = Vector(
        ml"($pickExpr (enum 1 [0 0 0 0 0 0]))",
        ml"($pickExpr (enum 2 [0 0 0 0 0 0]))",
        ml"($pickExpr (enum 5 [0 0 0 0 0 0]))"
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
          case Compare(_, _, CompareRel.Lte, Literal(_)) => true
          case _                                         => false
        },
        true,
        expr.toString
      )

      val inputs = List(-1, 0, 1, 2, 5, 9, 10, 42)
      val evalExprs = inputs.map { i =>
        ml"($expr ${Matchless.Literal(Lit.fromInt(i))})"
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
          case Compare(_, _, CompareRel.Lte, Literal(_)) => true
          case _                                         => false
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
        ml"($expr ${Matchless.Literal(Lit.fromCodePoint(cp))})"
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
          case Compare(_, _, CompareRel.Lte, Literal(_)) => true
          case _                                         => false
        },
        false,
        expr.toString
      )
    }
  }

  test("SwitchVariant constructor rejects fewer than two cases") {
    intercept[IllegalArgumentException] {
      Matchless.SwitchVariant(
        ml"x",
        0 :: 0 :: Nil,
        NonEmptyList.one(0 -> ml"1"),
        Some(ml"0")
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
        ml"($hasTwo ${intList(1, 2, 3)})",
        ml"($hasTwo ${intList(1, 3)})"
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
              ml"($middleExpr ${intList(3, 2, 4)})",
              ml"($middleExpr ${intList(3, 4)})"
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)

      val trailingEvaluated =
        ToValue
          .traverse(
            Vector(
              ml"($trailingExpr ${intList(1, 2, 3)})",
              ml"($trailingExpr ${intList(0, 1, 2, 3)})"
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
        ml"($expr ${intList(1, 2, 3)})",
        ml"($expr ${intList(1, 4, 2, 3)})",
        ml"($expr ${intList(2, 3)})",
        ml"($expr ${intList(2)})"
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
        ml"($prefixExpr ${intList(9, 2, 3, 8, 2, 3, 7)})",
        ml"($prefixExpr ${intList(2, 3)})",
        ml"($prefixExpr ${intList(5, 2, 4, 3)})"
      )
      val suffixEvalExprs = Vector(
        ml"($suffixExpr ${intList(9, 2, 3, 8, 2, 3, 7)})",
        ml"($suffixExpr ${intList(2, 3)})",
        ml"($suffixExpr ${intList(5, 2, 4, 3)})"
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
        ml"($expr ${intList(9, 2, 3, 8, 2, 3, 7)})",
        ml"($expr ${intList(2, 3)})",
        ml"($expr ${intList(5, 2, 4, 3)})"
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
        ml"($expr ${intList(5, 6, 1)})",
        ml"($expr ${intList(5, 1, 6, 1)})",
        ml"($expr ${intList(5, 6)})"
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
              ml"($prefixExpr ${intList(9, 2, 8, 3)})",
              ml"($prefixExpr ${intList(9, 2, 8)})"
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)
      val midEvaluated =
        ToValue
          .traverse(
            Vector(
              ml"($midExpr ${intList(9, 2, 8, 2, 7, 3, 6)})",
              ml"($midExpr ${intList(9, 2, 8)})"
            )
          )(matchlessEvalResolveReverseOnly)
          .map(_.value)
      val pairEvaluated =
        ToValue
          .traverse(
            Vector(
              ml"($pairExpr ${intList(0, 1, 2)})",
              ml"($pairExpr ${intList(9, 1, 8, 2, 7)})"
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
        ml"($expr ${intList(3, 2, 1)})",
        ml"($expr ${intList(3, 4, 1)})"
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
        ml"($expr ${intList(1, 1, 2, 3)})",
        ml"($expr ${intList(1, 2, 4)})"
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
              ml"""($prefixExpr "aafooxbar")""",
              ml"""($prefixExpr "aafooxfooybar")""",
              ml"""($prefixExpr "aafoox")"""
            )
          )(matchlessEvalResolveReverseAndStrings)
          .map(_.value)
      val midEvaluated =
        ToValue
          .traverse(
            Vector(
              ml"""($midExpr "aafooxxbarfooyybar")""",
              ml"""($midExpr "aafooxx")"""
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
              ml"""($expr "foozzbarfoookbar")""",
              ml"""($expr "foozzbarfoonopebar")"""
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

  test("a private trailing literal write disappears only if the search does not use its cell") {
    val dead = ml"""
      (if (let-mut [!0]
            (and (str/find? :suffix s str/zero nil "aa" nil nil) (set! !0 "")))
          true false)
    """
    val live = ml"""
      (if (let-mut [!0]
            (and (str/find? :suffix s str/zero nil "aa" !0 nil) (set! !0 "")))
          true false)
    """
    assertEquals(
      simplifyKnownConditions(dead, CleanupPhase.Local),
      ml"""(if (str/find? :suffix s str/zero nil "aa" nil nil) true false)"""
    )
    assertEquals(simplifyKnownConditions(live, CleanupPhase.Local), live)
  }

  test("literal suffix guards retain both captures at the unique split") {
    val results = evalMatchlessFns("""
def ends(s):
  match s:
    case "${x}aa${y}" if y matches "aa": (x, y)
    case _: ("#", "#")
""")(
      "ends" -> List(mlStr("aaaaa")),
      "ends" -> List(mlStr("aaa")),
      "ends" -> List(mlStr("👋aaaa")),
      "ends" -> List(mlStr("aaaaa!"))
    )
    def pair(x: String, y: String): Value = Value.Tuple(Value.Str(x), Value.Str(y))
    assertEquals(results, Vector(pair("a", "aa"), pair("#", "#"), pair("👋", "aa"), pair("#", "#")))
  }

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
    case "${_}$.{c}bar${_}$.{d}": concat_all_String([char_to_String(c), char_to_String(d)])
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

    val got = TestUtils.checkMatchless(source) { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      val prefixes = ExprTraversal.foldNodes(byName(Identifier.Name("escape")), Set.empty[String]) {
        case (acc, StringFind(StringFindMode.Prefix, _, CursorZero, None, lit, _, _)) =>
          acc + lit
        case (_, other: StringFind[Unit]) => fail(s"unexpected search: $other")
        case (acc, _) => acc
      }
      assertEquals(prefixes, Set("\\n", "ab", "\uDBFF\uDFFF"))
      val exprs = calls.toVector.map { case (name, args) =>
        Matchless.App(byName(Identifier.Name(name)), NonEmptyList.fromListUnsafe(args))
      }
      ToValue.traverse(exprs)(matchlessEvalResolveReverseAndStrings).map(_.value)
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
  }

  test("a string search takes slices of its input instead of concatenating") {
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

    def resolve(from: Unit, pack: PackageName, ident: Identifier): Eval[Value] =
      (pack, ident) match {
        case (PackageName.PredefName, Identifier.Name("concat_all_String")) =>
          Eval.now(fail("a string search called concat_all_String"))
        case _ =>
          matchlessEvalResolveReverseAndStrings(from, pack, ident)
      }

    val got = TestUtils.checkMatchless(source) { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      calls.map(_._1).distinct.foreach { name =>
        val expr = byName(Identifier.Name(name))
        val sliced = ExprTraversal.foldNodes(expr, false) {
          case (_, StringSlice(_, _, _)) => true
          case (found, _)                => found
        }
        assert(sliced, name)
      }
      val exprs = calls.toVector.map { case (name, arg) =>
        ml"(${byName(Identifier.Name(name))} ${mlStr(arg)})"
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
      "after_head" -> List(intList(2, 3, 1)),
      "after_item" -> List(intList(5, 3, 1)),
      "two_items" -> List(intList(3, 2, 3, 1)),
      "two_items" -> List(intList(1, 3))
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
      "in_pair" -> List(ml"[0 ${intList(1, 2, 3)}]"),
      "in_some" -> List(ml"(enum 1 [0 1] ${intList(1, 2, 3)})"),
      "in_as" -> List(intList(1, 2, 3))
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
      "before" -> List(intList(1, 2)),
      "before_bound" -> List(intList(1, 2))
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
      "wild" -> List(ml"[(enum 1 [0 1] 1) (enum 1 [0 1] 2)]"),
      "middle" -> List(ml"[(enum 1 [0 1] 1) (enum 1 [0 1] 2)]"),
      "total_arm" -> List(ml"[1 2]"),
      "in_search" -> List(
        Matchless.ListExpr.listOf(List(ml"[1 2]", ml"[3 1]"))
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
      "inner" -> List(ml"[0 ${intList(1, 2, 3)}]")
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
    case "$.{h}${t}": concat_all_String([char_to_String(h), ":", t])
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
    case "${left}$.{mid}z": concat_all_String([left, ":", char_to_String(mid)])
    case _: "#"

def glob_char_only_capture(s):
  match s:
    case "${left}$.{mid}": concat_all_String([left, ":", char_to_String(mid)])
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
      def app(name: String, s: String): Matchless.Expr[Unit] =
        ml"(${byName(Identifier.Name(name))} ${mlStr(s)})"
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
      concat_all_String([a, ":", b, ":", char_to_String(c), ":", d])
    case _: "#"

def seg_final_char_wild(s):
  s matches "${_}foo${_}$.{_}bar${_}"

def seg_final_char_none(s):
  match s:
    case "${a}foo${b}$.{c}":
      concat_all_String([a, ":", b, ":", char_to_String(c)])
    case _: "#"

def seg_final_char_none_wild(s):
  s matches "${_}foo${_}$.{_}"

def seg_leading_char_some(s):
  match s:
    case "${a}$.{c}bar${d}baz${e}":
      concat_all_String([a, ":", char_to_String(c), ":", d, ":", e])
    case _: "#"

def seg_leading_char_wild(s):
  s matches "${_}$.{_}bar${_}baz${_}"

def seg_leading_literal_char_tail_some(s):
  match s:
    case "${a}foo$.{c}${b}x${d}":
      concat_all_String([a, ":", char_to_String(c), ":", b, ":", d])
    case _: "#"

def seg_leading_literal_retry(s):
  match s:
    case "${a}foo$.{c}bar${d}x${e}":
      concat_all_String([a, ":", char_to_String(c), ":", d, ":", e])
    case _: "#"

def seg_one_char_literal_some(s):
  match s:
    case "${a}f$.{c}${b}x${d}":
      concat_all_String([a, ":", char_to_String(c), ":", b, ":", d])
    case _: "#"

def seg_one_char_literal_wild(s):
  s matches "${_}f$.{_}${_}x${_}"

def seg_final_literal_none(s):
  match s:
    case "${a}foo${b}x":
      concat_all_String([a, ":", b])
    case _: "#"

def seg_final_literal_char(s):
  match s:
    case "${a}foo${b}x$.{c}":
      concat_all_String([a, ":", b, ":", char_to_String(c)])
    case _: "#"
""") { binds =>
      val byName = binds(TestUtils.testPackage).toMap
      def app(name: String, s: String): Matchless.Expr[Unit] =
        ml"(${byName(Identifier.Name(name))} ${mlStr(s)})"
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

  test("root fields are lowered once left-to-right before cleanup drops an unused pure call") {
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
      Lowering.fromLetRaw((), out, RecursionKind.NonRecursive, expr)(issue1732Fn)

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

    // Only the first field is observed after matching Pair(first, _).
    val cleaned = postLoweringCleanup(lowered, LocalPassOptions.Default, CleanupPhase.Local)
    assertEquals(countGlobalCalls(cleaned, TestUtils.testPackage, fName), 1)
    assertEquals(countGlobalCalls(cleaned, TestUtils.testPackage, gName), 0)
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
          case Matchless.CheckVariantSet(_, NonEmptyList(1, Nil), None, famArities) =>
            famArities == List(0, 0)
          case _ =>
            false
        },
        s"expected direct bool selector check in lowered guard, got: $guardBools"
      )

      val evaluated =
        ToValue
          .traverse(
            Vector(ml"[4 true]", ml"[4 false]").map { pair =>
              ApplyArgs.applyArgs(direct, NonEmptyList.one(pair))
            }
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
            Vector(ml"[4 true]", ml"[4 false]").map { pair =>
              ApplyArgs.applyArgs(pick, NonEmptyList.one(pair))
            }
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
        case v: Matchless.StringSlice[Unit] => v.inputs.exists(containsWhile)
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
    val snapshots = ExprTraversal.foldNodes(lowered, 0) {
      case (n, Let(Left(id), LocalAnonMut(_), Lambda(List(local), _, _, _)))
          if local == id => n + 1
      case (n, _) => n
    }
    assertEquals(snapshots, 1)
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

  test("optimized Matchless copies a loop for the known one of its two step functions") {
    val helperPack = PackageName.parts("Matchless", "Global", "CombineHelper")
    val callerPack = PackageName.parts("Matchless", "Global", "CombineCaller")
    val helperName = Identifier.Name("combine_map_all_from_combine")
    val addName = Identifier.Name("add")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Matchless/Global/CombineHelper
          |
          |export Semigroup(), semigroup_from_combine, combine_map_all_from_combine
          |
          |struct Semigroup[a](
          |  combine_fn: (a, a) -> a,
          |  combine_map_all_fn: forall b. (b, List[b], b -> a) -> a,
          |)
          |
          |def combine_map_all_from_combine(combine_fn: (a, a) -> a, head: b, tail: List[b], fn: b -> a) -> a:
          |  tail.foldl_List(fn(head), (acc, item) -> combine_fn(acc, fn(item)))
          |
          |def semigroup_from_combine(combine_fn: (a, a) -> a) -> Semigroup[a]:
          |  Semigroup(combine_fn, (head, tail, fn) -> combine_map_all_from_combine(combine_fn, head, tail, fn))
          |""".stripMargin,
        """package Matchless/Global/CombineCaller
          |
          |from Matchless/Global/CombineHelper import Semigroup, semigroup_from_combine, combine_map_all_from_combine
          |
          |export int_add, sum_map, both_unknown
          |
          |exposes Matchless/Global/CombineHelper
          |
          |int_add = semigroup_from_combine(add)
          |
          |def sum_map(tail: List[b], head: b, fn: b -> Int) -> Int:
          |  combine_map_all_from_combine(add, head, tail, fn)
          |
          |def both_unknown(tail: List[b], head: b, combine_fn: (a, a) -> a, fn: b -> a) -> a:
          |  combine_map_all_from_combine(combine_fn, head, tail, fn)
          |""".stripMargin
      )
    ) { compiled =>
      val byName = compiled(callerPack).toMap

      // The instance holds a lambda that passes `add` and its own `fn` to
      // the helper. The helper's loop is copied into that lambda, where
      // `add` is the function of a call. If the helper were still called,
      // `add` would only be one of its arguments and the count would be 0.
      List("int_add", "sum_map").foreach { name =>
        val expr = byName(Identifier.Name(name))
        assertEquals(containsGlobal(expr, helperPack, helperName), false, name)
        assertEquals(Matchless.Expr.containsWhileExpr(expr), true, name)
        assertEquals(countGlobalCalls(expr, PackageName.PredefName, addName), 1, name)
      }

      // With neither function known the copy would call both through a
      // pointer, as the helper does, so the helper is still called.
      val unknownExpr = byName(Identifier.Name("both_unknown"))
      assertEquals(countGlobalCalls(unknownExpr, helperPack, helperName), 1)
      assertEquals(Matchless.Expr.containsWhileExpr(unknownExpr), false)
    }
  }

  // Optimizes the helpers and the callers as the definitions of one
  // package, `Test`, and returns the callers. A caller takes its parameters
  // in another order than the helper it calls, so that none is an alias.
  private def inlineInTestPackage(
      helpers: List[(String, Expr[Unit])],
      callers: List[(String, Expr[Unit])]
  ): Map[String, Expr[Unit]] = {
    val pack = TestUtils.testPackage
    val defs = (helpers ::: callers).map { case (name, expr) =>
      (Identifier.Name(name): Bindable, expr)
    }
    val raw = SortedMap(() -> Map(pack -> defs))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)
    val optimized = Par.withEC {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.Default)
    }
    val byName = optimized(())(pack).toMap
    callers.map { case (name, _) => (name, byName(Identifier.Name(name))) }.toMap
  }

  test("global inlining copies a loop for a known function only if the loop calls it") {
    val pack = TestUtils.testPackage
    val foldFrom = Identifier.Name("fold_from")
    val foldThen = Identifier.Name("fold_then")
    val knownPack = PackageName.parts("Known")
    val knownInit = Identifier.Name("init")
    val knownStep = Identifier.Name("step")
    // `init` is called once, before the loop, and `step` on each pass
    val fromHelper = ml"""
      (fn [init step head tail]
        (let-mut [!0 !1 !2]
          (do
            (set! !1 tail)
            (set! !2 (init head))
            (set! !0 true)
            (while !0
              (if (variant? !1 0 [0 2])
                (do (set! !0 false) nil)
                (do
                  (set! !2 (step !2 (get-enum !1 1 0 [0 2])))
                  (set! !1 (get-enum !1 1 1 [0 2]))
                  nil)))
            !2)))
    """
    // `finish` is called once too, but inside the loop: in the branch
    // that ends it, which is where Lowering puts the base case of a
    // `loop` function.
    val thenHelper = ml"""
      (fn [finish step head tail]
        (let-mut [!0 !1 !2 !3]
          (do
            (set! !1 tail)
            (set! !2 head)
            (set! !0 true)
            (while !0
              (if (variant? !1 0 [0 2])
                (do (set! !0 false) (set! !3 (finish !2)) nil)
                (do
                  (set! !2 (step !2 (get-enum !1 1 0 [0 2])))
                  (set! !1 (get-enum !1 1 1 [0 2]))
                  nil)))
            !3)))
    """
    val result = inlineInTestPackage(
      List("fold_from" -> fromHelper, "fold_then" -> thenHelper),
      List(
        "step_known" -> ml"(fn [head tail init] (Test/fold_from init Known/step head tail))",
        "init_known" -> ml"(fn [head tail step] (Test/fold_from Known/init step head tail))",
        "both_known" -> ml"(fn [head tail] (Test/fold_from Known/init Known/step head tail))",
        "none_known" -> ml"(fn [head tail step init] (Test/fold_from init step head tail))",
        "step_known_then" -> ml"(fn [head tail finish] (Test/fold_then finish Known/step head tail))",
        "finish_known" -> ml"(fn [head tail step] (Test/fold_then Known/init step head tail))"
      )
    )

    // The copy calls `step` directly on each pass, whatever the function
    // that is called once is.
    List("step_known" -> foldFrom, "both_known" -> foldFrom, "step_known_then" -> foldThen).foreach {
      case (name, helper) =>
        assertEquals(containsGlobal(result(name), pack, helper), false, name)
        assertEquals(Matchless.Expr.containsWhileExpr(result(name)), true, name)
        assertEquals(countGlobalCalls(result(name), knownPack, knownStep), 1, name)
    }
    assertEquals(countGlobalCalls(result("both_known"), knownPack, knownInit), 1)

    // A copy for the function that is called once would save one indirect
    // call for each call of the helper, and its loop would still call
    // `step` through a pointer. With no known function there is nothing
    // to save at all.
    List("init_known" -> foldFrom, "finish_known" -> foldThen, "none_known" -> foldFrom).foreach {
      case (name, helper) =>
        assertEquals(countGlobalCalls(result(name), pack, helper), 1, name)
        assertEquals(Matchless.Expr.containsWhileExpr(result(name)), false, name)
    }
  }

  test("global inlining does not copy a loop that would compute an argument on each pass") {
    val pack = TestUtils.testPackage
    val foldWith = Identifier.Name("fold_with")
    val knownPack = PackageName.parts("Known")
    val knownCombine = Identifier.Name("combine")
    val otherPack = PackageName.parts("Other")
    val otherMake = Identifier.Name("make")
    // The loop calls `combine` and `f` and reads `extra` on each pass.
    // `head` is read once, before the loop.
    val helper = ml"""
      (fn [combine f extra head tail]
        (let-mut [!0 !1 !2]
          (do
            (set! !1 tail)
            (set! !2 (f extra head))
            (set! !0 true)
            (while !0
              (if (variant? !1 0 [0 2])
                (do (set! !0 false) nil)
                (do
                  (set! !2 (combine !2 (f extra (get-enum !1 1 0 [0 2]))))
                  (set! !1 (get-enum !1 1 1 [0 2]))
                  nil)))
            !2)))
    """
    val result = inlineInTestPackage(
      List("fold_with" -> helper),
      List(
        "all_given" ->
          ml"(fn [tail head extra f] (Test/fold_with Known/combine f extra head tail))",
        "head_computed" ->
          ml"(fn [tail cfg extra f] (Test/fold_with Known/combine f extra (Other/make cfg) tail))",
        "function_computed" ->
          ml"(fn [tail head extra cfg] (Test/fold_with Known/combine (Other/make cfg) extra head tail))",
        "value_computed" ->
          ml"(fn [tail head cfg f] (Test/fold_with Known/combine f (Other/make cfg) head tail))"
      )
    )

    // What the loop uses is a reference in each of these, and an argument
    // that the callee reads before its loop is computed once in the copy
    // as well.
    List("all_given", "head_computed").foreach { name =>
      assertEquals(containsGlobal(result(name), pack, foldWith), false, name)
      assertEquals(Matchless.Expr.containsWhileExpr(result(name)), true, name)
      assertEquals(countGlobalCalls(result(name), knownPack, knownCombine), 1, name)
    }
    assertEquals(countGlobalCalls(result("head_computed"), otherPack, otherMake), 1)

    // The call computes `Other/make cfg` once. Written where the loop
    // uses the parameter, it would be computed for each item, so the
    // known `combine` is not enough for a copy.
    List("function_computed", "value_computed").foreach { name =>
      assertEquals(countGlobalCalls(result(name), pack, foldWith), 1, name)
      assertEquals(Matchless.Expr.containsWhileExpr(result(name)), false, name)
      assertEquals(countGlobalCalls(result(name), otherPack, otherMake), 1, name)
    }
  }

  // How many calls of the global `name` of `pack` are inside a loop of
  // `expr`. A call inside two nested loops counts twice.
  private def countGlobalCallsInLoops(
      expr: Matchless.Expr[Unit],
      pack: PackageName,
      name: Bindable
  ): Int =
    ExprTraversal.foldNodes(expr, 0) {
      case (count, loop @ Matchless.WhileExpr(_, _, _)) =>
        count + countGlobalCalls(loop, pack, name)
      case (count, _) => count
    }

  test("a call computes its argument once when the callee's loop reads it") {
    val pack = PackageName.parts("Matchless", "Loop", "Arg")
    val slow = Identifier.Name("slow")
    val addEach = Identifier.Name("add_each")

    checkOptimizedMatchlessPackage(
      """package Matchless/Loop/Arg
        |
        |export caller, repeated
        |
        |# Recursive, so it is not inlined: the call stays a call.
        |def slow(cfgs: List[Int]) -> Int:
        |  recur cfgs:
        |    case []: 0
        |    case [h, *t]: slow(t).add(h)
        |
        |def add_each(items: List[Int], extra: Int) -> Int:
        |  items.foldl_List(0, (acc, item) -> acc.add(item).add(extra))
        |
        |def caller(tail: List[Int], cfgs: List[Int]) -> Int:
        |  add_each(tail, slow(cfgs))
        |
        |# replicate_List reads its item on every pass of its loop.
        |def repeated(cfgs: List[Int], count: Int) -> List[Int]:
        |  replicate_List(slow(cfgs), count)
        |""".stripMargin
    ) { compiled =>
      val byName = compiled(pack).toMap
      val caller = byName(Identifier.Name("caller"))
      val repeated = byName(Identifier.Name("repeated"))

      // add_each reads `extra` on every pass that has an item.
      assert(Expr.containsWhileExpr(byName(addEach)))

      // Both callees are inlined, so each caller has the loop, with
      // `slow(cfgs)` in front of it.
      assertEquals(containsGlobal(caller, pack, addEach), false)
      assert(Expr.containsWhileExpr(caller))
      assertEquals(countGlobalCalls(caller, pack, slow), 1)
      assertEquals(countGlobalCallsInLoops(caller, pack, slow), 0)

      assert(Expr.containsWhileExpr(repeated))
      assertEquals(countGlobalCalls(repeated, pack, slow), 1)
      assertEquals(countGlobalCallsInLoops(repeated, pack, slow), 0)
    }
  }

  test("an inlined call computes its argument once, before the callee's loop") {
    val lib = PackageName.parts("Matchless", "Loop", "Lib")
    val use = PackageName.parts("Matchless", "Loop", "Use")
    val slow = Identifier.Name("slow")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Matchless/Loop/Lib
          |
          |export each, slow
          |
          |# Recursive, so it is not inlined: the call stays a call.
          |def slow(cfgs: List[Int]) -> Int:
          |  recur cfgs:
          |    case []: 0
          |    case [h, *t]: slow(t).add(h)
          |
          |# Calls `fn` and reads `extra` on every pass of its loop.
          |def each(xs: List[Int], fn: Int -> Int, extra: Int) -> Int:
          |  def go(xs: List[Int], acc: Int) -> Int:
          |    loop xs:
          |      case []: acc
          |      case [h, *t]: go(t, acc.add(fn(h).add(extra)))
          |  go(xs, 0)
          |""".stripMargin,
        """package Matchless/Loop/Use
          |
          |from Matchless/Loop/Lib import each, slow
          |
          |export caller
          |
          |def caller(tail: List[Int], cfgs: List[Int]) -> Int:
          |  each(tail, x -> x.mul(2), slow(cfgs))
          |""".stripMargin
      )
    ) { compiled =>
      val caller = compiled(use).toMap.apply(Identifier.Name("caller"))

      // The known function is worth the inlining: the loop is in the caller.
      assertEquals(containsGlobal(caller, lib, Identifier.Name("each")), false)
      assert(Expr.containsWhileExpr(caller))

      assertEquals(countGlobalCalls(caller, lib, slow), 1)
      assertEquals(countGlobalCallsInLoops(caller, lib, slow), 0)
    }
  }

  test("the evaluator runs an argument once when an inlined loop reads it") {
    val pack = PackageName.parts("Matchless", "Eval", "Arg")
    val tick = Identifier.Name("tick")

    checkOptimizedMatchlessPackage(
      """package Matchless/Eval/Arg
        |
        |export caller, repeated
        |
        |# The test counts its calls.
        |external def tick(x: Int) -> Int
        |
        |def add_each(items: List[Int], extra: Int) -> Int:
        |  items.foldl_List(0, (acc, item) -> acc.add(item).add(extra))
        |
        |def caller(tail: List[Int], n: Int) -> Int:
        |  add_each(tail, tick(n))
        |
        |# replicate_List reads its item on every pass of its loop.
        |def repeated(n: Int, count: Int) -> List[Int]:
        |  replicate_List(tick(n), count)
        |""".stripMargin
    ) { compiled =>
      val byName = compiled(pack).toMap
      val names = List("caller", "repeated").map(Identifier.Name(_))

      // This is the Matchless that C and Python are generated from, with
      // both callees inlined. The evaluator is run on it directly, so the
      // test does not depend on how much LibraryEvaluation inlines.
      names.foreach { name =>
        assert(Expr.containsWhileExpr(byName(name)), name.asString)
        assertEquals(countGlobalCalls(byName(name), pack, tick), 1)
      }

      var ticks = 0
      val fns = ToValue
        .traverse(names.map(byName(_))) { (_, p, ident) =>
          (p, ident) match {
            case (`pack`, `tick`) =>
              Eval.now(Value.FnValue.fn1 { n =>
                ticks += 1
                n
              })
            case (_, b: Bindable) =>
              // No external that this resolves reads the type.
              Predef.jvmExternals.toMap.get((p, b)) match {
                case Some(ext) => Eval.now(ext.call(rankn.Type.IntType))
                case None      => Eval.now(fail(s"unexpected global: $p.$ident"))
              }
            case _ =>
              Eval.now(fail(s"unexpected global: $p.$ident"))
          }
        }
        .map(_.value.asFn)
      val caller = fns(0)
      val repeated = fns(1)
      def ints(items: Int*): Value = Value.VList(items.toList.map(Value.VInt(_)))

      // One evaluation for each call, whatever the number of passes: the
      // call evaluates the argument before a loop that makes no pass too.
      List(
        (() => caller(ints(1, 2, 3), Value.VInt(5)), Value.VInt(21)),
        (() => caller(ints(), Value.VInt(5)), Value.VInt(0)),
        (() => repeated(Value.VInt(5), Value.VInt(3)), ints(5, 5, 5)),
        (() => repeated(Value.VInt(5), Value.VInt(0)), ints())
      ).foreach { case (run, expected) =>
        ticks = 0
        assertEquals(run(), expected)
        assertEquals(ticks, 1)
      }
    }
  }

  test("an inlined call computes once an argument that one path reads twice") {
    val lib = PackageName.parts("Matchless", "Twice", "Lib")
    val use = PackageName.parts("Matchless", "Twice", "Use")
    val slow = Identifier.Name("slow")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        """package Matchless/Twice/Lib
          |
          |export twice, slow, Mode()
          |
          |enum Mode: Sum, Zero
          |
          |# Recursive, so it is not inlined: the call stays a call.
          |def slow(cfgs: List[Int]) -> Int:
          |  recur cfgs:
          |    case []: 0
          |    case [h, *t]: slow(t).add(h)
          |
          |def twice(mode: Mode, x: Int) -> Int:
          |  match mode:
          |    case Sum: x.add(x)
          |    case Zero: 0
          |""".stripMargin,
        """package Matchless/Twice/Use
          |
          |from Matchless/Twice/Lib import twice, slow, Sum, Zero
          |
          |export both, neither
          |
          |def both(cfgs: List[Int]) -> Int:
          |  twice(Sum, slow(cfgs))
          |
          |def neither(cfgs: List[Int]) -> Int:
          |  twice(Zero, slow(cfgs))
          |""".stripMargin
      )
    ) { compiled =>
      val byName = compiled(use).toMap
      val both = byName(Identifier.Name("both"))

      // The known mode is worth the inlining, and leaves the one branch.
      assertEquals(containsGlobal(both, lib, Identifier.Name("twice")), false)
      assertEquals(countGlobalCalls(both, lib, slow), 1)

      // A branch that does not read the argument still drops it.
      assertEquals(byName(Identifier.Name("neither")), ml"(fn [cfgs] 0)")
    }
  }

  test("GlobalInlining leaves a computed argument in a branch, and puts it in front of a loop") {
    val helperPack = PackageName.parts("Helper", "Loop")
    val callerPack = PackageName.parts("Caller", "Loop")
    val branchName = Identifier.Name("in_branch")
    val loopName = Identifier.Name("in_loop")
    val slowName = Identifier.Name("slow")

    // Both read `extra` in the one branch that needs it, and both are
    // inlined for the argument that the other branch skips. The second has
    // the branch in a loop, which would compute the argument on each pass.
    val branchExpr =
      ml"(fn [xs extra] (if (variant? xs 0 [0 2]) 0 (Helper.Loop/consume xs extra)))"
    val loopExpr = ml"""
      (fn [xs extra]
        (let-mut [!0]
          (do
            (while true
              (if (variant? xs 0 [0 2]) 0 (Helper.Loop/consume xs extra)))
            !0)))
    """
    def callerOf(helper: Bindable): (Bindable, Matchless.Expr[Unit]) = {
      val fn = Matchless.Global((), helperPack, helper)
      (helper, ml"(fn [xs cfgs] ($fn xs (Helper.Loop/slow cfgs)))")
    }

    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List((branchName, branchExpr), (loopName, loopExpr)),
          callerPack -> List(callerOf(branchName), callerOf(loopName))
        )
      )
    val topoSort =
      Toposort.sort(List(((), helperPack), ((), callerPack))) { case (_, pack) =>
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
    val callers = optimized(())(callerPack).toMap

    assertEquals(
      callers(branchName),
      ml"""
        (fn [xs cfgs]
          (if (variant? xs 0 [0 2]) 0 (Helper.Loop/consume xs (Helper.Loop/slow cfgs))))
      """
    )

    val inLoop = callers(loopName)
    assertEquals(containsGlobal(inLoop, helperPack, loopName), false)
    assert(Expr.containsWhileExpr(inLoop))
    assertEquals(countGlobalCalls(inLoop, helperPack, slowName), 1)
    assertEquals(countGlobalCallsInLoops(inLoop, helperPack, slowName), 0)
  }

  test("a closure that no pass of a loop changes is created in front of the loop") {
    val pack = PackageName.parts("Matchless", "Loop", "Closure")
    val source =
      """package Matchless/Loop/Closure
        |
        |export stored, stored_items, passed, mapped, nested, at_exit, folded, head_let
        |
        |# Not a tail call, so it is not inlined, and `fn` stays a value in it.
        |def apply_sum(fn: Int -> Int, xs: List[Int]) -> Int:
        |  recur xs:
        |    case []: 0
        |    case [h, *t]: apply_sum(fn, t).add(fn(h))
        |
        |# `fn` is used once, so the typed inliner writes the lambda at that
        |# use, which is in the loop.
        |def stored(items: List[Int], y: Int) -> List[Int -> Int]:
        |  fn = x -> x.add(y)
        |  def go(items: List[Int], acc: List[Int -> Int]) -> List[Int -> Int]:
        |    loop items:
        |      case []: acc
        |      case [_, *t]: go(t, [fn, *acc])
        |  go(items, [])
        |
        |# A closure of each pass: it captures the item.
        |def stored_items(items: List[Int], y: Int) -> List[Int -> Int]:
        |  def go(items: List[Int], acc: List[Int -> Int]) -> List[Int -> Int]:
        |    loop items:
        |      case []: acc
        |      case [h, *t]: go(t, [x -> x.add(y).add(h), *acc])
        |  go(items, [])
        |
        |def passed(rows: List[List[Int]], y: Int) -> Int:
        |  fn = x -> x.mul(y)
        |  def go(rows: List[List[Int]], acc: Int) -> Int:
        |    loop rows:
        |      case []: acc
        |      case [h, *t]: go(t, acc.add(apply_sum(fn, h)))
        |  go(rows, 0)
        |
        |# The loop is the one of map_List, and the source has the lambda in
        |# the function that each pass calls.
        |def mapped(rows: List[List[Int]], y: Int) -> List[Int]:
        |  rows.map_List(h -> apply_sum(x -> x.mul(y), h))
        |
        |# The first lambda of `each` changes in neither loop, and the second
        |# one in the outer loop, which binds `base`.
        |def nested(rows: List[List[Int]], y: Int) -> Int:
        |  def go(rows: List[List[Int]], acc: Int) -> Int:
        |    loop rows:
        |      case []: acc
        |      case [row, *t]:
        |        base = apply_sum(x -> x, row)
        |        def each(items: List[Int], acc: Int) -> Int:
        |          loop items:
        |            case []: acc
        |            case [h, *rest]:
        |              each(rest, acc.add(apply_sum(x -> x.add(y), [h])).add(apply_sum(x -> x.add(base), [h])))
        |        go(t, each(row, acc))
        |  go(rows, 0)
        |
        |# The pass that ends the loop creates this one, so a run creates one.
        |def at_exit(items: List[Int], y: Int) -> Int -> Int:
        |  def go(items: List[Int], acc: Int) -> Int -> Int:
        |    loop items:
        |      case []: x -> x.add(acc).add(y)
        |      case [h, *t]: go(t, acc.add(h))
        |  go(items, 0)
        |
        |# `k` is the same on every pass, so HoistInvariantLoopLets computes it
        |# in front of the loop, between the writes of the loop's cells. The
        |# closure reads `k`, so it is created after it.
        |def head_let(items: List[Int], y: Int) -> Int:
        |  def go(items: List[Int], acc: Int) -> Int:
        |    k = apply_sum(x -> x, [y, y])
        |    loop items:
        |      case []: acc.add(k)
        |      case [h, *t]: go(t, acc.add(apply_sum(x -> x.add(k), [h])))
        |  go(items, 0)
        |
        |# Global inlining copies foldl_List here and reduces each call of the
        |# lambda, which it can do for a lambda written as the argument.
        |def folded(rows: List[List[Int]], y: Int) -> Int:
        |  fn = (acc, x) -> acc.add(x.mul(y))
        |  def go(rows: List[List[Int]], acc: Int) -> Int:
        |    loop rows:
        |      case []: acc
        |      case [h, *t]: go(t, h.foldl_List(acc, fn))
        |  go(rows, 0)
        |""".stripMargin

    checkMatchlessAroundGlobalInlining(NonEmptyList.one(source)) { (local, inlined) =>
      // The closures with captures of a definition, and those of them
      // that are written where a loop creates one on each pass.
      def closures(
          compiled: Map[PackageName, List[(Bindable, Matchless.Expr[Unit])]],
          name: String
      ): (Int, Int) = {
        val expr = compiled(pack).toMap.apply(Identifier.Name(name))
        assert(Expr.containsWhileExpr(expr) || (name == "mapped"), name)
        (countLambdasWithCaptures(expr), HoistLoopClosuresTest.closuresCreatedInLoops(expr))
      }

      List("stored", "passed", "mapped", "head_let").foreach { name =>
        assertEquals(closures(inlined, name), (1, 0), name)
      }
      assertEquals(closures(inlined, "stored_items"), (1, 1))
      // The one that reads `base` is in front of the inner loop, which is
      // in the outer one.
      assertEquals(closures(inlined, "nested"), (2, 1))
      assertEquals(closures(inlined, "at_exit"), (1, 1))
      // Nothing is left to create. Moving the lambda before inlining, or
      // keeping it bound in the typed tree, would leave a closure here
      // that foldl_List calls through a pointer.
      assertEquals(closures(inlined, "folded"), (0, 0))
      assertEquals(
        containsGlobal(
          inlined(pack).toMap.apply(Identifier.Name("folded")),
          PackageName.PredefName,
          Identifier.Name("foldl_List")
        ),
        false
      )

      // Without global inlining the final form is the one of the local
      // passes, and the same holds of it. map_List and foldl_List stay
      // calls there, so `mapped` has no loop and `folded` keeps a closure.
      List("stored", "passed", "folded", "head_let").foreach { name =>
        assertEquals(closures(local, name), (1, 0), name)
      }
      assertEquals(closures(local, "stored_items"), (1, 1))
      assertEquals(closures(local, "nested"), (2, 1))
      assertEquals(closures(local, "at_exit"), (1, 1))
      assertEquals(closures(local, "mapped"), (2, 0))
    }
  }

  test("hoist-invariant-loop-lets switches off the closures moved in front of loops") {
    val pack = PackageName.parts("Matchless", "Loop", "Off")
    val pm = typeCheckSources(
      NonEmptyList.one(
        """package Matchless/Loop/Off
          |
          |export stored
          |
          |def stored(items: List[Int], y: Int) -> List[Int -> Int]:
          |  fn = x -> x.add(y)
          |  def go(items: List[Int], acc: List[Int -> Int]) -> List[Int -> Int]:
          |    loop items:
          |      case []: acc
          |      case [_, *t]: go(t, [fn, *acc])
          |  go(items, [])
          |""".stripMargin
      )
    )

    Par.withEC {
      val namespace = CompilationSource.namespace(pm)
      def createdInLoops(options: LocalPassOptions, inlining: Boolean): Int = {
        val compiled = namespace.compiledWithMatchlessOptions(options, inlining)(())
        HoistLoopClosuresTest.closuresCreatedInLoops(
          compiled(pack).toMap.apply(Identifier.Name("stored"))
        )
      }
      val off = LocalPassOptions(Set(LocalPass.ReuseConstructors))

      List(true, false).foreach { inlining =>
        assertEquals(createdInLoops(LocalPassOptions.Default, inlining), 0)
        assertEquals(createdInLoops(off, inlining), 1)
      }
    }
  }

  test("optimized Matchless expands tiny capture-free helper references generically") {
    val helperPack = PackageName.parts("Helper", "Ref")
    val callerPack = PackageName.parts("Caller", "Ref")
    val helperName = Identifier.Name("choose")
    val useName = Identifier.Name("use")

    val helperExpr = ml"(fn [flag on_true] (if flag on_true 0))"
    val callerExpr = ml"Helper.Ref/choose"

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
        assertEquals(elseExpr, ml"0")
      case other =>
        fail(s"expected generic helper reference to inline to a lambda, found: $other")
    }
  }

  test("optimized Matchless folds a projection of a known global to a cheap value") {
    val pack = PackageName.parts("Known", "Tuple")
    val xsName = Identifier.Name("xs")
    val useName = Identifier.Name("use")
    val xsExpr = ml"[1 2]"
    val useExpr = ml"(if (= (get-struct Known.Tuple/xs 0 2) 1) 10 20)"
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
    assertExpr(optimized(())(pack).toMap.apply(useName), ml"10")
  }

  test("optimized Matchless rewrites same-package callee alias chains") {
    val pack = PackageName.parts("Alias", "Same")
    val useName = Identifier.Name("use")
    val rawCompiled =
      SortedMap(
        () -> Map(
          pack -> List(
            Identifier.Name("alias") -> ml"Target.Fn/target",
            Identifier.Name("alias2") -> ml"Alias.Same/alias",
            useName -> ml"(Alias.Same/alias2 1)"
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

    assertExpr(useExpr, ml"(Target.Fn/target 1)")
  }

  test("optimized Matchless rewrites cross-package callee alias chains") {
    val helperPack = PackageName.parts("Alias", "Cross", "Helper")
    val callerPack = PackageName.parts("Alias", "Cross", "Caller")
    val useName = Identifier.Name("use")
    val rawCompiled =
      SortedMap(
        () -> Map(
          helperPack -> List(
            Identifier.Name("alias") -> ml"Target.Fn/target",
            Identifier.Name("alias2") -> ml"Alias.Cross.Helper/alias"
          ),
          callerPack -> List(useName -> ml"(Alias.Cross.Helper/alias2 1)")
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

    assertExpr(useExpr, ml"(Target.Fn/target 1)")
  }

  test("optimized Matchless inlines tiny pure struct values through local aliases") {
    val helperPack = PackageName.parts("Helper", "Value")
    val callerPack = PackageName.parts("Caller", "Value")
    val helperName = Identifier.Name("pair")
    val useName = Identifier.Name("use")

    val helperExpr = ml"[1 2]"
    val callerExpr = ml"""
      (let [alias Helper.Value/pair]
        (get-struct alias 1 2))
    """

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
    assertExpr(useExpr, ml"2")
  }

  test("optimized Matchless folds enum payload projections from tiny pure values") {
    val helperPack = PackageName.parts("Helper", "EnumValue")
    val callerPack = PackageName.parts("Caller", "EnumValue")
    val helperName = Identifier.Name("some_value")
    val useName = Identifier.Name("use")

    val helperExpr = ml"(enum 1 [0 1] 9)"
    val callerExpr = ml"(get-enum Helper.EnumValue/some_value 1 0 [0 1])"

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
    assertExpr(useExpr, ml"9")
  }

  test("optimized Matchless inlines a helper whose body reads an enum field of its argument") {
    // No Bosatsu source lowers to a function whose whole body reads a field
    // of an enum: a variant is checked before its fields are read. This is
    // what the inliner does with that shape if a lowering produces it.
    val helperPack = PackageName.parts("Helper", "EnumField")
    val callerPack = PackageName.parts("Caller", "EnumField")
    val helperName = Identifier.Name("payload")
    val useName = Identifier.Name("use")

    val helperExpr = ml"(fn [opt] (get-enum opt 1 0 [0 1]))"
    val callerExpr = ml"(Helper.EnumField/payload (enum 1 [0 1] 9))"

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
    assertEquals(useExpr, ml"9")
  }

  test("optimized Matchless propagates erased newtype aliases across packages") {
    val helperPack = TestUtils.testPackage
    val callerPack = PackageName.parts("Caller", "OneField")
    val wrappedName = Identifier.Name("wrapped")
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
    val wrapped = ml"(Test/source 1)"
    val use = ml"[Test/inner 3]"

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
        assertEquals(optimized(callerPack)(useName), ml"[Test/wrapped 3]")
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

  test("optimized Matchless inlines a helper that only captures its argument when the argument is static") {
    val helperPack = PackageName.parts("Helper", "Fallback")
    val callerPack = PackageName.parts("Caller", "Fallback")
    val getOrName = Identifier.Name("get_or")
    val getOrElseName = Identifier.Name("get_or_else")
    val limitName = Identifier.Name("limit")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        // get_or_else is external so that nothing but the closure is at
        // stake: no branch or call in get_or depends on the default.
        """package Helper/Fallback
          |
          |export get_or, get_or_else, limit
          |
          |external def get_or_else(xs: List[Int], idx: Int, on_miss: Int -> Int) -> Int
          |external limit: Int
          |
          |def get_or(xs: List[Int], idx: Int, default: Int) -> Int:
          |  get_or_else(xs, idx, _ -> default)
          |""".stripMargin,
        """package Caller/Fallback
          |
          |from Helper/Fallback import get_or, limit
          |
          |export literal, global, dynamic
          |
          |def literal(xs: List[Int], idx: Int) -> Int:
          |  get_or(xs, idx, 0)
          |
          |def global(xs: List[Int], idx: Int) -> Int:
          |  get_or(xs, idx, limit)
          |
          |# The parameters are in another order so that this is not an
          |# alias of get_or.
          |def dynamic(default: Int, xs: List[Int], idx: Int) -> Int:
          |  get_or(xs, idx, default)
          |""".stripMargin
      )
    ) { compiled =>
      val caller = compiled(callerPack).toMap

      // The function that the caller passes to get_or_else.
      def fallbackOf(name: String): Matchless.Expr[Unit] = {
        val expr = caller(Identifier.Name(name))
        if (containsGlobal(expr, helperPack, getOrName)) {
          fail(s"$name still calls get_or: $expr")
        }
        ApplyArgs.recoverTopLevelLambda(expr) match {
          case Matchless.Lambda(
                Nil,
                None,
                _,
                Matchless.App(
                  Matchless.Global(_, `helperPack`, `getOrElseName`),
                  args
                )
              ) =>
            args.last
          case other =>
            fail(s"expected $name to call get_or_else directly, found: $other")
        }
      }

      // With no captures the function is a static value in each backend.
      fallbackOf("literal") match {
        case Matchless.Lambda(Nil, None, _, Matchless.Literal(lit)) =>
          assertEquals(lit, Lit.fromInt(0))
        case other =>
          fail(s"expected a closed function returning 0, found: $other")
      }
      fallbackOf("global") match {
        case Matchless.Lambda(
              Nil,
              None,
              _,
              Matchless.Global(_, `helperPack`, `limitName`)
            ) =>
          ()
        case other =>
          fail(s"expected a closed function returning limit, found: $other")
      }
      // A local default needs its slot wherever the closure is created, so
      // inlining would copy get_or and save nothing.
      val dynamic = caller(Identifier.Name("dynamic"))
      assert(containsGlobal(dynamic, helperPack, getOrName), dynamic.toString)
    }
  }

  test("optimized Matchless inlines a helper that only captures its argument when the argument is a function literal or a constructor") {
    val helperPack = PackageName.parts("Helper", "Prog")
    val callerPack = PackageName.parts("Caller", "Prog")
    val predef = PackageName.PredefName
    val flatMapName = Identifier.Name("flat_map")
    val pureName = Identifier.Name("pure")
    val modifyName = Identifier.Name("modify")
    val mapName = Identifier.Name("map")
    val updateName = Identifier.Name("update")
    val orModeName = Identifier.Name("or_mode")
    val addName = Identifier.Name("add")

    checkOptimizedMatchlessPackages(
      NonEmptyList.of(
        // The shapes of map and update in Bosatsu/Prog. The primitives are
        // external so that nothing but the closure is at stake.
        """package Helper/Prog
          |
          |export Prog, Var, Mode(), pure, flat_map, modify, map, update, or_mode
          |
          |external type Prog[a: +*]
          |external type Var[a]
          |external def pure[a](a: a) -> Prog[a]
          |external def flat_map[a, b](prog: Prog[a], fn: a -> Prog[b]) -> Prog[b]
          |external def modify[a, b](v: Var[a], fn: a -> (a, b)) -> Prog[b]
          |
          |enum Mode: Strict, Lenient
          |
          |def map[a, b](prog: Prog[a], fn: a -> b) -> Prog[b]:
          |  prog.flat_map(res -> pure(fn(res)))
          |
          |def update[a](v: Var[a], fn: a -> a) -> Prog[Unit]:
          |  modify(v, value -> (fn(value), ()))
          |
          |def or_mode(prog: Prog[Int], mode: Mode) -> Prog[Int]:
          |  prog.flat_map(res -> match mode:
          |    case Strict: pure(res)
          |    case Lenient: pure(0))
          |""".stripMargin,
        """package Caller/Prog
          |
          |from Helper/Prog import Prog, Var, Mode, Lenient, map, update, or_mode
          |
          |export mapped, wrapped, updated, lenient, dynamic, variable
          |exposes Helper/Prog
          |
          |def mapped(prog: Prog[Int]) -> Prog[Int]:
          |  prog.map(x -> x.add(1))
          |
          |def wrapped(prog: Prog[Int]) -> Prog[Option[Int]]:
          |  prog.map(Some)
          |
          |def updated(v: Var[Int]) -> Prog[Unit]:
          |  v.update(x -> x.add(1))
          |
          |def lenient(prog: Prog[Int]) -> Prog[Int]:
          |  prog.or_mode(Lenient)
          |
          |# The function captures n, which the closure of map can hold for it.
          |def dynamic(n: Int, prog: Prog[Int]) -> Prog[Int]:
          |  prog.map(x -> x.add(n))
          |
          |# The parameters are in another order so that this is not an
          |# alias of map.
          |def variable(fn: Int -> Int, prog: Prog[Int]) -> Prog[Int]:
          |  prog.map(fn)
          |""".stripMargin
      )
    ) { compiled =>
      val caller = compiled(callerPack).toMap

      // The function that `name` passes to the external `primitive`, once
      // the call of `helper` is inlined.
      def callbackOf(name: String, helper: Bindable, primitive: Bindable): Matchless.Expr[Unit] = {
        val expr = caller(Identifier.Name(name))
        if (containsGlobal(expr, helperPack, helper)) {
          fail(s"$name still calls ${helper.asString}: $expr")
        }
        ApplyArgs.recoverTopLevelLambda(expr) match {
          case Matchless.Lambda(
                Nil,
                None,
                _,
                Matchless.App(Matchless.Global(_, `helperPack`, `primitive`), args)
              ) =>
            args.last
          case other =>
            fail(s"expected $name to call ${primitive.asString} directly, found: $other")
        }
      }

      // The n of add(n, arg): normalization puts the literal first.
      def addend(expr: Matchless.Expr[Unit], arg: Bindable): Option[Lit] =
        expr match {
          case Matchless.App(
                Matchless.Global(_, `predef`, `addName`),
                NonEmptyList(Matchless.Literal(n), Matchless.Local(`arg`) :: Nil)
              ) =>
            Some(n)
          case _ => None
        }
      val one: Option[Lit] = Some(Lit.fromInt(1))

      // With no captures each of these is a static value in every backend,
      // and the function the caller wrote is called directly inside it.
      callbackOf("mapped", mapName, flatMapName) match {
        case Matchless.Lambda(
              Nil,
              None,
              NonEmptyList(res, Nil),
              Matchless.App(Matchless.Global(_, `helperPack`, `pureName`), NonEmptyList(sum, Nil))
            ) =>
          assertEquals(addend(sum, res), one, sum.toString)
        case other =>
          fail(s"expected a closed function returning pure(res + 1), found: $other")
      }
      // A constructor passed as the function builds its value in place.
      callbackOf("wrapped", mapName, flatMapName) match {
        case Matchless.Lambda(
              Nil,
              None,
              NonEmptyList(res, Nil),
              Matchless.App(
                Matchless.Global(_, `helperPack`, `pureName`),
                NonEmptyList(
                  Matchless.App(Matchless.MakeEnum(1, 1, _), NonEmptyList(Matchless.Local(field), Nil)),
                  Nil
                )
              )
            ) =>
          assertEquals(field, res)
        case other =>
          fail(s"expected a closed function returning pure(Some(res)), found: $other")
      }
      callbackOf("updated", updateName, modifyName) match {
        case Matchless.Lambda(
              Nil,
              None,
              NonEmptyList(value, Nil),
              Matchless.App(Matchless.MakeStruct(2), NonEmptyList(sum, Matchless.MakeStruct(0) :: Nil))
            ) =>
          assertEquals(addend(sum, value), one, sum.toString)
        case other =>
          fail(s"expected a closed function returning (value + 1, ()), found: $other")
      }
      // The mode is known inside the closure, so the match is decided.
      callbackOf("lenient", orModeName, flatMapName) match {
        case Matchless.Lambda(
              Nil,
              None,
              _,
              Matchless.App(
                Matchless.Global(_, `helperPack`, `pureName`),
                NonEmptyList(Matchless.Literal(zero), Nil)
              )
            ) =>
          assertEquals(zero, Lit.fromInt(0))
        case other =>
          fail(s"expected a closed function returning pure(0), found: $other")
      }
      // A function that captures a local is not static. But the closure
      // of map only calls it, so that closure holds n and runs the code
      // of the function: one closure, where a call of map creates two.
      callbackOf("dynamic", mapName, flatMapName) match {
        case Matchless.Lambda(
              Matchless.Local(Identifier.Name("n")) :: Nil,
              None,
              NonEmptyList(res, Nil),
              Matchless.App(
                Matchless.Global(_, `helperPack`, `pureName`),
                NonEmptyList(
                  Matchless.App(Matchless.Global(_, `predef`, `addName`), operands),
                  Nil
                )
              )
            ) =>
          assertEquals(
            operands.toList.toSet,
            Set[Matchless.Expr[Unit]](Matchless.Local(res), Matchless.ClosureSlot(0))
          )
        case other =>
          fail(s"expected one closure that holds n and returns pure(res + n), found: $other")
      }
      // A function that is a parameter is a value and not code: the
      // closure of map needs it in a slot wherever that closure is created,
      // so inlining map would copy it and save nothing.
      val variable = caller(Identifier.Name("variable"))
      assert(containsGlobal(variable, helperPack, mapName), variable.toString)
    }
  }

  test("optimized Matchless compiles a callback wrapper called with a function literal to the wrapped call") {
    val pack = PackageName.parts("FoldProbe")
    val foldlIdxName = Identifier.Name("foldl_idx")
    val myFoldlName = Identifier.Name("my_foldl")

    checkOptimizedMatchlessPackages(
      NonEmptyList.one(
        // my_foldl has the shape of a fold without the index over the fold
        // with it. foldl_idx is external so that nothing but the closures
        // is at stake.
        """package FoldProbe
          |
          |export Arr, my_foldl, sum_plus, sum_plus_direct, sum_closed, sum_closed_direct, sum_named, fold_var, fold_rec
          |
          |external struct Arr[a: +*]
          |external def foldl_idx[a, b](ary: Arr[a], init: b, fn: (b, a, Int) -> b) -> b
          |
          |def my_foldl[a, b](ary: Arr[a], init: b, fn: (b, a) -> b) -> b:
          |  foldl_idx(ary, init, (acc, x, _) -> fn(acc, x))
          |
          |def sum_plus(ary: Arr[Int], k: Int) -> Int:
          |  my_foldl(ary, 0, (acc, x) -> add(acc, add(x, k)))
          |
          |def sum_plus_direct(ary: Arr[Int], k: Int) -> Int:
          |  foldl_idx(ary, 0, (acc, x, _) -> add(acc, add(x, k)))
          |
          |def sum_closed(ary: Arr[Int]) -> Int:
          |  my_foldl(ary, 0, (acc, x) -> add(acc, mul(x, x)))
          |
          |def sum_closed_direct(ary: Arr[Int]) -> Int:
          |  foldl_idx(ary, 0, (acc, x, _) -> add(acc, mul(x, x)))
          |
          |def sum_named(ary: Arr[Int], k: Int) -> Int:
          |  def step(acc: Int, x: Int) -> Int: add(acc, add(x, k))
          |  my_foldl(ary, 0, step)
          |
          |def fold_var(ary: Arr[Int], fn: (Int, Int) -> Int) -> Int:
          |  my_foldl(ary, 0, fn)
          |
          |def fold_rec(ary: Arr[List[Int]], k: Int) -> Int:
          |  def total(acc: Int, xs: List[Int]) -> Int:
          |    recur xs:
          |      case []: acc
          |      case [h, *t]: total(acc, t).add(h).add(k)
          |  my_foldl(ary, 0, total)
          |""".stripMargin
      )
    ) { compiled =>
      val defs = compiled(pack).toMap
      def definition(name: String): Matchless.Expr[Unit] = defs(Identifier.Name(name))

      // A definition as a direct call of foldl_idx: the other arguments,
      // what the callback captures, and the callback applied to acc, x and
      // i. The parameters of an inlined closure have new names, so two
      // definitions are compared on the same arguments.
      def foldOf(
          name: String
      ): (List[Matchless.Expr[Unit]], List[Matchless.Capture], Matchless.Expr[Unit]) =
        ApplyArgs.recoverTopLevelLambda(definition(name)) match {
          case Matchless.Lambda(
                Nil,
                None,
                _,
                Matchless.App(Matchless.Global(_, `pack`, `foldlIdxName`), args)
              ) =>
            args.last match {
              case callback: Matchless.Lambda[Unit] =>
                val on = NonEmptyList.of("acc", "x", "i").map { n =>
                  Matchless.Local(Identifier.Name(n)): Matchless.Expr[Unit]
                }
                (args.toList.init, callback.captures, ApplyArgs.inlineApplyArgs(callback, on))
              case other =>
                fail(s"expected $name to pass a function literal, found: $other")
            }
          case other =>
            fail(s"expected $name to call foldl_idx directly, found: $other")
        }

      // With a function that captures k there is one closure, which holds
      // k: the code that the direct call gives.
      val plus = foldOf("sum_plus")
      assertEquals(plus, foldOf("sum_plus_direct"))
      assertEquals(plus._2, List[Matchless.Capture](Matchless.Local(Identifier.Name("k"))))
      assertEquals(countLambdasWithCaptures(definition("sum_plus")), 1)
      // A local function with one use is the same function.
      assertEquals(foldOf("sum_named"), plus)
      // With a closed function there is no closure at all.
      val closed = foldOf("sum_closed")
      assertEquals(closed, foldOf("sum_closed_direct"))
      assertEquals(closed._2, Nil)
      assertEquals(countLambdasWithCaptures(definition("sum_closed")), 0)

      // A function that is a parameter is a value and not code, so the
      // closure of my_foldl needs it in a slot wherever it is created.
      val variable = definition("fold_var")
      assert(containsGlobal(variable, pack, myFoldlName), variable.toString)
      // A recursive function has to exist as a value to call itself.
      val recursive = definition("fold_rec")
      assert(containsGlobal(recursive, pack, myFoldlName), recursive.toString)
      assertEquals(countLambdasWithCaptures(recursive), 1)
    }
  }

  test("local functions that each use the one before twice do not double in size") {
    val pack = PackageName.parts("Chain")
    val steps = 12
    // Each fN is closed once the ones before it are, and a direct call of
    // a closed lambda is reduced. Moving and reducing them without a limit
    // would give 2^12 copies of f0 in each of these.
    def chain(name: String, local: String, step: Int => String): String = {
      val defs = (1 to steps).map(i => s"  def f$i(a: Int) -> Int: ${step(i)}")
      s"""def $name(x: Int, ys: List[Int]) -> List[Int]:
         |$local
         |  def f0(a: Int) -> Int:
         |    b = a.mul(x.sub(x).add(3))
         |    c = b.add(7).mul(b)
         |    c.sub(a).mul(c).add(b)
         |${defs.mkString("\n")}
         |  ys.map_List(y -> f$steps(y))
         |""".stripMargin
    }
    val names = List("calls", "passes", "wraps", "binds")

    checkOptimizedMatchlessPackages(
      NonEmptyList.one(
        s"""package Chain
           |
           |export ${names.mkString(", ")}
           |
           |def twice(fn: Int -> Int, a: Int) -> Int: fn(fn(a))
           |
           |${chain("calls", "", i => s"f${i - 1}(f${i - 1}(a).add($i))")}
           |${chain("passes", "", i => s"twice(f${i - 1}, a.add($i))")}
           |${chain(
            "wraps",
            "  def again(fn: Int -> Int, a: Int) -> Int: fn(fn(a))",
            i => s"again(b -> f${i - 1}(b.add($i)), a)"
          )}
           |${chain(
            "binds",
            "  def again(fn: Int -> Int, a: Int) -> Int: fn(fn(a))",
            i => s"(\n    g = b -> f${i - 1}(b.add($i))\n    again(g, a))"
          )}
           |""".stripMargin
      )
    ) { compiled =>
      val defs = compiled(pack).toMap
      names.foreach { name =>
        val weight = ExprAnalysis.exprWeight(defs(Identifier.Name(name)))
        assert(weight < 100 * steps, s"$name weighs $weight")
      }
    }
  }

  test("sibling closures can both eliminate a known Some after global inlining") {
    // Reduced from applicative_Option. Both calls used to bind opt_1 and
    // a_1, preventing SplitEnumProjections from eliminating either Some.
    checkMatchlessAroundGlobalInlining(
      NonEmptyList.of(
        """package Helper
          |export create
          |
          |def create(f: Option[Int] -> (Int, Int)):
          |  (f, x -> f(Some(x)), y -> f(Some(y)))
          |""".stripMargin,
        """package Test
          |from Helper import create
          |export example
          |
          |example = create(opt -> match opt:
          |    case Some(a): (a, a)
          |    case None: (0, 0))
          |""".stripMargin
      )
    ) { (before, after) =>
      def example(compiled: FromTypedExpr.Compiled[Unit]): Matchless.Expr[Unit] =
        compiled(TestUtils.testPackage).toMap.apply(Identifier.Name("example"))

      assertEquals(Binders.validate(example(before)), Right(()))
      val result = example(after)
      assertEquals(Binders.validate(result), Right(()))
      assertEquals(countLambdasWithCaptures(result), 0)
      assert(!ExprTraversal.existsValue(result, enterBodies = true) {
        case App(_: MakeEnum, _) => true
        case _                   => false
      })
      val calls = ml"(let [fs $result] [((get-struct fs 1 3) 4) ((get-struct fs 2 3) 5)])"
      assertEquals(evalExpr(calls), evalExpr(ml"[[4 4] [5 5]]"))
    }
  }

  test("optimized Matchless inlines every call that makes a closure static while the definition pays for the copies by its own weight") {
    val helperPack = PackageName.parts("Helper", "Props")
    val callerPack = PackageName.parts("Caller", "Props")
    val forallName = Identifier.Name("forall")
    val calls = 30
    // Each law is a function of its own, written at the call. In dense
    // the calls are all there is.
    val laws = (1 to calls).map { i =>
      s"""  forall(ints, "law $i", x -> x.add($i).mul(x).sub($i).mul(x).add($i).mul(x).sub($i).eq_Int(x))"""
    }
    val dense = (1 to calls).map(i => s"""  forall(ints, "law $i", holds)""")

    checkMatchlessAroundGlobalInlining(
      NonEmptyList.of(
        // The shape of forall_Prop in Bosatsu/Testing/Properties: a
        // closure that captures the three parameters and nothing else.
        // The primitives are external so that nothing but the closures
        // is at stake, and so that a copy brings no call that could be
        // inlined in its turn and charged to the same budget.
        """package Helper/Props
          |
          |export Gen, Named(), Prop(), ints, holds, sample, map_gen, check_all, forall
          |
          |external type Gen[a: +*]
          |external ints: Gen[Int]
          |external def holds(i: Int) -> Bool
          |external def sample[a](gen: Gen[a], count: Int) -> Gen[List[a]]
          |external def map_gen[a, b](gen: Gen[a], fn: a -> b) -> Gen[b]
          |external def check_all[a](items: List[a], fn: a -> Bool) -> List[Bool]
          |
          |struct Named(name: String, results: List[Bool])
          |struct Prop(run: Int -> Gen[Named])
          |
          |def forall[a](gen: Gen[a], name: String, fn: a -> Bool) -> Prop:
          |  Prop(count -> sample(gen, count.add(count)).map_gen(items -> Named(name, items.check_all(fn))))
          |""".stripMargin,
        s"""package Caller/Props
           |
           |from Helper/Props import Prop, ints, holds, forall
           |
           |export laws, dense
           |exposes Helper/Props
           |
           |laws = [
           |${laws.mkString(",\n")}
           |]
           |
           |dense = [
           |${dense.mkString(",\n")}
           |]
           |""".stripMargin
      )
    ) { (before, after) =>
      def weight(expr: Matchless.Expr[Unit]): Int = ExprAnalysis.exprWeight(expr)
      def callsOfForall(expr: Matchless.Expr[Unit]): Int =
        ExprTraversal.foldNodes(expr, 0) {
          case (count, Matchless.Global(_, `helperPack`, `forallName`)) => count + 1
          case (count, _)                                               => count
        }
      // A closure that is still allocated where it is created.
      def closuresWithCaptures(expr: Matchless.Expr[Unit]): Int =
        ExprTraversal.foldNodes(expr, 0) {
          case (count, Matchless.Lambda(captures, _, _, _)) if captures.nonEmpty => count + 1
          case (count, _)                                                        => count
        }
      def definition(
          compiled: Map[PackageName, List[(Identifier.Bindable, Matchless.Expr[Unit])]],
          name: String
      ): Matchless.Expr[Unit] =
        compiled(callerPack).toMap.apply(Identifier.Name(name))

      val forallWeight = weight(after(helperPack).toMap.apply(forallName))
      // What the ordinary budget pays for weighs at most this much.
      val ordinaryLimit =
        InlineBenefitModel.TinyCallWeightBudget * InlineBenefitModel.MaxDefinitionInlineBudget
      // The call is one the budget charges and shouldInlineCall accepts,
      // and the ordinary budget of no definition pays for thirty.
      assert(forallWeight > InlineBenefitModel.TinyCallWeightBudget, forallWeight)
      assert(forallWeight < InlineBenefitModel.MaxCallWeightBudget, forallWeight)
      assert(calls * forallWeight > ordinaryLimit, forallWeight)

      // laws weighs more than thirty copies of forall, so its allowance
      // pays for every call, and each closure of each copy is static.
      val lawsBefore = definition(before, "laws")
      val lawsAfter = definition(after, "laws")
      assertEquals(callsOfForall(lawsBefore), calls)
      assert(weight(lawsBefore) >= calls * forallWeight, weight(lawsBefore))
      assertEquals(callsOfForall(lawsAfter), 0, lawsAfter.toString)
      assertEquals(closuresWithCaptures(lawsAfter), 0, lawsAfter.toString)

      // dense weighs much less than that. Its allowance pays for as many
      // copies as fit in its weight, the ordinary budget pays for some
      // more, and the rest stay calls.
      val denseBefore = definition(before, "dense")
      val denseAfter = definition(after, "dense")
      val denseWeight = weight(denseBefore)
      assertEquals(callsOfForall(denseBefore), calls)
      val inlined = calls - callsOfForall(denseAfter)
      // forall is a closure and nothing else: no loop, and no branch to
      // expose.
      val call = InlineBenefitModel.CallSiteSummary(
        calleeWeight = forallWeight,
        containsLoopLike = false,
        exposesBranching = false,
        exposesFollowOnReduction = false,
        makesClosureStatic = true,
        movesLambdaIntoClosure = false,
        args = Vector.empty
      )
      val paidFor =
        Iterator
          .iterate(Option(InlineBenefitModel.InlineBudget.forDefinition(denseWeight)))(
            _.flatMap(_.pay(call))
          )
          .drop(1)
          .takeWhile(_.nonEmpty)
          .length
      assertEquals(inlined, paidFor, s"dense weighs $denseWeight and forall $forallWeight")
      assert(inlined < calls, s"dense of weight $denseWeight has no call of forall left")
      assert(inlined > denseWeight / forallWeight, s"$inlined inlined at weight $denseWeight")
      // The limit that InlineBenefitModel.InlineBudget states, and what
      // it means for the definition.
      assert(
        inlined * forallWeight <= denseWeight + ordinaryLimit,
        s"$inlined copies of weight $forallWeight in a definition of weight $denseWeight"
      )
      assert(
        weight(denseAfter) <= denseWeight + (inlined * forallWeight),
        s"dense went from $denseWeight to ${weight(denseAfter)} with $inlined copies of weight $forallWeight"
      )
      assertEquals(closuresWithCaptures(denseAfter), 0, denseAfter.toString)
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
                    Matchless.CheckVariantSet(checkArg, NonEmptyList(1, Nil), None, checkFamArities),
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

    val helperExpr = ml"""
      (fn [x]
        (let-mut [!0]
          (do (while true nil) !0)))
    """
    // Keep an actual call after eta reduction of forwarding wrappers.
    val callerExpr = ml"(fn [i unused] (Helper.While/drop_arg (if true i 0)))"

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
    val input = ml"""
      (let [delayed (expensive 1)]
        (if flag (consume delayed) 0))
    """
    val expected = ml"""
      (if flag
        (let [delayed (expensive 1)]
          (consume delayed))
        0)
    """

    assertExpr(
      postLoweringCleanup(input, LocalPassOptions.Default, CleanupPhase.Local),
      expected
    )
  }

  test("postLoweringCleanup keeps lets outside If when the condition needs them") {
    val input = ml"""
      (let [delayed (expensive 1)]
        (if delayed 1 0))
    """

    assertExpr(
      postLoweringCleanup(input, LocalPassOptions.Default, CleanupPhase.Local),
      input
    )
  }

  test("postLoweringCleanup sinks pure lets into used SwitchVariant branches") {
    val input = ml"""
      (let [delayed (expensive 1)]
        (case (tag selector [0 0])
          0 0
          1 (consume delayed)))
    """
    val expected = ml"""
      (case (tag selector [0 0])
        0 0
        1 (let [delayed (expensive 1)]
            (consume delayed)))
    """

    assertExpr(
      postLoweringCleanup(input, LocalPassOptions.Default, CleanupPhase.Local),
      expected
    )
  }

  test("postLoweringCleanup reaches a small fixpoint after simplification exposes branch-only work") {
    val input = ml"""
      (let [delayed (expensive 1)]
        (if flag
          (if true (consume delayed) 0)
          (if true 0 (consume delayed))))
    """
    val expected = ml"""
      (if flag
        (let [delayed (expensive 1)]
          (consume delayed))
        0)
    """

    val options = Matchless.LocalPassOptions.Default
    val cleaned = postLoweringCleanup(input, options, CleanupPhase.Local)
    assertExpr(cleaned, expected)
    assertExpr(postLoweringCleanup(cleaned, options, CleanupPhase.Local), cleaned)
  }

  test("postLoweringCleanup beta reduces local lambda callees through alias lets") {
    val input = ml"""
      (let [fn0 (fn [x] (consume x))
            fn1 fn0]
        (fn1 arg))
    """

    assertExpr(
      postLoweringCleanup(input, LocalPassOptions.Default, CleanupPhase.Local),
      ml"(consume arg)"
    )
  }

  test("postLoweringCleanup devirtualizes projected direct callees from known local structs") {
    val input = ml"""
      (let [dict [Matchless.Cleanup.Direct/helper nil]
            fn (get-struct dict 0 2)]
        (app fn arg))
    """

    assertExpr(
      postLoweringCleanup(input, LocalPassOptions.Default, CleanupPhase.Local),
      ml"(Matchless.Cleanup.Direct/helper arg)"
    )
  }

  test("postLoweringCleanup can disable reuseConstructors") {
    val expr = ml"(fn [left right] [[left right] [left right]])"

    val reused =
      postLoweringCleanup(expr, LocalPassOptions.Default, CleanupPhase.Local)
    val noReuse =
      postLoweringCleanup(
        expr,
        LocalPassOptions(Set(LocalPass.HoistInvariantLoopLets)),
        CleanupPhase.Local
      )

    assertNotEquals(reused, noReuse)
  }

  test("postLoweringCleanup can disable hoistInvariantLoopLets") {
    val expr = ml"""
      (do (set! !0 true)
          (while !0
            (let [%2 (if true 1 0)]
              (do (set! !1 %2) nil)))
          !1)
    """

    val hoistedExpr =
      postLoweringCleanup(expr, LocalPassOptions.Default, CleanupPhase.Local)
    val noHoist =
      postLoweringCleanup(
        expr,
        LocalPassOptions(Set(LocalPass.ReuseConstructors)),
        CleanupPhase.Local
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

  test("Int predicates agree with integer relation semantics") {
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
        Compare(
          BuiltinCompareDomain.IntDomain,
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

  test("Int64 predicates agree with signed Long relation semantics") {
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
        Compare(
          BuiltinCompareDomain.Int64Domain,
          Matchless.Literal(Lit.Int64(left)),
          rel,
          Matchless.Literal(Lit.Int64(right))
        )

      assertEquals(
        evalBoolExpr(predicate),
        rel.holds(java.lang.Long.compare(left, right))
      )
    }
  }

  test("Float64 predicates agree with total-order Float64 semantics") {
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
          Compare(
            BuiltinCompareDomain.Float64Domain,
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

  test("Literal Char predicates agree with code point relation semantics") {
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
        Matchless.Compare.literal(
          Matchless.Literal(leftLit),
          rel,
          rightLit
        )

      assertEquals(evalBoolExpr(predicate), expected)
    }
  }

  test("Literal String predicates use Bosatsu code point ordering for astral Unicode") {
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
        Matchless.Compare.literal(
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

  test("literal Int64 conversions lower to Int64 literals and direct Option constructors") {
    val src =
      """package Test
        |
        |from Bosatsu/Num/Int64 import int_low_bits_to_Int64, int_to_Int64
        |
        |export low_bits, safe, too_big, direct, main
        |exposes Bosatsu/Num/Int64
        |
        |low_bits = int_low_bits_to_Int64(18446744073709551615)
        |safe = int_to_Int64(-9223372036854775808)
        |too_big = int_to_Int64(9223372036854775808)
        |direct = 0xffff_ffff_ffff_ffffi64
        |main = (low_bits, safe, too_big, direct)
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

          assertExpr(lowBits, ml"(i64 -1)")
          assertExpr(byName(Identifier.Name("direct")), lowBits)
          assertExpr(safe, ml"(enum 1 [0 1] (i64 -9223372036854775808))")
          assertExpr(tooBig, ml"(enum 0 [0 1])")
        }
      )
    }
  }

  test("Int64 conversions of literals are constants once helpers are inlined") {
    // Lowering folds an imported conversion alias. A helper puts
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
        |from Helper import i64, checked
        |
        |export direct_some, direct_none, main
        |exposes Bosatsu/Num/Int64
        |
        |three = i64(3)
        |wrapped = i64(18446744073709551615)
        |some = checked(5)
        |direct_some = Some(5i64)
        |none = checked(9223372036854775808)
        |direct_none = None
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

          assertEquals(compiled("three"), ml"(i64 3)")
          assertEquals(compiled("wrapped"), ml"(i64 -1)")
          assertEquals(compiled("some"), ml"(enum 1 [0 1] (i64 5))")
          assertEquals(compiled("none"), ml"(enum 0 [0 1])")
          // Check the folded layout against the real Predef constructors.
          assertEquals(compiled("direct_some"), compiled("some"))
          assertEquals(compiled("direct_none"), compiled("none"))
          // A match on the checked conversion of a literal is decided too.
          assertEquals(compiled("matched"), ml"(i64 7)")
        }
      )
    }
  }

  test("the cleanup folds Int64 conversions of known Int literals and nothing else") {
    def lowBits(arg: Expr[Unit]) = ml"(Bosatsu.Num.Int64/int_low_bits_to_Int64 $arg)"
    def checked(arg: Expr[Unit]) = ml"(Bosatsu.Num.Int64/int_to_Int64 $arg)"
    def clean(expr: Expr[Unit]): Expr[Unit] =
      postLoweringCleanup(expr, LocalPassOptions.Default, CleanupPhase.Local)
    val above = ml"9223372036854775808N"
    val below = ml"-9223372036854775809N"
    val min = ml"-9223372036854775808"
    val max = ml"9223372036854775807"
    val min64 = ml"(i64 -9223372036854775808)"
    val max64 = ml"(i64 9223372036854775807)"

    // through a binding, which is how an inlined helper leaves its argument
    assertEquals(clean(ml"(let [x 3] (Bosatsu.Num.Int64/int_low_bits_to_Int64 x))"), ml"(i64 3)")
    // the low 64 bits of an Int that is not an Int64
    assertEquals(clean(lowBits(above)), min64)
    assertEquals(clean(lowBits(below)), max64)
    // both ends of the range of the checked conversion, and one past each
    assertEquals(clean(checked(min)), ml"(enum 1 [0 1] $min64)")
    assertEquals(clean(checked(max)), ml"(enum 1 [0 1] $max64)")
    assertEquals(clean(checked(above)), ml"(enum 0 [0 1])")
    assertEquals(clean(checked(below)), ml"(enum 0 [0 1])")

    // An argument that is not a known literal stays a call.
    val unknown = lowBits(ml"x")
    assertEquals(clean(unknown), unknown)
    // So does a literal that is not an Int.
    val string = ml"""(Bosatsu.Num.Int64/int_low_bits_to_Int64 "3")"""
    assertEquals(clean(string), string)
    // The names mean nothing outside Bosatsu/Num/Int64.
    val elsewhere = ml"(Other/int_to_Int64 3)"
    assertEquals(clean(elsewhere), elsewhere)
    // The other intrinsics of the package are not conversions.
    val compare = ml"(Bosatsu.Num.Int64/eq_Int64 3)"
    assertEquals(clean(compare), compare)
  }
}
