package dev.bosatsu

import cats.{Defer, Monad, Monoid, Order}
import cats.data.{Chain, NonEmptyList, OptionT, WriterT}
import dev.bosatsu.pattern.StrPart
import dev.bosatsu.rankn.{DataRepr, Type, RefSpace}

import Identifier.{Bindable, Constructor}

import cats.implicits._

object Matchless {
  private val PostLoweringCleanupMaxRounds = 4
  private val MaxConstructorReuseWeight = 512

  private[bosatsu] enum LocalPass(val cliName: String) derives CanEqual {
    case HoistInvariantLoopLets extends LocalPass("hoist-invariant-loop-lets")
    case ReuseConstructors extends LocalPass("reuse-constructors")
  }
  private[bosatsu] object LocalPass {
    val ordered: List[LocalPass] = values.toList
    val defaultSet: Set[LocalPass] = ordered.toSet

    def fromCliName(name: String): Option[LocalPass] =
      ordered.find(_.cliName == name)
  }

  private[bosatsu] enum Pass(val cliName: String) derives CanEqual {
    case HoistInvariantLoopLets extends Pass("hoist-invariant-loop-lets")
    case ReuseConstructors extends Pass("reuse-constructors")
    case GlobalInlining extends Pass("global-inlining")
  }
  private[bosatsu] object Pass {
    val ordered: List[Pass] = values.toList
    val defaultSet: Set[Pass] = ordered.toSet

    def fromCliName(name: String): Option[Pass] =
      ordered.find(_.cliName == name)
  }

  private[bosatsu] final case class LocalPassOptions(enabled: Set[LocalPass]) {
    def enables(pass: LocalPass): Boolean =
      enabled(pass)

    def enabledPasses: List[LocalPass] =
      LocalPass.ordered.filter(enabled)
  }
  private[bosatsu] object LocalPassOptions {
    val Default: LocalPassOptions =
      LocalPassOptions(LocalPass.defaultSet)
    val None: LocalPassOptions =
      LocalPassOptions(Set.empty)
  }

  private[bosatsu] final case class PassOptions(enabled: Set[Pass]) {
    def enables(pass: Pass): Boolean =
      enabled(pass)

    def enabledPasses: List[Pass] =
      Pass.ordered.filter(enabled)

    def localPassOptions: LocalPassOptions =
      LocalPassOptions(
        enabled.collect {
          case Pass.HoistInvariantLoopLets =>
            LocalPass.HoistInvariantLoopLets
          case Pass.ReuseConstructors      =>
            LocalPass.ReuseConstructors
        }
      )

    def enableGlobalInlining: Boolean =
      enables(Pass.GlobalInlining)
  }
  private[bosatsu] object PassOptions {
    val Default: PassOptions =
      PassOptions(Pass.defaultSet)
  }

  sealed abstract class Expr[+A] derives CanEqual
  object Expr {
    private def exprTag[A](expr: Expr[A]): Int =
      expr match {
        case _: Lambda[?]           => 0
        case _: WhileExpr[?]        => 1
        case _: Global[?]           => 2
        case Local(_)               => 3
        case ClosureSlot(_)         => 4
        case LocalAnon(_)           => 5
        case LocalAnonMut(_)        => 6
        case _: App[?]              => 7
        case _: Let[?]              => 8
        case _: LetMut[?]           => 9
        case _: If[?]               => 10
        case _: SwitchVariant[?]    => 11
        case _: Always[?]           => 12
        case _: GetEnumElement[?]   => 13
        case _: GetStructElement[?] => 14
        case Literal(_)             => 15
        case LitInt64(_)            => 16
        case _: MakeEnum            => 17
        case _: MakeStruct          => 18
        case ZeroNat                => 19
        case SuccNat                => 20
        case _: PrevNat[?]          => 21
      }

    private given Order[LocalAnon] = Order.by(_.ident)
    private given Order[LocalAnonMut] = Order.by(_.ident)
    private given Order[Bindable] = Identifier.Bindable.bindableOrder
    private given Order[Either[LocalAnon, Bindable]] =
      Order[Either[LocalAnon, Bindable]]
    private given Order[Lit] = Order.fromOrdering(using Lit.litOrdering)

    given exprOrder[A: Order]: Order[Expr[A]] with {
      @annotation.tailrec
      private def compareApp2(left: Expr[A], right: Expr[A]): Int =
        (left, right) match {
          case (
                App(fnL, NonEmptyList(argL, tailL :: Nil)),
                App(fnR, NonEmptyList(argR, tailR :: Nil))
              ) =>
            val fnCmp = compareExpr(fnL, fnR)
            if (fnCmp != 0) fnCmp
            else {
              val argCmp = compareExpr(argL, argR)
              if (argCmp != 0) argCmp
              else compareApp2(tailL, tailR)
            }
          case _ =>
            compareExpr(left, right)
        }

      private def compareExpr(left: Expr[A], right: Expr[A]): Int =
        (left, right) match {
          case (
                Lambda(capturesL, recNameL, argsL, bodyL),
                Lambda(capturesR, recNameR, argsR, bodyR)
              ) =>
            val c1 = Order[List[Expr[A]]].compare(capturesL, capturesR)
            if (c1 != 0) c1
            else {
              val c2 = Order[Option[Bindable]].compare(recNameL, recNameR)
              if (c2 != 0) c2
              else {
                val c3 = Order[NonEmptyList[Bindable]].compare(argsL, argsR)
                if (c3 != 0) c3
                else compareExpr(bodyL, bodyR)
              }
            }

          case (
                WhileExpr(condL, effectExprL, resultL),
                WhileExpr(condR, effectExprR, resultR)
              ) =>
            val c1 = Order[BoolExpr[A]].compare(condL, condR)
            if (c1 != 0) c1
            else {
              val c2 = compareExpr(effectExprL, effectExprR)
              if (c2 != 0) c2
              else Order[LocalAnonMut].compare(resultL, resultR)
            }

          case (
                Global(fromL, packL, nameL),
                Global(fromR, packR, nameR)
              ) =>
            val c1 = Order[A].compare(fromL, fromR)
            if (c1 != 0) c1
            else {
              val c2 = Order[PackageName].compare(packL, packR)
              if (c2 != 0) c2
              else Order[Bindable].compare(nameL, nameR)
            }

          case (Local(left), Local(right)) =>
            Order[Bindable].compare(left, right)

          case (ClosureSlot(left), ClosureSlot(right)) =>
            java.lang.Integer.compare(left, right)

          case (LocalAnon(left), LocalAnon(right)) =>
            java.lang.Long.compare(left, right)

          case (LocalAnonMut(left), LocalAnonMut(right)) =>
            java.lang.Long.compare(left, right)

          case (App(_, NonEmptyList(_, _ :: Nil)), App(_, NonEmptyList(_, _ :: Nil))) =>
            compareApp2(left, right)
          case (App(fnL, argsL), App(fnR, argsR)) =>
            val c1 = compareExpr(fnL, fnR)
            if (c1 != 0) c1
            else Order[NonEmptyList[Expr[A]]].compare(argsL, argsR)

          case (Let(argL, valueL, inL), Let(argR, valueR, inR)) =>
            val c1 = Order[Either[LocalAnon, Bindable]].compare(argL, argR)
            if (c1 != 0) c1
            else {
              val c2 = compareExpr(valueL, valueR)
              if (c2 != 0) c2
              else compareExpr(inL, inR)
            }

          case (LetMut(nameL, spanL), LetMut(nameR, spanR)) =>
            val c1 = Order[LocalAnonMut].compare(nameL, nameR)
            if (c1 != 0) c1
            else compareExpr(spanL, spanR)

          case (If(condL, thenL, elseL), If(condR, thenR, elseR)) =>
            val c1 = Order[BoolExpr[A]].compare(condL, condR)
            if (c1 != 0) c1
            else {
              val c2 = compareExpr(thenL, thenR)
              if (c2 != 0) c2
              else compareExpr(elseL, elseR)
            }

          case (
                SwitchVariant(onL, famAritiesL, casesL, defaultL),
                SwitchVariant(onR, famAritiesR, casesR, defaultR)
              ) =>
            val c1 = compareExpr(onL, onR)
            if (c1 != 0) c1
            else {
              val c2 = Order[List[Int]].compare(famAritiesL, famAritiesR)
              if (c2 != 0) c2
              else {
                val c3 =
                  Order[NonEmptyList[(Int, Expr[A])]].compare(casesL, casesR)
                if (c3 != 0) c3
                else Order[Option[Expr[A]]].compare(defaultL, defaultR)
              }
            }

          case (Always(condL, thenL), Always(condR, thenR)) =>
            val c1 = Order[BoolExpr[A]].compare(condL, condR)
            if (c1 != 0) c1
            else compareExpr(thenL, thenR)

          case (
                GetEnumElement(argL, variantL, indexL, sizeL, _),
                GetEnumElement(argR, variantR, indexR, sizeR, _)
              ) =>
            val c1 = compareExpr(argL, argR)
            if (c1 != 0) c1
            else {
              val c2 = java.lang.Integer.compare(variantL, variantR)
              if (c2 != 0) c2
              else {
                val c3 = java.lang.Integer.compare(indexL, indexR)
                if (c3 != 0) c3
                else java.lang.Integer.compare(sizeL, sizeR)
              }
            }

          case (
                GetStructElement(argL, indexL, sizeL),
                GetStructElement(argR, indexR, sizeR)
              ) =>
            val c1 = compareExpr(argL, argR)
            if (c1 != 0) c1
            else {
              val c2 = java.lang.Integer.compare(indexL, indexR)
              if (c2 != 0) c2
              else java.lang.Integer.compare(sizeL, sizeR)
            }

          case (Literal(left), Literal(right)) =>
            Order[Lit].compare(left, right)

          case (LitInt64(left), LitInt64(right)) =>
            java.lang.Long.compare(left, right)

          case (
                MakeEnum(variantL, arityL, famAritiesL),
                MakeEnum(variantR, arityR, famAritiesR)
              ) =>
            val c1 = java.lang.Integer.compare(variantL, variantR)
            if (c1 != 0) c1
            else {
              val c2 = java.lang.Integer.compare(arityL, arityR)
              if (c2 != 0) c2
              else Order[List[Int]].compare(famAritiesL, famAritiesR)
            }

          case (MakeStruct(arityL), MakeStruct(arityR)) =>
            java.lang.Integer.compare(arityL, arityR)

          case (ZeroNat, ZeroNat) =>
            0

          case (SuccNat, SuccNat) =>
            0

          case (PrevNat(ofL), PrevNat(ofR)) =>
            compareExpr(ofL, ofR)

          case _ =>
            java.lang.Integer.compare(exprTag(left), exprTag(right))
        }

      def compare(left: Expr[A], right: Expr[A]): Int =
        compareExpr(left, right)
    }

    def containsWhileExpr[A](expr: Expr[A]): Boolean = {
      def loopExpr(e: Expr[A]): Boolean =
        e match {
          case WhileExpr(_, _, _) =>
            true
          case Lambda(captures, _, _, body) =>
            captures.exists(loopExpr) || loopExpr(body)
          case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
            existsApp2(app)(loopExpr)
          case App(fn, args) =>
            loopExpr(fn) || args.exists(loopExpr)
          case Let(_, value, in) =>
            loopExpr(value) || loopExpr(in)
          case LetMut(_, in) =>
            loopExpr(in)
          case If(cond, thenExpr, elseExpr) =>
            loopBool(cond) || loopExpr(thenExpr) || loopExpr(elseExpr)
          case SwitchVariant(on, _, cases, default) =>
            loopExpr(on) || cases.exists { case (_, branch) =>
              loopExpr(branch)
            } || default.exists(loopExpr)
          case Always(cond, thenExpr) =>
            loopBool(cond) || loopExpr(thenExpr)
          case PrevNat(of) =>
            loopExpr(of)
          case ge: GetEnumElement[?] =>
            loopExpr(ge.arg)
          case gs: GetStructElement[?] =>
            loopExpr(gs.arg)
          case Local(_) | Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) |
              LocalAnonMut(_) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
              SuccNat | ZeroNat =>
            false
        }

      def loopBool(b: BoolExpr[A]): Boolean =
        b match {
          case CompareLit(expr, _, _) =>
            loopExpr(expr)
          case CompareInt(left, _, right) =>
            loopExpr(left) || loopExpr(right)
          case CompareInt64(left, _, right) =>
            loopExpr(left) || loopExpr(right)
          case CompareFloat64(left, _, right) =>
            loopExpr(left) || loopExpr(right)
          case EqualsNat(expr, _) =>
            loopExpr(expr)
          case And(left, right) =>
            loopBool(left) || loopBool(right)
          case CheckVariant(expr, _, _, _) =>
            loopExpr(expr)
          case CheckVariantSet(expr, _, _, _) =>
            loopExpr(expr)
          case SetMut(_, value) =>
            loopExpr(value)
          case LetBool(_, value, in) =>
            loopExpr(value) || loopBool(in)
          case LetMutBool(_, in) =>
            loopBool(in)
          case TrueConst =>
            false
        }

      loopExpr(expr)
    }

    def readsMutable[A](expr: Expr[A]): Boolean = {
      def loopExpr(e: Expr[A]): Boolean =
        e match {
          case LocalAnonMut(_) =>
            true
          case Lambda(captures, _, _, body) =>
            captures.exists(loopExpr) || loopExpr(body)
          case WhileExpr(cond, effectExpr, _) =>
            loopBool(cond) || loopExpr(effectExpr)
          case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
            existsApp2(app)(loopExpr)
          case App(fn, args) =>
            loopExpr(fn) || args.exists(loopExpr)
          case Let(_, value, in) =>
            loopExpr(value) || loopExpr(in)
          case LetMut(_, in) =>
            loopExpr(in)
          case If(cond, thenExpr, elseExpr) =>
            loopBool(cond) || loopExpr(thenExpr) || loopExpr(elseExpr)
          case SwitchVariant(on, _, cases, default) =>
            loopExpr(on) || cases.exists { case (_, branch) =>
              loopExpr(branch)
            } || default.exists(loopExpr)
          case Always(cond, thenExpr) =>
            loopBool(cond) || loopExpr(thenExpr)
          case PrevNat(of) =>
            loopExpr(of)
          case ge: GetEnumElement[?] =>
            loopExpr(ge.arg)
          case gs: GetStructElement[?] =>
            loopExpr(gs.arg)
          case Local(_) | Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) |
              Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
              ZeroNat =>
            false
        }

      def loopBool(b: BoolExpr[A]): Boolean =
        b match {
          case CompareLit(expr, _, _) =>
            loopExpr(expr)
          case CompareInt(left, _, right) =>
            loopExpr(left) || loopExpr(right)
          case CompareInt64(left, _, right) =>
            loopExpr(left) || loopExpr(right)
          case CompareFloat64(left, _, right) =>
            loopExpr(left) || loopExpr(right)
          case EqualsNat(expr, _) =>
            loopExpr(expr)
          case And(left, right) =>
            loopBool(left) || loopBool(right)
          case CheckVariant(expr, _, _, _) =>
            loopExpr(expr)
          case CheckVariantSet(expr, _, _, _) =>
            loopExpr(expr)
          case SetMut(_, value) =>
            loopExpr(value)
          case LetBool(_, value, in) =>
            loopExpr(value) || loopBool(in)
          case LetMutBool(_, in) =>
            loopBool(in)
          case TrueConst =>
            false
        }

      loopExpr(expr)
    }

    def referencesBindable[A](expr: Expr[A], target: Bindable): Boolean = {
      def checkExpr(expr: Expr[A]): Boolean =
        loopExpr(expr)

      @annotation.tailrec
      def loopExprList(todo: List[Expr[A]]): Boolean =
        todo match {
          case head :: tail =>
            if (checkExpr(head)) true
            else loopExprList(tail)
          case Nil          =>
            false
        }

      @annotation.tailrec
      def loopBranches(todo: List[(Int, Expr[A])]): Boolean =
        todo match {
          case (_, branch) :: tail =>
            if (checkExpr(branch)) true
            else loopBranches(tail)
          case Nil                 =>
            false
        }

      @annotation.tailrec
      def loopExpr(expr: Expr[A]): Boolean =
        expr match {
          case Local(name) =>
            name == target
          case Lambda(captures, recName, args, body) =>
            if (loopExprList(captures)) true
            else if (recName.contains(target) || args.exists(_ == target)) false
            else loopExpr(body)
          case WhileExpr(cond, effectExpr, _) =>
            if (BoolExpr.referencesBindable(cond, target)) true
            else loopExpr(effectExpr)
          case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
            existsApp2(app)(checkExpr)
          case App(fn, args) =>
            if (checkExpr(fn)) true
            else loopExprList(args.toList)
          case Let(arg, value, in) =>
            if (checkExpr(value)) true
            else
              arg match {
                case Right(name) if name == target => false
                case _                             => loopExpr(in)
              }
          case LetMut(_, in) =>
            loopExpr(in)
          case If(cond, thenExpr, elseExpr) =>
            if (BoolExpr.referencesBindable(cond, target)) true
            else if (checkExpr(thenExpr)) true
            else loopExpr(elseExpr)
          case SwitchVariant(on, _, cases, default) =>
            if (checkExpr(on)) true
            else if (loopBranches(cases.toList)) true
            else
              default match {
                case Some(defaultExpr) => loopExpr(defaultExpr)
                case None              => false
              }
          case Always(cond, thenExpr) =>
            if (BoolExpr.referencesBindable(cond, target)) true
            else loopExpr(thenExpr)
          case PrevNat(of) =>
            loopExpr(of)
          case ge: GetEnumElement[?] =>
            loopExpr(ge.arg)
          case gs: GetStructElement[?] =>
            loopExpr(gs.arg)
          case ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
              Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) |
              MakeStruct(_) | SuccNat | ZeroNat =>
            false
        }

      loopExpr(expr)
    }

    def referencesLocalAnon[A](expr: Expr[A], target: Long): Boolean = {
      def checkExpr(expr: Expr[A]): Boolean =
        loopExpr(expr)

      @annotation.tailrec
      def loopExprList(todo: List[Expr[A]]): Boolean =
        todo match {
          case head :: tail =>
            if (checkExpr(head)) true
            else loopExprList(tail)
          case Nil          =>
            false
        }

      @annotation.tailrec
      def loopBranches(todo: List[(Int, Expr[A])]): Boolean =
        todo match {
          case (_, branch) :: tail =>
            if (checkExpr(branch)) true
            else loopBranches(tail)
          case Nil                 =>
            false
        }

      @annotation.tailrec
      def loopExpr(expr: Expr[A]): Boolean =
        expr match {
          case LocalAnon(id) =>
            id == target
          case Lambda(captures, _, _, body) =>
            if (loopExprList(captures)) true
            else loopExpr(body)
          case WhileExpr(cond, effectExpr, _) =>
            if (BoolExpr.referencesLocalAnon(cond, target)) true
            else loopExpr(effectExpr)
          case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
            existsApp2(app)(checkExpr)
          case App(fn, args) =>
            if (checkExpr(fn)) true
            else loopExprList(args.toList)
          case Let(arg, value, in) =>
            if (checkExpr(value)) true
            else
              arg match {
                case Left(LocalAnon(id)) if id == target => false
                case _                                   => loopExpr(in)
              }
          case LetMut(_, in) =>
            loopExpr(in)
          case If(cond, thenExpr, elseExpr) =>
            if (BoolExpr.referencesLocalAnon(cond, target)) true
            else if (checkExpr(thenExpr)) true
            else loopExpr(elseExpr)
          case SwitchVariant(on, _, cases, default) =>
            if (checkExpr(on)) true
            else if (loopBranches(cases.toList)) true
            else
              default match {
                case Some(defaultExpr) => loopExpr(defaultExpr)
                case None              => false
              }
          case Always(cond, thenExpr) =>
            if (BoolExpr.referencesLocalAnon(cond, target)) true
            else loopExpr(thenExpr)
          case PrevNat(of) =>
            loopExpr(of)
          case ge: GetEnumElement[?] =>
            loopExpr(ge.arg)
          case gs: GetStructElement[?] =>
            loopExpr(gs.arg)
          case Local(_) | ClosureSlot(_) | LocalAnonMut(_) | Global(_, _, _) |
              Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
              ZeroNat =>
            false
        }

      loopExpr(expr)
    }

    def usesBinding[A](expr: Expr[A], arg: Either[LocalAnon, Bindable]): Boolean =
      arg match {
        case Right(name) =>
          referencesBindable(expr, name)
        case Left(LocalAnon(id)) =>
          referencesLocalAnon(expr, id)
      }
  }
  // these hold bindings either in the code, or temporary
  // local ones, note CheapExpr never trigger a side effect
  sealed trait CheapExpr[+A] extends Expr[A]

  // name is set for recursive (but not tail recursive) methods
  case class Lambda[+A](
      captures: List[Expr[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ) extends Expr[A] {
    def recursionKind: RecursionKind =
      RecursionKind.recursive(recursiveName.isDefined)

    def arity: Int = args.length
  }

  // Newtype constructors and all closed unary identities share this value.
  val Identity: Lambda[Nothing] = {
    val arg = Identifier.Synthetic("_identity")
    Lambda(Nil, None, NonEmptyList.one(arg), Local(arg))
  }

  def isIdentity[A](expr: Expr[A]): Boolean =
    expr match {
      case Lambda(Nil, None, NonEmptyList(x, Nil), Local(y)) => x == y
      case _                                                => false
    }

  private[bosatsu] def canonicalLambda[A](fn: Lambda[A]): Lambda[A] =
    if (isIdentity(fn)) Identity else fn

  // This is a while loop, the result of which is result and the body is evaluated
  // while cond is true
  case class WhileExpr[A](
      cond: BoolExpr[A],
      effectExpr: Expr[A],
      result: LocalAnonMut
  ) extends Expr[A]

  case class Global[A](from: A, pack: PackageName, name: Bindable)
      extends CheapExpr[A]

  // these are immutable (but can be shadowed)
  case class Local(arg: Bindable) extends CheapExpr[Nothing]
  case class ClosureSlot(idx: Int) extends CheapExpr[Nothing]
  // these are is a separate namespace from Expr
  case class LocalAnon(ident: Long) extends CheapExpr[Nothing]
  // these are mutable variables that can be updated while evaluating an BoolExpr
  case class LocalAnonMut(ident: Long) extends CheapExpr[Nothing]

  // we aggregate all the applications to potentially make dispatch more efficient
  // note fn is never an App
  case class App[A](fn: Expr[A], arg: NonEmptyList[Expr[A]]) extends Expr[A]

  // Matchless retains the right-deep binary application shape of TypedExpr.
  private[bosatsu] def foldApp2[A, B](root: Expr[A], initial: B)(
      step: (B, Expr[A], Expr[A]) => B
  ): (B, Expr[A]) = {
    @annotation.tailrec
    def loop(expr: Expr[A], acc: B): (B, Expr[A]) =
      expr match {
        case App(fn, NonEmptyList(arg, tail :: Nil)) =>
          loop(tail, step(acc, fn, arg))
        case _ =>
          (acc, expr)
      }

    loop(root, initial)
  }

  private[bosatsu] def flattenApp2[A](
      root: Expr[A]
  ): Option[(NonEmptyList[(Expr[A], Expr[A])], Expr[A])] = {
    val (stepsRev, last) =
      foldApp2(root, List.empty[(Expr[A], Expr[A])]) { (acc, fn, arg) =>
        (fn, arg) :: acc
      }
    NonEmptyList.fromList(stepsRev.reverse).map((_, last))
  }

  private def existsApp2[A](root: Expr[A])(p: Expr[A] => Boolean): Boolean = {
    @annotation.tailrec
    def loop(expr: Expr[A]): Boolean =
      expr match {
        case App(fn, NonEmptyList(arg, tail :: Nil)) =>
          if (p(fn) || p(arg)) true else loop(tail)
        case _ =>
          p(expr)
      }

    loop(root)
  }

  case class Let[A](
      arg: Either[LocalAnon, Bindable],
      expr: Expr[A],
      in: Expr[A]
  ) extends Expr[A]

  object Let {
    def apply[A](arg: Bindable, expr: Expr[A], in: Expr[A]): Expr[A] =
      // don't create let x = y in x, just return y
      in match {
        case Local(a) if a == arg => expr
        case _                    => Let(Right(arg), expr, in)
      }

    def apply[A](arg: LocalAnon, expr: Expr[A], in: Expr[A]): Expr[A] =
      // don't create let x = y in x, just return y
      in match {
        case LocalAnon(id) if id == arg.ident => expr
        case _                                => Let(Left(arg), expr, in)
      }

    def bindAll[A](
        binds: List[(Either[LocalAnon, Bindable], Expr[A])],
        in: Expr[A]
    ): Expr[A] =
      binds.foldRight(in) { case ((arg, value), acc) =>
        Let(arg, value, acc)
      }

    def bindNamed[A](binds: List[(Bindable, Expr[A])], in: Expr[A]): Expr[A] =
      binds.foldRight(in) { case ((arg, value), acc) =>
        Let(arg, value, acc)
      }

    def bindAnons[A](binds: List[(LocalAnon, Expr[A])], in: Expr[A]): Expr[A] =
      binds.foldRight(in) { case ((arg, value), acc) =>
        Let(arg, value, acc)
      }
  }

  private def allNamesMany[A](exprs: IterableOnce[Expr[A]]): Set[Bindable] =
    exprs.iterator.foldLeft(Set.empty[Bindable]) { case (acc, ex) =>
      acc ++ allNames(ex)
    }

  private def freshSyntheticNames(
      prefix: String,
      count: Int,
      usedNames: Set[Bindable]
  ): List[Bindable] =
    Identifier.Bindable
      .freshPrefixedSyntheticIterator(prefix, usedNames)
      .take(count)
      .toList

  type ExprOrBool[A] = Expr[A] | BoolExpr[A]

  private final case class AnonRenameEnv(
      // Original anonymous binder id -> fresh binder id in the rewritten tree.
      anons: Map[Long, Long],
      // Original mutable-anon binder id -> fresh binder id in the rewritten tree.
      muts: Map[Long, Long]
  )

  private val EmptyAnonRenameEnv = AnonRenameEnv(Map.empty, Map.empty)

  /** Stack-safe pre-order fold over expressions and boolean expressions.
    * This structural walk visits mutable binders and assignment targets as
    * well as reads, including shadowed names. Immutable binders are available
    * on the enclosing nodes. The traversal order need not match evaluation.
    */
  def foldNodes[A, B](expr: ExprOrBool[A], initial: B)(
      step: (B, ExprOrBool[A]) => B
  ): B =
    foldNodesWhile(expr, initial)(_ => true)(step)

  /** As `foldNodes`, but it visits no further node once `more` does not hold
    * of the value so far.
    */
  def foldNodesWhile[A, B](expr: ExprOrBool[A], initial: B)(
      more: B => Boolean
  )(
      step: (B, ExprOrBool[A]) => B
  ): B = {
    @annotation.tailrec
    def loop(todo: List[ExprOrBool[A]], previous: B): B =
      todo match {
        case head :: tail if more(previous) =>
          val acc = step(previous, head)
          head match {
            case Lambda(captures, _, _, body) =>
              loop(body :: captures ::: tail, acc)
            case WhileExpr(cond, effectExpr, result) =>
              loop(cond :: effectExpr :: result :: tail, acc)
            case App(fn, args) =>
              loop(fn :: args.toList ::: tail, acc)
            case Let(_, value, in) =>
              loop(value :: in :: tail, acc)
            case LetMut(name, in) =>
              loop(name :: in :: tail, acc)
            case If(cond, thenExpr, elseExpr) =>
              loop(cond :: thenExpr :: elseExpr :: tail, acc)
            case SwitchVariant(on, _, cases, default) =>
              loop(on :: default.toList ::: cases.toList.map(_._2) ::: tail, acc)
            case Always(cond, thenExpr) =>
              loop(cond :: thenExpr :: tail, acc)
            case PrevNat(of) =>
              loop(of :: tail, acc)
            case GetEnumElement(arg, _, _, _, _) =>
              loop(arg :: tail, acc)
            case GetStructElement(arg, _, _) =>
              loop(arg :: tail, acc)
            case CompareLit(arg, _, _) =>
              loop(arg :: tail, acc)
            case CompareInt(left, _, right) =>
              loop(left :: right :: tail, acc)
            case CompareInt64(left, _, right) =>
              loop(left :: right :: tail, acc)
            case CompareFloat64(left, _, right) =>
              loop(left :: right :: tail, acc)
            case EqualsNat(arg, _) =>
              loop(arg :: tail, acc)
            case And(left, right) =>
              loop(left :: right :: tail, acc)
            case CheckVariant(arg, _, _, _) =>
              loop(arg :: tail, acc)
            case CheckVariantSet(arg, _, _, _) =>
              loop(arg :: tail, acc)
            case SetMut(target, value) =>
              loop(target :: value :: tail, acc)
            case LetBool(_, value, in) =>
              loop(value :: in :: tail, acc)
            case LetMutBool(name, in) =>
              loop(name :: in :: tail, acc)
            case Local(_) | Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) |
                LocalAnonMut(_) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) |
                MakeStruct(_) | _: SuccNat.type | _: ZeroNat.type |
                _: TrueConst.type =>
              loop(tail, acc)
          }
        case _ => previous
      }

    loop(expr :: Nil, initial)
  }

  /** All immutable anonymous IDs bound or referenced in `expr`. */
  def allLocalAnonIds[A](expr: Expr[A]): Set[Long] =
    foldNodes(expr, Set.empty[Long]) {
      case (acc, LocalAnon(id))               => acc + id
      case (acc, Let(Left(name), _, _))       => acc + name.ident
      case (acc, LetBool(Left(name), _, _))   => acc + name.ident
      case (acc, _)                           => acc
    }

  /** All mutable anonymous IDs bound or referenced in `expr`. */
  def allLocalAnonMutIds[A](expr: Expr[A]): Set[Long] =
    foldNodes(expr, Set.empty[Long]) {
      case (acc, LocalAnonMut(id)) => acc + id
      case (acc, _)                => acc
    }

  private def maxLocalAnonId[A](expr: Expr[A]): Long =
    allLocalAnonIds(expr).foldLeft(-1L)(_ max _)

  private def maxLocalAnonMutId[A](expr: Expr[A]): Long =
    allLocalAnonMutIds(expr).foldLeft(-1L)(_ max _)

  private[bosatsu] def refreshAnonBinders[A](expr: Expr[A]): Expr[A] =
    refreshAnonBindersFrom(
      expr,
      (maxLocalAnonId(expr) max maxLocalAnonMutId(expr)) + 1L
    )

  // Renumber the anonymous binders of `expr` in the order they are met,
  // starting from `firstId`, which no id that is free in `expr` may reach.
  // Two expressions that differ only in the ids of their own binders come
  // out equal when both start from one id.
  private def refreshAnonBindersFrom[A](expr: Expr[A], firstId: Long): Expr[A] = {
    case class RenameState(
        nextId: Long
    ) {
      def freshAnon: (LocalAnon, RenameState) = {
        val next = LocalAnon(nextId)
        (next, copy(nextId = nextId + 1L))
      }

      def freshMut: (LocalAnonMut, RenameState) = {
        val next = LocalAnonMut(nextId)
        (next, copy(nextId = nextId + 1L))
      }
    }

    def loopExpr(
        ex: Expr[A],
        env: AnonRenameEnv,
        st: RenameState
    ): (Expr[A], RenameState) =
      ex match {
        case cheap: CheapExpr[A] =>
          loopCheap(cheap, env, st)
        case Lambda(captures, recName, args, body) =>
          val (captures1Rev, st1) =
            captures.foldLeft((List.empty[Expr[A]], st)) { case ((acc, stN), capture) =>
              val (capture1, stN1) = loopExpr(capture, env, stN)
              (capture1 :: acc, stN1)
            }
          val (body1, st2) = loopExpr(body, env, st1)
          (canonicalLambda(Lambda(captures1Rev.reverse, recName, args, body1)), st2)
        case WhileExpr(cond, effectExpr, result) =>
          val result1 =
            env.muts.get(result.ident).fold(result)(LocalAnonMut(_))
          val (cond1, st1) = loopBool(cond, env, st)
          val (effectExpr1, st2) = loopExpr(effectExpr, env, st1)
          (WhileExpr(cond1, effectExpr1, result1), st2)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          val ((stepsRev, st1), last) =
            foldApp2(app, (List.empty[(Expr[A], Expr[A])], st)) {
              case ((acc, st0), fn, arg) =>
                val (fn1, stFn) = loopExpr(fn, env, st0)
                val (arg1, stArg) = loopExpr(arg, env, stFn)
                ((fn1, arg1) :: acc, stArg)
            }
          val (last1, st2) = loopExpr(last, env, st1)
          val result = stepsRev.foldLeft(last1) { case (tail, (fn, arg)) =>
            App(fn, NonEmptyList.of(arg, tail))
          }
          (result, st2)
        case App(fn, args) =>
          val (fn1, st1) = loopExpr(fn, env, st)
          val (args1Rev, st2) =
            args.toList.foldLeft((List.empty[Expr[A]], st1)) { case ((acc, stN), arg) =>
              val (arg1, stN1) = loopExpr(arg, env, stN)
              (arg1 :: acc, stN1)
            }
          (App(fn1, NonEmptyList.fromListUnsafe(args1Rev.reverse)), st2)
        case Let(arg, value, in) =>
          val (value1, st1) = loopExpr(value, env, st)
          arg match {
            case Right(_) =>
              val (in1, st2) = loopExpr(in, env, st1)
              (Let(arg, value1, in1), st2)
            case Left(anon) =>
              val (anon1, st2) = st1.freshAnon
              val env1 = env.copy(anons = env.anons.updated(anon.ident, anon1.ident))
              val (in1, st3) = loopExpr(in, env1, st2)
              (Let(Left(anon1), value1, in1), st3)
          }
        case LetMut(name, in) =>
          val (name1, st1) = st.freshMut
          val env1 = env.copy(muts = env.muts.updated(name.ident, name1.ident))
          val (in1, st2) = loopExpr(in, env1, st1)
          (LetMut(name1, in1), st2)
        case If(cond, thenExpr, elseExpr) =>
          val (cond1, st1) = loopBool(cond, env, st)
          val (then1, st2) = loopExpr(thenExpr, env, st1)
          val (else1, st3) = loopExpr(elseExpr, env, st2)
          (If(cond1, then1, else1), st3)
        case SwitchVariant(on, famArities, cases, default) =>
          val (on1, st1) = loopCheap(on, env, st)
          val (cases1Rev, st2) =
            cases.toList.foldLeft((List.empty[(Int, Expr[A])], st1)) {
              case ((acc, stN), (variant, branch)) =>
                val (branch1, stN1) = loopExpr(branch, env, stN)
                ((variant, branch1) :: acc, stN1)
            }
          val (default1, st3) =
            default match {
              case Some(defaultExpr) =>
                val (defaultExpr1, stN) = loopExpr(defaultExpr, env, st2)
                (Some(defaultExpr1), stN)
              case None =>
                (None, st2)
            }
          (
            SwitchVariant(
              on1,
              famArities,
              NonEmptyList.fromListUnsafe(cases1Rev.reverse),
              default1
            ),
            st3
          )
        case Always(cond, thenExpr) =>
          val (cond1, st1) = loopBool(cond, env, st)
          val (then1, st2) = loopExpr(thenExpr, env, st1)
          (Always(cond1, then1), st2)
        case PrevNat(of) =>
          val (of1, st1) = loopExpr(of, env, st)
          (PrevNat(of1), st1)
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          (ex, st)
      }

    def loopCheap(
        ex: CheapExpr[A],
        env: AnonRenameEnv,
        st: RenameState
    ): (CheapExpr[A], RenameState) =
      ex match {
        case LocalAnon(id) =>
          (env.anons.get(id).fold(ex)(LocalAnon(_)), st)
        case LocalAnonMut(id) =>
          (env.muts.get(id).fold(ex)(LocalAnonMut(_)), st)
        case ge: GetEnumElement[?] =>
          val (arg1, st1) = loopCheap(ge.arg, env, st)
          (ge.copy(arg = arg1), st1)
        case gs: GetStructElement[?] =>
          val (arg1, st1) = loopCheap(gs.arg, env, st)
          (gs.copy(arg = arg1), st1)
        case Global(_, _, _) | Local(_) | ClosureSlot(_) | Literal(_) |
            LitInt64(_) =>
          (ex, st)
      }

    def loopBool(
        ex: BoolExpr[A],
        env: AnonRenameEnv,
        st: RenameState
    ): (BoolExpr[A], RenameState) =
      ex match {
        case CompareLit(arg, rel, lit) =>
          val (arg1, st1) = loopCheap(arg, env, st)
          (CompareLit(arg1, rel, lit), st1)
        case CompareInt(left, rel, right) =>
          val (left1, st1) = loopCheap(left, env, st)
          val (right1, st2) = loopCheap(right, env, st1)
          (CompareInt(left1, rel, right1), st2)
        case CompareInt64(left, rel, right) =>
          val (left1, st1) = loopCheap(left, env, st)
          val (right1, st2) = loopCheap(right, env, st1)
          (CompareInt64(left1, rel, right1), st2)
        case CompareFloat64(left, rel, right) =>
          val (left1, st1) = loopCheap(left, env, st)
          val (right1, st2) = loopCheap(right, env, st1)
          (CompareFloat64(left1, rel, right1), st2)
        case EqualsNat(arg, nat) =>
          val (arg1, st1) = loopCheap(arg, env, st)
          (EqualsNat(arg1, nat), st1)
        case And(left, right) =>
          val (left1, st1) = loopBool(left, env, st)
          val (right1, st2) = loopBool(right, env, st1)
          (And(left1, right1), st2)
        case CheckVariant(arg, expect, size, famArities) =>
          val (arg1, st1) = loopCheap(arg, env, st)
          (CheckVariant(arg1, expect, size, famArities), st1)
        case CheckVariantSet(arg, expect, size, famArities) =>
          val (arg1, st1) = loopCheap(arg, env, st)
          (CheckVariantSet(arg1, expect, size, famArities), st1)
        case SetMut(target, value) =>
          val target1 =
            env.muts.get(target.ident).fold(target)(LocalAnonMut(_))
          val (value1, st1) = loopExpr(value, env, st)
          (SetMut(target1, value1), st1)
        case LetBool(arg, value, in) =>
          val (value1, st1) = loopExpr(value, env, st)
          arg match {
            case Right(_) =>
              val (in1, st2) = loopBool(in, env, st1)
              (LetBool(arg, value1, in1), st2)
            case Left(anon) =>
              val (anon1, st2) = st1.freshAnon
              val env1 = env.copy(anons = env.anons.updated(anon.ident, anon1.ident))
              val (in1, st3) = loopBool(in, env1, st2)
              (LetBool(Left(anon1), value1, in1), st3)
          }
        case LetMutBool(name, in) =>
          val (name1, st1) = st.freshMut
          val env1 = env.copy(muts = env.muts.updated(name.ident, name1.ident))
          val (in1, st2) = loopBool(in, env1, st1)
          (LetMutBool(name1, in1), st2)
        case TrueConst =>
          (TrueConst, st)
      }

    loopExpr(expr, EmptyAnonRenameEnv, RenameState(nextId = firstId))._1
  }

  private def substituteClosureSlots[A](
      slots: Vector[CheapExpr[A]],
      expr: Expr[A]
  ): Expr[A] = {
    def loopExpr(ex: Expr[A]): Expr[A] =
      ex match {
        case cheap: CheapExpr[A] =>
          loopCheap(cheap)
        case Lambda(captures, recName, args, body) =>
          // ClosureSlot indices are local to each lambda body, so we only
          // rewrite captures and leave the inner body unchanged.
          Lambda(captures.map(loopExpr), recName, args, body)
        case App(fn, appArgs) =>
          applyArgs(loopExpr(fn), appArgs.map(loopExpr))
        case Let(arg, value, in) =>
          Let(arg, loopExpr(value), loopExpr(in))
        case LetMut(name, in) =>
          LetMut(name, loopExpr(in))
        case If(cond, thenExpr, elseExpr) =>
          If(loopBool(cond), loopExpr(thenExpr), loopExpr(elseExpr))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            loopCheap(on),
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loopExpr(branch))
            },
            default.map(loopExpr)
          )
        case Always(cond, thenExpr) =>
          Always(loopBool(cond), loopExpr(thenExpr))
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(loopBool(cond), loopExpr(effectExpr), result)
        case PrevNat(of) =>
          PrevNat(loopExpr(of))
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          ex
      }

    def loopCheap(ex: CheapExpr[A]): CheapExpr[A] =
      ex match {
        case ClosureSlot(idx) =>
          slots.lift(idx) match {
            case Some(ch) => ch
            case None     =>
              // $COVERAGE-OFF$
              sys.error(
                s"missing closure slot $idx in expression: $expr"
              )
            // $COVERAGE-ON$
          }
        case ge: GetEnumElement[?] =>
          ge.copy(arg = loopCheap(ge.arg))
        case gs: GetStructElement[?] =>
          gs.copy(arg = loopCheap(gs.arg))
        case Local(_) | Global(_, _, _) | LocalAnon(_) | LocalAnonMut(_) |
            Literal(_) | LitInt64(_) =>
          ex
      }

    def loopBool(ex: BoolExpr[A]): BoolExpr[A] =
      ex match {
        case CompareLit(arg, rel, lit) =>
          CompareLit(loopCheap(arg), rel, lit)
        case CompareInt(left, rel, right) =>
          CompareInt(loopCheap(left), rel, loopCheap(right))
        case CompareInt64(left, rel, right) =>
          CompareInt64(loopCheap(left), rel, loopCheap(right))
        case CompareFloat64(left, rel, right) =>
          CompareFloat64(loopCheap(left), rel, loopCheap(right))
        case EqualsNat(arg, nat) =>
          EqualsNat(loopCheap(arg), nat)
        case And(left, right) =>
          And(loopBool(left), loopBool(right))
        case CheckVariant(arg, expect, size, famArities) =>
          CheckVariant(loopCheap(arg), expect, size, famArities)
        case CheckVariantSet(arg, expect, size, famArities) =>
          CheckVariantSet(loopCheap(arg), expect, size, famArities)
        case SetMut(target, value) =>
          SetMut(target, loopExpr(value))
        case LetBool(arg, value, in) =>
          LetBool(arg, loopExpr(value), loopBool(in))
        case LetMutBool(name, in) =>
          LetMutBool(name, loopBool(in))
        case TrueConst =>
          TrueConst
      }

    loopExpr(expr)
  }

  private def resolveAlias[A](
      expr: Expr[A],
      aliases: Map[Bindable, Lambda[A]],
      seen: Set[Bindable]
  ): Expr[A] =
    expr match {
      case Local(name) if !seen(name) =>
        aliases.get(name) match {
          case Some(lam) => resolveAlias(lam, aliases, seen + name)
          case None      => expr
        }
      case _ =>
        expr
    }

  private def substituteBindables[A](
      expr: Expr[A],
      subst: Map[Bindable, Expr[A]]
  ): Expr[A] =
    if (subst.isEmpty) expr
    else {
      def loopExpr(ex: Expr[A], env: Map[Bindable, Expr[A]]): Expr[A] = {
        ex match {
          case Local(name) =>
            env.getOrElse(name, ex)
          case Lambda(captures, recName, args, body) =>
            val bodyEnv = env -- recName.toSet -- args.toList
            if (bodyEnv.isEmpty) ex
            else
              Lambda(
                captures.map(loopExpr(_, env)),
                recName,
                args,
                loopExpr(body, bodyEnv)
              )
          case WhileExpr(cond, effectExpr, result) =>
            WhileExpr(loopBool(cond, env), loopExpr(effectExpr, env), result)
          case App(fn, appArgs) =>
            App(loopExpr(fn, env), appArgs.map(loopExpr(_, env)))
          case Let(arg, value, in) =>
            val value1 = loopExpr(value, env)
            val env1 =
              arg match {
                case Right(name) => env - name
                case Left(_)     => env
              }
            val in1 =
              if (env1.isEmpty) in
              else loopExpr(in, env1)
            Let(arg, value1, in1)
          case LetMut(name, in) =>
            LetMut(name, loopExpr(in, env))
          case If(cond, thenExpr, elseExpr) =>
            If(
              loopBool(cond, env),
              loopExpr(thenExpr, env),
              loopExpr(elseExpr, env)
            )
          case SwitchVariant(on, famArities, cases, default) =>
            SwitchVariant(
              loopCheap(on, env),
              famArities,
              cases.map { case (variant, branch) =>
                (variant, loopExpr(branch, env))
              },
              default.map(loopExpr(_, env))
            )
          case Always(cond, thenExpr) =>
            Always(loopBool(cond, env), loopExpr(thenExpr, env))
          case PrevNat(of) =>
            PrevNat(loopExpr(of, env))
          case ge: GetEnumElement[?] =>
            ge.copy(arg = loopCheap(ge.arg, env))
          case gs: GetStructElement[?] =>
            gs.copy(arg = loopCheap(gs.arg, env))
          case Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
              Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
              ZeroNat =>
            ex
        }
      }

      def loopCheap(ex: CheapExpr[A], env: Map[Bindable, Expr[A]]): CheapExpr[A] =
        loopExpr(ex, env) match {
          case ch: CheapExpr[A] => ch
          case notCheap         =>
            // $COVERAGE-OFF$
            sys.error(
              s"invariant violation: expected cheap expression during substitution, got: $notCheap"
            )
          // $COVERAGE-ON$
        }

      def loopBool(ex: BoolExpr[A], env: Map[Bindable, Expr[A]]): BoolExpr[A] = {
        ex match {
          case CompareLit(arg, rel, lit) =>
            CompareLit(loopCheap(arg, env), rel, lit)
          case CompareInt(left, rel, right) =>
            CompareInt(loopCheap(left, env), rel, loopCheap(right, env))
          case CompareInt64(left, rel, right) =>
            CompareInt64(loopCheap(left, env), rel, loopCheap(right, env))
          case CompareFloat64(left, rel, right) =>
            CompareFloat64(loopCheap(left, env), rel, loopCheap(right, env))
          case EqualsNat(arg, nat) =>
            EqualsNat(loopCheap(arg, env), nat)
          case And(left, right) =>
            And(loopBool(left, env), loopBool(right, env))
          case CheckVariant(arg, expect, size, famArities) =>
            CheckVariant(loopCheap(arg, env), expect, size, famArities)
          case CheckVariantSet(arg, expect, size, famArities) =>
            CheckVariantSet(loopCheap(arg, env), expect, size, famArities)
          case SetMut(target, value) =>
            SetMut(target, loopExpr(value, env))
          case LetBool(arg, value, in) =>
            val value1 = loopExpr(value, env)
            val env1 =
              arg match {
                case Right(name) => env - name
                case Left(_)     => env
              }
            val in1 =
              if (env1.isEmpty) in
              else loopBool(in, env1)
            LetBool(arg, value1, in1)
          case LetMutBool(name, in) =>
            LetMutBool(name, loopBool(in, env))
          case TrueConst =>
            TrueConst
        }
      }

      loopExpr(expr, subst)
    }

  private[bosatsu] def exprWeight[A](expr: Expr[A]): Int = {
    def loopExpr(e: Expr[A]): Int =
      e match {
        case Lambda(captures, _, _, body) =>
          1 + captures.iterator.map(loopExpr).sum + loopExpr(body)
        case WhileExpr(cond, effectExpr, _) =>
          2 + loopBool(cond) + loopExpr(effectExpr)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          val (weight, last) = foldApp2(app, 0) { (weight, fn, arg) =>
            weight + 2 + loopExpr(fn) + loopExpr(arg)
          }
          weight + loopExpr(last)
        case App(fn, args) =>
          2 + loopExpr(fn) + args.iterator.map(loopExpr).sum
        case Let(_, value, in) =>
          1 + loopExpr(value) + loopExpr(in)
        case LetMut(_, in) =>
          1 + loopExpr(in)
        case If(cond, thenExpr, elseExpr) =>
          1 + loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
        case SwitchVariant(on, _, cases, default) =>
          1 + loopExpr(on) + cases.iterator
            .map { case (_, branch) =>
              loopExpr(branch)
            }
            .sum + default.fold(0)(loopExpr)
        case Always(cond, thenExpr) =>
          1 + loopBool(cond) + loopExpr(thenExpr)
        case PrevNat(of) =>
          1 + loopExpr(of)
        case _: CheapExpr[?] | MakeEnum(_, _, _) | MakeStruct(_) | ZeroNat |
            SuccNat =>
          1
      }

    def loopBool(b: BoolExpr[A]): Int =
      b match {
        case CompareLit(expr, _, _) =>
          1 + loopExpr(expr)
        case CompareInt(left, _, right) =>
          1 + loopExpr(left) + loopExpr(right)
        case CompareInt64(left, _, right) =>
          1 + loopExpr(left) + loopExpr(right)
        case CompareFloat64(left, _, right) =>
          1 + loopExpr(left) + loopExpr(right)
        case EqualsNat(expr, _) =>
          1 + loopExpr(expr)
        case And(left, right) =>
          1 + loopBool(left) + loopBool(right)
        case CheckVariant(expr, _, _, _) =>
          1 + loopExpr(expr)
        case CheckVariantSet(expr, _, _, _) =>
          1 + loopExpr(expr)
        case SetMut(_, value) =>
          1 + loopExpr(value)
        case LetBool(_, value, in) =>
          1 + loopExpr(value) + loopBool(in)
        case LetMutBool(_, in) =>
          1 + loopBool(in)
        case TrueConst =>
          1
      }

    loopExpr(expr)
  }

  private[bosatsu] def isTriviallyCheap[A](value: Expr[A]): Boolean =
    value match {
      case _: CheapExpr[?] =>
        true
      case cons: ConsExpr =>
        cons.arity == 0
      case _ =>
        false
    }

  /** Apply args to an expression while pushing through branch structure and
    * reducing immediate lambda application into lets.
    */
  def applyArgs[A](fn: Expr[A], args: NonEmptyList[Expr[A]]): Expr[A] = {
    def betaReduce(lam: Lambda[A]): Expr[A] = {
      val Lambda(captures, recName, lamArgs, body) = lam
      val captureCount = captures.length
      val argCount = args.length
      val usedNames =
        allNames(body) |
          allNamesMany(captures.iterator ++ args.iterator) |
          recName.toSet ++
          lamArgs.iterator

      val tmpNames =
        freshSyntheticNames(
          prefix = "bsts_apply",
          count = captureCount + argCount,
          usedNames = usedNames
        )
      val (captureTmpNames, argTmpNames) = tmpNames.splitAt(captureCount)
      val captureTmpLocals: List[CheapExpr[A]] =
        captureTmpNames.map(Local(_))

      val bodyWithCaptures =
        substituteClosureSlots(captureTmpLocals.toVector, body)

      val bodyWithArgs =
        Let.bindNamed(
          lamArgs.toList.zip(argTmpNames.map(name => Local(name): Expr[A])),
          bodyWithCaptures
        )

      val bodyWithRec =
        recName match {
          case Some(name) =>
            // We still bind the recursive lambda once at the call site; the win
            // is that the actual arguments can now flow through surrounding
            // control flow instead of staying behind an outer App node.
            val recLam =
              Lambda(
                captures = captureTmpLocals,
                recursiveName = recName,
                args = lamArgs,
                body = body
              )
            Let(name, recLam, bodyWithArgs)
          case None =>
            bodyWithArgs
        }

      val withArgTmps =
        Let.bindNamed(argTmpNames.zip(args.toList), bodyWithRec)

      Let.bindNamed(captureTmpNames.zip(captures), withArgTmps)
    }

    // only computed if we reach a LetMut
    lazy val argMutIds: Set[Long] = args.foldMap(allLocalAnonMutIds)

    def loop(ex: Expr[A], aliases: Map[Bindable, Lambda[A]]): Expr[A] =
      resolveAlias(ex, aliases, Set.empty) match {
        case lam: Lambda[A] if args.tail.isEmpty && isIdentity(lam) =>
          args.head
        case lam: Lambda[A] if lam.arity == args.length =>
          betaReduce(lam)
        case If(cond, thenExpr, elseExpr) =>
          If(cond, loop(thenExpr, aliases), loop(elseExpr, aliases))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            on,
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loop(branch, aliases))
            },
            default.map(loop(_, aliases))
          )
        case Always(cond, thenExpr) =>
          Always(cond, loop(thenExpr, aliases))
        case let @ Let(arg, expr, in) =>
          val canPushPastLet = arg match {
            case Left(_) =>
              true
            case Right(name) =>
              !args.exists(a => allNames(a)(name))
          }
          if (canPushPastLet) {
            val aliases1 =
              arg match {
                case Right(name) =>
                  resolveAlias(expr, aliases, Set.empty) match {
                    case lam: Lambda[A] => aliases.updated(name, lam)
                    case _              => aliases - name
                  }
                case Left(_) =>
                  aliases
              }
            Let(arg, expr, loop(in, aliases1))
          }
          // We stop when the let-bound name appears in any argument. Pushing would
          // risk changing which binder those argument references resolve to.
          else App(let, args)
        case letMut @ LetMut(name, in) =>
          // topLevelFunctionArity looks through LetMut, so we must push through
          // it too, or recoverTopLevelLambda builds x => letMut(x).
          if (!argMutIds(name.ident)) LetMut(name, loop(in, aliases))
          else App(letMut, args)
        case other =>
          // No additional structure to push through; keep this as a regular call.
          App(other, args)
      }

    loop(fn, Map.empty)
  }

  /** Apply args for inlining without introducing eager outer lets for the
    * actual arguments.
    */
  def inlineApplyArgs[A](fn: Expr[A], args: NonEmptyList[Expr[A]]): Expr[A] = {
    lazy val argNames = allNamesMany(args.iterator)
    lazy val argAnonIds = args.foldMap(allLocalAnonIds)
    lazy val argMutIds = args.foldMap(allLocalAnonMutIds)

    case class RenameEnv(
        bindables: Map[Bindable, Bindable],
        ids: AnonRenameEnv
    )
    val emptyRenameEnv = RenameEnv(Map.empty, EmptyAnonRenameEnv)

    case class RenameState(
        usedNames: Set[Bindable],
        nextId: Long
    ) {
      def freshName(prefix: String): (Bindable, RenameState) = {
        val next =
          Identifier.Bindable
            .freshPrefixedSyntheticIterator(prefix, usedNames)
            .next()
        (next, copy(usedNames = usedNames + next))
      }

      def freshAnon: (LocalAnon, RenameState) = {
        val next = LocalAnon(nextId)
        (next, copy(nextId = nextId + 1L))
      }

      def freshMut: (LocalAnonMut, RenameState) = {
        val next = LocalAnonMut(nextId)
        (next, copy(nextId = nextId + 1L))
      }
    }

    // This is the Matchless equivalent of an unshadow pass: once we copy the
    // callee body into the caller, every binder that crosses the inline
    // boundary must be fresh before we substitute the actual arguments.
    def renameBinders(lam0: Lambda[A]): Lambda[A] = {
      def loopExpr(
          ex: Expr[A],
          env: RenameEnv,
          st: RenameState
      ): (Expr[A], RenameState) =
        ex match {
          case cheap: CheapExpr[A] =>
            loopCheap(cheap, env, st)
          case lam: Lambda[A] =>
            loopLambda(lam, env, st)
          case WhileExpr(cond, effectExpr, result) =>
            val result1 =
              env.ids.muts.get(result.ident).fold(result)(LocalAnonMut(_))
            val (cond1, st1) = loopBool(cond, env, st)
            val (effect1, st2) = loopExpr(effectExpr, env, st1)
            (WhileExpr(cond1, effect1, result1), st2)
          case App(appFn, appArgs) =>
            val (fn1, st1) = loopExpr(appFn, env, st)
            val (args1Rev, st2) =
              appArgs.toList.foldLeft((List.empty[Expr[A]], st1)) {
                case ((acc, stN), arg) =>
                  val (arg1, stN1) = loopExpr(arg, env, stN)
                  (arg1 :: acc, stN1)
              }
            (App(fn1, NonEmptyList.fromListUnsafe(args1Rev.reverse)), st2)
          case Let(arg, value, in) =>
            val (value1, st1) = loopExpr(value, env, st)
            arg match {
              case Right(name) =>
                val (name1, st2) = st1.freshName("bsts_inline_let")
                val env1 = env.copy(bindables = env.bindables.updated(name, name1))
                val (in1, st3) = loopExpr(in, env1, st2)
                (Let(name1, value1, in1), st3)
              case Left(anon) =>
                val (anon1, st2) = st1.freshAnon
                val env1 =
                  env.copy(ids = env.ids.copy(anons = env.ids.anons.updated(anon.ident, anon1.ident)))
                val (in1, st3) = loopExpr(in, env1, st2)
                (Let(anon1, value1, in1), st3)
            }
          case LetMut(name, in) =>
            val (name1, st1) = st.freshMut
            val env1 =
              env.copy(ids = env.ids.copy(muts = env.ids.muts.updated(name.ident, name1.ident)))
            val (in1, st2) = loopExpr(in, env1, st1)
            (LetMut(name1, in1), st2)
          case If(cond, thenExpr, elseExpr) =>
            val (cond1, st1) = loopBool(cond, env, st)
            val (then1, st2) = loopExpr(thenExpr, env, st1)
            val (else1, st3) = loopExpr(elseExpr, env, st2)
            (If(cond1, then1, else1), st3)
          case SwitchVariant(on, famArities, cases, default) =>
            val (on1, st1) = loopCheap(on, env, st)
            val (cases1Rev, st2) =
              cases.toList.foldLeft((List.empty[(Int, Expr[A])], st1)) {
                case ((acc, stN), (variant, branch)) =>
                  val (branch1, stN1) = loopExpr(branch, env, stN)
                  ((variant, branch1) :: acc, stN1)
              }
            val (default1, st3) =
              default match {
                case Some(defaultExpr) =>
                  val (defaultExpr1, stN) = loopExpr(defaultExpr, env, st2)
                  (Some(defaultExpr1), stN)
                case None =>
                  (None, st2)
              }
            (
              SwitchVariant(
                on1,
                famArities,
                NonEmptyList.fromListUnsafe(cases1Rev.reverse),
                default1
              ),
              st3
            )
          case Always(cond, thenExpr) =>
            val (cond1, st1) = loopBool(cond, env, st)
            val (then1, st2) = loopExpr(thenExpr, env, st1)
            (Always(cond1, then1), st2)
          case PrevNat(of) =>
            val (of1, st1) = loopExpr(of, env, st)
            (PrevNat(of1), st1)
          case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
            (ex, st)
        }

      def loopLambda(
          lam: Lambda[A],
          env: RenameEnv,
          st: RenameState
      ): (Lambda[A], RenameState) = {
        val Lambda(captures, recName, lamArgs, body) = lam
        val (captures1Rev, st1) =
          captures.foldLeft((List.empty[Expr[A]], st)) { case ((acc, stN), cap) =>
            val (cap1, stN1) = loopExpr(cap, env, stN)
            (cap1 :: acc, stN1)
          }
        val (recName1, st2, env1) =
          recName match {
            case Some(name) =>
              val (name1, stN) = st1.freshName("bsts_inline_rec")
              (Some(name1), stN, env.copy(bindables = env.bindables.updated(name, name1)))
            case None =>
              (None, st1, env)
          }
        val (argsRev, st3, env2) =
          lamArgs.toList.foldLeft((List.empty[Bindable], st2, env1)) {
            case ((acc, stN, envN), arg) =>
              val (arg1, stN1) = stN.freshName("bsts_inline_arg")
              (
                arg1 :: acc,
                stN1,
                envN.copy(bindables = envN.bindables.updated(arg, arg1))
              )
          }
        val (body1, st4) = loopExpr(body, env2, st3)
        (
          Lambda(
            captures1Rev.reverse,
            recName1,
            NonEmptyList.fromListUnsafe(argsRev.reverse),
            body1
          ),
          st4
        )
      }

      def loopCheap(
          ex: CheapExpr[A],
          env: RenameEnv,
          st: RenameState
      ): (CheapExpr[A], RenameState) =
        ex match {
          case Local(name) =>
            (env.bindables.get(name).fold(ex)(Local(_)), st)
          case LocalAnon(id) =>
            (env.ids.anons.get(id).fold(ex)(LocalAnon(_)), st)
          case LocalAnonMut(id) =>
            (env.ids.muts.get(id).fold(ex)(LocalAnonMut(_)), st)
          case ge: GetEnumElement[?] =>
            val (arg1, st1) = loopCheap(ge.arg, env, st)
            (ge.copy(arg = arg1), st1)
          case gs: GetStructElement[?] =>
            val (arg1, st1) = loopCheap(gs.arg, env, st)
            (gs.copy(arg = arg1), st1)
          case Global(_, _, _) | ClosureSlot(_) | Literal(_) | LitInt64(_) =>
            (ex, st)
        }

      def loopBool(
          ex: BoolExpr[A],
          env: RenameEnv,
          st: RenameState
      ): (BoolExpr[A], RenameState) =
        ex match {
          case CompareLit(arg, rel, lit) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (CompareLit(arg1, rel, lit), st1)
          case CompareInt(left, rel, right) =>
            val (left1, st1) = loopCheap(left, env, st)
            val (right1, st2) = loopCheap(right, env, st1)
            (CompareInt(left1, rel, right1), st2)
          case CompareInt64(left, rel, right) =>
            val (left1, st1) = loopCheap(left, env, st)
            val (right1, st2) = loopCheap(right, env, st1)
            (CompareInt64(left1, rel, right1), st2)
          case CompareFloat64(left, rel, right) =>
            val (left1, st1) = loopCheap(left, env, st)
            val (right1, st2) = loopCheap(right, env, st1)
            (CompareFloat64(left1, rel, right1), st2)
          case EqualsNat(arg, nat) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (EqualsNat(arg1, nat), st1)
          case And(left, right) =>
            val (left1, st1) = loopBool(left, env, st)
            val (right1, st2) = loopBool(right, env, st1)
            (And(left1, right1), st2)
          case CheckVariant(arg, expect, size, famArities) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (CheckVariant(arg1, expect, size, famArities), st1)
          case CheckVariantSet(arg, expect, size, famArities) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (CheckVariantSet(arg1, expect, size, famArities), st1)
          case SetMut(target, value) =>
            val target1 =
              env.ids.muts.get(target.ident).fold(target)(LocalAnonMut(_))
            val (value1, st1) = loopExpr(value, env, st)
            (SetMut(target1, value1), st1)
          case LetBool(arg, value, in) =>
            val (value1, st1) = loopExpr(value, env, st)
            arg match {
              case Right(name) =>
                val (name1, st2) = st1.freshName("bsts_inline_bool")
                val env1 = env.copy(bindables = env.bindables.updated(name, name1))
                val (in1, st3) = loopBool(in, env1, st2)
                (LetBool(Right(name1), value1, in1), st3)
              case Left(anon) =>
                val (anon1, st2) = st1.freshAnon
                val env1 =
                  env.copy(ids = env.ids.copy(anons = env.ids.anons.updated(anon.ident, anon1.ident)))
                val (in1, st3) = loopBool(in, env1, st2)
                (LetBool(Left(anon1), value1, in1), st3)
            }
          case LetMutBool(name, in) =>
            val (name1, st1) = st.freshMut
            val env1 =
              env.copy(ids = env.ids.copy(muts = env.ids.muts.updated(name.ident, name1.ident)))
            val (in1, st2) = loopBool(in, env1, st1)
            (LetMutBool(name1, in1), st2)
          case TrueConst =>
            (TrueConst, st)
        }

      val usedNames = allNames(lam0) | argNames
      val nextId =
        List(
          maxLocalAnonId(lam0),
          maxLocalAnonMutId(lam0),
          argAnonIds.foldLeft(-1L)(_ max _),
          argMutIds.foldLeft(-1L)(_ max _)
        ).max + 1L
      loopLambda(
        lam0,
        emptyRenameEnv,
        RenameState(usedNames, nextId)
      )._1
    }

    def betaInline(lam0: Lambda[A]): Expr[A] = {
      val Lambda(captures, recName, lamArgs, body) = renameBinders(lam0)
      val paramDemand = parameterDemandSummary(
        Lambda(captures, recName, lamArgs, body)
      )
      val baseUsedNames =
        allNames(body) |
          allNamesMany(captures.iterator ++ args.iterator) |
          recName.toSet ++
          lamArgs.iterator
      val captureTmpNames =
        freshSyntheticNames(
          prefix = "bsts_inline_capture",
          count = captures.length,
          usedNames = baseUsedNames
        )
      val captureTmpLocals: List[CheapExpr[A]] =
        captureTmpNames.map(Local(_))

      val bodyWithCaptures =
        substituteClosureSlots(captureTmpLocals.toVector, body)

      val argMemos = lamArgs.toList
        .zip(args.toList)
        .zip(paramDemand)
        .collect {
          case ((argName, argExpr), demand)
              if !demand.unused &&
                !argExpr.isInstanceOf[CheapExpr[?]] &&
                (
                  // Any eager use means the original call would have evaluated the
                  // argument before entering the helper, so binding it once at the
                  // call site preserves that behavior while avoiding duplication.
                  ((demand.eagerUses > 0) &&
                    ((demand.totalUses > 1) || (demand.cheapPositionUses > 0))) ||
                  // CheapExpr positions such as EqualsNat/GetStructElement cannot
                  // directly hold arbitrary constructor applications. Memoizing
                  // any non-cheap selector input preserves eager call semantics
                  // while giving substitution a cheap local to reference.
                  (demand.cheapPositionUses > 0)
                ) =>
            (argName, argExpr)
        }
      val argMemoNames =
        freshSyntheticNames(
          prefix = "bsts_inline_arg",
          count = argMemos.length,
          usedNames = baseUsedNames ++ captureTmpNames
        )
      val argMemoSubst =
        argMemos.iterator
          .map(_._1)
          .zip(argMemoNames.iterator.map(Local(_): Expr[A]))
          .toMap
      val directArgSubst =
        lamArgs.toList
          .zip(args.toList)
          .collect {
            case (argName, argExpr) if !argMemoSubst.contains(argName) =>
              (argName, argExpr)
          }
          .toMap
      val bodyWithArgs =
        substituteBindables(bodyWithCaptures, directArgSubst ++ argMemoSubst)

      val bodyWithRec =
        recName match {
          case Some(name) =>
            // Recursive calls still target a single lambda bound at the call
            // site; this keeps recursion intact while the non-recursive
            // arguments can still benefit from direct substitution.
            val recLam =
              Lambda(
                captures = captureTmpLocals,
                recursiveName = recName,
                args = lamArgs,
                body = body
              )
            Let(name, recLam, bodyWithArgs)
          case None =>
            bodyWithArgs
        }

      val withArgMemos =
        Let.bindNamed(argMemoNames.zip(argMemos.map(_._2)), bodyWithRec)

      Let.bindNamed(captureTmpNames.zip(captures), withArgMemos)
    }

    def loop(ex: Expr[A], aliases: Map[Bindable, Lambda[A]]): Expr[A] =
      resolveAlias(ex, aliases, Set.empty) match {
        case lam: Lambda[A] if args.tail.isEmpty && isIdentity(lam) =>
          args.head
        case lam: Lambda[A] if lam.arity == args.length =>
          betaInline(lam)
        case If(cond, thenExpr, elseExpr) =>
          If(cond, loop(thenExpr, aliases), loop(elseExpr, aliases))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            on,
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loop(branch, aliases))
            },
            default.map(loop(_, aliases))
          )
        case Always(cond, thenExpr) =>
          Always(cond, loop(thenExpr, aliases))
        case let @ Let(arg, expr, in) =>
          val canPushPastLet =
            arg match {
              case Right(name) =>
                !argNames(name)
              case Left(anon)  =>
                !argAnonIds(anon.ident)
            }
          if (canPushPastLet) {
            val aliases1 =
              arg match {
                case Right(name) =>
                  resolveAlias(expr, aliases, Set.empty) match {
                    case lam: Lambda[A] => aliases.updated(name, lam)
                    case _              => aliases - name
                  }
                case Left(_) =>
                  aliases
              }
            Let(arg, expr, loop(in, aliases1))
          } else App(let, args)
        case letMut @ LetMut(name, in) =>
          if (!argMutIds(name.ident)) LetMut(name, loop(in, aliases))
          else App(letMut, args)
        case other =>
          App(other, args)
      }

    loop(fn, Map.empty)
  }

  final case class ParamDemand(
      totalUses: Int,
      eagerUses: Int,
      branchOnlyUses: Int,
      directCalleeUses: Int,
      nonDirectCalleeUses: Int,
      cheapPositionUses: Int
  ) {
    def unused: Boolean = totalUses == 0
    def deferrable: Boolean =
      (branchOnlyUses > 0) && (eagerUses == 0)
    def lambdaCalleeOnly: Boolean =
      (totalUses > 0) && (nonDirectCalleeUses == 0)
  }

  private[bosatsu] def parameterDemandSummary[A](
      lambda: Lambda[A]
  ): Vector[ParamDemand] = {
    val args = lambda.args.toList
    val indexOf = args.zipWithIndex.toMap
    val totalUses = Array.fill(args.length)(0)
    val eagerUses = Array.fill(args.length)(0)
    val branchOnlyUses = Array.fill(args.length)(0)
    val directCalleeUses = Array.fill(args.length)(0)
    val nonDirectCalleeUses = Array.fill(args.length)(0)
    val cheapPositionUses = Array.fill(args.length)(0)

    inline def record(
        name: Bindable,
        branchOnly: Boolean,
        directCallee: Boolean,
        insideLambda: Boolean,
        cheapContext: Boolean
    ): Unit =
      indexOf.get(name) match {
        case Some(idx) =>
          totalUses(idx) += 1
          if (branchOnly && !insideLambda) branchOnlyUses(idx) += 1
          else eagerUses(idx) += 1
          if (directCallee && !insideLambda) directCalleeUses(idx) += 1
          else nonDirectCalleeUses(idx) += 1
          if (cheapContext) cheapPositionUses(idx) += 1
        case None =>
          ()
      }

    case class LoopState(
        node: ExprOrBool[A],
        branchOnly: Boolean,
        directCallee: Boolean,
        insideLambda: Boolean,
        cheapContext: Boolean,
        shadowed: Set[Bindable]
    )

    @annotation.tailrec
    def loop(todo: List[LoopState]): Unit =
      todo match {
        case LoopState(node, branchOnly, directCallee, insideLambda, cheapContext, shadowed) :: tail =>
          node match {
            case Local(name) if !shadowed(name) =>
              record(name, branchOnly, directCallee, insideLambda, cheapContext)
              loop(tail)
            case Local(_) =>
              loop(tail)
            case Lambda(captures, recName, lamArgs, body) =>
              val captureStates =
                captures.foldRight(tail) { (capture, acc) =>
                  LoopState(capture, branchOnly, false, insideLambda, cheapContext, shadowed) :: acc
                }
              loop(
                LoopState(
                  body,
                  branchOnly = false,
                  directCallee = false,
                  insideLambda = true,
                  cheapContext = false,
                  shadowed = shadowed ++ recName.toSet ++ lamArgs.toList
                ) :: captureStates
              )
            case WhileExpr(cond, effectExpr, _) =>
              loop(
                LoopState(cond, branchOnly, false, insideLambda, false, shadowed) ::
                  LoopState(effectExpr, branchOnly, false, insideLambda, false, shadowed) ::
                  tail
              )
            case App(appFn, appArgs) =>
              val argStates =
                appArgs.toList.foldRight(tail) { (arg, acc) =>
                  LoopState(arg, branchOnly, false, insideLambda, false, shadowed) :: acc
                }
              loop(
                LoopState(appFn, branchOnly, true, insideLambda, false, shadowed) :: argStates
              )
            case Let(arg, value, in) =>
              val shadowed1 =
                arg match {
                  case Right(name) => shadowed + name
                  case Left(_)     => shadowed
                }
              loop(
                LoopState(value, branchOnly, false, insideLambda, false, shadowed) ::
                  LoopState(in, branchOnly, false, insideLambda, cheapContext, shadowed1) ::
                  tail
              )
            case LetMut(_, in) =>
              loop(
                LoopState(in, branchOnly, false, insideLambda, cheapContext, shadowed) :: tail
              )
            case If(cond, thenExpr, elseExpr) =>
              loop(
                LoopState(cond, branchOnly, false, insideLambda, true, shadowed) ::
                  LoopState(thenExpr, true, false, insideLambda, false, shadowed) ::
                  LoopState(elseExpr, true, false, insideLambda, false, shadowed) ::
                  tail
              )
            case SwitchVariant(on, _, cases, default) =>
              val branchStates =
                cases.toList.foldRight(default.fold(tail) { branch =>
                  LoopState(branch, true, false, insideLambda, false, shadowed) :: tail
                }) { case ((_, branch), acc) =>
                  LoopState(branch, true, false, insideLambda, false, shadowed) :: acc
                }
              loop(
                LoopState(on, branchOnly, false, insideLambda, true, shadowed) :: branchStates
              )
            case Always(cond, thenExpr) =>
              loop(
                LoopState(cond, branchOnly, false, insideLambda, false, shadowed) ::
                  LoopState(thenExpr, branchOnly, false, insideLambda, false, shadowed) ::
                  tail
              )
            case PrevNat(of) =>
              loop(
                LoopState(of, branchOnly, false, insideLambda, false, shadowed) :: tail
              )
            case ge: GetEnumElement[?] =>
              loop(
                LoopState(ge.arg, branchOnly, false, insideLambda, true, shadowed) :: tail
              )
            case gs: GetStructElement[?] =>
              loop(
                LoopState(gs.arg, branchOnly, false, insideLambda, true, shadowed) :: tail
              )
            case CompareLit(arg, _, _) =>
              loop(LoopState(arg, branchOnly, false, insideLambda, true, shadowed) :: tail)
            case CompareInt(left, _, right) =>
              loop(
                LoopState(left, branchOnly, false, insideLambda, true, shadowed) ::
                  LoopState(right, branchOnly, false, insideLambda, true, shadowed) ::
                  tail
              )
            case CompareInt64(left, _, right) =>
              loop(
                LoopState(left, branchOnly, false, insideLambda, true, shadowed) ::
                  LoopState(right, branchOnly, false, insideLambda, true, shadowed) ::
                  tail
              )
            case CompareFloat64(left, _, right) =>
              loop(
                LoopState(left, branchOnly, false, insideLambda, true, shadowed) ::
                  LoopState(right, branchOnly, false, insideLambda, true, shadowed) ::
                  tail
              )
            case EqualsNat(arg, _) =>
              loop(LoopState(arg, branchOnly, false, insideLambda, true, shadowed) :: tail)
            case And(left, right) =>
              loop(
                LoopState(left, branchOnly, false, insideLambda, cheapContext, shadowed) ::
                  LoopState(right, branchOnly, false, insideLambda, cheapContext, shadowed) ::
                  tail
              )
            case CheckVariant(arg, _, _, _) =>
              loop(LoopState(arg, branchOnly, false, insideLambda, true, shadowed) :: tail)
            case CheckVariantSet(arg, _, _, _) =>
              loop(LoopState(arg, branchOnly, false, insideLambda, true, shadowed) :: tail)
            case SetMut(_, value) =>
              loop(
                LoopState(value, branchOnly, false, insideLambda, false, shadowed) :: tail
              )
            case LetBool(arg, value, in) =>
              val shadowed1 =
                arg match {
                  case Right(name) => shadowed + name
                  case Left(_)     => shadowed
                }
              loop(
                LoopState(value, branchOnly, false, insideLambda, cheapContext, shadowed) ::
                  LoopState(in, branchOnly, false, insideLambda, cheapContext, shadowed1) ::
                  tail
              )
            case LetMutBool(_, in) =>
              loop(
                LoopState(in, branchOnly, false, insideLambda, cheapContext, shadowed) :: tail
              )
            case Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
                Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | _: SuccNat.type |
                _: ZeroNat.type | _: TrueConst.type =>
              loop(tail)
          }
        case _ =>
          ()
      }

    loop(
      LoopState(
        lambda.body,
        branchOnly = false,
        directCallee = false,
        insideLambda = false,
        cheapContext = false,
        // The top-level lambda arguments are exactly the parameters we want to
        // measure, so only nested binders should shadow them during the walk.
        shadowed = lambda.recursiveName.toSet
      ) :: Nil
    )

    Vector.tabulate(args.length) { idx =>
      ParamDemand(
        totalUses(idx),
        eagerUses(idx),
        branchOnlyUses(idx),
        directCalleeUses(idx),
        nonDirectCalleeUses(idx),
        cheapPositionUses(idx)
      )
    }
  }

  def allNames[A](expr: Expr[A]): Set[Bindable] = {
    def loopExpr(ex: Expr[A], acc: Set[Bindable]): Set[Bindable] =
      ex match {
        case Lambda(captures, recName, args, body) =>
          val acc1 = recName.fold(acc)(acc + _)
          val acc2 = args.toList.foldLeft(acc1)(_ + _)
          val acc3 = captures.foldLeft(acc2) { case (accN, exN) =>
            loopExpr(exN, accN)
          }
          loopExpr(body, acc3)
        case WhileExpr(cond, effectExpr, _) =>
          loopExpr(effectExpr, loopBool(cond, acc))
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          val (acc1, last) = foldApp2(app, acc) { (names, fn, arg) =>
            loopExpr(arg, loopExpr(fn, names))
          }
          loopExpr(last, acc1)
        case App(fn, appArgs) =>
          appArgs.toList.foldLeft(loopExpr(fn, acc)) { case (accN, exN) =>
            loopExpr(exN, accN)
          }
        case Let(arg, value, in) =>
          val acc1 = arg match {
            case Right(name) => acc + name
            case _           => acc
          }
          loopExpr(in, loopExpr(value, acc1))
        case LetMut(_, span) =>
          loopExpr(span, acc)
        case If(cond, thenExpr, elseExpr) =>
          loopExpr(elseExpr, loopExpr(thenExpr, loopBool(cond, acc)))
        case SwitchVariant(on, _, cases, default) =>
          val acc0 = loopCheap(on, acc)
          val acc1 = default.fold(acc0)(loopExpr(_, acc0))
          cases.foldLeft(acc1) {
            case (accN, (_, branch)) =>
              loopExpr(branch, accN)
          }
        case Always(cond, thenExpr) =>
          loopExpr(thenExpr, loopBool(cond, acc))
        case PrevNat(of) =>
          loopExpr(of, acc)
        case Local(name) =>
          acc + name
        case Global(_, _, name) =>
          acc + name
        case ge: GetEnumElement[?] =>
          loopCheap(ge.arg, acc)
        case gs: GetStructElement[?] =>
          loopCheap(gs.arg, acc)
        case ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) | Literal(_) |
            LitInt64(_) |
            MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          acc
      }

    def loopCheap(ex: CheapExpr[A], acc: Set[Bindable]): Set[Bindable] =
      loopExpr(ex, acc)

    def loopBool(ex: BoolExpr[A], acc: Set[Bindable]): Set[Bindable] =
      ex match {
        case CompareLit(expr, _, _) =>
          loopCheap(expr, acc)
        case CompareInt(left, _, right) =>
          loopCheap(right, loopCheap(left, acc))
        case CompareInt64(left, _, right) =>
          loopCheap(right, loopCheap(left, acc))
        case CompareFloat64(left, _, right) =>
          loopCheap(right, loopCheap(left, acc))
        case EqualsNat(expr, _) =>
          loopCheap(expr, acc)
        case And(left, right) =>
          loopBool(right, loopBool(left, acc))
        case CheckVariant(expr, _, _, _) =>
          loopCheap(expr, acc)
        case CheckVariantSet(expr, _, _, _) =>
          loopCheap(expr, acc)
        case SetMut(_, value) =>
          loopExpr(value, acc)
        case TrueConst =>
          acc
        case LetBool(arg, value, in) =>
          val acc1 = arg match {
            case Right(name) => acc + name
            case _           => acc
          }
          loopBool(in, loopExpr(value, acc1))
        case LetMutBool(_, in) =>
          loopBool(in, acc)
      }

    loopExpr(expr, Set.empty)
  }

  private def topLevelFunctionArity[A](expr: Expr[A]): Option[Int] = {
    def sameArity(left: Option[Int], right: Option[Int]): Option[Int] =
      (left, right) match {
        case (Some(l), Some(r)) if l == r => Some(l)
        case _                            => None
      }

    def loop(
        ex: Expr[A],
        bindableArities: Map[Bindable, Int],
        anonArities: Map[Long, Int]
    ): Option[Int] =
      ex match {
        case fn: Lambda[A] =>
          Some(fn.arity)
        case Local(name) =>
          bindableArities.get(name)
        case LocalAnon(id) =>
          anonArities.get(id)
        case Let(arg, value, in) =>
          val valueArity = loop(value, bindableArities, anonArities)
          arg match {
            case Right(name) =>
              val bindableArities1 =
                valueArity match {
                  case Some(ar) => bindableArities.updated(name, ar)
                  case None     => bindableArities - name
                }
              loop(in, bindableArities1, anonArities)
            case Left(anon) =>
              val anonArities1 =
                valueArity match {
                  case Some(ar) => anonArities.updated(anon.ident, ar)
                  case None     => anonArities - anon.ident
                }
              loop(in, bindableArities, anonArities1)
          }
        case LetMut(_, in) =>
          loop(in, bindableArities, anonArities)
        case Always(_, thenExpr) =>
          loop(thenExpr, bindableArities, anonArities)
        case If(_, thenExpr, els) =>
          sameArity(
            loop(thenExpr, bindableArities, anonArities),
            loop(els, bindableArities, anonArities)
          )
        case SwitchVariant(_, _, cases, default) =>
          val defaultArity = default.flatMap(loop(_, bindableArities, anonArities))
          cases.foldLeft(defaultArity) {
            case (acc, (_, branch)) =>
              sameArity(acc, loop(branch, bindableArities, anonArities))
          }
        case _ =>
          None
      }

    loop(expr, Map.empty, Map.empty)
  }

  /** Recover a top-level lambda when normalization pushes lambda creation into
    * control-flow branches.
    */
  def recoverTopLevelLambda[A](expr: Expr[A]): Expr[A] =
    expr match {
      case _: Lambda[A] => expr
      case other        =>
        topLevelFunctionArity(other) match {
          case None        => other
          case Some(arity) =>
            val usedNames = allNames(other)
            val args: NonEmptyList[Bindable] =
              NonEmptyList.fromListUnsafe(
                freshSyntheticNames(
                  prefix = s"bsts_top$arity",
                  count = arity,
                  usedNames = usedNames
                )
              )
            val appArgs: NonEmptyList[Expr[A]] =
              args.map[Expr[A]](arg => Local(arg))
            applyArgs(other, appArgs) match {
              // Only recover a lambda if the call moved into the control
              // flow. Otherwise inlining it would just rebuild this call.
              case App(_, _) => other
              case body      => Lambda(Nil, None, args, body)
            }
        }
    }

  private def letAnons[A](
      binds: List[(LocalAnon, Expr[A])],
      in: Expr[A]
  ): Expr[A] =
    Let.bindAnons(binds, in)

  // Constructors are pure. Reuse repeated constructor creation in a scope by
  // introducing local aliases. We stay conservative and only memoize constructor
  // applications whose arguments are immutable CheapExpr values.
  private[bosatsu] def reuseConstructors[A: Order](expr: Expr[A]): Expr[A] = {
    import scala.collection.immutable.{SortedMap, SortedSet}

    given Ordering[Expr[A]] = Expr.exprOrder[A].toOrdering

    case class CseState(nextAnon: Long) {
      def nextState: (LocalAnon, CseState) = {
        val anon = LocalAnon(nextAnon)
        (anon, copy(nextAnon = nextAnon + 1L))
      }
    }

    def isImmutableCheap(ex: Expr[A]): Boolean =
      ex match {
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | Global(_, _, _) |
            Literal(_) | LitInt64(_) =>
          true
        case ge: GetEnumElement[?] =>
          isImmutableCheap(ge.arg)
        case gs: GetStructElement[?] =>
          isImmutableCheap(gs.arg)
        case LocalAnonMut(_) =>
          false
        case _ =>
          false
      }

    // Only share constructor creation with immutable cheap args.
    // Non-cheap args may need scheduling/evaluation this pass does not do.
    def isShareableCtor(ex: Expr[A]): Boolean =
      ex match {
        case App(_: ConsExpr, args) =>
          args.forall(isImmutableCheap)
        case cons: ConsExpr =>
          cons.arity == 0
        case _ =>
          false
      }

    def countExprs(exprs: List[Expr[A]]): SortedMap[Expr[A], Int] =
      exprs.foldLeft(SortedMap.empty[Expr[A], Int]) { case (acc, ex) =>
        acc.updated(ex, acc.getOrElse(ex, 0) + 1)
      }

    def distinctInOrder(exprs: List[Expr[A]]): List[Expr[A]] = {
      val (rev, _) =
        exprs.foldLeft((List.empty[Expr[A]], SortedSet.empty[Expr[A]])) {
          case ((acc, seen), ex) =>
            if (seen(ex)) (acc, seen)
            else (ex :: acc, seen + ex)
        }
      rev.reverse
    }

    // "Linear scope" traversal:
    // - traverse application / PrevNat trees
    // - stop at control-flow and binding boundaries (If/Let/Lambda/etc.)
    def collectLinearInOrder(ex: Expr[A]): List[Expr[A]] = {
      val b = List.newBuilder[Expr[A]]

      def loop(e: Expr[A]): Unit = {
        if (isShareableCtor(e)) b += e
        e match {
          case App(fn, args) =>
            loop(fn)
            args.toList.foreach(loop)
          case PrevNat(of) =>
            loop(of)
          case _ =>
            ()
        }
      }

      loop(ex)
      b.result()
    }

    def replaceLinear(
        ex: Expr[A],
        replace: SortedMap[Expr[A], LocalAnon]
    ): Expr[A] =
      replace.get(ex) match {
        case Some(loc) =>
          loc
        case None =>
          ex match {
            case App(fn, args) =>
              App(
                replaceLinear(fn, replace),
                args.map(replaceLinear(_, replace))
              )
            case PrevNat(of) =>
              PrevNat(replaceLinear(of, replace))
            case _ =>
              ex
          }
      }

    def allocateBinds(
        keys: List[Expr[A]],
        st: CseState
    ): (List[(LocalAnon, Expr[A])], CseState) =
      keys.foldLeft((List.empty[(LocalAnon, Expr[A])], st)) {
        case ((acc, state), key) =>
          val (anon, state1) = state.nextState
          (((anon, key) :: acc), state1)
      } match {
        case (rev, st1) => (rev.reverse, st1)
      }

    def linearScopeCse(ex: Expr[A], st: CseState): (Expr[A], CseState) = {
      val occs = collectLinearInOrder(ex)
      val counts = countExprs(occs)
      val dupes =
        distinctInOrder(occs.filter(k => counts.getOrElse(k, 0) > 1))

      if (dupes.isEmpty) (ex, st)
      else {
        val (binds, st1) = allocateBinds(dupes, st)
        val replace = SortedMap.from(binds.map(_.swap))
        (letAnons(binds, replaceLinear(ex, replace)), st1)
      }
    }

    def ifBranchCse(
        cond: BoolExpr[A],
        thenExpr: Expr[A],
        elseExpr: Expr[A],
        st: CseState
    ): (Expr[A], CseState) = {
      def readsBlocked(
          ex: Expr[A],
          blockedBindables: Set[Bindable],
          blockedAnonIds: Set[Long]
      ): Boolean =
        ex match {
          case Local(name) =>
            blockedBindables(name)
          case LocalAnon(id) =>
            blockedAnonIds(id)
          case App(fn, args) =>
            readsBlocked(fn, blockedBindables, blockedAnonIds) ||
            args.exists(readsBlocked(_, blockedBindables, blockedAnonIds))
          case PrevNat(of) =>
            readsBlocked(of, blockedBindables, blockedAnonIds)
          case ge: GetEnumElement[?] =>
            readsBlocked(ge.arg, blockedBindables, blockedAnonIds)
          case gs: GetStructElement[?] =>
            readsBlocked(gs.arg, blockedBindables, blockedAnonIds)
          case _ =>
            false
        }

      def collectBranchInOrder(
          ex: Expr[A],
          blockedBindables: Set[Bindable],
          blockedAnonIds: Set[Long]
      ): List[Expr[A]] = {
        val b = List.newBuilder[Expr[A]]

        def loop(
            e: Expr[A],
            blockedBindables: Set[Bindable],
            blockedAnonIds: Set[Long]
        ): Unit = {
          if (
            isShareableCtor(e) && !readsBlocked(
              e,
              blockedBindables,
              blockedAnonIds
            )
          )
            b += e
          e match {
            case App(fn, args) =>
              loop(fn, blockedBindables, blockedAnonIds)
              args.toList.foreach(loop(_, blockedBindables, blockedAnonIds))
            case PrevNat(of) =>
              loop(of, blockedBindables, blockedAnonIds)
            case Let(arg, value, in) =>
              loop(value, blockedBindables, blockedAnonIds)
              arg match {
                case Right(name) =>
                  loop(in, blockedBindables + name, blockedAnonIds)
                case Left(LocalAnon(id)) =>
                  loop(in, blockedBindables, blockedAnonIds + id)
              }
            case _ =>
              ()
          }
        }

        loop(ex, blockedBindables, blockedAnonIds)
        b.result()
      }

      def replaceBranch(
          ex: Expr[A],
          replace: SortedMap[Expr[A], LocalAnon],
          blockedBindables: Set[Bindable],
          blockedAnonIds: Set[Long]
      ): Expr[A] =
        replace.get(ex) match {
          case Some(loc)
              if !readsBlocked(ex, blockedBindables, blockedAnonIds) =>
            loc
          case _ =>
            ex match {
              case App(fn, args) =>
                App(
                  replaceBranch(fn, replace, blockedBindables, blockedAnonIds),
                  args.map(
                    replaceBranch(_, replace, blockedBindables, blockedAnonIds)
                  )
                )
              case PrevNat(of) =>
                PrevNat(
                  replaceBranch(of, replace, blockedBindables, blockedAnonIds)
                )
              case Let(arg, value, in) =>
                val value1 =
                  replaceBranch(
                    value,
                    replace,
                    blockedBindables,
                    blockedAnonIds
                  )
                arg match {
                  case Right(name) =>
                    Let(
                      arg,
                      value1,
                      replaceBranch(
                        in,
                        replace,
                        blockedBindables + name,
                        blockedAnonIds
                      )
                    )
                  case Left(LocalAnon(id)) =>
                    Let(
                      arg,
                      value1,
                      replaceBranch(
                        in,
                        replace,
                        blockedBindables,
                        blockedAnonIds + id
                      )
                    )
                }
              case _ =>
                ex
            }
        }

      val thenOccs = collectBranchInOrder(thenExpr, Set.empty, Set.empty)
      val elseOccs = collectBranchInOrder(elseExpr, Set.empty, Set.empty)
      val elseSet = SortedSet.from(elseOccs)
      val common = distinctInOrder(thenOccs.filter(elseSet))

      if (common.isEmpty) (If(cond, thenExpr, elseExpr), st)
      else {
        val (binds, st1) = allocateBinds(common, st)
        val replace = SortedMap.from(binds.map(_.swap))
        val then1 = replaceBranch(thenExpr, replace, Set.empty, Set.empty)
        val else1 = replaceBranch(elseExpr, replace, Set.empty, Set.empty)
        (letAnons(binds, If(cond, then1, else1)), st1)
      }
    }

    def mapExprs(
        exprs: List[Expr[A]],
        st: CseState
    ): (List[Expr[A]], CseState) =
      exprs.foldLeft((List.empty[Expr[A]], st)) { case ((acc, curr), ex) =>
        val (ex1, curr1) = recurExpr(ex, curr)
        (ex1 :: acc, curr1)
      } match {
        case (rev, st1) => (rev.reverse, st1)
      }

    def recurBool(b: BoolExpr[A], st: CseState): (BoolExpr[A], CseState) =
      b match {
        case And(left, right) =>
          val (l1, st1) = recurBool(left, st)
          val (r1, st2) = recurBool(right, st1)
          (And(l1, r1), st2)
        case SetMut(target, expr) =>
          val (expr1, st1) = recurExpr(expr, st)
          (SetMut(target, expr1), st1)
        case LetBool(arg, expr, in) =>
          val (expr1, st1) = recurExpr(expr, st)
          val (in1, st2) = recurBool(in, st1)
          (LetBool(arg, expr1, in1), st2)
        case LetMutBool(name, in) =>
          val (in1, st1) = recurBool(in, st)
          (LetMutBool(name, in1), st1)
        case CompareLit(_, _, _) | CompareInt(_, _, _) | CompareInt64(_, _, _) |
            CompareFloat64(_, _, _) | EqualsNat(_, _) | CheckVariant(_, _, _, _) |
            CheckVariantSet(_, _, _, _) | TrueConst =>
          // these hold only cheap expressions, which contain no constructor
          // application to share
          (b, st)
      }

    def recurExpr(ex: Expr[A], st: CseState): (Expr[A], CseState) = {
      val (rewritten, st1) =
        ex match {
          case Lambda(captures, recursiveName, args, body) =>
            val (captures1, stCaptures) = mapExprs(captures, st)
            val (body1, stBody) = recurExpr(body, stCaptures)
            (Lambda(captures1, recursiveName, args, body1), stBody)
          case WhileExpr(cond, effectExpr, result) =>
            val (cond1, stCond) = recurBool(cond, st)
            val (effectExpr1, stEffect) = recurExpr(effectExpr, stCond)
            (WhileExpr(cond1, effectExpr1, result), stEffect)
          case App(fn, args) =>
            val (fn1, stFn) = recurExpr(fn, st)
            val (args1, stArgs) = mapExprs(args.toList, stFn)
            (App(fn1, NonEmptyList.fromListUnsafe(args1)), stArgs)
          case Let(arg, expr, in) =>
            val (expr1, stExpr) = recurExpr(expr, st)
            val (in1, stIn) = recurExpr(in, stExpr)
            (Let(arg, expr1, in1), stIn)
          case LetMut(name, span) =>
            val (span1, st1) = recurExpr(span, st)
            (LetMut(name, span1), st1)
          case If(cond, thenExpr, elseExpr) =>
            val (cond1, stCond) = recurBool(cond, st)
            val (then1, stThen) = recurExpr(thenExpr, stCond)
            val (else1, stElse) = recurExpr(elseExpr, stThen)
            ifBranchCse(cond1, then1, else1, stElse)
          case SwitchVariant(on, famArities, cases, default) =>
            val (casesRev, stCases) =
              cases.toList.foldLeft((List.empty[(Int, Expr[A])], st)) {
                case ((acc, currSt), (variant, branch)) =>
                  val (branch1, st1) = recurExpr(branch, currSt)
                  ((variant, branch1) :: acc, st1)
              }
            val (default1, stDefault) =
              default match {
                case Some(defaultExpr) =>
                  val (defaultExpr1, st1) = recurExpr(defaultExpr, stCases)
                  (Some(defaultExpr1), st1)
                case None              =>
                  (None, stCases)
              }
            (
              SwitchVariant(
                on,
                famArities,
                NonEmptyList.fromListUnsafe(casesRev.reverse),
                default1
              ),
              stDefault
            )
          case Always(cond, thenExpr) =>
            val (cond1, stCond) = recurBool(cond, st)
            val (then1, stThen) = recurExpr(thenExpr, stCond)
            (Always(cond1, then1), stThen)
          case PrevNat(of) =>
            val (of1, st1) = recurExpr(of, st)
            (PrevNat(of1), st1)
          case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
              Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
              SuccNat | ZeroNat | GetEnumElement(_, _, _, _, _) |
              GetStructElement(_, _, _) =>
            (ex, st)
        }

      linearScopeCse(rewritten, st1)
    }

    StackSafe.onStackOverflow {
      // Each child scope is rewritten before its parent searches for common
      // constructors. Bounding the search avoids revisiting every suffix
      // of a long application spine.
      if (exprWeight(expr) > MaxConstructorReuseWeight) expr
      else {
        val maxId = 0L.max(maxLocalAnonId(expr)).max(maxLocalAnonMutId(expr))
        recurExpr(expr, CseState(maxId + 1L))._1
      }
    }(expr)
  }

  private val HoistInvariantLoopLetsMinWeight: Int = 4

  // Hoist loop-invariant leading lets out of canonical recursion loops.
  private[bosatsu] def hoistInvariantLoopLets[A](expr: Expr[A]): Expr[A] = {
    def canHoist(
        loopCond: BoolExpr[A],
        arg: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: Expr[A]
    ): Boolean = {
      val noShadowingHazard =
        arg match {
          case Right(name) =>
            !BoolExpr.referencesBindable(loopCond, name)
          case Left(_) =>
            true
        }

      noShadowingHazard &&
      Expr.usesBinding(in, arg) &&
      !hasSideEffect(value) &&
      !Expr.readsMutable(value) &&
      !Expr.containsWhileExpr(value) &&
      // Cheap bindings still extend live ranges and inflate the residual loop
      // body; require non-trivial work before we move them.
      !isTriviallyCheap(value) &&
      (exprWeight(value) >= HoistInvariantLoopLetsMinWeight)
    }

    @annotation.tailrec
    def collectHoistedPrefix(
        loopCond: BoolExpr[A],
        effectExpr: Expr[A],
        revAcc: List[(Either[LocalAnon, Bindable], Expr[A])]
    ): (List[(Either[LocalAnon, Bindable], Expr[A])], Expr[A]) =
      effectExpr match {
        case Let(arg, value, in) if canHoist(loopCond, arg, value, in) =>
          collectHoistedPrefix(loopCond, in, (arg, value) :: revAcc)
        case _ =>
          (revAcc.reverse, effectExpr)
      }

    def rewriteCanonicalRecursionLoop(
        condExpr: BoolExpr[A],
        thenExpr: Expr[A]
    ): Expr[A] =
      (condExpr, thenExpr) match {
        case (
              setCond @ SetMut(condMut, TrueExpr),
              WhileExpr(loopCond, effectExpr, result)
            ) if loopCond == isTrueExpr(condMut) =>
          val (hoisted, residualEffect) =
            collectHoistedPrefix(loopCond, effectExpr, Nil)
          if (hoisted.isEmpty) Always(setCond, thenExpr)
          else
            Let.bindAll(
              hoisted,
              Always(setCond, WhileExpr(loopCond, residualEffect, result))
            )
        case _ =>
          Always(condExpr, thenExpr)
      }

    def recurBool(b: BoolExpr[A]): BoolExpr[A] =
      b match {
        case And(left, right) =>
          And(recurBool(left), recurBool(right))
        case SetMut(target, value) =>
          SetMut(target, recurExpr(value))
        case LetBool(arg, value, in) =>
          LetBool(arg, recurExpr(value), recurBool(in))
        case LetMutBool(name, in) =>
          LetMutBool(name, recurBool(in))
        case CompareLit(_, _, _) | CompareInt(_, _, _) | CompareInt64(_, _, _) |
            CompareFloat64(_, _, _) | EqualsNat(_, _) | CheckVariant(_, _, _, _) |
            CheckVariantSet(_, _, _, _) | TrueConst =>
          // these hold only cheap expressions, which hold no loops
          b
      }

    def recurExpr(ex: Expr[A]): Expr[A] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          Lambda(captures.map(recurExpr), recursiveName, args, recurExpr(body))
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(recurBool(cond), recurExpr(effectExpr), result)
        case App(fn, args) =>
          App(recurExpr(fn), args.map(recurExpr))
        case Let(arg, value, in) =>
          Let(arg, recurExpr(value), recurExpr(in))
        case LetMut(name, span) =>
          LetMut(name, recurExpr(span))
        case If(cond, thenExpr, elseExpr) =>
          If(recurBool(cond), recurExpr(thenExpr), recurExpr(elseExpr))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            on,
            famArities,
            cases.map { case (variant, branch) =>
              (variant, recurExpr(branch))
            },
            default.map(recurExpr)
          )
        case Always(cond, thenExpr) =>
          rewriteCanonicalRecursionLoop(recurBool(cond), recurExpr(thenExpr))
        case PrevNat(of) =>
          PrevNat(recurExpr(of))
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
            SuccNat | ZeroNat | GetEnumElement(_, _, _, _, _) |
            GetStructElement(_, _, _) =>
          ex
      }

    // This pass is a pure optimization. If recursion gets too deep, keep
    // semantics by returning the original expression.
    StackSafe.onStackOverflow(recurExpr(expr))(expr)
  }

  private def canSinkBranchOnlyLet[A](value: Expr[A]): Boolean =
    !hasSideEffect(value) &&
      !Expr.readsMutable(value) &&
      !Expr.containsWhileExpr(value)

  // Defer pure work until the branches that actually need it after inlining
  // has exposed control flow. This is the Matchless analogue of the existing
  // TypedExpr let-to-match sinking rewrite.
  private[bosatsu] def sinkBranchOnlyLets[A](expr: Expr[A]): Expr[A] = {
    def sinkIntoUsedBranch(
        arg: Either[LocalAnon, Bindable],
        value: Expr[A],
        branch: Expr[A],
        uses: Boolean
    ): Expr[A] =
      if (uses) loopExpr(Let(arg, value, branch))
      else branch

    def sinkBinding(
        arg: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: Expr[A]
    ): Option[Expr[A]] =
      if (!canSinkBranchOnlyLet(value)) None
      else
        in match {
          case If(cond, thenExpr, elseExpr)
              if !BoolExpr.usesBinding(cond, arg) =>
            val thenUses = Expr.usesBinding(thenExpr, arg)
            val elseUses = Expr.usesBinding(elseExpr, arg)

            if (thenUses && elseUses) None
            else if (!thenUses && !elseUses) Some(in)
            else
              Some(
                If(
                  cond,
                  sinkIntoUsedBranch(arg, value, thenExpr, thenUses),
                  sinkIntoUsedBranch(arg, value, elseExpr, elseUses)
                )
              )

          case SwitchVariant(on, famArities, cases, default)
              if !Expr.usesBinding(on, arg) =>
            val caseUses = cases.map { case (_, branch) =>
              Expr.usesBinding(branch, arg)
            }
            val defaultUses = default.map(Expr.usesBinding(_, arg))
            val anyUses =
              caseUses.exists(identity) || defaultUses.contains(true)
            val allUses =
              caseUses.forall(identity) && defaultUses.forall(identity)

            if (allUses) None
            else if (!anyUses) Some(in)
            else {
              val cases1 =
                cases.zip(caseUses).map { case ((variant, branch), uses) =>
                  (variant, sinkIntoUsedBranch(arg, value, branch, uses))
                }
              val default1 =
                default.zip(defaultUses).map { case (branch, uses) =>
                  sinkIntoUsedBranch(arg, value, branch, uses)
                }

              Some(SwitchVariant(on, famArities, cases1, default1))
            }

          case _ =>
            None
        }

    def loopBool(boolExpr: BoolExpr[A]): BoolExpr[A] =
      boolExpr match {
        case And(left, right) =>
          And(loopBool(left), loopBool(right))
        case SetMut(target, value) =>
          SetMut(target, loopExpr(value))
        case LetBool(arg, value, in) =>
          LetBool(arg, loopExpr(value), loopBool(in))
        case LetMutBool(name, in) =>
          LetMutBool(name, loopBool(in))
        case CompareLit(_, _, _) | CompareInt(_, _, _) | CompareInt64(_, _, _) |
            CompareFloat64(_, _, _) | EqualsNat(_, _) | CheckVariant(_, _, _, _) |
            CheckVariantSet(_, _, _, _) | TrueConst =>
          // these hold only cheap expressions, which hold no lets
          boolExpr
      }

    def loopExpr(ex: Expr[A]): Expr[A] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          Lambda(captures.map(loopExpr), recursiveName, args, loopExpr(body))
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(loopBool(cond), loopExpr(effectExpr), result)
        case App(fn, args) =>
          App(loopExpr(fn), args.map(loopExpr))
        case Let(arg, value, in) =>
          val value1 = loopExpr(value)
          val in1 = loopExpr(in)
          sinkBinding(arg, value1, in1).getOrElse(Let(arg, value1, in1))
        case LetMut(name, span) =>
          LetMut(name, loopExpr(span))
        case If(cond, thenExpr, elseExpr) =>
          If(loopBool(cond), loopExpr(thenExpr), loopExpr(elseExpr))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            on,
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loopExpr(branch))
            },
            default.map(loopExpr)
          )
        case Always(cond, thenExpr) =>
          Always(loopBool(cond), loopExpr(thenExpr))
        case PrevNat(of) =>
          PrevNat(loopExpr(of))
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
            SuccNat | ZeroNat | GetEnumElement(_, _, _, _, _) |
            GetStructElement(_, _, _) =>
          ex
      }

    StackSafe.onStackOverflow(loopExpr(expr))(expr)
  }

  // Evaluate selector-like tests against locally known pure values so inlining
  // can collapse branches such as `let x = False in if x then ... else ...`.
  private[bosatsu] def simplifyKnownConditions[A](expr: Expr[A]): Expr[A] = {
    case class KnownEnv(
        bindables: Map[Bindable, Expr[A]],
        anons: Map[Long, Expr[A]]
    )

    val emptyEnv = KnownEnv(Map.empty, Map.empty)

    def shadowBinding(
        env: KnownEnv,
        arg: Either[LocalAnon, Bindable]
    ): KnownEnv =
      arg match {
        case Right(name) =>
          env.copy(bindables = env.bindables - name)
        case Left(LocalAnon(id)) =>
          env.copy(anons = env.anons - id)
      }

    def knownValue(
        ex: Expr[A],
        env: KnownEnv,
        seenBindables: Set[Bindable],
        seenAnons: Set[Long]
    ): Option[Expr[A]] =
      ex match {
        case Local(name) if !seenBindables(name) =>
          env.bindables
            .get(name)
            .flatMap(knownValue(_, env, seenBindables + name, seenAnons))
        case LocalAnon(id) if !seenAnons(id) =>
          env.anons
            .get(id)
            .flatMap(knownValue(_, env, seenBindables, seenAnons + id))
        case lam: Lambda[A] if lam.recursiveName.isEmpty =>
          Some(lam)
        case global @ Global(_, _, _) =>
          Some(global)
        case lit @ (Literal(_) | LitInt64(_)) =>
          Some(lit)
        case enumExpr @ MakeEnum(_, 0, _) =>
          Some(enumExpr)
        case structExpr @ MakeStruct(0) =>
          Some(structExpr)
        case ZeroNat =>
          Some(ZeroNat)
        case App(cons @ MakeEnum(_, arity, _), args) if args.length == arity =>
          args.toList
            .traverse(knownValue(_, env, seenBindables, seenAnons))
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(cons @ MakeStruct(arity), args) if args.length == arity =>
          args.toList
            .traverse(knownValue(_, env, seenBindables, seenAnons))
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(SuccNat, NonEmptyList(arg, Nil)) =>
          knownValue(arg, env, seenBindables, seenAnons)
            .map(arg1 => App(SuccNat, NonEmptyList.one(arg1)))
        case PrevNat(of) =>
          knownValue(of, env, seenBindables, seenAnons).collect {
            case App(SuccNat, NonEmptyList(prev, Nil)) => prev
          }
        case GetEnumElement(arg, variant, index, size, _) =>
          knownValue(arg, env, seenBindables, seenAnons).flatMap {
            case App(MakeEnum(v, arity, _), args)
                if (v == variant) && (arity == size) =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case GetStructElement(arg, index, size) =>
          knownValue(arg, env, seenBindables, seenAnons).flatMap {
            case App(MakeStruct(arity), args) if arity == size =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case _ =>
          None
      }

    def knownEnumTag(ex: Expr[A], env: KnownEnv): Option[(Int, Int, List[Int])] =
      knownValue(ex, env, Set.empty, Set.empty).flatMap {
        case MakeEnum(variant, 0, famArities) =>
          Some((variant, 0, famArities))
        case App(MakeEnum(variant, arity, famArities), args)
            if args.length == arity =>
          Some((variant, arity, famArities))
        case _ =>
          None
      }

    def knownNatTag(ex: Expr[A], env: KnownEnv): Option[DataRepr.Nat] =
      knownValue(ex, env, Set.empty, Set.empty).flatMap {
        case ZeroNat                            => Some(DataRepr.ZeroNat)
        case App(SuccNat, NonEmptyList(_, Nil)) => Some(DataRepr.SuccNat)
        case _                                  => None
      }

    def compareLitBoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Lit
    ): Option[Boolean] =
      left match {
        case Literal(found) =>
          compareLiteralValues(found, rel, right)
        case _ =>
          None
      }

    def compareIntBoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Expr[A]
    ): Option[Boolean] =
      (left, right) match {
        case (Literal(Lit.Integer(lhs)), Literal(Lit.Integer(rhs))) =>
          Some(compareRelHolds(rel, lhs.compareTo(rhs)))
        case _ =>
          None
      }

    def compareInt64BoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Expr[A]
    ): Option[Boolean] =
      (left, right) match {
        case (LitInt64(lhs), LitInt64(rhs)) =>
          Some(compareRelHolds(rel, java.lang.Long.compare(lhs, rhs)))
        case _ =>
          None
      }

    def compareFloat64BoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Expr[A]
    ): Option[Boolean] =
      (left, right) match {
        case (Literal(lhs: Lit.Float64), Literal(rhs: Lit.Float64)) =>
          Some(compareFloat64Values(lhs.toDouble, rel, rhs.toDouble))
        case _ =>
          None
      }

    def boolValue(ex: BoolExpr[A], env: KnownEnv): Option[Boolean] =
      ex match {
        case CompareLit(expr, rel, lit) =>
          knownValue(expr, env, Set.empty, Set.empty).flatMap(compareLitBoolValue(_, rel, lit))
        case CompareInt(left, rel, right) =>
          (
            knownValue(left, env, Set.empty, Set.empty),
            knownValue(right, env, Set.empty, Set.empty)
          ).flatMapN(compareIntBoolValue(_, rel, _))
        case CompareInt64(left, rel, right) =>
          (
            knownValue(left, env, Set.empty, Set.empty),
            knownValue(right, env, Set.empty, Set.empty)
          ).flatMapN(compareInt64BoolValue(_, rel, _))
        case CompareFloat64(left, rel, right) =>
          (
            knownValue(left, env, Set.empty, Set.empty),
            knownValue(right, env, Set.empty, Set.empty)
          ).flatMapN(compareFloat64BoolValue(_, rel, _))
        case EqualsNat(expr, nat) =>
          knownNatTag(expr, env).map(_ == nat)
        case And(left, right) =>
          (boolValue(left, env), boolValue(right, env)) match {
            case (Some(false), _) | (_, Some(false)) =>
              Some(false)
            case (Some(true), other) =>
              other
            case (other, Some(true)) =>
              other
            case _ =>
              None
          }
        case CheckVariant(expr, expect, size, famArities) =>
          knownEnumTag(expr, env).collect {
            case (variant, `size`, famArities1) if famArities1 == famArities =>
              variant == expect
          }
        case CheckVariantSet(expr, expect, size, famArities) =>
          knownEnumTag(expr, env).collect {
            case (variant, `size`, famArities1) if famArities1 == famArities =>
              expect.exists(_ == variant)
          }
        case LetBool(arg, value, in) =>
          boolValue(in, extendEnv(env, arg, value))
        case TrueConst =>
          Some(true)
        case SetMut(_, _) | LetMutBool(_, _) =>
          None
      }

    def extendEnv(
        env: KnownEnv,
        arg: Either[LocalAnon, Bindable],
        value: Expr[A]
    ): KnownEnv = {
      val base = shadowBinding(env, arg)
      knownValue(value, env, Set.empty, Set.empty) match {
        case Some(value1) =>
          arg match {
            case Right(name) =>
              base.copy(bindables = base.bindables.updated(name, value1))
            case Left(LocalAnon(id)) =>
              base.copy(anons = base.anons.updated(id, value1))
          }
        case None =>
          base
      }
    }

    def canDiscardBinding(value: Expr[A], env: KnownEnv): Boolean =
      knownValue(value, env, Set.empty, Set.empty).isDefined || (value match {
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | Global(_, _, _) |
            Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
            ZeroNat | Lambda(_, _, _, _) =>
          true
        case _ =>
          false
      })

    // A projection in a cheap position can only be replaced by a known value
    // that is itself cheap. A known constructor application is a value, but
    // it allocates, so the projection stays.
    def recurExprCheap(ex: CheapExpr[A], env: KnownEnv): CheapExpr[A] =
      ex match {
        case GetEnumElement(arg, variant, index, size, famArities) =>
          foldKnownCheap(
            GetEnumElement(
              recurExprCheap(arg, env),
              variant,
              index,
              size,
              famArities
            ),
            env
          )
        case GetStructElement(arg, index, size) =>
          foldKnownCheap(
            GetStructElement(recurExprCheap(arg, env), index, size),
            env
          )
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) =>
          ex
      }

    def foldKnownCheap(rewritten: CheapExpr[A], env: KnownEnv): CheapExpr[A] =
      knownValue(rewritten, env, Set.empty, Set.empty) match {
        case Some(cheap: CheapExpr[A]) => recurExprCheap(cheap, env)
        case _                         => rewritten
      }

    def recurBool(ex: BoolExpr[A], env: KnownEnv): BoolExpr[A] =
      ex match {
        case CompareLit(expr, rel, lit) =>
          CompareLit(recurExprCheap(expr, env), rel, lit)
        case CompareInt(left, rel, right) =>
          CompareInt(recurExprCheap(left, env), rel, recurExprCheap(right, env))
        case CompareInt64(left, rel, right) =>
          CompareInt64(recurExprCheap(left, env), rel, recurExprCheap(right, env))
        case CompareFloat64(left, rel, right) =>
          CompareFloat64(recurExprCheap(left, env), rel, recurExprCheap(right, env))
        case EqualsNat(expr, nat) =>
          EqualsNat(recurExprCheap(expr, env), nat)
        case And(left, right) =>
          (recurBool(left, env), recurBool(right, env)) match {
            case (TrueConst, right1) => right1
            case (left1, TrueConst)  => left1
            case (left1, right1)     => And(left1, right1)
          }
        case CheckVariant(expr, expect, size, famArities) =>
          CheckVariant(recurExprCheap(expr, env), expect, size, famArities)
        case CheckVariantSet(expr, expect, size, famArities) =>
          CheckVariantSet(
            recurExprCheap(expr, env),
            expect,
            size,
            famArities
          )
        case SetMut(target, value) =>
          SetMut(target, recurExpr(value, env))
        case LetBool(arg, value, in) =>
          val value1 = recurExpr(value, env)
          val env1 = extendEnv(env, arg, value1)
          val in1 = recurBool(in, env1)
          if (!BoolExpr.usesBinding(in1, arg) && canDiscardBinding(value1, env))
            in1
          else LetBool(arg, value1, in1)
        case LetMutBool(name, in) =>
          LetMutBool(name, recurBool(in, env))
        case TrueConst =>
          TrueConst
      }

    // Only forward immutable references across a call with no intervening
    // binders. In particular, opening an existential can leave a fresh name
    // for an argument in `let opened = x in k(opened)`.
    def simplifyLet(
        arg: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: Expr[A]
    ): Expr[A] =
      (value, in) match {
        case (Local(_) | LocalAnon(_), App(fn @ (Global(_, _, _) | ClosureSlot(_)), args))
            if args.forall {
              case Local(_) | LocalAnon(_) => true
              case _                       => false
            } =>
          App(fn, args.map { actual =>
            (arg, actual) match {
              case (Right(x), Local(y)) if x == y    => value
              case (Left(x), y: LocalAnon) if x == y => value
              case _                                  => actual
            }
          })
        case _ =>
          arg match {
            case Left(x)  => Let(x, value, in)
            case Right(x) => Let(x, value, in)
          }
      }

    def forwardsArgs(
        params: NonEmptyList[Bindable],
        actuals: NonEmptyList[Expr[A]]
    ): Boolean =
      params.toList.corresponds(actuals.toList) {
        case (x, Local(y)) => x == y
        case _             => false
      }

    // A closed global or the sole capture already denotes the function.
    // Do not hoist a computation out of the lambda or drop other captures.
    def simplifyLambda(fn: Lambda[A]): Expr[A] =
      fn match {
        case Lambda(captures, None, args, App(target, actuals))
            if forwardsArgs(args, actuals) =>
          (captures, target) match {
            case (Nil, g @ Global(_, _, _))     => g
            case (value :: Nil, ClosureSlot(0)) => value
            case _                              => fn
          }
        case _ => canonicalLambda(fn)
      }

    def recurExpr(ex: Expr[A], env: KnownEnv): Expr[A] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          val bodyEnv =
            env.copy(bindables = env.bindables -- recursiveName.toSet -- args.toList)
          simplifyLambda(
            Lambda(
              captures.map(recurExpr(_, env)),
              recursiveName,
              args,
              recurExpr(body, bodyEnv)
            )
          )
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(recurBool(cond, env), recurExpr(effectExpr, env), result)
        case App(fn, args) =>
          val fn1 = recurExpr(fn, env)
          val args1 = args.map(recurExpr(_, env))
          val resolvedFn =
            knownValue(fn1, env, Set.empty, Set.empty).getOrElse(fn1)

          recoverTopLevelLambda(resolvedFn) match {
            case lam: Lambda[A] if args1.tail.isEmpty && isIdentity(lam) =>
              args1.head
            case lam: Lambda[A] if lam.arity == args1.length =>
              recurExpr(inlineApplyArgs(lam, args1), env)
            case _ =>
              App(resolvedFn, args1)
          }
        case Let(arg, value, in) =>
          val value1 = recurExpr(value, env)
          val env1 = extendEnv(env, arg, value1)
          val in1 = recurExpr(in, env1)
          if (!Expr.usesBinding(in1, arg) && canDiscardBinding(value1, env)) in1
          else simplifyLet(arg, value1, in1)
        case LetMut(name, in) =>
          LetMut(name, recurExpr(in, env))
        case If(cond, thenExpr, elseExpr) =>
          val cond1 = recurBool(cond, env)
          if (!hasSideEffect(cond1))
            boolValue(cond1, env) match {
              case Some(true) =>
                recurExpr(thenExpr, env)
              case Some(false) =>
                recurExpr(elseExpr, env)
              case None =>
                If(
                  cond1,
                  recurExpr(thenExpr, env),
                  recurExpr(elseExpr, env)
                )
            }
          else
            If(
              cond1,
              recurExpr(thenExpr, env),
              recurExpr(elseExpr, env)
            )
        case SwitchVariant(on, famArities, cases, default) =>
          val on1 = recurExprCheap(on, env)
          knownEnumTag(on1, env) match {
            case Some((variant, _, famArities1)) if famArities1 == famArities =>
              val branch =
                cases.collectFirst { case (`variant`, value) => value }
                  .orElse(default)
              branch match {
                case Some(expr1) => recurExpr(expr1, env)
                case None        =>
                  SwitchVariant(
                    on1,
                    famArities,
                    cases.map { case (caseVariant, branchExpr) =>
                      (caseVariant, recurExpr(branchExpr, env))
                    },
                    default.map(recurExpr(_, env))
                  )
              }
            case _ =>
              SwitchVariant(
                on1,
                famArities,
                cases.map { case (variant, branch) =>
                  (variant, recurExpr(branch, env))
                },
                default.map(recurExpr(_, env))
              )
          }
        case Always(cond, thenExpr) =>
          val cond1 = recurBool(cond, env)
          if (!hasSideEffect(cond1) && boolValue(cond1, env).contains(true))
            recurExpr(thenExpr, env)
          else
            Always(cond1, recurExpr(thenExpr, env))
        case PrevNat(of) =>
          PrevNat(recurExpr(of, env))
        case GetEnumElement(arg, variant, index, size, famArities) =>
          val rewritten = GetEnumElement(
            recurExprCheap(arg, env),
            variant,
            index,
            size,
            famArities
          )
          knownValue(rewritten, env, Set.empty, Set.empty).fold(rewritten: Expr[A])(recurExpr(_, env))
        case GetStructElement(arg, index, size) =>
          val rewritten = GetStructElement(recurExprCheap(arg, env), index, size)
          knownValue(rewritten, env, Set.empty, Set.empty).fold(rewritten: Expr[A])(recurExpr(_, env))
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
            SuccNat | ZeroNat =>
          ex
      }

    // This pass is a pure optimization. If recursion gets too deep, keep
    // semantics by returning the original expression.
    StackSafe.onStackOverflow(recurExpr(expr, emptyEnv))(expr)
  }

  case class LetMut[A](name: LocalAnonMut, span: Expr[A]) extends Expr[A] {
    // often we have several LetMut at once, return all them
    def flatten: (NonEmptyList[LocalAnonMut], Expr[A]) = {
      var reverseNames: List[LocalAnonMut] = name :: Nil
      var tailExpr: Expr[A] = span
      var done = false

      while (!done) {
        tailExpr match {
          case LetMut(nextName, nextTail) =>
            reverseNames = nextName :: reverseNames
            tailExpr = nextTail
          case _ =>
            done = true
        }
      }

      (
        NonEmptyList.fromListUnsafe(reverseNames.reverse),
        tailExpr
      )
    }
  }
  case class Literal(lit: Lit) extends CheapExpr[Nothing]
  case class LitInt64(value: Long) extends CheapExpr[Nothing]

  // these result in Int values which are also used as booleans
  // evaluating these CAN have side effects of mutating LocalAnon
  // variables.
  sealed abstract class BoolExpr[+A] derives CanEqual {
    final def &&[A1 >: A](that: BoolExpr[A1]): BoolExpr[A1] =
      (this, that) match {
        case (TrueConst, r) => r
        case (l, TrueConst) => l
        case _              => And(this, that)
      }
  }

  enum CompareRel derives CanEqual {
    case Eq, Ne, Lt, Lte, Gt, Gte
  }

  private[bosatsu] def compareRelHolds(rel: CompareRel, cmp: Int): Boolean =
    rel match {
      case CompareRel.Eq  => cmp == 0
      case CompareRel.Ne  => cmp != 0
      case CompareRel.Lt  => cmp < 0
      case CompareRel.Lte => cmp <= 0
      case CompareRel.Gt  => cmp > 0
      case CompareRel.Gte => cmp >= 0
    }

  private[bosatsu] def compareFloat64Values(
      left: Double,
      rel: CompareRel,
      right: Double
  ): Boolean =
    compareRelHolds(rel, PredefImpl.compareFloat64Total(left, right))

  private[bosatsu] val comparisonTrueVariants: Set[Int] =
    Set(0, 1, 2)

  // Match lowering observes Comparison values only through the LT/EQ/GT
  // constructors, so every total boolean observation must collapse to one
  // relation or a constant.
  private[bosatsu] def comparisonObservation(
      trueVariants: Set[Int]
  ): Either[Boolean, CompareRel] =
    if (trueVariants.isEmpty) Left(false)
    else if (trueVariants == Set(0)) Right(CompareRel.Lt)
    else if (trueVariants == Set(0, 1)) Right(CompareRel.Lte)
    else if (trueVariants == Set(1)) Right(CompareRel.Eq)
    else if (trueVariants == Set(1, 2)) Right(CompareRel.Gte)
    else if (trueVariants == Set(2)) Right(CompareRel.Gt)
    else if (trueVariants == Set(0, 2)) Right(CompareRel.Ne)
    else if (trueVariants == comparisonTrueVariants) Left(true)
    else {
      // total boolean matches over Comparison only have these subsets
      // $COVERAGE-OFF$
      throw new IllegalStateException(
        s"unexpected Comparison observation: $trueVariants"
      )
      // $COVERAGE-ON$
    }

  private[bosatsu] def compareLiteralValues(
      left: Lit,
      rel: CompareRel,
      right: Lit
  ): Option[Boolean] =
    (left, right) match {
      case (Lit.Integer(lhs), Lit.Integer(rhs)) =>
        Some(compareRelHolds(rel, lhs.compareTo(rhs)))
      case (lhs: Lit.Chr, rhs: Lit.Chr) =>
        Some(compareRelHolds(rel, Integer.compare(lhs.toCodePoint, rhs.toCodePoint)))
      case (lhs: Lit.StringMatchResult, rhs: Lit.StringMatchResult) =>
        Some(compareRelHolds(rel, StringUtil.codePointCompare(lhs.asStr, rhs.asStr)))
      case (lhs: Lit.Float64, rhs: Lit.Float64) =>
        Some(compareFloat64Values(lhs.toDouble, rel, rhs.toDouble))
      case _ =>
        None
    }
  object BoolExpr {
    private def boolTag[A](boolExpr: BoolExpr[A]): Int =
      boolExpr match {
        case _: CompareLit[?]     => 0
        case _: CompareInt[?]     => 1
        case _: CompareInt64[?]   => 2
        case _: CompareFloat64[?] => 3
        case _: EqualsNat[?]      => 4
        case _: And[?]            => 5
        case _: CheckVariant[?]   => 6
        case _: CheckVariantSet[?] => 7
        case _: SetMut[?]          => 8
        case TrueConst             => 9
        case _: LetBool[?]         => 10
        case _: LetMutBool[?]      => 11
      }

    private given Order[LocalAnon] = Order.by(_.ident)
    private given Order[LocalAnonMut] = Order.by(_.ident)
    private given Order[Bindable] = Identifier.Bindable.bindableOrder
    private given Order[Either[LocalAnon, Bindable]] =
      Order[Either[LocalAnon, Bindable]]
    private given Order[Lit] = Order.fromOrdering(using Lit.litOrdering)
    private given Order[CompareRel] = Order.by {
      case CompareRel.Eq  => 0
      case CompareRel.Ne  => 1
      case CompareRel.Lt  => 2
      case CompareRel.Lte => 3
      case CompareRel.Gt  => 4
      case CompareRel.Gte => 5
    }
    private given Order[DataRepr.Nat] = Order.by {
      case DataRepr.ZeroNat => 0
      case DataRepr.SuccNat => 1
    }
    private def compareExprRelExpr[A: Order](
        leftL: Expr[A],
        relL: CompareRel,
        rightL: Expr[A],
        leftR: Expr[A],
        relR: CompareRel,
        rightR: Expr[A]
    ): Int = {
      val c1 = Order[Expr[A]].compare(leftL, leftR)
      if (c1 != 0) c1
      else {
        val c2 = Order[CompareRel].compare(relL, relR)
        if (c2 != 0) c2
        else Order[Expr[A]].compare(rightL, rightR)
      }
    }

    given [A: Order]: Order[BoolExpr[A]] with {
      def compare(left: BoolExpr[A], right: BoolExpr[A]): Int =
        (left, right) match {
          case (CompareLit(exprL, relL, litL), CompareLit(exprR, relR, litR)) =>
            val c1 = Order[Expr[A]].compare(exprL, exprR)
            if (c1 != 0) c1
            else {
              val c2 = Order[CompareRel].compare(relL, relR)
              if (c2 != 0) c2
              else Order[Lit].compare(litL, litR)
            }

          case (CompareInt(leftL, relL, rightL), CompareInt(leftR, relR, rightR)) =>
            compareExprRelExpr(leftL, relL, rightL, leftR, relR, rightR)

          case (
                CompareInt64(leftL, relL, rightL),
                CompareInt64(leftR, relR, rightR)
              ) =>
            compareExprRelExpr(leftL, relL, rightL, leftR, relR, rightR)

          case (
                CompareFloat64(leftL, relL, rightL),
                CompareFloat64(leftR, relR, rightR)
              ) =>
            compareExprRelExpr(leftL, relL, rightL, leftR, relR, rightR)

          case (EqualsNat(exprL, natL), EqualsNat(exprR, natR)) =>
            val c1 = Order[Expr[A]].compare(exprL, exprR)
            if (c1 != 0) c1
            else Order[DataRepr.Nat].compare(natL, natR)

          case (And(leftL, rightL), And(leftR, rightR)) =>
            val c1 = compare(leftL, leftR)
            if (c1 != 0) c1
            else compare(rightL, rightR)

          case (
                CheckVariant(exprL, expectL, sizeL, famAritiesL),
                CheckVariant(exprR, expectR, sizeR, famAritiesR)
              ) =>
            val c1 = Order[Expr[A]].compare(exprL, exprR)
            if (c1 != 0) c1
            else {
              val c2 = java.lang.Integer.compare(expectL, expectR)
              if (c2 != 0) c2
              else {
                val c3 = java.lang.Integer.compare(sizeL, sizeR)
                if (c3 != 0) c3
                else Order[List[Int]].compare(famAritiesL, famAritiesR)
              }
            }

          case (
                CheckVariantSet(exprL, expectL, sizeL, famAritiesL),
                CheckVariantSet(exprR, expectR, sizeR, famAritiesR)
              ) =>
            val c1 = Order[Expr[A]].compare(exprL, exprR)
            if (c1 != 0) c1
            else {
              val c2 = Order[NonEmptyList[Int]].compare(expectL, expectR)
              if (c2 != 0) c2
              else {
                val c3 = java.lang.Integer.compare(sizeL, sizeR)
                if (c3 != 0) c3
                else Order[List[Int]].compare(famAritiesL, famAritiesR)
              }
            }

          case (SetMut(targetL, exprL), SetMut(targetR, exprR)) =>
            val c1 = Order[LocalAnonMut].compare(targetL, targetR)
            if (c1 != 0) c1
            else Order[Expr[A]].compare(exprL, exprR)

          case (TrueConst, TrueConst) =>
            0

          case (LetBool(argL, exprL, inL), LetBool(argR, exprR, inR)) =>
            val c1 = Order[Either[LocalAnon, Bindable]].compare(argL, argR)
            if (c1 != 0) c1
            else {
              val c2 = Order[Expr[A]].compare(exprL, exprR)
              if (c2 != 0) c2
              else compare(inL, inR)
            }

          case (LetMutBool(nameL, spanL), LetMutBool(nameR, spanR)) =>
            val c1 = Order[LocalAnonMut].compare(nameL, nameR)
            if (c1 != 0) c1
            else compare(spanL, spanR)

          case _ =>
            java.lang.Integer.compare(boolTag(left), boolTag(right))
        }
    }

    def referencesBindable[A](boolExpr: BoolExpr[A], target: Bindable): Boolean = {
      def checkBool(boolExpr: BoolExpr[A]): Boolean =
        loopBool(boolExpr)

      @annotation.tailrec
      def loopBool(boolExpr: BoolExpr[A]): Boolean =
        boolExpr match {
          case CompareLit(expr, _, _) =>
            Expr.referencesBindable(expr, target)
          case CompareInt(left, _, right) =>
            Expr.referencesBindable(left, target) ||
              Expr.referencesBindable(right, target)
          case CompareInt64(left, _, right) =>
            Expr.referencesBindable(left, target) ||
              Expr.referencesBindable(right, target)
          case CompareFloat64(left, _, right) =>
            Expr.referencesBindable(left, target) ||
              Expr.referencesBindable(right, target)
          case EqualsNat(expr, _) =>
            Expr.referencesBindable(expr, target)
          case And(left, right) =>
            if (checkBool(left)) true
            else loopBool(right)
          case CheckVariant(expr, _, _, _) =>
            Expr.referencesBindable(expr, target)
          case CheckVariantSet(expr, _, _, _) =>
            Expr.referencesBindable(expr, target)
          case SetMut(_, value) =>
            Expr.referencesBindable(value, target)
          case LetBool(arg, value, in) =>
            if (Expr.referencesBindable(value, target)) true
            else
              arg match {
                case Right(name) if name == target => false
                case _                             => loopBool(in)
              }
          case LetMutBool(_, in) =>
            loopBool(in)
          case TrueConst =>
            false
        }

      loopBool(boolExpr)
    }

    def referencesLocalAnon[A](boolExpr: BoolExpr[A], target: Long): Boolean = {
      def checkBool(boolExpr: BoolExpr[A]): Boolean =
        loopBool(boolExpr)

      @annotation.tailrec
      def loopBool(boolExpr: BoolExpr[A]): Boolean =
        boolExpr match {
          case CompareLit(expr, _, _) =>
            Expr.referencesLocalAnon(expr, target)
          case CompareInt(left, _, right) =>
            Expr.referencesLocalAnon(left, target) ||
              Expr.referencesLocalAnon(right, target)
          case CompareInt64(left, _, right) =>
            Expr.referencesLocalAnon(left, target) ||
              Expr.referencesLocalAnon(right, target)
          case CompareFloat64(left, _, right) =>
            Expr.referencesLocalAnon(left, target) ||
              Expr.referencesLocalAnon(right, target)
          case EqualsNat(expr, _) =>
            Expr.referencesLocalAnon(expr, target)
          case And(left, right) =>
            if (checkBool(left)) true
            else loopBool(right)
          case CheckVariant(expr, _, _, _) =>
            Expr.referencesLocalAnon(expr, target)
          case CheckVariantSet(expr, _, _, _) =>
            Expr.referencesLocalAnon(expr, target)
          case SetMut(_, value) =>
            Expr.referencesLocalAnon(value, target)
          case LetBool(arg, value, in) =>
            if (Expr.referencesLocalAnon(value, target)) true
            else
              arg match {
                case Left(LocalAnon(id)) if id == target => false
                case _                                   => loopBool(in)
              }
          case LetMutBool(_, in) =>
            loopBool(in)
          case TrueConst =>
            false
        }

      loopBool(boolExpr)
    }

    def usesBinding[A](
        boolExpr: BoolExpr[A],
        arg: Either[LocalAnon, Bindable]
    ): Boolean =
      arg match {
        case Right(name) =>
          referencesBindable(boolExpr, name)
        case Left(LocalAnon(id)) =>
          referencesLocalAnon(boolExpr, id)
      }
  }
  // returns 1 if it does, else 0
  case class CompareLit[A](expr: CheapExpr[A], rel: CompareRel, lit: Lit)
      extends BoolExpr[A]
  case class CompareInt[A](
      left: CheapExpr[A],
      rel: CompareRel,
      right: CheapExpr[A]
  ) extends BoolExpr[A]
  case class CompareInt64[A](
      left: CheapExpr[A],
      rel: CompareRel,
      right: CheapExpr[A]
  ) extends BoolExpr[A]
  case class CompareFloat64[A](
      left: CheapExpr[A],
      rel: CompareRel,
      right: CheapExpr[A]
  ) extends BoolExpr[A]
  object EqualsLit {
    def apply[A](expr: CheapExpr[A], lit: Lit): BoolExpr[A] =
      CompareLit(expr, CompareRel.Eq, lit)
  }

  object LtEqLit {
    def apply[A](expr: CheapExpr[A], lit: Lit): BoolExpr[A] =
      CompareLit(expr, CompareRel.Lte, lit)
  }
  case class EqualsNat[A](expr: CheapExpr[A], nat: DataRepr.Nat)
      extends BoolExpr[A]
  // 1 if both are > 0
  case class And[A](e1: BoolExpr[A], e2: BoolExpr[A]) extends BoolExpr[A]
  // checks if variant matches, and if so, writes to
  // a given mut
  // Note: this remains distinct from CheckVariantSet(NonEmptyList.one(...)).
  // Several lowering/optimization paths produce singleton checks directly and
  // keeping this node avoids broader cross-pass churn in this PR.
  case class CheckVariant[A](
      expr: CheapExpr[A],
      expect: Int,
      size: Int,
      famArities: List[Int]
  ) extends BoolExpr[A]
  // checks if variant is in the provided sorted distinct set
  case class CheckVariantSet[A](
      expr: CheapExpr[A],
      expect: NonEmptyList[Int],
      size: Int,
      famArities: List[Int]
  ) extends BoolExpr[A]
  // set the mutable variable to the given expr and return true
  case class SetMut[A](target: LocalAnonMut, expr: Expr[A]) extends BoolExpr[A]
  case object TrueConst extends BoolExpr[Nothing]
  case class LetBool[A](
      arg: Either[LocalAnon, Bindable],
      expr: Expr[A],
      in: BoolExpr[A]
  ) extends BoolExpr[A]

  case class LetMutBool[A](name: LocalAnonMut, span: BoolExpr[A])
      extends BoolExpr[A] {
    // often we have several LetMutBool at once, return all them
    def flatten: (NonEmptyList[LocalAnonMut], BoolExpr[A]) = {
      var reverseNames: List[LocalAnonMut] = name :: Nil
      var tailBool: BoolExpr[A] = span
      var done = false

      while (!done) {
        tailBool match {
          case LetMutBool(nextName, nextTail) =>
            reverseNames = nextName :: reverseNames
            tailBool = nextTail
          case _ =>
            done = true
        }
      }

      (
        NonEmptyList.fromListUnsafe(reverseNames.reverse),
        tailBool
      )
    }
  }
  object LetMutBool {
    def apply[A](lst: List[LocalAnonMut], span: BoolExpr[A]): BoolExpr[A] =
      lst.foldRight(span)(LetMutBool(_, _))
  }

  def hasSideEffect(bx: BoolExpr[Any]): Boolean =
    bx match {
      case SetMut(_, _) => true
      case TrueConst | CheckVariant(_, _, _, _) | CheckVariantSet(_, _, _, _) |
          CompareLit(_, _, _) |
          CompareInt(_, _, _) |
          CompareInt64(_, _, _) |
          CompareFloat64(_, _, _) |
          EqualsNat(_, _) =>
        false
      case And(b1, b2)      => hasSideEffect(b1) || hasSideEffect(b2)
      case LetBool(_, x, b) =>
        hasSideEffect(b) || hasSideEffect(x)
      case LetMutBool(_, b) => hasSideEffect(b)
    }

  def hasSideEffect(bx: Expr[Any]): Boolean =
    bx match {
      case _: CheapExpr[?] => false
      case Always(b, x)    => hasSideEffect(b) || hasSideEffect(x)
      case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
        existsApp2(app)(hasSideEffect(_))
      case App(f, as) =>
        hasSideEffect(f) || as.exists(hasSideEffect(_))
      case If(c, t, f) =>
        hasSideEffect(c) || hasSideEffect(t) || hasSideEffect(f)
      case SwitchVariant(on, _, cases, default) =>
        hasSideEffect(on) ||
          cases.exists { case (_, branch) => hasSideEffect(branch) } ||
          default.exists(hasSideEffect)
      case Let(_, x, b) =>
        hasSideEffect(b) || hasSideEffect(x)
      case LetMut(_, in) => hasSideEffect(in)
      case PrevNat(n)    => hasSideEffect(n)
      case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat |
          Lambda(_, _, _, _) =>
        // making a lambda or const is a pure function
        false
      case WhileExpr(_, _, _) =>
        // not all while loops have side effects technically, but we assume yes
        // for now. We could have a list of all the known control mutables here
        // but it seems hard
        true
    }

  case class If[A](cond: BoolExpr[A], thenExpr: Expr[A], elseExpr: Expr[A])
      extends Expr[A] {
    def flatten: (NonEmptyList[(BoolExpr[A], Expr[A])], Expr[A]) = {
      def combine(expr: Expr[A]): (List[(BoolExpr[A], Expr[A])], Expr[A]) =
        expr match {
          case If(c1, t1, e1) =>
            val (ifs, e2) = combine(e1)
            (((c1, t1)) :: ifs, e2)
          case last => (Nil, last)
        }

      val (rest, last) = combine(elseExpr)
      (NonEmptyList((cond, thenExpr), rest), last)
    }
  }
  case class SwitchVariant[A](
      on: CheapExpr[A],
      famArities: List[Int],
      cases: NonEmptyList[(Int, Expr[A])],
      // Variants not listed in `cases` (for example via wildcard/default rows)
      // evaluate this branch.
      default: Option[Expr[A]]
  ) extends Expr[A] {
    private val caseVariants = cases.toList.map(_._1)
    private val familySize = famArities.length

    Require(cases.length >= 2, "SwitchVariant requires at least two cases")
    Require(
      caseVariants.distinct.length == caseVariants.length,
      s"SwitchVariant variants must be distinct, found: $caseVariants"
    )
    Require(
      caseVariants.forall(v => (0 <= v) && (v < familySize)),
      s"SwitchVariant variants must be in [0, $familySize), found: $caseVariants"
    )

    def toIfElse: Expr[A] = {
      val caseMap = cases.toList.toMap
      // A missing case without default is unreachable in well-typed lowered matches.
      // Keep this total by reusing one branch if such a gap remains.
      val fallbackExpr = default.getOrElse(cases.head._2)
      val variantBranches = Vector.tabulate(familySize) { variant =>
        caseMap.getOrElse(variant, fallbackExpr)
      }

      def sameExpr(from: Int, until: Int): Option[Expr[A]] = {
        val first = variantBranches(from)
        var idx = from + 1
        var isSame = true
        while (isSame && (idx < until)) {
          isSame = first.equals(variantBranches(idx))
          idx = idx + 1
        }
        if (isSame) Some(first) else None
      }

      def build(from: Int, until: Int): Expr[A] =
        sameExpr(from, until) match {
          case Some(single) =>
            single
          case None         =>
            val split = from + ((until - from) / 2)
            val left = build(from, split)
            val right = build(split, until)
            if (left.equals(right)) left
            else {
              val leftVariants =
                NonEmptyList.fromListUnsafe((from until split).toList)
              If(
                CheckVariantSet(on, leftVariants, 0, famArities),
                left,
                right
              )
            }
        }

      build(0, familySize)
    }
  }
  case class Always[A](cond: BoolExpr[A], thenExpr: Expr[A]) extends Expr[A]
  object Always {
    object SetChain {
      // a common pattern is Always(SetMut(m, e), r)
      def unapply[A](
          expr: Expr[A]
      ): Option[(NonEmptyList[(LocalAnonMut, Expr[A])], Expr[A])] =
        expr match {
          case Always(SetMut(mut, v), res) =>
            val pair = (mut, v)
            unapply(res) match {
              case None              => Some((NonEmptyList.one(pair), res))
              case Some((muts, res)) => Some((pair :: muts, res))
            }
          case _ => None
        }
    }
  }
  def always[A](cond: BoolExpr[A], thenExpr: Expr[A]): Expr[A] =
    if (hasSideEffect(cond)) Always(cond, thenExpr)
    else thenExpr

  /** These aren't really super cheap, but when we treat them cheap we check
    * that we will only call them one time
    */
  case class GetEnumElement[A](
      arg: CheapExpr[A],
      variant: Int,
      index: Int,
      size: Int,
      // the arity of every variant of the enum, as on CheckVariant: a
      // backend picks the layout of a variant by its whole family, and has
      // to read a field out of the layout it built
      famArities: List[Int]
  ) extends CheapExpr[A]
  case class GetStructElement[A](arg: CheapExpr[A], index: Int, size: Int)
      extends CheapExpr[A] {
    Require(size != 1)
  }

  sealed abstract class ConsExpr extends Expr[Nothing] {
    def arity: Int
  }
  // we need to compile calls to constructors into these
  case class MakeEnum(variant: Int, arity: Int, famArities: List[Int])
      extends ConsExpr

  private val SwitchVariantMinCases: Int = 4
  private val LiteralTreeMinCases: Int = 4
  private val boolFamArities = 0 :: 0 :: Nil
  private val listFamArities = 0 :: 2 :: Nil
  val FalseExpr: Expr[Nothing] = MakeEnum(0, 0, boolFamArities)
  val TrueExpr: Expr[Nothing] = MakeEnum(1, 0, boolFamArities)
  val UnitExpr: Expr[Nothing] = MakeStruct(0)

  def isTrueExpr[A](e: CheapExpr[A]): BoolExpr[A] =
    CheckVariant(e, 1, 0, boolFamArities)

  object ListExpr {
    val Nil: Expr[Nothing] = MakeEnum(0, 0, listFamArities)
    private val consFn = MakeEnum(1, 2, listFamArities)

    def cons[A](h: Expr[A], t: Expr[A]): Expr[A] =
      applyArgs(consFn, NonEmptyList(h, t :: List.empty))

    def listOf[A](items: List[Expr[A]]): Expr[A] =
      items.foldRight(Nil: Expr[A]) { case (h, t) =>
        cons(h, t)
      }

    def notNil[A](e: CheapExpr[A]): BoolExpr[A] =
      CheckVariant(e, 1, 2, listFamArities)

    def head[A](arg: CheapExpr[A]): CheapExpr[A] =
      GetEnumElement(arg, 1, 0, 2, listFamArities)

    def tail[A](arg: CheapExpr[A]): CheapExpr[A] =
      GetEnumElement(arg, 1, 1, 2, listFamArities)
  }
  case class MakeStruct(arity: Int) extends ConsExpr {
    Require(arity != 1)
  }
  case object ZeroNat extends ConsExpr {
    def arity = 0
  }
  // this is the function Nat -> Nat
  case object SuccNat extends ConsExpr {
    def arity = 1
  }

  case class PrevNat[A](of: Expr[A]) extends Expr[A]

  // Passes `arg` to `fn` if it is a cheap expression that `keepCheap`
  // accepts, else binds it to an anonymous local and passes that.
  private inline def maybeMemoWith[F[_]: Monad, A, R](
      arg: Expr[A],
      tmp: F[Long],
      inline keepCheap: CheapExpr[A] => Boolean
  )(
      inline fn: CheapExpr[A] => F[R]
  )(
      inline bind: (LocalAnon, Expr[A], R) => R
  ): F[R] =
    arg match {
      case c: CheapExpr[A] if keepCheap(c) => fn(c)
      case _               =>
        for {
          nm <- tmp
          bound = LocalAnon(nm)
          res <- fn(bound)
        } yield bind(bound, arg, res)
    }

  private inline def maybeMemo[F[_]: Monad, A](
      arg: Expr[A],
      tmp: F[Long],
      inline keepCheap: CheapExpr[A] => Boolean
  )(inline fn: CheapExpr[A] => F[Expr[A]]): F[Expr[A]] =
    maybeMemoWith(arg, tmp, keepCheap)(fn) { (bound, inExpr, inBody) =>
      Let(bound, inExpr, inBody)
    }

  object StringMatcher {
    private val emptyStringLit: Lit = Lit.Str("")
    private val partitionStringName = PredefName.value("partition_String")
    private val rpartitionStringName = PredefName.value("rpartition_String")
    private val unconsStringName = PredefName.value("uncons_String")
    private val tailOrEmptyStringName =
      PredefName.value("tail_or_empty_String")
    private val someCons = PredefNames.Some
    private val tuple2Cons = PredefName.constructor("Tuple2")

    final private case class Ctx[F[_], A](
        from: A,
        mustMatch: Boolean,
        optionSomeData: (Int, Int, List[Int]),
        tuple2Arity: Int,
        newMut: F[LocalAnonMut],
        newConst: F[LocalAnon]
    ) {
      def optionIsSome(opt: CheapExpr[A]): BoolExpr[A] = {
        val (variant, size, famArities) = optionSomeData
        CheckVariant(opt, variant, size, famArities)
      }

      def optionGetSome(opt: CheapExpr[A]): CheapExpr[A] = {
        val (variant, size, famArities) = optionSomeData
        GetEnumElement(opt, variant, 0, size, famArities)
      }

      def getFromTuple2(tuple: CheapExpr[A], idx: Int): CheapExpr[A] =
        GetStructElement(tuple, idx, tuple2Arity)
    }

    // Read Some's enum tag from DataRepr so string matching keeps working even if
    // predef refactors reorder Option variants (unlikely, but cheap to robustly handle).
    private def optionSomeData(
        variantOf: (PackageName, Constructor) => Option[DataRepr]
    ): (Int, Int, List[Int]) =
      variantOf(PackageName.PredefName, someCons) match {
        case Some(DataRepr.Enum(variant, size, famArities)) if size == 1 =>
          (variant, size, famArities)
        // $COVERAGE-OFF$
        case Some(other) =>
          throw new IllegalStateException(
            s"expected Option.Some to be Enum(_, 1, _), found: $other"
          )
        case None =>
          throw new IllegalStateException(
            "could not find Bosatsu/Predef.Some in global data types"
          )
        // $COVERAGE-ON$
      }

    // Defensive guard: Tuple2 should always be Struct(2). If this ever changes,
    // fail loudly because it would be a very surprising predef shape change.
    private def tuple2Arity(
        variantOf: (PackageName, Constructor) => Option[DataRepr]
    ): Int =
      variantOf(PackageName.PredefName, tuple2Cons) match {
        case Some(DataRepr.Struct(arity)) if arity == 2 => arity
        // $COVERAGE-OFF$
        case Some(other) =>
          throw new IllegalStateException(
            s"expected Tuple2 to be Struct(2), found: $other"
          )
        case None =>
          throw new IllegalStateException(
            "could not find Bosatsu/Predef.Tuple2 in global data types"
          )
        // $COVERAGE-ON$
      }

    private def predefFn[A](from: A, name: Identifier.Name): Expr[A] =
      Global(from, PackageName.PredefName, name)

    private def call1[A](
        from: A,
        name: Identifier.Name,
        arg: Expr[A]
    ): Expr[A] =
      applyArgs(predefFn(from, name), NonEmptyList.one(arg))

    private def call2[A](
        from: A,
        name: Identifier.Name,
        arg0: Expr[A],
        arg1: Expr[A]
    ): Expr[A] =
      applyArgs(predefFn(from, name), NonEmptyList(arg0, arg1 :: Nil))

    private inline def withCheap[F[_]: Monad, A](
        inline expr: Expr[A],
        newConst: F[LocalAnon]
    )(
        inline fn: CheapExpr[A] => F[BoolExpr[A]]
    ): F[BoolExpr[A]] =
      expr match {
        case cheap: CheapExpr[A] =>
          fn(cheap)
        case _ =>
          newConst.flatMap { tmp =>
            fn(tmp).map(LetBool(Left(tmp), expr, _))
          }
      }

    private inline def withCheapExpr[F[_]: Monad, A](
        inline expr: Expr[A],
        newConst: F[LocalAnon]
    )(
        inline fn: CheapExpr[A] => F[Expr[A]]
    ): F[Expr[A]] =
      expr match {
        case cheap: CheapExpr[A] =>
          fn(cheap)
        case _ =>
          for {
            tmp <- newConst
            body <- fn(tmp)
          } yield Let(Left(tmp), expr, body)
      }

    private def withSomeTuple2[F[_]: Monad, A](
        optionExpr: Expr[A],
        ctx: Ctx[F, A]
    )(
        fn: (CheapExpr[A], CheapExpr[A]) => F[BoolExpr[A]]
    ): F[BoolExpr[A]] =
      withCheap(optionExpr, ctx.newConst) { opt =>
        val hasSome = ctx.optionIsSome(opt)
        ctx.newConst.flatMap { tuple =>
          val left = ctx.getFromTuple2(tuple, 0)
          val right = ctx.getFromTuple2(tuple, 1)
          fn(left, right).map { onSome =>
            hasSome && LetBool(Left(tuple), ctx.optionGetSome(opt), onSome)
          }
        }
      }

    private def withSomeTuple2Expr[F[_]: Monad, A](
        optionExpr: Expr[A],
        ctx: Ctx[F, A]
    )(onNone: => F[Expr[A]])(
        onSome: (CheapExpr[A], CheapExpr[A]) => F[Expr[A]]
    ): F[Expr[A]] =
      withCheapExpr(optionExpr, ctx.newConst) { opt =>
        for {
          tuple <- ctx.newConst
          left = ctx.getFromTuple2(tuple, 0)
          right = ctx.getFromTuple2(tuple, 1)
          someExpr <- onSome(left, right)
          noneExpr <- onNone
        } yield {
          val someBody = Let(Left(tuple), ctx.optionGetSome(opt), someExpr)
          If(ctx.optionIsSome(opt), someBody, noneExpr)
        }
      }

    // Whether `arg` starts with `prefix`: prefix <= arg < upper, as
    // StringUtil.prefixUpperBound explains. Each comparison stops where the
    // strings first differ, so this costs O(prefix.length) however long `arg`
    // is. partition_String instead searches all of `arg` when `prefix` is not
    // at its start, which makes a loop that strips one character at a time
    // quadratic.
    private def startsWithLit[A](
        arg: CheapExpr[A],
        prefix: String
    ): BoolExpr[A] = {
      val atLeast = CompareLit(arg, CompareRel.Gte, Lit.Str(prefix))
      StringUtil.prefixUpperBound(prefix) match {
        case Some(upper) =>
          atLeast && CompareLit(arg, CompareRel.Lt, Lit.Str(upper))
        case None        =>
          atLeast
      }
    }

    // When `arg` starts with `prefix`, the rest of `arg` after it. Once
    // startsWithLit passes, partition_String finds the first occurrence of
    // `prefix` at offset 0, after comparing only its bytes, so it returns
    // Some(("", rest)): we read rest without checking the variant or that the
    // left side is empty.
    private def withPrefixRest[F[_]: Monad, A](
        arg: CheapExpr[A],
        prefix: String,
        ctx: Ctx[F, A]
    )(
        onRest: CheapExpr[A] => F[BoolExpr[A]]
    ): F[BoolExpr[A]] =
      for {
        part <- ctx.newConst
        tuple <- ctx.newConst
        restCheck <- onRest(ctx.getFromTuple2(tuple, 1))
      } yield startsWithLit(arg, prefix) &&
        LetBool(
          Left(part),
          call2(ctx.from, partitionStringName, arg, Literal(Lit.Str(prefix))),
          LetBool(Left(tuple), ctx.optionGetSome(part), restCheck)
        )

    // withPrefixRest for an expression, which is `onMiss` when `arg` does not
    // start with `prefix`
    private def withPrefixRestExpr[F[_]: Monad, A](
        arg: CheapExpr[A],
        prefix: String,
        ctx: Ctx[F, A]
    )(onMiss: => F[Expr[A]])(
        onRest: CheapExpr[A] => F[Expr[A]]
    ): F[Expr[A]] =
      for {
        part <- ctx.newConst
        tuple <- ctx.newConst
        restExpr <- onRest(ctx.getFromTuple2(tuple, 1))
        missExpr <- onMiss
      } yield If(
        startsWithLit(arg, prefix),
        Let(
          Left(part),
          call2(ctx.from, partitionStringName, arg, Literal(Lit.Str(prefix))),
          Let(Left(tuple), ctx.optionGetSome(part), restExpr)
        ),
        missExpr
      )

    private type ExactStrPart = StrPart.CharPart | StrPart.LitStr

    final private case class StringSearchSegment(
        glob: StrPart.Glob,
        parts: NonEmptyList[ExactStrPart]
    )

    final private case class StringSearchPlan(
        segments: NonEmptyList[StringSearchSegment],
        trailingGlob: Option[StrPart.Glob]
    )

    private def bindAt(
        bindTargets: IndexedSeq[LocalAnonMut],
        idx: Int
    ): LocalAnonMut =
      if ((0 <= idx) && (idx < bindTargets.length)) bindTargets(idx)
      else {
        // $COVERAGE-OFF$
        throw new IllegalStateException(
          s"string match bind index out of bounds: idx=$idx, binds=${bindTargets.length}"
        )
        // $COVERAGE-ON$
      }

    private def setAll[A](
        ls: List[(LocalAnonMut, Expr[A])],
        ret: Expr[A]
    ): Expr[A] =
      ls.foldRight(ret) { case ((l, e), r) =>
        Always(SetMut(l, e), r)
      }

    private def exactBindCount(parts: NonEmptyList[ExactStrPart]): Int =
      parts.toList.count {
        case StrPart.IndexChar => true
        case _                 => false
      }

    private def buildStringSearchPlan(
        parts: List[StrPart]
    ): Option[StringSearchPlan] =
        parts match {
        case (glob: StrPart.Glob) :: tail =>
          var currentGlob: StrPart.Glob = glob
          var currentItemsRev: List[ExactStrPart] = Nil
          var segmentsRev: List[StringSearchSegment] = Nil

          tail.foreach {
            case nextGlob: StrPart.Glob =>
              val currentItems =
                NonEmptyList.fromList(currentItemsRev.reverse).getOrElse {
                  throw new IllegalStateException(
                    s"expected exact string items before trailing glob in string search pattern: $parts"
                  )
                }
              segmentsRev = StringSearchSegment(currentGlob, currentItems) :: segmentsRev
              currentGlob = nextGlob
              currentItemsRev = Nil
            case part: StrPart.CharPart =>
              currentItemsRev = part :: currentItemsRev
            case part: StrPart.LitStr =>
              currentItemsRev = part :: currentItemsRev
          }

          val trailingGlob =
            NonEmptyList.fromList(currentItemsRev.reverse) match {
              case Some(lastItems) =>
                segmentsRev = StringSearchSegment(currentGlob, lastItems) :: segmentsRev
                None
              case None            =>
                Some(currentGlob)
            }

          NonEmptyList
            .fromList(segmentsRev.reverse)
            .map(StringSearchPlan(_, trailingGlob))
            .filter(_.segments.tail.nonEmpty)
        case _ =>
          None
      }

    private def ifExactStringParts[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        parts: List[ExactStrPart],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    )(onMiss: => F[Expr[A]])(
        onMatch: CheapExpr[A] => F[Expr[A]]
    ): F[Expr[A]] =
      Defer[F].defer(parts match {
        case Nil =>
          onMatch(arg)
        case StrPart.LitStr(expect) :: tail =>
          withPrefixRestExpr(arg, expect, ctx)(onMiss) { right =>
            ifExactStringParts(right, tail, bindTargets, nextBind, ctx)(onMiss)(
              onMatch
            )
          }
        case (charPart: StrPart.CharPart) :: tail =>
          withSomeTuple2Expr(call1(ctx.from, unconsStringName, arg), ctx)(onMiss)(
            (head, rest) => {
              val nextBind1 =
                if (charPart.capture) nextBind + 1 else nextBind
              ifExactStringParts(rest, tail, bindTargets, nextBind1, ctx)(onMiss)(
                onMatch
              ).map { matchedExpr =>
                if (charPart.capture) Always(SetMut(bindAt(bindTargets, nextBind), head), matchedExpr)
                else matchedExpr
              }
            }
          )
      })

    // `s` without its prefix `prefix`, such as the part of a search position
    // that a search skipped to reach a candidate: partition_String finds
    // `prefix` at offset 0 and returns the rest as its right side. It never
    // finds "", so an empty `prefix` leaves `s`. The result is a slice of
    // `s`, and the C runtime finds a `prefix` that shares bytes with `s`
    // without comparing them, so this costs O(1) there.
    private def dropPrefixExpr[F[_]: Monad, A](
        s: CheapExpr[A],
        prefix: CheapExpr[A],
        ctx: Ctx[F, A]
    ): F[Expr[A]] =
      ctx.newConst.map { part =>
        If(
          CompareLit(prefix, CompareRel.Eq, emptyStringLit),
          s,
          Let(
            Left(part),
            call2(ctx.from, partitionStringName, s, prefix),
            ctx.getFromTuple2(ctx.optionGetSome(part), 1)
          )
        )
      }

    // `s` without its suffix `suffix`, such as what a glob that starts at `s`
    // captures before a search position `suffix`: rpartition_String finds the
    // last occurrence of `suffix`, which is at the end, and returns the rest
    // as its left side. As in dropPrefixExpr, an empty `suffix` leaves `s`,
    // and this costs O(1) in the C runtime when `suffix` shares bytes with
    // `s`.
    private def dropSuffixExpr[F[_]: Monad, A](
        s: CheapExpr[A],
        suffix: CheapExpr[A],
        ctx: Ctx[F, A]
    ): F[Expr[A]] =
      ctx.newConst.map { part =>
        If(
          CompareLit(suffix, CompareRel.Eq, emptyStringLit),
          s,
          Let(
            Left(part),
            call2(ctx.from, rpartitionStringName, s, suffix),
            ctx.getFromTuple2(ctx.optionGetSome(part), 0)
          )
        )
      }

    // The suffix of `current` that starts at a candidate, given the part
    // `skipped` that a search for a literal skipped to reach it.
    private def withCandidate[F[_]: Monad, A](
        current: CheapExpr[A],
        skipped: CheapExpr[A],
        ctx: Ctx[F, A]
    )(fn: CheapExpr[A] => F[Expr[A]]): F[Expr[A]] =
      for {
        candidate <- ctx.newConst
        candidateExpr <- dropPrefixExpr(current, skipped, ctx)
        body <- fn(candidate)
      } yield Let(Left(candidate), candidateExpr, body)

    // What a capturing glob that starts at `arg` binds for a candidate that
    // starts `skipped` into `current`, a suffix of `arg` (at `current` itself
    // when `skipped` is None): `arg` up to the candidate. Searches compute
    // this from slices when a capture is read, so they never copy what they
    // skip.
    private def captureBefore[F[_]: Monad, A](
        capture: Boolean,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        arg: CheapExpr[A],
        current: CheapExpr[A],
        skipped: Option[CheapExpr[A]],
        ctx: Ctx[F, A]
    ): F[List[(LocalAnonMut, Expr[A])]] =
      if (!capture) Monad[F].pure(Nil)
      else {
        val prefix =
          skipped match {
            case None     => dropSuffixExpr(arg, current, ctx)
            case Some(sk) =>
              withCandidate(current, sk, ctx)(dropSuffixExpr(arg, _, ctx))
          }
        prefix.map(p => (bindAt(bindTargets, nextBind), p) :: Nil)
      }

    // Where a search for `expect` goes after a candidate that the rest of the
    // pattern misses: just past the candidate's first code point, since the
    // next candidate can overlap this one. That is `right`, the rest after
    // the candidate, when `expect` is one code point.
    private def advancePastCandidate[F[_]: Monad, A](
        current: CheapExpr[A],
        expect: String,
        skipped: CheapExpr[A],
        right: CheapExpr[A],
        ctx: Ctx[F, A]
    ): F[Expr[A]] =
      if (expect.offsetByCodePoints(0, 1) == expect.length) Monad[F].pure(right)
      else
        withCandidate(current, skipped, ctx) { candidate =>
          Monad[F].pure(call1(ctx.from, tailOrEmptyStringName, candidate))
        }

    private def advanceCurrentByOneChar[A](
        from: A,
        current: LocalAnonMut
    ): Expr[A] =
      setAll(
        (current, call1(from, tailOrEmptyStringName, current)) :: Nil,
        UnitExpr
      )

    final private case class StringSearchLoopState(
        runMut: LocalAnonMut,
        resMut: LocalAnonMut
    )

    private def matchedStringSearchExpr[A](
        state: StringSearchLoopState,
        updates: List[(LocalAnonMut, Expr[A])]
    ): Expr[A] =
      setAll(
        (state.runMut, FalseExpr) ::
          (state.resMut, TrueExpr) ::
          updates,
        UnitExpr
      )

    private def stopStringSearchExpr[A](
        state: StringSearchLoopState
    ): Expr[A] =
      setAll((state.runMut, FalseExpr) :: Nil, UnitExpr)

    private def bindGlob[A](
        glob: StrPart.Glob,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        value: Expr[A]
    ): List[(LocalAnonMut, Expr[A])] =
      if (glob.capture) (bindAt(bindTargets, nextBind), value) :: Nil
      else Nil

    private def compilePureStringSearchPlan[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        plan: StringSearchPlan,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] =
      compileStringSearchPlan(
        arg,
        plan,
        bindTargets,
        nextBind,
        ctx
      )

    private def compileLeadingStringSearchSegmentWithChars[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        segment: StringSearchSegment,
        restPlan: StringSearchPlan,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] = {
      val segmentBindStart =
        if (segment.glob.capture) nextBind + 1 else nextBind
      val afterSegmentBinds = segmentBindStart + exactBindCount(segment.parts)

      for {
        runMut <- ctx.newMut
        resMut <- ctx.newMut
        currentMut <- ctx.newMut
        loopRes <- ctx.newConst
        state = StringSearchLoopState(runMut, resMut)
        prefixUpdates <- captureBefore(
          segment.glob.capture,
          bindTargets,
          nextBind,
          arg,
          currentMut,
          None,
          ctx
        )
        effect <- ifExactStringParts(
          currentMut,
          segment.parts.toList,
          bindTargets,
          segmentBindStart,
          ctx
        )(Monad[F].pure(advanceCurrentByOneChar(ctx.from, currentMut)))(
          right =>
            compilePureStringSearchPlan(
              right,
              restPlan,
              bindTargets,
              afterSegmentBinds,
              ctx
            ).map { pureCheck =>
              val matched = matchedStringSearchExpr(state, prefixUpdates)
              // every later segment starts with a glob, so a remainder the
              // rest misses has no suffix the rest matches
              If(pureCheck, matched, stopStringSearchExpr(state))
            }
        )
      } yield {
        val loopEffect =
          If(
            CompareLit(currentMut, CompareRel.Eq, emptyStringLit),
            stopStringSearchExpr(state),
            effect
          )
        val initSets =
          (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
        val searchLoop =
          setAll(initSets, WhileExpr(isTrueExpr(runMut), loopEffect, resMut))

        LetMutBool(
          runMut :: resMut :: currentMut :: Nil,
          LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
        )
      }
    }

    private def compileLeadingStringSearchSegmentWithLiteral[
        F[_]: Monad: Defer,
        A
    ](
        arg: CheapExpr[A],
        segment: StringSearchSegment,
        restPlan: StringSearchPlan,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] = {
      val expect =
        segment.parts.head match {
          case StrPart.LitStr(s) => s
          case _                 =>
            throw new IllegalStateException(
              s"expected literal-led string segment: ${segment.parts}"
            )
        }
      val exactTail = segment.parts.tail
      val segmentBindStart =
        if (segment.glob.capture) nextBind + 1 else nextBind
      val afterSegmentBinds = segmentBindStart + exactBindCount(segment.parts)

      for {
        runMut <- ctx.newMut
        resMut <- ctx.newMut
        currentMut <- ctx.newMut
        loopRes <- ctx.newConst
        state = StringSearchLoopState(runMut, resMut)
        effect <- withSomeTuple2Expr(
          call2(ctx.from, partitionStringName, currentMut, Literal(Lit.Str(expect))),
          ctx
        )(Monad[F].pure(stopStringSearchExpr(state)))(
          (left, right) =>
            for {
              advance <- advancePastCandidate(currentMut, expect, left, right, ctx)
              onCandidateMiss = setAll((currentMut, advance) :: Nil, UnitExpr)
              prefixUpdates <- captureBefore(
                segment.glob.capture,
                bindTargets,
                nextBind,
                arg,
                currentMut,
                Some(left),
                ctx
              )
              matchedExpr <- ifExactStringParts(right, exactTail, bindTargets, segmentBindStart, ctx)(Monad[F].pure(onCandidateMiss))(
                remainder =>
                  compilePureStringSearchPlan(
                    remainder,
                    restPlan,
                    bindTargets,
                    afterSegmentBinds,
                    ctx
                  ).map { pureCheck =>
                    val matched =
                      matchedStringSearchExpr(state, prefixUpdates)
                    If(pureCheck, matched, stopStringSearchExpr(state))
                  }
              )
            } yield matchedExpr
        )
      } yield {
        val initSets =
          (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
        val searchLoop =
          setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

        LetMutBool(
          runMut :: resMut :: currentMut :: Nil,
          LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
        )
      }
    }

    private def compileLeadingStringSearchSegment[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        segment: StringSearchSegment,
        restPlan: StringSearchPlan,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] =
      segment.parts.head match {
        case _: StrPart.CharPart =>
          compileLeadingStringSearchSegmentWithChars(
            arg,
            segment,
            restPlan,
            bindTargets,
            nextBind,
            ctx
          )
        case StrPart.LitStr(_)   =>
          compileLeadingStringSearchSegmentWithLiteral(
            arg,
            segment,
            restPlan,
            bindTargets,
            nextBind,
            ctx
          )
      }

    private def compileFinalStringSearchSegmentWithChars[
        F[_]: Monad: Defer,
        A
    ](
        arg: CheapExpr[A],
        segment: StringSearchSegment,
        trailingGlob: Option[StrPart.Glob],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] = {
      val segmentBindStart =
        if (segment.glob.capture) nextBind + 1 else nextBind
      val afterSegmentBinds = segmentBindStart + exactBindCount(segment.parts)

      for {
        runMut <- ctx.newMut
        resMut <- ctx.newMut
        currentMut <- ctx.newMut
        loopRes <- ctx.newConst
        state = StringSearchLoopState(runMut, resMut)
        advance = advanceCurrentByOneChar(ctx.from, currentMut)
        prefixUpdates <- captureBefore(
          segment.glob.capture,
          bindTargets,
          nextBind,
          arg,
          currentMut,
          None,
          ctx
        )
        effect <- ifExactStringParts(
          currentMut,
          segment.parts.toList,
          bindTargets,
          segmentBindStart,
          ctx
        )(Monad[F].pure(advance))(
          remainder =>
            Monad[F].pure {
              val matchUpdates =
                prefixUpdates ::: trailingGlob.toList.flatMap { glob =>
                  bindGlob(glob, bindTargets, afterSegmentBinds, remainder)
                }
              val matched = matchedStringSearchExpr(state, matchUpdates)
              trailingGlob match {
                case Some(_) =>
                  matched
                case None    =>
                  If(
                    CompareLit(remainder, CompareRel.Eq, emptyStringLit),
                    matched,
                    advance
                  )
              }
            }
        )
      } yield {
        val loopEffect =
          If(
            CompareLit(currentMut, CompareRel.Eq, emptyStringLit),
            stopStringSearchExpr(state),
            effect
          )
        val initSets =
          (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
        val searchLoop =
          setAll(initSets, WhileExpr(isTrueExpr(runMut), loopEffect, resMut))

        LetMutBool(
          runMut :: resMut :: currentMut :: Nil,
          LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
        )
      }
    }

    private def compileFinalStringSearchSegmentWithLiteral[
        F[_]: Monad: Defer,
        A
    ](
        arg: CheapExpr[A],
        segment: StringSearchSegment,
        trailingGlob: Option[StrPart.Glob],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] = {
      val expect =
        segment.parts.head match {
          case StrPart.LitStr(s) => s
          case _                 =>
            throw new IllegalStateException(
              s"expected literal-led string segment: ${segment.parts}"
            )
        }
      val exactTail = segment.parts.tail
      val segmentBindStart =
        if (segment.glob.capture) nextBind + 1 else nextBind
      val afterSegmentBinds = segmentBindStart + exactBindCount(segment.parts)

      for {
        runMut <- ctx.newMut
        resMut <- ctx.newMut
        currentMut <- ctx.newMut
        loopRes <- ctx.newConst
        state = StringSearchLoopState(runMut, resMut)
        effect <- withSomeTuple2Expr(
          call2(ctx.from, partitionStringName, currentMut, Literal(Lit.Str(expect))),
          ctx
        )(Monad[F].pure(stopStringSearchExpr(state)))(
          (left, right) =>
            for {
              advance <- advancePastCandidate(currentMut, expect, left, right, ctx)
              onCandidateMiss = setAll((currentMut, advance) :: Nil, UnitExpr)
              prefixUpdates <- captureBefore(
                segment.glob.capture,
                bindTargets,
                nextBind,
                arg,
                currentMut,
                Some(left),
                ctx
              )
              matchedExpr <- ifExactStringParts(right, exactTail, bindTargets, segmentBindStart, ctx)(Monad[F].pure(onCandidateMiss))(
                remainder =>
                  Monad[F].pure {
                    val trailingUpdates =
                      trailingGlob.toList.flatMap { glob =>
                        bindGlob(glob, bindTargets, afterSegmentBinds, remainder)
                      }
                    val matched =
                      matchedStringSearchExpr(state, prefixUpdates ::: trailingUpdates)

                    trailingGlob match {
                      case Some(_) =>
                        matched
                      case None    =>
                        If(
                          CompareLit(remainder, CompareRel.Eq, emptyStringLit),
                          matched,
                          onCandidateMiss
                        )
                    }
                  }
              )
            } yield matchedExpr
        )
      } yield {
        val initSets =
          (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
        val searchLoop =
          setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

        LetMutBool(
          runMut :: resMut :: currentMut :: Nil,
          LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
        )
      }
    }

    private def compileFinalStringSearchSegment[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        segment: StringSearchSegment,
        trailingGlob: Option[StrPart.Glob],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] =
      segment.parts.head match {
        case _: StrPart.CharPart =>
          compileFinalStringSearchSegmentWithChars(
            arg,
            segment,
            trailingGlob,
            bindTargets,
            nextBind,
            ctx
          )
        case StrPart.LitStr(_)   =>
          compileFinalStringSearchSegmentWithLiteral(
            arg,
            segment,
            trailingGlob,
            bindTargets,
            nextBind,
            ctx
          )
      }

    private def compileStringSearchPlan[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        plan: StringSearchPlan,
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] =
      Defer[F].defer(plan.segments match {
        case NonEmptyList(segment, Nil) =>
          compileFinalStringSearchSegment(
            arg,
            segment,
            plan.trailingGlob,
            bindTargets,
            nextBind,
            ctx
          )
        case NonEmptyList(segment, next :: tail) =>
          compileLeadingStringSearchSegment(
            arg,
            segment,
            StringSearchPlan(NonEmptyList(next, tail), plan.trailingGlob),
            bindTargets,
            nextBind,
            ctx
          )
      })

    private def searchStringWithCharRest[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        rest: List[StrPart],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        capture: Boolean,
        onMatch: Option[F[BoolExpr[A]]],
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] = {
      val restBind = if (capture) nextBind + 1 else nextBind

      for {
        runMut <- ctx.newMut
        resMut <- ctx.newMut
        currentMut <- ctx.newMut
        loopRes <- ctx.newConst
        restCheck <- matchStringParts(
          currentMut,
          rest,
          bindTargets,
          restBind,
          ctx,
          onMatch
        )
        prefixUpdates <- captureBefore(
          capture,
          bindTargets,
          nextBind,
          arg,
          currentMut,
          None,
          ctx
        )
      } yield {
        // A continuation can read this glob's capture, so set it before
        // checking the rest; without one, set it only on the match.
        val (check, hitUpdates) =
          if (onMatch.isEmpty) (restCheck, prefixUpdates)
          else
            (
              prefixUpdates.foldRight(restCheck) { case ((m, e), c) =>
                SetMut(m, e) && c
              },
              Nil
            )
        val onEmpty = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
        val onHit =
          setAll(
            (runMut, FalseExpr) :: (resMut, TrueExpr) :: hitUpdates,
            UnitExpr
          )

        val effect =
          If(
            CompareLit(currentMut, CompareRel.Eq, emptyStringLit),
            onEmpty,
            If(check, onHit, advanceCurrentByOneChar(ctx.from, currentMut))
          )
        val initSets =
          (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
        val searchLoop =
          setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

        LetMutBool(
          runMut :: resMut :: currentMut :: Nil,
          LetBool(Left(loopRes), searchLoop, isTrueExpr(resMut))
        )
      }
    }

    private def searchStringWithLiteralRest[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        expect: String,
        tail2: List[StrPart],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        capture: Boolean,
        onMatch: Option[F[BoolExpr[A]]],
        ctx: Ctx[F, A]
    ): F[BoolExpr[A]] = {
      if (!capture && (tail2 == (StrPart.WildStr :: Nil))) {
        // no part here binds, so where `expect` is found can't change
        // what the continuation sees
        withCheap(
          call2(ctx.from, partitionStringName, arg, Literal(Lit.Str(expect))),
          ctx.newConst
        ) { part =>
          onMatch.getOrElse(Monad[F].pure(TrueConst)).map(ctx.optionIsSome(part) && _)
        }
      } else {
      val restBind = if (capture) nextBind + 1 else nextBind

      for {
        runMut <- ctx.newMut
        resMut <- ctx.newMut
        currentMut <- ctx.newMut
        loopRes <- ctx.newConst
        partTmp <- ctx.newConst
        tupleTmp <- ctx.newConst
        left = ctx.getFromTuple2(tupleTmp, 0)
        right = ctx.getFromTuple2(tupleTmp, 1)
        restCheck <- matchStringParts(
          right,
          tail2,
          bindTargets,
          restBind,
          ctx,
          onMatch
        )
        prefixUpdates <- captureBefore(
          capture,
          bindTargets,
          nextBind,
          arg,
          currentMut,
          Some(left),
          ctx
        )
        currentAdvance <- advancePastCandidate(currentMut, expect, left, right, ctx)
      } yield {
        // as in searchStringWithCharRest: a continuation can read this
        // glob's capture
        val (check, hitUpdates) =
          if (onMatch.isEmpty) (restCheck, prefixUpdates)
          else
            (
              prefixUpdates.foldRight(restCheck) { case ((m, e), c) =>
                SetMut(m, e) && c
              },
              Nil
            )
        val onNoCandidate = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
        val onCandidateMiss = setAll((currentMut, currentAdvance) :: Nil, UnitExpr)
        val onCandidateHit =
          setAll(
            (runMut, FalseExpr) :: (resMut, TrueExpr) :: hitUpdates,
            UnitExpr
          )
        val onSome = {
          val body = If(check, onCandidateHit, onCandidateMiss)
          Let(Left(tupleTmp), ctx.optionGetSome(partTmp), body)
        }
        val partCall =
          call2(ctx.from, partitionStringName, currentMut, Literal(Lit.Str(expect)))
        val stepExpr =
          Let(
            Left(partTmp),
            partCall,
            If(ctx.optionIsSome(partTmp), onSome, onNoCandidate)
          )
        val onEmpty = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
        val effect =
          If(
            CompareLit(currentMut, CompareRel.Eq, emptyStringLit),
            onEmpty,
            stepExpr
          )
        val initSets =
          (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
        val searchLoop =
          setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

        LetMutBool(
          runMut :: resMut :: currentMut :: Nil,
          LetBool(Left(loopRes), searchLoop, isTrueExpr(resMut))
        )
      }
      }
    }

    // Whether `arg` matches `parts`. Every search loop here moves on to its
    // next candidate when the rest of the pattern misses, so with `onMatch`
    // this is true for the first decomposition, left-biased, whose captures
    // make `onMatch` true, and those are the captures it leaves set.
    // `onMatch` runs at the end of the pattern, with every capture set.
    private def matchStringParts[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        parts: List[StrPart],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        ctx: Ctx[F, A],
        onMatch: Option[F[BoolExpr[A]]]
    ): F[BoolExpr[A]] =
      Defer[F].defer(parts match {
        case Nil =>
          val atEnd = CompareLit(arg, CompareRel.Eq, emptyStringLit)
          onMatch match {
            case None    => Monad[F].pure(atEnd)
            case Some(k) => k.map(atEnd && _)
          }
        case StrPart.LitStr(expect) :: tail =>
          withPrefixRest(arg, expect, ctx) { right =>
            matchStringParts(right, tail, bindTargets, nextBind, ctx, onMatch)
          }
        case (charPart: StrPart.CharPart) :: tail =>
          val nextBindIdx =
            if (charPart.capture) nextBind + 1 else nextBind
          if (!charPart.capture && ctx.mustMatch) {
            withCheap(
              call1(ctx.from, tailOrEmptyStringName, arg),
              ctx.newConst
            ) { rest =>
              matchStringParts(rest, tail, bindTargets, nextBindIdx, ctx, onMatch)
            }
          } else {
            withSomeTuple2(call1(ctx.from, unconsStringName, arg), ctx) {
              (head, rest) =>
                matchStringParts(rest, tail, bindTargets, nextBindIdx, ctx, onMatch).map {
                  next =>
                    if (charPart.capture)
                      SetMut(bindAt(bindTargets, nextBind), head) && next
                    else next
                }
            }
          }
        case (glob: StrPart.Glob) :: tail =>
          tail match {
            case Nil =>
              val bindRest: BoolExpr[A] =
                if (glob.capture) SetMut(bindAt(bindTargets, nextBind), arg)
                else TrueConst
              onMatch match {
                case None    => Monad[F].pure(bindRest)
                case Some(k) => k.map(bindRest && _)
              }
            case (_: StrPart.CharPart) :: _ =>
              searchStringWithCharRest(
                arg,
                tail,
                bindTargets,
                nextBind,
                glob.capture,
                onMatch,
                ctx
              )
            case StrPart.LitStr(expect) :: tail2 =>
              searchStringWithLiteralRest(
                arg,
                expect,
                tail2,
                bindTargets,
                nextBind,
                glob.capture,
                onMatch,
                ctx
              )
            case (_: StrPart.Glob) :: _ =>
              // $COVERAGE-OFF$
              throw new IllegalStateException(
                s"invariant violation, adjacent string globs: $parts"
              )
            // $COVERAGE-ON$
          }
      })

    def apply[F[_]: Monad: Defer, A](
        arg: CheapExpr[A],
        parts: List[StrPart],
        bindTargets: IndexedSeq[LocalAnonMut],
        nextBind: Int,
        mustMatch: Boolean,
        onMatch: Option[F[BoolExpr[A]]],
        makeAnon: F[Long],
        from: A,
        variantOf: (PackageName, Constructor) => Option[DataRepr]
    ): F[BoolExpr[A]] = {
      val compactPat = StrPart.compact(parts)
      val captureCount =
        compactPat.count {
          case StrPart.IndexStr | StrPart.IndexChar => true
          case _                                    => false
        }

      if (captureCount + nextBind != bindTargets.length) {
        // $COVERAGE-OFF$
        throw new IllegalStateException(
          s"string capture count mismatch: parts=$compactPat captures=$captureCount binds=${bindTargets.length}, nextBind=$nextBind"
        )
        // $COVERAGE-ON$
      }

      val ctx = Ctx(
        from = from,
        mustMatch = mustMatch,
        optionSomeData = optionSomeData(variantOf),
        tuple2Arity = tuple2Arity(variantOf),
        newMut = makeAnon.map(LocalAnonMut(_)),
        newConst = makeAnon.map(LocalAnon(_))
      )
      onMatch match {
        case None =>
          buildStringSearchPlan(compactPat) match {
            case Some(plan) =>
              compileStringSearchPlan(arg, plan, bindTargets, nextBind, ctx)
            case None       =>
              matchStringParts(arg, compactPat, bindTargets, nextBind, ctx, None)
          }
        case Some(_) =>
          // The search plan stops a segment's search at the first candidate
          // the rest of the plan matches, which is only right when nothing
          // reads the captures. matchStringParts backtracks into every glob.
          matchStringParts(arg, compactPat, bindTargets, nextBind, ctx, onMatch)
      }
    }
  }

  private val empty = (PackageName.PredefName, PredefNames.EmptyList)
  private val cons = (PackageName.PredefName, PredefNames.NonEmptyList)

  // A constructor a pattern names, with its data representation. Lowering a
  // match resolves each pattern constructor once, so the pattern compilers
  // read the representation instead of looking it up again.
  private[bosatsu] final case class ResolvedCons(
      pack: PackageName,
      cons: Constructor,
      repr: DataRepr.Struct | DataRepr.Enum | DataRepr.Nat
  ) derives CanEqual

  private val revName = PredefName.value("reverse")
  private def reverseFn[A](from: A) =
    Global[A](from, PackageName.PredefName, revName)

  // drop all items in the tail after the first time fn returns true
  // as a result, we have 0 or 1 items where fn is true in the result
  // and it is always the last if there is 1
  def stopAt[A](nel: NonEmptyList[A])(fn: A => Boolean): NonEmptyList[A] =
    nel match {
      case NonEmptyList(h, _) if fn(h) => NonEmptyList(h, Nil)
      case s @ NonEmptyList(_, Nil)    => s
      case NonEmptyList(h0, h1 :: t)   => h0 :: stopAt(NonEmptyList(h1, t))(fn)
    }

  // The built-in orders whose comparisons lower to a relation. `cmp_Int` and
  // `cmp_Float64` are predef externals and `cmp_Int64` is an intrinsic.
  private enum BuiltinCompareDomain derives CanEqual {
    case IntDomain, Int64Domain, Float64Domain
  }

  private val cmpIntName = PredefNames.cmp_Int
  private val cmpFloat64Name = PredefName.value("cmp_Float64")

  private def cmpBuiltinDomain(
      pack: PackageName,
      fnName: Bindable
  ): Option[BuiltinCompareDomain] =
    if ((pack == PackageName.PredefName) && (fnName == cmpIntName))
      Some(BuiltinCompareDomain.IntDomain)
    else if ((pack == PackageName.PredefName) && (fnName == cmpFloat64Name))
      Some(BuiltinCompareDomain.Float64Domain)
    else
      Int64Intrinsics.get(pack, fnName) match {
        case Some(Int64Intrinsics.Intrinsic.CmpInt64) =>
          Some(BuiltinCompareDomain.Int64Domain)
        case _ => None
      }

  // The domain and the two operands of a call to one of those comparisons.
  private def cmpBuiltinArgs[A](
      expr: Expr[A]
  ): Option[(BuiltinCompareDomain, Expr[A], Expr[A])] =
    expr match {
      case App(Global(_, pack, fnName), NonEmptyList(left, right :: Nil)) =>
        cmpBuiltinDomain(pack, fnName).map((_, left, right))
      case _ =>
        None
    }

  private def comparePredicate[A](
      domain: BuiltinCompareDomain,
      left: CheapExpr[A],
      rel: CompareRel,
      right: CheapExpr[A]
  ): BoolExpr[A] =
    domain match {
      case BuiltinCompareDomain.IntDomain =>
        CompareInt(left, rel, right)
      case BuiltinCompareDomain.Int64Domain =>
        CompareInt64(left, rel, right)
      case BuiltinCompareDomain.Float64Domain =>
        CompareFloat64(left, rel, right)
    }

  /** Tests a built-in comparison directly where its three-way result is only
    * ever tested.
    *
    * `cmp_Int`, `cmp_Int64` and `cmp_Float64` return a `Comparison`, and most
    * code asks it one question: a guard such as `cmp_Float64(x, limit) matches
    * GT` reads one variant. Each such test is a relation of the two operands,
    * so the `Comparison` is never built. Match lowering already does this for
    * a comparison it can see. This pass also runs after global inlining,
    * which is when a comparison imported through a library alias, as
    * `Bosatsu/Num/Float64::cmp_Float64` is, first appears as the built-in.
    *
    * Tests of one comparison that are the branches of each other pick
    * between at most three results. When they reach only two, one relation
    * picks between them: `LT -> a, EQ -> a, GT -> b` is `a` when the left is
    * at most the right.
    *
    * The pass walks the expression twice, however many comparisons it
    * holds: once to count what it meets, and once to rewrite.
    */
  private[bosatsu] def testComparisonsDirectly[A: Order](expr: Expr[A]): Expr[A] = {
    val exprOrder = summon[Order[Expr[A]]]

    type Binder = Either[LocalAnon, Bindable]

    // The comparison a binding held. Both operands read the same values
    // wherever that binding is in scope.
    case class Compared(
        domain: BuiltinCompareDomain,
        left: CheapExpr[A],
        right: CheapExpr[A]
    ) {
      // `variants` is never empty, so a test that is no relation holds for
      // all three.
      def test(variants: Set[Int]): BoolExpr[A] =
        comparisonObservation(variants) match {
          case Right(rel) => comparePredicate(domain, left, rel, right)
          case Left(_)    => TrueConst
        }

      def same(that: Compared): Boolean =
        (domain == that.domain) &&
          exprOrder.eqv(left, that.left) &&
          exprOrder.eqv(right, that.right)
    }

    // The bindings in scope whose comparison is tested directly.
    type Env = Map[Binder, Compared]

    def binderOf(node: ExprOrBool[A]): Option[Binder] =
      node match {
        case Local(name)         => Some(Right(name))
        case anon @ LocalAnon(_) => Some(Left(anon))
        case _                   => None
      }

    def readOf(binder: Binder): CheapExpr[A] =
      binder match {
        case Right(name) => Local(name)
        case Left(anon)  => anon
      }

    // What the walk has met of one name so far: the places that bind it,
    // its reads, the reads that are the subject of a test of the Comparison
    // variants, and the tests that pick between three results. A name can
    // be bound in many places, so these say nothing about one binding. The
    // change in them across a subtree says what that subtree holds, and a
    // comparison asks that of its scope. One walk then answers for every
    // comparison, where a walk of each scope costs the size of the
    // expression for each comparison in it.
    case class Met(binders: Int, reads: Int, tests: Int, threeWayPicks: Int)
    val nothingMet = Met(0, 0, 0, 0)
    var met: Map[Binder, Met] = Map.empty

    def metOf(binder: Binder): Met =
      met.getOrElse(binder, nothingMet)

    def meet(binder: Binder)(count: Met => Met): Unit =
      met = met.updated(binder, count(metOf(binder)))

    def bind(binder: Binder): Unit =
      meet(binder)(seen => seen.copy(binders = seen.binders + 1))

    // counts the reads in a node that holds no test and no binder
    def readsIn(node: ExprOrBool[A]): Unit =
      foldNodes(node, ()) { (_, inner) =>
        binderOf(inner).foreach { binder =>
          meet(binder)(seen => seen.copy(reads = seen.reads + 1))
        }
      }

    // An operand a test can read anywhere in the scope: a constant, or a
    // local that is never assigned and that the scope does not bind again.
    // A closure slot is neither, because a lambda in the scope has slots of
    // its own.
    def stable(operand: Expr[A], boundAgain: Boolean): Option[CheapExpr[A]] =
      operand match {
        case constant @ (Literal(_) | LitInt64(_) | Global(_, _, _)) =>
          Some(constant)
        case local @ (Local(_) | LocalAnon(_)) if !boundAgain =>
          Some(local)
        case _ =>
          None
      }

    // Passes over one expression never give two binders the same id, so an
    // id past every one in it is new wherever it is bound. Most expressions
    // need none, so the search for the largest waits for the first request.
    lazy val firstFreshId: Long =
      (maxLocalAnonId(expr) max maxLocalAnonMutId(expr)) + 1L
    var freshIds: Long = 0L
    def freshAnon(): LocalAnon = {
      val anon = LocalAnon(firstFreshId + freshIds)
      freshIds = freshIds + 1L
      anon
    }

    def isVariant(variant: Int): Boolean = comparisonTrueVariants(variant)

    def variantTest(cond: BoolExpr[A]): Option[(Binder, Set[Int])] =
      cond match {
        case CheckVariant(subject, expect, _, _) =>
          binderOf(subject).map((_, Set(expect)))
        case CheckVariantSet(subject, expect, _, _) =>
          binderOf(subject).map((_, expect.toList.toSet))
        case _ =>
          None
      }

    def testOf(cond: BoolExpr[A]): Option[(Compared, CompareRel)] =
      cond match {
        case CompareInt(left, rel, right) =>
          Some((Compared(BuiltinCompareDomain.IntDomain, left, right), rel))
        case CompareInt64(left, rel, right) =>
          Some((Compared(BuiltinCompareDomain.Int64Domain, left, right), rel))
        case CompareFloat64(left, rel, right) =>
          Some((Compared(BuiltinCompareDomain.Float64Domain, left, right), rel))
        case _ =>
          None
      }

    // The results that LT, EQ and GT reach through tests that are nested as
    // each other's branches, each with the variants that reach it, and the
    // result of the least variant first. `question` reads a condition as
    // the variants it holds for, or None when it is not such a test.
    // Variants that take one path share one entry, so no result is here
    // twice unless the expression holds it twice. Nothing runs between
    // nested tests, so an operand that is a mutable local reads one value
    // in all of them.
    def reached(root: Expr[A])(
        question: BoolExpr[A] => Option[Set[Int]]
    ): List[(Set[Int], Expr[A])] = {
      def from(variants: Set[Int], ex: Expr[A]): List[(Set[Int], Expr[A])] =
        if (variants.isEmpty) Nil
        else
          ex match {
            case If(cond, thenExpr, elseExpr) =>
              question(cond) match {
                case Some(holds) =>
                  val (thenVariants, elseVariants) = variants.partition(holds)
                  from(thenVariants, thenExpr) ::: from(elseVariants, elseExpr)
                case None =>
                  (variants, ex) :: Nil
              }
            case _ =>
              (variants, ex) :: Nil
          }

      from(comparisonTrueVariants, root).sortBy { case (variants, _) => variants.min }
    }

    // True when both hold as many nodes, as two expressions that differ
    // only in the ids of their binders do. The count stops just past the
    // smaller of the two, so the answer costs the size of the smaller.
    def sameNodeCount(left: Expr[A], right: Expr[A]): Boolean = {
      def countTo(ex: Expr[A], limit: Long): Long =
        foldNodesWhile(ex, 0L)(_ <= limit)((count, _) => count + 1L)

      @annotation.tailrec
      def loop(limit: Long): Boolean = {
        val leftCount = countTo(left, limit)
        if (leftCount <= limit) countTo(right, leftCount) == leftCount
        else if (countTo(right, limit) <= limit) false
        else loop(limit * 2L)
      }

      loop(64L)
    }

    // Lowering an or-pattern such as `LT | EQ` copies its branch, and each
    // copy numbers its own binders. Results are the same when they are equal
    // once those binders are numbered alike. Numbering them costs the size
    // of both results, so it waits until their sizes agree: a small result
    // beside a large one, as each step of a long chain of tests has, is
    // told apart for the size of the small one.
    def sameResult(left: Expr[A], right: Expr[A]): Boolean =
      exprOrder.eqv(left, right) || (sameNodeCount(left, right) && {
        val firstId =
          (maxLocalAnonId(left) max maxLocalAnonMutId(left) max
            maxLocalAnonId(right) max maxLocalAnonMutId(right)) + 1L
        exprOrder.eqv(
          refreshAnonBindersFrom(left, firstId),
          refreshAnonBindersFrom(right, firstId)
        )
      })

    // Results that are the same become one, with the variants of each.
    def merged(results: List[(Set[Int], Expr[A])]): List[(Set[Int], Expr[A])] =
      results.foldLeft(List.empty[(Set[Int], Expr[A])]) {
        case (seen, (variants, result)) =>
          val at = seen.indexWhere { case (_, earlier) => sameResult(earlier, result) }
          if (at < 0) seen :+ ((variants, result))
          else {
            val (earlierVariants, earlier) = seen(at)
            seen.updated(at, (earlierVariants ++ variants, earlier))
          }
      }

    // True when the tests of a binding that start at `root` pick between
    // three results. That is the one use a Comparison is for: it is
    // compared once, where each relation would compare again.
    def picksThreeWays(root: Expr[A], subject: Binder): Boolean = {
      val results =
        reached(root) { cond =>
          variantTest(cond).collect {
            case (tested, variants) if tested == subject => variants
          }
        }

      // fewer than three paths cannot end in three results
      (results.lengthCompare(3) == 0) && (merged(results).lengthCompare(3) == 0)
    }

    def mergeNestedTests(ifExpr: If[A]): Expr[A] =
      testOf(ifExpr.cond) match {
        case Some((compared, _)) =>
          def question(cond: BoolExpr[A]): Option[Set[Int]] =
            testOf(cond).collect {
              case (tested, rel) if tested.same(compared) =>
                // variants are 0, 1, 2 for LT, EQ, GT
                comparisonTrueVariants.filter(variant => compareRelHolds(rel, variant - 1))
            }

          def isNested(branch: Expr[A]): Boolean =
            branch match {
              case If(cond, _, _) => question(cond).nonEmpty
              case _              => false
            }

          if (isNested(ifExpr.thenExpr) || isNested(ifExpr.elseExpr))
            merged(reached(ifExpr)(question)) match {
              case (_, only) :: Nil =>
                only
              case (ltVariants, forLt) :: (_, other) :: Nil =>
                If(compared.test(ltVariants), forLt, other)
              case _ =>
                ifExpr
            }
          else ifExpr
        case None =>
          ifExpr
      }

    // Planning an expression walks it once and counts what it meets. The
    // plan is the rewrite of the expression, given the comparisons that are
    // tested directly around it. A binding keeps the counts from each end of
    // its scope, so when the rewrite reaches the binding it knows what the
    // scope holds without walking it. `comparisons` holds the bindings of
    // the comparisons the expression is in the scope of.
    def planTest(
        test: BoolExpr[A],
        subject: CheapExpr[A],
        asksVariants: Boolean,
        variants: Set[Int]
    ): Env => BoolExpr[A] = {
      readsIn(subject)
      binderOf(subject) match {
        case Some(binder) =>
          if (asksVariants) meet(binder)(seen => seen.copy(tests = seen.tests + 1))
          env => env.get(binder).fold(test)(_.test(variants))
        case None =>
          _ => test
      }
    }

    def planBool(
        boolExpr: BoolExpr[A],
        comparisons: Set[Binder]
    ): Env => BoolExpr[A] =
      boolExpr match {
        case CheckVariant(subject, expect, _, _) =>
          planTest(boolExpr, subject, isVariant(expect), Set(expect))
        case CheckVariantSet(subject, expect, _, _) =>
          planTest(boolExpr, subject, expect.forall(isVariant), expect.toList.toSet)
        case And(left, right) =>
          val plannedLeft = planBool(left, comparisons)
          val plannedRight = planBool(right, comparisons)
          env => And(plannedLeft(env), plannedRight(env))
        case SetMut(target, value) =>
          val plannedValue = planExpr(value, comparisons)
          env => SetMut(target, plannedValue(env))
        case LetBool(arg, value, in) =>
          val plannedValue = planExpr(value, comparisons)
          bind(arg)
          val plannedIn = planBool(in, comparisons)
          env => LetBool(arg, plannedValue(env), plannedIn(env))
        case LetMutBool(name, in) =>
          val plannedIn = planBool(in, comparisons)
          env => LetMutBool(name, plannedIn(env))
        case CompareLit(_, _, _) | CompareInt(_, _, _) | CompareInt64(_, _, _) |
            CompareFloat64(_, _, _) | EqualsNat(_, _) | TrueConst =>
          // these hold only cheap expressions, which hold no tests
          readsIn(boolExpr)
          _ => boolExpr
      }

    def planLet(
        arg: Binder,
        value: Expr[A],
        in: Expr[A],
        comparisons: Set[Binder]
    ): Env => Expr[A] = {
      val beforeValue = metOf(arg)
      val plannedValue = planExpr(value, comparisons)
      val valueNamesBinding = metOf(arg).reads > beforeValue.reads

      bind(arg)
      val before = met
      val plannedIn =
        planExpr(in, if (cmpBuiltinArgs(value).isEmpty) comparisons else comparisons + arg)
      val after = met

      // what the scope of the binding holds of a name
      def inScope(binder: Binder): Met = {
        val start = before.getOrElse(binder, nothingMet)
        val end = after.getOrElse(binder, nothingMet)
        Met(
          end.binders - start.binders,
          end.reads - start.reads,
          end.tests - start.tests,
          end.threeWayPicks - start.threeWayPicks
        )
      }

      // The scope reads the binding, and every read is the subject of a
      // test of the Comparison variants. A read that is anything else, such
      // as the subject of a three-way switch, needs the Comparison itself.
      // The scope does not bind the name again, so each of those reads is
      // of this binding.
      def testedDirectly: Boolean = {
        val ofBinding = inScope(arg)
        (ofBinding.tests > 0) &&
        (ofBinding.reads == ofBinding.tests) &&
        (ofBinding.threeWayPicks == 0) &&
        (ofBinding.binders == 0)
      }

      // Each operand is read where the binding was, or under it, so neither
      // may read what the name of the binding stood for before it. Few
      // values use that name at all, and only those are searched.
      def readsOuter(operand: Expr[A]): Boolean =
        valueNamesBinding && Expr.usesBinding(operand, arg)

      def boundAgain(operand: Expr[A]): Boolean =
        binderOf(operand).exists(inScope(_).binders > 0)

      env => {
        val rewrittenValue = plannedValue(env)
        cmpBuiltinArgs(rewrittenValue) match {
          case Some((domain, left, right))
              if testedDirectly && !readsOuter(left) && !readsOuter(right) =>
            def rewritten(leftRead: CheapExpr[A], rightRead: CheapExpr[A]): Expr[A] =
              plannedIn(env.updated(arg, Compared(domain, leftRead, rightRead)))

            val bound = readOf(arg)
            // An operand that is not stable is computed once, where the
            // comparison was. The binding it had is free to hold one of them.
            (stable(left, boundAgain(left)), stable(right, boundAgain(right))) match {
              case (Some(leftRead), Some(rightRead)) =>
                rewritten(leftRead, rightRead)
              case (None, Some(rightRead)) =>
                Let(arg, left, rewritten(bound, rightRead))
              case (Some(leftRead), None) =>
                Let(arg, right, rewritten(leftRead, bound))
              case (None, None) =>
                val rightBound = freshAnon()
                Let(arg, left, Let(rightBound, right, rewritten(bound, rightBound)))
            }
          case _ =>
            Let(arg, rewrittenValue, plannedIn(env))
        }
      }
    }

    def planExpr(ex: Expr[A], comparisons: Set[Binder]): Env => Expr[A] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          recursiveName.foreach(name => bind(Right(name)))
          args.toList.foreach(name => bind(Right(name)))
          val plannedCaptures = captures.map(planExpr(_, comparisons))
          val plannedBody = planExpr(body, comparisons)
          env => Lambda(plannedCaptures.map(_(env)), recursiveName, args, plannedBody(env))
        case WhileExpr(cond, effectExpr, result) =>
          val plannedCond = planBool(cond, comparisons)
          val plannedEffect = planExpr(effectExpr, comparisons)
          env => WhileExpr(plannedCond(env), plannedEffect(env), result)
        case App(fn, args) =>
          val plannedFn = planExpr(fn, comparisons)
          val plannedArgs = args.map(planExpr(_, comparisons))
          env => App(plannedFn(env), plannedArgs.map(_(env)))
        case Let(arg, value, in) =>
          planLet(arg, value, in, comparisons)
        case LetMut(name, span) =>
          val plannedSpan = planExpr(span, comparisons)
          env => LetMut(name, plannedSpan(env))
        case If(cond, thenExpr, elseExpr) =>
          val plannedCond = planBool(cond, comparisons)
          val plannedThen = planExpr(thenExpr, comparisons)
          val plannedElse = planExpr(elseExpr, comparisons)
          variantTest(cond).foreach { case (subject, _) =>
            if (comparisons(subject) && picksThreeWays(ex, subject))
              meet(subject)(seen => seen.copy(threeWayPicks = seen.threeWayPicks + 1))
          }
          env => mergeNestedTests(If(plannedCond(env), plannedThen(env), plannedElse(env)))
        case SwitchVariant(on, famArities, cases, default) =>
          readsIn(on)
          val plannedCases =
            cases.map { case (variant, branch) =>
              (variant, planExpr(branch, comparisons))
            }
          val plannedDefault = default.map(planExpr(_, comparisons))
          env =>
            SwitchVariant(
              on,
              famArities,
              plannedCases.map { case (variant, branch) => (variant, branch(env)) },
              plannedDefault.map(_(env))
            )
        case Always(cond, thenExpr) =>
          val plannedCond = planBool(cond, comparisons)
          val plannedThen = planExpr(thenExpr, comparisons)
          env => Always(plannedCond(env), plannedThen(env))
        case PrevNat(of) =>
          val plannedOf = planExpr(of, comparisons)
          env => PrevNat(plannedOf(env))
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
            SuccNat | ZeroNat | GetEnumElement(_, _, _, _, _) |
            GetStructElement(_, _, _) =>
          readsIn(ex)
          _ => ex
      }

    StackSafe.onStackOverflow(planExpr(expr, Set.empty)(Map.empty))(expr)
  }

  private def postLoweringCleanupRound[A: Order](
      expr: Expr[A],
      localPassOptions: LocalPassOptions
  ): Expr[A] = {
    val hoisted =
      if (localPassOptions.enables(LocalPass.HoistInvariantLoopLets))
        hoistInvariantLoopLets(expr)
      else
        expr
    val reused =
      if (localPassOptions.enables(LocalPass.ReuseConstructors))
        reuseConstructors(hoisted)
      else
        hoisted
    val branchSunk =
      sinkBranchOnlyLets(reused)

    simplifyKnownConditions(testComparisonsDirectly(branchSunk))
  }

  private[bosatsu] def postLoweringCleanup[A: Order](
      expr: Expr[A],
      localPassOptions: LocalPassOptions
  ): Expr[A] = {
    val structuralOrder = summon[Order[Expr[A]]]
    val cleanupOrder: Order[Expr[A]] =
      Order.by((expr: Expr[A]) => (exprWeight(expr), expr))

    def canonical(expr: Expr[A]): Expr[A] =
      StackSafe.onStackOverflow(refreshAnonBinders(expr))(expr)

    def bestExpr(seen: NonEmptyList[Expr[A]]): Expr[A] =
      seen.tail.foldLeft(seen.head) { (best, next) =>
        if (cleanupOrder.lteqv(best, next)) best else next
      }

    def structurallyEqual(left: Expr[A], right: Expr[A]): Boolean =
      StackSafe.onStackOverflow(structuralOrder.eqv(left, right))(false)

    @annotation.tailrec
    def loop(
        current: Expr[A],
        roundsLeft: Int,
        seen: List[Expr[A]]
    ): Expr[A] =
      if (roundsLeft <= 0) current
      else {
        val next = canonical(postLoweringCleanupRound(current, localPassOptions))
        if (structurallyEqual(next, current)) current
        else {
          if (seen.exists(prev => structurallyEqual(prev, next)))
            bestExpr(NonEmptyList(next, seen))
          else loop(next, roundsLeft - 1, next :: seen)
        }
      }

    val start = canonical(expr)
    loop(start, PostLoweringCleanupMaxRounds, start :: Nil)
  }

  // Allocate anonymous ids with RefSpace, then run the shared post-lowering
  // cleanup pipeline over the raw Matchless tree.
  def fromLet[A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A]
  )(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Expr[B] =
    fromLet(
      from,
      name,
      rec,
      te,
      LocalPassOptions.Default
    )(variantOf)

  private[bosatsu] def fromLet[A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      localPassOptions: LocalPassOptions
  )(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Expr[B] =
    postLoweringCleanup((for {
      c <- RefSpace.allocCounter
      expr <- fromLetRaw(from, name, rec, te, variantOf, c)
    } yield expr).run.value, localPassOptions)

  def fromLetRaw[A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A]
  )(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Expr[B] =
    (for {
      c <- RefSpace.allocCounter
      expr <- fromLetRaw(from, name, rec, te, variantOf, c)
    } yield expr).run.value

  // we need a TypeEnv to inline the creation of structs and variants
  def fromLet[F[_]: Monad: Defer, A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      variantOf: (PackageName, Constructor) => Option[DataRepr],
      makeAnon: F[Long]
  ): F[Expr[B]] =
    fromLet(
      from,
      name,
      rec,
      te,
      variantOf,
      makeAnon,
      LocalPassOptions.Default
    )

  // we need a TypeEnv to inline the creation of structs and variants
  private[bosatsu] def fromLet[F[_]: Monad: Defer, A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      variantOf: (PackageName, Constructor) => Option[DataRepr],
      makeAnon: F[Long],
      localPassOptions: LocalPassOptions
  ): F[Expr[B]] =
    fromLetRaw(from, name, rec, te, variantOf, makeAnon)
      .map(postLoweringCleanup(_, localPassOptions))

  // we need a TypeEnv to inline the creation of structs and variants
  def fromLetRaw[F[_]: Monad: Defer, A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      variantOf: (PackageName, Constructor) => Option[DataRepr],
      makeAnon: F[Long]
  ): F[Expr[B]] = {

    type UnionMatch =
      NonEmptyList[(List[LocalAnonMut], BoolExpr[B], List[(Bindable, Expr[B])])]
    type CandidateGuard = List[(Bindable, Expr[B])] => F[BoolExpr[B]]
    type Pat = Pattern[ResolvedCons, Type]

    def representation(pack: PackageName, name: Constructor): DataRepr =
      variantOf(pack, name).getOrElse {
        // $COVERAGE-OFF$
        throw new IllegalStateException(s"could not find $name in global data types")
        // $COVERAGE-ON$
      }

    // A newtype has no runtime constructor. Erase its pattern before
    // selecting a match strategy, including inside other patterns.
    def resolvePattern(p: Pattern[(PackageName, Constructor), Type]): Pat =
      p.mapStruct[ResolvedCons] { case ((pack, name), params) =>
        representation(pack, name) match {
          case DataRepr.NewType =>
            params match {
              case inner :: Nil => inner
              // $COVERAGE-OFF$
              case _ =>
                throw new IllegalStateException(s"$name should have 1 param, found: ${params.length}")
              // $COVERAGE-ON$
            }
          // $COVERAGE-OFF$
          case DataRepr.ZeroNat if params.nonEmpty =>
            throw new IllegalStateException(s"ZeroNat should have 0 params, found: ${params.length}")
          case DataRepr.SuccNat if params.lengthCompare(1) != 0 =>
            throw new IllegalStateException(s"SuccNat should have 1 param, found: ${params.length}")
          // $COVERAGE-ON$
          case repr: (DataRepr.Struct | DataRepr.Enum | DataRepr.Nat) =>
            Pattern.PositionalStruct(ResolvedCons(pack, name, repr), params)
        }
      }

    def listCons(name: (PackageName, Constructor)): ResolvedCons =
      representation(name._1, name._2) match {
        case repr: DataRepr.Enum => ResolvedCons(name._1, name._2, repr)
        // $COVERAGE-OFF$
        case other => throw new IllegalStateException(s"expected a List variant, found: $other")
        // $COVERAGE-ON$
      }

    lazy val emptyListCons: ResolvedCons = listCons(empty)
    lazy val nonEmptyListCons: ResolvedCons = listCons(cons)

    val wildMatch: UnionMatch = NonEmptyList((Nil, TrueConst, Nil), Nil)
    def isWildMatch(um: UnionMatch): Boolean =
      um match {
        case NonEmptyList((Nil, TrueConst, Nil), Nil) => true
        case _                                        => false
      }

    def retainReferencedBinds(
        in: Expr[B],
        binds: List[(Bindable, Expr[B])]
    ): List[(Bindable, Expr[B])] =
      binds.filter { case (bindable, _) =>
        Expr.referencesBindable(in, bindable)
      }

    def applyCandidateGuard(
        cond: BoolExpr[B],
        binds: List[(Bindable, Expr[B])],
        candidateGuard: CandidateGuard
    ): F[BoolExpr[B]] =
      candidateGuard(binds).map(cond && _)

    def applyCandidateGuardToUnionMatch(
        um: UnionMatch,
        candidateGuard: Option[CandidateGuard]
    ): F[UnionMatch] =
      candidateGuard match {
        case Some(guardFn) =>
          um.traverse { case (preLets, cond, binds) =>
            applyCandidateGuard(cond, binds, guardFn).map { guardedCond =>
              (preLets, guardedCond, binds)
            }
          }
        case None =>
          Monad[F].pure(um)
      }

    val eqIntName = PredefNames.eq_Int
    val eqFloat64Name = PredefName.value("eq_Float64")
    val someConstructor = PredefNames.Some
    val noneConstructor = PredefName.constructor("None")

    lazy val optionSomeData: (Int, Int, List[Int]) =
      variantOf(PackageName.PredefName, someConstructor) match {
        case Some(DataRepr.Enum(variant, arity, famArities)) =>
          (variant, arity, famArities)
        case other =>
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"expected Bosatsu/Predef.Some to be an enum, found: $other"
          )
        // $COVERAGE-ON$
      }

    lazy val optionNoneExpr: Expr[B] =
      variantOf(PackageName.PredefName, noneConstructor) match {
        case Some(DataRepr.Enum(variant, arity, famArities)) =>
          MakeEnum(variant, arity, famArities)
        case other =>
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"expected Bosatsu/Predef.None to be an enum, found: $other"
          )
        // $COVERAGE-ON$
      }

    def optionSomeExpr(value: Expr[B]): Expr[B] = {
      val (variant, arity, famArities) = optionSomeData
      applyArgs(MakeEnum(variant, arity, famArities), NonEmptyList.one(value))
    }

    // Builtins are recognized by package and name alone. Invariant: each
    // `Bosatsu/...` package in a compilation is the compiler's Predef or
    // comes from the core library; library builds reject any other
    // provider. Loose compilations cannot name the library, so every
    // `Bosatsu/Num/Int64` that reaches lowering, from source or from an
    // artifact, has passed the `Int64Intrinsics` checks: `Int64` is an
    // external type and each intrinsic is an external def with exactly the
    // core type. The rewrites then agree with the calls they replace, as long
    // as the native implementations of those externals are the standard
    // runtime's. The compiler does not check native code (see
    // Int64Intrinsics).
    def eqBuiltinDomain(
        pack: PackageName,
        fnName: Bindable
    ): Option[BuiltinCompareDomain] =
      if ((pack == PackageName.PredefName) && (fnName == eqIntName))
        Some(BuiltinCompareDomain.IntDomain)
      else if ((pack == PackageName.PredefName) && (fnName == eqFloat64Name))
        Some(BuiltinCompareDomain.Float64Domain)
      else
        Int64Intrinsics.get(pack, fnName) match {
          case Some(Int64Intrinsics.Intrinsic.EqInt64) =>
            Some(BuiltinCompareDomain.Int64Domain)
          case _ => None
        }

    def memoizeBinaryExpr(
        left: Expr[B],
        right: Expr[B]
    )(
        build: (CheapExpr[B], CheapExpr[B]) => Expr[B]
    ): F[Expr[B]] =
      maybeMemoWith(left, makeAnon, _ => true) { leftCheap =>
        maybeMemoWith(right, makeAnon, _ => true) { rightCheap =>
          Monad[F].pure(build(leftCheap, rightCheap))
        } { (rightTmp, rightExpr, body) =>
          Let(rightTmp, rightExpr, body)
        }
      } { (leftTmp, leftExpr, body) =>
        Let(leftTmp, leftExpr, body)
      }

    def lowerBooleanCompare(
        domain: BuiltinCompareDomain,
        left: Expr[B],
        rel: CompareRel,
        right: Expr[B]
    ): F[Expr[B]] =
      memoizeBinaryExpr(left, right) { (leftCheap, rightCheap) =>
        If(comparePredicate(domain, leftCheap, rel, rightCheap), TrueExpr, FalseExpr)
      }

    def lowerConstantBool(value: Boolean): F[Expr[B]] =
      Monad[F].pure(if (value) TrueExpr else FalseExpr)

    val comparisonFamArities = 0 :: 0 :: 0 :: Nil

    def comparisonObservationFor(
        selector: CheapExpr[B],
        expr: Expr[B]
    ): Option[Either[Boolean, CompareRel]] =
      collectTrueVariants(
        expr,
        comparisonTrueVariants,
        (selector, 0, comparisonFamArities)
      ).map(comparisonObservation)

    def maybeLowerComparisonObservationLet(
        arg: Either[LocalAnon, Bindable],
        value: Expr[B],
        in: Expr[B]
    ): Option[F[Expr[B]]] = {
      val selector: CheapExpr[B] =
        arg match {
          case Left(localAnon) => localAnon
          case Right(name)     => Local(name)
        }

      for {
        (domain, left, right) <- cmpBuiltinArgs(value)
        observation <- comparisonObservationFor(selector, in)
      } yield {
        observation match {
          case Left(boolValue) =>
            lowerConstantBool(boolValue)
          case Right(rel)      =>
            lowerBooleanCompare(domain, left, rel, right)
        }
      }
    }

    def maybeLiteralIntValue(expr: TypedExpr[A]): Option[java.math.BigInteger] =
      expr match {
        case TypedExpr.Literal(Lit.Integer(value), _, _) =>
          Some(value)
        case _ =>
          None
      }

    // Sound for the same reason as the builtin compares above.
    def maybeLiteralInt64App(
        fn: TypedExpr[A],
        args: List[TypedExpr[A]]
    ): Option[Expr[B]] =
      (fn, args) match {
        case (TypedExpr.Global(pack, fnName, _, _), literalArg :: Nil) =>
          Int64Intrinsics.get(pack, fnName) match {
            case Some(Int64Intrinsics.Intrinsic.IntLowBitsToInt64) =>
              maybeLiteralIntValue(literalArg).map(value =>
                LitInt64(value.longValue)
              )
            case Some(Int64Intrinsics.Intrinsic.IntToInt64) =>
              maybeLiteralIntValue(literalArg).map { value =>
                try optionSomeExpr(LitInt64(value.longValueExact()))
                catch {
                  case _: ArithmeticException => optionNoneExpr
                }
              }
            case _ =>
              None
          }

        case _ =>
          None
      }

    case class LambdaState(
        name: Option[Bindable],
        slots: Map[Bindable, Expr[B]]
    ) {
      def names: Set[Bindable] =
        slots.keySet ++ name.iterator

      def unname: LambdaState = LambdaState(None, slots)

      // A let, loop, pattern or guard inside the lambda that rebinds a
      // captured name hides the capture: below it the name is that binding,
      // not the closure slot.
      def shadow(bound: Iterable[Bindable]): LambdaState =
        if (slots.isEmpty) this
        else {
          val slots1 = bound.iterator.foldLeft(slots)(_ - _)
          if (slots1.size == slots.size) this
          else copy(slots = slots1)
        }

      def apply(b: Bindable): Expr[B] =
        slots.get(b) match {
          case Some(expr) => expr
          case None       => Local(b)
        }

      def lambdaFrees(frees: List[Bindable]): (LambdaState, List[Expr[B]]) =
        name match {
          case None =>
            val newSlots = frees.iterator.zipWithIndex.map { case (b, idx) =>
              (b, ClosureSlot(idx))
            }.toMap
            val captures = frees.map(apply(_))
            (copy(slots = newSlots), captures)
          case Some(n) =>
            val newSlots = frees.iterator
              .filterNot(_ == n)
              .zipWithIndex
              .map { case (b, idx) => (b, ClosureSlot(idx)) }
              .toMap
            val captures = frees.flatMap { f =>
              if (cats.Eq[Identifier].neqv(f, n)) (apply(f) :: Nil)
              else Nil
            }
            (copy(slots = newSlots), captures)
        }

      def inLet(b: Bindable): LambdaState = copy(name = Some(b))
    }

    def substituteLocalsBool(
        m: Map[Bindable, CheapExpr[B]],
        e: BoolExpr[B]
    ): BoolExpr[B] =
      e match {
        case SetMut(mut, e) => SetMut(mut, substituteLocals(m, e))
        case And(b1, b2)    =>
          And(substituteLocalsBool(m, b1), substituteLocalsBool(m, b2))
        case CompareLit(x, rel, l) =>
          CompareLit(substituteLocalsCheap(m, x), rel, l)
        case CompareInt(left, rel, right) =>
          CompareInt(
            substituteLocalsCheap(m, left),
            rel,
            substituteLocalsCheap(m, right)
          )
        case CompareInt64(left, rel, right) =>
          CompareInt64(
            substituteLocalsCheap(m, left),
            rel,
            substituteLocalsCheap(m, right)
          )
        case CompareFloat64(left, rel, right) =>
          CompareFloat64(
            substituteLocalsCheap(m, left),
            rel,
            substituteLocalsCheap(m, right)
          )
        case EqualsNat(x, n) =>
          EqualsNat(substituteLocalsCheap(m, x), n)
        case TrueConst                           => TrueConst
        case CheckVariant(expr, expect, sz, fam) =>
          CheckVariant(substituteLocalsCheap(m, expr), expect, sz, fam)
        case CheckVariantSet(expr, expect, sz, fam) =>
          CheckVariantSet(substituteLocalsCheap(m, expr), expect, sz, fam)
        case LetBool(b, a, in) =>
          val m1 = b match {
            case Right(b) => m - b
            case _        => m
          }
          LetBool(b, substituteLocals(m, a), substituteLocalsBool(m1, in))
        case LetMutBool(b, in) =>
          LetMutBool(b, substituteLocalsBool(m, in))
      }

    def substituteLocals(m: Map[Bindable, CheapExpr[B]], e: Expr[B]): Expr[B] =
      e match {
        case cheap: CheapExpr[B] =>
          substituteLocalsCheap(m, cheap)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          val (stepsRev, last) =
            foldApp2(app, List.empty[(Expr[B], Expr[B])]) { (acc, fn, arg) =>
              (substituteLocals(m, fn), substituteLocals(m, arg)) :: acc
            }
          stepsRev.foldLeft(substituteLocals(m, last)) { case (tail, (fn, arg)) =>
            applyArgs(fn, NonEmptyList.of(arg, tail))
          }
        case App(fn, appArgs) =>
          applyArgs(
            substituteLocals(m, fn),
            appArgs.map(substituteLocals(m, _))
          )
        case If(c, tcase, fcase) =>
          If(
            substituteLocalsBool(m, c),
            substituteLocals(m, tcase),
            substituteLocals(m, fcase)
          )
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            substituteLocalsCheap(m, on),
            famArities,
            cases.map { case (variant, branch) =>
              (variant, substituteLocals(m, branch))
            },
            default.map(substituteLocals(m, _))
          )
        case Always(c, e) =>
          Always(substituteLocalsBool(m, c), substituteLocals(m, e))
        case LetMut(mut, e) =>
          LetMut(mut, substituteLocals(m, e))
        case Let(n, v, in) =>
          val m1 = n match {
            case Right(b) => m - b
            case _        => m
          }
          Let(n, substituteLocals(m, v), substituteLocals(m1, in))
        case PrevNat(n)          => PrevNat(substituteLocals(m, n))
        case Lambda(c, r, as, b) =>
          // Captures are evaluated at lambda creation site, so they see the
          // outer substitution map. The body additionally excludes lambda-bound
          // names (args and optional recursive name).
          val bodyMap = m -- as.toList -- r.toList
          val c1 = c.map(substituteLocals(m, _))
          val b1 = substituteLocals(bodyMap, b)
          Lambda(c1, r, as, b1)
        case WhileExpr(c, ef, r) =>
          WhileExpr(substituteLocalsBool(m, c), substituteLocals(m, ef), r)
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          e
      }
    def substituteLocalsCheap(
        m: Map[Bindable, CheapExpr[B]],
        e: CheapExpr[B]
    ): CheapExpr[B] =
      e match {
        case Local(n) =>
          m.get(n) match {
            case Some(mut) => mut
            case None      => e
          }
        case ge: GetEnumElement[?] =>
          ge.copy(arg = substituteLocalsCheap(m, ge.arg))
        case gs: GetStructElement[?] =>
          gs.copy(arg = substituteLocalsCheap(m, gs.arg))
        case ClosureSlot(_) | Global(_, _, _) | LocalAnon(_) | LocalAnonMut(_) |
            Literal(_) | LitInt64(_) =>
          e
      }

    // assign any results to result and set the condition to false
    // and replace any tail calls to nm(args) with assigning args to those values
    case class ArgRecord(
        name: Bindable,
        tmp: LocalAnon,
        loopVar: LocalAnonMut
    )

    def toWhileBody(
        name: Bindable,
        args: NonEmptyList[ArgRecord],
        cond: LocalAnonMut,
        result: LocalAnonMut,
        body: Expr[B]
    ): (Expr[B], Boolean) = {

      def returnValue(v: Expr[B]): Expr[B] =
        setAll((cond, FalseExpr) :: (result, v) :: Nil, UnitExpr)

      // return Some(e) if this expression can be rewritten into a tail call to name,
      // else None
      def loop(expr: Expr[B]): Option[Expr[B]] =
        expr match {
          case App(Local(fnName), appArgs) if fnName == name =>
            // this is a tail call
            // we know the length of appArgs must match args or the code wouldn't have compiled
            // we have to first assign to the temp variables, and then assign the temp variables
            // to the results to make sure we don't have any data dependency issues with the values;
            val tmpAssigns = appArgs.iterator
              .zip(args.iterator)
              .flatMap { case (appArg, argRecord) =>
                val isSelfAssign = appArg match {
                  case LocalAnonMut(id) => id == argRecord.loopVar.ident
                  case _                => false
                }
                if (isSelfAssign)
                  Iterator.empty
                else
                  // don't create self assignments
                  Iterator.single(
                    (
                      (argRecord.tmp, appArg),
                      (argRecord.loopVar, argRecord.tmp)
                    )
                  )
              }
              .toList

            // this can be empty if all assignments were identities
            Some(
              letAnons(
                tmpAssigns.map(_._1),
                setAll(tmpAssigns.map(_._2), UnitExpr)
              )
            )
          case If(c, tcase, fcase) =>
            // this can potentially have tail calls inside the branches
            (loop(tcase), loop(fcase)) match {
              case (Some(t), Some(f)) =>
                Some(If(c, t, f))
              case (None, Some(f)) =>
                Some(If(c, returnValue(tcase), f))
              case (Some(t), None) =>
                Some(If(c, t, returnValue(fcase)))
              case (None, None) => None
            }
          case SwitchVariant(on, famArities, cases, default) =>
            val rewrittenCases = cases.map {
              case (variant, branch) =>
                (variant, loop(branch).getOrElse(returnValue(branch)))
            }
            val rewrittenDefault = default.map { defaultExpr =>
              loop(defaultExpr).getOrElse(returnValue(defaultExpr))
            }
            Some(SwitchVariant(on, famArities, rewrittenCases, rewrittenDefault))
          case Always(c, e) =>
            loop(e).map(Always(c, _))
          case LetMut(m, e) =>
            loop(e).map(LetMut(m, _))
          case Let(b, v, in) =>
            // in is in tail position
            loop(in).map(Let(b, v, _))
          // the rest cannot have a call in tail position
          case App(_, _) | ClosureSlot(_) | GetEnumElement(_, _, _, _, _) |
              GetStructElement(_, _, _) | Global(_, _, _) | Lambda(_, _, _, _) |
              Literal(_) | LitInt64(_) | Local(_) | LocalAnon(_) | LocalAnonMut(_) |
              MakeEnum(_, _, _) | MakeStruct(_) | PrevNat(_) | SuccNat |
              WhileExpr(_, _, _) | ZeroNat =>
            None
        }

      val bodyTrans = substituteLocals(
        args.toList.map(a => (a.name, a.loopVar)).toMap,
        body
      )

      // No tail call means this loop executes once and returns bodyTrans.
      loop(bodyTrans) match {
        case Some(rewritten) =>
          (rewritten, true)
        case None =>
          (returnValue(bodyTrans), false)
      }
    }

    def buildLoopExpr(
        name: Bindable,
        args: NonEmptyList[Bindable],
        initArgs: NonEmptyList[Expr[B]],
        body: Expr[B],
        onlyIfTailCall: Boolean
    ): F[Option[Expr[B]]] = {
      val mut = makeAnon.map(LocalAnonMut(_))
      val anon = makeAnon.map(LocalAnon(_))
      for {
        cond <- mut
        result <- mut
        args1 <- args.traverse(b => (anon, mut).mapN(ArgRecord(b, _, _)))
        (whileBody, rewroteTailCall) = toWhileBody(
          name,
          args1,
          cond,
          result,
          body
        )
        allMuts = cond :: result :: args1.toList.map(_.loopVar)
      } yield {
        if (onlyIfTailCall && !rewroteTailCall) None
        else {
          val initSets = args1.iterator
            .zip(initArgs.iterator)
            .map { case (argRec, initArg) => (argRec.loopVar, initArg) }
            .toList
          Some(
            letMutAll(
              allMuts,
              setAll(
                initSets,
                Always(
                  SetMut(cond, TrueExpr),
                  WhileExpr(isTrueExpr(cond), whileBody, result)
                )
              )
            )
          )
        }
      }
    }

    def buildLoop(
        name: Bindable,
        args: NonEmptyList[Bindable],
        initArgs: NonEmptyList[Expr[B]],
        body: Expr[B]
    ): F[Expr[B]] =
      buildLoopExpr(name, args, initArgs, body, onlyIfTailCall = false).map {
        case Some(loopExpr) => loopExpr
        case None =>
          // unreachable: onlyIfTailCall = false always returns Some(...)
          sys.error(
            s"internal error: missing loop body for $name with onlyIfTailCall=false"
          )
      }

    def loopLetVal(
        name: Bindable,
        e: TypedExpr[A],
        rec: RecursionKind,
        slots: LambdaState
    ): F[Expr[B]] =
      rec match {
        case RecursionKind.Recursive =>
          def peelLeadingLets(
              expr: Expr[B],
              acc: List[(Either[LocalAnon, Bindable], Expr[B])]
          ): (List[(Either[LocalAnon, Bindable], Expr[B])], Expr[B]) =
            expr match {
              case Let(arg, value, in) =>
                peelLeadingLets(in, (arg, value) :: acc)
              case other =>
                (acc.reverse, other)
            }

          loop(e, slots.inLet(name)).flatMap {
            case compiled =>
              val (lets, tail) = peelLeadingLets(compiled, Nil)
              tail match {
                case fn @ Lambda(captures, Some(fnName), args, body)
                    if fnName == name =>
                  // TypedExpr lowering keeps polymorphic recursion in lambda form to
                  // preserve typed AST invariants. Matchless is type-erased, so we
                  // can lower tail self-calls here when available.
                  val initArgs = args.map(Local(_))
                  buildLoopExpr(
                    fnName,
                    args,
                    initArgs,
                    body,
                    onlyIfTailCall = true
                  ).map { maybeLoopBody =>
                    val loweredFn =
                      maybeLoopBody match {
                        case Some(loopBody) =>
                          Lambda(captures, Some(fnName), args, loopBody)
                        case None =>
                          fn
                      }
                    Let.bindAll(lets, loweredFn)
                  }
                case fn: Lambda[?] =>
                  // loops always have a function name
                  sys.error(
                    s"expected ${fn.recursiveName} == Some($name) in ${e.repr.render(80)} which compiled to $compiled"
                  )
                case _ =>
                  sys.error(
                    s"expected ${e.repr.render(80)} to compile to a function, but got: $compiled"
                  )
              }
          }
        case RecursionKind.NonRecursive => loop(e, slots)
      }

    def recurToSelfCall(
        loopName: Bindable,
        loopType: Type,
        te: TypedExpr[A],
        inNestedLoop: Boolean
    ): TypedExpr[A] =
      te match {
        case TypedExpr.Generic(q, in) =>
          TypedExpr.Generic(
            q,
            recurToSelfCall(loopName, loopType, in, inNestedLoop)
          )
        case TypedExpr.Annotation(in, tpe, qev) =>
          TypedExpr.Annotation(
            recurToSelfCall(loopName, loopType, in, inNestedLoop),
            tpe,
            qev
          )
        case TypedExpr.AnnotatedLambda(args, body, tag) =>
          TypedExpr.AnnotatedLambda(
            args,
            recurToSelfCall(loopName, loopType, body, inNestedLoop),
            tag
          )
        case app @ TypedExpr.App(fn, args, tpe, tag) =>
          TypedExpr.flattenApp2(app) match {
            case Some((steps, last)) =>
              var acc: TypedExpr[A] =
                recurToSelfCall(loopName, loopType, last, inNestedLoop)
              val rev = steps.toList.reverseIterator
              while (rev.hasNext) {
                val step = rev.next()
                acc =
                  TypedExpr.App(
                    recurToSelfCall(loopName, loopType, step.fn, inNestedLoop),
                    NonEmptyList.of(
                      recurToSelfCall(loopName, loopType, step.arg, inNestedLoop),
                      acc
                    ),
                    step.result,
                    step.tag
                  )
              }
              acc
            case None =>
              TypedExpr.App(
                recurToSelfCall(loopName, loopType, fn, inNestedLoop),
                args.map(recurToSelfCall(loopName, loopType, _, inNestedLoop)),
                tpe,
                tag
              )
          }
        case let @ TypedExpr.Let(
              arg,
              expr,
              in,
              RecursionKind.Recursive,
              tag
            ) =>
          if (arg == loopName) {
            let
          } else {
            TypedExpr.Let(
              arg,
              recurToSelfCall(loopName, loopType, expr, inNestedLoop),
              recurToSelfCall(loopName, loopType, in, inNestedLoop),
              RecursionKind.Recursive,
              tag
            )
          }
        case let @ TypedExpr.Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          var rewriteIn = true
          var changed = false
          val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
          val it = lets.iterator
          while (it.hasNext) {
            val (n, rhs, letTag) = it.next()
            val rhs1 =
              if (rewriteIn) recurToSelfCall(loopName, loopType, rhs, inNestedLoop)
              else rhs
            if (!(rhs1 eq rhs)) changed = true
            rebuilt += ((n, rhs1, letTag))
            if (rewriteIn && (n == loopName)) rewriteIn = false
          }
          val tail1 =
            if (rewriteIn) recurToSelfCall(loopName, loopType, tail, inNestedLoop)
            else tail
          if (!(tail1 eq tail)) changed = true
          if (!changed) let
          else TypedExpr.letAllNonRecWithTags(rebuilt.result(), tail1)
        case TypedExpr.Loop(args, body, tag) =>
          TypedExpr.Loop(
            args.map { case (n, expr) =>
              (n, recurToSelfCall(loopName, loopType, expr, inNestedLoop))
            },
            recurToSelfCall(loopName, loopType, body, inNestedLoop = true),
            tag
          )
        case TypedExpr.Recur(args, tpe, tag) =>
          val args1 =
            args.map(recurToSelfCall(loopName, loopType, _, inNestedLoop))
          if (inNestedLoop) TypedExpr.Recur(args1, tpe, tag)
          else {
            val fn = TypedExpr.Local(loopName, loopType, tag)
            TypedExpr.App(fn, args1, tpe, tag)
          }
        case m @ TypedExpr.Match(arg, branches, tag) =>
          TypedExpr.Match(
            m.matchKind,
            recurToSelfCall(loopName, loopType, arg, inNestedLoop),
            branches.map { branch =>
              branch.copyNode(
                branch.pattern,
                branch.mapGuardNodeExpr(
                  recurToSelfCall(loopName, loopType, _, inNestedLoop)
                ),
                recurToSelfCall(
                  loopName,
                  loopType,
                  branch.expr,
                  inNestedLoop
                )
              )(using branch.patternRegion)
            },
            tag
          )
        case n @ (TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _)) =>
          n
      }

    def loop(te: TypedExpr[A], slots: LambdaState): F[Expr[B]] =
      Defer[F].defer(te match {
        case TypedExpr.Generic(_, expr)              => loop(expr, slots)
        case TypedExpr.Annotation(term, _, _)        => loop(term, slots)
        case TypedExpr.AnnotatedLambda(args, res, _) =>
          val frees = TypedExpr.freeVars(te :: Nil)
          val (slots1, captures) = slots.lambdaFrees(frees)
          loop(res, slots1.unname).map { body =>
            canonicalLambda(Lambda(captures, slots.name, args.map(_._1), body))
          }
        case TypedExpr.Global(pack, cons @ Constructor(_), _, _) =>
          Monad[F].pure(representation(pack, cons) match {
            case DataRepr.Enum(v, a, f) => MakeEnum(v, a, f)
            case DataRepr.Struct(a)     => MakeStruct(a)
            case DataRepr.NewType       => Identity
            case DataRepr.ZeroNat       => ZeroNat
            case DataRepr.SuccNat       => SuccNat
          })
        case TypedExpr.Global(pack, notCons: Bindable, _, _) =>
          Monad[F].pure(Global(from, pack, notCons))
        case TypedExpr.Local(bind, _, _) =>
          Monad[F].pure(slots(bind))
        case app @ TypedExpr.App(fn, as, _, _) =>
          val unnameSlots = slots.unname
          def fallbackApp: F[Expr[B]] =
            TypedExpr.flattenApp2(app) match {
              case Some((steps, last)) =>
                val compiledStepsF =
                  steps.toList.foldLeftM(List.empty[(Expr[B], Expr[B])]) {
                    case (acc, step) =>
                      (
                        loop(step.fn, unnameSlots),
                        loop(step.arg, unnameSlots)
                      )
                        .mapN { (fn1, arg1) =>
                          (fn1, arg1) :: acc
                        }
                  }
                (compiledStepsF, loop(last, unnameSlots)).mapN {
                  (compiledRev, lastExpr) =>
                    compiledRev.foldLeft(lastExpr) { case (rhsExpr, (fnExpr, argExpr)) =>
                      applyArgs(fnExpr, NonEmptyList.of(argExpr, rhsExpr))
                    }
                }
              case None =>
                (
                  loop(fn, unnameSlots),
                  as.traverse(loop(_, unnameSlots))
                )
                  .mapN(applyArgs(_, _))
            }

          maybeLiteralInt64App(fn, as.toList) match {
            case Some(expr) =>
              Monad[F].pure(expr)
            case None =>
              (fn, as) match {
                case (
                      TypedExpr.Global(pack, fnName: Bindable, _, _),
                      NonEmptyList(left, right :: Nil)
                    ) =>
                  eqBuiltinDomain(pack, fnName) match {
                    case Some(domain) =>
                      (
                        loop(left, unnameSlots),
                        loop(right, unnameSlots)
                      ).flatMapN { (leftExpr, rightExpr) =>
                        lowerBooleanCompare(
                          domain,
                          leftExpr,
                          CompareRel.Eq,
                          rightExpr
                        )
                      }
                    case None =>
                      fallbackApp
                  }
                case _ =>
                  fallbackApp
              }
          }
        case TypedExpr.Loop(args, body, _) =>
          val avoid: Set[Bindable] =
            TypedExpr.allVarsSet(body :: args.toList.map(_._2)) ++
              slots.names
          val loopName = freshSyntheticNames("loop", 1, avoid).head
          val loopArgs = args.map { case (n, arg) =>
            (n, arg.getType)
          }
          val loopType = Type.Fun(loopArgs.map(_._2), body.getType)
          val body1 =
            recurToSelfCall(loopName, loopType, body, inNestedLoop = false)
          (
            loop(body1, slots.shadow(args.iterator.map(_._1).toList)),
            args.traverse { case (_, init) => loop(init, slots) }
          ).flatMapN { (bodyExpr, initVals) =>
            buildLoop(loopName, loopArgs.map(_._1), initVals, bodyExpr)
          }
        case TypedExpr.Let(a, e, in, RecursionKind.Recursive, _) =>
          val slotsIn = slots.shadow(a :: Nil)
          (
            loopLetVal(a, e, RecursionKind.Recursive, slotsIn.unname),
            loop(in, slotsIn)
          )
            .mapN(Let(a, _, _))
        case let @ TypedExpr.Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          // each right-hand side is in the scope of the lets before it
          val slotsAt =
            lets.scanLeft(slots) { case (slotsHere, (arg, _, _)) =>
              slotsHere.shadow(arg :: Nil)
            }
          val bindsF = lets.zip(slotsAt).traverse { case ((arg, rhs, _), slotsHere) =>
            loopLetVal(arg, rhs, RecursionKind.NonRecursive, slotsHere.unname)
              .map(v => (arg, v))
          }
          (bindsF, loop(tail, slotsAt.last)).flatMapN { (binds, tailExpr) =>
            binds.reverse.foldLeftM(tailExpr) { case (acc, (arg, value)) =>
              maybeLowerComparisonObservationLet(Right(arg), value, acc)
                .getOrElse(Monad[F].pure(Let(arg, value, acc)))
            }
          }
        case TypedExpr.Recur(_, _, _) =>
          // Loops should be lowered from TypedExpr.Loop and not escape raw Recur nodes.
          sys.error(
            s"unreachable raw recur in Matchless lowering: ${te.repr.render(80)}"
          )
        case TypedExpr.Literal(lit, _, _)      => Monad[F].pure(Literal(lit))
        case TypedExpr.Match(arg, branches, _) =>
          (
            loop(arg, slots.unname),
            branches.traverse { branch =>
              // the guard is in the scope of the branch pattern, and an inner
              // guard and the body also in the scope of a guard pattern
              val slotsPat = slots.shadow(branch.pattern.names).unname
              val slotsBody = slots.shadow(branch.allBindings).unname
              val loweredGuardF =
                branch.guardNode match {
                  case None =>
                    Monad[F].pure(None)
                  case Some(TypedExpr.BoolGuard(guardExpr)) =>
                    loop(guardExpr, slotsPat).map(guard =>
                      Some(BoolMatchBranchGuard(guard))
                    )
                  case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
                    (
                      loop(argExpr, slotsPat),
                      guardOpt.traverse(loop(_, slotsBody))
                    ).flatMapN { (argExpr1, guardOpt1) =>
                      val pattern1 = resolvePattern(pattern)
                      if (pattern1.names.isEmpty)
                        bindingFreeMatchGuardExpr(argExpr1, pattern1, guardOpt1)
                          .map {
                            case Some(guardExpr) =>
                              Some(BoolMatchBranchGuard(guardExpr))
                            case None            =>
                              Some(
                                ScopedMatchBranchGuard(argExpr1, pattern1, guardOpt1)
                              )
                          }
                      else
                        Monad[F].pure(
                          Some(ScopedMatchBranchGuard(argExpr1, pattern1, guardOpt1))
                        )
                    }
                }

              (loweredGuardF, loop(branch.expr, slotsBody)).mapN {
                (guard, te) =>
                  MatchBranch(resolvePattern(branch.pattern), guard, te)
              }
            }
          ).flatMapN { (a, b) => matchExpr(a, makeAnon, b) }
      })

    /*
     * A simple pattern is either:
     * 1. one that has no binding what-so-ever
     * 2. a total binding to a given name
     * 3. or we return None indicating not one of these
     */
    def maybeSimple(
        p: Pat
    ): Option[Either[Bindable, Unit]] =
      p match {
        case Pattern.WildCard   => Some(Right(()))
        case Pattern.Literal(_) =>
          // Literals are never total
          None
        case Pattern.Var(v)      => Some(Left(v))
        case Pattern.Named(v, p) =>
          maybeSimple(p) match {
            case Some(Right(_)) => Some(Left(v))
            case _              => None
          }
        case Pattern.StrPat(s) =>
          s match {
            case NonEmptyList(Pattern.StrPart.WildStr, Nil) => Some(Right(()))
            case NonEmptyList(Pattern.StrPart.NamedStr(n), Nil) => Some(Left(n))
            case _                                              => None
          }
        case Pattern.ListPat(l) =>
          l match {
            case Pattern.ListPart.WildList :: Nil     => Some(Right(()))
            case Pattern.ListPart.NamedList(n) :: Nil => Some(Left(n))
            case _                                    => None
          }
        case Pattern.Annotation(p, _)          => maybeSimple(p)
        case Pattern.PositionalStruct(rc, ps) =>
          // Only branch-free structs with no inner names are simple
          rc.repr match {
            case DataRepr.Struct(_) =>
              ps.traverse(maybeSimple).flatMap { inners =>
                if (inners.forall(_ == Right(()))) Some(Right(()))
                else None
              }
            case _ => None
          }
        case Pattern.Union(h, t) =>
          (h :: t.toList).traverse(maybeSimple).flatMap { inners =>
            if (inners.forall(_ == Right(()))) Some(Right(()))
            else None
          }
      }

    case class ListSearchSegment(
        glob: Pattern.ListPart.Glob,
        items: NonEmptyList[Pat]
    )

    case class ListSearchPlan(
        segments: NonEmptyList[ListSearchSegment],
        trailingGlob: Option[Pattern.ListPart.Glob]
    )

    case class SearchLoopState(runMut: LocalAnonMut, resMut: LocalAnonMut)

    // This is only called from the sole caller below after both
    // exactMiddleItems(right) and exactTrailingItems(right) fail.
    // That means right contains at least one interior glob, which rules out
    // one-segment shapes like [items..., trailingGlob]. So the resulting plan
    // always has at least two exact segments.
    def buildListSearchPlan(
        glob: Pattern.ListPart.Glob,
        right: NonEmptyList[Pattern.ListPart[Pat]]
    ): ListSearchPlan = {
      var currentGlob: Pattern.ListPart.Glob = glob
      var currentItemsRev: List[Pat] = Nil
      var segmentsRev: List[ListSearchSegment] = Nil

      right.toList.foreach {
        case Pattern.ListPart.Item(p) =>
          currentItemsRev = p :: currentItemsRev
        case nextGlob: Pattern.ListPart.Glob =>
          val currentItems =
            NonEmptyList.fromList(currentItemsRev.reverse).getOrElse {
              throw new IllegalStateException(
                s"expected exact items before trailing glob in list search pattern: $right"
              )
            }
          segmentsRev = ListSearchSegment(currentGlob, currentItems) :: segmentsRev
          currentGlob = nextGlob
          currentItemsRev = Nil
      }

      val trailingGlob =
        NonEmptyList.fromList(currentItemsRev.reverse) match {
          case Some(lastItems) =>
            segmentsRev = ListSearchSegment(currentGlob, lastItems) :: segmentsRev
            None
          case None            =>
            Some(currentGlob)
        }

      ListSearchPlan(
        NonEmptyList.fromListUnsafe(segmentsRev.reverse),
        trailingGlob
      )
    }

    def exactTrailingItems(
        right: NonEmptyList[Pattern.ListPart[Pat]]
    ): Option[NonEmptyList[Pat]] =
      right.traverse {
        case Pattern.ListPart.Item(p) => Some(p)
        case _: Pattern.ListPart.Glob => None
      }

    def exactMiddleItems(
        right: NonEmptyList[Pattern.ListPart[Pat]]
    ): Option[
      (
          NonEmptyList[Pat],
          Pattern.ListPart.Glob
      )
    ] =
      right.toList match {
        case init :+ (glob: Pattern.ListPart.Glob) =>
          init
            .traverse {
              case Pattern.ListPart.Item(p) => Some(p)
              case _: Pattern.ListPart.Glob => None
            }
            .flatMap { items =>
              NonEmptyList.fromList(items).map((_, glob))
            }
        case _ =>
          None
      }

    def prepareLeftGlob(
        glob: Pattern.ListPart.Glob
    ): F[Option[(LocalAnonMut, Bindable)]] =
      glob match {
        case Pattern.ListPart.WildList =>
          Monad[F].pure(None)
        case Pattern.ListPart.NamedList(ln) =>
          makeAnon.map(nm => Some((LocalAnonMut(nm), ln)))
      }

    def advanceListBy(
        lead: LocalAnonMut,
        ok: LocalAnonMut,
        steps: Int,
        onSuccess: Expr[B]
    ): Expr[B] =
      if (steps <= 0) onSuccess
      else {
        val next = advanceListBy(lead, ok, steps - 1, onSuccess)
        If(
          ListExpr.notNil(lead),
          setAll((lead, ListExpr.tail(lead)) :: Nil, next),
          setAll((ok, FalseExpr) :: Nil, UnitExpr)
        )
      }

    // Position lag at the unique suffix start for a fixed-width trailing
    // pattern. This avoids re-checking the exact suffix at every tail.
    def positionTrailingExactItems(
        lag: LocalAnonMut,
        lead: LocalAnonMut,
        ok: LocalAnonMut,
        init: CheapExpr[B],
        suffixLen: Int,
        leftAcc: Option[LocalAnonMut]
    ): F[BoolExpr[B]] =
      makeAnon.map { loopResNm =>
        val loopRes = LocalAnon(loopResNm)
        val initSets =
          (lag, init) ::
            (lead, init) ::
            (ok, TrueExpr) ::
            leftAcc.toList.map { left =>
              (left, ListExpr.Nil)
            }
        val shiftUpdates =
          leftAcc.toList.map { left =>
            (left, ListExpr.cons(ListExpr.head(lag), left))
          } ::: (
            (lead, ListExpr.tail(lead)) ::
              (lag, ListExpr.tail(lag)) ::
              Nil
          )
        val shiftLoop =
          WhileExpr(
            ListExpr.notNil(lead),
            setAll(shiftUpdates, UnitExpr),
            ok
          )
        val positioned =
          setAll(
            initSets,
            advanceListBy(lead, ok, suffixLen, shiftLoop)
          )

        LetBool(Left(loopRes), positioned, isTrueExpr(ok))
      }

    def matchFixedListWindowItems(
        itemMuts: NonEmptyList[LocalAnonMut],
        exactItems: NonEmptyList[Pat]
    ): F[UnionMatch] =
      itemMuts.zip(exactItems).traverse { case (itemMut, pat) =>
        doesMatch(ListExpr.head(itemMut), pat, false, None, None)
      }.map { matchLists =>
        product(matchLists) { case ((l1, o1, b1), (l2, o2, b2)) =>
          (l1 ::: l2, o1 && o2, b1 ::: b2)
        }
      }

    def initializeFixedListWindow(
        init: CheapExpr[B],
        itemMuts: List[LocalAnonMut],
        leadMut: LocalAnonMut,
        runMut: LocalAnonMut,
        leftAcc: Option[LocalAnonMut],
        onFailure: Expr[B],
        onSuccess: Expr[B]
    ): Expr[B] = {
      def assignWindow(
          current: CheapExpr[B],
          remaining: List[LocalAnonMut]
      ): Expr[B] =
        remaining match {
          case Nil =>
            setAll((leadMut, current) :: Nil, onSuccess)
          case itemMut :: tail =>
            If(
              ListExpr.notNil(current),
              setAll((itemMut, current) :: Nil, assignWindow(ListExpr.tail(current), tail)),
              setAll((runMut, FalseExpr) :: Nil, onFailure)
            )
        }

      val initSets =
        (runMut, TrueExpr) ::
          leftAcc.toList.map { left =>
            (left, ListExpr.Nil)
          }

      setAll(initSets, assignWindow(init, itemMuts))
    }

    def shiftFixedListWindow(
        itemMuts: NonEmptyList[LocalAnonMut],
        leadMut: LocalAnonMut,
        leftAcc: Option[LocalAnonMut]
    ): Expr[B] = {
      val window = itemMuts.toList
      val lastMut = window.last
      val shiftItems =
        window.zip(window.drop(1)).map { case (current, next) =>
          (current, next: Expr[B])
        }
      val shiftUpdates =
        leftAcc.toList.map { left =>
          (left, ListExpr.cons(ListExpr.head(itemMuts.head), left))
        } ::: shiftItems ::: (
          (lastMut, leadMut: Expr[B]) ::
            (leadMut, ListExpr.tail(leadMut)) ::
            Nil
        )

      setAll(shiftUpdates, UnitExpr)
    }

    def matchedExpr(state: SearchLoopState): Expr[B] =
      setAll(
        (state.runMut, FalseExpr) ::
          (state.resMut, TrueExpr) ::
          Nil,
        UnitExpr
      )

    def stopFailExpr(state: SearchLoopState): Expr[B] =
      setAll((state.runMut, FalseExpr) :: Nil, UnitExpr)

    def continueExpr(
        state: SearchLoopState,
        itemMuts: NonEmptyList[LocalAnonMut],
        leadMut: LocalAnonMut,
        leftAcc: Option[LocalAnonMut]
    ): Expr[B] =
      If(
        ListExpr.notNil(leadMut),
        shiftFixedListWindow(itemMuts, leadMut, leftAcc),
        stopFailExpr(state)
      )

    def searchFixedListWindow(
        arg: CheapExpr[B],
        itemMuts: NonEmptyList[LocalAnonMut],
        leadMut: LocalAnonMut,
        check: BoolExpr[B],
        leftAcc: Option[LocalAnonMut]
    ): F[BoolExpr[B]] =
      (
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnon(_))
      ).mapN { (runMut, resMut, loopRes) =>
        val onNoCandidate = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
        val onMatch =
          setAll(
            (runMut, FalseExpr) ::
              (resMut, TrueExpr) ::
              Nil,
            UnitExpr
          )
        val onMiss =
          If(
            ListExpr.notNil(leadMut),
            shiftFixedListWindow(itemMuts, leadMut, leftAcc),
            onNoCandidate
          )
        val effect = If(check, onMatch, onMiss)
        val searchLoop =
          initializeFixedListWindow(
            arg,
            itemMuts.toList,
            leadMut,
            runMut,
            leftAcc,
            resMut,
            WhileExpr(isTrueExpr(runMut), effect, resMut)
          )
        val initSets =
          (resMut, FalseExpr) :: Nil

        LetMutBool(
          runMut :: resMut :: Nil,
          LetBool(Left(loopRes), setAll(initSets, searchLoop), isTrueExpr(loopRes))
        )
      }

    def searchFixedListWindowEarlyStop(
        arg: CheapExpr[B],
        itemMuts: NonEmptyList[LocalAnonMut],
        leadMut: LocalAnonMut,
        exactCheck: BoolExpr[B],
        pureCheck: BoolExpr[B],
        leftAcc: Option[LocalAnonMut]
    ): F[BoolExpr[B]] =
      (
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnon(_))
      ).mapN { (runMut, resMut, loopRes) =>
        val state = SearchLoopState(runMut, resMut)
        val effect =
          If(
            exactCheck,
            // the rest starts with a glob, so if it misses here it misses
            // at every later position too
            If(pureCheck, matchedExpr(state), stopFailExpr(state)),
            continueExpr(state, itemMuts, leadMut, leftAcc)
          )
        val searchLoop =
          initializeFixedListWindow(
            arg,
            itemMuts.toList,
            leadMut,
            runMut,
            leftAcc,
            resMut,
            WhileExpr(isTrueExpr(runMut), effect, resMut)
          )
        val initSets =
          (resMut, FalseExpr) :: Nil

        LetMutBool(
          runMut :: resMut :: Nil,
          LetBool(Left(loopRes), setAll(initSets, searchLoop), isTrueExpr(loopRes))
        )
      }

    def exactMiddleListSearch(
        arg: CheapExpr[B],
        leftGlob: Pattern.ListPart.Glob,
        middleItems: NonEmptyList[Pat],
        rightGlob: Pattern.ListPart.Glob,
        onMatch: Option[CandidateGuard]
    ): F[UnionMatch] = {
      val leftF = prepareLeftGlob(leftGlob)
      (
        leftF,
        middleItems.traverse(_ => makeAnon.map(LocalAnonMut(_))),
        makeAnon.map(LocalAnonMut(_))
      ).tupled.flatMap { case (optAnonLeft, itemMuts, leadMut) =>
        matchFixedListWindowItems(itemMuts, middleItems)
          .flatMap { cases =>
            cases.traverse { case (preLet, expr, binds) =>
              val letTail =
                optAnonLeft.map(_._1).toList ::: (leadMut :: itemMuts.toList) ::: preLet
              val leftBind =
                optAnonLeft.map { case (anonLeft, ln) =>
                  (
                    ln,
                    applyArgs(
                      reverseFn(from),
                      NonEmptyList.one(anonLeft)
                    )
                  )
                }
              val rightBind =
                rightGlob match {
                  case Pattern.ListPart.WildList =>
                    Nil
                  case Pattern.ListPart.NamedList(ln) =>
                    (ln, leadMut: Expr[B]) :: Nil
                }
              val allBinds = leftBind.toList ::: binds ::: rightBind

              // the window is checked at each position in turn, so a
              // continuation that fails moves the window on
              onMatch
                .fold(Monad[F].pure(expr))(_(allBinds).map(expr && _))
                .flatMap { check =>
                  searchFixedListWindow(
                    arg,
                    itemMuts,
                    leadMut,
                    check,
                    optAnonLeft.map(_._1)
                  ).map { search =>
                    (letTail, search, allBinds)
                  }
                }
            }
          }
      }
    }

    def exactTrailingListSearch(
        arg: CheapExpr[B],
        glob: Pattern.ListPart.Glob,
        exactItems: NonEmptyList[Pat]
    ): F[UnionMatch] = {
      val exactPat = Pattern.ListPat(exactItems.toList.map(Pattern.ListPart.Item(_)))
      val leftF = prepareLeftGlob(glob)
      val anon = makeAnon.map(LocalAnonMut(_))

      for {
        optAnonLeft <- leftF
        lagMut <- anon
        leadMut <- anon
        okMut <- anon
        positioned <- positionTrailingExactItems(
          lagMut,
          leadMut,
          okMut,
          arg,
          exactItems.length,
          optAnonLeft.map(_._1)
        )
        cases <- doesMatch(lagMut, exactPat, false, None, None)
      } yield {
        cases.map { case (preLet, expr, binds) =>
          val searchLets =
            optAnonLeft.map(_._1).toList ::: (okMut :: leadMut :: lagMut :: Nil)
          val letTail = searchLets ::: preLet
          val resBind =
            optAnonLeft match {
              case Some((anonLeft, ln)) =>
                val revList =
                  applyArgs(
                    reverseFn(from),
                    NonEmptyList.one(anonLeft)
                  )
                (ln, revList) :: binds
              case None =>
                binds
            }

          (letTail, positioned && expr, resBind)
        }
        }
      }

    def compileLastListSearchSegment(
        arg: CheapExpr[B],
        segment: ListSearchSegment,
        trailingGlob: Option[Pattern.ListPart.Glob]
    ): F[UnionMatch] =
      trailingGlob match {
        case Some(rightGlob) =>
          exactMiddleListSearch(
            arg,
            segment.glob,
            segment.items,
            rightGlob,
            None
          )
        case None            =>
          exactTrailingListSearch(arg, segment.glob, segment.items)
      }

    def compileLeadingListSearchSegment(
        arg: CheapExpr[B],
        segment: ListSearchSegment,
        restPlan: ListSearchPlan
    ): F[UnionMatch] = {
      val leftF = prepareLeftGlob(segment.glob)
      (
        leftF,
        segment.items.traverse(_ => makeAnon.map(LocalAnonMut(_))),
        makeAnon.map(LocalAnonMut(_))
      ).flatMapN { (optAnonLeft, itemMuts, leadMut) =>
        matchFixedListWindowItems(itemMuts, segment.items).flatMap { exactCases =>
          compilePureListSearchPlan(leadMut, restPlan).flatMap { restCases =>
            val casePairs =
              for {
                exactCase <- exactCases
                restCase <- restCases
              } yield (exactCase, restCase)

            casePairs
              .traverse {
                case (
                      (exactPreLet, exactExpr, exactBinds),
                      (restPreLet, restExpr, restBinds)
                    ) =>
                  val letTail =
                    optAnonLeft.map(_._1).toList ::: (leadMut :: itemMuts.toList) ::: exactPreLet ::: restPreLet
                  val leftBind =
                    optAnonLeft.map { case (anonLeft, ln) =>
                      (
                        ln,
                        applyArgs(
                          reverseFn(from),
                          NonEmptyList.one(anonLeft)
                        )
                      )
                    }
                  val allBinds = leftBind.toList ::: exactBinds ::: restBinds

                  searchFixedListWindowEarlyStop(
                    arg,
                    itemMuts,
                    leadMut,
                    exactExpr,
                    restExpr,
                    optAnonLeft.map(_._1)
                  ).map { search =>
                    (letTail, search, allBinds)
                  }
              }
          }
        }
      }
    }

    def compilePureListSearchPlan(
        arg: CheapExpr[B],
        plan: ListSearchPlan
    ): F[UnionMatch] =
      Defer[F].defer(plan.segments match {
        case NonEmptyList(segment, Nil) =>
          compileLastListSearchSegment(arg, segment, plan.trailingGlob)
        case NonEmptyList(segment, next :: tail) =>
          compileLeadingListSearchSegment(
            arg,
            segment,
            ListSearchPlan(NonEmptyList(next, tail), plan.trailingGlob)
          )
      })

    case class InlinedStructRoot(fields: Vector[CheapExpr[B]]) {
      def toExpr: Expr[B] =
        applyArgs(
          MakeStruct(fields.length),
          NonEmptyList.fromListUnsafe(fields.toList)
        )

      def field(idx: Int, size: Int): CheapExpr[B] = {
        require((size == fields.length) && (idx >= 0) && (idx < size))
        fields(idx)
      }
    }

    // `rebound` holds the names the match's patterns bind. A field that reads
    // one is bound to an anonymous local first, so the bindings, which are
    // made in sequence, cannot capture it: in `match (0, y): case (y, b)`, b
    // is the outer y.
    def prepareInlinedStructRoot(
        arg: Expr[B],
        rebound: Set[Bindable]
    ): F[Option[(List[(LocalAnon, Expr[B])], InlinedStructRoot)]] =
      arg match {
        case App(MakeStruct(arity), args) if args.length == arity =>
          args.toList
            .foldLeftM(
              (List.empty[(LocalAnon, Expr[B])], List.empty[CheapExpr[B]])
            ) { case ((letsRev, fieldsRev), item) =>
              item match {
                case ch: CheapExpr[B]
                    if !rebound.exists(Expr.referencesBindable(ch, _)) =>
                  Monad[F].pure((letsRev, ch :: fieldsRev))
                case expr =>
                  makeAnon.map { nm =>
                    val local = LocalAnon(nm)
                    ((local, expr) :: letsRev, local :: fieldsRev)
                  }
              }
            }
            .map { case (letsRev, fieldsRev) =>
              Some(
                (
                  letsRev.reverse,
                  InlinedStructRoot(fieldsRev.reverse.toVector)
                )
              )
            }
        case _ =>
          Monad[F].pure(None)
      }

    def bindOccurrenceValue(
        occ: CheapExpr[B],
        inlined: Option[InlinedStructRoot]
    ): Expr[B] =
      inlined match {
        case Some(root) => root.toExpr
        case None       => occ
      }

    def projectStructOccurrence(
        occ: CheapExpr[B],
        idx: Int,
        size: Int,
        inlined: Option[InlinedStructRoot]
    ): CheapExpr[B] =
      inlined match {
        case Some(root) => root.field(idx, size)
        case None       => GetStructElement(occ, idx, size)
      }

    def rootInlinedForOcc(
        occ: CheapExpr[B],
        rootOcc: CheapExpr[B],
        inlinedRoot: Option[InlinedStructRoot]
    ): Option[InlinedStructRoot] =
      inlinedRoot.filter(_ => occ.equals(rootOcc))

    // return the check expression for the check we need to do, and the list of bindings
    // if must match is true, we know that the pattern must match, so we can potentially remove some checks
    def doesMatch(
        arg: CheapExpr[B],
        pat: Pat,
        mustMatch: Boolean,
        rootInlined: Option[InlinedStructRoot],
        candidateGuard: Option[CandidateGuard]
    ): F[UnionMatch] = Defer[F].defer {
      def finish(result: F[UnionMatch]): F[UnionMatch] =
        result.flatMap(applyCandidateGuardToUnionMatch(_, candidateGuard))

      if (needsBacktracking(pat, candidateGuard.isDefined))
        backtrackingMatch(arg, pat, rootInlined, candidateGuard, _ => true)
      else pat match {
        case Pattern.WildCard =>
          // this is a total pattern
          finish(Monad[F].pure(wildMatch))
        case Pattern.Literal(lit) =>
          val cond =
            if (mustMatch) TrueConst
            else CompareLit(arg, CompareRel.Eq, lit)
          finish(Monad[F].pure(NonEmptyList((Nil, cond, Nil), Nil)))
        case Pattern.Var(v) =>
          finish(Monad[F].pure(
            NonEmptyList(
              (Nil, TrueConst, (v, bindOccurrenceValue(arg, rootInlined)) :: Nil),
              Nil
            )
          ))
        case Pattern.Named(v, p) =>
          finish(doesMatch(arg, p, mustMatch, rootInlined, None).map(_.map {
            case (l0, cond, bs) =>
              (l0, cond, (v, bindOccurrenceValue(arg, rootInlined)) :: bs)
          }))
        case strPat @ Pattern.StrPat(items) =>
          strPat.simplify match {
            case Some(simpler) =>
              doesMatch(arg, simpler, mustMatch, rootInlined, candidateGuard)
            case None          =>
              val sbinds: List[Bindable] =
                items.toList
                  .collect {
                    // that each name is distinct
                    // should be checked in the SourceConverter/TotalityChecking code
                    case Pattern.StrPart.NamedStr(n)  => n
                    case Pattern.StrPart.NamedChar(n) => n
                  }

              val pat = items.toList.map {
                case Pattern.StrPart.NamedStr(_)  => StrPart.IndexStr
                case Pattern.StrPart.NamedChar(_) => StrPart.IndexChar
                case Pattern.StrPart.WildStr      => StrPart.WildStr
                case Pattern.StrPart.WildChar     => StrPart.WildChar
                case Pattern.StrPart.LitStr(s)    => StrPart.LitStr(s)
              }

              for {
                binds <- sbinds.traverse { b =>
                  makeAnon.map(LocalAnonMut(_)).map((b, _))
                }
                ms = binds.map(_._2)
                cond <- StringMatcher(
                  arg,
                  pat,
                  ms.toIndexedSeq,
                  0,
                  mustMatch,
                  candidateGuard.map(_(binds)),
                  makeAnon,
                  from,
                  variantOf
                )
              } yield NonEmptyList.one((ms, cond, binds))
          }
        case lp @ Pattern.ListPat(_) =>
          Pattern.ListPat.toPositionalStruct(lp, emptyListCons, nonEmptyListCons) match {
            case Right(p) =>
              // rootInlined = None: list patterns match enum constructors, not root structs.
              doesMatch(arg, p, mustMatch, None, candidateGuard)
            case Left(
                  (glob, right @ NonEmptyList(Pattern.ListPart.Item(_), _))
                ) =>
              exactMiddleItems(right) match {
                case Some((middleItems, rightGlob)) =>
                  finish(exactMiddleListSearch(arg, glob, middleItems, rightGlob, None))
                case None =>
                  exactTrailingItems(right) match {
                    case Some(exactItems) =>
                      finish(exactTrailingListSearch(arg, glob, exactItems))
                    case None             =>
                      finish(compilePureListSearchPlan(arg, buildListSearchPlan(glob, right)))
                  }
              }
            case Left(
                  (glob, right @ NonEmptyList(_: Pattern.ListPart.Glob, _))
                ) =>
              // we search on the right side, so the left will match nothing
              // this should be banned by SourceConverter/TotalityChecker because
              // it is confusing, but it can be handled

              // $COVERAGE-OFF$
              glob match {
                case Pattern.ListPart.WildList =>
                  // no binding on the let
                  doesMatch(
                    arg,
                    Pattern.ListPat(right.toList),
                    mustMatch,
                    None,
                    candidateGuard
                  )
                case Pattern.ListPart.NamedList(ln) =>
                  // bind empty to ln
                  finish(
                    doesMatch(
                      arg,
                      Pattern.ListPat(right.toList),
                      mustMatch,
                      None,
                      None
                    ).map { nel =>
                      nel.map { case (preLet, expr, binds) =>
                        (preLet, expr, (ln, ListExpr.Nil) :: binds)
                      }
                    }
                  )
              }
            // $COVERAGE-ON$
          }

        case Pattern.Annotation(p, _) =>
          // we discard types at this point
          doesMatch(arg, p, mustMatch, rootInlined, candidateGuard)
        case Pattern.PositionalStruct(rc, params) =>
          // we assume the patterns have already been optimized
          // so that useless total patterns have been replaced with _
          type Locals = Chain[(LocalAnonMut, Expr[B])]
          def asStruct(
              getter: Int => CheapExpr[B]
          ): WriterT[F, Locals, UnionMatch] = {
            // we have an and of a series of ors:
            // (m1 + m2 + m3) * (m4 + m5 + m6) ... =
            // we need to multiply them all out into a single set of ors
            def operate(
                pat: Pat,
                idx: Int
            ): WriterT[F, Locals, UnionMatch] =
              maybeSimple(pat) match {
                case Some(Right(())) =>
                  // this is a total match
                  WriterT.value(wildMatch)
                case Some(Left(v)) =>
                  // this is just an alias
                  WriterT.value(
                    NonEmptyList((Nil, TrueConst, (v, getter(idx)) :: Nil), Nil)
                  )
                case None =>
                  // we make an anonymous variable and write to that:
                  for {
                    nm <- WriterT.valueT[F, Locals, Long](makeAnon)
                    lam = LocalAnonMut(nm)
                    um <- WriterT.valueT[F, Locals, UnionMatch](
                      doesMatch(lam, pat, mustMatch, None, None)
                    )
                    // if this is a total match, we don't need to do the getter at all
                    chain =
                      if (isWildMatch(um)) Chain.empty
                      else Chain.one((lam, getter(idx)))
                    _ <- WriterT.tell[F, Locals](chain)
                  } yield um
              }

            val ands: WriterT[F, Locals, List[UnionMatch]] =
              params.zipWithIndex
                .traverse { case (pati, i) => operate(pati, i) }

            ands.map(NonEmptyList.fromList(_) match {
              case None      => wildMatch
              case Some(nel) =>
                product(nel) { case ((l1, o1, b1), (l2, o2, b2)) =>
                  (l1 ::: l2, o1 && o2, b1 ::: b2)
                }
            })
          }

          def forStruct(size: Int) =
            asStruct(pos =>
              projectStructOccurrence(arg, pos, size, rootInlined)
            ).run
              .map { case (anons, ums) =>
                ums.map { case (pre, cond, bind) =>
                  val pre1 = anons.foldLeft(pre) { case (pre, (a, _)) =>
                    a :: pre
                  }
                  // we have to set these variables before we can evaluate the condition
                  val cond1 = anons.foldLeft(cond) { case (c, (a, e)) =>
                    SetMut(a, e) && c
                  }
                  (pre1, cond1, bind)
                }
              }

          rc.repr match {
            case DataRepr.Struct(size)        => finish(forStruct(size))
            case DataRepr.Enum(vidx, size, f) =>
              // if we match the variant, then treat it as a struct
              val cv: BoolExpr[B] =
                if (mustMatch) TrueConst
                else CheckVariant(arg, vidx, size, f)
              asStruct(pos => GetEnumElement(arg, vidx, pos, size, f)).run
                .map { case (anons, ums) =>
                  if (isWildMatch(ums)) {
                    // we just need to check the variant
                    assert(
                      anons.isEmpty,
                      "anons must by construction always be empty on wildMatch"
                    )
                    NonEmptyList((Nil, cv, Nil), Nil)
                  } else {
                    // now we need to set up the binds if the variant is right
                    val cond1 = anons.foldLeft(cv) {
                      case (c, (mut, expr)) =>
                        c && SetMut(mut, expr)
                    }

                    ums.map { case (pre, cond, b) =>
                      val pre1 = anons.foldLeft(pre) {
                        case (pre, (mut, _)) => mut :: pre
                      }
                      (pre1, cond1 && cond, b)
                    }
                  }
                }
                .flatMap(applyCandidateGuardToUnionMatch(_, candidateGuard))
            case DataRepr.ZeroNat =>
              val cv: BoolExpr[B] =
                if (mustMatch) TrueConst
                else EqualsNat(arg, DataRepr.ZeroNat)
              finish(Monad[F].pure(NonEmptyList((Nil, cv, Nil), Nil)))
            case DataRepr.SuccNat =>
              params match {
                case single :: Nil =>
                  // if we match, we recur on the inner pattern and prev of current
                  val check =
                    if (mustMatch) TrueConst
                    else EqualsNat(arg, DataRepr.SuccNat)

                  val ignoreInner = single match {
                    case Pattern.WildCard => true
                    case _                => false
                  }

                  if (!ignoreInner) {
                    (
                      for {
                        nm <- makeAnon
                        loc = LocalAnonMut(nm)
                        prev = PrevNat(arg)
                        // rootInlined = None: we match the predecessor occurrence, not the root.
                        rest <- doesMatch(loc, single, mustMatch, None, None)
                      } yield rest.map { case (preLets, cond, res) =>
                        (
                          loc :: preLets,
                          check && SetMut(loc, prev) && cond,
                          res
                        )
                      }
                    ).flatMap(
                      applyCandidateGuardToUnionMatch(_, candidateGuard)
                    )
                  } else {
                    // we don't need to bind the prev
                    finish(Monad[F].pure(wildMatch.map {
                      case (preLets, cond, res) =>
                        (
                          preLets,
                          check && cond,
                          res
                        )
                    }))
                  }
                case other =>
                  // resolveCons has checked that SuccNat has one param
                  // $COVERAGE-OFF$
                  throw new IllegalStateException(
                    s"expected typechecked Nat to only have one param, found: $other in $pat"
                  )
                // $COVERAGE-ON$
              }
          }
        case Pattern.Union(h, ts) =>
          // note this list is exactly as long as h :: ts
          val unionMustMatch = NonEmptyList.fromListUnsafe(
            List.fill(ts.size)(false) ::: mustMatch :: Nil
          )
          ((h :: ts)
            .zip(unionMustMatch))
            .traverse { case (p, mm) =>
              doesMatch(arg, p, mm, rootInlined, None)
            }
            .map { nene =>
              val nel = nene.flatten
              // at the first total match, we can stop
              stopAt(nel) {
                case (_, TrueConst, _) => true
                case _                 => false
              }
            }
            .flatMap(applyCandidateGuardToUnionMatch(_, candidateGuard))
      }
    }

    // The number of unions in `p`, counting unions inside union arms.
    def unionCount(p: Pat): Int =
      p match {
        case Pattern.Union(h, t)             => 1 + (h :: t).toList.iterator.map(unionCount).sum
        case Pattern.Named(_, inner)         => unionCount(inner)
        case Pattern.Annotation(inner, _)    => unionCount(inner)
        case Pattern.PositionalStruct(_, ps) => ps.iterator.map(unionCount).sum
        case Pattern.ListPat(parts)          =>
          parts.iterator.map {
            case Pattern.ListPart.Item(item) => unionCount(item)
            case _: Pattern.ListPart.Glob    => 0
          }.sum
        case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
            Pattern.StrPat(_) =>
          0
      }

    // Whether doesMatch lowers `pat` with backtrackingMatch: a guard on a
    // pattern with more than one match must be able to reject one and try
    // the next, and so must the arms of a union in a list search (below).
    def needsBacktracking(pat: Pat, guarded: Boolean): Boolean =
      if (guarded) pat.hasChoice
      else hasUnionInListSearch(pat)

    // A list search with two or more globs tries each position of its items
    // before the arms of a union in them: `[*pre, (2 | 1), *_]` on [1, 2]
    // binds pre = []. The window searches above try one arm combination at
    // all positions before the next, so such a pattern backtracks instead.
    def hasUnionInListSearch(p: Pat): Boolean =
      p match {
        case Pattern.Union(h, t)             => (h :: t).exists(hasUnionInListSearch)
        case Pattern.Named(_, inner)         => hasUnionInListSearch(inner)
        case Pattern.Annotation(inner, _)    => hasUnionInListSearch(inner)
        case Pattern.PositionalStruct(_, ps) => ps.exists(hasUnionInListSearch)
        case Pattern.ListPat(parts)          =>
          val items = parts.collect { case Pattern.ListPart.Item(item) => item }
          val globs = parts.count {
            case _: Pattern.ListPart.Glob => true
            case Pattern.ListPart.Item(_) => false
          }
          ((globs > 1) && items.exists(_.hasUnion)) ||
          items.exists(hasUnionInListSearch)
        case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
            Pattern.StrPat(_) =>
          false
      }

    // Match `pat` by backtracking (see doesMatchK): one alternative whose
    // condition is true for the first match, in Bosatsu's order, that the
    // guard accepts, with the names `keep` selects in mutable locals set to
    // that match's values. The guard sees every name.
    def backtrackingMatch(
        arg: CheapExpr[B],
        pat: Pat,
        rootInlined: Option[InlinedStructRoot],
        candidateGuard: Option[CandidateGuard],
        keep: Bindable => Boolean
    ): F[UnionMatch] =
      pat.names
        .filter(keep)
        .traverse(name => makeAnon.map(id => (name, LocalAnonMut(id))))
        .flatMap { binderMuts =>
          val mutByName = binderMuts.toMap
          doesMatchK(
            arg,
            pat,
            rootInlined,
            { binds =>
              // the guard reads only the binds it needs, and only an
              // accepted match pays for the rest
              val setBinders =
                binds.foldRight(TrueConst: BoolExpr[B]) { case ((name, expr), acc) =>
                  mutByName.get(name) match {
                    case Some(mut) => SetMut(mut, expr) && acc
                    case None      => acc
                  }
                }
              candidateGuard match {
                case Some(guardFn) => guardFn(binds).map(_ && setBinders)
                case None          => Monad[F].pure(setBinders)
              }
            }
          ).map { cond =>
            NonEmptyList.one(
              (
                binderMuts.map(_._2),
                cond,
                binderMuts.map { case (name, mut) => (name, mut: Expr[B]) }
              )
            )
          }
        }

    // True when some match of `pat` against `arg` makes `onMatch` true for
    // that match's bindings, trying matches in Bosatsu's order and stopping
    // at the first that does. A list search tries each split of its leading
    // glob, shortest first, a string search each decomposition, left-biased,
    // a union each arm in turn, and a struct varies its last field fastest.
    // So when `onMatch` checks a guard, a failed guard moves on to the next
    // match, as in `xs matches [*_, x, *_] if pred(x)`.
    //
    // `onMatch` is evaluated once per path through the pattern: once per arm
    // of each union, and once per field combination of those.
    def doesMatchK(
        arg: CheapExpr[B],
        pat: Pat,
        rootInlined: Option[InlinedStructRoot],
        onMatch: List[(Bindable, Expr[B])] => F[BoolExpr[B]]
    ): F[BoolExpr[B]] = Defer[F].defer {
      def fieldsK(
          fields: List[(CheapExpr[B], Pat)],
          acc: List[(Bindable, Expr[B])]
      ): F[BoolExpr[B]] =
        fields match {
          case Nil              => onMatch(acc)
          case (fld, p) :: rest =>
            doesMatchK(fld, p, None, binds => fieldsK(rest, acc ::: binds))
        }

      def firstOf(conds: NonEmptyList[BoolExpr[B]]): F[BoolExpr[B]] =
        conds match {
          case NonEmptyList(one, Nil) => Monad[F].pure(one)
          case _                      =>
            val tried =
              conds.init.foldRight(boolExprToExpr(conds.last)) { (cond, rest) =>
                If(cond, TrueExpr, rest)
              }
            makeAnon.map { tmp =>
              val res = LocalAnon(tmp)
              LetBool(Left(res), tried, isTrueExpr(res))
            }
        }

      // Try the rest of a list search at each split of its leading glob,
      // shortest first.
      def searchEverySplit(
          glob: Pattern.ListPart.Glob,
          right: NonEmptyList[Pattern.ListPart[Pat]]
      ): F[BoolExpr[B]] =
        (
          prepareLeftGlob(glob),
          makeAnon.map(LocalAnonMut(_)),
          makeAnon.map(LocalAnonMut(_)),
          makeAnon.map(LocalAnonMut(_)),
          makeAnon.map(LocalAnon(_))
        ).tupled.flatMap { case (leftAcc, current, runMut, resMut, loopRes) =>
          val leftBind =
            leftAcc.toList.map { case (acc, ln) =>
              (ln, applyArgs(reverseFn(from), NonEmptyList.one(acc)))
            }
          val onHit =
            setAll((runMut, FalseExpr) :: (resMut, TrueExpr) :: Nil, UnitExpr)
          val stop = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
          // move one item from the rest into the glob; `current` is
          // known to be non-empty
          val advance =
            setAll(
              leftAcc.toList.map { case (acc, _) =>
                (acc, ListExpr.cons(ListExpr.head(current), acc))
              } ::: ((current, ListExpr.tail(current)) :: Nil),
              UnitExpr
            )
          val effectF: F[Expr[B]] =
            right match {
              case NonEmptyList(Pattern.ListPart.Item(first), restParts) =>
                // The rest starts with an item, so it only matches a
                // non-empty list: one check per step covers both the
                // rest's first item and moving on.
                doesMatchK(
                  ListExpr.head(current),
                  first,
                  None,
                  firstBinds =>
                    doesMatchK(
                      ListExpr.tail(current),
                      Pattern.ListPat(restParts),
                      None,
                      restBinds => onMatch(leftBind ::: firstBinds ::: restBinds)
                    )
                ).map { restCheck =>
                  If(ListExpr.notNil(current), If(restCheck, onHit, advance), stop)
                }
              case _ =>
                // adjacent globs, which normalization merges
                // $COVERAGE-OFF$
                doesMatchK(
                  current,
                  Pattern.ListPat(right.toList),
                  None,
                  binds => onMatch(leftBind ::: binds)
                ).map { restCheck =>
                  If(restCheck, onHit, If(ListExpr.notNil(current), advance, stop))
                }
              // $COVERAGE-ON$
            }
          effectF.map { effect =>
            val initSets =
              (runMut, TrueExpr) ::
                (resMut, FalseExpr) ::
                (current, arg) ::
                leftAcc.toList.map { case (acc, _) => (acc, ListExpr.Nil) }
            val searchLoop =
              setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))
            LetMutBool(
              runMut :: resMut :: current :: leftAcc.toList.map(_._1),
              LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
            )
          }
        }

      pat match {
        case _ if !pat.hasChoice =>
          // at most one match, which doesMatch finds
          doesMatch(arg, pat, false, rootInlined, None).flatMap { alts =>
            alts
              .traverse { case (preLets, cond, binds) =>
                onMatch(binds).map(k => LetMutBool(preLets, cond && k))
              }
              .flatMap(firstOf)
          }
        case Pattern.Annotation(inner, _) =>
          doesMatchK(arg, inner, rootInlined, onMatch)
        case Pattern.Named(name, inner) =>
          val whole = bindOccurrenceValue(arg, rootInlined)
          doesMatchK(arg, inner, rootInlined, binds => onMatch((name, whole) :: binds))
        case Pattern.Union(h, t) =>
          NonEmptyList(h, t.toList)
            .traverse(doesMatchK(arg, _, rootInlined, onMatch))
            .flatMap(firstOf)
        case Pattern.PositionalStruct(rc, params) =>
          rc.repr match {
            case DataRepr.Struct(size) =>
              fieldsK(
                params.zipWithIndex.map { case (p, idx) =>
                  (projectStructOccurrence(arg, idx, size, rootInlined), p)
                },
                Nil
              )
            case DataRepr.Enum(vidx, size, famArities) =>
              fieldsK(
                params.zipWithIndex.map { case (p, idx) =>
                  (GetEnumElement(arg, vidx, idx, size, famArities), p)
                },
                Nil
              ).map(CheckVariant(arg, vidx, size, famArities) && _)
            case DataRepr.ZeroNat =>
              onMatch(Nil).map(EqualsNat(arg, DataRepr.ZeroNat) && _)
            case DataRepr.SuccNat =>
              params match {
                case single :: Nil =>
                  makeAnon.flatMap { nm =>
                    val prev = LocalAnon(nm)
                    doesMatchK(prev, single, None, onMatch).map { inner =>
                      EqualsNat(arg, DataRepr.SuccNat) &&
                      LetBool(Left(prev), PrevNat(arg), inner)
                    }
                  }
                case other =>
                  // resolveCons has checked that SuccNat has one param
                  // $COVERAGE-OFF$
                  throw new IllegalStateException(
                    s"expected typechecked Nat to only have one param, found: $other in $pat"
                  )
                // $COVERAGE-ON$
              }
          }
        case strPat @ Pattern.StrPat(items) =>
          strPat.simplify match {
            case Some(simpler) =>
              doesMatchK(arg, simpler, rootInlined, onMatch)
            case None =>
              val names = items.toList.collect {
                case Pattern.StrPart.NamedStr(n)  => n
                case Pattern.StrPart.NamedChar(n) => n
              }
              val parts = items.toList.map {
                case Pattern.StrPart.NamedStr(_)  => StrPart.IndexStr
                case Pattern.StrPart.NamedChar(_) => StrPart.IndexChar
                case Pattern.StrPart.WildStr      => StrPart.WildStr
                case Pattern.StrPart.WildChar     => StrPart.WildChar
                case Pattern.StrPart.LitStr(s)    => StrPart.LitStr(s)
              }
              names
                .traverse(n => makeAnon.map(id => (n, LocalAnonMut(id))))
                .flatMap { binds =>
                  val muts = binds.map(_._2)
                  StringMatcher(
                    arg,
                    parts,
                    muts.toIndexedSeq,
                    0,
                    false,
                    Some(onMatch(binds)),
                    makeAnon,
                    from,
                    variantOf
                  ).map(LetMutBool(muts, _))
                }
          }
        case lp @ Pattern.ListPat(_) =>
          Pattern.ListPat.toPositionalStruct(lp, emptyListCons, nonEmptyListCons) match {
            case Right(p) =>
              doesMatchK(arg, p, None, onMatch)
            case Left((glob, right)) =>
              def fixed(items: NonEmptyList[Pat]): Boolean =
                !items.exists(_.hasChoice)

              (exactTrailingItems(right), exactMiddleItems(right)) match {
                case (Some(items), _) if fixed(items) =>
                  // `[*init, items...]` with fixed items has one match at most
                  doesMatch(arg, lp, false, None, None).flatMap { alts =>
                    alts
                      .traverse { case (preLets, cond, binds) =>
                        onMatch(binds).map(k => LetMutBool(preLets, cond && k))
                      }
                      .flatMap(firstOf)
                  }
                case (_, Some((items, rightGlob))) if fixed(items) =>
                  // `[*l, items..., *r]`: a window of fixed items has one
                  // match at each position, and the window search tries
                  // every position
                  exactMiddleListSearch(arg, glob, items, rightGlob, Some(onMatch))
                    .flatMap { alts =>
                      alts
                        .traverse { case (preLets, cond, _) =>
                          Monad[F].pure(LetMutBool(preLets, cond))
                        }
                        .flatMap(firstOf)
                    }
                case _ =>
                  searchEverySplit(glob, right)
              }
          }
        case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) =>
          // these have no choice, the first case covers them
          // $COVERAGE-OFF$
          throw new IllegalStateException(s"unexpected choice-free pattern: $pat")
        // $COVERAGE-ON$
      }
    }

    def lets(binds: List[(Bindable, Expr[B])], in: Expr[B]): Expr[B] =
      Let.bindNamed(binds, in)

    def letAnons(binds: List[(LocalAnon, Expr[B])], in: Expr[B]): Expr[B] =
      Let.bindAnons(binds, in)

    def letMutAll(binds: List[LocalAnonMut], in: Expr[B]): Expr[B] =
      binds.foldRight(in) { case (anon, rest) =>
        // TODO: sometimes we generate code like
        // LetMut(x, Always(SetMut(x, y), f))
        // with no side effects in y or f
        // this would be better written as
        // Let(x, y, f)
        LetMut(anon, rest)
      }

    def setAll(ls: List[(LocalAnonMut, Expr[B])], ret: Expr[B]): Expr[B] =
      ls.foldRight(ret) { case ((l, e), r) =>
        Always(SetMut(l, e), r)
      }

    sealed trait MatchBranchGuard
    final case class BoolMatchBranchGuard(expr: Expr[B]) extends MatchBranchGuard
    final case class ScopedMatchBranchGuard(
        arg: Expr[B],
        pattern: Pat,
        guard: Option[Expr[B]]
    ) extends MatchBranchGuard

    case class MatchBranch(
        pattern: Pat,
        guard: Option[MatchBranchGuard],
        rhs: Expr[B]
    ) {
      def boolGuard: Option[Expr[B]] =
        guard.collect { case BoolMatchBranchGuard(expr) => expr }

      def hasScopedGuard: Boolean =
        guard.exists {
          case _: ScopedMatchBranchGuard => true
          case _                         => false
        }
    }

    // The patterns of a normalized matrix row. normalizeRow peels binders
    // and annotations off each column and splits its unions, and
    // isNonOrthogonal keeps string and list searches out of the matrix.
    // A match on a Pat only knows the type argument of a struct pattern up
    // to its bound, so it is a wildcard here.
    type HeadPat =
      Pattern.WildCard.type | Pattern.Literal |
        Pattern.PositionalStruct[ResolvedCons, ? <: Type]

    // A row in the pattern matrix: patterns for each occurrence,
    // a right-hand side, and the bindings accumulated so far.
    // pats may be empty after all columns are specialized away; in that
    // case the row is a total match for the remaining occurrences.
    // P is Pat for a row as built or specialized, and HeadPat once
    // normalizeRow has normalized it.
    case class MatchRow[+P](
        pats: List[P],
        guard: Option[Expr[B]],
        rhs: Expr[B],
        binds: List[(Bindable, Expr[B])]
    ) {
      // Replace exactly one column's pattern with a new list of patterns.
      // We always patch with count == 1 because each column represents a
      // single occurrence; specialization removes or expands that one column.
      def patchPats[P1 >: P](colIdx: Int, pats1: List[P1]): MatchRow[P1] =
        copy(pats = pats.patch(colIdx, pats1, 1))
    }
    object MatchRow {
      def fromBranch(branch: MatchBranch): MatchRow[Pat] =
        MatchRow(branch.pattern :: Nil, branch.boolGuard, branch.rhs, Nil)
    }

    // Head signatures represent refutable "shapes" we can branch on.
    // These correspond to Maranget's constructor/literal head cases.
    // See: https://compiler.club/compiling-pattern-matching/
    enum HeadSig derives CanEqual {
      case EnumSig(
          ctor: ResolvedCons,
          variant: Int,
          arity: Int,
          famArities: List[Int]
      )
      case StructSig(ctor: ResolvedCons, arity: Int)
          extends HeadSig
      case ZeroSig extends HeadSig
      case SuccSig extends HeadSig
      case LitSig(lit: Lit)

      def projectionArity: Int =
        this match {
          case EnumSig(_, _, arity, _) => arity
          case StructSig(_, arity)     => arity
          case SuccSig                 => 1
          case LitSig(_) | ZeroSig     => 0
        }
    }
    import HeadSig.*

    // Normalize patterns to shrink the grammar into cases the matrix
    // algorithm handles (e.g., collapse simple string/list patterns, remove Annotation).
    def normalizePattern(
        p: Pat
    ): Pat =
      p match {
        case Pattern.Annotation(p1, _) => normalizePattern(p1)
        case Pattern.Named(v, p1)      =>
          Pattern.Named(v, normalizePattern(p1))
        case Pattern.Var(_) | Pattern.WildCard | Pattern.Literal(_) => p
        case Pattern.PositionalStruct(n, ps)                        =>
          Pattern.PositionalStruct(n, ps.map(normalizePattern))
        case Pattern.Union(h, t) =>
          Pattern.Union(normalizePattern(h), t.map(normalizePattern))
        case sp @ Pattern.StrPat(_) =>
          sp.simplify match {
            case Some(p1) => normalizePattern(p1)
            case None     => sp
          }
        case lp @ Pattern.ListPat(_) =>
          Pattern.ListPat.toPositionalStruct(lp, emptyListCons, nonEmptyListCons) match {
            case Right(p1) => normalizePattern(p1)
            case Left(_)   =>
              val parts = lp.parts.map {
                case Pattern.ListPart.Item(p1) =>
                  Pattern.ListPart.Item(normalizePattern(p1))
                case g => g
              }
              Pattern.ListPat(parts)
          }
      }

    // Non-orthogonal patterns (string globs, non-trailing list globs) have
    // backtracking/search semantics and are not handled by the matrix compiler.
    def isNonOrthogonal(
        p: Pat
    ): Boolean =
      p.isSearchPattern

    // Pull off aliases and bindings that capture the whole occurrence.
    // This keeps the matrix focused on refutable structure.
    // Return patterns are normalized and never Named/Var/Annotation.
    def peelPattern(
        p: Pat,
        occ: CheapExpr[B],
        inlined: Option[InlinedStructRoot]
    ): (
        List[(Bindable, Expr[B])],
        HeadPat | Pattern.Union[ResolvedCons, ? <: Type]
    ) =
      p match {
        case Pattern.Named(v, inner) =>
          val (bs, core) = peelPattern(inner, occ, inlined)
          ((v, bindOccurrenceValue(occ, inlined)) :: bs, core)
        case Pattern.Var(v) =>
          ((v, bindOccurrenceValue(occ, inlined)) :: Nil, Pattern.WildCard)
        case Pattern.Annotation(inner, _) =>
          peelPattern(inner, occ, inlined)
        case Pattern.WildCard =>
          (Nil, Pattern.WildCard)
        case lit @ Pattern.Literal(_) =>
          (Nil, lit)
        case struct @ Pattern.PositionalStruct(_, _) =>
          (Nil, struct)
        case union @ Pattern.Union(_, _) =>
          (Nil, union)
        case Pattern.StrPat(_) | Pattern.ListPat(_) =>
          // normalizePattern converts orthogonal list/string patterns into
          // PositionalStruct/Literal/WildCard, and isNonOrthogonal filters out
          // the remaining list/string search patterns before matrix compilation.
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"unexpected non-orthogonal pattern in peelPattern: $p"
          )
        // $COVERAGE-ON$
      }

    // Peel one column's pattern and split its top-level unions. Each union
    // alternative is peeled in turn, since it can carry its own binder, as in
    // `(A as y) | (B as y)`. Every returned pattern is WildCard, Literal or
    // PositionalStruct, paired with the bindings of the occurrence that
    // choosing it makes, in source order.
    def peelAlternatives(
        p: Pat,
        occ: CheapExpr[B],
        inlined: Option[InlinedStructRoot]
    ): NonEmptyList[(List[(Bindable, Expr[B])], HeadPat)] = {
      val (binds, core) = peelPattern(p, occ, inlined)
      core match {
        case union @ Pattern.Union(_, _) =>
          Pattern.flatten(union).flatMap { alt =>
            peelAlternatives(alt, occ, inlined).map { case (altBinds, altCore) =>
              (binds ::: altBinds, altCore)
            }
          }
        case head: HeadPat =>
          NonEmptyList.one((binds, head))
      }
    }

    // Normalize a row by collapsing aliases into bindings, simplifying
    // patterns, and splitting top-level unions into one row per alternative,
    // without changing the left-to-right match semantics: the rows for the
    // earlier alternatives come first, and an earlier column varies slowest.
    // Invariant: row.pats.length == occs.length, and every returned row has
    // that length too.
    def normalizeRow(
        row: MatchRow[Pat],
        occs: List[CheapExpr[B]],
        rootOcc: CheapExpr[B],
        inlinedRoot: Option[InlinedStructRoot]
    ): NonEmptyList[MatchRow[HeadPat]] = {
      type Choice = (List[(Bindable, Expr[B])], HeadPat)

      val columns: List[NonEmptyList[Choice]] =
        row.pats.iterator
          .zip(occs.iterator)
          .map { case (pat, occ) =>
            val maybeInlined = rootInlinedForOcc(occ, rootOcc, inlinedRoot)
            peelAlternatives(normalizePattern(pat), occ, maybeInlined)
          }
          .toList

      def expand(
          cols: List[NonEmptyList[Choice]]
      ): NonEmptyList[(List[(Bindable, Expr[B])], List[HeadPat])] =
        cols match {
          case Nil         => NonEmptyList.one((Nil, Nil))
          case col :: rest =>
            val restRows = expand(rest)
            col.flatMap { case (binds, pat) =>
              restRows.map { case (restBinds, pats) =>
                (binds ::: restBinds, pat :: pats)
              }
            }
        }

      expand(columns).map { case (binds, pats) =>
        row.copy(pats = pats, binds = row.binds ::: binds)
      }
    }

    // Drop columns that are all wildcards to keep the matrix small.
    // Invariant: every row has the same arity as occs, and that arity is
    // preserved in the returned rows/occs.
    def dropWildColumns(
        rows: NonEmptyList[MatchRow[HeadPat]],
        occs: List[CheapExpr[B]]
    ): (NonEmptyList[MatchRow[HeadPat]], List[CheapExpr[B]]) = {
      val keepIdxs = occs.indices.filter { idx =>
        rows.exists(r => r.pats(idx) != Pattern.WildCard)
      }.toList

      if (keepIdxs.length == occs.length) (rows, occs)
      else {
        val newRows = rows.map { r =>
          val ps = keepIdxs.map(r.pats(_))
          r.copy(pats = ps)
        }
        val newOccs = keepIdxs.map(occs(_))
        (newRows, newOccs)
      }
    }

    // Compute the head signature for a refutable pattern in a column.
    def headSig(pat: HeadPat): Option[HeadSig] =
      pat match {
        case Pattern.WildCard     => None
        case Pattern.Literal(lit) =>
          Some(LitSig(lit))
        case Pattern.PositionalStruct(rc, _) =>
          // resolveCons has checked the arity of the Nat constructors
          rc.repr match {
            case DataRepr.Enum(v, s, f) => Some(EnumSig(rc, v, s, f))
            case DataRepr.Struct(s)     => Some(StructSig(rc, s))
            case DataRepr.ZeroNat       => Some(ZeroSig)
            case DataRepr.SuccNat       => Some(SuccSig)
          }
      }

    // Stable de-duplication to keep constructor cases in source order.
    def distinctInOrder[A](as: List[A]): List[A] = {
      val seen = scala.collection.mutable.HashSet.empty[A]
      val bldr = scala.collection.mutable.ListBuffer.empty[A]
      as.foreach { a =>
        if (!seen(a)) {
          seen.add(a): Unit
          bldr.append(a)
        }
      }
      bldr.toList
    }

    case class ColumnScore(
        colIdx: Int,
        distinctSigs: Int,
        refutableRows: Int,
        arityPenalty: Int,
        sigs: List[HeadSig]
    )

    // Rank columns with a cheap local heuristic:
    // 1) more distinct refutable heads first,
    // 2) then columns refuting more rows,
    // 3) then lower arity expansion cost,
    // 4) then leftmost for deterministic ties.
    def chooseColumnByScore(
        rowsNel: NonEmptyList[MatchRow[HeadPat]]
    ): (Int, List[HeadSig]) = {
      val rows = rowsNel.toList
      val colCount = rowsNel.head.pats.length

      // $COVERAGE-OFF$
      if (colCount == 0)
        throw new IllegalStateException(
          "chooseColumnByScore called with no remaining columns"
        )
      // $COVERAGE-ON$
      else {
        def scoreCol(colIdx: Int): ColumnScore = {
          val sigs = distinctInOrder(rows.mapFilter(r => headSig(r.pats(colIdx))))
          // normalizeRow + peelPattern remove Var/Named/Annotation, so at this
          // stage non-refutable patterns are exactly WildCard.
          val refutableRows = rows.count(r => r.pats(colIdx) != Pattern.WildCard)
          // We split once per distinct signature, so sum those arities as a
          // cheap proxy for added projection pressure in this column.
          val arityPenalty = sigs.iterator.map(_.projectionArity).sum
          ColumnScore(
            colIdx = colIdx,
            distinctSigs = sigs.length,
            refutableRows = refutableRows,
            arityPenalty = arityPenalty,
            sigs = sigs
          )
        }

        def better(next: ColumnScore, best: ColumnScore): Boolean = {
          import java.lang.Integer.compare

          val cmpDistinct = compare(next.distinctSigs, best.distinctSigs)
          (cmpDistinct > 0) || {
            (cmpDistinct == 0) && {
              val cmpRefutable = compare(next.refutableRows, best.refutableRows)
              (cmpRefutable > 0) || {
                (cmpRefutable == 0) && {
                  val cmpPenalty =
                    compare(best.arityPenalty, next.arityPenalty)
                  (cmpPenalty > 0) || {
                    (cmpPenalty == 0) &&
                    (compare(best.colIdx, next.colIdx) > 0)
                  }
                }
              }
            }
          }
        }

        val best =
          (1 until colCount).iterator
            .map(scoreCol)
            .foldLeft(scoreCol(0)) { (currentBest, candidate) =>
              if (better(candidate, currentBest)) candidate else currentBest
            }

        (best.colIdx, best.sigs)
      }
    }

    // Specialize the matrix for a given head signature (constructor/literal),
    // producing the submatrix for that case.
    // Invariant: colIdx is in-bounds and each row has the same arity.
    // returns a list of rows such that result.length <= rows.length
    def specializeRows(
        sig: HeadSig,
        rows: List[MatchRow[HeadPat]],
        colIdx: Int,
        arity: Int
    ): List[MatchRow[Pat]] = {
      lazy val wilds: List[Pat] =
        List.fill(arity)(Pattern.WildCard)

      rows.mapFilter { row =>
        val pat = row.pats(colIdx)

        pat match {
          case Pattern.WildCard     => Some(row.patchPats(colIdx, wilds))
          case Pattern.Literal(lit) =>
            sig match {
              // a row matches by runtime equality: under the test x == 0.0
              // a -0.0 row matches too, so this is not ===
              case LitSig(l) if Lit.semanticEquals(l, lit) =>
                Some(row.patchPats(colIdx, Nil))
              case _ => None
            }
          case Pattern.PositionalStruct(rc, params) =>
            // resolveCons has checked the arity of the Nat constructors
            rc.repr match {
              case DataRepr.Enum(v, s, f) =>
                sig match {
                  case EnumSig(_, v1, s1, f1)
                      if (v == v1) && (s == s1) && (f == f1) =>
                    Some(row.patchPats(colIdx, params))
                  case _ => None
                }
              case DataRepr.Struct(s) =>
                sig match {
                  case StructSig(_, s1) if s == s1 =>
                    Some(row.patchPats(colIdx, params))
                  case _ => None
                }
              case DataRepr.ZeroNat =>
                sig match {
                  case ZeroSig => Some(row.patchPats(colIdx, Nil))
                  case _       => None
                }
              case DataRepr.SuccNat =>
                sig match {
                  case SuccSig => Some(row.patchPats(colIdx, params))
                  case _       => None
                }
            }
        }
      }
    }

    def specializedKeepOffsets(
        rows: List[MatchRow[Pat]],
        colIdx: Int,
        arity: Int
    ): List[Int] =
      (0 until arity).iterator
        .filter(i => rows.exists(_.pats(colIdx + i) != Pattern.WildCard))
        .toList

    def trimSpecializedPats(
        pats: List[Pat],
        colIdx: Int,
        arity: Int,
        keepOffsets: List[Int]
    ): List[Pat] = {
      val prefix = pats.take(colIdx)
      val kept = keepOffsets.map(i => pats(colIdx + i))
      val suffix = pats.drop(colIdx + arity)
      prefix ::: kept ::: suffix
    }

    def minimizeAlreadySpecializedRows(
        rows: List[MatchRow[Pat]],
        colIdx: Int,
        arity: Int
    ): (List[MatchRow[Pat]], List[Int]) = {
      val keepOffsets = specializedKeepOffsets(rows, colIdx, arity)
      if (keepOffsets.length == arity) (rows, keepOffsets)
      else {
        val trimmedRows = rows.map { row =>
          row.copy(
            pats = trimSpecializedPats(row.pats, colIdx, arity, keepOffsets)
          )
        }
        (trimmedRows, keepOffsets)
      }
    }

    def minimizeSpecializedRows(
        sig: HeadSig,
        rows: List[MatchRow[HeadPat]],
        colIdx: Int,
        arity: Int
    ): (List[MatchRow[Pat]], List[Int]) =
      minimizeAlreadySpecializedRows(
        specializeRows(sig, rows, colIdx, arity),
        colIdx,
        arity
      )

    type VariantSelector = (CheapExpr[B], Int, List[Int])

    def boolLiteralValue(expr: Expr[B]): Option[Boolean] =
      expr match {
        case MakeEnum(variant, 0, famArities) if famArities == boolFamArities =>
          variant match {
            case 0 => Some(false)
            case 1 => Some(true)
            case _ => None
          }
        case _ =>
          None
      }

    def collectTrueVariants(
        expr: Expr[B],
        possible: Set[Int],
        selector: VariantSelector
    ): Option[Set[Int]] = {
      val (selectorArg, selectorSize, selectorFamArities) = selector
      boolLiteralValue(expr) match {
        case Some(true)  => Some(possible)
        case Some(false) => Some(Set.empty[Int])
        case None        =>
          expr match {
            case If(
                  CheckVariant(arg: CheapExpr[B], expect, size, famArities),
                  ifTrue,
                  ifFalse
                )
                if Order[Expr[B]].eqv(arg, selectorArg) &&
                  (size == selectorSize) &&
                  (famArities == selectorFamArities) &&
                  selectorFamArities.forall(_ == 0) =>
              val onTrue: Set[Int] =
                if (possible(expect)) Set(expect) else Set.empty[Int]
              val onFalse = possible - expect
              (
                collectTrueVariants(ifTrue, onTrue, selector),
                collectTrueVariants(ifFalse, onFalse, selector)
              ).mapN(_ union _)
            case If(
                  CheckVariantSet(arg: CheapExpr[B], expect, size, famArities),
                  ifTrue,
                  ifFalse
                )
                if Order[Expr[B]].eqv(arg, selectorArg) &&
                  (size == selectorSize) &&
                  (famArities == selectorFamArities) &&
                  selectorFamArities.forall(_ == 0) =>
              val expectSet = expect.toList.toSet
              val onTrue = possible intersect expectSet
              val onFalse = possible diff expectSet
              (
                collectTrueVariants(ifTrue, onTrue, selector),
                collectTrueVariants(ifFalse, onFalse, selector)
              ).mapN(_ union _)
            case SwitchVariant(
                  on: CheapExpr[B],
                  famArities,
                  cases,
                  default
                )
                if Order[Expr[B]].eqv(on, selectorArg) &&
                  (famArities == selectorFamArities) &&
                  selectorFamArities.forall(_ == 0) =>
              val explicitVariants = cases.map(_._1).toList.toSet
              val explicitTrue =
                cases.toList.foldLeft(Option(Set.empty[Int])) {
                  case (accOpt, (variant, branch))
                      if possible(variant) =>
                    (
                      accOpt,
                      collectTrueVariants(branch, Set(variant), selector)
                    ).mapN(_ union _)
                  case (accOpt, _) =>
                    accOpt
                }
              val defaultPossible = possible diff explicitVariants
              val defaultTrue =
                if (defaultPossible.isEmpty) Some(Set.empty[Int])
                else default.flatMap(collectTrueVariants(_, defaultPossible, selector))
              (explicitTrue, defaultTrue).mapN(_ union _)
            case _ =>
              None
          }
      }
    }

    def buildVariantSelectorBool(
        selector: VariantSelector,
        trueVariants: Set[Int]
    ): Option[BoolExpr[B]] = {
      val (selectorArg, selectorSize, selectorFamArities) = selector
      val allVariants = selectorFamArities.indices.toSet
      if (trueVariants.isEmpty) None
      else if (trueVariants.size == allVariants.size) Some(TrueConst)
      else if (trueVariants.size == 1)
        Some(
          CheckVariant(
            selectorArg,
            trueVariants.iterator.next(),
            selectorSize,
            selectorFamArities
          )
        )
      else
        Some(
          CheckVariantSet(
            selectorArg,
            NonEmptyList.fromListUnsafe(trueVariants.toList.sorted),
            selectorSize,
            selectorFamArities
          )
        )
    }

    def prependSetChain(
        muts: NonEmptyList[(LocalAnonMut, Expr[B])],
        boolExpr: BoolExpr[B]
    ): BoolExpr[B] =
      muts.toList.foldRight(boolExpr) { case ((mut, value), acc) =>
        SetMut(mut, value) && acc
      }

    def directGuardBoolExpr(expr: Expr[B]): Option[BoolExpr[B]] =
      expr match {
        case Let(arg, value, in) =>
          directGuardBoolExpr(in).map(LetBool(arg, value, _))
        case Always.SetChain(muts, in) =>
          directGuardBoolExpr(in).map(prependSetChain(muts, _))
        case If(cond, TrueExpr, FalseExpr) =>
          Some(cond)
        case _ =>
          None
      }

    def selectorGuardToBoolExpr(expr: Expr[B]): Option[BoolExpr[B]] =
      expr match {
        case Let(arg, value, in) =>
          selectorGuardToBoolExpr(in).map(LetBool(arg, value, _))
        case Always.SetChain(muts, in) =>
          selectorGuardToBoolExpr(in).map(prependSetChain(muts, _))
        case selectorExpr @ If(cond, _, _) =>
          cond match {
            case CheckVariant(arg, _, size, famArities)
                if famArities.forall(_ == 0) =>
              val selector: VariantSelector = (arg, size, famArities)
              collectTrueVariants(selectorExpr, famArities.indices.toSet, selector)
                .flatMap(buildVariantSelectorBool(selector, _))
            case CheckVariantSet(arg, _, size, famArities)
                if famArities.forall(_ == 0) =>
              val selector: VariantSelector = (arg, size, famArities)
              collectTrueVariants(selectorExpr, famArities.indices.toSet, selector)
                .flatMap(buildVariantSelectorBool(selector, _))
            case _ =>
              None
          }
        case selectorExpr @ SwitchVariant(on, famArities, _, _)
            if famArities.forall(_ == 0) =>
          // all-zero enum families carry no payload, so selector checks use size=0
          val selector: VariantSelector = (on, 0, famArities)
          collectTrueVariants(selectorExpr, famArities.indices.toSet, selector)
            .flatMap(buildVariantSelectorBool(selector, _))
        case _ =>
          None
      }

    def guardToBoolExpr(guardExpr: Expr[B]): F[BoolExpr[B]] =
      directGuardBoolExpr(guardExpr)
        .orElse(selectorGuardToBoolExpr(guardExpr)) match {
        case Some(fastPath) =>
          Monad[F].pure(fastPath)
        case None           =>
          guardExpr match {
            case cheap: CheapExpr[B] =>
              Monad[F].pure(isTrueExpr(cheap))
            case notCheap =>
              makeAnon.map { tmp =>
                val guardLocal = LocalAnon(tmp)
                LetBool(Left(guardLocal), notCheap, isTrueExpr(guardLocal))
              }
          }
      }

    final case class ScopedGuardSetup(
        candidateGuard: CandidateGuard,
        extraPreLets: List[LocalAnonMut],
        extraBinds: List[(Bindable, Expr[B])]
    )

    def boolExprToExpr(cond: BoolExpr[B]): Expr[B] =
      If(cond, TrueExpr, FalseExpr)

    def bindingFreePatternBool(
        argExpr: Expr[B],
        pattern: Pat,
        mustMatch: Boolean
    ): OptionT[F, BoolExpr[B]] =
      OptionT(Defer[F].defer {
        val result: OptionT[F, BoolExpr[B]] =
          if (pattern.names.nonEmpty) OptionT.none[F, BoolExpr[B]]
          else
            argExpr match {
              case cheap: CheapExpr[B] =>
                bindingFreePatternBoolCheap(cheap, pattern, mustMatch)
              case notCheap =>
                OptionT.liftF(makeAnon.map(LocalAnon(_))).flatMap { tmp =>
                  bindingFreePatternBoolCheap(tmp, pattern, mustMatch)
                    .map(LetBool(Left(tmp), notCheap, _))
                }
            }
        result.value
      })

    def bindingFreePatternBoolCheap(
        arg: CheapExpr[B],
        pattern: Pat,
        mustMatch: Boolean
    ): OptionT[F, BoolExpr[B]] =
      OptionT(Defer[F].defer {
        val result: OptionT[F, BoolExpr[B]] =
          pattern match {
            case Pattern.WildCard =>
              OptionT.some(TrueConst)
            case Pattern.Literal(lit) =>
              OptionT.some(
                if (mustMatch) TrueConst
                else CompareLit(arg, CompareRel.Eq, lit)
              )
            case Pattern.Annotation(p, _) =>
              bindingFreePatternBoolCheap(arg, p, mustMatch)
            case lp @ Pattern.ListPat(_) =>
              Pattern.ListPat.toPositionalStruct(lp, emptyListCons, nonEmptyListCons) match {
                case Right(p) =>
                  bindingFreePatternBoolCheap(arg, p, mustMatch)
                case Left(_)  =>
                  OptionT.none
              }
            case Pattern.PositionalStruct(rc, params) =>
              rc.repr match {
                case DataRepr.Struct(size) if params.length == size =>
                  params.toList.zipWithIndex
                    .traverse { case (param, idx) =>
                      bindingFreePatternBool(
                        GetStructElement(arg, idx, size),
                        param,
                        mustMatch
                      )
                    }
                    .map(_.foldLeft(TrueConst: BoolExpr[B])(_ && _))
                case DataRepr.Enum(vidx, size, famArities)
                    if params.length == size =>
                  params.toList.zipWithIndex
                    .traverse { case (param, idx) =>
                      bindingFreePatternBool(
                        GetEnumElement(arg, vidx, idx, size, famArities),
                        param,
                        mustMatch
                      )
                    }
                    .map(_.foldLeft(
                      if (mustMatch) TrueConst
                      else CheckVariant(arg, vidx, size, famArities): BoolExpr[B]
                    )(_ && _))
                case DataRepr.ZeroNat if params.isEmpty =>
                  OptionT.some(
                    if (mustMatch) TrueConst
                    else EqualsNat(arg, DataRepr.ZeroNat)
                  )
                case DataRepr.SuccNat if params.length == 1 =>
                  bindingFreePatternBool(PrevNat(arg), params.head, mustMatch)
                    .map(
                      (if (mustMatch) TrueConst
                       else EqualsNat(arg, DataRepr.SuccNat): BoolExpr[B]) && _
                    )
                case _ =>
                  OptionT.none
              }
            case Pattern.StrPat(_) | Pattern.Var(_) | Pattern.Named(_, _) |
                Pattern.Union(_, _) =>
              OptionT.none
          }
        result.value
      })

    def bindingFreeMatchGuardExpr(
        argExpr: Expr[B],
        pattern: Pat,
        guardExpr: Option[Expr[B]]
    ): F[Option[Expr[B]]] =
      bindingFreePatternBool(argExpr, pattern, mustMatch = false).value.map {
        _.map { patternBool =>
          guardExpr match {
            case Some(innerGuardExpr) =>
              If(patternBool, innerGuardExpr, FalseExpr)
            case None                 =>
              boolExprToExpr(patternBool)
          }
        }
      }

    // True when one of `matches` matches (their conditions hold the inner
    // guard), with the names it binds stored in `binderMutByName`.
    def scopedGuardUnionMatchToExpr(
        matches: UnionMatch,
        binderMutByName: Map[Bindable, LocalAnonMut]
    ): Expr[B] = {
      def onSuccess(innerBinds: List[(Bindable, Expr[B])]): Expr[B] = {
        val bindUpdates =
          innerBinds.flatMap { case (name, expr) =>
            binderMutByName.get(name).map(_ -> expr)
          }
        setAll(bindUpdates, TrueExpr)
      }

      def loopMatches(
          items: List[(List[LocalAnonMut], BoolExpr[B], List[(Bindable, Expr[B])])]
      ): Expr[B] =
        items match {
          case Nil =>
            FalseExpr
          case (preLets, cond, innerBinds) :: tail =>
            letMutAll(preLets, If(cond, onSuccess(innerBinds), loopMatches(tail)))
        }

      loopMatches(matches.toList)
    }

    def buildScopedGuardSetup(
        argExpr: Expr[B],
        pattern: Pat,
        guardExpr: Option[Expr[B]]
    ): F[ScopedGuardSetup] = {
      val binderNames = pattern.names
      (
        makeAnon.map(LocalAnonMut(_)),
        binderNames.traverse(name => makeAnon.map(LocalAnonMut(_)).map(name -> _))
      ).tupled.map { case (argMut, binderMuts) =>
        val binderMutByName = binderMuts.toMap
        val extraPreLets = argMut :: binderMuts.map(_._2)
        val extraBinds =
          binderMuts.map { case (name, mut) => (name, mut: Expr[B]) }

        val candidateGuard: CandidateGuard =
          (outerBinds: List[(Bindable, Expr[B])]) => {
            val scopedArg =
              lets(retainReferencedBinds(argExpr, outerBinds), argExpr)
            // The inner guard reads the inner names from their mutable
            // locals, so set them first. Passing it to doesMatch as the
            // inner pattern's guard lets a failed inner guard move on to
            // the inner pattern's next match.
            val innerGuard: Option[CandidateGuard] =
              guardExpr.map { innerGuardExpr => (innerBinds: List[(Bindable, Expr[B])]) =>
                guardToBoolExpr(
                  lets(
                    retainReferencedBinds(
                      innerGuardExpr,
                      outerBinds ::: extraBinds
                    ),
                    innerGuardExpr
                  )
                ).map { innerGuardBool =>
                  innerBinds.foldRight(innerGuardBool) { case ((name, expr), acc) =>
                    binderMutByName.get(name) match {
                      case Some(mut) => SetMut(mut, expr) && acc
                      case None      => acc
                    }
                  }
                }
              }

            doesMatch(argMut, pattern, false, None, innerGuard).flatMap { innerMatches =>
              val guardExpr =
                setAll(
                  (argMut, scopedArg) :: Nil,
                  scopedGuardUnionMatchToExpr(innerMatches, binderMutByName)
                )
              guardToBoolExpr(guardExpr)
            }
          }

        ScopedGuardSetup(candidateGuard, extraPreLets, extraBinds)
      }
    }

    // Legacy ordered compiler: compile each pattern into a BoolExpr and chain
    // Ifs. This preserves the semantics of non-orthogonal patterns.
    def matchExprOrderedCheap(
        arg: CheapExpr[B],
        branches: NonEmptyList[MatchBranch],
        rootInlined: Option[InlinedStructRoot]
    ): F[Expr[B]] = {
      def recur(
          arg: CheapExpr[B],
          branches: NonEmptyList[MatchBranch]
      ): F[Expr[B]] = Defer[F].defer {
        val head = branches.head
        // Normalize to simplify list/string patterns while preserving
        // ordered semantics for non-orthogonal matches.
        val head1 = head.copy(pattern = normalizePattern(head.pattern))
        val guardSetupF =
          head1.guard match {
            case None =>
              Monad[F].pure((Option.empty[CandidateGuard], identity[UnionMatch]))
            case Some(BoolMatchBranchGuard(guardExpr)) =>
              Monad[F].pure(
                (
                  Some((binds: List[(Bindable, Expr[B])]) =>
                    guardToBoolExpr(
                      lets(retainReferencedBinds(guardExpr, binds), guardExpr)
                    )
                  ),
                  identity[UnionMatch]
                )
              )
            case Some(ScopedMatchBranchGuard(argExpr, pattern, guardExpr)) =>
              buildScopedGuardSetup(argExpr, pattern, guardExpr).map { setup =>
                val appendScopedBinds: UnionMatch => UnionMatch =
                  _.map { case (preLets, cond, binds) =>
                    (
                      preLets ::: setup.extraPreLets,
                      cond,
                      binds ::: setup.extraBinds
                    )
                  }

                (Some(setup.candidateGuard), appendScopedBinds)
              }
          }

        def loop(
            cbs: NonEmptyList[
              (List[LocalAnonMut], BoolExpr[B], List[(Bindable, Expr[B])])
            ]
        ): F[Expr[B]] =
          Defer[F].defer(cbs match {
            case NonEmptyList((b0, cond, binds), others) =>
              val thisBranch =
                lets(retainReferencedBinds(head1.rhs, binds), head1.rhs)

              val hasFallback = others.nonEmpty || branches.tail.nonEmpty
              val resF =
                if (hasFallback) {
                  lazy val fallbackF: F[Expr[B]] =
                    others match {
                      case oh :: ot =>
                        loop(NonEmptyList(oh, ot))
                      case Nil =>
                        recur(arg, NonEmptyList.fromListUnsafe(branches.tail))
                    }
                  fallbackF.map { fallback =>
                    cond match {
                      case TrueConst => thisBranch
                      case _         => If(cond, thisBranch, fallback)
                    }
                  }
                } else {
                  // this must be total, but we still need
                  // to evaluate cond since it can have side effects.
                  Monad[F].pure(always(cond, thisBranch))
                }

              resF.map(letMutAll(b0, _))
          })

        val mustMatchPattern = branches.tail.isEmpty && head1.guard.isEmpty
        guardSetupF.flatMap { case (candidateGuard, appendScopedBinds) =>
          val matches =
            if (needsBacktracking(head1.pattern, candidateGuard.isDefined))
              // only the names the body reads need to outlive the match
              backtrackingMatch(
                arg,
                head1.pattern,
                rootInlined,
                candidateGuard,
                Expr.referencesBindable(head1.rhs, _)
              )
            else
              doesMatch(
                arg,
                head1.pattern,
                mustMatchPattern,
                rootInlined,
                candidateGuard
              )
          matches
            .map(appendScopedBinds)
            .flatMap(loop)
        }
      }

      recur(arg, branches)
    }

    // Compile matches with the Maranget pattern-matrix algorithm:
    // 1) Represent branches as a matrix of patterns (rows) over occurrences.
    // 2) Pick a column, branch on its head constructors/literals.
    // 3) Specialize the matrix per case, and recurse; default to wildcards.
    // This yields a shared decision tree and may add local aliases to
    // reuse projections.
    //
    // Efficiency notes: compared to the ordered chain, the matrix compiler
    // shares tests across branches and avoids re-checking the scrutinee, which
    // tends to reduce redundant work for larger matches. This approach is the
    // standard state-of-the-art in ML-family compilers, but it is not
    // globally optimal: finding the minimal decision tree is hard, and the
    // quality depends on the column-selection heuristic.
    // See: https://compiler.club/compiling-pattern-matching/
    def matchExprMatrixCheap(
        arg: CheapExpr[B],
        branches: NonEmptyList[MatchBranch],
        inlinedRoot: Option[InlinedStructRoot]
    ): F[Expr[B]] = {
      val rows0 = branches.map(MatchRow.fromBranch)

      // Matches have already passed totality checking, so the initial matrix
      // must match. We thread this through recursive submatrices so the last
      // remaining case can skip redundant checks.
      val topMustMatch = true

      // Materialize projection occurrences once per matrix scope so recursive
      // specializations reuse the projected value instead of rebuilding nested
      // GetEnumElement/GetStructElement trees.
      def materializeOccs(
          occs: List[CheapExpr[B]]
      ): F[(List[(LocalAnon, Expr[B])], List[CheapExpr[B]])] = {
        case class State(
            letsRev: List[(LocalAnon, Expr[B])],
            seen: Map[CheapExpr[B], LocalAnon],
            occsRev: List[CheapExpr[B]]
        )

        def shouldMaterialize(occ: CheapExpr[B]): Boolean =
          occ match {
            case _: GetEnumElement[?] | _: GetStructElement[?] => true
            case _                                             => false
          }

        occs
          .foldLeftM(State(Nil, Map.empty, Nil)) { (st, occ) =>
            if (!shouldMaterialize(occ))
              Monad[F].pure(st.copy(occsRev = occ :: st.occsRev))
            else
              st.seen.get(occ) match {
                case Some(existing) =>
                  Monad[F].pure(st.copy(occsRev = existing :: st.occsRev))
                case None =>
                  makeAnon.map { nm =>
                    val local = LocalAnon(nm)
                    State(
                      (local, occ) :: st.letsRev,
                      st.seen.updated(occ, local),
                      local :: st.occsRev
                    )
                  }
              }
          }
          .map { st =>
            (st.letsRev.reverse, st.occsRev.reverse)
          }
      }

      // Compile a pattern matrix into Matchless Expr by building a decision tree.
      // rowsIn: matrix rows (each row has a pattern per column + rhs + binds)
      // occsIn: occurrences for each column (the scrutinee/projection expression)
      // Invariants: every row has the same arity, and
      // rowsIn.forall(r => r.pats.length == occsIn.length).
      // Also, rowsIn order matches source branch order (left-to-right).
      def compileRows(
          rowsIn: NonEmptyList[MatchRow[Pat]],
          occsIn: List[CheapExpr[B]],
          mustMatch: Boolean
      ): F[Expr[B]] =
        Defer[F].defer(materializeOccs(occsIn).flatMap { case (occLets, occsMemoed) =>
          val expanded =
            rowsIn.flatMap(normalizeRow(_, occsMemoed, arg, inlinedRoot))
          val (rowsNel, occs) = dropWildColumns(expanded, occsMemoed)

          val compiled: F[Expr[B]] =
            rowsNel match {
              case NonEmptyList(MatchRow(p0, g0, r0, b0), tail)
                  if p0.forall(_ == Pattern.WildCard) =>
                val rhsExpr = lets(b0, r0)
                g0 match {
                  case None =>
                    Monad[F].pure(rhsExpr)
                  case Some(guard) =>
                    val guardExpr = lets(b0, guard)
                    guardToBoolExpr(guardExpr).flatMap { guardCond =>
                      NonEmptyList.fromList(tail) match {
                        case Some(tailRows) =>
                          // A guarded wildcard row does not constrain the scrutinee shape;
                          // if this matrix must match, then when the guard is false the tail
                          // must still be total.
                          compileRows(tailRows, occs, mustMatch).map {
                            fallback =>
                              If(guardCond, rhsExpr, fallback)
                          }
                        case None =>
                          // totality checking rejects this shape; keep defensive
                          // fallback behavior in case malformed TypedExpr reaches here.
                          Monad[F].pure(If(guardCond, rhsExpr, UnitExpr))
                      }
                    }
                }
              case _ =>
                val (colIdx, sigs) = chooseColumnByScore(rowsNel)
                val rows = rowsNel.toList

                val occ = occs(colIdx)

                val defaultRows =
                  NonEmptyList.fromList(
                    rows
                      .mapFilter(r =>
                        if r.pats(colIdx) == Pattern.WildCard then
                          Some(r.patchPats(colIdx, Nil))
                        else None
                      )
                  )

                val defaultOccs = occs.patch(colIdx, Nil, 1)

                // Build the Matchless condition + specialized submatrix for one case.
                def buildCase(
                    sig: HeadSig,
                    caseMustMatch: Boolean
                ): F[
                  (
                      BoolExpr[B],
                      List[LocalAnonMut],
                      List[MatchRow[Pat]],
                      List[CheapExpr[B]]
                  )
                ] =
                  sig match {
                    case EnumSig(_, v, s, f) =>
                      val (newRows, keepOffsets) =
                        minimizeSpecializedRows(sig, rows, colIdx, s)
                      val fields = keepOffsets.map(i =>
                        GetEnumElement(occ, v, i, s, f)
                      )
                      val newOccs = occs.patch(colIdx, fields, 1)
                      val cond =
                        if (caseMustMatch) TrueConst
                        else CheckVariant(occ, v, s, f)
                      Monad[F].pure(
                        (
                          cond,
                          Nil,
                          newRows,
                          newOccs
                        )
                      )
                    case StructSig(_, s) =>
                      val (newRows, keepOffsets) =
                        minimizeSpecializedRows(sig, rows, colIdx, s)
                      val occInline =
                        rootInlinedForOcc(occ, arg, inlinedRoot)
                      val fields = keepOffsets.map(i =>
                        projectStructOccurrence(occ, i, s, occInline)
                      )
                      val newOccs = occs.patch(colIdx, fields, 1)
                      Monad[F].pure((TrueConst, Nil, newRows, newOccs))
                    case LitSig(lit) =>
                      val (newRows, _) =
                        minimizeSpecializedRows(sig, rows, colIdx, 0)
                      val newOccs = occs.patch(colIdx, Nil, 1)
                      val cond =
                        if (caseMustMatch) TrueConst else CompareLit(occ, CompareRel.Eq, lit)
                      Monad[F].pure((cond, Nil, newRows, newOccs))
                    case ZeroSig =>
                      val (newRows, _) =
                        minimizeSpecializedRows(sig, rows, colIdx, 0)
                      val newOccs = occs.patch(colIdx, Nil, 1)
                      val cond =
                        if (caseMustMatch) TrueConst
                        else EqualsNat(occ, DataRepr.ZeroNat)
                      Monad[F].pure(
                        (cond, Nil, newRows, newOccs)
                      )
                    case SuccSig =>
                      val (newRows, keepOffsets) =
                        minimizeSpecializedRows(sig, rows, colIdx, 1)
                      if (keepOffsets.nonEmpty)
                        makeAnon.map { nm =>
                          val mut = LocalAnonMut(nm)
                          val setPrev = SetMut(mut, PrevNat(occ))
                          val cond =
                            if (caseMustMatch) setPrev
                            else EqualsNat(occ, DataRepr.SuccNat) && setPrev
                          val newOccs = occs.patch(colIdx, mut :: Nil, 1)
                          (cond, mut :: Nil, newRows, newOccs)
                        }
                      else {
                        val cond =
                          if (caseMustMatch) TrueConst
                          else EqualsNat(occ, DataRepr.SuccNat)
                        Monad[F].pure((cond, Nil, newRows, occs.patch(colIdx, Nil, 1)))
                      }
                  }

                enum OrderedLiteralKind derives CanEqual {
                  case IntKind, CharKind
                }

                def orderedLiteralKind(lit: Lit): Option[OrderedLiteralKind] =
                  lit match {
                    case Lit.Integer(_) => Some(OrderedLiteralKind.IntKind)
                    case Lit.Chr(_)     => Some(OrderedLiteralKind.CharKind)
                    case _              => None
                  }

                def orderedLiteralCompare(
                    kind: OrderedLiteralKind,
                    left: Lit,
                    right: Lit
                ): Int =
                  kind match {
                    case OrderedLiteralKind.IntKind =>
                      (left, right) match {
                        case (Lit.Integer(l), Lit.Integer(r)) =>
                          l.compareTo(r)
                        case _ =>
                          // $COVERAGE-OFF$
                          throw new IllegalStateException(
                            s"unexpected Int literal comparison: left=$left, right=$right"
                          )
                        // $COVERAGE-ON$
                      }
                    case OrderedLiteralKind.CharKind =>
                      (left, right) match {
                        case (l: Lit.Chr, r: Lit.Chr) =>
                          java.lang.Integer.compare(l.toCodePoint, r.toCodePoint)
                        case _ =>
                          // $COVERAGE-OFF$
                          throw new IllegalStateException(
                            s"unexpected Char literal comparison: left=$left, right=$right"
                          )
                        // $COVERAGE-ON$
                      }
                  }

                def literalTreeLits(
                    sigs: List[HeadSig]
                ): Option[NonEmptyList[Lit]] =
                  if (sigs.length < LiteralTreeMinCases) None
                  else {
                    for {
                      literals <- sigs.traverse {
                        case LitSig(lit) => Some(lit)
                        case _           => None
                      }
                      nel <- NonEmptyList.fromList(literals)
                      kind <- orderedLiteralKind(nel.head)
                      if nel.forall(lit => orderedLiteralKind(lit).contains(kind))
                    } yield {
                      val sorted = nel.toList.sortWith { (left, right) =>
                        orderedLiteralCompare(kind, left, right) < 0
                      }
                      NonEmptyList.fromListUnsafe(sorted)
                    }
                  }

                // Compile cases in order, with a default branch for wildcards.
                def compileCases(
                    sigs: List[HeadSig],
                    mustMatch: Boolean
                ): F[Expr[B]] =
                  Defer[F].defer(sigs match {
                    case Nil =>
                      defaultRows match {
                        case Some(defaults) =>
                          compileRows(defaults, defaultOccs, mustMatch)
                        case None =>
                          Monad[F].pure(UnitExpr)
                      }
                    case sig :: rest =>
                      val caseMustMatch =
                        mustMatch &&
                          rest.isEmpty &&
                          defaultRows.isEmpty
                      buildCase(sig, caseMustMatch).flatMap {
                        case (cond, preLets, newRows, newOccs) =>
                          NonEmptyList.fromList(newRows) match {
                            case None => compileCases(rest, mustMatch)
                            case Some(newRowsNel) =>
                              val subMustMatch =
                                mustMatch
                              compileRows(newRowsNel, newOccs, subMustMatch).flatMap {
                                thenExpr =>
                                  cond match {
                                    case TrueConst =>
                                      Monad[F].pure(letMutAll(preLets, thenExpr))
                                    case _ =>
                                      val hasElse =
                                        rest.nonEmpty || defaultRows.nonEmpty

                                      val branchF: F[Expr[B]] =
                                        if (!hasElse)
                                          if (mustMatch)
                                            Monad[F].pure(always(cond, thenExpr))
                                          else
                                            Monad[F].pure(
                                              If(cond, thenExpr, UnitExpr)
                                            )
                                        else
                                          compileCases(rest, mustMatch).map {
                                            elseExpr =>
                                              If(cond, thenExpr, elseExpr)
                                          }

                                      branchF.map(letMutAll(preLets, _))
                                  }
                              }
                          }
                      }
                  })

                def compileLiteralTreeCases(
                    sortedLits: NonEmptyList[Lit],
                    mustMatch: Boolean
                ): F[Expr[B]] = {
                  def compileLiteralCase(lit: Lit): F[(Lit, Expr[B])] = {
                    val (newRows, _) =
                      minimizeSpecializedRows(LitSig(lit), rows, colIdx, 0)
                    val newOccs = occs.patch(colIdx, Nil, 1)
                    // Sorting only changes test order; specialization by `lit`
                    // still selects the exact original rows/rhs for that literal.
                    NonEmptyList.fromList(newRows) match {
                      case Some(newRowsNel) =>
                        compileRows(newRowsNel, newOccs, mustMatch).map((lit, _))
                      case None =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected literal specialization rows for $lit in $sigs"
                        )
                      // $COVERAGE-ON$
                    }
                  }

                  def fallbackExpr: F[Expr[B]] =
                    // Wildcard rows become `defaultRows` and represent `_`.
                    // We compile those once here as the shared fallback path.
                    defaultRows match {
                      case Some(defaults) =>
                        compileRows(defaults, defaultOccs, mustMatch)
                      case None =>
                        Monad[F].pure(UnitExpr)
                    }

                  def buildTree(
                      lits: Vector[(Lit, Expr[B])],
                      fallback: Expr[B]
                  ): Expr[B] =
                    if (lits.isEmpty) fallback
                    else if (lits.length == 1) {
                      val (lit, thenExpr) = lits.head
                      If(CompareLit(occ, CompareRel.Eq, lit), thenExpr, fallback)
                    } else {
                      // Keep the left branch as all literals <= pivot.
                      val leftSize = (lits.length + 1) / 2
                      val pivot = lits(leftSize - 1)._1
                      val leftTree = buildTree(lits.take(leftSize), fallback)
                      val rightTree = buildTree(lits.drop(leftSize), fallback)
                      If(CompareLit(occ, CompareRel.Lte, pivot), leftTree, rightTree)
                    }

                  (sortedLits.traverse(compileLiteralCase), fallbackExpr).mapN {
                    (compiledLits, fallback) =>
                      buildTree(compiledLits.toList.toVector, fallback)
                  }
                }

                def enumSwitchData(
                    sigs: List[HeadSig]
                ): Option[(List[Int], NonEmptyList[HeadSig.EnumSig])] =
                  NonEmptyList.fromList(sigs).flatMap { nel =>
                    nel
                      .traverse {
                        case enumSig @ EnumSig(_, _, _, _) =>
                          Some(enumSig)
                        case _ =>
                          None
                      }
                      .flatMap { enumSigs =>
                        val famArities = enumSigs.head.famArities
                        if (
                          (enumSigs.length >= SwitchVariantMinCases) &&
                          enumSigs.forall(_.famArities == famArities)
                        ) Some((famArities, enumSigs))
                        else None
                      }
                  }

                def compileSwitchCases(
                    famArities: List[Int],
                    enumSigs: NonEmptyList[HeadSig.EnumSig],
                    mustMatch: Boolean
                ): F[Expr[B]] = {
                  def compileCase(
                      enumSig: HeadSig.EnumSig
                  ): F[(Int, Expr[B])] =
                    enumSig match {
                      case EnumSig(_, variant, arity, _) =>
                        val (newRows, keepOffsets) =
                          minimizeSpecializedRows(enumSig, rows, colIdx, arity)
                        val fields = keepOffsets.map(i =>
                          GetEnumElement(occ, variant, i, arity, famArities)
                        )
                        val newOccs = occs.patch(colIdx, fields, 1)

                        NonEmptyList.fromList(newRows) match {
                          case None => Monad[F].pure((variant, UnitExpr))
                          case Some(newRowsNel) =>
                            val subMustMatch = mustMatch
                            compileRows(newRowsNel, newOccs, subMustMatch).map {
                              (variant, _)
                            }
                        }
                    }

                  val hasAllVariants = enumSigs.length == famArities.length
                  val defaultExprF: F[Option[Expr[B]]] =
                    defaultRows match {
                      case Some(defaults) =>
                        compileRows(defaults, defaultOccs, mustMatch).map(Some(_))
                      case None =>
                        if (!mustMatch && !hasAllVariants)
                          Monad[F].pure(Some(UnitExpr))
                        else Monad[F].pure(None)
                    }

                  (enumSigs.traverse(compileCase), defaultExprF).mapN {
                    (compiledCases, defaultExpr) =>
                      SwitchVariant(
                        occ,
                        famArities,
                        compiledCases,
                        defaultExpr
                      )
                  }
                }

                literalTreeLits(sigs) match {
                  case Some(sortedLits) =>
                    compileLiteralTreeCases(sortedLits, mustMatch)
                  case None             =>
                    enumSwitchData(sigs) match {
                      case Some((famArities, enumSigs)) =>
                        compileSwitchCases(famArities, enumSigs, mustMatch)
                      case None =>
                        compileCases(sigs, mustMatch)
                    }
                }
            }

          compiled.map(letAnons(occLets, _))
        })

      compileRows(rows0, arg :: Nil, topMustMatch)
    }

    // Use the matrix compiler for an orthogonal prefix and fall back to the
    // ordered compiler for a non-orthogonal suffix (string/list search
    // semantics). A small threshold avoids overhead on tiny matches.
    def exprWeight(expr: Expr[B]): Int = {
      def loopExpr(e: Expr[B]): Int =
        e match {
          case Lambda(captures, _, _, body) =>
            1 + captures.iterator.map(loopExpr).sum + loopExpr(body)
          case WhileExpr(cond, effectExpr, _) =>
            1 + loopBool(cond) + loopExpr(effectExpr)
          case App(fn, args) =>
            1 + loopExpr(fn) + args.iterator.map(loopExpr).sum
          case Let(_, value, in) =>
            1 + loopExpr(value) + loopExpr(in)
          case LetMut(_, in) =>
            1 + loopExpr(in)
          case If(cond, thenExpr, elseExpr) =>
            1 + loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
          case SwitchVariant(on, _, cases, default) =>
            1 + loopExpr(on) + cases.iterator
              .map { case (_, branch) =>
                loopExpr(branch)
              }
              .sum + default.fold(0)(loopExpr)
          case Always(cond, thenExpr) =>
            1 + loopBool(cond) + loopExpr(thenExpr)
          case PrevNat(of) =>
            1 + loopExpr(of)
          case _: CheapExpr[?] | MakeEnum(_, _, _) | MakeStruct(_) | ZeroNat |
              SuccNat =>
            1
        }

      def loopBool(b: BoolExpr[B]): Int =
        b match {
          case CompareLit(expr, _, _) =>
            1 + loopExpr(expr)
          case CompareInt(left, _, right) =>
            1 + loopExpr(left) + loopExpr(right)
          case CompareInt64(left, _, right) =>
            1 + loopExpr(left) + loopExpr(right)
          case CompareFloat64(left, _, right) =>
            1 + loopExpr(left) + loopExpr(right)
          case EqualsNat(expr, _) =>
            1 + loopExpr(expr)
          case And(left, right) =>
            1 + loopBool(left) + loopBool(right)
          case CheckVariant(expr, _, _, _) =>
            1 + loopExpr(expr)
          case CheckVariantSet(expr, _, _, _) =>
            1 + loopExpr(expr)
          case SetMut(_, expr) =>
            1 + loopExpr(expr)
          case LetBool(_, value, in) =>
            1 + loopExpr(value) + loopBool(in)
          case LetMutBool(_, in) =>
            1 + loopBool(in)
          case TrueConst =>
            1
        }

      loopExpr(expr)
    }

    def isTotalFallbackPattern(
        p: Pat
    ): Boolean =
      maybeSimple(normalizePattern(p)).nonEmpty

    def matrixFallbackMultiplicity(
        branches: NonEmptyList[MatchBranch]
    ): Int = {
      case class TaggedRow[+P](row: MatchRow[P], isFallback: Boolean)

      def dropWildColumnsTagged(
          rows: NonEmptyList[TaggedRow[HeadPat]],
          occs: List[CheapExpr[B]]
      ): (NonEmptyList[TaggedRow[HeadPat]], List[CheapExpr[B]]) = {
        val keepIdxs = occs.indices.filter { idx =>
          rows.exists(tr => tr.row.pats(idx) != Pattern.WildCard)
        }.toList

        if (keepIdxs.length == occs.length) (rows, occs)
        else {
          val newRows = rows.map { tr =>
            val ps = keepIdxs.map(tr.row.pats(_))
            tr.copy(row = tr.row.copy(pats = ps))
          }
          val newOccs = keepIdxs.map(occs(_))
          (newRows, newOccs)
        }
      }

      def specializeTaggedRows(
          sig: HeadSig,
          rows: List[TaggedRow[HeadPat]],
          colIdx: Int,
          arity: Int
      ): List[TaggedRow[Pat]] =
        rows.flatMap { tr =>
          specializeRows(sig, tr.row :: Nil, colIdx, arity)
            .map(r => TaggedRow(r, tr.isFallback))
        }

      val dummyMut: LocalAnonMut = LocalAnonMut(Long.MinValue)

      def minimizeAlreadySpecializedTaggedRows(
          rows: List[TaggedRow[Pat]],
          colIdx: Int,
          arity: Int
      ): (List[TaggedRow[Pat]], List[Int]) = {
        val keepOffsets = specializedKeepOffsets(rows.map(_.row), colIdx, arity)
        if (keepOffsets.length == arity) (rows, keepOffsets)
        else {
          val trimmedRows = rows.map { tr =>
            tr.copy(
              row = tr.row.copy(
                pats = trimSpecializedPats(
                  tr.row.pats,
                  colIdx,
                  arity,
                  keepOffsets
                )
              )
            )
          }
          (trimmedRows, keepOffsets)
        }
      }

      def minimizeSpecializedTaggedRows(
          sig: HeadSig,
          rows: List[TaggedRow[HeadPat]],
          colIdx: Int,
          arity: Int
      ): (List[TaggedRow[Pat]], List[Int]) =
        minimizeAlreadySpecializedTaggedRows(
          specializeTaggedRows(sig, rows, colIdx, arity),
          colIdx,
          arity
        )

      def specializeTaggedCase(
          sig: HeadSig,
          rows: List[TaggedRow[HeadPat]],
          occ: CheapExpr[B],
          occs: List[CheapExpr[B]],
          colIdx: Int
      ): (List[TaggedRow[Pat]], List[CheapExpr[B]]) =
        sig match {
          case EnumSig(_, v, s, f) =>
            val (newRows, keepOffsets) =
              minimizeSpecializedTaggedRows(sig, rows, colIdx, s)
            val fields = keepOffsets.map(i => GetEnumElement(occ, v, i, s, f))
            (newRows, occs.patch(colIdx, fields, 1))
          case StructSig(_, s) =>
            val (newRows, keepOffsets) =
              minimizeSpecializedTaggedRows(sig, rows, colIdx, s)
            val fields = keepOffsets.map(i => GetStructElement(occ, i, s))
            (newRows, occs.patch(colIdx, fields, 1))
          case LitSig(_) | ZeroSig =>
            val newRows = specializeTaggedRows(sig, rows, colIdx, 0)
            (newRows, occs.patch(colIdx, Nil, 1))
          case SuccSig =>
            val newRows = specializeTaggedRows(sig, rows, colIdx, 1)
            (newRows, occs.patch(colIdx, dummyMut :: Nil, 1))
        }

      def compileRowsCount(
          rowsIn: NonEmptyList[TaggedRow[Pat]],
          occsIn: List[CheapExpr[B]],
          mustMatch: Boolean
      ): Int = {
        val expanded = rowsIn.flatMap { tr =>
          normalizeRow(tr.row, occsIn, dummyMut, None)
            .map(row => tr.copy(row = row))
        }
        val (rowsNel, occs) = dropWildColumnsTagged(expanded, occsIn)

        rowsNel match {
          case NonEmptyList(TaggedRow(MatchRow(p0, g0, _, _), isFallback), tail)
              if p0.forall(_ == Pattern.WildCard) =>
            val thisLeaf = if (isFallback) 1 else 0
            g0 match {
              case None =>
                thisLeaf
              case Some(_) =>
                NonEmptyList.fromList(tail) match {
                  case Some(tailRows) =>
                    thisLeaf + compileRowsCount(tailRows, occs, mustMatch = false)
                  case None =>
                    thisLeaf
                }
            }
          case _ =>
            val (colIdx, sigs) = chooseColumnByScore(rowsNel.map(_.row))
            val rows = rowsNel.toList
            val occ = occs(colIdx)
            val defaultRows =
              NonEmptyList.fromList(
                rows.mapFilter { tr =>
                  if (tr.row.pats(colIdx) == Pattern.WildCard)
                    Some(tr.copy(row = tr.row.patchPats(colIdx, Nil)))
                  else None
                }
              )
            val defaultOccs = occs.patch(colIdx, Nil, 1)

            def compileCasesCount(
                sigs: List[HeadSig],
                mustMatch: Boolean
            ): Int =
              sigs match {
                case Nil =>
                  defaultRows match {
                    case Some(defaults) =>
                      compileRowsCount(defaults, defaultOccs, mustMatch)
                    case None =>
                      0
                  }
                case sig :: rest =>
                  val (newRows, newOccs) =
                    specializeTaggedCase(sig, rows, occ, occs, colIdx)
                  NonEmptyList.fromList(newRows) match {
                    case None => compileCasesCount(rest, mustMatch)
                    case Some(newRowsNel) =>
                      val subMustMatch =
                        mustMatch && newRowsNel.forall(_.row.guard.isEmpty)
                      val thenCount =
                        compileRowsCount(newRowsNel, newOccs, subMustMatch)
                      val hasElse = rest.nonEmpty || defaultRows.nonEmpty
                      if (hasElse) thenCount + compileCasesCount(rest, mustMatch)
                      else thenCount
                  }
              }

            compileCasesCount(sigs, mustMatch)
        }
      }

      val rows0 = branches.zipWithIndex.map { case (branch, idx) =>
        TaggedRow(MatchRow.fromBranch(branch), idx == branches.length - 1)
      }
      compileRowsCount(
        rows0,
        Local(Identifier.Name("bsts_fallback_probe")) :: Nil,
        mustMatch = true
      )
    }

    def shouldPreferOrderedTerminalFallback(
        branches: NonEmptyList[MatchBranch]
    ): Boolean = {
      val MinRhsWeight = 20
      val hasTerminalFallback =
        branches.tail.nonEmpty &&
          branches.last.guard.isEmpty &&
          isTotalFallbackPattern(branches.last.pattern)

      hasTerminalFallback &&
      exprWeight(branches.last.rhs) >= MinRhsWeight &&
      matrixFallbackMultiplicity(branches) > 1
    }

    def matchExpr(
        arg: Expr[B],
        tmp: F[Long],
        branches: NonEmptyList[MatchBranch]
    ): F[Expr[B]] = {
      // Pattern bindings are made in sequence and read the scrutinee, so the
      // scrutinee must not read a name a pattern binds (`match t: case
      // Node(t, r)`): such a scrutinee is bound to an anonymous local first.
      lazy val rebound: Set[Bindable] =
        branches.toList.iterator.flatMap { branch =>
          branch.pattern.names.iterator ++ (branch.guard match {
            case Some(ScopedMatchBranchGuard(_, guardPat, _)) =>
              guardPat.names.iterator
            case _ =>
              Iterator.empty
          })
        }.toSet

      def bindsWholeRoot(
          p: Pat
      ): Boolean =
        p match {
          case Pattern.Var(_) | Pattern.Named(_, _) => true
          case Pattern.Annotation(inner, _)          => bindsWholeRoot(inner)
          case Pattern.Union(h, tail) =>
            bindsWholeRoot(h) && tail.forall(bindsWholeRoot)
          case _                                    => false
        }

      val wholeRootBindBranches =
        branches.toList.count(branch => bindsWholeRoot(branch.pattern))

      // Heuristic: only pay the matrix setup cost if we can prune a few
      // orthogonal cases before falling back.
      val orthoThreshold = 4

      // Is p the pattern of the Predef constructor cname with no params?
      def isPredefNullary(p: Pat, cname: Constructor): Boolean =
        p match {
          case Pattern.PositionalStruct(rc, Nil) =>
            (rc.pack == PackageName.PredefName) && (rc.cons == cname)
          case _ =>
            false
        }

      def boolSelectorBranches(
          bs: NonEmptyList[MatchBranch]
      ): Option[(Expr[B], Expr[B])] = {
        val trueCons = PredefNames.True
        val falseCons = PredefNames.False

        def normalizedNoNames(
            p: Pat
        ): Option[Pat] = {
          val p1 = normalizePattern(p)
          if (p1.names.isEmpty) Some(p1)
          else None
        }

        def isTrue(p: Pat): Boolean =
          isPredefNullary(p, trueCons)

        def isFalseOrWild(
            p: Pat
        ): Boolean =
          isPredefNullary(p, falseCons) || (p == Pattern.WildCard)

        bs.toList match {
          case MatchBranch(p1, None, ifTrue) :: MatchBranch(p2, None, ifFalse) :: Nil =>
            (normalizedNoNames(p1), normalizedNoNames(p2)) match {
              case (Some(np1), Some(np2)) if isTrue(np1) && isFalseOrWild(np2) =>
                Some((ifTrue, ifFalse))
              case (Some(np1), Some(np2)) if isPredefNullary(np1, falseCons) && (
                    isTrue(np2) || (np2 == Pattern.WildCard)
                  ) =>
                Some((ifFalse, ifTrue))
              case _ =>
                None
            }
          case _ =>
            None
        }
      }

      def comparisonSelectorBranches(
          selectorExpr: Expr[B],
          bs: NonEmptyList[MatchBranch]
      ): Option[F[Expr[B]]] = {
        val ltCons = PredefNames.LT
        val eqCons = PredefNames.EQ
        val gtCons = PredefNames.GT

        def normalizedNoNames(
            p: Pat
        ): Option[Pat] = {
          val p1 = normalizePattern(p)
          if (p1.names.isEmpty) Some(p1)
          else None
        }

        def patternVariants(
            p: Pat
        ): Option[Set[Int]] =
          p match {
            case Pattern.WildCard =>
              Some(comparisonTrueVariants)
            case _ if isPredefNullary(p, ltCons) =>
              Some(Set(0))
            case _ if isPredefNullary(p, eqCons) =>
              Some(Set(1))
            case _ if isPredefNullary(p, gtCons) =>
              Some(Set(2))
            case Pattern.Union(head, tail) =>
              (head :: tail.toList).traverse(patternVariants).map(_.foldLeft(Set.empty[Int])(_ union _))
            case _ =>
              None
          }

        def literalBoolValue(expr: Expr[B]): Option[Boolean] =
          expr match {
            case TrueExpr  => Some(true)
            case FalseExpr => Some(false)
            case _         => None
          }

        val trueVariantsOpt =
          bs.toList
            .foldLeft(Option((comparisonTrueVariants, Set.empty[Int]))) {
              case (accOpt, MatchBranch(pattern, None, rhs)) =>
                for {
                  acc <- accOpt
                  (remaining, trueVariants) = acc
                  normalized <- normalizedNoNames(pattern)
                  variants <- patternVariants(normalized)
                  branchValue <- literalBoolValue(rhs)
                } yield {
                  val covered = remaining intersect variants
                  val nextTrueVariants =
                    if (branchValue) trueVariants union covered else trueVariants
                  (remaining diff covered, nextTrueVariants)
                }
              case _ =>
                None
            }
            .collect { case (remaining, trueVariants) if remaining.isEmpty =>
              trueVariants
            }

        for {
          trueVariants <- trueVariantsOpt
          (domain, left, right) <- cmpBuiltinArgs(selectorExpr)
        } yield {
          comparisonObservation(trueVariants) match {
            case Left(value) =>
              lowerConstantBool(value)
            case Right(rel)  =>
              lowerBooleanCompare(domain, left, rel, right)
          }
        }
      }

      // A guard sees a pattern's matches in backtracking order, where the
      // arms of an earlier union vary slower than those of a later one. The
      // matrix compiler splits a nested union only when it specializes that
      // column, so with two unions it tries their arms in an order its
      // column choice picks, which later branches can change. With one
      // union, or no guard, every order finds the same first match.
      def guardSeesSeveralUnions(branch: MatchBranch): Boolean =
        branch.guard.nonEmpty && (unionCount(branch.pattern) > 1)

      def maybeMatrix(
          arg: CheapExpr[B],
          branches: NonEmptyList[MatchBranch],
          rootInlined: Option[InlinedStructRoot]
      ): F[Expr[B]] =
        if (
          branches.exists(b => b.hasScopedGuard || guardSeesSeveralUnions(b)) ||
          shouldPreferOrderedTerminalFallback(branches)
        )
          matchExprOrderedCheap(arg, branches, rootInlined)
        else
          matchExprMatrixCheap(arg, branches, rootInlined)

      def compileWithCheapArg(
          arg: CheapExpr[B],
          branches: NonEmptyList[MatchBranch],
          rootInlined: Option[InlinedStructRoot]
      ): F[Expr[B]] = Defer[F].defer {
        boolSelectorBranches(branches) match {
          case Some((ifTrue, ifFalse)) =>
            guardToBoolExpr(arg).map(If(_, ifTrue, ifFalse))
          case None =>
            val (orthoPrefix, nonOrthoSuffix) =
              branches.toList.span(branch => !isNonOrthogonal(branch.pattern))
            val maybeNonOrthoSuffix = NonEmptyList.fromList(nonOrthoSuffix)

            maybeNonOrthoSuffix match {
              case None =>
                maybeMatrix(arg, branches, rootInlined)
              case Some(suffixNel) if orthoPrefix.length >= orthoThreshold =>
                matchExprOrderedCheap(arg, suffixNel, rootInlined).flatMap {
                  fallbackExpr =>
                    val combinedNel = NonEmptyList.ofInitLast(
                      orthoPrefix,
                      MatchBranch(Pattern.WildCard, None, fallbackExpr)
                    )
                    compileWithCheapArg(arg, combinedNel, rootInlined)
                }
              case _ =>
                matchExprOrderedCheap(arg, branches, rootInlined)
            }
        }
      }

      val maybeBoolBranches = boolSelectorBranches(branches)
      val maybeComparisonBranches = comparisonSelectorBranches(arg, branches)

      def compileWithoutInlining: F[Expr[B]] =
        maybeBoolBranches match {
          case Some((ifTrue, ifFalse)) =>
            guardToBoolExpr(arg).map(If(_, ifTrue, ifFalse))
          case None =>
            maybeComparisonBranches.getOrElse {
              maybeMemo(
                arg,
                tmp,
                cheap => !rebound.exists(Expr.referencesBindable(cheap, _))
              ) { (arg: CheapExpr[B]) =>
                compileWithCheapArg(arg, branches, None)
              }
            }
        }

      // phase-1 policy: if multiple branches bind the whole root, keep eager root allocation
      if (wholeRootBindBranches > 1 || maybeBoolBranches.nonEmpty || maybeComparisonBranches.nonEmpty)
        compileWithoutInlining
      else {
        prepareInlinedStructRoot(arg, rebound).flatMap {
          case Some((argLets, inlinedRoot)) =>
            makeAnon
              .map(LocalAnon(_))
              .flatMap { rootOcc =>
                compileWithCheapArg(rootOcc, branches, Some(inlinedRoot))
              }
              .map(letAnons(argLets, _))
          case None =>
            compileWithoutInlining
        }
      }
    }

    loopLetVal(name, te, rec, LambdaState(None, Map.empty))
  }

  // toy matcher to see the structure
  // Left means match any number of items, like *_
  def matchList[A, B: Monoid](
      items: List[A],
      pattern: List[Either[List[A] => B, A => Option[B]]]
  ): Option[B] =
    pattern match {
      case Nil =>
        if (items.isEmpty) Some(Monoid[B].empty)
        else None
      case Right(fn) :: pt =>
        items match {
          case ih :: it =>
            fn(ih) match {
              case None    => None
              case Some(b) => matchList(it, pt).map(Monoid[B].combine(b, _))
            }
          case Nil => None
        }

      case Left(lstFn) :: Nil =>
        Some(lstFn(items))

      case Left(lstFn) :: (pt @ (Left(_) :: _)) =>
        // it is ambiguous how much to absorb
        // so, just assume lstFn gets nothing
        matchList(items, pt)
          .map(Monoid.combine(lstFn(Nil), _))

      case Left(lstFn) :: (pt @ (Right(_) :: _)) =>
        var revLeft: List[A] = Nil
        var it = items
        var result: Option[B] = None
        // this cannot match an empty list
        while (result.isEmpty && it.nonEmpty) {
          matchList(it, pt) match {
            case Some(rb) =>
              val leftB = lstFn(revLeft.reverse)
              result = Some(Monoid[B].combine(leftB, rb))
            case None =>
              revLeft = it.head :: revLeft
              it = it.tail
          }
        }
        result
      /*
       * The above should be an imperative version
       * of this code. The imperative code
       * is easier to translate into low level
       * instructions
        items
          .to(LazyList)
          .mapWithIndex { (a, idx) => afn(a).map((_, idx)) }
          .collect { case Some(m) => m }
          .flatMap { case (b, idx) =>
            val left = items.take(idx)
            val leftB = Monoid[B].combine(lstFn(left), b)

            val right = items.drop(idx + 1)
            matchList(right, pt)
              .map { br =>
                Monoid[B].combine(leftB, br)
              }
          }
          .headOption
       */
    }

  /** return the expanded product of sums
    */
  def product[A1](
      sum: NonEmptyList[NonEmptyList[A1]]
  )(prod: (A1, A1) => A1): NonEmptyList[A1] =
    sum match {
      case NonEmptyList(h, Nil) =>
        // this (a1 + a2 + a3) case
        h
      case NonEmptyList(h0, h1 :: tail) =>
        val rightProd = product(NonEmptyList(h1, tail))(prod)
        // (a0 + a1 + ...) * rightProd
        // = a0 * rightProd + a1 * rightProd + ...
        for {
          ai <- h0
          r <- rightProd
        } yield prod(ai, r)
    }

}
