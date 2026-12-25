package dev.bosatsu.matchless

import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{Identifier, Lit, PackageName, RecursionKind, Require}

import cats.implicits._

// Expr and BoolExpr refer to each other, and their sealed subclasses
// must be defined in the same source file.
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
              GetEnumElement(argL, variantL, indexL, sizeL, famAritiesL),
              GetEnumElement(argR, variantR, indexR, sizeR, famAritiesR)
            ) =>
          val c1 = compareExpr(argL, argR)
          if (c1 != 0) c1
          else {
            val c2 = java.lang.Integer.compare(variantL, variantR)
            if (c2 != 0) c2
            else {
              val c3 = java.lang.Integer.compare(indexL, indexR)
              if (c3 != 0) c3
              else {
                val c4 = java.lang.Integer.compare(sizeL, sizeR)
                if (c4 != 0) c4
                // Other variants determine whether this field follows a tag in C.
                else Order[List[Int]].compare(famAritiesL, famAritiesR)
              }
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

  def canonicalLambda[A](fn: Lambda[A]): Lambda[A] =
    if (isIdentity(fn)) Identity else fn

  // Matchless retains the right-deep binary application shape of TypedExpr.
  def foldApp2[A, B](root: Expr[A], initial: B)(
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

  def flattenApp2[A](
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

  def always[A](cond: BoolExpr[A], thenExpr: Expr[A]): Expr[A] =
    if (hasSideEffect(cond)) Always(cond, thenExpr)
    else thenExpr

  private[matchless] val boolFamArities = 0 :: 0 :: Nil

  val FalseExpr: Expr[Nothing] = MakeEnum(0, 0, boolFamArities)
  val TrueExpr: Expr[Nothing] = MakeEnum(1, 0, boolFamArities)
  val UnitExpr: Expr[Nothing] = MakeStruct(0)

  def isTrueExpr[A](e: CheapExpr[A]): BoolExpr[A] =
    CheckVariant(e, 1, 0, boolFamArities)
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
object LetMut {
  private[matchless] def bindAll[A](
      binds: List[LocalAnonMut],
      in: Expr[A]
  ): Expr[A] =
    binds.foldRight(in) { case (anon, rest) =>
      // TODO: sometimes we generate code like
      // LetMut(x, Always(SetMut(x, y), f))
      // with no side effects in y or f
      // this would be better written as
      // Let(x, y, f)
      LetMut(anon, rest)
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

case class If[A](cond: BoolExpr[A], thenExpr: Expr[A], elseExpr: Expr[A])
    extends Expr[A] {
  def flatten: (NonEmptyList[(BoolExpr[A], Expr[A])], Expr[A]) = {
    @annotation.tailrec
    def combine(
        expr: Expr[A],
        rev: NonEmptyList[(BoolExpr[A], Expr[A])]
    ): (NonEmptyList[(BoolExpr[A], Expr[A])], Expr[A]) =
      expr match {
        case If(c, t, e) => combine(e, (c, t) :: rev)
        case last        => (rev.reverse, last)
      }

    combine(elseExpr, NonEmptyList.one((cond, thenExpr)))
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

  private[matchless] def setAll[A](
      ls: List[(LocalAnonMut, Expr[A])],
      ret: Expr[A]
  ): Expr[A] =
    ls.foldRight(ret) { case ((l, e), r) =>
      Always(SetMut(l, e), r)
    }
}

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

type ExprOrBool[A] = Expr[A] | BoolExpr[A]
