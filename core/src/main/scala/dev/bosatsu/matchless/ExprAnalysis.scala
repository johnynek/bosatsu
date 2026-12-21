package dev.bosatsu.matchless

import Expr.foldApp2
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.Identifier

object ExprAnalysis {
  private[matchless] def freshSyntheticNames(
      prefix: String,
      count: Int,
      usedNames: Set[Bindable]
  ): List[Bindable] =
    Identifier.Bindable
      .freshPrefixedSyntheticIterator(prefix, usedNames)
      .take(count)
      .toList

  def exprWeight[A](expr: Expr[A]): Int = {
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

  def isTriviallyCheap[A](value: Expr[A]): Boolean =
    value match {
      case _: CheapExpr[?] =>
        true
      case cons: ConsExpr =>
        cons.arity == 0
      case _ =>
        false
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
}
