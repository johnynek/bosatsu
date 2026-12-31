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
          1 + captures.length + loopExpr(body)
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
          1 + loopExpr(on) + cases.iterator.map { case (_, branch) =>
            loopExpr(branch)
          }.sum + default.fold(0)(loopExpr)
        case Always(cond, thenExpr) =>
          1 + loopBool(cond) + loopExpr(thenExpr)
        case s: StringSlice[A] => 1 + s.inputs.size
        case PrevNat(of)       =>
          1 + loopExpr(of)
        case _: CheapExpr[?] | MakeEnum(_, _, _) | MakeStruct(_) | ZeroNat |
            SuccNat =>
          1
      }

    def loopBool(b: BoolExpr[A]): Int =
      b match {
        case Compare(_, left, _, right) =>
          1 + loopExpr(left) + loopExpr(right)
        case EqualsNat(expr, _) =>
          1 + loopExpr(expr)
        case And(left, right) =>
          1 + loopBool(left) + loopBool(right)
        case CheckVariantSet(expr, _, _, _) =>
          1 + loopExpr(expr)
        case s: StringTest[A] => 1 + s.inputs.size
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

  /** Cost estimate for inlining and loop hoisting. This includes some
    * computations outside CheapExpr, such as a single predecessor step. Check
    * Expr.isStable separately before moving work across writes.
    */
  def isTriviallyCheap[A](value: Expr[A]): Boolean =
    value match {
      case _: CheapExpr[?] =>
        true
      // A decrement of an existing operand is usually cheap even on
      // backends that may allocate the result.
      case PrevNat(_: CheapExpr[A]) => true
      case cons: ConsExpr           =>
        cons.arity == 0
      case _ =>
        false
    }

  /** Find callees whose dispatch can be prepared once on entry to a loop. Pass
    * only mutable cells known to be initialized before the loop. Use the
    * resulting predicate for calls in this loop, outside nested lambda bodies.
    * Their parameters and closure slots have their own scope.
    */
  def stableLoopCallees[A](
      loop: Expr[A],
      initialized: Set[LocalAnonMut]
  ): Expr[A] => Boolean = {
    // Exclude any binding shadowed or written anywhere in the loop.
    val excluded = ExprTraversal.foldNodes(loop, Set.empty[Expr[Nothing]]) {
      case (acc, Let(name, _, _))     => acc + name.fold(identity, Local(_))
      case (acc, LetBool(name, _, _)) => acc + name.fold(identity, Local(_))
      case (acc, LetMut(m, _))        => acc + m
      case (acc, LetMutBool(m, _))    => acc + m
      case (acc, t: StringTest[A])    => acc ++ t.outputs
      case (acc, SetMut(m, _))        => acc + m
      case (acc, _)                   => acc
    }

    (fn: Expr[A]) =>
      fn match {
        case m: LocalAnonMut                  => initialized(m) && !excluded(m)
        case name: Local                      => !excluded(name)
        case anon: LocalAnon                  => !excluded(anon)
        case ClosureSlot(_) | Global(_, _, _) => true
        case _                                => false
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
          cases.foldLeft(acc1) { case (accN, (_, branch)) =>
            loopExpr(branch, accN)
          }
        case Always(cond, thenExpr) =>
          loopExpr(thenExpr, loopBool(cond, acc))
        case s: StringSlice[A] =>
          s.inputs.foldLeft(acc)((a, x) => loopExpr(x, a))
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
            CursorZero | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
            ZeroNat =>
          acc
      }

    def loopCheap(ex: CheapExpr[A], acc: Set[Bindable]): Set[Bindable] =
      loopExpr(ex, acc)

    def loopBool(ex: BoolExpr[A], acc: Set[Bindable]): Set[Bindable] =
      ex match {
        case Compare(_, left, _, right) =>
          loopCheap(right, loopCheap(left, acc))
        case EqualsNat(expr, _) =>
          loopCheap(expr, acc)
        case And(left, right) =>
          loopBool(right, loopBool(left, acc))
        case CheckVariantSet(expr, _, _, _) =>
          loopCheap(expr, acc)
        case s: StringTest[A] =>
          s.inputs.foldLeft(acc)((a, x) => loopExpr(x, a))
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
