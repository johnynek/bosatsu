package dev.bosatsu.matchless

import Expr.{TrueExpr, hasSideEffect, isTrueExpr}
import ExprAnalysis.{exprWeight, isTriviallyCheap}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.StackSafe

object HoistInvariantLoopLets {
  private val HoistInvariantLoopLetsMinWeight: Int = 4

  // Hoist loop-invariant leading lets out of canonical recursion loops.
  def hoistInvariantLoopLets[A](expr: Expr[A]): Expr[A] = {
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
}
