package dev.bosatsu.matchless

import ExprAnalysis.exprWeight
import HoistInvariantLoopLets.hoistInvariantLoopLets
import ReuseConstructors.reuseConstructors
import SimplifyKnownConditions.simplifyKnownConditions
import SinkBranchOnlyLets.sinkBranchOnlyLets
import TestComparisonsDirectly.testComparisonsDirectly
import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.StackSafe

// Only the cleanup immediately before publishing a global summary folds
// arithmetic. Both phases fold the Int-to-Int64 literal conversions.
enum CleanupPhase derives CanEqual {
  case Local, AfterGlobalInlining
}

object PostLoweringCleanup {
  private val PostLoweringCleanupMaxRounds = 4

  private def postLoweringCleanupRound[A: Order](
      expr: Expr[A],
      localPassOptions: LocalPassOptions,
      phase: CleanupPhase,
      topLevel: Option[Global[A]]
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

    val simplified =
      simplifyKnownConditions(testComparisonsDirectly(branchSunk), phase, topLevel)
    SplitEnumProjections(simplified)
  }

  def postLoweringCleanup[A: Order](
      expr: Expr[A],
      localPassOptions: LocalPassOptions,
      phase: CleanupPhase
  ): Expr[A] =
    postLoweringCleanup(expr, localPassOptions, phase, None)

  private[matchless] def postLoweringCleanup[A: Order](
      expr: Expr[A],
      localPassOptions: LocalPassOptions,
      phase: CleanupPhase,
      topLevel: Option[Global[A]]
  ): Expr[A] = {
    val structuralOrder = summon[Order[Expr[A]]]
    val cleanupOrder: Order[Expr[A]] =
      Order.by((expr: Expr[A]) => (exprWeight(expr), expr))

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
        // Passes allocate fresh ids for new binders. Keep the others stable
        // so an unchanged round compares equal even when it contains cells.
        val next = postLoweringCleanupRound(current, localPassOptions, phase, topLevel)
        if (structurallyEqual(next, current)) current
        else {
          if (seen.exists(prev => structurallyEqual(prev, next)))
            bestExpr(NonEmptyList(next, seen))
          else loop(next, roundsLeft - 1, next :: seen)
        }
      }

    loop(expr, PostLoweringCleanupMaxRounds, expr :: Nil)
  }
}
