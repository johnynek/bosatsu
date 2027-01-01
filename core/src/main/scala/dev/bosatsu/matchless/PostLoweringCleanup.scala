package dev.bosatsu.matchless

import ExprAnalysis.exprWeight
import HoistInvariantLoopLets.hoistInvariantLoopLets
import ReuseConstructors.reuseConstructors
import SimplifyKnownConditions.simplifyKnownConditions
import SinkBranchOnlyLets.sinkBranchOnlyLets
import TestComparisonsDirectly.testComparisonsDirectly
import cats.Order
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
  ): Expr[A] =
    iterate(expr)(postLoweringCleanupRound(_, localPassOptions, phase, topLevel))

  private[matchless] def iterate[A: Order](expr: Expr[A])(
      round: Expr[A] => Expr[A]
  ): Expr[A] = {
    def bestExpr(current: Expr[A], earlier: List[Expr[A]]): Expr[A] = {
      // Structural ordering only breaks ties in a cycle. If comparing two
      // equally light trees is too deep, keep the existing choice.
      val order: Order[Expr[A]] = Order.by(e => (exprWeight(e), e))
      earlier.foldLeft(current) { (best, candidate) =>
        if (StackSafe.onStackOverflow(order.lt(candidate, best))(false)) candidate
        else best
      }
    }

    // With at most four rounds, the list holds at most three earlier
    // expressions to check. Most rounds need only the current expression.
    @annotation.tailrec
    def loop(
        current: Expr[A],
        roundsLeft: Int,
        earlier: List[Expr[A]]
    ): Expr[A] =
      if (roundsLeft <= 0) current
      else {
        val next = round(current)
        // Keep the original binder names when a round only renames them.
        if (Alpha.eqv(next, current)) current
        else if (earlier.exists(Alpha.eqv(_, next))) bestExpr(current, earlier)
        else loop(next, roundsLeft - 1, current :: earlier)
      }

    loop(expr, PostLoweringCleanupMaxRounds, Nil)
  }
}
