package dev.bosatsu

import InlineBenefitModel.{
  ArgSummary,
  CallSiteSummary,
  InlineBudget,
  MaxDefinitionInlineBudget,
  ParamSummary,
  TinyCallWeightBudget,
  callInlineBudgetCost,
  definitionInlineBudget,
  shouldInlineCall
}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class InlineBenefitModelTest extends munit.ScalaCheckSuite {
  // A parameter the callee only stores in a closure, as `default` in
  // `get_or(xs, idx, default) = get_or_else(xs, idx, _ -> default)`:
  // one eager use that is neither a call nor a cheap position.
  private val capturedOnce =
    ParamSummary(
      totalUses = 1,
      eagerUses = 1,
      branchOnlyUses = 0,
      directCalleeUses = 0,
      nonDirectCalleeUses = 1,
      cheapPositionUses = 0
    )

  private def call(
      weight: Int,
      makesClosureStatic: Boolean,
      movesLambdaIntoClosure: Boolean = false
  ): CallSiteSummary =
    CallSiteSummary(
      calleeWeight = weight,
      containsLoopLike = false,
      exposesBranching = false,
      exposesFollowOnReduction = false,
      makesClosureStatic = makesClosureStatic,
      movesLambdaIntoClosure = movesLambdaIntoClosure,
      args = Vector(
        ArgSummary(
          demand = capturedOnce,
          isCheap = true,
          resolvesToLambda = false,
          isKnownDirectCallee = false,
          isKnownValue = true
        )
      )
    )

  test(
    "making a closure static pays for inlining a callee under the size limit"
  ) {
    // A known argument that is only captured earns nothing by itself:
    // inlining would move the allocation into the caller and save nothing.
    assert(!shouldInlineCall(call(weight = 12, makesClosureStatic = false)))
    assert(shouldInlineCall(call(weight = 12, makesClosureStatic = true)))
    // The benefit is 5 and the size penalty is weight / 16, so one saved
    // allocation does not buy a copy of a callee of the largest size.
    assert(shouldInlineCall(call(weight = 79, makesClosureStatic = true)))
    assert(!shouldInlineCall(call(weight = 80, makesClosureStatic = true)))
  }

  test(
    "moving a lambda into the closure that calls it pays for inlining a callee under the size limit"
  ) {
    // The parameter is captured once here too, as `fn` in
    // `foldl(ary, init, fn) = foldl_idx(ary, init, (acc, x, _) -> fn(acc, x))`.
    // It is one saved allocation, scored as the static closure is.
    def moved(weight: Int): CallSiteSummary =
      call(weight, makesClosureStatic = false, movesLambdaIntoClosure = true)
    assert(shouldInlineCall(moved(12)))
    assert(shouldInlineCall(moved(79)))
    assert(!shouldInlineCall(moved(80)))
    assert(moved(12).savesClosure)
    assert(call(12, makesClosureStatic = true).savesClosure)
    assert(!call(12, makesClosureStatic = false).savesClosure)
    // A callee that does both saves two, and still not the largest size.
    val both =
      call(79, makesClosureStatic = true, movesLambdaIntoClosure = true)
    assert(shouldInlineCall(both))
    assert(!shouldInlineCall(both.copy(calleeWeight = 81)))
  }

  // What the budget reads of a call: the callee's weight and the flags.
  private def site(
      weight: Int,
      makesClosureStatic: Boolean,
      containsLoopLike: Boolean,
      exposesBranching: Boolean,
      movesLambdaIntoClosure: Boolean = false
  ): CallSiteSummary =
    CallSiteSummary(
      calleeWeight = weight,
      containsLoopLike = containsLoopLike,
      exposesBranching = exposesBranching,
      exposesFollowOnReduction = false,
      makesClosureStatic = makesClosureStatic,
      movesLambdaIntoClosure = movesLambdaIntoClosure,
      args = Vector.empty
    )

  // The calls of `sites`, in order, that `budget` pays for, and what is
  // left after them. A call that is refused spends nothing.
  private def payAll(
      budget: InlineBudget,
      sites: List[CallSiteSummary]
  ): (InlineBudget, List[CallSiteSummary]) = {
    val (left, paidRev) =
      sites.foldLeft((budget, List.empty[CallSiteSummary])) {
        case ((budget, paid), site) =>
          budget.pay(site).fold((budget, paid))((_, site :: paid))
      }
    (left, paidRev.reverse)
  }

  test(
    "every call that makes a closure static is paid for when the definition weighs as much as their callees"
  ) {
    // Bosatsu/Dict::two_dict_laws when this was added: a definition of
    // weight 1,432 with 22 calls of forall_Prop, whose weight is 32.
    val definitionWeight = 1432
    val calls = 22
    val budget = InlineBudget.forDefinition(definitionWeight)
    assertEquals(budget, InlineBudget(ordinary = 12, savedClosureWeight = 1432))

    def thatMany(makesClosureStatic: Boolean): List[CallSiteSummary] =
      List.fill(calls)(
        site(
          32,
          makesClosureStatic,
          containsLoopLike = false,
          exposesBranching = false
        )
      )

    // Without the allowance each costs 1 + 32 / 12 = 3 of the 12.
    val (leftOrdinary, paidOrdinary) = payAll(budget, thatMany(false))
    assertEquals(paidOrdinary.length, 4)
    assertEquals(
      leftOrdinary,
      InlineBudget(ordinary = 0, savedClosureWeight = 1432)
    )

    val (leftStatic, paidStatic) = payAll(budget, thatMany(true))
    assertEquals(paidStatic.length, calls)
    assertEquals(
      leftStatic,
      InlineBudget(ordinary = 12, savedClosureWeight = 1432 - (calls * 32))
    )
  }

  test(
    "a call that makes a closure static spends the allowance first, then the ordinary budget"
  ) {
    val call = site(
      30,
      makesClosureStatic = true,
      containsLoopLike = false,
      exposesBranching = false
    )
    val budget = InlineBudget.forDefinition(70)
    assertEquals(budget, InlineBudget(ordinary = 31, savedClosureWeight = 70))

    val once = budget.pay(call)
    assertEquals(
      once,
      Some(InlineBudget(ordinary = 31, savedClosureWeight = 40))
    )
    val twice = once.flatMap(_.pay(call))
    assertEquals(
      twice,
      Some(InlineBudget(ordinary = 31, savedClosureWeight = 10))
    )
    // 10 is less than 30, so this one costs 1 + 30 / 12 = 3 like any call.
    val thrice = twice.flatMap(_.pay(call))
    assertEquals(
      thrice,
      Some(InlineBudget(ordinary = 28, savedClosureWeight = 10))
    )

    // Neither can pay: the call stays a call and nothing is spent.
    assertEquals(
      InlineBudget(ordinary = 2, savedClosureWeight = 29).pay(call),
      None
    )
    // The allowance is for these calls alone.
    val other = site(
      30,
      makesClosureStatic = false,
      containsLoopLike = false,
      exposesBranching = false
    )
    assertEquals(
      InlineBudget(ordinary = 3, savedClosureWeight = 70).pay(other),
      Some(InlineBudget(ordinary = 0, savedClosureWeight = 70))
    )
    assertEquals(
      InlineBudget(ordinary = 2, savedClosureWeight = 70).pay(other),
      None
    )
    // A call that moves a lambda into a closure saves one as well, and
    // spends the same allowance.
    val moving = other.copy(movesLambdaIntoClosure = true)
    assertEquals(budget.pay(moving), once)
    assertEquals(
      InlineBudget(ordinary = 2, savedClosureWeight = 29).pay(moving),
      None
    )
  }

  test(
    "a call that costs nothing spends nothing, whatever it does for a closure"
  ) {
    val empty = InlineBudget(ordinary = 0, savedClosureWeight = 0)
    val full = InlineBudget.forDefinition(100)
    List(true, false).foreach { makesClosureStatic =>
      val free = site(
        TinyCallWeightBudget,
        makesClosureStatic,
        containsLoopLike = false,
        exposesBranching = false
      )
      assertEquals(callInlineBudgetCost(free), 0)
      assertEquals(empty.pay(free), Some(empty))
      assertEquals(full.pay(free), Some(full))
    }
    // A branch to expose is charged even in a small callee, and then a
    // call that makes a closure static pays by weight.
    val branching = site(
      TinyCallWeightBudget,
      makesClosureStatic = true,
      containsLoopLike = false,
      exposesBranching = true
    )
    assertEquals(callInlineBudgetCost(branching), 1)
    assertEquals(
      full.pay(branching),
      Some(
        full.copy(savedClosureWeight =
          full.savedClosureWeight - TinyCallWeightBudget
        )
      )
    )
  }

  private val genSite: Gen[CallSiteSummary] =
    for {
      // Every expression weighs at least 1. shouldInlineCall refuses a
      // callee over MaxCallWeightBudget, but the limit below does not
      // depend on that.
      weight <- Gen.choose(1, 200)
      makesClosureStatic <- Gen.oneOf(true, false)
      movesLambdaIntoClosure <- Gen.oneOf(true, false)
      containsLoopLike <- Gen.oneOf(true, false)
      exposesBranching <- Gen.oneOf(true, false)
    } yield site(
      weight,
      makesClosureStatic,
      containsLoopLike,
      exposesBranching,
      movesLambdaIntoClosure
    )

  property(
    "the callees a definition pays for weigh at most its own weight and 640 more"
  ) {
    forAll(Gen.choose(0, 6000), Gen.listOf(genSite)) {
      (definitionWeight, sites) =>
        val budget = InlineBudget.forDefinition(definitionWeight)

        // Each call with the budget before it and, if it was paid for, the
        // budget after it. A refused call leaves the budget as it was.
        val steps: List[(CallSiteSummary, InlineBudget, Option[InlineBudget])] =
          sites
            .foldLeft(
              (
                budget,
                List
                  .empty[(CallSiteSummary, InlineBudget, Option[InlineBudget])]
              )
            ) { case ((before, acc), site) =>
              val after = before.pay(site)
              (after.getOrElse(before), (site, before, after) :: acc)
            }
            ._2
            .reverse
        val paid = steps.collect { case (site, before, Some(after)) =>
          (site, before, after)
        }
        val refused = steps.collect { case (site, before, None) =>
          (site, before)
        }

        val fromAllowance = paid.filter { case (_, before, after) =>
          after.savedClosureWeight < before.savedClosureWeight
        }
        val fromOrdinary = paid.filter { case (_, before, after) =>
          after.ordinary < before.ordinary
        }
        val free = paid.filter { case (_, before, after) =>
          (after.ordinary == before.ordinary) &&
          (after.savedClosureWeight == before.savedClosureWeight)
        }

        // Each paid call is charged in exactly one way, for what it costs
        // there, and neither part is overdrawn.
        assertEquals(
          fromAllowance.length + fromOrdinary.length + free.length,
          paid.length
        )
        assert(free.forall { case (site, _, _) =>
          callInlineBudgetCost(site) == 0
        })
        assert(fromAllowance.forall { case (site, before, after) =>
          site.savesClosure &&
          (after.ordinary == before.ordinary) &&
          (before.savedClosureWeight - after.savedClosureWeight == site.calleeWeight)
        })
        assert(fromOrdinary.forall { case (site, before, after) =>
          (after.savedClosureWeight == before.savedClosureWeight) &&
          (before.ordinary - after.ordinary == callInlineBudgetCost(site))
        })
        assert(paid.forall { case (_, _, after) =>
          (after.ordinary >= 0) && (after.savedClosureWeight >= 0)
        })
        // A call is refused only when neither part can pay for it.
        assert(refused.forall { case (site, before) =>
          (callInlineBudgetCost(site) > before.ordinary) &&
          (!site.savesClosure || (site.calleeWeight > before.savedClosureWeight))
        })

        // The limit that InlineBudget states.
        val allowanceWeight = fromAllowance.map(_._1.calleeWeight).sum
        val ordinaryWeight = fromOrdinary.map(_._1.calleeWeight).sum
        val ordinaryBudget = definitionInlineBudget(definitionWeight)
        assert(
          allowanceWeight <= definitionWeight,
          s"$allowanceWeight > $definitionWeight"
        )
        assert(
          ordinaryWeight <= TinyCallWeightBudget * ordinaryBudget,
          s"$ordinaryWeight from an ordinary budget of $ordinaryBudget"
        )
        assert(ordinaryBudget <= MaxDefinitionInlineBudget)
        assertEquals(TinyCallWeightBudget * MaxDefinitionInlineBudget, 640)
        assert(allowanceWeight + ordinaryWeight <= definitionWeight + 640)
    }
  }
}
