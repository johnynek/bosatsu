package dev.bosatsu

import InlineBenefitModel.{ArgSummary, CallSiteSummary, ParamSummary, shouldInlineCall}

class InlineBenefitModelTest extends munit.FunSuite {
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

  private def call(weight: Int, makesClosureStatic: Boolean): CallSiteSummary =
    CallSiteSummary(
      calleeWeight = weight,
      containsLoopLike = false,
      exposesBranching = false,
      exposesFollowOnReduction = false,
      makesClosureStatic = makesClosureStatic,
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

  test("making a closure static pays for inlining a callee under the size limit") {
    // A known argument that is only captured earns nothing by itself:
    // inlining would move the allocation into the caller and save nothing.
    assert(!shouldInlineCall(call(weight = 12, makesClosureStatic = false)))
    assert(shouldInlineCall(call(weight = 12, makesClosureStatic = true)))
    // The benefit is 5 and the size penalty is weight / 16, so one saved
    // allocation does not buy a copy of a callee of the largest size.
    assert(shouldInlineCall(call(weight = 79, makesClosureStatic = true)))
    assert(!shouldInlineCall(call(weight = 80, makesClosureStatic = true)))
  }
}
