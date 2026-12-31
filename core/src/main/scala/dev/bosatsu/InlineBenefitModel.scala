package dev.bosatsu

object InlineBenefitModel {
  final case class ParamSummary(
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

  final case class ArgSummary(
      demand: ParamSummary,
      isCheap: Boolean,
      resolvesToLambda: Boolean,
      isKnownDirectCallee: Boolean,
      isKnownValue: Boolean
  )

  /** @param makesClosureStatic
    *   the callee creates a closure that captures nothing but arguments
    *   which at this call site are literals, globals, or closed values that
    *   the closure can take in without copying much code (see
    *   matchless.ClosedValue.movesCheaply), so the caller could create it
    *   without allocating if the call were inlined
    */
  final case class CallSiteSummary(
      calleeWeight: Int,
      containsLoopLike: Boolean,
      exposesBranching: Boolean,
      exposesFollowOnReduction: Boolean,
      makesClosureStatic: Boolean,
      args: Vector[ArgSummary]
  ) {
    def allArgsCheap: Boolean = args.forall(_.isCheap)
  }

  val MaxCallWeightBudget = 80
  val TinyCallWeightBudget = 20
  val MaxDefinitionInlineBudget = 32
  val MinDefinitionInlineBudget = 12
  val DefinitionInlineBudgetPenaltyDivisor = 64

  def shouldInlineCall(summary: CallSiteSummary): Boolean = {
    if (summary.calleeWeight > MaxCallWeightBudget) false
    else {
      val structuralBenefit =
        summary.args.foldLeft(0) { (acc, arg) =>
          val unusedBenefit =
            if (arg.demand.unused && !arg.isCheap) 6
            else if (arg.demand.unused) 5
            else 0
          val deferrableBenefit =
            if (arg.demand.deferrable && !arg.isCheap) 6 else 0
          val directCalleeBenefit =
            if (arg.demand.lambdaCalleeOnly && arg.isKnownDirectCallee) 5
            else 0
          acc + unusedBenefit + deferrableBenefit + directCalleeBenefit
        }
      val loopDevirtualizationBenefit =
        if (summary.containsLoopLike)
          summary.args.foldLeft(0) { (acc, arg) =>
            if (arg.demand.lambdaCalleeOnly && arg.isKnownDirectCallee) acc + 4
            else acc
          }
        else 0

      val hasArgSpecificPayoff =
        summary.args.exists { arg =>
          arg.demand.unused ||
          arg.demand.deferrable ||
          (arg.demand.lambdaCalleeOnly && arg.isKnownDirectCallee) ||
          (arg.isKnownValue && (arg.demand.cheapPositionUses > 0))
        }
      val hasDirectBranchTesterPayoff =
        summary.args.exists { arg =>
          (arg.demand.cheapPositionUses > 0) && arg.isCheap
        }

      val branchingBenefit =
        if (
          summary.exposesBranching &&
          (hasArgSpecificPayoff || hasDirectBranchTesterPayoff)
        ) 4
        else 0
      val selectorBenefit =
        summary.args.foldLeft(0) { (acc, arg) =>
          if (arg.isKnownValue && (arg.demand.cheapPositionUses > 0)) acc + 5
          else acc
        }
      val followOnReductionBenefit =
        if (
          summary.exposesFollowOnReduction &&
          !summary.containsLoopLike &&
          (
            hasArgSpecificPayoff ||
            (
              summary.calleeWeight <= TinyCallWeightBudget &&
              summary.allArgsCheap
            )
          )
        ) 2
        else 0
      val followOnArgBenefit =
        if (
          summary.exposesFollowOnReduction &&
          summary.args.exists(arg => arg.isKnownValue || arg.isKnownDirectCallee)
        ) 2
        else 0
      // The callee allocates such a closure each time it reaches it. In
      // the caller the captures are known values, so the closure needs no
      // slots and is a static function value. Score it like a known
      // direct callee: each saves one closure operation per call.
      val staticClosureBenefit =
        if (summary.makesClosureStatic) 5 else 0
      val totalBenefit =
        structuralBenefit +
          staticClosureBenefit +
          loopDevirtualizationBenefit +
          branchingBenefit +
          selectorBenefit +
          followOnReductionBenefit +
          followOnArgBenefit
      val sizePenalty =
        if (totalBenefit > 0) summary.calleeWeight / 16
        else summary.calleeWeight / 8
      val loopPenalty =
        if (summary.containsLoopLike) 1 else 0

      val score =
        totalBenefit -
          sizePenalty -
          loopPenalty

      (score > 0) && (totalBenefit > 0)
    }
  }

  def callInlineBudgetCost(summary: CallSiteSummary): Int = {
    val baseCost =
      if (summary.calleeWeight <= TinyCallWeightBudget) 0
      else 1 + (summary.calleeWeight / 12)
    val loopCost =
      if (summary.containsLoopLike) 4 else 0
    val branchCost =
      if (summary.exposesBranching) 1 else 0

    baseCost + loopCost + branchCost
  }

  def definitionInlineBudget(exprWeight: Int): Int =
    (MaxDefinitionInlineBudget - (exprWeight / DefinitionInlineBudgetPenaltyDivisor))
      .max(MinDefinitionInlineBudget)

  /** The weight of the callees that a definition of this weight may copy
    * in for calls with makesClosureStatic, beyond its ordinary budget.
    *
    * The ordinary budget is a constant at most, and it falls as the
    * definition gets larger. The number of these calls rises with it: a
    * list of thirty properties, each `forall_Prop(rand, name, fn)` with
    * static arguments, has thirty, and each saves its own allocation
    * whatever happens to the others. A constant pays for the first few
    * (four of them at weight 32 in a definition of weight 1,280 or more)
    * and leaves the rest allocating. Charging each call less only moves
    * that number, unless the charge is nothing, and then nothing limits
    * the copies. So the limit has to rise with the definition.
    *
    * It rises with the weight and not with the number of such calls,
    * because an allowance of so much for each call would not limit the
    * definition: one made of calls of weight 6 to a callee of weight 79
    * could become thirteen times larger. With the weight as the limit,
    * what these calls copy in on the allowance weighs no more than the
    * definition did, and where they are that dense only some of them
    * are inlined.
    *
    * Half the weight is too little for the library as it was when this
    * was added: of the 92 such calls in test_workspace that the ordinary
    * budget refused, 9 stayed refused.
    */
  def definitionStaticClosureAllowance(exprWeight: Int): Int =
    exprWeight

  /** What one definition may still spend on inlining calls.
    *
    * Inlining a call puts one copy of the callee's body in place of the
    * call, and the weight of those copies is what this limits. (The
    * arguments were in the definition already. Whether one may be
    * written at more than one use is decided apart from the budget, in
    * matchless.GlobalInlining.shouldInline.) For the calls that
    * callInlineBudgetCost charges, in a definition of weight w before
    * inlining:
    *
    *   - Bodies paid from `ordinary` weigh at most
    *     TinyCallWeightBudget * MaxDefinitionInlineBudget = 640 together.
    *     A unit pays for at most 20 of weight: a body over
    *     TinyCallWeightBudget costs more than a twelfth of its weight,
    *     and a smaller one that is charged costs at least 1.
    *   - Bodies paid from `staticClosureWeight` weigh at most w together,
    *     since each costs its weight.
    *
    * So the charged bodies weigh at most w + 640, and each one at most
    * MaxCallWeightBudget, the limit of shouldInlineCall.
    *
    * Not limited here, as before: the calls that cost nothing (a body of
    * at most TinyCallWeightBudget with no loop and no branch to expose),
    * and what the later cleanup does with the arguments, which copies a
    * closed function only under the limit of
    * matchless.ClosedValue.mayCopy.
    *
    * @param ordinary
    *   what is left of definitionInlineBudget, in the units of
    *   callInlineBudgetCost. Any call may spend it.
    * @param staticClosureWeight
    *   what is left of definitionStaticClosureAllowance, in units of
    *   callee weight. Only a call with makesClosureStatic may spend it.
    */
  final case class InlineBudget(ordinary: Int, staticClosureWeight: Int) {

    /** The budget once this call is inlined, or None if nothing here can
      * pay for it. This decides only the limits: whether the call is
      * worth inlining at all is shouldInlineCall.
      *
      * A call that makes a closure static spends its own allowance
      * first, so that these calls do not use up the ordinary budget,
      * which is all that the other calls have. When the allowance cannot
      * pay, because the definition is small beside the callee, such a
      * call is charged like any other. So a small definition inlines
      * what it would without the allowance.
      */
    def pay(summary: CallSiteSummary): Option[InlineBudget] = {
      val cost = callInlineBudgetCost(summary)
      // A free call stays free: charging the allowance for it would take
      // weight from the calls that have to be paid for.
      if (cost == 0) Some(this)
      else if (
        summary.makesClosureStatic &&
        (summary.calleeWeight <= staticClosureWeight)
      )
        Some(copy(staticClosureWeight = staticClosureWeight - summary.calleeWeight))
      else if (cost <= ordinary) Some(copy(ordinary = ordinary - cost))
      else None
    }
  }

  object InlineBudget {

    /** The budget of a definition of this weight, before any call in it
      * is inlined.
      */
    def forDefinition(exprWeight: Int): InlineBudget =
      InlineBudget(
        ordinary = definitionInlineBudget(exprWeight),
        staticClosureWeight = definitionStaticClosureAllowance(exprWeight)
      )
  }

  def shouldInlineTinyReference(
      bodyWeight: Int,
      containsLoopLike: Boolean
  ): Boolean =
    !containsLoopLike && (bodyWeight <= TinyCallWeightBudget)
}
