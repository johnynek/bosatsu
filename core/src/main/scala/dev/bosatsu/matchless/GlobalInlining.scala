package dev.bosatsu.matchless

import ApplyArgs.{inlineApplyArgs, recoverTopLevelLambda}
import Expr.{flattenApp2, isIdentity}
import ExprAnalysis.{exprWeight, isTriviallyCheap}
import HoistLoopClosures.hoistLoopClosures
import ParamDemand.lambdaDemand
import PostLoweringCleanup.postLoweringCleanup
import RefreshAnonBinders.refreshAnonBinders
import cats.Order
import cats.data.NonEmptyList
import cats.implicits._
import dev.bosatsu.{InlineBenefitModel, PackageName, Par}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.graph.Toposort

import scala.collection.immutable.SortedMap

object GlobalInlining {
  private final case class SummaryKey[K](
      scope: K,
      pack: PackageName,
      name: Bindable
  )

  sealed trait InlineSummary[A] {
    def bodyWeight: Int
    def containsWhileExpr: Boolean
    def exposesFreeMutableAnon: Boolean
  }
  final case class LambdaSummary[A](
      lambda: Lambda[A],
      bodyWeight: Int,
      paramDemand: Vector[ParamDemand],
      closuresOverParams: List[Map[Int, Int]],
      calledCaptures: List[(Int, List[Int])],
      containsWhileExpr: Boolean,
      exposesFreeMutableAnon: Boolean,
      exposesBranching: Boolean,
      exposesFollowOnReduction: Boolean
  ) extends InlineSummary[A] {
    def arity: Int = lambda.arity
  }
  final case class ValueSummary[A](
      value: Expr[A],
      bodyWeight: Int,
      containsWhileExpr: Boolean,
      exposesFreeMutableAnon: Boolean
  ) extends InlineSummary[A]

  private val InlineBodyWeightBudget = InlineBenefitModel.MaxCallWeightBudget
  private val TinyBodyWeightBudget = InlineBenefitModel.TinyCallWeightBudget
  private val CheapArgWeightBudget = 3
  private val MaxExpensiveArgUses = 1

  private def cleanedCompiled[K: Order](
      rawCompiled: SortedMap[K, FromTypedExpr.Compiled[K]],
      localPassOptions: LocalPassOptions
  )(implicit ec: Par.EC): SortedMap[K, FromTypedExpr.Compiled[K]] = {
    // Start one task per package across all scopes, then await them here, so
    // no pool task blocks waiting on other tasks.
    val packTasks = rawCompiled.transform { (_, packs) =>
      packs.transform { (_, lets) =>
        Par.start {
          lets.map { case (name, expr) =>
            (name, postLoweringCleanup(expr, localPassOptions, CleanupPhase.Local))
          }
        }
      }
    }

    packTasks.transform { (_, packs) =>
      packs.transform((_, task) => Par.await(task))
    }
  }

  def optimize[K: Order](
      rawCompiled: SortedMap[K, FromTypedExpr.Compiled[K]],
      topoSort: Toposort.Result[(K, PackageName)],
      depFor: (K, PackageName) => K,
      localPassOptions: LocalPassOptions
  )(implicit ec: Par.EC): SortedMap[K, FromTypedExpr.Compiled[K]] = {
    val cleanedBase = cleanedCompiled(rawCompiled, localPassOptions)

    val layers =
      topoSort.layers ++ topoSort.loopNodes
        .sorted(using Order[(K, PackageName)].toOrdering)
        .map(NonEmptyList.one)

    layers.foldLeft((cleanedBase, Map.empty[SummaryKey[K], InlineSummary[K]])) {
      case ((compiledAcc, summaryAcc), layer) =>
        val tasks = layer.toList.map { case (scope, pack) =>
          Par.start {
            val lets =
              cleanedBase
                .get(scope)
                .flatMap(_.get(pack))
                .getOrElse(
                  sys.error(
                    s"missing cleaned Matchless package $pack in scope $scope during global inlining"
                  )
                )
            rewritePackage(
              scope,
              pack,
              lets,
              summaryAcc,
              depFor,
              localPassOptions
            )
          }
        }

        val layerResults = tasks.map(Par.await)

        val nextCompiled =
          layerResults.foldLeft(compiledAcc) {
            case (acc, (scope, pack, lets, _)) =>
              val scopeMap = acc.getOrElse(scope, Map.empty)
              acc.updated(scope, scopeMap.updated(pack, lets))
          }

        val nextSummaries =
          layerResults.foldLeft(summaryAcc) { case (acc, (_, _, _, published)) =>
            acc ++ published
          }

        (nextCompiled, nextSummaries)
    }._1
  }

  private def rewritePackage[K: Order](
      scope: K,
      pack: PackageName,
      cleanedLets: List[(Bindable, Expr[K])],
      priorSummaries: Map[SummaryKey[K], InlineSummary[K]],
      depFor: (K, PackageName) => K,
      localPassOptions: LocalPassOptions
  ): (K, PackageName, List[(Bindable, Expr[K])], Map[SummaryKey[K], InlineSummary[K]]) = {
    val byName = cleanedLets.toMap
    val localOrder = localDependencyOrder(scope, pack, cleanedLets, depFor)

    val (rewrittenByName, published) =
      localOrder.foldLeft((Map.empty[Bindable, Expr[K]], priorSummaries)) {
        case ((rewritten, available), name) =>
          val expr0 =
            byName.getOrElse(
              name,
              sys.error(
                s"missing let $name in cleaned Matchless package $pack for scope $scope"
              )
            )
          // Fold with the local known-value environment after inlining, so
          // cleanup can decide branches and callers see the folded summary.
          val rewrittenExpr =
            refreshAnonBinders(
              postLoweringCleanup(
                rewriteExpr(expr0, available, depFor),
                localPassOptions,
                CleanupPhase.AfterGlobalInlining,
                Some(Global(scope, pack, name))
              )
            )
          val available1 =
            summarize(rewrittenExpr).fold(available) { summary =>
              available.updated(SummaryKey(scope, pack, name), summary)
            }
          (rewritten.updated(name, rewrittenExpr), available1)
      }

    val publishedHere = published -- priorSummaries.keySet
    // Use the completed local bodies, before any product expansion. This
    // keeps a large expansion out of the ordinary inlining summaries.
    val producers = rewrittenByName.flatMap { case (name, expr) =>
      InlineProducts.candidate(expr).map(name -> _)
    }
    val hoistClosures =
      localPassOptions.enables(LocalPass.HoistInvariantLoopLets)
    val finalLets = cleanedLets.map { case (name, expr) =>
      val body = rewrittenByName.getOrElse(name, expr)
      val expanded =
        if (producers.isEmpty) body
        else InlineProducts(body) { (from, pn, target) =>
          if (pn == pack && target != name && Order[K].eqv(depFor(from, pn), scope))
            producers.get(target)
          else None
        }
      // The summaries above are of the bodies before this step: a caller
      // that copies one can still reduce the calls of a lambda that is
      // written in a loop, which a local bound in front of the loop would
      // hide from it (see HoistLoopClosures).
      val result = if (hoistClosures) hoistLoopClosures(expanded) else expanded
      (name, result)
    }

    (scope, pack, finalLets, publishedHere)
  }

  private def localDependencyOrder[K: Order](
      scope: K,
      pack: PackageName,
      lets: List[(Bindable, Expr[K])],
      depFor: (K, PackageName) => K
  ): List[Bindable] = {
    case class LocalNode(index: Int, name: Bindable)
    given Ordering[LocalNode] = Ordering.by((node: LocalNode) =>
      (node.index, node.name)
    )

    val nodeByName = lets.zipWithIndex.iterator.map { case ((name, _), idx) =>
      name -> LocalNode(idx, name)
    }.toMap
    val exprByName = lets.toMap

    def exprFor(name: Bindable): Expr[K] =
      exprByName.getOrElse(
        name,
        sys.error(
          s"missing let $name in Matchless dependency order for package $pack in scope $scope"
        )
      )

    val topo = Toposort.sort(nodeByName.values) { node =>
      ExprTraversal.foldNodes(exprFor(node.name), Set.empty[LocalNode]) {
        case (deps, Global(from, `pack`, name))
            if name != node.name && Order[K].eqv(depFor(from, pack), scope) =>
          nodeByName.get(name).fold(deps)(deps + _)
        case (deps, _) => deps
      }.toList
    }

    val ordered = topo.layers.iterator.flatMap(_.toList).map(_.name).toList
    val missing =
      lets.iterator.map(_._1).filterNot(ordered.toSet).toList

    ordered ::: missing
  }

  private def rewriteExpr[K](
      expr: Expr[K],
      summaries: Map[SummaryKey[K], InlineSummary[K]],
      depFor: (K, PackageName) => K
  ): Expr[K] = {
    // One budget for the whole definition, spent in the order that loop
    // reaches the calls: the arguments of a call before the call, and
    // the calls in an inlined body after the call that brought them in.
    // Those are charged here as well, so the limit that
    // InlineBenefitModel.InlineBudget states holds for everything copied
    // into this definition, however deep.
    var remainingInlineBudget =
      InlineBenefitModel.InlineBudget.forDefinition(exprWeight(expr))

    def summaryKey(from: K, pack: PackageName, name: Bindable): SummaryKey[K] =
      SummaryKey(depFor(from, pack), pack, name)

    def inlineReferenceExpr(
        from: K,
        pack: PackageName,
        name: Bindable
    ): Option[Expr[K]] =
      summaries
        .get(summaryKey(from, pack, name))
        .filter(shouldInlineReference)
        .map {
          case summary: LambdaSummary[K] => summary.lambda
          case summary: ValueSummary[K]  => summary.value
        }

    def knownSummaryValue(
        ex: Expr[K],
        seen: Set[SummaryKey[K]]
    ): Option[Expr[K]] =
      ex match {
        case Global(from, pack, name) =>
          val key = summaryKey(from, pack, name)
          if (seen(key)) None
          else
            summaries.get(key).flatMap {
              case summary: ValueSummary[K] =>
                knownSummaryValue(summary.value, seen + key).orElse(Some(summary.value))
              case _ =>
                None
            }
        case lit @ (Literal(_) | CursorZero) =>
          Some(lit)
        case enumExpr @ MakeEnum(_, 0, _) =>
          Some(enumExpr)
        case structExpr @ MakeStruct(0) =>
          Some(structExpr)
        case ZeroNat =>
          Some(ZeroNat)
        case App(cons @ MakeEnum(_, arity, _), args)
            if args.length == arity =>
          args.toList
            .traverse(knownSummaryValue(_, seen))
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(cons @ MakeStruct(arity), args)
            if args.length == arity =>
          args.toList
            .traverse(knownSummaryValue(_, seen))
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(SuccNat, NonEmptyList(arg, Nil)) =>
          knownSummaryValue(arg, seen)
            .map(arg1 => App(SuccNat, NonEmptyList.one(arg1)))
        case PrevNat(of) =>
          knownSummaryValue(of, seen).collect {
            case App(SuccNat, NonEmptyList(prev, Nil)) => prev
          }
        case GetEnumElement(arg, variant, index, size, _) =>
          knownSummaryValue(arg, seen).flatMap {
            case App(MakeEnum(v, arity, _), args)
                if (v == variant) && (arity == size) =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case GetStructElement(arg, index, size) =>
          knownSummaryValue(arg, seen).flatMap {
            case App(MakeStruct(arity), args) if arity == size =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case _ =>
          None
      }

    def resolvedCalleeGlobal(
        from: K,
        pack: PackageName,
        name: Bindable,
        seen: Set[SummaryKey[K]]
    ): Option[Global[K]] = {
      val key = summaryKey(from, pack, name)
      if (seen(key)) None
      else
        summaries.get(key) match {
          case Some(ValueSummary(Global(nextFrom, nextPack, nextName), _, _, _)) =>
            resolvedCalleeGlobal(nextFrom, nextPack, nextName, seen + key)
              .orElse(Some(Global(nextFrom, nextPack, nextName)))
          case _ =>
            None
        }
    }

    def rewriteCallee(fn: Expr[K]): Expr[K] =
      fn match {
        case global @ Global(_, _, _) => global
        case other                             => loop(other)
      }

    def rewriteApp(fn: Expr[K], args: NonEmptyList[Expr[K]]): Expr[K] =
      inlineGlobal(fn, args) match {
        case Some(inlined) =>
          inlined
        case None =>
          inlineApplyArgs(fn, args) match {
            case app @ App(_, _) => app
            case reduced                   => loop(reduced)
          }
      }

    def loop(ex: Expr[K]): Expr[K] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          Lambda(captures, recursiveName, args, loop(body))
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(loopBool(cond), loop(effectExpr), result)
        case app @ App(fn, args) =>
          flattenApp2(app) match {
            case Some((steps, last)) =>
              val steps1 = steps.map { case (fn, arg) =>
                (rewriteCallee(fn), loop(arg))
              }
              steps1.toList.foldRight(loop(last)) { case ((fn, arg), tail) =>
                rewriteApp(fn, NonEmptyList.of(arg, tail))
              }
            case None =>
              rewriteApp(rewriteCallee(fn), args.map(loop))
          }
        case Let(arg, value, in) =>
          Let(arg, loop(value), loop(in))
        case LetMut(name, in) =>
          LetMut(name, loop(in))
        case If(cond, thenExpr, elseExpr) =>
          If(loopBool(cond), loop(thenExpr), loop(elseExpr))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            loopCheap(on),
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loop(branch))
            },
            default.map(loop)
          )
        case Always(cond, thenExpr) =>
          Always(loopBool(cond), loop(thenExpr))
        case v: StringSlice[K] => v.mapInputs(loopCheap)
        case PrevNat(of) =>
          PrevNat(loop(of))
        case global @ Global(from, pack, name) =>
          inlineReferenceExpr(from, pack, name)
            .fold(FoldConstants.global(global): Expr[K])(loop)
        case GetEnumElement(arg, variant, index, size, famArities) =>
          val rewritten =
            GetEnumElement(loopCheap(arg), variant, index, size, famArities)
          knownSummaryValue(rewritten, Set.empty).fold(rewritten: Expr[K])(loop)
        case GetStructElement(arg, index, size) =>
          val rewritten =
            GetStructElement(loopCheap(arg), index, size)
          knownSummaryValue(rewritten, Set.empty).fold(rewritten: Expr[K])(loop)
        case Local(_) | ClosureSlot(_) |
            LocalAnon(_) | LocalAnonMut(_) |
            Literal(_) | CursorZero | MakeEnum(_, _, _) |
            MakeStruct(_) | SuccNat | ZeroNat =>
          ex
      }

    def loopStatic(ex: StaticAtom[K]): StaticAtom[K] =
      ex match {
        case global @ Global(from, pack, name) =>
          // A cheap position can only use the atomic summaries.
          inlineReferenceExpr(from, pack, name)
            .collect { case value: StaticAtom[K] => value }
            .fold(FoldConstants.global(global))(loopStatic)
        case _ => ex
      }

    def loopCheap(ex: CheapExpr[K]): CheapExpr[K] =
      ex match {
        case global: Global[K] => loopStatic(global)
        case GetEnumElement(arg, variant, index, size, famArities) =>
          foldKnownCheap(
            GetEnumElement(loopCheap(arg), variant, index, size, famArities)
          )
        case GetStructElement(arg, index, size) =>
          foldKnownCheap(GetStructElement(loopCheap(arg), index, size))
        case Local(_) | ClosureSlot(_) |
            LocalAnon(_) | LocalAnonMut(_) |
            Literal(_) | CursorZero =>
          ex
      }

    // A projection in a cheap position can only be replaced by a known value
    // that is itself cheap. A known constructor application is a value, but
    // it allocates, so the projection stays.
    def foldKnownCheap(
        rewritten: CheapExpr[K]
    ): CheapExpr[K] =
      knownSummaryValue(rewritten, Set.empty) match {
        case Some(cheap: CheapExpr[K]) => loopCheap(cheap)
        case _                                   => rewritten
      }

    def loopBool(ex: BoolExpr[K]): BoolExpr[K] =
      ex match {
        case Compare(domain, left, rel, right) =>
          Compare(domain, loopCheap(left), rel, loopCheap(right))
        case EqualsNat(arg, nat) =>
          EqualsNat(loopCheap(arg), nat)
        case And(left, right) =>
          And(loopBool(left), loopBool(right))
        case CheckVariantSet(arg, expect, size, famArities) =>
          CheckVariantSet(loopCheap(arg), expect, size, famArities)
        case v: StringTest[K] => v.mapInputs(loopCheap)
        case SetMut(target, value) =>
          SetMut(target, loop(value))
        case LetBool(arg, value, in) =>
          LetBool(arg, loop(value), loopBool(in))
        case LetMutBool(name, in) =>
          LetMutBool(name, loopBool(in))
        case TrueConst =>
          TrueConst
      }

    def inlineGlobal(
        fn: Expr[K],
        args: NonEmptyList[Expr[K]]
    ): Option[Expr[K]] =
      fn match {
        case global @ Global(from, pack, name) =>
          val resolvedOpt = resolvedCalleeGlobal(from, pack, name, Set.empty)
          val resolved = resolvedOpt.getOrElse(global)
          val maybeInlined =
            resolved match {
              case Global(resolvedFrom, resolvedPack, resolvedName) =>
                summaries
                  .get(summaryKey(resolvedFrom, resolvedPack, resolvedName))
                  .collect { case summary: LambdaSummary[K] => summary }
                  .flatMap { summary =>
                    // Arguments are already rewritten. An identity call needs
                    // neither another traversal nor any of the inline budget.
                    if (args.tail.isEmpty && isIdentity(summary.lambda))
                      Some(args.head)
                    else
                      shouldInline(summary, args, remainingInlineBudget).map { budgetLeft =>
                        remainingInlineBudget = budgetLeft
                        loop(inlineApplyArgs(summary.lambda, args))
                      }
                  }
            }
          maybeInlined.orElse(resolvedOpt.map(_ => App(resolved, args)))
        case _ =>
          None
      }

    loop(expr)
  }

  /** Whether to inline this call of the summarized function.
    *
    * @param remainingBudget
    *   what the definition around the call can still spend
    * @return
    *   the budget that is left after paying for the call if it should be
    *   inlined, and None if it should stay a call
    */
  private def shouldInline[K](
      summary: LambdaSummary[K],
      args: NonEmptyList[Expr[K]],
      remainingBudget: InlineBenefitModel.InlineBudget
  ): Option[InlineBenefitModel.InlineBudget] = {
    if (summary.exposesFreeMutableAnon) None
    else if (summary.arity != args.length) None
    else {
      val argList = args.toList
      val hasKnownSelector =
        summary.paramDemand.iterator.zip(argList.iterator).exists {
          case (demand, arg) =>
            (demand.cheapPositionUses > 0) && isKnownArgumentValue(arg)
        }
      // Whether some parameter that the callee only calls satisfies `p`
      // with its argument at this call.
      def calledParamExists(p: (ParamDemand, Expr[K]) => Boolean): Boolean =
        summary.paramDemand.iterator.zip(argList.iterator).exists {
          case (demand, arg) => demand.lambdaCalleeOnly && p(demand, arg)
        }
      // Whether the loop of the callee uses an argument that has to be
      // computed, like `make_fn(x)`. A reference is not computed, and
      // neither is a lambda where every use is the function of a call,
      // which reduces the call.
      //
      // inlineApplyArgs binds a computed argument once in front of the
      // loop (needsMemo there), so a copy would compute it as often as the
      // call does. The exception below leaves such a call all the same:
      // taking it is more inlining, and what that gains has not been
      // measured.
      def loopUsesComputedArgument: Boolean =
        summary.paramDemand.iterator.zip(argList.iterator).exists {
          case (demand, arg) =>
            (demand.loopUses > 0) && (arg match {
              case _: Atom[K]   => false
              case _: Lambda[K] => !demand.lambdaCalleeOnly
              case _            => true
            })
        }
      // A function that the caller does not know is called through a
      // pointer wherever the callee's body is. So a callee with a loop is
      // not copied for a call that passes one: whatever else the model
      // counts for the call is gained once, and the loop is as slow as it
      // was.
      //
      // The exception is a call that also passes a known function for a
      // parameter that the callee only calls, and calls in its loop, as
      // `combine_fn` in
      //   combine_map_all(combine_fn, head, tail, fn) =
      //     tail.foldl_List(fn(head), (acc, item) -> combine_fn(acc, fn(item)))
      // called with `add` and a parameter of the caller. In the copy that
      // call is direct on every pass, which is what the model counts for
      // a known function in a callee with a loop.
      //
      // Two conditions keep the exception to copies whose loop does what
      // the callee's loop did, less that indirect call:
      //   - A pass of the loop has to call the known function
      //     (ParamDemand.loopUses). For one that is called before the
      //     loop, or in the branch that ends it, the copy saves one
      //     indirect call for each call of the callee, and each pass
      //     still makes the indirect calls it made.
      //   - The loop uses no argument that has to be computed
      //     (loopUsesComputedArgument).
      val whileUnknownDirectCallee =
        summary.containsWhileExpr &&
          calledParamExists((_, arg) => !isKnownDirectCalleeArgument(arg)) &&
          !(calledParamExists { (demand, arg) =>
            (demand.loopUses > 0) && isKnownDirectCalleeArgument(arg)
          } && !loopUsesComputedArgument)
      val deferredCheapPositionArgument =
        summary.paramDemand.iterator.zip(argList.iterator).exists {
          case (demand, arg) =>
            (demand.eagerUses == 0) &&
            (demand.cheapPositionUses > 0) &&
            !isCheapArgument(arg)
        }
      val duplicatedDeferredExpensiveArg =
        summary.paramDemand.iterator.zip(argList.iterator).exists {
          case (demand, arg) =>
            (demand.eagerUses == 0) &&
            (demand.totalUses > MaxExpensiveArgUses) &&
            !isCheapArgument(arg)
        }

      if (
        whileUnknownDirectCallee ||
        (!hasKnownSelector && deferredCheapPositionArgument) ||
        (!hasKnownSelector && duplicatedDeferredExpensiveArg)
      ) None
      else {
        val callSummary =
          InlineBenefitModel.CallSiteSummary(
            calleeWeight = summary.bodyWeight,
            containsLoopLike = summary.containsWhileExpr,
            exposesBranching = summary.exposesBranching,
            exposesFollowOnReduction = summary.exposesFollowOnReduction,
            makesClosureStatic = summary.closuresOverParams.exists(
              _.forall { case (idx, slotReads) =>
                isStaticCaptureArgument(
                  argList(idx),
                  slotReads,
                  // The capture is one use. With another, the inlined
                  // body refers to the argument in two places.
                  shared = summary.paramDemand(idx).totalUses > 1
                )
              }
            ),
            movesLambdaIntoClosure = summary.calledCaptures
              .groupMap(_._1)(_._2)
              .exists { case (idx, closures) =>
                val demand = summary.paramDemand(idx)
                // The lambda is gone only if nothing needs it as a value:
                // every use of the parameter is the function of a call,
                // or one of these captures. A callee that also stores or
                // returns the parameter would still create the lambda,
                // and would only gain a copy of its code.
                (demand.nonDirectCalleeUses == closures.length) &&
                isCalledLambdaArgument(
                  argList(idx),
                  closures,
                  // As for makesClosureStatic: a capture is one use.
                  shared = demand.totalUses > 1
                )
              },
            args = summary.paramDemand.iterator
              .zip(argList.iterator)
              .map { case (demand, arg) =>
                InlineBenefitModel.ArgSummary(
                  demand = InlineBenefitModel.ParamSummary(
                    totalUses = demand.totalUses,
                    eagerUses = demand.eagerUses,
                    branchOnlyUses = demand.branchOnlyUses,
                    directCalleeUses = demand.directCalleeUses,
                    nonDirectCalleeUses = demand.nonDirectCalleeUses,
                    cheapPositionUses = demand.cheapPositionUses
                  ),
                  isCheap = isCheapArgument(arg),
                  resolvesToLambda = resolvesToLambda(arg).nonEmpty,
                  isKnownDirectCallee = isKnownDirectCalleeArgument(arg),
                  isKnownValue = isKnownArgumentValue(arg)
                )
              }
              .toVector
          )

        if (InlineBenefitModel.shouldInlineCall(callSummary))
          remainingBudget.pay(callSummary)
        else None
      }
    }
  }

  private def shouldInlineReference[K](summary: InlineSummary[K]): Boolean =
    summary match {
      case summary: LambdaSummary[K] =>
        summary.lambda.captures.isEmpty &&
          InlineBenefitModel.shouldInlineTinyReference(
            summary.bodyWeight,
            summary.containsWhileExpr
          )
      case summary: ValueSummary[K]  =>
        !summary.exposesFreeMutableAnon &&
          InlineBenefitModel.shouldInlineTinyReference(
            summary.bodyWeight,
            summary.containsWhileExpr
          )
    }

  private def resolvesToLambda[A](expr: Expr[A]): Option[Lambda[A]] =
    recoverTopLevelLambda(expr) match {
      case lam: Lambda[A] => Some(lam)
      case _              => None
    }

  private def isKnownDirectCalleeArgument[A](expr: Expr[A]): Boolean =
    expr match {
      case Global(_, _, _) =>
        true
      case _ =>
        resolvesToLambda(expr).nonEmpty
    }

  private def isCheapArgument[A](expr: Expr[A]): Boolean =
    expr match {
      // A call with even one argument weighs at least four.
      case App(_, _) => false
      case _ =>
        (isTriviallyCheap(expr) || exprWeight(expr) <= CheapArgWeightBudget) &&
          Expr.isStable(expr)
    }

  // What SimplifyKnownConditions.inlineStaticCaptures takes out of a closure
  // once the call is inlined: a literal or a global replaces the slot, and a
  // closed value is bound in the closure body if ClosedValue.movesCheaply
  // accepts the copies of its code. Keep the two in step: a benefit claimed
  // here for a value that pass leaves in a slot would inline a call and
  // save nothing. slotReads and shared are the arguments of movesCheaply,
  // as the callee's summary gives them.
  //
  // inlineApplyArgs puts such an argument in the capture list or binds it
  // to a fresh local first. Lambda.withCaptures binds a capture that is not
  // an atom in the same way, so the closure is always created in the scope
  // of a let whose value is this argument, and the known-value pass
  // resolves the capture to it.
  private def isStaticCaptureArgument[A](
      expr: Expr[A],
      slotReads: Int,
      shared: Boolean
  ): Boolean =
    expr match {
      case _: StaticAtom[A] => true
      case _                =>
        ClosedValue.fromExpr(expr).exists(_.movesCheaply(slotReads, shared))
    }

  // What SimplifyKnownConditions.inlineStaticCaptures moves into each
  // closure that only calls its slot, once the call is inlined: a lambda
  // with captures that CalledLambda.from accepts. `closures` has the calls
  // of the slot in each closure that captures the parameter, and `shared`
  // says that the parameter has another use than one capture, both as the
  // callee's summary gives them. As above, keep the two in step.
  //
  // The argument has to be the lambda itself. After inlining it is bound
  // by a let around the callee's body (inlineApplyArgs, when the parameter
  // has more than one use) or around the closure (Lambda.withCaptures).
  // The known-value pass needs each capture of the lambda to denote, where
  // the closure is created, what it does at that let. That holds: the
  // binders between the two are the callee's own, and inlineApplyArgs
  // renames all of them away from every name and anonymous id in the
  // arguments, which the captures of this lambda are among.
  private def isCalledLambdaArgument[A](
      expr: Expr[A],
      closures: List[List[Int]],
      shared: Boolean
  ): Boolean =
    expr match {
      case lam: Lambda[A] =>
        closures.forall(calls => CalledLambda.from(lam, Some(calls), shared).nonEmpty)
      case _ => false
    }

  private def isKnownArgumentValue[A](expr: Expr[A]): Boolean = {
    @annotation.tailrec
    def loop(todo: List[Expr[A]]): Boolean =
      todo match {
        case Nil =>
          true
        case head :: tail =>
          head match {
            case Literal(_) |
                CursorZero |
                MakeEnum(_, 0, _) |
                MakeStruct(0) |
                ZeroNat |
                (_: TrueConst.type) =>
              loop(tail)
            case App(cons: ConsExpr, args)
                if args.length == cons.arity =>
              loop(args.toList ::: tail)
            case _ =>
              false
          }
      }

    loop(expr :: Nil)
  }

  private def isDirectForwardedValue[A](expr: Expr[A]): Boolean =
    expr match {
      case Local(_) | ClosureSlot(_) => true
      case _                                             => false
    }

  @annotation.tailrec
  private def exposesFollowOnReduction[A](expr: Expr[A]): Boolean =
    expr match {
      case App(fn, args)
          if args.forall(isDirectForwardedValue) &&
            (fn match {
              case Global(_, _, _) | Local(_) |
                  ClosureSlot(_) | MakeStruct(_) |
                  MakeEnum(_, _, _) | SuccNat =>
                true
              case _ =>
                false
            }) =>
        true
      case GetEnumElement(arg, _, _, _, _) if isDirectForwardedValue(arg) =>
        true
      case GetStructElement(arg, _, _) if isDirectForwardedValue(arg) =>
        true
      case PrevNat(of) if isDirectForwardedValue(of) =>
        true
      case Let(_, value, in) if isCheapArgument(value) =>
        exposesFollowOnReduction(in)
      case _ =>
        false
    }

  @annotation.tailrec
  private def exposesBranching[A](expr: Expr[A]): Boolean =
    expr match {
      case If(_, _, _) | SwitchVariant(_, _, _, _) =>
        true
      case Let(_, value, in) if isCheapArgument(value) =>
        exposesBranching(in)
      case _ =>
        false
    }

  private def summarize[K](
      expr: Expr[K]
  ): Option[InlineSummary[K]] =
    recoverTopLevelLambda(expr) match {
      case lam: Lambda[K] =>
        val bodyWeight = exprWeight(expr)
        if ((bodyWeight > InlineBodyWeightBudget) || lam.recursiveName.nonEmpty) None
        else {
          val demand = lambdaDemand(lam)
          Some(
            LambdaSummary(
              lambda = lam,
              bodyWeight = bodyWeight,
              paramDemand = demand.params,
              closuresOverParams = demand.closuresOverParams,
              calledCaptures = demand.calledCaptures,
              containsWhileExpr = Expr.containsWhileExpr(expr),
              exposesFreeMutableAnon = freeMutableAnonIds(expr).nonEmpty,
              exposesBranching = exposesBranching(lam.body),
              exposesFollowOnReduction = exposesFollowOnReduction(lam.body)
            )
          )
        }
      case _ =>
        summarizeValue(expr)
    }

  private def summarizeValue[K](
      expr: Expr[K]
  ): Option[InlineSummary[K]] = {
    def knownValue(ex: Expr[K]): Option[Expr[K]] =
      ex match {
        case lit @ (Literal(_) | CursorZero) =>
          Some(lit)
        case global @ Global(_, _, _) =>
          Some(global)
        case enumExpr @ MakeEnum(_, 0, _) =>
          Some(enumExpr)
        case structExpr @ MakeStruct(0) =>
          Some(structExpr)
        case ZeroNat =>
          Some(ZeroNat)
        case App(cons @ MakeEnum(_, arity, _), args)
            if args.length == arity =>
          args.toList
            .traverse(knownValue)
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(cons @ MakeStruct(arity), args)
            if args.length == arity =>
          args.toList
            .traverse(knownValue)
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(SuccNat, NonEmptyList(arg, Nil)) =>
          knownValue(arg)
            .map(arg1 => App(SuccNat, NonEmptyList.one(arg1)))
        case PrevNat(of) =>
          knownValue(of).collect {
            case App(SuccNat, NonEmptyList(prev, Nil)) => prev
          }
        // There is no case for the read of a field. A field is read out of
        // a CheapExpr, and the only ones with a known value here are a
        // literal and a global, which is known as itself, never as the
        // constructor it was built with.
        case _ =>
          None
      }

    if (
      (exprWeight(expr) > TinyBodyWeightBudget) ||
      !Expr.isStable(expr) ||
      freeMutableAnonIds(expr).nonEmpty
    ) None
    else
      knownValue(expr).flatMap { value =>
        val bodyWeight = exprWeight(value)
        if (bodyWeight <= TinyBodyWeightBudget)
          Some(
            ValueSummary(
              value = value,
              bodyWeight = bodyWeight,
              containsWhileExpr = false,
              exposesFreeMutableAnon = false
            )
          )
        else None
      }
  }

  private def freeMutableAnonIds[A](expr: Expr[A]): Set[Long] = {
    def loopExpr(ex: Expr[A], boundMuts: Set[Long]): Set[Long] =
      ex match {
        case Lambda(_, _, _, body) =>
          loopExpr(body, boundMuts)
        case WhileExpr(cond, effectExpr, result) =>
          val resultIds =
            if (boundMuts(result.ident)) Set.empty else Set(result.ident)
          resultIds ++ loopBool(cond, boundMuts) ++ loopExpr(effectExpr, boundMuts)
        case App(fn, args) =>
          args.iterator.foldLeft(loopExpr(fn, boundMuts)) { case (acc, arg) =>
            acc ++ loopExpr(arg, boundMuts)
          }
        case Let(_, value, in) =>
          loopExpr(value, boundMuts) ++ loopExpr(in, boundMuts)
        case LetMut(name, in) =>
          loopExpr(in, boundMuts + name.ident)
        case If(cond, thenExpr, elseExpr) =>
          loopBool(cond, boundMuts) ++ loopExpr(thenExpr, boundMuts) ++ loopExpr(
            elseExpr,
            boundMuts
          )
        case SwitchVariant(on, _, cases, default) =>
          loopExpr(on, boundMuts) ++
            cases.iterator.foldLeft(Set.empty[Long]) { case (acc, (_, branch)) =>
              acc ++ loopExpr(branch, boundMuts)
            } ++
            default.fold(Set.empty[Long])(loopExpr(_, boundMuts))
        case Always(cond, thenExpr) =>
          loopBool(cond, boundMuts) ++ loopExpr(thenExpr, boundMuts)
        case v: StringSlice[A] => v.inputs.iterator.flatMap(loopExpr(_, boundMuts)).toSet
        case PrevNat(of) =>
          loopExpr(of, boundMuts)
        case LocalAnonMut(id) =>
          if (boundMuts(id)) Set.empty else Set(id)
        case ge: GetEnumElement[?] =>
          loopExpr(ge.arg, boundMuts)
        case gs: GetStructElement[?] =>
          loopExpr(gs.arg, boundMuts)
        case _: Atom[A] | _: ConsExpr =>
          Set.empty
      }

    def loopBool(
        ex: BoolExpr[A],
        boundMuts: Set[Long]
    ): Set[Long] =
      ex match {
        case Compare(_, left, _, right) =>
          loopExpr(left, boundMuts) ++ loopExpr(right, boundMuts)
        case EqualsNat(expr, _) =>
          loopExpr(expr, boundMuts)
        case And(left, right) =>
          loopBool(left, boundMuts) ++ loopBool(right, boundMuts)
        case CheckVariantSet(expr, _, _, _) =>
          loopExpr(expr, boundMuts)
        case v: StringTest[A] => (v.inputs ::: v.outputs).iterator.flatMap(loopExpr(_, boundMuts)).toSet
        case SetMut(target, value) =>
          val targetIds =
            if (boundMuts(target.ident)) Set.empty else Set(target.ident)
          targetIds ++ loopExpr(value, boundMuts)
        case LetBool(_, value, in) =>
          loopExpr(value, boundMuts) ++ loopBool(in, boundMuts)
        case LetMutBool(name, in) =>
          loopBool(in, boundMuts + name.ident)
        case TrueConst =>
          Set.empty
      }

    loopExpr(expr, Set.empty)
  }
}
