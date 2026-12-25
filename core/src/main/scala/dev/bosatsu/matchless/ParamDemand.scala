package dev.bosatsu.matchless

import dev.bosatsu.Identifier.Bindable

final case class ParamDemand(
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

object ParamDemand {
  def parameterDemandSummary[A](
      lambda: Lambda[A]
  ): Vector[ParamDemand] = {
    val args = lambda.args.toList
    val indexOf = args.zipWithIndex.toMap
    val totalUses = Array.fill(args.length)(0)
    val eagerUses = Array.fill(args.length)(0)
    val branchOnlyUses = Array.fill(args.length)(0)
    val directCalleeUses = Array.fill(args.length)(0)
    val nonDirectCalleeUses = Array.fill(args.length)(0)
    val cheapPositionUses = Array.fill(args.length)(0)

    inline def record(
        name: Bindable,
        branchOnly: Boolean,
        directCallee: Boolean,
        insideLambda: Boolean,
        cheapContext: Boolean
    ): Unit =
      indexOf.get(name) match {
        case Some(idx) =>
          totalUses(idx) += 1
          if (branchOnly && !insideLambda) branchOnlyUses(idx) += 1
          else eagerUses(idx) += 1
          if (directCallee && !insideLambda) directCalleeUses(idx) += 1
          else nonDirectCalleeUses(idx) += 1
          if (cheapContext) cheapPositionUses(idx) += 1
        case None =>
          ()
      }

    case class LoopState(
        node: ExprOrBool[A],
        branchOnly: Boolean,
        directCallee: Boolean,
        insideLambda: Boolean,
        cheapContext: Boolean,
        shadowed: Set[Bindable]
    )

    @annotation.tailrec
    def loop(todo: List[LoopState]): Unit =
      todo match {
        case LoopState(
              node,
              branchOnly,
              directCallee,
              insideLambda,
              cheapContext,
              shadowed
            ) :: tail =>
          node match {
            case Local(name) if !shadowed(name) =>
              record(name, branchOnly, directCallee, insideLambda, cheapContext)
              loop(tail)
            case Local(_) =>
              loop(tail)
            case Lambda(captures, recName, lamArgs, body) =>
              val captureStates =
                captures.foldRight(tail) { (capture, acc) =>
                  LoopState(
                    capture,
                    branchOnly,
                    false,
                    insideLambda,
                    cheapContext,
                    shadowed
                  ) :: acc
                }
              loop(
                LoopState(
                  body,
                  branchOnly = false,
                  directCallee = false,
                  insideLambda = true,
                  cheapContext = false,
                  shadowed = shadowed ++ recName.toSet ++ lamArgs.toList
                ) :: captureStates
              )
            case WhileExpr(cond, effectExpr, _) =>
              loop(
                LoopState(
                  cond,
                  branchOnly,
                  false,
                  insideLambda,
                  false,
                  shadowed
                ) ::
                  LoopState(
                    effectExpr,
                    branchOnly,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) ::
                  tail
              )
            case App(appFn, appArgs) =>
              val argStates =
                appArgs.toList.foldRight(tail) { (arg, acc) =>
                  LoopState(
                    arg,
                    branchOnly,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) :: acc
                }
              loop(
                LoopState(
                  appFn,
                  branchOnly,
                  true,
                  insideLambda,
                  false,
                  shadowed
                ) :: argStates
              )
            case Let(arg, value, in) =>
              val shadowed1 =
                arg match {
                  case Right(name) => shadowed + name
                  case Left(_)     => shadowed
                }
              loop(
                LoopState(
                  value,
                  branchOnly,
                  false,
                  insideLambda,
                  false,
                  shadowed
                ) ::
                  LoopState(
                    in,
                    branchOnly,
                    false,
                    insideLambda,
                    cheapContext,
                    shadowed1
                  ) ::
                  tail
              )
            case LetMut(_, in) =>
              loop(
                LoopState(
                  in,
                  branchOnly,
                  false,
                  insideLambda,
                  cheapContext,
                  shadowed
                ) :: tail
              )
            case If(cond, thenExpr, elseExpr) =>
              loop(
                LoopState(
                  cond,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) ::
                  LoopState(
                    thenExpr,
                    true,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) ::
                  LoopState(
                    elseExpr,
                    true,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) ::
                  tail
              )
            case SwitchVariant(on, _, cases, default) =>
              val branchStates =
                cases.toList.foldRight(default.fold(tail) { branch =>
                  LoopState(
                    branch,
                    true,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) :: tail
                }) { case ((_, branch), acc) =>
                  LoopState(
                    branch,
                    true,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) :: acc
                }
              loop(
                LoopState(
                  on,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) :: branchStates
              )
            case Always(cond, thenExpr) =>
              loop(
                LoopState(
                  cond,
                  branchOnly,
                  false,
                  insideLambda,
                  false,
                  shadowed
                ) ::
                  LoopState(
                    thenExpr,
                    branchOnly,
                    false,
                    insideLambda,
                    false,
                    shadowed
                  ) ::
                  tail
              )
            case PrevNat(of) =>
              loop(
                LoopState(
                  of,
                  branchOnly,
                  false,
                  insideLambda,
                  false,
                  shadowed
                ) :: tail
              )
            case ge: GetEnumElement[?] =>
              loop(
                LoopState(
                  ge.arg,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) :: tail
              )
            case gs: GetStructElement[?] =>
              loop(
                LoopState(
                  gs.arg,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) :: tail
              )
            case Compare(_, left, _, right) =>
              loop(
                LoopState(
                  left,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) ::
                  LoopState(
                    right,
                    branchOnly,
                    false,
                    insideLambda,
                    true,
                    shadowed
                  ) ::
                  tail
              )
            case EqualsNat(arg, _) =>
              loop(
                LoopState(
                  arg,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) :: tail
              )
            case And(left, right) =>
              loop(
                LoopState(
                  left,
                  branchOnly,
                  false,
                  insideLambda,
                  cheapContext,
                  shadowed
                ) ::
                  LoopState(
                    right,
                    branchOnly,
                    false,
                    insideLambda,
                    cheapContext,
                    shadowed
                  ) ::
                  tail
              )
            case CheckVariantSet(arg, _, _, _) =>
              loop(
                LoopState(
                  arg,
                  branchOnly,
                  false,
                  insideLambda,
                  true,
                  shadowed
                ) :: tail
              )
            case SetMut(_, value) =>
              loop(
                LoopState(
                  value,
                  branchOnly,
                  false,
                  insideLambda,
                  false,
                  shadowed
                ) :: tail
              )
            case LetBool(arg, value, in) =>
              val shadowed1 =
                arg match {
                  case Right(name) => shadowed + name
                  case Left(_)     => shadowed
                }
              loop(
                LoopState(
                  value,
                  branchOnly,
                  false,
                  insideLambda,
                  cheapContext,
                  shadowed
                ) ::
                  LoopState(
                    in,
                    branchOnly,
                    false,
                    insideLambda,
                    cheapContext,
                    shadowed1
                  ) ::
                  tail
              )
            case LetMutBool(_, in) =>
              loop(
                LoopState(
                  in,
                  branchOnly,
                  false,
                  insideLambda,
                  cheapContext,
                  shadowed
                ) :: tail
              )
            case Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(
                  _
                ) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(
                  _
                ) | _: SuccNat.type | _: ZeroNat.type | _: TrueConst.type =>
              loop(tail)
          }
        case _ =>
          ()
      }

    loop(
      LoopState(
        lambda.body,
        branchOnly = false,
        directCallee = false,
        insideLambda = false,
        cheapContext = false,
        // The top-level lambda arguments are exactly the parameters we want to
        // measure, so only nested binders should shadow them during the walk.
        shadowed = lambda.recursiveName.toSet
      ) :: Nil
    )

    Vector.tabulate(args.length) { idx =>
      ParamDemand(
        totalUses(idx),
        eagerUses(idx),
        branchOnlyUses(idx),
        directCalleeUses(idx),
        nonDirectCalleeUses(idx),
        cheapPositionUses(idx)
      )
    }
  }
}
