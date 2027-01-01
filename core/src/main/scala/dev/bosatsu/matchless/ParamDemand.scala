package dev.bosatsu.matchless

import dev.bosatsu.Identifier.Bindable

/** How the body of a lambda uses one of its parameters.
  *
  * @param loopUses
  *   those of totalUses that a loop of the body can evaluate more than
  *   once in one call of the lambda: the uses in the condition or the body
  *   of a WhileExpr, outside any closure body, and not in a branch that
  *   always ends the loop (see ParamDemand.Loops). An argument that is
  *   written at such a use can be evaluated on every pass, and a function
  *   that is called there can be called on every pass.
  */
final case class ParamDemand(
    totalUses: Int,
    eagerUses: Int,
    branchOnlyUses: Int,
    directCalleeUses: Int,
    nonDirectCalleeUses: Int,
    cheapPositionUses: Int,
    loopUses: Int
) {
  def unused: Boolean = totalUses == 0
  def deferrable: Boolean =
    (branchOnlyUses > 0) && (eagerUses == 0)
  def lambdaCalleeOnly: Boolean =
    (totalUses > 0) && (nonDirectCalleeUses == 0)
}

object ParamDemand {
  /** Where a node of a lambda body is with respect to the loops of the body.
    *
    * @param repeated
    *   whether a loop can evaluate the node more than once in one call of
    *   the lambda
    * @param exits
    *   the loops that have the node in their body with no other loop in
    *   between, innermost first: the cell that keeps each one running (see
    *   runCell), and `repeated` at its WhileExpr
    */
  private final case class Loops(
      repeated: Boolean,
      exits: List[(LocalAnonMut, Boolean)]
  ) {
    /** The same for a branch below the node, or for the whole body of the
      * innermost loop. A branch that always ends that loop is evaluated at
      * most once each time the WhileExpr is, so it is where the WhileExpr
      * is. That is how a call in the base case of a `loop` function is told
      * from a call that each step makes.
      */
    @annotation.tailrec
    def at[A](branch: Expr[A]): Loops =
      exits match {
        case (cell, outside) :: rest if alwaysClears(branch, cell) =>
          Loops(outside, rest).at(branch)
        case _ => this
      }

    /** For the body of a loop at this node. */
    def inBodyOf[A](loop: WhileExpr[A]): Loops =
      runCell(loop) match {
        case Some(cell) =>
          Loops(repeated = true, (cell, repeated) :: exits).at(loop.effectExpr)
        // Nothing says which branch ends this loop, and none can be
        // taken to end a loop around it: the passes of this one repeat it.
        case None => Loops.inside
      }
  }

  private object Loops {
    // In no loop.
    val none: Loops = Loops(repeated = false, exits = Nil)
    // In a loop, where no branch is known to end one: in the condition of
    // any loop, which is evaluated before each pass, and in the body of a
    // loop that runCell does not know.
    val inside: Loops = Loops(repeated = true, exits = Nil)
  }

  /** The cell that keeps a loop running, when the condition of the loop is
    * only a test of it. Lowering builds every loop that way: the cell is
    * true on entry, and the branch that produces the result sets it to
    * false.
    */
  private[matchless] def runCell[A](loop: WhileExpr[A]): Option[LocalAnonMut] =
    loop.cond match {
      case CheckVariantSet(cell: LocalAnonMut, _, _, _)
          if loop.cond == Expr.isTrueExpr(cell) =>
        Some(cell)
      case _ => None
    }

  /** Whether evaluating `expr` always sets `cell` to false, so that the
    * loop that `cell` keeps running ends with the pass that evaluates
    * `expr`. The assignment has to be in the sequence that ends with the
    * result of `expr`: one in a bound value, a condition or an argument is
    * not looked for, and neither is a later assignment that would set the
    * cell again, which no loop of Lowering has.
    */
  private[matchless] def alwaysClears[A](expr: Expr[A], cell: LocalAnonMut): Boolean = {
    @annotation.tailrec
    def loop(todo: List[Expr[A]]): Boolean =
      todo match {
        case Nil => true
        case Always(SetMut(target, Expr.FalseExpr), _) :: rest if target == cell =>
          loop(rest)
        case Always(_, in) :: rest    => loop(in :: rest)
        case Let(_, _, in) :: rest    => loop(in :: rest)
        case LetMut(_, in) :: rest    => loop(in :: rest)
        case If(_, thenExpr, elseExpr) :: rest =>
          loop(thenExpr :: elseExpr :: rest)
        case SwitchVariant(_, _, cases, default) :: rest =>
          loop(cases.toList.map(_._2) ::: default.toList ::: rest)
        case _ => false
      }

    loop(expr :: Nil)
  }

  /** How a lambda uses its parameters.
    *
    * @param params
    *   one summary for each parameter, in order
    * @param closuresOverParams
    *   one entry for each closure that the body creates outside any other
    *   closure and that captures nothing but parameters: the indices of
    *   those parameters, each with the number of times the closure body
    *   reads it (see ExprTraversal.countReads, stopped above one for each
    *   slot). A call that passes a literal, a global
    *   or a closed value that moves cheaply (see ClosedValue) for each of
    *   them can build that closure without allocating once it is inlined,
    *   because SimplifyKnownConditions.inlineStaticCaptures then takes
    *   every capture out of it. A closure with any other capture is not
    *   listed: it keeps a slot whatever the arguments are.
    * @param calledCaptures
    *   one entry for each slot of a closure that the body creates outside
    *   any other closure, when the slot holds a parameter and the closure
    *   body only calls it: the index of the parameter, and the number of
    *   arguments of each call (ExprTraversal.directCalls). The closure may
    *   capture other things as well. If these captures are the only uses
    *   of the parameter that are not direct calls, a call that passes a
    *   lambda with captures for it creates that lambda and these closures,
    *   and only the closures once it is inlined, because
    *   SimplifyKnownConditions.inlineStaticCaptures then moves the lambda
    *   into each of them (see CalledLambda).
    */
  final case class LambdaDemand(
      params: Vector[ParamDemand],
      closuresOverParams: List[Map[Int, Int]],
      calledCaptures: List[(Int, List[Int])]
  )

  def parameterDemandSummary[A](
      lambda: Lambda[A]
  ): Vector[ParamDemand] =
    lambdaDemand(lambda).params

  def lambdaDemand[A](
      lambda: Lambda[A]
  ): LambdaDemand = {
    val args = lambda.args.toList
    val indexOf = args.zipWithIndex.toMap
    val totalUses = Array.fill(args.length)(0)
    val eagerUses = Array.fill(args.length)(0)
    val branchOnlyUses = Array.fill(args.length)(0)
    val directCalleeUses = Array.fill(args.length)(0)
    val nonDirectCalleeUses = Array.fill(args.length)(0)
    val cheapPositionUses = Array.fill(args.length)(0)
    val loopUses = Array.fill(args.length)(0)
    val closuresOverParams = List.newBuilder[Map[Int, Int]]
    val calledCaptures = List.newBuilder[(Int, List[Int])]

    inline def record(
        name: Bindable,
        branchOnly: Boolean,
        directCallee: Boolean,
        insideLambda: Boolean,
        repeated: Boolean,
        cheapContext: Boolean
    ): Unit =
      indexOf.get(name) match {
        case Some(idx) =>
          totalUses(idx) += 1
          if (repeated) loopUses(idx) += 1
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
        loops: Loops,
        cheapContext: Boolean,
        shadowed: Set[Bindable]
    )

    @annotation.tailrec
    def loop(todo: List[LoopState]): Unit =
      todo match {
        case LoopState(node, branchOnly, directCallee, insideLambda, loops, cheapContext, shadowed) :: tail =>
          node match {
            case Local(name) if !shadowed(name) =>
              record(name, branchOnly, directCallee, insideLambda, loops.repeated, cheapContext)
              loop(tail)
            case Local(_) =>
              loop(tail)
            case Lambda(captures, recName, lamArgs, body) =>
              // Captures are read in the scope that creates the closure,
              // so a let that shadows a parameter there hides it here too.
              // A closure inside another one captures that one's slots and
              // locals, never a parameter, so only the body's own closures
              // can qualify.
              if (!insideLambda && captures.nonEmpty) {
                captures.iterator.zipWithIndex.foreach {
                  case (Local(name), slot) if !shadowed(name) =>
                    for {
                      param <- indexOf.get(name)
                      calls <- ExprTraversal.directCalls(body, ClosureSlot(slot))
                    } calledCaptures += ((param, calls))
                  case _ => ()
                }
                val params = captures.collect {
                  case Local(name) if !shadowed(name) && indexOf.contains(name) =>
                    indexOf(name)
                }
                if (params.length == captures.length)
                  // Slot i holds params(i). A parameter in two slots is
                  // read as often as both together.
                  closuresOverParams += params.zipWithIndex.groupMapReduce(_._1) {
                    case (_, slot) =>
                      ExprTraversal.countReads(body, ClosureSlot(slot), 1)
                  }(_ + _)
              }
              val captureStates =
                captures.foldRight(tail) { (capture, acc) =>
                  LoopState(capture, branchOnly, false, insideLambda, loops, cheapContext, shadowed) :: acc
                }
              loop(
                LoopState(
                  body,
                  branchOnly = false,
                  directCallee = false,
                  insideLambda = true,
                  // The closure body runs where the closure is called.
                  // What a loop repeats here is the creation of the
                  // closure, which reads the captures above.
                  loops = Loops.none,
                  cheapContext = false,
                  shadowed = shadowed ++ recName.toSet ++ lamArgs.toList
                ) :: captureStates
              )
            case whileExpr @ WhileExpr(cond, effectExpr, _) =>
              loop(
                LoopState(cond, branchOnly, false, insideLambda, Loops.inside, false, shadowed) ::
                  LoopState(effectExpr, branchOnly, false, insideLambda, loops.inBodyOf(whileExpr), false, shadowed) ::
                  tail
              )
            case App(appFn, appArgs) =>
              val argStates =
                appArgs.toList.foldRight(tail) { (arg, acc) =>
                  LoopState(arg, branchOnly, false, insideLambda, loops, false, shadowed) :: acc
                }
              loop(
                LoopState(appFn, branchOnly, true, insideLambda, loops, false, shadowed) :: argStates
              )
            case Let(arg, value, in) =>
              val shadowed1 =
                arg match {
                  case Right(name) => shadowed + name
                  case Left(_)     => shadowed
                }
              loop(
                LoopState(value, branchOnly, false, insideLambda, loops, false, shadowed) ::
                  LoopState(in, branchOnly, false, insideLambda, loops, cheapContext, shadowed1) ::
                  tail
              )
            case LetMut(_, in) =>
              loop(
                LoopState(in, branchOnly, false, insideLambda, loops, cheapContext, shadowed) :: tail
              )
            case If(cond, thenExpr, elseExpr) =>
              loop(
                LoopState(cond, branchOnly, false, insideLambda, loops, true, shadowed) ::
                  LoopState(thenExpr, true, false, insideLambda, loops.at(thenExpr), false, shadowed) ::
                  LoopState(elseExpr, true, false, insideLambda, loops.at(elseExpr), false, shadowed) ::
                  tail
              )
            case SwitchVariant(on, _, cases, default) =>
              val branchStates =
                cases.toList.foldRight(default.fold(tail) { branch =>
                  LoopState(branch, true, false, insideLambda, loops.at(branch), false, shadowed) :: tail
                }) { case ((_, branch), acc) =>
                  LoopState(branch, true, false, insideLambda, loops.at(branch), false, shadowed) :: acc
                }
              loop(
                LoopState(on, branchOnly, false, insideLambda, loops, true, shadowed) :: branchStates
              )
            case Always(cond, thenExpr) =>
              loop(
                LoopState(cond, branchOnly, false, insideLambda, loops, false, shadowed) ::
                  LoopState(thenExpr, branchOnly, false, insideLambda, loops, false, shadowed) ::
                  tail
              )
            case s: StringSlice[A] =>
              loop(s.inputs.map(x => LoopState(x, branchOnly, false, insideLambda, loops, true, shadowed)) ::: tail)
            case PrevNat(of) =>
              loop(
                LoopState(of, branchOnly, false, insideLambda, loops, false, shadowed) :: tail
              )
            case ge: GetEnumElement[?] =>
              loop(
                LoopState(ge.arg, branchOnly, false, insideLambda, loops, true, shadowed) :: tail
              )
            case gs: GetStructElement[?] =>
              loop(
                LoopState(gs.arg, branchOnly, false, insideLambda, loops, true, shadowed) :: tail
              )
            case Compare(_, left, _, right) =>
              loop(
                LoopState(left, branchOnly, false, insideLambda, loops, true, shadowed) ::
                  LoopState(right, branchOnly, false, insideLambda, loops, true, shadowed) ::
                  tail
              )
            case EqualsNat(arg, _) =>
              loop(LoopState(arg, branchOnly, false, insideLambda, loops, true, shadowed) :: tail)
            case And(left, right) =>
              loop(
                LoopState(left, branchOnly, false, insideLambda, loops, cheapContext, shadowed) ::
                  LoopState(right, branchOnly, false, insideLambda, loops, cheapContext, shadowed) ::
                  tail
              )
            case CheckVariantSet(arg, _, _, _) =>
              loop(LoopState(arg, branchOnly, false, insideLambda, loops, true, shadowed) :: tail)
            case s: StringTest[A] =>
              loop(s.inputs.map(x => LoopState(x, branchOnly, false, insideLambda, loops, true, shadowed)) ::: tail)
            case SetMut(_, value) =>
              loop(
                LoopState(value, branchOnly, false, insideLambda, loops, false, shadowed) :: tail
              )
            case LetBool(arg, value, in) =>
              val shadowed1 =
                arg match {
                  case Right(name) => shadowed + name
                  case Left(_)     => shadowed
                }
              loop(
                LoopState(value, branchOnly, false, insideLambda, loops, cheapContext, shadowed) ::
                  LoopState(in, branchOnly, false, insideLambda, loops, cheapContext, shadowed1) ::
                  tail
              )
            case LetMutBool(_, in) =>
              loop(
                LoopState(in, branchOnly, false, insideLambda, loops, cheapContext, shadowed) :: tail
              )
            case Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
                Literal(_) | _: CursorZero.type | MakeEnum(_, _, _) | MakeStruct(_) | _: SuccNat.type |
                _: ZeroNat.type | _: TrueConst.type =>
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
        loops = Loops.none,
        cheapContext = false,
        // The top-level lambda arguments are exactly the parameters we want to
        // measure, so only nested binders should shadow them during the walk.
        shadowed = lambda.recursiveName.toSet
      ) :: Nil
    )

    LambdaDemand(
      Vector.tabulate(args.length) { idx =>
        ParamDemand(
          totalUses(idx),
          eagerUses(idx),
          branchOnlyUses(idx),
          directCalleeUses(idx),
          nonDirectCalleeUses(idx),
          cheapPositionUses(idx),
          loopUses(idx)
        )
      },
      closuresOverParams.result(),
      calledCaptures.result()
    )
  }
}
