package dev.bosatsu

import cats.Eq
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.rankn.{Type, TypeEnv}

import Identifier.Bindable

object TypedExprLoopRecurLowering {
  import TypedExpr._

  private type Group = NonEmptyList[(Bindable, Type)]

  // Local minimal-allocation Option product for this file.
  private inline def map2[A, B, C](
      oa: Option[A],
      inline ob: => Option[B]
  )(inline fn: (A, B) => C): Option[C] =
    if (oa.isDefined) {
      // we don't have to compute ob if oa isn't defined
      val compB = ob
      if (compB.isDefined) Some(fn(oa.get, compB.get))
      else None
    } else None

  private def isSelfFn[A](name: Bindable, te: TypedExpr[A]): Boolean =
    te match {
      case Generic(_, in)       => isSelfFn(name, in)
      case Annotation(in, _, _) => isSelfFn(name, in)
      case Local(vn, _, _)      => vn == name
      case _                    => false
    }

  // Only descend into tail positions of this binding. In particular, a
  // nested loop owns its Recur nodes. None means we rewrote no call.
  private def rewriteTailCalls[A](
      name: Bindable,
      te: TypedExpr[A]
  ): Option[TypedExpr[A]] =
    te match {
      case Generic(q, in) =>
        rewriteTailCalls(name, in).map(Generic(q, _))
      case Annotation(in, tpe, qev) =>
        rewriteTailCalls(name, in).map(Annotation(_, tpe, qev))
      case App(fn, args, tpe, tag) if isSelfFn(name, fn) =>
        Some(Recur(args, tpe, tag))
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, in) = flattenLets(let)
        if (lets.exists(_._1 == name)) None
        else rewriteTailCalls(name, in).map(letAllNonRecWithTags(lets, _))
      case Let(arg, ex, in, rec, tag) if arg != name =>
        rewriteTailCalls(name, in).map(Let(arg, ex, _, rec, tag))
      case m @ Match(arg, branches, tag) =>
        val branches1 = ListUtil.mapConserveNel(branches) { branch =>
          if (
            branch.pattern.names.contains(name) || branch.guardBindings
              .contains(name)
          )
            branch
          else
            rewriteTailCalls(name, branch.expr) match {
              case None       => branch
              case Some(body) =>
                branch.copyNode(branch.pattern, branch.guardNode, body)(using
                  branch.patternRegion
                )
            }
        }
        Option.unless(branches1 eq branches)(
          Match(m.matchKind, arg, branches1, tag)
        )
      case _ => None
    }

  // Reader-only helper: this inspects shape and must never be used to rebuild
  // expressions, since it drops type wrappers.
  @annotation.tailrec
  private def stripTypeWrappers[A](te: TypedExpr[A]): TypedExpr[A] =
    te match {
      case Generic(_, in)       => stripTypeWrappers(in)
      case Annotation(in, _, _) => stripTypeWrappers(in)
      case other                => other
    }

  private def isPredefBoolCtor[A](
      te: TypedExpr[A],
      ctorName: String
  ): Boolean =
    stripTypeWrappers(te) match {
      case Global(
            PackageName.PredefName,
            Identifier.Constructor(`ctorName`),
            _,
            _
          ) =>
        true
      case _ =>
        false
    }

  private def decodeSourceLoopMatchGuard[A](
      guardExpr: TypedExpr[A]
  ): Option[TypedExpr.MatchGuard[A]] =
    stripTypeWrappers(guardExpr) match {
      // Recursive source `loop`/`recur` branches should have already
      // classified whole-guard `matches` forms as scoped guards. If such a
      // branch still reaches loop lowering in the canonical `match ... True/False`
      // encoding, recover the scoped form before binder-sensitive rewrites.
      case Match(argExpr, branches, _) =>
        branches.toList match {
          case head :: tail :: Nil
              if tail.pattern == Pattern.WildCard &&
                tail.guardNode.isEmpty &&
                isPredefBoolCtor(head.expr, "True") &&
                isPredefBoolCtor(tail.expr, "False") =>
            Some(
              TypedExpr.MatchGuard(
                argExpr,
                head.pattern,
                head.guard
              )(using head.patternRegion)
            )
          case _ =>
            None
        }
      case _ =>
        None
    }

  private def recursiveGuardRecoveryProvenance(
      tag: Any,
      branchCount: Int
  ): Option[Vector[Boolean]] =
    tag match {
      case Declaration.Match(kind, _, cases) if kind.isRecursive =>
        val provenance =
          cases.get.toList.map(
            _.guard.exists(Declaration.ConditionalMatch.unapply(_).nonEmpty)
          )
        if (provenance.lengthCompare(branchCount) == 0)
          Some(provenance.toVector)
        else None
      case _ =>
        None
    }

  private def restoreRecursiveMatchGuard[A](
      branch: TypedExpr.Branch[A],
      allowRecovery: Boolean
  ): TypedExpr.Branch[A] =
    if (!allowRecovery) branch
    else
      branch.guardNode match {
        case Some(TypedExpr.BoolGuard(guardExpr)) =>
          decodeSourceLoopMatchGuard(guardExpr) match {
            case Some(matchGuard) =>
              branch.copyNode(branch.pattern, Some(matchGuard), branch.expr)(
                using branch.patternRegion
              )
            case None =>
              branch
          }
        case _ =>
          branch
      }

  private case class GroupedLambda[A](
      groupsRev: NonEmptyList[Group],
      terminalBody: TypedExpr[A],
      wrappers: List[TypedExpr[A] => TypedExpr[A]]
  ) {
    def rebuild(body: TypedExpr[A]): TypedExpr[A] =
      wrappers.foldLeft(body)((in, wrap) => wrap(in))

    // The parameter groups, outermost first.
    lazy val groups: NonEmptyList[Group] = groupsRev.reverse

    // Every parameter of every group, in the order a full call supplies
    // them.
    lazy val args: Group = groups.flatMap(identity)

    lazy val arities: Vector[Int] = groups.iterator.map(_.length).toVector

    def distinctNames(name: Bindable): Boolean = {
      val names = args.iterator.map(_._1).toSet
      !names(name) && names.size == args.length
    }
  }

  // Collect nested lambda groups from a recursive binding expression.
  // We allow Generic/Annotation wrappers and non-recursive Let wrappers
  // between groups, e.g. fn -> (x = 2; (a, b) -> ...).
  private def collectGroupedLambdas[A](
      name: Bindable,
      expr: TypedExpr[A]
  ): Option[GroupedLambda[A]] = {
    // A let between groups stays outside the loop. Its value must be
    // independent of the changing slots, and its binder must leave the
    // self name and all slot initializers in scope.
    def invariantLet(
        grouped: GroupedLambda[A],
        arg: Bindable,
        value: TypedExpr[A]
    ): Boolean =
      arg != name && value.notFree(name) &&
        grouped.groupsRev.forall(_.forall { case (n, _) =>
          arg != n && value.notFree(n)
        })

    // Only commit wrappers to the path when we reach another lambda. A let
    // after the last group can depend on a changing argument and must run
    // again on every iteration.
    @annotation.tailrec
    def scan(
        te: TypedExpr[A],
        last: Option[GroupedLambda[A]],
        wrappers: List[TypedExpr[A] => TypedExpr[A]]
    ): Option[GroupedLambda[A]] =
      te match {
        case Generic(q, in) =>
          scan(in, last, (in1 => Generic(q, in1)) :: wrappers)
        case Annotation(in, tpe, qev) =>
          scan(in, last, (in1 => Annotation(in1, tpe, qev)) :: wrappers)
        case Let(arg, ex, in, RecursionKind.NonRecursive, tag)
            if last.exists(invariantLet(_, arg, ex)) =>
          scan(
            in,
            last,
            (
                in1 => Let(arg, ex, in1, RecursionKind.NonRecursive, tag)
            ) :: wrappers
          )
        case AnnotatedLambda(args, body, tag) =>
          val grouped = GroupedLambda[A](
            last.fold(NonEmptyList.one(args))(_.groupsRev.prepend(args)),
            body,
            (body1 => AnnotatedLambda(args, body1, tag)) :: wrappers
          )
          scan(body, Some(grouped), grouped.wrappers)
        case _ =>
          last
      }

    scan(expr, None, Nil).filter(_.groupsRev.tail.nonEmpty)
  }

  final private class CallShape[A](
      fnName: Bindable,
      groupedArities: Vector[Int],
      erased: Boolean
  ) {
    @annotation.tailrec
    def unapplyApp(
        curr: TypedExpr[A],
        acc: List[NonEmptyList[TypedExpr[A]]]
    ): (TypedExpr[A], List[NonEmptyList[TypedExpr[A]]]) =
      // In (f(x): T)(y) a widening can change the type expected for y.
      // Only the erased lowering can look through it between applications.
      (if (erased) stripTypeWrappers(curr) else curr) match {
        case App(fn, args, _, _) =>
          unapplyApp(fn, args :: acc)
        case other =>
          (other, acc)
      }

    def saturated(
        groups: List[NonEmptyList[TypedExpr[A]]]
    ): Option[NonEmptyList[NonEmptyList[TypedExpr[A]]]] =
      NonEmptyList.fromList(groups).filter { gs =>
        gs.length == groupedArities.length &&
        gs.iterator
          .zip(groupedArities.iterator)
          .forall { case (args, expectedArity) => args.length == expectedArity }
      }

    private def localNameOf(te: TypedExpr[A]): Option[Bindable] =
      stripTypeWrappers(te) match {
        case Local(n, _, _) => Some(n)
        case _              => None
      }

    // Generic and Annotation have no runtime effect. A typed rewrite
    // must still preserve the types at both ends of a forwarding lambda.
    private def sameTypeOrErased(
        left: TypedExpr[A],
        right: TypedExpr[A]
    ): Boolean =
      erased || left.getType.sameAs(right.getType)

    private def etaExpandedGroups(
        head: TypedExpr[A],
        outerGroups: List[NonEmptyList[TypedExpr[A]]]
    ): Option[List[NonEmptyList[TypedExpr[A]]]] =
      // Reader-only shape check: wrappers may appear from local ascriptions.
      // We do not rebuild from stripped nodes.
      stripTypeWrappers(head) match {
        case lam @ AnnotatedLambda(lambdaArgs, lambdaBody, _)
            if sameTypeOrErased(head, lam) =>
          outerGroups match {
            case applied :: rest if applied.length == lambdaArgs.length =>
              val call = stripTypeWrappers(lambdaBody)
              val (innerHead, innerGroups) = unapplyApp(call, Nil)
              if (
                innerGroups.isEmpty || !isSelfFn(fnName, innerHead) ||
                !sameTypeOrErased(call, lambdaBody)
              ) None
              else {
                val lastGroup = innerGroups.last
                val lambdaArgNames = lambdaArgs.toList.map(_._1)
                val prefix = innerGroups.init
                // A forwarded local may have been instantiated at its use.
                val forwards =
                  lastGroup.length == lambdaArgs.length &&
                    lastGroup.iterator
                      .zip(lambdaArgNames.iterator)
                      .zip(applied.iterator)
                      .forall { case ((arg, n), actual) =>
                        localNameOf(arg).contains(n) &&
                        sameTypeOrErased(arg, actual)
                      }
                // (x -> f(p)(x))(a) can become f(p)(a) when p does not
                // depend on x. Both p and a may be computations.
                if (
                  forwards &&
                  !lambdaArgNames.contains(fnName) &&
                  prefix.forall(
                    _.forall(arg => lambdaArgNames.forall(arg.notFree))
                  )
                ) Some(prefix ++ (applied :: rest))
                else None
              }
            case _ =>
              None
          }
        case _ =>
          None
      }

    def groupsOf(
        app: TypedExpr[A]
    ): Option[List[NonEmptyList[TypedExpr[A]]]] = {
      val (head, groups) = unapplyApp(app, Nil)
      if (isSelfFn(fnName, head)) Some(groups)
      else etaExpandedGroups(head, groups)
    }

    def saturatedCall(
        app: TypedExpr[A]
    ): Option[NonEmptyList[NonEmptyList[TypedExpr[A]]]] =
      groupsOf(app).flatMap(saturated)
  }

  // Keep the original typed arguments, including their instantiations. The
  // only consumer of a flattened argument list is the erased call emitter.
  final private[bosatsu] class ErasedLoop[
      A
  ] private[TypedExprLoopRecurLowering] (
      val name: Bindable,
      val args: NonEmptyList[Bindable],
      val groupCount: Int,
      val needsSelf: Boolean,
      shape: CallShape[A]
  ) {
    def arguments(app: TypedExpr[A]): Option[NonEmptyList[TypedExpr[A]]] =
      shape.saturatedCall(app).map(_.flatMap(identity))
  }

  // A saturated tail call jumps within the last lambda. Any other use,
  // including one in the arguments of a jump, needs the original grouped
  // function. Only a plan with no remaining uses can justify source `loop`.
  private def erasedPlan[A](
      name: Bindable,
      grouped: GroupedLambda[A]
  ): Option[ErasedLoop[A]] = {
    val body = grouped.terminalBody
    val shape = new CallShape[A](name, grouped.arities, erased = true)

    def safeGuard(branch: Branch[A]): Boolean =
      branch.pattern.names.contains(name) ||
        branch.foldGuardExprScoped(true)(
          (ok, g) => ok && g.notFree(name),
          (ok, g) =>
            ok && (branch.guardBindings.contains(name) || g.notFree(name))
        )

    @annotation.tailrec
    def scan(
        todo: List[TypedExpr[A]],
        hasJump: Boolean,
        needsSelf: Boolean
    ): Option[ErasedLoop[A]] =
      todo match {
        case head :: rest if !(hasJump && needsSelf) =>
          head match {
            case Generic(_, in)       => scan(in :: rest, hasJump, needsSelf)
            case Annotation(in, _, _) => scan(in :: rest, hasJump, needsSelf)
            case Let(arg, rhs, in, _, _) if arg != name =>
              scan(in :: rest, hasJump, needsSelf || !rhs.notFree(name))
            case Match(arg, branches, _) =>
              val next = branches.foldLeft(rest) { (acc, branch) =>
                if (branch.allBindings.contains(name)) acc
                else branch.expr :: acc
              }
              val keepSelf =
                needsSelf || !arg.notFree(name) || !branches.forall(safeGuard)
              scan(next, hasJump, keepSelf)
            case app @ App(_, _, _, _) =>
              shape.saturatedCall(app) match {
                case Some(groups) =>
                  val keepSelf =
                    needsSelf || !groups.forall(_.forall(_.notFree(name)))
                  scan(rest, hasJump = true, needsSelf = keepSelf)
                case None =>
                  scan(rest, hasJump, needsSelf || !app.notFree(name))
              }
            case _ => scan(rest, hasJump, needsSelf || !head.notFree(name))
          }
        case _ =>
          // Once we have both kinds of use, further calls cannot change
          // the plan. Matchless checks each jump against the same shape.
          Option.when(hasJump)(
            new ErasedLoop(
              name,
              grouped.args.map(_._1),
              grouped.arities.length,
              needsSelf,
              shape
            )
          )
      }

    if (grouped.distinctNames(name))
      scan(body :: Nil, hasJump = false, needsSelf = false)
    else None
  }

  private[bosatsu] def erasedGroupedLoop[A](
      name: Bindable,
      expr: TypedExpr[A]
  ): Option[ErasedLoop[A]] =
    collectGroupedLambdas(name, expr)
      .filterNot(_ => isMonomorphicRecursiveBinding(name, expr))
      .flatMap(erasedPlan(name, _))

  // A binding of name to grouped, which has several parameter groups, where
  // every use of name in the body is a call that supplies all the groups.
  // Only FlattenedCalls.fromGrouped can make one.
  //
  // flatBody is the body after the last group with each such call
  // name(g1)...(gn) written as the one call name(g1 ++ ... ++ gn). The binding
  // around it still gives name the grouped type, so flatBody is not well
  // typed where it stands and must not be put back there. It is a private
  // field that nothing returns. lower is the only way out, and no flat call
  // survives it:
  //   - when every one is a tail call, they all become Recur (loopBody)
  //   - otherwise name is renamed to a helper bound at the flat type
  //   - or, past the arity limit of a function, the body is the one grouped
  //     has, as it was before flattening
  final private class FlattenedCalls[A] private (
      grouped: GroupedLambda[A],
      name: Bindable,
      flatBody: TypedExpr[A]
  ) {
    // The parameters of all the groups: the slots of the loop, or the
    // parameters of the helper.
    private def args: Group = grouped.args

    // flatBody with every flat call turned into a Recur, when they are all
    // tail calls. Flattening found at least one self-call and checked every
    // application against the complete parameter list. A free reference
    // after the tail rewrite would still need a stack frame, e.g. a call
    // under a lambda.
    private def loopBody: Option[TypedExpr[A]] =
      rewriteTailCalls(name, flatBody).filter(_.notFree(name))

    // Whether lower gives a loop that makes no call to name. The recursion
    // check requires this of a `loop` (see canLowerGroupedLoop), and lower
    // decides by the same loopBody.
    def lowersToLoop: Boolean = loopBody.isDefined

    def lower: TypedExpr[A] = {
      val tag = grouped.terminalBody.tag
      val terminal = loopBody match {
        case Some(rewritten) => buildLoop(name, args, rewritten, tag)
        case None if args.length > Type.FnType.MaxSize =>
          // Loop slots have no function arity limit. A flat helper does.
          grouped.terminalBody
        case None =>
          // The helper rebinds the same distinct parameters as the groups.
          // Only the recursive name needs to change: each free use of name
          // in flatBody is the head of a flat call, which has the type of
          // the helper.
          val avoid =
            allVarsSet(flatBody :: Nil) ++ args.iterator.map(_._1) + name
          val helperName = Bindable.freshSyntheticIterator(avoid).next()
          val rhs = substituteAll(Map(name -> helperName), flatBody)
          val helper = AnnotatedLambda(args, rhs, tag)
          val fn = Local(helperName, helper.getType, tag)
          val initial = args.map { case (n, tpe) => Local(n, tpe, tag) }
          val call = App(fn, initial, flatBody.getType, tag)
          lowerExpr(Let(helperName, helper, call, RecursionKind.Recursive, tag))
      }
      grouped.rebuild(terminal)
    }
  }

  private object FlattenedCalls {
    // Write each call fnName(g1)...(gn) in the body after the last group of
    // grouped as one call with the arguments of all the groups. The result is
    // empty when the body uses fnName in any other way or not at all, and
    // when two parameters have one name or one of them is named fnName: a
    // loop slot or helper parameter for each would then not mean what the
    // groups do.
    //
    // grouped is the value of a monomorphic recursive binding of fnName (see
    // flattenGroupedSelfCalls, the only caller), so every call has the types
    // of the parameters.
    //
    // The body with flat calls is built here and goes straight into the
    // private field of a FlattenedCalls: no other code sees it.
    def fromGrouped[A](
        grouped: GroupedLambda[A],
        fnName: Bindable
    ): Option[FlattenedCalls[A]] = {
      val te = grouped.terminalBody
      // The type of a function taking all the parameters at once.
      val flatFnType = Type.Fun(grouped.args.map(_._2), te.getType)

      // A rewritten part of the body. Its expr can hold flat calls, so the
      // type is local: only this method can make one or read it.
      case class RewriteResult(
          expr: TypedExpr[A],
          changed: Boolean,
          sawSelfRef: Boolean
      )

      val shape = new CallShape[A](fnName, grouped.arities, erased = false)

      def rewriteToFlatCall(
          groups: NonEmptyList[NonEmptyList[TypedExpr[A]]],
          tpe: Type,
          tag: A,
          canRecurHere: Boolean
      ): Option[RewriteResult] =
        groups
          .traverse { group =>
            group.traverse(recur(_, canRecurHere))
          }
          .map { group1 =>
            val flatArgs = group1.flatMap(_.map(_.expr))
            // fnName is bound at the grouped type, and is used here at
            // flatFnType: this node is only well typed once FlattenedCalls
            // has replaced it with a Recur or renamed it to a helper bound at
            // flatFnType.
            val app1 = App(
              Local(fnName, flatFnType, tag),
              flatArgs,
              tpe,
              tag
            )
            // A flat call always changes shape and always corresponds to a
            // recursive self-call.
            RewriteResult(app1, changed = true, sawSelfRef = true)
          }

      def recur(
          expr: TypedExpr[A],
          canRecur: Boolean
      ): Option[RewriteResult] =
        expr match {
          case g @ Generic(q, in) =>
            recur(in, canRecur).map { in1 =>
              val expr1 =
                if (in1.changed) Generic(q, in1.expr)
                else g
              RewriteResult(expr1, in1.changed, in1.sawSelfRef)
            }
          case a @ Annotation(in, tpe, qev) =>
            recur(in, canRecur).map { in1 =>
              val expr1 =
                if (in1.changed) Annotation(in1.expr, tpe, qev)
                else a
              RewriteResult(expr1, in1.changed, in1.sawSelfRef)
            }
          case lam @ AnnotatedLambda(args, body, tag) =>
            val canRecurBody = canRecur && !args.exists(_._1 == fnName)
            recur(body, canRecurBody).map { body1 =>
              val expr1 =
                if (body1.changed) AnnotatedLambda(args, body1.expr, tag)
                else lam
              RewriteResult(expr1, changed = body1.changed, body1.sawSelfRef)
            }
          case app @ App(fn, args, tpe, tag) =>
            val self = if (canRecur) shape.groupsOf(app) else None
            self match {
              case Some(groups) =>
                shape
                  .saturated(groups)
                  .flatMap(rewriteToFlatCall(_, tpe, tag, canRecur))
              case None =>
                // Leave possible self-calls and eta expansions intact so recur
                // can check their full application groups at the spine boundary.
                val spine = flattenApp2[A](
                  app,
                  callee => {
                    val (head, _) = shape.unapplyApp(callee, Nil)
                    stripTypeWrappers(head) match {
                      case Local(n, _, _)           => !canRecur || n != fnName
                      case AnnotatedLambda(_, _, _) => false
                      case _                        => true
                    }
                  }
                )
                spine match {
                  case Some((steps, last)) =>
                    val rewritten = steps.traverse { step =>
                      map2(recur(step.fn, canRecur), recur(step.arg, canRecur)) {
                        (fn1, arg1) => (fn1, arg1)
                      }
                    }
                    map2(rewritten, recur(last, canRecur)) { (steps1, last1) =>
                      val changed = last1.changed || steps1.exists {
                        case (fn1, arg1) => fn1.changed || arg1.changed
                      }
                      val sawSelf = last1.sawSelfRef || steps1.exists {
                        case (fn1, arg1) => fn1.sawSelfRef || arg1.sawSelfRef
                      }
                      val expr1 =
                        if (!changed) app
                        else {
                          val rebuilt =
                            steps.zip(steps1).map { case (step, (fn1, arg1)) =>
                              step.copy(fn = fn1.expr, arg = arg1.expr)
                            }
                          rebuildApp2(rebuilt, last1.expr)
                        }
                      RewriteResult(expr1, changed, sawSelf)
                    }
                  case None =>
                    map2(
                      recur(fn, canRecur),
                      args.traverse(recur(_, canRecur))
                    ) { (fn1, args1) =>
                      val changed = fn1.changed || args1.exists(_.changed)
                      val sawSelf = fn1.sawSelfRef || args1.exists(_.sawSelfRef)
                      val expr1 =
                        if (changed) App(fn1.expr, args1.map(_.expr), tpe, tag)
                        else app
                      RewriteResult(expr1, changed, sawSelf)
                    }
                }
            }
          case let @ Let(arg, ex, in, rec, tag) =>
            val (exCanRecur, inCanRecur) =
              if (arg == fnName) {
                // `in` is under the new binder, so outer `fnName` is shadowed.
                // For recursive lets, `ex` is also scoped to the inner binder.
                if (rec.isRecursive) (false, false)
                else (canRecur, false)
              } else (canRecur, canRecur)
            map2(
              recur(ex, exCanRecur),
              recur(in, inCanRecur)
            ) { (ex1, in1) =>
              val changed = ex1.changed || in1.changed
              val sawSelf = ex1.sawSelfRef || in1.sawSelfRef
              val expr1 =
                if (changed) Let(arg, ex1.expr, in1.expr, rec, tag)
                else let
              RewriteResult(expr1, changed, sawSelf)
            }
          case m @ Match(arg, branches, tag) =>
            def rewriteGuard(
                branch: TypedExpr.Branch[A],
                canRecurOuter: Boolean,
                canRecurInner: Boolean
            ): Option[(Option[TypedExpr.BranchGuard[A]], Boolean, Boolean)] =
              branch.guardNode match {
                case Some(TypedExpr.BoolGuard(guardExpr)) =>
                  recur(guardExpr, canRecurOuter).map { guard1 =>
                    val changed = guard1.changed
                    val guardNode1 =
                      if (changed) Some(TypedExpr.BoolGuard(guard1.expr))
                      else branch.guardNode
                    (guardNode1, changed, guard1.sawSelfRef)
                  }
                case Some(
                      guard @ TypedExpr.MatchGuard(argExpr, pattern, guardOpt)
                    ) =>
                  map2(
                    recur(argExpr, canRecurOuter),
                    guardOpt.traverse(recur(_, canRecurInner))
                  ) { (arg1, innerGuard1) =>
                    val changed = arg1.changed || innerGuard1.exists(_.changed)
                    val sawSelf =
                      arg1.sawSelfRef || innerGuard1.exists(_.sawSelfRef)
                    val guardNode1 =
                      if (!changed) branch.guardNode
                      else
                        Some(
                          TypedExpr.MatchGuard(
                            arg1.expr,
                            pattern,
                            innerGuard1.map(_.expr)
                          )(using guard.patternRegion)
                        )
                    (guardNode1, changed, sawSelf)
                  }
                case None =>
                  Some((None, false, false))
              }

            map2(
              recur(arg, canRecur),
              branches.traverse { branch =>
                val canRecurOuter =
                  canRecur && !branch.pattern.names.contains(fnName)
                val canRecurInner =
                  canRecurOuter && !branch.guardBindings.contains(fnName)
                map2(
                  rewriteGuard(branch, canRecurOuter, canRecurInner),
                  recur(branch.expr, canRecurInner)
                ) { (guard1, expr1) =>
                  val (guardNode1, guardChanged, guardSawSelf) = guard1
                  val changed = guardChanged || expr1.changed
                  val sawSelf = guardSawSelf || expr1.sawSelfRef
                  val branch1 =
                    if (changed) {
                      branch.copyNode(branch.pattern, guardNode1, expr1.expr)(
                        using branch.patternRegion
                      )
                    } else branch
                  (branch1, changed, sawSelf)
                }
              }
            ) { (arg1, branches1) =>
              val changed = arg1.changed || branches1.exists(_._2)
              val sawSelf = arg1.sawSelfRef || branches1.exists(_._3)
              RewriteResult(
                Match(m.matchKind, arg1.expr, branches1.map(_._1), tag),
                changed,
                sawSelf
              )
            }
          case nested @ Loop(_, _, _) if !canRecur || nested.notFree(fnName) =>
            // A nested def may already have lowered to its own loop. It can
            // stay intact when it has no reference to the outer function.
            Some(RewriteResult(nested, changed = false, sawSelfRef = false))
          case Loop(_, _, _) | Recur(_, _, _) =>
            None
          case Local(n, _, _) if canRecur && (n == fnName) =>
            // Bare self-reference escapes the supported full-application shape.
            None
          case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
            Some(RewriteResult(n, changed = false, sawSelfRef = false))
        }

      if (!grouped.distinctNames(fnName)) None
      else
        recur(te, canRecur = true).collect {
          case res if res.sawSelfRef =>
            new FlattenedCalls(grouped, fnName, res.expr)
        }
    }
  }

  private def isMonomorphicRecursiveBinding[A](
      fnName: Bindable,
      expr: TypedExpr[A]
  ): Boolean = {
    val expectedFnType = stripTypeWrappers(expr).getType
    val expectedFnTypeVars =
      Type.freeBoundTyVars(expectedFnType :: Nil).toSet

    def loop(
        te: TypedExpr[A],
        canRecur: Boolean,
        expectedVarsInScope: Set[Type.Var.Bound],
        expectedVarsShadowed: Boolean
    ): Boolean =
      te match {
        case Generic(q, in) =>
          val qVars = q.vars.iterator.map(_._1).toSet
          // Track where expected function-type vars are bound, and detect when
          // a nested Generic reuses one (shadowing). Self-call checks under
          // that shadowed scope are rejected below.
          val expectedVarsShadowed1 =
            expectedVarsShadowed || qVars.exists(expectedVarsInScope)
          val expectedVarsInScope1 =
            expectedVarsInScope ++ qVars.intersect(expectedFnTypeVars)
          loop(in, canRecur, expectedVarsInScope1, expectedVarsShadowed1)
        case Annotation(in, _, _) =>
          loop(in, canRecur, expectedVarsInScope, expectedVarsShadowed)
        case AnnotatedLambda(args, body, _) =>
          // Lambda binders only affect term-variable recursion visibility.
          // Type-level stability is checked on self-call heads at App sites.
          val canRecurBody = canRecur && !args.exists(_._1 == fnName)
          loop(body, canRecurBody, expectedVarsInScope, expectedVarsShadowed)
        case app @ App(fn, args, _, _) =>
          def valid(child: TypedExpr[A]): Boolean =
            loop(child, canRecur, expectedVarsInScope, expectedVarsShadowed)

          def validFn(fn: TypedExpr[A]): Boolean =
            (!canRecur || !isSelfFn(fnName, fn) ||
              (!expectedVarsShadowed && fn.getType.sameAs(expectedFnType))) &&
              valid(fn)

          TypedExpr.flattenApp2(app) match {
            case Some((steps, last)) =>
              steps.forall(step => validFn(step.fn) && valid(step.arg)) &&
              valid(last)
            case None =>
              validFn(fn) && args.forall(valid)
          }
        case Let(arg, ex, in, rec, _) =>
          if (arg == fnName) {
            if (rec.isRecursive)
              loop(
                ex,
                canRecur = false,
                expectedVarsInScope,
                expectedVarsShadowed
              ) && loop(
                in,
                canRecur = false,
                expectedVarsInScope,
                expectedVarsShadowed
              )
            else
              loop(
                ex,
                canRecur,
                expectedVarsInScope,
                expectedVarsShadowed
              ) && loop(
                in,
                canRecur = false,
                expectedVarsInScope,
                expectedVarsShadowed
              )
          } else {
            loop(ex, canRecur, expectedVarsInScope, expectedVarsShadowed) &&
            loop(in, canRecur, expectedVarsInScope, expectedVarsShadowed)
          }
        case Loop(args, body, _) =>
          val argsStable = args.forall { case (_, initExpr) =>
            loop(initExpr, canRecur, expectedVarsInScope, expectedVarsShadowed)
          }
          val canRecurBody = canRecur && !args.exists(_._1 == fnName)
          argsStable && loop(
            body,
            canRecurBody,
            expectedVarsInScope,
            expectedVarsShadowed
          )
        case Recur(args, _, _) =>
          args.forall(
            loop(_, canRecur, expectedVarsInScope, expectedVarsShadowed)
          )
        case Match(arg, branches, _) =>
          loop(arg, canRecur, expectedVarsInScope, expectedVarsShadowed) &&
          branches.forall { branch =>
            val canRecurOuter =
              canRecur && !branch.pattern.names.contains(fnName)
            val canRecurInner =
              canRecurOuter && !branch.guardBindings.contains(fnName)
            val guardValid =
              branch.guardNode match {
                case Some(TypedExpr.BoolGuard(guardExpr)) =>
                  loop(
                    guardExpr,
                    canRecurOuter,
                    expectedVarsInScope,
                    expectedVarsShadowed
                  )
                case Some(TypedExpr.MatchGuard(argExpr, _, guardOpt)) =>
                  loop(
                    argExpr,
                    canRecurOuter,
                    expectedVarsInScope,
                    expectedVarsShadowed
                  ) &&
                  guardOpt.forall(
                    loop(
                      _,
                      canRecurInner,
                      expectedVarsInScope,
                      expectedVarsShadowed
                    )
                  )
                case None =>
                  true
              }
            guardValid &&
            loop(
              branch.expr,
              canRecurInner,
              expectedVarsInScope,
              expectedVarsShadowed
            )
          }
        case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
          true
      }

    loop(
      expr,
      canRecur = true,
      expectedVarsInScope = Set.empty,
      expectedVarsShadowed = false
    )
  }

  private case class MonomorphicRec[A](name: Bindable, expr: TypedExpr[A])

  private def toMonomorphicRec[A](
      name: Bindable,
      expr: TypedExpr[A]
  ): Option[MonomorphicRec[A]] =
    if (isMonomorphicRecursiveBinding(name, expr))
      Some(MonomorphicRec(name, expr))
    else None

  private def buildLoop[A](
      name: Bindable,
      args: Group,
      rewritten: TypedExpr[A],
      tag: A
  ): TypedExpr[A] = {
    val avoid = allVarsSet(rewritten :: Nil) ++ args.iterator.map(_._1) + name
    val fresh = Bindable.freshSyntheticIterator(avoid)
    val slots = args.map { case (n, tpe) =>
      (fresh.next(), Local(n, tpe, tag))
    }
    val renames = args.iterator.map(_._1).zip(slots.iterator.map(_._1)).toMap
    Loop(slots, substituteAll(renames, rewritten), tag)
  }

  // TypedExpr loop/recur lowering is currently restricted to monomorphic
  // recursion so loop argument types remain stable in the typed AST. Generic
  // wrappers are still allowed when recursive calls preserve the same
  // instantiated self-call head type.
  // Polymorphic recursion can be optimized later after type erasure:
  // https://github.com/johnynek/bosatsu/issues/1749
  private def flattenGroupedSelfCalls[A](
      mono: MonomorphicRec[A]
  ): Option[FlattenedCalls[A]] =
    collectGroupedLambdas(mono.name, mono.expr)
      .flatMap(FlattenedCalls.fromGrouped(_, mono.name))

  // Check the same tree as lowerBinding, including recovered guard scopes
  // and any loops introduced for nested definitions. A type-changing call
  // must instead have a plan that Matchless can consume after erasure.
  private[bosatsu] def canLowerGroupedLoop[A](
      name: Bindable,
      expr: TypedExpr[A]
  ): Boolean = {
    val lowered = lowerExpr(expr)
    toMonomorphicRec(name, lowered) match {
      case Some(mono) => flattenGroupedSelfCalls(mono).exists(_.lowersToLoop)
      case None       =>
        collectGroupedLambdas(name, lowered)
          .flatMap(erasedPlan(name, _))
          .exists(!_.needsSelf)
    }
  }

  private def lowerBinding[A](
      name: Bindable,
      rec: RecursionKind,
      expr: TypedExpr[A]
  ): TypedExpr[A] = {
    val lowered = lowerExpr(expr)
    if (!rec.isRecursive) lowered
    else
      toMonomorphicRec(name, lowered)
        .flatMap { mono =>
          flattenGroupedSelfCalls(mono) match {
            case Some(calls) => Some(calls.lower)
            case None        => lowerRecursiveBinding(mono)
          }
        }
        .getOrElse(lowered)
  }

  private def lowerRecursiveBinding[A](
      mono: MonomorphicRec[A]
  ): Option[TypedExpr[A]] = {
    val name = mono.name
    def loop(expr: TypedExpr[A]): Option[TypedExpr[A]] =
      expr match {
        case Generic(q, in) =>
          loop(in).map(Generic(q, _))
        case Annotation(in, tpe, qev) =>
          loop(in).map(Annotation(_, tpe, qev))
        case AnnotatedLambda(args, body, tag) if !args.exists(_._1 == name) =>
          rewriteTailCalls(name, body).map { rewritten =>
            AnnotatedLambda(args, buildLoop(name, args, rewritten, tag), tag)
          }
        case _ => None
      }

    loop(mono.expr)
  }

  private def lowerExpr[A](te: TypedExpr[A]): TypedExpr[A] =
    te match {
      case g @ Generic(q, in) =>
        val in1 = lowerExpr(in)
        if (in1 eq in) g else Generic(q, in1)
      case a @ Annotation(in, tpe, qev) =>
        val in1 = lowerExpr(in)
        if (in1 eq in) a else Annotation(in1, tpe, qev)
      case lam @ AnnotatedLambda(args, body, tag) =>
        val body1 = lowerExpr(body)
        if (body1 eq body) lam
        else AnnotatedLambda(args, body1, tag)
      case app @ App(_, _, _, _) =>
        TypedExpr.mapAppChildren(app)(lowerExpr(_))
      case let @ Let(arg, expr, in, rec, tag) =>
        val expr1 = lowerBinding(arg, rec, expr)
        val in1 = lowerExpr(in)
        if ((expr1 eq expr) && (in1 eq in)) let
        else Let(arg, expr1, in1, rec, tag)
      case loopExpr @ Loop(args, body, tag) =>
        val args1 = ListUtil.mapConserveNel(args) { arg =>
          val (n, initExpr) = arg
          val initExpr1 = lowerExpr(initExpr)
          if (initExpr1 eq initExpr) arg else (n, initExpr1)
        }
        val body1 = lowerExpr(body)
        if ((args1 eq args) && (body1 eq body)) loopExpr
        else Loop(args1, body1, tag)
      case recur @ Recur(args, tpe, tag) =>
        val args1 = ListUtil.mapConserveNel(args)(lowerExpr(_))
        if (args1 eq args) recur
        else Recur(args1, tpe, tag)
      case m @ Match(arg, branches, tag) =>
        val branches0 =
          recursiveGuardRecoveryProvenance(tag, branches.length) match {
            case Some(provenance) =>
              val restored =
                branches.toList
                  .zip(provenance.iterator)
                  .map { case (branch, allowRecovery) =>
                    restoreRecursiveMatchGuard(branch, allowRecovery)
                  }
              NonEmptyList.fromListUnsafe(restored)
            case None =>
              branches
          }
        val arg1 = lowerExpr(arg)
        val branches1 = ListUtil.mapConserveNel(branches0) { branch =>
          val guard1 = branch.mapGuardNodeExpr(lowerExpr(_))
          val expr1 = lowerExpr(branch.expr)
          if (guard1.eq(branch.guardNode) && (expr1 eq branch.expr)) branch
          else
            branch.copyNode(branch.pattern, guard1, expr1)(using
              branch.patternRegion
            )
        }
        if ((arg1 eq arg) && (branches1 eq branches)) m
        else Match(m.matchKind, arg1, branches1, tag)
      case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
        n
    }

  def lowerAll[A](
      lets: List[(Bindable, RecursionKind, TypedExpr[A])]
  ): List[(Bindable, RecursionKind, TypedExpr[A])] =
    lets.map { case (n, rec, te) =>
      (n, rec, lowerBinding(n, rec, te))
    }

  def lowerProgram[A, V](
      prog: Program[TypeEnv[V], TypedExpr[Declaration], A]
  ): Program[TypeEnv[V], TypedExpr[Declaration], A] = {
    val Program(typeEnv, lets, extDefs, stmts) = prog
    Program(typeEnv, lowerAll(lets), extDefs, stmts)
  }

  def lower[A: Eq](te: TypedExpr[A]): Option[TypedExpr[A]] = {
    val lowered = lowerExpr(te)
    if ((lowered: TypedExpr[A]) === te) None
    else Some(lowered)
  }
}
