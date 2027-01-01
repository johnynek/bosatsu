package dev.bosatsu.matchless

import Binders.Site
import Expr.isIdentity
import ExprAnalysis.{allNames, freshSyntheticNames}
import ExprTraversal.{allLocalAnonIds, allLocalAnonMutIds}
import ParamDemand.parameterDemandSummary
import RefreshAnonBinders.{freshIds, maxLocalAnonId, maxLocalAnonMutId}
import SplitProducts.Binding
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable

import cats.implicits._

object ApplyArgs {
  private def allNamesMany[A](exprs: IterableOnce[Expr[A]]): Set[Bindable] =
    exprs.iterator.foldLeft(Set.empty[Bindable]) { case (acc, ex) =>
      acc ++ allNames(ex)
    }

  private def resolveAlias[A](
      expr: Expr[A],
      aliases: Map[Bindable, Lambda[A]]
  ): Expr[A] =
    expr match {
      case Local(name) => aliases.getOrElse(name, expr)
      case _           => expr
    }

  // A later let may shadow one of the closure's captures. Leave such
  // closures bound until the known-value pass resolves them at creation.
  private def bindAlias[A](
      arg: Either[LocalAnon, Bindable],
      expr: Expr[A],
      aliases: Map[Bindable, Lambda[A]]
  ): Map[Bindable, Lambda[A]] =
    arg match {
      case Right(name) =>
        resolveAlias(expr, aliases) match {
          case lam: Lambda[A] if lam.captures.isEmpty => aliases.updated(name, lam)
          case _                                     => aliases - name
        }
      case Left(_) => aliases
    }

  private def substituteBindables[A](
      expr: Expr[A],
      subst: Map[Bindable, Expr[A]]
  ): Expr[A] =
    if (subst.isEmpty) expr
    else {
      def loopExpr(ex: Expr[A], env: Map[Bindable, Expr[A]]): Expr[A] = {
        ex match {
          case Local(name) =>
            env.getOrElse(name, ex)
          case Lambda(captures, recName, args, body) =>
            val bodyEnv = env -- recName.toSet -- args.toList
            Lambda.withCaptures(
              captures.map(loopExpr(_, env)),
              recName,
              args,
              loopExpr(body, bodyEnv)
            )
          case WhileExpr(cond, effectExpr, result) =>
            WhileExpr(loopBool(cond, env), loopExpr(effectExpr, env), result)
          case App(fn, appArgs) =>
            App(loopExpr(fn, env), appArgs.map(loopExpr(_, env)))
          case Let(arg, value, in) =>
            val value1 = loopExpr(value, env)
            val env1 =
              arg match {
                case Right(name) => env - name
                case Left(_)     => env
              }
            val in1 =
              if (env1.isEmpty) in
              else loopExpr(in, env1)
            Let(arg, value1, in1)
          case LetMut(name, in) =>
            LetMut(name, loopExpr(in, env))
          case If(cond, thenExpr, elseExpr) =>
            If(
              loopBool(cond, env),
              loopExpr(thenExpr, env),
              loopExpr(elseExpr, env)
            )
          case SwitchVariant(on, famArities, cases, default) =>
            SwitchVariant(
              loopCheap(on, env),
              famArities,
              cases.map { case (variant, branch) =>
                (variant, loopExpr(branch, env))
              },
              default.map(loopExpr(_, env))
            )
          case Always(cond, thenExpr) =>
            Always(loopBool(cond, env), loopExpr(thenExpr, env))
          case v: StringSlice[A] => v.mapInputs(loopCheap(_, env))
          case PrevNat(of) =>
            PrevNat(loopExpr(of, env))
          case ge: GetEnumElement[?] =>
            ge.copy(arg = loopCheap(ge.arg, env))
          case gs: GetStructElement[?] =>
            gs.copy(arg = loopCheap(gs.arg, env))
          case Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
              Literal(_) | CursorZero | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
              ZeroNat =>
            ex
        }
      }

      def loopCheap(ex: CheapExpr[A], env: Map[Bindable, Expr[A]]): CheapExpr[A] =
        loopExpr(ex, env) match {
          case ch: CheapExpr[A] => ch
          case notCheap         =>
            // $COVERAGE-OFF$
            sys.error(
              s"invariant violation: expected cheap expression during substitution, got: $notCheap"
            )
          // $COVERAGE-ON$
        }

      def loopBool(ex: BoolExpr[A], env: Map[Bindable, Expr[A]]): BoolExpr[A] = {
        ex match {
          case Compare(domain, left, rel, right) =>
            Compare(domain, loopCheap(left, env), rel, loopCheap(right, env))
          case EqualsNat(arg, nat) =>
            EqualsNat(loopCheap(arg, env), nat)
          case And(left, right) =>
            And(loopBool(left, env), loopBool(right, env))
          case CheckVariantSet(arg, expect, size, famArities) =>
            CheckVariantSet(loopCheap(arg, env), expect, size, famArities)
          case v: StringTest[A] => v.mapInputs(loopCheap(_, env))
          case SetMut(target, value) =>
            SetMut(target, loopExpr(value, env))
          case LetBool(arg, value, in) =>
            val value1 = loopExpr(value, env)
            val env1 =
              arg match {
                case Right(name) => env - name
                case Left(_)     => env
              }
            val in1 =
              if (env1.isEmpty) in
              else loopBool(in, env1)
            LetBool(arg, value1, in1)
          case LetMutBool(name, in) =>
            LetMutBool(name, loopBool(in, env))
          case TrueConst =>
            TrueConst
        }
      }

      loopExpr(expr, subst)
    }

  /** Apply args to an expression while pushing through branch structure and
    * reducing immediate lambda application into lets.
    */
  def applyArgs[A](fn: Expr[A], args: NonEmptyList[Expr[A]]): Expr[A] = {
    def betaReduce(lam: Lambda[A]): Expr[A] = {
      val Lambda(captures, recName, lamArgs, body) = lam
      val captureCount = captures.length
      val argCount = args.length
      val usedNames =
        allNames(body) |
          allNamesMany(captures.iterator ++ args.iterator) |
          recName.toSet ++
          lamArgs.iterator

      val tmpNames =
        freshSyntheticNames(
          prefix = "bsts_apply",
          count = captureCount + argCount,
          usedNames = usedNames
        )
      val (captureTmpNames, argTmpNames) = tmpNames.splitAt(captureCount)
      val captureTmpLocals =
        captureTmpNames.map(Local(_))

      val bodyWithCaptures =
        ClosureSlots.substitute(captureTmpLocals.toVector, body)

      val bodyWithArgs =
        Let.bindNamed(
          lamArgs.toList.zip(argTmpNames.map(name => Local(name): Expr[A])),
          bodyWithCaptures
        )

      val bodyWithRec =
        recName match {
          case Some(name) =>
            // We still bind the recursive lambda once at the call site; the win
            // is that the actual arguments can now flow through surrounding
            // control flow instead of staying behind an outer App node.
            val recLam =
              Lambda(
                captures = captureTmpLocals,
                recursiveName = recName,
                args = lamArgs,
                body = body
              )
            Let(name, recLam, bodyWithArgs)
          case None =>
            bodyWithArgs
        }

      val withArgTmps =
        Let.bindNamed(argTmpNames.zip(args.toList), bodyWithRec)

      Let.bindNamed(captureTmpNames.zip(captures), withArgTmps)
    }

    lazy val argAnonIds: Set[Long] = args.foldMap(allLocalAnonIds)
    lazy val argMutIds: Set[Long] = args.foldMap(allLocalAnonMutIds)

    def loop(ex: Expr[A], aliases: Map[Bindable, Lambda[A]]): Expr[A] =
      resolveAlias(ex, aliases) match {
        case lam: Lambda[A] if args.tail.isEmpty && isIdentity(lam) =>
          args.head
        case lam: Lambda[A] if lam.arity == args.length =>
          betaReduce(lam)
        case If(cond, thenExpr, elseExpr) =>
          If(cond, loop(thenExpr, aliases), loop(elseExpr, aliases))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            on,
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loop(branch, aliases))
            },
            default.map(loop(_, aliases))
          )
        case Always(cond, thenExpr) =>
          Always(cond, loop(thenExpr, aliases))
        case let @ Let(arg, expr, in) =>
          val canPushPastLet = arg match {
            case Left(anon) =>
              !argAnonIds(anon.ident)
            case Right(name) =>
              !args.exists(a => allNames(a)(name))
          }
          if (canPushPastLet) {
            Let(arg, expr, loop(in, bindAlias(arg, expr, aliases)))
          }
          // We stop when the let-bound name appears in any argument. Pushing would
          // risk changing which binder those argument references resolve to.
          else App(let, args)
        case letMut @ LetMut(name, in) =>
          // topLevelFunctionArity looks through LetMut, so we must push through
          // it too, or recoverTopLevelLambda builds x => letMut(x).
          if (!argMutIds(name.ident)) LetMut(name, loop(in, aliases))
          else App(letMut, args)
        case other =>
          // No additional structure to push through; keep this as a regular call.
          App(other, args)
      }

    loop(fn, Map.empty)
  }

  /** Whether evaluating this argument again runs no call and allocates
    * nothing, so that inlineApplyArgs may write it where it runs more often
    * than the call ran it:
    *
    *   - a CheapExpr: a local, a global, a literal, or a field read from
    *     one of these;
    *   - a bare constructor, which is a constant or a static function;
    *   - a lambda without captures, which is a static function too;
    *   - a lambda with captures that is not recursive, when every use of
    *     its parameter is the function of a call (demand.lambdaCalleeOnly).
    *     The pass that inlines then reduces each of those calls where it
    *     stands, which leaves no closure to create.
    *
    * Everything else is not free: a call, a constructor applied to fields
    * (an allocation), a let or a branch, a lambda with captures that the
    * callee passes on, stores or returns (one closure each time), and a
    * recursive lambda with captures (reducing a call of it binds the
    * closure in front of its body, once for each call).
    *
    * @param demand
    *   how the callee uses the parameter that `arg` is passed for
    */
  private def freeToRepeat[A](
      arg: Expr[A],
      demand: ParamDemand
  ): Boolean =
    arg match {
      case _: CheapExpr[A] | _: ConsExpr => true
      case Lambda(captures, recursiveName, _, _) =>
        captures.isEmpty || (recursiveName.isEmpty && demand.lambdaCalleeOnly)
      case _ => false
    }

  /** Apply args for inlining without introducing eager outer lets for the
    * actual arguments.
    */
  def inlineApplyArgs[A](fn: Expr[A], args: NonEmptyList[Expr[A]]): Expr[A] = {
    lazy val argNames = allNamesMany(args.iterator)
    lazy val argAnonIds = args.foldMap(allLocalAnonIds)
    lazy val argMutIds = args.foldMap(allLocalAnonMutIds)

    // Freshen the callee before substituting the actual arguments.
    def renameBinders(lam0: Lambda[A]): Lambda[A] = {
      val usedNames = allNames(lam0) | argNames
      val firstId =
        List(
          maxLocalAnonId(lam0),
          maxLocalAnonMutId(lam0),
          argAnonIds.foldLeft(-1L)(_ max _),
          argMutIds.foldLeft(-1L)(_ max _)
        ).max + 1L
      val rename = new Binders.Rename[A] {
        // The four prefixes are disjoint. Keep one cursor per prefix so
        // later binders never have to search past earlier allocations.
        private def names(prefix: String) =
          Bindable.freshPrefixedSyntheticIterator(prefix, usedNames)

        private lazy val recursive = names("bsts_inline_rec")
        private lazy val arguments = names("bsts_inline_arg")
        private lazy val lets = names("bsts_inline_let")
        private lazy val predicates = names("bsts_inline_bool")
        private val nextId = freshIds(App(lam0, args), firstId)

        protected def name(n: Bindable, site: Site): Bindable = site match {
          case Site.Recursive => recursive.next()
          case Site.Argument  => arguments.next()
          case Site.Let       => lets.next()
          case Site.LetBool   => predicates.next()
        }

        protected def id(i: Long): Long = nextId()

        override protected def finishLet(n: Binding, value: Expr[A], in: Expr[A]): Expr[A] =
          n.fold(Let(_, value, in), Let(_, value, in))
      }
      rename(lam0)
    }

    def betaInline(lam0: Lambda[A]): Expr[A] = {
      val lam @ Lambda(captures, recName, lamArgs, body) = renameBinders(lam0)
      val paramDemand = parameterDemandSummary(lam)
      val baseUsedNames =
        allNames(body) |
          allNamesMany(captures.iterator ++ args.iterator) |
          recName.toSet ++
          lamArgs.iterator
      // The callee's binders are fresh, so immutable captures can replace
      // their slots directly, even inside another closure's capture list.
      val bodyWithCaptures = ClosureSlots.substitute(captures.toVector, body)

      def needsMemo(arg: Expr[A], demand: ParamDemand): Boolean =
        // Arguments run left to right before the body. Preserve even unused
        // writes, and snapshot reads before another argument can mutate them.
        if (demand.unused) Expr.hasSideEffect(arg)
        else if (!Expr.isStable(arg)) true
        else arg match {
          case _: CheapExpr[A] => false
          case _ =>
            // Any eager use means the original call would have evaluated the
            // argument before entering the helper, so binding it once at the
            // call site preserves that behavior while avoiding duplication.
            ((demand.eagerUses > 0) &&
              ((demand.totalUses > 1) || (demand.cheapPositionUses > 0))) ||
              // CheapExpr positions such as EqualsNat/GetStructElement cannot
              // directly hold arbitrary constructor applications. Memoizing
              // any non-cheap selector input preserves eager call semantics
              // while giving substitution a cheap local to reference.
              (demand.cheapPositionUses > 0) ||
              // The call ran the argument once, so the body must not run
              // it twice. Written at its uses it can: two uses can lie on
              // one path, as in `if c: x.add(x) else: 0`, and a loop runs
              // one use many times (demand.loopUses), as replicate_List
              // does with its item. So an argument that is not free to
              // repeat is bound once in front of the body.
              //
              // A single use in the branch that ends a loop is not a loop
              // use: it runs at most once, so the argument stays there and
              // a call that never takes that branch skips it.
              //
              // What binding gives up: the bound argument also runs on a
              // path that does not read it, in a branch not taken or a
              // loop that makes no pass. The call ran it there as well.
              // ParamDemand does not say how many uses one path has, so
              // two uses in two exclusive branches are bound too, though
              // each path ran one. When the callee's test is known the
              // other branch is folded away, and an unread binding with
              // it.
              (!freeToRepeat(arg, demand) &&
                ((demand.totalUses > 1) || (demand.loopUses > 0)))
        }

      val argMemos = lamArgs.toList
        .zip(args.toList)
        .zip(paramDemand)
        .collect {
          case ((argName, argExpr), demand) if needsMemo(argExpr, demand) =>
            (argName, argExpr)
        }
      val argMemoNames =
        freshSyntheticNames(
          prefix = "bsts_inline_arg",
          count = argMemos.length,
          usedNames = baseUsedNames
        )
      val argMemoSubst =
        argMemos.iterator
          .map(_._1)
          .zip(argMemoNames.iterator.map(Local(_): Expr[A]))
          .toMap
      val directArgSubst =
        lamArgs.toList
          .zip(args.toList)
          .collect {
            case (argName, argExpr) if !argMemoSubst.contains(argName) =>
              (argName, argExpr)
          }
          .toMap
      val bodyWithArgs =
        substituteBindables(bodyWithCaptures, directArgSubst ++ argMemoSubst)

      val bodyWithRec =
        recName match {
          case Some(name) =>
            // Recursive calls still target a single lambda bound at the call
            // site; this keeps recursion intact while the non-recursive
            // arguments can still benefit from direct substitution.
            Let(name, lam, bodyWithArgs)
          case None =>
            bodyWithArgs
        }

      Let.bindNamed(argMemoNames.zip(argMemos.map(_._2)), bodyWithRec)
    }

    def loop(ex: Expr[A], aliases: Map[Bindable, Lambda[A]]): Expr[A] =
      resolveAlias(ex, aliases) match {
        case lam: Lambda[A] if args.tail.isEmpty && isIdentity(lam) =>
          args.head
        case lam: Lambda[A] if lam.arity == args.length =>
          betaInline(lam)
        case If(cond, thenExpr, elseExpr) =>
          If(cond, loop(thenExpr, aliases), loop(elseExpr, aliases))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            on,
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loop(branch, aliases))
            },
            default.map(loop(_, aliases))
          )
        case Always(cond, thenExpr) =>
          Always(cond, loop(thenExpr, aliases))
        case let @ Let(arg, expr, in) =>
          val canPushPastLet =
            arg match {
              case Right(name) =>
                !argNames(name)
              case Left(anon)  =>
                !argAnonIds(anon.ident)
            }
          if (canPushPastLet) {
            Let(arg, expr, loop(in, bindAlias(arg, expr, aliases)))
          } else App(let, args)
        case letMut @ LetMut(name, in) =>
          if (!argMutIds(name.ident)) LetMut(name, loop(in, aliases))
          else App(letMut, args)
        case other =>
          App(other, args)
      }

    loop(fn, Map.empty)
  }

  private def topLevelFunctionArity[A](expr: Expr[A]): Option[Int] = {
    def sameArity(left: Option[Int], right: Option[Int]): Option[Int] =
      (left, right) match {
        case (Some(l), Some(r)) if l == r => Some(l)
        case _                            => None
      }

    def loop(
        ex: Expr[A],
        bindableArities: Map[Bindable, Int],
        anonArities: Map[Long, Int]
    ): Option[Int] =
      ex match {
        case fn: Lambda[A] =>
          Some(fn.arity)
        case Local(name) =>
          bindableArities.get(name)
        case LocalAnon(id) =>
          anonArities.get(id)
        case Let(arg, value, in) =>
          val valueArity = loop(value, bindableArities, anonArities)
          arg match {
            case Right(name) =>
              val bindableArities1 =
                valueArity match {
                  case Some(ar) => bindableArities.updated(name, ar)
                  case None     => bindableArities - name
                }
              loop(in, bindableArities1, anonArities)
            case Left(anon) =>
              val anonArities1 =
                valueArity match {
                  case Some(ar) => anonArities.updated(anon.ident, ar)
                  case None     => anonArities - anon.ident
                }
              loop(in, bindableArities, anonArities1)
          }
        case LetMut(_, in) =>
          loop(in, bindableArities, anonArities)
        case Always(_, thenExpr) =>
          loop(thenExpr, bindableArities, anonArities)
        case If(_, thenExpr, els) =>
          sameArity(
            loop(thenExpr, bindableArities, anonArities),
            loop(els, bindableArities, anonArities)
          )
        case SwitchVariant(_, _, cases, default) =>
          val defaultArity = default.flatMap(loop(_, bindableArities, anonArities))
          cases.foldLeft(defaultArity) {
            case (acc, (_, branch)) =>
              sameArity(acc, loop(branch, bindableArities, anonArities))
          }
        case _ =>
          None
      }

    loop(expr, Map.empty, Map.empty)
  }

  /** Recover a top-level lambda when normalization pushes lambda creation into
    * control-flow branches.
    */
  def recoverTopLevelLambda[A](expr: Expr[A]): Expr[A] =
    expr match {
      case _: Lambda[A] => expr
      case other        =>
        topLevelFunctionArity(other) match {
          case None        => other
          case Some(arity) =>
            val usedNames = allNames(other)
            val args: NonEmptyList[Bindable] =
              NonEmptyList.fromListUnsafe(
                freshSyntheticNames(
                  prefix = s"bsts_top$arity",
                  count = arity,
                  usedNames = usedNames
                )
              )
            val appArgs: NonEmptyList[Expr[A]] =
              args.map[Expr[A]](arg => Local(arg))
            applyArgs(other, appArgs) match {
              // Only recover a lambda if the call moved into the control
              // flow. Otherwise inlining it would just rebuild this call.
              case App(_, _) => other
              case body      => Lambda(Nil, None, args, body)
            }
        }
    }
}
