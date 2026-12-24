package dev.bosatsu.matchless

import Expr.isIdentity
import ExprAnalysis.{allNames, freshSyntheticNames}
import ExprTraversal.{allLocalAnonIds, allLocalAnonMutIds}
import ParamDemand.parameterDemandSummary
import RefreshAnonBinders.{AnonRenameEnv, maxLocalAnonId, maxLocalAnonMutId}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.Identifier

import cats.implicits._

object ApplyArgs {
  private def allNamesMany[A](exprs: IterableOnce[Expr[A]]): Set[Bindable] =
    exprs.iterator.foldLeft(Set.empty[Bindable]) { case (acc, ex) =>
      acc ++ allNames(ex)
    }

  private def substituteClosureSlots[A](
      slots: Vector[CheapExpr[A]],
      expr: Expr[A]
  ): Expr[A] = {
    def loopExpr(ex: Expr[A]): Expr[A] =
      ex match {
        case cheap: CheapExpr[A] =>
          loopCheap(cheap)
        case Lambda(captures, recName, args, body) =>
          // ClosureSlot indices are local to each lambda body, so we only
          // rewrite captures and leave the inner body unchanged.
          Lambda(captures.map(loopExpr), recName, args, body)
        case App(fn, appArgs) =>
          applyArgs(loopExpr(fn), appArgs.map(loopExpr))
        case Let(arg, value, in) =>
          Let(arg, loopExpr(value), loopExpr(in))
        case LetMut(name, in) =>
          LetMut(name, loopExpr(in))
        case If(cond, thenExpr, elseExpr) =>
          If(loopBool(cond), loopExpr(thenExpr), loopExpr(elseExpr))
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            loopCheap(on),
            famArities,
            cases.map { case (variant, branch) =>
              (variant, loopExpr(branch))
            },
            default.map(loopExpr)
          )
        case Always(cond, thenExpr) =>
          Always(loopBool(cond), loopExpr(thenExpr))
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(loopBool(cond), loopExpr(effectExpr), result)
        case PrevNat(of) =>
          PrevNat(loopExpr(of))
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          ex
      }

    def loopCheap(ex: CheapExpr[A]): CheapExpr[A] =
      ex match {
        case ClosureSlot(idx) =>
          slots.lift(idx) match {
            case Some(ch) => ch
            case None     =>
              // $COVERAGE-OFF$
              sys.error(
                s"missing closure slot $idx in expression: $expr"
              )
            // $COVERAGE-ON$
          }
        case ge: GetEnumElement[?] =>
          ge.copy(arg = loopCheap(ge.arg))
        case gs: GetStructElement[?] =>
          gs.copy(arg = loopCheap(gs.arg))
        case Local(_) | Global(_, _, _) | LocalAnon(_) | LocalAnonMut(_) |
            Literal(_) | LitInt64(_) =>
          ex
      }

    def loopBool(ex: BoolExpr[A]): BoolExpr[A] =
      ex match {
        case CompareLit(arg, rel, lit) =>
          CompareLit(loopCheap(arg), rel, lit)
        case CompareInt(left, rel, right) =>
          CompareInt(loopCheap(left), rel, loopCheap(right))
        case CompareInt64(left, rel, right) =>
          CompareInt64(loopCheap(left), rel, loopCheap(right))
        case CompareFloat64(left, rel, right) =>
          CompareFloat64(loopCheap(left), rel, loopCheap(right))
        case EqualsNat(arg, nat) =>
          EqualsNat(loopCheap(arg), nat)
        case And(left, right) =>
          And(loopBool(left), loopBool(right))
        case CheckVariant(arg, expect, size, famArities) =>
          CheckVariant(loopCheap(arg), expect, size, famArities)
        case CheckVariantSet(arg, expect, size, famArities) =>
          CheckVariantSet(loopCheap(arg), expect, size, famArities)
        case SetMut(target, value) =>
          SetMut(target, loopExpr(value))
        case LetBool(arg, value, in) =>
          LetBool(arg, loopExpr(value), loopBool(in))
        case LetMutBool(name, in) =>
          LetMutBool(name, loopBool(in))
        case TrueConst =>
          TrueConst
      }

    loopExpr(expr)
  }

  private def resolveAlias[A](
      expr: Expr[A],
      aliases: Map[Bindable, Lambda[A]],
      seen: Set[Bindable]
  ): Expr[A] =
    expr match {
      case Local(name) if !seen(name) =>
        aliases.get(name) match {
          case Some(lam) => resolveAlias(lam, aliases, seen + name)
          case None      => expr
        }
      case _ =>
        expr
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
            if (bodyEnv.isEmpty) ex
            else
              Lambda(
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
          case PrevNat(of) =>
            PrevNat(loopExpr(of, env))
          case ge: GetEnumElement[?] =>
            ge.copy(arg = loopCheap(ge.arg, env))
          case gs: GetStructElement[?] =>
            gs.copy(arg = loopCheap(gs.arg, env))
          case Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
              Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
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
          case CompareLit(arg, rel, lit) =>
            CompareLit(loopCheap(arg, env), rel, lit)
          case CompareInt(left, rel, right) =>
            CompareInt(loopCheap(left, env), rel, loopCheap(right, env))
          case CompareInt64(left, rel, right) =>
            CompareInt64(loopCheap(left, env), rel, loopCheap(right, env))
          case CompareFloat64(left, rel, right) =>
            CompareFloat64(loopCheap(left, env), rel, loopCheap(right, env))
          case EqualsNat(arg, nat) =>
            EqualsNat(loopCheap(arg, env), nat)
          case And(left, right) =>
            And(loopBool(left, env), loopBool(right, env))
          case CheckVariant(arg, expect, size, famArities) =>
            CheckVariant(loopCheap(arg, env), expect, size, famArities)
          case CheckVariantSet(arg, expect, size, famArities) =>
            CheckVariantSet(loopCheap(arg, env), expect, size, famArities)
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
      val captureTmpLocals: List[CheapExpr[A]] =
        captureTmpNames.map(Local(_))

      val bodyWithCaptures =
        substituteClosureSlots(captureTmpLocals.toVector, body)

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

    // only computed if we reach a LetMut
    lazy val argMutIds: Set[Long] = args.foldMap(allLocalAnonMutIds)

    def loop(ex: Expr[A], aliases: Map[Bindable, Lambda[A]]): Expr[A] =
      resolveAlias(ex, aliases, Set.empty) match {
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
            case Left(_) =>
              true
            case Right(name) =>
              !args.exists(a => allNames(a)(name))
          }
          if (canPushPastLet) {
            val aliases1 =
              arg match {
                case Right(name) =>
                  resolveAlias(expr, aliases, Set.empty) match {
                    case lam: Lambda[A] => aliases.updated(name, lam)
                    case _              => aliases - name
                  }
                case Left(_) =>
                  aliases
              }
            Let(arg, expr, loop(in, aliases1))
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

  /** Apply args for inlining without introducing eager outer lets for the
    * actual arguments.
    */
  def inlineApplyArgs[A](fn: Expr[A], args: NonEmptyList[Expr[A]]): Expr[A] = {
    lazy val argNames = allNamesMany(args.iterator)
    lazy val argAnonIds = args.foldMap(allLocalAnonIds)
    lazy val argMutIds = args.foldMap(allLocalAnonMutIds)

    case class RenameEnv(
        bindables: Map[Bindable, Bindable],
        ids: AnonRenameEnv
    )
    val emptyRenameEnv = RenameEnv(Map.empty, AnonRenameEnv.empty)

    case class RenameState(
        usedNames: Set[Bindable],
        nextId: Long
    ) {
      def freshName(prefix: String): (Bindable, RenameState) = {
        val next =
          Identifier.Bindable
            .freshPrefixedSyntheticIterator(prefix, usedNames)
            .next()
        (next, copy(usedNames = usedNames + next))
      }

      def freshAnon: (LocalAnon, RenameState) = {
        val next = LocalAnon(nextId)
        (next, copy(nextId = nextId + 1L))
      }

      def freshMut: (LocalAnonMut, RenameState) = {
        val next = LocalAnonMut(nextId)
        (next, copy(nextId = nextId + 1L))
      }
    }

    // This is the Matchless equivalent of an unshadow pass: once we copy the
    // callee body into the caller, every binder that crosses the inline
    // boundary must be fresh before we substitute the actual arguments.
    def renameBinders(lam0: Lambda[A]): Lambda[A] = {
      def loopExpr(
          ex: Expr[A],
          env: RenameEnv,
          st: RenameState
      ): (Expr[A], RenameState) =
        ex match {
          case cheap: CheapExpr[A] =>
            loopCheap(cheap, env, st)
          case lam: Lambda[A] =>
            loopLambda(lam, env, st)
          case WhileExpr(cond, effectExpr, result) =>
            val result1 =
              env.ids.muts.get(result.ident).fold(result)(LocalAnonMut(_))
            val (cond1, st1) = loopBool(cond, env, st)
            val (effect1, st2) = loopExpr(effectExpr, env, st1)
            (WhileExpr(cond1, effect1, result1), st2)
          case App(appFn, appArgs) =>
            val (fn1, st1) = loopExpr(appFn, env, st)
            val (args1Rev, st2) =
              appArgs.toList.foldLeft((List.empty[Expr[A]], st1)) {
                case ((acc, stN), arg) =>
                  val (arg1, stN1) = loopExpr(arg, env, stN)
                  (arg1 :: acc, stN1)
              }
            (App(fn1, NonEmptyList.fromListUnsafe(args1Rev.reverse)), st2)
          case Let(arg, value, in) =>
            val (value1, st1) = loopExpr(value, env, st)
            arg match {
              case Right(name) =>
                val (name1, st2) = st1.freshName("bsts_inline_let")
                val env1 = env.copy(bindables = env.bindables.updated(name, name1))
                val (in1, st3) = loopExpr(in, env1, st2)
                (Let(name1, value1, in1), st3)
              case Left(anon) =>
                val (anon1, st2) = st1.freshAnon
                val env1 =
                  env.copy(ids = env.ids.copy(anons = env.ids.anons.updated(anon.ident, anon1.ident)))
                val (in1, st3) = loopExpr(in, env1, st2)
                (Let(anon1, value1, in1), st3)
            }
          case LetMut(name, in) =>
            val (name1, st1) = st.freshMut
            val env1 =
              env.copy(ids = env.ids.copy(muts = env.ids.muts.updated(name.ident, name1.ident)))
            val (in1, st2) = loopExpr(in, env1, st1)
            (LetMut(name1, in1), st2)
          case If(cond, thenExpr, elseExpr) =>
            val (cond1, st1) = loopBool(cond, env, st)
            val (then1, st2) = loopExpr(thenExpr, env, st1)
            val (else1, st3) = loopExpr(elseExpr, env, st2)
            (If(cond1, then1, else1), st3)
          case SwitchVariant(on, famArities, cases, default) =>
            val (on1, st1) = loopCheap(on, env, st)
            val (cases1Rev, st2) =
              cases.toList.foldLeft((List.empty[(Int, Expr[A])], st1)) {
                case ((acc, stN), (variant, branch)) =>
                  val (branch1, stN1) = loopExpr(branch, env, stN)
                  ((variant, branch1) :: acc, stN1)
              }
            val (default1, st3) =
              default match {
                case Some(defaultExpr) =>
                  val (defaultExpr1, stN) = loopExpr(defaultExpr, env, st2)
                  (Some(defaultExpr1), stN)
                case None =>
                  (None, st2)
              }
            (
              SwitchVariant(
                on1,
                famArities,
                NonEmptyList.fromListUnsafe(cases1Rev.reverse),
                default1
              ),
              st3
            )
          case Always(cond, thenExpr) =>
            val (cond1, st1) = loopBool(cond, env, st)
            val (then1, st2) = loopExpr(thenExpr, env, st1)
            (Always(cond1, then1), st2)
          case PrevNat(of) =>
            val (of1, st1) = loopExpr(of, env, st)
            (PrevNat(of1), st1)
          case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
            (ex, st)
        }

      def loopLambda(
          lam: Lambda[A],
          env: RenameEnv,
          st: RenameState
      ): (Lambda[A], RenameState) = {
        val Lambda(captures, recName, lamArgs, body) = lam
        val (captures1Rev, st1) =
          captures.foldLeft((List.empty[Expr[A]], st)) { case ((acc, stN), cap) =>
            val (cap1, stN1) = loopExpr(cap, env, stN)
            (cap1 :: acc, stN1)
          }
        val (recName1, st2, env1) =
          recName match {
            case Some(name) =>
              val (name1, stN) = st1.freshName("bsts_inline_rec")
              (Some(name1), stN, env.copy(bindables = env.bindables.updated(name, name1)))
            case None =>
              (None, st1, env)
          }
        val (argsRev, st3, env2) =
          lamArgs.toList.foldLeft((List.empty[Bindable], st2, env1)) {
            case ((acc, stN, envN), arg) =>
              val (arg1, stN1) = stN.freshName("bsts_inline_arg")
              (
                arg1 :: acc,
                stN1,
                envN.copy(bindables = envN.bindables.updated(arg, arg1))
              )
          }
        val (body1, st4) = loopExpr(body, env2, st3)
        (
          Lambda(
            captures1Rev.reverse,
            recName1,
            NonEmptyList.fromListUnsafe(argsRev.reverse),
            body1
          ),
          st4
        )
      }

      def loopCheap(
          ex: CheapExpr[A],
          env: RenameEnv,
          st: RenameState
      ): (CheapExpr[A], RenameState) =
        ex match {
          case Local(name) =>
            (env.bindables.get(name).fold(ex)(Local(_)), st)
          case LocalAnon(id) =>
            (env.ids.anons.get(id).fold(ex)(LocalAnon(_)), st)
          case LocalAnonMut(id) =>
            (env.ids.muts.get(id).fold(ex)(LocalAnonMut(_)), st)
          case ge: GetEnumElement[?] =>
            val (arg1, st1) = loopCheap(ge.arg, env, st)
            (ge.copy(arg = arg1), st1)
          case gs: GetStructElement[?] =>
            val (arg1, st1) = loopCheap(gs.arg, env, st)
            (gs.copy(arg = arg1), st1)
          case Global(_, _, _) | ClosureSlot(_) | Literal(_) | LitInt64(_) =>
            (ex, st)
        }

      def loopBool(
          ex: BoolExpr[A],
          env: RenameEnv,
          st: RenameState
      ): (BoolExpr[A], RenameState) =
        ex match {
          case CompareLit(arg, rel, lit) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (CompareLit(arg1, rel, lit), st1)
          case CompareInt(left, rel, right) =>
            val (left1, st1) = loopCheap(left, env, st)
            val (right1, st2) = loopCheap(right, env, st1)
            (CompareInt(left1, rel, right1), st2)
          case CompareInt64(left, rel, right) =>
            val (left1, st1) = loopCheap(left, env, st)
            val (right1, st2) = loopCheap(right, env, st1)
            (CompareInt64(left1, rel, right1), st2)
          case CompareFloat64(left, rel, right) =>
            val (left1, st1) = loopCheap(left, env, st)
            val (right1, st2) = loopCheap(right, env, st1)
            (CompareFloat64(left1, rel, right1), st2)
          case EqualsNat(arg, nat) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (EqualsNat(arg1, nat), st1)
          case And(left, right) =>
            val (left1, st1) = loopBool(left, env, st)
            val (right1, st2) = loopBool(right, env, st1)
            (And(left1, right1), st2)
          case CheckVariant(arg, expect, size, famArities) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (CheckVariant(arg1, expect, size, famArities), st1)
          case CheckVariantSet(arg, expect, size, famArities) =>
            val (arg1, st1) = loopCheap(arg, env, st)
            (CheckVariantSet(arg1, expect, size, famArities), st1)
          case SetMut(target, value) =>
            val target1 =
              env.ids.muts.get(target.ident).fold(target)(LocalAnonMut(_))
            val (value1, st1) = loopExpr(value, env, st)
            (SetMut(target1, value1), st1)
          case LetBool(arg, value, in) =>
            val (value1, st1) = loopExpr(value, env, st)
            arg match {
              case Right(name) =>
                val (name1, st2) = st1.freshName("bsts_inline_bool")
                val env1 = env.copy(bindables = env.bindables.updated(name, name1))
                val (in1, st3) = loopBool(in, env1, st2)
                (LetBool(Right(name1), value1, in1), st3)
              case Left(anon) =>
                val (anon1, st2) = st1.freshAnon
                val env1 =
                  env.copy(ids = env.ids.copy(anons = env.ids.anons.updated(anon.ident, anon1.ident)))
                val (in1, st3) = loopBool(in, env1, st2)
                (LetBool(Left(anon1), value1, in1), st3)
            }
          case LetMutBool(name, in) =>
            val (name1, st1) = st.freshMut
            val env1 =
              env.copy(ids = env.ids.copy(muts = env.ids.muts.updated(name.ident, name1.ident)))
            val (in1, st2) = loopBool(in, env1, st1)
            (LetMutBool(name1, in1), st2)
          case TrueConst =>
            (TrueConst, st)
        }

      val usedNames = allNames(lam0) | argNames
      val nextId =
        List(
          maxLocalAnonId(lam0),
          maxLocalAnonMutId(lam0),
          argAnonIds.foldLeft(-1L)(_ max _),
          argMutIds.foldLeft(-1L)(_ max _)
        ).max + 1L
      loopLambda(
        lam0,
        emptyRenameEnv,
        RenameState(usedNames, nextId)
      )._1
    }

    def betaInline(lam0: Lambda[A]): Expr[A] = {
      val Lambda(captures, recName, lamArgs, body) = renameBinders(lam0)
      val paramDemand = parameterDemandSummary(
        Lambda(captures, recName, lamArgs, body)
      )
      val baseUsedNames =
        allNames(body) |
          allNamesMany(captures.iterator ++ args.iterator) |
          recName.toSet ++
          lamArgs.iterator
      val captureTmpNames =
        freshSyntheticNames(
          prefix = "bsts_inline_capture",
          count = captures.length,
          usedNames = baseUsedNames
        )
      val captureTmpLocals: List[CheapExpr[A]] =
        captureTmpNames.map(Local(_))

      val bodyWithCaptures =
        substituteClosureSlots(captureTmpLocals.toVector, body)

      // A single syntactic use can run many times. In get_key, for example,
      // substituting (key, v) into contains rebuilds the pair at every tree
      // comparison. The callee's binders have already been freshened, so
      // a reference to this parameter inside a loop is unambiguous.
      def usedInLoop(name: Bindable): Boolean =
        ExprTraversal.foldNodesWhile(body, false)(seen => !seen) {
          case (_, loop @ WhileExpr(_, _, _)) => Expr.referencesBindable(loop, name)
          case (seen, _)                      => seen
        }

      // The loop may run zero times or skip the branch that uses the
      // argument. Only move construction when the fields are already values.
      def available(field: Expr[A]): Boolean = field match {
        case Local(_) | LocalAnon(_) | ClosureSlot(_) | Literal(_) | LitInt64(_) =>
          true
        case _ => false
      }

      def needsMemo(name: Bindable, arg: Expr[A], demand: ParamDemand): Boolean =
        !demand.unused && (arg match {
          case _: CheapExpr[A] => false
          case App(MakeStruct(_), fields) if fields.forall(available) && usedInLoop(name) =>
            true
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
              (demand.cheapPositionUses > 0)
        })

      val argMemos = lamArgs.toList
        .zip(args.toList)
        .zip(paramDemand)
        .collect {
          case ((argName, argExpr), demand) if needsMemo(argName, argExpr, demand) =>
            (argName, argExpr)
        }
      val argMemoNames =
        freshSyntheticNames(
          prefix = "bsts_inline_arg",
          count = argMemos.length,
          usedNames = baseUsedNames ++ captureTmpNames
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

      val withArgMemos =
        Let.bindNamed(argMemoNames.zip(argMemos.map(_._2)), bodyWithRec)

      Let.bindNamed(captureTmpNames.zip(captures), withArgMemos)
    }

    def loop(ex: Expr[A], aliases: Map[Bindable, Lambda[A]]): Expr[A] =
      resolveAlias(ex, aliases, Set.empty) match {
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
            val aliases1 =
              arg match {
                case Right(name) =>
                  resolveAlias(expr, aliases, Set.empty) match {
                    case lam: Lambda[A] => aliases.updated(name, lam)
                    case _              => aliases - name
                  }
                case Left(_) =>
                  aliases
              }
            Let(arg, expr, loop(in, aliases1))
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
