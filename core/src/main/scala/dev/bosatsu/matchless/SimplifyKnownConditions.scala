package dev.bosatsu.matchless

import ApplyArgs.{inlineApplyArgs, recoverTopLevelLambda}
import Expr.{canonicalLambda, hasSideEffect, isIdentity}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{Lit, StackSafe}

import cats.implicits._

object SimplifyKnownConditions {
  // A saturated constructor fixes the tag even when its arguments are
  // computations. Only a full value can be substituted or projected.
  private enum Known[+A] {
    // A value with no free local: it means the same in every scope.
    //
    // shared matters only for a closed lambda. It is false while the binder
    // of the lambda, and every alias of it, has at most one reference. Then
    // reducing a call of the lambda, or moving it into a closure that
    // captures it, leaves no copy behind. A shared lambda is copied only
    // if ClosedValue.mayCopy allows.
    case Value(expr: Expr[A], shared: Boolean)
    case TagOnly(cons: MakeEnum)
    // A lambda with captures and no recursive name, bound to a local.
    // Unlike a Value it has free references, its captures, so it is only
    // usable where each of them still denotes what it did at the let.
    // KnownEnv.bind keeps that true of every entry: it drops the entry
    // when a binder shadows one of the captures. A slot is never shadowed.
    //
    // It is kept apart from Value so that it never becomes part of another
    // known value (a field of a known constructor, an operand of a fold),
    // which could then be read in a scope where the captures mean
    // something else. Only two places use it: a direct call of the local,
    // and a closure that captures the local (see CalledLambda).
    //
    // shared is as for Value.
    case OpenLambda(lam: Lambda[A], shared: Boolean)
  }

  // Evaluate selector-like tests against locally known pure values so inlining
  // can collapse branches such as `let x = False in if x then ... else ...`.
  def simplifyKnownConditions[A](
      expr: Expr[A],
      phase: CleanupPhase
  ): Expr[A] =
    simplifyKnownConditions(expr, phase, None)

  private[matchless] def simplifyKnownConditions[A](
      expr: Expr[A],
      phase: CleanupPhase,
      topLevel: Option[Global[A]]
  ): Expr[A] = {
    // pinned holds every local that an OpenLambda entry captures, and may
    // hold more: nothing is taken out when an entry goes. It only makes
    // the common let cheap, which binds a local that no entry captures.
    case class KnownEnv(
        bindables: Map[Bindable, Known[A]],
        anons: Map[Long, Known[A]],
        self: Option[(Bindable, Global[A])],
        pinned: Set[Capture]
    ) {
      // What is known of a reference to a local. A slot belongs to a
      // closure instance, so nothing is known of it here.
      def get(ref: Capture): Option[Known[A]] =
        ref match {
          case Local(name)    => bindables.get(name)
          case LocalAnon(id)  => anons.get(id)
          case ClosureSlot(_) => None
        }

      // The binders stay as they are. Only the lambdas that `refs` hold
      // become shared.
      def share(refs: List[Capture]): KnownEnv =
        refs.foldLeft(this) { (env, ref) =>
          val shared = env.get(ref) match {
            case Some(Known.Value(lam: Lambda[A], false)) =>
              Some(Known.Value(lam, true))
            case Some(Known.OpenLambda(lam, false)) =>
              Some(Known.OpenLambda(lam, true))
            case _ => None
          }
          (ref, shared) match {
            case (Local(name), Some(known)) =>
              env.copy(bindables = env.bindables.updated(name, known))
            case (LocalAnon(id), Some(known)) =>
              env.copy(anons = env.anons.updated(id, known))
            case _ => env
          }
        }

      // Even an unknown initializer shadows a previous binding.
      //
      // Every immutable binder of a scope comes through here: Let and
      // LetBool, named or anonymous. (A lambda parameter starts a new
      // environment, and a mutable cell is never a capture.) So this is
      // where an OpenLambda stops being usable: from here on `arg` denotes
      // a new value, and a lambda that captured the old one would read the
      // new one if its code moved into this scope. The environment is a
      // value, so the entry is only gone inside the scope of this binder.
      def bind(
          arg: Either[LocalAnon, Bindable],
          known: Option[Known[A]]
      ): KnownEnv = {
        val ref: Capture = arg.fold(anon => anon, Local(_))
        def captures(known: Known[A]): Boolean =
          known match {
            case Known.OpenLambda(lam, _) => lam.captures.contains(ref)
            case _                        => false
          }
        val kept =
          if (pinned(ref))
            copy(
              bindables = bindables.filterNot { case (_, k) => captures(k) },
              anons = anons.filterNot { case (_, k) => captures(k) }
            )
          else this
        // The initializer was evaluated outside this binder. A lambda that
        // captured the previous value of `arg` is not usable inside it.
        val known1 = known.filterNot(captures)
        val pinned1 = known1 match {
          case Some(Known.OpenLambda(lam, _)) =>
            lam.captures.foldLeft(kept.pinned) {
              case (acc, ClosureSlot(_)) => acc
              case (acc, local)          => acc + local
            }
          case _ => kept.pinned
        }
        arg match {
          case Right(name) =>
            kept.copy(
              bindables = kept.bindables.updatedWith(name)(_ => known1),
              self = self.filterNot(_._1 == name),
              pinned = pinned1
            )
          case Left(LocalAnon(id)) =>
            kept.copy(
              anons = kept.anons.updatedWith(id)(_ => known1),
              pinned = pinned1
            )
        }
      }
    }

    val emptyEnv = KnownEnv(Map.empty, Map.empty, None, Set.empty)

    // Resolve a binding once in the environment of its initializer. An entry
    // cannot refer back to itself. Rewalking the value on every lookup would
    // expand both children of Node(previous, previous) at every level.
    def knownValue(ex: Expr[A], env: KnownEnv): Option[Expr[A]] =
      ex match {
        case Local(name) =>
          env.bindables.get(name).collect { case Known.Value(v, _) => v }
        case LocalAnon(id) =>
          env.anons.get(id).collect { case Known.Value(v, _) => v }
        // Static operands were substituted when we visited the lambda.
        // Remaining slots belong to a specific closure instance.
        case lam: Lambda[A]
            if lam.recursiveName.isEmpty && lam.captures.isEmpty =>
          Some(lam)
        case global @ Global(_, _, _) =>
          Some(global)
        case lit @ (Literal(_) | CursorZero) =>
          Some(lit)
        // With no fields this is a constant. With fields it is the
        // function that builds a value, which is as closed as a lambda
        // with no captures.
        case cons: ConsExpr =>
          Some(cons)
        case App(cons: ConsExpr, args) if args.length == cons.arity =>
          args.traverse(knownValue(_, env)).map(App(cons, _))
        case PrevNat(of) =>
          knownValue(of, env).collect {
            case App(SuccNat, NonEmptyList(prev, Nil)) => prev
          }
        case GetEnumElement(arg, variant, index, size, _) =>
          knownValue(arg, env).flatMap {
            case App(MakeEnum(v, arity, _), args)
                if (v == variant) && (arity == size) =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case GetStructElement(arg, index, size) =>
          knownValue(arg, env).flatMap {
            case App(MakeStruct(arity), args) if arity == size =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case _ =>
          None
      }

    // A reference to the enclosing function can escape through an alias
    // before its local name is shadowed. Record the value at the binding.
    def knownBinding(value: Expr[A], env: KnownEnv): Option[Known[A]] =
      (value, env.self) match {
        case (Local(name), Some((rec, global))) if name == rec =>
          Some(Known.Value(global, false))
        case (Local(name), _)   => env.bindables.get(name)
        case (LocalAnon(id), _) => env.anons.get(id)
        case _                  =>
          // A value that is not a reference has no binder yet. The Let that
          // binds it counts the references.
          knownValue(value, env).map(Known.Value(_, false)).orElse {
            value match {
              case App(cons: MakeEnum, args) if args.length == cons.arity =>
                Some(Known.TagOnly(cons))
              // knownValue took the lambdas with no captures. The captures
              // of this one are references of the scope we are in, so they
              // denote here what they denote at the let that binds it.
              case lam: Lambda[A] if lam.recursiveName.isEmpty =>
                Some(Known.OpenLambda(lam, false))
              case _ => None
            }
          }
      }

    // A lambda that is not behind a reference has no other reference.
    def isSharedLambda(ex: Expr[A], env: KnownEnv): Boolean =
      ex match {
        case ref: Capture =>
          env.get(ref) match {
            case Some(Known.Value(_: Lambda[A], shared)) => shared
            case Some(Known.OpenLambda(_, shared))       => shared
            case _                                       => false
          }
        case _ => false
      }

    def isUnsharedLambda(ref: Capture, env: KnownEnv): Boolean =
      env.get(ref) match {
        case Some(Known.Value(_: Lambda[A], shared)) => !shared
        case Some(Known.OpenLambda(_, shared))       => !shared
        case _                                       => false
      }

    // The lambda that a call of `fn` runs, where knownValue has none: `fn`
    // is a local bound to a lambda with captures. The entry is in the
    // environment, so the captures denote here what they did at the let
    // (see Known.OpenLambda), and inlineApplyArgs may write them where the
    // body of the lambda reads its slots.
    def knownOpenLambda(fn: Expr[A], env: KnownEnv): Option[Lambda[A]] =
      fn match {
        case ref: Capture =>
          env.get(ref).collect { case Known.OpenLambda(lam, _) => lam }
        case _ => None
      }

    // What a let records for its binder while `in` is simplified. A closed
    // lambda that `in` refers to more than once is marked as shared. The
    // count is taken before `in` is simplified, and a nested lambda body
    // never mentions an outer local, so it is one walk outside those bodies
    // that stops at the second reference.
    def letBinding(
        arg: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: ExprOrBool[A],
        env: KnownEnv
    ): Option[Known[A]] =
      knownBinding(value, env).map {
        case Known.Value(lam: Lambda[A], false)
            if ExprTraversal.countReads(
              in,
              arg.fold[Capture](a => a, Local(_)),
              1
            ) > 1 =>
          Known.Value(lam, true)
        case Known.OpenLambda(lam, false)
            if ExprTraversal.countReads(
              in,
              arg.fold[Capture](a => a, Local(_)),
              1
            ) > 1 =>
          Known.OpenLambda(lam, true)
        case known => known
      }

    // Keep shared constructor applications in the analysis. Substituting a
    // whole subtree for a projection would expand it again in the output.
    def knownAtom(ex: Expr[A], env: KnownEnv): Option[Expr[A]] =
      knownValue(ex, env).filter(ExprAnalysis.isTriviallyCheap(_))

    def knownEnumTag(
        ex: Expr[A],
        env: KnownEnv,
        famArities: List[Int]
    ): Option[Int] = {
      // Check the known constructor against its own entry in the family.
      // The tested variant can have a different arity, as in None vs Some(_).
      def tag(cons: MakeEnum): Option[Int] =
        Option.when(
          cons.famArities == famArities &&
            famArities.lift(cons.variant).contains(cons.arity)
        )(cons.variant)

      knownBinding(ex, env).flatMap {
        case Known.TagOnly(cons)                      => tag(cons)
        case Known.Value(cons @ MakeEnum(_, 0, _), _) => tag(cons)
        case Known.Value(App(cons: MakeEnum, args), _)
            if args.length == cons.arity =>
          tag(cons)
        case _ => None
      }
    }

    def knownNatTag(ex: Expr[A], env: KnownEnv): Option[DataRepr.Nat] =
      knownValue(ex, env).flatMap {
        case ZeroNat                            => Some(DataRepr.ZeroNat)
        case App(SuccNat, NonEmptyList(_, Nil)) => Some(DataRepr.SuccNat)
        case _                                  => None
      }

    def boolValue(ex: BoolExpr[A], env: KnownEnv): Option[Boolean] =
      ex match {
        case Compare(domain, left, rel, right) =>
          (knownValue(left, env), knownValue(right, env)) match {
            case (Some(Literal(a)), Some(Literal(b)))
                if domain == BuiltinCompareDomain.ofLiteral(a) &&
                  domain == BuiltinCompareDomain.ofLiteral(b) =>
              rel.compareLiterals(a, b)
            case _ => None
          }
        case EqualsNat(expr, nat) =>
          knownNatTag(expr, env).map(_ == nat)
        case And(left, right) =>
          (boolValue(left, env), boolValue(right, env)) match {
            case (Some(false), _) | (_, Some(false)) =>
              Some(false)
            case (Some(true), other) =>
              other
            case (other, Some(true)) =>
              other
            case _ =>
              None
          }
        case CheckVariantSet(expr, expect, _, famArities) =>
          knownEnumTag(expr, env, famArities).map(v => expect.exists(_ == v))
        case LetBool(arg, value, in) =>
          boolValue(in, env.bind(arg, knownBinding(value, env)))
        case TrueConst =>
          Some(true)
        case _: StringTest[A]                => None
        case SetMut(_, _) | LetMutBool(_, _) =>
          None
      }

    // A projection in a cheap position can only be replaced by a known value
    // that is itself cheap. A known constructor application is a value, but
    // it allocates, so the projection stays.
    def recurExprCheap(ex: CheapExpr[A], env: KnownEnv): CheapExpr[A] =
      ex match {
        case GetEnumElement(arg, variant, index, size, famArities) =>
          foldKnownCheap(
            GetEnumElement(
              recurExprCheap(arg, env),
              variant,
              index,
              size,
              famArities
            ),
            env
          )
        case GetStructElement(arg, index, size) =>
          foldKnownCheap(
            GetStructElement(recurExprCheap(arg, env), index, size),
            env
          )
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | CursorZero =>
          ex
      }

    def foldKnownCheap(rewritten: CheapExpr[A], env: KnownEnv): CheapExpr[A] =
      knownValue(rewritten, env) match {
        case Some(cheap: CheapExpr[A]) => cheap
        case _                         => rewritten
      }

    // In both let forms, a dead slot can leave its initializer unused.
    // Bosatsu calls are pure and total, but evaluating their operands
    // can still write Matchless cells, just as for unused arguments.
    def recurBool(ex: BoolExpr[A], env: KnownEnv): BoolExpr[A] =
      ex match {
        case Compare(domain, left, rel, right) =>
          Compare(
            domain,
            recurExprCheap(left, env),
            rel,
            recurExprCheap(right, env)
          )
        case EqualsNat(expr, nat) =>
          EqualsNat(recurExprCheap(expr, env), nat)
        case And(left, right) =>
          (recurBool(left, env), recurBool(right, env)) match {
            case (TrueConst, right1) => right1
            case (left1, TrueConst)  => left1
            case (left1, right1)     => And(left1, right1)
          }
        case CheckVariantSet(expr, expect, size, famArities) =>
          CheckVariantSet(
            recurExprCheap(expr, env),
            expect,
            size,
            famArities
          )
        case v: StringTest[A]      => v.mapInputs(recurExprCheap(_, env))
        case SetMut(target, value) =>
          SetMut(target, recurExpr(value, env))
        case LetBool(arg, value, in) =>
          val value1 = recurExpr(value, env)
          val known = letBinding(arg, value1, in, env)
          val in1 = recurBool(in, env.bind(arg, known))
          if (!BoolExpr.usesBinding(in1, arg) && !hasSideEffect(value1))
            in1
          else LetBool(arg, value1, in1)
        case LetMutBool(name, in) =>
          recurBool(in, env) match {
            // A literal guard can fix the trailing capture. When the
            // private capture is only assigned, keep just the search.
            case And(test: StringTest[A], SetMut(`name`, Literal(_)))
                if !test.outputs
                  .contains(name) && !test.inputs.exists(Expr.readsMutable) =>
              test
            case span => LetMutBool(name, span)
          }
        case TrueConst =>
          TrueConst
      }

    // Only forward immutable references across a call with no intervening
    // binders. In particular, opening an existential can leave a fresh name
    // for an argument in `let opened = x in k(opened)`.
    def simplifyLet(
        arg: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: Expr[A]
    ): Expr[A] =
      (value, in) match {
        case (
              Local(_) | LocalAnon(_),
              App(fn @ (Global(_, _, _) | ClosureSlot(_)), args)
            ) if args.forall {
              case Local(_) | LocalAnon(_) => true
              case _                       => false
            } =>
          App(
            fn,
            args.map { actual =>
              (arg, actual) match {
                case (Right(x), Local(y)) if x == y    => value
                case (Left(x), y: LocalAnon) if x == y => value
                case _                                 => actual
              }
            }
          )
        case _ =>
          arg match {
            case Left(x)  => Let(x, value, in)
            case Right(x) => Let(x, value, in)
          }
      }

    def forwardsArgs(
        params: NonEmptyList[Bindable],
        actuals: NonEmptyList[Expr[A]]
    ): Boolean =
      params.toList.corresponds(actuals.toList) {
        case (x, Local(y)) => x == y
        case _             => false
      }

    // The creation scope still applies to the captures, even if the
    // recursive name or an argument shadows one of them in the body.
    //
    // A capture that is known to be a literal, a global or a closed value
    // leaves the closure. A closed value moves into the body as a let. The
    // body then calls it directly, and the App case of recurExpr reduces
    // such a call, exactly as it does for a lambda that the body bound
    // itself. A lambda that would be copied moves only if
    // ClosedValue.movesCheaply accepts that. Otherwise it stays in its
    // slot, as it did before closed values could move.
    //
    // A capture that is known to be a lambda with captures leaves too, if
    // the body only calls it (see CalledLambda for why that is the same
    // program and what it costs). The closure then stores the captures of
    // the lambda. They are evaluated here, where the closure is created,
    // and the entry in env says that they denote here what they did where
    // the lambda was created. In the body the lambda is a let whose value
    // captures slots of this closure, and the App case of recurExpr
    // reduces each call of it: CalledLambda.from accepted the lambda under
    // the condition that case tests, so none stays a call. That matters,
    // because a call that stayed would create the lambda on every call of
    // this closure.
    //
    // GlobalInlining.isStaticCaptureArgument and
    // GlobalInlining.isCalledLambdaArgument ask the same questions of an
    // argument before a call is inlined.
    def inlineStaticCaptures(fn: Lambda[A], env: KnownEnv): Lambda[A] = {
      // A closure that only forwards its arguments to its one slot is that
      // capture, and simplifyLambda returns the reference. Moving a closed
      // lambda into the body first would leave a renamed copy of its code
      // in place of the reference.
      val forwardsToSlot = fn match {
        case Lambda(_ :: Nil, None, args, App(ClosureSlot(0), actuals)) =>
          forwardsArgs(args, actuals)
        case _ => false
      }

      def resolve(c: Capture, slot: Int): Option[SlotValue[A]] =
        knownBinding(c, env).flatMap {
          case Known.Value(v: StaticAtom[A], _)          => Some(v)
          case Known.Value(v, shared) if !forwardsToSlot =>
            ClosedValue
              .fromExpr(v)
              .filter(
                _.movesCheaply(
                  ExprTraversal.countReads(fn.body, ClosureSlot(slot), 1),
                  shared
                )
              )
          case Known.OpenLambda(lam, shared) if !forwardsToSlot =>
            CalledLambda.from(
              lam,
              ExprTraversal.directCalls(fn.body, ClosureSlot(slot)),
              shared
            )
          case _ => None
        }

      val resolved = fn.captures.zipWithIndex.map { case (c, i) =>
        resolve(c, i)
      }
      if (resolved.forall(_.isEmpty)) fn
      else
        ClosureSlots.fromSlotValues(
          fn.captures.zip(resolved).map { case (c, r) => r.getOrElse(c) },
          fn.recursiveName,
          fn.args,
          fn.body
        )
    }

    // A closed global or the sole remaining capture already denotes the function.
    def simplifyLambda(fn: Lambda[A]): Expr[A] =
      fn match {
        case Lambda(captures, None, args, App(target, actuals))
            if forwardsArgs(args, actuals) =>
          (captures, target) match {
            case (Nil, g @ Global(_, _, _))     => g
            case (value :: Nil, ClosureSlot(0)) => value
            case _                              => fn
          }
        case _ => canonicalLambda(fn)
      }

    // Only known literals can replace the operands. In particular, never
    // evaluate an arbitrary call, discard an effect or read a mutable slot.
    def foldCall(
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        env: KnownEnv
    ): Option[Expr[A]] = {
      def resolve(arg: Expr[A]): Expr[A] =
        knownValue(arg, env).getOrElse(arg)

      fn match {
        case Global(_, pack, name) =>
          args.tail match {
            case Nil =>
              FoldConstants.unary(pack, name, resolve(args.head), phase)
            case right :: Nil if phase == CleanupPhase.AfterGlobalInlining =>
              FoldConstants.binary(
                pack,
                name,
                resolve(args.head),
                resolve(right)
              )
            case _ => None
          }
        case _ => None
      }
    }

    def recurExpr(ex: Expr[A], env: KnownEnv): Expr[A] =
      ex match {
        case fn: Lambda[A] =>
          val rewritten = inlineStaticCaptures(fn, env)
          // The body sees the substituted atoms and its own slots. Start
          // with a fresh environment so outer bindings cannot leak in.
          val body = recurExpr(rewritten.body, emptyEnv)
          // Folding a branch can remove the last use of a dynamic slot.
          simplifyLambda(
            ClosureSlots.compactDynamicSlots(rewritten.copy(body = body))
          )
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(recurBool(cond, env), recurExpr(effectExpr, env), result)
        case App(fn, args) =>
          val fn1 = recurExpr(fn, env)
          val args1 = args.map(recurExpr(_, env))
          val resolvedFn =
            knownValue(fn1, env) match {
              // Every backend reads App(cons, args) as a construction with
              // one argument for each field. A call of a local that holds
              // the constructor makes no such promise, so only a call with
              // the right number of arguments becomes a construction.
              case Some(cons: ConsExpr) if cons.arity != args1.length => fn1
              // Reducing this call would copy the lambda, because another
              // reference keeps the original. Above the limit the call
              // stays a call of the local.
              case Some(lam: Lambda[A])
                  if isSharedLambda(fn1, env) && !ClosedValue.mayCopy(lam) =>
                fn1
              case Some(known) => known
              case None        =>
                // A lambda with captures is reduced under the same rule:
                // the one reference moves the code here, and another
                // reference means a copy, which needs mayCopy. Closure
                // creation has no effect and runs no code, so a lambda
                // whose calls are all reduced is simply never created.
                //
                // A call with the wrong number of arguments is not reduced
                // below, and would only get a copy of the lambda in place
                // of the reference. It stays a call of the local.
                knownOpenLambda(fn1, env) match {
                  case Some(lam)
                      if (lam.arity == args1.length) &&
                        (!isSharedLambda(fn1, env) || ClosedValue.mayCopy(
                          lam
                        )) =>
                    lam
                  case _ => fn1
                }
            }

          // Recovery puts callee selection inside the new lambda body.
          // Argument lets would then run first, before that selection.
          val callee = resolvedFn match {
            case Let(_, _, _) | LetMut(_, _) | If(_, _, _) | Always(_, _) |
                SwitchVariant(_, _, _, _) if args1.forall(Expr.isStable(_)) =>
              recoverTopLevelLambda(resolvedFn)
            case _ => resolvedFn
          }
          callee match {
            case lam: Lambda[A] if args1.tail.isEmpty && isIdentity(lam) =>
              args1.head
            case lam: Lambda[A] if lam.arity == args1.length =>
              val inlined = inlineApplyArgs(lam, args1)
              // Whether a lambda that had one reference has more now, so
              // that reducing its calls in `inlined` would copy it.
              // `outside` is the number of references that are not in
              // `inlined`.
              def nowShared(ref: Capture, outside: Int): Boolean =
                isUnsharedLambda(ref, env) &&
                  ((outside + ExprTraversal.countReads(inlined, ref, 1)) > 1)
              // inlineApplyArgs puts an argument that is a reference at
              // every use of its parameter. A lambda with one reference
              // before can have two now, and reducing both would copy it.
              val duplicatedArgs = args1.toList.collect {
                case ref: Capture if nowShared(ref, 0) => ref
              }
              // It also puts each capture of the lambda at every read of
              // the slot. The capture list was the one reference of such a
              // lambda. If the lambda we reduce here is itself a copy,
              // because another reference keeps the original, that capture
              // list is still there.
              val lamStays = isSharedLambda(fn1, env)
              val duplicatedCaptures =
                lam.captures.filter(nowShared(_, if (lamStays) 1 else 0))
              recurExpr(
                inlined,
                env.share(duplicatedArgs ::: duplicatedCaptures)
              )
            case _ =>
              foldCall(resolvedFn, args1, env)
                .getOrElse(App(resolvedFn, args1))
          }
        case Let(arg, value, in) =>
          val value1 = recurExpr(value, env)
          val known = letBinding(arg, value1, in, env)
          val in1 = recurExpr(in, env.bind(arg, known))
          if (!Expr.usesBinding(in1, arg) && !hasSideEffect(value1)) in1
          else simplifyLet(arg, value1, in1)
        case LetMut(name, in) =>
          LetMut(name, recurExpr(in, env))
        case If(cond, thenExpr, elseExpr) =>
          val cond1 = recurBool(cond, env)
          if (!hasSideEffect(cond1))
            boolValue(cond1, env) match {
              case Some(true) =>
                recurExpr(thenExpr, env)
              case Some(false) =>
                recurExpr(elseExpr, env)
              case None =>
                If(
                  cond1,
                  recurExpr(thenExpr, env),
                  recurExpr(elseExpr, env)
                )
            }
          else
            If(
              cond1,
              recurExpr(thenExpr, env),
              recurExpr(elseExpr, env)
            )
        case SwitchVariant(on, famArities, cases, default) =>
          val on1 = recurExprCheap(on, env)
          knownEnumTag(on1, env, famArities) match {
            case Some(variant) =>
              val branch =
                cases
                  .collectFirst { case (`variant`, value) => value }
                  .orElse(default)
              branch match {
                case Some(expr1) => recurExpr(expr1, env)
                case None        =>
                  SwitchVariant(
                    on1,
                    famArities,
                    cases.map { case (caseVariant, branchExpr) =>
                      (caseVariant, recurExpr(branchExpr, env))
                    },
                    default.map(recurExpr(_, env))
                  )
              }
            case _ =>
              SwitchVariant(
                on1,
                famArities,
                cases.map { case (variant, branch) =>
                  (variant, recurExpr(branch, env))
                },
                default.map(recurExpr(_, env))
              )
          }
        case Always(cond, thenExpr) =>
          val cond1 = recurBool(cond, env)
          if (!hasSideEffect(cond1) && boolValue(cond1, env).contains(true))
            recurExpr(thenExpr, env)
          else
            Always(cond1, recurExpr(thenExpr, env))
        case v: StringSlice[A] => v.mapInputs(recurExprCheap(_, env))
        case PrevNat(of)       =>
          PrevNat(recurExpr(of, env))
        case GetEnumElement(arg, variant, index, size, famArities) =>
          val rewritten = GetEnumElement(
            recurExprCheap(arg, env),
            variant,
            index,
            size,
            famArities
          )
          knownAtom(rewritten, env).getOrElse(rewritten)
        case GetStructElement(arg, index, size) =>
          val rewritten =
            GetStructElement(recurExprCheap(arg, env), index, size)
          knownAtom(rewritten, env).getOrElse(rewritten)
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | CursorZero | MakeEnum(_, _, _) |
            MakeStruct(_) | SuccNat | ZeroNat =>
          ex
      }

    // This pass is a pure optimization. If recursion gets too deep, keep
    // semantics by returning the original expression.
    StackSafe.onStackOverflow {
      // Preserve direct recursion as a local call. Only captures of this
      // exact top-level binder can use the global function instead.
      (expr, topLevel) match {
        case (fn @ Lambda(Nil, Some(name), args, body), Some(global))
            if !args.exists(_ == name) =>
          fn.copy(body =
            recurExpr(body, emptyEnv.copy(self = Some((name, global))))
          )
        case _ => recurExpr(expr, emptyEnv)
      }
    }(expr)
  }
}
