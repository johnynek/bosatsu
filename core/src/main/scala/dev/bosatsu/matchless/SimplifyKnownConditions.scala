package dev.bosatsu.matchless

import ApplyArgs.{inlineApplyArgs, recoverTopLevelLambda}
import Expr.{canonicalLambda, hasSideEffect, isIdentity}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.Int64Intrinsics.LiteralConversion
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{Int64Intrinsics, Lit, StackSafe}

import cats.implicits._

object SimplifyKnownConditions {
  // Evaluate selector-like tests against locally known pure values so inlining
  // can collapse branches such as `let x = False in if x then ... else ...`.
  def simplifyKnownConditions[A](expr: Expr[A]): Expr[A] = {
    case class KnownEnv(
        bindables: Map[Bindable, Expr[A]],
        anons: Map[Long, Expr[A]]
    )

    val emptyEnv = KnownEnv(Map.empty, Map.empty)

    def shadowBinding(
        env: KnownEnv,
        arg: Either[LocalAnon, Bindable]
    ): KnownEnv =
      arg match {
        case Right(name) =>
          env.copy(bindables = env.bindables - name)
        case Left(LocalAnon(id)) =>
          env.copy(anons = env.anons - id)
      }

    def knownValue(
        ex: Expr[A],
        env: KnownEnv,
        seenBindables: Set[Bindable],
        seenAnons: Set[Long]
    ): Option[Expr[A]] =
      ex match {
        case Local(name) if !seenBindables(name) =>
          env.bindables
            .get(name)
            .flatMap(knownValue(_, env, seenBindables + name, seenAnons))
        case LocalAnon(id) if !seenAnons(id) =>
          env.anons
            .get(id)
            .flatMap(knownValue(_, env, seenBindables, seenAnons + id))
        case lam: Lambda[A] if lam.recursiveName.isEmpty =>
          Some(lam)
        case global @ Global(_, _, _) =>
          Some(global)
        case lit @ (Literal(_) | LitInt64(_)) =>
          Some(lit)
        case enumExpr @ MakeEnum(_, 0, _) =>
          Some(enumExpr)
        case structExpr @ MakeStruct(0) =>
          Some(structExpr)
        case ZeroNat =>
          Some(ZeroNat)
        case App(cons @ MakeEnum(_, arity, _), args) if args.length == arity =>
          args.toList
            .traverse(knownValue(_, env, seenBindables, seenAnons))
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(cons @ MakeStruct(arity), args) if args.length == arity =>
          args.toList
            .traverse(knownValue(_, env, seenBindables, seenAnons))
            .map(args1 => App(cons, NonEmptyList.fromListUnsafe(args1)))
        case App(SuccNat, NonEmptyList(arg, Nil)) =>
          knownValue(arg, env, seenBindables, seenAnons)
            .map(arg1 => App(SuccNat, NonEmptyList.one(arg1)))
        case PrevNat(of) =>
          knownValue(of, env, seenBindables, seenAnons).collect {
            case App(SuccNat, NonEmptyList(prev, Nil)) => prev
          }
        case GetEnumElement(arg, variant, index, size, _) =>
          knownValue(arg, env, seenBindables, seenAnons).flatMap {
            case App(MakeEnum(v, arity, _), args)
                if (v == variant) && (arity == size) =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case GetStructElement(arg, index, size) =>
          knownValue(arg, env, seenBindables, seenAnons).flatMap {
            case App(MakeStruct(arity), args) if arity == size =>
              args.toList.lift(index)
            case _ =>
              None
          }
        case _ =>
          None
      }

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

      knownValue(ex, env, Set.empty, Set.empty).flatMap {
        case cons @ MakeEnum(_, 0, _) => tag(cons)
        case App(cons: MakeEnum, args) if args.length == cons.arity => tag(cons)
        case _ => None
      }
    }

    def knownNatTag(ex: Expr[A], env: KnownEnv): Option[DataRepr.Nat] =
      knownValue(ex, env, Set.empty, Set.empty).flatMap {
        case ZeroNat                            => Some(DataRepr.ZeroNat)
        case App(SuccNat, NonEmptyList(_, Nil)) => Some(DataRepr.SuccNat)
        case _                                  => None
      }

    def compareLitBoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Lit
    ): Option[Boolean] =
      left match {
        case Literal(found) =>
          rel.compareLiterals(found, right)
        case _ =>
          None
      }

    def compareIntBoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Expr[A]
    ): Option[Boolean] =
      (left, right) match {
        case (Literal(Lit.Integer(lhs)), Literal(Lit.Integer(rhs))) =>
          Some(rel.holds(lhs.compareTo(rhs)))
        case _ =>
          None
      }

    def compareInt64BoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Expr[A]
    ): Option[Boolean] =
      (left, right) match {
        case (LitInt64(lhs), LitInt64(rhs)) =>
          Some(rel.holds(java.lang.Long.compare(lhs, rhs)))
        case _ =>
          None
      }

    def compareFloat64BoolValue(
        left: Expr[A],
        rel: CompareRel,
        right: Expr[A]
    ): Option[Boolean] =
      (left, right) match {
        case (Literal(lhs: Lit.Float64), Literal(rhs: Lit.Float64)) =>
          Some(rel.compareFloat64(lhs.toDouble, rhs.toDouble))
        case _ =>
          None
      }

    def boolValue(ex: BoolExpr[A], env: KnownEnv): Option[Boolean] =
      ex match {
        case CompareLit(expr, rel, lit) =>
          knownValue(expr, env, Set.empty, Set.empty).flatMap(compareLitBoolValue(_, rel, lit))
        case CompareInt(left, rel, right) =>
          (
            knownValue(left, env, Set.empty, Set.empty),
            knownValue(right, env, Set.empty, Set.empty)
          ).flatMapN(compareIntBoolValue(_, rel, _))
        case CompareInt64(left, rel, right) =>
          (
            knownValue(left, env, Set.empty, Set.empty),
            knownValue(right, env, Set.empty, Set.empty)
          ).flatMapN(compareInt64BoolValue(_, rel, _))
        case CompareFloat64(left, rel, right) =>
          (
            knownValue(left, env, Set.empty, Set.empty),
            knownValue(right, env, Set.empty, Set.empty)
          ).flatMapN(compareFloat64BoolValue(_, rel, _))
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
        case CheckVariant(expr, expect, _, famArities) =>
          knownEnumTag(expr, env, famArities).map(_ == expect)
        case CheckVariantSet(expr, expect, _, famArities) =>
          knownEnumTag(expr, env, famArities).map(v => expect.exists(_ == v))
        case LetBool(arg, value, in) =>
          boolValue(in, extendEnv(env, arg, value))
        case TrueConst =>
          Some(true)
        case SetMut(_, _) | LetMutBool(_, _) =>
          None
      }

    def extendEnv(
        env: KnownEnv,
        arg: Either[LocalAnon, Bindable],
        value: Expr[A]
    ): KnownEnv = {
      val base = shadowBinding(env, arg)
      knownValue(value, env, Set.empty, Set.empty) match {
        case Some(value1) =>
          arg match {
            case Right(name) =>
              base.copy(bindables = base.bindables.updated(name, value1))
            case Left(LocalAnon(id)) =>
              base.copy(anons = base.anons.updated(id, value1))
          }
        case None =>
          base
      }
    }

    def canDiscardBinding(value: Expr[A], env: KnownEnv): Boolean =
      knownValue(value, env, Set.empty, Set.empty).isDefined || (value match {
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | Global(_, _, _) |
            Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) | SuccNat |
            ZeroNat | Lambda(_, _, _, _) =>
          true
        case _ =>
          false
      })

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
            Global(_, _, _) | Literal(_) | LitInt64(_) =>
          ex
      }

    def foldKnownCheap(rewritten: CheapExpr[A], env: KnownEnv): CheapExpr[A] =
      knownValue(rewritten, env, Set.empty, Set.empty) match {
        case Some(cheap: CheapExpr[A]) => recurExprCheap(cheap, env)
        case _                         => rewritten
      }

    def recurBool(ex: BoolExpr[A], env: KnownEnv): BoolExpr[A] =
      ex match {
        case CompareLit(expr, rel, lit) =>
          CompareLit(recurExprCheap(expr, env), rel, lit)
        case CompareInt(left, rel, right) =>
          CompareInt(recurExprCheap(left, env), rel, recurExprCheap(right, env))
        case CompareInt64(left, rel, right) =>
          CompareInt64(recurExprCheap(left, env), rel, recurExprCheap(right, env))
        case CompareFloat64(left, rel, right) =>
          CompareFloat64(recurExprCheap(left, env), rel, recurExprCheap(right, env))
        case EqualsNat(expr, nat) =>
          EqualsNat(recurExprCheap(expr, env), nat)
        case And(left, right) =>
          (recurBool(left, env), recurBool(right, env)) match {
            case (TrueConst, right1) => right1
            case (left1, TrueConst)  => left1
            case (left1, right1)     => And(left1, right1)
          }
        case CheckVariant(expr, expect, size, famArities) =>
          CheckVariant(recurExprCheap(expr, env), expect, size, famArities)
        case CheckVariantSet(expr, expect, size, famArities) =>
          CheckVariantSet(
            recurExprCheap(expr, env),
            expect,
            size,
            famArities
          )
        case SetMut(target, value) =>
          SetMut(target, recurExpr(value, env))
        case LetBool(arg, value, in) =>
          val value1 = recurExpr(value, env)
          val env1 = extendEnv(env, arg, value1)
          val in1 = recurBool(in, env1)
          if (!BoolExpr.usesBinding(in1, arg) && canDiscardBinding(value1, env))
            in1
          else LetBool(arg, value1, in1)
        case LetMutBool(name, in) =>
          LetMutBool(name, recurBool(in, env))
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
        case (Local(_) | LocalAnon(_), App(fn @ (Global(_, _, _) | ClosureSlot(_)), args))
            if args.forall {
              case Local(_) | LocalAnon(_) => true
              case _                       => false
            } =>
          App(fn, args.map { actual =>
            (arg, actual) match {
              case (Right(x), Local(y)) if x == y    => value
              case (Left(x), y: LocalAnon) if x == y => value
              case _                                  => actual
            }
          })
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

    // A closed global or the sole capture already denotes the function.
    // Do not hoist a computation out of the lambda or drop other captures.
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

    // Lowering folds an Int64 conversion of an Int literal that it can see.
    // Inlining a helper or a constant can put a literal under such a call
    // afterwards. Folding again here gives the interpreter and every code
    // generator the constant, so `i64(3)` never costs a call at run time.
    // Recognizing the call by name is sound for the reason given in
    // Int64Intrinsics. This runs for every call that is not inlined, so it
    // looks up the name, which is cheap, before the argument's value.
    // The constant replaces the argument too. That drops no effect, because
    // knownValue only sees through locals, constructors and projections.
    def foldInt64Literal(
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        env: KnownEnv
    ): Option[Expr[A]] =
      fn match {
        case Global(_, pack, name) if args.tail.isEmpty =>
          Int64Intrinsics.literalConversion(pack, name).flatMap { convert =>
            knownValue(args.head, env, Set.empty, Set.empty).collect {
              case Literal(Lit.Integer(value)) =>
                convert(value) match {
                  case LiteralConversion.Value(bits) =>
                    LitInt64(bits)
                  case LiteralConversion.SomeValue(bits) =>
                    OptionExpr.some(LitInt64(bits))
                  case LiteralConversion.NoValue =>
                    OptionExpr.None
                }
            }
          }
        case _ => None
      }

    def recurExpr(ex: Expr[A], env: KnownEnv): Expr[A] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          val bodyEnv =
            env.copy(bindables = env.bindables -- recursiveName.toSet -- args.toList)
          simplifyLambda(
            Lambda(
              captures.map(recurExpr(_, env)),
              recursiveName,
              args,
              recurExpr(body, bodyEnv)
            )
          )
        case WhileExpr(cond, effectExpr, result) =>
          WhileExpr(recurBool(cond, env), recurExpr(effectExpr, env), result)
        case App(fn, args) =>
          val fn1 = recurExpr(fn, env)
          val args1 = args.map(recurExpr(_, env))
          val resolvedFn =
            knownValue(fn1, env, Set.empty, Set.empty).getOrElse(fn1)

          recoverTopLevelLambda(resolvedFn) match {
            case lam: Lambda[A] if args1.tail.isEmpty && isIdentity(lam) =>
              args1.head
            case lam: Lambda[A] if lam.arity == args1.length =>
              recurExpr(inlineApplyArgs(lam, args1), env)
            case _ =>
              foldInt64Literal(resolvedFn, args1, env)
                .getOrElse(App(resolvedFn, args1))
          }
        case Let(arg, value, in) =>
          val value1 = recurExpr(value, env)
          val env1 = extendEnv(env, arg, value1)
          val in1 = recurExpr(in, env1)
          if (!Expr.usesBinding(in1, arg) && canDiscardBinding(value1, env)) in1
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
                cases.collectFirst { case (`variant`, value) => value }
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
        case PrevNat(of) =>
          PrevNat(recurExpr(of, env))
        case GetEnumElement(arg, variant, index, size, famArities) =>
          val rewritten = GetEnumElement(
            recurExprCheap(arg, env),
            variant,
            index,
            size,
            famArities
          )
          knownValue(rewritten, env, Set.empty, Set.empty).fold(rewritten: Expr[A])(recurExpr(_, env))
        case GetStructElement(arg, index, size) =>
          val rewritten = GetStructElement(recurExprCheap(arg, env), index, size)
          knownValue(rewritten, env, Set.empty, Set.empty).fold(rewritten: Expr[A])(recurExpr(_, env))
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
            SuccNat | ZeroNat =>
          ex
      }

    // This pass is a pure optimization. If recursion gets too deep, keep
    // semantics by returning the original expression.
    StackSafe.onStackOverflow(recurExpr(expr, emptyEnv))(expr)
  }
}
