package dev.bosatsu.rankn

import cats.{Eval, Monad}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Kind, Variance}

/** A type-level judgment. Opening a particular value is a term operation. */
type SubtypeProof = SubtypeProof.Derivation[Type.Var.Bound]

object SubtypeProof {
  enum Derivation[+Binder] derives CanEqual {
    case Same
    case Apply(prefix: Derivation[Binder], argument: Argument[Binder])
    case ForallLeft(witnesses: NonEmptyList[Type], body: Derivation[Binder])
    case ExistsRight(witnesses: NonEmptyList[Type], body: Derivation[Binder])
    case ForallRight(names: NonEmptyList[Binder], body: Derivation[Binder])
    case ExistsLeft(names: NonEmptyList[Binder], body: Derivation[Binder])
    case LiftForall(path: NonEmptyList[Int], body: Derivation[Binder])

    def validate(
        env: TypeEnv[Kind.Arg],
        left: Type,
        right: Type,
        scope: Map[Type.Var.Bound, Kind]
    )(using Binder <:< Type.Var.Bound): Either[Failure, Unit] =
      replay(this, env, left, right, scope)
  }

  enum Argument[+Binder] derives CanEqual {
    case Co(proof: Derivation[Binder])
    case Contra(proof: Derivation[Binder])
    case Invariant(forward: Derivation[Binder], backward: Derivation[Binder])
    case Phantom
  }

  final case class Failure(left: Type, right: Type, detail: String)

  private[rankn] type Draft = Derivation[Type.Var.Skolem]
  private type Scope = Map[Type.Var.Bound, Kind]
  private type Binders = NonEmptyList[(Type.Var.Bound, Kind)]

  private[rankn] def substitute(
      binders: Binders,
      body: Type,
      witnesses: NonEmptyList[Type]
  ): Type =
    Type.substituteVar(
      body,
      binders.iterator.map(_._1: Type.Var).zip(witnesses.iterator).toMap
    )

  /** Find one universal reachable through covariant arguments on this side
    * of any existential. The chosen path is part of the derivation.
    */
  private[rankn] def covariantForall(
      tpe: Type,
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Option[NonEmptyList[Int]] = {
    def loop(tpe: Type, reverse: List[Int]): Eval[Option[NonEmptyList[Int]]] =
      Eval.defer {
        inspect(tpe) match {
          case _: Type.ForAll => Eval.now(NonEmptyList.fromList(reverse.reverse))
          case ap: Type.TyApply =>
            val (head, args) = Type.unapplyAll(ap)
            val children =
              args.iterator.zip(kindOf(head).toList.flatMap(_.toArgs)).zipWithIndex
                .collect { case ((arg, Kind.Arg(Variance.Covariant, _)), idx) => (arg, idx) }
                .toList

            def first(rest: List[(Type, Int)]): Eval[Option[NonEmptyList[Int]]] =
              rest match {
                case Nil => Eval.now(None)
                case (arg, idx) :: tail =>
                  loop(arg, idx :: reverse).flatMap {
                    case None  => first(tail)
                    case found => Eval.now(found)
                  }
              }

            first(children)
          case _ => Eval.now(None)
        }
      }

    loop(tpe, Nil).value
  }

  /** Follow an explicit path and lift the indicated universal. Free names
    * on the original type prevent capture when the binder moves out.
    */
  private[rankn] def liftForall(
      tpe: Type,
      path: NonEmptyList[Int],
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Option[Type] = {
    val avoid = Type.freeBoundTyVars(tpe :: Nil).toSet

    def loop(tpe: Type, steps: List[Int]): Eval[Option[(Binders, Type)]] =
      Eval.defer {
        (inspect(tpe), steps) match {
          case (fa: Type.ForAll, Nil) =>
            val fresh = fa.unshadow(avoid)
            Eval.now(Some((fresh.vars, fresh.in)))
          case (ap: Type.TyApply, idx :: rest) =>
            val (head, args) = Type.unapplyAll(ap)
            val child = for {
              kind <- kindOf(head)
              argKind <- kind.toArgs.lift(idx)
              if argKind.variance == Variance.co
              arg <- args.lift(idx)
            } yield arg
            child match {
              case None => Eval.now(None)
              case Some(arg) =>
                loop(arg, rest).map(_.map { case (vars, body) =>
                  (vars, Type.applyAll(head, args.updated(idx, body)))
                })
            }
          case _ => Eval.now(None)
        }
      }

    loop(tpe, path.toList).value.map { case (vars, body) => Type.forAll(vars, body) }
  }

  /** Resolve solver references before renaming rigid variables. The map at
    * each witness contains exactly the surrounding proof binders.
    */
  private[rankn] def close[F[_]: Monad](
      proof: Draft,
      zonk: Type => F[Type],
      check: Type => F[Type],
      scope: Map[Type.Var, Type],
      avoid: Set[Type.Var.Bound]
  ): F[SubtypeProof] = {
    import Derivation._
    val fresh = Iterator.from(0).map(i => Type.Var.Bound(s"$$proof$i")).filterNot(avoid)
    val F = Monad[F]

    def loop(draft: Draft, scope: Map[Type.Var, Type]): Eval[F[SubtypeProof]] = Eval.defer {
      def bind(
          skolems: NonEmptyList[Type.Var.Skolem],
          child: Draft
      )(rule: (NonEmptyList[Type.Var.Bound], SubtypeProof) => SubtypeProof): Eval[F[SubtypeProof]] = {
        val names = skolems.map(_ => fresh.next())
        val inner = scope ++ skolems.iterator.zip(names.iterator).map { case (sk, name) =>
          (sk: Type.Var) -> Type.TyVar(name)
        }
        loop(child, inner).map(_.map(rule(names, _)))
      }

      def witness(
          types: NonEmptyList[Type],
          child: Draft
      )(rule: (NonEmptyList[Type], SubtypeProof) => SubtypeProof): Eval[F[SubtypeProof]] =
        loop(child, scope).map { rest =>
          val resolved = types.traverse(tpe => zonk(tpe).flatMap(t => check(Type.substituteVar(t, scope))))
          (resolved, rest).mapN(rule)
        }

      def argument(arg: Argument[Type.Var.Skolem]): Eval[F[Argument[Type.Var.Bound]]] =
        arg match {
          case Argument.Co(child) => loop(child, scope).map(_.map(Argument.Co(_)))
          case Argument.Contra(child) => loop(child, scope).map(_.map(Argument.Contra(_)))
          case Argument.Invariant(lr, rl) =>
            (loop(lr, scope), loop(rl, scope)).mapN((l, r) => (l, r).mapN(Argument.Invariant(_, _)))
          case Argument.Phantom => Eval.now(F.pure(Argument.Phantom))
        }

      draft match {
        case Same => Eval.now(F.pure(Same))
        case Apply(prefix, arg) =>
          (loop(prefix, scope), argument(arg)).mapN((p, a) => (p, a).mapN(Apply(_, _)))
        case ForallLeft(types, child) => witness(types, child)(ForallLeft(_, _))
        case ExistsRight(types, child) => witness(types, child)(ExistsRight(_, _))
        case ForallRight(names, child) => bind(names, child)(ForallRight(_, _))
        case ExistsLeft(names, child) => bind(names, child)(ExistsLeft(_, _))
        case LiftForall(path, child) => loop(child, scope).map(_.map(LiftForall(path, _)))
      }
    }

    loop(proof, scope).value
  }

  private def replay[B](
      proof: Derivation[B],
      env: TypeEnv[Kind.Arg],
      from: Type,
      to: Type,
      scope: Scope
  )(using bound: B <:< Type.Var.Bound): Either[Failure, Unit] = {
    import Derivation._
    type Result = Either[Failure, Unit]
    val pass: Eval[Result] = Eval.now(Right(()))
    val kinds = Type.builtInKinds ++ env.toKindMap

    val kindCache = scala.collection.mutable.Map.empty[Scope, Type => Option[Kind]]
    def kindIn(scope: Scope): Type => Option[Kind] =
      kindCache.getOrElseUpdate(scope,
        Type.foldKinds[Option[Kind]](Some(_), scope.get, tc => kinds.get(tc.tpe.toDefined)) {
          (_, fn, arg) => (fn, arg).flatMapN((f, a) => Kind.validApply[Unit](f, a, ())(_ => ()).toOption)
        }
      )

    def closed(t: Type, scope: Scope): Boolean =
      Type.metaTvs(t :: Nil).isEmpty && Type.freeTyVars(t :: Nil).forall {
        case b: Type.Var.Bound => scope.contains(b)
        case _ => false
      }

    def loop(proof: Derivation[B], l: Type, r: Type, scope: Scope): Eval[Result] = Eval.defer {
      def fail(detail: String): Eval[Result] = Eval.now(Left(Failure(l, r, detail)))
      lazy val kindOf = kindIn(scope)

      def instantiate(
          vars: Binders,
          types: NonEmptyList[Type]
      )(next: NonEmptyList[Type] => Eval[Result]): Eval[Result] =
        if (vars.length != types.length) fail("wrong number of witnesses")
        else if (!vars.iterator.zip(types.iterator).forall { case ((_, expected), tpe) =>
            closed(tpe, scope) && kindOf(tpe).exists(Kind.leftSubsumesRight(expected, _))
          }) fail("witness is out of scope or has the wrong kind")
        else next(types.map(env.expandAliasesDeep))

      def open(
          vars: Binders,
          names: NonEmptyList[B]
      )(next: (NonEmptyList[Type], Scope) => Eval[Result]): Eval[Result] = {
        val bs = names.map(bound)
        val set = bs.iterator.toSet
        if (bs.length != vars.length || bs.length != set.size || set.exists(scope.contains))
          fail("opening requires distinct fresh binders")
        else next(bs.map(Type.TyVar(_)), scope ++ bs.iterator.zip(vars.iterator.map(_._2)))
      }

      def instance(vars: Binders, body: Type, types: NonEmptyList[Type]): Type =
        env.expandAliasesDeep(substitute(vars, body, types))

      (proof, l, r) match {
        case (Same, _, _) =>
          if (l.sameAs(r)) pass else fail("types disagree")

        case (Apply(prefix, arg), Type.TyApply(lf, la), Type.TyApply(rf, ra)) =>
          (kindOf(lf), kindOf(rf)) match {
            case (Some(Kind.Cons(lk, _)), Some(Kind.Cons(rk, _)))
                if lk.variance == rk.variance && lk.kind == rk.kind =>
              loop(prefix, lf, rf, scope).flatMap {
                case failure @ Left(_) => Eval.now(failure)
                case Right(()) => (rk.variance, arg) match {
                  case (Variance.Covariant, Argument.Co(child)) => loop(child, la, ra, scope)
                  case (Variance.Contravariant, Argument.Contra(child)) => loop(child, ra, la, scope)
                  case (Variance.Invariant, Argument.Invariant(lr, rl)) =>
                    loop(lr, la, ra, scope).flatMap {
                      case Right(()) => loop(rl, ra, la, scope)
                      case failure   => Eval.now(failure)
                    }
                  case (Variance.Phantom, Argument.Phantom) => pass
                  case _ => fail("argument proof disagrees with variance")
                }
              }
            case _ => fail("incompatible application kinds")
          }

        case (ForallLeft(ws, child), Type.ForAll(vars, body), _) =>
          instantiate(vars, ws)(ts => loop(child, instance(vars, body, ts), r, scope))
        case (ExistsRight(ws, child), _, Type.Exists(vars, body)) =>
          instantiate(vars, ws)(ts => loop(child, l, instance(vars, body, ts), scope))
        case (ForallRight(ns, child), _, Type.ForAll(vars, body)) =>
          open(vars, ns)((ts, inner) => loop(child, l, instance(vars, body, ts), inner))
        case (ExistsLeft(ns, child), Type.Exists(vars, body), _) =>
          open(vars, ns)((ts, inner) => loop(child, instance(vars, body, ts), r, inner))
        case (LiftForall(path, child), _, _) =>
          liftForall(r, path, kindOf, identity) match {
            case Some(lifted) => loop(child, l, lifted, scope)
            case None => fail("path must select a universal in a covariant position")
          }
        case _ => fail("rule does not match the judgment")
      }
    }

    val kindOf = kindIn(scope)
    if (!closed(from, scope) || !closed(to, scope))
      Left(Failure(from, to, "endpoint contains an out-of-scope variable or an unsolved meta"))
    else if (kindOf(from).isEmpty || kindOf(to).isEmpty)
      Left(Failure(from, to, "endpoint is ill-kinded"))
    else loop(proof, env.expandAliasesDeep(from), env.expandAliasesDeep(to), scope).value
  }
}
