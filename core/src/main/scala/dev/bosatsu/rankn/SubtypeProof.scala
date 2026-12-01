package dev.bosatsu.rankn

import cats.{Applicative, Eval, Hash, Id, Monad}
import cats.data.{Chain, Const, NonEmptyList}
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
    case Rebase(source: Type, body: Derivation[Binder])

    def validate(
        env: TypeEnv[Kind.Arg],
        left: Type,
        right: Type,
        scope: Map[Type.Var.Bound, Kind]
    )(using Binder <:< Type.Var.Bound): Either[Failure, Unit] =
      new Checker(env).validate(this, left, right, scope)
  }

  enum Argument[+Binder] derives CanEqual {
    case Co(proof: Derivation[Binder])
    case Contra(proof: Derivation[Binder])
    case Invariant(forward: Derivation[Binder], backward: Derivation[Binder])
    case Phantom
  }

  /** A closed certificate in prefix order. The rule determines the number
    * of premises, so neither the wire formats nor key comparisons recurse.
    */
  enum Step derives CanEqual {
    case Same
    case Apply(variance: Variance)
    case ForallLeft(witnesses: NonEmptyList[Type])
    case ExistsRight(witnesses: NonEmptyList[Type])
    case ForallRight(names: NonEmptyList[Type.Var.Bound])
    case ExistsLeft(names: NonEmptyList[Type.Var.Bound])
    case LiftForall(path: NonEmptyList[Int])
    case Rebase(source: Type)
  }

  def steps(proof: SubtypeProof): Iterator[Step] =
    Iterator.unfold(List(proof)) {
      case Nil => None
      case p :: rest => Some(p match {
        case Derivation.Same => (Step.Same, rest)
        case Derivation.Apply(prefix, arg) =>
          val (v, children) = arg match {
            case Argument.Phantom           => (Variance.Phantom, rest)
            case Argument.Co(a)             => (Variance.Covariant, a :: rest)
            case Argument.Contra(a)         => (Variance.Contravariant, a :: rest)
            case Argument.Invariant(lr, rl) => (Variance.Invariant, lr :: rl :: rest)
          }
          (Step.Apply(v), prefix :: children)
        case Derivation.ForallLeft(ws, b)  => (Step.ForallLeft(ws), b :: rest)
        case Derivation.ExistsRight(ws, b) => (Step.ExistsRight(ws), b :: rest)
        case Derivation.ForallRight(ns, b) => (Step.ForallRight(ns), b :: rest)
        case Derivation.ExistsLeft(ns, b)  => (Step.ExistsLeft(ns), b :: rest)
        case Derivation.LiftForall(p, b)   => (Step.LiftForall(p), b :: rest)
        case Derivation.Rebase(t, b)       => (Step.Rebase(t), b :: rest)
      })
    }

  def fromSteps(steps: List[Step]): Either[String, SubtypeProof] =
    steps.reverse.foldM[[x] =>> Either[String, x], List[SubtypeProof]](Nil) { (stack, step) =>
      (step, stack) match {
        case (Step.Same, _) => Right(Derivation.Same :: stack)
        case (Step.Apply(Variance.Phantom), p :: rest) =>
          Right(Derivation.Apply(p, Argument.Phantom) :: rest)
        case (Step.Apply(Variance.Covariant), p :: a :: rest) =>
          Right(Derivation.Apply(p, Argument.Co(a)) :: rest)
        case (Step.Apply(Variance.Contravariant), p :: a :: rest) =>
          Right(Derivation.Apply(p, Argument.Contra(a)) :: rest)
        case (Step.Apply(Variance.Invariant), p :: lr :: rl :: rest) =>
          Right(Derivation.Apply(p, Argument.Invariant(lr, rl)) :: rest)
        case (Step.ForallLeft(ws), b :: rest)  => Right(Derivation.ForallLeft(ws, b) :: rest)
        case (Step.ExistsRight(ws), b :: rest) => Right(Derivation.ExistsRight(ws, b) :: rest)
        case (Step.ForallRight(ns), b :: rest) => Right(Derivation.ForallRight(ns, b) :: rest)
        case (Step.ExistsLeft(ns), b :: rest)  => Right(Derivation.ExistsLeft(ns, b) :: rest)
        case (Step.LiftForall(p), b :: rest)   => Right(Derivation.LiftForall(p, b) :: rest)
        case (Step.Rebase(t), b :: rest)       => Right(Derivation.Rebase(t, b) :: rest)
        case _ => Left("missing subtype proof premise")
      }
    }.flatMap {
      case root :: Nil => Right(root)
      case _           => Left("expected exactly one subtype proof")
    }

  // Steps have only concrete, immutable fields. Syntax (including binder
  // spelling) determines the identity of a certificate in serialized trees.
  given structuralHash: Hash[SubtypeProof] with {
    def hash(p: SubtypeProof): Int = scala.util.hashing.MurmurHash3.orderedHash(steps(p))
    def eqv(a: SubtypeProof, b: SubtypeProof): Boolean =
      (a eq b) || steps(a).sameElements(steps(b))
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

  /** A call has a concrete arrow. Weak-prenex spelling can differ on each
    * parameter independently, including in contravariant positions. */
  private[bosatsu] def sameArrow(fn: Type, call: Type, kindOf: Type => Option[Kind],
      inspect: Type => Type): Boolean =
    fn.sameAs(call) || ((inspect(fn), call) match {
      case (Type.Fun(ps, r), Type.Fun(args, result)) =>
        def eqv(a: Type, b: Type) = a.sameAs(b) || prenexEquivalent(a, b, kindOf, inspect)
        eqv(r, result) && ps.toList.corresponds(args.toList)(eqv)
      case _ => false
    })

  private[bosatsu] def prenexEquivalent(
      left: Type,
      right: Type,
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Boolean = {
    val expand = Type.rewriteDeep(inspect, preserveQuantifierOrder = true)
    val l = expand(left)
    val r = expand(right)
    l.sameAs(r) ||
      Type.hoistQuantifiersCovariantDeep(l, kindOf)
        .sameAs(Type.hoistQuantifiersCovariantDeep(r, kindOf))
  }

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

  private def transform[F[_]: Applicative, B, C, S](
      proof: Derivation[B],
      initial: S
  )(
      witness: (Type, S) => F[Type],
      bind: (NonEmptyList[B], S) => (NonEmptyList[C], S)
  ): F[Derivation[C]] = {
    import Derivation._

    def loop(p: Derivation[B], scope: S): Eval[F[Derivation[C]]] = Eval.defer {
      def under(names: NonEmptyList[B], body: Derivation[B])(
          rule: (NonEmptyList[C], Derivation[C]) => Derivation[C]
      ): Eval[F[Derivation[C]]] = {
        val (next, inner) = bind(names, scope)
        loop(body, inner).map(_.map(rule(next, _)))
      }

      def withWitnesses(types: NonEmptyList[Type], body: Derivation[B])(
          rule: (NonEmptyList[Type], Derivation[C]) => Derivation[C]
      ): Eval[F[Derivation[C]]] =
        loop(body, scope).map { rest =>
          (types.traverse(witness(_, scope)), rest).mapN(rule)
        }

      def argument(arg: Argument[B]): Eval[F[Argument[C]]] =
        arg match {
          case Argument.Co(child) => loop(child, scope).map(_.map(Argument.Co(_)))
          case Argument.Contra(child) => loop(child, scope).map(_.map(Argument.Contra(_)))
          case Argument.Invariant(lr, rl) =>
            (loop(lr, scope), loop(rl, scope)).mapN((l, r) => (l, r).mapN(Argument.Invariant(_, _)))
          case Argument.Phantom => Eval.now(Applicative[F].pure(Argument.Phantom))
        }

      p match {
        case Same => Eval.now(Applicative[F].pure(Same))
        case Apply(prefix, arg) =>
          (loop(prefix, scope), argument(arg)).mapN((p, a) => (p, a).mapN(Apply(_, _)))
        case ForallLeft(types, child) => withWitnesses(types, child)(ForallLeft(_, _))
        case ExistsRight(types, child) => withWitnesses(types, child)(ExistsRight(_, _))
        case ForallRight(names, child) => under(names, child)(ForallRight(_, _))
        case ExistsLeft(names, child) => under(names, child)(ExistsLeft(_, _))
        case LiftForall(path, child) => loop(child, scope).map(_.map(LiftForall(path, _)))
        case Rebase(source, child) =>
          loop(child, scope).map(rest => (witness(source, scope), rest).mapN(Rebase(_, _)))
      }
    }

    loop(proof, initial).value
  }

  def traverseWitnesses[F[_]: Applicative](proof: SubtypeProof)(
      fn: (Type, Set[Type.Var.Bound]) => F[Type]
  ): F[SubtypeProof] =
    transform(proof, Set.empty[Type.Var.Bound])(fn, (names, scope) => (names, scope ++ names.iterator))

  def witnesses(proof: SubtypeProof): Iterator[(Type, Set[Type.Var.Bound])] = {
    type Collected[A] = Const[Chain[(Type, Set[Type.Var.Bound])], A]
    traverseWitnesses[Collected](proof)((tpe, scope) => Const(Chain.one((tpe, scope))))
      .getConst.iterator
  }

  def substituteWitnesses(
      proof: SubtypeProof,
      env: Map[Type.Var, Type]
  ): SubtypeProof = {
    val avoid = Type.freeBoundTyVars(env.values.toList).toSet
    lazy val fresh = {
      val mentioned = witnesses(proof).flatMap { case (tpe, scope) =>
        Type.freeBoundTyVars(tpe :: Nil).iterator ++ scope
      }.toSet
      freshNames(avoid ++ mentioned)
    }
    transform[Id, Type.Var.Bound, Type.Var.Bound, Map[Type.Var, Type]](proof, env)(
      Type.substituteVar(_, _),
      (names, scope) => {
        val renamed = names.map(n => if (avoid(n)) fresh.next() else n)
        val inner = names.iterator.zip(renamed.iterator).foldLeft(scope) {
          case (s, (old, name)) =>
            if (old.equals(name)) s - old
            else s.updated(old, Type.TyVar(name))
        }
        (renamed, inner)
      }
    )
  }

  private def freshNames(avoid: Set[Type.Var.Bound]): Iterator[Type.Var.Bound] =
    Iterator.from(0).map(i => Type.Var.Bound(s"$$proof$i")).filterNot(avoid)

  /** Resolve solver references before renaming rigid variables. The map at
    * each witness contains exactly the surrounding proof binders.
    */
  private[rankn] def close[F[_]: Monad](
      proof: Draft,
      zonk: Type => F[Type],
      check: Type => F[Type],
      scope: Map[Type.Var, Type],
      avoid: => Set[Type.Var.Bound]
  ): F[SubtypeProof] = {
    lazy val fresh = freshNames(avoid)
    transform(proof, scope)(
      (tpe, inner) => zonk(tpe).flatMap(t => check(Type.substituteVar(t, inner))),
      (skolems, inner) => {
        val names = skolems.map(_ => fresh.next())
        val renamed = inner ++ skolems.iterator.zip(names.iterator).map { case (sk, name) =>
          (sk: Type.Var) -> Type.TyVar(name)
        }
        (names, renamed)
      }
    )
  }

  /** Shared by the certificates of a validation run. */
  final class Checker(env: TypeEnv[Kind.Arg]) {
    private lazy val kinds = Type.builtInKinds ++ env.toKindMap

    private val kindCache = scala.collection.mutable.Map.empty[Scope, Type => Option[Kind]]
    private[bosatsu] def kindIn(scope: Scope): Type => Option[Kind] =
      kindCache.getOrElseUpdate(scope,
        Type.foldKinds[Option[Kind]](Some(_), scope.get, tc => kinds.get(tc.tpe.toDefined)) {
          (_, fn, arg) => (fn, arg).flatMapN((f, a) => Kind.validApply[Unit](f, a, ())(_ => ()).toOption)
        }
      )

    def validate[B](
        proof: Derivation[B], left: Type, right: Type, scope: Scope
    )(using B <:< Type.Var.Bound): Either[Failure, Unit] =
      replay(proof, env, left, right, scope, kindIn)
  }

  private def replay[B](
      proof: Derivation[B],
      env: TypeEnv[Kind.Arg],
      from: Type,
      to: Type,
      scope: Scope,
      kindIn: Scope => Type => Option[Kind]
  )(using bound: B <:< Type.Var.Bound): Either[Failure, Unit] = {
    import Derivation._
    type Result = Either[Failure, Unit]
    val pass: Eval[Result] = Eval.now(Right(()))

    def closed(t: Type, scope: Scope): Boolean =
      Type.metaTvs(t :: Nil).isEmpty && Type.freeTyVars(t :: Nil).forall {
        case b: Type.Var.Bound => scope.contains(b)
        case _ => false
      }

    def loop(proof: Derivation[B], left: Type, right: Type, scope: Scope): Eval[Result] = Eval.defer {
      // Follow the quantifiers in the order Infer used. Expanding below an
      // existential can move a forall in an alias outside that existential.
      val l = env.normalizeAliasHead(left)
      val r = env.normalizeAliasHead(right)
      def fail(detail: String): Eval[Result] = Eval.now(Left(Failure(l, r, detail)))
      lazy val kindOf = kindIn(scope)

      def instantiate(
          vars: Binders,
          types: NonEmptyList[Type]
      )(next: NonEmptyList[Type] => Eval[Result]): Eval[Result] =
        if (!vars.iterator.zip(types.iterator).forall { case ((_, expected), tpe) =>
            closed(tpe, scope) && kindOf(tpe).exists(Kind.leftSubsumesRight(expected, _))
          }) fail("witness is out of scope or has the wrong kind")
        else next(types)

      def open(
          vars: Binders,
          names: NonEmptyList[B]
      )(next: (NonEmptyList[Type], Scope) => Eval[Result]): Eval[Result] = {
        val bs = names.map(bound)
        val set = bs.iterator.toSet
        if (bs.length != set.size || set.exists(scope.contains))
          fail("opening requires distinct fresh binders")
        else next(bs.map(Type.TyVar(_)), scope ++ bs.iterator.zip(vars.iterator.map(_._2)))
      }

      // Expanding an alias can merge adjacent groups of the same
      // quantifier. A rule can justify the prefix present before expansion.
      def prefix[A](
          vars: Binders,
          items: NonEmptyList[A],
          body: Type,
          quantify: (List[(Type.Var.Bound, Kind)], Type) => Type
      )(next: (Binders, Type) => Eval[Result]): Eval[Result] = {
        val (chosen, remaining) = vars.toList.splitAt(items.length)
        if (chosen.length < items.length) fail("too many witnesses or binders")
        else next(NonEmptyList.fromListUnsafe(chosen), quantify(remaining, body))
      }

      (proof, l, r) match {
        case (Same, _, _) =>
          val expand = Type.rewriteDeep(env.normalizeAliasHead, preserveQuantifierOrder = true)
          if (l.sameAs(r) || expand(l).sameAs(expand(r))) pass
          else fail("types disagree")

        case (Apply(prefix, arg), Type.TyApply(lf, la), Type.TyApply(rf, ra)) =>
          (kindOf(lf), kindOf(rf)) match {
            case (Some(Kind.Cons(lk, _)), Some(Kind.Cons(rk, _)))
                if lk.variance == rk.variance && lk.kind == rk.kind =>
              loop(prefix, lf, rf, scope).flatMap {
                case failure @ Left(_) => Eval.now(failure)
                case Right(()) => (rk.variance, arg) match {
                  case (Variance.Covariant, Argument.Co(child)) => loop(child, la, ra, scope)
                  case (Variance.Contravariant, Argument.Contra(child)) => loop(child, ra, la, scope)
                  // A metasolved constructor can have a more permissive
                  // variance than the invariant kind it was checked against.
                  case (_, Argument.Invariant(lr, rl)) =>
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
          prefix(vars, ws, body, Type.forAll) { (vs, in) =>
            instantiate(vs, ws)(ts => loop(child, substitute(vs, in, ts), r, scope))
          }
        case (ExistsRight(ws, child), _, Type.Exists(vars, body)) =>
          prefix(vars, ws, body, Type.exists) { (vs, in) =>
            instantiate(vs, ws)(ts => loop(child, l, substitute(vs, in, ts), scope))
          }
        case (ForallRight(ns, child), _, Type.ForAll(vars, body)) =>
          prefix(vars, ns, body, Type.forAll) { (vs, in) =>
            open(vs, ns)((ts, inner) => loop(child, l, substitute(vs, in, ts), inner))
          }
        case (ExistsLeft(ns, child), Type.Exists(vars, body), _) =>
          prefix(vars, ns, body, Type.exists) { (vs, in) =>
            open(vs, ns)((ts, inner) => loop(child, substitute(vs, in, ts), r, inner))
          }
        case (LiftForall(path, child), _, _) =>
          liftForall(r, path, kindOf, env.normalizeAliasHead) match {
            case Some(lifted) => loop(child, l, lifted, scope)
            case None => fail("path must select a universal in a covariant position")
          }
        case (Rebase(source, child), _, _) =>
          if (closed(source, scope) && kindOf(source).nonEmpty &&
              prenexEquivalent(l, source, kindOf, env.normalizeAliasHead))
            loop(child, source, r, scope)
          else fail("source is not weak-prenex equivalent to the operand")

        case _ => fail("rule does not match the judgment")
      }
    }

    val kindOf = kindIn(scope)
    if (!closed(from, scope) || !closed(to, scope))
      Left(Failure(from, to, "endpoint contains an out-of-scope variable or an unsolved meta"))
    else if (kindOf(from).isEmpty || kindOf(to).isEmpty)
      Left(Failure(from, to, "endpoint is ill-kinded"))
    else loop(proof, from, to, scope).value
  }
}
