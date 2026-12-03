package dev.bosatsu.rankn

import cats.{Applicative, Eval, Hash, Id, Monad}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Kind, Variance}
import scala.util.hashing.MurmurHash3

/** A certificate that the source type is a subtype of the target type.
  * Opening a particular existential value is described in [[dev.bosatsu.ExistentialLets]].
  */
type SubtypeProof = SubtypeProof.Derivation[Type.Var.Bound]

object SubtypeProof {
  /** The rules for a judgment `left <: right`:
    *
    *   - Same is reflexivity: the two types agree once aliases are expanded.
    *   - Trans is transitivity through a stated middle type.
    *   - Apply is variance. For `F[a] <: G[b]` the prefix proves `F <: G`,
    *     and the argument follows the variance of the parameter: Co proves
    *     `a <: b`, Contra proves `b <: a`, Invariant proves both, and
    *     Phantom needs no premise.
    *   - ForallLeft instantiates the leading universals of left at its
    *     witnesses, and ExistsRight hides its witnesses behind the leading
    *     existentials of right.
    *   - ForallRight and ExistsLeft prove the judgment at fresh rigid names
    *     for the universals of right or the existentials of left.
    *   - LiftForall moves the universal at a covariant path of right to its
    *     root, and Rebase restates left as a weak-prenex equivalent source.
    */
  enum Derivation[+Binder] derives CanEqual {
    case Same
    case Apply(prefix: Derivation[Binder], argument: Argument[Binder])
    case ForallLeft(witnesses: NonEmptyList[Type], body: Derivation[Binder])
    case ExistsRight(witnesses: NonEmptyList[Type], body: Derivation[Binder])
    case ForallRight(names: NonEmptyList[Binder], body: Derivation[Binder])
    case ExistsLeft(names: NonEmptyList[Binder], body: Derivation[Binder])
    case LiftForall(path: NonEmptyList[Int], body: Derivation[Binder])
    case Rebase(source: Type, body: Derivation[Binder])
    /** Transitivity: `first` proves `left <: middle` and `second` proves
      * `middle <: right`. Rewrites that change one endpoint of a judgment
      * compose their own step with the proof already in the tree.
      */
    case Trans(middle: Type, first: Derivation[Binder], second: Derivation[Binder])
  }

  object Derivation {
    extension (proof: SubtypeProof)
      def validate(
          env: TypeEnv[Kind.Arg],
          left: Type,
          right: Type,
          scope: Map[Type.Var.Bound, Kind]
      ): Either[Failure, Unit] =
        new Checker(env).validate(proof, left, right, scope)
  }

  enum Argument[+Binder] derives CanEqual {
    case Co(proof: Derivation[Binder])
    case Contra(proof: Derivation[Binder])
    case Invariant(forward: Derivation[Binder], backward: Derivation[Binder])
    case Phantom
  }

  /** A closed certificate in prefix order. The rule determines the number
    * of premises, so comparing and hashing two certificates never recurses.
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
    case Trans(middle: Type)
  }

  def steps(proof: SubtypeProof): Iterator[Step] =
    Iterator.unfold(proof :: Nil) {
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
        case Derivation.Trans(m, f, s)     => (Step.Trans(m), f :: s :: rest)
      })
    }

  // Steps have only concrete, immutable fields. Syntax (including binder
  // spelling) determines the identity of a certificate.
  given structuralHash: Hash[SubtypeProof] with {
    def hash(p: SubtypeProof): Int = MurmurHash3.orderedHash(steps(p))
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

  /** Callers build `call` with Type.Fun from the argument and result types
    * stored on the application. Only the function operand can have an alias
    * at its head. Its parameters and result can each have a different
    * weak-prenex spelling from the corresponding type at the call site.
    */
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

  /** Try to prove `left <: right` by choosing witnesses alone: types for the
    * leading universals of left, for the leading existentials of right, or
    * for both, that make the two bodies the same type. The matcher can choose
    * a quantified witness, which a meta in inference cannot hold.
    *
    * None means no such choice exists, and the other rules can still prove
    * the judgment: `(exists a. a) -> Int <: Int -> Int` compares
    * `Int <: exists a. a` inside the argument.
    *
    * Nothing here knows the kinds of constructors, so the witnesses come back
    * unchecked, with the instantiation that chose them. Inference validates
    * them (Infer.validateSubs), and replaying the proof checks them too.
    */
  private[bosatsu] def exact(left: Type, right: Type): Option[(Type.Instantiation, Derivation[Nothing])] = {
    import Derivation._

    def attempt(
        from: Type,
        foralls: List[(Type.Var.Bound, Kind)],
        to: Type,
        exists: List[(Type.Var.Bound, Kind)]
    ): Option[(Type.Instantiation, Derivation[Nothing])] =
      if (foralls.isEmpty && exists.isEmpty) None
      else Type.instantiate(foralls.toMap, from, exists.toMap, to, Map.empty).flatMap { inst =>
        for {
          ws <- foralls.traverse { case (b, _) => inst.subs.get(b).map(_._2) }
          es <- exists.traverse { case (b, _) => inst.toSubs.get(b).map(_._2) }
          if Type.substituteVar(from, foralls.iterator.map(_._1: Type.Var).zip(ws.iterator).toMap)
            .sameAs(Type.substituteVar(to, exists.iterator.map(_._1: Type.Var).zip(es.iterator).toMap))
        } yield {
          // Existential witnesses are chosen after forall instantiation.
          val pack = NonEmptyList.fromList(es).fold[Derivation[Nothing]](Same)(ExistsRight(_, Same))
          (inst, NonEmptyList.fromList(ws).fold(pack)(ForallLeft(_, pack)))
        }
      }

    val (foralls, from) = Type.liftUniversals(left)
    val (exists, to) = right match {
      case Type.Exists(vars, body) => (vars.toList, body)
      case _                       => (Nil, right)
    }
    attempt(from, foralls, right, Nil)
      .orElse(attempt(left, Nil, to, exists))
      .orElse(attempt(from, foralls, to, exists))
  }

  /** Stand-ins for the free type variables of `types`, and the way back.
    *
    * In a finished tree a free type variable is one in scope, and it is the
    * same type on both sides of a judgment. The matcher behind [[exact]]
    * needs the kind of such a variable before it will compare one, and a
    * tree does not carry those. A rigid variable needs none: it only ever
    * equals itself. The kind given here is never read.
    */
  private[bosatsu] def rigid(types: List[Type]): (Map[Type.Var, Type], Map[Type.Var, Type]) = {
    val pairs = Type.freeBoundTyVars(types).distinct.zipWithIndex.map { case (b, idx) =>
      (b, Type.Var.Skolem(b.name, Kind.Type, existential = false, -1L - idx))
    }
    (pairs.iterator.map { case (b, sk) => (b: Type.Var) -> (Type.TyVar(sk): Type) }.toMap,
      pairs.iterator.map { case (b, sk) => (sk: Type.Var) -> (Type.TyVar(b): Type) }.toMap)
  }

  /** [[exact]] for the two types of a judgment in a finished tree (see
    * [[rigid]]).
    */
  private[bosatsu] def exactInScope(left: Type, right: Type): Option[SubtypeProof] = {
    val (freeze, thaw) = rigid(left :: right :: Nil)
    exact(Type.substituteVar(left, freeze), Type.substituteVar(right, freeze)).map { case (_, proof) =>
      substituteWitnesses(proof, thaw)
    }
  }

  /** Traverse the types carried by a derivation with the applicative effect
    * of `witness`. At a proof binder, `bind` chooses its new names and the
    * scope visible in that premise. Sibling premises retain the parent scope.
    */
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
        case Trans(middle, first, second) =>
          (loop(first, scope), loop(second, scope)).mapN { (f, s) =>
            (witness(middle, scope), f, s).mapN(Trans(_, _, _))
          }
      }
    }

    loop(proof, initial).value
  }

  def traverseWitnesses[F[_]: Applicative](proof: SubtypeProof)(
      fn: (Type, Set[Type.Var.Bound]) => F[Type]
  ): F[SubtypeProof] =
    transform(proof, Set.empty[Type.Var.Bound])(fn, (names, scope) => (names, scope ++ names.iterator))

  /** Each witness type with the names the proof binds around it, in the
    * order traverseWitnesses visits them. Type traversals of a tree call
    * this for every annotation, so it reads the proof without rebuilding it.
    */
  def witnesses(proof: SubtypeProof): Iterator[(Type, Set[Type.Var.Bound])] = {
    import Derivation._
    type Scope = Set[Type.Var.Bound]
    type Found = List[(Type, Scope)]

    @annotation.tailrec
    def loop(todo: List[(SubtypeProof, Scope)], found: Found): Found =
      todo match {
        case Nil                => found.reverse
        case (p, scope) :: rest =>
          p match {
            case Same               => loop(rest, found)
            case Apply(prefix, arg) =>
              val children = arg match {
                case Argument.Co(child)         => (child, scope) :: rest
                case Argument.Contra(child)     => (child, scope) :: rest
                case Argument.Invariant(lr, rl) => (lr, scope) :: (rl, scope) :: rest
                case Argument.Phantom           => rest
              }
              loop((prefix, scope) :: children, found)
            case ForallLeft(types, child) =>
              loop((child, scope) :: rest, types.foldLeft(found)((acc, t) => (t, scope) :: acc))
            case ExistsRight(types, child) =>
              loop((child, scope) :: rest, types.foldLeft(found)((acc, t) => (t, scope) :: acc))
            case ForallRight(names, child) => loop((child, scope ++ names.iterator) :: rest, found)
            case ExistsLeft(names, child)  => loop((child, scope ++ names.iterator) :: rest, found)
            case LiftForall(_, child)      => loop((child, scope) :: rest, found)
            case Rebase(source, child)     => loop((child, scope) :: rest, (source, scope) :: found)
            case Trans(middle, first, second) =>
              loop((first, scope) :: (second, scope) :: rest, (middle, scope) :: found)
          }
      }

    loop((proof, Set.empty) :: Nil, Nil).iterator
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

    // Each enclosing scope gets one fold. Type.foldKinds memoizes each type
    // together with the binders introduced inside it, across calls to the fold.
    private val kindCache = scala.collection.mutable.Map.empty[Scope, Type => Option[Kind]]
    private[bosatsu] def kindIn(scope: Scope): Type => Option[Kind] =
      kindCache.getOrElseUpdate(scope,
        Type.foldKinds[Option[Kind]](Some(_), scope.get, tc => kinds.get(tc.tpe.toDefined)) {
          (_, fn, arg) => (fn, arg).flatMapN((f, a) => Kind.validApply[Unit](f, a, ())(_ => ()).toOption)
        }
      )

    def validate(
        proof: SubtypeProof, left: Type, right: Type, scope: Scope
    ): Either[Failure, Unit] =
      replay(proof, env, left, right, scope, kindIn)
  }

  private def replay(
      proof: SubtypeProof,
      env: TypeEnv[Kind.Arg],
      from: Type,
      to: Type,
      scope: Scope,
      kindIn: Scope => Type => Option[Kind]
  ): Either[Failure, Unit] = {
    import Derivation._
    type Result = Either[Failure, Unit]
    val pass: Eval[Result] = Eval.now(Right(()))

    def closed(t: Type, scope: Scope): Boolean =
      Type.metaTvs(t :: Nil).isEmpty && Type.freeTyVars(t :: Nil).forall {
        case b: Type.Var.Bound => scope.contains(b)
        case _ => false
      }

    def loop(proof: SubtypeProof, left: Type, right: Type, scope: Scope): Eval[Result] = Eval.defer {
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
          names: NonEmptyList[Type.Var.Bound]
      )(next: (NonEmptyList[Type], Scope) => Eval[Result]): Eval[Result] = {
        val set = names.iterator.toSet
        if (names.length != set.size || set.exists(scope.contains))
          fail("opening requires distinct fresh binders")
        else next(names.map(Type.TyVar(_)), scope ++ names.iterator.zip(vars.iterator.map(_._2)))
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
          Type.liftForall(r, path, kindOf, env.normalizeAliasHead) match {
            case Some(lifted) => loop(child, l, lifted, scope)
            case None => fail("path must select a universal in a covariant position")
          }
        case (Rebase(source, child), _, _) =>
          if (closed(source, scope) && kindOf(source).nonEmpty &&
              prenexEquivalent(l, source, kindOf, env.normalizeAliasHead))
            loop(child, source, r, scope)
          else fail("source is not weak-prenex equivalent to the operand")
        case (Trans(middle, first, second), _, _) =>
          if (closed(middle, scope) && kindOf(middle).nonEmpty)
            loop(first, l, middle, scope).flatMap {
              case Right(()) => loop(second, middle, r, scope)
              case failure   => Eval.now(failure)
            }
          else fail("middle type is out of scope or ill-kinded")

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
