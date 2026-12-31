package dev.bosatsu.rankn

import cats.{Applicative, Eval, Hash, Id, Monad}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Kind, Variance}
import scala.collection.mutable
import scala.util.hashing.MurmurHash3

/** A certificate that the source type is a subtype of the target type. Opening
  * a particular existential value is described in
  * [[dev.bosatsu.ExistentialLets]].
  */
type SubtypeProof = SubtypeProof.Derivation[Type.Var.Bound]

object SubtypeProof {

  /** A derivation of a judgment `left <: right`. Each case is one rule: its
    * comment says what it concludes and what its premises have to prove.
    */
  enum Derivation[+Binder] derives CanEqual {

    /** Reflexivity: `left` and `right` are the same type once aliases are
      * expanded.
      */
    case Same

    /** Variance. `left` is `F[a]` and `right` is `G[b]`. `prefix` proves
      * `F <: G`, and `argument` relates `a` and `b` as the variance of the
      * parameter requires (see [[Argument]]).
      */
    case Apply(prefix: Derivation[Binder], argument: Argument[Binder])

    /** Instantiation. `left` is `forall xs. L`. `body` proves
      * `L[xs := witnesses] <: right`, the witnesses taken in binder order.
      */
    case ForallLeft(witnesses: NonEmptyList[Type], body: Derivation[Binder])

    /** Packing. `right` is `exists xs. R`. `body` proves
      * `left <: R[xs := witnesses]`: the witnesses are the hidden types.
      */
    case ExistsRight(witnesses: NonEmptyList[Type], body: Derivation[Binder])

    /** Generalization. `right` is `forall xs. R`. `body` proves
      * `left <: R[xs := names]`, where `names` are type variables in scope
      * nowhere else, so the premise holds at every instance.
      */
    case ForallRight(names: NonEmptyList[Binder], body: Derivation[Binder])

    /** Opening. `left` is `exists xs. L`. `body` proves
      * `L[xs := names] <: right`, where `names` are type variables in scope
      * nowhere else, so the premise holds whatever the hidden types are.
      */
    case ExistsLeft(names: NonEmptyList[Binder], body: Derivation[Binder])

    /** Moves a forall of `right` to its root. `path` is a list of zero-based
      * argument indices, each through a covariant parameter, that leads to a
      * forall inside `right`: `[0]` in `Option[forall a. a -> a]`. Writing that
      * forall at the root gives the same type, here `forall a. Option[a -> a]`,
      * and `body` proves `left <:` that type. A ForallRight can then name its
      * binders.
      */
    case LiftForall(path: NonEmptyList[Int], body: Derivation[Binder])

    /** Restates `left`. `source` is `left` with its quantifiers written in
      * other places that mean the same type (see [[prenexEquivalent]]), and
      * `body` proves `source <: right`.
      *
      * The other rules read quantifiers off the way a type is written:
      * ForallLeft instantiates the foralls at the root of `left`, in their
      * order. So a proof built for `forall a. Int -> a -> a` does not apply to
      * a term whose type is written `Int -> forall a. a -> a`. Rebase with the
      * first as `source` says which spelling the rest of the proof is about.
      */
    case Rebase(source: Type, body: Derivation[Binder])

    /** Transitivity: `first` proves `left <: middle` and `second` proves
      * `middle <: right`. Rewrites that change one endpoint of a judgment
      * compose their own step with the proof already in the tree.
      */
    case Trans(
        middle: Type,
        first: Derivation[Binder],
        second: Derivation[Binder]
    )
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

  /** The premise of [[Derivation.Apply]] for the arguments of `F[a] <: G[b]`,
    * one case for each variance of the parameter.
    */
  enum Argument[+Binder] derives CanEqual {

    /** Covariant: `proof` proves `a <: b`. */
    case Co(proof: Derivation[Binder])

    /** Contravariant: `proof` proves `b <: a`. */
    case Contra(proof: Derivation[Binder])

    /** Invariant: `forward` proves `a <: b` and `backward` proves `b <: a`. */
    case Invariant(forward: Derivation[Binder], backward: Derivation[Binder])

    /** Phantom: the parameter is unused, so there is nothing to prove. */
    case Phantom

    /** The variance of the parameter this premise is for. */
    def variance: Variance = this match {
      case Co(_)           => Variance.Covariant
      case Contra(_)       => Variance.Contravariant
      case Invariant(_, _) => Variance.Invariant
      case Phantom         => Variance.Phantom
    }
  }

  /** A closed certificate in prefix order. The rule determines the number of
    * premises, so comparing and hashing two certificates never recurses.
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
      case Nil       => None
      case p :: rest =>
        Some(p match {
          case Derivation.Same               => (Step.Same, rest)
          case Derivation.Apply(prefix, arg) =>
            val children = arg match {
              case Argument.Phantom           => rest
              case Argument.Co(a)             => a :: rest
              case Argument.Contra(a)         => a :: rest
              case Argument.Invariant(lr, rl) => lr :: rl :: rest
            }
            (Step.Apply(arg.variance), prefix :: children)
          case Derivation.ForallLeft(ws, b)  => (Step.ForallLeft(ws), b :: rest)
          case Derivation.ExistsRight(ws, b) =>
            (Step.ExistsRight(ws), b :: rest)
          case Derivation.ForallRight(ns, b) =>
            (Step.ForallRight(ns), b :: rest)
          case Derivation.ExistsLeft(ns, b) => (Step.ExistsLeft(ns), b :: rest)
          case Derivation.LiftForall(p, b)  => (Step.LiftForall(p), b :: rest)
          case Derivation.Rebase(t, b)      => (Step.Rebase(t), b :: rest)
          case Derivation.Trans(m, f, s)    => (Step.Trans(m), f :: s :: rest)
        })
    }

  private def restated(before: Type, after: Type): SubtypeProof =
    if (before == after) Derivation.Same
    else Derivation.Rebase(after, Derivation.Same)

  /** What a proof that one function type is a subtype of another says about a
    * call.
    *
    * `proof` proves `(a1, ..., an) -> r <: (b1, ..., bn) -> s`, where `left` is
    * the first of the two. The result is a proof of `bi <: ai` for each
    * parameter, which is what an argument of type `bi` needs to be bound at
    * `ai`, and a proof of `r <: s` for the result.
    *
    * A rewrite that puts the arguments of a call into the function's body needs
    * these: where the function was used at a wider arrow, the proof for each
    * argument is inside the proof of that widening.
    *
    * None where the proof is not built from the comparison of the two arrows
    * part by part: one that instantiates a forall of the function, for
    * instance.
    */
  def callProofs(
      proof: SubtypeProof,
      left: Type
  ): Option[(List[SubtypeProof], SubtypeProof)] = {
    import Derivation._

    def andThen(
        first: SubtypeProof,
        middle: Type,
        second: SubtypeProof
    ): SubtypeProof =
      (first, second) match {
        case (Same, _) => second
        case (_, Same) => first
        case _         => Trans(middle, first, second)
      }

    // the arguments an Apply proof compares, first to last: each Apply
    // compares one argument, and its prefix the ones before it
    @annotation.tailrec
    def arguments(
        prefix: SubtypeProof,
        acc: NonEmptyList[Argument[Type.Var.Bound]]
    ): Option[NonEmptyList[Argument[Type.Var.Bound]]] =
      prefix match {
        case Apply(before, arg) => arguments(before, arg :: acc)
        case Same               => Some(acc)
        case _                  => None
      }

    def loop(
        p: SubtypeProof,
        left: Type
    ): Option[(List[SubtypeProof], SubtypeProof)] =
      left match {
        case Type.Fun(params, result) =>
          val arity = params.length
          p match {
            case Same                => Some((List.fill(arity)(Same), Same))
            case Apply(prefix, last) =>
              arguments(prefix, NonEmptyList.one(last))
                .filter(_.length <= arity + 1)
                .flatMap { found =>
                  // the last argument of an arrow is its result, and a prefix
                  // that is Same covers the parameters before the first one
                  // that is compared
                  val compared = found.init.traverse {
                    case Argument.Contra(q)        => Some(q)
                    case Argument.Invariant(_, rl) => Some(rl)
                    case _                         => None
                  }
                  val res = found.last match {
                    case Argument.Co(q)            => Some(q)
                    case Argument.Invariant(lr, _) => Some(lr)
                    case _                         => None
                  }
                  (compared, res).mapN { (ps, r) =>
                    (List.fill(arity - ps.length)(Same: SubtypeProof) ::: ps, r)
                  }
                }
            case Trans(middle @ Type.Fun(mids, midResult), first, second)
                if mids.length == arity =>
              (loop(first, left), loop(second, middle)).mapN {
                case ((firstPs, firstRes), (secondPs, secondRes)) =>
                  // bi <: mi <: ai, and r <: mid <: s
                  val ps = mids.toList.zip(firstPs).zip(secondPs).map {
                    case ((mid, f), s) => andThen(s, mid, f)
                  }
                  (ps, andThen(firstRes, midResult, secondRes))
              }
            case Rebase(source @ Type.Fun(sources, sourceResult), body)
                if sources.length == arity =>
              // left is source in another spelling, parameter by parameter
              loop(body, source).map { case (ps, res) =>
                val ps1 = sources.toList.zip(params.toList).zip(ps).map {
                  case ((s, a), q) =>
                    andThen(q, s, restated(s, a))
                }
                (
                  ps1,
                  andThen(restated(result, sourceResult), sourceResult, res)
                )
              }
            case _ => None
          }
        case _ => None
      }

    loop(proof, left)
  }

  // Steps have only concrete, immutable fields. Syntax (including binder
  // spelling) determines the identity of a certificate.
  given structuralHash: Hash[SubtypeProof] with {
    def hash(p: SubtypeProof): Int = MurmurHash3.orderedHash(steps(p))
    def eqv(a: SubtypeProof, b: SubtypeProof): Boolean =
      (a eq b) || steps(a).sameElements(steps(b))
  }

  /** Replaying a proof failed at the judgment `left <: right`: the judgment the
    * proof was given for, or a premise reached by following its rules.
    */
  final case class Failure(left: Type, right: Type, detail: Failure.Detail) {
    def message: String = s"${detail.message} (${left.show} <: ${right.show})"
  }

  object Failure {

    /** Each way a rule can fail to apply to the judgment it was given. */
    enum Detail derives CanEqual {

      /** Same was given and the two types are different. */
      case TypesDisagree

      /** The rule at the head of the proof is not one for types of this shape:
        * ForallLeft where `left` is not a forall, for example.
        */
      case RuleMismatch(rule: Step)

      /** A type the proof supplies, or an endpoint of the judgment, names a
        * type variable that is not in scope or holds an unsolved meta.
        */
      case OutOfScope(tpe: Type)

      /** A type the proof supplies, or an endpoint of the judgment, has no
        * kind.
        */
      case IllKinded(tpe: Type)

      /** A witness has a kind its binder does not accept. */
      case WitnessKind(witness: Type, expected: Kind, found: Kind)

      /** ForallRight or ExistsLeft names a variable twice, or one already in
        * scope.
        */
      case BindersNotFresh(names: NonEmptyList[Type.Var.Bound])

      /** A rule gives `used` witnesses or names for a quantifier that binds
        * only `available` variables.
        */
      case TooManyBinders(used: Int, available: Int)

      /** Apply was given for `left = F[a]` and `right = G[b]`, and `F` and `G`
        * do not take a first argument of one kind and variance. None is a
        * constructor with no kind.
        */
      case ApplicationKinds(leftKind: Option[Kind], rightKind: Option[Kind])

      /** Apply was given for `left = F[a]` and `right = G[b]` with the premise
        * for a `found` parameter, where the parameter is `expected`.
        */
      case ArgumentVariance(expected: Variance, found: Variance)

      /** LiftForall names a path that does not lead to a forall of `right`
        * through covariant parameters.
        */
      case NoCovariantForall(path: NonEmptyList[Int])

      /** Rebase names a source that is not `left` written another way. */
      case NotPrenexEquivalent(source: Type)

      def message: String = this match {
        case TypesDisagree      => "types disagree"
        case RuleMismatch(rule) =>
          s"rule ${rule.productPrefix} does not match the judgment"
        case OutOfScope(tpe) =>
          s"${tpe.show} names an out-of-scope variable or an unsolved meta"
        case IllKinded(tpe)                  => s"${tpe.show} is ill-kinded"
        case WitnessKind(w, expected, found) =>
          s"witness ${w.show} has kind ${Kind.toDoc(found).render(80)}, and its binder needs ${Kind.toDoc(expected).render(80)}"
        case BindersNotFresh(names) =>
          s"opening requires distinct fresh binders: ${names.toList.map(_.name).mkString(", ")}"
        case TooManyBinders(used, available) =>
          s"too many witnesses or binders: $used for $available"
        case ApplicationKinds(l, r) =>
          def show(k: Option[Kind]) =
            k.fold("no kind")(Kind.toDoc(_).render(80))
          s"incompatible application kinds: ${show(l)} and ${show(r)}"
        case ArgumentVariance(expected, found) =>
          s"argument proof disagrees with variance: a $found proof for a $expected parameter"
        case NoCovariantForall(path) =>
          s"path ${path.toList.mkString("[", ", ", "]")} must select a universal in a covariant position"
        case NotPrenexEquivalent(source) =>
          s"source ${source.show} is not weak-prenex equivalent to the operand"
      }
    }
  }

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
    * stored on the application. Only the function operand can have an alias at
    * its head. Its parameters and result can each have a different weak-prenex
    * spelling from the corresponding type at the call site.
    */
  private[bosatsu] def sameArrow(
      fn: Type,
      call: Type,
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Boolean =
    fn.sameAs(call) || ((inspect(fn), call) match {
      case (Type.Fun(ps, r), Type.Fun(args, result)) =>
        def eqv(a: Type, b: Type) =
          a.sameAs(b) || prenexEquivalent(a, b, kindOf, inspect)
        eqv(r, result) && ps.toList.corresponds(args.toList)(eqv)
      case _ => false
    })

  /** The proof of `fn <: call` when eta reduction removes a call that
    * [[sameArrow]] accepts. A Rebase of the whole arrow cannot move a
    * quantifier inside a contravariant parameter. Restate each argument at its
    * parameter type and the return value at the call's result type.
    */
  private[bosatsu] def restateArrow(
      fn: Type,
      call: Type,
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Option[SubtypeProof] = {
    import Derivation._
    (inspect(fn), call) match {
      case (Type.Fun(ps, r), Type.Fun(args, result))
          if sameArrow(fn, call, kindOf, inspect) =>
        val prefix =
          ps.iterator.zip(args.iterator).foldLeft[SubtypeProof](Same) {
            case (proof, (param, arg)) =>
              Apply(proof, Argument.Contra(restated(arg, param)))
          }
        Some(Apply(prefix, Argument.Co(restated(r, result))))
      case _ => None
    }
  }

  /** True when `left` and `right` are one type written with its quantifiers in
    * different places, once aliases are expanded. Each is then a subtype of the
    * other.
    *
    * [[Type.hoistQuantifiersCovariantDeep]] hoists along covariant arguments
    * while respecting existential scopes. Two types are equivalent here when
    * that weak-prenex form of each is the same type.
    *
    * These pairs are equivalent:
    *   - `Int -> forall a. a -> a` and `forall a. Int -> a -> a`
    *   - `Option[forall a. a -> a]` and `forall a. Option[a -> a]`
    *   - `Unit -> exists a. Option[a]` and `exists a. Unit -> Option[a]`
    *
    * These are not:
    *   - `(forall a. a -> a) -> Int` and `forall a. (a -> a) -> Int`: the
    *     forall is in a contravariant position
    *   - `Bool -> exists a. (a, a -> Int)` and
    *     `exists a. Bool -> (a, a -> Int)`: `a` is not covariant in the body,
    *     so each call can hide a type of its own
    *   - `forall a. a -> a` and `Int -> Int`: the first is a subtype of the
    *     second, and it is not the same type
    */
  private[bosatsu] def prenexEquivalent(
      left: Type,
      right: Type,
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Boolean = {
    val expand = Type.rewriteDeep(inspect)
    val l = expand(left)
    val r = expand(right)
    l.sameAs(r) ||
    Type
      .hoistQuantifiersCovariantDeep(l, kindOf)
      .sameAs(Type.hoistQuantifiersCovariantDeep(r, kindOf))
  }

  /** Try to prove `left <: right` by choosing witnesses alone: types for the
    * leading universals of left, for the leading existentials of right, or for
    * both, that make the two bodies the same type. The matcher can choose a
    * quantified witness, which a meta in inference cannot hold.
    *
    * None means no such choice exists, and the other rules can still prove the
    * judgment: `(exists a. a) -> Int <: Int -> Int` compares
    * `Int <: exists a. a` inside the argument.
    *
    * Nothing here knows the kinds of constructors, so the witnesses come back
    * unchecked, with the instantiation that chose them. Inference validates
    * them (Infer.validateSubs), and replaying the proof checks them too.
    */
  private[bosatsu] def exact(
      left: Type,
      right: Type
  ): Option[(Type.Instantiation, Derivation[Nothing])] = {
    import Derivation._

    // A binder its body doesn't use needs no witness, and there may be no
    // closed type of its kind to give it: the matcher solves only a binder
    // that occurs. So match the binders that occur, and prove the judgment
    // between the types without the others, which are the same types:
    // Rebase from left, and Trans to right.
    def used(
        binders: List[(Type.Var.Bound, Kind)],
        body: Type
    ): List[(Type.Var.Bound, Kind)] = {
      val free = Type.freeBoundTyVars(body :: Nil).toSet
      binders.filter { case (b, _) => free(b) }
    }

    def attempt(
        from: Type,
        allForalls: List[(Type.Var.Bound, Kind)],
        to: Type,
        allExists: List[(Type.Var.Bound, Kind)]
    ): Option[(Type.Instantiation, Derivation[Nothing])] = {
      val foralls = used(allForalls, from)
      val exists = used(allExists, to)
      if (foralls.isEmpty && exists.isEmpty) None
      else
        Type
          .instantiate(foralls.toMap, from, exists.toMap, to, Map.empty)
          .flatMap { inst =>
            for {
              ws <- foralls.traverse { case (b, _) =>
                inst.subs.get(b).map(_._2)
              }
              es <- exists.traverse { case (b, _) =>
                inst.toSubs.get(b).map(_._2)
              }
              if Type
                .substituteVar(
                  from,
                  foralls.iterator.map(_._1: Type.Var).zip(ws.iterator).toMap
                )
                .sameAs(
                  Type.substituteVar(
                    to,
                    exists.iterator.map(_._1: Type.Var).zip(es.iterator).toMap
                  )
                )
            } yield {
              // Existential witnesses are chosen after forall instantiation.
              val pack = NonEmptyList
                .fromList(es)
                .fold[Derivation[Nothing]](Same)(ExistsRight(_, Same))
              val proof =
                NonEmptyList.fromList(ws).fold(pack)(ForallLeft(_, pack))
              val toRight =
                if (exists.length == allExists.length) proof
                else Trans(Type.exists(exists, to), proof, Same)
              val fromLeft =
                if (foralls.length == allForalls.length) toRight
                else Rebase(Type.forAll(foralls, from), toRight)
              (inst, fromLeft)
            }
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

  /** Stand-ins for the free type variables of `types`, and the way back, for
    * the matcher ([[Type.instantiate]]) and nothing else.
    *
    * In a finished tree a free type variable is one in scope, and it is the
    * same type on both sides of a judgment. The matcher compares a free bound
    * variable only when it is given that variable's kind, which a tree does not
    * carry. A skolem needs none: the matcher compares one only for identity,
    * never reads its kind, and checks the kind of no solution it returns.
    *
    * So `Kind.Type` below is a placeholder and not a claim about the variable.
    * That is harmless only because no stand-in leaves this file: both callers
    * map the stand-ins back before they return. What they return is unchecked
    * for kinds either way, and replaying the proof built from it checks every
    * witness against the real scope.
    */
  private def rigid(
      types: List[Type]
  ): (Map[Type.Var, Type], Map[Type.Var, Type]) = {
    val pairs =
      Type.freeBoundTyVars(types).distinct.zipWithIndex.map { case (b, idx) =>
        (b, Type.Var.Skolem(b.name, Kind.Type, existential = false, -1L - idx))
      }
    (
      pairs.iterator.map { case (b, sk) =>
        (b: Type.Var) -> (Type.TyVar(sk): Type)
      }.toMap,
      pairs.iterator.map { case (b, sk) =>
        (sk: Type.Var) -> (Type.TyVar(b): Type)
      }.toMap
    )
  }

  /** [[exact]] for the two types of a judgment in a finished tree, where a free
    * type variable is a fixed type that is in scope.
    */
  private[bosatsu] def exactInScope(
      left: Type,
      right: Type
  ): Option[SubtypeProof] = {
    val (freeze, thaw) = rigid(left :: right :: Nil)
    exact(Type.substituteVar(left, freeze), Type.substituteVar(right, freeze))
      .map { case (_, proof) =>
        substituteWitnesses(proof, thaw)
      }
  }

  /** A proof of `left <: right` built without inference, by comparing the two
    * types part by part.
    *
    * Where one is an exact instance of the other ([[exactInScope]]) that is the
    * proof. Otherwise a forall on the right or an existential on the left is
    * opened at new names, and two applications are compared argument by
    * argument, each in the direction its variance gives. So this finds
    * `Two[forall a. a -> a, Int] <: Two[Int -> Int, Int]` and
    * `Int -> Int <: (forall a. a) -> Int`, where the instance is under a type
    * argument, and exactInScope alone finds neither.
    *
    * It guesses nothing. A quantifier is instantiated only where the other
    * type, at that place, says how: `forall a. (a, forall b. b -> b)` is not
    * found to be a `(Int, Int -> Int)`, since no instance of the outer forall
    * is exactly that type. So None means only that this did not find a proof. A
    * proof it does find is a candidate, to be replayed by a Checker like any
    * other.
    *
    * `scope` holds the type variables in scope and `kindIn` the kinds of types
    * under a scope, as [[Checker.kindIn]] gives them. Both types have their
    * aliases expanded.
    */
  private[bosatsu] def structural(
      left: Type,
      right: Type,
      scope: Map[Type.Var.Bound, Kind],
      kindIn: Map[Type.Var.Bound, Kind] => Type => Option[Kind]
  ): Option[SubtypeProof] = {
    import Derivation._
    type Scope = Map[Type.Var.Bound, Kind]

    def opened(
        vars: NonEmptyList[(Type.Var.Bound, Kind)],
        body: Type,
        other: Type,
        scope: Scope
    ): (NonEmptyList[Type.Var.Bound], Type, Scope) = {
      val taken = scope.keySet ++ Type.freeBoundTyVars(
        body :: other :: Nil
      ) ++ Type.tyVarBinders(body :: other :: Nil)
      val names =
        Iterator.from(0).map(i => Type.Var.Bound(s"$$part$i")).filterNot(taken)
      val fresh = vars.map { case (_, k) => (names.next(), k) }
      (
        fresh.map(_._1),
        substitute(vars, body, fresh.map { case (n, _) => Type.TyVar(n) }),
        scope ++ fresh.toList
      )
    }

    def loop(l: Type, r: Type, scope: Scope): Option[SubtypeProof] =
      if (l.sameAs(r)) Some(Same)
      else
        exactInScope(l, r).orElse {
          (l, r) match {
            case (_, Type.ForAll(vars, body)) =>
              val (names, in, inner) = opened(vars, body, l, scope)
              loop(l, in, inner).map(ForallRight(names, _))
            case (Type.Exists(vars, body), _) =>
              val (names, in, inner) = opened(vars, body, r, scope)
              loop(in, r, inner).map(ExistsLeft(names, _))
            case (Type.TyApply(lf, la), Type.TyApply(rf, ra)) =>
              val kindOf = kindIn(scope)
              (kindOf(lf), kindOf(rf)) match {
                case (Some(Kind.Cons(lk, _)), Some(Kind.Cons(rk, _)))
                    if lk.variance == rk.variance && lk.kind == rk.kind =>
                  loop(lf, rf, scope).flatMap { prefix =>
                    val argument: Option[Argument[Type.Var.Bound]] =
                      rk.variance match {
                        case Variance.Covariant =>
                          loop(la, ra, scope).map(Argument.Co(_))
                        case Variance.Contravariant =>
                          loop(ra, la, scope).map(Argument.Contra(_))
                        case Variance.Invariant =>
                          (loop(la, ra, scope), loop(ra, la, scope)).mapN(
                            Argument.Invariant(_, _)
                          )
                        case Variance.Phantom => Some(Argument.Phantom)
                      }
                    argument.map(Apply(prefix, _))
                  }
                case _ => None
              }
            case _ => None
          }
        }

    loop(left, right, scope)
  }

  /** The types that, put for `vars` in `from`, make it the same type as `to`,
    * in the order of `vars`: [[Type.instantiate]] for types in a finished tree,
    * where every other free type variable is a fixed type that is in scope.
    * None when some variable has no such type. The kinds of the solutions are
    * not checked here.
    */
  private[rankn] def solveInScope(
      vars: List[(Type.Var.Bound, Kind)],
      from: Type,
      to: Type
  ): Option[List[Type]] = {
    val (freeze, thaw) = rigid(from :: to :: Nil)
    val solving = vars.iterator.map(_._1: Type.Var).toSet
    for {
      inst <- Type.instantiate(
        vars.toMap,
        Type.substituteVar(from, freeze -- solving),
        Map.empty,
        Type.substituteVar(to, freeze),
        Map.empty
      )
      solved <- vars.traverse { case (b, _) =>
        inst.subs.get(b).map(s => Type.substituteVar(s._2, thaw))
      }
    } yield solved
  }

  /** Traverse the types carried by a derivation with the applicative effect of
    * `witness`. At a proof binder, `bind` chooses its new names and the scope
    * visible in that premise. Sibling premises retain the parent scope.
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
          case Argument.Co(child) =>
            loop(child, scope).map(_.map(Argument.Co(_)))
          case Argument.Contra(child) =>
            loop(child, scope).map(_.map(Argument.Contra(_)))
          case Argument.Invariant(lr, rl) =>
            (loop(lr, scope), loop(rl, scope)).mapN((l, r) =>
              (l, r).mapN(Argument.Invariant(_, _))
            )
          case Argument.Phantom =>
            Eval.now(Applicative[F].pure(Argument.Phantom))
        }

      p match {
        case Same               => Eval.now(Applicative[F].pure(Same))
        case Apply(prefix, arg) =>
          (loop(prefix, scope), argument(arg)).mapN((p, a) =>
            (p, a).mapN(Apply(_, _))
          )
        case ForallLeft(types, child) =>
          withWitnesses(types, child)(ForallLeft(_, _))
        case ExistsRight(types, child) =>
          withWitnesses(types, child)(ExistsRight(_, _))
        case ForallRight(names, child) => under(names, child)(ForallRight(_, _))
        case ExistsLeft(names, child)  => under(names, child)(ExistsLeft(_, _))
        case LiftForall(path, child)   =>
          loop(child, scope).map(_.map(LiftForall(path, _)))
        case Rebase(source, child) =>
          loop(child, scope).map(rest =>
            (witness(source, scope), rest).mapN(Rebase(_, _))
          )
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
    transform(proof, Set.empty[Type.Var.Bound])(
      fn,
      (names, scope) => (names, scope ++ names.iterator)
    )

  /** Each witness type with the names the proof binds around it, in the order
    * traverseWitnesses visits them. Type traversals of a tree call this for
    * every annotation, so it reads the proof without rebuilding it.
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
                case Argument.Invariant(lr, rl) =>
                  (lr, scope) :: (rl, scope) :: rest
                case Argument.Phantom => rest
              }
              loop((prefix, scope) :: children, found)
            case ForallLeft(types, child) =>
              loop(
                (child, scope) :: rest,
                types.foldLeft(found)((acc, t) => (t, scope) :: acc)
              )
            case ExistsRight(types, child) =>
              loop(
                (child, scope) :: rest,
                types.foldLeft(found)((acc, t) => (t, scope) :: acc)
              )
            case ForallRight(names, child) =>
              loop((child, scope ++ names.iterator) :: rest, found)
            case ExistsLeft(names, child) =>
              loop((child, scope ++ names.iterator) :: rest, found)
            case LiftForall(_, child)  => loop((child, scope) :: rest, found)
            case Rebase(source, child) =>
              loop((child, scope) :: rest, (source, scope) :: found)
            case Trans(middle, first, second) =>
              loop(
                (first, scope) :: (second, scope) :: rest,
                (middle, scope) :: found
              )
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
      // A new name has to differ from every name the proof uses: the ones
      // free in its types, and all its binders. A binder with no witness
      // under it is in no witness's scope, and still must not be reused.
      val inTypes = witnesses(proof).flatMap { case (tpe, _) =>
        Type.freeBoundTyVars(tpe :: Nil)
      }
      val binders = steps(proof).flatMap {
        case Step.ForallRight(names) => names.toList
        case Step.ExistsLeft(names)  => names.toList
        case _                       => Nil
      }
      freshNames(avoid ++ inTypes ++ binders)
    }
    transform[Id, Type.Var.Bound, Type.Var.Bound, Map[Type.Var, Type]](
      proof,
      env
    )(
      Type.substituteVar(_, _),
      (names, scope) => {
        val renamed = names.map(n => if (avoid(n)) fresh.next() else n)
        val inner = names.iterator.zip(renamed.iterator).foldLeft(scope) {
          case (s, (old, name)) =>
            if (old === name) s - old
            else s.updated(old, Type.TyVar(name))
        }
        (renamed, inner)
      }
    )
  }

  private def freshNames(avoid: Set[Type.Var.Bound]): Iterator[Type.Var.Bound] =
    Iterator.from(0).map(i => Type.Var.Bound(s"$$proof$i")).filterNot(avoid)

  /** Resolve solver references before renaming rigid variables. The map at each
    * witness contains exactly the surrounding proof binders.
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
      (tpe, inner) =>
        zonk(tpe).flatMap(t => check(Type.substituteVar(t, inner))),
      (skolems, inner) => {
        val names = skolems.map(_ => fresh.next())
        val renamed =
          inner ++ skolems.iterator.zip(names.iterator).map { case (sk, name) =>
            (sk: Type.Var) -> Type.TyVar(name)
          }
        (names, renamed)
      }
    )
  }

  /** Shared by the certificates of a validation run. */
  /** The kind of a type a proof puts for a quantified variable, or None where
    * it cannot be put for one.
    *
    * The kind fold gives a quantifier the kind of its body, so
    * `forall c. Iso[c]` passes for a type of kind `* -> *`. Putting it for `f`
    * in `exists a. f[a]` applies it under its own binder and spells
    * `forall c. exists a. Iso[c, a]`, where the instance that is meant is
    * `exists a. forall c. Iso[c, a]`. The first is a weaker type, so a proof
    * that went through it would not be about the judgment it claims. A witness
    * that is itself quantified therefore has to be a type of values, of kind
    * Type.
    */
  private def witnessKind(
      tpe: Type,
      kindOf: Type => Option[Kind]
  ): Option[Kind] =
    kindOf(tpe).filter { kind =>
      tpe match {
        case _: (Type.ForAll | Type.Exists) => kind == Kind.Type
        case _                              => true
      }
    }

  final class Checker(env: TypeEnv[Kind.Arg]) {
    private lazy val kinds = Type.builtInKinds ++ env.toKindMap

    // Each enclosing scope gets one fold. Type.foldKinds memoizes each type
    // together with the binders introduced inside it, across calls to the fold.
    private val kindCache = mutable.Map.empty[Scope, Type => Option[Kind]]
    private[bosatsu] def kindIn(scope: Scope): Type => Option[Kind] =
      kindCache.getOrElseUpdate(
        scope,
        Type.foldKinds[Option[Kind]](
          Some(_),
          scope.get,
          tc => kinds.get(tc.tpe.toDefined)
        ) { (_, fn, arg) =>
          (fn, arg).flatMapN((f, a) =>
            Kind.validApply[Unit](f, a, ())(_ => ()).toOption
          )
        }
      )

    /** The kind of `tpe` as a witness under `scope` (see witnessKind in the
      * companion): None for a quantified type of a higher kind.
      */
    private[bosatsu] def witnessKind(tpe: Type, scope: Scope): Option[Kind] =
      SubtypeProof.witnessKind(tpe, kindIn(scope))

    def validate(
        proof: SubtypeProof,
        left: Type,
        right: Type,
        scope: Scope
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
        case _                 => false
      }

    def loop(
        proof: SubtypeProof,
        left: Type,
        right: Type,
        scope: Scope
    ): Eval[Result] = Eval.defer {
      // Follow the quantifiers in the order Infer used. Expanding below an
      // existential can move a forall in an alias outside that existential.
      val l = env.normalizeAliasHead(left)
      val r = env.normalizeAliasHead(right)
      def fail(detail: Failure.Detail): Eval[Result] =
        Eval.now(Left(Failure(l, r, detail)))
      // why a type the proof supplies cannot be used here, if it cannot
      def illFormed(tpe: Type): Option[Failure.Detail] =
        if (!closed(tpe, scope)) Some(Failure.Detail.OutOfScope(tpe))
        else if (kindOf(tpe).isEmpty) Some(Failure.Detail.IllKinded(tpe))
        else None
      lazy val kindOf = kindIn(scope)

      def instantiate(
          vars: Binders,
          types: NonEmptyList[Type]
      )(next: NonEmptyList[Type] => Eval[Result]): Eval[Result] =
        vars.iterator
          .zip(types.iterator)
          .flatMap { case ((_, expected), tpe) =>
            illFormed(tpe)
              .orElse(
                Option.when(witnessKind(tpe, kindOf).isEmpty)(
                  Failure.Detail.IllKinded(tpe)
                )
              )
              .orElse(kindOf(tpe).collect {
                case found if !Kind.leftSubsumesRight(expected, found) =>
                  Failure.Detail.WitnessKind(tpe, expected, found)
              })
          }
          .nextOption() match {
          case Some(detail) => fail(detail)
          case None         => next(types)
        }

      def open(
          vars: Binders,
          names: NonEmptyList[Type.Var.Bound]
      )(next: (NonEmptyList[Type], Scope) => Eval[Result]): Eval[Result] = {
        val set = names.iterator.toSet
        if (names.length != set.size || set.exists(scope.contains))
          fail(Failure.Detail.BindersNotFresh(names))
        else
          next(
            names.map(Type.TyVar(_)),
            scope ++ names.iterator.zip(vars.iterator.map(_._2))
          )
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
        NonEmptyList.fromList(chosen).filter(_.length == items.length) match {
          case Some(used) => next(used, quantify(remaining, body))
          case None       =>
            fail(Failure.Detail.TooManyBinders(items.length, vars.length))
        }
      }

      (proof, l, r) match {
        case (Same, _, _) =>
          val expand = Type.rewriteDeep(env.normalizeAliasHead)
          if (l.sameAs(r) || expand(l).sameAs(expand(r))) pass
          else fail(Failure.Detail.TypesDisagree)

        case (Apply(prefix, arg), Type.TyApply(lf, la), Type.TyApply(rf, ra)) =>
          (kindOf(lf), kindOf(rf)) match {
            case (Some(Kind.Cons(lk, _)), Some(Kind.Cons(rk, _)))
                if lk.variance == rk.variance && lk.kind == rk.kind =>
              loop(prefix, lf, rf, scope).flatMap {
                case failure @ Left(_) => Eval.now(failure)
                case Right(())         =>
                  (rk.variance, arg) match {
                    case (Variance.Covariant, Argument.Co(child)) =>
                      loop(child, la, ra, scope)
                    case (Variance.Contravariant, Argument.Contra(child)) =>
                      loop(child, ra, la, scope)
                    // A metasolved constructor can have a more permissive
                    // variance than the invariant kind it was checked against.
                    case (_, Argument.Invariant(lr, rl)) =>
                      loop(lr, la, ra, scope).flatMap {
                        case Right(()) => loop(rl, ra, la, scope)
                        case failure   => Eval.now(failure)
                      }
                    case (Variance.Phantom, Argument.Phantom) => pass
                    // The same for a phantom parameter: a variable of kind
                    // +* -> * or -* -> * can stand for a phantom constructor,
                    // as Ph for f in f[a]. A proof built against the
                    // variable's kind relates the arguments, which is more
                    // than a phantom parameter needs, so its premise is
                    // checked and suffices.
                    case (Variance.Phantom, Argument.Co(child)) =>
                      loop(child, la, ra, scope)
                    case (Variance.Phantom, Argument.Contra(child)) =>
                      loop(child, ra, la, scope)
                    // l and r of the failure are the two applications
                    case _ =>
                      fail(
                        Failure.Detail
                          .ArgumentVariance(rk.variance, arg.variance)
                      )
                  }
              }
            case (lk, rk) => fail(Failure.Detail.ApplicationKinds(lk, rk))
          }

        case (ForallLeft(ws, child), Type.ForAll(vars, body), _) =>
          prefix(vars, ws, body, Type.forAll) { (vs, in) =>
            instantiate(vs, ws)(ts =>
              loop(child, substitute(vs, in, ts), r, scope)
            )
          }
        case (ExistsRight(ws, child), _, Type.Exists(vars, body)) =>
          prefix(vars, ws, body, Type.exists) { (vs, in) =>
            instantiate(vs, ws)(ts =>
              loop(child, l, substitute(vs, in, ts), scope)
            )
          }
        case (ForallRight(ns, child), _, Type.ForAll(vars, body)) =>
          prefix(vars, ns, body, Type.forAll) { (vs, in) =>
            open(vs, ns)((ts, inner) =>
              loop(child, l, substitute(vs, in, ts), inner)
            )
          }
        case (ExistsLeft(ns, child), Type.Exists(vars, body), _) =>
          prefix(vars, ns, body, Type.exists) { (vs, in) =>
            open(vs, ns)((ts, inner) =>
              loop(child, substitute(vs, in, ts), r, inner)
            )
          }
        case (LiftForall(path, child), _, _) =>
          Type.liftForall(r, path, kindOf, env.normalizeAliasHead) match {
            case Some(lifted) => loop(child, l, lifted, scope)
            case None         => fail(Failure.Detail.NoCovariantForall(path))
          }
        case (Rebase(source, child), _, _) =>
          illFormed(source) match {
            case Some(detail) => fail(detail)
            case None         =>
              if (prenexEquivalent(l, source, kindOf, env.normalizeAliasHead))
                loop(child, source, r, scope)
              else fail(Failure.Detail.NotPrenexEquivalent(source))
          }
        case (Trans(middle, first, second), _, _) =>
          illFormed(middle) match {
            case Some(detail) => fail(detail)
            case None         =>
              loop(first, l, middle, scope).flatMap {
                case Right(()) => loop(second, middle, r, scope)
                case failure   => Eval.now(failure)
              }
          }

        case _ => fail(Failure.Detail.RuleMismatch(steps(proof).next()))
      }
    }

    val kindOf = kindIn(scope)
    (from :: to :: Nil)
      .find(!closed(_, scope))
      .map(Failure.Detail.OutOfScope(_))
      .orElse(
        (from :: to :: Nil)
          .find(kindOf(_).isEmpty)
          .map(Failure.Detail.IllKinded(_))
      ) match {
      case Some(detail) => Left(Failure(from, to, detail))
      case None         => loop(proof, from, to, scope).value
    }
  }
}
