package dev.bosatsu.rankn

import cats.data.NonEmptyList
import dev.bosatsu.{Kind, Variance}
import scala.util.Random

/** Pairs of types whose relation is known before inference is asked: one a
  * subtype of the other, or the two equal, by the way the pair is built.
  *
  * A pair starts from any type FullTypeGen can make, so every kind and every
  * arrangement of quantifiers can occur. The other type comes from steps that
  * each go up, go down or stay, and each is an instance of a rule of
  * SubtypeProof.Checker:
  *
  *   - up: instantiate a forall at the root with any types of kinds that fit
  *     its binders (ForallLeft); replace occurrences of a subterm with a new
  *     variable and bind it with exists (ExistsRight, the subterm being the
  *     witness); bind a new forall around a type above this one (ForallRight);
  *     or `exists x. x`, which every type of kind `*` is a witness for.
  *   - down: the mirror of each: give an exists at the root its witnesses,
  *     abstract a subterm under a forall, bind a new exists around a type below
  *     this one (ExistsLeft), or `forall x. x`.
  *   - stay: add a binder nothing uses, reorder the binders of a block (both
  *     Same, since normalizing undoes them), or move the quantifiers that can
  *     move out of covariant arguments (Rebase).
  *   - through an application (Apply): a covariant argument goes the same way,
  *     a contravariant one the other way, an invariant one stays, and a phantom
  *     one becomes any type of its kind.
  *   - under a quantifier: its body goes the same way (ForallRight then
  *     ForallLeft at the same names, or ExistsLeft then ExistsRight).
  *
  * No proof is built here. The claim is checked against the counter-models
  * instead (KnownPairsTest): a pair built this way that a model refutes is a
  * bug in this class, in the model, or in a rule.
  *
  * A candidate is a pair that may not hold: a subtype pair turned around, two
  * unrelated types, or a pair with one side mutated. It is known to be false
  * only once a counter-model refutes it.
  */
final class KnownPairs(rnd: Random, gen: FullTypeGen) {
  import KnownPairs._
  import SubtypeJudgmentGen.{
    abstractable,
    countOccurrences,
    kindOf,
    params,
    replace
  }

  private def conKinds: Map[Type.TyConst, Kind] =
    gen.constructors.iterator.map(c => (c.tpe, c.kind)).toMap

  private def one[A](as: IndexedSeq[A]): A = as(rnd.nextInt(as.length))

  private def chance(p: Double): Boolean = rnd.nextDouble() < p

  private def choose[A](options: Vector[(Int, A)]): A = {
    val total = options.iterator.map(_._1).sum
    var pick = rnd.nextInt(total)
    options.find { case (w, _) => pick -= w; pick < 0 } match {
      case Some((_, a)) => a
      case None         => options.last._2
    }
  }

  /** `t` as a head with the parameters of the arguments it has. */
  private def applied(
      t: Type,
      scope: Scope
  ): Option[(Type, List[Type], List[Kind.Arg])] =
    t match {
      case ta: Type.TyApply =>
        val (head, args) = Type.unapplyAll(ta)
        kindOf(head, conKinds, scope.toMap)
          .map(params)
          .filter(_.length >= args.length)
          .map(ps => (head, args, ps.take(args.length)))
      case _ => None
    }

  // any types of kinds that fit the binders, put for them
  private def instantiate(
      scope: Scope,
      vars: NonEmptyList[(Type.Var.Bound, Kind)],
      in: Type
  ): Type = {
    val ws = vars.map { case (_, k) =>
      gen.genType(scope, gen.genSubKind(k), rnd.nextInt(3))
    }
    SubtypeProof.substitute(vars, in, ws)
  }

  // some occurrences of a subterm replaced by a new variable, which the
  // quantifier binds at the subterm's own kind: a wider kind need not fit
  // where the subterm was
  private def abstracted(scope: Scope, t: Type, existential: Boolean): Type = {
    val candidates = abstractable(t, conKinds, scope.toMap, Set.empty)
    if (candidates.isEmpty) t
    else {
      val (target, k) = one(candidates)
      val n = countOccurrences(t, target)
      val chosen = (0 until n).filter(_ => chance(0.6)).toSet match {
        case s if s.isEmpty => Set(rnd.nextInt(n))
        case s              => s
      }
      val v = gen.fresh()
      val body = replace(t, target, Type.TyVar(v), chosen)
      val vars = NonEmptyList.one((v, k))
      if (existential) Type.exists(vars, body) else Type.forAll(vars, body)
    }
  }

  private def argument(
      scope: Scope,
      arg: Type,
      param: Kind.Arg,
      dir: Dir,
      fuel: Int
  ): Type =
    param.variance match {
      case Variance.Covariant     => step(scope, arg, param.kind, dir, fuel)
      case Variance.Contravariant =>
        step(scope, arg, param.kind, dir.flip, fuel)
      case Variance.Invariant => step(scope, arg, param.kind, Dir.Same, fuel)
      case Variance.Phantom   => gen.genType(scope, param.kind, rnd.nextInt(3))
    }

  private def binder(): NonEmptyList[(Type.Var.Bound, Kind)] =
    NonEmptyList.one((gen.fresh(), gen.genKind()))

  /** A type of kind `kind` that is above `t` (Up), below it (Down) or equal to
    * it (Same), in at most `fuel` steps.
    */
  def step(scope: Scope, t: Type, kind: Kind, dir: Dir, fuel: Int): Type =
    if (fuel <= 0) t
    else {
      val options = Vector.newBuilder[(Int, () => Type)]
      options += ((1, () => t))
      applied(t, scope).foreach { case (head, args, ps) =>
        options += ((
          5,
          () => {
            val always = rnd.nextInt(args.length)
            val args1 = args.zip(ps).zipWithIndex.map { case ((a, p), i) =>
              if (i == always || chance(0.3))
                argument(scope, a, p, dir, fuel - 1)
              else a
            }
            Type.applyAll(head, args1)
          }
        ))
      }
      // a type of a higher kind has no quantifier, so the rest is for `*`
      if (kind.isType) {
        t match {
          case Type.ForAll(vars, in) =>
            options += ((
              3,
              () =>
                Type.forAll(
                  vars,
                  step(scope ++ vars.toList, in, kind, dir, fuel - 1)
                )
            ))
            if (dir == Dir.Up)
              options += ((
                4,
                () =>
                  step(scope, instantiate(scope, vars, in), kind, dir, fuel - 1)
              ))
          case Type.Exists(vars, in) =>
            options += ((
              3,
              () =>
                Type.exists(
                  vars,
                  step(scope ++ vars.toList, in, kind, dir, fuel - 1)
                )
            ))
            if (dir == Dir.Down)
              options += ((
                4,
                () =>
                  step(scope, instantiate(scope, vars, in), kind, dir, fuel - 1)
              ))
          case _ => ()
        }
        dir match {
          case Dir.Up =>
            options += ((1, () => bound(existential = true)))
            options += ((
              2,
              () =>
                abstracted(
                  scope,
                  step(scope, t, kind, dir, fuel - 1),
                  existential = true
                )
            ))
            options += ((
              2,
              () => {
                val vars = binder()
                Type.forAll(
                  vars,
                  step(scope ++ vars.toList, t, kind, dir, fuel - 1)
                )
              }
            ))
          case Dir.Down =>
            options += ((1, () => bound(existential = false)))
            options += ((
              2,
              () =>
                abstracted(
                  scope,
                  step(scope, t, kind, dir, fuel - 1),
                  existential = false
                )
            ))
            options += ((
              2,
              () => {
                val vars = binder()
                Type.exists(
                  vars,
                  step(scope ++ vars.toList, t, kind, dir, fuel - 1)
                )
              }
            ))
          case Dir.Same =>
            options += ((
              2,
              () => {
                val inner = step(scope, t, kind, dir, fuel - 1)
                if (chance(0.5)) Type.forAll(binder(), inner)
                else Type.exists(binder(), inner)
              }
            ))
            options += ((
              2,
              () =>
                t match {
                  case Type.ForAll(vars, in) => Type.forAll(shuffled(vars), in)
                  case Type.Exists(vars, in) => Type.exists(shuffled(vars), in)
                  case _                     => t
                }
            ))
            options += ((
              2,
              () => {
                val kinds = conKinds
                val vars = scope.toMap
                val hoisted =
                  Type.hoistQuantifiersCovariantDeep(t, kindOf(_, kinds, vars))
                // Under an existential it can't move a forall past, the
                // hoist can leave the forall around a partial application:
                // `exists y. F[G[forall a. T]]` to `exists y. F[forall a. G[T]]`.
                // That is no type of the language, so keep `t` then.
                if (quantifiesTypes(hoisted, kinds, vars)) hoisted else t
              }
            ))
        }
      }
      choose(options.result())()
    }

  // every quantifier in `t` has a body of kind `*`
  private def quantifiesTypes(
      t: Type,
      kinds: Map[Type.TyConst, Kind],
      vars: Map[Type.Var.Bound, Kind]
  ): Boolean =
    t match {
      case Type.ForAll(vs, in) =>
        val inner = vars ++ vs.toList
        kindOf(in, kinds, inner)
          .exists(_.isType) && quantifiesTypes(in, kinds, inner)
      case Type.Exists(vs, in) =>
        val inner = vars ++ vs.toList
        kindOf(in, kinds, inner)
          .exists(_.isType) && quantifiesTypes(in, kinds, inner)
      case Type.TyApply(on, arg) =>
        quantifiesTypes(on, kinds, vars) && quantifiesTypes(arg, kinds, vars)
      case _ => true
    }

  // `exists x. x`, which is above every type of kind `*`, and
  // `forall x. x`, which is below every one
  private def bound(existential: Boolean): Type = {
    val v = gen.fresh()
    val vars = NonEmptyList.one((v, Kind.Type: Kind))
    if (existential) Type.exists(vars, Type.TyVar(v))
    else Type.forAll(vars, Type.TyVar(v))
  }

  private def shuffled[A](as: NonEmptyList[A]): NonEmptyList[A] =
    NonEmptyList.fromList(rnd.shuffle(as.toList)) match {
      case Some(nel) => nel
      case None      => as
    }

  /** A pair that holds by construction, over a scope of `scopeSize` rigid
    * variables of any kinds. A step can leave a type as it was, so a pair whose
    * two sides are the same type is made again a few times: most pairs should
    * say something.
    */
  def pair(scopeSize: Int, size: Int, fuel: Int): Pair = {
    def attempt(): Pair = {
      val scope = gen.genScope(scopeSize)
      val seed = gen.genType(scope, Kind.Type, size)
      rnd.nextInt(3) match {
        case 0 =>
          Pair(
            scope,
            seed,
            step(scope, seed, Kind.Type, Dir.Up, fuel),
            Relation.Sub,
            "up"
          )
        case 1 =>
          Pair(
            scope,
            step(scope, seed, Kind.Type, Dir.Down, fuel),
            seed,
            Relation.Sub,
            "down"
          )
        case _ =>
          Pair(
            scope,
            seed,
            step(scope, seed, Kind.Type, Dir.Same, fuel),
            Relation.Equal,
            "same"
          )
      }
    }
    Iterator
      .continually(attempt())
      .take(4)
      .find(p => !(p.left == p.right))
      .getOrElse(attempt())
  }

  /** Every type made from `t` by moving one quantifier one place: out of an
    * argument of an application of kind `*` to around the application, or past
    * the quantifier of the other kind that it is directly under or over.
    *
    * These are the near misses. Moving a forall out of a covariant argument
    * gives the same type and out of any other argument does not; an exists
    * moves out only when its variable is covariant in its body; and
    * `exists b. forall a. T` is below `forall a. exists b. T` and not above it.
    * Which way each result is related to `t`, if either, is for the
    * counter-models to say.
    */
  def moved(t: Type, scope: Scope): List[Type] = {
    def loop(t: Type, vars: Map[Type.Var.Bound, Kind]): List[Type] =
      t match {
        case ta: Type.TyApply =>
          val (head, args) = Type.unapplyAll(ta)
          val whole = kindOf(head, conKinds, vars).exists(k =>
            params(k).length == args.length
          )
          val out =
            if (!whole) Nil
            else
              args.zipWithIndex.collect {
                case (Type.ForAll(vs, in), i) =>
                  Type.forAll(vs, Type.applyAll(head, args.updated(i, in)))
                case (Type.Exists(vs, in), i) =>
                  Type.exists(vs, Type.applyAll(head, args.updated(i, in)))
              }
          val inside = args.zipWithIndex.flatMap { case (a, i) =>
            loop(a, vars).map(a1 => Type.applyAll(head, args.updated(i, a1)))
          }
          out ::: inside
        case Type.ForAll(vs, in) =>
          val swapped = in match {
            case Type.Exists(ws, body) =>
              Type.exists(ws, Type.forAll(vs, body)) :: Nil
            case _ => Nil
          }
          swapped ::: loop(in, vars ++ vs.toList).map(Type.forAll(vs, _))
        case Type.Exists(vs, in) =>
          val swapped = in match {
            case Type.ForAll(ws, body) =>
              Type.forAll(ws, Type.exists(vs, body)) :: Nil
            case _ => Nil
          }
          swapped ::: loop(in, vars ++ vs.toList).map(Type.exists(vs, _))
        case _ => Nil
      }
    loop(t, scope.toMap)
  }

  /** Pairs that may not hold, made from one that does: it turned around, its
    * left side against an unrelated type, one of its sides mutated
    * (SubtypeJudgmentGen.mutate), and a side against itself with one quantifier
    * moved (moved), in both directions.
    */
  def candidates(p: Pair, size: Int): List[Pair] = {
    val reversed = p.relation match {
      case Relation.Sub =>
        Pair(p.scope, p.right, p.left, Relation.Unknown, "reversed") :: Nil
      case Relation.Equal | Relation.Unknown => Nil
    }
    val unrelated = Pair(
      p.scope,
      p.left,
      gen.genType(p.scope, Kind.Type, size),
      Relation.Unknown,
      "unrelated"
    )
    val judgment = SubtypeJudgmentGen.Judgment(
      p.scope,
      p.left,
      p.right,
      SubtypeProof.Derivation.Same,
      Set.empty
    )
    val mutant =
      SubtypeJudgmentGen.mutate(rnd, judgment, gen.constructors).map {
        case (name, l, r) =>
          Pair(p.scope, l, r, Relation.Unknown, name)
      }
    val side = if (rnd.nextBoolean()) p.left else p.right
    val near = rnd.shuffle(moved(side, p.scope)).take(2).flatMap { m =>
      Pair(p.scope, side, m, Relation.Unknown, "moved") :: Pair(
        p.scope,
        m,
        side,
        Relation.Unknown,
        "moved back"
      ) :: Nil
    }
    reversed ::: unrelated :: mutant.toList ::: near
  }
}

object KnownPairs {
  type Scope = Vector[(Type.Var.Bound, Kind)]

  enum Dir derives CanEqual {
    case Up, Down, Same

    def flip: Dir = this match {
      case Up   => Down
      case Down => Up
      case Same => Same
    }
  }

  enum Relation derives CanEqual {

    /** `left <: right` by construction. */
    case Sub

    /** Each is a subtype of the other by construction. */
    case Equal

    /** Nothing is known until a counter-model refutes `left <: right`. */
    case Unknown
  }

  final case class Pair(
      scope: Scope,
      left: Type,
      right: Type,
      relation: Relation,
      how: String
  )
}
