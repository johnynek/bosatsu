package dev.bosatsu.rankn

import cats.data.NonEmptyList
import dev.bosatsu.{Kind, Variance}
import scala.util.Random

/** Random subtyping judgments `left <: right`, each with the proof that it
  * holds.
  *
  * The generator builds a proof from its last rule back to its first, and the
  * two types fall out of it. `sup` is given `left` and returns some `right`
  * above it; `sub` is given `right` and returns some `left` below it. A
  * contravariant argument swaps which one is needed, so each calls the other.
  *
  * Rules that read the given side (instantiating a forall on the left, opening
  * an existential on the left, and their mirrors) apply where that side has the
  * shape. Rules that build the other side invert a substitution: packing
  * replaces some occurrences of a type in `right` with a new existential
  * variable, and generalizing replaces some occurrences in `left` with a new
  * forall variable. Substituting the witness back gives the premise again, so
  * the rule applies.
  *
  * Variables can have higher kinds. A type of a higher kind is a constructor, a
  * constructor applied to some of its arguments, or a variable, and only an
  * application rule relates two of them. Packing and generalizing can abstract
  * the head of an application, as `List` in `List[Int]` to give
  * `exists f: +* -> *. f[Int]`. A witness for a binder of a higher kind can
  * have any kind the binder's kind subsumes, as `List` for `f: * -> *`. (The
  * binder of an abstraction keeps the kind of what it abstracts: a wider kind
  * need not fit where the subterm was, as `Sink` in `Feed[Sink, a]` for
  * `Feed[f: -* -> *, a]`.)
  *
  * Every judgment should replay with SubtypeProof.Checker. A judgment that does
  * not is a bug in this generator, not in inference.
  */
final class SubtypeJudgmentGen(
    rnd: Random,
    constructors: Vector[SubtypeJudgmentGen.Con],
    aliases: Vector[SubtypeJudgmentGen.Con],
    expandHead: Type => Type,
    expandDeep: Type => Type,
    config: SubtypeJudgmentGen.Config
) {
  import SubtypeJudgmentGen._
  import SubtypeProof.{Argument, Derivation}

  /** The type variables in scope, newest last, with their kinds. */
  private type Scope = Vector[(Type.Var.Bound, Kind)]

  private var nextName = 0
  private var witnessTags = Set.empty[String]

  def fresh(): Type.Var.Bound = {
    val n = nextName
    nextName += 1
    Type.Var.Bound(s"t$n")
  }

  private val conKinds: Map[Type.TyConst, Kind] =
    (constructors ++ aliases).iterator.map(c => (c.tpe, c.kind)).toMap
  private val aliasConsts: Set[Type.TyConst] = aliases.iterator.map(_.tpe).toSet
  private val nullary: Vector[Con] = constructors.filter(_.kind.isType)
  private val appliedCons: Vector[Con] = constructors.filterNot(_.kind.isType)

  private def one[A](as: IndexedSeq[A]): A = as(rnd.nextInt(as.length))

  private def chance(p: Double): Boolean = rnd.nextDouble() < p

  /** The kind of a new variable: `*` unless the config asks for a higher one.
    */
  private def binderKind(): Kind =
    if (chance(config.higherKindChance)) one(higherKinds) else Kind.Type

  /** A variable in scope whose kind fits where `kind` is expected, most often
    * one of the newest: those are the names a rule just opened, and using them
    * is what makes a proof depend on scope.
    */
  private def pickVar(scope: Scope, kind: Kind): Option[Type.Var.Bound] = {
    val fits = scope.filter { case (_, k) => Kind.leftSubsumesRight(kind, k) }
    if (fits.isEmpty) None
    else if (fits.length > 2 && chance(0.6))
      Some(fits(fits.length - 1 - rnd.nextInt(2))._1)
    else Some(one(fits)._1)
  }

  private def mentions(t: Type, v: Type.Var.Bound): Boolean =
    Type.freeBoundTyVars(t :: Nil).contains(v)

  /** Any well-kinded type of kind `kind` over `scope`, of about `size` nodes.
    * Only a type of kind `*` can have a quantifier.
    */
  def genType(scope: Scope, kind: Kind, size: Int, quantified: Boolean): Type =
    kind match {
      case Kind.Type       => genStar(scope, size, quantified)
      case cons: Kind.Cons => genHigher(scope, cons, size)
    }

  private def genStar(scope: Scope, size: Int, quantified: Boolean): Type = {
    def leaf(): Type =
      pickVar(scope, Kind.Type) match {
        case Some(v) if chance(0.6) => Type.TyVar(v)
        case _                      => one(nullary).tpe
      }

    if (size <= 0) leaf()
    else {
      val r = rnd.nextDouble()
      if (quantified && r < config.quantifierChance) {
        val v = fresh()
        val vars = NonEmptyList.one(v -> binderKind())
        val body = genStar(scope ++ vars.toList, size - 1, quantified)
        if (chance(0.5)) Type.forAll(vars, body)
        else Type.exists(vars, body)
      } else if (r < 0.85) {
        val (head, params) = pickHead(scope)
        val argSize = (size - 1) / params.length
        Type.applyAll(
          head,
          params.map(p => genType(scope, p.kind, argSize, quantified))
        )
      } else if (aliases.nonEmpty && quantified && r < 0.92) {
        // an alias, which can hide a quantifier: the rules read its expansion
        val con = one(aliases)
        Type.applyAll(
          con.tpe,
          con.params.map(p =>
            genType(scope, p.kind, (size - 1) / 2, quantified)
          )
        )
      } else leaf()
    }
  }

  /** The head of an application of kind `*`: a constructor, or a variable of a
    * higher kind, with the parameters it takes.
    */
  private def pickHead(scope: Scope): (Type, List[Kind.Arg]) = {
    val vars = scope.flatMap {
      case (v, k: Kind.Cons) => Some((Type.TyVar(v): Type, params(k)))
      case _                 => None
    }
    if (vars.nonEmpty && chance(0.5)) one(vars)
    else {
      val con = one(appliedCons)
      (con.tpe, con.params)
    }
  }

  /** A type of the higher kind `kind`: a variable, a constructor, or a
    * constructor applied to its first argument, whose kind fits.
    */
  private def genHigher(scope: Scope, kind: Kind.Cons, size: Int): Type = {
    val vars = scope.collect {
      case (v, k) if Kind.leftSubsumesRight(kind, k) =>
        () => (Type.TyVar(v): Type)
    }
    val cons = constructors.collect {
      case c if Kind.leftSubsumesRight(kind, c.kind) => () => (c.tpe: Type)
    }
    val partial = constructors.collect {
      case c @ Con(_, Kind.Cons(arg, rest))
          if Kind.leftSubsumesRight(kind, rest) =>
        () =>
          (Type.TyApply(
            c.tpe,
            genType(scope, arg.kind, size - 1, quantified = false)
          ): Type)
    }
    val options = vars ++ cons ++ partial
    if (options.isEmpty)
      sys.error(s"no type of kind ${Kind.toDoc(kind).render(80)}")
    else one(options)()
  }

  /** A type chosen as a witness for a quantifier of kind `kind`. Witnesses are
    * monotypes unless the config allows polytypes, and a polytype witness is
    * tagged: inference is not expected to find those.
    */
  private def witness(scope: Scope, kind: Kind): Type = {
    val poly = kind.isType && chance(config.polytypeWitnessChance)
    val t = genType(scope, kind, rnd.nextInt(3), quantified = poly)
    if (hasQuantifier(expandDeep(t))) witnessTags += "polytype-witness"
    if (!kind.isType) witnessTags += "higher-kinded"
    t
  }

  /** Abstract a subterm of `t`: pick one, and a nonempty set of its
    * occurrences, and replace them with a new variable. Returns the witness,
    * the variable, its kind and the abstracted type.
    */
  private def abstractOut(
      t: Type,
      scope: Scope
  ): Option[(Type, Type.Var.Bound, Kind, Type)] = {
    // A subterm with a quantifier in it is a polytype witness, used only as
    // often as the config allows them. An alias is not a type until it is
    // applied to all of its arguments, so it is no witness.
    val all = abstractable(t, conKinds, scope.toMap, aliasConsts)
    val allowed =
      if (chance(config.polytypeWitnessChance)) all
      else all.filterNot { case (c, _) => hasQuantifier(expandDeep(c)) }
    // a subterm of a higher kind, as often as the config asks for one
    val higher = allowed.filterNot(_._2.isType)
    val candidates =
      if (higher.nonEmpty && chance(config.higherKindChance)) higher
      else allowed.filter(_._2.isType)
    if (candidates.isEmpty) None
    else {
      // prefer variables and small types, which are what types share
      val vars = candidates.filter {
        case (Type.TyVar(_), _) => true; case _ => false
      }
      val (target, targetKind) =
        if (vars.nonEmpty && chance(0.5)) one(vars) else one(candidates)
      if (hasQuantifier(expandDeep(target))) witnessTags += "polytype-witness"
      if (!targetKind.isType) witnessTags += "higher-kinded"
      val n = countOccurrences(t, target)
      val chosen = (0 until n).filter(_ => chance(0.6)).toSet match {
        case s if s.isEmpty => Set(rnd.nextInt(n))
        case s              => s
      }
      val v = fresh()
      Some((target, v, targetKind, replace(t, target, Type.TyVar(v), chosen)))
    }
  }

  private def tyVars(vs: NonEmptyList[Type.Var.Bound]): NonEmptyList[Type] =
    vs.map(Type.TyVar(_))

  private def rename(
      t: Type,
      from: NonEmptyList[Type.Var.Bound],
      to: NonEmptyList[Type.Var.Bound]
  ): Type =
    Type.substituteVar(
      t,
      from.iterator
        .zip(to.iterator)
        .map { case (a, b) => (a: Type.Var, Type.TyVar(b): Type) }
        .toMap
    )

  /** `t` as a head applied to arguments, with the parameter of each argument.
    * The head can be a constructor or a variable, and need not have all of its
    * arguments.
    */
  private def applied(
      t: Type,
      scope: Scope
  ): Option[(Type, List[Type], List[Kind.Arg])] =
    t match {
      case ta: Type.TyApply =>
        val (head, args) = Type.unapplyAll(ta)
        val headKind = head match {
          case tc: Type.TyConst              => conKinds.get(tc)
          case Type.TyVar(b: Type.Var.Bound) => scope.toMap.get(b)
          case _                             => None
        }
        headKind
          .map(params)
          .filter(_.length >= args.length)
          .map(ps => (head, args, ps.take(args.length)))
      case _ => None
    }

  private def applyProof(args: List[Argument[Type.Var.Bound]]): SubtypeProof =
    args.foldLeft(Derivation.Same: SubtypeProof)(Derivation.Apply(_, _))

  /** Some `right` of kind `kind` with `left <: right`, and its proof. */
  def sup(
      scope: Scope,
      written: Type,
      kind: Kind,
      fuel: Int
  ): (Type, SubtypeProof) =
    if (fuel <= 0) (written, Derivation.Same)
    else {
      // SubtypeProof.Checker reads a type through the alias at its head
      val left = expandHead(written)
      val options = Vector.newBuilder[(Int, () => (Type, SubtypeProof))]
      options += ((1, () => (written, Derivation.Same)))
      left match {
        case fa: Type.ForAll =>
          options += ((
            5,
            () => {
              val ws = fa.vars.map { case (_, k) => witness(scope, k) }
              val (right, child) = sup(
                scope,
                SubtypeProof.substitute(fa.vars, fa.in, ws),
                kind,
                fuel - 1
              )
              (right, Derivation.ForallLeft(ws, child))
            }
          ))
        case ex: Type.Exists =>
          options += ((
            5,
            () => {
              val names = ex.vars.map { case (_, k) => (fresh(), k) }
              val opened =
                SubtypeProof.substitute(ex.vars, ex.in, tyVars(names.map(_._1)))
              val (right1, child) =
                sup(scope ++ names.toList, opened, kind, fuel - 1)
              NonEmptyList.fromList(names.filter { case (n, _) =>
                mentions(right1, n)
              }) match {
                case None =>
                  (right1, Derivation.ExistsLeft(names.map(_._1), child))
                case Some(used) =>
                  // the hidden types may not escape: pack each one again, over
                  // a forall too, which gives an exists-forall type
                  val ys = used.map { case (_, k) => (fresh(), k) }
                  val right = Type.exists(
                    ys,
                    rename(right1, used.map(_._1), ys.map(_._1))
                  )
                  (
                    right,
                    Derivation.ExistsLeft(
                      names.map(_._1),
                      Derivation.ExistsRight(tyVars(used.map(_._1)), child)
                    )
                  )
              }
            }
          ))
        case _ =>
          applied(left, scope).foreach { case (head, args, ps) =>
            options += ((
              5,
              () => {
                val pairs = args.zip(ps).map { case (a, p) =>
                  argument(scope, a, p, fuel - 1, up = true)
                }
                (
                  Type.applyAll(head, pairs.map(_._1)),
                  applyProof(pairs.map(_._2))
                )
              }
            ))
          }
      }
      // a type of a higher kind has no quantifier, so these rules are for `*`
      if (kind.isType) {
        // packing: right is an existential
        options += ((
          2,
          () => {
            val (right1, child) = sup(scope, left, kind, fuel - 1)
            abstractOut(right1, scope) match {
              case Some((w, v, k, body)) =>
                (
                  Type.exists(NonEmptyList.one(v -> k), body),
                  Derivation.ExistsRight(NonEmptyList.one(w), child)
                )
              case None => (right1, child)
            }
          }
        ))
        // generalization: right is a forall
        options += ((
          2,
          () => {
            val names = NonEmptyList.one((fresh(), binderKind()))
            val (right1, child) =
              sup(scope ++ names.toList, left, kind, fuel - 1)
            val ys = names.map { case (_, k) => (fresh(), k) }
            (
              Type.forAll(ys, rename(right1, names.map(_._1), ys.map(_._1))),
              Derivation.ForallRight(names.map(_._1), child)
            )
          }
        ))
      }
      options += ((
        1,
        () => {
          val (middle, first) = sup(scope, left, kind, fuel / 2)
          val (right, second) = sup(scope, middle, kind, fuel / 2)
          (right, Derivation.Trans(middle, first, second))
        }
      ))
      choose(options.result())()
    }

  /** Some `left` of kind `kind` with `left <: right`, and its proof. */
  def sub(
      scope: Scope,
      written: Type,
      kind: Kind,
      fuel: Int
  ): (Type, SubtypeProof) =
    if (fuel <= 0) (written, Derivation.Same)
    else {
      // SubtypeProof.Checker reads a type through the alias at its head
      val right = expandHead(written)
      val options = Vector.newBuilder[(Int, () => (Type, SubtypeProof))]
      options += ((1, () => (written, Derivation.Same)))
      right match {
        case fa: Type.ForAll =>
          options += ((
            5,
            () => {
              val names = fa.vars.map { case (_, k) => (fresh(), k) }
              val opened =
                SubtypeProof.substitute(fa.vars, fa.in, tyVars(names.map(_._1)))
              val (left1, child) =
                sub(scope ++ names.toList, opened, kind, fuel - 1)
              NonEmptyList.fromList(names.filter { case (n, _) =>
                mentions(left1, n)
              }) match {
                case None =>
                  (left1, Derivation.ForallRight(names.map(_._1), child))
                case Some(used) =>
                  // the rigid names may not escape: generalize over them
                  val ys = used.map { case (_, k) => (fresh(), k) }
                  val left =
                    Type.forAll(ys, rename(left1, used.map(_._1), ys.map(_._1)))
                  (
                    left,
                    Derivation.ForallRight(
                      names.map(_._1),
                      Derivation.ForallLeft(tyVars(used.map(_._1)), child)
                    )
                  )
              }
            }
          ))
        case ex: Type.Exists =>
          options += ((
            5,
            () => {
              val ws = ex.vars.map { case (_, k) => witness(scope, k) }
              val (left, child) = sub(
                scope,
                SubtypeProof.substitute(ex.vars, ex.in, ws),
                kind,
                fuel - 1
              )
              (left, Derivation.ExistsRight(ws, child))
            }
          ))
        case _ =>
          applied(right, scope).foreach { case (head, args, ps) =>
            options += ((
              5,
              () => {
                val pairs = args.zip(ps).map { case (a, p) =>
                  argument(scope, a, p, fuel - 1, up = false)
                }
                (
                  Type.applyAll(head, pairs.map(_._1)),
                  applyProof(pairs.map(_._2))
                )
              }
            ))
          }
      }
      if (kind.isType) {
        // generalization: left is a forall
        options += ((
          2,
          () => {
            val (left1, child) = sub(scope, right, kind, fuel - 1)
            abstractOut(left1, scope) match {
              case Some((w, v, k, body)) =>
                (
                  Type.forAll(NonEmptyList.one(v -> k), body),
                  Derivation.ForallLeft(NonEmptyList.one(w), child)
                )
              case None => (left1, child)
            }
          }
        ))
        // abstraction: left is an existential over names the premise may use
        options += ((
          2,
          () => {
            val names = NonEmptyList.one((fresh(), binderKind()))
            val (left1, child) =
              sub(scope ++ names.toList, right, kind, fuel - 1)
            // Keep the binder even when left1 does not mention the name: the
            // premise's proof can still use it as a witness. Over a forall it is
            // an exists-forall type.
            val ys = names.map { case (_, k) => (fresh(), k) }
            (
              Type.exists(ys, rename(left1, names.map(_._1), ys.map(_._1))),
              Derivation.ExistsLeft(names.map(_._1), child)
            )
          }
        ))
      }
      options += ((
        1,
        () => {
          val (middle, second) = sub(scope, right, kind, fuel / 2)
          val (left, first) = sub(scope, middle, kind, fuel / 2)
          (left, Derivation.Trans(middle, first, second))
        }
      ))
      choose(options.result())()
    }

  /** The argument of an application on the side being built, and the premise
    * for it. `up` is true when building a supertype.
    */
  private def argument(
      scope: Scope,
      arg: Type,
      param: Kind.Arg,
      fuel: Int,
      up: Boolean
  ): (Type, Argument[Type.Var.Bound]) =
    param.variance match {
      case Variance.Covariant =>
        if (up) {
          val (t, p) = sup(scope, arg, param.kind, fuel); (t, Argument.Co(p))
        } else {
          val (t, p) = sub(scope, arg, param.kind, fuel); (t, Argument.Co(p))
        }
      case Variance.Contravariant =>
        if (up) {
          val (t, p) = sub(scope, arg, param.kind, fuel);
          (t, Argument.Contra(p))
        } else {
          val (t, p) = sup(scope, arg, param.kind, fuel);
          (t, Argument.Contra(p))
        }
      case Variance.Invariant =>
        val (t, there, back) = equivalent(arg, param.kind)
        if (up) (t, Argument.Invariant(there, back))
        else (t, Argument.Invariant(back, there))
      case Variance.Phantom =>
        (
          genType(
            scope,
            param.kind,
            rnd.nextInt(3),
            quantified = param.kind.isType && chance(0.5)
          ),
          Argument.Phantom
        )
    }

  /** A type equivalent to `t`, with proofs of `t <: result` and `result <: t`.
    * Only vacuous quantifiers so far: a full generator of equivalent types is
    * the gap in the completeness argument.
    */
  private def equivalent(
      t: Type,
      kind: Kind
  ): (Type, SubtypeProof, SubtypeProof) =
    if (!kind.isType || chance(0.7)) (t, Derivation.Same, Derivation.Same)
    else {
      val v = fresh()
      val name = NonEmptyList.one(fresh())
      val vars = NonEmptyList.one(v -> (Kind.Type: Kind))
      val w = NonEmptyList.one(one(nullary).tpe: Type)
      t match {
        case _: Type.Rho if chance(0.5) =>
          (
            Type.exists(vars, t),
            Derivation.ExistsRight(w, Derivation.Same),
            Derivation.ExistsLeft(name, Derivation.Same)
          )
        case _ =>
          (
            Type.forAll(vars, t),
            Derivation.ForallRight(name, Derivation.Same),
            Derivation.ForallLeft(w, Derivation.Same)
          )
      }
    }

  private def choose[A](options: Vector[(Int, A)]): A = {
    val total = options.iterator.map(_._1).sum
    var pick = rnd.nextInt(total)
    options.find { case (w, _) => pick -= w; pick < 0 }.get._2
  }

  /** One judgment over a scope of `scopeSize` rigid type variables. */
  def judgment(scopeSize: Int): Judgment = {
    witnessTags = Set.empty
    val scope = (0 until scopeSize)
      .map(i => (Type.Var.Bound(s"r$i"), binderKind()))
      .toVector
    val seed =
      if (chance(config.alternationChance)) {
        // forall k. exists a. C[...], where C is applied to types over k and a
        val k = (fresh(), binderKind())
        val a = (fresh(), binderKind())
        val (head, ps) = pickHead(scope :+ k :+ a)
        val inner = scope :+ k :+ a
        val body = Type.applyAll(
          head,
          ps.map(p =>
            genType(inner, p.kind, config.seedSize / 2, quantified = false)
          )
        )
        Type.forAll(NonEmptyList.one(k), Type.exists(NonEmptyList.one(a), body))
      } else genType(scope, Kind.Type, config.seedSize, quantified = true)
    val (left, right, proof, direction) =
      if (chance(0.5)) {
        val (r, p) = sup(scope, seed, Kind.Type, config.fuel)
        (seed, r, p, "sup")
      } else {
        val (l, p) = sub(scope, seed, Kind.Type, config.fuel)
        (l, seed, p, "sub")
      }
    val tags = witnessTags + direction
    val higher =
      (left :: right :: Nil).exists(t => binderKinds(t).exists(!_._2.isType)) ||
        scope.exists(!_._2.isType)
    Judgment(
      scope,
      left,
      right,
      proof,
      if (higher) tags + "higher-kinded" else tags
    )
  }
}

object SubtypeJudgmentGen {

  /** The higher kinds a new variable can have. */
  val higherKinds: Vector[Kind] = Vector(
    Kind(Kind.Arg(Variance.co, Kind.Type)),
    Kind(Kind.Arg(Variance.in, Kind.Type)),
    Kind(Kind.Arg(Variance.contra, Kind.Type))
  )

  /** The parameters of a kind, outermost first. */
  def params(k: Kind): List[Kind.Arg] =
    k match {
      case Kind.Type            => Nil
      case Kind.Cons(arg, rest) => arg :: params(rest)
    }

  /** The kind of a well-kinded `t`, given the kinds of constructors and of the
    * variables free in it.
    */
  def kindOf(
      t: Type,
      cons: Map[Type.TyConst, Kind],
      vars: Map[Type.Var.Bound, Kind]
  ): Option[Kind] =
    t match {
      case _: (Type.ForAll | Type.Exists) => Some(Kind.Type)
      case tc: Type.TyConst               => cons.get(tc)
      case Type.TyVar(b: Type.Var.Bound)  => vars.get(b)
      case Type.TyApply(on, _)            =>
        kindOf(on, cons, vars).collect { case Kind.Cons(_, res) => res }
      case _ => None
    }

  /** The binders of every quantifier in `t`, with their kinds. */
  def binderKinds(t: Type): Map[Type.Var.Bound, Kind] =
    t match {
      case Type.ForAll(vs, in)   => vs.toList.toMap ++ binderKinds(in)
      case Type.Exists(vs, in)   => vs.toList.toMap ++ binderKinds(in)
      case Type.TyApply(on, arg) => binderKinds(on) ++ binderKinds(arg)
      case _                     => Map.empty
    }

  def hasQuantifier(t: Type): Boolean = t match {
    case _: Type.ForAll | _: Type.Exists => true
    case Type.TyApply(on, arg) => hasQuantifier(on) || hasQuantifier(arg)
    case _                     => false
  }

  /** Subterms of `t`, `t` itself and the heads of its applications too, that
    * mention no variable bound inside `t`, with their kinds. Any of them can be
    * abstracted to a new variable bound outside `t`. An alias applied to fewer
    * than all of its arguments is left out: it is not a type.
    */
  def abstractable(
      t: Type,
      cons: Map[Type.TyConst, Kind],
      vars: Map[Type.Var.Bound, Kind],
      aliases: Set[Type.TyConst]
  ): Vector[(Type, Kind)] = {
    val out = Vector.newBuilder[(Type, Kind)]
    def partialAlias(t: Type, k: Kind): Boolean =
      !k.isType && (Type.unapplyAll(t)._1 match {
        case tc: Type.TyConst => aliases(tc)
        case _                => false
      })
    def loop(
        t: Type,
        vars: Map[Type.Var.Bound, Kind],
        inner: Set[Type.Var.Bound]
    ): Unit = {
      if (!Type.freeBoundTyVars(t :: Nil).exists(inner)) {
        kindOf(t, cons, vars)
          .filterNot(partialAlias(t, _))
          .foreach(k => out += ((t, k)))
      }
      t match {
        case Type.ForAll(vs, in) =>
          loop(in, vars ++ vs.toList, inner ++ vs.iterator.map(_._1))
        case Type.Exists(vs, in) =>
          loop(in, vars ++ vs.toList, inner ++ vs.iterator.map(_._1))
        case Type.TyApply(on, arg) =>
          loop(on, vars, inner); loop(arg, vars, inner)
        case _ => ()
      }
    }
    loop(t, vars, Set.empty)
    out.result().distinct
  }

  def countOccurrences(t: Type, target: Type): Int =
    if (t == target) 1
    else
      t match {
        case Type.ForAll(_, in)    => countOccurrences(in, target)
        case Type.Exists(_, in)    => countOccurrences(in, target)
        case Type.TyApply(on, arg) =>
          countOccurrences(on, target) + countOccurrences(arg, target)
        case _ => 0
      }

  /** `t` with the occurrences of `target` whose index is in `chosen` replaced
    * by `v`. Occurrences are numbered left to right, the head of an application
    * before its argument.
    */
  def replace(t: Type, target: Type, v: Type.TyVar, chosen: Set[Int]): Type = {
    var idx = 0
    def loop(t: Type): Type =
      if (t == target) {
        val i = idx
        idx += 1
        if (chosen(i)) v else t
      } else
        t match {
          case Type.ForAll(vs, in) =>
            loop(in) match {
              case rho: Type.Rho => Type.ForAll(vs, rho)
              case other         =>
                sys.error(
                  s"replace made a forall body that is not a rho: $other"
                )
            }
          case Type.Exists(vs, in) =>
            loop(in) match {
              case body: Type.ExistsBody => Type.Exists(vs, body)
              case other                 =>
                sys.error(
                  s"replace made an exists body that is an exists: $other"
                )
            }
          case Type.TyApply(on, arg) =>
            // the head first, so occurrences are numbered left to right
            loop(on) match {
              case on1: (Type.Leaf | Type.TyApply) =>
                Type.TyApply(on1, loop(arg))
              case other =>
                sys.error(
                  s"replace made an applied head that is quantified: $other"
                )
            }
          case leaf => leaf
        }
    loop(t)
  }

  /** A type constructor or an alias, with its kind. */
  final case class Con(tpe: Type.TyConst, kind: Kind) {
    def params: List[Kind.Arg] = SubtypeJudgmentGen.params(kind)
  }

  final case class Config(
      fuel: Int,
      seedSize: Int,
      quantifierChance: Double,
      polytypeWitnessChance: Double,
      alternationChance: Double,
      higherKindChance: Double
  )

  object Config {

    /** Monotype witnesses only, proofs of up to about six rules, and some
      * variables of higher kinds.
      */
    val default: Config = Config(
      fuel = 6,
      seedSize = 4,
      quantifierChance = 0.3,
      polytypeWitnessChance = 0.0,
      alternationChance = 0.3,
      higherKindChance = 0.2
    )
  }

  /** The number of quantifier nodes in `t`, in the order rewriteNode counts
    * them.
    */
  def quantifierNodes(t: Type): Int = t match {
    case Type.ForAll(_, in) => 1 + quantifierNodes(in)
    case Type.Exists(_, in) => 1 + quantifierNodes(in)
    case ta: Type.TyApply   =>
      Type.unapplyAll(ta)._2.iterator.map(quantifierNodes).sum
    case _ => 0
  }

  /** `t` with its `target`-th quantifier node, in preorder, replaced by `f` of
    * it. None if there is no such node or `f` declines.
    */
  def rewriteNode(
      t: Type,
      target: Int
  )(f: Type => Option[Type]): Option[Type] = {
    var idx = 0
    var failed = false
    def loop(t: Type): Type = t match {
      case q @ (_: Type.ForAll | _: Type.Exists) =>
        val here = idx
        idx += 1
        if (here == target) f(q).getOrElse { failed = true; q }
        else
          q match {
            case Type.ForAll(vs, in) => Type.forAll(vs, loop(in))
            case Type.Exists(vs, in) => Type.exists(vs, loop(in))
          }
      case ta: Type.TyApply =>
        val (head, args) = Type.unapplyAll(ta)
        Type.applyAll(head, args.map(loop))
      case other => other
    }
    val result = loop(t)
    if (failed || idx <= target) None else Some(result)
  }

  private def allBound(t: Type): Set[Type.Var.Bound] = t match {
    case Type.ForAll(vs, in)   => vs.iterator.map(_._1).toSet ++ allBound(in)
    case Type.Exists(vs, in)   => vs.iterator.map(_._1).toSet ++ allBound(in)
    case Type.TyApply(on, arg) => allBound(on) ++ allBound(arg)
    case Type.TyVar(b: Type.Var.Bound) => Set(b)
    case _                             => Set.empty
  }

  private def quantify(
      q: Type,
      vs: NonEmptyList[(Type.Var.Bound, Kind)],
      in: Type
  ): Type =
    q match {
      case _: Type.ForAll => Type.forAll(vs, in)
      case _              => Type.exists(vs, in)
    }

  private def body(
      q: Type
  ): Option[(NonEmptyList[(Type.Var.Bound, Kind)], Type)] = q match {
    case Type.ForAll(vs, in) => Some((vs, in))
    case Type.Exists(vs, in) => Some((vs, in))
    case _                   => None
  }

  /** A pair near `j` that may or may not hold: one change that keeps most of a
    * proof and can break one of its side conditions. Returns the name of the
    * change and the pair. Every change keeps the types well-kinded.
    *
    *   - merge: under a quantifier, replace some occurrences of a subterm with
    *     one of its variables of the same kind. On
    *     `exists b, c. (b -> c, c -> b)` with `c` for `b` this gives the
    *     judgment of issue #2588.
    *   - unshare: replace one of several occurrences of a bound variable with a
    *     new variable bound at the same place.
    *   - flip: turn a forall into an exists or the other way.
    *   - drop: remove a binder, putting a type of its kind for its variable.
    *   - swap-head: change a type constructor to another of the same kind.
    */
  def mutate(
      rnd: Random,
      j: Judgment,
      cons: Vector[Con]
  ): Option[(String, Type, Type)] = {
    val onLeft = rnd.nextBoolean()
    val t = if (onLeft) j.left else j.right
    val avoid = allBound(j.left) ++ allBound(j.right)
    val freshName =
      Iterator.from(0).map(i => Type.Var.Bound(s"m$i")).filterNot(avoid).next()
    val conKinds = cons.iterator.map(c => (c.tpe, c.kind)).toMap
    // every name is bound once, so one map has the kind of each
    val varKinds = j.scopeKinds ++ binderKinds(j.left) ++ binderKinds(j.right)
    def one[A](as: IndexedSeq[A]): A = as(rnd.nextInt(as.length))
    def atRandomNode(f: Type => Option[Type]): Option[Type] = {
      val n = quantifierNodes(t)
      if (n == 0) None else rewriteNode(t, rnd.nextInt(n))(f)
    }
    // a type of kind k with no variables, to put for a dropped one
    def closedOfKind(k: Kind): Option[Type] =
      if (k.isType) Some(Type.IntType)
      else cons.find(c => Kind.leftSubsumesRight(k, c.kind)).map(_.tpe)

    val op = one(
      Vector("merge", "merge", "merge", "unshare", "flip", "drop", "swap-head")
    )
    val mutated: Option[Type] = op match {
      case "merge" =>
        atRandomNode { q =>
          body(q).flatMap { case (vs, in) =>
            val (v, vk) = one(vs.toList.toVector)
            val targets =
              abstractable(in, conKinds, varKinds, Set.empty).collect {
                case (target, k) if target != Type.TyVar(v) && k == vk => target
              }
            if (targets.isEmpty) None
            else {
              val target = one(targets)
              val n = countOccurrences(in, target)
              val chosen =
                (0 until n).filter(_ => rnd.nextBoolean()).toSet match {
                  case s if s.isEmpty => Set(rnd.nextInt(n))
                  case s              => s
                }
              Some(quantify(q, vs, replace(in, target, Type.TyVar(v), chosen)))
            }
          }
        }
      case "unshare" =>
        atRandomNode { q =>
          body(q).flatMap { case (vs, in) =>
            val shared = vs.toList.filter { case (v, _) =>
              countOccurrences(in, Type.TyVar(v)) >= 2
            }
            if (shared.isEmpty) None
            else {
              val (v, k) = one(shared.toVector)
              val n = countOccurrences(in, Type.TyVar(v))
              val split = replace(
                in,
                Type.TyVar(v),
                Type.TyVar(freshName),
                Set(rnd.nextInt(n))
              )
              Some(quantify(q, vs :+ (freshName -> k), split))
            }
          }
        }
      case "flip" =>
        atRandomNode {
          case Type.ForAll(vs, in) => Some(Type.exists(vs, in))
          case Type.Exists(vs, in) => Some(Type.forAll(vs, in))
          case _                   => None
        }
      case "drop" =>
        atRandomNode { q =>
          body(q).flatMap { case (vs, in) =>
            val (v, k) = vs.head
            closedOfKind(k).map { put =>
              val in1 = Type.substituteVar(in, Map((v: Type.Var) -> put))
              NonEmptyList.fromList(vs.tail).fold(in1)(quantify(q, _, in1))
            }
          }
        }
      case _ =>
        val heads = cons.filterNot(_.kind.isType)
        def swaps(t: Type): Int = t match {
          case Type.ForAll(_, in) => swaps(in)
          case Type.Exists(_, in) => swaps(in)
          case ta: Type.TyApply   =>
            val (h, args) = Type.unapplyAll(ta)
            (if (heads.exists(_.tpe == h)) 1 else 0) + args.iterator
              .map(swaps)
              .sum
          case _ => 0
        }
        val n = swaps(t)
        if (n == 0) None
        else {
          val target = rnd.nextInt(n)
          var idx = 0
          def loop(t: Type): Type = t match {
            case Type.ForAll(vs, in) => Type.forAll(vs, loop(in))
            case Type.Exists(vs, in) => Type.exists(vs, loop(in))
            case ta: Type.TyApply    =>
              val (h, args) = Type.unapplyAll(ta)
              val args1 = args.map(loop)
              heads.find(_.tpe == h) match {
                case Some(con) =>
                  val here = idx
                  idx += 1
                  if (here != target) Type.applyAll(h, args1)
                  else {
                    val same =
                      heads.filter(c => c.kind == con.kind && c.tpe != con.tpe)
                    if (same.isEmpty) Type.applyAll(h, args1)
                    else Type.applyAll(one(same).tpe, args1)
                  }
                case None => Type.applyAll(h, args1)
              }
            case other => other
          }
          Some(loop(t))
        }
    }
    mutated.filterNot(_.sameAs(t)).map { m =>
      if (onLeft) (s"$op-left", m, j.right) else (s"$op-right", j.left, m)
    }
  }

  final case class Judgment(
      scope: Vector[(Type.Var.Bound, Kind)],
      left: Type,
      right: Type,
      proof: SubtypeProof,
      tags: Set[String]
  ) {
    def scopeKinds: Map[Type.Var.Bound, Kind] = scope.toMap
  }

  /** The constructors and aliases of `kinds` among `names`. */
  def constructors(
      kinds: Map[Type.Const.Defined, Kind],
      names: Set[String]
  ): Vector[Con] =
    kinds.iterator
      .collect {
        case (d, k) if names(d.name.asString) => Con(Type.TyConst(d), k)
      }
      .toVector
      .sortBy(_.tpe.tpe.toDefined.name.asString)
}
