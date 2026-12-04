package dev.bosatsu.rankn

import cats.data.NonEmptyList
import dev.bosatsu.{Kind, Variance}
import scala.util.Random

/** Random subtyping judgments `left <: right`, each with the proof that it
  * holds.
  *
  * The generator builds a proof from its last rule back to its first, and
  * the two types fall out of it. `sup` is given `left` and returns some
  * `right` above it; `sub` is given `right` and returns some `left` below it.
  * A contravariant argument swaps which one is needed, so each calls the
  * other.
  *
  * Rules that read the given side (instantiating a forall on the left,
  * opening an existential on the left, and their mirrors) apply where that
  * side has the shape. Rules that build the other side invert a
  * substitution: packing replaces some occurrences of a type in `right` with
  * a new existential variable, and generalizing replaces some occurrences in
  * `left` with a new forall variable. Substituting the witness back gives the
  * premise again, so the rule applies.
  *
  * Every judgment should replay with SubtypeProof.Checker. A judgment that
  * does not is a bug in this generator, not in inference.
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

  private type Scope = Vector[Type.Var.Bound]

  private var nextName = 0
  private var witnessTags = Set.empty[String]

  def fresh(): Type.Var.Bound = {
    val n = nextName
    nextName += 1
    Type.Var.Bound(s"t$n")
  }

  private val nullary: Vector[Con] = constructors.filter(_.variances.isEmpty)
  private val appliedCons: Vector[Con] = constructors.filter(_.variances.nonEmpty)

  private def one[A](as: IndexedSeq[A]): A = as(rnd.nextInt(as.length))

  private def chance(p: Double): Boolean = rnd.nextDouble() < p

  /** A variable in scope, most often one of the newest: those are the names a
    * rule just opened, and using them is what makes a proof depend on scope.
    */
  private def pickVar(scope: Scope): Type.Var.Bound =
    if (scope.length > 2 && chance(0.6)) scope(scope.length - 1 - rnd.nextInt(2))
    else one(scope)

  private def mentions(t: Type, v: Type.Var.Bound): Boolean =
    Type.freeBoundTyVars(t :: Nil).contains(v)

  /** Any well-kinded type of kind `*` over `scope`, of about `size` nodes. */
  def genType(scope: Scope, size: Int, quantified: Boolean): Type = {
    def leaf(): Type =
      if (scope.nonEmpty && chance(0.6)) Type.TyVar(pickVar(scope))
      else one(nullary).tpe

    if (size <= 0) leaf()
    else {
      val r = rnd.nextDouble()
      if (quantified && r < config.quantifierChance) {
        val v = fresh()
        val body = genType(scope :+ v, size - 1, quantified)
        val vars = NonEmptyList.one(v -> (Kind.Type: Kind))
        if (chance(0.5)) Type.forAll(vars, body)
        else Type.exists(vars, body)
      } else if (r < 0.85) {
        val con = one(appliedCons)
        val argSize = (size - 1) / con.variances.length
        Type.applyAll(con.tpe, con.variances.map(_ => genType(scope, argSize, quantified)))
      } else if (aliases.nonEmpty && quantified && r < 0.92) {
        // an alias, which can hide a quantifier: the rules read its expansion
        val con = one(aliases)
        Type.applyAll(con.tpe, con.variances.map(_ => genType(scope, (size - 1) / 2, quantified)))
      } else leaf()
    }
  }

  /** A type chosen as a witness for a quantifier. Witnesses are monotypes
    * unless the config allows polytypes, and a polytype witness is tagged:
    * inference is not expected to find those.
    */
  private def witness(scope: Scope): Type = {
    val poly = chance(config.polytypeWitnessChance)
    val t = genType(scope, rnd.nextInt(3), quantified = poly)
    if (hasQuantifier(expandDeep(t))) witnessTags += "polytype-witness"
    t
  }

  /** Abstract a subterm of `t`: pick one, and a nonempty set of its
    * occurrences, and replace them with a new variable. Returns the witness,
    * the variable and the abstracted type.
    */
  private def abstractOut(t: Type): Option[(Type, Type.Var.Bound, Type)] = {
    // A subterm with a quantifier in it is a polytype witness, used only as
    // often as the config allows them.
    val all = abstractable(t)
    val candidates =
      if (chance(config.polytypeWitnessChance)) all else all.filterNot(c => hasQuantifier(expandDeep(c)))
    if (candidates.isEmpty) None
    else {
      // prefer variables and small types, which are what types share
      val vars = candidates.filter { case Type.TyVar(_) => true; case _ => false }
      val target = if (vars.nonEmpty && chance(0.5)) one(vars) else one(candidates)
      if (hasQuantifier(expandDeep(target))) witnessTags += "polytype-witness"
      val n = countOccurrences(t, target)
      val chosen = (0 until n).filter(_ => chance(0.6)).toSet match {
        case s if s.isEmpty => Set(rnd.nextInt(n))
        case s              => s
      }
      val v = fresh()
      Some((target, v, replace(t, target, Type.TyVar(v), chosen)))
    }
  }

  private def kinds(vs: NonEmptyList[Type.Var.Bound]): NonEmptyList[(Type.Var.Bound, Kind)] =
    vs.map(_ -> (Kind.Type: Kind))

  private def tyVars(vs: NonEmptyList[Type.Var.Bound]): NonEmptyList[Type] =
    vs.map(Type.TyVar(_))

  private def rename(t: Type, from: NonEmptyList[Type.Var.Bound], to: NonEmptyList[Type.Var.Bound]): Type =
    Type.substituteVar(t, from.iterator.zip(to.iterator).map { case (a, b) => (a: Type.Var, Type.TyVar(b): Type) }.toMap)

  private def applied(t: Type): Option[(Type.TyConst, List[Type], List[Variance])] =
    t match {
      case ta: Type.TyApply =>
        Type.unapplyAll(ta) match {
          case (tc: Type.TyConst, args) =>
            constructors.find(_.tpe == tc).collect {
              case con if con.variances.length == args.length => (tc, args, con.variances)
            }
          case _ => None
        }
      case _ => None
    }

  private def applyProof(args: List[Argument[Type.Var.Bound]]): SubtypeProof =
    args.foldLeft(Derivation.Same: SubtypeProof)(Derivation.Apply(_, _))

  /** Some `right` with `left <: right`, and its proof. */
  def sup(scope: Scope, written: Type, fuel: Int): (Type, SubtypeProof) =
    if (fuel <= 0) (written, Derivation.Same)
    else {
      // SubtypeProof.Checker reads a type through the alias at its head
      val left = expandHead(written)
      val options = Vector.newBuilder[(Int, () => (Type, SubtypeProof))]
      options += ((1, () => (written, Derivation.Same)))
      left match {
        case fa: Type.ForAll =>
          options += ((5, () => {
            val ws = fa.vars.map(_ => witness(scope))
            val (right, child) = sup(scope, SubtypeProof.substitute(fa.vars, fa.in, ws), fuel - 1)
            (right, Derivation.ForallLeft(ws, child))
          }))
        case ex: Type.Exists =>
          options += ((5, () => {
            val names = ex.vars.map(_ => fresh())
            val opened = SubtypeProof.substitute(ex.vars, ex.in, tyVars(names))
            val (right1, child) = sup(scope ++ names.toList, opened, fuel - 1)
            NonEmptyList.fromList(names.filter(mentions(right1, _))) match {
              case None => (right1, Derivation.ExistsLeft(names, child))
              case Some(used) =>
                // the hidden types may not escape: pack each one again, over
                // a forall too, which gives an exists-forall type
                val ys = used.map(_ => fresh())
                val right = Type.exists(kinds(ys), rename(right1, used, ys))
                (right, Derivation.ExistsLeft(names, Derivation.ExistsRight(tyVars(used), child)))
            }
          }))
        case _ =>
          applied(left).foreach { case (tc, args, variances) =>
            options += ((5, () => {
              val pairs = args.zip(variances).map { case (a, v) => argument(scope, a, v, fuel - 1, up = true) }
              (Type.applyAll(tc, pairs.map(_._1)), applyProof(pairs.map(_._2)))
            }))
          }
      }
      // packing: right is an existential
      options += ((2, () => {
        val (right1, child) = sup(scope, left, fuel - 1)
        abstractOut(right1) match {
          case Some((w, v, body)) =>
            (Type.exists(NonEmptyList.one(v -> (Kind.Type: Kind)), body),
              Derivation.ExistsRight(NonEmptyList.one(w), child))
          case None => (right1, child)
        }
      }))
      // generalization: right is a forall
      options += ((2, () => {
        val names = NonEmptyList.one(fresh())
        val (right1, child) = sup(scope ++ names.toList, left, fuel - 1)
        val ys = names.map(_ => fresh())
        (Type.forAll(kinds(ys), rename(right1, names, ys)), Derivation.ForallRight(names, child))
      }))
      options += ((1, () => {
        val (middle, first) = sup(scope, left, fuel / 2)
        val (right, second) = sup(scope, middle, fuel / 2)
        (right, Derivation.Trans(middle, first, second))
      }))
      choose(options.result())()
    }

  /** Some `left` with `left <: right`, and its proof. */
  def sub(scope: Scope, written: Type, fuel: Int): (Type, SubtypeProof) =
    if (fuel <= 0) (written, Derivation.Same)
    else {
      // SubtypeProof.Checker reads a type through the alias at its head
      val right = expandHead(written)
      val options = Vector.newBuilder[(Int, () => (Type, SubtypeProof))]
      options += ((1, () => (written, Derivation.Same)))
      right match {
        case fa: Type.ForAll =>
          options += ((5, () => {
            val names = fa.vars.map(_ => fresh())
            val opened = SubtypeProof.substitute(fa.vars, fa.in, tyVars(names))
            val (left1, child) = sub(scope ++ names.toList, opened, fuel - 1)
            NonEmptyList.fromList(names.filter(mentions(left1, _))) match {
              case None => (left1, Derivation.ForallRight(names, child))
              case Some(used) =>
                // the rigid names may not escape: generalize over them
                val ys = used.map(_ => fresh())
                val left = Type.forAll(kinds(ys), rename(left1, used, ys))
                (left, Derivation.ForallRight(names, Derivation.ForallLeft(tyVars(used), child)))
            }
          }))
        case ex: Type.Exists =>
          options += ((5, () => {
            val ws = ex.vars.map(_ => witness(scope))
            val (left, child) = sub(scope, SubtypeProof.substitute(ex.vars, ex.in, ws), fuel - 1)
            (left, Derivation.ExistsRight(ws, child))
          }))
        case _ =>
          applied(right).foreach { case (tc, args, variances) =>
            options += ((5, () => {
              val pairs = args.zip(variances).map { case (a, v) => argument(scope, a, v, fuel - 1, up = false) }
              (Type.applyAll(tc, pairs.map(_._1)), applyProof(pairs.map(_._2)))
            }))
          }
      }
      // generalization: left is a forall
      options += ((2, () => {
        val (left1, child) = sub(scope, right, fuel - 1)
        abstractOut(left1) match {
          case Some((w, v, body)) =>
            (Type.forAll(NonEmptyList.one(v -> (Kind.Type: Kind)), body),
              Derivation.ForallLeft(NonEmptyList.one(w), child))
          case None => (left1, child)
        }
      }))
      // abstraction: left is an existential over names the premise may use
      options += ((2, () => {
        val names = NonEmptyList.one(fresh())
        val (left1, child) = sub(scope ++ names.toList, right, fuel - 1)
        // Keep the binder even when left1 does not mention the name: the
        // premise's proof can still use it as a witness. Over a forall it is
        // an exists-forall type.
        val ys = names.map(_ => fresh())
        (Type.exists(kinds(ys), rename(left1, names, ys)), Derivation.ExistsLeft(names, child))
      }))
      options += ((1, () => {
        val (middle, second) = sub(scope, right, fuel / 2)
        val (left, first) = sub(scope, middle, fuel / 2)
        (left, Derivation.Trans(middle, first, second))
      }))
      choose(options.result())()
    }

  /** The argument of an application on the side being built, and the
    * premise for it. `up` is true when building a supertype.
    */
  private def argument(
      scope: Scope,
      arg: Type,
      variance: Variance,
      fuel: Int,
      up: Boolean
  ): (Type, Argument[Type.Var.Bound]) =
    variance match {
      case Variance.Covariant =>
        if (up) { val (t, p) = sup(scope, arg, fuel); (t, Argument.Co(p)) }
        else { val (t, p) = sub(scope, arg, fuel); (t, Argument.Co(p)) }
      case Variance.Contravariant =>
        if (up) { val (t, p) = sub(scope, arg, fuel); (t, Argument.Contra(p)) }
        else { val (t, p) = sup(scope, arg, fuel); (t, Argument.Contra(p)) }
      case Variance.Invariant =>
        val (t, there, back) = equivalent(arg)
        if (up) (t, Argument.Invariant(there, back)) else (t, Argument.Invariant(back, there))
      case Variance.Phantom =>
        (genType(scope, rnd.nextInt(3), quantified = chance(0.5)), Argument.Phantom)
    }

  /** A type equivalent to `t`, with proofs of `t <: result` and
    * `result <: t`. Only vacuous quantifiers so far: a full generator of
    * equivalent types is the gap in the completeness argument.
    */
  private def equivalent(t: Type): (Type, SubtypeProof, SubtypeProof) =
    if (chance(0.7)) (t, Derivation.Same, Derivation.Same)
    else {
      val v = fresh()
      val name = NonEmptyList.one(fresh())
      val vars = NonEmptyList.one(v -> (Kind.Type: Kind))
      val w = NonEmptyList.one(one(nullary).tpe: Type)
      t match {
        case _: Type.Rho if chance(0.5) =>
          (Type.exists(vars, t), Derivation.ExistsRight(w, Derivation.Same), Derivation.ExistsLeft(name, Derivation.Same))
        case _ =>
          (Type.forAll(vars, t), Derivation.ForallRight(name, Derivation.Same), Derivation.ForallLeft(w, Derivation.Same))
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
    val scope = (0 until scopeSize).map(i => Type.Var.Bound(s"r$i")).toVector
    val seed =
      if (chance(config.alternationChance)) {
        // forall k. exists a. C[...], where C is applied to types over k and a
        val k = fresh()
        val a = fresh()
        val con = one(appliedCons)
        val inner = scope :+ k :+ a
        val body = Type.applyAll(con.tpe, con.variances.map(_ => genType(inner, config.seedSize / 2, quantified = false)))
        Type.forAll(NonEmptyList.one(k -> (Kind.Type: Kind)), Type.exists(NonEmptyList.one(a -> (Kind.Type: Kind)), body))
      } else genType(scope, config.seedSize, quantified = true)
    val (left, right, proof, direction) =
      if (chance(0.5)) {
        val (r, p) = sup(scope, seed, config.fuel)
        (seed, r, p, "sup")
      } else {
        val (l, p) = sub(scope, seed, config.fuel)
        (l, seed, p, "sub")
      }
    Judgment(scope, left, right, proof, witnessTags + direction)
  }
}

object SubtypeJudgmentGen {
  def hasQuantifier(t: Type): Boolean = t match {
    case _: Type.ForAll | _: Type.Exists => true
    case Type.TyApply(on, arg)           => hasQuantifier(on) || hasQuantifier(arg)
    case _                               => false
  }

  /** Subterms of `t` in argument positions, and `t` itself, that mention no
    * variable bound inside `t`. Any of them can be abstracted to a new
    * variable bound outside `t`.
    */
  def abstractable(t: Type): Vector[Type] = {
    val out = Vector.newBuilder[Type]
    def loop(t: Type, inner: Set[Type.Var.Bound]): Unit = {
      if (!Type.freeBoundTyVars(t :: Nil).exists(inner)) out += t
      t match {
        case Type.ForAll(vs, in) => loop(in, inner ++ vs.iterator.map(_._1))
        case Type.Exists(vs, in) => loop(in, inner ++ vs.iterator.map(_._1))
        case ta: Type.TyApply    => Type.unapplyAll(ta)._2.foreach(loop(_, inner))
        case _                   => ()
      }
    }
    loop(t, Set.empty)
    out.result().distinct
  }

  def countOccurrences(t: Type, target: Type): Int =
    if (t == target) 1
    else t match {
      case Type.ForAll(_, in) => countOccurrences(in, target)
      case Type.Exists(_, in) => countOccurrences(in, target)
      case ta: Type.TyApply   => Type.unapplyAll(ta)._2.iterator.map(countOccurrences(_, target)).sum
      case _                  => 0
    }

  /** `t` with the occurrences of `target` whose index is in `chosen`
    * replaced by `v`. Occurrences are numbered left to right.
    */
  def replace(t: Type, target: Type, v: Type.TyVar, chosen: Set[Int]): Type = {
    var idx = 0
    def loop(t: Type): Type =
      if (t == target) {
        val i = idx
        idx += 1
        if (chosen(i)) v else t
      } else t match {
        case Type.ForAll(vs, in) =>
          loop(in) match {
            case rho: Type.Rho => Type.ForAll(vs, rho)
            case other         => sys.error(s"replace made a forall body that is not a rho: $other")
          }
        case Type.Exists(vs, in) =>
          loop(in) match {
            case body: Type.ExistsBody => Type.Exists(vs, body)
            case other => sys.error(s"replace made an exists body that is an exists: $other")
          }
        case ta: Type.TyApply =>
          val (head, args) = Type.unapplyAll(ta)
          Type.applyAll(head, args.map(loop))
        case leaf => leaf
      }
    loop(t)
  }

  /** A type constructor whose parameters all have kind `*`, with their
    * variances.
    */
  final case class Con(tpe: Type.TyConst, variances: List[Variance])

  final case class Config(
      fuel: Int,
      seedSize: Int,
      quantifierChance: Double,
      polytypeWitnessChance: Double,
      alternationChance: Double
  )

  object Config {
    /** Monotype witnesses only, and proofs of up to about six rules. */
    val default: Config = Config(
      fuel = 6,
      seedSize = 4,
      quantifierChance = 0.3,
      polytypeWitnessChance = 0.0,
      alternationChance = 0.3
    )
  }

  /** The number of quantifier nodes in `t`, in the order rewriteNode counts
    * them.
    */
  def quantifierNodes(t: Type): Int = t match {
    case Type.ForAll(_, in) => 1 + quantifierNodes(in)
    case Type.Exists(_, in) => 1 + quantifierNodes(in)
    case ta: Type.TyApply   => Type.unapplyAll(ta)._2.iterator.map(quantifierNodes).sum
    case _                  => 0
  }

  /** `t` with its `target`-th quantifier node, in preorder, replaced by
    * `f` of it. None if there is no such node or `f` declines.
    */
  def rewriteNode(t: Type, target: Int)(f: Type => Option[Type]): Option[Type] = {
    var idx = 0
    var failed = false
    def loop(t: Type): Type = t match {
      case q @ (_: Type.ForAll | _: Type.Exists) =>
        val here = idx
        idx += 1
        if (here == target) f(q).getOrElse { failed = true; q }
        else q match {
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
    case Type.ForAll(vs, in) => vs.iterator.map(_._1).toSet ++ allBound(in)
    case Type.Exists(vs, in) => vs.iterator.map(_._1).toSet ++ allBound(in)
    case Type.TyApply(on, arg) => allBound(on) ++ allBound(arg)
    case Type.TyVar(b: Type.Var.Bound) => Set(b)
    case _ => Set.empty
  }

  private def quantify(q: Type, vs: NonEmptyList[(Type.Var.Bound, Kind)], in: Type): Type =
    q match {
      case _: Type.ForAll => Type.forAll(vs, in)
      case _              => Type.exists(vs, in)
    }

  private def body(q: Type): Option[(NonEmptyList[(Type.Var.Bound, Kind)], Type)] = q match {
    case Type.ForAll(vs, in) => Some((vs, in))
    case Type.Exists(vs, in) => Some((vs, in))
    case _                   => None
  }

  /** A pair near `j` that may or may not hold: one change that keeps most
    * of a proof and can break one of its side conditions. Returns the name
    * of the change and the pair.
    *
    *   - merge: under a quantifier, replace some occurrences of a subterm
    *     with one of its variables. On `exists b, c. (b -> c, c -> b)` with
    *     `c` for `b` this gives the judgment of issue #2588.
    *   - unshare: replace one of several occurrences of a bound variable
    *     with a new variable bound at the same place.
    *   - flip: turn a forall into an exists or the other way.
    *   - drop: remove a binder, putting Int for its variable.
    *   - swap-head: change a type constructor to another of the same arity.
    */
  def mutate(rnd: Random, j: Judgment, cons: Vector[Con]): Option[(String, Type, Type)] = {
    val onLeft = rnd.nextBoolean()
    val t = if (onLeft) j.left else j.right
    val avoid = allBound(j.left) ++ allBound(j.right)
    val freshName = Iterator.from(0).map(i => Type.Var.Bound(s"m$i")).filterNot(avoid).next()
    def one[A](as: IndexedSeq[A]): A = as(rnd.nextInt(as.length))
    def atRandomNode(f: Type => Option[Type]): Option[Type] = {
      val n = quantifierNodes(t)
      if (n == 0) None else rewriteNode(t, rnd.nextInt(n))(f)
    }

    val op = one(Vector("merge", "merge", "merge", "unshare", "flip", "drop", "swap-head"))
    val mutated: Option[Type] = op match {
      case "merge" =>
        atRandomNode { q =>
          body(q).flatMap { case (vs, in) =>
            val v = one(vs.toList.toVector)._1
            val targets = abstractable(in).filter(_ != Type.TyVar(v))
            if (targets.isEmpty) None
            else {
              val target = one(targets)
              val n = countOccurrences(in, target)
              val chosen = (0 until n).filter(_ => rnd.nextBoolean()).toSet match {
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
            val shared = vs.toList.filter { case (v, _) => countOccurrences(in, Type.TyVar(v)) >= 2 }
            if (shared.isEmpty) None
            else {
              val (v, k) = one(shared.toVector)
              val n = countOccurrences(in, Type.TyVar(v))
              val split = replace(in, Type.TyVar(v), Type.TyVar(freshName), Set(rnd.nextInt(n)))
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
          body(q).map { case (vs, in) =>
            val (v, _) = vs.head
            val in1 = Type.substituteVar(in, Map((v: Type.Var) -> (Type.IntType: Type)))
            NonEmptyList.fromList(vs.tail).fold(in1)(quantify(q, _, in1))
          }
        }
      case _ =>
        val heads = cons.filter(_.variances.nonEmpty)
        def swaps(t: Type): Int = t match {
          case Type.ForAll(_, in) => swaps(in)
          case Type.Exists(_, in) => swaps(in)
          case ta: Type.TyApply   =>
            val (h, args) = Type.unapplyAll(ta)
            (if (heads.exists(_.tpe == h)) 1 else 0) + args.iterator.map(swaps).sum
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
            case ta: Type.TyApply =>
              val (h, args) = Type.unapplyAll(ta)
              val args1 = args.map(loop)
              heads.find(_.tpe == h) match {
                case Some(con) =>
                  val here = idx
                  idx += 1
                  if (here != target) Type.applyAll(h, args1)
                  else {
                    val same = heads.filter(c => c.variances.length == con.variances.length && c.tpe != con.tpe)
                    if (same.isEmpty) Type.applyAll(h, args1) else Type.applyAll(one(same).tpe, args1)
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
      scope: Vector[Type.Var.Bound],
      left: Type,
      right: Type,
      proof: SubtypeProof,
      tags: Set[String]
  ) {
    def scopeKinds: Map[Type.Var.Bound, Kind] = scope.iterator.map(_ -> (Kind.Type: Kind)).toMap
  }

  /** The constructors of `kinds` among `names` whose parameters are all of
    * kind `*`.
    */
  def constructors(kinds: Map[Type.Const.Defined, Kind], names: Set[String]): Vector[Con] = {
    def variances(k: Kind): Option[List[Variance]] = k match {
      case Kind.Type => Some(Nil)
      case Kind.Cons(Kind.Arg(v, Kind.Type), rest) => variances(rest).map(v :: _)
      case _ => None
    }
    kinds.iterator.collect {
      case (d, k) if names(d.name.asString) =>
        variances(k).map(vs => Con(Type.TyConst(d), vs))
    }.flatten.toVector.sortBy(_.tpe.tpe.toDefined.name.asString)
  }
}
