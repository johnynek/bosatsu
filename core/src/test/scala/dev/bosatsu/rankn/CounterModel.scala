package dev.bosatsu.rankn

import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.{Kind, Variance}
import scala.collection.mutable
import scala.util.Random

/** Refutes subtyping judgments with finite counter-models, to know that a
  * judgment does not hold without asking inference or the proof checker.
  *
  * A model is a finite distributive lattice L and a meaning for every kind:
  *
  *   - a type of kind `*` is an element of L, and `left <: right` holds in the
  *     model when left's element is below right's;
  *   - a type of kind `k1 -> k2` is a function from the meanings of k1 to the
  *     meanings of k2, ordered pointwise, that respects the variance of the
  *     parameter: any function for an invariant parameter, a constant one for a
  *     phantom parameter, an antitone one for a contravariant parameter, and
  *     for a covariant parameter one that preserves meets (taken pointwise, as
  *     the order is), and so is monotone;
  *   - `forall a: k. T` is the meet of T over every meaning of k, and
  *     `exists a: k. T` is the join.
  *
  * Every rule of SubtypeProof.Checker holds in every such model, so a judgment
  * that fails in one has no proof the checker accepts:
  *
  *   - Same: normalizing renames binders, reorders the binders of a block and
  *     drops unused ones. Meets and joins commute, and one over a constant is
  *     that constant because no kind's meaning is empty.
  *   - Apply: the prefix is below pointwise, and the function on the right is
  *     monotone, antitone or constant in its argument as its kind says. For an
  *     invariant parameter the arguments are equal.
  *   - ForallLeft and ExistsRight: the witness has a meaning of the binder's
  *     kind, and a meet is below, and a join above, each of its members. A
  *     witness of a kind the binder's kind subsumes is a function with a
  *     stronger variance on a larger domain, and its restriction is one of the
  *     binder's meanings: a constant function preserves meets and is antitone,
  *     a function of any variance is a function, and restricting two meanings
  *     to a smaller domain and then taking their meet is restricting their
  *     meet.
  *   - ForallRight and ExistsLeft: the premise holds whatever the new name
  *     means, so it holds for the meet or join over all of them.
  *   - LiftForall and Rebase: a forall moves out along a path of covariant and
  *     phantom arguments, and the path can pass through an argument of a higher
  *     kind before it reaches the forall: `F[G[forall a. T]]` to
  *     `forall a. F[G[T]]`, where `G[..]` is not of kind `*`. Each function on
  *     the path preserves meets or is constant, at every kind of argument, and
  *     so does their composite. An exists moves out only when its variable
  *     occurs covariantly in its body, and then the join is the body at the
  *     greatest meaning of the kind (the function that is constantly top),
  *     which a monotone function maps to the join.
  *   - Trans: the order is transitive.
  *
  * A covariant function need not preserve joins, and on a lattice that is not a
  * chain some do not. So `Bool -> exists a. (a, a -> Int)` is not below
  * `exists a. Bool -> (a, a -> Int)` in every model, as it must not be.
  *
  * So the answer is one-sided. Refuted means no proof exists. NotRefuted means
  * only that these models, with the interpretations tried, did not tell the two
  * types apart: the judgment can still be false. Unknown means a quantifier
  * ranged over a kind with too many meanings to list, and a meet or join over
  * part of a kind's meanings would not be sound.
  *
  * What is refuted is derivability from the checker's rules. A rule of the
  * checker that was itself unsound would hold in these models too.
  *
  * A quantifier is read only where its body has kind `*`, which is where the
  * language has one. The checker's own rewriting can leave one over a body of a
  * higher kind (Type.hoistQuantifiersCovariantDeep under an existential it
  * can't move a forall past), and a type with one is not evaluated.
  *
  * `expand` has to expand every alias the checker's Same rule expands, since a
  * model gives a meaning only to a type constructor. The identity will do where
  * the types have no alias.
  */
final class CounterModel(
    kindOfConst: Type.TyConst => Option[Kind],
    expand: Type => Type,
    spaces: CounterModel.Spaces
) {
  import CounterModel._

  /** Look for a model where `left <: right` fails, with `trials`
    * interpretations of the constructors and of the variables in `scope` on
    * each lattice.
    */
  def refute(
      left: Type,
      right: Type,
      scope: List[(Type.Var.Bound, Kind)],
      rnd: Random,
      trials: Int
  ): Verdict = {
    val l = expand(left)
    val r = expand(right)
    var evaluated = false
    var found: Option[Verdict.Refuted] = None
    val spaceIt = spaces.all.iterator
    while (found.isEmpty && spaceIt.hasNext) {
      val space = spaceIt.next()
      val budget = new Budget(maxSteps)
      var i = 0
      // a kind too large to list on this lattice stays too large, and so
      // does a type too big to evaluate
      var usable = true
      while (found.isEmpty && usable && i < trials) {
        i += 1
        val interp = new Interpretation(space, rnd, kindOfConst, budget)
        val env = scope.iterator.map { case (b, k) =>
          (b, interp.sample(k))
        }.toMap
        (interp.eval(l, env), interp.eval(r, env)) match {
          case (Some(El(a)), Some(El(b))) =>
            evaluated = true
            if (!space.lattice.leq(a, b))
              found = Some(Verdict.Refuted(space.lattice.name, a, b))
          case _ => usable = false
        }
      }
    }
    found.getOrElse(if (evaluated) Verdict.NotRefuted else Verdict.Unknown)
  }
}

object CounterModel {
  enum Verdict derives CanEqual {

    /** `left <: right` fails in a model on `lattice`, where left is the element
      * `left` and right is `right`.
      */
    case Refuted(lattice: String, left: Int, right: Int)
    case NotRefuted
    case Unknown

    def isRefuted: Boolean = this match {
      case Refuted(_, _, _) => true
      case _                => false
    }
  }

  /** A finite lattice on the elements 0 until size, given by its order. */
  final class Lattice(
      val name: String,
      val size: Int,
      below: (Int, Int) => Boolean
  ) {
    private val elems = (0 until size).toVector
    private val leqTable: Vector[Vector[Boolean]] =
      elems.map(a => elems.map(b => below(a, b)))
    def leq(a: Int, b: Int): Boolean = leqTable(a)(b)

    // the greatest of the lower bounds of a and b, and the least of the upper
    private def bound(a: Int, b: Int, up: Boolean): Int = {
      def ord(x: Int, y: Int) = if (up) leq(y, x) else leq(x, y)
      val bounds = elems.filter(c => ord(c, a) && ord(c, b))
      bounds.find(c => bounds.forall(ord(_, c))) match {
        case Some(c) => c
        case None    => sys.error(s"$name is not a lattice at $a and $b")
      }
    }
    private val meetTable: Vector[Vector[Int]] =
      elems.map(a => elems.map(b => bound(a, b, up = false)))
    private val joinTable: Vector[Vector[Int]] =
      elems.map(a => elems.map(b => bound(a, b, up = true)))
    def meet(a: Int, b: Int): Int = meetTable(a)(b)
    def join(a: Int, b: Int): Int = joinTable(a)(b)
    val bottom: Int = elems.reduce(meet)
    val top: Int = elems.reduce(join)

    /** `x ↦ a ∧ x` and `x ↦ a ∨ x` preserve meets only in a distributive
      * lattice, which Interpretation.separable relies on.
      */
    def isDistributive: Boolean =
      elems.forall(a =>
        elems.forall(b =>
          elems.forall(c => join(a, meet(b, c)) == meet(join(a, b), join(a, c)))
        )
      )
  }

  val chain2: Lattice = new Lattice("the two element chain", 2, _ <= _)
  val chain3: Lattice = new Lattice("the three element chain", 3, _ <= _)

  /** The subsets of a two element set: 0 and 3 are bottom and top, and 1 and 2
    * are not comparable. A monotone function on it need not preserve joins.
    */
  val diamond: Lattice =
    new Lattice("the four element diamond", 4, (a, b) => (a & b) == a)

  val lattices: List[Lattice] = chain2 :: diamond :: chain3 :: Nil

  /** The meaning of a type: an element of the lattice at kind `*`, and a
    * function at a higher kind.
    */
  sealed abstract class Sem
  final case class El(value: Int) extends Sem
  final class Fn(val apply: Sem => Sem) extends Sem

  /** At most this many functions are tried when listing the meanings of a kind.
    * A function of n arguments into m values is one of m^n, so this also keeps
    * the domain of a listed function to a handful of meanings.
    */
  private val maxCandidates = 20000

  /** At most this many quantifier bodies are evaluated on one lattice for one
    * judgment, over all the interpretations tried.
    */
  private val maxSteps = 60000

  /** Counts the quantifier bodies evaluated, down from a limit. */
  final class Budget(private var left: Int) {
    def spend(): Boolean = { left -= 1; left >= 0 }
  }

  /** The meanings of every kind on each lattice. Listing them is the costly
    * part and depends on nothing else, so one of these should serve every
    * CounterModel a suite makes. It is not safe to share between threads.
    */
  final class Spaces {
    val all: List[Space] = lattices.map(new Space(_))
  }

  private given Ordering[Kind] = Order[Kind].toOrdering

  /** The meanings of each kind on one lattice. They don't depend on how the
    * constructors are interpreted, so one Space serves every interpretation.
    */
  final class Space(val lattice: Lattice) {
    require(lattice.isDistributive, s"${lattice.name} is not distributive")

    private val domains = mutable.TreeMap.empty[Kind, Option[Domain]]

    /** Every meaning of `kind`, or None when there are too many to list. */
    def domain(kind: Kind): Option[Domain] =
      domains.get(kind) match {
        case Some(d) => d
        case None    =>
          val d = kind match {
            case Kind.Type =>
              val elems = (0 until lattice.size).toVector
              Some(new Domain(elems.map(El(_)), elems.map(Vector(_))))
            case Kind.Cons(arg, rest) => functions(arg, rest)
          }
          domains.update(kind, d)
          d
      }

    /** What `x` is as a meaning of `kind`: its values on every meaning of the
      * parameters, in the order domain lists them. Two meanings with one key
      * are the same function there. `x` can be a function on a larger domain,
      * of a kind `kind` subsumes, and the key is of its restriction.
      */
    def key(x: Sem, kind: Kind): Vector[Int] =
      (x, kind) match {
        case (El(v), Kind.Type)             => Vector(v)
        case (fn: Fn, Kind.Cons(arg, rest)) =>
          domain(arg.kind) match {
            case Some(d) => d.elems.flatMap(a => key(fn.apply(a), rest))
            case None    =>
              sys.error(
                s"no key at a kind with an unlisted parameter: ${show(kind)}"
              )
          }
        case _ => sys.error(s"a meaning of the wrong kind for ${show(kind)}")
      }

    // the order on the meanings of one kind is pointwise, so it is the
    // order of their keys
    private def below(x: Vector[Int], y: Vector[Int]): Boolean =
      x.indices.forall(i => lattice.leq(x(i), y(i)))

    private def functions(arg: Kind.Arg, rest: Kind): Option[Domain] =
      for {
        from <- domain(arg.kind)
        to <- domain(rest)
        if math.pow(
          to.size.toDouble,
          from.size.toDouble
        ) <= maxCandidates.toDouble
      } yield {
        val n = from.size
        val m = to.size
        val below1 =
          Vector.tabulate(n, n)((i, j) => below(from.keys(i), from.keys(j)))
        val below2 =
          Vector.tabulate(m, m)((i, j) => below(to.keys(i), to.keys(j)))
        def antitone(t: Vector[Int]): Boolean =
          (0 until n).forall(i =>
            (0 until n).forall(j => !below1(i)(j) || below2(t(j))(t(i)))
          )
        // only a covariant parameter needs the meets
        lazy val meet1 = meets(from, arg.kind)
        lazy val meet2 = meets(to, rest)
        def preservesMeets(t: Vector[Int]): Boolean =
          (0 until n).forall(i =>
            (0 until n).forall(j => t(meet1(i)(j)) == meet2(t(i))(t(j)))
          )
        val valid: Vector[Int] => Boolean = arg.variance match {
          case Variance.Invariant     => _ => true
          case Variance.Phantom       => t => t.forall(_ == t.head)
          case Variance.Contravariant => antitone
          // at every kind of argument: a forall can move out through a
          // covariant argument of a higher kind too (see the class comment).
          // A function that preserves meets is monotone.
          case Variance.Covariant => preservesMeets
        }
        val chosen = tables(n, m).filter(valid).toVector
        val elems = chosen.map { t =>
          new Fn(x =>
            from.index.get(key(x, arg.kind)) match {
              case Some(i) => to.elems(t(i))
              case None    =>
                sys.error(
                  s"an argument that is no meaning of ${show(arg.kind)}"
                )
            }
          ): Sem
        }
        new Domain(elems, chosen.map(t => t.flatMap(to.keys(_))))
      }

    /** The index in `d` of the meet of each two of its members. The meanings of
      * a kind are closed under the pointwise meet, whatever the variances: the
      * meet of two constant, antitone or meet-preserving functions is one too.
      * Its key is the meet of the keys.
      */
    private def meets(d: Domain, kind: Kind): Vector[Vector[Int]] =
      Vector.tabulate(d.size, d.size) { (i, j) =>
        val k = d
          .keys(i)
          .indices
          .toVector
          .map(x => lattice.meet(d.keys(i)(x), d.keys(j)(x)))
        d.index.get(k) match {
          case Some(found) => found
          case None        =>
            sys.error(
              s"the meanings of ${show(kind)} are not closed under meets"
            )
        }
      }

    /** Every function from 0 until n to 0 until m, as a table. */
    private def tables(n: Int, m: Int): Iterator[Vector[Int]] =
      (0 until n).foldLeft(Iterator.single(Vector.empty[Int])) { (acc, _) =>
        acc.flatMap(t => (0 until m).iterator.map(t :+ _))
      }
  }

  /** The meanings of one kind, each with its key (see Space.key). */
  final class Domain(val elems: Vector[Sem], val keys: Vector[Vector[Int]]) {
    def size: Int = elems.length
    lazy val index: Map[Vector[Int], Int] = keys.iterator.zipWithIndex.toMap
  }

  /** One choice of a meaning for each constructor, on one lattice. */
  final class Interpretation(
      space: Space,
      rnd: Random,
      kindOfConst: Type.TyConst => Option[Kind],
      budget: Budget
  ) {
    private val lattice = space.lattice
    private val constructors = mutable.Map.empty[Type.TyConst, Option[Sem]]

    /** A meaning of `kind`: any of them when they can be listed, and otherwise
      * one built from meanings of smaller kinds (separable).
      */
    def sample(kind: Kind): Sem =
      space.domain(kind) match {
        case Some(d) => d.elems(rnd.nextInt(d.size))
        case None    => separable(kind)
      }

    // a function on the lattice with the variance of one parameter
    private def unary(variance: Variance): Int => Int = {
      val d = space.domain(Kind(Kind.Type.withVar(variance))) match {
        case Some(fns) => fns
        case None      =>
          sys.error("the functions on a lattice can always be listed")
      }
      // the key of a function on the lattice is its table
      val table = d.keys(rnd.nextInt(d.size))
      table(_)
    }

    /** A meaning of a kind with at least one parameter that reads each argument
      * through its own function to the lattice and combines the results with
      * meets and joins.
      *
      * It respects each parameter's variance. An argument of kind `*` goes
      * through a function of that variance on the lattice. An argument of a
      * higher kind is first applied to fixed arguments, which preserves the
      * pointwise meet of two such arguments, and then goes through such a
      * function. And `x ↦ a ∧ x` and `x ↦ a ∨ x` are monotone and, the lattice
      * being distributive, preserve meets.
      */
    private def separable(kind: Kind): Sem = {
      val probes: List[Sem => Int] = kind.toArgs.map { arg =>
        val u = unary(arg.variance)
        val points = arg.kind.toArgs.map(a => sample(a.kind))
        (x: Sem) =>
          points.foldLeft(x) {
            case (fn: Fn, p) => fn.apply(p)
            case (El(_), _)  =>
              sys.error(s"an argument that is no meaning of ${show(arg.kind)}")
          } match {
            case El(v) => u(v)
            case _: Fn =>
              sys.error(s"an argument that is no meaning of ${show(arg.kind)}")
          }
      }
      val joins: List[Boolean] = probes.map(_ => rnd.nextBoolean())
      val start = rnd.nextInt(lattice.size)
      def loop(todo: List[(Sem => Int, Boolean)], acc: Int): Sem =
        todo match {
          case Nil                   => El(acc)
          case (probe, join) :: rest =>
            new Fn(x =>
              loop(
                rest,
                if (join) lattice.join(acc, probe(x))
                else lattice.meet(acc, probe(x))
              )
            )
        }
      loop(probes.zip(joins), start)
    }

    private def constructor(tc: Type.TyConst): Option[Sem] =
      constructors.getOrElseUpdate(tc, kindOfConst(tc).map(sample))

    /** The meaning of `t`, a well-kinded type whose free variables are in
      * `env`. None when a quantifier ranges over a kind whose meanings can't be
      * listed or has a body that is not of kind `*`, a constructor has no kind,
      * or the type is too big to evaluate.
      */
    def eval(t: Type, env: Map[Type.Var.Bound, Sem]): Option[Sem] =
      evalIn(t, env)

    private def evalIn(t: Type, env: Map[Type.Var.Bound, Sem]): Option[Sem] =
      t match {
        case tc: Type.TyConst               => constructor(tc)
        case Type.TyVar(b: Type.Var.Bound)  => env.get(b)
        case Type.TyVar(_) | Type.TyMeta(_) => None
        case Type.TyApply(on, arg)          =>
          for {
            f <- evalIn(on, env)
            a <- evalIn(arg, env)
          } yield f match {
            case fn: Fn => fn.apply(a)
            case El(_)  => sys.error(s"an application of a type of kind *")
          }
        case Type.ForAll(vars, in) => quantify(vars, in, env, universal = true)
        case Type.Exists(vars, in) => quantify(vars, in, env, universal = false)
      }

    private def quantify(
        vars: NonEmptyList[(Type.Var.Bound, Kind)],
        in: Type,
        env: Map[Type.Var.Bound, Sem],
        universal: Boolean
    ): Option[Sem] = {
      // the meet is over every assignment of the binders, so once it is
      // bottom, or the join is top, nothing changes it
      val (start, done) =
        if (universal) (lattice.top, lattice.bottom)
        else (lattice.bottom, lattice.top)
      def loop(
          todo: List[(Type.Var.Bound, Kind)],
          env: Map[Type.Var.Bound, Sem],
          acc: Int
      ): Option[Int] =
        todo match {
          case Nil =>
            if (!budget.spend()) None
            else
              evalIn(in, env).flatMap {
                case El(v) =>
                  Some(
                    if (universal) lattice.meet(acc, v)
                    else lattice.join(acc, v)
                  )
                // not a type of the language (see the class comment)
                case _: Fn => None
              }
          case (b, k) :: rest =>
            space.domain(k).flatMap { d =>
              d.elems.foldLeft(Option(acc)) {
                case (Some(a), x) if a != done =>
                  loop(rest, env.updated(b, x), a)
                case (other, _) => other
              }
            }
        }
      loop(vars.toList, env, start).map(El(_))
    }
  }

  private def show(kind: Kind): String = Kind.toDoc(kind).render(80)
}
