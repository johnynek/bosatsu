package dev.bosatsu.rankn

import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Kind, PackageName, TypeName, Variance}
import scala.util.Random

/** Random kinds and types in which every kind and every well-kinded type has a
  * nonzero probability.
  *
  * SubtypeJudgmentGen.genType draws a binder's kind from four kinds, writes one
  * binder for each quantifier, applies a constructor of a higher kind to its
  * first argument at most, and can only use the type constructors it is given.
  * This generator has none of those limits:
  *
  *   - a kind has any number of arguments, each of any variance and of any kind
  *     (genKind);
  *   - a quantifier binds one to three variables of any kinds, and its body is
  *     any type of kind `*`, so quantifiers nest and alternate in any order and
  *     occur under arguments of every variance;
  *   - a type of a higher kind is a variable, a constructor, or a head applied
  *     to any proper prefix of its arguments;
  *   - where a type constructor of some kind is wanted, a struct of that kind
  *     can be declared (declare). Every kind has a type for this reason:
  *     `struct K[p0: -*, p1: +(* -> *)](n: Int)` has the kind
  *     `-* -> +(* -> *) -> *`.
  *
  * A quantifier is only written at kind `*`, which is the language: there are
  * no type lambdas. Aliases are not generated here.
  *
  * Termination. A kind has another argument with probability `kindArgChance`,
  * and an argument at depth d below the kind that was asked for is not `*` with
  * probability `higherOrderChance / (d + 1)`. So the expected number of
  * arguments that are not `*` is less than one at every depth and falls with
  * the depth, and genKind ends with probability one. A type is built with a
  * size that every recursive call lowers, and at size zero or less only a leaf
  * is made: a variable, a constructor, or a newly declared struct, none of
  * which recurses.
  */
final class FullTypeGen(
    rnd: Random,
    initial: Vector[SubtypeJudgmentGen.Con],
    pack: PackageName,
    config: FullTypeGen.Config
) {
  import FullTypeGen._
  import SubtypeJudgmentGen.{Con, params}

  /** The type variables in scope, newest last, with their kinds. */
  type Scope = Vector[(Type.Var.Bound, Kind)]

  private var nextName = 0
  private var nextStruct = 0
  private var declaredRev: List[Declared] = Nil
  private var cons: Vector[Con] = initial

  private val taken: Set[String] =
    initial.iterator.map(_.tpe.tpe.toDefined.name.asString).toSet

  /** A variable name no binder made by this generator has yet. */
  def fresh(): Type.Var.Bound = {
    val n = nextName
    nextName += 1
    Type.Var.Bound(s"t$n")
  }

  /** The structs declared so far, oldest first. */
  def declared: Vector[Declared] = declaredRev.reverse.toVector

  /** The source of the structs declared so far, to put in front of a program
    * that uses the generated types.
    */
  def preamble: String = declared.iterator.map(_.source + "\n").mkString

  /** The constructors a type can use now: the given ones and the declared ones.
    */
  def constructors: Vector[Con] = cons

  private def one[A](as: IndexedSeq[A]): A = as(rnd.nextInt(as.length))

  private def chance(p: Double): Boolean = rnd.nextDouble() < p

  def genVariance(): Variance = one(variances)

  /** Any kind. See the class comment for why this ends. */
  def genKind(): Kind = kindAt(0)

  private def kindAt(depth: Int): Kind =
    if (chance(config.kindArgChance)) {
      val argKind =
        if (chance(config.higherOrderChance / (depth + 1).toDouble))
          kindAt(depth + 1)
        else Kind.Type
      Kind.Cons(argKind.withVar(genVariance()), kindAt(depth))
    } else Kind.Type

  /** A kind that is not `*`. */
  def genHigherKind(): Kind.Cons =
    genKind() match {
      case c: Kind.Cons => c
      case Kind.Type => Kind.Cons(Kind.Type.withVar(genVariance()), genKind())
    }

  /** Some kind a type can have where `kind` is expected:
    * `Kind.leftSubsumesRight(kind, genSubKind(kind))` holds. An argument can
    * have a smaller variance and a wider kind, and the result a narrower one.
    */
  def genSubKind(kind: Kind): Kind =
    kind match {
      case Kind.Type                      => Kind.Type
      case Kind.Cons(Kind.Arg(v, a), res) =>
        val v1 = if (chance(config.otherKindChance)) one(subVariances(v)) else v
        Kind.Cons(genSuperKind(a).withVar(v1), genSubKind(res))
    }

  /** Some kind that accepts every type of kind `kind`:
    * `Kind.leftSubsumesRight(genSuperKind(kind), kind)` holds.
    */
  def genSuperKind(kind: Kind): Kind =
    kind match {
      case Kind.Type                      => Kind.Type
      case Kind.Cons(Kind.Arg(v, a), res) =>
        val v1 =
          if (chance(config.otherKindChance)) one(superVariances(v)) else v
        Kind.Cons(genSubKind(a).withVar(v1), genSuperKind(res))
    }

  /** Declare a struct of kind `kind`, which a type made after this can use.
    *
    * The struct has one Int field and uses none of its parameters. Kind
    * inference gives a parameter with a declared kind exactly that kind and
    * variance, used or not (a declaration is a constraint that the solved
    * variance equals it, and an unused parameter fits every variance), so the
    * struct's kind is `kind` itself. FullTypeGenTest checks this against
    * inference for every struct it declares.
    */
  def declare(kind: Kind): Con = {
    val name = Iterator
      .continually { val n = nextStruct; nextStruct += 1; s"K$n" }
      .filterNot(taken)
      .next()
    val ps = params(kind)
    val typeParams =
      if (ps.isEmpty) ""
      else
        ps.iterator.zipWithIndex
          .map { case (arg, i) => s"p$i: ${Kind.argDoc(arg).render(100000)}" }
          .mkString("[", ", ", "]")
    val con = Con(
      Type.TyConst(
        Type.Const.Defined(pack, TypeName(Identifier.Constructor(name)))
      ),
      kind
    )
    declaredRev =
      Declared(con, s"struct $name$typeParams(n: Int)") :: declaredRev
    cons = cons :+ con
    con
  }

  /** `n` rigid variables of any kinds, named r0, r1, ... */
  def genScope(n: Int): Scope =
    (0 until n).iterator.map(i => (Type.Var.Bound(s"r$i"), genKind())).toVector

  /** Any well-kinded type of kind `kind` over `scope`, of about `size` nodes.
    */
  def genType(scope: Scope, kind: Kind, size: Int): Type =
    kind match {
      case Kind.Type       => genStar(scope, size, None)
      case cons: Kind.Cons => genHigher(scope, cons, size)
    }

  /** The heads an application can have, with their parameters, in three groups:
    * the variables of a higher kind, the constructors given, and the structs
    * declared.
    */
  private def heads(scope: Scope): Vector[Vector[(Type, List[Kind.Arg])]] = {
    def applied(cs: Vector[Con]) = cs.collect {
      case c if !c.kind.isType => (c.tpe: Type, c.params)
    }
    val (supplied, made) = cons.splitAt(initial.length)
    Vector(
      scope.collect { case (v, k: Kind.Cons) =>
        (Type.TyVar(v): Type, params(k))
      },
      applied(supplied),
      applied(made)
    )
  }

  /** A member of one of the groups that has any, each such group as likely as
    * another. The declared structs grow in number with every type made, and
    * this keeps them from crowding out the variables and the constructors
    * given.
    */
  private def oneOfGroups[A](groups: Vector[Vector[A]]): Option[A] = {
    val nonEmpty = groups.filter(_.nonEmpty)
    if (nonEmpty.isEmpty) None else Some(one(one(nonEmpty)))
  }

  private def leaf(scope: Scope): Type = {
    def nullary(cs: Vector[Con]) = cs.collect {
      case c if c.kind.isType => c.tpe: Type
    }
    val (supplied, made) = cons.splitAt(initial.length)
    val groups = Vector(
      scope.collect { case (v, Kind.Type) => Type.TyVar(v): Type },
      nullary(supplied),
      nullary(made)
    )
    oneOfGroups(groups).filterNot(_ => chance(config.freshStructChance)) match {
      case Some(t) => t
      case None    => declare(Kind.Type).tpe
    }
  }

  private def applyTo(
      scope: Scope,
      head: Type,
      ps: List[Kind.Arg],
      size: Int
  ): Type =
    if (ps.isEmpty) head
    else {
      val argSize = (size - 1) / ps.length
      Type.applyAll(head, ps.map(p => genType(scope, p.kind, argSize)))
    }

  /** A type of kind `*`. `under` is the quantifier whose body this is, if it is
    * one: the other quantifier is then more likely than it is elsewhere, so
    * that blocks alternate, where the same one again only makes the block
    * longer.
    */
  private def genStar(
      scope: Scope,
      size: Int,
      under: Option[Type.Quantifier]
  ): Type =
    if (size <= 0) leaf(scope)
    else {
      val quantifierChance =
        under.fold(config.quantifierChance)(_ => config.alternationChance)
      val r = rnd.nextDouble()
      if (r < quantifierChance) {
        val count = 1 + (if (chance(config.blockChance))
                           1 + (if (chance(config.blockChance)) 1 else 0)
                         else 0)
        val head = (fresh(), genKind())
        val tail = List.fill(count - 1)((fresh(), genKind()))
        val vars = NonEmptyList(head, tail)
        val quantifier = under match {
          case Some(Type.Quantifier.Universal) if chance(0.75) =>
            Type.Quantifier.Existential
          case Some(Type.Quantifier.Existential) if chance(0.75) =>
            Type.Quantifier.Universal
          case _ =>
            if (chance(0.5)) Type.Quantifier.Universal
            else Type.Quantifier.Existential
        }
        val body = genStar(scope ++ vars.toList, size - 1, Some(quantifier))
        quantifier match {
          case Type.Quantifier.Universal   => Type.forAll(vars, body)
          case Type.Quantifier.Existential => Type.exists(vars, body)
        }
      } else if (
        r < quantifierChance + (1.0 - quantifierChance) * config.applyChance
      ) {
        oneOfGroups(heads(scope)).filterNot(_ =>
          chance(config.freshStructChance)
        ) match {
          case Some((head, ps)) => applyTo(scope, head, ps, size)
          case None             =>
            val con = declare(genHigherKind())
            applyTo(scope, con.tpe, con.params, size)
        }
      } else leaf(scope)
    }

  /** A type of the higher kind `kind`: a variable or a constructor whose kind
    * fits, a head applied to some of its arguments with a kind that fits left
    * over, or a struct declared for the purpose, itself or applied to its first
    * arguments.
    */
  private def genHigher(scope: Scope, kind: Kind.Cons, size: Int): Type = {
    def fits(k: Kind): Boolean = Kind.leftSubsumesRight(kind, k)
    def whole(cs: Vector[Con]): Vector[() => Type] =
      cs.collect { case c if fits(c.kind) => () => (c.tpe: Type) }
    val (supplied, made) = cons.splitAt(initial.length)
    // only with size left, so that this ends
    val partial: Vector[() => Type] =
      if (size <= 0) Vector.empty
      else
        heads(scope).flatten.flatMap { case (head, ps) =>
          (1 until ps.length).iterator.collect {
            case n if fits(Kind(ps.drop(n)*)) =>
              () => applyTo(scope, head, ps.take(n), size)
          }
        }
    val options = oneOfGroups(
      Vector(
        scope.collect { case (v, k) if fits(k) => () => (Type.TyVar(v): Type) },
        whole(supplied),
        whole(made),
        partial
      )
    )
    options.filterNot(_ => chance(config.freshStructChance)) match {
      case Some(make) => make()
      case None       =>
        val sub = genSubKind(kind)
        if (size > 0 && chance(0.5)) {
          // a struct with more parameters in front, applied to those
          val extraCount = 1 + rnd.nextInt(2)
          val extra = List.fill(extraCount) {
            val k =
              if (chance(config.higherOrderChance)) genKind() else Kind.Type
            k.withVar(genVariance())
          }
          val con = declare(extra.foldRight(sub)(Kind.Cons(_, _)))
          applyTo(scope, con.tpe, extra, size)
        } else declare(sub).tpe
    }
  }
}

object FullTypeGen {

  /** A struct the generator declared: its constructor and kind, and the line of
    * source that declares it.
    */
  final case class Declared(con: SubtypeJudgmentGen.Con, source: String)

  /** @param kindArgChance
    *   the probability that a kind has one more argument
    * @param higherOrderChance
    *   the probability that an argument of the kind asked for is not `*`; an
    *   argument d levels down is not `*` with this divided by d + 1
    * @param otherKindChance
    *   in genSubKind and genSuperKind, the probability that a variance is drawn
    *   again from the ones that fit, instead of kept
    * @param quantifierChance
    *   the probability that a type of kind `*` with size left is a quantifier
    * @param alternationChance
    *   the same for the body of a quantifier
    * @param blockChance
    *   the probability that a quantifier binds a second variable, and then a
    *   third
    * @param applyChance
    *   the probability that a type of kind `*` that is not a quantifier is an
    *   application and not a leaf
    * @param freshStructChance
    *   the probability that a struct is declared where an existing constructor
    *   or variable would do
    */
  final case class Config(
      kindArgChance: Double,
      higherOrderChance: Double,
      otherKindChance: Double,
      quantifierChance: Double,
      alternationChance: Double,
      blockChance: Double,
      applyChance: Double,
      freshStructChance: Double
  )

  object Config {
    val default: Config = Config(
      kindArgChance = 0.35,
      higherOrderChance = 0.3,
      otherKindChance = 0.3,
      quantifierChance = 0.3,
      alternationChance = 0.45,
      blockChance = 0.35,
      applyChance = 0.75,
      freshStructChance = 0.1
    )
  }

  private val variances: Vector[Variance] =
    Vector(Variance.co, Variance.contra, Variance.in, Variance.phantom)

  /** The variances a type's parameter can have where a parameter of the key's
    * variance is expected.
    */
  private val subVariances: Map[Variance, Vector[Variance]] =
    Map(
      Variance.in -> variances,
      Variance.co -> Vector(Variance.co, Variance.phantom),
      Variance.contra -> Vector(Variance.contra, Variance.phantom),
      Variance.phantom -> Vector(Variance.phantom)
    )

  /** The variances of a parameter that accept a type whose parameter has the
    * key's variance.
    */
  private val superVariances: Map[Variance, Vector[Variance]] =
    Map(
      Variance.in -> Vector(Variance.in),
      Variance.co -> Vector(Variance.co, Variance.in),
      Variance.contra -> Vector(Variance.contra, Variance.in),
      Variance.phantom -> variances
    )
}
