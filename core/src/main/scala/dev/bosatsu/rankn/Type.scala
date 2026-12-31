package dev.bosatsu.rankn

import cats.data.NonEmptyList
import cats.parse.{Parser => P, Numbers}
import cats.{Applicative, Eval, Monad, Order, Show}
import org.typelevel.paiges.{Doc, Document}
import dev.bosatsu.{
  Kind,
  PackageName,
  Lit,
  TypeName,
  Identifier,
  Parser,
  PredefName,
  ReservedPackage,
  TypeParser,
  Require,
  Variance
}
import dev.bosatsu.hashing.{Algo, Hashable}
import dev.bosatsu.graph.Memoize.memoizeDagHashedConcurrent
import scala.collection.immutable.{SortedSet, SortedMap}
import scala.util.hashing.MurmurHash3

import cats.implicits._

sealed abstract class Type extends Product derives CanEqual {
  // Type nodes are immutable and heavily used as map/set keys; cache once.
  final override val hashCode: Int =
    MurmurHash3.caseClassHash(this: @unchecked)

  def sameAs(that: Type): Boolean = Type.sameType(this, that)

  def normalize: Type

  // This describes the syntax, so a solved metavariable still counts.
  private[rankn] def containsMeta: Boolean
}

object Type {

  given Show[Type] with {
    def show(t: Type): String =
      fullyResolvedDocument.document(t).render(80)
  }

  final private case class ExitBound(vars: List[Type.Var.Bound])

  /** A type with no forall at its root. Existential quantification is allowed,
    * and an exists may be over a forall. So normalizing a Rho can give a
    * forall: `exists b. forall a. T` where `b` is unused is `forall a. T`.
    */
  sealed abstract class Rho extends Type

  object Rho {
    implicit val orderRho: Order[Rho] =
      new Order[Rho] {
        def compare(a: Rho, b: Rho): Int =
          (a, b) match {
            case (TyConst(a), TyConst(b)) =>
              Ordering[Const].compare(a, b)
            case (TyConst(_), _)        => -1
            case (TyVar(v0), TyVar(v1)) =>
              Ordering[Var].compare(v0, v1)
            case (TyVar(_), TyConst(_))   => 1
            case (TyVar(_), _)            => -1
            case (TyMeta(m0), TyMeta(m1)) =>
              Meta.orderingMeta.compare(m0, m1)
            case (TyMeta(_), TyApply(_, _))         => -1
            case (TyMeta(_), Exists(_, _))          => -1
            case (TyMeta(_), _)                     => 1
            case (TyApply(a0, b0), TyApply(a1, b1)) =>
              val c = Type.typeOrder.compare(a0, a1)
              if (c == 0) Type.typeOrder.compare(b0, b1) else c
            case (TyApply(_, _), Exists(_, _))      => -1
            case (TyApply(_, _), _)                 => 1
            case (Exists(v0, in0), Exists(v1, in1)) =>
              val c = Order[NonEmptyList[(Var.Bound, Kind)]].compare(v0, v1)
              if (c == 0) Type.typeOrder.compare(in0, in1) else c
            case (Exists(_, _), _) => 1
          }
      }

    implicit val orderingRho: Ordering[Rho] = orderRho.toOrdering
  }

  sealed abstract class Leaf extends Rho {
    override def normalize: Leaf = this
  }

  /** Tau is defined in its own object, so that it is opaque in the rest of this
    * file and only the definitions here can see it is a Rho. Use it through the
    * export, as Type.Tau. (The object can't be private: inline methods of Tau
    * refer to it from other files.)
    */
  object TauScope {

    /** A monotype: no forall or exists anywhere. Every Leaf is a Tau, and a
      * TyApply is one when its parts are.
      *
      * This is a property of the syntax, and an alias is a TyConst, so it is a
      * Leaf: with `type Poly = forall a. a -> a`, both `Poly` and `Int -> Poly`
      * are taus here, though each stands for a type with a forall, and an alias
      * can hide an exists the same way. So a type being a Tau does not mean the
      * type it stands for has no quantifier, and expanding the alias at its
      * head (Infer.Env.normalizeAliasHead) does not show it, since the alias
      * can be in an argument. An alias given fewer arguments than it has
      * parameters is a type lambda, which expanding aliases leaves as it is,
      * and it can hide a quantifier too: with
      * `type Wrap[a] = forall b. b -> a`, `Wrap` has kind `* -> *` and is
      * `λa. forall b. b -> a`. Code that relies on a Tau having no quantifier
      * must check the aliases it names first, as unification does before it
      * solves a meta (Infer.Env.isTauThroughAliases).
      *
      * A meta is only ever solved to a Tau. As in Peyton Jones et al.,
      * "Practical type inference for arbitrary-rank types" (section 5.7), that
      * makes what inference finds independent of the order it checks things in:
      * subsumption between two taus is their equality, so when two uses of a
      * meta are checked, solving it by either one and checking the other
      * against that solution gives the same answer. An exists would break this,
      * since packing makes (Int, Int -> Int) a subtype of exists a. (a, a ->
      * Int) but not the reverse.
      */
    opaque type Tau <: Leaf | TyApply = Leaf | TyApply

    object Tau {
      given Order[Tau] = Rho.orderRho.narrow[Tau]

      def tauConst(c: Const): Tau = TyConst(c)
      def tauVar(v: Var): Tau = TyVar(v)
      def tauMeta(m: Meta): Tau = TyMeta(m)

      inline def apply(l: Leaf): Tau = l

      opaque type TauApply <: Tau = TyApply
      implicit class TauApplyMethods(private val ta: TauApply) extends AnyVal {
        inline def on: Tau = ta.on
        inline def arg: Tau =
          // This cast is safe because TauApply is a Tau
          ta.arg.asInstanceOf[Leaf | TyApply]

        inline def toTyApply: TyApply = ta
      }

      object TauApply {
        def apply(on: Leaf | TauApply, arg: Tau): TauApply =
          TyApply(on, arg)

        // a scala3 zero allocation match result
        class TauApplyMatch(tau: Tau) extends AnyVal {
          def isEmpty: Boolean = !tau.isInstanceOf[TyApply]
          def get: TauApply = tau.asInstanceOf[TyApply]
        }

        def unapply(t: Tau): TauApplyMatch = new TauApplyMatch(t)
      }

      /** True if no forall or exists is written anywhere in t. Aliases are not
        * expanded, so an alias of a quantified type passes (see Tau).
        */
      def isTau(t: Type): Boolean = {
        @annotation.tailrec
        def loop(ts: List[Type]): Boolean =
          ts match {
            case (_: Leaf) :: rest        => loop(rest)
            case TyApply(on, arg) :: rest =>
              loop(on :: arg :: rest)
            case (_: (ForAll | Exists)) :: _ => false
            case Nil                         => true
          }

        // unification asks this of every type it meets a meta with, so a
        // Leaf is answered without allocating
        t match {
          case _: Leaf              => true
          case TyApply(t1, t2)      => loop(t1 :: t2 :: Nil)
          case _: (ForAll | Exists) => false
        }
      }

      // a scala3 zero allocation match result
      class TauMatch(t: Type) extends AnyVal {
        def isEmpty: Boolean = !isTau(t)
        def get: Tau = t.asInstanceOf[Leaf | TyApply]
      }

      def unapply(t: Type): TauMatch = new TauMatch(t)

      /** Resolve known meta variables nested inside a Tau. The result is a Tau:
        * zonking only replaces metas with taus.
        */
      def zonkMeta[F[_]: Applicative](t: Tau)(
          mfn: Meta => F[Option[Tau]]
      ): F[Tau] =
        zonkLeafApplyMeta(t)(mfn)
    }
  }

  export TauScope.Tau

  case class TyConst(tpe: Const) extends Leaf {
    private[rankn] def containsMeta: Boolean = false
  }
  case class TyVar(toVar: Var) extends Leaf {
    private[rankn] def containsMeta: Boolean = false
  }
  case class TyMeta(toMeta: Meta) extends Leaf {
    private[rankn] def containsMeta: Boolean = true
  }

  // apply doesn't have nested Exists (apply binds tighter)
  case class TyApply(on: Leaf | TyApply, arg: Type) extends Rho {
    private[rankn] val containsMeta: Boolean =
      on.containsMeta || arg.containsMeta

    lazy val normalize: TyApply =
      TyApply(Type.normalizeLeafApply(on), arg.normalize)
  }

  case class ForAll(vars: NonEmptyList[(Var.Bound, Kind)], in: Rho)
      extends Type {
    private[rankn] val containsMeta: Boolean = in.containsMeta

    lazy val normalize: Type = Type.normalizeQuantified(this)

    /** Alpha-rename quantified binders to avoid names already in use.
      *
      * The body is updated consistently with any binder renaming. Free bound
      * variables in the body are also avoided to prevent accidental capture,
      * and a new name is not one a binder in the body uses: the body is
      * substituted without renaming its binders, so one of those would capture
      * it.
      */
    def unshadow[V >: Type.Var.Bound](otherVars: Set[V]): ForAll =
      unshadowAvoiding(otherVars, Set.empty)

    /** [[unshadow]], where a new name also avoids `alsoAvoid`. Only the binders
      * in `otherVars` are renamed.
      */
    def unshadowAvoiding[V >: Type.Var.Bound](
        otherVars: Set[V],
        alsoAvoid: Set[Type.Var.Bound]
    ): ForAll = {
      val bound = vars.iterator.map(_._1).toSet
      val freeInBody = freeBoundTyVars(in :: Nil).filterNot(bound).toSet
      val (subst, vars1) =
        Type.unshadowAvoiding(
          vars,
          otherVars ++ freeInBody,
          alsoAvoid ++ binderNames(in)
        )
      if (subst.isEmpty) this
      else ForAll(vars1, substituteRhoVar(in, subst))
    }
  }

  /** `exists vars. in`. Adjacent existentials merge into one binder list
    * (Type.exists), so `in` is not an Exists. It can be a ForAll:
    * `exists b. forall a. T` has one witness for `b` that works for every `a`,
    * which is a stronger type than `forall a. exists b. T`, where each `a` can
    * have its own `b`. The two are different types, and the quantifiers keep
    * the order they are written in.
    */
  case class Exists(vars: NonEmptyList[(Var.Bound, Kind)], in: ExistsBody)
      extends Rho {
    private[rankn] val containsMeta: Boolean = in.containsMeta

    lazy val normalize: Type = Type.normalizeQuantified(this)

    /** Alpha-rename quantified binders to avoid names already in use.
      *
      * The body is updated consistently with any binder renaming. Free bound
      * variables in the body are also avoided to prevent accidental capture,
      * and so are the binders in the body (see ForAll.unshadow).
      */
    def unshadow[V >: Type.Var.Bound](otherVars: Set[V]): Exists =
      unshadowAvoiding(otherVars, Set.empty)

    def unshadowAvoiding[V >: Type.Var.Bound](
        otherVars: Set[V],
        alsoAvoid: Set[Type.Var.Bound]
    ): Exists = {
      val bound = vars.iterator.map(_._1).toSet
      val freeInBody = freeBoundTyVars(in :: Nil).filterNot(bound).toSet
      val (subst, vars1) =
        Type.unshadowAvoiding(
          vars,
          otherVars ++ freeInBody,
          alsoAvoid ++ binderNames(in)
        )
      if (subst.isEmpty) this
      else exists(vars1, substituteExistsBodyVar(in, subst))
    }
  }

  /** What an Exists binds over: anything but another Exists. */
  type ExistsBody = Leaf | TyApply | ForAll

  def unshadow[V >: Type.Var.Bound](
      nel: NonEmptyList[(Type.Var.Bound, Kind)],
      otherVars: Set[V]
  ): (Map[Type.Var, Type.TyVar], NonEmptyList[(Type.Var.Bound, Kind)]) =
    unshadowAvoiding(nel, otherVars, Set.empty)

  /** [[unshadow]], where the new names also avoid `alsoAvoid` (which is only
    * computed when some binder is renamed).
    */
  private def unshadowAvoiding[V >: Type.Var.Bound](
      nel: NonEmptyList[(Type.Var.Bound, Kind)],
      otherVars: Set[V],
      alsoAvoid: => Set[Type.Var.Bound]
  ): (Map[Type.Var, Type.TyVar], NonEmptyList[(Type.Var.Bound, Kind)]) = {
    val remap: Map[Type.Var, Type.Var.Bound] =
      if (otherVars.isEmpty) Map.empty
      else {
        val collisions = nel.toList.filter { case (b, _) => otherVars(b) }
        if (collisions.isEmpty) Map.empty
        else {
          val nonCollisions = nel.iterator.filterNot { case (b, _) =>
            otherVars(b)
          }
          val colMap =
            Type.alignBinders(
              collisions,
              otherVars ++ nonCollisions.map(_._1) ++ alsoAvoid
            )
          colMap.iterator.map { case ((b, _), b1) => (b, b1) }.toMap
        }
      }

    if (remap.isEmpty) (Map.empty[Type.Var, Type.TyVar], nel)
    else {
      val nel1 = nel.map { case bk @ (b, k) =>
        remap.get(b) match {
          case None     => bk
          case Some(b1) => (b1, k)
        }
      }
      (remap.view.mapValues(Type.TyVar(_)).toMap, nel1)
    }
  }

  def sameType(left: Type, right: Type): Boolean =
    left match {
      case leftLeaf: Leaf =>
        // a Leaf is never equal to TyApply
        right match {
          case rightLeaf: Leaf => leftLeaf == rightLeaf
          case _: TyApply      => false
          case _               => leftLeaf == normalize(right)
        }
      case _: TyApply if right.isInstanceOf[Leaf] => false
      case _                                      =>
        // at least one is quantified or both are TyApply
        normalize(left) == normalize(right)
    }

  implicit val typeOrder: Order[Type] =
    new Order[Type] {
      def compare(a: Type, b: Type): Int =
        (a, b) match {
          case (arho: Rho, brho: Rho) =>
            Rho.orderRho.compare(arho, brho)
          case (_: Rho, _)                        => -1
          case (ForAll(v0, in0), ForAll(v1, in1)) =>
            val c = Order[NonEmptyList[(Var.Bound, Kind)]].compare(v0, v1)
            if (c == 0) Rho.orderRho.compare(in0, in1) else c
          case (_: ForAll, _) => 1
        }
    }

  implicit val typeOrdering: Ordering[Type] = typeOrder.toOrdering

  private def hasQuantifiers(t: Type): Boolean =
    t match {
      case _: ForAll => true
      case _: Exists => true
      case _         => false
    }

  private def splitForAll(t: Type): (List[(Var.Bound, Kind)], Rho) =
    t match {
      case ForAll(vars, rho) => (vars.toList, rho)
      case r: Rho            => (Nil, r)
    }

  private def splitExists(rho: Rho): (List[(Var.Bound, Kind)], ExistsBody) =
    rho match {
      case Exists(vars, in)        => (vars.toList, in)
      case other: (Leaf | TyApply) => (Nil, other)
    }

  /** The leading forall binders of t, the exists binders after them, and the
    * rest of t. The rest can be a ForAll: in `forall a. exists b. forall c. T`
    * it is `forall c. T`. Use [[prefix]] for every block of the prefix.
    */
  def splitQuantifiers(
      t: Type
  ): (List[(Var.Bound, Kind)], List[(Var.Bound, Kind)], ExistsBody) = {
    val (fas, rho0) = splitForAll(t)
    val (exs, rho1) = splitExists(rho0)
    (fas, exs, rho1)
  }

  /** The two quantifiers. A quantifier prefix alternates between blocks of one
    * and blocks of the other.
    */
  enum Quantifier derives CanEqual {
    case Universal, Existential
  }

  /** Adjacent binders of one quantifier in a prefix. */
  type QuantifierBlock = (Quantifier, NonEmptyList[(Var.Bound, Kind)])

  /** The quantifier prefix of t, outermost block first, and the body under it.
    * Adjacent blocks have different quantifiers. The prefix is the order the
    * quantifiers are written in: a witness for an exists can depend on the
    * universals of the blocks before it, and on none after it.
    */
  def prefix(t: Type): (List[QuantifierBlock], Leaf | TyApply) = {
    @annotation.tailrec
    def loop(
        t: Type,
        acc: List[QuantifierBlock]
    ): (List[QuantifierBlock], Leaf | TyApply) =
      t match {
        case ForAll(vars, in) => loop(in, (Quantifier.Universal, vars) :: acc)
        case Exists(vars, in) => loop(in, (Quantifier.Existential, vars) :: acc)
        case body: (Leaf | TyApply) => (acc.reverse, body)
      }

    loop(t, Nil)
  }

  /** `blocks` over `body`, outermost first. Adjacent blocks of one quantifier
    * merge into one.
    */
  def quantifyPrefix(blocks: List[QuantifierBlock], body: Type): Type =
    blocks.foldRight(body) {
      case ((Quantifier.Universal, vars), acc)   => forAll(vars, acc)
      case ((Quantifier.Existential, vars), acc) => exists(vars, acc)
    }

  /** [[splitQuantifiers]] without the binders that bind nothing: one the rest
    * does not mention, and one that a binder nearer the rest hides by taking
    * its name. An existential is nearer the rest than a universal.
    *
    * These are the binders a use of the type has to give a type for. In
    * `forall a, b. exists c. Foo[b]` that is only `b`.
    */
  def usedQuantifiers(
      t: Type
  ): (List[(Var.Bound, Kind)], List[(Var.Bound, Kind)], ExistsBody) = {
    val (fs, es, body) = splitQuantifiers(t)
    val free = freeBoundTyVars(body :: Nil).toSet
    def used(bs: List[(Var.Bound, Kind)], shadowed: Set[Var.Bound]) =
      bs.foldRight((shadowed, List.empty[(Var.Bound, Kind)])) {
        case (b @ (n, _), (seen, kept)) =>
          (seen + n, if (free(n) && !seen(n)) b :: kept else kept)
      }
    val (hidden, exists) = used(es, Set.empty)
    (used(fs, hidden)._2, exists, body)
  }

  /** Lift all top-level universal binders from a type.
    *
    * The returned `Rho` has no outer `ForAll`.
    */
  def liftUniversals(t: Type): (List[(Var.Bound, Kind)], Rho) =
    splitForAll(t)

  def forallList(t: Type): List[(Var.Bound, Kind)] =
    splitForAll(t)._1

  /** The exists binders after the leading foralls of t. */
  def existList(t: Type): List[(Var.Bound, Kind)] = {
    val (_, rho) = splitForAll(t)
    splitExists(rho)._1
  }

  /** True if an exists is written anywhere in t. Aliases are not expanded, so
    * an alias of an existential type does not count (see Tau).
    */
  def hasExists(t: Type): Boolean = {
    @annotation.tailrec
    def loop(ts: List[Type]): Boolean =
      ts match {
        case Nil                      => false
        case (_: Exists) :: _         => true
        case ForAll(_, in) :: rest    => loop(in :: rest)
        case TyApply(on, arg) :: rest => loop(on :: arg :: rest)
        case (_: Leaf) :: rest        => loop(rest)
      }

    loop(t :: Nil)
  }

  /** Push top-level forall binders into unique covariant arguments.
    *
    * This transform is conservative:
    *   - if the type is not a `ForAll`, it is unchanged,
    *   - if kind/variance information for the applied head is unavailable, it
    *     is unchanged.
    *
    * Only the root head kind is required (`kindOf(cons)` after `unapplyAll`);
    * argument variance comes from that kind.
    */
  def pushDownForAllCovariant(
      tpe: Type,
      kindOf: Type => Option[Kind]
  ): Type =
    tpe match {
      case Type.ForAll(targs, in) =>
        val (cons, cargs) = Type.unapplyAll(in)
        kindOf(cons) match {
          case None =>
            tpe
          case Some(kind) =>
            val kindArgs = kind.toArgs
            val kindArgsWithArgs =
              kindArgs.zip(cargs).map { case (ka, a) => (Some(ka), a) } :::
                cargs.drop(kindArgs.length).map((None, _))

            val argsVectorIdx = kindArgsWithArgs.iterator.zipWithIndex.map {
              case ((optKA, argTpe), idx) =>
                (Type.freeBoundTyVars(argTpe :: Nil).toSet, optKA, argTpe, idx)
            }.toVector

            def uniqueCovariantFreeVars(idx: Int): Set[Type.Var.Bound] = {
              val (justIdx, optKA, _, _) = argsVectorIdx(idx)
              if (optKA.exists(_.variance == Variance.co)) {
                argsVectorIdx.iterator
                  .filter(_._4 != idx)
                  .foldLeft(justIdx) { case (acc, (s, _, _, _)) => acc -- s }
              } else Set.empty
            }

            val withPulled =
              argsVectorIdx.map { case rec @ (_, _, _, idx) =>
                (rec, uniqueCovariantFreeVars(idx))
              }

            val allPulled: Set[Type.Var.Bound] =
              withPulled.iterator.flatMap(_._2.iterator).toSet

            val nonPulled = targs.filterNot { case (v, _) => allPulled(v) }
            val pushedArgs = withPulled.iterator.map {
              case ((_, _, argTpe, _), uniques) =>
                Type.forAll(targs.filter { case (t, _) => uniques(t) }, argTpe)
            }.toList

            Type.forAll(nonPulled, Type.applyAll(cons, pushedArgs))
        }
      case notForAll =>
        notForAll
    }

  /** Hoist forall binders out of unique covariant arguments.
    *
    * This is the opposite direction of [[pushDownForAllCovariant]]. We only
    * hoist binders that appear in exactly one covariant argument.
    */
  def hoistForAllCovariant(
      tpe: Type,
      kindOf: Type => Option[Kind]
  ): Type = {
    val (outerForalls, rho0) = liftUniversals(tpe)
    val (cons, cargs) = unapplyAll(rho0)
    kindOf(cons) match {
      case None =>
        tpe
      case Some(kind) =>
        val kindArgs = kind.toArgs
        val freeByArg =
          cargs.iterator.map(t => freeBoundTyVars(t :: Nil).toSet).toVector
        val outerBoundSet = outerForalls.iterator.map(_._1).toSet

        val (hoistedRev, argsRev) =
          cargs.iterator.zipWithIndex.foldLeft(
            (List.empty[(Type.Var.Bound, Kind)], List.empty[Type])
          ) { case ((hoistedAccRev, argsAccRev), (arg, idx)) =>
            val isCovariant =
              kindArgs.lift(idx).exists(_.variance == Variance.co)

            if (!isCovariant) (hoistedAccRev, arg :: argsAccRev)
            else
              arg match {
                case fa: ForAll =>
                  val avoid =
                    outerBoundSet ++
                      hoistedAccRev.iterator.map(_._1).toSet ++
                      freeByArg.iterator.zipWithIndex.collect {
                        case (freeSet, i) if i != idx => freeSet
                      }.flatten
                  val fa1 = fa.unshadow(avoid)
                  val (movable, blocked) =
                    fa1.vars.toList.partition { case (b, _) => !avoid(b) }
                  val arg1 = forAll(blocked, fa1.in)
                  (
                    movable.reverse_:::(hoistedAccRev),
                    arg1 :: argsAccRev
                  )
                case notForAll =>
                  (hoistedAccRev, notForAll :: argsAccRev)
              }
          }

        val hoisted = hoistedRev.reverse
        forAll(outerForalls ::: hoisted, applyAll(cons, argsRev.reverse))
    }
  }

  /** Hoist forall binders out of every all-covariant path.
    *
    * [[hoistForAllCovariant]] only hoists out of the arguments of the root
    * head. This version first hoists inside each covariant argument, so
    * `Int -> Int -> forall b. b -> b` becomes `forall b. Int -> Int -> b -> b`.
    * That is the weak-prenex form inference gives to a term checked against a
    * type, since skolemization floats universals over all-covariant paths.
    *
    * `kindOf` must give the kind of every applied head on those paths. Where it
    * does not, that part of the type is left unchanged.
    */
  def hoistForAllCovariantDeep(
      tpe: Type,
      kindOf: Type => Option[Kind]
  ): Type = {
    val (outerForalls, rho0) = liftUniversals(tpe)
    val (cons, cargs) = unapplyAll(rho0)
    kindOf(cons) match {
      case None =>
        tpe
      case Some(kind) =>
        val kindArgs = kind.toArgs
        val cargs1 = cargs.iterator.zipWithIndex.map { case (arg, idx) =>
          if (kindArgs.lift(idx).exists(_.variance == Variance.co))
            hoistForAllCovariantDeep(arg, kindOf)
          else arg
        }.toList
        hoistForAllCovariant(
          forAll(outerForalls, applyAll(cons, cargs1)),
          kindOf
        )
    }
  }

  /** Free the universals of `t` that sit on contravariant paths: under an odd
    * number of contravariant arguments, and no invariant or phantom one.
    *
    * A type widens into `t` when it fits one instance of each such universal:
    * whoever has a `t` supplies values of the polymorphic type there, and those
    * fit every instance. So `(Int -> Int) -> Int` widens into
    * `(forall r. r -> r) -> Int`. Each such binder is replaced by a fresh free
    * name (not in `avoid`, and not a name `t` uses), and the names come back
    * with their kinds, for a solve to choose. The other universals stay rigid.
    * `kindOf` gives the variances; nothing under a head whose kind it doesn't
    * give is freed.
    */
  def freeContravariantForalls(
      t: Type,
      kindOf: Type => Option[Kind],
      avoid: Set[Var.Bound]
  ): (Type, List[(Var.Bound, Kind)]) = {
    var taken = avoid ++ freeBoundTyVars(t :: Nil) ++ binderNames(t)
    val freed = List.newBuilder[(Var.Bound, Kind)]

    def go(t: Type, contra: Boolean): Type =
      t match {
        case ForAll(vars, in) =>
          if (contra) {
            val sub: Map[Type.Var, Type.Rho] = vars.iterator.map {
              case (b, k) =>
                val b1 = allBinders.iterator.filterNot(taken).next()
                taken += b1
                freed += ((b1, k))
                (b: Type.Var) -> TyVar(b1)
            }.toMap
            // the new names are used nowhere in t, so nothing captures them
            go(substituteRhoVar(in, sub), contra)
          } else {
            val in1 = go(in, contra)
            if (in1 eq in) t else forAll(vars, in1)
          }
        case TyApply(_, _) =>
          val (cons, args) = unapplyAll(t)
          kindOf(cons) match {
            case None       => t
            case Some(kind) =>
              val variances = kind.toArgs.map(_.variance)
              val args1 = args.iterator.zipWithIndex.map { case (arg, idx) =>
                variances.lift(idx) match {
                  case Some(Variance.Covariant)     => go(arg, contra)
                  case Some(Variance.Contravariant) => go(arg, !contra)
                  case _                            => arg
                }
              }.toList
              if (
                args1.iterator.zip(args.iterator).forall { case (a1, a) =>
                  a1 eq a
                }
              )
                t
              else applyAll(cons, args1)
          }
        case _ =>
          // a leaf has no binders, and an exists is compared whole
          t
      }

    val t1 = go(t, contra = false)
    (t1, freed.result())
  }

  /** True when v occurs free in t only on covariant paths: under an even number
    * of contravariant arguments and no invariant one, or not at all. An
    * occurrence under a phantom argument doesn't matter. `kindOf` gives the
    * variances, and an argument of a head whose kind it doesn't give counts as
    * invariant.
    *
    * This is when an `exists v` can move over a covariant position: for a
    * covariant C, `C[exists v. G[v]]` and `exists v. C[G[v]]` are the same type
    * only when v is covariant in G, since then `exists b. b` is a witness that
    * fits every value. Otherwise only `exists v. C[G[v]]` is a subtype of
    * `C[exists v. G[v]]`: each call of a `Bool -> exists a. (a, a -> Int)` can
    * hide its own type, and no one type need fit all of them.
    */
  def occursOnlyCovariantly(
      v: Var.Bound,
      t: Type,
      kindOf: Type => Option[Kind]
  ): Boolean =
    occurrenceVariance(v, t, kindOf) match {
      case Variance.Covariant | Variance.Phantom       => true
      case Variance.Contravariant | Variance.Invariant => false
    }

  /** How the free occurrences of v in t vary together: Covariant when each is
    * under an even number of contravariant arguments and no invariant one,
    * Contravariant when each is under an odd number, and Invariant when some
    * are one and some the other or any is under an invariant argument. Phantom
    * means v does not occur, or occurs only under phantom arguments.
    *
    * `kindOf` gives the variances, and an argument of a head whose kind it
    * doesn't give counts as invariant.
    */
  def occurrenceVariance(
      v: Var.Bound,
      t: Type,
      kindOf: Type => Option[Kind]
  ): Variance = {
    type Visit = (Type, Variance, Type => Option[Kind])

    @annotation.tailrec
    def loop(pending: List[Visit], found: Variance): Variance =
      if (found == Variance.in) found
      else
        pending match {
          case Nil                              => found
          case (_, Variance.Phantom, _) :: rest => loop(rest, found)
          case (tpe, variance, kindOf) :: rest  =>
            tpe match {
              case TyVar(b: Var.Bound) if b === v =>
                loop(rest, found + variance)
              case ForAll(vars, in) =>
                if (vars.exists { case (b, _) => b === v }) loop(rest, found)
                else
                  loop(
                    (in, variance, kindUnder(vars.toList, kindOf)) :: rest,
                    found
                  )
              case Exists(vars, in) =>
                if (vars.exists { case (b, _) => b === v }) loop(rest, found)
                else
                  loop(
                    (in, variance, kindUnder(vars.toList, kindOf)) :: rest,
                    found
                  )
              case ta: TyApply =>
                val (cons, args) = unapplyAll(ta)
                val argVariances = kindOf(cons).iterator.flatMap(
                  _.toArgs.iterator.map(_.variance)
                )
                val next = args.iterator
                  .zip(argVariances ++ Iterator.continually(Variance.in))
                  .foldLeft(rest) { case (acc, (arg, argVariance)) =>
                    (arg, variance * argVariance, kindOf) :: acc
                  }
                loop((cons, variance, kindOf) :: next, found)
              case _: Leaf => loop(rest, found)
            }
        }

    loop((t, Variance.co, kindOf) :: Nil, Variance.phantom)
  }

  /** `kindOf` for the body of a type that binds `bound`. A variable the type
    * binds has the kind its binder gives it, whatever a variable of the same
    * name outside the type has: under `forall f: -* -> *`, `f` is contravariant
    * even where a covariant `f` is in scope. Asking the outer `kindOf` there
    * would read the wrong variance, and a variance decides which quantifiers
    * may move.
    */
  private[rankn] def kindUnder(
      bound: List[(Var.Bound, Kind)],
      kindOf: Type => Option[Kind]
  ): Type => Option[Kind] =
    if (bound.isEmpty) kindOf
    else {
      // a later binder shadows an earlier one of the same name
      val kinds = bound.toMap
      {
        case TyVar(b: Var.Bound) if kinds.contains(b) => kinds.get(b)
        case other                                    => kindOf(other)
      }
    }

  /** Find the first nested forall by visiting covariant arguments from left to
    * right. Each path element is a zero-based argument index in an applied type
    * constructor, counted from its last argument. Solving a variable at the
    * head of `f[a, b]` to a constructor applied to some arguments, as `Fn2[x]`
    * for `f`, puts more arguments in front, and a path counted from the last
    * one still selects the same argument. An outer forall already binds the
    * whole type and has no path to lift. Stop at an existential because moving
    * a forall past it would let the hidden type vary with each universal
    * instantiation.
    */
  private[rankn] def covariantForall(
      tpe: Type,
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Option[NonEmptyList[Int]] = {
    def loop(tpe: Type, reverse: List[Int]): Eval[Option[NonEmptyList[Int]]] =
      Eval.defer {
        inspect(tpe) match {
          case _: Type.ForAll =>
            Eval.now(NonEmptyList.fromList(reverse.reverse))
          case ap: Type.TyApply =>
            val (head, args) = unapplyAll(ap)
            val last = args.length - 1
            val children =
              args.iterator
                .zip(kindOf(head).toList.flatMap(_.toArgs))
                .zipWithIndex
                .collect { case ((arg, Kind.Arg(Variance.Covariant, _)), idx) =>
                  (arg, last - idx)
                }
                .toList

            def first(
                rest: List[(Type, Int)]
            ): Eval[Option[NonEmptyList[Int]]] =
              rest match {
                case Nil                => Eval.now(None)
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

  /** Lift the forall at a path in the format returned by [[covariantForall]].
    * Check every index and its variance since a path can come from a proof that
    * a rewrite has changed. Rename the binder if lifting it would capture a
    * free variable.
    *
    * A phantom argument can be lifted from too: the path may have been found
    * when the head was a variable of a covariant kind, later solved to a
    * phantom constructor, as `Ph` for `f: +* -> *`. Every type is the same type
    * in a phantom argument, so lifting it keeps the type.
    */
  private[rankn] def liftForall(
      tpe: Type,
      path: NonEmptyList[Int],
      kindOf: Type => Option[Kind],
      inspect: Type => Type
  ): Option[Type] = {
    val avoid = freeBoundTyVars(tpe :: Nil).toSet

    def loop(
        tpe: Type,
        steps: List[Int]
    ): Eval[Option[(NonEmptyList[(Var.Bound, Kind)], Type)]] =
      Eval.defer {
        (inspect(tpe), steps) match {
          case (fa: Type.ForAll, Nil) =>
            val fresh = fa.unshadow(avoid)
            Eval.now(Some((fresh.vars, fresh.in)))
          case (ap: Type.TyApply, fromLast :: rest) =>
            val (head, args) = unapplyAll(ap)
            val idx = args.length - 1 - fromLast
            val child = for {
              kind <- kindOf(head)
              argKind <- kind.toArgs.lift(idx)
              if (argKind.variance == Variance.co) || (argKind.variance == Variance.phantom)
              arg <- args.lift(idx)
            } yield arg
            child match {
              case None      => Eval.now(None)
              case Some(arg) =>
                loop(arg, rest).map(_.map { case (vars, body) =>
                  (vars, applyAll(head, args.updated(idx, body)))
                })
            }
          case _ => Eval.now(None)
        }
      }

    loop(tpe, path.toList).value.map { case (vars, body) => forAll(vars, body) }
  }

  /** Hoist eligible binders along covariant application arguments into the
    * leading forall block and the exists block that follows it.
    *
    * An existential moves only if every non-phantom use of its variable is
    * covariant (see [[occursOnlyCovariantly]]). For example, each call of
    * `Bool -> exists a. (a, a -> Int)` can hide a different type. An enclosing
    * existential blocks adding an argument's forall to the leading block.
    * Turning `exists a. Option[forall b. b -> a]` into
    * `forall b. exists a. Option[b -> a]` would let the witness for `a` depend
    * on `b`. This pass leaves the forall in the argument.
    *
    * A hoisted binder is renamed where it would clash with another binder or
    * capture a free variable. `kindOf` must give the kind of every applied head
    * on those paths. Where it does not, that part of the type is left
    * unchanged.
    */
  def hoistQuantifiersCovariantDeep(
      tpe: Type,
      outerKindOf: Type => Option[Kind]
  ): Type = {
    type Binder = (Var.Bound, Kind)
    case class Hoisted(
        forallsRev: List[Binder],
        existsRev: List[Binder],
        argsRev: List[Type],
        taken: Set[Var.Bound]
    )

    def loop(
        tpe: Type,
        outerKindOf: Type => Option[Kind],
        visitChildren: Boolean
    ): Eval[Type] =
      Eval.defer {
        val (outerForalls, outerExists, body) = splitQuantifiers(tpe)
        // In forall a. exists b. forall c. exists d. T, body still starts
        // at forall c. unapplyAll returns it with no arguments, so this
        // visit leaves the rest of the alternating prefix in place.
        val (cons, args) = unapplyAll(body)
        val outerBinders = outerForalls ::: outerExists
        val kindOf = kindUnder(outerBinders, outerKindOf)
        kindOf(cons) match {
          case Some(kind) if args.nonEmpty =>
            val kindArgs = kind.toArgs.toVector
            def isCovariant(idx: Int): Boolean =
              kindArgs.lift(idx).exists(_.variance == Variance.co)

            val visited =
              if (visitChildren)
                args.zipWithIndex.traverse { case (arg, idx) =>
                  if (isCovariant(idx)) loop(arg, kindOf, visitChildren = true)
                  else Eval.now(arg)
                }
              else Eval.now(args)

            visited.flatMap { args =>
              // Hoisting across this application must preserve every free name.
              lazy val free = freeBoundTyVars(cons :: args).toSet
              val initial =
                Hoisted(Nil, Nil, Nil, outerBinders.iterator.map(_._1).toSet)
              args.zipWithIndex
                .foldM(initial) { case (acc, (arg, idx)) =>
                  def keepArg: Eval[Hoisted] =
                    Eval.now(acc.copy(argsRev = arg :: acc.argsRev))

                  if (!isCovariant(idx) || !hasQuantifiers(arg)) keepArg
                  else {
                    val (fas, exs, argBody) = splitQuantifiers(arg)
                    // quantify puts lifted foralls before outerExists. Keep the
                    // argument's forall and the binders beneath it under that exists.
                    if (fas.nonEmpty && outerExists.nonEmpty) keepArg
                    else {
                      val argKindOf = kindUnder(fas ::: exs, kindOf)
                      val (lifted, kept) = exs.partition { case (b, _) =>
                        occursOnlyCovariantly(b, argBody, argKindOf)
                      }
                      NonEmptyList.fromList(fas ::: lifted) match {
                        case None          => keepArg
                        case Some(binders) =>
                          val (subst, fresh) =
                            unshadow(binders, acc.taken ++ free)
                          val (fas1, exs1) = fresh.toList.splitAt(fas.length)
                          val residual = exists(kept, argBody)
                          val renamed =
                            if (subst.isEmpty) residual
                            else substituteVar(residual, subst)

                          val finished =
                            if (lifted.nonEmpty && kept.isEmpty) {
                              // Finish lifting an exposed forall within this
                              // argument, below the moved existentials. An
                              // application body already has hoisted children.
                              // A leading forall below an exists hid its body.
                              val visit = argBody match {
                                case _: ForAll => true
                                case _         => false
                              }
                              loop(
                                renamed,
                                kindUnder(fas1 ::: exs1, kindOf),
                                visit
                              )
                            } else Eval.now(renamed)

                          finished.map { arg1 =>
                            Hoisted(
                              fas1.reverse_:::(acc.forallsRev),
                              exs1.reverse_:::(acc.existsRev),
                              arg1 :: acc.argsRev,
                              acc.taken ++ fresh.iterator.map(_._1)
                            )
                          }
                      }
                    }
                  }
                }
                .map { acc =>
                  quantify(
                    outerForalls ::: acc.forallsRev.reverse,
                    outerExists ::: acc.existsRev.reverse,
                    applyAll(cons, acc.argsRev.reverse)
                  )
                }
            }
          case _ => Eval.now(tpe)
        }
      }

    loop(tpe, outerKindOf, visitChildren = true).value
  }

  @annotation.tailrec
  private def applyAllLeafApply(
      rho: Leaf | TyApply,
      args: List[Type]
  ): Leaf | TyApply =
    args match {
      case Nil     => rho
      case a :: as => applyAllLeafApply(TyApply(rho, a), as)
    }

  def apply1Rho(fn: Rho, arg: Type): Rho =
    fn match {
      // the common case: no binders to lift, so no list to build
      case la: (Leaf | TyApply) => TyApply(la, arg)
      case ex: Exists           => applyAllRho(ex, arg :: Nil)
    }

  def apply1(fn: Type, arg: Type): Type =
    fn match {
      case rho: Rho => apply1Rho(rho, arg)
      case q        => applyAll(q, arg :: Nil)
    }

  /** Applying a Rho never introduces a forall, so the result is a Rho.
    *
    * The quantifiers of an applied quantified type stay outside the
    * application, in their order, and its body moves under them together with
    * the args: `(exists f. forall a. F[f, a])[x]` is
    * `exists f. forall a. F[f, a][x]`. A binder that would capture a variable
    * free in the args is renamed first.
    */
  def applyAllRho(fn: Rho, args: List[Type]): Rho =
    fn match {
      case la: (Leaf | TyApply) => applyAllLeafApply(la, args)
      case ex: Exists           =>
        if (args.isEmpty) ex
        else {
          val Exists(vars, in) = ex.unshadow(freeBoundTyVars(args).toSet)
          in match {
            case la: (Leaf | TyApply) =>
              Exists(vars, applyAllLeafApply(la, args))
            case fa: ForAll => Exists(vars, applyAllForAll(fa, args))
          }
        }
    }

  private def applyAllForAll(fa: ForAll, args: List[Type]): ForAll = {
    val ForAll(vars, in) = fa.unshadow(freeBoundTyVars(args).toSet)
    ForAll(vars, applyAllRho(in, args))
  }

  def applyAll(fn: Type, args: List[Type]): Type =
    fn match {
      case rho: Rho   => applyAllRho(rho, args)
      case fa: ForAll => if (args.isEmpty) fa else applyAllForAll(fa, args)
    }

  def unapplyAll(fn: Type): (Type, List[Type]) = {
    @annotation.tailrec
    def loop(fn: Type, acc: List[Type]): (Type, List[Type]) =
      fn match {
        case TyApply(fn, a) => loop(fn, a :: acc)
        case notApply       => (notApply, acc)
      }

    loop(fn, Nil)
  }

  def constantsOf(t: Type): List[Const] =
    t match {
      case ForAll(_, t)         => constantsOf(t)
      case Exists(_, t)         => constantsOf(t)
      case TyApply(on, arg)     => constantsOf(on) ::: constantsOf(arg)
      case TyConst(c)           => c :: Nil
      case TyVar(_) | TyMeta(_) => Nil
    }

  def hasNoVars(t: Type): Boolean =
    t match {
      case TyConst(_)           => true
      case TyVar(_) | TyMeta(_) => false
      case TyApply(on, arg)     => hasNoVars(on) && hasNoVars(arg)
      case fa: ForAll           => freeTyVars(fa :: Nil).isEmpty
      case ex: Exists           => freeTyVars(ex :: Nil).isEmpty
    }

  def hasNoUnboundVars(t: Type): Boolean = {
    def loop(t: Type, bound: Set[Var.Bound]): Boolean =
      t match {
        case TyVar(b: Var.Bound) => bound(b)
        case _: Leaf             => true
        case TyApply(on, arg)    => loop(on, bound) && loop(arg, bound)
        case ForAll(vars, in)    =>
          loop(in, bound ++ vars.iterator.map(_._1))
        case Exists(vars, in) =>
          loop(in, bound ++ vars.iterator.map(_._1))
      }

    loop(t, Set.empty)
  }

  final def forAll(vars: List[(Var.Bound, Kind)], in: Type): Type =
    NonEmptyList.fromList(vars) match {
      case None     => in
      case Some(ne) => forAll(ne, in)
    }

  final def forAll(
      vars: NonEmptyList[(Var.Bound, Kind)],
      in: Type
  ): Type =
    in match {
      case ForAll(ne1, rho) => ForAll(vars ::: ne1, rho)
      case rho: Rho         => ForAll(vars, rho)
    }

  /** `exists vars. in`, merged with an exists at the root of `in`. A forall at
    * the root of `in` stays under the exists: moving it out would give the
    * weaker type `forall ... exists vars. ...` (see Exists).
    */
  final def exists(
      vars: NonEmptyList[(Var.Bound, Kind)],
      in: Type
  ): Exists =
    in match {
      case Exists(ne1, inner) => Exists(vars ::: ne1, inner)
      case body: ExistsBody   => Exists(vars, body)
    }

  final def exists(vars: List[(Var.Bound, Kind)], in: Type): Type =
    vars match {
      case h :: t => exists(NonEmptyList(h, t), in)
      case Nil    => in
    }

  final def quantify(
      forallList: List[(Var.Bound, Kind)],
      existList: List[(Var.Bound, Kind)],
      in: Type
  ): Type =
    forAll(forallList, exists(existList, in))

  def getTypeOf(lit: Lit): Type =
    lit match {
      case Lit.Integer(_) => Type.IntType
      case Lit.Int64(_)   => Type.Int64Type
      case Lit.Str(_)     => Type.StrType
      case Lit.Chr(_)     => Type.CharType
      case _: Lit.Float64 => Type.Float64Type
    }

  /** types are var, meta, or const, or applied or forall on one of those. This
    * returns the Type.TyConst found by recursing
    */
  @annotation.tailrec
  final def rootConst(t: Type): Option[Type.TyConst] =
    t match {
      case tyc @ TyConst(_)     => Some(tyc)
      case TyVar(_) | TyMeta(_) => None
      case TyApply(left, _)     => rootConst(left)
      case ForAll(_, in)        => rootConst(in)
      case Exists(_, in)        => rootConst(in)
    }

  def allConsts(ts: List[Type]): List[TyConst] = {
    @annotation.tailrec
    def loop(ts: List[Type], acc: List[TyConst]): List[TyConst] =
      ts match {
        case (tyc @ TyConst(_)) :: tail =>
          loop(tail, tyc :: acc)
        case (TyVar(_) | TyMeta(_)) :: tail =>
          loop(tail, acc)
        case TyApply(left, right) :: tail =>
          loop(left :: right :: tail, acc)
        case ForAll(_, in) :: tail =>
          loop(in :: tail, acc)
        case Exists(_, in) :: tail =>
          loop(in :: tail, acc)
        case Nil =>
          acc.reverse.distinct
      }

    loop(ts, Nil)
  }

  object RootConst {
    def unapply(t: Type): Option[Type.TyConst] =
      rootConst(t)
  }

  /** This form is often useful in Infer
    */
  def substTy(
      keys: NonEmptyList[Var],
      vals: NonEmptyList[Type]
  ): Type => Type = {
    val env = keys.iterator.zip(vals.iterator).toMap

    { t => substituteVar(t, env) }
  }

  def substituteVar(t: Type, env: Map[Type.Var, Type]): Type =
    if (env.isEmpty) t
    else {
      // Drop identity substitutions to avoid unnecessary binder renames.
      val env1 = env.filterNot {
        case (v, Type.TyVar(v1)) => v1 === v
        case _                   => false
      }
      if (env1.isEmpty) t
      else
        (t match {
          case TyApply(on, arg) =>
            apply1(substituteVar(on, env1), substituteVar(arg, env1))
          case v @ TyVar(n) =>
            env1.get(n) match {
              case Some(rho) => rho
              case None      => v
            }
          case m @ TyMeta(_)                     => m
          case c @ TyConst(_)                    => c
          case t @ (ForAll(_, _) | Exists(_, _)) =>
            val (blocks, in0) = prefix(t)
            val binders = blocks.flatMap(_._2.toList)
            val boundSet = binders.iterator.map(_._1).toSet
            val env2 = env1.iterator.filter {
              case (v: Type.Var.Bound, _) => !boundSet(v)
              case _                      => true
            }.toMap

            // only care about substitutions that could apply in this body
            val freeInBody = freeTyVars(t :: Nil).toSet
            val envUsed = env2.iterator.filter { case (v, _) =>
              freeInBody(v)
            }.toMap

            if (envUsed.isEmpty) t
            else {

              // avoid capture: if any bound var is free in the substitution range,
              // rename the binder before substituting
              // use all env values to keep renaming stable under repeated substitution
              val freeInEnv =
                freeBoundTyVars(env1.values.toList).toSet
              val envBoundKeys =
                env1.keys.collect { case b: Type.Var.Bound => b }.toSet
              val collisions =
                binders.filter { case (b, _) => freeInEnv(b) }.distinctBy(_._1)

              val (blocks1, in1) =
                NonEmptyList.fromList(collisions) match {
                  case None =>
                    (blocks, in0)
                  case Some(nel) =>
                    // we must avoid any free vars in the body or the substitution env,
                    // as well as any existing binders in this quantification.
                    val avoid =
                      freeBoundTyVars(
                        t :: Nil
                      ).toSet ++ freeInEnv ++ boundSet ++ envBoundKeys

                    val renamed = alignBinders(nel, avoid)
                    val renMap =
                      renamed.iterator.map { case ((b, _), b1) =>
                        (b, b1)
                      }.toMap
                    val subMap =
                      renMap.view.mapValues(TyVar(_)).toMap[Type.Var, Type.Leaf]

                    val in1 = substituteLeafApplyVar(in0, subMap)
                    val blocks1 = blocks.map { case (q, vars) =>
                      (
                        q,
                        vars.map { case (b, k) => (renMap.getOrElse(b, b), k) }
                      )
                    }

                    (blocks1, in1)
                }

              val subin = substituteVar(in1, envUsed)
              quantifyPrefix(blocks1, subin)
            }
        })
    }

  /** Rewrite every node of a type with `head`, repeating at a node until `head`
    * returns it unchanged (by reference), then rewriting its children.
    *
    * A rewrite, such as expanding a type alias, can turn a Rho into a ForAll or
    * an Exists, so changed nodes are rebuilt with the smart constructors, which
    * merge adjacent quantifiers of one kind and keep the order of the others:
    * an alias that hides a forall under an exists expands to an exists over
    * that forall.
    */
  def rewriteDeep(head: Type => Type): Type => Type = {
    def loop(t: Type): Eval[Type] = Eval.defer {
      val t0 = head(t)
      if (t0 ne t) loop(t0)
      else
        t match {
          case fa @ ForAll(vars, in) =>
            loop(in).map(in1 => if (in1 eq in) fa else forAll(vars, in1))
          case ex @ Exists(vars, in) =>
            loop(in).map(in1 => if (in1 eq in) ex else exists(vars, in1))
          case ta @ TyApply(on, arg) =>
            (loop(on), loop(arg)).mapN { (on1, arg1) =>
              if ((on1 eq on) && (arg1 eq arg)) ta else apply1(on1, arg1)
            }
          case leaf: Leaf => Eval.now(leaf)
        }
    }

    t => loop(t).value
  }

  def packageNamesIn(t: Type): List[PackageName] =
    allConsts(t :: Nil).map(_.tpe.toDefined.packageName).distinct

  private inline def exists[A](
      as: Iterable[A]
  )(inline fn: A => Boolean): Boolean = {
    var ex = false
    val iter = as.iterator
    while (!ex && iter.hasNext) {
      ex = fn(iter.next())
    }
    ex
  }

  private inline def forall[A](
      as: Iterable[A]
  )(inline fn: A => Boolean): Boolean = {
    var all = true
    val iter = as.iterator
    while (all && iter.hasNext) {
      all = fn(iter.next())
    }
    all
  }

  def substituteLeafApplyVar(
      t: Leaf | TyApply,
      env: Map[Type.Var, Leaf | TyApply]
  ): Leaf | TyApply =
    t match {
      case v @ TyVar(n) =>
        env.get(n) match {
          case Some(la) => la
          case None     => v
        }
      case TyApply(on, arg) =>
        TyApply(substituteLeafApplyVar(on, env), substituteVar(arg, env))
      case l: Leaf => l
    }

  /** env without the variables `vars` binds. */
  private def withoutBound[A](
      env: Map[Type.Var, A],
      vars: NonEmptyList[(Var.Bound, Kind)]
  ): Map[Type.Var, A] =
    env -- vars.iterator.map(_._1)

  /** Substitute leaves for variables in what an Exists binds over. A leaf at
    * the root stays a leaf, so the result is still one.
    */
  def substituteExistsBodyLeaf(
      in: ExistsBody,
      env: Map[Type.Var, Type.Leaf]
  ): ExistsBody =
    in match {
      case la: (Leaf | TyApply) => substituteLeafApplyVar(la, env)
      case ForAll(vars, rho)    =>
        ForAll(vars, substituteRhoVar(rho, withoutBound(env, vars)))
    }

  /** substituteRhoVar on what an Exists binds over. A variable at the root can
    * become an Exists, which then merges with the one binding `in`
    * (Type.exists), so the result is a Rho or a ForAll.
    */
  def substituteExistsBodyVar(
      in: ExistsBody,
      env: Map[Type.Var, Type.Rho]
  ): Type =
    in match {
      case la: (Leaf | TyApply) => substituteRhoVar(la, env)
      case ForAll(vars, rho)    =>
        ForAll(vars, substituteRhoVar(rho, withoutBound(env, vars)))
    }

  /** substituteRhoVar at an Exists, which stays one: what it binds over can
    * become an Exists only by merging into this one (Type.exists). Like
    * substituteRhoVar it renames no binder, so no type in `env` may name a
    * binder of `ex`, as a skolem never does.
    */
  def substituteExistsVar(ex: Exists, env: Map[Type.Var, Type.Rho]): Exists =
    exists(ex.vars, substituteExistsBodyVar(ex.in, withoutBound(env, ex.vars)))

  def substituteRhoVar(t: Type.Rho, env: Map[Type.Var, Type.Rho]): Type.Rho =
    t match {
      case TyApply(on, arg) =>
        val arg1 = substituteVar(arg, env)
        // if on becomes (exists x, y, ... ff), then apply1Rho lifts the exists
        // out of the apply, renaming x, y, ... so they don't shadow arg1
        apply1Rho(substituteRhoVar(on, env), arg1)

      case ex: Exists   => substituteExistsVar(ex, env)
      case v @ TyVar(n) =>
        env.get(n) match {
          case Some(rho) => rho
          case None      => v
        }
      case m @ TyMeta(_)  => m
      case c @ TyConst(_) => c
    }

  def renameMetaAndSkolemsToBounds(
      tpe: Type,
      renameMeta: Map[Type.Meta, Type.Var.Bound],
      renameSkolem: Map[Type.Var.Skolem, Type.Var.Bound]
  ): Type = {
    def renameLeaf(leaf: Type.Leaf): Type.Leaf =
      leaf match {
        case Type.TyMeta(meta) =>
          renameMeta.get(meta) match {
            case Some(bound) => Type.TyVar(bound)
            case None        => leaf
          }
        case Type.TyVar(sk: Type.Var.Skolem) =>
          renameSkolem.get(sk) match {
            case Some(bound) => Type.TyVar(bound)
            case None        => leaf
          }
        case _ =>
          leaf
      }

    def renameLeafApply(
        in: Type.Leaf | Type.TyApply
    ): Type.Leaf | Type.TyApply =
      in match {
        case leaf: Type.Leaf     => renameLeaf(leaf)
        case Type.TyApply(on, a) =>
          Type.TyApply(renameLeafApply(on), renameType(a))
      }

    def renameRho(rho: Type.Rho): Type.Rho =
      rho match {
        case leaf: Type.Leaf     => renameLeaf(leaf)
        case Type.TyApply(on, a) =>
          Type.TyApply(renameLeafApply(on), renameType(a))
        case Type.Exists(vars, la: (Type.Leaf | Type.TyApply)) =>
          Type.Exists(vars, renameLeafApply(la))
        case Type.Exists(vars, fa: Type.ForAll) =>
          Type.Exists(vars, renameForAll(fa))
      }

    def renameForAll(fa: Type.ForAll): Type.ForAll =
      Type.ForAll(fa.vars, renameRho(fa.in))

    def renameType(in: Type): Type =
      in match {
        case rho: Type.Rho   => renameRho(rho)
        case fa: Type.ForAll => renameForAll(fa)
      }

    if (renameMeta.isEmpty && renameSkolem.isEmpty) tpe
    else renameType(tpe)
  }

  /** A successful instantiation result from [[instantiate]].
    *
    * `frees` are variables from the left side that remain universally
    * quantified. The mapped bound variable is the name that must appear on the
    * right side after alpha-renaming. This is not a complete list of right-side
    * universal binders: a binder can occur only inside a solved substitution in
    * `subs`.
    *
    * `subs` are variables from the left side that were solved to concrete
    * types. These substitutions are structural candidates only; callers still
    * need to validate kinds in the full type environment and retain the scope
    * of any right-side universal binders referenced by these types. Those can
    * only be the outer binders of the right side: a solution naming a binder
    * nested in it would leave that binder's scope, so instantiate fails.
    *
    * `toFrees` are right-side existentials that remain unsolved.
    *
    * `toSubs` are right-side existentials solved to concrete types.
    */
  case class Instantiation(
      frees: SortedMap[Var.Bound, (Kind, Var.Bound)],
      subs: SortedMap[Var.Bound, (Kind, Type)],
      toFrees: SortedMap[Var.Bound, (Kind, Var.Bound)],
      toSubs: SortedMap[Var.Bound, (Kind, Type)]
  )

  object Instantiation {

    /** An instantiation that left no variable of the left side free: `frees` is
      * empty, so every one was solved in `subs`.
      */
    opaque type Solved <: Instantiation = Instantiation

    object Solved {
      def fromInstantiation(inst: Instantiation): Option[Solved] =
        if (inst.frees.isEmpty) Some(inst) else None
    }
  }

  /** Attempt to instantiate `vars` in `from` so it can match `to`.
    *
    * `env` is the set of bound variables already in scope on the right side.
    * Those variables are fixed names, not fresh instantiation targets.
    *
    * `toVars` are right-side existentials that can be solved while matching.
    *
    * This routine performs structural matching and local bound-variable kind
    * compatibility checks, but it does not validate solved substitutions
    * (`Instantiation.subs`) against constructor kinds. That validation needs a
    * full kind environment and happens in inference (`Infer.validateSubs`).
    *
    * The match is exact: it finds an instantiation only when one makes `from`
    * and `to` the same type, up to the names of the binders nested in them. It
    * solves only the outer quantifiers it is given, the foralls of the left
    * side (`vars`) and the existentials of the right (`toVars`), and it does
    * not unpack, pack, skolemize or instantiate a nested one: a nested exists
    * is compared whole, and a nested forall is matched binder for binder. So
    * where the two sides are related by subsumption but are not equal, as
    * `(Int, Int -> Int)` is to `exists a. (a, a -> Int)`, it finds nothing.
    *
    * Inference uses it where an exact match is enough: subsumption between a
    * forall and an existential (`Infer.subsInstantiate`), an application's
    * result type against the type it is checked against
    * (`Infer.checkApplyDom`), and an application's parameter types against its
    * argument types (`Infer.applyViaInst`). The last is the guessing half of
    * Quick Look (Serrano, Hage, Peyton Jones and Vytiniotis, "A Quick Look at
    * Impredicativity", ICFP 2020, https://doi.org/10.1145/3408971), with the
    * result trusted instead of checked, so its soundness rests on this matcher.
    * `Infer.quickLookApply` guesses the same way, more loosely, and checks
    * every argument against its guess, so a wrong guess there can only cause a
    * rejection.
    */
  def instantiate(
      vars: Map[Var.Bound, Kind],
      from: Type,
      toVars: Map[Var.Bound, Kind],
      to: Type,
      env: Map[Var.Bound, Kind]
  ): Option[Instantiation] = {
    // The matching below compares names from the two sides: a left name
    // matches the right name spelled the same, and a right name is looked up
    // as a right existential, a right binder or an `env` var. It does not
    // track variance, so a binder nested in one side can't stand for a name
    // of the other: under a function argument, matching it would be
    // skolemizing where it looks like instantiating. So first we rename
    // wherever a name could mean two things:
    //   - a left solver var named like a right name (a free var of `to`, a
    //     right existential or an `env` var),
    //   - a right existential named like a free var of `from` that is not a
    //     solver var, or like an `env` var (the existential shadows it),
    //   - a binder in `to` named like one of those, or like a free var of
    //     `to`: it would capture them,
    //   - a binder in `from` named like any name of the right side, or like a
    //     free var of `from` that is not a solver var.
    // After that the two sides share only names free in both and `env` vars.
    // A right binder may still share a left solver var's name: the two are
    // looked up in different maps, and a solved left var is substituted
    // before any comparison by name.
    // The result is renamed back to the caller's names.
    val fromFree = freeBoundTyVars(from :: Nil).toSet
    val toFree = freeBoundTyVars(to :: Nil).toSet
    val rightNames = toFree ++ toVars.keySet ++ env.keySet
    val varsToRename = vars.keysIterator.filter(rightNames).toList
    val toVarsToRename = toVars.keysIterator.filter { b =>
      (fromFree(b) && !vars.contains(b)) || env.contains(b)
    }.toList
    val fromBinders = binderNames(from)
    val toBinders = binderNames(to)
    // names a binder in `to` can't have (renaming toVars only adds fresh ones)
    val rightCaptures = (fromFree -- vars.keySet) ++ rightNames
    // names a binder in `from` can't have
    val leftCaptures = rightCaptures ++ toBinders

    if (
      varsToRename.isEmpty && toVarsToRename.isEmpty &&
      !toBinders.exists(rightCaptures) && !fromBinders.exists(leftCaptures)
    ) instantiateApart(vars, from, toVars, to, env, fromFree ++ fromBinders)
    else {
      val taken0 =
        fromFree ++ rightNames ++ vars.keySet ++ fromBinders ++ toBinders
      val (varRename, taken1) = freshNamesFor(varsToRename, taken0)
      val (toVarRename, taken2) = freshNamesFor(toVarsToRename, taken1)

      def renameVars(t: Type, ren: Map[Var.Bound, Var.Bound]): Type =
        if (ren.isEmpty) t
        else
          substituteVar(
            t,
            ren.iterator.map { case (b, b1) =>
              (b: Type.Var) -> TyVar(b1)
            }.toMap
          )

      val vars1 = vars.map { case (b, k) => (varRename.getOrElse(b, b), k) }
      val toVars1 =
        toVars.map { case (b, k) => (toVarRename.getOrElse(b, b), k) }
      val (to1, taken3) =
        renameBindersApart(
          renameVars(to, toVarRename),
          taken2,
          rightCaptures ++ toVars1.keySet
        )
      // the fresh names in taken3 are new names of the right side, so no
      // left binder has one
      val (from1, taken4) =
        renameBindersApart(renameVars(from, varRename), taken3, leftCaptures)

      // Each renamed name is fresh, so this one map undoes the renaming of
      // the solver vars and right existentials. A renamed right binder keeps
      // its new name if it shows up in a solution: its old name means
      // something else to the caller.
      val original: Map[Var.Bound, Var.Bound] =
        varRename.iterator.map(_.swap).toMap ++
          toVarRename.iterator.map(_.swap)

      def originalName(b: Var.Bound): Var.Bound = original.getOrElse(b, b)
      def originalType(t: Type): Type = renameVars(t, original)

      // taken4 holds every name either side now uses, so it covers the left's
      instantiateApart(vars1, from1, toVars1, to1, env, taken4).map { inst =>
        if (original.isEmpty) inst
        else
          Instantiation(
            frees = inst.frees.iterator
              .map { case (b, (k, b1)) =>
                (originalName(b), (k, originalName(b1)))
              }
              .to(SortedMap),
            subs = inst.subs.iterator
              .map { case (b, (k, t)) =>
                (originalName(b), (k, originalType(t)))
              }
              .to(SortedMap),
            toFrees = inst.toFrees.iterator
              .map { case (b, (k, b1)) =>
                (originalName(b), (k, originalName(b1)))
              }
              .to(SortedMap),
            toSubs = inst.toSubs.iterator
              .map { case (b, (k, t)) =>
                (originalName(b), (k, originalType(t)))
              }
              .to(SortedMap)
          )
      }
    }
  }

  /** Pick a fresh name for each of `names`, not in `taken` and not picked for
    * an earlier one. Returns the renaming and the names now taken.
    */
  private def freshNamesFor(
      names: List[Var.Bound],
      taken: Set[Var.Bound]
  ): (Map[Var.Bound, Var.Bound], Set[Var.Bound]) =
    names.foldLeft((Map.empty[Var.Bound, Var.Bound], taken)) {
      case ((ren, taken), b) =>
        val b1 = allBinders.iterator.filterNot(taken).next()
        (ren.updated(b, b1), taken + b1)
    }

  /** The names of the quantifier binders anywhere in `t`. */
  private def binderNames(t: Type): Set[Var.Bound] = {
    @annotation.tailrec
    def loop(ts: List[Type], acc: Set[Var.Bound]): Set[Var.Bound] =
      ts match {
        case Nil                      => acc
        case TyApply(on, arg) :: rest => loop(on :: arg :: rest, acc)
        case ForAll(vars, in) :: rest =>
          loop(in :: rest, acc ++ vars.iterator.map(_._1))
        case Exists(vars, in) :: rest =>
          loop(in :: rest, acc ++ vars.iterator.map(_._1))
        case (_: Leaf) :: rest => loop(rest, acc)
      }
    loop(t :: Nil, Set.empty)
  }

  /** Rename each quantifier binder in `t` named in `mustRename` to a fresh
    * name, not in `taken0` and not picked for another binder. Returns the
    * renamed type and `taken0` with the fresh names added.
    */
  private def renameBindersApart(
      t: Type,
      taken0: Set[Var.Bound],
      mustRename: Set[Var.Bound]
  ): (Type, Set[Var.Bound]) = {
    var taken = taken0

    def bind(
        vars: NonEmptyList[(Var.Bound, Kind)],
        ren: Map[Var.Bound, Var.Bound]
    ): (NonEmptyList[(Var.Bound, Kind)], Map[Var.Bound, Var.Bound]) =
      if (!vars.exists { case (b, _) => mustRename(b) || ren.contains(b) })
        (vars, ren)
      else {
        var ren1 = ren
        val vars1 = vars.map { case bk @ (b, k) =>
          if (mustRename(b)) {
            val b1 = allBinders.iterator.filterNot(taken).next()
            taken += b1
            ren1 = ren1.updated(b, b1)
            (b1, k)
          } else {
            // this binder shadows any outer renaming of its name
            ren1 = ren1 - b
            bk
          }
        }
        (vars1, ren1)
      }

    def leafApply(
        t: Leaf | TyApply,
        ren: Map[Var.Bound, Var.Bound]
    ): Leaf | TyApply =
      t match {
        case TyVar(b: Var.Bound) =>
          ren.get(b) match {
            case Some(b1) => TyVar(b1)
            case None     => t
          }
        case leaf: Leaf            => leaf
        case ap @ TyApply(on, arg) =>
          val on1 = leafApply(on, ren)
          val arg1 = tpe(arg, ren)
          if ((on1 eq on) && (arg1 eq arg)) ap else TyApply(on1, arg1)
      }

    def rho(r: Rho, ren: Map[Var.Bound, Var.Bound]): Rho =
      r match {
        case la: (Leaf | TyApply)  => leafApply(la, ren)
        case ex @ Exists(vars, in) =>
          val (vars1, ren1) = bind(vars, ren)
          val in1: ExistsBody = in match {
            case la: (Leaf | TyApply) => leafApply(la, ren1)
            case fa: ForAll           => forAll(fa, ren1)
          }
          if ((vars1 eq vars) && (in1 eq in)) ex else Exists(vars1, in1)
      }

    def forAll(fa: ForAll, ren: Map[Var.Bound, Var.Bound]): ForAll = {
      val (vars1, ren1) = bind(fa.vars, ren)
      val in1 = rho(fa.in, ren1)
      if ((vars1 eq fa.vars) && (in1 eq fa.in)) fa else ForAll(vars1, in1)
    }

    def tpe(t: Type, ren: Map[Var.Bound, Var.Bound]): Type =
      t match {
        case r: Rho     => rho(r, ren)
        case fa: ForAll => forAll(fa, ren)
      }

    val t1 = tpe(t, Map.empty)
    (t1, taken)
  }

  /** [[instantiate]] once no name can be confused with another. `leftNames`
    * holds every name `from` uses (or more): a right binder renamed while
    * matching must not take one of them.
    */
  private def instantiateApart(
      vars: Map[Var.Bound, Kind],
      from: Type,
      toVars: Map[Var.Bound, Kind],
      to: Type,
      env: Map[Var.Bound, Kind],
      leftNames: Set[Var.Bound]
  ): Option[Instantiation] = {
    enum BoundState derives CanEqual {
      case Unknown
      case Fixed(tpe: Type)
      case Free(otherName: Var.Bound)
    }

    // `paired` are the names given to the binders of a quantifier on the
    // left and one on the right at the same place (see `pairedBinders`): a
    // rigid variable that matches only itself. A paired name is fresh, and
    // is never in env, rightFrees, fromFixed or toFixed, the only names a
    // solution may mention (freeVarsInScopeForFromSolve,
    // freeVarsInScopeForToSolve and the variable cases of loop), so no
    // solution names one and none carries one out of its binders.
    case class State(
        fromFixed: Map[Var.Bound, (Kind, BoundState)],
        toFixed: Map[Var.Bound, (Kind, BoundState)],
        rightFrees: Map[Var.Bound, Kind],
        paired: Set[Var.Bound]
    ) {

      def getFrom(b: Var.Bound): Option[(Kind, BoundState)] = fromFixed.get(b)
      def getTo(b: Var.Bound): Option[(Kind, BoundState)] = toFixed.get(b)

      def updatedFrom(b: Var.Bound, kindBound: (Kind, BoundState)): State =
        copy(fromFixed = fromFixed.updated(b, kindBound))
      def updatedTo(b: Var.Bound, kindBound: (Kind, BoundState)): State =
        copy(toFixed = toFixed.updated(b, kindBound))

      def removeFromFixed(keys: IterableOnce[Var.Bound]): State =
        copy(fromFixed = fromFixed -- keys)

      def addFromFixed(
          keys: IterableOnce[(Var.Bound, (Kind, BoundState))]
      ): State =
        copy(fromFixed = fromFixed ++ keys)
    }

    def freeVarsInScopeForToSolve(t: Type, state: State): Boolean =
      forall(freeBoundTyVars(t :: Nil)) { b =>
        env.contains(b) || state.getFrom(b).nonEmpty
      }

    def freeVarsInScopeForFromSolve(t: Type, state: State): Boolean =
      forall(freeBoundTyVars(t :: Nil)) { b =>
        env.contains(b) || state.rightFrees.contains(
          b
        ) || state.getTo(b).nonEmpty
      }

    def loopSolveTo(
        from: Type,
        toB: Var.Bound,
        state: State
    ): Option[State] =
      state.getTo(toB) match {
        case Some((kind, opt)) =>
          opt match {
            case BoundState.Unknown =>
              from match {
                case TyVar(fromB: Var.Bound) =>
                  // If the left side is one of our solvable vars, record an exact
                  // variable-to-variable witness so repeated uses of the right
                  // existential stay consistent.
                  state.getFrom(fromB) match {
                    case Some((fromBKind, _))
                        if Kind.leftSubsumesRight(kind, fromBKind) =>
                      Some(
                        state.updatedTo(
                          toB,
                          (fromBKind, BoundState.Free(fromB))
                        )
                      )
                    case _ => None
                  }
                case _ if freeVarsInScopeForToSolve(from, state) =>
                  // Same closure restriction as left-side solving: don't solve a
                  // lifted existential to a type containing binders that are
                  // out of scope. We do allow left-side solver vars because they
                  // remain tracked in `fromFixed`.
                  Some(state.updatedTo(toB, (kind, BoundState.Fixed(from))))
                case _ => None
              }
            case BoundState.Fixed(set) =>
              if (set.sameAs(from)) Some(state)
              else None
            case BoundState.Free(leftName) =>
              // Keep exact variable identity stable across repeated uses.
              from match {
                case TyVar(fromB: Var.Bound) if leftName === fromB =>
                  Some(state)
                case _ => None
              }
          }
        case None =>
          None
      }

    // The binders and body of `to` when it is the quantifier `q` of a left
    // quantifier binding `vars`, with binders of the same kinds in the same
    // order. The quantifiers must be the same: `forall a. a` and
    // `exists a. a` have the same binders and body, and are different types.
    def pairs(
        q: Quantifier,
        vars: NonEmptyList[(Var.Bound, Kind)],
        to: Type
    ): Option[(NonEmptyList[(Var.Bound, Kind)], Type)] = {
      val right = (q, to) match {
        case (Quantifier.Universal, ForAll(rvars, rin))   => Some((rvars, rin))
        case (Quantifier.Existential, Exists(rvars, rin)) => Some((rvars, rin))
        case _                                            => None
      }
      right.filter { case (rvars, _) =>
        (rvars.length == vars.length) &&
        rvars.iterator.zip(vars.iterator).forall { case ((_, rk), (_, lk)) =>
          rk == lk
        }
      }
    }

    // Match `lin` with `rin` where a quantifier on each side binds variables
    // in the same order: give each pair one fresh name and match the bodies,
    // so `forall t1. t1 -> t0` matches `forall u. u -> b` with t0 := b. A
    // solution that named one of the pair would carry it out of the scope
    // of its binders, so a paired name is in no scope a solution may name
    // (see State.paired), and a match that needs one fails.
    def pairedBinders(
        lvars: NonEmptyList[(Var.Bound, Kind)],
        lin: Type,
        rvars: NonEmptyList[(Var.Bound, Kind)],
        rin: Type,
        state: State
    ): Option[State] = {
      val used: Set[Var.Bound] =
        leftNames ++ env.keySet ++ state.fromFixed.keySet ++ state.toFixed.keySet ++
          state.rightFrees.keySet ++ state.paired ++ freeBoundTyVars(
            lin :: rin :: Nil
          ) ++
          binderNames(lin) ++ binderNames(rin) ++
          lvars.iterator.map(_._1) ++ rvars.iterator.map(_._1)
      val fresh = alignBinders(lvars, used).map(_._2)
      def renamed(vars: NonEmptyList[(Var.Bound, Kind)], in: Type): Type =
        substituteVar(
          in,
          vars.iterator
            .map(_._1)
            .zip(fresh.iterator)
            .map { case (a, n) => (a: Type.Var) -> (TyVar(n): Type) }
            .toMap
        )
      // no solution names a paired binder (see State.paired)
      loop(
        renamed(lvars, lin),
        renamed(rvars, rin),
        state.copy(paired = state.paired ++ fresh.iterator),
        atRoot = false
      )
        .map(_.copy(paired = state.paired))
    }

    // `atRoot` holds while `to` is the whole right side: its outer binders
    // scope over the whole match, so a solution may mention them.
    def loop(
        from: Type,
        to: Type,
        state: State,
        atRoot: Boolean
    ): Option[State] =
      to match {
        case TyVar(toB: Var.Bound)
            if state.getTo(toB).nonEmpty &&
              // a right forall binder of the same name shadows the existential
              !state.rightFrees.contains(toB) &&
              // If both sides are solver vars, prefer the left-side branch below.
              // That keeps behavior consistent with existing from-var solving.
              !(from match {
                case TyVar(fromB: Var.Bound) => state.getFrom(fromB).nonEmpty
                case _                       => false
              }) =>
          loopSolveTo(from, toB, state)
        case _ =>
          from match {
            case TyVar(b: Var.Bound) =>
              state.getFrom(b) match {
                case Some((kind, opt)) =>
                  opt match {
                    case BoundState.Unknown =>
                      to match {
                        case tv @ TyVar(toB: Var.Bound) =>
                          // `rightFrees` are RHS forall-bound names currently in scope.
                          // If we bind `b` to one of these names, we must remember the
                          // exact name so later occurrences of `b` are forced to the same
                          // RHS binder (not just any same-kinded binder).
                          state.rightFrees.get(toB) match {
                            case Some(toBKind) =>
                              if (Kind.leftSubsumesRight(kind, toBKind)) {
                                Some(
                                  state.updatedFrom(
                                    b,
                                    (toBKind, BoundState.Free(toB))
                                  )
                                )
                              } else None
                            case None =>
                              // `env` vars are fixed names already in scope on the RHS.
                              // Matching against them is a concrete substitution, not a
                              // free RHS-forall witness, so store as Fixed(TyVar(toB)).
                              env.get(toB) match {
                                case Some(toBKind)
                                    if (Kind
                                      .leftSubsumesRight(kind, toBKind)) =>
                                  Some(
                                    state.updatedFrom(
                                      b,
                                      (toBKind, BoundState.Fixed(tv))
                                    )
                                  )
                                case _ =>
                                  state.getTo(toB) match {
                                    case Some((toBKind, _))
                                        if (Kind
                                          .leftSubsumesRight(kind, toBKind)) =>
                                      // RHS existential var: keep a symbolic link from
                                      // the left var to this right var. If the right var
                                      // later solves, we compose that into fromSubs at
                                      // result extraction.
                                      Some(
                                        state.updatedFrom(
                                          b,
                                          (toBKind, BoundState.Free(toB))
                                        )
                                      )
                                    case _ => None
                                  }
                              }
                            // don't set to vars to non-free bound variables
                            // this shouldn't happen in real inference
                          }
                        case _ if freeVarsInScopeForFromSolve(to, state) =>
                          // We only allow non-variable substitutions that are closed with
                          // respect to out-of-scope binders. RHS foralls currently in
                          // scope (`rightFrees`) and RHS solver vars (`toFixed`) are
                          // safe to reference.
                          Some(
                            state.updatedFrom(b, (kind, BoundState.Fixed(to)))
                          )
                        case _ => None
                      }
                    case BoundState.Fixed(set) =>
                      if (set.sameAs(to)) Some(state)
                      else None
                    case BoundState.Free(rightName) =>
                      // `b` was previously matched to a specific RHS forall binder.
                      // Keep that identity stable across repeated uses of `b`
                      // (e.g. `a -> a` cannot match `x -> y`).
                      to match {
                        case TyVar(toB: Var.Bound) if rightName === toB =>
                          Some(state)
                        case _ => None
                      }
                  }
                case None =>
                  // not a variable we can solve: only a paired binder, which
                  // matches itself, can still match the right
                  to match {
                    case TyVar(toB: Var.Bound)
                        if state.paired(b) && (toB === b) =>
                      Some(state)
                    case _ => None
                  }
              }
            case TyApply(a, b) =>
              to match {
                case TyApply(ta, tb) =>
                  // Descend structurally on both sides of application. This is sound
                  // because nested left-side quantifiers do not become instantiation
                  // variables: the ForAll branch below removes those binders from the
                  // `fixed` map while recursing and restores any outer solutions after.
                  // So argument-position recursion cannot "lift" inner left binders
                  // into top-level frees/substitutions.
                  loop(a, ta, state, atRoot = false).flatMap { s1 =>
                    loop(b, tb, s1, atRoot = false)
                  }
                case fa: ForAll =>
                  // the binders must not shadow a name in scope on the right,
                  // including the right existentials; and a new name must not be
                  // one the left side uses, or it would match that by name
                  val fa1 = fa.unshadowAvoiding(
                    state.rightFrees.keySet ++ env.keySet ++ state.toFixed.keySet,
                    leftNames
                  )

                  loop(
                    from,
                    fa1.in,
                    state.copy(rightFrees =
                      state.rightFrees ++ fa1.vars.iterator
                    ),
                    atRoot = false
                  )
                    .flatMap { s1 =>
                      // A left var matched in here to one of these binders, or to
                      // a type naming one, would carry the name out of its scope,
                      // where it means nothing or another binder of the same
                      // name. Only the outer binders of `to` scope over the
                      // whole match, and callers keep them in scope.
                      val bound = fa1.vars.iterator.map(_._1).toSet
                      val escapes = !atRoot && exists(s1.fromFixed) {
                        case (_, (_, BoundState.Free(r)))  => bound(r)
                        case (_, (_, BoundState.Fixed(t))) =>
                          exists(freeBoundTyVars(t :: Nil))(bound)
                        case (_, (_, BoundState.Unknown)) => false
                      }
                      if (escapes) None
                      else Some(s1.copy(rightFrees = state.rightFrees))
                    }
                case _ => None
              }
            case ForAll(shadows, from1) =>
              pairs(Quantifier.Universal, shadows, to) match {
                case Some((rvars, rin)) =>
                  pairedBinders(shadows, from1, rvars, rin, state)
                case None =>
                  // These binders are local to `from1`; they are rigid and cannot be solved
                  // as top-level instantiation variables. Remove any colliding entries while
                  // descending, then restore only the previous outer state on return.
                  val noShadow =
                    state.removeFromFixed(shadows.iterator.map(_._1))
                  loop(from1, to, noShadow, atRoot).map { s1 =>
                    s1.addFromFixed(shadows.iterator.flatMap { case (v, _) =>
                      state.getFrom(v).map(v -> _)
                    })
                  }
              }
            case ex: Exists =>
              // Two spellings of one type can list the binders of an exists in
              // different orders, which do not pair, so failing that compare the
              // whole types, as when the binders don't line up at all.
              pairs(Quantifier.Existential, ex.vars, to)
                .flatMap { case (rvars, rin) =>
                  pairedBinders(ex.vars, ex.in, rvars, rin, state)
                }
                .orElse {
                  // We can't use sameAt to compare Var.Bound since we know the variances
                  // there.
                  // Compare `from` with the left vars solved so far substituted in:
                  // otherwise a solved left var would match a right name that happens
                  // to be spelled the same.
                  val solved: Map[Type.Var, Type] =
                    state.fromFixed.iterator.collect {
                      case (b, (_, BoundState.Fixed(t))) => (b: Type.Var) -> t
                      case (b, (_, BoundState.Free(r)))  =>
                        (b: Type.Var) -> TyVar(r)
                    }.toMap
                  val ex1 = substituteVar(ex, solved)
                  // If we only matched via sameAs, unresolved Unknown vars that are free
                  // in `from` would be unsound (they later round-trip as quantified frees).
                  val hasUnknown = exists(freeBoundTyVars(ex1 :: Nil)) { b =>
                    state.getFrom(b) match {
                      case Some((_, BoundState.Unknown)) => true
                      case _                             => false
                    }
                  }
                  if (!hasUnknown && ex1.sameAs(to)) Some(state)
                  else None
                }
            case leaf: Leaf =>
              // not a bound var (that case is above), so it has none to solve
              if (leaf.sameAs(to)) Some(state) else None
          }
      }

    val initState = State(
      fromFixed =
        vars.iterator.map { case (v, a) => (v, (a, BoundState.Unknown)) }.toMap,
      toFixed = toVars.iterator.map { case (v, a) =>
        (v, (a, BoundState.Unknown))
      }.toMap,
      rightFrees = Map.empty,
      paired = Set.empty
    )

    loop(from, to, initState, atRoot = true)
      .map { state =>
        val toSubMap: Map[Type.Var, Type] = state.toFixed.iterator.collect {
          case (t, (_, BoundState.Fixed(f))) =>
            (t: Type.Var) -> f
        }.toMap

        // Compose left substitutions through solved right existentials so callers
        // see fully-materialized from-side substitutions when possible.
        val fromSubs = state.fromFixed.iterator
          .flatMap {
            case (t, (k, BoundState.Fixed(f))) =>
              Some((t, (k, substituteVar(f, toSubMap))))
            case (t, (k, BoundState.Free(t1))) =>
              toSubMap.get(t1).map { solved =>
                (t, (k, substituteVar(solved, toSubMap)))
              }
            case (_, (_, BoundState.Unknown)) =>
              None
          }
          .to(SortedMap)

        Instantiation(
          frees = state.fromFixed.iterator
            .collect {
              case (t, (k, BoundState.Free(t1))) if !toSubMap.contains(t1) =>
                (t, (k, t1))
              case (t, (k, BoundState.Unknown)) => (t, (k, t))
            }
            .to(SortedMap),
          subs = fromSubs,
          toFrees = state.toFixed.iterator
            .collect {
              case (t, (k, BoundState.Free(t1))) => (t, (k, t1))
              case (t, (k, BoundState.Unknown))  => (t, (k, t))
            }
            .to(SortedMap),
          toSubs = state.toFixed.iterator
            .collect { case (t, (k, BoundState.Fixed(f))) =>
              (t, (k, f))
            }
            .to(SortedMap)
        )
      }
  }

  /** Return the Bound and Skolem variables that are free in the given list of
    * types
    */
  def freeTyVars(ts: List[Type]): List[Type.Var] = {
    val seen = scala.collection.mutable.HashSet.empty[Type.Var]
    val acc = List.newBuilder[Type.Var]
    val check = scala.collection.mutable.ArrayDeque.empty[Type | ExitBound]
    val boundCount = scala.collection.mutable.HashMap.empty[Type.Var.Bound, Int]

    inline def foreach[A](iter: Iterator[A])(inline fn: A => Unit): Unit =
      while (iter.hasNext) {
        fn(iter.next())
      }

    inline def record(tv: Type.Var): Unit =
      if (seen.add(tv)) acc += tv

    def bind(vars: List[Type.Var.Bound]): Unit =
      foreach(vars.iterator) { v =>
        boundCount.updateWith(v) {
          case Some(i) => Some(i + 1)
          case None    => Some(1)
        }: Unit
      }

    inline def unbind(vars: List[Type.Var.Bound]): Unit =
      foreach(vars.iterator) { v =>
        boundCount.updateWith(v) {
          case Some(1) => None
          case Some(i) => Some(i - 1)
          case None    => None
        }: Unit
      }

    inline def isBound(v: Type.Var.Bound): Boolean =
      boundCount.get(v) match {
        case Some(c) => c > 0
        case None    => false
      }

    foreach(ts.iterator)(check.append(_))

    while (check.nonEmpty) {
      check.removeHead() match {
        case t: Type =>
          t match {
            case Type.TyVar(tv) =>
              tv match {
                case b: Type.Var.Bound if !isBound(b) =>
                  record(b)
                case _: Type.Var.Bound =>
                  ()
                case sk: Type.Var.Skolem =>
                  record(sk)
              }
            case Type.TyApply(a, b) =>
              check.prepend(b)
              check.prepend(a)
            case Type.ForAll(vars, in) =>
              val vs = vars.toList.map(_._1)
              bind(vs)
              check.prepend(ExitBound(vs))
              check.prepend(in)
            case Type.Exists(vars, in) =>
              val vs = vars.toList.map(_._1)
              bind(vs)
              check.prepend(ExitBound(vs))
              check.prepend(in)
            case _: (Type.TyMeta | Type.TyConst) =>
              ()
          }
        case ExitBound(vars) =>
          unbind(vars)
      }
    }

    acc.result()
  }

  private[bosatsu] inline def foreachFreeTyVar(tpe: Type)(
      inline visit: Type.Var => Unit
  ): Unit =
    tpe match {
      case TyVar(v)              => visit(v)
      case _: (TyConst | TyMeta) => ()
      case other                 => freeTyVars(other :: Nil).foreach(visit(_))
    }

  /** Return the Bound variables that are free in the given list of types
    */
  def freeBoundTyVars(ts: List[Type]): List[Type.Var.Bound] =
    freeTyVars(ts).collect { case b @ Type.Var.Bound(_) => b }

  final inline def normalize(tpe: Type): Type = tpe.normalize

  private def normalizeLeafApply(la: Leaf | TyApply): Leaf | TyApply =
    la match {
      case leaf: Leaf  => leaf
      case ta: TyApply => ta.normalize
    }

  /** Normalize a quantified type: drop the binders that bind nothing, then the
    * blocks left empty, merging the blocks of one quantifier that this makes
    * adjacent, order the binders of each block by their first appearance in the
    * body and give them canonical names in the order of the prefix.
    *
    * A binder binds nothing if the body does not mention its variable, or a
    * binder nearer the body has its name. Variables only occur in the body of a
    * prefix, never in its kinds, so this is all a binder can be used for.
    * Binders of one quantifier commute, so merging and ordering the binders of
    * a block keeps the type. The order of the blocks is kept.
    */
  private def normalizeQuantified(t: ForAll | Exists): Type = {
    val (blocks, body0) = prefix(t)
    val inFree = freeBoundTyVars(body0 :: Nil)
    val order = inFree.iterator.zipWithIndex.toMap

    val sorted = usedBlocks(blocks, order.contains).map { case (q, vs) =>
      (q, vs.sortBy { case (b, _) => order(b) })
    }

    val boundNames = sorted.iterator.flatMap(_._2.iterator.map(_._1)).toSet
    val frees = inFree.iterator.filterNot(boundNames).toSet
    val bs = alignBinders(sorted.flatMap(_._2.toList), frees)

    if (bs.isEmpty) normalizeLeafApply(body0)
    else {
      val renamed: Map[Var.Bound, Var.Bound] =
        bs.iterator.map { case ((bold, _), bnew) => bold -> bnew }.toMap
      val subMap =
        renamed.iterator.map { case (bold, bnew) =>
          (bold: Type.Var) -> (TyVar(bnew): Type.Leaf)
        }.toMap
      val body = normalizeLeafApply(substituteLeafApplyVar(body0, subMap))
      val blocks1 = sorted.map { case (q, vs) =>
        (q, vs.map { case (b, k) => (renamed(b), k) })
      }
      quantifyPrefix(blocks1, body)
    }
  }

  /** The binders of `blocks` that a body whose free variables satisfy `free`
    * uses, in order: a binder is unused if the body does not mention its
    * variable or a binder nearer the body has its name. Blocks left empty are
    * dropped, and the blocks of one quantifier this makes adjacent merge, which
    * keeps the type since binders of one quantifier commute.
    */
  private def usedBlocks(
      blocks: List[QuantifierBlock],
      free: Var.Bound => Boolean
  ): List[QuantifierBlock] = {
    val (_, kept) =
      blocks.foldRight(
        (
          Set.empty[Var.Bound],
          List.empty[(Quantifier, List[(Var.Bound, Kind)])]
        )
      ) { case ((q, vars), (inner, acc)) =>
        val (inner1, used) =
          vars.toList.foldRight((inner, List.empty[(Var.Bound, Kind)])) {
            case (b @ (n, _), (seen, keep)) =>
              (seen + n, if (free(n) && !seen(n)) b :: keep else keep)
          }
        (inner1, (q, used) :: acc)
      }

    kept.foldRight(List.empty[QuantifierBlock]) { case ((q, vs), acc) =>
      NonEmptyList.fromList(vs) match {
        case None      => acc
        case Some(nel) =>
          acc match {
            case (q1, vs1) :: rest if q == q1 => (q, nel ::: vs1) :: rest
            case _                            => (q, nel) :: acc
          }
      }
    }
  }

  /** `blocks` over `body` without the binders `body` does not use (see
    * [[usedBlocks]]). This is the same type as quantifyPrefix gives.
    */
  def quantifyPrefixUsed(blocks: List[QuantifierBlock], body: Type): Type = {
    val free = freeBoundTyVars(body :: Nil).toSet
    quantifyPrefix(usedBlocks(blocks, free), body)
  }

  /** Check for unused binders when the type's normal form is already needed.
    * Normalization can only shorten the prefix by dropping binders, and can
    * only merge blocks after a drop. Comparing the prefixes avoids walking the
    * bodies again for types with every binder used.
    */
  private[rankn] def hasUnusedPrefixBinders(t: Type): Boolean = {
    @annotation.tailrec
    def shortened(written: Type, normalized: Type): Boolean =
      written match {
        case ForAll(ws, in) =>
          normalized match {
            case ForAll(ns, body) =>
              ws.length != ns.length || shortened(in, body)
            case _ => true
          }
        case Exists(ws, in) =>
          normalized match {
            case Exists(ns, body) =>
              ws.length != ns.length || shortened(in, body)
            case _ => true
          }
        case _: (Leaf | TyApply) => false
      }

    t match {
      case _: (ForAll | Exists) => shortened(t, t.normalize)
      case _                    => false
    }
  }

  /** t without the binders of its prefix that its body does not use, which is
    * the same type, or None when every binder is used. Unlike normalize, this
    * renames nothing. An unused binder can split a block in two:
    * `exists a. forall u. exists b. T` is `exists a, b. T`.
    */
  def dropUnusedPrefixBinders(t: Type): Option[Type] =
    t match {
      case _: (ForAll | Exists) =>
        val (blocks, body) = prefix(t)
        val used = usedBlocks(blocks, freeBoundTyVars(body :: Nil).toSet)
        def binders(bs: List[QuantifierBlock]) =
          bs.iterator.map(_._2.length).sum
        Option.when(
          used.length != blocks.length || binders(used) != binders(blocks)
        ) {
          quantifyPrefix(used, body)
        }
      case _ => None
    }

  def kindOfOption(
      cons: TyConst => Option[Kind]
  ): Type => Option[Kind] = {
    val unknown: Either[Unit, Kind] = Left(())
    val consE = (tc: TyConst) => cons(tc).fold(unknown)(Right(_))
    val fn = kindOf[Unit](_ => (), _ => (), (_, _, _) => (), consE)

    fn.andThen {
      case Right(kind) => Some(kind)
      case Left(_)     => None
    }
  }

  def kindOf[A](
      unknownVar: Var.Bound => A,
      invalidApply: TyApply => A,
      kindSubsumeError: (TyApply, Kind.Cons, Kind) => A,
      cons: TyConst => Either[A, Kind]
  ): Type => Either[A, Kind] =
    foldKinds[Either[A, Kind]](Right(_), b => Left(unknownVar(b)), cons) {
      (ap, left, right) =>
        (left, right).tupled.flatMap { case (fn, arg) =>
          Kind.validApply[A](fn, arg, invalidApply(ap))(
            kindSubsumeError(ap, _, arg)
          )
        }
    }

  /** Evaluate kinds with lexical binders. The signature reader can also
    * represent an undisclosed private kind. Cache each scoped subproblem and
    * trampoline child visits so deeply nested serialized types are stack safe.
    */
  private[bosatsu] def foldKinds[A](
      known: Kind => A,
      unbound: Var.Bound => A,
      const: TyConst => A
  )(applyKind: (TyApply, A, A) => A): Type => A = {
    val fn = memoizeDagHashedConcurrent[(Type, Map[Var.Bound, Kind]), Eval[A]] {
      case ((tpe, locals), rec) =>
        tpe match {
          case TyVar(b @ Var.Bound(_)) =>
            Eval.now(locals.get(b).fold(unbound(b))(known))
          case TyVar(Var.Skolem(_, k, _, _)) => Eval.now(known(k))
          case TyMeta(Meta(k, _, _, _, _))   => Eval.now(known(k))
          case tc @ TyConst(_)               => Eval.now(const(tc))
          case ap @ TyApply(left, right)     =>
            Eval
              .defer(rec((left, locals)))
              .flatMap { lk =>
                rec((right, locals)).map(rk => applyKind(ap, lk, rk))
              }
              .memoize
          case ForAll(vars, in) =>
            Eval.defer(rec((in, locals ++ vars.toList))).memoize
          case Exists(vars, in) =>
            Eval.defer(rec((in, locals ++ vars.toList))).memoize
        }
    }
    t => fn((t, Map.empty)).value
  }

  /** These are upper-case to leverage scala's pattern matching on upper-cased
    * vals
    */
  val BoolType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Bool")))
  val DictType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Dict")))

  /** The largest arity of the predef function types, Fn1 to FnN, and of the
    * predef tuple types, Tuple1 to TupleN.
    */
  inline val MaxArity = 32

  object FnType {
    inline val MaxSize = MaxArity

    private def predefFn(n: Int) = TyConst(Const.predef(s"Fn$n"))
    private val tpes = (1 to MaxSize).map(predefFn)
    private val fnMap: Map[TyConst, (TyConst, Int)] =
      (1 to MaxSize).iterator.map { idx =>
        val tyconst = tpes(idx - 1)
        tyconst -> (tyconst, idx)
      }.toMap

    object ValidArity {
      def unapply(n: Int): Boolean =
        (1 <= n) && (n <= MaxSize)
    }

    def apply(n: Int): Type.TyConst =
      if (ValidArity.unapply(n)) tpes(n - 1)
      else {
        throw new IllegalArgumentException(
          s"invalid FnType arity = $n, must be 0 < n <= $MaxSize"
        )
      }

    def maybeFakeName(n: Int): Type.TyConst =
      if (n <= MaxSize) apply(n)
      else {
        // This type doesn't exist but we will catch it in typechecking etc...
        predefFn(n)
      }

    def unapply(tpe: Type): Option[(Type.TyConst, Int)] =
      tpe match {
        case tyConst @ Type.TyConst(_) => fnMap.get(tyConst)
        case _                         => None
      }

    // FnType -> Kind(Kind.Type.contra, Kind.Type.co),
    val FnKinds: List[(Type.TyConst, Kind)] = {
      // -* -> -* ... -> +* -> *
      def kindSize(n: Int): Kind =
        Kind((Vector.fill(n)(Kind.Type.contra) :+ Kind.Type.co)*)

      tpes.iterator.zipWithIndex.map { case (t, n1) =>
        (t, kindSize(n1 + 1))
      }.toList
    }
  }
  val IntType: Type.TyConst = TyConst(Const.predef(PredefName.typeName("Int")))
  val Int64Type: Type.TyConst =
    TyConst(
      Const.Defined(
        ReservedPackage.Int64.name,
        ReservedPackage.Int64.typeName("Int64")
      )
    )
  val Float64Type: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Float64")))
  val ListType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("List")))
  val OptionType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Option")))
  val StrType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("String")))
  val CharType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Char")))
  val TestType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Test")))
  val ProgTestType: Type.TyConst =
    TyConst(
      Const.Defined(
        ReservedPackage.Prog.name,
        ReservedPackage.Prog.typeName("ProgTest")
      )
    )
  val UnitType: Type.TyConst =
    TyConst(Const.predef(PredefName.typeName("Unit")))

  /** `exists a. a`, the top of the subtype order on types of kind Type: a value
    * of any such type packs into it, hiding its whole type.
    */
  val top: Type = {
    val a = Var.Bound("a")
    exists(NonEmptyList.one((a, Kind.Type)), TyVar(a))
  }

  /** `forall a. a`, the bottom of the subtype order on types of kind Type: it
    * instantiates to any such type. No value has it.
    */
  val bottom: Type = {
    val a = Var.Bound("a")
    forAll(NonEmptyList.one((a, Kind.Type)), TyVar(a))
  }

  def const(pn: PackageName, name: TypeName): Type.Leaf =
    TyConst(Type.Const.Defined(pn, name))

  object Fun {
    def ifValid(from: NonEmptyList[Type], to: Type): Option[Type.Rho] = {
      val len = from.length
      if (len <= FnType.MaxSize)
        Some(apply(from, to))
      else None
    }

    def unapply(t: Type): Option[(NonEmptyList[Type], Type)] = {
      def check(
          n: Int,
          t: Type,
          applied: List[Type],
          last: Type
      ): Option[(NonEmptyList[Type], Type)] =
        t match {
          case TyApply(inner, arg) =>
            check(n + 1, inner, arg :: applied, last)
          case FnType((_, arity)) if n == (arity + 1) =>
            // we need arity types and 1 result type
            // we know applied has length == n and arity in [1, MaxSize]
            val args = NonEmptyList.fromListUnsafe(applied)
            Some((args, last))
          case _ => None
        }

      t match {
        case TyApply(inner, last) =>
          check(1, inner, Nil, last)
        case _ => None
      }
    }

    /** Match if a type is a simple universal function, which is to say forall
      * a, b. C -> D where the result type is a Rho type.
      */
    object SimpleUniversal {
      def unapply(t: Type): Option[
        (NonEmptyList[(Type.Var.Bound, Kind)], NonEmptyList[Type], Type)
      ] =
        t match {
          case ForAll(univ, Fun(args, resT)) =>
            resT match {
              case fa: ForAll =>
                // Keep binder order for proofs that specialize the result.
                val avoid =
                  univ.iterator.map(_._1).toSet ++ freeBoundTyVars(args.toList)
                val result = fa.unshadow(avoid)
                Some((univ ::: result.vars, args, result.in))
              case res => Some((univ, args, res))
            }
          case _ => None
        }
    }

    def apply(from: NonEmptyList[Type], to: Type): TyApply = {
      val arityFn = FnType.maybeFakeName(from.length)
      val withArgs = from.foldLeft(arityFn: (Leaf | TyApply))(TyApply(_, _))
      TyApply(withArgs, to)
    }
    def apply(from: Type, to: Type): TyApply =
      apply(NonEmptyList.one(from), to)

    def arity(t: Type): Int =
      t match {
        case ForAll(_, t) => arity(t)
        case Exists(_, t) => arity(t)
        case Fun(args, _) => args.length
        case _            => 0
      }
  }

  object Tuple {
    object Arity {
      private def alloc(i: Int): Type.TyConst =
        TyConst(Type.Const.predef(s"Tuple$i"))

      private val tupTypes: Array[Type.TyConst] =
        (Iterator.single(UnitType) ++ (1 to MaxArity).iterator.map(
          alloc
        )).toArray

      private val arities: Map[Type.TyConst, Int] =
        tupTypes.iterator.zipWithIndex.toMap

      def apply(n: Int): Type.TyConst =
        if (n <= MaxArity) tupTypes(n)
        else alloc(n)

      def unapply(t: Type): Option[Int] =
        t match {
          case tc: Type.TyConst =>
            arities.get(tc) match {
              case None  => largerArity(tc)
              case found => found
            }
          case _ => None
        }

      // apply(n) for n > MaxArity names a tuple type that predef does not
      // define (typechecking reports that), but tuple types of every size
      // still round trip through apply and unapply.
      private def largerArity(tc: Type.TyConst): Option[Int] =
        tc match {
          case Type.TyConst(Const.Predef(cons)) =>
            cons.asString match {
              case s"Tuple$digits" => digits.toIntOption
              case _               => None
            }
          case _ => None
        }
    }

    def unapply(t: Type): Option[List[Type]] = {
      def loop(idx: Int, t: Type, acc: List[Type]): Option[List[Type]] =
        t match {
          case Arity(a) if idx == a => Some(acc)
          case TyApply(left, right) =>
            loop(idx + 1, left, right :: acc)
          case _ => None
        }

      loop(0, t, Nil)
    }

    def apply(ts: List[Type]): Leaf | TyApply = {
      val sz = ts.size
      val root: Leaf | TyApply = Arity(sz)
      ts.foldLeft(root)((acc, t) => TyApply(acc, t))
    }

    val Kinds: List[(Type.TyConst, Kind)] = {
      // +* -> +* ... -> +* -> *
      def kindSize(n: Int): Kind =
        Kind(Vector.fill(n)(Kind.Type.co)*)

      (1 to MaxArity).iterator.map(n => (Arity(n), kindSize(n))).toList
    }
  }

  object OptionT {
    def unapply(t: Type): Option[Type] =
      t match {
        case TyApply(OptionType, t) => Some(t)
        case _                      => None
      }
  }

  object DictT {
    def unapply(t: Type): Option[(Type, Type)] =
      t match {
        case TyApply(TyApply(DictType, kt), vt) => Some((kt, vt))
        case _                                  => None
      }
  }

  object ListT {
    def unapply(t: Type): Option[Type] =
      t match {
        case TyApply(ListType, t) => Some(t)
        case _                    => None
      }
  }

  sealed abstract class Const derives CanEqual {
    def toDefined: Const.Defined
  }
  object Const {
    case class Defined(packageName: PackageName, name: TypeName) extends Const {
      def toDefined: Defined = this
    }

    def predef(name: String): Defined =
      Defined(PackageName.PredefName, TypeName(Identifier.Constructor(name)))

    /** A Predef type, such as a checked `PredefName.typeName("Bool")` */
    def predef(name: TypeName): Defined =
      Defined(PackageName.PredefName, name)

    object Predef {
      def unapply(c: Const): Option[Identifier.Constructor] =
        c match {
          case Defined(PackageName.PredefName, TypeName(cons)) => Some(cons)
          case _                                               => None
        }
    }

    implicit def orderTyConst[A <: Const]: Order[A] =
      new Order[A] {
        def compare(a: A, b: A) = {
          val Const.Defined(p0, n0) = a.toDefined
          val Const.Defined(p1, n1) = b.toDefined
          val c = Ordering[PackageName].compare(p0, p1)
          if (c == 0) Ordering[TypeName].compare(n0, n1) else c
        }
      }

    implicit val orderingTyConst: Ordering[Const] = orderTyConst.toOrdering
  }

  sealed abstract class Var {
    def name: String
  }
  object Var {
    case class Bound(name: String) extends Var
    case class Skolem(name: String, kind: Kind, existential: Boolean, id: Long)
        extends Var

    object Bound {
      private val cache: Array[Bound] =
        ('a' to 'z').map(c => new Bound(c.toString)).toArray

      def apply(str: String): Bound =
        if (str.length == 1) {
          val c = str.charAt(0)
          if ('a' <= c && c <= 'z') {
            cache(c - 'a')
          } else new Bound(str)
        } else new Bound(str)

      implicit val orderBound: Order[Bound] =
        Order.by[Bound, String](_.name)
    }

    implicit val varOrdering: Ordering[Var] =
      new Ordering[Var] {
        def compare(a: Var, b: Var): Int =
          (a, b) match {
            case (Bound(a), Bound(b)) => a.compareTo(b)
            case (Bound(_), _)        => -1
            case (Skolem(n0, k0, ex0, i0), Skolem(n1, k1, ex1, i1)) =>
              val c = java.lang.Long.compare(i0, i1)
              if (c != 0) c
              else {
                val cn = n0.compareTo(n1)
                if (cn != 0) cn
                else {
                  val c = java.lang.Boolean.compare(ex0, ex1)
                  if (c != 0) c
                  else Order[Kind].compare(k0, k1)
                }
              }
            case (Skolem(_, _, _, _), _) => 1
          }
      }

    implicit val orderVar: Order[Var] =
      Order.fromOrdering(using varOrdering)
  }

  val allBinders: LazyList[Var.Bound] =
    Identifier.Bindable.allBinderNames.map(Var.Bound(_))

  def alignBinders[A](
      items: NonEmptyList[A],
      avoid: Var.Bound => Boolean
  ): NonEmptyList[(A, Var.Bound)] = {
    val sz = items.size
    // for some reason on 2.11 we need to do .iterator or this will be an infinite loop
    val bs = NonEmptyList.fromListUnsafe(
      allBinders.iterator.filterNot(avoid).take(sz).toList
    )
    NonEmptyList((items.head, bs.head), items.tail.zip(bs.tail))
  }

  def alignBinders[A](
      items: List[A],
      avoid: Var.Bound => Boolean
  ): List[(A, Var.Bound)] =
    NonEmptyList.fromList(items) match {
      case Some(nel) => alignBinders(nel, avoid).toList
      case None      => Nil
    }

  /** A type that inference solves by writing ref.
    *
    * level counts the existential scopes that enclosed inference when the meta
    * was made: checking against a type with an existential to skolemize opens
    * one, and its existential metas are made inside it. Inference keeps every
    * meta's solution free of metas from a deeper level: solving a meta first
    * lowers the deeper metas in its solution to its level. The types in a
    * scope's environment were made outside it, so they can't refer to the
    * existential metas it binds.
    */
  case class Meta(
      kind: Kind,
      id: Long,
      existential: Boolean,
      level: Int,
      ref: Ref[Option[Type.Tau]]
  )

  object Meta {
    implicit val orderingMeta: Ordering[Meta] =
      new Ordering[Meta] {
        def compare(x: Meta, y: Meta): Int =
          if (x.existential) {
            if (y.existential) java.lang.Long.compare(x.id, y.id)
            else -1
          } else {
            if (!y.existential) java.lang.Long.compare(x.id, y.id)
            else 1
          }
      }
  }

  given Hashable[Type] with {
    private def loopVar[B](
        v: Type.Var,
        bound: List[Type.Var.Bound],
        algo: Algo[B]
    )(hasher: algo.Hasher): algo.Hasher =
      v match {
        case b: Type.Var.Bound =>
          val idx = bound.indexOf(b)
          if (idx >= 0) {
            val withTag = Hashable[Int].addHash(0, algo)(hasher)
            Hashable[Int].addHash(idx, algo)(withTag)
          } else {
            val withTag = Hashable[Int].addHash(1, algo)(hasher)
            Hashable[Type.Var.Bound].addHash(b, algo)(withTag)
          }
        case s: Type.Var.Skolem =>
          val withTag = Hashable[Int].addHash(2, algo)(hasher)
          Hashable[Type.Var.Skolem].addHash(s, algo)(withTag)
      }

    private def loopType[B](
        t: Type,
        bound: List[Type.Var.Bound],
        algo: Algo[B]
    )(hasher: algo.Hasher): algo.Hasher =
      t match {
        case Type.TyConst(Type.Const.Predef(cons)) =>
          val withTag = Hashable[Int].addHash(3, algo)(hasher)
          val withCons =
            Hashable[Identifier.Constructor].addHash(cons, algo)(withTag)
          withCons
        case Type.TyConst(Type.Const.Defined(pack, name)) =>
          val withTag = Hashable[Int].addHash(4, algo)(hasher)
          val withPack = Hashable[PackageName].addHash(pack, algo)(withTag)
          Hashable[TypeName].addHash(name, algo)(withPack)
        case Type.TyVar(v) =>
          loopVar(v, bound, algo)(hasher)
        case Type.TyMeta(meta) =>
          val withTag = Hashable[Int].addHash(5, algo)(hasher)
          val withId = Hashable[Long].addHash(meta.id, algo)(withTag)
          val withExistential =
            Hashable[Boolean].addHash(meta.existential, algo)(withId)
          val withKind =
            Hashable[Kind].addHash(meta.kind, algo)(withExistential)
          withKind
        case Type.TyApply(on, arg) =>
          val withTag = Hashable[Int].addHash(6, algo)(hasher)
          val withOn = loopType(on, bound, algo)(withTag)
          loopType(arg, bound, algo)(withOn)
        case Type.ForAll(vars, in) =>
          val varsList = vars.toList
          val withTag = Hashable[Int].addHash(7, algo)(hasher)
          val withSize = Hashable[Int].addHash(varsList.size, algo)(withTag)
          val withKinds = varsList.foldLeft(withSize) { case (h, (_, kind)) =>
            Hashable[Kind].addHash(kind, algo)(h)
          }
          val bound1 = varsList.reverse.map(_._1) ::: bound
          loopType(in, bound1, algo)(withKinds)
        case Type.Exists(vars, in) =>
          val varsList = vars.toList
          val withTag = Hashable[Int].addHash(8, algo)(hasher)
          val withSize = Hashable[Int].addHash(varsList.size, algo)(withTag)
          val withKinds = varsList.foldLeft(withSize) { case (h, (_, kind)) =>
            Hashable[Kind].addHash(kind, algo)(h)
          }
          val bound1 = varsList.reverse.map(_._1) ::: bound
          loopType(in, bound1, algo)(withKinds)
      }

    def addHash[B](tpe: Type, algo: Algo[B])(
        hasher: algo.Hasher
    ): algo.Hasher =
      loopType(tpe.normalize, Nil, algo)(hasher)
  }

  /** Final the set of all of Metas inside the list of given types
    */
  def metaTvs(s: List[Type]): SortedSet[Meta] = {
    val metas = scala.collection.mutable.HashSet.empty[Meta]
    val check = scala.collection.mutable.ArrayDeque.empty[Type]

    val initIter = s.iterator
    while (initIter.hasNext) {
      check.append(initIter.next())
    }

    while (check.nonEmpty) {
      check.removeHead() match {
        case ForAll(_, r)  => check.prepend(r)
        case Exists(_, r)  => check.prepend(r)
        case TyApply(a, r) =>
          check.prepend(r)
          check.prepend(a)
        case TyMeta(m) => metas.add(m): Unit
        case _         => ()
      }
    }

    SortedSet.from(metas)
  }

  /** Every binder written anywhere in tpes, including those nested in the body
    * of a quantified type. A fresh name must avoid all of them: a meta solved
    * to a name is filled in by zonking, which can't rename a binder, so a
    * binder with that name anywhere around the meta would capture it.
    */
  def tyVarBinders(tpes: List[Type]): Set[Type.Var.Bound] = {
    @annotation.tailrec
    def loop(tpes: List[Type], acc: Set[Type.Var.Bound]): Set[Type.Var.Bound] =
      tpes match {
        case Nil                            => acc
        case t :: rest if hasQuantifiers(t) =>
          val (blocks, body) = prefix(t)
          loop(
            body :: rest,
            acc ++ blocks.iterator.flatMap(_._2.iterator.map(_._1))
          )
        case Type.TyApply(arg, res) :: rest =>
          loop(arg :: res :: rest, acc)
        case _ :: rest => loop(rest, acc)
      }
    loop(tpes, Set.empty)
  }

  /** strange name, but the idea is to replace a Meta with a resolved Rho value.
    * I think the name resolve might be better, but the paper I started from
    * used zonk
    */
  def zonk[F[_]: Monad](
      transparent: SortedSet[Meta],
      readMeta: Meta => F[Option[Tau]],
      writeMeta: (Meta, Tau) => F[Unit]
  ): Meta => F[Option[Tau]] = {

    val pureNone = Monad[F].pure(Option.empty[Tau])

    lazy val fn: Meta => F[Option[Tau]] = { (m: Meta) =>
      if (m.existential && !transparent(m)) pureNone
      else
        readMeta(m).flatMap {
          case None => pureNone
          case (sm @ Some(tm: Type.TyMeta))
              if tm.toMeta.existential && !transparent(tm.toMeta) =>
            // don't zonk from non-existential past existential or we forget
            // that this variable is existential and can see through it
            Monad[F].pure(sm)
          case sty @ Some(ty) =>
            Tau.zonkMeta(ty)(fn).flatMap { ty1 =>
              if ((ty1: Type) == ty) Monad[F].pure(sty)
              else {
                // we were able to resolve more of the inner metas
                // inside ty, so update the state
                writeMeta(m, ty1).as(Some(ty1))
              }
            }
        }
    }

    fn
  }

  /** Resolve known meta variables nested inside t
    */
  def zonkMeta[F[_]: Applicative](
      t: Type
  )(m: Meta => F[Option[Type.Tau]]): F[Type] =
    t match {
      case _ if !t.containsMeta  => Applicative[F].pure(t)
      case rho: Rho              => zonkRhoMeta(rho)(m).widen
      case fa @ ForAll(vars, in) =>
        zonkRhoMeta(in)(m).map { tpe =>
          if (tpe eq in) fa
          else forAll(vars, tpe)
        }
    }

  /** Resolve known meta variables nested inside t
    */
  def zonkRhoMeta[F[_]: Applicative](
      t: Type.Rho
  )(mfn: Meta => F[Option[Type.Tau]]): F[Type.Rho] =
    t match {
      case _ if !t.containsMeta                    => Applicative[F].pure(t)
      case ex @ Exists(vars, la: (Leaf | TyApply)) =>
        zonkLeafApplyMeta(la)(mfn).map { in1 =>
          if (in1 eq la) ex
          else Exists(vars, in1)
        }
      case ex @ Exists(vars, ForAll(fvars, in)) =>
        zonkRhoMeta(in)(mfn).map { in1 =>
          if (in1 eq in) ex
          else Exists(vars, ForAll(fvars, in1))
        }
      case la: (Leaf | TyApply) => zonkLeafApplyMeta(la)(mfn).widen
    }

  /** Resolve known meta variables nested inside t. A meta's solution is a Tau,
    * which is a Leaf or a TyApply, so the result is one too.
    */
  def zonkLeafApplyMeta[F[_]: Applicative](
      t: Leaf | TyApply
  )(mfn: Meta => F[Option[Type.Tau]]): F[Leaf | TyApply] =
    t match {
      case _ if !t.containsMeta       => Applicative[F].pure(t)
      case ta @ Type.TyApply(on, arg) =>
        Applicative[F].map2(zonkLeafApplyMeta(on)(mfn), zonkMeta(arg)(mfn)) {
          (on1, arg1) =>
            if ((on1 eq on) && (arg1 eq arg)) ta
            else TyApply(on1, arg1)
        }
      case t @ Type.TyMeta(m) =>
        mfn(m).map {
          case None      => t
          case Some(tau) => tau
        }
      case (Type.TyConst(_) | Type.TyVar(_)) => Applicative[F].pure(t)
    }

  private object FullResolved extends TypeParser[Type] {
    lazy val parseRoot: P[Type] = {
      val tvar = Parser.lowerIdent.map(s => Type.TyVar(Type.Var.Bound(s)))
      val name =
        ((PackageName.parser <* P.string("::")) ~ Identifier.consParser)
          .map { case (p, n) =>
            Type.TyConst(Type.Const.Defined(p, TypeName(n)))
          }
      val longParser: P[Long] = Numbers.signedIntString.mapFilter { str =>
        try Some(str.toLong)
        catch {
          case _: NumberFormatException => None
        }
      }
      val existential = P.char('e').?
      val skolem = (
        P.char('$') *> Parser.lowerIdent,
        P.char('$') *> (longParser ~ existential)
      )
        // TODO Kind/existential
        .mapN { case (n, (id, ex)) =>
          Var.Skolem(n, Kind.Type, ex.isDefined, id)
        }
        .map(TyVar(_))

      val meta = (P.char('?') *> (existential ~ longParser))
        .map { case (opt, l) =>
          // TODO Kind is wrong
          // this constRef is safe because it
          // won't parse before type inference anyway
          // the ideal solution is to better static type information
          // to have fully inferred types with no skolems or metas
          TyMeta(
            Meta(
              Kind.Type,
              l,
              opt.isDefined,
              level = 0,
              RefSpace.constRef(Option.empty)
            )
          )
        }

      tvar.orElse(name).orElse(skolem).orElse(meta)
    }

    def makeFn(in: NonEmptyList[Type], out: Type): Type =
      // this may be an invalid function, but typechecking verifies that.
      Type.Fun(in, out)

    def applyTypes(left: Type, args: NonEmptyList[Type]) =
      applyAll(left, args.toList)

    def universal(vs: NonEmptyList[(String, Option[Kind])], on: Type): Type =
      Type.forAll(
        vs.map {
          case (s, None)    => (Type.Var.Bound(s), Kind.Type)
          case (s, Some(k)) => (Type.Var.Bound(s), k)
        },
        on
      )

    def existential(vs: NonEmptyList[(String, Option[Kind])], on: Type): Type =
      Type.exists(
        vs.map {
          case (s, None)    => (Type.Var.Bound(s), Kind.Type)
          case (s, Some(k)) => (Type.Var.Bound(s), k)
        },
        on
      )

    def makeTuple(lst: List[Type]) = Type.Tuple(lst)

    private val coloncolon = Doc.text("::")

    def unapplyRoot(a: Type): Option[Doc] =
      a match {
        case TyConst(Const.Defined(p, n)) =>
          Some(
            Document[PackageName]
              .document(p) + coloncolon + Document[Identifier].document(n.ident)
          )
        case TyVar(Var.Bound(s))           => Some(Doc.text(s))
        case TyVar(Var.Skolem(n, _, e, i)) =>
          // TODO Kind
          val dol = "$"
          val ex = if (e) "e" else ""
          Some(Doc.text(s"$dol$n$dol$i$ex"))
        case TyMeta(Meta(_, i, ex, _, _)) =>
          // TODO Kind and if it is existential
          val exstr = if (ex) "e" else ""
          Some(Doc.text(s"?$exstr$i"))
        case _ => None
      }

    def unapplyFn(a: Type): Option[(NonEmptyList[Type], Type)] =
      a match {
        case Fun(as, b) => Some((as, b))
        case _          => None
      }

    def unapplyUniversal(
        a: Type
    ): Option[(List[(String, Option[Kind])], Type)] =
      a match {
        case ForAll(vs, in) =>
          Some(
            (
              vs.map { case (v, k) =>
                (v.name, Some(k))
              }.toList,
              in
            )
          )
        case _ => None
      }

    def unapplyExistential(
        a: Type
    ): Option[(List[(String, Option[Kind])], Type)] =
      a match {
        case Exists(vs, in) =>
          Some(
            (
              vs.map { case (v, k) =>
                (v.name, Some(k))
              }.toList,
              in
            )
          )
        case _ => None
      }

    def unapplyTypeApply(a: Type): Option[(Type, List[Type])] =
      a match {
        case ta @ TyApply(_, _) => Some(unapplyAll(ta))
        case _                  => None
      }

    def unapplyTuple(a: Type): Option[List[Type]] =
      a match {
        case Tuple(as) => Some(as)
        case _         => None
      }
  }

  /** Parse fully resolved types: package::type
    */
  def fullyResolvedParser: P[Type] = FullResolved.parser
  def fullyResolvedDocument: Document[Type] = FullResolved.document
  def typeParser: TypeParser[Type] = FullResolved

  def tupleCodeGen(n: Int): String = {
    Require(n > 0)

    val tpes = alignBinders((1 to n).toList, Set.empty)

    val tpesDecl = tpes.iterator
      .map { case (_, tpe) =>
        s"${tpe.name}: +*"
      }
      .mkString("[", ", ", "]")

    tpes.iterator
      .map { case (i, v) => s"item$i: ${v.name}" }
      .mkString(s"struct Tuple$n$tpesDecl(", ", ", ")")
  }

  def allTupleCode: String =
    (1 to MaxArity).iterator.map(i => s"Tuple$i()").mkString("", ",\n", ",\n") +
      (1 to MaxArity).iterator.map(tupleCodeGen).mkString("\n")

  def builtInKinds: Map[Type.Const.Defined, Kind] = BuiltIn.kinds

  // Tuple's initializer needs Type, so Type's must not need Tuple: with a
  // cycle, a thread that starts at Tuple reads a value that is still null, and
  // two threads that start at opposite ends deadlock. What needs both is here.
  private object BuiltIn {
    val kinds: Map[Type.Const.Defined, Kind] =
      (FnType.FnKinds ::: Tuple.Kinds ::: List(
        BoolType -> Kind.Type,
        DictType -> Kind(Kind.Type.in, Kind.Type.co),
        IntType -> Kind.Type,
        Int64Type -> Kind.Type,
        Float64Type -> Kind.Type,
        ListType -> Kind(Kind.Type.co),
        StrType -> Kind.Type,
        CharType -> Kind.Type,
        UnitType -> Kind.Type
      )).map { case (t, k) => (t.tpe.toDefined, k) }.toMap
  }

}
