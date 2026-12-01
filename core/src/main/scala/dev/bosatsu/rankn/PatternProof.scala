package dev.bosatsu.rankn

import cats.{Applicative, Eval}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Identifier, Kind, PackageName, Pattern, PredefNames}

/** An annotation can first instantiate the scrutinee's universals and name its
  * existential slots. The residual conversion is an ordinary subtype proof.
  * Empty slots mean the proof applies directly to the scrutinee.
  */
final case class PatternProof(slots: List[Type], proof: SubtypeProof) {
  override lazy val hashCode: Int = (slots, SubtypeProof.structuralHash.hash(proof)).hashCode
  override def equals(that: Any): Boolean = that match {
    case other: PatternProof => slots == other.slots && SubtypeProof.structuralHash.eqv(proof, other.proof)
    case _                   => false
  }

  def traverse[F[_]: Applicative](
      f: (Type, Set[Type.Var.Bound]) => F[Type]
  ): F[PatternProof] =
    (slots.traverse(f(_, Set.empty)), SubtypeProof.traverseWitnesses(proof)(f))
      .mapN(PatternProof(_, _))

  def substitute(env: Map[Type.Var, Type]): PatternProof =
    PatternProof(
      slots.map(Type.substituteVar(_, env)),
      SubtypeProof.substituteWitnesses(proof, env)
    )

  def validate(
      checker: SubtypeProof.Checker,
      source: Type,
      target: Type,
      scope: Map[Type.Var.Bound, Kind],
      expand: Type => Type
  ): Either[String, PatternProof.Opened] =
    if (slots.isEmpty)
      checker
        .validate(proof, source, target, scope)
        .leftMap(_.detail)
        .as(PatternProof.Opened.empty)
    else {
      val (fs, es, body) = PatternProof.binders(expand(source))
      val (ws, opened) = slots.splitAt(fs.size)
      val names = opened.collect { case Type.TyVar(b: Type.Var.Bound) => b }
      val forbidden = Type.freeBoundTyVars(source :: ws).toSet
      if (
        es.isEmpty || ws.size != fs.size || opened.size != es.size || names.distinct.size != es.size ||
        names.exists(forbidden) || !names.zip(es).forall { case (n, (_, k)) =>
          scope.get(n).forall(_ == k)
        }
      )
        Left("invalid existential pattern binders")
      else if (
        !ws.zip(fs).forall { case (w, (_, k)) =>
          Type.freeTyVars(w :: Nil).forall {
            case b: Type.Var.Bound => scope.contains(b); case _ => false
          } &&
          Type.metaTvs(w :: Nil).isEmpty && checker
            .kindIn(scope)(w)
            .exists(Kind.leftSubsumesRight(k, _))
        }
      ) Left("invalid universal pattern witness")
      else {
        val vars = fs ::: es
        val payload = Type.substituteVar(
          body,
          vars.iterator
            .zip(slots)
            .map { case ((b, _), w) => (b: Type.Var) -> w }
            .toMap
        )
        val introduced = es.zip(names)
        val inner = scope ++ introduced.map { case ((_, k), n) => n -> k }
        checker
          .validate(proof, payload, target, inner)
          .leftMap(_.detail)
          .as(PatternProof.Opened(
            introduced.map { case ((b, k), n) => b -> (n, k) }.toMap,
            fs.iterator.map(_._1).zip(ws.iterator).toMap
          ))
      }
    }
}

object PatternProof {
  /** All projections of a polymorphic package instantiate its universals
    * consistently whenever their existential slots are opened together.
    * Universals absent from a field impose no constraint.
    */
  final class Instances {
    private val chosen = scala.collection.mutable.Map.empty[Type.Var.Bound, Type]
    def conflict(witnesses: Iterator[(Type.Var.Bound, Type)], same: (Type, Type) => Boolean)
        : Option[(Type.Var.Bound, Type, Type)] =
      witnesses.map { case (name, witness) =>
        (name, chosen.getOrElseUpdate(name, witness), witness)
      }.find { case (_, previous, witness) => !same(previous, witness) }
  }

  final case class Opened(
      slots: Map[Type.Var.Bound, (Type.Var.Bound, Kind)],
      instantiations: Map[Type.Var.Bound, Type]
  )
  object Opened {
    val empty: Opened = Opened(Map.empty, Map.empty)
  }

  type Binders = List[(Type.Var.Bound, Kind)]

  /** Vacuous constructor parameters need no witness in this field. */
  def binders(t: Type): (Binders, Binders, Type) = {
    val (fs, es, body) = Type.splitQuantifiers(t)
    val free = Type.freeBoundTyVars(body :: Nil).toSet
    def used(bs: Binders, shadowed: Set[Type.Var.Bound]) =
      bs.foldRight((shadowed, List.empty[(Type.Var.Bound, Kind)])) {
        case (b @ (n, _), (seen, kept)) =>
          (seen + n, if (free(n) && !seen(n)) b :: kept else kept)
      }
    val (hidden, exists) = used(es, Set.empty)
    (used(fs, hidden)._2, exists, body)
  }

  /** After matching a nullary constructor, a name for the whole value can use
    * its constructor scheme, including at two different instantiations.
    */
  @annotation.tailrec
  def singleton(
      p: Pattern[(PackageName, Identifier.Constructor), Type]
  ): Option[(PackageName, Identifier.Constructor)] =
    p match {
      case Pattern.Named(_, in)      => singleton(in)
      case Pattern.Annotation(in, _) => singleton(in)
      case Pattern.ListPat(Nil)      =>
        Some((PackageName.PredefName, PredefNames.EmptyList))
      case Pattern.PositionalStruct(name, Nil) => Some(name)
      case _                                   => None
    }

  def listItem(tpe: Type): Option[Type] = Type.liftUniversals(tpe) match {
    case (vars, Type.ListT(item)) => Some(Type.forAll(vars, item))
    case _                        => None
  }

  final case class Field(tpe: Type, inherited: Set[Type.Var.Bound])
  final case class Fields(
      items: List[Field],
      outer: List[Type.Var.Bound],
      constructor: List[(Type.Var.Bound, Type.Var.Bound)]
  )

  /** The field types and the original and fresh names of constructor-local
    * existential slots. Generation and replay must agree on this boundary.
    */
  def fields(
      expected: Type,
      cons: Infer.Cons,
      avoid: Set[Type.Var.Bound],
      kindOf: Type => Option[Kind],
      aliasHead: Type => Type
  ): Option[Fields] = {
    // A constructor projection eliminates outer quantifiers. Expose an alias
    // beneath them without rewriting any constructor argument. For projection
    // we may use a uniform package at an inner forall's chosen instance.
    def expose(t: Type, bound: Set[Type.Var.Bound]): Eval[Type] = Eval.defer {
      aliasHead(t) match {
        case fa: Type.ForAll =>
          val q = fa.unshadow(bound)
          expose(q.in, bound ++ q.vars.iterator.map(_._1)).map(Type.forAll(q.vars, _))
        case ex: Type.Exists =>
          val q = ex.unshadow(bound)
          expose(q.in, bound ++ q.vars.iterator.map(_._1)).map(Type.exists(q.vars, _))
        case head => Eval.now(head)
      }
    }
    val (params, locals, fields, owner) = cons
    val pushed = Type.pushDownForAllCovariant(expose(expected, Set.empty).value, kindOf)
    val (fs, es, rho) = Type.splitQuantifiers(pushed)
    val (head, args) = Type.unapplyAll(rho)
    if (!head.sameAs(Type.TyConst(owner)) || args.size != params.size) None
    else {
      val bs = locals.map { case (n, k) => n -> k.kind }
      val (ren, fresh) = NonEmptyList.fromList(bs) match {
        case None      => (Map.empty[Type.Var, Type.TyVar], Nil)
        case Some(nel) =>
          val (r, ns) = Type.unshadow(
            nel,
            avoid ++ (fs ::: es).iterator.map(_._1) ++ Type.freeBoundTyVars(
              args
            )
          )
          (r, ns.toList)
      }
      val subst = params.iterator
        .zip(args)
        .map { case ((b, _), t) => (b: Type.Var) -> t }
        .toMap ++ ren
      val items = fields.map { t =>
        val raw = Type.substituteVar(t, subst)
        val inherited = Type.freeBoundTyVars(raw :: Nil).toSet
        Field(Type.quantify(fs, es ::: fresh, raw), inherited)
      }
      Some(
        Fields(
          items,
          es.map(_._1),
          bs.zip(fresh).map { case ((orig, _), (n, _)) => orig -> n }
        )
      )
    }
  }
}
