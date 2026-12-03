package dev.bosatsu.rankn

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Identifier, Kind, PackageName, Pattern, PredefNames, Region}

/** The evidence that a checked pattern annotation is a sound use of the type
  * it annotates. An annotation can first instantiate the scrutinee's
  * universals and name its existential slots. The residual conversion is an
  * ordinary subtype proof. Empty slots mean the proof applies directly to the
  * scrutinee.
  *
  * A tree never stores one. PatternProof.derive finds it from the two types
  * whenever it is needed (see ProofSearch), and the result is replayed like
  * any certificate.
  */
final class PatternProof private (val slots: List[Type], val proof: SubtypeProof) {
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
  type Scope = Map[Type.Var.Bound, Kind]

  /** Find the proof a checked pattern annotation needs: either the scrutinee
    * is a subtype of the annotation as it stands, or the annotation first
    * names the scrutinee's existential slots and instantiates its universals.
    * The slots are the only solution of a one-sided match, so the same types
    * always give the same proof.
    */
  private[rankn] def derive(
      from: Type,
      to: Type,
      scope: Scope,
      expand: Type => Type,
      at: Region
  ): Infer[PatternProof] = {
    def prove(a: Type, b: Type, kinds: Scope) =
      Infer.subtypeProof(a, b, kinds, at, at)
    prove(from, to, scope).map(new PatternProof(Nil, _)).recoverWithReset { error =>
      val (fs, es, body) = binders(expand(from))
      val vars = fs ::: es
      if (es.isEmpty) Infer.fail(error)
      else {
        val local = Type
          .freeBoundTyVars(to :: Nil)
          .iterator
          .filterNot(scope.contains)
          .map(_ -> Kind.Type)
          .toMap
        // The matcher sees rigid atoms for all names other than the
        // quantified slots. For a newly opened name its actual kind comes
        // from the matched existential binder before we prove the residual.
        Infer.rigidSubstitution(scope ++ local).flatMap { case (freeze, thaw) =>
          val left = Type.substituteVar(body, freeze -- vars.map(_._1))
          val right = Type.substituteVar(expand(to), freeze)
          val choice = for {
            inst <- Type.instantiate(vars.toMap, left, Map.empty, right, Map.empty)
            slots <- vars.traverse { case (b, _) =>
              inst.subs.get(b).map(s => Type.substituteVar(s._2, thaw))
            }
            names = slots.drop(fs.size).collect {
              case Type.TyVar(b: Type.Var.Bound) => b
            }
            if names.distinct.size == es.size
            if !Type.freeBoundTyVars(from :: slots.take(fs.size)).exists(names.toSet)
            if es.zip(names).forall { case ((_, k), n) => scope.get(n).forall(_ == k) }
          } yield (slots, scope ++ es.zip(names).map { case ((_, k), n) => n -> k })
          choice match {
            case None              => Infer.fail(error)
            case Some((ws, inner)) =>
              val payload = Type.substituteVar(
                body,
                vars.iterator.zip(ws).map { case ((b, _), t) => (b: Type.Var) -> t }.toMap
              )
              prove(payload, to, inner).map(new PatternProof(ws, _))
          }
        }
      }
    }
  }

  /** The proof [[derive]] finds, built without inference where the two
    * types settle it by matching alone: the annotation is an instance of the
    * scrutinee, or it names the scrutinee's existential slots (and picks
    * instances of its universals) and is then that payload or an instance
    * of it. `FlatMap(prev: Eval[h], fn: h -> Eval[c])` is the second kind:
    * against the field type `exists b. Eval[b]`, `Eval[h]` names b as h.
    *
    * None says only that matching does not settle it. The result is a
    * candidate like any other and is checked by `validate`.
    */
  def matched(from: Type, to: Type, scope: Scope, expand: Type => Type): Option[PatternProof] =
    SubtypeProof.exactInScope(from, to).map(new PatternProof(Nil, _)).orElse {
      val (fs, es, body) = binders(expand(from))
      val vars = fs ::: es
      if (es.isEmpty) None
      else {
        val target = expand(to)
        val bound = vars.iterator.map(_._1).toSet
        // every name but a quantified slot is a fixed type to the matcher
        val (freeze, thaw) = SubtypeProof.rigid(body :: target :: Nil)
        val left = Type.substituteVar(body, freeze.filterNot { case (v, _) =>
          v match {
            case b: Type.Var.Bound => bound(b)
            case _                 => false
          }
        })
        for {
          inst <- Type.instantiate(vars.toMap, left, Map.empty, Type.substituteVar(target, freeze), Map.empty)
          slots <- vars.traverse { case (b, _) => inst.subs.get(b).map(s => Type.substituteVar(s._2, thaw)) }
          names = slots.drop(fs.size).collect { case Type.TyVar(b: Type.Var.Bound) => b }
          if names.distinct.size == es.size
          if !Type.freeBoundTyVars(from :: slots.take(fs.size)).exists(names.toSet)
          if es.zip(names).forall { case ((_, k), n) => scope.get(n).forall(_ == k) }
          payload = Type.substituteVar(
            body,
            vars.iterator.zip(slots).map { case ((b, _), t) => (b: Type.Var) -> t }.toMap
          )
          residual <-
            if (payload.sameAs(to)) Some(SubtypeProof.Derivation.Same: SubtypeProof)
            else SubtypeProof.exactInScope(payload, to)
        } yield new PatternProof(slots, residual)
      }
    }

  /** True when matching `pattern` changes a type the branch can see: an
    * annotation that is not just the type it annotates, or a name that gets
    * the scheme of a nullary constructor of a type with parameters. A rewrite
    * that drops such a pattern has to give its bindings those types itself.
    *
    * This reads the same field types as proof search, and answers true
    * when it cannot tell.
    */
  def coerces(
      scrutinee: Type,
      pattern: Pattern[(PackageName, Identifier.Constructor), Type],
      cons: ((PackageName, Identifier.Constructor)) => Option[Infer.Cons],
      kindOf: Type => Option[Kind],
      aliasHead: Type => Type
  ): Boolean = {
    type Pat = Pattern[(PackageName, Identifier.Constructor), Type]
    lazy val expand = Type.rewriteDeep(aliasHead, preserveQuantifierOrder = true)
    def same(a: Type, b: Type): Boolean =
      a.sameAs(b) || SubtypeProof.prenexEquivalent(a, b, kindOf, aliasHead)
    // nothing below a pattern like this can change a type
    def inert(p: Pat): Boolean = p match {
      case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) | Pattern.StrPat(_) => true
      case _ => false
    }
    @annotation.tailrec
    def loop(todo: List[(Type, Pat)]): Boolean = todo match {
      case Nil                   => false
      case (expected, p) :: rest =>
        p match {
          case Pattern.Annotation(in, to) => !same(expected, to) || loop((to, in) :: rest)
          // `[]` has the scheme forall a. List[a], and `True` is just Bool
          case Pattern.Named(_, in)       =>
            singleton(in).exists(cons(_).forall(_._1.nonEmpty)) || loop((expected, in) :: rest)
          case Pattern.Union(h, t)        => loop((h :: t.toList).map((expected, _)) ::: rest)
          case Pattern.PositionalStruct(name, args) =>
            if (args.forall(inert)) loop(rest)
            else
              cons(name).flatMap(fields(expand(expected), _, Set.empty, kindOf, aliasHead)) match {
                case Some(fs) if fs.items.size == args.size =>
                  loop(fs.items.map(_.tpe).zip(args) ::: rest)
                case _ => true
              }
          case Pattern.ListPat(parts) =>
            val items = parts.collect { case Pattern.ListPart.Item(in) => in }
            if (items.forall(inert)) loop(rest)
            else
              listItem(expand(expected)) match {
                case Some(item) => loop(items.map((item, _)) ::: rest)
                case None       => true
              }
          case _ => loop(rest)
        }
    }
    loop((scrutinee, pattern) :: Nil)
  }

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
