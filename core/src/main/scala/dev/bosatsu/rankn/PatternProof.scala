package dev.bosatsu.rankn

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Identifier, Kind, PackageName, Pattern, PredefNames, Region}

/** The evidence that a checked pattern annotation is a sound use of the type it
  * annotates. An annotation can first instantiate the scrutinee's universals
  * and name its existential slots. The residual conversion is an ordinary
  * subtype proof. Empty slots mean the proof applies directly to the scrutinee.
  *
  * A tree never stores one. PatternProof.derive finds it from the two types
  * whenever it is needed (see ProofSearch), and the result is replayed like any
  * certificate.
  */
final class PatternProof private (
    val slots: List[Type],
    val proof: SubtypeProof
) {
  def validate(
      checker: SubtypeProof.Checker,
      source: Type,
      target: Type,
      scope: Map[Type.Var.Bound, Kind],
      expand: Type => Type
  ): Either[PatternProof.Failure, PatternProof.Opened] = {
    import PatternProof.Failure
    if (slots.isEmpty)
      checker
        .validate(proof, source, target, scope)
        .leftMap(Failure.Residual(_))
        .as(PatternProof.Opened.empty)
    else {
      val (fs, es, body) = Type.usedQuantifiers(expand(source))
      val (ws, opened) = slots.splitAt(fs.size)
      val names = opened.collect { case Type.TyVar(b: Type.Var.Bound) => b }
      val forbidden = Type.freeBoundTyVars(source :: ws).toSet
      def badWitness: Option[Failure] =
        ws.zip(fs).collectFirst {
          case (w, (_, k))
              if !(Type.freeTyVars(w :: Nil).forall {
                case b: Type.Var.Bound => scope.contains(b); case _ => false
              } &&
                Type.metaTvs(w :: Nil).isEmpty && checker
                  .witnessKind(w, scope)
                  .exists(Kind.leftSubsumesRight(k, _))) =>
            Failure.Witness(w, k)
        }
      if (
        es.isEmpty || ws.size != fs.size || opened.size != es.size || names.distinct.size != es.size ||
        names.exists(forbidden) || !names.zip(es).forall { case (n, (_, k)) =>
          scope.get(n).forall(_ == k)
        }
      )
        Left(Failure.Binders(source, slots))
      else
        badWitness match {
          case Some(failure) => Left(failure)
          case None          =>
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
              .leftMap(Failure.Residual(_))
              .as(
                PatternProof.Opened(
                  introduced.map { case ((b, k), n) => b -> (n, k) }.toMap,
                  fs.iterator.map(_._1).zip(ws.iterator).toMap
                )
              )
        }
    }
  }
}

object PatternProof {
  type Scope = Map[Type.Var.Bound, Kind]

  /** Why a pattern proof does not justify matching a scrutinee of one type with
    * an annotation of another.
    */
  enum Failure derives CanEqual {

    /** The slots do not name the existentials of `source`. It has none, or the
      * number of slots is wrong, or a slot that should be a new name is not a
      * type variable, repeats one, is free in the scrutinee or in a witness, or
      * is in scope at another kind.
      */
    case Binders(source: Type, slots: List[Type])

    /** A type given for a universal of the scrutinee names a variable not in
      * scope, holds an unsolved meta, or has a kind the binder, of kind
      * `expected`, does not accept.
      */
    case Witness(witness: Type, expected: Kind)

    /** The slots are good, and the subtype proof from the opened scrutinee to
      * the annotation fails.
      */
    case Residual(failure: SubtypeProof.Failure)

    def message: String = this match {
      case Binders(source, slots) =>
        s"invalid existential pattern binders: ${slots.map(_.show).mkString("[", ", ", "]")} for ${source.show}"
      case Witness(witness, expected) =>
        s"invalid universal pattern witness: ${witness.show} for a binder of kind ${Kind.toDoc(expected).render(80)}"
      case Residual(failure) => failure.message
    }
  }

  /** Find the proof a checked pattern annotation needs: either the scrutinee is
    * a subtype of the annotation as it stands, or the annotation first names
    * the scrutinee's existential slots and instantiates its universals. The
    * slots are the only solution of a one-sided match, so the same types always
    * give the same proof.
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
    prove(from, to, scope).map(new PatternProof(Nil, _)).recoverWithReset {
      error =>
        val (fs, es, body) = Type.usedQuantifiers(expand(from))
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
          Infer.rigidSubstitution(scope ++ local).flatMap {
            case (freeze, thaw) =>
              val left = Type.substituteVar(body, freeze -- vars.map(_._1))
              val right = Type.substituteVar(expand(to), freeze)
              val choice = for {
                inst <- Type.instantiate(
                  vars.toMap,
                  left,
                  Map.empty,
                  right,
                  Map.empty
                )
                slots <- vars.traverse { case (b, _) =>
                  inst.subs.get(b).map(s => Type.substituteVar(s._2, thaw))
                }
                names = slots.drop(fs.size).collect {
                  case Type.TyVar(b: Type.Var.Bound) => b
                }
                if names.distinct.size == es.size
                if !Type
                  .freeBoundTyVars(from :: slots.take(fs.size))
                  .exists(names.toSet)
                if es.zip(names).forall { case ((_, k), n) =>
                  scope.get(n).forall(_ == k)
                }
              } yield (
                slots,
                scope ++ es.zip(names).map { case ((_, k), n) => n -> k }
              )
              choice match {
                case None              => Infer.fail(error)
                case Some((ws, inner)) =>
                  val payload = Type.substituteVar(
                    body,
                    vars.iterator
                      .zip(ws)
                      .map { case ((b, _), t) => (b: Type.Var) -> t }
                      .toMap
                  )
                  prove(payload, to, inner).map(new PatternProof(ws, _))
              }
          }
        }
    }
  }

  /** The proof [[derive]] finds, built without inference where the two types
    * settle it by matching alone: the annotation is an instance of the
    * scrutinee, or it names the scrutinee's existential slots (and picks
    * instances of its universals) and is then that payload, up to type aliases.
    * `FlatMap(prev: Eval[h], fn: h -> Eval[c])` is the second kind: against the
    * field type `exists b. Eval[b]`, `Eval[h]` names b as h.
    *
    * An annotation that names no slot can also widen the scrutinee under its
    * type arguments: `Two[forall a. a -> a, Int]` matched at
    * `Two[Int -> Int, Int]`. Comparing the two types part by part finds that
    * proof (SubtypeProof.structural).
    *
    * None says only that matching does not settle it. The result is a candidate
    * like any other and is checked by `validate`. `kindIn` gives the kinds of
    * types under a scope, as SubtypeProof.Checker.kindIn does.
    */
  def matched(
      from: Type,
      to: Type,
      scope: Scope,
      expand: Type => Type,
      kindIn: Scope => Type => Option[Kind]
  ): Option[PatternProof] =
    matchedSlots(from, to, scope, expand).orElse {
      SubtypeProof
        .structural(expand(from), expand(to), scope, kindIn)
        .map(new PatternProof(Nil, _))
    }

  private def matchedSlots(
      from: Type,
      to: Type,
      scope: Scope,
      expand: Type => Type
  ): Option[PatternProof] =
    SubtypeProof.exactInScope(from, to).map(new PatternProof(Nil, _)).orElse {
      val (fs, es, body) = Type.usedQuantifiers(expand(from))
      val vars = fs ::: es
      if (es.isEmpty) None
      else
        for {
          // every name but a quantified slot is a fixed type to the matcher.
          // Both are normalized, which keeps their free variables, so a
          // binder one side has and the other dropped as unused, as
          // `forall t1. b` for `b`, does not keep them apart.
          slots <- SubtypeProof.solveInScope(
            vars,
            body.normalize,
            expand(to).normalize
          )
          names = slots.drop(fs.size).collect {
            case Type.TyVar(b: Type.Var.Bound) => b
          }
          if names.distinct.size == es.size
          if !Type
            .freeBoundTyVars(from :: slots.take(fs.size))
            .exists(names.toSet)
          if es.zip(names).forall { case ((_, k), n) =>
            scope.get(n).forall(_ == k)
          }
          // The matcher is exact: with these slots the body is `expand(to)`,
          // up to the names of nested binders. So all that is left to prove
          // is that `expand(to)` is `to`, and Same holds across aliases.
        } yield new PatternProof(slots, SubtypeProof.Derivation.Same)
    }

  /** True when matching `pattern` changes a type the branch can see: an
    * annotation that is not just the type it annotates, or a name that gets the
    * scheme of a nullary constructor of a type with parameters. A rewrite that
    * drops such a pattern has to give its bindings those types itself.
    *
    * This reads the same field types as proof search, and answers true when it
    * cannot tell.
    */
  def coerces(
      scrutinee: Type,
      pattern: Pattern[(PackageName, Identifier.Constructor), Type],
      cons: ((PackageName, Identifier.Constructor)) => Option[Infer.Cons],
      kindOf: Type => Option[Kind],
      aliasHead: Type => Type
  ): Boolean = {
    type Pat = Pattern[(PackageName, Identifier.Constructor), Type]
    lazy val expand = Type.rewriteDeep(aliasHead)
    def same(a: Type, b: Type): Boolean =
      a.sameAs(b) || SubtypeProof.prenexEquivalent(a, b, kindOf, aliasHead)
    // nothing below a pattern like this can change a type
    def inert(p: Pat): Boolean = p match {
      case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
          Pattern.StrPat(_) =>
        true
      case _ => false
    }
    @annotation.tailrec
    def loop(todo: List[(Type, Pat)]): Boolean = todo match {
      case Nil                   => false
      case (expected, p) :: rest =>
        p match {
          case Pattern.Annotation(in, to) =>
            !same(expected, to) || loop((to, in) :: rest)
          // `[]` has the scheme forall a. List[a], and `True` is just Bool
          case Pattern.Named(_, in) =>
            singleton(in).exists(cons(_).forall(_._1.nonEmpty)) || loop(
              (expected, in) :: rest
            )
          case Pattern.Union(h, t) =>
            loop((h :: t.toList).map((expected, _)) ::: rest)
          case Pattern.PositionalStruct(name, args) =>
            if (args.forall(inert)) loop(rest)
            else
              cons(name).flatMap(
                fields(expand(expected), _, Set.empty, kindOf, aliasHead)
              ) match {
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

  /** A value of type `forall xs. exists ys. T` is used at one instance of `xs`
    * wherever a pattern names its hidden types `ys`: the fields of one match
    * that open them together must not instantiate a universal at two different
    * types. A universal a field does not mention constrains nothing.
    *
    * `choices` lists, for each annotation that opens hidden types, the value
    * that owns them and the type it gives each universal. The result is the
    * first universal that one owner gets at two types that `same` tells apart,
    * with the two types in the order they were given.
    */
  def conflict[Owner](
      choices: List[(Owner, List[(Type.Var.Bound, Type)])],
      same: (Type, Type) => Boolean
  ): Option[(Owner, Type.Var.Bound, Type, Type)] = {
    @annotation.tailrec
    def loop(
        todo: List[(Owner, Type.Var.Bound, Type)],
        chosen: Map[(Owner, Type.Var.Bound), Type]
    ): Option[(Owner, Type.Var.Bound, Type, Type)] =
      todo match {
        case Nil                            => None
        case (owner, name, witness) :: rest =>
          chosen.get((owner, name)) match {
            case Some(previous) if !same(previous, witness) =>
              Some((owner, name, previous, witness))
            case Some(_) => loop(rest, chosen)
            case None    => loop(rest, chosen.updated((owner, name), witness))
          }
      }
    loop(
      choices.flatMap { case (owner, ws) =>
        ws.map { case (n, w) => (owner, n, w) }
      },
      Map.empty
    )
  }

  /** What a valid proof with slots gives its branch. `slots` maps each
    * existential of the scrutinee to the name and kind the annotation gives it,
    * and `instantiations` maps each universal of the scrutinee to the type the
    * annotation picks for it.
    */
  final case class Opened(
      slots: Map[Type.Var.Bound, (Type.Var.Bound, Kind)],
      instantiations: Map[Type.Var.Bound, Type]
  )
  object Opened {
    val empty: Opened = Opened(Map.empty, Map.empty)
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

  /** The type a name has in a branch when two alternatives of a union pattern
    * bind it at `left` and at `right`.
    *
    * The two are the same type, except that an alternative that names a nullary
    * constructor binds the name at the constructor's scheme (see
    * [[singleton]]): in `([] as e) | ([_] as e)` against a `List[Int]`, the
    * first gives `e` the type `forall a. List[a]` and the second `List[Int]`.
    * The branch can use `e` only as both allow, which is the instance. None
    * when neither type is an instance of the other.
    */
  def unionBinding(left: Type, right: Type): Option[Type] =
    if (left.sameAs(right)) Some(left)
    else if (SubtypeProof.exactInScope(left, right).nonEmpty) Some(right)
    else if (SubtypeProof.exactInScope(right, left).nonEmpty) Some(left)
    else None

  def listItem(tpe: Type): Option[Type] = Type.liftUniversals(tpe) match {
    case (vars, Type.ListT(item)) => Some(Type.forAll(vars, item))
    case _                        => None
  }

  /** One field of a constructor, as a pattern for it sees it.
    *
    * `tpe` is the field's type under the quantifiers of the value being
    * matched, so it stands alone: matching `exists a. (a, a -> Int)` gives the
    * fields `exists a. a` and `exists a. a -> Int`.
    *
    * `inherited` holds the type variables free in the field's type before those
    * quantifiers went back on. A hidden type among them is the same type in
    * every field that inherits it.
    */
  final case class Field(tpe: Type, inherited: Set[Type.Var.Bound])

  /** The fields of a constructor matched against a type (see [[fields]]), with
    * the two kinds of hidden type its field patterns can name.
    *
    * `outer` are the existentials of the matched type itself: for
    * `exists a. (a, a -> Int)` that is `a`. They belong to the value being
    * matched, which an enclosing pattern may have reached.
    *
    * `constructor` are the constructor's own existential type parameters, each
    * as the declared name and the fresh name the field types use for it. They
    * belong to this constructor application.
    */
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
    // we may use one existential package (see ExistentialLets) at an inner
    // forall's chosen instance.
    def expose(t: Type, bound: Set[Type.Var.Bound]): Eval[Type] = Eval.defer {
      aliasHead(t) match {
        case fa: Type.ForAll =>
          val q = fa.unshadow(bound)
          expose(q.in, bound ++ q.vars.iterator.map(_._1))
            .map(Type.forAll(q.vars, _))
        case ex: Type.Exists =>
          val q = ex.unshadow(bound)
          expose(q.in, bound ++ q.vars.iterator.map(_._1))
            .map(Type.exists(q.vars, _))
        case head => Eval.now(head)
      }
    }
    val (params, locals, fields, owner) = cons
    val pushed =
      Type.pushDownForAllCovariant(expose(expected, Set.empty).value, kindOf)
    // every block of the prefix, in order: in `exists a. forall b. exists c.
    // T` the witness for a is one for every b, and c can depend on b
    val (blocks, rho) = Type.prefix(pushed)
    val binders = blocks.flatMap(_._2.toList)
    val es = blocks.flatMap {
      case (Type.Quantifier.Existential, vs) => vs.toList
      case (Type.Quantifier.Universal, _)    => Nil
    }
    val (head, args) = Type.unapplyAll(rho)
    if (!head.sameAs(Type.TyConst(owner)) || args.size != params.size) None
    else {
      val bs = locals.map { case (n, k) => n -> k.kind }
      val (ren, fresh) = NonEmptyList.fromList(bs) match {
        case None      => (Map.empty[Type.Var, Type.TyVar], Nil)
        case Some(nel) =>
          val (r, ns) = Type.unshadow(
            nel,
            avoid ++ binders.iterator.map(_._1) ++ Type.freeBoundTyVars(
              args
            )
          )
          (r, ns.toList)
      }
      val subst = params.iterator
        .zip(args)
        .map { case ((b, _), t) => (b: Type.Var) -> t }
        .toMap ++ ren
      val freshBlock =
        NonEmptyList.fromList(fresh).map(Type.Quantifier.Existential -> _)
      val fieldBlocks = blocks ::: freshBlock.toList
      val items = fields.map { t =>
        val raw = Type.substituteVar(t, subst)
        val inherited = Type.freeBoundTyVars(raw :: Nil).toSet
        // quantifying by the binders the field uses keeps it one layer
        // deep where it can be: field `a` of `exists a. forall b. exists c.
        // (a, Iso[b, c])` is `exists a. a`
        Field(Type.quantifyPrefixUsed(fieldBlocks, raw), inherited)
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
