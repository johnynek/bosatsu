package dev.bosatsu

import cats.{Eval, Id}
import cats.data.{NonEmptyList, OptionT}
import cats.syntax.all._
import dev.bosatsu.rankn.Type

/** A value of type `exists a. P[a]` is called an existential package. It
  * contains a value of `P[a]` for some hidden choice of `a`. Opening the
  * package means giving that choice a fresh rigid name `s` and using the value
  * at type `P[s]` within a scope. Two uses of one let-bound value share its
  * `s`. Two values of the same existential type can hide different types.
  *
  * Place the scopes needed by Infer in the typed tree. A nonrecursive Let binds
  * the value once and a Generic in its body binds the hidden names.
  */
private[bosatsu] object ExistentialLets {
  import TypedExpr._
  import Type.Var.Bound

  final case class PackageBinding(tpe: Type, slots: List[(Bound, Kind)])
  final case class Locals(
      types: Map[Identifier.Bindable, Type],
      packages: Map[Identifier.Bindable, PackageBinding]
  ) {
    def get(name: Identifier.Bindable): Option[Type] = types.get(name)
    def valuesIterator: Iterator[Type] = types.valuesIterator
    def updated(name: Identifier.Bindable, tpe: Type): Locals =
      Locals(types.updated(name, tpe), packages - name)
    def ++(bindings: Iterable[(Identifier.Bindable, Type)]): Locals =
      Locals(types ++ bindings, packages -- bindings.iterator.map(_._1))
    def open(
        name: Identifier.Bindable,
        tpe: Type,
        packed: Type,
        slots: List[(Bound, Kind)]
    ): Locals =
      Locals(
        types.updated(name, tpe),
        packages.updated(name, PackageBinding(packed, slots))
      )
  }

  /** The existential a let of a value of type `t` opens, if it opens one. It is
    * the normal form of `t` with the alias at its head expanded, so its binders
    * are in a canonical order: the let's Generic names the hidden types in that
    * order. A rewrite can respell the value's type, say from a Generic, whose
    * type is normalized, to an Annotation of the type as written, and the two
    * can list the same binders in different orders. Pairing names with the
    * binders as written would then give a hidden type the name of another.
    */
  def opening(t: Type, expand: Type => Type): Option[Type.Exists] =
    expand(t) match {
      case ex: Type.Exists =>
        ex.normalize match {
          case norm: Type.Exists => Some(norm)
          // every binder is unused, so there is nothing to open
          case _ => None
        }
      case _ => None
    }

  /** Give the leading existential slots of `source`, an existential from
    * [[opening]], their names in the continuation.
    */
  def payload(
      source: Type.Exists,
      names: NonEmptyList[(Bound, Kind)]
  ): Option[Type] = {
    val (opened, rest) = source.vars.toList.splitAt(names.length)
    Option.when(opened.map(_._2) == names.toList.map(_._2)) {
      val subst = opened.iterator
        .zip(names.iterator)
        .map { case ((old, _), (fresh, _)) =>
          (old: Type.Var) -> Type.TyVar(fresh)
        }
        .toMap
      Type.substituteVar(Type.exists(rest, source.in), subst)
    }
  }

  // A value coercion can build its own let before its consumer is known.
  // The reference has the payload type that was checked by Infer.
  private object Payload {
    def unapply[A](expr: TypedExpr[A]): Option[(TypedExpr[A], Type)] =
      expr match {
        case Let(x, rhs, Local(y, tpe, _), RecursionKind.NonRecursive, _)
            if x == y && !rhs.getType.sameAs(tpe) =>
          Some((rhs, tpe))
        case _ => None
      }
  }

  def scope[A](
      expr: TypedExpr[A],
      expand: Type => Type
  ): Either[(TypedExpr[A], Type), TypedExpr[A]] = {
    def unscoped(e: TypedExpr[A]): Boolean =
      Payload.unapply(e).exists { case (rhs, _) =>
        expand(rhs.getType) match {
          case Type.Exists(_, _) => true
          case _                 => false
        }
      }

    if (!TypedExpr.existsIn(expr)(unscoped)) Right(expr)
    else {
      val terms = Identifier.Bindable.freshSyntheticIterator(
        TypedExpr.allVarsSet(expr :: Nil)
      )
      val avoid = expr.allBound
      val types =
        Iterator.from(0).map(i => Bound(s"$$opened$i")).filterNot(avoid)
      val result = expr.traverseUp[Id] {
        case g @ Generic(q, in)
            if q.existList.nonEmpty && TypedExpr.existsIn(in)(unscoped) =>
          scopeGeneric(g, expand, terms, types).getOrElse(g)
        case other => other
      }
      TypedExpr.findIn(result)(unscoped).flatMap(Payload.unapply).toLeft(result)
    }
  }

  private def scopeGeneric[A](
      generic: Generic[A],
      expand: Type => Type,
      terms: Iterator[Identifier.Bindable],
      types: Iterator[Bound]
  ): Option[TypedExpr[A]] = {
    type Expr = TypedExpr[A]
    type F[B] = OptionT[Eval, B]
    def pure[B](b: B): F[B] = OptionT.pure[Eval](b)
    def accept[B](b: Option[B]): F[B] = OptionT.fromOption[Eval](b)

    // Move each binder from the generalization site to the let that owns it.
    // Freshen once before moving, so a let can safely nest under other Generics.
    val names = generic.quant.existList.map { case (old, k) =>
      (old, types.next(), k)
    }
    val renaming = names.iterator.map { case (a, b, _) =>
      (a: Type.Var) -> Type.TyVar(b)
    }.toMap
    val available = names.iterator.map { case (_, b, k) => b -> k }.toMap
    var claimed = Set.empty[Bound]

    def mentions(expr: Expr, vars: Set[Bound]): Boolean =
      vars.nonEmpty && expr.freeTyVars
        .collect { case b: Bound => b }
        .exists(vars)

    // Opening only renames variables. Their first occurrences in the two
    // bodies give the correspondence; verify the substitution before use.
    // The names follow the binders of `opening`, as every reader of the let
    // pairs them: that type has no unused binder, and lists the binders in
    // the order of their first occurrence.
    def witnesses(rhs: Expr, opened: Type): Option[Quantification.Exists] =
      opening(rhs.getType, expand).flatMap { case Type.Exists(bs, body) =>
        val bound = bs.iterator.map(_._1).toSet
        val original = Type.freeBoundTyVars(body :: Nil).filter(bound)
        val outside = Type.freeBoundTyVars(rhs.getType :: Nil).toSet
        val hidden = Type.freeBoundTyVars(opened :: Nil).filterNot(outside)
        val rename = original.zip(hidden).toMap
        val subst = rename.iterator.map { case (a, b) =>
          (a: Type.Var) -> Type.TyVar(b)
        }.toMap
        if (
          original.size != hidden.size || !Type
            .substituteVar(body, subst)
            .sameAs(opened)
        ) None
        else
          bs.traverse { case (b, k) =>
            rename
              .get(b)
              .flatMap(v => Option.when(available.get(v).contains(k))((v, k)))
          }.map(Quantification.Exists(_))
      }

    // A let moved out to where its scope begins: an opened package, which
    // binds the names in `quant`, or a let that was on the way and has to
    // stay in order with it.
    case class Binding(
        name: Identifier.Bindable,
        rhs: Expr,
        quant: Option[Quantification.Exists],
        rec: RecursionKind
    ) {
      def wrap(body: Expr): Expr =
        Let(name, rhs, quant.fold(body)(Generic(_, body)), rec, rhs.tag)
    }
    case class Plan[B](value: B, bindings: List[Binding]) {
      def map[C](f: B => C): Plan[C] = Plan(f(value), bindings)
    }

    def introduced(bindings: List[Binding]): Set[Bound] =
      bindings.iterator
        .flatMap(_.quant.iterator.flatMap(_.vars.iterator.map(_._1)))
        .toSet

    def close(p: Plan[Expr]): F[Expr] = {
      // A package cannot depend on itself or a package evaluated later.
      var later = introduced(p.bindings)
      val ordered = p.bindings.forall { b =>
        val valid = !mentions(b.rhs, later)
        later --= b.quant.iterator.flatMap(_.vars.iterator.map(_._1))
        valid
      }
      accept(Option.when(ordered)(p.bindings.foldRight(p.value)(_.wrap(_))))
    }

    // Give each let the smallest scope it can have. The term around p's
    // value reads only its type, so a hidden type that type does not
    // mention is used nowhere outside the value, and the let that names it
    // can close here. A let in front of one that has to move out moves with
    // it, to stay in order, so the lets that close here are those after the
    // last one that names a hidden type in the value's type.
    //
    // A let that closes here runs where the value does. Nothing in front
    // of the value is stored for it, and no let on the way out moves with
    // it: `y = g(1); apply(mk(y))`, where `mk(y)` is a package and the call
    // of `apply` hides its type, keeps `y` as it is written and opens the
    // package around that one call.
    def closeInner(p: Plan[Expr]): F[Plan[Expr]] =
      if (p.bindings.isEmpty) pure(p)
      else {
        val valueType = p.value.getType
        def closing(inner: List[Binding], outer: List[Binding]): F[Plan[Expr]] =
          close(Plan(p.value, inner))
            .filter(_.getType.sameAs(valueType))
            .map(Plan(_, outer))

        val free = Type.freeBoundTyVars(valueType :: Nil)
        // A type with no variable in it, such as Int, mentions no hidden
        // type, so every let closes here and there is nothing to search
        // for. This is the usual way a let closes: about four in five of
        // the terms that close one in the tests that use existentials.
        if (free.isEmpty) closing(p.bindings, Nil)
        else {
          val inType = free.toSet
          val keep = p.bindings.lastIndexWhere(_.quant.exists(_.vars.exists {
            case (b, _) => inType(b)
          })) + 1
          val (outer, inner) = p.bindings.splitAt(keep)
          if (inner.isEmpty) pure(p)
          else closing(inner, outer)
        }
      }

    def region(e: Expr): F[Expr] =
      visit(e).flatMap(close).filter(_.getType.sameAs(e.getType))

    // Store earlier strict operands before evaluating a later package. Type
    // applications can stay with the consumer, and lambdas defer their bodies.
    def save(e: Expr, later: Set[Bound]): F[Plan[Expr]] = e match {
      case _ if e.evaluatesNothing => pure(Plan(e, Nil))
      case Annotation(inner, target, ev) if mentions(e, later) =>
        save(inner, later).map(_.map(Annotation(_, target, ev)))
      case _ if !mentions(e, later) =>
        val name = terms.next()
        pure(
          Plan(
            Local(name, e.getType, e.tag),
            Binding(name, e, None, RecursionKind.NonRecursive) :: Nil
          )
        )
      case _ => accept(None)
    }

    def operands(es: NonEmptyList[Expr]): F[Plan[NonEmptyList[Expr]]] =
      es.traverse(visit).flatMap { evaluated =>
        evaluated.toList.reverse
          .foldM(Plan(List.empty[Expr], Nil)) { (tail, head) =>
            // An operand is stored so that it still runs before the lets a
            // later operand moves out in front of the application. When none
            // of those lets runs anything, as when each opens a package a name
            // already holds, the order is the same with the operand left
            // where it is.
            //
            // Leaving it there matters under a Generic: a stored operand whose
            // type has the Generic's variable has to stay inside it, and then
            // so does every let after it. In `([], h)` checked against
            // `exists c. forall a. (List[a], c)`, storing `[]: List[a]` would
            // keep the let that opens `h` under `forall a`, inside the pack
            // that names its hidden type.
            val stored =
              if (tail.bindings.forall(_.rhs.evaluatesNothing))
                pure(Plan(head.value, Nil))
              else save(head.value, introduced(tail.bindings))
            stored.map(p =>
              Plan(
                p.value :: tail.value,
                head.bindings ::: p.bindings ::: tail.bindings
              )
            )
          }
          .map(_.map(NonEmptyList.fromListUnsafe))
      }

    def visit(e: Expr): F[Plan[Expr]] = OptionT(Eval.defer(((e match {
      case Payload(source, opened) =>
        witnesses(source, opened) match {
          case Some(q) =>
            val bs = q.vars.iterator.map(_._1).toSet
            if (bs.exists(claimed)) accept(None)
            else {
              claimed ++= bs
              visit(source).map { p =>
                val name = terms.next()
                Plan(
                  Local(name, opened, e.tag),
                  p.bindings :+ Binding(
                    name,
                    p.value,
                    Some(q),
                    RecursionKind.NonRecursive
                  )
                )
              }
            }
          case None => pure(Plan(e, Nil))
        }
      case Annotation(of, tpe, ev) =>
        visit(of).map(_.map(Annotation(_, tpe, ev)))
      case App(fn, args, tpe, tag) =>
        operands(NonEmptyList(fn, args.toList)).map(_.map { all =>
          App(all.head, NonEmptyList.fromListUnsafe(all.tail), tpe, tag)
        })
      case let @ Let(x, rhs, Generic(q, in), RecursionKind.NonRecursive, tag)
          if bindsExistential(let) =>
        // The Generic is the continuation of this package. Keep the pair
        // together when the source let contains another implicit unpack.
        (visit(rhs), region(in)).mapN { (p, b) =>
          p.map(Let(x, _, Generic(q, b), RecursionKind.NonRecursive, tag))
        }
      case Let(x, rhs, in, rec, tag) =>
        // A recursive definition is a region of its own: it is evaluated
        // once, where the let is.
        val definition: F[Plan[Expr]] =
          if (rec.isRecursive) region(rhs).map(Plan(_, Nil))
          else visit(rhs)
        (definition, visit(in)).mapN { (l, r) =>
          if (r.bindings.isEmpty) l.map(Let(x, _, r.value, rec, tag))
          else {
            // A package opened in the continuation has its scope outside
            // this let, so the definition moves out with it. Out there it
            // could capture a use of another `x`, so it moves under a new
            // name, and whatever moves with it reads that name.
            //
            // `x` itself stays where it was, as a let of the new name. The
            // checks that run on this tree go by the names the user wrote:
            // a let that shadows a name at another type is an error
            // (ShadowedBindingTypeCheck), and it would not be reported for
            // a let that had only a compiler's name.
            val name = terms.next()
            val rename =
              Map[Identifier.Bindable, TypedExpr.Substitution[A]](x -> name)
            val moved = r.bindings.map(b =>
              b.copy(rhs = TypedExpr.substituteAll(rename, b.rhs))
            )
            val defined = TypedExpr.substituteAll(rename, l.value)
            val here = Let(
              x,
              Local(name, defined.getType, tag),
              r.value,
              RecursionKind.NonRecursive,
              tag
            )
            Plan(
              here,
              l.bindings ::: Binding(name, defined, None, rec) :: moved
            )
          }
        }
      case Generic(q, in) =>
        visit(in).flatMap { p =>
          val bound = q.vars.iterator.map(_._1).toSet
          // A Generic evaluates nothing, so the lets before the first one
          // that mentions its variables move out past it. The rest close
          // here. Closing them all would put a type that one of the earlier
          // lets hides under this Generic, when the body uses it outside:
          // checking `f(1)` for `f: Int -> exists a. forall b. exists c. T`
          // opens the result, specializes its forall, and opens the inner
          // exists, and only that last let mentions the forall's variable.
          val (outer, inner) = p.bindings.span(b => !mentions(b.rhs, bound))
          if (inner.isEmpty) pure(p.map(Generic(q, _)))
          else
            close(Plan(p.value, inner))
              .filter(_.getType.sameAs(in.getType))
              .map(body => Plan(Generic(q, body), outer))
        }
      case AnnotatedLambda(args, in, tag) =>
        region(in).map(body => Plan(AnnotatedLambda(args, body, tag), Nil))
      case m @ Match(arg, branches, tag) =>
        (
          visit(arg),
          branches.traverse { b =>
            (b.traverseGuardNodeExpr(region), region(b.expr)).mapN((g, in) =>
              b.copyNode(b.pattern, g, in)(using b.patternRegion)
            )
          }
        ).mapN((p, bs) => p.map(Match(m.matchKind, _, bs, tag)))
      // A name or a literal has nothing in it to scope. Inference builds no
      // Loop or Recur (loops are lowered later), so none reaches this pass.
      // One that did would stay as it is, and an opening inside it would be
      // reported as unscoped.
      case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) |
          Loop(_, _, _) | Recur(_, _, _) =>
        pure(Plan(e, Nil))
    }): F[Plan[Expr]]).flatMap(closeInner).value))

    val body = TypedExpr.substituteTypeVar(generic.in, renaming)
    visit(body).flatMap(close).value.value.flatMap { scoped =>
      val remaining = names.collect { case (_, b, k) if !claimed(b) => (b, k) }
      val result =
        TypedExpr.quantVars(generic.quant.forallList, remaining, scoped)
      Option.when(
        claimed.nonEmpty && !mentions(scoped, claimed) && result.getType
          .sameAs(generic.getType)
      )(result)
    }
  }
}
