package dev.bosatsu.rankn

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{
  ExistentialLets,
  HasRegion,
  Identifier,
  Kind,
  Pattern,
  Region,
  TypedExpr
}
import HasRegion.region

/** Elaborate the connections in a zonked term. In legacy mode this also
  * brings a tree written by an older compiler up to date. Reading a package
  * never does that: it would cost a search for every annotation, so it is a
  * step for a caller that wants to validate such a tree.
  */
private[rankn] object TypedTreeEvidence {
  type Scope = Map[Type.Var.Bound, Kind]
  type Pat = Pattern[(dev.bosatsu.PackageName, Identifier.Constructor), Type]

  def certify[A: HasRegion](
      expr: TypedExpr[A],
      env: Infer.Env,
      legacy: Boolean
  ): Infer[TypedExpr[A]] = {
    import TypedExpr._
    import Infer.{fail, pure}
    type Term = TypedExpr[A]
    type Name = Identifier.Bindable
    type Bindings = Map[Name, Type]
    import ExistentialLets.Locals
    type LoopSig = Option[(List[Type], Type)]

    def restore(e: TypedExpr[A], scope: Scope): TypedExpr[A] = e match {
      // In older trees an existential could bind the target of a bare
      // annotation. Put it on the coercion so Infer can choose the witness.
      case TypedExpr.Generic(q, ann @ TypedExpr.Annotation(term, target, _))
          if q.existList.nonEmpty &&
            !q.existList.exists { case (b, _) =>
              term.freeTyVars.contains(b)
            } =>
        restore(
          TypedExpr.quantVars(
            q.forallList,
            Nil,
            // go derives the proof for the new target
            ann.copy(coerce = Type.exists(q.existList, target))
          ),
          scope
        )
      // A result type could be specialized at a free name in a lambda,
      // then quantified only in the annotation above it.
      case ann @ TypedExpr.Annotation(term, target, _) =>
        val source = term.getType
        val free = Type.freeBoundTyVars(source :: Nil).toSet -- scope.keySet
        if (free.isEmpty) ann
        else {
          def fromScheme(scheme: Type): List[(Type.Var.Bound, Kind)] = {
            val (vars, body) = Type.liftUniversals(
              Type.hoistForAllCovariantDeep(scheme, env.getKindOpt)
            )
            val kinds = vars.toMap
            def align(
                expected: Type,
                actual: Type
            ): List[(Type.Var.Bound, Kind)] =
              (expected, actual) match {
                case (
                      Type.TyVar(a: Type.Var.Bound),
                      Type.TyVar(b: Type.Var.Bound)
                    ) if free(b) =>
                  kinds.get(a).toList.map(b -> _)
                case (Type.TyApply(f, x), Type.TyApply(g, y)) =>
                  align(f, g) ::: align(x, y)
                case _ => Nil
              }
            if (vars.isEmpty) Nil else align(body, source)
          }
          // A chain of specializations sometimes left an intermediate name
          // free, e.g. Missing: Optional[b]: Optional[c]. Its first
          // annotation instantiates the producer's universal at b.
          val producer = term match {
            case TypedExpr.Annotation(inner, _, _) => fromScheme(inner.getType)
            case _                                 => Nil
          }
          val recovered = (fromScheme(target) ::: producer).distinct
          if (recovered.size == free.size && recovered.toMap.size == free.size)
            ann.copy(term = TypedExpr.quantVars(recovered, Nil, term))
          else ann
        }
      case other => other
    }

    def kindOf(scope: Scope)(t: Type): Option[Kind] =
      t match {
        case Type.TyVar(b: Type.Var.Bound) =>
          scope.get(b).orElse(env.getKindOpt(t))
        case _ => env.getKindOpt(t)
      }

    def eqv(a: Type, b: Type): Boolean =
      a.sameAs(b) || SubtypeProof.prenexEquivalent(
        a,
        b,
        env.getKindOpt,
        env.normalizeAliasHead
      )

    // Inference has already accepted this tree, and nothing here may reject
    // a program it accepted. A connection this pass cannot prove is recorded
    // without a proof, for TypeValidator to report. Only a legacy tree, which
    // no inference has vouched for, is rejected.
    def connect(term: Term, to: Type, scope: Scope): Infer[Term] = {
      val at = region(term.tag)
      val proof = Infer.subtypeProof(term.getType, to, scope, at, at).map(SubtypeEvidence(_))
      val evidence =
        if (legacy) proof
        else proof.recoverWithReset(_ => pure(SubtypeEvidence.Unrecorded))
      evidence.map(Annotation(term, to, _))
    }

    def widen(term: Term, to: Type, scope: Scope): Infer[Term] =
      if (eqv(term.getType, to)) pure(term)
      else connect(term, to, scope)

    val expand = Type.rewriteDeep(env.normalizeAliasHead, preserveQuantifierOrder = true)

    // What a pattern brings into scope for its branch: the types of the
    // names it binds, and the type variables its annotations give to hidden
    // types. The tree keeps no proof for a pattern. Finding the proof here
    // gives the slots an annotation opens, which the branch needs in scope.
    case class Checked(locals: Bindings, kinds: Scope)
    val nothing = Checked(Map.empty, Map.empty)
    def joined(parts: List[Checked]): Checked =
      Checked(
        parts.iterator.flatMap(_.locals).toMap,
        parts.iterator.flatMap(_.kinds).toMap
      )

    type Pending = Map[Type.Var.Bound, PatternProof.Instances]
    def checkPattern(
        p: Pat,
        expected: Type,
        scope: Scope,
        pending: Pending,
        at: Region
    ): Infer[Checked] = pure(()).flatMap { _ =>
      p match {
        case Pattern.Annotation(inner, to) =>
          val slots =
            if (eqv(expected, to)) pure(List.empty[Type])
            else PatternProof.derive(expected, to, scope, expand, at).map(_.slots)
          slots.flatMap { used =>
            val (opened, conflict) =
              if (used.isEmpty) (Map.empty[Type.Var.Bound, Kind], None)
              else {
                val (fs, es, _) = PatternProof.binders(expand(expected))
                val (ws, names) = used.splitAt(fs.size)
                val opened = es.zip(names).collect { case ((_, k), Type.TyVar(n: Type.Var.Bound)) => n -> k }.toMap
                val conflict = es.iterator.flatMap { case (name, _) =>
                  pending.get(name).flatMap(_.conflict(fs.iterator.map(_._1).zip(ws.iterator), eqv))
                }.nextOption()
                (opened, conflict)
              }
            conflict match {
              case Some((_, l, r)) => fail(Infer.Error.NotUnifiable(l, r, at, at, Infer.Error.Direction.ExpectRight))
              case None =>
                checkPattern(inner, to, scope ++ opened, Map.empty, at)
                  .map(i => i.copy(kinds = i.kinds ++ opened))
            }
          }
        case Pattern.Var(n)       => pure(Checked(Map(n -> expected), Map.empty))
        case Pattern.Named(n, in) =>
          checkPattern(in, expected, scope, pending, at).map { i =>
            val binding = PatternProof.singleton(in).flatMap { case (pkg, cons) =>
              env.vars.get((Some(pkg), cons))
            }
            i.copy(locals = i.locals.updated(n, binding.getOrElse(expected)))
          }
        case Pattern.Union(h, t) =>
          (h :: t).traverse(checkPattern(_, expected, scope, pending, at)).map(parts => joined(parts.toList))
        case Pattern.PositionalStruct(n, args) =>
          env.typeCons
            .get(n)
            .flatMap(
              PatternProof.fields(
                expand(expected),
                _,
                scope.keySet ++ pending.keySet,
                kindOf(scope),
                env.normalizeAliasHead
              )
            ) match {
            case Some(fields) if fields.items.size == args.size =>
              lazy val origin = new PatternProof.Instances
              val next = fields.outer.iterator.map(n => n -> pending.getOrElse(n, origin)).toMap ++
                fields.constructor.iterator.map { case (_, n) => n -> origin }
              args
                .zip(fields.items)
                .traverse { case (a, f) =>
                  checkPattern(a, f.tpe, scope, next.filter(kv => f.inherited(kv._1)), at)
                }
                .map(joined)
            case Some(fields) =>
              fail(
                Infer.Error.ConstructorArityMismatch(
                  (Some(n._1), n._2),
                  fields.items.size,
                  args.size,
                  at
                )
              )
            case None =>
              env.typeCons.get(n) match {
                case None => fail(Infer.Error.UnknownConstructor(n, at, env))
                case Some((_, _, _, owner)) =>
                  fail(
                    Infer.Error.NotUnifiable(
                      expected,
                      Type.TyConst(owner),
                      at,
                      at,
                      Infer.Error.Direction.ExpectRight
                    )
                  )
              }
          }
        case Pattern.ListPat(parts) =>
          PatternProof.listItem(expand(expected)) match {
            case Some(item) =>
              parts
                .traverse {
                  case Pattern.ListPart.Item(in)       => checkPattern(in, item, scope, pending, at)
                  case Pattern.ListPart.NamedList(name) => pure(Checked(Map(name -> expected), Map.empty))
                  case Pattern.ListPart.WildList        => pure(nothing)
                }
                .map(joined)
            case None =>
              fail(
                Infer.Error.NotUnifiable(
                  expected,
                  Type.ListType,
                  at,
                  at,
                  Infer.Error.Direction.ExpectRight
                )
              )
          }
        case Pattern.StrPat(parts) =>
          pure(
            Checked(
              parts.toList.collect {
                case Pattern.StrPart.NamedStr(n)  => n -> Type.StrType
                case Pattern.StrPart.NamedChar(n) => n -> Type.CharType
              }.toMap,
              Map.empty
            )
          )
        case _ => pure(nothing)
      }
    }

    def go(
        expr: Term,
        scope: Scope,
        locals: Locals,
        loop: LoopSig
    ): Infer[Term] = pure(()).flatMap { _ =>
      def child(t: Term) = go(t, scope, locals, loop)
      val e = if (legacy) restore(expr, scope) else expr
      e match {
        case Generic(q, in) =>
          go(in, scope ++ q.vars.iterator, locals, loop).map(Generic(q, _))
        case ann @ Annotation(in, to, _) =>
          child(in).flatMap { term =>
            // Inference proves every annotation where it builds it. A
            // legacy tree was written by a compiler that proved nothing,
            // so every annotation in it gets a proof derived here, or the
            // tree is rejected.
            if (legacy || (ann.evidence == SubtypeEvidence.Unrecorded)) connect(term, to, scope)
            else pure(ann.copy(term = term))
          }
        case AnnotatedLambda(args, res, tag) =>
          go(res, scope, locals ++ args.toList, loop)
            .map(AnnotatedLambda(args, _, tag))
        case local @ Local(n, t, _) =>
          locals.get(n).orElse(env.vars.get((None, n))) match {
            case Some(binding)
                if !eqv(binding, t) && !locals.packages
                  .get(n)
                  .exists(p => eqv(p.tpe, t)) =>
              widen(local.copy(tpe = binding), t, scope)
            case _ => pure(local)
          }
        case global @ Global(p, n, t, _) =>
          env.vars.get((Some(p), n)) match {
            case Some(binding) if !eqv(binding, t) =>
              widen(global.copy(tpe = binding), t, scope)
            case _ => pure(global)
          }
        case App(fn, args, result, tag) =>
          (child(fn), args.traverse(child)).tupled.flatMap { case (f, as) =>
            val arrow = Type.Fun(as.map(_.getType), result)
            if (
              SubtypeProof.sameArrow(
                f.getType,
                arrow,
                kindOf(scope),
                env.normalizeAliasHead
              )
            ) pure(App(f, as, result, tag))
            else connect(f, arrow, scope).map(App(_, as, result, tag))
          }
        case Let(n, rhs, in, rec, tag) =>
          val bound = locals.updated(n, rhs.getType)
          val bodyLocals = in match {
            case Generic(Quantification.Exists(vars), _) if !rec.isRecursive =>
              env
                .existsAtRoot(rhs.getType)
                .flatMap(ExistentialLets.payload(_, vars))
                .fold(bound)(locals.open(n, _, rhs.getType, vars.toList))
            case _ => bound
          }
          (
            go(rhs, scope, if (rec.isRecursive) bound else locals, loop),
            go(in, scope, bodyLocals, loop)
          )
            .mapN(Let(n, _, _, rec, tag))
        case Loop(args, body, tag) =>
          val params = args.map { case (n, t) => n -> t.getType }
          (
            args.traverse { case (n, t) => child(t).map(n -> _) },
            go(
              body,
              scope,
              locals ++ params.toList,
              Some((params.toList.map(_._2), body.getType))
            )
          )
            .mapN(Loop(_, _, tag))
        case Recur(args, result, tag) =>
          loop match {
            case Some((params, r)) if params.size == args.length =>
              args
                .traverse(child)
                .flatMap(_.zip(NonEmptyList.fromListUnsafe(params)).traverse {
                  case (a, p) => widen(a, p, scope)
                })
                .flatMap(as => widen(Recur(as, r, tag), result, scope))
            case _ => pure(e)
          }
        case m @ Match(arg, branches, tag) =>
          // None for a pattern this pass cannot type: its branch stays as
          // inference built it
          def typed(p: Pat, tpe: Type, k: Scope, at: Region): Infer[Option[Checked]] = {
            val checked = checkPattern(p, tpe, k, Map.empty, at).map(Option(_))
            if (legacy) checked else checked.recoverWithReset(_ => pure(None))
          }
          def branch(b: Branch[A]): Infer[Branch[A]] =
            typed(b.pattern, arg.getType, scope, b.patternRegion).flatMap {
              case None      => pure(b)
              case Some(pat) => certified(b, pat)
            }
          def certified(b: Branch[A], pat: Checked): Infer[Branch[A]] = {
              val outer = locals ++ pat.locals
              val kinds = scope ++ pat.kinds
              def body(k: Scope, l: Locals) =
                go(b.expr, k, l, loop).flatMap(widen(_, m.getType, k))
              b.guardNode match {
                case None =>
                  body(kinds, outer).map(
                    b.copyNode(b.pattern, None, _)(using b.patternRegion)
                  )
                case Some(BoolGuard(g)) =>
                  (go(g, kinds, outer, loop), body(kinds, outer)).mapN {
                    (guard, result) =>
                      b.copyNode(b.pattern, Some(BoolGuard(guard)), result)(using
                        b.patternRegion
                      )
                  }
                case Some(g @ MatchGuard(a, gp, cond)) =>
                  typed(gp, a.getType, kinds, g.patternRegion)
                    .flatMap {
                    case None          => pure(b)
                    case Some(checked) =>
                      val inner = outer ++ checked.locals
                      val innerKinds = kinds ++ checked.kinds
                      (
                        go(a, kinds, outer, loop),
                        cond.traverse(go(_, innerKinds, inner, loop)),
                        body(innerKinds, inner)
                      )
                        .mapN { (arg, guard, result) =>
                          b.copyNode(
                            b.pattern,
                            Some(
                              MatchGuard(arg, gp, guard)(using
                                g.patternRegion
                              )
                            ),
                            result
                          )(using b.patternRegion)
                        }
                    }
              }
          }
          (child(arg), branches.traverse(branch))
            .mapN(Match(m.matchKind, _, _, tag))
        case Literal(_, _, _) => pure(e)
      }
    }
    go(expr, Map.empty, Locals(Map.empty, Map.empty), None)
  }
}
