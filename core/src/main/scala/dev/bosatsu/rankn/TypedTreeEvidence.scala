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

/** Elaborate the connections in a zonked term. Old protobuf trees use the same
  * producer after their lexical scopes and dependencies are available.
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

    def widen(term: Term, to: Type, scope: Scope): Infer[Term] =
      if (eqv(term.getType, to)) pure(term)
      else {
        val at = region(term.tag)
        Infer
          .subtypeProof(term.getType, to, scope, at, at)
          .map(p => Annotation(term, to, SubtypeEvidence(p)))
      }

    val expand = Type.rewriteDeep(env.normalizeAliasHead, preserveQuantifierOrder = true)

    def patternProof(
        from: Type,
        to: Type,
        scope: Scope,
        at: Region
    ): Infer[PatternProof] = {
      def prove(a: Type, b: Type, kinds: Scope) =
        Infer.subtypeProof(a, b, kinds, at, at)
      prove(from, to, scope).map(PatternProof(Nil, _)).recoverWithReset {
        error =>
          val (fs, es, body) =
            PatternProof.binders(expand(from))
          val vars = fs ::: es
          if (es.isEmpty) fail(error)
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
                val right =
                  Type.substituteVar(expand(to), freeze)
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
                  case None              => fail(error)
                  case Some((ws, inner)) =>
                    val payload = Type.substituteVar(
                      body,
                      vars.iterator
                        .zip(ws)
                        .map { case ((b, _), t) => (b: Type.Var) -> t }
                        .toMap
                    )
                    prove(payload, to, inner).map(PatternProof(ws, _))
                }
            }
          }
      }
    }

    case class Checked(
        pat: Pat,
        locals: Bindings,
        kinds: Scope
    )
    def joined(pat: Pat, parts: List[Checked]): Checked =
      Checked(
        pat,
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
        case ann @ Pattern.Annotation(inner, to) =>
          val ev =
            if (ann.evidence.nonEmpty || eqv(expected, to)) pure(ann.evidence)
            else patternProof(expected, to, scope, at).map(Some(_))
          ev.flatMap { cert =>
            val (opened, conflict) = cert.filter(_.slots.nonEmpty) match {
              case None => (Map.empty[Type.Var.Bound, Kind], None)
              case Some(c) =>
                val (fs, es, _) = PatternProof.binders(expand(expected))
                val (ws, slots) = c.slots.splitAt(fs.size)
                val opened = es.zip(slots).collect { case ((_, k), Type.TyVar(n: Type.Var.Bound)) => n -> k }.toMap
                val conflict = es.iterator.flatMap { case (name, _) =>
                  pending.get(name).flatMap(_.conflict(fs.iterator.map(_._1).zip(ws.iterator), eqv))
                }.nextOption()
                (opened, conflict)
            }
            conflict match {
              case Some((_, l, r)) => fail(Infer.Error.NotUnifiable(l, r, at, at, Infer.Error.Direction.ExpectRight))
              case None =>
                checkPattern(inner, to, scope ++ opened, Map.empty, at).map { i =>
                  i.copy(pat = Pattern.Annotation(i.pat, to, cert), kinds = i.kinds ++ opened)
                }
            }
          }
        case Pattern.Var(n)       => pure(Checked(p, Map(n -> expected), Map.empty))
        case Pattern.Named(n, in) =>
          checkPattern(in, expected, scope, pending, at).map { i =>
            val binding = PatternProof.singleton(in).flatMap { case (pkg, cons) =>
              env.vars.get((Some(pkg), cons))
            }
            i.copy(
              pat = Pattern.Named(n, i.pat),
              locals = i.locals.updated(n, binding.getOrElse(expected))
            )
          }
        case Pattern.Union(h, t) =>
          (h :: t).traverse(checkPattern(_, expected, scope, pending, at)).map {
            parts =>
              joined(
                Pattern.Union(
                  parts.head.pat,
                  NonEmptyList.fromListUnsafe(parts.tail.map(_.pat))
                ),
                parts.toList
              )
          }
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
                .map(parts =>
                  joined(Pattern.PositionalStruct(n, parts.map(_.pat)), parts)
                )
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
                  case Pattern.ListPart.Item(in) =>
                    checkPattern(in, item, scope, pending, at)
                      .map(i => (Pattern.ListPart.Item(i.pat), i))
                  case part @ Pattern.ListPart.NamedList(name) =>
                    pure((part, Checked(p, Map(name -> expected), Map.empty)))
                  case part => pure((part, Checked(p, Map.empty, Map.empty)))
                }
                .map(ps => joined(Pattern.ListPat(ps.map(_._1)), ps.map(_._2)))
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
              p,
              parts.toList.collect {
                case Pattern.StrPart.NamedStr(n)  => n -> Type.StrType
                case Pattern.StrPart.NamedChar(n) => n -> Type.CharType
              }.toMap,
              Map.empty
            )
          )
        case _ => pure(Checked(p, Map.empty, Map.empty))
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
            // legacy tree was decoded from a package written before proofs
            // were stored, so none of its evidence is trusted: every
            // annotation gets a proof derived here, or decoding fails.
            if (legacy) {
              val at = region(term.tag)
              Infer
                .subtypeProof(term.getType, to, scope, at, at)
                .map(p => Annotation(term, to, SubtypeEvidence(p)))
            } else pure(ann.copy(term = term))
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
            else {
              val at = region[A](tag)
              Infer.subtypeProof(f.getType, arrow, scope, at, at).map { proof =>
                App(
                  Annotation(f, arrow, SubtypeEvidence(proof)),
                  as,
                  result,
                  tag
                )
              }
            }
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
          def branch(b: Branch[A]): Infer[Branch[A]] =
            checkPattern(
              b.pattern,
              arg.getType,
              scope,
              Map.empty,
              b.patternRegion
            ).flatMap { pat =>
              val outer = locals ++ pat.locals
              val kinds = scope ++ pat.kinds
              def body(k: Scope, l: Locals) =
                go(b.expr, k, l, loop).flatMap(widen(_, m.getType, k))
              b.guardNode match {
                case None =>
                  body(kinds, outer).map(
                    b.copyNode(pat.pat, None, _)(using b.patternRegion)
                  )
                case Some(BoolGuard(g)) =>
                  (go(g, kinds, outer, loop), body(kinds, outer)).mapN {
                    (guard, result) =>
                      b.copyNode(pat.pat, Some(BoolGuard(guard)), result)(using
                        b.patternRegion
                      )
                  }
                case Some(g @ MatchGuard(a, gp, cond)) =>
                  checkPattern(gp, a.getType, kinds, Map.empty, g.patternRegion)
                    .flatMap { checked =>
                      val inner = outer ++ checked.locals
                      val innerKinds = kinds ++ checked.kinds
                      (
                        go(a, kinds, outer, loop),
                        cond.traverse(go(_, innerKinds, inner, loop)),
                        body(innerKinds, inner)
                      )
                        .mapN { (arg, guard, result) =>
                          b.copyNode(
                            pat.pat,
                            Some(
                              MatchGuard(arg, checked.pat, guard)(using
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
