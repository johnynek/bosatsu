package dev.bosatsu

import cats.{Eq, Eval}
import cats.data.NonEmptyList
import dev.bosatsu.rankn.{PatternProof, SubtypeProof, Type, TypeEnv}
import dev.bosatsu.pattern.StrPart

import Identifier.{Bindable, Constructor}

import cats.syntax.all._
import java.math.BigInteger
import scala.collection.immutable.BitSet

object TypedExprNormalization {
  import TypedExpr._

  /** What a scope knows about a name: a value with the scope it was defined in,
    * or, for a name a lambda, a pattern, a loop or a recursive let binds, only
    * which binding it is. Such a name still hides the outer binding of the same
    * name; removing it instead would make a lambda argument `y` and a pattern's
    * `y` look the same (both absent), and `evaluate` could then read an
    * expression that uses one under the other.
    *
    * An opaque binding is identified by `opaqueCount` at the point it was made.
    * Every scope is built from the scope around it, and each `shadow` increases
    * the count, so ids differ along any chain of nested scopes. `scopeMatches`
    * only compares a scope with one nested in it (a value's defining scope with
    * a scope where the value is used), so equal ids there mean the same
    * binding.
    */
  type ScopeBinding[A, S] = Either[Long, (RecursionKind, TypedExpr[A], S)]

  final case class ScopeT[A, S](
      bindings: Map[(Option[PackageName], Bindable), ScopeBinding[A, S]],
      opaqueCount: Long
  )
  type ScopeTF[A] = [S] =>> ScopeT[A, S]
  type Scope[A] = FixType.Fix[ScopeTF[A]]

  def emptyScope[A]: Scope[A] =
    FixType.fix[ScopeTF[A]](ScopeT(Map.empty, 0L))

  implicit final class ScopeOps[A](private val scope: Scope[A]) extends AnyVal {
    private def bind(
        key: (Option[PackageName], Bindable),
        value: ScopeBinding[A, Scope[A]]
    ): Scope[A] = {
      val st = FixType.unfix[ScopeTF[A]](scope)
      FixType.fix[ScopeTF[A]](
        st.copy(bindings = st.bindings.updated(key, value))
      )
    }

    def updated(
        key: Bindable,
        value: (RecursionKind, TypedExpr[A], Scope[A])
    ): Scope[A] =
      bind((None, key), Right(value))

    def updatedGlobal(
        pack: PackageName,
        key: Bindable,
        value: (RecursionKind, TypedExpr[A], Scope[A])
    ): Scope[A] =
      bind((Some(pack), key), Right(value))

    // bind these names to values the scope does not know
    def shadow(keys: Iterable[Bindable]): Scope[A] = {
      val iter = keys.iterator
      if (!iter.hasNext) scope
      else {
        val st = FixType.unfix[ScopeTF[A]](scope)
        val id: ScopeBinding[A, Scope[A]] = Left(st.opaqueCount)
        FixType.fix[ScopeTF[A]](
          ScopeT(
            iter.foldLeft(st.bindings)((m, key) => m.updated((None, key), id)),
            st.opaqueCount + 1L
          )
        )
      }
    }

    def getLocalBinding(key: Bindable): Option[ScopeBinding[A, Scope[A]]] =
      FixType.unfix[ScopeTF[A]](scope).bindings.get((None, key))

    def getLocal(
        key: Bindable
    ): Option[(RecursionKind, TypedExpr[A], Scope[A])] =
      getLocalBinding(key).flatMap(_.toOption)

    def getGlobal(
        pack: PackageName,
        n: Bindable
    ): Option[(RecursionKind, TypedExpr[A], Scope[A])] =
      FixType
        .unfix[ScopeTF[A]](scope)
        .bindings
        .get((Some(pack), n))
        .flatMap(_.toOption)
  }

  private def nameScope[A](
      b: Bindable,
      r: RecursionKind,
      scope: Scope[A]
  ): (Option[Bindable], Scope[A]) =
    if (r.isRecursive) (Some(b), scope.shadow(b :: Nil))
    else (None, scope)

  private def isSuspensionLambdaArgs(
      args: NonEmptyList[(Bindable, Type)]
  ): Boolean =
    args match {
      case NonEmptyList((_, argTpe), Nil) =>
        Type.normalize(argTpe).sameAs(Type.UnitType)
      case _ =>
        false
    }

  // Share repeated immutable values by binding each one to a non-recursive
  // let. Binding a value moves its work to the let, so a value is bound only
  // where it would be evaluated anyway:
  // - A region is an expression that runs in full whenever it runs at all:
  //   the whole binding, a lambda body, a match branch body or guard, a loop
  //   body, the body of a recursive let, or the body after a run of lets.
  //   Values are bound at the start of a region.
  // - A region binds a value only if it evaluates the value every time it
  //   runs: outside every lambda body in the region, and, inside a match,
  //   on the way into every branch (its guard or its body). Work in one
  //   branch or under a lambda is never moved out. It can still be shared
  //   inside that branch body, guard or lambda body, which is a region of
  //   its own.
  // - The value must read nothing bound inside the region (so it is in scope
  //   at the start), and no name of a recursive binding in the binding's own
  //   definition. Outside the definition, which is where the top-level region
  //   puts its lets, the name is not yet bound. Inside it, blocking is only
  //   conservative: it keeps every self-call where the source wrote it.
  // - Only immutable expression forms (no Let/Loop/Recur/Match) that are not
  //   simple (no lets for literals and locals) are shared.
  private def shareImmutableValues[A](
      te: TypedExpr[A],
      recName: Option[Bindable]
  ): TypedExpr[A] = {
    type Key = TypedExpr[Unit]
    type TyBound = Type.Var.Bound

    def readsBlockedTerms(expr: TypedExpr[A], blocked: Set[Bindable]): Boolean =
      expr.freeVarsDup.exists(blocked)

    def readsBlockedTypes(
        expr: TypedExpr[A],
        blockedTy: Set[TyBound]
    ): Boolean =
      blockedTy.nonEmpty && expr.freeTyVars.exists {
        case b: Type.Var.Bound => blockedTy(b)
        case _                 => false
      }

    def readsBlocked(
        expr: TypedExpr[A],
        blocked: Set[Bindable],
        blockedTy: Set[TyBound]
    ): Boolean =
      readsBlockedTerms(expr, blocked) || readsBlockedTypes(expr, blockedTy)

    def isImmutableValueExpr(expr: TypedExpr[A]): Boolean =
      expr match {
        case Generic(_, in) =>
          isImmutableValueExpr(in)
        case Annotation(in, _, _) =>
          isImmutableValueExpr(in)
        case AnnotatedLambda(_, body, _) =>
          isImmutableValueExpr(body)
        case App(fn, args, _, _) =>
          isImmutableValueExpr(fn) && args.forall(isImmutableValueExpr)
        case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
          true
        case Let(_, _, _, _, _) | Loop(_, _, _) | Recur(_, _, _) |
            Match(_, _, _) =>
          false
      }

    def isShareable(expr: TypedExpr[A]): Boolean =
      isImmutableValueExpr(expr) && !Impl.isSimple(expr, lambdaSimple = false)

    def bindTypes(
        blockedTy: Set[TyBound],
        quant: TypedExpr.Quantification
    ): Set[TyBound] =
      blockedTy ++ quant.vars.iterator.map(_._1)

    // A value seen in one region. id indexes the BitSets of values a
    // subexpression always evaluates.
    final class Candidate(val id: Int, val key: Key, val rep: TypedExpr[A]) {
      var count: Int = 1
    }

    // Counts into seen each shareable value in expr outside lambda bodies
    // that reads nothing in blocked or blockedTy, and returns the ids of the
    // ones evaluated every time expr is.
    def analyze(
        expr: TypedExpr[A],
        blocked: Set[Bindable],
        blockedTy: Set[TyBound],
        seen: scala.collection.mutable.LinkedHashMap[Key, Candidate]
    ): BitSet = {
      def go(e: TypedExpr[A]): BitSet = analyze(e, blocked, blockedTy, seen)

      val here: BitSet =
        if (isShareable(expr) && !readsBlocked(expr, blocked, blockedTy)) {
          val key = expr.void
          seen.get(key) match {
            case Some(c) =>
              c.count += 1
              BitSet(c.id)
            case None =>
              val c = new Candidate(seen.size, key, expr)
              seen.update(key, c)
              BitSet(c.id)
          }
        } else BitSet.empty

      val inner: BitSet =
        expr match {
          case Generic(quant, in) =>
            analyze(in, blocked, bindTypes(blockedTy, quant), seen)
          case Annotation(in, _, _) =>
            go(in)
          case AnnotatedLambda(_, _, _) =>
            // the body runs only when the lambda is called
            BitSet.empty
          case App(fn, args, _, _) =>
            args.foldLeft(go(fn))((acc, arg) => acc | go(arg))
          case Let(arg, rhs, in, RecursionKind.Recursive, _) =>
            val blocked1 = blocked + arg
            analyze(rhs, blocked1, blockedTy, seen) |
              analyze(in, blocked1, blockedTy, seen)
          case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
            val (lets, tail) = TypedExpr.flattenLets(let)
            var blockedIn = blocked
            var acc = BitSet.empty
            val it = lets.iterator
            while (it.hasNext) {
              val (arg, rhs, _) = it.next()
              acc = acc | analyze(rhs, blockedIn, blockedTy, seen)
              blockedIn = blockedIn + arg
            }
            acc | analyze(tail, blockedIn, blockedTy, seen)
          case Loop(args, body, _) =>
            val inits =
              args.foldLeft(BitSet.empty) { case (acc, (_, init)) =>
                acc | go(init)
              }
            inits | analyze(
              body,
              blocked ++ args.iterator.map(_._1),
              blockedTy,
              seen
            )
          case Recur(args, _, _) =>
            args.foldLeft(BitSet.empty)((acc, arg) => acc | go(arg))
          case Match(arg, branches, _) =>
            val argIds = go(arg)
            val takenIds = branches.map { branch =>
              val blockedOuter = blocked ++ branch.pattern.names
              val blockedBody = blocked ++ branch.allBindings
              // A guard runs whenever its pattern matches, even if a later
              // branch is taken, so its values are not evaluated every time
              // the match is. But a body runs only after its guard ran and
              // passed (for a MatchGuard, the argument and then the inner
              // guard), so they are evaluated every time this branch is
              // taken.
              val guardIds =
                branch.guardNode match {
                  case Some(TypedExpr.BoolGuard(guardExpr)) =>
                    analyze(guardExpr, blockedOuter, blockedTy, seen)
                  case Some(TypedExpr.MatchGuard(argExpr, _, guardOpt)) =>
                    val argGuardIds =
                      analyze(argExpr, blockedOuter, blockedTy, seen)
                    guardOpt.fold(argGuardIds) { inner =>
                      argGuardIds | analyze(inner, blockedBody, blockedTy, seen)
                    }
                  case None =>
                    BitSet.empty
                }
              guardIds | analyze(branch.expr, blockedBody, blockedTy, seen)
            }
            // each time the match runs, exactly one branch is taken
            argIds | takenIds.reduceLeft(_ & _)
          case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
            BitSet.empty
        }

      if (here.isEmpty) inner else inner | here
    }

    // Rebuilds expr, replacing by onHit each value outside lambda bodies
    // whose key is in found and that reads nothing in blocked or blockedTy.
    // Nothing under a replaced value is visited, and the traversal matches
    // analyze's, so a value is replaced exactly where it was counted.
    def rewrite[X](
        expr: TypedExpr[A],
        blocked: Set[Bindable],
        blockedTy: Set[TyBound],
        found: Map[Key, X]
    )(onHit: (TypedExpr[A], X) => TypedExpr[A]): TypedExpr[A] = {
      def go(
          e: TypedExpr[A],
          blocked: Set[Bindable],
          blockedTy: Set[TyBound]
      ): TypedExpr[A] =
        rewrite(e, blocked, blockedTy, found)(onHit)

      val hit =
        if (found.isEmpty || !isShareable(expr)) None
        else
          found.get(expr.void) match {
            case some @ Some(_) if !readsBlocked(expr, blocked, blockedTy) =>
              some
            case _ => None
          }

      hit match {
        case Some(x) =>
          onHit(expr, x)
        case None =>
          expr match {
            case g @ Generic(q, in) =>
              val in1 = go(in, blocked, bindTypes(blockedTy, q))
              if (in1 eq in) g else Generic(q, in1)
            case ann @ Annotation(in, tpe, qev) =>
              val in1 = go(in, blocked, blockedTy)
              if (in1 eq in) ann else Annotation(in1, tpe, qev)
            case lam @ AnnotatedLambda(_, _, _) =>
              lam
            case app0 @ App(fn, args, tpe, tag) =>
              val fn1 = go(fn, blocked, blockedTy)
              val args1 =
                ListUtil.mapConserveNel(args)(go(_, blocked, blockedTy))
              if ((fn1 eq fn) && (args1 eq args)) app0
              else App(fn1, args1, tpe, tag)
            case let0 @ Let(arg, rhs, in, RecursionKind.Recursive, tag) =>
              val blocked1 = blocked + arg
              val rhs1 = go(rhs, blocked1, blockedTy)
              val in1 = go(in, blocked1, blockedTy)
              if ((rhs1 eq rhs) && (in1 eq in)) let0
              else Let(arg, rhs1, in1, RecursionKind.Recursive, tag)
            case let0 @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
              val (lets, tail) = TypedExpr.flattenLets(let0)
              var blockedIn = blocked
              var changed = false
              val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
              val it = lets.iterator
              while (it.hasNext) {
                val (arg, rhs, letTag) = it.next()
                val rhs1 = go(rhs, blockedIn, blockedTy)
                if (!(rhs1 eq rhs)) changed = true
                rebuilt += ((arg, rhs1, letTag))
                blockedIn = blockedIn + arg
              }
              val tail1 = go(tail, blockedIn, blockedTy)
              if (!(tail1 eq tail)) changed = true
              if (!changed) let0
              else TypedExpr.letAllNonRecWithTags(rebuilt.result(), tail1)
            case loop0 @ Loop(args, body, tag) =>
              val args1 = ListUtil.mapConserveNel(args) {
                case pair @ (n, init) =>
                  val init1 = go(init, blocked, blockedTy)
                  if (init1 eq init) pair else (n, init1)
              }
              val body1 =
                go(body, blocked ++ args.iterator.map(_._1), blockedTy)
              if ((args1 eq args) && (body1 eq body)) loop0
              else Loop(args1, body1, tag)
            case recur0 @ Recur(args, tpe, tag) =>
              val args1 =
                ListUtil.mapConserveNel(args)(go(_, blocked, blockedTy))
              if (args1 eq args) recur0
              else Recur(args1, tpe, tag)
            case m @ Match(arg, branches, tag) =>
              val arg1 = go(arg, blocked, blockedTy)
              val branches1 = ListUtil.mapConserveNel(branches) { branch =>
                val blockedOuter = blocked ++ branch.pattern.names
                val blockedBody = blocked ++ branch.allBindings
                val guard1 = branch.mapGuardNodeExprScoped(
                  go(_, blockedOuter, blockedTy),
                  go(_, blockedBody, blockedTy)
                )
                val expr1 = go(branch.expr, blockedBody, blockedTy)
                if (guard1.eq(branch.guardNode) && (expr1 eq branch.expr))
                  branch
                else
                  branch.copyNode(
                    branch.pattern,
                    guard1,
                    expr1
                  )(using branch.patternRegion)
              }
              if ((arg1 eq arg) && (branches1 eq branches)) m
              else Match(m.matchKind, arg1, branches1, tag)
            case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
              n
          }
      }
    }

    // The number of nodes in a shareable value, counting every node. A
    // proper part of a value always has fewer, which TypedExpr.size does not
    // promise: it does not count Annotation, Generic or AnnotatedLambda, so
    // Annotation(x, t) and x have the same size.
    def nodeCount(expr: TypedExpr[A]): Int =
      expr match {
        case Generic(_, in)              => 1 + nodeCount(in)
        case Annotation(in, _, _)        => 1 + nodeCount(in)
        case AnnotatedLambda(_, body, _) => 1 + nodeCount(body)
        case App(fn, args, _, _)         =>
          args.foldLeft(1 + nodeCount(fn))((acc, arg) => acc + nodeCount(arg))
        case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) |
            Let(_, _, _, _, _) | Loop(_, _, _) | Recur(_, _, _) |
            Match(_, _, _) =>
          // shareable values hold no Let, Loop, Recur or Match
          1
      }

    // Of the values found more than once, keep those still used more than
    // once after sharing the larger ones: a value that appears only inside
    // copies of a larger shared value is evaluated once, by that value's
    // binding. Returns them with fewer nodes first, the order to bind them
    // in: a value can contain only values with fewer nodes, so each one's
    // parts are bound, and replaced in it, before it is.
    def settle(
        expr: TypedExpr[A],
        recBlocked: Set[Bindable],
        cands: List[Candidate]
    ): List[Candidate] = {
      @annotation.tailrec
      def loop(cands: List[Candidate]): List[Candidate] = {
        val byKey: Map[Key, Candidate] =
          cands.iterator.map(c => (c.key, c)).toMap
        cands.foreach(_.count = 0)
        def countIn(e: TypedExpr[A], found: Map[Key, Candidate]): Unit =
          rewrite(e, recBlocked, Set.empty, found) { (n, c) =>
            c.count += 1
            n
          }: Unit
        countIn(expr, byKey)
        // the binding evaluates each shared value once; a value never
        // contains a copy of itself, so its own key can be left out
        cands.foreach(c => countIn(c.rep, byKey - c.key))
        val next = cands.filter(_.count > 1)
        if (next.length == cands.length) next else loop(next)
      }

      if (cands.isEmpty) Nil else loop(cands).sortBy(c => nodeCount(c.rep))
    }

    lazy val used: scala.collection.mutable.HashSet[Bindable] =
      scala.collection.mutable.HashSet.empty[Bindable] ++ TypedExpr.allVarsSet(
        te :: Nil
      )
    lazy val names = Identifier.Bindable.syntheticIterator

    def freshName(): Bindable = {
      var n = names.next()
      while (used(n)) n = names.next()
      used.add(n): Unit
      n
    }

    // recBlocked holds the recursive names whose definitions contain expr
    def shareRegion(
        expr: TypedExpr[A],
        recBlocked: Set[Bindable]
    ): TypedExpr[A] = {
      val seen = scala.collection.mutable.LinkedHashMap.empty[Key, Candidate]
      val always = analyze(expr, recBlocked, Set.empty, seen)
      val cands =
        seen.valuesIterator.filter(c => (c.count > 1) && always(c.id)).toList
      settle(expr, recBlocked, cands) match {
        case Nil =>
          subRegions(expr, recBlocked)
        case shared =>
          var found = Map.empty[Key, Bindable]
          def replace(e: TypedExpr[A]): TypedExpr[A] =
            rewrite(e, recBlocked, Set.empty, found) { (n, nm) =>
              Local(nm, n.getType, n.tag)
            }
          val bindings = shared.map { c =>
            val rep1 = subRegions(replace(c.rep), recBlocked)
            val nm = freshName()
            found = found.updated(c.key, nm)
            (nm, rep1)
          }
          val body = subRegions(replace(expr), recBlocked)
          TypedExpr.letAllNonRec(
            NonEmptyList.fromListUnsafe(bindings),
            body,
            expr.tag
          )
      }
    }

    // shares values inside each region nested directly in expr's region
    def subRegions(
        expr: TypedExpr[A],
        recBlocked: Set[Bindable]
    ): TypedExpr[A] = {
      def go(e: TypedExpr[A]): TypedExpr[A] = subRegions(e, recBlocked)
      def region(e: TypedExpr[A]): TypedExpr[A] = shareRegion(e, recBlocked)

      expr match {
        case g @ Generic(q, in) =>
          val in1 = go(in)
          if (in1 eq in) g else Generic(q, in1)
        case ann @ Annotation(in, tpe, qev) =>
          val in1 = go(in)
          if (in1 eq in) ann else Annotation(in1, tpe, qev)
        case lam @ AnnotatedLambda(args, body, tag) =>
          val body1 = region(body)
          if (body1 eq body) lam else AnnotatedLambda(args, body1, tag)
        case app0 @ App(fn, args, tpe, tag) =>
          val fn1 = go(fn)
          val args1 = ListUtil.mapConserveNel(args)(go)
          if ((fn1 eq fn) && (args1 eq args)) app0
          else App(fn1, args1, tpe, tag)
        case let0 @ Let(arg, rhs, in, RecursionKind.Recursive, tag) =>
          val rhs1 = preserveGroupedLoop(
            arg,
            RecursionKind.Recursive,
            rhs,
            subRegions(rhs, recBlocked + arg)
          )
          val in1 = region(in)
          if ((rhs1 eq rhs) && (in1 eq in)) let0
          else Let(arg, rhs1, in1, RecursionKind.Recursive, tag)
        case let0 @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let0)
          var changed = false
          val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
          val it = lets.iterator
          while (it.hasNext) {
            val (arg, rhs, letTag) = it.next()
            val rhs1 = go(rhs)
            if (!(rhs1 eq rhs)) changed = true
            rebuilt += ((arg, rhs1, letTag))
          }
          val tail1 = region(tail)
          if (!(tail1 eq tail)) changed = true
          if (!changed) let0
          else TypedExpr.letAllNonRecWithTags(rebuilt.result(), tail1)
        case loop0 @ Loop(args, body, tag) =>
          val args1 = ListUtil.mapConserveNel(args) { case pair @ (n, init) =>
            val init1 = go(init)
            if (init1 eq init) pair else (n, init1)
          }
          val body1 = region(body)
          if ((args1 eq args) && (body1 eq body)) loop0
          else Loop(args1, body1, tag)
        case recur0 @ Recur(args, tpe, tag) =>
          val args1 = ListUtil.mapConserveNel(args)(go)
          if (args1 eq args) recur0
          else Recur(args1, tpe, tag)
        case m @ Match(arg, branches, tag) =>
          val arg1 = go(arg)
          val branches1 = ListUtil.mapConserveNel(branches) { branch =>
            val guard1 = branch.mapGuardNodeExprScoped(region(_), region(_))
            val expr1 = region(branch.expr)
            if (guard1.eq(branch.guardNode) && (expr1 eq branch.expr)) branch
            else
              branch.copyNode(
                branch.pattern,
                guard1,
                expr1
              )(using branch.patternRegion)
          }
          if ((arg1 eq arg) && (branches1 eq branches)) m
          else Match(m.matchKind, arg1, branches1, tag)
        case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
          n
      }
    }

    // Examining and keying every suffix of a large constructor spine can
    // take quadratic work. Keep this optional pass within a small tree.
    if (te.size <= MaxShareValueSize) shareRegion(te, recName.toSet)
    else te
  }

  private val MaxShareValueSize = 512

  /** Removing a pattern can lose a type its bindings rely on: an annotation can
    * name a hidden type or instantiate a field, and a matched nullary
    * constructor gives the name its polymorphic scheme.
    */
  private def requiresPatternScope(
      scrutinee: Type,
      pat: Pattern[(PackageName, Constructor), Type]
  )(using ctx: NormCtx): Boolean =
    ctx.coerces(scrutinee, pat)

  /** The type variables that the annotations of `pat` mention and the type it
    * matches does not. Every name the pattern gives to a hidden type is one of
    * them. So is a variable already in scope that an annotation uses to pick an
    * instance, so this can be more than the pattern binds.
    */
  private def patternTypeNames(
      scrutinee: Type,
      pat: Pattern[(PackageName, Constructor), Type]
  ): Set[Type.Var.Bound] = {
    @annotation.tailrec
    def loop(
        todo: List[Pattern[(PackageName, Constructor), Type]],
        acc: List[Type]
    ): List[Type] =
      todo match {
        case Nil       => acc
        case p :: rest =>
          p match {
            case Pattern.Annotation(in, t)         => loop(in :: rest, t :: acc)
            case Pattern.Named(_, in)              => loop(in :: rest, acc)
            case Pattern.PositionalStruct(_, args) => loop(args ::: rest, acc)
            case Pattern.Union(h, t)    => loop(h :: t.toList ::: rest, acc)
            case Pattern.ListPat(parts) =>
              loop(
                parts.collect { case Pattern.ListPart.Item(in) => in } ::: rest,
                acc
              )
            case _ => loop(rest, acc)
          }
      }
    Type.freeBoundTyVars(loop(pat :: Nil, Nil)).toSet -- Type.freeBoundTyVars(
      scrutinee :: Nil
    )
  }

  private def mentions[A](
      code: TypedExpr[A],
      names: Set[Type.Var.Bound]
  ): Boolean =
    names.nonEmpty && code.freeTyVars
      .collect { case b: Type.Var.Bound => b }
      .exists(names)

  /** True when `code` mentions a type variable that `pat` may bind. Such code
    * can neither leave the scope of the pattern nor be moved into it. Code that
    * mentions none does not depend on the types the pattern changes, as long as
    * it reads none of the names the pattern binds.
    */
  private def usesPatternTypes[A](
      scrutinee: Type,
      pat: Pattern[(PackageName, Constructor), Type],
      code: List[TypedExpr[A]]
  )(using NormCtx): Boolean =
    requiresPatternScope(scrutinee, pat) && {
      val names = patternTypeNames(scrutinee, pat)
      code.exists(mentions(_, names))
    }

  private def guardUsesPatternTypes[A](
      branch: Branch[A],
      code: List[TypedExpr[A]]
  )(using NormCtx): Boolean =
    branch.guardNode.exists {
      case MatchGuard(arg, pattern, _) =>
        usesPatternTypes(arg.getType, pattern, code)
      case BoolGuard(_) => false
    }

  /** Add to `known` what the names in `annotated` stand for, where `actual`
    * shows it: against `Eval[Int]`, the `h` of `Eval[h]` is Int. None when the
    * two types differ in any other way.
    */
  private[bosatsu] def shownTypes(
      annotated: Type,
      actual: Type,
      names: Set[Type.Var.Bound],
      known: Map[Type.Var, Type]
  ): Option[Map[Type.Var, Type]] = {
    @annotation.tailrec
    def loop(
        todo: List[(Type, Type)],
        acc: Map[Type.Var, Type]
    ): Option[Map[Type.Var, Type]] =
      todo match {
        case Nil                                                    => Some(acc)
        case (Type.TyVar(b: Type.Var.Bound), a) :: rest if names(b) =>
          acc.get(b) match {
            case Some(seen) => if (seen.sameAs(a)) loop(rest, acc) else None
            case None       => loop(rest, acc.updated(b, a))
          }
        case (Type.TyApply(f, x), Type.TyApply(g, y)) :: rest =>
          loop((f, g) :: (x, y) :: rest, acc)
        case (t, a) :: rest => if (t.sameAs(a)) loop(rest, acc) else None
      }
    loop((annotated, actual) :: Nil, known)
  }

  /** What a normalization run needs from its type environment, built once per
    * normalizeAll or normalize call. TotalityCheck memoizes without locking, so
    * a context is never shared between runs.
    */
  final private class NormCtx(typeEnv: TypeEnv[Kind.Arg]) {
    // The kinds TypeValidator replays a proof with: functions and tuples
    // are built in, and the weak-prenex spelling of a function's result
    // depends on the variance in its kind.
    lazy val kindOf: Type => Option[Kind] =
      Type.kindOfOption { case const @ Type.TyConst(_) =>
        typeEnv
          .getType(const)
          .map(_.kindOf)
          .orElse(Type.builtInKinds.get(const.tpe.toDefined))
      }

    // No rewrite declines for want of a proof. Where the proof a rewrite
    // needs is not at hand, the annotation it builds has unrecorded
    // evidence. TypeValidator finds that proof again or reports that there
    // is none, which is how a rewrite that does not preserve types shows up.

    /** `expr` where a rewrite needs a term of type `tpe`. In a well typed tree
      * the two differ at most in weak-prenex spelling, possibly parameter by
      * parameter for a function.
      */
    def asType[A](expr: TypedExpr[A], tpe: Type): TypedExpr[A] =
      asType(expr, tpe, None)

    /** asType, with the proof of `expr.getType <: tpe` where the rewrite has
      * one: a function used at a wider arrow type takes arguments of more types
      * than its parameters have.
      */
    def asType[A](
        expr: TypedExpr[A],
        tpe: Type,
        proof: Option[SubtypeProof]
    ): TypedExpr[A] =
      if (tpe.sameAs(expr.getType)) expr
      else if (
        SubtypeProof.prenexEquivalent(
          expr.getType,
          tpe,
          kindOf,
          typeEnv.normalizeAliasHead
        )
      )
        Annotation(
          expr,
          tpe,
          SubtypeEvidence(
            SubtypeProof.Derivation.Rebase(tpe, SubtypeProof.Derivation.Same)
          )
        )
      else {
        val evidence = proof.orElse(
          SubtypeProof.restateArrow(
            expr.getType,
            tpe,
            kindOf,
            typeEnv.normalizeAliasHead
          )
        )
        Annotation(
          expr,
          tpe,
          evidence.fold[SubtypeEvidence](SubtypeEvidence.Unrecorded)(
            SubtypeEvidence(_)
          )
        )
      }

    /** `evidence` proves `proved <: target`, and a rewrite has left a term of
      * type `actual` where the proof's operand was. The proof for
      * `actual <: target` first restates actual as proved, which needs the two
      * to be the same type up to weak-prenex spelling. Otherwise the old proof
      * says nothing about the new operand.
      */
    def rebase(
        actual: Type,
        proved: Type,
        evidence: SubtypeEvidence
    ): SubtypeEvidence =
      if (actual == proved) evidence
      else if (
        SubtypeProof.prenexEquivalent(
          actual,
          proved,
          kindOf,
          typeEnv.normalizeAliasHead
        )
      )
        evidence.mapProof(SubtypeProof.Derivation.Rebase(proved, _))
      else SubtypeEvidence.Unrecorded

    def same(a: Type, b: Type): Boolean =
      a.sameAs(b) || SubtypeProof.prenexEquivalent(
        a,
        b,
        kindOf,
        typeEnv.normalizeAliasHead
      )

    /** `expr` used at `tpe`, with the proof that this only widens its type. The
      * proof is one that chooses witnesses alone (SubtypeProof.exactInScope),
      * which is what a pattern annotation that picks an instance of a
      * polymorphic value needs. None when the types are not related that way.
      */
    def widened[A](expr: TypedExpr[A], tpe: Type): Option[TypedExpr[A]] =
      if (same(expr.getType, tpe)) Some(asType(expr, tpe))
      else
        SubtypeProof.exactInScope(expr.getType, tpe).map { proof =>
          Annotation(expr, tpe, SubtypeEvidence(proof))
        }

    /** The type a name for a matched nullary constructor has. */
    def constructorScheme(pack: PackageName, cons: Constructor): Option[Type] =
      typeEnv.getValue(pack, cons)

    def coerces(
        scrutinee: Type,
        pat: Pattern[(PackageName, Constructor), Type]
    ): Boolean =
      PatternProof.coerces(
        scrutinee,
        pat,
        typeEnv.typeConstructors.get,
        kindOf,
        typeEnv.normalizeAliasHead
      )

    lazy val totality: TotalityCheck = TotalityCheck(typeEnv)
  }

  // A polymorphic grouped loop has to reach erasure with all the groups
  // intact. For example, floating a match on an earlier argument out of
  // the final lambda can leave a recursive call that needs a stack frame.
  // Eliminating recursion altogether is always fine.
  private def losesGroupedLoop[A](
      name: Bindable,
      rec: RecursionKind,
      original: TypedExpr[A],
      candidate: TypedExpr[A]
  ): Boolean =
    rec.isRecursive && !(original eq candidate) && !candidate.notFree(name) &&
      TypedExprLoopRecurLowering.erasedGroupedLoop(name, original).exists {
        before =>
          // An all-tail plan must stay all-tail for the source loop guarantee.
          // A mixed definition can keep its remaining calls or eliminate them.
          TypedExprLoopRecurLowering.erasedGroupedLoop(name, candidate).forall {
            after =>
              !before.needsSelf && after.needsSelf
          }
      }

  private def preserveGroupedLoop[A](
      name: Bindable,
      rec: RecursionKind,
      original: TypedExpr[A],
      candidate: TypedExpr[A]
  ): TypedExpr[A] =
    if (losesGroupedLoop(name, rec, original, candidate)) original
    else candidate

  def normalizeAll[A: Eq, V](
      pack: PackageName,
      lets: List[(Bindable, RecursionKind, TypedExpr[A])],
      typeEnv: TypeEnv[V]
  )(implicit
      ev: V <:< Kind.Arg
  ): List[(Bindable, RecursionKind, TypedExpr[A])] = {
    given NormCtx = NormCtx(ev.substituteCo[TypeEnv](typeEnv))

    @annotation.tailrec
    def loop(
        scope: Scope[A],
        lets: List[(Bindable, RecursionKind, TypedExpr[A])],
        acc: List[(Bindable, RecursionKind, TypedExpr[A])]
    ): List[(Bindable, RecursionKind, TypedExpr[A])] =
      lets match {
        case Nil               => acc.reverse
        case (b, r, t) :: tail =>
          // if we have a recursive value it shadows the scope
          val (optName, s0) = nameScope(b, r, scope)
          val normTE0 = normalize1(optName, t, s0).get
          val candidate = unshadowInlineBinders(
            shareImmutableValues(normTE0, optName),
            Set.empty
          )
          val normTE = preserveGroupedLoop(b, r, t, candidate)
          val rec1 =
            if (
              r.isRecursive && (SelfCallKind(b, normTE) == SelfCallKind.NoCall)
            )
              RecursionKind.NonRecursive
            else r
          // built from s0 so opaque ids keep increasing (see ScopeBinding)
          val scope1 = s0.updatedGlobal(pack, b, (rec1, normTE, s0))
          loop(scope1, tail, (b, rec1, normTE) :: acc)
      }

    loop(emptyScope, lets, Nil)
  }

  def normalizeProgram[A, V](
      p: PackageName,
      fullTypeEnv: TypeEnv[V],
      prog: Program[TypeEnv[V], TypedExpr[Declaration], A]
  )(implicit
      ev: V <:< Kind.Arg
  ): Program[TypeEnv[V], TypedExpr[Declaration], A] = {
    val Program(typeEnv, lets, extDefs, stmts) = prog
    val normalLets = normalizeAll(p, lets, fullTypeEnv)
    Program(typeEnv, normalLets, extDefs, stmts)
  }

  // if you have made one step of progress, use this to recurse
  // so we don't throw away if we don't progress more
  private def normalize1[A: Eq](
      namerec: Option[Bindable],
      te: TypedExpr[A],
      scope: Scope[A]
  )(using NormCtx): Some[TypedExpr[A]] =
    normalizeLetOpt(namerec, te, scope) match {
      case None        => Some(te)
      case s @ Some(_) => s
    }

  // unshadowInlineBranch up to the body: rename the pattern and guard
  // pattern names that clash, and unshadow the guard. Returns the renamed
  // branch, its new guard node, and the names its body must avoid.
  private def unshadowInlineBranchHead[A](
      branch: Branch[A],
      avoid: Set[Bindable]
  ): (Branch[A], Option[TypedExpr.BranchGuard[A]], Set[Bindable]) = {
    def freshRenames(
        clashes: List[Bindable],
        avoidSet: Set[Bindable]
    ): Map[Bindable, Bindable] = {
      val fresh = Identifier.Bindable.freshSyntheticIterator(avoidSet)
      clashes.iterator.map(oldArg => oldArg -> fresh.next()).toMap
    }

    val outerClashes = branch.pattern.names.filter(avoid)
    val branch1 =
      if (outerClashes.isEmpty) branch
      else {
        val branchFree =
          TypedExpr.freeVarsSet(branch.expr :: branch.guardExprIterator.toList)
        TypedExpr.renameBranchPatternNames(
          branch,
          freshRenames(
            outerClashes,
            avoid ++ branchFree ++ branch.pattern.names.toSet ++ branch.guardBindings.toSet
          )
        )
      }

    val outerAvoid = avoid ++ branch1.pattern.names.toSet
    val branch2 =
      branch1.guardNode match {
        case Some(guard @ TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
          val innerClashes = pattern.names.filter(outerAvoid)
          if (innerClashes.isEmpty) branch1
          else {
            val renamedFree =
              TypedExpr.freeVarsSet(
                branch1.expr :: branch1.guardExprIterator.toList
              )
            val argRenames =
              freshRenames(
                innerClashes,
                outerAvoid ++ branch1.pattern.names.toSet ++ renamedFree
              )
            val expr1 = TypedExpr.substituteAll(argRenames, branch1.expr)
            val guardOpt1 =
              guardOpt.map(TypedExpr.substituteAll(argRenames, _))
            val pattern1 = pattern.substitute(argRenames)
            val guard1 =
              TypedExpr.MatchGuard(argExpr, pattern1, guardOpt1)(using
                guard.patternRegion
              )
            branch1.copyNode(branch1.pattern, Some(guard1), expr1)(using
              branch1.patternRegion
            )
          }
        case _ =>
          branch1
      }

    val bodyAvoid = outerAvoid ++ branch2.guardBindings.toSet
    val guard1 = branch2.mapGuardNodeExprScoped(
      unshadowInlineBinders(_, outerAvoid),
      unshadowInlineBinders(_, bodyAvoid)
    )
    (branch2, guard1, bodyAvoid)
  }

  // the branch from unshadowInlineBranchHead's results and the new body
  private def unshadowInlineBranchWith[A](
      branch: Branch[A],
      branch2: Branch[A],
      guard1: Option[TypedExpr.BranchGuard[A]],
      expr1: TypedExpr[A]
  ): Branch[A] =
    if (
      (branch2.pattern == branch.pattern) &&
      (guard1 eq branch.guardNode) &&
      (expr1 eq branch.expr)
    ) branch
    else
      branch2.copyNode(branch2.pattern, guard1, expr1)(using
        branch2.patternRegion
      )

  private def unshadowInlineBranch[A](
      branch: Branch[A],
      avoid: Set[Bindable]
  ): Branch[A] = {
    val (branch2, guard1, bodyAvoid) = unshadowInlineBranchHead(branch, avoid)
    unshadowInlineBranchWith(
      branch,
      branch2,
      guard1,
      unshadowInlineBinders(branch2.expr, bodyAvoid)
    )
  }

  // unshadowInlineBinders of a match. An if/elif chain normalizes to matches
  // nested in last branches as deep as it has branches (see
  // TypedExpr.lastBranchMatches), so this goes down through last branch
  // bodies in a loop, and rebuilds the matches on the way back out.
  private def unshadowInlineMatch[A](
      m: Match[A],
      avoid: Set[Bindable]
  ): TypedExpr[A] = {
    // a match, the names it avoids, and its last branch up to the body
    final case class Outer(
        m: Match[A],
        avoid: Set[Bindable],
        lastHead: Branch[A],
        lastGuard: Option[TypedExpr.BranchGuard[A]]
    )

    @annotation.tailrec
    def down(
        m: Match[A],
        avoid: Set[Bindable],
        outers: List[Outer]
    ): (TypedExpr[A], List[Outer]) = {
      val (lastHead, lastGuard, bodyAvoid) =
        unshadowInlineBranchHead(m.branches.last, avoid)
      val outers1 = Outer(m, avoid, lastHead, lastGuard) :: outers
      lastHead.expr match {
        case next @ Match(_, _, _) =>
          down(next, bodyAvoid, outers1)
        case body =>
          (unshadowInlineBinders(body, bodyAvoid), outers1)
      }
    }

    val (innerBody, outers) = down(m, avoid, Nil)
    outers.foldLeft(innerBody) { (lastBody1, outer) =>
      val m = outer.m
      val arg1 = unshadowInlineBinders(m.arg, outer.avoid)
      val init = m.branches.init
      val init1 = init.mapConserve(unshadowInlineBranch(_, outer.avoid))
      val last = m.branches.last
      val last1 =
        unshadowInlineBranchWith(
          last,
          outer.lastHead,
          outer.lastGuard,
          lastBody1
        )
      val branches1 =
        if ((init1 eq init) && (last1 eq last)) m.branches
        else NonEmptyList.ofInitLast(init1, last1)
      if ((arg1 eq m.arg) && (branches1 eq m.branches)) m
      else Match(m.matchKind, arg1, branches1, m.tag)
    }
  }

  // After inlining we can splice a whole subtree under a lexical scope that
  // already uses some of the same names. The node-local `unshadow` helpers only
  // rename binders owned by one node; this walk recursively unshadows every
  // conflicting binder in the inlined subtree.
  private def unshadowInlineBinders[A](
      te: TypedExpr[A],
      avoid: Set[Bindable]
  ): TypedExpr[A] =
    te match {
      case g @ Generic(q, in) =>
        val in1 = unshadowInlineBinders(in, avoid)
        if (in1 eq in) g else Generic(q, in1)
      case a @ Annotation(in, tpe, qev) =>
        val in1 = unshadowInlineBinders(in, avoid)
        if (in1 eq in) a else Annotation(in1, tpe, qev)
      case lam @ AnnotatedLambda(_, _, _) =>
        unshadowInlineLambda(lam, avoid)
      case app @ App(_, _, _, _) =>
        TypedExpr.mapAppChildren(app)(unshadowInlineBinders(_, avoid))
      case let @ Let(_, _, _, RecursionKind.NonRecursive, tag) =>
        val let1 = let.unshadowResult(avoid)
        val expr1 = unshadowInlineBinders(let1.expr, avoid)
        val in1 = unshadowInlineBinders(let1.in, avoid + let1.arg)
        if ((expr1 eq let1.expr) && (in1 eq let1.in)) let1
        else Let(let1.arg, expr1, in1, RecursionKind.NonRecursive, tag)
      case let @ Let(_, _, _, RecursionKind.Recursive, tag) =>
        val let1 = let.unshadowBoth(avoid)
        val avoid1 = avoid + let1.arg
        val expr1 = unshadowInlineBinders(let1.expr, avoid1)
        val in1 = unshadowInlineBinders(let1.in, avoid1)
        if ((expr1 eq let1.expr) && (in1 eq let1.in)) let1
        else Let(let1.arg, expr1, in1, RecursionKind.Recursive, tag)
      case lp @ Loop(_, body, tag) =>
        val lp1 = lp.unshadowBody(avoid)
        val args1 =
          ListUtil.mapConserveNel(lp1.args) { case (name, expr) =>
            (name, unshadowInlineBinders(expr, avoid))
          }
        val avoid1 = avoid ++ lp1.args.iterator.map(_._1)
        val body1 = unshadowInlineBinders(lp1.body, avoid1)
        if ((args1 eq lp1.args) && (body1 eq lp1.body)) lp1
        else Loop(args1, body1, tag)
      case recur @ Recur(args, tpe, tag) =>
        val args1 =
          ListUtil.mapConserveNel(args)(unshadowInlineBinders(_, avoid))
        if (args1 eq args) recur else Recur(args1, tpe, tag)
      case m @ Match(_, _, _) =>
        unshadowInlineMatch(m, avoid)
      case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
        n
    }

  private def unshadowInlineLambda[A](
      lam: AnnotatedLambda[A],
      avoid: Set[Bindable]
  ): AnnotatedLambda[A] = {
    val lam1 = lam.unshadow(avoid)
    val avoid1 = avoid ++ lam1.args.iterator.map(_._1)
    val body1 = unshadowInlineBinders(lam1.expr, avoid1)
    if (body1 eq lam1.expr) lam1
    else AnnotatedLambda(lam1.args, body1, lam1.tag)
  }

  /** The proofs a call needs once its arguments are bound in the body of the
    * function it calls: for each argument that it has the parameter's type, and
    * for the body that it has the type of the call (see
    * SubtypeProof.callProofs).
    */
  private type CallProofs = (List[SubtypeProof], SubtypeProof)

  /** The proofs for a call of `callee`, where it is a function used at a wider
    * arrow type: the proofs on its annotations, taken apart. None where it has
    * no annotation, or one whose proof is not about the arrow's parts.
    */
  private def calleeCallProofs[A](callee: TypedExpr[A]): Option[CallProofs] =
    callee match {
      // The callee is normalized, so two annotations in a row have become
      // one (see the Annotation case of normalize1), and the one here goes
      // from the type of the definition to the type of this use.
      case Annotation(inner, _, SubtypeEvidence.Proved(p)) =>
        SubtypeProof.callProofs(p, inner.getType)
      case _ => None
    }

  private def appLambda[A](
      f1: AnnotatedLambda[A],
      args: NonEmptyList[TypedExpr[A]],
      tpe: Type,
      tag: A,
      proofs: Option[CallProofs]
  )(using ctx: NormCtx): Option[TypedExpr[A]] = {
    val AnnotatedLambda(lamArgs, expr, _) =
      unshadowInlineLambda(f1, TypedExpr.freeVarsSet(args.toList))
    // Now that we certainly don't shadow we can convert this:
    // ((y1, y2, ..., yn) -> z)(x1, x2, ..., xn) = let y1 = x1 in let y2 = x2 in ... z
    if (lamArgs.length != args.length) None
    else {
      val argProofs = proofs.map(_._1).filter(_.lengthCompare(args.length) == 0)
      val lets =
        lamArgs.zip(args).zipWithIndex.map { case (((n, ltpe), arg), idx) =>
          n -> ctx.asType(arg, ltpe, argProofs.map(_(idx)))
        }
      Some(
        TypedExpr.letAllNonRec(
          lets,
          ctx.asType(expr, tpe, proofs.map(_._2)),
          tag
        )
      )
    }
  }

  private def boolConst[A](te: TypedExpr[A]): Option[Boolean] =
    te match {
      case Generic(_, in) =>
        boolConst(in)
      case Annotation(in, _, _) =>
        boolConst(in)
      case Global(
            PackageName.PredefName,
            Identifier.Constructor(PredefNames.True.asString),
            _,
            _
          ) =>
        Some(true)
      case Global(
            PackageName.PredefName,
            Identifier.Constructor(PredefNames.False.asString),
            _,
            _
          ) =>
        Some(false)
      case _ =>
        None
    }

  private val TruePattern: Pattern[(PackageName, Constructor), Type] =
    Pattern.PositionalStruct((PackageName.PredefName, PredefNames.True), Nil)
  private val FalsePattern: Pattern[(PackageName, Constructor), Type] =
    Pattern.PositionalStruct((PackageName.PredefName, PredefNames.False), Nil)

  // if cond then thenCase else elseCase, as a match, or None when that is
  // just cond
  private def ifThenElseMatch[A](
      cond: TypedExpr[A],
      thenCase: TypedExpr[A],
      elseCase: TypedExpr[A]
  ): Option[Match[A]] =
    (boolConst(thenCase), boolConst(elseCase)) match {
      case (Some(true), Some(false)) =>
        None
      case _ =>
        Some(
          Match(
            cond,
            NonEmptyList.of(
              Branch(TruePattern, None, thenCase)(using Region.empty),
              Branch(FalsePattern, None, elseCase)(using Region.empty)
            ),
            cond.tag
          )
        )
    }

  private def flattenBoolMatchArg[A](
      arg: TypedExpr[A],
      branches: NonEmptyList[Branch[A]],
      tag: A
  )(using ctx: NormCtx): Option[TypedExpr[A]] = {
    val totalityCheck = ctx.totality

    def asBoolSelector(
        bs: NonEmptyList[Branch[A]]
    ): Option[(TypedExpr[A], TypedExpr[A])] =
      bs match {
        case NonEmptyList(
              Branch.Unguarded(TruePattern, ifTrue),
              Branch.Unguarded(falseOrTop, ifFalse) :: Nil
            )
            if (falseOrTop == FalsePattern) ||
              (totalityCheck.isWildLike(falseOrTop) && !usesPatternTypes(
                arg.getType,
                falseOrTop,
                ifFalse :: Nil
              )) =>
          Some((ifTrue, ifFalse))
        case NonEmptyList(
              Branch.Unguarded(FalsePattern, ifFalse),
              Branch.Unguarded(trueOrTop, ifTrue) :: Nil
            )
            if (trueOrTop == TruePattern) ||
              (totalityCheck.isWildLike(trueOrTop) && !usesPatternTypes(
                arg.getType,
                trueOrTop,
                ifTrue :: Nil
              )) =>
          Some((ifTrue, ifFalse))
        case _ =>
          None
      }

    (stripTypeWrappers(arg), asBoolSelector(branches)) match {
      case (
            inner @ Match(innerArg, innerBranches, _),
            Some((ifTrue, ifFalse))
          ) =>
        // ifTrue and ifFalse move under each inner branch's pattern and guard
        // pattern, so none of their names may be free in the one that moves
        // there: in `match (match a: case x: False): ...` an outer x would
        // read the pattern's x.
        lazy val trueFree = ifTrue.freeVarsDup.toSet
        lazy val falseFree = ifFalse.freeVarsDup.toSet
        innerBranches
          .traverse { inner =>
            boolConst(inner.expr).flatMap { cond =>
              val selected = if (cond) ifTrue else ifFalse
              if (selected eq inner.expr) Some(inner)
              else {
                val selectedFree = if (cond) trueFree else falseFree
                // `selected` moves under the pattern, and under its guard's
                if (
                  inner.allBindings.exists(selectedFree) ||
                  usesPatternTypes(
                    innerArg.getType,
                    inner.pattern,
                    selected :: Nil
                  ) ||
                  guardUsesPatternTypes(inner, selected :: Nil)
                ) None
                else
                  Some(
                    inner.copyNode(inner.pattern, inner.guardNode, selected)(
                      using inner.patternRegion
                    )
                  )
              }
            }
          }
          .map { mapped =>
            Match(inner.matchKind, innerArg, mapped, tag)
          }
      case _ =>
        None
    }
  }

  @annotation.tailrec
  private def stripTypeWrappers[A](te: TypedExpr[A]): TypedExpr[A] =
    te match {
      case Generic(_, in)       => stripTypeWrappers(in)
      case Annotation(in, _, _) => stripTypeWrappers(in)
      case _                    => te
    }

  private def isSameLocalRef[A](expected: Bindable, te: TypedExpr[A]): Boolean =
    isSameLocalRef(expected, te, expectedVisible = true)

  private def isSameLocalRef[A](
      expected: Bindable,
      te: TypedExpr[A],
      expectedVisible: Boolean
  ): Boolean =
    if (!expectedVisible) false
    else
      stripTypeWrappers(te) match {
        case Local(n, _, _) => n == expected
        case _              => false
      }

  private def combineInvariantFlags(
      left: Option[Vector[Boolean]],
      right: Option[Vector[Boolean]]
  ): Option[Vector[Boolean]] =
    (left, right) match {
      case (None, r)          => r
      case (l, None)          => l
      case (Some(l), Some(r)) =>
        val merged =
          if (l.length == r.length) {
            l.iterator
              .zip(r.iterator)
              .map { case (lb, rb) => lb && rb }
              .toVector
          } else {
            // Defensive fallback: typed programs should never mismatch arities.
            Vector.fill(l.length max r.length)(false)
          }
        Some(merged)
    }

  // Return conjunction flags for outer recur arguments:
  // flag(i) is true iff every outer recur passes the i-th loop binder unchanged.
  private def outerRecurInvariantFlags[A](
      te: TypedExpr[A],
      loopNames: Vector[Bindable],
      inNestedLoop: Boolean
  ): Option[Vector[Boolean]] =
    outerRecurInvariantFlags(
      te,
      loopNames,
      inNestedLoop,
      shadowedLoopNames = Set.empty
    )

  private def outerRecurInvariantFlags[A](
      te: TypedExpr[A],
      loopNames: Vector[Bindable],
      inNestedLoop: Boolean,
      shadowedLoopNames: Set[Bindable]
  ): Option[Vector[Boolean]] = {
    val loopNameSet = loopNames.toSet

    def addShadowed(
        shadowed: Set[Bindable],
        bound: Iterable[Bindable]
    ): Set[Bindable] =
      bound.iterator.foldLeft(shadowed) { (acc, name) =>
        if (loopNameSet(name)) acc + name else acc
      }

    te match {
      case Generic(_, in) =>
        outerRecurInvariantFlags(
          in,
          loopNames,
          inNestedLoop,
          shadowedLoopNames
        )
      case Annotation(in, _, _) =>
        outerRecurInvariantFlags(
          in,
          loopNames,
          inNestedLoop,
          shadowedLoopNames
        )
      case AnnotatedLambda(args, in, _) =>
        outerRecurInvariantFlags(
          in,
          loopNames,
          inNestedLoop,
          addShadowed(shadowedLoopNames, args.toList.map(_._1))
        )
      case app @ App(_, _, _, _) =>
        TypedExpr.foldAppChildren(app, Option.empty[Vector[Boolean]]) {
          (acc, child) =>
            combineInvariantFlags(
              acc,
              outerRecurInvariantFlags(
                child,
                loopNames,
                inNestedLoop,
                shadowedLoopNames
              )
            )
        }
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        val (fromLets, shadowedTail) =
          lets.foldLeft(
            (Option.empty[Vector[Boolean]], shadowedLoopNames)
          ) { case ((acc, shadowed), (name, rhs, _)) =>
            combineInvariantFlags(
              acc,
              outerRecurInvariantFlags(rhs, loopNames, inNestedLoop, shadowed)
            ) -> addShadowed(shadowed, name :: Nil)
          }
        combineInvariantFlags(
          fromLets,
          outerRecurInvariantFlags(
            tail,
            loopNames,
            inNestedLoop,
            shadowedTail
          )
        )
      case Let(arg, expr, in, _, _) =>
        val shadowedIn = addShadowed(shadowedLoopNames, arg :: Nil)
        combineInvariantFlags(
          outerRecurInvariantFlags(
            expr,
            loopNames,
            inNestedLoop,
            shadowedIn
          ),
          outerRecurInvariantFlags(
            in,
            loopNames,
            inNestedLoop,
            shadowedIn
          )
        )
      case Loop(loopArgs, loopBody, _) =>
        val initFlags =
          loopArgs.toList.foldLeft(Option.empty[Vector[Boolean]]) {
            case (acc, (_, initExpr)) =>
              combineInvariantFlags(
                acc,
                outerRecurInvariantFlags(
                  initExpr,
                  loopNames,
                  inNestedLoop,
                  shadowedLoopNames
                )
              )
          }
        combineInvariantFlags(
          initFlags,
          outerRecurInvariantFlags(
            loopBody,
            loopNames,
            inNestedLoop = true,
            addShadowed(shadowedLoopNames, loopArgs.toList.map(_._1))
          )
        )
      case Recur(args, _, _) if !inNestedLoop =>
        if (args.length == loopNames.length) {
          Some(
            args.iterator
              .zip(loopNames.iterator)
              .map { case (arg, expected) =>
                isSameLocalRef(
                  expected,
                  arg,
                  expectedVisible = !shadowedLoopNames(expected)
                )
              }
              .toVector
          )
        } else {
          // Defensive fallback: typed programs should never mismatch arities.
          Some(Vector.fill(loopNames.length)(false))
        }
      case Recur(_, _, _) =>
        None
      case Match(arg, branches, _) =>
        combineInvariantFlags(
          outerRecurInvariantFlags(
            arg,
            loopNames,
            inNestedLoop,
            shadowedLoopNames
          ),
          branches.toList.foldLeft(Option.empty[Vector[Boolean]]) {
            case (acc, branch) =>
              val outerShadowed =
                addShadowed(shadowedLoopNames, branch.pattern.names)
              val innerShadowed =
                addShadowed(outerShadowed, branch.guardBindings)
              val guardFlags =
                branch.foldGuardExprScoped(Option.empty[Vector[Boolean]])(
                  (guardAcc, guardExpr) =>
                    combineInvariantFlags(
                      guardAcc,
                      outerRecurInvariantFlags(
                        guardExpr,
                        loopNames,
                        inNestedLoop,
                        outerShadowed
                      )
                    ),
                  (guardAcc, guardExpr) =>
                    combineInvariantFlags(
                      guardAcc,
                      outerRecurInvariantFlags(
                        guardExpr,
                        loopNames,
                        inNestedLoop,
                        innerShadowed
                      )
                    )
                )
              val bodyFlags =
                outerRecurInvariantFlags(
                  branch.expr,
                  loopNames,
                  inNestedLoop,
                  innerShadowed
                )
              combineInvariantFlags(
                acc,
                combineInvariantFlags(guardFlags, bodyFlags)
              )
          }
        )
      case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
        None
    }
  }

  // Rewrite outer recur nodes by dropping fixed argument positions.
  // Nested loop bodies are excluded so inner recur nodes keep their own arity.
  private def dropOuterRecurArgs[A](
      te: TypedExpr[A],
      dropPositions: Vector[Boolean],
      inNestedLoop: Boolean
  ): TypedExpr[A] =
    te match {
      case g @ Generic(q, in) =>
        val in1 = dropOuterRecurArgs(in, dropPositions, inNestedLoop)
        if (in1 eq in) g else Generic(q, in1)
      case a @ Annotation(in, tpe, qev) =>
        val in1 = dropOuterRecurArgs(in, dropPositions, inNestedLoop)
        if (in1 eq in) a else Annotation(in1, tpe, qev)
      case lam @ AnnotatedLambda(args, body, tag) =>
        val body1 = dropOuterRecurArgs(body, dropPositions, inNestedLoop)
        if (body1 eq body) lam
        else AnnotatedLambda(args, body1, tag)
      case app @ App(_, _, _, _) =>
        TypedExpr.mapAppChildren(app)(
          dropOuterRecurArgs(_, dropPositions, inNestedLoop)
        )
      case let @ Let(arg, expr, in, RecursionKind.Recursive, tag) =>
        val expr1 = dropOuterRecurArgs(expr, dropPositions, inNestedLoop)
        val in1 = dropOuterRecurArgs(in, dropPositions, inNestedLoop)
        if ((expr1 eq expr) && (in1 eq in)) let
        else Let(arg, expr1, in1, RecursionKind.Recursive, tag)
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        var changed = false
        val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
        val it = lets.iterator
        while (it.hasNext) {
          val (n, rhs, letTag) = it.next()
          val rhs1 = dropOuterRecurArgs(rhs, dropPositions, inNestedLoop)
          if (!(rhs1 eq rhs)) changed = true
          rebuilt += ((n, rhs1, letTag))
        }
        val tail1 = dropOuterRecurArgs(tail, dropPositions, inNestedLoop)
        if (!(tail1 eq tail)) changed = true
        if (!changed) let
        else TypedExpr.letAllNonRecWithTags(rebuilt.result(), tail1)
      case lp @ Loop(args, body, tag) =>
        val args1 = ListUtil.mapConserveNel(args) { case (n, initExpr) =>
          (n, dropOuterRecurArgs(initExpr, dropPositions, inNestedLoop))
        }
        val body1 = dropOuterRecurArgs(body, dropPositions, inNestedLoop = true)
        if ((args1 eq args) && (body1 eq body)) lp
        else Loop(args1, body1, tag)
      case recur @ Recur(args, tpe, tag) =>
        val args1 = ListUtil.mapConserveNel(args) { arg =>
          dropOuterRecurArgs(arg, dropPositions, inNestedLoop)
        }
        if (inNestedLoop) {
          if (args1 eq args) recur
          else Recur(args1, tpe, tag)
        } else if (args1.length == dropPositions.length) {
          val kept = args1.toList.iterator
            .zip(dropPositions.iterator)
            .collect { case (arg, false) => arg }
            .toList
          val args2 = NonEmptyList.fromListUnsafe(kept)
          if ((args1 eq args) && !dropPositions.contains(true)) recur
          else Recur(args2, tpe, tag)
        } else {
          // Defensive fallback: typed programs should never mismatch arities.
          recur
        }
      case m @ Match(arg, branches, tag) =>
        val arg1 = dropOuterRecurArgs(arg, dropPositions, inNestedLoop)
        val branches1 = ListUtil.mapConserveNel(branches) { branch =>
          val guard1 = branch.mapGuardNodeExpr(
            dropOuterRecurArgs(_, dropPositions, inNestedLoop)
          )
          val branchExpr1 =
            dropOuterRecurArgs(branch.expr, dropPositions, inNestedLoop)
          if (guard1.eq(branch.guardNode) && (branchExpr1 eq branch.expr))
            branch
          else
            branch.copyNode(
              branch.pattern,
              guard1,
              branchExpr1
            )(using branch.patternRegion)
        }
        if ((arg1 eq arg) && (branches1 eq branches)) m
        else Match(m.matchKind, arg1, branches1, tag)
      case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
        n
    }

  private def freeLocalTypes[A](te: TypedExpr[A]): Map[Bindable, Type] = {
    def addType(
        acc: Map[Bindable, Type],
        name: Bindable,
        tpe: Type
    ): Map[Bindable, Type] =
      acc.get(name) match {
        case Some(_) => acc
        case None    => acc.updated(name, tpe)
      }

    def loop(
        expr: TypedExpr[A],
        bound: Set[Bindable],
        acc: Map[Bindable, Type]
    ): Map[Bindable, Type] =
      expr match {
        case Generic(_, in) =>
          loop(in, bound, acc)
        case Annotation(in, _, _) =>
          loop(in, bound, acc)
        case AnnotatedLambda(args, body, _) =>
          loop(body, bound ++ args.iterator.map(_._1), acc)
        case app @ App(_, _, _, _) =>
          TypedExpr.foldAppChildren(app, acc) { (acc0, child) =>
            loop(child, bound, acc0)
          }
        case Let(arg, expr, in, RecursionKind.Recursive, _) =>
          val acc1 = loop(expr, bound + arg, acc)
          loop(in, bound + arg, acc1)
        case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          var bound1 = bound
          var acc1 = acc
          val it = lets.iterator
          while (it.hasNext) {
            val (n, rhs, _) = it.next()
            acc1 = loop(rhs, bound1, acc1)
            bound1 = bound1 + n
          }
          loop(tail, bound1, acc1)
        case Loop(args, body, _) =>
          val acc1 = args.toList.foldLeft(acc) { case (acc0, (_, initExpr)) =>
            loop(initExpr, bound, acc0)
          }
          loop(body, bound ++ args.iterator.map(_._1), acc1)
        case Recur(args, _, _) =>
          args.foldLeft(acc)((acc0, a) => loop(a, bound, acc0))
        case Match(arg, branches, _) =>
          var acc1 = loop(arg, bound, acc)
          branches.toList.foreach { branch =>
            val outerBound = bound ++ branch.pattern.names
            branch.guardNode match {
              case Some(TypedExpr.BoolGuard(guardExpr)) =>
                acc1 = loop(guardExpr, outerBound, acc1)
                acc1 = loop(branch.expr, outerBound, acc1)
              case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
                val bodyBound = outerBound ++ pattern.names
                acc1 = loop(argExpr, outerBound, acc1)
                guardOpt.foreach { innerGuard =>
                  acc1 = loop(innerGuard, bodyBound, acc1)
                }
                acc1 = loop(branch.expr, bodyBound, acc1)
              case None =>
                acc1 = loop(branch.expr, outerBound, acc1)
            }
          }
          acc1
        case Local(n, tpe, _) =>
          if (bound(n)) acc
          else addType(acc, n, tpe)
        case Global(_, _, _, _) | Literal(_, _, _) =>
          acc
      }

    loop(te, Set.empty, Map.empty)
  }

  private def prependCallArgTypesRho(
      fnType: Type.Rho,
      extraArgTypes: List[Type]
  ): Type.Rho =
    fnType match {
      case Type.Fun(args, res) =>
        Type.Fun(args.prependList(extraArgTypes), res)
      case _ =>
        fnType
    }

  private[bosatsu] def prependCallArgTypes(
      fnType: Type,
      extraArgTypes: List[Type]
  ): Type =
    if (extraArgTypes.isEmpty) fnType
    else
      fnType match {
        case Type.ForAll(vars, in) =>
          Type.ForAll(
            vars,
            prependCallArgTypesRho(in, extraArgTypes)
          )
        case rho: Type.Rho =>
          prependCallArgTypesRho(rho, extraArgTypes)
      }

  /** True when prependCallArgTypes gives `fnType` the new parameters. */
  private def takesCallArgs(fnType: Type): Boolean =
    fnType match {
      case Type.ForAll(_, Type.Fun(_, _)) | Type.Fun(_, _) => true
      case _                                               => false
    }

  /** From a proof of `a <: b`, the proof of the same judgment once
    * prependCallArgTypes has given both arrows the same new parameters.
    *
    * Every rule applies where it did. A rule that states a type (the middle of
    * Trans, the source of Rebase) states it with the new parameters. A path
    * into an arrow counts its arguments from the last (see
    * Type.covariantForall), so the new parameters, in front, leave it
    * unchanged. An Apply proof is unchanged too: it compares the arrows
    * argument by argument, and the new parameters are below its innermost
    * prefix, where the two sides are the same type.
    */
  private[bosatsu] def prependCallArgProof(
      proof: SubtypeProof,
      extraArgTypes: List[Type]
  ): SubtypeProof = {
    import SubtypeProof.Derivation._
    val extra = extraArgTypes.length
    def withArgs(t: Type): Type = prependCallArgTypes(t, extraArgTypes)

    def loop(p: SubtypeProof): Eval[SubtypeProof] = Eval.defer {
      p match {
        case Same | Apply(_, _) => Eval.now(p)
        // the path counts from the last argument: the new ones don't move it
        case LiftForall(path, b) => loop(b).map(LiftForall(path, _))
        case ForallLeft(ws, b)   => loop(b).map(ForallLeft(ws, _))
        case ExistsRight(ws, b)  => loop(b).map(ExistsRight(ws, _))
        case ForallRight(ns, b)  => loop(b).map(ForallRight(ns, _))
        case ExistsLeft(ns, b)   => loop(b).map(ExistsLeft(ns, _))
        case Rebase(source, b)   => loop(b).map(Rebase(withArgs(source), _))
        case Trans(middle, f, s) =>
          (loop(f), loop(s)).mapN(Trans(withArgs(middle), _, _))
      }
    }

    if (extra == 0) proof else loop(proof).value
  }

  private def retagDirectCallRef[A](
      te: TypedExpr[A],
      extraArgTypes: List[Type]
  ): TypedExpr[A] =
    te match {
      case l @ Local(n, tpe, tag) =>
        val tpe1 = prependCallArgTypes(tpe, extraArgTypes)
        if (tpe1 == tpe) l else Local(n, tpe1, tag)
      case g @ Generic(q, in) =>
        val in1 = retagDirectCallRef(in, extraArgTypes)
        if (in1 eq in) g else Generic(q, in1)
      case Annotation(in, tpe, ev) =>
        // The callee is used at an instance of its type, and the instance
        // gets the same new parameters (see retaggable in hasEscapingFnRef).
        // A direct call is at an arrow and there is at least one new
        // parameter, so the type always changes.
        Annotation(
          retagDirectCallRef(in, extraArgTypes),
          prependCallArgTypes(tpe, extraArgTypes),
          ev.mapProof(prependCallArgProof(_, extraArgTypes))
        )
      case other =>
        // This rewrite only visits a named function under its Generics and
        // Annotations.
        other
    }

  // Return true when fnName appears in a non-direct-call position.
  // Direct calls are applications where the function expression resolves to fnName.
  private def hasEscapingFnRef[A](
      te: TypedExpr[A],
      fnName: Bindable,
      fnVisible: Boolean
  ): Boolean =
    te match {
      case Generic(_, in) =>
        hasEscapingFnRef(in, fnName, fnVisible)
      case Annotation(in, _, _) =>
        hasEscapingFnRef(in, fnName, fnVisible)
      case AnnotatedLambda(args, body, _) =>
        val fnVisibleBody = fnVisible && !args.exists(_._1 == fnName)
        hasEscapingFnRef(body, fnName, fnVisibleBody)
      case app @ App(fn, args, _, _) =>
        def escapes(child: TypedExpr[A]): Boolean =
          hasEscapingFnRef(child, fnName, fnVisible)
        def retaggable(callee: TypedExpr[A]): Boolean =
          callee match {
            // an annotation that is not at an arrow cannot take the new
            // parameters, so such a use is not a direct call
            case Annotation(inner, tpe, _) =>
              takesCallArgs(tpe) && retaggable(inner)
            // No test has a callee under a Generic here: a call is at an
            // arrow, so a reference that is generalized is annotated at an
            // instance first. retagDirectCallRef handles one all the same.
            case Generic(_, inner) => retaggable(inner)
            case _                 => true
          }

        def escapesCallee(callee: TypedExpr[A]): Boolean =
          !(fnVisible && isSameLocalRef(fnName, callee) && retaggable(
            callee
          )) && escapes(callee)

        TypedExpr.flattenApp2(app) match {
          case Some((steps, last)) =>
            steps.exists(step => escapesCallee(step.fn) || escapes(step.arg)) ||
            escapes(last)
          case None => escapesCallee(fn) || args.exists(escapes)
        }
      case Let(arg, expr, in, RecursionKind.Recursive, _) =>
        if (arg == fnName) false
        else {
          hasEscapingFnRef(expr, fnName, fnVisible) ||
          hasEscapingFnRef(in, fnName, fnVisible)
        }
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        var escaped = false
        var visible = fnVisible
        val it = lets.iterator
        while (it.hasNext && !escaped) {
          val (arg, rhs, _) = it.next()
          escaped = hasEscapingFnRef(rhs, fnName, visible)
          if (arg == fnName) visible = false
        }
        if (escaped || !visible) escaped
        else hasEscapingFnRef(tail, fnName, visible)
      case Loop(args, body, _) =>
        val fnVisibleBody = fnVisible && !args.exists(_._1 == fnName)
        args.exists { case (_, initExpr) =>
          hasEscapingFnRef(initExpr, fnName, fnVisible)
        } || hasEscapingFnRef(body, fnName, fnVisibleBody)
      case Recur(args, _, _) =>
        args.exists(hasEscapingFnRef(_, fnName, fnVisible))
      case Match(arg, branches, _) =>
        hasEscapingFnRef(arg, fnName, fnVisible) || branches.exists {
          case branch =>
            val fnVisibleOuter =
              fnVisible && !branch.pattern.names.contains(fnName)
            val fnVisibleInner =
              fnVisibleOuter && !branch.guardBindings.contains(fnName)
            branch.foldGuardExprScoped(false)(
              (acc, guardExpr) =>
                acc || hasEscapingFnRef(guardExpr, fnName, fnVisibleOuter),
              (acc, guardExpr) =>
                acc || hasEscapingFnRef(guardExpr, fnName, fnVisibleInner)
            ) ||
            hasEscapingFnRef(branch.expr, fnName, fnVisibleInner)
        }
      case Local(n, _, _) =>
        fnVisible && (n == fnName)
      case Global(_, _, _, _) | Literal(_, _, _) =>
        false
    }

  private def prependArgsToFnCalls[A](
      te: TypedExpr[A],
      fnName: Bindable,
      extraArgs: List[TypedExpr[A]],
      fnVisible: Boolean
  ): TypedExpr[A] =
    te match {
      case g @ Generic(q, in) =>
        val in1 = prependArgsToFnCalls(in, fnName, extraArgs, fnVisible)
        if (in1 eq in) g else Generic(q, in1)
      case a @ Annotation(in, tpe, qev) =>
        val in1 = prependArgsToFnCalls(in, fnName, extraArgs, fnVisible)
        if (in1 eq in) a else Annotation(in1, tpe, qev)
      case lam @ AnnotatedLambda(args, body, tag) =>
        val fnVisibleBody = fnVisible && !args.exists(_._1 == fnName)
        val body1 = prependArgsToFnCalls(body, fnName, extraArgs, fnVisibleBody)
        if (body1 eq body) lam
        else AnnotatedLambda(args, body1, tag)
      case App(fn, args, tpe, tag) if fnVisible && isSameLocalRef(fnName, fn) =>
        val args1 = ListUtil.mapConserveNel(args) { arg =>
          prependArgsToFnCalls(arg, fnName, extraArgs, fnVisible)
        }
        val extraArgTypes = extraArgs.map(_.getType)
        App(
          retagDirectCallRef(fn, extraArgTypes),
          args1.prependList(extraArgs),
          tpe,
          tag
        )
      case app @ App(fn, args, tpe, tag) =>
        def rewrite(child: TypedExpr[A]): TypedExpr[A] =
          prependArgsToFnCalls(child, fnName, extraArgs, fnVisible)

        // Direct calls are rewritten as a whole because their arity changes.
        TypedExpr
          .mapApp2[A](
            app,
            callee => !fnVisible || !isSameLocalRef(fnName, callee)
          )(
            rewrite,
            identity
          )
          .getOrElse {
            val fn1 = rewrite(fn)
            val args1 = ListUtil.mapConserveNel(args)(rewrite)
            if ((fn1 eq fn) && (args1 eq args)) app
            else App(fn1, args1, tpe, tag)
          }
      case let @ Let(arg, expr, in, RecursionKind.Recursive, tag) =>
        if (arg == fnName) let
        else {
          val expr1 = prependArgsToFnCalls(expr, fnName, extraArgs, fnVisible)
          val in1 = prependArgsToFnCalls(in, fnName, extraArgs, fnVisible)
          if ((expr1 eq expr) && (in1 eq in)) let
          else Let(arg, expr1, in1, RecursionKind.Recursive, tag)
        }
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        var visible = fnVisible
        var changed = false
        val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
        val it = lets.iterator
        while (it.hasNext) {
          val (arg, expr, letTag) = it.next()
          val expr1 = prependArgsToFnCalls(expr, fnName, extraArgs, visible)
          if (!(expr1 eq expr)) changed = true
          rebuilt += ((arg, expr1, letTag))
          if (arg == fnName) visible = false
        }
        val tail1 =
          if (visible) prependArgsToFnCalls(tail, fnName, extraArgs, visible)
          else tail
        if (!(tail1 eq tail)) changed = true
        if (!changed) let
        else TypedExpr.letAllNonRecWithTags(rebuilt.result(), tail1)
      case lp @ Loop(args, body, tag) =>
        val args1 = ListUtil.mapConserveNel(args) { pair =>
          val (n, initExpr) = pair
          val initExpr1 =
            prependArgsToFnCalls(initExpr, fnName, extraArgs, fnVisible)
          if (initExpr1 eq initExpr) pair
          else (n, initExpr1)
        }
        val fnVisibleBody = fnVisible && !args.exists(_._1 == fnName)
        val body1 = prependArgsToFnCalls(body, fnName, extraArgs, fnVisibleBody)
        if ((args1 eq args) && (body1 eq body)) lp
        else Loop(args1, body1, tag)
      case recur @ Recur(args, tpe, tag) =>
        val args1 = ListUtil.mapConserveNel(args) { arg =>
          prependArgsToFnCalls(arg, fnName, extraArgs, fnVisible)
        }
        if (args1 eq args) recur
        else Recur(args1, tpe, tag)
      case m @ Match(arg, branches, tag) =>
        val arg1 = prependArgsToFnCalls(arg, fnName, extraArgs, fnVisible)
        val branches1 = ListUtil.mapConserveNel(branches) { branch =>
          val fnVisibleOuter =
            fnVisible && !branch.pattern.names.contains(fnName)
          val fnVisibleInner =
            fnVisibleOuter && !branch.guardBindings.contains(fnName)
          val guard1 = branch.mapGuardNodeExprScoped(
            prependArgsToFnCalls(_, fnName, extraArgs, fnVisibleOuter),
            prependArgsToFnCalls(_, fnName, extraArgs, fnVisibleInner)
          )
          val branchExpr1 =
            prependArgsToFnCalls(
              branch.expr,
              fnName,
              extraArgs,
              fnVisibleInner
            )
          if (guard1.eq(branch.guardNode) && (branchExpr1 eq branch.expr))
            branch
          else
            branch.copyNode(
              branch.pattern,
              guard1,
              branchExpr1
            )(using branch.patternRegion)
        }
        if ((arg1 eq arg) && (branches1 eq branches)) m
        else Match(m.matchKind, arg1, branches1, tag)
      case n @ (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) =>
        n
    }

  private def prependLambdaArgs[A](
      te: TypedExpr[A],
      extraArgs: NonEmptyList[(Bindable, Type)]
  ): Option[TypedExpr[A]] =
    te match {
      case Generic(q, in) =>
        prependLambdaArgs(in, extraArgs).map(Generic(q, _))
      case Annotation(in, tpe, ev) if takesCallArgs(tpe) =>
        val extraTypes = extraArgs.toList.map(_._2)
        prependLambdaArgs(in, extraArgs).map(
          Annotation(
            _,
            prependCallArgTypes(tpe, extraTypes),
            ev.mapProof(prependCallArgProof(_, extraTypes))
          )
        )
      case AnnotatedLambda(args, body, tag) =>
        // Lifting captures must still give a well-kinded arrow. A loop
        // can have more slots than a function can have parameters.
        Option.when(args.length + extraArgs.length <= Type.FnType.MaxSize) {
          AnnotatedLambda(args.prependList(extraArgs.toList), body, tag)
        }
      case _ =>
        // Closure rewriting only applies when the binding still normalizes
        // to a lambda (possibly wrapped in Generic/Annotation).
        None
    }

  private case class CapturedClosureVar(
      name: Bindable,
      capture: Bindable,
      tpe: Type
  )

  private def rewriteNonEscapingClosureBinding[A](
      arg: Bindable,
      expr: TypedExpr[A],
      in: TypedExpr[A],
      rec: RecursionKind,
      tag: A
  ): Option[TypedExpr[A]] =
    if (in.notFree(arg)) None
    else {
      val closureNames = TypedExpr.freeVars(expr :: Nil).filterNot(_ == arg)
      if (
        closureNames.isEmpty ||
        hasEscapingFnRef(expr, arg, fnVisible = true) ||
        hasEscapingFnRef(in, arg, fnVisible = true)
      ) None
      else {
        val closureTypes = freeLocalTypes(expr)
        closureNames
          .traverse { n =>
            closureTypes.get(n).map(tpe => (n, tpe))
          }
          .flatMap { namedTypes =>
            val avoid =
              TypedExpr
                .allVarsSet(expr :: in :: Nil)
                .toSet ++ closureNames + arg
            val fresh = Identifier.Bindable.freshSyntheticIterator(avoid)
            val captures = namedTypes.map { case (n, tpe) =>
              CapturedClosureVar(n, fresh.next(), tpe)
            }
            val renameMap =
              captures.iterator.map { case CapturedClosureVar(n, cap, _) =>
                n -> cap
              }.toMap

            val expr1 = TypedExpr.substituteAll(renameMap, expr)
            // closureNames is non-empty above, and traverse preserves cardinality.
            val extraParams =
              NonEmptyList.fromListUnsafe(captures.map(c => (c.capture, c.tpe)))
            prependLambdaArgs(expr1, extraParams).flatMap { expr2 =>
              val callExtraArgs: List[TypedExpr[A]] =
                extraParams.toList.map { case (cap, tpe) =>
                  Local(cap, tpe, tag): TypedExpr[A]
                }
              val expr3 =
                prependArgsToFnCalls(
                  expr2,
                  arg,
                  callExtraArgs,
                  fnVisible = true
                )
              // A let between groups may read a capture. Once the capture
              // becomes a parameter, that let can depend on a loop slot.
              // Keep both sides of the binding at the original arity then.
              Option.unless(losesGroupedLoop(arg, rec, expr, expr3)) {
                val in1 =
                  prependArgsToFnCalls(in, arg, callExtraArgs, fnVisible = true)
                val rewrittenLet = Let(arg, expr3, in1, rec, tag)
                val captureLets = NonEmptyList.fromListUnsafe(
                  captures.map { c =>
                    (c.capture, Local(c.name, c.tpe, tag): TypedExpr[A])
                  }
                )
                TypedExpr.letAllNonRec(captureLets, rewrittenLet, tag)
              }
            }
          }
      }
    }

  private def sinkLetIntoBranchingBody[A](
      arg: Bindable,
      expr: TypedExpr[A],
      in: TypedExpr[A],
      rec: RecursionKind,
      tag: A
  ): Option[TypedExpr[A]] = {
    def loop(current: TypedExpr[A]): Option[TypedExpr[A]] =
      current match {
        case Annotation(inner, tpe, qev) =>
          loop(inner).map(Annotation(_, tpe, qev))
        case Generic(quant, inner) =>
          loop(inner).map(Generic(quant, _))
        case m @ Match(marg, branches, mtag)
            if !rec.isRecursive &&
              marg.notFree(arg) &&
              branches.exists { branch =>
                val outerShadowed = branch.pattern.names.contains(arg)
                val bodyShadowed = branch.allBindings.contains(arg)
                outerShadowed ||
                (branch.foldGuardExprScoped(true)(
                  (acc, guardExpr) => acc && guardExpr.notFree(arg),
                  (acc, guardExpr) =>
                    acc && (bodyShadowed || guardExpr.notFree(arg))
                ) && (bodyShadowed || branch.expr.notFree(arg)))
              } =>
          // x = y
          // match z:
          //   case w: ww
          //
          // can be rewritten as
          // match z:
          //   case w:
          //     x = y
          //     ww
          //
          // when z is not free in x, and at least one branch is not free in x.
          // We recurse through type wrappers so annotations/generics do not
          // block the branch-sinking rewrite after inlining.
          //
          // The let moves under the branch's pattern (and, for an inner guard
          // or the body, its guard pattern), so none of those names may be
          // free in y: in `case x: ... ww` the sunk `y` would read the
          // pattern's x. We do not sink when one would be captured.
          lazy val exprFree = expr.freeVarsDup.toSet
          def captures(bound: Iterable[Bindable]): Boolean =
            bound.iterator.exists(exprFree)

          val b1 = branches.traverse { branch =>
            val p = branch.pattern
            val r = branch.expr
            val outerShadowed = p.names.contains(arg)
            val bodyShadowed = branch.allBindings.contains(arg)
            // does the outer guard (in the pattern's scope) read x, and do the
            // inner guard or the body (also in the guard pattern's scope)?
            val outerUses = !outerShadowed && branch.foldGuardExprScoped(false)(
              (acc, guardExpr) => acc || !guardExpr.notFree(arg),
              (acc, _) => acc
            )
            val innerUses = !bodyShadowed && (!r.notFree(arg) ||
              branch.foldGuardExprScoped(false)(
                (acc, _) => acc,
                (acc, guardExpr) => acc || !guardExpr.notFree(arg)
              ))
            if (!outerUses && !innerUses) Some(branch)
            else if (
              (outerUses && captures(p.names)) ||
              (innerUses && captures(branch.allBindings))
            ) None
            else {
              val guard1 = branch.mapGuardNodeExprScoped(
                g =>
                  if (outerShadowed || g.notFree(arg)) g
                  else Let(arg, expr, g, rec, tag),
                g =>
                  if (bodyShadowed || g.notFree(arg)) g
                  else Let(arg, expr, g, rec, tag)
              )
              val r1 =
                if (bodyShadowed || r.notFree(arg)) r
                else Let(arg, expr, r, rec, tag)
              Some(
                branch.copyNode(branch.pattern, guard1, r1)(using
                  branch.patternRegion
                )
              )
            }
          }
          b1.map(Match(m.matchKind, marg, _, mtag))
        case _ =>
          None
      }

    loop(in)
  }

  private val Fn2Int = Type.Fun(
    NonEmptyList.of(Type.IntType, Type.IntType),
    Type.IntType
  )

  private def isListSpineFn[A](fn: TypedExpr[A], scope: Scope[A]): Boolean =
    fn match {
      case Global(PackageName.PredefName, PredefNames.NonEmptyList, _, _) =>
        true
      case Global(PackageName.PredefName, PredefNames.concat_List, _, _) =>
        scope.getGlobal(PackageName.PredefName, PredefNames.concat_List).isEmpty
      case Annotation(inner, _, _) =>
        // Infer can annotate the function with the type it instantiates it
        // to, as a quick look does at each item of a list literal of
        // polytypes (see Infer.quickLookPlan), which adds no rewrite
        isListSpineFn(inner, scope)
      case _ =>
        false
    }

  /** Whether a binder of `quant` is free in `te`, in a type or in a proof. */
  private def bindsFreeIn[A](
      quant: TypedExpr.Quantification,
      te: TypedExpr[A]
  ): Boolean = {
    val bound = quant.vars.iterator.map(_._1: Type.Var).toSet
    te.freeTyVars.exists(bound)
  }

  /** if the te is not in normal form, transform it into normal form
    */
  private def normalizeLetOpt[A: Eq](
      namerec: Option[Bindable],
      te: TypedExpr[A],
      scope: Scope[A]
  )(using ctx: NormCtx): Option[TypedExpr[A]] =
    te match {
      // The Generic and the annotation add nothing, unless term still names
      // a binder of the Generic, as a proof inside it can: dropping the
      // Generic would leave that name unbound.
      case g @ Generic(quant, Annotation(term, _, _))
          if g.getType.sameAs(term.getType) && !bindsFreeIn(quant, term) =>
        normalize1(namerec, term, scope)
      case Generic(quant, in) =>
        def normalizeIn: Option[TypedExpr[A]] = {
          val sin = normalize1(namerec, in, scope).get
          val g1 = TypedExpr.normalizeQuantVars(quant, sin)
          if (g1 === te) None
          else Some(g1)
        }
        in match {
          case Generic(q1, in1) =>
            // an exists over a forall keeps its two Generic nodes
            quant.concat(q1) match {
              case Some(q) => normalize1(namerec, Generic(q, in1), scope)
              case None    => normalizeIn
            }
          case _ => normalizeIn
        }
      case a @ Annotation(term, tpe, ev) =>
        val normalized = normalize1(namerec, term, scope).get
        if (normalized.getType.sameAs(tpe)) Some(normalized)
        else {
          val ev1 = ctx.rebase(normalized.getType, term.getType, ev)
          (normalized, tpe) match {
            case (gen @ Generic(_, _), rho: Type.Rho) =>
              val inst = TypedExpr.instantiateTo(gen, rho, ev1)
              Option.when((inst: TypedExpr[A]) =!= a)(inst)
            case (Annotation(inner, middle, first), _) =>
              // Two widenings in a row are one widening, by transitivity.
              Some(
                if (inner.getType.sameAs(tpe)) inner
                else
                  Annotation(
                    inner,
                    tpe,
                    (first, ev1) match {
                      case (
                            SubtypeEvidence.Proved(p1),
                            SubtypeEvidence.Proved(p2)
                          ) =>
                        SubtypeEvidence(
                          SubtypeProof.Derivation.Trans(middle, p1, p2)
                        )
                      case _ => SubtypeEvidence.Unrecorded
                    }
                  )
              )
            case _ =>
              Option.when(!(normalized eq term))(
                Annotation(normalized, tpe, ev1)
              )
          }
        }

      case AnnotatedLambda(lamArgs0, expr, tag) =>
        lazy val anons: Iterator[Bindable] =
          Identifier.Bindable.freshSyntheticIterator(expr.freeVarsDup.toSet)

        val bodyScope = scope.shadow(lamArgs0.toList.map(_._1))
        val e1 = normalize1(None, expr, bodyScope).get

        var changed = false
        val lamArgs = lamArgs0.map { case (n, t) =>
          val n1 =
            if (e1.notFree(n)) {
              // n is not used.
              val next = anons.next()
              changed = changed || (next != n)
              next
            } else {
              n
            }
          (n1, Type.normalize(t))
        }

        val lambda1 = AnnotatedLambda(lamArgs, e1, tag)
        if (changed) normalize1(namerec, lambda1, scope)
        else {
          val isSuspensionLambda = isSuspensionLambdaArgs(lamArgs)

          def doesntUseArgs(te: TypedExpr[A]): Boolean =
            lamArgs.forall { case (n, _) => te.notFree(n) }

          // assuming b is bound below lamArgs, return true if it doesn't shadow an arg
          def doesntShadow(b: Bindable): Boolean =
            !lamArgs.exists { case (n, _) => n == b }

          def matchesArgs(nel: NonEmptyList[TypedExpr[A]]): Boolean =
            (nel.length == lamArgs.length) && lamArgs.iterator
              .zip(nel.iterator)
              .forall {
                case ((lamN, _), Local(argN, _, _)) => lamN == argN
                case _                              => false
              }

          e1 match {
            case App(fn, aargs, _, _)
                if matchesArgs(aargs) && doesntUseArgs(fn) =>
              // x -> f(x) == f (eta conversion)
              // note, e1 is already normalized, so fn is normalized
              Some(ctx.asType(fn, te.getType))
            case let @ Let(arg1, ex, in, rec, tag1)
                if !isSuspensionLambda && !bindsExistential(let) &&
                  !Impl.isSimple(ex, lambdaSimple = true) &&
                  doesntUseArgs(ex) &&
                  doesntShadow(arg1) =>
              // x ->
              //   y = z
              //   f(y)
              // same as:
              // y = z
              // x -> f(y)
              // avoid recomputing y if y is not simple. Note, we consider a lambda simple
              // since when compiling we can lift lambdas out anyway, so they are at most 1 allocation
              // but possibly 0.
              //
              // TODO: we could reorder Lets if we have several in a row
              normalize1(
                None,
                Let(arg1, ex, AnnotatedLambda(lamArgs, in, tag), rec, tag1),
                scope
              )
            case m @ Match(arg1, branches, tag1)
                if !isSuspensionLambda && lamArgs.forall { case (arg, _) =>
                  arg1.notFree(arg)
                } && ((branches.length > 1) || !Impl.isSimple(
                  arg1,
                  lambdaSimple = true
                )) =>
              // x -> match z: w
              // convert to match z: x -> w
              // but don't bother if the arg is simple or there is only 1 branch + simple arg
              val b1 = branches.traverse { branch =>
                val b = branch.expr
                if (
                  !lamArgs.exists { case (arg, _) =>
                    branch.allBindings.contains(arg)
                  } &&
                  branch.guardExprIterator.forall { g =>
                    lamArgs.forall { case (arg, _) => g.notFree(arg) }
                  }
                ) {
                  Some(
                    branch.copyNode(
                      branch.pattern,
                      branch.guardNode,
                      AnnotatedLambda(lamArgs, b, tag)
                    )(using branch.patternRegion)
                  )
                } else None
              }
              b1 match {
                case None =>
                  if ((m eq expr) && (lamArgs === lamArgs0)) None
                  else Some(AnnotatedLambda(lamArgs, m, tag))
                case Some(bs) =>
                  val m1 = Match(m.matchKind, arg1, bs, tag1)
                  normalize1(namerec, m1, scope)
              }
            case notApp =>
              if ((notApp eq expr) && (lamArgs === lamArgs0)) None
              else Some(AnnotatedLambda(lamArgs, notApp, tag))
          }
        }
      case Literal(_, _, _) =>
        // these are fundamental
        None
      case Global(p, n: Constructor, tpe0, tag) =>
        val tpe = Type.normalize(tpe0)
        if (tpe == tpe0) None
        else Some(Global(p, n, tpe, tag))
      case Global(p, n: Bindable, tpe0, tag) =>
        scope.getGlobal(p, n).flatMap {

          case (RecursionKind.NonRecursive, te, _)
              if Impl.isSimple(te, lambdaSimple = false) =>
            // inlining lambdas naively can cause an exponential blow up in size
            Some(te)
          case _ =>
            val tpe = Type.normalize(tpe0)
            if (tpe == tpe0) None
            else Some(Global(p, n, tpe, tag))
        }
      case Local(n, tpe0, tag) =>
        // TODO we could look in the scope
        // and potentially simplify, but maybe it
        // is too late here, we want to do that when
        // we have another potential optimization?
        val tpe = Type.normalize(tpe0)
        if (tpe == tpe0) None
        else Some(Local(n, tpe, tag))
      case Impl.IntAlgebraic(ia) =>
        // Int arithmetic (add, sub and mul of literals and other Int
        // expressions) is normalized one whole tree at a time: normalize only
        // the leaves that are not arithmetic, then let RingOpt rewrite the
        // whole tree. Never normalize an arithmetic subterm on its own:
        // RingOpt can rewrite a subterm alone into a form of the same cost
        // other than the one it picks inside the whole tree, and the
        // whole-tree rewrite then turns it back, forever. For instance, it
        // keeps mul(z, sub(add(y, x), z)) as it is, but turns the argument
        // sub(add(y, x), z) alone into add(y, sub(x, z)), and turns
        // mul(z, add(y, sub(x, z))) back into mul(z, sub(add(y, x), z)).
        Impl.IntAlgebraic.mapOpaque(ia)(
          normalizeLetOpt(None, _, scope)
        ) match {
          case None =>
            Impl.IntAlgebraic.optimize(ia, te)
          case Some(ia1) =>
            val te1 = ia1.toTypedExpr
            Impl.IntAlgebraic.optimize(ia1, te1).orElse(Some(te1))
        }
      case app @ App(fn, NonEmptyList(_, _ :: Nil), _, _)
          if isListSpineFn(fn, scope) =>
        // These calls have no application rewrite in this scope. Normalize
        // their children and rebuild the spine without descending into each tail.
        TypedExpr
          .mapApp2[A](app, isListSpineFn(_, scope))(
            child => normalize1(None, child, scope).get,
            Type.normalize
          )
          .filterNot(_ eq app)
      // TODO: we could implement much of the predef at compile time
      case App(fn, args, tpe0, tag) =>
        val tpe = Type.normalize(tpe0)
        val f1 = normalize1(None, fn, scope).get
        // the second and third branches use this but the first doesn't
        // make it lazy so we don't recurse more than needed
        lazy val a1 = ListUtil.mapConserveNel(args) { a =>
          normalize1(None, a, scope).get
        }
        def rebuild: Option[TypedExpr[A]] =
          Option.when(!(f1 eq fn) || tpe != tpe0 || !(a1 eq args))(
            App(f1, a1, tpe, tag)
          )

        f1 match {
          case Global(PackageName.PredefName, PredefNames.div, Fn2Int, ftag) =>
            // Both div by 2^k and arithmetic right shift by k round toward
            // negative infinity, even for a negative dividend. Inspect the
            // normalized divisor so constant arithmetic also qualifies.
            a1 match {
              case NonEmptyList(x, Literal(Lit.Integer(d), _, dtag) :: Nil)
                  if d.signum > 0 && d.bitCount == 1 =>
                val k = d.bitLength - 1
                if (k == 0) Some(x)
                else {
                  val shift = Global(
                    PackageName.PredefName,
                    PredefNames.shift_right_Int,
                    Fn2Int,
                    ftag
                  )
                  val count = Literal(Lit.fromInt(k), Type.IntType, dtag)
                  Some(App(shift, NonEmptyList.of(x, count), tpe, tag))
                }
              case _ => rebuild
            }
          case Impl.DirectLambdaExpr(Nil, args1, body, ftag) =>
            val lam = AnnotatedLambda(args1, body, ftag)
            // a lambda applied where it is written has no widening of its own
            appLambda(lam, args, tpe, tag, None)
              .flatMap(normalize1(namerec, _, scope))
              .orElse(rebuild)
          case let @ Let(arg1, ex, in, rec, tag1)
              if !bindsExistential(let) && a1.forall(_.notFree(arg1)) =>
            // (app (let x y z) w) == (let x y (app z w)) if w does not have x free
            normalize1(
              namerec,
              Let(arg1, ex, App(in, args, tpe, tag), rec, tag1),
              scope
            )
          case _ =>
            Impl.ResolveToLambda.resolveCalleeCallWithBenefit(
              f1,
              args,
              scope
            ) match {
              case Some((args1, body, ftag, proofs)) =>
                val lam = AnnotatedLambda(args1, body, ftag)
                appLambda(lam, args, tpe, tag, proofs)
                  .flatMap(normalize1(namerec, _, scope))
                  .orElse(rebuild)
              case None =>
                App(f1, args, tpe, tag) match {
                  case intApp @ Impl.IntAlgebraic(_) =>
                    // fn normalized to Predef add, sub or mul, as an alias
                    // such as `operator + = add` does when it is inlined. The
                    // Impl.IntAlgebraic case above only matches those Predef
                    // functions themselves, so it never saw this tree:
                    // normalize it again to optimize the arithmetic. Use args,
                    // not a1: that case normalizes the arguments that are not
                    // arithmetic itself, and normalizing an arithmetic
                    // argument on its own first is what it avoids.
                    normalize1(namerec, intApp, scope)
                  case _ =>
                    rebuild
                }
            }
        }
      // A package and its local have different types here. Keep their binder
      // while normalizing both children, including other single-use lets.
      case let @ Let(
            arg,
            source,
            Generic(q, body),
            RecursionKind.NonRecursive,
            tag
          ) if bindsExistential(let) =>
        val normalized = normalize1(None, source, scope).get
        // Alpha-equivalent types can list multiple existential slots in a
        // different order. References in the body use the original order.
        val rhs =
          if (normalized.getType == source.getType) normalized else source
        val in = normalize1(namerec, body, scope.shadow(arg :: Nil)).get
        val result =
          Let(arg, rhs, Generic(q, in), RecursionKind.NonRecursive, tag)
        Option.when((result: TypedExpr[A]) =!= let)(result)
      case Let(arg, ex, in, rec, tag) =>
        // note, Infer has already checked
        // to make sure rec is accurate
        val (ni, si) = nameScope(arg, rec, scope)
        val ex1 = preserveGroupedLoop(arg, rec, ex, normalize1(ni, ex, si).get)
        val (rec1, ex2) =
          if (rec.isRecursive) {
            val rec1 =
              if (SelfCallKind(arg, ex1) == SelfCallKind.NoCall)
                RecursionKind.NonRecursive
              else rec
            (rec1, ex1)
          } else (rec, ex1)

        if (!rec1.isRecursive && isSameLocalRef(arg, ex2)) {
          // Non-recursive identity lets are pure no-ops:
          // let x = x in body  ==>  body
          normalize1(namerec, in, scope)
        } else
          ex2 match {
            case let @ Let(
                  ex1a,
                  ex1ex,
                  ex1in,
                  RecursionKind.NonRecursive,
                  ex1tag
                )
                if !rec1.isRecursive && !bindsExistential(let) && in.notFree(
                  ex1a
                ) =>
              // according to a SPJ paper, it is generally better
              // to float lets out of nesting inside in:
              // let foo = let bar = x in bar in foo
              //
              // is better to write:
              // let bar = x in let foo = bar in foo
              // since you are going to evaluate and keep in scope
              // the expression
              // we can lift
              val l1 = Let(
                ex1a,
                ex1ex,
                Let(arg, ex1in, in, RecursionKind.NonRecursive, tag),
                RecursionKind.NonRecursive,
                ex1tag
              )
              normalize1(namerec, l1, scope)
            case _ =>
              val scopeIn = si.updated(arg, (rec1, ex2, si))

              val in1 = normalize1(namerec, in, scopeIn).get
              val nonRecUsageCount =
                if (rec1.isRecursive) 0 else in1.freeVarsDup.count(_ == arg)
              val shouldRewriteClosureBinding =
                rec1.isRecursive || (nonRecUsageCount > 1)
              val maybeRewritten =
                if (shouldRewriteClosureBinding)
                  rewriteNonEscapingClosureBinding(arg, ex2, in1, rec1, tag)
                else None

              maybeRewritten match {
                case Some(rewritten) =>
                  normalize1(namerec, rewritten, scope)
                case None =>
                  sinkLetIntoBranchingBody(arg, ex2, in1, rec1, tag) match {
                    case Some(branchSunk) =>
                      normalize1(namerec, branchSunk, scope)
                    case None =>
                      val cnt = in1.freeVarsDup.count(_ == arg)
                      if (cnt > 0) {
                        // the arg is needed
                        val isSimp = Impl.isSimple(ex2, lambdaSimple = true)
                        val isLambdaExpr = stripTypeWrappers(ex2) match {
                          case AnnotatedLambda(_, _, _) => true
                          case _                        => false
                        }
                        val inlineSimple =
                          isSimp && !isLambdaExpr
                        val shouldInline = (!rec1.isRecursive) && {
                          (cnt == 1) || inlineSimple
                        }
                        // we don't want to inline a value that is itself a function call
                        // inside of lambdas
                        val inlined =
                          if (!shouldInline) None
                          else if (isSimp) Some(substitute(arg, ex2, in1))
                          else substituteNoLambda(Map(arg -> ex2), in1)
                        inlined match {
                          case Some(il) =>
                            normalize1(namerec, il, scope)
                          case None =>
                            val step = Let(arg, ex2, in1, rec1, tag)
                            if ((step: TypedExpr[A]) === te) None
                            else normalize1(namerec, step, scope)
                        }
                      } else {
                        // let x = y in z if x isn't free in z = z
                        Some(in1)
                      }
                  }
              }
          }
      case Loop(args, body, tag) =>
        def hasOuterRecur(te: TypedExpr[A], inNestedLoop: Boolean): Boolean =
          te match {
            case Generic(_, in) =>
              hasOuterRecur(in, inNestedLoop)
            case Annotation(in, _, _) =>
              hasOuterRecur(in, inNestedLoop)
            case AnnotatedLambda(_, in, _) =>
              hasOuterRecur(in, inNestedLoop)
            case app @ App(_, _, _, _) =>
              TypedExpr.appChildrenExist(app)(
                hasOuterRecur(_, inNestedLoop)
              )
            case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
              val (lets, tail) = TypedExpr.flattenLets(let)
              lets.exists { case (_, rhs, _) =>
                hasOuterRecur(rhs, inNestedLoop)
              } || hasOuterRecur(tail, inNestedLoop)
            case Let(_, expr, in, _, _) =>
              hasOuterRecur(expr, inNestedLoop) || hasOuterRecur(
                in,
                inNestedLoop
              )
            case Loop(loopArgs, loopBody, _) =>
              loopArgs.exists { case (_, expr) =>
                hasOuterRecur(expr, inNestedLoop)
              } || hasOuterRecur(loopBody, inNestedLoop = true)
            case Recur(_, _, _) =>
              !inNestedLoop
            case Match(arg, branches, _) =>
              hasOuterRecur(arg, inNestedLoop) || branches.exists {
                case Branch(_, guard, branchExpr) =>
                  guard.exists(hasOuterRecur(_, inNestedLoop)) ||
                  hasOuterRecur(branchExpr, inNestedLoop)
              }
            case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
              false
          }

        val args1 = ListUtil.mapConserveNel(args) { case (n, expr) =>
          (n, normalize1(None, expr, scope).get)
        }
        val bodyScope = scope.shadow(args1.toList.map(_._1))
        val body1 = normalize1(None, body, bodyScope).get

        if (!hasOuterRecur(body1, inNestedLoop = false)) {
          normalize1(namerec, TypedExpr.letAllNonRec(args1, body1, tag), scope)
        } else {
          val loopNames = args1.iterator.map(_._1).toVector
          val invariantFlags =
            outerRecurInvariantFlags(body1, loopNames, inNestedLoop = false)
              .getOrElse(Vector.fill(loopNames.length)(false))

          // Loop/Recur requires at least one argument.
          // Keep the final slot to guarantee we never create an empty loop.
          val liftFlags =
            invariantFlags.updated(invariantFlags.length - 1, false)

          if (liftFlags.contains(true)) {
            val (liftedRev, keptRev) =
              args1.toList.iterator
                .zip(liftFlags.iterator)
                .foldLeft(
                  (
                    List.empty[(Bindable, TypedExpr[A])],
                    List.empty[(Bindable, TypedExpr[A])]
                  )
                ) { case ((liftedAcc, keptAcc), (argDef, shouldLift)) =>
                  if (shouldLift) (argDef :: liftedAcc, keptAcc)
                  else (liftedAcc, argDef :: keptAcc)
                }

            val lifted = liftedRev.reverse
            val kept = keptRev.reverse
            val body2 =
              dropOuterRecurArgs(body1, liftFlags, inNestedLoop = false)
            val loop2 = Loop(NonEmptyList.fromListUnsafe(kept), body2, tag)
            val rewritten =
              NonEmptyList.fromList(lifted) match {
                case Some(liftedNel) =>
                  // Lifted loop invariants no longer need to be threaded through recur.
                  TypedExpr.letAllNonRec(liftedNel, loop2, tag)
                case None =>
                  loop2
              }

            normalize1(namerec, rewritten, scope)
          } else {
            val loop1 = Loop(args1, body1, tag)
            if ((loop1: TypedExpr[A]) === te) None
            else Some(loop1)
          }
        }
      case Recur(args, tpe0, tag) =>
        val tpe = Type.normalize(tpe0)
        val args1 = ListUtil.mapConserveNel(args) { arg =>
          normalize1(None, arg, scope).get
        }
        val recur1 = Recur(args1, tpe, tag)
        if ((recur1: TypedExpr[A]) === te) None
        else Some(recur1)

      case m @ Match(_, _, _) =>
        normalizeMatch(namerec, m, scope, argFixed = false, fixedCount = 0)
    }

  /** The Match cases of normalizeLetOpt.
    *
    * When the general case changes anything, it normalizes the new match again,
    * and that can repeat once per branch: rewriteTrailingGuardPair folds only
    * the last two branches, and an if/elif chain lowers to one match with a
    * guarded branch per elif. Normalizing every branch, and the nested matches
    * the folds build, in every round took time cubic in the number of branches,
    * with recursion as deep as the chain.
    *
    * So the rounds run in a loop that keeps what earlier rounds learned.
    * Normalization is a deterministic function of the expression and the scope,
    * and every round uses `scope`, so a part that normalized to itself in one
    * round would do so again. The loop skips:
    *   - the arg, when argFixed: normalize1 returns the arg itself,
    *   - the first fixedCount branches: each normalizes to itself, with the
    *     same guard node and body, an equal pattern and no change,
    *   - the work inside the last branch, when lastIf is the match in its body:
    *     the branch is unguarded, its pattern binds no names, and lastIf came
    *     from ifThenElseMatch with an arg and branch bodies that each normalize
    *     to themselves in `scope`.
    * This gives what normalizing those parts again would give.
    */
  private def normalizeMatch[A: Eq](
      namerec: Option[Bindable],
      m: Match[A],
      scope: Scope[A],
      argFixed: Boolean,
      fixedCount: Int
  )(using ctx: NormCtx): Option[TypedExpr[A]] = {
    val totalityCheck = ctx.totality
    val tag = m.tag

    def toNel(bs: Vector[Branch[A]]): NonEmptyList[Branch[A]] =
      NonEmptyList.fromListUnsafe(bs.toList)

    // The cases before the general one: each normalizes another expression.
    // Each needs at most two branches.
    def special(
        arg: TypedExpr[A],
        branches: NonEmptyList[Branch[A]]
    ): Option[TypedExpr[A]] = {
      // A pattern that gives one name to all of `arg`, and `arg` at the type
      // the name has. An annotation that widens the type becomes a widening
      // of `arg` with its proof. One that names a hidden type needs the
      // match to bind that name, and a name for a nullary constructor has
      // the constructor's scheme, so neither is a let of `arg`.
      object Whole {
        def nameType(
            expected: Type,
            p: Pattern[(PackageName, Constructor), Type]
        ): Option[Type] =
          p match {
            case Pattern.Var(_)                     => Some(expected)
            case Pattern.Named(_, Pattern.WildCard) => Some(expected)
            case Pattern.Annotation(in, t)          => nameType(t, in)
            case _                                  => None
          }

        def unapply(
            p: Pattern[(PackageName, Constructor), Type]
        ): Option[(Bindable, TypedExpr[A])] =
          p match {
            case Pattern.SinglyNamed(y) =>
              val bound =
                if (!requiresPatternScope(arg.getType, p)) Some(arg)
                else nameType(arg.getType, p).flatMap(ctx.widened(arg, _))
              bound.map((y, _))
            case _ => None
          }
      }

      flattenBoolMatchArg(arg, branches, tag) match {
        case Some(flat) =>
          normalize1(namerec, flat, scope)
        case None =>
          branches match {
            case NonEmptyList(Branch.Unguarded(p, e), Nil)
                if !e.freeVarsDup.exists(p.names.toSet) && !usesPatternTypes(
                  arg.getType,
                  p,
                  e :: Nil
                ) =>
              // match x:
              //   foo: fn
              //
              // where foo has no names can become just fn
              normalize1(namerec, e, scope)
            case NonEmptyList(Branch.Unguarded(Whole(y, bound), e), Nil) =>
              // match x:
              //   y: fn
              // let y = x in fn
              normalize1(
                namerec,
                Let(y, bound, e, RecursionKind.NonRecursive, tag),
                scope
              )
            case _ =>
              None
          }
      }
    }

    def ncount(
        shadows: Iterable[Bindable],
        e: TypedExpr[A]
    ): (Int, TypedExpr[A]) =
      // the final result of the branch is what is assigned to the name
      normalizeLetOpt(None, e, scope.shadow(shadows)) match {
        case None    => (0, e)
        case Some(e) => (1, e)
      }

    case class BranchNorm(changed: Int, branch: Branch[A], dropped: Boolean)

    // normalize guards in pattern scope, fold True/False guards,
    // then normalize bodies and remove unused pattern binders.
    def normalizeBranch(branch: Branch[A]): BranchNorm = {
      val p = branch.pattern
      val outerShadowed = p.names.toSet
      val innerShadowed = branch.guardBindings.toSet
      val branchScope = scope.shadow(outerShadowed)

      val guardNorm0 = branch.mapGuardNodeExprScoped(
        normalize1(None, _, branchScope).get,
        normalize1(None, _, branchScope.shadow(innerShadowed)).get
      )
      val (guardChanged, guard1, dropped) =
        guardNorm0 match {
          case Some(TypedExpr.BoolGuard(g1)) =>
            boolConst(g1) match {
              case Some(true) =>
                // `if True` is equivalent to an unguarded branch.
                (1, None, false)
              case Some(false) =>
                // Keep metadata for safety fallback, but mark as dropped.
                (1, Some(TypedExpr.BoolGuard(g1)), true)
              case None =>
                val changed = if (guardNorm0.eq(branch.guardNode)) 0 else 1
                (changed, guardNorm0, false)
            }
          case Some(_: TypedExpr.MatchGuard[?]) =>
            val changed = if (guardNorm0.eq(branch.guardNode)) 0 else 1
            (changed, guardNorm0, false)
          case None =>
            (0, None, false)
        }

      if (dropped)
        BranchNorm(
          guardChanged,
          branch.copyNode(branch.pattern, guard1, branch.expr)(using
            branch.patternRegion
          ),
          true
        )
      else {
        val (exprChanged, expr1) =
          ncount(outerShadowed | innerShadowed, branch.expr)
        val freeGuard =
          guard1.fold(Set.empty[Bindable]) { guardNode =>
            TypedExpr.BranchGuard.foldExpr(guardNode, Set.empty[Bindable]) {
              case (acc, guardExpr) => acc ++ guardExpr.freeVarsDup.toSet
            }
          }
        val freeT1 =
          expr1.freeVarsDup.toSet ++ freeGuard
        // we don't need to keep any variables that aren't free
        // TODO: we can still replace total matches with _
        // such as Foo(_, _, _) for structs or unions that are total
        val p1 = p.filterVars(freeT1)
        val patChanged = if (p1 == p) 0 else 1
        BranchNorm(
          guardChanged + exprChanged + patChanged,
          Branch.fromGuardNode(p1, guard1, expr1)(using branch.patternRegion),
          false
        )
      }
    }

    // normalizeBranch for the last branch when lastIf is the match in its
    // body. With no guard and no names, the body is normalized in `scope`
    // itself, and the pattern stays as it is.
    def normalizeLastIf(branch: Branch[A], lastIf: Match[A]): BranchNorm =
      normalizeMatch(
        None,
        lastIf,
        scope,
        argFixed = true,
        fixedCount = 2
      ) match {
        case None =>
          BranchNorm(0, branch, false)
        case Some(expr1) =>
          BranchNorm(
            1,
            Branch.fromGuardNode(branch.pattern, None, expr1)(using
              branch.patternRegion
            ),
            false
          )
      }

    def rewriteLeadingWildcardGuard(
        arg1: TypedExpr[A],
        bs: Vector[Branch[A]]
    ): Option[TypedExpr[A]] = {
      val head = bs.head
      if (
        (bs.lengthCompare(1) > 0) &&
        totalityCheck.isWildLike(head.pattern) &&
        !usesPatternTypes(
          arg1.getType,
          head.pattern,
          head.expr :: head.guard.toList
        ) &&
        head.guardBindings.isEmpty
      )
        head.guard.map { g =>
          val fallback = Match(m.matchKind, arg1, toNel(bs.tail), tag)
          Match(
            g,
            NonEmptyList.of(
              Branch(TruePattern, None, head.expr)(using Region.empty),
              Branch(FalsePattern, None, fallback)(using Region.empty)
            ),
            g.tag
          )
        }
      else None
    }

    // Names that one value can bind to different values in the matches
    // of `p`, because two arms of a union in it can both match. A failed
    // guard tries the next arm, so as with a search, a guard that reads
    // one of these can't be checked against the first match alone.
    def overlappingUnionBindings(
        p: Pattern[(PackageName, Constructor), Type]
    ): Set[Bindable] =
      p match {
        case u @ Pattern.Union(_, _) =>
          val arms = Pattern.flatten(u).toList
          val overlaps =
            arms.tails.exists {
              case arm :: later =>
                later.exists(totalityCheck.intersection(arm, _).nonEmpty)
              case Nil => false
            }
          if (overlaps) u.names.toSet
          else arms.iterator.flatMap(overlappingUnionBindings).toSet
        case Pattern.Named(_, inner)         => overlappingUnionBindings(inner)
        case Pattern.Annotation(inner, _)    => overlappingUnionBindings(inner)
        case Pattern.PositionalStruct(_, ps) =>
          ps.iterator.flatMap(overlappingUnionBindings).toSet
        case Pattern.ListPat(parts) =>
          parts.iterator.flatMap {
            case Pattern.ListPart.Item(item) => overlappingUnionBindings(item)
            case _: Pattern.ListPart.Glob    => Set.empty
          }.toSet
        case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
            Pattern.StrPat(_) =>
          Set.empty
      }

    // Fold the guard of the next to last branch into an if/else over the
    // last two bodies. Returns the new branches, and the lastIf (see
    // normalizeMatch) of the next round when the folded branch is last.
    def rewriteTrailingGuardPair(
        bs: Vector[Branch[A]],
        fixedCount: Int
    ): Option[(Vector[Branch[A]], Option[Match[A]])] = {
      val size = bs.length
      if (size < 2) None
      else {
        val head = bs(size - 2)
        val tailBranch = bs(size - 1)
        if (
          tailBranch.guardNode.isEmpty &&
          tailBranch.pattern.names.isEmpty &&
          !usesPatternTypes(
            m.arg.getType,
            tailBranch.pattern,
            tailBranch.expr :: Nil
          ) &&
          !usesPatternTypes(
            m.arg.getType,
            head.pattern,
            tailBranch.expr :: Nil
          ) &&
          head.guardBindings.isEmpty
        ) {
          val p2 = tailBranch.pattern
          val e2 = tailBranch.expr
          head.guard match {
            // The rewrite moves e2 under the head pattern's binders, so a
            // name the head binds must not be free in e2: in
            // `case y if g: e1; case _: y` the second y is the outer one.
            // It also checks g against the first match of the head
            // pattern only, so g must not read a name another match
            // could bind differently.
            case Some(g) if {
                  val gFree = g.freeVarsDup.toSet
                  head.pattern.ambiguousBindings.intersect(gFree).isEmpty &&
                  overlappingUnionBindings(head.pattern)
                    .intersect(gFree)
                    .isEmpty
                } && {
                  // e2 can be a long chain of earlier folds: only read its
                  // free names when the head binds any.
                  val headNames = head.pattern.names
                  headNames.isEmpty || {
                    val e2Free = e2.freeVarsDup.toSet
                    !headNames.exists(e2Free)
                  }
                } =>
              val ifMatch = ifThenElseMatch(g, head.expr, e2)
              val rewrittenHead =
                Branch(head.pattern, None, ifMatch.getOrElse(g))(using
                  head.patternRegion
                )
              val init = bs.take(size - 2)
              if (totalityCheck.difference(p2, head.pattern).isEmpty) {
                // When both branches normalize to themselves, the head
                // pattern binds no names and its guard is the Bool g, then
                // g, head.expr and e2 each normalized to themselves in
                // `scope` itself, the scope of the match ifMatch is in.
                val partsFixed =
                  (size <= fixedCount) &&
                    head.pattern.names.isEmpty &&
                    (head.guardNode match {
                      case Some(TypedExpr.BoolGuard(_)) => true
                      case _                            => false
                    })
                Some((init :+ rewrittenHead, ifMatch.filter(_ => partsFixed)))
              } else
                Some(
                  (
                    init :+ rewrittenHead :+ Branch(p2, None, e2)(using
                      tailBranch.patternRegion
                    ),
                    None
                  )
                )
            case _ =>
              None
          }
        } else None
      }
    }

    // One round of the general case. firstBranches is m.branches in the
    // first round, which returns None when nothing changes.
    @annotation.tailrec
    def loop(
        arg: TypedExpr[A],
        argFixed: Boolean,
        branches: Vector[Branch[A]],
        fixedCount: Int,
        lastIf: Option[Match[A]],
        firstBranches: Option[NonEmptyList[Branch[A]]]
    ): Option[TypedExpr[A]] = {
      lazy val branchesNel = firstBranches.getOrElse(toNel(branches))
      val specialCase =
        if (branches.lengthCompare(2) <= 0) special(arg, branchesNel)
        else None

      specialCase match {
        case Some(_) =>
          specialCase
        case None =>
          val toNormalize = branches.drop(fixedCount)
          val branchNorms =
            lastIf match {
              case None =>
                toNormalize.map(normalizeBranch)
              case Some(ifMatch) =>
                toNormalize.init.map(normalizeBranch) :+
                  normalizeLastIf(toNormalize.last, ifMatch)
            }

          val changed0 = branchNorms.foldLeft(0) { case (acc, bn) =>
            acc + bn.changed
          }
          val keptNorms = branchNorms.filterNot(_.dropped)
          val keptBranches =
            branches.take(fixedCount) ++ keptNorms.map(_.branch)
          val branches1 =
            if (keptBranches.nonEmpty) keptBranches
            else Vector(branchNorms.last.branch)
          // a kept branch with no change normalizes to itself next round
          val fixedCount1 =
            fixedCount + keptNorms.iterator.takeWhile(_.changed == 0).size

          val (changed1, branches1a, fixedCount1a, lastIf1) =
            rewriteTrailingGuardPair(branches1, fixedCount1) match {
              case Some((rewritten, lastIf1)) =>
                (
                  changed0 + 1,
                  rewritten,
                  fixedCount1.min(branches1.length - 2),
                  lastIf1
                )
              case None =>
                (changed0, branches1, fixedCount1, None)
            }

          val a1 = if (argFixed) arg else normalize1(None, arg, scope).get
          rewriteLeadingWildcardGuard(a1, branches1a) match {
            case Some(rewritten) =>
              normalize1(namerec, rewritten, scope)
            case None =>
              if (changed1 == 0) {
                val m1 = Match(m.matchKind, a1, branchesNel, tag)
                Impl.maybeEvalMatch(m1, scope, totalityCheck) match {
                  case None =>
                    // if only the arg changes, there
                    // is no need to rerun the normalization
                    // because normalization of branches
                    // does not depend on the arg
                    if (firstBranches.isDefined && (a1 eq arg)) None
                    else Some(m1)
                  case Some(m2) =>
                    // TODO: we may not have a proof that m2 is smaller
                    // than m1. requiring m2.size < m1.size fails some tests
                    // we can possibly simplify this now:
                    normalize1(namerec, m2, scope)
                }
              } else {
                // there has been some change, so
                // see if that unlocked any new changes
                loop(a1, a1 eq arg, branches1a, fixedCount1a, lastIf1, None)
              }
          }
      }
    }

    loop(
      m.arg,
      argFixed,
      m.branches.toList.toVector,
      fixedCount,
      None,
      Some(m.branches)
    )
  }

  /** Normalize with no type environment. A rewrite that needs the fields of a
    * constructor, such as one that removes a constructor pattern, does not
    * apply.
    */
  def normalize[A: Eq](te: TypedExpr[A]): Option[TypedExpr[A]] =
    normalize(te, TypeEnv.empty)

  def normalize[A: Eq](
      te: TypedExpr[A],
      typeEnv: TypeEnv[Kind.Arg]
  ): Option[TypedExpr[A]] = {
    given NormCtx = NormCtx(typeEnv)
    val norm0 = normalize1(None, te, emptyScope).get
    val norm1 =
      unshadowInlineBinders(shareImmutableValues(norm0, None), Set.empty)
    Option.unless((norm1: TypedExpr[A]) === te)(norm1)
  }

  private object Impl {

    def scopeMatches[A](
        names: Set[Bindable],
        scope: Scope[A],
        scope1: Scope[A]
    ): Boolean =
      names.forall { b =>
        (scope.getLocalBinding(b), scope1.getLocalBinding(b)) match {
          case (None, None)                       => true
          case (Some(Left(id1)), Some(Left(id2))) =>
            // the same lambda, pattern or loop binding (see ScopeBinding)
            id1 == id2
          case (Some(Right((r1, t1, s1))), Some(Right((r2, t2, s2)))) =>
            (r1 == r2) &&
            TypedExpr.eqTypedExpr(using Eq.allEqual[A]).eqv(t1, t2) &&
            scopeMatches(t1.freeVarsDup.toSet, s1, s2)
          case _ => false
        }
      }

    // A lambda, possibly under type wrappers that instantiate to one.
    object DirectLambdaExpr {
      def unapply[A](te: TypedExpr[A])(using
          ctx: NormCtx
      ): Option[
        (
            List[(Type.Var.Bound, Kind)],
            NonEmptyList[(Bindable, Type)],
            TypedExpr[A],
            A
        )
      ] =
        te match {
          case Annotation(
                DirectLambdaExpr((h :: t), args, ex, tag),
                rho: Type.Rho,
                qev
              ) =>
            val body = AnnotatedLambda(args, ex, tag)
            val quant = Quantification.ForAll(NonEmptyList(h, t))
            val asGen = Generic(quant, body)

            TypedExpr.instantiateTo(asGen, rho, qev) match {
              case AnnotatedLambda(a, e, t) => Some((Nil, a, e, t))
              case Generic(
                    Quantification.ForAll(nel),
                    AnnotatedLambda(a, e, t)
                  ) =>
                Some((nel.toList, a, e, t))
              case _ => None
            }
          case Generic(
                Quantification.ForAll(frees),
                DirectLambdaExpr(f1, args, ex, tag)
              ) =>
            Some((frees.toList ::: f1, args, ex, tag))
          case AnnotatedLambda(args, expr, ltag) =>
            Some((Nil, args, expr, ltag))
          case _ =>
            None
        }
    }

    object ResolveToLambda {
      // Bare function-value references stay conservative; the richer
      // call-site benefit model runs separately for actual applications.
      inline val MaxGlobalReferenceSize = 10
      inline val MaxLocalReferenceSize = 0

      // The lambda te is, up to type wrappers, looking through small
      // non-recursive bindings in scope.
      //
      // TODO: don't we need to worry about the type environment for locals? They
      // can also capture type references to outer Generics
      def apply[A](te: TypedExpr[A], scope: Scope[A])(using
          ctx: NormCtx
      ): Option[
        (
            List[(Type.Var.Bound, Kind)],
            NonEmptyList[(Bindable, Type)],
            TypedExpr[A],
            A
        )
      ] =
        te match {
          case Annotation(inner, rho: Type.Rho, qev) =>
            ResolveToLambda(inner, scope) match {
              case Some((h :: t, args, ex, tag)) =>
                val body = AnnotatedLambda(args, ex, tag)
                val quant = Quantification.ForAll(NonEmptyList(h, t))
                val asGen = Generic(quant, body)

                TypedExpr.instantiateTo(asGen, rho, qev) match {
                  case AnnotatedLambda(a, e, t) => Some((Nil, a, e, t))
                  case Generic(
                        Quantification.ForAll(nel),
                        AnnotatedLambda(a, e, t)
                      ) =>
                    Some((nel.toList, a, e, t))
                  case _ => None
                }
              case _ => None
            }
          case Generic(Quantification.ForAll(frees), inner) =>
            ResolveToLambda(inner, scope).map { case (f1, args, ex, tag) =>
              (frees.toList ::: f1, args, ex, tag)
            }
          case AnnotatedLambda(args, expr, ltag) =>
            Some((Nil, args, expr, ltag))
          case Global(p, n: Bindable, _, _) =>
            scope.getGlobal(p, n).flatMap {
              // Keep global alias inlining conservative and only for small values.
              case (RecursionKind.NonRecursive, te, scope1)
                  if te.size <= MaxGlobalReferenceSize =>
                // we can't just replace variables if the scopes don't match.
                // we could also repair the scope by making a let binding
                // for any names that don't match (which has to be done recursively
                ResolveToLambda(te, scope1).filter { case (_, args, expr, _) =>
                  isScopeSafeGlobalInline(args, expr, scope, scope1)
                }
              case _ => None
            }
          case Local(nm, _, _) =>
            resolveLocal(nm, scope)
          case _ => None
        }

      // Every expression has size at least 1, so with a budget of 0 this
      // is None at compile time, without a scope lookup.
      private inline def resolveLocal[A](nm: Bindable, scope: Scope[A])(using
          NormCtx
      ): Option[
        (
            List[(Type.Var.Bound, Kind)],
            NonEmptyList[(Bindable, Type)],
            TypedExpr[A],
            A
        )
      ] =
        inline if (MaxLocalReferenceSize >= 1)
          scope.getLocal(nm).flatMap {
            // Keep local alias inlining conservative to avoid repeated blowups.
            case (RecursionKind.NonRecursive, te, scope1)
                if te.size <= MaxLocalReferenceSize =>
              // we can't just replace variables if the scopes don't match.
              // we could also repair the scope by making a let binding
              // for any names that don't match (which has to be done recursively
              ResolveToLambda(te, scope1).filter { case (_, args, expr, _) =>
                isScopeSafeGlobalInline(args, expr, scope, scope1)
              }
            case _ => None
          }
        else None

      private def isScopeSafeGlobalInline[A](
          lamArgs: NonEmptyList[(Bindable, Type)],
          body: TypedExpr[A],
          scope: Scope[A],
          scope1: Scope[A]
      ): Boolean =
        scopeMatches(
          body.freeVarsDup.toSet -- lamArgs.iterator.map(_._1),
          scope,
          scope1
        )

      private def parameterDemandSummary[A](
          lamArgs: NonEmptyList[(Bindable, Type)],
          body: TypedExpr[A]
      ): Vector[InlineBenefitModel.ParamSummary] = {
        val args = lamArgs.toList.map(_._1)
        val indexOf = args.zipWithIndex.toMap
        val totalUses = Array.fill(args.length)(0)
        val eagerUses = Array.fill(args.length)(0)
        val branchOnlyUses = Array.fill(args.length)(0)
        val directCalleeUses = Array.fill(args.length)(0)
        val nonDirectCalleeUses = Array.fill(args.length)(0)
        val cheapPositionUses = Array.fill(args.length)(0)

        inline def record(
            name: Bindable,
            branchOnly: Boolean,
            directCallee: Boolean,
            insideLambda: Boolean,
            cheapContext: Boolean
        ): Unit =
          indexOf.get(name) match {
            case Some(idx) =>
              totalUses(idx) += 1
              if (branchOnly && !insideLambda) branchOnlyUses(idx) += 1
              else eagerUses(idx) += 1
              if (directCallee && !insideLambda) directCalleeUses(idx) += 1
              else nonDirectCalleeUses(idx) += 1
              if (cheapContext) cheapPositionUses(idx) += 1
            case None =>
              ()
          }

        case class LoopState(
            node: TypedExpr[A],
            branchOnly: Boolean,
            directCallee: Boolean,
            insideLambda: Boolean,
            cheapContext: Boolean,
            shadowed: Set[Bindable]
        )

        @annotation.tailrec
        def loop(todo: List[LoopState]): Unit =
          todo match {
            case LoopState(
                  node,
                  branchOnly,
                  directCallee,
                  insideLambda,
                  cheapContext,
                  shadowed
                ) :: tail =>
              node match {
                case Local(name, _, _) if !shadowed(name) =>
                  record(
                    name,
                    branchOnly,
                    directCallee,
                    insideLambda,
                    cheapContext
                  )
                  loop(tail)
                case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
                  loop(tail)
                case Generic(_, in) =>
                  loop(
                    LoopState(
                      in,
                      branchOnly,
                      directCallee,
                      insideLambda,
                      cheapContext,
                      shadowed
                    ) :: tail
                  )
                case Annotation(in, _, _) =>
                  loop(
                    LoopState(
                      in,
                      branchOnly,
                      directCallee,
                      insideLambda,
                      cheapContext,
                      shadowed
                    ) :: tail
                  )
                case AnnotatedLambda(args0, lamBody, _) =>
                  loop(
                    LoopState(
                      lamBody,
                      branchOnly = false,
                      directCallee = false,
                      insideLambda = true,
                      cheapContext = false,
                      shadowed = shadowed ++ args0.iterator.map(_._1)
                    ) :: tail
                  )
                case App(appFn, appArgs, _, _) =>
                  val argStates =
                    appArgs.toList.foldRight(tail) { (argExpr, acc) =>
                      LoopState(
                        argExpr,
                        branchOnly,
                        directCallee = false,
                        insideLambda,
                        cheapContext = false,
                        shadowed
                      ) :: acc
                    }
                  loop(
                    LoopState(
                      appFn,
                      branchOnly,
                      directCallee = true,
                      insideLambda,
                      cheapContext = false,
                      shadowed
                    ) :: argStates
                  )
                case Let(arg, expr, in, rec, _) =>
                  val shadowedIn = shadowed + arg
                  val shadowedExpr =
                    if (rec.isRecursive) shadowedIn else shadowed
                  loop(
                    LoopState(
                      expr,
                      branchOnly,
                      directCallee = false,
                      insideLambda,
                      cheapContext = false,
                      shadowedExpr
                    ) ::
                      LoopState(
                        in,
                        branchOnly,
                        directCallee = false,
                        insideLambda,
                        cheapContext,
                        shadowedIn
                      ) ::
                      tail
                  )
                case Loop(args0, loopBody, _) =>
                  val initStates =
                    args0.toList.foldRight(tail) { case ((_, initExpr), acc) =>
                      LoopState(
                        initExpr,
                        branchOnly,
                        directCallee = false,
                        insideLambda,
                        cheapContext = false,
                        shadowed
                      ) :: acc
                    }
                  loop(
                    LoopState(
                      loopBody,
                      branchOnly,
                      directCallee = false,
                      insideLambda,
                      cheapContext = false,
                      shadowed = shadowed ++ args0.iterator.map(_._1)
                    ) :: initStates
                  )
                case Recur(recurArgs, _, _) =>
                  loop(
                    recurArgs.toList.foldRight(tail) { (argExpr, acc) =>
                      LoopState(
                        argExpr,
                        branchOnly,
                        directCallee = false,
                        insideLambda,
                        cheapContext = false,
                        shadowed
                      ) :: acc
                    }
                  )
                case Match(matchArg, branches, _) =>
                  val branchStates =
                    branches.toList.foldRight(tail) {
                      case (Branch(p, guard, expr), acc) =>
                        val shadowed1 = shadowed ++ p.names
                        val acc1 =
                          LoopState(
                            expr,
                            branchOnly = true,
                            directCallee = false,
                            insideLambda,
                            cheapContext = false,
                            shadowed1
                          ) :: acc
                        guard.fold(acc1) { g =>
                          LoopState(
                            g,
                            branchOnly = false,
                            directCallee = false,
                            insideLambda,
                            cheapContext = false,
                            shadowed1
                          ) :: acc1
                        }
                    }
                  loop(
                    LoopState(
                      matchArg,
                      branchOnly,
                      directCallee = false,
                      insideLambda,
                      cheapContext = true,
                      shadowed
                    ) :: branchStates
                  )
              }
            case Nil =>
              ()
          }

        loop(
          LoopState(
            body,
            branchOnly = false,
            directCallee = false,
            insideLambda = false,
            cheapContext = false,
            shadowed = Set.empty
          ) :: Nil
        )

        Vector.tabulate(args.length) { idx =>
          InlineBenefitModel.ParamSummary(
            totalUses = totalUses(idx),
            eagerUses = eagerUses(idx),
            branchOnlyUses = branchOnlyUses(idx),
            directCalleeUses = directCalleeUses(idx),
            nonDirectCalleeUses = nonDirectCalleeUses(idx),
            cheapPositionUses = cheapPositionUses(idx)
          )
        }
      }

      private def isCheapArgument[A](argExpr: TypedExpr[A]): Boolean =
        Impl.isSimple(argExpr, lambdaSimple = true)

      private def isKnownArgumentValue[A](argExpr: TypedExpr[A]): Boolean =
        stripTypeWrappers(argExpr) match {
          case Literal(_, _, _) =>
            true
          case Global(_, _: Constructor, _, _) =>
            true
          case App(fn, _, _, _) =>
            stripTypeWrappers(fn) match {
              case Global(_, _: Constructor, _, _) =>
                true
              case _ =>
                false
            }
          case _ =>
            false
        }

      private def isKnownDirectCallee[A](
          argExpr: TypedExpr[A],
          scope: Scope[A]
      )(using
          NormCtx
      ): Boolean =
        ResolveToLambda(argExpr, scope).nonEmpty ||
          (stripTypeWrappers(argExpr) match {
            case Global(_, _: Bindable, _, _) |
                Global(_, _: Constructor, _, _) =>
              true
            case _ =>
              false
          })

      private def isDirectForwardedValue[A](argExpr: TypedExpr[A]): Boolean =
        stripTypeWrappers(argExpr) match {
          case Local(_, _, _) => true
          case _              => false
        }

      @annotation.tailrec
      private def exposesFollowOnReduction[A](body: TypedExpr[A]): Boolean =
        stripTypeWrappers(body) match {
          case App(fn, args, _, _)
              if args.forall(isDirectForwardedValue) &&
                (stripTypeWrappers(fn) match {
                  case Global(_, _: Bindable, _, _) |
                      Global(_, _: Constructor, _, _) | Local(_, _, _) =>
                    true
                  case _ =>
                    false
                }) =>
            true
          case Let(_, expr, in, RecursionKind.NonRecursive, _)
              if Impl.isSimple(expr, lambdaSimple = true) =>
            exposesFollowOnReduction(in)
          case _ =>
            false
        }

      @annotation.tailrec
      private def exposesBranching[A](body: TypedExpr[A]): Boolean =
        stripTypeWrappers(body) match {
          case Match(_, _, _) =>
            true
          case Let(_, expr, in, RecursionKind.NonRecursive, _)
              if Impl.isSimple(expr, lambdaSimple = true) =>
            exposesBranching(in)
          case _ =>
            false
        }

      private def shouldInlineResolvedCall[A](
          lamArgs: NonEmptyList[(Bindable, Type)],
          body: TypedExpr[A],
          callArgs: NonEmptyList[TypedExpr[A]],
          calleeWeight: Int,
          scope: Scope[A]
      )(using NormCtx): Boolean =
        if (calleeWeight > InlineBenefitModel.MaxCallWeightBudget) false
        else
          InlineBenefitModel.shouldInlineCall(
            InlineBenefitModel.CallSiteSummary(
              calleeWeight = calleeWeight,
              containsLoopLike = containsLoopOrRecur(body),
              exposesBranching = exposesBranching(body),
              exposesFollowOnReduction = exposesFollowOnReduction(body),
              // What a lambda captures is decided when Matchless lowers
              // it, so only GlobalInlining can count these.
              makesClosureStatic = false,
              movesLambdaIntoClosure = false,
              args = parameterDemandSummary(lamArgs, body).iterator
                .zip(callArgs.iterator)
                .map { case (demand, argExpr) =>
                  InlineBenefitModel.ArgSummary(
                    demand = demand,
                    isCheap = isCheapArgument(argExpr),
                    resolvesToLambda = ResolveToLambda(argExpr, scope).nonEmpty,
                    isKnownDirectCallee = isKnownDirectCallee(argExpr, scope),
                    isKnownValue = isKnownArgumentValue(argExpr)
                  )
                }
                .toVector
            )
          )

      private def resolveReferencedCallWithBenefit[A](
          resolved: (RecursionKind, TypedExpr[A], Scope[A]),
          callArgs: NonEmptyList[TypedExpr[A]],
          scope: Scope[A]
      )(using
          NormCtx
      ): Option[(NonEmptyList[(Bindable, Type)], TypedExpr[A], A)] =
        resolved match {
          case (RecursionKind.NonRecursive, te, scope1)
              if Type.freeBoundTyVars(te.getType :: Nil).isEmpty =>
            ResolveToLambda(te, scope1) match {
              case Some((Nil, args, body, ltag))
                  if args.length == callArgs.length &&
                    isScopeSafeGlobalInline(args, body, scope, scope1) &&
                    shouldInlineResolvedCall(
                      args,
                      body,
                      callArgs,
                      body.size,
                      scope
                    ) =>
                Some((args, body, ltag))
              case _ =>
                None
            }
          case _ =>
            None
        }

      private def resolveInstantiatedCalleeWithBenefit[A](
          callee: TypedExpr[A],
          callArgs: NonEmptyList[TypedExpr[A]],
          scope: Scope[A]
      )(using
          NormCtx
      ): Option[(NonEmptyList[(Bindable, Type)], TypedExpr[A], A)] =
        ResolveToLambda(callee, scope).collect {
          case (Nil, args, body, ltag)
              if (args.length == callArgs.length) &&
                shouldInlineResolvedCall(
                  args,
                  body,
                  callArgs,
                  body.size,
                  scope
                ) =>
            (args, body, ltag)
        }

      def resolveCalleeCallWithBenefit[A](
          callee: TypedExpr[A],
          callArgs: NonEmptyList[TypedExpr[A]],
          scope: Scope[A]
      )(using
          NormCtx
      ): Option[
        (NonEmptyList[(Bindable, Type)], TypedExpr[A], A, Option[CallProofs])
      ] =
        resolveInstantiatedCalleeWithBenefit(callee, callArgs, scope)
          .map { case (args, body, tag) =>
            (args, body, tag, Option.empty[CallProofs])
          }
          .orElse {
            stripTypeWrappers(callee) match {
              case Global(pack, name: Bindable, _, _) =>
                // This looks past the annotations on the callee to the
                // definition of the global. Where one of them widens the
                // function, its proof is what lets each argument be bound
                // at the type of its parameter.
                scope
                  .getGlobal(pack, name)
                  .flatMap(resolveReferencedCallWithBenefit(_, callArgs, scope))
                  .map { case (args, body, tag) =>
                    (args, body, tag, calleeCallProofs(callee))
                  }
              case _ =>
                None
            }
          }

      def containsLoopOrRecur[A](te: TypedExpr[A]): Boolean =
        te match {
          case Generic(_, in) =>
            containsLoopOrRecur(in)
          case Annotation(in, _, _) =>
            containsLoopOrRecur(in)
          case AnnotatedLambda(_, in, _) =>
            containsLoopOrRecur(in)
          case App(fn, args, _, _) =>
            containsLoopOrRecur(fn) || args.exists(containsLoopOrRecur)
          case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
            val (lets, tail) = TypedExpr.flattenLets(let)
            lets.exists { case (_, rhs, _) => containsLoopOrRecur(rhs) } ||
            containsLoopOrRecur(tail)
          case Let(_, expr, in, _, _) =>
            containsLoopOrRecur(expr) || containsLoopOrRecur(in)
          case Loop(_, _, _) | Recur(_, _, _) =>
            true
          case Match(arg, branches, _) =>
            containsLoopOrRecur(arg) || branches.exists {
              case Branch(_, guard, branchExpr) =>
                guard.exists(containsLoopOrRecur) ||
                containsLoopOrRecur(branchExpr)
            }
          case Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _) =>
            false
        }
    }
    final def isSimpleNotTail[A](
        ex: TypedExpr[A],
        lambdaSimple: Boolean
    ): Boolean =
      isSimple(ex, lambdaSimple)

    @annotation.tailrec
    final def isSimple[A](ex: TypedExpr[A], lambdaSimple: Boolean): Boolean =
      ex match {
        case Literal(_, _, _) | Local(_, _, _) | Global(_, _, _, _) => true
        case App(_, _, _, _)                                        => false
        case Annotation(t, _, _)      => isSimple(t, lambdaSimple)
        case Generic(_, t)            => isSimple(t, lambdaSimple)
        case AnnotatedLambda(_, _, _) =>
          // maybe inline lambdas so we can possibly
          // apply (x -> f)(g) => let x = g in f
          lambdaSimple
        case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          lets.forall { case (_, rhs, _) =>
            isSimpleNotTail(rhs, lambdaSimple)
          } && isSimple(tail, lambdaSimple)
        case Let(_, ex, in, _, _) =>
          isSimpleNotTail(ex, lambdaSimple) && isSimple(in, lambdaSimple)
        case Loop(_, _, _) | Recur(_, _, _) =>
          false
        case Match(arg, branches, _) =>
          branches.tail.isEmpty && isSimpleNotTail(arg, lambdaSimple) && {
            // match f: case p: r
            // is the same as
            // let p = f in r
            val rest = branches.head.expr
            isSimple(rest, lambdaSimple)
          }
      }

    sealed abstract class EvalResult[A]
    object EvalResult {
      case class Cons[A](
          pack: PackageName,
          cons: Constructor,
          args: List[TypedExpr[A]]
      ) extends EvalResult[A]
      case class Constant[A](lit: Lit) extends EvalResult[A]
    }

    object FnArgs {
      def unapply[A](
          te: TypedExpr[A]
      ): Option[(TypedExpr[A], NonEmptyList[TypedExpr[A]], Type)] =
        te match {
          case App(fn, args, result, _) => Some((fn, args, result))
          case _                        => None
        }
    }

    private def retypeEvaluatedValue[A](
        result: EvalResult[A],
        asType: Type,
        totalityCheck: TotalityCheck
    )(using ctx: NormCtx): Option[EvalResult[A]] =
      result match {
        case lit @ EvalResult.Constant(value) =>
          if (asType.sameAs(Type.getTypeOf(value))) Some(lit)
          else None
        case EvalResult.Cons(pack, cons, args) =>
          totalityCheck.inEnv.getConstructor(pack, cons).flatMap {
            case (dt, ctor) =>
              dt.extractTypeArgs(asType).flatMap { typeArgs =>
                dt.instantiateConstructorFieldTypes(ctor, typeArgs).flatMap {
                  fieldTypes =>
                    if (fieldTypes.lengthCompare(args.length) == 0)
                      // An argument is used at its field's type when it has
                      // that type or an instance of it. A constructor's own
                      // type parameter is not in `asType`, so a field that
                      // mentions one has no type here, and neither does a
                      // field whose widening needs more than an instance.
                      args
                        .zip(fieldTypes)
                        .traverse { case (arg, tpe) =>
                          ctx.widened(arg, tpe)
                        }
                        .map(EvalResult.Cons(pack, cons, _))
                    else None
                }
              }
          }
      }

    // The constructor arguments of a result are expressions in the scope it
    // was evaluated in. Callers use them in `to`, so the names they read must
    // mean the same there.
    private def resultIn[A](
        result: EvalResult[A],
        from: Scope[A],
        to: Scope[A]
    ): Option[EvalResult[A]] =
      result match {
        case EvalResult.Cons(_, _, args)
            if !scopeMatches(TypedExpr.freeVarsSet(args).toSet, from, to) =>
          None
        case _ => Some(result)
      }

    /** Evaluate te to a constructor or literal. The arguments of a constructor
      * are expressions in `scope`.
      */
    def evaluate[A: Eq](
        te: TypedExpr[A],
        scope: Scope[A],
        totalityCheck: TotalityCheck
    )(using NormCtx): Option[EvalResult[A]] =
      te match {
        case Literal(lit, _, _) => Some(EvalResult.Constant(lit))
        case Local(b, _, _)     =>
          scope.getLocal(b).flatMap {
            case (RecursionKind.NonRecursive, t, s) =>
              // local values may have free values defined in
              // their scope. we could handle these with let bindings
              if (scopeMatches(t.freeVarsDup.toSet, s, scope))
                evaluate(t, s, totalityCheck).flatMap(resultIn(_, s, scope))
              else None
            case _ => None
          }
        case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          val scope1 = lets.foldLeft(scope) { case (accScope, (arg, expr, _)) =>
            accScope.updated(arg, (RecursionKind.NonRecursive, expr, accScope))
          }
          // the result can read the let-bound names, which are not in scope
          evaluate(tail, scope1, totalityCheck).flatMap(
            resultIn(_, scope1, scope)
          )
        case FnArgs(fn, args, resultTpe0) =>
          val resultTpe = Type.normalize(resultTpe0)
          evaluate(fn, scope, totalityCheck).map {
            case EvalResult.Cons(p, c, ahead) =>
              val cons = EvalResult.Cons(p, c, ahead ::: args.toList)
              retypeEvaluatedValue(cons, resultTpe, totalityCheck).getOrElse(
                cons
              )
            // $COVERAGE-OFF$
            case EvalResult.Constant(c) =>
              // this really shouldn't happen,
              sys.error(
                s"unreachable: cannot apply a constant: $te => ${fn.repr} => $c"
              )
            // $COVERAGE-ON$
          }
        case Global(pack, cons: Constructor, _, _) =>
          Some(EvalResult.Cons(pack, cons, Nil))
        case Global(pack, n: Bindable, _, _) =>
          scope.getGlobal(pack, n).flatMap {
            case (RecursionKind.NonRecursive, t, s) =>
              // Global values never have free values,
              // so it is safe to substitute into our current scope
              evaluate(t, s, totalityCheck)
            case _ => None
          }
        case Generic(q, in) =>
          // Folding a match moves these fields into the caller. A field
          // that mentions a binder of this Generic must stay in its scope.
          // (A literal has no fields. Its type has no type variable, so
          // normalization has removed any Generic around one before this.)
          val bound = q.vars.iterator.map(_._1: Type.Var).toSet
          evaluate(in, scope, totalityCheck).filterNot(PartialFunction.cond(_) {
            case EvalResult.Cons(_, _, fields) =>
              fields.exists(_.freeTyVars.exists(bound))
          })
        case Annotation(te0, tpe0, _) =>
          val tpe = Type.normalize(tpe0)
          if (tpe.sameAs(te0.getType)) evaluate(te0, scope, totalityCheck)
          else
            stripTypeWrappers(te0) match {
              case Global(_, _: Constructor, _, _) =>
                evaluate(te0, scope, totalityCheck)
              case _ =>
                evaluate(te0, scope, totalityCheck).flatMap(
                  retypeEvaluatedValue(_, tpe, totalityCheck)
                )
            }
        case m @ Match(_, _, _) =>
          maybeEvalMatch(m, scope, totalityCheck)
            .flatMap(evaluate(_, scope, totalityCheck))
        case _ =>
          None
      }

    type Pat = Pattern[(PackageName, Constructor), Type]
    type Branch[A] = TypedExpr.Branch[A]

    def maybeEvalMatch[A: Eq](
        m: Match[? <: A],
        scope: Scope[A],
        totalityCheck: TotalityCheck
    )(using ctx: NormCtx): Option[TypedExpr[A]] = {
      def evalBool(te: TypedExpr[A]): Option[Boolean] = {
        val te1: TypedExpr[A] =
          te match {
            case m1 @ Match(_, _, _) =>
              maybeEvalMatch(m1, scope, totalityCheck).getOrElse(te)
            case _ =>
              te
          }

        boolConst(te1).orElse {
          evaluate(te1, scope, totalityCheck).flatMap {
            case EvalResult.Cons(
                  PackageName.PredefName,
                  PredefNames.True,
                  Nil
                ) =>
              Some(true)
            case EvalResult.Cons(
                  PackageName.PredefName,
                  PredefNames.False,
                  Nil
                ) =>
              Some(false)
            case _ =>
              None
          }
        }
      }

      // These evaluate a guard on the first match of a branch's pattern
      // only. When a pattern can match in several ways and the guard reads
      // its names, a failed guard tries the next match, so leave the
      // branch to the runtime match.
      def guardSeesOneMatch(br: Branch[A]): Boolean =
        br.guard match {
          case None    => true
          case Some(g) =>
            !br.pattern.hasChoice || {
              val gFree = g.freeVarsDup.toSet
              !br.pattern.names.exists(gFree)
            }
        }

      // Projecting constructor arguments or literals discards the pattern.
      // For a constructor, typedFields gives the names the types the
      // pattern gave them. A literal has no such step, so there the match
      // stays when a pattern changes a type.
      lazy val changesTypes =
        m.branches.exists(b => requiresPatternScope(m.arg.getType, b.pattern))
      evaluate(m.arg, scope, totalityCheck)
        .filter {
          case EvalResult.Constant(_)   => !changesTypes
          case EvalResult.Cons(_, _, _) => true
        }
        .flatMap {
          case EvalResult.Cons(p, c, args) =>
            @annotation.tailrec
            def matchesAll(pat: Pat): Boolean =
              pat match {
                case Pattern.WildCard | Pattern.Var(_) => true
                case Pattern.Annotation(inner, _)      => matchesAll(inner)
                case Pattern.Named(_, inner)           => matchesAll(inner)
                case _                                 => false
              }

            // matches every value and gives it no name
            @annotation.tailrec
            def ignores(pat: Pat): Boolean =
              pat match {
                case Pattern.WildCard             => true
                case Pattern.Annotation(inner, _) => ignores(inner)
                case _                            => false
              }

            // The Option signals we can't complete
            def filterPatAgainst(
                pat: Pat,
                evaluated: EvalResult[A]
            ): Option[Option[Pat]] =
              pat match {
                case ps @ Pattern.PositionalStruct((p0, c0), args0) =>
                  evaluated match {
                    case EvalResult.Cons(p1, c1, args1) =>
                      if (
                        (p0 == p1) && (c0 == c1) && (args0.length == args1.length)
                      )
                        // Matching the outer constructor is not sufficient when the
                        // pattern has nested structure: we must verify the child
                        // patterns against the already-evaluated constructor args or
                        // normalization can commit to the wrong branch.
                        args0.iterator
                          .zip(args1.iterator)
                          .toList
                          .traverse { case (pat1, arg1) =>
                            // A pattern that matches every value needs no
                            // look at this one, which may not be a known
                            // value. But a pattern that names it binds the
                            // name to this expression at the match, and the
                            // constructor may be a shared value reached by
                            // name: `table = Box(f(x), 1)` matched in a
                            // function would compute `f(x)` on every call.
                            // So an expression that is named has to be one
                            // that costs nothing to repeat.
                            if (
                              ignores(pat1) || (matchesAll(pat1) && isSimple(
                                arg1,
                                lambdaSimple = true
                              ))
                            )
                              Some(Some(pat1))
                            else
                              evaluate(arg1, scope, totalityCheck).flatMap {
                                filterPatAgainst(pat1, _)
                              }
                          }
                          .map {
                            case filteredArgs
                                if filteredArgs.forall(_.nonEmpty) =>
                              Some(ps)
                            case _ =>
                              None
                          }
                      else Some(None) // we definitely don't match this branch
                    case EvalResult.Constant(_) =>
                      Some(None)
                  }
                case Pattern.Named(n, p) =>
                  filterPatAgainst(p, evaluated).map { p1 =>
                    p1.map(bp => Pattern.Named(n, bp))
                  }
                case Pattern.Annotation(p, tpe) =>
                  filterPatAgainst(p, evaluated).map(
                    _.map(Pattern.Annotation(_, tpe))
                  )
                case Pattern.Union(h, t) =>
                  (
                    filterPatAgainst(h, evaluated),
                    t.traverse(filterPatAgainst(_, evaluated))
                  )
                    .mapN { (optP1, p2s) =>
                      val flatP2s: List[Pat] = p2s.toList.flatten
                      optP1 match {
                        case None =>
                          flatP2s match {
                            case Nil    => None
                            case h :: t => Some(Pattern.union(h, t))
                          }
                        case Some(p1) => Some(Pattern.union(p1, flatP2s))
                      }
                    }
                case Pattern.WildCard | Pattern.Var(_) => Some(Some(pat))
                case Pattern.ListPat(_)                =>
                  // TODO some of these patterns we could evaluate
                  None
                case Pattern.Literal(litj) =>
                  evaluated match {
                    case EvalResult.Constant(li) =>
                      // -0.0 matches the pattern 0.0, so this is not ===
                      if (Lit.semanticEquals(li, litj)) Some(Some(pat))
                      else Some(None)
                    case EvalResult.Cons(_, _, _) =>
                      Some(None)
                  }
                case Pattern.StrPat(_) =>
                  None
              }

            object MaybeNamedStruct {
              def unapply(p: Pat): Option[(List[Bindable], List[Pat])] =
                p match {
                  case Pattern.Annotation(inner, _) =>
                    unapply(inner)
                  case Pattern.Named(n, MaybeNamedStruct(ns, pats)) =>
                    Some((n :: ns, pats))
                  case Pattern.PositionalStruct(_, pats) =>
                    Some((Nil, pats))
                  case Pattern.WildCard =>
                    Some((Nil, args.as(Pattern.WildCard)))
                  case Pattern.Var(n) =>
                    Some((n :: Nil, args.as(Pattern.WildCard)))
                  case _ =>
                    None
                }
            }

            // What bindConsPattern binds once the types `pat` changes are
            // accounted for: the value of its root names, each argument with
            // the pattern left to match it, and the branch.
            //
            // A name the pattern gives to a hidden type stands for a type the
            // arguments show: matching FlatMap(prev: Eval[h], fn: h -> Eval[c])
            // against FlatMap(e1: Eval[Int], e2: Int -> Eval[c]) has h = Int,
            // so the branch is used at Int. An annotation that picks an
            // instance of an argument widens that argument, with its proof. A
            // name for a nullary constructor is bound to the constructor.
            // None when some type is left unaccounted for.
            def typedFields(
                pat: Pat,
                binds: List[Bindable],
                pats: List[Pat],
                in: TypedExpr[A]
            ): Option[(TypedExpr[A], List[(TypedExpr[A], Pat)], TypedExpr[A])] =
              if (!requiresPatternScope(m.arg.getType, pat))
                Some((m.arg, args.zip(pats), in))
              else {
                val names = patternTypeNames(m.arg.getType, pat)
                val shown = args.zip(pats).foldLeft(Map.empty[Type.Var, Type]) {
                  case (known, (a, Pattern.Annotation(_, t))) =>
                    shownTypes(t, a.getType, names, known).getOrElse(known)
                  case (known, _) => known
                }
                val unshown = names.filterNot(shown.contains(_))
                // a hidden type that leaves the match is packed by a Generic
                // outside it, which this rewrite cannot reach
                val escapes = Type
                  .freeBoundTyVars(m.getType :: Nil)
                  .exists(shown.contains(_))
                val in1 = TypedExpr.substituteTypeVar(in, shown)
                if (escapes || mentions(in1, unshown)) None
                else {
                  def used(p: Pat): Pat =
                    if (shown.isEmpty) p
                    else p.mapType(Type.substituteVar(_, shown))

                  val fields = args.zip(pats).traverse { case (a, p0) =>
                    used(p0) match {
                      case p if !requiresPatternScope(a.getType, p) =>
                        Some((a, p))
                      case Pattern.Annotation(Pattern.Var(b), t) =>
                        ctx.widened(a, t).map((_, Pattern.Var(b): Pat))
                      case Pattern.Annotation(Pattern.WildCard, t) =>
                        ctx.widened(a, t).as((a, Pattern.WildCard: Pat))
                      case _ => None
                    }
                  }

                  @annotation.tailrec
                  def rootTyped(p: Pat): Boolean =
                    p match {
                      case Pattern.Annotation(inner, t) =>
                        ctx.same(
                          Type.substituteVar(t, shown),
                          m.arg.getType
                        ) && rootTyped(inner)
                      case Pattern.Named(_, inner) => rootTyped(inner)
                      case _                       => true
                    }
                  val root: Option[TypedExpr[A]] =
                    if (binds.isEmpty) Some(m.arg)
                    else if (!rootTyped(pat)) None
                    else if (args.isEmpty)
                      // the value is this nullary constructor
                      ctx
                        .constructorScheme(p, c)
                        .map(Global(p, c, _, m.arg.tag))
                    else Some(m.arg)

                  (root, fields).mapN((r, fs) => (r, fs, in1))
                }
              }

            def bindConsPattern(
                pat: Pat,
                in: TypedExpr[A]
            ): Option[TypedExpr[A]] =
              pat match {
                case MaybeNamedStruct(binds, pats) =>
                  typedFields(pat, binds, pats, in).flatMap(
                    bindTyped(binds, _, _, _)
                  )
                case _ => None
              }

            def bindTyped(
                binds: List[Bindable],
                root: TypedExpr[A],
                argPats: List[(TypedExpr[A], Pat)],
                in: TypedExpr[A]
            ): Option[TypedExpr[A]] = {
              def matchAll(
                  argPat: List[
                    (
                        TypedExpr[A],
                        Pattern[(PackageName, Constructor), Type]
                    )
                  ],
                  res: TypedExpr[A]
              ): TypedExpr[A] =
                argPat match {
                  case Nil            => res
                  case (a, p) :: tail =>
                    val tr = matchAll(tail, res)
                    p match {
                      case Pattern.WildCard =>
                        // we don't care about this value
                        tr
                      case Pattern.Var(b) =>
                        Let(b, a, tr, RecursionKind.NonRecursive, m.tag)
                      case _ =>
                        // This will get simplified later
                        Match(
                          m.matchKind,
                          a,
                          NonEmptyList
                            .one(Branch(p, None, tr)(using Region.empty)),
                          m.tag
                        )
                    }
                }

              // The result binds the root names, then each item's names in
              // order, and reads each item (and the root, for every root
              // name after the first) under the names bound before it. Bail
              // if one of those reads would see a name the pattern just
              // bound: in `match (0, y): case (y, b)`, b is the outer y.
              val rootReadOk =
                binds.lengthCompare(1) <= 0 || {
                  val rootFree = m.arg.freeVarsDup.toSet
                  !binds.init.exists(rootFree)
                }
              val itemReadsOk =
                argPats
                  .foldLeft(Option(binds.toSet)) {
                    case (None, _)             => None
                    case (Some(bound), (a, p)) =>
                      p match {
                        case Pattern.WildCard => Some(bound)
                        case _                =>
                          if (a.freeVarsDup.exists(bound)) None
                          else Some(bound ++ p.names)
                      }
                  }
                  .nonEmpty

              if (rootReadOk && itemReadsOk) {
                val res = matchAll(argPats, in)
                Some(
                  binds.foldRight(res)(
                    Let(_, root, _, RecursionKind.NonRecursive, m.tag)
                  )
                )
              } else None
            }

            m.branches
              .traverse { branch =>
                filterPatAgainst(branch.pattern, EvalResult.Cons(p, c, args))
                  .map((_, branch))
              }
              // if we can check all the branches for a match, maybe we can evaluate
              .flatMap { branches =>
                if (m.branches.exists(_.guardNode.nonEmpty)) {
                  @annotation.tailrec
                  def chooseBranch(
                      rem: List[(Option[Pat], Branch[A])]
                  ): Option[TypedExpr[A]] =
                    rem match {
                      case Nil =>
                        None
                      case (None, _) :: tail =>
                        chooseBranch(tail)
                      case (Some(pat), br) :: tail =>
                        val bodyExpr = bindConsPattern(pat, br.expr)
                        if (br.guardBindings.nonEmpty || !guardSeesOneMatch(br))
                          None
                        else
                          br.guard match {
                            case None =>
                              bodyExpr
                            case Some(guard) =>
                              bindConsPattern(pat, guard).flatMap(
                                evalBool
                              ) match {
                                case Some(true) =>
                                  bodyExpr
                                case Some(false) =>
                                  chooseBranch(tail)
                                case None =>
                                  None
                              }
                          }
                    }

                  chooseBranch(branches.toList)
                } else {
                  val candidates: List[(Pat, TypedExpr[A])] =
                    branches.collect { case (Some(p), br) => (p, br.expr) }

                  candidates match {
                    // $COVERAGE-OFF$
                    case Nil =>
                      // TODO hitting this looks like a bug
                      sys.error(
                        s"no branch matched in ${m.repr} matched: $p::$c(${args.map(_.repr)})"
                      )
                    // $COVERAGE-ON$
                    case (pat @ MaybeNamedStruct(_, pats), r) :: rest
                        if rest.isEmpty || pats.forall(totalityCheck.isTop) =>
                      // If there are no more items, or all inner patterns are total, we are done
                      // exactly one matches, this can be a sequential match
                      bindConsPattern(pat, r)
                    case h :: t =>
                      // more than one branch might match, wait till runtime
                      val m1 = Match(
                        m.matchKind,
                        m.arg,
                        NonEmptyList(h, t).map { case (pat, rhs) =>
                          Branch(pat, None, rhs)(using Region.empty)
                        },
                        m.tag
                      )
                      if ((m1: TypedExpr[A]) === m) None
                      else Some(m1)
                  }
                }
              }

          case EvalResult.Constant(li) =>

            def makeLet(
                p: Pattern[(PackageName, Constructor), Type]
            ): Option[List[(Bindable, Lit)]] =
              p match {
                case Pattern.Named(v, p) =>
                  makeLet(p).map((v, li) :: _)
                case Pattern.WildCard => Some(Nil)
                case Pattern.Var(v)   =>
                  Some((v, li) :: Nil)
                case Pattern.Annotation(p, _) => makeLet(p)
                case Pattern.Literal(litj)    =>
                  // -0.0 matches the pattern 0.0, so this is not ===
                  if (Lit.semanticEquals(li, litj)) Some(Nil)
                  else None
                case Pattern.Union(h, t) =>
                  (h :: t).toList.iterator.map(makeLet).reduce(_.orElse(_))
                case sp @ Pattern.StrPat(_) =>
                  li match {
                    case Lit.Str(str) =>
                      StrPart.matchPattern(str, sp)
                    // $COVERAGE-OFF$ these are ill-typed so should be unreachable
                    case _ => None
                  }

                case Pattern.PositionalStruct(_, _) | Pattern.ListPat(_) =>
                  //
                  None
                // $COVERAGE-ON$
              }

            def bindLiteralPattern(
                pat: Pat,
                in: TypedExpr[A]
            ): Option[TypedExpr[A]] =
              makeLet(pat).map { binds =>
                binds.foldRight(in) { case ((n, lit), r) =>
                  val te = Literal[A](lit, Type.getTypeOf(lit), m.arg.tag)
                  Let(n, te, r, RecursionKind.NonRecursive, m.tag)
                }
              }

            @annotation.tailrec
            def chooseBranch(rem: List[Branch[A]]): Option[TypedExpr[A]] =
              rem match {
                case Nil =>
                  None
                case br :: tail =>
                  val pat = br.pattern
                  val rhs = br.expr
                  bindLiteralPattern(pat, rhs) match {
                    case None =>
                      chooseBranch(tail)
                    case Some(body) =>
                      if (br.guardBindings.nonEmpty || !guardSeesOneMatch(br))
                        None
                      else
                        br.guard match {
                          case None =>
                            Some(body)
                          case Some(g) =>
                            bindLiteralPattern(pat, g).flatMap(evalBool) match {
                              case Some(true) =>
                                Some(body)
                              case Some(false) =>
                                chooseBranch(tail)
                              case None =>
                                None
                            }
                        }
                  }
              }

            chooseBranch(m.branches.toList)
        }
    }

    sealed abstract class IntAlgebraic[A] {
      lazy val toTypedExpr: TypedExpr[A] = {
        import IntAlgebraic._

        this match {
          case Add(left, right, addFn, tag) =>
            App(
              addFn,
              NonEmptyList(left.toTypedExpr, right.toTypedExpr :: Nil),
              Type.IntType,
              tag
            )
          case Times(left, right, timesFn, tag) =>
            App(
              timesFn,
              NonEmptyList(left.toTypedExpr, right.toTypedExpr :: Nil),
              Type.IntType,
              tag
            )
          case Sub(left, right, subFn, tag) =>
            App(
              subFn,
              NonEmptyList(left.toTypedExpr, right.toTypedExpr :: Nil),
              Type.IntType,
              tag
            )
          case LiteralInt(bi, tag) =>
            Literal(Lit.Integer(bi), Type.IntType, tag)
          case OpaqueInt(intValue) => intValue
        }
      }

      def tag: A
    }
    object IntAlgebraic {
      case class Add[A](
          left: IntAlgebraic[A],
          right: IntAlgebraic[A],
          addFn: TypedExpr[A],
          tag: A
      ) extends IntAlgebraic[A]
      case class Times[A](
          left: IntAlgebraic[A],
          right: IntAlgebraic[A],
          timesFn: TypedExpr[A],
          tag: A
      ) extends IntAlgebraic[A]
      case class Sub[A](
          left: IntAlgebraic[A],
          right: IntAlgebraic[A],
          subFn: TypedExpr[A],
          tag: A
      ) extends IntAlgebraic[A]
      case class LiteralInt[A](bi: BigInteger, tag: A) extends IntAlgebraic[A]
      case class OpaqueInt[A](intValue: TypedExpr[A]) extends IntAlgebraic[A] {
        def tag: A = intValue.tag
      }

      def optimize[A](
          root: IntAlgebraic[A],
          te: TypedExpr[A]
      ): Option[TypedExpr[A]] =
        // The symbol table hashes and compares whole opaque operands. A
        // small arithmetic tree can contain a deeply nested operand.
        if (te.size > MaxSymbolTableInputSize) None
        else optimizeSmall(root, te)

      private def optimizeSmall[A](
          root: IntAlgebraic[A],
          te: TypedExpr[A]
      ): Option[TypedExpr[A]] = {

        case class Table(
            invert: Vector[TypedExpr[Unit]],
            toMap: Map[TypedExpr[Unit], (Int, NonEmptyList[TypedExpr[A]])],
            litTags: Map[BigInteger, A],
            rootTag: A
        ) {

          def idOf(te: TypedExpr[A]): (Table, Int) = {
            val teVoid = te.void
            toMap.get(teVoid) match {
              case Some((idx, nel)) =>
                // just add this one to the list
                val nel1 = te :: nel
                (copy(toMap = toMap.updated(teVoid, (idx, nel1))), idx)
              case None =>
                val invert1 = invert :+ teVoid
                val idx = invert.length
                val toMap1 = toMap.updated(teVoid, (idx, NonEmptyList(te, Nil)))
                (copy(invert = invert1, toMap = toMap1), idx)
            }
          }
          def typeExpr(idx: Int): TypedExpr[A] =
            // we should only call this for ids we have assigned. We could enforce this
            // by using an abstract type and provide the Hash[Idx] and Order[Idx] but it's
            // not needed
            toMap(invert(idx))._2.last

          def biTag(bi: BigInteger, tag: A): Table =
            // keep only the first tag we find, this is lossy
            copy(litTags =
              if (litTags.contains(bi)) litTags else (litTags.updated(bi, tag))
            )

          def tagForBi(bi: BigInteger): A =
            litTags.get(bi) match {
              case Some(a) => a
              case None    => rootTag
            }
          def tagFromUntagged(teu: TypedExpr[Unit]): A =
            toMap.get(teu) match {
              case Some((_, nel)) => nel.last.tag
              case None           =>
                // just use the root tag
                rootTag
            }
        }

        def emptyTable(root: TypedExpr[A]): Table = {
          val t0 = Table(Vector.empty, Map.empty, Map.empty, root.tag)
          // insert the root TypedExpr into the table
          val (t1, _) = t0.idOf(root)
          t1
        }

        def toExpr(
            ia: IntAlgebraic[A],
            table: Table
        ): (Table, RingOpt.Expr[Int]) =
          ia match {
            case Add(left, right, addFn, tag) =>
              val (te0, _) = table.idOf(addFn)
              val (te1, _) = te0.idOf(ia.toTypedExpr)
              val (te2, l) = toExpr(left, te1)
              val (te3, r) = toExpr(right, te2)
              (te3, l + r)
            case Times(left, right, timesFn, tag) =>
              val (te0, _) = table.idOf(timesFn)
              val (te1, _) = te0.idOf(ia.toTypedExpr)
              val (te2, l) = toExpr(left, te1)
              val (te3, r) = toExpr(right, te2)
              (te3, l * r)
            case Sub(left, right, subFn, tag) =>
              val (te0, _) = table.idOf(subFn)
              val (te1, _) = te0.idOf(ia.toTypedExpr)
              val (te2, l) = toExpr(left, te1)
              val (te3, r) = toExpr(right, te2)
              (te3, l - r)
            case LiteralInt(bi, tag) =>
              (table.biTag(bi, tag), RingOpt.canonInt(BigInt(bi)))
            case OpaqueInt(intValue) =>
              val (te1, idx) = table.idOf(intValue)
              (te1, RingOpt.Symbol(idx))
          }

        def toAlg(
            e: RingOpt.Expr[Int],
            table: Table
        ): IntAlgebraic[A] =
          e match {
            case RingOpt.Zero =>
              LiteralInt(BigInteger.ZERO, table.tagForBi(BigInteger.ZERO))
            case RingOpt.One =>
              LiteralInt(BigInteger.ONE, table.tagForBi(BigInteger.ONE))
            case RingOpt.Integer(toBigInt) =>
              val bi = toBigInt.bigInteger
              LiteralInt(bi, table.tagForBi(bi))
            case RingOpt.Symbol(idx) =>
              OpaqueInt(table.typeExpr(idx))
            case RingOpt.Add(pos, RingOpt.Neg(neg)) =>
              // pos + (-neg) == pos - neg
              val untaggedFn = Global(
                PackageName.PredefName,
                PredefNames.sub,
                Fn2Int,
                ()
              )
              val posIA = toAlg(pos, table)
              val negIA = toAlg(neg, table)
              val subTag = table.tagFromUntagged(untaggedFn)
              val subFn = untaggedFn.copy(tag = subTag)
              val fakeTagged = Sub(posIA, negIA, subFn, subTag)
              val realTag = table.tagFromUntagged(fakeTagged.toTypedExpr.void)
              Sub(posIA, negIA, subFn, realTag)
            case RingOpt.Add(RingOpt.Neg(neg), pos) =>
              // (-neg) + pos == pos - neg
              val untaggedFn = Global(
                PackageName.PredefName,
                PredefNames.sub,
                Fn2Int,
                ()
              )
              val posIA = toAlg(pos, table)
              val negIA = toAlg(neg, table)
              val subTag = table.tagFromUntagged(untaggedFn)
              val subFn = untaggedFn.copy(tag = subTag)
              val fakeTagged = Sub(posIA, negIA, subFn, subTag)
              val realTag = table.tagFromUntagged(fakeTagged.toTypedExpr.void)
              Sub(posIA, negIA, subFn, realTag)
            case RingOpt.Add(left, right) =>
              val untaggedFn = Global(
                PackageName.PredefName,
                PredefNames.add,
                Fn2Int,
                ()
              )
              val leftIA = toAlg(left, table)
              val rightIA = toAlg(right, table)
              val addTag = table.tagFromUntagged(untaggedFn)
              val addFn = untaggedFn.copy(tag = addTag)
              val fakeTagged = Add(leftIA, rightIA, addFn, addTag)
              val realTag = table.tagFromUntagged(fakeTagged.toTypedExpr.void)
              Add(leftIA, rightIA, addFn, realTag)
            case RingOpt.Mult(left, right) =>
              val untaggedFn = Global(
                PackageName.PredefName,
                PredefNames.mul,
                Fn2Int,
                ()
              )
              val leftIA = toAlg(left, table)
              val rightIA = toAlg(right, table)
              val timesTag = table.tagFromUntagged(untaggedFn)
              val timesFn = untaggedFn.copy(tag = timesTag)
              val fakeTagged = Times(leftIA, rightIA, timesFn, timesTag)
              val realTag = table.tagFromUntagged(fakeTagged.toTypedExpr.void)
              Times(leftIA, rightIA, timesFn, realTag)
            case neg @ RingOpt.Neg(_) =>
              toAlg(RingOpt.Add(RingOpt.Zero, neg), table)
          }

        def collectOpaque(
            ia: IntAlgebraic[A],
            acc: List[TypedExpr[A]]
        ): List[TypedExpr[A]] =
          ia match {
            case Add(l, r, _, _) =>
              collectOpaque(r, collectOpaque(l, acc))
            case Times(l, r, _, _) =>
              collectOpaque(r, collectOpaque(l, acc))
            case Sub(l, r, _, _) =>
              collectOpaque(r, collectOpaque(l, acc))
            case LiteralInt(_, _) =>
              acc
            case OpaqueInt(intValue) =>
              intValue :: acc
          }

        def replaceOpaque(
            ia: IntAlgebraic[A],
            repl: Map[TypedExpr[Unit], Bindable]
        ): IntAlgebraic[A] =
          ia match {
            case Add(l, r, addFn, tag) =>
              Add(replaceOpaque(l, repl), replaceOpaque(r, repl), addFn, tag)
            case Times(l, r, timesFn, tag) =>
              Times(
                replaceOpaque(l, repl),
                replaceOpaque(r, repl),
                timesFn,
                tag
              )
            case Sub(l, r, subFn, tag) =>
              Sub(replaceOpaque(l, repl), replaceOpaque(r, repl), subFn, tag)
            case LiteralInt(_, _) =>
              ia
            case OpaqueInt(intValue) =>
              repl.get(intValue.void) match {
                case None     => ia
                case Some(nm) =>
                  OpaqueInt(Local(nm, intValue.getType, intValue.tag))
              }
          }

        def dedupOpaque(ia: IntAlgebraic[A]): TypedExpr[A] = {
          val opaqueList = collectOpaque(ia, Nil).reverse
          if (opaqueList.isEmpty) ia.toTypedExpr
          else {
            val seen = scala.collection.mutable.LinkedHashMap
              .empty[TypedExpr[Unit], TypedExpr[A]]
            val counts = scala.collection.mutable.HashMap
              .empty[TypedExpr[Unit], Int]

            opaqueList.foreach { te =>
              val key = te.void
              if (!seen.contains(key)) seen.update(key, te)
              counts.updateWith(key) {
                case None    => Some(1)
                case Some(c) => Some(c + 1)
              }
            }

            val dupKeys = seen.iterator.collect {
              case (key, rep)
                  if (counts.getOrElse(key, 0) > 1) &&
                    !Impl.isSimple(rep, lambdaSimple = false) =>
                key
            }.toList

            if (dupKeys.isEmpty) ia.toTypedExpr
            else {
              val avoid = TypedExpr.allVarsSet(te :: Nil)
              val used = scala.collection.mutable.HashSet
                .empty[Bindable] ++ avoid
              val names = Identifier.Bindable.syntheticIterator

              def nextName(): Bindable = {
                var n = names.next()
                while (used(n)) n = names.next()
                used.add(n): Unit
                n
              }

              val bindings = dupKeys.map { key =>
                val nm = nextName()
                (key, nm, seen(key))
              }

              val repl = bindings.iterator.map { case (key, nm, _) =>
                (key, nm)
              }.toMap

              val ia1 = replaceOpaque(ia, repl)
              val te1 = ia1.toTypedExpr
              val bindsNel = NonEmptyList.fromListUnsafe(
                bindings.map { case (_, nm, expr) => (nm, expr) }
              )
              TypedExpr.letAllNonRec(bindsNel, te1, te.tag)
            }
          }
        }

        // One RingOpt pass over `cur`, whose TypedExpr is `curTE` and whose
        // erased TypedExpr is `curVoid` (only needed when RingOpt changes
        // something). None when the pass leaves the TypedExpr as it is;
        // otherwise the new tree and its erased TypedExpr.
        def rewriteOnce(
            cur: IntAlgebraic[A],
            curTE: TypedExpr[A],
            curVoid: => TypedExpr[Unit]
        ): Option[(IntAlgebraic[A], TypedExpr[Unit])] = {
          val (table, expr) = toExpr(cur, emptyTable(curTE))
          val norm = RingOpt.normalize(expr, RingWeights)

          if (cats.Hash[RingOpt.Expr[Int]].eqv(norm, expr)) {
            // the expression is exactly the same
            None
          } else {
            val ia1 = toAlg(norm, table)
            val void1 = ia1.toTypedExpr.void
            if (void1 === curVoid) {
              // since the AST of RingOpt isn't the same as TypedExpr
              // we can improve the RingOpt AST but the resulting TypedExpr
              // AST may be exactly the same. Unfortunately, this check
              // is safer to do.
              // for instance: 0 - x can be optimized to -x in RingOpt
              // but currently, the predef doesn't have negate, and just
              // uses sub to do this (which at codegen time we can always)
              // optimize into a negate at the top level as needed.
              None
            } else {
              Some((ia1, void1))
            }
          }
        }

        lazy val rootVoid = te.void

        // One pass is not enough: normalization runs again on what we return
        // (a match re-normalizes while any branch changes), and a second
        // RingOpt pass need not leave our output alone. RingOpt numbers the
        // opaque leaves in the order they first appear and breaks cost ties
        // by that order, so on a rearranged tree it can pick another form of
        // the same cost, and two forms can alternate forever. So repeat the
        // pass until it changes nothing, or until it gives a tree seen
        // before, and stop at that repeated tree: repeating from it goes
        // round the same cycle back to it, so optimizing our output again
        // returns None. `cur` came from rewriting `root` at least once,
        // `seen` holds the trees so far, newest first, ending with `root`,
        // and `passes` is how many more passes we may run. If the tree has
        // not settled after MaxRewrites passes, we keep `root` as it is,
        // which is also stable.
        @annotation.tailrec
        def loop(
            cur: IntAlgebraic[A],
            curVoid: TypedExpr[Unit],
            seen: List[TypedExpr[Unit]],
            passes: Int
        ): Option[IntAlgebraic[A]] =
          cur match {
            case LiteralInt(_, _) | OpaqueInt(_) =>
              // a leaf: there is nothing left to rewrite
              Some(cur)
            case _ if passes <= 0 =>
              None
            case _ =>
              rewriteOnce(cur, cur.toTypedExpr, curVoid) match {
                case None                   => Some(cur)
                case Some((next, nextVoid)) =>
                  if (seen.exists(_ === nextVoid)) {
                    // back at `root` means no change
                    if (nextVoid === rootVoid) None else Some(next)
                  } else loop(next, nextVoid, nextVoid :: seen, passes - 1)
              }
          }

        rewriteOnce(root, te, rootVoid)
          .flatMap { case (ia1, void1) =>
            loop(ia1, void1, void1 :: rootVoid :: Nil, MaxRewrites - 1)
          }
          .map(dedupOpaque)
      }

      // Each Int add, sub and mul is one call into the runtime, and on small
      // Ints a mul costs about what an add does (within about 25% in the C
      // runtime). So mult = 2: x * 2 still becomes x + x, but x * 3 stays
      // one mul instead of x + (x + x), and 2 * w + 2 * h becomes
      // 2 * (w + h) instead of w + (w + (h + h)).
      private val RingWeights = RingOpt.Weights(mult = 2, add = 1, neg = 1)
      private val MaxSymbolTableInputSize = 512
      // the most RingOpt passes one optimize call runs
      private val MaxRewrites = 16

      /** Rewrite each opaque leaf of `ia` with `fn`, which returns None for a
        * leaf it leaves as it is. A leaf that `fn` turns into Int arithmetic
        * joins the tree. None when `fn` changes no leaf.
        */
      def mapOpaque[A](
          ia: IntAlgebraic[A]
      )(fn: TypedExpr[A] => Option[TypedExpr[A]]): Option[IntAlgebraic[A]] = {
        def both(
            l: IntAlgebraic[A],
            r: IntAlgebraic[A]
        ): Option[(IntAlgebraic[A], IntAlgebraic[A])] =
          (mapOpaque(l)(fn), mapOpaque(r)(fn)) match {
            case (None, None) => None
            case (l1, r1)     => Some((l1.getOrElse(l), r1.getOrElse(r)))
          }

        ia match {
          case Add(l, r, addFn, tag) =>
            both(l, r).map { case (l1, r1) => Add(l1, r1, addFn, tag) }
          case Times(l, r, timesFn, tag) =>
            both(l, r).map { case (l1, r1) => Times(l1, r1, timesFn, tag) }
          case Sub(l, r, subFn, tag) =>
            both(l, r).map { case (l1, r1) => Sub(l1, r1, subFn, tag) }
          case LiteralInt(_, _) =>
            None
          case OpaqueInt(intValue) =>
            fn(intValue).map(v1 => unapply(v1).getOrElse(OpaqueInt(v1)))
        }
      }

      def unapply[A](te: TypedExpr[A]): Option[IntAlgebraic[A]] =
        te match {

          case App(
                addFn @ Global(
                  PackageName.PredefName,
                  Identifier.Name(PredefNames.add.asString),
                  Fn2Int,
                  _
                ),
                NonEmptyList(left, right :: _),
                _,
                tag
              ) =>
            val leftArg = unapply[A](left).getOrElse(OpaqueInt(left))
            val rightArg = unapply[A](right).getOrElse(OpaqueInt(right))
            Some(Add(leftArg, rightArg, addFn, tag))
          case App(
                timesFn @ Global(
                  PackageName.PredefName,
                  Identifier.Name(PredefNames.mul.asString),
                  Fn2Int,
                  _
                ),
                NonEmptyList(left, right :: _),
                _,
                tag
              ) =>
            val leftArg = unapply[A](left).getOrElse(OpaqueInt(left))
            val rightArg = unapply[A](right).getOrElse(OpaqueInt(right))
            Some(Times(leftArg, rightArg, timesFn, tag))
          case App(
                subFn @ Global(
                  PackageName.PredefName,
                  Identifier.Name(PredefNames.sub.asString),
                  Fn2Int,
                  _
                ),
                NonEmptyList(left, right :: _),
                _,
                tag
              ) =>
            val leftArg = unapply[A](left).getOrElse(OpaqueInt(left))
            val rightArg = unapply[A](right).getOrElse(OpaqueInt(right))
            Some(Sub(leftArg, rightArg, subFn, tag))
          case Literal(Lit.Integer(bi), _, tag) => Some(LiteralInt(bi, tag))
          case _                                => None
        }
    }
  }

}
