package dev.bosatsu.matchless

import Always.setAll
import ApplyArgs.applyArgs
import Expr.{
  FalseExpr,
  Identity,
  TrueExpr,
  UnitExpr,
  canonicalLambda,
  foldApp2,
  isTrueExpr
}
import ExprAnalysis.freshSyntheticNames
import PostLoweringCleanup.postLoweringCleanup
import cats.{Defer, Monad, Order}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.{Bindable, Constructor}
import dev.bosatsu.Int64Intrinsics.LiteralConversion
import dev.bosatsu.TypedExprLoopRecurLowering.ErasedLoop
import dev.bosatsu.rankn.{DataRepr, RefSpace, Type}
import dev.bosatsu.{
  Identifier,
  Int64Intrinsics,
  Lit,
  PackageName,
  PredefName,
  PredefNames,
  RecursionKind,
  TypedExpr,
  TypedExprLoopRecurLowering
}

import cats.implicits._

// Keeping lowering separate lets the pattern compiler and cleanup passes
// depend on the IR without a source dependency cycle.
object Lowering {
  // Allocate anonymous ids with RefSpace, then run the shared post-lowering
  // cleanup pipeline over the raw Matchless tree.
  def fromLet[A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A]
  )(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Expr[B] =
    fromLet(
      from,
      name,
      rec,
      te,
      LocalPassOptions.Default
    )(variantOf)

  def fromLet[A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      localPassOptions: LocalPassOptions
  )(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Expr[B] =
    postLoweringCleanup((for {
      c <- RefSpace.allocCounter
      expr <- fromLetRaw(from, name, rec, te, variantOf, c)
    } yield expr).run.value, localPassOptions, CleanupPhase.Local)

  def fromLetRaw[A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A]
  )(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Expr[B] =
    (for {
      c <- RefSpace.allocCounter
      expr <- fromLetRaw(from, name, rec, te, variantOf, c)
    } yield expr).run.value

  // we need a TypeEnv to inline the creation of structs and variants
  def fromLet[F[_]: Monad: Defer, A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      variantOf: (PackageName, Constructor) => Option[DataRepr],
      makeAnon: F[Long]
  ): F[Expr[B]] =
    fromLet(
      from,
      name,
      rec,
      te,
      variantOf,
      makeAnon,
      LocalPassOptions.Default
    )

  // we need a TypeEnv to inline the creation of structs and variants
  def fromLet[F[_]: Monad: Defer, A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      variantOf: (PackageName, Constructor) => Option[DataRepr],
      makeAnon: F[Long],
      localPassOptions: LocalPassOptions
  ): F[Expr[B]] =
    fromLetRaw(from, name, rec, te, variantOf, makeAnon)
      .map(postLoweringCleanup(_, localPassOptions, CleanupPhase.Local))

  // we need a TypeEnv to inline the creation of structs and variants
  def fromLetRaw[F[_]: Monad: Defer, A, B: Order](
      from: B,
      name: Bindable,
      rec: RecursionKind,
      te: TypedExpr[A],
      variantOf: (PackageName, Constructor) => Option[DataRepr],
      makeAnon: F[Long]
  ): F[Expr[B]] = {

    val patterns = new PatternCompiler(from, variantOf, makeAnon)

    val someConstructor = PredefNames.Some
    val noneConstructor = PredefName.constructor("None")

    lazy val optionSomeData: (Int, Int, List[Int]) =
      variantOf(PackageName.PredefName, someConstructor) match {
        case Some(DataRepr.Enum(variant, arity, famArities)) =>
          (variant, arity, famArities)
        case other =>
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"expected Bosatsu/Predef.Some to be an enum, found: $other"
          )
        // $COVERAGE-ON$
      }

    lazy val optionNoneExpr: Expr[B] =
      variantOf(PackageName.PredefName, noneConstructor) match {
        case Some(DataRepr.Enum(variant, arity, famArities)) =>
          MakeEnum(variant, arity, famArities)
        case other =>
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"expected Bosatsu/Predef.None to be an enum, found: $other"
          )
        // $COVERAGE-ON$
      }

    def optionSomeExpr(value: Expr[B]): Expr[B] = {
      val (variant, arity, famArities) = optionSomeData
      applyArgs(MakeEnum(variant, arity, famArities), NonEmptyList.one(value))
    }

    // Builtins are recognized by package and name alone. Invariant: each
    // `Bosatsu/...` package in a compilation is the compiler's Predef or
    // comes from the core library; library builds reject any other
    // provider. Loose compilations cannot name the library, so every
    // `Bosatsu/Num/Int64` that reaches lowering, from source or from an
    // artifact, has passed the `Int64Intrinsics` checks: `Int64` is an
    // external type and each intrinsic is an external def with exactly the
    // core type. The rewrites then agree with the calls they replace, as long
    // as the native implementations of those externals are the standard
    // runtime's. The compiler does not check native code (see
    // Int64Intrinsics).
    def maybeLiteralIntValue(expr: TypedExpr[A]): Option[java.math.BigInteger] =
      expr match {
        case TypedExpr.Literal(Lit.Integer(value), _, _) =>
          Some(value)
        case _ =>
          None
      }

    def maybeLiteralInt64App(
        fn: TypedExpr[A],
        args: List[TypedExpr[A]]
    ): Option[Expr[B]] =
      (fn, args) match {
        case (TypedExpr.Global(pack, fnName, _, _), literalArg :: Nil) =>
          for {
            convert <- Int64Intrinsics.literalConversion(pack, fnName)
            value <- maybeLiteralIntValue(literalArg)
          } yield convert(value) match {
            case LiteralConversion.Value(bits) =>
              LitInt64(bits)
            case LiteralConversion.SomeValue(bits) =>
              optionSomeExpr(LitInt64(bits))
            case LiteralConversion.NoValue =>
              optionNoneExpr
          }

        case _ =>
          None
      }

    case class LambdaState(
        name: Option[Bindable],
        slots: Map[Bindable, Capture],
        jump: Option[(ErasedLoop[A], Bindable)]
    ) {
      def names: Set[Bindable] =
        slots.keySet ++ name.iterator

      def unname: LambdaState = if (name.isEmpty) this else copy(name = None)

      def nonTail: LambdaState =
        if (jump.isEmpty) unname else copy(name = None, jump = None)

      // A let, loop, pattern or guard inside the lambda that rebinds a
      // captured name hides the capture: below it the name is that binding,
      // not the closure slot.
      def shadow(bound: Iterable[Bindable]): LambdaState =
        if (slots.isEmpty && jump.isEmpty) this
        else {
          val slots1 = bound.iterator.foldLeft(slots)(_ - _)
          if (jump.exists { case (plan, _) => bound.exists(_ == plan.name) })
            copy(slots = slots1, jump = None)
          else if (slots1.size == slots.size) this
          else copy(slots = slots1)
        }

      def apply(b: Bindable): Capture =
        slots.get(b) match {
          case Some(expr) => expr
          case None       => Local(b)
        }

      def lambdaFrees(frees: List[Bindable]): (LambdaState, List[Capture]) =
        name match {
          case None =>
            val newSlots = frees.iterator.zipWithIndex.map { case (b, idx) =>
              (b, ClosureSlot(idx))
            }.toMap
            val captures = frees.map(apply(_))
            (copy(slots = newSlots), captures)
          case Some(n) =>
            val newSlots = frees.iterator
              .filterNot(_ == n)
              .zipWithIndex
              .map { case (b, idx) => (b, ClosureSlot(idx)) }
              .toMap
            val captures = frees.flatMap { f =>
              if (cats.Eq[Identifier].neqv(f, n)) (apply(f) :: Nil)
              else Nil
            }
            (copy(slots = newSlots), captures)
        }

      def inLet(b: Bindable): LambdaState = copy(name = Some(b))
    }

    def substituteLocalsBool(
        m: Map[Bindable, CheapExpr[B]],
        e: BoolExpr[B]
    ): BoolExpr[B] =
      e match {
        case v: StringTest[B] => v.mapInputs(substituteLocalsCheap(m, _))
        case SetMut(mut, e) => SetMut(mut, substituteLocals(m, e))
        case And(b1, b2)    =>
          And(substituteLocalsBool(m, b1), substituteLocalsBool(m, b2))
        case Compare(domain, left, rel, right) =>
          Compare(
            domain,
            substituteLocalsCheap(m, left),
            rel,
            substituteLocalsCheap(m, right)
          )
        case EqualsNat(x, n) =>
          EqualsNat(substituteLocalsCheap(m, x), n)
        case TrueConst                           => TrueConst
        case CheckVariantSet(expr, expect, sz, fam) =>
          CheckVariantSet(substituteLocalsCheap(m, expr), expect, sz, fam)
        case LetBool(b, a, in) =>
          val m1 = b match {
            case Right(b) => m - b
            case _        => m
          }
          LetBool(b, substituteLocals(m, a), substituteLocalsBool(m1, in))
        case LetMutBool(b, in) =>
          LetMutBool(b, substituteLocalsBool(m, in))
      }

    def substituteLocals(m: Map[Bindable, CheapExpr[B]], e: Expr[B]): Expr[B] =
      e match {
        case cheap: CheapExpr[B] =>
          substituteLocalsCheap(m, cheap)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          val (stepsRev, last) =
            foldApp2(app, List.empty[(Expr[B], Expr[B])]) { (acc, fn, arg) =>
              (substituteLocals(m, fn), substituteLocals(m, arg)) :: acc
            }
          stepsRev.foldLeft(substituteLocals(m, last)) { case (tail, (fn, arg)) =>
            applyArgs(fn, NonEmptyList.of(arg, tail))
          }
        case App(fn, appArgs) =>
          applyArgs(
            substituteLocals(m, fn),
            appArgs.map(substituteLocals(m, _))
          )
        case If(c, tcase, fcase) =>
          If(
            substituteLocalsBool(m, c),
            substituteLocals(m, tcase),
            substituteLocals(m, fcase)
          )
        case SwitchVariant(on, famArities, cases, default) =>
          SwitchVariant(
            substituteLocalsCheap(m, on),
            famArities,
            cases.map { case (variant, branch) =>
              (variant, substituteLocals(m, branch))
            },
            default.map(substituteLocals(m, _))
          )
        case Always(c, e) =>
          Always(substituteLocalsBool(m, c), substituteLocals(m, e))
        case LetMut(mut, e) =>
          LetMut(mut, substituteLocals(m, e))
        case Let(n, v, in) =>
          val m1 = n match {
            case Right(b) => m - b
            case _        => m
          }
          Let(n, substituteLocals(m, v), substituteLocals(m1, in))
        case v: StringSlice[B] => v.mapInputs(substituteLocalsCheap(m, _))
        case PrevNat(n)          => PrevNat(substituteLocals(m, n))
        case Lambda(c, r, as, b) =>
          // Captures are evaluated at lambda creation site, so they see the
          // outer substitution map. The body additionally excludes lambda-bound
          // names (args and optional recursive name).
          val bodyMap = m -- as.toList -- r.toList
          val c1 = c.map(substituteLocalsCheap(m, _))
          val b1 = substituteLocals(bodyMap, b)
          Lambda.withCaptures(c1, r, as, b1)
        case WhileExpr(c, ef, r) =>
          WhileExpr(substituteLocalsBool(m, c), substituteLocals(m, ef), r)
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          e
      }
    def substituteLocalsCheap(
        m: Map[Bindable, CheapExpr[B]],
        e: CheapExpr[B]
    ): CheapExpr[B] =
      e match {
        case Local(n) =>
          m.get(n) match {
            case Some(mut) => mut
            case None      => e
          }
        case ge: GetEnumElement[?] =>
          ge.copy(arg = substituteLocalsCheap(m, ge.arg))
        case gs: GetStructElement[?] =>
          gs.copy(arg = substituteLocalsCheap(m, gs.arg))
        case ClosureSlot(_) | Global(_, _, _) | LocalAnon(_) | LocalAnonMut(_) |
            Literal(_) | LitInt64(_) | CursorZero =>
          e
      }

    // assign any results to result and set the condition to false
    // and replace any tail calls to nm(args) with assigning args to those values
    case class ArgRecord(
        name: Bindable,
        tmp: LocalAnon,
        loopVar: LocalAnonMut
    )

    def toWhileBody(
        name: Bindable,
        args: NonEmptyList[ArgRecord],
        cond: LocalAnonMut,
        result: LocalAnonMut,
        body: Expr[B]
    ): (Expr[B], Boolean) = {

      def returnValue(v: Expr[B]): Expr[B] =
        setAll((cond, FalseExpr) :: (result, v) :: Nil, UnitExpr)

      // return Some(e) if this expression can be rewritten into a tail call to name,
      // else None
      def loop(expr: Expr[B]): Option[Expr[B]] =
        expr match {
          case App(Local(fnName), appArgs) if fnName == name =>
            // this is a tail call
            // we know the length of appArgs must match args or the code wouldn't have compiled
            // we have to first assign to the temp variables, and then assign the temp variables
            // to the results to make sure we don't have any data dependency issues with the values;
            val tmpAssigns = appArgs.iterator
              .zip(args.iterator)
              .flatMap { case (appArg, argRecord) =>
                val isSelfAssign = appArg match {
                  case LocalAnonMut(id) => id == argRecord.loopVar.ident
                  case _                => false
                }
                if (isSelfAssign)
                  Iterator.empty
                else
                  // don't create self assignments
                  Iterator.single(
                    (
                      (argRecord.tmp, appArg),
                      (argRecord.loopVar, argRecord.tmp)
                    )
                  )
              }
              .toList

            // this can be empty if all assignments were identities
            Some(
              Let.bindAnons(
                tmpAssigns.map(_._1),
                setAll(tmpAssigns.map(_._2), UnitExpr)
              )
            )
          case If(c, tcase, fcase) =>
            // this can potentially have tail calls inside the branches
            (loop(tcase), loop(fcase)) match {
              case (Some(t), Some(f)) =>
                Some(If(c, t, f))
              case (None, Some(f)) =>
                Some(If(c, returnValue(tcase), f))
              case (Some(t), None) =>
                Some(If(c, t, returnValue(fcase)))
              case (None, None) => None
            }
          case SwitchVariant(on, famArities, cases, default) =>
            val rewrittenCases = cases.map {
              case (variant, branch) =>
                (variant, loop(branch).getOrElse(returnValue(branch)))
            }
            val rewrittenDefault = default.map { defaultExpr =>
              loop(defaultExpr).getOrElse(returnValue(defaultExpr))
            }
            Some(SwitchVariant(on, famArities, rewrittenCases, rewrittenDefault))
          case Always(c, e) =>
            loop(e).map(Always(c, _))
          case LetMut(m, e) =>
            loop(e).map(LetMut(m, _))
          case Let(b, v, in) =>
            // in is in tail position
            loop(in).map(Let(b, v, _))
          // the rest cannot have a call in tail position
          case App(_, _) | ClosureSlot(_) | GetEnumElement(_, _, _, _, _) |
              GetStructElement(_, _, _) | Global(_, _, _) | Lambda(_, _, _, _) |
              Literal(_) | LitInt64(_) | CursorZero | Local(_) | LocalAnon(_) | LocalAnonMut(_) |
              MakeEnum(_, _, _) | MakeStruct(_) | PrevNat(_) | StringSlice(_, _, _) | SuccNat |
              WhileExpr(_, _, _) | ZeroNat =>
            None
        }

      val bodyTrans = substituteLocals(
        args.toList.map(a => (a.name, a.loopVar)).toMap,
        body
      )

      // No tail call means this loop executes once and returns bodyTrans.
      loop(bodyTrans) match {
        case Some(rewritten) =>
          (rewritten, true)
        case None =>
          (returnValue(bodyTrans), false)
      }
    }

    def buildLoopExpr(
        name: Bindable,
        args: NonEmptyList[Bindable],
        initArgs: NonEmptyList[Expr[B]],
        body: Expr[B],
        onlyIfTailCall: Boolean
    ): F[Option[Expr[B]]] = {
      val mut = makeAnon.map(LocalAnonMut(_))
      val anon = makeAnon.map(LocalAnon(_))
      for {
        cond <- mut
        result <- mut
        args1 <- args.traverse(b => (anon, mut).mapN(ArgRecord(b, _, _)))
        (whileBody, rewroteTailCall) = toWhileBody(
          name,
          args1,
          cond,
          result,
          body
        )
        allMuts = cond :: result :: args1.toList.map(_.loopVar)
      } yield {
        if (onlyIfTailCall && !rewroteTailCall) None
        else {
          val initSets = args1.iterator
            .zip(initArgs.iterator)
            .map { case (argRec, initArg) => (argRec.loopVar, initArg) }
            .toList
          Some(
            LetMut.bindAll(
              allMuts,
              setAll(
                initSets,
                Always(
                  SetMut(cond, TrueExpr),
                  WhileExpr(isTrueExpr(cond), whileBody, result)
                )
              )
            )
          )
        }
      }
    }

    def buildLoop(
        name: Bindable,
        args: NonEmptyList[Bindable],
        initArgs: NonEmptyList[Expr[B]],
        body: Expr[B]
    ): F[Expr[B]] =
      buildLoopExpr(name, args, initArgs, body, onlyIfTailCall = false).map {
        case Some(loopExpr) => loopExpr
        case None =>
          // unreachable: onlyIfTailCall = false always returns Some(...)
          sys.error(
            s"internal error: missing loop body for $name with onlyIfTailCall=false"
          )
      }

    // Keep every public lambda, but start one loop inside the last one.
    // Earlier arguments are immutable captures, read only when initializing
    // the slots. Each use of a partial application gets its own loop.
    def lowerGrouped(
        plan: ErasedLoop[A],
        expr: TypedExpr[A],
        slots: LambdaState,
        prefix: List[Bindable],
        remaining: Int
    ): F[Expr[B]] =
      Defer[F].defer(expr match {
        case TypedExpr.Generic(_, in) =>
          lowerGrouped(plan, in, slots, prefix, remaining)
        case TypedExpr.Annotation(in, _, _) =>
          lowerGrouped(plan, in, slots, prefix, remaining)
        case TypedExpr.Let(n, rhs, in, RecursionKind.NonRecursive, _) =>
          // Only invariant bindings can occur between the groups.
          (
            loop(rhs, slots),
            lowerGrouped(plan, in, slots.shadow(n :: Nil), prefix, remaining)
          ).mapN(Let(n, _, _))
        case TypedExpr.AnnotatedLambda(params, body, _) =>
          val args = params.map(_._1)
          // Include unused prefix arguments too: they have initializers
          // even if a later optimization can discard their slots.
          // Only mixed recursion binds the outer lambda's name and
          // captures it through the inner lambdas for ordinary calls.
          val all = prefix ::: expr.freeVarsDup
          val frees = if (plan.needsSelf) all else all.filterNot(_ == plan.name)
          val (inner, captures) = slots.lambdaFrees(frees.distinct)
          val lowered =
            if (remaining > 1)
              lowerGrouped(plan, body, inner.unname, args.toList ::: prefix, remaining - 1)
            else {
              val avoid =
                TypedExpr.allVarsSet(body :: Nil) ++ plan.args.toList ++ inner.names + plan.name
              val target = freshSyntheticNames("loop", 1, avoid).head
              val initial = plan.args.map(inner(_))
              // In the body all parameters refer to slots, including those
              // that the last lambda captured from preceding groups.
              val state = inner.shadow(prefix).copy(jump = Some((plan, target)))
              loop(body, state).flatMap(buildLoop(target, plan.args, initial, _))
            }
          lowered.map(b => canonicalLambda(Lambda(captures, slots.name, args, b)))
        case _ =>
          sys.error(s"missing parameter group in checked loop ${plan.name}")
      })

    def loopLetVal(
        name: Bindable,
        e: TypedExpr[A],
        rec: RecursionKind,
        slots: LambdaState
    ): F[Expr[B]] =
      rec match {
        case RecursionKind.Recursive =>
          def peelLeadingLets(
              expr: Expr[B],
              acc: List[(Either[LocalAnon, Bindable], Expr[B])]
          ): (List[(Either[LocalAnon, Bindable], Expr[B])], Expr[B]) =
            expr match {
              case Let(arg, value, in) =>
                peelLeadingLets(in, (arg, value) :: acc)
              case other =>
                (acc.reverse, other)
            }

          def lowerRecursive(compiled: Expr[B]): F[Expr[B]] = {
            val (lets, tail) = peelLeadingLets(compiled, Nil)
            tail match {
              case fn @ Lambda(captures, Some(fnName), args, body)
                  if fnName == name =>
                // TypedExpr lowering keeps polymorphic recursion in lambda form to
                // preserve typed AST invariants. Matchless is type-erased, so we
                // can lower tail self-calls here when available.
                val initArgs = args.map(Local(_))
                buildLoopExpr(
                  fnName,
                  args,
                  initArgs,
                  body,
                  onlyIfTailCall = true
                ).map { maybeLoopBody =>
                  val loweredFn =
                    maybeLoopBody match {
                      case Some(loopBody) =>
                        Lambda(captures, Some(fnName), args, loopBody)
                      case None =>
                        fn
                    }
                  Let.bindAll(lets, loweredFn)
                }
              case Lambda(_, recursiveName, _, _) =>
                // loops always have a function name
                sys.error(
                  s"expected $recursiveName == Some($name) in ${e.repr.render(80)} which compiled to $compiled"
                )
              case _ =>
                sys.error(
                  s"expected ${e.repr.render(80)} to compile to a function, but got: $compiled"
                )
            }
          }

          TypedExprLoopRecurLowering.erasedGroupedLoop(name, e) match {
            case Some(plan) =>
              val outer = if (plan.needsSelf) slots.inLet(name) else slots.unname
              lowerGrouped(plan, e, outer, Nil, plan.groupCount)
            case None =>
              loop(e, slots.inLet(name)).flatMap(lowerRecursive)
          }
        case RecursionKind.NonRecursive => loop(e, slots)
      }

    def recurToSelfCall(
        loopName: Bindable,
        loopType: Type,
        te: TypedExpr[A],
        inNestedLoop: Boolean
    ): TypedExpr[A] =
      te match {
        case TypedExpr.Generic(q, in) =>
          TypedExpr.Generic(
            q,
            recurToSelfCall(loopName, loopType, in, inNestedLoop)
          )
        case TypedExpr.Annotation(in, tpe, qev) =>
          TypedExpr.Annotation(
            recurToSelfCall(loopName, loopType, in, inNestedLoop),
            tpe,
            qev
          )
        case TypedExpr.AnnotatedLambda(args, body, tag) =>
          TypedExpr.AnnotatedLambda(
            args,
            recurToSelfCall(loopName, loopType, body, inNestedLoop),
            tag
          )
        case app @ TypedExpr.App(fn, args, tpe, tag) =>
          TypedExpr.flattenApp2(app) match {
            case Some((steps, last)) =>
              var acc: TypedExpr[A] =
                recurToSelfCall(loopName, loopType, last, inNestedLoop)
              val rev = steps.toList.reverseIterator
              while (rev.hasNext) {
                val step = rev.next()
                acc =
                  TypedExpr.App(
                    recurToSelfCall(loopName, loopType, step.fn, inNestedLoop),
                    NonEmptyList.of(
                      recurToSelfCall(loopName, loopType, step.arg, inNestedLoop),
                      acc
                    ),
                    step.result,
                    step.tag
                  )
              }
              acc
            case None =>
              TypedExpr.App(
                recurToSelfCall(loopName, loopType, fn, inNestedLoop),
                args.map(recurToSelfCall(loopName, loopType, _, inNestedLoop)),
                tpe,
                tag
              )
          }
        case let @ TypedExpr.Let(
              arg,
              expr,
              in,
              RecursionKind.Recursive,
              tag
            ) =>
          if (arg == loopName) {
            let
          } else {
            TypedExpr.Let(
              arg,
              recurToSelfCall(loopName, loopType, expr, inNestedLoop),
              recurToSelfCall(loopName, loopType, in, inNestedLoop),
              RecursionKind.Recursive,
              tag
            )
          }
        case let @ TypedExpr.Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          var rewriteIn = true
          var changed = false
          val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
          val it = lets.iterator
          while (it.hasNext) {
            val (n, rhs, letTag) = it.next()
            val rhs1 =
              if (rewriteIn) recurToSelfCall(loopName, loopType, rhs, inNestedLoop)
              else rhs
            if (!(rhs1 eq rhs)) changed = true
            rebuilt += ((n, rhs1, letTag))
            if (rewriteIn && (n == loopName)) rewriteIn = false
          }
          val tail1 =
            if (rewriteIn) recurToSelfCall(loopName, loopType, tail, inNestedLoop)
            else tail
          if (!(tail1 eq tail)) changed = true
          if (!changed) let
          else TypedExpr.letAllNonRecWithTags(rebuilt.result(), tail1)
        case TypedExpr.Loop(args, body, tag) =>
          TypedExpr.Loop(
            args.map { case (n, expr) =>
              (n, recurToSelfCall(loopName, loopType, expr, inNestedLoop))
            },
            recurToSelfCall(loopName, loopType, body, inNestedLoop = true),
            tag
          )
        case TypedExpr.Recur(args, tpe, tag) =>
          val args1 =
            args.map(recurToSelfCall(loopName, loopType, _, inNestedLoop))
          if (inNestedLoop) TypedExpr.Recur(args1, tpe, tag)
          else {
            val fn = TypedExpr.Local(loopName, loopType, tag)
            TypedExpr.App(fn, args1, tpe, tag)
          }
        case m @ TypedExpr.Match(arg, branches, tag) =>
          TypedExpr.Match(
            m.matchKind,
            recurToSelfCall(loopName, loopType, arg, inNestedLoop),
            branches.map { branch =>
              branch.copyNode(
                branch.pattern,
                branch.mapGuardNodeExpr(
                  recurToSelfCall(loopName, loopType, _, inNestedLoop)
                ),
                recurToSelfCall(
                  loopName,
                  loopType,
                  branch.expr,
                  inNestedLoop
                )
              )(using branch.patternRegion)
            },
            tag
          )
        case n @ (TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _)) =>
          n
      }

    def loop(te: TypedExpr[A], slots: LambdaState): F[Expr[B]] =
      Defer[F].defer(te match {
        case TypedExpr.Generic(_, expr)              => loop(expr, slots)
        case TypedExpr.Annotation(term, _, _)        => loop(term, slots)
        case TypedExpr.AnnotatedLambda(args, res, _) =>
          val frees = TypedExpr.freeVars(te :: Nil)
          val (slots1, captures) = slots.lambdaFrees(frees)
          loop(res, slots1.nonTail).map { body =>
            canonicalLambda(Lambda(captures, slots.name, args.map(_._1), body))
          }
        case TypedExpr.Global(pack, cons @ Constructor(_), _, _) =>
          Monad[F].pure(patterns.representation(pack, cons) match {
            case DataRepr.Enum(v, a, f) => MakeEnum(v, a, f)
            case DataRepr.Struct(a)     => MakeStruct(a)
            case DataRepr.NewType       => Identity
            case DataRepr.ZeroNat       => ZeroNat
            case DataRepr.SuccNat       => SuccNat
          })
        case TypedExpr.Global(pack, notCons: Bindable, _, _) =>
          Monad[F].pure(Global(from, pack, notCons))
        case TypedExpr.Local(bind, _, _) =>
          Monad[F].pure(slots(bind))
        case app @ TypedExpr.App(fn, as, _, _) =>
          val unnameSlots = slots.nonTail
          def fallbackApp: F[Expr[B]] =
            TypedExpr.flattenApp2(app) match {
              case Some((steps, last)) =>
                val compiledStepsF =
                  steps.toList.foldLeftM(List.empty[(Expr[B], Expr[B])]) {
                    case (acc, step) =>
                      (
                        loop(step.fn, unnameSlots),
                        loop(step.arg, unnameSlots)
                      )
                        .mapN { (fn1, arg1) =>
                          (fn1, arg1) :: acc
                        }
                  }
                (compiledStepsF, loop(last, unnameSlots)).mapN {
                  (compiledRev, lastExpr) =>
                    compiledRev.foldLeft(lastExpr) { case (rhsExpr, (fnExpr, argExpr)) =>
                      applyArgs(fnExpr, NonEmptyList.of(argExpr, rhsExpr))
                    }
                }
              case None =>
                (
                  loop(fn, unnameSlots),
                  as.traverse(loop(_, unnameSlots))
                )
                  .mapN(applyArgs(_, _))
            }

          def ordinaryApp: F[Expr[B]] =
            maybeLiteralInt64App(fn, as.toList) match {
              case Some(expr) =>
                Monad[F].pure(expr)
              case None =>
                (fn, as) match {
                  case (
                        TypedExpr.Global(pack, fnName: Bindable, _, _),
                        NonEmptyList(left, right :: Nil)
                      ) =>
                    BuiltinCompareDomain.eqBuiltinDomain(pack, fnName) match {
                      case Some(domain) =>
                        (
                          loop(left, unnameSlots),
                          loop(right, unnameSlots)
                        ).flatMapN { (leftExpr, rightExpr) =>
                          patterns.lowerBooleanCompare(
                            domain,
                            leftExpr,
                            CompareRel.Eq,
                            rightExpr
                          )
                        }
                      case None =>
                        fallbackApp
                    }
                  case _ =>
                    fallbackApp
                }
            }

          // Only after erasure may arguments of changing types share slots.
          // The fresh target cannot be confused with a shadowing local.
          slots.jump match {
            case Some((plan, target)) =>
              plan.arguments(app) match {
                case Some(args) =>
                  args.traverse(loop(_, unnameSlots)).map(values => App(Local(target), values))
                case None => ordinaryApp
              }
            case None => ordinaryApp
          }
        case TypedExpr.Loop(args, body, _) =>
          val avoid: Set[Bindable] =
            TypedExpr.allVarsSet(body :: args.toList.map(_._2)) ++
              slots.names
          val loopName = freshSyntheticNames("loop", 1, avoid).head
          val loopArgs = args.map { case (n, arg) =>
            (n, arg.getType)
          }
          val loopType = Type.Fun(loopArgs.map(_._2), body.getType)
          val body1 =
            recurToSelfCall(loopName, loopType, body, inNestedLoop = false)
          (
            loop(body1, slots.nonTail.shadow(args.iterator.map(_._1).toList)),
            args.traverse { case (_, init) => loop(init, slots.nonTail) }
          ).flatMapN { (bodyExpr, initVals) =>
            buildLoop(loopName, loopArgs.map(_._1), initVals, bodyExpr)
          }
        case TypedExpr.Let(a, e, in, RecursionKind.Recursive, _) =>
          val slotsIn = slots.shadow(a :: Nil)
          (
            loopLetVal(a, e, RecursionKind.Recursive, slotsIn.nonTail),
            loop(in, slotsIn)
          )
            .mapN(Let(a, _, _))
        case let @ TypedExpr.Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = TypedExpr.flattenLets(let)
          // each right-hand side is in the scope of the lets before it
          val slotsAt =
            lets.scanLeft(slots) { case (slotsHere, (arg, _, _)) =>
              slotsHere.shadow(arg :: Nil)
            }
          val bindsF = lets.zip(slotsAt).traverse { case ((arg, rhs, _), slotsHere) =>
            loopLetVal(arg, rhs, RecursionKind.NonRecursive, slotsHere.nonTail)
              .map(v => (arg, v))
          }
          (bindsF, loop(tail, slotsAt.last)).flatMapN { (binds, tailExpr) =>
            binds.reverse.foldLeftM(tailExpr) { case (acc, (arg, value)) =>
              patterns.maybeLowerComparisonObservationLet(Right(arg), value, acc)
                .getOrElse(Monad[F].pure(Let(arg, value, acc)))
            }
          }
        case TypedExpr.Recur(_, _, _) =>
          // Loops should be lowered from TypedExpr.Loop and not escape raw Recur nodes.
          sys.error(
            s"unreachable raw recur in Matchless lowering: ${te.repr.render(80)}"
          )
        case TypedExpr.Literal(lit, _, _)      => Monad[F].pure(Literal(lit))
        case TypedExpr.Match(arg, branches, _) =>
          (
            loop(arg, slots.nonTail),
            branches.traverse { branch =>
              // the guard is in the scope of the branch pattern, and an inner
              // guard and the body also in the scope of a guard pattern
              val slotsPat = slots.shadow(branch.pattern.names).nonTail
              val slotsBody = slots.shadow(branch.allBindings).unname
              val loweredGuardF =
                branch.guardNode match {
                  case None =>
                    Monad[F].pure(None)
                  case Some(TypedExpr.BoolGuard(guardExpr)) =>
                    loop(guardExpr, slotsPat).map(guard =>
                      Some(patterns.BoolMatchBranchGuard(guard))
                    )
                  case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
                    (
                      loop(argExpr, slotsPat),
                      guardOpt.traverse(loop(_, slotsBody.nonTail))
                    ).flatMapN { (argExpr1, guardOpt1) =>
                      val pattern1 = patterns.resolvePattern(pattern)
                      if (pattern1.names.isEmpty)
                        patterns.bindingFreeMatchGuardExpr(argExpr1, pattern1, guardOpt1)
                          .map {
                            case Some(guardExpr) =>
                              Some(patterns.BoolMatchBranchGuard(guardExpr))
                            case None            =>
                              Some(
                                patterns.ScopedMatchBranchGuard(argExpr1, pattern1, guardOpt1)
                              )
                          }
                      else
                        Monad[F].pure(
                          Some(patterns.ScopedMatchBranchGuard(argExpr1, pattern1, guardOpt1))
                        )
                    }
                }

              (loweredGuardF, loop(branch.expr, slotsBody)).mapN {
                (guard, te) =>
                  patterns.MatchBranch(patterns.resolvePattern(branch.pattern), guard, te)
              }
            }
          ).flatMapN { (a, b) => patterns.matchExpr(a, makeAnon, b) }
      })

    loopLetVal(name, te, rec, LambdaState(None, Map.empty, None))
  }
}
