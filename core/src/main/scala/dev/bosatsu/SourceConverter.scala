package dev.bosatsu

import cats.{Applicative, Id, Traverse}
import cats.data.{Chain, Ior, NonEmptyChain, NonEmptyList, State}
import dev.bosatsu.hashing.{Algo, Hashable}
import dev.bosatsu.rankn.{ParsedTypeEnv, Type, TypeEnv}
import scala.collection.immutable.SortedSet
import scala.collection.mutable.{Map => MMap}
import org.typelevel.paiges.{Doc, Document}

// this is used to make slightly nicer syntax on Error creation
import scala.language.implicitConversions

import cats.syntax.all._

import ListLang.{KVPair, SpliceOrItem}

import Identifier.{Bindable, Constructor, Name}

import Declaration._

import SourceConverter.{success, Result}

/** Convert a source types (a syntactic expression) into the internal
  * representations
  */
final class SourceConverter(
    thisPackage: PackageName,
    imports: List[Import[PackageName, NonEmptyList[Referant[Kind.Arg]]]],
    localDefs: List[TypeStatement]
) {
  /*
   * We should probably error for non-predef name collisions.
   * Maybe we should even error even or predef collisions that
   * are not renamed
   */
  private val localTypeNames = localDefs.map(_.name).toSet
  private val localConstructors =
    localDefs
      .collect { case tds: TypeDefinitionStatement => tds }
      .flatMap(_.constructors)
      .toSet

  private val typeCache: MMap[Constructor, Type.Const] = MMap.empty
  private val consCache: MMap[Constructor, (PackageName, Constructor)] =
    MMap.empty

  private val importedTypes: Map[Identifier, (PackageName, TypeName)] =
    Referant.importedTypes(imports)

  private val resolveImportedCons: Map[Identifier, (PackageName, Constructor)] =
    Referant.importedConsNames(imports)

  private val importedNames: Map[Identifier, (PackageName, Identifier)] =
    imports.iterator.flatMap(_.resolveToGlobal).toMap

  val importedTypeEnv: TypeEnv[Kind.Arg] =
    Referant.importedTypeEnv(imports)(identity)

  private def nameToType(
      c: Constructor,
      region: Region
  ): Result[rankn.Type.Const] =
    typeCache.get(c) match {
      case Some(r) => success(r)
      case None    =>
        val tc = TypeName(c)
        if (localTypeNames(c)) {
          val res = Type.Const.Defined(thisPackage, tc)
          typeCache.update(c, res)
          success(res)
        } else {
          importedTypes.get(c) match {
            case Some((p, t)) =>
              val res = Type.Const.Defined(p, t)
              typeCache.update(c, res)
              success(res)
            case None =>
              // this is an error
              val bestEffort = Type.Const.Defined(thisPackage, tc)
              SourceConverter.partial(
                SourceConverter.UnknownTypeName(c, region),
                bestEffort
              )
          }
        }
    }

  private def nameToCons(c: Constructor): (PackageName, Constructor) =
    consCache.getOrElseUpdate(
      c,
      if (localConstructors(c)) (thisPackage, c)
      else resolveImportedCons.getOrElse(c, (thisPackage, c))
    )

  @annotation.tailrec
  private def isUnparenthesizedGuardedMatches(
      decl: Declaration.NonBinding
  ): Boolean =
    decl match {
      case Annotation(of, _)      => isUnparenthesizedGuardedMatches(of)
      case Matches(_, _, Some(_)) => true
      case Parens(_)              => false
      case _                      => false
    }

  private def checkParameterNames(
      names: List[Bindable],
      region: Region
  ): Result[Unit] = {
    val (_, repeated) =
      names.foldLeft((Set.empty[Bindable], Set.empty[Bindable])) {
        case ((seen, repeated), name) =>
          if (seen(name)) (seen, repeated + name)
          else (seen + name, repeated)
      }
    NonEmptyList.fromList(repeated.toList.sorted) match {
      case None        => SourceConverter.successUnit
      case Some(names) =>
        SourceConverter.failure(
          SourceConverter.DuplicateParameters(names, region)
        )
    }
  }

  /*
   * This ignores the name completely and just returns the lambda expression here
   */
  private def toLambdaExpr[B](
      ds: DefStatement[Pattern.Parsed, B],
      region: Region,
      tag: Result[Declaration]
  )(resultExpr: B => Result[Expr[Declaration]]): Result[Expr[Declaration]] = {
    val unTypedBody = resultExpr(ds.result)

    val bodyType: Option[Result[Type]] = ds.retType.map(toType(_, region))

    val bodyExp: Result[Expr[Declaration]] =
      bodyType.fold(unTypedBody) { t =>
        (unTypedBody, t, tag).parMapN(Expr.Annotation(_, _, _))
      }

    val parsedArgGroups: NonEmptyList[NonEmptyList[Pattern.Parsed]] =
      ds.args.map {
        case h :: tail => NonEmptyList(h, tail)
        case Nil       => NonEmptyList.one(Pattern.tuple(Nil))
      }

    val travNE2 = Traverse[NonEmptyList].compose[NonEmptyList]

    type Pat = Pattern[(PackageName, Constructor), Type]
    val convertedArgs: Result[NonEmptyList[NonEmptyList[Pat]]] =
      travNE2.traverse(parsedArgGroups)(convertPattern(_, region))

    // If we have the full type of the lambda, apply it. This
    // helps in recursive cases since we can see at the call site
    // rather than the final recursive let binding that an application
    // was incorrect. Without this, type errors become very non-specific.
    val maybeFullyTyped: Result[Option[Type]] =
      (convertedArgs, bodyType.sequence).parMapN { case (args, optResTpe) =>
        (travNE2.traverse(args)((p: Pat) => p.simpleTypeOf), optResTpe).mapN {
          case (argsTpe, resTpe) =>
            argsTpe.toList.foldRight(resTpe) { (args, res) =>
              rankn.Type.Fun(args, res)
            }
        }
      }

    val checkedNames =
      checkParameterNames(ds.args.toList.flatMap(_.patternNames), region)
    (checkedNames, convertedArgs, bodyExp, tag, maybeFullyTyped).parMapN {
      (_, groups, b, t, fullType) =>
        val lambda0 = groups.toList.foldRight(b) { case (as, b) =>
          Expr.buildPatternLambda(as, b, t)
        }
        val lambda = fullType.fold(lambda0)(Expr.Annotation(lambda0, _, t))
        ds.typeArgs match {
          case None       => success(lambda)
          case Some(args) =>
            val bs = args.map { case (tr, optK) =>
              (
                tr.toBoundVar,
                optK match {
                  case None    => Kind.Type
                  case Some(k) => k
                }
              )
            }
            val gen = Expr.forAll(bs.toList, lambda)
            val freeVarsList = Expr.freeBoundTyVars(lambda)
            val freeVars = freeVarsList.toSet
            val notFreeDecl = bs.exists { case (a, _) => !freeVars(a) }
            if (notFreeDecl) {
              // we have a lint that fails if declTV is not
              // a superset of what you would derive from the args
              // the purpose here is to control the *order* of
              // and to allow introducing phantom parameters, not
              // it is confusing if some are explicit, but some are not
              SourceConverter.partial(
                SourceConverter.InvalidDefTypeParameters(
                  args,
                  freeVarsList,
                  Right(ds),
                  region
                ),
                gen
              )
            } else success(gen)
        }
    }.flatten
  }
  private case class TopScope(
      names: Set[Bindable],
      renames: Map[Bindable, Bindable]
  )

  private def resolveToVar[A](
      ident: Identifier,
      decl: A,
      bound: Set[Bindable],
      topBound: TopScope
  ): Expr[A] =
    ident match {
      case c @ Constructor(_) =>
        val (p, cons) = nameToCons(c)
        Expr.Global(p, cons, decl)
      case b: Bindable =>
        // A local binder shadows even a renamed top-level definition.
        // A recursive def's own unique name is also in the local scope.
        val name =
          if (topBound.renames.isEmpty || bound(b)) b
          else topBound.renames.getOrElse(b, b)
        if (bound(name)) Expr.Local(name, decl)
        else if (topBound.names(name)) {
          // local top level bindings can shadow imports after they are imported
          Expr.Global(thisPackage, name, decl)
        } else {
          importedNames.get(ident) match {
            case Some((p, n)) => Expr.Global(p, n, decl)
            case None         =>
              // this is an error, but it will be caught later
              // at type-checking
              Expr.Local(b, decl)
          }
        }
    }

  private val unitName = PredefNames.Unit
  // this is lazy so it isn't initialized before Type
  private lazy val tup: Array[Declaration => Expr[Declaration]] =
    (Iterator.single((tc: Declaration) =>
      Expr.Global(PackageName.PredefName, unitName, tc)
    ) ++ (1 to Type.MaxArity).iterator
      .map { idx =>
        val tup = Type.Tuple.Arity(idx)
        val defined = tup.tpe.toDefined
        val pn = defined.packageName
        val cn = defined.name.ident

        { (tc: Declaration) => Expr.Global(pn, cn, tc) }
      }).toArray

  private def makeTuple(tc: Declaration, args: List[Declaration])(
      conv: Declaration => Result[Expr[Declaration]]
  ): Result[Expr[Declaration]] =
    args
      .traverse(conv)
      .flatMap { exps =>
        val size = exps.length
        if (size <= Type.MaxArity) {
          val fn = tup(size)(tc)
          val res = Expr.buildApp(fn, exps, tc)
          success(res)
        } else {
          SourceConverter.failure(
            SourceConverter.TooManyConstructorArgs(
              Type.Tuple.Arity(Type.MaxArity).tpe.toDefined.name.ident,
              size,
              Type.MaxArity,
              tc.region
            )
          )
        }
      }

  private val unitPat =
    success(Pattern.PositionalStruct((PackageName.PredefName, unitName), Nil))

  private def stripGuardWrappers(
      expr: Expr[Declaration]
  ): Expr[Declaration] =
    expr match {
      case Expr.Annotation(in, _, _) => stripGuardWrappers(in)
      case Expr.Generic(_, in)       => stripGuardWrappers(in)
      case other                     => other
    }

  private def isPredefBoolConst(
      expr: Expr[Declaration],
      cons: Constructor
  ): Boolean =
    stripGuardWrappers(expr) match {
      case Expr.Global(PackageName.PredefName, c: Constructor, _)
          if c == cons =>
        true
      case _ => false
    }

  def makeTuplePattern[A](
      args: List[Pattern[(PackageName, Constructor), A]],
      region: Region
  ): Result[Pattern[(PackageName, Constructor), A]] =
    args match {
      case Nil      => unitPat
      case nonEmpty =>
        val size = nonEmpty.size
        val tupleCons = Type.Tuple.Arity(size)
        val defined = tupleCons.tpe.toDefined
        val pat = Pattern.PositionalStruct(
          (defined.packageName, defined.name.ident),
          nonEmpty
        )
        if (size <= Type.MaxArity) {
          success(pat)
        } else {
          SourceConverter.partial(
            SourceConverter.TooManyConstructorArgs(
              Type.Tuple.Arity(Type.MaxArity).tpe.toDefined.name.ident,
              size,
              Type.MaxArity,
              region
            ),
            pat
          )
        }
    }

  private def fromDecl(
      decl: Declaration,
      bound: Set[Bindable],
      topBound: TopScope,
      typeBound: Set[Type.Var.Bound]
  ): Result[Expr[Declaration]] = {
    implicit val parAp = SourceConverter.parallelIor
    def loop(decl: Declaration) = fromDecl(decl, bound, topBound, typeBound)
    def withBound(decl: Declaration, newB: Iterable[Bindable]) =
      fromDecl(decl, bound ++ newB, topBound, typeBound)

    sealed trait LinearDeclFrame
    case class BindingFrame(
        decl: Declaration,
        pat: Pattern.Parsed,
        value: Declaration.NonBinding,
        boundBefore: Set[Bindable]
    ) extends LinearDeclFrame
    case class ReplaceTagFrame(tag: Declaration) extends LinearDeclFrame

    @annotation.tailrec
    def collectLinearDeclFrames(
        current: Declaration,
        currentBound: Set[Bindable],
        framesRev: List[LinearDeclFrame],
        changed: Boolean
    ): (Declaration, Set[Bindable], List[LinearDeclFrame], Boolean) = {
      inline def collectTagged(inner: Declaration) =
        collectLinearDeclFrames(
          inner,
          currentBound,
          ReplaceTagFrame(current) :: framesRev,
          changed = true
        )

      current match {
        case Binding(BindingStatement(pat, value, Padding(_, rest))) =>
          collectLinearDeclFrames(
            rest,
            currentBound ++ pat.names,
            BindingFrame(current, pat, value, currentBound) :: framesRev,
            changed = true
          )
        case Comment(CommentStatement(_, Padding(_, inner))) =>
          collectTagged(inner)
        case CommentNB(CommentStatement(_, Padding(_, inner))) =>
          collectTagged(inner)
        case Parens(inner) =>
          collectTagged(inner)
        case other =>
          (other, currentBound, framesRev, changed)
      }
    }

    // A renamed recursive def is bound under a synthetic name that does
    // not occur in the source. Local temporaries must not capture it.
    def unusedLocalNames(): Iterator[Bindable] = {
      val inSource = decl.allNames
      unusedNames(n => bound(n) || inSource(n))
    }

    // A dict or set literal starts from a base collection and adds each
    // element to it with a Predef function: `add_Dict(dict, key, value)` or
    // `add_Set(set, item)`. `addArgs` gives the arguments one element passes
    // after the collection.
    def addToBase[F[_]](
        tag: Declaration,
        body: ListLang[F, NonBinding, Pattern.Parsed],
        updateFrom: Option[NonBinding],
        defaultBase: Name,
        addFn: Name
    )(addArgs: F[NonBinding] => List[NonBinding]): Result[Expr[Declaration]] = {
      def predef(name: Name): Expr[Declaration] =
        Expr.Global(PackageName.PredefName, name, tag)

      // The base is evaluated once, outside any comprehension bindings.
      val base: Result[Expr[Declaration]] = updateFrom match {
        case Some(from) => loop(from)
        case None       => success(predef(defaultBase))
      }

      val addExpr = predef(addFn)
      def add(
          coll: Expr[Declaration],
          args: List[Expr[Declaration]]
      ): Expr[Declaration] =
        Expr.buildApp(addExpr, coll :: args, tag)

      body match {
        case ListLang.Cons(items) =>
          // Insert in source order, like chained calls of the add function
          // and the comprehension fold below, so a later element replaces an
          // earlier one with an equal key or item.
          val decs: Result[List[List[Expr[Declaration]]]] =
            items.traverse(item => addArgs(item).traverse(loop))
          (base, decs).mapN((start, elems) => elems.foldLeft(start)(add))
        case ListLang.Comprehension(elem, binding, in, filter) =>
          // Fold in source order so the last included element wins.
          val newBound = binding.names
          val opExpr = predef(PredefName.value("foldl_List"))
          val accSymbol = unusedLocalNames().next()
          val init: Expr[Declaration] = Expr.Local(accSymbol, tag)
          val added =
            addArgs(elem).traverse(withBound(_, newBound)).map(add(init, _))

          val resExpr: Result[Expr[Declaration]] = filter match {
            case None        => added
            case Some(cond0) =>
              (added, withBound(cond0, newBound)).mapN { (added, cond) =>
                Expr.ifExpr(cond, added, init, cond0)
              }
          }
          val newPattern = convertPattern(binding, decl.region)
          (newPattern, resExpr, loop(in), base).mapN { (pat, res, in, start) =>
            val foldFn =
              Expr.buildPatternLambda(
                NonEmptyList(Pattern.Var(accSymbol), pat :: Nil),
                res,
                tag
              )
            Expr.buildApp(opExpr, in :: start :: foldFn :: Nil, tag)
          }
      }
    }

    // Each `as` in a binding pattern binds its value to the next of these
    // names (see solveBindingFrame). `decl` heads the chain of bindings, so
    // the names avoid every name in each binding's pattern, value and rest,
    // and since the chain shares the iterator, no two of them are the same.
    lazy val asValueNames: Iterator[Bindable] = unusedLocalNames()

    def solveBindingFrame(
        erest: Result[Expr[Declaration]],
        bindingDecl: Declaration,
        pat: Pattern.Parsed,
        value: Declaration.NonBinding,
        boundBefore: Set[Bindable]
    ): Result[Expr[Declaration]] = {
      val assignRegion = bindingDecl.region - value.region
      val rrhs = fromDecl(value, boundBefore, topBound, typeBound)

      // `(p as a) as b` binds both names to the same value: return the names
      // outermost first, and the pattern under them.
      @annotation.tailrec
      def peelNamed(
          pat: Pattern.Parsed,
          namesRev: List[Bindable]
      ): (List[Bindable], Pattern.Parsed) =
        pat match {
          case Pattern.Named(nm, innerPat) =>
            peelNamed(innerPat, nm :: namesRev)
          case other =>
            (namesRev.reverse, other)
        }

      def solvePat(
          pat: Pattern.Parsed,
          rhs: Result[Expr[Declaration]]
      ): Result[Expr[Declaration]] =
        pat match {
          case Pattern.Var(arg) =>
            (erest, rhs).parMapN { (e, rhsExpr) =>
              Expr.Let(
                arg,
                rhsExpr,
                e,
                RecursionKind.NonRecursive,
                bindingDecl
              )
            }
          case Pattern.Annotation(innerPat, tpe) =>
            toType(tpe, assignRegion).flatMap { realTpe =>
              // Move the annotation to the right so we can rebuild long
              // binding chains iteratively without changing semantics.
              val annotatedRhs = rhs.map { expr =>
                Expr.Annotation(expr, realTpe, expr.tag)
              }
              solvePat(innerPat, annotatedRhs)
            }
          case named @ Pattern.Named(_, _) =>
            // `p as n = value` evaluates `value` once: `n` names that value
            // and `p` destructures the same value. Solving `p` against a
            // second copy of `value` would evaluate it twice, and inside the
            // scope of `n`, where a `value` that mentions a name `n` shadows
            // would see the new `n` instead.
            //
            // So we bind the value once to a fresh synthetic name, alias
            // each name to it, and solve `p` against it. Solving `p` against
            // `n` itself would also work, but would count as a use of `n`
            // and hide an unused `n` from UnusedLetCheck. A `p` that has
            // another `as` under an annotation, as in `((q as m): T) as n`,
            // takes the next fresh name, so no level shadows another.
            val (names, innerPat) = peelNamed(named, Nil)
            val valueName = asValueNames.next()
            // tag the reference with the value, so errors about what `p`
            // matches point at the value, as they do without the `as`
            val shared: Expr[Declaration] = Expr.Local(valueName, value)
            (rhs, solvePat(innerPat, success(shared))).parMapN {
              (rhsExpr, innerExpr) =>
                val aliased = names.foldRight(innerExpr) { (n, body) =>
                  Expr.Let(
                    n,
                    shared,
                    body,
                    RecursionKind.NonRecursive,
                    bindingDecl
                  )
                }
                Expr.Let(
                  valueName,
                  rhsExpr,
                  aliased,
                  RecursionKind.NonRecursive,
                  bindingDecl
                )
            }
          case matchPat =>
            // TODO: we need the region on the pattern...
            // (https://github.com/johnynek/bosatsu/issues/132)
            (convertPattern(matchPat, assignRegion), erest, rhs).parMapN {
              (newPattern, e, rhsExpr) =>
                val expBranches = NonEmptyList.of(
                  Expr.Branch(newPattern, None, e)(using assignRegion)
                )
                Expr.Match(rhsExpr, expBranches, bindingDecl)
            }
        }

      solvePat(pat, rrhs)
    }

    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, PredefNames.True),
        Nil
      )
    val falsePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, PredefNames.False),
        Nil
      )

    def checkMatchesGuardShape(
        guard: Option[Declaration.NonBinding]
    ): Result[Unit] =
      guard match {
        case Some(g) if isUnparenthesizedGuardedMatches(g) =>
          SourceConverter.failure(
            SourceConverter.NestedGuardedMatchesInGuard(g, g.region)
          )
        case _ =>
          SourceConverter.successUnit
      }

    def ifElseRegion(
        ifCases: NonEmptyList[(Declaration.NonBinding, OptIndent[Declaration])],
        elseCase: OptIndent[Declaration]
    ): Region =
      ifCases.foldLeft(elseCase.get.region) { case (r, (cond, body)) =>
        r + cond.region + body.get.region
      }

    def rebuildIfElse(
        ifCases: NonEmptyList[(Declaration.NonBinding, OptIndent[Declaration])],
        elseCase: OptIndent[Declaration]
    ): Declaration.IfElse =
      IfElse(ifCases, elseCase)(using ifElseRegion(ifCases, elseCase))

    def conditionalAnnotationCheck(
        condDecl: Declaration.NonBinding,
        annots: List[TypeRef]
    ): Result[Option[Expr[Declaration]]] = {
      val trueExpr: Expr[Declaration] =
        Expr.Global(PackageName.PredefName, PredefNames.True, condDecl)

      annots.reverse.traverse(toType(_, condDecl.region)).map {
        case Nil =>
          None
        case tpes =>
          Some(
            tpes.foldLeft(trueExpr) { case (expr, tpe) =>
              Expr.Annotation(expr, tpe, condDecl)
            }
          )
      }
    }

    def lowerBooleanIfElse(
        ifCases: NonEmptyList[(Declaration.NonBinding, OptIndent[Declaration])],
        elseExpr: Result[Expr[Declaration]],
        elseTag: Declaration,
        tag: Declaration
    ): Result[Expr[Declaration]] = {
      val if1 = ifCases.traverse { case (condDecl, ifTrueDecl) =>
        (loop(condDecl), loop(ifTrueDecl.get)).mapN { (cond, ifTrue) =>
          (condDecl.region, cond, ifTrue)
        }
      }

      (if1, elseExpr).parMapN { (ifs, elseC) =>
        val (condRegion, cond, ifTrue) = ifs.head
        val trueBranch =
          Expr.Branch(truePat, None, ifTrue)(using condRegion)
        val falseGuardedBranches = ifs.tail.map {
          case (nextCondRegion, nextCond, nextIfTrue) =>
            Expr.Branch(falsePat, Some(nextCond), nextIfTrue)(using
              nextCondRegion
            )
        }
        val falseElseBranch =
          Expr.Branch(falsePat, None, elseC)(using elseTag.region)
        Expr.Match(
          cond,
          NonEmptyList(
            trueBranch,
            falseGuardedBranches.toList :+ falseElseBranch
          ),
          tag
        )
      }
    }

    def lowerConditionalIfElse(
        condDecl: Declaration.NonBinding,
        condMatches: Declaration.Matches,
        annots: List[TypeRef],
        ifTrueDecl: Declaration,
        elseExpr: Result[Expr[Declaration]],
        elseTag: Declaration
    ): Result[Expr[Declaration]] = {
      val pnames = condMatches.pattern.names
      val guardExpr =
        condMatches.guard
          .traverse(withBound(_, pnames))
          .map(_.filterNot(isPredefBoolConst(_, PredefNames.True)))
      val bodyExpr =
        (
          withBound(ifTrueDecl, pnames),
          conditionalAnnotationCheck(condDecl, annots)
        ).parMapN { (body, annCheck) =>
          annCheck match {
            case None =>
              body
            case Some(checkExpr) =>
              Expr.Let(
                Identifier.synthetic("conditional_matches_check"),
                checkExpr,
                body,
                RecursionKind.NonRecursive,
                condDecl
              )
          }
        }

      checkMatchesGuardShape(condMatches.guard).flatMap { _ =>
        (
          loop(condMatches.arg),
          convertPattern(condMatches.pattern, condDecl.region),
          guardExpr,
          bodyExpr,
          elseExpr
        ).parMapN { (arg, pat, guard, body, elseC) =>
          Expr.Match(
            arg,
            NonEmptyList(
              Expr.Branch(pat, guard, body)(using condDecl.region),
              Expr.Branch(Pattern.WildCard, None, elseC)(using
                elseTag.region
              ) :: Nil
            ),
            condDecl
          )
        }
      }
    }

    def convertMatchBranchGuard(
        guardDecl: Option[Declaration.NonBinding],
        outerNames: List[Bindable]
    ): Result[(Option[Expr.BranchGuard[Declaration]], List[Bindable])] =
      guardDecl match {
        case None =>
          success((None, Nil))
        case Some(condDecl @ ConditionalMatch(condMatches, annots)) =>
          val guardNames = condMatches.pattern.names
          checkMatchesGuardShape(condMatches.guard).flatMap { _ =>
            (
              withBound(condMatches.arg, outerNames),
              convertPattern(condMatches.pattern, condDecl.region),
              condMatches.guard
                .traverse(withBound(_, outerNames ++ guardNames))
                .map(_.filterNot(isPredefBoolConst(_, PredefNames.True))),
              conditionalAnnotationCheck(condDecl, annots)
            ).parMapN { (arg, pattern, guardOpt, checkExpr) =>
              (
                Some(
                  Expr.MatchGuard(arg, pattern, guardOpt, checkExpr)(using
                    condDecl.region
                  )
                ),
                guardNames
              )
            }
          }
        case Some(condDecl) =>
          withBound(condDecl, outerNames).map { guardExpr =>
            (
              Option(guardExpr)
                .filterNot(isPredefBoolConst(_, PredefNames.True))
                .map(Expr.BoolGuard(_)),
              Nil
            )
          }
      }

    def lowerIfElse(
        ifCases: NonEmptyList[(Declaration.NonBinding, OptIndent[Declaration])],
        elseCase: OptIndent[Declaration],
        tag: Declaration
    ): Result[Expr[Declaration]] = {
      val caseList = ifCases.toList
      val firstConditionalIdx =
        caseList.indexWhere { case (cond, _) =>
          ConditionalMatch.unapply(cond).nonEmpty
        }

      if (firstConditionalIdx < 0)
        lowerBooleanIfElse(ifCases, loop(elseCase.get), elseCase.get, tag)
      else if (firstConditionalIdx == 0) {
        val (condDecl, ifTrueDecl) = ifCases.head
        val (restExpr, restTag) =
          NonEmptyList.fromList(ifCases.tail) match {
            case None =>
              (loop(elseCase.get), elseCase.get)
            case Some(restIfs) =>
              val restDecl = rebuildIfElse(restIfs, elseCase)
              (lowerIfElse(restIfs, elseCase, restDecl), restDecl)
          }

        ConditionalMatch.unapply(condDecl) match {
          case Some((condMatches, annots)) =>
            lowerConditionalIfElse(
              condDecl,
              condMatches,
              annots,
              ifTrueDecl.get,
              restExpr,
              restTag
            )
          case None =>
            lowerBooleanIfElse(ifCases, loop(elseCase.get), elseCase.get, tag)
        }
      } else {
        val (prefixList, suffixList) = caseList.splitAt(firstConditionalIdx)
        val prefix = NonEmptyList(prefixList.head, prefixList.tail)
        val suffix = NonEmptyList(suffixList.head, suffixList.tail)
        val suffixDecl = rebuildIfElse(suffix, elseCase)

        // Keep the existing flat boolean lowering until a conditional `matches`
        // arm forces us to fall back to an explicit nested match.
        lowerBooleanIfElse(
          prefix,
          lowerIfElse(suffix, elseCase, suffixDecl),
          suffixDecl,
          tag
        )
      }
    }

    val (coreDecl, finalBound, framesRev, changed) =
      collectLinearDeclFrames(decl, bound, Nil, changed = false)

    if (changed) {
      val base = fromDecl(coreDecl, finalBound, topBound, typeBound)
      framesRev.foldLeft(base) {
        case (acc, BindingFrame(bindingDecl, pat, value, boundBefore)) =>
          solveBindingFrame(acc, bindingDecl, pat, value, boundBefore)
        case (acc, ReplaceTagFrame(tag)) =>
          acc.map(_.replaceTag(tag))
      }
    } else
      decl match {
        case Annotation(term, tpe) =>
          (loop(term), toType(tpe, decl.region))
            .parMapN(Expr.Annotation(_, _, decl))
        case Apply(fn, args, ApplyKind.Parens0) =>
          val unitExpr: Expr[Declaration] =
            Expr.Global(PackageName.PredefName, unitName, decl)
          val shapeChecked: Result[Unit] =
            args.toList match {
              case Declaration.TupleCons(Nil) :: Nil =>
                success(())
              case _ =>
                SourceConverter.partial(
                  SourceConverter.InvalidParens0Apply(args.size, decl.region),
                  ()
                )
            }
          fn match {
            case Declaration.Var(cons: Constructor) =>
              val withShape =
                (shapeChecked, loop(fn)).parMapN((_, fnExpr) => fnExpr)
              SourceConverter.addErrorKeepGoing(
                withShape,
                SourceConverter.ConstructorEmptyParens(cons, decl.region)
              )
            case _ =>
              // `f()` is sugar for `f(())`.
              (shapeChecked, loop(fn))
                .parMapN { (_, fnExpr) =>
                  Expr.buildApp(fnExpr, unitExpr :: Nil, decl)
                }
          }
        case Apply(fn, args, _) =>
          (loop(fn), args.toList.traverse(loop(_)))
            .parMapN(Expr.buildApp(_, _, decl))
        case op: ApplyOp =>
          op.foldInfix(loop) { (node, left, right) =>
            val opVar =
              resolveToVar[Declaration](node.op, node.opVar, bound, topBound)
            val result = (left, right).parMapN { (l, r) =>
              Expr.buildApp(opVar, l :: r :: Nil, node)
            }
            Operators.conflicts(node).foldLeft(result) { (acc, conflict) =>
              SourceConverter.addErrorKeepGoing(
                acc,
                SourceConverter.AmbiguousOperators(node, conflict)
              )
            }
          }
        case Binding(BindingStatement(pat, value, Padding(_, rest))) =>
          // collectLinearDeclFrames turns every binding into a BindingFrame, so
          // this case is not reached today; share the lowering so they can't
          // drift apart.
          solveBindingFrame(
            withBound(rest, pat.names),
            decl,
            pat,
            value,
            bound
          )
        case Comment(CommentStatement(_, Padding(_, decl))) =>
          loop(decl).map(_.replaceTag(decl))
        case CommentNB(CommentStatement(_, Padding(_, decl))) =>
          loop(decl).map(_.replaceTag(decl))
        case DefFn(defstmt @ DefStatement(_, _, _, _, _)) =>
          val inExpr = defstmt.result match {
            case (_, Padding(_, in)) =>
              fromDecl(in, bound + defstmt.name, topBound, typeBound)
          }
          val newBindings =
            defstmt.name :: defstmt.args.toList.flatMap(_.patternNames)
          val typeBoundInBody = typeBound ++ defStatementTypeVars(defstmt)
          val lambda = toLambdaExpr(defstmt, decl.region, success(decl))(res =>
            fromDecl(
              res._1.get,
              bound ++ newBindings,
              topBound,
              typeBoundInBody
            )
          )

          (inExpr, lambda).parMapN { (in, lam0) =>
            val lam =
              defstmt.typeArgs match {
                case Some(_) => lam0
                case None    =>
                  // Nested defs without explicit type params should only quantify
                  // vars that are local to this lambda body:
                  // - typeBound contains vars already bound in outer scopes
                  //   (threaded from enclosing defs/annotations), so those stay shared.
                  // - inTypeVars are vars needed by the continuation after this def, so
                  //   quantifying them here would incorrectly hide them from `in`.
                  // Any remaining free vars belong to this def and become its implicit forall.
                  val inTypeVars = Expr.freeBoundTyVars(in).toSet
                  val localTypeVars = Expr
                    .freeBoundTyVars(lam0)
                    .filterNot(tv => typeBound(tv) || inTypeVars(tv))
                  Expr.forAll(localTypeVars.map((_, Kind.Type)), lam0)
              }
            // We rely on TypedExprRecursionCheck (post-typechecking) to rule out bad recursions
            val boundName = defstmt.name
            val rec =
              if (UnusedLetCheck.freeBound(lam).contains(boundName))
                RecursionKind.Recursive
              else RecursionKind.NonRecursive
            Expr.Let(boundName, lam, in, recursive = rec, decl)
          }
        case IfElse(ifCases, elseCase) =>
          lowerIfElse(ifCases, elseCase, decl)
        case tern @ Ternary(t, c, f) =>
          loop(
            IfElse(NonEmptyList.one((c, OptIndent.same(t))), OptIndent.same(f))(
              using tern.region
            )
          )
        case Lambda(args, body) =>
          val names = args.patternNames
          val argsRes = checkParameterNames(names, decl.region).flatMap { _ =>
            args.traverse(convertPattern(_, decl.region))
          }
          val bodyRes = withBound(body, names)
          (argsRes, bodyRes).parMapN { (args, body) =>
            Expr.buildPatternLambda(args, body, decl)
          }
        case la @ LeftApply(_, _, _, _) =>
          loop(la.rewrite).map(_.replaceTag(decl))
        case Literal(lit) =>
          success(Expr.Literal(lit, decl))
        case Parens(p) =>
          loop(p).map(_.replaceTag(decl))
        case Var(ident) =>
          success(resolveToVar(ident, decl, bound, topBound))
        case Match(kind, arg, branches) =>
          /*
           * The source match mode (`match`/`recur`/`loop`) on tags is used by
           * TypedExprRecursionCheck before lowering/normalization.
           */
          val expBranches = branches.get.traverse { branch =>
            val pat = branch.pattern
            val branchDecl = branch.body.get
            val branchPatternRegion = branch.patternRegion
            val newPattern = convertPattern(pat, branchPatternRegion)
            val guardNode = convertMatchBranchGuard(branch.guard, pat.names)
            (newPattern, guardNode).tupled.flatMap {
              case (pat, (guard, extraNames)) =>
                withBound(branchDecl, pat.names ++ extraNames).map { body =>
                  Expr.Branch.fromGuardNode(pat, guard, body)(using
                    branchPatternRegion
                  )
                }
            }
          }
          (loop(arg), expBranches).parMapN(Expr.Match(kind, _, _, decl))
        case m @ Matches(a, p, guard) =>
          // x matches p ==
          // match x:
          //   p: True
          //   _: False
          val hasPatternBindings = p.names.nonEmpty
          val isDefinitelyTotal = p.definitelyTotal
          val True: Expr[Declaration] =
            Expr.Global(PackageName.PredefName, PredefNames.True, m)
          val False: Expr[Declaration] = Expr.Global(
            PackageName.PredefName,
            PredefNames.False,
            m
          )
          val guardExpr =
            guard
              .traverse(withBound(_, p.names))
              .map(_.filterNot(isPredefBoolConst(_, PredefNames.True)))

          // A syntactic guard keeps bindings local to the predicate even if the
          // guard later fails to convert. Only a successfully-canonicalized
          // `if True` is treated as effectively unguarded again.
          val isEffectivelyUnguarded =
            guard match {
              case None    => true
              case Some(_) =>
                guardExpr.toOption match {
                  case Some(None) => true
                  case _          => false
                }
            }

          val rawPattern = convertPattern(p, m.region)
          val checkedPattern =
            if (isEffectivelyUnguarded && hasPatternBindings)
              rawPattern.map(_.unbind)
            else rawPattern
          val withDiagnostics =
            if (isEffectivelyUnguarded && hasPatternBindings) {
              SourceConverter.addErrorKeepGoing(
                checkedPattern,
                SourceConverter.MatchesPatternBinding(p, m.region)
              )
            } else checkedPattern
          val checkedPattern1 =
            if (isEffectivelyUnguarded && isDefinitelyTotal) {
              SourceConverter.addErrorKeepGoing(
                withDiagnostics,
                SourceConverter.MatchesPatternAlwaysTrue(p, m.region)
              )
            } else withDiagnostics

          checkMatchesGuardShape(guard).flatMap { _ =>
            (loop(a), checkedPattern1, guardExpr).mapN { (a, p, guard1) =>
              val tag =
                if (guard.nonEmpty && guard1.isEmpty)
                  Matches(m.arg, m.pattern, None)(using m.region)
                else m
              val branches =
                if (isDefinitelyTotal && guard1.isEmpty) {
                  NonEmptyList.one(
                    Expr.Branch(Pattern.WildCard, None, True)(using m.region)
                  )
                } else {
                  NonEmptyList(
                    Expr.Branch(p, guard1, True)(using m.region),
                    Expr.Branch(Pattern.WildCard, None, False)(using
                      m.region
                    ) :: Nil
                  )
                }
              Expr.Match(a, branches, tag)
            }
          }
        case tc @ TupleCons(its)   => makeTuple(tc, its)(loop)
        case s @ StringDecl(parts) =>
          // a single string item should be converted
          // to that thing,
          // two or more should be converted this to concat_all_String([items])

          def charToString(expr: Expr[Declaration]): Expr[Declaration] = {
            val fnName: Expr[Declaration] =
              Expr.Global(
                PackageName.PredefName,
                PredefNames.char_to_String,
                expr.tag
              )

            Expr.buildApp(fnName, expr :: Nil, expr.tag)
          }

          val decls = parts.parTraverse {
            case StringDecl.Literal(r, str) => loop(Literal(Lit(str))(using r))
            case StringDecl.CharExpr(decl)  => loop(decl).map(charToString)
            case StringDecl.StrExpr(decl)   => loop(decl)
          }

          decls.map {
            case NonEmptyList(one, Nil) => one
            case twoOrMore              =>
              def listOf(
                  expr: List[Expr[Declaration]],
                  restDecl: Declaration
              ): Expr[Declaration] =
                expr match {
                  case Nil =>
                    Expr.Global(
                      PackageName.PredefName,
                      PredefNames.EmptyList,
                      restDecl
                    )
                  case h :: tail =>
                    val cons = Expr.Global(
                      PackageName.PredefName,
                      PredefNames.NonEmptyList,
                      restDecl
                    )
                    val tailExpr = listOf(tail, h.tag)
                    Expr.buildApp(cons, h :: tailExpr :: Nil, restDecl)
                }

              val fnName: Expr[Declaration] =
                Expr.Global(
                  PackageName.PredefName,
                  PredefNames.concat_all_String,
                  s
                )

              Expr.buildApp(fnName, listOf(twoOrMore.toList, s) :: Nil, s)
          }
        case l @ ListDecl(list) =>
          list match {
            case ListLang.Cons(items) =>
              val revDecs: Result[List[SpliceOrItem[Expr[Declaration]]]] =
                items.reverse.traverse {
                  case SpliceOrItem.Splice(s) =>
                    loop(s).map(SpliceOrItem.Splice(_))
                  case SpliceOrItem.Item(item) =>
                    loop(item).map(SpliceOrItem.Item(_))
                }

              val pn = PackageName.PredefName
              val Empty: Expr[Declaration] =
                Expr.Global(pn, PredefNames.EmptyList, l)
              val consFn =
                Expr.Global[Declaration](pn, PredefNames.NonEmptyList, l)
              val concatFn =
                Expr.Global[Declaration](pn, PredefNames.concat_List, l)
              def cons(
                  head: Expr[Declaration],
                  tail: Expr[Declaration]
              ): Expr[Declaration] =
                Expr.buildApp(consFn, head :: tail :: Nil, l)

              def concat(
                  headList: Expr[Declaration],
                  tail: Expr[Declaration]
              ): Expr[Declaration] =
                Expr.buildApp(concatFn, headList :: tail :: Nil, l)

              revDecs.map(_.foldLeft(Empty) {
                case (tail, SpliceOrItem.Item(i)) =>
                  cons(i, tail)
                case (Empty, SpliceOrItem.Splice(s)) =>
                  // concat(s, Empty) = s
                  s
                case (tail, SpliceOrItem.Splice(s)) =>
                  concat(s, tail)
              })
            case ListLang.Comprehension(res, binding, in, filter) =>
              /*
               * [x for y in z] ==
               * z.map_List(y ->
               *   x)
               *
               * [x for y in z if w] =
               * z.flat_map_List(y ->
               *   if w: [x]
               *   else: []
               * )
               *
               * [*x for y in z] =
               * z.flat_map_List(y ->
               *   x
               * )
               *
               * [*x for y in z if w] =
               * z.flat_map_List(y ->
               *   if w: x
               *   else: []
               * )
               */
              val pn = PackageName.PredefName
              val opName = (res, filter) match {
                case (SpliceOrItem.Item(_), None) =>
                  "map_List"
                case (SpliceOrItem.Item(_) | SpliceOrItem.Splice(_), _) =>
                  "flat_map_List"
              }
              val newBound = binding.names
              val opExpr: Expr[Declaration] =
                Expr.Global(pn, Name(opName), l)
              val resExpr: Result[Expr[Declaration]] =
                filter match {
                  case None       => withBound(res.value, newBound)
                  case Some(cond) =>
                    // To do filters, we lift all results into lists,
                    // so single items must be made singleton lists
                    val empty: Expr[Declaration] =
                      Expr.Global(pn, PredefNames.EmptyList, cond)
                    val ressing = res match {
                      case SpliceOrItem.Item(r) =>
                        val rdec: Declaration = r
                        // here we lift the result into a a singleton list
                        withBound(r, newBound).map { ritem =>
                          Expr.App(
                            Expr.Global(
                              pn,
                              PredefNames.NonEmptyList,
                              rdec
                            ),
                            NonEmptyList(ritem, empty :: Nil),
                            rdec
                          )
                        }
                      case SpliceOrItem.Splice(r) => withBound(r, newBound)
                    }

                    (withBound(cond, newBound), ressing).mapN { (c, sing) =>
                      Expr.ifExpr(c, sing, empty, cond)
                    }
                }
              (convertPattern(binding, decl.region), resExpr, loop(in)).mapN {
                (newPattern, resExpr, in) =>
                  val fnExpr: Expr[Declaration] =
                    Expr.buildPatternLambda(
                      NonEmptyList.of(newPattern),
                      resExpr,
                      l
                    )
                  Expr.buildApp(opExpr, in :: fnExpr :: Nil, l)
              }
          }
        case l @ DictDecl(dict, updateFrom) =>
          addToBase(
            l,
            dict,
            updateFrom,
            PredefName.value("string_Dict"),
            PredefName.value("add_Dict")
          ) { case KVPair(k, v) => k :: v :: Nil }
        case l @ SetDecl(set, updateFrom) =>
          addToBase[Id](
            l,
            set.toListLang,
            updateFrom,
            PredefName.value("string_Set"),
            PredefName.value("add_Set")
          )(_ :: Nil)
        case rc @ RecordConstructor(name, args, updateFrom) =>
          val (p, c) = nameToCons(name)
          val cons: Expr[Declaration] = Expr.Global(p, c, rc)
          def argExpr(
              arg: RecordArg
          ): (Bindable, Result[Expr[Declaration]]) =
            arg match {
              case RecordArg.Simple(b) =>
                (b, success(resolveToVar(b, rc, bound, topBound)))
              case RecordArg.Pair(k, v) =>
                (k, loop(v))
            }

          val mappingList = args.toList.map(argExpr)
          val mapping =
            mappingList.foldLeft(
              Map.empty[Bindable, Result[Expr[Declaration]]]
            ) { case (acc, (k, v)) =>
              acc.updated(k, v)
            }

          localTypeEnv.flatMap { env =>
            env.getConstructor(p, c) match {
              case Some((definedType, constructorFn)) =>
                val params = constructorFn.args
                val paramNamesList = params.map(_.name)
                val paramNames = paramNamesList.toSet
                // here are all the fields we don't understand
                val extra = mappingList.collect {
                  case (k, _) if !paramNames(k) => k
                }

                def addUnexpectedFieldError[A](res: Result[A]): Result[A] =
                  NonEmptyList.fromList(extra) match {
                    case None        => res
                    case Some(extra) =>
                      SourceConverter.addError(
                        res,
                        SourceConverter.UnexpectedField(
                          name,
                          rc,
                          extra,
                          paramNamesList,
                          rc.region
                        )
                      )
                  }

                lazy val present =
                  mappingList.iterator
                    .map(_._1)
                    .foldLeft(SortedSet.empty[Bindable])(_ + _)

                def get(b: Bindable): Result[Expr[Declaration]] =
                  mapping.get(b) match {
                    case Some(expr) => expr
                    case None       =>
                      params.find(_.name == b).flatMap(_.defaultBinding) match {
                        case Some(defaultName) =>
                          SourceConverter.success(
                            Expr.Global(p, defaultName, rc)
                          )
                        case None =>
                          SourceConverter.failure(
                            SourceConverter.MissingArg(
                              name,
                              rc,
                              present,
                              b,
                              rc.region
                            )
                          )
                      }
                  }

                updateFrom match {
                  case None =>
                    val exprArgs = params.traverse(param => get(param.name))

                    val res = exprArgs.map { args =>
                      Expr.buildApp(cons, args.toList, rc)
                    }
                    addUnexpectedFieldError(res)
                  case Some(baseExpr) =>
                    val duplicatedFields = {
                      val (_, _, dupsRev) = mappingList.foldLeft(
                        (
                          Set.empty[Bindable],
                          Set.empty[Bindable],
                          List.empty[Bindable]
                        )
                      ) { case ((seen, dupSet, dupsRev), (field, _)) =>
                        if (!seen(field))
                          (seen + field, dupSet, dupsRev)
                        else if (dupSet(field))
                          (seen, dupSet, dupsRev)
                        else
                          (seen, dupSet + field, field :: dupsRev)
                      }
                      dupsRev.reverse
                    }

                    val omitted =
                      params.filterNot(p => mapping.contains(p.name))
                    val freshNames = unusedLocalNames()
                    val copyFromBase =
                      omitted.iterator
                        .map(param => (param.name, freshNames.next()))
                        .toMap

                    val patternArgs = params.map { param =>
                      if (mapping.contains(param.name)) Pattern.WildCard
                      else Pattern.Var(copyFromBase(param.name))
                    }
                    val updatedPattern =
                      Pattern.PositionalStruct((p, c), patternArgs)

                    val updatedArgs: Result[List[Expr[Declaration]]] =
                      params.traverse { param =>
                        mapping.get(param.name) match {
                          case Some(explicit) => explicit
                          case None           =>
                            SourceConverter.success(
                              Expr.Local(copyFromBase(param.name), rc)
                            )
                        }
                      }

                    val rebuilt = updatedArgs.map { args =>
                      Expr.buildApp(cons, args, rc)
                    }

                    val matchExpr = (loop(baseExpr), rebuilt).parMapN {
                      (scrutinee, rebuiltValue) =>
                        val updateBranch =
                          Expr.Branch(updatedPattern, None, rebuiltValue)(using
                            rc.region
                          )
                        val branches =
                          if (definedType.constructors.lengthCompare(1) == 0)
                            NonEmptyList.one(updateBranch)
                          else {
                            val fallback = freshNames.next()
                            NonEmptyList(
                              updateBranch,
                              Expr.Branch(
                                Pattern.Var(fallback),
                                None,
                                Expr.Local(fallback, rc)
                              )(using rc.region) :: Nil
                            )
                          }

                        Expr.Match(scrutinee, branches, rc)
                    }

                    val withDupErr =
                      NonEmptyList.fromList(duplicatedFields) match {
                        case None       => matchExpr
                        case Some(dups) =>
                          SourceConverter.addErrorKeepGoing(
                            matchExpr,
                            SourceConverter.RecordUpdateDuplicateField(
                              name,
                              rc,
                              dups,
                              rc.region
                            )
                          )
                      }

                    val withExplicitErr =
                      if (mapping.isEmpty)
                        SourceConverter.addErrorKeepGoing(
                          withDupErr,
                          SourceConverter.RecordUpdateRequiresExplicitField(
                            name,
                            rc,
                            rc.region
                          )
                        )
                      else withDupErr

                    val withBaseErr =
                      if (omitted.isEmpty)
                        SourceConverter.addErrorKeepGoing(
                          withExplicitErr,
                          SourceConverter.RecordUpdateNoFieldsFromBase(
                            name,
                            rc,
                            rc.region
                          )
                        )
                      else withExplicitErr

                    val withSingleConstructorErr =
                      if (definedType.constructors.lengthCompare(1) == 0)
                        withBaseErr
                      else
                        SourceConverter.addErrorKeepGoing(
                          withBaseErr,
                          SourceConverter.RecordUpdateRequiresSingleConstructor(
                            name,
                            definedType.name,
                            definedType.constructors.size,
                            rc,
                            rc.region
                          )
                        )

                    addUnexpectedFieldError(withSingleConstructorErr)
                }
              case None =>
                SourceConverter.failure(
                  SourceConverter.UnknownConstructor(
                    name,
                    rc,
                    env.typeConstructors.keysIterator.map(_._2).toList,
                    decl.region
                  )
                )
            }
          }
      }
  }

  private def toType(t: TypeRef, region: Region): Result[Type] =
    TypeRefConverter[Result](t)(nameToType(_, region))

  private def validateAliasTypeScope(
      rhs: Type,
      region: Region,
      scopeEnv: TypeEnv[Any]
  ): Result[Type] = {
    // Resolve names with the normal type converter first so imports and predef
    // behave exactly like data declarations. Then enforce the alias-specific
    // source-order rule by rejecting local references that are not yet in scope.
    val missingLocalRefs =
      Type
        .allConsts(rhs :: Nil)
        .collect {
          case Type.TyConst(Type.Const.Defined(`thisPackage`, tn))
              if localTypeNames(tn.ident) &&
                scopeEnv.getType(thisPackage, tn).isEmpty &&
                scopeEnv.getTypeAlias(thisPackage, tn).isEmpty =>
            tn.ident
        }
        .distinct

    missingLocalRefs.foldLeft(success(rhs): Result[Type]) { (acc, name) =>
      SourceConverter.addErrorKeepGoing(
        acc,
        SourceConverter.UnknownTypeName(name, region)
      )
    }
  }

  private def defStatementTypeVars[B](
      ds: DefStatement[Pattern.Parsed, B]
  ): Set[Type.Var.Bound] = {
    val explicitVars =
      ds.typeArgs.iterator.flatMap(_.toList.iterator).map(_._1.toBoundVar)
    val argVars =
      ds.args.iterator
        .flatMap(_.toList.iterator)
        .flatMap(_.typesIn)
        .flatMap(TypeRef.freeTypeRefVars)
        .map(_.toBoundVar)
    val retVars =
      ds.retType.iterator
        .flatMap(TypeRef.freeTypeRefVars(_).iterator)
        .map(_.toBoundVar)

    (explicitVars ++ argVars ++ retVars).toSet
  }

  private type DefinitionStateType =
    ((Set[Type.TyVar], List[Type.TyVar]), LazyList[Type.TyVar])
  private type DefinitionVarState[A] = State[DefinitionStateType, A]

  private val nextDefinitionTypeVar: DefinitionVarState[Type.TyVar] =
    State[DefinitionStateType, Type.TyVar] { case ((set, lst), vs) =>
      val vs1 = vs.dropWhile(set)
      val v = vs1.head
      val vs2 = vs1.tail
      (((set + v, v :: lst), vs2), v)
    }

  private def buildDefinitionParam(
      p: (Bindable, Option[Type])
  ): DefinitionVarState[(Bindable, Type)] =
    p match {
      case (parname, Some(tpe)) =>
        State.pure((parname, tpe))
      case (parname, None) =>
        nextDefinitionTypeVar.map(v => (parname, v))
    }

  private def buildDefinitionParams(
      args: List[(Bindable, Option[Type])]
  ): DefinitionVarState[List[(Bindable, Type)]] =
    args.traverse(buildDefinitionParam)

  private def defaultBindingForParam(
      typeName: TypeName,
      constructorName: Constructor,
      paramIndex: Int,
      paramType: Type
  ): Bindable = {
    val digest = Hashable
      .hash(
        Algo.blake3Algo,
        (
          "DefaultNameV1",
          thisPackage,
          typeName,
          constructorName,
          paramIndex,
          paramType
        )
      )
      .hash
      .hex
    Identifier.synthetic("default$" + digest)
  }

  private def closeDefaultParamType(
      paramType: Type,
      kindHints: Map[Type.Var.Bound, Kind]
  ): Type = {
    val quantified =
      Type.freeBoundTyVars(paramType :: Nil).map { tv =>
        (tv, kindHints.getOrElse(tv, Kind.Type))
      }
    Type.forAll(quantified, paramType)
  }

  private def existingDefinitionVars[A](
      ps: List[(A, Option[Type])]
  ): List[Type.TyVar] = {
    val pt = ps.flatMap(_._2)
    Type.freeTyVars(pt).map(Type.TyVar(_))
  }

  private def updateInferredWithDeclaredTypeArgs(
      typeArgs: Option[NonEmptyList[(TypeRef.TypeVar, Option[Kind.Arg])]],
      typeParams0: List[Type.Var.Bound],
      tds: TypeStatement
  ): Result[List[(Type.Var.Bound, Option[Kind.Arg])]] =
    typeArgs match {
      case None       => success(typeParams0.map((_, None)))
      case Some(decl) =>
        val neBound = decl.map { case (v, k) => (v.toBoundVar, k) }
        val declSet = neBound.toList.iterator.map(_._1).toSet
        val missingFromDecl = typeParams0.filterNot(declSet)
        if ((declSet.size != neBound.size) || missingFromDecl.nonEmpty) {
          val bestEffort =
            neBound.toList.distinctBy(_._1) ::: missingFromDecl.map((_, None))
          // we have a lint that fails if declTV is not
          // a superset of what you would derive from the args
          // the purpose here is to control the *order* of
          // and to allow introducing phantom parameters, not
          // it is confusing if some are explicit, but some are not
          SourceConverter.partial(
            SourceConverter.InvalidTypeParameters(decl, typeParams0, tds),
            bestEffort
          )
        } else success(neBound.toList ::: missingFromDecl.map((_, None)))
    }

  private def validateConstructorArgCount(
      nm: Constructor,
      args: Int,
      region: Region
  ): Result[Unit] =
    if (args <= Type.FnType.MaxSize) SourceConverter.successUnit
    else
      SourceConverter.partial(
        SourceConverter
          .TooManyConstructorArgs(nm, args, Type.FnType.MaxSize, region),
        ()
      )

  def toDefinition(
      pname: PackageName,
      tds: TypeDefinitionStatement
  ): Result[rankn.DefinedType[Option[Kind.Arg]]] = {
    import Statement._

    // TODO we have to make sure we don't have more than 8 arguments to a struct
    // or the constructor Fn won't be a valid function
    tds match {
      case Struct(nm, typeArgs, args) =>
        validateConstructorArgCount(nm, args.length, tds.region) *>
          args
            .traverse { arg =>
              arg.tpe.traverse(toType(_, tds.region)).map(arg -> _)
            }
            .flatMap { argsWithType =>
              val argsType = argsWithType.map { case (arg, optTpe) =>
                (arg.name, optTpe)
              }
              val declVars = typeArgs.iterator.flatMap(_.toList).map { p =>
                Type.TyVar(p._1.toBoundVar)
              }
              val initVars = existingDefinitionVars(argsType)
              val initState = (
                (initVars.toSet ++ declVars, initVars.reverse),
                Type.allBinders.map(Type.TyVar(_))
              )
              val (((_, typeVars), _), params) =
                buildDefinitionParams(argsType).run(initState).value
              // we reverse to make sure we see in traversal order
              val typeParams0 = reverseMap(typeVars) { tv =>
                tv.toVar match {
                  case b @ Type.Var.Bound(_) => b
                  // $COVERAGE-OFF$ this should be unreachable
                  case unexpected =>
                    sys.error(
                      s"unexpectedly parsed a non bound var: $unexpected"
                    )
                  // $COVERAGE-ON$
                }
              }

              updateInferredWithDeclaredTypeArgs(typeArgs, typeParams0, tds)
                .map { typeParams =>
                  val tname = TypeName(nm)
                  val kindHints: Map[Type.Var.Bound, Kind] =
                    typeParams.iterator.map { case (tv, optKa) =>
                      tv -> optKa.fold[Kind](Kind.Type)(_.kind)
                    }.toMap
                  val constructorParams = params.zipWithIndex.map {
                    case ((name, tpe), idx) =>
                      val maybeDefaultType =
                        argsWithType(idx)._1.default
                          .map(_ => closeDefaultParamType(tpe, kindHints))
                      val defaultBinding =
                        maybeDefaultType.map { defaultType =>
                          defaultBindingForParam(
                            tname,
                            nm,
                            idx,
                            defaultType
                          )
                        }
                      val defaultType = maybeDefaultType
                      rankn.ConstructorParam(
                        name,
                        tpe,
                        defaultBinding,
                        defaultType
                      )
                  }
                  val consFn = rankn.ConstructorFn(nm, constructorParams)

                  rankn.DefinedType(pname, tname, typeParams, consFn :: Nil)
                }
            }
      case Enum(nm, typeArgs, items) =>
        toEnumDefinition(pname, tds, nm, typeArgs, items)
      case ExternalStruct(nm, targs) =>
        // An external representation may use a parameter even though no fields
        // are visible here. Default to invariance instead of inferring phantom
        // variance from the empty constructor list.
        success(
          rankn.DefinedType(
            pname,
            TypeName(nm),
            targs.map { case (TypeRef.TypeVar(v), optK) =>
              (Type.Var.Bound(v), Some(optK.getOrElse(Kind.Type.in)))
            },
            Nil
          )
        )
    }
  }

  def toTypeAlias(
      pname: PackageName,
      scopeEnv: TypeEnv[Any],
      tas: Statement.TypeAlias
  ): Result[rankn.TypeAlias[Option[Kind.Arg]]] =
    toType(tas.body, tas.region)
      .flatMap(validateAliasTypeScope(_, tas.region, scopeEnv))
      .flatMap { rhs =>
        val discovered =
          Type
            .freeTyVars(rhs :: Nil)
            .collect { case b @ Type.Var.Bound(_) => b }
            .foldLeft(List.empty[Type.Var.Bound]) { (acc, tv) =>
              if (acc.contains(tv)) acc
              else acc :+ tv
            }

        updateInferredWithDeclaredTypeArgs(tas.typeArgs, discovered, tas).map {
          typeParams =>
            rankn.TypeAlias(
              pname,
              TypeName(tas.name),
              typeParams,
              rhs
            )
        }
      }

  private def toEnumDefinition(
      pname: PackageName,
      tds: TypeDefinitionStatement,
      nm: Constructor,
      typeArgs: Option[NonEmptyList[(TypeRef.TypeVar, Option[Kind.Arg])]],
      items: OptIndent[NonEmptyList[Statement.EnumBranch]]
  ): Result[rankn.DefinedType[Option[Kind.Arg]]] = {
    val topDeclaredSet =
      typeArgs.iterator.flatMap(_.toList).map(_._1.toBoundVar).toSet

    // Phase 1: validate constructor arity and convert constructor arg annotations.
    val convertedCtorArgs: Result[
      List[(Statement.EnumBranch, List[(Bindable, Option[Type])])]
    ] =
      items.get.toList.traverse { item =>
        validateConstructorArgCount(item.name, item.args.length, item.region) *>
          item.args
            .traverse { arg =>
              arg.tpe.traverse(toType(_, item.region)).map((arg.name, _))
            }
            .map(item -> _)
      }

    convertedCtorArgs.flatMap { conArgs =>
      // Phase 2: infer constructor parameter types and collect discovered type variables.
      val constructorsS = conArgs.traverse { case (item, argsType) =>
        buildDefinitionParams(argsType).map(params => (item, params))
      }
      val declVars = (
        typeArgs.iterator.flatMap(_.toList) ++
          conArgs.iterator.flatMap { case (item, _) =>
            item.typeArgs.iterator.flatMap(_.toList)
          }
      ).map(p => Type.TyVar(p._1.toBoundVar))
      val initVars = existingDefinitionVars(conArgs.toList.flatMap(_._2))
      val initState: DefinitionStateType = (
        (initVars.toSet ++ declVars, initVars.reverse),
        Type.allBinders.map(Type.TyVar(_))
      )
      val (((_, typeVars), _), constructors) =
        constructorsS.run(initState).value
      val discoveredTop0 = reverseMap(typeVars) { tv =>
        tv.toVar match {
          case b @ Type.Var.Bound(_) => b
          // $COVERAGE-OFF$ this should be unreachable
          case unexpected =>
            sys.error(s"unexpectedly parsed a non bound var: $unexpected")
          // $COVERAGE-ON$
        }
      }

      // Phase 3: analyze enum/branch type-variable scoping and detect scope issues.
      val hasExplicitBranches = constructors.exists(_._1.typeArgs.nonEmpty)
      val scopedMode = typeArgs.nonEmpty || hasExplicitBranches
      val branchDeclaredSet =
        constructors.iterator.flatMap { case (item, _) =>
          item.typeArgs.iterator.flatMap(_.toList).map(_._1.toBoundVar)
        }.toSet
      val missingBranchTypeParams =
        if (scopedMode) {
          constructors.toList.flatMap { case (item, params) =>
            val localDeclared =
              item.typeArgs.iterator
                .flatMap(_.toList)
                .map(_._1.toBoundVar)
                .toSet
            val free = Type.freeTyVars(params.map(_._2)).collect {
              case b: Type.Var.Bound => b
            }
            val missing =
              free.filterNot { tv =>
                topDeclaredSet(tv) || localDeclared(tv)
              }
            NonEmptyList
              .fromList(missing.distinct.sorted)
              .map((item, _))
              .toList
          }
        } else Nil
      val explicitTopUses: Set[Type.Var.Bound] =
        conArgs.iterator.flatMap { case (_, argsType) =>
          Type.freeTyVars(argsType.flatMap(_._2)).collect {
            case b: Type.Var.Bound if topDeclaredSet(b) => b
          }
        }.toSet
      val ambiguousTopTypeParams =
        topDeclaredSet.diff(explicitTopUses).toList.sorted
      val preferAmbiguousTopError =
        typeArgs.nonEmpty &&
          !hasExplicitBranches &&
          missingBranchTypeParams.nonEmpty &&
          ambiguousTopTypeParams.nonEmpty
      val missingBranchTypesSet =
        missingBranchTypeParams.iterator.flatMap(_._2.toList).toSet
      val discoveredForTop =
        if (hasExplicitBranches) discoveredTop0.filterNot(branchDeclaredSet)
        else discoveredTop0.filterNot(missingBranchTypesSet)

      // Phase 4: derive top-level parameters and attach enum scoping diagnostics.
      val multipleOwners = {
        val topDeclaredList =
          typeArgs.iterator.flatMap(_.toList).map(_._1.toBoundVar).toList
        val topDeclaredSet = topDeclaredList.toSet
        val topDeclaredCounts =
          topDeclaredList.groupBy(identity).view.mapValues(_.length).toMap
        val topDupes = topDeclaredCounts.collect {
          case (b, cnt) if cnt > 1 => b
        }.toSet

        val branchDeclaredLists
            : List[(Statement.EnumBranch, List[Type.Var.Bound])] =
          constructors.toList.map { case (item, _) =>
            val local =
              item.typeArgs.iterator
                .flatMap(_.toList)
                .map(_._1.toBoundVar)
                .toList
            (item, local)
          }
        val duplicateWithinBranch
            : Map[Type.Var.Bound, List[Statement.EnumBranch]] =
          branchDeclaredLists
            .flatMap { case (item, local) =>
              local
                .groupBy(identity)
                .collect {
                  case (b, owners) if owners.lengthCompare(1) > 0 => (b, item)
                }
            }
            .groupBy(_._1)
            .view
            .mapValues(_.map(_._2).distinct)
            .toMap
        val topBranchOverlap: Map[Type.Var.Bound, List[Statement.EnumBranch]] =
          branchDeclaredLists
            .flatMap { case (item, local) =>
              local.distinct.filter(topDeclaredSet).map(_ -> item)
            }
            .groupBy(_._1)
            .view
            .mapValues(_.map(_._2).distinct)
            .toMap

        val invalidVars =
          (topDupes.iterator ++
            duplicateWithinBranch.keysIterator ++
            topBranchOverlap.keysIterator).toSet.toList.sorted

        invalidVars.flatMap { tv =>
          val topOwners = {
            val count = topDeclaredCounts.getOrElse(tv, 0)
            if (count <= 0) Nil
            else {
              val base = s"enum ${nm.sourceCodeRepr}[${tv.name}]"
              if (count == 1) base :: Nil
              else s"$base (declared $count times)" :: Nil
            }
          }
          val overlapOwners =
            topBranchOverlap
              .getOrElse(tv, Nil)
              .map(item => s"branch ${item.name.sourceCodeRepr}[${tv.name}]")
          val branchDuplicateOwners =
            duplicateWithinBranch
              .getOrElse(tv, Nil)
              .map(item =>
                s"branch ${item.name.sourceCodeRepr}[${tv.name}] (declared more than once)"
              )

          NonEmptyList
            .fromList(
              (topOwners ::: overlapOwners ::: branchDuplicateOwners).distinct
            )
            .map(tv -> _)
        }
      }
      val topParams =
        updateInferredWithDeclaredTypeArgs(typeArgs, discoveredForTop, tds)
      val topParamsChecked =
        if (
          hasExplicitBranches && typeArgs.isEmpty && discoveredForTop.nonEmpty
        ) {
          SourceConverter.addError(
            topParams,
            SourceConverter.UnscopedTypeParameters(
              discoveredForTop,
              tds
            )
          )
        } else topParams
      val ownersChecked =
        NonEmptyList.fromList(multipleOwners) match {
          case None       => topParamsChecked
          case Some(dups) =>
            SourceConverter.addError(
              topParamsChecked,
              SourceConverter.DuplicateTypeParamOwnership(dups, tds)
            )
        }
      val ambiguityChecked =
        if (preferAmbiguousTopError) {
          SourceConverter.addError(
            ownersChecked,
            SourceConverter.AmbiguousEnumTypeParameters(
              nm,
              ambiguousTopTypeParams,
              tds.region
            )
          )
        } else ownersChecked
      val branchesChecked =
        if (preferAmbiguousTopError) ambiguityChecked
        else {
          missingBranchTypeParams.foldLeft(ambiguityChecked) {
            case (res, (item, missing)) =>
              SourceConverter.addError(
                res,
                SourceConverter.MissingEnumBranchTypeParameters(
                  nm,
                  typeArgs,
                  item,
                  missing
                )
              )
          }
        }

      // Phase 5: assemble the final constructors (with branch existentials) and result type.
      branchesChecked.map { typeParams =>
        val typeName = TypeName(nm)
        val finalCons = constructors.toList.map { case (item, params) =>
          val exists =
            item.typeArgs.iterator
              .flatMap(_.toList)
              .map { case (tv, k) =>
                (tv.toBoundVar, k)
              }
              .toList
          val kindHints: Map[Type.Var.Bound, Kind] =
            (typeParams.iterator ++ exists.iterator).map { case (tv, optKa) =>
              tv -> optKa.fold[Kind](Kind.Type)(_.kind)
            }.toMap
          val constructorParams = params.zipWithIndex.map {
            case ((name, tpe), idx) =>
              val maybeDefaultType =
                item
                  .args(idx)
                  .default
                  .map(_ => closeDefaultParamType(tpe, kindHints))
              val defaultBinding =
                maybeDefaultType.map { defaultType =>
                  defaultBindingForParam(
                    typeName,
                    item.name,
                    idx,
                    defaultType
                  )
                }
              val defaultType = maybeDefaultType
              rankn.ConstructorParam(name, tpe, defaultBinding, defaultType)
          }
          rankn.ConstructorFn(item.name, constructorParams, exists)
        }
        rankn.DefinedType(pname, TypeName(nm), typeParams, finalCons)
      }
    }
  }

  private def reverseMap[A, B](as: List[A])(fn: A => B): List[B] = {
    @annotation.tailrec
    def loop(as: List[A], acc: List[B]): List[B] =
      as match {
        case Nil       => acc
        case a :: tail =>
          loop(tail, fn(a) :: acc)
      }

    loop(as, Nil)
  }

  private def convertPattern(
      pat: Pattern.Parsed,
      region: Region
  ): Result[Pattern[(PackageName, Constructor), rankn.Type]] = {
    val nonTupled = unTuplePattern(pat, region)
    val collisions = pat.collisionBinds
    NonEmptyList.fromList(collisions) match {
      case None      => nonTupled
      case Some(nel) =>
        SourceConverter.addError(
          nonTupled,
          SourceConverter.PatternShadow(nel, pat, region)
        )
    }
  }

  private val emptyListCons = (PackageName.PredefName, PredefNames.EmptyList)
  private val nonEmptyListCons =
    (PackageName.PredefName, PredefNames.NonEmptyList)

  private def unlistPattern(
      parts: List[
        Pattern.ListPart[Pattern[(PackageName, Constructor), rankn.Type]]
      ]
  ): Pattern[(PackageName, Constructor), rankn.Type] = {
    val lp = Pattern.ListPat(parts)
    parts match {
      // A lone splice still constrains the scrutinee to be a list. Inside
      // a cons the tail already has that constraint.
      case (_: Pattern.ListPart.Glob) :: Nil => lp
      case _                                 =>
        Pattern.ListPat
          .toPositionalStruct(lp, emptyListCons, nonEmptyListCons)
          .getOrElse(lp)
    }
  }

  /** Tuples are converted into standard types using an HList strategy
    */
  private def unTuplePattern(
      pat: Pattern.Parsed,
      region: Region
  ): Result[Pattern[(PackageName, Constructor), rankn.Type]] =
    pat
      .traversePattern[Result, (PackageName, Constructor), rankn.Type](
        {
          case (Pattern.StructKind.Tuple, args) =>
            // this is a tuple pattern
            args.flatMap(makeTuplePattern(_, region))
          case (
                Pattern.StructKind
                  .Named(nm, Pattern.StructKind.Style.TupleLike),
                rargs
              ) =>
            rargs.flatMap { args =>
              val pc @ (p, c) = nameToCons(nm)
              localTypeEnv.flatMap { env =>
                env.getConstructorParams(p, c) match {
                  case Some(params) =>
                    val argLen = args.size
                    val paramLen = params.size
                    if (argLen == paramLen) {
                      SourceConverter.success(
                        Pattern.PositionalStruct(pc, args)
                      )
                    } else {
                      // do the best we can
                      val fixedArgs =
                        (args ::: List.fill(paramLen - argLen)(
                          Pattern.WildCard
                        ))
                          .take(paramLen)
                      SourceConverter.partial(
                        SourceConverter
                          .InvalidArgCount(nm, pat, argLen, paramLen, region),
                        Pattern.PositionalStruct(pc, fixedArgs)
                      )
                    }
                  case None =>
                    SourceConverter.failure(
                      SourceConverter.UnknownConstructor(
                        nm,
                        pat,
                        env.typeConstructors.keysIterator.map(_._2).toList,
                        region
                      )
                    )
                }
              }
            }
          case (
                Pattern.StructKind
                  .NamedPartial(nm, Pattern.StructKind.Style.TupleLike),
                rargs
              ) =>
            rargs.flatMap { args =>
              val pc @ (p, c) = nameToCons(nm)
              localTypeEnv.flatMap { env =>
                env.getConstructorParams(p, c) match {
                  case Some(params) =>
                    val argLen = args.size
                    val paramLen = params.size
                    if (argLen <= paramLen) {
                      val fixedArgs =
                        if (argLen < paramLen)
                          (args ::: List
                            .fill(paramLen - argLen)(Pattern.WildCard))
                        else args
                      SourceConverter.success(
                        Pattern.PositionalStruct(pc, fixedArgs)
                      )
                    } else {
                      // we have too many
                      val fixedArgs = args.take(paramLen)
                      SourceConverter.partial(
                        SourceConverter
                          .InvalidArgCount(nm, pat, argLen, paramLen, region),
                        Pattern.PositionalStruct(pc, fixedArgs)
                      )
                    }
                  case None =>
                    SourceConverter.failure(
                      SourceConverter.UnknownConstructor(
                        nm,
                        pat,
                        env.typeConstructors.keysIterator.map(_._2).toList,
                        region
                      )
                    )
                }
              }
            }
          case (
                Pattern.StructKind
                  .Named(nm, Pattern.StructKind.Style.RecordLike(fs)),
                rargs
              ) =>
            rargs.flatMap { args =>
              val pc @ (p, c) = nameToCons(nm)
              localTypeEnv.flatMap { env =>
                env.getConstructorParams(p, c) match {
                  case Some(params) =>
                    val mapping =
                      fs.toList.iterator.map(_.field).zip(args.iterator).toMap
                    lazy val present =
                      SortedSet(fs.toList.iterator.map(_.field).toList*)
                    def get(
                        b: Bindable
                    ): Result[Pattern[(PackageName, Constructor), rankn.Type]] =
                      mapping.get(b) match {
                        case Some(pat) =>
                          SourceConverter.success(pat)
                        case None =>
                          SourceConverter.partial(
                            SourceConverter
                              .MissingArg(nm, pat, present, b, region),
                            Pattern.WildCard
                          )
                      }
                    val mapped =
                      params
                        .traverse(param => get(param.name))(using
                          SourceConverter.parallelIor
                        )
                        .map(Pattern.PositionalStruct(pc, _))

                    val paramNamesList = params.map(_.name)
                    val paramNames = paramNamesList.toSet
                    // here are all the fields we don't understand
                    val extra =
                      fs.toList.iterator
                        .map(_.field)
                        .filterNot(paramNames)
                        .toList
                    // Check that the mapping is exactly the right size
                    NonEmptyList.fromList(extra) match {
                      case None        => mapped
                      case Some(extra) =>
                        SourceConverter
                          .addError(
                            mapped,
                            SourceConverter.UnexpectedField(
                              nm,
                              pat,
                              extra,
                              paramNamesList,
                              region
                            )
                          )
                    }
                  case None =>
                    SourceConverter.failure(
                      SourceConverter.UnknownConstructor(
                        nm,
                        pat,
                        env.typeConstructors.keysIterator.map(_._2).toList,
                        region
                      )
                    )
                }
              }
            }
          case (
                Pattern.StructKind
                  .NamedPartial(nm, Pattern.StructKind.Style.RecordLike(fs)),
                rargs
              ) =>
            rargs.flatMap { args =>
              val pc @ (p, c) = nameToCons(nm)
              localTypeEnv.flatMap { env =>
                env.getConstructorParams(p, c) match {
                  case Some(params) =>
                    val mapping =
                      fs.toList.iterator.map(_.field).zip(args.iterator).toMap
                    def get(
                        b: Bindable
                    ): Pattern[(PackageName, Constructor), rankn.Type] =
                      mapping.get(b) match {
                        case Some(pat) => pat
                        case None      => Pattern.WildCard
                      }
                    val derefArgs = params.map(param => get(param.name))
                    val res0 = SourceConverter.success(
                      Pattern.PositionalStruct(pc, derefArgs)
                    )

                    val paramNamesList = params.map(_.name)
                    val paramNames = paramNamesList.toSet
                    // here are all the fields we don't understand
                    val extra =
                      fs.toList.iterator
                        .map(_.field)
                        .filterNot(paramNames)
                        .toList
                    // Check that the mapping is exactly the right size
                    NonEmptyList.fromList(extra) match {
                      case None        => res0
                      case Some(extra) =>
                        SourceConverter
                          .addError(
                            res0,
                            SourceConverter.UnexpectedField(
                              nm,
                              pat,
                              extra,
                              paramNamesList,
                              region
                            )
                          )
                    }
                  case None =>
                    SourceConverter.failure(
                      SourceConverter.UnknownConstructor(
                        nm,
                        pat,
                        env.typeConstructors.keysIterator.map(_._2).toList,
                        region
                      )
                    )
                }
              }
            }
        },
        t => toType(t, region),
        items => items.map(unlistPattern)
      )(using
        SourceConverter.parallelIor
      ) // use the parallel, not the default Applicative which is Monadic

  private lazy val toTypeEnv: Result[ParsedTypeEnv[Option[Kind.Arg]]] = {
    val sunit = success(())

    val dupTypes = localDefs
      .groupByNel(_.name)
      .toList
      .traverse { case (n, tes) =>
        if (tes.tail.isEmpty) sunit
        else {
          val dupRegions = tes.map(_.region)
          SourceConverter.partial(
            SourceConverter
              .Duplication(n, SourceConverter.DupKind.TypeName, dupRegions),
            ()
          )
        }
      }

    val dupCons = localDefs
      .collect { case ts: TypeDefinitionStatement => ts }
      .flatMap(ts => ts.constructors.map(c => (c, ts)))
      .groupByNel(_._1)
      .toList
      .traverse { case (n, tes) =>
        if (tes.tail.isEmpty) sunit
        else if (tes.iterator.map(_._2.name).toSet.size == 1) {
          // these are colliding constructors, but if they also collide on type
          // name we have already reported it above
          sunit
        } else {
          val dupRegions = tes.map(_._2.region)
          SourceConverter.partial(
            SourceConverter
              .Duplication(n, SourceConverter.DupKind.Constructor, dupRegions),
            ()
          )
        }
      }

    val pd = localDefs
      .foldM(ParsedTypeEnv.empty[Option[Kind.Arg]]) { (te, d) =>
        d match {
          case td: TypeDefinitionStatement =>
            toDefinition(thisPackage, td).map(te.addDefinedType(_))
          case ta: Statement.TypeAlias =>
            val scopeEnv = importedTypeEnv ++ TypeEnv.fromParsed(te)
            toTypeAlias(thisPackage, scopeEnv, ta).map(te.addTypeAlias(_))
        }
      }

    dupTypes >> dupCons >> pd
  }

  private lazy val localTypeEnv: Result[TypeEnv[Any]] =
    toTypeEnv.map(p => importedTypeEnv ++ TypeEnv.fromParsed(p))

  private def unusedNames(allNames: Bindable => Boolean): Iterator[Bindable] =
    Identifier.Bindable.freshSyntheticIterator(allNames)

  /** Externals are not permitted to be shadowed at the top level
    */
  private def checkExternalDefShadowing(
      values: List[Statement.ValueStatement]
  ): Result[Unit] = {
    val extDefNames =
      values.collect { case ed @ Statement.ExternalDef(name, _, _, _) =>
        (name, ed.region)
      }

    val sunit = success(())

    if (extDefNames.isEmpty) sunit
    else {
      val grouped = extDefNames.groupByNel(_._1)
      val extDefNamesSet = grouped.keySet

      val dupRes = grouped.toList.traverse_ { case (name, dups) =>
        dups match {
          case NonEmptyList(_, Nil)                   => sunit
          case NonEmptyList((_, r1), (_, r2) :: rest) =>
            SourceConverter.partial(
              SourceConverter.Duplication(
                name,
                SourceConverter.DupKind.ExtDef,
                NonEmptyList(r1, r2 :: rest.map(_._2))
              ),
              ()
            )
        }
      }

      def bindOrDef(
          s: Statement.ValueStatement
      ): Option[Either[Statement.Bind, Statement.Def]] =
        s match {
          case b @ Statement.Bind(_)             => Some(Left(b))
          case d @ Statement.Def(_)              => Some(Right(d))
          case Statement.ExternalDef(_, _, _, _) => None
        }

      def checkDefBind(s: Statement.ValueStatement): Result[Unit] =
        bindOrDef(s) match {
          case None         => sunit
          case Some(either) =>
            val names = either.fold(_.names, _.names)

            val shadows = names.filter(extDefNamesSet)
            NonEmptyList.fromList(shadows) match {
              case None      => sunit
              case Some(nel) =>
                // we are shadowing
                SourceConverter.partial(
                  SourceConverter
                    .ExtDefShadow(SourceConverter.BindKind.Bind, nel, s.region),
                  ()
                )
            }
        }

      dupRes *> values.traverse_(checkDefBind)
    }
  }

  // Flatten pattern bindings out
  private def bindingsDecl(b: Pattern.Parsed, decl: Declaration)(
      alloc: () => Bindable
  ): NonEmptyList[(Bindable, Declaration)] =
    b match {
      case Pattern.Var(nm) =>
        NonEmptyList.one((nm, decl))
      case Pattern.Annotation(p, tpe) =>
        // we can just move the annotation to the expr:
        bindingsDecl(p, Annotation(decl.toNonBinding, tpe)(using decl.region))(
          alloc
        )
      case Pattern.WildCard =>
        // this is silly, but maybe some kind of comment, or side-effecting
        // debug, or type checking of the rhs
        // _ = x
        // just rewrite to an anonymous variable
        val ident = alloc()
        NonEmptyList.one((ident, decl))
      case complex =>
        // flattening the pattern (a, b, c, d) = (1, 2, 3, 4) might be nice...
        // that is not done yet, it will allocate the tuple, just to destructure it
        // but that optimization is done later since it is allocation and deallocation
        // of a struct
        val (prefix, rightHandSide) =
          if (decl.isCheap) {
            // no need to make a new var to point to a var
            (Nil, decl)
          } else {
            val ident = alloc()
            val v = Var(ident)(using decl.region)
            ((ident, decl) :: Nil, v)
          }

        val rhsNB: NonBinding = rightHandSide.toNonBinding

        def makeMatch(pat: Pattern.Parsed, res: Declaration): Declaration = {
          val resOI = OptIndent.same(res)
          Match(
            Declaration.MatchKind.Match,
            rhsNB,
            OptIndent.same(
              NonEmptyList.one(MatchBranch(pat, None, resOI)(using res.region))
            )
          )(using decl.region)
        }

        val tail: List[(Bindable, Declaration)] =
          complex.names.map { nm =>
            val pat = complex.filterVars(_ == nm)
            (nm, makeMatch(pat, Var(nm)(using decl.region)))
          }

        NonEmptyList.fromList(tail) match {
          case Some(netail) =>
            SourceConverter.concat(prefix, netail)
          case None =>
            // there are no names to bind here, but we still need to typecheck the match
            val dummy = alloc()
            val pat = complex.unbind
            val unitDecl = TupleCons(Nil)(using decl.region)
            val matchD = makeMatch(pat, unitDecl)
            val shapeMatch = (dummy, matchD)
            SourceConverter.concat(prefix, NonEmptyList.one(shapeMatch))
        }
    }

  private def parFold[F[_], S, A, B](s0: S, as: List[A])(
      fn: (S, A) => (S, F[B])
  )(implicit F: Applicative[F]): F[List[B]] = {
    val avec = as.toVector
    def loop(start: Int, end: Int, s: S): (S, F[Chain[B]]) =
      if (start >= end) (s, F.pure(Chain.empty))
      else if (start == (end - 1)) {
        val (s1, fb) = fn(s, avec(start))
        (s1, fb.map(Chain.one(_)))
      } else {
        val mid = start + (end - start) / 2
        val (s1, f1) = loop(start, mid, s)
        val (s2, f2) = loop(mid, end, s1)
        (s2, F.map2(f1, f2)(_ ++ _))
      }

    loop(0, avec.size, s0)._2.map(_.toList)
  }

  private lazy val importedBindables: Set[Bindable] =
    importedNames.keysIterator.collect { case b: Bindable =>
      b
    }.toSet

  private def toTypeRef(tpe: Type): TypeRef =
    // This is only used to keep source-conversion progressing after reporting
    // invalid default syntax (default without explicit type). Skolems/metas
    // never escape final inferred types, but may exist in intermediate types.
    // We map them to synthetic names so conversion remains deterministic.
    TypeRefConverter.fromTypeA[cats.Id](
      tpe,
      sk => TypeRef.TypeVar(s"${sk.name}_${sk.id}"),
      metaId => TypeRef.TypeVar(s"meta_$metaId"),
      defined => TypeRef.TypeName(defined.name)
    )

  private def defaultScopeCheck(
      constructorName: Constructor,
      fieldName: Bindable,
      defaultExpr: Declaration.NonBinding,
      region: Region,
      inScope: Set[Bindable],
      constructorParams: Set[Bindable]
  ): Result[Unit] =
    defaultExpr.freeVars.foldLeft(SourceConverter.successUnit) { (acc, free) =>
      if (inScope(free)) acc
      else {
        val err =
          if (constructorParams(free))
            SourceConverter.ConstructorDefaultReferencesParam(
              constructorName,
              fieldName,
              free,
              region
            )
          else
            SourceConverter.ConstructorDefaultOutOfScope(
              constructorName,
              fieldName,
              free,
              region
            )
        SourceConverter.addError(acc, err)
      }
    }

  private def defaultHelpersForTypeDefinition(
      tds: TypeDefinitionStatement,
      topBound: Set[Bindable],
      env: TypeEnv[Any]
  ): Result[(List[Statement.ValueStatement], Set[Bindable])] = {
    import Statement._

    final case class ConstructorData(
        constructor: Constructor,
        args: List[Statement.ConstructorArg]
    )

    val constructors: List[ConstructorData] =
      tds match {
        case Struct(name, _, args) =>
          ConstructorData(name, args) :: Nil
        case Enum(_, _, items) =>
          items.get.toList.map(item => ConstructorData(item.name, item.args))
        case ExternalStruct(_, _) =>
          Nil
      }

    type Acc = (Set[Bindable], List[Statement.ValueStatement], Set[Bindable])

    constructors
      .foldLeft(
        success((topBound, Nil, Set.empty[Bindable])): Result[
          Acc
        ]
      ) { (racc, ctor) =>
        racc.flatMap { case (scope, statements, newNames) =>
          env.getConstructorParams(thisPackage, ctor.constructor) match {
            case None =>
              SourceConverter.failure(
                SourceConverter.UnknownConstructor(
                  ctor.constructor,
                  SourceConverter.ConstructorSyntax.Pat(
                    Pattern.PositionalStruct(
                      Pattern.StructKind.Named(
                        ctor.constructor,
                        Pattern.StructKind.Style.TupleLike
                      ),
                      Nil
                    )
                  ),
                  env.typeConstructors.keysIterator.map(_._2).toList,
                  tds.region
                )
              )
            case Some(params) =>
              if (params.lengthCompare(ctor.args.length) != 0) {
                success((scope, statements, newNames))
              } else {
                val constructorParamNames = ctor.args.iterator.map(_.name).toSet
                val typeName = TypeName(tds.name)

                ctor.args
                  .zip(params)
                  .zipWithIndex
                  .foldLeft(
                    success((scope, statements, newNames)): Result[Acc]
                  ) { case (acc0, ((arg, param), idx)) =>
                    acc0.flatMap { case (scope0, statements0, names0) =>
                      arg.default match {
                        case None =>
                          success((scope0, statements0, names0))
                        case Some(defaultExpr) =>
                          val helperName =
                            param.defaultBinding.getOrElse(
                              defaultBindingForParam(
                                typeName,
                                ctor.constructor,
                                idx,
                                param.tpe
                              )
                            )

                          if (scope0(helperName)) {
                            // Helper names are synthetic and generated once per
                            // constructor slot. Hitting this means an internal
                            // compiler invariant bug or hash collision.
                            throw new IllegalStateException(
                              s"invariant violation: duplicate generated default helper: ${helperName.sourceCodeRepr}"
                            )
                          }

                          val region = defaultExpr.region
                          val scopeCheck =
                            defaultScopeCheck(
                              ctor.constructor,
                              arg.name,
                              defaultExpr,
                              region,
                              importedBindables ++ scope0,
                              constructorParamNames
                            )

                          val typeAnnotationCheck: Result[Unit] =
                            arg.tpe match {
                              case Some(_) =>
                                SourceConverter.successUnit
                              case None =>
                                SourceConverter.addError(
                                  SourceConverter.successUnit,
                                  SourceConverter
                                    .ConstructorDefaultRequiresTypeAnnotation(
                                      ctor.constructor,
                                      arg.name,
                                      region
                                    )
                                )
                            }

                          (scopeCheck, typeAnnotationCheck).parMapN { (_, _) =>
                            val annType =
                              toTypeRef(param.defaultType.getOrElse(param.tpe))
                            val rhs =
                              Declaration.Annotation(defaultExpr, annType)(using
                                region
                              )
                            val stmt: Statement.ValueStatement =
                              Statement.Bind(
                                BindingStatement(
                                  Pattern.Var(helperName),
                                  rhs,
                                  ()
                                )
                              )(region)

                            (
                              scope0 + helperName,
                              statements0 :+ stmt,
                              names0 + helperName
                            )
                          }
                      }
                    }
                  }
              }
          }
        }
      }
      .map { case (_, stmts, names) => (stmts, names) }
  }

  private def valueStatementsWithDefaultHelpers(
      ss: List[Statement]
  ): Result[List[Statement.ValueStatement]] =
    localTypeEnv.flatMap { env =>
      type Acc = (Set[Bindable], List[Statement.ValueStatement])
      ss.foldLeft(success((Set.empty[Bindable], Nil)): Result[Acc]) {
        case (racc, stmt) =>
          racc.flatMap { case (scope, values) =>
            stmt match {
              case vs: Statement.ValueStatement =>
                success((scope ++ vs.names, values :+ vs))
              case tds: TypeDefinitionStatement =>
                defaultHelpersForTypeDefinition(tds, scope, env).map {
                  case (helpers, helperNames) =>
                    (scope ++ helperNames, values ::: helpers)
                }
              case _ =>
                success((scope, values))
            }
          }
      }.map(_._2)
    }

  /** Return the lets in order they appear
    */
  private def toLets(
      stmts: Seq[Statement.ValueStatement]
  ): Result[List[(Bindable, RecursionKind, Expr[Declaration])]] = {
    import Statement._

    val newName: () => Bindable = {
      lazy val allNames: Set[Bindable] =
        stmts.flatMap(v => v.names.iterator ++ v.allNames.iterator).toSet

      // Each time we need a name, we can call anonNames.next()
      // it is mutable, but in a limited scope
      // this is lazy, because not all statements need anonymous names
      lazy val anonNames: Iterator[Bindable] = unusedNames(allNames)
      () => anonNames.next()
    }

    case class Scoped(
        value: Either[Def, Declaration],
        renames: Map[Bindable, Bindable]
    )

    val flatList: List[(Bindable, RecursionKind, Scoped)] =
      stmts.toList.flatMap {
        case d @ Def(_) =>
          val scoped = Scoped(Left(d), Map.empty)
          (d.defstatement.name, RecursionKind.Recursive, scoped) :: Nil
        case ExternalDef(_, _, _, _) =>
          Nil
        case Bind(BindingStatement(bound, decl, _)) =>
          bindingsDecl(bound, decl)(newName).toList.map { case (b, rhs) =>
            (b, RecursionKind.NonRecursive, Scoped(Right(rhs), Map.empty))
          }
      }

    // Keep the original syntax for source checks and diagnostics. Substituting
    // a synthetic name here turns an infix operator into an ordinary call
    // before we can check its grouping. makeLetsUnique passes the rename only
    // to the right-hand sides in scope, including a recursive def's own body
    // and the next non-recursive binding's RHS.
    val flatIn =
      SourceConverter.makeLetsUnique(flatList) { (bind, _) =>
        val fresh = newName()
        (fresh, (s: Scoped) => s.copy(renames = s.renames.updated(bind, fresh)))
      }

    val externalNames = stmts.iterator.collect {
      case ExternalDef(name, _, _, _) => name
    }.toSet
    parFold(externalNames, flatIn) { case (topBound, (nm, _, scoped)) =>
      scoped.value match {
        case Right(decl) =>
          val scope = TopScope(topBound, scoped.renames)
          val r = fromDecl(decl, Set.empty, scope, Set.empty).map(
            (nm, RecursionKind.NonRecursive, _) :: Nil
          )
          // make sure all the free types are Generic
          // we have to do this at the top level because in Declaration => Expr
          // we allow closing over type variables defined at a higher level
          val r1 = r.map { exs =>
            exs.map { case (n, r, e) => (n, r, Expr.quantifyFrees(e)) }
          }
          (topBound + nm, r1)

        case Left(d) =>
          val defstmt = d.defstatement.copy(name = nm)
          val topBound1 = topBound + nm
          val topTypeBound = defStatementTypeVars(defstmt)

          val lam: Result[Expr[Declaration]] =
            toLambdaExpr[OptIndent[Declaration]](
              defstmt,
              d.region,
              success(defstmt.result.get)
            )((res: OptIndent[Declaration]) =>
              fromDecl(
                res.get,
                defstmt.args.toList.flatten.iterator
                  .flatMap(_.names)
                  .toSet + nm,
                TopScope(topBound1, scoped.renames),
                topTypeBound
              )
            )

          val r = lam.map { (l: Expr[Declaration]) =>
            // We rely on TypedExprRecursionCheck (post-typechecking) to rule out bad recursions
            val rec =
              if (UnusedLetCheck.freeBound(l).contains(nm))
                RecursionKind.Recursive
              else RecursionKind.NonRecursive
            // make sure all the free types are Generic
            // we have to do this at the top level because in Declaration => Expr
            // we allow closing over type variables defined at a higher level
            val l1 = Expr.quantifyFrees(l)
            (nm, rec, l1) :: Nil
          }
          (topBound1, r)
      }
    }(using SourceConverter.parallelIor).map(_.flatten)
  }

  def toProgram(
      ss: List[Statement]
  ): Result[Program[(TypeEnv[Kind.Arg], ParsedTypeEnv[Option[Kind.Arg]]), Expr[
    Declaration
  ], List[Statement]]] = {
    Statement
      .valuesOf(ss)
      .toList
      .collect { case ed @ Statement.ExternalDef(name, ta, params, result) =>
        (
          checkParameterNames(params.map(_._1), ed.region).flatMap { _ =>
            params.traverse(p => toType(p._2, ed.region))
          },
          toType(result, ed.region)
        )
          .flatMapN { (paramTypes, resType) =>
            NonEmptyList.fromList(paramTypes) match {
              case None      => success(resType)
              case Some(nel) =>
                rankn.Type.Fun.ifValid(nel, resType) match {
                  case Some(t) => success(t)
                  case None    =>
                    val invalid = rankn.Type.Fun(nel, resType)
                    SourceConverter
                      .partial(
                        SourceConverter.InvalidArity(nel.length, ed.region),
                        invalid
                      )
                }
            }
          }
          .flatMap { (tpe: rankn.Type) =>
            val freeVars = rankn.Type.freeTyVars(tpe :: Nil)
            // these vars were parsed so they are never skolem vars
            val freeBound = freeVars.map {
              case b @ rankn.Type.Var.Bound(_)           => b
              case s @ rankn.Type.Var.Skolem(_, _, _, _) =>
                // $COVERAGE-OFF$ this should be unreachable
                sys.error(s"invariant violation: parsed a skolem var: $s")
              // $COVERAGE-ON$
            }
            val finalTpe = ta match {
              case None =>
                success(
                  rankn.Type.forAll(freeBound.map(n => (n, Kind.Type)), tpe)
                )
              case Some(frees0) =>
                val frees = frees0.map { case (ref, optK) =>
                  ref.toBoundVar -> optK
                }
                if (
                  frees.iterator.map(_._1).toSet === freeBound
                    .toSet[rankn.Type.Var.Bound]
                ) {
                  success(
                    rankn.Type.forAll(
                      frees.map {
                        case (v, None)    => (v, Kind.Type)
                        case (v, Some(k)) => (v, k)
                      },
                      tpe
                    )
                  )
                } else {
                  val kindMap = frees.iterator.collect { case (v, Some(k)) =>
                    (v, k)
                  }.toMap
                  val vs = freeBound.map { v =>
                    (v, kindMap.getOrElse(v, Kind.Type))
                  }
                  val t = rankn.Type.forAll(vs, tpe)
                  SourceConverter.partial(
                    SourceConverter.InvalidDefTypeParameters(
                      frees0,
                      freeBound,
                      Left(ed),
                      ed.region
                    ),
                    t
                  )
                }
            }

            finalTpe.map(name -> _)
          }
      }
      // TODO: we could implement Iterable[Ior[A, B]] => Ior[A, Iterble[B]]
      // where we drop all total failures in order to make more progress
      .sequence
      .flatMap { exts =>
        val pte1 = toTypeEnv.map { p =>
          exts.foldLeft(p) { case (pte, (name, tpe)) =>
            pte.addExternalValue(thisPackage, name, tpe)
          }
        }
        for {
          stmts <- valueStatementsWithDefaultHelpers(ss)
          (_, binds, parsedTypeEnv) <- (
            checkExternalDefShadowing(stmts),
            toLets(stmts),
            pte1
          ).parTupled
        } yield Program(
          (importedTypeEnv, parsedTypeEnv),
          binds,
          exts.map(_._1).toList,
          ss
        )
      }
  }
}

object SourceConverter {

  type Result[+A] = Ior[NonEmptyChain[Error], A]

  def success[A](a: A): Result[A] = Ior.Right(a)
  val successUnit: Result[Unit] = success(())
  def partial[A](err: Error, a: A): Result[A] =
    Ior.Both(NonEmptyChain.one(err), a)
  def failure[A](err: Error): Result[A] = Ior.Left(NonEmptyChain.one(err))

  def addError[A](r: Result[A], err: Error): Result[A] =
    parallelIor.<*(r)(failure(err))

  def addErrorKeepGoing[A](r: Result[A], err: Error): Result[A] =
    r match {
      case Ior.Left(errs)    => Ior.Left(errs.append(err))
      case Ior.Right(a)      => Ior.Both(NonEmptyChain.one(err), a)
      case Ior.Both(errs, a) => Ior.Both(errs.append(err), a)
    }

  // use this when we want to accumulate errors in parallel
  private val parallelIor: Applicative[Result] =
    Ior.catsDataParallelForIor[NonEmptyChain[Error]].applicative

  def toProgram(
      thisPackage: PackageName,
      imports: List[Import[PackageName, NonEmptyList[Referant[Kind.Arg]]]],
      stmts: List[Statement]
  ): Result[Program[(TypeEnv[Kind.Arg], ParsedTypeEnv[Option[Kind.Arg]]), Expr[
    Declaration
  ], List[Statement]]] =
    (new SourceConverter(
      thisPackage,
      imports,
      Statement.typeStatementsOf(stmts).toList
    )).toProgram(stmts)

  private def concat[A](ls: List[A], tail: NonEmptyList[A]): NonEmptyList[A] =
    ls match {
      case Nil    => tail
      case h :: t => NonEmptyList(h, t ::: tail.toList)
    }

  /** For all duplicate binds, for all but the final value, rename them
    */
  def makeLetsUnique[D](lets: List[(Bindable, RecursionKind, D)])(
      newName: (Bindable, Int) => (Bindable, D => D)
  ): List[(Bindable, RecursionKind, D)] =
    NonEmptyList.fromList(lets) match {
      case None         => Nil
      case Some(nelets) =>
        // there is at least 1 let, but maybe no duplicates
        val dups: Map[Bindable, Int] =
          nelets
            .foldLeft(Map.empty[Bindable, Int]) { case (bound, (b, _, _)) =>
              bound.get(b) match {
                case Some(c) => bound.updated(b, c + 1)
                case None    => bound.updated(b, 1)
              }
            }
            .filter { case (_, v) => v > 1 }

        if (dups.isEmpty) {
          // no duplicated top level names
          lets
        } else {
          // we rename all but the last name for each duplicate
          type BRD = (Bindable, RecursionKind, D)

          /*
           * Invariant, lets.exists(_._1 == name) == true
           * if this is false, this method will throw
           */
          @annotation.tailrec
          def renameUntilNext(
              name: Bindable,
              lets: NonEmptyList[BRD],
              acc: List[BRD]
          )(fn: D => D): NonEmptyList[BRD] = {
            // note this is a total match:
            val NonEmptyList(head @ (b, r, d), tail) = lets

            if (b == name) {
              val head1 =
                if (r.isRecursive) {
                  // the new b is in scope right away
                  head
                } else {
                  // the old b1 is in scope for this one
                  (b, r, fn(d))
                }
              NonEmptyList(head1, acc).reverse.concat(tail)
            } else {
              // if b != name, then that implies there is
              // at least one item in the tail with b,
              // so tail cannot be empty
              val netail = NonEmptyList.fromListUnsafe(tail)
              renameUntilNext(name, netail, (b, r, fn(d)) :: acc)(fn)
            }
          }

          @annotation.tailrec
          def loop(
              lets: NonEmptyList[BRD],
              state: Map[Bindable, (Int, Int)],
              acc: List[BRD]
          ): NonEmptyList[BRD] = {
            val head = lets.head
            NonEmptyList.fromList(lets.tail) match {
              case Some(netail) =>
                val (b, r, d) = head
                state.get(b) match {
                  case Some((cnt, sz)) if cnt < (sz - 1) =>
                    val newState = state.updated(b, (cnt + 1, sz))
                    // we have to rename until the next bind
                    val (b1, renamer) = newName(b, cnt)
                    val d1 =
                      if (r.isRecursive) renamer(d)
                      else d

                    val head1 = (b1, r, d1)
                    // since cnt < (sz - 1) we know that
                    // b must occur at least once in netail
                    val tail1 = renameUntilNext(b, netail, Nil)(renamer)
                    loop(tail1, newState, head1 :: acc)
                  case _ =>
                    // this is the last one or not a duplicate, we don't change it
                    loop(netail, state, head :: acc)
                }
              case None =>
                // the last one is never renamed
                NonEmptyList(head, acc).reverse
            }
          }

          // there are duplicates
          val dupState: Map[Bindable, (Int, Int)] =
            dups.iterator.map { case (k, sz) => (k, (0, sz)) }.toMap

          loop(nelets, dupState, Nil).toList
        }
    }

  sealed abstract class Error {
    def region: Region
    def message: String
  }

  sealed abstract class ConstructorError extends Error {
    def name: Constructor
    def syntax: ConstructorSyntax
  }

  sealed abstract class BindKind(val asString: String)
  object BindKind {
    case object Def extends BindKind("def")
    case object Bind extends BindKind("bind")
  }

  final case class ExtDefShadow(
      kind: BindKind,
      names: NonEmptyList[Bindable],
      region: Region
  ) extends Error {
    def message = {
      val ns = names.toList.iterator.map(_.sourceCodeRepr).mkString(", ")
      s"${kind.asString} names $ns shadow external def"
    }
  }

  sealed abstract class DupKind(val asString: String)
  object DupKind {
    case object ExtDef extends DupKind("external def")
    case object TypeName extends DupKind("type name")
    case object Constructor extends DupKind("constructor")
  }

  final case class Duplication(
      name: Identifier,
      kind: DupKind,
      duplicates: NonEmptyList[Region]
  ) extends Error {
    def region = duplicates.head
    def message =
      s"${kind.asString}: ${name.sourceCodeRepr} defined multiple times"
  }

  final case class PatternShadow(
      names: NonEmptyList[Bindable],
      pattern: Pattern.Parsed,
      region: Region
  ) extends Error {
    def message = {
      val str = names.toList.map(_.sourceCodeRepr).mkString(", ")
      "repeated bindings in pattern: " + str
    }
  }

  final case class MatchesPatternBinding(
      pattern: Pattern.Parsed,
      region: Region
  ) extends Error {
    def message =
      (Doc.text(
        "`matches` only allows pattern bindings when they are scoped to an `if` guard:"
      ) + Doc.line + Document[Pattern.Parsed].document(pattern) + Doc.line + Doc
        .text(
          "add an `if` guard to use the bindings there, or use explicit equality if comparison was intended."
        ))
        .render(80)
  }

  final case class NestedGuardedMatchesInGuard(
      guard: Declaration.NonBinding,
      region: Region
  ) extends Error {
    def message =
      (Doc.text(
        "`matches` guards cannot be another guarded `matches` without parentheses:"
      ) + Doc.line + guard.toDoc + Doc.line + Doc.text(
        "add parentheses around the inner guarded `matches` to choose the grouping explicitly."
      ))
        .render(80)
  }

  final case class MatchesPatternAlwaysTrue(
      pattern: Pattern.Parsed,
      region: Region
  ) extends Error {
    def message =
      (Doc.text(
        "`matches` pattern is definitely total, so this expression is always `True`:"
      ) + Doc.line + Document[Pattern.Parsed].document(pattern) + Doc.line + Doc
        .text(
          "use explicit equality if comparison was intended, or a more specific pattern."
        ))
        .render(80)
  }

  sealed abstract class ConstructorSyntax {
    def toDoc: Doc
  }
  object ConstructorSyntax {
    final case class Pat(toPattern: Pattern.Parsed) extends ConstructorSyntax {
      def toDoc = Document[Pattern.Parsed].document(toPattern)
    }
    final case class RecCons(toDeclaration: Declaration.RecordConstructor)
        extends ConstructorSyntax {
      def toDoc = toDeclaration.toDoc
    }

    implicit def fromPattern(p: Pattern.Parsed): ConstructorSyntax =
      Pat(p)

    implicit def fromRC(c: Declaration.RecordConstructor): ConstructorSyntax =
      RecCons(c)
  }

  final case class UnknownConstructor(
      name: Constructor,
      syntax: ConstructorSyntax,
      knownConstructors: List[Constructor],
      region: Region
  ) extends ConstructorError {
    def message = {
      val near = NameSuggestion
        .nearest(
          name,
          knownConstructors.iterator
            .map(c => NameSuggestion.Candidate(c, c))
            .toList,
          3
        )
        .map(_.value)

      val nearDoc =
        near match {
          case Nil        => Doc.empty
          case one :: Nil =>
            Doc.hardLine + Doc.text("Did you mean constructor `") + Doc.text(
              one.sourceCodeRepr
            ) + Doc.text("`?")
          case many =>
            Doc.hardLine + Doc.text("Nearest constructors in scope: ") +
              Doc
                .intercalate(
                  Doc.text(",") + Doc.lineOrSpace,
                  many.map(c => Doc.text(s"`${c.sourceCodeRepr}`"))
                )
                .grouped + Doc.char('.')
        }
      val maybeDoc = syntax match {
        case ConstructorSyntax.Pat(
              Pattern.PositionalStruct(
                Pattern.StructKind.Named(n, Pattern.StructKind.Style.TupleLike),
                Nil
              )
            ) if n == name =>
          // the pattern is just name
          Doc.empty
        case _ =>
          Doc.text(" in") + Doc.lineOrSpace + syntax.toDoc
      }
      (Doc.text(
        s"Unknown constructor `${name.sourceCodeRepr}`."
      ) + nearDoc + maybeDoc)
        .render(80)
    }
  }
  final case class InvalidArgCount(
      name: Constructor,
      syntax: ConstructorSyntax,
      argCount: Int,
      expected: Int,
      region: Region
  ) extends ConstructorError {
    def message =
      (Doc.text(
        s"invalid argument count in ${name.sourceCodeRepr}, found $argCount expected $expected"
      ) + Doc.lineOrSpace + syntax.toDoc).render(80)
  }
  final case class MissingArg(
      name: Constructor,
      syntax: ConstructorSyntax,
      present: SortedSet[Bindable],
      missing: Bindable,
      region: Region
  ) extends ConstructorError {
    def message =
      (Doc.text(
        s"missing field ${missing.sourceCodeRepr} in ${name.sourceCodeRepr}"
      ) + Doc.lineOrSpace + syntax.toDoc).render(80)
  }
  final case class UnexpectedField(
      name: Constructor,
      syntax: ConstructorSyntax,
      unexpected: NonEmptyList[Bindable],
      expected: List[Bindable],
      region: Region
  ) extends ConstructorError {
    def message = {
      val plural = if (unexpected.tail.isEmpty) "field" else "fields"
      val unexDoc = Doc.intercalate(
        Doc.comma + Doc.lineOrSpace,
        unexpected.toList.map(b => Doc.text(b.sourceCodeRepr))
      )
      val exDoc = Doc.intercalate(
        Doc.comma + Doc.lineOrSpace,
        expected.map(b => Doc.text(b.sourceCodeRepr))
      )
      (Doc.text(s"unexpected $plural: ") + unexDoc + Doc.lineOrSpace +
        Doc.text(
          s"in ${name.sourceCodeRepr}, expected: "
        ) + exDoc + Doc.lineOrSpace + syntax.toDoc).render(80)
    }
  }

  final case class RecordUpdateRequiresSingleConstructor(
      name: Constructor,
      ownerType: TypeName,
      constructorCount: Int,
      syntax: ConstructorSyntax,
      region: Region
  ) extends ConstructorError {
    def message =
      (Doc.text(
        s"record update syntax for ${name.sourceCodeRepr} is only supported on single-constructor types."
      ) + Doc.lineOrSpace + Doc.text(
        s"${ownerType.ident.sourceCodeRepr} has $constructorCount constructors."
      ) + Doc.lineOrSpace + syntax.toDoc).render(80)
  }

  final case class RecordUpdateNoFieldsFromBase(
      name: Constructor,
      syntax: ConstructorSyntax,
      region: Region
  ) extends ConstructorError {
    def message =
      (Doc.text(
        s"record update syntax for ${name.sourceCodeRepr} uses no fields from the base expression."
      ) + Doc.lineOrSpace + Doc.text(
        "all fields are explicitly set; remove `..base` or omit at least one field."
      ) + Doc.lineOrSpace + syntax.toDoc).render(80)
  }

  final case class RecordUpdateRequiresExplicitField(
      name: Constructor,
      syntax: ConstructorSyntax,
      region: Region
  ) extends ConstructorError {
    def message =
      (Doc.text(
        s"record update syntax for ${name.sourceCodeRepr} requires at least one explicit field override."
      ) + Doc.lineOrSpace + Doc.text(
        "this is an identity update; use the base expression directly."
      ) + Doc.lineOrSpace + syntax.toDoc).render(80)
  }

  final case class RecordUpdateDuplicateField(
      name: Constructor,
      syntax: ConstructorSyntax,
      duplicatedFields: NonEmptyList[Bindable],
      region: Region
  ) extends ConstructorError {
    def message = {
      val plural = if (duplicatedFields.tail.isEmpty) "field" else "fields"
      val dups = duplicatedFields.toList.map(_.sourceCodeRepr).mkString(", ")
      (Doc.text(
        s"duplicate explicit $plural in record update for ${name.sourceCodeRepr}: $dups."
      ) + Doc.lineOrSpace + Doc.text(
        "the last explicit value wins while checking continues."
      ) + Doc.lineOrSpace + syntax.toDoc).render(80)
    }
  }

  final case class ConstructorDefaultReferencesParam(
      constructorName: Constructor,
      fieldName: Bindable,
      parameterName: Bindable,
      region: Region
  ) extends Error {
    def message =
      s"default value for field ${fieldName.sourceCodeRepr} in ${constructorName.sourceCodeRepr} cannot reference constructor parameter ${parameterName.sourceCodeRepr}"
  }

  final case class ConstructorDefaultOutOfScope(
      constructorName: Constructor,
      fieldName: Bindable,
      referencedName: Bindable,
      region: Region
  ) extends Error {
    def message =
      s"default value for field ${fieldName.sourceCodeRepr} in ${constructorName.sourceCodeRepr} cannot reference ${referencedName.sourceCodeRepr}; only imports, earlier top-level values, and earlier defaults are allowed"
  }

  final case class ConstructorDefaultRequiresTypeAnnotation(
      constructorName: Constructor,
      fieldName: Bindable,
      region: Region
  ) extends Error {
    def message =
      s"default value for field ${fieldName.sourceCodeRepr} in ${constructorName.sourceCodeRepr} requires an explicit type annotation"
  }

  final case class InvalidTypeParameters(
      declaredParams: NonEmptyList[(TypeRef.TypeVar, Option[Kind.Arg])],
      discoveredTypes: List[Type.Var.Bound],
      statement: TypeStatement
  ) extends Error {

    def region = statement.region
    def message = {
      def tstr(l: List[Type.Var.Bound]): String =
        l.iterator.map(_.name).mkString("[", ", ", "]")

      val decl =
        TypeRef
          .docTypeArgs(declaredParams.toList) {
            case None     => Doc.empty
            case Some(ka) => Doc.text(": ") + Kind.argDoc(ka)
          }
          .renderTrim(80)
      val disc = tstr(discoveredTypes)
      s"${statement.name.sourceCodeRepr} found declared: $decl, not a superset of $disc"
    }
  }

  final case class UnscopedTypeParameters(
      discoveredTypes: List[Type.Var.Bound],
      statement: TypeDefinitionStatement
  ) extends Error {
    def region = statement.region
    def message = {
      def tstr(l: List[Type.Var.Bound]): String =
        l.iterator.map(_.name).mkString("[", ", ", "]")

      val disc = tstr(discoveredTypes)
      s"${statement.name.sourceCodeRepr} has constructor-local type parameter blocks, but found unscoped type variables: $disc"
    }
  }

  final case class MissingEnumBranchTypeParameters(
      enumName: Constructor,
      enumTypeArgs: Option[NonEmptyList[(TypeRef.TypeVar, Option[Kind.Arg])]],
      branch: Statement.EnumBranch,
      missingTypes: NonEmptyList[Type.Var.Bound]
  ) extends Error {
    def region = branch.region

    def message = {
      val missingNames = missingTypes.toList.map(_.name)
      val missing =
        missingNames.mkString("[", ", ", "]")
      val enumParamNames =
        (enumTypeArgs.iterator
          .flatMap(_.toList)
          .map(_._1.toBoundVar.name) ++ missingNames).toList.distinct
      val enumWithSuggestedParams =
        if (enumParamNames.isEmpty) enumName.sourceCodeRepr
        else
          s"${enumName.sourceCodeRepr}${enumParamNames.mkString("[", ", ", "]")}"
      val branchWithSuggestedParams =
        s"${branch.name.sourceCodeRepr}${missingNames.mkString("[", ", ", "]")}("

      s"${enumName.sourceCodeRepr}.${branch.name.sourceCodeRepr} is missing type parameter declarations for $missing; add them to either enum $enumWithSuggestedParams or $branchWithSuggestedParams"
    }
  }

  final case class AmbiguousEnumTypeParameters(
      enumName: Constructor,
      ambiguousTypes: List[Type.Var.Bound],
      region: Region
  ) extends Error {
    def message = {
      val names = ambiguousTypes.map(_.name)
      val isSingle = names.lengthCompare(1) == 0
      val label =
        if (isSingle) s"type variable `${names.head}`"
        else s"type variables ${names.mkString("[", ", ", "]")}"
      val enumWithParams =
        s"${enumName.sourceCodeRepr}${names.mkString("[", ", ", "]")}"
      val pronoun = if (isSingle) "it" else "they"
      val removePronoun = if (isSingle) "it" else "them"

      s"$label is ambiguous in $enumWithParams: $pronoun ${
          if (isSingle) "is" else "are"
        } never explicitly used. Either remove $removePronoun or use $pronoun in one of the enum variants."
    }
  }

  final case class DuplicateTypeParamOwnership(
      duplicateTypes: NonEmptyList[(Type.Var.Bound, NonEmptyList[String])],
      statement: TypeDefinitionStatement
  ) extends Error {
    def region = statement.region
    def message = {
      val dups = duplicateTypes.toList
        .map { case (tv, owners) =>
          s"${tv.name}: ${owners.toList.mkString(", ")}"
        }
        .mkString("; ")
      s"${statement.name.sourceCodeRepr} has intersecting explicit type parameter declarations. All explicit type-parameter groups must have non-intersecting type variable sets. Collisions: $dups"
    }
  }

  final case class InvalidDefTypeParameters[B](
      declaredParams: NonEmptyList[(TypeRef.TypeVar, Option[Kind])],
      free: List[Type.Var.Bound],
      defstmt: Either[Statement.ExternalDef, DefStatement[Pattern.Parsed, B]],
      region: Region
  ) extends Error {

    def name: Identifier.Bindable = defstmt match {
      case Right(ds) => ds.name
      case Left(ed)  => ed.name
    }

    def expectation: String = defstmt match {
      case Right(_) => "a subset of"
      case Left(_)  => "the same as"
    }

    def message = {
      def tstr(l: List[Type.Var.Bound]): String =
        l.iterator.map(_.name).mkString("[", ", ", "]")

      val decl = TypeRef
        .docTypeArgs(declaredParams.toList) {
          case None    => Doc.empty
          case Some(k) => Doc.text(": ") + Kind.toDoc(k)
        }
        .renderTrim(80)

      val freeStr = tstr(free)
      s"${name.sourceCodeRepr} found declared types: $decl, not $expectation $freeStr"
    }
  }

  final case class UnknownTypeName(tpe: Constructor, region: Region)
      extends Error {
    def message = s"unknown type: ${tpe.sourceCodeRepr}"
  }

  final case class ConstructorEmptyParens(name: Constructor, region: Region)
      extends Error {
    def message =
      s"constructor call syntax does not support empty parentheses; use `${name.sourceCodeRepr}` or `${name.sourceCodeRepr} {}`"
  }

  final case class InvalidParens0Apply(argCount: Int, region: Region)
      extends Error {
    def message =
      s"invariant violation: empty-paren apply should have exactly one synthetic unit argument, found $argCount"
  }

  final case class AmbiguousOperators private (region: Region, message: String)
      extends Error

  object AmbiguousOperators {
    import Operators.{Conflict, Reason}

    private[bosatsu] def apply(
        node: ApplyOp,
        conflict: Conflict
    ): AmbiguousOperators = conflict match {
      case Conflict.Pair(left, reason, right) =>
        pair(node, left, right, reason)
      case Conflict.NegativeBase(base) =>
        val op = node.op.asString
        val (sub, zero, sample) = base.lit match {
          case _: Lit.Int64   => ("sub_Int64", "0i64", "2i64")
          case _: Lit.Float64 => ("subf", "0.0", "2.0")
          case _              => ("sub", "0", "2")
        }
        val (num, exponent, example) =
          // The positive magnitude of Long.MinValue has no signed decimal spelling.
          if (
            node.region.end - node.region.start > 120 || Lit.eqLit.eqv(
              base.lit,
              Lit.Int64(Long.MinValue)
            )
          )
            (sample, "n", s" These examples use -$sample and n as operands.")
          else (base.lit.repr.stripPrefix("-"), operand(node.right), "")
        new AmbiguousOperators(
          node.opRegion,
          s"""A negative literal before `$op` needs parentheses.$example
             |To raise the negative number to a power, write
             |    (-$num) $op $exponent
             |To negate the result of a numeric power, write
             |    $sub($zero, $num $op $exponent)""".stripMargin
        )
    }

    // Both suggestions must also work when a negative base and chained
    // powers occur together, as in -2 ** 3 ** 4.
    private def leafDoc(expr: NonBinding): Doc =
      expr match {
        case l: Literal if l.hasLeadingMinus =>
          Doc.text(s"(-${l.lit.repr.stripPrefix("-")})")
        case _ => expr.toDoc
      }

    // Do not retain trees in the error (diagnostic deduplication hashes
    // them), or reprint a growing prefix for every conflict in a chain.
    private def operand(expr: NonBinding): String =
      expr match {
        case op: ApplyOp =>
          op.foldInfix(leafDoc) { (inner, l, r) =>
            Doc.char('(') + (l space Doc.text(inner.op.asString) space r) +
              Doc.char(')')
          }.render(80)
        case _ => leafDoc(expr).render(80)
      }

    private def pair(
        node: ApplyOp,
        left: ApplyOp,
        right: ApplyOp,
        conflict: Reason
    ): AmbiguousOperators = {
      val first = left.op.asString
      val second = right.op.asString
      def chained(kind: String): String = {
        val names =
          if (first == second) s"`$first`" else s"`$first` and `$second`"
        s"$kind ($names) cannot be chained without parentheses."
      }
      val reason = conflict match {
        case Reason.ChainedComparison => chained("Comparisons")
        case Reason.ChainedPower      => chained("Powers")
        case Reason.ChainedShift      => chained("Shifts")
        case Reason.ShiftArithmetic   =>
          s"Mixing shifts and arithmetic (`$first` and `$second`) requires parentheses."
        case Reason.Unrelated =>
          s"The relative precedence of `$first` and `$second` is undefined."
        case Reason.ReversedAngles =>
          s"`$second` cannot follow `$first` without parentheses. " +
            "At the same precedence, put one-sided `op>` operators before `<op` operators."
      }

      // There can be other operators between the two one-sided angles.
      // Keep that entire span in both suggestions, in source order.
      def middle: String = conflict match {
        case Reason.ReversedAngles =>
          node
            .foldInfix(leafDoc) { (inner, l, r) =>
              if (inner.opRegion.eqv(left.opRegion)) r
              else if (inner.opRegion.eqv(right.opRegion)) l
              else l space Doc.text(inner.op.asString) space r
            }
            .render(80)
        case _ if node.opRegion.eqv(left.opRegion) => operand(right.left)
        case _                                     => operand(left.right)
      }

      val (a, b, c, example) =
        if (node.region.end - node.region.start > 120)
          ("a", "b", "c", " These examples use a, b and c as operands.")
        else
          (operand(left.left), middle, operand(right.right), "")
      new AmbiguousOperators(
        right.opRegion,
        s"""$reason
           |Use parentheses to choose a grouping.$example
           |    ($a $first $b) $second $c
           |    $a $first ($b $second $c)""".stripMargin
      )
    }
  }

  final case class DuplicateParameters(
      names: NonEmptyList[Bindable],
      region: Region
  ) extends Error {
    def message: String = {
      val repeated = names.toList.map(_.sourceCodeRepr).mkString(", ")
      s"duplicate parameter names: $repeated"
    }
  }

  final case class InvalidArity(size: Int, region: Region) extends Error {
    def message =
      s"invalid function arguments = $size, maximum = ${rankn.Type.FnType.MaxSize}"
  }

  final case class TooManyConstructorArgs(
      name: Constructor,
      argCount: Int,
      max: Int,
      region: Region
  ) extends Error {
    def message =
      if (name.asString == s"Tuple${Type.MaxArity}") {
        Doc
          .text(
            s"invalid tuple size. Found $argCount, but maximum allowed ${Type.MaxArity}"
          )
          .render(80)
      } else {
        Doc
          .text(
            s"invalid argument count in constructor for ${name.sourceCodeRepr} found $argCount maximum allowed $max"
          )
          .render(80)
      }
  }

}
