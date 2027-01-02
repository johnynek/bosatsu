package dev.bosatsu

import cats.{Eval, Foldable, Id, Order, StackSafeMonad}
import cats.data.{NonEmptyChain, NonEmptyList, Validated, ValidatedNec}
import cats.implicits._
import dev.bosatsu.Int64Intrinsics.Intrinsic
import dev.bosatsu.Int64Recursion.{Measure, Shift}
import dev.bosatsu.pattern.NameMap
import dev.bosatsu.rankn.{ConstructorFn, DefinedType, Type, TypeEnv}
import dev.bosatsu.smt.{BinaryBoolTable, IntDecide, SExpr, SmtCommand, SmtExpr, SmtLibRender, SmtScriptScope, SmtSort, SmtToSExpr}
import scala.collection.mutable

import Identifier.Bindable

object TypedExprRecursionCheck {

  type Res[+A] = ValidatedNec[RecursionCheck.Issue, A]

  private def normalizedDefArgs(
      groups: NonEmptyList[List[Pattern.Parsed]]
  ): NonEmptyList[NonEmptyList[Pattern.Parsed]] =
    groups.map {
      case h :: tail => NonEmptyList(h, tail)
      case Nil       => NonEmptyList.one(Pattern.tuple(Nil))
    }

  def topLevelDefArgs(
      stmts: List[Statement]
  ): Map[Bindable, NonEmptyList[NonEmptyList[Pattern.Parsed]]] =
    stmts.collect { case Statement.Def(defstmt) =>
      defstmt.name -> normalizedDefArgs(defstmt.args)
    }.toMap

  def checkLets(
      pack: PackageName,
      fullTypeEnv: TypeEnv[Kind.Arg],
      dependencyTypeEnv: TypeEnv[Kind.Arg],
      lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])]
  ): Res[Unit] =
    checkLets(pack, fullTypeEnv, dependencyTypeEnv, lets, Map.empty)

  /** `fullTypeEnv` has every type and alias of `pack` and of its imports, as
    * for the package's totality check. `dependencyTypeEnv` has what the
    * packages `pack` imports from export, as type inference saw them.
    */
  def checkLets(
      pack: PackageName,
      fullTypeEnv: TypeEnv[Kind.Arg],
      dependencyTypeEnv: TypeEnv[Kind.Arg],
      lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])],
      topLevelDefs: Map[Bindable, NonEmptyList[NonEmptyList[Pattern.Parsed]]]
  ): Res[Unit] = {
    // This checker enforces structural recursion plus type-directed Int
    // decrease obligations in typed IR.
    //
    // TargetContainment treats a type missing from its environment as
    // opaque to `pack`, since `pack` could neither expand it nor match on
    // it. That holds only for an environment with everything inference
    // could use: `pack`'s own types and imports, and what its dependencies
    // export, aliases included. `fullTypeEnv` goes on the right so that
    // `pack`'s own view of a type wins: `dependencyTypeEnv` may have an
    // exported type without its constructors. The totality check keeps
    // `fullTypeEnv`, like the package's own.
    val types =
      new Impl.TypeContext(
        pack,
        TotalityCheck(fullTypeEnv),
        dependencyTypeEnv ++ fullTypeEnv
      )
    val top0 =
      Impl.TopLevel(
        types,
        Eval.now(Impl.SmtBranchState.forPackage(types.totalityCheck, pack, lets)),
        Map.empty
      )
    // Every let is checked, and the errors of all of them are reported. A
    // let is checked with what the bodies of the defs before it say of
    // their callbacks (see Impl.FlowSummary).
    lets
      .foldLeft((top0, Impl.unitValid: Res[Unit])) {
        case ((top, acc), (name, rec, expr)) =>
          val (checked, flows) =
            Impl.checkTopLevelLet(
              pack,
              top,
              name,
              rec,
              expr,
              topLevelDefs.get(name)
            )
          (top.withBodyFlows(name, flows), acc *> checked)
      }
      ._2
  }

  def replayLints(
      pack: PackageName,
      lets: List[(Bindable, RecursionKind, TypedExpr[Region])]
  ): List[RecursionCheck.Lint] =
    Impl.replayLints(pack, lets)

  /** The SMT term for an Int, Int64, Bool or Comparison expression. A Comparison is
    * an Int: -1 for LT, 0 for EQ and 1 for GT.
    */
  private[bosatsu] enum LoweredTerm derives CanEqual {
    case IntTerm(expr: SmtExpr.IntExpr)
    case BoolTerm(expr: SmtExpr.BoolExpr)
    case ComparisonTerm(expr: SmtExpr.IntExpr)
  }

  /** A def body lowered to SMT. The arguments are bound to the SMT terms in
    * `intArgs`, `boolArgs` and `comparisonArgs`. `pathFacts` are the facts
    * about the symbols, including the -1, 0, 1 domain of Comparisons
    * and definitions of shared helper results.
    */
  private[bosatsu] final case class LoweredDefBody(
      intArgs: Map[Bindable, SmtExpr.IntExpr],
      boolArgs: Map[Bindable, SmtExpr.BoolExpr],
      comparisonArgs: Map[Bindable, SmtExpr.IntExpr],
      term: Option[LoweredTerm],
      pathFacts: Vector[SmtExpr.BoolExpr]
  )

  /** Test hook: lower the body of the top level def `name` in `lets` the way
    * the recursion check lowers an expression in a recur branch of that def,
    * starting from one SMT symbol per argument. `term` is None when the body
    * is not an Int, Int64, Bool or Comparison.
    */
  private[bosatsu] def lowerDefBodyForTest(
      pack: PackageName,
      fullTypeEnv: TypeEnv[Kind.Arg],
      lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])],
      name: Bindable
  ): Option[LoweredDefBody] =
    Impl.lowerDefBodyForTest(pack, fullTypeEnv, lets, name)

  /** The path facts at each Int literal leaf of a def body, keyed by the
    * literal. The arguments are bound to the SMT terms in `intArgs`,
    * `boolArgs` and `comparisonArgs`.
    */
  private[bosatsu] final case class LeafPathFacts(
      intArgs: Map[Bindable, SmtExpr.IntExpr],
      boolArgs: Map[Bindable, SmtExpr.BoolExpr],
      comparisonArgs: Map[Bindable, SmtExpr.IntExpr],
      leaves: Map[BigInt, Vector[SmtExpr.BoolExpr]]
  )

  /** Test hook: the path facts the recursion check assumes at each Int
    * literal leaf of the body of the top level def `name` in `lets`, as if
    * the body were in a recur branch of that def. The walk goes through lets
    * and match branches, using the check's own functions for a let's binding,
    * a branch's entry state and its guard facts. A leaf's facts must hold
    * whenever Bosatsu's evaluator returns that leaf.
    */
  private[bosatsu] def leafPathFactsForTest(
      pack: PackageName,
      fullTypeEnv: TypeEnv[Kind.Arg],
      lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])],
      name: Bindable
  ): Option[LeafPathFacts] =
    Impl.leafPathFactsForTest(pack, fullTypeEnv, lets, name)

  private object Impl {
    import RecursionCheck.ArgLexOrder
    import RecursionCheck.ArgLexOrder.*
    import TypedExpr._

    // The result of a check: its errors. A lint is never one of them. A
    // check stops at its first error, and a result that is not valid is
    // read as "rejected" (see checkLocalDefWithParamFacts), neither of
    // which is right for a lint. Lints are found by a walk of their own,
    // for a let that passed (see checkTopLevelLet).
    type Checked[+A] = ValidatedNec[RecursionCheck.Error, A]

    val unitValid: Checked[Unit] = Validated.valid(())

    // The parameter at `index` of argument group `group`, its type, and its
    // SMT term at the def's entry (see defEntry), when it is an Int, Int64, Bool or
    // Comparison.
    case class RecurTargetItem(
        group: Int,
        index: Int,
        paramName: Bindable,
        tpe: Type,
        entryTerm: Option[LoweredTerm]
    ) derives CanEqual {
      // Created once per parameter of this recur match. The branches,
      // including calls from local defs, all share this target item.
      val orders: Option[Int64Orders] =
        Option.when(entryTerm.nonEmpty && tpe.sameAs(Type.Int64Type))(new Int64Orders)
    }

    final class Int64Orders {
      private var remaining = NonEmptyList.fromListUnsafe(Measure.values.toList)
      def candidates: NonEmptyList[Measure] = remaining
      def restore(saved: NonEmptyList[Measure]): Unit = remaining = saved

      // Keep every compatible order. Committing to the first one could
      // reject a later call that only works in another order.
      def accept(proved: Measure => Boolean): Boolean = {
        NonEmptyList.fromList(remaining.filter(proved)) match {
          case Some(valid) =>
            remaining = valid
            true
          case None => false
        }
      }
    }

    type RecurTarget = NonEmptyList[RecurTargetItem]
    type TypedPattern = Pattern[(PackageName, Identifier.Constructor), Type]

    case class SingletonCtor(pack: PackageName, cons: Identifier.Constructor)
        derives CanEqual
    case class KnownCtor(pack: PackageName, cons: Identifier.Constructor)
        derives CanEqual
    case class ConstructorApp(
        ctor: KnownCtor,
        args: List[TypedExpr[Declaration]]
    ) derives CanEqual
    enum ProvenRel derives CanEqual {
      case Equal
      case Smaller
    }

    // Direct fields of this target's constructor. The type variable is the
    // one in the declaration, before instantiation (see fieldRoles).
    enum FieldRole derives CanEqual {
      case Fixed
      case Paired(input: Type.Var)
      case Input(tpe: Type.Var)
    }

    // What is known about the names in scope relative to one recur target.
    // The target's own parameter name starts in equalNames, and leaves it
    // like any other name when a let, pattern or lambda rebinds it.
    case class TargetProof(
        smallerNames: Set[Bindable],
        equalNames: Set[Bindable],
        fields: Map[Bindable, FieldRole],
        singletonCtorIfEqual: Option[SingletonCtor],
        currentCtorIfEqual: Option[KnownCtor],
        // The defs written inside the target's def that are being checked
        // with this proof (see InDef.outerFrames). A call to one of them is
        // a recursive call of a def whose own check is not finished, so the
        // parametricity rule does not read through it.
        innerDefs: Set[Bindable]
    ) derives CanEqual {
      def relationOf(name: Bindable): Option[ProvenRel] =
        if (smallerNames(name)) Some(ProvenRel.Smaller)
        else if (equalNames(name)) Some(ProvenRel.Equal)
        else None

      def withFact(name: Bindable, rel: ProvenRel): TargetProof =
        rel match {
          case ProvenRel.Smaller =>
            copy(
              smallerNames = smallerNames + name,
              equalNames = equalNames - name
            )
          case ProvenRel.Equal =>
            if (smallerNames(name)) this
            else copy(equalNames = equalNames + name)
        }

      def withFacts(
          names: Iterable[Bindable],
          rel: ProvenRel
      ): TargetProof =
        names.foldLeft(this)(_.withFact(_, rel))

      def without(names: Iterable[Bindable]): TargetProof =
        copy(
          smallerNames = smallerNames -- names,
          equalNames = equalNames -- names,
          fields = if (fields.isEmpty) fields else fields -- names
        )
    }
    object TargetProof {
      val empty: TargetProof =
        TargetProof(Set.empty, Set.empty, Map.empty, None, None, Set.empty)
    }

    type TopLevelLowerableAliases = Map[(PackageName, Bindable), TopLevelAlias]
    type TopLevelBuiltinAliases = Map[(PackageName, Bindable), BuiltinOp]

    case class TopLevelAlias(
        params: NonEmptyList[Bindable],
        body: TypedExpr[Declaration],
        boolOp: Eval[Option[BoolOp]]
    )

    private val comparisonType: Type =
      Type.TyConst(Type.Const.predef(PredefName.typeName("Comparison")))
    private val emptyListSingletonCtor =
      SingletonCtor(PackageName.PredefName, PredefNames.EmptyList)
    private val emptyListKnownCtor =
      KnownCtor(
        emptyListSingletonCtor.pack,
        emptyListSingletonCtor.cons
      )
    private val nonEmptyListKnownCtor =
      KnownCtor(PackageName.PredefName, PredefNames.NonEmptyList)
    private val unitCtorName = PredefNames.Unit

    // As in TypedExprNormalization, source tags don't distinguish values.
    // The same expression can have different values in two scopes, though.
    // Include the binding of every free name, even for non-SMT types like
    // lists and functions. A pattern key describes only whether it matches,
    // never the values of the names it binds.
    case class OpaqueKey(
        nodes: List[TypedExpr[Unit]],
        pattern: Option[TypedPattern],
        bindings: Map[Bindable, Int],
        sort: SmtSort
    )

    // Local to one expansion. A later branch should see the original
    // conjuncts again, even if the fallthrough check used this helper.
    case class HelperExpansion(
        depth: Int,
        remaining: Int,
        values: Map[OpaqueKey, SmtExpr.BoolExpr]
    )
    private val emptyExpansion = HelperExpansion(0, 4096, Map.empty)

    case class SmtBranchState(
        intBindings: Map[Bindable, SmtExpr.IntExpr],
        boolBindings: Map[Bindable, SmtExpr.BoolExpr],
        comparisonBindings: Map[Bindable, SmtExpr.IntExpr],
        boolFunctions: Map[Bindable, BoolOp],
        bindingIds: Map[Bindable, Int],
        nextBindingId: Int,
        opaqueSymbols: Map[OpaqueKey, String],
        helperRefs: Map[OpaqueKey, SmtExpr.BoolExpr],
        expansion: HelperExpansion,
        declarations: Map[String, SmtSort],
        pathFacts: Vector[SmtExpr.BoolExpr],
        freshId: Int,
        topLevelLowerableAliases: TopLevelLowerableAliases,
        topLevelBuiltinAliases: TopLevelBuiltinAliases,
        totalityCheck: TotalityCheck
    ) {
      def withIntBinding(name: Bindable, expr: SmtExpr.IntExpr): SmtBranchState =
        copy(intBindings = intBindings.updated(name, expr))

      def withBoolBinding(
          name: Bindable,
          expr: SmtExpr.BoolExpr
      ): SmtBranchState =
        copy(boolBindings = boolBindings.updated(name, expr))

      def withComparisonBinding(
          name: Bindable,
          expr: SmtExpr.IntExpr
      ): SmtBranchState =
        copy(comparisonBindings = comparisonBindings.updated(name, expr))

      def withTermBinding(name: Bindable, term: LoweredTerm): SmtBranchState =
        term match {
          case LoweredTerm.IntTerm(e)        => withIntBinding(name, e)
          case LoweredTerm.BoolTerm(e)       => withBoolBinding(name, e)
          case LoweredTerm.ComparisonTerm(e) => withComparisonBinding(name, e)
        }

      def addPathFact(expr: SmtExpr.BoolExpr): SmtBranchState =
        copy(pathFacts = pathFacts :+ expr)

      // Enter a binder. All names bound together can use the same id
      // because their names are also part of the key. Leaving a scope
      // restores the old ids but never rolls back the counter: symbols
      // made inside that scope can still occur in terms and path facts.
      def removeBindings(names: Iterable[Bindable]): SmtBranchState = {
        val removeSet = names.toSet
        if (removeSet.isEmpty) this
        else
          copy(
            intBindings = intBindings -- removeSet,
            boolBindings = boolBindings -- removeSet,
            comparisonBindings = comparisonBindings -- removeSet,
            boolFunctions = boolFunctions -- removeSet,
            bindingIds = bindingIds ++ removeSet.iterator.map(_ -> nextBindingId),
            nextBindingId = nextBindingId + 1
          )
      }

      // `names` go out of scope: they get back the bindings they have in
      // `outer`. Symbols declared and facts added since stay. That is sound
      // because lowering only adds domains for fresh Comparison and Int64 symbols
      // and definitions of fresh symbols, which hold in any scope.
      def restoreBindings(
          names: Iterable[Bindable],
          outer: SmtBranchState
      ): SmtBranchState = {
        def restore[V](
            inner: Map[Bindable, V],
            before: Map[Bindable, V]
        ): Map[Bindable, V] =
          names.foldLeft(inner) { (acc, name) =>
            before.get(name) match {
              case Some(v) => acc.updated(name, v)
              case None    => acc - name
            }
          }
        copy(
          intBindings = restore(intBindings, outer.intBindings),
          boolBindings = restore(boolBindings, outer.boolBindings),
          comparisonBindings = restore(comparisonBindings, outer.comparisonBindings),
          boolFunctions = restore(boolFunctions, outer.boolFunctions),
          bindingIds = restore(bindingIds, outer.bindingIds)
        )
      }
    }
    object SmtBranchState {
      def forPackage(
          totalityCheck: TotalityCheck,
          pack: PackageName,
          lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])]
      ): SmtBranchState = {
        // Nonrecursive helpers can call earlier helpers in the package.
        // Compute each truth table on first use with no caller bindings.
        lazy val initial: SmtBranchState = SmtBranchState(
          Map.empty,
          Map.empty,
          Map.empty,
          Map.empty,
          Map.empty,
          1,
          Map.empty,
          Map.empty,
          emptyExpansion,
          Map.empty,
          Vector.empty,
          0,
          topLevelLowerableAliases(pack, lets, initial),
          topLevelBuiltinAliases(pack, lets),
          totalityCheck
        )
        initial
      }
    }

    // We keep wrapper scope tracking explicit so each recursive call-site is
    // checked with the in-scope Generic/Annotation context.
    case class WrapperScope(
        universal: Set[Type.Var.Bound],
        existential: Set[Type.Var.Bound],
        annotationDepth: Int
    ) {
      def pushQuant(q: Quantification): WrapperScope =
        copy(
          universal = universal ++ q.forallList.iterator.map(_._1),
          existential = existential ++ q.existList.iterator.map(_._1)
        )

      def pushAnnotation: WrapperScope =
        copy(annotationDepth = annotationDepth + 1)
    }
    object WrapperScope {
      val Empty: WrapperScope = WrapperScope(Set.empty, Set.empty, 0)
    }

    // What the check knows about types. `totalityCheck` uses the same
    // environment as the package's own totality check. `typeEnv` also has
    // what the package's dependencies export, for questions about what a
    // type can contain (see `checkLets` and TargetContainment).
    // One per package, `pack`. It holds a cache, so it is compared by
    // reference, including as a field of TopLevel and InDef.
    final class TypeContext(
        val pack: PackageName,
        val totalityCheck: TotalityCheck,
        val typeEnv: TypeEnv[Kind.Arg]
    ) {
      // one per list of target types, so each one's cache serves the
      // whole package
      private val containments =
        mutable.Map.empty[List[Type.Const], TargetContainment]

      def containment(targetConsts: List[Type.Const]): TargetContainment =
        containments.getOrElseUpdate(
          targetConsts,
          new TargetContainment(typeEnv, targetConsts)
        )

      // The flows a function's type gives (see ParamFlow). This is a
      // cache: a type always has the same flows.
      val parametric: ParametricFlow = new ParametricFlow(typeEnv)

      private val roles = mutable.Map.empty[KnownCtor, List[Option[FieldRole]]]

      def bindFields(proof: TargetProof, pattern: TypedPattern): TargetProof =
        unwrapNamedAnnotation(pattern) match {
          case Pattern.PositionalStruct((pack, cons), parts) if parts.nonEmpty =>
            val ctor = KnownCtor(pack, cons)
            val fields = roles.getOrElseUpdate(ctor, fieldRoles(typeEnv, ctor))
            if (fields.isEmpty) proof
            else {
              val bindings = parts.iterator.zip(fields.iterator).flatMap {
                case (part, Some(role)) =>
                  wholeValueAliases(part).iterator.map(_ -> role)
                case _ => Iterator.empty
              }
              proof.copy(fields = proof.fields ++ bindings)
            }
          case _ => proof
        }

      // The calls of local defs seen while the facts of their parameters
      // are found. It is empty except during such a search (see
      // checkLocalDefWithParamFacts, the one place that starts and ends
      // one).
      val trackedCalls: TrackedCalls = new TrackedCalls
    }

    // What the calls of a local def say of its parameters: the facts that
    // held at every call seen so far, or None before the first call.
    type CallFacts = Map[Bindable, Option[Set[ParamFact]]]

    // The local defs whose calls are being recorded, with what was seen.
    //
    // This is mutable because a check does not return what it saw: its
    // state is restored at the end of every scope (see withFrameProofs),
    // and a check that fails returns only its errors. The search that
    // reads it runs the same checks more than once, so it takes a
    // `snapshot` before each attempt and puts it back with `restore` when
    // the attempt's records must not be kept.
    final class TrackedCalls {
      private val seen = mutable.Map.empty[Bindable, Option[Set[ParamFact]]]

      def isEmpty: Boolean = seen.isEmpty
      def isTracked(name: Bindable): Boolean = seen.contains(name)

      // the facts that held at every call of `name`, if there was a call
      def factsOf(name: Bindable): Option[Set[ParamFact]] =
        seen.get(name).flatten

      // `name` is tracked, and `here` holds at a call of it
      def record(name: Bindable, here: Set[ParamFact]): Unit =
        seen.update(name, Some(factsOf(name).fold(here)(_ & here)))

      def snapshot: CallFacts = seen.toMap

      def restore(facts: CallFacts): Unit = {
        seen.clear()
        seen ++= facts
      }
    }

    /*
     * While checking a def we have three states we can be in:
     * 1. we are in a normal def, but have 0 or more outer recursive defs to avoid
     * 2. we are in a recursive def, but have not yet found the recur match.
     * 3. we are checking the branches of the recur match
     *
     * Every state has the SMT state at the current expression: what the
     * lets, patterns and guards on the way to it bind and test. In a recur
     * branch it is computed, since recursive calls are proved from it.
     * Everywhere else it is pending: an Eval nothing forces until a recur
     * match is reached, in this def or in a def written inside it (see
     * defEntry). A recur match forces what is in scope at it, so a let,
     * pattern or guard whose scope has no recur match in it is never
     * lowered. It costs a thunk and the state updates that open and close
     * its scope (see withSmtState).
     */
    sealed abstract class State derives CanEqual {
      final def outerDefNames: Set[Bindable] =
        this match {
          case TopLevel(_, _, _)  => Set.empty
          case ids: InDefState =>
            val InDef(outer, n, _, _, _, _, _, _, _, _) = ids.inDef
            outer.outerDefNames + n
        }

      @annotation.tailrec
      final def defNamesContain(n: Bindable): Boolean =
        this match {
          case TopLevel(_, _, _)  => false
          case ids: InDefState =>
            val InDef(outer, dn, _, _, _, _, _, _, _, _) = ids.inDef
            (dn == n) || outer.defNamesContain(n)
        }

      // the flows read from the bodies of the top-level defs before the
      // let being checked (see TopLevel)
      @annotation.tailrec
      final def packageFlows: Map[(PackageName, Bindable), List[ParamFlow]] =
        this match {
          case TopLevel(_, _, flows) => flows
          case ids: InDefState       => ids.inDef.outer.packageFlows
        }

      final def currentSmt: Eval[SmtBranchState] =
        this match {
          case TopLevel(_, pendingSmt, _)                 => pendingSmt
          case InDef(_, _, _, _, _, _, _, _, pendingSmt, _) => pendingSmt
          case InDefRecurred(inRec, _, _)                 => inRec.pendingSmt
          case InRecurBranch(_, _, _, smtState)           => Eval.now(smtState)
        }

      // A recur branch computes `smt` now. After a recur match the state at
      // the current expression is still the def's pendingSmt: the branches
      // each had a state of their own (see InRecurBranch).
      final def withSmt(smt: Eval[SmtBranchState]): State =
        this match {
          case top: TopLevel            => top.copy(pendingSmt = smt)
          case id: InDef                => id.copy(pendingSmt = smt)
          case idr: InDefRecurred       =>
            idr.copy(inRec = idr.inRec.copy(pendingSmt = smt))
          case irb: InRecurBranch       => irb.copy(smtState = smt.value)
        }

      final def updateSmt(update: SmtBranchState => SmtBranchState): State =
        this match {
          case irb: InRecurBranch => irb.copy(smtState = update(irb.smtState))
          case pending            =>
            pending.withSmt(pending.currentSmt.map(update).memoize)
        }

      // The state a def written here starts its body in.
      //
      // The def's body runs with the values in scope here, which never
      // change. So what the recur branches around it know of the names it
      // captures still holds whenever the body runs: the def is a named
      // lambda. Only the names it rebinds, its own and its parameters',
      // lose their facts.
      //
      // `paramFacts` are what every call of the def passes at parameters
      // of its first group (see checkLocalDefWithParamFacts). They are
      // empty for a def checked as written.
      final def inDef(
          fnname: Bindable,
          typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
          sourceArgs: NonEmptyList[NonEmptyList[Pattern.Parsed]],
          signature: DefSignature,
          types: TypeContext,
          paramFacts: Set[ParamFact]
      ): InDef = {
        val entry = currentSmt.map(defEntry(fnname, typedArgs, _)).memoize
        val rebound =
          fnname :: typedArgs.iterator.flatMap(_.iterator.map(_._1)).toList
        // A fact is about a position, and is given to the name there. A
        // name written twice is the last parameter with it, so it gets no
        // fact. Source conversion rejects a def or lambda that repeats a
        // parameter name (SourceConverter.DuplicateParameters): this is
        // for lets that reach checkLets another way.
        val repeated = rebound.diff(rebound.distinct).toSet
        val firstGroup =
          typedArgs.head.toList.map(_._1).zipWithIndex.filterNot {
            case (name, _) => repeated(name)
          }
        val enclosing =
          this match {
            case ids: InDefState => ids.frames
            case TopLevel(_, _, _)  => Nil
          }
        val outerFrames =
          enclosing.map { frame =>
            val frameKey = frame.key
            frame.withProofs(
              frame.proofs.zipWithIndex.map { case (proof, targetIdx) =>
                def named(strict: Boolean): List[Bindable] =
                  firstGroup.collect {
                    case (name, paramIdx)
                        if paramFacts(
                          ParamFact(frameKey, targetIdx, paramIdx, strict)
                        ) =>
                      name
                  }
                proof
                  .without(rebound)
                  .copy(innerDefs = proof.innerDefs + fnname)
                  // only a flow source's frame has these: see ParamFact
                  .withFacts(named(false), ProvenRel.Equal)
                  .withFacts(named(true), ProvenRel.Smaller)
              }
            )
          }
        InDef(
          this,
          fnname,
          typedArgs,
          sourceArgs,
          signature,
          types,
          Set.empty,
          entry.map(_._2),
          entry.map(_._1),
          outerFrames
        )
      }
    }

    sealed abstract class InDefState extends State {
      final def inDef: InDef =
        this match {
          case id @ InDef(_, _, _, _, _, _, _, _, _, _) => id
          case InDefRecurred(ir, _, _)               => ir.inDef
          case InRecurBranch(InDefRecurred(ir, _, _), _, _, _) =>
            ir.inDef
        }

      final def defname: Bindable = inDef.fnname

      // The recur branches in scope, innermost first: the one being
      // checked, if any, then those of the defs around this one.
      final def frames: List[Frame] =
        this match {
          case InRecurBranch(inrec, _, proofs, _) =>
            Frame(inrec, proofs) :: inDef.outerFrames
          case _ =>
            inDef.outerFrames
        }

      // The summary being recorded for the top-level def this is in, if
      // it has one: its flow sources are frames of every def inside it.
      final def flowSummary: Option[FlowSummary] =
        inDef.outerFrames.collectFirst { case Frame(src: FlowSource, _) =>
          src.summary
        }

      final def withOuterFrames(frames: List[Frame]): InDefState =
        this match {
          case id: InDef          => id.copy(outerFrames = frames)
          case idr: InDefRecurred =>
            idr.copy(inRec = idr.inRec.copy(outerFrames = frames))
          case irb: InRecurBranch =>
            val idr = irb.inRec
            irb.copy(inRec =
              idr.copy(inRec = idr.inRec.copy(outerFrames = frames))
            )
        }
    }

    // The def and the targets a proof is about: what the classifiers read
    // to relate an expression to a target (see classifyExpr).
    sealed trait TargetScope {
      def inRec: InDef
      def target: RecurTarget
    }

    // A parameter of a top-level def as the one target of the frame the
    // def carries for it while `summary` is recorded (see FlowSummary). No
    // recur match made it a target, so it is not a state and a call of the
    // def is never checked against it: it only says which values are the
    // parameter or parts of it.
    case class FlowSource(
        inRec: InDef,
        param: RecurTargetItem,
        summary: FlowSummary
    ) extends TargetScope {
      def target: RecurTarget = NonEmptyList.one(param)
    }

    // What is known of the targets of `inrec` at the current expression: a
    // proof for each target. It is the recur branch being checked, a recur
    // branch of a def around the current one, or a flow source.
    case class Frame(inrec: TargetScope, proofs: NonEmptyList[TargetProof]) {
      def flowSource: Option[FlowSource] =
        inrec match {
          case src: FlowSource  => Some(src)
          case _: InDefRecurred => None
        }

      def key: FrameKey =
        FrameKey(inrec.inRec.fnname, flowSource.map(_.param.index))

      // a recur branch: the frame a call of its def is checked against
      def isRecur: Boolean = flowSource.isEmpty

      // The frame with what a binder's scope knows. A flow source keeps
      // only what was read out of the parameter: it never learns the
      // parameter's constructor, so the constructor-rank rule finds
      // nothing smaller than it. A value that rule builds is smaller in
      // the def's order but is not a part, and a flow summary says "parts"
      // so that its meaning is the one a polymorphic type has (see
      // FlowSummary). This is the conservative choice, not one a known
      // counterexample forces.
      def withProofs(proofs1: NonEmptyList[TargetProof]): Frame =
        if (isRecur) copy(proofs = proofs1)
        else
          copy(proofs =
            proofs1.map(
              _.copy(singletonCtorIfEqual = None, currentCtorIfEqual = None)
            )
          )
    }

    // Names a frame among those in scope: its def, and for a flow source
    // the parameter's index. The defs around an expression have different
    // names (a def can't shadow one it is written in), so no two frames in
    // scope have the same key.
    case class FrameKey(defname: Bindable, flowSource: Option[Int])
        derives CanEqual

    // What every call of a local def says of parameter `paramIdx` of its
    // first group, for target `targetIdx` of the frame `frame` around the
    // def. `strict`: it is a strict part of the target. Not `strict`: it
    // is the target or a part of it.
    //
    // A fact that is not strict is recorded only for a flow source's
    // frame (see recordTrackedCall), where it makes the parameter a name
    // equal to the target. There an equal name means no more than that
    // (see Frame.withProofs): the first call of a local loop passes the
    // parameter itself, and the later ones its parts. In a recur branch a
    // match on an equal name says which constructor the target has, which
    // a parameter that is only sometimes the target does not tell. So for
    // a recur branch a call that passes the target itself records nothing,
    // and the parameter then has no fact for that target.
    case class ParamFact(
        frame: FrameKey,
        targetIdx: Int,
        paramIdx: Int,
        strict: Boolean
    ) derives CanEqual

    // A top-level let starts with a `pendingSmt` that has no bindings and no
    // facts, only the package's aliases, which every def in the package
    // inherits through its entry state.
    //
    // `bodyFlows` are the flows read from the bodies of the package's
    // top-level defs checked before this let (see FlowSummary). They are
    // for the lets after them in this package only: nothing of them is
    // exported, so another package sees the type alone.
    case class TopLevel(
        types: TypeContext,
        pendingSmt: Eval[SmtBranchState],
        bodyFlows: Map[(PackageName, Bindable), List[ParamFlow]]
    ) extends State {
      // The state for the lets after `name`, which bound it to a def with
      // these body flows. Whatever an earlier binding of the name recorded
      // goes: from here on the name is this binding.
      def withBodyFlows(name: Bindable, flows: List[ParamFlow]): TopLevel = {
        val key = (types.pack, name)
        if (flows.isEmpty) {
          if (bodyFlows.contains(key)) copy(bodyFlows = bodyFlows - key)
          else this
        } else copy(bodyFlows = bodyFlows.updated(key, flows))
      }
    }

    // Use the body's result at the same binders as typedArgs. Reading it
    // back from the normalized polymorphic signature can rename them.
    case class DefSignature(fnType: Type, result: Type)

    case class InDef(
        outer: State,
        fnname: Bindable,
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
        sourceArgs: NonEmptyList[NonEmptyList[Pattern.Parsed]],
        signature: DefSignature,
        types: TypeContext,
        // the names bound by the binders around the current expression, so
        // a recur on one of them is not a recur on a parameter (see
        // withLocals)
        localScope: Set[Bindable],
        // each parameter's SMT term at the def's entry, in the shape of
        // typedArgs. A recur target's value is its term here, whatever a let
        // or pattern later rebinds its name to.
        entryTerms: Eval[NonEmptyList[NonEmptyList[Option[LoweredTerm]]]],
        // the SMT state at the current expression (see State and
        // withSmtState), starting from the def's entry state
        pendingSmt: Eval[SmtBranchState],
        // The recur branches of the defs around this one that this def was
        // written in, with what they know at the current expression (see
        // State.inDef and withFrameProofs). A call from here to one of
        // those defs is checked against its frame.
        outerFrames: List[Frame]
    ) extends InDefState {
      // The free type variables of the parameters and result of this def
      // and of the defs around it.
      lazy val signatureVars: Set[Type.Var] = {
        val own = Type.freeTyVars(
          signature.result :: typedArgs.toList.flatMap(_.toList.map(_._2))
        )
        outer match {
          case around: InDefState => around.inDef.signatureVars ++ own
          case _: TopLevel        => own.toSet
        }
      }

      def withLocalScope(scope: Set[Bindable]): InDef =
        copy(localScope = scope)

      def setRecur(target: RecurTarget, m: Declaration.Match): InDefRecurred =
        InDefRecurred(this, target, m)

      // This is eta-expansion of the function name as a lambda so we can check
      // using the lambda rule.
      def asLambda(region: Region): TypedExpr.AnnotatedLambda[Declaration] = {
        val allNames = Iterator
          .iterate(0)(_ + 1)
          .map(idx => Identifier.Name(s"a$idx"))
          .filterNot(n => (n: Bindable) == fnname)

        val syntheticTag = Declaration.Var(fnname)(using region)
        val freshGroups: NonEmptyList[NonEmptyList[(Bindable, Type)]] =
          typedArgs.map(_.map { case (_, tpe) => (allNames.next(), tpe) })

        def appResultType(curr: Type): Type =
          curr match {
            case Type.Fun(_, res) => res
            case _                => curr
          }

        val body = freshGroups.toList.foldLeft(
          TypedExpr.Local(fnname, signature.fnType, syntheticTag): TypedExpr[Declaration]
        ) { (called, group) =>
          val argExprs = group.map { case (nm, tpe) =>
            TypedExpr.Local(nm, tpe, Declaration.Var(nm)(using region))
          }
          TypedExpr.App(called, argExprs, appResultType(called.getType), syntheticTag)
        }

        def lambdify(
            args: NonEmptyList[NonEmptyList[(Bindable, Type)]],
            body0: TypedExpr[Declaration]
        ): TypedExpr.AnnotatedLambda[Declaration] = {
          val body1 = args.tail match {
            case Nil       => body0
            case h :: tail => lambdify(NonEmptyList(h, tail), body0)
          }
          TypedExpr.AnnotatedLambda(args.head, body1, syntheticTag)
        }

        lambdify(freshGroups, body)
      }
    }

    case class InDefRecurred(
        inRec: InDef,
        target: RecurTarget,
        recur: Declaration.Match
    ) extends InDefState
        with TargetScope {
      private lazy val targetVars: Set[Type.Var] =
        Type.freeTyVars(target.toList.map(_.tpe)).toSet

      // Whether the caller can supply a value of a type variable of the
      // target apart from the target: through a different parameter group,
      // another parameter of the same group or an input in the result.
      private lazy val callerSuppliesTargetVar: Boolean =
        targetVars.nonEmpty && {
          val containment = inRec.types.containment(Nil)
          // a type we cannot read may take anything
          def supplies(t: Type, v: Variance): Boolean = {
            val occs =
              containment.occurrences(t, v, TargetContainment.isInput)
            occs.unknown || occs.vars.exists(targetVars)
          }

          val otherParams = for {
            (group, g) <- inRec.typedArgs.iterator.zipWithIndex
            ((_, tpe), i) <- group.iterator.zipWithIndex
            if !target.exists(t => t.group == g && t.index == i)
          } yield tpe

          otherParams.exists(supplies(_, Variance.contra)) ||
          supplies(inRec.signature.result, Variance.co)
        }

      // Whether a value of type variable `v`, passed to a function reachable
      // from the target, may be one the caller supplied apart from the
      // target. See reachableCallbackRuleApplies.
      def mayHoldCallerInput(v: Type.Var): Boolean =
        callerSuppliesTargetVar &&
          (targetVars(v) || !inRec.signatureVars(v))

      // `recur (a,)` matches a 1-tuple holding a, and `recur a` matches a
      // itself, so the branch patterns of a one-name target are read by how
      // the target was written
      def targetIsTuple: Boolean =
        recur.arg match {
          case Declaration.TupleCons(_) => true
          case _                        => false
        }
    }

    // A branch starts from the InDefRecurred of its recur match and ends
    // back in it. Nothing in a branch changes that InDefRecurred, and
    // `smtState` is the branch's own: it starts from the state at the recur
    // match and is dropped when the branch ends.
    case class InRecurBranch(
        inRec: InDefRecurred,
        branch: Pattern[(PackageName, Identifier.Constructor), Type],
        proofsPerTarget: NonEmptyList[TargetProof],
        smtState: SmtBranchState
    ) extends InDefState

    private def likelyRenameCall(
        fnname: Bindable,
        calledNames: Map[Bindable, Int]
    ): Option[(Bindable, Int)] =
      NameSuggestion
        .best(
          fnname,
          calledNames.iterator.map { case (name, count) =>
            NameSuggestion.Candidate(
              name,
              (name, count),
              NameSuggestion.ScopePriority.Local
            )
          }.toList
        )
        .map(_.value)

    private def defaultSourceArgs(
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]]
    ): NonEmptyList[NonEmptyList[Pattern.Parsed]] =
      typedArgs.map(_.map { case (n, _) =>
        Pattern.Var(n): Pattern.Parsed
      })

    private def shapeMatches[A, B](
        left: NonEmptyList[NonEmptyList[A]],
        right: NonEmptyList[NonEmptyList[B]]
    ): Boolean =
      (left.length == right.length) && left.iterator
        .zip(right.iterator)
        .forall { case (l, r) => l.length == r.length }

    private def sourceArgsForDef(
        fromSource: Option[NonEmptyList[NonEmptyList[Pattern.Parsed]]],
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]]
    ): NonEmptyList[NonEmptyList[Pattern.Parsed]] =
      fromSource.filter(shapeMatches(_, typedArgs)).getOrElse(defaultSourceArgs(typedArgs))

    private def argsRepr(
        args: NonEmptyList[NonEmptyList[Pattern.Parsed]]
    ): String =
      RecursionCheck.renderArgs(args)(Pattern.document[TypeRef].document)

    // sourceArgsForDef gives `args` the shape of `typedArgs`, and defEntry
    // gives `entryTerms` that shape, so the zips drop nothing.
    private def getRecurTargetItemsByName(
        args: NonEmptyList[NonEmptyList[Pattern.Parsed]],
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
        entryTerms: NonEmptyList[NonEmptyList[Option[LoweredTerm]]]
    ): Map[Bindable, RecurTargetItem] =
      args.iterator
        .zip(typedArgs.iterator.zip(entryTerms.iterator))
        .zipWithIndex
        .flatMap { case ((group, (typedGroup, termGroup)), gidx) =>
          group.iterator
            .zip(typedGroup.iterator.zip(termGroup.iterator))
            .zipWithIndex
            .flatMap { case ((item, ((bindName, tpe), entryTerm)), idx) =>
              val targetItem =
                RecurTargetItem(gidx, idx, bindName, tpe, entryTerm)
              item.topNames.iterator.map(_ -> targetItem)
            }
        }
        .toMap

    private def resolveRecurTargetItem(
        fnname: Bindable,
        recur: Declaration.Match,
        locals: Set[Bindable],
        targetItemsByName: Map[Bindable, RecurTargetItem],
        d: Declaration,
        argsMessage: String
    ): Checked[RecurTargetItem] =
      d match {
        case Declaration.Var(b: Bindable) if locals(b) =>
          Validated.invalidNec(
            RecursionCheck.RecurNotOnArg(recur.region, fnname, argsMessage)
          )
        case Declaration.Var(b: Bindable) =>
          targetItemsByName
            .get(b)
            .toValidNec(
              RecursionCheck.RecurNotOnArg(recur.region, fnname, argsMessage)
            )
        case Declaration.Var(_) =>
          Validated.invalidNec(
            RecursionCheck.RecurNotOnArg(recur.region, fnname, argsMessage)
          )
        case _ =>
          Validated.invalidNec(
            RecursionCheck.RecurTargetInvalid(fnname, d.region)
          )
      }

    /*
     * What are the indices into the list of def arguments where we are doing recursion.
     */
    private def getRecurTarget(
        fnname: Bindable,
        args: NonEmptyList[NonEmptyList[Pattern.Parsed]],
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
        entryTerms: NonEmptyList[NonEmptyList[Option[LoweredTerm]]],
        m: Declaration.Match,
        locals: Set[Bindable]
    ): Checked[RecurTarget] = {
      import Declaration._
      val targetItemsByName =
        getRecurTargetItemsByName(args, typedArgs, entryTerms)
      val argsMessage = argsRepr(args)

      def checkDuplicates(
          target: RecurTarget,
          sourceItems: NonEmptyList[Declaration]
      ): Checked[RecurTarget] = {
        val (_, errorsRev) =
          target.iterator
            .zip(sourceItems.iterator)
            .foldLeft((Set.empty[Bindable], List.empty[RecursionCheck.Error])) {
              case ((seen, errs), (item, sourceDecl)) =>
                if (seen(item.paramName))
                  (
                    seen,
                    RecursionCheck.RecurTargetDuplicate(
                      fnname,
                      item.paramName,
                      sourceDecl.region
                    ) :: errs
                  )
                else (seen + item.paramName, errs)
            }

        NonEmptyList.fromList(errorsRev.reverse) match {
          case Some(errs) =>
            Validated.invalid(NonEmptyChain.fromNonEmptyList(errs))
          case None       => Validated.valid(target)
        }
      }

      m.arg match {
        case v @ Var(_) =>
          resolveRecurTargetItem(
            fnname,
            m,
            locals,
            targetItemsByName,
            v,
            argsMessage
          ).map(NonEmptyList.one)
        case TupleCons(Nil) =>
          Validated.invalidNec(
            RecursionCheck.RecurTargetInvalid(fnname, m.arg.region)
          )
        case TupleCons(h :: tail) =>
          val sourceItems = NonEmptyList(h, tail)
          sourceItems
            .traverse(
              resolveRecurTargetItem(
                fnname,
                m,
                locals,
                targetItemsByName,
                _,
                argsMessage
              )
            )
            .andThen(checkDuplicates(_, sourceItems))
        case _ =>
          Validated.invalidNec(
            RecursionCheck.RecurTargetInvalid(fnname, m.arg.region)
          )
      }
    }

    @annotation.tailrec
    private def unwrapNamedAnnotation[N, T](
        pat: Pattern[N, T]
    ): Pattern[N, T] =
      pat match {
        case Pattern.Annotation(inner, _) => unwrapNamedAnnotation(inner)
        case Pattern.Named(_, inner)      => unwrapNamedAnnotation(inner)
        case p                            => p
      }

    // The pattern each target item is matched against: the whole pattern for
    // `recur a`, and the tuple pattern's parts for `recur (a, ...)`,
    // including the 1-tuple `recur (a,)`.
    private def targetPatternPartsFromParsed(
        targetLength: Int,
        targetIsTuple: Boolean,
        branchPat: Pattern.Parsed
    ): Option[List[Pattern.Parsed]] =
      if (!targetIsTuple) Some(branchPat :: Nil)
      else
        unwrapNamedAnnotation(branchPat) match {
          case Pattern.PositionalStruct(kind, parts)
              if (parts.length == targetLength) &&
                ((kind == Pattern.StructKind.Tuple) ||
                  kind.namedStyle.contains(Pattern.StructKind.Style.TupleLike)) =>
            Some(parts)
          case _ =>
            None
        }

    @annotation.tailrec
    private def wholeValueAliases[N, T](
        pat: Pattern[N, T],
        seen: Set[Bindable] = Set.empty,
        accRev: List[Bindable] = Nil
    ): List[Bindable] =
      pat match {
        case Pattern.Annotation(inner, _) =>
          wholeValueAliases(inner, seen, accRev)
        case Pattern.Named(name, inner)  =>
          if (seen(name))
            wholeValueAliases(inner, seen, accRev)
          else
            wholeValueAliases(inner, seen + name, name :: accRev)
        case Pattern.Var(name)           =>
          if (seen(name)) accRev.reverse else (name :: accRev).reverse
        case _                           =>
          accRev.reverse
      }

    private def isTupleConstructor(
        pack: PackageName,
        cons: Identifier.Constructor,
        arity: Int
    ): Boolean =
      (pack == PackageName.PredefName) &&
        (cons.asString == s"Tuple$arity")

    // see targetPatternPartsFromParsed
    private def targetPatternPartsFromTyped(
        targetLength: Int,
        targetIsTuple: Boolean,
        branchPat: TypedPattern
    ): Option[List[TypedPattern]] =
      if (!targetIsTuple) Some(branchPat :: Nil)
      else
        unwrapNamedAnnotation(branchPat) match {
          case Pattern.PositionalStruct((pack, cons), parts)
              if (parts.length == targetLength) &&
                isTupleConstructor(pack, cons, targetLength) =>
            Some(parts)
          case _ =>
            None
        }

    private def singletonCtorFromTypedPart(
        part: TypedPattern
    ): Option[SingletonCtor] =
      unwrapNamedAnnotation(part) match {
        case Pattern.ListPat(Nil) =>
          Some(emptyListSingletonCtor)
        case Pattern.PositionalStruct((pack, cons), Nil) =>
          Some(SingletonCtor(pack, cons))
        case _ =>
          None
      }

    private def knownCtorFromTypedPart(
        part: TypedPattern
    ): Option[KnownCtor] =
      unwrapNamedAnnotation(part) match {
        case lp @ Pattern.ListPat(_) =>
          // Normalize list syntax so constructor evidence works uniformly.
          Pattern.ListPat
            .toPositionalStruct(
              lp,
              (emptyListKnownCtor.pack, emptyListKnownCtor.cons),
              (nonEmptyListKnownCtor.pack, nonEmptyListKnownCtor.cons)
            )
            .toOption
            .flatMap {
              case Pattern.PositionalStruct((pack, cons), _) =>
                Some(KnownCtor(pack, cons))
              case _ =>
                None
            }
        case Pattern.PositionalStruct((pack, cons), _) =>
          Some(KnownCtor(pack, cons))
        case _ =>
          None
      }

    private def proofsByTargetFromTyped(
        types: TypeContext,
        target: RecurTarget,
        targetIsTuple: Boolean,
        branchPat: TypedPattern
    ): NonEmptyList[TargetProof] = {
      // the parameter name is the target, unless the branch pattern rebinds it
      val atEntry = target.map { item =>
        TargetProof.empty
          .withFact(item.paramName, ProvenRel.Equal)
          .without(branchPat.names)
      }
      targetPatternPartsFromTyped(
        target.length,
        targetIsTuple,
        branchPat
      ) match {
        case Some(parts) =>
          atEntry.zipWith(NonEmptyList.fromListUnsafe(parts)) { (proof, part) =>
            types.bindFields(proof, part)
              .withFacts(wholeValueAliases(part), ProvenRel.Equal)
              .withFacts(part.substructures, ProvenRel.Smaller)
              .copy(
                singletonCtorIfEqual = singletonCtorFromTypedPart(part),
                currentCtorIfEqual = knownCtorFromTypedPart(part)
              )
          }
        case None        =>
          atEntry
      }
    }

    private def smallerNamesFromProofs(
        proofs: NonEmptyList[TargetProof]
    ): Set[Bindable] =
      proofs.iterator.flatMap(_.smallerNames.iterator).toSet

    // Bind `alias` to the target's value at the def's entry. Reading the
    // target by name would see an earlier alias that rebinds the name, as in
    // `recur (i, j): case (j, i):`.
    private def bindAliasToTarget(
        alias: Bindable,
        targetItem: RecurTargetItem,
        state: SmtBranchState
    ): SmtBranchState =
      targetItem.entryTerm.fold(state)(state.withTermBinding(alias, _))

    private def bindSourcePatternAliases(
        inrec: InDefRecurred,
        sourcePat: Pattern.Parsed,
        state: SmtBranchState
    ): SmtBranchState =
      // Source patterns let us recover whole-value aliases per recur-target
      // component (for example `(Succ(prev), i1)` binds `i1` to the same value
      // as the second recur target).
      targetPatternPartsFromParsed(
        inrec.target.length,
        inrec.targetIsTuple,
        sourcePat
      ) match {
        case Some(parts) =>
          inrec.target.toList
            .zip(parts)
            .foldLeft(state) { case (st, (targetItem, part)) =>
              wholeValueAliases(part).foldLeft(st) { (st1, alias) =>
                bindAliasToTarget(alias, targetItem, st1)
              }
            }
        case None        =>
          state
      }

    // The declaration `tag` was written as, without the comments above it
    // and the parentheses around it.
    //
    // SourceConverter converts the declaration under a comment or inside
    // parentheses, then gives that expression the comment or the
    // parentheses as its tag (see ReplaceTagFrame there). So the tag of a
    // local def's let, or of a recur match, can be the def or the match
    // under any number of them. Neither changes what the declaration
    // means, so the check reads the tag the same with and without them.
    @annotation.tailrec
    private def withoutCommentsAndParens(tag: Declaration): Declaration =
      tag match {
        case Declaration.Comment(comment)   =>
          withoutCommentsAndParens(comment.on.padded)
        case Declaration.CommentNB(comment) =>
          withoutCommentsAndParens(comment.on.padded)
        case Declaration.Parens(inner)      =>
          withoutCommentsAndParens(inner)
        case other                          =>
          other
      }

    private def localDefArgs(
        tag: Declaration
    ): Option[NonEmptyList[NonEmptyList[Pattern.Parsed]]] =
      withoutCommentsAndParens(tag) match {
        case Declaration.DefFn(defstmt) => Some(normalizedDefArgs(defstmt.args))
        case _ => None
      }

    private def isDefLike(rec: RecursionKind, tag: Declaration): Boolean =
      rec.isRecursive || localDefArgs(tag).nonEmpty

    private def recurTargetNames(
        target: Declaration
    ): Option[NonEmptyList[Bindable]] =
      target match {
        case Declaration.Var(b: Bindable) =>
          Some(NonEmptyList.one(b))
        case Declaration.TupleCons(Nil) =>
          None
        case Declaration.TupleCons(h :: tail) =>
          NonEmptyList(h, tail).traverse {
            case Declaration.Var(b: Bindable) => Some(b)
            case _                            => None
          }
        case _ =>
          None
      }

    @annotation.tailrec
    private def simpleMatchArgNames(
        currentPackage: PackageName,
        arg: TypedExpr[Declaration]
    ): Option[NonEmptyList[Bindable]] =
      arg match {
        case TypedExpr.Local(nm, _, _) => Some(NonEmptyList.one(nm))
        case TypedExpr.Global(pack, nm: Bindable, _, _)
            if pack == currentPackage =>
          Some(NonEmptyList.one(nm))
        case TypedExpr.Generic(_, in)  => simpleMatchArgNames(currentPackage, in)
        case TypedExpr.Annotation(in, _, _) =>
          simpleMatchArgNames(currentPackage, in)
        case _                         => None
      }

    // the recur or loop match, with its kind
    private def recurTag(
        currentPackage: PackageName,
        matchArg: TypedExpr[Declaration],
        tag: Declaration
    ): Option[(Declaration.Match, Declaration.MatchKind.Recursive)] =
      withoutCommentsAndParens(tag) match {
        case m @ Declaration.Match(kind: Declaration.MatchKind.Recursive, target, _) =>
          (recurTargetNames(target), simpleMatchArgNames(currentPackage, matchArg)) match {
            case (Some(expected), Some(actual)) =>
              val sameNames =
                (expected.length == actual.length) && expected.iterator
                  .zip(actual.iterator)
                  .forall { case (l, r) => l == r }
              if (sameNames) Some((m, kind)) else None
            case _ =>
              Some((m, kind))
          }
        case _ =>
          None
      }

    private type FinalDefState = InDef | InDefRecurred

    private def finalDefState(state: State): FinalDefState =
      state match {
        case in: InDef          => in
        case in: InDefRecurred  => in
        case unreachable        =>
          // $COVERAGE-OFF$ this should be unreachable
          sys.error(
            s"we would like to prove in the types we can't get here: $unreachable"
          )
        // $COVERAGE-ON$
      }

    // In f(x)(y), the inner application is in function position. Only a
    // binding with matching parameter groups can turn the whole call into
    // one loop step. Cached trees may already use Recur with no free f.
    //
    // The grouped case lowers expr to decide. The two callers never both
    // ask it of one def: successfulDefResult asks only of a `loop`, and
    // bindingOwnLints only of a `recur`.
    private def tailRecursive[A](
        fnname: Bindable,
        expr: TypedExpr[A],
        calls: SelfCallKind
    ): Boolean =
      if (
        asAnnotatedLambda(expr).flatMap(lam => asAnnotatedLambda(lam.expr)).nonEmpty &&
        !expr.notFree(fnname)
      ) TypedExprLoopRecurLowering.canLowerGroupedLoop(fnname, expr)
      else calls == SelfCallKind.TailCall

    // Check tail position only after the termination check has passed.
    private def successfulDefResult(
        fnname: Bindable,
        expr: TypedExpr[Declaration],
        finalState: FinalDefState
    ): Checked[Unit] =
      finalState match {
        case InDefRecurred(_, _, recur) if recur.kind == Declaration.MatchKind.Loop =>
          val calls = SelfCallKind(fnname, expr)
          if (calls == SelfCallKind.NoCall || tailRecursive(fnname, expr, calls))
            unitValid
          else
            Validated.invalidNec(
              RecursionCheck.LoopRequiresTailRecursion(fnname, recur.region)
            )
        case _ =>
          // A tail-recursive recur or a missing call is a lint (see bindingOwnLints).
          unitValid
      }

    private case class LintHeader[A](
        kind: Declaration.MatchKind.Recursive,
        region: Region,
        branches: NonEmptyList[TypedExpr.Branch[A]]
    )

    private trait LintSyntax[A] {
      def isDefLike(rec: RecursionKind, expr: TypedExpr[A]): Boolean
      def selfCallKind(fnname: Bindable, expr: TypedExpr[A]): SelfCallKind
      def recursiveHeader(
          currentPackage: PackageName,
          arg: TypedExpr[A],
          m: TypedExpr.MatchExpr[A]
      ): Option[LintHeader[A]]
    }

    private object SourceLintSyntax extends LintSyntax[Declaration] {
      def isDefLike(
          rec: RecursionKind,
          expr: TypedExpr[Declaration]
      ): Boolean =
        Impl.isDefLike(rec, expr.tag)

      def selfCallKind(
          fnname: Bindable,
          expr: TypedExpr[Declaration]
      ): SelfCallKind =
        SelfCallKind(fnname, expr)

      def recursiveHeader(
          currentPackage: PackageName,
          arg: TypedExpr[Declaration],
          m: TypedExpr.MatchExpr[Declaration]
      ): Option[LintHeader[Declaration]] =
        recurTag(currentPackage, arg, m.tag).map { case (recur, kind) =>
          LintHeader(kind, recur.region, m.branches)
        }
    }

    private object ReplayLintSyntax extends LintSyntax[Region] {
      def isDefLike(
          rec: RecursionKind,
          expr: TypedExpr[Region]
      ): Boolean =
        rec.isRecursive || asAnnotatedLambda(expr).nonEmpty

      def selfCallKind(
          fnname: Bindable,
          expr: TypedExpr[Region]
      ): SelfCallKind =
        SelfCallKind.afterLoopRecurLowering(fnname, expr)

      def recursiveHeader(
          currentPackage: PackageName,
          arg: TypedExpr[Region],
          m: TypedExpr.MatchExpr[Region]
      ): Option[LintHeader[Region]] =
        m.matchKind match {
          case kind: Declaration.MatchKind.Recursive =>
            Some(LintHeader(kind, m.tag, m.branches))
          case Declaration.MatchKind.Match =>
            None
        }
    }

    def replayLints(
        currentPackage: PackageName,
        lets: List[(Bindable, RecursionKind, TypedExpr[Region])]
    ): List[RecursionCheck.Lint] =
      lets.flatMap { case (name, rec, expr) =>
        if (ReplayLintSyntax.isDefLike(rec, expr))
          bindingAndNestedLints(ReplayLintSyntax, currentPackage, name, expr)
        else nestedBindingLints(ReplayLintSyntax, currentPackage, expr)
      }

    private def bindingOwnLints[A](
        syntax: LintSyntax[A],
        currentPackage: PackageName,
        fnname: Bindable,
        expr: TypedExpr[A]
    ): List[RecursionCheck.Lint] =
      findRecursiveHeader(syntax, currentPackage, expr).toList.flatMap { header =>
        syntax.selfCallKind(fnname, expr) match {
          case SelfCallKind.NoCall =>
            RecursionCheck
              .NoRecursiveCall(
                fnname,
                header.kind,
                header.region,
                likelyRenameCall(
                  fnname,
                  calledNamesInBranches(currentPackage, header.branches)
                )
              ) :: Nil
          case calls
              if header.kind == Declaration.MatchKind.Recur &&
                tailRecursive(fnname, expr, calls) =>
            RecursionCheck.TailRecursiveRecur(fnname, header.region) :: Nil
          case _ =>
            Nil
        }
      }

    private def bindingAndNestedLints[A](
        syntax: LintSyntax[A],
        currentPackage: PackageName,
        fnname: Bindable,
        expr: TypedExpr[A]
    ): List[RecursionCheck.Lint] =
      bindingOwnLints(syntax, currentPackage, fnname, expr) :::
        nestedBindingLints(syntax, currentPackage, expr)

    // The expressions directly inside `expr`, in the order they are
    // written. A chain of applications, such as a long list literal, is
    // given flat (see TypedExpr.foldAppChildren).
    private def subExprs[A](expr: TypedExpr[A]): List[TypedExpr[A]] =
      expr match {
        case TypedExpr.Generic(_, in)       => in :: Nil
        case TypedExpr.Annotation(in, _, _) => in :: Nil
        case TypedExpr.AnnotatedLambda(_, body, _) => body :: Nil
        case app @ TypedExpr.App(_, _, _, _) =>
          TypedExpr
            .foldAppChildren(app, List.empty[TypedExpr[A]]) { (acc, child) =>
              child :: acc
            }
            .reverse
        case TypedExpr.Let(_, rhs, in, _, _) => rhs :: in :: Nil
        case TypedExpr.Loop(args, body, _)  =>
          args.toList.map(_._2) ::: body :: Nil
        case TypedExpr.Recur(args, _, _)    => args.toList
        case TypedExpr.Match(arg, branches, _) =>
          arg :: branches.toList.flatMap { branch =>
            branch.guardExprIterator.toList ::: branch.expr :: Nil
          }
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          Nil
      }

    // The lints of the defs written inside `expr`, in the order the defs
    // are written.
    //
    // This and findRecursiveHeader read every let the check passes (see
    // checkTopLevelLet), so the expressions still to read are kept in a
    // work list: a deep body does not use the stack.
    private def nestedBindingLints[A](
        syntax: LintSyntax[A],
        currentPackage: PackageName,
        expr: TypedExpr[A]
    ): List[RecursionCheck.Lint] = {
      @annotation.tailrec
      def loop(
          todo: List[TypedExpr[A]],
          // the lints found so far, last first
          found: List[RecursionCheck.Lint]
      ): List[RecursionCheck.Lint] =
        todo match {
          case Nil          => found.reverse
          case TypedExpr.Let(arg, rhs, in, rec, _) :: rest
              if syntax.isDefLike(rec, rhs) =>
            val own = bindingOwnLints(syntax, currentPackage, arg, rhs)
            loop(rhs :: in :: rest, own reverse_::: found)
          case next :: rest =>
            loop(subExprs(next) ::: rest, found)
        }

      loop(expr :: Nil, Nil)
    }

    // The recur or loop match of the def whose body is `expr`: the first
    // one that is not inside a def written in the body, which has its own.
    private def findRecursiveHeader[A](
        syntax: LintSyntax[A],
        currentPackage: PackageName,
        expr: TypedExpr[A]
    ): Option[LintHeader[A]] = {
      @annotation.tailrec
      def loop(todo: List[TypedExpr[A]]): Option[LintHeader[A]] =
        todo match {
          case Nil => None
          case (m @ TypedExpr.Match(arg, _, _)) :: rest =>
            syntax.recursiveHeader(currentPackage, arg, m) match {
              case None  => loop(subExprs(m) ::: rest)
              case found => found
            }
          case TypedExpr.Let(_, rhs, in, rec, _) :: rest =>
            loop(
              if (syntax.isDefLike(rec, rhs)) in :: rest
              else rhs :: in :: rest
            )
          case next :: rest =>
            loop(subExprs(next) ::: rest)
        }

      loop(expr :: Nil)
    }

    private def calledNamesInBranches[A](
        currentPackage: PackageName,
        branches: NonEmptyList[TypedExpr.Branch[A]]
    ): Map[Bindable, Int] =
      branches.foldLeft(Map.empty[Bindable, Int]) { (acc, branch) =>
        val outerBlocked = branch.pattern.names.toSet
        val innerBlocked = outerBlocked ++ branch.guardBindings
        val guardCalls =
          branch.guardNode match {
            case Some(TypedExpr.BoolGuard(guardExpr)) =>
              calledNamesInExpr(currentPackage, guardExpr, outerBlocked)
            case Some(TypedExpr.MatchGuard(argExpr, _, guardOpt)) =>
              calledNamesInExpr(currentPackage, argExpr, outerBlocked) |+|
                guardOpt.fold(Map.empty[Bindable, Int])(
                  calledNamesInExpr(currentPackage, _, innerBlocked)
                )
            case None                                 =>
              Map.empty
          }
        acc |+| guardCalls |+| calledNamesInExpr(
          currentPackage,
          branch.expr,
          innerBlocked
        )
      }

    private def calledNamesInExpr[A](
        currentPackage: PackageName,
        expr: TypedExpr[A],
        blocked: Set[Bindable]
    ): Map[Bindable, Int] =
      expr match {
        case TypedExpr.Generic(_, in)       =>
          calledNamesInExpr(currentPackage, in, blocked)
        case TypedExpr.Annotation(in, _, _) =>
          calledNamesInExpr(currentPackage, in, blocked)
        case TypedExpr.AnnotatedLambda(args, body, _) =>
          calledNamesInExpr(
            currentPackage,
            body,
            blocked ++ args.iterator.map(_._1)
          )
        case app @ TypedExpr.App(fn, args, _, _) =>
          def headCall(fn: TypedExpr[A]): Map[Bindable, Int] =
            localOrLocalPackageGlobalNameOf(currentPackage, fn)
              .filterNot(blocked)
              .fold(Map.empty[Bindable, Int])(nm => Map(nm -> 1))

          def calls(child: TypedExpr[A]): Map[Bindable, Int] =
            calledNamesInExpr(currentPackage, child, blocked)

          TypedExpr.flattenApp2(app) match {
            case Some((steps, last)) =>
              steps.foldLeft(Map.empty[Bindable, Int]) { (acc, step) =>
                acc |+| headCall(step.fn) |+| calls(step.fn) |+| calls(step.arg)
              } |+| calls(last)
            case None =>
              args.foldLeft(headCall(fn) |+| calls(fn)) { (acc, arg) =>
                acc |+| calls(arg)
              }
          }
        case TypedExpr.Let(arg, rhs, in, rec, _) =>
          val rhsBlocked =
            if (rec.isRecursive) blocked + arg
            else blocked
          calledNamesInExpr(currentPackage, rhs, rhsBlocked) |+|
            calledNamesInExpr(currentPackage, in, blocked + arg)
        case TypedExpr.Loop(args, body, _) =>
          val blocked1 = blocked ++ args.iterator.map(_._1)
          val argCalls = args.foldLeft(Map.empty[Bindable, Int]) {
            case (acc, (_, initExpr)) =>
              acc |+| calledNamesInExpr(currentPackage, initExpr, blocked1)
          }
          argCalls |+| calledNamesInExpr(currentPackage, body, blocked1)
        case TypedExpr.Recur(args, _, _)   =>
          args.foldLeft(Map.empty[Bindable, Int]) { (acc, arg) =>
            acc |+| calledNamesInExpr(currentPackage, arg, blocked)
          }
        case TypedExpr.Match(arg, branches, _) =>
          val argCalls = calledNamesInExpr(currentPackage, arg, blocked)
          val branchCalls = branches.foldLeft(Map.empty[Bindable, Int]) {
            case (acc, branch) =>
              val outerBlocked = blocked ++ branch.pattern.names
              val innerBlocked = outerBlocked ++ branch.guardBindings
              val guardCalls =
                branch.guardNode match {
                  case Some(TypedExpr.BoolGuard(guardExpr)) =>
                    calledNamesInExpr(currentPackage, guardExpr, outerBlocked)
                  case Some(TypedExpr.MatchGuard(argExpr, _, guardOpt)) =>
                    calledNamesInExpr(currentPackage, argExpr, outerBlocked) |+|
                      guardOpt.fold(Map.empty[Bindable, Int])(
                        calledNamesInExpr(currentPackage, _, innerBlocked)
                      )
                  case None                                 =>
                    Map.empty
                }
              acc |+| guardCalls |+| calledNamesInExpr(
                currentPackage,
                branch.expr,
                innerBlocked
              )
          }
          argCalls |+| branchCalls
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          Map.empty
      }

    @annotation.tailrec
    private def localNameOf[A](expr: TypedExpr[A]): Option[Bindable] =
      expr match {
        case TypedExpr.Local(nm, _, _) => Some(nm)
        case TypedExpr.Generic(_, in)  => localNameOf(in)
        case TypedExpr.Annotation(in, _, _) => localNameOf(in)
        case _                         => None
      }

    @annotation.tailrec
    private def localOrLocalPackageGlobalNameOf[A](
        currentPackage: PackageName,
        expr: TypedExpr[A]
    ): Option[Bindable] =
      expr match {
        case TypedExpr.Local(nm, _, _) => Some(nm)
        case TypedExpr.Global(pack, nm: Bindable, _, _)
            if pack == currentPackage =>
          Some(nm)
        case TypedExpr.Generic(_, in)  =>
          localOrLocalPackageGlobalNameOf(currentPackage, in)
        case TypedExpr.Annotation(in, _, _) =>
          localOrLocalPackageGlobalNameOf(currentPackage, in)
        case _                         => None
      }

    @annotation.tailrec
    private def asAnnotatedLambda[A](
        expr: TypedExpr[A]
    ): Option[TypedExpr.AnnotatedLambda[A]] =
      expr match {
        case lam @ TypedExpr.AnnotatedLambda(_, _, _) => Some(lam)
        case TypedExpr.Generic(_, in)                 => asAnnotatedLambda(in)
        case TypedExpr.Annotation(in, _, _)           => asAnnotatedLambda(in)
        case _                                        => None
      }

    // noDecreaseError is only reported when no later target decreases, so it
    // is built only then.
    private case class LexStep(
        order: ArgLexOrder,
        immediateError: Option[RecursionCheck.Error],
        noDecreaseError: Option[Eval[RecursionCheck.Error]]
    )

    private sealed trait ProofOutcome derives CanEqual
    private object ProofOutcome {
      case object Proved extends ProofOutcome
      // model: values the decision procedure found at which the path
      // facts hold and the goal does not
      case class Failed(
          model: Option[IntDecide.Model],
          detail: Option[String]
      ) extends ProofOutcome
    }

    private def isIntegerType(tpe: Type): Boolean =
      tpe.sameAs(Type.IntType) || tpe.sameAs(Type.Int64Type)

    private def isBoolType(tpe: Type): Boolean =
      tpe.sameAs(Type.BoolType)

    private def isComparisonType(tpe: Type): Boolean =
      tpe.sameAs(comparisonType)

    private def isLowerableMatchScrutinee(tpe: Type): Boolean =
      isBoolType(tpe) || isComparisonType(tpe) || isIntegerType(tpe)

    @annotation.tailrec
    private def stripExprWrappers[A](
        expr: TypedExpr[A]
    ): TypedExpr[A] =
      expr match {
        case TypedExpr.Generic(_, in)       => stripExprWrappers(in)
        case TypedExpr.Annotation(in, _, _) => stripExprWrappers(in)
        case other                          => other
      }

    private def mkAnd(args: Vector[SmtExpr.BoolExpr]): SmtExpr.BoolExpr =
      args.size match {
        case 0 => SmtExpr.BoolConst.True
        case 1 => args.head
        case _ => SmtExpr.And(args)
      }

    private def mkOr(args: Vector[SmtExpr.BoolExpr]): SmtExpr.BoolExpr =
      args.size match {
        case 0 => SmtExpr.BoolConst.False
        case 1 => args.head
        case _ => SmtExpr.Or(args)
      }

    private def simplifyBoolExpr(expr: SmtExpr.BoolExpr): SmtExpr.BoolExpr =
      expr match {
        case SmtExpr.BoolConst(_) | SmtExpr.EqInt(_, _) | SmtExpr.Lt(_, _) |
            SmtExpr.Lte(_, _) | SmtExpr.Gt(_, _) | SmtExpr.Gte(_, _) =>
          expr
        case SmtExpr.Not(in) =>
          simplifyBoolExpr(in) match {
            case SmtExpr.BoolConst(value) => SmtExpr.BoolConst(!value)
            case SmtExpr.Not(in1)         => in1
            case other                    => SmtExpr.Not(other)
          }
        case SmtExpr.And(args) =>
          val simp = args.map(simplifyBoolExpr)
          if (simp.contains(SmtExpr.BoolConst.False)) SmtExpr.BoolConst.False
          else mkAnd(simp.filterNot(_ == SmtExpr.BoolConst.True))
        case SmtExpr.Or(args)  =>
          val simp = args.map(simplifyBoolExpr)
          if (simp.contains(SmtExpr.BoolConst.True)) SmtExpr.BoolConst.True
          else mkOr(simp.filterNot(_ == SmtExpr.BoolConst.False))
        case SmtExpr.Ite(cond, ifTrue, ifFalse) =>
          val c = simplifyBoolExpr(cond)
          val t = simplifyBoolExpr(ifTrue)
          val f = simplifyBoolExpr(ifFalse)
          (c, t, f) match {
            case (_, SmtExpr.BoolConst.True, SmtExpr.BoolConst.False) =>
              c
            case (_, SmtExpr.BoolConst.False, SmtExpr.BoolConst.True) =>
              simplifyBoolExpr(SmtExpr.Not(c))
            case (SmtExpr.BoolConst.True, _, _) =>
              t
            case (SmtExpr.BoolConst.False, _, _) =>
              f
            case _ if t == f =>
              t
            case _ =>
              SmtExpr.Ite(c, t, f)
          }
        case _ =>
          expr
      }

    private def renderBoolForSolver(expr: SmtExpr.BoolExpr): String =
      SmtLibRender
        .renderExpr(SmtExpr.normalizeBoolForSolver(expr))
        .render(120)

    private def comparisonInDomain(
        term: SmtExpr.IntExpr
    ): SmtExpr.BoolExpr =
      mkOr(
        Vector(
          SmtExpr.EqInt(term, SmtExpr.IntConst(BigInt(-1))),
          SmtExpr.EqInt(term, SmtExpr.IntConst(BigInt(0))),
          SmtExpr.EqInt(term, SmtExpr.IntConst(BigInt(1)))
        )
      )

    private def sanitizeSymbolPart(part: String): String = {
      val mapped = part.iterator
        .map {
          case ch if ch.isLetterOrDigit || ch == '_' => ch
          case _                                      => '_'
        }
        .mkString
      val base = if (mapped.isEmpty) "v" else mapped
      if (base.headOption.exists(_.isDigit)) s"v_$base" else base
    }

    private def freshSymbol(
        state: SmtBranchState,
        base: String,
        sort: SmtSort
    ): (String, SmtBranchState) = {
      val sym = s"${sanitizeSymbolPart(base)}_${state.freshId}"
      (
        sym,
        state.copy(
          declarations = state.declarations.updated(sym, sort),
          freshId = state.freshId + 1
        )
      )
    }

    private def withIntegerDomain(
        term: SmtExpr.IntExpr,
        tpe: Type,
        state: SmtBranchState
    ): SmtBranchState =
      if (tpe.sameAs(Type.Int64Type))
        state.addPathFact(Int64Recursion.inDomain(term))
      else state

    private def ensureIntLocal(
        name: Bindable,
        tpe: Type,
        state: SmtBranchState
    ): (SmtExpr.IntExpr, SmtBranchState) =
      state.intBindings.get(name) match {
        case Some(expr) => (expr, state)
        case None       =>
          val (sym, state1) = freshSymbol(state, name.sourceCodeRepr, SmtSort.IntS)
          val expr = SmtExpr.Var[SmtSort.IntSort](sym)
          (expr, withIntegerDomain(expr, tpe, state1.withIntBinding(name, expr)))
      }

    private def ensureBoolLocal(
        name: Bindable,
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) =
      state.boolBindings.get(name) match {
        case Some(expr) => (expr, state)
        case None       =>
          val (sym, state1) = freshSymbol(state, name.sourceCodeRepr, SmtSort.BoolS)
          val expr = SmtExpr.Var[SmtSort.BoolSort](sym)
          (expr, state1.withBoolBinding(name, expr))
      }

    private def ensureComparisonLocal(
        name: Bindable,
        state: SmtBranchState
    ): (SmtExpr.IntExpr, SmtBranchState) =
      state.comparisonBindings.get(name) match {
        case Some(expr) => (expr, state)
        case None       =>
          val (sym, state1) = freshSymbol(state, name.sourceCodeRepr, SmtSort.IntS)
          val expr = SmtExpr.Var[SmtSort.IntSort](sym)
          (
            expr,
            state1
              .withComparisonBinding(name, expr)
              .addPathFact(comparisonInDomain(expr))
          )
      }

    // The arithmetic shared by Int and Int64.
    enum IntOp derives CanEqual {
      case Add, Sub, Mul, Div, Mod
    }

    // The functions with a Bool result that lower to SMT
    enum BoolOp derives CanEqual {
      case EqInt, Not
      case Binary(table: BinaryBoolTable)
      case Defined(
          params: NonEmptyList[Bindable],
          body: TypedExpr[Declaration],
          captures: Map[Bindable, Int]
      )
    }

    // A trusted primitive that lowers to SMT, by the sort of its result.
    //
    // Int arithmetic is exact and Int64 arithmetic keeps the low 64 bits.
    // Which one a call is comes from the primitive, never from the type of
    // the call: after a generic helper is inlined that type is the helper's
    // type variable, and the result of a forwarding def can be an alias.
    enum BuiltinOp derives CanEqual {
      case IntResult(op: IntOp)
      case Int64Result(op: IntOp)
      case ShiftInt64(op: Shift)
      case Int64ToInt, IntLowBitsToInt64
      case BoolResult(op: BoolOp)
      // cmp_Int, whose result is a Comparison
      case CmpInt
    }

    // The one table of the Predef functions that lower to SMT
    private val lowerablePredefOps: Map[Identifier.Name, BuiltinOp] =
      Map(
        PredefNames.add -> BuiltinOp.IntResult(IntOp.Add),
        PredefNames.sub -> BuiltinOp.IntResult(IntOp.Sub),
        PredefNames.mul -> BuiltinOp.IntResult(IntOp.Mul),
        PredefNames.div -> BuiltinOp.IntResult(IntOp.Div),
        PredefName.value("mod_Int") -> BuiltinOp.IntResult(IntOp.Mod),
        PredefNames.cmp_Int -> BuiltinOp.CmpInt,
        PredefNames.eq_Int -> BuiltinOp.BoolResult(BoolOp.EqInt),
        PredefName.value("and") -> BuiltinOp.BoolResult(BoolOp.Binary(BinaryBoolTable.and)),
        PredefName.value("or") -> BuiltinOp.BoolResult(BoolOp.Binary(BinaryBoolTable.or)),
        PredefName.value("not") -> BuiltinOp.BoolResult(BoolOp.Not),
        PredefName.value("xor") -> BuiltinOp.BoolResult(BoolOp.Binary(BinaryBoolTable.xor)),
        PredefName.value("implies") -> BuiltinOp.BoolResult(BoolOp.Binary(BinaryBoolTable.implies))
      )

    // The constructors of Predef's Comparison, with the Int each one is
    // lowered to
    enum ComparisonCtor(val value: BigInt) derives CanEqual {
      case LT extends ComparisonCtor(BigInt(-1))
      case EQ extends ComparisonCtor(BigInt(0))
      case GT extends ComparisonCtor(BigInt(1))
    }

    private val comparisonCtors: Map[Identifier.Constructor, ComparisonCtor] =
      Map(
        PredefNames.LT -> ComparisonCtor.LT,
        PredefNames.EQ -> ComparisonCtor.EQ,
        PredefNames.GT -> ComparisonCtor.GT
      )

    // Only validated externals have these semantics. In particular an
    // operator imported from another package is an ordinary function.
    private def lowerableBuiltinOp(
        fn: TypedExpr[Declaration]
    ): Option[BuiltinOp] =
      stripExprWrappers(fn) match {
        case TypedExpr.Global(PackageName.PredefName, name: Identifier.Name, _, _) =>
          lowerablePredefOps.get(name)
        case TypedExpr.Global(pack, name, _, _) =>
          Int64Intrinsics.get(pack, name).flatMap {
            case Intrinsic.EqInt64  => Some(BuiltinOp.BoolResult(BoolOp.EqInt))
            case Intrinsic.CmpInt64 => Some(BuiltinOp.CmpInt)
            case Intrinsic.Add => Some(BuiltinOp.Int64Result(IntOp.Add))
            case Intrinsic.Sub => Some(BuiltinOp.Int64Result(IntOp.Sub))
            case Intrinsic.Mul => Some(BuiltinOp.Int64Result(IntOp.Mul))
            case Intrinsic.Div => Some(BuiltinOp.Int64Result(IntOp.Div))
            case Intrinsic.Mod => Some(BuiltinOp.Int64Result(IntOp.Mod))
            case Intrinsic.ShiftLeft  => Some(BuiltinOp.ShiftInt64(Shift.Left))
            case Intrinsic.ShiftRight => Some(BuiltinOp.ShiftInt64(Shift.Right))
            case Intrinsic.ShiftRightUnsigned =>
              Some(BuiltinOp.ShiftInt64(Shift.RightUnsigned))
            case Intrinsic.Int64ToInt => Some(BuiltinOp.Int64ToInt)
            case Intrinsic.IntLowBitsToInt64 => Some(BuiltinOp.IntLowBitsToInt64)
            case Intrinsic.IntToInt64 | Intrinsic.MinValue | Intrinsic.MaxValue => None
            // The obligations have no bitwise operation and no Float64.
            case Intrinsic.And | Intrinsic.Int64BitsToFloat64 |
                Intrinsic.Float64BitsToInt64 =>
              None
          }
        case _ => None
      }

    // A closed binary truth table is a fast path. For other helpers the
    // body can still imply a bound, even if some of its inputs are opaque.
    private def resolvedBoolOp(
        fn: TypedExpr[Declaration],
        state: SmtBranchState
    ): Option[BoolOp] =
      stripExprWrappers(fn) match {
        case TypedExpr.Local(name, _, _) => state.boolFunctions.get(name)
        case lam @ TypedExpr.AnnotatedLambda(params, body, _) if isBoolType(body.getType) =>
          val table = params match {
            case NonEmptyList((a, ta), (b, tb) :: Nil) if isBoolType(ta) && isBoolType(tb) =>
              val scoped = state.removeBindings(List(a, b))
              val (x, st1) = freshSymbol(scoped, "a", SmtSort.BoolS)
              val (y, st2) = freshSymbol(st1, "b", SmtSort.BoolS)
              val inner = st2.withBoolBinding(a, SmtExpr.Var(x)).withBoolBinding(b, SmtExpr.Var(y))
              val (term, _) = lowerBoolValue(body, inner)
              BinaryBoolTable.fromExpr(x, y, simplifyBoolExpr(term))
            case _ => None
          }
          table.map(BoolOp.Binary(_)).orElse {
            lam.freeVarsDup.distinct.traverse { name =>
              state.bindingIds.get(name).map(name -> _)
            }.map(ids => BoolOp.Defined(params.map(_._1), body, ids.toMap))
          }
        case TypedExpr.Global(pack, name: Bindable, _, _) =>
          resolvedBuiltinOp(fn, state)
            .collect { case BuiltinOp.BoolResult(op) => op }
            .orElse(state.topLevelLowerableAliases.get((pack, name)).flatMap(_.boolOp.value))
        case _ => None
      }

    private def resolvedBuiltinOp(
        fn: TypedExpr[Declaration],
        state: SmtBranchState
    ): Option[BuiltinOp] =
      lowerableBuiltinOp(fn)
        .orElse {
          stripExprWrappers(fn) match {
            case TypedExpr.Global(pack, nm: Bindable, _, _) =>
              state.topLevelBuiltinAliases.get((pack, nm))
            case _ =>
              None
          }
        }

    private def inlineBody(
        params: NonEmptyList[Bindable],
        body: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]]
    ): Option[TypedExpr[Declaration]] =
      Option.when(params.length == args.length) {
        TypedExpr.substituteAll(params.iterator.zip(args.iterator).toMap, body)
      }

    private def inlinedTopLevelAliasApp(
        fn: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]],
        state: SmtBranchState
    ): Option[TypedExpr[Declaration]] =
      stripExprWrappers(fn) match {
        case TypedExpr.Global(pack, nm: Bindable, _, _) =>
          state.topLevelLowerableAliases.get((pack, nm)).flatMap { alias =>
            inlineBody(alias.params, alias.body, args)
          }
        case _ =>
          None
      }

    private def boolLiteralValue(
        expr: TypedExpr[Declaration]
    ): Option[Boolean] =
      stripExprWrappers(expr) match {
        case TypedExpr.Global(
              PackageName.PredefName,
              cons: Identifier.Constructor,
              _,
              _
            ) =>
          cons.asString match {
            case "True"  => Some(true)
            case "False" => Some(false)
            case _       => None
          }
        case _ =>
          None
      }

    private def comparisonLiteralValue(
        expr: TypedExpr[Declaration]
    ): Option[BigInt] =
      stripExprWrappers(expr) match {
        case TypedExpr.Global(
              PackageName.PredefName,
              cons: Identifier.Constructor,
              _,
              _
            ) =>
          comparisonCtors.get(cons).map(_.value)
        case _ =>
          None
      }

    // TypedExpr caches its hash, but equality descends the tree. Use the
    // tree directly for small keys and a flat postorder for larger ones.
    // Each node records its arity and the positions of all its children,
    // so the child expressions can be replaced by holes after recording
    // them. This keeps repeated large list arguments comparable on a small stack.
    private val directKeySize = 16
    private val childHole = Identifier.synthetic("child")

    private def opaqueKey(
        arg: TypedExpr[Declaration],
        pattern: Option[TypedPattern],
        sort: SmtSort,
        state: SmtBranchState
    ): OpaqueKey = {
      var remaining = directKeySize
      val flatten = TypedExpr.existsIn(arg) { _ =>
        remaining -= 1
        remaining < 0
      }
      val untagged = arg.void
      val nodes =
        if (!flatten) untagged :: Nil
        else {
          val parts = List.newBuilder[TypedExpr[Unit]]
          val _ = untagged.traverseUp[Id] { node =>
            parts += node
            TypedExpr.Local(childHole, node.getType, ())
          }
          parts.result()
        }
      // Avoid a recursive free-variable walk over a deep argument. An
      // extra name bound inside it can only prevent sharing across scopes.
      val names =
        if (!flatten) arg.freeVarsDup.iterator
        else nodes.iterator.collect { case TypedExpr.Local(name, _, _) => name }
      val bindings = names.flatMap { name =>
        state.bindingIds.get(name).map(name -> _)
      }.toMap
      OpaqueKey(nodes, pattern, bindings, sort)
    }

    // An unsupported operand still has a value. Give it a symbol, just as
    // a let binding would, so the enclosing expression keeps its meaning
    // both when true and when false. In particular, and(bound, unknown)
    // implies bound, but its negation need not imply anything about bound.
    private def opaqueValue[S <: SmtSort](
        arg: TypedExpr[Declaration],
        pattern: Option[TypedPattern],
        sort: S,
        state: SmtBranchState
    ): (SmtExpr[S], SmtBranchState) = {
      val key = opaqueKey(arg, pattern, sort, state)
      state.opaqueSymbols.get(key) match {
        case Some(sym) => (SmtExpr.Var[S](sym), state)
        case None      =>
          val (sym, st) = freshSymbol(state, "unknown", sort)
          val st1 = st.copy(opaqueSymbols = st.opaqueSymbols.updated(key, sym))
          (SmtExpr.Var[S](sym), st1)
      }
    }

    private def lowerIntValue(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (SmtExpr.IntExpr, SmtBranchState) =
      lowerIntExpr(expr, state) match {
        case (Some(term), st) => (term, st)
        case (None, st) =>
          val (term, st1) = opaqueValue(expr, None, SmtSort.IntS, st)
          if (st1.freshId == st.freshId) (term, st1)
          else (term, withIntegerDomain(term, expr.getType, st1))
      }

    private def lowerComparisonValue(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (SmtExpr.IntExpr, SmtBranchState) =
      lowerComparisonExpr(expr, state) match {
        case (Some(term), st) => (term, st)
        case (None, st)       =>
          val (term, st1) = opaqueValue(expr, None, SmtSort.IntS, st)
          // Each symbol needs its domain only once.
          if (st1.freshId == st.freshId) (term, st1)
          else (term, st1.addPathFact(comparisonInDomain(term)))
      }

    private def lowerBinaryInt[A](
        args: NonEmptyList[TypedExpr[Declaration]],
        state: SmtBranchState
    )(
        fn: (SmtExpr.IntExpr, SmtExpr.IntExpr) => A
    ): (Option[A], SmtBranchState) =
      args match {
        case NonEmptyList(left, right :: Nil) =>
          val (leftExpr, state1) = lowerIntValue(left, state)
          val (rightExpr, state2) = lowerIntValue(right, state1)
          (Some(fn(leftExpr, rightExpr)), state2)
        case _ =>
          (None, state)
      }

    private def lowerUnaryBool[A](
        args: NonEmptyList[TypedExpr[Declaration]],
        state: SmtBranchState
    )(
        fn: SmtExpr.BoolExpr => A
    ): (Option[A], SmtBranchState) =
      args match {
        case NonEmptyList(arg, Nil) =>
          val (argExpr, state1) = lowerBoolValue(arg, state)
          (Some(fn(argExpr)), state1)
        case _ =>
          (None, state)
      }

    private def lowerBinaryBool(
        args: NonEmptyList[TypedExpr[Declaration]],
        state: SmtBranchState
    )(
        fn: (SmtExpr.BoolExpr, SmtExpr.BoolExpr) => SmtExpr.BoolExpr
    ): (Option[SmtExpr.BoolExpr], SmtBranchState) =
      args match {
        case NonEmptyList(left, right :: Nil) =>
          val (leftExpr, state1) = lowerBoolValue(left, state)
          val (rightExpr, state2) = lowerBoolValue(right, state1)
          (Some(simplifyBoolExpr(fn(leftExpr, rightExpr))), state2)
        case _ =>
          (None, state)
      }

    private def lowerWithLetBinding[A](
        name: Bindable,
        valueExpr: TypedExpr[Declaration],
        inExpr: TypedExpr[Declaration],
        rec: RecursionKind,
        state: SmtBranchState
    )(
        lower: (
            TypedExpr[Declaration],
            SmtBranchState
        ) => (A, SmtBranchState)
    ): (A, SmtBranchState) = {
      val state1 =
        if (rec.isRecursive) {
          // The value is in the scope of name. Do not register a recursive
          // function as a body to inline at its own calls.
          val state0 = state.removeBindings(name :: Nil)
          bindNameGroupsTo(
            (NonEmptyList.one(name), valueExpr) :: Nil,
            name :: Nil,
            bindSymbolForType(name, valueExpr.getType, state0)
          )
        } else {
          // the value is outside the scope of name
          bindLetName(name, valueExpr, state)
        }
      val (res, state2) = lower(inExpr, state1)
      // the rest of the enclosing expression is outside the scope of name
      (res, state2.restoreBindings(name :: Nil, state))
    }

    private def lowerCmpIntArgs(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (Option[(SmtExpr.IntExpr, SmtExpr.IntExpr)], SmtBranchState) =
      stripExprWrappers(expr) match {
        case TypedExpr.App(fn, args, _, _) =>
          resolvedBuiltinOp(fn, state) match {
            case Some(BuiltinOp.CmpInt) =>
              lowerBinaryInt(args, state)((_, _))
            case _ =>
              inlinedTopLevelAliasApp(fn, args, state) match {
                case Some(inlined) => lowerCmpIntArgs(inlined, state)
                case None          => (None, state)
              }
          }
        case TypedExpr.Let(name, valueExpr, inExpr, rec, _) =>
          lowerWithLetBinding(name, valueExpr, inExpr, rec, state)(lowerCmpIntArgs)
        case _ =>
          (None, state)
      }

    private def lowerComparisonExpr(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (Option[SmtExpr.IntExpr], SmtBranchState) =
      stripExprWrappers(expr) match {
        case TypedExpr.Local(name, tpe, _) if isComparisonType(tpe) =>
          val (cmpExpr, state1) = ensureComparisonLocal(name, state)
          (Some(cmpExpr), state1)
        case TypedExpr.App(fn, args, _, _) =>
          resolvedBuiltinOp(fn, state) match {
            case Some(BuiltinOp.CmpInt) =>
              val (pair, state1) = lowerBinaryInt(args, state)((_, _))
              val compared = pair.map { case (left, right) =>
                SmtExpr.Ite(
                  SmtExpr.Lt(left, right),
                  SmtExpr.IntConst(ComparisonCtor.LT.value),
                  SmtExpr.Ite(
                    SmtExpr.EqInt(left, right),
                    SmtExpr.IntConst(ComparisonCtor.EQ.value),
                    SmtExpr.IntConst(ComparisonCtor.GT.value)
                  )
                )
              }
              (compared, state1)
            case _ =>
              inlinedTopLevelAliasApp(fn, args, state) match {
                case Some(inlined) => lowerComparisonExpr(inlined, state)
                case None          => (None, state)
              }
          }
        case TypedExpr.Let(name, valueExpr, inExpr, rec, _) =>
          lowerWithLetBinding(name, valueExpr, inExpr, rec, state)(lowerComparisonExpr)
        case TypedExpr.Match(arg, branches, _) =>
          lowerFromMatches(arg, branches, state)(lowerComparisonValue)
        case other =>
          val lit = comparisonLiteralValue(other).map(SmtExpr.IntConst(_))
          (lit, state)
      }

    // Branch hits include both the pattern and the guard. A test we
    // can't interpret is still a Bool, so an ite can keep both arms. The
    // nested ites give first-match order and totality gives the last arm.
    private def lowerFromMatches[S <: SmtSort](
        argExpr: TypedExpr[Declaration],
        branches: NonEmptyList[TypedExpr.Branch[Declaration]],
        state: SmtBranchState
    )(
        lowerBody: (
            TypedExpr[Declaration],
            SmtBranchState
        ) => (SmtExpr[S], SmtBranchState)
    ): (Option[SmtExpr[S]], SmtBranchState) = {
      val reversed = branches.reverse
      val last = reversed.head
      val lastState =
        if (last.allBindings.isEmpty) state
        else lowerBranchHitCondition(argExpr, last, state)._2
      val (fallback, state1) = lowerBody(last.expr, lastState)
      val initial = state1.restoreBindings(last.allBindings, state)
      def arm(branch: TypedExpr.Branch[Declaration], st: SmtBranchState) = {
        val (hit, st1) = lowerBranchHitCondition(argExpr, branch, st)
        val (body, st2) = lowerBody(branch.expr, st1)
        (st2.restoreBindings(branch.allBindings, st), (hit, body))
      }

      // Keep short matches linear. For wide matches the solver, simplifier
      // and evaluator would all recurse through the entire chain of ites.
      // A hit anywhere in the first half selects its first matching arm.
      // Only inside that half may its last arm be used as a fallback.
      val blockSize = 16
      if (reversed.tail.lengthCompare(blockSize) < 0) {
        val (result, end) = reversed.tail.foldLeft((fallback, initial)) {
          case ((rest, st), branch) =>
            val (next, (hit, body)) = arm(branch, st)
            (SmtExpr.Ite(hit, body, rest), next)
        }
        (Some(result), end)
      } else {
        val (end, rev) = reversed.tail.mapAccumulate(initial)((st, branch) => arm(branch, st))
        val arms = rev.reverseIterator.toVector
        // [lo, hi) followed by default. The recursion depth is logarithmic.
        def select(lo: Int, hi: Int, default: SmtExpr[S]): SmtExpr[S] =
          if (hi - lo < blockSize)
            (lo until hi).reverseIterator.foldLeft(default) { (rest, i) =>
              val (hit, body) = arms(i)
              SmtExpr.Ite(hit, body, rest)
            }
          else {
            val mid = lo + (hi - lo) / 2
            val anyLeft = mkOr(Vector.tabulate(mid - lo)(i => arms(lo + i)._1))
            SmtExpr.Ite(
              anyLeft,
              select(lo, mid - 1, arms(mid - 1)._2),
              select(mid, hi, default)
            )
          }
        (Some(select(0, arms.size, fallback)), end)
      }
    }

    // The result of `op` on unbounded integers
    private def exactArithmetic(
        op: IntOp,
        left: SmtExpr.IntExpr,
        right: SmtExpr.IntExpr
    ): SmtExpr.IntExpr =
      op match {
        case IntOp.Add => SmtExpr.Add(Vector(left, right))
        case IntOp.Sub => SmtExpr.Sub(Vector(left, right))
        case IntOp.Mul => SmtExpr.Mul(Vector(left, right))
        // Bosatsu rounds down and defines division by zero.
        case IntOp.Div => SmtExpr.bosatsuDiv(left, right)
        case IntOp.Mod => SmtExpr.bosatsuMod(left, right)
      }

    private def lowerIntExpr(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (Option[SmtExpr.IntExpr], SmtBranchState) =
      stripExprWrappers(expr) match {
        case TypedExpr.Literal(Lit.Integer(value), _, _) =>
          (Some(SmtExpr.IntConst(value)), state)
        case TypedExpr.Literal(Lit.Int64(value), _, _) =>
          (Some(SmtExpr.IntConst(value)), state)
        case TypedExpr.Global(Int64Intrinsics.packageName, Intrinsic.MinValue.name, _, _) =>
          (Some(Int64Recursion.min), state)
        case TypedExpr.Global(Int64Intrinsics.packageName, Intrinsic.MaxValue.name, _, _) =>
          (Some(Int64Recursion.max), state)
        case TypedExpr.Local(name, tpe, _) if isIntegerType(tpe) =>
          val (intExpr, state1) = ensureIntLocal(name, tpe, state)
          (Some(intExpr), state1)
        case TypedExpr.App(fn, args, _, _) =>
          resolvedBuiltinOp(fn, state) match {
            case Some(BuiltinOp.IntResult(op)) =>
              lowerBinaryInt(args, state)(exactArithmetic(op, _, _))
            case Some(BuiltinOp.Int64Result(op)) =>
              lowerBinaryInt(args, state) { (left, right) =>
                Int64Recursion.wrap(exactArithmetic(op, left, right))
              }
            case Some(BuiltinOp.ShiftInt64(shift)) =>
              val (term, st) = lowerBinaryInt(args, state) { (value, count) =>
                count match {
                  case SmtExpr.IntConst(n) => Some(shift(value, n))
                  case _                   => None
                }
              }
              (term.flatten, st)
            case Some(op @ (BuiltinOp.Int64ToInt | BuiltinOp.IntLowBitsToInt64)) =>
              val (term, st) = lowerIntValue(args.head, state)
              val value =
                if (op == BuiltinOp.Int64ToInt) term
                else Int64Recursion.wrap(term)
              (Some(value), st)
            case _ =>
              inlinedTopLevelAliasApp(fn, args, state) match {
                case Some(inlined) => lowerIntExpr(inlined, state)
                case None          => (None, state)
              }
          }
        case TypedExpr.Match(arg, branches, _) =>
          lowerFromMatches(arg, branches, state)(lowerIntValue)
        case TypedExpr.Let(name, valueExpr, inExpr, rec, _) =>
          lowerWithLetBinding(name, valueExpr, inExpr, rec, state)(lowerIntExpr)
        case _ =>
          (None, state)
      }

    private def comparisonGoalFromPattern(
        argExpr: TypedExpr[Declaration],
        cmp: ComparisonCtor,
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) = {
      val (cmpPair, state1) = lowerCmpIntArgs(argExpr, state)
      val direct =
        cmpPair.map { case (left, right) =>
          cmp match {
            case ComparisonCtor.LT => SmtExpr.Lt(left, right)
            case ComparisonCtor.EQ => SmtExpr.EqInt(left, right)
            case ComparisonCtor.GT => SmtExpr.Gt(left, right)
          }
        }

      direct match {
        case Some(expr) => (expr, state1)
        case None       =>
          val (term, state2) = lowerComparisonValue(argExpr, state)
          (SmtExpr.EqInt(term, SmtExpr.IntConst(cmp.value)), state2)
      }
    }

    private def patternIsIrrefutable(
        pattern: Pattern[(PackageName, Identifier.Constructor), Type],
        state: SmtBranchState
    ): Boolean =
      state.totalityCheck.missingBranches(pattern :: Nil).isEmpty

    private def lowerPatternCondition(
        argExpr: TypedExpr[Declaration],
        pattern: TypedPattern,
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) = {
      def opaque = opaqueValue(argExpr, Some(pattern), SmtSort.BoolS, state)

      pattern match {
        case Pattern.WildCard | Pattern.Var(_) =>
          // Pattern variable bindings are handled in bindPatternNames.
          (SmtExpr.BoolConst.True, state)
        case Pattern.Named(_, inner) =>
          lowerPatternCondition(argExpr, inner, state)
        case Pattern.Annotation(inner, _) =>
          lowerPatternCondition(argExpr, inner, state)
        case Pattern.Union(head, rest) =>
          val (st, tests) = (head :: rest.toList).mapAccumulate(state) { (s, pat) =>
            lowerPatternCondition(argExpr, pat, s).swap
          }
          (mkOr(tests.toVector), st)
        case Pattern.Literal(Lit.Integer(value)) =>
          val (argInt, state1) = lowerIntValue(argExpr, state)
          (SmtExpr.EqInt(argInt, SmtExpr.IntConst(value)), state1)
        case Pattern.Literal(Lit.Int64(value)) =>
          val (argInt, state1) = lowerIntValue(argExpr, state)
          (SmtExpr.EqInt(argInt, SmtExpr.IntConst(value)), state1)
        case Pattern.Literal(_) =>
          opaque
        case Pattern.PositionalStruct((pack, cons), params)
            if (pack == PackageName.PredefName) && params.isEmpty =>
          cons.asString match {
            case "True" | "False" =>
              val (b, state1) = lowerBoolValue(argExpr, state)
              (if (cons.asString == "True") b else SmtExpr.Not(b), state1)
            case _ =>
              comparisonCtors.get(cons) match {
                case Some(cmp) => comparisonGoalFromPattern(argExpr, cmp, state)
                case None      => opaque
              }
          }
        case ps @ Pattern.PositionalStruct(_, _)
            if patternIsIrrefutable(ps, state) =>
          (SmtExpr.BoolConst.True, state)
        case Pattern.PositionalStruct(_, _) =>
          // A hit requires every part. A miss can be due to any part,
          // including a test represented only by a symbol.
          sameCtorParts(argExpr, pattern) match {
            case Some(parts) =>
              val (st, tests) = parts.mapAccumulate(state) { case (s, (part, arg)) =>
                lowerPatternCondition(arg, part, s).swap
              }
              (simplifyBoolExpr(mkAnd(tests.toVector)), st)
            case None => opaque
          }
        case Pattern.ListPat(_) | Pattern.StrPat(_) =>
          opaque
      }
    }

    // Each part of a struct `pattern` with the argument it matches, when
    // `argExpr` applies the pattern's constructor to one argument per part.
    private def sameCtorParts(
        argExpr: TypedExpr[Declaration],
        pattern: TypedPattern
    ): Option[List[(TypedPattern, TypedExpr[Declaration])]] =
      unwrapNamedAnnotation(pattern) match {
        case Pattern.PositionalStruct((pack, cons), params) =>
          constructorAppFromExpr(argExpr, Nil).collect {
            case ConstructorApp(KnownCtor(argPack, argCons), args)
                if (argPack == pack) && (argCons == cons) &&
                  args.lengthCompare(params.length) == 0 =>
              params.zip(args)
          }
        case _ =>
          None
      }

    // A helper can use an argument more than once. Re-expanding an inner
    // call at every occurrence can double both the lowering work and the
    // formula size per level. Keep the first use inline (so conjunctions
    // still split), then name a repeated compound result with one equality.
    // The symbol is fresh and defined only in terms of earlier symbols.
    private def lowerBoolHelper(
        call: TypedExpr[Declaration],
        expanded: => Option[TypedExpr[Declaration]],
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) = {
      val outer = state.expansion
      def opaque = opaqueValue(call, None, SmtSort.BoolS, state)
      if (outer.depth == 0)
        expanded match {
          case Some(body) =>
            val (term, st) = lowerBoolValue(body, state.copy(expansion = outer.copy(depth = 1)))
            (term, st.copy(expansion = emptyExpansion))
          case None => opaque
        }
      else {
        val key = opaqueKey(call, None, SmtSort.BoolS, state)
        def remember(term: SmtExpr.BoolExpr, st: SmtBranchState) = {
          val values = st.expansion.values.updated(key, term)
          (term, st.copy(expansion = st.expansion.copy(depth = outer.depth, values = values)))
        }

        outer.values.get(key) match {
          case Some(term @ (SmtExpr.BoolConst(_) | SmtExpr.Var(_))) => (term, state)
          case Some(term) =>
            // The definition survives with the path facts. Reuse it when
            // lowering the same scrutinee for fallthrough and branch entry.
            state.helperRefs.get(key) match {
              case Some(ref) => remember(ref, state)
              case None =>
                val (name, st) = freshSymbol(state, "helper", SmtSort.BoolS)
                val ref = SmtExpr.Var[SmtSort.BoolSort](name)
                val named = st.copy(helperRefs = st.helperRefs.updated(key, ref))
                remember(ref, named.addPathFact(SmtExpr.EqBool(ref, term)))
            }
          case None =>
            // Distinct calls can also grow exponentially, e.g. forwarding
            // and(x, x) to the next helper at each step. Bound both nesting
            // and the total size of substituted bodies. Leaving just this
            // call opaque preserves independent facts from its context.
            var remaining = outer.remaining
            def fits(body: TypedExpr[Declaration]) =
              !TypedExpr.existsIn(body) { _ =>
                remaining -= 1
                remaining < 0
              }
            if (outer.depth >= 32 || remaining <= 0) opaque
            else expanded match {
              case Some(body) if fits(body) =>
                val inner = outer.copy(depth = outer.depth + 1, remaining = remaining)
                val (term, st) = lowerBoolValue(body, state.copy(expansion = inner))
                remember(term, st)
              case _ => opaque
            }
        }
      }
    }

    private def lowerBoolValue(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) = {
      def orOpaque(
          lowered: (Option[SmtExpr.BoolExpr], SmtBranchState)
      ): (SmtExpr.BoolExpr, SmtBranchState) =
        lowered match {
          case (Some(term), st) => (term, st)
          case (None, st)       => opaqueValue(expr, None, SmtSort.BoolS, st)
        }

      stripExprWrappers(expr) match {
        case TypedExpr.Local(name, tpe, _) if isBoolType(tpe) =>
          ensureBoolLocal(name, state)
        case TypedExpr.App(fn, args, _, _) =>
          resolvedBoolOp(fn, state) match {
            case Some(BoolOp.EqInt) =>
              orOpaque(lowerBinaryInt(args, state)(SmtExpr.EqInt(_, _)))
            case Some(BoolOp.Binary(table)) =>
              orOpaque(lowerBinaryBool(args, state)(table.apply))
            case Some(BoolOp.Not) =>
              orOpaque(lowerUnaryBool(args, state)(arg => simplifyBoolExpr(SmtExpr.Not(arg))))
            // Substitution protects the arguments from binders in the
            // body. The body's own free names must also still denote
            // the values captured at the definition.
            case Some(BoolOp.Defined(params, body, captures)) =>
              if (!captures.forall { case (n, id) => state.bindingIds.get(n).contains(id) })
                opaqueValue(expr, None, SmtSort.BoolS, state)
              else if (forwardedFunction(params.toList, body).isDefined)
                // A direct alias neither duplicates arguments nor grows the
                // tree. Follow it in tail position without spending budget.
                inlineBody(params, body, args) match {
                  case Some(inlined) => lowerBoolValue(inlined, state)
                  case None          => opaqueValue(expr, None, SmtSort.BoolS, state)
                }
              else lowerBoolHelper(expr, inlineBody(params, body, args), state)
            case None =>
              // Give an unknown operand its symbol after expanding helpers,
              // so that check(n) = p(n) shares the symbol of a direct p(n).
              inlinedTopLevelAliasApp(fn, args, state) match {
                case Some(inlined) => lowerBoolValue(inlined, state)
                case None          => opaqueValue(expr, None, SmtSort.BoolS, state)
              }
          }
        case TypedExpr.Match(arg, branches, _) =>
          orOpaque(lowerFromMatches(arg, branches, state)(lowerBoolValue))
        case TypedExpr.Let(name, valueExpr, inExpr, rec, _) =>
          lowerWithLetBinding(name, valueExpr, inExpr, rec, state)(lowerBoolValue)
        case other =>
          orOpaque((boolLiteralValue(other).map(SmtExpr.BoolConst(_)), state))
      }
    }

    private def bindPatternNames(
        argExpr: TypedExpr[Declaration],
        pattern: Pattern[(PackageName, Identifier.Constructor), Type],
        state: SmtBranchState
    ): SmtBranchState = {
      // Var and Named bind the whole scrutinee. When the scrutinee applies
      // the constructor a struct pattern matches, as the tuple `(i, j)` a
      // tuple recur target matches does, the names of each part bind that
      // argument. Other names inside a struct or a union get no binding, so
      // a use of one gets a fresh symbol, not the outer binding it shadows.
      @annotation.tailrec
      def wholeNames(
          pat: Pattern[(PackageName, Identifier.Constructor), Type],
          acc: List[Bindable]
      ): List[Bindable] =
        pat match {
          case Pattern.Var(name)            => name :: acc
          case Pattern.Named(name, inner)   => wholeNames(inner, name :: acc)
          case Pattern.Annotation(inner, _) => wholeNames(inner, acc)
          case _                            => acc
        }

      def aliases(
          arg: TypedExpr[Declaration],
          pat: Pattern[(PackageName, Identifier.Constructor), Type]
      ): List[(NonEmptyList[Bindable], TypedExpr[Declaration])] = {
        val whole = NonEmptyList.fromList(wholeNames(pat, Nil)).map((_, arg))
        val parts =
          sameCtorParts(arg, pat).toList.flatten.flatMap {
            case (part, partArg) => aliases(partArg, part)
          }
        whole.toList ::: parts
      }

      // A pattern that binds a name twice is a source conversion error, so
      // this only shapes the checker's errors on such a program: a name
      // bound in two places would have two values, so it gets no binding.
      val groups = aliases(argExpr, pattern)
      val once =
        if (groups.lengthCompare(1) <= 0) groups
        else {
          val placed =
            groups
              .flatMap { case (names, _) => names.toList.distinct }
              .groupBy(identity)
          groups.flatMap { case (names, arg) =>
            NonEmptyList
              .fromList(names.filter(placed(_).lengthCompare(1) == 0))
              .map((_, arg))
          }
        }
      bindNameGroupsTo(once, pattern.names, state)
    }

    private def addPatternFactsAndBindings(
        argExpr: TypedExpr[Declaration],
        pattern: Pattern[(PackageName, Identifier.Constructor), Type],
        state: SmtBranchState
    ): SmtBranchState = {
      // the scrutinee is outside the scope of the names the pattern binds
      val (pat, state1) = lowerPatternCondition(argExpr, pattern, state)
      bindPatternNames(argExpr, pattern, addPathFactIfNonTrivial(pat, state1))
    }

    private def addGuardPathFact(
        guard: TypedExpr[Declaration],
        state: SmtBranchState
    ): SmtBranchState = {
      val (cond, state1) = lowerBoolValue(guard, state)
      addPathFactIfNonTrivial(cond, state1)
    }

    private def lowerBranchGuardCondition(
        guardNode: Option[TypedExpr.BranchGuard[Declaration]],
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) =
      guardNode match {
        case Some(TypedExpr.BoolGuard(guardExpr)) =>
          lowerBoolValue(guardExpr, state)
        case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
          // As for a branch, the pattern matches argExpr outside the scope
          // of the names it binds.
          val (pat, state1) = lowerPatternCondition(argExpr, pattern, state)
          val state2 = bindPatternNames(argExpr, pattern, state1)
          guardOpt match {
            case Some(innerGuard) =>
              val (guard, state3) = lowerBoolValue(innerGuard, state2)
              (simplifyBoolExpr(mkAnd(Vector(pat, guard))), state3)
            case None => (pat, state2)
          }
        case None =>
          (SmtExpr.BoolConst.True, state)
      }

    private def addBranchGuardFacts(
        guardNode: Option[TypedExpr.BranchGuard[Declaration]],
        state: SmtBranchState
    ): SmtBranchState =
      guardNode match {
        case Some(TypedExpr.BoolGuard(guardExpr)) =>
          addGuardPathFact(guardExpr, state)
        case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
          val state1 = addPatternFactsAndBindings(argExpr, pattern, state)
          guardOpt.fold(state1)(addGuardPathFact(_, state1))
        case None =>
          state
      }

    private def addPathFactIfNonTrivial(
        fact: SmtExpr.BoolExpr,
        state: SmtBranchState
    ): SmtBranchState = {
      // Split only required conjuncts. In particular, a negated And stays
      // intact: falling through does not tell us which operand failed.
      @annotation.tailrec
      def add(todo: List[SmtExpr.BoolExpr], st: SmtBranchState): SmtBranchState =
        todo match {
          case Nil                              => st
          case SmtExpr.BoolConst(true) :: rest => add(rest, st)
          case SmtExpr.And(args) :: rest        => add(args.toList ::: rest, st)
          case head :: rest                     => add(rest, st.addPathFact(head))
        }
      add(simplifyBoolExpr(fact) :: Nil, state)
    }

    private def lowerBranchHitCondition(
        argExpr: TypedExpr[Declaration],
        branch: TypedExpr.Branch[Declaration],
        state: SmtBranchState
    ): (SmtExpr.BoolExpr, SmtBranchState) = {
      // The pattern matches the scrutinee in the scope outside the branch,
      // and the guard sees the names the pattern binds.
      val (pat, state1) = lowerPatternCondition(argExpr, branch.pattern, state)
      val state2 = bindPatternNames(argExpr, branch.pattern, state1)
      val (guard, state3) = lowerBranchGuardCondition(branch.guardNode, state2)
      (simplifyBoolExpr(mkAnd(Vector(pat, guard))), state3)
    }

    // One conjunction of earlier misses per branch, and the state every
    // branch starts from.
    private case class FallthroughFacts(
        facts: NonEmptyList[SmtExpr.BoolExpr],
        start: SmtBranchState
    )

    // Lowering binds an outer name with no binding, such as one a struct
    // pattern bound, to a fresh symbol where it is first read. Lowering the
    // scrutinee does that before any branch, and its items are each lowered,
    // through the constructor applications that build it, so a branch
    // pattern that rebinds one of its names can't hide the read. A work list
    // keeps a long list literal off the stack.
    private def bindScrutineeReads(
        argExpr: TypedExpr[Declaration],
        state: SmtBranchState
    ): SmtBranchState = {
      @annotation.tailrec
      def loop(
          todo: List[TypedExpr[Declaration]],
          st: SmtBranchState
      ): SmtBranchState =
        todo match {
          case Nil           => st
          case expr :: rest =>
            if (isLowerableMatchScrutinee(expr.getType))
              loop(rest, lowerTerm(expr, st)._2)
            else
              constructorAppFromExpr(expr, Nil) match {
                case Some(app) => loop(app.args ::: rest, st)
                case None      => loop(rest, st)
              }
        }
      loop(argExpr :: Nil, state)
    }

    // An outer name a branch's scrutinee or guard reads has one value in
    // every branch, unless the branch binds the name. So the binding the
    // first read gives it is kept for the later branches and for the
    // branches themselves: otherwise each would read it as a fresh symbol
    // of its own, and an earlier branch's miss would say nothing about the
    // value a later branch reads. A fresh symbol says nothing about a value.
    private def matchFallthroughFacts(
        argExpr: TypedExpr[Declaration],
        branches: NonEmptyList[TypedExpr.Branch[Declaration]],
        initialState: SmtBranchState
    ): FallthroughFacts = {
      // Keep a flat, shared prefix. Building and simplifying a nested
      // and(previous, miss) at each step takes quadratic space and work,
      // and can overflow the stack on a long match of opaque patterns.
      val init = (Vector.empty[SmtExpr.BoolExpr], bindScrutineeReads(argExpr, initialState))
      val ((_, start), facts) = branches.mapAccumulate(init) {
        case ((prior, base), branch) =>
          val (hit, state1) = lowerBranchHitCondition(argExpr, branch, base)
          val next = hit match {
            case SmtExpr.BoolConst(true)  => Vector(SmtExpr.BoolConst.False)
            case SmtExpr.BoolConst(false) => prior
            case SmtExpr.Not(miss)        => prior :+ miss
            case other                    => prior :+ SmtExpr.Not(other)
          }
          // Keep reads of outer values and the domains of new Comparison
          // symbols. The branch's own bindings end here.
          val base1 = state1.restoreBindings(branch.allBindings, base)
          ((next, base1), mkAnd(prior))
      }
      FallthroughFacts(facts, start)
    }

    private def patternSubsumes(
        superPattern: TypedPattern,
        subPattern: TypedPattern,
        state: SmtBranchState
    ): Boolean =
      state.totalityCheck.difference(subPattern, superPattern).isEmpty

    private def alignSubsumedGuardExprAlternatives(
        guardExpr: TypedExpr[Declaration],
        superPattern: TypedPattern,
        subPattern: TypedPattern
    ): List[TypedExpr[Declaration]] = {
      val guardFree = guardExpr.freeVarsDup.toSet
      val superBoundNames = superPattern.names.toSet
      val guardBoundByPattern = guardFree.intersect(superBoundNames)
      NameMap
        .alignSubsumedPatternNames(superPattern, subPattern)
        .toList
        .flatMap(_.substitutionAlternatives(guardBoundByPattern))
        .flatMap { renames =>
          val substitutions =
            renames.iterator.filter { case (from, to) => to != from }.toMap

          if (substitutions.isEmpty) List(guardExpr)
          else TypedExpr.substituteAll(substitutions, guardExpr) :: Nil
        }
        .distinct
    }

    // An arm count past which subsumed-guard facts are not worth the
    // cartesian product of nested unions.
    private val maxUnionArms = 16

    // The union-free patterns `pattern` is a union of, in the order Bosatsu
    // tries them. A union binds names by its first arm that matches, and so
    // does a union nested in a struct or list item, so the arms of a product
    // come in order with the first part varying slowest. None when there
    // would be more than maxUnionArms, or when a list search (two or more
    // globs) would try positions before arms, which no such order describes.
    private def unionArms(pattern: TypedPattern): Option[List[TypedPattern]] = {
      def capped[A](arms: List[A]): Option[List[A]] =
        if (arms.lengthCompare(maxUnionArms) <= 0) Some(arms) else None

      // every choice of one arm per part, the first part varying slowest
      def product[A](parts: List[List[A]]): Option[List[List[A]]] =
        parts.foldRight(Option(List(List.empty[A]))) { (part, accOpt) =>
          accOpt.flatMap(acc => capped(part.flatMap(a => acc.map(a :: _))))
        }

      pattern match {
        case Pattern.Union(head, rest) =>
          (head :: rest.toList).traverse(unionArms).flatMap(arms => capped(arms.flatten))
        case Pattern.Named(name, inner) =>
          unionArms(inner).map(_.map(Pattern.Named(name, _)))
        case Pattern.Annotation(inner, tpe) =>
          unionArms(inner).map(_.map(Pattern.Annotation(_, tpe)))
        case Pattern.PositionalStruct(cons, params) =>
          params
            .traverse(unionArms)
            .flatMap(product)
            .map(_.map(Pattern.PositionalStruct(cons, _)))
        case Pattern.ListPat(parts) =>
          val globs = parts.count {
            case _: Pattern.ListPart.Glob => true
            case Pattern.ListPart.Item(_) => false
          }
          parts
            .traverse {
              case Pattern.ListPart.Item(item) =>
                unionArms(item).map(_.map(Pattern.ListPart.Item(_)))
              case glob: Pattern.ListPart.Glob =>
                Some(List(glob))
            }
            .flatMap { partArms =>
              if ((globs > 1) && partArms.exists(_.lengthCompare(1) > 0)) None
              else product(partArms).map(_.map(Pattern.ListPat(_)))
            }
        case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
            Pattern.StrPat(_) =>
          Some(pattern :: Nil)
      }
    }

    // The arms of `priorPattern` that can bind a value `currentPattern`
    // matches: each arm that overlaps it, up to the first arm that covers
    // it, since a value that arm matches never reaches a later one. Leaving
    // an arm out is sound only because the pattern algebra is exact here:
    // intersection is empty only for disjoint patterns, and difference only
    // when the arm covers the pattern, as patternSubsumes already assumes.
    private def candidateArms(
        priorPattern: TypedPattern,
        currentPattern: TypedPattern,
        state: SmtBranchState
    ): Option[NonEmptyList[TypedPattern]] =
      unionArms(priorPattern).flatMap { arms =>
        val (beforeCover, fromCover) =
          arms.span(arm => !patternSubsumes(arm, currentPattern, state))
        NonEmptyList.fromList(
          (beforeCover ::: fromCover.take(1)).filter(arm =>
            state.totalityCheck.intersection(arm, currentPattern).nonEmpty
          )
        )
      }

    // `name` has the same SMT binding in both states.
    private def sameBinding(
        name: Bindable,
        a: SmtBranchState,
        b: SmtBranchState
    ): Boolean =
      a.intBindings.get(name).exists(e => b.intBindings.get(name).contains(e)) ||
        a.boolBindings.get(name).exists(e => b.boolBindings.get(name).contains(e)) ||
        a.comparisonBindings
          .get(name)
          .exists(e => b.comparisonBindings.get(name).contains(e))

    // That the guard held, if `arm` bound its pattern's names: the guard with
    // those names renamed to the current pattern's names that bind the same
    // values, lowered in `state`. Whole-value aliases give several renames
    // that are all true at once. None when none can be aligned safely.
    private def subsumedArmGuardHeld(
        guardExpr: TypedExpr[Declaration],
        arm: TypedPattern,
        currentPattern: TypedPattern,
        state: SmtBranchState
    ): Option[(SmtExpr.BoolExpr, SmtBranchState)] = {
      // a name bound by a list search may be a different element in each
      // pattern, so it does not rename
      val searchBound = currentPattern.ambiguousBindings
      val (heldRev, state1) =
        alignSubsumedGuardExprAlternatives(guardExpr, arm, currentPattern)
          .foldLeft((List.empty[SmtExpr.BoolExpr], state)) {
            case ((held, st0), alignedGuardExpr) =>
              val guardFree = alignedGuardExpr.freeVarsDup.toSet
              // A List or function used in an opaque operand is in scope
              // just as an Int is, even though it has no SMT term itself.
              if (guardFree.forall(st0.bindingIds.contains) && !guardFree.exists(searchBound)) {
                val (cond, stNext) = lowerBoolValue(alignedGuardExpr, st0)
                (simplifyBoolExpr(cond) :: held, stNext)
              } else (held, st0)
          }
      NonEmptyList
        .fromList(heldRev.reverse.distinct)
        .map(held => (mkOr(held.toList.toVector), state1))
    }

    // The fact that an earlier branch's guard was false, when that branch's
    // pattern covers the current pattern. `outer` is the state before the
    // current pattern bound its names, where the earlier guard's outer names
    // have the values the guard read.
    // - A union binds names by the arm that matched first, so the fact is
    //   that the guard was false for one of the arms that can match here. If
    //   one of them gives no fact, there is none.
    // - A name the earlier arm binds by a list search does not rename.
    // - An outer name the guard reads must have its outer value here: the
    //   current pattern may rebind it only to the same value.
    private def subsumedGuardFact(
        guardExpr: TypedExpr[Declaration],
        priorPattern: TypedPattern,
        currentPattern: TypedPattern,
        outer: SmtBranchState,
        state: SmtBranchState
    ): Option[(SmtExpr.BoolExpr, SmtBranchState)] = {
      val guardNames = guardExpr.freeVarsDup.toSet
      val outerNames = guardNames -- priorPattern.names
      val outerKept =
        currentPattern.names.forall(n => !outerNames(n) || sameBinding(n, outer, state))
      val readsSearchBound = guardNames.exists(priorPattern.ambiguousBindings)
      if (!outerKept || readsSearchBound) None
      else
        candidateArms(priorPattern, currentPattern, state).flatMap { arms =>
          arms.toList
            .foldLeft(Option((List.empty[SmtExpr.BoolExpr], state))) {
              case (acc, arm) =>
                acc.flatMap { case (heldRev, st) =>
                  subsumedArmGuardHeld(guardExpr, arm, currentPattern, st).map {
                    case (held, st1) => (held :: heldRev, st1)
                  }
                }
            }
            .map { case (heldRev, st1) =>
              (SmtExpr.Not(mkAnd(heldRev.reverse.toVector)), st1)
            }
        }
    }

    // The SMT state on entry to each branch of `match argExpr` from `state`,
    // before the branch's guard: the pattern's facts and bindings, the names
    // `bindAliases` binds for the branch at that index, then that the earlier
    // branches missed. Same order and length as `branches`.
    private def matchBranchEntryStates(
        argExpr: TypedExpr[Declaration],
        branches: NonEmptyList[TypedExpr.Branch[Declaration]],
        state: SmtBranchState
    )(
        bindAliases: (Int, SmtBranchState) => SmtBranchState
    ): NonEmptyList[SmtBranchState] = {
      val analyzed = matchFallthroughFacts(argExpr, branches, state)
      val start = analyzed.start
      val noGuards = Vector.empty[(TypedPattern, TypedExpr[Declaration])]
      branches.zip(analyzed.facts).zipWithIndex.mapAccumulate(noGuards) {
        case (priorGuards, ((branch, fallthroughFact), idx)) =>
          val withPattern =
            bindAliases(
              idx,
              addPatternFactsAndBindings(argExpr, branch.pattern, start)
            )
          // Only earlier guards can give an additional fact. If their
          // pattern covers this one, falling through means the guard failed.
          val withSubsumed = priorGuards.foldLeft(withPattern) {
            case (st, (pat, guard)) =>
              if (patternSubsumes(pat, branch.pattern, st))
                subsumedGuardFact(guard, pat, branch.pattern, start, st)
                  .fold(st) { case (fact, st1) => addPathFactIfNonTrivial(fact, st1) }
              else st
          }
          val nextGuards = branch.guard match {
            case Some(guard) => priorGuards :+ (branch.pattern, guard)
            case None        => priorGuards
          }
          // Each hit was simplified before it joined the prefix.
          val entry = fallthroughFact match {
            case SmtExpr.BoolConst.True => withSubsumed
            case other                  => withSubsumed.addPathFact(other)
          }
          (nextGuards, entry)
      }._2
    }

    private def buildPathCondition(state: SmtBranchState): SmtExpr.BoolExpr =
      mkAnd(state.pathFacts)

    private def renderPathCondition(state: SmtBranchState): String =
      renderBoolForSolver(buildPathCondition(state))

    // One `(define-fun name () Sort value)` per line, as z3 printed its
    // models.
    private def renderModel(model: IntDecide.Model): String = {
      val ints = model.ints.iterator.map { case (name, value) =>
        SmtCommand.DefineFun(name, Vector.empty, SmtSort.IntS, SmtExpr.IntConst(value))
      }
      val bools = model.bools.iterator.map { case (name, value) =>
        SmtCommand.DefineFun(name, Vector.empty, SmtSort.BoolS, SmtExpr.BoolConst(value))
      }
      SExpr.renderAll((ints ++ bools).map(SmtToSExpr.command).toVector)
    }

    private def prove(
        goal: SmtExpr.BoolExpr,
        state: SmtBranchState
    ): ProofOutcome = {
      // Every symbol comes from freshSymbol, which declares it. One that
      // didn't would be a bug in the lowering, so it is reported before
      // what the decision procedure found.
      def failed(model: Option[IntDecide.Model], detail: Option[String]): ProofOutcome = {
        val undeclared =
          SmtScriptScope.undeclaredVars(goal +: state.pathFacts, state.declarations.keySet)
        if (undeclared.isEmpty) ProofOutcome.Failed(model, detail)
        else
          ProofOutcome.Failed(
            None,
            Some(
              s"internal SMT obligation uses undeclared variables: ${undeclared.toList.sorted.mkString(", ")}"
            )
          )
      }

      // A disjunction can imply a bound without identifying the arm taken.
      // Keep such facts whole: the goal must hold for every assignment of
      // the unknown operands consistent with the path.
      IntDecide.implies(goal, state.pathFacts, IntDecide.DefaultWorkLimit) match {
        case IntDecide.Result.Proved          => ProofOutcome.Proved
        case IntDecide.Result.Refuted(model)  => failed(Some(model), None)
        case IntDecide.Result.Unknown(reason) => failed(None, Some(reason.message))
      }
    }

    private def bindSymbolForType(
        name: Bindable,
        tpe: Type,
        state: SmtBranchState
    ): SmtBranchState =
      freshTerm(name, tpe, state)._2

    // The SMT state the body of a def starts from, and each parameter's
    // term in it, in the shape of `typedArgs`: one fresh symbol for each
    // Int, Int64, Bool or Comparison parameter, bound in order. Int and
    // Int64 both use IntTerm (see freshTerm).
    //
    // `enclosing` is the state at the place the def is written. The body
    // keeps its facts and bindings because:
    // - Values do not change, and the def exists only if control reached
    //   that place. So a fact that held there about a value the body
    //   captures holds every time the body runs, also when the def is
    //   called later or escapes as a value. A fact that holds only where
    //   the def is called is not among them.
    // - Facts are over symbols, not names, and a symbol is never reused:
    //   every symbol in `enclosing` was numbered below its freshId. So
    //   only the names the def rebinds, its own and its parameters', lose
    //   their bindings, and a fact about an outer value of the same name
    //   says nothing about the parameter's new symbol.
    private def defEntry(
        fnname: Bindable,
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
        enclosing: SmtBranchState
    ): (SmtBranchState, NonEmptyList[NonEmptyList[Option[LoweredTerm]]]) = {
      val rebound = fnname :: typedArgs.toList.flatMap(_.toList.map(_._1))
      typedArgs.mapAccumulate(enclosing.removeBindings(rebound)) { (state, group) =>
        group.mapAccumulate(state) { case (st, (name, tpe)) =>
          freshTerm(name, tpe, st).swap
        }
      }
    }

    def lowerDefBodyForTest(
        currentPackage: PackageName,
        fullTypeEnv: TypeEnv[Kind.Arg],
        lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])],
        name: Bindable
    ): Option[LoweredDefBody] =
      lets.reverseIterator
        .collectFirst { case (n, _, expr) if n == name => expr }
        .flatMap(collectArgGroupsAndBody)
        .map { case (typedArgs, body) =>
          val initial = SmtBranchState.forPackage(TotalityCheck(fullTypeEnv), currentPackage, lets)
          val state0 = defEntry(name, typedArgs, initial)._1
          val (term, state1) = lowerTerm(body, state0)

          LoweredDefBody(
            state0.intBindings,
            state0.boolBindings,
            state0.comparisonBindings,
            term,
            state1.pathFacts
          )
        }

    def leafPathFactsForTest(
        currentPackage: PackageName,
        fullTypeEnv: TypeEnv[Kind.Arg],
        lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])],
        name: Bindable
    ): Option[LeafPathFacts] =
      lets.reverseIterator
        .collectFirst { case (n, _, expr) if n == name => expr }
        .flatMap(collectArgGroupsAndBody)
        .map { case (typedArgs, body) =>
          val initial = SmtBranchState.forPackage(TotalityCheck(fullTypeEnv), currentPackage, lets)
          val state0 = defEntry(name, typedArgs, initial)._1

          // Mirrors how checkExpr threads the SMT state into a let's body and
          // a match branch's body. A work list keeps deep bodies off the stack.
          @annotation.tailrec
          def walk(
              todo: List[(TypedExpr[Declaration], SmtBranchState)],
              leaves: Map[BigInt, Vector[SmtExpr.BoolExpr]]
          ): Map[BigInt, Vector[SmtExpr.BoolExpr]] =
            todo match {
              case Nil                   => leaves
              case (expr, state) :: rest =>
                stripExprWrappers(expr) match {
                  case TypedExpr.Literal(Lit.Integer(leaf), _, _) =>
                    walk(rest, leaves.updated(BigInt(leaf), state.pathFacts))
                  case TypedExpr.Let(n, value, in, rec, _) if !rec.isRecursive =>
                    walk((in, bindLetName(n, value, state)) :: rest, leaves)
                  case TypedExpr.Match(arg, branches, _) =>
                    val entryStates =
                      matchBranchEntryStates(arg, branches, state)((_, st) => st)
                    val bodies =
                      branches.toList.zip(entryStates.toList).map {
                        case (branch, entry) =>
                          (branch.expr, addBranchGuardFacts(branch.guardNode, entry))
                      }
                    walk(bodies ::: rest, leaves)
                  case _ =>
                    walk(rest, leaves)
                }
            }

          LeafPathFacts(
            state0.intBindings,
            state0.boolBindings,
            state0.comparisonBindings,
            walk((body, state0) :: Nil, Map.empty)
          )
        }

    private def bindLetName(
        name: Bindable,
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): SmtBranchState = {
      val bound = bindNameGroupsTo((NonEmptyList.one(name), expr) :: Nil, name :: Nil, state)
      resolvedBoolOp(expr, state) match {
        case Some(op) => bound.copy(boolFunctions = bound.boolFunctions.updated(name, op))
        case _ => bound
      }
    }

    // Lower every expression before removing the outer bindings its group
    // shadows. All the names for a value get the same term, including when
    // it is an opaque symbol.
    private def bindNameGroupsTo(
        groups: List[(NonEmptyList[Bindable], TypedExpr[Declaration])],
        shadowed: List[Bindable],
        state: SmtBranchState
    ): SmtBranchState = {
      val (state1, lowered) = groups.mapAccumulate(state) { case (st, (names, expr)) =>
        val (term, st1) = lowerTerm(expr, st)
        (st1, (names, term))
      }
      val removed = groups.flatMap { case (names, _) => names.toList } ::: shadowed
      lowered.foldLeft(state1.removeBindings(removed)) {
        case (st, (names, term)) =>
          term.fold(st)(v => names.foldLeft(st)(_.withTermBinding(_, v)))
      }
    }

    // Every value of an SMT sort has a term, even when nothing is known
    // about it beyond its type.
    private def lowerTerm(
        expr: TypedExpr[Declaration],
        state: SmtBranchState
    ): (Option[LoweredTerm], SmtBranchState) = {
      val tpe = expr.getType
      if (isIntegerType(tpe)) {
        val (t, st) = lowerIntValue(expr, state)
        (Some(LoweredTerm.IntTerm(t)), st)
      } else if (isBoolType(tpe)) {
        val (t, st) = lowerBoolValue(expr, state)
        (Some(LoweredTerm.BoolTerm(t)), st)
      } else if (isComparisonType(tpe)) {
        val (t, st) = lowerComparisonValue(expr, state)
        (Some(LoweredTerm.ComparisonTerm(t)), st)
      } else (None, state)
    }

    // The symbol `name` has, or a fresh one bound to it, when `tpe` has SMT
    // terms.
    private def freshTerm(
        name: Bindable,
        tpe: Type,
        state: SmtBranchState
    ): (Option[LoweredTerm], SmtBranchState) =
      if (isIntegerType(tpe)) {
        val (t, st) = ensureIntLocal(name, tpe, state)
        (Some(LoweredTerm.IntTerm(t)), st)
      } else if (isBoolType(tpe)) {
        val (t, st) = ensureBoolLocal(name, state)
        (Some(LoweredTerm.BoolTerm(t)), st)
      } else if (isComparisonType(tpe)) {
        val (t, st) = ensureComparisonLocal(name, state)
        (Some(LoweredTerm.ComparisonTerm(t)), st)
      } else (None, state)

    @annotation.tailrec
    private def unwrapDeclExpr(
        decl: Declaration
    ): Declaration =
      decl match {
        case Declaration.Annotation(inner, _) => unwrapDeclExpr(inner)
        case Declaration.Parens(inner)        => unwrapDeclExpr(inner)
        case other                            => other
      }

    private def singletonCtorFromArgExpr(
        arg: TypedExpr[Declaration]
    ): Option[SingletonCtor] = {
      unwrapDeclExpr(arg.tag) match {
        case Declaration.ListDecl(ListLang.Cons(Nil)) =>
          Some(emptyListSingletonCtor)
        case _                                         =>
          stripExprWrappers(arg) match {
            case TypedExpr.Global(
                  pack,
                  cons: Identifier.Constructor,
                  _,
                  _
                ) =>
              Some(SingletonCtor(pack, cons))
            case _ =>
              None
          }
      }
    }

    @annotation.tailrec
    private def constructorAppFromExpr(
        expr: TypedExpr[Declaration],
        acc: List[TypedExpr[Declaration]]
    ): Option[ConstructorApp] =
      stripExprWrappers(expr) match {
        case TypedExpr.App(fn, args, _, _) =>
          constructorAppFromExpr(fn, args.toList ::: acc)
        case TypedExpr.Global(
              pack,
              cons: Identifier.Constructor,
              _,
              _
            ) =>
          Some(ConstructorApp(KnownCtor(pack, cons), acc))
        case _ =>
          None
      }

    private def constructorAppFromArgExpr(
        arg: TypedExpr[Declaration]
    ): Option[ConstructorApp] =
      unwrapDeclExpr(arg.tag) match {
        case Declaration.ListDecl(ListLang.Cons(Nil)) =>
          Some(ConstructorApp(emptyListKnownCtor, Nil))
        case _                                         =>
          constructorAppFromExpr(arg, Nil)
      }

    private case class ConstructorMeta(
        owner: DefinedType[Kind.Arg],
        ctor: ConstructorFn[Kind.Arg],
        index: Int
    )

    private def constructorMeta(
        typeEnv: TypeEnv[Kind.Arg],
        ctor: KnownCtor
    ): Option[ConstructorMeta] =
      typeEnv.getConstructor(ctor.pack, ctor.cons).flatMap { case (owner, cfn) =>
        owner.constructors.zipWithIndex.find(_._1.name == cfn.name).map {
          case (_, idx) =>
            ConstructorMeta(owner, cfn, idx)
        }
      }

    // Typed expressions keep type aliases as written (`type CbA = Cb`), so
    // comparisons of type constants must see through them. Returns a type
    // whose head is not an alias, or None if the alias can't be expanded
    // (under-applied, or a cycle, which source conversion already rejects);
    // callers treat None as unsafe.
    private def expandAliasHead(
        typeEnv: TypeEnv[Kind.Arg],
        t: Type
    ): Option[Type] = {
      @annotation.tailrec
      def loop(t: Type, expanding: Set[Type.Const]): Option[Type] =
        Type.unapplyAll(t) match {
          case (Type.TyConst(c), args) =>
            typeEnv.getTypeAlias(Type.TyConst(c)) match {
              case Some(alias) =>
                if (expanding(c)) None
                else
                  alias.expandWith(args) match {
                    case Some(t1) => loop(t1, expanding + c)
                    case None     => None
                  }
              case None => Some(t)
            }
          case _ => Some(t)
        }

      loop(t, Set.empty)
    }

    // Which type constants may have values that hand out values of a target
    // type: a target itself, with any type arguments, or a constant one of
    // whose constructors has a field with such a constant at an output
    // position. The name alone is not enough: an alias, or a type declared
    // after a target (`struct Wrap(t: T[Wrap])`), can hide it. A field that
    // only takes a target in (`struct Handler(h: T -> Int)`) doesn't count.
    // Function type constants carry no values of their own, and a constant's
    // type arguments are walked where it is used, by `occurrences`.
    //
    // What matters is target values the package being checked can read.
    // `typeEnv` has the package's own view of its types and imports, and
    // what its dependencies export, so it expands every alias inference
    // expands. A type the package can't name the constructors of is opaque
    // to it: one `typeEnv` doesn't define (a type a dependency keeps
    // private), and one `typeEnv` has without constructors (an opaque or
    // external type, or a dependency's type the package didn't import).
    // Target values come out of an opaque type only through function calls,
    // which require their own proof of descent. Like an opaque variable
    // it counts as not containing the target. Type arguments are walked as
    // usual, so `Lazy[T]` still contains `T`.
    //
    // The callback rule asks this at input positions instead, where a caller
    // hands values to a function `f` that may read the opaque type. That is
    // still safe. Where the opaque type instantiates a quantifier of `f`,
    // `f` is parametric in it, so it can only pass the value on at that
    // type, which the callbacks can't read either. Otherwise the type is in
    // the type `f` was declared with, which comes from the target's own
    // structure. Either it was declared before the target's type, so it can
    // hold a target value only through its type arguments, which are
    // walked, or it is a type argument of the target's type at a parameter
    // the type takes as input. Holding the target's type at those same
    // arguments makes it a recursive occurrence through that parameter,
    // which the covariance check on recursive types rejects
    // (`struct O(t: T[O])` when T's parameter is an input). External types
    // have no constructors and no covariance check: like their declared
    // variances, they are trusted, as foreign functions are.
    final class TargetContainment(
        typeEnv: TypeEnv[Kind.Arg],
        targetConsts: List[Type.Const]
    ) {
      import TargetContainment.{Occurrences, isOutput}

      private val cache = mutable.Map.empty[Type.Const, Boolean]

      private def paramVariance(c: Type.Const, idx: Int): Variance =
        typeEnv
          .getType(Type.TyConst(c))
          .flatMap(_.annotatedTypeParams.lift(idx))
          .fold(Variance.in)(_._2.variance)

      // The constants and free type variables in `t`, which is at polarity
      // `v`, at the positions whose polarity `at` accepts. Polarity flips at
      // function arguments and follows the declared variance of type
      // parameters, invariant when unknown. A phantom parameter (including
      // one declared on an external type) is trusted to hold no values.
      // Variables a `forall` or `exists` inside `t` binds are not free.
      def occurrences(
          t: Type,
          v: Variance,
          at: Variance => Boolean
      ): Occurrences = {
        // a type at a polarity, with the variables bound around it
        type Item = (Type, Variance, Set[Type.Var])

        @annotation.tailrec
        def loop(
            todo: List[Item],
            consts: List[Type.Const],
            vars: List[Type.Var],
            unknown: Boolean
        ): Occurrences =
          todo match {
            case Nil => Occurrences(consts, vars, unknown)
            case (t1, v1, bound) :: rest =>
              if (v1 == Variance.Phantom) loop(rest, consts, vars, unknown)
              else
                expandAliasHead(typeEnv, t1) match {
                  case None => loop(rest, consts, vars, true)
                  case Some(Type.ForAll(binders, in)) =>
                    val bound1 = bound ++ binders.iterator.map(_._1)
                    loop((in, v1, bound1) :: rest, consts, vars, unknown)
                  case Some(Type.Exists(binders, in)) =>
                    val bound1 = bound ++ binders.iterator.map(_._1)
                    loop((in, v1, bound1) :: rest, consts, vars, unknown)
                  case Some(Type.Fun(args, res)) =>
                    val argItems: List[Item] = args.toList.map((_, -v1, bound))
                    loop(
                      argItems ::: ((res, v1, bound) :: rest),
                      consts,
                      vars,
                      unknown
                    )
                  case Some(t2) =>
                    Type.unapplyAll(t2) match {
                      case (Type.TyConst(c), args) =>
                        val argItems: List[Item] =
                          args.zipWithIndex.map { case (arg, idx) =>
                            (arg, v1 * paramVariance(c, idx), bound)
                          }
                        loop(
                          argItems ::: rest,
                          if (at(v1)) c :: consts else consts,
                          vars,
                          unknown
                        )
                      case (Type.TyVar(tv), args) =>
                        val argItems: List[Item] =
                          args.map((_, Variance.in, bound))
                        loop(
                          argItems ::: rest,
                          consts,
                          if (at(v1) && !bound(tv)) tv :: vars else vars,
                          unknown
                        )
                      // $COVERAGE-OFF$ typechecked expressions have no
                      // metas left
                      case _ =>
                        // be conservative about anything unexpected
                        loop(rest, consts, vars, true)
                      // $COVERAGE-ON$
                    }
                }
          }

        loop((t, v, Set.empty[Type.Var]) :: Nil, Nil, Nil, false)
      }

      def mayContain(c: Type.Const): Boolean = {
        @annotation.tailrec
        def loop(
            todo: List[Type.Const],
            seen: Set[Type.Const]
        ): Boolean =
          todo match {
            case Nil => false
            case h :: tail =>
              if (targetConsts.contains(h)) true
              else if (seen(h)) loop(tail, seen)
              else {
                val tc = Type.TyConst(h)
                // the constants a value of `h` can hand out, or None if we
                // can't tell
                val deps: Option[List[Type.Const]] =
                  tc match {
                    case Type.FnType(_) => Some(Nil)
                    case _ =>
                      typeEnv.getType(tc) match {
                        case Some(dt) =>
                          val occs = dt.constructors.flatMap(_.args).map {
                            param =>
                              occurrences(param.tpe, Variance.co, isOutput)
                          }
                          // $COVERAGE-OFF$ source conversion rejects an alias
                          // that won't expand
                          if (occs.exists(_.unknown)) None
                          // $COVERAGE-ON$
                          else Some(occs.flatMap(_.consts))
                        case None =>
                          typeEnv.getTypeAlias(tc) match {
                            // $COVERAGE-OFF$ occurrences expands aliases
                            // before asking, so this is only a fallback
                            case Some(alias) =>
                              Some(alias.dependsOn.map(_.tpe))
                            // $COVERAGE-ON$
                            // opaque to the package; see above
                            case None => Some(Nil)
                          }
                      }
                  }
                deps match {
                  case Some(ds) => loop(ds ::: tail, seen + h)
                  case None     => true
                }
              }
          }

        cache.getOrElseUpdate(c, loop(c :: Nil, Set.empty))
      }
    }

    object TargetContainment {
      final case class Occurrences(
          consts: List[Type.Const],
          vars: List[Type.Var],
          unknown: Boolean
      )

      // where a value of the type is handed in: contravariant or invariant
      def isInput(v: Variance): Boolean =
        (v == Variance.Contravariant) || (v == Variance.Invariant)

      // where a value of the type can be read out: covariant or invariant
      def isOutput(v: Variance): Boolean =
        (v == Variance.Covariant) || (v == Variance.Invariant)
    }

    // The parametricity rule.
    //
    // A function `f: forall a. (A1, ..., An) -> R` can't make a value of
    // type `a`, so every `a` it hands out was handed to it. Call the type
    // of the call an exchange between the caller and f:
    //   - the caller supplies an `a` at each output position of an `Ai`
    //     (`List[a]`, a callback's result) and at each input position of
    //     `R` (an argument of a function f returns);
    //   - f supplies an `a` at each input position of an `Ai` (a callback's
    //     parameter) and at each output position of `R`.
    // If every `a` the caller supplies is a strict part of the recur target,
    // so is every `a` f supplies. The checker can see that only where the
    // caller supplies them inside an argument that is the target or a part
    // of it, at a content position of the parameter's type (see
    // `contentParam`): then those values are strict parts. Any other place
    // the caller supplies an `a` (a callback's result, a function in an
    // argument, an argument of the result) makes the rule not apply.
    //
    // The proof is the reducibility argument for System F: `f` is in the
    // interpretation of its type for every choice of candidate for `a`,
    // and the candidate chosen here is the set of strict parts of the
    // target, on which the def being checked terminates by induction. The
    // other quantified variables get the interpretation of what they were
    // instantiated with, which is why only the generic type is read and an
    // `a` under an application of a type variable is rejected: its variance
    // there is the instantiation's, which this walk doesn't look at.
    final case class ParamFlow(
        // how many arguments the function takes
        arity: Int,
        // positions of the arguments in which the caller supplies the
        // variable, and whether the parameter's type is the bare variable
        sources: List[(Int, Boolean)],
        // (argument position, binder position) of each callback binder
        // whose type is the bare variable
        sinks: List[(Int, Int)],
        // the result's type is the bare variable
        resultIsVar: Boolean
    )

    final class ParametricFlow(typeEnv: TypeEnv[Kind.Arg]) {
      import TargetContainment.isOutput

      private case class ContentParam(owner: Type.Const, index: Int)

      // A source occurs at a position where the caller supplies the variable.
      // It can supply parts there only if the path is through content.
      private case class Occ(
          source: Boolean,
          bad: Boolean,
          requiresContent: Set[ContentParam]
      ) {
        def +(that: Occ): Occ =
          Occ(source || that.source, bad || that.bad, requiresContent ++ that.requiresContent)
      }
      private val noOcc = Occ(false, false, Set.empty)
      private val badOcc = Occ(true, true, Set.empty)

      private val contentCache = mutable.Map.empty[ContentParam, Boolean]
      private val contentRequirementsCache =
        mutable.Map.empty[ContentParam, Option[Set[ContentParam]]]
      private val flowCache = mutable.Map.empty[Type, List[ParamFlow]]

      private def paramVariance(c: Type.Const, idx: Int): Variance =
        typeEnv
          .getType(Type.TyConst(c))
          .flatMap(_.annotatedTypeParams.lift(idx))
          .fold(Variance.in)(_._2.variance)

      // A parameter holds parts if all paths to its occurrences are through
      // content. Each field contributes the content parameters it depends on.
      //
      // The parameter of the core `Lazy` and of the core `Eval` is content
      // by what those types do, which their fields do not show. That holds
      // for the core declarations only. A type that just has one of the
      // names is read from its fields like any other.
      private def contentRequirements(key: ContentParam): Option[Set[ContentParam]] =
        contentRequirementsCache.getOrElseUpdate(
          key,
          if (RecursionTrustedTypes.trustsContent(key.owner, typeEnv))
            Option.when(key.index == 0)(Set.empty)
          else
            typeEnv.getType(Type.TyConst(key.owner)).flatMap { dt =>
              if (dt.constructors.isEmpty) None
              else
                dt.typeParams.lift(key.index).flatMap { param =>
                  val occ = dt.constructors.iterator
                    .flatMap(_.args.iterator)
                    .foldLeft(noOcc) { (acc, arg) =>
                      acc + walk(arg.tpe, param, Variance.co, Some(Nil))
                    }
                  Option.when(!occ.bad)(occ.requiresContent)
                }
            }
        )

      // The greatest fixed point of the content constraints. Revisiting a
      // node in a cycle is fine if every reachable node has valid fields.
      // Cache the whole successful walk. On failure only the root is known
      // to depend on the invalid node.
      private def isContent(root: ContentParam): Boolean = {
        @annotation.tailrec
        def loop(
            todo: List[ContentParam],
            seen: Set[ContentParam]
        ): Boolean =
          todo match {
            case Nil =>
              seen.foreach(contentCache.update(_, true))
              true
            case key :: rest if seen(key) =>
              loop(rest, seen)
            case key :: rest =>
              contentCache.get(key) match {
                case Some(false) => false
                case Some(true) => loop(rest, seen)
                case None =>
                  contentRequirements(key) match {
                    case Some(deps) =>
                      loop(deps.iterator.toList ::: rest, seen + key)
                    case None => false
                  }
              }
          }

        contentCache.get(root) match {
          case Some(known) => known
          case None        =>
            // a walk that succeeds caches every node it saw, root included
            val res = loop(root :: Nil, Set.empty)
            if (!res) contentCache.update(root, false)
            res
        }
      }

      // `path` holds the content requirements accumulated on a covariant
      // path. An arrow argument, a non-thunk result, or a non-covariant type
      // parameter removes that path. Only actual output occurrences create
      // dependencies, so phantom positions need no content information.
      private def walk(
          t: Type,
          a: Type.Var.Bound,
          v: Variance,
          path: Option[List[ContentParam]]
      ): Occ =
        if (v == Variance.Phantom) noOcc
        else if (!Type.freeBoundTyVars(t :: Nil).contains(a)) noOcc
        else
          expandAliasHead(typeEnv, t) match {
            case None => badOcc
            // A quantified field is not a content projection.
            case Some(Type.ForAll(_, in)) => walk(in, a, v, None)
            case Some(Type.Exists(_, in)) => walk(in, a, v, None)
            case Some(Type.Fun(args, res)) =>
              val thunk = args.tail.isEmpty && args.head.sameAs(Type.UnitType)
              args.foldLeft(walk(res, a, v, if (thunk) path else None)) {
                (acc, arg) => acc + walk(arg, a, -v, None)
              }
            case Some(t1) =>
              Type.unapplyAll(t1) match {
                case (Type.TyVar(b), Nil) =>
                  if (sameVar(b, a) && isOutput(v))
                    path.fold(badOcc)(deps => Occ(true, false, deps.toSet))
                  else noOcc
                case (Type.TyConst(c), targs) =>
                  targs.zipWithIndex.foldLeft(noOcc) {
                    case (acc, (targ, idx)) =>
                      val pv = paramVariance(c, idx)
                      val next =
                        if (pv == Variance.co) path.map(ContentParam(c, idx) :: _)
                        else None
                      acc + walk(targ, a, v * pv, next)
                  }
                case _ =>
                  // Under an application of a type variable, variance is
                  // determined by an instantiation this walk cannot see.
                  badOcc
              }
          }

      private def sameVar(left: Type.Var, right: Type.Var): Boolean =
        Order[Type.Var].eqv(left, right)

      private def isBare(t: Type, a: Type.Var.Bound): Boolean =
        expandAliasHead(typeEnv, t) match {
          case Some(Type.TyVar(b)) => sameVar(b, a)
          case _                   => false
        }

      private def flowFor(
          a: Type.Var.Bound,
          params: List[Type],
          res: Type
      ): Option[ParamFlow] =
        // in the result the roles flip: the caller supplies at inputs
        if (walk(res, a, Variance.contra, None).source) None
        else {
          val occs = params.map(walk(_, a, Variance.co, Some(Nil)))
          if (occs.exists(occ => occ.bad || !occ.requiresContent.forall(isContent)))
            None
          else {
            val sources =
              params.zip(occs).zipWithIndex.collect {
                case ((param, occ), idx) if occ.source =>
                  (idx, isBare(param, a))
              }
            val sinks =
              params.zipWithIndex.flatMap { case (param, idx) =>
                expandAliasHead(typeEnv, param) match {
                  case Some(Type.Fun(cbParams, _)) =>
                    cbParams.toList.zipWithIndex.collect {
                      case (cbParam, j) if isBare(cbParam, a) => (idx, j)
                    }
                  case _ => Nil
                }
              }
            val resultIsVar = isBare(res, a)
            // with no source f never has an `a` to hand out: nothing to say
            if (sources.isEmpty || (sinks.isEmpty && !resultIsVar)) None
            else Some(ParamFlow(params.length, sources, sinks, resultIsVar))
          }
        }

      // The flows of a function of type `sigma`, one for each of its own
      // quantified variables of kind Type the rule applies to. Only a
      // polymorphic function has any, and only for those is the type
      // looked up in the cache.
      def flowsOf(sigma: Type): List[ParamFlow] =
        sigma match {
          case Type.ForAll(binders, Type.Fun(params, res)) =>
            flowCache.getOrElseUpdate(
              sigma,
              binders.toList.flatMap { case (a, kind) =>
                // A variable of another kind is no value's type: it
                // occurs only applied, where walk gives up, so this test
                // only saves the walk.
                if (kind.isType) flowFor(a, params.toList, res) else None
              }
            )
          case _ => Nil
        }
    }

    // A flow read from a def's body rather than from its type, while the
    // body is checked.
    //
    // For a top-level `def g(p0, ..., pn)`, a source parameter `s` and a
    // callback parameter `fn` have a flow when every value `fn` is applied
    // to is `s` or a part of `s`. Then a call `g(.., e, .., x -> body, ..)`
    // hands the lambda only parts of `e`, exactly what the type says for a
    // `g` polymorphic in the element (see ParamFlow), and the call is
    // checked with the same rule.
    //
    // That holds when, in the body of g:
    //   1. the name `fn` is never rebound, and is used only as the function
    //      of a call, or as the argument at fn's own position of a call of
    //      g itself (see flowSummaryFor). So the function the caller
    //      passed is applied only by those calls: it is not stored, returned
    //      or handed to anything else;
    //   2. at every call `fn(a0, ..)`, the argument at a binder's position
    //      is `s` or a part of `s`, in the frame g carries for `s` (see
    //      FlowSource). The frame starts with `s` equal to its target and
    //      is updated by every binder like any frame;
    //   3. at every call of g itself, the argument at s's position is `s` or
    //      a part of `s`.
    // By induction on the depth of the calls of g running when the function
    // is applied: a call in this body applies it to a part of this s (2);
    // a call of g from this body applies it to parts of its own s, which is
    // a part of this one (3).
    //
    // This is a property of every step g takes, so it does not depend on g
    // terminating, and g's own check is unchanged.
    //
    // The records are mutable for the reason TrackedCalls is: the check of
    // a body does not return what it saw. One summary is made for one
    // check of one top-level def (see checkTopLevelLet), reached through
    // that def's flow sources, and read when the check ends.
    final class FlowSummary(
        val defname: Bindable,
        // g calls itself: then g's name in its body is g
        val recursive: Boolean,
        val arity: Int,
        // the callback parameters (1) holds for, and their positions
        val callbacks: Map[Bindable, Int]
    ) {
      // (source, callback, binder) positions seen at a call of the
      // callback: true when every argument so far was a strict part
      private val strictPart = mutable.Map.empty[(Int, Int, Int), Boolean]
      private val failed = mutable.Set.empty[(Int, Int, Int)]
      private val failedSources = mutable.Set.empty[Int]

      def callbackArg(
          source: Int,
          callback: Int,
          binder: Int,
          rel: ArgLexOrder
      ): Unit = {
        val key = (source, callback, binder)
        rel match {
          case Smaller =>
            if (!strictPart.contains(key)) strictPart.update(key, true)
          case Equal   => strictPart.update(key, false)
          case Other   => failed += key
        }
      }

      def selfCallSource(source: Int, rel: ArgLexOrder): Unit =
        rel match {
          case Other           => failedSources += source
          case Smaller | Equal => ()
        }

      // What has been recorded, to put back (see the check of a local def)
      def snapshot: FlowSummary.Recorded =
        FlowSummary.Recorded(
          strictPart.toMap,
          failed.toSet,
          failedSources.toSet
        )

      def restore(rec: FlowSummary.Recorded): Unit = {
        strictPart.clear()
        strictPart ++= rec.strictPart
        failed.clear()
        failed ++= rec.failed
        failedSources.clear()
        failedSources ++= rec.failedSources
      }

      // One flow for each binder. A source the callback may be applied to
      // itself is like a parameter whose type is the bare variable: the
      // argument there must be a strict part of the target.
      def flows: List[ParamFlow] =
        strictPart.iterator.collect {
          case (key @ (source, callback, binder), strict)
              if !failed(key) && !failedSources(source) =>
            ParamFlow(
              arity,
              (source, !strict) :: Nil,
              (callback, binder) :: Nil,
              false
            )
        }.toList
    }

    object FlowSummary {
      final case class Recorded(
          strictPart: Map[(Int, Int, Int), Boolean],
          failed: Set[(Int, Int, Int)],
          failedSources: Set[Int]
      )
    }

    // Which fields may hold target values, in order, and the variables
    // whose actual instantiations matter.
    private final case class RankFields(
        mayHold: List[Boolean],
        dangerous: Set[Type.Var]
    )

    // The constructor-rank rule: in a branch where the target is known to be
    // constructor C, `D(e1, ..., en)` with D declared before C in the same
    // type is smaller than the target when every ei whose field may hold
    // target values is itself smaller. That is the recursive path ordering,
    // with constructors ordered by declaration, on values with the positions
    // the def can't read erased (see below): every target value the def can
    // read from the new value is a strict part of the current one, so the
    // order is well-founded.
    //
    // A field may hold target values the def can read when a type that may
    // contain them occurs at an output position of the field's type, at the
    // type arguments `classifyExprAt` gives. That counts the target's type with
    // any type arguments: through polymorphic recursion, or a constructor
    // with a field of fixed type (`E(z: T[Int])`), a `T[List[Int]]` value
    // can hold a `T[Int]`. It counts a type that can hand out the target
    // (`struct Wrap(w: T[Wrap])`), and `() -> T` or `(T -> Int) -> Int`. It
    // does not count `T -> Int`, which only takes one in. Other constants
    // the field's declared type names were declared before the target's type
    // or in a dependency of its package, so they can't contain it.
    //
    // A type variable is opaque to the def, but a function packed with the
    // value may know its actual type. This applies to the def's variables
    // as well as constructor existentials. In T[a] with constructors
    // More[b](x: a, fn: a -> T[b]) and Seed(id: forall z. z -> z), starting
    // at t = Seed(id), a polymorphic call on More(t, id) changes a to T[a].
    // Then fn(x) is t again. The rank check must require a smaller x even
    // though the next call reads it at the abstract type a.
    //
    // With `D[b](x: b, f: (b, T -> Int) -> Int)` and x := the target,
    // `f(x, y -> bad(y))` hands the target to a callback whose binder is
    // smaller. The callback may be hidden in a named type
    // (`fs: Box[b, T]`, with `Box[a, r](h: (a, r -> Int) -> Int)`). So a
    // variable is dangerous when a field that takes it as input outputs
    // a target-containing type, or a dangerous variable, anywhere. That
    // is a least fixed point. A field needs a smaller value under the same
    // condition. `k: b -> Int` outputs neither, so `Step[b](x: b,
    // k: b -> Int)` keeps x opaque. This conservatively includes results
    // the checker doesn't read, such as a non-thunk returning a wrapper.
    //
    // Existentials are matched by name in the instantiated field types,
    // where `occurrences` skips variables a `forall` or `exists` in the
    // field binds. `ConstructorFn.openAt` names them apart from the type
    // arguments, so they don't merge with the def's type variables or an
    // enclosing constructor's existentials.
    private def rankFieldsMayHoldTarget(
        containment: TargetContainment,
        fieldTypes: List[Type]
    ): RankFields = {
      import TargetContainment.{isInput, isOutput}

      // what one field can do with target values and type variables
      final case class FieldFacts(
          outputsTarget: Boolean,
          outputVars: List[Type.Var],
          consumed: Set[Type.Var]
      )

      val fields: List[FieldFacts] =
        fieldTypes.map { fieldType =>
          val out = containment.occurrences(fieldType, Variance.co, isOutput)
          val in = containment.occurrences(fieldType, Variance.co, isInput)
          FieldFacts(
            out.unknown || out.consts.exists(containment.mayContain),
            out.vars,
            in.vars.toSet
          )
        }

      def handsOut(field: FieldFacts, dangerous: Set[Type.Var]): Boolean =
        field.outputsTarget || field.outputVars.exists(dangerous)

      // grows by at least one variable per step, so it stops
      @annotation.tailrec
      def dangerousFrom(dangerous: Set[Type.Var]): Set[Type.Var] = {
        val next =
          fields.foldLeft(dangerous) { (acc, field) =>
            if (handsOut(field, dangerous)) acc ++ field.consumed else acc
          }
        if (next.size == dangerous.size) dangerous else dangerousFrom(next)
      }

      val dangerous = dangerousFrom(Set.empty)
      RankFields(fields.map(handsOut(_, dangerous)), dangerous)
    }

    // `argType` is the type `arg`'s fields are read at; see classifyExprAt.
    // When it isn't an application of the owner type (a field type whose
    // head is a type variable or an `exists`, or a parameter declared with
    // `exists`), `arg`'s own type is used.
    private def classifyConstructorRankArg(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        currentCtor: KnownCtor,
        arg: TypedExpr[Declaration],
        argType: Type
    ): Eval[ArgLexOrder] = {
      val types = inrec.inRec.types
      // A `forall` is stripped: a let-generalized `n = None` has type
      // `forall a. Option[a]`, and by parametricity a value of that type
      // holds nothing at the positions of `a`, which then count as type
      // variables, which TargetContainment treats as opaque.
      def typeArgsOf(
          owner: DefinedType[Kind.Arg],
          t: Type
      ): Option[List[Type]] =
        expandAliasHead(types.typeEnv, Type.liftUniversals(t)._2)
          .flatMap(owner.extractTypeArgs)
      val maybeSmaller =
        for {
          argCtorApp <- constructorAppFromArgExpr(arg)
          currentMeta <- constructorMeta(types.typeEnv, currentCtor)
          nextMeta <- constructorMeta(types.typeEnv, argCtorApp.ctor)
          if currentMeta.owner.toTypeConst == nextMeta.owner.toTypeConst
          targetArgs <- typeArgsOf(currentMeta.owner, argType)
            .orElse(typeArgsOf(currentMeta.owner, arg.getType))
          if nextMeta.index < currentMeta.index
          paramSub = nextMeta.owner.typeParams.iterator
            .zip(targetArgs.iterator)
            .map { case (param, arg) => (param: Type.Var) -> arg }
            .toMap
          // targetArgs may name an enclosing constructor's existentials, so
          // this constructor's own are renamed apart: otherwise the two
          // would merge and the verdict would depend on their names
          (_, fieldTypes) = ConstructorFn.openAt(
            nextMeta.ctor,
            paramSub,
            targetArgs
          )
          if fieldTypes.lengthCompare(argCtorApp.args.length) == 0
          rankFields = rankFieldsMayHoldTarget(
            types.containment(currentMeta.owner.toTypeConst :: Nil),
            fieldTypes
          )
          // A field that may hold target values needs a smaller value. The
          // value is read at the field's type: that is how whatever reads
          // this constructor reads its fields. A function packed with it
          // can read a dangerous variable at the type it was packed at,
          // so then the payload is read at its own type. This loses the
          // opacity of other variables in the same field too.
        } yield {
          val fields = rankFields.mayHold.zip(fieldTypes).zip(argCtorApp.args)
          Foldable[List].foldRight(fields, Eval.now[ArgLexOrder](Smaller)) {
            case (((false, _), _), rest) => rest
            case (((true, fieldType), fieldArg), rest) =>
              val payloadType =
                if (Type.freeTyVars(fieldType :: Nil).exists(rankFields.dangerous))
                  fieldArg.getType
                else fieldType
              classifyExprAt(inrec, target, proof, fieldArg, payloadType).flatMap {
                case Smaller => rest
                case _ => Eval.now(Other)
              }
          }
        }

      maybeSmaller.getOrElse(Eval.now(Other))
    }

    private def isCanonicalUnitLiteral(
        expr: TypedExpr[Declaration]
    ): Boolean =
      unwrapDeclExpr(expr.tag) match {
        case Declaration.TupleCons(Nil) => true
        case _                          =>
          stripExprWrappers(expr) match {
            case TypedExpr.Global(
                  PackageName.PredefName,
                  cons: Identifier.Constructor,
                  _,
                  _
                ) =>
              cons == unitCtorName
            case _ =>
              false
          }
      }

    private def oneArgApp(
        expr: TypedExpr[Declaration]
    ): Option[(TypedExpr[Declaration], TypedExpr[Declaration])] =
      stripExprWrappers(expr) match {
        case TypedExpr.App(fn, args, _, _) if args.tail.isEmpty =>
          Some((fn, args.head))
        case _ =>
          None
      }

    private def hasUnitArgFunction(
        fnExpr: TypedExpr[Declaration]
    ): Boolean =
      fnExpr.getType match {
        case Type.Fun(args, _) =>
          args.tail.isEmpty &&
          args.head.sameAs(Type.UnitType)
        case _ =>
          false
      }

    // The induction hypothesis of a field X -> T is available at every X
    // for a closed domain independent of T. Other type names in a field
    // were declared before T, so only T itself can mention it here. Read
    // the declaration, never the call type: a field forall a. a -> a could
    // be called at T and hand the parent straight back.
    //
    // For a bare variable, use only an input packed alongside the function.
    // This includes a constructor existential (which can hide T itself)
    // and a type parameter (which polymorphic recursion can change). Only
    // matches on the target itself add roles, so every Input is from that
    // same constructor, even across two matches. See FunctionFieldProjection
    // in lean_proofs and the rank rule above.
    private def fieldRoles(
        typeEnv: TypeEnv[Kind.Arg],
        ctor: KnownCtor
    ): List[Option[FieldRole]] =
      typeEnv.getConstructor(ctor.pack, ctor.cons).fold(List.empty[Option[FieldRole]]) {
        case (owner, fn) =>
          val roles = fn.args.map { param =>
            expandAliasHead(typeEnv, param.tpe).flatMap {
              case Type.TyVar(v) => Some(FieldRole.Input(v))
              case Type.Fun(args, res)
                  if args.tail.isEmpty &&
                    expandAliasHead(typeEnv, res).flatMap(owner.extractTypeArgs).nonEmpty =>
                expandAliasHead(typeEnv, args.head).flatMap {
                  case Type.TyVar(v) => Some(FieldRole.Paired(v))
                  case dom =>
                    Option.when(
                      Type.freeTyVars(dom :: Nil).isEmpty &&
                      !Type.allConsts(dom :: Nil).contains(owner.toTypeTyConst)
                    )(FieldRole.Fixed)
                }
              case _ => None
            }
          }
          val hasFunction = roles.exists {
            case Some(FieldRole.Fixed | FieldRole.Paired(_)) => true
            case _ => false
          }
          if (hasFunction) roles
          else Nil
      }

    private def projectsField(
        proof: TargetProof,
        fn: TypedExpr[Declaration],
        input: TypedExpr[Declaration]
    ): Boolean =
      if (proof.fields.isEmpty) false
      else localNameOf(fn).flatMap(proof.fields.get) match {
        case Some(FieldRole.Fixed) => true
        case Some(FieldRole.Paired(v)) =>
          localNameOf(input).flatMap(proof.fields.get) match {
            case Some(FieldRole.Input(w)) => v === w
            case _ => false
          }
        case _ => false
      }

    private def classifyFunctionField(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        arg: TypedExpr[Declaration]
    ): Eval[ArgLexOrder] =
      oneArgApp(arg) match {
        case Some((fn, input)) if projectsField(proof, fn, input) =>
          Eval.now(Smaller)
        // Canonical thunk forcing also works on nested fields, wrappers
        // and parts learned through the callback rules.
        case Some((fnExpr, unitArg))
            if isCanonicalUnitLiteral(unitArg) && hasUnitArgFunction(fnExpr) =>
          classifyExprAt(inrec, target, proof, fnExpr, fnExpr.getType).map {
            case Other => Other
            case Smaller | Equal => Smaller
          }
        case _ => Eval.now(Other)
      }

    // The flows of the call `fn(args)` (see ParamFlow), when `fn` names a
    // function that is not a def being checked: such a call is a recursive
    // call, and what is known of its results is what is being proved.
    //
    // `inDef` is the def the call is in, or a def around that one: they
    // are in the same top-level let. `beingChecked` is whether a name of
    // this package is a def whose check is not finished.
    private def parametricFlows(
        inDef: InDef,
        beingChecked: Bindable => Boolean,
        fn: TypedExpr[Declaration],
        argCount: Int
    ): List[ParamFlow] = {
      val types = inDef.types
      val fn1 = stripExprWrappers(fn)
      val flows =
        // The name is read the way argsOnDefName reads it to find a
        // recursive call, so the two can't disagree. A constructor, or a
        // value of another package, has no such name: neither is a def
        // being checked, whatever it is called.
        if (
          localOrLocalPackageGlobalNameOf(types.pack, fn1).exists(beingChecked)
        ) Nil
        else
          fn1 match {
            case TypedExpr.Local(_, tpe, _)         =>
              types.parametric.flowsOf(tpe)
            case TypedExpr.Global(pack, nm, tpe, _) =>
              // A top-level def of this package checked before this one
              // also has the flows read from its body. Only those are in
              // packageFlows.
              val fromBody =
                nm match {
                  case b: Bindable =>
                    inDef.packageFlows.getOrElse((pack, b), Nil)
                  case _           => Nil
                }
              types.parametric.flowsOf(tpe) ::: fromBody
            case _                                  => Nil
          }
      flows.filter(_.arity == argCount)
    }

    // Every argument in which the caller supplies the flow's variable is the
    // target or a part of it, and the values at the variable are strict
    // parts: the argument is smaller, or it is the target and the variable
    // is under a constructor in the parameter's type.
    private def flowHolds(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        flow: ParamFlow,
        args: NonEmptyList[TypedExpr[Declaration]]
    ): Eval[Boolean] =
      Foldable[List].foldRight(flow.sources, Eval.now(true)) {
        case ((idx, bare), rest) =>
          args.get(idx.toLong) match {
            case Some(arg) =>
              classifyExprAt(inrec, target, proof, arg, arg.getType).flatMap {
                case Smaller => rest
                case Equal if !bare => rest
                case _ => Eval.now(false)
              }
            case None => Eval.now(false)
          }
      }

    // `f(args)` with `f: forall a. (...) -> a`: the result is one of the
    // `a` values the caller supplied.
    private def classifyParametricResult(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        arg: TypedExpr[Declaration]
    ): Eval[ArgLexOrder] =
      stripExprWrappers(arg) match {
        case TypedExpr.App(fn, args, _, _) =>
          val flows =
            parametricFlows(
              inrec.inRec,
              nm => inrec.inRec.defNamesContain(nm) || proof.innerDefs(nm),
              fn,
              args.length
            )
          Foldable[List].foldRight(flows, Eval.now[ArgLexOrder](Other)) {
            case (flow, rest) =>
              if (flow.resultIsVar)
                flowHolds(inrec, target, proof, flow, args).flatMap {
                  case true => Eval.now(Smaller)
                  case false => rest
                }
              else rest
          }
        case _ => Eval.now(Other)
      }

    private def immediateRelation(
        proof: TargetProof,
        arg: TypedExpr[Declaration]
    ): Option[ArgLexOrder] =
      localNameOf(arg)
        .flatMap(proof.relationOf)
        .map {
          case ProvenRel.Equal => Equal
          case ProvenRel.Smaller => Smaller
        }
        .orElse {
          proof.singletonCtorIfEqual.collect {
            case ctor if singletonCtorFromArgExpr(arg).contains(ctor) => Equal
          }
        }
        .orElse {
          stripExprWrappers(arg) match {
            case TypedExpr.App(_, _, _, _) => None
            case _ if proof.currentCtorIfEqual.nonEmpty => None
            case _ => Some(Other)
          }
        }

    private def classifyExpr(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        arg: TypedExpr[Declaration]
    ): ArgLexOrder =
      immediateRelation(proof, arg).getOrElse {
        classifyProjection(inrec, target, proof, arg, arg.getType).value
      }

    // The constructor-rank rule reads a constructor application's fields at
    // `argType`, the type whatever later matches on the value reads it at:
    //   - the recursive call's own argument: the target's declared type (see
    //     classifyStructuralArg);
    //   - a payload in a constructor's field: that field's type, as the
    //     enclosing value is read. So `D(E(t))` with `D(y: T[T[Int]])` reads
    //     `E(t)` as a `T[T[Int]]`, whose field holds a `T[Int]`. If the
    //     field's type has a dangerous variable, the payload's own type
    //     instead: with `K[b](x: T[b], f: (b, T[w] -> Int) -> Int)`, `f` reads
    //     `x`'s contents at the type `b` was packed at;
    //   - a let-bound value or a match scrutinee: its own type, which is how
    //     the current call reads it. That is conservative when the value is
    //     then passed to the recursive call under polymorphic recursion
    //     (`u = E(t); g(u)` with `def g(t: T[a])`), which would read it at
    //     the declared type.
    private def classifyExprAt(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        arg: TypedExpr[Declaration],
        argType: Type
    ): Eval[ArgLexOrder] =
      immediateRelation(proof, arg) match {
        case Some(rel) => Eval.now(rel)
        case None => classifyProjection(inrec, target, proof, arg, argType)
      }

    private def classifyProjection(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        arg: TypedExpr[Declaration],
        argType: Type
    ): Eval[ArgLexOrder] =
      // A projection can lead back to expression classification. Trampoline
      // projections and leave the direct name lookup on the immediate path.
      Eval.defer {
        classifyFunctionField(inrec, target, proof, arg).flatMap {
          case Other =>
            classifyParametricResult(inrec, target, proof, arg).flatMap {
              case Other =>
                proof.currentCtorIfEqual match {
                  case Some(ctor) =>
                    classifyConstructorRankArg(inrec, target, proof, ctor, arg, argType)
                  case None => Eval.now(Other)
                }
              case known => Eval.now(known)
            }
          case known => Eval.now(known)
        }
      }

    // `name = expr`: expr is classified in the outer scope, then `name` loses
    // what was known about the name it shadows.
    private def extendProofWithExpr(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        name: Bindable,
        expr: TypedExpr[Declaration]
    ): TargetProof = {
      val inner = proof.without(name :: Nil)
      classifyExpr(inrec, target, proof, expr) match {
        case Equal   => inner.withFact(name, ProvenRel.Equal)
        case Smaller =>
          val smaller = inner.withFact(name, ProvenRel.Smaller)
          if (proof.fields.isEmpty) smaller
          else localNameOf(expr).flatMap(proof.fields.get) match {
            case Some(role) => smaller.copy(fields = smaller.fields.updated(name, role))
            case None       => smaller
          }
        case Other   => inner
      }
    }

    // `match scrutinee: case pattern`: the scrutinee is classified in the
    // outer scope, then the pattern's names lose what was known about the
    // names they shadow.
    private def extendProofWithPattern(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        scrutinee: TypedExpr[Declaration],
        pattern: TypedPattern
    ): TargetProof = {
      val inner = proof.without(pattern.names)
      classifyExpr(inrec, target, proof, scrutinee) match {
        case Equal =>
          val knownCtor = knownCtorFromTypedPart(pattern)
          // A package flow describes parts of an arbitrary caller's target,
          // which may have a different type from the helper's parameter.
          val bound = inrec match {
            case _: FlowSource => inner
            case _: InDefRecurred => inrec.inRec.types.bindFields(inner, pattern)
          }
          bound
            .withFacts(wholeValueAliases(pattern), ProvenRel.Equal)
            .withFacts(pattern.substructures, ProvenRel.Smaller)
            .copy(
              singletonCtorIfEqual = knownCtor.fold(proof.singletonCtorIfEqual)(_ =>
                singletonCtorFromTypedPart(pattern)
              ),
              currentCtorIfEqual = knownCtor.orElse(proof.currentCtorIfEqual)
            )
        case Smaller =>
          inner
            .withFacts(wholeValueAliases(pattern), ProvenRel.Smaller)
            .withFacts(pattern.substructures, ProvenRel.Smaller)
        case Other   =>
          inner
      }
    }

    // The recursive call's own argument is read at the target's declared
    // type, not its own: the next call runs the same code, which reads a
    // field whose type is a type variable of the def as that variable,
    // whatever polymorphic recursion instantiates it with. Payloads nested
    // inside it are read at their fields' types (see classifyExprAt).
    private def classifyStructuralArg(
        inrec: TargetScope,
        target: RecurTargetItem,
        proof: TargetProof,
        arg: TypedExpr[Declaration]
    ): LexStep =
      LexStep(
        immediateRelation(proof, arg).getOrElse {
          classifyProjection(inrec, target, proof, arg, target.tpe).value
        },
        None,
        None
      )

    private def intObligationError(
        fnname: Bindable,
        target: RecurTargetItem,
        obligation: SmtExpr.BoolExpr,
        state: SmtBranchState,
        proof: ProofOutcome,
        region: Region
    ): RecursionCheck.Error = {
      val (model, detail) =
        proof match {
          case ProofOutcome.Proved => (None, None)
          case ProofOutcome.Failed(m, d) => (m.map(renderModel), d)
        }
      RecursionCheck.IntRecursionObligationFailed(
        fnname,
        target.paramName,
        renderBoolForSolver(obligation),
        renderPathCondition(state),
        model,
        detail,
        region
      )
    }

    private def lowerAsIntOrFail(
        fnname: Bindable,
        target: RecurTargetItem,
        arg: TypedExpr[Declaration],
        state: SmtBranchState,
        region: Region
    ): (Option[SmtExpr.IntExpr], SmtBranchState, Option[RecursionCheck.Error]) = {
      val (argOpt, state1) = lowerIntExpr(arg, state)
      // A guard can have constrained an otherwise opaque argument.
      // Keep the unsupported-argument diagnostic if we know nothing about it.
      argOpt.orElse {
        state1.opaqueSymbols
          .get(opaqueKey(arg, None, SmtSort.IntS, state1))
          .map(SmtExpr.Var[SmtSort.IntSort](_))
      } match {
        case Some(intExpr) =>
          (Some(intExpr), state1, None)
        case None          =>
          val targetRepr = target.paramName.sourceCodeRepr
          val hint =
            s"hint: rewrite recursive argument using canonical Int operations, e.g. $targetRepr.sub(1) or $targetRepr.add(-1)"
          val detail =
            Some(
              s"unable to lower recursive argument ${arg.reprString} to SMT Int expression; $hint"
            )
          (
            None,
            state1,
            Some(
              RecursionCheck.IntRecursionObligationFailed(
                fnname,
                target.paramName,
                "lower recursive Int argument",
                renderPathCondition(state1),
                None,
                detail,
                region
              )
            )
          )
      }
    }

    // An Int target decreases when the argument is closer to zero than the
    // target is: `|arg| < |curr|`. That order is well founded, since an
    // absolute value is a natural number.
    //
    // Two goals show it. The first is `arg >= 0` and `arg < curr`, which
    // gives `|arg| == arg < curr == |curr|`. It is what counting down to zero
    // needs, each half is a single comparison that the decision procedure's
    // fast paths prove, and a half of it is what is reported when a step
    // fails (see `notCloserError`). The second, tried only when the first is
    // not proved, is `|arg| < |curr|` itself, which is what a step toward
    // zero from below needs, such as `mod_Int(a, b)` for a `b` of either
    // sign.
    //
    // Calls of one def may be shown smaller in different ways: both are
    // steps down in the same order. An Equal step, `arg == curr`, leaves the
    // absolute value as it is, as the lexicographic order over several
    // targets needs.
    //
    // currInt is the target's value at the def's entry, not whatever its name is
    // bound to at the call, which a let or pattern may have rebound.
    private def classifyIntArg(
        fnname: Bindable,
        target: RecurTargetItem,
        currInt: SmtExpr.IntExpr,
        arg: TypedExpr[Declaration],
        state: SmtBranchState,
        region: Region
    ): (LexStep, SmtBranchState) = {
      val (argOpt, state1, lowerErr) =
        lowerAsIntOrFail(fnname, target, arg, state, region)
      lowerErr match {
        case Some(err) =>
          (LexStep(Other, Some(err), None), state1)
        case None      =>
          val argInt = argOpt.get
          val zero = SmtExpr.IntConst(BigInt(0))
          val nonNegGoal = SmtExpr.Gte(argInt, zero)
          val lessGoal = SmtExpr.Lt(argInt, currInt)
          // `|arg| < |curr|` without an `ite`: curr is positive and arg is
          // strictly between -curr and curr, or curr is negative and arg is
          // strictly between curr and -curr. (Nothing is closer to zero than
          // zero, so curr == 0 is in neither.) Built only for a step the
          // first goal does not show to be smaller.
          def closerGoal: SmtExpr.BoolExpr = {
            val negCurr = SmtExpr.Sub(Vector(zero, currInt))
            SmtExpr.Or(
              SmtExpr.And(
                SmtExpr.Gt(currInt, zero),
                SmtExpr.Lt(negCurr, argInt),
                lessGoal
              ),
              SmtExpr.And(
                SmtExpr.Lt(currInt, zero),
                SmtExpr.Lt(currInt, argInt),
                SmtExpr.Lt(argInt, negCurr)
              )
            )
          }

          def obligationError(
              goal: SmtExpr.BoolExpr,
              failed: ProofOutcome.Failed
          ): RecursionCheck.Error =
            intObligationError(fnname, target, goal, state1, failed, region)

          // What to report for a step that is not shown to be closer to
          // zero: a half of `0 <= arg < curr` and why it is not proved.
          //
          // `goal` is the half that failed first, and `failed` how. Its
          // values can be ones at which the step is fine: for
          // `up(i.add(1))`, `i + 1 >= 0` fails at `i == -2`, where the step,
          // to -1, is closer to zero. So when the decision procedure has
          // values at which the step is not closer, those are reported, with
          // a half that is false at them. There is one: the two halves
          // together give `|arg| < |curr|`, and values are only given when
          // every term of the goal has a value at them, which are the terms
          // of the halves. With no values (the goal is outside linear
          // arithmetic, or the work limit was reached), `goal` is reported
          // as it failed.
          def notCloserError(
              goal: SmtExpr.BoolExpr,
              failed: ProofOutcome.Failed,
              notCloser: ProofOutcome.Failed
          ): RecursionCheck.Error =
            notCloser.model
              .flatMap { model =>
                List(nonNegGoal, lessGoal)
                  .find(half => IntDecide.evalBool(half, model).contains(false))
              } match {
              case Some(half) => obligationError(half, notCloser)
              case None       => obligationError(goal, failed)
            }

          // A step the first goal does not show to be smaller. `goal` is
          // the half of it that failed. Smaller if the argument is closer to
          // zero. Otherwise Equal when the argument is the target's value at
          // the def's entry, so a later target must decrease, else Other. An
          // Equal step is not closer to zero and need not be: the error is
          // only reported if no later target decreases.
          def notSmaller(
              goal: SmtExpr.BoolExpr,
              failed: ProofOutcome.Failed
          ): (LexStep, SmtBranchState) =
            prove(closerGoal, state1) match {
              case ProofOutcome.Proved             =>
                (LexStep(Smaller, None, None), state1)
              case notCloser: ProofOutcome.Failed =>
                if (prove(SmtExpr.EqInt(argInt, currInt), state1) == ProofOutcome.Proved) {
                  val err = Eval.later(notCloserError(goal, failed, notCloser))
                  (LexStep(Equal, None, Some(err)), state1)
                } else
                  (LexStep(Other, Some(notCloserError(goal, failed, notCloser)), None), state1)
            }

          if (argInt == currInt) {
            // The target's own value (currInt is a symbol bound at the def's entry, so
            // this is not a name that was rebound): Equal, and the
            // obligations are only proved, for the error, if no later target
            // decreases. On a path that can't be taken every obligation
            // holds, so there it is Smaller, as when they are proved first.
            if (prove(SmtExpr.BoolConst.False, state1) == ProofOutcome.Proved)
              (LexStep(Smaller, None, None), state1)
            else {
              // the first obligation that fails, as below
              val err = Eval.later {
                val (goal, outcome) =
                  prove(nonNegGoal, state1) match {
                    case ProofOutcome.Proved => (lessGoal, prove(lessGoal, state1))
                    case failedNonNeg        => (nonNegGoal, failedNonNeg)
                  }
                intObligationError(fnname, target, goal, state1, outcome, region)
              }
              (LexStep(Equal, None, Some(err)), state1)
            }
          } else
            prove(nonNegGoal, state1) match {
              case ProofOutcome.Proved =>
                prove(lessGoal, state1) match {
                  case ProofOutcome.Proved =>
                    (LexStep(Smaller, None, None), state1)
                  case failedLess: ProofOutcome.Failed =>
                    notSmaller(lessGoal, failedLess)
                }
              case failedNonNeg: ProofOutcome.Failed =>
                notSmaller(nonNegGoal, failedNonNeg)
            }
      }
    }

    private def classifyInt64Arg(
        fnname: Bindable,
        target: RecurTargetItem,
        orders: Int64Orders,
        current: SmtExpr.IntExpr,
        arg: TypedExpr[Declaration],
        state: SmtBranchState,
        region: Region
    ): (LexStep, SmtBranchState) = {
      val (next, st) = lowerIntValue(arg, state)
      def holds(goal: SmtExpr.BoolExpr): Boolean =
        IntDecide.implies(goal, st.pathFacts, IntDecide.DefaultWorkLimit) ==
          IntDecide.Result.Proved

      // A target proved equal leaves its order unconstrained. On an
      // unreachable path every order works, even for an unchanged target.
      val progress =
        if (current == next) holds(SmtExpr.BoolConst.False)
        else orders.accept(m => holds(m.progress(current, next)))
      val step =
        if (progress) LexStep(Smaller, None, None)
        else {
          val candidates = orders.candidates
          val error = Eval.later {
            RecursionCheck.Int64RecursionFailed(
              fnname,
              target.paramName,
              candidates.map(_.description),
              renderPathCondition(st),
              region
            )
          }
          if (current == next || holds(SmtExpr.EqInt(current, next)))
            LexStep(Equal, None, Some(error))
          else LexStep(Other, Some(error.value), None)
        }
      (step, st)
    }

    // A call of the def of `frame`, from its own recur branch or from a def
    // written inside it. Integer targets use the SMT state at the
    // call: a def written in the branch starts from the branch's state
    // (see defEntry), and the target's value at its def's entry is a
    // symbol no binder in between can rebind.
    private def recurAllowedByLexOrder(
        fnname: Bindable,
        frame: Frame,
        callArgsByTarget: NonEmptyList[TypedExpr[Declaration]],
        region: Region
    ): St[Unit] = getSt.flatMap { atCall =>
      val inrec = frame.inrec
      val target = inrec.target
      val defaultLexErr: RecursionCheck.Error = {
        val targetParams = target.map(_.paramName)
        RecursionCheck.RecursionNotLexicographic(fnname, targetParams, region)
      }
      val targetItems = target.toList.toVector
      val proofItems = frame.proofs.toList.toVector
      val callItems = callArgsByTarget.toList.toVector
      var smtState = atCall.currentSmt.value
      var deferredError: Option[Eval[RecursionCheck.Error]] = None
      var immediateError: Option[RecursionCheck.Error] = None
      var accepted = false
      var idx = 0

      while (
        (idx < targetItems.length) &&
        immediateError.isEmpty &&
        !accepted
      ) {
        val targetItem = targetItems(idx)
        val proof = proofItems(idx)
        val argExpr = callItems(idx)
        val step =
          targetItem.entryTerm match {
            case Some(LoweredTerm.IntTerm(currInt)) =>
              val (intStep, smt1) = targetItem.orders match {
                case Some(orders) =>
                  classifyInt64Arg(fnname, targetItem, orders, currInt, argExpr, smtState, region)
                case None =>
                  classifyIntArg(fnname, targetItem, currInt, argExpr, smtState, region)
              }
              smtState = smt1
              intStep
            case _ =>
              classifyStructuralArg(
                inrec,
                targetItem,
                proof,
                argExpr
              )
          }

        step.order match {
          case Smaller =>
            accepted = true
          case Equal   =>
            if (deferredError.isEmpty) deferredError = step.noDecreaseError
          case Other   =>
            immediateError = Some(step.immediateError.getOrElse(defaultLexErr))
        }
        idx += 1
      }

      setSt(atCall.withSmt(Eval.now(smtState))) *> (
        if (accepted) unitSt
        else
          // only now is a deferred error built
          failSt(
            immediateError
              .orElse(deferredError.map(_.value))
              .getOrElse(defaultLexErr)
          )
      )
    }

    /*
     * We disallow shadowing recursive defs. This code checks that we have not done so as we
     * introduce new bindings.
     *
     * We disallow such shadowing currently only in this code. We do it to make it easier
     * for the algorithm here, but also for human readers to see that recursion is total.
     */
    private def checkForIllegalBinds[A](
        state: State,
        bs: Iterable[Bindable],
        region: Region
    )(
        next: Checked[A]
    ): Checked[A] = {
      val outerSet = state.outerDefNames
      if (outerSet.isEmpty) next
      else {
        NonEmptyList.fromList(
          bs.iterator.filter(outerSet).toList.sorted
        ) match {
          case Some(nel) =>
            Validated.invalid(
              NonEmptyChain.fromNonEmptyList(
                nel.map(RecursionCheck.IllegalShadow(_, region))
              )
            )
          case None =>
            next
        }
      }
    }

    /*
     * Unfortunately we lose the Applicative structure inside Declaration checking.
     * This is because the state changes are not nested: if we see a recur on one
     * variable, we cannot later recur on a different one. During checkDecl, we switch
     * to a sequential (Monadic) State tracking, and can only accumulate errors
     * until we hit the first one.
     */
    type ErrorOr[+A] = Either[NonEmptyChain[RecursionCheck.Error], A]

    sealed trait St[+A] { self =>
      def run(state: State): Eval[ErrorOr[(State, A)]]

      final def map[B](fn: A => B): St[B] =
        new St[B] {
          def run(state: State): Eval[ErrorOr[(State, B)]] =
            self.run(state).map {
              case Right((st1, a)) => Right((st1, fn(a)))
              case Left(errs)      => Left(errs)
            }
        }

      final def flatMap[B](fn: A => St[B]): St[B] =
        new St[B] {
          def run(state: State): Eval[ErrorOr[(State, B)]] =
            self.run(state).flatMap {
              case Right((st1, a)) =>
                Eval.defer(fn(a).run(st1))
              case Left(errs)      =>
                Eval.now(Left(errs))
            }
        }

      final def runA(state: State): ErrorOr[A] =
        run(state).value.map(_._2)
    }

    object St {
      def pure[A](a: A): St[A] =
        new St[A] {
          def run(state: State): Eval[ErrorOr[(State, A)]] =
            Eval.now(Right((state, a)))
        }

      def liftEither[A](res: ErrorOr[A]): St[A] =
        new St[A] {
          def run(state: State): Eval[ErrorOr[(State, A)]] =
            Eval.now(res.map((state, _)))
        }

      val get: St[State] =
        new St[State] {
          def run(state: State): Eval[ErrorOr[(State, State)]] =
            Eval.now(Right((state, state)))
        }

      def set(state: State): St[Unit] =
        new St[Unit] {
          def run(state0: State): Eval[ErrorOr[(State, Unit)]] = {
            val _ = state0
            Eval.now(Right((state, ())))
          }
        }

      def defer[A](st: => St[A]): St[A] =
        new St[A] {
          def run(state: State): Eval[ErrorOr[(State, A)]] =
            Eval.defer(st.run(state))
        }

      implicit val monadForSt: StackSafeMonad[St] =
        new StackSafeMonad[St] {
          def pure[A](a: A): St[A] = St.pure(a)

          override def map[A, B](fa: St[A])(fn: A => B): St[B] =
            fa.map(fn)

          def flatMap[A, B](fa: St[A])(fn: A => St[B]): St[B] =
            fa.flatMap(fn)

          override def tailRecM[A, B](init: A)(fn: A => St[Either[A, B]]): St[B] =
            new St[B] {
              def run(state: State): Eval[ErrorOr[(State, B)]] = {
                def loop(st: State, a: A): Eval[ErrorOr[(State, B)]] =
                  fn(a).run(st).flatMap {
                    case Left(errs)                 =>
                      Eval.now(Left(errs))
                    case Right((st1, Left(nextA)))  =>
                      Eval.defer(loop(st1, nextA))
                    case Right((st1, Right(doneB))) =>
                      Eval.now(Right((st1, doneB)))
                  }

                Eval.defer(loop(state, init))
              }
            }
        }
    }

    implicit val parallelSt: cats.Parallel[St] = {
      val m = cats.Monad[St]

      new ParallelViaProduct[St] {
        def monad = m
        def parallelProduct[A, B](fa: St[A], fb: St[B]) = {
          new St[(A, B)] {
            def run(state: State): Eval[ErrorOr[(State, (A, B))]] =
              fa.run(state).flatMap {
                case Right((s2, a)) =>
                  fb.run(s2).map {
                    case Right((st, b)) => Right((st, (a, b)))
                    case Left(errs)     => Left(errs)
                  }
                case Left(errs1) =>
                  // skip state changes in fb and merge errors if both fail
                  fb.run(state).map {
                    case Right(_)      => Left(errs1)
                    case Left(errs2)   => Left(errs1 ++ errs2)
                  }
              }
          }
        }
      }
    }

    // Scala has trouble inferring types like St, so we make these typed
    // helper functions to use below.
    private def failSt[A](err: RecursionCheck.Error): St[A] =
      St.liftEither(Left(NonEmptyChain.one(err)))
    private val getSt: St[State] = St.get
    private def setSt(s: State): St[Unit] = St.set(s)
    private def toSt[A](v: Checked[A]): St[A] =
      St.liftEither(v.toEither)
    private def pureSt[A](a: A): St[A] = St.pure(a)
    private def deferSt[A](st: => St[A]): St[A] = St.defer(st)
    private val unitSt: St[Unit] = pureSt(())

    private def checkForIllegalBindsSt(
        bs: Iterable[Bindable],
        region: Region
    ): St[Unit] =
      getSt.flatMap { state =>
        toSt(checkForIllegalBinds(state, bs, region)(unitValid))
      }

    // Check `in`, the scope of a binder of `names`. In it those names are
    // locals, so a recur on one of them is not a recur on a parameter it
    // shadows (see getRecurTarget). When `in` ends they go out of scope,
    // and localScope gets back exactly what it was, which still has the
    // names of the binders around this one. Scope is lexical, so a later
    // recur outside `in` names whatever binds the name there.
    //
    // So localScope always holds the binders around the current expression
    // that were opened before the recur match. Only getRecurTarget reads
    // it, in InDef, and the state never goes back to InDef once the recur
    // match starts, so binders opened after that are not tracked. A scope
    // opened in InDef is closed in whichever state `in` ends in: InDef, or
    // InDefRecurred when the recur match is inside the scope, where the
    // scope lives in inRec.
    private def withLocals[A](names: Iterable[Bindable])(in: St[A]): St[A] =
      if (names.isEmpty) in
      else
        getSt.flatMap {
          case id @ InDef(_, _, _, _, _, _, outerScope, _, _, _) =>
            setSt(id.withLocalScope(outerScope ++ names)) *>
              in.flatMap { a =>
                getSt.flatMap {
                  case idEnd @ InDef(_, _, _, _, _, _, _, _, _, _) =>
                    setSt(idEnd.withLocalScope(outerScope)).as(a)
                  case irEnd @ InDefRecurred(inRec, _, _) =>
                    setSt(
                      irEnd.copy(inRec = inRec.withLocalScope(outerScope))
                    ).as(a)
                  // $COVERAGE-OFF$ this should be unreachable: every recur
                  // branch ends back in InDefRecurred (see endBranch), and
                  // TopLevel never becomes InDef
                  case unexpected                               =>
                    sys.error(
                      s"invariant violation: a scope opened in InDef ended in $unexpected"
                    )
                  // $COVERAGE-ON$
                }
              }
          case _                                              =>
            in
        }

    // A binder of `names` whose scope is `in`: report names that shadow a
    // def, then check `in` with the names local.
    private def bindingNames[A](
        names: Iterable[Bindable],
        region: Region
    )(in: St[A]): St[A] =
      checkForIllegalBindsSt(names, region) *> withLocals(names)(in)

    private def argsOnDefName(
        currentPackage: PackageName,
        fn: TypedExpr[Declaration],
        groups: NonEmptyList[NonEmptyList[TypedExpr[Declaration]]]
    ): Option[(Bindable, NonEmptyList[NonEmptyList[TypedExpr[Declaration]]])] =
      fn match {
        case TypedExpr.Local(nm, _, _)    => Some((nm, groups))
        case TypedExpr.Global(pack, nm: Bindable, _, _)
            if pack == currentPackage =>
          Some((nm, groups))
        case TypedExpr.Generic(_, in)     => argsOnDefName(currentPackage, in, groups)
        case TypedExpr.Annotation(in, _, _) =>
          argsOnDefName(currentPackage, in, groups)
        case TypedExpr.App(fn1, args, _, _) =>
          argsOnDefName(currentPackage, fn1, args :: groups)
        case _ => None
      }

    // How a binder changes what a frame knows: from the frame, the proofs
    // of its targets in the binder's scope.
    private type ProofUpdate = Frame => NonEmptyList[TargetProof]

    // Check `in`, the scope of a binder, with `update` applied to every
    // frame in scope (see InDefState.frames), then put the proofs back.
    // A frame of a def around this one is updated like the current one:
    // its facts are about values, which the binder's names may shadow or
    // be parts of in the same way.
    private def withFrameProofs[A](in: St[A])(update: ProofUpdate): St[A] =
      getSt.flatMap {
        case TopLevel(_, _, _) => in
        case id: InDef if id.outerFrames.isEmpty => in
        case idr: InDefRecurred if idr.inDef.outerFrames.isEmpty => in
        case start: InDefState =>
          val startOuter = start.inDef.outerFrames
          val entered0 =
            if (startOuter.isEmpty) start
            else
              start.withOuterFrames(
                startOuter.map(f => f.withProofs(update(f)))
              )
          val (entered, startProofs) =
            entered0 match {
              case irb @ InRecurBranch(inrec, _, proofs, _) =>
                (
                  irb.copy(proofsPerTarget = update(Frame(inrec, proofs))),
                  Some(proofs)
                )
              case other =>
                (other, None)
            }
          (setSt(entered) *> in, getSt).flatMapN {
            case (a, end: InDefState) =>
              val restored0 =
                if (startOuter.isEmpty && end.inDef.outerFrames.isEmpty) end
                else end.withOuterFrames(startOuter)
              val restored =
                (restored0, startProofs) match {
                  case (irb: InRecurBranch, Some(proofs)) =>
                    irb.copy(proofsPerTarget = proofs)
                  case (other, _)                         =>
                    other
                }
              setSt(restored).as(a)
            // $COVERAGE-OFF$ this should be unreachable
            case (_, unexpected) =>
              sys.error(
                s"invariant violation: a scope opened in $start ended in $unexpected"
              )
            // $COVERAGE-ON$
          }
      }

    // Check `in` in the state `enter` gives, which differs from the current
    // one only in its SMT state, then put the current SMT state back: what
    // `in` binds and learns is out of scope after it. That holds for a
    // pending SMT state as for a computed one, so a def written after `in`
    // starts from the bindings in scope where it is written.
    //
    // `in` ends in the kind of state it starts in, except that a scope
    // opened in a def before its recur match ends after it when the recur
    // match is inside the scope, as in withLocals.
    private def withSmtState[A](enter: State => State)(in: St[A]): St[A] =
      getSt.flatMap { start =>
        val before = start.currentSmt
        (setSt(enter(start)) *> in, getSt).flatMapN { (a, end) =>
          val sameScope =
            (start, end) match {
              case (_: TopLevel, _: TopLevel)             => true
              case (_: InDef, _: InDef | _: InDefRecurred) => true
              case (_: InDefRecurred, _: InDefRecurred)   => true
              case (_: InRecurBranch, _: InRecurBranch)   => true
              case _                                      => false
            }
          if (sameScope) setSt(end.withSmt(before)).as(a)
          else
            // $COVERAGE-OFF$ this should be unreachable: every recur branch
            // ends back in InDefRecurred (see endBranch), and TopLevel never
            // becomes InDef
            sys.error(
              s"invariant violation: an SMT scope opened in $start ended in $end"
            )
          // $COVERAGE-ON$
        }
      }

    // Check `in` with `update` applied to the SMT state.
    private def withTemporarySmtState[A](in: St[A])(
        update: SmtBranchState => SmtBranchState
    ): St[A] =
      withSmtState(_.updateSmt(update))(in)

    // Single-target recursion keeps the old behavior where lambda args
    // from reachable substructures are also considered recursive args.
    // With several targets we do not know which target the reachable
    // function came from, so the new binders get no facts at all.
    private def smallerIfSingleTarget(
        proofs: NonEmptyList[TargetProof],
        newNames: Iterable[Bindable]
    ): NonEmptyList[TargetProof] =
      proofs.tail match {
        case Nil    =>
          NonEmptyList.one(proofs.head.withFacts(newNames, ProvenRel.Smaller))
        case _ :: _ =>
          proofs
      }

    // The new names are fresh binders: any facts about shadowed names with the
    // same spelling (structural or SMT) must be dropped before adding new ones.
    private def unionNames[A](newNames: Iterable[Bindable])(in: St[A]): St[A] = {
      val withProofs =
        getSt.flatMap {
          case irb: InRecurBranch =>
            val current = FrameKey(irb.defname, None)
            withFrameProofs(in) { frame =>
              val dropped = frame.proofs.map(_.without(newNames))
              if (frame.key == current)
                smallerIfSingleTarget(dropped, newNames)
              else dropped
            }
          // $COVERAGE-OFF$ this should be unreachable
          case notRecur =>
            sys.error(s"called setNames on $notRecur with names: $newNames")
          // $COVERAGE-ON$
        }

      withTemporarySmtState(withProofs)(_.removeBindings(newNames))
    }

    private def filterNames[A](newNames: Iterable[Bindable])(in: St[A]): St[A] =
      withFrameProofs(in)(_.proofs.map(_.without(newNames)))

    private def withTemporaryExprBindingProofs[A](
        name: Bindable,
        expr: TypedExpr[Declaration]
    )(in: St[A]): St[A] =
      withFrameProofs(in) { frame =>
        frame.inrec.target
          .zip(frame.proofs)
          .map { case (targetItem, proof) =>
            extendProofWithExpr(frame.inrec, targetItem, proof, name, expr)
          }
      }

    private def withTemporaryPatternProofs[A](
        scrutinee: TypedExpr[Declaration],
        pattern: TypedPattern
    )(in: St[A]): St[A] =
      withFrameProofs(in)(patternProofUpdate(scrutinee, pattern))

    private def patternProofUpdate(
        scrutinee: TypedExpr[Declaration],
        pattern: TypedPattern
    ): ProofUpdate =
      frame =>
        frame.inrec.target
          .zip(frame.proofs)
          .map { case (targetItem, proof) =>
            extendProofWithPattern(
              frame.inrec,
              targetItem,
              proof,
              scrutinee,
              pattern
            )
          }

    private def checkAnnotatedLambdaWithProofs(
        currentPackage: PackageName,
        args: NonEmptyList[(Bindable, Type)],
        body: TypedExpr[Declaration],
        wrappers: WrapperScope,
        region: Region
    )(
        updateProofs: ProofUpdate
    ): St[Unit] =
      bindingNames(args.toList.map(_._1), region)(
        withLambdaBinders(args, checkExpr(currentPackage, body, wrappers))(
          updateProofs
        )
      )

    // Check a lambda body with its binders in scope: facts about any shadowed
    // names are dropped from the proofs and the SMT state, then updateProofs
    // may add facts about the new binders.
    private def withLambdaBinders(
        args: NonEmptyList[(Bindable, Type)],
        bareBodyCheck: St[Unit]
    )(
        updateProofs: ProofUpdate
    ): St[Unit] = {
      val newBinds = args.toList.map(_._1)
      val bodyCheck =
        withFrameProofs(bareBodyCheck) { frame =>
          updateProofs(
            frame.copy(proofs = frame.proofs.map(_.without(newBinds)))
          )
        }

      withTemporarySmtState(bodyCheck) { smtState =>
        args.foldLeft(smtState.removeBindings(newBinds)) {
          case (st, (name, tpe)) =>
            bindSymbolForType(name, tpe, st)
        }
      }
    }

    private def checkReachableLambdaBody(
        currentPackage: PackageName,
        body: TypedExpr[Declaration],
        wrappers: WrapperScope,
        lambdaTag: Declaration
    ): St[Unit] =
      deferSt {
        body match {
        case TypedExpr.Match(arg, branches, tag)
            if (tag == lambdaTag) &&
              (branches.length == 1) &&
              branches.head.guard.isEmpty =>
          val branch = branches.head
          val newBinds = branch.pattern.names.toList
          checkExpr(currentPackage, arg, wrappers) *>
            bindingNames(newBinds, tag.region)(
              unionNames(newBinds)(
                checkReachableLambdaBody(
                  currentPackage,
                  branch.expr,
                  wrappers,
                  lambdaTag
                )
              )
            )
        case _ =>
          checkExpr(currentPackage, body, wrappers)
      }
      }

    /*
     * The callback rule treats the binders of lambdas passed to a reachable
     * function f as smaller than the recur target. That is sound only when
     * every value f can hand to those binders was built by f itself (from its
     * closure, which predates the target). Recursive types are covariant, so a
     * field type never takes values of the target type as input; but once f
     * is used at a type with a quantifier, or at an instantiation (possibly
     * laundered through a let annotation) that accepts values which may
     * contain target values, the caller can pass the target itself in and f
     * can pass it straight back, e.g. f: forall a. (a, a -> Int) -> Int.
     *
     * The call is an exchange between the caller and f, and its type at this
     * call is the instantiated function type `(A1, ..., An) -> R`, where the
     * As are the arguments of every group of a curried call and R is the
     * result. The caller hands values to f at the input (negative) positions
     * of that type, and only there:
     *   - the arguments themselves, and whatever the callbacks return to f;
     *   - inputs inside the result. f may return a callback, or a function
     *     that calls one, and the caller can then apply it to anything, e.g.
     *     `f: forall a. (a -> Int) -> Box[a -> Int]` then `h(target)`.
     * So we require that no type which may contain values of a target type
     * is at an input position of `(A1, ..., An) -> R`. Output positions are
     * fine: what f hands out, to a callback or to the caller, was built by f
     * or by a callback, and a callback's binders still see only what f
     * hands them. The types at the call already reflect how the caller
     * instantiated f's quantifiers.
     * A named type in R counts only if it can hand out a target value, so
     * one that only takes the target in, like `struct Handler(h: T -> Int)`,
     * is allowed at an output position of R, though f could fill it with a
     * callback. That is safe because such a type names T, so it was declared
     * after T and is not in the field types f's type comes from. It reaches R
     * only through a quantifier of f or a type argument of the target. A
     * callback that builds it for f takes f's callback as input, which puts
     * T at an input position of the call. As a type argument it would recur
     * through T's parameter at an input position, which the covariance check
     * on recursive types rejects.
     * For example `forall r. (T -> r) -> r` is accepted at r := Int. At
     * r := (T, Int) it is rejected: a callback could return the target to f,
     * and the types at the call alone don't show that f is parametric in r.
     * At r := T -> Int it is also rejected, though f, being parametric in r,
     * could only return what a callback returned, not the callback itself.
     *
     * Quantifiers left in the argument types are looked through. A forall in
     * an input position is instantiated by f (as in the existential encoding
     * `forall res. (forall b. (Box[b], b -> a) -> res) -> res`), and one in
     * an output position is instantiated by a callback, at a later call that
     * gets its own check. A free variable in the target may stand for the
     * parent type after a polymorphic call. The rank check protects inputs
     * packed with f (see rankFieldsMayHoldTarget), but a caller can supply
     * one separately. For T[a] with More[b](f: (a, T[b] -> Int) -> Int),
     * instantiate a := T[a] and f := (x, k) -> k(x). Supplying the parent
     * through another parameter or a returned function lets f hand it
     * straight back. The variable at the input of f need not be that a: a
     * field packed with f can convert the caller's value first, as
     * `pack: a -> c` does for `send: (c, T[b] -> Int) -> Int` with
     * pack := identity. So when the caller can supply any variable of the
     * target separately, a variable at an input is a possible target if
     * something reachable from the target may know what it stands for:
     * every variable of the target's type, and every variable that is not
     * of the signature of the def or of a def around it, such as the c
     * that matching More opens. That is conservative for a c no field can
     * make from the caller's value. A variable of the signature that the
     * target's type does not mention can only reach the input through a
     * forall instantiated at it, of f or of the function that handed f
     * over. That function is parametric there: it may wrap the value in a
     * new node but cannot hand it to a callback as a T.
     */
    private def reachableCallbackRuleApplies(
        inrec: InDefRecurred,
        argTypes: List[Type],
        resultType: Type
    ): Boolean = {
      val typeEnv = inrec.inRec.types.typeEnv

      val targetConsts: List[Type.Const] =
        inrec.target.toList
          .traverse { targetItem =>
            expandAliasHead(typeEnv, targetItem.tpe)
              .map(Type.unapplyAll(_)._1)
              .collect { case Type.TyConst(c) => c }
          }
          .getOrElse(Nil)

      val containment = inrec.inRec.types.containment(targetConsts)

      // the caller hands a value in at this position of the call's type
      def unsafe(t: Type, v: Variance): Boolean = {
        val occs = containment.occurrences(t, v, TargetContainment.isInput)
        occs.unknown || occs.consts.exists(containment.mayContain) ||
        occs.vars.exists(inrec.mayHoldCallerInput)
      }

      // the input positions of `(A1, ..., An) -> R`
      targetConsts.nonEmpty &&
      !argTypes.exists(unsafe(_, Variance.contra)) &&
      !unsafe(resultType, Variance.co)
    }

    // A call of the def of `frame`: its target arguments must be smaller,
    // then every argument of every group is checked.
    private def checkRecursiveCall(
        currentPackage: PackageName,
        frame: Frame,
        groups: NonEmptyList[NonEmptyList[TypedExpr[Declaration]]],
        region: Region,
        wrappers: WrapperScope
    ): St[Unit] = {
      val nm = frame.inrec.inRec.fnname
      val targetArgsV: Checked[NonEmptyList[TypedExpr[Declaration]]] =
        frame.inrec.target.traverse { targetItem =>
          groups
            .get(targetItem.group.toLong)
            .flatMap(_.get(targetItem.index.toLong))
            .toValidNec(RecursionCheck.NotEnoughRecurArgs(nm, region))
        }

      // toSt leaves the state as it was
      toSt(targetArgsV).flatMap { targetArgs =>
        recurAllowedByLexOrder(nm, frame, targetArgs, region)
      } *> groups.iterator.flatMap(_.iterator).toList.parTraverse_(
        checkExpr(currentPackage, _, wrappers)
      )
    }

    // The function a call applies and the arguments it applies it to. In a
    // curried call `g(a)(b)` the arguments of g are `a`: a call whose
    // function is itself a call is not always checked on its own (see
    // argsOnDefName), so the function is found from the outermost one.
    @annotation.tailrec
    private def callHead(
        fn: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]]
    ): (TypedExpr[Declaration], NonEmptyList[TypedExpr[Declaration]]) =
      stripExprWrappers(fn) match {
        case TypedExpr.App(fn1, args1, _, _) => callHead(fn1, args1)
        case head                            => (head, args)
      }

    // `fn(args)` in the body of a top-level def whose flow summary is
    // being recorded (see FlowSummary): a call of one of its callbacks, or
    // of the def itself. `frames` are the frames in scope at the call.
    private def recordFlowCall(
        currentPackage: PackageName,
        frames: List[Frame],
        fn: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]]
    ): Unit = {
      // a flow source has one target, so one proof
      val sources: List[(FlowSource, TargetProof)] =
        frames.flatMap(frame => frame.flowSource.map((_, frame.proofs.head)))

      // Every flow source in scope is a parameter of the one top-level def
      // around the call, so they have the same summary.
      sources.headOption.foreach { case (first, _) =>
        val sum = first.summary

        def record(
            args1: NonEmptyList[TypedExpr[Declaration]],
            callback: Option[Int]
        ): Unit =
          sources.foreach { case (src, proof) =>
            def classify(arg: TypedExpr[Declaration]): ArgLexOrder =
              classifyExpr(src, src.param, proof, arg)

            val source = src.param.index
            callback match {
              case Some(cb) =>
                args1.toList.zipWithIndex.foreach { case (arg, binder) =>
                  sum.callbackArg(source, cb, binder, classify(arg))
                }
              case None     =>
                sum.selfCallSource(
                  source,
                  args1.get(source.toLong).fold(Other)(classify)
                )
            }
          }

        val (head, args1) = callHead(fn, args)
        localNameOf(head).flatMap(sum.callbacks.get) match {
          case Some(cb) => record(args1, Some(cb))
          case None     =>
            if (
              sum.recursive &&
              localOrLocalPackageGlobalNameOf(currentPackage, head)
                .contains(sum.defname)
            ) record(args1, None)
        }
      }
    }

    // `fn(args)` may call a local def whose calls are being recorded (see
    // checkLocalDefWithParamFacts): then what holds of the arguments here,
    // in the frames in scope, is recorded.
    private def recordTrackedCall(
        tracked: TrackedCalls,
        frames: List[Frame],
        fn: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]]
    ): Unit =
      if (!tracked.isEmpty) {
        val (head, args1) = callHead(fn, args)
        localNameOf(head).filter(tracked.isTracked).foreach { nm =>
          val here =
            for {
              frame <- frames
              ((target, proof), targetIdx) <- frame.inrec.target
                .zip(frame.proofs)
                .toList
                .zipWithIndex
              (arg, paramIdx) <- args1.toList.zipWithIndex
              // a strict part is also "the target or a part of it"
              strict <- classifyExpr(frame.inrec, target, proof, arg) match {
                case Smaller if frame.isRecur => true :: Nil
                case Smaller => true :: false :: Nil
                case Equal if !frame.isRecur => false :: Nil
                case _ => Nil
              }
            } yield ParamFact(frame.key, targetIdx, paramIdx, strict)
          tracked.record(nm, here.toSet)
        }
      }

    // The parametricity rule (see ParamFlow) for the call `fn(args)`:
    // `frames` are the frames in scope at the call, and `sinkFlows` the
    // flows of `fn` that hand a callback a value. A binder of a lambda
    // among `args` is smaller for each target of each frame for which a
    // flow to that binder holds.
    private def checkParametricCall(
        currentPackage: PackageName,
        frames: List[Frame],
        sinkFlows: List[ParamFlow],
        fn: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]],
        wrappers: WrapperScope
    ): St[Unit] = {
      // The arguments are evaluated at the call, where a binder of a
      // lambda among them may shadow a name in them: they are classified
      // with the proofs here.
      val callProofs: Map[FrameKey, NonEmptyList[TargetProof]] =
        frames.iterator.map(f => (f.key, f.proofs)).toMap

      // the binders of the lambda at `argIdx` that are smaller for a target
      def smallerBinders(
          inrec: TargetScope,
          argIdx: Int,
          targetItem: RecurTargetItem,
          callProof: TargetProof
      ): List[Int] =
        sinkFlows.flatMap { flow =>
          val binders =
            flow.sinks.collect { case (`argIdx`, j) => j }
          if (
            binders.nonEmpty &&
            flowHolds(inrec, targetItem, callProof, flow, args).value
          ) binders
          else Nil
        }

      def withSinks(
          argIdx: Int,
          lambdaArgs: NonEmptyList[(Bindable, Type)]
      ): ProofUpdate =
        frame => {
          val inrec = frame.inrec
          val innerProofs = frame.proofs
          callProofs.get(frame.key) match {
            case Some(atCall) =>
              inrec.target
                .zip(atCall.zip(innerProofs))
                .map { case (targetItem, (callProof, innerProof)) =>
                  val names =
                    smallerBinders(inrec, argIdx, targetItem, callProof)
                      .flatMap(j => lambdaArgs.get(j.toLong).map(_._1))
                  innerProof.withFacts(names, ProvenRel.Smaller)
                }
            // $COVERAGE-OFF$ not reached: this is applied where the
            // lambda's body starts, and every frame in scope there was in
            // scope at the call. No new fact is the safe answer.
            case None =>
              innerProofs
            // $COVERAGE-ON$
          }
        }

      checkExpr(currentPackage, fn, wrappers) *>
        args.zipWithIndex.parTraverse_[St, Unit] { case (argExpr, argIdx) =>
          asAnnotatedLambda(argExpr) match {
            case Some(TypedExpr.AnnotatedLambda(lambdaArgs, body, lambdaTag)) =>
              checkAnnotatedLambdaWithProofs(
                currentPackage,
                lambdaArgs,
                body,
                wrappers,
                lambdaTag.region
              )(withSinks(argIdx, lambdaArgs))
            case None =>
              localOrLocalPackageGlobalNameOf(currentPackage, argExpr)
                .flatMap(nm => frames.find(_.key == FrameKey(nm, None))) match {
                case Some(frame) =>
                  // a def with a frame as the callback: `xs.map(f)`
                  val asLambda =
                    frame.inrec.inRec.asLambda(argExpr.tag.region)
                  withLambdaBinders(
                    asLambda.args,
                    checkExpr(currentPackage, asLambda.expr, wrappers)
                  )(withSinks(argIdx, asLambda.args))
                case None =>
                  checkExpr(currentPackage, argExpr, wrappers)
              }
          }
        }
    }

    // `resultType` is the type of the whole application `fn(args)`
    private def checkApply(
        currentPackage: PackageName,
        fn: TypedExpr[Declaration],
        args: NonEmptyList[TypedExpr[Declaration]],
        resultType: Type,
        region: Region,
        wrappers: WrapperScope
    ): St[Unit] =
      deferSt {
        getSt.flatMap {
        case TopLevel(_, _, _) =>
          // without any recursion, normal typechecking will detect bad states:
          checkExpr(currentPackage, fn, wrappers) *> args.parTraverse_(
            checkExpr(currentPackage, _, wrappers)
          )
        case state: InDefState =>
          val frames = state.frames
          recordTrackedCall(state.inDef.types.trackedCalls, frames, fn, args)
          recordFlowCall(currentPackage, frames, fn, args)
          lazy val currentSmaller: Set[Bindable] =
            state match {
              case InRecurBranch(_, _, proofsPerTarget, _) =>
                smallerNamesFromProofs(proofsPerTarget)
              case _ => Set.empty
            }
          // A smaller name is left to the reachable callback rule below.
          val sinkFlows =
            if (frames.isEmpty || localNameOf(fn).exists(currentSmaller)) Nil
            else
              parametricFlows(
                state.inDef,
                state.defNamesContain(_),
                fn,
                args.length
              ).filter(_.sinks.nonEmpty)

          if (sinkFlows.nonEmpty)
            checkParametricCall(
              currentPackage,
              frames,
              sinkFlows,
              fn,
              args,
              wrappers
            )
          else
            argsOnDefName(currentPackage, fn, NonEmptyList.one(args)) match {
              case Some((nm, groups)) =>
                // every argument group of a curried call
                val allArgs = groups.iterator.flatMap(_.iterator).toList
                frames.find(_.key == FrameKey(nm, None)) match {
                  case Some(frame) =>
                    // a call of the def being checked, or of a def around
                    // it, from one of its recur branches
                    checkRecursiveCall(
                      currentPackage,
                      frame,
                      groups,
                      region,
                      wrappers
                    )
                  case None if state.defNamesContain(nm) =>
                    failSt(RecursionCheck.InvalidRecursion(nm, region))
                  case None =>
                    state match {
                      case irb @ InRecurBranch(inrec, _, _, _)
                          if currentSmaller(nm) &&
                            reachableCallbackRuleApplies(
                              inrec,
                              allArgs.map(_.getType),
                              resultType
                            ) =>
                        // we are calling a reachable function. Any lambda args are new names
                        // that may only see values the reachable function builds itself
                        // (see reachableCallbackRuleApplies), so they are smaller.
                        // Every argument group of a curried call is checked.
                        // Only the frame being checked gets the facts.
                        val current = FrameKey(irb.defname, None)
                        def reachable(names: List[Bindable]): ProofUpdate =
                          frame =>
                            if (frame.key == current)
                              smallerIfSingleTarget(frame.proofs, names)
                            else frame.proofs

                        allArgs.parTraverse_[St, Unit] {
                          case argExpr =>
                            asAnnotatedLambda(argExpr) match {
                              case Some(TypedExpr.AnnotatedLambda(lambdaArgs, body, lambdaTag)) =>
                                val names1 = lambdaArgs.toList.map(_._1)
                                bindingNames(names1, lambdaTag.region)(
                                  withLambdaBinders(
                                    lambdaArgs,
                                    checkReachableLambdaBody(
                                      currentPackage,
                                      body,
                                      wrappers,
                                      lambdaTag
                                    )
                                  )(reachable(names1))
                                )
                              case None =>
                                localOrLocalPackageGlobalNameOf(
                                  currentPackage,
                                  argExpr
                                ) match {
                                  case Some(fnname) if irb.defname == fnname =>
                                    val asLambda = irb.inDef.asLambda(argExpr.tag.region)
                                    val names1 = asLambda.args.toList.map(_._1)
                                    withLambdaBinders(
                                      asLambda.args,
                                      checkExpr(currentPackage, asLambda.expr, wrappers)
                                    )(reachable(names1))
                                  case _ =>
                                    checkExpr(currentPackage, argExpr, wrappers)
                                }
                            }
                        }
                      case _ =>
                        // not a recursive call, or a call to a reachable function
                        // whose type could hand its callbacks values chosen by the caller.
                        // Every argument group of a curried call is checked.
                        allArgs.parTraverse_(
                          checkExpr(currentPackage, _, wrappers)
                        )
                    }
                }
              case None =>
                // this isn't a recursive call
                checkExpr(currentPackage, fn, wrappers) *> args.parTraverse_(
                  checkExpr(currentPackage, _, wrappers)
                )
            }
        }
      }

    private def checkExpr(
        currentPackage: PackageName,
        expr: TypedExpr[Declaration],
        wrappers: WrapperScope
    ): St[Unit] =
      deferSt {
        expr match {
        case TypedExpr.Generic(q, in) =>
          checkExpr(currentPackage, in, wrappers.pushQuant(q))
        case TypedExpr.Annotation(term, _, _) =>
          checkExpr(currentPackage, term, wrappers.pushAnnotation)
        case TypedExpr.AnnotatedLambda(args, body, _) =>
          checkAnnotatedLambdaWithProofs(
            currentPackage,
            args,
            body,
            wrappers,
            expr.tag.region
          )(_.proofs)
        case TypedExpr.Local(v, _, _) =>
          getSt.flatMap {
            case TopLevel(_, _, _) =>
              // without any recursion, normal typechecking will detect bad states:
              unitSt
            case ir: InDefState =>
              // if this were an apply, it would have been handled by App(Local(...
              if (ir.defNamesContain(v))
                failSt(RecursionCheck.InvalidRecursion(v, expr.tag.region))
              else unitSt
          }
        case TypedExpr.Global(_, _, _, _) =>
          unitSt
        case TypedExpr.App(fn, args, resultType, _) =>
          checkApply(
            currentPackage,
            fn,
            args,
            resultType,
            expr.tag.region,
            wrappers
          )
        case TypedExpr.Let(arg, ex, in, rec, tag) =>
          val fromSource = localDefArgs(tag)
          if (rec.isRecursive || fromSource.nonEmpty) {
            // In `in`, arg is the new def: a `recur arg` there can't name
            // a parameter it shadows, and facts about the shadowed name
            // are dropped. checkDef already reports arg shadowing an outer
            // def. The def's own body is checked by checkDef in a state
            // of its own, which starts from the SMT state here (see
            // defEntry).
            val inCheck = withLocals(arg :: Nil)(
              withTemporarySmtState(
                filterNames(arg :: Nil)(checkExpr(currentPackage, in, wrappers))
              ) { st =>
                if (rec.isRecursive) st.removeBindings(arg :: Nil)
                else bindLetName(arg, ex, st)
              }
            )
            getSt.flatMap { state =>
              val summary =
                state match {
                  case ids: InDefState   => ids.flowSummary
                  case TopLevel(_, _, _) => None
                }
              val tracked =
                state match {
                  case ids: InDefState if ids.frames.nonEmpty =>
                    Some(ids.inDef.types.trackedCalls)
                  case _                                      => None
                }
              // Classify calls in the continuation before checking the body.
              // Start the body with those facts so a nest of defs whose
              // hypotheses all hold is visited once.
              tracked.foreach(t => t.restore(t.snapshot.updated(arg, None)))
              val checkedIn =
                Validated.fromEither(inCheck.run(state).value).map(_._1)
              val callsInScope = tracked.map(_.snapshot)
              tracked.zip(callsInScope).foreach { case (calls, snapshot) =>
                calls.restore(snapshot - arg)
              }
              val withFacts =
                (state, callsInScope) match {
                  case (ids: InDefState, Some(atCalls))
                      if checkedIn.isValid &&
                        atCalls.get(arg).flatten.exists(_.nonEmpty) &&
                        isOnlyCalled(arg, ex :: in :: Nil) =>
                    checkLocalDefWithParamFacts(
                      currentPackage,
                      ids,
                      arg,
                      ex,
                      fromSource,
                      atCalls,
                      summary.map(sum => (sum, sum.snapshot))
                    )
                  case _ => None
                }
              // These facts only strengthen enclosing frames. In
              // particular they cannot switch on the reachable callback
              // rule, which reads the local def's own recur frame. A
              // failed proof with facts cannot pass without them.
              val checkedDef =
                withFacts.getOrElse {
                  checkDef(currentPackage, state, arg, ex, fromSource, Set.empty)
                }

              (checkedDef *> checkedIn) match {
                case Validated.Valid(nextState) =>
                  setSt(nextState)
                case Validated.Invalid(errs)    =>
                  St.liftEither(Left(errs))
              }
            }
          } else {
            // The let is not recursive, so its scope is `in`, not `ex`:
            // in ex, arg still names what it shadows.
            val inCheck =
              withLocals(arg :: Nil)(
                withTemporaryExprBindingProofs(arg, ex)(
                  checkExpr(currentPackage, in, wrappers)
                )
              )
            checkForIllegalBindsSt(arg :: Nil, tag.region) *>
              checkExpr(currentPackage, ex, wrappers) *>
              withTemporarySmtState(inCheck)(bindLetName(arg, ex, _))
          }
        case TypedExpr.Loop(loopArgs, body, _) =>
          val newBinds = loopArgs.toList.map(_._1)
          val checkArgs = loopArgs.parTraverse_ { case (_, argExpr) =>
            checkExpr(currentPackage, argExpr, wrappers)
          }
          // the loop's names are bound in its body, not in its arguments
          val bodyCheck =
            withLocals(newBinds)(filterNames(newBinds)(checkExpr(currentPackage, body, wrappers)))
          checkForIllegalBindsSt(newBinds, expr.tag.region) *>
            checkArgs *>
            withTemporarySmtState(bodyCheck) { smtState =>
              loopArgs.toList.foldLeft(smtState.removeBindings(newBinds)) {
                case (st, (name, valueExpr)) =>
                  bindLetName(name, valueExpr, st)
              }
            }
        case TypedExpr.Recur(args, _, _) =>
          args.parTraverse_(checkExpr(currentPackage, _, wrappers))
        case TypedExpr.Literal(_, _, _) =>
          unitSt
        case TypedExpr.Match(arg, branches, tag) =>
          def checkBranchGuardAndExpr(
              branch: TypedExpr.Branch[Declaration]
          ): St[Unit] = {
            val bodyCheck =
              checkExpr(currentPackage, branch.expr, wrappers)

            def bodyWithGuardFacts: St[Unit] =
              withTemporarySmtState(bodyCheck)(
                addBranchGuardFacts(branch.guardNode, _)
              )

            branch.guardNode match {
              case Some(TypedExpr.BoolGuard(guardExpr)) =>
                checkExpr(currentPackage, guardExpr, wrappers) *>
                  bodyWithGuardFacts
              case Some(guard @ TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
                val innerGuardCheck =
                  guardOpt match {
                    case Some(innerGuard) =>
                      val checkInnerGuard =
                        checkExpr(currentPackage, innerGuard, wrappers)
                      withTemporarySmtState(checkInnerGuard)(
                        addPatternFactsAndBindings(argExpr, pattern, _)
                      )
                    case None             =>
                      unitSt
                  }

                // The guard pattern's names shadow outer names in the inner
                // guard and the body. As for a branch pattern, drop the
                // shadowed names' facts and derive new ones from the guard's
                // scrutinee. addPatternFactsAndBindings rebinds them for SMT.
                checkExpr(currentPackage, argExpr, wrappers) *>
                  bindingNames(pattern.names, guard.patternRegion)(
                    withTemporaryPatternProofs(argExpr, pattern)(
                      innerGuardCheck *> bodyWithGuardFacts
                    )
                  )
              case None                                      =>
                bodyCheck
            }
          }

          recurTag(currentPackage, arg, tag) match {
            case None =>
              // the arg can't use state, but cases introduce new bindings:
              val argRes = checkExpr(currentPackage, arg, wrappers)
              val optRes = getSt.flatMap { state =>
                // Each branch starts from the SMT state before the match.
                // One analysis of the match gives every branch's entry
                // state, in the order of `branches`.
                val entryStates: Eval[Vector[SmtBranchState]] =
                  state.currentSmt.map { smtState =>
                    matchBranchEntryStates(arg, branches, smtState)((_, st) => st)
                      .iterator
                      .toVector
                  }.memoize

                branches.toList.zipWithIndex.parTraverse_ {
                  case (branch, idx) =>
                    val withEntryState =
                      withSmtState(_.withSmt(entryStates.map(_(idx))))(
                        checkBranchGuardAndExpr(branch)
                      )
                    // a branch's pattern names are bound in its guard and
                    // body, not in the later branches
                    bindingNames(branch.pattern.names, tag.region)(
                      withTemporaryPatternProofs(
                        arg,
                        branch.pattern
                      )(withEntryState)
                    )
                }
              }
              argRes *> optRes
            case Some((recur, _)) =>
              // this is a state change
              getSt.flatMap {
                case TopLevel(_, _, _) | InRecurBranch(_, _, _, _) |
                    InDefRecurred(_, _, _) =>
                  failSt(RecursionCheck.UnexpectedRecur(recur.region))
                case ir @ InDef(
                      _,
                      defname,
                      typedArgs,
                      sourceArgs,
                      _,
                      _,
                      locals,
                      entryTerms,
                      pendingSmt,
                      _
                    ) =>
                  toSt(
                    getRecurTarget(
                      defname,
                      sourceArgs,
                      typedArgs,
                      entryTerms.value,
                      recur,
                      locals
                    )
                  ).flatMap {
                    target =>
                      val sourcePatterns = recur.cases.get.map(_.pattern).toList.toVector
                      val inrec = ir.setRecur(target, recur)
                      // Same order and length as `branches`. The source
                      // patterns' whole-value aliases of the targets are bound
                      // before the earlier branches' guards are read.
                      //
                      // The branches start from the state at the recur
                      // match, which is lowered only now: what was bound
                      // and tested on the way here from the def's entry
                      // holds in every branch of this call. The targets
                      // still name their parameters there, since a recur
                      // on a name a binder around it rebinds is rejected
                      // (see withLocals).
                      val entryStates =
                        matchBranchEntryStates(arg, branches, pendingSmt.value) {
                          (idx, st) =>
                            sourcePatterns
                              .lift(idx)
                              .fold(st)(bindSourcePatternAliases(inrec, _, st))
                        }

                      // Every branch starts from inrec, and ends back in
                      // it: nothing in a branch changes the InDefRecurred
                      // its InRecurBranch holds. A branch that fails
                      // leaves the state as it was, ir or inrec, and the
                      // match ends in inrec.
                      val endBranch: St[Unit] = setSt(inrec)

                      branches.toList.zip(entryStates.toList).parTraverse_ {
                        case (branch, entryState) =>
                          // The branches run after the recur, where
                          // localScope is no longer read (a second recur
                          // is an error), so their names need not be
                          // made local.
                          //
                          // The frames of the defs around this one see the
                          // branch as they see a branch of any match: the
                          // pattern's names shadow what they knew, and are
                          // parts of what the target is a part of.
                          // endBranch puts their proofs back.
                          val outerUpdate = patternProofUpdate(arg, branch.pattern)
                          val inBranch =
                            inrec.copy(inRec =
                              inrec.inRec.copy(outerFrames =
                                inrec.inRec.outerFrames.map { f =>
                                  f.withProofs(outerUpdate(f))
                                }
                              )
                            )
                          val beginBranch: St[Unit] =
                            setSt(
                              InRecurBranch(
                                inBranch,
                                branch.pattern,
                                proofsByTargetFromTyped(
                                  inrec.inRec.types,
                                  inrec.target,
                                  inrec.targetIsTuple,
                                  branch.pattern
                                ),
                                entryState
                              )
                            )
                          for {
                            _ <- checkForIllegalBindsSt(branch.pattern.names, tag.region)
                            _ <- beginBranch
                            _ <- checkBranchGuardAndExpr(branch)
                            _ <- endBranch
                          } yield ()
                      }
                  }
              }
          }
        }
      }

    private def checkExprV(
        currentPackage: PackageName,
        state: State,
        expr: TypedExpr[Declaration]
    ): Checked[Unit] =
      // Expression traversal uses StateT[Either, ...] because recur-state updates
      // are sequential; convert back to ValidatedNec at this API boundary.
      Validated.fromEither(
        checkExpr(currentPackage, expr, WrapperScope.Empty).as(()).runA(state)
      )

    private def collectArgGroupsAndBody(
        expr: TypedExpr[Declaration]
    ): Option[(NonEmptyList[NonEmptyList[(Bindable, Type)]], TypedExpr[
      Declaration
    ])] = {
      @annotation.tailrec
      def loop(
          curr: TypedExpr[Declaration],
          groupsRev: List[NonEmptyList[(Bindable, Type)]]
      ): Option[(NonEmptyList[NonEmptyList[(Bindable, Type)]], TypedExpr[
        Declaration
      ])] =
        curr match {
          case TypedExpr.Generic(_, in)     => loop(in, groupsRev)
          case TypedExpr.Annotation(in, _, _) => loop(in, groupsRev)
          case TypedExpr.AnnotatedLambda(args, body, _) =>
            loop(body, args :: groupsRev)
          case body =>
            NonEmptyList
              .fromList(groupsRev.reverse)
              .map((_, body))
        }

      loop(expr, Nil)
    }

    private def forwardedFunction(
        params: List[Bindable],
        body: TypedExpr[Declaration]
    ): Option[TypedExpr[Declaration]] =
      stripExprWrappers(body) match {
        case TypedExpr.App(fn, args, _, _) if args.length == params.length =>
          val forwards = params.iterator.zip(args.iterator).forall { case (name, arg) =>
            localNameOf(arg).contains(name)
          }
          stripExprWrappers(fn) match {
            case TypedExpr.Global(_, _, _, _) if forwards => Some(fn)
            case _ => None
          }
        case _ => None
      }

    private def directBuiltinAliasTarget(
        expr: TypedExpr[Declaration]
    ): Option[BuiltinOp] =
      lowerableBuiltinOp(expr)
        .orElse {
          collectArgGroupsAndBody(expr).flatMap { case (argGroups, body) =>
            val argNames = argGroups.iterator.flatMap(_.iterator.map(_._1)).toList
            forwardedFunction(argNames, body).flatMap(lowerableBuiltinOp)
          }
        }

    private def topLevelLowerableAliases(
        currentPackage: PackageName,
        lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])],
        initial: => SmtBranchState
    ): TopLevelLowerableAliases =
      lets.iterator.flatMap { case (name, rec, expr) =>
        if (rec.isRecursive) None
        else
          collectArgGroupsAndBody(expr).collect {
            case (NonEmptyList(params, Nil), body) =>
              // Classifying a binary helper lowers its body. Resolve all
              // dependencies through Eval first, including calls through
              // helpers of other types. Then lowering sees memoized results
              // instead of nesting .value down the call chain.
              val op = Eval.defer {
                val ready = body.globals.iterator.foldLeft(Eval.Unit) {
                  case (prev, (pack, nm: Bindable)) if pack == currentPackage =>
                    initial.topLevelLowerableAliases.get((pack, nm)) match {
                      // Eval.void can skip evaluation. Force the dependency.
                      case Some(dep) => prev.flatMap(_ => dep.boolOp.map(_ => ()))
                      case None      => prev
                    }
                  case (prev, _) => prev
                }
                ready.map(_ => resolvedBoolOp(expr, initial))
              }.memoize
              ((currentPackage, name), TopLevelAlias(params.map(_._1), body, op))
          }
      }.toMap

    private def topLevelBuiltinAliases(
        currentPackage: PackageName,
        lets: List[(Bindable, RecursionKind, TypedExpr[Declaration])]
    ): TopLevelBuiltinAliases =
      lets.iterator.flatMap { case (name, _, expr) =>
        directBuiltinAliasTarget(expr).map { op =>
          ((currentPackage, name), op)
        }
      }.toMap

    // The names among `names` that `exprs` use other than as the function
    // of a call, or that a binder in `exprs` rebinds. Every use in `exprs`
    // of a name that is not returned is a call of the value the name is
    // bound to around them, so every use of that value can be seen.
    //
    // `passes(fn, idx, name)` is whether `name` itself as argument `idx`
    // of a call of `fn` is not such a use (see flowSummaryFor).
    //
    // The expressions to visit are kept in a work list, so a deep body
    // does not use the stack.
    private def valueUsesOrRebinds(
        names: Set[Bindable],
        exprs: List[TypedExpr[Declaration]],
        passes: (TypedExpr[Declaration], Int, Bindable) => Boolean
    ): Set[Bindable] = {
      @annotation.tailrec
      def loop(
          todo: List[TypedExpr[Declaration]],
          found: Set[Bindable]
      ): Set[Bindable] =
        todo match {
          case Nil          => found
          case expr :: rest =>
            def binding(binders: List[Bindable]): Set[Bindable] =
              found ++ binders.iterator.filter(names)

            expr match {
              case TypedExpr.Generic(_, in)       => loop(in :: rest, found)
              case TypedExpr.Annotation(in, _, _) => loop(in :: rest, found)
              case TypedExpr.AnnotatedLambda(args, body, _) =>
                loop(body :: rest, binding(args.toList.map(_._1)))
              case TypedExpr.Local(nm, _, _)      =>
                // not the function of a call: those are not visited
                loop(rest, binding(nm :: Nil))
              case TypedExpr.Global(_, _, _, _) | TypedExpr.Literal(_, _, _) =>
                loop(rest, found)
              case TypedExpr.App(fn, args, _, _)  =>
                val fnTodo = if (localNameOf(fn).nonEmpty) rest else fn :: rest
                val argTodo =
                  args.toList.zipWithIndex.collect {
                    case (arg, idx)
                        if !localNameOf(arg).exists(passes(fn, idx, _)) =>
                      arg
                  }
                loop(argTodo ::: fnTodo, found)
              case TypedExpr.Let(arg, rhs, in, _, _) =>
                loop(rhs :: in :: rest, binding(arg :: Nil))
              case TypedExpr.Loop(args, body, _)  =>
                loop(
                  args.toList.map(_._2) ::: body :: rest,
                  binding(args.toList.map(_._1))
                )
              case TypedExpr.Recur(args, _, _)    =>
                loop(args.toList ::: rest, found)
              case TypedExpr.Match(arg, branches, _) =>
                val inBranches =
                  branches.toList.flatMap { branch =>
                    val inGuard =
                      branch.guardNode match {
                        case Some(TypedExpr.BoolGuard(guardExpr)) =>
                          guardExpr :: Nil
                        case Some(TypedExpr.MatchGuard(argExpr, _, guardOpt)) =>
                          argExpr :: guardOpt.toList
                        case None                                 => Nil
                      }
                    branch.expr :: inGuard
                  }
                loop(
                  arg :: inBranches ::: rest,
                  binding(branches.toList.flatMap(_.allBindings))
                )
            }
        }

      loop(exprs, Set.empty)
    }

    // `name` is a local def. Whether every use of it in `exprs` is a call
    // of it: it is never used as a value, and no binder has its name.
    private def isOnlyCalled(
        name: Bindable,
        exprs: List[TypedExpr[Declaration]]
    ): Boolean =
      valueUsesOrRebinds(Set(name), exprs, (_, _, _) => false).isEmpty

    // The check of the local def `fnname`, bound to `expr`, with what its
    // calls say of its parameters.
    //
    // A parameter of a local def is smaller than a target of a frame
    // around the def when every call of the def passes a smaller value
    // there. The def is only called (see isOnlyCalled, which the caller
    // has checked), so its calls are the applications of its name in its
    // scope and in its own body:
    //   - the calls in its scope were classified where they are, when the
    //     scope was checked: `atCallsInScope` is what was recorded then,
    //     for this def and for the tracked defs around it;
    //   - the body is checked with those facts assumed for its parameters,
    //     and its own calls of itself recorded. A fact a self call does
    //     not keep is dropped and the body is checked again, until the
    //     facts assumed are the facts every call keeps. Each round drops
    //     a fact, so this ends.
    // That is induction on the calls of the local def: the first is one of
    // the calls in its scope, and each later one is a call from a body
    // that ran with the facts.
    //
    // `state` is the state at the def, and `sourceArgPatterns` its
    // parameters as written, as for checkDef. `summaryInScope` is the flow
    // summary being recorded, if there is one, with what it had recorded
    // before the def's body was checked: each check of the body here
    // starts from that, so the summary ends with what the last one saw,
    // and it is put back when no check here stands.
    //
    // The result is the check of the body with the facts, or None when no
    // fact holds at every call: then the caller checks the body as
    // written. A check that is not valid has an error (see Checked) and
    // stopped there, so it has not seen every call and its facts need not
    // be a fixed point. The def is rejected all the same: a fact only adds
    // to what the frames around the def know, so a body that fails with
    // more facts assumed fails with fewer, and as written. A check that is
    // valid saw every call of the body.
    private def checkLocalDefWithParamFacts(
        currentPackage: PackageName,
        state: InDefState,
        fnname: Bindable,
        expr: TypedExpr[Declaration],
        sourceArgPatterns: Option[NonEmptyList[NonEmptyList[Pattern.Parsed]]],
        atCallsInScope: CallFacts,
        summaryInScope: Option[(FlowSummary, FlowSummary.Recorded)]
    ): Option[Checked[Unit]] = {
      val tracked = state.inDef.types.trackedCalls
      // A def inside the body may be tried more than once, and only the
      // records of a check that passed are kept: they are put back to
      // these when this one does not pass.
      val before = tracked.snapshot
      // Discard restrictions from speculative checks of this local def
      // just as we discard their call facts. Its own targets are fresh
      // on each attempt, only the enclosing frames need restoring.
      val outerOrders = state.frames.flatMap(_.inrec.target.toList).flatMap(_.orders)
        .map(o => (o, o.candidates))
      def restoreOrders(): Unit =
        outerOrders.foreach { case (orders, saved) => orders.restore(saved) }

      @annotation.tailrec
      def fixedPoint(facts: Set[ParamFact]): Option[Checked[Unit]] =
        if (facts.isEmpty) None
        else {
          restoreOrders()
          tracked.restore(atCallsInScope)
          summaryInScope.foreach { case (sum, inScope) => sum.restore(inScope) }
          val res =
            checkDef(
              currentPackage,
              state,
              fnname,
              expr,
              sourceArgPatterns,
              facts
            )
          val kept = tracked.factsOf(fnname).getOrElse(Set.empty)
          if (res.isInvalid || facts.subsetOf(kept)) Some(res)
          else fixedPoint(facts & kept)
        }

      val res = atCallsInScope.get(fnname).flatten.flatMap(fixedPoint)
      res match {
        case Some(passed) if passed.isValid =>
          // keep what the passing check recorded for the defs around this
          // one
          tracked.restore(tracked.snapshot - fnname)
        case _ =>
          restoreOrders()
          tracked.restore(before)
          summaryInScope.foreach { case (sum, recorded) => sum.restore(recorded) }
      }
      res
    }

    /*
     * Binds are not allowed to be recursive, only defs, so here we just make sure
     * none of the free variables of the pattern are used in expr.
     */
    private def checkDef(
        currentPackage: PackageName,
        state: State,
        fnname: Bindable,
        expr: TypedExpr[Declaration],
        sourceArgPatterns: Option[NonEmptyList[NonEmptyList[Pattern.Parsed]]],
        // what every call passes at the def's parameters (see State.inDef)
        paramFacts: Set[ParamFact]
    ): Checked[Unit] =
      collectArgGroupsAndBody(expr) match {
        case None                    =>
          checkExprV(currentPackage, state, expr)
        case Some((typedArgs, body)) =>
          checkDefBody(
            currentPackage,
            state,
            fnname,
            expr,
            typedArgs,
            body,
            sourceArgPatterns,
            paramFacts,
            None
          )
      }

    // The check of the def `fnname` given by `expr`, with parameters
    // `typedArgs` and body `body`, written at `state`.
    //
    // `summary` is set for a top-level def whose flow summary is recorded
    // while its body is checked (see FlowSummary).
    private def checkDefBody(
        currentPackage: PackageName,
        state: State,
        fnname: Bindable,
        expr: TypedExpr[Declaration],
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
        body: TypedExpr[Declaration],
        sourceArgPatterns: Option[NonEmptyList[NonEmptyList[Pattern.Parsed]]],
        paramFacts: Set[ParamFact],
        summary: Option[FlowSummary]
    ): Checked[Unit] = {
      val inheritedTypes =
        state match {
          case inDefState: InDefState =>
            inDefState.inDef.types
          case top: TopLevel         =>
            top.types
        }
      val sourceArgs = sourceArgsForDef(sourceArgPatterns, typedArgs)
      val nameArgs = sourceArgs.toList.flatMap(_.patternNames)
      val state0 = state.inDef(
        fnname,
        typedArgs,
        sourceArgs,
        DefSignature(expr.getType, body.getType),
        inheritedTypes,
        paramFacts
      )
      val state1 =
        summary match {
          case Some(sum) =>
            state0.copy(outerFrames =
              flowFrames(state0, typedArgs.head.toList, sum) :::
                state0.outerFrames
            )
          case None      => state0
        }
      checkForIllegalBinds(state, fnname :: nameArgs, body.tag.region) {
        // We start the body checker in `InDef`, and a successful run must
        // return to either `InDef` or `InDefRecurred` after any recur branch.
        Validated
          .fromEither(
            checkExpr(
              currentPackage,
              body,
              WrapperScope.Empty
            ).run(state1).value
          )
          .andThen { case (state2, _) =>
            successfulDefResult(
              fnname,
              expr,
              finalDefState(state2)
            )
          }
      }
    }

    // The summary to record for the top-level def `fnname` with parameters
    // `typedArgs` and body `body` (see FlowSummary), if it can have one.
    // `recursive` is whether its name in its body is the def itself.
    //
    // It has one parameter group, so a call of it is one application. Its
    // parameter names are different from each other and from its own, so
    // a name in the body is the parameter at one position. It has a
    // parameter that is not a function, to be a source, and a callback: a
    // parameter with a function type whose every use in the body is a call
    // of it, or, when the def is recursive, passing it at its own position
    // to the def.
    private def flowSummaryFor(
        currentPackage: PackageName,
        fnname: Bindable,
        recursive: Boolean,
        typedArgs: NonEmptyList[NonEmptyList[(Bindable, Type)]],
        body: TypedExpr[Declaration]
    ): Option[FlowSummary] =
      typedArgs.tail match {
        case Nil    =>
          val params = typedArgs.head.toList
          val names = fnname :: params.map(_._1)
          val fnParams: Map[Bindable, Int] =
            params.zipWithIndex.collect {
              case ((name, Type.Fun(_, _)), idx) => (name, idx)
            }.toMap
          if (
            fnParams.isEmpty || (fnParams.size == params.length) ||
            (names.distinct.lengthCompare(names.length) != 0)
          ) None
          else {
            val notCallbacks =
              valueUsesOrRebinds(
                fnParams.keySet,
                body :: Nil,
                (fn, idx, name) =>
                  recursive && fnParams.get(name).contains(idx) &&
                    localOrLocalPackageGlobalNameOf(currentPackage, fn)
                      .contains(fnname)
              )
            val callbacks = fnParams -- notCallbacks
            if (callbacks.isEmpty) None
            else
              Some(new FlowSummary(fnname, recursive, params.length, callbacks))
          }
        case _ :: _ => None
      }

    // The frames a top-level def carries while `summary` is recorded: one
    // for each of its parameters `params` that is not a function, in which
    // that parameter is the target. `inDef` is the def's entry state.
    private def flowFrames(
        inDef: InDef,
        params: List[(Bindable, Type)],
        summary: FlowSummary
    ): List[Frame] =
      params.zipWithIndex.collect {
        case ((name, tpe), idx) if !isFunctionType(tpe) =>
          Frame(
            FlowSource(inDef, RecurTargetItem(0, idx, name, tpe, None), summary),
            NonEmptyList.one(TargetProof.empty.withFact(name, ProvenRel.Equal))
          )
      }

    private def isFunctionType(tpe: Type): Boolean =
      tpe match {
        case Type.Fun(_, _) => true
        case _              => false
      }

    // The check of a top-level let, and the flows read from its body for
    // the lets after it (see TopLevel.withBodyFlows): empty unless it is a
    // def that passed, since only then was its body read to the end.
    //
    // A let that passed is then read for lints, its own and those of the
    // defs inside it. They are not found by the check: a lint must not
    // stop it, or hide an error after it (see Checked).
    //
    // The name of a def that is not recursive is, in its own body, the
    // binding before this one: `top` still has what that one recorded.
    def checkTopLevelLet(
        currentPackage: PackageName,
        top: TopLevel,
        name: Bindable,
        rec: RecursionKind,
        expr: TypedExpr[Declaration],
        sourceArgs: Option[NonEmptyList[NonEmptyList[Pattern.Parsed]]]
    ): (Res[Unit], List[ParamFlow]) = {
      val shouldCheckAsDef = sourceArgs.nonEmpty || rec.isRecursive
      val defParts =
        if (shouldCheckAsDef) collectArgGroupsAndBody(expr) else None
      defParts match {
        case Some((typedArgs, body)) =>
          val summary =
            flowSummaryFor(
              currentPackage,
              name,
              rec.isRecursive,
              typedArgs,
              body
            )
          val checked =
            checkDefBody(
              currentPackage,
              top,
              name,
              expr,
              typedArgs,
              body,
              sourceArgs,
              Set.empty,
              summary
            )
          val flows =
            if (checked.isValid) summary.fold(List.empty[ParamFlow])(_.flows)
            else Nil
          (
            withLints(
              checked,
              bindingAndNestedLints(SourceLintSyntax, currentPackage, name, expr)
            ),
            flows
          )
        case None                    =>
          (
            withLints(
              checkExprV(currentPackage, top, expr),
              nestedBindingLints(SourceLintSyntax, currentPackage, expr)
            ),
            Nil
          )
      }
    }

    // `checked`, or when it passed, `lints`: they are computed only then
    private def withLints(
        checked: Checked[Unit],
        lints: => List[RecursionCheck.Lint]
    ): Res[Unit] =
      checked.andThen { _ =>
        NonEmptyChain.fromSeq(lints).fold(unitValid: Res[Unit])(Validated.invalid)
      }
  }
}
