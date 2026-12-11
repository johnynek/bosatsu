package dev.bosatsu.rankn

import cats.{Eval, Id, Monad}
import cats.arrow.FunctionK
import cats.data.{Chain, NonEmptyChain, NonEmptyList}

import cats.syntax.all._

import dev.bosatsu.{
  Declaration,
  ExistentialLets,
  Expr,
  HasRegion,
  Identifier,
  Kind,
  ListUtil,
  PackageName,
  ParallelViaProduct,
  Pattern => GenPattern,
  Region,
  RecursionKind,
  TypedExpr,
  Variance
}

import scala.collection.immutable.SortedSet

import HasRegion.region

import Identifier.{Bindable, Constructor}
import scala.collection.immutable.SortedMap
import Declaration.MatchKind

/** The type inference/checking effect for Bosatsu's rank-n system.
  *
  * The core algorithm is a bidirectional, constraint-based system inspired by:
  * https://www.microsoft.com/en-us/research/publication/practical-type-inference-for-arbitrary-rank-types/
  *
  * We infer or check expressions against expected types, generate and solve
  * metavariables, and use subsumption checks to decide when coercions are safe.
  */
sealed abstract class Infer[+A] {
  import Infer.Error

  def run(env: Infer.Env): RefSpace[Either[Error, A]]

  final def map[B](fn: A => B): Infer[B] =
    Infer.Impl.Mapped(this, fn)

  final def flatMap[B](fn: A => Infer[B]): Infer[B] =
    Infer.Impl.FlatMap(this, fn)

  // Run but don't change any state
  def peek: Infer[Either[Error, A]] =
    Infer.Impl.Peek(this)

  final def mapEither[B](fn: A => Either[Error, B]): Infer[B] =
    Infer.Impl.MapEither(this, fn)

  final def mapError(fn: Error => Error): Infer[A] =
    Infer.Impl.MapError(this, fn)

  /** On an error, discard this computation's state changes, then run fn in the
    * state it started from. On success, keep its state changes as usual.
    */
  final def recoverWithReset[B >: A](fn: Error => Infer[B]): Infer[B] =
    Infer.Impl.RecoverWithReset(this, fn)

  /** recoverWithReset for only some failures: where `retry` gives another
    * computation for the error, the state is restored and that is run. Where it
    * gives None, this fails with the error and keeps the state changes made up
    * to it, as a failure outside any recovery does.
    *
    * That matters to what a rejected program is told. Checks that fail go on to
    * their siblings to report every error (parTraverse), and a sibling is
    * checked with what the failed check learned: in `f((1, "x"), "s")` for
    * `f: ((a, Int), a) -> Int`, the first argument makes `a` an Int, which is
    * why the second is wrong as well. Restoring the state of a failure that is
    * then reported anyway would forget that, and the second error with it.
    */
  final def retryWithReset[B >: A](retry: Error => Option[Infer[B]]): Infer[B] =
    Infer.Impl.RetryWithReset(this, retry)

  final def runVar(
      v: Map[Infer.Name, Type],
      tpes: Map[(PackageName, Constructor), Infer.Cons],
      kinds: Map[Type.Const.Defined, Kind],
      aliases: Map[Type.Const.Defined, TypeAlias[Kind.Arg]] = Map.empty
  ): RefSpace[Either[Error, A]] =
    Infer.Env.init(v, tpes, kinds, aliases).flatMap(run(_))

  final def runFully(
      v: Map[Infer.Name, Type],
      tpes: Map[(PackageName, Constructor), Infer.Cons],
      kinds: Map[Type.Const.Defined, Kind],
      aliases: Map[Type.Const.Defined, TypeAlias[Kind.Arg]] = Map.empty
  ): Either[Error, A] =
    runVar(v, tpes, kinds, aliases).run.value
}

/** Companion for the inference engine.
  *
  * Differences from the paper:
  *   - Generalized type application (TyApply) as a first-class type former.
  *   - Kinds include variance; kind subsumption is checked during inference.
  *   - Pattern matching with typed patterns and binding environments.
  *   - Existential types (skolemization + escape checks) integrated into
  *     inference.
  *   - Limited impredicativity via instantiation in some application/annotation
  *     paths to handle common practical cases, and a quick look at an
  *     application's arguments, which guesses its type parameters and then
  *     checks the arguments (see Impl.quickLookApply), after Serrano, Hage,
  *     Peyton Jones and Vytiniotis, "A Quick Look at Impredicativity":
  *     https://www.microsoft.com/en-us/research/publication/a-quick-look-at-impredicativity/
  */
object Infer {

  type Pattern = GenPattern[(PackageName, Constructor), Type]

  // Import our private implementation functions
  import Impl._

  implicit val inferMonad: Monad[Infer] =
    new Monad[Infer] {
      def pure[A](a: A) = Infer.pure(a)
      override def map[A, B](fa: Infer[A])(fn: A => B): Infer[B] =
        fa.map(fn)
      def flatMap[A, B](fa: Infer[A])(fn: A => Infer[B]): Infer[B] =
        fa.flatMap(fn)
      override def map2[A, B, Z](fa: Infer[A], fb: Infer[B])(
          fn: (A, B) => Z
      ): Infer[Z] =
        Map2(fa, fb, fn)
      override def ap[A, B](ff: Infer[A => B])(fa: Infer[A]): Infer[B] =
        Map2(ff, fa, (f, a) => f(a))
      override def product[A, B](fa: Infer[A], fb: Infer[B]): Infer[(A, B)] =
        Map2(fa, fb, (a, b) => (a, b))
      override def ap2[A, B, Z](ff: Infer[(A, B) => Z])(
          fa: Infer[A],
          fb: Infer[B]
      ): Infer[Z] =
        Map2(
          ff,
          Map2(fa, fb, (a: A, b: B) => (a, b)),
          (f, ab) => f(ab._1, ab._2)
        )
      override def productR[A, B](fa: Infer[A])(fb: Infer[B]): Infer[B] =
        Map2(fa, fb, (_, b) => b)
      def tailRecM[A, B](a: A)(fn: A => Infer[Either[A, B]]): Infer[B] =
        TailRecM(a, fn)
    }

  implicit val inferParallel: cats.Parallel[Infer] =
    new ParallelViaProduct[Infer] {
      def monad = inferMonad
      def parallelProduct[A, B](fa: Infer[A], fb: Infer[B]): Infer[(A, B)] =
        ParallelProduct(fa, fb)
    }

  /** The first element of the tuple are the the bound type vars for this type.
    * the next are constructor-local type vars, then constructor args, then the
    * defined type this creates
    */
  type Cons = (
      List[(Type.Var.Bound, Kind.Arg)],
      List[(Type.Var.Bound, Kind.Arg)],
      List[Type],
      Type.Const.Defined
  )
  type Name = (Option[PackageName], Identifier)

  /** What inference has unpacked from values of existential types.
    *
    * last is the id of the latest skolem made for a hidden type (see
    * newUnpackSkolem), or -1. Ids only grow, so an escape check can tell
    * whether a computation unpacked anything. patternBound has the ids of those
    * a pattern binds for a constructor's own type parameters, which a function
    * body doesn't pack again (see repackUnpacked). unpackedFrom maps the id of
    * each of these skolems to the types of the value it was unpacked from: the
    * hidden type can depend on anything free in them (see
    * freeTyVarsThroughUnpacks).
    */
  final case class Unpacks(
      last: Long,
      patternBound: SortedSet[Long],
      unpackedFrom: SortedMap[Long, List[Type]]
  )

  object Unpacks {
    val empty: Unpacks = Unpacks(-1L, SortedSet.empty, SortedMap.empty)
  }

  /** Which retry of a failed check inference is in, if any. A retry checks a
    * term again, so with a retry at each level of a nest of terms that fail,
    * the time would double with each level. So the retries inside one are
    * limited.
    */
  enum RetryScope derives CanEqual {

    /** In no retry. A quick look whose check fails falls back to the general
      * path (see Impl.quickLookOrElse), a match branch whose check fails is
      * inferred again to explain the error (Impl.checkBranch), a subtype check
      * that fails with its quantifiers in one order is tried in the other
      * (Impl.orElseOtherOrder), and a check that fails over hidden types is
      * tried with the variables of a quantifier at their bounds: a term
      * (Impl.retryTerm) or a judgment (Impl.retryJudgment).
      */
    case Outside

    /** In the general path that a failed quick look fell back to. A quick look
      * in here can't fall back again.
      */
    case QuickLookFallback

    /** In the inference of a failed match branch, whose only use is the type it
      * gives the error message. Neither retry happens in here: an explanation
      * in here would be discarded, and the only thing a fallback could change
      * is whether that type is found.
      */
    case BranchErrorExplanation

    /** In the second order of quantifiers tried for a term of type
      * `forall a. exists b. S` checked against `exists c. forall d. T`
      * (Impl.orElseOtherOrder). No retry happens in here, so a nest of such
      * checks that fail takes time at most quadratic in its depth.
      */
    case QuantifierOrder

    /** In the second check of a term against an existential over a function
      * type, with what each call hides moved into the function's result
      * (Impl.checkSigmaSkolemized). A term in here is checked that way at once.
      * Otherwise it is as AtBounds.
      */
    case PerCall

    /** In the retry of a term that failed over hidden types (Impl.retryTerm):
      * an application with the type parameters of its function at their bounds
      * (Impl.applyAtBounds), or a term checked against an existential with the
      * variables of that at theirs (Impl.checkAtBounds).
      *
      * The terms inside one are checked again in here, and one of them can need
      * a retry of its own. Each has it, once: what it came to is recorded
      * (Env.retries), and a term checked again after that is checked one way
      * (Impl.retryTerm says which). A judgment in here is derived as it is
      * outside any retry, since no term is checked inside a judgment, so its
      * own retries do not nest with these.
      */
    case AtBounds

    /** In the retry of a subtype judgment with the variables of a forall or an
      * exists at their bounds (Impl.retryJudgment: orAtBounds in
      * Impl.deriveSubtype, and Impl.termSubtype). No retry happens in here.
      */
    case JudgmentAtBounds

    /** In the last retry of such a judgment, made when the one in
      * JudgmentAtBounds failed over hidden types as well: a judgment inside it
      * needs a bound of its own. Nothing in here is tried twice. A judgment
      * that could be tried at its bounds outside any retry is instead derived
      * at them at once, where how its variables occur decides which bounds
      * (Impl.directBounds) and each variable faces only hidden types of the
      * other side (Impl.facesHidden; Impl.orAtBounds says why only then). So
      * every judgment is still derived once, and a nest of judgments that each
      * need a bound is derived in one pass.
      */
    case JudgmentAllAtBounds

    /** Whether a term in this scope can be checked again after it fails
      * (Impl.retryTerm, and the second try of a quick look in
      * Impl.quickLookOrElse).
      */
    def retriesTerms: Boolean =
      this match {
        case Outside | PerCall | AtBounds => true
        case QuickLookFallback | BranchErrorExplanation | QuantifierOrder |
            JudgmentAtBounds | JudgmentAllAtBounds =>
          false
      }

    /** Whether a term checked again in this scope is checked one way, where the
      * scope has seen it before (Env.retries). False outside any retry, where
      * each term is checked for the first time.
      */
    def remembersTerms: Boolean =
      this match {
        case PerCall | AtBounds => true
        case Outside | QuickLookFallback | BranchErrorExplanation |
            QuantifierOrder | JudgmentAtBounds | JudgmentAllAtBounds =>
          false
      }

    /** Whether a judgment in this scope can be derived again after it fails: at
      * its bounds (Impl.retryJudgment), or with its quantifiers in the other
      * order (Impl.orElseOtherOrder). These are the scopes a term can be
      * checked again in: no term is checked inside a judgment, so the retries
      * of a judgment do not nest with those of a term.
      */
    def retriesJudgments: Boolean = retriesTerms

    /** Whether a judgment in this scope is derived at its bounds at once. */
    def startsAtBounds: Boolean =
      this match {
        case JudgmentAllAtBounds => true
        case Outside | QuickLookFallback | BranchErrorExplanation |
            QuantifierOrder | PerCall | AtBounds | JudgmentAtBounds =>
          false
      }
  }

  /** One of the other ways a term is checked after its first check has failed
    * (Impl.retryTerm). It names the way, so that what is recorded for a term
    * means the same wherever it is read: the list of ways a term can be checked
    * is not the same in every scope.
    */
  enum RetryAttempt derives CanEqual {

    /** Against an existential over a function type, with what each call hides
      * moved into the function's result (Impl.checkSigmaSkolemized).
      */
    case PerCall

    /** With the variables of a quantifier at their bounds, as `choice` puts
      * them there: the type parameters of an applied function
      * (Impl.applyAtBounds), or the variables of an existential the term is
      * checked against (Impl.checkAtBounds).
      */
    case AtBounds(choice: BoundChoice)
  }

  object RetryAttempt {
    given cats.Eq[RetryAttempt] = cats.Eq.fromUniversalEquals
  }

  /** One of the ways to put the variables of a quantifier at their bounds
    * (Impl.boundChoices), named by what it does with a variable that occurs
    * both ways. A variable that occurs one way has the bound that way gives it
    * in all three.
    */
  enum BoundChoice derives CanEqual {

    /** A variable that occurs both ways is solved for. */
    case SolveBothWays

    /** A variable that occurs both ways is `exists x. x`. */
    case BothWaysAtTop

    /** A variable that occurs both ways is `forall x. x`. */
    case BothWaysAtBottom
  }

  /** A check of a term that can be made a second way after it fails, for
    * Env.retries.
    *
    * `kind` is which check it is, and `region` the region of the term, which is
    * what names a term from one check of it to the next, where its type and the
    * state around it are not the same.
    *
    * One term is checked against an existential more than once: a term checked
    * against `exists a. P[a]`, where P is an alias of another existential, is
    * checked against that one inside the first check, and a term checked
    * against a type at its bounds is checked against what is left of the
    * existential (Impl.checkAtBounds). Those are different checks, which need
    * different retries. `within` tells them apart: how each check of this term
    * that is around this one was being made, outermost first, None for its
    * first, ordinary way.
    */
  final case class RetrySite(
      kind: RetrySite.Kind,
      region: Region,
      within: List[Option[RetryAttempt]]
  )

  object RetrySite {
    enum Kind derives CanEqual {

      /** An application whose quick look can fall back to the general path
        * (Impl.quickLookOrElse).
        */
      case QuickLook

      /** An application that can be checked with the type parameters of its
        * function at their bounds (Impl.applyAtBounds).
        */
      case Application

      /** A term checked against an existential, which can be checked with what
        * each call hides moved into a function's result, or with the variables
        * of the existential at their bounds (Impl.checkSigmaSkolemized).
        */
      case Existential
    }

    // an order on the ways a check is made, for the one on sites
    private def code(how: Option[RetryAttempt]): Int =
      how match {
        case None                                => -2
        case Some(RetryAttempt.PerCall)          => -1
        case Some(RetryAttempt.AtBounds(choice)) => choice.ordinal
      }

    given cats.Order[RetrySite] =
      cats.Order.by(site =>
        (site.kind.ordinal, site.region, site.within.map(code))
      )
    given Ordering[RetrySite] = cats.Order[RetrySite].toOrdering
  }

  /** What the retries of a term came to (Env.retries). */
  enum RetryOutcome derives CanEqual {

    /** The term checked by `attempt`. `inRetry` says whether that was inside a
      * retry of something around it, or outside any, where the types around the
      * term can still be other than a retry gives them.
      */
    case Checked(attempt: RetryAttempt, inRetry: Boolean)

    /** Inside a retry, no attempt checked, or the one that had checked before
      * did not when it was made again.
      */
    case Failed
  }

  class Env private (
      val uniq: Ref[Long],
      /** What inference has unpacked from values of existential types (see
        * newUnpackSkolem and Infer.Unpacks).
        */
      val unpacks: Ref[Unpacks],
      /** What the retries of each term came to, for a term that failed its
        * first check inside a retry or was retried outside one (see RetrySite
        * and RetryOutcome).
        *
        * A retry checks again every term inside the one it retries. A term in
        * here is then checked one way, by what is recorded for it, so that each
        * term has its own retries once however many retries are made around it
        * (Impl.retryTerm says why that is enough to keep the time a polynomial
        * in the depth of a nest). This only says what to try: a term is given a
        * type by a check like any other.
        *
        * Two terms can have one region, as the terms a piece of syntax is
        * expanded to can. They then share what is recorded. The cost is that
        * inside a retry one of them can be checked the way the other needed,
        * and where that fails it is checked the ordinary way, or as if nothing
        * were recorded where the record was made outside any retry
        * (Impl.retryTerm).
        *
        * Undoing a failed check keeps what it added here
        * (Impl.RecoverWithReset, Impl.RetryWithReset): the checks made after it
        * are the ones that read it.
        */
      val retries: Ref[SortedMap[RetrySite, RetryOutcome]],
      /** The innermost check of a term against an existential that inference is
        * inside, with how that check is being made as the last item of its
        * `within` (see RetrySite). None outside any.
        */
      val checking: Option[RetrySite],
      val vars: Map[Name, Type],
      /** The entries of `vars` whose types are open: they contain a meta
        * variable or a free type variable (including skolems).
        *
        * Escape checks and generalization only look for metas and free type
        * variables in the environment, and a closed type can never gain one:
        * zonking only replaces metas. Most of the environment is closed (the
        * types of imported values, constructors and inferred top-level values),
        * so those checks scan this map instead of `vars`, which keeps them from
        * costing time proportional to everything in scope.
        */
      val openVars: Map[Name, Type],
      val typeCons: Map[(PackageName, Constructor), Cons],
      val variances: Map[Type.Const.Defined, Kind],
      val aliases: Map[Type.Const.Defined, TypeAlias[Kind.Arg]],
      /** The level new metas get: the number of existential scopes (see
        * Type.Meta) around this point of inference.
        */
      val level: Int,
      /** Which retry of a failed check this is in (see RetryScope).
        */
      val retryScope: RetryScope,
      /** Whether this is inside the retry of a term at bounds
        * (RetryScope.AtBounds), at any depth: `retryScope` only names the
        * innermost retry. In there a variable can have the type `forall x. x`
        * or `exists x. x` that nobody wrote (see Impl.instDataCon for what that
        * rules out).
        */
      val underBounds: Boolean
  ) {

    def this(
        uniq: Ref[Long],
        unpacks: Ref[Unpacks],
        retries: Ref[SortedMap[RetrySite, RetryOutcome]],
        vars: Map[Name, Type],
        typeCons: Map[(PackageName, Constructor), Cons],
        variances: Map[Type.Const.Defined, Kind],
        aliases: Map[Type.Const.Defined, TypeAlias[Kind.Arg]]
    ) =
      this(
        uniq,
        unpacks,
        retries,
        checking = None,
        vars,
        vars.filter { case (_, t) => Env.isOpen(t) },
        typeCons,
        variances,
        aliases,
        level = 0,
        retryScope = RetryScope.Outside,
        underBounds = false
      )

    override def toString() =
      s"Env($uniq, $vars, $typeCons, $variances, $aliases, $level, $retryScope)"

    def addVars(vt: NonEmptyList[(Name, Type)]): Env = {
      // later bindings shadow earlier ones, in vt and in vars
      val open = vt.foldLeft(openVars) { case (acc, nt @ (n, t)) =>
        if (Env.isOpen(t)) acc + nt else acc - n
      }
      new Env(
        uniq,
        unpacks,
        retries,
        checking,
        vars = (vars + vt.head) ++ vt.tail,
        open,
        typeCons,
        variances,
        aliases,
        level,
        retryScope,
        underBounds
      )
    }

    /** This environment inside a new existential scope. */
    def deeper: Env =
      new Env(
        uniq,
        unpacks,
        retries,
        checking,
        vars,
        openVars,
        typeCons,
        variances,
        aliases,
        level + 1,
        retryScope,
        underBounds
      )

    /** This environment inside a retry of a failed check (see RetryScope).
      */
    def inRetry(scope: RetryScope): Env =
      new Env(
        uniq,
        unpacks,
        retries,
        checking,
        vars,
        openVars,
        typeCons,
        variances,
        aliases,
        level,
        scope,
        underBounds || (scope == RetryScope.AtBounds)
      )

    /** This environment inside the check that `site` names, which is of a term
      * against an existential (see `checking`).
      */
    def inSite(site: RetrySite): Env =
      new Env(
        uniq,
        unpacks,
        retries,
        Some(site),
        vars,
        openVars,
        typeCons,
        variances,
        aliases,
        level,
        retryScope,
        underBounds
      )

    /** The site of a check of kind `kind` of the term at `region`: inside the
      * checks of that same term that inference is in now.
      */
    def siteOf(kind: RetrySite.Kind, region: Region): RetrySite =
      RetrySite(
        kind,
        region,
        checking
          .filter(_.region === region)
          .fold(List.empty[Option[RetryAttempt]])(_.within)
      )

    @annotation.tailrec
    final def normalizeAliasHead(t: Type): Type =
      if (aliases.isEmpty) t
      else
        Type.unapplyAll(t) match {
          case (
                Type.TyConst(tc @ Type.Const.Defined(_, _)),
                args
              ) =>
            aliases.get(tc) match {
              case Some(alias) =>
                alias.expandWith(args) match {
                  case Some(t1) if t1 != t =>
                    normalizeAliasHead(t1)
                  case _ =>
                    t
                }
              case None =>
                t
            }
          case _ =>
            t
        }

    /** The type the alias at the head of t stands for, with any alias at the
      * head of that expanded too (normalizeAliasHead), or None if the head of t
      * is not an alias.
      */
    final def expandAliasHead(t: Type): Option[Type] =
      Type.unapplyAll(t) match {
        case (Type.TyConst(tc @ Type.Const.Defined(_, _)), args) =>
          aliases.get(tc).flatMap(_.expandWith(args)).map(normalizeAliasHead)
        case _ => None
      }

    /** t with the alias at the head of each quantifier's body in its prefix
      * expanded, or None if there is none. Such an alias continues the prefix:
      * with `type Poly = forall a. a -> a`, `exists t0. Poly` is
      * `exists t0. forall a. a -> a`. The alias at the root of t is not
      * expanded: callers have done that (normalizeAliasHead).
      */
    final def expandPrefixAliases(t: Type): Option[Type] = {
      @annotation.tailrec
      def loop(
          t: Type,
          outer: List[Type.QuantifierBlock],
          expanded: Boolean
      ): Option[Type] =
        t match {
          case quant: (Type.ForAll | Type.Exists) =>
            val (blocks, body) = Type.prefix(quant)
            expandAliasHead(body) match {
              case Some(next) => loop(next, outer ::: blocks, expanded = true)
              case None       =>
                Option.when(expanded)(
                  Type.quantifyPrefix(outer ::: blocks, body)
                )
            }
          case rho => Option.when(expanded)(Type.quantifyPrefix(outer, rho))
        }

      if (aliases.isEmpty) None else loop(t, Nil, expanded = false)
    }

    /** True if the prefix of ex, with its aliases expanded, has a forall, which
      * is under its leading exists, as in `exists a. forall b. T`. A term of
      * type `forall c. exists e. S` can then be checked against ex in two
      * orders, and neither proves all the other does (see
      * Impl.orElseOtherOrder).
      */
    final def forallUnderExists(ex: Type.Exists): Boolean =
      Type
        .prefix(expandPrefixAliases(ex).getOrElse(ex))
        ._1
        .exists(_._1 == Type.Quantifier.Universal)

    /** True if l and r are one type once the aliases in their prefixes are
      * expanded (expandPrefixAliases), which the proof checker accepts as Same.
      * Normalizing drops a binder its body doesn't use, so
      * `forall t6. exists t5. t6 -> t6` and `exists t0. Poly` are one type, but
      * only once Poly is expanded.
      */
    final def sameThroughPrefixAliases(l: Type, r: Type): Boolean =
      (expandPrefixAliases(l), expandPrefixAliases(r)) match {
        case (None, None) => false
        case (l1, r1)     => l1.getOrElse(l).sameAs(r1.getOrElse(r))
      }

    /** The ForAll that the alias at the head of t expands to, if it is one.
      *
      * Aliases are transparent, so `type Poly = forall a. a -> a` is spelled as
      * a Rho but stands for a sigma type: it is instantiated and skolemized as
      * its expansion.
      */
    final def forAllAliasExpansion(t: Type): Option[Type.ForAll] =
      if (aliases.isEmpty) None
      else
        normalizeAliasHead(t) match {
          case fa: Type.ForAll => Some(fa)
          case _               => None
        }

    /** The existential at the root of t, once the alias at its head, if any, is
      * expanded.
      */
    final def existsAtRoot(t: Type): Option[Type.Exists] =
      normalizeAliasHead(t) match {
        case ex: Type.Exists => Some(ex)
        case _               => None
      }

    final def normalizeAliasesDeep(t: Type): Type =
      if (aliases.isEmpty) t
      else Type.rewriteDeep(normalizeAliasHead)(t)

    /** True if no forall or exists is written in t, in the body of an alias it
      * names, in the body of an alias that body names, and so on. No quantifier
      * is written in a Tau, but it can name an alias of a quantified type, as
      * `Int -> Poly` does for `type Poly = forall a. a -> a` (see Type.Tau). A
      * meta is only solved to a tau this holds for (see unifyRho and unifyTau),
      * spelled as it is.
      *
      * This checks the aliases t names, and expands none of them:
      *   - A meta can have a higher kind, and an alias given fewer arguments
      *     than it has parameters is a type lambda, which Type has no other way
      *     to write. With `type Wrap[a] = forall b. b -> a`, `Wrap` has kind
      *     `* -> *` and is `λa. forall b. b -> a`, so a meta solved to it would
      *     stand for a forall once applied. Its body has a forall, so `Wrap`
      *     fails, whatever it is applied to.
      *   - Every argument is checked, even one the alias's body drops: with
      *     `type Const[a] = Int`, `List[Const[Poly]]` fails, though it is
      *     `List[Int]`. That only refuses a meta a type it could have held,
      *     which is safe, and keeps this from expanding anything.
      *   - It looks at each alias's body once, so it takes time linear in t and
      *     the bodies it reaches. Expanding would not: with
      *     `type P2[a] = (a, a)`, `type P4[a] = P2[P2[a]]`, and so on, each
      *     alias squares the size of the one before.
      */
    final def isTauThroughAliases(t: Type.Tau): Boolean =
      aliases.isEmpty || !namesQuantifier(t, forallsToo = true)

    /** True if an exists is written in t, in the body of an alias it names, in
      * the body of an alias that body names, and so on. As isTauThroughAliases,
      * this expands no alias, so it holds for `List[Const[Hidden]]`, for
      * `type Const[a] = Int` and `type Hidden = exists a. (a, a -> Int)`,
      * though that is `List[Int]`.
      */
    final def namesExists(t: Type): Boolean =
      namesQuantifier(t, forallsToo = false)

    // true if an exists, or a forall when forallsToo, is written in t, in
    // the body of an alias it names, and so on, looking at each alias's
    // body once
    private def namesQuantifier(t: Type, forallsToo: Boolean): Boolean = {
      @annotation.tailrec
      def loop(ts: List[Type], seen: Set[Type.Const.Defined]): Boolean =
        ts match {
          case Nil                        => false
          case Type.Exists(_, _) :: _     => true
          case Type.ForAll(_, in) :: rest =>
            if (forallsToo) true else loop(in :: rest, seen)
          case Type.TyApply(on, arg) :: rest =>
            loop(on :: arg :: rest, seen)
          case Type.TyConst(tc @ Type.Const.Defined(_, _)) :: rest
              if !seen(tc) =>
            aliases.get(tc) match {
              case Some(alias) => loop(alias.rhs :: rest, seen + tc)
              case None        => loop(rest, seen)
            }
          case (_: Type.Leaf) :: rest => loop(rest, seen)
        }

      loop(t :: Nil, Set.empty)
    }

    /** True if unification can solve a meta to t. The meta cases of unifyRho
      * and unifyTau see t with the alias at its head expanded, and take it only
      * if that is a tau isTauThroughAliases holds for. With
      * `type Const[a] = Int` and `type Poly = forall a. a -> a`, a meta can
      * hold `Const[Poly]`, which is Int at its head, but not
      * `List[Const[Poly]]`, `Poly`, or `Wrap` for
      * `type Wrap[a] = forall b. b -> a`.
      */
    final def metaCanHold(t: Type): Boolean =
      normalizeAliasHead(t) match {
        case Type.Tau(tau) => isTauThroughAliases(tau)
        case _             => false
      }

    /** True if t has, at a place under an invariant type argument, a type no
      * meta can hold (metaCanHold), as `Inv[Int -> Poly]` has `Int -> Poly`,
      * for `struct Inv[a](get: a, put: a -> Int)`, and names no quantifier at
      * any other place.
      *
      * Subsumption unifies the types at an invariant place, and unification
      * only solves a meta to a type it can hold. So checking t against a meta
      * fails, and no type a meta can hold is a supertype of t, unless the type
      * at that place equals one, as `forall a. Int` equals `Int`.
      *
      * With no quantifier at another place, skolemize leaves t as it is, and
      * List[t] too, since it only moves the quantifiers on covariant paths. So
      * checking each item of a list literal against List[t] doesn't skolemize,
      * zonk and unskolemize the rest of the list again, which would take time
      * quadratic in its length, as for `(Inv[Int -> Poly], Poly)` or
      * `forall b. Inv[b -> Poly]`.
      *
      * Like isTauThroughAliases, this expands no alias. It walks t outside its
      * invariant places, and the bodies of the aliases t names, each once, by
      * the variances of their kinds, so it takes time linear in t and those
      * bodies, apart from the metaCanHold checks. An application whose
      * variances it doesn't know, as of a type variable, counts as a quantifier
      * at another place.
      */
    final def polytypeOnlyAtInvariantPlaces(t: Type): Boolean = {
      // found: an invariant place has a type no meta can hold
      @annotation.tailrec
      def loop(
          ts: List[Type],
          seen: Set[Type.Const.Defined],
          found: Boolean
      ): Boolean =
        ts match {
          case Nil                                   => found
          case (_: (Type.ForAll | Type.Exists)) :: _ => false
          case (ap @ Type.TyApply(_, _)) :: rest     =>
            val (on, args) = Type.unapplyAll(ap)
            val kindArgs = getKindOpt(on).fold(Nil)(_.toArgs)
            if (kindArgs.lengthCompare(args) < 0) false
            else {
              val places = kindArgs.zip(args)
              val found1 = found || places.exists {
                case (Kind.Arg(v, _), arg) =>
                  (v == Variance.Invariant) && !metaCanHold(arg)
              }
              // the type at an invariant place is not walked: if a meta
              // can hold it, it names no quantifier
              val others = places.collect {
                case (Kind.Arg(v, _), arg) if v != Variance.Invariant => arg
              }
              loop(on :: others ::: rest, seen, found1)
            }
          case Type.TyConst(tc @ Type.Const.Defined(_, _)) :: rest
              if !seen(tc) =>
            aliases.get(tc) match {
              case Some(alias) => loop(alias.rhs :: rest, seen + tc, found)
              case None        => loop(rest, seen, found)
            }
          case (_: Type.Leaf) :: rest => loop(rest, seen, found)
        }

      loop(t :: Nil, Set.empty, false)
    }

    private val kindCache: Type => Either[Region => Error, Kind] =
      Type.kindOf[Region => Error](
        b => { region =>
          Error.UnknownKindOfVar(Type.TyVar(b), region, "unbound variable")
        },
        ap => { region =>
          Error.KindCannotTyApply(ap, region)
        },
        (ap, cons, rhs) => { region =>
          Error.KindInvalidApply(ap, cons, rhs, region)
        },
        { case Type.TyConst(const) =>
          val d = const.toDefined
          variances.get(d) match {
            case Some(ks) => Right(ks)
            case None     => Left(region => Error.UnknownDefined(d, region))
          }
        }
      )

    def getKindOpt(t: Type): Option[Kind] =
      kindCache(t).toOption

    def getKind(t: Type, region: Region): Either[Error, Kind] =
      kindCache(t).leftMap { err =>
        err(region)
      }
  }

  object Env {
    def init(
        vars: Map[Name, Type],
        tpes: Map[(PackageName, Constructor), Cons],
        kinds: Map[Type.Const.Defined, Kind],
        aliases: Map[Type.Const.Defined, TypeAlias[Kind.Arg]]
    ): RefSpace[Env] =
      for {
        uniq <- RefSpace.newRef(0L)
        unpacks <- RefSpace.newRef(Unpacks.empty)
        retries <- RefSpace.newRef(SortedMap.empty[RetrySite, RetryOutcome])
      } yield new Env(uniq, unpacks, retries, vars, tpes, kinds, aliases)

    /** True if t has a meta variable or a free type variable (including
      * skolems), so it can matter to escape checks and generalization.
      */
    private[rankn] def isOpen(t: Type): Boolean =
      t.containsMeta || Type.freeTyVars(t :: Nil).nonEmpty
  }

  def getEnv: Infer[Map[Name, Type]] = GetEnv.map(_.vars)

  /** The variables in scope whose types are open (see Env.openVars). */
  def getOpenEnv: Infer[Map[Name, Type]] = GetEnv.map(_.openVars)

  def lift[A](rs: RefSpace[A]): Infer[A] =
    Lift(rs.map(Right(_)))

  def fail(err: Error): Infer[Nothing] =
    Lift(RefSpace.pure(Left(err)))

  def pure[A](a: A): Infer[A] =
    Lift(RefSpace.pure(Right(a)))

  val unit: Infer[Unit] = pure(())

  // Fails if v is not in the env
  def lookupVarType(v: Name, reg: Region): Infer[Type] =
    getEnv.flatMap { env =>
      env.get(v) match {
        case None    => fail(Error.VarNotInScope(v, env, reg))
        case Some(t) => pure(t)
      }
    }

  sealed abstract class Error

  object Error {
    sealed abstract class Single extends Error

    enum Direction derives CanEqual {
      case ExpectLeft
      case ExpectRight

      def flip: Direction =
        this match {
          case ExpectLeft  => ExpectRight
          case ExpectRight => ExpectLeft
        }
    }

    sealed abstract class MismatchSite
    object MismatchSite {
      case class AppArg(
          functionName: Option[(Option[PackageName], Bindable)],
          functionType: Type,
          expectedArgType: Type,
          argIndex: Int,
          argCount: Int,
          functionRegion: Region,
          argumentRegion: Region,
          callRegion: Region
      ) extends MismatchSite

      case class MatchPattern(
          pattern: Pattern,
          expectedScrutineeType: Type,
          foundPatternType: Type,
          scrutineeRegion: Region,
          patternRegion: Region
      ) extends MismatchSite

      case class MatchBranchResult(
          expectedResultType: Type,
          inferredResultType: Option[Type],
          scrutineeRegion: Region,
          patternRegion: Region,
          branchRegion: Region
      ) extends MismatchSite
    }

    /** These are errors in the ability to type the code Generally these cannot
      * be caught by other phases
      */
    sealed abstract class TypeError extends Single

    case class NotUnifiable(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region,
        direction: Direction
    ) extends TypeError
    case class KindInvalidApply(
        typeApply: Type.TyApply,
        leftK: Kind.Cons,
        rightK: Kind,
        region: Region
    ) extends TypeError
    case class KindExpectedType(
        tpe: Type,
        kind: Kind.Cons,
        region: Region
    ) extends TypeError
    case class KindMismatch(
        target: Type,
        targetKind: Kind,
        source: Type,
        sourceKind: Kind,
        targetRegion: Region,
        sourceRegion: Region
    ) extends TypeError
    case class KindCannotTyApply(ap: Type.TyApply, region: Region)
        extends TypeError
    case class UnknownDefined(tpe: Type.Const.Defined, region: Region)
        extends TypeError
    case class NotPolymorphicEnough(
        tpe: Type,
        in: Expr[?],
        badTvs: NonEmptyList[Type],
        reg: Region
    ) extends TypeError

    /** A hidden type of an existential value unpacked inside a function body,
      * or inside a type argument (the arguments and result of a function type,
      * or the items of a List), escaped into the type `into` outside it. Each
      * of the values unpacked there, one per call or per item, can hide a
      * different type, so no one type outside can name it.
      */
    case class ExistentialEscape(
        escaped: NonEmptyList[Type],
        into: Type,
        region: Region
    ) extends TypeError

    /** The meta `meta` would be solved to a type that names the hidden types
      * `hidden`, each of which belongs to a value whose type mentions `meta`.
      * With `v: forall k. exists a. T[k, a]`, using v instantiates k and gives
      * a value of `exists a. T[?k, a]`, whose hidden type is only chosen once
      * ?k is. So ?k can't be that hidden type (issue #2588).
      */
    case class HiddenTypeCycle(
        hidden: NonEmptyList[Type],
        meta: Type.Meta,
        region: Region
    ) extends TypeError
    case class SubsumptionCheckFailure(
        inferred: Type,
        declared: Type,
        infRegion: Region,
        decRegion: Region,
        badTvs: NonEmptyList[Type],
        direction: Direction
    ) extends TypeError
    // this sounds internal but can be due to an infinite type attempted to be defined
    case class UnexpectedMeta(
        m: Type.Meta,
        in: Type,
        left: Region,
        right: Region
    ) extends TypeError
    case class ArityMismatch(
        leftArity: Int,
        leftRegion: Region,
        rightArity: Int,
        rightRegion: Region
    ) extends TypeError
    case class ConstructorArityMismatch(
        constructorName: (Option[PackageName], Constructor),
        expectedArity: Int,
        foundArity: Int,
        region: Region
    ) extends TypeError
    case class ArityTooLarge(arity: Int, maxArity: Int, region: Region)
        extends TypeError

    case class ContextualTypeError(
        site: MismatchSite,
        direction: Direction,
        cause: TypeError
    ) extends TypeError

    /** These are errors that prevent typing due to unknown names, They could be
      * caught in a phase that collects all the naming errors
      */
    sealed abstract class NameError extends Single

    // This could be a user error if we don't check scoping before typing
    case class VarNotInScope(
        varName: Name,
        vars: Map[Name, Type],
        region: Region
    ) extends NameError
    // This could be a user error if we don't check scoping before typing
    case class UnexpectedBound(
        v: Type.Var.Bound,
        in: Type,
        rb: Region,
        rt: Region
    ) extends NameError
    case class UnknownConstructor(
        name: (PackageName, Constructor),
        region: Region,
        env: Env
    ) extends NameError {
      def knownConstructors: List[(PackageName, Constructor)] =
        env.typeCons.keys.toList.sorted
    }
    case class UnionPatternBindMismatch(
        pattern: Pattern,
        names: NonEmptyList[List[Identifier.Bindable]],
        region: Region
    ) extends NameError

    /** These can only happen if the compiler has bugs at some point
      */
    sealed abstract class InternalError extends Single {
      def message: String
      def region: Region
    }
    case class ExpectedRho(tpe: Type, context: String, region: Region)
        extends InternalError {
      // $COVERAGE-OFF$ we don't test these messages, maybe they should be removed
      def message = {
        val tpeStr = Type.fullyResolvedDocument.document(tpe).render(80)
        s"expected $tpeStr to be a Type.Rho, at $context"
      }
      // $COVERAGE-ON$ we don't test these messages, maybe they should be removed
    }

    /** A branch of a match that was checked against `expected` came back with
      * the type `found`, both read with the witnesses that branch gave the
      * hidden types of the match (see Impl.packBranches). `region` is the body
      * of that branch.
      *
      * The program may be fine: this says the compiler could not build the
      * proof that it is. So the message says how to write the match so that its
      * branches are not merged: checked against `exists a. T`, each branch
      * packs on its own (SubtypeHuntRegressionTest pins that).
      */
    case class BranchNotAtCheckedType(
        found: Type,
        expected: Type,
        region: Region
    ) extends InternalError {
      def message = {
        val tmap = Type.fullyResolvedDocument
        "compiler bug: this branch of a match has the type\n" +
          s"  ${tmap.document(found).render(80)}\n" +
          "but it was checked against\n" +
          s"  ${tmap.document(expected).render(80)}\n" +
          "The match is used at a type that hides a type (exists), and its branches " +
          "don't agree on the type that is hidden. Please report this. Rewriting the " +
          "code may avoid it: give the match a name annotated with a type that hides " +
          "the type itself (x: exists a. ... = match ...), and use that name where the " +
          "match was. Each branch is then checked against the whole exists type."
      }
    }

    case class UnknownKindOfVar(tpe: Type, region: Region, mess: String)
        extends InternalError {
      // $COVERAGE-OFF$ we don't test these messages, maybe they should be removed
      def message = {
        val tpeStr = Type.fullyResolvedDocument.document(tpe).render(80)
        s"unknown type variable $tpeStr: $mess at ${region.show}"
      }
      // $COVERAGE-ON$ we don't test these messages, maybe they should be removed
    }

    // here is when we have more than one error
    case class Combine(left: Error, right: Error) extends Error {
      private def flatten(
          errs: NonEmptyList[Error],
          acc: Chain[Single]
      ): NonEmptyChain[Single] =
        errs match {
          case NonEmptyList(s: Single, tail) =>
            tail match {
              case Nil =>
                NonEmptyChain.fromChainAppend(acc, s)
              case h :: t =>
                flatten(NonEmptyList(h, t), acc :+ s)
            }
          case NonEmptyList(Combine(a, b), tail) =>
            flatten(NonEmptyList(a, b :: tail), acc)
        }

      lazy val flatten: NonEmptyChain[Single] =
        flatten(NonEmptyList(left, right :: Nil), Chain.empty)
    }
  }

  /** This is where the internal implementation goes. It is here to make it easy
    * to make one block private and not do so on every little helper function
    */
  private object Impl {

    /** The mode of typeCheckRho, which sets what it returns: checking against a
      * rho gives an expression of that type, and inferring gives an expression
      * along with the rho type inferred for it.
      */
    sealed abstract class Expected[R[_]] {

      /** The type of the rho that check mode holds, which fold passes to check.
        * typeCheckRho needs it in weak prenex form for its lambda and match
        * cases, so it takes an
        * `Expected[R] { type CheckRho <: WeakPrenex.Rho }`. applyRhoExpect only
        * uses instSigma, so it takes any Expected, such as the Check that
        * checkApplyRho makes for an annotation that checkApply does not
        * skolemize.
        */
      type CheckRho <: Type.Rho

      /** Instantiate sigma into this mode: the result coerces an expression of
        * type sigma.
        */
      def instSigma(sigma: Type, r: Region): Infer[Subsumption[R]]

      /** Check against the expected type, or infer, depending on the mode.
        */
      def fold[A](infer: => Infer[Expected.Inferred[A]])(
          check: (CheckRho, Region) => Infer[TypedExpr.Rho[A]]
      ): Infer[R[A]]

      /** The rho check mode checks against, or None when inferring.
        */
      def checkedRho: Option[Type.Rho]

      /** Rebuild the expression of a result, keeping any inferred type.
        */
      def mapExpr[A, B](ra: R[A])(
          fn: TypedExpr.Rho[A] => TypedExpr.Rho[B]
      ): R[B]
    }

    object Expected {
      type Inferred[A] = (TypedExpr.Rho[A], Type.Rho)

      final case class Check[P <: Type.Rho](rho: P, region: Region)
          extends Expected[TypedExpr.Rho] {
        type CheckRho = P

        def instSigma(
            sigma: Type,
            r: Region
        ): Infer[Subsumption[TypedExpr.Rho]] =
          subsCheckRho(sigma, rho, r, region, Error.Direction.ExpectRight)

        def fold[A](infer: => Infer[Inferred[A]])(
            check: (CheckRho, Region) => Infer[TypedExpr.Rho[A]]
        ): Infer[TypedExpr.Rho[A]] =
          check(rho, region)

        def checkedRho: Option[Type.Rho] = Some(rho)

        def mapExpr[A, B](ra: TypedExpr.Rho[A])(
            fn: TypedExpr.Rho[A] => TypedExpr.Rho[B]
        ): TypedExpr.Rho[B] =
          fn(ra)
      }

      case object Inf extends Expected[Inferred] {
        // inferring never checks against a rho
        type CheckRho = Nothing

        def instSigma(
            sigma: Type,
            r: Region
        ): Infer[Subsumption[Inferred]] =
          for {
            (rho, proof) <- instantiateWithProof(sigma)
            coerce <- subsumption(TypedExpr.Domain.RhoDom)(
              sigma,
              rho,
              r,
              r,
              Error.Direction.ExpectRight,
              TermJudgment.Subtype(proof),
              Some(proof)
            )
          } yield {
            new Subsumption[Inferred] {
              def apply[A](te: TypedExpr[A]): Infer[Inferred[A]] =
                coerce(te).map((_, rho))
            }
          }

        def fold[A](infer: => Infer[Inferred[A]])(
            check: (CheckRho, Region) => Infer[TypedExpr.Rho[A]]
        ): Infer[Inferred[A]] =
          infer

        def checkedRho: Option[Type.Rho] = None

        def mapExpr[A, B](ra: Inferred[A])(
            fn: TypedExpr.Rho[A] => TypedExpr.Rho[B]
        ): Inferred[B] =
          (fn(ra._1), ra._2)
      }
    }

    case class FlatMap[A, B](fa: Infer[A], fn: A => Infer[B]) extends Infer[B] {
      def run(env: Env) =
        fa.run(env).flatMap {
          case Right(a)       => fn(a).run(env)
          case left @ Left(_) => RefSpace.pure(left.rightCast)
        }
    }

    case class Mapped[A, B](fa: Infer[A], fn: A => B) extends Infer[B] {
      def run(env: Env) =
        fa.run(env).map {
          case Right(a)       => Right(fn(a))
          case left @ Left(_) => left.rightCast
        }
    }

    case class Map2[A, B, Z](fa: Infer[A], fb: Infer[B], fn: (A, B) => Z)
        extends Infer[Z] {
      def run(env: Env) =
        fa.run(env).flatMap {
          case Right(a) =>
            fb.run(env).map {
              case Right(b)       => Right(fn(a, b))
              case left @ Left(_) => left.rightCast
            }
          case left @ Left(_) =>
            RefSpace.pure(left.rightCast)
        }
    }

    case class ParallelProduct[A, B](fa: Infer[A], fb: Infer[B])
        extends Infer[(A, B)] {
      def run(env: Env) =
        fa.run(env).flatMap {
          case Right(a) =>
            fb.run(env).map {
              case Right(b)       => Right((a, b))
              case left @ Left(_) => left.rightCast
            }
          case left @ Left(errA) =>
            fb.run(env).map {
              case Right(_)   => left.rightCast
              case Left(errB) => Left(Error.Combine(errA, errB))
            }
        }
    }

    case class Peek[A](fa: Infer[A]) extends Infer[Either[Error, A]] {
      def run(env: Env) =
        fa.run(env).resetOnLeft(Left[Either[Error, A], Nothing](_)).map {
          case Left(res) => Right(res)
          // $COVERAGE-OFF$ this should be unreachable
          case Right(unreach) => unreach
          // $COVERAGE-ON$ this should be unreachable
        }
    }
    case class MapEither[A, B](fa: Infer[A], fn: A => Either[Error, B])
        extends Infer[B] {
      def run(env: Env) =
        fa.run(env).flatMap {
          case Right(a)       => RefSpace.pure(fn(a))
          case left @ Left(_) => RefSpace.pure(left.rightCast)
        }
    }

    case class MapError[A](fa: Infer[A], fn: Error => Error) extends Infer[A] {
      def run(env: Env) =
        fa.run(env).map {
          case right @ Right(_) => right
          case Left(err)        => Left(fn(err))
        }
    }

    case class RecoverWithReset[A, B >: A](fa: Infer[A], fn: Error => Infer[B])
        extends Infer[B] {
      def run(env: Env) =
        withRetries(env, fa.run(env)).resetOnLeft(identity).flatMap {
          case Left((err, retries)) =>
            env.retries.set(retries).flatMap(_ => fn(err).run(env))
          case Right(a) => RefSpace.pure(Right(a))
        }
    }

    /** `res`, and with a failure, what Env.retries holds then: that is read
      * before the state is reset, and written back after, so what the failed
      * check added is still there for the checks after it.
      */
    private def withRetries[A](
        env: Env,
        res: RefSpace[Either[Error, A]]
    ): RefSpace[Either[(Error, SortedMap[RetrySite, RetryOutcome]), A]] =
      res.flatMap {
        case Left(err) => env.retries.get.map(retries => Left((err, retries)))
        case Right(a)  => RefSpace.pure(Right(a))
      }

    case class RetryWithReset[A, B >: A](
        fa: Infer[A],
        retry: Error => Option[Infer[B]]
    ) extends Infer[B] {
      def run(env: Env) =
        withRetries(env, fa.run(env))
          // Left is what resets: what to run instead, together with what
          // to keep of the state that is undone
          .resetOnLeft[(Infer[B], SortedMap[RetrySite, RetryOutcome]), Either[
            Error,
            B
          ]] {
            case Left((err, retries)) =>
              retry(err) match {
                case Some(next) => Left((next, retries))
                case None       => Right(Left(err))
              }
            case Right(a) => Right(Right(a))
          }
          .flatMap {
            case Left((next, retries)) =>
              env.retries.set(retries).flatMap(_ => next.run(env))
            case Right(done) => RefSpace.pure(done)
          }
    }

    case class TailRecM[A, B](init: A, fn: A => Infer[Either[A, B]])
        extends Infer[B] {
      def run(env: Env) = {
        // RefSpace uses Eval so this is fine, if not maybe the fastest thing ever
        def loop(a: A): RefSpace[Either[Error, B]] =
          fn(a).run(env).flatMap {
            case Left(err)       => RefSpace.pure(Left(err))
            case Right(Left(a))  => loop(a)
            case Right(Right(b)) => RefSpace.pure(Right(b))
          }
        loop(init)
      }
    }

    case object GetEnv extends Infer[Env] {
      def run(env: Env): RefSpace[Either[Error, Env]] =
        RefSpace.pure(Right(env))
    }

    def GetDataCons(fqn: (PackageName, Constructor), reg: Region): Infer[Cons] =
      GetEnv.mapEither { env =>
        env.typeCons.get(fqn) match {
          case Some(res) => Right(res)
          case None      =>
            Left(Error.UnknownConstructor(fqn, reg, env))
        }
      }

    case class ExtendEnvs[A](vt: NonEmptyList[(Name, Type)], in: Infer[A])
        extends Infer[A] {
      def run(env: Env) = in.run(env.addVars(vt))
    }

    /** Run in inside a new existential scope, so the metas it makes are at the
      * next level.
      */
    case class Deeper[A](in: Infer[A]) extends Infer[A] {
      def run(env: Env) = in.run(env.deeper)
    }

    case class InRetry[A](scope: RetryScope, in: Infer[A]) extends Infer[A] {
      def run(env: Env) = in.run(env.inRetry(scope))
    }

    case class InSite[A](site: RetrySite, in: Infer[A]) extends Infer[A] {
      def run(env: Env) = in.run(env.inSite(site))
    }

    val currentLevel: Infer[Int] = GetEnv.map(_.level)

    /** Run fa, then run unpackEscapes on outside(a) if fa unpacked a value of
      * an existential type (see checkUnpackEscape). This is its own node, since
      * it wraps every comparison of type arguments.
      */
    case class CheckUnpackEscape[A](
        fa: Infer[A],
        outside: A => List[Type],
        region: Region
    ) extends Infer[A] {
      def run(env: Env) =
        env.uniq.get.flatMap { start =>
          fa.run(env).flatMap {
            case Right(a) =>
              env.unpacks.get.flatMap { unpacks =>
                if (unpacks.last < start) RefSpace.pure(Right(a))
                else unpackEscapes(start, outside(a), region).as(a).run(env)
              }
            case left @ Left(_) => RefSpace.pure(left)
          }
        }
    }

    case class Lift[A](res: RefSpace[Either[Error, A]]) extends Infer[A] {
      def run(env: Env) = res
    }

    val nextId: Infer[Long] =
      GetEnv.flatMap { env =>
        Lift(
          for {
            thisId <- env.uniq.get
            _ <- env.uniq.set(thisId + 1L)
          } yield Right(thisId)
        )
      }

    def kindOf(t: Type, r: Region): Infer[Kind] =
      GetEnv.mapEither { env =>
        env.getKind(t, r)
      }

    // on t[a] we know t: k -> *, what is the variance
    // in the arg a
    def varianceOfCons(ta: Type.TyApply, region: Region): Infer[Variance] =
      kindOf(ta.on, region)
        .flatMap {
          case Kind.Cons(Kind.Arg(v, _), _) => pure(v)
          case Kind.Type                    =>
            fail(Error.KindCannotTyApply(ta, region))
        }

    /** What skolemize makes of a type: the skolems for its universals, the
      * metas for its top level existentials, the skolems among skols for
      * universals under those existentials (which their witnesses can't
      * mention, see checkWitnessesFree), and the rho that is left, which is in
      * weak prenex form.
      *
      * `hiddenPerCall` is true when a contravariant variable of the top level
      * existential was moved into a function result, which only happens when
      * skolemize is asked to (`perCall`). The rho can compare unequal to the
      * declared type. When that happens, the term checked against it needs a
      * proof that it has the type as written (see atDeclared).
      */
    final case class Skolemized(
        skols: List[Type.Var.Skolem],
        metas: List[Type.TyMeta],
        innerSkols: List[Type.Var.Skolem],
        rho: WeakPrenex.Rho,
        hiddenPerCall: Boolean
    )

    /** Weak prenex form, and the rho types in it.
      *
      * A type is in prenex form when its quantifiers are all at the front, as
      * for a formula of first order logic
      * (https://en.wikipedia.org/wiki/Prenex_normal_form). With higher rank
      * types a forall can move out of a covariant position but not out of a
      * contravariant one: `Int -> (forall a. a -> a)` is the same type as
      * `forall a. Int -> a -> a`, but `(forall a. a -> a) -> Int` is not
      * `forall a. (a -> a) -> Int`. So the prenex form here is weak: the
      * foralls move out of the results of functions, and the argument types
      * keep theirs.
      *
      * This is the weak prenex conversion pr(sigma) of section 4.6.2 ("The
      * solution: deep skolemisation") and Figure 7 of Peyton Jones, Vytiniotis,
      * Weirich and Shields, "Practical type inference for arbitrary-rank
      * types", Journal of Functional Programming 17(1), 2007, the paper this
      * inference is based on:
      * https://www.microsoft.com/en-us/research/publication/practical-type-inference-for-arbitrary-rank-types/
      * There pr(sigma) is `forall as. s1 -> ... -> sn -> t`: the arguments si
      * can have foralls, and the results of the arrows have none. Rule
      * DEEP-SKOL checks against sigma by skolemizing the foralls of pr(sigma),
      * which leaves the rho `s1 -> ... -> sn -> t` in weak prenex form, and
      * checking a term against a type does the same. The paper notes that an
      * earlier version of it kept every type in this form by its syntax (sigma
      * ::= forall as. rho, rho ::= tau | sigma -> rho). Rho below does that
      * with a type for the rhos inference checks against, without changing
      * Type.
      *
      * Bosatsu has type constructors as well as functions, so a Rho is a
      * Type.Rho with no forall on a path from its root that is covariant at
      * every step. A step goes into the result of a function type, or into a
      * covariant argument of an applied type, and an alias on the path counts
      * as its expansion. A path stops at an existential, since a forall can't
      * in general move out of one: `exists a. Option[forall b. b -> a]` is not
      * `forall b. exists a. Option[b -> a]` (see
      * Type.hoistQuantifiersCovariantDeep). Foralls can be anywhere else, such
      * as in function arguments, and existentials can be anywhere.
      *
      * checkRho checks a term against a Rho, and typeCheckRho relies on the
      * form: the result of a function type in the form is a Rho that a lambda
      * body is checked against, and each branch of a match is checked against
      * the Rho that the match is checked against.
      *
      * Rho is opaque outside this object, so a Rho only comes from
      *   - skolemize, which puts a type in the form,
      *   - unifyFn, the result of a function type in the form, or
      *   - BoolType, which has no quantifiers and is not an alias.
      * The form is a property of a type as it is built. A meta is only solved
      * to a tau that names no alias of a quantified type
      * (Env.isTauThroughAliases), so unifying with an invariant type argument
      * never solves a meta to `Int -> Poly`, for `type Poly = forall a. a -> a`
      * (see RankNInferTest, "a meta is never solved to a type that names an
      * alias of a quantified type"). But a meta of a higher kind can still take
      * the type a Rho stands for out of the form: `?g[Poly]` is in it, since
      * the path stops at ?g's argument, which is invariant, and solving ?g to
      * `Fn1[?b]`, whose argument is covariant, makes it `?b -> Poly`.
      * typeCheckRho still gets a rho where it needs one: unifyFnRho matches
      * only the syntax of a type, so for a meta unifyFn gives a fresh meta as
      * the result, never a part of the meta's solution, and nothing makes a Rho
      * from a zonked type.
      */
    object WeakPrenex {
      opaque type Rho <: Type.Rho = Type.Rho

      // Bool is a data type, not an alias, and has no quantifiers
      val BoolType: Rho = Type.BoolType

      // The caller has identified an existential at the head. Its body
      // stays beyond the weak-prenex search.
      def existential(rho: Type.Rho): Rho = rho

      /** The argument types of fnType, as a function of the given arity, and
        * its result, which is a Rho: the result of a function is covariant, so
        * a path from it is a path from fnType. An alias of a function type is
        * read off its expansion, which is in the form too (see Rho). A type
        * that is not a function is unified with a function of fresh metas, and
        * its result is a meta. resultRegion is where an internal error reports
        * if the result is a forall, which the form rules out.
        */
      def unifyFn(
          arity: Int,
          fnType: Rho,
          fnRegion: Region,
          evidenceRegion: Region,
          direction: Error.Direction,
          resultRegion: Region
      ): Infer[(NonEmptyList[Type], Rho)] =
        unifyFnRho(arity, fnType, fnRegion, evidenceRegion, direction)
          .flatMap {
            case (args, res: Type.Rho) => pure((args, res))
            // $COVERAGE-OFF$ unreachable: the form rules out a forall result
            case (_, res) =>
              fail(
                Error.ExpectedRho(
                  res,
                  s"expected ${show(fnType)} at $fnRegion to be in " +
                    "weak-prenex form.",
                  resultRegion
                )
              )
            // $COVERAGE-ON$
          }

      /** True when the variable `b`, of kind `kind`, of an existential over the
        * type `body` can be hidden by each call of a function instead: `body`
        * is a function type, `b` is in none of its parameters, and it occurs in
        * the result contravariantly. `kindOf` has to give the kinds of the
        * heads in `body`.
        *
        * `exists b. X -> T[b]` is then the same type as `X -> exists b. T[b]`.
        * One way holds for any existential: a type hidden once can be hidden
        * again by each call. The other way has `forall x. x` as the one witness
        * for every call, since it is below whatever a call hides and `b` is
        * contravariant. There is no such type at a higher kind, and none where
        * `b` occurs both ways: then the two types differ. (A covariant `b` has
        * the witness `exists x. x`, and skolemize always moves it.)
        */
      def hidesPerCall(
          b: Type.Var.Bound,
          kind: Kind,
          body: Type,
          kindOf: Type => Option[Kind]
      ): Boolean =
        kind.isType && (body match {
          case Type.Fun(args, res: (Type.Leaf | Type.TyApply)) =>
            !Type.freeBoundTyVars(args.toList).contains(b) &&
            (Type.occurrenceVariance(b, res, kindOf) == Variance.Contravariant)
          case _ => false
        })

      /** Skolemize on a function just recurses on the result type.
        *
        * Skolemize replaces ForAll parameters with skolem variables and then
        * skolemizes recurses on the substituted value
        *
        * otherwise we return the type.
        *
        * The returned type is in weak-prenex form (see Rho): all ForAlls have
        * been floated up over covariant parameters
        *
        * see: https://www.csd.uwo.ca/~lkari/prenex.pdf It seems that if C[x] is
        * covariant, then C[forall x. D[x]] == forall x. C[D[x]]
        *
        * For universal quantification we need that C is covariant which roughly
        * means C[x] either has x in a return position of a function, or not at
        * all, which then gives us that (forall x. (A(x) u B(x))) == (forall x
        * A(x)) u (forall x B(x)) where A(x) and B(x) represent the union
        * branches of the type C
        *
        * Here, we only float quantification above completely covariant paths,
        * which includes function results returning functions, etc. I don't
        * really know why this works, but it is skolemizing in a smaller set of
        * cases compared to *any* covariant path (including contra * contra),
        * yet still keeping functions in weak-prenex form, which the type of the
        * result, Rho, records.
        *
        * So, I guess one argument is we want to skolemize the least we can to
        * make inference work, especially with function return types, and this
        * is sufficient to do it. It also passes all the current tests.
        *
        * The paper we base the type inference on doesn't have a type system as
        * complex as bosatsu, so we have to generalize it.
        *
        * Existentials don't float. C[exists x. D[x]] is the same type as exists x.
        * C[D[x]] only when x is covariant in D (Type.occursOnlyCovariantly),
        * and otherwise checking against the floated type would demand one
        * witness where the type allows many: each call of a
        * `Bool -> exists a. (a, a -> Int)` can hide its own type. So only the
        * existentials at the top of t become metas, which the caller binds, and
        * a nested one stays where it is to be checked there. The existential
        * metas are made at existsLevel, the level of the scope that binds them,
        * and a caller that gets any has to use them inside that scope (Deeper).
        *
        * A top level existential whose variable is covariant and only in the
        * result of a function type moves into that result instead, which is the
        * same type: `exists a. Bool -> a` is checked as `Bool -> exists a. a`,
        * so each call can hide its own type. With `perCall`, a variable of kind
        * `*` that is contravariant there moves too (see checkSigmaSkolemized).
        */
      def skolemize(
          t: Type,
          region: Region,
          existsLevel: Int,
          perCall: Boolean
      ): Infer[Skolemized] =
        GetEnv.flatMap(env => skolemizeIn(env, t, region, existsLevel, perCall))

      private def skolemizeIn(
          env: Env,
          t: Type,
          region: Region,
          existsLevel: Int,
          perCall: Boolean
      ): Infer[Skolemized] = {

        val kindOf: Type => Option[Kind] = env.getKindOpt(_)

        // b can move into the result of the function type t (see skolemize).
        // It can't move past a forall in the result: exists b. forall c. R is
        // not forall c. exists b. R.
        //
        // A covariant variable always moves, and the type is the same one
        // written another way (prenexEquivalent). With `perCall`, so does a
        // contravariant one of kind `*` (hidesPerCall).
        def movesIntoResult(b: Type.Var.Bound, kind: Kind, t: Type.ExistsBody) =
          (perCall && hidesPerCall(b, kind, t, kindOf)) || (t match {
            case Type.Fun(args, res: (Type.Leaf | Type.TyApply)) =>
              !Type.freeBoundTyVars(args.toList).contains(b) &&
              Type.occursOnlyCovariantly(b, res, kindOf)
            case _ => false
          })

        // put exists vars over the innermost function result of t they can
        // move into, as movesIntoResult decides for each function type
        def moveIntoResult(
            vars: NonEmptyList[(Type.Var.Bound, Kind)],
            t: Type.ExistsBody
        ): Type.Rho =
          t match {
            case Type.Fun(args, res: (Type.Leaf | Type.TyApply))
                if vars.forall { case (b, k) => movesIntoResult(b, k, t) } =>
              Type.Fun(args, moveIntoResult(vars, res))
            case _ =>
              Type.Exists(vars, t)
          }

        // Rule PRPOLY, which we only apply on completely covariant paths
        def prpoly(
            quant: Type.ForAll | Type.Exists,
            top: Boolean
        ): Infer[Skolemized] = {
          val (univ, exists, ty) = Type.splitQuantifiers(quant)
          for {
            sks1 <- univ.traverse { case (b, k) =>
              newSkolemTyVar(b, k, existential = false)
            }
            // we only substitute leaves, so ty0 is still an ExistsBody. It
            // is a ForAll when another forall block follows the exists:
            // loopCo skolemizes it after the exists become metas, and
            // checkWitnessesFree keeps their witnesses from naming its skolems
            ty0 = Type.substituteExistsBodyLeaf(
              ty,
              univ
                .map(_._1)
                .iterator
                .zip(sks1.iterator.map(Type.TyVar(_)))
                .toMap[Type.Var, Type.Leaf]
            )
            res <- NonEmptyList.fromList(exists) match {
              case None =>
                loopCo(ty0).map { case (sks, ms, rho) =>
                  Skolemized(sks, ms, Nil, rho, hiddenPerCall = false)
                }
              case Some(existsNel) if !top =>
                // a nested existential stays where it is
                pure(
                  Skolemized(
                    Nil,
                    Nil,
                    Nil,
                    Type.Exists(existsNel, ty0),
                    hiddenPerCall = false
                  )
                )
              case Some(_) =>
                val (moved, bound) = exists.partition { case (b, k) =>
                  movesIntoResult(b, k, ty0)
                }
                for {
                  ms <- bound.traverse { case (_, k) =>
                    newMetaAt(k, existential = true, existsLevel)
                  }
                  ty1 = Type.substituteExistsBodyLeaf(
                    ty0,
                    bound.map(_._1).iterator.zip(ms).toMap[Type.Var, Type.Leaf]
                  )
                  ty2 = NonEmptyList.fromList(moved) match {
                    case None           => ty1
                    case Some(movedNel) => moveIntoResult(movedNel, ty1)
                  }
                  (sks2, ms2, ty3) <- loopCo(ty2)
                } yield Skolemized(
                  sks2,
                  ms ::: ms2,
                  if (ms.isEmpty) Nil else sks2,
                  ty3,
                  hiddenPerCall = perCall && moved.exists { case (b, k) =>
                    hidesPerCall(b, k, ty0, kindOf)
                  }
                )
            }
          } yield res.copy(skols = sks1 ::: res.skols)
        }

        // t is on a completely covariant path below the top. An alias there is
        // skolemized as its expansion when that has a forall to skolemize, as
        // for type Poly = forall a. a -> a, since the alias stands for that
        // sigma type. Otherwise we keep the alias as it is.
        def loopCo(
            t: Type
        ): Infer[(List[Type.Var.Skolem], List[Type.TyMeta], Type.Rho)] =
          t match {
            case quant: (Type.ForAll | Type.Exists) =>
              prpoly(quant, top = false).map(s => (s.skols, s.metas, s.rho))
            case la: (Type.Leaf | Type.TyApply) =>
              val expanded = env.normalizeAliasHead(la)
              if (expanded eq la) loopLeafApply(la, allCo = true)
              else
                loopCo(expanded).map { res =>
                  if (res._1.isEmpty) (Nil, Nil, la) else res
                }
          }

        def loopLeafApply(
            t: Type.Leaf | Type.TyApply,
            allCo: Boolean
        ): Infer[
          (List[Type.Var.Skolem], List[Type.TyMeta], Type.Leaf | Type.TyApply)
        ] =
          t match {
            case ta @ Type.TyApply(left, right) =>
              // Rule PRFUN
              // we know the kind of left is k -> x, and right has kind k
              (varianceOfCons(ta, region), loopLeafApply(left, allCo))
                .flatMapN { case (consVar, (sksl, el, ltpe)) =>
                  val allCoRight = allCo && (consVar == Variance.co)
                  loop(right, allCoRight)
                    .map { case (sksr, er, rtpe) =>
                      (sksl ::: sksr, el ::: er, Type.TyApply(ltpe, rtpe))
                    }
                }
            case other: Type.Leaf =>
              // Rule PRMONO
              pure((Nil, Nil, other))
          }

        def loop(
            t: Type,
            allCo: Boolean
        ): Infer[(List[Type.Var.Skolem], List[Type.TyMeta], Type)] =
          if (allCo) loopCo(t)
          else
            t match {
              case quant: (Type.ForAll | Type.Exists) =>
                pure((Nil, Nil, quant))
              case la: (Type.Leaf | Type.TyApply) =>
                loopLeafApply(la, allCo)
            }

        // the top is a completely covariant path
        t match {
          case quant: (Type.ForAll | Type.Exists) => prpoly(quant, top = true)
          case notQuant                           =>
            loopCo(notQuant).map { case (sks, ms, rho) =>
              Skolemized(sks, ms, Nil, rho, hiddenPerCall = false)
            }
        }
      }
    }

    /** Fail with onErr if a skolem in inner is free in the witness of one of
      * metas. skolemize makes inner for the foralls under the top level
      * existentials that metas stand for: in
      * `exists a. Option[forall b. (b -> a, a -> b)]` the witness for a is
      * chosen once for every b, so it can't be b. Otherwise the term would only
      * have the type forall b. exists a. ..., whose witness can depend on b,
      * and could turn a String into an Int.
      */
    private def checkWitnessesFree(
        metas: List[Type.TyMeta],
        inner: List[Type.Var.Skolem],
        onErr: NonEmptyList[Type] => Error
    ): Infer[Unit] =
      if (metas.isEmpty || inner.isEmpty) unit
      else
        // a witness can also be a hidden type unpacked from a value whose
        // type has one of inner (freeTyVarsThroughUnpacks)
        freeTyVarsThroughUnpacks(metas).flatMap { inWitnesses =>
          val bad = inner.filter(inWitnesses).map(Type.TyVar(_): Type)
          NonEmptyList.fromList(bad) match {
            case None      => unit
            case Some(nel) => fail(onErr(nel))
          }
        }

    val zonk: Type.Meta => Infer[Option[Type.Tau]] =
      Type.zonk[Infer](SortedSet.empty, readMeta, writeMeta)

    /** This fills in any meta vars that have been quantified and replaces them
      * with what they point to
      */
    def zonkType(t: Type): Infer[Type] =
      Type.zonkMeta(t)(zonk)

    def zonkTypedExpr[A](e: TypedExpr[A]): Infer[TypedExpr[A]] =
      TypedExpr.zonkMeta(e)(zonk)

    def substTyRho(
        keys: NonEmptyList[Type.Var],
        vals: NonEmptyList[Type.Tau]
    ): Type.Rho => Type.Rho = {
      val env: Map[Type.Var, Type.Rho] =
        keys.toList.iterator
          .zip(vals.toList.widen[Type.Rho].iterator)
          .toMap

      { t => Type.substituteRhoVar(t, env) }
    }

    def substTyExpr[A](
        keys: NonEmptyList[Type.Var],
        vals: NonEmptyList[Type.Tau],
        expr: TypedExpr[A]
    ): TypedExpr[A] = {
      val fn = Type.substTy(keys, vals)
      expr.traverseType[cats.Id](fn)
    }

    /*
     * Return a Rho type (not a Forall), by assigning
     * new meta variables for each of the outer ForAll variables.
     * An alias of a ForAll at the head is instantiated as its expansion,
     * so the result never stands for a sigma type.
     */
    def instantiate(t: Type): Infer[Type.Rho] =
      instantiateWithProof(t).map(_._1)

    private def instantiateWithProof(
        t: Type
    ): Infer[(Type.Rho, SubtypeProof.Derivation[Nothing])] =
      t match {
        case Type.ForAll(univs, rho) =>
          univs
            .traverse { case (_, k) => newMetaType(k).map(Type.Tau(_)) }
            .flatMap { witnesses =>
              // An alias at the head of the instance may expose another forall.
              instantiateWithProof(substTyRho(univs.map(_._1), witnesses)(rho))
                .map { case (instance, body) =>
                  (
                    instance,
                    SubtypeProof.Derivation.ForallLeft(witnesses, body)
                  )
                }
            }
        case rho: Type.Rho =>
          GetEnv.flatMap { env =>
            env.forAllAliasExpansion(rho) match {
              case Some(sigma) => instantiateWithProof(sigma)
              case None        => pure((rho, SubtypeProof.Derivation.Same))
            }
          }
      }

    /** Unpack the outer existentials of t, the type of a match's scrutinee, so
      * its patterns all see the same hidden types. destructures says whether
      * any of the patterns looks inside the value. This gives the skolems for
      * the hidden types, the type the patterns match, and the forall that was
      * instantiated, if any. A forall over the existentials is instantiated
      * first, and the other foralls are kept.
      *
      * The witnesses under a forall can depend on its variables: each use of
      * `hidden: forall r. exists b. Iso[r, b]` can hide its own Box[r]. So a
      * skolem names the hidden type of one instantiation. Keeping the forall
      * over it, as `forall r. Iso[r, sk]`, would let a pattern bind one Iso for
      * every r, which converts any type to any other. A field that mentions
      * none of the hidden types can still keep it (polyFieldTypes).
      */
    def unpackScrutinee(
        t: Type,
        destructures: Boolean
    ): Infer[(List[Type.Var.Skolem], Type, Option[ForAllOverExists])] =
      t match {
        case fa @ Type.ForAll(foralls, Type.Exists(exists, in)) =>
          if (destructures)
            for {
              rho <- instantiate(fa)
              (skols, t1) <- skolemizeExists(rho)
            } yield {
              // A field can keep the forall only when nothing under the
              // existentials is quantified. In `forall r. exists b. forall
              // c. T` the payload is itself polymorphic and each pattern
              // instantiates it.
              val underForAll = in match {
                case la: (Type.Leaf | Type.TyApply) =>
                  Some(ForAllOverExists(foralls, exists, la))
                case _: Type.ForAll => None
              }
              (skols, t1, underForAll)
            }
          else
            // Patterns that only name the whole value bind it at its own
            // type, as `y = x` would, so `match x: case y: f(y)` checks
            // whenever `f(x)` does. Nothing is unpacked.
            pure((Nil, fa, None))
        case other =>
          // A pattern that looks inside the value reads through an alias
          // of an existential (instDataCon), which would open it once for
          // each branch, and each branch would then name the one hidden
          // type of the scrutinee differently. So such an alias is opened
          // here, as the existential it stands for is. A pattern that only
          // names the whole value keeps the type as it is written.
          val opened =
            if (destructures) GetEnv.map(_.existsAtRoot(other).getOrElse(other))
            else pure(other)
          opened.flatMap(skolemizeExists(_)).map { case (skols, t1) =>
            (skols, t1, None)
          }
      }

    /** The quantifiers of a scrutinee of type `forall foralls. exists exists.
      * in`, whose forall a match instantiated once to unpack the existentials
      * (unpackScrutinee). A field of a constructor pattern that mentions none
      * of the existentials keeps the forall (polyFieldTypes).
      */
    final case class ForAllOverExists(
        foralls: NonEmptyList[(Type.Var.Bound, Kind)],
        exists: NonEmptyList[(Type.Var.Bound, Kind)],
        in: Type.Leaf | Type.TyApply
    ) {
      // the scrutinee's own type
      def sigma: Type = Type.ForAll(foralls, Type.Exists(exists, in))
    }

    /** For each field of a constructor pattern on a scrutinee
      * `forall foralls. exists exists. in` (ufa), the field's type if it keeps
      * the forall (Right), or else how a constructor pattern on the field sees
      * it (Left): the field takes the match's one instantiation, and its own
      * fields are looked at the same way, with the field's type as `in`.
      *
      * Each field of the matched value is a value of its own. A field whose
      * type mentions no existential of ufa and no type parameter of the
      * constructor is the same value at every instantiation of the forall,
      * since types are erased, so it has type `forall foralls. field`. This is
      * what taking that field from its own instantiation of the scrutinee would
      * give, so `case (v, f, id): (id(f(v)), id("s"))` checks for
      * `forall r. exists b. (b, b -> Int, r -> r)`. The other fields can depend
      * on the hidden types, which can depend on the forall: with
      * `forall r. exists b. (b -> Int, Iso[r, b])`, keeping the forall on the
      * Iso field would give one Iso for every r. Those fields share the one
      * instantiation.
      *
      * This works field by field, not by pushing the forall into the data
      * type's arguments: with `struct S[x, y](f: x -> y)`, the type
      * `forall r. exists b. S[b, r]` must not become `exists b. S[b, forall
      *   r. r]`, since the hidden type can be r.
      *
      * A field of a field is a value of its own too, so in
      * `forall r. exists b. (b, (b -> Int, r -> r))` the `r -> r` inside the
      * second field keeps the forall. A field that mentions a type parameter of
      * the constructor isn't looked into: that hidden type isn't one of ufa's
      * existentials.
      */
    private def polyFieldTypes(
        consName: (PackageName, Constructor),
        ufa: ForAllOverExists,
        reg: Region
    ): Infer[List[Either[Option[ForAllOverExists], Type]]] =
      GetDataCons(consName, reg).map {
        case (args, consExists, consParams, tpeName) =>
          val (head, targs) = Type.unapplyAll(ufa.in)
          if (
            (head =!= Type.TyConst(tpeName)) ||
            (targs.lengthCompare(args.length) != 0)
          ) consParams.map(_ => Left(None))
          else {
            val ownParams: Set[Type.Var.Bound] =
              consExists.iterator.map(_._1).toSet
            val existNames: Set[Type.Var.Bound] =
              ufa.exists.iterator.map(_._1).toSet
            val sub: Map[Type.Var, Type] =
              args.iterator.map(_._1).zip(targs.iterator).toMap
            consParams.map { field =>
              // a constructor's own type parameter is hidden too
              if (Type.freeBoundTyVars(field :: Nil).exists(ownParams))
                Left(None)
              else {
                val field1 = Type.substituteVar(field, sub)
                val free = Type.freeBoundTyVars(field1 :: Nil)
                if (free.exists(existNames))
                  field1 match {
                    case la: (Type.Leaf | Type.TyApply) =>
                      Left(Some(ufa.copy(in = la)))
                    case _ =>
                      // a field with quantifiers of its own is matched at
                      // its instantiated type, as any sigma field is
                      Left(None)
                  }
                else
                  Right(
                    Type.forAll(
                      ufa.foralls.toList.filter { case (b, _) =>
                        free.contains(b)
                      },
                      field1
                    )
                  )
              }
            }
          }
      }

    // Replace the outer existentials of t, if it has no forall, with skolems
    private def skolemizeExists(
        t: Type
    ): Infer[(List[Type.Var.Skolem], Type)] =
      t match {
        case ex: Type.Exists =>
          unpackExists(ex).map { case (skols, in1) => (skols.toList, in1) }
        case other => pure((Nil, other))
      }

    /** Open this existential value as described in
      * [[dev.bosatsu.ExistentialLets]]. Allocate one skolem per hidden type and
      * substitute it into the payload.
      */
    private def unpackExists(
        ex: Type.Exists
    ): Infer[(NonEmptyList[Type.Var.Skolem], Type.ExistsBody)] =
      ex.vars
        .traverse { case (b, k) => newUnpackSkolem(b, k, ex :: Nil) }
        .map { skols =>
          val env = ex.vars.iterator
            .map(_._1)
            .zip(skols.iterator.map(Type.TyVar(_)))
            .toMap[Type.Var, Type.Leaf]
          (skols, Type.substituteExistsBodyLeaf(ex.in, env))
        }

    /** The existential a let that opens a value of type ex opens, when it is
      * not ex: ex without the unused binders of its prefix. None when every
      * binder is used, or none is, so ex is opened as written.
      *
      * A let names the hidden types of its package in the binder order of its
      * normal form (ExistentialLets.opening), and normalizing drops an unused
      * binder and merges the blocks it separated:
      * `exists a. forall u. exists b. T` with `u` unused is `exists a, b. T`.
      * Opening only `a` would give the let one hidden type where its readers
      * look for two. Only the prefix changes, so the payload keeps the body as
      * written. checkExistentialLet needs none of this: it is given the
      * existential `opening` read. A match opens its scrutinee as written: its
      * patterns are matched against that type.
      */
    private def respelledExists(ex: Type.Exists): Option[Type.Exists] =
      Type.dropUnusedPrefixBinders(ex).collect { case used: Type.Exists =>
        used
      }

    /** Instructions for using a term at a target type. Specialize instantiates
      * its leading universals. Unpack opens one existential value (see
      * [[dev.bosatsu.ExistentialLets]]). Subtype proves the remaining type
      * comparison. For example, using `x: exists a. P[a]` at `P[s]` needs a
      * term scope tying `s` to `x`. A SubtypeProof must hold for every value of
      * its source type and cannot introduce that dependency.
      */
    private enum TermJudgment {
      case Subtype(proof: SubtypeProof.Draft)
      case Specialize(
          witnesses: NonEmptyList[Type],
          instance: Type,
          body: TermJudgment
      )
      // `respelled` is the existential that was opened when it is not the
      // type as written (see respelledExists)
      case Unpack(
          names: NonEmptyList[Type.Var.Skolem],
          respelled: Option[Type.Exists],
          opened: Type,
          body: TermJudgment
      )
    }

    type Subsumption[R[_]] = FunctionK[TypedExpr, [X] =>> Infer[R[X]]]

    private def provedAnnotation(dom: TypedExpr.Domain)(
        target: dom.TypeKind,
        proof: SubtypeProof
    ): FunctionK[TypedExpr, dom.ExprKind] =
      new FunctionK[TypedExpr, dom.ExprKind] {
        def apply[A](term: TypedExpr[A]): dom.ExprKind[A] =
          dom.Annotation(term, target, TypedExpr.SubtypeEvidence(proof))
      }

    /** The caller obtained the target by substituting these witnesses in binder
      * order. ForallLeft performs that substitution and Same checks the
      * resulting body against the target. With no binders, Same suffices.
      */
    private def specializeProof(
        witnesses: List[Type]
    ): SubtypeProof.Derivation[Nothing] =
      specializeThen(witnesses, SubtypeProof.Derivation.Same)

    /** Instantiate at `witnesses`, if there are any, and go on with `body`. */
    private def specializeThen(
        witnesses: List[Type],
        body: SubtypeProof.Derivation[Nothing]
    ): SubtypeProof.Derivation[Nothing] =
      NonEmptyList
        .fromList(witnesses)
        .fold(body)(SubtypeProof.Derivation.ForallLeft(_, body))

    /** Type.Fun.SimpleUniversal lists the outer binders first, followed by
      * those of a polymorphic result. Replay each group where it was bound. In
      * `forall a. A[a] -> (forall b. B[a, b])`, specializing `a` fixes the
      * arrow's parameters. Its last type argument is the covariant result, so
      * only that argument needs the proof specializing `b`.
      */
    private def specializeFunctionProof(
        source: Type,
        witnesses: List[Type]
    ): SubtypeProof.Derivation[Nothing] = {
      import SubtypeProof.Derivation.{Apply, Same}
      source match {
        case Type.ForAll(outer, Type.Fun(_, _: Type.ForAll)) =>
          val (first, result) = witnesses.splitAt(outer.length)
          specializeThen(
            first,
            Apply(Same, SubtypeProof.Argument.Co(specializeProof(result)))
          )
        case _ => specializeProof(witnesses)
      }
    }

    private def annotationProof(
        draft: SubtypeProof.Draft,
        left: Type,
        right: Type
    ): Infer[SubtypeProof] =
      SubtypeProof.close[Infer](
        draft,
        Type.zonkMeta(_)(zonkThroughAll),
        pure(_),
        // No proof binders are in scope at the root. close extends this map
        // as it descends. Skolems from the enclosing term keep their identity
        // here so generalizing that term can bind them in its annotations too.
        Map.empty,
        Type.tyVarBinders(left :: right :: Nil) ++ Type.freeBoundTyVars(
          left :: right :: Nil
        )
      )

    /** An existential opening (see [[dev.bosatsu.ExistentialLets]]) can be
      * recorded as ExistsLeft if its skolems stay local to the proof. If a
      * skolem occurs in the result, the typed term must bind its value.
      */
    private def closeTermJudgment(
        judgment: TermJudgment,
        result: Type
    ): Infer[Option[SubtypeProof.Draft]] = {
      import SubtypeProof.Derivation.{ExistsLeft, ForallLeft, Rebase}

      def close(
          current: TermJudgment,
          escapes: Set[Type.Var]
      ): Eval[Option[SubtypeProof.Draft]] =
        Eval.defer {
          current match {
            case TermJudgment.Subtype(proof) => Eval.now(Some(proof))
            case TermJudgment.Specialize(witnesses, _, body) =>
              close(body, escapes).map(_.map(ForallLeft(witnesses, _)))
            case TermJudgment.Unpack(names, respelled, _, body) =>
              if (names.exists(escapes)) Eval.now(None)
              else
                close(body, escapes).map(_.map { child =>
                  val open = ExistsLeft(names, child)
                  // the checker reads ExistsLeft against the type as written
                  respelled.fold(open)(Rebase(_, open))
                })
          }
        }

      judgment match {
        case TermJudgment.Subtype(proof) => pure(Some(proof))
        case _                           =>
          Type.zonkMeta(result)(zonkThroughAll).map { zonked =>
            close(judgment, Type.freeTyVars(zonked :: Nil).toSet).value
          }
      }
    }

    private def termSubtype(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[TermJudgment] =
      GetEnv.flatMap { env =>
        val source = env.normalizeAliasHead(left)
        val target = env.normalizeAliasHead(right)

        def compare(from: Type): Infer[TermJudgment] =
          termSubtype(from, right, leftRegion, rightRegion, direction)

        def prove: Infer[TermJudgment] =
          deriveSubtype(left, right, leftRegion, rightRegion, direction).map(
            TermJudgment.Subtype(_)
          )

        @annotation.tailrec
        def forallOverExists(tpe: Type): Boolean =
          env.normalizeAliasHead(tpe) match {
            case _: Type.Exists       => true
            case Type.ForAll(_, body) => forallOverExists(body)
            case _                    => false
          }

        lazy val checksPolymorphicTarget = target match {
          case _: Type.ForAll => true
          case _              =>
            Type
              .covariantForall(target, env.getKindOpt, inspectForall(env))
              .nonEmpty
        }
        if (source.sameAs(target))
          pure(TermJudgment.Subtype(SubtypeProof.Derivation.Same))
        else
          source match {
            case ex: Type.Exists if !checksPolymorphicTarget =>
              val respelled = respelledExists(ex)
              unpackExists(respelled.getOrElse(ex)).flatMap {
                case (names, opened) =>
                  compare(opened).map(
                    TermJudgment.Unpack(names, respelled, opened, _)
                  )
              }
            case fa: Type.ForAll
                if forallOverExists(fa.in) && !checksPolymorphicTarget =>
              // The exact matcher is not tried first here, as deriveSubtype
              // does: it solves no variable that occurs under an existential
              // (Type.instantiate), so for a forall over one it finds nothing.
              //
              // Each variable of fa gets the witness `choice` has for it, or
              // a meta to solve for where that is None.
              def specializedAt(
                  choice: NonEmptyList[Option[Type]]
              ): Infer[TermJudgment] =
                for {
                  witnesses <- fa.vars.zipWith(choice)((_, _)).traverse {
                    case ((_, kind), None) => newMetaType(kind).widen[Type]
                    case (_, Some(w))      => pure(w)
                  }
                  instance = SubtypeProof.substitute(fa.vars, fa.in, witnesses)
                  child <- compare(instance)
                } yield TermJudgment.Specialize(witnesses, instance, child)
              val specialized = specializedAt(fa.vars.map(_ => None))
              // With a forall under the target's leading exists, the instance
              // may have to name that forall's skolem, which needs the target
              // packed first (see orElseOtherOrder). Opened in a proof, the
              // hidden types can't be what the target's witnesses name, so
              // this order needs no let to scope them.
              val inOrder = target match {
                case ex: Type.Exists if env.forallUnderExists(ex) =>
                  orElseOtherOrder(
                    specialized,
                    derivePack(left, ex, leftRegion, rightRegion, direction)
                      .map(TermJudgment.Subtype(_))
                  )
                case _ => specialized
              }
              // Solving for fa's variables with metas finds no instance that
              // has to stand for many hidden types at once (issue 2586), so
              // after a failure over hidden types the bounds are tried, as
              // they are for a judgment with no term (see orAtBounds in
              // deriveSubtype, which says why these witnesses, and why only
              // then). Any witness of the right kind is an instance of fa,
              // and the rest of the judgment is derived as for any other.
              // In the last retry of a judgment the forall goes to its bounds
              // at once, where each variable that gets one faces only
              // hidden types of the target (see orAtBounds).
              if (env.retryScope.startsAtBounds)
                directBounds(fa.vars, fa.in, env.getKindOpt, least = true)
                  .filter(boundsFaceHidden(env, fa.vars, _, fa.in, right))
                  .fold(inOrder)(specializedAt)
              else if (
                env.retryScope.retriesJudgments && fa.vars.exists(_._2.isType)
              )
                retryJudgment(inOrder) {
                  boundChoices(fa.vars, fa.in, env.getKindOpt, least = true)
                    .map { case (_, choice) =>
                      specializedAt(choice)
                    }
                }
              else inOrder
            case _ => prove
          }
      }

    /** Elaborate a successful termSubtype derivation from `term.getType` to
      * `target`. Emit the instantiations and value-scoped lets it requires,
      * then pass the resulting operand and a proof of
      * `operand.getType <: target` to `certify`. If the comparison fails,
      * termSubtype reports the error before lowering starts.
      */
    private def lowerTermJudgment[A, B](
        judgment: TermJudgment,
        term: TypedExpr[A],
        target: Type
    )(certify: (TypedExpr[A], SubtypeProof) => B): Infer[B] = {
      import SubtypeProof.Derivation.{ForallLeft, Same}

      judgment match {
        case TermJudgment.Specialize(witnesses, instance, body) =>
          val proof = ForallLeft(witnesses, Same)
          val specialized = TypedExpr.Annotation(
            term,
            instance,
            TypedExpr.SubtypeEvidence(proof)
          )
          lowerTermJudgment(body, specialized, target)(certify)
        case TermJudgment.Unpack(names, _, opened, body) =>
          val name = Identifier.synthetic(s"package${names.head.id}")
          val source = TypedExpr.Let(
            name,
            term,
            TypedExpr.Local(name, opened, term.tag),
            RecursionKind.NonRecursive,
            term.tag
          )
          lowerTermJudgment(body, source, target)(certify)
        case TermJudgment.Subtype(proof) =>
          annotationProof(proof, term.getType, target).map(certify(term, _))
      }
    }

    /** The coercion for a check of `source <: target` that has already
      * succeeded: a function taking a term that was checked at `source` to the
      * same term annotated at `target`. `source` is the smaller type, the one
      * the term has, and `target` the one it is used at.
      *
      * `judgment` is the derivation of `source <: target`, and `certificate` is
      * its proof when it is a subtype proof alone. A term given to the coercion
      * later may carry a type written differently from `source`, since the
      * caller builds the term after this check. The three cases in `apply`
      * handle that: the type is `source` itself, or the same type respelled, or
      * another type, which is compared with `target` afresh.
      *
      * No test or program we know of reaches the third case: every caller hands
      * the coercion a term of the type it checked. It stays because the check
      * of `source` says nothing about a term of another type, so using that
      * proof for it would be unsound.
      */
    private def subsumption(dom: TypedExpr.Domain)(
        source: Type,
        target: dom.TypeKind,
        sourceRegion: Region,
        targetRegion: Region,
        direction: Error.Direction,
        judgment: TermJudgment,
        certificate: Option[SubtypeProof]
    ): Infer[Subsumption[dom.ExprKind]] =
      (zonkType(source), GetEnv).mapN { (solved, env) =>
        new Subsumption[dom.ExprKind] {
          def apply[A](term: TypedExpr[A]): Infer[dom.ExprKind[A]] = {
            def annotate(
                value: TypedExpr[A],
                proof: SubtypeProof
            ): dom.ExprKind[A] =
              dom.Annotation(value, target, TypedExpr.SubtypeEvidence(proof))

            def applyJudgment(value: TypedExpr[A]): Infer[dom.ExprKind[A]] =
              certificate match {
                case Some(proof) => pure(annotate(value, proof))
                case None        =>
                  lowerTermJudgment(judgment, value, target)(annotate)
              }

            val actual = term.getType
            // `==` and not `sameAs`: the proof names quantifier slots by
            // position, in the binder order of `source` as it is written.
            // `sameAs` also holds for a type whose binders are in another
            // order, and the witnesses would then go to the wrong binders.
            // Such a type takes the next case, which first annotates the
            // term at `solved`, so the proof starts from the type it is for.
            if (actual == source || actual == solved) applyJudgment(term)
            else if (
              actual.sameAs(solved) ||
              SubtypeProof.prenexEquivalent(
                actual,
                solved,
                env.getKindOpt,
                env.normalizeAliasHead
              )
            ) {
              // The proof's quantifier slots belong to the type as checked.
              // Align the operand before applying a witness or opening its let.
              val proof =
                if (actual.sameAs(solved)) SubtypeProof.Derivation.Same
                else
                  SubtypeProof.Derivation.Rebase(
                    solved,
                    SubtypeProof.Derivation.Same
                  )
              applyJudgment(
                TypedExpr.Annotation(
                  term,
                  solved,
                  TypedExpr.SubtypeEvidence(proof)
                )
              )
            } else
              checkSubtype(dom)(
                actual,
                target,
                sourceRegion,
                targetRegion,
                direction
              ).flatMap(_(term))
          }
        }
      }

    /** Check `left <: right`: a term of type `left` may be used where one of
      * type `right` is expected. This fails with a type error if it does not
      * hold. Otherwise the result is the coercion that annotates such a term at
      * `right`, with the proof (see [[subsumption]]).
      *
      * `leftRegion` and `rightRegion` are where the two types came from, for
      * the error.
      */
    private def checkSubtype(dom: TypedExpr.Domain)(
        left: Type,
        right: dom.TypeKind,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[Subsumption[dom.ExprKind]] =
      for {
        judgment <- termSubtype(left, right, leftRegion, rightRegion, direction)
        draft <- closeTermJudgment(judgment, right)
        proof <- draft.traverse(annotationProof(_, left, right))
        result <- subsumption(dom)(
          left,
          right,
          leftRegion,
          rightRegion,
          direction,
          judgment,
          proof
        )
      } yield result

    /** Check `left <: right` for a rho `right` (see [[checkSubtype]]). */
    def subsCheckRho(
        left: Type,
        right: Type.Rho,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[Subsumption[TypedExpr.Rho]] =
      checkSubtype(TypedExpr.Domain.RhoDom)(
        left,
        right,
        leftRegion,
        rightRegion,
        direction
      )

    /** Check `left <: right` (see [[checkSubtype]]). */
    def subsCheck(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[Subsumption[TypedExpr]] =
      checkSubtype(TypedExpr.Domain.TypeDom)(
        left,
        right,
        leftRegion,
        rightRegion,
        direction
      )

    def unifyFnRho(
        arity: Int,
        fnType: Type.Rho,
        fnRegion: Region,
        evidenceRegion: Region,
        direction: Error.Direction
    ): Infer[(NonEmptyList[Type], Type)] =
      fnType match {
        case Type.Fun(arg, res) =>
          fnOfArity(arity, arg, res, fnRegion, evidenceRegion)
        case rho =>
          GetEnv.flatMap { env =>
            env.normalizeAliasHead(rho) match {
              case Type.Fun(arg, res) =>
                // An alias of a function type: read the argument and result
                // types off its expansion. Unifying it with a function of
                // fresh metas would need a Tau result, but the result can
                // stand for a sigma type, as in type Q = Int -> Poly.
                fnOfArity(arity, arg, res, fnRegion, evidenceRegion)
              case _ =>
                unifyFnRhoMetas(arity, rho, fnRegion, evidenceRegion, direction)
            }
          }
      }

    private def fnOfArity(
        arity: Int,
        arg: NonEmptyList[Type],
        res: Type,
        fnRegion: Region,
        evidenceRegion: Region
    ): Infer[(NonEmptyList[Type], Type)] = {
      val fnArity = arg.length
      if (fnArity == arity) pure((arg, res))
      else fail(Error.ArityMismatch(fnArity, fnRegion, arity, evidenceRegion))
    }

    private def unifyFnRhoMetas(
        arity: Int,
        rho: Type.Rho,
        fnRegion: Region,
        evidenceRegion: Region,
        direction: Error.Direction
    ): Infer[(NonEmptyList[Type], Type)] =
      if (Type.FnType.ValidArity.unapply(arity)) {
        val sized = NonEmptyList.fromListUnsafe((1 to arity).toList)
        for {
          argT <- sized.traverse(_ => newMeta)
          resT <- newMeta
          _ <- unifyRho(
            rho,
            Type.Fun(argT, resT),
            fnRegion,
            evidenceRegion,
            direction
          )
        } yield (argT, resT)
      } else {
        fail(
          Error.ArityTooLarge(arity, Type.FnType.MaxSize, evidenceRegion)
        )
      }

    // the same check as Kind.validApply, but we keep the constructor kind
    def validateKinds(
        ta: Type.TyApply,
        region: Region
    ): Infer[(Kind.Cons, Kind)] =
      kindOf(ta.on, region)
        .parProduct(kindOf(ta.arg, region))
        .flatMap { case (lKind, rKind) =>
          lKind match {
            case cons @ Kind.Cons(Kind.Arg(_, lhs), _) =>
              if (Kind.leftSubsumesRight(lhs, rKind)) pure((cons, rKind))
              else fail(Error.KindInvalidApply(ta, cons, rKind, region))
            case Kind.Type =>
              fail(Error.KindCannotTyApply(ta, region))
          }
        }

    // destructure apType in left[right]
    // invariant apType is being checked against some rho with validated kind: lKind[rKind]
    def unifyTyApp(
        apType: Type.Leaf | Type.TyApply,
        lKind: Kind,
        rKind: Kind,
        apRegion: Region,
        evidenceRegion: Region,
        direction: Error.Direction
    ): Infer[(Type.Leaf | Type.TyApply, Type)] =
      apType match {
        case ta @ Type.TyApply(left, right) =>
          // this branch only happens when checking ta <:< (rho: lKind[rKind]) or >:> (rho)
          // we just re-validate ta is well-kinded; compatibility with lKind/rKind
          // is enforced by the constructor/argument subsCheck. Kind subtyping is
          // directional: we may widen variances upward (phantom <= co/contra <=
          // invariant), not downward, and kinds must match in shape (argument
          // kinds are checked contravariantly).
          validateKinds(ta, apRegion).as((left, right))
        case notApply: Type.Leaf =>
          for {
            leftT <- newMetaType(lKind)
            rightT <- newMetaType(rKind)
            ap = Type.Tau.TauApply(leftT, Type.Tau(rightT))
            _ <- unifyTau(
              Type.Tau(notApply),
              ap,
              apRegion,
              evidenceRegion,
              direction
            )
          } yield (leftT, rightT)
      }

    /** Resolve the metas in a type that is to be the solution of a meta at
      * level. This is zonk, except that a meta from a scope deeper than level
      * can't stay: the solution must not refer to it. An unsolved one is solved
      * to a fresh ordinary meta at level, which lowers it out of its scope, so
      * an existential meta gets the outer meta as its witness. A solved one is
      * replaced by its solution, which zonk does not look past for an
      * existential meta.
      *
      * A meta at level or shallower is only zonked: its solution can't refer to
      * anything deeper than it.
      */
    private def zonkToLevel(
        level: Int
    ): Type.Meta => Infer[Option[Type.Tau]] = {
      lazy val fn: Type.Meta => Infer[Option[Type.Tau]] = { m =>
        if (m.level <= level) zonk(m)
        else
          readMeta(m).flatMap {
            case None =>
              newMetaAt(m.kind, existential = false, level).flatMap { fresh =>
                val tau = Type.Tau(fresh)
                writeMeta(m, tau).as(Some(tau))
              }
            case Some(sol) =>
              Type.Tau.zonkMeta(sol)(fn).map(Some(_))
          }
      }
      fn
    }

    /** Fail if solving the unbound meta `m` to `solution` would make a cycle:
      * `m` in the solution, or a hidden type in it whose value's type mentions
      * `m`. `solution` has its solved ordinary metas zonked, and `shown` is the
      * type to report.
      *
      * Both checks look past solved existential metas, which zonk leaves in
      * place: m behind one would make a cycle, and zonking a type through it
      * would never end; a hidden type behind one is still in the solution. With
      * no existential meta in the solution there is nothing to look past.
      */
    def checkAcyclic(
        m: Type.Meta,
        solution: Type,
        shown: Type,
        left: Region,
        right: Region
    ): Infer[Unit] = {
      val metas = Type.metaTvs(solution :: Nil)
      val resolvedF: Infer[Type] =
        if (metas.exists(_.existential)) Type.zonkMeta(solution)(zonkThroughAll)
        else pure(solution)
      resolvedF.flatMap { resolved =>
        val occurs =
          if (resolved eq solution) metas(m)
          else Type.metaTvs(resolved :: Nil)(m)
        if (occurs) fail(Error.UnexpectedMeta(m, shown, left, right))
        else
          hiddenTypesFrom(m, resolved).flatMap {
            case Some(hidden) => fail(Error.HiddenTypeCycle(hidden, m, right))
            case None         => unit
          }
      }
    }

    /** Solve the unbound meta ty1 to ty2.
      *
      * A meta's solution never refers to a meta from a deeper scope (see
      * Type.Meta), so an outer meta never refers to the existential metas that
      * a scope binds and checking can't let them escape. So between two metas
      * the deeper one points at the other one, and a type ty1 is solved to has
      * its deeper metas lowered to ty1's level first.
      */
    def unifyUnboundVar(
        ty1: Type.TyMeta,
        ty2: Type.Tau,
        left: Region,
        right: Region,
        direction: Error.Direction
    ): Infer[Unit] =
      ty2 match {
        case meta2 @ Type.TyMeta(m2) =>
          val m = ty1.toMeta
          // we have to check that the kind matches before writing to a meta
          if (m.kind == m2.kind) {
            val cmp = Ordering[Type.Meta].compare(m, m2)
            if (cmp == 0) unit
            else
              (readMeta(m2).flatMap {
                case Some(ty2) =>
                  val tau1 = Type.Tau(ty1)
                  // we know that m2 is set, but m is not because ty1 is unbound
                  //
                  // When one of them is existential, the ordinary one points
                  // at it, so terms of the ordinary one's type are seen to
                  // have the existential. But an ordinary meta from outside
                  // the existential's scope must not refer to it, so then the
                  // two are only unified.
                  val ordinaryInScope =
                    if (m.existential) m2.level >= m.level
                    else m.level >= m2.level
                  if ((m.existential == m2.existential) || !ordinaryInScope) {
                    // we unify here because ty2 could possibly be ty1
                    unifyTau(tau1, ty2, left, right, direction)
                  } else if (m.existential) {
                    // m2.existential == false
                    // m takes m2's solution, then we point m2 at m
                    unifyTau(tau1, ty2, left, right, direction) *>
                      writeMeta(m2, tau1)
                  } else {
                    // m.existential == false && m2.existential == true
                    // we need to point m at m2, which gives m m2's solution,
                    // so that solution gets the checks any other one does
                    Type
                      .zonkMeta(ty2)(zonkThroughAll)
                      .flatMap(checkAcyclic(m, _, ty2, left, right)) *>
                      writeMeta(m, meta2)
                  }
                case None =>
                  // Both m and m2 are not set. We just point one at the other:
                  // the deeper one points at the shallower one, and at the
                  // same level by convention we point to the smaller item
                  // which definitely prevents cycles.
                  val mPointsAtM2 =
                    (m.level > m2.level) || ((m.level == m2.level) && (cmp > 0))
                  if (mPointsAtM2) writeMeta(m, meta2)
                  else {
                    // since we checked above we know that
                    // m.id != m2.id, so it is safe to write without
                    // creating a self-loop here
                    writeMeta(m2, Type.Tau(ty1))
                  }
              })
          } else {
            fail(
              Error.KindMismatch(
                ty1,
                ty1.toMeta.kind,
                meta2,
                m2.kind,
                left,
                right
              )
            )
          }
        case nonMeta =>
          val m = ty1.toMeta
          // we have a non-meta, but inside of it (TyApply) we may have
          // metas. Let's go ahead and zonk them now to minimize nesting
          // metas inside metas. This also lowers the metas from deeper
          // scopes, which m's solution can't refer to.
          Type.Tau
            .zonkMeta(nonMeta)(zonkToLevel(m.level))
            .flatMap { nm2 =>
              checkAcyclic(m, nm2, nonMeta, left, right) *>
                kindOf(nonMeta, right)
                  .flatMap { nmk =>
                    if (Kind.leftSubsumesRight(m.kind, nmk)) {
                      // we have to check that the kind matches before writing to a meta
                      // This is not symmetric unification: we are solving an
                      // unbound meta, so its kind is an upper bound on what we
                      // may instantiate it with. We only allow the concrete
                      // kind to be <= the meta kind (variance can be widened
                      // upward/forgotten, but not made more specific).
                      writeMeta(m, nm2)
                    } else {
                      fail(
                        Error.KindMismatch(
                          ty1,
                          m.kind,
                          nonMeta,
                          nmk,
                          left,
                          right
                        )
                      )
                    }
                  }
            }
      }

    /** The hidden types in `tpe` that were unpacked from a value whose type
      * mentions the meta `m`, through solved metas and through the types those
      * values were unpacked from in turn (see newUnpackSkolem). Solving m to
      * `tpe` would make m depend on itself: the hidden type exists only once
      * the value does, and the value's type needs m first. This is an occurs
      * check through unpacking.
      *
      * `tpe` must have its solved metas resolved, existential ones too
      * (zonkThroughAll): a hidden type behind a solved existential meta is in
      * the solution as much as one written out.
      */
    private def hiddenTypesFrom(
        m: Type.Meta,
        tpe: Type
    ): Infer[Option[NonEmptyList[Type]]] =
      GetEnv.flatMap { env =>
        lift(env.unpacks.get).flatMap { unpacks =>
          // nothing was unpacked, so no type is hidden: this skips the walk
          // over tpe in the common case
          if (unpacks.unpackedFrom.isEmpty) pureNone
          else {
            val hidden = hiddenIn(Type.freeTyVars(tpe :: Nil))
            if (hidden.isEmpty) pureNone
            else
              unpackedFromReachable(unpacks, hidden).map { from =>
                // A hidden type depends on m if a type it was unpacked from
                // mentions m, or names a hidden type that depends on m. The
                // dependencies can have a cycle (see unpackedFromReachable),
                // so this works back from the hidden types unpacked from a
                // type that mentions m, to a fixed point, instead of
                // recursing forward from each one.
                val preds: Map[Long, List[Long]] =
                  from.toList
                    .flatMap { case (id, tpes) =>
                      hiddenIn(Type.freeTyVars(tpes)).map(sk => (sk.id, id))
                    }
                    .groupMap(_._1)(_._2)
                @annotation.tailrec
                def close(todo: List[Long], seen: Set[Long]): Set[Long] =
                  todo match {
                    case Nil        => seen
                    case id :: rest =>
                      val next = preds.getOrElse(id, Nil).filterNot(seen)
                      close(next ::: rest, seen ++ next)
                  }
                val direct = from.iterator.collect {
                  case (id, tpes) if Type.metaTvs(tpes)(m) => id
                }.toList
                val depends = close(direct, direct.toSet)
                NonEmptyList.fromList(
                  hidden.filter(sk => depends(sk.id)).map(Type.TyVar(_): Type)
                )
              }
          }
        }
      }

    private def hiddenIn(vs: List[Type.Var]): List[Type.Var.Skolem] =
      vs.collect { case sk @ Type.Var.Skolem(_, _, true, _) => sk }

    /** The types each hidden type reachable from `hidden` was unpacked from
      * (see newUnpackSkolem), with every solved meta filled in, existential
      * ones too. A hidden type is reachable if it is in `hidden`, or free in a
      * type a reachable one was unpacked from.
      *
      * This can have a cycle: a type a value was unpacked from can hold a meta
      * that is solved later, to a hidden type unpacked after it. So each hidden
      * type is visited once.
      */
    private def unpackedFromReachable(
        unpacks: Unpacks,
        hidden: List[Type.Var.Skolem]
    ): Infer[Map[Long, List[Type]]] =
      (hidden, Map.empty[Long, List[Type]])
        .tailRecM[Infer, Map[Long, List[Type]]] {
          case (Nil, from)        => pure(Right(from))
          case (sk :: rest, from) =>
            if (from.contains(sk.id)) pure(Left((rest, from)))
            else
              unpacks.unpackedFrom
                .getOrElse(sk.id, Nil)
                .traverse(Type.zonkMeta(_)(zonkThroughAll))
                .map { tpes =>
                  Left(
                    (
                      hiddenIn(Type.freeTyVars(tpes)) ::: rest,
                      from.updated(sk.id, tpes)
                    )
                  )
                }
        }

    def unifyVar(
        tv: Type.TyMeta,
        t: Type.Tau,
        left: Region,
        right: Region,
        direction: Error.Direction
    ): Infer[Unit] =
      readMeta(tv.toMeta).flatMap {
        case None      => unifyUnboundVar(tv, t, left, right, direction)
        case Some(ty1) => unifyTau(ty1, t, left, right, direction)
      }

    def show(t: Type): String =
      Type.fullyResolvedDocument.document(t).render(80)

    def unifyRho(
        t1: Type.Rho,
        t2: Type.Rho,
        r1: Region,
        r2: Region,
        direction: Error.Direction
    ): Infer[Unit] =
      GetEnv.flatMap { env =>
        // normalizeAliasHead expands only the alias at the root of a type,
        // the constructor unapplyAll finds, and not the aliases in its
        // arguments: Int -> Poly is Fn1[Int, Poly], whose root Fn1 is not an
        // alias, so it comes back unchanged. That is enough where a case
        // takes a type apart, since unifyRho and unifyType expand the root
        // of each part in turn, and the parts that unify unexpanded keep
        // their alias spelling. The meta cases below take a type whole, so
        // they check the aliases in its arguments too.
        val t1n = env.normalizeAliasHead(t1)
        val t2n = env.normalizeAliasHead(t2)
        if ((t1n ne t1) || (t2n ne t2)) unifyType(t1n, t2n, r1, r2, direction)
        else
          (t1, t2) match {
            case (Type.TyMeta(m1), Type.TyMeta(m2)) if m1.id == m2.id => unit
            // We can only assign a Tau type into a MetaVar, and only one that
            // names no alias of a quantified type, since from then on the
            // meta stands for a monotype, or for a constructor of monotypes
            // when its kind is higher (see Env.isTauThroughAliases).
            // Int -> Poly is a Tau as written, and its root is expanded, but
            // Poly is an alias of a forall. So it falls through to
            // NotUnifiable below, as Int -> (forall a. a -> a) does (#2571).
            case (meta @ Type.TyMeta(_), Type.Tau(tau))
                if env.isTauThroughAliases(tau) =>
              unifyVar(meta, tau, r1, r2, direction)
            case (Type.Tau(tau), meta @ Type.TyMeta(_))
                if env.isTauThroughAliases(tau) =>
              unifyVar(meta, tau, r2, r1, direction.flip)
            case (t1 @ Type.TyApply(a1, b1), t2 @ Type.TyApply(a2, b2)) =>
              validateKinds(t1, r1) &>
                validateKinds(t2, r2) &>
                unifyRho(a1, a2, r1, r2, direction) &>
                // as for deriveArgument, the argument can hold many values
                checkUnpackEscape[Unit](_ => b1 :: b2 :: Nil, r2)(
                  unifyType(b1, b2, r1, r2, direction)
                )
            case (Type.TyConst(c1), Type.TyConst(c2)) if c1 == c2 => unit
            case (Type.TyVar(v1), Type.TyVar(v2)) if v1 === v2    => unit
            case (Type.TyVar(b @ Type.Var.Bound(_)), _)           =>
              fail(Error.UnexpectedBound(b, t2, r1, r2))
            case (_, Type.TyVar(b @ Type.Var.Bound(_))) =>
              fail(Error.UnexpectedBound(b, t1, r2, r1))
            case (_: Type.Exists, _) | (_, _: Type.Exists) =>
              // An exists is not a tau, so a meta is never solved to one
              // (see Type.Tau), and a meta against an exists comes here too.
              // Checking both ways then solves it to a tau that each way
              // accepts, such as Phantom[?b] for exists a. Phantom[a], or
              // fails: unpacking the exists gives a skolem that would escape
              // into the meta.
              deriveInvariant(t1, t2, r1, r2, direction).void
            case (left, right) =>
              fail(Error.NotUnifiable(left, right, r1, r2, direction))
          }
      }

    def unifyTau(
        t1: Type.Tau,
        t2: Type.Tau,
        r1: Region,
        r2: Region,
        direction: Error.Direction
    ): Infer[Unit] =
      GetEnv.flatMap { env =>
        // as in unifyRho, this expands only the alias at each root
        val t1n = env.normalizeAliasHead(t1)
        val t2n = env.normalizeAliasHead(t2)
        if ((t1n ne t1) || (t2n ne t2)) unifyType(t1n, t2n, r1, r2, direction)
        else
          (t1, t2) match {
            case (Type.TyMeta(m1), Type.TyMeta(m2)) if m1.id == m2.id => unit
            // As in unifyRho, a meta only takes a tau that names no alias of
            // a quantified type. Not every tau here came through unifyRho:
            // subsumption compares two leaves here, so checking CoF[Wrap]
            // against CoF[?f], for struct CoF[f](get: f[Int]), which is
            // covariant in f, and type Wrap[a] = forall b. b -> a, would
            // otherwise solve ?f to Wrap. A tau that fails falls through to
            // NotUnifiable below.
            case (meta @ Type.TyMeta(_), tau) if env.isTauThroughAliases(tau) =>
              unifyVar(meta, tau, r1, r2, direction)
            case (tau, meta @ Type.TyMeta(_)) if env.isTauThroughAliases(tau) =>
              unifyVar(meta, tau, r2, r1, direction.flip)
            case (Type.Tau.TauApply(t1), Type.Tau.TauApply(t2)) =>
              validateKinds(t1.toTyApply, r1) &>
                validateKinds(t2.toTyApply, r2) &>
                unifyTau(t1.on, t2.on, r1, r2, direction) &>
                // as for deriveArgument, the argument can hold many values
                checkUnpackEscape[Unit](_ => t1.arg :: t2.arg :: Nil, r2)(
                  unifyTau(t1.arg, t2.arg, r1, r2, direction)
                )
            case (Type.TyConst(c1), Type.TyConst(c2)) if c1 == c2 => unit
            case (Type.TyVar(v1), Type.TyVar(v2)) if v1 === v2    => unit
            case (Type.TyVar(b @ Type.Var.Bound(_)), _)           =>
              fail(Error.UnexpectedBound(b, t2, r1, r2))
            case (_, Type.TyVar(b @ Type.Var.Bound(_))) =>
              fail(Error.UnexpectedBound(b, t1, r2, r1))
            case (left, right) =>
              fail(Error.NotUnifiable(left, right, r1, r2, direction))
          }
      }

    // Monomorphic aliases can encode very large types. Searching for a
    // forall must keep those aliases compact.
    private def inspectForall(env: Env)(tpe: Type): Type =
      if (env.aliases.isEmpty) tpe
      else
        tpe match {
          case Type.Tau(tau) if env.isTauThroughAliases(tau) => tpe
          case _ => env.normalizeAliasHead(tpe)
        }

    /** Read a solved head without rewriting metavariables in its arguments. The
      * monotype check still needs the original alias applications there.
      */
    private def zonkHead(tpe: Type): Infer[Type] =
      tpe match {
        case Type.TyMeta(meta) => zonkThroughAll(meta).map(_.getOrElse(tpe))
        case _                 => pure(tpe)
      }

    /** True when every failure in `err` is about hidden types: one that would
      * escape the value it was unpacked from, or two of them that were compared
      * and are not the same one.
      *
      * This is when a bound is worth trying for a witness (retryTerm,
      * retryJudgment). A hidden type has no name outside the value that hides
      * it, so a witness that has to be the hidden type of each of several
      * values can't be any one type, and `exists x. x` or `forall x. x` can
      * stand for them all. Any other failure is two types that differ, as `Int`
      * and `String` in `same(1, "x")` for `same: forall a. (a, a) -> Bool`, or
      * a hidden type and `Int` in `same(hide(True), 1)`. A bound would make
      * those check too, with `a := exists x. x`, and it should not: an argument
      * of the wrong type is what a type error is for.
      */
    private def aboutHiddenTypes(err: Error): Boolean = {
      def hidden(t: Type): Boolean =
        t match {
          case Type.TyVar(Type.Var.Skolem(_, _, existential, _)) => existential
          case _                                                 => false
        }
      @annotation.tailrec
      def loop(todo: List[Error]): Boolean =
        todo match {
          case Nil                                       => true
          case Error.ExistentialEscape(_, _, _) :: rest  => loop(rest)
          case Error.NotUnifiable(l, r, _, _, _) :: rest =>
            hidden(l) && hidden(r) && loop(rest)
          case Error.ContextualTypeError(_, _, cause) :: rest =>
            loop(cause :: rest)
          case Error.Combine(l, r) :: rest => loop(l :: r :: rest)
          case _                           => false
        }
      loop(err :: Nil)
    }

    /** The witnesses to try for the binders `vars` of the body `in`, where
      * solving for them has failed: each item is one try, named by which it is,
      * with a closed type for each binder in order, or None to solve for it
      * again.
      *
      * `least` says which way the bounds go. True is for the binders of a
      * forall that is to be instantiated, or the type parameters of a function
      * that is to be applied: the tries make `in` as small as an instance of it
      * can be. False is for the binders of an existential that is to be packed,
      * and makes `in` as large. `kindOf` gives the variances of the type
      * constructors in `in`, and the kinds of the variables bound around `vars`
      * that `in` applies (Type.kindUnder).
      *
      * See orAtBounds in deriveSubtype for why these tries. There is none
      * unless some binder of kind `*` occurs in `in` outside a phantom
      * argument: a binder that nothing constrains is not why solving failed.
      * Such a binder still gets a bound in a try made for another.
      */
    private def boundChoices(
        vars: NonEmptyList[(Type.Var.Bound, Kind)],
        in: Type,
        kindOf: Type => Option[Kind],
        least: Boolean
    ): List[(BoundChoice, NonEmptyList[Option[Type]])] = {
      val variances = boundVariances(vars, in, kindOf)
      val determined = directChoice(variances, least).toList.map(
        (BoundChoice.SolveBothWays, _)
      )
      if (variances.exists(_.contains(Variance.Invariant)))
        determined :::
          (
            BoundChoice.BothWaysAtTop,
            choiceAt(variances, least, Some(Type.top))
          ) ::
          (
            BoundChoice.BothWaysAtBottom,
            choiceAt(variances, least, Some(Type.bottom))
          ) :: Nil
      else determined
    }

    /** The first try of boundChoices, when how the binders occur decides it:
      * some binder of kind `*` occurs in `in` only covariantly or only
      * contravariantly, and gets the bound that makes `in` the least of its
      * instances, or the greatest (see boundChoices for `least` and `kindOf`).
      * A binder that occurs both ways is solved for in this try.
      *
      * Where any instance is below the other side of a judgment, this one is:
      * it is below every other instance of a forall, and above every other
      * instance of an exists. That is about the subtype order, and the rules
      * can still fail to derive it. So it is what a judgment that is not to be
      * tried twice is derived with (RetryScope.JudgmentAllAtBounds), after the
      * ordinary rules have failed for the judgment around it.
      */
    private def directBounds(
        vars: NonEmptyList[(Type.Var.Bound, Kind)],
        in: Type,
        kindOf: Type => Option[Kind],
        least: Boolean
    ): Option[NonEmptyList[Option[Type]]] =
      directChoice(boundVariances(vars, in, kindOf), least)

    /** directBounds, from how each binder occurs (boundVariances). */
    private def directChoice(
        variances: NonEmptyList[Option[Variance]],
        least: Boolean
    ): Option[NonEmptyList[Option[Type]]] =
      Option.when(
        variances.exists(v =>
          v.contains(Variance.Covariant) || v.contains(Variance.Contravariant)
        )
      )(
        choiceAt(variances, least, None)
      )

    /** How each of `vars` occurs in `in`, for those of kind `*`: only they can
      * have a bound, which is a type of kind `*`. None for the others.
      */
    private def boundVariances(
        vars: NonEmptyList[(Type.Var.Bound, Kind)],
        in: Type,
        kindOf: Type => Option[Kind]
    ): NonEmptyList[Option[Variance]] =
      vars.map { case (b, kind) =>
        Option.when(kind.isType)(Type.occurrenceVariance(b, in, kindOf))
      }

    /** The witness for each binder, from how it occurs (boundVariances): the
      * bound its variance asks for, `bothWays` for one that occurs both ways,
      * and None for one that has no bound. See boundChoices for `least`.
      */
    private def choiceAt(
        variances: NonEmptyList[Option[Variance]],
        least: Boolean,
        bothWays: Option[Type]
    ): NonEmptyList[Option[Type]] = {
      // the instance below every other, and the one above every other
      val (covariant, contravariant) =
        if (least) (Type.bottom, Type.top) else (Type.top, Type.bottom)
      variances.map {
        case None                                        => None
        case Some(Variance.Covariant | Variance.Phantom) => Some(covariant)
        case Some(Variance.Contravariant)                => Some(contravariant)
        case Some(Variance.Invariant)                    => bothWays
      }
    }

    /** `ordinary`, the check of a term, and where it fails over hidden types
      * (aboutHiddenTypes), each of `attempts` in turn until one checks. An
      * attempt is the same term checked another way: with the variables of one
      * quantifier at their bounds (boundChoices), or against an existential
      * with what each call hides moved into a function's result
      * (checkSigmaSkolemized). The caller puts each attempt in the scope of its
      * retry (InRetry). When none checks the error is that of `ordinary`, so a
      * rejected program is told what it was told before there were attempts.
      * With no attempt to make, the failure of `ordinary` stands as it is,
      * state and all (retryWithReset). `site` names the term (RetrySite).
      *
      * The caller decides whether to call this at all: the state is kept so
      * `ordinary` can be undone, and a check inside many of those pays for each
      * (RefSpace.State.Fork). So a caller first sees that the scope allows a
      * retry (RetryScope.retriesTerms) and that there is something to try,
      * which has to be cheap to see.
      *
      * ==A retry inside a retry==
      *
      * A retry checks again every term inside the one it retries, and one of
      * those can need a retry of its own: with
      * `total: forall a. List[List[a]] -> Int`,
      * `total3: forall a. (List[List[a]], Int) -> Int` and
      * `ps: List[exists b. List[b]]`, both applications in
      * `total3(ps, total(ps))` need `a := exists x. x`, and the inner one is
      * checked again in the retry of the outer one. If each term had all its
      * retries each time it is checked, a nest of them would take time that
      * doubles with each level.
      *
      * So what the retries of a term came to is recorded (Env.retries), and a
      * term checked again inside a retry (RetryScope.remembersTerms) is checked
      * by what is recorded for it:
      *
      *   - nothing: the term failed no check over hidden types before, or was
      *     not reached. It is checked as outside any retry, and what its
      *     attempts come to is recorded.
      *   - one of its attempts checked: that attempt, at once. If it does not
      *     check this time and it was recorded outside any retry, the term is
      *     checked as if nothing were recorded: the types around it can be
      *     other than they were. If it was recorded inside a retry, the term is
      *     checked the ordinary way.
      *   - none did, inside a retry: the ordinary way.
      *
      * A failure of every attempt outside any retry is not recorded: the retry
      * of a term around this one can give it types that an attempt checks with.
      * With `feed2: forall b, c. (b -> Int, b, b, List[List[c]]) -> Int`, the
      * application in `k -> feed2(k, hide(True), hide(False), ps)` checked
      * against `exists a. (a -> Int) -> Int` fails every way while `a` is a
      * type to solve for, and checks with `b := exists x. x` once the lambda is
      * retried with `a` there.
      *
      * So over all the retries around it, a term has all its attempts at most
      * once, an attempt that had checked before fails at most twice, and every
      * other check of it is one pass. Outside any retry it has all its attempts
      * each time it is checked, which is once for a term in a nest, unless the
      * nest is inside something that checks a term twice outside any retry (a
      * quick look that falls back, or a let whose value hides a type that its
      * body lets escape, see checkExistentialLet). So a nest of terms that each
      * need a retry, or that each fail every retry, is checked a number of
      * times that grows as a power of its depth, and not one that doubles with
      * each level.
      *
      * ==What the record costs==
      *
      * What is recorded is read without regard to the types around the term,
      * which is what keeps the time down, and it has two costs.
      *
      * A term whose attempts all failed inside one retry has none in any retry
      * after it: not in a later attempt of the same term around it, and not in
      * the retry of a term further out, where they could check. With feed2 as
      * above, `k -> total3([[1]], feed2(k, ...))` is rejected: the application
      * of total3 is retried first, feed2 fails every way inside that retry, and
      * has no attempt left when the lambda is retried. Binding the inner
      * application to a name first is the way around it.
      *
      * And a term that checked by an attempt is checked by it again without its
      * ordinary check being made, though the types around it may now be ones
      * the ordinary check would fail on for another reason. With
      * `g: forall c, b. (c, c, b, b) -> Int`,
      * `g(x, 1, hide(True), hide(False))` fails over the hidden types of `b`
      * while the type of `x` is not known, and checks with `c` and `b` at
      * `exists x. x`. Checked again once `x` has a hidden type, it is checked
      * that way at once, where its ordinary check would fail over that hidden
      * type and an Int. This is still a type the application has.
      *
      * ==What is put at a bound==
      *
      * An attempt is only ever made for a term whose own ordinary check failed
      * over hidden types, in this check of it or an earlier one, with the
      * second cost above. A retry around a term does not put that term at a
      * bound: with `same: forall a. (a, a) -> Bool`, `same(1, "x")` inside a
      * term that is retried fails as it does anywhere.
      *
      * What a retry does change is the types the terms inside it are checked
      * with. `k -> (n = k(hide(True)).add(k(hide(False))); k(1).add(k("x")))`
      * against `exists a. (a -> Int) -> Int` fails over the hidden types of
      * `n`, which is where its first check stops, and checks whole with
      * `a := exists x. x`: `k(1)` and `k("x")` are both right at that type,
      * where `k -> k(1).add(k("x"))` alone fails over an Int and a String and
      * is not retried.
      */
    private def retryTerm[A](site: RetrySite, ordinary: Infer[A])(
        attempts: => List[(RetryAttempt, Infer[A])]
    ): Infer[A] = {
      def record(outcome: RetryOutcome): Infer[Unit] =
        GetEnv.flatMap(env =>
          lift(env.retries.update(seen => (seen.updated(site, outcome), ())))
        )

      // the ordinary way, then each attempt
      def all(inRetry: Boolean): Infer[A] =
        ordinary.retryWithReset { err =>
          val todo = if (aboutHiddenTypes(err)) attempts else Nil
          def loop(todo: List[(RetryAttempt, Infer[A])]): Infer[A] =
            todo match {
              // the state of the last attempt is undone by now, so this is
              // written where the checks after this one find it
              case Nil =>
                (if (inRetry) record(RetryOutcome.Failed) else unit) *> fail(
                  err
                )
              case (attempt, check) :: rest =>
                check
                  .flatMap(res =>
                    record(RetryOutcome.Checked(attempt, inRetry)).as(res)
                  )
                  .recoverWithReset(_ => loop(rest))
            }
          Option.when(todo.nonEmpty)(loop(todo))
        }

      GetEnv.flatMap { env =>
        if (!env.retryScope.remembersTerms) all(inRetry = false)
        else
          lift(env.retries.get).flatMap { seen =>
            seen.get(site) match {
              case None                      => all(inRetry = true)
              case Some(RetryOutcome.Failed) => ordinary
              case Some(RetryOutcome.Checked(attempt, inRetry)) =>
                attempts.collectFirst {
                  case (a, check) if a === attempt => check
                } match {
                  case Some(check) =>
                    // Failed is written first either way, so that this
                    // attempt is not made again if nothing else checks
                    check.recoverWithReset { _ =>
                      record(RetryOutcome.Failed) *> (if (inRetry) ordinary
                                                      else all(inRetry = true))
                    }
                  // The scope has no such attempt: in RetryScope.PerCall
                  // the ordinary check is the one per call.
                  case None => ordinary
                }
            }
          }
      }
    }

    /** `ordinary`, the derivation of a judgment, and where it fails over hidden
      * types (aboutHiddenTypes), each of `attempts` in turn until one succeeds:
      * the same judgment with the variables of one quantifier at their bounds
      * (boundChoices). When none succeeds the error is that of `ordinary`, and
      * with no attempt to make its failure stands as it is (retryWithReset).
      *
      * The caller decides whether to call this at all, as for retryTerm: it
      * sees that the scope allows a retry (RetryScope.retriesJudgments) and
      * that there is a variable of kind `*` to put at a bound.
      *
      * An attempt is made in RetryScope.JudgmentAtBounds, where no judgment is
      * tried again: trying again at each level of a nest of judgments that fail
      * would double the time with each level. That alone would not prove a
      * judgment that needs a bound inside another that does:
      * `forall a. List[a] -> Option[forall c. List[c] -> Int]` is below
      * `(exists b. List[b]) -> Option[(exists d. List[d]) -> Int]` with
      * `exists x. x` for both `a` and `c`, and `c` is instantiated in the
      * attempt made for `a`. So an attempt that fails over hidden types as well
      * is made once more in RetryScope.JudgmentAllAtBounds, where a judgment
      * goes to its bounds at once (see orAtBounds in deriveSubtype). Nothing is
      * tried twice in there either, so it is one more pass over the two types.
      *
      * So a judgment that fails over hidden types is derived at most twice for
      * each of its attempts, and a nest of them that all fail a number of times
      * that grows with the square of its depth. No term is checked inside a
      * judgment, so these retries are inside those of a term (retryTerm)
      * without the two multiplying beyond that.
      *
      * In JudgmentAllAtBounds a judgment is derived one way only. Where the
      * variables of a quantifier inside the attempt occur both ways, they are
      * solved for and not put at a bound, so two such quantifiers that each
      * need `exists x. x`, one inside the other, are not found.
      */
    private def retryJudgment[A](
        ordinary: Infer[A]
    )(attempts: => List[Infer[A]]): Infer[A] =
      ordinary.retryWithReset { err =>
        val todo = if (aboutHiddenTypes(err)) attempts else Nil
        def loop(todo: List[Infer[A]]): Infer[A] =
          todo match {
            case Nil          => fail(err)
            case next :: rest =>
              InRetry(RetryScope.JudgmentAtBounds, next).recoverWithReset {
                inner =>
                  // a judgment inside the attempt may need a bound of its own
                  if (aboutHiddenTypes(inner))
                    InRetry(RetryScope.JudgmentAllAtBounds, next)
                      .recoverWithReset(_ => loop(rest))
                  else loop(rest)
              }
          }
        Option.when(todo.nonEmpty)(loop(todo))
      }

    /** True when every free occurrence of `v` in `in` faces a hidden type of
      * `other`, reading the two types side by side: through a type constructor
      * applied to as many arguments on both sides, argument by argument, and
      * under the quantifiers of either. A hidden type of `other` is a variable
      * bound by an exists of `other` above that place, or one that was unpacked
      * from a value, which is an existential skolem: the variable itself, and
      * not a type that has one in it. Where the two sides can't be read side by
      * side down to an occurrence of `v`, this is false.
      *
      * This is what stands in, in RetryScope.JudgmentAllAtBounds, for the
      * ordinary rules having failed over hidden types, which is the test that a
      * bound is tried for `v` at all (aboutHiddenTypes). A witness for `v` is
      * compared with what `other` has at each of these places and with nothing
      * else. Where each is a hidden type, solving for `v` either succeeds, or
      * fails because two of them differ or one would escape, which is failing
      * over hidden types. So a bound for `v` there can only make a comparison
      * between hidden types go through, and what the rest of the two types have
      * is compared as it always is.
      *
      * A type that only has a hidden type in it is not enough.
      * `forall e. (e, e) -> Int` against
      * `((exists g. g) -> Int, (exists h. h) -> String) -> Int` has `e` facing
      * two function types that differ in their results, and the ordinary rules
      * fail on the Int and the String. The cost is that a variable facing a
      * whole package inside another judgment that is retried, as `c` in
      * `c -> Int` against `(exists d. List[d]) -> Int`, is solved for, and that
      * judgment is not proved.
      */
    private def facesHidden(
        env: Env,
        v: Type.Var.Bound,
        in: Type,
        other: Type
    ): Boolean = {
      def occurs(t: Type): Boolean =
        Type.freeBoundTyVars(t :: Nil).exists(_ === v)
      // `hidden` are the variables bound by an exists of `other` above
      // here. A type is as deep as it is written, so this is not a
      // recursion that needs to be stack safe.
      def loop(in: Type, other: Type, hidden: Set[Type.Var.Bound]): Boolean =
        !occurs(in) || (env.normalizeAliasHead(other) match {
          case Type.Exists(vars, o) =>
            loop(in, o, hidden ++ vars.iterator.map(_._1))
          case Type.ForAll(vars, o) =>
            loop(in, o, hidden -- vars.iterator.map(_._1))
          case o =>
            env.normalizeAliasHead(in) match {
              // v is free in `in`, so a variable here is v
              case Type.TyVar(_) =>
                o match {
                  case Type.TyVar(Type.Var.Skolem(_, _, existential, _)) =>
                    existential
                  case Type.TyVar(b: Type.Var.Bound) => hidden(b)
                  case _                             => false
                }
              case Type.ForAll(_, i)     => loop(i, o, hidden)
              case Type.Exists(_, i)     => loop(i, o, hidden)
              case inApply: Type.TyApply =>
                o match {
                  case otherApply: Type.TyApply =>
                    val (inHead, inArgs) = Type.unapplyAll(inApply)
                    val (otherHead, otherArgs) = Type.unapplyAll(otherApply)
                    (inArgs.length == otherArgs.length) && loop(
                      inHead,
                      otherHead,
                      hidden
                    ) &&
                    inArgs.iterator.zip(otherArgs.iterator).forall {
                      case (i, o) => loop(i, o, hidden)
                    }
                  case _ => false
                }
              case Type.TyConst(_) | Type.TyMeta(_) => false
            }
        })
      loop(in, other, Set.empty)
    }

    /** facesHidden for each binder of `vars` that `choice` has a witness for
      * (see boundChoices), where `in` is the body of their quantifier.
      */
    private def boundsFaceHidden(
        env: Env,
        vars: NonEmptyList[(Type.Var.Bound, Kind)],
        choice: NonEmptyList[Option[Type]],
        in: Type,
        other: Type
    ): Boolean =
      vars.toList.iterator.zip(choice.toList.iterator).forall {
        case ((b, _), Some(_)) => facesHidden(env, b, in, other)
        case (_, None)         => true
      }

    /** Prove `left <: ex` by choosing a witness for each variable of ex
      * (ExistsRight), in a new existential scope.
      */
    private def derivePack(
        left: Type,
        ex: Type.Exists,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[SubtypeProof.Draft] =
      Deeper(for {
        witnesses <- ex.vars.traverse { case (_, kind) => newExistential(kind) }
        child <- deriveSubtype(
          left,
          SubtypeProof.substitute(ex.vars, ex.in, witnesses),
          leftRegion,
          rightRegion,
          direction
        )
      } yield SubtypeProof.Derivation.ExistsRight(witnesses, child))

    /** A term of type `forall a. exists b. S` can be checked against
      * `exists c. forall d. T` in two orders, and neither proves all the other
      * does:
      *
      *   - instantiate a and open b, then pack c: a witness for c can name what
      *     b hides, as c := b needs in
      *     `forall a. exists b. (b, forall e. e -> e, List[a])`
      *     `<: exists c. forall d. (c, d -> d, List[Int])`
      *   - pack c and skolemize d, then instantiate a: a can be d's skolem, as
      *     a := t1 needs in (#2591) `forall a. exists b. (a, h, b)`
      *     `<: exists t5. forall t1. exists t2. (t1, t5, t2)`
      *
      * first is the first order and second the other. second runs when first
      * fails, from the state first started in, and if both fail first's error
      * is reported, so a rejected program is told what it was told before.
      *
      * Trying both orders at each level of a nest of such checks that fail
      * would double the time with each level. So second runs only outside any
      * retry, and in RetryScope.QuantifierOrder, where no check falls back
      * again, as quickLookOrElse does: the time is at most quadratic in the
      * depth of the nest. The cost is that inside a retry only the first order
      * is tried.
      *
      * The retry of a term is no such retry (RetryScope.retriesJudgments): a
      * judgment in one is derived as it is outside, since no term is checked
      * inside a judgment.
      */
    private def orElseOtherOrder[A](
        first: Infer[A],
        second: => Infer[A]
    ): Infer[A] =
      GetEnv.flatMap { env =>
        if (env.retryScope.retriesJudgments)
          first.recoverWithReset { err =>
            InRetry(RetryScope.QuantifierOrder, second)
              .recoverWithReset(_ => fail(err))
          }
        else first
      }

    /** Solve only a type judgment. Rigid variables introduced here belong to
      * proof binders, so they cannot become hidden types of terms.
      */
    def deriveSubtype(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[SubtypeProof.Draft] = {
      import SubtypeProof.Derivation._

      def sub(l: Type, r: Type): Infer[SubtypeProof.Draft] =
        deriveSubtype(l, r, leftRegion, rightRegion, direction)

      def withRigids(
          vars: NonEmptyList[(Type.Var.Bound, Kind)],
          source: Type,
          existential: Boolean
      )(check: Type => Infer[SubtypeProof.Draft])(
          rule: (
              NonEmptyList[Type.Var.Skolem],
              SubtypeProof.Draft
          ) => SubtypeProof.Draft
      ): Infer[SubtypeProof.Draft] =
        for {
          names <- vars.traverse { case (name, kind) =>
            newSkolemTyVar(name, kind, existential)
          }
          opened = SubtypeProof.substitute(
            vars,
            source,
            names.map(Type.TyVar(_))
          )
          child <- check(opened)
          proof <- checkEscapeSkols(
            names.toList,
            right,
            envTypes.map(left :: _),
            child,
            escaped =>
              if (existential)
                Error.ExistentialEscape(escaped, right, rightRegion)
              else
                Error.SubsumptionCheckFailure(
                  left,
                  right,
                  leftRegion,
                  rightRegion,
                  escaped,
                  direction
                )
          )((proof, names) => rule(names, proof))
        } yield proof

      def specialize(fa: Type.ForAll, target: Type): Infer[SubtypeProof.Draft] =
        specializeAt(fa, target, fa.vars.map(_ => None))

      def pack(source: Type, ex: Type.Exists): Infer[SubtypeProof.Draft] =
        derivePack(source, ex, leftRegion, rightRegion, direction)

      def application(
          lf: Type,
          la: Type,
          rf: Type,
          ra: Type,
          variance: Variance
      ): Infer[SubtypeProof.Draft] =
        sub(lf, rf).flatMap { prefix =>
          deriveArgument(variance, la, ra, leftRegion, rightRegion, direction)
            .map(Apply(prefix, _))
        }

      // specialize, with the witness for each binder of `fa` that `choice`
      // gives one for, in the order of the binders. None is a binder to
      // solve for, as specialize does for all of them.
      def specializeAt(
          fa: Type.ForAll,
          target: Type,
          choice: NonEmptyList[Option[Type]]
      ): Infer[SubtypeProof.Draft] =
        for {
          witnesses <- fa.vars.zipWith(choice)((_, _)).traverse {
            case ((_, kind), None) => newMetaType(kind).widen[Type]
            case (_, Some(w))      => pure(w)
          }
          child <- sub(
            SubtypeProof.substitute(fa.vars, fa.in, witnesses),
            target
          )
        } yield ForallLeft(witnesses, child)

      // pack, with the witness for each binder of `ex` that `choice` gives
      // one for, in the order of the binders. None is a binder to solve
      // for, as pack does for all of them.
      def packAt(
          source: Type,
          ex: Type.Exists,
          choice: NonEmptyList[Option[Type]]
      ): Infer[SubtypeProof.Draft] =
        Deeper(for {
          witnesses <- ex.vars.zipWith(choice)((_, _)).traverse {
            case ((_, kind), None) => newExistential(kind).widen[Type]
            case (_, Some(w))      => pure(w)
          }
          child <- sub(
            source,
            SubtypeProof.substitute(ex.vars, ex.in, witnesses)
          )
        } yield ExistsRight(witnesses, child))

      /** `ordinary`, which derives `source <: target`, and if it fails, the
        * same judgment with the binders of `fa` or of `ex` at their bounds.
        *
        * `fa` is `source` when the judgment is one that `ordinary` instantiates
        * a forall on the left for, and `ex` is `target` when it is one that
        * `ordinary` packs an existential on the right for. Both are given where
        * `ordinary` can do either.
        *
        * The ordinary rules solve for a witness with a meta, which holds one
        * type with no quantifier. That is not enough where the witness has to
        * stand for many types at once, as it does against an existential that
        * each call of a function, or each item of a list, fills in for itself
        * (issue 2586):
        *
        *   - `forall a. List[a] -> Int <: (exists b. List[b]) -> Int`. No one
        *     type is what every argument hides, but `a := exists x. x` gives
        *     `List[exists x. x] -> Int`, which takes any of them.
        *   - `Bool -> exists a. (a -> Int) <: exists a. Bool -> (a -> Int)`. No
        *     one type is what every call hides, but `a := forall x. x` gives
        *     `Bool -> ((forall x. x) -> Int)`, which any of them is.
        *
        * Both are instances of rules the checker already has: ForallLeft and
        * ExistsRight hold for any witness of the binder's kind, and the premise
        * is derived by the ordinary rules. So this only chooses what to try. A
        * wrong choice makes the premise fail, and can't prove a judgment that
        * does not hold.
        *
        * The choice is by how the variable occurs in the quantifier's body
        * (Type.occurrenceVariance), for a variable of kind `*`:
        *
        *   - only covariantly, or not at all: `forall x. x` on the left, which
        *     makes the body the least of its instances, and `exists x. x` on
        *     the right, which makes it the greatest. If any instance proves the
        *     judgment, this one does.
        *   - only contravariantly: the other one, for the same reason.
        *   - both ways: there is no least or greatest instance. Where some
        *     other variable is one way, the first try solves for this one with
        *     those at their bounds. Then all such variables are tried at
        *     `exists x. x`, and then all at `forall x. x`, since either can be
        *     the one that works: `forall a. List[a] -> List[a]` is below
        *     `(exists b. List[b]) -> exists b. List[b]` with
        *     `a := exists x. x`. With several such variables, one at each bound
        *     is not tried.
        *
        * A variable of a higher kind is solved for, since the two bounds are
        * types of kind `*`.
        *
        * It is tried only where the ordinary rules failed over a hidden type
        * (aboutHiddenTypes). `forall a. (a, a) -> Bool` is below
        * `(Int, String) -> Bool` with `a := exists x. x` as well, but no hidden
        * type is why `Int` is not `String`, and that stays an error.
        *
        * Where the ordinary rules succeed, the only cost is the state kept so
        * that they could be undone (recoverWithReset), which is not kept where
        * no binder is of kind `*` and so none has a bound. A judgment is only
        * as deep as its types, so these don't nest the way the checks of a long
        * list literal do.
        *
        * Where they fail over a hidden type, the bounds are tried as
        * retryJudgment says, which also says what a nest of such judgments
        * costs, and why the last attempt is made in
        * RetryScope.JudgmentAllAtBounds. In there a quantifier goes to its
        * bounds at once, without the ordinary rules having failed for it, so
        * the two limits above have to be kept another way:
        *
        *   - only where how its variables occur decides the bounds
        *     (directBounds), since nothing is tried twice there;
        *   - only where each variable that gets a bound faces nothing but
        *     hidden types of the other side (facesHidden), so that a bound
        *     stands in for hidden types and nothing else.
        *     `forall a. (a, a) -> Bool` against `(Int, String) -> Bool` is
        *     derived the ordinary way in there too, and fails as it does
        *     anywhere, whatever else the two types have in them.
        *
        * Where both `fa` and `ex` are given that is the forall, as in
        * `ordinary`, and the judgment that leaves has `ex` on its right to go
        * the same way. It is `ex` where only its variables are decided: a bound
        * names nothing `fa` hides, so packing first loses nothing.
        *
        * Going to a bound at once always leaves a judgment between smaller
        * types to derive, so this ends. The one instance that is the quantified
        * type again is that of a body that is its own variable, `forall x. x`
        * at `x := forall x. x`, and a judgment with that on its left, or
        * `exists x. x` on its right, is proved by the exact matcher before this
        * is reached: any type is that variable's witness.
        */
      def orAtBounds(
          fa: Option[Type.ForAll],
          source: Type,
          target: Type,
          ex: Option[Type.Exists],
          env: Env
      )(ordinary: Infer[SubtypeProof.Draft]): Infer[SubtypeProof.Draft] = {
        // `env` is the environment the judgment is derived in: for the
        // scope, and the variances of the type constructors
        val kindOf: Type => Option[Kind] = env.getKindOpt(_)
        if (env.retryScope.startsAtBounds)
          fa.flatMap { f =>
            directBounds(f.vars, f.in, kindOf, least = true)
              .filter(boundsFaceHidden(env, f.vars, _, f.in, target))
              .map(specializeAt(f, target, _))
          }.orElse {
            ex.flatMap { e =>
              directBounds(e.vars, e.in, kindOf, least = false)
                .filter(boundsFaceHidden(env, e.vars, _, e.in, source))
                .map(packAt(source, e, _))
            }
          }.getOrElse(ordinary)
        else if (
          !env.retryScope.retriesJudgments ||
          !(fa.exists(_.vars.exists(_._2.isType)) || ex.exists(
            _.vars.exists(_._2.isType)
          ))
        ) ordinary
        else
          retryJudgment(ordinary) {
            fa.toList.flatMap { f =>
              boundChoices(f.vars, f.in, kindOf, least = true).map {
                case (_, choice) => specializeAt(f, target, choice)
              }
            } :::
              ex.toList.flatMap { e =>
                boundChoices(e.vars, e.in, kindOf, least = false).map {
                  case (_, choice) => packAt(source, e, choice)
                }
              }
          }
      }

      // The judgment without the unused binders that would need a witness:
      // those of a forall at the root of the left, which is instantiated,
      // and of an existential at the root of the right, which is packed,
      // each with a type for every binder of that block. Nothing constrains
      // the type for a binder the body does not use, and a proof has to
      // name one. No type in scope need have the binder's kind (every kind
      // has a type, but not always one in scope): closeSubtype then has
      // nothing to put for it and fails, and the annotation the proof was
      // for is left without one.
      //
      // The type without those binders is the same type, so the proof goes
      // through it instead: Rebase restates the left as `l1`, and for the
      // right `r1 <: r` is Same. None when neither root block has an unused
      // binder, and the rules below then apply to the two types as written.
      //
      // Only the root block is looked at. A binder of a later block gets
      // its witness, if it needs one, when the proof reaches that block,
      // and dropping it here would change which rule applies now:
      // `forall a. exists u. T` with `u` unused is a forall over an
      // existential, which is instantiated before the right is packed, and
      // `forall a. T` is not. A judgment the first order proves is not
      // always proved the other way (SubtypeHuntRegressionTest has one).
      //
      // A binder that is used only under phantom arguments is not dropped,
      // and nothing constrains its witness either. closeSubtype still looks
      // in scope for a type of its kind, and has no proof where none is
      // there (InferSubtypeProofTest, "a witness nothing constrains is
      // filled in by its kind").
      def withoutUnusedBinders(
          l: Type,
          r: Type
      ): Option[Infer[SubtypeProof.Draft]] = {
        // the binders of the block that `in` uses, when it does not use all
        def used(
            vars: NonEmptyList[(Type.Var.Bound, Kind)],
            in: Type
        ): Option[List[(Type.Var.Bound, Kind)]] = {
          val free = Type.freeBoundTyVars(in :: Nil).toSet
          val kept = vars.toList.filter { case (b, _) => free(b) }
          Option.when(kept.length < vars.length)(kept)
        }
        val l1 = l match {
          case Type.ForAll(vars, in) => used(vars, in).map(Type.forAll(_, in))
          case _                     => None
        }
        val r1 = r match {
          case Type.Exists(vars, in) => used(vars, in).map(Type.exists(_, in))
          case _                     => None
        }
        (l1, r1) match {
          case (None, None) => None
          case _            =>
            Some(sub(l1.getOrElse(l), r1.getOrElse(r)).map { proof =>
              val toRight = r1.fold(proof)(Trans(_, proof, Same))
              l1.fold(toRight)(Rebase(_, toRight))
            })
        }
      }

      for {
        env <- GetEnv
        l0 <- zonkHead(left)
        r0 <- zonkHead(right)
        same = l0.sameAs(r0)
        l = if (same) l0 else env.normalizeAliasHead(l0)
        r = if (same) r0 else env.normalizeAliasHead(r0)
        proof <-
          if (l.sameAs(r) || env.sameThroughPrefixAliases(l, r)) pure(Same)
          else
            withoutUnusedBinders(l, r) match {
              case Some(restated) => restated
              case None           =>
                (l, r) match {
                  case (_, Type.ForAll(vars, body)) =>
                    withRigids(vars, body, existential = false)(sub(l, _))(
                      ForallRight(_, _)
                    )
                  case (Type.Exists(vars, body), _) =>
                    withRigids(vars, body, existential = true)(sub(_, r))(
                      ExistsLeft(_, _)
                    )
                  // The two cases above took a forall on the right and an
                  // existential on the left. Naming what is left lets the compiler
                  // check that the cases below are all there are.
                  case (
                        l: (Type.ForAll | Type.Leaf | Type.TyApply),
                        r: Type.Rho
                      ) =>
                    exactSubtype(l, r, leftRegion, rightRegion) match {
                      case Some(exact) => exact
                      case None        =>
                        val lifted = Type
                          .covariantForall(
                            r,
                            env.getKindOpt,
                            inspectForall(env)
                          )
                          .flatMap { path =>
                            Type
                              .liftForall(
                                r,
                                path,
                                env.getKindOpt,
                                inspectForall(env)
                              )
                              .map((path, _))
                          }
                        lifted match {
                          case Some((path, target)) =>
                            sub(l, target).map(LiftForall(path, _))
                          case None =>
                            (l, r) match {
                              // fa's body can be an alias of an existential, as
                              // Hide is in `forall t. Hide`. Instantiating fa first
                              // lets a witness for ex name what fa hides. With a
                              // forall under ex the other order is tried too (see
                              // orElseOtherOrder).
                              case (fa: Type.ForAll, ex: Type.Exists)
                                  if env.existsAtRoot(fa.in).nonEmpty =>
                                orAtBounds(Some(fa), l, ex, Some(ex), env) {
                                  if (env.forallUnderExists(ex))
                                    orElseOtherOrder(
                                      specialize(fa, ex),
                                      pack(l, ex)
                                    )
                                  else specialize(fa, ex)
                                }
                              case (_, ex: Type.Exists) =>
                                orAtBounds(None, l, ex, Some(ex), env)(
                                  pack(l, ex)
                                )
                              case (fa: Type.ForAll, _) =>
                                orAtBounds(Some(fa), l, r, None, env)(
                                  specialize(fa, r)
                                )
                              case (meta: Type.TyMeta, Type.Tau(tau))
                                  if env.isTauThroughAliases(tau) =>
                                unifyTau(
                                  Type.Tau(meta),
                                  tau,
                                  leftRegion,
                                  rightRegion,
                                  direction
                                ).as(Same)
                              case (Type.Tau(tau), meta: Type.TyMeta)
                                  if env.isTauThroughAliases(tau) =>
                                unifyTau(
                                  tau,
                                  Type.Tau(meta),
                                  leftRegion,
                                  rightRegion,
                                  direction
                                ).as(Same)
                              case (
                                    l: (Type.Leaf | Type.TyApply),
                                    r @ Type.TyApply(rf, ra)
                                  ) =>
                                for {
                                  (fk, ak) <- validateKinds(r, rightRegion)
                                  (lf, la) <- unifyTyApp(
                                    l,
                                    fk,
                                    ak,
                                    leftRegion,
                                    rightRegion,
                                    direction
                                  )
                                  p <- application(
                                    lf,
                                    la,
                                    rf,
                                    ra,
                                    fk.arg.variance
                                  )
                                } yield p
                              case (l @ Type.TyApply(lf, la), r: Type.Leaf) =>
                                for {
                                  (fk, ak) <- validateKinds(l, leftRegion)
                                  (rf, ra) <- unifyTyApp(
                                    r,
                                    fk,
                                    ak,
                                    rightRegion,
                                    leftRegion,
                                    direction.flip
                                  )
                                  p <- application(
                                    lf,
                                    la,
                                    rf,
                                    ra,
                                    fk.arg.variance
                                  )
                                } yield p
                              case (l: Type.Leaf, r: Type.Leaf) =>
                                unifyTau(
                                  Type.Tau(l),
                                  Type.Tau(r),
                                  leftRegion,
                                  rightRegion,
                                  direction
                                ).as(Same)
                            }
                        }
                    }
                }
            }
      } yield proof
    }

    private def deriveArgument(
        variance: Variance,
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[SubtypeProof.Argument[Type.Var.Skolem]] = {
      import SubtypeProof.Argument

      variance match {
        case Variance.Covariant =>
          deriveSubtype(left, right, leftRegion, rightRegion, direction).map(
            Argument.Co(_)
          )
        case Variance.Contravariant =>
          deriveSubtype(right, left, rightRegion, leftRegion, direction.flip)
            .map(Argument.Contra(_))
        case Variance.Invariant =>
          deriveInvariant(left, right, leftRegion, rightRegion, direction)
            .map { case (lr, rl) => Argument.Invariant(lr, rl) }
        case Variance.Phantom => pure(Argument.Phantom)
      }
    }

    /** Prove `left` and `right` equal, for an invariant position: the result is
      * a proof of `left <: right` and a proof of `right <: left`, in that
      * order.
      *
      * This keeps rho unification where it applied before proofs: two types
      * with no quantifier are unified, and both proofs are then Same or built
      * from Same. A quantified argument is compared both ways with
      * deriveSubtype. A tau meta still cannot hold a rho that is not a tau.
      */
    private def deriveInvariant(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region,
        direction: Error.Direction
    ): Infer[(SubtypeProof.Draft, SubtypeProof.Draft)] = {
      import SubtypeProof.{Argument, Derivation}
      import Derivation.{Apply, Same}

      def equal(
          l: Type,
          r: Type
      ): Infer[(SubtypeProof.Draft, SubtypeProof.Draft)] =
        deriveInvariant(l, r, leftRegion, rightRegion, direction)

      for {
        env <- GetEnv
        l0 <- zonkHead(left)
        r0 <- zonkHead(right)
        same = l0.sameAs(r0)
        l = if (same) l0 else env.normalizeAliasHead(l0)
        r = if (same) r0 else env.normalizeAliasHead(r0)
        pair <-
          if (l.sameAs(r)) pure((Same, Same))
          else
            (l, r) match {
              case (Type.Tau(lt), Type.Tau(rt))
                  if env
                    .isTauThroughAliases(lt) && env.isTauThroughAliases(rt) =>
                unifyTau(lt, rt, leftRegion, rightRegion, direction).as(
                  (Same, Same)
                )
              case (l @ Type.TyApply(lf, la), r @ Type.TyApply(rf, ra)) =>
                for {
                  // Both applications are kind-checked, and an ill-kinded one
                  // fails here. Only one head's kind is kept, for its variance:
                  // `equal(lf, rf)` below makes the two heads the same type.
                  // If one head is a meta its kind can have a less specific
                  // variance than the constructor it is solved to. Whichever
                  // is read, the arguments are proved equal in both
                  // directions, which holds at every variance.
                  _ <- validateKinds(l, leftRegion)
                  (kind, _) <- validateKinds(r, rightRegion)
                  (lfProof, rfProof) <- equal(lf, rf)
                  (laProof, raProof) <- equal(la, ra)
                } yield {
                  val (lr, rl) = kind.arg.variance match {
                    case Variance.Covariant =>
                      (Argument.Co(laProof), Argument.Co(raProof))
                    case Variance.Contravariant =>
                      (Argument.Contra(raProof), Argument.Contra(laProof))
                    case Variance.Invariant =>
                      (
                        Argument.Invariant(laProof, raProof),
                        Argument.Invariant(raProof, laProof)
                      )
                    case Variance.Phantom =>
                      (Argument.Phantom, Argument.Phantom)
                  }
                  (Apply(lfProof, lr), Apply(rfProof, rl))
                }
              case (_: (Type.ForAll | Type.Exists), _) |
                  (_, _: (Type.ForAll | Type.Exists)) =>
                deriveSubtype(l, r, leftRegion, rightRegion, direction).flatMap {
                  lr =>
                    deriveSubtype(r, l, rightRegion, leftRegion, direction.flip)
                      .map((lr, _))
                }
              case _ =>
                fail(
                  Error.NotUnifiable(l, r, leftRegion, rightRegion, direction)
                )
            }
      } yield pair
    }

    /** SubtypeProof.exact, with the witnesses it chose validated. None means
      * that shortcut did not apply, and the other rules can still prove the
      * judgment.
      */
    private def exactSubtype(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region
    ): Option[Infer[SubtypeProof.Draft]] =
      SubtypeProof.exact(left, right).map { case (inst, proof) =>
        // validateSubs also rejects solutions still naming solver binders.
        validateSubs(inst.subs.toList, leftRegion, rightRegion, Map.empty)
          .parProductR(
            validateSubs(inst.toSubs.toList, rightRegion, leftRegion, Map.empty)
          )
          .as(proof)
      }

    /** deriveSubtype, with one more way to pack an existential at the root of
      * `right`, tried only after the ordinary rules have failed.
      *
      * ==The problem==
      *
      * A function that returns an existential can hide another type on each
      * call:
      *
      * {{{
      * def pick(b: Bool) -> exists a. (a -> Int):
      *   if b: (x: Int) -> x
      *   else: (_: String) -> 0
      * }}}
      *
      * `exists a. Bool -> (a -> Int)` promises one hidden type for all the
      * calls. To pack `pick` into it the ordinary rule needs a single `w` with
      * `Bool -> exists a. (a -> Int) <: Bool -> (w -> Int)`. It is neither Int
      * nor String, and the type a call hides has no name outside that call, so
      * solving for `w` fails (ExistentialEscape).
      *
      * ==The rule==
      *
      * Pick the witness for each variable from how it occurs in the body `T` of
      * the existential (Type.occurrenceVariance):
      *
      *   - only covariantly, not at all, or only under phantom parameters:
      *     `Type.top`, which is `exists x. x`
      *   - only contravariantly: `Type.bottom`, which is `forall x. x`
      *   - both ways, or under an invariant parameter: there is none, and the
      *     rule does not apply. Nor does it for a variable whose kind is not
      *     Type, since top and bottom have kind Type.
      *
      * Then derive `left <: T[witnesses]` with the ordinary rules, and conclude
      * with `ExistsRight(witnesses, _)`.
      *
      * ==Why it is sound==
      *
      * The rule is no new axiom. It is a choice of witnesses for a rule the
      * proof system already has. ExistsRight is sound for any witnesses of the
      * binders' kinds: `T[w] <: exists a. T[a]`, by hiding `w`. Its premise
      * `left <: T[witnesses]` is derived by the ordinary rules, and the
      * finished proof is replayed by SubtypeProof.Checker like any other, which
      * knows nothing of this rule. So the variance of a variable only decides
      * which witness is worth trying. A wrong choice makes the premise fail. It
      * can't prove a judgment that does not hold. And both witnesses are closed
      * types, so no skolem of the proof or of the term can escape through them.
      *
      * ==Why these witnesses succeed==
      *
      * Every `X` of kind Type packs into top, `X <: exists x. x`, and bottom
      * instantiates to it, `forall x. x <: X`. So where `a` is covariant in
      * `T`, `T[X] <: T[top]` for every `X`, and where it is contravariant,
      * `T[X] <: T[bottom]`. Either way one instance of `T` is above all the
      * others, and it is the one that holds whatever each call hides. For
      * `pick`:
      *
      * {{{
      * Bool -> exists a. (a -> Int)  <:  exists a. Bool -> (a -> Int)
      *   ExistsRight(a := forall x. x), which leaves
      * Bool -> exists a. (a -> Int)  <:  Bool -> ((forall x. x) -> Int)
      *   Apply: a function result is covariant, which leaves
      * exists a. (a -> Int)  <:  (forall x. x) -> Int
      *   ExistsLeft(s): `s` names what this one call hides, which leaves
      * s -> Int  <:  (forall x. x) -> Int
      *   Apply: a function argument is contravariant, which leaves
      * forall x. x  <:  s
      *   ForallLeft(x := s), then Same
      * }}}
      *
      * (InferSubtypeProofTest checks that this is the proof.) The covariant
      * case is the mirror image: it ends in `s <: exists x. x`, proved by
      * `ExistsRight(x := s)`.
      *
      * Read as a program: whoever opens the packed value gets a
      * `Bool -> (a -> Int)` for an `a` it knows nothing about. It can only pass
      * the result a value that has every type, and such a value is an Int for
      * the one call and a String for the other.
      *
      * An invariant variable has no such reading.
      * `Bool -> exists a. (a, a -> Int)` is not
      * `exists a. Bool -> (a, a -> Int)`: with one hidden type for all the
      * calls, the `a` from one call could be given to the `a -> Int` from
      * another, an Int to a function on Strings. The witness would have to be
      * above and below every type at once.
      *
      * ==Where it is used==
      *
      * closeSubtype uses it for a proof asked for between two given types, in
      * every case above. checkExistsRoot uses it to pack a term it checked
      * against an existential whose variable skolemize moved into a function
      * result because it is covariant there. (A lone covariant variable is
      * often not even a case for this rule, since the two types are then one
      * type in two spellings, see prenexEquivalent. The rule is reached where
      * that check can't see it, such as a forall under the existential.)
      * atDeclared uses it for a term that was checked with a contravariant
      * variable moved the same way (checkSigmaSkolemized), where the two
      * spellings may need a proof to relate them.
      *
      * deriveSubtype tries bounds of its own (orAtBounds), at any depth of a
      * judgment and for a forall on the left as well, and termSubtype does for
      * the forall at the root of a term's type, but only where the failure is
      * over hidden types, since it also decides whether a term has a type and
      * an argument of the wrong type has to stay an error. This rule is for a
      * judgment between two types that were both written, and tries the bounds
      * for the existential at the root of `right` whatever the failure was.
      */
    private def deriveSubtypeOrBound(
        left: Type,
        right: Type,
        leftRegion: Region,
        rightRegion: Region
    ): Infer[SubtypeProof.Draft] = {
      def derive(target: Type) =
        deriveSubtype(
          left,
          target,
          leftRegion,
          rightRegion,
          Error.Direction.ExpectRight
        )

      derive(right).recoverWithReset { err =>
        GetEnv.flatMap { env =>
          val witnesses = env.existsAtRoot(right).flatMap { ex =>
            ex.vars
              .traverse { case (b, k) =>
                if (k == Kind.Type)
                  Type.occurrenceVariance(b, ex.in, env.getKindOpt) match {
                    case Variance.Covariant | Variance.Phantom => Some(Type.top)
                    case Variance.Contravariant => Some(Type.bottom)
                    case Variance.Invariant     => None
                  }
                else None
              }
              .map((ex, _))
          }
          witnesses match {
            case Some((ex, ws)) =>
              derive(SubtypeProof.substitute(ex.vars, ex.in, ws))
                .map(SubtypeProof.Derivation.ExistsRight(ws, _))
            case None => fail(err)
          }
        }
      }
    }

    /** Produce a replayable certificate under the caller's lexical type
      * binders. Give those binders rigid identities during inference. In the
      * finished proof, resolve witness metas, restore the caller's names, and
      * bind each proof-local skolem where its quantifier rule introduced it.
      */
    def closeSubtype(
        left: Type,
        right: Type,
        scope: Map[Type.Var.Bound, Kind],
        leftRegion: Region,
        rightRegion: Region
    ): Infer[SubtypeProof] =
      for {
        env <- GetEnv
        (freeze, thaw) <- rigidSubstitution(scope)
        l = Type.substituteVar(left, freeze)
        r = Type.substituteVar(right, freeze)
        // Even Same can skip a malformed subterm, so kind-check both endpoints.
        // The rules check kind compatibility where they substitute a witness.
        // For example, `forall f: * -> *. f` can specialize to List, whose
        // covariant kind is more specific than the binder's invariant kind.
        _ <- kindOf(l, leftRegion).parProduct(kindOf(r, rightRegion)).void
        draft <-
          if (l.sameAs(r)) pure(SubtypeProof.Derivation.Same)
          else if (
            SubtypeProof.prenexEquivalent(
              l,
              r,
              env.getKindOpt,
              env.normalizeAliasHead
            )
          )
            pure(
              SubtypeProof.Derivation.Rebase(r, SubtypeProof.Derivation.Same)
            )
          // The two types are given and no term is at hand, so there is
          // no witness to read off one. Where the ordinary rules find none,
          // deriveSubtypeOrBound tries the top or bottom type, by variance.
          else deriveSubtypeOrBound(l, r, leftRegion, rightRegion)
        closed <- {
          lazy val resolveWitness: Type.Meta => Infer[Option[Type.Tau]] = {
            meta =>
              readMeta(meta).flatMap {
                case Some(solution) =>
                  Type.Tau.zonkMeta(solution)(resolveWitness).map(Some(_))
                case None =>
                  // A phantom argument may leave a proof-local witness unused.
                  val constant =
                    if (meta.kind == Kind.Type) Some(Type.IntType)
                    else
                      env.variances.toList
                        .sortBy { case (c, _) =>
                          (c.packageName.asString, c.name.ident.asString)
                        }
                        .collectFirst {
                          case (c, kind)
                              if Kind.leftSubsumesRight(meta.kind, kind) =>
                            Type.TyConst(c)
                        }
                  constant match {
                    case Some(tc) => pure(Some(Type.Tau(tc)))
                    case None     =>
                      fail(
                        Error.UnexpectedMeta(
                          meta,
                          Type.TyMeta(meta),
                          leftRegion,
                          rightRegion
                        )
                      )
                  }
              }
          }
          SubtypeProof.close(
            draft,
            Type.zonkMeta(_)(resolveWitness),
            // A skolem left in a witness is one used outside the scope of
            // the rule that introduced it. We know of no judgment that
            // gets this far with one: deriveSubtype checks each skolem
            // against the types in its scope as its rule closes
            // (checkEscapeSkols), and a witness is in those types. A proof
            // with such a witness would not replay, so it is refused here
            // if one ever does.
            witness =>
              Type.freeTyVars(witness :: Nil).collectFirst {
                case sk: Type.Var.Skolem => sk
              } match {
                case Some(sk) =>
                  fail(
                    Error.SubsumptionCheckFailure(
                      left,
                      right,
                      leftRegion,
                      rightRegion,
                      NonEmptyList.one(Type.TyVar(sk)),
                      Error.Direction.ExpectRight
                    )
                  )
                case None => pure(witness)
              },
            thaw,
            scope.keySet ++ Type.tyVarBinders(left :: right :: Nil)
          )
        }
      } yield closed

    /** for a type to be unified, we mean we can substitute in either direction
      */
    def unifyType(
        t1: Type,
        t2: Type,
        r1: Region,
        r2: Region,
        direction: Error.Direction
    ): Infer[Unit] =
      (t1, t2) match {
        case (rho1: Type.Rho, rho2: Type.Rho) =>
          unifyRho(rho1, rho2, r1, r2, direction)
        case (t1, t2) =>
          deriveInvariant(t1, t2, r1, r2, direction).void
      }

    private val emptyRef = lift(RefSpace.newRef[Option[Type.Tau]](None))

    /** Allocate a new Meta variable which will point to a Tau (no forall or
      * exists anywhere) type
      */
    def newMetaAt(
        kind: Kind,
        existential: Boolean,
        level: Int
    ): Infer[Type.TyMeta] =
      for {
        id <- nextId
        ref <- emptyRef
        meta = Type.Meta(kind, id, existential, level, ref)
      } yield Type.TyMeta(meta)

    def newMetaType0(kind: Kind, existential: Boolean): Infer[Type.TyMeta] =
      GetEnv.flatMap(env => newMetaAt(kind, existential, env.level))

    def newMetaType(kind: Kind): Infer[Type.TyMeta] =
      newMetaType0(kind, existential = false)

    // the common case of a Meta with Kind = Type
    val newMeta: Infer[Type.TyMeta] = newMetaType(Kind.Type)

    def newExistential(kind: Kind): Infer[Type.TyMeta] =
      newMetaType0(kind, existential = true)

    /** A skolem for a hidden type of a value unpacked from an existential, by a
      * pattern match or by using the value where its body's type is expected.
      * It names the hidden type of that one value, so it must not leave a place
      * that can unpack a different value each time it runs, such as a function
      * body (see checkUnpackEscape). This records that one was made.
      *
      * from are the types of the value it is unpacked from, which can choose
      * the hidden type by anything free in them, so the hidden type stands for
      * those too (see freeTyVarsThroughUnpacks).
      */
    def newUnpackSkolem(
        tv: Type.Var.Bound,
        kind: Kind,
        from: List[Type]
    ): Infer[Type.Var.Skolem] =
      for {
        sk <- newSkolemTyVar(tv, kind, existential = true)
        env <- GetEnv
        _ <- lift(env.unpacks.get.flatMap { u =>
          env.unpacks.set(
            u.copy(
              last = sk.id,
              unpackedFrom = u.unpackedFrom.updated(sk.id, from)
            )
          )
        })
      } yield sk

    /** newUnpackSkolem for a type parameter of a constructor that a pattern
      * binds, which the match it is in would have to pack again.
      */
    def newPatternSkolem(
        tv: Type.Var.Bound,
        kind: Kind,
        from: List[Type]
    ): Infer[Type.Var.Skolem] =
      for {
        sk <- newSkolemTyVar(tv, kind, existential = true)
        env <- GetEnv
        _ <- lift(env.unpacks.get.flatMap { u =>
          env.unpacks.set(
            Unpacks(
              sk.id,
              u.patternBound + sk.id,
              u.unpackedFrom.updated(sk.id, from)
            )
          )
        })
      } yield sk

    /** The free type variables of ts, with every solved meta resolved,
      * existential ones too (zonkThroughAll), and those of the types each
      * hidden type among them was unpacked from (newUnpackSkolem), and so on.
      *
      * A hidden type is chosen by the value it is unpacked from, so it can
      * depend on any type free in that value's type. Using
      * `hidden: forall r. exists b. Iso[r, b]` at a skolem sk unpacks
      * `exists b. Iso[sk, b]`, whose hidden type can be Box[sk]. So a skolem
      * escapes wherever such a hidden type does, though no type there names it.
      *
      * The callers ask whether a skolem is in a type outside its scope, or in
      * the witness of an existential whose scope is outside it, and an
      * existential meta from outside can't have a witness that names a skolem
      * made inside. So this looks past existential metas, which zonk does not:
      * with `w: exists b. Wrap[b]` for
      * `struct Wrap[b](p: forall r. Iso[r, b])`, checking a Wrap's field solves
      * b's existential meta, and solving it to the skolem for r makes the field
      * one Iso for every r.
      */
    private def freeTyVarsThroughUnpacks(
        ts: List[Type]
    ): Infer[SortedSet[Type.Var]] =
      ts.traverse(Type.zonkMeta(_)(zonkThroughAll)).flatMap { zonked =>
        // freeTyVars is a List in order of first appearance, with no repeats,
        // so the work below is done in an order no Set iteration decides
        val vs = Type.freeTyVars(zonked)
        hiddenIn(vs) match {
          // no hidden type, so nothing to follow
          case Nil    => pure(SortedSet.from(vs))
          case hidden =>
            GetEnv.flatMap { env =>
              lift(env.unpacks.get).flatMap { unpacks =>
                unpackedFromReachable(unpacks, hidden).map { from =>
                  SortedSet
                    .from(vs) ++ from.valuesIterator.flatMap(Type.freeTyVars(_))
                }
              }
            }
        }
      }

    /** Resolve every solved meta, existential ones too, without writing
      * anything back. zonk does not look past an existential meta, but a hidden
      * type that escapes into one has still escaped.
      */
    private val zonkThroughAll: Type.Meta => Infer[Option[Type.Tau]] = {
      lazy val fn: Type.Meta => Infer[Option[Type.Tau]] = { m =>
        readMeta(m).flatMap {
          case None      => pureNone
          case Some(sol) => Type.Tau.zonkMeta(sol)(fn).map(Some(_))
        }
      }
      fn
    }

    /** Run fa, then fail if a skolem made inside it for a hidden type of an
      * unpacked existential (newUnpackSkolem) is free in a type outside: the
      * environment's types or outside(a).
      *
      * fa is a place that can see more than one value, such as a function body
      * or a type argument of a type constructor, and each value can be unpacked
      * with a different hidden type. No one type outside can name all of them:
      * in `def f(x: exists a. (a, a -> Int)): (fst(x), snd(x))` the result type
      * `(sk, sk -> Int)` would let a caller apply one call's function to
      * another call's value.
      *
      * Skolems are numbered from the same counter as everything else, so the
      * ones made inside fa are those numbered from where it started. When fa
      * unpacked nothing, nothing is scanned.
      */
    private def checkUnpackEscape[A](
        outside: A => List[Type],
        region: Region
    )(fa: Infer[A]): Infer[A] =
      CheckUnpackEscape(fa, outside, region)

    // fail if a skolem made for an unpacked hidden type since start is free in
    // outTypes or the environment's types
    private def unpackEscapes(
        start: Long,
        outTypes: List[Type],
        region: Region
    ): Infer[Unit] =
      for {
        envTpes <- envTypes
        zonked <- (outTypes ::: envTpes).traverse(
          Type.zonkMeta(_)(zonkThroughAll)
        )
        isInner = (v: Type.Var) =>
          v match {
            case Type.Var.Skolem(_, _, existential, id) =>
              existential && (id >= start)
            case _ => false
          }
        escaped = Type.freeTyVars(zonked).filter(isInner).distinct
        _ <- NonEmptyList.fromList(escaped) match {
          case None      => unit
          case Some(nel) =>
            // the first outside type a skolem escapes into
            val into = zonked
              .find(t => Type.freeTyVars(t :: Nil).exists(isInner))
              .getOrElse(Type.TyVar(nel.head))
            fail(Error.ExistentialEscape(nel.map(Type.TyVar(_)), into, region))
        }
      } yield ()

    /** Pack again, around an inferred function body te of type rho, the hidden
      * types the body unpacked since start (newUnpackSkolem) that appear in its
      * type but in none of paramTypes or the environment's types. Each call
      * then returns a value of an existential type hiding the type of that
      * call's value: `def f(x: exists a. (a, a -> Int)): [x]` gets
      * `(exists a. (a, a -> Int)) -> exists b. List[(b, b -> Int)]`. Hidden
      * types that do appear outside are left for checkUnpackEscape.
      */
    private def repackUnpacked[A](
        start: Long,
        paramTypes: List[Type],
        te: TypedExpr.Rho[A],
        rho: Type.Rho
    ): Infer[(TypedExpr.Rho[A], Type.Rho)] =
      GetEnv.flatMap { env =>
        lift(env.unpacks.get).flatMap { unpacks =>
          if (unpacks.last < start) pure((te, rho))
          else
            for {
              zte <- TypedExpr.Rho.zonkMeta(te)(zonk)
              bodyType <- Type.zonkMeta(rho)(zonkThroughAll)
              envTpes <- envTypes
              outside <- (paramTypes ::: envTpes).traverse(
                Type.zonkMeta(_)(zonkThroughAll)
              )
              outsideVars = Type.freeTyVars(outside).toSet
              // only the ones in the body's type, and not a constructor's
              // own type parameter a pattern bound: its binder would have to
              // be at the match
              inner = Type
                .freeTyVars(bodyType :: Nil)
                .collect {
                  case sk @ Type.Var.Skolem(_, _, true, id)
                      if (id >= start) && !outsideVars(sk) &&
                        !unpacks.patternBound(id) =>
                    sk
                }
                .distinct
              res <- NonEmptyList.fromList(inner) match {
                case None      => pure((zte, rho))
                case Some(nel) =>
                  val packed = unskolemizeExists(nel.toList)(zte)
                  pure((packed, packed.getRhoType))
              }
            } yield res
        }
      }

    // TODO: it would be nice to support kind inference on skolem variables
    def newSkolemTyVar(
        tv: Type.Var.Bound,
        kind: Kind,
        existential: Boolean
    ): Infer[Type.Var.Skolem] =
      nextId.map(Type.Var.Skolem(tv.name, kind, existential, _))

    /** See if the meta variable has been set with a Tau type
      */
    def readMeta(m: Type.Meta): Infer[Option[Type.Tau]] =
      lift(m.ref.get)

    /** Set the meta variable to point to a Tau type
      */
    private def writeMeta(m: Type.Meta, v: Type.Tau): Infer[Unit] =
      lift(m.ref.set(Some(v)))

    private def clearMeta(m: Type.Meta): Infer[Unit] =
      lift(m.ref.set(None))

    def checkEscapeSkols[A](
        skols: List[Type.Var.Skolem],
        declared: Type,
        envTpes: Infer[List[Type]],
        a: A,
        onErr: NonEmptyList[Type] => Error
    )(
        fn: (A, NonEmptyList[Type.Var.Skolem]) => A
    ): Infer[A] =
      skols match {
        case Nil            => pure(a)
        case nel @ (h :: t) =>
          // A skolem also escapes into the solution of an existential meta
          // from outside, and through a hidden type unpacked inside its
          // scope from a value whose type has it (freeTyVarsThroughUnpacks):
          // checking `hidden: forall r. exists b. Iso[r, b]` against
          // `forall r. Iso[r, ?b]` solves ?b to a hidden type that can be
          // Box[sk], and one ?b can't be that for every r.
          envTpes
            .flatMap(tail => freeTyVarsThroughUnpacks(declared :: tail))
            .flatMap { escTvs =>
              // if the escaped set is empty, then filter(Set.empty) == Nil
              val badList = if (escTvs.isEmpty) Nil else nel.filter(escTvs)

              NonEmptyList.fromList(badList) match {
                case None =>
                  pure(fn(a, NonEmptyList(h, t)))
                case Some(badTvs) => fail(onErr(badTvs.map(Type.TyVar(_))))
              }
            }
      }

    def inferForAll[A: HasRegion](
        tpes: NonEmptyList[(Type.Var.Bound, Kind)],
        expr: Expr[A]
    ): Infer[TypedExpr[A]] =
      for {
        (skols, t1) <- Expr.skolemizeVars(tpes, expr)(
          newSkolemTyVar(_, _, existential = false)
        )
        sigmaT <- inferSigma(t1)
        z <- zonkTypedExpr(sigmaT)
      } yield unskolemize(skols)(z)

    def unsolvedExistentials(ts: List[Type]): Infer[List[Type.Meta]] =
      Type
        .metaTvs(ts)
        .iterator
        .filter(_.existential)
        .toList
        .traverseFilter { m =>
          readMeta(m).map {
            case None    => Some(m)
            case Some(_) => None
          }
        }
    private val pureNone: Infer[None.type] = pure(None)

    def solvedExistentitals(
        lst: List[Type.Meta]
    ): Infer[SortedMap[Type.Meta, Type.Tau]] =
      lst
        .traverseFilter { m =>
          readMeta(m).flatMap {
            case Some(tau) =>
              // reset this meta
              clearMeta(m).as(Some((m, tau)))
            case None => pureNone
          }
        }
        .map(_.to(SortedMap))

    /** Merge per-branch solutions of an existential meta during `match`
      * checking. If the branches' witnesses unify, m gets that one. Otherwise m
      * gets a fresh existential skolem to represent "some witness": each time
      * the match runs it gives the value of one branch, so m hides the type of
      * whichever branch ran.
      *
      * That is sound only where the match runs once for each value of m's
      * existential. If m's scope contains a function whose body has the match,
      * each call can run another branch, and one hidden type can't stand for
      * all of them: with `exists a. Bool -> (a, a -> Int)` a caller could apply
      * one call's function to another call's value. So the skolem is an unpack
      * skolem, which checkUnpackEscape keeps from leaving such a function body.
      *
      * A witness that names a hidden type a branch unpacked, an unpack skolem
      * made at or after `branchStart`, is local to that branch: the value it
      * was unpacked from exists only there. So it is never m's witness even
      * when every branch agrees on it, and m gets the fresh skolem instead.
      *
      * The result is whether m got the fresh skolem. No branch then has the
      * type the match was checked against, and the match's tree has to pack
      * each one (packBranches).
      */
    def unifyExistential(
        m: Type.Meta,
        values: List[(Type.Tau, Region)],
        branchStart: Long
    ): Infer[Boolean] = {
      def fresh: Infer[Boolean] =
        newUnpackSkolem(
          Type.Var.Bound(s"meta${m.id}"),
          m.kind,
          values.map(_._1)
        )
          .flatMap(sk => writeMeta(m, Type.Tau.tauVar(sk)))
          .as(true)

      val branchLocal = Type.freeTyVars(values.map(_._1)).exists {
        case Type.Var.Skolem(_, _, true, id) => id >= branchStart
        case _                               => false
      }

      values match {
        case Nil                  => pure(false)
        case _ if branchLocal     => fresh
        case (h, hRegion) :: tail =>
          val agree =
            tail.traverse_ { case (t, r) =>
              unifyTau(h, t, hRegion, r, Error.Direction.ExpectRight)
            } *> writeMeta(m, h).as(false)

          agree.recoverWithReset(_ => fresh)
      }
    }

    /** Each branch of a match is checked with the existential metas in lst
      * unsolved, and records what it solved them to. This merges those
      * witnesses for each meta (unifyExistential), and gives the metas that got
      * a new skolem: the ones no one witness was found for.
      */
    def unifyBranchExistentials(
        lst: List[Type.Meta],
        branches: NonEmptyList[(SortedMap[Type.Meta, Type.Tau], Region)],
        branchStart: Long
    ): Infer[List[Type.Meta]] =
      lst.traverseFilter { m =>
        val toUnify = branches.toList.mapFilter { case (s, region) =>
          s.get(m).map((_, region))
        }

        unifyExistential(m, toUnify, branchStart).map(Option.when(_)(m))
      }

    /** A match checked against resT, when no one witness was found for the
      * existential metas `merged` (unifyExistential): each of them is now a new
      * skolem `sk`, which stands for the witness of whichever branch ran.
      * `branches` are the checked branches, each with the witnesses it found.
      *
      * A branch was checked at its own witnesses, so no branch has the type
      * resT at `sk`. Each has resT at its witnesses `ws`, and packs it:
      * `exists ns. resT[ns]` with `ExistsRight(ws, Same)`, where `ns` are
      * binders for the metas of `merged` in resT. The match is then a package
      * of that type, and it is opened where it stands at `resT[sk]`, with the
      * let that ExistentialLets gives a scope:
      *
      * {{{
      * Box(match b:
      *   case True: (1, (x: Int) -> x)
      *   case False: ("a", (_: String) -> 2))
      * }}}
      *
      * checked against `exists c. Box[(c, c -> Int)]` is
      *
      * {{{
      * p = match b:
      *   case True: ((1, x -> x): exists n. (n, n -> Int))      # n := Int
      *   case False: (("a", _ -> 2): exists n. (n, n -> Int))   # n := String
      * (Box(p: (sk, sk -> Int)): exists c. Box[(c, c -> Int)])  # c := sk
      * }}}
      *
      * with `sk` bound in the scope of `p`. This changes only the tree: what
      * type checks was decided when the witnesses were merged.
      *
      * The types of a branch's body are read with its own witnesses in place of
      * `merged` (zonkAt), not written: the metas hold `sk` for everything
      * outside the match. A branch that left one of `merged` unsolved put no
      * constraint on it, so its body has the type for any witness, and it packs
      * a new variable bound around the pack, as packBeforeMovingForalls does
      * for a meta nothing solved.
      *
      * A forall under the pack. Checking against
      * `exists c. Box[forall a. a -> (c, a)]` skolemizes `a`, so the match is
      * checked against `a -> (c, a)`. The term is generalized over `a` inside
      * the pack that names `sk`, and the let that binds `sk` has to be outside
      * that pack, so the match it holds can't have `a` in its type. Such a
      * skolem is one in resT that was made after the oldest of the metas
      * (`under`): ids come from one counter, the pack is around the term its
      * meta was made for, and a skolem is generalized around the term it was
      * made for. So each branch generalizes those before it packs, the package
      * is `exists n. forall a. resT`, and it is opened at `forall a. resT[sk]`
      * and instantiated at the skolem again. A branch can be generalized when
      * no type it can see has one of them: `inScope` are the types of the
      * environment and of the scrutinee, which the types of the pattern's names
      * are made from.
      *
      * An exists under that forall. Checking against
      * `exists c. forall a. exists d. Box[(c, d, a -> d)]` makes a meta for `d`
      * after the skolem for `a`, and a branch's witness for `d` may be a type
      * hidden by a value that only exists for that `a`, which is opened inside
      * the forall. So `d` is packed inside the forall and `c` outside it. In
      * general the metas and the skolems of `under`, from the oldest to the
      * newest, are the prefix of the package's type, from its outermost
      * quantifier to its innermost: a branch packs and generalizes block by
      * block from the innermost out, and the package is opened and instantiated
      * block by block from the outermost in, with a let for each block of
      * metas.
      *
      * `build` makes the match from its branches, and `tag` is the match's.
      *
      * None, so that the match is built as any other, in two cases. A tree
      * built that way does not validate, so each has to be one where the
      * program is rejected anyway. We know of no accepted program that reaches
      * one, and the tests pin a rejected program for each:
      *   - resT has none of `merged`: the meta is in a type of the environment.
      *     Merging it there would be unsound, since one value would be an Int
      *     to one branch and a String to another. Only the parameter of a
      *     lambda inside the meta's scope has such a type (see Type.Meta), the
      *     match is in that lambda's body, and `sk` in the lambda's type fails
      *     its checkUnpackEscape.
      *   - a branch can't be generalized over `under`. Either a type in scope
      *     has one of them, which is again a lambda's parameter with the match
      *     in its body, where `sk` fails the same check. Or a witness has one
      *     that is generalized inside its pack, so it is not chosen once for
      *     every instance of the forall, and checkWitnessesFree fails, which
      *     looks through the witnesses `sk` was made from.
      *
      * A branch's body has to have the type resT at its witnesses for its pack
      * to be a proof. checkRho gives a term the type it was checked against, so
      * it does unless there is a bug here or there, and then this fails with
      * BranchNotAtCheckedType: a match that merged its witnesses is a package
      * or the program is rejected, and is never accepted with a tree that says
      * nothing about the merge.
      */
    private def packBranches[A: HasRegion](
        resT: Type.Rho,
        merged: NonEmptyList[Type.Meta],
        inScope: List[Type],
        branches: NonEmptyList[
          (TypedExpr.Branch[A], SortedMap[Type.Meta, Type.Tau])
        ],
        build: NonEmptyList[TypedExpr.Branch[A]] => Infer[TypedExpr.Rho[A]],
        tag: A
    ): Infer[Option[TypedExpr.Rho[A]]] = {
      import SubtypeProof.Derivation.{ExistsRight, ForallLeft, Same}
      val mergedSet = merged.iterator.to(SortedSet)

      // A block of the package's prefix, with the name each has as a
      // binder: skolems to generalize (Left) or metas to pack (Right).
      type Block = Either[
        NonEmptyList[(Type.Var.Skolem, Type.Var.Bound)],
        NonEmptyList[(Type.Meta, Type.Var.Bound)]
      ]
      // What a branch does for a block: generalize the skolems, or pack
      // at a type with these witnesses.
      type Step =
        Either[NonEmptyList[Type.Var.Skolem], (NonEmptyList[Type], Type)]

      // one branch: its body with its witnesses read in, then generalized
      // and packed block by block from the innermost out. suffix(i) is the
      // package's type from block i on.
      def packBranch(
          prefix: NonEmptyList[Block],
          suffix: Int => Type,
          branch: TypedExpr.Branch[A],
          solutions: SortedMap[Type.Meta, Type.Tau]
      ): Infer[Option[TypedExpr.Branch[A]]] = {
        val read = zonkAt(mergedSet, solutions)
        val packedT = suffix(0)
        (
          TypedExpr.zonkMeta(branch.expr)(read),
          Type.zonkRhoMeta(resT)(read),
          prefix.zipWithIndex.traverse {
            case (Right(ms), i) =>
              // the blocks outside this one are read at this branch's
              // witnesses, and the skolems outside it are still skolems
              (
                ms.traverse { case (m, _) =>
                  Type.zonkMeta(Type.TyMeta(m))(read)
                },
                Type.zonkMeta(suffix(i))(read)
              ).mapN((witnesses, at) => Right((witnesses, at)): Step)
            case (Left(sks), _) => pure(Left(sks.map(_._1)): Step)
          }
        ).flatMapN { (solved, expected, steps) =>
          // the metas this branch left unsolved get a variable of their own
          val named = Type.alignBinders(
            merged.filterNot(solutions.contains),
            solved.allBound ++ Type.freeBoundTyVars(packedT :: Nil) ++ Type
              .tyVarBinders(packedT :: Nil)
          )
          val names = named.iterator
            .map { case (m, b) => (m, Type.Tau.tauVar(b)) }
            .to(SortedMap)
          def name(t: Type): Type =
            if (names.isEmpty) t else Type.zonkMeta[Id](t)(names.get)
          val body =
            if (names.isEmpty) solved
            else TypedExpr.zonkMeta[Id, A](solved)(names.get)
          // a witness is named outside the foralls that are inside its
          // block, so it can't have their variables
          @annotation.tailrec
          def witnessesFree(steps: List[Step]): Boolean =
            steps match {
              case Nil                        => true
              case Left(_) :: inner           => witnessesFree(inner)
              case Right((found, _)) :: inner =>
                val inside = inner.iterator
                  .flatMap(_.left.toOption)
                  .flatMap(_.iterator)
                  .toSet[Type.Var]
                (inside.isEmpty || !Type
                  .freeTyVars(found.toList)
                  .exists(inside)) && witnessesFree(inner)
            }
          val checked = name(expected)
          if (!witnessesFree(steps.toList)) pureNone
          else if (!body.getType.sameAs(checked))
            fail(
              Error.BranchNotAtCheckedType(
                body.getType,
                checked,
                HasRegion.region(branch.expr.tag)
              )
            )
          else {
            val packed = steps.reverse.foldLeft(body: TypedExpr[A]) {
              case (in, Left(sks))          => unskolemize(sks)(in)
              case (in, Right((found, at))) =>
                TypedExpr.Annotation(
                  in,
                  name(at),
                  TypedExpr.SubtypeEvidence(ExistsRight(found.map(name), Same))
                )
            }
            // packedT has none of the new variables, so their binder leaves
            // the branch at that type
            val bound = TypedExpr.quantVars(
              Nil,
              named.map { case (m, b) => (b, m.kind) },
              packed
            )
            pure(
              Some(
                branch.copyNode(branch.pattern, branch.guardNode, bound)(using
                  branch.patternRegion
                )
              )
            )
          }
        }
      }

      // resT with `merged` left in it, which no solution is read for
      Type.zonkRhoMeta(resT)(zonkAt(mergedSet, SortedMap.empty)).flatMap {
        shape =>
          val inShape = Type.metaTvs(shape :: Nil)
          NonEmptyList.fromList(merged.filter(inShape)) match {
            case None       => pureNone
            case Some(used) =>
              val oldest = used.map(_.id).minimum
              val under = Type.freeTyVars(shape :: Nil).collect {
                case sk @ Type.Var.Skolem(_, _, false, id) if id > oldest => sk
              }
              val canGeneralize =
                if (under.isEmpty) pure(true)
                else
                  inScope.traverse(Type.zonkMeta(_)(zonkThroughAll)).map { ts =>
                    !Type.freeTyVars(ts).exists(under.toSet)
                  }

              val inShapeNames =
                Type.freeBoundTyVars(shape :: Nil).toSet ++ Type.tyVarBinders(
                  shape :: Nil
                )
              val binders = Type.alignBinders(used, inShapeNames)
              val foralls = Type.alignBinders(
                under,
                inShapeNames ++ binders.iterator.map(_._2)
              )
              // The prefix of the package's type: the metas and the skolems
              // from the oldest to the newest, which is from the outermost
              // quantifier of the type being checked against to the
              // innermost, in blocks of one kind. The first is of metas.
              val prefix: NonEmptyList[Block] = {
                val newestFirst = binders
                  .map(b => (b._1.id, Right(NonEmptyList.one(b)): Block))
                  .concat(
                    foralls
                      .map(f => (f._1.id, Left(NonEmptyList.one(f)): Block))
                  )
                  .sortBy(_._1)
                  .map(_._2)
                  .reverse
                newestFirst.tail.foldLeft(NonEmptyList.one(newestFirst.head)) {
                  (inner, block) =>
                    (block, inner.head) match {
                      case (Right(ms), Right(more)) =>
                        NonEmptyList(Right(ms.concatNel(more)), inner.tail)
                      case (Left(sks), Left(more)) =>
                        NonEmptyList(Left(sks.concatNel(more)), inner.tail)
                      case _ => block :: inner
                    }
                }
              }
              // The package's type from block i on: the blocks before it are
              // left as the metas and the skolems they are.
              def suffix(i: Int): Type = {
                val later = prefix.toList.drop(i)
                val metaNames = later.iterator
                  .flatMap(_.toOption)
                  .flatMap(_.iterator)
                  .map { case (m, b) => (m, Type.Tau.tauVar(b)) }
                  .to(SortedMap)
                val skolemNames = later.iterator
                  .flatMap(_.left.toOption)
                  .flatMap(_.iterator)
                  .map { case (sk, b) =>
                    (sk: Type.Var) -> (Type.TyVar(b): Type)
                  }
                  .toMap
                Type.quantifyPrefix(
                  later.map {
                    case Right(ms) =>
                      (
                        Type.Quantifier.Existential,
                        ms.map { case (m, b) => (b, m.kind) }
                      )
                    case Left(sks) =>
                      (
                        Type.Quantifier.Universal,
                        sks.map { case (sk, b) => (b, sk.kind) }
                      )
                  },
                  Type.substituteVar(
                    Type.zonkMeta[Id](shape)(metaNames.get),
                    skolemNames
                  )
                )
              }
              // a package of the block `ms` opened at the type `at`
              def open(
                  ms: NonEmptyList[(Type.Meta, Type.Var.Bound)],
                  pack: TypedExpr[A],
                  at: Type
              ): TypedExpr[A] = {
                val name = Identifier.synthetic(s"package${ms.head._1.id}")
                TypedExpr.Let(
                  name,
                  pack,
                  TypedExpr.Local(name, at, tag),
                  RecursionKind.NonRecursive,
                  tag
                )
              }
              def instantiate(
                  sks: NonEmptyList[(Type.Var.Skolem, Type.Var.Bound)]
              ): TypedExpr.SubtypeEvidence =
                TypedExpr.SubtypeEvidence(
                  ForallLeft(sks.map { case (sk, _) => Type.TyVar(sk) }, Same)
                )
              // Undo the prefix from the outside in: open a block of metas
              // with a let, and instantiate a block of foralls at the skolems
              // it was generalized from.
              def opened(pack: TypedExpr.Rho[A]): Infer[TypedExpr.Rho[A]] = {
                val inner =
                  prefix.toList.zipWithIndex.init.foldLeft(pack: TypedExpr[A]) {
                    case (in, (Right(ms), i)) => open(ms, in, suffix(i + 1))
                    case (in, (Left(sks), i)) =>
                      TypedExpr.Annotation(in, suffix(i + 1), instantiate(sks))
                  }
                (prefix.last, resT) match {
                  case (Left(sks), _) =>
                    pure(
                      TypedExpr.Rho.Annotation(inner, resT, instantiate(sks))
                    )
                  case (Right(ms), ex: Type.Exists) =>
                    // The last block and resT's own binders are then one
                    // block, and a let opens the whole block
                    // (ExistentialLets.opening). So resT's own are opened
                    // with it and packed again.
                    unpackExists(ex).map { case (skols, body) =>
                      TypedExpr.Rho.Annotation(
                        open(ms, inner, body),
                        resT,
                        TypedExpr.SubtypeEvidence(
                          ExistsRight(skols.map(Type.TyVar(_)), Same)
                        )
                      )
                    }
                  case (Right(ms), _) =>
                    // the let has the type resT, so nothing is annotated
                    pure(
                      TypedExpr.certifyRho(open(ms, inner, resT), resT, Same)
                    )
                }
              }

              canGeneralize.flatMap {
                case false => pureNone
                case true  =>
                  branches
                    .traverse { case (b, found) =>
                      packBranch(prefix, suffix, b, found)
                    }
                    .map(_.sequence)
                    .flatMap(_.traverse(build(_).flatMap(opened)))
              }
          }
      }
    }

    /** Resolve every solved meta, existential ones too, without writing
      * anything back, as zonkThroughAll does, but with the metas of `held` read
      * from `at` and not from their refs. One that `at` has no type for is left
      * in place.
      *
      * Nothing is written because what `at` gives a meta is not its solution:
      * zonk shortens a chain of metas by writing, which would record a type
      * that holds only where `at` is read.
      */
    private def zonkAt(
        held: SortedSet[Type.Meta],
        at: SortedMap[Type.Meta, Type.Tau]
    ): Type.Meta => Infer[Option[Type.Tau]] = {
      lazy val fn: Type.Meta => Infer[Option[Type.Tau]] = { m =>
        val found = if (held(m)) pure(at.get(m)) else readMeta(m)
        found.flatMap {
          case None      => pureNone
          case Some(sol) => Type.Tau.zonkMeta(sol)(fn).map(Some(_))
        }
      }
      fn
    }

    def maybeSimple[A: HasRegion](
        term: Expr[A]
    ): Option[Infer[TypedExpr[A]]] = {
      import Expr._
      term match {
        case Literal(lit, t) =>
          val tpe = Type.getTypeOf(lit)
          Some(pure(TypedExpr.Literal(lit, tpe, t)))
        case Local(name, tag) =>
          Some(
            lookupVarType((None, name), region(term))
              .map { vSigma =>
                TypedExpr.Local(name, vSigma, tag)
              }
          )
        case Global(pack, name, tag) =>
          Some(
            lookupVarType((Some(pack), name), region(term))
              .map { vSigma =>
                TypedExpr.Global(pack, name, vSigma, tag)
              }
          )
        case Annotation(term, tpe, _) =>
          Some(checkSigma(term, tpe))
        case _ =>
          None
      }
    }

    def validateSubs(
        list: List[(Type.Var.Bound, (Kind, Type))],
        left: Region,
        right: Region,
        knownBoundKinds: Map[Type.Var.Bound, Kind] = Map.empty
    ): Infer[Unit] =
      list.parTraverse_ { case (boundVar, (kind, tpe)) =>
        val tpeInScope =
          if (knownBoundKinds.isEmpty) tpe
          else Type.forAll(knownBoundKinds.toList, tpe)
        kindOf(tpeInScope, right).flatMap { k =>
          if (Kind.leftSubsumesRight(kind, k)) {
            unit
          } else {
            fail(
              Error.KindMismatch(
                Type.TyVar(boundVar),
                kind,
                tpe,
                k,
                left,
                right
              )
            )
          }
        }
      }

    private def functionNameHint[A](
        fn: Expr[A]
    ): Option[(Option[PackageName], Bindable)] =
      fn match {
        case Expr.Local(name, _) =>
          Some((None, name))
        case Expr.Global(pack, name, _) =>
          name match {
            case b: Identifier.Bindable =>
              Some((Some(pack), b))
            case _ =>
              None
          }
        case _ =>
          None
      }

    private def constructorNameHint[A](
        fn: Expr[A]
    ): Option[(Option[PackageName], Constructor)] =
      fn match {
        case Expr.Global(pack, cons: Constructor, _) =>
          Some((Some(pack), cons))
        case _ =>
          None
      }

    private def contextualTypeError(
        site: Error.MismatchSite
    ): Error => Error = {
      case c: Error.ContextualTypeError =>
        c
      case te @ Error.NotUnifiable(_, _, _, _, direction) =>
        Error.ContextualTypeError(site, direction, te)
      case te @ Error.SubsumptionCheckFailure(_, _, _, _, _, direction) =>
        Error.ContextualTypeError(site, direction, te)
      case other =>
        other
    }

    /** True if tpe is written with a forall or an exists at its root. */
    private def hasOuterQuantifiers(tpe: Type): Boolean =
      Type.forallList(tpe).nonEmpty || Type.existList(tpe).nonEmpty

    /** The parameter types of a function of type fnType, applied to arity
      * arguments, and the instantiation that makes its result type tpe exactly
      * (Type.instantiate), if that solves each of its type parameters. This is
      * how checkApplyDom instantiates the function.
      */
    private def instantiateFromResult(
        fnType: Type,
        arity: Int,
        tpe: Type
    ): Option[
      (
          NonEmptyList[Type],
          Type.Instantiation.Solved,
          SubtypeProof.Derivation[Nothing]
      )
    ] =
      fnType match {
        case Type.Fun.SimpleUniversal(univ, inT, outT)
            if !hasOuterQuantifiers(tpe) && (inT.length == arity) =>
          // TODO: we could support frees it seems but
          // it triggers failures in tests now
          Type
            .instantiate(univ.iterator.toMap, outT, Map.empty, tpe, Map.empty)
            .flatMap(Type.Instantiation.Solved.fromInstantiation)
            .flatMap { instantiation =>
              val substitutions = instantiation.subs.iterator.map {
                case (b, (_, t)) =>
                  (b: Type.Var) -> t
              }.toMap
              Option.when(
                instantiation.subs.nonEmpty &&
                  Type.substituteVar(outT, substitutions).sameAs(tpe)
              ) {
                val proof = specializeFunctionProof(
                  fnType,
                  univ.toList.map { case (b, _) => substitutions(b) }
                )
                (inT, instantiation, proof)
              }
            }
        case _ =>
          None
      }

    def checkApplyDom[A: HasRegion](dom: TypedExpr.Domain)(
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        tpe: dom.TypeKind
    ): Infer[Option[dom.ExprKind[A]]] =
      if (hasOuterQuantifiers(tpe)) {
        // This fast-path instantiates universals from the function result (`outT`)
        // against `tpe`, then checks arguments with the solved substitutions.
        // For quantified `tpe`, instantiate can solve to terms mentioning those
        // quantifiers, but this path does not introduce them into argument-checking
        // scope. That can leak unbound vars in kinds (issue #2031). The fallback
        // path (`None`) handles quantifiers by skolemizing before checking args.
        pure(None)
      } else {
        val infOpt = maybeSimple(fn).flatTraverse { inferFnExpr =>
          inferFnExpr.map { fnTe =>
            instantiateFromResult(fnTe.getType, args.length, tpe).map {
              case (inT, instantiation, proof) =>
                (fnTe, inT, instantiation, proof)
            }
          }
        }

        infOpt.flatMap {
          case Some((fnTe, inT, instantiation, proof)) =>
            val regTe = region(tag)
            val validKinds: Infer[Unit] =
              validateSubs(instantiation.subs.toList, region(fn), regTe)
            val instNoKind = instantiation.subs.iterator
              .map { case (k, (_, t)) => (k, t) }
              .toMap[Type.Var, Type]

            val subIn = inT.map(Type.substituteVar(_, instNoKind))
            val fnName = functionNameHint(fn)

            // the instantiation is solved, so we can fully instantiate
            validKinds.parProductR {
              args
                .zip(subIn)
                .zipWithIndex
                .parTraverse { case ((argExpr, argTpe), idx) =>
                  checkSigma(argExpr, argTpe)
                    .mapError { err =>
                      contextualTypeError(
                        Error.MismatchSite.AppArg(
                          fnName,
                          fnTe.getType,
                          argTpe,
                          idx,
                          args.length,
                          region(fn),
                          region(argExpr),
                          regTe
                        )
                      )(err)
                    }
                }
                .map { argsTE =>
                  val fnType = Type.Fun(subIn, tpe)
                  val specialize =
                    provedAnnotation(TypedExpr.Domain.TypeDom)(fnType, proof)
                  Some(dom.App(specialize(fnTe), argsTE, tpe, tag))
                }
            }
          case None => pure(None)
        }
      }

    def checkApply[A: HasRegion](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        tpe: Type,
        tpeRegion: Region
    ): Infer[TypedExpr[A]] =
      GetEnv.flatMap { env =>
        env.forAllAliasExpansion(tpe) match {
          case Some(_) =>
            // tpe is an alias of a ForAll: check against it as the sigma
            // type it stands for, which skolemizes its expansion, rather
            // than solve the function's type parameters to the alias
            checkSigma(Expr.App(fn, args, tag), tpe)
          case None =>
            tpe match {
              case rho: Type.Rho if env.existsAtRoot(rho).isEmpty =>
                // applyViaInst can leave this application to a quick look,
                // which checkApplyRho, here, never reaches. So the quick
                // look is here, with the annotation as the type the result
                // is checked against, and checkApplyRho as its fallback.
                // Each other branch checks the application against a
                // sigma type, which comes to typeCheckRho's App case and
                // its quick look, so its fallback is not the same quick
                // look again in a retry, where it couldn't fall back.
                quickLookOrElse(
                  fn,
                  args,
                  tag,
                  Some(rho),
                  te =>
                    for {
                      co <- subsCheckRho(
                        te.getType,
                        rho,
                        region(tag),
                        tpeRegion,
                        Error.Direction.ExpectRight
                      )
                      z <- zonkTypedExpr(te)
                      checked <- co(z)
                    } yield checked
                )(checkApplyRho(fn, args, tag, rho, tpeRegion))
              case rho: Type.Rho =>
                // checkApplyRho checks against the existential at its root
                // as a sigma type (checkExistsRoot)
                checkApplyRho(fn, args, tag, rho, tpeRegion)
              case notRho =>
                // checkApplyDom has no fast path for a type with a forall
                // at its root
                val inner = Expr.App(fn, args, tag)
                checkSigma(inner, notRho)
            }
        }
      }

    def checkApplyRho[A: HasRegion](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        rho: Type.Rho,
        tpeRegion: Region
    ): Infer[TypedExpr.Rho[A]] =
      GetEnv.flatMap { env =>
        env.existsAtRoot(rho) match {
          case Some(ex) =>
            checkExistsRoot(Expr.App(fn, args, tag), ex, rho)
          case None =>
            checkApplyDom(TypedExpr.Domain.RhoDom)(fn, args, tag, rho)
              .flatMap {
                case Some(res) => pure(res)
                case None      =>
                  // rho need not be in weak prenex form, since checkApply
                  // passes an annotation it does not skolemize: this Check
                  // can go to applyRhoExpect but not to typeCheckRho
                  applyRhoExpect(fn, args, tag, Expected.Check(rho, tpeRegion))
              }
        }
      }

    /** Type an application whose function and arguments are all simple
      * (maybeSimple) by matching the function's parameter types against the
      * argument types exactly (Type.instantiate), and trust the instantiation
      * that gives: the arguments are not checked against it. An argument with a
      * forall at its root is matched by its body, and the application is
      * generalized over the forall's binders (TypedExpr.liftQuantification).
      *
      * In the terms of Quick Look (Serrano, Hage, Peyton Jones and Vytiniotis,
      * "A Quick Look at Impredicativity", ICFP 2020,
      * https://doi.org/10.1145/3408971; see quickLookApply), this is the case
      * where the guesses come from every place of every parameter type, a bare
      * type parameter included, they determine every type parameter, and each
      * argument's type is exactly its instantiated parameter type. Checking the
      * arguments would then only confirm the match, so this skips it. For the
      * same reason it can commit to a forall that only bounds a type parameter
      * from below, as t := forall a. a -> a in first(ids), which quickLookApply
      * won't: no other argument is left for that type to be too small for.
      *
      * The cost of skipping the check is that soundness rests on the matcher,
      * where #2558 found four holes. An exact match also needs every argument
      * to be simple and every type to match as written, and it can't unpack an
      * argument's existential, so an argument with one at its root turns it
      * off. quickLookApply, which runs next, covers those cases by checking. It
      * could cover this one too, with Type.instantiate as one more source of
      * guesses, at the cost of checking the arguments.
      *
      * When a quick look at the arguments would commit, this declines before it
      * checks anything, and leaves the application to the quick look, which
      * commits then too (see quickLookPlan), or to checkApplyDom when that
      * makes the same guesses (see quickLookOrElse), and either checks each
      * argument once. Otherwise an annotated argument would be checked here,
      * dropped when the match fails, and checked again. An annotated
      * application is also looked at here twice, from its annotation and again
      * from checkApply, so a nest of them, as in use(ie, (use(ie, (p: E)): E)),
      * would take time exponential in its depth. With every argument simple, as
      * the match needs, a quick look at depth 0 reads the same types as one at
      * any depth.
      */
    def applyViaInst[A: HasRegion](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A
    ): Infer[Option[TypedExpr[A]]] =
      GetEnv.flatMap { env =>
        if (quickLookPlan(env, fn, args, None, 0).exists(_.solved.nonEmpty))
          pureNone
        else applyByExactMatch(fn, args, tag)
      }

    /** The exact match of applyViaInst. */
    private def applyByExactMatch[A: HasRegion](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A
    ): Infer[Option[TypedExpr[A]]] =
      (maybeSimple(fn), args.traverse(maybeSimple(_))).mapN { (infFn, infArgs) =>
        infFn.flatMap { fnTe =>
          fnTe.getType match {
            case Type.Fun.SimpleUniversal(us, fnArgTypes, resT)
                if fnArgTypes.length == args.length =>
              (infArgs.sequence, GetEnv).tupled
                .flatMap { case (appliedArgsTE, env) =>
                  val appliedArgTypes0 = appliedArgsTE.map(_.getType)
                  // we can lift any quantification of the args
                  // outside of the function application
                  // We have to lift *before* substitution
                  val noshadows =
                    Type
                      .freeBoundTyVars(resT :: appliedArgTypes0.toList)
                      .toSet ++
                      us.iterator.map(_._1)
                  val (optQ, appliedArgs) =
                    TypedExpr.liftQuantification(appliedArgsTE, noshadows)

                  val appliedArgTypes = appliedArgs.map(_.getType)
                  // An argument's existential is chosen by whoever made the
                  // value, not by this application: matching `exists a. a`
                  // against the parameter type `Int` must not solve `a := Int`.
                  // This path has no way to unpack an argument, so leave
                  // those to the quick look or the general path, which
                  // check them. An alias is transparent, so an argument
                  // whose type is an alias of an existential is one too.
                  val argHasExists =
                    appliedArgTypes.exists { t =>
                      Type.existList(env.normalizeAliasHead(t)).nonEmpty
                    }

                  val instEnv =
                    optQ.fold(Map.empty[Type.Var.Bound, Kind])(
                      _.vars.toList.toMap
                    )
                  val instOpt =
                    if (argHasExists) None
                    else
                      Type
                        .instantiate(
                          // `us` are function-side binders, so function domain types are
                          // the left side (`from`) and applied args are the right side (`to`).
                          us.toList.toMap,
                          Type.Tuple(fnArgTypes.toList),
                          Map.empty,
                          Type.Tuple(appliedArgTypes.toList),
                          instEnv
                        )
                        .flatMap(Type.Instantiation.Solved.fromInstantiation)

                  instOpt match {
                    case None =>
                      // Either we can't instantiate, or instantiate leaves
                      // residual frees. Conservative fallback:
                      // we defer to the general apply inference path
                      // (`pureNone` here).
                      //
                      // We could extend this to lift compatible residual frees
                      // into quantification and continue, but we currently do
                      // not have a concrete program where doing so changes the
                      // accepted/rejected result.
                      pureNone
                    case Some(instantiation) =>
                      val subMap =
                        instantiation.subs.view
                          .mapValues(_._2)
                          .toMap[Type.Var, Type]
                      val fnType1 =
                        Type.substituteVar(Type.Fun(fnArgTypes, resT), subMap)
                      val resType = Type.substituteVar(resT, subMap)
                      val proof = specializeFunctionProof(
                        fnTe.getType,
                        us.toList.map { case (b, _) => subMap(b) }
                      )
                      val specialize = provedAnnotation(
                        TypedExpr.Domain.TypeDom
                      )(fnType1, proof)
                      val resTe = TypedExpr.App(
                        specialize(fnTe),
                        appliedArgs,
                        resType,
                        tag
                      )

                      val maybeQuant = optQ match {
                        case Some(q) => TypedExpr.Generic(q, resTe)
                        case None    => resTe
                      }

                      // instantiate matches shapes only: each solution must
                      // also have the kind its type parameter declares
                      validateSubs(
                        instantiation.subs.toList,
                        region(fn),
                        region(tag),
                        instEnv
                      ).as(Some(maybeQuant))
                  }
                }
            case _ =>
              pureNone
          }
        }
      }.flatSequence

    /** A guess a quick look makes for a type parameter of a function, from one
      * place where it occurs in the function's type (see quickLookApply).
      *
      * tpe is the type at the same place in the type of the argument, or in the
      * type the result is checked against. variance is that of the place in the
      * constraint the argument or result puts on the parameter: the argument's
      * type is a subtype of its parameter type, and the result type is a
      * subtype of the expected type. So a Covariant guess is a lower bound, as
      * List[t] against an argument of type List[S] allows any supertype of S, a
      * Contravariant guess is an upper bound, and an Invariant one is the only
      * choice.
      */
    final private case class QuickLookGuess(
        param: Type.Var.Bound,
        tpe: Type,
        variance: Variance
    )

    /** What a quick look at an application finds: the type parameters of the
      * function, its argument and result types, and the guesses for its type
      * parameters worth committing to.
      */
    final private case class QuickLookPlan(
        params: List[(Type.Var.Bound, Kind)],
        argTypes: NonEmptyList[Type],
        result: Type,
        solved: SortedMap[Type.Var.Bound, (Kind, Type)]
    )

    /** How deep a quick look goes into nested applications and lambdas. Each of
      * them is looked at by at most this many of the applications and lambdas
      * around it, so a long list literal, a chain of NonEmptyList applications,
      * costs linear time, and the recursion stays shallow.
      */
    private val quickLookDepth = 8

    /** The guesses for the type parameters params where they occur in
      * paramType, read off the type at the same place in tpe (see
      * QuickLookGuess). variance is that of paramType's place.
      *
      * The alias at the head of each side is expanded at each step. The walk
      * stops at a quantifier on either side, so a guess never names one of its
      * binders, and where the two sides differ, which the check then reports. A
      * place under a phantom type argument tells nothing, and neither does a
      * type with a meta: unification solves the parameter as it does in the
      * general path.
      *
      * The walk also stops at a place of paramType with no type parameter,
      * which gives no guess. Expanding the alias at the head of each side at
      * each step could take time exponential in their sizes there: with
      * `type P2[a] = (a, a)`, `type P4[a] = P2[P2[a]]`, and so on, `P64[Int]`
      * has 2^32 leaves.
      */
    private def quickLookGuesses(
        env: Env,
        params: Set[Type.Var.Bound],
        paramType: Type,
        tpe: Type,
        variance: Variance
    ): List[QuickLookGuess] =
      paramType match {
        case Type.TyVar(b: Type.Var.Bound) if params(b) =>
          if (Type.metaTvs(tpe :: Nil).isEmpty)
            QuickLookGuess(b, tpe, variance) :: Nil
          else Nil
        case _ if !Type.freeBoundTyVars(paramType :: Nil).exists(params) =>
          Nil
        case _ =>
          (
            Type.unapplyAll(env.normalizeAliasHead(paramType)),
            Type.unapplyAll(env.normalizeAliasHead(tpe))
          ) match {
            case ((pc @ Type.TyConst(c), pArgs), (Type.TyConst(c1), tArgs))
                if (c == c1) && pArgs.nonEmpty &&
                  (pArgs.lengthCompare(tArgs) == 0) =>
              env
                .getKindOpt(pc)
                .toList
                .flatMap(_.toArgs)
                .iterator
                .zip(pArgs.iterator.zip(tArgs.iterator))
                .flatMap { case (Kind.Arg(argVariance, _), (p1, t1)) =>
                  val v1 = variance * argVariance
                  if (v1 == Variance.Phantom) Nil
                  else quickLookGuesses(env, params, p1, t1, v1)
                }
                .toList
            case _ =>
              Nil
          }
      }

    /** The type a quick look reads off term without checking it: the type of a
      * literal or a name, the type an annotation gives, the type an application
      * is guessed to have, or that of a lambda whose parameters are all
      * annotated, looking at most depth applications and lambdas deep.
      */
    private def quickLookType[A](
        env: Env,
        term: Expr[A],
        depth: Int
    ): Option[Type] =
      term match {
        case Expr.Literal(lit, _)       => Some(Type.getTypeOf(lit))
        case Expr.Local(name, _)        => env.vars.get((None, name))
        case Expr.Global(pack, name, _) => env.vars.get((Some(pack), name))
        case Expr.Annotation(_, tpe, _) => Some(tpe)
        case Expr.App(fn, args, _) if depth > 0 =>
          // the result type with the guesses substituted, if they leave no
          // type parameter in it
          quickLookPlan(env, fn, args, None, depth - 1).flatMap { plan =>
            val subMap = plan.solved.iterator
              .map { case (b, (_, t)) => (b, t) }
              .toMap[Type.Var, Type]
            val res = Type.substituteVar(plan.result, subMap)
            val unsolved =
              plan.params.iterator
                .map(_._1)
                .filterNot(plan.solved.contains)
                .toSet
            if (Type.freeBoundTyVars(res :: Nil).exists(unsolved)) None
            else Some(res)
          }
        case Expr.Lambda(args, body, _) if depth > 0 =>
          // the parameter types, to the type of the body with the
          // parameters in scope
          for {
            params <- args.traverse { case (name, tpeOpt) =>
              tpeOpt.map { tpe =>
                val n: Name = (None, name)
                (n, tpe)
              }
            }
            res <- quickLookType(env.addVars(params), body, depth - 1)
          } yield Type.Fun(params.map(_._2), res)
        case _ => None
      }

    /** True if gs, guesses for one variable that agree up to aliases, are worth
      * committing to without an exists in them: a meta can't hold one of them
      * (Env.metaCanHold), and they are not all lower bounds, or one is a lower
      * bound with a type no meta can hold at an invariant place and no
      * quantifier elsewhere (Env.polytypeOnlyAtInvariantPlaces). Solving the
      * variable as a meta can fail then, where the quick look's check does not
      * (see quickLookPlan).
      */
    private def worthCommitting(env: Env, gs: List[QuickLookGuess]): Boolean =
      gs.exists(g => !env.metaCanHold(g.tpe)) &&
        gs.exists { g =>
          (g.variance != Variance.Covariant) ||
          env.polytypeOnlyAtInvariantPlaces(g.tpe)
        }

    /** Look at an application of fn, which a quick look reads the type of
      * (quickLookType), to args, whose result is checked against expected, if
      * that is known (see quickLookApply).
      *
      * A guess is worth committing to when the guesses for its type parameter
      * agree, up to aliases, and the guess has an exists, or a meta can't hold
      * one of them (Env.metaCanHold) and they are not all lower bounds
      * (worthCommitting). The general path would solve the parameter as a meta,
      * and fail where such a guess is the only choice, as Wrap is for f in
      * InvF[f] against InvF[Wrap], with `type Wrap[a] = forall b. b -> a`. That
      * includes a guess that names a quantifier only in an argument an alias
      * drops: with `type Const[a] = Int`, a meta can't hold List[Const[Poly]],
      * though it is List[Int]. A lower bound with a forall can be too small for
      * the other arguments: in cons(inc, ids), with inc: Int -> Int and ids:
      * List[forall a. a -> a], committing to t := forall a. a -> a would reject
      * inc, and the general path finds t := Int -> Int. But a lower bound with
      * a type no meta can hold at an invariant place, as Inv[Int -> Poly] has,
      * has no supertype a meta can hold, so the general path finds no solution,
      * and the guess is worth it, if it has no quantifier elsewhere, which
      * would make the check take longer (see
      * Env.polytypeOnlyAtInvariantPlaces). A lower bound with an exists is
      * fine, since packing makes the exists a supertype of each of its
      * instances.
      *
      * The guesses come from three sources, in order: places under a type
      * constructor in the parameter types, the arguments of bare type
      * parameters, and expected. The first source with a guess for a type
      * parameter decides it, and a guess from a later one only counts when it
      * agrees, and otherwise is dropped, since its argument, or the result, is
      * checked against the guess anyway. With es: List[exists a. (a, a ->
      * Int)], (first(es): Option[exists a. a]) commits to t := exists a. (a, a
      * -> Int). So a guess from a bare type parameter never stops a commit the
      * other arguments make, and a quick look that commits from the arguments
      * alone commits with expected too, which applyViaInst relies on.
      */
    private def quickLookPlan[A](
        env: Env,
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        expected: Option[Type],
        depth: Int
    ): Option[QuickLookPlan] =
      quickLookType(env, fn, 0)
        .flatMap {
          case Type.Fun.SimpleUniversal(us, argTypes, result) =>
            Some((us.toList, argTypes, result))
          case Type.Fun(argTypes, result) =>
            Some((Nil, argTypes, result))
          case _ =>
            None
        }
        .collect {
          case (params, argTypes, result) if argTypes.length == args.length =>
            val paramSet = params.iterator.map(_._1).toSet
            val (bareArgs, otherArgs) =
              argTypes.toList.zip(args.toList).partition {
                case (Type.TyVar(b: Type.Var.Bound), _) => paramSet(b)
                case _                                  => false
              }
            val fromArgs =
              otherArgs.flatMap {
                // a parameter type without a type parameter gives no guess,
                // so we don't look at its argument, which can be a nest of
                // applications, as a chain of Int additions is
                case (argType, _)
                    if !Type.freeBoundTyVars(argType :: Nil).exists(paramSet) =>
                  Nil
                case (argType, arg) =>
                  quickLookType(env, arg, depth).fold(Nil) { tpe =>
                    quickLookGuesses(env, paramSet, argType, tpe, Variance.co)
                  }
              }
            // A bare type parameter is better served by the general path,
            // which unpacks an existential argument and packs the result
            // again, and instantiates a forall: single(e) gets
            // exists a. List[(a, a -> Int)], not List[exists a. ...], and
            // single(id) gets forall a. List[a -> a]. But where the
            // argument's type has a type no meta can hold at an invariant
            // place, the general path fails, so that type is a guess, if it
            // has no quantifier elsewhere (see
            // Env.polytypeOnlyAtInvariantPlaces): [ip], for
            // ip: Inv[Int -> Poly], is NonEmptyList(ip, []), which gets
            // List[Inv[Int -> Poly]].
            //
            // Only a type read exactly, a literal's, a name's or an
            // annotation's (depth 0), is a guess here. The type a quick look
            // gives an application is a guess itself, and the context can
            // need another typing of it, which the general path finds: with
            // g(f: t -> Int, x: t) -> Inv[t], h: (Poly -> Int) -> Int and
            // y: (Int -> Int) -> Int, g(h, y) is an Inv[Poly -> Int] or an
            // Inv[(Int -> Int) -> Int], and
            // (main: List[Inv[(Int -> Int) -> Int]]) = [g(h, y)] needs the
            // second.
            val fromBare =
              bareArgs.flatMap { case (argType, arg) =>
                quickLookType(env, arg, 0)
                  .filter(env.polytypeOnlyAtInvariantPlaces)
                  .fold(Nil) { tpe =>
                    quickLookGuesses(env, paramSet, argType, tpe, Variance.co)
                  }
              }
            // the result type is a subtype of expected, so it starts
            // contravariant
            val fromResult =
              expected.fold(Nil) { exp =>
                quickLookGuesses(env, paramSet, result, exp, Variance.contra)
              }
            val committed =
              params.flatMap { case (b, k) =>
                // the first source with a guess decides (see above)
                List(fromArgs, fromBare, fromResult)
                  .map(_.filter(_.param === b))
                  .filter(_.nonEmpty) match {
                  case (primary @ (g :: rest)) :: later =>
                    // Expanding every alias can take time exponential in
                    // the size of a type, so only guesses spelled
                    // differently are expanded to compare them, and only a
                    // guess that names an exists to see if it has one: it
                    // may only be in an argument an alias drops, as in
                    // Const[Hidden], which is Int.
                    lazy val norm = env.normalizeAliasesDeep(g.tpe)
                    def agrees(g1: QuickLookGuess): Boolean =
                      g1.tpe.sameAs(g.tpe) ||
                        env.normalizeAliasesDeep(g1.tpe).sameAs(norm)
                    val gs = primary ::: later.flatten.filter(agrees)
                    val worthIt =
                      (env.namesExists(g.tpe) && Type.hasExists(norm)) ||
                        worthCommitting(env, gs)
                    if (rest.forall(agrees) && worthIt) (b, (k, g.tpe)) :: Nil
                    else Nil
                  case _ =>
                    Nil
                }
              }

            QuickLookPlan(
              params,
              argTypes,
              result,
              SortedMap.from(committed)(using
                Type.Var.Bound.orderBound.toOrdering
              )
            )
        }

    /** True if checkApplyDom, checking the application of fn to arity arguments
      * against rho, would solve the type parameters to plan's guesses: plan
      * guesses each of them, and matching the result type with rho exactly
      * (instantiateFromResult) gives the same types. It then checks each
      * argument against the same type as the quick look. fn must be a name,
      * whose type checkApplyDom reads as the quick look does.
      */
    private def sameAsResultMatch[A](
        env: Env,
        fn: Expr[A],
        arity: Int,
        plan: QuickLookPlan,
        rho: Type
    ): Boolean =
      fn match {
        case Expr.Local(_, _) | Expr.Global(_, _, _)
            if plan.solved.size == plan.params.length =>
          quickLookType(env, fn, 0)
            .flatMap(instantiateFromResult(_, arity, rho))
            .exists { case (_, inst, _) =>
              plan.solved.forall { case (b, (_, guess)) =>
                inst.subs.get(b).exists { case (_, t) => t.sameAs(guess) }
              }
            }
        case _ =>
          false
      }

    /** Check an application by a quick look, as in Serrano, Hage, Peyton Jones
      * and Vytiniotis, "A Quick Look at Impredicativity", ICFP 2020
      * (https://doi.org/10.1145/3408971, also at
      * https://www.microsoft.com/en-us/research/publication/a-quick-look-at-impredicativity/):
      * guess the function's type parameters from the types of the arguments and
      * the type the result is checked against, then check each argument against
      * its parameter type with the guesses substituted. #2575 describes how
      * this adapts the paper to Bosatsu, whose type constructors have variances
      * and whose types can have existentials.
      *
      * applyViaInst runs first and covers the case where the argument types
      * match the parameter types exactly, which needs no check (see there).
      *
      * This is how an application instantiates a type parameter to a type with
      * a forall or an exists when applyViaInst can't match its type exactly: a
      * meta only holds a tau. So with es: List[exists a. (a, a -> Int)],
      * cons(p, es) gives t := exists a. (a, a -> Int), and checking p against
      * that packs it.
      *
      * Only guesses that name a quantifier are worth it (see quickLookPlan),
      * and they come from places under a type constructor in a parameter type,
      * which say what the type parameter is, or from the argument of a bare
      * type parameter, when no type a meta can hold is a supertype of its type.
      * The guesses are all made before anything is checked, so what is left is
      * solved through metas, which hold taus, whose subsumption is equality.
      * That keeps the answer independent of the order of the arguments: use(ie,
      * p) and use2(p, ie), with the two parameters swapped, check the same way.
      *
      * The checker decides, so a guess only picks an instantiation, and a wrong
      * one makes the check fail. A guess is a part of an argument's type
      * reached without passing a binder, so it is well scoped, and validateSubs
      * checks its kind.
      *
      * This gives None, without changing any state, when there is nothing worth
      * committing to, or when checkApplyDom would commit to the same guesses
      * (see quickLookOrElse), and otherwise the checked application, failing if
      * the check fails.
      */
    def quickLookApply[A: HasRegion](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        expected: Option[Type]
    ): Infer[Option[TypedExpr[A]]] =
      maybeSimple(fn) match {
        case None          => pureNone
        case Some(inferFn) =>
          GetEnv.flatMap { env =>
            quickLookPlan(env, fn, args, expected, quickLookDepth)
              .filter { plan =>
                plan.solved.nonEmpty &&
                !expected.exists { rho =>
                  sameAsResultMatch(env, fn, args.length, plan, rho)
                }
              }
              .traverse { plan =>
                inferFn.flatMap(checkQuickLook(_, fn, args, tag, plan))
              }
          }
      }

    /** Check an application by a quick look (quickLookApply) and coerce it with
      * coerce, or run general when there is nothing to commit to.
      *
      * When the check fails, the guesses may be wrong where the general path's
      * are right: an upper bound with an exists can be too big for another
      * argument, which needs one of its instances. So we undo the check and run
      * general. That checks the arguments again, so with a fallback at each
      * level, a nest of applications whose checks fail would take time that
      * doubles with each level. So a quick look can only fall back outside any
      * retry (see RetryScope), which makes the time at most quadratic in the
      * depth of the nest. The cost is that in a retry, an application whose
      * guess is wrong where the general path's would be right is rejected. The
      * one exception is the retry of a term (RetryScope.remembersTerms), which
      * checks again every application inside that term: one of them falls back
      * there too, unless it has done so in such a retry before and the general
      * path failed (Env.retries). That second try is in a scope where no quick
      * look falls back, so it is one more pass over the arguments. Where the
      * general path fails it is made once over all the retries around the
      * application, and where it succeeds the application is checked twice in
      * each of them and no more: a nest of applications that each need the
      * general path fails inside the first one's.
      *
      * Only a quick look that committed can fail: when there is nothing to
      * commit to, quickLookApply gives None and general runs once, outside that
      * recovery.
      *
      * An application that fails all of that over a hidden type is tried again
      * with its type parameters at their bounds (applyAtBounds, retryTerm).
      * That recovery is around general as well, so it is only set up where the
      * function has a type parameter that can be put at a bound
      * (boundableApplication): not for a constructor, whose type parameters are
      * all in its result, and so not for a list literal. It is set up for a
      * function like `map_List` or `foldl_List`, which has a type parameter
      * that is not in its result, so a nest of those keeps a state at each
      * level. Such a nest is as deep as the source is written, where a list
      * literal is as deep as it is long.
      *
      * When expected is known, general is checkApplyRho against it, whose fast
      * path (checkApplyDom) matches the function's result type with expected
      * exactly. When that solves each type parameter to the quick look's guess
      * (sameAsResultMatch), the two check the arguments against the same types,
      * so the fallback would repeat the checks that failed, in a retry, where
      * they can only fail again. So quickLookApply gives None then too, and
      * general runs once. Each level of a list literal checked against a list
      * type is such an application. Otherwise a failing item near the end of
      * [ip, ..., ip, "s"], checked against List[Inv[Int -> Poly]], would make
      * each level check the rest of the list again. Even a list that checks
      * would nest a recovery at each level, whose state each read of a ref can
      * walk down (RefSpace.State.Fork), which also takes time quadratic in its
      * length.
      */
    private def quickLookOrElse[A: HasRegion, B](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        expected: Option[Type],
        coerce: TypedExpr[A] => Infer[B]
    )(general: => Infer[B]): Infer[B] =
      GetEnv.flatMap { env =>
        val viaQuickLook: Infer[Option[B]] =
          quickLookApply(fn, args, tag, expected).flatMap(_.traverse(coerce))
        // built only where a quick look has failed
        def viaGeneral: Infer[Option[B]] =
          InRetry(RetryScope.QuickLookFallback, general).map(Some(_))
        val orFallBack: Infer[Option[B]] =
          if (env.retryScope == RetryScope.Outside)
            viaQuickLook.recoverWithReset(_ => viaGeneral)
          else if (env.retryScope.remembersTerms) {
            val site = env.siteOf(RetrySite.Kind.QuickLook, region(tag))
            lift(env.retries.get).flatMap { seen =>
              if (seen.contains(site)) viaQuickLook
              else
                viaQuickLook.recoverWithReset { _ =>
                  viaGeneral.recoverWithReset { err =>
                    // undone first, so this is written where the checks
                    // after this one find it
                    lift(
                      env.retries
                        .update(s => (s.updated(site, RetryOutcome.Failed), ()))
                    ) *> fail(err)
                  }
                }
            }
          } else viaQuickLook

        val checked = orFallBack.flatMap {
          case Some(res) => pure(res)
          case None      => general
        }
        if (env.retryScope.retriesTerms) {
          boundableApplication(env, fn, args) match {
            case Some(application) =>
              retryTerm(
                env.siteOf(RetrySite.Kind.Application, region(tag)),
                checked
              ) {
                applyAtBounds(env, application, tag, coerce).map {
                  case (which, check) =>
                    (
                      RetryAttempt.AtBounds(which),
                      InRetry(RetryScope.AtBounds, check)
                    )
                }
              }
            case None => checked
          }
        } else checked
      }

    /** A simple function application with a type parameter of kind `*` that
      * does not appear in the result. Keep the information found by the cheap
      * check so the retry can use it directly.
      */
    final private case class BoundableApplication[A](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        inferFn: Infer[TypedExpr[A]],
        params: NonEmptyList[(Type.Var.Bound, Kind)],
        argTypes: NonEmptyList[Type],
        result: Type,
        inResult: Set[Type.Var.Bound]
    )

    private def boundableApplication[A: HasRegion](
        env: Env,
        fn: Expr[A],
        args: NonEmptyList[Expr[A]]
    ): Option[BoundableApplication[A]] =
      // A depth-zero lookup reads the expression or the immutable environment.
      // Build the inference computation only once we know a retry can use it.
      quickLookType(env, fn, 0) match {
        case Some(Type.Fun.SimpleUniversal(params, argTypes, result))
            if argTypes.length == args.length =>
          val inResult = Type.freeBoundTyVars(result :: Nil).toSet
          if (params.exists { case (b, kind) => kind.isType && !inResult(b) })
            maybeSimple(fn).map { inferFn =>
              BoundableApplication(
                fn,
                args,
                inferFn,
                params,
                argTypes,
                result,
                inResult
              )
            }
          else None
        case _ => None
      }

    /** The application of `fn` to `args` with the type parameters of `fn` at
      * their bounds, once for each way to put them there: what to try when the
      * application has failed every other way over hidden types (retryTerm).
      * There is none when no type parameter can be put at a bound. `tag` is the
      * tag of the application, and `coerce` what is done with the typed
      * application, as for quickLookOrElse.
      *
      * The other ways solve for a type parameter with a meta, which holds one
      * type with no quantifier, or guess it from a part of an argument's type
      * that is under no binder. Neither finds an instance for an argument that
      * hides a type of its own in each of several places: with
      * `total: forall a. List[List[a]] -> Int` and
      * `ps: List[exists b. List[b]]`, no one type is what every item of ps
      * hides, but `total(ps)` checks with `a := exists x. x`, since each item
      * is a `List[exists x. x]` (issue 2586).
      *
      * Instantiating a type parameter is sound at any type of its kind, and the
      * arguments are then checked against the parameter types as they are for
      * any instance (checkQuickLook), so this only chooses what to try, by how
      * the parameter occurs in the function's type: the bounds that make the
      * function's type the least of its instances (see orAtBounds in
      * deriveSubtype, which is this rule for a subtype judgment).
      *
      * Two limits keep this from accepting what should be an error. It is tried
      * only where the application failed over hidden types (retryTerm), so
      * `same(1, "x")` is still a mismatch. And a type parameter that occurs in
      * the result is never put at a bound, so no application is given a type
      * nobody wrote: with `cons: forall a. (a, List[a]) -> List[a]` and two
      * values `p` and `q` that each hide a type, `cons(p, [q])` would check as
      * a `List[exists x. x]`, and is rejected as it was.
      *
      * retryTerm says what a nest of applications that fail this way costs, and
      * how one that needs a bound is accepted in an argument of another that
      * does.
      */
    private def applyAtBounds[A: HasRegion, B](
        env: Env,
        application: BoundableApplication[A],
        tag: A,
        coerce: TypedExpr[A] => Infer[B]
    ): List[(BoundChoice, Infer[B])] = {
      val BoundableApplication(
        fn,
        args,
        inferFn,
        params,
        argTypes,
        result,
        inResult
      ) = application
      val kindOf: Type => Option[Kind] = env.getKindOpt(_)
      type Bounds = List[(Type.Var.Bound, (Kind, Type))]
      val solved: List[(BoundChoice, Bounds)] =
        boundChoices(params, Type.Fun(argTypes, result), kindOf, least = true)
          .map { case (which, choice) =>
            (
              which,
              params.iterator
                .zip(choice.iterator)
                .collect {
                  case ((b, kind), Some(w)) if !inResult(b) => (b, (kind, w))
                }
                .toList
            )
          }
          .filter { case (_, bounds) => bounds.nonEmpty }
      // leaving out the parameters of the result can make two tries the
      // same one, which then keeps the name of the first
      val distinct = solved
        .foldLeft(List.empty[(BoundChoice, Bounds)]) { (acc, next) =>
          val seen = acc.exists { case (_, prev) =>
            prev.corresponds(next._2) { case ((b1, (_, w1)), (b2, (_, w2))) =>
              (b1 === b2) && w1.sameAs(w2)
            }
          }
          if (seen) acc else next :: acc
        }
        .reverse
      distinct.map { case (which, bounds) =>
        val plan = QuickLookPlan(
          params.toList,
          argTypes,
          result,
          SortedMap.from(bounds)(using Type.Var.Bound.orderBound.toOrdering)
        )
        (
          which,
          inferFn
            .flatMap(checkQuickLook(_, fn, args, tag, plan))
            .flatMap(coerce)
        )
      }
    }

    private def checkQuickLook[A: HasRegion](
        fnTe: TypedExpr[A],
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        plan: QuickLookPlan
    ): Infer[TypedExpr[A]] = {
      val regTe = region(tag)
      val fnName = functionNameHint(fn)
      val validKinds: Infer[Unit] =
        validateSubs(plan.solved.toList, region(fn), regTe)
      // the type parameters with no guess become metas
      val unsolvedMetas: Infer[List[(Type.Var, Type)]] =
        plan.params
          .filterNot { case (b, _) => plan.solved.contains(b) }
          .traverse { case (b, k) => newMetaType(k).map(m => (b, m)) }

      for {
        metas <- unsolvedMetas
        subMap = plan.solved.iterator.map { case (b, (_, t)) =>
          (b: Type.Var, t)
        }.toMap ++ metas
        argTypes = plan.argTypes.map(Type.substituteVar(_, subMap))
        resT = Type.substituteVar(plan.result, subMap)
        argsTE <- validKinds.parProductR {
          args.zip(argTypes).zipWithIndex.parTraverse {
            case ((argExpr, argTpe), idx) =>
              checkSigma(argExpr, argTpe)
                .mapError { err =>
                  contextualTypeError(
                    Error.MismatchSite.AppArg(
                      fnName,
                      fnTe.getType,
                      argTpe,
                      idx,
                      args.length,
                      region(fn),
                      region(argExpr),
                      regTe
                    )
                  )(err)
                }
          }
        }
      } yield {
        val proof = specializeFunctionProof(
          fnTe.getType,
          plan.params.map { case (b, _) => subMap(b) }
        )
        val specialize = provedAnnotation(TypedExpr.Domain.TypeDom)(
          Type.Fun(argTypes, resT),
          proof
        )
        TypedExpr.App(specialize(fnTe), argsTE, resT, tag)
      }
    }

    /** Infer fn, check args against its argument types, and coerce the
      * application, whose type is the result type of fn, into expect.
      *
      * This only uses expect.instSigma, so check mode need not hold a rho in
      * weak prenex form: checkApply checks against an annotation it does not
      * skolemize, whose function result can still have a forall, which
      * subsumption handles, including transparent aliases.
      */
    def applyRhoExpect[R[_], A: HasRegion](
        fn: Expr[A],
        args: NonEmptyList[Expr[A]],
        tag: A,
        expect: Expected[R]
    ): Infer[R[A]] =
      for {
        (typedFn, fnTRho) <- inferRho(fn)
        argsRegion = args.reduceMap(region[Expr[A]](_))
        (argT, resT) <- unifyFnRho(
          args.length,
          fnTRho,
          region(fn),
          argsRegion,
          Error.Direction.ExpectRight
        ).mapError {
          case ar @ Error.ArityMismatch(expectedArity, _, foundArity, _) =>
            constructorNameHint(fn) match {
              case Some(name) =>
                Error.ConstructorArityMismatch(
                  name,
                  expectedArity,
                  foundArity,
                  region(tag)
                )
              case None =>
                ar
            }
          case other =>
            other
        }
        fnName = functionNameHint(fn)
        typedArg <- args.zip(argT).zipWithIndex.parTraverse {
          case ((arg, argT), idx) =>
            checkSigma(arg, argT)
              .mapError { err =>
                contextualTypeError(
                  Error.MismatchSite.AppArg(
                    fnName,
                    typedFn.getType,
                    argT,
                    idx,
                    args.length,
                    region(fn),
                    region(arg),
                    region(tag)
                  )
                )(err)
              }
        }
        coerce <- expect.instSigma(resT, region(tag))
        res <- zonkTypedExpr(TypedExpr.App(typedFn, typedArg, resT, tag))
        checked <- coerce(res)
      } yield checked

    def checkAnnotated[R[_], A: HasRegion](
        inner: Expr[A],
        tpe: Type,
        tpeRegion: Region,
        expect: Expected[R]
    ): Infer[R[A]] =
      (checkSigma(inner, tpe), expect.instSigma(tpe, tpeRegion))
        .parFlatMapN { (typedTerm, coerce) =>
          zonkTypedExpr(typedTerm).flatMap(coerce(_))
        }

    /** Open the existential RHS once (see [[dev.bosatsu.ExistentialLets]]).
      * Every reference to the let-bound name in the body shares its hidden
      * types. Bind their names in the body before exporting the let's type.
      */
    private def checkExistentialLet[A: HasRegion, R[_]](
        name: Bindable,
        source: TypedExpr[A],
        ex: Type.Exists,
        body: Expr[A],
        tag: A,
        expect: Expected[R] { type CheckRho <: WeakPrenex.Rho }
    ): Infer[R[A]] =
      unpackExists(ex).flatMap { case (skolems, payload) =>
        def bind(term: TypedExpr.Rho[A]): Infer[TypedExpr.Rho[A]] =
          TypedExpr.Rho.zonkMeta(term)(zonk).map { solved =>
            val avoid = solved.allBound ++ source.allBound
            val aligned = skolems.map { sk =>
              val name = Iterator
                .from(0)
                .map(i => Type.Var.Bound(s"$$let${sk.id}_$i"))
                .filterNot(avoid)
                .next()
              (sk, name)
            }
            val variables = aligned.map { case (sk, b) => (b, sk.kind) }
            val renamed = TypedExpr.Rho.substTyExpr(
              skolems,
              aligned.map { case (_, b) =>
                Type.Tau.tauVar(b)
              },
              solved
            )
            TypedExpr.Rho.Let(
              name,
              source,
              TypedExpr.Rho.exists(variables, renamed),
              RecursionKind.NonRecursive,
              tag
            )
          }

        def scoped[T](out: Type, at: Region, result: T): Infer[T] =
          checkEscapeSkols(
            skolems.toList,
            out,
            envTypes,
            result,
            escaped => Error.ExistentialEscape(escaped, out, at)
          )((v, _) => v)

        def inferBody: Infer[Expected.Inferred[A]] =
          for {
            (term, _) <- extendEnv(name, payload)(inferRho(body))
            result <- bind(term)
            tpe = result.getRhoType
            checked <- scoped(tpe, region(tag), (result, tpe))
          } yield checked

        expect.fold(inferBody) { (rho, at) =>
          val checked = extendEnv(name, payload)(
            typeCheckRho(body, Expected.Check(rho, at))
          )
            .flatMap(scoped(rho, at, _))
            .flatMap(bind)
          checked.recoverWithReset {
            // If an outer meta needs the payload, pass the finished package
            // to the consumer, which can bind its own witness there.
            case _: Error.ExistentialEscape =>
              for {
                (term, tpe) <- inferBody
                co <- subsCheckRho(
                  tpe,
                  rho,
                  region(tag),
                  at,
                  Error.Direction.ExpectRight
                )
                result <- co(term)
              } yield result
            case err => fail(err)
          }
        }
      }

    /** Check term against, or infer, a rho type, as expect says.
      *
      * In check mode the rho is in weak prenex form, which the lambda and match
      * cases rely on.
      */
    def typeCheckRho[R[_], A: HasRegion](
        term: Expr[A],
        expect: Expected[R] { type CheckRho <: WeakPrenex.Rho }
    ): Infer[R[A]] = {
      import Expr._
      term match {
        case Literal(lit, t) =>
          val tpe = Type.getTypeOf(lit)
          expect.instSigma(tpe, region(term)).flatMap { co =>
            co(TypedExpr.Literal(lit, tpe, t))
          }
        case Local(name, tag) =>
          for {
            vSigma <- lookupVarType((None, name), region(term))
            coerce <- expect.instSigma(vSigma, region(term))
            res0 = TypedExpr.Local(name, vSigma, tag)
            res <- zonkTypedExpr(res0)
            checked <- coerce(res)
          } yield checked
        case Global(pack, name, tag) =>
          for {
            vSigma <- lookupVarType((Some(pack), name), region(term))
            coerce <- expect.instSigma(vSigma, region(term))
            res <- zonkTypedExpr(TypedExpr.Global(pack, name, vSigma, tag))
            checked <- coerce(res)
          } yield checked
        case Annotation(App(fn, args, tag), resT, annTag) =>
          applyViaInst(fn, args, tag)
            .flatMap {
              case Some(te) =>
                for {
                  co1 <- subsCheck(
                    te.getType,
                    resT,
                    region(tag),
                    region(annTag),
                    Error.Direction.ExpectRight
                  )
                  co2 <- expect.instSigma(resT, region(annTag))
                  z <- zonkTypedExpr(te)
                  first <- co1(z)
                  second <- co2(first)
                } yield second
              case None =>
                // checkApply makes sure a quick look happens, which
                // applyViaInst may have left the application to
                (
                  checkApply(fn, args, tag, resT, region(annTag)),
                  expect.instSigma(resT, region(annTag))
                )
                  .parFlatMapN { (typedTerm, coerce) =>
                    zonkTypedExpr(typedTerm).flatMap(coerce(_))
                  }
            }
        case App(fn, args, tag) =>
          // te is not zonked here: quantify zonks the whole tree once, as it
          // does for checkApplyDom's. A quick look checks its arguments
          // here, so a list literal, a nest of applications as deep as the
          // list is long, can come here at each level, and zonking each
          // level's tree would take time quadratic in its length.
          def coerceApp(te: TypedExpr[A]): Infer[R[A]] =
            expect.instSigma(te.getType, HasRegion.region(tag)).flatMap(_(te))

          applyViaInst(fn, args, tag)
            .flatMap {
              case Some(te) =>
                coerceApp(te)
              case None =>
                def general: Infer[R[A]] =
                  expect.fold(applyRhoExpect(fn, args, tag, Expected.Inf)) {
                    (rho, reg) =>
                      checkApplyRho(fn, args, tag, rho, reg)
                  }

                GetEnv.flatMap { env =>
                  expect.checkedRho match {
                    case Some(rho) if env.existsAtRoot(rho).isDefined =>
                      // checkApplyRho checks against the existential at the
                      // root of rho as a sigma type, which comes back here
                      // with the existential opened. The quick look happens
                      // then, so its fallback is the general path. Here its
                      // fallback would be that check, with the same quick
                      // look again in a retry, where it couldn't fall back.
                      general
                    case expected =>
                      quickLookOrElse(fn, args, tag, expected, coerceApp)(
                        general
                      )
                  }
                }
            }
        case Generic(tpes, in) =>
          for {
            unSkol <- inferForAll(tpes, in)
            // unSkol is not a Rho type, we need instantiate it
            coerce <- expect.instSigma(unSkol.getType, region(term))
            checked <- coerce(unSkol)
          } yield checked
        case Lambda(args, result, tag) =>
          // the body runs once per call, and can unpack a different value
          // each time, so the hidden types it unpacks can't leave it
          val lambdaRegion = region(term)
          def inferLambda: Infer[Expected.Inferred[A]] =
            checkUnpackEscape[Expected.Inferred[A]](
              res => res._1.getType :: Nil,
              lambdaRegion
            )(
              for {
                nameVarsT <- args.parTraverse {
                  case (n, Some(tpe)) =>
                    // The environment can hold sigma types; instantiation happens
                    // at use sites (instSigma), so we keep the annotation as-is.
                    pure((n, tpe))
                  case (n, None) =>
                    // all functions args of kind type
                    newMeta.map((n, _))
                }
                start <- GetEnv.flatMap(env => lift(env.uniq.get))
                (typedBody0, bodyT0) <- extendEnvNonEmptyList(nameVarsT)(
                  inferRho(result)
                )
                (typedBody, bodyT) <- repackUnpacked(
                  start,
                  nameVarsT.toList.map(_._2),
                  typedBody0,
                  bodyT0
                )
              } yield (
                TypedExpr.Rho.AnnotatedLambda(
                  nameVarsT,
                  typedBody,
                  tag
                ),
                Type.Fun(nameVarsT.map(_._2), bodyT)
              )
            )

          def checkLambda(
              expTy: WeakPrenex.Rho,
              rr: Region
          ): Infer[TypedExpr.Rho[A]] =
            checkUnpackEscape[TypedExpr.Rho[A]](
              _ => expTy :: Nil,
              lambdaRegion
            )(for {
              // expTy is in weak prenex form, so the body type is too
              (varsT, bodyT) <- WeakPrenex.unifyFn(
                args.length,
                expTy,
                rr,
                region(term),
                Error.Direction.ExpectLeft,
                region(result)
              )
              // the length of args and varsT must be the same because of unifyFn
              zipped = args.zip(varsT)
              // If a lambda parameter is annotated, we treat that annotation as the
              // binder type seen in the body. This prevents the body from relying on a
              // more specific contextual type (from the expected function type), which
              // would effectively let it "see through" the annotation and make the code
              // harder to read and reason about.
              namesVarsT = zipped.map {
                case ((n, Some(tpe)), _) => (n, tpe)
                case ((n, None), t)      => (n, t)
              }
              typedBody <- extendEnvNonEmptyList(namesVarsT) {
                // We only use subsCheck here as a constraint check: in check mode,
                // parameter annotations are upper bounds on the contextual arg types
                // (since a -> b <:< c -> d implies c <:< a). We do not apply the
                // resulting coercions because the binder is already fixed by the
                // expected function type; any widening is handled at use sites
                // (instSigma on locals or at application), not by rewriting the
                // lambda body.
                zipped.parTraverse_ {
                  case ((_, Some(tpe)), varT) =>
                    // since a -> b <:< c -> d means, b <:< d and c <:< a
                    // we check that the varT <:< tpe
                    subsCheck(
                      varT,
                      tpe,
                      region(term),
                      rr,
                      Error.Direction.ExpectRight
                    )
                  case ((_, None), _) => unit
                } &>
                  checkRho(result, bodyT)
              }
              lambda = TypedExpr.Rho.AnnotatedLambda(namesVarsT, typedBody, tag)
              // The lambda's own type has each annotation as the type of
              // its parameter, and expTy can pass a strict subtype of one:
              // `(x: Int) -> x` checked against `(forall a. a) -> Int`.
              // What uses this term takes it to have the type it was
              // checked against, and a match takes each branch to have the
              // type of the match, so the lambda is given expTy with the
              // proof, which the check above has shown there is.
              lambdaEnv <- GetEnv
              // An annotation that is the parameter type written another
              // way, through an alias, needs nothing.
              widened <- zipped.toList.traverse {
                case ((_, Some(tpe)), varT) =>
                  zonkType(varT).map { t =>
                    !(t.sameAs(tpe) ||
                      lambdaEnv
                        .normalizeAliasesDeep(t)
                        .sameAs(lambdaEnv.normalizeAliasesDeep(tpe)))
                  }
                case ((_, None), _) => pure(false)
              }
              typed <-
                if (widened.exists(identity))
                  subsCheckRho(
                    lambda.getType,
                    expTy,
                    region(term),
                    rr,
                    Error.Direction.ExpectRight
                  )
                    .flatMap(_(lambda))
                    // Both parts of this judgment have been checked by
                    // now: each parameter type against its annotation
                    // above, and the body against the result type. So the
                    // term is accepted, and this only has to find the
                    // proof again as one judgment. We know of no lambda
                    // it fails for. If there is one, the choice is between
                    // rejecting a term that was accepted before this step
                    // existed and leaving it as it was then, for
                    // TypeValidator to report the connection with no
                    // proof, and the second loses nothing.
                    .recoverWithReset(_ => pure(lambda: TypedExpr.Rho[A]))
                else pure(lambda: TypedExpr.Rho[A])
            } yield typed)

          expect.fold(inferLambda) { (expTy, rr) =>
            GetEnv.flatMap { env =>
              env.existsAtRoot(expTy) match {
                // a lambda is not a function of an existential type until
                // its witnesses are chosen (see checkExistsRoot)
                case Some(ex) => checkExistsRoot(term, ex, expTy)
                case None     => checkLambda(expTy, rr)
              }
            }
          }
        case Let(name, rhs, body, isRecursive, tag) =>
          if (isRecursive.isRecursive) {
            // all defs are marked at potentially recursive.
            // We have elsewhere checked that this is legitimate recursion,
            // here we are only typechecking. To typecheck a recursive let,
            // first allocate a metavariable to extend the environment before
            // typechecking the rhs.
            //
            // After we typecheck we see if this is truly recursive so
            // compilers/evaluation can possibly optimize non-recursive
            // cases differently
            val rhsBody = rhs match {
              case Expr.Annotated(tpe) =>
                extendEnv(name, tpe) {
                  checkSigma(rhs, tpe).parProduct(typeCheckRho(body, expect))
                }
              case notAnnotated =>
                newMeta // the kind of a let value is a Type
                  .flatMap { rhsTpe =>
                    val recursiveRegion =
                      notAnnotated match {
                        case Expr.Lambda(_, result, _) =>
                          region(notAnnotated) - region(result)
                        case _ =>
                          region(notAnnotated)
                      }
                    extendEnv(name, rhsTpe) {
                      for {
                        // the type variable needs to be unified with varT
                        // note, varT could be a sigma type, it is not a Tau or Rho
                        typedRhs <- inferSigmaMeta(
                          notAnnotated,
                          Some((name, rhsTpe, recursiveRegion))
                        )
                        varT = typedRhs.getType
                        // we need to overwrite the metavariable now with the full type
                        typedBody <- extendEnv(name, varT)(
                          typeCheckRho(body, expect)
                        )
                      } yield (typedRhs, typedBody)
                    }
                  }
            }

            rhsBody.map { case (rhs, body) =>
              // TODO: a more efficient algorithm would do this top down
              // for each top level TypedExpr and build it bottom up.
              // we could do this after all typechecking is done
              val frees = TypedExpr.freeVars(rhs :: Nil)
              val isRecursive = RecursionKind.recursive(frees.contains(name))
              expect.mapExpr(body)(
                TypedExpr.Rho.Let(name, rhs, _, isRecursive, tag)
              )
            }
          } else {
            def bind(
                source: TypedExpr[A],
                ex: Option[Type.Exists]
            ): Infer[R[A]] =
              ex match {
                case Some(exists) =>
                  checkExistentialLet(name, source, exists, body, tag, expect)
                case None =>
                  extendEnv(name, source.getType)(typeCheckRho(body, expect))
                    .map { in =>
                      expect.mapExpr(in)(
                        TypedExpr.Rho
                          .Let(name, source, _, RecursionKind.NonRecursive, tag)
                      )
                    }
              }
            GetEnv.flatMap { env =>
              rhs match {
                case Expr.Annotated(tpe) if env.existsAtRoot(tpe).isEmpty =>
                  (
                    checkSigma(rhs, tpe),
                    extendEnv(name, tpe)(typeCheckRho(body, expect))
                  ).parMapN { (source, in) =>
                    expect.mapExpr(in)(
                      TypedExpr.Rho
                        .Let(name, source, _, RecursionKind.NonRecursive, tag)
                    )
                  }
                case _ =>
                  // the binder order the let names hidden types in, which
                  // TypeValidator reads back the same way
                  inferSigma(rhs).flatMap(source =>
                    bind(
                      source,
                      ExistentialLets.opening(
                        source.getType,
                        env.normalizeAliasHead
                      )
                    )
                  )
              }
            }
          }
        case Annotation(term, tpe, tag) =>
          val inner = term match {
            case m @ Match(arg, branches, mtag) =>
              // We push the Annotation down to help with
              // existential type checking where each branch
              // has a different type
              Match(
                m.matchKind,
                arg,
                branches.map { branch =>
                  // we have to put the tag to be r.tag
                  // because that's where the regions come from
                  Expr.Branch.fromGuardNode(
                    branch.pattern,
                    branch.guardNode,
                    Annotation(branch.expr, tpe, branch.expr.tag)
                  )(using branch.patternRegion)
                },
                mtag
              )
            case notMatch => notMatch
          }

          inline def default = checkAnnotated(inner, tpe, region(tag), expect)

          GetEnv.flatMap { env =>
            tpe match {
              case rho: Type.Rho if env.forAllAliasExpansion(rho).isEmpty =>
                // expect can directly hold this type without instantiation
                maybeSimple(inner) match {
                  case Some(simp) =>
                    // we can check direct instantiation
                    simp.flatMap { te =>
                      te.getType match {
                        case Type.ForAll(fas, in) =>
                          Type
                            .instantiate(
                              fas.iterator.toMap,
                              in,
                              Map.empty,
                              rho,
                              Map.empty
                            )
                            .flatMap(
                              Type.Instantiation.Solved.fromInstantiation
                            )
                            .flatMap { instantiation =>
                              val subst = instantiation.subs.iterator.map {
                                case (b, (_, t)) =>
                                  (b: Type.Var) -> t
                              }.toMap
                              Option.when(
                                Type.substituteVar(in, subst).sameAs(rho)
                              ) {
                                val proof = specializeProof(fas.toList.map {
                                  case (b, _) => subst(b)
                                })
                                (instantiation, proof)
                              }
                            } match {
                            case Some((instantiation, proof)) =>
                              val validKinds =
                                validateSubs(
                                  instantiation.subs.toList,
                                  region(term),
                                  region(tag)
                                )
                              val specialize =
                                provedAnnotation(TypedExpr.Domain.RhoDom)(
                                  rho,
                                  proof
                                )
                              val annotated = specialize(te)

                              validKinds.parProductR(
                                expect.fold(pure((annotated, rho))) {
                                  (r1, reg1) =>
                                    for {
                                      co <- subsCheckRho(
                                        rho,
                                        r1,
                                        region(term),
                                        reg1,
                                        Error.Direction.ExpectRight
                                      )
                                      z <- TypedExpr.Rho.zonkMeta(annotated)(
                                        zonk
                                      )
                                      checked <- co(z)
                                    } yield checked
                                }
                              )
                            case None =>
                              default
                          }
                        case _ =>
                          default
                      }
                    }

                  case None => default
                }
              case _ =>
                // expect can't hold a sigma type, or an alias of one
                default
            }
          }

        case m @ Match(term, branches, tag) =>
          val matchKind: MatchKind = m.matchKind
          // We always infer the scrutinee once because pattern typing is a check:
          // typeCheckPattern consumes a scrutinee type and refines/unifies it
          // against the pattern. The Expected here does not affect scrutinee
          // typing; it only controls how branch bodies are typed.
          //
          // In check mode we still infer the scrutinee, then check each branch
          // body against the expected result type. In infer mode we infer each
          // branch body and compute a common supertype (widenBranches).
          //
          // Soundness / existentials: we skolemize only outer existentials in
          // the scrutinee so all branches share the same hidden witness. This
          // prevents branches from choosing incompatible existential witnesses.
          // A forall over them is instantiated first, unless no pattern looks
          // inside the scrutinee (see unpackScrutinee); other foralls are kept
          // intact for later instantiation.
          inferSigma(term)
            .flatMap { tsigma =>
              unpackScrutinee(
                tsigma.getType,
                branches.exists(_.pattern.destructures)
              ).flatMap { case (exSkols, t1, underForAll) =>
                val check = (t1, region(term))
                // A solved meta can refer to a skolem from the scrutinee.
                // Expose those solutions first, then give each scrutinee
                // skolem still free in the match an existential binder.
                //
                // `leaving` are the scrutinee skolems in the type the
                // match was checked against. Such a hidden type is in the
                // match's own type, so a binder at the match would not
                // bind what the term around it reads: checking
                // `Box(match h: case (x, f): (_ -> x, f))` against
                // `exists c. Box[(Int -> c, c -> Int)]` solves the meta for
                // `c` to the skolem, and the pack outside the match names
                // it as the witness. It stays free here, as the hidden
                // type of a constructor's own type parameter does, and
                // TypedExpr.quantify binds it where the term that reads it
                // is generalized. It cannot leave a function body
                // (checkUnpackEscape), and it cannot be the witness of an
                // existential over a forall it may depend on
                // (checkWitnessesFree).
                def closeMatch(
                    bs: NonEmptyList[TypedExpr.Branch[A]],
                    leaving: Set[Type.Var]
                ): Infer[TypedExpr.Rho[A]] = {
                  val term = TypedExpr.Rho.Match(matchKind, tsigma, bs, tag)
                  val staying = exSkols.filterNot(leaving)
                  if (staying.isEmpty) pure(term)
                  else
                    TypedExpr.Rho
                      .zonkMeta(term)(zonk)
                      .map(unskolemizeExists(staying).apply(_))
                }

                // The scrutinee skolems in resT, with every solved meta
                // resolved, existential ones too: the witness of an
                // enclosing existential is behind one.
                def leavingIn(resT: Type): Infer[Set[Type.Var]] =
                  if (exSkols.isEmpty) pure(Set.empty)
                  else
                    Type.zonkMeta(resT)(zonkThroughAll).map { solved =>
                      Type.freeTyVars(solved :: Nil).toSet
                    }

                def inferMatch: Infer[Expected.Inferred[A]] =
                  for {
                    tbranches <- branches.parTraverse { branch =>
                      inferBranch(branch, check, underForAll)
                    }
                    (rho, resBranches) <- widenBranches(tbranches)
                    // An inferred match is the package of its scrutinee's
                    // hidden types: its type gets their binder.
                    term <- closeMatch(resBranches, Set.empty)
                  } yield (term, rho)

                expect.fold(inferMatch) { (resT, _) =>
                  def close(
                      bs: NonEmptyList[TypedExpr.Branch[A]]
                  ): Infer[TypedExpr.Rho[A]] =
                    leavingIn(resT).flatMap(closeMatch(bs, _))

                  for {
                    rest <- envTypes
                    unknownExs <- unsolvedExistentials(resT :: rest)
                    term <-
                      if (unknownExs.isEmpty) {
                        // in the common case there are no existentials save effort
                        branches
                          .parTraverse { branch =>
                            checkBranch(branch, check, underForAll, resT)
                          }
                          .flatMap(close)
                      } else {
                        for {
                          // the ids made from here on are local to the branches
                          branchStart <- GetEnv
                            .flatMap(env => lift(env.uniq.get))
                          tbranches <- branches.parTraverse { branch =>
                            checkBranch(branch, check, underForAll, resT)
                              .product(solvedExistentitals(unknownExs))
                          }
                          merged <- unifyBranchExistentials(
                            unknownExs,
                            tbranches.zipWith(branches) {
                              case ((_, found), branch) =>
                                (found, region(branch.expr))
                            },
                            branchStart
                          )
                          // Where the branches found no one witness, the
                          // match is the package of whichever ran
                          packed <- NonEmptyList
                            .fromList(merged)
                            .flatTraverse(
                              packBranches(
                                resT,
                                _,
                                check._1 :: rest,
                                tbranches,
                                close,
                                tag
                              )
                            )
                          term <- packed
                            .fold(close(tbranches.map(_._1)))(pure(_))
                        } yield term
                      }
                  } yield term
                }
              }
            }
      }
    }

    def widenBranches[A: HasRegion](
        branches: NonEmptyList[(TypedExpr.Branch[A], Type.Rho)]
    ): Infer[(Type.Rho, NonEmptyList[TypedExpr.Branch[A]])] = {

      def maxBy[M[_]: Monad, B](head: B, tail: List[B])(
          gteq: (B, B) => M[Boolean]
      ): M[B] =
        tail match {
          case Nil       => Monad[M].pure(head)
          case h :: tail =>
            gteq(head, h)
              .flatMap { keep =>
                val next = if (keep) head else h
                maxBy(next, tail)(gteq)
              }
        }

      def gtEq[K](
          left: (TypedExpr[A], K),
          right: (TypedExpr[A], K)
      ): Infer[Boolean] = {
        val leftTE = left._1
        val rightTE = right._1
        val lt = leftTE.getType
        val lr = region(leftTE)
        val rt = rightTE.getType
        val rr = region(rightTE)
        // left >= right if right subsumes left
        subsCheck(rt, lt, rr, lr, Error.Direction.ExpectRight).peek
          .flatMap {
            case Right(_) => pure(true)
            case Left(_)  =>
              // maybe the other way around
              subsCheck(lt, rt, lr, rr, Error.Direction.ExpectRight).peek
                .flatMap {
                  case Right(_) =>
                    // okay, we see right > left
                    pure(false)
                  case Left(err) =>
                    // this is a real unification error
                    fail(err)
                }
          }
      }

      val withIdx = branches.zipWithIndex.map { case ((branch, tpe), idx) =>
        (branch.expr, (branch, tpe, idx))
      }

      for {
        (maxRes, (_, resTRho, maxIdx)) <- maxBy(
          withIdx.head,
          withIdx.tail
        )((a, b) => gtEq(a, b))
        resRegion = region(maxRes)
        resBranches <- withIdx.parTraverse { case (te, (branch, tpe, idx)) =>
          if (idx != maxIdx) {
            // unfortunately we have to check each branch again to get the correct coerce
            subsCheckRho(
              tpe,
              resTRho,
              region(te),
              resRegion,
              Error.Direction.ExpectRight
            )
              .flatMap(_(te))
              .map(checked =>
                branch.copyNode(branch.pattern, branch.guardNode, checked)(using
                  branch.patternRegion
                )
              )
          } else pure(branch)
        }
      } yield (resTRho, resBranches)
    }

    def typeCheckBranchGuard[A: HasRegion](
        branch: Expr.Branch[A],
        outerBindings: List[(Bindable, Type)]
    ): Infer[(Option[TypedExpr.BranchGuard[A]], List[(Bindable, Type)])] =
      branch.guardNode match {
        case None =>
          pure((None, Nil))
        case Some(Expr.BoolGuard(guardExpr)) =>
          extendEnvList(outerBindings)(
            checkRho(guardExpr, WeakPrenex.BoolType)
          ).map(guard => (Some(TypedExpr.BoolGuard(guard)), Nil))
        case Some(
              guard @ Expr.MatchGuard(
                argExpr,
                pattern,
                guardOpt,
                wholeGuardCheckExpr
              )
            ) =>
          extendEnvList(outerBindings) {
            inferSigma(argExpr).flatMap { targ =>
              unpackScrutinee(targ.getType, pattern.destructures).flatMap {
                case (_, scrutineeType, underForAll) =>
                  typeCheckPatternUnder(
                    pattern,
                    (scrutineeType, region(argExpr)),
                    underForAll,
                    guard.patternRegion
                  ).flatMap { case (typedPattern, guardBindings) =>
                    for {
                      // We are already inside extendEnvList(outerBindings).
                      // Only the optional inner guard opens the extra pattern
                      // bindings from the whole-guard `matches`.
                      // `wholeGuardCheckExpr` is just the synthetic re-check of
                      // wrappers on the original guard site (currently
                      // annotations), so it must stay in the outer scope.
                      typedInnerGuard <- extendEnvList(guardBindings)(
                        guardOpt.traverse(checkRho(_, WeakPrenex.BoolType))
                      )
                      _ <- wholeGuardCheckExpr
                        .traverse(checkRho(_, WeakPrenex.BoolType))
                        .void
                    } yield {
                      val typedGuard =
                        TypedExpr.MatchGuard(
                          targ,
                          typedPattern,
                          typedInnerGuard
                        )(using
                          guard.patternRegion
                        )
                      (Some(typedGuard), guardBindings)
                    }
                  }
              }
            }
          }
      }

    def checkBranch[A: HasRegion](
        branch: Expr.Branch[A],
        sigma: (Type, Region),
        underForAll: Option[ForAllOverExists],
        resT: WeakPrenex.Rho
    ): Infer[TypedExpr.Branch[A]] =
      for {
        (pattern, bindings) <- typeCheckPatternUnder(
          branch.pattern,
          sigma,
          underForAll,
          branch.patternRegion
        )
        (tguard, guardBindings) <- typeCheckBranchGuard(branch, bindings)
        // Reuse the exact binding types computed while checking the guard.
        // If they still contain metas, the guard and body share those same
        // refs, so the body is not re-inferring a fresh environment here.
        branchBindings = bindings ++ guardBindings
        tres <- extendEnvList(branchBindings)(
          GetEnv.flatMap { env =>
            val checked = checkRho(branch.expr, resT)
            // In an explanation, which is only used for the type it finds,
            // this explanation would be discarded, so a nest of failing
            // branches explains only its outermost failure.
            if (env.retryScope == RetryScope.BranchErrorExplanation) checked
            else
              checked.recoverWithReset { err =>
                // The inferred type is only used to explain a failed check, so
                // infer it only then. The failed check's state changes are
                // discarded first, so this infers from the same state the check
                // started in. Inferring on every branch would type check each
                // branch body twice, which is exponential in how deeply matches
                // nest in branches (an if/elif chain nests one match per elif).
                InRetry(
                  RetryScope.BranchErrorExplanation,
                  inferRho(branch.expr)
                ).peek.flatMap { inferResult =>
                  val inferredResType = inferResult match {
                    case Right((_, inferred)) => Some(inferred: Type)
                    case Left(_)              => None
                  }
                  fail(
                    contextualTypeError(
                      Error.MismatchSite.MatchBranchResult(
                        expectedResultType = resT,
                        inferredResultType = inferredResType,
                        scrutineeRegion = sigma._2,
                        patternRegion = branch.patternRegion,
                        branchRegion = region(branch.expr)
                      )
                    )(err)
                  )
                }
              }
          }
        )
      } yield TypedExpr.Branch.fromGuardNode(pattern, tguard, tres)(using
        branch.patternRegion
      )

    def inferBranch[A: HasRegion](
        branch: Expr.Branch[A],
        sigma: (Type, Region),
        underForAll: Option[ForAllOverExists]
    ): Infer[(TypedExpr.Branch[A], Type.Rho)] =
      for {
        patBind <- typeCheckPatternUnder(
          branch.pattern,
          sigma,
          underForAll,
          branch.patternRegion
        )
        (pattern, bindings) = patBind
        (tguard, guardBindings) <- typeCheckBranchGuard(branch, bindings)
        // inferRho returns a TypedExpr.Rho (which is only an alias)
        res <- extendEnvList(bindings ++ guardBindings)(inferRho(branch.expr))
      } yield (
        TypedExpr.Branch.fromGuardNode(pattern, tguard, res._1)(using
          branch.patternRegion
        ),
        res._2
      )

    /** patterns can be a sigma type, not neccesarily a rho/tau return a list of
      * bound names and their (sigma) types. We always check a pattern against
      * the type of the scrutinee, sigma, which is at the region sigma._2.
      *
      * TODO: Pattern needs to have a region for each part
      * (https://github.com/johnynek/bosatsu/issues/132)
      */
    def typeCheckPattern(
        pat: Pattern,
        sigma: (Type, Region),
        reg: Region
    ): Infer[(Pattern, List[(Bindable, Type)])] =
      typeCheckPatternUnder(pat, sigma, None, reg)

    /** typeCheckPattern, where underForAll is Some when sigma is a match's
      * scrutinee whose forall was instantiated to unpack its existentials
      * (unpackScrutinee). It passes through Named and Union, and into a
      * constructor pattern on a field that shares the instantiation
      * (polyFieldTypes). A Var, Named or Annotation that gets it names the
      * whole scrutinee, so the other patterns don't pass it to those.
      */
    private def typeCheckPatternUnder(
        pat: Pattern,
        sigma: (Type, Region),
        underForAll: Option[ForAllOverExists],
        reg: Region
    ): Infer[(Pattern, List[(Bindable, Type)])] = {
      @annotation.tailrec
      def unwrapPattern(in: Pattern): Pattern =
        in match {
          case GenPattern.Annotation(inner, _) => unwrapPattern(inner)
          case GenPattern.Named(_, inner)      => unwrapPattern(inner)
          case other                           => other
        }

      def singletonParametricPattern(in: Pattern): Boolean =
        unwrapPattern(in) match {
          case GenPattern.ListPat(Nil)             => true
          case GenPattern.PositionalStruct(_, Nil) => true
          case _                                   => false
        }

      def maybeWidenNamedBindingType(
          innerPattern: Pattern,
          expectedType: Type,
          innerBindings: List[(Bindable, Type)]
      ): Infer[Type] =
        if (!singletonParametricPattern(innerPattern)) pure(expectedType)
        else {
          val innerBindingTypes = innerBindings.map(_._2)
          val witnessedBounds = Type.freeBoundTyVars(innerBindingTypes).toSet
          val witnessedMetas = Type.metaTvs(innerBindingTypes).toSet
          val witnessedSkolems = Type
            .freeTyVars(innerBindingTypes)
            .collect { case sk: Type.Var.Skolem => sk }
            .toSet

          val freeBounds =
            Type
              .freeBoundTyVars(expectedType :: Nil)
              .distinct
              .filterNot(witnessedBounds)
          val freeMetas =
            Type
              .metaTvs(expectedType :: Nil)
              .toList
              .filterNot(witnessedMetas)
          val freeSkolems =
            Type
              .freeTyVars(expectedType :: Nil)
              .collect { case sk: Type.Var.Skolem => sk }
              .distinct
              .filterNot(witnessedSkolems)

          if (freeBounds.isEmpty && freeMetas.isEmpty && freeSkolems.isEmpty)
            pure(expectedType)
          else {
            val usedBounds0 =
              (Type.tyVarBinders(
                expectedType :: innerBindingTypes
              ) ++ freeBounds).toSet
            val alignedMetas =
              Type.alignBinders(freeMetas, usedBounds0.contains)
            val usedBounds1 = usedBounds0 ++ alignedMetas.map(_._2)
            val alignedSkolems =
              Type.alignBinders(freeSkolems, usedBounds1.contains)
            val metaToBound: Map[Type.Meta, Type.Var.Bound] =
              alignedMetas.iterator.toMap
            val skolemToBound: Map[Type.Var.Skolem, Type.Var.Bound] =
              alignedSkolems.iterator.toMap
            val renamedExpected =
              if (metaToBound.isEmpty && skolemToBound.isEmpty) expectedType
              else
                Type.renameMetaAndSkolemsToBounds(
                  expectedType,
                  metaToBound,
                  skolemToBound
                )
            val quantifiers =
              freeBounds.map(_ -> Kind.Type) ++
                alignedMetas.map { case (tm, b) => (b, tm.kind) } ++
                alignedSkolems.map { case (sk, b) => (b, sk.kind) }

            NonEmptyList.fromList(quantifiers) match {
              case None                => pure(expectedType)
              case Some(generalizeNel) =>
                val generalized = Type.forAll(generalizeNel, renamedExpected)
                GetEnv.map { env =>
                  env.getKind(generalized, reg) match {
                    case Right(Kind.Type) => generalized
                    case _                => expectedType
                  }
                }
            }
          }
        }

      pat match {
        case GenPattern.WildCard     => Infer.pure((pat, Nil))
        case GenPattern.Literal(lit) =>
          val tpe = Type.getTypeOf(lit)
          val (t, tr) = sigma
          val check =
            subsCheck(tpe, t, reg, tr, Error.Direction.ExpectRight)
              .mapError { err =>
                contextualTypeError(
                  Error.MismatchSite.MatchPattern(
                    pat,
                    t,
                    tpe,
                    tr,
                    reg
                  )
                )(err)
              }
          check.as((pat, Nil))
        case GenPattern.Var(n) =>
          // We always return an annotation here, which is the only
          // place we need to be careful. A name for a match's whole
          // scrutinee gets the scrutinee's own type, as it would if no
          // other branch destructured it (unpackScrutinee).
          val t = underForAll.fold(sigma._1)(_.sigma)
          Infer.pure((GenPattern.Annotation(pat, t), List((n, t))))
        case GenPattern.Named(n, p) =>
          // The name is the whole value, so under a match's instantiated
          // forall it gets the scrutinee's own type, as a Var pattern alone
          // would (unpackScrutinee). The inner pattern's fields are then
          // checked against that type too.
          val t0 = underForAll.fold(sigma._1)(_.sigma)
          for {
            pair0 <- typeCheckPatternUnder(p, sigma, underForAll, reg)
            (p0, ts0) = pair0
            t1 <- maybeWidenNamedBindingType(p0, t0, ts0)
            p1 = GenPattern.Annotation(GenPattern.Named(n, p0), t0)
          } yield (p1, (n, t1) :: ts0)
        case GenPattern.StrPat(items) =>
          val tpe = Type.StrType
          val (t, tr) = sigma
          val check =
            subsCheck(tpe, t, reg, tr, Error.Direction.ExpectRight)
              .mapError { err =>
                contextualTypeError(
                  Error.MismatchSite.MatchPattern(
                    pat,
                    t,
                    tpe,
                    tr,
                    reg
                  )
                )(err)
              }
          val names = items.collect {
            case GenPattern.StrPart.NamedStr(n)  => (n, tpe)
            case GenPattern.StrPart.NamedChar(n) => (n, Type.CharType)
          }
          // we need to apply the type so the names are well typed
          val anpat = GenPattern.Annotation(pat, tpe)
          check.as((anpat, names))
        case GenPattern.ListPat(items) =>
          import GenPattern.ListPart
          /*
           * Here we unify the sigma with List[A] for some type A
           * any *a patterns have type List[A], all the rest
           * of them have type A.
           */
          def checkItem(
              inner: Type,
              lst: Type,
              e: ListPart[Pattern]
          ): Infer[(ListPart[Pattern], List[(Bindable, Type)])] =
            e match {
              case l @ ListPart.WildList =>
                // this is *a pattern that has list type, and binds that type to the name
                Infer.pure((l, Nil))
              case l @ ListPart.NamedList(splice) =>
                // this is *a pattern that has list type, and binds that type to the name
                Infer.pure((l, (splice, lst) :: Nil))
              case ListPart.Item(p) =>
                // This is a non-splice
                checkPat(p, inner, reg).map { case (p, l) =>
                  (ListPart.Item(p), l)
                }
            }
          val tpeOfList: Infer[Type] =
            sigma match {
              case (Type.TyApply(Type.ListType, item), _) =>
                pure(item)
              case (
                    Type.ForAll(
                      b @ NonEmptyList(_, Nil),
                      Type.TyApply(Type.ListType, item)
                    ),
                    _
                  ) =>
                // list is covariant so we can push down
                pure(Type.forAll(b, item))
              case (_, reg) =>
                for {
                  tpeA <- newMeta // lists +* -> *
                  listA = Type.TyApply(Type.ListType, tpeA)
                  _ <- unifyType(
                    listA,
                    sigma._1,
                    reg,
                    sigma._2,
                    Error.Direction.ExpectRight
                  )
                } yield tpeA
            }

          for {
            tpeA <- tpeOfList
            listA = Type.TyApply(Type.ListType, tpeA)
            inners <- items.parTraverse(checkItem(tpeA, listA, _))
            innerPat = inners.map(_._1)
            innerBinds = inners.flatMap(_._2)
          } yield (
            GenPattern.Annotation(GenPattern.ListPat(innerPat), listA),
            innerBinds
          )

        case GenPattern.Annotation(p, tpe) =>
          // like in the case of an annotation, we check the type, then
          // instantiate a sigma type
          // checkSigma(term, tpe) *> instSigma(tpe, expect)
          for {
            patBind <- checkPat(p, tpe, reg)
            (p1, binds) = patBind
            // we need to be able to widen sigma into tpe, the whole
            // scrutinee's own type if this annotates it (see Var)
            _ <- subsCheck(
              underForAll.fold(sigma._1)(_.sigma),
              tpe,
              sigma._2,
              reg,
              Error.Direction.ExpectRight
            )
              .mapError { err =>
                contextualTypeError(
                  Error.MismatchSite.MatchPattern(
                    pat,
                    sigma._1,
                    tpe,
                    sigma._2,
                    reg
                  )
                )(err)
              }
          } yield (p1, binds)
        case GenPattern.PositionalStruct(nm, args) =>
          for {
            foundPatternType <- constructorPatternType(nm, reg)
            instParams <- instDataCon(nm, sigma._1, reg, sigma._2)
              .mapError { err =>
                contextualTypeError(
                  Error.MismatchSite.MatchPattern(
                    pat,
                    sigma._1,
                    foundPatternType,
                    sigma._2,
                    reg
                  )
                )(err)
              }
            params <- underForAll match {
              case None      => pure(instParams.map((_, None)))
              case Some(ufa) =>
                polyFieldTypes(nm, ufa, reg).map { views =>
                  instParams.zip(views).map {
                    case (_, Right(poly))  => (poly, None)
                    case (inst, Left(sub)) => (inst, sub)
                  }
                }
            }
            // we need to do a pattern linting phase and probably error
            // if the pattern arity does not match the arity of the constructor
            // but we don't want to error type-checking since we want to show
            // the maximimum number of errors to the user
            envs <- args.zip(params).parTraverse {
              // only a constructor pattern looks at the field's own fields;
              // a name for the field takes the one instantiation
              case (
                    p @ GenPattern.PositionalStruct(_, _),
                    (t, sub @ Some(_))
                  ) =>
                typeCheckPatternUnder(p, (t, reg), sub, reg)
              case (p, (t, _)) =>
                checkPat(p, t, reg)
            }
            pats = envs.map(_._1)
            bindings = envs.map(_._2)
          } yield (GenPattern.PositionalStruct(nm, pats), bindings.flatten)
        case u @ GenPattern.Union(h, t) =>
          (
            typeCheckPatternUnder(h, sigma, underForAll, reg),
            t.parTraverse(typeCheckPatternUnder(_, sigma, underForAll, reg))
          ).parMapN { case ((h, binds), neList) =>
            val pat = GenPattern.Union(h, neList.map(_._1))
            val allBinds = NonEmptyList(binds, (neList.map(_._2).toList))
            identicalBinds(u, allBinds, reg).as((pat, binds))
          }.flatten
      }
    }

    // Unions have to have identical bindings in all branches
    def identicalBinds(
        u: Pattern,
        binds: NonEmptyList[List[(Bindable, Type)]],
        reg: Region
    ): Infer[Unit] =
      binds.map(_.map(_._1)) match {
        case nel @ NonEmptyList(h, t) =>
          val bs = h.toSet
          val rest = t.map(_.toSet)
          if (rest.forall(_ == bs)) {
            val bm = binds.map(_.toMap)
            bs.toList.parTraverse_ { v =>
              val bmh = bm.head
              val bmt = bm.tail
              val tpe = bmh(v)
              bmt.parTraverse_ { m2 =>
                val tpe2 = m2(v)
                unifyType(tpe, tpe2, reg, reg, Error.Direction.ExpectLeft)
              }
            }
          } else fail(Error.UnionPatternBindMismatch(u, nel, reg))
      }

    // TODO: we should be able to derive a region for any pattern (https://github.com/johnynek/bosatsu/issues/132)
    def checkPat(
        pat: Pattern,
        sigma: Type,
        reg: Region
    ): Infer[(Pattern, List[(Bindable, Type)])] =
      typeCheckPattern(pat, (sigma, reg), reg)

    def constructorPatternType(
        consName: (PackageName, Constructor),
        reg: Region
    ): Infer[Type] =
      GetDataCons(consName, reg).map { case (args, _, _, tpeName) =>
        Type.applyAll(
          Type.TyConst(tpeName),
          args.map { case (tparam, _) => Type.TyVar(tparam) }
        )
      }

    /** To do this, Infer will need to know the names of the type constructors
      * in scope.
      *
      * Instantiation fills in all
      */
    def instDataCon(
        consName: (PackageName, Constructor),
        sigma: Type,
        reg: Region,
        sigmaRegion: Region
    ): Infer[List[Type]] =
      GetDataCons(consName, reg).flatMap {
        case (args, consExists, consParams, tpeName) =>
          val thisTpe = Type.TyConst(tpeName)

          // It seems like maybe we should be checking someting about the kinds
          // to see if this constructor is well kinded, but remember, this is
          // for a pattern match, where we have already type checked the scrutinee
          // and the type constructor is well-kinded by the checks done at kind
          // inference time.
          def loop(
              revArgs: List[(Type.Var.Bound, Kind.Arg)],
              leftKind: Kind,
              sigma: Type
          ): Infer[Map[Type.Var, Type]] =
            // A type alias applied to its arguments (`Box[Int]` with
            // `type Box[a] = Option[a]`) is read as its expansion: taking
            // the application apart first would leave the bare alias to
            // unify with the data type.
            GetEnv.flatMap { aliasEnv =>
              (revArgs, aliasEnv.normalizeAliasHead(sigma)) match {
                case (Nil, tpe) =>
                  for {
                    _ <- unifyType(
                      thisTpe,
                      tpe,
                      reg,
                      sigmaRegion,
                      Error.Direction.ExpectRight
                    )
                  } yield Map.empty
                case ((v0, k) :: vs, Type.TyApply(left, right)) =>
                  for {
                    rest <- loop(vs, Kind.Cons(k, leftKind), left)
                  } yield rest.updated(v0, right)
                case (_, t: Type.ForAll) =>
                  // we have to instantiate a rho type
                  instantiate(t)
                    .flatMap { faRho =>
                      // A forall with one of its own variables at the head
                      // of its body, as `forall a. a` has, leaves a meta
                      // there, which the constructor's type then solves.
                      // The value is of every type and so of this one, but
                      // the match that comes of it has the pattern on a
                      // scrutinee of type `forall a. a`, with nothing that
                      // says at which instance, and TypeValidator does not
                      // accept that tree. Outside any retry that is as it
                      // was. Inside the retry of a term at bounds, where a
                      // parameter can get the type `forall x. x` that
                      // nobody wrote, the pattern is refused: the retry
                      // fails, and the program is rejected as it was
                      // before there were retries, and not accepted with a
                      // tree that does not replay.
                      val headless = Type
                        .unapplyAll(aliasEnv.normalizeAliasHead(faRho))
                        ._1 match {
                        case Type.TyMeta(_) => true
                        case _              => false
                      }
                      if (headless && aliasEnv.underBounds)
                        fail(
                          Error.NotUnifiable(
                            thisTpe,
                            t,
                            reg,
                            sigmaRegion,
                            Error.Direction.ExpectRight
                          )
                        )
                      else loop(revArgs, leftKind, faRho)
                    }
                case ((v0, k) :: rest, _) =>
                  // (k -> leftKind)(k)
                  for {
                    left <- newMetaType(Kind.Cons(k, leftKind))
                    right <- newMetaType(k.kind)
                    // We need to be able to to widen the sigma into a tyapply
                    _ <- subsCheck(
                      sigma,
                      Type.TyApply(left, right),
                      reg,
                      sigmaRegion,
                      Error.Direction.ExpectRight
                    )
                    nextKind = Kind.Cons(k, leftKind)
                    rest <- loop(rest, nextKind, left)
                  } yield rest.updated(v0, right)
              }
            }
          val revArgs = args.reverse
          // for a covariant type, forall a. t[a] == t[forall a. a], so we push
          // foralls down before allocating metas that can only hold monotypes.
          // `pushDownForAllCovariant` only needs the kind of the root head it
          // rewrites. Here we only rewrite when sigma is headed by `thisTpe`;
          // all other heads are left unchanged.
          val kindOfThisTpe = Kind(args.map(_._2)*)
          val pushedTpe = Type.pushDownForAllCovariant(
            sigma,
            {
              case tc: Type.TyConst if tc == thisTpe => Some(kindOfThisTpe)
              case _                                 => None
            }
          )
          loop(revArgs, Kind.Type, pushedTpe)
            .flatMap { env =>
              consExists
                .traverse { case (b, ka) =>
                  // the hidden type is chosen by the matched value, whose
                  // type is the data type applied to the types in env
                  newPatternSkolem(b, ka.kind, env.values.toList)
                    .map(sk => (b, Type.TyVar(sk)))
                }
                .map { skolemSubs =>
                  val fullSub = env ++ skolemSubs.toMap[Type.Var, Type]
                  consParams.map(Type.substituteVar(_, fullSub))
                }
            }
      }

    def inferSigma[A: HasRegion](e: Expr[A]): Infer[TypedExpr[A]] =
      inferSigmaMeta(e, None)

    // invariant: if meta.isDefined then e is not Expr.Annotated
    def inferSigmaMeta[A: HasRegion](
        e: Expr[A],
        meta: Option[(Identifier, Type.TyMeta, Region)]
    ): Infer[TypedExpr[A]] = {
      def recursiveBindingRegion(expr: Expr[A]): Region =
        expr match {
          case Expr.Lambda(_, result, _) =>
            region(expr) - region(result)
          case _ =>
            region(expr)
        }

      def unifySelf(rho: Type.Rho): Infer[Map[Name, Type]] =
        meta match {
          // quantify only looks for metas and free type variables in the
          // environment, so the closed types can be left out.
          case None             => getOpenEnv
          case Some((nm, m, r)) =>
            (unifyRho(
              rho,
              m,
              recursiveBindingRegion(e),
              r,
              Error.Direction.ExpectRight
            ) *> getOpenEnv).map { envTys =>
              // we have to remove the recursive binding from the environment
              envTys - ((None, nm))
            }
        }

      /** if meta is Some, it is because it recursive, but those are almost
        * always functions, so we can at least fix the arity of the function.
        */
      val init: Infer[Unit] =
        meta match {
          case Some((_, tpe, rtpe)) =>
            def maybeUnified(e: Expr[A]): Infer[Unit] =
              e match {
                case Expr.Lambda(args, res, _) =>
                  unifyFnRho(
                    args.length,
                    tpe,
                    rtpe,
                    region(e) - region(res),
                    Error.Direction.ExpectRight
                  ).void
                case _ =>
                  // we just have to wait to infer
                  unit
              }

            maybeUnified(e)
          case None => unit
        }

      for {
        _ <- init
        (rho, expTyRho) <- inferRho(e)
        q <- quantify(unifySelf(expTyRho), rho)
      } yield q
    }

    def quantify[A](
        env: Infer[Map[Name, Type]],
        term: TypedExpr[A]
    ): Infer[TypedExpr[A]] =
      for {
        e <- env
        zonked <- zonkTypedExpr(term)
        q <- TypedExpr.quantify(e, zonked, readMeta, writeMeta)
      } yield q

    // allocate this once and reuse. Callers only look for metas and free type
    // variables in these types, so closed types are left out (see Env.openVars).
    private val envTypes = getOpenEnv.map(_.values.toList)

    // the position of each meta's first appearance in t
    private def metaPositions(t: Type): SortedMap[Type.Meta, Int] = {
      def loop(
          t: Type,
          acc: SortedMap[Type.Meta, Int]
      ): SortedMap[Type.Meta, Int] =
        t match {
          case Type.TyMeta(m) =>
            if (acc.contains(m)) acc else acc.updated(m, acc.size)
          case Type.TyApply(on, arg) => loop(arg, loop(on, acc))
          case Type.ForAll(_, in)    => loop(in, acc)
          case Type.Exists(_, in)    => loop(in, acc)
          case _                     => acc
        }

      loop(t, SortedMap.empty)
    }

    /** Bind the existential metas that skolemizing a checked type introduced.
      *
      * An unsolved meta means the term checks for any witness, so it becomes a
      * variable bound by a `Generic`. A solved meta has a witness that subterms
      * were typed against, for instance an `Int` literal checked against the
      * meta, so the witness stays in the term and an `Annotation` hides it
      * behind an existential, recording it as evidence. Writing a bound
      * variable over a solved meta would leave those subterms typed against the
      * witness inside a term typed against the variable.
      *
      * `rho` is the type the term was checked against. The annotation is that
      * type when the term has it once the witnesses are filled in. Checking can
      * give a term another type, for instance a match that repacks an
      * existential from a pattern, and then the annotation only hides the metas
      * the term's own type refers to.
      */
    def quantifyMetas(
        metas: List[Type.TyMeta],
        rho: Type.Rho
    ): FunctionK[TypedExpr, [X] =>> Infer[TypedExpr[X]]] =
      NonEmptyList.fromList(metas.filter(_.toMeta.existential)) match {
        case None =>
          new FunctionK[TypedExpr, [X] =>> Infer[TypedExpr[X]]] {
            def apply[A](fa: TypedExpr[A]): Infer[TypedExpr[A]] = pure(fa)
          }
        case Some(nel) =>
          // these metas are opaque to zonkType, so make them visible here
          val zFn = Type.zonk(
            nel.iterator.map(_.toMeta).to(SortedSet),
            readMeta,
            writeMeta
          )
          def witnessOf(m: Type.TyMeta): Infer[Option[Type]] =
            readMeta(m.toMeta).flatMap {
              case None    => pure(None)
              case Some(_) => Type.zonkMeta(m)(zFn).map(Some(_))
            }

          new FunctionK[TypedExpr, [X] =>> Infer[TypedExpr[X]]] {
            def apply[A](fa: TypedExpr[A]): Infer[TypedExpr[A]] =
              for {
                // fa is zonked and these metas are opaque, so both types still
                // refer to them
                checkedRho <- zonkType(rho)
                checkedFilled <- Type.zonkMeta(checkedRho)(zFn)
                termFilled <- Type.zonkMeta(fa.getType)(zFn)
                shape =
                  if (termFilled.sameAs(checkedFilled)) checkedRho
                  else fa.getType
                pos = metaPositions(shape)
                witnesses <- nel.toList.traverse(witnessOf)
                // a solved meta needs a binder only where the annotation
                // refers to it. Name the binders in the order they appear,
                // which is the order normalization names them, so renaming
                // them later can't move a hidden witness onto another binder.
                binders = nel.toList
                  .zip(witnesses)
                  .filter { case (m, w) => w.isEmpty || pos.contains(m.toMeta) }
                  .sortBy { case (m, _) =>
                    pos.getOrElse(m.toMeta, Int.MaxValue)
                  }
                used = fa.allBound ++ Type.freeBoundTyVars(
                  checkedRho :: witnesses.flatten
                )
                aligned = Type.alignBinders(binders, used)
                unsolved = aligned.collect { case ((m, None), n) => (m, n) }
                _ <- unsolved.traverse_ { case (m, n) =>
                  writeMeta(m.toMeta, Type.Tau.tauVar(n))
                }
                // a witness can mention the unsolved metas we just wrote
                hidden <- aligned.traverseFilter {
                  case ((m, Some(_)), n) =>
                    witnessOf(m).map(_.map(w => (n, (m.toMeta.kind, w))))
                  case ((_, None), _) =>
                    pure(None)
                }
                te <- TypedExpr.zonkMeta(fa)(zFn)
                packed <- NonEmptyList.fromList(hidden) match {
                  case None =>
                    pure(te)
                  case Some(hiddenNel) =>
                    import SubtypeProof.Derivation.{ExistsRight, Same}
                    val varOf: SortedMap[Type.Meta, Type.Tau] =
                      aligned.iterator
                        .map { case ((m, _), n) =>
                          (m.toMeta, Type.Tau.tauVar(n))
                        }
                        .to(SortedMap)
                    val binders = hiddenNel.map { case (n, (k, _)) => (n, k) }
                    val body = Type.zonkMeta[Id](shape)(varOf.get)
                    val coerce = Type.exists(binders, body)
                    val witnesses = hiddenNel.map(_._2._2)
                    // shape is the term's type with these metas in it, or a
                    // type that is the same once they are filled in. So the
                    // body at the witnesses is the type the term has now,
                    // and Same is the whole premise.
                    pure(
                      TypedExpr.Annotation(
                        te,
                        coerce,
                        TypedExpr.SubtypeEvidence(ExistsRight(witnesses, Same))
                      )
                    )
                }
              } yield TypedExpr.quantVars(
                forallList = Nil,
                existList = unsolved.map { case (m, n) =>
                  (n, m.toMeta.kind)
                },
                packed
              )
          }
      }

    /** Check t against the sigma type tpe: skolemize tpe, check t against the
      * resulting rho, then check that none of the skolems escaped into the
      * environment.
      *
      * The escape check has to come after t is checked, because checking t can
      * solve a meta in the environment to one of them. In
      * `x -> (x: forall a. a -> a)` the lambda argument x has a meta type, and
      * checking x against `sk -> sk` solves that meta to `sk -> sk`, so the
      * lambda's type would mention the skolem.
      *
      * The existential metas can't escape: t is checked in a scope of their own
      * (see Type.Meta). In `x -> (x: exists a. a)` checking x against the
      * existential meta solves that meta to x's meta, which becomes the hidden
      * witness, and the lambda gets `forall b. b -> exists a. a`.
      *
      * A meta only holds a tau, so where t's type needs a witness no meta can
      * hold, it is read off t's type first (see quickLookWitnesses).
      */
    def checkSigma[A: HasRegion](t: Expr[A], tpe: Type): Infer[TypedExpr[A]] =
      GetEnv.flatMap { env =>
        def check: Infer[TypedExpr[A]] =
          quickLookWitnesses(env, t, tpe) match {
            case Some((ex, witnessed)) =>
              // The quick look supplies a body for the existential. Check
              // the term against it before packing the chosen witnesses.
              val regionT = region(t)
              for {
                te <- checkSigmaSkolemized(t, witnessed)
                co <- subsCheck(
                  witnessed,
                  ex,
                  regionT,
                  regionT,
                  Error.Direction.ExpectRight
                )
                checked <- co(te)
              } yield checked
            case None =>
              checkSigmaSkolemized(t, tpe)
          }

        // A name can already refer to a package. Try the closed subtype
        // judgment first, so an open followed by a pack stays in one proof.
        // Checking against the body is needed when the expected type would
        // otherwise depend on the hidden witness of this particular value.
        t match {
          case Expr.Match(_, _, _) | Expr.Let(_, _, _, _, _) =>
            tpe match {
              case rho: Type.Rho if env.existsAtRoot(rho).nonEmpty =>
                // Each branch builds a package. Opening the expected
                // existential before entering the match would merge the
                // branch witnesses into a single unknown type.
                //
                // A let goes the same way, because its body may be such a
                // match: `y = 1` in front of an `if` whose branches hide
                // different types. The let rule checks the body against
                // the type the let is checked against, so the existential
                // reaches the match unopened.
                //
                // This gives a let no way of being checked that it did not
                // have already. checkBranch checks a branch body against
                // the type of its match (`checkRho(branch.expr, resT)`), so
                // a let that is the body of a branch has always been checked
                // against an existential at the root this way. Whatever
                // term the let ends in is checked as it would be there: a
                // name packs where it is used, an application or a lambda
                // goes to checkExistsRoot, a match checks each branch.
                checkRho(t, WeakPrenex.existential(rho))
              case Type.ForAll(vars, rho) if env.existsAtRoot(rho).nonEmpty =>
                // The same under the leading foralls: skolemize only those,
                // so each branch still builds its own package of the
                // existential. Skolemizing the existential too would make
                // its variable a meta, which a branch would solve to the
                // hidden type of a package of its own, made just for that.
                checkUnderForalls(t, tpe, vars) { skols =>
                  checkRho(
                    t,
                    WeakPrenex.existential(Type.substituteRhoVar(rho, skols))
                  ).widen
                }
              case _ =>
                check
            }
          case Expr.Local(_, _) | Expr.Global(_, _, _)
              if env.existsAtRoot(tpe).nonEmpty =>
            maybeSimple(t).getOrElse(check).flatMap { term =>
              if (env.existsAtRoot(term.getType).isEmpty) check
              else if (term.getType.sameAs(tpe)) pure(term)
              else {
                val at = region(t)
                val pack = for {
                  draft <- deriveSubtype(
                    term.getType,
                    tpe,
                    at,
                    at,
                    Error.Direction.ExpectRight
                  )
                  proof <- annotationProof(draft, term.getType, tpe)
                } yield TypedExpr.Annotation(
                  term,
                  tpe,
                  TypedExpr.SubtypeEvidence(proof)
                )

                pack.recoverWithReset(_ => check)
              }
            }
          case _ =>
            check
        }
      }

    /** The existential at the root of tpe, if any, and its body with witnesses
      * for its variables in it, if they are worth committing to.
      *
      * skolemize makes a meta for each variable of the existential, and t
      * solves them to its witnesses. But a meta can't hold `Int -> Poly`, for
      * `type Poly = forall a. a -> a`, so checking `ip: Inv[Int -> Poly]`
      * against `exists a. Inv[a]` that way fails. So as for an application's
      * type parameters (see quickLookApply), a witness is guessed from the type
      * a quick look reads off t (quickLookType), at the places the variable has
      * in the body. The guesses for each variable must be the same type,
      * spelled the same way, and they are only worth it where skolemize's metas
      * can fail (worthCommitting). No check here expands an alias, which can
      * take time exponential in the size of a type (see
      * Env.isTauThroughAliases).
      *
      * A witness that names an exists (Env.namesExists) is left to the metas,
      * which unpack an existential in t's type and pack its hidden type, so t's
      * type `exists b. b` is not the witness for `exists a. a`. Such a witness
      * can also come from a quick look at an application whose guess is too
      * big, where the general path finds one of its instances (see
      * quickLookOrElse): `both(ef, (x -> x)(fp))` gets the type
      * `((exists a. (a, a -> Int)) -> Int, (exists a. (a, a -> Int)) -> Int)`
      * from ef, and checked against `exists c. (c -> Int, c -> Int)` it needs
      * `c := (Int, Int -> Int)`. A witness without an exists is only worth it
      * where the metas would have to hold it, or a supertype of it, and can't,
      * so they fail.
      *
      * t is then checked against the body with the witnesses in it, so the
      * checker decides, and a wrong guess makes the check fail. A guess is a
      * part of t's type reached without passing a binder, so it is well scoped,
      * and subsCheck checks its kind when it packs it.
      */
    private def quickLookWitnesses[A](
        env: Env,
        t: Expr[A],
        tpe: Type
    ): Option[(Type.Exists, Type)] =
      for {
        ex <- env.existsAtRoot(tpe)
        tType <- quickLookType(env, t, quickLookDepth)
        vars = ex.vars.map(_._1)
        guesses = quickLookGuesses(
          env,
          vars.toList.toSet,
          ex.in,
          tType,
          Variance.co
        )
        byVar <- vars.traverse { v =>
          guesses.filter(_.param === v) match {
            case gs @ (g :: rest)
                if !env
                  .namesExists(g.tpe) && rest.forall(_.tpe.sameAs(g.tpe)) =>
              Some((v: Type.Var, g.tpe, gs))
            case _ =>
              None
          }
        }
        if byVar.exists { case (_, _, gs) => worthCommitting(env, gs) }
        witnesses = byVar.toList.iterator.map { case (v, w, _) => (v, w) }.toMap
      } yield (ex, Type.substituteVar(ex.in, witnesses))

    /** Pack a uniform witness outside the universals nested in the target.
      * Generalizing after the pack would move those universals outside the
      * existential, which would forget that the witness is uniform.
      *
      * The target can also be `forall outer. exists ...`, skolemized to the
      * skolems `outer`: the pack is then of the existential with `outer` for
      * its variables, and `outer` are generalized around it, so the term has
      * the target's own type. Generalizing every skolem at the root instead
      * would give it the weaker `forall outer, inner. exists ...`.
      *
      * The arguments are what checkSigmaSkolemized has once it has skolemized
      * `target` (WeakPrenex.skolemize) and checked the term against the rho
      * that left. With target `exists vs. B` or `forall os. exists vs. B`:
      *   - `outer` are the skolems for os, and there are none for the first
      *     form.
      *   - `metas` are the existential metas for vs, in the order of vs.
      *     skolemize makes one for each variable, except for one it moves into
      *     the result of a function type: that one is still an exists there and
      *     has no meta.
      *   - `skols` are the skolems for the foralls on covariant paths of B
      *     (Skolemized.innerSkols). No witness mentions one
      *     (checkWitnessesFree, which the caller has run).
      *   - `te` is the term. Its type is the rho: B with `metas` for vs, and
      *     with those foralls no longer written and `skols` for their
      *     variables. It is zonked, which leaves existential metas in place.
      *
      * None when the target does not have this shape or the pack does not fit
      * (see pack). No meta has been written then, and the caller binds the
      * metas with quantifyMetas and generalizes every skolem at the root.
      */
    private def packBeforeMovingForalls[A](
        target: Type,
        outer: List[Type.Var.Skolem],
        metas: List[Type.TyMeta],
        skols: List[Type.Var.Skolem],
        te: TypedExpr[A]
    ): Infer[Option[TypedExpr[A]]] = {
      // the existential to pack, with the outer skolems in it
      val opened: Option[Type.Exists] =
        (target, NonEmptyList.fromList(outer)) match {
          case (ex: Type.Exists, None) => Some(ex)
          case (Type.ForAll(vars, ex: Type.Exists), Some(outerNel))
              if vars.length == outerNel.length =>
            // a skolem names no bound variable, so none can be captured
            val toSkolems = vars.iterator
              .map(_._1: Type.Var)
              .zip(outerNel.iterator.map(Type.TyVar(_): Type.Rho))
              .toMap
            Some(Type.substituteExistsVar(ex, toSkolems))
          case _ => None
        }

      /** Pack te at `exists vars. in`. Each variable comes with the meta
        * skolemize made for it, so there is exactly one meta for each binder of
        * the existential that is packed. `foralls` are the skolems for the
        * foralls under it.
        *
        * Why the result has the type `exists vars. in`. Write ws for the
        * witnesses of the variables and R for te's type:
        *
        *   1. No witness is chosen here. A witness is what checking te solved
        *      the variable's meta to, so R is `in` at ws, with the foralls of
        *      `in` not written and `foralls` for their variables. For a meta
        *      that checking left unsolved, see 5.
        *   2. `foralls` can be generalized: te was checked with them rigid, no
        *      witness mentions one (checkWitnessesFree), and the caller fails
        *      if one is free in the environment (checkEscapeSkols). So `body`
        *      has the type `forall as. R`.
        *   3. `forall as. R` is `in` at ws (`witnessed`) with its foralls
        *      written at the root. skolemize takes a forall only from a
        *      covariant position, which it can move out of, so the two are one
        *      type (SubtypeProof.prenexEquivalent), and the proof says so with
        *      Rebase. Both have the same ws in the same places, so the test
        *      does not depend on what the witnesses are, and it can't fail
        *      because a witness is the wrong one. It compares the way checkRho
        *      wrote te's type with the way the target is written. It is a
        *      guard: no test and no judgment of the subtype hunt makes it fail.
        *      The proof below would not replay if the two were not one type, so
        *      then there is no pack, and the caller's fallback gives the weaker
        *      type.
        *   4. `in` at ws is below `exists vars. in` (ExistsRight) when each
        *      witness has the kind of its variable and is in scope here. A meta
        *      is only solved to a type its kind accepts (unifyUnboundVar). A
        *      witness can name a skolem of `outer`, which is generalized around
        *      the pack, and none of `foralls` (2).
        *   5. Checking te put no constraint on a meta it left unsolved, and no
        *      type outside the meta's scope refers to it (see Type.Meta), so
        *      every use of it is in te. The derivation of te's type then holds
        *      with any type of the meta's kind in its place, and so with a new
        *      variable t: that is generalization, as quantifyMetas does for an
        *      unsolved meta. The pack with t as the witness is wrapped in
        *      `exists t: k`, which says that some type of kind k gives the term
        *      the target's type. Every kind has a type:
        *      `struct W[a: -*, b: -*](n: Int)` is one of kind `-* -> -* -> *`,
        *      and a struct can be declared with any parameters. Such a type
        *      need not be in scope, or be declared at all: declaring it changes
        *      nothing about how the program runs, so a program that checks with
        *      it in scope is sound without it. So no type in scope is looked
        *      for, which would make what checks depend on the imports.
        *
        * TypeValidator replays this without inference: t is a type of kind k in
        * scope under its binder, and the proof is checked with t as the
        * witness.
        */
      def pack(
          vars: NonEmptyList[((Type.Var.Bound, Kind), Type.TyMeta)],
          in: Type.ExistsBody,
          foralls: NonEmptyList[Type.Var.Skolem]
      ): Infer[Option[TypedExpr[A]]] = {
        val ex = Type.exists(vars.map(_._1), in)
        for {
          solutions <- vars.traverse { case (_, m) =>
            zonkThroughAll(m.toMeta).map((m, _))
          }
          env <- GetEnv
          zonked <- TypedExpr.zonkMeta(te)(zonkThroughAll)
          // An unsolved meta stands for its own witness until the pack is
          // known to fit: with no pack, the caller has to find it unsolved.
          witnesses = solutions
            .map { case (m, sol) => sol.getOrElse(Type.Tau(m)) }
            .widen[Type]
          witnessed = SubtypeProof.substitute(ex.vars, in, witnesses)
          body = unskolemize(foralls)(zonked)
          res <-
            if (
              SubtypeProof.prenexEquivalent(
                body.getType,
                witnessed,
                env.getKindOpt,
                inspectForall(env)
              )
            ) {
              import SubtypeProof.Derivation.{ExistsRight, Rebase, Same}
              // body has the foralls at its root and witnessed has
              // them where the target does, so the two are spelled
              // differently and the proof says which one it is about
              val packed: TypedExpr[A] = TypedExpr.Annotation(
                body,
                ex,
                TypedExpr.SubtypeEvidence(
                  ExistsRight(witnesses, Rebase(witnessed, Same))
                )
              )
              val unsolved = solutions.toList.collect { case (m, None) => m }
              val bound =
                if (unsolved.isEmpty) pure(packed)
                else {
                  // The new variables (5) have names nothing in the term
                  // uses or binds, so their binder captures nothing. A
                  // binder put around this term later is named apart from
                  // every name in it (unskolemize, TypedExpr.quantify).
                  val named = Type.alignBinders(unsolved, packed.allBound)
                  named.traverse_ { case (m, n) =>
                    writeMeta(m.toMeta, Type.Tau.tauVar(n))
                  } *>
                    // the metas are in the types of body and in the proof
                    TypedExpr
                      .zonkMeta(packed)(zonkThroughAll)
                      .map(
                        TypedExpr.quantVars(
                          forallList = Nil,
                          existList =
                            named.map { case (m, n) => (n, m.toMeta.kind) },
                          _
                        )
                      )
                }
              bound.map(b =>
                Some(NonEmptyList.fromList(outer).fold(b)(unskolemize(_)(b)))
              )
            } else pureNone
        } yield res
      }

      (opened, NonEmptyList.fromList(skols)) match {
        // With no forall under the existential there is nothing to keep the
        // pack inside of, and quantifyMetas packs at the root. With fewer
        // metas than variables, skolemize moved a variable into a function
        // result, and there is no meta to read its witness from. Otherwise
        // the metas are in the order of the variables, so zip gives each
        // variable its own.
        case (Some(ex), Some(foralls)) if metas.length == ex.vars.length =>
          // A binder the body does not use needs no witness. So pack at
          // the existential without such binders, which is the same type.
          val used = Type.freeBoundTyVars(ex.in :: Nil).toSet
          val kept =
            ex.vars.toList.zip(metas).filter { case ((v, _), _) => used(v) }
          NonEmptyList.fromList(kept) match {
            case None          => pureNone
            case Some(keptNel) => pack(keptNel, ex.in, foralls)
          }
        case _ => pureNone
      }
    }

    /** `te`, which was checked against `tpe` with what each call hides moved
      * into the function's result (skolemize with `perCall`), as a term of type
      * `tpe`. This fails if there is no proof that it is one.
      *
      * `exists a. Bool -> (a -> Int)` is checked that way as
      * `Bool -> exists a. (a -> Int)`, so each call of the function can hide a
      * type of its own. That is checking against the same type. One way holds
      * for any existential: a type hidden once can be hidden again by each
      * call. The other way has a witness for `a` that fits every call:
      * `exists x. x` where `a` is covariant, since every type is below it, and
      * `forall x. x` where `a` is contravariant, since it is below every type.
      * Where `a` occurs both ways there is no such witness, the two types
      * differ, and skolemize does not move it.
      *
      * So `te` has the type `tpe` stands for, written with the existential in
      * the result. The spellings can compare equal after alias expansion
      * (prenexEquivalent), for example when the alias drops the moved variable.
      *
      * When it stays contravariant, the spellings differ. What uses `te` next
      * would compare its type with `tpe` by the ordinary rules, which look for
      * one type that every call hides. In this case `te` is annotated at `tpe`
      * with the proof deriveSubtypeOrBound finds, whose fallback can use the
      * witness above when the declared type has a root existential and all its
      * binders admit bounds. `t` is the term `te` was made from and gives the
      * error region.
      */
    private def atDeclared[A: HasRegion](
        t: Expr[A],
        tpe: Type,
        te: TypedExpr[A]
    ): Infer[TypedExpr[A]] =
      GetEnv.flatMap { env =>
        val actual = te.getType
        if (
          actual.sameAs(tpe) || SubtypeProof.prenexEquivalent(
            actual,
            tpe,
            env.getKindOpt,
            inspectForall(env)
          )
        )
          pure(te)
        else {
          val at = region(t)
          for {
            draft <- deriveSubtypeOrBound(actual, tpe, at, at)
            proof <- annotationProof(draft, actual, tpe)
          } yield TypedExpr.Annotation(
            te,
            tpe,
            TypedExpr.SubtypeEvidence(proof)
          )
        }
      }

    /** checkSigma, with a meta for each variable of an existential.
      *
      * The term is checked with each such variable as one type that the whole
      * term hides (checkSkolemized). A meta holds one type with no quantifier,
      * and that is not enough where the term hides a type of its own in each of
      * several places (issue 2586):
      *
      * {{{
      * def pick(b: Bool) -> exists a. (a -> Int):
      *   if b: (x: Int) -> x
      *   else: (_: String) -> 0
      *
      * main: exists a. Bool -> (a -> Int) = pick
      * pair: exists a. (a -> Int, a -> Int) = (pick(True), pick(False))
      * }}}
      *
      * No one type is what both calls of pick hide. So where the first check
      * fails over hidden types, the term is checked again, in two ways
      * (retryTerm, which says when, and what a nest of these costs):
      *
      *   - First, where the type is an existential over a function type whose
      *     result has one of its variables contravariantly, with that variable
      *     hidden by each call of the function instead (canHidePerCall): `main`
      *     is checked against `Bool -> exists a. (a -> Int)`, and then proved
      *     to have the declared type (atDeclared). The body of the function is
      *     then checked with a type of its own for `a`, as it is for any other
      *     existential, which is the most a term can be given to go on.
      *   - Then against the type with the variables of the existential at their
      *     bounds (checkAtBounds): `forall x. x` is below whatever a call of
      *     pick hides, so each part of `pair` is a `(forall x. x) -> Int`. This
      *     is the one that does not need the hidden type to be in a function's
      *     result, and reads how the variable occurs in the whole type,
      *     whatever it is written as: under an alias, or with another
      *     existential in the result.
      *
      * Outside any retry the first check is always the one tried first, so a
      * term it accepts is typed exactly as it was before there were others.
      * Inside a retry, a term that needed one of the other two before is
      * checked that way at once (retryTerm).
      *
      * In the retry that moves what each call hides (RetryScope.PerCall), every
      * term is checked that way at once: the first check of a term in there is
      * against the type as that retry reads it.
      *
      * Being ready to check again has a cost of its own: the state has to be
      * kept so the first check can be undone, and a check inside many of those
      * pays for each (RefSpace.State.Fork). A list literal of n items is a nest
      * n deep, and has to stay linear. So the state is kept only for a type
      * with an existential at its root that has a variable of kind `*`
      * (rootExistential). A term checked against such a type has its parts
      * checked against the type under the existential, so these nest as deep as
      * terms with such types are written inside each other, and not as deep as
      * a list is long: the items of a list of packages are each checked against
      * the existential, one after the other.
      */
    private def checkSigmaSkolemized[A: HasRegion](
        t: Expr[A],
        written: Type
    ): Infer[TypedExpr[A]] =
      GetEnv.flatMap { env =>
        // skolemize turns the leading exists block into metas and skolemizes
        // the foralls under it, and packBeforeMovingForalls packs in that
        // shape again. A binder nothing uses can split a block, as u does in
        // `exists a. forall u. exists b. forall c. T`, which is
        // `exists a, b. forall c. T`, so check against the type without them.
        val tpe = Type.dropUnusedPrefixBinders(written).getOrElse(written)
        val scope = env.retryScope
        val perCallScope = scope == RetryScope.PerCall
        val ordinary = checkSkolemized(t, written, tpe, perCall = perCallScope)
        rootExistential(tpe) match {
          case Some(root) if scope.retriesTerms =>
            val site = env.siteOf(RetrySite.Kind.Existential, region(t))
            // `check`, which is this check of `t` made the way `how`: a
            // check of `t` against another existential inside it is a
            // site of its own (see RetrySite)
            def made(
                how: Option[RetryAttempt],
                check: Infer[TypedExpr[A]]
            ): Infer[TypedExpr[A]] =
              InSite(site.copy(within = site.within :+ how), check)
            def attempt(
                how: RetryAttempt,
                scope: RetryScope,
                check: Infer[TypedExpr[A]]
            ) =
              (how, made(Some(how), InRetry(scope, check)))

            retryTerm(site, made(None, ordinary)) {
              val perCall =
                if (!perCallScope && canHidePerCall(root, env))
                  attempt(
                    RetryAttempt.PerCall,
                    RetryScope.PerCall,
                    checkSkolemized(t, written, tpe, perCall = true)
                  ) :: Nil
                else Nil
              perCall ::: checkAtBounds(t, tpe, root, env).map {
                case (which, check) =>
                  attempt(
                    RetryAttempt.AtBounds(which),
                    RetryScope.AtBounds,
                    check
                  )
              }
            }
          case _ => ordinary
        }
      }

    /** Whether skolemize with `perCall` moves a variable of `tpe` that it does
      * not move without (WeakPrenex.hidesPerCall), so that the two checks of
      * checkSigmaSkolemized differ.
      *
      * This has to agree with skolemize, so it takes the type apart the same
      * way (Type.splitQuantifiers) and asks the same question. The one
      * difference is that skolemize has made skolems of the universals by then,
      * which carry their kinds, where here they are still bound variables that
      * `env` knows nothing of. So their kinds are read from their binders:
      * under `forall f: -* -> *`, the `a` of `f[a] -> Int` is covariant.
      *
      * `root` is the parts of the type (rootExistential), which has to be
      * without unused binders, as checkSigmaSkolemized makes it
      * (Type.dropUnusedPrefixBinders). Then no variable of the existential has
      * the name of a universal: that universal would be shadowed in the body,
      * and so unused.
      */
    private def canHidePerCall(root: RootExistential, env: Env): Boolean = {
      val kindOf = Type.kindUnder(root.univ, env.getKindOpt)
      root.exists.exists { case (b, k) =>
        WeakPrenex.hidesPerCall(b, k, root.body, kindOf)
      }
    }

    /** The existential at the root of a type, under the foralls at its root:
      * for `forall us. exists vs. body`, `univ` is us (and can be empty),
      * `exists` is vs and `body` is body.
      */
    private case class RootExistential(
        univ: List[(Type.Var.Bound, Kind)],
        exists: NonEmptyList[(Type.Var.Bound, Kind)],
        body: Type
    )

    /** `tpe` as a RootExistential, when it is one with a variable of kind `*`,
      * which is the only kind of variable that has a bound or that each call of
      * a function can hide for itself (canHidePerCall). This is cheap, and
      * decides whether checkSigmaSkolemized keeps the state it would need to
      * check a term again.
      */
    private def rootExistential(tpe: Type): Option[RootExistential] =
      tpe match {
        case _: (Type.ForAll | Type.Exists) =>
          val (univ, exists, body) = Type.splitQuantifiers(tpe)
          NonEmptyList
            .fromList(exists)
            .filter(_.exists(_._2.isType))
            .map(RootExistential(univ, _, body))
        case _ => None
      }

    /** Check `t` against `tpe`, which is `forall vars. body`, with a skolem for
      * each of `vars`: `check` checks it against `body` with them, given the
      * substitution of each skolem for its variable. The skolems are
      * generalized again, so the term has the type `tpe`, and it is an error
      * for one to be free in the environment by then.
      */
    private def checkUnderForalls[A: HasRegion](
        t: Expr[A],
        tpe: Type,
        vars: NonEmptyList[(Type.Var.Bound, Kind)]
    )(
        check: Map[Type.Var, Type.Rho] => Infer[TypedExpr[A]]
    ): Infer[TypedExpr[A]] =
      for {
        skols <- vars.traverse { case (b, k) =>
          newSkolemTyVar(b, k, existential = false)
        }
        // a skolem names no bound variable, so none can be captured
        te <- check(
          vars.iterator
            .map(_._1)
            .zip(skols.iterator.map(Type.TyVar(_)))
            .toMap[Type.Var, Type.Rho]
        )
        // zonk before unskolemizing, as checkSkolemized does: a meta in te
        // may be solved to one of skols, which would otherwise come back
        // free outside the Generic binding it
        zte <- zonkTypedExpr(te)
        regionT = region(t)
        res <- checkEscapeSkols[TypedExpr[A]](
          skols.toList,
          tpe,
          envTypes,
          zte,
          Error.NotPolymorphicEnough(tpe, t, _, regionT)
        )((te, nel) => unskolemize(nel)(te))
      } yield res

    /** The check of `t` against `tpe` with the variables of `root`, the
      * existential at the root of `tpe`, at their bounds: once for each way to
      * put them there (boundChoices). `env` is the environment of the check.
      *
      * Take `tpe` to be `exists vs. body` first, and a choice of witnesses ws
      * for some of vs. Write `at` for `body` with ws in place of their
      * variables, under an exists of the variables that are still solved for.
      * The term is checked against `at` as against any type (checkSigma), and a
      * term of type `at` has the type `tpe`: `at` is `body` at ws, which packs
      * into `tpe` (ExistsRight). That is sound for any witnesses of the
      * variables' kinds, and a bound has kind `*`, as its variable does. The
      * typed term is annotated at `tpe` with that proof (boundsProof), since
      * `at` is not a spelling of `tpe` that the rest of inference takes for it.
      *
      * Under foralls, `forall us. exists vs. body`, the same is done with a
      * skolem for each of us, which are then generalized again, as checkSigma
      * does for a match against such a type. `tpe` is without unused binders
      * (see checkSigmaSkolemized), so none of vs has the name of one of us:
      * that one would be shadowed in body, and unused.
      *
      * A choice that changes nothing is left out: `exists a. a` at
      * `a := exists x. x` is itself. So `at` always has fewer existential
      * variables of kind `*` in its quantifier prefix than `tpe` has, which is
      * why checking `t` against `at` can come back here and still end.
      */
    private def checkAtBounds[A: HasRegion](
        t: Expr[A],
        tpe: Type,
        root: RootExistential,
        env: Env
    ): List[(BoundChoice, Infer[TypedExpr[A]])] = {
      // the variances under the foralls of the root, whose kinds `env`
      // knows nothing of: under `forall f: -* -> *`, the `a` of
      // `f[a] -> Int` is covariant
      val kindOf = Type.kindUnder(root.univ, env.getKindOpt)
      boundChoices(root.exists, root.body, kindOf, least = false).flatMap {
        case (which, choice) =>
          val chosen = root.exists.toList.zip(choice.toList)
          val witnesses = chosen.collect { case ((b, _), Some(w)) =>
            (b: Type.Var, w)
          }.toMap
          val solvedFor = chosen.collect { case (bk, None) => bk }
          // `body` at the witnesses. A witness is a closed type, so no
          // binder of body captures anything in it.
          def atBounds(body: Type): Type =
            Type.exists(solvedFor, Type.substituteVar(body, witnesses))
          // `t` at `exists vs. body`, checked against body at the witnesses
          def packed(body: Type): Infer[TypedExpr[A]] = {
            val at = atBounds(body)
            val target = Type.exists(root.exists, body)
            for {
              te <- checkSigma(t, at)
              draft <- boundsProof(
                te.getType,
                at,
                root.exists,
                choice,
                region(t)
              )
              proof <- annotationProof(draft, te.getType, target)
            } yield TypedExpr.Annotation(
              te,
              target,
              TypedExpr.SubtypeEvidence(proof)
            )
          }
          // every choice has a witness for some variable, so the two are the
          // same type only where that witness is its variable's whole body
          if (atBounds(root.body).sameAs(Type.exists(root.exists, root.body)))
            Nil
          else
            (
              which,
              NonEmptyList.fromList(root.univ) match {
                case None       => packed(root.body)
                case Some(univ) =>
                  checkUnderForalls(t, tpe, univ)(skols =>
                    packed(Type.substituteVar(root.body, skols.widen[Type]))
                  )
              }
            ) :: Nil
      }
    }

    /** The proof that `actual` is below `exists vs. body`, where `exists` is
      * vs. `at` is `body` with the witnesses of `choice` for the variables it
      * has one for, in the order of vs, under an exists of the others, and
      * `actual` is the type of a term that was checked against `at`. `region`
      * is where an error is reported.
      *
      * `at` is below the existential by rules that only say which witness goes
      * where, so that part is written down and not searched for: ExistsLeft
      * names the variables `at` still hides, and ExistsRight packs with each
      * variable's witness from `choice`, or its name from the step before,
      * which gives the body of `at` exactly (Same).
      *
      * `actual` is `at`, or `at` with its quantifiers written in other places
      * (checkSkolemized packs a term in the shape it skolemized), which Rebase
      * states. Anything else is derived. We know of no term that comes back
      * from checkSigma with such a type: the derivation is there so that one
      * that did would be rejected or given a proof that replays, and not one
      * that does not.
      */
    private def boundsProof(
        actual: Type,
        at: Type,
        exists: NonEmptyList[(Type.Var.Bound, Kind)],
        choice: NonEmptyList[Option[Type]],
        region: Region
    ): Infer[SubtypeProof.Draft] = {
      import SubtypeProof.Derivation.{
        ExistsLeft,
        ExistsRight,
        Rebase,
        Same,
        Trans
      }
      for {
        env <- GetEnv
        // each variable with its witness: the one `choice` has for it, or
        // a name for what `at` still hides of it
        witnessed <- exists.zipWith(choice)((_, _)).traverse {
          case (_, Some(w))   => pure(Right(w): Either[Type.Var.Skolem, Type])
          case ((b, k), None) =>
            newSkolemTyVar(b, k, existential = true).map(
              Left(_): Either[Type.Var.Skolem, Type]
            )
        }
        toWritten = {
          val pack: SubtypeProof.Draft = ExistsRight(
            witnessed.map(_.leftMap(Type.TyVar(_): Type).merge),
            Same
          )
          NonEmptyList
            .fromList(witnessed.toList.collect { case Left(name) => name })
            .fold(pack)(ExistsLeft(_, pack))
        }
        proof <-
          if (actual.sameAs(at)) pure(toWritten)
          else if (
            SubtypeProof.prenexEquivalent(
              actual,
              at,
              env.getKindOpt,
              inspectForall(env)
            )
          )
            pure(Rebase(at, toWritten): SubtypeProof.Draft)
          else
            deriveSubtype(
              actual,
              at,
              region,
              region,
              Error.Direction.ExpectRight
            )
              .map(Trans(at, _, toWritten): SubtypeProof.Draft)
      } yield proof
    }

    /** Check `t` against `tpe`, which is `written` without the binders it does
      * not use, and give it that type.
      *
      * `perCall` is passed to skolemize: when true, a variable of the
      * existential at the root of `tpe` that each call of the function under it
      * can hide for itself is checked that way, and the term is then proved to
      * have `tpe` (see checkSigmaSkolemized, which decides).
      */
    private def checkSkolemized[A: HasRegion](
        t: Expr[A],
        written: Type,
        tpe: Type,
        perCall: Boolean
    ): Infer[TypedExpr[A]] = {
      val regionT = region(t)
      val onErr: NonEmptyList[Type] => Error =
        Error.NotPolymorphicEnough(written, t, _, regionT)
      for {
        outer <- currentLevel
        Skolemized(skols, metas, innerSkols, rho, hiddenPerCall) <- WeakPrenex
          .skolemize(
            tpe,
            regionT,
            outer + 1,
            perCall
          )
        res <-
          if (tpe == rho) {
            // there was nothing to skolemize, so we don't need to zonk here
            checkRho(t, rho)
          } else {
            val checked =
              for {
                te <- checkRho(t, rho)
                _ <- checkWitnessesFree(metas, innerSkols, onErr)
                // we need to zonk before we unskolemize because some of the
                // metas could be skolems
                zte <- zonkTypedExpr(te)
                // skols has the universals of the outer block first, then
                // innerSkols, the universals under the existentials
                outer = skols.filterNot(innerSkols.toSet)
                packed <- packBeforeMovingForalls(
                  tpe,
                  outer,
                  metas,
                  innerSkols,
                  zte
                )
                // quantifyMetas binds the metas, so it runs in their scope
                qte <- packed match {
                  case Some(pack) => pure(Right(pack))
                  case None       => quantifyMetas(metas, rho)(zte).map(Left(_))
                }
              } yield qte

            for {
              qte <- if (metas.isEmpty) checked else Deeper(checked)
              res <- checkEscapeSkols(skols, tpe, envTypes, qte, onErr) {
                (qte, nel) => qte.leftMap(unskolemize(nel).apply(_))
              }
              // rho is then not a spelling of tpe that the rest of
              // inference takes for it, so say what te is with a proof
              typed <-
                if (hiddenPerCall) atDeclared(t, tpe, res.merge)
                else pure(res.merge)
            } yield typed
          }
      } yield res
    }

    /** Check t, an application or a lambda, against rho, whose root is the
      * existential ex once the alias at its head, if any, is expanded.
      *
      * A path of weak prenex form stops at an existential, since a forall can't
      * move out of one, so a rho in the form can have one at its root: the
      * result of `Unit -> exists a. Option[forall b. b -> a]`, which a lambda's
      * body is checked against. An application checked against ex would check
      * its arguments before a witness is chosen, against the metas of the
      * function's type, so `Some(_ -> 1)` gets `Option[?m -> Int]`, and the
      * skolem for b can't be solved into ?m. A lambda would unify ex with a
      * function type, which unpacks ex to a skolem where a witness has to be
      * chosen. The other terms compare their own type with rho, which opens ex
      * the same way (subsCheckRho), or check their parts against rho, so each
      * branch of a match chooses its own witnesses.
      *
      * So t is checked against ex as a sigma type (checkSigma). Its
      * existentials become metas in a scope of their own, which t solves to its
      * witnesses, and the foralls on covariant paths under them become skolems.
      * That leaves a rho in weak prenex form whose root is not an existential,
      * though it can be an alias of one, which skolemize keeps:
      * `exists a. P[a]` with `type P[a] = exists c. Option[(a, c)]` leaves
      * `P[?a]`. Checking t against that comes back here and opens c. This ends,
      * since an alias's body can only name aliases defined before it. The
      * witnesses are then packed again.
      *
      * Invariant: a witness is chosen once for every instantiation of those
      * foralls, so it can't name one of their skolems, directly or through a
      * hidden type unpacked from a value whose type has one
      * (checkWitnessesFree), and the skolems can't escape into the environment
      * (checkEscapeSkols). So t's type, `forall b. exists a. Option[b -> a]`
      * with a's witness free of b, is the same type as ex, and t is coerced to
      * rho. With `idpair: forall c. (c -> c, c -> c)`, `Some(idpair)` against
      * `exists a. Option[forall b. (b -> a, a -> b)]` solves a to the skolem
      * for b, so it fails: a's one witness would let it cast any type to any
      * other.
      */
    private def checkExistsRoot[A: HasRegion](
        t: Expr[A],
        ex: Type.Exists,
        rho: Type.Rho
    ): Infer[TypedExpr.Rho[A]] =
      for {
        te <- checkSigma(t, ex)
        env <- GetEnv
        result <- {
          val kinds = env.getKindOpt
          val expand = inspectForall(env)
          if (te.getType.sameAs(rho))
            pure(TypedExpr.certifyRho(te, rho, SubtypeProof.Derivation.Same))
          else if (
            SubtypeProof.prenexEquivalent(te.getType, rho, kinds, expand)
          )
            pure(
              TypedExpr.certifyRho(
                te,
                rho,
                SubtypeProof.Derivation
                  .Rebase(rho, SubtypeProof.Derivation.Same)
              )
            )
          else {
            val at = region(t)
            // First as any term is used at a type. We know of no term this
            // succeeds for: what reaches here has an existential in a
            // function result, where each call can hide another type, and
            // that needs the rule below.
            subsCheckRho(te.getType, rho, at, at, Error.Direction.ExpectRight)
              .flatMap(_(te))
              .recoverWithReset { _ =>
                // A lambda checked against ex gets the existential in its
                // result, so each call could return another witness. One
                // witness for all the calls has to hold any of them.
                //
                // For `_ -> (_ -> Some(_ -> 1))` checked against
                // `Unit -> exists a. (Unit -> Option[forall b. b -> a])`,
                // the inner lambda is `te`, with the type
                // `Unit -> exists a. Option[forall b. b -> a]`, and `rho` is
                // `exists a. Unit -> Option[forall b. b -> a]`. No one type
                // is what every call hides, but each of them packs into
                // `exists x. x`, so that is the witness for `a`. This is
                // an ExistsRight with a chosen witness, so it is as sound as
                // any other pack (see deriveSubtypeOrBound).
                for {
                  draft <- deriveSubtypeOrBound(te.getType, rho, at, at)
                  proof <- annotationProof(draft, te.getType, rho)
                } yield TypedExpr.certifyRho(te, rho, proof)
              }
          }
        }
      } yield result

    /** Check t against rho, which is in weak prenex form (see WeakPrenex).
      */
    def checkRho[A: HasRegion](
        t: Expr[A],
        rho: WeakPrenex.Rho
    ): Infer[TypedExpr.Rho[A]] =
      typeCheckRho(t, Expected.Check(rho, region(t)))

    /** recall a rho type never has a top level Forall
      */
    def inferRho[A: HasRegion](
        t: Expr[A]
    ): Infer[(TypedExpr.Rho[A], Type.Rho)] =
      typeCheckRho[Expected.Inferred, A](t, Expected.Inf)
  }

  private def recursiveTypeCheck[A: HasRegion](
      name: Bindable,
      expr: Expr[A]
  ): Infer[TypedExpr[A]] =
    // values are of kind Type
    expr match {
      case Expr.Annotated(tpe) =>
        extendEnv(name, tpe) {
          checkSigma(expr, tpe).flatMap(quantify(getOpenEnv, _))
        }
      case notAnnotated =>
        newMeta.flatMap { tpe =>
          extendEnv(name, tpe)(
            typeCheckMeta(notAnnotated, Some((name, tpe, region(notAnnotated))))
          )
        }
    }

  private[bosatsu] def certifyTypeConnections[A: HasRegion](
      expr: TypedExpr[A]
  ): Infer[TypedExpr[A]] =
    GetEnv.flatMap(env => TypedTreeEvidence.certify(expr, env))

  private def scopeExistentialLets[A: HasRegion](
      checked: Infer[TypedExpr[A]],
      recursive: Option[Bindable]
  ): Infer[TypedExpr[A]] =
    (checked, GetEnv).tupled.flatMap { case (te, env) =>
      // Inference has accepted the term by now, so neither step here can
      // reject it. An opening that finds no scope stays as inference built
      // it, for TypeValidator to report.
      val result =
        ExistentialLets.scope(te, env.normalizeAliasHead).getOrElse(te)
      val certify = certifyTypeConnections(result)
      recursive.fold(certify)(name => extendEnv(name, result.getType)(certify))
    }

  def typeCheck[A: HasRegion](t: Expr[A]): Infer[TypedExpr[A]] =
    scopeExistentialLets(typeCheckMeta(t, None), None)

  private def unskolemize(
      skols: NonEmptyList[Type.Var.Skolem]
  ): TypedExpr.Coerce =
    new FunctionK[TypedExpr, TypedExpr] {
      def apply[A](te: TypedExpr[A]) = {
        // now replace the skols with generics
        val used = te.allBound
        val aligned = Type.alignBinders(skols, used)
        val te2 = substTyExpr(
          skols,
          aligned.map { case (_, b) => Type.Tau.tauVar(b) },
          te
        )
        TypedExpr.forAll(aligned.map { case (s, b) => (b, s.kind) }, te2)
      }
    }

  private def unskolemizeExists(
      skols: List[Type.Var.Skolem]
  ): FunctionK[TypedExpr.Rho, TypedExpr.Rho] =
    NonEmptyList.fromList(skols) match {
      case None        => FunctionK.id[TypedExpr.Rho]
      case Some(skols) =>
        new FunctionK[TypedExpr.Rho, TypedExpr.Rho] {
          def apply[A](te: TypedExpr.Rho[A]) = {
            val freeSkols =
              te.freeTyVars.iterator.collect { case s: Type.Var.Skolem =>
                s
              }.toSet
            val toQuant = skols.filter(freeSkols)
            NonEmptyList.fromList(toQuant) match {
              case None        => te
              case Some(skols) =>
                // now replace the skols with generics
                val used = te.allBound
                val aligned = Type.alignBinders(skols, used)
                val te2 = TypedExpr.Rho.substTyExpr(
                  skols,
                  aligned.map { case (_, b) => Type.Tau.tauVar(b) },
                  te
                )
                TypedExpr.Rho.exists(
                  aligned.map { case (s, b) => (b, s.kind) },
                  te2
                )
            }
          }
        }
    }

  // Invariant: if optMeta.isDefined then t is not Expr.Annotated
  private def typeCheckMeta[A: HasRegion](
      t: Expr[A],
      optMeta: Option[(Identifier, Type.TyMeta, Region)]
  ): Infer[TypedExpr[A]] = {
    def run(t: Expr[A]) = inferSigmaMeta(t, optMeta).flatMap(zonkTypedExpr)

    val optSkols = t match {
      case Expr.Generic(vs, e) =>
        Some(
          Expr.skolemizeVars(vs, e)(newSkolemTyVar(_, _, existential = false))
        )
      case _ => None
    }

    optSkols match {
      case None          => run(t)
      case Some(replace) =>
        for {
          mt <- replace
          (skols, t1) = mt
          te <- run(t1)
        } yield unskolemize(skols)(te)
    }
  }

  def extendEnv[A](varName: Bindable, tpe: Type)(of: Infer[A]): Infer[A] =
    extendEnvNonEmptyList(NonEmptyList.one((varName, tpe)))(of)

  def extendEnvList[A](
      bindings: List[(Bindable, Type)]
  )(of: Infer[A]): Infer[A] =
    NonEmptyList.fromList(bindings) match {
      case Some(nel) => extendEnvNonEmptyList(nel)(of)
      case None      => of
    }

  def extendEnvNonEmptyList[A](bindings: NonEmptyList[(Bindable, Type)])(
      of: Infer[A]
  ): Infer[A] =
    Infer.Impl.ExtendEnvs(bindings.map { case (n, t) => ((None, n), t) }, of)

  private def extendEnvListPack[A](
      pack: PackageName,
      nameTpe: NonEmptyList[(Bindable, Type)]
  )(of: Infer[A]): Infer[A] =
    Infer.Impl.ExtendEnvs(
      nameTpe.map { case (name, tpe) => ((Some(pack), name), tpe) },
      of
    )

  /** Packages are generally just lists of lets, this allows you to infer the
    * scheme for each in the context of the list
    */
  def typeCheckLets[A: HasRegion](
      pack: PackageName,
      ls: List[(Bindable, RecursionKind, Expr[A])],
      externals: Map[Bindable, (Type, Region)]
  ): Infer[List[(Bindable, RecursionKind, TypedExpr[A])]] = {
    // Group together lets that don't include each other to get more type errors
    // if we can
    type G = NonEmptyChain[(Bindable, RecursionKind, Expr[A])]

    def run(
        groups: List[G]
    ): Infer[List[(Bindable, RecursionKind, TypedExpr[A])]] =
      groups match {
        case Nil           => Infer.pure(Nil)
        case group :: tail =>
          for {
            groupChain <- group.parTraverse { case (name, rec, expr) =>
              (if (rec.isRecursive)
                 scopeExistentialLets(
                   recursiveTypeCheck(name, expr),
                   Some(name)
                 )
               else typeCheck(expr))
                .map(te => (name, rec, te))
            }
            glist = groupChain.toNonEmptyList
            tailRes <- extendEnvListPack(
              pack,
              glist.map { case (b, _, te) =>
                (b, te.getType)
              }
            ) {
              run(tail)
            }
          } yield glist.head :: glist.tail ::: tailRes
      }

    val groups: List[G] =
      ListUtil.greedyGroup(ls)(item => NonEmptyChain.one(item)) {
        case (bs, item @ (_, _, expr)) =>
          val dependsOnGroup =
            expr.globals.iterator.exists { case Expr.Global(p, n1, _) =>
              (p == pack) && bs.exists(_._1 == n1)
            }
          if (dependsOnGroup) None // we can't run in parallel
          else Some(bs :+ item)
      }

    val checkExternals =
      GetEnv.flatMap { env =>
        externals.toList
          .sortBy { case (_, (_, region)) => region }
          .parTraverse_ { case (_, (t, region)) =>
            env.getKind(t, region) match {
              case Right(Kind.Type)              => unit
              case Right(cons @ Kind.Cons(_, _)) =>
                fail(Error.KindExpectedType(t, cons, region))
              case Left(err) => fail(err)
            }
          }
      }

    run(groups).parProductL(checkExternals)
  }

  private[rankn] def rigidSubstitution(
      scope: Map[Type.Var.Bound, Kind]
  ): Infer[(Map[Type.Var, Type], Map[Type.Var, Type])] =
    scope.toList
      .traverse { case (b, k) =>
        newSkolemTyVar(b, k, existential = false).map(b -> _)
      }
      .map { pairs =>
        (
          pairs.iterator.map { case (b, sk) =>
            (b: Type.Var) -> Type.TyVar(sk)
          }.toMap,
          pairs.iterator.map { case (b, sk) =>
            (sk: Type.Var) -> Type.TyVar(b)
          }.toMap
        )
      }

  /** Check a type judgment under the enclosing term's type binders. */
  private[rankn] def subtypeProof(
      left: Type,
      right: Type,
      scope: Map[Type.Var.Bound, Kind],
      leftRegion: Region,
      rightRegion: Region
  ): Infer[SubtypeProof] =
    closeSubtype(left, right, scope, leftRegion, rightRegion)

  /** This is useful to testing purposes.
    *
    * Given types a and b, can we substitute a for for b
    */
  def substitutionCheck(a: Type, b: Type, ra: Region, rb: Region): Infer[Unit] =
    deriveSubtype(a, b, ra, rb, Error.Direction.ExpectRight).void
}
