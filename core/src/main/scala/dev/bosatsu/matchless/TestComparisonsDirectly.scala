package dev.bosatsu.matchless

import BuiltinCompareDomain.cmpBuiltinArgs
import CompareRel.{comparisonObservation, comparisonTrueVariants}
import ExprTraversal.{foldNodes, foldNodesWhile}
import RefreshAnonBinders.{
  maxLocalAnonId,
  maxLocalAnonMutId,
  refreshAnonBindersFrom
}
import cats.Order
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.StackSafe

import cats.implicits._

object TestComparisonsDirectly {
  /** Tests a built-in comparison directly where its three-way result is only
    * ever tested.
    *
    * `cmp_Int`, `cmp_Int64` and `cmp_Float64` return a `Comparison`, and most
    * code asks it one question: a guard such as `cmp_Float64(x, limit) matches
    * GT` reads one variant. Each such test is a relation of the two operands,
    * so the `Comparison` is never built. Match lowering already does this for
    * a comparison it can see. This pass also runs after global inlining,
    * which is when a comparison imported through a library alias, as
    * `Bosatsu/Num/Float64::cmp_Float64` is, first appears as the built-in.
    *
    * Tests of one comparison that are the branches of each other pick
    * between at most three results. When they reach only two, one relation
    * picks between them: `LT -> a, EQ -> a, GT -> b` is `a` when the left is
    * at most the right.
    *
    * The pass walks the expression twice, however many comparisons it
    * holds: once to count what it meets, and once to rewrite.
    */
  def testComparisonsDirectly[A: Order](expr: Expr[A]): Expr[A] = {
    val exprOrder = summon[Order[Expr[A]]]

    type Binder = Either[LocalAnon, Bindable]

    // The comparison a binding held. Both operands read the same values
    // wherever that binding is in scope.
    case class Compared(
        domain: BuiltinCompareDomain,
        left: CheapExpr[A],
        right: CheapExpr[A]
    ) {
      // `variants` is never empty, so a test that is no relation holds for
      // all three.
      def test(variants: Set[Int]): BoolExpr[A] =
        comparisonObservation(variants) match {
          case Right(rel) => domain.comparePredicate(left, rel, right)
          case Left(_)    => TrueConst
        }

      def same(that: Compared): Boolean =
        (domain == that.domain) &&
          exprOrder.eqv(left, that.left) &&
          exprOrder.eqv(right, that.right)
    }

    // The bindings in scope whose comparison is tested directly.
    type Env = Map[Binder, Compared]

    def binderOf(node: ExprOrBool[A]): Option[Binder] =
      node match {
        case Local(name)         => Some(Right(name))
        case anon @ LocalAnon(_) => Some(Left(anon))
        case _                   => None
      }

    def readOf(binder: Binder): CheapExpr[A] =
      binder match {
        case Right(name) => Local(name)
        case Left(anon)  => anon
      }

    // What the walk has met of one name so far: the places that bind it,
    // its reads, the reads that are the subject of a test of the Comparison
    // variants, and the tests that pick between three results. A name can
    // be bound in many places, so these say nothing about one binding. The
    // change in them across a subtree says what that subtree holds, and a
    // comparison asks that of its scope. One walk then answers for every
    // comparison, where a walk of each scope costs the size of the
    // expression for each comparison in it.
    case class Met(binders: Int, reads: Int, tests: Int, threeWayPicks: Int)
    val nothingMet = Met(0, 0, 0, 0)
    var met: Map[Binder, Met] = Map.empty

    def metOf(binder: Binder): Met =
      met.getOrElse(binder, nothingMet)

    def meet(binder: Binder)(count: Met => Met): Unit =
      met = met.updated(binder, count(metOf(binder)))

    def bind(binder: Binder): Unit =
      meet(binder)(seen => seen.copy(binders = seen.binders + 1))

    // counts the reads in a node that holds no test and no binder
    def readsIn(node: ExprOrBool[A]): Unit =
      foldNodes(node, ()) { (_, inner) =>
        binderOf(inner).foreach { binder =>
          meet(binder)(seen => seen.copy(reads = seen.reads + 1))
        }
      }

    // An operand a test can read anywhere in the scope: a constant, or a
    // local that is never assigned and that the scope does not bind again.
    // A closure slot is neither, because a lambda in the scope has slots of
    // its own.
    def stable(operand: Expr[A], boundAgain: Boolean): Option[CheapExpr[A]] =
      operand match {
        case constant @ (Literal(_) | LitInt64(_) | Global(_, _, _)) =>
          Some(constant)
        case local @ (Local(_) | LocalAnon(_)) if !boundAgain =>
          Some(local)
        case _ =>
          None
      }

    // Passes over one expression never give two binders the same id, so an
    // id past every one in it is new wherever it is bound. Most expressions
    // need none, so the search for the largest waits for the first request.
    lazy val firstFreshId: Long =
      (maxLocalAnonId(expr) max maxLocalAnonMutId(expr)) + 1L
    var freshIds: Long = 0L
    def freshAnon(): LocalAnon = {
      val anon = LocalAnon(firstFreshId + freshIds)
      freshIds = freshIds + 1L
      anon
    }

    def isVariant(variant: Int): Boolean = comparisonTrueVariants(variant)

    def variantTest(cond: BoolExpr[A]): Option[(Binder, Set[Int])] =
      cond match {
        case CheckVariant(subject, expect, _, _) =>
          binderOf(subject).map((_, Set(expect)))
        case CheckVariantSet(subject, expect, _, _) =>
          binderOf(subject).map((_, expect.toList.toSet))
        case _ =>
          None
      }

    def testOf(cond: BoolExpr[A]): Option[(Compared, CompareRel)] =
      cond match {
        case CompareInt(left, rel, right) =>
          Some((Compared(BuiltinCompareDomain.IntDomain, left, right), rel))
        case CompareInt64(left, rel, right) =>
          Some((Compared(BuiltinCompareDomain.Int64Domain, left, right), rel))
        case CompareFloat64(left, rel, right) =>
          Some((Compared(BuiltinCompareDomain.Float64Domain, left, right), rel))
        case _ =>
          None
      }

    // The results that LT, EQ and GT reach through tests that are nested as
    // each other's branches, each with the variants that reach it, and the
    // result of the least variant first. `question` reads a condition as
    // the variants it holds for, or None when it is not such a test.
    // Variants that take one path share one entry, so no result is here
    // twice unless the expression holds it twice. Nothing runs between
    // nested tests, so an operand that is a mutable local reads one value
    // in all of them.
    def reached(root: Expr[A])(
        question: BoolExpr[A] => Option[Set[Int]]
    ): List[(Set[Int], Expr[A])] = {
      def from(variants: Set[Int], ex: Expr[A]): List[(Set[Int], Expr[A])] =
        if (variants.isEmpty) Nil
        else
          ex match {
            case If(cond, thenExpr, elseExpr) =>
              question(cond) match {
                case Some(holds) =>
                  val (thenVariants, elseVariants) = variants.partition(holds)
                  from(thenVariants, thenExpr) ::: from(elseVariants, elseExpr)
                case None =>
                  (variants, ex) :: Nil
              }
            case _ =>
              (variants, ex) :: Nil
          }

      from(comparisonTrueVariants, root).sortBy { case (variants, _) => variants.min }
    }

    // True when both hold as many nodes, as two expressions that differ
    // only in the ids of their binders do. The count stops just past the
    // smaller of the two, so the answer costs the size of the smaller.
    def sameNodeCount(left: Expr[A], right: Expr[A]): Boolean = {
      def countTo(ex: Expr[A], limit: Long): Long =
        foldNodesWhile(ex, 0L)(_ <= limit)((count, _) => count + 1L)

      @annotation.tailrec
      def loop(limit: Long): Boolean = {
        val leftCount = countTo(left, limit)
        if (leftCount <= limit) countTo(right, leftCount) == leftCount
        else if (countTo(right, limit) <= limit) false
        else loop(limit * 2L)
      }

      loop(64L)
    }

    // Lowering an or-pattern such as `LT | EQ` copies its branch, and each
    // copy numbers its own binders. Results are the same when they are equal
    // once those binders are numbered alike. Numbering them costs the size
    // of both results, so it waits until their sizes agree: a small result
    // beside a large one, as each step of a long chain of tests has, is
    // told apart for the size of the small one.
    def sameResult(left: Expr[A], right: Expr[A]): Boolean =
      exprOrder.eqv(left, right) || (sameNodeCount(left, right) && {
        val firstId =
          (maxLocalAnonId(left) max maxLocalAnonMutId(left) max
            maxLocalAnonId(right) max maxLocalAnonMutId(right)) + 1L
        exprOrder.eqv(
          refreshAnonBindersFrom(left, firstId),
          refreshAnonBindersFrom(right, firstId)
        )
      })

    // Results that are the same become one, with the variants of each.
    def merged(results: List[(Set[Int], Expr[A])]): List[(Set[Int], Expr[A])] =
      results.foldLeft(List.empty[(Set[Int], Expr[A])]) {
        case (seen, (variants, result)) =>
          val at = seen.indexWhere { case (_, earlier) => sameResult(earlier, result) }
          if (at < 0) seen :+ ((variants, result))
          else {
            val (earlierVariants, earlier) = seen(at)
            seen.updated(at, (earlierVariants ++ variants, earlier))
          }
      }

    // True when the tests of a binding that start at `root` pick between
    // three results. That is the one use a Comparison is for: it is
    // compared once, where each relation would compare again.
    def picksThreeWays(root: Expr[A], subject: Binder): Boolean = {
      val results =
        reached(root) { cond =>
          variantTest(cond).collect {
            case (tested, variants) if tested == subject => variants
          }
        }

      // fewer than three paths cannot end in three results
      (results.lengthCompare(3) == 0) && (merged(results).lengthCompare(3) == 0)
    }

    def mergeNestedTests(ifExpr: If[A]): Expr[A] =
      testOf(ifExpr.cond) match {
        case Some((compared, _)) =>
          def question(cond: BoolExpr[A]): Option[Set[Int]] =
            testOf(cond).collect {
              case (tested, rel) if tested.same(compared) =>
                // variants are 0, 1, 2 for LT, EQ, GT
                comparisonTrueVariants.filter(variant => rel.holds(variant - 1))
            }

          def isNested(branch: Expr[A]): Boolean =
            branch match {
              case If(cond, _, _) => question(cond).nonEmpty
              case _              => false
            }

          if (isNested(ifExpr.thenExpr) || isNested(ifExpr.elseExpr))
            merged(reached(ifExpr)(question)) match {
              case (_, only) :: Nil =>
                only
              case (ltVariants, forLt) :: (_, other) :: Nil =>
                If(compared.test(ltVariants), forLt, other)
              case _ =>
                ifExpr
            }
          else ifExpr
        case None =>
          ifExpr
      }

    // Planning an expression walks it once and counts what it meets. The
    // plan is the rewrite of the expression, given the comparisons that are
    // tested directly around it. A binding keeps the counts from each end of
    // its scope, so when the rewrite reaches the binding it knows what the
    // scope holds without walking it. `comparisons` holds the bindings of
    // the comparisons the expression is in the scope of.
    def planTest(
        test: BoolExpr[A],
        subject: CheapExpr[A],
        asksVariants: Boolean,
        variants: Set[Int]
    ): Env => BoolExpr[A] = {
      readsIn(subject)
      binderOf(subject) match {
        case Some(binder) =>
          if (asksVariants) meet(binder)(seen => seen.copy(tests = seen.tests + 1))
          env => env.get(binder).fold(test)(_.test(variants))
        case None =>
          _ => test
      }
    }

    def planBool(
        boolExpr: BoolExpr[A],
        comparisons: Set[Binder]
    ): Env => BoolExpr[A] =
      boolExpr match {
        case CheckVariant(subject, expect, _, _) =>
          planTest(boolExpr, subject, isVariant(expect), Set(expect))
        case CheckVariantSet(subject, expect, _, _) =>
          planTest(boolExpr, subject, expect.forall(isVariant), expect.toList.toSet)
        case And(left, right) =>
          val plannedLeft = planBool(left, comparisons)
          val plannedRight = planBool(right, comparisons)
          env => And(plannedLeft(env), plannedRight(env))
        case SetMut(target, value) =>
          val plannedValue = planExpr(value, comparisons)
          env => SetMut(target, plannedValue(env))
        case LetBool(arg, value, in) =>
          val plannedValue = planExpr(value, comparisons)
          bind(arg)
          val plannedIn = planBool(in, comparisons)
          env => LetBool(arg, plannedValue(env), plannedIn(env))
        case LetMutBool(name, in) =>
          val plannedIn = planBool(in, comparisons)
          env => LetMutBool(name, plannedIn(env))
        case CompareLit(_, _, _) | CompareInt(_, _, _) | CompareInt64(_, _, _) |
            CompareFloat64(_, _, _) | EqualsNat(_, _) | TrueConst =>
          // these hold only cheap expressions, which hold no tests
          readsIn(boolExpr)
          _ => boolExpr
      }

    def planLet(
        arg: Binder,
        value: Expr[A],
        in: Expr[A],
        comparisons: Set[Binder]
    ): Env => Expr[A] = {
      val beforeValue = metOf(arg)
      val plannedValue = planExpr(value, comparisons)
      val valueNamesBinding = metOf(arg).reads > beforeValue.reads

      bind(arg)
      val before = met
      val plannedIn =
        planExpr(in, if (cmpBuiltinArgs(value).isEmpty) comparisons else comparisons + arg)
      val after = met

      // what the scope of the binding holds of a name
      def inScope(binder: Binder): Met = {
        val start = before.getOrElse(binder, nothingMet)
        val end = after.getOrElse(binder, nothingMet)
        Met(
          end.binders - start.binders,
          end.reads - start.reads,
          end.tests - start.tests,
          end.threeWayPicks - start.threeWayPicks
        )
      }

      // The scope reads the binding, and every read is the subject of a
      // test of the Comparison variants. A read that is anything else, such
      // as the subject of a three-way switch, needs the Comparison itself.
      // The scope does not bind the name again, so each of those reads is
      // of this binding.
      def testedDirectly: Boolean = {
        val ofBinding = inScope(arg)
        (ofBinding.tests > 0) &&
        (ofBinding.reads == ofBinding.tests) &&
        (ofBinding.threeWayPicks == 0) &&
        (ofBinding.binders == 0)
      }

      // Each operand is read where the binding was, or under it, so neither
      // may read what the name of the binding stood for before it. Few
      // values use that name at all, and only those are searched.
      def readsOuter(operand: Expr[A]): Boolean =
        valueNamesBinding && Expr.usesBinding(operand, arg)

      def boundAgain(operand: Expr[A]): Boolean =
        binderOf(operand).exists(inScope(_).binders > 0)

      env => {
        val rewrittenValue = plannedValue(env)
        cmpBuiltinArgs(rewrittenValue) match {
          case Some((domain, left, right))
              if testedDirectly && !readsOuter(left) && !readsOuter(right) =>
            def rewritten(leftRead: CheapExpr[A], rightRead: CheapExpr[A]): Expr[A] =
              plannedIn(env.updated(arg, Compared(domain, leftRead, rightRead)))

            val bound = readOf(arg)
            // An operand that is not stable is computed once, where the
            // comparison was. The binding it had is free to hold one of them.
            (stable(left, boundAgain(left)), stable(right, boundAgain(right))) match {
              case (Some(leftRead), Some(rightRead)) =>
                rewritten(leftRead, rightRead)
              case (None, Some(rightRead)) =>
                Let(arg, left, rewritten(bound, rightRead))
              case (Some(leftRead), None) =>
                Let(arg, right, rewritten(leftRead, bound))
              case (None, None) =>
                val rightBound = freshAnon()
                Let(arg, left, Let(rightBound, right, rewritten(bound, rightBound)))
            }
          case _ =>
            Let(arg, rewrittenValue, plannedIn(env))
        }
      }
    }

    def planExpr(ex: Expr[A], comparisons: Set[Binder]): Env => Expr[A] =
      ex match {
        case Lambda(captures, recursiveName, args, body) =>
          recursiveName.foreach(name => bind(Right(name)))
          args.toList.foreach(name => bind(Right(name)))
          val plannedCaptures = captures.map(planExpr(_, comparisons))
          val plannedBody = planExpr(body, comparisons)
          env => Lambda(plannedCaptures.map(_(env)), recursiveName, args, plannedBody(env))
        case WhileExpr(cond, effectExpr, result) =>
          val plannedCond = planBool(cond, comparisons)
          val plannedEffect = planExpr(effectExpr, comparisons)
          env => WhileExpr(plannedCond(env), plannedEffect(env), result)
        case App(fn, args) =>
          val plannedFn = planExpr(fn, comparisons)
          val plannedArgs = args.map(planExpr(_, comparisons))
          env => App(plannedFn(env), plannedArgs.map(_(env)))
        case Let(arg, value, in) =>
          planLet(arg, value, in, comparisons)
        case LetMut(name, span) =>
          val plannedSpan = planExpr(span, comparisons)
          env => LetMut(name, plannedSpan(env))
        case If(cond, thenExpr, elseExpr) =>
          val plannedCond = planBool(cond, comparisons)
          val plannedThen = planExpr(thenExpr, comparisons)
          val plannedElse = planExpr(elseExpr, comparisons)
          variantTest(cond).foreach { case (subject, _) =>
            if (comparisons(subject) && picksThreeWays(ex, subject))
              meet(subject)(seen => seen.copy(threeWayPicks = seen.threeWayPicks + 1))
          }
          env => mergeNestedTests(If(plannedCond(env), plannedThen(env), plannedElse(env)))
        case SwitchVariant(on, famArities, cases, default) =>
          readsIn(on)
          val plannedCases =
            cases.map { case (variant, branch) =>
              (variant, planExpr(branch, comparisons))
            }
          val plannedDefault = default.map(planExpr(_, comparisons))
          env =>
            SwitchVariant(
              on,
              famArities,
              plannedCases.map { case (variant, branch) => (variant, branch(env)) },
              plannedDefault.map(_(env))
            )
        case Always(cond, thenExpr) =>
          val plannedCond = planBool(cond, comparisons)
          val plannedThen = planExpr(thenExpr, comparisons)
          env => Always(plannedCond(env), plannedThen(env))
        case PrevNat(of) =>
          val plannedOf = planExpr(of, comparisons)
          env => PrevNat(plannedOf(env))
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
            Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
            SuccNat | ZeroNat | GetEnumElement(_, _, _, _, _) |
            GetStructElement(_, _, _) =>
          readsIn(ex)
          _ => ex
      }

    StackSafe.onStackOverflow(planExpr(expr, Set.empty)(Map.empty))(expr)
  }
}
