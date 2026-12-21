package dev.bosatsu.matchless

import ExprAnalysis.exprWeight
import RefreshAnonBinders.{maxLocalAnonId, maxLocalAnonMutId}
import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.StackSafe

import cats.implicits._

object ReuseConstructors {
  private val MaxConstructorReuseWeight = 512

  // Constructors are pure. Reuse repeated constructor creation in a scope by
  // introducing local aliases. We stay conservative and only memoize constructor
  // applications whose arguments are immutable CheapExpr values.
  def reuseConstructors[A: Order](expr: Expr[A]): Expr[A] = {
    import scala.collection.immutable.{SortedMap, SortedSet}

    given Ordering[Expr[A]] = Expr.exprOrder[A].toOrdering

    case class CseState(nextAnon: Long) {
      def nextState: (LocalAnon, CseState) = {
        val anon = LocalAnon(nextAnon)
        (anon, copy(nextAnon = nextAnon + 1L))
      }
    }

    def isImmutableCheap(ex: Expr[A]): Boolean =
      ex match {
        case Local(_) | ClosureSlot(_) | LocalAnon(_) | Global(_, _, _) |
            Literal(_) | LitInt64(_) =>
          true
        case ge: GetEnumElement[?] =>
          isImmutableCheap(ge.arg)
        case gs: GetStructElement[?] =>
          isImmutableCheap(gs.arg)
        case LocalAnonMut(_) =>
          false
        case _ =>
          false
      }

    // Only share constructor creation with immutable cheap args.
    // Non-cheap args may need scheduling/evaluation this pass does not do.
    def isShareableCtor(ex: Expr[A]): Boolean =
      ex match {
        case App(_: ConsExpr, args) =>
          args.forall(isImmutableCheap)
        case cons: ConsExpr =>
          cons.arity == 0
        case _ =>
          false
      }

    def countExprs(exprs: List[Expr[A]]): SortedMap[Expr[A], Int] =
      exprs.foldLeft(SortedMap.empty[Expr[A], Int]) { case (acc, ex) =>
        acc.updated(ex, acc.getOrElse(ex, 0) + 1)
      }

    def distinctInOrder(exprs: List[Expr[A]]): List[Expr[A]] = {
      val (rev, _) =
        exprs.foldLeft((List.empty[Expr[A]], SortedSet.empty[Expr[A]])) {
          case ((acc, seen), ex) =>
            if (seen(ex)) (acc, seen)
            else (ex :: acc, seen + ex)
        }
      rev.reverse
    }

    // "Linear scope" traversal:
    // - traverse application / PrevNat trees
    // - stop at control-flow and binding boundaries (If/Let/Lambda/etc.)
    def collectLinearInOrder(ex: Expr[A]): List[Expr[A]] = {
      val b = List.newBuilder[Expr[A]]

      def loop(e: Expr[A]): Unit = {
        if (isShareableCtor(e)) b += e
        e match {
          case App(fn, args) =>
            loop(fn)
            args.toList.foreach(loop)
          case PrevNat(of) =>
            loop(of)
          case _ =>
            ()
        }
      }

      loop(ex)
      b.result()
    }

    def replaceLinear(
        ex: Expr[A],
        replace: SortedMap[Expr[A], LocalAnon]
    ): Expr[A] =
      replace.get(ex) match {
        case Some(loc) =>
          loc
        case None =>
          ex match {
            case App(fn, args) =>
              App(
                replaceLinear(fn, replace),
                args.map(replaceLinear(_, replace))
              )
            case PrevNat(of) =>
              PrevNat(replaceLinear(of, replace))
            case _ =>
              ex
          }
      }

    def allocateBinds(
        keys: List[Expr[A]],
        st: CseState
    ): (List[(LocalAnon, Expr[A])], CseState) =
      keys.foldLeft((List.empty[(LocalAnon, Expr[A])], st)) {
        case ((acc, state), key) =>
          val (anon, state1) = state.nextState
          (((anon, key) :: acc), state1)
      } match {
        case (rev, st1) => (rev.reverse, st1)
      }

    def linearScopeCse(ex: Expr[A], st: CseState): (Expr[A], CseState) = {
      val occs = collectLinearInOrder(ex)
      val counts = countExprs(occs)
      val dupes =
        distinctInOrder(occs.filter(k => counts.getOrElse(k, 0) > 1))

      if (dupes.isEmpty) (ex, st)
      else {
        val (binds, st1) = allocateBinds(dupes, st)
        val replace = SortedMap.from(binds.map(_.swap))
        (Let.bindAnons(binds, replaceLinear(ex, replace)), st1)
      }
    }

    def ifBranchCse(
        cond: BoolExpr[A],
        thenExpr: Expr[A],
        elseExpr: Expr[A],
        st: CseState
    ): (Expr[A], CseState) = {
      def readsBlocked(
          ex: Expr[A],
          blockedBindables: Set[Bindable],
          blockedAnonIds: Set[Long]
      ): Boolean =
        ex match {
          case Local(name) =>
            blockedBindables(name)
          case LocalAnon(id) =>
            blockedAnonIds(id)
          case App(fn, args) =>
            readsBlocked(fn, blockedBindables, blockedAnonIds) ||
            args.exists(readsBlocked(_, blockedBindables, blockedAnonIds))
          case PrevNat(of) =>
            readsBlocked(of, blockedBindables, blockedAnonIds)
          case ge: GetEnumElement[?] =>
            readsBlocked(ge.arg, blockedBindables, blockedAnonIds)
          case gs: GetStructElement[?] =>
            readsBlocked(gs.arg, blockedBindables, blockedAnonIds)
          case _ =>
            false
        }

      def collectBranchInOrder(
          ex: Expr[A],
          blockedBindables: Set[Bindable],
          blockedAnonIds: Set[Long]
      ): List[Expr[A]] = {
        val b = List.newBuilder[Expr[A]]

        def loop(
            e: Expr[A],
            blockedBindables: Set[Bindable],
            blockedAnonIds: Set[Long]
        ): Unit = {
          if (
            isShareableCtor(e) && !readsBlocked(
              e,
              blockedBindables,
              blockedAnonIds
            )
          )
            b += e
          e match {
            case App(fn, args) =>
              loop(fn, blockedBindables, blockedAnonIds)
              args.toList.foreach(loop(_, blockedBindables, blockedAnonIds))
            case PrevNat(of) =>
              loop(of, blockedBindables, blockedAnonIds)
            case Let(arg, value, in) =>
              loop(value, blockedBindables, blockedAnonIds)
              arg match {
                case Right(name) =>
                  loop(in, blockedBindables + name, blockedAnonIds)
                case Left(LocalAnon(id)) =>
                  loop(in, blockedBindables, blockedAnonIds + id)
              }
            case _ =>
              ()
          }
        }

        loop(ex, blockedBindables, blockedAnonIds)
        b.result()
      }

      def replaceBranch(
          ex: Expr[A],
          replace: SortedMap[Expr[A], LocalAnon],
          blockedBindables: Set[Bindable],
          blockedAnonIds: Set[Long]
      ): Expr[A] =
        replace.get(ex) match {
          case Some(loc)
              if !readsBlocked(ex, blockedBindables, blockedAnonIds) =>
            loc
          case _ =>
            ex match {
              case App(fn, args) =>
                App(
                  replaceBranch(fn, replace, blockedBindables, blockedAnonIds),
                  args.map(
                    replaceBranch(_, replace, blockedBindables, blockedAnonIds)
                  )
                )
              case PrevNat(of) =>
                PrevNat(
                  replaceBranch(of, replace, blockedBindables, blockedAnonIds)
                )
              case Let(arg, value, in) =>
                val value1 =
                  replaceBranch(
                    value,
                    replace,
                    blockedBindables,
                    blockedAnonIds
                  )
                arg match {
                  case Right(name) =>
                    Let(
                      arg,
                      value1,
                      replaceBranch(
                        in,
                        replace,
                        blockedBindables + name,
                        blockedAnonIds
                      )
                    )
                  case Left(LocalAnon(id)) =>
                    Let(
                      arg,
                      value1,
                      replaceBranch(
                        in,
                        replace,
                        blockedBindables,
                        blockedAnonIds + id
                      )
                    )
                }
              case _ =>
                ex
            }
        }

      val thenOccs = collectBranchInOrder(thenExpr, Set.empty, Set.empty)
      val elseOccs = collectBranchInOrder(elseExpr, Set.empty, Set.empty)
      val elseSet = SortedSet.from(elseOccs)
      val common = distinctInOrder(thenOccs.filter(elseSet))

      if (common.isEmpty) (If(cond, thenExpr, elseExpr), st)
      else {
        val (binds, st1) = allocateBinds(common, st)
        val replace = SortedMap.from(binds.map(_.swap))
        val then1 = replaceBranch(thenExpr, replace, Set.empty, Set.empty)
        val else1 = replaceBranch(elseExpr, replace, Set.empty, Set.empty)
        (Let.bindAnons(binds, If(cond, then1, else1)), st1)
      }
    }

    def mapExprs(
        exprs: List[Expr[A]],
        st: CseState
    ): (List[Expr[A]], CseState) =
      exprs.foldLeft((List.empty[Expr[A]], st)) { case ((acc, curr), ex) =>
        val (ex1, curr1) = recurExpr(ex, curr)
        (ex1 :: acc, curr1)
      } match {
        case (rev, st1) => (rev.reverse, st1)
      }

    def recurBool(b: BoolExpr[A], st: CseState): (BoolExpr[A], CseState) =
      b match {
        case And(left, right) =>
          val (l1, st1) = recurBool(left, st)
          val (r1, st2) = recurBool(right, st1)
          (And(l1, r1), st2)
        case SetMut(target, expr) =>
          val (expr1, st1) = recurExpr(expr, st)
          (SetMut(target, expr1), st1)
        case LetBool(arg, expr, in) =>
          val (expr1, st1) = recurExpr(expr, st)
          val (in1, st2) = recurBool(in, st1)
          (LetBool(arg, expr1, in1), st2)
        case LetMutBool(name, in) =>
          val (in1, st1) = recurBool(in, st)
          (LetMutBool(name, in1), st1)
        case CompareLit(_, _, _) | CompareInt(_, _, _) | CompareInt64(_, _, _) |
            CompareFloat64(_, _, _) | EqualsNat(_, _) | CheckVariant(_, _, _, _) |
            CheckVariantSet(_, _, _, _) | TrueConst =>
          // these hold only cheap expressions, which contain no constructor
          // application to share
          (b, st)
      }

    def recurExpr(ex: Expr[A], st: CseState): (Expr[A], CseState) = {
      val (rewritten, st1) =
        ex match {
          case Lambda(captures, recursiveName, args, body) =>
            val (captures1, stCaptures) = mapExprs(captures, st)
            val (body1, stBody) = recurExpr(body, stCaptures)
            (Lambda(captures1, recursiveName, args, body1), stBody)
          case WhileExpr(cond, effectExpr, result) =>
            val (cond1, stCond) = recurBool(cond, st)
            val (effectExpr1, stEffect) = recurExpr(effectExpr, stCond)
            (WhileExpr(cond1, effectExpr1, result), stEffect)
          case App(fn, args) =>
            val (fn1, stFn) = recurExpr(fn, st)
            val (args1, stArgs) = mapExprs(args.toList, stFn)
            (App(fn1, NonEmptyList.fromListUnsafe(args1)), stArgs)
          case Let(arg, expr, in) =>
            val (expr1, stExpr) = recurExpr(expr, st)
            val (in1, stIn) = recurExpr(in, stExpr)
            (Let(arg, expr1, in1), stIn)
          case LetMut(name, span) =>
            val (span1, st1) = recurExpr(span, st)
            (LetMut(name, span1), st1)
          case If(cond, thenExpr, elseExpr) =>
            val (cond1, stCond) = recurBool(cond, st)
            val (then1, stThen) = recurExpr(thenExpr, stCond)
            val (else1, stElse) = recurExpr(elseExpr, stThen)
            ifBranchCse(cond1, then1, else1, stElse)
          case SwitchVariant(on, famArities, cases, default) =>
            val (casesRev, stCases) =
              cases.toList.foldLeft((List.empty[(Int, Expr[A])], st)) {
                case ((acc, currSt), (variant, branch)) =>
                  val (branch1, st1) = recurExpr(branch, currSt)
                  ((variant, branch1) :: acc, st1)
              }
            val (default1, stDefault) =
              default match {
                case Some(defaultExpr) =>
                  val (defaultExpr1, st1) = recurExpr(defaultExpr, stCases)
                  (Some(defaultExpr1), st1)
                case None              =>
                  (None, stCases)
              }
            (
              SwitchVariant(
                on,
                famArities,
                NonEmptyList.fromListUnsafe(casesRev.reverse),
                default1
              ),
              stDefault
            )
          case Always(cond, thenExpr) =>
            val (cond1, stCond) = recurBool(cond, st)
            val (then1, stThen) = recurExpr(thenExpr, stCond)
            (Always(cond1, then1), stThen)
          case PrevNat(of) =>
            val (of1, st1) = recurExpr(of, st)
            (PrevNat(of1), st1)
          case Local(_) | ClosureSlot(_) | LocalAnon(_) | LocalAnonMut(_) |
              Global(_, _, _) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) | MakeStruct(_) |
              SuccNat | ZeroNat | GetEnumElement(_, _, _, _, _) |
              GetStructElement(_, _, _) =>
            (ex, st)
        }

      linearScopeCse(rewritten, st1)
    }

    StackSafe.onStackOverflow {
      // Each child scope is rewritten before its parent searches for common
      // constructors. Bounding the search avoids revisiting every suffix
      // of a long application spine.
      if (exprWeight(expr) > MaxConstructorReuseWeight) expr
      else {
        val maxId = 0L.max(maxLocalAnonId(expr)).max(maxLocalAnonMutId(expr))
        recurExpr(expr, CseState(maxId + 1L))._1
      }
    }(expr)
  }
}
