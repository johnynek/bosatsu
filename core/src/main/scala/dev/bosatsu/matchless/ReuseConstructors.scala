package dev.bosatsu.matchless

import ExprAnalysis.exprWeight
import RefreshAnonBinders.{freshIds, maxAnonId}
import cats.{Eval, Order}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.StackSafe

object ReuseConstructors {
  private val MaxConstructorReuseWeight = 512

  // Constructors are pure. Reuse repeated constructor creation in a scope by
  // introducing local aliases. We stay conservative and only memoize constructor
  // applications whose arguments are immutable CheapExpr values.
  def reuseConstructors[A: Order](expr: Expr[A]): Expr[A] = {
    import scala.collection.immutable.{SortedMap, SortedSet}

    given Ordering[Expr[A]] = Expr.exprOrder[A].toOrdering

    // Share one allocator across scopes. A decoded expression can occupy
    // both ends of Long, so advancing past the maximum alone is unsafe.
    lazy val fresh = freshIds(expr, 0L.max(maxAnonId(expr)) + 1L)

    def isImmutableCheap(ex: Expr[A]): Boolean =
      ex match {
        case cheap: CheapExpr[A] => !Expr.readsMutable(cheap)
        case _                   => false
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

    def allocateBinds(keys: List[Expr[A]]): List[(LocalAnon, Expr[A])] =
      keys.map(key => (LocalAnon(fresh()), key))

    def linearScopeCse(ex: Expr[A]): Expr[A] = {
      val occs = collectLinearInOrder(ex)
      val counts = countExprs(occs)
      val dupes =
        distinctInOrder(occs.filter(k => counts.getOrElse(k, 0) > 1))

      if (dupes.isEmpty) ex
      else {
        val binds = allocateBinds(dupes)
        val replace = SortedMap.from(binds.map(_.swap))
        Let.bindAnons(binds, replaceLinear(ex, replace))
      }
    }

    def ifBranchCse(
        cond: BoolExpr[A],
        thenExpr: Expr[A],
        elseExpr: Expr[A]
    ): Expr[A] = {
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

      if (common.isEmpty) If(cond, thenExpr, elseExpr)
      else {
        val binds = allocateBinds(common)
        val replace = SortedMap.from(binds.map(_.swap))
        val then1 = replaceBranch(thenExpr, replace, Set.empty, Set.empty)
        val else1 = replaceBranch(elseExpr, replace, Set.empty, Set.empty)
        Let.bindAnons(binds, If(cond, then1, else1))
      }
    }

    StackSafe.onStackOverflow {
      // Each child scope is rewritten before its parent searches for common
      // constructors. Bounding the search avoids revisiting every suffix
      // of a long application spine.
      if (exprWeight(expr) > MaxConstructorReuseWeight) expr
      else {
        val rewrite = new ExprTraversal.Rewrite[A] {
          // A cheap operand cannot contain a constructor application.
          override protected def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = Eval.now(e)

          // The shared traversal already rewrites children, including a
          // loop's condition and body. Only App and PrevNat extend a linear
          // scope. If branches can share work done on both paths, whereas
          // a loop may run its body zero or many times.
          override protected def exprStep(e: Expr[A]): Eval[Expr[A]] =
            super.exprStep(e).map {
              case If(cond, yes, no)                 => ifBranchCse(cond, yes, no)
              case linear @ (App(_, _) | PrevNat(_)) => linearScopeCse(linear)
              case other                             => other
            }
        }
        rewrite.expr(expr).value
      }
    }(expr)
  }
}
