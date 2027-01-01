package dev.bosatsu.matchless

import Binders.Site
import ExprTraversal.{allLocalAnonIds, allLocalAnonMutIds}
import dev.bosatsu.Identifier.Bindable

object RefreshAnonBinders {
  private[matchless] def maxLocalAnonId[A](expr: Expr[A]): Long =
    allLocalAnonIds(expr).foldLeft(-1L)(_ max _)

  private[matchless] def maxLocalAnonMutId[A](expr: Expr[A]): Long =
    allLocalAnonMutIds(expr).foldLeft(-1L)(_ max _)

  // C uses one namespace for immutable locals and mutable slots. Normally
  // first is above every ID in the tree. Only look for occupied negative IDs
  // if a decoded input forces the counter to wrap past Long.MaxValue.
  private[matchless] def freshIds[A](expr: Expr[A], first: Long): () => Long = {
    lazy val used = allLocalAnonIds(expr) ++ allLocalAnonMutIds(expr)
    var next = first
    () => {
      if (next < 0L)
        while (used(next)) next += 1
      val id = next
      next += 1
      id
    }
  }

  def refreshAnonBinders[A](expr: Expr[A]): Expr[A] = {
    val first = (maxLocalAnonId(expr) max maxLocalAnonMutId(expr)) + 1L
    renumber(expr, freshIds(expr, first))
  }

  // Renumber the anonymous binders of `expr` in the order they are met,
  // starting from `firstId`, which no id that is free in `expr` may reach.
  // Two expressions that differ only in the ids of their own binders come
  // out equal when both start from one id.
  private[matchless] def refreshAnonBindersFrom[A](expr: Expr[A], firstId: Long): Expr[A] =
    renumber(expr, Iterator.iterate(firstId)(_ + 1L).next)

  private def renumber[A](expr: Expr[A], nextId: () => Long): Expr[A] = {
    val rename = new Binders.Rename[A] {
      protected def name(n: Bindable, site: Site): Bindable = n
      protected def id(i: Long): Long = nextId()

      override protected def finishLambda(fn: Lambda[A]): Lambda[A] =
        Expr.canonicalLambda(fn)
    }
    rename(expr)
  }
}
