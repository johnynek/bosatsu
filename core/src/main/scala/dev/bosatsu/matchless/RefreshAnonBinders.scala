package dev.bosatsu.matchless

import ExprTraversal.{allLocalAnonIds, allLocalAnonMutIds}
import dev.bosatsu.Identifier.Bindable

object RefreshAnonBinders {
  // The structural walk visits mutable declarations and write targets.
  // Immutable declarations occur on the enclosing let, even if unread.
  private[matchless] def maxAnonId[A](expr: Expr[A]): Long =
    ExprTraversal.foldNodes(expr, -1L) {
      case (n, LocalAnon(i))            => n max i
      case (n, LocalAnonMut(i))         => n max i
      case (n, Let(Left(id), _, _))     => n max id.ident
      case (n, LetBool(Left(id), _, _)) => n max id.ident
      case (n, _)                       => n
    }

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

  def refreshAnonBinders[A](expr: Expr[A]): Expr[A] =
    renumber(expr, freshIds(expr, maxAnonId(expr) + 1L))

  // Renumber the anonymous binders of `expr` in the order they are met,
  // starting from `firstId`, which no id that is free in `expr` may reach.
  // Two expressions that differ only in the ids of their own binders come
  // out equal when both start from one id.
  private[matchless] def refreshAnonBindersFrom[A](expr: Expr[A], firstId: Long): Expr[A] =
    renumber(expr, Iterator.iterate(firstId)(_ + 1L).next)

  private def renumber[A](expr: Expr[A], nextId: () => Long): Expr[A] = {
    val rename = new Binders.Rename[A] {
      protected def name(n: Bindable): Bindable = n
      protected def id(i: Long): Long = nextId()
    }
    rename(expr)
  }
}
