package dev.bosatsu.matchless

import cats.data.NonEmptyList

private val listFamArities = 0 :: 2 :: Nil

object ListExpr {
  val Nil: Expr[Nothing] = MakeEnum(0, 0, listFamArities)
  private val consFn = MakeEnum(1, 2, listFamArities)

  def cons[A](h: Expr[A], t: Expr[A]): Expr[A] =
    applyArgs(consFn, NonEmptyList(h, t :: List.empty))

  def listOf[A](items: List[Expr[A]]): Expr[A] =
    items.foldRight(Nil: Expr[A]) { case (h, t) =>
      cons(h, t)
    }

  def notNil[A](e: CheapExpr[A]): BoolExpr[A] =
    CheckVariant(e, 1, 2, listFamArities)

  def head[A](arg: CheapExpr[A]): CheapExpr[A] =
    GetEnumElement(arg, 1, 0, 2, listFamArities)

  def tail[A](arg: CheapExpr[A]): CheapExpr[A] =
    GetEnumElement(arg, 1, 1, 2, listFamArities)
}
