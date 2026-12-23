package dev.bosatsu.matchless

import ApplyArgs.applyArgs
import cats.data.NonEmptyList

/** `Bosatsu/Predef::Option` values for passes that run without a type
  * environment, as `ListExpr` is for lists. The layout is that of
  * `enum Option[a]: None, Some(v: a)`. Lowering derives the same constructors
  * from the Predef's types, and `MatchlessTest` checks that the two agree.
  */
object OptionExpr {
  private val optionFamArities = List(0, 1)

  val None: Expr[Nothing] = MakeEnum(0, 0, optionFamArities)
  private val someFn = MakeEnum(1, 1, optionFamArities)

  def some[A](value: Expr[A]): Expr[A] =
    applyArgs(someFn, NonEmptyList.one(value))
}
