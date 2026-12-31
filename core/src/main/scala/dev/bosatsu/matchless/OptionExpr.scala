package dev.bosatsu.matchless

import ApplyArgs.applyArgs
import cats.data.NonEmptyList

/** `Bosatsu/Predef::Option` values for constant folding. The layout is that of
  * `enum Option[a]: None, Some(v: a)`. MatchlessTest checks the folded values
  * against ordinary applications of the Predef constructors.
  */
object OptionExpr {
  private val optionFamArities = List(0, 1)

  val None: Expr[Nothing] = MakeEnum(0, optionFamArities)
  private val someFn = MakeEnum(1, optionFamArities)

  def some[A](value: Expr[A]): Expr[A] =
    applyArgs(someFn, NonEmptyList.one(value))
}
