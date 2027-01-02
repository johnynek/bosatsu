package dev.bosatsu.matchless

import cats.Order
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.{Int64Intrinsics, Lit, PackageName, PredefNames}

/** The value interpretation for both operands of a Matchless comparison. */
enum BuiltinCompareDomain(val namespace: String) derives CanEqual {
  case IntDomain extends BuiltinCompareDomain("int")
  case Int64Domain extends BuiltinCompareDomain("i64")
  case Float64Domain extends BuiltinCompareDomain("f64")
  case StringDomain extends BuiltinCompareDomain("str")
  case CharDomain extends BuiltinCompareDomain("char")
}

object BuiltinCompareDomain {
  given Order[BuiltinCompareDomain] = Order.by(_.ordinal)

  def ofLiteral(lit: Lit): BuiltinCompareDomain =
    lit match {
      case Lit.Integer(_) => IntDomain
      case Lit.Int64(_)   => Int64Domain
      case _: Lit.Float64 => Float64Domain
      case _: Lit.Str     => StringDomain
      case _: Lit.Chr     => CharDomain
    }

  private[matchless] val byNamespace: Map[String, BuiltinCompareDomain] =
    values.iterator.map(d => (d.namespace, d)).toMap

  private[matchless] def eqBuiltinDomain(
      pack: PackageName,
      fnName: Bindable
  ): Option[BuiltinCompareDomain] =
    if (pack.isPredef)
      fnName match {
        case PredefNames.eq_Int     => Some(IntDomain)
        case PredefNames.eq_Float64 => Some(Float64Domain)
        case PredefNames.eq_Char    => Some(CharDomain)
        case _                      => None
      }
    else
      Int64Intrinsics.get(pack, fnName) match {
        case Some(Int64Intrinsics.Intrinsic.EqInt64) => Some(Int64Domain)
        case _ => None
      }

  private val comparisons = Map(
    Name.fromBindable(PredefNames.cmp_Int) -> IntDomain,
    Name.fromBindable(PredefNames.cmp_Float64) -> Float64Domain,
    Name.fromBindable(PredefNames.cmp_String) -> StringDomain,
    Name.fromBindable(PredefNames.cmp_Char) -> CharDomain
  )
  private val CmpInt64 = Name.fromBindable(Int64Intrinsics.Intrinsic.CmpInt64.name)

  private def cmpBuiltinDomain[A](fn: Expr[A]): Option[BuiltinCompareDomain] =
    fn match {
      case PredefGlobal(name) => comparisons.get(name)
      case Global(_, Int64Intrinsics.packageName, CmpInt64) => Some(Int64Domain)
      case _ => None
    }

  // The domain and the two operands of a call to one of those comparisons.
  private[matchless] def cmpBuiltinArgs[A](
      expr: Expr[A]
  ): Option[(BuiltinCompareDomain, Expr[A], Expr[A])] =
    expr match {
      case App(fn, NonEmptyList(left, right :: Nil)) =>
        cmpBuiltinDomain(fn).map((_, left, right))
      case _ =>
        None
    }
}
