package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.{Int64Intrinsics, PackageName, PredefName, PredefNames}

// The built-in orders whose comparisons lower to a relation. `cmp_Int` and
// `cmp_Float64` are predef externals and `cmp_Int64` is an intrinsic.
private[matchless] enum BuiltinCompareDomain derives CanEqual {
  case IntDomain, Int64Domain, Float64Domain

  def comparePredicate[A](
      left: CheapExpr[A],
      rel: CompareRel,
      right: CheapExpr[A]
  ): BoolExpr[A] =
    this match {
      case BuiltinCompareDomain.IntDomain =>
        CompareInt(left, rel, right)
      case BuiltinCompareDomain.Int64Domain =>
        CompareInt64(left, rel, right)
      case BuiltinCompareDomain.Float64Domain =>
        CompareFloat64(left, rel, right)
    }
}

private[matchless] object BuiltinCompareDomain {
  private val cmpIntName = PredefNames.cmp_Int
  private val cmpFloat64Name = PredefName.value("cmp_Float64")

  private def cmpBuiltinDomain(
      pack: PackageName,
      fnName: Bindable
  ): Option[BuiltinCompareDomain] =
    if ((pack == PackageName.PredefName) && (fnName == cmpIntName))
      Some(BuiltinCompareDomain.IntDomain)
    else if ((pack == PackageName.PredefName) && (fnName == cmpFloat64Name))
      Some(BuiltinCompareDomain.Float64Domain)
    else
      Int64Intrinsics.get(pack, fnName) match {
        case Some(Int64Intrinsics.Intrinsic.CmpInt64) =>
          Some(BuiltinCompareDomain.Int64Domain)
        case _ => None
      }

  // The domain and the two operands of a call to one of those comparisons.
  private[matchless] def cmpBuiltinArgs[A](
      expr: Expr[A]
  ): Option[(BuiltinCompareDomain, Expr[A], Expr[A])] =
    expr match {
      case App(Global(_, pack, fnName), NonEmptyList(left, right :: Nil)) =>
        cmpBuiltinDomain(pack, fnName).map((_, left, right))
      case _ =>
        None
    }
}
