package dev.bosatsu.matchless

import dev.bosatsu.{Lit, PredefImpl, StringUtil}

enum CompareRel derives CanEqual {
  case Eq, Ne, Lt, Lte, Gt, Gte

  def swapped: CompareRel =
    this match {
      case CompareRel.Eq  => CompareRel.Eq
      case CompareRel.Ne  => CompareRel.Ne
      case CompareRel.Lt  => CompareRel.Gt
      case CompareRel.Lte => CompareRel.Gte
      case CompareRel.Gt  => CompareRel.Lt
      case CompareRel.Gte => CompareRel.Lte
    }

  def holds(cmp: Int): Boolean =
    this match {
      case CompareRel.Eq  => cmp == 0
      case CompareRel.Ne  => cmp != 0
      case CompareRel.Lt  => cmp < 0
      case CompareRel.Lte => cmp <= 0
      case CompareRel.Gt  => cmp > 0
      case CompareRel.Gte => cmp >= 0
    }

  def compareFloat64(left: Double, right: Double): Boolean =
    holds(PredefImpl.compareFloat64Total(left, right))

  def compareLiterals(left: Lit, right: Lit): Option[Boolean] =
    (left, right) match {
      case (Lit.Int64(lhs), Lit.Int64(rhs)) =>
        Some(holds(lhs.compare(rhs)))
      case (Lit.Integer(lhs), Lit.Integer(rhs)) =>
        Some(holds(lhs.compareTo(rhs)))
      case (lhs: Lit.Chr, rhs: Lit.Chr) =>
        Some(holds(Integer.compare(lhs.toCodePoint, rhs.toCodePoint)))
      case (lhs: Lit.StringMatchResult, rhs: Lit.StringMatchResult) =>
        Some(holds(StringUtil.codePointCompare(lhs.asStr, rhs.asStr)))
      case (lhs: Lit.Float64, rhs: Lit.Float64) =>
        Some(compareFloat64(lhs.toDouble, rhs.toDouble))
      case _ =>
        None
    }
}

object CompareRel {
  val comparisonTrueVariants: Set[Int] =
    Set(0, 1, 2)

  // Match lowering observes Comparison values only through the LT/EQ/GT
  // constructors, so every total boolean observation must collapse to one
  // relation or a constant.
  def comparisonObservation(
      trueVariants: Set[Int]
  ): Either[Boolean, CompareRel] =
    if (trueVariants.isEmpty) Left(false)
    else if (trueVariants == Set(0)) Right(CompareRel.Lt)
    else if (trueVariants == Set(0, 1)) Right(CompareRel.Lte)
    else if (trueVariants == Set(1)) Right(CompareRel.Eq)
    else if (trueVariants == Set(1, 2)) Right(CompareRel.Gte)
    else if (trueVariants == Set(2)) Right(CompareRel.Gt)
    else if (trueVariants == Set(0, 2)) Right(CompareRel.Ne)
    else if (trueVariants == comparisonTrueVariants) Left(true)
    else {
      // total boolean matches over Comparison only have these subsets
      // $COVERAGE-OFF$
      throw new IllegalStateException(
        s"unexpected Comparison observation: $trueVariants"
      )
      // $COVERAGE-ON$
    }
}
