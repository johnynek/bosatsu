package dev.bosatsu.rankn

import dev.bosatsu.Require

/** How is a non-external data type represented
  */

sealed abstract class DataRepr derives CanEqual

object DataRepr {
  sealed abstract class Nat(val isZero: Boolean) extends DataRepr

  case object ZeroNat extends Nat(true)
  case object SuccNat extends Nat(false)

  case class Enum(variant: Int, arity: Int, familyArities: List[Int])
      extends DataRepr {
    def family: EnumFamily = EnumFamily.fromArities(familyArities)
  }

  /** The shape of all the variants of an enum taken together, which is what
    * decides how compactly a backend can represent them. Like
    * [[DataFamily.Nat]], these are shapes that admit a cheaper
    * representation than the general one, but they depend only on the
    * arities of the variants, which every node that builds or inspects a
    * variant carries.
    */
  sealed abstract class EnumFamily derives CanEqual

  object EnumFamily {

    /** No variant has fields, as in Bool or Comparison: the number of a
      * variant is all there is to it.
      */
    case object AllConstants extends EnumFamily

    /** Exactly one variant has fields, as in Option or List. The others are
      * constants, so a value that has fields can only be this variant, and
      * does not need to say which one it is.
      */
    final case class SingleBoxed(variant: Int) extends EnumFamily

    /** Two or more variants have fields, so a value with fields has to
      * carry which variant it is.
      */
    case object ManyBoxed extends EnumFamily

    def fromArities(familyArities: List[Int]): EnumFamily =
      familyArities.zipWithIndex.collect {
        case (arity, variant) if arity > 0 => variant
      } match {
        case Nil            => AllConstants
        case variant :: Nil => SingleBoxed(variant)
        case _              => ManyBoxed
      }
  }
  // a struct with arity 1 can be elided, and is called a new-type
  case class Struct(arity: Int) extends DataRepr {
    Require(arity != 1)
  }
  case object NewType extends DataRepr
}

sealed abstract class DataFamily derives CanEqual

object DataFamily {
  case object Nat extends DataFamily
  case object Enum extends DataFamily
  case object Struct extends DataFamily
  case object NewType extends DataFamily
}
