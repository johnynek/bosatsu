package dev.bosatsu.rankn

import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class DataReprTest extends munit.ScalaCheckSuite {
  import DataRepr.EnumFamily

  test("the families of Bool, Comparison, Option and List") {
    assertEquals(EnumFamily.fromArities(0 :: 0 :: Nil), EnumFamily.AllConstants)
    assertEquals(
      EnumFamily.fromArities(0 :: 0 :: 0 :: Nil),
      EnumFamily.AllConstants
    )
    // None, Some(a)
    assertEquals(
      EnumFamily.fromArities(0 :: 1 :: Nil),
      EnumFamily.SingleBoxed(1)
    )
    // EmptyList, NonEmptyList(head, tail)
    assertEquals(
      EnumFamily.fromArities(0 :: 2 :: Nil),
      EnumFamily.SingleBoxed(1)
    )
    // the variant with fields need not be the last
    assertEquals(
      EnumFamily.fromArities(3 :: 0 :: 0 :: Nil),
      EnumFamily.SingleBoxed(0)
    )
    assertEquals(EnumFamily.fromArities(1 :: 2 :: Nil), EnumFamily.ManyBoxed)
    assertEquals(
      EnumFamily.fromArities(0 :: 1 :: 0 :: 1 :: Nil),
      EnumFamily.ManyBoxed
    )
  }

  property("the family is decided by which variants have fields") {
    forAll(Gen.listOf(Gen.choose(0, 3))) { arities =>
      val boxed = arities.zipWithIndex.filter(_._1 > 0).map(_._2)
      val family = EnumFamily.fromArities(arities)
      boxed match {
        case Nil      => assertEquals(family, EnumFamily.AllConstants)
        case v :: Nil => assertEquals(family, EnumFamily.SingleBoxed(v))
        case _        => assertEquals(family, EnumFamily.ManyBoxed)
      }
      // every variant of the enum reports the same family
      arities.zipWithIndex.foreach { case (arity, variant) =>
        assertEquals(DataRepr.Enum(variant, arity, arities).family, family)
      }
    }
  }
}
