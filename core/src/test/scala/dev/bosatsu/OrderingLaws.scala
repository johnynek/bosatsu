package dev.bosatsu

import cats.{Eq, Order}
import munit.Assertions._

object OrderingLaws {
  def law[A: Ordering](a: A, b: A, c: A): Unit = {
    val ord = implicitly[Ordering[A]]

    if (ord.lteq(a, b) && ord.lteq(b, c)) assert(ord.lteq(a, c))
    if (ord.gteq(a, b) && ord.gteq(b, c)) assert(ord.gteq(a, c))
    if (ord.lt(a, b) && ord.lt(b, c)) assert(ord.lt(a, c))
    if (ord.gt(a, b) && ord.gt(b, c)) assert(ord.gt(a, c))
    if (ord.equiv(a, b) && ord.equiv(b, c)) assert(ord.equiv(a, c))

    if (ord.lteq(a, b) && ord.gteq(a, b)) assert(ord.equiv(a, b))

    assertEquals(ord.lt(a, b), !ord.gteq(a, b))
    assertEquals(ord.lt(a, b), (ord.compare(a, b) < 0))
    assertEquals(ord.lteq(a, b), (ord.lt(a, b) || ord.equiv(a, b)))
    assertEquals(ord.lteq(a, b), (ord.compare(a, b) <= 0))
    assertEquals(ord.gt(a, b), !ord.lteq(a, b))
    assertEquals(ord.gt(a, b), (ord.compare(a, b) > 0))
    assertEquals(ord.gteq(a, b), (ord.gt(a, b) || ord.equiv(a, b)))
    assertEquals(ord.gteq(a, b), (ord.compare(a, b) >= 0))
    assertEquals(ord.equiv(a, b), !(ord.lt(a, b) || ord.gt(a, b)))
    assertEquals(ord.equiv(a, b), (ord.compare(a, b) == 0))

    assertEquals(ord.lteq(a, b), ord.gteq(b, a))
    assertEquals(ord.lteq(a, c), ord.gteq(c, a))
    assertEquals(ord.lteq(b, c), ord.gteq(c, b))

    assert(ord.equiv(a, a))
    assert(ord.equiv(b, b))
    assert(ord.equiv(c, c))

    ()
  }

  def forOrder[A: Order](a: A, b: A, c: A) =
    law(a, b, c)(using Order[A].toOrdering)

  // Take the reference Eq explicitly. Implicit search can return the very
  // Order we are testing, masking distinct keys that compare as equal.
  def forOrderWithEq[A: Order](a: A, b: A, c: A)(expected: Eq[A]): Unit = {
    forOrder(a, b, c)

    def check(x: A, y: A): Unit = {
      val same = expected.eqv(x, y)
      assertEquals(Order[A].compare(x, y) == 0, same)
      assertEquals(Order[A].eqv(x, y), same)
    }

    check(a, b)
    check(b, c)
    check(c, a)
  }
}
