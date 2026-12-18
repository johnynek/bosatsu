package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Name
import dev.bosatsu.Value._
import dev.bosatsu.library.LibraryEvaluation
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedMap

class DictTest extends munit.ScalaCheckSuite with ParTest {
  // ParTest supplies the execution context in beforeAll.
  private lazy val predef = LibraryEvaluation.fromPackageMap(
    PackageMap.empty + PackageMap.predefCompiled,
    Predef.jvmExternals
  )

  private def resolve(name: Name): Value =
    predef
      .evaluateNameValue(PackageName.PredefName, name)
      .fold(err => fail(s"could not evaluate $name: $err"), identity)
      ._1
      .value

  private lazy val emptyDict = {
    // Order is a single-field struct, represented by its comparison function.
    val intOrder = FnValue {
      case NonEmptyList(left, right :: Nil) => PredefImpl.cmp_Int(left, right)
      case args => fail(s"expected two Int arguments for Order, found $args")
    }
    resolve(PredefName.value("empty_Dict")).applyAll(NonEmptyList.one(intOrder))
  }

  private lazy val addKey = resolve(PredefName.value("add_key")).asFn
  private lazy val getKey = resolve(PredefName.value("get_key")).asFn
  private lazy val items = resolve(PredefName.value("items")).asFn

  // Like VDict, inspect the private Tree representation. Neither items nor
  // get_key reads the cache, so count nodes independently at every branch.
  private def checkedSize(tree: Value): Int = {
    val node = tree.asSum
    (node.variant, node.value) match {
      case (0, UnitValue) => 0
      case (1, ProductValue(VInt(size), _, item, left, right)) =>
        val actual = 1 + checkedSize(left) + checkedSize(right)
        assertEquals(size.intValueExact(), actual, s"cached size at $item")
        actual
      case other => fail(s"unexpected Tree node $other")
    }
  }

  private def checkHistory(writes: List[(Int, Int)]): Unit = {
    // Inspect earlier versions after all writes to check persistence too.
    val versions = writes.scanLeft((emptyDict, SortedMap.empty[Int, Int])) {
      case ((dict, expected), (key, value)) =>
        val next = addKey(NonEmptyList.of(dict, VInt(key), VInt(value)))
        assertEquals(
          getKey(NonEmptyList.of(next, VInt(key))),
          VOption.some(VInt(value))
        )
        (next, expected.updated(key, value))
    }

    versions.foreach { case (dict, expected) =>
      val pairs = expected.toList.map { case (k, v) => Tuple(VInt(k), VInt(v)) }
      assertEquals(items(NonEmptyList.one(dict)), VList(pairs))
      dict match {
        case ProductValue(_, tree) =>
          assertEquals(checkedSize(tree), expected.size)
        case other => fail(s"unexpected Dict $other")
      }
    }
  }

  test("overwriting a left child keeps the root size at two") {
    checkHistory(List(2 -> 20, 1 -> 10, 1 -> 11))
  }

  test("overwriting a right child keeps the root size at two") {
    checkHistory(List(2 -> 20, 3 -> 30, 3 -> 31))
  }

  test("writing the same pair repeatedly preserves ancestor sizes") {
    checkHistory(List(2 -> 20, 1 -> 10, 1 -> 10, 1 -> 10))
  }

  test("overwriting the root or a deeper key preserves every subtree size") {
    val base = List(4 -> 40, 2 -> 20, 6 -> 60, 1 -> 10)
    checkHistory(base ++ List(4 -> 41, 1 -> 11))
  }

  test("all four insertion rotations preserve subtree sizes") {
    val orders = List(List(3, 2, 1), List(1, 2, 3), List(3, 1, 2), List(1, 3, 2))
    orders.foreach(keys => checkHistory(keys.map(k => k -> (k * 10))))
  }

  property("every prefix of an insertion history has exact sizes and bindings") {
    val histories = for {
      root <- Gen.choose(-4, 4)
      key <- Gen.oneOf(root - 1, root + 1)
      value <- Gen.choose(-20, 20)
      length <- Gen.choose(0, 60)
      tail <- Gen.listOfN(length, Gen.zip(Gen.choose(-4, 4), Gen.choose(-20, 20)))
    } yield {
      val overwrite = key -> (value + 1)
      (root -> 0) :: (key -> value) :: overwrite :: overwrite :: tail
    }

    forAll(histories)(checkHistory)
  }
}
