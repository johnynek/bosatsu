package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Name
import dev.bosatsu.Value._
import EqCompare.given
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

  private lazy val addKey = resolve(PredefName.value("add_Dict")).asFn
  private lazy val getKey = resolve(PredefName.value("get_Dict")).asFn
  private lazy val removeKey = resolve(PredefName.value("remove_Dict")).asFn
  private lazy val items = resolve(PredefName.value("items_Dict")).asFn

  // Read the private Tree representation and compute each size and height
  // independently of the caches.
  private def checkedSizeAndHeight(tree: Value): (Int, Int) = {
    val node = tree.asSum
    (node.variant, node.value) match {
      case (0, ProductValue()) => (0, 0)
      case (1, ProductValue(VInt(size), VInt(height), item, left, right)) =>
        val (leftSize, leftHeight) = checkedSizeAndHeight(left)
        val (rightSize, rightHeight) = checkedSizeAndHeight(right)
        val actualSize = 1 + leftSize + rightSize
        val actualHeight = 1 + math.max(leftHeight, rightHeight)
        assertEquals(
          size.intValueExact(),
          actualSize,
          s"cached size at ${item.show}"
        )
        assertEquals(
          height.intValueExact(),
          actualHeight,
          s"cached height at ${item.show}"
        )
        assert(
          math.abs(leftHeight - rightHeight) <= 1,
          s"unbalanced at ${item.show}"
        )
        (actualSize, actualHeight)
      case _ => fail(s"unexpected Tree node ${tree.show}")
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

    versions.foreach { case (dict, expected) => checkContents(dict, expected) }
  }

  private def checkContents(
      dict: Value,
      expected: SortedMap[Int, Int]
  ): Unit = {
    val pairs = expected.toList.map { case (k, v) => Tuple(VInt(k), VInt(v)) }
    assertEquals(items(NonEmptyList.one(dict)), VList(pairs))
    dict match {
      case ProductValue(_, tree) =>
        val (size, _) = checkedSizeAndHeight(tree)
        assertEquals(size, expected.size)
      case other => fail(s"unexpected Dict ${other.show}")
    }
  }

  List("left" -> 0, "right" -> 4).foreach { case (side, missingKey) =>
    test(
      s"repeatedly removing a missing key to the $side preserves subtree sizes"
    ) {
      val expected = SortedMap(1 -> 10, 2 -> 20, 3 -> 30)
      val base = List(2, 1, 3).foldLeft(emptyDict) { (dict, key) =>
        addKey(NonEmptyList.of(dict, VInt(key), VInt(expected(key))))
      }
      Iterator
        .iterate(base)(dict =>
          removeKey(NonEmptyList.of(dict, VInt(missingKey)))
        )
        .take(4)
        .foreach(dict => checkContents(dict, expected))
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
    val orders =
      List(List(3, 2, 1), List(1, 2, 3), List(3, 1, 2), List(1, 3, 2))
    orders.foreach(keys => checkHistory(keys.map(k => k -> (k * 10))))
  }

  property(
    "every prefix of an insertion history has exact sizes and bindings"
  ) {
    val histories = for {
      root <- Gen.choose(-4, 4)
      key <- Gen.oneOf(root - 1, root + 1)
      value <- Gen.choose(-20, 20)
      length <- Gen.choose(0, 60)
      tail <- Gen.listOfN(
        length,
        Gen.zip(Gen.choose(-4, 4), Gen.choose(-20, 20))
      )
    } yield {
      val overwrite = key -> (value + 1)
      (root -> 0) :: (key -> value) :: overwrite :: overwrite :: tail
    }

    forAll(histories)(checkHistory)
  }

  property(
    "mixed additions and removals preserve AVL invariants and bindings"
  ) {
    val histories = Gen.listOfN(
      80,
      Gen.zip(Gen.choose(-12, 12), Gen.option(Gen.choose(-20, 20)))
    )

    forAll(histories) { history =>
      val _ = history.foldLeft((emptyDict, SortedMap.empty[Int, Int])) {
        case ((dict, expected), (key, value)) =>
          val (next, updated) = value match {
            case Some(v) =>
              val next = addKey(NonEmptyList.of(dict, VInt(key), VInt(v)))
              (next, expected.updated(key, v))
            case None =>
              val next = removeKey(NonEmptyList.of(dict, VInt(key)))
              (next, expected.removed(key))
          }
          checkContents(next, updated)
          val lookup =
            updated.get(key).fold(VOption.none)(v => VOption.some(VInt(v)))
          assertEquals(getKey(NonEmptyList.of(next, VInt(key))), lookup)
          (next, updated)
      }
    }
  }
}
