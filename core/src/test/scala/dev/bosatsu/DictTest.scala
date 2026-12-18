package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Name
import dev.bosatsu.Value._
import dev.bosatsu.library.LibraryEvaluation
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedMap

class DictTest extends munit.ScalaCheckSuite with ParTest {
  private final case class DictFns(
      emptyDict: Value,
      addKey: Value,
      getKey: Value,
      items: Value
  )

  // LibraryEvaluation needs ParTest's execution context, so resolve the
  // compiled Predef functions only after the suite has started.
  private lazy val dictFns: DictFns = {
    val packages: PackageMap.Typed[Region] =
      PackageMap.empty + PackageMap.predefCompiled
    val evaluation =
      LibraryEvaluation.fromPackageMap(packages, Predef.jvmExternals)

    def resolve(name: String): Value =
      evaluation
        .evaluateNameValue(PackageName.PredefName, Name(name))
        .fold(err => fail(s"could not evaluate Predef::$name: $err"), identity)
        ._1
        .value

    DictFns(
      resolve("empty_Dict"),
      resolve("add_key"),
      resolve("get_key"),
      resolve("items")
    )
  }

  private lazy val intOrder: Value =
    FnValue {
      case NonEmptyList(left, right :: Nil) => PredefImpl.cmp_Int(left, right)
      case args => fail(s"expected two Int arguments for Order, found $args")
    }

  private def emptyDict: Value =
    dictFns.emptyDict.applyAll(NonEmptyList.one(intOrder))

  private def addKey(dict: Value, key: Int, value: Int): Value =
    dictFns.addKey.applyAll(
      NonEmptyList(dict, VInt(key) :: VInt(value) :: Nil)
    )

  private def getKey(dict: Value, key: Int): Option[Int] =
    dictFns.getKey.applyAll(NonEmptyList(dict, VInt(key) :: Nil)) match {
      case VOption(Some(value)) => Some(intValue(value))
      case VOption(None)        => None
      case other                => fail(s"expected an Option from get_key, found $other")
    }

  private def publicItems(dict: Value): List[(Int, Int)] =
    dictFns.items.applyAll(NonEmptyList.one(dict)) match {
      case VList(items) =>
        items.map {
          case ProductValue(key, value) => (intValue(key), intValue(value))
          case other => fail(s"expected an (Int, Int) item from Dict.items, found $other")
        }
      case other => fail(s"expected a List from Dict.items, found $other")
    }

  private def intValue(value: Value): Int =
    value match {
      case VInt(number) => number.intValueExact()
      case other        => fail(s"expected an Int value, found $other")
    }

  private def treeOf(dict: Value): Value =
    dict match {
      case ProductValue(_, tree) => tree
      case other                 => fail(s"expected a two-field Dict, found $other")
    }

  private def checkedNodeCount(tree: Value): Int =
    tree match {
      case sum: SumValue if sum.variant == 0 =>
        assertEquals(sum.value.values.length, 0, "Empty tree has a payload")
        0
      case sum: SumValue if sum.variant == 1 =>
        sum.value match {
          case ProductValue(VInt(cachedSize), VInt(_), _, left, right) =>
            val actualSize =
              1 + checkedNodeCount(left) + checkedNodeCount(right)
            assertEquals(
              cachedSize.intValueExact(),
              actualSize,
              s"cached subtree size for $tree"
            )
            actualSize
          case other =>
            fail(s"expected a five-field Branch payload, found $other")
        }
      case sum: SumValue =>
        fail(s"expected Tree variant 0 or 1, found ${sum.variant}")
      case other =>
        fail(s"expected a SumValue tree, found $other")
    }

  private def assertContents(dict: Value, expected: SortedMap[Int, Int]): Unit = {
    assertEquals(publicItems(dict), expected.toList)
    expected.foreach { case (key, value) =>
      assertEquals(getKey(dict, key), Some(value))
    }
  }

  private def assertDictionary(
      dict: Value,
      expected: SortedMap[Int, Int]
  ): Unit = {
    assertContents(dict, expected)
    assertEquals(checkedNodeCount(treeOf(dict)), expected.size)
  }

  private def buildDict(items: List[(Int, Int)]): Value =
    items.foldLeft(emptyDict) { case (dict, (key, value)) =>
      addKey(dict, key, value)
    }

  private val insertionHistoryGen: Gen[List[(Int, Int)]] =
    for {
      key <- Gen.choose(-4, 4)
      oldValue <- Gen.choose(-20, 20)
      tail <- Gen
        .listOf(Gen.zip(Gen.choose(-4, 4), Gen.choose(-20, 20)))
        .map(_.take(61))
    } yield (key -> oldValue) ::
      (key -> (oldValue + 1)) ::
      (key -> (oldValue + 1)) ::
      tail

  test("empty dictionaries and fresh insertions have exact cached sizes") {
    val empty = emptyDict
    assertDictionary(empty, SortedMap.empty)

    val inserted = addKey(empty, 2, 20)
    assertDictionary(inserted, SortedMap(2 -> 20))
    assertDictionary(empty, SortedMap.empty)
  }

  test("overwriting a left child preserves bindings and the original dictionary") {
    val original = buildDict(List(2 -> 20, 1 -> 10))
    val changed = addKey(original, 1, 11)

    assertDictionary(original, SortedMap(1 -> 10, 2 -> 20))
    assertContents(changed, SortedMap(1 -> 11, 2 -> 20))
    assertEquals(checkedNodeCount(treeOf(changed)), 2)
  }

  test("overwriting a right child preserves bindings and the original dictionary") {
    val original = buildDict(List(2 -> 20, 3 -> 30))
    val changed = addKey(original, 3, 31)

    assertDictionary(original, SortedMap(2 -> 20, 3 -> 30))
    assertContents(changed, SortedMap(2 -> 20, 3 -> 31))
    assertEquals(checkedNodeCount(treeOf(changed)), 2)
  }

  test("repeating an existing pair does not increase cached sizes") {
    val original = buildDict(List(2 -> 20, 1 -> 10))
    val firstWrite = addKey(original, 1, 10)
    val secondWrite = addKey(firstWrite, 1, 10)

    assertContents(original, SortedMap(1 -> 10, 2 -> 20))
    assertContents(firstWrite, SortedMap(1 -> 10, 2 -> 20))
    assertContents(secondWrite, SortedMap(1 -> 10, 2 -> 20))
    assertEquals(checkedNodeCount(treeOf(secondWrite)), 2)
  }

  test("overwriting the root preserves the number of bindings") {
    val original = buildDict(List(2 -> 20, 1 -> 10, 3 -> 30))
    val changed = addKey(original, 2, 21)

    assertDictionary(original, SortedMap(1 -> 10, 2 -> 20, 3 -> 30))
    assertDictionary(changed, SortedMap(1 -> 10, 2 -> 21, 3 -> 30))
  }

  test("overwriting a deeper binding preserves all cached ancestor sizes") {
    val original = buildDict(List(4 -> 40, 2 -> 20, 6 -> 60, 1 -> 10))
    val changed = addKey(original, 1, 11)

    assertDictionary(original, SortedMap(1 -> 10, 2 -> 20, 4 -> 40, 6 -> 60))
    assertContents(changed, SortedMap(1 -> 11, 2 -> 20, 4 -> 40, 6 -> 60))
    assertEquals(checkedNodeCount(treeOf(changed)), 4)
  }

  test("insertion rotations preserve cached sizes at every prefix") {
    val insertionOrders = List(
      List(3, 2, 1),
      List(1, 2, 3),
      List(3, 1, 2),
      List(1, 3, 2)
    )

    insertionOrders.foreach { order =>
      order.foldLeft((emptyDict, SortedMap.empty[Int, Int])) {
        case ((dict, expected), key) =>
          val value = key * 10
          val nextDict = addKey(dict, key, value)
          val nextExpected = expected.updated(key, value)
          assertDictionary(nextDict, nextExpected)
          (nextDict, nextExpected)
      }
    }
  }

  test("insertion histories keep cached sizes, items, and lookups in sync") {
    forAll(insertionHistoryGen) { history =>
      val empty = emptyDict
      assertDictionary(empty, SortedMap.empty)

      var dict = empty
      var expected = SortedMap.empty[Int, Int]
      history.foreach { case (key, value) =>
        val nextDict = addKey(dict, key, value)
        val nextExpected = expected.updated(key, value)
        assertDictionary(nextDict, nextExpected)
        assertEquals(getKey(nextDict, key), Some(value))
        dict = nextDict
        expected = nextExpected
      }
    }
  }
}
