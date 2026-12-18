package dev.bosatsu

import cats.data.NonEmptyList
import org.scalacheck.Gen
import org.scalacheck.Prop.forAllNoShrink
import scala.concurrent.duration.DurationInt

class BosatsuJsonTest extends munit.ScalaCheckSuite with ParTest {
  override val munitTimeout = 10.minutes

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(100)
      .withMaxDiscardRatio(10)

  private val jsonPackage = PackageName.parts("Bosatsu", "Json")
  private val charSource = Predef.loadFileInCompile("test_workspace/Char.bosatsu")
  private val float64Source =
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
  private val lazySource =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Lazy.bosatsu")
  private val evalSource =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Eval.bosatsu")
  private val jsonSource =
    Predef
      .loadFileInCompile("test_workspace/Bosatsu/Json.bosatsu")
      .replace(
        "export Json(), parse_Json, render_Json, eq_Json, Optional(), Nullable()",
        """export (
  Json(),
  parse_Json,
  render_Json,
  eq_Json,
  Optional(),
  Nullable(),
  json_test_node_count,
  json_test_shared_rows_count,
  json_test_deep_node_count
)"""
      ) +
      """

# Test-only wrappers expose the private production helpers only in this loaded
# source copy, without adding exports to the checked-in Bosatsu module.
def json_test_node_count(value: Json) -> Int:
  json_node_count(value)

def json_test_shared_rows_count() -> Int:
  row = JArray(replicate_List(JNull, 334))
  value = JArray(replicate_List(row, 1000))
  json_node_count(value)

def json_test_deep_node_count(depth: Int) -> Int:
  value = range(depth).foldl_List(JNull, (child, _) -> JArray([child]))
  json_node_count(value)
"""

  private lazy val compiledModule: PackageMap.Compiled = {
    var result: Option[PackageMap.Compiled] = None
    TestUtils.testInferred(
      List(charSource, float64Source, lazySource, evalSource, jsonSource),
      jsonPackage.asString,
      (pm, _) => result = Some(pm)
    )
    result.getOrElse(fail(s"failed to compile ${jsonPackage.asString}"))
  }

  private lazy val evaluation = Evaluation(compiledModule, Predef.jvmExternals)

  private def topLevelValue(name: String): Value =
    evaluation
      .evaluateName(jsonPackage, Identifier.Name(name))
      .map(_._1.value)
      .getOrElse(fail(s"missing $name in ${jsonPackage.asString}"))

  private lazy val nodeCountFunction = topLevelValue("json_test_node_count")
  private lazy val sharedRowsCountFunction =
    topLevelValue("json_test_shared_rows_count")
  private lazy val deepNodeCountFunction =
    topLevelValue("json_test_deep_node_count")

  private def callIntFunction(fn: Value, arg: Value): Int =
    fn.applyAll(NonEmptyList.one(arg)) match {
      case Value.VInt(value) => value.intValueExact()
      case other              => fail(s"expected an Int result, got $other")
    }

  private sealed trait JsonModel derives CanEqual
  private case object NullModel extends JsonModel
  private final case class BoolModel(value: Boolean) extends JsonModel
  private final case class StringModel(value: String) extends JsonModel
  private final case class IntModel(value: Int) extends JsonModel
  private final case class FloatModel(value: Double) extends JsonModel
  private final case class ArrayModel(items: List[JsonModel]) extends JsonModel
  private final case class ObjectModel(
      entries: List[(String, JsonModel)]
  ) extends JsonModel

  private def nodeCount(value: JsonModel): Int =
    value match {
      case NullModel | BoolModel(_) | StringModel(_) | IntModel(_) |
          FloatModel(_) =>
        1
      case ArrayModel(items) => 1 + items.iterator.map(nodeCount).sum
      case ObjectModel(entries) =>
        1 + entries.iterator.map { case (_, child) => nodeCount(child) }.sum
    }

  private def toBosatsuValue(value: JsonModel): Value =
    value match {
      // These variant indices follow the Json enum constructor order.
      case NullModel => Value.SumValue(0, Value.UnitValue)
      case BoolModel(value) =>
        Value.SumValue(
          1,
          Value.ProductValue.single(if (value) Value.True else Value.False)
        )
      case StringModel(value) =>
        Value.SumValue(2, Value.ProductValue.single(Value.Str(value)))
      case IntModel(value) =>
        Value.SumValue(3, Value.ProductValue.single(Value.VInt(value)))
      case FloatModel(value) =>
        Value.SumValue(4, Value.ProductValue.single(Value.VFloat(value)))
      case ArrayModel(items) =>
        Value.SumValue(
          5,
          Value.ProductValue.single(
            Value.VList(items.map(toBosatsuValue))
          )
        )
      case ObjectModel(entries) =>
        Value.SumValue(
          6,
          Value.ProductValue.single(
            Value.VList(entries.map { case (key, child) =>
              Value.Tuple(Value.Str(key), toBosatsuValue(child))
            })
          )
        )
    }

  private def genText: Gen[String] =
    Gen.choose(0, 8).flatMap { size =>
      Gen.listOfN(size, Gen.alphaChar).map(_.mkString)
    }

  private def genJsonAt(depth: Int): Gen[JsonModel] = {
    val scalar = Gen.frequency(
      2 -> Gen.const(NullModel),
      2 -> Gen.oneOf(true, false).map(BoolModel(_)),
      2 -> genText.map(StringModel(_)),
      2 -> Gen.choose(-10000, 10000).map(IntModel(_)),
      1 -> Gen.choose(-10000, 10000).map(value => FloatModel(value.toDouble / 10.0))
    )

    if (depth == 0) scalar
    else {
      val array = Gen.choose(0, 3).flatMap { size =>
        Gen.listOfN(size, genJsonAt(depth - 1)).map(ArrayModel(_))
      }
      val obj = Gen.choose(0, 3).flatMap { size =>
        Gen.listOfN(
          size,
          for {
            key <- genText
            value <- genJsonAt(depth - 1)
          } yield key -> value
        ).map(ObjectModel(_))
      }
      Gen.frequency(6 -> scalar, 2 -> array, 2 -> obj)
    }
  }

  private val genJson: Gen[JsonModel] =
    Gen.sized(size => genJsonAt(size.min(4)))

  test("actual Bosatsu Json module assertions pass") {
    val testValue = evaluation.evalTest(jsonPackage) match {
      case Left(error) => fail(s"test discovery failed: $error")
      case Right(None) => fail(s"missing tests in ${jsonPackage.asString}")
      case Right(Some(result)) => result.value
    }
    assert(testValue.assertions > 0)
    assertEquals(testValue.failureCount, 0)
  }

  test("scalar and empty containers each count as one node") {
    List(
      NullModel,
      BoolModel(true),
      StringModel("text"),
      IntModel(42),
      FloatModel(3.5),
      ArrayModel(Nil),
      ObjectModel(Nil)
    ).foreach { value =>
      assertEquals(callIntFunction(nodeCountFunction, toBosatsuValue(value)), 1)
    }
  }

  test("mixed arrays and objects count every child value") {
    val value = ObjectModel(
      List(
        "array" -> ArrayModel(List(NullModel, BoolModel(true))),
        "object" -> ObjectModel(List("integer" -> IntModel(4)))
      )
    )
    assertEquals(callIntFunction(nodeCountFunction, toBosatsuValue(value)), 6)
  }

  property("deferred node counting matches an independent occurrence model") {
    forAllNoShrink(genJson) { value =>
      callIntFunction(nodeCountFunction, toBosatsuValue(value)) == nodeCount(value)
    }
  }

  test("counting includes each occurrence of a shared array row") {
    assertEquals(callIntFunction(sharedRowsCountFunction, Value.UnitValue), 335001)
  }

  test("counting 4,096 singleton arrays does not grow the call stack") {
    assertEquals(
      callIntFunction(deepNodeCountFunction, Value.VInt(4096)),
      4097
    )
  }
}
