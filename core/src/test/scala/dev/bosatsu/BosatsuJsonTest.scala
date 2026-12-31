package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.all.*
import EqCompare.given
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
  private val charSource =
    Predef.loadFileInCompile("test_workspace/Char.bosatsu")
  private val optionSource =
    Predef.loadFileInCompile("test_workspace/Option.bosatsu")
  private val float64Source =
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
  // Float64 imports it
  private val int64Source =
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu")
  private val lazySource =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Lazy.bosatsu")
  private val evalSource =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Eval.bosatsu")
  private val jsonSource =
    Predef
      .loadFileInCompile("test_workspace/Bosatsu/Json.bosatsu")
      .replace(
        "export Json(), string_to_Json, json_to_String, json_to_String_List, eq_Json, Optional(), Nullable()",
        """export (
  Json(),
  string_to_Json,
  json_to_String,
  json_to_String_List,
  eq_Json,
  Optional(),
  Nullable(),
  json_test_node_count,
  json_test_shared_rows_count,
  json_test_shared_rows_value,
  json_test_deep_node_count,
  json_test_deep_json,
  json_test_render_budget,
  json_test_render_with_budget
)"""
      ) +
      """

# Test-only wrappers expose the private production helpers only in this loaded
# source copy, without adding exports to the checked-in Bosatsu module.
def json_test_node_count(value: Json) -> Int:
  json_node_count(value)

def json_test_shared_rows_value() -> Json:
  row = JArray(replicate_List(JNull, 334))
  JArray(replicate_List(row, 1000))

def json_test_shared_rows_count() -> Int:
  json_node_count(json_test_shared_rows_value())

def json_test_deep_json(depth: Int) -> Json:
  range(depth).foldl_List(JNull, (child, _) -> JArray([child]))

def json_test_deep_node_count(depth: Int) -> Int:
  json_node_count(json_test_deep_json(depth))

def json_test_render_budget(value: Json) -> Int:
  render_budget(value)

def json_test_render_with_budget(value: Json, budget: Int) -> Option[String]:
  match render_tasks_with_budget(budget, [EmitValue(value)], []):
    case Some(rev_parts):
      Some(concat_all_String(rev_parts.reverse_List()))
    case None:
      None
"""

  private lazy val compiledModule: PackageMap.Compiled = {
    var result: Option[PackageMap.Compiled] = None
    TestUtils.testInferred(
      List(
        charSource,
        optionSource,
        int64Source,
        float64Source,
        lazySource,
        evalSource,
        jsonSource
      ),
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
  private lazy val sharedRowsValueFunction =
    topLevelValue("json_test_shared_rows_value")
  private lazy val deepJsonFunction = topLevelValue("json_test_deep_json")
  private lazy val renderBudgetFunction =
    topLevelValue("json_test_render_budget")
  private lazy val renderWithBudgetFunction =
    topLevelValue("json_test_render_with_budget")
  private lazy val publicParseFunction = topLevelValue("string_to_Json")
  private lazy val publicRenderFunction = topLevelValue("json_to_String")

  private def callIntFunction(fn: Value, arg: Value): Int =
    fn.applyAll(NonEmptyList.one(arg)) match {
      case Value.VInt(value) => value.intValueExact()
      case other             => fail(s"expected an Int result, got $other")
    }

  private def callStringFunction(fn: Value, arg: Value): String =
    fn.applyAll(NonEmptyList.one(arg)) match {
      case Value.Str(value) => value
      case other            => fail(s"expected a String result, got $other")
    }

  private def callOptionalStringFunction(
      fn: Value,
      arg1: Value,
      arg2: Value
  ): Option[String] =
    fn.applyAll(NonEmptyList.of(arg1, arg2)) match {
      case Value.VOption(Some(Value.Str(value))) => Some(value)
      case Value.VOption(None)                   => None
      case other => fail(s"expected an Option[String] result, got $other")
    }

  private def callPublicParse(input: String): Option[Value] =
    publicParseFunction.applyAll(NonEmptyList.one(Value.Str(input))) match {
      case Value.VOption(result) => result
      case other => fail(s"expected an Option[Json] result, got $other")
    }

  private def callPublicRender(value: Value): String =
    callStringFunction(publicRenderFunction, value)

  private def callRenderWithBudget(value: Value, budget: Int): Option[String] =
    callOptionalStringFunction(
      renderWithBudgetFunction,
      value,
      Value.VInt(budget)
    )

  sealed private trait JsonModel derives CanEqual
  private case object NullModel extends JsonModel
  final private case class BoolModel(value: Boolean) extends JsonModel
  final private case class StringModel(value: String) extends JsonModel
  final private case class IntModel(value: Int) extends JsonModel
  final private case class FloatModel(value: Double) extends JsonModel
  final private case class ArrayModel(items: List[JsonModel]) extends JsonModel
  final private case class ObjectModel(
      entries: List[(String, JsonModel)]
  ) extends JsonModel

  private def nodeCount(value: JsonModel): Int =
    value match {
      case NullModel | BoolModel(_) | StringModel(_) | IntModel(_) |
          FloatModel(_) =>
        1
      case ArrayModel(items)    => 1 + items.iterator.map(nodeCount).sum
      case ObjectModel(entries) =>
        1 + entries.iterator.map { case (_, child) => nodeCount(child) }.sum
    }

  private def expectedJsonString(value: String): String = {
    val escaped = value.iterator.map {
      case '"'          => "\\\""
      case '\\'         => "\\\\"
      case '\b'         => "\\b"
      case '\f'         => "\\f"
      case '\n'         => "\\n"
      case '\r'         => "\\r"
      case '\t'         => "\\t"
      case c if c < ' ' => f"\\u${c.toInt}%04x"
      case c            => c.toString
    }.mkString
    s"\"$escaped\""
  }

  private def expectedFloat(value: Double): String = {
    val raw = java.lang.Double.toString(value)
    if (raw.exists(c => c == '.' || c == 'e' || c == 'E')) raw
    else raw + ".0"
  }

  private def expectedJson(value: JsonModel): String =
    value match {
      case NullModel          => "null"
      case BoolModel(value)   => if (value) "true" else "false"
      case StringModel(text)  => expectedJsonString(text)
      case IntModel(number)   => number.toString
      case FloatModel(number) => expectedFloat(number)
      case ArrayModel(items)  =>
        items.iterator.map(expectedJson).mkString("[", ",", "]")
      case ObjectModel(entries) =>
        entries.iterator
          .map { case (key, child) =>
            s"${expectedJsonString(key)}:${expectedJson(child)}"
          }
          .mkString("{", ",", "}")
    }

  private def callZeroArgFunction(fn: Value): Value =
    fn.applyAll(NonEmptyList.one(Value.UnitValue))

  private def toBosatsuValue(value: JsonModel): Value =
    value match {
      // These variant indices follow the Json enum constructor order.
      case NullModel        => Value.SumValue(0, Value.UnitValue)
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
      // Include escapes and supplementary code points, but exclude spellings
      // such as "NaN" that parse as non-finite floats by design.
      val special = Gen.oneOf(
        "0",
        " ",
        "€",
        "👋",
        "\\",
        "\"",
        "\b",
        "\f",
        "\n",
        "\r",
        "\t",
        "\u0000"
      )
      val part = Gen.frequency(3 -> Gen.alphaChar.map(_.toString), 2 -> special)
      Gen.listOfN(size, part).map(_.mkString).suchThat { text =>
        !Set("nan", "inf", "infinity")(text.trim.toLowerCase)
      }
    }

  private def genJsonAt(depth: Int): Gen[JsonModel] = {
    val scalar = Gen.frequency(
      2 -> Gen.const(NullModel),
      2 -> Gen.oneOf(true, false).map(BoolModel(_)),
      2 -> genText.map(StringModel(_)),
      2 -> Gen.choose(-10000, 10000).map(IntModel(_)),
      1 -> Gen
        .choose(-10000, 10000)
        .map(value => FloatModel(value.toDouble / 10.0))
    )

    if (depth == 0) scalar
    else {
      val array = Gen.choose(0, 3).flatMap { size =>
        Gen.listOfN(size, genJsonAt(depth - 1)).map(ArrayModel(_))
      }
      val obj = Gen.choose(0, 3).flatMap { size =>
        Gen
          .listOfN(
            size,
            for {
              key <- genText
              value <- genJsonAt(depth - 1)
            } yield key -> value
          )
          .map(ObjectModel(_))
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

  property(
    "string_to_Json recovers the independent model with surrounding whitespace"
  ) {
    forAllNoShrink(genJson) { model =>
      val text = expectedJson(model)
      callPublicParse(s"\t \n$text\r ") === toBosatsuValue(model).some
    }
  }

  test("string_to_Json preserves repeated keys and many short strings") {
    val model = ObjectModel(List.tabulate(512) { i =>
      s"k${i % 7}" -> StringModel(s"👋$i")
    })
    val text = expectedJson(model)
    assertEquals(callPublicParse(text).map(callPublicRender), Some(text))
    assertEquals(callPublicParse(text.dropRight(2)), None)
  }

  test(
    "string_to_Json handles long whitespace and escape runs without growing the stack"
  ) {
    val padding = " \r\t\n" * 512
    val value = "a\"\\\n👋" * 512
    val text = expectedJsonString(value)
    assertEquals(
      callPublicParse(padding + text + padding),
      Some(toBosatsuValue(StringModel(value)))
    )
    assertEquals(callPublicParse(text.dropRight(1)), None)
  }

  test(
    "the parse budget covers one transition per code point plus the final check"
  ) {
    List("0", "[0]", "[0,1,2]", "[[0],[1],[[2]]]", """{"":[0],"k":1}""")
      .foreach { text =>
        assertEquals(callPublicParse(text).map(callPublicRender), Some(text))
        assertEquals(callPublicParse(text + ","), None)
      }
  }

  test("string_to_Json retains its explicit stack for deeply nested arrays") {
    val text = "[" * 4096 + "null" + "]" * 4096
    assertEquals(callPublicParse(text).map(callPublicRender), Some(text))
    assertEquals(callPublicParse(text.dropRight(1)), None)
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
      callIntFunction(nodeCountFunction, toBosatsuValue(value)) == nodeCount(
        value
      )
    }
  }

  test("counting includes each occurrence of a shared array row") {
    assertEquals(
      callIntFunction(sharedRowsCountFunction, Value.UnitValue),
      335001
    )
  }

  test("counting 4,096 singleton arrays does not grow the call stack") {
    assertEquals(
      callIntFunction(deepNodeCountFunction, Value.VInt(4096)),
      4097
    )
  }

  property(
    "computed render budgets complete generated values with stable output"
  ) {
    forAllNoShrink(genJson) { model =>
      val value = toBosatsuValue(model)
      val budget = callIntFunction(renderBudgetFunction, value)
      val expected = expectedJson(model)
      val workerOutput = callRenderWithBudget(value, budget)
      val largerBudgetOutput = callRenderWithBudget(value, budget + 1)

      budget == nodeCount(model) * 6 + 1 &&
      workerOutput.contains(expected) &&
      largerBudgetOutput == workerOutput &&
      callPublicRender(value) == expected
    }
  }

  test(
    "the reported repeated-row array renders completely beyond the old budget"
  ) {
    val value = callZeroArgFunction(sharedRowsValueFunction)
    val rowText = List.fill(334)("null").mkString("[", ",", "]")
    val expected = List.fill(1000)(rowText).mkString("[", ",", "]")
    val budget = callIntFunction(renderBudgetFunction, value)

    assertEquals(expected.length, 1672001)
    assertEquals(budget, 2010007)
    assertEquals(callRenderWithBudget(value, 1000000), None)
    assertEquals(callRenderWithBudget(value, budget), Some(expected))
    assertEquals(callPublicRender(value), expected)
  }

  test("rendering 4,096 singleton arrays preserves every delimiter") {
    val value = deepJsonFunction
      .applyAll(NonEmptyList.one(Value.VInt(4096)))
    val expected =
      List.fill(4096)("[").mkString + "null" + List.fill(4096)("]").mkString
    val budget = callIntFunction(renderBudgetFunction, value)

    assertEquals(callRenderWithBudget(value, budget), Some(expected))
    assertEquals(callPublicRender(value), expected)
  }

  test(
    "rendering a wide array preserves every item without growing the call stack"
  ) {
    // Distinct values also catch accidental reversal by the task builder.
    val model = ArrayModel(List.tabulate(4096)(IntModel(_)))
    assertEquals(callPublicRender(toBosatsuValue(model)), expectedJson(model))
  }

  test(
    "rendering a wide object preserves entry order without growing the call stack"
  ) {
    val model = ObjectModel(List.tabulate(4096) { index =>
      s"key${index % 7}" -> IntModel(index)
    })
    assertEquals(callPublicRender(toBosatsuValue(model)), expectedJson(model))
  }

  test("rendered object entries retain their order and duplicate keys") {
    val value = ObjectModel(
      List(
        "z" -> IntModel(1),
        "a" -> NullModel,
        "z" -> BoolModel(false)
      )
    )
    assertEquals(callPublicRender(toBosatsuValue(value)), expectedJson(value))
  }

  test("JSON null and the string null render as distinct values") {
    assertEquals(callPublicRender(toBosatsuValue(NullModel)), "null")
    assertEquals(
      callPublicRender(toBosatsuValue(StringModel("null"))),
      "\"null\""
    )
  }
}
