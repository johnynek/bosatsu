package dev.bosatsu.codegen.python

import cats.{Eq, Show}
import cats.syntax.all._
import java.io.{ByteArrayInputStream, InputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.Semaphore
import dev.bosatsu.{Identifier, Lit, PackageName, Par, Platform, TestUtils}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import org.python.util.PythonInterpreter
import org.python.core.{PyInteger, PyFunction, PyObject, PySystemState, PyTuple}
import scala.concurrent.duration.DurationInt

import TestUtils.compileFile

// Jython seems to have some thread safety issues
object JythonBarrier {
  private val sem = new Semaphore(1)

  def run[A](a: => A): A = {
    sem.acquire()
    try a
    finally {
      sem.release()
    }
  }
}

class PythonGenTest extends munit.ScalaCheckSuite {

  override val munitTimeout = 2.minutes

  override def scalaCheckTestParameters =
    // these tests are slow
    super.scalaCheckTestParameters.withMinSuccessfulTests(500)

  implicit val showStr: Show[String] = Show.show[String](identity)

  // for some reason, these need to be defs or Jython will NPE
  def zero = new PyInteger(0)
  def one = new PyInteger(1)

  @annotation.tailrec
  final def foreachList(lst: PyObject)(fn: PyObject => Unit): Unit = {
    val tup = lst.asInstanceOf[PyTuple]
    val ary = tup.getArray()
    given Eq[PyObject] =
      // Safe: Jython's PyObject equality is well-defined for these tests.
      Eq.fromUniversalEquals
    if (ary(0) === zero) () // empty list
    else {
      fn(ary(1))
      foreachList(ary(2))(fn)
    }
  }

  // enum Test:
  //   Assertion(value: Bool, message: String)
  //   TestSuite(name: String, tests: List[Test])
  def checkTest(testValue: PyObject, prefix: String): Unit = {
    val tup = testValue.asInstanceOf[PyTuple]
    given Eq[PyObject] =
      // Safe: Jython's PyObject equality is well-defined for these tests.
      Eq.fromUniversalEquals
    tup.getArray()(0) match {
      case x if x === zero =>
        // True == one in our encoding
        assertEquals(
          tup.getArray()(1),
          one,
          prefix + "/" + tup.getArray()(2).toString
        )
        ()
      case x if x === one =>
        val suite = tup.getArray()(1).toString
        foreachList(tup.getArray()(2)) { t =>
          checkTest(t, prefix + "/" + suite); ()
        }
      case other =>
        assert(
          false,
          s"expected a Test to have 0 or 1 in first tuple entry: $tup, $other"
        )
        ()
    }
  }

  def isfromString(s: String): InputStream =
    new ByteArrayInputStream(s.getBytes("UTF-8"))

  // Jython cannot import the checked-in ProgExt.py runtime because it uses
  // Python 3 syntax. Keep a tiny Int64-only shim here for Jython execution and
  // cover the shipped ProgExt.py path in PythonGenJvmTest instead.
  private val jythonInt64Externals: Map[
    (PackageName, Identifier.Bindable),
    (PythonGen.Module, Code.Ident)
  ] = {
    val module = cats.data.NonEmptyList.one(Code.Ident("Int64Ext"))
    val pack = PackageName.parts("Bosatsu", "Num", "Int64")
    List(
      "min_value_Int64",
      "max_value_Int64",
      "int_to_Int64",
      "int_low_bits_to_Int64",
      "int64_to_Int",
      "int64_to_Float64",
      "float64_to_Int64",
      "int64_bits_to_Float64",
      "float64_bits_to_Int64",
      "add_Int64",
      "sub_Int64",
      "mul_Int64",
      "div_Int64",
      "mod_Int64",
      "and_Int64",
      "or_Int64",
      "xor_Int64",
      "not_Int64",
      "shift_left_Int64",
      "shift_right_Int64",
      "shift_right_unsigned_Int64",
      "popcount_Int64",
      "eq_Int64",
      "cmp_Int64"
    ).iterator.map { name =>
      ((pack, Identifier.Name(name)), (module, Code.Ident(name)))
    }.toMap
  }

  private def pyStringLiteral(str: String): String =
    s"'${str.replace("\\", "\\\\").replace("'", "\\'")}'"

  private def modulePath(
      root: Path,
      module: PythonGen.Module
  ): Path =
    module.toList.foldLeft(root) { (curr, ident) =>
      curr.resolve(ident.name)
    }

  private def writeModules(
      rendered: Map[PackageName, (PythonGen.Module, org.typelevel.paiges.Doc)]
  ): Path = {
    val root = Files.createTempDirectory("bosatsu_python_test_")
    rendered.values.foreach { case (module, doc) =>
      val path = modulePath(root, module)
      val parent = path.getParent
      if (parent != null) {
        Files.createDirectories(parent)
        // Jython import resolution needs __init__.py in package dirs.
        val parts = module.toList.map(_.name)
        (1 until parts.size).foreach { idx =>
          val dir = parts.take(idx).foldLeft(root) { (curr, part) =>
            curr.resolve(part)
          }
          Files.createDirectories(dir)
          val initFile = dir.resolve("__init__.py")
          if (!Files.exists(initFile))
            Files.writeString(initFile, "", StandardCharsets.UTF_8): Unit
        }
      }
      Files.writeString(path, doc.renderTrim(80), StandardCharsets.UTF_8)
    }
    Files.writeString(
      root.resolve("Int64Ext.py"),
      """import math
|import struct
|
|_NONE = (0,)
|_INT64_MIN = -(1 << 63)
|_INT64_MAX = (1 << 63) - 1
|_INT64_MASK = (1 << 64) - 1
|_INT64_SIGN = 1 << 63
|
|def _some(value):
|    return (1, value)
|
|def _norm(value):
|    low = long(value) & _INT64_MASK
|    if low >= _INT64_SIGN:
|        return low - (1 << 64)
|    return low
|
|def _cmp(left, right):
|    if left < right:
|        return 0
|    if left == right:
|        return 1
|    return 2
|
|def _shift_left(value, count):
|    count = long(count)
|    value = long(value)
|    if count == 0:
|        return _norm(value)
|    if count > 0:
|        if count >= 64:
|            return 0
|        return _norm(value << count)
|    count = -count
|    if count >= 64:
|        if value < 0:
|            return -1
|        return 0
|    return _norm(value >> count)
|
|def _shift_right(value, count):
|    count = long(count)
|    value = long(value)
|    if count == 0:
|        return _norm(value)
|    if count > 0:
|        if count >= 64:
|            if value < 0:
|                return -1
|            return 0
|        return _norm(value >> count)
|    count = -count
|    if count >= 64:
|        return 0
|    return _norm(value << count)
|
|def _shift_right_unsigned(value, count):
|    count = long(count)
|    value = long(value)
|    if count == 0:
|        return _norm(value)
|    if count > 0:
|        if count >= 64:
|            return 0
|        return _norm((value & _INT64_MASK) >> count)
|    count = -count
|    if count >= 64:
|        return 0
|    return _norm(value << count)
|
|def _popcount(value):
|    bits = long(value) & _INT64_MASK
|    count = 0
|    while bits:
|        bits &= bits - 1
|        count += 1
|    return count
|
|min_value_Int64 = _INT64_MIN
|max_value_Int64 = _INT64_MAX
|
|def int_to_Int64(value):
|    value = long(value)
|    if (_INT64_MIN <= value) and (value <= _INT64_MAX):
|        return _some(value)
|    return _NONE
|
|def int_low_bits_to_Int64(value):
|    return _norm(value)
|
|def int64_to_Int(value):
|    return long(value)
|
|def int64_to_Float64(value):
|    return float(value)
|
|def float64_to_Int64(value):
|    if math.isinf(value) or math.isnan(value):
|        return _NONE
|    floor_value = math.floor(value)
|    frac = value - floor_value
|    floor_int = long(floor_value)
|    floor_plus_one = floor_int + 1
|    if frac < 0.5:
|        rounded = floor_int
|    elif frac > 0.5:
|        rounded = floor_plus_one
|    elif (floor_int % 2) == 0:
|        rounded = floor_int
|    else:
|        rounded = floor_plus_one
|    return int_to_Int64(rounded)
|
|def int64_bits_to_Float64(bits):
|    return struct.unpack('>d', struct.pack('>q', long(bits)))[0]
|
|def float64_bits_to_Int64(value):
|    return struct.unpack('>q', struct.pack('>d', value))[0]
|
|def add_Int64(left, right):
|    return _norm(long(left) + long(right))
|
|def sub_Int64(left, right):
|    return _norm(long(left) - long(right))
|
|def mul_Int64(left, right):
|    return _norm(long(left) * long(right))
|
|def div_Int64(left, right):
|    left = long(left)
|    right = long(right)
|    if right == 0:
|        return 0
|    if (left == _INT64_MIN) and (right == -1):
|        return _INT64_MIN
|    return _norm(left // right)
|
|def mod_Int64(left, right):
|    left = long(left)
|    right = long(right)
|    if right == 0:
|        return _norm(left)
|    return _norm(left % right)
|
|def and_Int64(left, right):
|    return _norm(long(left) & long(right))
|
|def or_Int64(left, right):
|    return _norm(long(left) | long(right))
|
|def xor_Int64(left, right):
|    return _norm(long(left) ^ long(right))
|
|def not_Int64(value):
|    return _norm(~long(value))
|
|def shift_left_Int64(value, count):
|    return _shift_left(value, count)
|
|def shift_right_Int64(value, count):
|    return _shift_right(value, count)
|
|def shift_right_unsigned_Int64(value, count):
|    return _shift_right_unsigned(value, count)
|
|def popcount_Int64(value):
|    return _popcount(value)
|
|def eq_Int64(left, right):
|    return long(left) == long(right)
|
|def cmp_Int64(left, right):
|    return _cmp(long(left), long(right))
|""".stripMargin,
      StandardCharsets.UTF_8
    )
    root
  }

  val intr = JythonBarrier.run(new PythonInterpreter())

  test("we can compile Nat.bosatsu") {
    val natPathBosatu: String = "test_workspace/Nat.bosatsu"

    val packMap =
      Par.noParallelism {
        val bosatsuPM = compileFile(natPathBosatu)
        PythonGen.renderSource(bosatsuPM, Map.empty, Map.empty)
      }
    val rendered = packMap(())
    val natModule = rendered(PackageName.parts("Bosatsu", "Num", "Nat"))._1
    val root = writeModules(rendered)
    val natPath = modulePath(root, natModule)

    JythonBarrier.run {
      try {
        intr.exec(
          s"import sys; sys.path.insert(0, ${pyStringLiteral(root.toString)})"
        )
        intr.execfile(natPath.toString)
        checkTest(intr.get("tests"), "Nat.bosatsu")
      } catch {
        case t: Throwable =>
          System.err.println("=" * 80)
          System.err.println("couldn't compile nat.py")
          System.err.println("=" * 80)
          System.err.println(Files.readString(natPath, StandardCharsets.UTF_8))
          System.err.println("=" * 80)
          throw t
      }
    }
  }

  test("to_Nat works like identity") {
    JythonBarrier.run {
      val fn = intr.get("to_Nat", classOf[PyFunction])

      forAll(Gen.choose(-100, 100)) { (i: Int) =>
        // this is O(N) computation, it shouldn't get too big
        val arg = new PyInteger(i)
        val res = fn.__call__(arg)
        if (i <= 0) {
          assertEquals(res, new PyInteger(0))
        } else {
          assertEquals(fn.__call__(arg), arg)
        }
      }
    }
  }

  test("mult works like multiplication") {

    JythonBarrier.run {
      val fn = intr.get("mult", classOf[PyFunction])

      forAll(Gen.choose(0, 100), Gen.choose(0, 100)) { (i1, i2) =>
        val m1 = fn.__call__(new PyInteger(i1), new PyInteger(i2))
        assertEquals(m1, new PyInteger(i1 * i2))
      }
    }
  }

  test("float literal parsing matches python on hard cases") {
    val cases = List(
      "0.0",
      "-0.0",
      "1.0",
      "-1.0",
      ".5",
      "5.",
      "1e309",
      "-1e309",
      "1e-309",
      "5e-324",
      "2.2250738585072014e-308",
      "2.2250738585072011e-308",
      "1.7976931348623157e308",
      "1.7976931348623159e308",
      "3.141592653589793",
      "2.718281828459045",
      "1.0000000000000002",
      "9007199254740992.0",
      "9007199254740993.0",
      "4.9406564584124654e-324",
      "2.4703282292062327e-324",
      "2.2250738585072014e-308",
      "2.225073858507201e-308",
      "+6.02214076e23",
      "-6.02214076e23",
      "9.999999999999999e22",
      "7.2057594037927933e16",
      "1.1754943508222875e-38",
      "1.401298464324817e-45",
      "3.4028234663852886e38"
    )

    JythonBarrier.run {
      val py = new PythonInterpreter()
      try {
        cases.foreach { litStr =>
          val parsed = Lit.float64Parser.parseAll(litStr)
          parsed match {
            case Left(err) =>
              fail(s"failed to parse '$litStr' in Bosatsu: $err")
            case Right(f) =>
              val pyBits = java.lang.Double.doubleToRawLongBits(
                py.eval(s"float('$litStr')").asDouble()
              )
              assertEquals(
                f.toRawLongBits,
                pyBits,
                s"mismatch for literal: $litStr"
              )
          }
        }
      } finally {
        py.close()
      }
    }
  }

  test("bosatsu parser accepts .NaN literal") {
    Lit.float64Parser.parseAll(".NaN") match {
      case Right(f) =>
        assert(java.lang.Double.isNaN(f.toDouble))
      case Left(err) =>
        fail(s"failed to parse .NaN: $err")
    }
  }

  JythonBarrier.run(intr.close())

  def runBoTests(
      path: String,
      pn: PackageName,
      testName: String,
      extraPaths: String*
  ) =
    JythonBarrier.run {
      val intr = new PythonInterpreter(null, new PySystemState())

      val packMap =
        Par.noParallelism {
          val bosatsuPM = compileFile(path, extraPaths*)
          PythonGen.renderSource(bosatsuPM, jythonInt64Externals, Map.empty)
        }
      val rendered = packMap(())
      val module = rendered(pn)._1
      val root = writeModules(rendered)
      val moduleFile = modulePath(root, module)

      intr.exec(
        s"import sys; sys.path.insert(0, ${pyStringLiteral(root.toString)})"
      )
      intr.execfile(moduleFile.toString)
      checkTest(intr.get(testName), pn.asString)

      intr.close()
    }

  test("we can compile StrConcatExample") {
    runBoTests(
      "test_workspace/StrConcatExample.bosatsu",
      PackageName.parts("StrConcatExample"),
      "test"
    )
  }

  test("test some list pattern matches") {
    runBoTests(
      "test_workspace/ListPat.bosatsu",
      PackageName.parts("ListPat"),
      "tests"
    )
  }

  test("test euler6") {
    runBoTests(
      "test_workspace/euler6.bosatsu",
      PackageName.parts("Euler", "P6"),
      "tests"
    )
  }

  test("test PredefTests") {
    runBoTests(
      "test_workspace/PredefTests.bosatsu",
      PackageName.parts("PredefTests"),
      "test",
      "test_workspace/Float64.bosatsu",
      "test_workspace/Int64.bosatsu",
      "test_workspace/Loops.bosatsu"
    )
  }

  Platform.onJvm(
    test("issue #1961: array externals work as function values") {
      runBoTests(
        "test_workspace/Issue1961.bosatsu",
        PackageName.parts("Issue1961"),
        "tests",
        "test_workspace/Bosatsu/Array.bosatsu",
        "test_workspace/Float64.bosatsu",
        "test_workspace/Properties.bosatsu",
        "test_workspace/Int64.bosatsu",
        "test_workspace/Rand.bosatsu",
        "test_workspace/BinNat.bosatsu",
        "test_workspace/List.bosatsu",
        "test_workspace/Option.bosatsu",
        "test_workspace/Char.bosatsu",
        "test_workspace/Bool.bosatsu",
        "test_workspace/Nat.bosatsu"
      )
    }
  )

}
