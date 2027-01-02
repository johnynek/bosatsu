package dev.bosatsu.codegen.python

import cats.data.NonEmptyList
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.Comparator
import scala.sys.process.{Process, ProcessLogger}
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  LocationMap,
  Package,
  PackageMap,
  PackageName,
  Par,
  Parser,
  TestUtils
}
import dev.bosatsu.IorMethods.IorExtension
import scala.concurrent.duration.DurationInt

class PythonGenJvmTest extends munit.FunSuite {
  override val munitTimeout = 2.minutes

  private def modulePath(root: Path, module: PythonGen.Module): Path =
    module.toList.foldLeft(root) { (curr, ident) =>
      curr.resolve(ident.name)
    }

  private def writeModules(
      rendered: Map[PackageName, (PythonGen.Module, org.typelevel.paiges.Doc)],
      root: Path
  ): Unit =
    rendered.values.foreach { case (module, doc) =>
      val path = modulePath(root, module)
      val parent = path.getParent
      if (parent != null) {
        Files.createDirectories(parent)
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

  private def deleteRecursively(path: Path): Unit = {
    val walk = Files.walk(path)
    try {
      walk.sorted(Comparator.reverseOrder()).forEach { p =>
        Files.deleteIfExists(p)
        ()
      }
    } finally walk.close()
  }

  private def readProgExternals
      : Map[(PackageName, Identifier.Bindable), (PythonGen.Module, Code.Ident)] = {
    val externalsFile = Path.of("test_workspace/Prog.bosatsu_externals")
    Parser
      .unsafeParse(
        PythonGen.externalParser,
        Files.readString(externalsFile, StandardCharsets.UTF_8)
      )
      .iterator
      .map { case (pack, bindable, module, ident) =>
        ((pack, bindable), (module, ident))
      }
      .toMap
  }

  private def pyStringLiteral(str: String): String =
    s"'${str.replace("\\", "\\\\").replace("'", "\\'")}'"

  private def runnerScript(
      root: Path,
      moduleFile: Path,
      testName: String,
      prefix: String
  ): String =
    s"""import runpy
       |import sys
       |
       |sys.path.insert(0, ${pyStringLiteral(root.toString)})
       |scope = runpy.run_path(${pyStringLiteral(moduleFile.toString)})
       |test_value = scope[${pyStringLiteral(testName)}]
       |
       |def check_test(test, prefix):
       |    tag = test[0]
       |    if tag == 0:
       |        if not test[1]:
       |            raise AssertionError(prefix + "/" + str(test[2]))
       |        return
       |    if tag != 1:
       |        raise AssertionError("unexpected Test encoding: " + repr(test))
       |
       |    suite = str(test[1])
       |    current = test[2]
       |    while current[0] == 1:
       |        check_test(current[1], prefix + "/" + suite)
       |        current = current[2]
       |    if current[0] != 0:
       |        raise AssertionError("unexpected List encoding: " + repr(current))
       |
       |check_test(test_value, ${pyStringLiteral(prefix)})
       |""".stripMargin

  test("array intrinsic representation uses tuple-backed storage") {
    Par.withEC {
      val pm = TestUtils.compileFile(
        "test_workspace/Bosatsu/Array.bosatsu",
        "test_workspace/Float64.bosatsu",
        "test_workspace/List.bosatsu",
        "test_workspace/Option.bosatsu",
        "test_workspace/Char.bosatsu",
        "test_workspace/Bool.bosatsu",
        "test_workspace/Nat.bosatsu",
        "test_workspace/BinNat.bosatsu",
        "test_workspace/Int64.bosatsu",
        "test_workspace/Rand.bosatsu",
        "test_workspace/Properties.bosatsu"
      )
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc =
        rendered(())(PackageName.parts("Bosatsu", "Array"))._2
      val code = doc.render(120)

      assert(
        code.contains("return (tuple("),
        s"expected tuple-backed array payloads in generated code:\n$code"
      )
      assert(
        code.contains(" = list("),
        s"expected mutable list copy for in-place updates/sort:\n$code"
      )
      assert(
        !code.contains("return ([], 0, 0)"),
        s"unexpected list-backed empty array representation:\n$code"
      )
    }
  }

  // Compile the files, render Python for all of them, and run the Bosatsu
  // Test value `testName` of package `pack` under python3.
  private def runPythonTests(
      files: List[String],
      pack: PackageName,
      testName: String
  ): Unit =
    runPythonTests(pack, testName)(TestUtils.compileFile(files.head, files.tail*))

  private def runPythonTests(pack: PackageName, testName: String)(
      compile: Par.EC ?=> PackageMap.Typed[Any]
  ): Unit =
    runPython(compile) { (root, moduleFile) =>
      runnerScript(root, moduleFile(pack), testName, pack.asString)
    }

  // Compile, render Python for every package into a fresh directory next to
  // the ProgExt runtime, and run under python3 the script that `script`
  // makes from that directory and the module file of each package.
  private def runPython(compile: Par.EC ?=> PackageMap.Typed[Any])(
      script: (Path, PackageName => Path) => String
  ): Unit = {
    val root = Files.createTempDirectory("bosatsu_python_runtime_test_")
    try {
      Par.withEC {
        val pm = compile
        val rendered = PythonGen.renderSource(pm, readProgExternals, Map.empty)
        val packages = rendered(())

        writeModules(packages, root)
        Files.copy(Path.of("test_workspace/ProgExt.py"), root.resolve("ProgExt.py"))

        val runner = root.resolve("run_tests.py")
        Files.writeString(
          runner,
          script(
            root.toAbsolutePath,
            pack => modulePath(root, packages(pack)._1).toAbsolutePath
          ),
          StandardCharsets.UTF_8
        )

        val stdout = new StringBuilder
        val stderr = new StringBuilder
        val exit =
          Process(Seq("python3", runner.toString), root.toFile)
            .!(ProcessLogger(
              line => stdout.append(line).append('\n'): Unit,
              line => stderr.append(line).append('\n'): Unit
            ))

        assertEquals(
          exit,
          0,
          s"python3 runner failed\nstdout:\n$stdout\nstderr:\n$stderr"
        )
      }
    } finally deleteRecursively(root)
  }

  test("Array Int64 helpers work through the shipped ProgExt runtime") {
    runPythonTests(
      List(
        "test_workspace/Bosatsu/Array.bosatsu",
        "test_workspace/Float64.bosatsu",
        "test_workspace/List.bosatsu",
        "test_workspace/Option.bosatsu",
        "test_workspace/Char.bosatsu",
        "test_workspace/Bool.bosatsu",
        "test_workspace/Nat.bosatsu",
        "test_workspace/BinNat.bosatsu",
        "test_workspace/Int64.bosatsu",
        "test_workspace/Rand.bosatsu",
        "test_workspace/Properties.bosatsu"
      ),
      PackageName.parts("Bosatsu", "Array"),
      "tests"
    )
  }

  test("Int64 wrapper smoke works through the shipped ProgExt runtime") {
    runPythonTests(
      List(
        "test_workspace/Int64WrapperSmoke.bosatsu",
        "test_workspace/Int64.bosatsu"
      ),
      PackageName.parts("Int64WrapperSmoke"),
      "test"
    )
  }

  // Exercise repeated tuple spills, including setup on both sides of a splice.
  test("a 10,000-item list literal with computed elements and a splice runs in python") {
    val size = 10000
    val items = Vector.tabulate(size) { index =>
      if (index == size / 2) "*middle"
      else s"offset.add($index)"
    }.mkString(", ")
    val source =
      s"""package LongListLiteral
         |
         |def build(offset: Int, middle: List[Int]) -> List[Int]:
         |  [$items]
         |
         |def ordered(items: List[Int]) -> Bool:
         |  def step((expected, ok), item):
         |    (expected.add(1), ok.and(eq_Int(item, expected)))
         |  (next, ok) = items.foldl_List((1, True), step)
         |  ok.and(eq_Int(next, ${size + 1}))
         |
         |xs = build(1, [${size / 2 + 1}])
         |
         |tests = TestSuite("Long list literal", [
         |  Assertion(ordered(xs), "elements and splice in order"),
         |])
         |""".stripMargin
    runPythonTests(PackageName.parts("LongListLiteral"), "tests") {
      val pack = Parser.unsafeParse(Package.parser, source)
      val inputs = NonEmptyList.one((("LongListLiteral", LocationMap(source)), pack))
      PackageMap
        .typeCheckParsed(inputs, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }
  }

  // Float64 math at its poles and overflows, negative shift counts, Ints
  // past Python 3.11's 4300-digit str limit, top-level names that match
  // Python builtins, and variants whose one field is any value at all.
  test("backend edge cases run in python") {
    runPythonTests(
      List(
        "test_workspace/BackendEdgeCases.bosatsu",
        "test_workspace/Float64.bosatsu",
        "test_workspace/Int64.bosatsu"
      ),
      PackageName.parts("BackendEdgeCases"),
      "tests"
    )
  }

  // Each definition of EvalOnce calls one compiler-known function, and gets
  // every argument of that call from a producer: a function it calls with 0.
  private val evalOnceSource =
    """package EvalOnce
      |
      |from Bosatsu/Array import (
      |  Array,
      |  char_Array_to_String,
      |  filter_Array,
      |  flat_map_Array,
      |  foldl_Array,
      |  foldl_with_index_Array,
      |  foldr_Array,
      |  get_map_Array,
      |  map_Array,
      |  map_with_index_Array,
      |  slice_Array,
      |  sort_Array,
      |  tabulate_Array,
      |  zip_foldl_Array,
      |  zip_map_Array,
      |  zip_sumf_Array,
      |)
      |from Bosatsu/Num/Float64 import (
      |  float64_bits_to_Int,
      |  float64_to_Int,
      |  float64_to_String,
      |  int_to_Float64,
      |)
      |from Bosatsu/Num/Int64 import Int64
      |
      |export (
      |  do_cmp, do_div, do_divmod, do_mod, do_popcount, do_char, do_trace,
      |  do_partition, do_rpartition, do_cmpf, do_eqf, do_divf, do_showf,
      |  do_bitsf, do_truncf, do_to_f, do_tabulate, do_get_map, do_foldl,
      |  do_foldl_idx, do_foldr, do_map, do_map_idx, do_filter, do_flat_map,
      |  do_zip_map, do_zip_foldl, do_zip_sumf, do_sort, do_slice, do_chars,
      |  do_nested,
      |)
      |exposes Bosatsu/Array, Bosatsu/Num/Int64
      |
      |def do_cmp(a: Int -> Int, b: Int -> Int): cmp_Int(a(0), b(0))
      |def do_div(a: Int -> Int, b: Int -> Int): div(a(0), b(0))
      |def do_divmod(a: Int -> Int, b: Int -> Int): divmod(a(0), b(0))
      |def do_mod(a: Int -> Int, b: Int -> Int): mod_Int(a(0), b(0))
      |def do_popcount(a: Int -> Int): popcount_Int(a(0))
      |def do_char(a: Int -> Int): int_to_Char(a(0))
      |def do_trace(a: Int -> String, b: Int -> Int): trace(a(0), b(0))
      |def do_partition(a: Int -> String, b: Int -> String): partition_String(a(0), b(0))
      |def do_rpartition(a: Int -> String, b: Int -> String): rpartition_String(a(0), b(0))
      |def do_cmpf(a: Int -> Float64, b: Int -> Float64): cmp_Float64(a(0), b(0))
      |def do_eqf(a: Int -> Float64, b: Int -> Float64): eq_Float64(a(0), b(0))
      |def do_divf(a: Int -> Float64, b: Int -> Float64): divf(a(0), b(0))
      |def do_showf(a: Int -> Float64): float64_to_String(a(0))
      |def do_bitsf(a: Int -> Float64): float64_bits_to_Int(a(0))
      |def do_truncf(a: Int -> Float64): float64_to_Int(a(0))
      |def do_to_f(a: Int -> Int): int_to_Float64(a(0))
      |def do_tabulate(n: Int -> Int64, fn: Int -> (Int64 -> Int)):
      |  tabulate_Array(n(0), fn(0))
      |def do_get_map(ary: Int -> Array[Int], idx: Int -> Int64, default: Int -> (Int64 -> Int), fn: Int -> (Int -> Int)):
      |  get_map_Array(ary(0), idx(0), default(0), fn(0))
      |def do_foldl(ary: Int -> Array[Int], init: Int -> Int, fn: Int -> ((Int, Int) -> Int)):
      |  foldl_Array(ary(0), init(0), fn(0))
      |def do_foldl_idx(ary: Int -> Array[Int], init: Int -> Int, fn: Int -> ((Int, Int, Int64) -> Int)):
      |  foldl_with_index_Array(ary(0), init(0), fn(0))
      |def do_foldr(ary: Int -> Array[Int], fn: Int -> ((Int, Int) -> Int), init: Int -> Int):
      |  foldr_Array(ary(0), fn(0), init(0))
      |def do_map(ary: Int -> Array[Int], fn: Int -> (Int -> Int)):
      |  map_Array(ary(0), fn(0))
      |def do_map_idx(ary: Int -> Array[Int], fn: Int -> ((Int, Int64) -> Int)):
      |  map_with_index_Array(ary(0), fn(0))
      |def do_filter(ary: Int -> Array[Int], fn: Int -> (Int -> Bool)):
      |  filter_Array(ary(0), fn(0))
      |def do_flat_map(ary: Int -> Array[Int], fn: Int -> (Int -> Array[Int])):
      |  flat_map_Array(ary(0), fn(0))
      |def do_zip_map(left: Int -> Array[Int], right: Int -> Array[Int], fn: Int -> ((Int, Int) -> Int)):
      |  zip_map_Array(left(0), right(0), fn(0))
      |def do_zip_foldl(left: Int -> Array[Int], right: Int -> Array[Int], init: Int -> Int, fn: Int -> ((Int, Int, Int) -> Int)):
      |  zip_foldl_Array(left(0), right(0), init(0), fn(0))
      |def do_zip_sumf(left: Int -> Array[Float64], right: Int -> Array[Float64], fn: Int -> ((Float64, Float64) -> Float64)):
      |  zip_sumf_Array(left(0), right(0), fn(0))
      |def do_sort(ary: Int -> Array[Int], fn: Int -> ((Int, Int) -> Comparison)):
      |  sort_Array(ary(0), fn(0))
      |def do_slice(ary: Int -> Array[Int], start: Int -> Int64, end: Int -> Int64):
      |  slice_Array(ary(0), start(0), end(0))
      |def do_chars(ary: Int -> Array[Char]): char_Array_to_String(ary(0))
      |
      |def ord(c: Comparison) -> Int:
      |  match c:
      |    case LT: -1
      |    case EQ: 0
      |    case GT: 1
      |
      |# The inner comparison is an argument of the outer one.
      |def do_nested(a: Int -> Int, b: Int -> Int, c: Int -> Int):
      |  cmp_Int(ord(cmp_Int(a(0), b(0))), c(0))
      |""".stripMargin

  // Calls each definition of EvalOnce with producers that record their
  // calls, and checks that each ran once, in which order, and the result.
  private def evalOnceScript(root: Path, moduleFile: Path): String =
    s"""import runpy
       |import sys
       |
       |sys.path.insert(0, ${pyStringLiteral(root.toString)})
       |import ProgExt
       |
       |scope = runpy.run_path(${pyStringLiteral(moduleFile.toString)})
       |i64 = ProgExt.int_low_bits_to_Int64
       |
       |def array(*items):
       |    return (tuple(items), 0, len(items))
       |
       |def compare(a, b):
       |    return 0 if a < b else 1 if a == b else 2
       |
       |# order: the positions of the arguments in the order their producers
       |# have to run.
       |def check_order(name, args, expected, order):
       |    calls = []
       |    def producer(position, value):
       |        def produce(_):
       |            calls.append(position)
       |            return value
       |        return produce
       |    result = scope[name](*[producer(p, v) for p, v in enumerate(args)])
       |    if calls != order:
       |        raise AssertionError("%s%r ran its producers in order %r, expected %r" % (name, args, calls, order))
       |    if result != expected:
       |        raise AssertionError("%s%r == %r, expected %r" % (name, args, result, expected))
       |
       |# Every producer once, left to right.
       |def check(name, args, expected):
       |    check_order(name, args, expected, list(range(len(args))))
       |
       |inf = float("inf")
       |nan = float("nan")
       |
       |check("do_cmp", [3, 5], 0)
       |check("do_cmp", [5, 5], 1)
       |check("do_cmp", [7, 5], 2)
       |# The divisor is tested first, and zero needs no dividend.
       |check_order("do_div", [7, 2], 3, [1, 0])
       |check_order("do_div", [7, 0], 0, [1])
       |check("do_divmod", [7, 2], (3, 1))
       |check("do_divmod", [7, 0], (0, 7))
       |check("do_mod", [7, 2], 1)
       |check("do_mod", [7, 0], 7)
       |check("do_popcount", [7], 3)
       |check("do_popcount", [-8], 3)
       |check("do_char", [65], (1, "A"))
       |check("do_char", [-1], (0,))
       |check("do_trace", ["traced", 5], 5)
       |# The separator is tested before the string is evaluated.
       |check_order("do_partition", ["a-b-c", "-"], (1, ("a", "b-c")), [1, 0])
       |check_order("do_partition", ["abc", ""], (0,), [1])
       |check_order("do_rpartition", ["a-b-c", "-"], (1, ("a-b", "c")), [1, 0])
       |check_order("do_rpartition", ["abc", ""], (0,), [1])
       |check("do_cmpf", [1.0, 2.0], 0)
       |check("do_cmpf", [nan, 2.0], 0)
       |check("do_cmpf", [2.0, nan], 2)
       |check("do_eqf", [1.0, 1.0], True)
       |check("do_eqf", [nan, nan], True)
       |check("do_divf", [1.0, 2.0], 0.5)
       |check("do_divf", [1.0, 0.0], inf)
       |check("do_showf", [1.5], "1.5")
       |check("do_showf", [-inf], "-\u221e")
       |check("do_bitsf", [1.0], 0x3FF0000000000000)
       |check("do_bitsf", [-0.0], 0x8000000000000000)
       |check("do_truncf", [2.0], (1, 2))
       |check("do_truncf", [inf], (0,))
       |check("do_to_f", [3], 3.0)
       |check("do_to_f", [10 ** 400], inf)
       |
       |# An empty array runs none of a loop, and its function not at all. The
       |# producer of the function runs once all the same.
       |check("do_tabulate", [i64(3), lambda i: 7], array(7, 7, 7))
       |check("do_tabulate", [i64(0), lambda i: 7], array())
       |# Each function is evaluated only on the path that calls it, as it
       |# always was.
       |check_order("do_get_map", [array(4, 5, 6), i64(1), lambda i: -1, lambda x: x + 1], 6, [0, 1, 3])
       |check_order("do_get_map", [array(4, 5, 6), i64(9), lambda i: -1, lambda x: x + 1], -1, [0, 1, 2])
       |check("do_foldl", [array(1, 2, 3), 10, lambda acc, x: acc * 2 + x], 91)
       |check("do_foldl", [array(), 10, lambda acc, x: acc * 2 + x], 10)
       |check("do_foldl_idx", [array(1, 2, 3), 10, lambda acc, x, i: acc * 2 + x], 91)
       |check("do_foldl_idx", [array(), 10, lambda acc, x, i: acc * 2 + x], 10)
       |check("do_foldr", [array(1, 2, 3), lambda x, acc: acc * 2 + x, 10], 97)
       |check("do_foldr", [array(), lambda x, acc: acc * 2 + x, 10], 10)
       |check("do_map", [array(1, 2, 3), lambda x: x + 1], array(2, 3, 4))
       |check("do_map", [array(), lambda x: x + 1], array())
       |check("do_map_idx", [array(1, 2, 3), lambda x, i: x + 1], array(2, 3, 4))
       |check("do_map_idx", [array(), lambda x, i: x + 1], array())
       |check("do_filter", [array(1, 2, 3), lambda x: x != 2], array(1, 3))
       |check("do_filter", [array(), lambda x: x != 2], array())
       |check("do_flat_map", [array(1, 2), lambda x: array(x, x)], array(1, 1, 2, 2))
       |check("do_flat_map", [array(), lambda x: array(x, x)], array())
       |check("do_zip_map", [array(1, 2), array(10, 20, 30), lambda a, b: a + b], array(11, 22))
       |check("do_zip_map", [array(), array(10, 20, 30), lambda a, b: a + b], array())
       |check("do_zip_foldl", [array(1, 2), array(10, 20, 30), 100, lambda acc, a, b: acc + a * b], 150)
       |check("do_zip_foldl", [array(1, 2), array(), 100, lambda acc, a, b: acc + a * b], 100)
       |check("do_zip_sumf", [array(1.0, 2.0), array(3.0, 4.0), lambda a, b: a * b], 11.0)
       |check("do_zip_sumf", [array(), array(3.0, 4.0), lambda a, b: a * b], 0.0)
       |check("do_sort", [array(3, 1, 2), compare], array(1, 2, 3))
       |check("do_sort", [array(), compare], array())
       |check("do_slice", [array(1, 2, 3, 4), i64(1), i64(3)], ((1, 2, 3, 4), 1, 2))
       |check("do_slice", [array(1, 2, 3, 4), i64(3), i64(1)], array())
       |check("do_chars", [array("a", "b")], "ab")
       |check("do_chars", [array()], "")
       |
       |check("do_nested", [3, 5, 0], 0)
       |check("do_nested", [5, 5, 0], 1)
       |check("do_nested", [7, 5, 0], 2)
       |""".stripMargin

  test("a compiler-known function evaluates each argument once in python") {
    val pack = PackageName.parts("EvalOnce")
    val sources =
      evalOnceSource :: List(
        "test_workspace/Bosatsu/Array.bosatsu",
        "test_workspace/Float64.bosatsu",
        "test_workspace/List.bosatsu",
        "test_workspace/Option.bosatsu",
        "test_workspace/Char.bosatsu",
        "test_workspace/Bool.bosatsu",
        "test_workspace/Nat.bosatsu",
        "test_workspace/BinNat.bosatsu",
        "test_workspace/Int64.bosatsu",
        "test_workspace/Rand.bosatsu",
        "test_workspace/Properties.bosatsu"
      ).map(file => Files.readString(Path.of(file)))

    runPython {
      val inputs = NonEmptyList.fromListUnsafe(sources).map { source =>
        (("", LocationMap(source)), Parser.unsafeParse(Package.parser, source))
      }
      PackageMap
        .typeCheckParsed(inputs, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    } { (root, moduleFile) => evalOnceScript(root, moduleFile(pack)) }
  }
}
