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

  private def readProgExternals: Map[
    (PackageName, Identifier.Bindable),
    (PythonGen.Module, Code.Ident)
  ] = {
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
    runPythonTests(pack, testName)(
      TestUtils.compileFile(files.head, files.tail*)
    )

  private def runPythonTests(pack: PackageName, testName: String)(
      compile: Par.EC ?=> PackageMap.Typed[Any]
  ): Unit = {
    val root = Files.createTempDirectory("bosatsu_python_runtime_test_")
    try {
      Par.withEC {
        val pm = compile
        val rendered = PythonGen.renderSource(pm, readProgExternals, Map.empty)
        val packages = rendered(())
        val moduleFile = modulePath(root, packages(pack)._1)

        writeModules(packages, root)
        Files.copy(
          Path.of("test_workspace/ProgExt.py"),
          root.resolve("ProgExt.py")
        )

        val runner = root.resolve("run_tests.py")
        Files.writeString(
          runner,
          runnerScript(
            root.toAbsolutePath,
            moduleFile.toAbsolutePath,
            testName,
            pack.asString
          ),
          StandardCharsets.UTF_8
        )

        val stdout = new StringBuilder
        val stderr = new StringBuilder
        val exit =
          Process(Seq("python3", runner.toString), root.toFile)
            .!(
              ProcessLogger(
                line => stdout.append(line).append('\n'): Unit,
                line => stderr.append(line).append('\n'): Unit
              )
            )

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
  test(
    "a 10,000-item list literal with computed elements and a splice runs in python"
  ) {
    val size = 10000
    val items = Vector
      .tabulate(size) { index =>
        if (index == size / 2) "*middle"
        else s"offset.add($index)"
      }
      .mkString(", ")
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
      val inputs =
        NonEmptyList.one((("LongListLiteral", LocationMap(source)), pack))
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
}
