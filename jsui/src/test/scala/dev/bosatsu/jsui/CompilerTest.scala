package dev.bosatsu.jsui

import cats.data.Chain
import dev.bosatsu.{
  CompileOptions,
  CompilerBuildInfo,
  MemoryMain,
  PackageName,
  PredefIoCorePlatform
}
import dev.bosatsu.matchless.Pass
import org.typelevel.paiges.Doc
import org.scalacheck.Prop.forAll
import Compiler.Result
import Inspection.Level

class CompilerTest extends munit.ScalaCheckSuite {
  import Gens.demo

  private val compiler = new Compiler(CompilerBuildInfo.constant)

  private val main = PackageName.parts("Demo", "Main")
  private val util = PackageName.parts("Demo", "Util")

  private val typed = Cmd.Inspect(Inspection.Typed(Level.Optimized))
  private val typedRaw = Cmd.Inspect(Inspection.Typed(Level.Unoptimized))
  private val matchless = Cmd.Inspect(Inspection.Matchless(Level.Optimized))
  private val matchlessRaw =
    Cmd.Inspect(Inspection.Matchless(Level.Unoptimized))
  private val c = Cmd.Inspect(Inspection.C)
  private val python = Cmd.Inspect(Inspection.Python)

  private def run(cmd: Cmd, project: Project): Result =
    compiler.run(cmd, project, Compiler.emptyFileSystem)._2

  // What testing the demo leaves. A run that starts from it has the demo's
  // packages compiled already, which is most of what a run of it costs.
  private val warm: MemoryMain.State =
    compiler.run(Cmd.Test, demo, Compiler.emptyFileSystem)._1

  private def inspect(cmd: Cmd, project: Project): Result =
    compiler.run(cmd, project, warm)._2

  private def succeeded(result: Result): String =
    result match {
      case Result.Succeeded(output) => Ansi.plain(output)
      case Result.Failed(output)    => fail(s"the run failed: $output")
    }

  private def failed(result: Result): String =
    result match {
      case Result.Failed(output)    => Ansi.plain(output)
      case Result.Succeeded(output) => fail(s"the run succeeded: $output")
    }

  private def demoWith(name: PackageName, text: String): Project =
    demo.select(name) match {
      case Some(project) => project.edit(text)
      case None          => fail(s"the demo has no package $name")
    }

  test("each package is a file named for it") {
    assertEquals(
      Compiler.sourcePath(main),
      Chain("src", "Demo", "Main.bosatsu")
    )
    assertEquals(
      Compiler.sourcePath(PackageName.parts("Top")),
      Chain("src", "Top.bosatsu")
    )
  }

  test("every package is an input, and the one in front is the subject") {
    val inputs = List(
      "--input",
      "src/Demo/Main.bosatsu",
      "--input",
      "src/Demo/Util.bosatsu",
      "--include",
      "core_alpha.bosatsu_package",
      "--cache_dir",
      "cache",
      "--color",
      "ansi"
    )
    assertEquals(
      Compiler.args(Cmd.Test, demo),
      "tool" :: "test" :: inputs
    )
    assertEquals(
      Compiler.args(Cmd.Eval, demo),
      "tool" :: "eval" :: "--main" :: "Demo/Main" :: inputs
    )
    assertEquals(
      Compiler.args(Cmd.Run, demo),
      "tool" :: "eval" :: "--run" :: "--main" :: "Demo/Main" :: inputs
    )
    assertEquals(
      Compiler.args(Cmd.Json, demo),
      "tool" :: "json" :: "write" :: "--main" :: "Demo/Main" :: inputs
    )
    assertEquals(
      demo.select(util).map(Compiler.args(Cmd.Yaml, _)),
      Some(
        "tool" :: "json" :: "write" :: "--yaml" :: "--main" :: "Demo/Util" :: inputs
      )
    )
    assertEquals(
      demo.select(util).map(Compiler.args(typed, _)),
      Some("tool" :: "show" :: "--package" :: "Demo/Util" :: inputs)
    )
    assertEquals(
      Compiler.args(typedRaw, demo),
      ("tool" :: "show" :: "--package" :: "Demo/Main" :: inputs) :::
        List("--no-opt")
    )
    assertEquals(
      Compiler.args(matchless, demo),
      "tool" :: "show" :: "--package" :: "Demo/Main" :: "--ir" :: "matchless" ::
        inputs
    )
    // Every pass Matchless has is turned off by name, whichever they are.
    assert(Pass.ordered.nonEmpty)
    assertEquals(
      Compiler.args(matchlessRaw, demo),
      ("tool" :: "show" :: "--package" :: "Demo/Main" :: "--ir" :: "matchless" ::
        inputs) ::: "--no-opt" :: Pass.ordered.flatMap { pass =>
        List("--disable-matchless-pass", pass.cliName)
      }
    )
    // The C is the tests' program, whichever package is in front.
    val cArgs = ("tool" :: "transpile" :: inputs) :::
      List("c", "--test", "--output", "tests.c", "--outdir", "generated")
    assertEquals(Compiler.args(c, demo), cArgs)
    assertEquals(demo.select(util).map(Compiler.args(c, _)), Some(cArgs))
    assertEquals(
      Compiler.args(python, demo),
      ("tool" :: "transpile" :: inputs) ::: List(
        "python",
        "--outdir",
        "generated"
      )
    )
  }

  // A tab named Tab whose text says it is the package Real/Name.
  private val misfiled =
    Project.single(PackageName.parts("Tab"), "package Real/Name\n\nmain = 7\n")

  test("the package in front is known by the name its package line gives") {
    assertEquals(misfiled.mismatch, Some(PackageName.parts("Real", "Name")))
    assertEquals(
      Compiler.args(Cmd.Eval, misfiled),
      List(
        "tool",
        "eval",
        "--main",
        "Real/Name",
        "--input",
        "src/Tab.bosatsu",
        "--include",
        "core_alpha.bosatsu_package",
        "--cache_dir",
        "cache",
        "--color",
        "ansi"
      )
    )
    assertEquals(succeeded(run(Cmd.Eval, misfiled)), "7: Bosatsu/Predef::Int")
    assert(succeeded(run(typed, misfiled)).contains("Real/Name"))
    // Its module is the one filed by that name, not by the tab's.
    assert(succeeded(run(python, misfiled)).contains("main = 7"))
  }

  // The lesson of docs/src/main/paradox/start.md, which a reader pastes into
  // the page as it is printed: with no `package` line.
  private val lesson =
    """enum Delivery: Pickup, Shipping, Express
      |
      |def fee(delivery: Delivery) -> Int:
      |  match delivery:
      |    case Pickup: 0
      |    case Shipping: 5
      |
      |quote = fee(Shipping)
      |""".stripMargin

  private val lessonFixed =
    lesson
      .replace(
        "    case Shipping: 5\n",
        "    case Shipping: 5\n    case Express: 10\n"
      )
      .replace("quote = fee(Shipping)", "quote = fee(Express)")

  private val lessonTested =
    lessonFixed + "test = Assertion(quote.eq_Int(10), \"express costs 10\")\n"

  test("a snippet pasted into a first visit runs with no package line") {
    def pasted(text: String): Project = Project.blank.edit(text)

    assertEquals(
      Compiler.args(Cmd.Eval, pasted(lesson)),
      List(
        "tool",
        "eval",
        "--main",
        "WebDemo",
        "--input",
        "src/WebDemo.bosatsu",
        "--include",
        "core_alpha.bosatsu_package",
        "--cache_dir",
        "cache",
        "--color",
        "ansi"
      )
    )
    val missing = failed(run(Cmd.Eval, pasted(lesson)))
    assert(missing.contains("non-total match, missing: Express"), missing)
    assertEquals(
      succeeded(run(Cmd.Eval, pasted(lessonFixed))),
      "10: Bosatsu/Predef::Int"
    )
    val tested = succeeded(run(Cmd.Test, pasted(lessonTested)))
    assert(tested.contains("1 passed"), tested)
    assert(tested.contains("WebDemo"), tested)
    assert(succeeded(run(typed, pasted(lessonFixed))).contains("WebDemo"))
  }

  test("a package with no package line is the one it is filed under") {
    // Another package imports it by that name.
    val project = demoWith(
      util,
      """export square
        |
        |def square(x: Int) -> Int:
        |  x.mul(x)
        |""".stripMargin
    )
    assertEquals(project.mismatch, None)
    assert(succeeded(run(Cmd.Test, project)).contains("1 passed"))
    assert(succeeded(run(typed, project)).contains("Demo/Util"))
  }

  test("only a text with no package line is given one") {
    assertEquals(
      Compiler.sourceText(util, "x = 1\n"),
      "package Demo/Util\n\nx = 1\n"
    )
    assertEquals(Compiler.sourceText(util, ""), "package Demo/Util\n\n")
    assertEquals(
      Compiler.sourceText(util, "# a note\n\nx = 1\n"),
      "package Demo/Util\n\n# a note\n\nx = 1\n"
    )
    // Its own line stands, even when the package is filed under another name.
    val named = "package Other\n\nx = 1\n"
    assertEquals(Compiler.sourceText(util, named), named)
    // A line that cannot be read is left for the compiler to explain.
    val unreadable = "package lower\n\nx = 1\n"
    assertEquals(Compiler.sourceText(util, unreadable), unreadable)
    val output = failed(run(Cmd.Eval, Project.blank.edit(unreadable)))
    // The first line is the text's own first line.
    assert(output.contains("failed to parse src/WebDemo.bosatsu:1:9"), output)
  }

  property("what the compiler reads names its package unless a bad line does") {
    forAll(Gens.packageName, Gens.text) { (name, text) =>
      val read = Compiler.sourceText(name, text)
      Project.header(text) match {
        case Project.Header.Named(declared) =>
          assertEquals(read, text)
          assertEquals(Project.header(read), Project.Header.Named(declared))
        case Project.Header.Missing =>
          assert(read.endsWith(text), read)
          assertEquals(Project.header(read), Project.Header.Named(name))
        case Project.Header.Malformed =>
          assertEquals(read, text)
      }
    }
  }

  test("the sources laid out for the compiler are what it reads") {
    val project = Project.blank.edit("x = 1\n")
    assertEquals(
      Compiler
        .withSources(Compiler.emptyFileSystem, project)
        .flatMap(_.get(Compiler.sourcePath(Project.snippetName))),
      Some(Right(MemoryMain.FileContent.Str("package WebDemo\n\nx = 1\n")))
    )
  }

  test("a project with no test says so") {
    val (_, result) =
      compiler.run(Cmd.Test, misfiled, Compiler.emptyFileSystem)
    assertEquals(result, Result.Succeeded(Compiler.noTests))
  }

  test("the demo's test passes, across its two packages") {
    val output = succeeded(run(Cmd.Test, demo))
    assert(output.contains("Demo/Main"), output)
    assert(output.contains("1 passed"), output)
  }

  test("evaluating gives the value and type of the package in front") {
    val project = demoWith(
      main,
      """package Demo/Main
        |
        |from Demo/Util import square
        |
        |main = square(7)
        |""".stripMargin
    )
    assertEquals(succeeded(run(Cmd.Eval, project)), "49: Bosatsu/Predef::Int")
  }

  private val hello =
    """from Bosatsu/Prog import Main, await, pure
      |from Bosatsu/IO/Std import println, show_error
      |
      |main = Main(_ -> show_error((
      |  _ <- println("Hello, world!").await()
      |  pure(0)
      |), 1))
      |""".stripMargin

  test("Run prints the example once, with no type or extra newline") {
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      val project = Project.blank.edit(hello)
      val (cached, result) =
        compiler.run(Cmd.Run, project, Compiler.emptyFileSystem)
      assertEquals(result, Result.Succeeded("Hello, world!\n"))
      val edited =
        project.edit(hello.replace("println", "print").replace("world", "🌍"))
      assertEquals(
        compiler.run(Cmd.Run, edited, cached)._2,
        Result.Succeeded("Hello, 🌍!")
      )
    }
  }

  test("Run reads EOF, preserves stdout and reports stderr and the exit code") {
    val project = Project.blank.edit(
      """from Bosatsu/Prog import Main, await, pure
        |from Bosatsu/IO/Std import read_line, read_all_stdin, print, print_errln, show_error
        |
        |main = Main(args -> show_error((
        |  line <- read_line.await()
        |  rest <- read_all_stdin.await()
        |  if (line, rest, args) matches (None, "", ["bosatsu-eval"]):
        |    _ <- print("out").await()
        |    _ <- print_errln("err").await()
        |    pure(7)
        |  else:
        |    pure(2)
        |), 1))
        |""".stripMargin
    )
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      assertEquals(
        failed(run(Cmd.Run, project)),
        "out\nerr\nExited with code 7."
      )
    }
  }

  test("Run rejects an ordinary value and accepts a silent Main") {
    val error = failed(run(Cmd.Run, Project.blank.edit("n = 42\n")))
    assert(error.contains("--run requires a Bosatsu/Prog::Main value"), error)
    val silent =
      "from Bosatsu/Prog import Main, pure\n\nmain = Main(_ -> pure(0))\n"
    assertEquals(run(Cmd.Run, Project.blank.edit(silent)), Result.Succeeded(""))
  }

  test("Run reports unsupported host operations through IO/Std") {
    val project = Project.blank.edit(
      """from Bosatsu/Prog import Main, await, pure
        |from Bosatsu/IO/Std import show_error
        |from Bosatsu/IO/System import get_env
        |
        |main = Main(_ -> show_error((
        |  _ <- get_env("HOME").await()
        |  pure(0)
        |), 1))
        |""".stripMargin
    )
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      val error = failed(run(Cmd.Run, project))
      assert(error.contains("get_env requires Node.js"), error)
    }
  }

  test("the snapshot includes every exported package and its dependencies") {
    val imports =
      CoreAlpha.exported.toList.map(p => s"from ${p.asString} import x\n")
    val sources = List("package Example\n" + imports.mkString)
    val included = CoreAlpha.dependencies(sources).map(_.name).toSet
    assert(CoreAlpha.exported.nonEmpty)
    assert(CoreAlpha.exported.subsetOf(included))
    assert(!included.contains(PackageName.PredefName))
  }

  test("all commands can import core_alpha, without running its tests") {
    val project = Project.blank.edit(
      """from Bosatsu/List import any_List
        |
        |yes = any_List([False, True], flag -> flag)
        |test = Assertion(yes, "playground")
        |answer = any_List([yes], flag -> flag)
        |""".stripMargin
    )
    assertEquals(
      succeeded(run(Cmd.Eval, project)),
      "True: Bosatsu/Predef::Bool"
    )
    assertEquals(succeeded(run(Cmd.Json, project)), "true")
    assertEquals(succeeded(run(Cmd.Yaml, project)), "true")
    assert(succeeded(run(Cmd.Test, project)).contains("1 passed"))
    assert(succeeded(run(typed, project)).contains("WebDemo"))
    assert(succeeded(run(matchless, project)).contains("WebDemo"))
    assert(succeeded(run(c, project)).contains("playground"))
    assert(succeeded(run(python, project)).contains("answer"))
  }

  test("the active tab can use a core_alpha import in another tab") {
    val project = demoWith(
      util,
      """from Bosatsu/Json import string_to_Json, JInt
        |
        |export valid
        |
        |valid = string_to_Json("123") matches Some(JInt(123))
        |""".stripMargin
    )
    val active = project.select(main).getOrElse(fail("missing Demo/Main"))
    val source = active.edit("from Demo/Util import valid\n\nanswer = valid\n")
    assertEquals(succeeded(run(Cmd.Json, source)), "true")
  }

  test("a local package takes precedence over an import from core_alpha") {
    val source = Project.blank.edit(
      "from Bosatsu/List import any_List\n\nanswer = any_List([True], flag -> flag)\n"
    )
    val (cached, first) =
      compiler.run(Cmd.Json, source, Compiler.emptyFileSystem)
    assertEquals(succeeded(first), "true")
    val local = source
      .add(
        PackageName.parts("Local"),
        """package Bosatsu/List
        |
        |export any_List
        |
        |def any_List(xs: List[Bool], pred: Bool -> Bool) -> Bool: pred(xs matches [])
        |""".stripMargin
      )
      .toOption
      .flatMap(_.select(Project.snippetName))
      .getOrElse(fail("missing WebDemo"))
    val (next, second) = compiler.run(Cmd.Json, local, cached)
    assertEquals(succeeded(second), "false")
    assertEquals(succeeded(compiler.run(Cmd.Json, source, next)._2), "true")
  }

  test("JSON and YAML encode the last value in a pasted package") {
    val project = Project.blank.edit(
      """package MyLib/Config
        |
        |struct Config(name: String, replicas: Int)
        |
        |count = 3
        |production = Config { name: "shop", replicas: count }
        |""".stripMargin
    )
    val (cached, json) =
      compiler.run(Cmd.Json, project, Compiler.emptyFileSystem)
    assertEquals(
      succeeded(json),
      """{
        |  "name": "shop",
        |  "replicas": 3
        |}""".stripMargin
    )
    assert(cached.get(Chain.one("cache")).isDefined)
    val (afterYaml, yaml) = compiler.run(Cmd.Yaml, project, cached)
    assertEquals(succeeded(yaml), "name: shop\nreplicas: 3")

    val edited =
      project.edit(project.activeText.replace("count = 3", "count = 1"))
    val (_, preview) = compiler.run(Cmd.Yaml, edited, afterYaml)
    assertEquals(succeeded(preview), "name: shop\nreplicas: 1")
  }

  test("JSON and YAML follow the active tab and explain unsupported values") {
    val project = demoWith(
      main,
      """from Demo/Util import square
        |
        |answer = square(7)
        |""".stripMargin
    )
    val function = project.select(util).getOrElse(fail("missing Demo/Util"))
    List(Cmd.Json -> "Json", Cmd.Yaml -> "YAML").foreach { case (cmd, format) =>
      assertEquals(succeeded(run(cmd, project)), "49")
      val error = failed(run(cmd, function))
      assert(error.contains(s"cannot convert type to $format"), error)
    }
  }

  private def onUtil(cmd: Cmd): String =
    demo.select(util) match {
      case Some(project) => succeeded(inspect(cmd, project))
      case None          => fail("the demo has no Demo/Util")
    }

  test("the typed tree and Matchless are of the package in front") {
    List(typed, matchless).foreach { cmd =>
      val shown = onUtil(cmd)
      assert(shown.contains("Demo/Util"), shown)
      assert(shown.contains("square"), shown)
      assert(!shown.contains("sum of squares"), shown)
    }
  }

  test("each level says which passes ran: all of them, or none") {
    def passes(key: String, names: List[String]): String =
      names.mkString(s"$key [", " ", "]")
    val everyTyped =
      passes(":typed-passes", CompileOptions.TypedPass.ordered.map(_.cliName))
    val everyMatchless =
      passes(":matchless-passes", Pass.ordered.map(_.cliName))
    // The typed tree is laid out with a keyword and its value on two lines.
    def onOneLine(shown: String): String =
      shown.split("\\s+").mkString(" ")

    val optimized = onOneLine(succeeded(inspect(typed, demo)))
    assert(optimized.contains(":ir typedexpr"), optimized)
    assert(optimized.contains(everyTyped), optimized)
    val raw = onOneLine(succeeded(inspect(typedRaw, demo)))
    assert(raw.contains(":ir typedexpr"), raw)
    assert(raw.contains(passes(":typed-passes", Nil)), raw)

    val lowered = onOneLine(succeeded(inspect(matchless, demo)))
    assert(lowered.contains(":ir matchless"), lowered)
    assert(lowered.contains(everyTyped), lowered)
    assert(lowered.contains(everyMatchless), lowered)
    val direct = onOneLine(succeeded(inspect(matchlessRaw, demo)))
    assert(direct.contains(":ir matchless"), direct)
    assert(direct.contains(passes(":typed-passes", Nil)), direct)
    assert(direct.contains(passes(":matchless-passes", Nil)), direct)
  }

  test("the C is the program of every package's tests, whichever is in front") {
    val program = succeeded(inspect(c, demo))
    assert(program.contains("#include \"bosatsu_runtime.h\""), program)
    // The name of the demo's one test, which only Demo/Main has.
    assert(program.contains("sum of squares"), program)
    assert(program.contains("int main("), program)
    assertEquals(onUtil(c), program)
  }

  // One package, with nothing to test it.
  private val untested = Project.single(PackageName.parts("Lone"), "x = 1\n")

  test("with no test there is no program to generate C for, and that is said") {
    assertEquals(
      failed(run(c, untested)),
      // The compiler's own words: it looked in the Predef too.
      "no tests found in: Bosatsu/Predef, Lone\nusing regexes: .*"
    )
    // The other stages need no test.
    assert(succeeded(run(python, untested)).contains("x = 1"))
  }

  test("the Python is the module of the package in front") {
    assert(!succeeded(inspect(python, demo)).contains("def square("))
    assert(onUtil(python).contains("def square("))
  }

  test("a module is filed in a directory for each part of its package's name") {
    assertEquals(
      Compiler.pythonModule(main),
      Chain("generated", "Demo", "Main", "__init__.py")
    )
    val deep = PackageName.parts("Deep", "Er", "Still")
    assertEquals(
      Compiler.pythonModule(deep),
      Chain("generated", "Deep", "Er", "Still", "__init__.py")
    )
    // The generator files it there too, or there would be nothing to show.
    val module = succeeded(run(python, Project.single(deep, "x = 1\n")))
    assert(module.contains("x = 1"), module)
  }

  test(
    "of the files a generator answers with, the page shows the one it names"
  ) {
    val files = List(
      Chain("generated", "Bosatsu", "__init__.py") -> Doc.empty,
      Compiler.pythonModule(main) -> Doc.text("total = 14"),
      Compiler.cProgram -> Doc.text("int main(void) {}")
    )
    assertEquals(Compiler.cProgram, Chain("generated", "tests.c"))
    assertEquals(
      Compiler.generated(files, Compiler.pythonModule(main)),
      Result.Succeeded("total = 14")
    )
    assertEquals(
      Compiler.generated(files, Compiler.cProgram),
      Result.Succeeded("int main(void) {}")
    )
    // A generator that files things somewhere else is said, not shown wrong.
    assertEquals(
      Compiler.generated(files, Compiler.pythonModule(util)),
      Result.Failed(
        "internal error. generated/Demo/Util/__init__.py was not generated, only: " +
          "generated/Bosatsu/__init__.py, generated/Demo/Main/__init__.py, generated/tests.c"
      )
    )
  }

  test("a package with nothing in it has an empty module") {
    assertEquals(run(python, Project.blank), Result.Succeeded(""))
  }

  test("what cannot be compiled cannot be inspected, and the error is shown") {
    // One of each command line there is: showing, and the two generators.
    List(typed, c, python).foreach { cmd =>
      val output = failed(inspect(cmd, misspelled))
      assert(output.contains("src/Demo/Util.bosatsu"), output)
      assert(output.contains("nope"), output)
    }
  }

  test("an external value has no Python, and the compiler says which") {
    val external = Project.single(
      PackageName.parts("Ext"),
      "external def twice(x: Int) -> Int\n\ny = twice(2)\n"
    )
    assertEquals(
      failed(run(python, external)),
      "Missing external values:\n    package Ext [twice]"
    )
  }

  test("a failing test fails the run, in red") {
    val project = demoWith(
      main,
      """package Demo/Main
        |
        |tests = Assertion(False, "<b>never</b>")
        |""".stripMargin
    )
    val (_, result) = compiler.run(Cmd.Test, project, Compiler.emptyFileSystem)
    val output = failed(result)
    assert(output.contains("1 failed"), output)
    // The message is the text that was written, whatever it looks like.
    assert(output.contains("<b>never</b>"), output)
    assert(
      Ansi.parse(result.output).exists(_.style == Ansi.Style.Red),
      result.output
    )
  }

  // The demo, with a name in Demo/Util that nothing defines.
  private def misspelled: Project =
    demoWith(util, "package Demo/Util\n\nexport square\n\nsquare = nope\n")

  test("a compile error says which package's file it is in") {
    val output = failed(run(Cmd.Test, misspelled))
    assert(output.contains("src/Demo/Util.bosatsu"), output)
    assert(output.contains("nope"), output)
  }

  test("a package taken out of the project is gone from the next run") {
    val (fileSystem, first) =
      compiler.run(Cmd.Test, demo, Compiler.emptyFileSystem)
    assert(succeeded(first).contains("1 passed"), first.output)
    assert(fileSystem.get(Compiler.sourcePath(util)).isDefined)

    val withoutUtil = demo.remove(util) match {
      case Right(project) => project
      case Left(problem)  => fail(problem.message)
    }
    val (after, second) = compiler.run(Cmd.Test, withoutUtil, fileSystem)
    assert(failed(second).contains("Demo/Util"), second.output)
    // A failed run's file system is the one it started from: the sources of
    // this project and the cache the run before it left.
    assertEquals(after.get(Compiler.sourcePath(util)), None)
    assert(after.get(Compiler.sourcePath(main)).isDefined)
    assert(after.get(Chain.one("cache")).isDefined)
  }

  test("a finished run leaves a cache, and a run from it says the same") {
    val (fileSystem, first) =
      compiler.run(Cmd.Test, demo, Compiler.emptyFileSystem)
    assertEquals(Compiler.emptyFileSystem.get(Chain.one("cache")), None)
    assert(fileSystem.get(Chain.one("cache")).isDefined)
    val (_, second) = compiler.run(Cmd.Test, demo, fileSystem)
    assertEquals(succeeded(second), succeeded(first))
  }
}
