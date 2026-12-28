package dev.bosatsu.jsui

import cats.data.Chain
import dev.bosatsu.{CompilerBuildInfo, MemoryMain, PackageName}
import org.scalacheck.Prop.forAll
import Compiler.Result

class CompilerTest extends munit.ScalaCheckSuite {
  import Gens.demo

  private val compiler = new Compiler(CompilerBuildInfo.constant)

  private val main = PackageName.parts("Demo", "Main")
  private val util = PackageName.parts("Demo", "Util")

  private def run(cmd: Cmd, project: Project): Result =
    compiler.run(cmd, project, Compiler.emptyFileSystem)._2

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
    assertEquals(Compiler.sourcePath(main), Chain("src", "Demo", "Main.bosatsu"))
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
      demo.select(util).map(Compiler.args(Cmd.Show, _)),
      Some("tool" :: "show" :: "--package" :: "Demo/Util" :: inputs)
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
        "--cache_dir",
        "cache",
        "--color",
        "ansi"
      )
    )
    assertEquals(succeeded(run(Cmd.Eval, misfiled)), "7: Bosatsu/Predef::Int")
    assert(succeeded(run(Cmd.Show, misfiled)).contains("Real/Name"))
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
      .replace("    case Shipping: 5\n", "    case Shipping: 5\n    case Express: 10\n")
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
    assert(succeeded(run(Cmd.Show, pasted(lessonFixed))).contains("WebDemo"))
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
    assert(succeeded(run(Cmd.Show, project)).contains("Demo/Util"))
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

  test("showing is about the package in front") {
    val shown = demo.select(util).map(p => succeeded(run(Cmd.Show, p)))
    assert(shown.exists(_.contains("Demo/Util")), shown)
    assert(shown.exists(_.contains("square")), shown)
    assert(!shown.exists(_.contains("sum of squares")), shown)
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

  test("a compile error says which package's file it is in") {
    val project = demoWith(util, "package Demo/Util\n\nexport square\n\nsquare = nope\n")
    val output = failed(run(Cmd.Test, project))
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
