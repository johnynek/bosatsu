package dev.bosatsu

import cats.data.Chain
import cats.implicits._
import dev.bosatsu.library.{LibConfig, Libraries, Name, Version}
import dev.bosatsu.tool.Output
import munit.FunSuite
import scala.collection.immutable.SortedMap

class LibBuildImplicitPackageTest extends FunSuite {
  private type ErrorOr[A] = Either[Throwable, A]
  private val module = MemoryMain[ErrorOr]

  private def renderJson[A: Json.Writer](value: A): String =
    Json.Writer.write(value).render

  private def errMsg(err: Throwable): String =
    module
      .mainExceptionToString(err)
      .orElse(Option(err.getMessage))
      .getOrElse(
        err.toString
      )

  private def runWithState(
      cmd: List[String]
  ): ErrorOr[(MemoryMain.State, Output[Chain[String]])] =
    module.run(cmd) match {
      case Left(help) =>
        Left(new Exception(s"got help: $help on command: $cmd"))
      case Right(io) =>
        for {
          state <- MemoryMain.State.from[ErrorOr](baseFiles, Nil, Nil)
          res <- io.run(state)
        } yield res
    }

  private def hasFile(state: MemoryMain.State, path: Chain[String]): Boolean =
    state.get(path).exists {
      case Right(_) => true
      case Left(_)  => false
    }

  private val progSrc =
    """package Bosatsu/Prog

export Main()

struct Main(x: Int)
"""

  private val fibSrc =
    """package MyLib/Fib

from Bosatsu/Prog import Main

main = Main(0)
"""

  // The library supplies Bosatsu/Prog, which only the core library may do.
  private val baseConfig =
    LibConfig.init(Name("core_alpha"), "https://example.com", Version(0, 0, 1))
  private def baseFiles: List[(Chain[String], String)] = filesFor(baseConfig)

  private def filesFor(conf: LibConfig): List[(Chain[String], String)] = {
    val libs = Libraries(SortedMap(Name("core_alpha") -> "src"))
    List(
      Chain("repo", "bosatsu_libs.json") -> renderJson(libs),
      Chain("repo", "src", "core_alpha_conf.json") -> renderJson(conf),
      Chain("repo", "src", "Bosatsu", "Prog.bosatsu") -> progSrc,
      Chain("repo", "src", "MyLib", "Fib.bosatsu") -> fibSrc
    )
  }

  test("build uses explicit package names from source") {
    val cmd =
      List(
        "build",
        "--repo_root",
        "repo",
        "--outdir",
        "out",
        "-m",
        "MyLib/Fib"
      )

    module.runWith(baseFiles, Nil, Nil)(cmd) match {
      case Right(Output.Basic(_, _)) => ()
      case Right(other)              => fail(s"unexpected output: $other")
      case Left(err)                 => fail(errMsg(err))
    }
  }

  test("check validates configured types even when every binding is used") {
    val unknown = EntryPoints.parse("MyLib/Fib::Missing").fold(msg => fail(msg), identity)
    val files = filesFor(baseConfig.copy(test_types = Some(List(unknown))))
    val res = module.runWith(files, Nil, Nil)(List("check", "--repo_root", "repo"))
    assert(res.left.exists(err => errMsg(err).contains("unknown type MyLib/Fib::Missing")), res)
  }

  test("build diagnoses the configured main type and rejects an unsupported runner") {
    def rejected(entry: String, expected: String): Unit = {
      val tpe = EntryPoints.parse(entry).fold(msg => fail(msg), identity)
      val files = filesFor(baseConfig.copy(main_types = Some(List(tpe))))
      val args = List("build", "--repo_root", "repo", "--outdir", "out", "-m", "MyLib/Fib")
      val result = module.runWith(files, Nil, Nil)(args)
      assert(result.left.exists(err => errMsg(err).contains(expected)), result)
    }
    rejected("Bosatsu/Predef::String", "no value of type Bosatsu/Predef::String in MyLib/Fib")
    rejected("exists a. a", "no native runner for")
  }

  test("invalid main package suggests nearest package name") {
    val cmd =
      List(
        "build",
        "--repo_root",
        "repo",
        "--outdir",
        "out",
        "-m",
        "MyLib/Fbi"
      )

    module.runWith(baseFiles, Nil, Nil)(cmd) match {
      case Right(out) =>
        fail(s"expected failure, got output: $out")
      case Left(err) =>
        val msg = errMsg(err)
        assert(msg.contains("invalid main package `MyLib/Fbi`: unknown package."), msg)
        assert(msg.contains("Did you mean: MyLib/Fib ?"), msg)
        assert(
          msg.matches(
            """(?s).*\([0-9]+ packages? available\.\).*"""
          ),
          msg
        )
        assert(!msg.contains("known packages:"), msg)
    }
  }

  test("invalid main package with no close match avoids known package dump") {
    val cmd =
      List(
        "build",
        "--repo_root",
        "repo",
        "--outdir",
        "out",
        "-m",
        "Does/NotExist"
      )

    module.runWith(baseFiles, Nil, Nil)(cmd) match {
      case Right(out) =>
        fail(s"expected failure, got output: $out")
      case Left(err) =>
        val msg = errMsg(err)
        assert(
          msg.contains("invalid main package `Does/NotExist`: unknown package."),
          msg
        )
        assert(
          msg.matches(
            """(?s).*\([0-9]+ packages? available\.\).*"""
          ),
          msg
        )
        assert(!msg.contains("Did you mean:"), msg)
        assert(!msg.contains("known packages:"), msg)
    }
  }

  test("build allows -o without --outdir") {
    val cmd =
      List(
        "build",
        "--repo_root",
        "repo",
        "-m",
        "MyLib/Fib",
        "-o",
        "main.c"
      )

    runWithState(cmd) match {
      case Right((state, Output.Basic(_, _))) =>
        assert(hasFile(state, Chain("main.c")))
      case Right((_, other)) =>
        fail(s"unexpected output: $other")
      case Left(err) =>
        fail(errMsg(err))
    }
  }

  test("build allows -e without --outdir or -o") {
    val cmd =
      List(
        "build",
        "--repo_root",
        "repo",
        "-m",
        "MyLib/Fib",
        "-e",
        "fib"
      )

    module.run(cmd) match {
      case Right(_)  => ()
      case Left(help) =>
        fail(s"expected parse success with -e only, got help: $help")
    }
  }

  test("build requires --outdir, -o, or -e") {
    val cmd =
      List("build", "--repo_root", "repo", "-m", "MyLib/Fib")

    module.run(cmd) match {
      case Left(help) =>
        val msg = help.toString
        assert(msg.contains("--outdir"), msg)
        assert(msg.contains("-o"), msg)
        assert(msg.contains("-e"), msg)
      case Right(_) =>
        fail("expected parse failure when no output selector is set")
    }
  }

  test("build -o is relative to cwd, not outdir") {
    val cmd =
      List(
        "build",
        "--repo_root",
        "repo",
        "--outdir",
        "out",
        "-m",
        "MyLib/Fib",
        "-o",
        "main.c"
      )

    runWithState(cmd) match {
      case Right((state, Output.Basic(_, _))) =>
        assert(hasFile(state, Chain("main.c")))
        assert(!hasFile(state, Chain("out", "main.c")))
      case Right((_, other)) =>
        fail(s"unexpected output: $other")
      case Left(err) =>
        fail(errMsg(err))
    }
  }
}
