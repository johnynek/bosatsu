package dev.bosatsu

import java.nio.file.{Files, Path}
import java.util.Comparator
import dev.bosatsu.library.LibraryIdentity
import dev.bosatsu.rankn.Type
import dev.bosatsu.matchless.{BundleReader, MatchlessConformance, MatchlessEdnLaws}
import dev.bosatsu.tool.{CliException, ExitCode => ToolExitCode, Output, ShowEdn}
import scala.concurrent.duration._
import scala.util.{Failure, Success, Try}

// allow us to unsafeRunSync
import cats.effect.unsafe.implicits.global

class PathModuleTest extends munit.FunSuite {
  override def munitTimeout: Duration = 6.minutes

  private val workspaceInputs = MatchlessConformance.extraInputs.mkString(" ")

  private def writeFile(path: Path, content: String): Unit = {
    Files.createDirectories(path.getParent)
    Files.writeString(path, content): Unit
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

  // The library supplies Bosatsu/Prog, which only the core library may do.
  private def withLibraryRepo[A](fn: Path => A): A = {
    val repo = Files.createTempDirectory("bosatsu-path-module-")
    try {
      Files.createDirectories(repo.resolve(".git"))
      val initExit =
        runAndReport(
          "init",
          "--repo_root",
          repo.toString,
        "--name",
        "core_alpha",
        "--repo_uri",
        "https://example.com/mylib",
          "--src_root",
          "src",
          "--version",
          "0.0.1"
        )
      assertEquals(initExit, ToolExitCode.Success)

      writeFile(
        repo.resolve("src/Bosatsu/Prog.bosatsu"),
        """package Bosatsu/Prog
          |
          |export Main(), Prog(), pure
          |
          |enum Prog[e, a]:
          |  Pure(value: a)
          |  Raise(err: e)
          |
          |struct Main(run: List[String] -> Prog[String, Int])
          |
          |def pure(a):
          |  Pure(a)
          |""".stripMargin
      )
      writeFile(
        repo.resolve("src/MyLib/Foo.bosatsu"),
        """package MyLib/Foo
          |
          |from Bosatsu/Prog import Main, pure
          |
          |export main, runner
          |exposes Bosatsu/Prog
          |
          |main = 42
          |
          |runner = Main(args -> match args:
          |  case [_, "--compact"]:
          |    pure(0)
          |  case _:
          |    pure(1)
          |)
          |""".stripMargin
      )

      fn(repo)
    } finally deleteRecursively(repo)
  }

  def run(args: String*): Output[Path] =
    PathModule.run(args.toList) match {
      case Left(h)   => fail(s"got help: $h on command: ${args.toList}")
      case Right(io) =>
        io.attempt.unsafeRunSync() match {
          case Right(out) =>
            out
          case Left(err)  =>
            fail(s"${err.getMessage}\ncommand: ${args.toList.mkString(" ")}")
        }
    }

  def runAndReport(args: String*): ToolExitCode =
    PathModule.runAndReport(args.toList) match {
      case Left(h)   => fail(s"got help: $h on command: ${args.toList}")
      case Right(io) =>
        io.attempt.unsafeRunSync() match {
          case Right(code) =>
            code
          case Left(err)   =>
            fail(s"${err.getMessage}\ncommand: ${args.toList.mkString(" ")}")
        }
    }

  private def helpText(args: String*): String =
    PathModule.run(args.toList) match {
      case Left(help) => help.toString
      case Right(_)   =>
        fail(s"expected help output for command: ${args.toList.mkString(" ")}")
    }

  private def subcommands(helpText: String): List[String] =
    helpText.linesIterator
      .dropWhile(_ != "Subcommands:")
      .drop(1)
      .collect { case line if line.startsWith("    ") && !line.startsWith("        ") =>
        line.trim
      }
      .toList

  test("root help lists top-level commands in the intended order") {
    val msg = helpText("--help")
    assertEquals(
      subcommands(msg),
      List(
        "check",
        "test",
        "build",
        "bundle",
        "json",
        "doc",
        "publish",
        "eval",
        "fetch",
        "deps",
        "list",
        "show",
        "assemble",
        "init",
        "tool",
        "version",
        "c-runtime"
      )
    )
    assert(!msg.contains("\n  lib"), msg)
  }

  test("tool help lists subcommands in the intended order") {
    assertEquals(
      subcommands(helpText("tool", "--help")),
      List(
        "check",
        "headers",
        "generate-protobuf",
        "compile-packages",
        "validate-graph",
        "verify-toolchain",
        "inspect-library",
        "lock",
        "emit-c",
        "bundle",
        "render-json",
        "test",
        "transpile",
        "json",
        "doc",
        "eval",
        "deps",
        "show",
        "assemble",
        "extract-iface",
        "protoc-plugin"
      )
    )
  }

  test("tool bundle groups all writers and readers, leaving language backends under transpile") {
    assertEquals(subcommands(helpText("tool", "bundle", "--help")),
      List("build", "emit", "list", "run", "test"))
    assertEquals(subcommands(helpText("tool", "transpile", "--help")), List("python", "c"))
    List("build", "emit").foreach { verb =>
      val help = helpText("tool", "bundle", verb, "--help")
      List("--output", "-o", "--main-type", "--test-type", "--json", "--edn").foreach { flag =>
        assert(help.contains(flag), clues(verb, flag, help))
      }
    }
    assert(PathModule.run(List("tool", "transpile", "--input", "x.bosatsu", "matchless", "-o", "x.edn")).isLeft)
    assert(PathModule.run(List("tool", "emit-bundle", "--manifest", "graph.json", "--out", "x.edn")).isLeft)
    assert(PathModule.run(List("tool", "bundle", "emit", "--manifest", "graph.json", "--out", "x.edn")).isLeft)
  }

  test("top-level library commands use repo mode") {
    withLibraryRepo { repo =>
      assertEquals(
        runAndReport("check", "--repo_root", repo.toString),
        ToolExitCode.Success
      )

      run(
        "json",
        "write",
        "--repo_root",
        repo.toString,
        "--main",
        "MyLib/Foo::main"
      ) match {
        case Output.JsonOutput(Json.JNumberStr("42"), _) => ()
        case other                                       =>
          fail(s"expected json output, got: $other")
      }

      run(
        "show",
        "--repo_root",
        repo.toString,
        "--package",
        "MyLib/Foo"
      ) match {
        case Output.ShowOutput(Output.ShowValue.Typed(packs, _, _, _), _) =>
          assertEquals(packs.map(_.name.asString), List("MyLib/Foo"))
        case other =>
          fail(s"expected show output, got: $other")
      }
    }
  }

  test("bundle writers leave sources and library configuration intact through output aliases") {
    withLibraryRepo { repo =>
      val source = repo.resolve("src/MyLib/Foo.bosatsu")
      val alias = Files.createSymbolicLink(repo.resolve("out.edn"), source)
      val config = repo.resolve("src/core_alpha_conf.json")
      val registry = repo.resolve("bosatsu_libs.json")
      val inputs = List(source, config, registry)
      val before = inputs.map(Files.readString(_))
      val library = List("bundle", "--repo_root", repo.toString)
      val build = List("tool", "bundle", "build", "--input_all_subdir", repo.resolve("src").toString)
      val pending = repo.resolve("missing/../src/MyLib/Foo.bosatsu")
      val requests = List(build -> alias, library -> alias, library -> pending, library -> config, library -> registry)
      requests.foreach { case (command, out) =>
        val args = command ::: List("--main", "MyLib/Foo::main", "--output", out.toString)
        val result = PathModule.run(args).fold(help => fail(help.toString), identity)
        result.attempt.unsafeRunSync() match {
          case Left(CliException.Basic(msg, ToolExitCode.Error)) =>
            assert(msg.contains("refers to runtime input"), clues(args, msg))
          case other => fail(s"expected an output collision for $args, got $other")
        }
        assertEquals(inputs.map(Files.readString(_)), before)
      }
    }
  }

  test("bundle writes library-scoped Matchless that a JVM host can evaluate") {
    withLibraryRepo { repo =>
      val conf = repo.resolve("src/core_alpha_conf.json")
      val config = Json.parserFile.parseAll(Files.readString(conf)) match {
        case Right(Json.JObject(items)) =>
          Json.JObject(("default_main" -> Json.JString("MyLib/Foo")) ::
            items.filterNot(_._1 == "default_main"))
        case _ => fail("expected a library configuration")
      }
      writeFile(conf, config.render)
      val out = repo.resolve("app.edn")
      def bundle(args: String*): BundleReader.Program = {
        val cmd = List("bundle", "--repo_root", repo.toString, "-o", out.toString)
        assertEquals(runAndReport((cmd ++ args)*), ToolExitCode.Success)
        val text = Files.readString(out)
        EdnInterop.checkOneForm(text)
        BundleReader.link[LibraryIdentity](MatchlessEdnLaws.parse(text), Predef.evalExternals)
      }
      val default = bundle()
      assertEquals(default.mains.map(_._1.name.asString), List("runner"))
      assertEquals(default.mainTypes, List(Some(Type.ProgMainType)))
      assertEquals(runAndReport("tool", "bundle", "run", "--input", out.toString, "--", "--compact"),
        ToolExitCode.Success)
      run("show", "--repo_root", repo.toString, "--ir", "matchless") match {
        case Output.ShowOutput(report, _) =>
          val shown = MatchlessEdnLaws.parse(ShowEdn.showDoc(report).render(100))
          default.checkShow(shown, default.mains.head._1.origin, includePredef = true)
        case _ => fail("expected library Matchless show")
      }
      val program = bundle("--main", "MyLib/Foo::main")
      assertEquals(program.mains.map(_._1.name.asString), List("main"))
      assertEquals(program.mainTypes, List(None))
      assertEquals(Value.VInt.unapply(program.mains.head._2.value).map(_.intValue), Some(42))
    }
  }

  test("bundle entry type flags override library configuration") {
    withLibraryRepo { repo =>
      val conf = repo.resolve("src/core_alpha_conf.json")
      val config = Json.parserFile.parseAll(Files.readString(conf)) match {
        case Right(Json.JObject(items)) =>
          Json.JObject(List(
            "main_types" -> Json.JArray(Vector(Json.JString("Bosatsu/Predef::Int"))),
            "test_types" -> Json.JArray(Vector(Json.JString("Bosatsu/Prog::Main")))
          ) ::: items)
        case _ => fail("expected a library configuration")
      }
      writeFile(conf, config.render)
      val out = repo.resolve("app.edn")
      def bundle(args: String*): String = {
        val cmd = List("bundle", "--repo_root", repo.toString, "-o", out.toString)
        assertEquals(runAndReport((cmd ++ args)*), ToolExitCode.Success)
        Files.readString(out)
      }
      val text = bundle()
      EdnInterop.checkOneForm(text)
      val configured = BundleReader.linkWith[LibraryIdentity](
        MatchlessEdnLaws.parse(text), Predef.evalExternals,
        Map(ShowEdn.encodeType(Type.ProgMainType) -> (_ => Test.Assertion(true, "custom runner")))
      )
      assertEquals(configured.tests(PackageName.parts("MyLib", "Foo")).value,
        Test.Assertion(true, "custom runner"))
      assertEquals(configured.mainTypes, List(Some(Type.IntType)))
      val overridden = bundle("--no-tests", "--main-type", "Bosatsu/Prog::Main")
      val app = BundleReader.link[LibraryIdentity](MatchlessEdnLaws.parse(overridden), Predef.evalExternals)
      assertEquals(app.mainTypes, List(Some(Type.ProgMainType)))
      assertEquals(app.mains.map(_._1.name.asString), List("runner"))
      assert(app.tests.isEmpty)

      val broad = bundle("--no-tests", "--main-type", "exists a. a")
      val all = BundleReader.link[LibraryIdentity](MatchlessEdnLaws.parse(broad), Predef.evalExternals)
      assertEquals(all.mains.map(_._1.pack.asString).sorted, List("Bosatsu/Prog", "MyLib/Foo"))
    }
  }

  test("--no-tests leaves configured private tests valid on a warm and a cold cache") {
    withLibraryRepo { repo =>
      val src = repo.resolve("src")
      writeFile(src.resolve("MyLib/Foo.bosatsu"),
        """package MyLib/Foo
          |struct Check[a](item: a)
          |nightly = Check(42)
          |last = "other"
          |""".stripMargin)
      val conf = src.resolve("core_alpha_conf.json")
      val config = Json.parserFile.parseAll(Files.readString(conf)) match {
        case Right(Json.JObject(items)) =>
          Json.JObject(("test_types" -> Json.JArray(Vector(
            Json.JString("exists a. MyLib/Foo::Check[a]")))) :: items)
        case _ => fail("expected a library configuration")
      }
      writeFile(conf, config.render)
      val out = repo.resolve("app.edn")
      def bundle(flags: String*): String = {
        val cmd = List("bundle", "--repo_root", repo.toString, "-o", out.toString)
        assertEquals(runAndReport((cmd ++ flags)*), ToolExitCode.Success)
        Files.readString(out)
      }
      assert(!bundle("--no-tests").contains("nightly"))
      assert(bundle().contains("nightly"))
      assert(!bundle("--no-tests").contains("nightly"))
    }
  }

  test("eval and native generation accept aliases for Main and exported Test") {
    withLibraryRepo { repo =>
      writeFile(repo.resolve("src/MyLib/Foo.bosatsu"),
        """package MyLib/Foo
          |from Bosatsu/Prog import Main, pure
          |export check, Check, Command, runner
          |exposes Bosatsu/Prog
          |type Command = Main
          |type Check = Test
          |runner: Command = Main(_ -> pure(0))
          |check: Check = Assertion(True, "ok")
          |""".stripMargin)
      val inputs = List("--input_all_subdir", repo.resolve("src").toString)
      val runner = List("--run", "--main", "MyLib/Foo::runner")
      assertEquals(runAndReport((List("tool", "eval") ::: inputs ::: runner)*), ToolExitCode.Success)
      assertEquals(runAndReport((List("eval", "--repo_root", repo.toString) ::: runner)*), ToolExitCode.Success)
      def generate(mode: String*): String = {
        val out = repo.resolve("out.c")
        val args = List("tool", "transpile") ::: inputs ::: List("c", "--outdir", repo.toString,
          "--output", out.toString) ::: mode.toList
        assertEquals(runAndReport(args*), ToolExitCode.Success)
        Files.readString(out)
      }
      assert(generate("--main", "MyLib/Foo").contains("bsts_Bosatsu_Prog_run_main"))
      assert(generate("--test", "--value", "MyLib/Foo::check").contains("bsts_test_run("))
    }
  }

  test("top-level eval --run accepts delimiter-separated args") {
    withLibraryRepo { repo =>
      assertEquals(
        runAndReport(
          "eval",
          "--repo_root",
          repo.toString,
          "--main",
          "MyLib/Foo::runner",
          "--run",
          "--",
          "--compact"
        ),
        ToolExitCode.Success
      )
    }
  }

  test("tool subcommands reject removed package-root options") {
    val badCommands = List(
      "tool check --package_root test_workspace --input test_workspace/Foo.bosatsu",
      "tool test --search --test_file test_workspace/Bar.bosatsu"
    )

    badCommands.foreach { command =>
      PathModule.run(command.split("\\s+").toList) match {
        case Left(help) =>
          val msg = help.toString
          assert(
            msg.contains("Unexpected option") || msg.contains("Unexpected argument"),
            msg
          )
        case Right(_)   =>
          fail(s"expected parse failure for command: $command")
      }
    }
  }

  test("tool test direct run of a file") {
    val deps = List("Nat", "List", "Bool", "Int64", "Rand", "Properties", "BinNat")
    val inputs =
      deps.map(n => s"--input test_workspace/${n}.bosatsu").mkString(" ")
    val out = run(
      s"tool test $inputs --test_file test_workspace/Queue.bosatsu"
        .split("\\s+")
        .toSeq*
    )
    out match {
      case Output.TestOutput(results, _, _) =>
        val res = results.collect {
          case (pn, Some(t)) if pn.asString == "Bosatsu/Collection/Queue" =>
            t.value
        }
        assertEquals(res.length, 1)
      case other => fail(s"expected test output: $other")
    }
  }

  test("tool test search run of a file") {
    val out = run(
      "tool test --input test_workspace/Foo.bosatsu --test_file test_workspace/Bar.bosatsu"
        .split("\\s+")
        .toSeq*
    )
    out match {
      case Output.TestOutput(results, _, _) =>
        val res = results.collect {
          case (pn, Some(t)) if pn.asString == "Bar" => t.value
        }
        assertEquals(res.length, 1)
        assertEquals(res.head.assertions, 1)
        assertEquals(res.head.failureCount, 0)
      case other => fail(s"expected test output: $other")
    }
  }

  test("tool eval --run executes Bosatsu/FibBench::main") {
    val cmd =
      s"tool eval --run --main Bosatsu/FibBench::main --input_dir test_workspace $workspaceInputs 20"
        .split("\\s+")
        .toSeq
    val exitCode = runAndReport(cmd*)
    assertEquals(exitCode, ToolExitCode.Success)
  }

  test("tool eval --run accepts delimiter-separated args") {
    val cmd =
      s"tool eval --run --main Bosatsu/FibBench::main --input_dir test_workspace $workspaceInputs -- 20"
        .split("\\s+")
        .toSeq
    val exitCode = runAndReport(cmd*)
    assertEquals(exitCode, ToolExitCode.Success)
  }

  test("tool eval delimiter args without --run return trailing args error") {
    val cmd =
      s"tool eval --main Bosatsu/FibBench::main --input_dir test_workspace $workspaceInputs -- --compact"
        .split("\\s+")
        .toList

    PathModule.run(cmd) match {
      case Left(help) =>
        fail(s"got help: $help on command: ${cmd.mkString(" ")}")
      case Right(io) =>
        io.attempt.unsafeRunSync() match {
          case Left(err) =>
            val msg = Option(err.getMessage).getOrElse(err.toString)
            assert(msg.contains("trailing args require --run"), msg)
          case Right(out) =>
            fail(s"expected trailing-args failure, got output: $out")
        }
    }
  }

  test("tool test python transpile on the entire test_workspace") {
    val out = run(
      s"tool transpile --input_dir test_workspace/ $workspaceInputs python --outdir pyout --externals test_workspace/Prog.bosatsu_externals --evaluators test_workspace/Prog.bosatsu_eval"
        .split("\\s+")
        .toSeq*
    )
    out match {
      case Output.TranspileOut(_) =>
        assert(true)
      case other => fail(s"expected transpile output: $other")
    }
  }

  // test_workspace has shapes that no C snippet test has, and CI's C jobs,
  // which compile and run this program, are not measured for coverage.
  test("tool transpile c --test on the entire test_workspace") {
    val out = run(
      s"tool transpile --input_dir test_workspace/ $workspaceInputs c --test --emitmode all --gen_ext_headers --outdir cout"
        .split("\\s+")
        .toSeq*
    )
    out match {
      // the C runtime implements every external of test_workspace, so
      // --gen_ext_headers has no header to write
      case Output.TranspileOut((path, doc) :: Nil) =>
        assertEquals(path.getFileName.toString, "output.c")
        val code = doc.render(100)
        assert(code.contains("bsts_test_run(\"Bosatsu/Dict\""), code.takeRight(2000))
      case other => fail(s"expected one transpiled C file: $other")
    }
  }

  test("tool transpile c --gen_ext_headers writes headers only for externals the runtime lacks") {
    val dir = Files.createTempDirectory("bosatsu-gen-ext-headers-")
    try {
      val src = dir.resolve("Native.bosatsu")
      writeFile(
        src,
        """package My/Native
          |
          |export twice
          |
          |external def twice(x: Int) -> Int
          |
          |test = Assertion(twice(2).add(1).eq_Int(5), "twice")
          |""".stripMargin
      )
      run(
        "tool",
        "transpile",
        "--input",
        src.toString,
        "c",
        "--test",
        "--gen_ext_headers",
        "--outdir",
        dir.resolve("out").toString
      ) match {
        case Output.TranspileOut(outs) =>
          val byName = outs.map { case (path, doc) =>
            (path.getFileName.toString, doc.render(100))
          }.toMap
          // The add and eq_Int calls lower to helpers in bosatsu_runtime.h.
          assertEquals(
            byName.keySet,
            Set("output.c", "bosatsu_ext_My_l_Native.h")
          )
          assert(
            byName("bosatsu_ext_My_l_Native.h")
              .contains("BValue bsts_glob_My_l_Native_l_twice(BValue a);"),
            byName("bosatsu_ext_My_l_Native.h")
          )
          val code = byName("output.c")
          assert(code.contains("#include \"bosatsu_runtime.h\""), code)
          assert(code.contains("bsts_integer_inc("), code)
          assert(code.contains("bsts_integer_equals("), code)
          assert(code.contains("#include \"bosatsu_ext_My_l_Native.h\""), code)
        case other => fail(s"expected transpile output: $other")
      }
    } finally deleteRecursively(dir)
  }

  test("tool test search with json write") {

    val out = run(
      "tool json write --input test_workspace/Foo.bosatsu --main_file test_workspace/Bar.bosatsu"
        .split("\\s+")
        .toSeq*
    )
    out match {
      case Output.JsonOutput(j @ Json.JObject(_), _) =>
        assertEquals(
          j.toMap,
          Map(
            "value" -> Json.JBool(true),
            "message" -> Json.JString("got the right string")
          )
        )
        assertEquals(j.items.length, 2)
      case other => fail(s"expected json object output: $other")
    }
  }

  test("tool test search with json write --yaml") {
    val out = run(
      "tool json write --input test_workspace/Foo.bosatsu --main_file test_workspace/Bar.bosatsu --yaml"
        .split("\\s+")
        .toSeq*
    )
    out match {
      case Output.Basic(doc, _) =>
        val rendered = doc.render(120)
        assert(rendered.contains("value: true"), rendered)
        assert(
          rendered.contains("message: \"got the right string\""),
          rendered
        )
      case other => fail(s"expected yaml output: $other")
    }
  }

  test("tool test search json apply") {
    val cmd =
      s"tool json apply --input_dir test_workspace/ $workspaceInputs --main Bosatsu/Num/Nat::mult --json_string"
        .split("\\s+")
        .toList :+ "[2, 4]"

    run(cmd*) match {
      case Output.JsonOutput(Json.JNumberStr("8"), _) => ()
      case other => fail(s"expected json object output: $other")
    }
  }

  test("tool test search json traverse") {
    val cmd =
      s"tool json traverse --input_dir test_workspace/ $workspaceInputs --main Bosatsu/Num/Nat::mult --json_string"
        .split("\\s+")
        .toList :+ "[[2, 4], [3, 5]]"

    run(cmd*) match {
      case Output.JsonOutput(
            Json.JArray(Vector(Json.JNumberStr("8"), Json.JNumberStr("15"))),
            _
          ) =>
        ()
      case other => fail(s"expected json object output: $other")
    }
  }

  test("error coverage on json command") {
    def fails(str: String, suffix: String*) =
      PathModule.run(str.split("\\s+").toList ::: suffix.toList) match {
        case Left(h)   => fail(s"got help: $h, expected a non-help command")
        case Right(io) =>
          Try(io.unsafeRunSync()) match {
            case Success(s) => fail(s"got Success($s) expected to fail")
            case Failure(_) => ()
          }
      }

    // ill-typed json fails
    val cmd =
      s"tool json apply --input_dir test_workspace/ $workspaceInputs --main Bosatsu/Num/Nat::mult --json_string"
    fails(cmd, "[\"2\", 4]")
    fails(cmd, "[2, \"4\"]")
    // wrong arity
    fails(cmd, "[2, 4, 3]")
    fails(cmd, "[2]")
    fails(cmd, "[]")
    // unknown command fails
    val badName =
      s"tool json apply --input_dir test_workspace/ $workspaceInputs --main Bosatsu/Num/Nat::foooooo --json_string 23"
    fails(badName)
    val badPack =
      s"tool json apply --input_dir test_workspace/ $workspaceInputs --main Bosatsu/DoesNotExist --json_string 23"
    fails(badPack)
    // bad json fails
    fails(cmd, "[\"2\", foo, bla]")
    fails(cmd, "[42, 31] and some junk")
    // exercise unsupported, we cannot write mult, it is a function
    fails(
      s"tool json write --input_dir test_workspace/ $workspaceInputs --main Bosatsu/Num/Nat::mult"
    )
    // a bad main name triggers help
    PathModule.run(
      "tool json write --input_dir test_workspace --main Bo//".split(' ').toList
    ) match {
      case Left(_)  => ()
      case Right(_) => fail("expected invalid main name to fail")
    }
    PathModule.run(
      "tool json write --input_dir test_workspace --main Bo:::boop"
        .split(' ')
        .toList
    ) match {
      case Left(_)  => ()
      case Right(_) => fail("expected invalid main name to fail")
    }
  }

  List(MatchlessConformance.smoke, MatchlessConformance.workspace).foreach { corpus =>
    test(s"${corpus.file} agrees with direct evaluation and Matchless show") {
      val inputs = corpus.inputs
      val direct = run(("tool" :: "test" :: inputs)*)
      val cmd = List("tool", "bundle", "build") ::: inputs ::: List("-o", corpus.file)
      val text = run(cmd*) match {
        case Output.TranspileOut(List((_, doc))) => doc.render(100)
        case other => fail(s"expected a single bundle: $other")
      }
      val verified = MatchlessConformance.verify(corpus, text, direct)
      val file = Files.createTempFile("bundle-", ".edn")
      try {
        writeFile(file, text)
        run("tool", "bundle", "test", "--input", file.toString) match {
          case Output.TestOutput(results, _, _) =>
            val counts = results.sortBy(_._1).map { case (pn, result) =>
              val tree = result.getOrElse(fail(s"missing test for ${pn.asString}")).value
              assertEquals(tree.failureCount, 0, pn.asString)
              pn.asString -> Json.JNumberStr(tree.assertions.toString)
            }
            assertEquals(Json.JObject(counts), verified.counts)
          case _ => fail("expected bundle tests")
        }
      } finally Files.deleteIfExists(file): Unit
      val show = List("tool", "show") ::: inputs ::: List("--ir", "matchless")
      run(show*) match {
        case Output.ShowOutput(report, _) =>
          verified.program.checkToolShow(MatchlessEdnLaws.parse(ShowEdn.showDoc(report).render(100)))
        case other => fail(s"expected Matchless show output: $other")
      }
    }
  }

  test("evaluation by name with shadowing") {
    run(
      "tool json write --input test_workspace/Foo.bosatsu --main Foo::x"
        .split("\\s+")
        .toSeq*
    ) match {
      case Output.JsonOutput(Json.JString("this is Foo"), _) =>
        ()
      case other => fail(s"unexpeced: $other")
    }
  }
}
