package dev.bosatsu.matchless

import cats.data.Chain
import dev.bosatsu.{Bytes, Externals, Json, MemoryMain, Test, Value}
import dev.bosatsu.tool.{CliException, ExitCode, Output, ShowEdn}

class BundleCommandTest extends munit.FunSuite {
  private type Result[A] = Either[Throwable, A]
  private val main = MemoryMain[Result]

  private val sources = List(
    "Prog" -> """package Bosatsu/Prog
                |export Prog, Main(), ProgTest(), pure
                |external type Prog[err: +*, res: +*]
                |external def pure[e, a](x: a) -> Prog[e, a]
                |struct Main(run: List[String] -> forall e. Prog[e, Int])
                |struct ProgTest(run: List[String] -> forall e. Prog[e, Test])
                |""".stripMargin,
    "App" -> """package Demo/App
               |from Bosatsu/Prog import Main, pure
               |export launch, other, answer, Command
               |exposes Bosatsu/Prog
               |type Command = Main
               |answer = 42
               |launch: Command = Main(args -> match args:
               |  case ["bosatsu-eval", "a", "--json", "--"]: pure(17)
               |  case _: pure(23)
               |)
               |other = Main(_ -> pure(7))
               |checks = Assertion(True, "plain")
               |""".stripMargin,
    "More" -> """package Demo/More
                |from Bosatsu/Prog import ProgTest, pure
                |checks = ProgTest(args -> pure(Assertion(eq_Int(length_List(args), 0), "prog")))
                |""".stripMargin
  ).map((file, text) => Chain(file + ".bosatsu") -> text)

  private def emit(path: String, flags: String*): String = {
    val inputs = sources.flatMap((file, _) => List("--input", file.toList.head))
    val cmd = List("tool", "bundle", "build") ::: inputs ::: List("--output", path) ::: flags.toList
    main.runWith(sources, Nil, Nil)(cmd).fold(throw _, identity) match {
      case Output.TranspileOut(List((_, doc))) => doc.render(100)
      case _ => fail("expected a single bundle")
    }
  }

  // The consumer receives just the serialized file in a fresh filesystem.
  private def command(path: String, text: String, verb: String, flags: String*) =
    main.runWith(List(Chain(path) -> text), Nil, Nil)(
      List("tool", "bundle", verb, "--input", path) ::: flags.toList
    )

  private def reject(text: String, message: String, verb: String, flags: String*): Unit =
    command("app.edn", text, verb, flags*) match {
      case Left(CliException.Basic(msg, ExitCode.Error)) =>
        assert(msg.contains(message), clues(msg, message))
      case other => fail(s"expected $message, got $other")
    }

  private def exit(path: String, text: String, flags: String*): ExitCode =
    command(path, text, "run", flags*).fold(throw _, identity) match {
      case Output.RunMainResult(run) => Output.mainRunResult(run.value)._1
      case _ => fail("expected a program result")
    }

  private lazy val app = emit("app.edn", "--main", "Demo/App::launch")

  test("build rejects output paths shared with sources, includes or dependencies") {
    val file = "Demo.bosatsu"
    val files = List(Chain(file) -> "package Demo\nmain = 1\n")
    List("--input", "--include", "--pub_dep", "--priv_dep").foreach { flag =>
      val args = List("tool", "bundle", "build", flag, file, "-o", file)
      main.runWith(files, Nil, Nil)(args) match {
        case Left(CliException.Basic(msg, ExitCode.Error)) =>
          assert(msg.contains("refers to runtime input"), clues(flag, msg))
        case _ => fail(s"expected a collision with $flag")
      }
    }
  }

  test("a named alias of Main records the standard runner without discovering other mains") {
    assertEquals(exit("app.edn", app), ExitCode.Other(23))
    assertEquals(exit("app.edn", app, "--main", "Demo/App", "a", "--", "--json", "--"), ExitCode.Other(17))
    reject(app, "unknown bundle main", "run", "--main", "Demo/App::other")
    reject(app, "unknown bundle test", "test", "--value", "Demo/App::launch")
    command("app.edn", app, "list").fold(throw _, identity) match {
      case Output.Basic(doc, None) =>
        assertEquals(doc.render(100).linesIterator.toList, List(
          "main  Demo/App::launch  Bosatsu/Prog::Main",
          "test  Demo/App::checks  Bosatsu/Predef::Test",
          "test  Demo/More::checks  Bosatsu/Prog::ProgTest"
        ))
      case _ => fail("expected a list of entries")
    }
  }

  test("multiple mains require a unique selection and unrestricted values stay untyped") {
    val many = emit("app.edn", "--main", "Demo/App::answer", "--main", "Demo/App::other", "--no-tests")
    reject(many, "multiple mains", "run")
    reject(many, "multiple mains", "run", "--main", "Demo/App")
    reject(many, "--main-type Bosatsu/Prog::Main", "run", "--main", "Demo/App::answer")
    reject(many, "no tests", "test")
    assertEquals(exit("app.edn", many, "--main", "Demo/App::other"), ExitCode.Other(7))
    val custom = emit("app.edn", "--main-type", "Demo/App::Command")
    reject(custom, "unsupported main runner Demo/App::Command", "run")
  }

  test("extension defaults and explicit overrides work independently for writers, readers and listing") {
    val json = emit("app.bundle.json", "--main", "Demo/App::other")
    val edn = emit("legacy.json", "--edn", "--main", "Demo/App::other")
    assert(json.startsWith("{"))
    assert(edn.startsWith("(bundle"))
    assertEquals(exit("app.bundle.json", json), ExitCode.Other(7))
    assertEquals(exit("legacy.json", edn, "--edn"), ExitCode.Other(7))
    assertEquals(exit("legacy.edn", json, "--json"), ExitCode.Other(7))
    assertEquals(exit("app", edn), ExitCode.Other(7))
    reject(edn, "invalid JSON", "list", "--json")
    val duplicate = """{"$form":"show","$form":"bundle","format":"1"}"""
    reject(duplicate, "duplicate field", "list", "--json")
    command("app.json", json, "list", "--output-json").fold(throw _, identity) match {
      case Output.JsonOutput(Json.JObject(fields), None) =>
        assertEquals(fields.map(_._1), List("mains", "tests"))
        assert(fields.head._2.render.contains("Demo/App::other"))
      case _ => fail("expected list JSON")
    }
    List("list", "test", "run").foreach { verb =>
      assert(main.run(List("tool", "bundle", verb, "--input", "app.json", "--json", "--edn")).isLeft)
    }
  }

  test("test selection validates every selector, preserves order and ignores repeats") {
    def results(flags: String*) =
      command("app.edn", app, "test", flags*).fold(throw _, identity) match {
        case Output.TestOutput(tests, _, quiet) =>
          assertEquals(quiet, flags.contains("--quiet"))
          tests.map((pn, result) => pn.asString -> result.getOrElse(fail("missing test")).value)
        case _ => fail("expected tests")
      }
    val all = List(
      "Demo/App" -> Test.Assertion(true, "plain"),
      "Demo/More" -> Test.Assertion(true, "prog")
    )
    assertEquals(results(), all)
    assertEquals(results("--test_package", "Demo/More", "--quiet", "--color", "none"), all.tail)
    assertEquals(results("--value", "Demo/App::checks"), all.take(1))
    assertEquals(results("--value", "Demo/More::checks", "--value", "Demo/App::checks",
      "--value", "Demo/More::checks"), all)
    assert(main.run(List("tool", "bundle", "test", "--input", "app.edn", "--value", "Demo/App")).isLeft)
    reject(app, "unknown bundle test", "test", "--test_package", "Demo/App", "--test_package", "Missing")
    val custom = app.replace("Bosatsu/Prog::ProgTest", "Demo/More::Custom")
    reject(custom, "unsupported test runner", "test")
    assert(command("app.edn", custom, "test", "--value", "Demo/App::checks").isRight)
    assertEquals(exit("app.edn", custom), ExitCode.Other(23))
  }

  test("operator selectors and names that resemble their encodings remain distinct") {
    val text =
      """(bundle :format 1 :mains [(main nil "Demo" op__plus) (main nil "Demo" q__op____plus)]
        | :tests [] :origins [(origin nil :packages [(package :name "Demo"
        | :defs [(def op__plus 1) (def q__op____plus 2)])])])""".stripMargin
    reject(text, "Demo::operator + has no runner", "run", "--main", "Demo::operator +")
    reject(text, "Demo::`op__plus` has no runner", "run", "--main", "Demo::op__plus")
  }

  test("invalid origins, duplicate entries and open runner types are diagnosed before evaluation") {
    val text =
      """(bundle :format 1 :mains [(main "Demo" "Demo" main)] :tests []
        | :origins [(origin "Demo" :packages [(package :name "Demo"
        | :defs [(def v 1) (def main (with-origins ["Demo"] Demo/v))])])])""".stripMargin
    val entry = """(main "Demo" "Demo" main)"""
    reject(text.replace(entry, s"$entry $entry"), "duplicate main", "list")
    reject(text.replace("""["Demo"]""", """["Demo" "Absent"]"""), "known origin", "list")
    reject(text.replace(":packages", """:deps {"Demo" "Demo"} :packages"""), "later origin", "list")
    reject(text.replace("main)]", "main a)]"), "closed runner type", "list")
    reject(text.replace(":tests []", """:tests [(test "Demo" "Demo" v)]"""), "expected (test", "test")
    reject(text.replace(":mains", ":unknown-field"), "missing :mains", "list")
    reject(text.replace("Demo/v", "Demo/+"), "literal Matchless name", "list")
    reject(text.replace("Demo/v", """(fn [(name "x")] x)"""), "literal Matchless name", "list")
    assert(command("app.edn", text.replace(":mains", ":extra nil :mains"), "list").isRight)
  }

  test("list accepts deeply nested Matchless in both transports") {
    val depth = 5000
    val body = "(if true 1 " * depth + "0" + ")" * depth
    val text =
      s"""(bundle :format 1 :mains [(main nil "Demo" value)] :tests []
         | :origins [(origin nil :packages [(package :name "Demo"
         | :defs [(def value $body)])])])""".stripMargin
    val json = ShowEdn.ednToJson(MatchlessEdnLaws.parse(text)).render
    List("app.edn" -> text, "app.json" -> json).foreach { case (path, input) =>
      command(path, input, "list").fold(throw _, identity) match {
        case Output.Basic(doc, None) =>
          assertEquals(doc.render(100), "main  Demo::value  (no runner)")
        case _ => fail("expected a list of entries")
      }
    }
  }

  test("listing deeply nested runner types preserves every argument") {
    val depth = 5000
    val runner = "(\"Bosatsu/Predef::List\" " * depth + "\"Bosatsu/Predef::Int\"" + ")" * depth
    val text =
      s"""(bundle :format 1 :mains [(main nil "Demo" value $runner)] :tests []
         | :origins [(origin nil :packages [(package :name "Demo" :defs [(def value 0)])])])""".stripMargin
    command("app.edn", text, "list").fold(throw _, identity) match {
      case Output.Basic(doc, None) =>
        val expected = "Bosatsu/Predef::List[" * depth + "Bosatsu/Predef::Int" + "]" * depth
        assertEquals(doc.render(100), s"main  Demo::value  $expected")
      case _ => fail("expected a list of entries")
    }
    List("""("Bosatsu/Prog::Main")""", """(forall [] "Bosatsu/Prog::Main")""").foreach { bad =>
      reject(text.replace(runner, bad), "invalid runner type", "run")
    }
  }

  test("forcing long binding, predicate, effect, branch and alias chains preserves order") {
    val depth = 5000
    def bindings(prefix: String, first: String): String =
      (1 to depth).iterator.map(i => s"$prefix$i $prefix${i - 1}").mkString(s"${prefix}0 $first ", " ", "")
    val steps = (0 until depth).iterator.map(i => s"(assert (= !0 $i)) (set! !0 ${i + 1})").mkString(" ")
    val aliases = (1 to depth).iterator.map(i => s"(def v$i Demo/v${i - 1})").mkString(" ")
    val guards = s"(= y$depth $depth) " * depth
    val branches = s"""(= x$depth 0) (enum 0 [2 2] false "early") """ * depth
    val text =
      s"""(bundle :format 1 :mains [] :tests [(test nil "Demo" v$depth "Bosatsu/Predef::Test")]
         | :origins [(origin nil :packages [(package :name "Demo" :defs [
         | (def v0 (let-mut [!0] (do (set! !0 0) $steps
         |   (let [${bindings("x", "!0")}]
         |     (cond $branches
         |       (let [${bindings("y", s"x$depth")}] (and $guards)) (enum 0 [2 2] true "last")
         |       :else (enum 0 [2 2] false "missed"))))))
         | $aliases])])])""".stripMargin
    command("app.edn", text, "test").fold(throw _, identity) match {
      case Output.TestOutput(List((_, Some(test))), _, _) =>
        assertEquals(test.value, Test.Assertion(true, "last"))
      case _ => fail("expected a single test")
    }
  }

  test("condition chains short circuit writes and untaken self references") {
    val sets = (1 to 12000).iterator.map(i => s"(set! !0 $i)").mkString(" ")
    val text =
      s"""(bundle :format 1 :mains [] :tests [(test nil "Demo" checks "Bosatsu/Predef::Test")]
         | :origins [(origin nil :packages [(package :name "Demo" :defs [
         | (def checks (let-mut [!0] (do $sets
         |   (cond (and (= !0 0) (set! !0 0) true) Demo/checks
         |         (= !0 12000) (enum 0 [2 2] true "ok")
         |         true Demo/checks
         |         :else Demo/checks))))])])])""".stripMargin
    command("app.edn", text, "test").fold(throw _, identity) match {
      case Output.TestOutput(List((_, Some(test))), _, _) =>
        assertEquals(test.value, Test.Assertion(true, "ok"))
      case _ => fail("expected a single test")
    }
  }

  test("an unfinished definition fails on use but a delayed self reference links") {
    val text =
      """(bundle :format 1 :mains [] :tests [(test nil "Demo" checks "Bosatsu/Predef::Test")]
        | :origins [(origin nil :packages [(package :name "Demo"
        | :defs [(def checks Demo/checks)])])])""".stripMargin
    def report(input: String): (MemoryMain.State, ExitCode) = {
      val action = main.runAndReport(List("tool", "bundle", "test", "--input", "test.edn", "--color", "none"))
        .fold(help => fail(help.toString), identity)
      val state = MemoryMain.State.empty.withFile(Chain("test.edn"), MemoryMain.FileContent.Str(input))
        .getOrElse(fail("cannot add bundle"))
      action.run(state).fold(throw _, identity)
    }

    val (error, code) = report(text)
    assertEquals(code, ExitCode.Error)
    assert(error.stdErr.render(100).contains("cyclic initialization of Demo::checks"))
    val assertion = text.replace("Demo/checks", """(enum 0 [2 2] false "did not pass")""")
    val (failure, status) = report(assertion)
    assertEquals(status, ExitCode.Error)
    assert(failure.stdOut.render(100).contains("did not pass"))

    val delayed = text.replace("Demo/checks", "(fn [x] (if (= x 0) 42 (Demo/checks 0)))")
      .replace("""(test nil "Demo" checks "Bosatsu/Predef::Test")""", "")
      .replace(":mains []", """:mains [(main nil "Demo" checks)]""")
    val bundle = MatchlessEdnLaws.read(Bundle.read(MatchlessEdnLaws.parse(delayed)))
    val values = MatchlessEdnLaws.read(bundle.link(Externals.empty))
    val fn = values(bundle.mains.head.address).value.asFn
    assertEquals(Value.VInt.unapply(fn(Value.VInt(1))).map(_.intValue), Some(42))
  }

  test("malformed UTF-8 is rejected before parsing a bundle") {
    val bytes = MemoryMain.FileContent.Bytes(Bytes.copyFromArray(Array[Byte](-1)))
    val state = MemoryMain.State.empty.withFile(Chain("bad.edn"), bytes)
      .getOrElse(fail("cannot add bundle"))
    main.runIn(state)(List("tool", "bundle", "list", "--input", "bad.edn")) match {
      case Left(CliException.Basic(msg, ExitCode.Error)) => assert(msg.contains("invalid UTF-8"), msg)
      case _ => fail("expected a decoding error")
    }
  }

  test("missing bundle files are command errors") {
    main.runWith(Nil, Nil, Nil)(List("tool", "bundle", "list", "--input", "absent.edn")) match {
      case Left(CliException.Basic(message, ExitCode.Error)) =>
        assert(message.contains("cannot read bundle absent.edn"), message)
      case _ => fail("expected a missing input error")
    }
  }

  test("listing works without host externals and linking checks even unused branches") {
    val text =
      """(bundle :format 1 :mains [] :tests [(test nil "App" checks "Bosatsu/Predef::Test")]
        | :origins [(origin nil :packages [(package :name "App" :externals [[missing 1]]
        | :defs [(def checks (if true true App/missing))])])])""".stripMargin
    assert(command("app.edn", text, "list").isRight)
    reject(text, "missing external App::missing", "test")
    reject(text, "no mains", "run")
    reject(text.replace("1]]", "-1]]"), "invalid external arity", "list")
    reject(text.replace("App/missing", "App/other"), "missing or later", "test")
    reject(text.replace("format 1", "format 2"), "unsupported bundle format", "list")
    reject(text.replace("checks \"Bosatsu", "other \"Bosatsu"), "missing entry point", "test")
    reject(text + " nil", "invalid EDN", "list")
    reject("(show :ir matchless)", "expected a Matchless bundle", "list")
  }
}
