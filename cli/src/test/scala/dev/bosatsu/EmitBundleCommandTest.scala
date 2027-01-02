package dev.bosatsu

import cats.effect.IO
import cats.syntax.all.*
import dev.bosatsu.matchless.{BundleReader, MatchlessEdnLaws}
import dev.bosatsu.tool.{ExitCode, MixedScopeKey, ShowEdn}
import java.nio.file.Path

class EmitBundleCommandTest extends FileCommandFixtures {
  private val command = List("bundle", "emit", "--manifest", "graph.json")
  private val jobs = List("--root-bundle", "jobs.pkg")
  private val other = List("--root-bundle", "other.pkg")
  private val out = List("--output", "app.edn")
  private val work = "exists a. Demo/Types::Work[a]"

  private def prepare(root: Path, runner: FileCommandRunner): IO[Unit] = {
    val sources = List(
      "Types" -> """package Demo/Types
                   |export Work()
                   |struct Work[a](item: a)
                   |""".stripMargin,
      "Hidden" -> """package Demo/Hidden
                    |export Secret(), number
                    |struct Secret(value: Int)
                    |number = 42
                    |""".stripMargin,
      "Factory" -> """package Demo/Factory
                     |from Demo/Hidden import number
                     |from Demo/Types import Work
                     |export make
                     |exposes Demo/Types
                     |make = Work(number)
                     |""".stripMargin,
      "Jobs" -> """package Demo/Jobs
                  |from Demo/Factory import make
                  |nightly = make
                  |""".stripMargin,
      "Other" -> """package Demo/Other
                   |checks = Assertion(True, "other")
                   |""".stripMargin
    )
    for {
      _ <- sources.traverse_ { case (name, source) => write(root, s"$name.bosatsu", source) }
      _ <- List(
        ("helpers", List("Types", "Hidden", "Factory"), Nil),
        ("jobs", List("Jobs"), List("--direct-interface", "helpers.sig")),
        ("other", List("Other"), Nil)
      ).traverse_ {
        case (name, files, deps) =>
          runner.run(root, "compile-packages" ::
            files.flatMap(file => List("--src", s"$file.bosatsu")) ::: deps :::
            List("--packages-out", s"$name.pkg", "--sig-out", s"$name.sig")).map(success)
      }
      _ <- write(root, "deps.json", """{"schema_version":1,"libraries":[]}""")
      _ <- write(root, "graph.json",
        """{"schema_version":2,"kind":"mixed","packages":["helpers.pkg","jobs.pkg","other.pkg"],
          |"scope_maps":[],"dependency_context":"deps.json","externals":[]}""".stripMargin)
    } yield ()
  }

  test("entry types exposed by imports retain their origins after inlining regardless of root order") {
    withRunner { (root, runner) =>
      val options = List("--main-type", work, "--test-type", work, "--test-type", "Bosatsu/Predef::Test")
      val entry = MatchlessEdnLaws.read(EntryPoints.parse(work))
      for {
        _ <- prepare(root, runner)
        emitted <- runner.run(root, command ::: jobs ::: other ::: options ::: out)
        _ = success(emitted)
        text <- read(root, "app.edn")
        _ = EdnInterop.checkOneForm(text)
        _ = assert(text.contains("\"Demo/Types\" \"Demo/Types\""), text)
        data = MatchlessEdnLaws.parse(text)
        program = BundleReader.linkWith[MixedScopeKey](data, Externals.empty, Map(
          ShowEdn.encodeType(entry) -> { v =>
            Test.Assertion(Value.VInt.unapply(v).exists(_.intValue == 42), "job")
          }
        ))
        _ = assertEquals(program.mainTypes, List(Some(entry)))
        _ = assertEquals(program.tests(PackageName.parts("Demo", "Jobs")).value, Test.Assertion(true, "job"))
        _ = assertEquals(program.tests(PackageName.parts("Demo", "Other")).value, Test.Assertion(true, "other"))
        projected <- runner.run(root, command ::: other ::: jobs ::: options ::: List("--json") ::: out)
        _ = success(projected)
        jsonText <- read(root, "app.edn")
        json = Json.parserFile.parseAll(jsonText).fold(err => fail(err.toString), identity)
        _ = MatchlessEdnLaws.exact(MatchlessEdnLaws.read(ShowEdn.jsonToEdn(json)), data)
      } yield ()
    }
  }

  test("default ProgTest selection resolves the type exposed by a helper") {
    withRunner { (root, runner) =>
      for {
        _ <- write(root, "Prog.bosatsu",
          """package Bosatsu/Prog
            |export Prog, ProgTest(), pure
            |external type Prog[err: +*, res: +*]
            |external def pure[err, res](value: res) -> Prog[err, res]
            |struct ProgTest(check: List[String] -> forall err. Prog[err, Test])
            |""".stripMargin)
        _ <- write(root, "Harness.bosatsu",
          """package Demo/Harness
            |from Bosatsu/Prog import ProgTest, pure
            |export suite
            |exposes Bosatsu/Prog
            |def suite(msg: String) -> ProgTest: ProgTest(_ -> pure(Assertion(True, msg)))
            |""".stripMargin)
        _ <- write(root, "Example.bosatsu",
          """package Demo/Example
            |from Demo/Harness import suite
            |checks = suite("example")
            |""".stripMargin)
        compiled <- runner.run(root, List("compile-packages",
          "--src", "Prog.bosatsu", "--src", "Harness.bosatsu", "--src", "Example.bosatsu",
          "--packages-out", "jobs.pkg", "--sig-out", "jobs.sig"))
        _ = success(compiled)
        _ <- write(root, "deps.json", """{"schema_version":1,"libraries":[]}""")
        _ <- write(root, "graph.json",
          """{"schema_version":2,"kind":"mixed","packages":["jobs.pkg"],
            |"scope_maps":[],"dependency_context":"deps.json","externals":[]}""".stripMargin)
        emitted <- runner.run(root, command ::: jobs ::: out)
        _ = success(emitted)
        text <- read(root, "app.edn")
        _ = EdnInterop.checkOneForm(text)
        program = BundleReader.link[MixedScopeKey](MatchlessEdnLaws.parse(text), Predef.evalExternals)
        _ = assertEquals(program.tests(PackageName.parts("Demo", "Example")).value, Test.Assertion(true, "example"))
        projected <- runner.runWorker(root, List("emit-bundle", "--manifest", "graph.json") :::
          jobs ::: List("-o", "example.bundle.json"))
        _ = success(projected)
        run <- PathModule.runAndReport(List("tool", "bundle", "test", "--input",
          root.resolve("example.bundle.json").toString, "--quiet")).fold(h => fail(h.toString), identity)
        _ = assertEquals(run, ExitCode.Success)
      } yield ()
    }
  }

  test("invalid roots, entry types, exclusions and aliases fail before publication") {
    withRunner { (root, runner) =>
      val cases = List(
        out -> "expected at least one",
        (out ::: List("--root-bundle", "absent.pkg")) -> "unknown root bundle",
        (out ::: List("--root-library", "unknown@1.0.0")) -> "unknown root library",
        (jobs ::: out ::: List("--main", "Demo/Jobs")) -> "expected --main Package::binding",
        (jobs ::: out ::: List("--main", "Demo/Other::checks")) -> "unknown main package",
        (other ::: out ::: List("--main-type", work)) -> "unknown type Demo/Types::Work",
        (jobs ::: out ::: List("--main-type", "Demo/Hidden::Secret")) -> "unknown type Demo/Hidden::Secret",
        (jobs ::: other ::: out ::: List("--test-type", work)) -> "excluded by the test types",
        (jobs ::: List("--output", "jobs.pkg")) -> "refers to runtime input"
      )
      for {
        _ <- prepare(root, runner)
        _ <- write(root, "app.edn", "original")
        _ <- cases.traverse_ { case (args, expected) =>
          for {
            result <- runner.run(root, command ::: args)
            _ = failure(result)
            _ = assert(result.stderr.contains(expected), result.stderr)
            contents <- read(root, "app.edn")
            _ = assertEquals(contents, "original")
          } yield ()
        }
      } yield ()
    }
  }
}
