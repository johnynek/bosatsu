package dev.bosatsu

import cats.effect.IO
import cats.syntax.all.*
import dev.bosatsu.matchless.{BundleReader, MatchlessEdnLaws}
import dev.bosatsu.tool.{MixedScopeKey, ShowEdn}
import java.nio.file.Path

class EmitBundleCommandTest extends FileCommandFixtures {
  private val command = List("emit-bundle", "--manifest", "graph.json")
  private val jobs = List("--root-bundle", "jobs.pkg")
  private val other = List("--root-bundle", "other.pkg")
  private val out = List("--out", "app.edn")
  private val work = "exists a. Demo/Types::Work[a]"

  private def prepare(root: Path, runner: FileCommandRunner): IO[Unit] = {
    val sources = List(
      "Types" -> """package Demo/Types
                   |export Work()
                   |struct Work[a](item: a)
                   |""".stripMargin,
      "Jobs" -> """package Demo/Jobs
                  |from Demo/Types import Work
                  |nightly = Work(42)
                  |""".stripMargin,
      "Other" -> """package Demo/Other
                   |checks = Assertion(True, "other")
                   |""".stripMargin
    )
    for {
      _ <- sources.traverse_ { case (name, source) => write(root, s"$name.bosatsu", source) }
      _ <- List("jobs" -> List("Types", "Jobs"), "other" -> List("Other")).traverse_ {
        case (name, files) =>
          runner.run(root, "compile-packages" ::
            files.flatMap(file => List("--src", s"$file.bosatsu")) :::
            List("--packages-out", s"$name.pkg", "--sig-out", s"$name.sig")).map(success)
      }
      _ <- write(root, "deps.json", """{"schema_version":1,"libraries":[]}""")
      _ <- write(root, "graph.json",
        """{"schema_version":2,"kind":"mixed","packages":["jobs.pkg","other.pkg"],
          |"scope_maps":[],"dependency_context":"deps.json","externals":[]}""".stripMargin)
    } yield ()
  }

  test("entry types retain their own origins after inlining and roots are order independent") {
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

  test("invalid roots, entry types, exclusions and aliases fail before publication") {
    withRunner { (root, runner) =>
      val cases = List(
        out -> "expected at least one",
        (out ::: List("--root-bundle", "absent.pkg")) -> "unknown root bundle",
        (out ::: List("--root-library", "unknown@1.0.0")) -> "unknown root library",
        (jobs ::: out ::: List("--main", "Demo/Jobs")) -> "expected --main Package::binding",
        (jobs ::: out ::: List("--main", "Demo/Other::checks")) -> "unknown main package",
        (other ::: out ::: List("--main-type", work)) -> "unknown type Demo/Types::Work",
        (jobs ::: other ::: out ::: List("--test-type", work)) -> "excluded by the test types",
        (jobs ::: List("--out", "jobs.pkg")) -> "refers to runtime input"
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
