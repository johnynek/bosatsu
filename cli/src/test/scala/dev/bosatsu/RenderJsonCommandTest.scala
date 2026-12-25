package dev.bosatsu

import cats.effect.IO
import cats.syntax.all._
import dev.bosatsu.hashing.Algo
import java.nio.file.{Files, Path, Paths}

class RenderJsonCommandTest extends FileCommandFixtures {
  private val emptyContext = """{"schema_version":1,"libraries":[]}"""
  private val source =
    """package Demo/Config
      |export greeting, pair, effect, identity
      |greeting = "雪"
      |def pair(label: String, count: Int) -> (String, Int):
      |  (label, count.add(1))
      |def identity[a](value: a) -> a: value
      |external def host(i: Int) -> Int
      |effect = host(9)
      |""".stripMargin

  private def graph(packages: String, extra: String): String =
    s"""{"schema_version":2,"kind":"mixed","packages":$packages,"scope_maps":[],
       |"dependency_context":"data/deps.json","externals":[]$extra}""".stripMargin

  private val baseArgs = List("render-json", "--manifest", "data/graph.json")
  private val bundleArgs = baseArgs ::: List(
    "--root-bundle",
    "data/config.pkg",
    "--out",
    "data/result.json"
  )

  private def prepare(root: Path, runner: FileCommandRunner): IO[Unit] =
    for {
      _ <- write(root, "data/Config.bosatsu", source)
      _ <- write(root, "data/deps.json", emptyContext)
      _ <- write(root, "data/graph.json", graph("""["data/config.pkg"]""", ""))
      compiled <- runner.run(
        root,
        List(
          "compile-packages",
          "--src",
          "data/Config.bosatsu",
          "--packages-out",
          "data/config.pkg",
          "--sig-out",
          "data/config.sig"
        )
      )
      _ = success(compiled)
    } yield ()

  private def assertJson(actual: String, expected: String): Unit =
    assertEquals(
      Json.parserFile.parseAll(actual),
      Json.parserFile.parseAll(expected)
    )

  test(
    "writes, applies ordered files and traverses both batch shapes through the file runner"
  ) {
    withRunner { (root, runner) =>
      val labelMap =
        """{"schema_version":1,"implementations":[{"path":"data/config.pkg","label":"//data:config"}]}"""
      for {
        _ <- prepare(root, runner)
        _ <- write(root, "data/labels.json", labelMap)
        _ <- write(root, "data/label.json", """"item"""")
        _ <- write(root, "data/count.json", "41")
        _ <- write(root, "data/batch.json", """[["b",3],["a",1]]""")
        _ <- write(root, "data/keyed.json", """{"b":["two",1],"a":["one",0]}""")
        _ <- List(
          List("--main", "Demo/Config::greeting") -> """"雪"""",
          List(
            "--main",
            "Demo/Config::pair",
            "--json-arg",
            "data/label.json",
            "--json-arg",
            "data/count.json"
          ) ->
            """["item",42]""",
          List(
            "--main",
            "Demo/Config::pair",
            "--traverse-input",
            "data/batch.json"
          ) -> """[["b",4],["a",2]]""",
          List(
            "--main",
            "Demo/Config::pair",
            "--traverse-input",
            "data/keyed.json"
          ) ->
            """{"b":["two",2],"a":["one",1]}"""
        ).traverse_ { case (args, expected) =>
          for {
            result <- runner.runWorker(
              root,
              bundleArgs ::: List(
                "--implementation-labels",
                "data/labels.json"
              ) ::: args
            )
            _ = success(result)
            actual <- read(root, "data/result.json")
            _ = assertJson(actual, expected)
          } yield ()
        }
      } yield ()
    }
  }

  test(
    "reports invalid input, arity, type, scope and externals without publishing a replacement"
  ) {
    withRunner { (root, runner) =>
      val call = List("--main", "Demo/Config::pair")
      for {
        _ <- prepare(root, runner)
        _ <- write(root, "data/result.json", "123")
        _ <- write(root, "data/bad.json", "{")
        _ <- write(root, "data/count.json", "1")
        _ <- write(root, "data/array.json", """[["ok",3],["bad","string"]]""")
        _ <- write(root, "data/object.json", """{"second":["bad","string"]}""")
        _ <- IO.blocking {
          Files.write(
            root.resolve("data/utf8.json"),
            Array(0xc3.toByte, 0x28.toByte)
          )
          ()
        }
        cases = List(
          List("--main", "Demo/Config") -> "expected --main Package::binding",
          List(
            "--main",
            "Demo/Other::greeting"
          ) -> "not in the selected bundle",
          List("--main", "Demo/Config::absent") -> "not found",
          List(
            "--main",
            "Demo/Config::effect"
          ) -> "no evaluator external for Demo/Config::host",
          List(
            "--main",
            "Demo/Config::identity",
            "--json-arg",
            "data/count.json"
          ) -> "cannot convert type to JSON",
          call -> "cannot convert type to JSON",
          (call ::: List(
            "--json-arg",
            "data/bad.json"
          )) -> "invalid JSON in data/bad.json",
          (call ::: List(
            "--json-arg",
            "data/utf8.json"
          )) -> "invalid UTF-8 in JSON file data/utf8.json",
          (call ::: List(
            "--json-arg",
            "data/missing.json"
          )) -> "cannot read JSON input data/missing.json",
          (call ::: List(
            "--json-arg",
            "data/count.json"
          )) -> "expected a JSON argument array of size 2",
          (call ::: List(
            "--json-arg",
            "data/count.json",
            "--json-arg",
            "data/count.json"
          )) ->
            "argument 1 (data/count.json)",
          (call ::: List(
            "--traverse-input",
            "data/array.json"
          )) -> "batch index 1: argument 2",
          (call ::: List(
            "--traverse-input",
            "data/object.json"
          )) -> "batch key second: argument 2",
          (call ::: List(
            "--traverse-input",
            "data/count.json"
          )) -> "expected an array or object",
          (call ::: List(
            "--traverse-input",
            "data/count.json",
            "--json-arg",
            "data/count.json"
          )) ->
            "mutually exclusive"
        )
        _ <- cases.traverse_ { case (args, expected) =>
          for {
            result <- runner.run(root, bundleArgs ::: args)
            _ = failure(result)
            _ = assert(result.stderr.contains(expected), result.stderr)
            actual <- read(root, "data/result.json")
            _ = assertEquals(actual, "123")
          } yield ()
        }
      } yield ()
    }
  }

  test(
    "evaluation rejects native fields and requires a toolchain pin for core"
  ) {
    withRunner { (root, runner) =>
      val command = bundleArgs ::: List("--main", "Demo/Config::greeting")
      List(
        graph("[]", "")
          .replace("\"schema_version\":2", "\"schema_version\":1") ->
          "unsupported evaluation schema version",
        graph(
          "[]",
          ""","runtime_archive":"rt.tgz""""
        ) -> "evaluation cannot use native runtime inputs",
        graph(
          "[]",
          ""","core_library":"core.lib""""
        ) -> "core_library requires a toolchain manifest",
        graph(
          "[]",
          ""","library_roots":[{"name":"lib","version":"1.0.0"},{"name":"lib","version":"1.0.0"}]"""
        ) ->
          "duplicate identity in library_roots"
      ).traverse_ { case (manifest, expected) =>
        for {
          _ <- write(root, "data/graph.json", manifest)
          result <- runner.run(root, command)
          _ = failure(result)
          _ = assert(result.stderr.contains(expected), result.stderr)
        } yield ()
      }
    }
  }

  test("renders verified library exports from a graph with no loose bundles") {
    withRunner { (root, runner) =>
      val artifact = "data/common.lib"
      val fixture =
        Paths.get("test_workspace/inspect_library/common-v1.0.0.bosatsu_lib")
      val command = baseArgs ::: List(
        "--root-library",
        "common@1.0.0",
        "--out",
        "data/result.json"
      )
      for {
        _ <- write(
          root,
          "data/graph.json",
          graph(
            "[]",
            ""","library_roots":[{"name":"common","version":"1.0.0"}]"""
          )
        )
        digest <- IO.blocking {
          val bytes = Files.readAllBytes(fixture)
          Files.write(root.resolve(artifact), bytes)
          Algo.hashBytes[Algo.Sha256](bytes).hex
        }
        _ <- write(
          root,
          "data/deps.json",
          s"""{"schema_version":1,"libraries":[{"name":"common","version":"1.0.0","path":"$artifact",
             |"hashes":["sha256:$digest"]}]}""".stripMargin
        )
        result <- runner.run(
          root,
          command ::: List("--main", "Common/Util::common_value")
        )
        _ = success(result)
        rendered <- read(root, "data/result.json")
        _ = assertJson(rendered, "40")
        rejected <- runner.run(
          root,
          command ::: List("--main", "Common/Util::private_value")
        )
        _ = failure(rejected)
        _ = assert(
          rejected.stderr.contains("is not exported by common@1.0.0"),
          rejected.stderr
        )
      } yield ()
    }
  }
}
