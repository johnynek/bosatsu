package dev.bosatsu.matchless

import cats.effect.unsafe.implicits.global
import dev.bosatsu.{EdnInterop, Externals, Json, PathModule, Predef}
import dev.bosatsu.tool.Output
import java.nio.file.{Files, Path, Paths}

/** Run the release jar as an external producer. Only the test classpath
  * contains the reference reader. Its input is the exact file we publish.
  */
object MatchlessConformance extends munit.Assertions {
  final case class Corpus(file: String, inputs: List[String], host: Externals)
  final case class Verified(program: BundleReader.Program, counts: Json.JObject)

  val extraInputs: List[String] = List(
    "IO/Error", "Array", "Eval", "Lazy", "IO/Path", "Prog/Concurrent",
    "IO/Handle", "IO/Time", "IO/System", "IO/Process", "IO/Random", "IO/Terminal", "IO/File", "Bytes", "IO/Std"
  ).flatMap(name => List("--input", s"test_workspace/Bosatsu/$name.bosatsu"))

  val workspace = Corpus(
    "matchless-conformance.edn",
    List("--input_dir", "test_workspace") ::: extraInputs,
    Predef.evalExternals
  )
  val smoke = Corpus(
    "matchless-smoke.edn",
    List("--input", "cli/src/test/resources/matchless/Smoke.bosatsu"),
    Externals.empty
  )

  // A precomputed Test can agree with direct evaluation without exercising
  // the backend. The cursor code has its own loop, so look for a closure
  // created inside a loop in the jar's output.
  private def checkSmoke(result: Verified): Unit = {
    assertEquals(result.counts, Json.JObject(List("Conformance/Smoke" -> Json.JNumberStr("5"))))

    def createsClosure[A](effect: Expr[A]): Boolean =
      ExprTraversal.existsValue(effect, enterBodies = false) {
        case Lambda(_ :: _, _, _, _) => true
        case _                       => false
      }

    val codec = MatchlessEdn.exprCodec[Unit]
    val bodies = result.program.definitions.valuesIterator
    val found = bodies.foldLeft(Set.empty[String]) { (seen, body) =>
      ExprTraversal.foldNodes(MatchlessEdnLaws.read(codec.decode(body)), seen) {
        case (ops, WhileExpr(_, effect, _)) if createsClosure(effect) =>
          ops + "loop capture"
        case (ops, StringFind(_, _, _, _, _, _, _)) => ops + "str/find?"
        case (ops, StringNext(_, _, _, _, _))       => ops + "str/next?"
        case (ops, StringSlice(_, _, _))            => ops + "str/slice"
        case (ops, _)                               => ops
      }
    }
    val missing = Set("loop capture", "str/find?", "str/next?", "str/slice") -- found
    assert(missing.isEmpty, s"missing smoke probes: ${missing.toList.sorted.mkString(", ")}")
  }

  def verify(corpus: Corpus, text: String, direct: Output[Path]): Verified = {
    EdnInterop.checkOneForm(text)
    val program = BundleReader.link[Unit](MatchlessEdnLaws.parse(text), corpus.host)
    assertEquals(program.mains, Nil)
    assert(program.tests.nonEmpty, corpus.file)
    direct match {
      case Output.TestOutput(results, _, _) =>
        assertEquals(program.tests.size, results.size)
        assertEquals(program.tests.keySet, results.map(_._1).toSet)
        // Count the reference tree at the point of comparison. Calling
        // .value again on a mapped Eval can run a ProgTest a second time.
        val counts = results.sortBy(_._1).map { case (pn, result) =>
          val expected = result.getOrElse(fail(s"missing test in ${pn.asString}")).value
          assertEquals(expected.failureCount, 0, pn.asString)
          assertEquals(program.tests(pn).value, expected, pn.asString)
          pn.asString -> Json.JNumberStr(expected.assertions.toString)
        }
        val verified = Verified(program, Json.JObject(counts))
        if (corpus.file == smoke.file) checkSmoke(verified)
        verified
      case _ => fail("expected tool test output")
    }
  }

  private def generate(jar: Path, corpus: Corpus): (String, Json) = {
    val out = Files.createTempFile("matchless-", ".edn")
    try {
      val java = Paths.get(sys.props("java.home"), "bin", "java")
      val command = List(java.toString, "-jar", jar.toString, "tool", "transpile") :::
        corpus.inputs ::: List("matchless", "-o", out.toString)
      val status = new ProcessBuilder(command*).inheritIO().start().waitFor()
      assertEquals(status, 0, corpus.file)

      val text = Files.readString(out)
      val direct = PathModule.run("tool" :: "test" :: corpus.inputs)
        .fold(help => fail(help.toString), _.unsafeRunSync())
      (text, verify(corpus, text, direct).counts)
    } finally {
      Files.deleteIfExists(out): Unit
    }
  }

  def main(args: Array[String]): Unit = {
    require(args.length == 2, "expected compiler jar and output directory")
    val jar = Paths.get(args(0))
    val directory = Paths.get(args(1))
    val verified = List(smoke, workspace).map(c => c.file -> generate(jar, c))
    Files.createDirectories(directory)
    verified.foreach { case (file, (text, _)) =>
      Files.writeString(directory.resolve(file), text)
    }
    val counts = Json.JObject(verified.map { case (file, (_, expected)) => file -> expected })
    Files.writeString(directory.resolve("matchless-expected.json"), counts.toDoc.render(100) + "\n"): Unit
  }
}
