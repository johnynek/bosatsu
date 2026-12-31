package dev.bosatsu

import cats.data.Validated
import dev.bosatsu.CompileOptions.{Mode, TypedPass}
import dev.bosatsu.IorMethods.IorExtension
import java.nio.file.{Files, Path, Paths}
import munit.FunSuite
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters._

class WorkspaceEvidenceTest extends FunSuite {
  override val munitTimeout = 5.minutes

  private lazy val files: List[Path] = {
    val walk = Files.walk(Paths.get("test_workspace"))
    try
      walk
        .iterator()
        .asScala
        .filter(_.toString.endsWith(".bosatsu"))
        .toList
        .sortBy(_.toString)
    finally walk.close()
  }

  private lazy val sources: List[String] =
    files.map(p => new String(Files.readAllBytes(p), "UTF-8"))

  // test_workspace has shapes no unit test has. This found a proof that
  // listed its witnesses in the order a definition declares its type
  // parameters, where the type lists them in order of appearance.
  test(
    "every package of test_workspace validates with its proofs at each stage"
  ) {
    assert(files.sizeIs > 50, files.size.toString)
    Par.withEC {
      // every annotation has to carry its proof after inference, after loop
      // lowering, after normalization and in the optimized build, and no
      // proof is searched for
      TestUtils.testInferred(
        sources,
        "Bosatsu/Eval",
        (pm, _) => assert(pm.toMap.sizeIs > files.size)
      )
    }
  }

  // The recursion check accepts a `loop` by its own reading of the calls,
  // and two lowerings each with theirs have to make the loop. Here is every
  // `loop` people wrote for the libraries, in the code we run.
  test("no loop of test_workspace or Predef is left calling itself") {
    val parsed =
      sources.zipWithIndex.map { case (source, i) =>
        (i.toString, Parser.unsafeParse(Package.parser, source))
      }
    val withPredef = PackageMap.withPredefA("predef", parsed)
    // the build we run, and one where normalization has moved nothing since
    // the lowering
    val builds =
      List(
        CompileOptions.Default,
        CompileOptions.fromDisabledTypedPasses(
          Set(TypedPass.Normalize, TypedPass.DiscardUnused),
          Mode.Emit
        )
      )
    Par.withEC {
      builds.foreach { options =>
        val pm =
          PackageMap
            .resolveThenInfer(withPredef, Nil, options)
            .strictToValidated match {
            case Validated.Valid(pm)     => pm
            case Validated.Invalid(errs) => fail(errs.toString)
          }
        val report = LoopLoweringEvidence.report(pm)
        val clue = s"$options: $report"
        assertEquals(report.notLoops, Nil, clue)
        // as many as the sources have: none was missed
        assert(report.loops >= 80, clue)
        // no name is both a `loop` and a `recur` in one let, so the check
        // by name is exact here
        assertEquals(report.shared, 0, clue)
      }
    }
  }
}
