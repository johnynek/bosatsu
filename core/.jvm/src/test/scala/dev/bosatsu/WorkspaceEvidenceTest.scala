package dev.bosatsu

import java.nio.file.{Files, Path, Paths}
import munit.FunSuite
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters._

class WorkspaceEvidenceTest extends FunSuite {
  override val munitTimeout = 5.minutes

  // test_workspace has shapes no unit test has. This found a proof that
  // listed its witnesses in the order a definition declares its type
  // parameters, where the type lists them in order of appearance.
  test(
    "every package of test_workspace validates with its proofs at each stage"
  ) {
    val files: List[Path] = {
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
    assert(files.sizeIs > 50, files.size.toString)
    val sources = files.map(p => new String(Files.readAllBytes(p), "UTF-8"))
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
}
