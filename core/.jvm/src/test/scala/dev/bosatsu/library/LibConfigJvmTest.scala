package dev.bosatsu.library

import dev.bosatsu.{Json, PackageName}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

class LibConfigJvmTest extends munit.FunSuite {
  private def decodeConfig(jsonStr: String): LibConfig = {
    val json = Json.parserFile.parseAll(jsonStr) match {
      case Right(value) => value
      case Left(err)    => fail(s"failed to parse config json: $err")
    }

    Json.Reader[LibConfig].read(Json.Path.Root, json) match {
      case Right(value)         => value
      case Left((msg, got, jp)) =>
        fail(s"failed to decode config json: $msg, got=$got at $jp")
    }
  }

  private def packageName(str: String): PackageName =
    PackageName.parse(str).getOrElse(fail(s"invalid package name: $str"))

  test("core_alpha config exports only the retained public surface") {
    val path = Paths.get("test_workspace", "core_alpha_conf.json")
    val conf =
      decodeConfig(Files.readString(path, StandardCharsets.UTF_8))

    val expectedPackages = List(
      "Bosatsu/Array",
      "Bosatsu/Bytes",
      "Bosatsu/Char",
      "Bosatsu/Dict",
      "Bosatsu/Eval",
      "Bosatsu/IO/Error",
      "Bosatsu/IO/File",
      "Bosatsu/IO/Handle",
      "Bosatsu/IO/Path",
      "Bosatsu/IO/Process",
      "Bosatsu/IO/Random",
      "Bosatsu/IO/Std",
      "Bosatsu/IO/System",
      "Bosatsu/IO/Terminal",
      "Bosatsu/IO/Time",
      "Bosatsu/Json",
      "Bosatsu/Lazy",
      "Bosatsu/List",
      "Bosatsu/Num/Float64",
      "Bosatsu/Num/Int64",
      "Bosatsu/Option",
      "Bosatsu/Prog",
      "Bosatsu/Prog/Concurrent",
      "Bosatsu/Proto/Wire",
      "Bosatsu/Set"
    ).map(packageName)

    // Bosatsu/Json is command-known, Bosatsu/IO/Std is deliberate public
    // surface, and Bosatsu/Num/Nat disappears after the local Json refactor.
    val expectedExports =
      expectedPackages.map(LibConfig.PackageFilter.Name(_))
    val natPackage = packageName("Bosatsu/Num/Nat")

    assertEquals(conf.exportedPackages, expectedExports)
    assertEquals(conf.allPackages.map(_.asString), List(".*"))
    assert(!conf.exportedPackages.exists(_.accepts(natPackage)))

    val previousVersion =
      conf.previous
        .flatMap(_.version)
        .map(Version.fromProto)
        .getOrElse(fail("expected core_alpha to declare a previous version"))

    // Release PRs advance this config over time, so keep the regression on the
    // exported package surface while only requiring a valid adjacent version bump.
    assert(
      previousVersion.justBefore(conf.nextVersion),
      s"expected ${conf.nextVersion} to be an adjacent version after $previousVersion"
    )
  }
}
