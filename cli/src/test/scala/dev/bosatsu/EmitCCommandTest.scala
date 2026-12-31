package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.effect.IO
import cats.syntax.all._
import dev.bosatsu.hashing.Algo
import dev.bosatsu.library.{LibraryInspectionFixtures, Version}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.nio.file.attribute.FileTime

class EmitCCommandTest extends FileCommandFixtures {
  private val helper =
    """package Demo/Helper
      |export answer
      |answer = 7
      |checks = Assertion(False, "dependency assertion")
      |""".stripMargin
  private val suite =
    """package Demo/Suite
      |from Demo/Helper import answer
      |def private_check(x): x matches 7
      |checks = Assertion(private_check(answer), "root assertion")
      |""".stripMargin
  private val other =
    "package Demo/Other\nchecks = Assertion(True, \"another root\")\n"
  private val noTests = "package Demo/NoTests\nexport value\nvalue = 1\n"
  private val native =
    """package Demo/Native
      |export active, dormant
      |external def active(x: Int) -> Int
      |external def dormant(x: Int) -> Int
      |""".stripMargin
  private val nativeSuite =
    """package Demo/Foreign
      |from Demo/Native import active
      |checks = Assertion(active(9) matches 9, "native binding")
      |""".stripMargin
  private val nativeHeader = "bosatsu_ext_Demo_l_Native.h"
  private val progHeader = "bosatsu_ext_Bosatsu_l_Prog.h"
  private val progApi =
    """package Bosatsu/Prog
      |export Prog, Main(), pure
      |external type Prog[err: +*, res: +*]
      |external def pure[err, res](value: res) -> Prog[err, res]
      |struct Main(run: List[String] -> forall err. Prog[err, Int])
      |""".stripMargin
  private val programNative =
    """package Demo/Native
      |export active
      |external def active(x: Int) -> Int
      |""".stripMargin
  private val programMain =
    """package Demo/Program
      |from Bosatsu/Prog import Main, Prog, pure
      |from Demo/Native import active
      |export main, marker
      |exposes Bosatsu/Prog
      |def run(args: List[String]) -> forall err. Prog[err, Int]:
      |  _ = args
      |  pure(active(7))
      |main = Main(run)
      |marker = 1
      |""".stripMargin
  private val mixedProgApi =
    """package Bosatsu/Prog
      |export Prog, Main(), pure
      |external type Prog[err: +*, res: +*]
      |external def pure[err, res](value: res) -> Prog[err, res]
      |struct Main(run: List[String] -> forall err. Prog[err, Int])
      |""".stripMargin
  private val importedProgApi =
    """package Bosatsu/Prog
      |export Prog, Main(), ProgTest(), pure
      |external type Prog[err: +*, res: +*]
      |external def pure[err, res](value: res) -> Prog[err, res]
      |struct Main(run: List[String] -> forall err. Prog[err, Int])
      |struct ProgTest(check: List[String] -> forall err. Prog[err, Test])
      |""".stripMargin
  private val importedProgramMain =
    """package Client/Program
      |from Bosatsu/Prog import Main, Prog, pure
      |from Demo/Native import active
      |from Shared/Api import pick
      |export main
      |exposes Bosatsu/Prog
      |def run(args: List[String]) -> forall err. Prog[err, Int]:
      |  _ = args
      |  pure(active(pick(1)))
      |main = Main(run)
      |""".stripMargin
  private val mixedFakeInt64 =
    "package Fake/Num/Int64\nexport int_low_bits_to_Int64\n" +
      "external def int_low_bits_to_Int64(x: Int) -> Int\n"
  private val mixedFakeReserved =
    "package Fake/Reserved\nexport value\nvalue = 1\n"
  private val importedProgProvider = "/* imported prog provider */\n"
  private val importedAppProvider = "/* imported app provider */\n"
  private val mixedProgramMain =
    """package Demo/MixedProgram
      |from Bosatsu/Prog import Main, Prog, pure
      |export main
      |exposes Bosatsu/Prog
      |def run(args: List[String]) -> forall err. Prog[err, Int]:
      |  _ = args
      |  pure(7)
      |main = Main(run)
      |""".stripMargin
  private val mixedSuite =
    """package Demo/MixedSuite
      |checks = Assertion(True, "mixed scoped test")
      |""".stripMargin

  private def scope(kind: String, packageName: String): Json = Json.JObject(
    List(
      "kind" -> Json.JString(kind),
      "package" -> Json.JString(packageName)
    )
  )

  private def localScopeMap(
      members: List[String],
      dependencies: List[(String, String)]
  ): String = {
    val dependencyJson = dependencies.map { case (from, packageName) =>
      Json.JObject(
        List(
          "from" -> scope("member", from),
          "package" -> Json.JString(packageName),
          "to" -> scope("member", packageName)
        )
      )
    }
    val bindingJson = dependencies.map { case (from, packageName) =>
      Json.JObject(
        List(
          "referrer" -> scope("member", from),
          "package" -> Json.JString(packageName),
          "provider" -> scope("member", packageName)
        )
      )
    }
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "members" -> Json.JArray(members.map(Json.JString(_)).toVector),
          "dependencies" -> Json.JArray(dependencyJson.toVector),
          "imports" -> Json.JArray(Vector.empty),
          "bindings" -> Json.JArray(bindingJson.toVector)
        )
      )
      .render
  }

  private def emptyDependencyContext: String = Json
    .JObject(
      List(
        "schema_version" -> Json.JNumberStr("1"),
        "libraries" -> Json.JArray(Vector.empty)
      )
    )
    .render

  private def emptyToolchain: String = toolchainWithSources(Nil)

  /** A toolchain manifest listing each (package, source text) pair as a
    * supported core source replacement, or none when `sources` is empty.
    */
  private def toolchainWithSources(sources: List[(String, String)]): String = {
    val digest = Algo.hashBytes[Algo.Sha256](Array.emptyByteArray).hex
    val coreSources =
      if (sources.isEmpty) Json.JNull
      else
        Json.JObject(sources.map { case (pack, text) =>
          pack -> Json.JString(
            Algo
              .hashBytes[Algo.Sha256](text.getBytes(StandardCharsets.UTF_8))
              .hex
          )
        })
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "compiler" -> Json.JObject(
            List(
              "uri" -> Json.JString("unused"),
              "sha256" -> Json.JString(digest)
            )
          ),
          "core" -> Json.JObject(
            List(
              "library_name" -> Json.JString("bosatsu"),
              "version" -> Json.JString("1.2.3"),
              "uri" -> Json.JString("unused"),
              "sha256" -> Json.JString(digest)
            )
          ),
          "c_runtime" -> Json.JObject(
            List(
              "uri" -> Json.JString("unused"),
              "sha256" -> Json.JString(digest)
            )
          ),
          "core_sources" -> coreSources
        )
      )
      .render
  }

  private def mixedManifest(
      root: Path,
      includeNativeProvider: Boolean
  ): IO[Unit] =
    mixedManifestWithSymbol(root, "mixed_pure", includeNativeProvider)

  private def mixedManifestWithSymbol(
      root: Path,
      cSymbol: String,
      includeNativeProvider: Boolean
  ): IO[Unit] = {
    val provider = "/* test provider */\n"
    val providerHash = Algo
      .hashBytes[Algo.Sha256](
        provider.getBytes(StandardCharsets.UTF_8)
      )
      .hex
    val owner = scope("member", "Bosatsu/Prog")
    val providerRecord = Json.JObject(
      List(
        "scope" -> owner,
        "package" -> Json.JString("Bosatsu/Prog"),
        "implementation" -> Json.JString("native.c"),
        "sha256" -> Json.JString(providerHash),
        "header" -> Json.JString("prog_impl.h"),
        "symbols" -> Json.JArray(
          Vector(
            Json.JObject(
              List(
                "name" -> Json.JString("pure"),
                "c_symbol" -> Json.JString(cSymbol)
              )
            )
          )
        )
      )
    )
    val external = Json.JObject(
      List(
        "scope" -> owner,
        "package" -> Json.JString("Bosatsu/Prog"),
        "symbols" -> Json.JArray(Vector(Json.JString("pure")))
      )
    )
    val manifest = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("2"),
          "kind" -> Json.JString("mixed"),
          "packages" -> Json.JArray(
            Vector(Json.JString("program.pkg"), Json.JString("suite.pkg"))
          ),
          "scope_maps" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "bundle" -> Json.JString("program.pkg"),
                  "scope_map" -> Json.JString("program.scope.json"),
                  "direct_interfaces" -> Json.JArray(Vector.empty)
                )
              ),
              Json.JObject(
                List(
                  "bundle" -> Json.JString("suite.pkg"),
                  "scope_map" -> Json.JString("suite.scope.json"),
                  "direct_interfaces" -> Json.JArray(Vector.empty)
                )
              )
            )
          ),
          "dependency_context" -> Json.JString("dependencies.json"),
          "toolchain_manifest" -> Json.JString("toolchain.json"),
          "externals" -> Json.JArray(Vector(external)),
          "native_providers" -> Json.JArray(
            if (includeNativeProvider) Vector(providerRecord) else Vector.empty
          )
        )
      )
      .render

    write(root, "native.c", provider) *>
      write(root, "dependencies.json", emptyDependencyContext) *>
      write(root, "toolchain.json", emptyToolchain) *>
      write(root, "runtime.json", manifest)
  }

  private def mixedGraph(root: Path, runner: FileCommandRunner): IO[Unit] = {
    val programScope = localScopeMap(
      List("Bosatsu/Prog", "Demo/MixedProgram"),
      List("Demo/MixedProgram" -> "Bosatsu/Prog")
    )
    for {
      _ <- write(root, "MixedProg.bosatsu", mixedProgApi)
      _ <- write(root, "MixedProgram.bosatsu", mixedProgramMain)
      _ <- write(root, "MixedSuite.bosatsu", mixedSuite)
      _ <- write(root, "program.scope.json", programScope)
      _ <- write(
        root,
        "suite.scope.json",
        localScopeMap(List("Demo/MixedSuite"), Nil)
      )
      _ <- mixedManifest(root, includeNativeProvider = true)
      program <- runner.run(
        root,
        List(
          "compile-packages",
          "--src",
          "MixedProg.bosatsu",
          "--src",
          "MixedProgram.bosatsu",
          "--packages-out",
          "program.pkg",
          "--sig-out",
          "program.sig",
          "--scope-map",
          "program.scope.json",
          "--dependency-context",
          "dependencies.json",
          "--toolchain-manifest",
          "toolchain.json"
        )
      )
      _ = success(program)
      suite <- runner.run(
        root,
        List(
          "compile-packages",
          "--src",
          "MixedSuite.bosatsu",
          "--packages-out",
          "suite.pkg",
          "--sig-out",
          "suite.sig",
          "--scope-map",
          "suite.scope.json",
          "--dependency-context",
          "dependencies.json",
          "--toolchain-manifest",
          "toolchain.json"
        )
      )
      _ = success(suite)
    } yield ()
  }

  private def libraryScope(name: String, version: String): Json = Json.JObject(
    List(
      "kind" -> Json.JString("library"),
      "identity" -> Json.JObject(
        List(
          "name" -> Json.JString(name),
          "version" -> Json.JString(version)
        )
      )
    )
  )

  private def mixedLibraryHashes(bytes: Array[Byte]): List[String] = List(
    s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
    s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
  )

  private def inspectMixedShared(
      root: Path,
      runner: FileCommandRunner,
      version: String,
      prefix: String
  ): IO[Unit] = {
    val fixture =
      Paths.get(s"test_workspace/inspect_library/shared-v$version.bosatsu_lib")
    for {
      artifact <- IO.blocking(Files.readAllBytes(fixture))
      _ <- IO.blocking(Files.write(root.resolve(s"$prefix.lib"), artifact))
      _ <- write(root, "inspect-dependencies.json", emptyDependencyContext)
      hashes = mixedLibraryHashes(artifact)
      args = List(
        "inspect-library",
        "--input",
        s"$prefix.lib",
        "--expected-name",
        "shared",
        "--expected-version",
        version,
        "--dependency-context",
        "inspect-dependencies.json",
        "--sig-out",
        s"$prefix.sig",
        "--exposures-out",
        s"$prefix-index.json"
      ) ::: hashes.flatMap(hash => List("--expected-hash", hash))
      result <- runner.run(root, args)
      _ = success(result)
    } yield ()
  }

  private def importedScopeMap(reverse: Boolean): String = {
    val one = PackageName.parts("Client/One")
    val two = PackageName.parts("Client/Two")
    val program = PackageName.parts("Client/Program")
    val prog = PackageName.parts("Bosatsu/Prog")
    val native = PackageName.parts("Demo/Native")
    val api = PackageName.parts("Shared/Api")
    val selections = List(one -> "1.0.0", two -> "2.0.0", program -> "1.0.0")
    def dependency(member: PackageName, version: String): Json = Json.JObject(
      List(
        "from" -> scope("member", member.asString),
        "package" -> Json.JString(api.asString),
        "to" -> libraryScope("shared", version)
      )
    )
    val localDependencyPairs = List(
      one -> native,
      program -> prog,
      program -> native
    )
    val localDependencies = localDependencyPairs.map {
      case (member, packageName) =>
        Json.JObject(
          List(
            "from" -> scope("member", member.asString),
            "package" -> Json.JString(packageName.asString),
            "to" -> scope("member", packageName.asString)
          )
        )
    }
    val localBindings = localDependencyPairs.map { case (member, packageName) =>
      Json.JObject(
        List(
          "referrer" -> scope("member", member.asString),
          "package" -> Json.JString(packageName.asString),
          "provider" -> scope("member", packageName.asString)
        )
      )
    }
    def imported(version: String, prefix: String): Json = Json.JObject(
      List(
        "identity" -> Json.JObject(
          List(
            "name" -> Json.JString("shared"),
            "version" -> Json.JString(version)
          )
        ),
        "signature_path" -> Json.JString(s"$prefix.sig"),
        "exposures_path" -> Json.JString(s"$prefix-index.json")
      )
    )
    def binding(member: PackageName, version: String, prefix: String): Json =
      Json.JObject(
        List(
          "referrer" -> scope("member", member.asString),
          "package" -> Json.JString(api.asString),
          "provider" -> libraryScope("shared", version),
          "interface_path" -> Json.JString(s"$prefix.sig")
        )
      )
    val orderedSelections = if (reverse) selections.reverse else selections
    val importedDependencies = orderedSelections.map { case (member, version) =>
      dependency(member, version)
    }
    val importedVersions = orderedSelections.map(_._2).distinct
    val imports = importedVersions.map { version =>
      imported(version, if (version == "1.0.0") "shared-v1" else "shared-v2")
    }
    val bindings = orderedSelections.map { case (member, version) =>
      binding(
        member,
        version,
        if (version == "1.0.0") "shared-v1" else "shared-v2"
      )
    }
    val dependencies =
      importedDependencies ::: (if (reverse) localDependencies.reverse
                                else localDependencies)
    val members = List(
      one,
      two,
      program,
      prog,
      native,
      PackageName.parts("Fake/Num/Int64")
    )
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "members" -> Json.JArray(
            (if (reverse) members.reverse else members)
              .map(member => Json.JString(member.asString))
              .toVector
          ),
          "dependencies" -> Json.JArray(dependencies.toVector),
          "imports" -> Json.JArray(imports.toVector),
          "bindings" -> Json.JArray((bindings ::: localBindings).toVector)
        )
      )
      .render
  }

  private def importedDependencyContext(
      root: Path,
      reverse: Boolean
  ): IO[String] =
    IO.blocking {
      val records = List("1.0.0" -> "shared-v1", "2.0.0" -> "shared-v2").map {
        case (version, prefix) =>
          val artifact = Files.readAllBytes(root.resolve(s"$prefix.lib"))
          Json.JObject(
            List(
              "name" -> Json.JString("shared"),
              "version" -> Json.JString(version),
              "path" -> Json.JString(s"$prefix.lib"),
              "hashes" -> Json.JArray(
                mixedLibraryHashes(artifact).map(Json.JString(_)).toVector
              )
            )
          )
      }
      val ordered = if (reverse) records.reverse else records
      Json
        .JObject(
          List(
            "schema_version" -> Json.JNumberStr("1"),
            "libraries" -> Json.JArray(ordered.toVector)
          )
        )
        .render
    }

  private def importedMixedManifest(reverse: Boolean): String =
    importedMixedManifest(reverse, includeDemoNativeProvider = true)

  private def importedMixedManifest(
      reverse: Boolean,
      includeDemoNativeProvider: Boolean
  ): String = {
    val packages = List("scoped.pkg", "other.pkg")
    val associations = List(
      Json.JObject(
        List(
          "bundle" -> Json.JString("scoped.pkg"),
          "scope_map" -> Json.JString("imported.scope.json"),
          "direct_interfaces" -> Json.JArray(
            Vector(
              Json.JString("shared-v1.sig"),
              Json.JString("shared-v2.sig")
            )
          )
        )
      ),
      Json.JObject(
        List(
          "bundle" -> Json.JString("other.pkg"),
          "scope_map" -> Json.JString("other.scope.json"),
          "direct_interfaces" -> Json.JArray(Vector.empty)
        )
      )
    )
    val progScope = scope("member", "Bosatsu/Prog")
    val nativeScope = scope("member", "Demo/Native")
    val providers = List(
      "Bosatsu/Prog" -> Json.JObject(
        List(
          "scope" -> progScope,
          "package" -> Json.JString("Bosatsu/Prog"),
          "implementation" -> Json.JString("native.c"),
          "sha256" -> Json.JString(
            Algo
              .hashBytes[Algo.Sha256](
                importedProgProvider.getBytes(StandardCharsets.UTF_8)
              )
              .hex
          ),
          "header" -> Json.JString("prog_impl.h"),
          "symbols" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "name" -> Json.JString("pure"),
                  "c_symbol" -> Json.JString("mixed_pure")
                )
              )
            )
          )
        )
      ),
      "Demo/Native" -> Json.JObject(
        List(
          "scope" -> nativeScope,
          "package" -> Json.JString("Demo/Native"),
          "implementation" -> Json.JString("native-app.c"),
          "sha256" -> Json.JString(
            Algo
              .hashBytes[Algo.Sha256](
                importedAppProvider.getBytes(StandardCharsets.UTF_8)
              )
              .hex
          ),
          "header" -> Json.JString("native_impl.h"),
          "symbols" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "name" -> Json.JString("active"),
                  "c_symbol" -> Json.JString("imported_active")
                )
              ),
              Json.JObject(
                List(
                  "name" -> Json.JString("test_active"),
                  "c_symbol" -> Json.JString("imported_test_active")
                )
              )
            )
          )
        )
      )
    )
    val externals = List(
      Json.JObject(
        List(
          "scope" -> progScope,
          "package" -> Json.JString("Bosatsu/Prog"),
          "symbols" -> Json.JArray(Vector(Json.JString("pure")))
        )
      ),
      Json.JObject(
        List(
          "scope" -> nativeScope,
          "package" -> Json.JString("Demo/Native"),
          "symbols" -> Json.JArray(
            Vector(
              Json.JString("active"),
              Json.JString("test_active")
            )
          )
        )
      )
    )
    val orderedProviders = if (reverse) providers.reverse else providers
    val selectedProviders = orderedProviders
      .filter { case (name, _) =>
        includeDemoNativeProvider || name != "Demo/Native"
      }
      .map(_._2)
    val orderedExternals = if (reverse) externals.reverse else externals
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("2"),
          "kind" -> Json.JString("mixed"),
          "packages" -> Json.JArray(
            (if (reverse) packages.reverse else packages)
              .map(Json.JString(_))
              .toVector
          ),
          "scope_maps" -> Json.JArray(
            (if (reverse) associations.reverse else associations).toVector
          ),
          "dependency_context" -> Json.JString("dependencies.json"),
          "toolchain_manifest" -> Json.JString("toolchain.json"),
          "externals" -> Json.JArray(orderedExternals.toVector),
          "native_providers" -> Json.JArray(selectedProviders.toVector)
        )
      )
      .render
  }

  private def importedMixedGraph(
      root: Path,
      runner: FileCommandRunner
  ): IO[Unit] =
    importedMixedGraph(root, runner, importedProgApi, importedProgramMain)

  private def importedMixedGraph(
      root: Path,
      runner: FileCommandRunner,
      progApi: String,
      programMain: String
  ): IO[Unit] = {
    val one =
      "package Client/One\nfrom Shared/Api import pick\nfrom Demo/Native import test_active\n" +
        "checks = Assertion(test_active(pick(1)) matches 1, \"shared release one\")\n"
    val two =
      "package Client/Two\nfrom Shared/Api import pick\n" +
        "checks = Assertion(pick(True) matches 2, \"shared release two\")\n"
    val native =
      "package Demo/Native\nexport active, test_active\n" +
        "external def active(x: Int) -> Int\nexternal def test_active(x: Int) -> Int\n"
    val fakeInt64 = mixedFakeInt64
    val other =
      "package Demo/Unselected\nchecks = Assertion(True, \"unselected bundle test\")\n"
    for {
      _ <- inspectMixedShared(root, runner, "1.0.0", "shared-v1")
      _ <- inspectMixedShared(root, runner, "2.0.0", "shared-v2")
      dependencies <- importedDependencyContext(root, reverse = false)
      _ <- write(root, "dependencies.json", dependencies)
      _ <- write(root, "toolchain.json", emptyToolchain)
      _ <- write(root, "imported.scope.json", importedScopeMap(reverse = false))
      _ <- write(root, "native.c", importedProgProvider)
      _ <- write(root, "native-app.c", importedAppProvider)
      _ <- write(root, "Prog.bosatsu", progApi)
      _ <- write(root, "Program.bosatsu", programMain)
      _ <- write(root, "Native.bosatsu", native)
      _ <- write(root, "Client-One.bosatsu", one)
      _ <- write(root, "Client-Two.bosatsu", two)
      _ <- write(root, "Fake-Int64.bosatsu", fakeInt64)
      imported <- runner.run(
        root,
        List(
          "compile-packages",
          "--src",
          "Prog.bosatsu",
          "--src",
          "Program.bosatsu",
          "--src",
          "Native.bosatsu",
          "--src",
          "Client-One.bosatsu",
          "--src",
          "Client-Two.bosatsu",
          "--src",
          "Fake-Int64.bosatsu",
          "--direct-interface",
          "shared-v1.sig",
          "--direct-interface",
          "shared-v2.sig",
          "--scope-map",
          "imported.scope.json",
          "--dependency-context",
          "dependencies.json",
          "--toolchain-manifest",
          "toolchain.json",
          "--packages-out",
          "scoped.pkg",
          "--sig-out",
          "scoped.sig"
        )
      )
      _ = success(imported)
      _ <- write(root, "Other.bosatsu", other)
      _ <- write(
        root,
        "other.scope.json",
        localScopeMap(List("Demo/Unselected"), Nil)
      )
      unselected <- runner.run(
        root,
        List(
          "compile-packages",
          "--src",
          "Other.bosatsu",
          "--scope-map",
          "other.scope.json",
          "--dependency-context",
          "dependencies.json",
          "--toolchain-manifest",
          "toolchain.json",
          "--packages-out",
          "other.pkg",
          "--sig-out",
          "other.sig"
        )
      )
      _ = success(unselected)
      _ <- write(root, "runtime.json", importedMixedManifest(reverse = false))
    } yield ()
  }

  private def importedInvalidScopeMap: String = {
    val member = PackageName.parts("Client/Invalid")
    val prog = PackageName.parts("Bosatsu/Prog")
    val api = PackageName.parts("Shared/Api")
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "members" -> Json.JArray(
            Vector(Json.JString(prog.asString), Json.JString(member.asString))
          ),
          "dependencies" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "from" -> scope("member", member.asString),
                  "package" -> Json.JString(prog.asString),
                  "to" -> scope("member", prog.asString)
                )
              ),
              Json.JObject(
                List(
                  "from" -> scope("member", member.asString),
                  "package" -> Json.JString(api.asString),
                  "to" -> libraryScope("shared", "1.0.0")
                )
              )
            )
          ),
          "imports" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "identity" -> Json.JObject(
                    List(
                      "name" -> Json.JString("shared"),
                      "version" -> Json.JString("1.0.0")
                    )
                  ),
                  "signature_path" -> Json.JString("shared-v1.sig"),
                  "exposures_path" -> Json.JString("shared-v1-index.json")
                )
              )
            )
          ),
          "bindings" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "referrer" -> scope("member", member.asString),
                  "package" -> Json.JString(prog.asString),
                  "provider" -> scope("member", prog.asString)
                )
              ),
              Json.JObject(
                List(
                  "referrer" -> scope("member", member.asString),
                  "package" -> Json.JString(api.asString),
                  "provider" -> libraryScope("shared", "1.0.0"),
                  "interface_path" -> Json.JString("shared-v1.sig")
                )
              )
            )
          )
        )
      )
      .render
  }

  private def importedInvalidGraph(
      root: Path,
      runner: FileCommandRunner
  ): IO[Unit] = {
    val invalid =
      "package Client/Invalid\nfrom Bosatsu/Prog import ProgTest, pure\n" +
        "from Shared/Api import pick\nexport late\n" +
        "first = ProgTest(_ -> pure(Assertion(pick(1) matches 1, \"first\")))\n" +
        "late = Assertion(False, \"late\")\n"
    for {
      _ <- inspectMixedShared(root, runner, "1.0.0", "shared-v1")
      _ <- inspectMixedShared(root, runner, "2.0.0", "shared-v2")
      dependencies <- importedDependencyContext(root, reverse = false)
      _ <- write(root, "dependencies.json", dependencies)
      _ <- write(root, "toolchain.json", emptyToolchain)
      _ <- write(root, "native.c", importedProgProvider)
      _ <- write(root, "Prog.bosatsu", importedProgApi)
      _ <- write(root, "Invalid.bosatsu", invalid)
      _ <- write(root, "invalid.scope.json", importedInvalidScopeMap)
      compiled <- runner.run(
        root,
        List(
          "compile-packages",
          "--src",
          "Prog.bosatsu",
          "--src",
          "Invalid.bosatsu",
          "--direct-interface",
          "shared-v1.sig",
          "--scope-map",
          "invalid.scope.json",
          "--dependency-context",
          "dependencies.json",
          "--toolchain-manifest",
          "toolchain.json",
          "--packages-out",
          "invalid.pkg",
          "--sig-out",
          "invalid.sig"
        )
      )
      _ = success(compiled)
      _ <- write(root, "runtime.json", importedInvalidManifest)
    } yield ()
  }

  private def importedInvalidManifest: String = {
    val provider = Json.JObject(
      List(
        "scope" -> scope("member", "Bosatsu/Prog"),
        "package" -> Json.JString("Bosatsu/Prog"),
        "implementation" -> Json.JString("native.c"),
        "sha256" -> Json.JString(
          Algo
            .hashBytes[Algo.Sha256](
              importedProgProvider.getBytes(StandardCharsets.UTF_8)
            )
            .hex
        ),
        "header" -> Json.JString("prog_impl.h"),
        "symbols" -> Json.JArray(
          Vector(
            Json.JObject(
              List(
                "name" -> Json.JString("pure"),
                "c_symbol" -> Json.JString("mixed_pure")
              )
            )
          )
        )
      )
    )
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("2"),
          "kind" -> Json.JString("mixed"),
          "packages" -> Json.JArray(Vector(Json.JString("invalid.pkg"))),
          "scope_maps" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "bundle" -> Json.JString("invalid.pkg"),
                  "scope_map" -> Json.JString("invalid.scope.json"),
                  "direct_interfaces" -> Json.JArray(
                    Vector(Json.JString("shared-v1.sig"))
                  )
                )
              )
            )
          ),
          "dependency_context" -> Json.JString("dependencies.json"),
          "toolchain_manifest" -> Json.JString("toolchain.json"),
          "externals" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "scope" -> scope("member", "Bosatsu/Prog"),
                  "package" -> Json.JString("Bosatsu/Prog"),
                  "symbols" -> Json.JArray(Vector(Json.JString("pure")))
                )
              )
            )
          ),
          "native_providers" -> Json.JArray(Vector(provider))
        )
      )
      .render
  }

  private def compile(
      runner: FileCommandRunner,
      root: Path,
      output: String,
      srcs: List[(String, String)],
      deps: List[String]
  ): IO[Unit] =
    srcs.traverse_ { case (name, body) => write(root, name, body) } *>
      runner
        .run(
          root,
          List(
            "compile-packages",
            "--error-unused-interfaces",
            "--packages-out",
            output + ".pkg",
            "--sig-out",
            output + ".sig"
          ) :::
            srcs.flatMap { case (name, _) => List("--src", name) } :::
            deps.flatMap(name => List("--direct-interface", name + ".sig"))
        )
        .map(success)

  private def manifest(
      root: Path,
      files: List[String],
      bindings: List[(String, List[String])]
  ): IO[Unit] = {
    val external = bindings.map { case (pkg, names) =>
      Json.JObject(
        List(
          "package" -> Json.JString(pkg),
          "symbols" -> Json.JArray(names.map(Json.JString(_)).toVector)
        )
      )
    }
    write(
      root,
      "runtime.json",
      Json
        .JObject(
          List(
            "schema_version" -> Json.JNumberStr("1"),
            "kind" -> Json.JString("local"),
            "packages" -> Json.JArray(files.map(Json.JString(_)).toVector),
            "externals" -> Json.JArray(external.toVector)
          )
        )
        .render
    )
  }

  private def replaceBundleRequirements(
      root: Path,
      requirements: proto.BuildRequirements,
      bundleName: String
  ): IO[Unit] = IO.blocking {
    val path = root.resolve(bundleName)
    val bundle = proto.Packages.parseFrom(Files.readAllBytes(path))
    Files.write(
      path,
      bundle.copy(buildRequirements = Some(requirements)).toByteArray
    )
    ()
  }

  private def renameBundlePackage(
      root: Path,
      bundleName: String,
      from: String,
      to: String
  ): IO[Unit] = IO.blocking {
    val path = root.resolve(bundleName)
    val bundle = proto.Packages.parseFrom(Files.readAllBytes(path))
    val packages = bundle.packages.map { pack =>
      pack.withStrings(pack.strings.map(name => if (name == from) to else name))
    }
    val requirements = bundle.buildRequirements.map { value =>
      value.withStrings(
        value.strings.map(name => if (name == from) to else name)
      )
    }
    Files.write(
      path,
      bundle
        .copy(packages = packages, buildRequirements = requirements)
        .toByteArray
    )
    ()
  }

  private def renameScopePackage(
      root: Path,
      scopeMap: String,
      from: String,
      to: String
  ): IO[Unit] = IO.blocking {
    val path = root.resolve(scopeMap)
    val before = Files.readString(path, StandardCharsets.UTF_8)
    val after = before.replace(s"\"$from\"", s"\"$to\"")
    Files.write(path, after.getBytes(StandardCharsets.UTF_8))
    ()
  }

  private def addReservedPackageToSharedLibrary(
      root: Path,
      runner: FileCommandRunner
  ): IO[Unit] =
    for {
      _ <- compile(
        runner,
        root,
        "reserved",
        List("Reserved.bosatsu" -> mixedFakeReserved),
        Nil
      )
      _ <- IO.blocking {
        val libraryPath = root.resolve("shared-v1.lib")
        val library = proto.Library.parseFrom(Files.readAllBytes(libraryPath))
        val packageBundle = proto.Packages.parseFrom(
          Files.readAllBytes(root.resolve("reserved.pkg"))
        )
        val reserved = packageBundle.packages.head.withStrings(
          packageBundle.packages.head.strings.map {
            case "Fake/Reserved" => "Bosatsu/Illegal"
            case name            => name
          }
        )
        val corrupted =
          library.copy(internalPackages = library.internalPackages :+ reserved)
        Files.write(libraryPath, corrupted.toByteArray)
      }
      dependencies <- importedDependencyContext(root, reverse = false)
      _ <- write(root, "dependencies.json", dependencies)
    } yield ()

  private def bytes(root: Path, relative: String): IO[List[Byte]] = IO.blocking {
    Files.readAllBytes(root.resolve(relative)).toList
  }

  private def emit(
      runner: FileCommandRunner,
      root: Path,
      selected: String,
      output: String,
      headers: String*
  ): IO[FileCommandRunner.Result] =
    runner.run(
      root,
      List(
        "emit-c",
        "--runtime-manifest",
        "runtime.json",
        "--test-packages",
        selected,
        "--out",
        output
      ) ::: headers.toList.flatMap(p => List("--extern-header-out", p))
    )

  private def emitProgram(
      runner: FileCommandRunner,
      root: Path,
      selected: String,
      mainPackage: String,
      output: String,
      headers: String*
  ): IO[FileCommandRunner.Result] =
    runner.run(
      root,
      List(
        "emit-c",
        "--runtime-manifest",
        "runtime.json",
        "--main-packages",
        selected,
        "--main-package",
        mainPackage,
        "--out",
        output
      ) :::
        headers.toList.flatMap(p => List("--extern-header-out", p))
    )

  private def programGraph(root: Path, runner: FileCommandRunner): IO[Unit] =
    for {
      _ <- compile(runner, root, "prog", List("Prog.bosatsu" -> progApi), Nil)
      _ <- compile(
        runner,
        root,
        "native",
        List("ProgramNative.bosatsu" -> programNative),
        Nil
      )
      _ <- compile(
        runner,
        root,
        "program",
        List("Program.bosatsu" -> programMain),
        List("prog", "native")
      )
      _ <- manifest(
        root,
        List("program.pkg", "native.pkg", "prog.pkg"),
        List("Bosatsu/Prog" -> List("pure"), "Demo/Native" -> List("active"))
      )
    } yield ()

  private def simpleGraph(root: Path, runner: FileCommandRunner): IO[Unit] =
    for {
      _ <- compile(
        runner,
        root,
        "helper",
        List("Helper.bosatsu" -> helper),
        Nil
      )
      _ <- compile(
        runner,
        root,
        "suite",
        List(
          "Suite.bosatsu" -> suite,
          "Other.bosatsu" -> other,
          "NoTests.bosatsu" -> noTests
        ),
        List("helper")
      )
      _ <- manifest(root, List("suite.pkg", "helper.pkg"), Nil)
    } yield ()

  test(
    "emit only suites from the selected multi-package file and tree-shake dependency assertions"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        result <- emit(runner, root, "suite.pkg", "out/test.c")
        _ = success(result)
        _ = assertEquals(result.stdout, "")
        c <- read(root, "out/test.c")
        _ = assert(c.contains("int main("), c)
        _ = assert(c.contains("bsts_test_run("), c)
        _ = assert(c.contains("\"Demo/Other\""), c)
        _ = assert(c.indexOf("\"Demo/Suite\"") > c.indexOf("\"Demo/Other\""), c)
        _ = assert(
          !c.contains("dependency assertion") && !c.contains(
            "\"Demo/NoTests\""
          ),
          c
        )
        _ = assert(c.contains("root assertion"), c)

        // Switching the root changes discovery even with the same graph.
        second <- emit(runner, root, "helper.pkg", "out/helper.c")
        _ = success(second)
        changed <- read(root, "out/helper.c")
        _ = assert(changed.contains("dependency assertion"), changed)
        _ = assert(
          !changed.contains("root assertion") && !changed.contains(
            "\"Demo/Other\""
          ),
          changed
        )
      } yield ()
    }
  }

  test(
    "emit-c preserves output and recovers when whole-bundle requirements are malformed"
  ) {
    withRunner { (root, runner) =>
      val localRequirements = proto.BuildRequirements(
        scopedVersion = 1,
        members = List(
          proto.MemberBuildRequirements(memberName = 1),
          proto.MemberBuildRequirements(
            memberName = 2,
            bindings = List(
              proto.ScopedBindingRequirement(
                referrer =
                  Some(proto.BuildScope(proto.BuildScope.Value.Member(2))),
                packageName = 1,
                owner = Some(proto.BuildScope(proto.BuildScope.Value.Member(1)))
              )
            )
          )
        ),
        strings = List("Demo/Helper", "Demo/Suite")
      )
      val malformedRequirements = proto.BuildRequirements(scopedVersion = 2)
      for {
        _ <- compile(
          runner,
          root,
          "suite",
          List(
            "Helper.bosatsu" -> helper,
            "Suite.bosatsu" -> suite
          ),
          Nil
        )
        _ <- manifest(root, List("suite.pkg"), Nil)
        _ <- write(root, "output.c", "previous output")
        _ <- replaceBundleRequirements(root, malformedRequirements, "suite.pkg")
        rejected <- emit(runner, root, "suite.pkg", "output.c")
        _ = failure(rejected)
        _ = assert(
          rejected.stderr.contains(
            "unsupported scoped build requirements version 2"
          ),
          rejected.stderr
        )
        preserved <- read(root, "output.c")
        _ = assertEquals(preserved, "previous output")
        _ <- replaceBundleRequirements(root, localRequirements, "suite.pkg")
        retried <- emit(runner, root, "suite.pkg", "output.c")
        _ = success(retried)
        output <- read(root, "output.c")
        _ = assert(output.contains("root assertion"), output)
        _ = assertNotEquals(output, "previous output")
      } yield ()
    }
  }

  test(
    "emit a selected program main with deterministic C and declared native headers"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- programGraph(root, runner)
        first <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.c",
          progHeader,
          nativeHeader
        )
        _ = success(first)
        c <- read(root, "program.c")
        prog <- read(root, progHeader)
        native <- read(root, nativeHeader)
        _ = assert(c.contains("int main("), c)
        _ = assert(c.contains("bsts_Bosatsu_Prog_run_main"), c)
        _ = assert(c.contains("bsts_glob_Demo_l_Program_l_main"), c)
        _ = assert(
          c.contains("bosatsu_ext_Bosatsu_l_Prog.h") && c.contains(
            nativeHeader
          ),
          c
        )
        _ = assert(prog.contains("bsts_glob_Bosatsu_l_Prog_l_pure("), prog)
        _ = assert(native.contains("bsts_glob_Demo_l_Native_l_active("), native)
        again <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.c",
          progHeader,
          nativeHeader
        )
        _ = success(again)
        stable <- read(root, "program.c")
        _ = assertEquals(stable, c)
      } yield ()
    }
  }

  test("mixed program and test emission use the checked scoped backend") {
    withRunner { (root, runner) =>
      for {
        _ <- mixedGraph(root, runner)
        program <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          "mixed-program.c",
          "headers/prog_impl.h"
        )
        _ = success(program)
        c <- read(root, "mixed-program.c")
        header <- read(root, "headers/prog_impl.h")
        _ = assert(c.contains("int main("), c)
        _ = assert(c.contains("bsts_glob_Demo_l_MixedProgram_l_main"), c)
        _ = assert(c.contains("prog_impl.h") && c.contains("mixed_pure"), c)
        _ = assert(header.contains("mixed_pure("), header)
        suite <- emit(runner, root, "suite.pkg", "mixed-tests.c")
        _ = success(suite)
        tests <- read(root, "mixed-tests.c")
        _ = assert(tests.contains("mixed scoped test"), tests)
        _ = assert(!tests.contains("Demo/MixedProgram"), tests)
      } yield ()
    }
  }

  test(
    "forwarded mixed mains and private ProgTests resolve checked public exposures"
  ) {
    withRunner { (root, runner) =>
      val forwardedMain =
        "package Demo/ForwardedMain\n" +
          "from Demo/MixedProgram import main as original_main\n" +
          "export main\nexposes Bosatsu/Prog\nmain = original_main\n"
      val progTest =
        "package Demo/ProgTest\n" +
          "from Bosatsu/Prog import ProgTest, pure\n" +
          "export checks\nexposes Bosatsu/Prog\n" +
          "checks = ProgTest(_ -> pure(Assertion(True, \"forwarded ProgTest\")))\n"
      val forwardedProgTest =
        "package Demo/ForwardedProgTest\n" +
          "from Demo/ProgTest import checks as original_checks\n" +
          "export checks\nexposes Bosatsu/Prog\nchecks = original_checks\n"
      val programScopeMap = localScopeMap(
        List("Bosatsu/Prog", "Demo/MixedProgram", "Demo/ForwardedMain"),
        List(
          "Demo/MixedProgram" -> "Bosatsu/Prog",
          "Demo/ForwardedMain" -> "Demo/MixedProgram"
        )
      )
      val testScopeMap = localScopeMap(
        List("Bosatsu/Prog", "Demo/ProgTest", "Demo/ForwardedProgTest"),
        List(
          "Demo/ProgTest" -> "Bosatsu/Prog",
          "Demo/ForwardedProgTest" -> "Demo/ProgTest"
        )
      )
      for {
        _ <- mixedGraph(root, runner)
        _ <- write(root, "ProgWithTest.bosatsu", mixedProgApi)
        _ <- write(root, "ForwardedMain.bosatsu", forwardedMain)
        _ <- write(root, "ProgTest.bosatsu", progTest)
        _ <- write(root, "ForwardedProgTest.bosatsu", forwardedProgTest)
        _ <- write(root, "program.scope.json", programScopeMap)
        compiled <- runner.run(
          root,
          List(
            "compile-packages",
            "--src",
            "ProgWithTest.bosatsu",
            "--src",
            "MixedProgram.bosatsu",
            "--src",
            "ForwardedMain.bosatsu",
            "--packages-out",
            "program.pkg",
            "--sig-out",
            "program.sig",
            "--scope-map",
            "program.scope.json",
            "--dependency-context",
            "dependencies.json",
            "--toolchain-manifest",
            "toolchain.json"
          )
        )
        _ = success(compiled)
        program <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/ForwardedMain",
          "forwarded-main.c"
        )
        _ = success(program)
        _ <- write(root, "ProgWithTest.bosatsu", importedProgApi)
        _ <- write(root, "suite.scope.json", testScopeMap)
        compiledTests <- runner.run(
          root,
          List(
            "compile-packages",
            "--src",
            "ProgWithTest.bosatsu",
            "--src",
            "ProgTest.bosatsu",
            "--src",
            "ForwardedProgTest.bosatsu",
            "--packages-out",
            "suite.pkg",
            "--sig-out",
            "suite.sig",
            "--scope-map",
            "suite.scope.json",
            "--dependency-context",
            "dependencies.json",
            "--toolchain-manifest",
            "toolchain.json"
          )
        )
        _ = success(compiledTests)
        runtime <- read(root, "runtime.json")
        testRuntime = Json.parserFile.parseAll(runtime).toOption.get match {
          case obj: Json.JObject =>
            Json
              .JObject(obj.items.map {
                case ("packages", _) =>
                  "packages" -> Json.JArray(Vector(Json.JString("suite.pkg")))
                case ("scope_maps", _) =>
                  "scope_maps" -> Json.JArray(
                    Vector(
                      Json.JObject(
                        List(
                          "bundle" -> Json.JString("suite.pkg"),
                          "scope_map" -> Json.JString("suite.scope.json"),
                          "direct_interfaces" -> Json.JArray(Vector.empty)
                        )
                      )
                    )
                  )
                case entry => entry
              })
              .render
          case other =>
            fail(s"expected mixed runtime manifest object, found $other")
        }
        _ <- write(root, "runtime.json", testRuntime)
        tests <- emit(runner, root, "suite.pkg", "forwarded-tests.c")
        _ = success(tests)
        code <- read(root, "forwarded-tests.c")
        _ = assert(code.contains("forwarded ProgTest"), code)
      } yield ()
    }
  }

  test(
    "mixed native aliases cannot steal Predef, retained value, or generated C symbols"
  ) {
    withRunner { (root, runner) =>
      val predefSymbol = "bsts_glob_Bosatsu_l_Predef_l_popcount__Int"
      val programValueSymbol = "bsts_glob_Demo_l_MixedProgram_l_main"
      val testValueSymbol = "bsts_glob_Demo_l_MixedSuite_l_checks"
      val programOutput = "alias-check/program.c"
      val programHeader = "alias-check/program/prog_impl.h"
      val testsOutput = "alias-check/tests.c"
      val testsHeader = "alias-check/tests/prog_impl.h"

      def checkAlias(
          cSymbol: String,
          output: String,
          header: String,
          emitRequest: () => IO[FileCommandRunner.Result],
          expected: String
      ): IO[Unit] =
        for {
          _ <- mixedManifestWithSymbol(
            root,
            cSymbol,
            includeNativeProvider = true
          )
          beforeC <- bytes(root, output)
          beforeHeader <- bytes(root, header)
          rejected <- emitRequest()
          _ = failure(rejected)
          _ = assert(rejected.stderr.contains(expected), rejected.stderr)
          _ = assert(rejected.stderr.contains(cSymbol), rejected.stderr)
          afterC <- bytes(root, output)
          afterHeader <- bytes(root, header)
          _ = assertEquals(afterC, beforeC)
          _ = assertEquals(afterHeader, beforeHeader)
          _ <- mixedManifest(root, includeNativeProvider = true)
          recovered <- emitRequest()
          _ = success(recovered)
          recoveredC <- bytes(root, output)
          recoveredHeader <- bytes(root, header)
          _ = assertEquals(recoveredC, beforeC)
          _ = assertEquals(recoveredHeader, beforeHeader)
        } yield ()

      for {
        _ <- mixedGraph(root, runner)
        program <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          programOutput,
          programHeader
        )
        _ = success(program)
        programC <- read(root, programOutput)
        _ = assert(programC.contains(programValueSymbol), programC)
        _ <- emit(runner, root, "suite.pkg", testsOutput, testsHeader).map(
          success
        )
        testsC <- read(root, testsOutput)
        _ = assert(testsC.contains(testValueSymbol), testsC)
        _ <- checkAlias(
          predefSymbol,
          programOutput,
          programHeader,
          () =>
            emitProgram(
              runner,
              root,
              "program.pkg",
              "Demo/MixedProgram",
              programOutput,
              programHeader
            ),
          "already owned by"
        )
        _ <- checkAlias(
          programValueSymbol,
          programOutput,
          programHeader,
          () =>
            emitProgram(
              runner,
              root,
              "program.pkg",
              "Demo/MixedProgram",
              programOutput,
              programHeader
            ),
          "already owned by"
        )
        _ <- checkAlias(
          predefSymbol,
          testsOutput,
          testsHeader,
          () => emit(runner, root, "suite.pkg", testsOutput, testsHeader),
          "already owned by"
        )
        _ <- checkAlias(
          testValueSymbol,
          testsOutput,
          testsHeader,
          () => emit(runner, root, "suite.pkg", testsOutput, testsHeader),
          "already owned by"
        )
        // Each retained value also emits a static cache and an initializer;
        // both selectors emit main; and counter-named helpers share the
        // compiler-private prefix.
        _ <- List(
          "main",
          programValueSymbol.replace("bsts_glob_", "bsts_stat_"),
          programValueSymbol.replace("bsts_glob_", "bsts_init_"),
          "bsts_c_t_lifted0"
        ).traverse_ { symbol =>
          checkAlias(
            symbol,
            programOutput,
            programHeader,
            () =>
              emitProgram(
                runner,
                root,
                "program.pkg",
                "Demo/MixedProgram",
                programOutput,
                programHeader
              ),
            "already owned by"
          )
        }
        _ <- List("main", testValueSymbol.replace("bsts_glob_", "bsts_init_"))
          .traverse_ { symbol =>
            checkAlias(
              symbol,
              testsOutput,
              testsHeader,
              () => emit(runner, root, "suite.pkg", testsOutput, testsHeader),
              "already owned by"
            )
          }
        // A keyword cannot name the declared function, so the manifest reader
        // rejects it before emission.
        _ <- checkAlias(
          "int",
          programOutput,
          programHeader,
          () =>
            emitProgram(
              runner,
              root,
              "program.pkg",
              "Demo/MixedProgram",
              programOutput,
              programHeader
            ),
          "C keyword"
        )
        _ <- checkAlias(
          "_Bool",
          testsOutput,
          testsHeader,
          () => emit(runner, root, "suite.pkg", testsOutput, testsHeader),
          "C keyword"
        )
      } yield ()
    }
  }

  test(
    "mixed test emission preserves member bindings to incompatible imported releases"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- importedMixedGraph(root, runner)
        emitted <- emit(runner, root, "scoped.pkg", "imported-tests.c")
        _ = success(emitted)
        first <- read(root, "imported-tests.c")
        firstBytes <- bytes(root, "imported-tests.c")
        _ = assert(first.contains("shared release one"), first)
        _ = assert(first.contains("shared release two"), first)
        _ = assert(!first.contains("unselected bundle test"), first)
        program <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "imported-program.c",
          "headers/prog_impl.h",
          "headers/native_impl.h"
        )
        _ = success(program)
        programCode <- read(root, "imported-program.c")
        programBytes <- bytes(root, "imported-program.c")
        progHeader <- read(root, "headers/prog_impl.h")
        progHeaderBytes <- bytes(root, "headers/prog_impl.h")
        appHeader <- read(root, "headers/native_impl.h")
        nativeHeaderBytes <- bytes(root, "headers/native_impl.h")
        // The selected release's pick is the identity and inlines into main.
        _ = assert(
          programCode.contains(
            "mixed_pure(imported_active(bsts_integer_from_int(1)))"
          ),
          programCode
        )
        _ = assert(!programCode.contains("Shared_l_Api_l_pick"), programCode)
        _ = assert(
          programCode.contains("bsts_glob_Client_l_Program_l_main"),
          programCode
        )
        _ = assert(
          programCode.contains("prog_impl.h") && programCode.contains(
            "native_impl.h"
          ),
          programCode
        )
        _ = assert(progHeader.contains("mixed_pure("), progHeader)
        _ = assert(appHeader.contains("imported_active("), appHeader)

        libraryBefore <- bytes(root, "shared-v1.lib")
        libraryAlias <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "shared-v1.lib"
        )
        _ = failure(libraryAlias)
        _ = assert(
          libraryAlias.stderr.contains("also a runtime input"),
          libraryAlias.stderr
        )
        libraryAfter <- bytes(root, "shared-v1.lib")
        _ = assertEquals(libraryAfter, libraryBefore)
        signatureBefore <- bytes(root, "shared-v2.sig")
        signatureAlias <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "alias.c",
          "shared-v2.sig"
        )
        _ = failure(signatureAlias)
        _ = assert(
          signatureAlias.stderr.contains("also a runtime input"),
          signatureAlias.stderr
        )
        signatureAfter <- bytes(root, "shared-v2.sig")
        _ = assertEquals(signatureAfter, signatureBefore)

        dependencies <- importedDependencyContext(root, reverse = true)
        _ <- write(root, "dependencies.json", dependencies)
        _ <- write(
          root,
          "imported.scope.json",
          importedScopeMap(reverse = true)
        )
        _ <- write(root, "runtime.json", importedMixedManifest(reverse = true))
        reordered <- emit(
          runner,
          root,
          "scoped.pkg",
          "imported-tests-reordered.c"
        )
        _ = success(reordered)
        reorderedBytes <- bytes(root, "imported-tests-reordered.c")
        _ = assertEquals(reorderedBytes, firstBytes)
        reorderedProgram <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "imported-program-reordered.c",
          "headers/reordered/prog_impl.h",
          "headers/reordered/native_impl.h"
        )
        _ = success(reorderedProgram)
        reorderedProgramBytes <- bytes(root, "imported-program-reordered.c")
        reorderedProgHeader <- bytes(root, "headers/reordered/prog_impl.h")
        reorderedNativeHeader <- bytes(root, "headers/reordered/native_impl.h")
        _ = assertEquals(reorderedProgramBytes, programBytes)
        _ = assertEquals(reorderedProgHeader, progHeaderBytes)
        _ = assertEquals(reorderedNativeHeader, nativeHeaderBytes)
      } yield ()
    }
  }

  test(
    "mixed imported selections preserve outputs on missing bindings and stale requirements"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- importedMixedGraph(root, runner)
        _ <- write(root, "out/imported-tests.c", "previous tests")
        _ <- write(root, "out/imported-program.c", "previous program")
        _ <- write(
          root,
          "runtime.json",
          importedMixedManifest(
            reverse = false,
            includeDemoNativeProvider = false
          )
        )
        missing <- emit(runner, root, "scoped.pkg", "out/imported-tests.c")
        _ = failure(missing)
        _ = assert(
          missing.stderr.contains(
            "missing native binding for Demo/Native::test_active"
          ),
          missing.stderr
        )
        testsAfterMissing <- read(root, "out/imported-tests.c")
        _ = assertEquals(testsAfterMissing, "previous tests")

        _ <- write(root, "runtime.json", importedMixedManifest(reverse = false))
        originalBundle <- IO.blocking(
          Files.readAllBytes(root.resolve("scoped.pkg"))
        )
        requirements = proto.Packages
          .parseFrom(originalBundle)
          .getBuildRequirements
        memberIndex = requirements.members.indexWhere { member =>
          requirements.strings(member.memberName - 1) == "Client/One"
        }
        _ = assert(memberIndex >= 0, requirements.toString)
        interfaceIndex = requirements
          .members(memberIndex)
          .interfaces
          .head
          .interfaceBlake3 - 1
        staleRequirements = requirements.withStrings(
          requirements.strings.updated(interfaceIndex, "0" * 64)
        )
        _ <- replaceBundleRequirements(root, staleRequirements, "scoped.pkg")
        staleTests <- emit(runner, root, "scoped.pkg", "out/imported-tests.c")
        _ = failure(staleTests)
        _ = assert(
          staleTests.stderr.contains("stale public interface for Shared/Api"),
          staleTests.stderr
        )
        testsAfterStale <- read(root, "out/imported-tests.c")
        _ = assertEquals(testsAfterStale, "previous tests")
        staleProgram <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/imported-program.c"
        )
        _ = failure(staleProgram)
        _ = assert(
          staleProgram.stderr.contains("stale public interface for Shared/Api"),
          staleProgram.stderr
        )
        programAfterStale <- read(root, "out/imported-program.c")
        _ = assertEquals(programAfterStale, "previous program")

        _ <- IO.blocking(
          Files.write(root.resolve("scoped.pkg"), originalBundle)
        )
        retriedTests <- emit(runner, root, "scoped.pkg", "out/imported-tests.c")
        _ = success(retriedTests)
        retriedProgram <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/imported-program.c"
        )
        _ = success(retriedProgram)
      } yield ()
    }
  }

  test(
    "mixed imported Main and ProgTest layouts fail before publication and recover"
  ) {
    withRunner { (root, runner) =>
      val badMainApi = importedProgApi.replace(
        "struct Main(run: List[String] -> forall err. Prog[err, Int])",
        "struct Main(run: Int)"
      )
      val badMain =
        "package Client/Program\nfrom Bosatsu/Prog import Main\n" +
          "from Demo/Native import active\nfrom Shared/Api import pick\n" +
          "export main, marker\nexposes Bosatsu/Prog\nmain = Main(1)\nmarker = active(pick(1))\n"
      val badProgTestApi = importedProgApi.replace(
        "struct ProgTest(check: List[String] -> forall err. Prog[err, Test])",
        "struct ProgTest(check: Test)"
      )
      val badProgTestProgram = importedProgramMain
        .replace(
          "from Bosatsu/Prog import Main, Prog, pure",
          "from Bosatsu/Prog import Main, Prog, ProgTest, pure"
        )
        .replace(
          "main = Main(run)",
          "main = Main(run)\nchecks = ProgTest(Assertion(True, \"bad layout\"))"
        )
      for {
        _ <- importedMixedGraph(root, runner, badMainApi, badMain)
        _ <- write(root, "out/program.c", "previous main")
        badMainResult <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/program.c"
        )
        _ = failure(badMainResult)
        _ = assert(
          badMainResult.stderr.contains("incompatible Bosatsu/Prog::Main"),
          badMainResult.stderr
        )
        oldMain <- read(root, "out/program.c")
        _ = assertEquals(oldMain, "previous main")
        _ <- importedMixedGraph(root, runner)
        goodMain <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/program.c"
        )
        _ = success(goodMain)

        _ <- importedMixedGraph(
          root,
          runner,
          badProgTestApi,
          badProgTestProgram
        )
        _ <- write(root, "out/tests.c", "previous tests")
        badProgTest <- emit(runner, root, "scoped.pkg", "out/tests.c")
        _ = failure(badProgTest)
        _ = assert(
          badProgTest.stderr.contains("incompatible Bosatsu/Prog::ProgTest"),
          badProgTest.stderr
        )
        oldTests <- read(root, "out/tests.c")
        _ = assertEquals(oldTests, "previous tests")
        _ <- importedMixedGraph(root, runner)
        goodTests <- emit(runner, root, "scoped.pkg", "out/tests.c")
        _ = success(goodTests)
      } yield ()
    }
  }

  test("mixed imported test ordering is checked for selected private roots") {
    withRunner { (root, runner) =>
      val fixed =
        "package Client/Invalid\nfrom Bosatsu/Prog import ProgTest, pure\n" +
          "from Shared/Api import pick\nexport late\n" +
          "late = Assertion(True, \"late\")\n" +
          "first = ProgTest(_ -> pure(Assertion(pick(1) matches 1, \"first\")))\n"
      for {
        _ <- importedInvalidGraph(root, runner)
        _ <- write(root, "out/invalid-tests.c", "previous tests")
        invalid <- emit(runner, root, "invalid.pkg", "out/invalid-tests.c")
        _ = failure(invalid)
        _ = assert(
          invalid.stderr.contains("Client/Invalid") && invalid.stderr.contains(
            "first"
          ) &&
            invalid.stderr.contains("late"),
          invalid.stderr
        )
        old <- read(root, "out/invalid-tests.c")
        _ = assertEquals(old, "previous tests")
        _ <- write(root, "Invalid.bosatsu", fixed)
        corrected <- runner.run(
          root,
          List(
            "compile-packages",
            "--src",
            "Prog.bosatsu",
            "--src",
            "Invalid.bosatsu",
            "--direct-interface",
            "shared-v1.sig",
            "--scope-map",
            "invalid.scope.json",
            "--dependency-context",
            "dependencies.json",
            "--toolchain-manifest",
            "toolchain.json",
            "--packages-out",
            "invalid.pkg",
            "--sig-out",
            "invalid.sig"
          )
        )
        _ = success(corrected)
        retried <- emit(runner, root, "invalid.pkg", "out/invalid-tests.c")
        _ = success(retried)
        output <- read(root, "out/invalid-tests.c")
        _ = assert(output.contains("first") && !output.contains("late"), output)
      } yield ()
    }
  }

  test(
    "mixed imported Int64 and reserved library failures protect both emit selectors"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- importedMixedGraph(root, runner)
        originalBundle <- IO.blocking(
          Files.readAllBytes(root.resolve("scoped.pkg"))
        )
        originalScope <- IO.blocking(
          Files.readAllBytes(root.resolve("imported.scope.json"))
        )
        _ <- write(root, "out/tests.c", "previous tests")
        _ <- write(root, "out/program.c", "previous program")
        _ <- renameBundlePackage(
          root,
          "scoped.pkg",
          "Fake/Num/Int64",
          "Bosatsu/Num/Int64"
        )
        _ <- renameScopePackage(
          root,
          "imported.scope.json",
          "Fake/Num/Int64",
          "Bosatsu/Num/Int64"
        )
        badInt64Tests <- emit(runner, root, "scoped.pkg", "out/tests.c")
        _ = failure(badInt64Tests)
        _ = assert(
          badInt64Tests.stderr.contains("Bosatsu/Num/Int64"),
          badInt64Tests.stderr
        )
        badInt64Program <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/program.c"
        )
        _ = failure(badInt64Program)
        testsAfterInt64 <- read(root, "out/tests.c")
        programAfterInt64 <- read(root, "out/program.c")
        _ = assertEquals(testsAfterInt64, "previous tests")
        _ = assertEquals(programAfterInt64, "previous program")
        _ <- IO.blocking(
          Files.write(root.resolve("scoped.pkg"), originalBundle)
        )
        _ <- IO.blocking(
          Files.write(root.resolve("imported.scope.json"), originalScope)
        )

        libraryBytes <- IO.blocking(
          Files.readAllBytes(root.resolve("shared-v1.lib"))
        )
        _ <- addReservedPackageToSharedLibrary(root, runner)
        badReservedTests <- emit(runner, root, "scoped.pkg", "out/tests.c")
        _ = failure(badReservedTests)
        _ = assert(
          badReservedTests.stderr.contains("Bosatsu/Illegal"),
          badReservedTests.stderr
        )
        badReservedProgram <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/program.c"
        )
        _ = failure(badReservedProgram)
        testsAfterReserved <- read(root, "out/tests.c")
        programAfterReserved <- read(root, "out/program.c")
        _ = assertEquals(testsAfterReserved, "previous tests")
        _ = assertEquals(programAfterReserved, "previous program")
        _ <- IO.blocking(
          Files.write(root.resolve("shared-v1.lib"), libraryBytes)
        )
        dependencies <- importedDependencyContext(root, reverse = false)
        _ <- write(root, "dependencies.json", dependencies)
        retriedTests <- emit(runner, root, "scoped.pkg", "out/tests.c")
        _ = success(retriedTests)
        retriedProgram <- emitProgram(
          runner,
          root,
          "scoped.pkg",
          "Client/Program",
          "out/program.c"
        )
        _ = success(retriedProgram)
      } yield ()
    }
  }

  test(
    "mixed selectors stay within their selected bundle and recover after checked failures"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- mixedGraph(root, runner)
        wrongMainBundle <- emitProgram(
          runner,
          root,
          "suite.pkg",
          "Demo/MixedProgram",
          "program.c"
        )
        _ = failure(wrongMainBundle)
        _ = assert(
          wrongMainBundle.stderr.contains(
            "not a member of the selected program bundle"
          ),
          wrongMainBundle.stderr
        )
        emptyProgramTests <- emit(runner, root, "program.pkg", "tests.c")
        _ = failure(emptyProgramTests)
        _ = assert(
          emptyProgramTests.stderr.contains("no tests found in program.pkg"),
          emptyProgramTests.stderr
        )

        _ <- write(root, "out/program.c", "previous C")
        _ <- write(root, "headers/prog_impl.h", "previous header")
        _ <- mixedManifest(root, includeNativeProvider = false)
        missingNative <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          "out/program.c",
          "headers/prog_impl.h"
        )
        _ = failure(missingNative)
        _ = assert(
          missingNative.stderr.contains(
            "missing native binding for Bosatsu/Prog::pure"
          ),
          missingNative.stderr
        )
        preservedAfterNativeFailure <- read(root, "out/program.c")
        preservedHeaderAfterNativeFailure <- read(root, "headers/prog_impl.h")
        _ = assertEquals(preservedAfterNativeFailure, "previous C")
        _ = assertEquals(preservedHeaderAfterNativeFailure, "previous header")
        _ <- mixedManifest(root, includeNativeProvider = true)
        recoveredProgram <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          "out/program.c",
          "headers/prog_impl.h"
        )
        _ = success(recoveredProgram)
        emittedProgram <- read(root, "out/program.c")
        emittedHeader <- read(root, "headers/prog_impl.h")
        _ = assert(
          emittedProgram.contains("Demo_l_MixedProgram_l_main"),
          emittedProgram
        )
        _ = assert(emittedHeader.contains("mixed_pure("), emittedHeader)

        _ <- write(root, "out/tests.c", "previous tests")
        originalSuite <- bytes(root, "suite.pkg")
        suiteBundle = proto.Packages.parseFrom(originalSuite.toArray)
        suiteRequirements = suiteBundle.getBuildRequirements
        suiteMember = suiteRequirements.members.head
        staleSuiteRequirements = suiteRequirements.withStrings(
          suiteRequirements.strings
            .updated(suiteMember.memberName - 1, "Demo/StaleSuite")
        )
        _ <- replaceBundleRequirements(
          root,
          staleSuiteRequirements,
          "suite.pkg"
        )
        staleTests <- emit(runner, root, "suite.pkg", "out/tests.c")
        _ = failure(staleTests)
        _ = assert(
          staleTests.stderr.contains(
            "member requirements do not match packages in scoped bundle"
          ),
          staleTests.stderr
        )
        preservedTests <- read(root, "out/tests.c")
        _ = assertEquals(preservedTests, "previous tests")
        _ <- IO.blocking(
          Files.write(root.resolve("suite.pkg"), originalSuite.toArray)
        )
        recoveredTests <- emit(runner, root, "suite.pkg", "out/tests.c")
        _ = success(recoveredTests)
        emittedTests <- read(root, "out/tests.c")
        _ = assert(emittedTests.contains("mixed scoped test"), emittedTests)
      } yield ()
    }
  }

  test(
    "mixed CLI emission follows recorded owners across bundle order and rejects local cycles"
  ) {
    withRunner { (root, runner) =>
      val fixtureRoot = Paths.get("test_workspace/inspect_library")
      val fixtureContext =
        "test_workspace/inspect_library/mixed-scope-context.json"
      val fixtureLibraries = List(
        "common-v1.0.0.bosatsu_lib",
        "shared-v1.0.0.bosatsu_lib",
        "shared-v2.0.0.bosatsu_lib",
        "helper-v1.0.0.bosatsu_lib",
        "parent-v1.0.0.bosatsu_lib",
        "embedded-v1.0.0.bosatsu_lib"
      )

      def parsedLibraries(content: String): Vector[Json] =
        Json.parserFile.parseAll(content).toOption.get match {
          case obj: Json.JObject =>
            obj.getOrNull("libraries") match {
              case Json.JArray(entries) => entries
              case other                =>
                fail(s"expected mixed fixture libraries, found $other")
            }
          case other => fail(s"expected mixed fixture context, found $other")
        }

      def field(value: Json, name: String): Json = value match {
        case obj: Json.JObject => obj.getOrNull(name)
        case other => fail(s"expected JSON object for $name, found $other")
      }

      def string(value: Json, label: String): String = value match {
        case Json.JString(result) => result
        case other => fail(s"expected string for $label, found $other")
      }

      def scopeMap(
          members: List[String],
          dependencies: List[(String, String, Json)],
          imports: List[Json],
          bindings: List[(Json, String, Json, Option[String])]
      ): String = {
        val dependencyRows = dependencies.map {
          case (from, packageName, owner) =>
            Json.JObject(
              List(
                "from" -> scope("member", from),
                "package" -> Json.JString(packageName),
                "to" -> owner
              )
            )
        }
        val bindingRows = bindings.map {
          case (referrer, packageName, owner, interfacePath) =>
            Json.JObject(
              List(
                "referrer" -> referrer,
                "package" -> Json.JString(packageName),
                "provider" -> owner
              ) ::: interfacePath.toList.map(path =>
                "interface_path" -> Json.JString(path)
              )
            )
        }
        Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("1"),
              "members" -> Json.JArray(members.map(Json.JString(_)).toVector),
              "dependencies" -> Json.JArray(dependencyRows.toVector),
              "imports" -> Json.JArray(imports.toVector),
              "bindings" -> Json.JArray(bindingRows.toVector)
            )
          )
          .render
      }

      val commonMember = "Common/Util"
      val progMember = "Bosatsu/Prog"
      val mainMember = "Demo/A"
      val localCommonMember = "Common/Util"
      val commonLibrary = libraryScope("common", "1.0.0")
      val commonImport = Json.JObject(
        List(
          "identity" -> Json.JObject(
            List(
              "name" -> Json.JString("common"),
              "version" -> Json.JString("1.0.0")
            )
          ),
          "signature_path" -> Json.JString("common.sig"),
          "exposures_path" -> Json.JString("common-index.json")
        )
      )
      val progOwner = scope("member", progMember)
      val mainSource =
        "package Demo/A\nfrom Common/Util import common_value\n" +
          "from Bosatsu/Prog import Main, Prog, pure\n" +
          "export result, main\nexposes Bosatsu/Prog\nresult = common_value\n" +
          "def run(args: List[String]) -> forall err. Prog[err, Int]:\n" +
          "  _ = args\n  pure(result)\nmain = Main(run)\n"
      val localCommonSource =
        "package Common/Util\nfrom Demo/A import result\n" +
          "from Bosatsu/Prog import Prog, pure\n" +
          "export common_value, Box()\nstruct Box(value: Int)\n" +
          "common_value = 40\nprivate_value = result\n_ = pure(result)\n" +
          "checks = Assertion(private_value matches 40, \"recorded owner\")\n"

      def mainScope(owner: Json, importCommon: Boolean): String = scopeMap(
        List(progMember, mainMember),
        List(
          (mainMember, commonMember, owner),
          (mainMember, progMember, progOwner)
        ),
        if (importCommon) List(commonImport) else Nil,
        List(
          (
            scope("member", mainMember),
            commonMember,
            owner,
            if (importCommon) Some("common.sig") else Some("local-common.sig")
          ),
          (scope("member", mainMember), progMember, progOwner, None)
        )
      )

      val localCommonScope = scopeMap(
        List(localCommonMember),
        List(
          (localCommonMember, mainMember, scope("local-signature", mainMember)),
          (localCommonMember, progMember, scope("local-signature", progMember))
        ),
        Nil,
        List(
          (
            scope("member", localCommonMember),
            mainMember,
            scope("local-signature", mainMember),
            Some("a.sig")
          ),
          (
            scope("member", localCommonMember),
            progMember,
            scope("local-signature", progMember),
            Some("a.sig")
          ),
          (
            scope("local-signature", mainMember),
            progMember,
            scope("local-signature", progMember),
            Some("a.sig")
          )
        )
      )

      def mixedManifest(reverse: Boolean, cycle: Boolean): String = {
        val packages = List("a.pkg", "local-common.pkg")
        val associations = List(
          Json.JObject(
            List(
              "bundle" -> Json.JString("a.pkg"),
              "scope_map" -> Json.JString("a.scope.json"),
              "direct_interfaces" -> Json.JArray(
                Vector(
                  Json.JString(if (cycle) "local-common.sig" else "common.sig")
                )
              )
            )
          ),
          Json.JObject(
            List(
              "bundle" -> Json.JString("local-common.pkg"),
              "scope_map" -> Json.JString("local-common.scope.json"),
              "direct_interfaces" -> Json.JArray(Vector(Json.JString("a.sig")))
            )
          )
        )
        Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("2"),
              "kind" -> Json.JString("mixed"),
              "packages" -> Json.JArray(
                (if (reverse) packages.reverse else packages)
                  .map(Json.JString(_))
                  .toVector
              ),
              "scope_maps" -> Json.JArray(
                (if (reverse) associations.reverse else associations).toVector
              ),
              "dependency_context" -> Json.JString(fixtureContext),
              "toolchain_manifest" -> Json.JString("toolchain.json"),
              "externals" -> Json.JArray(
                Vector(
                  Json.JObject(
                    List(
                      "scope" -> progOwner,
                      "package" -> Json.JString(progMember),
                      "symbols" -> Json.JArray(Vector(Json.JString("pure")))
                    )
                  )
                )
              ),
              "native_providers" -> Json.JArray(
                Vector(
                  Json.JObject(
                    List(
                      "scope" -> progOwner,
                      "package" -> Json.JString(progMember),
                      "implementation" -> Json.JString("native.c"),
                      "sha256" -> Json.JString(
                        Algo
                          .hashBytes[Algo.Sha256](
                            importedProgProvider
                              .getBytes(StandardCharsets.UTF_8)
                          )
                          .hex
                      ),
                      "header" -> Json.JString("prog_impl.h"),
                      "symbols" -> Json.JArray(
                        Vector(
                          Json.JObject(
                            List(
                              "name" -> Json.JString("pure"),
                              "c_symbol" -> Json.JString("mixed_pure")
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )
          )
          .render
      }

      def compileMain(
          interfacePath: String,
          owner: Json,
          importCommon: Boolean
      ): IO[Unit] =
        write(root, "Prog.bosatsu", mixedProgApi) *>
          write(root, "A.bosatsu", mainSource) *>
          write(root, "a.scope.json", mainScope(owner, importCommon)) *>
          runner
            .run(
              root,
              List(
                "compile-packages",
                "--src",
                "Prog.bosatsu",
                "--src",
                "A.bosatsu",
                "--direct-interface",
                interfacePath,
                "--scope-map",
                "a.scope.json",
                "--dependency-context",
                fixtureContext,
                "--toolchain-manifest",
                "toolchain.json",
                "--packages-out",
                "a.pkg",
                "--sig-out",
                "a.sig"
              )
            )
            .map(success)

      for {
        _ <- IO.blocking {
          val destination = root.resolve("test_workspace/inspect_library")
          Files.createDirectories(destination)
          (fixtureLibraries :+ "mixed-scope-context.json").foreach { name =>
            Files.copy(
              fixtureRoot.resolve(name),
              destination.resolve(name),
              java.nio.file.StandardCopyOption.REPLACE_EXISTING
            )
          }
        }
        contextContent <- read(root, fixtureContext)
        contextObject = Json.parserFile
          .parseAll(contextContent)
          .toOption
          .get match {
          case obj: Json.JObject => obj
          case other             =>
            fail(s"expected mixed fixture context object, found $other")
        }
        libraryEntries = parsedLibraries(contextContent)
        commonEntry = libraryEntries
          .find(entry =>
            field(entry, "name") == Json.JString("common") &&
              field(entry, "version") == Json.JString("1.0.0")
          )
          .getOrElse(fail("missing pinned common fixture"))
        commonPath = string(field(commonEntry, "path"), "common path")
        commonHashes = field(commonEntry, "hashes") match {
          case Json.JArray(values) =>
            values.toList.map(string(_, "common hash"))
          case other => fail(s"expected common pin list, found $other")
        }
        commonDependencies = Json
          .JObject(contextObject.items.map {
            case ("libraries", _) =>
              "libraries" -> Json.JArray(
                libraryEntries.filterNot(_ == commonEntry)
              )
            case entry => entry
          })
          .render
        _ <- write(root, "common-dependencies.json", commonDependencies)
        inspected <- runner.run(
          root,
          List(
            "inspect-library",
            "--input",
            commonPath,
            "--expected-name",
            "common",
            "--expected-version",
            "1.0.0",
            "--dependency-context",
            "common-dependencies.json",
            "--sig-out",
            "common.sig",
            "--exposures-out",
            "common-index.json"
          ) ::: commonHashes.flatMap(hash => List("--expected-hash", hash))
        )
        _ = success(inspected)
        _ <- write(root, "toolchain.json", emptyToolchain)
        _ <- write(root, "native.c", importedProgProvider)
        _ <- write(root, "local-common.scope.json", localCommonScope)
        _ <- compileMain("common.sig", commonLibrary, importCommon = true)
        _ <- write(root, "Common-Util.bosatsu", localCommonSource)
        localCompiled <- runner.run(
          root,
          List(
            "compile-packages",
            "--src",
            "Common-Util.bosatsu",
            "--direct-interface",
            "a.sig",
            "--scope-map",
            "local-common.scope.json",
            "--dependency-context",
            fixtureContext,
            "--toolchain-manifest",
            "toolchain.json",
            "--packages-out",
            "local-common.pkg",
            "--sig-out",
            "local-common.sig"
          )
        )
        _ = success(localCompiled)
        _ <- write(
          root,
          "runtime.json",
          mixedManifest(reverse = false, cycle = false)
        )
        programForward <- emitProgram(
          runner,
          root,
          "a.pkg",
          mainMember,
          "main-forward.c",
          "headers/forward/prog_impl.h"
        )
        _ = success(programForward)
        programForwardBytes <- bytes(root, "main-forward.c")
        programForwardHeader <- bytes(root, "headers/forward/prog_impl.h")
        programForwardText <- read(root, "main-forward.c")
        _ = assert(
          programForwardText.contains("bsts_glob_Demo_l_A_l_main"),
          programForwardText
        )
        testsForward <- emit(
          runner,
          root,
          "local-common.pkg",
          "tests-forward.c"
        )
        _ = success(testsForward)
        testsForwardBytes <- bytes(root, "tests-forward.c")
        testsForwardText <- read(root, "tests-forward.c")
        _ = assert(
          testsForwardText.contains("recorded owner"),
          testsForwardText
        )

        _ <- write(
          root,
          "runtime.json",
          mixedManifest(reverse = true, cycle = false)
        )
        programReversed <- emitProgram(
          runner,
          root,
          "a.pkg",
          mainMember,
          "main-reversed.c",
          "headers/reversed/prog_impl.h"
        )
        _ = success(programReversed)
        programReversedBytes <- bytes(root, "main-reversed.c")
        programReversedHeader <- bytes(root, "headers/reversed/prog_impl.h")
        _ = assertEquals(programReversedBytes, programForwardBytes)
        _ = assertEquals(programReversedHeader, programForwardHeader)
        testsReversed <- emit(
          runner,
          root,
          "local-common.pkg",
          "tests-reversed.c"
        )
        _ = success(testsReversed)
        testsReversedBytes <- bytes(root, "tests-reversed.c")
        _ = assertEquals(testsReversedBytes, testsForwardBytes)

        _ <- compileMain(
          "local-common.sig",
          scope("local-signature", commonMember),
          importCommon = false
        )
        _ <- write(
          root,
          "runtime.json",
          mixedManifest(reverse = false, cycle = true)
        )
        rejectedCycle <- emitProgram(
          runner,
          root,
          "a.pkg",
          mainMember,
          "main-cycle.c"
        )
        _ = failure(rejectedCycle)
        _ = assert(
          rejectedCycle.stderr.contains(
            "circular local implementation dependencies"
          ) &&
            rejectedCycle.stderr.contains("a.pkg") && rejectedCycle.stderr
              .contains("local-common.pkg"),
          rejectedCycle.stderr
        )
        _ <- write(
          root,
          "runtime.json",
          mixedManifest(reverse = true, cycle = true)
        )
        rejectedReversedCycle <- emit(
          runner,
          root,
          "local-common.pkg",
          "tests-cycle.c"
        )
        _ = failure(rejectedReversedCycle)
        _ = assert(
          rejectedReversedCycle.stderr.contains(
            "circular local implementation dependencies"
          ),
          rejectedReversedCycle.stderr
        )
        _ <- compileMain("common.sig", commonLibrary, importCommon = true)
        _ <- write(
          root,
          "runtime.json",
          mixedManifest(reverse = false, cycle = false)
        )
        recovered <- emitProgram(
          runner,
          root,
          "a.pkg",
          mainMember,
          "main-recovered.c"
        )
        _ = success(recovered)
      } yield ()
    }
  }

  test("mixed command loading canonicalizes embedded library Predef") {
    withRunner { (root, runner) =>
      val fixtureRoot = Paths.get("test_workspace/inspect_library")
      val fixtureContext =
        "test_workspace/inspect_library/mixed-scope-context.json"
      val member = "Demo/EmbeddedClient"

      def parsedLibraries(content: String): Vector[Json] =
        Json.parserFile.parseAll(content).toOption.get match {
          case obj: Json.JObject =>
            obj.getOrNull("libraries") match {
              case Json.JArray(entries) => entries
              case other                =>
                fail(s"expected mixed fixture libraries, found $other")
            }
          case other => fail(s"expected mixed fixture context, found $other")
        }

      def field(value: Json, name: String): Json = value match {
        case obj: Json.JObject => obj.getOrNull(name)
        case other => fail(s"expected JSON object for $name, found $other")
      }

      def string(value: Json, label: String): String = value match {
        case Json.JString(result) => result
        case other => fail(s"expected string for $label, found $other")
      }

      for {
        _ <- IO.blocking {
          val destination = root.resolve("test_workspace/inspect_library")
          Files.createDirectories(destination)
          List("embedded-v1.0.0.bosatsu_lib", "mixed-scope-context.json")
            .foreach { name =>
              Files.copy(
                fixtureRoot.resolve(name),
                destination.resolve(name),
                java.nio.file.StandardCopyOption.REPLACE_EXISTING
              )
            }
        }
        contextContent <- read(root, fixtureContext)
        contextObject = Json.parserFile
          .parseAll(contextContent)
          .toOption
          .get match {
          case obj: Json.JObject => obj
          case other             =>
            fail(s"expected mixed fixture context object, found $other")
        }
        libraryEntries = parsedLibraries(contextContent)
        embeddedEntry = libraryEntries
          .find(entry =>
            field(entry, "name") == Json.JString("embedded") &&
              field(entry, "version") == Json.JString("1.0.0")
          )
          .getOrElse(fail("missing pinned embedded fixture"))
        embeddedPath = string(field(embeddedEntry, "path"), "embedded path")
        embeddedHashes = field(embeddedEntry, "hashes") match {
          case Json.JArray(values) =>
            values.toList.map(string(_, "embedded hash"))
          case other => fail(s"expected embedded pin list, found $other")
        }
        embeddedDependencies = Json
          .JObject(contextObject.items.map {
            case ("libraries", _) =>
              "libraries" -> Json.JArray(
                libraryEntries.filterNot(_ == embeddedEntry)
              )
            case entry => entry
          })
          .render
        _ <- write(root, "embedded-dependencies.json", embeddedDependencies)
        inspected <- runner.run(
          root,
          List(
            "inspect-library",
            "--input",
            embeddedPath,
            "--expected-name",
            "embedded",
            "--expected-version",
            "1.0.0",
            "--dependency-context",
            "embedded-dependencies.json",
            "--sig-out",
            "embedded.sig",
            "--exposures-out",
            "embedded-index.json"
          ) ::: embeddedHashes.flatMap(hash => List("--expected-hash", hash))
        )
        _ = success(inspected)
        _ <- write(root, "toolchain.json", emptyToolchain)
        _ <- write(
          root,
          "EmbeddedClient.bosatsu",
          s"package $member\nfrom Demo/Embedded import answer\n" +
            "checks = Assertion(answer matches 3, \"embedded Predef\")\n"
        )
        imported = libraryScope("embedded", "1.0.0")
        importedEntry = Json.JObject(
          List(
            "identity" -> Json.JObject(
              List(
                "name" -> Json.JString("embedded"),
                "version" -> Json.JString("1.0.0")
              )
            ),
            "signature_path" -> Json.JString("embedded.sig"),
            "exposures_path" -> Json.JString("embedded-index.json")
          )
        )
        scopeMap = Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("1"),
              "members" -> Json.JArray(Vector(Json.JString(member))),
              "dependencies" -> Json.JArray(
                Vector(
                  Json.JObject(
                    List(
                      "from" -> scope("member", member),
                      "package" -> Json.JString("Demo/Embedded"),
                      "to" -> imported
                    )
                  )
                )
              ),
              "imports" -> Json.JArray(Vector(importedEntry)),
              "bindings" -> Json.JArray(
                Vector(
                  Json.JObject(
                    List(
                      "referrer" -> scope("member", member),
                      "package" -> Json.JString("Demo/Embedded"),
                      "provider" -> imported,
                      "interface_path" -> Json.JString("embedded.sig")
                    )
                  )
                )
              )
            )
          )
          .render
        _ <- write(root, "embedded.scope.json", scopeMap)
        compiled <- runner.run(
          root,
          List(
            "compile-packages",
            "--src",
            "EmbeddedClient.bosatsu",
            "--direct-interface",
            "embedded.sig",
            "--scope-map",
            "embedded.scope.json",
            "--dependency-context",
            fixtureContext,
            "--toolchain-manifest",
            "toolchain.json",
            "--packages-out",
            "embedded-client.pkg",
            "--sig-out",
            "embedded-client.sig"
          )
        )
        _ = success(compiled)
        runtime = Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("2"),
              "kind" -> Json.JString("mixed"),
              "packages" -> Json.JArray(
                Vector(Json.JString("embedded-client.pkg"))
              ),
              "scope_maps" -> Json.JArray(
                Vector(
                  Json.JObject(
                    List(
                      "bundle" -> Json.JString("embedded-client.pkg"),
                      "scope_map" -> Json.JString("embedded.scope.json"),
                      "direct_interfaces" -> Json.JArray(
                        Vector(Json.JString("embedded.sig"))
                      )
                    )
                  )
                )
              ),
              "dependency_context" -> Json.JString(fixtureContext),
              "toolchain_manifest" -> Json.JString("toolchain.json"),
              "externals" -> Json.JArray(Vector.empty),
              "native_providers" -> Json.JArray(Vector.empty)
            )
          )
          .render
        _ <- write(root, "runtime.json", runtime)
        emitted <- emit(runner, root, "embedded-client.pkg", "embedded-tests.c")
        _ = success(emitted)
        tests <- read(root, "embedded-tests.c")
        _ = assert(tests.contains("embedded Predef"), tests)
      } yield ()
    }
  }

  test(
    "mixed program outputs cannot alias declared runtime inputs or filesystem aliases"
  ) {
    withRunner { (root, runner) =>
      val declaredInputs = List(
        "runtime.json",
        "program.pkg",
        "suite.pkg",
        "program.scope.json",
        "suite.scope.json",
        "dependencies.json",
        "toolchain.json",
        "native.c"
      )
      for {
        _ <- mixedGraph(root, runner)
        before <- declaredInputs.traverse(path => bytes(root, path))
        _ <- declaredInputs.zipWithIndex.traverse_ { case (path, index) =>
          for {
            result <- emitProgram(
              runner,
              root,
              "program.pkg",
              "Demo/MixedProgram",
              path,
              s"headers/unused-$index.h"
            )
            _ = failure(result)
            _ = assert(
              result.stderr.contains("also a runtime input"),
              result.stderr
            )
            after <- bytes(root, path)
            _ = assertEquals(after, before(index))
          } yield ()
        }
        headerAlias <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          "alias.c",
          "native.c"
        )
        _ = failure(headerAlias)
        _ = assert(
          headerAlias.stderr.contains("also a runtime input"),
          headerAlias.stderr
        )

        _ <- IO.blocking {
          Files.createSymbolicLink(
            root.resolve("provider-link.c"),
            Path.of("native.c")
          )
          Files.createLink(
            root.resolve("manifest-hardlink.json"),
            root.resolve("runtime.json")
          )
        }
        providerBefore <- bytes(root, "native.c")
        manifestBefore <- bytes(root, "runtime.json")
        symlinkAlias <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          "provider-link.c"
        )
        _ = failure(symlinkAlias)
        _ = assert(
          symlinkAlias.stderr.contains("runtime input"),
          symlinkAlias.stderr
        )
        hardlinkAlias <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/MixedProgram",
          "manifest-hardlink.json"
        )
        _ = failure(hardlinkAlias)
        _ = assert(
          hardlinkAlias.stderr.contains("runtime input"),
          hardlinkAlias.stderr
        )
        providerAfter <- bytes(root, "native.c")
        manifestAfter <- bytes(root, "runtime.json")
        _ = assertEquals(providerAfter, providerBefore)
        _ = assertEquals(manifestAfter, manifestBefore)
      } yield ()
    }
  }

  test(
    "program selectors must be complete and mutually exclusive before inputs are read"
  ) {
    val module = new MainModule(IOPlatformIO)
    val base = List(
      "tool",
      "emit-c",
      "--runtime-manifest",
      "missing-runtime.json",
      "--out",
      "program.c"
    )
    val selectors = List(
      List("--test-packages", "program.pkg"),
      List("--main-packages", "program.pkg"),
      List("--main-package", "Demo/Program")
    )
    // Check every subset and ordering at the parser boundary without running I/O.
    selectors.toSet.subsets().foreach { subset =>
      val valid =
        subset == Set(selectors.head) || subset == selectors.tail.toSet
      subset.toList.permutations.foreach { ordered =>
        val args = base ::: ordered.flatten
        assertEquals(module.run(args).isRight, valid, args.mkString(" "))
      }
    }
  }

  test("emit-c help describes the required alternative root selectors") {
    val help = new MainModule(IOPlatformIO)
      .run(List("tool", "emit-c", "--help"))
      .swap
      .toOption
      .getOrElse(fail("expected emit-c help"))
      .toString
    val usage = help.linesIterator.drop(1).takeWhile(_.nonEmpty).toList
    assertEquals(usage.length, 2, help)
    assert(usage.forall(_.contains("[--disable-int-loops]")), help)
    assert(usage.exists(_.contains("--test-packages <path> --out")), help)
    assert(
      usage.exists(
        _.contains("--main-packages <path> --main-package <packageName> --out")
      ),
      help
    )
  }

  test(
    "program selection rejects absent bundles, absent root packages, and dependency-only mains"
  ) {
    withRunner { (root, runner) =>
      val rootSource =
        "package Demo/ProgramRoot\nfrom Demo/Program import marker\nvalue = marker\n"
      for {
        _ <- programGraph(root, runner)
        absentBundle <- emitProgram(
          runner,
          root,
          "absent.pkg",
          "Demo/Program",
          "program.c"
        )
        _ = failure(absentBundle)
        _ = assert(
          absentBundle.stderr.contains("program bundle absent.pkg is absent"),
          absentBundle.stderr
        )
        absentPackage <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Missing",
          "program.c"
        )
        _ = failure(absentPackage)
        _ = assert(
          absentPackage.stderr.contains("Demo/Missing") && absentPackage.stderr
            .contains("selected program bundle"),
          absentPackage.stderr
        )
        _ <- compile(
          runner,
          root,
          "root",
          List("ProgramRoot.bosatsu" -> rootSource),
          List("program", "prog")
        )
        _ <- manifest(
          root,
          List("root.pkg", "program.pkg", "native.pkg", "prog.pkg"),
          List("Bosatsu/Prog" -> List("pure"), "Demo/Native" -> List("active"))
        )
        dependency <- emitProgram(
          runner,
          root,
          "root.pkg",
          "Demo/Program",
          "program.c"
        )
        _ = failure(dependency)
        _ = assert(
          dependency.stderr.contains("Demo/Program") && dependency.stderr
            .contains("selected program bundle"),
          dependency.stderr
        )
        _ = assert(!Files.exists(root.resolve("program.c")))
      } yield ()
    }
  }

  test(
    "program selection rejects invalid mains and incompatible native Prog layouts"
  ) {
    withRunner { (root, runner) =>
      val invalidMain = "package Demo/InvalidMain\nmain = 7\n"
      val badMainLayout =
        "package Bosatsu/Prog\nexport Prog, Main()\n" +
          "external type Prog[err: +*, res: +*]\nstruct Main(run: Int)\n"
      val badProgLayout =
        "package Bosatsu/Prog\nexport Prog, Main(), pure\n" +
          "enum Prog[err: +*, res: +*]: Finished(value: res)\n" +
          "external def pure[err, res](value: res) -> Prog[err, res]\n" +
          "struct Main(run: List[String] -> forall err. Prog[err, Int])\n"
      val layoutCases = List(
        (
          "wrong-main",
          badMainLayout,
          "from Bosatsu/Prog import Main\nmain = Main(1)\n"
        ),
        (
          "wrong-prog",
          badProgLayout,
          "from Bosatsu/Prog import Main, Prog, pure\n" +
            "def run(args: List[String]) -> forall err. Prog[err, Int]:\n  _ = args\n  pure(7)\n" +
            "main = Main(run)\n"
        )
      )
      for {
        _ <- compile(
          runner,
          root,
          "invalid",
          List("InvalidMain.bosatsu" -> invalidMain),
          Nil
        )
        _ <- manifest(root, List("invalid.pkg"), Nil)
        invalid <- emitProgram(
          runner,
          root,
          "invalid.pkg",
          "Demo/InvalidMain",
          "program.c"
        )
        _ = failure(invalid)
        _ = assert(
          invalid.stderr.contains("no valid Bosatsu/Prog::Main value found"),
          invalid.stderr
        )
        _ <- layoutCases.traverse_ { case (name, prog, mainBody) =>
          val mainSource = s"package Demo/LayoutMain\n$mainBody"
          for {
            _ <- compile(
              runner,
              root,
              "prog",
              List("Prog.bosatsu" -> prog),
              Nil
            )
            _ <- compile(
              runner,
              root,
              "layout",
              List("LayoutMain.bosatsu" -> mainSource),
              List("prog")
            )
            _ <- manifest(root, List("layout.pkg", "prog.pkg"), Nil)
            result <- emitProgram(
              runner,
              root,
              "layout.pkg",
              "Demo/LayoutMain",
              s"$name.c"
            )
            _ = failure(result)
            _ = assert(
              result.stderr.contains("incompatible Bosatsu/Prog::Main"),
              result.stderr
            )
            _ = assert(!Files.exists(root.resolve(s"$name.c")))
          } yield ()
        }
      } yield ()
    }
  }

  test(
    "program rendering checks reachable externals and program outputs cannot alias inputs"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- programGraph(root, runner)
        _ <- manifest(
          root,
          List("program.pkg", "native.pkg", "prog.pkg"),
          List("Bosatsu/Prog" -> List("pure"))
        )
        missing <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.c"
        )
        _ = failure(missing)
        _ = assert(
          missing.stderr.contains(
            "missing native binding for Demo/Native::active"
          ),
          missing.stderr
        )
        _ = assert(!Files.exists(root.resolve("program.c")))
        alias <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.pkg"
        )
        _ = failure(alias)
        _ = assert(alias.stderr.contains("also a runtime input"), alias.stderr)
        manifestAlias <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "runtime.json"
        )
        _ = failure(manifestAlias)
        _ = assert(
          manifestAlias.stderr.contains("also a runtime input"),
          manifestAlias.stderr
        )
        _ <- manifest(
          root,
          List("program.pkg", "native.pkg", "prog.pkg"),
          List("Bosatsu/Prog" -> List("pure"), "Demo/Native" -> List("active"))
        )
        bound <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.c"
        )
        _ = success(bound)
      } yield ()
    }
  }

  test(
    "a program header publication failure preserves prior siblings and can be retried"
  ) {
    withRunner { (root, runner) =>
      val generated = "generated"
      val oldC = "previous C"
      val oldProgHeader = "previous Prog header"
      val generatedProgHeader = s"$generated/$progHeader"
      val generatedNativeHeader = s"$generated/$nativeHeader"
      for {
        _ <- programGraph(root, runner)
        _ <- write(root, "program.c", oldC)
        _ <- write(root, generatedProgHeader, oldProgHeader)
        _ <- IO.blocking(
          Files.createDirectories(root.resolve(generatedNativeHeader))
        )
        failed <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.c",
          generatedProgHeader,
          generatedNativeHeader
        )
        _ = failure(failed)
        _ = assert(
          failed.stderr.contains("expected a regular output file"),
          failed.stderr
        )
        c <- read(root, "program.c")
        prog <- read(root, generatedProgHeader)
        _ = assertEquals(c, oldC)
        _ = assertEquals(prog, oldProgHeader)
        _ <- IO.blocking(Files.delete(root.resolve(generatedNativeHeader)))
        retry <- emitProgram(
          runner,
          root,
          "program.pkg",
          "Demo/Program",
          "program.c",
          generatedProgHeader,
          generatedNativeHeader
        )
        _ = success(retry)
        updated <- read(root, "program.c")
        native <- read(root, generatedNativeHeader)
        _ = assertNotEquals(updated, oldC)
        _ = assert(native.contains("bsts_glob_Demo_l_Native_l_active("), native)
      } yield ()
    }
  }

  test("a clean action can emit from the manifest and bundles alone") {
    withRunner { (producer, runner) =>
      directory.use { action =>
        val selected = "inputs/generated 雪/suite.pkg"
        val dep = "external/lib/helper.pkg"
        for {
          _ <- simpleGraph(producer, runner)
          _ <- IO.blocking {
            List("suite.pkg" -> selected, "helper.pkg" -> dep).foreach {
              case (source, destination) =>
                val target = action.resolve(destination)
                Files.createDirectories(target.getParent)
                Files.copy(producer.resolve(source), target)
                ()
            }
          }
          _ <- manifest(action, List(dep, selected), Nil)
          res <- emit(runner, action, selected, "result.c")
          _ = success(res)
          c <- read(action, "result.c")
          _ = assert(c.contains("root assertion"))
          _ = assert(!Files.exists(action.resolve(".bosatsuc")))
          _ = assert(!listPaths(action).exists(_.endsWith(".sig")))
        } yield ()
      }
    }
  }

  test(
    "manifest order and a diamond's repeated input leave generated bytes and mtime stable"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        result <- emit(runner, root, "suite.pkg", "test.c")
        _ = success(result)
        original <- read(root, "test.c")
        path = root.resolve("test.c")
        _ <- IO.blocking(
          Files.setLastModifiedTime(path, FileTime.fromMillis(1000000000000L))
        )
        before = Files.getLastModifiedTime(path)
        _ <- manifest(root, List("helper.pkg", "suite.pkg", "helper.pkg"), Nil)
        cold <- FileCommandRunner
          .resource(CompilerBuildInfo.constant)
          .use(emit(_, root, "suite.pkg", "test.c"))
        _ = success(cold)
        after <- read(root, "test.c")
        _ = assertEquals(after, original)
        _ = assertEquals(Files.getLastModifiedTime(path), before)
      } yield ()
    }
  }

  test(
    "a dependency suite cannot satisfy an empty selected group and undeclared selectors are rejected"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        _ <- compile(
          runner,
          root,
          "empty",
          List("NoTests.bosatsu" -> noTests),
          Nil
        )
        _ <- manifest(root, List("empty.pkg", "helper.pkg"), Nil)
        _ <- write(root, "test.c", "previous")
        res <- emit(runner, root, "empty.pkg", "test.c")
        _ = failure(res)
        _ = assert(
          res.stderr.contains("no tests found in empty.pkg") && res.stderr
            .contains("Demo/NoTests"),
          res.stderr
        )
        _ = assert(!res.stderr.contains("Demo/Helper"), res.stderr)
        missing <- emit(runner, root, "suite.pkg", "test.c")
        _ = failure(missing)
        _ = assert(
          missing.stderr.contains("suite.pkg is absent"),
          missing.stderr
        )
        old <- read(root, "test.c")
        _ = assertEquals(old, "previous")
      } yield ()
    }
  }

  test("invalid ProgTest ordering is diagnosed only for the selected packages") {
    withRunner { (root, runner) =>
      val prog =
        "package Bosatsu/Prog\nexport ProgTest()\nstruct ProgTest(check: Test)\n"
      val invalid =
        "package Demo/Invalid\nfrom Bosatsu/Prog import ProgTest\n" +
          "first = ProgTest(Assertion(True, \"first\"))\nlate = Assertion(False, \"late\")\n"
      for {
        _ <- compile(runner, root, "prog", List("Prog.bosatsu" -> prog), Nil)
        _ <- compile(
          runner,
          root,
          "mixed",
          List("Invalid.bosatsu" -> invalid, "Other.bosatsu" -> other),
          List("prog")
        )
        _ <- compile(
          runner,
          root,
          "helper",
          List("Helper.bosatsu" -> helper),
          Nil
        )
        _ <- manifest(root, List("helper.pkg", "mixed.pkg", "prog.pkg"), Nil)
        allowed <- emit(runner, root, "helper.pkg", "helper.c")
        _ = success(allowed)
        bad <- emit(runner, root, "mixed.pkg", "mixed.c")
        _ = failure(bad)
        _ = assert(
          bad.stderr.contains("Demo/Invalid") && bad.stderr.contains(
            "first"
          ) && bad.stderr.contains("late"),
          bad.stderr
        )
        _ = assert(!Files.exists(root.resolve("mixed.c")))
      } yield ()
    }
  }

  test(
    "selected ProgTest values must match the native runner calling convention"
  ) {
    withRunner { (root, runner) =>
      val runtimeType = "export Prog\nexternal type Prog[e: +*, r: +*]\n"
      val cases = List(
        (
          runtimeType + "struct ProgTest(check: Test)",
          "Assertion(True, \"value instead of callback\")"
        ),
        (runtimeType + "struct ProgTest(check: List[String] -> Int)", "_ -> 7"),
        (
          "enum Prog[e, r]: Done(value: r), Failure(error: e)\n" +
            "struct ProgTest(check: List[String] -> forall e. Prog[e, Test])",
          "_ -> Done(Assertion(True, \"local representation\"))"
        )
      )
      for {
        _ <- manifest(root, List("prog.pkg"), Nil)
        _ <- write(root, "test.c", "previous output")
        _ <- cases.traverse_ { case (declaration, value) =>
          val src =
            s"package Bosatsu/Prog\n$declaration\nchecks = ProgTest($value)\n"
          for {
            _ <- compile(runner, root, "prog", List("Prog.bosatsu" -> src), Nil)
            result <- emit(runner, root, "prog.pkg", "test.c")
            _ = failure(result)
            _ = assert(
              result.stderr.contains("incompatible Bosatsu/Prog::ProgTest"),
              result.stderr
            )
            previous <- read(root, "test.c")
            _ = assertEquals(previous, "previous output")
          } yield ()
        }
      } yield ()
    }
  }

  test(
    "a reachable native symbol needs a binding, a discarded symbol does not"
  ) {
    withRunner { (root, runner) =>
      val deps = List("native.pkg", "suite.pkg")
      for {
        _ <- compile(
          runner,
          root,
          "native",
          List("Native.bosatsu" -> native),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "suite",
          List("Suite.bosatsu" -> nativeSuite),
          List("native")
        )
        _ <- manifest(root, deps, List("Demo/Native" -> List("dormant")))
        bad <- emit(runner, root, "suite.pkg", "test.c")
        _ = failure(bad)
        _ = assert(
          bad.stderr.contains("missing native binding for Demo/Native::active"),
          bad.stderr
        )
        _ = assert(!Files.exists(root.resolve("test.c")))
        _ <- manifest(root, deps, List("Demo/Native" -> List("active")))
        ok <- emit(
          runner,
          root,
          "suite.pkg",
          "test.c",
          s"generated/$nativeHeader"
        )
        _ = success(ok)
        code <- read(root, "test.c")
        header <- read(root, s"generated/$nativeHeader")
        _ = assert(code.contains("#include \"" + nativeHeader + "\""), code)
        _ = assert(header.contains("bsts_glob_Demo_l_Native_l_active("), header)
        _ = assert(!header.contains("dormant"), header)
        removed <- manifest(root, deps, Nil) *> emit(
          runner,
          root,
          "suite.pkg",
          "test.c",
          s"generated/$nativeHeader"
        )
        _ = failure(removed)
        oldCode <- read(root, "test.c")
        oldHeader <- read(root, s"generated/$nativeHeader")
        _ = assertEquals(oldCode, code)
        _ = assertEquals(oldHeader, header)
      } yield ()
    }
  }

  test(
    "only requested headers are written and a bad header prevents publishing the whole output set"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- compile(
          runner,
          root,
          "native",
          List("Native.bosatsu" -> native),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "suite",
          List("Suite.bosatsu" -> nativeSuite),
          List("native")
        )
        _ <- manifest(
          root,
          List("suite.pkg", "native.pkg"),
          List("Demo/Native" -> List("active"))
        )
        _ <- write(root, "out.c", "old C")
        _ <- write(root, nativeHeader, "old header")
        bad <- emit(
          runner,
          root,
          "suite.pkg",
          "out.c",
          nativeHeader,
          "invented.h"
        )
        _ = failure(bad)
        _ = assert(
          bad.stderr.contains(
            "no declared external bindings generate header invented.h"
          ),
          bad.stderr
        )
        old <- read(root, "out.c")
        h <- read(root, nativeHeader)
        _ = assertEquals(old, "old C")
        _ = assertEquals(h, "old header")
        _ = assert(!Files.exists(root.resolve("invented.h")))
        ok <- emit(runner, root, "suite.pkg", "out.c")
        _ = success(ok)
        retained <- read(root, nativeHeader)
        _ = assertEquals(retained, "old header")
        dup <- emit(runner, root, "suite.pkg", "out.c", "out.c")
        _ = failure(dup)
        _ = assert(dup.stderr.contains("distinct"), dup.stderr)
      } yield ()
    }
  }

  test(
    "fresh C and header paths follow the destination filesystem's case rules"
  ) {
    withRunner { (root, runner) =>
      val upper = nativeHeader.toUpperCase(java.util.Locale.ROOT)
      for {
        _ <- compile(
          runner,
          root,
          "native",
          List("Native.bosatsu" -> native),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "suite",
          List("Suite.bosatsu" -> nativeSuite),
          List("native")
        )
        _ <- manifest(
          root,
          List("suite.pkg", "native.pkg"),
          List("Demo/Native" -> List("active"))
        )
        insensitive = Files.exists(root.resolve("NATIVE.PKG"))
        result <- emit(
          runner,
          root,
          "suite.pkg",
          s"new/$upper",
          s"new/$nativeHeader"
        )
        _ =
          if (insensitive) {
            failure(result)
            assert(!Files.exists(root.resolve(s"new/$nativeHeader")))
          } else {
            success(result)
            assert(
              !Files.isSameFile(
                root.resolve(s"new/$upper"),
                root.resolve(s"new/$nativeHeader")
              )
            )
          }
        _ <- IO.blocking {
          Files.createSymbolicLink(root.resolve("runner.c"), Path.of("PENDING"))
          Files.createSymbolicLink(
            root.resolve(nativeHeader),
            Path.of("pending")
          )
        }
        linked <- emit(runner, root, "suite.pkg", "runner.c", nativeHeader)
        _ =
          if (insensitive) {
            failure(linked)
            assert(!Files.exists(root.resolve("pending")))
          } else success(linked)
      } yield ()
    }
  }

  test("an in-place dependency edit is observed by a reused emission request") {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        good <- emit(runner, root, "suite.pkg", "out.c")
        _ = success(good)
        original <- read(root, "out.c")
        api <- IO.blocking(
          Files.readAllBytes(root.resolve("helper.sig")).toList
        )
        _ <- compile(
          runner,
          root,
          "helper",
          List("Helper.bosatsu" -> helper.replace("answer = 7", "answer = 9")),
          Nil
        )
        nextApi <- IO.blocking(
          Files.readAllBytes(root.resolve("helper.sig")).toList
        )
        _ = assertEquals(nextApi, api)
        updated <- emit(runner, root, "suite.pkg", "out.c")
        _ = success(updated)
        newCode <- read(root, "out.c")
        _ = assertNotEquals(newCode, original)
        // A disappeared implementation is an input error, even after success.
        _ <- manifest(root, List("suite.pkg"), Nil)
        missing <- emit(runner, root, "suite.pkg", "out.c")
        _ = failure(missing)
        _ = assert(
          missing.stderr.contains(
            "missing package Demo/Helper required by Demo/Suite"
          ),
          missing.stderr
        )
        preserved <- read(root, "out.c")
        _ = assertEquals(preserved, newCode)
      } yield ()
    }
  }

  test(
    "a replacement bundle cannot change the type of an already compiled value import"
  ) {
    withRunner { (root, runner) =>
      def provider(arg: String) =
        s"package Provider\nexport id_value\ndef id_value(x: $arg) -> $arg: x\n"
      val consumer =
        "package Client\nfrom Provider import id_value as old_id\n" +
          "checks = Assertion(old_id(7) matches 7, \"stored import\")\n"
      for {
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> provider("Int")),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> consumer),
          List("provider")
        )
        _ <- manifest(root, List("root.pkg", "provider.pkg"), Nil)
        valid <- emit(runner, root, "root.pkg", "runner.c")
        _ = success(valid)
        c <- read(root, "runner.c")
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> provider("String")),
          Nil
        )
        stale <- emit(runner, root, "root.pkg", "runner.c")
        _ = failure(stale)
        _ = assert(
          stale.stderr.contains("Client") && stale.stderr.contains(
            "Provider::id_value"
          ),
          stale.stderr
        )
        previous <- read(root, "runner.c")
        _ = assertEquals(previous, c)
      } yield ()
    }
  }

  test(
    "a new public enum case invalidates a caller compiled with an exhaustive match"
  ) {
    withRunner { (root, runner) =>
      def api(cases: String, value: String) =
        s"package Provider\nexport Event(), current\nenum Event: $cases\ncurrent = $value\n"
      val consumer = """package Client
                       |from Provider import A, B, current
                       |def old_match(x):
                       |  match x:
                       |    case A: True
                       |    case B: False
                       |checks = Assertion(old_match(current), "exhaustive")
                       |""".stripMargin
      for {
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> api("A, B", "A")),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> consumer),
          List("provider")
        )
        _ <- manifest(root, List("root.pkg", "provider.pkg"), Nil)
        first <- emit(runner, root, "root.pkg", "out.c")
        _ = success(first)
        before <- read(root, "out.c")
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> api("A, B, C", "C")),
          Nil
        )
        stale <- emit(runner, root, "root.pkg", "out.c")
        _ = failure(stale)
        _ = assert(
          stale.stderr.contains("root.pkg") && stale.stderr.contains(
            "Provider"
          ),
          stale.stderr
        )
        after <- read(root, "out.c")
        _ = assertEquals(after, before)
      } yield ()
    }
  }

  // The intrinsic for int_low_bits_to_Int64 would treat this Int result as a
  // packed Int64, so the package must be rejected rather than lowered.
  private val fakeInt64 =
    "package Bosatsu/Num/Int64\nexport int_low_bits_to_Int64\n" +
      "external def int_low_bits_to_Int64(x: Int) -> Int\n"
  private val fakeInt64Errors = List(
    "Bosatsu/Num/Int64 must match the core library",
    "Int64 must be declared `external type Int64`",
    "int_low_bits_to_Int64 must have type Int -> Int64, found Int -> Int"
  )

  test("compiling a Bosatsu/Num/Int64 that differs from core fails") {
    withRunner { (root, runner) =>
      for {
        _ <- write(root, "Native.bosatsu", fakeInt64)
        result <- runner.run(
          root,
          List(
            "compile-packages",
            "--packages-out",
            "native.pkg",
            "--sig-out",
            "native.sig",
            "--src",
            "Native.bosatsu"
          )
        )
        _ = failure(result)
        _ = fakeInt64Errors.foreach(msg =>
          assert(result.stderr.contains(msg), result.stderr)
        )
      } yield ()
    }
  }

  test(
    "emitting from a bundle with a Bosatsu/Num/Int64 that differs from core fails"
  ) {
    withRunner { (root, runner) =>
      // Today's compiler cannot produce this bundle, so rename a compiled one.
      val renamed =
        fakeInt64.replace("package Bosatsu/Num/Int64", "package Fake/Num/Int64")
      for {
        _ <- compile(
          runner,
          root,
          "native",
          List("Native.bosatsu" -> renamed),
          Nil
        )
        _ <- IO.blocking {
          val path = root.resolve("native.pkg")
          val packs =
            proto.Packages.parseFrom(Files.readAllBytes(path)).packages.map { p =>
              p.withStrings(
                p.strings.map(str =>
                  if (str == "Fake/Num/Int64") "Bosatsu/Num/Int64" else str
                )
              )
            }
          Files.write(path, proto.Packages(packs).toByteArray)
        }
        _ <- manifest(
          root,
          List("native.pkg"),
          List("Bosatsu/Num/Int64" -> List("int_low_bits_to_Int64"))
        )
        result <- emit(runner, root, "native.pkg", "out.c")
        _ = failure(result)
        _ = assert(
          result.stderr.contains("invalid local implementation graph"),
          result.stderr
        )
        _ = fakeInt64Errors.foreach(msg =>
          assert(result.stderr.contains(msg), result.stderr)
        )
        _ <- IO.blocking(assert(!Files.exists(root.resolve("out.c"))))
      } yield ()
    }
  }

  test("literal Int64 conversions select a branch without runtime bindings") {
    withRunner { (root, runner) =>
      val use = """package Client
                  |from Bosatsu/Num/Int64 import int_low_bits_to_Int64, int64_to_Int
                  |checks = if int64_to_Int(int_low_bits_to_Int64(4)) matches 4:
                  |  Assertion(True, "folded literal")
                  |else:
                  |  Assertion(False, "wrong round trip")
                  |""".stripMargin
      for {
        int64 <- IO.blocking(
          Files.readString(Paths.get("test_workspace", "Int64.bosatsu"))
        )
        _ <- compile(runner, root, "int64", List("Int64.bosatsu" -> int64), Nil)
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> use),
          List("int64")
        )
        _ <- manifest(root, List("root.pkg", "int64.pkg"), Nil)
        result <- emit(runner, root, "root.pkg", "out.c")
        _ = success(result)
        c <- read(root, "out.c")
        _ = assert(c.contains("folded literal"), c)
        _ = assert(!c.contains("wrong round trip"), c)
        _ = assert(!c.contains("bsts_int64_from_int64"), c)
        _ = assert(!c.contains("bsts_glob_Bosatsu_l_Num_l_Int64_l_"), c)
      } yield ()
    }
  }

  test(
    "legacy callers cannot use a constructor their provider has stopped exporting"
  ) {
    withRunner { (root, runner) =>
      val api =
        "package Provider\nexport Flag(), current\nenum Flag: On, Off\ncurrent = On\n"
      val client =
        "package Client\nfrom Provider import current, On\nchecks = Assertion(current matches On, \"visible\")\n"
      for {
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> api),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> client),
          List("provider")
        )
        _ <- manifest(root, List("provider.pkg", "root.pkg"), Nil)
        good <- emit(runner, root, "root.pkg", "out.c")
        _ = success(good)
        _ <- IO.blocking {
          val path = root.resolve("root.pkg")
          val old =
            proto.Packages.parseFrom(Files.readAllBytes(path)).packages.map { p =>
              p.withImports(p.imports.map(_.withCanonicalInterface(false)))
            }
          Files.write(path, proto.Packages(old).toByteArray)
        }
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> api.replace("Flag()", "Flag")),
          Nil
        )
        hidden <- emit(runner, root, "root.pkg", "out.c")
        _ = failure(hidden)
        _ = assert(hidden.stderr.contains("Provider::On"), hidden.stderr)
      } yield ()
    }
  }

  test(
    "legacy external nominal types with no saved layout cannot certify an old exhaustive match"
  ) {
    withRunner { (root, runner) =>
      val api =
        "package Provider\nexport Flag(), current\nenum Flag: On, Off\ncurrent = On\n"
      val client = "package Client\nfrom Provider import current, On, Off\n" +
        "def flags(x):\n  match x:\n    case On: True\n    case Off: False\n" +
        "checks = Assertion(flags(current), \"exhaustive\")\n"
      for {
        _ <- compile(
          runner,
          root,
          "provider",
          List("Provider.bosatsu" -> api),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> client),
          List("provider")
        )
        _ <- IO.blocking {
          val p = root.resolve("root.pkg")
          Files.write(
            p,
            proto
              .Packages(
                proto.Packages.parseFrom(Files.readAllBytes(p)).packages
              )
              .toByteArray
          )
        }
        _ <- compile(
          runner,
          root,
          "provider",
          List(
            "Provider.bosatsu" ->
              api
                .replace("On, Off", "On, Off, Unknown")
                .replace("current = On", "current = Unknown")
          ),
          Nil
        )
        _ <- manifest(root, List("root.pkg", "provider.pkg"), Nil)
        stale <- emit(runner, root, "root.pkg", "out.c")
        _ = failure(stale)
        _ = assert(
          stale.stderr.contains("recompile") && stale.stderr.contains(
            "root.pkg"
          ) && stale.stderr.contains("Provider"),
          stale.stderr
        )
        _ = assert(!Files.exists(root.resolve("out.c")))
      } yield ()
    }
  }

  test(
    "an exposure-only owner's public layout is checked even after rebuilding the facade"
  ) {
    withRunner { (root, runner) =>
      def owner(field: String, n: String) =
        s"package Owner\nexport Box(), box\nstruct Box(n: $field)\nbox = Box($n)\n"
      val front =
        "package Front\nfrom Owner import box\nexport value\nexposes Owner\nvalue = box\n"
      val client =
        "package Client\nfrom Front import value\nexport values\nexposes Owner\n" +
          "values = [value]\nchecks = Assertion(True, \"ok\")\n"
      def rebuild(body: String) =
        compile(runner, root, "owner", List("Owner.bosatsu" -> body), Nil) *>
          compile(
            runner,
            root,
            "front",
            List("Front.bosatsu" -> front),
            List("owner")
          )
      for {
        _ <- rebuild(owner("Int", "1"))
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> client),
          List("front", "owner")
        )
        _ <- manifest(root, List("owner.pkg", "front.pkg", "root.pkg"), Nil)
        ok <- emit(runner, root, "root.pkg", "out.c")
        _ = success(ok)
        before = Files.readAllBytes(root.resolve("front.sig")).toList
        _ <- rebuild(owner("String", "\"changed\""))
        _ = assertEquals(
          Files.readAllBytes(root.resolve("front.sig")).toList,
          before
        )
        stale <- emit(runner, root, "root.pkg", "out.c")
        _ = failure(stale)
        _ = assert(
          stale.stderr.contains("root.pkg") && stale.stderr.contains("Owner"),
          stale.stderr
        )
        _ <- compile(
          runner,
          root,
          "root",
          List("Client.bosatsu" -> client),
          List("front", "owner")
        )
        rebuilt <- emit(runner, root, "root.pkg", "out.c")
        _ = success(rebuilt)
      } yield ()
    }
  }

  test(
    "opaque fields and unrelated sibling exports do not change a caller's interface requirements"
  ) {
    withRunner { (root, runner) =>
      val client =
        "package Client\nfrom Provider import box, is_ok\nchecks = Assertion(is_ok(box), \"opaque\")\n"
      def provider(field: String, initial: String) =
        s"package Provider\nexport Box, box, is_ok\nstruct Box(value: $field)\nbox = Box($initial)\n" +
          "def is_ok(_: Box) -> Bool: True\n"
      def deps(api: String, siblingValue: String) =
        compile(
          runner,
          root,
          "wide",
          List(
            "Provider.bosatsu" -> api,
            "Sibling.bosatsu" ->
              s"package Sibling\nexport extra\nextra = $siblingValue\n"
          ),
          Nil
        )
      def caller() = compile(
        runner,
        root,
        "root",
        List("Client.bosatsu" -> client),
        List("wide")
      )
      def bytes(file: String) = Files.readAllBytes(root.resolve(file)).toList
      for {
        _ <- deps(provider("Int", "1"), "1")
        _ <- caller()
        original = bytes("root.pkg")
        wideSig = bytes("wide.sig")
        _ <- manifest(root, List("root.pkg", "wide.pkg"), Nil)
        _ <- deps(provider("String", "\"private\""), "True")
        _ = assertNotEquals(bytes("wide.sig"), wideSig)
        valid <- emit(runner, root, "root.pkg", "out.c")
        _ = success(valid)
        _ <- caller()
        _ = assertEquals(bytes("root.pkg"), original)
      } yield ()
    }
  }

  test(
    "modern bundles cannot omit, duplicate or substitute their recorded interface requirements"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        path = root.resolve("suite.pkg")
        bundle = proto.Packages.parseFrom(Files.readAllBytes(path))
        reqs = bundle.getBuildRequirements
        _ = assertEquals(
          reqs.interfaces.map(req => reqs.strings(req.packageName - 1)).toList,
          List("Demo/Helper")
        )
        req = reqs.interfaces.head
        variants = List(
          reqs.withInterfaces(Nil) -> "missing interface requirements",
          reqs.withInterfaces(
            List(req, req)
          ) -> "duplicate interface requirement",
          reqs.withStrings(
            reqs.strings.updated(req.interfaceBlake3 - 1, "0" * 64)
          ) -> "stale interface",
          reqs.withStrings(
            reqs.strings.updated(req.packageName - 1, "Unknown")
          ) -> "missing implementation"
        )
        _ <- write(root, "out.c", "last successful output")
        _ <- variants.traverse_ { case (changed, message) =>
          for {
            _ <- IO.blocking(
              Files.write(
                path,
                bundle.withBuildRequirements(changed).toByteArray
              )
            )
            result <- emit(runner, root, "suite.pkg", "out.c")
            _ = failure(result)
            _ = assert(result.stderr.contains(message), result.stderr)
            previous <- read(root, "out.c")
            _ = assertEquals(previous, "last successful output")
          } yield ()
        }
      } yield ()
    }
  }

  test("output aliases cannot overwrite runtime inputs") {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        _ <- IO.blocking {
          Files.createSymbolicLink(
            root.resolve("linked.c"),
            Path.of("suite.pkg")
          )
          Files.createLink(root.resolve("hard.c"), root.resolve("suite.pkg"))
        }
        before <- IO.blocking(
          Files.readAllBytes(root.resolve("suite.pkg")).toList
        )
        _ <- List("./suite.pkg", "linked.c", "hard.c", "missing/../suite.pkg")
          .traverse_ { path =>
            for {
              result <- emit(runner, root, "suite.pkg", path)
              _ = failure(result)
              after <- IO.blocking(
                Files.readAllBytes(root.resolve("suite.pkg")).toList
              )
              _ = assertEquals(after, before)
            } yield ()
          }
      } yield ()
    }
  }

  test("legacy implementation import views can still drive test C emission") {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        _ <- IO.blocking {
          val path = root.resolve("suite.pkg")
          val bundle = proto.Packages.parseFrom(Files.readAllBytes(path))
          val old = bundle.withPackages(bundle.packages.map { p =>
            p.withImports(p.imports.map(_.withCanonicalInterface(false)))
          })
          Files.write(path, proto.Packages(old.packages).toByteArray)
        }
        legacy <- emit(runner, root, "suite.pkg", "legacy.c")
        _ = success(legacy)
        c <- read(root, "legacy.c")
        _ = assert(c.contains("root assertion"))
        _ = assert(!c.contains("dependency assertion"))
      } yield ()
    }
  }

  test(
    "a declared unused external can change its header without changing the test runner"
  ) {
    withRunner { (root, runner) =>
      val header = s"inc/$nativeHeader"
      for {
        _ <- compile(
          runner,
          root,
          "native",
          List("Native.bosatsu" -> native),
          Nil
        )
        _ <- compile(runner, root, "root", List("Other.bosatsu" -> other), Nil)
        _ <- manifest(
          root,
          List("root.pkg", "native.pkg"),
          List("Demo/Native" -> List("dormant"))
        )
        first <- emit(runner, root, "root.pkg", "runner.c", header)
        _ = success(first)
        c1 <- read(root, "runner.c")
        h1 <- read(root, header)
        _ = assert(!c1.contains(nativeHeader), c1)
        _ = assert(
          h1.contains("bsts_glob_Demo_l_Native_l_dormant(") && !h1.contains(
            "active"
          ),
          h1
        )
        _ <- compile(
          runner,
          root,
          "native",
          List(
            "Native.bosatsu" -> native
              .replace("dormant(x: Int)", "dormant(x: Int, y: Int)")
          ),
          Nil
        )
        second <- emit(runner, root, "root.pkg", "runner.c", header)
        _ = success(second)
        c2 <- read(root, "runner.c")
        h2 <- read(root, header)
        _ = assertEquals(c2, c1)
        _ = assertNotEquals(h2, h1)
      } yield ()
    }
  }

  test("a C or header destination cannot replace a declared runtime input") {
    withRunner { (root, runner) =>
      for {
        _ <- simpleGraph(root, runner)
        _ <- List("runtime.json", "suite.pkg", "helper.pkg").traverse_ { input =>
          for {
            before <- IO.blocking(
              Files.readAllBytes(root.resolve(input)).toList
            )
            asC <- emit(runner, root, "suite.pkg", input)
            _ = failure(asC)
            _ = assert(
              asC.stderr.contains(s"output $input is also a runtime input"),
              asC.stderr
            )
            asHeader <- emit(runner, root, "suite.pkg", "runner.c", input)
            _ = failure(asHeader)
            _ = assert(
              asHeader.stderr.contains(
                s"output $input is also a runtime input"
              ),
              asHeader.stderr
            )
            after <- IO.blocking(Files.readAllBytes(root.resolve(input)).toList)
            _ = assertEquals(after, before)
            _ = assert(!Files.exists(root.resolve("runner.c")))
          } yield ()
        }
      } yield ()
    }
  }

  test("first-class external functions need a provider at their point of use") {
    withRunner { (root, runner) =>
      val callbacks =
        "package Demo/Callback\nexport invoke\nexternal def invoke(fn: Int -> Int, x: Int) -> Int\n"
      val client =
        "package Demo/TestCallback\nfrom Demo/Callback import invoke\nfrom Demo/Native import active\n" +
          "checks = Assertion(invoke(active, 1) matches 1, \"callback\")\n"
      val files = List("suite.pkg", "callback.pkg", "native.pkg")
      val callbackProvider = "Demo/Callback" -> List("invoke")
      val callbackHeader = "bosatsu_ext_Demo_l_Callback.h"
      for {
        _ <- compile(
          runner,
          root,
          "native",
          List("Native.bosatsu" -> native),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "callback",
          List("Callback.bosatsu" -> callbacks),
          Nil
        )
        _ <- compile(
          runner,
          root,
          "suite",
          List("Suite.bosatsu" -> client),
          List("native", "callback")
        )
        _ <- manifest(root, files, List(callbackProvider))
        missing <- emit(runner, root, "suite.pkg", "out.c")
        _ = failure(missing)
        _ = assert(
          missing.stderr.contains(
            "missing native binding for Demo/Native::active"
          ),
          missing.stderr
        )
        _ <- manifest(
          root,
          files,
          List(callbackProvider, "Demo/Native" -> List("active"))
        )
        ok <- emit(
          runner,
          root,
          "suite.pkg",
          "out.c",
          nativeHeader,
          callbackHeader
        )
        _ = success(ok)
        c <- read(root, "out.c")
        _ = assert(c.contains(nativeHeader) && c.contains(callbackHeader), c)
        h <- read(root, callbackHeader)
        _ = assert(h.contains("bsts_glob_Demo_l_Callback_l_invoke("), h)
      } yield ()
    }
  }

  test(
    "independent file requests can select different test entries at the same relative paths"
  ) {
    withRunner { (left, runner) =>
      directory.use { right =>
        def setup(root: Path, name: String) =
          compile(
            runner,
            root,
            "suite",
            List(
              "Tests.bosatsu" ->
                s"package Demo/$name\nchecks = Assertion(True, \"suite $name\")\n"
            ),
            Nil
          ) *>
            manifest(root, List("suite.pkg"), Nil)
        for {
          _ <- (setup(left, "First"), setup(right, "Second")).parTupled
          results <- (
            emit(runner, left, "suite.pkg", "out.c"),
            emit(runner, right, "suite.pkg", "out.c")
          ).parTupled
          _ = success(results._1)
          _ = success(results._2)
          one <- read(left, "out.c")
          two <- read(right, "out.c")
          _ = assert(
            one.contains("suite First") && !one.contains("suite Second"),
            one
          )
          _ = assert(
            two.contains("suite Second") && !two.contains("suite First"),
            two
          )
        } yield ()
      }
    }
  }

  // A toolchain core assembled from compiled sources, as the release
  // assembles core_alpha. Groups compile against its projected interface with
  // no scope map, the way bosatsu_packages compiles against
  // @bosatsu_toolchains//:core, and link to it through core_library.
  private val coreUtil =
    """package Core/Util
      |export double
      |def double(n: Int) -> Int: add(n, n)
      |""".stripMargin
  private val coreSuite =
    """package Demo/CoreSuite
      |from Bosatsu/Prog import ProgTest, pure
      |from Core/Util import double
      |def private_check(n): n matches 6
      |checks = ProgTest(_ -> pure(Assertion(private_check(double(3)), "core suite")))
      |""".stripMargin
  private val coreMain =
    """package Demo/CoreMain
      |from Bosatsu/Prog import Main, pure
      |from Core/Util import double
      |main = Main(_ -> pure(double(21)))
      |""".stripMargin

  /** Writes core_alpha 1.0.0 to `library` and its projected interface to
    * core.sig, and returns the library's SHA-256.
    */
  private def toolchainCore(
      root: Path,
      runner: FileCommandRunner,
      progSource: String,
      library: String
  ): IO[String] =
    for {
      _ <- compile(
        runner,
        root,
        "core-src",
        List("CoreProg.bosatsu" -> progSource, "CoreUtil.bosatsu" -> coreUtil),
        Nil
      )
      bytes <- IO.blocking {
        val packages = proto.Packages.parseFrom(
          Files.readAllBytes(root.resolve("core-src.pkg"))
        )
        val interfaces = proto.Interfaces.parseFrom(
          Files.readAllBytes(root.resolve("core-src.sig"))
        )
        val bytes = proto
          .Library(
            name = "core_alpha",
            descriptor = Some(
              proto.LibDescriptor(version = Some(proto.Version(major = 1L)))
            ),
            exportedIfaces = interfaces.interfaces,
            internalPackages = packages.packages
          )
          .toByteArray
        Files.write(root.resolve(library), bytes)
        bytes
      }
      sha256 = Algo.hashBytes[Algo.Sha256](bytes).hex
      _ <- write(root, "dependencies.json", emptyDependencyContext)
      inspected <- runner.run(
        root,
        List(
          "inspect-library",
          "--input",
          library,
          "--expected-name",
          "core_alpha",
          "--expected-version",
          "1.0.0",
          "--expected-hash",
          s"sha256:$sha256",
          "--dependency-context",
          "dependencies.json",
          "--sig-out",
          "core.sig",
          "--exposures-out",
          "core-index.json"
        )
      )
      _ = success(inspected)
      runtimeDigest = Algo
        .hashBytes[Algo.Sha256]("runtime".getBytes(StandardCharsets.UTF_8))
        .hex
      _ <- write(
        root,
        "toolchain.json",
        Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("1"),
              "compiler" -> Json.JObject(
                List(
                  "uri" -> Json.JString("unused"),
                  "sha256" -> Json.JString(runtimeDigest)
                )
              ),
              "core" -> Json.JObject(
                List(
                  "library_name" -> Json.JString("core_alpha"),
                  "version" -> Json.JString("1.0.0"),
                  "uri" -> Json.JString("unused"),
                  "sha256" -> Json.JString(sha256)
                )
              ),
              "c_runtime" -> Json.JObject(
                List(
                  "uri" -> Json.JString("unused"),
                  "sha256" -> Json.JString(runtimeDigest)
                )
              )
            )
          )
          .render
      )
    } yield sha256

  private def coreRuntime(
      packages: List[String],
      coreLibrary: Option[String]
  ): String =
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("2"),
          "kind" -> Json.JString("mixed"),
          "packages" -> Json.JArray(packages.map(Json.JString(_)).toVector),
          "scope_maps" -> Json.JArray(Vector.empty),
          "dependency_context" -> Json.JString("dependencies.json"),
          "toolchain_manifest" -> Json.JString("toolchain.json"),
          "externals" -> Json.JArray(Vector.empty)
        ) ::: coreLibrary.toList
          .map(path => "core_library" -> Json.JString(path))
      )
      .render

  test(
    "groups compiled against the toolchain core interface link to its library and runtime"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- toolchainCore(root, runner, importedProgApi, "core.bosatsu_lib")
        _ <- compile(
          runner,
          root,
          "suite",
          List("CoreSuite.bosatsu" -> coreSuite),
          List("core")
        )
        _ <- compile(
          runner,
          root,
          "main",
          List("CoreMain.bosatsu" -> coreMain),
          List("core")
        )
        _ <- write(
          root,
          "runtime.json",
          coreRuntime(List("main.pkg", "suite.pkg"), Some("core.bosatsu_lib"))
        )
        tests <- emit(runner, root, "suite.pkg", "tests.c")
        _ = success(tests)
        program <- emitProgram(
          runner,
          root,
          "main.pkg",
          "Demo/CoreMain",
          "program.c"
        )
        _ = success(program)
        testC <- read(root, "tests.c")
        programC <- read(root, "program.c")
        _ = List(testC, programC).foreach { c =>
          // Core externals use the matched runtime's standard header and
          // symbols; core values are never emitted as loose packages.
          assert(c.contains("#include \"" + progHeader + "\""), c)
          assert(c.contains("bsts_glob_Bosatsu_l_Prog_l_pure("), c)
          assert(!c.contains("bsts_glob_Core_l_Util"), c)
        }
        _ = assert(testC.contains("core suite"), testC)
        withoutCore <- IO.blocking(Files.delete(root.resolve("tests.c"))) *>
          write(root, "runtime.json", coreRuntime(List("suite.pkg"), None)) *>
          emit(runner, root, "suite.pkg", "tests.c")
        _ = failure(withoutCore)
        _ = assert(
          withoutCore.stderr.contains("Bosatsu/Prog"),
          withoutCore.stderr
        )
        _ = assert(!Files.exists(root.resolve("tests.c")))
      } yield ()
    }
  }

  test(
    "a loose bundle cannot supply a package the selected toolchain core exports"
  ) {
    withRunner { (root, runner) =>
      for {
        _ <- toolchainCore(root, runner, importedProgApi, "core.bosatsu_lib")
        _ <- compile(
          runner,
          root,
          "suite",
          List("CoreSuite.bosatsu" -> coreSuite),
          List("core")
        )
        _ <- compile(
          runner,
          root,
          "prog",
          List("Prog.bosatsu" -> importedProgApi),
          Nil
        )
        _ <- write(
          root,
          "runtime.json",
          coreRuntime(List("prog.pkg", "suite.pkg"), Some("core.bosatsu_lib"))
        )
        result <- emit(runner, root, "suite.pkg", "tests.c")
        _ = failure(result)
        _ = assert(
          result.stderr.contains(
            "Bosatsu/Prog is supplied by both prog.pkg and the toolchain core core_alpha 1.0.0"
          ),
          result.stderr
        )
      } yield ()
    }
  }

  // The Parser fixture graph, as bosatsu_import declares it: Parser has a
  // public edge to public_child, legacy unused-transitive-public edges to
  // common and legacy, and private edges to private_child, left and right,
  // which select shared 1.0.0 and 2.0.0 privately.
  private val parserGraph = List(
    "common" -> "1.0.0",
    "legacy" -> "1.0.0",
    "public_child" -> "1.0.0",
    "private_child" -> "1.0.0",
    "shared" -> "1.0.0",
    "shared" -> "2.0.0",
    "left" -> "1.0.0",
    "right" -> "1.0.0",
    "parser" -> "1.0.0"
  )
  private val scoreMain =
    """package Demo/Score
      |from Bosatsu/Prog import Main, pure
      |from Parser import parse_score
      |main = Main(_ -> match parse_score:
      |  case (a, b, c, d): pure(a.add(b).add(c).add(d)))
      |""".stripMargin

  private def identityJson(name: String, version: String): Json = Json.JObject(
    List(
      "name" -> Json.JString(name),
      "version" -> Json.JString(version)
    )
  )

  /** Copies the Parser graph, writes imports.json declaring every file of it by
    * SHA-256, and projects `parser.sig` the way bosatsu_import does.
    */
  private def parserImport(root: Path, runner: FileCommandRunner): IO[Unit] =
    for {
      entries <- parserGraph.traverse { case (name, version) =>
        IO.blocking {
          val file = s"$name-v$version.bosatsu_lib"
          val bytes = Files.readAllBytes(
            Paths.get("test_workspace/inspect_library", file)
          )
          Files.write(root.resolve(file), bytes)
          Json.JObject(
            List(
              "name" -> Json.JString(name),
              "version" -> Json.JString(version),
              "path" -> Json.JString(file),
              "hashes" -> Json.JArray(
                Vector(
                  Json.JString(
                    s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
                  )
                )
              )
            )
          )
        }
      }
      _ <- write(
        root,
        "imports.json",
        Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("1"),
              "libraries" -> Json.JArray(entries.toVector)
            )
          )
          .render
      )
      parserSha256 <- IO.blocking(
        Algo
          .hashBytes[Algo.Sha256](
            Files.readAllBytes(root.resolve("parser-v1.0.0.bosatsu_lib"))
          )
          .hex
      )
      inspected <- runner.run(
        root,
        List(
          "inspect-library",
          "--input",
          "parser-v1.0.0.bosatsu_lib",
          "--expected-name",
          "parser",
          "--expected-version",
          "1.0.0",
          "--expected-hash",
          s"sha256:$parserSha256",
          "--dependency-context",
          "imports.json",
          "--sig-out",
          "parser.sig"
        )
      )
      _ = success(inspected)
    } yield ()

  private def importRuntime(
      packages: List[String],
      roots: List[(String, String)]
  ): String =
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("2"),
          "kind" -> Json.JString("mixed"),
          "packages" -> Json.JArray(packages.map(Json.JString(_)).toVector),
          "scope_maps" -> Json.JArray(Vector.empty),
          "dependency_context" -> Json.JString("imports.json"),
          "toolchain_manifest" -> Json.JString("toolchain.json"),
          "externals" -> Json.JArray(Vector.empty),
          "core_library" -> Json.JString("core.bosatsu_lib"),
          "library_roots" -> Json.JArray(roots.map { case (name, version) =>
            identityJson(name, version)
          }.toVector)
        )
      )
      .render

  test(
    "groups compiled against an imported interface link to it through library_roots"
  ) {
    withRunner { (root, runner) =>
      def rejected(
          packages: List[String],
          roots: List[(String, String)]
      ): IO[String] =
        for {
          _ <- write(root, "runtime.json", importRuntime(packages, roots))
          result <- emitProgram(
            runner,
            root,
            "score.pkg",
            "Demo/Score",
            "program.c"
          )
          _ = failure(result)
          _ = assert(!Files.exists(root.resolve("program.c")))
        } yield result.stderr
      for {
        _ <- toolchainCore(root, runner, importedProgApi, "core.bosatsu_lib")
        _ <- parserImport(root, runner)
        _ <- compile(
          runner,
          root,
          "score",
          List("Score.bosatsu" -> scoreMain),
          List("core", "parser")
        )
        // Parser is the only library a group imports from directly. Its
        // closure stays in the dependency context, where Left and Right each
        // keep their own private release of Shared/Api.
        // Without the root, nothing provides Parser to the loose group.
        missing <- rejected(List("score.pkg"), Nil)
        _ = assert(
          missing.contains("score.pkg") && missing.contains("Parser"),
          missing
        )
        ambiguous <- rejected(
          List("score.pkg"),
          List("parser" -> "1.0.0", "shared" -> "1.0.0", "shared" -> "2.0.0")
        )
        _ = assert(
          ambiguous.contains(
            "Shared/Api is exported by both library shared 1.0.0 and library shared 2.0.0, " +
              "which loose bundles import directly"
          ),
          ambiguous
        )
        duplicate <- rejected(
          List("score.pkg"),
          List("parser" -> "1.0.0", "parser" -> "1.0.0")
        )
        _ = assert(
          duplicate.contains("duplicate identity in library_roots"),
          duplicate
        )
        undeclared <- rejected(
          List("score.pkg"),
          List("parser" -> "1.0.0", "absent" -> "1.0.0")
        )
        _ = assert(
          undeclared.contains("missing declared file for absent 1.0.0"),
          undeclared
        )
        _ <- compile(
          runner,
          root,
          "fake",
          List(
            "Fake.bosatsu" -> "package Parser\nexport parse_score\nparse_score = 1\n"
          ),
          Nil
        )
        shadowed <- rejected(
          List("score.pkg", "fake.pkg"),
          List("parser" -> "1.0.0")
        )
        _ = assert(
          shadowed.contains(
            "Parser is supplied by both fake.pkg and library parser 1.0.0"
          ),
          shadowed
        )
        _ <- write(
          root,
          "runtime.json",
          importRuntime(List("score.pkg"), List("parser" -> "1.0.0"))
        )
        program <- emitProgram(
          runner,
          root,
          "score.pkg",
          "Demo/Score",
          "program.c"
        )
        _ = success(program)
        code <- read(root, "program.c")
        // Both private releases contribute to the folded score (40 + 40 + 1 + 2).
        _ = assert(
          code.contains(
            "bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(83))"
          ),
          code
        )
        _ = assert(!code.contains("Parser_l_parse__score"), code)
        _ = assert(!code.contains("Shared_l_Api_l_pick"), code)
      } yield ()
    }
  }

  // `stand_user` recorded a public edge to `stand_dep` 1.0.0. Only 1.1.0 is
  // supplied, which the dependency context declares as standing in for it;
  // see LibraryInspectionFixtures.standIn.
  private val standMain =
    """package Demo/Stand
      |from Bosatsu/Prog import Main, pure
      |from Stand/User import total
      |main = Main(_ -> pure(total))
      |""".stripMargin

  test(
    "a group links to the release declared as standing in for the one its import recorded"
  ) {
    withRunner { (root, runner) =>
      def library(name: String, version: Version): (String, Array[Byte]) = {
        val (_, _, bytes, _) = LibraryInspectionFixtures.standIn(name, version)
        s"$name-v${version.render}.bosatsu_lib" -> bytes
      }
      val (userFile, userBytes) = library("stand_user", Version(1, 0, 0))
      val (depFile, depBytes) = library("stand_dep", Version(1, 1, 0))
      def sha256(bytes: Array[Byte]): String =
        s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
      def entry(
          name: String,
          version: String,
          file: String,
          bytes: Array[Byte],
          extra: List[(String, Json)]
      ): Json =
        Json.JObject(
          List(
            "name" -> Json.JString(name),
            "version" -> Json.JString(version),
            "path" -> Json.JString(file),
            "hashes" -> Json.JArray(Vector(Json.JString(sha256(bytes))))
          ) ::: extra
        )
      def imports(standsInFor: List[(String, Json)]): IO[Unit] =
        write(
          root,
          "imports.json",
          Json
            .JObject(
              List(
                "schema_version" -> Json.JNumberStr("1"),
                "libraries" -> Json.JArray(
                  Vector(
                    entry("stand_user", "1.0.0", userFile, userBytes, Nil),
                    entry("stand_dep", "1.1.0", depFile, depBytes, standsInFor)
                  )
                )
              )
            )
            .render
        )
      val claim =
        List("stands_in_for" -> Json.JArray(Vector(Json.JString("1.0.0"))))
      for {
        _ <- toolchainCore(root, runner, importedProgApi, "core.bosatsu_lib")
        _ <- IO.blocking {
          Files.write(root.resolve(userFile), userBytes)
          Files.write(root.resolve(depFile), depBytes)
        }
        _ <- imports(claim)
        inspected <- runner.run(
          root,
          List(
            "inspect-library",
            "--input",
            userFile,
            "--expected-name",
            "stand_user",
            "--expected-version",
            "1.0.0",
            "--expected-hash",
            sha256(userBytes),
            "--dependency-context",
            "imports.json",
            "--exact-dependencies",
            "--public-dependency",
            "stand_dep@1.1.0",
            "--sig-out",
            "stand_user.sig"
          )
        )
        _ = success(inspected)
        _ <- compile(
          runner,
          root,
          "stand",
          List("Stand.bosatsu" -> standMain),
          List("core", "stand_user")
        )
        _ <- write(
          root,
          "runtime.json",
          importRuntime(List("stand.pkg"), List("stand_user" -> "1.0.0"))
        )
        program <- emitProgram(
          runner,
          root,
          "stand.pkg",
          "Demo/Stand",
          "program.c"
        )
        _ = success(program)
        code <- read(root, "program.c")
        // The inlined first is 10 in the stand-in and 1 in the recorded release.
        _ = assert(
          code.contains(
            "bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(10))"
          ),
          code
        )
        _ = assert(!code.contains("Stand_l_User_l_total"), code)
        _ = assert(!code.contains("Stand_l_Dep_l_first"), code)
        // Without the claim, nothing answers the edge to 1.0.0.
        _ <- imports(Nil)
        _ <- IO.blocking(Files.delete(root.resolve("program.c")))
        unclaimed <- emitProgram(
          runner,
          root,
          "stand.pkg",
          "Demo/Stand",
          "program.c"
        )
        _ = failure(unclaimed)
        _ = assert(
          unclaimed.stderr.contains(
            "missing declared file for stand_dep 1.0.0 via stand_user 1.0.0 -> stand_dep 1.0.0; " +
              "stand_dep 1.1.0 is declared, but not as standing in for 1.0.0"
          ),
          unclaimed.stderr
        )
        _ = assert(!Files.exists(root.resolve("program.c")))
      } yield ()
    }
  }

  // A program built entirely from source groups: Bosatsu/Prog comes from a
  // loose group compiled from the toolchain's listed core source, the way a
  // bosatsu_packages group of Prog.bosatsu replaces @bosatsu_toolchains//:core.
  private val sourceMain =
    """package Demo/SourceMain
      |from Bosatsu/Prog import Main, pure
      |main = Main(_ -> pure(7))
      |""".stripMargin

  /** Compiles each (group, source, deps) in order, then Demo/SourceMain against
    * the "prog" group, and emits the program with each group's bundle labeled
    * //app:group.
    */
  private def sourceProgram(
      root: Path,
      runner: FileCommandRunner,
      groups: List[(String, String, List[String])],
      listed: List[(String, String)]
  ): IO[FileCommandRunner.Result] = {
    val names = "main" :: groups.map(_._1)
    for {
      _ <- write(root, "dependencies.json", emptyDependencyContext)
      _ <- write(root, "toolchain.json", toolchainWithSources(listed))
      _ <- groups.traverse_ { case (group, source, deps) =>
        compile(runner, root, group, List(group + ".bosatsu" -> source), deps)
      }
      _ <- compile(
        runner,
        root,
        "main",
        List("SourceMain.bosatsu" -> sourceMain),
        List("prog")
      )
      _ <- write(root, "runtime.json", coreRuntime(names.map(_ + ".pkg"), None))
      _ <- write(
        root,
        "labels.json",
        Json
          .JObject(
            List(
              "schema_version" -> Json.JNumberStr("1"),
              "implementations" -> Json.JArray(names.toVector.map { group =>
                Json.JObject(
                  List(
                    "path" -> Json.JString(group + ".pkg"),
                    "label" -> Json.JString("//app:" + group)
                  )
                )
              })
            )
          )
          .render
      )
      result <- runner.run(
        root,
        List(
          "emit-c",
          "--runtime-manifest",
          "runtime.json",
          "--implementation-labels",
          "labels.json",
          "--main-packages",
          "main.pkg",
          "--main-package",
          "Demo/SourceMain",
          "--out",
          "program.c"
        )
      )
    } yield result
  }

  test(
    "a loose Bosatsu/Prog compiled from the listed core source links to the runtime"
  ) {
    withRunner { (root, runner) =>
      for {
        program <- sourceProgram(
          root,
          runner,
          List(("prog", importedProgApi, Nil)),
          List("Bosatsu/Prog" -> importedProgApi)
        )
        _ = success(program)
        code <- read(root, "program.c")
        // The runtime implements the verified replacement's externals under
        // their standard header and C names, as it does core's.
        _ = assert(code.contains("#include \"" + progHeader + "\""), code)
        _ = assert(code.contains("bsts_glob_Bosatsu_l_Prog_l_pure("), code)
      } yield ()
    }
  }

  test(
    "a modified Bosatsu/Prog source is rejected and an unlisted one has no runtime binding"
  ) {
    withRunner { (root, runner) =>
      val modified = importedProgApi + "# modified\n"
      def sha256(text: String): String =
        Algo.hashBytes[Algo.Sha256](text.getBytes(StandardCharsets.UTF_8)).hex
      for {
        rejected <- sourceProgram(
          root,
          runner,
          List(("prog", modified, Nil)),
          List("Bosatsu/Prog" -> importedProgApi)
        )
        _ = failure(rejected)
        _ = assert(
          rejected.stderr.contains(
            s"Bosatsu/Prog in prog.pkg (//app:prog) is not the toolchain's core source: it was compiled " +
              s"from sha256:${sha256(modified)}, and the toolchain manifest lists sha256:${sha256(importedProgApi)}"
          ),
          rejected.stderr
        )
        _ = assert(!Files.exists(root.resolve("program.c")))
        // With no listed replacement, the runtime does not implement this
        // Prog, so its externals have no binding.
        unlisted <- sourceProgram(
          root,
          runner,
          List(("prog", importedProgApi, Nil)),
          Nil
        )
        _ = failure(unlisted)
        _ = assert(
          unlisted.stderr.contains(
            "missing native binding for Bosatsu/Prog::pure"
          ),
          unlisted.stderr
        )
        _ = assert(!Files.exists(root.resolve("program.c")))
      } yield ()
    }
  }

  test(
    "a core source replacement links to the runtime only if its imports are verified replacements too"
  ) {
    withRunner { (root, runner) =>
      val helper = "package Demo/Helper\nexport one\none = 1\n"
      val progWithHelper = importedProgApi
        .replace(
          "export Prog,",
          "from Demo/Helper import one\nexport two, Prog,"
        ) + "two = add(one, 1)\n"
      val groups =
        List(("helper", helper, Nil), ("prog", progWithHelper, List("helper")))
      for {
        // Bosatsu/Prog is the listed source, but Demo/Helper, which it
        // imports, is not, so the runtime's Prog C may not match it.
        rejected <- sourceProgram(
          root,
          runner,
          groups,
          List("Bosatsu/Prog" -> progWithHelper)
        )
        _ = failure(rejected)
        _ = assert(
          rejected.stderr.contains(
            "the runtime implements the externals of Bosatsu/Prog, a core source replacement, only beside the " +
              "release's own sources, but it imports Demo/Helper from loose member Demo/Helper, which is not a " +
              "verified core source"
          ),
          rejected.stderr
        )
        _ = assert(!Files.exists(root.resolve("program.c")))
        // Listing the helper's exact source too makes the whole closure the
        // release's own.
        accepted <- sourceProgram(
          root,
          runner,
          groups,
          List("Bosatsu/Prog" -> progWithHelper, "Demo/Helper" -> helper)
        )
        _ = success(accepted)
        code <- read(root, "program.c")
        _ = assert(code.contains("#include \"" + progHeader + "\""), code)
      } yield ()
    }
  }

  test(
    "a group compiled against another core interface is stale against the selected core"
  ) {
    withRunner { (root, runner) =>
      val widened = importedProgApi.replace(
        "export Prog,",
        "export extra, Prog,"
      ) + "extra = 1\n"
      for {
        _ <- toolchainCore(
          root,
          runner,
          importedProgApi,
          "old-core.bosatsu_lib"
        )
        _ <- compile(
          runner,
          root,
          "suite",
          List("CoreSuite.bosatsu" -> coreSuite),
          List("core")
        )
        // The selected core exports one more value from Bosatsu/Prog.
        _ <- toolchainCore(root, runner, widened, "core.bosatsu_lib")
        _ <- write(
          root,
          "runtime.json",
          coreRuntime(List("suite.pkg"), Some("core.bosatsu_lib"))
        )
        result <- emit(runner, root, "suite.pkg", "tests.c")
        _ = failure(result)
        _ = assert(
          result.stderr.contains(
            "stale interface for Bosatsu/Prog in suite.pkg"
          ),
          result.stderr
        )
      } yield ()
    }
  }

  test(
    "implementation labels name both owners of a duplicate package and the searched bundle"
  ) {
    withRunner { (root, runner) =>
      val dup = "package Demo/Dup\nexport value\nvalue = 1\n"
      def labels(entries: (String, String)*): String = Json
        .JObject(
          List(
            "schema_version" -> Json.JNumberStr("1"),
            "implementations" -> Json.JArray(entries.toVector.map {
              case (path, label) =>
                Json.JObject(
                  List(
                    "path" -> Json.JString(path),
                    "label" -> Json.JString(label)
                  )
                )
            })
          )
        )
        .render
      def emitLabeled(selected: String) =
        runner.run(
          root,
          List(
            "emit-c",
            "--runtime-manifest",
            "runtime.json",
            "--implementation-labels",
            "labels.json",
            "--test-packages",
            selected,
            "--out",
            "tests.c"
          )
        )
      for {
        _ <- compile(runner, root, "one", List("One.bosatsu" -> dup), Nil)
        _ <- compile(runner, root, "two", List("Two.bosatsu" -> dup), Nil)
        _ <- compile(
          runner,
          root,
          "empty",
          List("NoTests.bosatsu" -> noTests),
          Nil
        )
        _ <- manifest(root, List("one.pkg", "two.pkg"), Nil)
        _ <- write(
          root,
          "labels.json",
          labels("one.pkg" -> "//dup:one", "two.pkg" -> "//dup:two")
        )
        duplicate <- emitLabeled("one.pkg")
        _ = failure(duplicate)
        _ = assert(
          duplicate.stderr.contains(
            "duplicate implementation of Demo/Dup in one.pkg (//dup:one) and two.pkg (//dup:two)"
          ),
          duplicate.stderr
        )
        _ <- write(root, "labels.json", labels("one.pkg" -> "//dup:one"))
        missing <- emitLabeled("one.pkg")
        _ = failure(missing)
        _ = assert(
          missing.stderr.contains(
            "invalid implementation label map labels.json: missing labels for: two.pkg"
          ),
          missing.stderr
        )
        _ <- manifest(root, List("empty.pkg"), Nil)
        _ <- write(root, "labels.json", labels("empty.pkg" -> "//pkg:empty"))
        empty <- emitLabeled("empty.pkg")
        _ = failure(empty)
        _ = assert(
          empty.stderr.contains("no tests found in empty.pkg (//pkg:empty)"),
          empty.stderr
        )
        aliased <- runner.run(
          root,
          List(
            "emit-c",
            "--runtime-manifest",
            "runtime.json",
            "--implementation-labels",
            "labels.json",
            "--test-packages",
            "empty.pkg",
            "--out",
            "labels.json"
          )
        )
        _ = failure(aliased)
        _ = assert(
          aliased.stderr.contains("output labels.json is also a runtime input"),
          aliased.stderr
        )
      } yield ()
    }
  }
}
