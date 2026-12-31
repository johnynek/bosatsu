package dev.bosatsu

import dev.bosatsu.matchless.LocalPassOptions
import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Chain, Ior, NonEmptyList}
import cats.implicits._
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.tool.{
  CliException,
  LocalRuntime,
  LocalRuntimeManifest,
  MixedCompilationSource,
  MixedScopeKey,
  PackageBindings
}
import dev.bosatsu.library.{
  DecodedLibrary,
  DecodedLibraryWithDeps,
  Library,
  LibraryIdentity,
  LibraryInspectionFixtures,
  Name,
  Version,
  libraryIdentityOrdering,
  VerifiedLibraryGraph
}
import dev.bosatsu.tool.LibraryInspection
import dev.bosatsu.hashing.{Algo, HashValue}
import scala.collection.immutable.{SortedMap, SortedSet}

/** Exercise the same file decoder on the JVM and Scala.js. The in-memory
  * filesystem contains only the listed bytes: it cannot discover other inputs.
  */
class LocalRuntimeScopeTest extends munit.FunSuite {
  private type Result[A] = Either[Throwable, A]
  private type Path = Chain[String]
  private val memory = MemoryMain.memoryPlatformIO[Result]
  private val platform = memory
  import platform.canPromiseF
  private val manifestPath = Chain.one("runtime.json")
  private def file(name: String): Path =
    Chain.fromSeq(name.split("/", -1).toIndexedSeq)
  private def wire(name: String): proto.Package =
    proto.Package(strings = List(name), packageName = 1)
  private def bundle(packs: proto.Package*): MemoryMain.FileContent =
    MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(proto.Packages(packs.toList))
    )
  private def graph(files: String*): String =
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "kind" -> Json.JString("local"),
          "packages" -> Json.JArray(files.map(Json.JString(_)).toVector),
          "externals" -> Json.JArray(Vector.empty)
        )
      )
      .render

  private def scopeAssociation(bundle: String): Json = Json.JObject(
    List(
      "bundle" -> Json.JString(bundle),
      "scope_map" -> Json.JString("gen/member.scope-map.json"),
      "direct_interfaces" -> Json.JArray(
        Vector(Json.JString("gen/api.bosatsig"))
      )
    )
  )

  private def mixedAssociation(
      bundle: String,
      scopeMap: String,
      directInterfaces: List[String]
  ): Json =
    Json.JObject(
      List(
        "bundle" -> Json.JString(bundle),
        "scope_map" -> Json.JString(scopeMap),
        "direct_interfaces" -> Json.JArray(
          directInterfaces.map(Json.JString(_)).toVector
        )
      )
    )

  private def mixedRuntimeJson(
      packages: List[String],
      associations: List[Json],
      dependencyContext: String
  ): String = Json
    .JObject(
      List(
        "schema_version" -> Json.JNumberStr("2"),
        "kind" -> Json.JString("mixed"),
        "packages" -> Json.JArray(packages.map(Json.JString(_)).toVector),
        "scope_maps" -> Json.JArray(associations.toVector),
        "dependency_context" -> Json.JString(dependencyContext),
        "toolchain_manifest" -> Json.JString("toolchain.json"),
        "externals" -> Json.JArray(Vector.empty)
      )
    )
    .render

  private val minimalToolchain =
    s"""{"schema_version":1,"compiler":{"uri":"unused","sha256":"${"0" * 64}"},"core":{"library_name":"core_alpha","version":"1.0.0","uri":"unused","sha256":"${"0" * 64}"},"c_runtime":{"uri":"unused","sha256":"${"0" * 64}"}}"""

  private def scopeMapJson(
      members: List[String],
      dependencies: List[Json],
      imports: List[Json],
      bindings: List[Json]
  ): String = Json
    .JObject(
      List(
        "schema_version" -> Json.JNumberStr("1"),
        "members" -> Json.JArray(members.map(Json.JString(_)).toVector),
        "dependencies" -> Json.JArray(dependencies.toVector),
        "imports" -> Json.JArray(imports.toVector),
        "bindings" -> Json.JArray(bindings.toVector)
      )
    )
    .render

  private def scopeJson(scope: PackageBindings.Scope): Json = scope match {
    case PackageBindings.Scope.Member(member) =>
      Json.JObject(
        List(
          "kind" -> Json.JString("member"),
          "package" -> Json.JString(member.asString)
        )
      )
    case PackageBindings.Scope.Local(name) =>
      Json.JObject(
        List(
          "kind" -> Json.JString("local-signature"),
          "package" -> Json.JString(name.asString)
        )
      )
    case PackageBindings.Scope.Library((name, version)) =>
      Json.JObject(
        List(
          "kind" -> Json.JString("library"),
          "identity" -> Json.JObject(
            List(
              "name" -> Json.JString(name.name),
              "version" -> Json.JString(version.render)
            )
          )
        )
      )
    case PackageBindings.Scope.Predef =>
      Json.JObject(List("kind" -> Json.JString("predef")))
  }

  private def dependencyJson(
      from: PackageBindings.Scope,
      packageName: String,
      to: PackageBindings.Scope
  ): Json = Json.JObject(
    List(
      "from" -> scopeJson(from),
      "package" -> Json.JString(packageName),
      "to" -> scopeJson(to)
    )
  )

  private def bindingJson(
      referrer: PackageBindings.Scope,
      packageName: String,
      provider: PackageBindings.Scope,
      signaturePath: String
  ): Json = Json.JObject(
    List(
      "referrer" -> scopeJson(referrer),
      "package" -> Json.JString(packageName),
      "provider" -> scopeJson(provider),
      "interface_path" -> Json.JString(signaturePath)
    )
  )

  private def libraryIdentityJson(identity: LibraryIdentity): Json =
    Json.JObject(
      List(
        "name" -> Json.JString(identity._1.name),
        "version" -> Json.JString(identity._2.render)
      )
    )

  private def mainScopeMaps: Vector[Json] =
    Vector(scopeAssociation("gen/main.bosatsu_package"))

  private def mixedGraph(
      scopeMaps: Vector[Json],
      extraFields: List[(String, Json)],
      nativeProviders: Vector[Json]
  ): String =
    Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("2"),
          "kind" -> Json.JString("mixed"),
          "packages" -> Json.JArray(
            Vector(
              Json.JString("gen/main.bosatsu_package"),
              Json.JString("gen/prog.bosatsu_package")
            )
          ),
          "scope_maps" -> Json.JArray(scopeMaps),
          "dependency_context" -> Json.JString("gen/dependencies.json"),
          "toolchain_manifest" -> Json.JString("gen/toolchain.json"),
          "native_providers" -> Json.JArray(nativeProviders),
          "externals" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "scope" -> Json.JObject(
                    List(
                      "kind" -> Json.JString("member"),
                      "package" -> Json.JString("Bosatsu/Prog")
                    )
                  ),
                  "package" -> Json.JString("Bosatsu/Prog"),
                  "symbols" -> Json.JArray(Vector(Json.JString("run_main")))
                )
              )
            )
          ),
          "matched_sources" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "bundle" -> Json.JString("gen/prog.bosatsu_package"),
                  "package" -> Json.JString("Bosatsu/Prog"),
                  "source" -> Json.JString("test_workspace/Prog.bosatsu")
                )
              )
            )
          ),
          "runtime_archive" -> Json.JString("c_runtime/libbosatsu.a"),
          "advertised_runtime_hash" -> Json.JString("sha256:" + ("0" * 64))
        ) ++ extraFields
      )
      .render

  private def nativeProvider(
      implementation: String,
      sha256: String,
      header: String,
      cSymbol: Option[String],
      symbolName: String
  ): Json = Json.JObject(
    List(
      "scope" -> Json.JObject(
        List(
          "kind" -> Json.JString("member"),
          "package" -> Json.JString("Bosatsu/Prog")
        )
      ),
      "package" -> Json.JString("Bosatsu/Prog"),
      "implementation" -> Json.JString(implementation),
      "sha256" -> Json.JString(sha256),
      "header" -> Json.JString(header),
      "symbols" -> Json.JArray(
        Vector(
          Json.JObject(
            List("name" -> Json.JString(symbolName)) :::
              cSymbol.toList.map(value => "c_symbol" -> Json.JString(value))
          )
        )
      )
    )
  )

  private def state(
      json: String,
      files: Seq[(String, MemoryMain.FileContent)]
  ): MemoryMain.State = {
    val initial = MemoryMain.State.empty
      .withFile(manifestPath, MemoryMain.FileContent.Str(json))
      .get
    files.foldLeft(initial) { case (acc, (name, contents)) =>
      acc.withFile(file(name), contents).get
    }
  }

  private def load(
      json: String,
      files: (String, MemoryMain.FileContent)*
  ): Result[LocalRuntime[Path]] =
    LocalRuntimeManifest
      .read(platform, manifestPath)
      .flatMap(LocalRuntime.load(platform, _))
      .runA(state(json, files))

  private def readManifest(json: String): Result[LocalRuntimeManifest[Path]] =
    LocalRuntimeManifest.read(platform, manifestPath).runA(state(json, Nil))

  private def jsonObject(text: String): Json.JObject =
    Json.parserFile.parseAll(text) match {
      case Right(obj: Json.JObject) => obj
      case other => fail(s"expected a JSON object, found $other")
    }

  private def checked[A](result: Result[A]): A =
    result.fold(err => fail(err.getMessage), identity)

  private def compilePackage(
      source: String,
      interfaces: List[Package.Interface]
  ): Package.Compiled = {
    val parsed = Parser.unsafeParse(Package.parser, source)
    val result = Par.noParallelism {
      PackageMap.typeCheckParsed(
        NonEmptyList.one((("local-runtime", LocationMap(source)), parsed)),
        interfaces,
        "<predef>",
        CompileOptions.Default
      )
    }
    val packages = result match {
      case Ior.Left(errors) =>
        fail(errors.toList.mkString("typecheck failed: ", ", ", ""))
      case Ior.Right(value)   => value
      case Ior.Both(_, value) => value
    }
    packages.toMap(parsed.name)
  }

  private def rejects[A](result: Result[A], expected: String*): Unit = {
    val msg = result.swap.toOption
      .getOrElse(
        fail(
          s"accepted an invalid runtime scope; expected ${expected.mkString(", ")}"
        )
      )
      .getMessage
    expected.foreach(s => assert(msg.contains(s), msg))
  }

  private lazy val mixedInspectionInputs =
    LibraryInspectionFixtures.generatedFiles.map { file =>
      val contents =
        if (file.path.endsWith("mixed-scope-context.json"))
          MemoryMain.FileContent.Str(
            new String(file.bytes, java.nio.charset.StandardCharsets.UTF_8)
          )
        else MemoryMain.FileContent.Bytes(Bytes.copyFromArray(file.bytes))
      file.path -> contents
    }

  private def verifiedFixtureGraph(
      roots: NonEmptyList[LibraryIdentity]
  ): (
      VerifiedLibraryGraph[Path],
      SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]]
  ) = {
    val fixtureState = state("{}", mixedInspectionInputs)
    val context = checked(
      LibraryInspection
        .readDependencyContext(
          platform,
          file("test_workspace/inspect_library/mixed-scope-context.json")
        )
        .runA(fixtureState)
    )
    val graph = checked(
      VerifiedLibraryGraph
        .verifyDeclaredRoots(platform, roots, context)
        .runA(fixtureState)
    )
    val decoded = checked(
      DecodedLibraryWithDeps
        .decodeVerifiedGraphWithLibraries[MemoryMain.StateF[Result]](graph)
        .runA(fixtureState)
    )._2
    graph -> decoded
  }

  test(
    "source-free decode retains per-file membership and adds the builtin Predef implementation once"
  ) {
    val first = "snow 雪.pkg"
    val second = "dep.pkg"
    val input = List(
      first -> bundle(wire("Demo/Z"), wire("Demo/A")),
      second -> bundle(wire("Dep"))
    )
    val scope = checked(load(graph(second, first, second), input*))
    val names = scope.members.view.mapValues(_.toList.map(_.asString)).toMap
    assertEquals(
      names,
      Map(file(first) -> List("Demo/A", "Demo/Z"), file(second) -> List("Dep"))
    )
    assertEquals(
      scope.packages.toMap.keysIterator.map(_.asString).toList,
      List("Bosatsu/Predef", "Demo/A", "Demo/Z", "Dep")
    )
    assertEquals(
      scope.packages.toMap(PackageName.PredefName).lets.size,
      PackageMap.predefCompiled.lets.size
    )
    assert(scope.hasBinding(PackageName.PredefName, Identifier.Name("add")))
    assert(!scope.hasBinding(PackageName.parts("Dep"), Identifier.Name("add")))
    val reordered = checked(load(graph(first, second), input.reverse*))
    assertEquals(reordered.members, scope.members)
  }

  test(
    "mixed manifests retain declared scopes, matched sources, components and scoped externals"
  ) {
    val implementation = Bytes.fromUTF8String("native run_main implementation")
    val implementationHash = Algo.hash[Algo.Sha256](implementation).hex
    val manifest = checked(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider(
              "native/run_main.c",
              implementationHash,
              "native.h",
              Some("native_run_main"),
              "run_main"
            )
          )
        )
      )
    )
    val mixed = manifest match {
      case mixed: LocalRuntimeManifest.Mixed[Path] => mixed
      case _ => fail("expected a mixed manifest")
    }
    assertEquals(
      manifest.packages.toList,
      List(file("gen/main.bosatsu_package"), file("gen/prog.bosatsu_package"))
    )
    assertEquals(
      mixed.scopeMaps(file("gen/main.bosatsu_package")).scopeMap,
      file("gen/member.scope-map.json")
    )
    assertEquals(
      mixed.scopeMaps(file("gen/main.bosatsu_package")).directInterfaces,
      List(file("gen/api.bosatsig"))
    )
    assertEquals(mixed.dependencyContext, file("gen/dependencies.json"))
    assertEquals(mixed.toolchainManifest, Some(file("gen/toolchain.json")))
    val owner = PackageBindings.PackageOwner(
      PackageBindings.Scope.Member(PackageName.parts("Bosatsu/Prog")),
      PackageName.parts("Bosatsu/Prog")
    )
    assertEquals(
      mixed.externals(owner).map(_.sourceCodeRepr).toList,
      List("run_main")
    )
    val provider = mixed.nativeProviders(owner)
    assertEquals(provider.implementation, file("native/run_main.c"))
    assertEquals(provider.sha256.hex, implementationHash)
    assertEquals(provider.header, "native.h")
    assertEquals(
      provider.symbols(Identifier.Name("run_main")),
      Some("native_run_main")
    )
    assertEquals(
      mixed.matchedSources,
      List(
        LocalRuntimeManifest.MatchedSource(
          file("gen/prog.bosatsu_package"),
          PackageName.parts("Bosatsu/Prog"),
          file("test_workspace/Prog.bosatsu")
        )
      )
    )
    assertEquals(mixed.runtimeArchive, Some(file("c_runtime/libbosatsu.a")))
    assertEquals(mixed.advertisedRuntimeHash, Some("sha256:" + ("0" * 64)))
  }

  test(
    "native implementation pins are checked against the bytes read by the mixed loader"
  ) {
    val bytes = Bytes.fromUTF8String("native provider bytes")
    val hash = Algo.hash[Algo.Sha256](bytes)
    val parsed = checked(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider(
              "native/provider.c",
              hash.hex,
              "native.h",
              None,
              "run_main"
            )
          )
        )
      )
    )
    val providers = parsed match {
      case mixed: LocalRuntimeManifest.Mixed[Path] => mixed.nativeProviders
      case _ => fail("expected a mixed manifest")
    }
    val input = "native/provider.c" -> MemoryMain.FileContent.Bytes(bytes)
    val verified = LocalRuntime
      .verifyNativeProviders(platform, providers)
      .runA(state("{}", List(input)))
    val checkedProviders = checked(verified)
    assertEquals(
      checkedProviders.iterator.map { case (owner, provider) =>
        owner -> provider.identity
      }.toMap,
      providers.iterator.map { case (owner, provider) =>
        owner -> provider.sha256
      }.toMap
    )
    assertEquals(checkedProviders.head._2.header, providers.head._2.header)
    assertEquals(checkedProviders.head._2.symbols, providers.head._2.symbols)

    val secondOwner = PackageBindings.PackageOwner(
      PackageBindings.Scope.Member(PackageName.parts("Demo/Native")),
      PackageName.parts("Demo/Native")
    )
    val sharedPath = providers.updated(secondOwner, providers.head._2)
    val checkedShared = checked(
      LocalRuntime
        .verifyNativeProviders(platform, sharedPath)
        .runA(state("{}", List(input)))
    )
    assertEquals(
      checkedShared.keysIterator.toList,
      sharedPath.keysIterator.toList
    )
    assert(checkedShared.valuesIterator.forall(_.identity.hex == hash.hex))

    val owner = providers.head._1
    val wrongPin = providers.updated(
      owner,
      providers(owner).copy(sha256 = HashValue("0" * 64))
    )
    rejects(
      LocalRuntime
        .verifyNativeProviders(platform, wrongPin)
        .runA(state("{}", List(input))),
      "native implementation SHA-256 mismatch",
      "native/provider.c"
    )
    rejects(
      LocalRuntime
        .verifyNativeProviders(platform, providers)
        .runA(state("{}", Nil)),
      "cannot read native implementation",
      "native/provider.c"
    )
  }

  test(
    "mixed native provider records reject invalid headers, C names, and duplicate owners"
  ) {
    val hash = "a" * 64
    rejects(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider("native.c", hash, "../native.h", None, "run_main")
          )
        )
      ),
      "header basename"
    )
    rejects(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider(
              "native.c",
              hash,
              "native.h",
              Some("bad-name"),
              "run_main"
            )
          )
        )
      ),
      "valid C identifier"
    )
    // Keywords from each C standard, through C23, cannot name a function.
    List(
      "int",
      "return",
      "_Bool",
      "_Static_assert",
      "bool",
      "nullptr",
      "typeof"
    ).foreach { keyword =>
      rejects(
        readManifest(
          mixedGraph(
            mainScopeMaps,
            Nil,
            Vector(
              nativeProvider(
                "native.c",
                hash,
                "native.h",
                Some(keyword),
                "run_main"
              )
            )
          )
        ),
        "not a C keyword"
      )
    }
    // Names that only contain a keyword, or differ in case, remain valid.
    List("integer", "Int", "_int", "return_value", "bool_impl").foreach { name =>
      checked(
        readManifest(
          mixedGraph(
            mainScopeMaps,
            Nil,
            Vector(
              nativeProvider(
                "native.c",
                hash,
                "native.h",
                Some(name),
                "run_main"
              )
            )
          )
        )
      )
    }
    rejects(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider("native.c", "x" * 64, "native.h", None, "run_main")
          )
        )
      ),
      "string parser error"
    )
    rejects(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider("first.c", hash, "native.h", None, "run_main"),
            nativeProvider("second.c", hash, "native.h", None, "run_main")
          )
        )
      ),
      "duplicate native provider"
    )
    rejects(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          Nil,
          Vector(
            nativeProvider("native.c", hash, "native.h", None, "not_declared")
          )
        )
      ),
      "maps undeclared external symbols",
      "not_declared"
    )
  }

  test(
    "mixed loader authenticates roots and keeps each member's checked library context"
  ) {
    val selected = List(
      LibraryInspectionFixtures.parsedLibraries.find(_._2.name == "common").get,
      LibraryInspectionFixtures.parsedLibraries.find(_._2.name == "legacy").get
    ).map { case (path, library, bytes, hashes) =>
      (
        path,
        library,
        bytes,
        hashes,
        Name(library.name) -> Library.getVersion(library).get
      )
    }
    val context = LibraryInspection.DependencyContext(selected.map {
      case (path, _, _, hashes, identity) =>
        LibraryInspection.DeclaredLibraryFile(
          identity._1,
          identity._2,
          file(path),
          hashes,
          Nil
        )
    })
    val contextJson = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "libraries" -> Json.JArray(selected.map {
            case (path, _, _, hashes, identity) =>
              Json.JObject(
                List(
                  "name" -> Json.JString(identity._1.name),
                  "version" -> Json.JString(identity._2.render),
                  "path" -> Json.JString(path),
                  "hashes" -> Json.JArray(hashes.map(Json.JString(_)).toVector)
                )
              )
          }.toVector)
        )
      )
      .render
    val libraryFiles = selected.map { case (path, _, bytes, _, _) =>
      path -> MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes))
    }
    val graphState = state(
      "{}",
      libraryFiles :+ ("deps.json" -> MemoryMain.FileContent.Str(contextJson))
    )
    val roots = NonEmptyList.fromList(selected.map(_._5)).get
    val graph = checked(
      VerifiedLibraryGraph
        .verifyDeclaredRoots(platform, roots, context)
        .runA(graphState)
    )
    val decoded = checked(
      DecodedLibraryWithDeps
        .decodeVerifiedGraphWithLibraries[MemoryMain.StateF[Result]](graph)
        .runA(graphState)
    )._2
    val pathText: Path => String = path => platform.pathToString(path)

    val members = List(
      ("Demo/CommonClient", "common.pkg", "common_value"),
      ("Demo/LegacyClient", "legacy.pkg", "legacy_value")
    )
    val scopedInputs = members.zip(selected).map {
      case (
            (memberText, bundlePath, importedName),
            (_, library, _, _, identity)
          ) =>
        val member = PackageName.parts(memberText)
        val iface = ProtoConverter
          .interfacesFromProto(proto.Interfaces(library.exportedIfaces))
          .get
          .head
        val digest = PackageSignatures.interfaceDigest(iface).get
        val compiled = compilePackage(
          s"package ${member.asString}\nfrom ${iface.name.asString} import $importedName\n" +
            s"export result\nresult = $importedName\n",
          List(iface)
        )
        val requirement = PackageSignatures.MemberRequirements(
          member,
          List(
            PackageSignatures.RequirementBinding(
              PackageBindings.Scope.Member(member),
              iface.name,
              PackageBindings.Scope.Library(identity)
            )
          ),
          List(digest)
        )
        val wireBundle = proto.Packages(
          List(ProtoConverter.packageToProto(compiled).get),
          buildRequirements = Some(
            PackageSignatures.scopedRequirementsToProto(List(requirement)).get
          )
        )
        val prefix = if (bundlePath == "common.pkg") "common" else "legacy"
        val signaturePath = s"$prefix.sig"
        val exposurePath = s"$prefix.index.json"
        val scopeMapPath = s"$prefix.scope.json"
        val publicIndex = LibraryInspection
          .publicIndex(graph, decoded, List(identity), pathText)
          .fold(error => fail(error), value => value)
        val signature =
          LibraryInspection.signatureProjection(decoded(identity)).get
        val libraryScope = PackageBindings.Scope.Library(identity)
        val scopeMap = scopeMapJson(
          List(member.asString),
          List(
            dependencyJson(
              PackageBindings.Scope.Member(member),
              iface.name.asString,
              libraryScope
            )
          ),
          List(
            Json.JObject(
              List(
                "identity" -> libraryIdentityJson(identity),
                "signature_path" -> Json.JString(signaturePath),
                "exposures_path" -> Json.JString(exposurePath)
              )
            )
          ),
          List(
            bindingJson(
              PackageBindings.Scope.Member(member),
              iface.name.asString,
              libraryScope,
              signaturePath
            )
          )
        )
        val association =
          mixedAssociation(bundlePath, scopeMapPath, List(signaturePath))
        val files = List(
          bundlePath -> MemoryMain.FileContent
            .Bytes(Bytes.fromMessage(wireBundle)),
          scopeMapPath -> MemoryMain.FileContent.Str(scopeMap),
          signaturePath -> MemoryMain.FileContent
            .Bytes(Bytes.fromMessage(signature)),
          exposurePath -> MemoryMain.FileContent.Str(publicIndex.toJson.render)
        )
        (member, identity, association, files)
    }
    val plainName = PackageName.parts("Demo/Plain")
    val plainBundle = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(proto.Packages(List(wire(plainName.asString))))
    )
    val packages = List("common.pkg", "legacy.pkg", "plain.pkg")
    val files = libraryFiles ::: List(
      "deps.json" -> MemoryMain.FileContent.Str(contextJson),
      "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
      "plain.pkg" -> plainBundle
    ) ::: scopedInputs.flatMap(_._4)
    val runtime = checked(
      load(
        mixedRuntimeJson(packages, scopedInputs.map(_._3), "deps.json"),
        files*
      )
    )

    assertEquals(
      runtime.members(file("common.pkg")).toList,
      List(PackageName.parts(members.head._1))
    )
    assertEquals(
      runtime.members(file("legacy.pkg")).toList,
      List(PackageName.parts(members(1)._1))
    )
    assertEquals(runtime.members(file("plain.pkg")).toList, List(plainName))
    val checkedMixed = runtime.mixed.get
    scopedInputs.foreach { case (member, identity, _, _) =>
      assert(
        checkedMixed
          .memberContexts(member)
          .exists(binding =>
            binding.owner.scope == PackageBindings.Scope.Library(identity)
          )
      )
      assert(checkedMixed.decodedLibraries.contains(identity))
    }
    assertEquals(checkedMixed.graph.get.identities, selected.map(_._5))
    assertEquals(
      runtime.packages.toMap.keysIterator.map(_.asString).toList,
      List("Bosatsu/Predef", members.head._1, members(1)._1, plainName.asString)
    )

    val reversedContext = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "libraries" -> Json.JArray(selected.reverse.map {
            case (path, _, _, hashes, identity) =>
              Json.JObject(
                List(
                  "name" -> Json.JString(identity._1.name),
                  "version" -> Json.JString(identity._2.render),
                  "path" -> Json.JString(path),
                  "hashes" -> Json.JArray(hashes.map(Json.JString(_)).toVector)
                )
              )
          }.toVector)
        )
      )
      .render
    val reorderedFiles = files.filterNot(_._1 == "deps.json") :+
      ("deps.json" -> MemoryMain.FileContent.Str(reversedContext))
    val reordered = checked(
      load(
        mixedRuntimeJson(
          packages.reverse,
          scopedInputs.reverse.map(_._3),
          "deps.json"
        ),
        reorderedFiles*
      )
    )
    assertEquals(reordered.members, runtime.members)
    assertEquals(
      reordered.packages.toMap.keysIterator.toList,
      runtime.packages.toMap.keysIterator.toList
    )
    assertEquals(
      reordered.mixed.get.memberContexts.map { case (name, bindings) =>
        name -> bindings.map(_.owner)
      },
      checkedMixed.memberContexts.map { case (name, bindings) =>
        name -> bindings.map(_.owner)
      }
    )
  }

  test(
    "mixed library composition resolves only authenticated direct providers"
  ) {
    val parentIdentity = Name("parent") -> Version(1, 0, 0)
    val (verified, decoded) =
      verifiedFixtureGraph(NonEmptyList.one(parentIdentity))
    val parent = decoded(parentIdentity)
    val parentInterface =
      parent.interfaces.find(_.name == PackageName.parts("Parent")).get
    val member = PackageName.parts("Demo/ParentClient")
    val compiled = compilePackage(
      "package Demo/ParentClient\nfrom Parent import total\nexport result\nresult = total\n",
      List(parentInterface)
    )
    val requirement = PackageSignatures.MemberRequirements(
      member,
      List(
        PackageSignatures.RequirementBinding(
          PackageBindings.Scope.Member(member),
          parentInterface.name,
          PackageBindings.Scope.Library(parentIdentity)
        )
      ),
      List(PackageSignatures.interfaceDigest(parentInterface).get)
    )
    val bundle = proto.Packages(
      List(ProtoConverter.packageToProto(compiled).get),
      buildRequirements =
        Some(PackageSignatures.scopedRequirementsToProto(List(requirement)).get)
    )
    val pathText: Path => String = path => platform.pathToString(path)
    val publicIndex = LibraryInspection
      .publicIndex(
        verified,
        decoded,
        verified.identities,
        pathText
      )
      .fold(error => fail(error), identity)
    val signature = LibraryInspection.signatureProjection(parent).get
    val libraryScope = PackageBindings.Scope.Library(parentIdentity)
    val imports = List(
      Json.JObject(
        List(
          "identity" -> libraryIdentityJson(parentIdentity),
          "signature_path" -> Json.JString("parent.sig"),
          "exposures_path" -> Json.JString("parent.index.json")
        )
      )
    )
    val scopeMap = scopeMapJson(
      List(member.asString),
      List(
        dependencyJson(
          PackageBindings.Scope.Member(member),
          "Parent",
          libraryScope
        )
      ),
      imports,
      List(
        bindingJson(
          PackageBindings.Scope.Member(member),
          "Parent",
          libraryScope,
          "parent.sig"
        )
      )
    )
    val fixtureFiles = mixedInspectionInputs ::: List(
      "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
      "client.pkg" -> MemoryMain.FileContent.Bytes(Bytes.fromMessage(bundle)),
      "client.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
      "parent.sig" -> MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(signature)
      ),
      "parent.index.json" -> MemoryMain.FileContent.Str(
        publicIndex.toJson.render
      )
    )
    val runtime = checked(
      load(
        mixedRuntimeJson(
          List("client.pkg"),
          List(
            mixedAssociation(
              "client.pkg",
              "client.scope.json",
              List("parent.sig")
            )
          ),
          "test_workspace/inspect_library/mixed-scope-context.json"
        ),
        fixtureFiles*
      )
    )

    Par.withEC {
      import MixedCompilationSource.compilationSource
      val namespace = CompilationSource.namespace(runtime.mixed.get)
      val sharedApi = PackageName.parts("Shared/Api")
      val sharedV1 = Name("shared") -> Version(1, 0, 0)
      val sharedV2 = Name("shared") -> Version(2, 0, 0)
      val helper = Name("helper") -> Version(1, 0, 0)
      assertEquals(
        namespace.depFor(MixedScopeKey.Library(parentIdentity), sharedApi),
        MixedScopeKey.Library(sharedV1)
      )
      assertEquals(
        namespace.depFor(MixedScopeKey.Library(helper), sharedApi),
        MixedScopeKey.Library(sharedV2)
      )
    }
  }

  test(
    "scoped bundle order follows recorded owners rather than matching import names"
  ) {
    val commonIdentity = Name("common") -> Version(1, 0, 0)
    val (verified, decoded) =
      verifiedFixtureGraph(NonEmptyList.one(commonIdentity))
    val commonLibrary = decoded(commonIdentity)
    val commonInterface = commonLibrary.interfaces
      .find(
        _.name == PackageName.parts("Common/Util")
      )
      .get
    val aName = PackageName.parts("Demo/A")
    val commonName = PackageName.parts("Common/Util")
    val aPack = compilePackage(
      "package Demo/A\nfrom Common/Util import common_value\n" +
        "export result\nresult = common_value\n",
      List(commonInterface)
    )
    val aInterface = Package.interfaceOf(aPack)
    val localCommonPack = compilePackage(
      "package Common/Util\nfrom Demo/A import result\n" +
        "export common_value, Box()\nstruct Box(value: Int)\n" +
        "common_value = 40\nprivate_value = result\n",
      List(aInterface)
    )
    val localCommonInterface = Package.interfaceOf(localCommonPack)
    assertEquals(
      PackageSignatures.interfaceDigest(localCommonInterface),
      PackageSignatures.interfaceDigest(commonInterface)
    )

    def scopedBundle(
        pack: Package.Compiled,
        member: PackageName,
        required: PackageName,
        owner: PackageBindings.Scope,
        digest: PackageSignatures.InterfaceDigest
    ): MemoryMain.FileContent = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(
          List(ProtoConverter.packageToProto(pack).get),
          buildRequirements = Some(
            PackageSignatures
              .scopedRequirementsToProto(
                List(
                  PackageSignatures.MemberRequirements(
                    member,
                    List(
                      PackageSignatures.RequirementBinding(
                        PackageBindings.Scope.Member(member),
                        required,
                        owner
                      )
                    ),
                    List(digest)
                  )
                )
              )
              .get
          )
        )
      )
    )

    val localOwner = PackageBindings.Scope.Local(commonName)
    val libraryOwner = PackageBindings.Scope.Library(commonIdentity)
    val aRequirement = PackageSignatures.interfaceDigest(commonInterface).get
    val commonRequirement = PackageSignatures.interfaceDigest(aInterface).get
    val aSig = ProtoConverter.interfacesToProto(List(aInterface)).get
    val localCommonSig =
      ProtoConverter.interfacesToProto(List(localCommonInterface)).get
    val commonSig = LibraryInspection.signatureProjection(commonLibrary).get
    val publicIndex = LibraryInspection
      .publicIndex(
        verified,
        decoded,
        List(commonIdentity),
        path => platform.pathToString(path)
      )
      .fold(error => fail(error), identity)
    val imported = Json.JObject(
      List(
        "identity" -> libraryIdentityJson(commonIdentity),
        "signature_path" -> Json.JString("common.sig"),
        "exposures_path" -> Json.JString("common.index.json")
      )
    )
    val aBase = PackageBindings.Scope.Member(aName)
    val commonBase = PackageBindings.Scope.Member(commonName)

    def runtime(
        cycle: Boolean,
        reverse: Boolean
    ): Result[LocalRuntime[Path]] = {
      val aOwner = if (cycle) localOwner else libraryOwner
      val aImports = if (cycle) Nil else List(imported)
      val aInterfacePath = if (cycle) "local-common.sig" else "common.sig"
      val aScope = scopeMapJson(
        List(aName.asString),
        List(dependencyJson(aBase, commonName.asString, aOwner)),
        aImports,
        List(bindingJson(aBase, commonName.asString, aOwner, aInterfacePath))
      )
      val localCommonScope = scopeMapJson(
        List(commonName.asString),
        List(
          dependencyJson(
            commonBase,
            aName.asString,
            PackageBindings.Scope.Local(aName)
          )
        ),
        Nil,
        List(
          bindingJson(
            commonBase,
            aName.asString,
            PackageBindings.Scope.Local(aName),
            "a.sig"
          )
        )
      )
      val files: List[(String, MemoryMain.FileContent)] =
        mixedInspectionInputs ::: List(
          "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
          "a.pkg" -> scopedBundle(
            aPack,
            aName,
            commonName,
            aOwner,
            aRequirement
          ),
          "local-common.pkg" -> scopedBundle(
            localCommonPack,
            commonName,
            aName,
            PackageBindings.Scope.Local(aName),
            commonRequirement
          ),
          "a.scope.json" -> MemoryMain.FileContent.Str(aScope),
          "local-common.scope.json" -> MemoryMain.FileContent.Str(
            localCommonScope
          ),
          "a.sig" -> MemoryMain.FileContent.Bytes(Bytes.fromMessage(aSig)),
          "local-common.sig" -> MemoryMain.FileContent.Bytes(
            Bytes.fromMessage(localCommonSig)
          ),
          "common.sig" -> MemoryMain.FileContent.Bytes(
            Bytes.fromMessage(commonSig)
          ),
          "common.index.json" -> MemoryMain.FileContent.Str(
            publicIndex.toJson.render
          )
        )
      val packages =
        if (reverse) List("local-common.pkg", "a.pkg")
        else List("a.pkg", "local-common.pkg")
      val associations = List(
        mixedAssociation("a.pkg", "a.scope.json", List(aInterfacePath)),
        mixedAssociation(
          "local-common.pkg",
          "local-common.scope.json",
          List("a.sig")
        )
      )
      load(
        mixedRuntimeJson(
          packages,
          if (reverse) associations.reverse else associations,
          "test_workspace/inspect_library/mixed-scope-context.json"
        ),
        files*
      )
    }

    List(false, true).foreach { reverse =>
      val loaded = checked(runtime(cycle = false, reverse = reverse))
      Par.withEC {
        import MixedCompilationSource.compilationSource
        val namespace = CompilationSource.namespace(loaded.mixed.get)
        assertEquals(
          namespace.depFor(MixedScopeKey.LooseMember(aName), commonName),
          MixedScopeKey.Library(commonIdentity)
        )
        assertEquals(
          namespace.depFor(MixedScopeKey.LooseMember(commonName), aName),
          MixedScopeKey.LooseMember(aName)
        )
      }
      rejects(
        runtime(cycle = true, reverse = reverse),
        "circular local implementation dependencies",
        "a.pkg",
        "local-common.pkg"
      )
    }
  }

  test(
    "members in one mixed bundle retain incompatible same-named library releases"
  ) {
    val shared = LibraryInspectionFixtures.parsedLibraries
      .filter(_._2.name == "shared")
      .sortBy(row => Library.getVersion(row._2).get.major)
    val selected = List(shared.head, shared.last).map {
      case (path, library, bytes, hashes) =>
        (
          path,
          library,
          bytes,
          hashes,
          Name(library.name) -> Library.getVersion(library).get
        )
    }
    val context = LibraryInspection.DependencyContext(selected.map {
      case (path, _, _, hashes, identity) =>
        LibraryInspection.DeclaredLibraryFile(
          identity._1,
          identity._2,
          file(path),
          hashes,
          Nil
        )
    })
    val contextJson = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "libraries" -> Json.JArray(selected.map {
            case (path, _, _, hashes, identity) =>
              Json.JObject(
                List(
                  "name" -> Json.JString(identity._1.name),
                  "version" -> Json.JString(identity._2.render),
                  "path" -> Json.JString(path),
                  "hashes" -> Json.JArray(hashes.map(Json.JString(_)).toVector)
                )
              )
          }.toVector)
        )
      )
      .render
    val libraryFiles = selected.map { case (path, _, bytes, _, _) =>
      path -> MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes))
    }
    val graphState = state(
      "{}",
      libraryFiles :+ ("deps.json" -> MemoryMain.FileContent.Str(contextJson))
    )
    val graph = checked(
      VerifiedLibraryGraph
        .verifyDeclaredRoots(
          platform,
          NonEmptyList.fromList(selected.map(_._5)).get,
          context
        )
        .runA(graphState)
    )
    val decoded = checked(
      DecodedLibraryWithDeps
        .decodeVerifiedGraphWithLibraries[MemoryMain.StateF[Result]](graph)
        .runA(graphState)
    )._2
    val pathText: Path => String = path => platform.pathToString(path)

    val members = List(
      (PackageName.parts("Demo/SharedOne"), selected.head._5, "1", "pick(1)"),
      (PackageName.parts("Demo/SharedTwo"), selected(1)._5, "2", "pick(True)")
    )
    val packages = members.map { case (member, identity, _, expression) =>
      val iface = decoded(identity).interfaces
        .find(_.name == PackageName.parts("Shared/Api"))
        .get
      val compiled = compilePackage(
        s"package ${member.asString}\nfrom Shared/Api import pick\nexport result\nresult = $expression\n",
        List(iface)
      )
      (member, identity, iface, compiled)
    }
    val requirements = packages.map { case (member, identity, iface, _) =>
      PackageSignatures.MemberRequirements(
        member,
        List(
          PackageSignatures.RequirementBinding(
            PackageBindings.Scope.Member(member),
            iface.name,
            PackageBindings.Scope.Library(identity)
          )
        ),
        List(PackageSignatures.interfaceDigest(iface).get)
      )
    }
    val implementation = proto.Packages(
      packages.map { case (_, _, _, compiled) =>
        ProtoConverter.packageToProto(compiled).get
      },
      buildRequirements =
        Some(PackageSignatures.scopedRequirementsToProto(requirements).get)
    )
    val importedScopes = selected.zipWithIndex.map {
      case ((_, _, _, _, identity), index) =>
        val signaturePath = s"shared-$index.sig"
        val exposurePath = s"shared-$index.index.json"
        val publicIndex = LibraryInspection
          .publicIndex(graph, decoded, List(identity), pathText)
          .fold(error => fail(error), value => value)
        val signature =
          LibraryInspection.signatureProjection(decoded(identity)).get
        val imported = Json.JObject(
          List(
            "identity" -> libraryIdentityJson(identity),
            "signature_path" -> Json.JString(signaturePath),
            "exposures_path" -> Json.JString(exposurePath)
          )
        )
        (
          identity,
          signaturePath,
          exposurePath,
          publicIndex,
          signature,
          imported
        )
    }
    val memberScopes = packages.map { case (member, identity, iface, _) =>
      val owner = PackageBindings.Scope.Library(identity)
      (
        dependencyJson(
          PackageBindings.Scope.Member(member),
          iface.name.asString,
          owner
        ),
        bindingJson(
          PackageBindings.Scope.Member(member),
          iface.name.asString,
          owner,
          importedScopes
            .find(row => PackageBindings.sameLibraryIdentity(row._1, identity))
            .get
            ._2
        )
      )
    }
    val scopeMap = scopeMapJson(
      packages.map(_._1.asString),
      memberScopes.map(_._1),
      importedScopes.map(_._6),
      memberScopes.map(_._2)
    )
    val scopeFiles = importedScopes.flatMap {
      case (_, signaturePath, exposurePath, index, signature, _) =>
        List(
          signaturePath -> MemoryMain.FileContent.Bytes(
            Bytes.fromMessage(signature)
          ),
          exposurePath -> MemoryMain.FileContent.Str(index.toJson.render)
        )
    }
    val association = mixedAssociation(
      "shared.pkg",
      "shared.scope.json",
      importedScopes.map(_._2)
    )
    val runtime = checked(
      load(
        mixedRuntimeJson(List("shared.pkg"), List(association), "deps.json"),
        (libraryFiles ::: scopeFiles ::: List(
          "deps.json" -> MemoryMain.FileContent.Str(contextJson),
          "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
          "shared.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
          "shared.pkg" -> MemoryMain.FileContent
            .Bytes(Bytes.fromMessage(implementation))
        ))*
      )
    )

    assertEquals(runtime.members(file("shared.pkg")).toList, packages.map(_._1))
    packages.foreach { case (member, identity, _, _) =>
      assert(
        runtime.mixed.get
          .memberContexts(member)
          .exists(binding =>
            binding.owner.scope == PackageBindings.Scope.Library(identity)
          )
      )
    }
    assertEquals(
      runtime.mixed.get.decodedLibraries.keysIterator.toList,
      selected.map(_._5)
    )

    Par.withEC {
      import MixedCompilationSource.compilationSource
      val namespace = CompilationSource.namespace(runtime.mixed.get)
      val firstMember = packages.head._1
      val secondMember = packages(1)._1
      val firstIdentity = packages.head._2
      val secondIdentity = packages(1)._2
      val firstKey = MixedScopeKey.Library(firstIdentity)
      val secondKey = MixedScopeKey.Library(secondIdentity)
      val firstLooseKey = MixedScopeKey.LooseMember(firstMember)
      val secondLooseKey = MixedScopeKey.LooseMember(secondMember)
      assertEquals(
        namespace.depFor(namespace.rootKey, firstMember),
        firstLooseKey
      )
      assertEquals(
        namespace.depFor(namespace.rootKey, secondMember),
        secondLooseKey
      )
      assertEquals(
        namespace.depFor(firstLooseKey, PackageName.parts("Shared/Api")),
        firstKey
      )
      assertEquals(
        namespace.depFor(secondLooseKey, PackageName.parts("Shared/Api")),
        secondKey
      )

      val selectedMember = namespace.treeShake(
        Set(
          firstMember -> (Identifier.Name("result"): Identifier)
        )
      )
      val compiled = selectedMember.compiledWithMatchlessOptions(
        LocalPassOptions.None,
        enableGlobalInlining = false
      )
      val pick = Identifier.Name("pick")
      val sharedApi = PackageName.parts("Shared/Api")
      assert(compiled(firstKey)(sharedApi).exists(_._1 == pick))
      assert(!compiled(secondKey)(sharedApi).exists(_._1 == pick))
    }

    val inputFiles = libraryFiles ::: scopeFiles ::: List(
      "deps.json" -> MemoryMain.FileContent.Str(contextJson),
      "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
      "shared.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
      "shared.pkg" -> MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(implementation)
      )
    )
    val missingBindingMap = scopeMapJson(
      packages.map(_._1.asString),
      memberScopes.map(_._1),
      importedScopes.map(_._6),
      memberScopes.tail.map(_._2)
    )
    rejects(
      load(
        mixedRuntimeJson(List("shared.pkg"), List(association), "deps.json"),
        (inputFiles.filterNot(_._1 == "shared.scope.json") :+
          ("shared.scope.json" -> MemoryMain.FileContent
            .Str(missingBindingMap)))*
      ),
      "missing checked context",
      "Shared/Api"
    )

    val staleExposurePath = importedScopes.head._3
    val staleExposureFiles = scopeFiles.filterNot(_._1 == staleExposurePath) :+
      (staleExposurePath -> MemoryMain.FileContent.Str(
        "{\"schema_version\":1,\"packages\":[]}"
      ))
    rejects(
      load(
        mixedRuntimeJson(List("shared.pkg"), List(association), "deps.json"),
        (libraryFiles ::: staleExposureFiles ::: List(
          "deps.json" -> MemoryMain.FileContent.Str(contextJson),
          "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
          "shared.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
          "shared.pkg" -> MemoryMain.FileContent
            .Bytes(Bytes.fromMessage(implementation))
        ))*
      ),
      "invalid scope map",
      "scope dependency"
    )

    val first = packages.head
    val conflictMember = first._1
    val conflictScope = scopeMapJson(
      List(conflictMember.asString),
      List(
        dependencyJson(
          PackageBindings.Scope.Member(conflictMember),
          first._3.name.asString,
          PackageBindings.Scope.Library(selected.head._5)
        ),
        dependencyJson(
          PackageBindings.Scope.Member(conflictMember),
          first._3.name.asString,
          PackageBindings.Scope.Library(selected(1)._5)
        )
      ),
      importedScopes.map(_._6),
      List(memberScopes.head._2)
    )
    val conflictBundle = proto.Packages(
      List(ProtoConverter.packageToProto(first._4).get),
      buildRequirements = Some(
        PackageSignatures.scopedRequirementsToProto(List(requirements.head)).get
      )
    )
    val conflictAssociation = mixedAssociation(
      "conflict.pkg",
      "conflict.scope.json",
      importedScopes.map(_._2)
    )
    rejects(
      load(
        mixedRuntimeJson(
          List("conflict.pkg"),
          List(conflictAssociation),
          "deps.json"
        ),
        (libraryFiles ::: scopeFiles ::: List(
          "deps.json" -> MemoryMain.FileContent.Str(contextJson),
          "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
          "conflict.scope.json" -> MemoryMain.FileContent.Str(conflictScope),
          "conflict.pkg" -> MemoryMain.FileContent
            .Bytes(Bytes.fromMessage(conflictBundle))
        ))*
      ),
      "ambiguous providers"
    )
  }

  test(
    "JSON codecs qualify nested types and require an unambiguous inferred owner"
  ) {
    val libraryName = Name("boxes")
    val innerName = PackageName.parts("Shared/Inner")
    def release(
        version: Version,
        api: String,
        fieldType: String,
        literal: String
    ): DecodedLibrary[Algo.Blake3] = {
      val inner = compilePackage(
        s"""package ${innerName.asString}
           |export Payload(), payload
           |struct Payload(name: String, value: $fieldType)
           |payload = Payload("item", $literal)
           |""".stripMargin,
        Nil
      )
      val outer = compilePackage(
        s"""package $api
           |from ${innerName.asString} import Payload, payload
           |export Box(), result, public_payload
           |exposes ${innerName.asString}
           |struct Box(payload: Payload, enabled: Bool)
           |result = Box(payload, True)
           |public_payload = payload
           |""".stripMargin,
        List(Package.interfaceOf(inner))
      )
      DecodedLibrary(
        libraryName,
        version,
        HashValue[Algo.Blake3]("0" * 64),
        proto.Library(name = libraryName.name),
        List(Package.interfaceOf(outer)),
        PackageMap.fromIterable(List(inner, outer))
      )
    }
    val first = release(Version(1, 0, 0), "First/Api", "Int", "34")
    val second = release(Version(2, 0, 0), "Second/Api", "Bool", "True")
    val firstId = libraryName -> first.version
    val secondId = libraryName -> second.version
    val mixed = LocalRuntime.CheckedMixed[Unit](
      SortedMap.empty,
      SortedMap.empty,
      SortedMap.empty,
      None,
      SortedMap(firstId -> first, secondId -> second)(using
        libraryIdentityOrdering
      ),
      SortedMap.empty,
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedSet.empty[Unit](using Ordering.Unit),
      None,
      List(firstId, secondId),
      None
    )

    val firstApi = first.interfaces.head
    val secondApi = second.interfaces.head
    val firstInner = Package.interfaceOf(first.implementations.toMap(innerName))
    val client = compilePackage(
      """package Demo/Client
        |from First/Api import public_payload
        |export result
        |result = public_payload
        |""".stripMargin,
      List(firstApi, firstInner)
    )
    val ambiguous = compilePackage(
      """package Demo/Ambiguous
        |from First/Api import public_payload as left
        |from Second/Api import public_payload as right
        |export result
        |result = (left, right)
        |""".stripMargin,
      List(firstApi, secondApi, firstInner)
    )
    val withClients = mixed.copy(localImplementations =
      SortedMap(
        client.name -> client,
        ambiguous.name -> ambiguous
      )
    )

    Par.withEC {
      def render(scope: MixedScopeKey, pack: PackageName): Json = {
        val (value, tpe, codec) = MixedCompilationSource
          .jsonValue(
            withClients,
            scope,
            pack,
            Identifier.Name("result"),
            MixedScopeKey.show.show
          )
          .fold(err => fail(err.message), identity)
        codec
          .toJson(tpe)
          .flatMap(_(value.value))
          .fold(err => fail(err.toString), identity)
      }
      val firstPayload = Json.JObject(
        List("name" -> Json.JString("item"), "value" -> Json.JNumberStr("34"))
      )
      val secondPayload = Json.JObject(
        List("name" -> Json.JString("item"), "value" -> Json.JBool.True)
      )
      assertEquals(
        render(MixedScopeKey.Library(firstId), firstApi.name),
        Json.JObject(
          List(
            "payload" -> firstPayload,
            "enabled" -> Json.JBool.True
          )
        )
      )
      assertEquals(
        render(MixedScopeKey.Library(secondId), secondApi.name),
        Json.JObject(
          List(
            "payload" -> secondPayload,
            "enabled" -> Json.JBool.True
          )
        )
      )
      assertEquals(
        render(MixedScopeKey.LooseMember(client.name), client.name),
        firstPayload
      )
      val error = intercept[CliException.Basic] {
        render(MixedScopeKey.LooseMember(ambiguous.name), ambiguous.name)
      }
      assertEquals(
        error.getMessage,
        "ambiguous JSON type from Shared/Inner: boxes@1.0.0, boxes@2.0.0"
      )
    }
  }

  test("mixed local-signature owners bind to the actual loose provider") {
    val fixture =
      LibraryInspectionFixtures.parsedLibraries.find(_._2.name == "common").get
    val (libraryPath, library, libraryBytes, hashes) = fixture
    val identity = Name(library.name) -> Library.getVersion(library).get
    val context = LibraryInspection.DependencyContext(
      List(
        LibraryInspection.DeclaredLibraryFile(
          identity._1,
          identity._2,
          file(libraryPath),
          hashes,
          Nil
        )
      )
    )
    val contextJson = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "libraries" -> Json.JArray(
            Vector(
              Json.JObject(
                List(
                  "name" -> Json.JString(identity._1.name),
                  "version" -> Json.JString(identity._2.render),
                  "path" -> Json.JString(libraryPath),
                  "hashes" -> Json.JArray(hashes.map(Json.JString(_)).toVector)
                )
              )
            )
          )
        )
      )
      .render
    val files = List(
      libraryPath -> MemoryMain.FileContent.Bytes(
        Bytes.copyFromArray(libraryBytes)
      ),
      "deps.json" -> MemoryMain.FileContent.Str(contextJson)
    )
    val graphState = state("{}", files)
    val verified = checked(
      VerifiedLibraryGraph
        .verifyDeclaredRoots(
          platform,
          NonEmptyList.one(identity),
          context
        )
        .runA(graphState)
    )
    val decoded = checked(
      DecodedLibraryWithDeps
        .decodeVerifiedGraphWithLibraries[MemoryMain.StateF[Result]](verified)
        .runA(graphState)
    )._2
    val libraryInterface = decoded(identity).interfaces
      .find(
        _.name == PackageName.parts("Common/Util")
      )
      .get
    val publicIndex = LibraryInspection
      .publicIndex(
        verified,
        decoded,
        List(identity),
        path => platform.pathToString(path)
      )
      .fold(error => fail(error), value => value)
    val librarySignature =
      LibraryInspection.signatureProjection(decoded(identity)).get
    val libraryScope = PackageBindings.Scope.Library(identity)
    val providerName = PackageName.parts("Demo/LocalProvider")
    val clientName = PackageName.parts("Demo/Client")

    val provider = compilePackage(
      "package Demo/LocalProvider\nfrom Common/Util import common_value\n" +
        "export result\nprivate_helper = 1\nresult = common_value\n",
      List(libraryInterface)
    )
    val providerInterface = Package.interfaceOf(provider)
    val providerRequirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(
            providerName,
            List(
              PackageSignatures.RequirementBinding(
                PackageBindings.Scope.Member(providerName),
                libraryInterface.name,
                libraryScope
              )
            ),
            List(PackageSignatures.interfaceDigest(libraryInterface).get)
          )
        )
      )
      .get
    val providerBundle = (value: Package.Compiled) =>
      MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(
          proto.Packages(
            List(ProtoConverter.packageToProto(value).get),
            buildRequirements = Some(providerRequirements)
          )
        )
      )
    val providerScopeMap = scopeMapJson(
      List(providerName.asString),
      List(
        dependencyJson(
          PackageBindings.Scope.Member(providerName),
          libraryInterface.name.asString,
          libraryScope
        )
      ),
      List(
        Json.JObject(
          List(
            "identity" -> libraryIdentityJson(identity),
            "signature_path" -> Json.JString("common.sig"),
            "exposures_path" -> Json.JString("common.index.json")
          )
        )
      ),
      List(
        bindingJson(
          PackageBindings.Scope.Member(providerName),
          libraryInterface.name.asString,
          libraryScope,
          "common.sig"
        )
      )
    )
    val providerSignature =
      ProtoConverter.interfacesToProto(List(providerInterface)).get
    val client = compilePackage(
      "package Demo/Client\nfrom Demo/LocalProvider import result\nexport use\nuse = result\n",
      List(providerInterface)
    )
    val clientRequirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(
            clientName,
            List(
              PackageSignatures.RequirementBinding(
                PackageBindings.Scope.Member(clientName),
                providerName,
                PackageBindings.Scope.Local(providerName)
              )
            ),
            List(PackageSignatures.interfaceDigest(providerInterface).get)
          )
        )
      )
      .get
    val clientBundle = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(
          List(ProtoConverter.packageToProto(client).get),
          buildRequirements = Some(clientRequirements)
        )
      )
    )
    val clientScopeMap = scopeMapJson(
      List(clientName.asString),
      List(
        dependencyJson(
          PackageBindings.Scope.Member(clientName),
          providerName.asString,
          PackageBindings.Scope.Local(providerName)
        )
      ),
      Nil,
      List(
        bindingJson(
          PackageBindings.Scope.Member(clientName),
          providerName.asString,
          PackageBindings.Scope.Local(providerName),
          "provider.sig"
        )
      )
    )
    val manifest = mixedRuntimeJson(
      List("provider.pkg", "client.pkg"),
      List(
        mixedAssociation(
          "provider.pkg",
          "provider.scope.json",
          List("common.sig")
        ),
        mixedAssociation(
          "client.pkg",
          "client.scope.json",
          List("provider.sig")
        )
      ),
      "deps.json"
    )
    val declared = files ::: List(
      "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
      "common.sig" -> MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(librarySignature)
      ),
      "common.index.json" -> MemoryMain.FileContent.Str(
        publicIndex.toJson.render
      ),
      "provider.scope.json" -> MemoryMain.FileContent.Str(providerScopeMap),
      "provider.sig" -> MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(providerSignature)
      ),
      "client.scope.json" -> MemoryMain.FileContent.Str(clientScopeMap),
      "provider.pkg" -> providerBundle(provider),
      "client.pkg" -> clientBundle
    )

    val runtime = checked(load(manifest, declared*))
    val clientContext = runtime.mixed.get.memberContexts(clientName)
    assert(
      clientContext.exists(binding =>
        binding.owner.scope == PackageBindings.Scope.Local(providerName)
      )
    )

    val privateOnlyProviderChange = compilePackage(
      "package Demo/LocalProvider\nfrom Common/Util import common_value\n" +
        "export result\nprivate_helper = 2\nresult = common_value\n",
      List(libraryInterface)
    )
    assertEquals(
      PackageSignatures.interfaceDigest(
        Package.interfaceOf(privateOnlyProviderChange)
      ),
      PackageSignatures.interfaceDigest(providerInterface)
    )
    val privateChangeRuntime = checked(
      load(
        manifest,
        (declared.filterNot(_._1 == "provider.pkg") :+
          ("provider.pkg" -> providerBundle(privateOnlyProviderChange)))*
      )
    )
    assertEquals(privateChangeRuntime.members, runtime.members)

    val changedProvider = compilePackage(
      "package Demo/LocalProvider\nfrom Common/Util import common_value\n" +
        "export result\nresult = True\n",
      List(libraryInterface)
    )
    rejects(
      load(
        manifest,
        (declared.filterNot(_._1 == "provider.pkg") :+
          ("provider.pkg" -> providerBundle(changedProvider)))*
      ),
      "stale public interface",
      providerName.asString
    )
  }

  test("checked member resolution includes local-signature exposure owners") {
    val predef = Package.interfaceOf(PackageMap.predefCompiled)
    val helperName = PackageName.parts("Demo/Helper")
    val providerName = PackageName.parts("Demo/Provider")
    val clientName = PackageName.parts("Demo/Client")
    val helper = compilePackage(
      "package Demo/Helper\nexport Token()\nstruct Token(value: Int)\n",
      List(predef)
    )
    val helperInterface = Package.interfaceOf(helper)
    val provider = compilePackage(
      "package Demo/Provider\nfrom Demo/Helper import Token\n" +
        "export value\nexposes Demo/Helper\nvalue = Token(1)\n",
      List(predef, helperInterface)
    )
    val providerInterface = Package.interfaceOf(provider)
    val client = compilePackage(
      "package Demo/Client\nfrom Demo/Provider import value\nexport use\nuse = value\n",
      List(predef, providerInterface)
    )

    def binding(
        referrer: PackageBindings.Scope,
        packageName: PackageName,
        ownerScope: PackageBindings.Scope
    ): PackageBindings.CheckedBinding[Unit] =
      PackageBindings.CheckedBinding[Unit](
        PackageBindings.BindingKey(referrer, packageName),
        PackageBindings.PackageOwner(ownerScope, packageName),
        None,
        Vector(referrer, ownerScope)
      )

    val localHelper = PackageBindings.Scope.Local(helperName)
    val localProvider = PackageBindings.Scope.Local(providerName)
    val memberContexts = SortedMap.from(
      List(
        helperName -> Nil,
        providerName -> List(
          binding(
            PackageBindings.Scope.Member(providerName),
            helperName,
            localHelper
          )
        ),
        clientName -> List(
          binding(
            PackageBindings.Scope.Member(clientName),
            providerName,
            localProvider
          ),
          binding(
            PackageBindings.Scope.Member(clientName),
            helperName,
            PackageBindings.Scope.Member(helperName)
          ),
          binding(localProvider, helperName, localHelper)
        )
      )
    )
    val localImplementations = SortedMap.from(
      List(helper, provider, client).map(pack => pack.name -> pack)
    )
    val mixed = LocalRuntime.CheckedMixed[Unit](
      localImplementations,
      memberContexts,
      SortedMap.empty,
      None,
      SortedMap.empty(using libraryIdentityOrdering),
      SortedMap.empty,
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedMap.empty(using PackageBindings.packageOwnerOrdering),
      SortedSet.empty[Unit](using Ordering.Unit),
      None,
      Nil,
      Some(Algo.hashBytes[Algo.Sha256](Array.emptyByteArray))
    )

    Par.withEC {
      import MixedCompilationSource.compilationSource
      val namespace = CompilationSource.namespace(mixed)
      val clientKey = MixedScopeKey.LooseMember(clientName)
      val helperKey = MixedScopeKey.LooseMember(helperName)
      assertEquals(namespace.depFor(clientKey, helperName), helperKey)
      assert(
        MixedCompilationSource
          .typeEnvForMember(mixed, clientName, helperName)
          .isDefined
      )

      val shaken = namespace.treeShake(
        Set(clientName -> (Identifier.Name("use"): Identifier))
      )
      assertEquals(shaken.depFor(clientKey, helperName), helperKey)
    }
  }

  test(
    "mixed core source replacements require the listed source origin, matched or not"
  ) {
    val packageName = PackageName.parts("Bosatsu/Prog")
    val source = "package Bosatsu/Prog\nexport run_main\nrun_main = 1\n"
    val sourceBytes = source.getBytes(java.nio.charset.StandardCharsets.UTF_8)
    val sourceHash = Algo.hashBytes[Algo.Sha256](sourceBytes)
    val compiled = compilePackage(source, Nil)
    val requirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(packageName, Nil, Nil)
        )
      )
      .get
    def bundleWithOrigin(
        hash: Option[dev.bosatsu.hashing.HashValue[Algo.Sha256]]
    ): MemoryMain.FileContent = {
      val origins = hash.fold(List.empty[proto.SourceOrigin]) { value =>
        ProtoConverter
          .sourceOriginsToProto(
            List(packageName),
            SortedMap(packageName -> value)
          )
          .get
      }
      MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(
          proto.Packages(
            List(ProtoConverter.packageToProto(compiled).get),
            buildRequirements = Some(requirements),
            sourceOrigins = origins
          )
        )
      )
    }
    val base = jsonObject(
      mixedRuntimeJson(
        List("program.pkg"),
        List(mixedAssociation("program.pkg", "program.scope.json", Nil)),
        "deps.json"
      )
    )
    val manifest = Json
      .JObject(
        base.items :+ ("matched_sources" -> Json.JArray(
          Vector(
            Json.JObject(
              List(
                "bundle" -> Json.JString("program.pkg"),
                "package" -> Json.JString(packageName.asString),
                "source" -> Json.JString("Prog.bosatsu")
              )
            )
          )
        ))
      )
      .render
    val toolchain = jsonObject(minimalToolchain)
    val qualifiedToolchain = Json
      .JObject(
        toolchain.items :+ ("core_sources" -> Json.JObject(
          List(
            packageName.asString -> Json.JString(sourceHash.hex)
          )
        ))
      )
      .render
    val files = List(
      "deps.json" -> MemoryMain.FileContent.Str(
        "{\"schema_version\":1,\"libraries\":[]}"
      ),
      "toolchain.json" -> MemoryMain.FileContent.Str(qualifiedToolchain),
      "program.scope.json" -> MemoryMain.FileContent.Str(
        scopeMapJson(
          List(packageName.asString),
          Nil,
          Nil,
          Nil
        )
      ),
      "Prog.bosatsu" -> MemoryMain.FileContent.Bytes(
        Bytes.copyFromArray(sourceBytes)
      )
    )

    val checkedRuntime = checked(
      load(
        manifest,
        (files :+
          ("program.pkg" -> bundleWithOrigin(Some(sourceHash))))*
      )
    )
    assertEquals(
      checkedRuntime.mixed.get.sourceOrigins(packageName).hex,
      sourceHash.hex
    )
    rejects(
      load(
        manifest,
        (files :+
          ("program.pkg" -> bundleWithOrigin(None)))*
      ),
      "missing source origin",
      packageName.asString
    )
    val wrongHash = Algo.hashBytes[Algo.Sha256](
      "different source".getBytes(
        java.nio.charset.StandardCharsets.UTF_8
      )
    )
    rejects(
      load(
        manifest,
        (files :+
          ("program.pkg" -> bundleWithOrigin(Some(wrongHash))))*
      ),
      "source origin mismatch",
      packageName.asString
    )

    // Without a matched_sources entry, a loose member that core_sources lists
    // is still a replacement: its recorded origin alone must match.
    val unmatched = base.render
    val replaced = checked(
      load(
        unmatched,
        (files :+
          ("program.pkg" -> bundleWithOrigin(Some(sourceHash))))*
      )
    )
    assertEquals(
      replaced.mixed.get.sourceOrigins.keySet,
      SortedSet(packageName)
    )
    rejects(
      load(
        unmatched,
        (files :+
          ("program.pkg" -> bundleWithOrigin(None)))*
      ),
      "missing source origin for Bosatsu/Prog in program.pkg"
    )
    rejects(
      load(
        unmatched,
        (files :+
          ("program.pkg" -> bundleWithOrigin(Some(wrongHash))))*
      ),
      s"Bosatsu/Prog in program.pkg is not the toolchain's core source: it was compiled from sha256:${wrongHash.hex}, " +
        s"and the toolchain manifest lists sha256:${sourceHash.hex}"
    )
    val malformedOrigin = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(
          List(ProtoConverter.packageToProto(compiled).get),
          buildRequirements = Some(requirements),
          sourceOrigins =
            List(proto.SourceOrigin(packageName.asString, "not a digest"))
        )
      )
    )
    rejects(
      load(unmatched, (files :+ ("program.pkg" -> malformedOrigin))*),
      "invalid source origins in program.pkg: invalid SHA-256 source origin for Bosatsu/Prog"
    )
    // A manifest that lists no replacement leaves the member unverified and
    // unbound: it is an ordinary loose package.
    val unlisted = checked(
      load(
        unmatched,
        (files.map {
          case ("toolchain.json", _) =>
            "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain)
          case other => other
        } :+ ("program.pkg" -> bundleWithOrigin(Some(wrongHash))))*
      )
    )
    assert(unlisted.mixed.get.sourceOrigins.isEmpty)
  }

  test(
    "mixed loading retains root and private transitive reserved-package checks"
  ) {
    final case class BuiltLibrary(
        identity: LibraryIdentity,
        path: String,
        bytes: Array[Byte],
        hashes: List[String]
    )
    val version = Version(1, 0, 0)
    def buildLibrary(
        name: String,
        source: String,
        privateDependencies: List[BuiltLibrary]
    ): BuiltLibrary = {
      val compiled = compilePackage(source, Nil)
      val raw = proto.Library(
        name = name,
        descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
        exportedIfaces = List(
          ProtoConverter.interfaceToProto(Package.interfaceOf(compiled)).get
        ),
        internalPackages = List(ProtoConverter.packageToProto(compiled).get),
        privateDependencies = privateDependencies.map { dependency =>
          proto.LibDependency(
            name = dependency.identity._1.name,
            desc = Some(
              proto.LibDescriptor(
                version = Some(dependency.identity._2.toProto),
                hashes = dependency.hashes,
                uris = List(s"https://example.invalid/${dependency.path}")
              )
            )
          )
        }
      )
      val bytes = raw.toByteArray
      BuiltLibrary(
        Name(name) -> version,
        s"$name.bosatsu_lib",
        bytes,
        List(
          s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
          s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
        )
      )
    }
    val bad = buildLibrary(
      "bad",
      "package Bosatsu/Anything\nexport value\nvalue = 1\n",
      Nil
    )
    val middle = buildLibrary(
      "middle",
      "package Demo/Middle\nexport value\nvalue = 1\n",
      List(bad)
    )
    val app = buildLibrary(
      "app",
      "package Demo/App\nexport value\nvalue = 1\n",
      List(middle)
    )
    val context = List(bad, middle, app)
    val contextJson = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "libraries" -> Json.JArray(context.map { library =>
            Json.JObject(
              List(
                "name" -> Json.JString(library.identity._1.name),
                "version" -> Json.JString(library.identity._2.render),
                "path" -> Json.JString(library.path),
                "hashes" -> Json.JArray(
                  library.hashes.map(Json.JString(_)).toVector
                )
              )
            )
          }.toVector)
        )
      )
      .render
    def rejectedRoot(root: BuiltLibrary): Unit = {
      val looseName = PackageName.parts("Demo/Loose")
      val looseRequirements = PackageSignatures
        .scopedRequirementsToProto(
          List(
            PackageSignatures.MemberRequirements(looseName, Nil, Nil)
          )
        )
        .get
      val signature = s"${root.identity._1.name}.sig"
      val index = s"${root.identity._1.name}.index.json"
      val scopeMap = scopeMapJson(
        List("Demo/Loose"),
        Nil,
        List(
          Json.JObject(
            List(
              "identity" -> libraryIdentityJson(root.identity),
              "signature_path" -> Json.JString(signature),
              "exposures_path" -> Json.JString(index)
            )
          )
        ),
        Nil
      )
      val files = context.map(library =>
        library.path -> MemoryMain.FileContent.Bytes(
          Bytes.copyFromArray(library.bytes)
        )
      ) ::: List(
        "deps.json" -> MemoryMain.FileContent.Str(contextJson),
        "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
        "root.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
        "Demo/Loose.pkg" -> MemoryMain.FileContent.Bytes(
          Bytes.fromMessage(
            proto.Packages(
              List(wire(looseName.asString)),
              buildRequirements = Some(looseRequirements)
            )
          )
        ),
        index -> MemoryMain.FileContent.Str(
          "{\"schema_version\":1,\"packages\":[]}"
        )
      )
      val json = mixedRuntimeJson(
        List("Demo/Loose.pkg"),
        List(
          mixedAssociation("Demo/Loose.pkg", "root.scope.json", List(signature))
        ),
        "deps.json"
      )
      rejects(load(json, files*), "contains Bosatsu/Anything")
    }

    rejectedRoot(bad)
    rejectedRoot(app)
  }

  test("mixed scoped package decoding retains the Int64 implementation check") {
    val packageName = PackageName.parts("Bosatsu/Num/Int64")
    val implementation =
      proto.Package(strings = List(packageName.asString), packageName = 1)
    val requirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(packageName, Nil, Nil)
        )
      )
      .get
    val json = mixedRuntimeJson(
      List("int64.pkg"),
      List(mixedAssociation("int64.pkg", "int64.scope.json", Nil)),
      "deps.json"
    )
    rejects(
      load(
        json,
        "deps.json" -> MemoryMain.FileContent.Str(
          "{\"schema_version\":1,\"libraries\":[]}"
        ),
        "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
        "int64.scope.json" -> MemoryMain.FileContent.Str(
          scopeMapJson(
            List(packageName.asString),
            Nil,
            Nil,
            Nil
          )
        ),
        "int64.pkg" -> MemoryMain.FileContent.Bytes(
          Bytes.fromMessage(
            proto.Packages(
              List(implementation),
              buildRequirements = Some(requirements)
            )
          )
        )
      ),
      "Bosatsu/Num/Int64",
      "core"
    )
  }

  test(
    "mixed loading decodes local interfaces through the Int64 validation boundary"
  ) {
    val int64Name = PackageName.parts("Bosatsu/Num/Int64")
    val int64 = compilePackage(
      Predef.loadFileInCompile("test_workspace/Int64.bosatsu"),
      Nil
    )
    val int64Interface = Package.interfaceOf(int64)
    val client = compilePackage(
      "package Demo/Client\nfrom Bosatsu/Num/Int64 import int_to_Int64\n" +
        "export value\nvalue = int_to_Int64(1)\n",
      List(int64Interface)
    )
    val int64Requirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(int64Name, Nil, Nil)
        )
      )
      .get
    val clientName = PackageName.parts("Demo/Client")
    val clientRequirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(
            clientName,
            List(
              PackageSignatures.RequirementBinding(
                PackageBindings.Scope.Member(clientName),
                int64Name,
                PackageBindings.Scope.Local(int64Name)
              )
            ),
            List(PackageSignatures.interfaceDigest(int64Interface).get)
          )
        )
      )
      .get
    val invalidInt64Interface =
      int64Interface.copy(exports = int64Interface.exports.map {
        case ExportedName.Binding(name, Referant.Value(_))
            if name.sourceCodeRepr == "int_to_Int64" =>
          ExportedName.Binding(name, Referant.Value(rankn.Type.IntType))
        case other => other
      })
    val invalidInterface =
      PackageSignatures.encode(List(invalidInt64Interface)).get
    val manifest = mixedRuntimeJson(
      List("int64.pkg", "client.pkg"),
      List(
        mixedAssociation("int64.pkg", "int64.scope.json", Nil),
        mixedAssociation(
          "client.pkg",
          "client.scope.json",
          List("invalid-int64.sig")
        )
      ),
      "deps.json"
    )
    rejects(
      load(
        manifest,
        "deps.json" -> MemoryMain.FileContent.Str(
          "{\"schema_version\":1,\"libraries\":[]}"
        ),
        "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain),
        "int64.scope.json" -> MemoryMain.FileContent.Str(
          scopeMapJson(
            List(int64Name.asString),
            Nil,
            Nil,
            Nil
          )
        ),
        "client.scope.json" -> MemoryMain.FileContent.Str(
          scopeMapJson(
            List(clientName.asString),
            List(
              dependencyJson(
                PackageBindings.Scope.Member(clientName),
                int64Name.asString,
                PackageBindings.Scope.Local(int64Name)
              )
            ),
            Nil,
            List(
              bindingJson(
                PackageBindings.Scope.Member(clientName),
                int64Name.asString,
                PackageBindings.Scope.Local(int64Name),
                "invalid-int64.sig"
              )
            )
          )
        ),
        "invalid-int64.sig" -> MemoryMain.FileContent.Bytes(
          Bytes.fromMessage(invalidInterface)
        ),
        "int64.pkg" -> MemoryMain.FileContent.Bytes(
          Bytes.fromMessage(
            proto.Packages(
              List(ProtoConverter.packageToProto(int64).get),
              buildRequirements = Some(int64Requirements)
            )
          )
        ),
        "client.pkg" -> MemoryMain.FileContent.Bytes(
          Bytes.fromMessage(
            proto.Packages(
              List(ProtoConverter.packageToProto(client).get),
              buildRequirements = Some(clientRequirements)
            )
          )
        )
      ),
      "Bosatsu/Num/Int64",
      "core"
    )
  }

  test("mixed selected core rejects an incompatible private reference") {
    final case class BuiltLibrary(
        identity: LibraryIdentity,
        path: String,
        bytes: Array[Byte],
        hashes: List[String]
    )
    def buildLibrary(
        name: String,
        version: Version,
        source: String,
        privateDependencies: List[BuiltLibrary]
    ): BuiltLibrary = {
      val compiled = compilePackage(source, Nil)
      val raw = proto.Library(
        name = name,
        descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
        exportedIfaces = List(
          ProtoConverter.interfaceToProto(Package.interfaceOf(compiled)).get
        ),
        internalPackages = List(ProtoConverter.packageToProto(compiled).get),
        privateDependencies = privateDependencies.map { dependency =>
          proto.LibDependency(
            name = dependency.identity._1.name,
            desc = Some(
              proto.LibDescriptor(
                version = Some(dependency.identity._2.toProto),
                hashes = dependency.hashes,
                uris = List(s"https://example.invalid/${dependency.path}")
              )
            )
          )
        }
      )
      val bytes = Bytes.fromMessage(raw).copyToArray
      BuiltLibrary(
        Name(name) -> version,
        s"$name-${version.render}.bosatsu_lib",
        bytes,
        List(
          s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
          s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
        )
      )
    }
    val selectedVersion = Version(1, 0, 0)
    val incompatibleVersion = Version(2, 0, 0)
    val incompatibleCore = buildLibrary(
      "core_alpha",
      incompatibleVersion,
      "package Incompatible/Core\nexport foreign_value\nforeign_value = 1\n",
      Nil
    )
    val app = buildLibrary(
      "app",
      selectedVersion,
      "package Demo/App\nexport value\nvalue = 1\n",
      List(incompatibleCore)
    )
    val dependencies = List(app, incompatibleCore)
    val contextJson = Json
      .JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "libraries" -> Json.JArray(dependencies.map { library =>
            Json.JObject(
              List(
                "name" -> Json.JString(library.identity._1.name),
                "version" -> Json.JString(library.identity._2.render),
                "path" -> Json.JString(library.path),
                "hashes" -> Json.JArray(
                  library.hashes.map(Json.JString(_)).toVector
                )
              )
            )
          }.toVector)
        )
      )
      .render
    val coreVersion = Version(1, 0, 0)
    val selectedCore = buildLibrary(
      "core_alpha",
      coreVersion,
      "package Core/Selected\nexport value\nvalue = 1\n",
      Nil
    )
    val coreSha256 = Algo.hashBytes[Algo.Sha256](selectedCore.bytes).hex
    val toolchainObject = jsonObject(minimalToolchain)
    val coreRecord = Json.JObject(
      List(
        "library_name" -> Json.JString("core_alpha"),
        "version" -> Json.JString(coreVersion.render),
        "uri" -> Json.JString("unused"),
        "sha256" -> Json.JString(coreSha256)
      )
    )
    val toolchain = Json
      .JObject(toolchainObject.items.map {
        case ("core", _) => "core" -> coreRecord
        case pair        => pair
      })
      .render
    val looseName = PackageName.parts("Demo/Loose")
    val looseRequirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(looseName, Nil, Nil)
        )
      )
      .get
    val scopeMap = scopeMapJson(
      List(looseName.asString),
      Nil,
      List(
        Json.JObject(
          List(
            "identity" -> libraryIdentityJson(app.identity),
            "signature_path" -> Json.JString("private-core.sig"),
            "exposures_path" -> Json.JString("private-core.index.json")
          )
        )
      ),
      Nil
    )
    val base = jsonObject(
      mixedRuntimeJson(
        List("loose.pkg"),
        List(
          mixedAssociation(
            "loose.pkg",
            "loose.scope.json",
            List("private-core.sig")
          )
        ),
        "deps.json"
      )
    )
    val manifest = Json
      .JObject(
        base.items :+ ("core_library" -> Json.JString("selected-core.lib"))
      )
      .render
    val files = dependencies.map { library =>
      library.path -> MemoryMain.FileContent.Bytes(
        Bytes.copyFromArray(library.bytes)
      )
    } ::: List(
      "deps.json" -> MemoryMain.FileContent.Str(contextJson),
      "toolchain.json" -> MemoryMain.FileContent.Str(toolchain),
      "selected-core.lib" -> MemoryMain.FileContent.Bytes(
        Bytes.copyFromArray(selectedCore.bytes)
      ),
      "loose.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
      "private-core.index.json" -> MemoryMain.FileContent.Str(
        "{\"schema_version\":1,\"packages\":[]}"
      ),
      "loose.pkg" -> MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(
          proto.Packages(
            List(wire(looseName.asString)),
            buildRequirements = Some(looseRequirements)
          )
        )
      )
    )

    rejects(
      load(manifest, files*),
      "toolchain core identity mismatch",
      "core_alpha 2.0.0"
    )
  }

  test(
    "bundles without scope maps bind core imports to the selected toolchain core"
  ) {
    val coreIdentity: LibraryIdentity = Name("core_alpha") -> Version(1, 0, 0)
    val coreLib = compilePackage(
      "package Core/Lib\nexport value, ext\nvalue = 41\nexternal def ext(x: Int) -> Int\n",
      Nil
    )
    val coreBytes = Bytes
      .fromMessage(
        proto.Library(
          name = coreIdentity._1.name,
          descriptor =
            Some(proto.LibDescriptor(version = Some(coreIdentity._2.toProto))),
          exportedIfaces = List(
            ProtoConverter.interfaceToProto(Package.interfaceOf(coreLib)).get
          ),
          internalPackages = List(ProtoConverter.packageToProto(coreLib).get)
        )
      )
      .copyToArray
    val coreSha256 = Algo.hashBytes[Algo.Sha256](coreBytes).hex
    val runtimeSha256 = "1" * 64
    val toolchain = Json
      .JObject(jsonObject(minimalToolchain).items.map {
        case ("core", _) =>
          "core" -> Json.JObject(
            List(
              "library_name" -> Json.JString(coreIdentity._1.name),
              "version" -> Json.JString(coreIdentity._2.render),
              "uri" -> Json.JString("unused"),
              "sha256" -> Json.JString(coreSha256)
            )
          )
        case ("c_runtime", _) =>
          "c_runtime" -> Json.JObject(
            List(
              "uri" -> Json.JString("unused"),
              "sha256" -> Json.JString(runtimeSha256)
            )
          )
        case pair => pair
      })
      .render
    val use = PackageName.parts("Demo/Use")
    val consumer = compilePackage(
      "package Demo/Use\nfrom Core/Lib import value, ext\nexport use\nuse = ext(value)\n",
      List(Package.interfaceOf(coreLib))
    )
    def runtime(packages: List[String], core: Boolean): String = {
      val base = jsonObject(mixedRuntimeJson(packages, Nil, "deps.json"))
      Json
        .JObject(
          base.items ::: (if (core)
                            List("core_library" -> Json.JString("core.lib"))
                          else Nil)
        )
        .render
    }
    val files = List(
      "deps.json" -> MemoryMain.FileContent.Str(
        "{\"schema_version\":1,\"libraries\":[]}"
      ),
      "toolchain.json" -> MemoryMain.FileContent.Str(toolchain),
      "core.lib" -> MemoryMain.FileContent.Bytes(
        Bytes.copyFromArray(coreBytes)
      ),
      "use.pkg" -> bundle(ProtoConverter.packageToProto(consumer).get),
      "dup.pkg" -> bundle(ProtoConverter.packageToProto(coreLib).get)
    )

    val linked = checked(load(runtime(List("use.pkg"), core = true), files*))
    val mixed = linked.mixed.get
    assertEquals(mixed.core.map(_.identity), Some(coreIdentity))
    assertEquals(mixed.runtimeSha256.map(_.hex), Some(runtimeSha256))
    assertEquals(mixed.localImplementations.keySet, SortedSet(use))
    assert(
      MixedCompilationSource
        .typeEnvForMember(mixed, use, PackageName.parts("Core/Lib"))
        .nonEmpty
    )
    Par.withEC {
      import MixedCompilationSource.compilationSource
      val namespace = CompilationSource.namespace(mixed)
      assertEquals(
        namespace.depFor(
          MixedScopeKey.LooseMember(use),
          PackageName.parts("Core/Lib")
        ),
        MixedScopeKey.Library(coreIdentity)
      )
    }

    rejects(
      load(runtime(List("use.pkg"), core = false), files*),
      "Demo/Use",
      "Core/Lib"
    )
    rejects(
      load(runtime(List("dup.pkg", "use.pkg"), core = true), files*),
      "Core/Lib is supplied by both dup.pkg and the toolchain core core_alpha 1.0.0"
    )
  }

  test(
    "mixed loader rejects a scope-map association for a bundle without scoped requirements"
  ) {
    val json = mixedRuntimeJson(
      List("plain.pkg"),
      List(mixedAssociation("plain.pkg", "missing.scope.json", Nil)),
      "deps.json"
    )
    rejects(
      load(json, "plain.pkg" -> bundle(wire("Demo/Plain"))),
      "scope-map association refers to bundle without scoped requirements"
    )
  }

  test("mixed loader checks legacy imports against scoped loose providers") {
    val providerName = PackageName.parts("Demo/Provider")
    val oldProvider = compilePackage(
      "package Demo/Provider\nexport result\nresult = 1\n",
      Nil
    )
    val consumer = compilePackage(
      "package Demo/Consumer\nfrom Demo/Provider import result\nexport use\nuse = result\n",
      List(Package.interfaceOf(oldProvider))
    )
    val actualProvider = compilePackage(
      "package Demo/Provider\nexport result\nresult = True\n",
      Nil
    )
    val providerRequirements = PackageSignatures
      .scopedRequirementsToProto(
        List(
          PackageSignatures.MemberRequirements(providerName, Nil, Nil)
        )
      )
      .get
    val providerBundle = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(
          List(ProtoConverter.packageToProto(actualProvider).get),
          buildRequirements = Some(providerRequirements)
        )
      )
    )
    val consumerBundle = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(
          List(ProtoConverter.packageToProto(consumer).get)
        )
      )
    )
    val scopeMap = scopeMapJson(List(providerName.asString), Nil, Nil, Nil)
    val json = mixedRuntimeJson(
      List("provider.pkg", "consumer.pkg"),
      List(mixedAssociation("provider.pkg", "provider.scope.json", Nil)),
      "deps.json"
    )

    rejects(
      load(
        json,
        "provider.pkg" -> providerBundle,
        "consumer.pkg" -> consumerBundle,
        "provider.scope.json" -> MemoryMain.FileContent.Str(scopeMap),
        "deps.json" -> MemoryMain.FileContent.Str(
          "{\"schema_version\":1,\"libraries\":[]}"
        ),
        "toolchain.json" -> MemoryMain.FileContent.Str(minimalToolchain)
      ),
      "stale import",
      "Demo/Provider::result"
    )
  }

  test(
    "mixed manifests reject duplicate or absent bundle scope-map associations"
  ) {
    rejects(
      readManifest(
        mixedGraph(
          Vector(
            scopeAssociation("gen/main.bosatsu_package"),
            scopeAssociation("gen/main.bosatsu_package")
          ),
          Nil,
          Vector.empty
        )
      ),
      "duplicate scope-map association"
    )
    rejects(
      readManifest(
        mixedGraph(
          Vector(scopeAssociation("gen/missing.bosatsu_package")),
          Nil,
          Vector.empty
        )
      ),
      "associated with absent bundle"
    )
  }

  test(
    "mixed manifests reject unknown fields and conflicting core qualification"
  ) {
    rejects(
      readManifest(
        mixedGraph(mainScopeMaps, List("surprise" -> Json.JNull), Vector.empty)
      ),
      "unknown mixed runtime fields",
      "surprise"
    )
    rejects(
      readManifest(
        mixedGraph(
          mainScopeMaps,
          List(
            "core_library" -> Json.JString("gen/core.bosatsu_lib")
          ),
          Vector.empty
        )
      ),
      "cannot both qualify the selected core"
    )
  }

  test(
    "mixed native manifests require bundles and a toolchain and validate core source membership"
  ) {
    rejects(
      readManifest(mixedRuntimeJson(Nil, Nil, "deps.json")),
      "expected at least one implementation bundle"
    )
    val base = jsonObject(mixedRuntimeJson(List("core.pkg"), Nil, "deps.json"))
    rejects(
      readManifest(
        Json.JObject(base.items.filterNot(_._1 == "toolchain_manifest")).render
      ),
      "expected a toolchain manifest"
    )

    def matched(bundle: String, source: String): Json = Json.JObject(
      List(
        "bundle" -> Json.JString(bundle),
        "package" -> Json.JString("Bosatsu/Prog"),
        "source" -> Json.JString(source)
      )
    )
    def withMatches(entries: Json*): String =
      Json
        .JObject(
          base.items :+ ("matched_sources" -> Json.JArray(entries.toVector))
        )
        .render

    rejects(
      readManifest(withMatches(matched("absent.pkg", "Prog.bosatsu"))),
      "matched source is associated with absent bundle absent.pkg"
    )
    rejects(
      readManifest(
        withMatches(
          matched("core.pkg", "Prog.bosatsu"),
          matched("core.pkg", "Other.bosatsu")
        )
      ),
      "duplicate package selection in matched_sources"
    )
  }

  test(
    "mixed manifests reject duplicate scoped external names and unmatched runtime hashes"
  ) {
    val duplicateExternal = Json.JObject(
      List(
        "scope" -> Json.JObject(
          List(
            "kind" -> Json.JString("member"),
            "package" -> Json.JString("Bosatsu/Prog")
          )
        ),
        "package" -> Json.JString("Bosatsu/Prog"),
        "symbols" -> Json.JArray(
          Vector(Json.JString("run_main"), Json.JString("run_main"))
        )
      )
    )
    val base = mixedGraph(mainScopeMaps, Nil, Vector.empty)
    val parsed = jsonObject(base)
    val fields = parsed.items.map {
      case ("externals", _) =>
        "externals" -> Json.JArray(Vector(duplicateExternal))
      case pair => pair
    }
    rejects(
      readManifest(Json.JObject(fields).render),
      "duplicate native binding"
    )

    val withoutRuntime =
      Json.JObject(parsed.items.filterNot(_._1 == "runtime_archive")).render
    rejects(
      readManifest(withoutRuntime),
      "advertised_runtime_hash requires runtime_archive"
    )
  }

  test(
    "in-memory package readers validate scoped metadata before decoding packages"
  ) {
    val local = proto.Packages(
      packages = List(wire("Demo")),
      buildRequirements = Some(
        proto.BuildRequirements(
          scopedVersion = 1,
          members = List(proto.MemberBuildRequirements(memberName = 1)),
          strings = List("Demo")
        )
      )
    )
    val imported = proto.Packages(
      packages = List(
        wire("Client").copy(
          strings = List("Client", "External"),
          imports = List(proto.Imports(packageName = 2))
        )
      ),
      buildRequirements = Some(
        proto.BuildRequirements(
          scopedVersion = 1,
          members = List(
            proto.MemberBuildRequirements(
              memberName = 1,
              bindings = List(
                proto.ScopedBindingRequirement(
                  referrer =
                    Some(proto.BuildScope(proto.BuildScope.Value.Member(1))),
                  packageName = 2,
                  owner = Some(
                    proto.BuildScope(
                      proto.BuildScope.Value.Library(
                        proto.LibIdentity(3, Some(proto.Version(major = 1)))
                      )
                    )
                  )
                )
              ),
              interfaces = List(proto.InterfaceRequirement(2, 4))
            )
          ),
          strings = List("Client", "External", "shared", "0" * 64)
        )
      )
    )
    val localSignature = proto.Packages(
      packages = List(
        wire("Client").copy(
          strings = List("Client", "External"),
          imports = List(proto.Imports(packageName = 2))
        )
      ),
      buildRequirements = Some(
        proto.BuildRequirements(
          scopedVersion = 1,
          members = List(
            proto.MemberBuildRequirements(
              memberName = 1,
              bindings = List(
                proto.ScopedBindingRequirement(
                  referrer =
                    Some(proto.BuildScope(proto.BuildScope.Value.Member(1))),
                  packageName = 2,
                  owner = Some(
                    proto.BuildScope(proto.BuildScope.Value.LocalSignature(2))
                  )
                )
              ),
              interfaces = List(proto.InterfaceRequirement(2, 3))
            )
          ),
          strings = List("Client", "External", "0" * 64)
        )
      )
    )

    def read(bundle: proto.Packages): Result[List[Package.Compiled]] = {
      val content = MemoryMain.FileContent.Bytes(Bytes.fromMessage(bundle))
      val initial =
        MemoryMain.State.empty.withFile(file("packages.bundle"), content).get
      memory.readPackages(List(file("packages.bundle"))).runA(initial)
    }

    assertEquals(checked(read(local)).map(_.name.asString), List("Demo"))
    rejects(
      read(
        local.withBuildRequirements(
          local.getBuildRequirements.copy(scopedVersion = 0)
        )
      ),
      "legacy build requirements cannot contain member records"
    )
    val explicit = proto.Packages(List(wire("Bosatsu/Predef")))
    List(List(local, explicit), List(explicit, local)).foreach { bundles =>
      rejects(
        ProtoConverter.packagesFromProtoBundles(bundles, Nil).toEither,
        "explicit Bosatsu/Predef"
      )
      val files = bundles.zipWithIndex.map { case (value, i) =>
        s"$i.pkg" -> MemoryMain.FileContent.Bytes(Bytes.fromMessage(value))
      }
      rejects(
        memory
          .readPackages(files.map(row => file(row._1)))
          .runA(state(graph(), files)),
        "explicit Bosatsu/Predef"
      )
    }
    val iface =
      proto.Interface(strings = List("Bosatsu/Predef"), packageName = 1)
    rejects(
      ProtoConverter
        .packagesFromProtoBundles(List(local), List(iface))
        .toEither,
      "explicit Bosatsu/Predef"
    )
    rejects(read(imported), "unavailable imported provider context")
    rejects(read(localSignature), "unavailable local signature context")
  }

  test(
    "standalone scoped evaluation supplies the compiler implementation of Predef"
  ) {
    val app = compilePackage(
      "package Demo/App\nfrom Bosatsu/Predef import not as invert\n" +
        "export main\nmain = invert(True)\n",
      Nil
    )
    val entry = ProtoConverter.packageToProto(app).get
    val requirements = proto.BuildRequirements(
      scopedVersion = 1,
      strings = List("Demo/App"),
      members = List(proto.MemberBuildRequirements(memberName = 1))
    )
    val content = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(List(entry), buildRequirements = Some(requirements))
      )
    )
    val command = new MainModule(memory)
      .run(
        List("tool", "eval", "--include", "app.pkg", "--main", "Demo/App::main")
      )
      .fold(help => fail(help.toString), identity)
    checked(command.runA(state(graph(), List("app.pkg" -> content)))) match {
      case dev.bosatsu.tool.Output.EvaluationResult(_, _, doc) =>
        assertEquals(doc.value.render(80), "False")
      case other => fail(s"expected evaluation, got $other")
    }
  }

  test("reject an explicit Predef even when no other group claims it") {
    rejects(
      load(graph("lib.pkg"), "lib.pkg" -> bundle(wire("Bosatsu/Predef"))),
      "lib.pkg",
      "Bosatsu/Predef"
    )
  }

  test(
    "reject duplicate owners across bundles before collapsing to a package map"
  ) {
    val a = "first.pkg" -> bundle(wire("Demo/Common"))
    val b = "second.pkg" -> bundle(wire("Demo/Common"))
    List(graph("first.pkg", "second.pkg"), graph("second.pkg", "first.pkg"))
      .foreach { json =>
        rejects(
          load(json, a, b),
          "duplicate implementation",
          "Demo/Common",
          "first.pkg",
          "second.pkg"
        )
      }
  }

  test("reject duplicate package entries inside one implementation bundle") {
    val member = wire("Demo/One")
    rejects(
      load(graph("suite.pkg"), "suite.pkg" -> bundle(member, member)),
      "duplicate implementation",
      "Demo/One",
      "suite.pkg"
    )
  }

  test(
    "name the owner of a missing implementation even when it is only a transitive dependency"
  ) {
    def imports(name: String, dep: String): proto.Package =
      wire(name).copy(
        strings = List(name, dep),
        imports = List(proto.Imports(packageName = 2))
      )
    val app = "app.pkg" -> bundle(imports("App", "Middle"))
    val middle = "middle.pkg" -> bundle(imports("Middle", "Absent"))
    rejects(
      load(graph("app.pkg", "middle.pkg"), app, middle),
      "missing package Absent required by Middle"
    )
  }

  test("circular implementation dependencies fail before code generation") {
    val cycle = proto.Imports(packageName = 2)
    val a = wire("First").copy(
      strings = List("First", "Second"),
      imports = List(cycle)
    )
    val b = wire("Second").copy(
      strings = List("Second", "First"),
      imports = List(cycle)
    )
    rejects(
      load(graph("loop.pkg"), "loop.pkg" -> bundle(a, b)),
      "circular dependencies",
      "First",
      "Second"
    )
  }

  test(
    "runtime rejects scoped requirements that need unavailable imported providers"
  ) {
    val clientName = PackageName.parts("Client")
    val externalName = PackageName.parts("Demo/External")
    val external = compilePackage(
      "package Demo/External\nexport value\nvalue = 1\n",
      Nil
    )
    val externalInterface = Package.interfaceOf(external)
    val client = compilePackage(
      "package Client\nfrom Demo/External import value\nexport main\nmain = value\n",
      List(externalInterface)
    )
    val owner = proto.BuildScope(
      proto.BuildScope.Value.Library(
        proto.LibIdentity(3, Some(proto.Version(major = 1)))
      )
    )
    val scopedRequirements = proto.BuildRequirements(
      scopedVersion = 1,
      members = List(
        proto.MemberBuildRequirements(
          memberName = 1,
          bindings = List(
            proto.ScopedBindingRequirement(
              referrer =
                Some(proto.BuildScope(proto.BuildScope.Value.Member(1))),
              packageName = 2,
              owner = Some(owner)
            )
          ),
          interfaces = List(proto.InterfaceRequirement(2, 4))
        )
      ),
      strings =
        List(clientName.asString, externalName.asString, "shared", "0" * 64)
    )
    val clientBundle = (requirements: proto.BuildRequirements) =>
      MemoryMain.FileContent.Bytes(
        Bytes.fromMessage(
          proto.Packages(
            List(ProtoConverter.packageToProto(client).get),
            buildRequirements = Some(requirements)
          )
        )
      )
    val externalBundle = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(List(ProtoConverter.packageToProto(external).get))
      )
    )

    rejects(
      load(
        graph("client.pkg", "external.pkg"),
        "client.pkg" -> clientBundle(scopedRequirements),
        "external.pkg" -> externalBundle
      ),
      "unavailable imported provider context",
      externalName.asString
    )
  }

  test("runtime accepts self-contained scoped requirements") {
    val member = PackageName.parts("Local")
    val requirements = proto.BuildRequirements(
      scopedVersion = 1,
      members = List(proto.MemberBuildRequirements(memberName = 1)),
      strings = List(member.asString)
    )
    val contents = MemoryMain.FileContent.Bytes(
      Bytes.fromMessage(
        proto.Packages(
          List(wire(member.asString)),
          buildRequirements = Some(requirements)
        )
      )
    )
    val runtime = checked(load(graph("local.pkg"), "local.pkg" -> contents))
    assertEquals(runtime.members(file("local.pkg")).toList, List(member))
  }

  test("empty, corrupt and misidentified bundles have file diagnostics") {
    val name = "input.pkg"
    val json = graph(name)
    rejects(load(json), "cannot read implementation bundle", name)
    rejects(load(json, name -> bundle()), "empty implementation bundle", name)
    rejects(
      load(json, name -> bundle(wire("not/a/package"))),
      "invalid package name",
      name
    )
    rejects(
      load(json, name -> bundle(wire("Real").copy(packageName = 0))),
      "invalid package name",
      name
    )
    rejects(
      load(
        json,
        name -> MemoryMain.FileContent.Bytes(
          Bytes.copyFromArray(Array(10.toByte, 80.toByte))
        )
      ),
      "cannot read implementation bundle",
      name
    )
    val signature = proto.Interfaces(
      List(proto.Interface(strings = List("Demo"), packageName = 1))
    )
    rejects(
      load(
        json,
        name -> MemoryMain.FileContent.Bytes(Bytes.fromMessage(signature))
      ),
      name
    )
  }

  test(
    "runtime manifest schema and scope errors precede all implementation reads"
  ) {
    val base =
      """{"schema_version":1,"kind":"local","packages":["lib.pkg"],"externals":[]}"""
    val cases = List(
      base.replace("\"local\"", "\"library\"") -> "unsupported runtime scope",
      base.replace(
        "\"schema_version\":1",
        "\"schema_version\":2"
      ) -> "unsupported schema version",
      base.replace(
        "\"externals\":[]",
        "\"externals\":[],\"libraries\":[\"v1.lib\"]"
      ) -> "unknown local runtime fields",
      base.replace("[\"lib.pkg\"]", "[]") -> "at least one implementation",
      base.replace("[\"lib.pkg\"]", "[\"\"]") -> "nonempty string",
      base.replace("[\"lib.pkg\"]", "\"lib.pkg\"") -> "packages",
      base.replace("\"externals\":[]", "\"externals\":null") -> "externals",
      base.replace(
        "\"kind\":\"local\"",
        "\"kind\":\"local\",\"kind\":\"local\""
      ) -> "repeated JSON fields"
    )
    cases.foreach { case (json, reason) =>
      rejects(load(json), "runtime.json", reason)
    }
  }

  test("binding provider declarations validate package and symbol identities") {
    val base =
      """{"schema_version":1,"kind":"local","packages":["one.pkg"],"externals":[BINDINGS]}"""
    val valid = """{"package":"Demo/Api","symbols":["call"]}"""
    val one = "one.pkg" -> bundle(wire("Demo/Api"))
    val cases = List(
      valid.replace("Demo/Api", "bad") -> "package",
      valid.replace("\"call\"", "\"Ctor\"") -> "symbols",
      valid.replace("[\"call\"]", "[]") -> "at least one external symbol",
      valid.replace(
        "[\"call\"]",
        "[\"call\",\"call\"]"
      ) -> "duplicate native binding",
      valid.replace(
        "\"symbols\":",
        "\"scope\":\"private-v2\",\"symbols\":"
      ) -> "unknown native binding fields",
      s"$valid,$valid" -> "duplicate native binding",
      valid -> "Demo/Api::call has no external declaration",
      valid.replace("Demo/Api", "Missing") -> "missing package Missing"
    )
    cases.foreach { case (rows, expected) =>
      rejects(load(base.replace("BINDINGS", rows), one), expected)
    }
  }
}
