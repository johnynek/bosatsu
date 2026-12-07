package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Chain, Ior, NonEmptyList}
import cats.implicits._
import dev.bosatsu.tool.{LocalRuntime, LocalRuntimeManifest, PackageBindings}

/** Exercise the same file decoder on the JVM and Scala.js. The in-memory
  * filesystem contains only the listed bytes: it cannot discover other inputs.
  */
class LocalRuntimeScopeTest extends munit.FunSuite {
  private type Result[A] = Either[Throwable, A]
  private type Path = Chain[String]
  private val memory = MemoryMain.memoryPlatformIO[Result]
  private val platform = memory
  private val manifestPath = Chain.one("runtime.json")
  private def file(name: String): Path = Chain.fromSeq(name.split("/", -1).toIndexedSeq)
  private def wire(name: String): proto.Package =
    proto.Package(strings = List(name), packageName = 1)
  private def bundle(packs: proto.Package*): MemoryMain.FileContent =
    MemoryMain.FileContent.Bytes(Bytes.fromMessage(proto.Packages(packs.toList)))
  private def graph(files: String*): String =
    Json.JObject(List(
      "schema_version" -> Json.JNumberStr("1"),
      "kind" -> Json.JString("local"),
      "packages" -> Json.JArray(files.map(Json.JString(_)).toVector),
      "externals" -> Json.JArray(Vector.empty)
    )).render

  private def scopeAssociation(bundle: String): Json = Json.JObject(List(
    "bundle" -> Json.JString(bundle),
    "scope_map" -> Json.JString("gen/member.scope-map.json"),
    "direct_interfaces" -> Json.JArray(Vector(Json.JString("gen/api.bosatsig")))
  ))

  private def mixedGraph(
      scopeMaps: Vector[Json] = Vector(scopeAssociation("gen/main.bosatsu_package")),
      extraFields: List[(String, Json)] = Nil
  ): String =
    Json.JObject(List(
      "schema_version" -> Json.JNumberStr("2"),
      "kind" -> Json.JString("mixed"),
      "packages" -> Json.JArray(Vector(
        Json.JString("gen/main.bosatsu_package"),
        Json.JString("gen/prog.bosatsu_package")
      )),
      "scope_maps" -> Json.JArray(scopeMaps),
      "dependency_context" -> Json.JString("gen/dependencies.json"),
      "toolchain_manifest" -> Json.JString("gen/toolchain.json"),
      "externals" -> Json.JArray(Vector(Json.JObject(List(
        "scope" -> Json.JObject(List(
          "kind" -> Json.JString("member"),
          "package" -> Json.JString("Bosatsu/Prog")
        )),
        "package" -> Json.JString("Bosatsu/Prog"),
        "symbols" -> Json.JArray(Vector(Json.JString("run_main")))
      )))),
      "matched_sources" -> Json.JArray(Vector(Json.JObject(List(
        "bundle" -> Json.JString("gen/prog.bosatsu_package"),
        "package" -> Json.JString("Bosatsu/Prog"),
        "source" -> Json.JString("test_workspace/Prog.bosatsu")
      )))),
      "runtime_archive" -> Json.JString("c_runtime/libbosatsu.a"),
      "advertised_runtime_hash" -> Json.JString("sha256:" + ("0" * 64))
    ) ++ extraFields).render

  private def state(json: String, files: Seq[(String, MemoryMain.FileContent)]): MemoryMain.State = {
    val initial = MemoryMain.State.empty.withFile(manifestPath, MemoryMain.FileContent.Str(json)).get
    files.foldLeft(initial) { case (acc, (name, contents)) => acc.withFile(file(name), contents).get }
  }

  private def load(json: String, files: (String, MemoryMain.FileContent)*): Result[LocalRuntime[Path]] =
    LocalRuntimeManifest.read(platform, manifestPath)
      .flatMap(LocalRuntime.load(platform, _))
      .runA(state(json, files))

  private def readManifest(json: String): Result[LocalRuntimeManifest[Path]] =
    LocalRuntimeManifest.read(platform, manifestPath).runA(state(json, Nil))

  private def checked[A](result: Result[A]): A = result.fold(err => fail(err.getMessage), identity)

  private def compilePackage(source: String, interfaces: List[Package.Interface]): Package.Compiled = {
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
      case Ior.Left(errors) => fail(errors.toList.mkString("typecheck failed: ", ", ", ""))
      case Ior.Right(value) => value
      case Ior.Both(_, value) => value
    }
    packages.toMap(parsed.name)
  }

  private def rejects[A](result: Result[A], expected: String*): Unit = {
    val msg = result.swap.toOption.getOrElse(fail("accepted an invalid runtime scope")).getMessage
    expected.foreach(s => assert(msg.contains(s), msg))
  }

  test("source-free decode retains per-file membership and adds the builtin Predef implementation once") {
    val first = "snow 雪.pkg"
    val second = "dep.pkg"
    val input = List(first -> bundle(wire("Demo/Z"), wire("Demo/A")), second -> bundle(wire("Dep")))
    val scope = checked(load(graph(second, first, second), input*))
    val names = scope.members.view.mapValues(_.toList.map(_.asString)).toMap
    assertEquals(names, Map(file(first) -> List("Demo/A", "Demo/Z"), file(second) -> List("Dep")))
    assertEquals(scope.packages.toMap.keysIterator.map(_.asString).toList,
      List("Bosatsu/Predef", "Demo/A", "Demo/Z", "Dep"))
    assertEquals(scope.packages.toMap(PackageName.PredefName).lets.size, PackageMap.predefCompiled.lets.size)
    assert(scope.hasBinding(PackageName.PredefName, Identifier.Name("add")))
    assert(!scope.hasBinding(PackageName.parts("Dep"), Identifier.Name("add")))
    val reordered = checked(load(graph(first, second), input.reverse*))
    assertEquals(reordered.members, scope.members)
  }

  test("mixed manifests retain declared scopes, matched sources, components and scoped externals") {
    val manifest = checked(readManifest(mixedGraph()))
    val mixed = manifest.mixed.get
    assertEquals(manifest.packages.toList, List(file("gen/main.bosatsu_package"), file("gen/prog.bosatsu_package")))
    assertEquals(mixed.scopeMaps(file("gen/main.bosatsu_package")).scopeMap, file("gen/member.scope-map.json"))
    assertEquals(mixed.scopeMaps(file("gen/main.bosatsu_package")).directInterfaces, List(file("gen/api.bosatsig")))
    assertEquals(mixed.dependencyContext, file("gen/dependencies.json"))
    assertEquals(mixed.toolchainManifest, file("gen/toolchain.json"))
    val owner = PackageBindings.PackageOwner(
      PackageBindings.Scope.Member(PackageName.parts("Bosatsu/Prog")),
      PackageName.parts("Bosatsu/Prog")
    )
    assertEquals(mixed.externals(owner).map(_.sourceCodeRepr).toList, List("run_main"))
    assertEquals(mixed.matchedSources, List(LocalRuntimeManifest.MatchedSource(
      file("gen/prog.bosatsu_package"),
      PackageName.parts("Bosatsu/Prog"),
      file("test_workspace/Prog.bosatsu")
    )))
    assertEquals(mixed.runtimeArchive, Some(file("c_runtime/libbosatsu.a")))
    assertEquals(mixed.advertisedRuntimeHash, Some("sha256:" + ("0" * 64)))

    // The version-1 loader must never flatten a version-2 graph while the checked
    // scoped loader has not yet been connected.
    val error = LocalRuntimeManifest.read(platform, manifestPath)
      .flatMap(LocalRuntime.load(platform, _))
      .runA(state(mixedGraph(), Nil))
      .swap.toOption.get
    assert(error.getMessage.contains("mixed runtime manifests require checked scoped loading"))
  }

  test("mixed manifests reject duplicate or absent bundle scope-map associations") {
    rejects(readManifest(mixedGraph(Vector(
      scopeAssociation("gen/main.bosatsu_package"),
      scopeAssociation("gen/main.bosatsu_package")
    ))), "duplicate scope-map association")
    rejects(readManifest(mixedGraph(Vector(scopeAssociation("gen/missing.bosatsu_package")))),
      "associated with absent bundle")
  }

  test("mixed manifests reject unknown fields and conflicting core qualification") {
    rejects(readManifest(mixedGraph(extraFields = List("surprise" -> Json.JNull))), "unknown mixed runtime fields", "surprise")
    rejects(readManifest(mixedGraph(extraFields = List(
      "core_library" -> Json.JString("gen/core.bosatsu_lib")
    ))), "cannot both qualify the selected core")
  }

  test("mixed manifests reject duplicate scoped external names and unmatched runtime hashes") {
    val duplicateExternal = Json.JObject(List(
      "scope" -> Json.JObject(List("kind" -> Json.JString("member"), "package" -> Json.JString("Bosatsu/Prog"))),
      "package" -> Json.JString("Bosatsu/Prog"),
      "symbols" -> Json.JArray(Vector(Json.JString("run_main"), Json.JString("run_main")))
    ))
    val base = mixedGraph()
    val parsed = Json.parserFile.parseAll(base).toOption.get.asInstanceOf[Json.JObject]
    val fields = parsed.items.map {
      case ("externals", _) => "externals" -> Json.JArray(Vector(duplicateExternal))
      case pair => pair
    }
    rejects(readManifest(Json.JObject(fields).render), "duplicate native binding")

    val withoutRuntime = Json.JObject(parsed.items.filterNot(_._1 == "runtime_archive"))
      .render
    rejects(readManifest(withoutRuntime), "advertised_runtime_hash requires runtime_archive")
  }

  test("in-memory package readers validate scoped metadata before decoding packages") {
    val local = proto.Packages(
      packages = List(wire("Demo")),
      buildRequirements = Some(proto.BuildRequirements(
        scopedVersion = 1,
        members = List(proto.MemberBuildRequirements(memberName = 1)),
        strings = List("Demo")
      ))
    )
    val imported = proto.Packages(
      packages = List(wire("Client").copy(
        strings = List("Client", "External"),
        imports = List(proto.Imports(packageName = 2))
      )),
      buildRequirements = Some(proto.BuildRequirements(
        scopedVersion = 1,
        members = List(proto.MemberBuildRequirements(
          memberName = 1,
          bindings = List(proto.ScopedBindingRequirement(
            referrer = Some(proto.BuildScope(proto.BuildScope.Value.Member(1))),
            packageName = 2,
            owner = Some(proto.BuildScope(
              proto.BuildScope.Value.Library(proto.LibIdentity(3, Some(proto.Version(major = 1))))
            ))
          )),
          interfaces = List(proto.InterfaceRequirement(2, 4))
        )),
        strings = List("Client", "External", "shared", "0" * 64)
      ))
    )
    val localSignature = proto.Packages(
      packages = List(wire("Client").copy(
        strings = List("Client", "External"),
        imports = List(proto.Imports(packageName = 2))
      )),
      buildRequirements = Some(proto.BuildRequirements(
        scopedVersion = 1,
        members = List(proto.MemberBuildRequirements(
          memberName = 1,
          bindings = List(proto.ScopedBindingRequirement(
            referrer = Some(proto.BuildScope(proto.BuildScope.Value.Member(1))),
            packageName = 2,
            owner = Some(proto.BuildScope(proto.BuildScope.Value.LocalSignature(2)))
          )),
          interfaces = List(proto.InterfaceRequirement(2, 3))
        )),
        strings = List("Client", "External", "0" * 64)
      ))
    )

    def read(bundle: proto.Packages): Result[List[Package.Compiled]] = {
      val content = MemoryMain.FileContent.Bytes(Bytes.fromMessage(bundle))
      val initial = MemoryMain.State.empty.withFile(file("packages.bundle"), content).get
      memory.readPackages(List(file("packages.bundle"))).runA(initial)
    }

    assertEquals(checked(read(local)).map(_.name.asString), List("Demo"))
    rejects(read(local.withBuildRequirements(local.getBuildRequirements.copy(scopedVersion = 0))),
      "legacy build requirements cannot contain member records")
    val explicit = proto.Packages(List(wire("Bosatsu/Predef")))
    List(List(local, explicit), List(explicit, local)).foreach { bundles =>
      rejects(ProtoConverter.packagesFromProtoBundles(bundles, Nil).toEither, "explicit Bosatsu/Predef")
      val files = bundles.zipWithIndex.map { case (value, i) =>
        s"$i.pkg" -> MemoryMain.FileContent.Bytes(Bytes.fromMessage(value))
      }
      rejects(memory.readPackages(files.map(row => file(row._1))).runA(state(graph(), files)),
        "explicit Bosatsu/Predef")
    }
    val iface = proto.Interface(strings = List("Bosatsu/Predef"), packageName = 1)
    rejects(ProtoConverter.packagesFromProtoBundles(List(local), List(iface)).toEither, "explicit Bosatsu/Predef")
    rejects(read(imported), "unavailable imported provider context")
    rejects(read(localSignature), "unavailable local signature context")
  }

  test("standalone scoped evaluation supplies the compiler implementation of Predef") {
    val app = compilePackage("package Demo/App\nfrom Bosatsu/Predef import not as invert\n" +
      "export main\nmain = invert(True)\n", Nil)
    val entry = ProtoConverter.packageToProto(app).get
    val requirements = proto.BuildRequirements(scopedVersion = 1,
      strings = List("Demo/App"), members = List(proto.MemberBuildRequirements(memberName = 1)))
    val content = MemoryMain.FileContent.Bytes(Bytes.fromMessage(
      proto.Packages(List(entry), buildRequirements = Some(requirements))))
    val command = new MainModule(memory).run(List("tool", "eval", "--include", "app.pkg",
      "--main", "Demo/App::main")).fold(help => fail(help.toString), identity)
    checked(command.runA(state(graph(), List("app.pkg" -> content)))) match {
      case dev.bosatsu.tool.Output.EvaluationResult(_, _, doc) =>
        assertEquals(doc.value.render(80), "False")
      case other => fail(s"expected evaluation, got $other")
    }
  }

  test("reject an explicit Predef even when no other group claims it") {
    rejects(load(graph("lib.pkg"), "lib.pkg" -> bundle(wire("Bosatsu/Predef"))),
      "lib.pkg", "Bosatsu/Predef")
  }

  test("reject duplicate owners across bundles before collapsing to a package map") {
    val a = "first.pkg" -> bundle(wire("Demo/Common"))
    val b = "second.pkg" -> bundle(wire("Demo/Common"))
    List(graph("first.pkg", "second.pkg"), graph("second.pkg", "first.pkg")).foreach { json =>
      rejects(load(json, a, b), "duplicate implementation", "Demo/Common", "first.pkg", "second.pkg")
    }
  }

  test("reject duplicate package entries inside one implementation bundle") {
    val member = wire("Demo/One")
    rejects(load(graph("suite.pkg"), "suite.pkg" -> bundle(member, member)),
      "duplicate implementation", "Demo/One", "suite.pkg")
  }

  test("name the owner of a missing implementation even when it is only a transitive dependency") {
    def imports(name: String, dep: String): proto.Package =
      wire(name).copy(strings = List(name, dep), imports = List(proto.Imports(packageName = 2)))
    val app = "app.pkg" -> bundle(imports("App", "Middle"))
    val middle = "middle.pkg" -> bundle(imports("Middle", "Absent"))
    rejects(load(graph("app.pkg", "middle.pkg"), app, middle), "missing package Absent required by Middle")
  }

  test("circular implementation dependencies fail before code generation") {
    val cycle = proto.Imports(packageName = 2)
    val a = wire("First").copy(strings = List("First", "Second"), imports = List(cycle))
    val b = wire("Second").copy(strings = List("Second", "First"), imports = List(cycle))
    rejects(load(graph("loop.pkg"), "loop.pkg" -> bundle(a, b)), "circular dependencies", "First", "Second")
  }

  test("runtime rejects scoped requirements that need unavailable imported providers") {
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
      proto.BuildScope.Value.Library(proto.LibIdentity(3, Some(proto.Version(major = 1))))
    )
    val scopedRequirements = proto.BuildRequirements(
      scopedVersion = 1,
      members = List(proto.MemberBuildRequirements(
        memberName = 1,
        bindings = List(proto.ScopedBindingRequirement(
          referrer = Some(proto.BuildScope(proto.BuildScope.Value.Member(1))),
          packageName = 2,
          owner = Some(owner)
        )),
        interfaces = List(proto.InterfaceRequirement(2, 4))
      )),
      strings = List(clientName.asString, externalName.asString, "shared", "0" * 64)
    )
    val clientBundle = (requirements: proto.BuildRequirements) =>
      MemoryMain.FileContent.Bytes(Bytes.fromMessage(
        proto.Packages(List(ProtoConverter.packageToProto(client).get), buildRequirements = Some(requirements))
      ))
    val externalBundle = MemoryMain.FileContent.Bytes(Bytes.fromMessage(
      proto.Packages(List(ProtoConverter.packageToProto(external).get))
    ))

    rejects(load(
      graph("client.pkg", "external.pkg"),
      "client.pkg" -> clientBundle(scopedRequirements),
      "external.pkg" -> externalBundle
    ), "unavailable imported provider context", externalName.asString)
  }

  test("runtime accepts self-contained scoped requirements") {
    val member = PackageName.parts("Local")
    val requirements = proto.BuildRequirements(
      scopedVersion = 1,
      members = List(proto.MemberBuildRequirements(memberName = 1)),
      strings = List(member.asString)
    )
    val contents = MemoryMain.FileContent.Bytes(Bytes.fromMessage(proto.Packages(
      List(wire(member.asString)), buildRequirements = Some(requirements)
    )))
    val runtime = checked(load(graph("local.pkg"), "local.pkg" -> contents))
    assertEquals(runtime.members(file("local.pkg")).toList, List(member))
  }

  test("empty, corrupt and misidentified bundles have file diagnostics") {
    val name = "input.pkg"
    val json = graph(name)
    rejects(load(json), "cannot read implementation bundle", name)
    rejects(load(json, name -> bundle()), "empty implementation bundle", name)
    rejects(load(json, name -> bundle(wire("not/a/package"))), "invalid package name", name)
    rejects(load(json, name -> bundle(wire("Real").copy(packageName = 0))), "invalid package name", name)
    rejects(load(json, name -> MemoryMain.FileContent.Bytes(Bytes.copyFromArray(Array(10.toByte, 80.toByte)))),
      "cannot read implementation bundle", name)
    val signature = proto.Interfaces(List(proto.Interface(strings = List("Demo"), packageName = 1)))
    rejects(load(json, name -> MemoryMain.FileContent.Bytes(Bytes.fromMessage(signature))), name)
  }

  test("runtime manifest schema and scope errors precede all implementation reads") {
    val base = """{"schema_version":1,"kind":"local","packages":["lib.pkg"],"externals":[]}"""
    val cases = List(
      base.replace("\"local\"", "\"library\"") -> "unsupported runtime scope",
      base.replace("\"schema_version\":1", "\"schema_version\":2") -> "unsupported schema version",
      base.replace("\"externals\":[]", "\"externals\":[],\"libraries\":[\"v1.lib\"]") -> "unknown local runtime fields",
      base.replace("[\"lib.pkg\"]", "[]") -> "at least one implementation",
      base.replace("[\"lib.pkg\"]", "[\"\"]") -> "nonempty string",
      base.replace("[\"lib.pkg\"]", "\"lib.pkg\"") -> "packages",
      base.replace("\"externals\":[]", "\"externals\":null") -> "externals",
      base.replace("\"kind\":\"local\"", "\"kind\":\"local\",\"kind\":\"local\"") -> "repeated JSON fields"
    )
    cases.foreach { case (json, reason) => rejects(load(json), "runtime.json", reason) }
  }

  test("binding provider declarations validate package and symbol identities") {
    val base = """{"schema_version":1,"kind":"local","packages":["one.pkg"],"externals":[BINDINGS]}"""
    val valid = """{"package":"Demo/Api","symbols":["call"]}"""
    val one = "one.pkg" -> bundle(wire("Demo/Api"))
    val cases = List(
      valid.replace("Demo/Api", "bad") -> "package",
      valid.replace("\"call\"", "\"Ctor\"") -> "symbols",
      valid.replace("[\"call\"]", "[]") -> "at least one external symbol",
      valid.replace("[\"call\"]", "[\"call\",\"call\"]") -> "duplicate native binding",
      valid.replace("\"symbols\":", "\"scope\":\"private-v2\",\"symbols\":") -> "unknown native binding fields",
      s"$valid,$valid" -> "duplicate native binding",
      valid -> "Demo/Api::call has no external declaration",
      valid.replace("Demo/Api", "Missing") -> "missing package Missing"
    )
    cases.foreach { case (rows, expected) => rejects(load(base.replace("BINDINGS", rows), one), expected) }
  }
}
