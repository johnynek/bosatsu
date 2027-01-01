package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.syntax.all._
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.{
  Bytes,
  CompileOptions,
  EntryPoints,
  Identifier,
  Json,
  Kind,
  LocationMap,
  Package,
  PackageMap,
  PackageName,
  Par,
  Referant,
  Region
}
import dev.bosatsu.IorMethods.IorExtension
import scala.collection.immutable.SortedMap
import scala.concurrent.duration.DurationInt

class LibConfigTest extends munit.FunSuite {
  override val munitTimeout = 90.seconds

  private def iface(pn: PackageName): Package.Interface =
    Package[Nothing, Nothing, Referant[Kind.Arg], Unit](pn, Nil, Nil, ())

  private def lib(
      name: String,
      v: Version,
      exports: List[PackageName],
      publicDeps: List[proto.LibDependency]
  ): DecodedLibrary[Algo.Blake3] = {
    val protoLib = proto.Library(
      name = name,
      descriptor = Some(proto.LibDescriptor(version = Some(v.toProto))),
      publicDependencies = publicDeps
    )

    DecodedLibrary(
      Name(name),
      v,
      // well formed, but not the hash of any bytes
      HashValue[Algo.Blake3]("00" * 32),
      protoLib,
      exports.map(iface),
      PackageMap.empty
    )
  }

  test("a configured or CLI selector alone can use a private type provider") {
    val v = Version(1, 0, 0)
    val api = typeCheckOne("package Host\nexport Check\ntype Check = Test\n")
      .toMap(PackageName.parts("Host")).toIface
    val dep = lib("host", v, Nil, Nil).copy(interfaces = List(api))
    val selector = EntryPoints.parse("Host::Check").fold(msg => fail(msg), identity)
    val conf = LibConfig.init(Name("app"), "repo", v)
      .copy(private_deps = List(Library.dep("host", v)))
    def check(config: LibConfig, extra: List[dev.bosatsu.rankn.Type]) =
      config.validatePacks(None, Nil, List(dep), List(dep), Nil, extra)
    assert(check(conf, Nil).isInvalid)
    assert(check(conf.copy(test_types = Some(List(selector))), Nil).isValid)
    assert(check(conf, List(selector)).isValid)
  }

  test("a major release preserves history without decoding obsolete packages") {
    val dep = Library.dep("old_dependency", Version(1, 0, 0))
    val old = lib("root", Version(1, 2, 3), Nil, List(dep))
    val next = Version(2, 0, 0)
    val previous = PreviousLibrary.load[Option, Algo.Blake3](old.toHashed, next) {
      _ => fail("a major release does not compare the previous API")
    }
    val desc = proto.LibDescriptor(
      version = Some(old.version.toProto),
      hashes = List(old.hashValue.toIdent)
    )
    val conf = LibConfig.init(old.name, "repo", next).copy(previous = Some(desc))
    assertEquals(previous.toList.flatMap(_.publicDepsForDiff), Nil)
    val built = conf.assemble[Region]("rev", previous, Nil, Nil, Nil, Nil)
      .fold(errs => fail(errs.show), identity)
    assertEquals(built.depth, old.protoLib.depth + 1)
    assertEquals(built.history.flatMap(_.previousMajor), Some(desc))
    val wrongHash = conf.copy(previous = Some(desc.copy(hashes = List("wrong"))))
    assert(wrongHash.validatePreviousHist(previous).isInvalid)
  }

  test("a history link carries the locations the config declares for that release") {
    val old = lib("root", Version(1, 2, 3), Nil, Nil)
    val v200 = Version(2, 0, 0)
    val previous = PreviousLibrary.load[Option, Algo.Blake3](old.toHashed, v200) {
      _ => fail("a major release does not compare the previous API")
    }
    val oldLink = proto.LibDescriptor(
      version = Some(old.version.toProto),
      hashes = List(old.hashValue.toIdent),
      uris = List(
        "https://example.com/root-v1.2.3.bosatsu_lib",
        "https://mirror.example.com/root-v1.2.3.bosatsu_lib"
      )
    )
    val conf200 =
      LibConfig.init(old.name, "repo", v200).copy(previous = Some(oldLink))
    val built200 = conf200.assemble[Region]("rev", previous, Nil, Nil, Nil, Nil)
      .fold(errs => fail(errs.show), identity)
    assertEquals(
      built200.history,
      Some(proto.LibHistory(previousMajor = Some(oldLink)))
    )

    // the next release links 2.0.0 and still says where 1.2.3 is
    val dec200 = DecodedLibrary[Algo.Blake3](
      old.name,
      v200,
      HashValue[Algo.Blake3]("01" * 32),
      built200,
      Nil,
      PackageMap.empty
    )
    val link200 = proto.LibDescriptor(
      version = Some(v200.toProto),
      hashes = List(dec200.hashValue.toIdent),
      uris = List("https://example.com/root-v2.0.0.bosatsu_lib")
    )
    val conf201 = LibConfig.init(old.name, "repo", Version(2, 0, 1))
      .copy(previous = Some(link200))
    val built201 =
      conf201.assemble[Region]("rev", Some(dec200), Nil, Nil, Nil, Nil)
        .fold(errs => fail(errs.show), identity)
    assertEquals(
      built201.history,
      Some(
        proto.LibHistory(
          previousPatch = Some(link200),
          previousMajor = Some(oldLink)
        )
      )
    )

    // locations declared for some other release are not attached to this one
    val otherRelease = conf201.copy(previous =
      Some(link200.copy(version = Some(Version(1, 9, 9).toProto)))
    )
    val unchecked = otherRelease
      .unvalidatedAssemble[Region](Some(dec200), "rev", Nil, Nil)
      .fold(err => fail(err.getMessage), identity)
    assertEquals(
      unchecked.history.flatMap(_.previousPatch),
      Some(link200.copy(uris = Nil))
    )
    // nor are locations declared with a pin the previous library does not match
    val otherBytes = conf201.copy(previous =
      Some(link200.copy(hashes = List("blake3:" + ("02" * 32))))
    )
    assertEquals(
      otherBytes
        .unvalidatedAssemble[Region](Some(dec200), "rev", Nil, Nil)
        .fold(err => fail(err.getMessage), identity)
        .history
        .flatMap(_.previousPatch),
      Some(link200.copy(uris = Nil))
    )
  }

  test("a new history link records both hashes, and the config may pin the previous release by either") {
    val unhashed = lib("root", Version(1, 2, 3), Nil, Nil)
    val bytes = Bytes.fromMessage(unhashed.protoLib)
    // as read from a file: the hash is the hash of the library's bytes
    val old = unhashed.copy(hashValue = Algo.hash[Algo.Blake3](bytes))
    val blake3 = old.hashValue.toIdent
    val sha256 = Algo.hash[Algo.Sha256](bytes).toIdent
    val v200 = Version(2, 0, 0)
    val previous = PreviousLibrary.load[Option, Algo.Blake3](old.toHashed, v200) {
      _ => fail("a major release does not compare the previous API")
    }

    def assembleWith(pins: List[String]) =
      LibConfig
        .init(old.name, "repo", v200)
        .copy(previous =
          Some(
            proto.LibDescriptor(
              version = Some(old.version.toProto),
              hashes = pins
            )
          )
        )
        .assemble[Region]("rev", previous, Nil, Nil, Nil, Nil)

    List(List(blake3), List(sha256), List(blake3, sha256)).foreach { pins =>
      val built = assembleWith(pins).fold(errs => fail(errs.show), identity)
      assertEquals(
        built.history.flatMap(_.previousMajor).toList.flatMap(_.hashes),
        List(blake3, sha256),
        pins.mkString(", ")
      )
    }

    // a wrong or malformed pin of either kind is refused, even next to a
    // right one
    val wrong = "0" * 64
    List(
      List(blake3, s"sha256:$wrong"),
      List(s"blake3:$wrong", sha256),
      List(s"sha256:$wrong"),
      List(blake3, "sha256:abc"),
      Nil
    ).foreach { pins =>
      assert(assembleWith(pins).isInvalid, pins.mkString(", "))
    }
  }

  test("patch and minor releases still require the previous API and dependencies") {
    val dep = Library.dep("dependency", Version(1, 0, 0))
    val old = lib("root", Version(1, 2, 3), Nil, List(dep))
    List(Version(1, 2, 4), Version(1, 3, 0)).foreach { next =>
      def load(result: Option[DecodedLibrary[Algo.Blake3]]) =
        PreviousLibrary.load[Option, Algo.Blake3](old.toHashed, next)(_ => result)

      assert(load(None).isEmpty)
      assertEquals(load(Some(old)).toList.flatMap(_.publicDepsForDiff), List(dep))
    }
  }

  test("validation rejects skipped versions and history loaded for a different release") {
    val old = lib("root", Version(1, 2, 3), Nil, Nil)
    val history = PreviousLibrary.load[Option, Algo.Blake3](old.toHashed, Version(2, 0, 0)) {
      _ => fail("a major release only needs history")
    }

    def errors(next: Version, previous: Option[PreviousLibrary[Algo.Blake3]]) =
      LibConfig.init(old.name, "repo", next)
        .validatePacks(previous, Nil, Nil, Nil, Nil, Nil)
        .fold(_.toList, _ => fail(s"expected validation to reject $next"))

    val skipped = Version(1, 2, 5)
    assertEquals(
      errors(skipped, Some(old)),
      List(LibConfig.Error.VersionNotAdjacent(old.version, skipped))
    )
    assertEquals(
      errors(Version(1, 2, 4), history),
      List(LibConfig.Error.InvalidPreviousLib("API comparison needs decoded packages", old.protoLib))
    )
  }

  private def typeCheckOne(src: String): PackageMap.Compiled =
    Par.noParallelism {
      val pack = dev.bosatsu.Parser.unsafeParse(Package.parser, src)
      val nel =
        cats.data.NonEmptyList.one((("test", LocationMap(src)), pack))
      PackageMap
        .typeCheckParsed(nel, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(
          errs => fail(errs.toList.mkString("typecheck failed: ", "\n", "")),
          identity
        )
    }

  private def typeCheckAll(srcs: List[String]): PackageMap.Compiled =
    Par.noParallelism {
      val parsed = cats.data.NonEmptyList.fromList(srcs.zipWithIndex.map { case (src, idx) =>
        ((idx.toString, LocationMap(src)), dev.bosatsu.Parser.unsafeParse(Package.parser, src))
      }).getOrElse(fail("expected at least one source"))

      PackageMap
        .typeCheckParsed(parsed, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(
          errs => fail(errs.toList.mkString("typecheck failed: ", "\n", "")),
          identity
        )
    }

  private def decodeConfig(jsonStr: String): LibConfig = {
    val json = Json.parserFile.parseAll(jsonStr) match {
      case Right(value) => value
      case Left(err)    => fail(s"failed to parse config json: $err")
    }

    Json.Reader[LibConfig].read(Json.Path.Root, json) match {
      case Right(value)         => value
      case Left((msg, got, jp)) =>
        fail(show"failed to decode config json: $msg, got=$got at $jp")
    }
  }
  test("duplicate package reports dependency paths") {
    val v = Version(1, 0, 0)

    val depA = Library.dep("a", v)
    val depB = Library.dep("b", v)
    val depC = Library.dep("c", v)
    val depD = Library.dep("d", v)

    val dupPack = PackageName.parts("Bosatsu", "Dup")
    val aPack = PackageName.parts("Bosatsu", "A")
    val bPack = PackageName.parts("Bosatsu", "B")

    val libC = lib("c", v, dupPack :: Nil, Nil)
    val libD = lib("d", v, dupPack :: Nil, Nil)
    val libA = lib("a", v, aPack :: Nil, depC :: Nil)
    val libB = lib("b", v, bPack :: Nil, depD :: Nil)

    val conf = LibConfig(
      name = Name("root"),
      repo_uri = "repo",
      next_version = v,
      previous = None,
      exported_packages = Nil,
      all_packages = Nil,
      public_deps = depA :: Nil,
      private_deps = depB :: Nil,
      test_types = None,
      main_types = None,
      default_main = None
    )

    val res = conf.validatePacks(
      previous = None,
      packs = Nil,
      deps = Nil,
      publicDepClosureLibs = List(libA, libB, libC, libD),
      prevPublicDepLibs = Nil,
      extraEntryTypes = Nil
    )

    val dup = res match {
      case cats.data.Validated.Invalid(nec) =>
        nec.toList
          .collectFirst { case e: LibConfig.Error.DuplicatePackage =>
            e
          }
          .getOrElse(fail("missing DuplicatePackage error"))
      case cats.data.Validated.Valid(_) =>
        fail("expected DuplicatePackage error")
    }

    def showRef(ref: LibConfig.LibRef): String =
      s"${ref.name.name}:${ref.version}"

    val paths =
      dup.libs.toList.map(lp => lp.path.toList.map(showRef)).toSet

    val root = s"root:${v}"
    val expected = Set(
      List(root, s"a:${v}", s"c:${v}"),
      List(root, s"b:${v}", s"d:${v}")
    )

    assertEquals(paths, expected)
  }

  test("extra packages ignores Predef") {
    val pm = typeCheckOne(
      """package My/Hello
        |
        |x = 1
        |""".stripMargin
    )

    val predefPack = pm.toMap(PackageName.PredefName)
    val helloPack = pm.toMap(PackageName.parts("My", "Hello"))

    val conf = LibConfig(
      name = Name("root"),
      repo_uri = "repo",
      next_version = Version(0, 0, 1),
      previous = None,
      exported_packages = Nil,
      all_packages = Nil,
      public_deps = Nil,
      private_deps = Nil,
      test_types = None,
      main_types = None,
      default_main = None
    )

    val res = conf.validatePacks(
      previous = None,
      packs = List(predefPack, helloPack),
      deps = Nil,
      publicDepClosureLibs = Nil,
      prevPublicDepLibs = Nil,
      extraEntryTypes = Nil
    )

    val extra = res match {
      case cats.data.Validated.Invalid(nec) =>
        nec.toList
          .collectFirst { case e: LibConfig.Error.ExtraPackages => e }
          .getOrElse(fail("missing ExtraPackages error"))
      case cats.data.Validated.Valid(_) =>
        fail("expected ExtraPackages error")
    }

    val names = extra.nel.toList.map(_.name)
    assertEquals(names, List(helloPack.name))
  }

  test("init defaults all_packages to .*") {
    val conf = LibConfig.init(Name("root"), "repo", Version(0, 0, 1))
    assertEquals(conf.allPackages.map(_.asString), List(".*"))
  }

  test("lib config defaults doc_base_url to none") {
    val conf = LibConfig.init(Name("root"), "repo", Version(0, 0, 1))
    val encoded = Json.Writer.write(conf).render
    assert(!encoded.contains("doc_base_url"), encoded)
    val decoded = decodeConfig(encoded)
    assertEquals(decoded.docBaseUrl, None)
  }

  test("lib config doc_base_url json round-trips") {
    val conf = LibConfig
      .init(Name("root"), "repo", Version(0, 0, 1))
      .copy(doc_base_url = Some("https://docs.example.com/root/"))

    val encoded = Json.Writer.write(conf).render
    assert(encoded.contains("doc_base_url"), encoded)
    val decoded = decodeConfig(encoded)
    assertEquals(decoded.docBaseUrl, conf.docBaseUrl)
  }

  test("entry types round-trip in priority order and retain explicit empty lists") {
    val types = List("exists a. MyLib::Work[a]", "MyLib::Work[Bosatsu/Predef::Int]")
      .map(input => EntryPoints.parse(input).fold(msg => fail(msg), identity))
    val conf = LibConfig.init(Name("root"), "repo", Version(0, 0, 1))
    assertEquals(decodeConfig(Json.Writer.write(conf).render).entryPoints, EntryPoints.default)
    val configured = conf.copy(main_types = Some(types), test_types = Some(Nil))
    val decoded = decodeConfig(Json.Writer.write(configured).render)
    assertEquals(decoded.entryPoints, configured.entryPoints)
  }

  test("lib config default_main json round-trips via PackageName companion codecs") {
    val conf = LibConfig
      .init(Name("root"), "repo", Version(0, 0, 1))
      .copy(default_main = Some(PackageName.parts("My", "Main")))

    val decoded = decodeConfig(Json.Writer.write(conf).render)
    assertEquals(decoded.defaultMain, conf.defaultMain)
  }

  test("lib config dep lists omit empty fields and decode missing fields as nil") {
    val conf = LibConfig.init(Name("root"), "repo", Version(0, 0, 1))
    val encoded = Json.Writer.write(conf).render

    assert(!encoded.contains("public_deps"), encoded)
    assert(!encoded.contains("private_deps"), encoded)

    val decoded = decodeConfig(encoded)
    assertEquals(decoded.publicDeps, Nil)
    assertEquals(decoded.privateDeps, Nil)
  }

  test("lib config dep list serde omits nil fields but preserves non-empty deps") {
    val privateDep = Library.dep("dep-lib", Version(1, 2, 3))
    val conf = LibConfig
      .init(Name("root"), "repo", Version(0, 0, 1))
      .copy(private_deps = privateDep :: Nil)

    val encoded = Json.Writer.write(conf).render

    assert(!encoded.contains("public_deps"), encoded)
    assert(encoded.contains("private_deps"), encoded)

    val decoded = decodeConfig(encoded)
    assertEquals(decoded.publicDeps, Nil)
    assertEquals(decoded.privateDeps, privateDep :: Nil)
  }

  test("assemble writes doc_base_url into library metadata") {
    val pm = typeCheckOne(
      """package My/Hello
        |
        |export x,
        |
        |x = 1
        |""".stripMargin
    )
    val pack = pm.toMap(PackageName.parts("My", "Hello"))

    val conf = LibConfig(
      name = Name("root"),
      repo_uri = "repo",
      next_version = Version(0, 0, 1),
      previous = None,
      exported_packages = List(LibConfig.PackageFilter.Name(pack.name)),
      all_packages = List(LibConfig.PackageFilter.Name(pack.name)),
      public_deps = Nil,
      private_deps = Nil,
      test_types = None,
      main_types = None,
      default_main = None,
      doc_base_url = Some("https://docs.example.com/root")
    )

    val assembled = conf.unvalidatedAssemble(
      previous = None,
      vcsIdent = "deadbeef",
      packs = List(pack),
      unusedTrans = Nil
    ) match {
      case Right(value) => value
      case Left(err)    => fail(show"failed to assemble library: ${err.toString}")
    }

    assertEquals(assembled.docBaseUrl, conf.docBaseUrl)
  }

  test("validatePacks rejects exposed private same-library packages") {
    val compiled = typeCheckAll(
      List(
        """package Same/Base
          |export Shared()
          |
          |struct Shared
          |""".stripMargin,
        """package Same/User
          |from Same/Base import Shared
          |export wrap
          |exposes Same/Base
          |
          |def wrap(value: Shared) -> Shared:
          |  value
          |""".stripMargin
      )
    )

    val basePack = compiled.toMap(PackageName.parts("Same", "Base"))
    val userPack = compiled.toMap(PackageName.parts("Same", "User"))

    val conf = LibConfig(
      name = Name("root"),
      repo_uri = "repo",
      next_version = Version(0, 0, 1),
      previous = None,
      exported_packages = List(LibConfig.PackageFilter.Name(userPack.name)),
      all_packages = List(
        LibConfig.PackageFilter.Name(basePack.name),
        LibConfig.PackageFilter.Name(userPack.name)
      ),
      public_deps = Nil,
      private_deps = Nil,
      test_types = None,
      main_types = None,
      default_main = None
    )

    val res = conf.validatePacks(
      previous = None,
      packs = List(basePack, userPack),
      deps = Nil,
      publicDepClosureLibs = Nil,
      prevPublicDepLibs = Nil,
      extraEntryTypes = Nil
    )

    val err =
      res match {
        case cats.data.Validated.Invalid(nec) =>
          nec.toList
            .collectFirst { case e: LibConfig.Error.IllegalVisibleDep => e }
            .getOrElse(fail("missing IllegalVisibleDep error"))
        case cats.data.Validated.Valid(_) =>
          fail("expected IllegalVisibleDep error")
      }

    assertEquals(err.invalid, basePack.name)
  }

  test("api diffs follow constructors of types exported with them, not of opaque types") {
    // Built the way validatePacks builds the env: Dep's types reach the diff of
    // Main only through exportedTypeEnv, and Dep's own exports are diffed
    // directly.
    val depName = PackageName.parts("Dep")
    val mainName = PackageName.parts("Main")

    def dep(extraField: Boolean): String = {
      val extra = if (extraField) ", extra: Int" else ""
      val extraArg = if (extraField) ", x" else ""
      s"""package Dep
         |export Open(), Hidden, mk_hidden
         |
         |struct Open(a: Int$extra)
         |
         |struct Hidden(b: Int$extra)
         |
         |def mk_hidden(x: Int) -> Hidden: Hidden(x$extraArg)
         |""".stripMargin
    }

    val main =
      """package Main
        |from Dep import Open, Hidden
        |export use_open, use_hidden
        |exposes Dep
        |
        |def use_open(o: Open) -> Open: o
        |
        |def use_hidden(h: Hidden) -> Hidden: h
        |""".stripMargin

    val predefTypes =
      Package.interfaceOf(PackageMap.predefCompiled).exportedTypeEnv

    def version(extraField: Boolean) = {
      val pm = typeCheckAll(List(dep(extraField), main))
      val env = predefTypes ++
        pm.toMap(depName).exportedTypeEnv ++
        pm.toMap(mainName).exportedTypeEnv
      (
        SortedMap(
          depName -> pm.toMap(depName).exports,
          mainName -> pm.toMap(mainName).exports
        ),
        env
      )
    }

    val (prevExports, prevEnv) = version(extraField = false)
    val (currExports, currEnv) = version(extraField = true)

    val diffs =
      ApiDiff(prevExports, prevEnv, currExports, currEnv).fold(
        errs => fail(errs.toList.mkString("api diff failed: ", "\n", "")),
        _.toMap.view.mapValues(_.toList).toMap
      )

    // Open's constructor is public, so adding a field changes use_open.
    // Hidden's is private, so use_hidden's API is unchanged.
    assertEquals(
      diffs.getOrElse(mainName, Nil).collect { case ApiDiff.ChangedValue(name, _) => name },
      List[Identifier.Bindable](Identifier.Name("use_open"))
    )
    // Dep's own diff likewise reports Open's new field and nothing for Hidden.
    assertEquals(
      diffs.getOrElse(depName, Nil).map {
        case ApiDiff.ConstructorParamAdded(_, cons, _, _, field, _) => (cons, field)
        case other => fail(s"unexpected diff in Dep: $other")
      }.distinct,
      List((Identifier.Constructor("Open"), Identifier.Name("extra")))
    )
  }
}
