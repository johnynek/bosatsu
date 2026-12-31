package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.{
  Bytes,
  CompileOptions,
  LocationMap,
  Package,
  PackageMap,
  Par,
  Parser,
  ProtoConverter
}
import dev.bosatsu.hashing.Algo
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import LibConfig.LibHistoryMethods

/** Typed, serialized inspection graphs shared by core and candidate-jar tests.
  */
private[bosatsu] object LibraryInspectionFixtures {
  final case class File(path: String, bytes: Array[Byte])

  final private[library] case class Built(
      name: Name,
      version: Version,
      pack: Package.Compiled,
      protoLib: proto.Library,
      bytes: Array[Byte]
  ) {
    def path: String =
      s"test_workspace/inspect_library/${Library.defaultFileName(name, version)}"
    def blake3: String = Algo.hashBytes[Algo.Blake3](bytes).hex
    def sha256: String = Algo.hashBytes[Algo.Sha256](bytes).hex
  }

  private val version1 = Version(1, 0, 0)
  private val version2 = Version(2, 0, 0)

  private def compiled(
      source: String,
      dependencies: List[Built]
  ): Package.Compiled = {
    val parsed = Parser.unsafeParse(Package.parser, source)
    val interfaces = Package.interfaceOf(PackageMap.predefCompiled) ::
      dependencies.map(dep => Package.interfaceOf(dep.pack))
    val typed = Par.noParallelism {
      PackageMap
        .typeCheckParsed(
          NonEmptyList.one(
            (("inspection fixture", LocationMap(source)), parsed)
          ),
          interfaces,
          "<predef>",
          CompileOptions.Default
        )
        .strictToValidated
        .fold(
          errors => throw new AssertionError(errors.toList.mkString("\n")),
          identity
        )
    }
    typed.toMap(parsed.name)
  }

  private def dependency(library: Built): proto.LibDependency =
    proto.LibDependency(
      name = library.name.name,
      desc = Some(
        proto.LibDescriptor(
          version = Some(library.version.toProto),
          hashes = List(s"blake3:${library.blake3}"),
          uris = List(
            s"https://example.invalid/${Library.defaultFileName(library.name, library.version)}"
          )
        )
      )
    )

  /** A release with the edges a compiled library records, and nothing else set.
    */
  private[library] def release(
      name: String,
      version: Version,
      source: String,
      public: List[Built],
      privateDeps: List[Built]
  ): Built =
    build(name, version, source, public = public, privateDeps = privateDeps)

  private def build(
      name: String,
      version: Version,
      source: String,
      public: List[Built] = Nil,
      privateDeps: List[Built] = Nil,
      unusedTransitivePublic: List[Built] = Nil,
      legacyInterfaces: Boolean = false,
      embeddedPredef: Boolean = false
  ): Built = {
    val pack = compiled(source, public ::: privateDeps)
    val iface = ProtoConverter.interfaceToProto(Package.interfaceOf(pack)).get
    val embedded =
      if (embeddedPredef)
        List(ProtoConverter.packageToProto(PackageMap.predefCompiled).get)
      else Nil
    val raw = proto.Library(
      name = name,
      descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
      exportedIfaces = List(
        if (legacyInterfaces) iface.copy(signatureDependencies = None)
        else iface
      ),
      internalPackages =
        embedded ::: List(ProtoConverter.packageToProto(pack).get),
      publicDependencies = public.map(dependency),
      privateDependencies = privateDeps.map(dependency),
      unusedTransitivePublicDependencies =
        unusedTransitivePublic.map(dependency)
    )
    Built(Name(name), version, pack, raw, raw.toByteArray)
  }

  private lazy val common = build(
    "common",
    version1,
    """package Common/Util
      |export common_value, Box()
      |struct Box(value: Int)
      |common_value = 40
      |""".stripMargin
  )

  private lazy val legacy = build(
    "legacy",
    version1,
    """package Legacy/Api
      |export legacy_value
      |legacy_value = 7
      |""".stripMargin
  )

  private lazy val publicChild = build(
    "public_child",
    version1,
    """package Public/Child
      |from Common/Util import common_value, Box
      |export public_value, make_box
      |exposes Common/Util
      |public_value = common_value
      |make_box = Box
      |""".stripMargin,
    public = List(common, legacy),
    legacyInterfaces = true
  )

  private lazy val privateChild = build(
    "private_child",
    version1,
    """package Private/Child
      |from Common/Util import common_value
      |export private_value
      |private_value = common_value
      |""".stripMargin,
    privateDeps = List(common)
  )

  private lazy val sharedV1 = build(
    "shared",
    version1,
    """package Shared/Api
      |export pick
      |def pick(value: Int) -> Int: value
      |""".stripMargin
  )

  private lazy val sharedV2 = build(
    "shared",
    version2,
    """package Shared/Api
      |export pick
      |def pick(flag: Bool) -> Int: 2 if flag else 0
      |""".stripMargin
  )

  private lazy val helper = build(
    "helper",
    version1,
    """package Helper
      |from Shared/Api import pick
      |export result
      |result = pick(True)
      |""".stripMargin,
    privateDeps = List(sharedV2)
  )

  private lazy val parent = build(
    "parent",
    version1,
    """package Parent
      |from Shared/Api import pick
      |from Helper import result
      |export total
      |total = (pick(1), result)
      |""".stripMargin,
    privateDeps = List(sharedV1, helper)
  )

  private lazy val embedded = build(
    "embedded",
    version1,
    """package Demo/Embedded
      |from Bosatsu/Predef import add
      |export answer
      |answer = add(1, 2)
      |""".stripMargin,
    embeddedPredef = true
  )

  private val mixedScopeLibraries: List[Built] =
    List(common, sharedV1, sharedV2, helper, parent, embedded)
  private val mixedScopeArtifacts: List[Built] = List(helper, parent, embedded)

  private lazy val nativeApiV1 = build(
    "native_api",
    version1,
    """package Native/Api
      |export native_value
      |external def native_value(value: Int) -> Int
      |""".stripMargin
  )

  private lazy val nativeApiV2 = build(
    "native_api",
    version2,
    """package Native/Api
      |export native_value
      |external def native_value(value: Int) -> Int
      |""".stripMargin
  )

  private lazy val left = build(
    "left",
    version1,
    """package Left
      |from Shared/Api import pick
      |export answer
      |answer = pick(1)
      |""".stripMargin,
    privateDeps = List(sharedV1)
  )

  private lazy val right = build(
    "right",
    version1,
    """package Right
      |from Shared/Api import pick
      |export answer
      |answer = pick(True)
      |""".stripMargin,
    privateDeps = List(sharedV2)
  )

  private lazy val parser = build(
    "parser",
    version1,
    """package Parser
      |from Public/Child import public_value
      |from Private/Child import private_value
      |from Left import answer as left_answer
      |from Right import answer as right_answer
      |export parse_score
      |parse_score = (public_value, private_value, left_answer, right_answer)
      |private_helper = 1
      |""".stripMargin,
    public = List(publicChild),
    privateDeps = List(privateChild, left, right),
    unusedTransitivePublic = List(common, legacy)
  )

  private val parserLibraries: List[Built] = List(
    common,
    legacy,
    publicChild,
    privateChild,
    sharedV1,
    sharedV2,
    left,
    right,
    parser
  )

  val parserFixtureCount: Int = parserLibraries.size

  private lazy val equalApiV1 = build(
    "equal_api",
    version1,
    """package Equal/Api
      |export Token()
      |struct Token(value: Int)
      |private_value = 1
      |""".stripMargin
  )

  private lazy val equalApiV2 = build(
    "equal_api",
    version2,
    """package Equal/Api
      |export Token()
      |struct Token(value: Int)
      |private_value = 2
      |""".stripMargin
  )

  private lazy val equalLeft = build(
    "equal_left",
    version1,
    """package Equal/Left
      |from Equal/Api import Token
      |export token
      |exposes Equal/Api
      |token = Token(1)
      |""".stripMargin,
    public = List(equalApiV1)
  )

  private lazy val equalRightV1 = build(
    "equal_right",
    version1,
    """package Equal/Right
      |from Equal/Api import Token
      |export token
      |exposes Equal/Api
      |token = Token(2)
      |""".stripMargin,
    public = List(equalApiV1)
  )

  private lazy val equalRightV2 = build(
    "equal_right",
    version2,
    """package Equal/Right
      |from Equal/Api import Token
      |export token
      |exposes Equal/Api
      |token = Token(2)
      |""".stripMargin,
    public = List(equalApiV2)
  )

  private lazy val namedApiV1 = build(
    "named_api",
    version1,
    """package Names/One
      |export One()
      |struct One(value: Int)
      |""".stripMargin
  )

  private lazy val namedApiV2 = build(
    "named_api",
    version2,
    """package Names/Two
      |export Two()
      |struct Two(value: Int)
      |""".stripMargin
  )

  private lazy val namedLeft = build(
    "named_left",
    version1,
    """package Names/Left
      |from Names/One import One
      |export value
      |exposes Names/One
      |value = One(1)
      |""".stripMargin,
    public = List(namedApiV1)
  )

  private lazy val namedRight = build(
    "named_right",
    version1,
    """package Names/Right
      |from Names/Two import Two
      |export value
      |exposes Names/Two
      |value = Two(2)
      |""".stripMargin,
    public = List(namedApiV2)
  )

  private lazy val incompatibleCore = build(
    "bosatsu",
    version2,
    """package Incompatible/Core
      |export foreign_value
      |foreign_value = 1
      |""".stripMargin
  )

  private lazy val privateCoreConflict = build(
    "private_core_conflict",
    version1,
    """package Core/Conflict
      |export value
      |value = 1
      |""".stripMargin,
    privateDeps = List(incompatibleCore)
  )

  private val scopedLibraries: List[Built] = List(
    equalApiV1,
    equalApiV2,
    equalLeft,
    equalRightV1,
    equalRightV2,
    namedApiV1,
    namedApiV2,
    namedLeft,
    namedRight
  )

  private val coreConflictLibraries: List[Built] = List(
    incompatibleCore,
    privateCoreConflict
  )

  private val nativeLibraries: List[Built] = List(nativeApiV1, nativeApiV2)

  // Releases for stand-in tests, kept in memory only. `stand_dep` 1.1.0 adds
  // an export to 1.0.0 and changes the value of `first`, so a test can tell
  // which release a dependent ran against. `stand_user` was built against
  // 1.0.0, `stand_top` against `stand_user`, and `stand_other` against 1.1.0.
  private lazy val standDepV10 = build(
    "stand_dep",
    Version(1, 0, 0),
    """package Stand/Dep
      |export first
      |first = 1
      |""".stripMargin
  )

  private lazy val standDepV11 = build(
    "stand_dep",
    Version(1, 1, 0),
    """package Stand/Dep
      |export first, second
      |first = 10
      |second = 2
      |""".stripMargin
  )

  // Two releases that claim the 1.x line without keeping its API: one drops
  // `first`, the other changes its type. Declaring either as a stand-in for
  // 1.0.0 is a false claim, which nothing checks when the graph is verified.
  private lazy val standDepWithoutFirst = build(
    "stand_dep",
    Version(1, 2, 0),
    """package Stand/Dep
      |export second
      |second = 2
      |""".stripMargin
  )

  private lazy val standDepRetyped = build(
    "stand_dep",
    Version(1, 3, 0),
    """package Stand/Dep
      |export first
      |first = "ten"
      |""".stripMargin
  )

  private lazy val standUser = build(
    "stand_user",
    version1,
    """package Stand/User
      |from Stand/Dep import first
      |export total
      |total = first
      |""".stripMargin,
    public = List(standDepV10)
  )

  private lazy val standTop = build(
    "stand_top",
    version1,
    """package Stand/Top
      |from Stand/User import total
      |export top
      |top = total
      |""".stripMargin,
    privateDeps = List(standUser)
  )

  private lazy val standOther = build(
    "stand_other",
    version1,
    """package Stand/Other
      |from Stand/Dep import second
      |export other
      |other = second
      |""".stripMargin,
    privateDeps = List(standDepV11)
  )

  // Releases the Bazel rules test locks from disk. `lock_dep` 1.1.0 records
  // 1.0.0 as the release it was published after, which is what lets a lock
  // select it where `lock_user` recorded 1.0.0. It changes the value of
  // `first`, so the test can tell which release `lock_user` ran against.
  // Their edge and history link carry both hashes, as newly published
  // releases do.
  private def published(library: Built): proto.LibDescriptor =
    proto.LibDescriptor(
      version = Some(library.version.toProto),
      hashes =
        LibraryDigests.ofBytes(Bytes.copyFromArray(library.bytes)).idents,
      uris = List(
        s"https://example.invalid/${Library.defaultFileName(library.name, library.version)}"
      )
    )

  private def rebuilt(
      library: Built
  )(fn: proto.Library => proto.Library): Built = {
    val changed = fn(library.protoLib)
    library.copy(protoLib = changed, bytes = changed.toByteArray)
  }

  private lazy val lockDepV10 = release(
    "lock_dep",
    Version(1, 0, 0),
    """package Lock/Dep
      |export first
      |first = 1
      |""".stripMargin,
    Nil,
    Nil
  )

  private lazy val lockDepV11 = rebuilt(
    release(
      "lock_dep",
      Version(1, 1, 0),
      """package Lock/Dep
        |export first, second
        |first = 10
        |second = 2
        |""".stripMargin,
      Nil,
      Nil
    )
  )(
    _.copy(history =
      Some(
        proto.LibHistory().nextHistory(published(lockDepV10), Version(1, 1, 0))
      )
    )
  )

  private lazy val lockUser = rebuilt(
    release(
      "lock_user",
      version1,
      """package Lock/User
        |from Lock/Dep import first
        |export total
        |total = first
        |""".stripMargin,
      Nil,
      List(lockDepV10)
    )
  )(
    _.copy(privateDependencies =
      List(proto.LibDependency("lock_dep", Some(published(lockDepV10))))
    )
  )

  private lazy val lockLibraries: List[Built] =
    List(lockDepV10, lockDepV11, lockUser)

  private lazy val libraries: List[Built] =
    parserLibraries ::: scopedLibraries ::: coreConflictLibraries ::: nativeLibraries :::
      mixedScopeArtifacts

  private def pinJson(library: Built): String =
    s"""{"name":"${library.name.name}","version":"${library.version.render}","path":"${library.path}","hashes":["blake3:${library.blake3}","sha256:${library.sha256}"]}"""

  private def contextJson(declarations: List[Built]): String =
    s"""{"schema_version":1,"libraries":[${declarations
        .map(pinJson)
        .mkString(",")}]}
      |""".stripMargin

  lazy val generatedFiles: List[File] = {
    val parserChildren =
      parserLibraries.filterNot(_.name.name == parser.name.name)
    (libraries ::: lockLibraries).map(library =>
      File(library.path, library.bytes)
    ) ::: List(
      File(
        "test_workspace/inspect_library/parser-root.json",
        contextJson(List(parser)).getBytes(StandardCharsets.UTF_8)
      ),
      File(
        "test_workspace/inspect_library/parser-context.json",
        contextJson(parserChildren).getBytes(StandardCharsets.UTF_8)
      ),
      File(
        "test_workspace/inspect_library/scoped-context.json",
        contextJson(scopedLibraries).getBytes(StandardCharsets.UTF_8)
      ),
      File(
        "test_workspace/inspect_library/private-core-context.json",
        contextJson(coreConflictLibraries).getBytes(StandardCharsets.UTF_8)
      ),
      File(
        "test_workspace/inspect_library/native-context.json",
        contextJson(nativeLibraries).getBytes(StandardCharsets.UTF_8)
      ),
      File(
        "test_workspace/inspect_library/mixed-scope-context.json",
        contextJson(mixedScopeLibraries).getBytes(StandardCharsets.UTF_8)
      ),
      File(
        "test_workspace/inspect_library/lock-context.json",
        contextJson(lockLibraries).getBytes(StandardCharsets.UTF_8)
      )
    )
  }

  private def parsed(
      library: Built
  ): (String, proto.Library, Array[Byte], List[String]) =
    (
      library.path,
      library.protoLib,
      library.bytes,
      List(s"blake3:${library.blake3}", s"sha256:${library.sha256}")
    )

  lazy val parsedLibraries
      : List[(String, proto.Library, Array[Byte], List[String])] =
    libraries.map(parsed)

  private lazy val standInReleases: List[Built] =
    List(
      standDepV10,
      standDepV11,
      standDepWithoutFirst,
      standDepRetyped,
      standUser,
      standTop,
      standOther
    )

  /** One of the stand-in releases: `stand_dep` 1.0.0 and 1.1.0, `stand_user`
    * (records a public edge to `stand_dep` 1.0.0), `stand_top` (privately
    * depends on `stand_user`) and `stand_other` (records `stand_dep` 1.1.0).
    * `stand_dep` 1.2.0 and 1.3.0 do not keep the API of 1.0.0: the first has no
    * `first`, the second gives it another type. Their paths name no checked-in
    * file.
    */
  def standIn(
      name: String,
      version: Version
  ): (String, proto.Library, Array[Byte], List[String]) =
    standInReleases
      .find { built =>
        built.name.name == name && Ordering[Version].equiv(
          built.version,
          version
        )
      }
      .map(parsed)
      .getOrElse(
        throw new NoSuchElementException(
          s"no stand-in fixture $name ${version.render}"
        )
      )

  def write(): Unit =
    generatedFiles.foreach { file =>
      val path = Paths.get(file.path)
      Files.createDirectories(path.getParent)
      Files.write(path, file.bytes)
    }

  def main(args: Array[String]): Unit =
    if (args.toList == List("--write")) write()
    else
      throw new IllegalArgumentException(
        "use --write to regenerate test_workspace/inspect_library"
      )
}
