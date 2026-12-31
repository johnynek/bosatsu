package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Chain, NonEmptyList}
import cats.syntax.all._
import dev.bosatsu.{
  Bytes,
  Identifier,
  MemoryMain,
  PackageName,
  Par,
  PlatformIO,
  Predef,
  Value
}
import dev.bosatsu.hashing.Algo
import dev.bosatsu.tool.{LibraryInspection, ToolchainManifest}
import scala.collection.mutable
import scala.util.Try
import org.scalacheck.{Gen, Prop}

class VerifiedLibraryGraphTest extends munit.ScalaCheckSuite {
  private type ErrorOr[A] = Either[Throwable, A]
  private type Path = Chain[String]
  private type Fixture = (String, proto.Library, Array[Byte], List[String])

  private val platform = MemoryMain[ErrorOr].platformIO
  import platform.{canPromiseF, moduleIOMonad}

  private val fixtures = LibraryInspectionFixtures.parsedLibraries
  private val rootFixture = fixtures.find(_._2.name == "parser").get

  private def countingPlatform(reads: mutable.Map[String, Int]) =
    new PlatformIO[MemoryMain.StateF[ErrorOr], Path] {
      type FileKey = platform.FileKey
      export platform.{
        buildInfo,
        moduleIOMonad,
        parallelF,
        canPromiseF,
        pathArg,
        pathOrdering,
        withEC,
        pathToString,
        readUtf8,
        readPackages,
        readLibrary,
        fetchHash,
        fetchBytes,
        fsDataType,
        pendingOutputPath,
        withTempDirectoryIn,
        resolve,
        relativize,
        parent,
        unfoldDir,
        hasExtension,
        writeDoc,
        writeDocAtomic,
        writeStdout,
        writeError,
        readStdinBytes,
        writeStdoutBytes,
        system,
        systemStdout,
        env,
        hostOs,
        hostArch,
        gitShaHead,
        println,
        errorln,
        writeInterfaces,
        writeFileSetAtomic,
        writeBytes,
        writeLibrary,
        writePackages,
        withTempPrefix
      }

      override def fileKeyHash = platform.fileKeyHash
      override def existingFileKey(path: Path) = platform.existingFileKey(path)

      override def readBytes(path: Path): MemoryMain.StateF[ErrorOr][Bytes] = {
        val key = platform.pathToString(path)
        reads.update(key, reads.getOrElse(key, 0) + 1)
        platform.readBytes(path)
      }
    }

  private def path(raw: String): Path =
    Chain.fromSeq(raw.split("/", -1).toIndexedSeq)

  private def state(
      files: List[(String, Array[Byte])] = Nil
  ): MemoryMain.State =
    (LibraryInspectionFixtures.generatedFiles.map(file =>
      file.path -> file.bytes
    ) ::: files)
      .foldLeft(MemoryMain.State.empty) { case (current, (rawPath, bytes)) =>
        current
          .withFile(
            path(rawPath),
            MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes))
          )
          .get
      }

  private def context(
      children: List[Fixture],
      extra: List[LibraryInspection.DeclaredLibraryFile[Path]] = Nil
  ): LibraryInspection.DependencyContext[Path] =
    LibraryInspection.DependencyContext(
      children.map { case (file, library, _, hashes) =>
        LibraryInspection.DeclaredLibraryFile(
          Name(library.name),
          Library.getVersion(library).get,
          path(file),
          hashes,
          Nil
        )
      } ::: extra
    )

  private def pins(bytes: Array[Byte]): List[String] =
    List(
      s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
      s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
    )

  private def verify(
      root: Fixture = rootFixture,
      libraries: List[Fixture] = fixtures.filterNot(_._1 == rootFixture._1),
      current: MemoryMain.State = state()
  ): ErrorOr[VerifiedLibraryGraph[Path]] = {
    val (rootPath, library, _, rootPins) = root
    VerifiedLibrarySnapshot
      .verify(
        platform,
        path(rootPath),
        Name(library.name),
        Library.getVersion(library).get,
        rootPins
      )
      .flatMap(snapshot =>
        VerifiedLibraryGraph.verify(platform, snapshot, context(libraries))
      )
      .runA(current)
  }

  private def message(result: ErrorOr[?]): String =
    result.swap.toOption.flatMap(error => Option(error.getMessage)).getOrElse {
      fail("expected verified graph construction to fail")
    }

  private def withFile(
      files: List[Fixture],
      rawPath: String,
      library: proto.Library
  ): List[Fixture] = {
    val bytes = library.toByteArray
    val next = (rawPath, library, bytes, pins(bytes))
    next :: files.filterNot(_._1 == rawPath)
  }

  private def replaceLibrary(
      fixture: Fixture,
      library: proto.Library
  ): Fixture = {
    val bytes = library.toByteArray
    (fixture._1, library, bytes, pins(bytes))
  }

  private def dependencyTarget(
      dependency: proto.LibDependency,
      version: Version,
      bytes: Array[Byte]
  ): proto.LibDependency =
    dependency.copy(desc =
      dependency.desc.map(
        _.copy(
          version = Some(version.toProto),
          hashes = pins(bytes)
        )
      )
    )

  private def dependencyHashes(
      dependency: proto.LibDependency,
      bytes: Array[Byte]
  ): proto.LibDependency =
    dependency.copy(desc = dependency.desc.map(_.copy(hashes = pins(bytes))))

  test(
    "authenticates all visibility edges and decodes each private version in its own scope"
  ) {
    val result = verify().toOption.get
    assertEquals(
      result.identities.size,
      LibraryInspectionFixtures.parserFixtureCount
    )
    assertEquals(result.edges.size, 11)
    assertEquals(
      result.edges.map(_.visibility).distinct.sortBy(_.rank),
      List(
        LibraryDependencyVisibility.Public,
        LibraryDependencyVisibility.Private,
        LibraryDependencyVisibility.UnusedTransitivePublic
      )
    )
    val shared = result.identities.filter(identity =>
      Ordering[Name].equiv(identity._1, Name("shared"))
    )
    assertEquals(
      shared,
      List(
        (Name("shared"), Version(1, 0, 0)),
        (Name("shared"), Version(2, 0, 0))
      )
    )

    val decoded = DecodedLibraryWithDeps
      .decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]](result)
      .runA(state())
      .toOption
      .get
    val left = decoded.deps((Name("left"), Version(1, 0, 0)))
    val right = decoded.deps((Name("right"), Version(1, 0, 0)))
    assert(left.deps.contains((Name("shared"), Version(1, 0, 0))))
    assert(!left.deps.contains((Name("shared"), Version(2, 0, 0))))
    assert(right.deps.contains((Name("shared"), Version(2, 0, 0))))
    assert(!right.deps.contains((Name("shared"), Version(1, 0, 0))))
    assert(!decoded.deps.contains((Name("common"), Version(1, 0, 0))))
  }

  test("several roots share one verified diamond and snapshot each path once") {
    val roots = fixtures.filter(fixture =>
      fixture._2.name == "public_child" || fixture._2.name == "private_child"
    )
    val rootPaths = roots.map(_._1).toSet
    val reads = mutable.Map.empty[String, Int]
    val counted = countingPlatform(reads)
    val verified = roots
      .traverse { case (file, library, _, hashes) =>
        VerifiedLibrarySnapshot.verify(
          counted,
          path(file),
          Name(library.name),
          Library.getVersion(library).get,
          hashes
        )
      }
      .flatMap { snapshots =>
        VerifiedLibraryGraph.verifyRoots(
          counted,
          NonEmptyList.fromList(snapshots).get,
          context(fixtures.filterNot(fixture => rootPaths(fixture._1)))
        )
      }
      .runA(state())

    val graph = verified.toOption.get
    val expectedRoots = roots
      .map { case (_, library, _, _) =>
        (Name(library.name), Library.getVersion(library).get)
      }
      .sorted(using summon[Ordering[LibraryIdentity]])
    assert(
      graph.rootIdentities.length == expectedRoots.length &&
        graph.rootIdentities.zip(expectedRoots).forall {
          case (actual, expected) =>
            summon[Ordering[LibraryIdentity]].compare(actual, expected) == 0
        }
    )
    val common = (Name("common"), Version(1, 0, 0))
    assert(
      graph.identities.count(identity =>
        summon[Ordering[LibraryIdentity]].equiv(identity, common)
      ) == 1
    )
    assert(graph.dependencyEdges(common).isEmpty)
    assert(
      graph.edges.count(edge =>
        summon[Ordering[LibraryIdentity]].equiv(edge.targetIdentity, common)
      ) == 2
    )
    assertEquals(reads.values.toList.sorted, List(1, 1, 1, 1))

    val reordered = roots.reverse
      .traverse { case (file, library, _, hashes) =>
        VerifiedLibrarySnapshot.verify(
          platform,
          path(file),
          Name(library.name),
          Library.getVersion(library).get,
          hashes
        )
      }
      .flatMap { snapshots =>
        VerifiedLibraryGraph.verifyRoots(
          platform,
          NonEmptyList.fromList(snapshots).get,
          context(fixtures.filterNot(fixture => rootPaths(fixture._1)))
        )
      }
      .runA(state())
      .toOption
      .get
    def edgeRoutes(value: VerifiedLibraryGraph[Path]): List[String] =
      value.edges.map { edge =>
        val from =
          s"${edge.referringIdentity._1.name} ${edge.referringIdentity._2.render}"
        val to =
          s"${edge.targetIdentity._1.name} ${edge.targetIdentity._2.render}"
        val route = edge.witnessPath
          .map(identity => s"${identity._1.name} ${identity._2.render}")
          .mkString(" -> ")
        s"$from -${edge.visibility.rank}-> $to via $route"
      }
    assertEquals(edgeRoutes(reordered), edgeRoutes(graph))
  }

  test(
    "duplicate declarations read one snapshot and each declaration must authenticate it"
  ) {
    val common = fixtures.find(_._2.name == "common").get
    val declaration = context(List(common)).libraries.head
    val roots = NonEmptyList.one(declaration.name -> declaration.version)
    def run(extraPins: List[String]): ErrorOr[VerifiedLibraryGraph[Path]] = {
      val reads = mutable.Map.empty[String, Int]
      val declarations =
        List.fill(8)(declaration) :+ declaration.copy(hashes = extraPins)
      val result = VerifiedLibraryGraph
        .verifyDeclaredRoots(
          countingPlatform(reads),
          roots,
          LibraryInspection.DependencyContext(declarations)
        )
        .runA(state())
      assertEquals(reads.values.toList, List(1))
      result
    }
    assert(run(declaration.hashes).isRight)
    assert(message(run(Nil)).contains("no expected hashes"))
    assert(
      message(run(List("other:123"))).contains("no supported expected hashes")
    )
    assert(message(run(List("sha256:" + "0" * 64))).contains("pin mismatch"))
  }

  test("preauthenticated roots at one path must agree on the snapshot") {
    val original = fixtures.find(_._2.name == "common").get
    val changed =
      replaceLibrary(original, original._2.copy(vcsIndent = "other commit"))
    def snapshot(f: Fixture) = VerifiedLibrarySnapshot
      .verify(
        platform,
        path(f._1),
        Name(f._2.name),
        Library.getVersion(f._2).get,
        f._4
      )
      .runA(state(List(f._1 -> f._3)))
      .toOption
      .get
    val root = snapshot(original)
    val counted = mutable.Map.empty[String, Int]
    val same = VerifiedLibraryGraph
      .verifyRoots(
        countingPlatform(counted),
        NonEmptyList.of(root, root),
        context(List(original))
      )
      .runA(state())
    assert(same.isRight)
    assert(counted.isEmpty, counted)
    val conflict = VerifiedLibraryGraph
      .verifyRoots(
        platform,
        NonEmptyList.of(root, snapshot(changed)),
        context(Nil)
      )
      .runA(state())
    assert(message(conflict).contains("conflicting roots use"))
  }

  test("deep pinned library chains yield forward witnesses on demand") {
    val version = Version(1, 0, 0)
    val depth = 2048
    val files = (0 until depth).reverseIterator.foldLeft(List.empty[Fixture]) {
      (children, i) =>
        val name = s"lib$i"
        val deps = children.headOption.toList.map {
          case (_, child, _, hashes) =>
            proto.LibDependency(
              child.name,
              child.descriptor.map(_.withHashes(hashes))
            )
        }
        val lib = proto.Library(
          name = name,
          descriptor =
            Some(proto.LibDescriptor(version = Some(version.toProto))),
          publicDependencies = deps
        )
        val bytes = lib.toByteArray
        (name, lib, bytes, pins(bytes)) :: children
    }
    val graph = verify(
      files.head,
      files.tail,
      state(files.map(f => f._1 -> f._3))
    ).toOption.get
    val names = files.map(_._2.name)
    val last = Name(names.last) -> version
    assertEquals(graph.decodeOrder.map(_._1.name), names.reverse)
    assertEquals(graph.witnessPath(last).get.map(_._1.name), names)
    val incoming =
      graph.dependencyEdges(Name(s"lib${depth - 2}") -> version).head
    assertEquals(incoming.witnessPath.map(_._1.name), names)
  }

  test("selected core identity and full digest are checked on private routes") {
    val left = fixtures.find(_._2.name == "left").get
    val shared = fixtures
      .find(fixture =>
        fixture._2.name == "shared" && Library
          .getVersion(fixture._2)
          .contains(Version(1, 0, 0))
      )
      .get
    val graph = verify(
      root = left,
      libraries = fixtures.filterNot(_._1 == left._1)
    ).toOption.get
    val selected = ToolchainManifest.Core(
      Name("shared"),
      Version(1, 0, 0),
      "fixture",
      Algo.hashBytes[Algo.Sha256](shared._3)
    )

    assertEquals(
      ToolchainManifest.validateCoreReferences(graph, selected),
      Right(())
    )
    val wrongVersion = ToolchainManifest
      .validateCoreReferences(
        graph,
        selected.copy(version = Version(2, 0, 0))
      )
      .swap
      .toOption
      .get
    assert(wrongVersion.contains("identity mismatch"), wrongVersion)
    assert(wrongVersion.contains("left 1.0.0 -> shared 1.0.0"), wrongVersion)

    val wrongDigest = ToolchainManifest
      .validateCoreReferences(
        graph,
        selected.copy(sha256 =
          Algo.hashBytes[Algo.Sha256](shared._3 ++ Array(1.toByte))
        )
      )
      .swap
      .toOption
      .get
    assert(wrongDigest.contains("SHA-256 mismatch"), wrongDigest)
    assert(wrongDigest.contains("left 1.0.0 -> shared 1.0.0"), wrongDigest)
  }

  test(
    "colliding prerelease spellings keep private graph scopes and package bindings"
  ) {
    val sharedFixtures = fixtures.filter(_._2.name == "shared")
    val sharedV1 = sharedFixtures
      .find(fixture =>
        Library.getVersion(fixture._2).contains(Version(1, 0, 0))
      )
      .get
    val sharedV2 = sharedFixtures
      .find(fixture =>
        Library.getVersion(fixture._2).contains(Version(2, 0, 0))
      )
      .get
    val sharedVersion1 = Version.unsafe("1.0.0-0")
    val sharedVersion2 = Version.unsafe("1.0.0--0")

    def atVersion(fixture: Fixture, version: Version): Fixture =
      replaceLibrary(
        fixture,
        fixture._2.copy(descriptor =
          fixture._2.descriptor.map(
            _.copy(version = Some(version.toProto))
          )
        )
      )

    val shared1 = atVersion(sharedV1, sharedVersion1)
    val shared2 = atVersion(sharedV2, sharedVersion2)
    val leftOriginal = fixtures.find(_._2.name == "left").get
    val rightOriginal = fixtures.find(_._2.name == "right").get
    val left = replaceLibrary(
      leftOriginal,
      leftOriginal._2.copy(privateDependencies =
        leftOriginal._2.privateDependencies.map { dependency =>
          if (dependency.name == "shared")
            dependencyTarget(dependency, sharedVersion1, shared1._3)
          else dependency
        }
      )
    )
    val right = replaceLibrary(
      rightOriginal,
      rightOriginal._2.copy(privateDependencies =
        rightOriginal._2.privateDependencies.map { dependency =>
          if (dependency.name == "shared")
            dependencyTarget(dependency, sharedVersion2, shared2._3)
          else dependency
        }
      )
    )
    val root = replaceLibrary(
      rootFixture,
      rootFixture._2.copy(privateDependencies =
        rootFixture._2.privateDependencies.map { dependency =>
          if (dependency.name == "left") dependencyHashes(dependency, left._3)
          else if (dependency.name == "right")
            dependencyHashes(dependency, right._3)
          else dependency
        }
      )
    )
    val replacements = List(shared1, shared2, left, right, root)
      .map(fixture => fixture._1 -> fixture)
      .toMap
    val changedFixtures =
      fixtures.map(fixture => replacements.getOrElse(fixture._1, fixture))
    val changedFiles = changedFixtures.map { case (file, _, bytes, _) =>
      file -> bytes
    }
    val current = state(changedFiles)
    val children = changedFixtures.filterNot(_._1 == root._1)
    val verified = verify(root, children, current).toOption.get

    val sharedIdentities = verified.identities.filter(identity =>
      Ordering[Name].equiv(identity._1, Name("shared"))
    )
    assertEquals(
      sharedIdentities,
      List((Name("shared"), sharedVersion1), (Name("shared"), sharedVersion2))
    )
    assertEquals(
      verified.edges.collect {
        case edge
            if Ordering[Name].equiv(edge.targetIdentity._1, Name("shared")) =>
          edge.referringIdentity._1 -> edge.targetIdentity._2
      }.toSet,
      Set(Name("left") -> sharedVersion1, Name("right") -> sharedVersion2)
    )

    def packageBindings(graph: VerifiedLibraryGraph[Path]) = {
      val decoded = DecodedLibraryWithDeps
        .decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]](graph)
        .runA(current)
        .toOption
        .get
      val sharedApi = PackageName.parse("Shared/Api").get
      val leftBinding = decoded
        .deps((Name("left"), Version(1, 0, 0)))
        .depFor(sharedApi)
        .map(_.nameVersion)
      val rightBinding = decoded
        .deps((Name("right"), Version(1, 0, 0)))
        .depFor(sharedApi)
        .map(_.nameVersion)
      leftBinding -> rightBinding
    }

    assertEquals(
      packageBindings(verified),
      Some((Name("shared"), sharedVersion1)) -> Some(
        (Name("shared"), sharedVersion2)
      )
    )
    val implementation = LibraryInspection
      .implementationProjection(
        verified,
        platform.pathToString
      )
      .render
    assert(implementation.contains("1.0.0-0"), implementation)
    assert(implementation.contains("1.0.0--0"), implementation)

    val reordered = verify(root, children.reverse, current).toOption.get
    assertEquals(reordered.identities, verified.identities)
    assertEquals(reordered.edges, verified.edges)
    assertEquals(
      LibraryInspection
        .implementationProjection(reordered, platform.pathToString)
        .render,
      implementation
    )
    assertEquals(packageBindings(reordered), packageBindings(verified))
  }

  test(
    "every second diamond edge is checked after its target was authenticated"
  ) {
    val parser = rootFixture._2
    val privateChild = fixtures.find(_._2.name == "private_child").get
    val corruptPrivateChild = privateChild._2.copy(
      privateDependencies =
        privateChild._2.privateDependencies.map { dependency =>
          dependency.copy(desc =
            dependency.desc.map(_.copy(hashes = List(s"sha256:${"0" * 64}")))
          )
        }
    )
    val corruptChildBytes = corruptPrivateChild.toByteArray
    val parserWithUpdatedChildPin = parser.copy(
      privateDependencies = parser.privateDependencies.map { dependency =>
        if (dependency.name == "private_child")
          dependency.copy(desc =
            dependency.desc
              .map(_.copy(hashes = List(pins(corruptChildBytes).head)))
          )
        else dependency
      }
    )
    val parserBytes = parserWithUpdatedChildPin.toByteArray
    val changedRoot = (
      rootFixture._1,
      parserWithUpdatedChildPin,
      parserBytes,
      pins(parserBytes)
    )
    val changedChildren = withFile(
      fixtures.filterNot(_._1 == rootFixture._1),
      privateChild._1,
      corruptPrivateChild
    )
    val current = state(
      List(
        privateChild._1 -> corruptChildBytes,
        rootFixture._1 -> parserBytes
      )
    )
    val failure = message(verify(changedRoot, changedChildren, current))
    assert(failure.contains("sha256 pin mismatch"), failure)
    assert(failure.contains("private_child"), failure)
    assert(failure.contains("parser"), failure)
  }

  test(
    "a referring library cannot see two providers for one package in its scope"
  ) {
    val parser = rootFixture._2
    val left = fixtures.find(_._2.name == "left").get._2
    val right = fixtures.find(_._2.name == "right").get._2
    val withAmbiguousProviders = parser.copy(
      privateDependencies = parser.privateDependencies.toList :::
        left.privateDependencies.toList ::: right.privateDependencies.toList
    )
    val bytes = withAmbiguousProviders.toByteArray
    val changedRoot =
      (rootFixture._1, withAmbiguousProviders, bytes, pins(bytes))
    val current = state(List(rootFixture._1 -> bytes))
    val graph = verify(root = changedRoot, current = current).toOption.get
    val failure = message(
      DecodedLibraryWithDeps
        .decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]](graph)
        .runA(current)
    )
    assert(
      failure.contains("ambiguous dependency providers in parser"),
      failure
    )
    assert(failure.contains("shared 1.0.0"), failure)
    assert(failure.contains("shared 2.0.0"), failure)
  }

  test("missing package providers identify the referring library scope") {
    val parser = rootFixture._2.copy(publicDependencies = Nil)
    val bytes = parser.toByteArray
    val changedRoot = (rootFixture._1, parser, bytes, pins(bytes))
    val current = state(List(rootFixture._1 -> bytes))
    val graph = verify(root = changedRoot, current = current).toOption.get
    val failure = message(
      DecodedLibraryWithDeps
        .decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]](graph)
        .runA(current)
    )
    assert(failure.contains("cannot decode library parser 1.0.0"), failure)
    assert(failure.contains("missing package Public/Child"), failure)
  }

  test("equal aliases coalesce while conflicting bytes identify both paths") {
    val common = fixtures.find(_._2.name == "common").get
    val aliasPath = "aliases/common-copy.bosatsu_lib"
    val alias = LibraryInspection.DeclaredLibraryFile(
      Name("common"),
      Version(1, 0, 0),
      path(aliasPath),
      common._4,
      Nil
    )
    val baseContext = fixtures.filterNot(_._1 == rootFixture._1)
    val equalContext = context(baseContext, List(alias))
    val rootSnapshot = VerifiedLibrarySnapshot
      .verify(
        platform,
        path(rootFixture._1),
        Name(rootFixture._2.name),
        Library.getVersion(rootFixture._2).get,
        rootFixture._4
      )
      .flatMap(snapshot =>
        VerifiedLibraryGraph.verify(platform, snapshot, equalContext)
      )
      .runA(state(List(aliasPath -> common._3)))
      .toOption
      .get
    assertEquals(
      rootSnapshot.aliases((Name("common"), Version(1, 0, 0))).size,
      2
    )

    val conflictingLibrary =
      common._2.copy(repoUri = "https://example.invalid/conflicting-common")
    val conflictingBytes = conflictingLibrary.toByteArray
    val conflictingAlias = alias.copy(
      path = path("aliases/conflicting-common.bosatsu_lib"),
      hashes = pins(conflictingBytes)
    )
    val conflictingContext = context(baseContext, List(conflictingAlias))
    val conflict = VerifiedLibrarySnapshot
      .verify(
        platform,
        path(rootFixture._1),
        Name(rootFixture._2.name),
        Library.getVersion(rootFixture._2).get,
        rootFixture._4
      )
      .flatMap(snapshot =>
        VerifiedLibraryGraph.verify(platform, snapshot, conflictingContext)
      )
      .runA(
        state(
          List(conflictingAlias.path.toList.mkString("/") -> conflictingBytes)
        )
      )
    val error = message(conflict)
    assert(error.contains("conflicting files claim common"), error)
    assert(error.contains(common._1), error)
    assert(error.contains("aliases/conflicting-common.bosatsu_lib"), error)
    assert(error.contains("parser"), error)
  }

  test(
    "missing files are reported for public, private and legacy resolution edges"
  ) {
    val parser = rootFixture._2
    val direct = List(
      LibraryDependencyVisibility.Public -> "public_child",
      LibraryDependencyVisibility.Private -> "left",
      LibraryDependencyVisibility.UnusedTransitivePublic -> "common"
    )
    direct.foreach { case (visibility, name) =>
      val matchingEdges = visibility match {
        case LibraryDependencyVisibility.Public  => parser.publicDependencies
        case LibraryDependencyVisibility.Private => parser.privateDependencies
        case LibraryDependencyVisibility.UnusedTransitivePublic =>
          parser.unusedTransitivePublicDependencies
      }
      assert(matchingEdges.exists(_.name == name))
      val removed = fixtures.filterNot(entry =>
        entry._1 == rootFixture._1 || entry._2.name == name
      )
      val failure = message(verify(libraries = removed))
      assert(failure.contains(s"missing declared file for $name"), failure)
      assert(failure.contains("parser"), failure)
      assert(parser.name == "parser")
    }
  }

  test(
    "dependency descriptors must carry both an exact version and supported pins"
  ) {
    val parser = rootFixture._2
    val public = parser.publicDependencies.head
    val descriptor = public.desc.get
    val missingVersion = parser.copy(
      publicDependencies =
        List(public.copy(desc = Some(descriptor.copy(version = None))))
    )
    val missingPins = parser.copy(
      publicDependencies =
        List(public.copy(desc = Some(descriptor.copy(hashes = Nil))))
    )
    List(
      missingVersion -> "missing version for dependency 'public_child'",
      missingPins -> "missing expected hashes for dependency 'public_child'"
    ).foreach { case (library, expected) =>
      val bytes = library.toByteArray
      val changedRoot = (rootFixture._1, library, bytes, pins(bytes))
      val failure = message(
        verify(
          root = changedRoot,
          current = state(List(rootFixture._1 -> bytes))
        )
      )
      assert(failure.contains(expected), failure)
      assert(failure.contains("parser"), failure)
    }
  }

  test(
    "all visibility descriptors reject malformed serialized target versions"
  ) {
    val malformedVersion = proto.Version(
      major = 1L,
      minor = 0L,
      patch = 0L,
      preRelease = "alpha."
    )
    val changed = List(
      rootFixture._2.copy(
        publicDependencies = rootFixture._2.publicDependencies.map { dependency =>
          dependency.copy(desc =
            dependency.desc.map(_.copy(version = Some(malformedVersion)))
          )
        }
      ),
      rootFixture._2.copy(
        privateDependencies =
          rootFixture._2.privateDependencies.map { dependency =>
            dependency.copy(desc =
              dependency.desc.map(_.copy(version = Some(malformedVersion)))
            )
          }
      ),
      rootFixture._2.copy(
        unusedTransitivePublicDependencies =
          rootFixture._2.unusedTransitivePublicDependencies
            .map { dependency =>
              dependency.copy(desc =
                dependency.desc.map(_.copy(version = Some(malformedVersion)))
              )
            }
      )
    )

    changed.foreach { library =>
      val bytes = library.toByteArray
      val root = (rootFixture._1, library, bytes, pins(bytes))
      val current = state(List(rootFixture._1 -> bytes))
      val snapshot = VerifiedLibrarySnapshot
        .verify(
          platform,
          path(rootFixture._1),
          Name(library.name),
          Version(1, 0, 0),
          pins(bytes)
        )
        .runA(current)
        .toOption
        .get

      val descriptorError =
        LibraryInspection.descriptorProjection(snapshot).swap.toOption.get
      assert(descriptorError.contains("invalid version"), descriptorError)
      assert(descriptorError.contains("parser 1.0.0"), descriptorError)

      val graphError = message(verify(root, current = current))
      assert(graphError.contains("invalid version"), graphError)
      assert(graphError.contains("parser 1.0.0"), graphError)
      assert(graphError.contains("via parser 1.0.0"), graphError)
    }
  }

  test(
    "cycle detection reports the authenticated path that reaches the cycle"
  ) {
    val root = (Name("cycle_root"), Version(1, 0, 0))
    val left = (Name("cycle_left"), Version(1, 0, 0))
    val right = (Name("cycle_right"), Version(1, 0, 0))
    val result = VerifiedLibraryGraph.topologicalOrder(
      root,
      List(root, left, right),
      List(root -> left, left -> right, right -> left),
      Map(
        root -> List(root),
        left -> List(root, left),
        right -> List(root, left, right)
      )
    )
    val error =
      result.swap.toOption.getOrElse(fail("expected a dependency cycle"))
    assert(error.contains("dependency cycle prevents ordering"), error)
    assert(error.contains("cycle_root 1.0.0 -> cycle_left 1.0.0"), error)
    assert(error.contains("cycle_right 1.0.0"), error)
  }

  property(
    "context order does not affect canonical authenticated edge metadata"
  ) {
    val allChildren = fixtures.filterNot(_._1 == rootFixture._1)
    Prop.forAll(Gen.pick(allChildren.length, allChildren.indices)) { order =>
      val ordered = order.toList.map(allChildren)
      val reversed = ordered.reverse
      val first = verify(libraries = ordered).toOption.get
      val second = verify(libraries = reversed).toOption.get
      def canonical(graph: VerifiedLibraryGraph[Path]): List[String] =
        graph.edges.map { edge =>
          s"${edge.referringIdentity._1.name}:${edge.referringIdentity._2.render}:" +
            s"${edge.visibility}:${edge.targetIdentity._1.name}:${edge.targetIdentity._2.render}:" +
            s"${edge.expectedHashes.mkString(",")}:${edge.witnessPath.map(_._1.name).mkString("/")}"
        }
      canonical(first) == canonical(second)
    }
  }

  // Stand-ins: `stand_user` records `stand_dep` 1.0.0 and `stand_other`
  // records 1.1.0; see LibraryInspectionFixtures.standIn.
  private val standVersion10 = Version(1, 0, 0)
  private val standVersion11 = Version(1, 1, 0)

  private def standIn(name: String, version: Version): Fixture =
    LibraryInspectionFixtures.standIn(name, version)

  private val standDep10 = standIn("stand_dep", standVersion10)
  private val standDep11 = standIn("stand_dep", standVersion11)
  private val standUser = standIn("stand_user", standVersion10)
  private val standTop = standIn("stand_top", standVersion10)
  private val standOther = standIn("stand_other", standVersion10)

  private def idOf(fixture: Fixture): LibraryIdentity =
    (Name(fixture._2.name), Library.getVersion(fixture._2).get)

  private def declareStandIn(
      fixture: Fixture,
      standsInFor: List[Version]
  ): LibraryInspection.DeclaredLibraryFile[Path] =
    LibraryInspection.DeclaredLibraryFile(
      idOf(fixture)._1,
      idOf(fixture)._2,
      path(fixture._1),
      fixture._4,
      standsInFor
    )

  private def declare(
      fixture: Fixture
  ): LibraryInspection.DeclaredLibraryFile[Path] =
    declareStandIn(fixture, Nil)

  /** Verify from declared roots, with only `files` present to be read. */
  private def verifyDeclared(
      roots: NonEmptyList[Fixture],
      declared: List[LibraryInspection.DeclaredLibraryFile[Path]],
      files: List[Fixture]
  ): ErrorOr[VerifiedLibraryGraph[Path]] =
    VerifiedLibraryGraph
      .verifyDeclaredRoots(
        platform,
        roots.map(idOf),
        LibraryInspection.DependencyContext(declared)
      )
      .runA(state(files.map(file => file._1 -> file._3)))

  test(
    "a declared newer release answers the edges that record an older one of its major version"
  ) {
    // 1.0.0 is neither declared nor present: only the stand-in is read.
    val files = List(standTop, standUser, standDep11)
    val graph = verifyDeclared(
      NonEmptyList.one(standTop),
      List(
        declare(standTop),
        declare(standUser),
        declareStandIn(standDep11, List(standVersion10))
      ),
      files
    ).fold(error => fail(error.getMessage), identity)

    assertEquals(
      graph.identities,
      List(idOf(standDep11), idOf(standTop), idOf(standUser))
    )
    val edge = graph.dependencyEdges(idOf(standUser)) match {
      case one :: Nil => one
      case other      => fail(s"expected one edge, found $other")
    }
    assertEquals(edge.targetIdentity, idOf(standDep11))
    assertEquals(edge.recordedIdentity, idOf(standDep10))
    assert(edge.isStandIn)
    // The edge keeps what the library recorded about the older release.
    assertEquals(
      edge.expectedHashes,
      standUser._2.publicDependencies.toList.flatMap(_.desc).flatMap(_.hashes)
    )
    assert(
      standDep10._4.contains(edge.expectedHashes.head),
      edge.expectedHashes
    )
    assertEquals(
      edge.witnessPath,
      List(idOf(standTop), idOf(standUser), idOf(standDep11))
    )
    assertEquals(
      graph.dependencyEdges(idOf(standTop)).map(_.isStandIn),
      List(false)
    )

    // The dependent decodes against the stand-in and runs its code.
    val decoded = DecodedLibraryWithDeps
      .decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]](graph)
      .runA(state(files.map(file => file._1 -> file._3)))
      .fold(error => fail(error.getMessage), identity)
    val user = decoded.deps(idOf(standUser))
    assertEquals(user.deps.keys.toList, List(idOf(standDep11)))
    val top = Par.noParallelism {
      LibraryEvaluation(decoded, Predef.jvmExternals)
        .evaluateNameValue(
          PackageName.parts("Stand", "Top"),
          Identifier.Name("top")
        )
        .fold(error => fail(error.getMessage), _._1.value)
    }
    // `first` is 1 in the recorded release and 10 in the stand-in.
    assertEquals(top, Value.VInt(10))
  }

  test("an edge that records the stand-in itself still has its pins checked") {
    val declared =
      List(
        declare(standUser),
        declare(standOther),
        declareStandIn(standDep11, List(standVersion10))
      )
    val roots = NonEmptyList.of(standUser, standOther)
    val graph =
      verifyDeclared(roots, declared, List(standUser, standOther, standDep11))
        .fold(error => fail(error.getMessage), identity)
    // One release answers both edges.
    assertEquals(
      graph.identities,
      List(idOf(standDep11), idOf(standOther), idOf(standUser))
    )
    assertEquals(
      graph.edges.map(edge => (edge.referringIdentity._1.name, edge.isStandIn)),
      List("stand_other" -> false, "stand_user" -> true)
    )

    val wrongPins = replaceLibrary(
      standOther,
      standOther._2.copy(privateDependencies =
        standOther._2.privateDependencies.map(dependencyHashes(_, standUser._3))
      )
    )
    val failure = message(
      verifyDeclared(
        NonEmptyList.of(standUser, wrongPins),
        List(
          declare(standUser),
          declare(wrongPins),
          declareStandIn(standDep11, List(standVersion10))
        ),
        List(standUser, wrongPins, standDep11)
      )
    )
    assert(failure.contains("pin mismatch"), failure)
    assert(
      failure.contains("stand_other 1.0.0 -Private-> stand_dep 1.1.0"),
      failure
    )
  }

  test("several declarations of one release combine what they stand in for") {
    // C emission adds the toolchain core as a declaration of its own, beside
    // whatever the context file says about that release.
    val graph = verifyDeclared(
      NonEmptyList.one(standUser),
      List(
        declare(standUser),
        declare(standDep11),
        declareStandIn(standDep11, List(standVersion10)),
        declare(standDep11)
      ),
      List(standUser, standDep11)
    ).fold(error => fail(error.getMessage), identity)
    assertEquals(
      graph.edges.map(edge => (edge.targetIdentity, edge.recordedIdentity)),
      List(idOf(standDep11) -> idOf(standDep10))
    )
  }

  test(
    "a stand-in must be declared as one, be the only answer, and match its own pins"
  ) {
    val roots = NonEmptyList.one(standUser)
    def refused(
        declared: List[LibraryInspection.DeclaredLibraryFile[Path]]
    ): String =
      message(
        verifyDeclared(
          roots,
          declare(standUser) :: declared,
          List(standUser, standDep10, standDep11)
        )
      )

    // A newer release answers nothing unless it says so.
    val undeclared = refused(List(declare(standDep11)))
    assert(
      undeclared.contains("missing declared file for stand_dep 1.0.0"),
      undeclared
    )
    assert(
      undeclared.contains(
        "stand_dep 1.1.0 is declared, but not as standing in for 1.0.0"
      ),
      undeclared
    )

    // The recorded release and a stand-in for it cannot both be declared.
    val both = refused(
      List(
        declare(standDep10),
        declareStandIn(standDep11, List(standVersion10))
      )
    )
    assert(
      both.contains(
        "stand_dep 1.0.0 is declared and stand_dep 1.1.0 is declared as standing in for it"
      ),
      both
    )
    assert(
      both.contains("for edge stand_user 1.0.0 -Public-> stand_dep 1.0.0"),
      both
    )

    // Nor can two releases stand in for the same one.
    val later = declareStandIn(standDep11, List(standVersion10))
      .copy(version = Version(1, 2, 0), path = path("absent.bosatsu_lib"))
    val two =
      refused(List(declareStandIn(standDep11, List(standVersion10)), later))
    assert(
      two.contains(
        "stand_dep 1.1.0 and stand_dep 1.2.0 are each declared as standing in for stand_dep 1.0.0"
      ),
      two
    )

    // Only an older release of the same major version can be stood in for.
    List(Version(2, 0, 0), Version(0, 9, 0), standVersion11, Version(1, 1, 1))
      .foreach { bad =>
        val failure = refused(List(declareStandIn(standDep11, List(bad))))
        assert(
          failure.contains(
            s"stand_dep 1.1.0 cannot stand in for ${bad.render}"
          ),
          failure
        )
      }

    // A stand-in for another library does not apply.
    val otherName = declareStandIn(standDep11, List(standVersion10))
      .copy(name = Name("stand_other_dep"))
    assert(
      refused(List(otherName)).contains(
        "missing declared file for stand_dep 1.0.0"
      )
    )

    // The stand-in's bytes are checked against the pins declared for it.
    val wrongBytes = refused(
      List(
        declareStandIn(standDep11, List(standVersion10))
          .copy(hashes = standUser._4)
      )
    )
    assert(wrongBytes.contains("pin mismatch"), wrongBytes)
    assert(wrongBytes.contains("stand_dep-v1.1.0"), wrongBytes)
  }

  test("a stand-in that does not keep the recorded API is not detected here") {
    // `stand_user` was compiled against `stand_dep` 1.0.0, where `first` is
    // an Int. Whoever declares a stand-in vouches that it keeps that API:
    // verification and decoding take the claim as given. These two releases
    // do not keep it, and this is what a false claim then does.
    def topWith(version: Version): Either[Throwable, Value] = {
      val falseClaim = standIn("stand_dep", version)
      val files = List(standTop, standUser, falseClaim)
      val graph = verifyDeclared(
        NonEmptyList.one(standTop),
        List(
          declare(standTop),
          declare(standUser),
          declareStandIn(falseClaim, List(standVersion10))
        ),
        files
      ).fold(error => fail(error.getMessage), identity)
      val decoded = DecodedLibraryWithDeps
        .decodeVerifiedGraph[MemoryMain.StateF[ErrorOr]](graph)
        .runA(state(files.map(file => file._1 -> file._3)))
        .fold(error => fail(error.getMessage), identity)
      Try(
        Par.noParallelism {
          LibraryEvaluation(decoded, Predef.jvmExternals)
            .evaluateNameValue(
              PackageName.parts("Stand", "Top"),
              Identifier.Name("top")
            )
            .map(_._1.value)
        }
      ).toEither.flatMap(identity)
    }

    // 1.2.0 has no `first`: the dependent fails when the name is looked up.
    assert(topWith(Version(1, 2, 0)).isLeft)
    // 1.3.0 has `first` as a String: the dependent links it, and a value
    // typed Int is a string.
    topWith(Version(1, 3, 0)) match {
      case Right(Value.Str(text)) => assertEquals(text, "ten")
      case Right(_)               => fail("expected the stand-in's string")
      case Left(error)            => fail(error.getMessage)
    }
  }

  test("a stand-in that depends on its own dependent is refused as a cycle") {
    // stand_user records stand_dep 1.0.0. A release that stand_user pins cannot
    // depend on stand_user: the pin is the hash of bytes that came first. The
    // edge does not pin a stand-in, so only a stand-in can close a cycle.
    val userEdge = proto.LibDependency(
      name = "stand_user",
      desc = Some(
        proto.LibDescriptor(
          version = Some(standVersion10.toProto),
          hashes = pins(standUser._3)
        )
      )
    )
    val cyclicDep =
      replaceLibrary(standDep11, standDep11._2.addPrivateDependencies(userEdge))
    val error = message(
      verifyDeclared(
        NonEmptyList.one(standUser),
        List(
          declare(standUser),
          declareStandIn(cyclicDep, List(standVersion10))
        ),
        List(standUser, cyclicDep)
      )
    )
    assert(
      error.contains(
        "dependency cycle prevents ordering stand_dep 1.1.0, stand_user 1.0.0"
      ),
      error
    )
  }

  test("a conflict on an unused transitive public edge names that visibility") {
    val recorded = standUser._2.publicDependencies.toList
    val user = replaceLibrary(
      standUser,
      standUser._2
        .withPublicDependencies(Nil)
        .withUnusedTransitivePublicDependencies(recorded)
    )
    val error = message(
      verifyDeclared(
        NonEmptyList.one(user),
        List(
          declare(user),
          declare(standDep10),
          declareStandIn(standDep11, List(standVersion10))
        ),
        List(user, standDep10, standDep11)
      )
    )
    assert(
      error.contains(
        "for edge stand_user 1.0.0 -UnusedTransitivePublic-> stand_dep 1.0.0"
      ),
      error
    )
  }

  test("a dependency recorded more than once has its edges in a fixed order") {
    val List(blake3, sha256) = pins(standDep10._3)
    val recorded = standUser._2.publicDependencies.head
    def edge(hashes: List[String], uris: List[String]): proto.LibDependency =
      recorded.copy(desc =
        recorded.desc.map(_.copy(hashes = hashes, uris = uris))
      )
    // By the hashes an edge gives, then by its locations.
    val ordered = List(
      List(blake3) -> List("https://a.example/stand_dep"),
      List(blake3) -> List("https://b.example/stand_dep"),
      List(sha256) -> Nil
    )
    val user = replaceLibrary(
      standUser,
      standUser._2.withPublicDependencies(ordered.reverse.map(edge.tupled))
    )
    val graph = verifyDeclared(
      NonEmptyList.one(user),
      List(declare(user), declare(standDep10)),
      List(user, standDep10)
    ).fold(error => fail(error.getMessage), identity)
    assertEquals(
      graph.edges.map(edge => edge.expectedHashes -> edge.mirrorUris),
      ordered
    )
  }

  test("a stand-in error names the releases that conflict") {
    val name = Name("lib")
    val recorded = (name, Version(1, 0, 0))
    val first = (name, Version(1, 1, 0))
    val second = (name, Version(1, 2, 0))
    def releases(entries: (LibraryIdentity, List[Version])*): DeclaredReleases =
      DeclaredReleases
        .of(entries.toList)
        .fold(error => fail(error.message), identity)

    val beside =
      StandInError.RecordedBesideStandIns(recorded, NonEmptyList.one(first))
    assertEquals(
      releases(recorded -> Nil, first -> List(recorded._2)).resolve(recorded),
      Left(beside)
    )
    assertEquals(
      beside.message,
      "lib 1.0.0 is declared and lib 1.1.0 is declared as standing in for it: keep one of them"
    )

    val several =
      StandInError.SeveralStandIns(recorded, NonEmptyList.of(first, second))
    val both = releases(first -> List(recorded._2), second -> List(recorded._2))
    assertEquals(both.resolve(recorded), Left(several))
    assertEquals(
      several.message,
      "lib 1.1.0 and lib 1.2.0 are each declared as standing in for lib 1.0.0"
    )
    // With the recorded release declared too, all three are named.
    assertEquals(
      both.withDeclared(List(recorded)).resolve(recorded).left.map(_.message),
      Left(
        "lib 1.0.0 is declared and lib 1.1.0 and lib 1.2.0 are declared as standing in for it: keep one of them"
      )
    )

    assertEquals(
      StandInError.CannotStandIn(name, recorded._2, first._2).message,
      "lib 1.0.0 cannot stand in for 1.1.0: a release stands in only for older releases of its major version"
    )
  }

  property("only a newer release of the same major version can stand in") {
    val versions = for {
      standIn <- VersionGenerator.versionGen
      other <- VersionGenerator.versionGen
      recorded <- Gen.oneOf(other, other.copy(major = standIn.major), standIn)
    } yield (standIn, recorded)

    Prop.forAll(versions) { case (standIn, recorded) =>
      val name = Name("lib")
      val allowed =
        standIn.major == recorded.major && Ordering[Version].gt(
          standIn,
          recorded
        )
      val releases =
        DeclaredReleases.of(List((name, standIn) -> List(recorded)))
      val refusal = StandInError.CannotStandIn(name, standIn, recorded)
      assertEquals(
        DeclaredReleases.checkStandIn(name, standIn, recorded),
        Either.cond(allowed, (), refusal)
      )
      assertEquals(releases.left.toOption, Option.when(!allowed)(refusal))
      releases.foreach { declared =>
        assertEquals(declared.resolve((name, recorded)), Right((name, standIn)))
        // A release answers the edges that record it.
        assertEquals(declared.resolve((name, standIn)), Right((name, standIn)))
        // An edge nothing answers is left as recorded, without a hint
        // unless a newer release of its major version is declared.
        val unknown = (Name("other"), recorded)
        assertEquals(declared.resolve(unknown), Right(unknown))
        assertEquals(declared.missingHint(unknown), "")
      }
      assertEquals(
        DeclaredReleases.empty
          .withDeclared(List((name, standIn)))
          .missingHint((name, recorded))
          .nonEmpty,
        allowed
      )
      // No hint for a release that is itself declared.
      assertEquals(
        DeclaredReleases.empty
          .withDeclared(List((name, standIn), (name, recorded)))
          .missingHint((name, recorded)),
        ""
      )
    }
  }
}
