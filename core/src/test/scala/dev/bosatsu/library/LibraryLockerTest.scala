package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Chain, NonEmptyList}
import cats.syntax.all._
import dev.bosatsu.{Bytes, Json, MemoryMain}
import dev.bosatsu.hashing.Algo
import dev.bosatsu.tool.Output
import scala.collection.immutable.SortedMap

import LibConfig.LibHistoryMethods

class LibraryLockerTest extends munit.FunSuite {
  private type ErrorOr[A] = Either[Throwable, A]
  private type Path = Chain[String]

  private val module = MemoryMain[ErrorOr]
  private val platform = module.platformIO

  private def path(raw: String): Path =
    Chain.fromSeq(raw.split("/", -1).toIndexedSeq)

  /** A release as a remote would serve it, at a `memory:` URI. */
  final private case class Lib(
      built: LibraryInspectionFixtures.Built,
      library: proto.Library
  ) {
    val bytes: Bytes = Bytes.fromMessage(library)
    val digests: LibraryDigests = LibraryDigests.ofBytes(bytes)
    def name: Name = built.name
    def version: Version = built.version
    def identity: LibraryIdentity = (name, version)
    def key: LockKey = LockKey.of(identity)
    def file: String = s"remote/${name.name}-${version.render}.bosatsu_lib"
    def uri: String = MemoryMain.memoryUriPrefix + file
    def descriptor: proto.LibDescriptor =
      proto.LibDescriptor(Some(version.toProto), digests.idents, List(uri))
    def edge: proto.LibDependency =
      proto.LibDependency(name.name, Some(descriptor))
    def casFile: Path =
      CasPath.of(
        platform,
        casDir,
        Algo.WithAlgo(Algo.blake3Algo, digests.blake3)
      )

    /** Asked for by its hashes, or with none so that the first read is trusted.
      */
    def wanted(pinned: Boolean): WantedLibrary =
      WantedLibrary(
        name,
        version,
        NonEmptyList.one(uri),
        if (pinned) digests.hashes.toList else Nil
      )

    def mapLibrary(fn: proto.Library => proto.Library): Lib =
      Lib(built, fn(library))
  }

  private val casDir: Path = path("store/cas")

  /** `previous` is the release this one was published after: its history gains
    * the link that publishing writes.
    */
  private def lib(
      name: String,
      version: Version,
      source: String,
      exports: List[Lib],
      deps: List[Lib],
      previous: Option[Lib]
  ): Lib = {
    val built = LibraryInspectionFixtures.release(
      name,
      version,
      source,
      exports.map(_.built),
      deps.map(_.built)
    )
    Lib(
      built,
      built.protoLib.copy(
        publicDependencies = exports.map(_.edge),
        privateDependencies = deps.map(_.edge),
        history = previous.map { older =>
          older.library.history
            .getOrElse(proto.LibHistory())
            .nextHistory(older.descriptor, version)
        }
      )
    )
  }

  private def dep(version: Version, body: String, previous: Option[Lib]): Lib =
    lib("dep", version, s"package Stand/Dep\n$body\n", Nil, Nil, previous)

  private val depSource10 = "export first\nfirst = 1"
  private val depSource11 = "export first, second\nfirst = 10\nsecond = 2"

  private val dep10 = dep(Version(1, 0, 0), depSource10, None)
  private val dep101 = dep(Version(1, 0, 1), depSource10, Some(dep10))
  private val dep11 = dep(Version(1, 1, 0), depSource11, Some(dep101))
  private val dep12 = dep(Version(1, 2, 0), depSource11, Some(dep11))

  private def user(dependency: Lib): Lib =
    lib(
      "user",
      Version(1, 0, 0),
      "package Stand/User\nfrom Stand/Dep import first\nexport total\ntotal = first\n",
      List(dependency),
      Nil,
      None
    )

  private def other(dependency: Lib): Lib =
    lib(
      "other",
      Version(1, 0, 0),
      "package Stand/Other\nfrom Stand/Dep import second\nexport other\nother = second\n",
      Nil,
      List(dependency),
      None
    )

  private def state(files: (String, Bytes)*): MemoryMain.State =
    files.foldLeft(MemoryMain.State.empty) { case (current, (raw, bytes)) =>
      current.withFile(path(raw), MemoryMain.FileContent.Bytes(bytes)).get
    }

  private def remote(libs: Lib*): MemoryMain.State =
    state(libs.map(served => served.file -> served.bytes)*)

  private def request(
      wanted: List[WantedLibrary],
      core: Option[Lib],
      previous: Option[LibraryLock]
  ): LibraryLocker.Request[Path] =
    LibraryLocker.Request(
      wanted.map(want => want.key -> want).to(SortedMap),
      core.map(supplied => path(supplied.file)),
      previous,
      casDir
    )

  /** The lock and the files it left, or why there is no lock. */
  private def lockResult(
      from: MemoryMain.State,
      wanted: List[WantedLibrary],
      core: Option[Lib],
      previous: Option[LibraryLock]
  ): Either[LockError, (MemoryMain.State, LibraryLock)] =
    LibraryLocker
      .lock(platform, request(wanted, core, previous))
      .run(from) match {
      case Left(error) => fail(s"the platform failed: ${error.getMessage}")
      case Right((after, result)) => result.map(after -> _)
    }

  private def lockIn(
      from: MemoryMain.State,
      wanted: List[WantedLibrary],
      core: Option[Lib],
      previous: Option[LibraryLock]
  ): Either[String, (MemoryMain.State, LibraryLock)] =
    lockResult(from, wanted, core, previous).leftMap(_.message)

  private def locked(
      from: MemoryMain.State,
      wanted: WantedLibrary*
  ): LibraryLock =
    lockIn(from, wanted.toList, None, None).fold(fail(_), _._2)

  private def refusal(
      from: MemoryMain.State,
      wanted: WantedLibrary*
  ): LockError =
    lockResult(from, wanted.toList, None, None)
      .fold(identity, got => fail(got._2.render))

  private def refused(from: MemoryMain.State, wanted: WantedLibrary*): String =
    refusal(from, wanted*).message

  private val history = StandInEvidence.History

  test(
    "the newest release of a major version answers every edge, shown compatible by its history"
  ) {
    val needs10 = user(dep10)
    val needs11 = other(dep11)
    val served = remote(dep10, dep101, dep11, needs10, needs11)
    val wanted =
      List(needs10.wanted(pinned = true), needs11.wanted(pinned = false))

    val (after, lock) =
      lockIn(served, wanted, None, None).fold(fail(_), identity)

    assertEquals(
      lock.libraries.keys.toList.map(_.text),
      List("dep_1", "other_1", "user_1")
    )
    assertEquals(
      lock.libraries(dep11.key),
      LockedLibrary(
        dep11.name,
        dep11.version,
        dep11.digests,
        List(dep11.uri),
        Nil,
        Nil,
        List(LockStandIn(dep10.version, history))
      )
    )
    assertEquals(
      lock.libraries(needs10.key),
      LockedLibrary(
        needs10.name,
        needs10.version,
        needs10.digests,
        List(needs10.uri),
        List(dep11.key),
        Nil,
        Nil
      )
    )
    assertEquals(
      lock.libraries(needs11.key),
      LockedLibrary(
        needs11.name,
        needs11.version,
        needs11.digests,
        List(needs11.uri),
        Nil,
        List(dep11.key),
        Nil
      )
    )
    assertEquals(lock.core, None)
    // The request is copied as it was made: no hash is added to it.
    assertEquals(lock.wanted.values.toList, wanted.sortBy(_.key))

    // Every release read is kept by both hashes, including the one the walk
    // read on the way from 1.1.0 back to 1.0.0.
    List(dep10, dep101, dep11, needs10, needs11).foreach { read =>
      assertEquals(
        after.get(read.casFile),
        Some(Right(MemoryMain.FileContent.Bytes(read.bytes)))
      )
      val bySha256 = CasPath.of(
        platform,
        casDir,
        Algo.WithAlgo(Algo.sha256Algo, read.digests.sha256)
      )
      assertEquals(
        after.get(bySha256),
        Some(Right(MemoryMain.FileContent.Bytes(read.bytes)))
      )
    }

    // Locking again gives the same bytes: with the old lock, from the store
    // alone, and from the remote alone.
    val again = lockIn(after, wanted, None, Some(lock)).fold(fail(_), _._2)
    assertEquals(again.render, lock.render)
    val offline = MemoryMain.State.empty
      .withDir(path("store"))
      .flatMap { empty =>
        after.get(path("store")).collect { case Left(store) =>
          empty.copy(children = empty.children.updated("store", Left(store)))
        }
      }
      .getOrElse(fail("no store"))
    assertEquals(
      lockIn(offline, wanted, None, Some(lock)).map(_._2.render),
      Right(lock.render)
    )
    assertEquals(
      lockIn(served, wanted, None, Some(lock)).map(_._2.render),
      Right(lock.render)
    )

    // Without the old lock nothing pins `other`, so it has to be read again.
    assertEquals(
      lockIn(offline, wanted, None, None).left.map(_.linesIterator.next()),
      Left("cannot read other 1.0.0, which is wanted:")
    )
  }

  test("a release that changed under a lock is not trusted again") {
    val before = other(dep11)
    val replaced =
      before.mapLibrary(_.copy(repoUri = "https://example.com/replaced"))
    assertNotEquals(before.digests, replaced.digests)
    val wanted = before.wanted(pinned = false)
    val lock = locked(remote(dep11, before), wanted)

    val message =
      lockIn(remote(dep11, replaced), List(wanted), None, Some(lock))
        .fold(identity, got => fail(got._2.render))
    assert(
      message.startsWith(
        "cannot read other 1.0.0, which is wanted:\n  memory:remote/other-1.0.0"
      ),
      message
    )
    assert(
      message.contains(
        ": not the release the existing lock holds (blake3 pin mismatch"
      ),
      message
    )
    assert(
      message.contains(
        s"expected ${before.digests.blake3.hex}, actual ${replaced.digests.blake3.hex}"
      ),
      message
    )
    assert(
      message.endsWith(
        "; if it was replaced on purpose, delete the lock and lock again"
      ),
      message
    )
    // Doing as it says: without the old lock the replacement is what there is.
    assertEquals(
      locked(remote(dep11, replaced), wanted).libraries(before.key).digests,
      replaced.digests
    )
  }

  test("a release is read from the first URI that gives the pinned bytes") {
    val needs10 = user(dep10)
    val elsewhere = "memory:mirror/user.bosatsu_lib"
    val wanted = needs10
      .wanted(pinned = true)
      .copy(
        // Nothing is asked of the last one once `elsewhere` has given the release.
        uris = NonEmptyList.of(
          "https://example.com/404/user",
          "memory:remote/absent",
          dep10.uri,
          elsewhere,
          "memory:remote/after"
        )
      )
    val served = remote(dep10)
      .withFile(
        path("mirror/user.bosatsu_lib"),
        MemoryMain.FileContent.Bytes(needs10.bytes)
      )
      .get
    assertEquals(
      locked(served, wanted).libraries(needs10.key).uris,
      // As asked for, then the rest.
      wanted.uris.toList
    )

    val nowhere = refused(remote(dep10), wanted)
    assertEquals(
      nowhere.linesIterator.toList.take(4),
      List(
        "cannot read user 1.0.0, which is wanted:",
        "  https://example.com/404/user: 404 Not Found",
        "  memory:remote/absent: " + nowhere.linesIterator
          .toList(2)
          .stripPrefix("  memory:remote/absent: "),
        "  memory:remote/dep-1.0.0.bosatsu_lib: holds dep 1.0.0"
      )
    )

    // A wrong pin is a failed read, whatever the URI serves.
    val wrongPin = needs10
      .wanted(pinned = true)
      .copy(
        hashes = List(Algo.WithAlgo(Algo.sha256Algo, dep10.digests.sha256))
      )
    val mismatch = refused(remote(dep10, needs10), wrongPin)
    assert(
      mismatch.contains(
        s"memory:${needs10.file}: sha256 pin mismatch for memory:${needs10.file}"
      ),
      mismatch
    )

    // Bytes that are no library are not one.
    val garbage =
      state(needs10.file -> Bytes.fromUTF8String("<html>not found</html>"))
    assert(
      refused(garbage, needs10.wanted(pinned = false))
        .contains("not a Bosatsu library"),
      refused(garbage, needs10.wanted(pinned = false))
    )

    // An edge that says nothing of what it needs cannot be followed.
    val edgeless = needs10.mapLibrary { library =>
      library.copy(publicDependencies =
        library.publicDependencies.map(_.copy(desc = None))
      )
    }
    assertEquals(
      refused(
        remote(edgeless),
        edgeless.wanted(pinned = true)
      ).linesIterator.toList.last,
      s"  ${edgeless.uri}: missing descriptor for dependency 'dep' of user 1.0.0"
    )
  }

  test("file URIs name files on this machine") {
    val alone = dep10
    val served = state("/abs/dep.bosatsu_lib" -> alone.bytes)
    def from(uri: String): Either[String, LibraryLock] =
      lockIn(
        served,
        List(alone.wanted(pinned = true).copy(uris = NonEmptyList.one(uri))),
        None,
        None
      ).map(_._2)

    assertEquals(
      from("file:///abs/dep.bosatsu_lib").map(_.libraries(alone.key).uris),
      Right(List("file:///abs/dep.bosatsu_lib"))
    )
    assert(from("file:///abs/gone.bosatsu_lib").isLeft)
    assertEquals(
      from("file:abs").left.map(_.linesIterator.toList.last),
      Left("  file:abs: names no file")
    )
    assert(
      from("file://%zz").left.exists(_.contains("file://%zz: not a URI")),
      from("file://%zz")
    )
  }

  test("a replacement with no history back to what it replaces is refused") {
    val unlinked = dep(Version(1, 1, 0), depSource11, None)
    val noPath = refusal(
      remote(dep10, unlinked, user(dep10), other(unlinked)),
      user(dep10).wanted(pinned = true),
      other(unlinked).wanted(pinned = true)
    )
    assertEquals(
      noPath,
      LockError.NoHistoryPath(
        unlinked.identity,
        dep10.version,
        unlinked.identity
      )
    )
    assertEquals(
      noPath.message,
      "dep 1.1.0 cannot stand in for 1.0.0: its history was followed to 1.1.0, which does not " +
        "lead back to 1.0.0, so nothing shows the two are compatible"
    )

    // 1.0.1 was published beside the line that 1.2.0 came from, so the walk
    // passes it: it stops at 1.1.0, whose links are all older.
    val beside = dep(Version(1, 0, 1), depSource10, Some(dep10))
    val skipping = dep(Version(1, 1, 0), depSource11, Some(dep10))
    val newest = dep(Version(1, 2, 0), depSource11, Some(skipping))
    assertEquals(
      refused(
        remote(dep10, beside, skipping, newest, user(beside), other(newest)),
        user(beside).wanted(pinned = true),
        other(newest).wanted(pinned = true)
      ),
      "dep 1.2.0 cannot stand in for 1.0.1: its history was followed to 1.1.0, which does not " +
        "lead back to 1.0.1, so nothing shows the two are compatible"
    )
  }

  test(
    "a history that names other bytes than the release that was built against is refused"
  ) {
    // Another dep 1.0.0, never the one `user` recorded.
    val impostor = dep(Version(1, 0, 0), "export first\nfirst = 99", None)
    val forged = dep(Version(1, 1, 0), depSource11, Some(impostor))
    val disagrees = refusal(
      remote(dep10, forged, user(dep10), other(forged)),
      user(dep10).wanted(pinned = true),
      other(forged).wanted(pinned = true)
    )
    disagrees match {
      case LockError.HistoryDisagrees(standIn, recorded, at, _) =>
        assertEquals(
          (standIn, recorded, at),
          (forged.identity, dep10.version, forged.identity)
        )
      case notThat => fail(notThat.message)
    }
    val message = disagrees.message
    assert(
      message.startsWith(
        "dep 1.1.0 cannot stand in for 1.0.0: the history of dep 1.1.0 names another 1.0.0 than " +
          "the one that was built against (blake3 pin mismatch for dep 1.0.0: expected " +
          s"${impostor.digests.blake3.hex}, actual ${dep10.digests.blake3.hex})"
      ),
      message
    )

    // A link with no hash proves nothing.
    val unpinned = dep11.mapLibrary { library =>
      library.copy(history = library.history.map { links =>
        links.copy(previousMinor =
          links.previousMinor.map(_.copy(hashes = Nil))
        )
      })
    }
    val noHash = refusal(
      remote(dep10, dep101, unpinned, user(dep10), other(unpinned)),
      user(dep10).wanted(pinned = true),
      other(unpinned).wanted(pinned = true)
    )
    assertEquals(
      noHash,
      LockError.UnpinnedHistoryLink(
        unpinned.identity,
        unpinned.identity,
        dep101.version
      )
    )
    assertEquals(
      noHash.message,
      "the history of dep 1.1.0 cannot be followed: dep 1.1.0 names 1.0.1 without a hash"
    )
  }

  test(
    "a history is walked release by release, each read by the hash its link gives"
  ) {
    val needs10 = user(dep10)
    val needs12 = other(dep12)
    val wanted =
      List(needs10.wanted(pinned = true), needs12.wanted(pinned = true))
    val served = remote(dep10, dep101, dep11, dep12, needs10, needs12)

    val (after, lock) =
      lockIn(served, wanted, None, None).fold(fail(_), identity)
    assertEquals(lock.libraries(dep12.key).version, dep12.version)
    assertEquals(
      lock.libraries(dep12.key).standsInFor,
      List(LockStandIn(dep10.version, history))
    )
    // 1.1.0 and 1.0.1 are not in the lock: they were only read on the way.
    assertEquals(
      lock.libraries.keys.toList.map(_.text),
      List("dep_1", "other_1", "user_1")
    )
    assert(after.get(dep11.casFile).nonEmpty)
    assert(after.get(dep101.casFile).nonEmpty)

    // Something else served in place of a release on the way is not followed.
    val swapped = served
      .withFile(path(dep101.file), MemoryMain.FileContent.Bytes(dep10.bytes))
      .get
    val notRead = refusal(swapped, wanted*)
    assertEquals(
      notRead,
      LockError.NotRead(
        dep101.identity,
        LibraryLocker.PinSource.HistoryLink(dep11.identity),
        List(dep101.uri -> ReadFailure.OtherRelease(dep10.identity))
      )
    )
    assertEquals(
      notRead.message,
      s"""cannot read dep 1.0.1, which the history of dep 1.1.0 names:
         |  ${dep101.uri}: holds dep 1.0.0""".stripMargin
    )
    val edited =
      dep101.mapLibrary(_.copy(repoUri = "https://example.com/edited"))
    val tampered = served
      .withFile(path(dep101.file), MemoryMain.FileContent.Bytes(edited.bytes))
      .get
    val pinMessage = lockIn(tampered, wanted, None, None).fold(
      identity,
      got => fail(got._2.render)
    )
    assert(
      pinMessage.startsWith(
        "cannot read dep 1.0.1, which the history of dep 1.1.0 names:"
      ),
      pinMessage
    )
    assert(pinMessage.contains("pin mismatch"), pinMessage)

    // A link that names no place leaves only the store.
    val unlocated = dep11.mapLibrary { library =>
      library.copy(history = library.history.map { links =>
        links.copy(previousMinor = links.previousMinor.map(_.copy(uris = Nil)))
      })
    }
    val needsUnlocated = other(unlocated)
    assertEquals(
      refused(
        remote(dep10, dep101, unlocated, needs10, needsUnlocated),
        needs10.wanted(pinned = true),
        needsUnlocated.wanted(pinned = true)
      ),
      "cannot read dep 1.0.1, which the history of dep 1.1.0 names: nothing says where it is"
    )
  }

  test(
    "one release of a version is read: an edge that pins other bytes is an error"
  ) {
    val impostor = dep(Version(1, 0, 0), "export first\nfirst = 99", None)
    val needsImpostor = lib(
      "other",
      Version(1, 0, 0),
      "package Stand/Other\nfrom Stand/Dep import first\nexport other\nother = first\n",
      Nil,
      List(impostor),
      None
    ).mapLibrary { library =>
      // It names the same place as everyone else, and another hash.
      library.copy(privateDependencies = library.privateDependencies.map { edge =>
        edge.copy(desc = edge.desc.map(_.copy(uris = List(dep10.uri))))
      })
    }
    val message = refused(
      remote(dep10, user(dep10), needsImpostor),
      user(dep10).wanted(pinned = true),
      needsImpostor.wanted(pinned = true)
    )
    // `other` is read first, and what its edge pins is not at the URI.
    assert(
      message.startsWith("cannot read dep 1.0.0, which other 1.0.0 needs:"),
      message
    )
    assert(message.contains("pin mismatch"), message)

    // When the release was already read, the second pin is checked against it.
    val message2 = refused(
      remote(dep10, user(dep10), needsImpostor),
      dep10.wanted(pinned = true),
      needsImpostor.wanted(pinned = true)
    )
    assert(
      message2.startsWith(
        "dep 1.0.0, which other 1.0.0 needs, has other contents: blake3 pin mismatch"
      ),
      message2
    )
  }

  test(
    "a history link to a release that was read must name the bytes that were read"
  ) {
    // Another 1.0.1 than the one the history of 1.1.0 leads through.
    val impostor =
      dep(Version(1, 0, 1), "export first\nfirst = 99", Some(dep10))
    val elsewhere = "mirror/dep-1.0.1.bosatsu_lib"
    val needsImpostor = lib(
      "third",
      Version(1, 0, 0),
      "package Stand/Third\nfrom Stand/Dep import first\nexport third\nthird = first\n",
      Nil,
      List(impostor),
      None
    ).mapLibrary { library =>
      library.copy(privateDependencies = library.privateDependencies.map { edge =>
        edge.copy(desc =
          edge.desc.map(
            _.copy(uris = List(MemoryMain.memoryUriPrefix + elsewhere))
          )
        )
      })
    }
    val needs10 = user(dep10)
    val needs11 = other(dep11)
    val served = remote(dep10, dep11, needs10, needs11, needsImpostor)
      .withFile(path(elsewhere), MemoryMain.FileContent.Bytes(impostor.bytes))
      .get
    // The walk from 1.1.0 back to 1.0.0 passes 1.0.1, which `third` had read.
    val message = refused(
      served,
      needs10.wanted(pinned = true),
      needs11.wanted(pinned = true),
      needsImpostor.wanted(pinned = true)
    )
    assert(
      message.startsWith(
        "dep 1.0.1, which the history of dep 1.1.0 names, has other contents: blake3 pin mismatch"
      ),
      message
    )
  }

  test("a copy in the store serves only when it is the pinned release") {
    val needs10 = user(dep10)
    // Something else sits where dep 1.0.0 would be kept.
    val polluted = remote(dep10, needs10)
      .withFile(
        dep10.casFile,
        MemoryMain.FileContent.Bytes(Bytes.fromUTF8String("junk"))
      )
      .get
    val (after, lock) =
      lockIn(polluted, List(needs10.wanted(pinned = true)), None, None)
        .fold(fail(_), identity)
    assertEquals(lock.libraries(dep10.key).digests, dep10.digests)
    assertEquals(
      after.get(dep10.casFile),
      Some(Right(MemoryMain.FileContent.Bytes(dep10.bytes)))
    )

    // A release found only in the store has no URI a build could use.
    val unlocated = needs10.mapLibrary { library =>
      library.copy(publicDependencies = library.publicDependencies.map { edge =>
        edge.copy(desc = edge.desc.map(_.copy(uris = Nil)))
      })
    }
    val storeOnly = remote(unlocated)
      .withFile(dep10.casFile, MemoryMain.FileContent.Bytes(dep10.bytes))
      .get
    val noUris = refusal(storeOnly, unlocated.wanted(pinned = true))
    assertEquals(noUris, LockError.NoUris(dep10.identity))
    assertEquals(
      noUris.message,
      "dep 1.0.0 is selected, but nothing gives a URI for it, so a build could not download it"
    )
  }

  test("what selection refuses is reported as it says it") {
    val tooOld = refusal(
      remote(dep10, dep101, dep11, other(dep11)),
      dep10.wanted(pinned = true),
      other(dep11).wanted(pinned = true)
    )
    assertEquals(
      tooOld,
      LockError.Selection(
        LockResolveError.WantedTooOld(
          dep10.identity,
          dep11.version,
          other(dep11).identity
        )
      )
    )
    assertEquals(
      tooOld.message,
      "dep 1.0.0 is wanted, but other 1.0.0 needs dep 1.1.0: change the wanted version to 1.1.0"
    )
    assertEquals(
      locked(MemoryMain.State.empty),
      LibraryLock(SortedMap.empty, None, SortedMap.empty)
    )
  }

  test("the selected releases must be ones a build accepts together") {
    // `clash` 1.1.0 moved to the package name `side` already has. Its history
    // says it follows 1.0.0, and `user` depends on both.
    val clash10 = lib(
      "clash",
      Version(1, 0, 0),
      "package Pkg/A\nexport a\na = 1\n",
      Nil,
      Nil,
      None
    )
    val clash11 = lib(
      "clash",
      Version(1, 1, 0),
      "package Pkg/B\nexport b\nb = 2\n",
      Nil,
      Nil,
      Some(clash10)
    )
    val side = lib(
      "side",
      Version(1, 0, 0),
      "package Pkg/B\nexport b\nb = 3\n",
      Nil,
      Nil,
      None
    )
    val both = lib(
      "both",
      Version(1, 0, 0),
      "package Pkg/Both\nfrom Pkg/A import a\nfrom Pkg/B import b\nexport sum\nsum = a.add(b)\n",
      Nil,
      List(clash10, side),
      None
    )
    val newer = lib(
      "newer",
      Version(1, 0, 0),
      "package Pkg/Newer\nfrom Pkg/B import b\nexport n\nn = b\n",
      Nil,
      List(clash11),
      None
    )
    val clash = refusal(
      remote(clash10, clash11, side, both, newer),
      both.wanted(pinned = true),
      newer.wanted(pinned = true)
    )
    assertEquals(
      clash,
      LockError.Refused(
        "ambiguous dependency providers in both 1.0.0: Pkg/B: clash 1.1.0, side 1.0.0"
      )
    )
    assertEquals(
      clash.message,
      "the selected releases do not build together: ambiguous dependency providers in both " +
        "1.0.0: Pkg/B: clash 1.1.0, side 1.0.0"
    )
  }

  private def core(version: Version, previous: Option[Lib]): Lib =
    lib(
      "core_alpha",
      version,
      "package Stand/Core\nexport base\nbase = 1\n",
      Nil,
      Nil,
      previous
    )

  private val core100 = core(Version(10, 0, 0), None)
  private val core101 = core(Version(10, 1, 0), Some(core100))

  private def onCore(supplied: Lib): Lib =
    lib(
      "app",
      Version(1, 0, 0),
      "package Stand/App\nfrom Stand/Core import base\nexport app\napp = base\n",
      Nil,
      List(supplied),
      None
    )

  test(
    "the toolchain's core answers every edge to the core and is not downloaded or selected"
  ) {
    val app = onCore(core100)
    val wanted = List(app.wanted(pinned = true))
    val served = remote(core100, core101, app)

    val (after, lock) =
      lockIn(served, wanted, Some(core101), None).fold(fail(_), identity)
    assertEquals(
      lock.core,
      Some(
        LockedCore(
          core101.name,
          core101.version,
          core101.digests,
          List(LockStandIn(core100.version, history))
        )
      )
    )
    assertEquals(lock.libraries.keys.toList.map(_.text), List("app_1"))
    assertEquals(lock.libraries(app.key).deps, List(core101.key))
    // The toolchain's file is used where it is.
    assertEquals(after.get(core101.casFile), None)
    assertEquals(read(lock), Right(lock))

    // Built against the toolchain's own core, nothing is replaced.
    val current = onCore(core101)
    assertEquals(
      lockIn(
        remote(core101, current),
        List(current.wanted(pinned = true)),
        Some(core101),
        None
      )
        .map(_._2.core.map(_.standsInFor)),
      Right(Some(Nil))
    )

    // With no toolchain core, the core is a library like the others.
    assertEquals(
      lockIn(served, wanted, None, None).map(
        _._2.libraries.keys.toList.map(_.text)
      ),
      Right(List("app_1", "core_alpha_10"))
    )

    assertEquals(
      lockIn(
        remote(core100, core101, current),
        List(current.wanted(pinned = true)),
        Some(core100),
        None
      )
        .map(_._2.render),
      Left(
        "app 1.0.0 needs core_alpha 10.1.0, but the toolchain supplies 10.0.0: use a newer toolchain"
      )
    )

    // An older core is read like any release, to show that the toolchain's
    // may stand in for it.
    assertEquals(
      lockIn(remote(core101, app), wanted, Some(core101), None).left
        .map(_.linesIterator.next()),
      Left("cannot read core_alpha 10.0.0, which app 1.0.0 needs:")
    )

    // A wanted core is to be removed, whatever it is pinned to.
    val wantedCore =
      core101.wanted(pinned = true).copy(hashes = core100.digests.hashes.toList)
    assertEquals(
      lockIn(remote(core101), List(wantedCore), Some(core101), None)
        .map(_._2.render),
      Left(
        "core_alpha 10.1.0 is wanted, but the toolchain supplies core_alpha 10.1.0: " +
          "remove it from the wanted libraries"
      )
    )

    // Another build of the toolchain's version is not the toolchain's core.
    val rebuilt =
      core101.mapLibrary(_.copy(repoUri = "https://example.com/rebuilt"))
    val message = lockIn(
      remote(rebuilt, current),
      List(current.wanted(pinned = true)),
      Some(rebuilt),
      None
    )
      .fold(identity, got => fail(got._2.render))
    assert(
      message.startsWith(
        "core_alpha 10.1.0, which app 1.0.0 needs, has other contents"
      ),
      message
    )
  }

  test("a core file that is not a usable library is an error") {
    val wanted = List(dep10.wanted(pinned = true))
    assertEquals(
      lockIn(remote(dep10), wanted, Some(core101), None).left
        .map(_.takeWhile(_ != ':')),
      Left("cannot use the core library remote/core_alpha-10.1.0.bosatsu_lib")
    )
    val garbage = remote(dep10)
      .withFile(
        path(core101.file),
        MemoryMain.FileContent.Bytes(Bytes.fromUTF8String("junk"))
      )
      .get
    assert(
      lockIn(garbage, wanted, Some(core101), None).left
        .exists(_.contains("not a Bosatsu library")),
      lockIn(garbage, wanted, Some(core101), None)
    )
    val unnamed = core101.mapLibrary(_.copy(name = ""))
    assertEquals(
      lockIn(remote(dep10, unnamed), wanted, Some(core101), None)
        .map(_._2.render),
      Left(
        s"cannot use the core library ${core101.file}: a library with no name"
      )
    )
    val unversioned = core101.mapLibrary(_.copy(descriptor = None))
    assertEquals(
      lockIn(remote(dep10, unversioned), wanted, Some(core101), None)
        .map(_._2.render),
      Left(
        s"cannot use the core library ${core101.file}: core_alpha with no valid version"
      )
    )
  }

  private def read(lock: LibraryLock): Either[String, LibraryLock] =
    Json.parserFile.parseAll(lock.render).leftMap(_.show).flatMap { json =>
      LibraryLock.lockReader.read(Json.Path.Root, json).leftMap(_._1)
    }

  private def runTool(
      from: MemoryMain.State,
      args: String*
  ): Either[String, (MemoryMain.State, Output[Path])] =
    module.run("tool" :: "lock" :: args.toList) match {
      case Left(help) => fail(s"help for $args: $help")
      case Right(io)  =>
        io.run(from)
          .flatMap { case (next, output) =>
            module.reportOutput(output).run(next).map { case (done, _) =>
              (done, output)
            }
          }
          .leftMap(_.getMessage)
    }

  test(
    "tool lock writes the lock, and --check accepts only what it would write"
  ) {
    val needs10 = user(dep10)
    val needs11 = other(dep11)
    val wanted =
      List(needs10.wanted(pinned = true), needs11.wanted(pinned = false))
    val expected =
      locked(remote(dep10, dep101, dep11, needs10, needs11), wanted*)
    val served = remote(dep10, dep101, dep11, needs10, needs11)
      .withFile(
        path("deps.json"),
        MemoryMain.FileContent.Str(LibraryLock.wantedListJson(wanted).render)
      )
      .get
    val args = List("--deps", "deps.json", "--lock", "out/deps.lock.json")

    // Nothing to check against yet.
    assertEquals(
      runTool(served, (args :+ "--check")*).map(_ => ()),
      Left(
        "out/deps.lock.json is not the lock of the wanted libraries: lock again"
      )
    )

    val (written, _) = runTool(served, args*).fold(fail(_), identity)
    assertEquals(
      written.get(path("out/deps.lock.json")),
      Some(
        Right(
          MemoryMain.FileContent.Bytes(Bytes.fromUTF8String(expected.render))
        )
      )
    )
    // With no --cas_dir nothing is left behind but the lock.
    assertEquals(written.get(path("store")), None)

    assert(runTool(written, (args :+ "--check")*).isRight)
    // Writing again, with the lock there and a store, changes nothing.
    val (rewritten, _) = runTool(
      written,
      (args ::: List("--cas_dir", "store/cas"))*
    ).fold(fail(_), identity)
    assertEquals(
      rewritten.get(path("out/deps.lock.json")),
      written.get(path("out/deps.lock.json"))
    )
    assert(rewritten.get(needs10.casFile).nonEmpty)

    // A lock of another request is out of date.
    val fewer = written
      .withFile(
        path("deps.json"),
        MemoryMain.FileContent
          .Str(LibraryLock.wantedListJson(wanted.take(1)).render)
      )
      .get
    assertEquals(
      runTool(fewer, (args :+ "--check")*).map(_ => ()),
      Left(
        "out/deps.lock.json is not the lock of the wanted libraries: lock again"
      )
    )

    // A lock that cannot be read is not silently replaced.
    val broken = written
      .withFile(path("out/deps.lock.json"), MemoryMain.FileContent.Str("{}"))
      .get
    val unread = runTool(broken, args*)
      .fold(identity, _ => fail("replaced a lock that was not read"))
    assert(
      unread.startsWith(
        "out/deps.lock.json is not a lock this command wrote; delete it to lock afresh: " +
          "invalid manifest out/deps.lock.json"
      ),
      unread
    )
    assertEquals(
      runTool(broken, (args :+ "--check")*).map(_ => ()),
      Left(unread)
    )

    // An input is not written over, and is not taken for a lock either.
    assertEquals(
      runTool(served, "--deps", "deps.json", "--lock", "deps.json").map(_ =>
        ()
      ),
      Left("output deps.json refers to runtime input deps.json")
    )

    // What the locker refuses is the command's error, and nothing is written.
    val tooOld = remote(dep10, dep101, dep11, needs11)
      .withFile(
        path("deps.json"),
        MemoryMain.FileContent.Str(
          LibraryLock
            .wantedListJson(
              List(dep10.wanted(pinned = true), needs11.wanted(pinned = true))
            )
            .render
        )
      )
      .get
    assertEquals(
      runTool(tooOld, args*).map(_._1.get(path("out/deps.lock.json"))),
      Left(
        "dep 1.0.0 is wanted, but other 1.0.0 needs dep 1.1.0: change the wanted version to 1.1.0"
      )
    )

    // The core file comes from the toolchain.
    val app = onCore(core100)
    val withCore = remote(core100, core101, app)
      .withFile(
        path("deps.json"),
        MemoryMain.FileContent.Str(
          LibraryLock.wantedListJson(List(app.wanted(pinned = true))).render
        )
      )
      .get
    val (coreLocked, _) = runTool(
      withCore,
      (args ::: List("--core-library", core101.file))*
    ).fold(fail(_), identity)
    assertEquals(
      coreLocked.get(path("out/deps.lock.json")),
      Some(
        Right(
          MemoryMain.FileContent.Bytes(
            Bytes.fromUTF8String(
              lockIn(
                remote(core100, core101, app),
                List(app.wanted(pinned = true)),
                Some(core101),
                None
              )
                .fold(fail(_), _._2.render)
            )
          )
        )
      )
    )
  }
}
