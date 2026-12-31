package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.{Eq, Hash}
import cats.collections.HashMap
import cats.data.NonEmptyList
import cats.effect.{IO, Resource}
import cats.implicits._
import cats.effect.unsafe.implicits.global
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.library.{
  Command,
  LibraryDigests,
  LibraryLock,
  LibraryLocker,
  LockKey,
  Name,
  Version,
  WantedLibrary
}
import com.sun.net.httpserver.HttpServer
import java.io.{
  ByteArrayInputStream,
  ByteArrayOutputStream,
  File,
  InputStream,
  PrintStream
}
import java.net.{InetAddress, InetSocketAddress}
import java.nio.file.{Files, Path, Paths}
import java.util.Comparator
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedMap

class IOPlatformIOTest extends munit.ScalaCheckSuite {
  private val genRegion: Gen[Region] =
    for {
      start <- Gen.choose(0, 200)
      length <- Gen.choose(0, 50)
    } yield Region(start, start + length)

  val sortedEq: Eq[List[Package.Interface]] =
    new Eq[List[Package.Interface]] {
      given Eq[Package.Interface] =
        // Safe: Package.Interface is immutable and uses structural equals.
        Eq.fromUniversalEquals
      def eqv(l: List[Package.Interface], r: List[Package.Interface]) =
        // we are only sorting the left because we expect the right
        // to come out sorted
        l.sortBy(_.name.asString) === r
    }

  private def deleteRecursively(path: Path): Unit = {
    val walk = Files.walk(path)
    try {
      walk.sorted(Comparator.reverseOrder()).forEach { p =>
        Files.deleteIfExists(p)
        ()
      }
    } finally walk.close()
  }

  private def withTempDir[A](fn: Path => A): A = {
    val dir = Files.createTempDirectory("bosatsu-io-platform-")
    try fn(dir)
    finally deleteRecursively(dir)
  }

  def testWithTempFile(fn: Path => IO[Unit]): Unit = {
    val tempRes = Resource.make(IO.blocking {
      val f = File.createTempFile("proto_test", ".proto")
      f.toPath
    }) { path =>
      IO.blocking {
        val _ = path.toFile.delete
        ()
      }
    }

    tempRes.use(fn).unsafeRunSync()
  }

  property("binary stdout preserves every byte without adding text formatting") {
    forAll { (values: List[Byte]) =>
      val output = new ByteArrayOutputStream()
      val stream = new PrintStream(output)
      val platform = new IOPlatformIO(CompilerBuildInfo.constant) {
        override protected def stdout: PrintStream = stream
      }
      try {
        platform
          .writeStdoutBytes(Bytes.copyFromArray(values.toArray))
          .unsafeRunSync()
        assertEquals(output.toByteArray.toList, values)
      } finally stream.close()
    }
  }

  property("binary stdin is read as exact bytes") {
    forAll { (values: List[Byte]) =>
      val input = new ByteArrayInputStream(values.toArray)
      val platform = new IOPlatformIO(CompilerBuildInfo.constant) {
        override protected def stdin: InputStream = input
      }
      assertEquals(
        platform.readStdinBytes.unsafeRunSync().copyToArray.toList,
        values
      )
    }
  }

  test("file-key Hash preserves native identity across reads and aliases") {
    withTempDir { root =>
      val original = Files.writeString(root.resolve("original"), "contents")
      val other = Files.writeString(root.resolve("other"), "contents")
      val hard = Files.createLink(root.resolve("hard"), original)
      val symbolic =
        Files.createSymbolicLink(root.resolve("symbolic"), original)
      val paths = List(original, original, hard, symbolic, other)
      val keys =
        paths.traverse(IOPlatformIO.existingFileKey).unsafeRunSync().flatten
      assertEquals(keys.size, paths.size)
      // This fixture must exercise native identities. A resolved-path fallback
      // alone cannot equate distinct hard-link names.
      assert(keys.forall(_.isRight))
      given Hash[IOPlatformIO.FileKey] = IOPlatformIO.fileKeyHash
      val identity = Hash[IOPlatformIO.FileKey]
      keys.take(4).foreach { key =>
        assert(identity.eqv(key, keys.head))
        assertEquals(identity.hash(key), identity.hash(keys.head))
      }
      assert(!identity.eqv(keys.head, keys.last))
      val index = HashMap.fromSeq(keys.map(_ -> ()))
      assertEquals(index.size, 2)
    }
  }

  test("we can roundtrip interfaces through file") {
    forAll(Generators.smallDistinctByList(Generators.interfaceGen)(_.name)) {
      ifaces =>
        testWithTempFile { path =>
          for {
            _ <- IOPlatformIO.writeInterfaces(ifaces, path)
            ifaces1 <- IOPlatformIO.readInterfaces(path :: Nil)
            _ = assert(sortedEq.eqv(ifaces, ifaces1))
          } yield ()
        }
    }
  }

  test("we can roundtrip packages through proto on disk") {
    forAll(Generators.genPackage(genRegion, 3)) { packMap =>
      val packList = packMap.toList.sortBy(_._1).map(_._2)
      testWithTempFile { path =>
        for {
          _ <- IOPlatformIO.writePackages(packList, path)
          packList1 <- IOPlatformIO.readPackages(path :: Nil)
          psort = packList1.sortBy(_.name)
          // a written package has no proofs
          _ = assertEquals(psort, packList.map(TestUtils.unrecordedPackage(_)))
        } yield ()
      }
    }
  }

  test("whole package readers retain and validate scoped bundle requirements") {
    val local = proto.Packages(
      packages = List(proto.Package(strings = List("Demo"), packageName = 1)),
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
        proto.Package(
          strings = List("Client", "External"),
          packageName = 1,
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

    testWithTempFile { path =>
      for {
        _ <- IOPlatformIO.writePackageBundle(local, path)
        localPackages <- IOPlatformIO.readPackages(List(path))
        _ = assertEquals(localPackages.map(_.name.asString), List("Demo"))
        _ <- IOPlatformIO.writePackageBundle(imported, path)
        rejected <- IOPlatformIO.readPackages(List(path)).attempt
        msg = rejected.swap.toOption
          .getOrElse(fail("accepted an imported scoped bundle"))
          .getMessage
        _ = assert(msg.contains("unavailable imported provider context"), msg)
        malformed <- IOPlatformIO.writePackageBundle(
          local.copy(buildRequirements =
            Some(proto.BuildRequirements(scopedVersion = 2))
          ),
          path
        ) *> IOPlatformIO.readPackages(List(path)).attempt
        malformedMsg = malformed.swap.toOption
          .getOrElse(fail("accepted an unsupported requirement version"))
          .getMessage
        _ = assert(
          malformedMsg.contains(
            "unsupported scoped build requirements version 2"
          ),
          malformedMsg
        )
      } yield ()
    }
  }

  test(
    "a cached library is filed under its other hash in a cache directory that does not exist yet"
  ) {
    val version = Some(Version(1, 0, 0).toProto)
    val lib = proto.Library(
      name = "dep",
      descriptor = Some(proto.LibDescriptor(version = version))
    )
    val bytes = Bytes.fromMessage(lib)
    val blake3 =
      Algo.WithAlgo[HashValue, Algo.Blake3](Algo.hash[Algo.Blake3](bytes))
    val sha256 =
      Algo.WithAlgo[HashValue, Algo.Sha256](Algo.hash[Algo.Sha256](bytes))
    val dep = proto.LibDependency(
      name = "dep",
      desc = Some(
        proto.LibDescriptor(
          version = version,
          hashes = List(blake3.toIdent, sha256.toIdent)
        )
      )
    )
    withTempDir { dir =>
      val cas = new Command.Cas(dir.resolve("cas"), IOPlatformIO)
      val unchanged = List(Right(false), Right(false))
      val check = for {
        // in the cache under its BLAKE3 only: there is no sha256 directory
        _ <- IOPlatformIO.writeFileSetAtomic(
          List(cas.hashPath(blake3) -> bytes)
        )
        filed <- cas.fetchIfNeeded(dep)
        _ = assertEquals(filed.values.toList, unchanged)
        copy <- IOPlatformIO.readBytes(cas.hashPath(sha256))
        _ = assert(copy.sameBytes(bytes))
        // the copy is then a cache hit of its own
        again <- cas.fetchIfNeeded(dep)
        _ = assertEquals(again.values.toList, unchanged)
      } yield ()
      check.unsafeRunSync()
    }
  }

  /** Serve `files` by path on this machine, and `/moved` as a redirect to
    * `/dep.bosatsu_lib`; any other path is not found.
    */
  private def withHttpServer[A](
      files: List[(String, Bytes)]
  )(fn: String => IO[A]): IO[A] =
    Resource
      .make(IO.blocking {
        val server = HttpServer.create(
          new InetSocketAddress(InetAddress.getLoopbackAddress, 0),
          0
        )
        server.createContext(
          "/",
          exchange => {
            val requested = exchange.getRequestURI.getPath
            files.collectFirst {
              case (path, bytes) if path == requested => bytes
            } match {
              case Some(bytes) =>
                exchange.sendResponseHeaders(200, bytes.length.toLong)
                exchange.getResponseBody.write(bytes.copyToArray)
              case None if requested == "/moved" =>
                exchange.getResponseHeaders.add("Location", "/dep.bosatsu_lib")
                exchange.sendResponseHeaders(302, -1L)
              case None =>
                exchange.sendResponseHeaders(404, -1L)
            }
            exchange.close()
          }
        )
        server.start()
        server
      })(server => IO.blocking(server.stop(0)))
      .use(server => fn(s"http://127.0.0.1:${server.getAddress.getPort}"))

  private val lockDep = proto.Library(
    name = "dep",
    descriptor =
      Some(proto.LibDescriptor(version = Some(Version(1, 0, 0).toProto)))
  )
  private val lockDepBytes = Bytes.fromMessage(lockDep)
  private val lockDepDigests = LibraryDigests.ofBytes(lockDepBytes)

  test(
    "downloads with and without a known hash follow redirects and report each failure"
  ) {
    withTempDir { dir =>
      val check = withHttpServer(List("/dep.bosatsu_lib" -> lockDepBytes)) {
        base =>
          val kept = dir.resolve("kept").resolve("dep.bosatsu_lib")
          val wrong = dir.resolve("wrong.bosatsu_lib")
          val sha256 = lockDepDigests.sha256
          for {
            direct <- IOPlatformIO.fetchBytes(s"$base/dep.bosatsu_lib")
            _ = assert(direct.exists(_.sameBytes(lockDepBytes)), direct)
            moved <- IOPlatformIO.fetchBytes(s"$base/moved")
            _ = assert(moved.exists(_.sameBytes(lockDepBytes)), moved)
            missing <- IOPlatformIO.fetchBytes(s"$base/missing")
            _ = assertEquals(
              missing.left.map(Some(_)),
              Left(
                Some(
                  PlatformIO.FetchFailure
                    .HttpStatus(s"$base/missing", "404 Not Found")
                )
              )
            )
            malformed <- IOPlatformIO.fetchBytes("http://[not a uri")
            _ = assert(
              malformed.left.exists {
                case PlatformIO.FetchFailure.Network(uri, _) =>
                  uri == "http://[not a uri"
                case _ => false
              },
              malformed
            )
            // Nothing listens on a port this machine just gave back.
            closed <- withHttpServer(Nil)(IO.pure)
            refused <- IOPlatformIO.fetchBytes(s"$closed/dep.bosatsu_lib")
            _ = assert(
              refused.left.exists {
                case PlatformIO.FetchFailure.Network(_, _) => true
                case _                                     => false
              },
              refused
            )

            stored <- IOPlatformIO.fetchHash(
              Algo.sha256Algo,
              sha256,
              kept,
              s"$base/moved"
            )
            _ = assertEquals(stored, Right(()))
            onDisk <- IOPlatformIO.readBytes(kept)
            _ = assert(onDisk.sameBytes(lockDepBytes))
            other = HashValue[Algo.Sha256]("0" * 64)
            mismatch <- IOPlatformIO.fetchHash(
              Algo.sha256Algo,
              other,
              wrong,
              s"$base/dep.bosatsu_lib"
            )
            _ = assertEquals(
              mismatch,
              Left(
                PlatformIO.FetchHashFailure.HashMismatch(
                  s"$base/dep.bosatsu_lib",
                  other.toIdent,
                  sha256.toIdent
                )
              )
            )
            absent <- IOPlatformIO.fetchHash(
              Algo.sha256Algo,
              sha256,
              wrong,
              s"$base/missing"
            )
            _ = assertEquals(
              absent,
              Left(
                PlatformIO.FetchHashFailure
                  .HttpStatus(s"$base/missing", "404 Not Found")
              )
            )
            wrongExists <- IOPlatformIO.fileExists(wrong)
            _ = assert(!wrongExists)
          } yield ()
      }
      check.unsafeRunSync()
    }
  }

  test(
    "a lock is made from file and http URIs, and again from its store alone"
  ) {
    withTempDir { dir =>
      def userLibrary(depUri: String): proto.Library =
        proto.Library(
          name = "user",
          descriptor =
            Some(proto.LibDescriptor(version = Some(Version(1, 0, 0).toProto))),
          privateDependencies = List(
            proto.LibDependency(
              "dep",
              Some(
                proto.LibDescriptor(
                  Some(Version(1, 0, 0).toProto),
                  lockDepDigests.idents,
                  List(depUri)
                )
              )
            )
          )
        )
      val userFile = dir.resolve("local dir").resolve("user.bosatsu_lib")
      val wanted = WantedLibrary(
        Name("user"),
        Version(1, 0, 0),
        NonEmptyList.one(userFile.toUri.toString),
        Nil
      )
      def request(previous: Option[LibraryLock]) =
        LibraryLocker.Request(
          SortedMap(wanted.key -> wanted),
          None,
          previous,
          dir.resolve("cas")
        )

      val check = for {
        made <- withHttpServer(List("/dep.bosatsu_lib" -> lockDepBytes)) {
          base =>
            val user = userLibrary(s"$base/dep.bosatsu_lib")
            IOPlatformIO.writeFileSetAtomic(
              List(userFile -> Bytes.fromMessage(user))
            ) *>
              LibraryLocker.lock(IOPlatformIO, request(None)).map(_ -> user)
        }
        (result, user) = made
        lock = result.fold(error => fail(error.message), identity)
        _ = assertEquals(
          lock.libraries.keys.toList.map(_.text),
          List("dep_1", "user_1")
        )
        _ = assertEquals(
          lock.libraries(LockKey(Name("dep"), 1L)).digests,
          lockDepDigests
        )
        _ = assertEquals(
          lock.libraries(wanted.key).digests,
          LibraryDigests.ofBytes(Bytes.fromMessage(user))
        )
        _ = assertEquals(
          lock.libraries(wanted.key).uris,
          List(userFile.toUri.toString)
        )
        // The server is gone and so is the file: the store and the old lock
        // are enough, and give the same bytes.
        _ <- IO.blocking(Files.delete(userFile))
        again <- LibraryLocker.lock(IOPlatformIO, request(Some(lock)))
        _ = assertEquals(again.map(_.render), Right(lock.render))
        cold <- LibraryLocker.lock(IOPlatformIO, request(None))
        _ = assert(
          cold.left.exists(
            _.message.startsWith("cannot read user 1.0.0, which is wanted:")
          ),
          cold
        )
      } yield ()
      check.unsafeRunSync()
    }
  }

  test("relativize handles src and ./src under an absolute root") {
    val root = Files.createTempDirectory("bosatsu-io-platform").toAbsolutePath
    val srcAbs = IOPlatformIO.resolve(root, Paths.get("src"))
    val srcDotAbs = IOPlatformIO.resolve(root, Paths.get("./src"))

    val relSrc = IOPlatformIO.relativize(root, srcAbs)
    assert(relSrc.nonEmpty)
    assertEquals(
      IOPlatformIO.resolve(root, relSrc.get).normalize,
      srcAbs.normalize
    )

    val relDotSrc = IOPlatformIO.relativize(root, srcDotAbs)
    assert(relDotSrc.nonEmpty)
    assertEquals(
      IOPlatformIO.resolve(root, relDotSrc.get).normalize,
      srcDotAbs.normalize
    )
  }

  test("gitTopLevelFrom finds a checkout root with a .git directory") {
    withTempDir { root =>
      Files.createDirectories(root.resolve(".git"))
      val nested = Files.createDirectories(root.resolve("a/b"))

      assertEquals(
        IOPlatformIO.gitTopLevelFrom(nested).unsafeRunSync(),
        Some(root)
      )
    }
  }

  test("gitTopLevelFrom finds a checkout root with a .git worktree file") {
    withTempDir { root =>
      Files.writeString(root.resolve(".git"), "gitdir: /tmp/worktree\n")
      val nested = Files.createDirectories(root.resolve("a/b"))

      assertEquals(
        IOPlatformIO.gitTopLevelFrom(nested).unsafeRunSync(),
        Some(root)
      )
    }
  }

  test("gitTopLevelFrom stops at filesystem root when no .git entry exists") {
    withTempDir { root =>
      val nested = Files.createDirectories(root.resolve("a/b"))

      assertEquals(
        IOPlatformIO.gitTopLevelFrom(nested).unsafeRunSync(),
        None
      )
    }
  }
}
