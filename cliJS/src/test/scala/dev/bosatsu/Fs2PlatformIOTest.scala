package dev.bosatsu

import cats.data.NonEmptyList
import cats.effect.{Deferred, Fiber, IO, Outcome, Ref, Resource}
import cats.effect.unsafe.implicits.global
import cats.syntax.all._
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
import dev.bosatsu.tool.{ExitCode, Output}
import fs2.io.file.{Files, Path}
import munit.FunSuite
import org.typelevel.paiges.Doc
import java.io.IOException
import scala.collection.immutable.SortedMap
import scala.concurrent.duration.DurationInt
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.scalajs.js.typedarray.Uint8Array
import _root_.bosatsu.{TypedAst => proto}

@js.native
private trait DocumentStat extends js.Object {
  val mode: Int = js.native
  val uid: Int = js.native
  val gid: Int = js.native
  val ino: Double = js.native
}

@js.native
@JSImport("fs/promises", "stat")
private object DocumentStat
    extends js.Function1[String, js.Promise[DocumentStat]] {
  def apply(path: String): js.Promise[DocumentStat] = js.native
}

@js.native
@JSImport("fs/promises", "chmod")
private object DocumentChmod
    extends js.Function2[String, Int, js.Promise[Unit]] {
  def apply(path: String, mode: Int): js.Promise[Unit] = js.native
}

@js.native
private trait NodeHttpRequest extends js.Object {
  val url: String = js.native
}

@js.native
private trait NodeHttpResponse extends js.Object {
  def writeHead(status: Int): js.Any = js.native
  def writeHead(status: Int, headers: js.Dictionary[String]): js.Any = js.native
  def end(): js.Any = js.native
  def end(body: Uint8Array): js.Any = js.native
}

@js.native
private trait NodeHttpAddress extends js.Object {
  val port: Int = js.native
}

@js.native
private trait NodeHttpServer extends js.Object {
  def listen(port: Int, host: String, listening: js.Function0[Unit]): js.Any =
    js.native
  def address(): NodeHttpAddress = js.native
  def closeAllConnections(): Unit = js.native
  def close(closed: js.Function0[Unit]): js.Any = js.native
}

@js.native
@JSImport("http", "createServer")
private object NodeCreateServer
    extends js.Function1[
      js.Function2[NodeHttpRequest, NodeHttpResponse, Unit],
      NodeHttpServer
    ] {
  def apply(
      handler: js.Function2[NodeHttpRequest, NodeHttpResponse, Unit]
  ): NodeHttpServer =
    js.native
}

@js.native
private trait NodeFileUrl extends js.Object {
  val href: String = js.native
}

@js.native
@JSImport("url", "pathToFileURL")
private object NodePathToFileUrl extends js.Function1[String, NodeFileUrl] {
  def apply(path: String): NodeFileUrl = js.native
}

class Fs2PlatformIOTest extends FunSuite {

  /** Serve `files` by path on this machine, and `/moved` as a redirect to
    * `/dep.bosatsu_lib`; any other path is not found.
    */
  private def withHttpServer[A](
      files: List[(String, Bytes)]
  )(fn: String => IO[A]): IO[A] =
    Resource
      .make(
        IO.async_[NodeHttpServer] { done =>
          val server = NodeCreateServer { (request, response) =>
            val requested = request.url
            files.collectFirst {
              case (path, bytes) if path == requested => bytes
            } match {
              case Some(bytes) =>
                val body = new Uint8Array(
                  js.Array(
                    bytes.copyToArray.toIndexedSeq
                      .map(byte => (byte & 0xff).toShort)*
                  )
                )
                val _ = response.writeHead(200)
                val _ = response.end(body)
              case None if requested == "/moved" =>
                val _ = response.writeHead(
                  302,
                  js.Dictionary("Location" -> "/dep.bosatsu_lib")
                )
                val _ = response.end()
              case None =>
                val _ = response.writeHead(404)
                val _ = response.end()
            }
            ()
          }
          val _ = server.listen(
            0,
            "127.0.0.1",
            (() => done(Right(server))): js.Function0[Unit]
          )
        }
      ) { server =>
        IO.async_[Unit] { done =>
          server.closeAllConnections()
          val _ = server.close((() => done(Right(()))): js.Function0[Unit])
        }
      }
      .use(server => fn(s"http://127.0.0.1:${server.address().port}"))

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
    Files.forIO.tempDirectory
      .use { dir =>
        withHttpServer(List("/dep.bosatsu_lib" -> lockDepBytes)) { base =>
          val kept = dir / "kept" / "dep.bosatsu_lib"
          val wrong = dir / "wrong.bosatsu_lib"
          val sha256 = lockDepDigests.sha256
          for {
            direct <- Fs2PlatformIO.fetchBytes(s"$base/dep.bosatsu_lib")
            _ = assert(direct.exists(_.sameBytes(lockDepBytes)), direct)
            moved <- Fs2PlatformIO.fetchBytes(s"$base/moved")
            _ = assert(moved.exists(_.sameBytes(lockDepBytes)), moved)
            missing <- Fs2PlatformIO.fetchBytes(s"$base/missing")
            _ = assertEquals(
              missing.left.map(Some(_)),
              Left(
                Some(
                  PlatformIO.FetchFailure
                    .HttpStatus(s"$base/missing", "404 Not Found")
                )
              )
            )
            malformed <- Fs2PlatformIO.fetchBytes("http://[not a uri")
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
            refused <- Fs2PlatformIO.fetchBytes(s"$closed/dep.bosatsu_lib")
            _ = assert(
              refused.left.exists {
                case PlatformIO.FetchFailure.Network(_, _) => true
                case _                                     => false
              },
              refused
            )

            stored <- Fs2PlatformIO.fetchHash(
              Algo.sha256Algo,
              sha256,
              kept,
              s"$base/moved"
            )
            _ = assertEquals(stored, Right(()))
            onDisk <- Fs2PlatformIO.readBytes(kept)
            _ = assert(onDisk.sameBytes(lockDepBytes))
            other = HashValue[Algo.Sha256]("0" * 64)
            mismatch <- Fs2PlatformIO.fetchHash(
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
            absent <- Fs2PlatformIO.fetchHash(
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
            wrongExists <- Fs2PlatformIO.fileExists(wrong)
            _ = assert(!wrongExists)
          } yield ()
        }
      }
      .unsafeToFuture()
  }

  test(
    "a lock is made from file and http URIs, and again from its store alone"
  ) {
    Files.forIO.tempDirectory
      .use { dir =>
        def userLibrary(depUri: String): proto.Library =
          proto.Library(
            name = "user",
            descriptor = Some(
              proto.LibDescriptor(version = Some(Version(1, 0, 0).toProto))
            ),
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
        val userFile = dir / "local dir" / "user.bosatsu_lib"
        val userUri = NodePathToFileUrl(userFile.toString).href
        val wanted = WantedLibrary(
          Name("user"),
          Version(1, 0, 0),
          NonEmptyList.one(userUri),
          Nil
        )
        def request(previous: Option[LibraryLock]) =
          LibraryLocker.Request(
            SortedMap(wanted.key -> wanted),
            None,
            previous,
            dir / "cas"
          )

        for {
          made <- withHttpServer(List("/dep.bosatsu_lib" -> lockDepBytes)) {
            base =>
              val user = userLibrary(s"$base/dep.bosatsu_lib")
              Fs2PlatformIO.writeFileSetAtomic(
                List(userFile -> Bytes.fromMessage(user))
              ) *>
                LibraryLocker.lock(Fs2PlatformIO, request(None)).map(_ -> user)
          }
          (result, user) = made
          lock = result.fold(error => fail(error.message), identity)
          _ = assert(userUri.contains("local%20dir"), userUri)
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
          _ = assertEquals(lock.libraries(wanted.key).uris, List(userUri))
          // The server is gone and so is the file: the store and the old lock
          // are enough, and give the same bytes.
          _ <- Files.forIO.delete(userFile)
          again <- LibraryLocker.lock(Fs2PlatformIO, request(Some(lock)))
          _ = assertEquals(again.map(_.render), Right(lock.render))
          cold <- LibraryLocker.lock(Fs2PlatformIO, request(None))
          _ = assert(
            cold.left.exists(
              _.message.startsWith("cannot read user 1.0.0, which is wanted:")
            ),
            cold
          )
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "Scala.js package readers keep scoped requirements at the bundle boundary"
  ) {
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

    val fs = Files.forIO
    fs.tempDirectory
      .use { dir =>
        val path = dir / "packages.bundle"
        for {
          _ <- Fs2PlatformIO.writePackageBundle(local, path)
          packages <- Fs2PlatformIO.readPackages(List(path))
          _ = assertEquals(packages.map(_.name.asString), List("Demo"))
          _ <- Fs2PlatformIO.writePackageBundle(imported, path)
          rejected <- Fs2PlatformIO.readPackages(List(path)).attempt
          msg = rejected.swap.toOption
            .getOrElse(fail("accepted an imported scoped bundle"))
            .getMessage
          _ = assert(msg.contains("unavailable imported provider context"), msg)
        } yield ()
      }
      .unsafeToFuture()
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
    Files.forIO.tempDirectory
      .use { dir =>
        val cas = new Command.Cas(dir / "cas", Fs2PlatformIO)
        val unchanged = List(Right(false), Right(false))
        for {
          // in the cache under its BLAKE3 only: there is no sha256 directory
          _ <- Fs2PlatformIO.writeFileSetAtomic(
            List(cas.hashPath(blake3) -> bytes)
          )
          filed <- cas.fetchIfNeeded(dep)
          _ = assertEquals(filed.values.toList, unchanged)
          copy <- Fs2PlatformIO.readBytes(cas.hashPath(sha256))
          _ = assert(copy.sameBytes(bytes))
          // the copy is then a cache hit of its own
          again <- cas.fetchIfNeeded(dep)
          _ = assertEquals(again.values.toList, unchanged)
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "compile-packages rebuilds changed artifacts in place and restores them on a later install failure"
  ) {
    val fs = Files.forIO
    val module = new MainModule(Fs2PlatformIO)
    fs.tempDirectory
      .use { dir =>
        val source = dir / "App.bosatsu"
        val pkg = dir / "app.pkg"
        val sig = dir / "app.sig"
        val absent = dir / "new.sig"
        def compile = IO
          .fromEither(
            module
              .run(
                List(
                  "tool",
                  "compile-packages",
                  "--src",
                  source.toString,
                  "--packages-out",
                  pkg.toString,
                  "--sig-out",
                  sig.toString
                )
              )
              .leftMap(h => new IOException(h.toString))
          )
          .flatten
          .flatMap(_.report(Fs2PlatformIO))
        def stat(path: Path) = IO
          .fromPromise(IO(DocumentStat(path.toString)))
          .map(s => (s.mode, s.uid, s.gid, s.ino))
        val outputs = List(pkg, sig)
        val normal = Fs2PlatformIO.documentWriteOps
        // Remove the later stage so its exclusive link fails after the existing
        // first file has been rewritten.
        val broken = Fs2PlatformIO.withDocumentWriteOps(
          normal.copy(
            writeStaged = (stage, bytes) =>
              normal.writeStaged(stage, bytes) *> fs.delete(stage)
          )
        )
        for {
          _ <- Fs2PlatformIO.writeDoc(
            source,
            Doc.text("package App\nexport first\nfirst = 1\n")
          )
          first <- compile
          _ = assertEquals(first, ExitCode.Success)
          before <- outputs.traverse(Fs2PlatformIO.readBytes)
          _ <- outputs.traverse_(p =>
            IO.fromPromise(IO(DocumentChmod(p.toString, 0x180)))
          )
          originalStats <- outputs.traverse(stat)
          _ <- Fs2PlatformIO.writeDoc(
            source,
            Doc.text("package App\nexport next\nnext = 2\n")
          )
          rebuilt <- compile
          _ = assertEquals(rebuilt, ExitCode.Success)
          after <- outputs.traverse(Fs2PlatformIO.readBytes)
          _ = assert(before.zip(after).forall { case (a, b) =>
            !a.sameBytes(b)
          })
          failed <- broken
            .writePackageOutputs(
              List(
                pkg -> Bytes.fromUTF8String("short"),
                absent -> Bytes.fromUTF8String("later")
              )
            )
            .attempt
          _ = assert(failed.isLeft)
          restored <- outputs.traverse(Fs2PlatformIO.readBytes)
          _ = assert(restored.zip(after).forall { case (a, b) =>
            a.sameBytes(b)
          })
          finalStats <- outputs.traverse(stat)
          _ = assertEquals(finalStats, originalStats)
          paths <- fs.walk(dir).compile.toList
          _ = assertEquals(paths.toSet, Set(dir, source, pkg, sig))
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "changed hard-linked package outputs preserve both names and roll back earlier outputs"
  ) {
    val fs = Files.forIO
    fs.tempDirectory
      .use { dir =>
        val pkg = dir / "app.pkg"
        val previous = dir / "previous.pkg"
        val sig = dir / "app.sig"
        val old = Bytes.fromUTF8String("original")
        val next = Bytes.fromUTF8String("new")
        for {
          _ <- Fs2PlatformIO.writePackageOutputs(List(sig -> old, pkg -> old))
          _ <- fs.createLink(previous, pkg)
          _ <- Fs2PlatformIO.writePackageOutputs(List(pkg -> old))
          failed <- Fs2PlatformIO
            .writePackageOutputs(List(sig -> next, pkg -> next))
            .attempt
          _ = assert(
            failed.swap.toOption.exists(_.getMessage.contains("hard-linked"))
          )
          contents <- List(sig, pkg, previous).traverse(Fs2PlatformIO.readBytes)
          _ = assert(contents.forall(_.sameBytes(old)))
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "deps rewrites changed output while retaining document permissions and inode"
  ) {
    val fs = Files.forIO
    val module = new MainModule(Fs2PlatformIO)
    fs.tempDirectory
      .use { dir =>
        val source = dir / "source.bosatsu"
        val output = dir / "deps.json"
        def run = IO
          .fromEither(
            module
              .run(
                List(
                  "tool",
                  "deps",
                  "--input",
                  source.toString,
                  "--output",
                  output.toString
                )
              )
              .leftMap(h => new IllegalArgumentException(h.toString))
          )
          .flatten
          .flatMap(_.report(Fs2PlatformIO))
        def stat = IO
          .fromPromise(IO(DocumentStat(output.toString)))
          .map(s => (s.mode, s.uid, s.gid, s.ino))
        for {
          _ <- Fs2PlatformIO.writeDoc(
            source,
            Doc.text("package Example/One\nvalue = 1\n")
          )
          first <- run
          _ = assertEquals(first, ExitCode.Success)
          oldOutput <- Fs2PlatformIO.readUtf8(output)
          _ <- IO.fromPromise(IO(DocumentChmod(output.toString, 0x180)))
          before <- stat
          _ <- fs
            .writeUtf8(source)(
              fs2.Stream.emit("package Example/Two\nvalue = 2\n")
            )
            .compile
            .drain
          second <- run
          _ = assertEquals(second, ExitCode.Success)
          newOutput <- Fs2PlatformIO.readUtf8(output)
          _ = assert(newOutput != oldOutput)
          _ = assert(newOutput.contains("Example/Two"), newOutput)
          after <- stat
          _ = assertEquals(after, before)
          paths <- fs.walk(dir).compile.toList
          _ = assertEquals(paths.toSet, Set(dir, source, output))
        } yield ()
      }
      .unsafeToFuture()
  }

  test("ordinary transpilation outputs overwrite writable documents in place") {
    val fs = Files.forIO
    List("600", "640", "644")
      .traverse_ { permissions =>
        fs.tempDirectory.use { dir =>
          val target = dir / "generated.txt"
          def stat = IO
            .fromPromise(IO(DocumentStat(target.toString)))
            .map(s => (s.mode, s.uid, s.gid, s.ino))
          for {
            _ <- Fs2PlatformIO.writeDoc(target, Doc.text("old"))
            _ <- IO.fromPromise(
              IO(
                DocumentChmod(target.toString, Integer.parseInt(permissions, 8))
              )
            )
            before <- stat
            result <- Output
              .TranspileOut(List(target -> Doc.text("changed")))
              .report(Fs2PlatformIO)
            _ = assertEquals(result, ExitCode.Success)
            content <- Fs2PlatformIO.readUtf8(target)
            _ = assertEquals(content, "changed")
            after <- stat
            _ = assertEquals(after, before)
            _ <- Fs2PlatformIO.writeDoc(target, Doc.text("retry"))
            retried <- Fs2PlatformIO.readUtf8(target)
            _ = assertEquals(retried, "retry")
            afterRetry <- stat
            _ = assertEquals(afterRetry, before)
            paths <- fs.walk(dir).compile.toList
            _ = assertEquals(paths.toSet, Set(dir, target))
          } yield ()
        }
      }
      .unsafeToFuture()
  }

  test(
    "atomic document replacement preserves access controls or fails without changing the inode"
  ) {
    val fs = Files.forIO
    List("600", "640", "644", "400")
      .traverse_ { permissions =>
        val mode = Integer.parseInt(permissions, 8)
        fs.tempDirectory.use { dir =>
          val target = dir / "document"
          def stat = IO
            .fromPromise(IO(DocumentStat(target.toString)))
            .map(s => (s.mode, s.uid, s.gid, s.ino))
          def assertTree = fs.walk(dir).compile.toList.map { paths =>
            assertEquals(paths.toSet, Set(dir, target))
          }
          for {
            _ <- fs.writeUtf8(target)(fs2.Stream.emit("sentinel")).compile.drain
            _ <- IO.fromPromise(IO(DocumentChmod(target.toString, mode)))
            before <- stat
            result <- Fs2PlatformIO
              .writeDocAtomic(target, Doc.text("replacement"))
              .attempt
            _ = assert(
              result.swap.toOption.exists(
                _.getMessage.contains("cannot preserve output access controls")
              ),
              result
            )
            after <- stat
            _ = assertEquals(after, before)
            content <- Fs2PlatformIO.readUtf8(target)
            _ = assertEquals(content, "sentinel")
            _ <- assertTree
            // An identical retry needs no inode replacement or ACL copying.
            _ <- Fs2PlatformIO.writeDocAtomic(target, Doc.text("sentinel"))
            afterRetry <- stat
            _ = assertEquals(afterRetry, before)
            _ <- assertTree
          } yield ()
        }
      }
      .unsafeToFuture()
  }

  test("atomic document publication handles nested and symlink destinations") {
    val fs = Files.forIO
    fs.tempDirectory
      .use { dir =>
        val nested = dir / "nested" / "stamp"
        val target = dir / "stamp-target"
        val link = dir / "stamp-link"
        val danglingTarget = dir / "new-target"
        val danglingLink = dir / "dangling-link"
        for {
          _ <- Fs2PlatformIO.writeDocAtomic(nested, Doc.text("nested"))
          nestedContent <- Fs2PlatformIO.readUtf8(nested)
          _ = assertEquals(nestedContent, "nested")
          _ <- Fs2PlatformIO.writeDocAtomic(target, Doc.text("old"))
          _ <- fs.createSymbolicLink(link, target)
          _ <- Fs2PlatformIO.writeDocAtomic(link, Doc.text("old"))
          rejected <- Fs2PlatformIO
            .writeDocAtomic(link, Doc.text("through link"))
            .attempt
          _ = assert(rejected.isLeft, rejected)
          targetContent <- Fs2PlatformIO.readUtf8(target)
          linkIsSymlink <- fs.isSymbolicLink(link)
          _ = assertEquals(targetContent, "old")
          _ = assert(linkIsSymlink)
          _ <- fs.createSymbolicLink(danglingLink, danglingTarget)
          _ <- Fs2PlatformIO.writeDocAtomic(
            danglingLink,
            Doc.text("created target")
          )
          danglingContent <- Fs2PlatformIO.readUtf8(danglingTarget)
          danglingLinkIsSymlink <- fs.isSymbolicLink(danglingLink)
          _ = assertEquals(danglingContent, "created target")
          _ = assert(danglingLinkIsSymlink)
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "atomic document publication preserves destinations and cleans staging after writer or rename failure"
  ) {
    val fs = Files.forIO
    fs.tempDirectory
      .use { dir =>
        val existing = dir / "existing-stamp"
        val absent = dir / "absent-stamp"
        val normalOps = Fs2PlatformIO.documentWriteOps
        def stat = IO
          .fromPromise(IO(DocumentStat(existing.toString)))
          .map(s => (s.mode, s.uid, s.gid, s.ino))
        def assertPreserved(before: (Int, Int, Int, Double)) =
          fs.walk(dir).compile.toList.flatMap { paths =>
            assertEquals(paths.toSet, Set(dir, existing))
            stat.map(after => assertEquals(after, before))
          }

        val partialWriteOps = normalOps.copy(
          writeStaged = (staged, _) => {
            normalOps.writeStaged(staged, Bytes.fromUTF8String("partial")) *>
              IO.raiseError(new IOException("staged write failed"))
          }
        )

        for {
          _ <- Fs2PlatformIO.writeDocAtomic(existing, Doc.text("sentinel"))
          _ <- IO.fromPromise(IO(DocumentChmod(existing.toString, 0x180)))
          before <- stat
          failedWrite <- Fs2PlatformIO
            .writeDocWith(existing, Doc.text("replacement"), partialWriteOps)
            .attempt
          _ = assert(
            failedWrite.swap.toOption
              .exists(_.getMessage == "staged write failed"),
            failedWrite
          )
          existingAfterWriteFailure <- Fs2PlatformIO.readUtf8(existing)
          _ = assertEquals(existingAfterWriteFailure, "sentinel")
          _ <- assertPreserved(before)
          failedAbsentWrite <- Fs2PlatformIO
            .writeDocWith(absent, Doc.text("replacement"), partialWriteOps)
            .attempt
          _ = assert(failedAbsentWrite.isLeft, failedAbsentWrite)
          absentAfterWriteFailure <- fs.exists(absent)
          _ = assert(!absentAfterWriteFailure)
          _ <- assertPreserved(before)
          events <- Ref.of[IO, List[String]](Nil)
          closeFailureOps = normalOps.copy(
            writeStaged = (staged, doc) =>
              normalOps.writeStaged(staged, doc) *>
                events
                  .update(_ :+ "closed")
                  .flatMap(_ =>
                    IO.raiseError(new IOException("staged writer close failed"))
                  ),
            replace = (staged, destination) =>
              events.update(_ :+ "replace") *> normalOps
                .replace(staged, destination)
          )
          failedClose <- Fs2PlatformIO
            .writeDocWith(existing, Doc.text("replacement"), closeFailureOps)
            .attempt
          _ = assert(
            failedClose.swap.toOption
              .exists(_.getMessage == "staged writer close failed"),
            failedClose
          )
          closeEvents <- events.get
          _ = assertEquals(closeEvents, List("closed"))
          existingAfterCloseFailure <- Fs2PlatformIO.readUtf8(existing)
          _ = assertEquals(existingAfterCloseFailure, "sentinel")
          _ <- assertPreserved(before)
          failedAbsentClose <- Fs2PlatformIO
            .writeDocWith(absent, Doc.text("replacement"), closeFailureOps)
            .attempt
          _ = assert(
            failedAbsentClose.swap.toOption
              .exists(_.getMessage == "staged writer close failed"),
            failedAbsentClose
          )
          absentAfterCloseFailure <- fs.exists(absent)
          _ = assert(!absentAfterCloseFailure)
          _ <- assertPreserved(before)
          replacementFailureOps = normalOps.copy(
            replace = (_, _) => IO.raiseError(new IOException("rename failed"))
          )
          failedAbsentReplace <- Fs2PlatformIO
            .writeDocWith(
              absent,
              Doc.text("replacement"),
              replacementFailureOps
            )
            .attempt
          _ = assert(
            failedAbsentReplace.swap.toOption
              .exists(_.getMessage == "rename failed"),
            failedAbsentReplace
          )
          absentAfterReplaceFailure <- fs.exists(absent)
          _ = assert(!absentAfterReplaceFailure)
          _ <- assertPreserved(before)
          _ <- Fs2PlatformIO.writeDocAtomic(existing, Doc.text("sentinel"))
          _ <- assertPreserved(before)
          _ <- Fs2PlatformIO.writeDocAtomic(absent, Doc.text("retry succeeded"))
          afterRetry <- Fs2PlatformIO.readUtf8(absent)
          _ = assertEquals(afterRetry, "retry succeeded")
          paths <- fs.walk(dir).compile.toList
          _ = assertEquals(paths.toSet, Set(dir, existing, absent))
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "atomic file sets roll back every install position across output orders"
  ) {
    val fs = Files.forIO
    val normalOps = Fs2PlatformIO.documentWriteOps
    fs.tempDirectory
      .use { dir =>
        val installationFailures = List(1, 2, 3).traverse_ { failureAt =>
          val existing = dir / s"existing-$failureAt"
          val absent = List(
            dir / s"first-$failureAt",
            dir / s"second-$failureAt",
            dir / s"third-$failureAt"
          )
          val files = (existing -> Bytes.fromUTF8String("same")) ::
            absent.zipWithIndex.map { case (path, index) =>
              path -> Bytes.fromUTF8String(s"new-$index")
            }
          val ordered = if (failureAt % 2 == 0) files.reverse else files
          for {
            _ <- Fs2PlatformIO.writeBytes(
              existing,
              Bytes.fromUTF8String("same")
            )
            existingBefore <- IO
              .fromPromise(IO(DocumentStat(existing.toString)))
              .map(s => (s.mode, s.uid, s.gid, s.ino))
            installs <- Ref.of[IO, Int](0)
            ops = normalOps.copy(
              replace = (staged, destination) =>
                installs.updateAndGet(_ + 1).flatMap {
                  case n if n == failureAt =>
                    IO.raiseError(new IOException(s"failed install $failureAt"))
                  case _ => normalOps.replace(staged, destination)
                }
            )
            failed <- Output
              .AtomicFileSet(ordered)
              .report(
                Fs2PlatformIO.withDocumentWriteOps(ops)
              )
              .attempt
            _ = assert(
              failed.swap.toOption
                .exists(_.getMessage == s"failed install $failureAt"),
              failed
            )
            present <- absent.traverse(fs.exists)
            _ = assertEquals(present, List(false, false, false))
            existingContent <- Fs2PlatformIO.readBytes(existing)
            _ = assertEquals(
              existingContent.copyToArray.toList,
              "same".getBytes("UTF-8").toList
            )
            existingAfter <- IO
              .fromPromise(IO(DocumentStat(existing.toString)))
              .map(s => (s.mode, s.uid, s.gid, s.ino))
            _ = assertEquals(existingAfter, existingBefore)
            paths <- fs.walk(dir).compile.toList
            _ = assert(
              !paths.exists(_.fileName.toString.startsWith(".bosatsu-write-"))
            )
          } yield ()
        }
        val stagingFailures = List(1, 2, 3).traverse_ { failureAt =>
          val existing = dir / s"staged-existing-$failureAt"
          val absent = List(
            dir / s"staged-first-$failureAt",
            dir / s"staged-second-$failureAt",
            dir / s"staged-third-$failureAt"
          )
          val files = (existing -> Bytes.fromUTF8String("same")) ::
            absent.zipWithIndex.map { case (path, index) =>
              path -> Bytes.fromUTF8String(s"new-$index")
            }
          for {
            _ <- Fs2PlatformIO.writeBytes(
              existing,
              Bytes.fromUTF8String("same")
            )
            writes <- Ref.of[IO, Int](0)
            ops = normalOps.copy(
              writeStaged = (staged, bytes) =>
                writes.updateAndGet(_ + 1).flatMap {
                  case n if n == failureAt =>
                    normalOps.writeStaged(staged, bytes) *>
                      IO.raiseError(new IOException(s"failed stage $failureAt"))
                  case _ => normalOps.writeStaged(staged, bytes)
                }
            )
            failed <- Output
              .AtomicFileSet(files)
              .report(
                Fs2PlatformIO.withDocumentWriteOps(ops)
              )
              .attempt
            _ = assert(
              failed.swap.toOption
                .exists(_.getMessage == s"failed stage $failureAt"),
              failed
            )
            present <- absent.traverse(fs.exists)
            _ = assertEquals(present, List(false, false, false))
            paths <- fs.walk(dir).compile.toList
            _ = assert(
              !paths.exists(_.fileName.toString.startsWith(".bosatsu-write-"))
            )
          } yield ()
        }
        installationFailures *> stagingFailures
      }
      .unsafeToFuture()
  }

  test("atomic file set cancellation is deferred through commit and rollback") {
    val fs = Files.forIO
    val normalOps = Fs2PlatformIO.documentWriteOps
    val sameBytes = "same".getBytes("UTF-8")
    val newBytes = List("first", "second", "third").map(_.getBytes("UTF-8"))

    def stat(path: Path): IO[(Int, Int, Int, Double)] =
      IO.fromPromise(IO(DocumentStat(path.toString)))
        .map(s => (s.mode, s.uid, s.gid, s.ino))

    def setup(dir: Path, name: String, reverse: Boolean) = {
      val caseDir = dir / name
      val existing = caseDir / "existing"
      val absent =
        List(caseDir / "first", caseDir / "second", caseDir / "third")
      val outputs = (existing -> Bytes.copyFromArray(sameBytes)) ::
        absent.zip(newBytes).map { case (path, bytes) =>
          path -> Bytes.copyFromArray(bytes)
        }
      val ordered = if (reverse) outputs.reverse else outputs
      for {
        _ <- fs.createDirectories(caseDir)
        _ <- Fs2PlatformIO.writeBytes(existing, Bytes.copyFromArray(sameBytes))
        _ <- IO.fromPromise(IO(DocumentChmod(existing.toString, 0x180)))
        existingBefore <- stat(existing)
      } yield (caseDir, existing, absent, ordered, existingBefore)
    }

    def assertNoStaging(caseDir: Path): IO[Unit] =
      fs.walk(caseDir).compile.toList.map { paths =>
        assert(
          !paths.exists(_.fileName.toString.startsWith(".bosatsu-write-")),
          paths
        )
      }

    def assertCanceled[A](
        label: String,
        outcome: Outcome[IO, Throwable, A]
    ): Unit =
      assert(
        outcome match {
          case Outcome.Canceled() => true
          case _                  => false
        },
        s"$label: $outcome"
      )

    def cancelAndRelease[A](
        fiber: Fiber[IO, Throwable, A],
        release: Deferred[IO, Unit]
    ): IO[Unit] =
      for {
        releaser <- (IO.sleep(10.millis) *> release.complete(())).start
        // Fiber.cancel sends the request before it waits for termination. The
        // independent releaser lets the masked commit finish without waiting on it.
        _ <- fiber.cancel
        _ <- releaser.joinWithNever
      } yield ()

    fs.tempDirectory
      .use { dir =>
        val canceledDuringStage = for {
          (_, _, absent, outputs, _) <- setup(
            dir,
            "stage-cancel",
            reverse = false
          )
          entered <- Deferred[IO, Unit]
          blocked <- Deferred[IO, Unit]
          ops = normalOps.copy(
            writeStaged = (staged, bytes) =>
              entered.complete(()) *> blocked.get *>
                normalOps.writeStaged(staged, bytes)
          )
          fiber <- Output
            .AtomicFileSet(outputs)
            .report(
              Fs2PlatformIO.withDocumentWriteOps(ops)
            )
            .start
          _ <- entered.get
          _ <- fiber.cancel
          outcome <- fiber.join
          _ = assertCanceled("staging", outcome)
          present <- absent.traverse(fs.exists)
          _ = assertEquals(present, List(false, false, false))
          _ <- assertNoStaging(dir / "stage-cancel")
          retried <- Output.AtomicFileSet(outputs).report(Fs2PlatformIO)
          _ = assertEquals(retried, ExitCode.Success)
        } yield ()

        val canceledAfterRename = List(1, 2, 3).traverse_ { installPosition =>
          for {
            (caseDir, existing, absent, outputs, existingBefore) <- setup(
              dir,
              s"after-rename-$installPosition",
              reverse = installPosition % 2 == 0
            )
            renamed <- Deferred[IO, Unit]
            release <- Deferred[IO, Unit]
            installs <- Ref.of[IO, Int](0)
            ops = normalOps.copy(
              replace = (staged, destination) =>
                normalOps.replace(staged, destination).flatMap { installed =>
                  installs.updateAndGet(_ + 1).flatMap {
                    case n if n == installPosition =>
                      renamed.complete(()) *> release.get.as(installed)
                    case _ => IO.pure(installed)
                  }
                }
            )
            fiber <- Output
              .AtomicFileSet(outputs)
              .report(
                Fs2PlatformIO.withDocumentWriteOps(ops)
              )
              .start
            _ <- renamed.get
            // Cancel after the real rename while replace is still held, then release
            // it from an independent fiber rather than waiting for cancellation.
            _ <- cancelAndRelease(fiber, release)
            outcome <- fiber.join
            _ = assertCanceled(s"install $installPosition", outcome)
            contents <- absent.traverse(Fs2PlatformIO.readBytes)
            _ = assertEquals(
              contents.map(_.copyToArray.toList),
              newBytes.map(_.toList)
            )
            existingContent <- Fs2PlatformIO.readBytes(existing)
            _ = assertEquals(
              existingContent.copyToArray.toList,
              sameBytes.toList
            )
            existingAfter <- stat(existing)
            _ = assertEquals(existingAfter, existingBefore)
            _ <- assertNoStaging(caseDir)
            retried <- Output.AtomicFileSet(outputs).report(Fs2PlatformIO)
            _ = assertEquals(retried, ExitCode.Success)
          } yield ()
        }

        val canceledBeforeLaterInstallFailure = for {
          (caseDir, existing, absent, outputs, existingBefore) <- setup(
            dir,
            "cancel-later-error",
            reverse = true
          )
          entered <- Deferred[IO, Unit]
          release <- Deferred[IO, Unit]
          installs <- Ref.of[IO, Int](0)
          ops = normalOps.copy(
            replace = (staged, destination) =>
              installs.updateAndGet(_ + 1).flatMap {
                case 1 => normalOps.replace(staged, destination)
                case 2 =>
                  entered.complete(()) *> release.get *>
                    IO.raiseError(new IOException("later installation failed"))
                case n =>
                  IO.raiseError(new IOException(s"unexpected installation $n"))
              }
          )
          fiber <- Output
            .AtomicFileSet(outputs)
            .report(
              Fs2PlatformIO.withDocumentWriteOps(ops)
            )
            .start
          _ <- entered.get
          _ <- cancelAndRelease(fiber, release)
          outcome <- fiber.join
          present <- absent.traverse(fs.exists)
          _ = assertEquals(present, List(false, false, false))
          existingContent <- Fs2PlatformIO.readBytes(existing)
          _ = assertEquals(existingContent.copyToArray.toList, sameBytes.toList)
          existingAfter <- stat(existing)
          _ = assertEquals(existingAfter, existingBefore)
          _ <- assertNoStaging(caseDir)
          retried <- Output.AtomicFileSet(outputs).report(Fs2PlatformIO)
          _ = assertEquals(retried, ExitCode.Success)
          _ = assertCanceled("later installation error", outcome)
        } yield ()

        canceledDuringStage *> canceledAfterRename *> canceledBeforeLaterInstallFailure
      }
      .unsafeToFuture()
  }

  test(
    "verify-toolchain runs portably and preserves a stamp after validation failure"
  ) {
    val fs = Files.forIO
    val module = new MainModule(Fs2PlatformIO)
    def run(args: String*): IO[ExitCode] =
      IO.fromEither(
        module
          .run("tool" :: args.toList)
          .leftMap(h => new IllegalArgumentException(h.toString))
      ).flatten
        .flatMap(_.report(Fs2PlatformIO))
    fs.tempDirectory
      .use { dir =>
        val manifest = dir / "manifest.json"
        val compiler = dir / "compiler.jar"
        val stamp = dir / "stamp"
        val compilerBytes = "node candidate jar".getBytes("UTF-8")
        def sha(bytes: Array[Byte]): String =
          Algo.hashBytes[Algo.Sha256](bytes).hex
        val emptyHash = sha(Array.emptyByteArray)
        val manifestBytes =
          s"""{
           |"schema_version":1,
           |"compiler":{"uri":"unused","sha256":"${sha(compilerBytes)}"},
           |"core":{"library_name":"bosatsu","version":"1.2.3","uri":"unused","sha256":"$emptyHash"},
           |"c_runtime":{"uri":"unused","sha256":"$emptyHash"}
           |}""".stripMargin.getBytes("UTF-8")
        def verify: IO[ExitCode] = run(
          "verify-toolchain",
          "--manifest",
          manifest.toString,
          "--compiler-jar",
          compiler.toString,
          "--out",
          stamp.toString
        )
        for {
          _ <- Fs2PlatformIO.writeBytes(
            manifest,
            Bytes.copyFromArray(manifestBytes)
          )
          _ <- Fs2PlatformIO.writeBytes(
            compiler,
            Bytes.copyFromArray(compilerBytes)
          )
          valid <- verify.attempt
          _ = assertEquals(valid.toOption, Some(ExitCode.Success))
          stampContent <- Fs2PlatformIO.readUtf8(stamp)
          _ = assertEquals(stampContent, "ok")
          again <- verify
          _ = assertEquals(again, ExitCode.Success)
          _ <- Fs2PlatformIO.writeDoc(stamp, Doc.text("sentinel"))
          blocked <- verify.attempt
          _ = assert(
            blocked.swap.toOption.exists(
              _.getMessage.contains("cannot preserve output access controls")
            ),
            blocked
          )
          afterBlocked <- Fs2PlatformIO.readUtf8(stamp)
          _ = assertEquals(afterBlocked, "sentinel")
          paths <- fs.walk(dir).compile.toList
          _ = assertEquals(paths.toSet, Set(dir, manifest, compiler, stamp))
          _ <- Fs2PlatformIO.writeBytes(
            compiler,
            Bytes.fromUTF8String("altered candidate")
          )
          invalid <- verify.attempt
          _ = assert(
            invalid.swap.toOption
              .exists(_.getMessage.contains("compiler jar SHA-256 mismatch")),
            invalid
          )
          previous <- Fs2PlatformIO.readUtf8(stamp)
          _ = assertEquals(previous, "sentinel")
        } yield ()
      }
      .unsafeToFuture()
  }

  test("verify-toolchain rejects stamp aliases for every requested component") {
    val fs = Files.forIO
    val module = new MainModule(Fs2PlatformIO)
    def run(args: List[String]): IO[ExitCode] =
      IO.fromEither(
        module
          .run("tool" :: args)
          .leftMap(h => new IllegalArgumentException(h.toString))
      ).flatten
        .flatMap(_.report(Fs2PlatformIO))
    fs.tempDirectory
      .use { dir =>
        val manifest = dir / "manifest.json"
        val compiler = dir / "compiler.jar"
        val firstSource = dir / "One.bosatsu"
        val secondSource = dir / "Two.bosatsu"
        val core = dir / "core.lib"
        val runtime = dir / "runtime.tar.gz"
        val compilerBytes = "node candidate jar".getBytes("UTF-8")
        val firstBytes = "package Example/One\n\nvalue = 1\n".getBytes("UTF-8")
        val secondBytes = "package Example/Two\n\nvalue = 2\n".getBytes("UTF-8")
        val coreBytes = proto
          .Library(
            name = "bosatsu",
            repoUri = "unused",
            descriptor = Some(
              proto.LibDescriptor(
                version =
                  Some(Version.parser.parseAll("1.2.3").toOption.get.toProto)
              )
            )
          )
          .toByteArray
        val runtimeBytes = "node runtime archive".getBytes("UTF-8")
        def sha(bytes: Array[Byte]): String =
          Algo.hashBytes[Algo.Sha256](bytes).hex
        def manifestBytes(coreBytes: Array[Byte]): Array[Byte] = {
          val sourcePins =
            s"\"Example/One\":\"${sha(firstBytes)}\",\"Example/Two\":\"${sha(secondBytes)}\""
          s"""{
           |"schema_version":1,
           |"compiler":{"uri":"unused","sha256":"${sha(compilerBytes)}"},
           |"core":{"library_name":"bosatsu","version":"1.2.3","uri":"unused","sha256":"${sha(
              coreBytes
            )}"},
           |"c_runtime":{"uri":"unused","sha256":"${sha(runtimeBytes)}"},
           |"core_sources":{$sourcePins}
           |}""".stripMargin.getBytes("UTF-8")
        }
        def verifyArgs(
            out: Path,
            binaryCore: Option[Path] = None,
            sources: List[Path] = Nil,
            archive: Option[Path] = None
        ): List[String] =
          List(
            "verify-toolchain",
            "--manifest",
            manifest.toString,
            "--compiler-jar",
            compiler.toString,
            "--out",
            out.toString
          ) ++ binaryCore.toList
            .flatMap(path => List("--core-library", path.toString)) ++
            sources.flatMap(path => List("--core-source", path.toString)) ++
            archive.toList
              .flatMap(path => List("--runtime-archive", path.toString))
        def rejectedAlias(
            out: Path,
            requested: List[Path],
            command: List[String]
        ): IO[Unit] = {
          val paths = (requested :+ out).distinct
          for {
            before <- paths
              .traverse(path =>
                Fs2PlatformIO
                  .readBytes(path)
                  .map(path.toString -> _.copyToArray.toList)
              )
              .map(_.toMap)
            result <- run(command).attempt
            _ = assert(
              result.swap.toOption
                .exists(_.getMessage.contains("refers to requested input")),
              result
            )
            after <- paths
              .traverse(path =>
                Fs2PlatformIO
                  .readBytes(path)
                  .map(path.toString -> _.copyToArray.toList)
              )
              .map(_.toMap)
            _ = assertEquals(after, before)
          } yield ()
        }
        val requestedSources = List(firstSource, secondSource)
        val sourceAndRuntimeInputs =
          List(manifest, compiler, firstSource, secondSource, runtime)
        for {
          _ <- Fs2PlatformIO.writeBytes(
            manifest,
            Bytes.copyFromArray(manifestBytes(coreBytes))
          )
          _ <- Fs2PlatformIO.writeBytes(
            compiler,
            Bytes.copyFromArray(compilerBytes)
          )
          _ <- Fs2PlatformIO.writeBytes(
            firstSource,
            Bytes.copyFromArray(firstBytes)
          )
          _ <- Fs2PlatformIO.writeBytes(
            secondSource,
            Bytes.copyFromArray(secondBytes)
          )
          _ <- Fs2PlatformIO.writeBytes(
            runtime,
            Bytes.copyFromArray(runtimeBytes)
          )
          _ <- sourceAndRuntimeInputs.traverse_(path =>
            rejectedAlias(
              path,
              sourceAndRuntimeInputs,
              verifyArgs(
                path,
                sources = requestedSources,
                archive = Some(runtime)
              )
            )
          )
          link = dir / "compiler-link.jar"
          _ <- fs.createSymbolicLink(link, compiler)
          _ <- rejectedAlias(
            link,
            sourceAndRuntimeInputs,
            verifyArgs(
              link,
              sources = requestedSources,
              archive = Some(runtime)
            )
          )
          _ <- Fs2PlatformIO.writeBytes(core, Bytes.copyFromArray(coreBytes))
          _ <- Fs2PlatformIO.writeBytes(
            manifest,
            Bytes.copyFromArray(manifestBytes(coreBytes))
          )
          _ <- rejectedAlias(
            core,
            List(manifest, compiler, core),
            verifyArgs(core, binaryCore = Some(core))
          )
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "inspect-library authenticates descriptors without opening children on Scala.js"
  ) {
    val fs = Files.forIO
    val module = new MainModule(Fs2PlatformIO)
    val version = Version.parser.parseAll("1.2.3").toOption.get
    val missingChildHash = "blake3:" + ("a" * 64)
    val libraryBytes = proto
      .Library(
        name = "root",
        repoUri = "unused",
        descriptor = Some(proto.LibDescriptor(version = Some(version.toProto))),
        publicDependencies = List(
          proto.LibDependency(
            name = "missing_child",
            desc = Some(
              proto.LibDescriptor(
                version = Some(version.toProto),
                hashes = List(missingChildHash),
                uris = List("https://unused.invalid/missing-child")
              )
            )
          )
        )
      )
      .toByteArray
    val libraryHash = Algo.hashBytes[Algo.Blake3](libraryBytes).hex
    val librarySha = Algo.hashBytes[Algo.Sha256](libraryBytes).hex
    def run(args: List[String]): IO[ExitCode] =
      IO.fromEither(
        module
          .run("tool" :: args)
          .leftMap(h => new IllegalArgumentException(h.toString))
      ).flatten
        .flatMap(_.report(Fs2PlatformIO))

    fs.tempDirectory
      .use { dir =>
        val input = dir / "root.lib"
        val context = dir / "context.json"
        val descriptors = dir / "descriptors.json"
        val signature = dir / "signature.bundle"
        val pinned = List(
          "inspect-library",
          "--input",
          input.toString,
          "--expected-name",
          "root",
          "--expected-version",
          version.render,
          "--expected-hash",
          s"blake3:$libraryHash",
          "--expected-hash",
          s"sha256:$librarySha"
        )
        val descriptorArgs = pinned ::: List(
          "--descriptors-only",
          "--descriptor-out",
          descriptors.toString
        )
        val fullArgs = pinned ::: List(
          "--dependency-context",
          context.toString,
          "--sig-out",
          signature.toString,
          "--descriptor-out",
          descriptors.toString
        )
        for {
          _ <- Fs2PlatformIO.writeBytes(
            input,
            Bytes.copyFromArray(libraryBytes)
          )
          _ <- Fs2PlatformIO.writeDoc(
            context,
            Doc.text("{\"schema_version\":1,\"libraries\":[]}")
          )
          inspected <- run(descriptorArgs).attempt
          _ = assertEquals(inspected.toOption, Some(ExitCode.Success))
          descriptorJson <- Fs2PlatformIO.readUtf8(descriptors)
          _ = assert(descriptorJson.contains("missing_child"), descriptorJson)
          fullFailure <- run(fullArgs).attempt
          _ = assert(
            fullFailure.swap.toOption
              .exists(_.getMessage.contains("missing declared file")),
            fullFailure
          )
          after <- Fs2PlatformIO.readUtf8(descriptors)
          _ = assertEquals(after, descriptorJson)
          signatureExists <- fs.exists(signature)
          _ = assert(!signatureExists)
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "inspect-library publishes the complete output set and rolls back a later install failure"
  ) {
    val fs = Files.forIO
    val fixtureNames = List(
      "parser-v1.0.0.bosatsu_lib",
      "common-v1.0.0.bosatsu_lib",
      "legacy-v1.0.0.bosatsu_lib",
      "public_child-v1.0.0.bosatsu_lib",
      "private_child-v1.0.0.bosatsu_lib",
      "shared-v1.0.0.bosatsu_lib",
      "shared-v2.0.0.bosatsu_lib",
      "left-v1.0.0.bosatsu_lib",
      "right-v1.0.0.bosatsu_lib"
    )
    val fixturePrefix = "test_workspace/inspect_library/"
    val sourceContext = Path(fixturePrefix + "parser-context.json")

    def report(
        platform: PlatformIO[IO, Path],
        args: List[String]
    ): IO[ExitCode] =
      IO.fromEither(
        new MainModule(platform)
          .run("tool" :: args)
          .leftMap(h => new IllegalArgumentException(h.toString))
      ).flatten
        .flatMap(_.report(platform))

    def pinned(input: Path, context: Path, bytes: Array[Byte]): List[String] = {
      val version = "1.0.0"
      List(
        "inspect-library",
        "--input",
        input.toString,
        "--expected-name",
        "parser",
        "--expected-version",
        version,
        "--expected-hash",
        s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
        "--expected-hash",
        s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}",
        "--dependency-context",
        context.toString
      )
    }

    def withOutputs(
        command: List[String],
        outputs: List[(String, Path)]
    ): List[String] =
      command ::: outputs.flatMap { case (option, path) =>
        List(option, path.toString)
      }

    def stat(path: Path): IO[(Int, Int, Int, Double)] =
      IO.fromPromise(IO(DocumentStat(path.toString)))
        .map(s => (s.mode, s.uid, s.gid, s.ino))

    fs.tempDirectory
      .use { dir =>
        val fixtureDir = dir / "fixtures"
        val root = fixtureDir / fixtureNames.head
        val context = dir / "parser-context.json"
        val signature = dir / "parser.sig"
        val exposures = dir / "exposures.json"
        val membership = dir / "membership.json"
        val implementation = dir / "implementation.json"
        val descriptor = dir / "descriptor.json"
        val baselineOutputs = List(
          signature,
          exposures,
          membership,
          implementation,
          descriptor
        )
        val fullOptions = List(
          "--sig-out" -> signature,
          "--exposures-out" -> exposures,
          "--membership-out" -> membership,
          "--implementation-out" -> implementation,
          "--descriptor-out" -> descriptor
        )
        for {
          _ <- fs.createDirectories(fixtureDir)
          _ <- fixtureNames.traverse_ { name =>
            Fs2PlatformIO.readBytes(Path(fixturePrefix + name)).flatMap { bytes =>
              Fs2PlatformIO.writeBytes(fixtureDir / name, bytes)
            }
          }
          contextText <- Fs2PlatformIO.readUtf8(sourceContext)
          contextBytes = contextText.replace(
            fixturePrefix,
            s"${fixtureDir.toString}/"
          )
          _ <- Fs2PlatformIO.writeDoc(context, Doc.text(contextBytes))
          originalRoot <- Fs2PlatformIO.readBytes(root).map(_.copyToArray)
          fullCommand = withOutputs(
            pinned(root, context, originalRoot),
            fullOptions
          )
          first <- report(Fs2PlatformIO, fullCommand)
          _ = assertEquals(first, ExitCode.Success)
          originalOutputs <- baselineOutputs.traverse(path =>
            Fs2PlatformIO.readBytes(path).map(_.copyToArray.toList)
          )
          originalSignatureStat <- stat(signature)

          normalOps = Fs2PlatformIO.documentWriteOps
          installs <- Ref.of[IO, Int](0)
          faultOps = normalOps.copy(
            replace = (staged, destination) =>
              installs.updateAndGet(_ + 1).flatMap {
                case 2 =>
                  IO.raiseError(
                    new IOException("injected later install failure")
                  )
                case _ => normalOps.replace(staged, destination)
              }
          )
          retryExposures = dir / "retry-exposures.json"
          retryMembership = dir / "retry-membership.json"
          rollbackCommand = withOutputs(
            pinned(root, context, originalRoot),
            List(
              "--sig-out" -> signature,
              "--exposures-out" -> retryExposures,
              "--membership-out" -> retryMembership
            )
          )
          failedInstall <- report(
            Fs2PlatformIO.withDocumentWriteOps(faultOps),
            rollbackCommand
          ).attempt
          _ = assert(
            failedInstall.swap.toOption
              .exists(_.getMessage.contains("injected later install failure")),
            failedInstall
          )
          afterFailedInstall <- baselineOutputs.traverse(path =>
            Fs2PlatformIO.readBytes(path).map(_.copyToArray.toList)
          )
          _ = assertEquals(afterFailedInstall, originalOutputs)
          signatureStatAfterFailure <- stat(signature)
          _ = assertEquals(signatureStatAfterFailure, originalSignatureStat)
          retryExposureExists <- fs.exists(retryExposures)
          retryMembershipExists <- fs.exists(retryMembership)
          _ = assert(!retryExposureExists && !retryMembershipExists)
          pathsAfterFailure <- fs.walk(dir).compile.toList
          _ = assert(
            !pathsAfterFailure.exists(
              _.fileName.toString.startsWith(".bosatsu-write-")
            )
          )
          retried <- report(Fs2PlatformIO, rollbackCommand)
          _ = assertEquals(retried, ExitCode.Success)
          signatureStatAfterRetry <- stat(signature)
          _ = assertEquals(signatureStatAfterRetry, originalSignatureStat)
          retryExposure <- Fs2PlatformIO.readUtf8(retryExposures)
          retryMember <- Fs2PlatformIO.readUtf8(retryMembership)
          _ = assert(retryExposure.contains("witness_path"), retryExposure)
          _ = assert(retryMember.contains("Parser"), retryMember)

          library = proto.Library.parseFrom(originalRoot)
          packageIndex = library.internalPackages.indexWhere(_.exports.nonEmpty)
          _ = assert(packageIndex >= 0, "fixture has no exported package")
          packageProto = library.internalPackages(packageIndex)
          packageName = packageProto.strings(packageProto.packageName - 1)
          interfaceIndex = library.exportedIfaces.indexWhere(interface =>
            interface.strings(interface.packageName - 1) == packageName
          )
          _ = assert(
            interfaceIndex >= 0,
            s"fixture has no exported interface for $packageName"
          )
          changedRoot = library
            .copy(
              internalPackages = library.internalPackages.updated(
                packageIndex,
                packageProto.copy(exports = packageProto.exports.dropRight(1))
              ),
              exportedIfaces = library.exportedIfaces.updated(
                interfaceIndex,
                library
                  .exportedIfaces(interfaceIndex)
                  .copy(
                    exports = library
                      .exportedIfaces(interfaceIndex)
                      .exports
                      .dropRight(1)
                  )
              )
            )
            .toByteArray
          _ <- Fs2PlatformIO.writeBytes(root, Bytes.copyFromArray(changedRoot))
          changedSignature = dir / "changed.sig"
          changedSigResult <- report(
            Fs2PlatformIO,
            withOutputs(
              pinned(root, context, changedRoot),
              List("--sig-out" -> changedSignature)
            )
          )
          _ = assertEquals(changedSigResult, ExitCode.Success)
          changedSignatureBytes <- Fs2PlatformIO.readBytes(changedSignature)
          baselineSignature <- Fs2PlatformIO
            .readBytes(signature)
            .map(_.copyToArray.toList)
          _ = assertNotEquals(
            changedSignatureBytes.copyToArray.toList,
            baselineSignature
          )
          beforeChangedPublication <- baselineOutputs.traverse(path =>
            Fs2PlatformIO.readBytes(path).map(_.copyToArray.toList)
          )
          beforeChangedStats <- baselineOutputs.traverse(stat)
          failedChangedPublication <- report(
            Fs2PlatformIO,
            withOutputs(pinned(root, context, changedRoot), fullOptions)
          ).attempt
          _ = assert(
            failedChangedPublication.swap.toOption.exists(
              _.getMessage.contains("cannot preserve output access controls")
            ),
            failedChangedPublication
          )
          afterChangedPublication <- baselineOutputs.traverse(path =>
            Fs2PlatformIO.readBytes(path).map(_.copyToArray.toList)
          )
          afterChangedStats <- baselineOutputs.traverse(stat)
          _ = assertEquals(afterChangedPublication, beforeChangedPublication)
          _ = assertEquals(afterChangedStats, beforeChangedStats)
          pathsAfterChangedFailure <- fs.walk(dir).compile.toList
          _ = assert(
            !pathsAfterChangedFailure.exists(
              _.fileName.toString.startsWith(".bosatsu-write-")
            )
          )
        } yield ()
      }
      .unsafeToFuture()
  }

  test(
    "emit-c resolves pending output aliases and creates the declared header directory"
  ) {
    val fs = Files.forIO
    val module = new MainModule(Fs2PlatformIO)
    def run(args: String*): IO[ExitCode] =
      IO.fromEither(
        module
          .run("tool" :: args.toList)
          .leftMap(h => new IllegalArgumentException(h.toString))
      ).flatten
        .flatMap(_.report(Fs2PlatformIO))
    fs.tempDirectory
      .use { dir =>
        val source = dir / "Native.bosatsu"
        val bundle = dir / "native.pkg"
        val manifest = dir / "runtime.json"
        val c = dir / "runner.c"
        val header = dir / "bosatsu_ext_Native.h"
        val target = dir / "pending"
        def emit(out: Path, h: Path): IO[ExitCode] = run(
          "emit-c",
          "--runtime-manifest",
          manifest.toString,
          "--test-packages",
          bundle.toString,
          "--out",
          out.toString,
          "--extern-header-out",
          h.toString
        )
        val graph = Json.JObject(
          List(
            "schema_version" -> Json.JNumberStr("1"),
            "kind" -> Json.JString("local"),
            "packages" -> Json.JArray(Vector(Json.JString(bundle.toString))),
            "externals" -> Json.JArray(
              Vector(
                Json.JObject(
                  List(
                    "package" -> Json.JString("Native"),
                    "symbols" -> Json.JArray(
                      Vector(Json.JString("native_value"))
                    )
                  )
                )
              )
            )
          )
        )
        for {
          _ <- Fs2PlatformIO.writeDoc(
            source,
            Doc.text(
              "package Native\nexternal def native_value(x: Int) -> Int\n" +
                "checks = Assertion(native_value(1) matches 1, \"ok\")\n"
            )
          )
          _ <- run(
            "compile-packages",
            "--src",
            source.toString,
            "--packages-out",
            bundle.toString,
            "--sig-out",
            (dir / "native.sig").toString
          )
          _ <- Fs2PlatformIO.writeDoc(manifest, graph.toDoc)
          _ <- fs.createSymbolicLink(c, target)
          _ <- fs.createSymbolicLink(header, target)
          bad <- emit(c, header).attempt
          _ = assert(bad.swap.exists(_.getMessage.contains("same file")), bad)
          created <- fs.exists(target)
          _ = assert(!created)
          caseDir = dir / "new"
          caseHeader = caseDir / "bosatsu_ext_Native.h"
          upper = caseDir / "BOSATSU_EXT_NATIVE.H"
          insensitive <- fs.exists(dir / "NATIVE.PKG")
          collision <- emit(upper, caseHeader).attempt
          _ =
            if (insensitive) assert(collision.isLeft, collision)
            else assertEquals(collision.toOption, Some(ExitCode.Success))
          present <- fs.exists(caseHeader)
          _ = assertEquals(present, !insensitive)
          nested = dir / "inc" / "bosatsu_ext_Native.h"
          good <- emit(dir / "good.c", nested)
          _ = assertEquals(good, ExitCode.Success)
          content <- Fs2PlatformIO.readUtf8(nested)
          _ = assert(
            content.contains("bsts_glob_Native_l_native__value("),
            content
          )
        } yield ()
      }
      .unsafeToFuture()
  }

  test("relativize handles src and ./src under an absolute root") {
    val root = Path(js.Dynamic.global.process.cwd().asInstanceOf[String])
    val srcAbs = Fs2PlatformIO.resolve(root, Path("src"))
    val srcDotAbs = Fs2PlatformIO.resolve(root, Path("./src"))

    val relSrc = Fs2PlatformIO.relativize(root, srcAbs)
    assert(relSrc.nonEmpty)
    assertEquals(Fs2PlatformIO.resolve(root, relSrc.get), srcAbs)

    val relDotSrc = Fs2PlatformIO.relativize(root, srcDotAbs)
    assert(relDotSrc.nonEmpty)
    assertEquals(Fs2PlatformIO.resolve(root, relDotSrc.get), srcDotAbs)
  }
}
