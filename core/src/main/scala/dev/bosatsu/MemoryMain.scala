package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.{Applicative, Hash, MonadError}
import cats.data.{Chain, StateT, Validated}
import com.monovore.decline.Argument
import dev.bosatsu.{Bytes => ImmutableBytes}
import java.nio.charset.StandardCharsets
import scala.collection.immutable.SortedMap
import scala.util.Try
import dev.bosatsu.graph.CanPromise
import dev.bosatsu.tool.Output
import dev.bosatsu.hashing.{Algo, Hashed, HashValue}
import org.typelevel.paiges.Doc

import cats.syntax.all._
import cats.data.ValidatedNel

class MemoryMain[G[_]](
    platform: PlatformIO[MemoryMain.StateF[G], Chain[String]]
) extends MainModule[MemoryMain.StateF[G], Chain[String]](platform) {

  def runWith(
      files: Iterable[(Chain[String], String)],
      packages: Iterable[(Chain[String], List[Package.Compiled])],
      interfaces: Iterable[(Chain[String], List[Package.Interface])]
  )(
      cmd: List[String]
  )(implicit G: MonadError[G, Throwable]): G[Output[Chain[String]]] =
    MemoryMain.State
      .from(files, packages, interfaces)
      .flatMap(runIn(_)(cmd))
      .map(_._2)

  /** Run a command in a file system that outlives it. The state that comes back
    * holds what the command wrote, such as the libraries it downloaded and its
    * compile cache, so a later command can start from it. The output is not
    * reported: what reporting would write is not in that state.
    */
  def runIn(state: MemoryMain.State)(
      cmd: List[String]
  )(implicit
      G: MonadError[G, Throwable]
  ): G[(MemoryMain.State, Output[Chain[String]])] =
    run(cmd) match {
      case Right(io) => io.run(state)
      case Left(msg) =>
        G.raiseError[(MemoryMain.State, Output[Chain[String]])](
          new Exception(s"got the help message for: $cmd: $msg")
        )
    }
}

object MemoryMain {
  type StateF[G[_]] = [A] =>> StateT[G, State, A]

  /** A URI with this prefix names a file of the memory state, by its path, that
    * stands for a remote artifact: `fetchHash` downloads from it. Any other URI
    * goes to the platform's [[Remote]].
    */
  val memoryUriPrefix: String = "memory:"

  /** What a memory platform asks for the bytes at a URI that does not name a
    * file of its own state. A page that runs commands in an effect that can
    * wait, which `Either` cannot, would put the browser's network here.
    */
  type Remote[G[_]] =
    String => G[Either[PlatformIO.FetchFailure, ImmutableBytes]]

  /** There is no network: a URI fails or answers by the words in it, which is
    * how a test asks for a failure. One with `hash-mismatch` serves no bytes at
    * all, which match no expected hash.
    */
  def simulatedRemote[G[_]](implicit G: Applicative[G]): Remote[G] =
    uri =>
      G.pure(
        if (uri.contains("hash-mismatch")) Right(ImmutableBytes.empty)
        else if (uri.contains("404"))
          Left(PlatformIO.FetchFailure.HttpStatus(uri, "404 Not Found"))
        else if (uri.contains("network"))
          Left(PlatformIO.FetchFailure.Network(uri, "connection reset by peer"))
        else
          Left(
            PlatformIO.FetchFailure
              .Network(uri, s"fetching $uri is not implemented yet.")
          )
      )

  sealed abstract class FileContent
  object FileContent {
    case class Str(str: String) extends FileContent
    case class Bytes(bytes: ImmutableBytes) extends FileContent {
      // Compare contents: synthesized equality would compare Bytes by reference.
      override def equals(other: Any): Boolean =
        other match {
          case that: Bytes => bytes.sameBytes(that.bytes)
          case _           => false
        }

      override def hashCode: Int = bytes.contentHashCode
    }
    case class Packages(ps: List[Package.Compiled]) extends FileContent
    case class Interfaces(ifs: List[Package.Interface]) extends FileContent
    case class Lib(lib: Hashed[Algo.Blake3, proto.Library]) extends FileContent
  }

  case class State(
      children: SortedMap[String, Either[State, FileContent]],
      stdOut: Doc,
      stdErr: Doc
  ) {
    def get(path: Chain[String]): Option[Either[State, FileContent]] =
      path.uncons match {
        case None               => Some(Left(this))
        case Some((head, tail)) =>
          children.get(head).flatMap {
            case Left(s)   => s.get(tail)
            case Right(fc) =>
              if (tail.isEmpty) Some(Right(fc))
              else None
          }
      }

    def withDir(path: Chain[String]): Option[State] =
      path.uncons match {
        case None         => Some(this)
        case Some((h, t)) =>
          children.get(h) match {
            case Some(Right(_)) =>
              // this is a file
              None
            case Some(Left(s)) =>
              s.withDir(t).map { s1 =>
                copy(children = children.updated(h, Left(s1)))
              }
            case None =>
              State.empty.withDir(t).map { s1 =>
                copy(children = children.updated(h, Left(s1)))
              }
          }
      }

    def withFile(path: Chain[String], fc: FileContent): Option[State] =
      path.uncons.flatMap { case (h, t) =>
        if (t.isEmpty) {
          children.get(h) match {
            case Some(Right(_)) | None =>
              // a file, or no file
              Some(copy(children = children.updated(h, Right(fc))))
            case Some(Left(_)) =>
              // already a directory here
              None
          }
        } else
          children.get(h) match {
            // we need to find a directory
            case Some(Right(_)) =>
              // this is a file
              None
            case Some(Left(s)) =>
              s.withFile(t, fc).map { s1 =>
                copy(children = children.updated(h, Left(s1)))
              }
            case None =>
              State.empty.withFile(t, fc).map { s1 =>
                copy(children = children.updated(h, Left(s1)))
              }
          }
      }

    def remove(path: Chain[String]): State =
      path.uncons match {
        case None         => this
        case Some((h, t)) =>
          children.get(h) match {
            case None           => this
            case Some(Right(_)) =>
              if (t.isEmpty) copy(children = children - h) else this
            case Some(Left(s)) =>
              if (t.isEmpty) copy(children = children - h)
              else {
                val s1 = s.remove(t)
                val nextChildren =
                  if (s1.children.isEmpty) children - h
                  else children.updated(h, Left(s1))
                copy(children = nextChildren)
              }
          }
      }
  }

  object State {
    val empty: State = State(SortedMap.empty, Doc.empty, Doc.empty)

    def from[G[_]](
        files: Iterable[(Chain[String], String)],
        packages: Iterable[(Chain[String], List[Package.Compiled])],
        interfaces: Iterable[(Chain[String], List[Package.Interface])]
    )(implicit G: MonadError[G, Throwable]): G[State] =
      for {
        state0 <-
          files.toList.foldM(MemoryMain.State.empty) { case (st, (k, str)) =>
            st.withFile(k, MemoryMain.FileContent.Str(str)) match {
              case Some(s1) => G.pure(s1)
              case None     =>
                G.raiseError[MemoryMain.State](
                  new Exception(s"couldn't add file: $k to state = $st")
                )
            }
          }
        state1 <- packages.toList.foldM(state0) { case (st, (k, packs)) =>
          st.withFile(k, MemoryMain.FileContent.Packages(packs)) match {
            case Some(s1) => G.pure(s1)
            case None     =>
              G.raiseError[MemoryMain.State](
                new Exception(s"couldn't add file: $k to state = $st")
              )
          }
        }
        state2 <- interfaces.toList.foldM(state1) { case (st, (k, ifs)) =>
          st.withFile(k, MemoryMain.FileContent.Interfaces(ifs)) match {
            case Some(s1) => G.pure(s1)
            case None     =>
              G.raiseError[MemoryMain.State](
                new Exception(s"couldn't add file: $k to state = $st")
              )
          }
        }
      } yield state2
  }

  def apply[G[_]](implicit
      innerMonad: MonadError[G, Throwable]
  ): MemoryMain[G] =
    withBuildInfo[G](CompilerBuildInfo.constant)

  def withBuildInfo[G[_]](compilerBuildInfo: CompilerBuildInfo)(implicit
      innerMonad: MonadError[G, Throwable]
  ): MemoryMain[G] =
    withRemote[G](compilerBuildInfo, simulatedRemote[G])

  def withRemote[G[_]](
      compilerBuildInfo: CompilerBuildInfo,
      remote: Remote[G]
  )(implicit
      innerMonad: MonadError[G, Throwable]
  ): MemoryMain[G] =
    new MemoryMain(memoryPlatformIOWithRemote[G](compilerBuildInfo, remote))

  def memoryPlatformIO[G[_]](implicit
      innerMonad: MonadError[G, Throwable]
  ): PlatformIO[StateF[G], Chain[String]] =
    memoryPlatformIOWith[G](CompilerBuildInfo.constant)

  def memoryPlatformIOWith[G[_]](compilerBuildInfo: CompilerBuildInfo)(implicit
      innerMonad: MonadError[G, Throwable]
  ): PlatformIO[StateF[G], Chain[String]] =
    memoryPlatformIOWithRemote[G](compilerBuildInfo, simulatedRemote[G])

  def memoryPlatformIOWithRemote[G[_]](
      compilerBuildInfo: CompilerBuildInfo,
      remote: Remote[G]
  )(implicit
      innerMonad: MonadError[G, Throwable]
  ): PlatformIO[StateF[G], Chain[String]] = {

    val catsDefaultME = implicitly[MonadError[StateF[G], Throwable]]

    new PlatformIO[StateF[G], Chain[String]] {
      type F[A] = StateT[G, State, A]
      type Path = Chain[String]
      type FileKey = Chain[String]
      val fileKeyHash: Hash[FileKey] = Hash[FileKey]
      def buildInfo: CompilerBuildInfo = compilerBuildInfo

      sealed private trait PromiseState[+A]
      private object PromiseState {
        final case class Empty[A]() extends PromiseState[A]
        final case class Pending[A](run: F[A]) extends PromiseState[A]
        final case class Done[A](result: Either[Throwable, A])
            extends PromiseState[A]
      }

      final private class PromiseBox[A] {
        private var state: PromiseState[A] = PromiseState.Empty()
        def setPending(run: F[A]): Unit =
          state = PromiseState.Pending(run)
        def setDone(next: Either[Throwable, A]): Unit =
          state = PromiseState.Done(next)
        def get: PromiseState[A] = state
      }

      def moduleIOMonad: MonadError[F, Throwable] = catsDefaultME
      val parallelF: cats.Parallel[F] = cats.Parallel.identity[F]
      val canPromiseF: CanPromise[F] = new CanPromise[F] {
        type Promise[A] = PromiseBox[A]

        private def evaluateOnRun[A](a: => A): F[A] =
          StateT { state =>
            innerMonad.fromTry(Try(a)).map(value => (state, value))
          }

        def delay[A](a: => A): F[A] = evaluateOnRun(a)

        def compute[A](a: => A): F[A] = evaluateOnRun(a)

        def unsafeNewPromise[A]: Promise[A] =
          new PromiseBox[A]

        def completeWith[A](p: Promise[A], fa: F[A]): F[Unit] =
          delay(p.setPending(fa))

        def wait[A](p: Promise[A]): F[A] =
          StateT { state =>
            p.get match {
              case PromiseState.Done(result) =>
                innerMonad.fromEither(result).map(value => (state, value))
              case PromiseState.Pending(run) =>
                innerMonad.attempt(run.run(state)).flatMap {
                  case Right((nextState, value)) =>
                    p.setDone(Right(value))
                    innerMonad.pure((nextState, value))
                  case Left(error) =>
                    p.setDone(Left(error))
                    innerMonad.raiseError[(State, A)](error)
                }
              case PromiseState.Empty() =>
                innerMonad.raiseError[(State, A)](
                  new Exception(
                    "invariant violation: waited on uninitialized promise"
                  )
                )
            }
          }
      }
      def pathOrdering = Chain.catsDataOrderForChain[String].toOrdering
      val pathArg: Argument[Path] =
        new Argument[Path] {
          def defaultMetavar: String = "path"
          def read(string: String): ValidatedNel[String, Path] =
            if (string == "") Validated.valid(Chain.empty)
            else
              Validated.valid(Chain.fromSeq(string.split("/", -1).toIndexedSeq))
        }
      def pathToString(path: Chain[String]): String = path.mkString_("/")
      def parent(p: Path): Option[Path] =
        p.toList match {
          case Nil      => None
          case _ :: Nil => None
          case items    => Some(Chain.fromSeq(items.init))
        }
      def system(command: String, args: List[String]) =
        moduleIOMonad.raiseError(
          new Exception(
            s"system not supported in memory mode: system($command, $args)"
          )
        )

      def systemStdout(command: String, args: List[String]) =
        moduleIOMonad.raiseError(
          new Exception(
            s"systemStdout not supported in memory mode: systemStdout($command, $args)"
          )
        )

      def env(name: String) =
        moduleIOMonad.pure(None)

      def hostOs =
        moduleIOMonad.pure("memory")

      def hostArch =
        moduleIOMonad.pure("memory")

      def gitShaHead = moduleIOMonad.raiseError(new Exception("no git sha"))

      def withTempPrefix[A](name: String)(fn: Path => F[A]): F[A] = {
        def candidateName(idx: Int): String =
          if (idx == 0) name else s"${name}_$idx"

        def pickCandidate(state: State, base: Path, idx: Int): Path = {
          val candidate = base :+ candidateName(idx)
          state.get(candidate) match {
            case None    => candidate
            case Some(_) => pickCandidate(state, base, idx + 1)
          }
        }

        def allocate(base: Path): F[Path] =
          StateT { state =>
            state.withDir(base) match {
              case None =>
                innerMonad.raiseError(
                  new Exception(
                    s"could not create temp base directory: ${pathToString(base)}"
                  )
                )
              case Some(withBase) =>
                val candidate = pickCandidate(withBase, base, 0)
                withBase.withDir(candidate) match {
                  case Some(s2) => innerMonad.pure((s2, candidate))
                  case None     =>
                    innerMonad.raiseError(
                      new Exception(
                        s"could not create temp directory: ${pathToString(candidate)}"
                      )
                    )
                }
            }
          }

        def cleanup(path: Path): F[Unit] =
          StateT.modify { state =>
            state.remove(path)
          }

        val baseDirF: F[Path] =
          gitTopLevel.map {
            case Some(root) => resolve(root, ".bosatsuc" :: "tmp" :: Nil)
            case None       => Chain(".bosatsuc", "tmp")
          }

        baseDirF.flatMap(allocate).flatMap { tempDir =>
          fn(tempDir).attempt.flatMap {
            case Right(a) => cleanup(tempDir).as(a)
            case Left(e)  => cleanup(tempDir) *> moduleIOMonad.raiseError(e)
          }
        }
      }

      def withEC[A](fn: Par.EC ?=> F[A]): F[A] =
        StateT { state =>
          // this is safe to use the side-effects
          // of Par here because they are local to this method
          // and can't escape or be deferred as long as F is not
          // lazy. If F is lazy, such as Eval, this will not work
          // because we need ec to be active while F is evaluated
          val es = Par.newService()
          try {
            val ec = Par.ecFromService(es)
            val fa = fn(using ec)
            fa.run(state)
          } finally {
            Par.shutdownService(es)
          }
        }

      def readUtf8(p: Path): F[String] =
        StateT
          .get[G, State]
          .flatMap { files =>
            files.get(p) match {
              case Some(Right(MemoryMain.FileContent.Str(res))) =>
                moduleIOMonad.pure(res)
              case Some(Right(MemoryMain.FileContent.Bytes(bytes))) =>
                // Lenient like the disk platforms' readUtf8, so this does not
                // use the strict Bytes.decodeUtf8: malformed input becomes U+FFFD.
                moduleIOMonad.pure(
                  new String(bytes.unsafeReadOnlyView, StandardCharsets.UTF_8)
                )
              case other =>
                moduleIOMonad.raiseError(
                  new Exception(s"expect String content, found: $other")
                )
            }
          }

      def readBytes(p: Path): F[Bytes] =
        StateT
          .get[G, State]
          .flatMap { files =>
            files.get(p) match {
              case Some(Right(MemoryMain.FileContent.Bytes(bytes))) =>
                moduleIOMonad.pure(bytes)
              case Some(Right(MemoryMain.FileContent.Str(res))) =>
                moduleIOMonad.pure(Bytes.fromUTF8String(res))
              case Some(Right(MemoryMain.FileContent.Packages(packs))) =>
                moduleIOMonad.fromTry(
                  ProtoConverter
                    .packagesToProto(packs)
                    .map(Bytes.fromMessage(_))
                )
              case Some(Right(MemoryMain.FileContent.Interfaces(ifs))) =>
                moduleIOMonad.fromTry(
                  ProtoConverter
                    .interfacesToProto(ifs)
                    .map(Bytes.fromMessage(_))
                )
              case Some(Right(MemoryMain.FileContent.Lib(lib))) =>
                moduleIOMonad.pure(Bytes.fromMessage(lib.arg))
              case other =>
                moduleIOMonad.raiseError(
                  new Exception(s"expect binary content, found: $other")
                )
            }
          }

      def fsDataType(p: Path): StateT[G, State, Option[PlatformIO.FSDataType]] =
        StateT
          .get[G, State]
          .map { files =>
            files.get(p) match {
              case Some(Right(_)) => Some(PlatformIO.FSDataType.File)
              case Some(Left(_))  => Some(PlatformIO.FSDataType.Dir)
              case None           => None
            }
          }

      def existingFileKey(p: Path): F[Option[FileKey]] =
        StateT.inspect[G, State, Option[FileKey]](_.get(p).map(_ => p))
      def pendingOutputPath(p: Path): F[Path] = moduleIOMonad.pure(p)
      def withTempDirectoryIn[A](parent: Path)(fn: Path => F[A]): F[A] =
        withTempPrefix("output-probe")(fn)

      def resolve(p: Chain[String], child: String): Chain[String] =
        p :+ child

      def resolve(p: Chain[String], child: Chain[String]): Chain[String] =
        p ++ child
      def relativize(prefix: Path, deeper: Path): Option[Path] = {
        val agreeLen = prefix.iterator
          .zip(deeper.iterator)
          .takeWhile { case (a, b) => a == b }
          .length

        if (agreeLen == prefix.length)
          Some(Chain.fromIterableOnce(deeper.iterator.drop(agreeLen)))
        else None
      }

      def readPackages(paths: List[Path]): F[List[Package.Compiled]] =
        readStandalonePackages(paths).map(_._1)

      override private[bosatsu] def readStandalonePackages(
          paths: List[Path]
      ): F[(List[Package.Compiled], Boolean)] =
        StateT.get[G, MemoryMain.State].flatMap { files =>
          paths.traverse(path =>
            files.get(path).collect {
              case Right(FileContent.Packages(packages)) => packages
            }
          ) match {
            case Some(groups) => moduleIOMonad.pure((groups.flatten, false))
            case None         => super.readStandalonePackages(paths)
          }
        }

      override def readInterfaces(
          paths: List[Path]
      ): F[List[Package.Interface]] =
        StateT.get[G, MemoryMain.State].flatMap { files =>
          // In-memory fixtures can supply already decoded interfaces without
          // their source artifacts. Keep that fast path for existing callers.
          paths.traverse { path =>
            files.get(path).collect { case Right(FileContent.Interfaces(ifs)) =>
              ifs
            }
          } match {
            case Some(ready) => moduleIOMonad.pure(ready.flatten)
            case None        => super.readInterfaces(paths)
          }
        }

      def readLibrary(path: Path): F[Hashed[Algo.Blake3, proto.Library]] =
        StateT
          .get[G, MemoryMain.State]
          .flatMap { files =>
            files.get(path) match {
              case Some(Right(MemoryMain.FileContent.Lib(lib))) =>
                moduleIOMonad.pure(lib)
              case Some(Right(MemoryMain.FileContent.Bytes(bytes))) =>
                // A library written as bytes, as a file-set write leaves it,
                // reads back the way it does from disk.
                moduleIOMonad.catchNonFatal(
                  Hashed(
                    Algo.hash[Algo.Blake3](bytes),
                    proto.Library.parseFrom(bytes.unsafeReadOnlyView)
                  )
                )
              case other =>
                moduleIOMonad.raiseError[Hashed[Algo.Blake3, proto.Library]](
                  new Exception(s"expect Library content, found: $other")
                )
            }
          }

      /** The file a `memory:` URI names, or what the remote has at any other
        * URI.
        */
      def fetchBytes(uri: String): F[Either[PlatformIO.FetchFailure, Bytes]] =
        if (uri.startsWith(MemoryMain.memoryUriPrefix)) {
          pathF(uri.stripPrefix(MemoryMain.memoryUriPrefix))
            .flatMap(readBytes)
            .attempt
            .map {
              _.leftMap { err =>
                PlatformIO.FetchFailure.Network(
                  uri,
                  Option(err.getMessage).getOrElse(err.getClass.getName)
                )
              }
            }
        } else StateT.liftF(remote(uri))

      def fetchHash[A](
          algo: Algo[A],
          hash: HashValue[A],
          path: Path,
          uri: String
      ): F[Either[PlatformIO.FetchHashFailure, Unit]] =
        fetchBytes(uri).flatMap {
          case Left(failure) => moduleIOMonad.pure(Left(failure.toHashFailure))
          case Right(bytes)  =>
            val found = algo.hash(bytes)
            if (found.hex == hash.hex) writeBytes(path, bytes).as(Right(()))
            else
              moduleIOMonad.pure(
                Left(
                  PlatformIO.FetchHashFailure.HashMismatch(
                    uri,
                    hash.toIdent(using algo),
                    found.toIdent(using algo)
                  )
                )
              )
        }

      def unfoldDir(path: Path): F[Option[F[List[Path]]]] =
        StateT
          .get[G, MemoryMain.State]
          .map { files =>
            files.get(path).flatMap {
              case Left(state) =>
                Some(moduleIOMonad.pure(state.children.iterator.map {
                  case (k, _) =>
                    path :+ k
                }.toList))
              case Right(_) => None
            }
          }

      def hasExtension(str: String): (Path => Boolean) = { (path: Path) =>
        path.toList.lastOption.exists(_.endsWith(str))
      }

      def writeFC(p: Path, fc: FileContent): F[Unit] =
        StateT.modifyF { state =>
          state.withFile(p, fc) match {
            case Some(newState) => innerMonad.pure(newState)
            case None           =>
              innerMonad.raiseError(
                new Exception(
                  s"couldn't write to $p because it is already a directory."
                )
              )
          }
        }

      def writeDoc(p: Path, d: Doc): F[Unit] =
        writeFC(p, FileContent.Str(d.renderTrim(100)))

      def writeDocAtomic(p: Path, d: Doc): F[Unit] =
        writeFileSetAtomic(
          List(p -> Bytes.fromUTF8String(d.render(100)))
        )

      def writeFileSetAtomic(files: List[(Path, Bytes)]): F[Unit] =
        StateT.modifyF { state =>
          files.foldLeft(Option(state)) { case (current, (path, bytes)) =>
            current.flatMap(_.withFile(path, FileContent.Bytes(bytes)))
          } match {
            case Some(next) => innerMonad.pure(next)
            case None       =>
              innerMonad.raiseError(
                new Exception("could not publish complete output file set")
              )
          }
        }

      def writeInterfaces(
          ifaces: List[Package.Interface],
          path: Path
      ): F[Unit] =
        writeFC(path, FileContent.Interfaces(ifaces))

      def writePackages(packs: List[Package.Compiled], path: Path): F[Unit] =
        writeFC(path, FileContent.Packages(packs))

      def writeBytes(path: Path, bytes: Bytes): F[Unit] =
        writeFC(path, FileContent.Bytes(bytes))

      def writeLibrary(lib: proto.Library, path: Path): F[Unit] = {
        val hash = Algo.hashBytes[Algo.Blake3](lib.toByteArray)
        val hashed = Hashed(hash, lib)
        writeFC(path, FileContent.Lib(hashed))
      }

      def writeStdout(doc: Doc): F[Unit] =
        StateT.modify { state =>
          state.copy(stdOut = state.stdOut + (doc + Doc.hardLine))
        }

      def writeError(doc: Doc): F[Unit] =
        StateT.modify { state =>
          state.copy(stdErr = state.stdErr + (doc + Doc.hardLine))
        }

      def readStdinBytes: F[Bytes] =
        moduleIOMonad.pure(Bytes.empty)

      def writeStdoutBytes(bytes: Bytes): F[Unit] =
        writeStdout(
          Doc.text(
            new String(bytes.unsafeReadOnlyView, StandardCharsets.ISO_8859_1)
          )
        )

      def println(str: String): F[Unit] =
        writeStdout(Doc.text(str))

      def errorln(str: String): F[Unit] =
        writeError(Doc.text(str))

      override def resolve(base: Path, parts: List[String]): Path =
        base ++ Chain.fromSeq(parts)
    }
  }
}
