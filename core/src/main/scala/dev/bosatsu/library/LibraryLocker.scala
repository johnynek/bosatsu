package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.Monad
import cats.data.{EitherT, NonEmptyList}
import cats.syntax.all._
import dev.bosatsu.{Bytes, PlatformIO}
import dev.bosatsu.graph.CanPromise
import dev.bosatsu.hashing.Algo
import dev.bosatsu.tool.LibraryInspection
import java.net.URI
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.util.Try

import LibConfig.LibHistoryMethods

/** Why what one place holds is not the release that was asked for. */
private[bosatsu] enum ReadFailure derives CanEqual {

  /** A `file:` URI that is not a URI, with what the parser said. */
  case BadUri(detail: String)

  /** A `file:` URI with no path. */
  case NoFile

  /** A local file could not be read, with what the platform said. */
  case Unreadable(detail: String)

  case Fetch(failure: PlatformIO.FetchFailure)

  /** The bytes are not a library message, with what the decoder said. */
  case NotALibrary(detail: String)

  case NoName

  case NoVersion(name: String)

  /** An edge of the library cannot be used, as the inspection reported. */
  case BadEdge(detail: String)

  case OtherRelease(found: LibraryIdentity)

  /** Not the bytes the asker pinned. */
  case WrongPin(why: LibraryDigestError)

  /** Not the bytes the lock being replaced holds for the release. */
  case NotAsLocked(why: LibraryDigestError)

  def message: String =
    this match {
      case BadUri(detail)     => s"not a URI: $detail"
      case NoFile             => "names no file"
      case Unreadable(detail) => detail
      case Fetch(PlatformIO.FetchFailure.HttpStatus(_, status))   => status
      case Fetch(PlatformIO.FetchFailure.Network(_, description)) => description
      case NotALibrary(detail) => s"not a Bosatsu library: $detail"
      case NoName              => "a library with no name"
      case NoVersion(name)     => s"$name with no valid version"
      case BadEdge(detail)     => detail
      case OtherRelease(found) => s"holds ${libraryIdentityText(found)}"
      case WrongPin(why)       => why.message
      case NotAsLocked(why)    =>
        s"not the release the existing lock holds (${why.message}); if it was replaced on " +
          "purpose, delete the lock and lock again"
    }
}

/** Why a lock could not be made. */
private[bosatsu] enum LockError derives CanEqual {

  /** The release was read, and it is not the bytes `source` pinned. */
  case WrongContents(
      identity: LibraryIdentity,
      source: LibraryLocker.PinSource,
      why: LibraryDigestError
  )

  /** No store entry and no URI gave the release. `attempts` says why each URI
    * failed, in the order tried.
    */
  case NotRead(
      identity: LibraryIdentity,
      source: LibraryLocker.PinSource,
      attempts: List[(String, ReadFailure)]
  )

  /** The toolchain's core file is not a library that can be used. */
  case BadCore(path: String, why: ReadFailure)

  case Selection(error: LockResolveError)

  /** `at`, a release in the history of `standIn`, names `recorded` with hashes
    * that are not those of the `recorded` release that was read.
    */
  case HistoryDisagrees(
      standIn: LibraryIdentity,
      recorded: Version,
      at: LibraryIdentity,
      why: LibraryDigestError
  )

  /** The history of `standIn` was followed to `at`, which links to nothing at
    * or after `recorded`.
    */
  case NoHistoryPath(
      standIn: LibraryIdentity,
      recorded: Version,
      at: LibraryIdentity
  )

  /** `at` links to `link`, in the history of `standIn`, without a hash. */
  case UnpinnedHistoryLink(
      standIn: LibraryIdentity,
      at: LibraryIdentity,
      link: Version
  )

  /** The release is selected and nothing says where to download it. */
  case NoUris(identity: LibraryIdentity)

  /** The checks a build runs refuse the selected releases. `detail` is what
    * those checks reported.
    */
  case Refused(detail: String)

  def message: String =
    this match {
      case WrongContents(identity, source, why) =>
        s"${libraryIdentityText(identity)}, ${source.text}, has other contents: ${why.message}"
      case NotRead(identity, source, Nil) =>
        s"cannot read ${libraryIdentityText(identity)}, ${source.text}: nothing says where it is"
      case NotRead(identity, source, attempts) =>
        s"cannot read ${libraryIdentityText(identity)}, ${source.text}:" +
          attempts.map { case (uri, why) =>
            s"\n  $uri: ${why.message}"
          }.mkString
      case BadCore(path, why) =>
        s"cannot use the core library $path: ${why.message}"
      case Selection(error)                             => error.message
      case HistoryDisagrees(standIn, recorded, at, why) =>
        s"${libraryIdentityText(standIn)} cannot stand in for ${recorded.render}: the history of " +
          s"${libraryIdentityText(at)} names another ${recorded.render} than the one that was " +
          s"built against (${why.message})"
      case NoHistoryPath(standIn, recorded, at) =>
        s"${libraryIdentityText(standIn)} cannot stand in for ${recorded.render}: its history " +
          s"was followed to ${at._2.render}, which does not lead back to ${recorded.render}, so " +
          "nothing shows the two are compatible"
      case UnpinnedHistoryLink(standIn, at, link) =>
        s"the history of ${libraryIdentityText(standIn)} cannot be followed: " +
          s"${libraryIdentityText(at)} names ${link.render} without a hash"
      case NoUris(identity) =>
        s"${libraryIdentityText(identity)} is selected, but nothing gives a URI for it, so a " +
          "build could not download it"
      case Refused(detail) =>
        s"the selected releases do not build together: $detail"
    }
}

/** Makes a [[LibraryLock]]: reads every release the wanted libraries reach,
  * selects one for each key with [[LockResolver]], shows that each selected
  * release may stand in for the older ones it replaces, and runs the checks of
  * a build over the result.
  */
private[bosatsu] object LibraryLocker {
  private given Ordering[LibraryIdentity] = libraryIdentityOrdering

  /** Who asks for a release, and so who says what its bytes are. */
  enum PinSource derives CanEqual {
    case Wanted
    case Edge(of: LibraryIdentity)
    case HistoryLink(of: LibraryIdentity)

    def text: String =
      this match {
        case Wanted          => "which is wanted"
        case Edge(of)        => s"which ${libraryIdentityText(of)} needs"
        case HistoryLink(of) =>
          s"which the history of ${libraryIdentityText(of)} names"
      }
  }

  /** A release to read. With no `pins`, which only a wanted release may have,
    * whatever is found is trusted and the lock records its hashes.
    */
  final case class Need(
      identity: LibraryIdentity,
      source: PinSource,
      pins: Option[NonEmptyList[String]],
      uris: List[String]
  )

  /** A release that was read, and the file that holds its bytes. */
  final case class Release[Path](
      identity: LibraryIdentity,
      digests: LibraryDigests,
      library: proto.Library,
      edges: List[LibraryInspection.DescriptorEntry],
      file: Path
  ) {
    def toLockRelease: LockRelease[Release[Path]] = {
      val (deps, exports) =
        edges.partition(_.visibility == LibraryDependencyVisibility.Private)
      LockRelease(identity, exports.map(_.identity), deps.map(_.identity), this)
    }
  }

  /** What to lock. `core` is the toolchain's core library file. `previous` is
    * the lock being replaced: a release it holds must still have the hashes it
    * recorded. Downloads are kept under `casDir`.
    */
  final case class Request[Path](
      wanted: SortedMap[LockKey, WantedLibrary],
      core: Option[Path],
      previous: Option[LibraryLock],
      casDir: Path
  )

  /** The library in `bytes`, with its identity and its edges. */
  private[library] def parse(
      bytes: Bytes
  ): Either[
    ReadFailure,
    (LibraryIdentity, proto.Library, List[LibraryInspection.DescriptorEntry])
  ] =
    for {
      library <- Try(proto.Library.parseFrom(bytes.unsafeReadOnlyView)).toEither
        .leftMap { error =>
          ReadFailure.NotALibrary(failureText(error))
        }
      _ <- Either.cond(library.name.nonEmpty, (), ReadFailure.NoName)
      version <- library.descriptor
        .flatMap(_.version)
        .flatMap(Version.fromProtoChecked)
        .toRight(ReadFailure.NoVersion(library.name))
      identity = (Name(library.name), version)
      edges <- LibraryInspection
        .dependencyEntries(library, identity)
        .leftMap(ReadFailure.BadEdge(_))
    } yield (identity, library, edges)

  /** The versions in the history of `release` that a walk back to `recorded`
    * may step to: those of its major version, at or after it and before
    * `release`. Each comes with the links that name it.
    */
  private[library] def historySteps(
      release: proto.Library,
      from: Version,
      recorded: Version
  ): SortedMap[Version, NonEmptyList[proto.LibDescriptor]] =
    release.history.toList
      .flatMap(_.allDescriptors)
      .flatMap { link =>
        link.version
          .flatMap(Version.fromProtoChecked)
          .toList
          .filter { version =>
            version.major == recorded.major &&
            Ordering[Version].gteq(version, recorded) &&
            Ordering[Version].lt(version, from)
          }
          .map(_ -> link)
      }
      .groupByNel(_._1)
      .map { case (version, links) => version -> links.map(_._2) }

  /** `file:` URIs name a file on this machine; everything else is fetched. */
  private def localPath(uri: String): Option[Either[ReadFailure, String]] =
    Option.when(uri.startsWith("file:")) {
      Try(new URI(uri)).toEither
        .leftMap(error => ReadFailure.BadUri(failureText(error)))
        .flatMap(parsed =>
          Option(parsed.getPath).filter(_.nonEmpty).toRight(ReadFailure.NoFile)
        )
    }

  private def failureText(error: Throwable): String =
    Option(error.getMessage).getOrElse(error.toString)

  /** The lock, or why none can be made. A failure of the platform itself, such
    * as a store that cannot be written, is raised in `F`.
    */
  def lock[F[_], Path](
      platform: PlatformIO[F, Path],
      request: Request[Path]
  ): F[Either[LockError, LibraryLock]] =
    new Locker(platform, request).lock.value

  final private class Locker[F[_], Path](
      platform: PlatformIO[F, Path],
      request: Request[Path]
  ) {
    import platform.moduleIOMonad

    private type Read = SortedMap[LibraryIdentity, Release[Path]]

    /** A step of making the lock, which stops at the first reason it cannot be
      * made.
      */
    private type Step[A] = EitherT[F, LockError, A]

    private def fail[A](error: LockError): Step[A] =
      EitherT.leftT[F, A](error)

    private def lift[A](result: Either[LockError, A]): Step[A] =
      EitherT.fromEither[F](result)

    /** The hashes the lock being replaced holds for each release. */
    private val previousPins: SortedMap[LibraryIdentity, NonEmptyList[String]] =
      request.previous.toList
        .flatMap(_.libraries.valuesIterator)
        .map { library =>
          (library.name, library.version) -> library.digests.hashes.map(
            _.toIdent
          )
        }
        .to(SortedMap)

    private def checkPins(
        origin: String,
        pins: NonEmptyList[String],
        digests: LibraryDigests
    ): Either[LibraryDigestError, Unit] =
      LibraryDigests.checkPins(
        origin,
        pins.toList,
        digests.blake3,
        digests.sha256
      )

    /** Bytes found at `origin` as the release `need` asks for, or why they are
      * not it.
      */
    private def identify(
        need: Need,
        origin: String,
        bytes: Bytes
    ): Either[
      ReadFailure,
      (LibraryDigests, proto.Library, List[LibraryInspection.DescriptorEntry])
    ] = {
      val digests = LibraryDigests.ofBytes(bytes)
      for {
        parsed <- LibraryLocker.parse(bytes)
        (identity, library, edges) = parsed
        _ <- Either.cond(
          Ordering[LibraryIdentity].equiv(identity, need.identity),
          (),
          ReadFailure.OtherRelease(identity)
        )
        _ <- need.pins.traverse_(
          checkPins(origin, _, digests).leftMap(ReadFailure.WrongPin(_))
        )
        _ <- previousPins.get(need.identity).traverse_ {
          checkPins(origin, _, digests).leftMap(ReadFailure.NotAsLocked(_))
        }
      } yield (digests, library, edges)
    }

    private def casFile(pin: String): Option[Path] =
      Algo.parseIdent
        .parseAll(pin)
        .toOption
        .map(CasPath.of(platform, request.casDir, _))

    /** A copy kept under one of the hashes that pin the release. */
    private def fromStore(need: Need): F[Option[Release[Path]]] = {
      val pins = need.pins.toList.flatMap(_.toList) :::
        previousPins.get(need.identity).toList.flatMap(_.toList)
      pins.flatMap(casFile).collectFirstSomeM { file =>
        platform.fileExists(file).flatMap {
          case false => moduleIOMonad.pure(Option.empty[Release[Path]])
          case true  =>
            // A copy that is not the release is passed over, not trusted.
            platform.readBytes(file).attempt.map {
              _.toOption.flatMap { bytes =>
                identify(need, platform.pathToString(file), bytes).toOption
                  .map { case (digests, library, edges) =>
                    Release(need.identity, digests, library, edges, file)
                  }
              }
            }
        }
      }
    }

    private def download(uri: String): F[Either[ReadFailure, Bytes]] =
      LibraryLocker.localPath(uri) match {
        case Some(Left(why))   => moduleIOMonad.pure(Left(why))
        case Some(Right(file)) =>
          platform.pathF(file).flatMap(platform.readBytes).attempt.map {
            _.leftMap(error =>
              ReadFailure.Unreadable(LibraryLocker.failureText(error))
            )
          }
        case None =>
          platform.fetchBytes(uri).map(_.leftMap(ReadFailure.Fetch(_)))
      }

    /** The first URI that gives the release, kept in the store. */
    private def fromUris(need: Need): Step[Release[Path]] = EitherT(
      need.uris
        .foldM[F, Either[List[(String, ReadFailure)], Release[Path]]](
          Left(Nil)
        ) {
          case (done @ Right(_), _) => moduleIOMonad.pure(done)
          case (Left(failed), uri)  =>
            download(uri).flatMap { downloaded =>
              downloaded.flatMap(bytes =>
                identify(need, uri, bytes).map(bytes -> _)
              ) match {
                case Left(why) =>
                  moduleIOMonad.pure(Left((uri, why) :: failed))
                case Right((bytes, (digests, library, edges))) =>
                  // Kept under each hash, so that either pin finds it again.
                  val files =
                    digests.hashes.map(CasPath.of(platform, request.casDir, _))
                  platform
                    .writeFileSetAtomic(files.toList.map(_ -> bytes))
                    .as(
                      Right(
                        Release(
                          need.identity,
                          digests,
                          library,
                          edges,
                          files.head
                        )
                      )
                    )
              }
            }
        }
        .map {
          _.leftMap[LockError](failed =>
            LockError.NotRead(need.identity, need.source, failed.reverse)
          )
        }
    )

    /** The release `need` asks for. One that was already read is checked
      * against the pins of this need.
      */
    private def obtain(read: Read, need: Need): Step[(Read, Release[Path])] =
      read.get(need.identity) match {
        case Some(release) =>
          lift(
            need.pins.traverse_ { pins =>
              checkPins(
                libraryIdentityText(need.identity),
                pins,
                release.digests
              )
                .leftMap(LockError.WrongContents(need.identity, need.source, _))
            }
          ).as((read, release))
        case None =>
          EitherT
            .liftF[F, LockError, Option[Release[Path]]](fromStore(need))
            .flatMap(_.fold(fromUris(need))(EitherT.pure[F, LockError](_)))
            .map(release => (read.updated(need.identity, release), release))
      }

    private def edgeNeed(
        of: LibraryIdentity,
        edge: LibraryInspection.DescriptorEntry
    ): Need =
      Need(
        edge.identity,
        PinSource.Edge(of),
        NonEmptyList.fromList(edge.hashes),
        edge.uris
      )

    /** Where each release can be downloaded: every URI a need gave for it. */
    private type Uris = SortedMap[LibraryIdentity, List[String]]

    /** Read every release the needs reach through recorded edges. */
    private def crawl(read: Read, needs: List[Need]): Step[(Read, Uris)] =
      Monad[Step].tailRecM[(Read, Uris, List[Need]), (Read, Uris)](
        (read, SortedMap.empty, needs)
      ) {
        case (done, uris, Nil) =>
          EitherT.pure[F, LockError](Right((done, uris)))
        case (done, uris, need :: rest) =>
          obtain(done, need).map { case (next, release) =>
            val more =
              if (done.contains(need.identity)) Nil
              else release.edges.map(edgeNeed(release.identity, _))
            val named = uris.updated(
              need.identity,
              (uris.getOrElse(need.identity, Nil) ::: need.uris).distinct
            )
            Left((next, named, rest ::: more))
          }
      }

    /** Follow the history of `standIn` back to `built`, the release that
      * dependents were built against, one release at a time. Each step goes to
      * the oldest release the current one links to that is not older than
      * `built`, and is read by the link's hashes.
      */
    private def prove(
        read: Read,
        standIn: Release[Path],
        built: Release[Path]
    ): Step[Read] = {
      val name = standIn.identity._1
      val recorded = built.identity._2

      def step(
          state: (Read, Release[Path])
      ): Step[Either[(Read, Release[Path]), Read]] = {
        val (done, at) = state
        val steps =
          LibraryLocker.historySteps(at.library, at.identity._2, recorded)
        steps.headOption match {
          case None =>
            fail(
              LockError.NoHistoryPath(standIn.identity, recorded, at.identity)
            )
          case Some((version, links)) =>
            NonEmptyList.fromList(links.toList.flatMap(_.hashes)) match {
              case None =>
                fail(
                  LockError.UnpinnedHistoryLink(
                    standIn.identity,
                    at.identity,
                    version
                  )
                )
              case Some(pins) if Ordering[Version].equiv(version, recorded) =>
                // The walk has arrived: the link must name the release that
                // the dependents were built against.
                lift(
                  checkPins(
                    libraryIdentityText(built.identity),
                    pins,
                    built.digests
                  )
                    .bimap(
                      LockError.HistoryDisagrees(
                        standIn.identity,
                        recorded,
                        at.identity,
                        _
                      ),
                      _ => Right(done)
                    )
                )
              case Some(pins) =>
                obtain(
                  done,
                  Need(
                    (name, version),
                    PinSource.HistoryLink(at.identity),
                    Some(pins),
                    links.toList.flatMap(_.uris).distinct
                  )
                ).map(Left(_))
            }
        }
      }

      Monad[Step].tailRecM((read, standIn))(step)
    }

    private def readCore(file: Path): Step[Release[Path]] = EitherT(
      platform.readBytes(file).attempt.map { result =>
        result
          .leftMap(error =>
            ReadFailure.Unreadable(LibraryLocker.failureText(error))
          )
          .flatMap(bytes => LibraryLocker.parse(bytes).map(bytes -> _))
          .bimap(
            LockError.BadCore(platform.pathToString(file), _),
            { case (bytes, (identity, library, edges)) =>
              Release(
                identity,
                LibraryDigests.ofBytes(bytes),
                library,
                edges,
                file
              )
            }
          )
      }
    )

    /** Run what a build runs over the selected releases, so that a lock is one
      * a build accepts.
      */
    private def checkBuild(
        roots: NonEmptyList[LibraryIdentity],
        files: List[LibraryInspection.DeclaredLibraryFile[Path]]
    ): Step[Unit] = {
      given CanPromise[F] = platform.canPromiseF
      EitherT(
        VerifiedLibraryGraph
          .verifyDeclaredRoots(
            platform,
            roots,
            LibraryInspection.DependencyContext(files)
          )
          .flatMap(DecodedLibraryWithDeps.decodeVerifiedGraphWithLibraries(_))
          .void
          .attempt
          .map(
            _.leftMap[LockError](error =>
              LockError.Refused(LibraryLocker.failureText(error))
            )
          )
      )
    }

    def lock: Step[LibraryLock] =
      for {
        core <- request.core.traverse(readCore)
        roots = request.wanted.valuesIterator.map(_.identity).toList
        // Before any is read: a wanted core is to be removed, whatever it holds.
        _ <- lift(
          LockResolver
            .coreNotWanted(roots, core.map(_.identity))
            .leftMap(LockError.Selection(_))
        )
        wantedNeeds = request.wanted.valuesIterator.map { wanted =>
          Need(
            wanted.identity,
            PinSource.Wanted,
            NonEmptyList.fromList(wanted.hashes.map(_.toIdent)),
            wanted.uris.toList
          )
        }.toList
        crawled <- crawl(
          core.map(release => release.identity -> release).to(SortedMap),
          wantedNeeds
        )
        (read, uris) = crawled
        resolution <- lift(
          LockResolver
            .resolve(
              request.wanted.map { case (key, wanted) =>
                key -> wanted.version
              },
              core.map(_.identity),
              read.map { case (identity, release) =>
                identity -> release.toLockRelease
              }
            )
            .leftMap(LockError.Selection(_))
        )
        selected = resolution.core.toList ::: resolution.libraries.values.toList
        // Each replaced version needs its proof. Releases read on the way
        // are kept, so two walks through one history share their reads.
        _ <- selected.foldM(read) { (done, release) =>
          release.standsInFor.values.toList
            .foldM(done)(prove(_, release.held, _))
        }
        standIns = (release: SelectedRelease[Release[Path]]) =>
          release.standsInFor.keys.toList
            .map(LockStandIn(_, StandInEvidence.History))
        libraries <- lift(
          resolution.libraries.toList.traverse { case (key, release) =>
            // The wanted URIs first, as given, then the others in order.
            val wantedUris =
              request.wanted.get(key).toList.flatMap(_.uris.toList)
            val named = wantedUris :::
              (uris
                .getOrElse(release.identity, Nil)
                .to(SortedSet) -- wantedUris).toList
            Either.cond(
              named.nonEmpty,
              key -> ((
                release.held,
                LockedLibrary(
                  release.identity._1,
                  release.identity._2,
                  release.held.digests,
                  named,
                  release.exports.toList,
                  release.deps.toList,
                  standIns(release)
                )
              )),
              LockError.NoUris(release.identity)
            )
          }
        )
        lockedCore = resolution.core.map { release =>
          LockedCore(
            release.identity._1,
            release.identity._2,
            release.held.digests,
            standIns(release)
          )
        }
        _ <- NonEmptyList.fromList(roots).traverse_ { wantedRoots =>
          checkBuild(
            wantedRoots,
            (resolution.core.toList
              .map(release => release.held -> standIns(release)) :::
              libraries.map { case (_, (held, locked)) =>
                held -> locked.standsInFor
              }).map { case (held, standsInFor) =>
              LibraryInspection.DeclaredLibraryFile(
                held.identity._1,
                held.identity._2,
                held.file,
                held.digests.idents,
                standsInFor.map(_.version)
              )
            }
          )
        }
      } yield LibraryLock(
        request.wanted,
        lockedCore,
        libraries.iterator
          .map { case (key, (_, locked)) => key -> locked }
          .to(SortedMap)
      )
  }
}
