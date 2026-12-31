package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Bytes, PlatformIO}
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.tool.CliException
import dev.bosatsu.tool.LibraryInspection
import scala.util.Try
import scala.collection.immutable.{Queue, SortedMap, SortedSet}
import scala.collection.mutable

private[bosatsu] type LibraryIdentity = (Name, Version)

/** The one ordering for exact library identities: name, then version. */
private[bosatsu] val libraryIdentityOrdering: Ordering[LibraryIdentity] =
  Ordering.Tuple2(using summon[Ordering[Name]], summon[Ordering[Version]])

/** How a library identity is written in a diagnostic. */
private[bosatsu] def libraryIdentityText(identity: LibraryIdentity): String =
  s"${identity._1.name} ${identity._2.render}"

private[bosatsu] enum LibraryDependencyVisibility derives CanEqual {
  case Public, Private, UnusedTransitivePublic

  def rank: Int = this match {
    case Public                 => 0
    case Private                => 1
    case UnusedTransitivePublic => 2
  }

  /** How an edge of this visibility is written in a diagnostic. */
  def label: String = this match {
    case Public                 => "Public"
    case Private                => "Private"
    case UnusedTransitivePublic => "UnusedTransitivePublic"
  }
}

/** The releases a caller declares, and which of them answers a dependency edge
  * that some library recorded.
  *
  * A declared release answers the edges that record it. A declared release can
  * also say that it stands in for older releases of its major version, and it
  * then answers the edges that record those. This class checks only that a
  * stand-in is newer and of the same major version: whether it really is
  * compatible with what it replaces is for whoever wrote the declaration.
  *
  * An edge has one answer, whatever else is declared: declaring a recorded
  * release together with a stand-in for it, or two stand-ins for it, is an
  * error at the edge.
  */
final private[bosatsu] class DeclaredReleases private (
    private val declared: SortedSet[LibraryIdentity],
    // The declared releases that stand in for each recorded one.
    private val standIns: SortedMap[LibraryIdentity, SortedSet[LibraryIdentity]]
) {
  import DeclaredReleases.listed

  /** Also treat these as declared, such as roots a caller supplies itself. */
  def withDeclared(extra: Iterable[LibraryIdentity]): DeclaredReleases =
    new DeclaredReleases(declared ++ extra, standIns)

  /** The release that answers an edge recording `recorded`. An edge nothing
    * answers resolves to `recorded` itself, which the caller finds missing.
    */
  def resolve(
      recorded: LibraryIdentity
  ): Either[StandInError, LibraryIdentity] =
    (
      declared(recorded),
      standIns.get(recorded).fold(List.empty[LibraryIdentity])(_.toList)
    ) match {
      case (_, Nil)            => Right(recorded)
      case (false, one :: Nil) => Right(one)
      case (true, one :: more) =>
        Left(
          StandInError.RecordedBesideStandIns(recorded, NonEmptyList(one, more))
        )
      case (false, one :: more) =>
        Left(StandInError.SeveralStandIns(recorded, NonEmptyList(one, more)))
    }

  /** What to add to a report that nothing answers an edge recording `recorded`:
    * the declared releases that could stand in for it but do not say so. Empty
    * when there are none, or when `recorded` is declared.
    */
  def missingHint(recorded: LibraryIdentity): String = {
    val newer =
      if (declared(recorded)) Nil
      else
        declared.iterator.filter { case (name, version) =>
          Ordering[Name].equiv(name, recorded._1) &&
          Version.versionCompatiblePartialOrder.gt(version, recorded._2)
        }.toList
    if (newer.isEmpty) ""
    else
      s"; ${listed(newer)} declared, but not as standing in for ${recorded._2.render}"
  }
}

private[bosatsu] object DeclaredReleases {
  private given Ordering[LibraryIdentity] = libraryIdentityOrdering

  /** "a 1.0.0 is" or "a 1.0.0 and a 1.1.0 are". */
  private[library] def listed(identities: List[LibraryIdentity]): String =
    identities.map(libraryIdentityText).mkString(" and ") +
      (if (identities.lengthCompare(1) == 0) " is" else " are")

  val empty: DeclaredReleases =
    new DeclaredReleases(SortedSet.empty, SortedMap.empty)

  /** A release stands in only for older releases of its major version. */
  def checkStandIn(
      name: Name,
      standIn: Version,
      recorded: Version
  ): Either[StandInError, Unit] =
    Either.cond(
      Version.versionCompatiblePartialOrder.gt(standIn, recorded),
      (),
      StandInError.CannotStandIn(name, standIn, recorded)
    )

  /** Each declared release with the versions it says it stands in for. */
  def of(
      entries: Iterable[(LibraryIdentity, List[Version])]
  ): Either[StandInError, DeclaredReleases] =
    entries.toList.foldLeftM(empty) { case (releases, (standIn, versions)) =>
      versions
        .foldLeftM(releases.standIns) { (standIns, recorded) =>
          val key = (standIn._1, recorded)
          checkStandIn(standIn._1, standIn._2, recorded).as(
            standIns.updated(
              key,
              standIns
                .getOrElse(key, SortedSet.empty[LibraryIdentity]) + standIn
            )
          )
        }
        .map(new DeclaredReleases(releases.declared + standIn, _))
    }
}

/** Why a declaration of stand-in releases is refused, or why it gives no single
  * answer for an edge recording `recorded`.
  */
private[bosatsu] enum StandInError derives CanEqual {

  /** `standIn` is not a newer release of the major version of `recorded`. */
  case CannotStandIn(name: Name, standIn: Version, recorded: Version)

  /** `recorded` is declared, and so are releases standing in for it. */
  case RecordedBesideStandIns(
      recorded: LibraryIdentity,
      standIns: NonEmptyList[LibraryIdentity]
  )

  /** More than one release is declared as standing in for `recorded`. */
  case SeveralStandIns(
      recorded: LibraryIdentity,
      standIns: NonEmptyList[LibraryIdentity]
  )

  def message: String =
    this match {
      case CannotStandIn(name, standIn, recorded) =>
        s"${name.name} ${standIn.render} cannot stand in for ${recorded.render}: a release " +
          "stands in only for older releases of its major version"
      case RecordedBesideStandIns(recorded, standIns) =>
        s"${libraryIdentityText(recorded)} is declared and " +
          s"${DeclaredReleases.listed(standIns.toList)} declared as standing in for it: keep one of them"
      case SeveralStandIns(recorded, standIns) =>
        s"${standIns.map(libraryIdentityText).toList.mkString(" and ")} are each declared as " +
          s"standing in for ${libraryIdentityText(recorded)}"
    }
}

/** A library artifact whose exact bytes have been checked against external
  * pins.
  */
final private[bosatsu] class VerifiedLibrarySnapshot[Path] private (
    val path: Path,
    val name: Name,
    val version: Version,
    val blake3: HashValue[Algo.Blake3],
    val sha256: HashValue[Algo.Sha256],
    val protoLib: proto.Library,
    private val bytes: Bytes
) {

  /** Compare aliases by their bytes, not only by their digest identifiers. */
  private[bosatsu] def hasSameBytes(
      other: VerifiedLibrarySnapshot[?]
  ): Boolean =
    bytes.sameBytes(other.bytes)

  private[bosatsu] def authenticatePins(
      path: String,
      expectedHashes: List[String]
  ): Either[String, Unit] =
    authenticateAs(path, name, version, expectedHashes)

  private[bosatsu] def authenticateAs(
      path: String,
      expectedName: Name,
      expectedVersion: Version,
      expectedHashes: List[String]
  ): Either[String, Unit] =
    for {
      _ <- Either.cond(
        Ordering[Name].equiv(Name(protoLib.name), expectedName),
        (),
        s"pinned library $path has name '${protoLib.name}', expected '${expectedName.name}'"
      )
      _ <- Either.cond(
        Version.versionOrder.eqv(version, expectedVersion),
        (),
        s"pinned library $path has version ${version.render}, expected ${expectedVersion.render}"
      )
      _ <- VerifiedLibrarySnapshot.checkPins(
        path,
        expectedHashes,
        blake3,
        sha256
      )
    } yield ()
}

private[bosatsu] object VerifiedLibrarySnapshot {
  private[bosatsu] def checkPins(
      path: String,
      expectedHashes: List[String],
      blake3: HashValue[Algo.Blake3],
      sha256: HashValue[Algo.Sha256]
  ): Either[String, Unit] =
    LibraryDigests
      .checkPins(path, expectedHashes, blake3, sha256)
      .leftMap(_.message)

  /** Read once, authenticate and parse the same private byte snapshot. */
  def verify[F[_], Path](
      platform: PlatformIO[F, Path],
      path: Path,
      expectedName: Name,
      expectedVersion: Version,
      expectedHashes: List[String]
  ): F[VerifiedLibrarySnapshot[Path]] = {
    import platform.{moduleIOMonad, showPath}

    platform
      .readBytes(path)
      .adaptError { case error =>
        CliException.Basic(
          show"cannot read pinned library $path: ${error.getMessage}"
        )
      }
      .flatMap { snapshotBytes =>
        val LibraryDigests(blake3, sha256) =
          LibraryDigests.ofBytes(snapshotBytes)
        val pathString = showPath.show(path)
        val result = for {
          _ <- checkPins(pathString, expectedHashes, blake3, sha256)
          library <- Try(
            proto.Library.parseFrom(snapshotBytes.unsafeReadOnlyView)
          ).toEither.leftMap { error =>
            s"cannot parse pinned library $pathString: ${error.getMessage}"
          }
          _ <- Either.cond(
            library.name == expectedName.name,
            (),
            s"pinned library $pathString has name '${library.name}', expected '${expectedName.name}'"
          )
          versionProto <- library.descriptor
            .flatMap(_.version)
            .toRight(
              s"pinned library $pathString has no version, expected ${expectedVersion.render}"
            )
          actualVersion <- Version
            .fromProtoChecked(versionProto)
            .toRight(
              s"pinned library $pathString has invalid version, expected ${expectedVersion.render}"
            )
          _ <- Either.cond(
            Version.versionOrder.eqv(actualVersion, expectedVersion),
            (),
            s"pinned library $pathString has version ${actualVersion.render}, expected ${expectedVersion.render}"
          )
        } yield library -> actualVersion

        moduleIOMonad.fromEither(result.leftMap(CliException.Basic(_))).map {
          case (library, actualVersion) =>
            new VerifiedLibrarySnapshot(
              path,
              expectedName,
              actualVersion,
              blake3,
              sha256,
              library,
              snapshotBytes
            )
        }
      }
  }
}

/** One authenticated incoming descriptor. The original descriptor is kept so
  * callers retain hashes and mirror URIs; `selectedFile` names the canonical
  * declared alias whose verified bytes represent this identity.
  *
  * `targetIdentity` is the release that answers the edge and `recordedIdentity`
  * the one the referring library recorded. They differ when a declared release
  * stands in for the recorded one; the descriptor, its hashes and its URIs then
  * still describe the recorded release.
  */
final private[bosatsu] case class VerifiedLibraryEdge[Path](
    referringIdentity: LibraryIdentity,
    visibility: LibraryDependencyVisibility,
    targetIdentity: LibraryIdentity,
    recordedIdentity: LibraryIdentity,
    descriptor: proto.LibDependency,
    expectedHashes: List[String],
    mirrorUris: List[String],
    selectedFile: Path,
    private val reverseWitness: List[LibraryIdentity]
) {
  // Edges share their source's path. Materialize the forward list only for
  // diagnostics and projections that actually publish it.
  def witnessPath: List[LibraryIdentity] = reverseWitness.reverse

  /** Whether another release answers this edge than the one recorded. */
  def isStandIn: Boolean =
    !libraryIdentityOrdering.equiv(targetIdentity, recordedIdentity)
}

final private[bosatsu] class VerifiedLibraryGraph[Path] private (
    val rootIdentity: LibraryIdentity,
    val rootIdentities: List[LibraryIdentity],
    private val nodeMap: SortedMap[
      LibraryIdentity,
      VerifiedLibraryGraph.Node[Path]
    ],
    val edges: List[VerifiedLibraryEdge[Path]],
    val decodeOrder: List[LibraryIdentity]
) {
  private val edgesBySource = edges.groupBy(_.referringIdentity)

  def identities: List[LibraryIdentity] = nodeMap.keysIterator.toList

  def snapshots: Iterator[(LibraryIdentity, VerifiedLibrarySnapshot[Path])] =
    nodeMap.iterator.map { case (identity, node) => identity -> node.primary }

  def snapshot(
      identity: LibraryIdentity
  ): Option[VerifiedLibrarySnapshot[Path]] =
    nodeMap.get(identity).map(_.primary)

  private[bosatsu] def witnessPath(
      identity: LibraryIdentity
  ): Option[List[LibraryIdentity]] =
    nodeMap.get(identity).map(_.reverseWitness.reverse)

  def dependencyEdges(
      identity: LibraryIdentity
  ): List[VerifiedLibraryEdge[Path]] =
    edgesBySource.getOrElse(identity, Nil)

  private[bosatsu] def aliases(
      identity: LibraryIdentity
  ): List[VerifiedLibrarySnapshot[Path]] =
    nodeMap
      .get(identity)
      .fold(List.empty[VerifiedLibrarySnapshot[Path]])(_.aliases)
}

private[bosatsu] object VerifiedLibraryGraph {
  private type Identity = LibraryIdentity
  private type Context[Path] = LibraryInspection.DependencyContext[Path]
  private type Declared[Path] = LibraryInspection.DeclaredLibraryFile[Path]

  private given Ordering[Identity] = libraryIdentityOrdering

  final private case class Node[Path](
      primary: VerifiedLibrarySnapshot[Path],
      aliases: List[VerifiedLibrarySnapshot[Path]],
      reverseWitness: List[Identity]
  )

  final private case class PendingEdge(
      visibility: LibraryDependencyVisibility,
      descriptor: proto.LibDependency,
      target: Identity,
      hashes: List[String],
      uris: List[String]
  )

  final private case class BuildState[Path](
      queue: Queue[Identity],
      nodes: SortedMap[Identity, Node[Path]],
      edges: List[VerifiedLibraryEdge[Path]]
  )

  private def witnessText(reverseWitness: List[Identity]): String =
    reverseWitness.reverseIterator.map(libraryIdentityText).mkString(" -> ")

  // The edge a diagnostic is about, by the identity the referring library
  // recorded, with the path that reached it.
  private def edgeText(
      from: Identity,
      visibility: LibraryDependencyVisibility,
      recorded: Identity,
      reverseWitness: List[Identity]
  ): String =
    s"edge ${libraryIdentityText(from)} -${visibility.label}-> " +
      s"${libraryIdentityText(recorded)} via ${witnessText(reverseWitness)}"

  private def compareStrings(left: List[String], right: List[String]): Int = {
    @annotation.tailrec
    def loop(leftRest: List[String], rightRest: List[String]): Int =
      (leftRest, rightRest) match {
        case (Nil, Nil)                                     => 0
        case (Nil, _)                                       => -1
        case (_, Nil)                                       => 1
        case (leftHead :: leftTail, rightHead :: rightTail) =>
          val comparison = leftHead.compareTo(rightHead)
          if (comparison == 0) loop(leftTail, rightTail) else comparison
      }
    loop(left, right)
  }

  private def pendingEdges(
      library: proto.Library,
      from: Identity,
      reverseWitness: List[Identity]
  ): Either[String, List[PendingEdge]] = {
    val all =
      library.publicDependencies.toList.map(
        LibraryDependencyVisibility.Public -> _
      ) :::
        library.privateDependencies.toList.map(
          LibraryDependencyVisibility.Private -> _
        ) :::
        library.unusedTransitivePublicDependencies.toList.map(
          LibraryDependencyVisibility.UnusedTransitivePublic -> _
        )

    all
      .traverse { case (visibility, dependency) =>
        def context =
          s"dependency of ${libraryIdentityText(from)} via ${witnessText(reverseWitness)}"
        for {
          descriptor <- dependency.desc.toRight(
            s"missing descriptor for dependency '${dependency.name}' in $context"
          )
          versionProto <- descriptor.version.toRight(
            s"missing version for dependency '${dependency.name}' in $context"
          )
          version <- Version
            .fromProtoChecked(versionProto)
            .toRight(
              s"invalid version for dependency '${dependency.name}' in $context"
            )
          _ <- Either.cond(
            descriptor.hashes.nonEmpty,
            (),
            s"missing expected hashes for dependency '${dependency.name}' in $context"
          )
        } yield PendingEdge(
          visibility,
          dependency,
          (Name(dependency.name), version),
          descriptor.hashes.toList,
          descriptor.uris.toList
        )
      }
      .map { pending =>
        val targetOrdering = summon[Ordering[Identity]]
        pending.sortWith { (left, right) =>
          val visibilityCompare =
            left.visibility.rank.compare(right.visibility.rank)
          if (visibilityCompare != 0) visibilityCompare < 0
          else {
            val targetCompare =
              targetOrdering.compare(left.target, right.target)
            if (targetCompare != 0) targetCompare < 0
            else {
              val hashesCompare = compareStrings(left.hashes, right.hashes)
              if (hashesCompare != 0) hashesCompare < 0
              else compareStrings(left.uris, right.uris) < 0
            }
          }
        }
      }
  }

  /** The root's own descriptor edges, each with its visibility and target, read
    * from the authenticated root alone. No dependency file is read.
    */
  private[bosatsu] def directDependencies[P](
      root: VerifiedLibrarySnapshot[P]
  ): Either[String, List[(LibraryDependencyVisibility, Identity)]] = {
    val identity = (root.name, root.version)
    pendingEdges(root.protoLib, identity, List(identity))
      .map(_.map(edge => edge.visibility -> edge.target))
  }

  private[bosatsu] def topologicalOrder(
      root: Identity,
      identities: List[Identity],
      dependencyEdges: List[(Identity, Identity)],
      witnessPath: Identity => List[Identity]
  ): Either[String, List[Identity]] = {
    val dependencies = mutable.Map.empty[Identity, Set[Identity]]
    val dependents = mutable.Map.empty[Identity, Set[Identity]]
    identities.foreach { identity =>
      dependencies.update(identity, Set.empty)
      dependents.update(identity, Set.empty)
    }
    dependencyEdges.foreach { case (referring, target) =>
      dependencies.update(
        referring,
        dependencies(referring) + target
      )
      dependents.update(
        target,
        dependents(target) + referring
      )
    }

    val remaining =
      mutable.Map.from(dependencies.iterator.map { case (key, deps) =>
        key -> deps.size
      })
    val ready = mutable.TreeSet.empty[Identity]
    remaining.iterator
      .collect { case (identity, 0) => identity }
      .foreach(ready.add)
    val result = List.newBuilder[Identity]
    var count = 0
    while (ready.nonEmpty) {
      val identity = ready.head
      ready -= identity
      result += identity
      count += 1
      dependents(identity).toList.sorted.foreach { dependent =>
        val next = remaining(dependent) - 1
        remaining.update(dependent, next)
        if (next == 0) ready += dependent
      }
    }
    if (count == identities.size) Right(result.result())
    else {
      val cyclic = remaining.iterator
        .collect { case (identity, left) if left > 0 => identity }
        .toList
        .sorted
      val first =
        cyclic.headOption.fold(libraryIdentityText(root))(libraryIdentityText)
      val witness = witnessPath(cyclic.headOption.getOrElse(root)).iterator
        .map(libraryIdentityText)
        .mkString(" -> ")
      Left(
        s"dependency cycle prevents ordering ${cyclic.map(libraryIdentityText).mkString(", ")} " +
          s"(reachable via $witness; first unresolved identity $first)"
      )
    }
  }

  private def topology(
      root: Identity,
      nodes: SortedMap[Identity, Node[?]],
      edges: List[VerifiedLibraryEdge[?]]
  ): Either[String, List[Identity]] =
    topologicalOrder(
      root,
      nodes.keysIterator.toList,
      edges.map(edge => edge.referringIdentity -> edge.targetIdentity),
      identity => nodes(identity).reverseWitness.reverse
    )

  /** Authenticate the reachable descriptor graph before any decoder identity
    * cache is consulted. Every declared alias for a reachable identity is
    * checked against its declared pins. Every incoming edge that its recorded
    * release answers is also checked against all of that release's snapshots.
    * An edge answered by a declared stand-in is not: its pins are those of the
    * recorded release, which is other bytes (see [[DeclaredReleases]]).
    */
  def verify[F[_], Path](
      platform: PlatformIO[F, Path],
      root: VerifiedLibrarySnapshot[Path],
      context: Context[Path]
  ): F[VerifiedLibraryGraph[Path]] =
    verifyRoots(platform, NonEmptyList.one(root), context)

  /** Verify several requested roots as one graph operation. Shared roots,
    * aliases, and diamonds use the same authenticated snapshot table.
    */
  def verifyRoots[F[_], Path](
      platform: PlatformIO[F, Path],
      roots: NonEmptyList[VerifiedLibrarySnapshot[Path]],
      context: Context[Path]
  ): F[VerifiedLibraryGraph[Path]] = {
    val snapshots =
      roots.toList.groupBy(snapshot => (snapshot.name, snapshot.version))
    verifyGraph(
      platform,
      roots.map(s => (s.name, s.version)),
      snapshots,
      context
    )
  }

  def verifyDeclaredRoots[F[_], Path](
      platform: PlatformIO[F, Path],
      roots: NonEmptyList[Identity],
      context: Context[Path]
  ): F[VerifiedLibraryGraph[Path]] =
    verifyGraph(platform, roots, Map.empty, context)

  private def verifyGraph[F[_], Path](
      platform: PlatformIO[F, Path],
      roots: NonEmptyList[Identity],
      rootSnapshots: Map[Identity, List[VerifiedLibrarySnapshot[Path]]],
      context: Context[Path]
  ): F[VerifiedLibraryGraph[Path]] =
    platform.moduleIOMonad.flatMap(platform.moduleIOMonad.unit) { _ =>
      import platform.{moduleIOMonad, pathOrdering, showPath}
      val F = moduleIOMonad
      val rootIdentities = roots.toList.distinct.sorted
      val rootIdentity = rootIdentities.head

      def pathText(path: Path): String = showPath.show(path)

      val declarations = context.libraries.foldLeft(
        SortedMap.empty[Identity, List[Declared[Path]]]
      ) { (all, declaration) =>
        val identity = (declaration.name, declaration.version)
        all.updated(identity, declaration :: all.getOrElse(identity, Nil))
      }

      // Keep the authenticated byte snapshot for each selected path for the
      // whole graph operation. A caller cannot make one file get read again by
      // declaring it under another identity later in the traversal.
      var snapshotsByPath =
        SortedMap.empty[Path, VerifiedLibrarySnapshot[Path]](using pathOrdering)

      def verifyPath(
          path: Path,
          identity: Identity,
          hashes: List[String],
          reverseWitness: List[Identity]
      ): F[VerifiedLibrarySnapshot[Path]] =
        snapshotsByPath.get(path) match {
          case Some(snapshot) =>
            F.fromEither(
              snapshot
                .authenticateAs(
                  pathText(path),
                  identity._1,
                  identity._2,
                  hashes
                )
                .leftMap { error =>
                  CliException
                    .Basic(s"$error via ${witnessText(reverseWitness)}")
                }
            ).as(snapshot)
          case None =>
            VerifiedLibrarySnapshot
              .verify(platform, path, identity._1, identity._2, hashes)
              .adaptError { case error =>
                CliException.Basic(
                  s"${error.getMessage} (declared dependency via ${witnessText(reverseWitness)})"
                )
              }
              .map { snapshot =>
                snapshotsByPath = snapshotsByPath.updated(path, snapshot)
                snapshot
              }
        }

      def registerRootSnapshot(
          identity: Identity,
          snapshot: VerifiedLibrarySnapshot[Path]
      ): F[Unit] = F.catchNonFatal {
        snapshotsByPath.get(snapshot.path) match {
          case None =>
            snapshotsByPath = snapshotsByPath.updated(snapshot.path, snapshot)
          case Some(existing)
              if summon[Ordering[Identity]].equiv(
                (existing.name, existing.version),
                identity
              ) && existing.hasSameBytes(snapshot) =>
            ()
          case Some(existing) =>
            throw CliException.Basic(
              s"conflicting roots use ${pathText(snapshot.path)} for " +
                s"${libraryIdentityText(identity)} and " +
                s"${libraryIdentityText((existing.name, existing.version))}"
            )
        }
      }

      def loadAliases(
          identity: Identity,
          reverseWitness: List[Identity],
          knownRoots: List[VerifiedLibrarySnapshot[Path]]
      ): F[Node[Path]] =
        knownRoots.traverse_(registerRootSnapshot(identity, _)).flatMap { _ =>
          // A root is declared by the caller, so no release stands in for it.
          loadDeclaredAliases(identity, reverseWitness, knownRoots, "")
        }

      def loadDeclaredAliases(
          identity: Identity,
          reverseWitness: List[Identity],
          knownRoots: List[VerifiedLibrarySnapshot[Path]],
          missingHint: String
      ): F[Node[Path]] = {
        val files = declarations.getOrElse(identity, Nil)
        val byPath = files.groupByNel(_.path)(using
          cats.Order.fromOrdering(using pathOrdering)
        )
        byPath.toList
          .traverse { case (path, aliases) =>
            verifyPath(path, identity, aliases.head.hashes, reverseWitness)
              .flatMap { snapshot =>
                aliases.tail
                  .traverse_ { alias =>
                    F.fromEither(
                      snapshot
                        .authenticatePins(pathText(path), alias.hashes)
                        .leftMap(error =>
                          CliException
                            .Basic(s"$error via ${witnessText(reverseWitness)}")
                        )
                    )
                  }
                  .as(snapshot)
              }
          }
          .flatMap { loaded =>
            val snapshots = SortedMap
              .from((knownRoots ::: loaded).map(s => s.path -> s))
              .values
              .toList
            snapshots.headOption match {
              case None =>
                F.raiseError[Node[Path]](
                  CliException.Basic(
                    s"missing declared file for ${libraryIdentityText(identity)} " +
                      s"via ${witnessText(reverseWitness)}$missingHint"
                  )
                )
              case Some(primary) =>
                val conflicting = snapshots.tail
                  .find(snapshot => !snapshot.hasSameBytes(primary))
                conflicting match {
                  case Some(other) =>
                    F.raiseError[Node[Path]](
                      CliException.Basic(
                        s"conflicting files claim ${libraryIdentityText(identity)}: " +
                          s"${pathText(primary.path)} and ${pathText(other.path)} " +
                          s"via ${witnessText(reverseWitness)}"
                      )
                    )
                  case None =>
                    F.pure(Node(primary, snapshots, reverseWitness))
                }
            }
          }
      }

      def edgeFor(
          from: Identity,
          fromNode: Node[Path],
          pending: PendingEdge,
          selected: Identity,
          targetNode: Node[Path]
      ): F[VerifiedLibraryEdge[Path]] = {
        val edgeWitness = selected :: fromNode.reverseWitness
        // The edge's pins are those of the release it records. A stand-in is
        // other bytes, authenticated against its own declaration when loaded.
        val pinned =
          if (summon[Ordering[Identity]].equiv(selected, pending.target))
            targetNode.aliases
          else Nil
        pinned
          .traverse_ { snapshot =>
            F.fromEither(
              snapshot
                .authenticatePins(pathText(snapshot.path), pending.hashes)
                .leftMap { error =>
                  CliException.Basic(
                    s"$error for ${edgeText(from, pending.visibility, pending.target, edgeWitness)}"
                  )
                }
            )
          }
          .as(
            VerifiedLibraryEdge(
              from,
              pending.visibility,
              selected,
              pending.target,
              pending.descriptor,
              pending.hashes,
              pending.uris,
              targetNode.primary.path,
              edgeWitness
            )
          )
      }

      F.fromEither(
        context.releases.leftMap(error => CliException.Basic(error.message))
      ).map(_.withDeclared(rootIdentities))
        .flatMap { releases =>
          rootIdentities
            .traverse { identity =>
              loadAliases(
                identity,
                List(identity),
                rootSnapshots.getOrElse(identity, Nil)
              )
                .map(identity -> _)
            }
            .flatMap { loadedRoots =>
              val initialNodes = SortedMap.from(loadedRoots)
              F.tailRecM(
                BuildState(
                  Queue.from(rootIdentities),
                  initialNodes,
                  Nil
                )
              ) { state =>
                state.queue.dequeueOption match {
                  case None =>
                    val graphEdges = state.edges.sortWith { (left, right) =>
                      val fromCompare = summon[Ordering[Identity]].compare(
                        left.referringIdentity,
                        right.referringIdentity
                      )
                      if (fromCompare != 0) fromCompare < 0
                      else if (left.visibility.rank != right.visibility.rank)
                        left.visibility.rank < right.visibility.rank
                      else {
                        val targetCompare = summon[Ordering[Identity]].compare(
                          left.targetIdentity,
                          right.targetIdentity
                        )
                        if (targetCompare != 0) targetCompare < 0
                        else {
                          val hashCompare = compareStrings(
                            left.expectedHashes,
                            right.expectedHashes
                          )
                          if (hashCompare != 0) hashCompare < 0
                          else
                            compareStrings(
                              left.mirrorUris,
                              right.mirrorUris
                            ) < 0
                        }
                      }
                    }
                    topology(rootIdentity, state.nodes, graphEdges) match {
                      case Left(error) =>
                        F.raiseError[Either[BuildState[
                          Path
                        ], VerifiedLibraryGraph[Path]]](
                          CliException.Basic(error)
                        )
                      case Right(order) =>
                        F.pure(
                          Right(
                            new VerifiedLibraryGraph(
                              rootIdentity,
                              rootIdentities,
                              state.nodes,
                              graphEdges,
                              order
                            )
                          )
                        )
                    }
                  case Some((current, rest)) =>
                    val node = state.nodes(current)
                    F.fromEither(
                      pendingEdges(
                        node.primary.protoLib,
                        current,
                        node.reverseWitness
                      )
                        .leftMap(CliException.Basic(_))
                    ).flatMap { pending =>
                      pending
                        .foldLeftM(
                          (state.nodes, state.edges, rest)
                        ) { case ((nodes, edges, queue), descriptor) =>
                          val recorded = descriptor.target
                          F.fromEither(
                            releases.resolve(recorded).leftMap { error =>
                              CliException.Basic(
                                s"${error.message} for " + edgeText(
                                  current,
                                  descriptor.visibility,
                                  recorded,
                                  recorded :: node.reverseWitness
                                )
                              )
                            }
                          ).flatMap { selected =>
                            val targetF = nodes.get(selected) match {
                              case Some(existing) => F.pure(existing -> false)
                              case None           =>
                                // All roots are already in the node map.
                                loadDeclaredAliases(
                                  selected,
                                  selected :: node.reverseWitness,
                                  Nil,
                                  releases.missingHint(recorded)
                                ).map(_ -> true)
                            }
                            targetF.flatMap { case (targetNode, isNew) =>
                              edgeFor(
                                current,
                                node,
                                descriptor,
                                selected,
                                targetNode
                              ).map { edge =>
                                val nextNodes =
                                  if (isNew) nodes.updated(selected, targetNode)
                                  else nodes
                                val nextQueue =
                                  if (isNew) queue.enqueue(selected) else queue
                                (nextNodes, edge :: edges, nextQueue)
                              }
                            }
                          }
                        }
                        .map { case (nodes, edges, queue) =>
                          Left(BuildState(queue, nodes, edges))
                        }
                    }
                }
              }
            }
        }
    }
}
