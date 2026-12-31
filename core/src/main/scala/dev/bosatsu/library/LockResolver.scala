package dev.bosatsu.library

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.graph.Toposort
import scala.collection.immutable.{SortedMap, SortedSet}

/** A release as version selection sees it: the edges it recorded when it was
  * built. `exports` are its public edges, including the unused transitive
  * public ones, and `deps` its private edges.
  *
  * `held` is whatever the caller has for the release, such as the file it read.
  * Selection hands it back with each release it names, so a caller never has to
  * look one up again.
  */
final private[bosatsu] case class LockRelease[+A](
    identity: LibraryIdentity,
    exports: List[LibraryIdentity],
    deps: List[LibraryIdentity],
    held: A
) {
  def edges: List[LibraryIdentity] = exports ::: deps
}

/** The release selected for a key and what its edges resolve to.
  *
  * `standsInFor` are the older releases of this key that a kept release
  * recorded, by version, each with what the caller holds for it. Selection only
  * names them: each needs a proof that this release is compatible with it
  * before a lock may say so.
  */
final private[bosatsu] case class SelectedRelease[+A](
    identity: LibraryIdentity,
    exports: SortedSet[LockKey],
    deps: SortedSet[LockKey],
    standsInFor: SortedMap[Version, A],
    held: A
) {
  def key: LockKey = LockKey.of(identity)
  def edges: SortedSet[LockKey] = exports | deps
}

/** One release for each key the wanted libraries reach. The core, when the
  * toolchain supplies one, is always kept and is not among `libraries`.
  */
final private[bosatsu] case class LockResolution[+A](
    core: Option[SelectedRelease[A]],
    libraries: SortedMap[LockKey, SelectedRelease[A]]
)

private[bosatsu] enum LockResolveError derives CanEqual {

  /** The toolchain supplies the core, so it cannot be asked for. */
  case WantedCore(wanted: LibraryIdentity, core: LibraryIdentity)

  /** `neededBy` recorded a newer release than the wanted one. */
  case WantedTooOld(
      wanted: LibraryIdentity,
      needed: Version,
      neededBy: LibraryIdentity
  )

  /** `neededBy` recorded a newer core than the toolchain's. */
  case CoreTooOld(
      core: LibraryIdentity,
      needed: Version,
      neededBy: LibraryIdentity
  )

  /** `neededBy` recorded another major version of the core. */
  case CoreOtherMajor(
      core: LibraryIdentity,
      needed: Version,
      neededBy: LibraryIdentity
  )

  /** The core is the bottom of every graph and records no edge. */
  case CoreHasDependencies(core: LibraryIdentity, first: LibraryIdentity)

  /** `neededBy` recorded a release that was not read. */
  case UnreadRelease(
      release: LibraryIdentity,
      neededBy: Option[LibraryIdentity]
  )

  /** With one release for each key, these keys depend on each other. */
  case Cycle(keys: NonEmptyList[LockKey])

  /** `library` would see two major versions of one name: its own edges and what
    * the libraries it depends on export.
    */
  case TwoMajorsVisible(library: LockKey, visible: NonEmptyList[LockKey])

  def message: String =
    this match {
      case WantedCore(wanted, core) =>
        s"${libraryIdentityText(wanted)} is wanted, but the toolchain supplies " +
          s"${libraryIdentityText(core)}: remove it from the wanted libraries"
      case WantedTooOld(wanted, needed, neededBy) =>
        s"${libraryIdentityText(wanted)} is wanted, but ${libraryIdentityText(neededBy)} " +
          s"needs ${wanted._1.name} ${needed.render}: change the wanted version to " +
          s"${needed.render}"
      case CoreTooOld(core, needed, neededBy) =>
        s"${libraryIdentityText(neededBy)} needs ${core._1.name} ${needed.render}, but the " +
          s"toolchain supplies ${core._2.render}: use a newer toolchain"
      case CoreOtherMajor(core, needed, neededBy) =>
        s"${libraryIdentityText(neededBy)} needs ${core._1.name} ${needed.render}, but the " +
          s"toolchain supplies ${core._2.render}, another major version: use a release of " +
          s"${neededBy._1.name} built for this toolchain, or a toolchain with " +
          s"${core._1.name} ${needed.major}"
      case CoreHasDependencies(core, first) =>
        s"the toolchain's ${libraryIdentityText(core)} depends on " +
          s"${libraryIdentityText(first)}, and a core library depends on nothing"
      case UnreadRelease(release, None) =>
        s"${libraryIdentityText(release)} was not read"
      case UnreadRelease(release, Some(neededBy)) =>
        s"${libraryIdentityText(release)}, which ${libraryIdentityText(neededBy)} needs, " +
          "was not read"
      case Cycle(keys) =>
        s"with one release for each major version these libraries depend on each other: " +
          keys.map(_.text).toList.mkString(", ")
      case TwoMajorsVisible(library, visible) =>
        s"${library.text} would see ${visible.map(_.text).toList.mkString(" and ")}: a " +
          "library sees one major version of each library, counting what its " +
          "dependencies export"
    }
}

/** Selects one release for each library name and major version.
  *
  * Every release reachable from the wanted ones is visited through the edges it
  * recorded, including releases that end up replaced. For each key the newest
  * version visited is selected, which makes the answer the same whatever order
  * the graph is read in. Keys that the selected releases no longer reach are
  * then dropped.
  */
private[bosatsu] object LockResolver {
  private given Ordering[LibraryIdentity] = libraryIdentityOrdering

  /** A release that was reached, the releases its edges record, and who named
    * it first, which is nobody for a wanted one.
    */
  final private case class Visit[A](
      release: LockRelease[A],
      recorded: List[LockRelease[A]],
      neededBy: Option[LibraryIdentity]
  )

  /** Every release reachable from `roots` through recorded edges. Left names a
    * release `releases` lacks.
    */
  private def visited[A](
      roots: List[LibraryIdentity],
      releases: SortedMap[LibraryIdentity, LockRelease[A]]
  ): Either[LockResolveError, SortedMap[LibraryIdentity, Visit[A]]] = {
    def read(
        identity: LibraryIdentity,
        neededBy: Option[LibraryIdentity]
    ): Either[LockResolveError, LockRelease[A]] =
      releases
        .get(identity)
        .toRight(LockResolveError.UnreadRelease(identity, neededBy))

    @annotation.tailrec
    def loop(
        todo: List[(LockRelease[A], Option[LibraryIdentity])],
        seen: SortedMap[LibraryIdentity, Visit[A]]
    ): Either[LockResolveError, SortedMap[LibraryIdentity, Visit[A]]] =
      todo match {
        case Nil => Right(seen)
        case (release, _) :: rest if seen.contains(release.identity) =>
          loop(rest, seen)
        case (release, neededBy) :: rest =>
          // Its edges are read here, so a release that was visited holds
          // the releases it recorded and nothing looks them up again.
          release.edges.traverse(read(_, Some(release.identity))) match {
            case Left(unread)    => Left(unread)
            case Right(recorded) =>
              loop(
                rest ::: recorded.map(_ -> Some(release.identity)),
                seen.updated(
                  release.identity,
                  Visit(release, recorded, neededBy)
                )
              )
          }
      }

    roots
      .traverse(read(_, None))
      .flatMap(found => loop(found.map(_ -> None), SortedMap.empty))
  }

  /** The keys `from` reaches through `edges`, themselves included. */
  private def reach(
      from: Iterable[LockKey],
      edges: LockKey => SortedSet[LockKey]
  ): SortedSet[LockKey] = {
    @annotation.tailrec
    def loop(
        todo: List[LockKey],
        seen: SortedSet[LockKey]
    ): SortedSet[LockKey] =
      todo match {
        case Nil                      => seen
        case key :: rest if seen(key) => loop(rest, seen)
        case key :: rest => loop(edges(key).toList ::: rest, seen + key)
      }
    loop(from.toList, SortedSet.empty)
  }

  /** The core library is supplied, never selected: no release of it may be
    * wanted, whatever its version.
    */
  def coreNotWanted(
      wanted: List[LibraryIdentity],
      core: Option[LibraryIdentity]
  ): Either[LockResolveError, Unit] =
    core.traverse_ { supplied =>
      wanted.traverse_ { root =>
        Either.cond(
          !Ordering[Name].equiv(root._1, supplied._1),
          (),
          LockResolveError.WantedCore(root, supplied)
        )
      }
    }

  /** `wanted` gives the one version asked for of each key. `core` is the
    * release the toolchain supplies, if it supplies one. `releases` holds every
    * release reachable from those through recorded edges.
    */
  def resolve[A](
      wanted: SortedMap[LockKey, Version],
      core: Option[LibraryIdentity],
      releases: SortedMap[LibraryIdentity, LockRelease[A]]
  ): Either[LockResolveError, LockResolution[A]] = {
    val coreKey = core.map(LockKey.of)
    val roots = wanted.iterator.map { case (key, version) =>
      (key.name, version)
    }.toList

    def isCore(identity: LibraryIdentity): Option[LibraryIdentity] =
      core.filter(supplied => Ordering[Name].equiv(identity._1, supplied._1))

    for {
      _ <- coreNotWanted(roots, core)
      coreVisit <- core.traverse { supplied =>
        releases
          .get(supplied)
          .toRight(LockResolveError.UnreadRelease(supplied, None))
          .flatMap { release =>
            release.edges.sorted.headOption
              .map(LockResolveError.CoreHasDependencies(supplied, _))
              .toLeft(Visit(release, Nil, None))
          }
      }
      seen <- visited(roots, releases)
      _ <- seen.toList.traverse_ { case (identity, visit) =>
        (isCore(identity), visit.neededBy).tupled.traverse_ {
          case (supplied, by) =>
            if (identity._2.major != supplied._2.major)
              Left(LockResolveError.CoreOtherMajor(supplied, identity._2, by))
            else if (Ordering[Version].gt(identity._2, supplied._2))
              Left(LockResolveError.CoreTooOld(supplied, identity._2, by))
            else Right(())
        }
      }
      // The newest version visited for each key. The core is what the
      // toolchain supplies, whether or not anything names it.
      newest = (seen.valuesIterator ++ coreVisit.iterator)
        .foldLeft(SortedMap.empty[LockKey, Visit[A]]) { (selected, visit) =>
          val key = LockKey.of(visit.release.identity)
          selected.get(key) match {
            case Some(kept)
                if Ordering[Version].gteq(
                  kept.release.identity._2,
                  visit.release.identity._2
                ) =>
              selected
            case _ => selected.updated(key, visit)
          }
        }
      // A wanted release names itself, so a newer one was named by an edge.
      _ <- wanted.toList.traverse_ { case (key, version) =>
        newest
          .get(key)
          .flatMap { visit =>
            visit.neededBy
              .filter(_ =>
                Ordering[Version].gt(visit.release.identity._2, version)
              )
              .map(
                LockResolveError.WantedTooOld(
                  (key.name, version),
                  visit.release.identity._2,
                  _
                )
              )
          }
          .toLeft(())
      }
      exportsOf = (key: LockKey) =>
        newest.get(key).fold(SortedSet.empty[LockKey]) { visit =>
          visit.release.exports.iterator.map(LockKey.of).to(SortedSet)
        }
      edgesOf = (key: LockKey) =>
        newest.get(key).fold(SortedSet.empty[LockKey]) { visit =>
          visit.release.edges.iterator.map(LockKey.of).to(SortedSet)
        }
      kept = reach(wanted.keys ++ coreKey, edgesOf)
      _ <- Toposort.sort(kept)(edgesOf(_).toList) match {
        case Toposort.Success(_)              => Right(())
        case failure @ Toposort.Failure(_, _) =>
          Left(LockResolveError.Cycle(failure.cycleWitness(edgesOf(_).toList)))
      }
      _ <- kept.toList.traverse_ { key =>
        // What this library can see: its own edges and everything those
        // libraries pass on through their public edges.
        reach(edgesOf(key), exportsOf).toList
          .groupByNel(_.name)
          .values
          .find(_.tail.nonEmpty)
          .map(LockResolveError.TwoMajorsVisible(key, _))
          .toLeft(())
      }
    } yield {
      val keptVisits = kept.toList.flatMap(key => newest.get(key).map(key -> _))
      // The releases a kept release recorded that are not the selected one.
      val replaced = keptVisits
        .flatMap(_._2.recorded)
        .foldLeft(SortedMap.empty[LockKey, SortedMap[Version, A]]) {
          (found, recorded) =>
            val key = LockKey.of(recorded.identity)
            val version = recorded.identity._2
            val isSelected = newest.get(key).exists { visit =>
              Ordering[Version].equiv(visit.release.identity._2, version)
            }
            if (isSelected) found
            else
              found.updated(
                key,
                found
                  .getOrElse(key, SortedMap.empty[Version, A])
                  .updated(version, recorded.held)
              )
        }
      val selected = keptVisits
        .map { case (key, visit) =>
          val exports = exportsOf(key)
          key -> SelectedRelease(
            visit.release.identity,
            exports,
            edgesOf(key) -- exports,
            replaced.getOrElse(key, SortedMap.empty[Version, A]),
            visit.release.held
          )
        }
        .to(SortedMap)
      LockResolution(
        coreKey.flatMap(selected.get),
        coreKey.fold(selected)(selected - _)
      )
    }
  }
}
