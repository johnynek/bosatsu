package dev.bosatsu.library

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.graph.Toposort
import scala.collection.immutable.{SortedMap, SortedSet}

/** A release as version selection sees it: the edges it recorded when it was
  * built. `exports` are its public edges, including the unused transitive
  * public ones, and `deps` its private edges.
  */
private[bosatsu] final case class LockRelease(
    identity: LibraryIdentity,
    exports: List[LibraryIdentity],
    deps: List[LibraryIdentity]
) {
  def edges: List[LibraryIdentity] = exports ::: deps
}

/** The release selected for a key and what its edges resolve to.
  *
  * `standsInFor` are the older versions of this key that a kept release
  * recorded. Selection only names them: each needs a proof that this release
  * is compatible with it before a lock may say so.
  */
private[bosatsu] final case class SelectedRelease(
    identity: LibraryIdentity,
    exports: SortedSet[LockKey],
    deps: SortedSet[LockKey],
    standsInFor: SortedSet[Version]
) {
  def key: LockKey = LockKey.of(identity)
  def edges: SortedSet[LockKey] = exports | deps
}

/** One release for each key the wanted libraries reach. The core, when the
  * toolchain supplies one, is always kept and is not among `libraries`.
  */
private[bosatsu] final case class LockResolution(
    core: Option[SelectedRelease],
    libraries: SortedMap[LockKey, SelectedRelease]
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
  case UnreadRelease(release: LibraryIdentity, neededBy: Option[LibraryIdentity])

  /** With one release for each key, these keys depend on each other. */
  case Cycle(keys: NonEmptyList[LockKey])

  /** `library` would see two major versions of one name: its own edges and
    * what the libraries it depends on export.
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
  * Every release reachable from the wanted ones is visited through the edges
  * it recorded, including releases that end up replaced. For each key the
  * newest version visited is selected, which makes the answer the same
  * whatever order the graph is read in. Keys that the selected releases no
  * longer reach are then dropped.
  */
private[bosatsu] object LockResolver {
  private given Ordering[LibraryIdentity] = libraryIdentityOrdering

  /** Who named a release first, or None for a wanted one. */
  private type Visit = (LockRelease, Option[LibraryIdentity])

  /** Every release reachable from `roots` through recorded edges. Left names
    * a release `releases` lacks.
    */
  private def visited(
      roots: List[LibraryIdentity],
      releases: SortedMap[LibraryIdentity, LockRelease]
  ): Either[LockResolveError, SortedMap[LibraryIdentity, Visit]] = {
    @annotation.tailrec
    def loop(
        todo: List[(LibraryIdentity, Option[LibraryIdentity])],
        seen: SortedMap[LibraryIdentity, Visit]
    ): Either[LockResolveError, SortedMap[LibraryIdentity, Visit]] =
      todo match {
        case Nil                                              => Right(seen)
        case (identity, _) :: rest if seen.contains(identity) => loop(rest, seen)
        case (identity, neededBy) :: rest                     =>
          releases.get(identity) match {
            case None          => Left(LockResolveError.UnreadRelease(identity, neededBy))
            case Some(release) =>
              loop(
                rest ::: release.edges.map(_ -> Some(identity)),
                seen.updated(identity, (release, neededBy))
              )
          }
      }

    loop(roots.map(_ -> None), SortedMap.empty)
  }

  /** The keys `from` reaches through `edges`, themselves included. */
  private def reach(
      from: Iterable[LockKey],
      edges: LockKey => SortedSet[LockKey]
  ): SortedSet[LockKey] = {
    @annotation.tailrec
    def loop(todo: List[LockKey], seen: SortedSet[LockKey]): SortedSet[LockKey] =
      todo match {
        case Nil                      => seen
        case key :: rest if seen(key) => loop(rest, seen)
        case key :: rest              => loop(edges(key).toList ::: rest, seen + key)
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
    * release the toolchain supplies, if it supplies one. `releases` holds
    * every release reachable from those through recorded edges.
    */
  def resolve(
      wanted: SortedMap[LockKey, Version],
      core: Option[LibraryIdentity],
      releases: SortedMap[LibraryIdentity, LockRelease]
  ): Either[LockResolveError, LockResolution] = {
    val coreKey = core.map(LockKey.of)
    val roots = wanted.iterator.map { case (key, version) => (key.name, version) }.toList

    def isCore(identity: LibraryIdentity): Option[LibraryIdentity] =
      core.filter(supplied => Ordering[Name].equiv(identity._1, supplied._1))

    for {
      _ <- coreNotWanted(roots, core)
      coreVisit <- core.traverse { supplied =>
        releases.get(supplied)
          .toRight(LockResolveError.UnreadRelease(supplied, None))
          .flatMap { release =>
            release.edges.sorted.headOption
              .map(LockResolveError.CoreHasDependencies(supplied, _))
              .toLeft((release, Option.empty[LibraryIdentity]))
          }
      }
      seen <- visited(roots, releases)
      _ <- seen.toList.traverse_ { case (identity, (_, neededBy)) =>
        (isCore(identity), neededBy).tupled.traverse_ { case (supplied, by) =>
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
        .foldLeft(SortedMap.empty[LockKey, Visit]) { (selected, visit) =>
          val key = LockKey.of(visit._1.identity)
          selected.get(key) match {
            case Some((release, _))
                if Ordering[Version].gteq(release.identity._2, visit._1.identity._2) =>
              selected
            case _ => selected.updated(key, visit)
          }
        }
      // A wanted release names itself, so a newer one was named by an edge.
      _ <- wanted.toList.traverse_ { case (key, version) =>
        newest.get(key).flatMap { case (release, neededBy) =>
          neededBy
            .filter(_ => Ordering[Version].gt(release.identity._2, version))
            .map(LockResolveError.WantedTooOld((key.name, version), release.identity._2, _))
        }.toLeft(())
      }
      exportsOf = (key: LockKey) =>
        newest.get(key).fold(SortedSet.empty[LockKey]) { case (release, _) =>
          release.exports.iterator.map(LockKey.of).to(SortedSet)
        }
      edgesOf = (key: LockKey) =>
        newest.get(key).fold(SortedSet.empty[LockKey]) { case (release, _) =>
          release.edges.iterator.map(LockKey.of).to(SortedSet)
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
      val keptReleases = kept.toList.flatMap(key => newest.get(key).map(key -> _._1))
      // The versions a kept release recorded that are not the selected one.
      val replaced = keptReleases.flatMap(_._2.edges)
        .foldLeft(SortedMap.empty[LockKey, SortedSet[Version]]) { (found, recorded) =>
          val key = LockKey.of(recorded)
          val isSelected = newest.get(key).exists { case (release, _) =>
            Ordering[Version].equiv(release.identity._2, recorded._2)
          }
          if (isSelected) found
          else found.updated(key, found.getOrElse(key, SortedSet.empty[Version]) + recorded._2)
        }
      val selected = keptReleases.map { case (key, release) =>
        val exports = exportsOf(key)
        key -> SelectedRelease(
          release.identity,
          exports,
          edgesOf(key) -- exports,
          replaced.getOrElse(key, SortedSet.empty[Version])
        )
      }.to(SortedMap)
      LockResolution(
        coreKey.flatMap(selected.get),
        coreKey.fold(selected)(selected - _)
      )
    }
  }
}
