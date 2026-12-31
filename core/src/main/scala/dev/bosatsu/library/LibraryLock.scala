package dev.bosatsu.library

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.Json
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.tool.BuildManifest
import scala.collection.immutable.SortedMap

/** A library name with a major version: what a lock selects one release for.
  *
  * Releases of one major version are compatible, so every dependency on
  * `foo 4.x` is answered by one release of `foo_4`. Releases of two major
  * versions are different libraries as far as selection goes.
  */
final private[bosatsu] case class LockKey(name: Name, major: Long) {

  /** `foo_4`. The major has no underscore, so a text names one key. */
  def text: String = s"${name.name}_$major"
}

private[bosatsu] object LockKey {
  def of(identity: LibraryIdentity): LockKey =
    LockKey(identity._1, identity._2.major)

  given Ordering[LockKey] = Ordering.by((key: LockKey) => (key.name, key.major))
}

/** A release somebody asked for by name: where it is and, when they pinned it,
  * its hashes. With no hashes the first download is trusted and the lock
  * records what it found.
  */
final private[bosatsu] case class WantedLibrary(
    name: Name,
    version: Version,
    uris: NonEmptyList[String],
    hashes: List[Algo.WithAlgo[HashValue]]
) {
  def identity: LibraryIdentity = (name, version)
  def key: LockKey = LockKey.of(identity)
}

/** How a lock knows that a release may stand in for an older one. */
private[bosatsu] enum StandInEvidence(val text: String) derives CanEqual {

  /** The newer release's history links lead back to the older one, each link
    * checked by hash. Publishing checked every step of that chain.
    */
  case History extends StandInEvidence("history")
}

final private[bosatsu] case class LockStandIn(
    version: Version,
    evidence: StandInEvidence
)

/** The toolchain's core library as a lock saw it. It is not downloaded: the
  * toolchain supplies it, and a build checks that it still supplies this one.
  */
final private[bosatsu] case class LockedCore(
    name: Name,
    version: Version,
    digests: LibraryDigests,
    standsInFor: List[LockStandIn]
) {
  def key: LockKey = LockKey.of((name, version))
}

/** The release selected for one key, and the keys its edges resolve to. */
final private[bosatsu] case class LockedLibrary(
    name: Name,
    version: Version,
    digests: LibraryDigests,
    uris: List[String],
    exports: List[LockKey],
    deps: List[LockKey],
    standsInFor: List[LockStandIn]
)

/** Everything a build needs to download and wire the wanted libraries.
  *
  * `wanted` is a copy of what was asked for, so a reader can tell that the
  * request has changed since the lock was written.
  */
final private[bosatsu] case class LibraryLock(
    wanted: SortedMap[LockKey, WantedLibrary],
    core: Option[LockedCore],
    libraries: SortedMap[LockKey, LockedLibrary]
) {

  /** The file's text. Entries are in key order and nothing names a time, a
    * machine or a path, so one request gives one file.
    */
  def render: String = LibraryLock.toJson(this).toDoc.render(100) + "\n"
}

private[bosatsu] object LibraryLock {
  private type Result[A] = BuildManifest.Result[A]

  private def strings(values: Iterable[String]): Json =
    Json.JArray(values.iterator.map(Json.JString(_)).toVector)

  private def keys(values: List[LockKey]): Json = strings(values.map(_.text))

  private def standIns(values: List[LockStandIn]): Json =
    Json.JArray(values.iterator.map { standIn =>
      Json.JObject(
        List(
          "version" -> Json.JString(standIn.version.render),
          "evidence" -> Json.JString(standIn.evidence.text)
        )
      )
    }.toVector)

  private def wantedJson(wanted: WantedLibrary): Json =
    Json.JObject(
      List(
        "name" -> Json.JString(wanted.name.name),
        "version" -> Json.JString(wanted.version.render),
        "uris" -> strings(wanted.uris.toList),
        "hashes" -> strings(wanted.hashes.map(_.toIdent))
      )
    )

  private def released(
      name: Name,
      version: Version,
      digests: LibraryDigests
  ): List[(String, Json)] =
    List(
      "name" -> Json.JString(name.name),
      "version" -> Json.JString(version.render),
      "sha256" -> Json.JString(digests.sha256.hex),
      "blake3" -> Json.JString(digests.blake3.hex)
    )

  def wantedListJson(wanted: Iterable[WantedLibrary]): Json =
    Json.JObject(
      List(
        "schema_version" -> Json.JNumberStr("1"),
        "libraries" -> Json.JArray(wanted.iterator.map(wantedJson).toVector)
      )
    )

  def toJson(lock: LibraryLock): Json =
    Json.JObject(
      List(
        "schema_version" -> Json.JNumberStr("1"),
        "wanted" -> Json.JObject(lock.wanted.iterator.map {
          case (key, wanted) =>
            key.text -> wantedJson(wanted)
        }.toList)
      ) ::: lock.core.toList.map { core =>
        "core" -> Json.JObject(
          ("key" -> Json.JString(core.key.text)) ::
            released(core.name, core.version, core.digests) :::
            List("stands_in_for" -> standIns(core.standsInFor))
        )
      } ::: List(
        "libraries" -> Json.JObject(lock.libraries.iterator.map {
          case (key, library) =>
            key.text -> Json.JObject(
              released(library.name, library.version, library.digests) ::: List(
                "uris" -> strings(library.uris),
                "exports" -> keys(library.exports),
                "deps" -> keys(library.deps),
                "stands_in_for" -> standIns(library.standsInFor)
              )
            )
        }.toList)
      )
    )

  private def hexReader[A](using algo: Algo[A]): Json.Reader[HashValue[A]] =
    Json.Reader[String].mapEither(s"${algo.name} hex digest") { text =>
      Algo.parseHashHex(algo).parseAll(text).leftMap { _ =>
        s"expected ${algo.hexLen} lowercase hex digits"
      }
    }

  private val stringList: Json.Reader[List[String]] =
    Json.Reader.listReader(using BuildManifest.nonEmpty)

  private val evidenceReader: Json.Reader[StandInEvidence] =
    Json.Reader[String].mapEither("stand-in evidence") { text =>
      StandInEvidence.values
        .find(_.text == text)
        .toRight(
          s"unknown evidence '$text', expected one of: " +
            StandInEvidence.values.map(_.text).mkString(", ")
        )
    }

  private val standInReader: Json.Reader[LockStandIn] =
    BuildManifest.obj("stand-in") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "stand-in",
          Set("version", "evidence")
        )
        version <- from.field[Version]("version")
        evidence <- from.field[StandInEvidence]("evidence")(using
          evidenceReader
        )
      } yield LockStandIn(version, evidence)
    }

  private def standInsOf(
      from: Json.Reader.FromObj,
      name: Name,
      version: Version
  ): Result[List[LockStandIn]] =
    from
      .field[List[LockStandIn]]("stands_in_for")(using
        Json.Reader.listReader(using standInReader)
      )
      .flatTap(_.traverse_ { standIn =>
        DeclaredReleases.checkStandIn(name, version, standIn.version).leftMap {
          error =>
            (error.message, from.j, from.path.key("stands_in_for"))
        }
      })

  private val wantedFields = Set("name", "version", "uris", "hashes")

  private val wantedReader: Json.Reader[WantedLibrary] =
    BuildManifest.obj("wanted library") { from =>
      for {
        _ <- BuildManifest.onlyFields(from, "wanted library", wantedFields)
        name <- from.field[Name]("name")(using BuildManifest.libraryName)
        version <- from.field[Version]("version")
        uriList <- from.field[List[String]]("uris")(using stringList)
        uris <- NonEmptyList
          .fromList(uriList)
          .toRight(
            ("expected at least one URI", from.j, from.path.key("uris"))
          )
        hashes <- from.optional[List[Algo.WithAlgo[HashValue]]]("hashes")
      } yield WantedLibrary(name, version, uris, hashes.getOrElse(Nil))
    }

  /** One release is selected for each key, so a request names a key once. */
  private def byKey(
      from: Json.Reader.FromObj,
      field: String,
      wanted: List[WantedLibrary]
  ): Result[SortedMap[LockKey, WantedLibrary]] =
    wanted.foldLeftM(SortedMap.empty[LockKey, WantedLibrary]) { (seen, next) =>
      seen.get(next.key) match {
        case None        => Right(seen.updated(next.key, next))
        case Some(first) =>
          Left(
            (
              s"${next.name.name} is wanted as both ${first.version.render} and " +
                s"${next.version.render}: one release is selected for each major version, " +
                "so keep the newer",
              from.j,
              from.path.key(field)
            )
          )
      }
    }

  /** The request a lock is made from: `{"schema_version": 1, "libraries":
    * [{"name", "version", "uris", "hashes"}]}`, where `hashes` may be left out.
    */
  val wantedListReader: Json.Reader[SortedMap[LockKey, WantedLibrary]] =
    BuildManifest.obj("wanted libraries") { from =>
      for {
        _ <- BuildManifest.version1(from)
        _ <- BuildManifest.onlyFields(
          from,
          "wanted libraries",
          Set("schema_version", "libraries")
        )
        libraries <- from.field[List[WantedLibrary]]("libraries")(using
          Json.Reader.listReader(using wantedReader)
        )
        wanted <- byKey(from, "libraries", libraries)
      } yield wanted
    }

  /** The values of an object whose keys must be the keys of its values. */
  private def keyed[A](
      from: Json.Reader.FromObj,
      field: String,
      reader: Json.Reader[A]
  )(keyOf: A => LockKey): Result[SortedMap[LockKey, A]] =
    from.j.getOrNull(field) match {
      case Json.JObject(items) =>
        val path = from.path.key(field)
        items.foldLeftM(SortedMap.empty[LockKey, A]) {
          case (seen, (text, json)) =>
            reader.read(path.key(text), json).flatMap { value =>
              val key = keyOf(value)
              if (key.text != text)
                Left((s"entry '$text' holds ${key.text}", json, path.key(text)))
              else if (seen.contains(key))
                Left((s"repeated entry '$text'", json, path.key(text)))
              else Right(seen.updated(key, value))
            }
        }
      case other =>
        Left((s"expected an object of $field", other, from.path.key(field)))
    }

  private val keyReader: Json.Reader[List[String]] = stringList

  private def digestsOf(from: Json.Reader.FromObj): Result[LibraryDigests] =
    (
      from.field[HashValue[Algo.Blake3]]("blake3")(using
        hexReader[Algo.Blake3]
      ),
      from.field[HashValue[Algo.Sha256]]("sha256")(using hexReader[Algo.Sha256])
    ).mapN(LibraryDigests(_, _))

  private val coreReader: Json.Reader[LockedCore] =
    BuildManifest.obj("locked core") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "locked core",
          Set("key", "name", "version", "sha256", "blake3", "stands_in_for")
        )
        name <- from.field[Name]("name")(using BuildManifest.libraryName)
        version <- from.field[Version]("version")
        digests <- digestsOf(from)
        standsInFor <- standInsOf(from, name, version)
        core = LockedCore(name, version, digests, standsInFor)
        key <- from.field[String]("key")
        _ <- Either.cond(
          key == core.key.text,
          (),
          (s"the core's key is ${core.key.text}", from.j, from.path.key("key"))
        )
      } yield core
    }

  /** A library's entry. The keys its edges name are read as text here and
    * resolved against the whole lock by [[lockReader]].
    */
  final private case class RawLibrary(
      name: Name,
      version: Version,
      digests: LibraryDigests,
      uris: List[String],
      exports: List[String],
      deps: List[String],
      standsInFor: List[LockStandIn]
  ) {
    def key: LockKey = LockKey.of((name, version))
  }

  private val libraryReader: Json.Reader[RawLibrary] =
    BuildManifest.obj("locked library") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "locked library",
          Set(
            "name",
            "version",
            "sha256",
            "blake3",
            "uris",
            "exports",
            "deps",
            "stands_in_for"
          )
        )
        name <- from.field[Name]("name")(using BuildManifest.libraryName)
        version <- from.field[Version]("version")
        digests <- digestsOf(from)
        uris <- from.field[List[String]]("uris")(using stringList)
        exports <- from.field[List[String]]("exports")(using keyReader)
        deps <- from.field[List[String]]("deps")(using keyReader)
        standsInFor <- standInsOf(from, name, version)
      } yield RawLibrary(
        name,
        version,
        digests,
        uris,
        exports,
        deps,
        standsInFor
      )
    }

  val lockReader: Json.Reader[LibraryLock] =
    BuildManifest.obj("library lock") { from =>
      for {
        _ <- BuildManifest.version1(from)
        _ <- BuildManifest.onlyFields(
          from,
          "library lock",
          Set("schema_version", "wanted", "core", "libraries")
        )
        wanted <- keyed(from, "wanted", wantedReader)(_.key)
        core <- from.optional[LockedCore]("core")(using coreReader)
        raw <- keyed(from, "libraries", libraryReader)(_.key)
        // An edge names a library of this lock or its core, by key.
        known = raw.keysIterator.map(key => key.text -> key).to(SortedMap) ++
          core.map(locked => locked.key.text -> locked.key)
        libraries <- raw.toList.traverse { case (key, library) =>
          def resolved(
              field: String,
              texts: List[String]
          ): Result[List[LockKey]] =
            texts.traverse { text =>
              known
                .get(text)
                .toRight(
                  (
                    s"${key.text} names '$text', which this lock does not hold",
                    from.j,
                    from.path.key("libraries").key(key.text).key(field)
                  )
                )
            }
          (resolved("exports", library.exports), resolved("deps", library.deps))
            .mapN { (exports, deps) =>
              key -> LockedLibrary(
                library.name,
                library.version,
                library.digests,
                library.uris,
                exports,
                deps,
                library.standsInFor
              )
            }
        }
      } yield LibraryLock(wanted, core, libraries.to(SortedMap))
    }
}
