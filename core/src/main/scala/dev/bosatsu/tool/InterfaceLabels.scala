package dev.bosatsu.tool

import cats.syntax.all._
import dev.bosatsu.{Json, PlatformIO}
import scala.collection.immutable.{SortedMap, SortedSet}

/** A label map annotates the declared input files. Paths in JSON never
  * introduce new file reads and labels never participate in inference keys.
  *
  * `compile-packages --interface-labels` lists signatures under `interfaces`;
  * `emit-c --implementation-labels` lists bundles under `implementations`.
  */
private[bosatsu] object InterfaceLabels {
  final private case class Entry(path: String, label: String)

  final private case class Kind(field: String, noun: String)
  private val Interfaces = Kind("interfaces", "interface")
  private val Implementations = Kind("implementations", "implementation")

  private def reader(kind: Kind): Json.Reader[List[Entry]] = {
    given Json.Reader[Entry] =
      BuildManifest.obj(s"${kind.noun} attribution") { from =>
        (
          from.field[String]("path")(using BuildManifest.nonEmpty),
          from.field[String]("label")(using BuildManifest.nonEmpty)
        ).mapN(Entry(_, _))
      }
    BuildManifest.obj(s"${kind.noun} label map") { from =>
      BuildManifest.version1(from) *> from.field[List[Entry]](kind.field)
    }
  }

  private def readKind[F[_], P](
      platform: PlatformIO[F, P],
      kind: Kind,
      file: P,
      declared: List[P]
  ): F[SortedMap[P, String]] = {
    import platform.{moduleIOMonad, pathOrdering, showPath}
    val inputs = SortedSet.from(declared)
    BuildManifest.read(platform, file, reader(kind)).flatMap { entries =>
      val result = entries
        .foldM(SortedMap.empty[P, String]) { (labels, entry) =>
          platform
            .path(entry.path)
            .toEither
            .leftMap(_.toList.mkString(", "))
            .flatMap { path =>
              if (!inputs(path))
                Left(show"undeclared ${kind.noun} $path (${entry.label})")
              else if (labels.contains(path))
                Left(show"duplicate entry for ${kind.noun} $path")
              else Right(labels.updated(path, entry.label))
            }
        }
        .flatMap { labels =>
          val missing = declared.filterNot(labels.contains)
          Either.cond(
            missing.isEmpty,
            labels,
            show"missing labels for: ${missing.map(_.show).sorted.mkString(", ")}"
          )
        }
      moduleIOMonad.fromEither(
        result.leftMap(msg =>
          CliException.Basic(show"invalid ${kind.noun} label map $file: $msg")
        )
      )
    }
  }

  def read[F[_], P](
      platform: PlatformIO[F, P],
      file: P,
      declared: List[P]
  ): F[SortedMap[P, String]] =
    readKind(platform, Interfaces, file, declared)

  def readImplementations[F[_], P](
      platform: PlatformIO[F, P],
      file: P,
      declared: List[P]
  ): F[SortedMap[P, String]] =
    readKind(platform, Implementations, file, declared)
}
