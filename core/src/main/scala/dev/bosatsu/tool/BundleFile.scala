package dev.bosatsu.tool

import cats.syntax.all.*
import com.monovore.decline.Opts
import dev.bosatsu.{Json, PlatformIO}
import dev.bosatsu.edn.Edn
import dev.bosatsu.matchless.Bundle

object BundleFile {
  enum FileType derives CanEqual {
    case Edn, Json
  }

  /** Read a serialized bundle without requiring a filesystem or a host. */
  def read(format: FileType, text: String): Either[String, Bundle] =
    parse(format, text).flatMap(Bundle.read)

  def parse(format: FileType, text: String): Either[String, Edn] =
    format match {
      case FileType.Edn =>
        Edn.parseAll(text).left.map(e => s"invalid EDN at offset ${e.failedAtOffset}")
      case FileType.Json =>
        Json.strictParserFile.parseAll(text)
          .left.map(e => s"invalid JSON at offset ${e.failedAtOffset}")
          .flatMap(ShowEdn.jsonToEdn)
    }

  val fileType: Opts[Option[FileType]] =
    Opts.flag("edn", "use EDN for the bundle (default except for .json)").as(FileType.Edn)
      .orElse(Opts.flag("json", "use the JSON projection of the bundle (default for .json)").as(FileType.Json))
      .orNone

  def encoding[F[_], P](platform: PlatformIO[F, P], path: P, explicit: Option[FileType]): FileType =
    explicit.getOrElse {
      if (platform.hasExtension(".json")(path)) FileType.Json else FileType.Edn
    }
}
