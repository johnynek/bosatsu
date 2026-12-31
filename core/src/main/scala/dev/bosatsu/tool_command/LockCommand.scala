package dev.bosatsu.tool_command

import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{Bytes, PlatformIO}
import dev.bosatsu.library.{LibraryLock, LibraryLocker}
import dev.bosatsu.tool.{BuildManifest, CliException, ExitCode, Output}
import org.typelevel.paiges.Doc

/** Select one release for each library name and major version that the wanted
  * libraries reach, and write the lock a build downloads them from.
  */
object LockCommand {

  /** What to do with the lock that was worked out. */
  private enum Mode derives CanEqual {
    case Write
    case Check
  }

  def opts[F[_], Path](platform: PlatformIO[F, Path]): Opts[F[Output[Path]]] = {
    import platform.{moduleIOMonad, pathArg, showPath}

    val deps = Opts.option[Path](
      "deps",
      "JSON list of the wanted libraries: name, version, uris and, optionally, hashes"
    )
    val lock = Opts.option[Path]("lock", "the lock file to write or check")
    val coreLibrary = Opts
      .option[Path](
        "core-library",
        "the core library file the toolchain supplies; it is not downloaded or selected"
      )
      .orNone
    val casDir = Opts
      .option[Path](
        "cas_dir",
        "directory that keeps downloaded libraries by hash (default: a temporary directory)"
      )
      .orNone
    val mode = Opts
      .flag(
        "check",
        "write nothing, and fail unless the lock file is already what would be written"
      )
      .orFalse
      .map(if (_) Mode.Check else Mode.Write)

    Opts.subcommand(
      "lock",
      "select library releases by major version and write a lock of their URIs and hashes"
    ) {
      (deps, lock, coreLibrary, casDir, mode).mapN {
        (depsPath, lockPath, corePath, casPath, lockMode) =>
          def locked(store: Path): F[Bytes] =
            for {
              wanted <- BuildManifest.read(
                platform,
                depsPath,
                LibraryLock.wantedListReader
              )
              exists <- platform.fileExists(lockPath)
              previous <-
                if (exists)
                  // What the lock holds is kept trusted, so one that cannot
                  // be read is not replaced as if there were none.
                  BuildManifest
                    .read(platform, lockPath, LibraryLock.lockReader)
                    .map(Some(_))
                    .adaptError { case error =>
                      CliException.Basic(
                        show"$lockPath is not a lock this command wrote; delete it to lock " +
                          show"afresh: ${error.getMessage}",
                        ExitCode.Error
                      )
                    }
                else moduleIOMonad.pure(None)
              result <- LibraryLocker.lock(
                platform,
                LibraryLocker.Request(wanted, corePath, previous, store)
              )
              selected <- moduleIOMonad.fromEither(
                result.leftMap[Throwable](error =>
                  CliException.Basic(error.message, ExitCode.Error)
                )
              )
            } yield Bytes.fromUTF8String(selected.render)

          val made =
            casPath.fold(platform.withTempPrefix("lock")(locked))(locked)
          lockMode match {
            case Mode.Write =>
              // First, so that an input given as the lock is reported as
              // that, and not as a lock that cannot be read.
              OutputPathChecks
                .checkOutputFiles(
                  platform,
                  depsPath :: corePath.toList,
                  List(lockPath)
                ) *>
                made.map(bytes =>
                  Output.AtomicFileSet(List(lockPath -> bytes)): Output[Path]
                )
            case Mode.Check =>
              made.flatMap { bytes =>
                platform.readBytes(lockPath).attempt.flatMap {
                  case Right(current) if current.sameBytes(bytes) =>
                    moduleIOMonad.pure(
                      Output.Basic(
                        Doc.text(show"$lockPath is up to date"),
                        None
                      ): Output[Path]
                    )
                  case _ =>
                    moduleIOMonad.raiseError[Output[Path]](
                      CliException.Basic(
                        show"$lockPath is not the lock of the wanted libraries: lock again",
                        ExitCode.Error
                      )
                    )
                }
              }
          }
      }
    }
  }
}
