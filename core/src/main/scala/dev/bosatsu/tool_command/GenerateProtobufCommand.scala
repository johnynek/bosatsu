package dev.bosatsu.tool_command

import cats.syntax.all._
import com.google.protobuf.descriptor.FileDescriptorSet
import com.monovore.decline.Opts
import dev.bosatsu.{Bytes, PlatformIO}
import dev.bosatsu.protobuf.CodeGenerator
import dev.bosatsu.tool.{CliException, Output}
import scala.collection.immutable.SortedSet
import scala.util.Try

/** Generate only the direct descriptor's sources. Output paths are explicit
  * action outputs, never paths supplied by an input descriptor.
  */
object GenerateProtobufCommand {
  def opts[F[_], P](platform: PlatformIO[F, P]): Opts[F[Output[P]]] = {
    import platform.{moduleIOMonad, pathArg, pathOrdering, showPath}

    def read(path: P): F[FileDescriptorSet] =
      (for {
        bytes <- platform.readBytes(path)
        parsed <- platform.canPromiseF.compute(
          Try(FileDescriptorSet.parseFrom(bytes.unsafeReadOnlyView))
        )
        set <- moduleIOMonad.fromTry(parsed)
      } yield set).adaptError { case err =>
        CliException.Basic(
          show"cannot read descriptor set $path: ${err.getMessage}"
        )
      }

    val direct =
      Opts.option[P]("descriptor-set", "direct proto_library descriptor set")
    val dependencies = Opts
      .options[P](
        "dependency-descriptor-set",
        "descriptor sets of transitive dependencies (repeatable)"
      )
      .orEmpty
    val outputs = Opts.options[P](
      "out",
      "one output per direct file, in proto import path order"
    )
    Opts.subcommand(
      "generate-protobuf",
      "generate Bosatsu sources from proto3 descriptors"
    ) {
      (direct, dependencies, outputs).mapN { (input, deps, paths) =>
        val dests = paths.toList
        val inputs = SortedSet.from(deps)(using pathOrdering).excl(input).toList
        for {
          _ <- OutputPathChecks.checkOutputFiles(
            platform,
            input :: inputs,
            dests
          )
          root <- read(input)
          others <- inputs.traverse(read)
          result <- platform.canPromiseF.compute(
            Try(
              CodeGenerator.generateFiles(
                root.file.toVector,
                others.iterator.flatMap(_.file).toVector
              )
            )
          )
          generated <- moduleIOMonad.fromTry(result).adaptError { case err =>
            CliException.Basic(
              show"cannot generate protobuf sources for $input: ${err.getMessage}"
            )
          }
          files <- moduleIOMonad.fromEither(
            generated.leftMap(errors =>
              CliException.Basic(errors.mkString_("\n"))
            )
          )
          _ <- moduleIOMonad.raiseWhen(files.size != dests.size)(
            CliException.Basic(
              show"$input contains ${files.size} direct files, output count was ${dests.size}"
            )
          )
        } yield {
          val contents = dests.zip(files).map { case (path, file) =>
            path -> Bytes.fromUTF8String(file.content)
          }
          Output.AtomicFileSet(contents): Output[P]
        }
      }
    }
  }
}
