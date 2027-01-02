package dev.bosatsu.tool_command

import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{CompileOptions, EntryPoints, LocationMap}
import dev.bosatsu.codegen.{MatchlessTranspiler, Transpiler}
import dev.bosatsu.codegen.clang.ClangTranspiler
import dev.bosatsu.codegen.python.PythonTranspiler
import dev.bosatsu.tool.{CommonOpts, Output}
import dev.bosatsu.PlatformIO

object TranspileCommand {
  // Python and C render every package they are given. A bundle looks for
  // tests and mains only in the source inputs, so it also needs their names.
  private enum Target[F[_], Path] {
    case Code(transpiler: Transpiler.Optioned[F, Path])
    case Bundle(args: MatchlessTranspiler.Arguments[F, Path])

    def entryPoints: EntryPoints = this match {
      case Code(transpiler) => transpiler.entryPoints
      case Bundle(args)     => MatchlessTranspiler.entryPoints(args)
    }
  }

  def opts[F[_], Path](
      platformIO: PlatformIO[F, Path],
      commonOpts: CommonOpts[F, Path]
  ): Opts[F[Output[Path]]] = {
    import platformIO.moduleIOMonad
    import LocationMap.Colorize

    val targetOpt: Opts[F[Target[F, Path]]] =
      PythonTranspiler
        .opts(platformIO)
        .orElse(ClangTranspiler.opts(platformIO))
        .map(_.map(Target.Code(_)))
        .orElse(
          MatchlessTranspiler
            .opts(platformIO)
            .map(args => moduleIOMonad.pure(Target.Bundle(args)))
        )

    val transpileOpt = (
      commonOpts.sourcePathOpts,
      commonOpts.includePathOpts,
      commonOpts.packageResolverOpts,
      commonOpts.publicDependencyOpts,
      commonOpts.privateDependencyOpts,
      commonOpts.compileCacheDirOpt,
      Colorize.optsConsoleDefault,
      targetOpt
    ).mapN {
      (
          srcs,
          includes,
          packageResolver,
          publicDependencies,
          privateDependencies,
          compileCacheDirOpt,
          errColor,
          loadTarget
      ) =>
        platformIO.withEC {
          for {
            target <- loadTarget
            (packs, inputs) <- RuntimeCommandSupport.packMap(
              platformIO,
              srcs,
              includes,
              packageResolver,
              publicDependencies,
              privateDependencies,
              compileCacheDirOpt,
              CompileOptions.Default.retaining(target.entryPoints),
              "transpile",
              Nil,
              errColor
            )
            data <- target match {
              case Target.Code(transpiler) => transpiler.renderAll(packs)
              case Target.Bundle(args)     =>
                MatchlessTranspiler.renderFiles(packs, inputs.map(_._2), args)
            }
          } yield (Output.TranspileOut(data): Output[Path])
        }
    }

    Opts.subcommand("transpile", "transpile bosatsu into another language")(
      transpileOpt
    )
  }
}
