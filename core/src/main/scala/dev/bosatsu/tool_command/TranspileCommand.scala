package dev.bosatsu.tool_command

import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{CompileOptions, LocationMap}
import dev.bosatsu.codegen
import dev.bosatsu.tool.{CommonOpts, Output}
import dev.bosatsu.PlatformIO

object TranspileCommand {
  def opts[F[_], Path](
      platformIO: PlatformIO[F, Path],
      commonOpts: CommonOpts[F, Path]
  ): Opts[F[Output[Path]]] = {
    import platformIO.moduleIOMonad
    import LocationMap.Colorize

    val transOpt =
      codegen.python.PythonTranspiler
        .opts(platformIO)
        .orElse(codegen.clang.ClangTranspiler.opts(platformIO))
        .orElse(codegen.MatchlessTranspiler.opts(platformIO))

    val transpileOpt = (
      commonOpts.sourcePathOpts,
      commonOpts.includePathOpts,
      commonOpts.packageResolverOpts,
      commonOpts.publicDependencyOpts,
      commonOpts.privateDependencyOpts,
      commonOpts.compileCacheDirOpt,
      Colorize.optsConsoleDefault,
      transOpt
    ).mapN {
      (
          srcs,
          includes,
          packageResolver,
          publicDependencies,
          privateDependencies,
          compileCacheDirOpt,
          errColor,
          loadGenerator
      ) =>
        platformIO.withEC {
          for {
            generator <- loadGenerator
            (packs, inputs) <- RuntimeCommandSupport.packMap(
              platformIO,
              srcs,
              includes,
              packageResolver,
              publicDependencies,
              privateDependencies,
              compileCacheDirOpt,
              CompileOptions.Default.retaining(generator.entryPoints),
              "transpile",
              Nil,
              errColor
            )
            data <- generator.renderFiles(packs, inputs)
          } yield (Output.TranspileOut(data): Output[Path])
        }
    }

    Opts.subcommand("transpile", "transpile bosatsu into another language")(
      transpileOpt
    )
  }
}
