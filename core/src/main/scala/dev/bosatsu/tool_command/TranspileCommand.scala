package dev.bosatsu.tool_command

import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{CompileOptions, EntryPoints, PackageMap, PackageName, Par, PlatformIO}
import dev.bosatsu.LocationMap.Colorize
import dev.bosatsu.codegen.clang.ClangTranspiler
import dev.bosatsu.codegen.python.PythonTranspiler
import dev.bosatsu.tool.{CommonOpts, Output}
import org.typelevel.paiges.Doc

object TranspileCommand {
  def opts[F[_], P](
      platform: PlatformIO[F, P],
      common: CommonOpts[F, P]
  ): Opts[F[Output[P]]] = {
    val targets = PythonTranspiler.opts(platform).orElse(ClangTranspiler.opts(platform))
    Opts.subcommand("transpile", "transpile bosatsu into another language") {
      fromSources(platform, common, "transpile", targets)(_.entryPoints, _ => Nil) {
        (target, packs, _) => target.renderAll(packs)
      }
    }
  }

  // Bundle discovery needs the explicit source names. Includes and library
  // dependencies can provide definitions without contributing entry points.
  private[tool_command] def fromSources[F[_], P, A](
      platformIO: PlatformIO[F, P],
      commonOpts: CommonOpts[F, P],
      command: String,
      targetOpt: Opts[F[A]]
  )(entries: A => EntryPoints, outputs: A => List[P])(
      render: Par.EC ?=> (A, PackageMap.Typed[Any], List[(P, PackageName)]) => F[List[(P, Doc)]]
  ): Opts[F[Output[P]]] = {
    import platformIO.moduleIOMonad
    (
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
              CompileOptions.Default.retaining(entries(target)),
              command,
              Nil,
              outputs(target),
              errColor
            )
            data <- render(target, packs, inputs)
          } yield (Output.TranspileOut(data): Output[P])
        }
    }
  }
}
