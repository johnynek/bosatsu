package dev.bosatsu.tool_command

import cats.data.NonEmptyList
import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.LocationMap
import dev.bosatsu.codegen.Transpiler
import dev.bosatsu.tool.{
  CommandSupport,
  CommonOpts,
  CompilerApi,
  MarkdownDoc,
  Output
}
import dev.bosatsu.{CompileOptions, Package, PackageName, PlatformIO}

object DocCommand {
  def opts[F[_], Path](
      platformIO: PlatformIO[F, Path],
      commonOpts: CommonOpts[F, Path]
  ): Opts[F[Output[Path]]] = {
    import platformIO.{moduleIOMonad, pathArg}
    import LocationMap.Colorize

    val docOpt = (
      commonOpts.sourcePathOpts,
      commonOpts.interfacePathOpts,
      commonOpts.includePathOpts,
      commonOpts.packageResolverOpts,
      commonOpts.publicDependencyOpts,
      commonOpts.privateDependencyOpts,
      commonOpts.compileCacheDirOpt,
      Transpiler.outDir[Path],
      Opts
        .flag(
          "include_predef",
          help = "include Bosatsu/Predef in generated docs"
        )
        .orFalse,
      Colorize.optsConsoleDefault
    ).mapN {
      (
          srcs,
          ifaces,
          includes,
          packageResolver,
          publicDependencies,
          privateDependencies,
          compileCacheDirOpt,
          outdir,
          includePredef,
          color
      ) =>
        platformIO.withEC {
          for {
            dependencies <- CommandSupport.readDepLibraries(
              platformIO,
              publicDependencies,
              privateDependencies
            )
            packageBaseUrls <- moduleIOMonad.fromEither(
              CommandSupport.dependencyPackageDocBaseUrls(
                dependencies._1.map(_._2) ::: dependencies._2.map(_._2)
              )
            )
            ifacePaths <- ifaces.read
            parsedIfaces <- platformIO.readInterfaces(ifacePaths)
            includePaths <- includes.read
            includePacks <- platformIO.readPackages(includePaths)
            inputSources <- srcs.read
            inputNel <- NonEmptyList.fromList(inputSources) match {
              case Some(nel) => moduleIOMonad.pure(nel)
              case None      => CommandSupport.noInputs(platformIO, "doc")
            }
            interfaces =
              parsedIfaces :::
                CommandSupport.dependencyInterfaces(dependencies) :::
                includePacks.map(Package.interfaceOf(_))
            checked <- CompilerApi.typeCheck(
              platformIO,
              inputNel,
              interfaces,
              color,
              packageResolver,
              CompileOptions.Default,
              compileCacheDirOpt
            )
            (compiled, sourcePaths) = checked
            compiledPacks = {
              val packs0 = compiled.toMap.values.toList
              if (includePredef) packs0
              else packs0.filterNot(_.name == PackageName.PredefName)
            }
            docs <- MarkdownDoc.generate(
              platformIO,
              compiledPacks,
              interfaces,
              sourcePaths.toList,
              outdir,
              color,
              sourceLinksByPackage = Map.empty,
              packageBaseUrls = packageBaseUrls,
              packageVisibility = Map.empty,
              remoteDocLinksHtml = false
            )
          } yield (Output.TranspileOut(docs): Output[Path])
        }
    }

    Opts.subcommand(
      "doc",
      "generate markdown docs for exported package APIs from source inputs"
    )(docOpt)
  }
}
