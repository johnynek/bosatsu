package dev.bosatsu.tool_command

import cats.data.NonEmptyList
import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{
  CompileOptions,
  LocationMap,
  PackageSignatures,
  Par,
  PlatformIO
}
import dev.bosatsu.graph.CanPromise
import dev.bosatsu.tool.{
  CliException,
  CompilerApi,
  InterfaceLabels,
  LibraryInspection,
  Output,
  PackageBindings,
  PackageResolver,
  ToolchainManifest
}
import scala.collection.immutable.{SortedMap, SortedSet}

object CompilePackagesCommand {
  private def scopedCompilation[F[_], Path](
      platform: PlatformIO[F, Path],
      sources: NonEmptyList[PackageResolver.SourceFile[F, Path]],
      interfacePaths: List[Path],
      labels: SortedMap[Path, String],
      inputs: ImportedScopeInputs[Path],
      labelMap: Option[Path],
      sourcesOnDisk: List[Path],
      packagesOut: Path,
      sigOut: Path,
      strict: Boolean,
      roles: Option[PackageSignatures.InterfaceRoles[Path]],
      color: LocationMap.Colorize
  )(using Par.EC): F[Output[Path]] = {
    import platform.{moduleIOMonad, pathOrdering, showPath}
    given CanPromise[F] = platform.canPromiseF

    for {
      rawScopeMap <- PackageBindings.read(
        platform,
        inputs.scopeMap,
        interfacePaths
      )
      scopeMap = rawScopeMap.copy(imports = rawScopeMap.imports.map {
        case (identity, imported) =>
          val label = labels.get(imported.signature.path)
          identity -> imported.copy(signature =
            imported.signature.copy(label = label)
          )
      })
      dependencyContext <- LibraryInspection.readDependencyContext(
        platform,
        inputs.dependencyContext
      )
      toolchain <- ToolchainManifest.read(platform, inputs.toolchainManifest)
      inputPaths =
        sourcesOnDisk ::: interfacePaths ::: labelMap.toList ::: inputs.files :::
          dependencyContext.libraries.map(_.path) :::
          scopeMap.imports.valuesIterator.map(_.exposuresPath).toList
      _ <- OutputPathChecks.checkOutputFiles(
        platform,
        inputPaths,
        List(packagesOut, sigOut)
      )
      imported <- LibraryInspection.loadImportedInputs(
        platform,
        scopeMap,
        dependencyContext,
        toolchain
      )
      importedPaths = SortedSet.from(
        scopeMap.imports.valuesIterator.map(_.signature.path)
      )
      localPaths = interfacePaths.filterNot(importedPaths.contains)
      localBundles <- localPaths.traverse { path =>
        for {
          bundle <- platform.readInterfaceBundle(path).adaptError {
            case error =>
              CliException.Basic(
                showPath
                  .show(path) + s": cannot read signature: ${error.getMessage}"
              )
          }
        } yield PackageSignatures.Input(path, labels.get(path)) -> bundle
      }
      tryPlan <- platform.canPromiseF.compute(
        CompilerApi.prepareScopedCompilation(
          sources,
          scopeMap,
          imported,
          localBundles,
          builtinPredef = true
        )
      )
      plan <- moduleIOMonad.fromTry(tryPlan)
      group <- CompilerApi.compileScopedWithSignatures(
        platform,
        sources,
        plan,
        strict,
        roles,
        color,
        CompileOptions.Default,
        None
      )
    } yield Output.PackageGroup(group, packagesOut, sigOut): Output[Path]
  }

  def opts[F[_], Path](platform: PlatformIO[F, Path]): Opts[F[Output[Path]]] = {
    import platform.{moduleIOMonad, pathArg, pathOrdering}
    Opts.subcommand(
      "compile-packages",
      "compile a group of explicit sources for a build"
    ) {
      val sources =
        Opts.options[Path]("src", "Bosatsu source file (repeatable)")
      val directInterfaces = Opts
        .options[Path]("direct-interface", "dependency signature (repeatable)")
        .orEmpty
      val implicitInterfaces = Opts
        .options[Path](
          "implicit-interface",
          "signature available only through exposures (repeatable)"
        )
        .orEmpty
      val exportedInterfaces = Opts
        .options[Path](
          "exported-interface",
          "input signature the group exposes (repeatable)"
        )
        .orEmpty
      val checkExports = Opts
        .flag(
          "check-exports",
          "check the complete set of exported interfaces, even when empty"
        )
        .orFalse
      val labelMap = Opts
        .option[Path](
          "interface-labels",
          "JSON map of declared signature files to labels"
        )
        .orNone
      val strict = Opts
        .flag(
          "error-unused-interfaces",
          "reject any unused direct interface file"
        )
        .orFalse
      val packagesOut =
        Opts.option[Path]("packages-out", "compiled implementation bundle")
      val sigOut = Opts.option[Path]("sig-out", "public package signature")
      val scopedInputs = ImportedScopeInputs.opts[Path]("scoped compilation")

      val interfaces = (
        directInterfaces,
        implicitInterfaces,
        exportedInterfaces,
        checkExports
      ).tupled
      (sources, interfaces, labelMap, strict, packagesOut, sigOut, scopedInputs)
        .mapN {
          (
              srcs,
              inputs,
              labelsPath,
              errorUnused,
              packagesPath,
              signaturePath,
              scoped
          ) =>
            platform.withEC {
              val color = LocationMap.Colorize.None
              val sourcePaths =
                NonEmptyList.fromListUnsafe(SortedSet.from(srcs.toList).toList)
              val sourcePathList = sourcePaths.toList
              val (deps, inherited, exports, exact) = inputs
              val direct = SortedSet.from(deps)
              val available = direct ++ inherited
              val paths = available.toList
              val exported = SortedSet.from(exports)
              // Old file-command callers pass the whole closure as direct.
              // The first role-specific flag opts in to import-only deps.
              val roles =
                Option.when(exact || exports.nonEmpty || inherited.nonEmpty) {
                  PackageSignatures.InterfaceRoles(
                    direct,
                    Option.when(exact || exports.nonEmpty)(exported)
                  )
                }
              val unavailable = exported -- available
              for {
                _ <- moduleIOMonad.raiseWhen(unavailable.nonEmpty)(
                  CliException.Basic(
                    unavailable.iterator
                      .map { path =>
                        s"unused exported interface ${platform.showPath.show(path)}: expected a direct or implicit interface"
                      }
                      .mkString("\n")
                  )
                )
                loaded <- CompilerApi.loadSources(
                  platform,
                  sourcePaths,
                  PackageResolver.ExplicitOnly(),
                  color
                )
                _ <- moduleIOMonad.raiseWhen(
                  loaded.exists(_.packageName.isPredef)
                )(
                  CliException.Basic(
                    "Bosatsu/Predef is implicit in compile-packages"
                  )
                )
                labels <- labelsPath.fold(
                  moduleIOMonad.pure(SortedMap.empty[Path, String])
                )(
                  InterfaceLabels.read(platform, _, paths)
                )
                output <- scoped match {
                  case Some(inputs) =>
                    scopedCompilation(
                      platform,
                      loaded,
                      paths,
                      labels,
                      inputs,
                      labelsPath,
                      sourcePathList,
                      packagesPath,
                      signaturePath,
                      errorUnused,
                      roles,
                      color
                    )
                  case None =>
                    for {
                      _ <- OutputPathChecks.checkOutputFiles(
                        platform,
                        sourcePathList ::: paths ::: labelsPath.toList,
                        List(packagesPath, signaturePath)
                      )
                      group <- CompilerApi.compileWithSignatures(
                        platform,
                        loaded,
                        paths.map(path => path -> labels.get(path)),
                        Nil,
                        useExplicitPredef = false,
                        errorUnusedInterfaces = errorUnused,
                        roles = roles,
                        color,
                        CompileOptions.Default,
                        None
                      )
                    } yield Output.PackageGroup(
                      group,
                      packagesPath,
                      signaturePath
                    ): Output[Path]
                }
              } yield output
            }
        }
    }
  }
}
