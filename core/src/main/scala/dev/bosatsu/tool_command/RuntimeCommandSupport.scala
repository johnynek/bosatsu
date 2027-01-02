package dev.bosatsu.tool_command

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.LocationMap.Colorize
import dev.bosatsu.tool.{
  CommandSupport,
  MainIdentifier,
  PackageResolver,
  PathGen
}
import dev.bosatsu.{
  CompileOptions,
  Package,
  PackageMap,
  PackageName,
  Par,
  PlatformIO
}
import dev.bosatsu.tool.CompilerApi

object RuntimeCommandSupport {
  def packMap[F[_], Path](
      platformIO: PlatformIO[F, Path],
      srcs: PathGen[F, Path],
      includes: PathGen[F, Path],
      packageResolver: PackageResolver[F, Path],
      publicDependencies: List[Path],
      privateDependencies: List[Path],
      compileCacheDirOpt: Option[Path],
      compileOptions: CompileOptions,
      commandName: String,
      mainIdentifiers: List[MainIdentifier[Path]],
      outputs: List[Path],
      errColor: Colorize
  )(implicit
      ec: Par.EC
  ): F[(PackageMap.Typed[Any], List[(Path, PackageName)])] = {
    import platformIO.moduleIOMonad

    for {
      inputs <- srcs.read
      includePaths <- includes.read
      inputsWithMain = MainIdentifier.addAnyAbsent(mainIdentifiers, inputs)(
        using platformIO.pathOrdering
      )
      _ <- moduleIOMonad.whenA(outputs.nonEmpty) {
        val declared = inputsWithMain ::: includePaths ::: publicDependencies ::: privateDependencies
        OutputPathChecks.checkOutputFiles(platformIO, declared, outputs)
      }
      standalone <- platformIO.readStandalonePackages(includePaths)
      (decoded, compilerPredef) = standalone
      includePackages = if (compilerPredef) PackageMap.predefCompiled :: decoded else decoded
      depLibraries <- CommandSupport.readDepLibraries(
        platformIO,
        publicDependencies,
        privateDependencies
      )
      depInterfaces = CommandSupport.dependencyInterfaces(depLibraries)
      depPackageList = CommandSupport.dependencyPackages(depLibraries)
      sourceWithNames <-
        if (
          includePackages.isEmpty && depPackageList.isEmpty && inputsWithMain.isEmpty
        )
          CommandSupport.noInputs(platformIO, commandName)
        else {
          NonEmptyList.fromList(inputsWithMain) match {
            case None =>
              moduleIOMonad.pure(
                (PackageMap.empty, List.empty[(Path, PackageName)])
              )
            case Some(srcNel) =>
              val baseIfaces =
                includePackages.map(Package.interfaceOf(_)) ::: depInterfaces
              CompilerApi
                .typeCheck(
                  platformIO,
                  srcNel,
                  baseIfaces,
                  errColor,
                  packageResolver,
                  compileOptions,
                  compileCacheDirOpt
                )
                .map { case (pm, names) =>
                  (PackageMap.toAnyTyped(pm), names.toList)
                }
          }
        }
      (srcPacks, names) = sourceWithNames
      // Published core libraries can carry a private copy of Predef. When
      // compiling sources or loading a bundle that uses the compiler Predef,
      // use that implementation once. An explicit dependency interface and
      // all other duplicate owners still go through the usual checks.
      runtimeDeps =
        if (
          (compilerPredef || srcPacks.toMap.contains(PackageName.PredefName)) &&
          !depInterfaces.exists(_.name.isPredef)
        ) depPackageList.filterNot(_.name.isPredef)
        else depPackageList
      allPacks =
        includePackages ::: runtimeDeps ::: srcPacks.toMap.values.toList
      _ <- CommandSupport.ensureDistinctPackages(
        platformIO,
        allPacks,
        "runtime inputs and dependencies"
      )
    } yield (PackageMap.fromIterable(allPacks), names)
  }
}
