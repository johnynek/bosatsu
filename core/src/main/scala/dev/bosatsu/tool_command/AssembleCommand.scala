package dev.bosatsu.tool_command

import _root_.bosatsu.{TypedAst => proto}
import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{PackageName, PlatformIO}
import dev.bosatsu.hashing.{Algo, Hashed}
import dev.bosatsu.library.{
  DecodedLibrary,
  LibConfig,
  Library,
  LibraryDigests,
  Name,
  PreviousLibrary,
  Version
}
import dev.bosatsu.library.LibConfig.PackageFilter
import dev.bosatsu.tool.{CliException, Output}
import org.typelevel.paiges.Doc

object AssembleCommand {
  private def requireFullDependencyLibraries[F[_], Path](
      platformIO: PlatformIO[F, Path],
      visibility: String,
      deps: List[(Path, DecodedLibrary[Algo.Blake3])]
  ): F[Unit] = {
    import platformIO.{moduleIOMonad, showPath}

    val invalid =
      deps.flatMap { case (path, dep) =>
        if (dep.isFullLibrary) Nil
        else (path, dep) :: Nil
      }

    if (invalid.isEmpty) moduleIOMonad.unit
    else {
      val details = Doc.intercalate(
        Doc.hardLine,
        invalid.map { case (path, dep) =>
          val missing = dep.missingInterfaceImplementations.map(_.asString)
          val missingDoc =
            if (missing.isEmpty) Doc.text("(unknown)")
            else Doc.text(missing.mkString(", "))
          Doc.text(
            show"${showPath.show(path)} (${dep.name.name} ${dep.version.render})"
          ) +
            (Doc.line + Doc.text(
              "missing internal packages for exported interfaces:"
            ) +
              (Doc.line + missingDoc).nested(2)).nested(2)
        }
      )

      moduleIOMonad.raiseError(
        CliException(
          show"invalid $visibility dependency libraries",
          Doc.text(
            show"$visibility dependencies must be full .bosatsu_lib files; .bosatsu_ifacelib is not supported for assemble."
          ) + Doc.line + details
        )
      )
    }
  }

  private def depVersionOrError[F[_], Path](
      platformIO: PlatformIO[F, Path],
      dep: proto.LibDependency,
      note: String
  ): F[Version] = {
    import platformIO.moduleIOMonad

    Library.getVersion(dep) match {
      case Some(v) => moduleIOMonad.pure(v)
      case None    =>
        moduleIOMonad.raiseError(
          CliException(
            "missing dependency version",
            Doc.text(
              show"dependency ${dep.name} is missing a version while resolving $note."
            )
          )
        )
    }
  }

  def opts[F[_], Path](
      platformIO: PlatformIO[F, Path]
  ): Opts[F[Output[Path]]] = {
    import platformIO._

    val nameOpt =
      Opts.option[Name]("name", help = "library name")
    val repoUriOpt =
      Opts
        .option[String]("repo_uri", help = "repository URI for this library")
        .withDefault("")
    val versionOpt =
      Opts.option[Version]("version", help = "library version")
    val vcsIdentOpt =
      Opts
        .option[String](
          "vcs_ident",
          help = "version-control identifier embedded in the library"
        )
        .withDefault("")
    val packagePathsOpt =
      Opts
        .options[Path](
          "package",
          help = "compiled package (.bosatsu_package)",
          short = "p"
        )
        .orEmpty
    val exportPackOpt =
      Opts
        .options[PackageName](
          "export_pack",
          help = "package exported from this library"
        )
        .orEmpty
    val privatePackOpt =
      Opts
        .options[PackageName](
          "private_pack",
          help = "package kept internal to this library"
        )
        .orEmpty
    val pubDepsOpt =
      Opts
        .options[Path](
          "pub_dep",
          help = "public dependency library (.bosatsu_lib)"
        )
        .orEmpty
    val privDepsOpt =
      Opts
        .options[Path](
          "priv_dep",
          help = "private dependency library (.bosatsu_lib)"
        )
        .orEmpty
    val prevLibOpt =
      Opts
        .option[Path](
          "previous_lib",
          help = "previous version of this library (.bosatsu_lib)"
        )
        .orNone
    val prevUrisOpt =
      Opts
        .options[String](
          "previous_uri",
          help =
            "URI where the previous version can be fetched, recorded in this library's history (repeatable, needs --previous_lib)"
        )
        .orEmpty
    val defaultMainOpt =
      Opts
        .option[PackageName](
          "default_main",
          help = "default main package for this library"
        )
        .orNone
    val docBaseUrlOpt =
      Opts
        .option[String](
          "doc_base_url",
          help =
            "optional docs base URL used when linking package/type references for this library"
        )
        .orNone
    val outputOpt =
      Opts
        .option[Path](
          "output",
          help =
            "output path for .bosatsu_lib (default: {name}-v{version}.bosatsu_lib)",
          short = "o"
        )
        .orNone

    val args = (
      nameOpt,
      repoUriOpt,
      versionOpt,
      vcsIdentOpt,
      packagePathsOpt,
      exportPackOpt,
      privatePackOpt,
      pubDepsOpt,
      privDepsOpt,
      prevLibOpt,
      prevUrisOpt,
      defaultMainOpt,
      docBaseUrlOpt,
      outputOpt
    )

    Opts.subcommand(
      "assemble",
      "assemble a .bosatsu_lib directly from package files and explicit dependency libraries"
    ) {
      args.mapN {
        (
            name,
            repoUri,
            version,
            vcsIdent,
            packagePaths,
            exportPacks,
            privatePacks,
            pubDepPaths,
            privDepPaths,
            prevLibPath,
            prevUris,
            defaultMain,
            docBaseUrl,
            outputPath
        ) =>
          for {
            _ <-
              if (prevUris.nonEmpty && prevLibPath.isEmpty)
                moduleIOMonad.raiseError[Unit](
                  CliException(
                    "--previous_uri needs --previous_lib",
                    Doc.text(
                      "--previous_uri records where the library given by --previous_lib can be fetched."
                    )
                  )
                )
              else moduleIOMonad.unit
            packs <- readPackages(packagePaths)
            pubDepsWithPath <- pubDepPaths.traverse { path =>
              for {
                lib <- readLibrary(path)
                decLib <- DecodedLibrary.decode(lib)
              } yield (path, decLib)
            }
            _ <- requireFullDependencyLibraries(
              platformIO,
              "public",
              pubDepsWithPath
            )
            privDepsWithPath <- privDepPaths.traverse { path =>
              for {
                lib <- readLibrary(path)
                decLib <- DecodedLibrary.decode(lib)
              } yield (path, decLib)
            }
            _ <- requireFullDependencyLibraries(
              platformIO,
              "private",
              privDepsWithPath
            )
            previous <- prevLibPath.traverse(readLibrary(_))
            out <- outputPath match {
              case Some(path) => moduleIOMonad.pure(path)
              case None       =>
                pathF(Library.defaultFileName(name, version))
            }
            allPackNames = packs.map(_.name).distinct.sorted
            (exportedNames, allNames) =
              if (exportPacks.nonEmpty || privatePacks.nonEmpty)
                (
                  exportPacks.distinct.sorted,
                  (exportPacks ::: privatePacks).distinct.sorted
                )
              else
                (allPackNames, allPackNames)
            pubDeps = pubDepsWithPath.map(_._2)
            privDeps = privDepsWithPath.map(_._2)
            depMap = (pubDeps ::: privDeps).iterator
              .map(dep => ((dep.name, dep.version), dep))
              .toMap
            loaded <-
              PreviousLibrary.loadForAssembly(previous, version, depMap) { prevDeps =>
                prevDeps.traverse { dep =>
                  depVersionOrError(platformIO, dep, "previous public deps")
                    .flatMap { v =>
                      depMap.get((Name(dep.name), v)) match {
                        case Some(lib) => moduleIOMonad.pure(lib)
                        case None      =>
                          moduleIOMonad.raiseError[DecodedLibrary[
                            Algo.Blake3
                          ]](
                            CliException(
                              "missing previous public dependency",
                              Doc.text(
                                show"missing previous public dependency ${dep.name} $v; pass it with --pub_dep or --priv_dep."
                              )
                            )
                          )
                      }
                    }
                }
              }
            (prevLib, prevPublicDepLibs) = loaded
            prevDesc = prevLib.map { prev =>
              proto.LibDescriptor(
                version = Some(prev.version.toProto),
                hashes = LibraryDigests.idents(
                  Hashed(prev.hashValue, prev.protoLib)
                ),
                uris = prevUris.distinct
              )
            }
            conf = LibConfig(
              name = name,
              repo_uri = repoUri,
              next_version = version,
              previous = prevDesc,
              exported_packages = exportedNames.map(PackageFilter.Name(_)),
              all_packages = allNames.map(PackageFilter.Name(_)),
              public_deps = pubDeps.map(_.toDep),
              private_deps = privDeps.map(_.toDep),
              default_main = defaultMain,
              doc_base_url = docBaseUrl
            )
            publicDepClosureLibs <- moduleIOMonad.fromEither(
              DecodedLibrary
                .publicDepClosure(pubDeps ::: privDeps, depMap)
                .leftMap { errs =>
                  CliException(
                    "invalid dependency closure",
                    DecodedLibrary.DepClosureError.toDoc(errs)
                  )
                }
                .toEither
            )
            lib <- moduleIOMonad.fromTry(
              LibConfig.Error.toTry(
                conf.assemble(
                  vcsIdent = vcsIdent,
                  previous = prevLib,
                  packs = packs,
                  deps = pubDeps ::: privDeps,
                  publicDepClosureLibs = publicDepClosureLibs,
                  prevPublicDepLibs = prevPublicDepLibs
                )
              )
            )
          } yield (Output.Library(lib, out): Output[Path])
      }
    }
  }
}
