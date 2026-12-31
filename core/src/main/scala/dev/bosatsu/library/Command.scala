package dev.bosatsu.library

import dev.bosatsu.matchless.{FromTypedExpr, Pass}
import cats.{Monad, MonoidK}
import cats.arrow.FunctionK
import cats.data.{
  Chain,
  NonEmptyChain,
  NonEmptyList,
  Validated,
  ValidatedNec,
  ValidatedNel
}
import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.tool.{
  CommandSupport,
  CliException,
  CompilerApi,
  LintMode,
  MainIdentifier,
  MarkdownDoc,
  Output,
  PathParseError,
  PathGen,
  PackageResolver,
  ShowSupport,
  ShowSelection
}
import dev.bosatsu.codegen.Transpiler
import dev.bosatsu.codegen.clang.ClangTranspiler
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.Parser
import cats.parse.{Parser => CP}
import dev.bosatsu.hashing.Algo.WithAlgo.WithAlgoHashValue
import dev.bosatsu.hashing.{Algo, Hashed, HashValue}
import dev.bosatsu.LocationMap.Colorize
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  Json,
  JsonEncodingError,
  LocationMap,
  PackageName,
  PackageMap,
  Par,
  PlatformIO,
  ReservedPackage,
  TypeValidator,
  ValueToJson,
  PredefImpl,
  Predef => BosatsuPredef
}
import dev.bosatsu.rankn.Type
import org.typelevel.paiges.Doc
import scala.collection.immutable.{SortedMap, SortedSet}
import dev.bosatsu.Identifier.Bindable

import _root_.bosatsu.{TypedAst => proto}

import cats.syntax.all._

object Command {
  sealed abstract class DepVisibility(val label: String) derives CanEqual
  object DepVisibility {
    case object Public extends DepVisibility("public")
    case object Private extends DepVisibility("private")
  }

  final case class DepInfo(
      name: String,
      version: Option[Version],
      hashes: List[String],
      uris: List[String],
      visibility: DepVisibility
  )

  private def descriptorDoc(desc: proto.LibDescriptor): Doc = {
    val versionStr = desc.version match {
      case Some(v) => Version.fromProto(v).render
      case None    => "unknown"
    }
    val versionDoc = Doc.text(show"version: $versionStr")
    val hashDoc =
      desc.hashes.toList match {
        case Nil =>
          Doc.text("hash: (none)")
        case h :: Nil =>
          Doc.text(show"hash: $h")
        case hs =>
          Doc.text("hashes:") + (Doc.line + Doc.intercalate(
            Doc.line,
            hs.map(Doc.text(_))
          )).nested(2)
      }
    val uriDoc =
      desc.uris.toList match {
        case Nil =>
          Doc.text("uri: (none)")
        case u :: Nil =>
          Doc.text(show"uri: $u")
        case us =>
          Doc.text("uris:") + (Doc.line + Doc.intercalate(
            Doc.line,
            us.map(Doc.text(_))
          )).nested(2)
      }

    Doc.intercalate(Doc.line, List(versionDoc, hashDoc, uriDoc))
  }

  private def depInfo(
      dep: proto.LibDependency,
      visibility: DepVisibility
  ): DepInfo = {
    val desc = dep.desc
    DepInfo(
      name = dep.name,
      version = Library.getVersion(dep),
      hashes = desc.toList.flatMap(_.hashes).toList,
      uris = desc.toList.flatMap(_.uris).toList,
      visibility = visibility
    )
  }

  private def depInfos(conf: LibConfig): List[DepInfo] =
    conf.publicDeps.map(depInfo(_, DepVisibility.Public)) :::
      conf.privateDeps.map(depInfo(_, DepVisibility.Private))

  private def updateDeps(
      conf: LibConfig,
      dep: proto.LibDependency,
      visibility: DepVisibility
  ): LibConfig = {
    val depName = dep.name
    val pubWithout = conf.publicDeps.filterNot(_.name == depName)
    val privWithout = conf.privateDeps.filterNot(_.name == depName)
    visibility match {
      case DepVisibility.Public =>
        conf.copy(public_deps = pubWithout :+ dep, private_deps = privWithout)
      case DepVisibility.Private =>
        conf.copy(public_deps = pubWithout, private_deps = privWithout :+ dep)
    }
  }

  def opts[F[_], P](
      platformIO: PlatformIO[F, P],
      evalPassthroughArgs: List[String] = Nil
  ): Opts[F[Output[P]]] = {
    import platformIO.{canPromiseF, pathArg, moduleIOMonad, showPath, parallelF}

    implicit val hashArg: Argument[Algo.WithAlgo[HashValue]] =
      Parser.argFromParser(
        Algo.parseIdent,
        "hash",
        "hash",
        "Use format blake3:<hex>."
      )

    val topLevelOpt: Opts[F[P]] =
      Opts
        .option[P](
          "repo_root",
          "the path to the root of the repo, if not set, search for a .git entry"
        )
        .orNone
        .map {
          case Some(value) => moduleIOMonad.pure(value)
          case None        =>
            platformIO.gitTopLevel
              .flatMap {
                case Some(value) => moduleIOMonad.pure(value)
                case None        =>
                  moduleIOMonad.raiseError(
                    CliException
                      .Basic("could not find a .git entry in parents.")
                  )
              }
        }

    def libsPath(root: P): P = platformIO.resolve(root, "bosatsu_libs.json")

    def parseConfigJson(path: P, jsonString: String): F[Json] =
      Json.parserFile.parseAll(jsonString) match {
        case Right(json) => moduleIOMonad.pure(json)
        case Left(err)   =>
          val locations = LocationMap(jsonString)
          val lineColSuffix =
            locations
              .toLineCol(err.failedAtOffset)
              .map { case (line, col) => s":${line + 1}:${col + 1}" }
              .getOrElse("")
          val summary = show"config parse failed: $path$lineColSuffix"
          val parseDoc = Parser.Error.showExpectations(
            locations,
            err.expected,
            Colorize.None
          )
          val errDoc = Doc.intercalate(
            Doc.hardLine,
            List(Doc.text(summary), parseDoc)
          )
          moduleIOMonad.raiseError(CliException(summary, err = errDoc))
      }

    def readJson[A: Json.Reader](path: P, onEmpty: => F[A]): F[A] =
      platformIO.fsDataType(path).flatMap {
        case None                             => onEmpty
        case Some(PlatformIO.FSDataType.File) =>
          platformIO
            .readUtf8(path)
            .flatMap(parseConfigJson(path, _))
            .flatMap { json =>
              Json.Reader[A].read(Json.Path.Root, json) match {
                case Right(a)          => moduleIOMonad.pure(a)
                case Left((msg, j, p)) =>
                  moduleIOMonad.raiseError[A](
                    CliException.Basic(show"$msg: from json = $j at $p")
                  )
              }
            }
        case Some(PlatformIO.FSDataType.Dir) =>
          moduleIOMonad.raiseError[A](
            CliException
              .Basic(show"expected $path to be a file, not directory.")
          )
      }

    def readLibs(path: P): F[Libraries] =
      readJson[Libraries](path, moduleIOMonad.pure(Libraries.empty))

    def readLibConf(name: Name, path: P): F[LibConfig] =
      readJson[LibConfig](
        path,
        moduleIOMonad.raiseError(
          CliException.Basic(show"expected $path to exist to read $name")
        )
      )

    def confPath(root: P, name: Name): P =
      platformIO.resolve(root, s"${name.name}_conf.json")

    def confOutput(rootDir: P, conf: LibConfig): Output[P] = {
      val confJson = Json.Writer.write(conf)
      Output.JsonOutput(confJson, Some(confPath(rootDir, conf.name)))
    }

    val initCommand =
      Opts.subcommand("init", "initialize a config") {
        (
          Opts.option[Name]("name", help = "name of the library"),
          Opts.option[String](
            "repo_uri",
            help = "uri for the version control of this library"
          ),
          Opts.option[P](
            "src_root",
            help =
              "path to the src root for the bosatsu packages in this library " +
                "(relative paths are interpreted relative to the repo root)"
          ),
          Opts.option[Version]("version", "the initial version to use"),
          topLevelOpt
        ).mapN { (name, repoUri, rootDir, ver, repoRootF) =>
          repoRootF
            .flatMap { gitRoot =>
              for {
                rootDirAbs = platformIO.resolve(gitRoot, rootDir)
                relDir <- platformIO.relativize(gitRoot, rootDirAbs) match {
                  case Some(value) => moduleIOMonad.pure(value)
                  case None        =>
                    moduleIOMonad.raiseError(
                      CliException.Basic(
                        show"$rootDirAbs is not a subdir of $gitRoot"
                      )
                    )
                }
                path = libsPath(gitRoot)
                lib0 <- readLibs(path)
                lib1 = lib0.updated(name, show"$relDir")
                out1 = Output.JsonOutput(Json.Writer.write(lib1), Some(path))
                conf = LibConfig.init(name, repoUri, ver)
                writeJson = confOutput(rootDirAbs, conf)
              } yield Output.many(out1, writeJson)
            }
        }
      }

    val listCommand =
      Opts.subcommand("list", "print all the known libraries") {
        topLevelOpt
          .map { gitRootF =>
            for {
              gitRoot <- gitRootF
              path = libsPath(gitRoot)
              lib0 <- readLibs(path)
              json = Json.Writer.write(lib0)
            } yield (Output.JsonOutput(json, None): Output[P])
          }
      }

    val optName: Opts[Name] = Opts.option[Name](
      "name",
      help = "the name of the library to consider, if not set and there is" +
        "only one, use that.",
      "n"
    )

    /*
     Git the path to the repo root, the name of the library we are working with and the path to that library
     */
    val rootNameRoot: Opts[F[(P, Name, P)]] =
      // either there is only one path, or we need to have both
      (topLevelOpt, optName.orNone)
        .mapN { (gitRootF, optName) =>
          for {
            gitRoot <- gitRootF
            path = libsPath(gitRoot)
            libs <- readLibs(path)
            namePath <- optName match {
              case None =>
                // there must be only one library
                val libSize = libs.toMap.size
                if (libSize == 1) {
                  val (name, pathStr) = libs.toMap.head
                  platformIO.pathF(pathStr).map((name, _))
                } else {
                  val msg =
                    if (libSize == 0) {
                      "no libraries configured. Run `init`"
                    } else {
                      show"more than one library, select one: ${libs.toMap.keys.toList.sorted.mkString(", ")}"
                    }

                  moduleIOMonad.raiseError(CliException.Basic(msg))
                }
              case Some(value) =>
                // make sure this name exists
                libs.get(value) match {
                  case Some(path) =>
                    platformIO.pathF(path).map((value, _))
                  case None =>
                    moduleIOMonad.raiseError(
                      CliException.Basic(
                        show"library $value not found. Select one of: ${libs.toMap.keys.toList.sorted}"
                      )
                    )
                }
            }
            (name, path) = namePath
          } yield (
            gitRoot,
            name,
            platformIO.resolve(gitRoot, path)
          )
        }

    def readAllLibs(gitRoot: P): F[SortedMap[Name, (LibConfig, P)]] =
      for {
        libs <- readLibs(libsPath(gitRoot))
        configs <- libs.toMap.transform { (name, path) =>
          val confDir = platformIO.resolve(gitRoot, path)
          readLibConf(name, confPath(confDir, name)).map { conf =>
            (conf, confDir)
          }
        }.sequence
      } yield configs

    val allLibs: Opts[F[(P, SortedMap[Name, (LibConfig, P)])]] =
      topLevelOpt
        .map { gitRootF =>
          for {
            gitRoot <- gitRootF
            configs <- readAllLibs(gitRoot)
          } yield (gitRoot, configs)
        }

    val rootAndName: Opts[F[(P, Name, P)]] =
      cats.Functor[Opts].compose[F].map(rootNameRoot) {
        case (gitRoot, name, path) =>
          (gitRoot, name, confPath(path, name))
      }

    val gitShaOpt: Opts[F[String]] =
      Opts
        .option[String](
          "git_sha",
          help =
            "the git-sha to use for the library (default is `git rev-parse HEAD`)"
        )
        .map(moduleIOMonad.pure(_))
        .orElse(Opts(platformIO.gitShaHead))

    val casDirOpts: Opts[P => P] =
      Opts
        .option[P](
          "cas_dir",
          "the path to the cas/ directory, by default .bosatsuc/cas/ in git root"
        )
        .orNone
        .map {
          case Some(d) =>
            (_: P) => d
          case None =>
            (root: P) => platformIO.resolve(root, ".bosatsuc" :: "cas" :: Nil)
        }

    val compileCacheDirOpt: Opts[P => Option[P]] = {
      val defaultDirFn: P => Option[P] = (root: P) =>
        Some(platformIO.resolve(root, ".bosatsuc" :: "infer-cache" :: Nil))
      val noCacheFn: P => Option[P] = (_: P) => None

      // Shared across top-level library commands that invoke inference/typechecking.
      // --cache_dir and --no_cache are mutually exclusive via orElse branches.
      Opts
        .option[P](
          "cache_dir",
          help =
            "cache directory for compiled package artifacts (default: .bosatsuc/infer-cache in repo root)"
        )
        .map(cacheDir => (_: P) => Some(cacheDir))
        .orElse(
          Opts
            .flag(
              "no_cache",
              help = "disable compiled package artifact cache for this run"
            )
            .as(noCacheFn)
        )
        .orElse(Opts(defaultDirFn))
    }

    val lintMode: Opts[LintMode] =
      Opts
        .flag(
          "warn",
          help =
            "treat postponable lint diagnostics as warnings for `check` and `test`"
        )
        .as(LintMode.Warn)
        .orElse(
          Opts
            .flag(
              "lax",
              help =
                "suppress postponable lint diagnostics for `check` and `test`"
            )
            .as(LintMode.Lax)
        )
        .orElse(Opts(LintMode.Strict))

    case class ConfigConf(
        conf: LibConfig,
        cas: Cas[F, P],
        confDir: P,
        gitRoot: P
    ) {
      private def loadFromCas(
          dep: proto.LibDependency
      ): F[Hashed[Algo.Blake3, proto.Library]] =
        cas.libFromCas(dep).flatMap {
          case Some(lib) => moduleIOMonad.pure(lib)
          case None      =>
            moduleIOMonad.raiseError[Hashed[Algo.Blake3, proto.Library]](
              CliException(
                "missing dep from cas",
                Doc.text(
                  show"missing dependency ${dep.name} ${Library.versionOrZero(dep)} in CAS, run `fetch`."
                )
              )
            )
        }

      private def decodeFromCas(
          lib: Hashed[Algo.Blake3, proto.Library]
      ): F[DecodedLibrary[Algo.Blake3]] =
        DecodedLibrary.decodeWithDeps(lib)(loadFromCas)

      def pubPrivDeps: F[
        (List[DecodedLibrary[Algo.Blake3]], List[DecodedLibrary[Algo.Blake3]])
      ] =
        for {
          pubPriv <- cas.depsFromCas(conf.publicDeps, conf.privateDeps)
          (pubLibs, privLibs) = pubPriv
          pubDecodes <- pubLibs.traverse(decodeFromCas(_))
          privDecodes <- privLibs.traverse(decodeFromCas(_))
        } yield (pubDecodes, privDecodes)

      def previousThis: F[Option[PreviousLibrary[Algo.Blake3]]] =
        conf.previous.traverse { desc =>
          cas
            .libFromCas(Library.dep(conf.name, desc))
            .flatMap {
              case Some(a) =>
                PreviousLibrary.load(a, conf.nextVersion)(decodeFromCas)
              case None =>
                moduleIOMonad.raiseError[PreviousLibrary[Algo.Blake3]](
                  CliException(
                    "previous not in cas",
                    Doc.text("could not find previous version in CAS.") +
                      Doc.line +
                      (Doc.text("descriptor:") + (Doc.line + descriptorDoc(
                        desc
                      )).nested(2)).grouped +
                      Doc.line +
                      Doc.text("run `fetch` to download it.")
                  )
                )
            }
        }

      def previousPublicDeps(
          prevThis: Option[PreviousLibrary[Algo.Blake3]]
      ): F[List[DecodedLibrary[Algo.Blake3]]] =
        prevThis match {
          case None      => moduleIOMonad.pure(Nil)
          case Some(dec) =>
            val prevDeps = dec.publicDepsForDiff
            if (prevDeps.isEmpty) moduleIOMonad.pure(Nil)
            else
              cas
                .depsFromCas(prevDeps, Nil)
                .map(_._1)
                .flatMap(_.traverse(decodeFromCas(_)))
        }

      def publicDepClosure(
          startLibs: List[DecodedLibrary[Algo.Blake3]]
      ): F[List[DecodedLibrary[Algo.Blake3]]] =
        publicDepClosureFromCas(cas, startLibs)

      private val inputRes =
        PackageResolver.ExplicitOnly[F, P]()

      // Every lib command that type-checks this library's sources loads them
      // here. Only the core library may define Bosatsu/ packages; reject any
      // other before type checking, so this is the first error reported.
      private def loadLibrarySources(
          inputs: NonEmptyList[P],
          colorize: Colorize
      ): F[NonEmptyList[PackageResolver.SourceFile[F, P]]] =
        CompilerApi
          .loadSources(platformIO, inputs, inputRes, colorize)
          .flatTap { sources =>
            val named = sources.toList.map { src =>
              (src.packageName, Some(platformIO.pathToString(src.path)))
            }
            moduleIOMonad.fromTry(
              LibConfig.Error.toTry(conf.validateLocalPackageNames(named))
            )
          }

      private def parsedPackageMetaFor(
          path: P
      ): F[ValidatedNel[PathParseError[P], (PackageName, List[PackageName])]] =
        PathParseError
          .parseFile(
            PackageResolver.headerParserIgnoreRest,
            path,
            platformIO
          )
          .map(
            _.map { case (_, (packageName, imports, _, _)) =>
              (packageName, imports.map(_.pack))
            }
          )

      private def failHeaderParseErrors[A](
          errs: NonEmptyList[PathParseError[P]]
      ): F[A] = {
        val messageDocs: List[Doc] =
          errs.toList.flatMap {
            case PathParseError.ParseFailure(pf, path) =>
              val (r, c) = pf.locations.toLineCol(pf.position).get
              List(
                Doc.text(s"failed to parse $path:${r + 1}:${c + 1}"),
                pf.showContext(Colorize.None)
              )
            case PathParseError.FileError(path, err) =>
              err match {
                case e
                    if e.getClass.getName == "java.nio.file.NoSuchFileException" =>
                  // This class isn't present in scalajs, use the String
                  List(Doc.text(s"file not found: $path"))
                case _ =>
                  List(
                    Doc.text(s"failed to parse $path"),
                    Doc.text(Option(err.getMessage).getOrElse(err.toString)),
                    Doc.text(err.getClass.toString)
                  )
              }
          }
        val errDoc = Doc.intercalate(Doc.hardLine, messageDocs)
        val messageString = errDoc.render(80)
        moduleIOMonad.raiseError(CliException(messageString, err = errDoc))
      }

      private def sourceFileMetadata(
          inputSrcs: List[P]
      ): F[List[(P, PackageName, List[PackageName])]] =
        inputSrcs
          .traverse(path => parsedPackageMetaFor(path).map(path -> _))
          .flatMap { parsedBySource =>
            parsedBySource.traverse { case (path, parsedMeta) =>
              parsedMeta.map { case (pack, imports) =>
                (path, pack, imports)
              }
            }.toEither match {
              case Right(meta) => moduleIOMonad.pure(meta)
              case Left(errs)  => failHeaderParseErrors(errs)
            }
          }

      private def sourcePackages: F[List[PackageName]] =
        PathGen
          .recursiveChildren(confDir, ".bosatsu")(platformIO)
          .read
          .flatMap(sourceFileMetadata)
          .map(_.map(_._2).distinct.sorted)

      def validateTestFilterMatches(
          filterRegexes: NonEmptyList[String],
          sourcePackageFilter: PackageName => Boolean
      ): F[Unit] =
        sourcePackages.flatMap { knownPacks =>
          if (knownPacks.exists(sourcePackageFilter)) moduleIOMonad.unit
          else
            moduleIOMonad.raiseError[Unit](
              ClangTranspiler.NoPackagesMatchedFilter(filterRegexes, knownPacks)
            )
        }

      case class CheckState(
          prevThis: Option[PreviousLibrary[Algo.Blake3]],
          pubDecodes: List[DecodedLibrary[Algo.Blake3]],
          privDecodes: List[DecodedLibrary[Algo.Blake3]],
          publicDepClosureDecodes: List[DecodedLibrary[Algo.Blake3]],
          prevPublicDepDecodes: List[DecodedLibrary[Algo.Blake3]]
      ) {

        def packageMap(
            colorize: Colorize,
            sourcePackageFilter: Option[PackageName => Boolean] = None,
            compileOptions: CompileOptions,
            lintMode: LintMode,
            compileCacheDirOpt: Option[P] = None
        ): F[PackageMap.Compiled] =
          PathGen
            .recursiveChildren(confDir, ".bosatsu")(platformIO)
            .read
            .flatMap { inputSrcs =>
              val selectedInputsF: F[List[P]] = sourcePackageFilter match {
                case None       => moduleIOMonad.pure(inputSrcs)
                case Some(keep) =>
                  sourceFileMetadata(inputSrcs)
                    .map { parsedEntries =>
                      val importsByPackage =
                        parsedEntries
                          .groupMap(_._2)(_._3)
                          .transform((_, v) => v.flatten.distinct)
                          .withDefaultValue(Nil)

                      val packageToPaths =
                        parsedEntries.groupMap(_._2)(_._1)

                      @annotation.tailrec
                      def transitiveClosure(
                          todo: List[PackageName],
                          seen: Set[PackageName]
                      ): Set[PackageName] =
                        todo match {
                          case Nil               => seen
                          case h :: t if seen(h) =>
                            transitiveClosure(t, seen)
                          case h :: t =>
                            val next = importsByPackage(h).filterNot(seen)
                            transitiveClosure(next ::: t, seen + h)
                        }

                      val rootPackages =
                        parsedEntries.collect {
                          case (_, pack, _) if keep(pack) => pack
                        }.distinct

                      val selectedPackages =
                        transitiveClosure(rootPackages, Set.empty)

                      selectedPackages.iterator
                        .flatMap { pack =>
                          packageToPaths.getOrElse(pack, Nil)
                        }
                        .toSet
                        .toList
                        .sorted(using platformIO.pathOrdering)
                    }
              }

              selectedInputsF.flatMap { selectedInputs =>
                NonEmptyList.fromList(selectedInputs) match {
                  case Some(inputNel) =>
                    loadLibrarySources(inputNel, colorize).flatMap { sources =>
                      platformIO
                        .withEC {
                          CompilerApi.typeCheckLoadedWithLintMode(
                            platformIO,
                            sources,
                            pubDecodes.flatMap(_.interfaces) ::: privDecodes
                              .flatMap(
                                _.interfaces
                              ),
                            colorize,
                            compileOptions,
                            lintMode,
                            compileCacheDirOpt
                          )
                        }
                        .map(_._1)
                    }
                  case None =>
                    moduleIOMonad.pure(PackageMap.empty)
                }
              }
            }
      }

      def checkState: F[CheckState] =
        for {
          prevThis <- previousThis
          prevPublicDepDecodes <- previousPublicDeps(prevThis)
          pubPriv <- pubPrivDeps
          (pubDecodes, privDecodes) = pubPriv
          publicDepClosureDecodes <- publicDepClosure(
            pubDecodes ::: privDecodes
          )
        } yield CheckState(
          prevThis = prevThis,
          pubDecodes = pubDecodes,
          privDecodes = privDecodes,
          publicDepClosureDecodes = publicDepClosureDecodes,
          prevPublicDepDecodes = prevPublicDepDecodes
        )

      def docPackages(
          colorize: Colorize,
          outdir: P,
          includePredef: Boolean,
          excludePrivatePackages: Boolean,
          sourceRepoUrlOpt: Option[String],
          remoteDocLinksHtml: Boolean,
          compileCacheDirOpt: Option[P] = None
      ): F[List[(P, Doc)]] =
        for {
          cs <- checkState
          packageBaseUrls <- moduleIOMonad.fromEither(
            CommandSupport.dependencyPackageDocBaseUrls(
              cs.pubDecodes ::: cs.privDecodes
            )
          )
          inputSources <- PathGen
            .recursiveChildren(confDir, ".bosatsu")(platformIO)
            .read
          inputNel <- NonEmptyList.fromList(inputSources) match {
            case Some(nel) => moduleIOMonad.pure(nel)
            case None      =>
              moduleIOMonad.raiseError(
                CliException.Basic("no source files found to generate docs")
              )
          }
          sources <- loadLibrarySources(inputNel, colorize)
          interfaces =
            (cs.pubDecodes ::: cs.privDecodes).flatMap(_.interfaces)
          checked <- platformIO.withEC {
            CompilerApi.typeCheckLoaded(
              platformIO,
              sources,
              interfaces,
              colorize,
              CompileOptions.Default,
              compileCacheDirOpt
            )
          }
          (compiled, sourcePaths) = checked
          sourceLinksByPackage = sourceRepoUrlOpt match {
            case Some(sourceRepoUrl) =>
              val normalizedRepoUrl =
                if (sourceRepoUrl.endsWith("/")) sourceRepoUrl
                else sourceRepoUrl + "/"
              sourcePaths.toList
                .foldLeft(Map.empty[PackageName, List[(String, String)]]) {
                  case (acc, (path, packageName)) =>
                    platformIO.relativize(gitRoot, path) match {
                      case Some(relPath) =>
                        val relPathString =
                          platformIO.pathToString(relPath).replace('\\', '/')
                        val sourceLink =
                          (relPathString, normalizedRepoUrl + relPathString)
                        acc.updated(
                          packageName,
                          sourceLink :: acc.getOrElse(packageName, Nil)
                        )
                      case None =>
                        acc
                    }
                }
                .view
                .mapValues(_.distinct.sortBy(_._1))
                .toMap
            case None =>
              Map.empty[PackageName, List[(String, String)]]
          }
          packageVisibility = compiled.toMap.valuesIterator
            .filterNot(_.name == PackageName.PredefName)
            .map { pack =>
              val visibility =
                if (conf.exportedPackages.exists(_.accepts(pack.name))) {
                  MarkdownDoc.PackageVisibility.Exported
                } else {
                  MarkdownDoc.PackageVisibility.Private
                }
              pack.name -> visibility
            }
            .toMap
          compiledPacks = {
            val packs0 = compiled.toMap.values.toList
            val packs1 =
              if (
                includePredef && !packs0.exists(
                  _.name == PackageName.PredefName
                )
              ) {
                // If dependencies provide a Predef interface, typecheck may not include
                // the internal Predef package in `compiled`; include it explicitly so
                // `--include_predef` still emits local Bosatsu/Predef docs.
                PackageMap.predefCompiledForMode(
                  CompileOptions.Default.mode
                ) :: packs0
              } else packs0

            packs1.filter { pack =>
              if (pack.name == PackageName.PredefName) includePredef
              else {
                // We always typecheck all packages above; this only controls emitted docs.
                val isExported =
                  conf.exportedPackages.exists(_.accepts(pack.name))
                if (excludePrivatePackages) isExported
                else true
              }
            }
          }
          docs <- MarkdownDoc.generate(
            platformIO,
            compiledPacks,
            interfaces,
            sourcePaths.toList,
            outdir,
            colorize,
            sourceLinksByPackage,
            packageBaseUrls,
            packageVisibility,
            remoteDocLinksHtml
          )
        } yield docs

      def check(
          colorize: Colorize,
          sourcePackageFilter: Option[PackageName => Boolean] = None,
          compileOptions: CompileOptions,
          lintMode: LintMode,
          compileCacheDirOpt: Option[P] = None
      ): F[LibConfig.ValidationResult] =
        for {
          cs <- checkState
          allPacks <- cs.packageMap(
            colorize,
            sourcePackageFilter,
            compileOptions,
            lintMode,
            compileCacheDirOpt
          )
          res <- sourcePackageFilter match {
            case None =>
              val validated = conf.validate(
                cs.prevThis,
                allPacks.toMap.values.toList,
                cs.pubDecodes ::: cs.privDecodes,
                cs.publicDepClosureDecodes,
                cs.prevPublicDepDecodes
              )
              moduleIOMonad.fromTry(LibConfig.Error.toTry(validated))
            case Some(_) =>
              // Filtered checks are for fast local iteration and only typecheck matched source roots.
              moduleIOMonad.pure(LibConfig.ValidationResult(SortedMap.empty))
          }
        } yield res

      def decodedWithDeps(
          colorize: Colorize,
          compileOptions: CompileOptions,
          lintMode: LintMode,
          compileCacheDirOpt: Option[P] = None
      ): F[DecodedLibraryWithDeps[Algo.Blake3]] =
        for {
          cs <- checkState
          allPacks <- cs.packageMap(
            colorize,
            None,
            compileOptions,
            lintMode,
            compileCacheDirOpt
          )
          validated = conf.validate(
            cs.prevThis,
            allPacks.toMap.values.toList,
            cs.pubDecodes ::: cs.privDecodes,
            cs.publicDepClosureDecodes,
            cs.prevPublicDepDecodes
          )
          vr <- moduleIOMonad.fromTry(LibConfig.Error.toTry(validated))
          decWithLibs <- decodedWithDepsFromPackages(
            cs,
            allPacks,
            vr.unusedTransitiveDeps.iterator.map(_._2).toList
          )
        } yield decWithLibs

      def decodedWithDepsFiltered(
          colorize: Colorize,
          sourcePackageFilter: PackageName => Boolean,
          compileOptions: CompileOptions,
          lintMode: LintMode,
          compileCacheDirOpt: Option[P] = None
      ): F[DecodedLibraryWithDeps[Algo.Blake3]] =
        for {
          cs <- checkState
          allPacks <- cs.packageMap(
            colorize,
            Some(sourcePackageFilter),
            compileOptions,
            lintMode,
            compileCacheDirOpt
          )
          decWithLibs <- decodedWithDepsFromPackages(cs, allPacks, Nil)
        } yield decWithLibs

      private def decodedWithDepsFromPackages(
          cs: CheckState,
          allPacks: PackageMap.Compiled,
          unusedTransitiveDeps: List[proto.LibDependency]
      ): F[DecodedLibraryWithDeps[Algo.Blake3]] =
        for {
          protoLib <- moduleIOMonad.fromEither(
            conf.unvalidatedAssemble(
              cs.prevThis,
              "",
              allPacks.toMap.values.toList,
              unusedTransitiveDeps
            )
          )
          hashedLib = Hashed.viaBytes[Algo.Blake3, proto.Library](protoLib)(
            _.toByteArray
          )
          decLib = DecodedLibrary(
            conf.name,
            conf.nextVersion,
            hashedLib.hash,
            protoLib,
            Nil,
            allPacks
          )
          allDeps =
            (cs.pubDecodes.iterator ++ cs.privDecodes.iterator).map { dec =>
              (dec.name.name, dec.version) -> dec.toHashed
            }.toMap
          loadFn = { (dep: proto.LibDependency) =>
            val version = dep.desc
              .flatMap(_.version)
              .fold(Version.zero)(Version.fromProto(_))
            allDeps.get((dep.name, version)) match {
              case Some(lib) => moduleIOMonad.pure(lib)
              case None      =>
                cas.libFromCas(dep).flatMap {
                  case Some(lib) => moduleIOMonad.pure(lib)
                  case None      =>
                    moduleIOMonad
                      .raiseError[Hashed[Algo.Blake3, proto.Library]](
                        CliException(
                          "missing dep from cas",
                          Doc.text(
                            s"missing ${dep.name} $version"
                          ) + Doc.line + Doc.text(
                            "run `fetch` to insert these libraries into the cas."
                          )
                        )
                      )
                }
            }
          }
          decWithLibs <- DecodedLibraryWithDeps.decodeAll(decLib)(loadFn)
        } yield decWithLibs

      def decodedWithDepsFilteredForTest(
          colorize: Colorize,
          sourcePackageFilter: PackageName => Boolean,
          lintMode: LintMode,
          compileCacheDirOpt: Option[P] = None
      ): F[DecodedLibraryWithDeps[Algo.Blake3]] =
        decodedWithDepsFiltered(
          colorize,
          sourcePackageFilter,
          CompileOptions.Default,
          lintMode,
          compileCacheDirOpt
        )

      def build(
          colorize: Colorize,
          trans: Transpiler.Optioned[F, P],
          sourcePackageFilter: Option[PackageName => Boolean] = None,
          lintMode: LintMode,
          compileCacheDirOpt: Option[P] = None
      ): F[Doc] =
        for {
          decWithLibs <- sourcePackageFilter match {
            case None =>
              decodedWithDeps(
                colorize,
                CompileOptions.Default,
                lintMode,
                compileCacheDirOpt
              )
            case Some(filter) =>
              decodedWithDepsFilteredForTest(
                colorize,
                filter,
                lintMode,
                compileCacheDirOpt
              )
          }
          outputs <- platformIO.withEC {
            trans.renderAll(decWithLibs)
          }
          _ <- outputs.traverse_ { case (path, doc) =>
            platformIO.writeDoc(path, doc)
          }
        } yield Doc.empty

      def buildLibrary(
          vcsIdent: String,
          colorize: Colorize,
          compileCacheDirOpt: Option[P] = None
      ): F[proto.Library] =
        for {
          cs <- checkState
          allPacks <- cs.packageMap(
            colorize,
            None,
            CompileOptions.Default,
            LintMode.Strict,
            compileCacheDirOpt = compileCacheDirOpt
          )
          validated = conf.assemble(
            vcsIdent = vcsIdent,
            previous = cs.prevThis,
            packs = allPacks.toMap.values.toList,
            deps = cs.pubDecodes ::: cs.privDecodes,
            publicDepClosureLibs = cs.publicDepClosureDecodes,
            prevPublicDepLibs = cs.prevPublicDepDecodes
          )
          res <- moduleIOMonad.fromTry(LibConfig.Error.toTry(validated))
        } yield res
    }

    def publicDepClosureFromCas(
        cas: Cas[F, P],
        pubDecodes: List[DecodedLibrary[Algo.Blake3]]
    ): F[List[DecodedLibrary[Algo.Blake3]]] = {
      type Key = (Name, Version)
      def invalidClosure(
          errs: NonEmptyChain[DecodedLibrary.DepClosureError]
      ): Throwable =
        CliException(
          "invalid dependency closure",
          DecodedLibrary.DepClosureError.toDoc(errs)
        )

      def loadFromCas(
          dep: proto.LibDependency,
          key: Key
      ): F[Hashed[Algo.Blake3, proto.Library]] = {
        val (name, version) = key
        cas.libFromCas(dep).flatMap {
          case Some(lib) => moduleIOMonad.pure(lib)
          case None      =>
            moduleIOMonad.raiseError[Hashed[Algo.Blake3, proto.Library]](
              CliException(
                "missing dep from cas",
                Doc.text(
                  show"missing public dependency $name $version in CAS, run `fetch`."
                )
              )
            )
        }
      }

      def decodeFromCas(
          dep: proto.LibDependency,
          key: Key
      ): F[DecodedLibrary[Algo.Blake3]] =
        loadFromCas(dep, key).flatMap { lib =>
          DecodedLibrary.decodeWithDeps(lib) { dep =>
            loadFromCas(dep, (Name(dep.name), Library.versionOrZero(dep)))
          }
        }

      def loop(
          todo: List[DecodedLibrary[Algo.Blake3]],
          acc: Map[Key, DecodedLibrary[Algo.Blake3]]
      ): F[Map[Key, DecodedLibrary[Algo.Blake3]]] =
        todo match {
          case Nil         => moduleIOMonad.pure(acc)
          case lib :: rest =>
            moduleIOMonad
              .fromEither(
                DecodedLibrary
                  .publicDepReferences(lib)
                  .leftMap(invalidClosure)
                  .toEither
              )
              .flatMap { depRefs =>
                depRefs
                  .foldLeftM((rest, acc)) { case ((todo0, acc0), depRef) =>
                    val key = depRef.depKey
                    if (acc0.contains(key)) moduleIOMonad.pure((todo0, acc0))
                    else {
                      decodeFromCas(depRef.dep, key)
                        .map(dec => (dec :: todo0, acc0.updated(key, dec)))
                    }
                  }
                  .flatMap { case (todo1, acc1) =>
                    loop(todo1, acc1)
                  }
              }
        }

      val initial =
        pubDecodes.iterator.map(dec => (dec.name, dec.version) -> dec).toMap

      loop(pubDecodes, initial)
        .flatMap { depMap =>
          moduleIOMonad.fromEither(
            DecodedLibrary
              .publicDepClosure(pubDecodes, depMap)
              .leftMap(invalidClosure)
              .toEither
          )
        }
    }

    object ConfigConf {
      val opts: Opts[F[ConfigConf]] =
        (rootNameRoot, casDirOpts).mapN { (fpnp, casDirFn) =>
          for {
            pnp <- fpnp
            (gitRoot, name, confDir) = pnp
            conf <- readLibConf(name, confPath(confDir, name))
            casDir = casDirFn(gitRoot)
            cas = new Cas(casDir, platformIO)
          } yield ConfigConf(conf, cas, confDir, gitRoot)
        }
    }

    val depsCommand = {
      val visibilityOpt: Opts[DepVisibility] =
        Opts
          .flag("public", help = "add a public dependency")
          .as(DepVisibility.Public)
          .orElse(
            Opts
              .flag("private", help = "add a private dependency (default)")
              .as(DepVisibility.Private)
          )
          .orElse(Opts(DepVisibility.Private))

      val depNameOpt =
        Opts.option[Name]("dep", help = "dependency library name")

      val depVersionOpt =
        Opts.option[Version]("version", help = "dependency version")

      val depHashesOpt =
        Opts
          .options[Algo.WithAlgo[HashValue]](
            "hash",
            help = "dependency hash (format blake3:<hex>, repeatable)"
          )
          .map(_.toList)

      val depUrisOpt =
        Opts
          .options[String]("uri", help = "dependency uri (repeatable)")
          .map(_.toList)

      val noFetchOpt =
        Opts
          .flag(
            "no-fetch",
            help = "only update the config file; skip fetching into the CAS"
          )
          .orFalse

      val addCommand =
        Opts.subcommand("add", "add a dependency to this library") {
          (
            ConfigConf.opts,
            depNameOpt,
            depVersionOpt,
            depHashesOpt,
            depUrisOpt,
            visibilityOpt,
            noFetchOpt
          ).mapN {
            (
                fcc,
                depName,
                depVersion,
                depHashes,
                depUris,
                visibility,
                noFetch
            ) =>
              for {
                cc <- fcc
                desc = proto.LibDescriptor(
                  version = Some(depVersion.toProto),
                  hashes = depHashes.map(_.toIdent),
                  uris = depUris
                )
                dep = Library.dep(depName, desc)
                conf1 = updateDeps(cc.conf, dep, visibility)
                out0 = confOutput(cc.confDir, conf1)
                out <-
                  if (noFetch) moduleIOMonad.pure(out0)
                  else
                    cc.cas.fetchAllDeps(dep :: Nil).map { doc =>
                      Output.many(out0, Output.Basic(doc, None))
                    }
              } yield (out: Output[P])
          }
        }

      val removeCommand =
        Opts.subcommand("remove", "remove a dependency from this library") {
          (ConfigConf.opts, depNameOpt).mapN { (fcc, depName) =>
            for {
              cc <- fcc
              nameStr = depName.name
              pubRemoved = cc.conf.publicDeps.filterNot(_.name == nameStr)
              privRemoved = cc.conf.privateDeps.filterNot(_.name == nameStr)
              _ <-
                if (
                  (pubRemoved.length == cc.conf.publicDeps.length) &&
                  (privRemoved.length == cc.conf.privateDeps.length)
                )
                  moduleIOMonad.raiseError[Unit](
                    CliException.Basic(
                      show"dependency $nameStr not found in public or private deps."
                    )
                  )
                else moduleIOMonad.unit
              conf1 = cc.conf.copy(
                public_deps = pubRemoved,
                private_deps = privRemoved
              )
              out = confOutput(cc.confDir, conf1)
            } yield (out: Output[P])
          }
        }

      val listCommand =
        Opts.subcommand("list", "list dependencies in the library config") {
          val jsonFlag =
            Opts.flag("json", help = "output dependencies as json").orFalse

          (ConfigConf.opts, jsonFlag).mapN { (fcc, jsonOut) =>
            for {
              cc <- fcc
              infos = depInfos(cc.conf)
              out =
                if (jsonOut) {
                  val depsJson = Json.JArray(
                    infos.map { info =>
                      val versionJson: Json = info.version match {
                        case Some(v) => Json.JString(v.render)
                        case None    => Json.JNull
                      }
                      Json.JObject(
                        ("name" -> Json.JString(info.name)) ::
                          ("version" -> versionJson) ::
                          ("hash" -> Json.JArray(
                            info.hashes.map(Json.JString(_)).toVector
                          )) ::
                          ("uri" -> Json.JArray(
                            info.uris.map(Json.JString(_)).toVector
                          )) ::
                          ("scope" -> Json.JString(info.visibility.label)) ::
                          Nil
                      )
                    }.toVector
                  )
                  Output.JsonOutput(
                    Json.JObject(("deps" -> depsJson) :: Nil),
                    None
                  )
                } else {
                  def formatList(
                      label: String,
                      items: List[DepInfo]
                  ): Option[Doc] =
                    if (items.isEmpty) None
                    else {
                      val sorted = items.sortBy(_.name)
                      val docs = sorted.map { info =>
                        val versionStr =
                          info.version.map(_.render).getOrElse("unknown")
                        val hashDoc =
                          info.hashes match {
                            case Nil =>
                              Doc.text("hash: (none)")
                            case h :: Nil =>
                              Doc.text(show"hash: $h")
                            case hs =>
                              Doc.text("hashes:") + (Doc.line + Doc.intercalate(
                                Doc.line,
                                hs.map(Doc.text(_))
                              )).nested(2)
                          }
                        val uriDoc =
                          info.uris match {
                            case Nil =>
                              Doc.text("uri: (none)")
                            case u :: Nil =>
                              Doc.text(show"uri: $u")
                            case us =>
                              Doc.text("uris:") + (Doc.line + Doc.intercalate(
                                Doc.line,
                                us.map(Doc.text(_))
                              )).nested(2)
                          }
                        val details = Doc.intercalate(
                          Doc.line,
                          List(
                            Doc.text(show"version: $versionStr"),
                            hashDoc,
                            uriDoc
                          )
                        )
                        Doc.text(info.name) + (Doc.line + details).nested(2)
                      }
                      Some(
                        Doc.text(show"$label deps:") + (Doc.line + Doc
                          .intercalate(
                            Doc.hardLine,
                            docs
                          )).nested(2)
                      )
                    }

                  val (publicDeps, privateDeps) =
                    infos.partition(_.visibility == DepVisibility.Public)

                  val sections = List(
                    formatList("public", publicDeps),
                    formatList("private", privateDeps)
                  ).flatten

                  val doc =
                    if (sections.isEmpty)
                      Doc.text("no dependencies configured.")
                    else
                      Doc.intercalate(Doc.hardLine + Doc.hardLine, sections)

                  Output.Basic(doc, None)
                }
            } yield (out: Output[P])
          }
        }

      Opts.subcommand("deps", "manage dependencies for a library")(
        addCommand.orElse(removeCommand).orElse(listCommand)
      )
    }

    val assembleCommand =
      Opts.subcommand(
        "assemble",
        "construct a .bosatsu_lib from the configuration and .bosatsu_package files"
      ) {
        (
          rootAndName,
          Opts
            .options[P](
              "packages",
              help = "all the packages to include in this library.",
              "p"
            )
            .orEmpty,
          Opts
            .options[P]("dep", help = "dependency library", short = "d")
            .orEmpty,
          Opts
            .option[P](
              "output",
              help =
                "path to write the library to, or default {name}-v{version}.bosatsu_lib",
              "o"
            )
            .orNone,
          Opts
            .option[P](
              "previous_lib",
              help =
                "if this is not the first version of the library this is the previous version."
            )
            .orNone,
          casDirOpts,
          Opts
            .flag(
              "fetch-prev-deps",
              help =
                "fetch previous public dependencies from their URIs into the CAS if missing."
            )
            .orFalse,
          gitShaOpt
        )
          .mapN {
            (
                fpnp,
                packs,
                deps,
                optOut,
                prevLibPath,
                casDirFn,
                fetchPrevDeps,
                readGitSha
            ) =>
              for {
                gitSha <- readGitSha
                pnp <- fpnp
                (gitRoot, name, confPath) = pnp
                conf <- readLibConf(name, confPath)
                cas = new Cas(casDirFn(gitRoot), platformIO)
                outPath <- optOut match {
                  case Some(p) => moduleIOMonad.pure(p)
                  case None    =>
                    platformIO.pathF(
                      Library.defaultFileName(name, conf.nextVersion)
                    )
                }
                prevLib <- prevLibPath.traverse(platformIO.readLibrary(_))
                packages <- platformIO.readPackages(packs)
                depLibs <- deps.traverse(platformIO.readLibrary(_))
                decLibs <- depLibs.traverse(DecodedLibrary.decode(_))
                depMap = decLibs.iterator.map { lib =>
                  ((lib.name, lib.version), lib)
                }.toMap
                directDeps = conf.publicDeps ::: conf.privateDeps
                directDepDecodes = directDeps.flatMap { dep =>
                  depMap.get((Name(dep.name), Library.versionOrZero(dep)))
                }
                publicDepClosureLibs <-
                  if (directDepDecodes.isEmpty) moduleIOMonad.pure(Nil)
                  else publicDepClosureFromCas(cas, directDepDecodes)
                previous <-
                  PreviousLibrary.loadForAssembly(
                    prevLib,
                    conf.nextVersion,
                    depMap
                  ) { prevDeps =>
                    if (prevDeps.isEmpty) moduleIOMonad.pure(Nil)
                    else {
                      def fromCas(
                          dep: proto.LibDependency
                      ): F[Option[DecodedLibrary[Algo.Blake3]]] =
                        cas
                          .libFromCas(dep)
                          .flatMap(_.traverse(DecodedLibrary.decode(_)))

                      val initial = prevDeps
                        .traverse { dep =>
                          depMap.get(
                            (Name(dep.name), Library.versionOrZero(dep))
                          ) match {
                            case Some(existing) =>
                              moduleIOMonad.pure(Some(existing))
                            case None => fromCas(dep)
                          }
                        }

                      initial.flatMap { resolved =>
                        val missing =
                          prevDeps.zip(resolved).collect { case (dep, None) =>
                            dep
                          }

                        if (missing.isEmpty) {
                          moduleIOMonad.pure(resolved.flatten)
                        } else if (fetchPrevDeps) {
                          cas.fetchAllDeps(missing) *>
                            missing
                              .traverse(fromCas(_))
                              .flatMap { fetched =>
                                val stillMissing =
                                  missing.zip(fetched).collect {
                                    case (dep, None) => dep
                                  }
                                if (stillMissing.isEmpty)
                                  moduleIOMonad.pure(
                                    resolved.flatten ++ fetched.flatten
                                  )
                                else {
                                  val missStr = stillMissing
                                    .map(dep =>
                                      show"${dep.name} ${Library.versionOrZero(dep)}"
                                    )
                                    .mkString(", ")
                                  moduleIOMonad.raiseError[List[
                                    DecodedLibrary[Algo.Blake3]
                                  ]](
                                    CliException.Basic(
                                      show"missing previous public deps from CAS after fetch; ensure URIs are valid. Missing: $missStr"
                                    )
                                  )
                                }
                              }
                        } else {
                          moduleIOMonad.raiseError[List[
                            DecodedLibrary[Algo.Blake3]
                          ]](
                            CliException.Basic(
                              "missing previous public deps from CAS; run `fetch`, pass --dep for these libraries, or use --fetch-prev-deps to download them."
                            )
                          )
                        }
                      }
                    }
                  }
                (prevLibDec, prevPublicDepLibs) = previous
                maybeNewLib = conf.assemble(
                  vcsIdent = gitSha,
                  prevLibDec,
                  packages,
                  decLibs,
                  publicDepClosureLibs,
                  prevPublicDepLibs
                )
                lib <- moduleIOMonad.fromTry(LibConfig.Error.toTry(maybeNewLib))
              } yield (Output.Library(lib, outPath): Output[P])
          }
      }

    val fetchQuietOpt =
      Opts
        .flag(
          "quiet",
          help = "suppress successful fetch output; only report errors"
        )
        .orFalse

    val fetchCommand =
      Opts.subcommand(
        "fetch",
        "download all transitive deps into the content storage."
      ) {
        (ConfigConf.opts, fetchQuietOpt).mapN { (fcc, quiet) =>
          for {
            cc <- fcc
            previousFetch <- cc.conf.previous.traverse { desc =>
              val dep = Library.dep(cc.conf.name, desc)
              cc.cas.fetchIfNeeded(dep).flatMap { fetchMap =>
                val failed = fetchMap.collect { case (hash, Left(err)) =>
                  (hash, err)
                }
                if (failed.isEmpty) {
                  val key = (dep.name, Library.versionOrZero(dep))
                  moduleIOMonad.pure((key, fetchMap))
                } else {
                  val versionStr = desc.version match {
                    case None    => "unknown"
                    case Some(v) => show"${Version.fromProto(v)}"
                  }
                  val header = Doc.text(
                    show"failed to fetch previous ${dep.name} $versionStr"
                  )
                  val detail = Doc.intercalate(
                    Doc.hardLine,
                    failed.toList.map { case (hash, err) =>
                      val errDoc = err match {
                        case ce: CliException => ce.errDoc
                        case other            =>
                          Doc.text(
                            Option(other.getMessage)
                              .getOrElse(other.getClass.getName)
                          )
                      }
                      Doc.text(show"${hash.toIdent}:") + (Doc.line + errDoc)
                        .nested(4)
                    }
                  )
                  val hint = Doc.text(
                    "ensure the previous descriptor has valid uris or pre-populate the CAS."
                  )
                  moduleIOMonad.raiseError[
                    (
                        (String, Version),
                        SortedMap[Algo.WithAlgo[HashValue], cc.cas.DownloadRes]
                    )
                  ](
                    CliException(
                      "failed to fetch previous",
                      header + Doc.line + detail + Doc.line + hint
                    )
                  )
                }
              }
            }
            prevPubDeps <- cc.conf.previous.traverse { desc =>
              val dep = Library.dep(cc.conf.name, desc)
              cc.cas.libFromCas(dep).flatMap {
                case Some(lib) =>
                  moduleIOMonad.pure(lib.arg.publicDependencies.toList)
                case None =>
                  moduleIOMonad.raiseError[List[proto.LibDependency]](
                    CliException.Basic(
                      show"previous library ${dep.name} not found in CAS, run `fetch`."
                    )
                  )
              }
            }
            depFetchState <- cc.cas.fetchAllDepsState(
              cc.conf.publicDeps ::: cc.conf.privateDeps ::: prevPubDeps
                .getOrElse(Nil)
            )
            fetchState = previousFetch match {
              case Some((key, fetchMap)) => depFetchState.updated(key, fetchMap)
              case None                  => depFetchState
            }
            msg <- cc.cas.fetchSummary(fetchState, quiet)
          } yield (Output.Basic(msg, None): Output[P])
        }
      }

    val checkCommand =
      Opts.subcommand(
        "check",
        "check all the code, but do not build the final output library (faster than build)."
      ) {
        val sourceFilterOpt: Opts[Option[PackageName => Boolean]] =
          ClangTranspiler.Mode.testFilterOpts

        (
          ConfigConf.opts,
          sourceFilterOpt,
          lintMode,
          compileCacheDirOpt,
          Colorize.optsConsoleDefault
        ).mapN { (fcc, sourceFilter, lintMode, cacheDirFn, colorize) =>
          for {
            cc <- fcc
            cacheDir = cacheDirFn(cc.gitRoot)
            compileOptions =
              lintMode match {
                case LintMode.Strict              => CompileOptions.NoOptimize
                case LintMode.Warn | LintMode.Lax =>
                  CompileOptions.TypeCheckOnly
              }
            _ <- cc.check(
              colorize,
              sourceFilter,
              compileOptions,
              lintMode,
              cacheDir
            )
            msg = Doc.text("")
          } yield (Output.Basic(msg, None): Output[P])
        }
      }

    implicit val argValue: Argument[(PackageName, Option[Bindable])] =
      new Argument[(PackageName, Option[Bindable])] {
        def defaultMetavar: String = "valueIdent"
        def read(
            string: String
        ): ValidatedNel[String, (PackageName, Option[Bindable])] =
          (PackageName.parser ~ (CP.string("::") *> Identifier.parser).?)
            .parseAll(string) match {
            case Right((pack, None)) =>
              Validated.valid((pack, None))
            case Right((pack, Some(bindable: Bindable))) =>
              Validated.valid((pack, Some(bindable)))
            case Right((pack, Some(cons: Identifier.Constructor))) =>
              Validated.invalidNel(
                show"${pack.asString}::${cons.asString} is a constructor or type name, not a value. A top-level value is required."
              )
            case _ =>
              Validated.invalidNel(
                s"could not parse $string as a package or package::name. Must be a package name with an optional :: value, e.g. Foo/Bar or Foo/Bar::baz."
              )
          }
      }

    def evalLookupError(
        err: LibraryEvaluation.LookupError
    ): Exception & CliException =
      err match {
        case LibraryEvaluation.LookupError.UnknownPackage(pn) =>
          CliException.Basic(show"package not found: ${pn.asString}")
        case LibraryEvaluation.LookupError.AmbiguousPackage(
              pn,
              candidates
            ) =>
          CliException.Basic(
            show"package ${pn.asString} is ambiguous in dependency tree: ${candidates.mkString(", ")}"
          )
        case LibraryEvaluation.LookupError.MainNotFound(pn) =>
          CliException.Basic(
            show"package ${pn.asString} has no main value; pass --main ${pn.asString}::<value>"
          )
        case missing: LibraryEvaluation.LookupError.ValueNotFound =>
          val validValuesMsg =
            if (missing.validJsonValues.isEmpty) ""
            else
              show"\nvalid json values: [${missing.validJsonValues.map(_.show).mkString(", ")}]"
          CliException.Basic(
            missing.messageFor("json", "show") + validValuesMsg
          )
        case missing: LibraryEvaluation.LookupError.MissingExternal =>
          CliException.Basic(missing.message)
        case LibraryEvaluation.LookupError.ValueNotEvaluatable(
              pn,
              name
            ) =>
          CliException.Basic(
            show"value exists but could not be evaluated: ${pn.asString}::${name.sourceCodeRepr}"
          )
        case LibraryEvaluation.LookupError.PackageUnavailableInScope(
              pn,
              scope
            ) =>
          CliException.Basic(
            show"package ${pn.asString} was selected but not available in scope $scope"
          )
        case LibraryEvaluation.LookupError.Internal(msg) =>
          CliException.Basic(msg)
      }

    val progMainType: Type =
      Type.TyConst(
        Type.Const.Defined(
          ReservedPackage.Prog.name,
          ReservedPackage.Prog.typeName("Main")
        )
      )

    val evalCommand =
      Opts.subcommand(
        "eval",
        "evaluate a value from this library or its dependency tree"
      ) {
        (
          ConfigConf.opts,
          Opts.option[(PackageName, Option[Bindable])](
            "main",
            help = MainIdentifier.help
          ),
          Opts
            .flag(
              "run",
              help =
                "run the selected value as Bosatsu/Prog::Main and return its exit code"
            )
            .orFalse,
          Opts.arguments[String]("arg").orEmpty,
          compileCacheDirOpt,
          Colorize.optsConsoleDefault
        ).mapN {
          (fcc, target, runMain, positionalRunArgs, cacheDirFn, colorize) =>
            def toCliException(ex: Throwable): Throwable =
              CliException.Basic(Option(ex.getMessage).getOrElse(ex.toString))

            val effectiveRunArgs = positionalRunArgs ::: evalPassthroughArgs

            val sourcePackageFilter: PackageName => Boolean =
              _ == target._1

            for {
              cc <- fcc
              cacheDir = cacheDirFn(cc.gitRoot)
              out <- platformIO.withEC {
                for {
                  dec <- cc.decodedWithDepsFiltered(
                    colorize,
                    sourcePackageFilter,
                    CompileOptions.Default,
                    LintMode.Strict,
                    compileCacheDirOpt = cacheDir
                  )
                  ev = LibraryEvaluation(dec, BosatsuPredef.evalExternals)
                  (scope, value, tpe) <- moduleIOMonad.fromEither {
                    (target match {
                      case (pack, None)        => ev.evaluateMain(pack)
                      case (pack, Some(ident)) => ev.evaluateName(pack, ident)
                    }).leftMap(toCliException)
                  }
                  memoE = value.memoize
                  out <-
                    if (runMain) {
                      if (tpe == progMainType) {
                        val run =
                          memoE.map(
                            PredefImpl.runProgMainWithSystemStdin(
                              _,
                              PredefImpl.evalRunArgs(effectiveRunArgs)
                            )
                          )
                        moduleIOMonad.pure(Output.RunMainResult(run): Output[P])
                      } else {
                        val actual =
                          Type.fullyResolvedDocument.document(tpe).render(80)
                        moduleIOMonad.raiseError(
                          CliException.Basic(
                            show"--run requires a Bosatsu/Prog::Main value, found type: $actual"
                          )
                        )
                      }
                    } else if (effectiveRunArgs.nonEmpty) {
                      moduleIOMonad.raiseError(
                        CliException.Basic("trailing args require --run")
                      )
                    } else {
                      val fn = ev.valueToDocFor(scope).toDoc(tpe)
                      val edoc = memoE.map { v =>
                        fn(v) match {
                          case Right(d) => d
                          case Left(_)  =>
                            Doc.text(
                              "Could not render the value. The value does not appear to be the correct type. This should be impossible. Report this as a bug."
                            )
                        }
                      }
                      moduleIOMonad.pure(
                        Output.EvaluationResult(memoE, tpe, edoc): Output[P]
                      )
                    }
                } yield out
              }
            } yield out
        }
      }

    val showCommand =
      Opts.subcommand(
        "show",
        "show fully type-checked packages from this library or dependency tree (IR or --summary, optionally as JSON)"
      ) {
        import ShowSelection.{typeArgument, valueArgument}
        import ShowSupport.{matchlessPassArgument, typedPassArgument}

        val disableTypedPassOpt =
          Opts
            .options[CompileOptions.TypedPass](
              "disable-typed-pass",
              help =
                "disable a typed pass: loop-recur-lowering, normalize, discard-unused"
            )
            .orEmpty
            .map(_.toSet)

        val disableMatchlessPassOpt =
          Opts
            .options[Pass](
              "disable-matchless-pass",
              help =
                "disable a Matchless pass: hoist-invariant-loop-lets, reuse-constructors, global-inlining"
            )
            .orEmpty
            .map(_.toSet)

        def defsInOriginalOrder[A](
            pack: dev.bosatsu.Package.Typed[Any],
            lets: List[(dev.bosatsu.Identifier.Bindable, A)]
        ): List[(dev.bosatsu.Identifier.Bindable, A)] = {
          val byName = lets.toMap
          pack.lets.flatMap { case (name, _, _) =>
            byName.get(name).map(name -> _)
          }
        }

        def matchlessShowValue(
            request: ShowSupport.Request,
            dec: DecodedLibraryWithDeps[Algo.Blake3],
            selectedPacks: List[dev.bosatsu.Package.Typed[Any]]
        )(implicit ec: Par.EC): Output.ShowValue.Matchless = {
          val localPassOptions = request.matchlessPassOptions.localPassOptions

          if (request.matchlessPassOptions.enableGlobalInlining) {
            val namespace =
              CompilationSource
                .namespace[DecodedLibraryWithDeps[
                  Algo.Blake3
                ], (Name, Version)](
                  dec
                )
                .treeShake(ShowSupport.matchlessRoots(selectedPacks))
            val compiled =
              namespace.compiledWithMatchlessOptions(
                localPassOptions,
                enableGlobalInlining = true
              )

            ShowSupport.matchlessShowValue(
              selectedPacks,
              request,
              pack => {
                val scope = namespace.depFor(namespace.rootKey, pack.name)
                val lets =
                  compiled
                    .get(scope)
                    .flatMap(_.get(pack.name))
                    .getOrElse(Nil)
                defsInOriginalOrder(pack, lets)
              }
            )
          } else {
            val compiled =
              FromTypedExpr.compile(
                (),
                PackageMap.fromIterable(selectedPacks),
                localPassOptions
              )

            ShowSupport.matchlessShowValue(
              selectedPacks,
              request,
              pack =>
                defsInOriginalOrder(pack, compiled.getOrElse(pack.name, Nil))
            )
          }
        }

        (
          ConfigConf.opts,
          Opts
            .options[PackageName](
              "package",
              help =
                "package names to show (defaults to local library packages when no selectors are provided)"
            )
            .orEmpty,
          Opts
            .options[ShowSelection.TypeSelector](
              "type",
              help = "type names to show (package::Type)"
            )
            .orEmpty,
          Opts
            .options[ShowSelection.ValueSelector](
              "value",
              help = "value names to show (package::value)"
            )
            .orEmpty,
          Opts
            .flag(
              "externals",
              help = "show only package names and external value declarations"
            )
            .orFalse,
          Opts
            .flag(
              "package-names",
              help = "show only package names in package entries"
            )
            .orFalse,
          Opts
            .flag(
              "no-opt",
              help =
                "disable normalization/optimization to inspect typed expressions before optimization"
            )
            .orFalse,
          Opts
            .flag(
              "json",
              help = "emit JSON for the selected IR or versioned summary"
            )
            .orFalse,
          Opts
            .flag(
              "validate-typedexpr",
              help =
                "run the TypedExpr TypeValidator on the shown packages before rendering; fails on invalid TypedExpr IR"
            )
            .orFalse,
          ShowSupport.modeOpt,
          disableTypedPassOpt,
          disableMatchlessPassOpt,
          Opts.option[P]("output", help = "output path").orNone,
          compileCacheDirOpt,
          Colorize.optsConsoleDefault
        ).mapN {
          (
              fcc,
              packages,
              types,
              values,
              externalsOnly,
              packageNamesOnly,
              noOpt,
              jsonOut,
              validateTypedExpr,
              mode,
              disabledTypedPasses,
              disabledMatchlessPasses,
              output,
              cacheDirFn,
              colorize
          ) =>
            val selection =
              ShowSelection.Request(packages, types, values, externalsOnly)
            val showRequest =
              ShowSupport
                .request(
                  selection,
                  mode,
                  noOpt,
                  disabledTypedPasses,
                  disabledMatchlessPasses,
                  packageNamesOnly = packageNamesOnly,
                  validateTypedExpr = validateTypedExpr
                )
                .toEither
                .leftMap(errs => CliException.Basic(errs.toList.mkString("\n")))
            val sourceFilterOpt =
              if (selection.isEmpty) None
              else {
                val requestedSet = selection.requestedPackages.toSet
                Some((pn: PackageName) => requestedSet(pn))
              }
            for {
              cc <- fcc
              cacheDir = cacheDirFn(cc.gitRoot)
              out <- platformIO.withEC {
                for {
                  request <- moduleIOMonad.fromEither(showRequest)
                  dec <- sourceFilterOpt match {
                    case None =>
                      cc.decodedWithDeps(
                        colorize,
                        request.compileOptions,
                        LintMode.Strict,
                        compileCacheDirOpt = cacheDir
                      )
                    case Some(sourceFilter) =>
                      cc.decodedWithDepsFiltered(
                        colorize,
                        sourceFilter,
                        request.compileOptions,
                        LintMode.Strict,
                        compileCacheDirOpt = cacheDir
                      )
                  }
                  ev = LibraryEvaluation(dec, BosatsuPredef.jvmExternals)
                  requestedPackages =
                    if (request.selection.isEmpty) Nil
                    else request.selection.requestedPackages
                  packs0Scoped <- moduleIOMonad.fromEither(
                    ev
                      .packagesForShowScopedEither(requestedPackages)
                      .leftMap(evalLookupError)
                  )
                  packs0 =
                    if (
                      request.mode == ShowSupport.Mode.Summary && requestedPackages.isEmpty
                    )
                      packs0Scoped.map(_._2).filterNot(_.name.isPredef)
                    else packs0Scoped.map(_._2)
                  packs <- moduleIOMonad.fromEither(
                    ShowSelection
                      .selectPackages(packs0, request.selection, Set.empty)
                      .leftMap(CliException.Basic(_))
                  )
                  selectedPackNames = packs.iterator.map(_.name).toSet
                  selectedScoped =
                    packs0Scoped.filter { case (_, pack) =>
                      selectedPackNames(pack.name)
                    }
                  _ <-
                    if (request.validateTypedExpr)
                      moduleIOMonad.fromEither(
                        TypeValidator
                          .validationFailureMessage(
                            "show typedexpr",
                            selectedScoped.map { case (scope, pack) =>
                              TypeValidator.validatePackagesInEnv(
                                pack :: Nil,
                                ev.packagesForValidationOf(scope, pack),
                                "show typedexpr",
                                // these may have been read from a package
                                TypeValidator.Evidence.Searched
                              )
                            }.sequence_
                          )
                          .toLeft(())
                          .leftMap(CliException.Basic(_))
                      )
                    else moduleIOMonad.unit
                  result <- moduleIOMonad.fromEither(
                    request.output(packs, Nil, jsonOut, output)(
                      matchlessShowValue(request, dec, packs)
                    )
                  )
                } yield result
              }
            } yield out
        }
      }

    val docCommand =
      Opts.subcommand(
        "doc",
        "generate markdown docs for exported package APIs in this library"
      ) {
        (
          ConfigConf.opts,
          Transpiler.outDir[P],
          Opts
            .flag(
              "include_predef",
              help = "include Bosatsu/Predef in generated docs"
            )
            .orFalse,
          Opts
            .flag(
              "exclude_private_packages",
              help = "exclude docs for non-exported packages in this library"
            )
            .orFalse,
          Opts
            .option[String](
              "source_repo_url",
              help =
                "optional URL to the repo root used to generate source code links in docs"
            )
            .orNone,
          Opts
            .flag(
              "remote_doc_links_html",
              help =
                "rewrite dependency doc links from `.md` to `.html` for links resolved via `doc_base_url`"
            )
            .orFalse,
          compileCacheDirOpt,
          Colorize.optsConsoleDefault
        ).mapN {
          (
              fcc,
              outdir,
              includePredef,
              excludePrivatePackages,
              sourceRepoUrlOpt,
              remoteDocLinksHtml,
              cacheDirFn,
              colorize
          ) =>
            for {
              cc <- fcc
              docs <- cc.docPackages(
                colorize,
                outdir,
                includePredef,
                excludePrivatePackages,
                sourceRepoUrlOpt,
                remoteDocLinksHtml,
                cacheDirFn(cc.gitRoot)
              )
            } yield (Output.TranspileOut(docs): Output[P])
        }
      }

    val jsonCommand: Opts[F[Output[P]]] = {
      sealed abstract class JsonInput {
        def read: F[String]
      }
      object JsonInput {
        case class FromString(asString: String) extends JsonInput {
          def read = moduleIOMonad.pure(asString)
        }
        case class FromPath(path: P) extends JsonInput {
          def read = platformIO.readUtf8(path)
        }
      }

      enum JsonMode derives CanEqual {
        case Write
        case Apply(in: JsonInput)
        case Traverse(in: JsonInput)
      }

      val mainOpt =
        Opts.option[(PackageName, Option[Bindable])](
          "main",
          help = MainIdentifier.help
        )

      val outputOpt =
        Opts.option[P]("output", help = "output path").orNone

      val input: Opts[JsonInput] =
        Opts
          .option[P](
            "json_input",
            help =
              "json input path (JSON only; --yaml changes output format only)"
          )
          .map(JsonInput.FromPath(_))
          .orElse(
            Opts
              .option[String](
                "json_string",
                help =
                  "json string argument (JSON only; --yaml changes output format only)"
              )
              .map(JsonInput.FromString(_))
          )

      val applyInput = input.map(JsonMode.Apply(_))
      val traverseInput = input.map(JsonMode.Traverse(_))

      def outputFor(
          json: Json,
          yamlOut: Boolean,
          output: Option[P]
      ): Output[P] =
        if (yamlOut) Output.Basic(Json.toYamlDoc(json), output)
        else Output.JsonOutput(json, output)

      def runMode(modeOpt: Opts[JsonMode]): Opts[F[Output[P]]] =
        (
          ConfigConf.opts,
          modeOpt,
          Opts
            .flag(
              "yaml",
              help =
                "emit YAML output; --json_input and --json_string remain JSON-only"
            )
            .orFalse,
          mainOpt,
          outputOpt,
          compileCacheDirOpt,
          Colorize.optsConsoleDefault
        ).mapN { (fcc, mode, yamlOut, target, output, cacheDirFn, colorize) =>
          def showError[A](prefix: String, str: String, idx: Int): F[A] = {
            val errMsg0 = str.substring(idx + 1)
            val errMsg =
              if (errMsg0.length > 20)
                errMsg0.take(20) + show"... (and ${errMsg0.length - 20} more)"
              else errMsg0

            moduleIOMonad.raiseError(
              CliException.Basic(show"$prefix at ${idx + 1}: $errMsg")
            )
          }

          def ioJson(io: F[String]): F[Json] =
            io.flatMap { jsonString =>
              Json.parserFile.parseAll(jsonString) match {
                case Right(j)  => moduleIOMonad.pure(j)
                case Left(err) =>
                  val idx = err.failedAtOffset
                  showError("could not parse a JSON record", jsonString, idx)
              }
            }

          def unsupported[A](
              v2j: ValueToJson,
              tpe: Type,
              j: JsonEncodingError.UnsupportedType
          ): F[A] = {
            def typeDoc(t: Type) =
              Type.fullyResolvedDocument.document(t)
            val issues = v2j.unsupportedIssues(tpe)
            val msg =
              if (issues.nonEmpty) {
                val details =
                  issues.zipWithIndex.map { case ((path, reason), idx) =>
                    val badType = path.toList.last
                    val pathStr =
                      path.toList
                        .map(t => typeDoc(t).render(80))
                        .mkString(" -> ")
                    show"${idx + 1}. ${typeDoc(badType).render(80)}\n   reason: $reason\n   path: $pathStr"
                  }
                show"cannot convert type to Json:\n\n${details.mkString("\n\n")}"
              } else {
                val path = j.path.init
                val badType = j.path.last
                val pathMsg = path match {
                  case Nil  => Doc.empty
                  case nonE =>
                    val sep =
                      Doc.lineOrSpace + Doc.text("contains") + Doc.lineOrSpace
                    val pd =
                      (Doc.intercalate(
                        sep,
                        nonE.map(typeDoc(_))
                      ) + sep + typeDoc(
                        badType
                      )).nested(4)
                    pd + Doc.hardLine + Doc.hardLine + Doc.text(
                      "but"
                    ) + Doc.hardLine + Doc.hardLine
                }
                val fallbackMsg =
                  pathMsg + Doc.text("the type") + Doc.space + typeDoc(
                    badType
                  ) + Doc.space + Doc.text("isn't supported")
                show"cannot convert type to Json: ${fallbackMsg.render(80)}"
              }

            moduleIOMonad.raiseError(
              CliException.Basic(msg)
            )
          }

          for {
            cc <- fcc
            cacheDir = cacheDirFn(cc.gitRoot)
            out <- platformIO.withEC {
              for {
                dec <- cc.decodedWithDeps(
                  colorize,
                  CompileOptions.Default,
                  LintMode.Strict,
                  compileCacheDirOpt = cacheDir
                )
                ev = LibraryEvaluation(dec, BosatsuPredef.jvmExternals)
                evaluated <- moduleIOMonad.fromEither {
                  target match {
                    case (pack, None) =>
                      ev.evaluateMainEither(pack).leftMap(evalLookupError)
                    case (pack, Some(ident)) =>
                      ev.evaluateNameEither(pack, ident)
                        .leftMap(evalLookupError)
                  }
                }
                (scope, value, tpe) = evaluated
                v2j = ev.valueToJsonFor(scope)
                out <- mode match {
                  case JsonMode.Write =>
                    v2j.toJson(tpe) match {
                      case Left(unsup) => unsupported(v2j, tpe, unsup)
                      case Right(fn)   =>
                        fn(value.value) match {
                          // $COVERAGE-OFF$ defensive fallback for ill-typed runtime values
                          case Left(valueError) =>
                            moduleIOMonad.raiseError(
                              CliException.Basic(
                                show"unexpected value error: $valueError"
                              )
                            )
                          // $COVERAGE-ON$
                          case Right(j) =>
                            moduleIOMonad.pure(
                              outputFor(j, yamlOut, output): Output[P]
                            )
                        }
                    }

                  case JsonMode.Apply(in) =>
                    v2j.valueFnToJsonFn(tpe) match {
                      case Left(unsup)           => unsupported(v2j, tpe, unsup)
                      case Right((arity, fnGen)) =>
                        fnGen(value.value) match {
                          // $COVERAGE-OFF$ defensive fallback for ill-typed runtime values
                          case Left(valueError) =>
                            moduleIOMonad.raiseError(
                              CliException.Basic(
                                show"unexpected value error: $valueError"
                              )
                            )
                          // $COVERAGE-ON$
                          case Right(fn) =>
                            ioJson(in.read)
                              .flatMap {
                                case ary @ Json.JArray(items)
                                    if items.length == arity =>
                                  fn(ary) match {
                                    case Left(dataError) =>
                                      moduleIOMonad.raiseError[Json](
                                        CliException.Basic(
                                          show"invalid input json: $dataError"
                                        )
                                      )
                                    case Right(json) =>
                                      moduleIOMonad.pure(json)
                                  }
                                case otherJson =>
                                  moduleIOMonad.raiseError[Json](
                                    CliException.Basic(
                                      show"required a json array of size $arity, found:\n\n${otherJson.render}"
                                    )
                                  )
                              }
                              .map(j =>
                                outputFor(j, yamlOut, output): Output[P]
                              )
                        }
                    }

                  case JsonMode.Traverse(in) =>
                    v2j.valueFnToJsonFn(tpe) match {
                      case Left(unsup)           => unsupported(v2j, tpe, unsup)
                      case Right((arity, fnGen)) =>
                        fnGen(value.value) match {
                          // $COVERAGE-OFF$ defensive fallback for ill-typed runtime values
                          case Left(valueError) =>
                            moduleIOMonad.raiseError(
                              CliException.Basic(
                                show"unexpected value error: $valueError"
                              )
                            )
                          // $COVERAGE-ON$
                          case Right(fn) =>
                            ioJson(in.read)
                              .flatMap {
                                case Json.JArray(items) =>
                                  items.toList.traverse {
                                    case ary @ Json.JArray(inner)
                                        if inner.length == arity =>
                                      fn(ary) match {
                                        case Left(dataError) =>
                                          moduleIOMonad.raiseError[Json](
                                            CliException.Basic(
                                              show"invalid input json: $dataError"
                                            )
                                          )
                                        case Right(json) =>
                                          moduleIOMonad.pure(json)
                                      }
                                    case otherJson =>
                                      moduleIOMonad.raiseError[Json](
                                        CliException.Basic(
                                          show"required a json array of size $arity, found:\n\n${otherJson.render}"
                                        )
                                      )
                                  }
                                case other =>
                                  moduleIOMonad.raiseError[List[Json]](
                                    CliException.Basic(
                                      show"require an array for traverse, found: ${other.getClass.getName}"
                                    )
                                  )
                              }
                              .map(v =>
                                outputFor(
                                  Json.JArray(v.toVector),
                                  yamlOut,
                                  output
                                ): Output[P]
                              )
                        }
                    }
                }
              } yield out
            }
          } yield out
        }

      Opts.subcommand("json", "json writing and transformation tools") {
        Opts
          .subcommand("write", "write a bosatsu expression into json")(
            runMode(Opts(JsonMode.Write))
          )
          .orElse(
            Opts.subcommand(
              "apply",
              "apply a bosatsu function to a json array argument list"
            )(runMode(applyInput))
          )
          .orElse(
            Opts.subcommand(
              "traverse",
              "apply a bosatsu function to each element of an array of argument arrays"
            )(runMode(traverseInput))
          )
      }
    }

    val buildCommand =
      Opts.subcommand(
        "build",
        "build an executable for a library"
      ) {
        val mainPack = Opts
          .option[PackageName](
            "main_pack",
            help = "package to use to define the main.",
            "m"
          )
          .orNone

        val outFileOpt: Opts[P] =
          Opts.option[P](
            "output",
            help = "name of output c code file.",
            short = "o"
          )
        val ccFlagsOpt =
          Opts
            .options[String](
              "cc_flag",
              help =
                "additional compiler/linker flags passed before source files (repeatable)"
            )
            .orEmpty
            .map(_.toList)
        val ccLibsOpt =
          Opts
            .options[String](
              "cc_lib",
              help =
                "additional linker arguments passed after source files (repeatable)"
            )
            .orEmpty
            .map(_.toList)

        val outputSpecOpt: Opts[(Option[P], ClangTranspiler.Output[F, P])] =
          (
            Transpiler.outDir[P].orNone,
            outFileOpt.orNone,
            Opts("output.c").mapValidated(platformIO.path(_)),
            (
              Opts.option[P](
                "exe_out",
                help = "if set, compile the c code to an executable",
                short = "e"
              ),
              ClangTranspiler.Output.ccConfOpt(platformIO)
            ).tupled.orNone,
            ccFlagsOpt,
            ccLibsOpt
          ).tupled.mapValidated {
            case (outDirOpt, outOpt, defaultOut, exeOut, ccFlags, ccLibs) =>
              if (outDirOpt.isDefined || outOpt.isDefined || exeOut.isDefined) {
                val (cOut, cOutRelativeToOutDir) =
                  outOpt match {
                    case Some(out) => (out, false)
                    case None      => (defaultOut, true)
                  }

                Validated.validNel(
                  (
                    outDirOpt,
                    ClangTranspiler.Output(
                      cOut = cOut,
                      cOutRelativeToOutDir = cOutRelativeToOutDir,
                      exeOut = exeOut,
                      // If --outdir is omitted, we compile in a temp dir but keep -e relative to cwd.
                      exeOutRelativeToOutDir = outDirOpt.isDefined,
                      ccFlags = ccFlags,
                      ccLibs = ccLibs
                    )
                  )
                )
              } else {
                Validated.invalidNel(
                  "expected one of --outdir, -o/--output, -e/--exe_out"
                )
              }
          }

        val buildArgs =
          (
            ConfigConf.opts,
            mainPack,
            outputSpecOpt,
            compileCacheDirOpt,
            ClangTranspiler.EmitMode.opts,
            ClangTranspiler.GenExternalsMode.opts,
            ClangTranspiler.specializeIntLoops
          ).tupled

        (buildArgs, Colorize.optsConsoleDefault).mapN {
          case (
                (
                  fcc,
                  mainPackOpt,
                  (outDirOpt, output),
                  cacheDirFn,
                  emit,
                  gen,
                  intLoops
                ),
                colorize
              ) =>
            def mode(cc: ConfigConf): F[ClangTranspiler.Mode[F]] =
              mainPackOpt match {
                case Some(m) =>
                  moduleIOMonad.pure(
                    ClangTranspiler.Mode.Main(moduleIOMonad.pure(m))
                  )
                case None =>
                  cc.conf.defaultMain match {
                    case Some(m) =>
                      moduleIOMonad.pure(
                        ClangTranspiler.Mode.Main(moduleIOMonad.pure(m))
                      )
                    case None =>
                      moduleIOMonad.raiseError(
                        CliException(
                          "no main defined",
                          Doc.text(
                            show"no argument (--main_pack, -m) given to define main package and none found in ${cc.conf.name.name}"
                          )
                        )
                      )
                  }
              }

            def useOutDir(outDir: P): F[Output[P]] =
              for {
                cc <- fcc
                m <- mode(cc)
                trans = Transpiler.optioned(ClangTranspiler) {
                  ClangTranspiler.Arguments(
                    m,
                    emit,
                    gen,
                    intLoops,
                    output,
                    outDir,
                    platformIO
                  )
                }
                msg <- cc.build(
                  colorize,
                  trans,
                  lintMode = LintMode.Strict,
                  compileCacheDirOpt = cacheDirFn(cc.gitRoot)
                )
              } yield (Output.Basic(msg, None): Output[P])

            outDirOpt match {
              case Some(outDir) => useOutDir(outDir)
              case None         =>
                platformIO.withTempPrefix("build_outdir")(useOutDir)
            }
        }
      }

    val testCommand =
      Opts.subcommand(
        "test",
        "test packages in a library"
      ) {
        val ccFlagsOpt =
          Opts
            .options[String](
              "cc_flag",
              help =
                "additional compiler/linker flags passed before source files (repeatable)"
            )
            .orEmpty
            .map(_.toList)
        val ccLibsOpt =
          Opts
            .options[String](
              "cc_lib",
              help =
                "additional linker arguments passed after source files (repeatable)"
            )
            .orEmpty
            .map(_.toList)

        val clangOut: Opts[ClangTranspiler.Output[F, P]] =
          (
            Opts("test.c").mapValidated(platformIO.path(_)),
            Opts("test").mapValidated(platformIO.path(_)),
            ClangTranspiler.Output.ccConfOpt(platformIO),
            ccFlagsOpt,
            ccLibsOpt
          ).mapN { (o, e, conf, ccFlags, ccLibs) =>
            ClangTranspiler.Output(
              cOut = o,
              cOutRelativeToOutDir = true,
              exeOut = Some((e, conf)),
              exeOutRelativeToOutDir = true,
              ccFlags = ccFlags,
              ccLibs = ccLibs
            )
          }

        val testArgs =
          (
            ConfigConf.opts,
            // we want to run the test after generating it
            ClangTranspiler.Mode.testOpts[F](executeOpts = Opts(true)),
            lintMode,
            clangOut,
            ClangTranspiler.EmitMode.opts,
            ClangTranspiler.GenExternalsMode.opts,
            ClangTranspiler.specializeIntLoops,
            compileCacheDirOpt,
            Transpiler.outDir[P].orNone
          ).tupled

        (testArgs, Colorize.optsConsoleDefault).mapN {
          case (
                (
                  fcc,
                  test,
                  lintMode,
                  out,
                  emit,
                  gen,
                  intLoops,
                  cacheDirFn,
                  outDirOpt
                ),
                colorize
              ) =>
            def runtimePreflight(
                output: ClangTranspiler.Output[F, P]
            ): F[ClangTranspiler.Output[F, P]] =
              output.exeOut match {
                case None                    => moduleIOMonad.pure(output)
                case Some((exeOut, ccConfF)) =>
                  ccConfF.attempt.flatMap {
                    case Right(ccConf) =>
                      moduleIOMonad.pure(
                        output.copy(
                          exeOut = Some((exeOut, moduleIOMonad.pure(ccConf)))
                        )
                      )
                    case Left(err) =>
                      val detail =
                        Option(err.getMessage).getOrElse(err.toString)
                      moduleIOMonad.raiseError(
                        CliException.Basic(
                          show"runtime readiness preflight failed before running `test`.\n\n$detail"
                        )
                      )
                  }
              }

            def useOutDir(outDir: P): F[Output[P]] =
              for {
                preflightOut <- runtimePreflight(out)
                cc <- fcc
                _ <- test.selection match {
                  case ClangTranspiler.Mode.Test.SelectionMode.ByFilter(
                        filterRegexes,
                        Some(sourcePackageFilter)
                      ) =>
                    cc.validateTestFilterMatches(
                      filterRegexes,
                      sourcePackageFilter
                    )
                  case _ =>
                    moduleIOMonad.unit
                }
                trans = Transpiler.optioned(ClangTranspiler) {
                  ClangTranspiler.Arguments(
                    test,
                    emit,
                    gen,
                    intLoops,
                    preflightOut,
                    outDir,
                    platformIO
                  )
                }
                // build is the same as test, Transpiler controls the difference
                msg <- cc.build(
                  colorize,
                  trans,
                  test.sourceFilter,
                  lintMode,
                  cacheDirFn(cc.gitRoot)
                )
              } yield (Output.Basic(msg, None): Output[P])

            outDirOpt match {
              case Some(outDir) => useOutDir(outDir)
              case None         =>
                platformIO.withTempPrefix("test_outdir")(useOutDir)
            }
        }
      }

    def libraryPath(outDir: P, name: Name, version: Version): P =
      platformIO.resolve(outDir, Library.defaultFileName(name, version))

    def toDesc(
        hashedLib: Hashed[Algo.Blake3, proto.Library],
        uris: List[String]
    ): proto.LibDescriptor =
      proto.LibDescriptor(
        version = hashedLib.arg.descriptor.flatMap(_.version),
        // both hashes of the library just built, so the next release can be
        // checked against either
        hashes = LibraryDigests.idents(hashedLib),
        uris = uris
      )

    val publishCommand =
      Opts.subcommand(
        "publish",
        "publish all the libraries into binary files"
      ) {
        (
          allLibs,
          casDirOpts,
          Colorize.optsConsoleDefault,
          gitShaOpt,
          Transpiler.outDir[P],
          compileCacheDirOpt,
          Opts
            .option[String](
              long = "uri-base",
              short = "u",
              help = "uri prefix where all the libraries will be accessible."
            )
            .orNone,
          Opts
            .flag(
              "dry-run",
              help =
                "run publish validations and emit libraries without mutating config files or CAS"
            )
            .orFalse
        ).mapN {
          (
              readGitLibs,
              casDirFn,
              colorize,
              gitShaF,
              outDir,
              cacheDirFn,
              uriBaseOpt,
              dryRun
          ) =>
            for {
              gitRootlibs <- readGitLibs
              gitSha <- gitShaF
              (gitRoot, libs) = gitRootlibs
              casDir = casDirFn(gitRoot)
              cas = new Cas(casDir, platformIO)
              cacheDirOpt = cacheDirFn(gitRoot)
              out <- {
                def publishAll(
                    compileCacheDirOpt: Option[P]
                ): F[Output[P]] =
                  libs
                    .transform { case (name, (conf, path)) =>
                      val cc = ConfigConf(conf, cas, path, gitRoot)
                      val libOut: P =
                        libraryPath(outDir, name, conf.nextVersion)
                      for {
                        protoLib <- cc.buildLibrary(
                          vcsIdent = gitSha,
                          colorize = colorize,
                          compileCacheDirOpt = compileCacheDirOpt
                        )
                        hashedLib = Hashed(
                          Algo[Algo.Blake3].hashBytes(protoLib.toByteArray),
                          protoLib
                        )
                        _ <-
                          if (dryRun) moduleIOMonad.unit
                          else cas.putIfAbsent(hashedLib)
                      } yield (hashedLib, libOut, cc)
                    }
                    .parSequence
                    .map { allLibs =>
                      val libOuts = allLibs.iterator.map {
                        case (_, (lib, path, _)) =>
                          (Output.Library(lib.arg, path): Output[P])
                      }
                      val allOutputs =
                        if (dryRun) libOuts
                        else {
                          // if we get here, we have successfully built all the libraries, now update the libconfig
                          // and mutate those
                          val confOuts = allLibs.values.iterator.map {
                            case (hashedLib, _, cc) =>
                              val uris = uriBaseOpt match {
                                case None          => Nil
                                case Some(uriBase) =>
                                  val uriBase1 =
                                    if (uriBase.endsWith("/")) uriBase
                                    else s"${uriBase}/"
                                  val uri = uriBase1 + Library.defaultFileName(
                                    cc.conf.name,
                                    cc.conf.nextVersion
                                  )

                                  uri :: Nil
                              }
                              val conf1 = cc.conf.copy(
                                previous = Some(toDesc(hashedLib, uris)),
                                next_version = cc.conf.nextVersion.nextPatch
                              )

                              confOutput(cc.confDir, conf1)
                          }
                          libOuts ++ confOuts
                        }

                      Output.Many(Chain.fromIterableOnce(allOutputs))
                    }

                if (dryRun && cacheDirOpt.isDefined) {
                  platformIO.withTempPrefix("publish_infer_cache") { tempCache =>
                    publishAll(Some(tempCache))
                  }
                } else {
                  publishAll(cacheDirOpt)
                }
              }
            } yield (out: Output[P])
        }
      }

    // Decline help preserves the left-to-right construction order, so keep this
    // list aligned with the canonical top-level command surface.
    MonoidK[Opts].combineAllK(
      checkCommand ::
        testCommand ::
        buildCommand ::
        jsonCommand ::
        docCommand ::
        publishCommand ::
        evalCommand ::
        fetchCommand ::
        depsCommand ::
        listCommand ::
        showCommand ::
        assembleCommand ::
        initCommand ::
        Nil
    )
  }

  class Cas[F[_], P](casDir: P, platformIO: PlatformIO[F, P]) {
    import platformIO.moduleIOMonad
    import platformIO.parallelF

    // Right(true): succeeded to download
    // Right(false): succeeded with cached
    // Left: failed to download or add to cache
    type DownloadRes = Either[Throwable, Boolean]
    type FetchState = SortedMap[
      (String, Version),
      SortedMap[Algo.WithAlgo[HashValue], DownloadRes]
    ]

    def hashes(dep: proto.LibDependency): List[Algo.WithAlgo[HashValue]] =
      for {
        desc <- dep.desc.toList
        hash <- desc.hashes
        hashValue <- Algo.parseIdent.parseAll(hash).toOption.toList
      } yield hashValue

    def hashPath(withAlgo: Algo.WithAlgo[HashValue]): P =
      CasPath.of(platformIO, casDir, withAlgo)

    def casPaths(
        dep: proto.LibDependency
    ): SortedMap[
      Algo.WithAlgo[HashValue],
      Algo.WithAlgo[[A] =>> Hashed[A, P]]
    ] =
      hashes(dep)
        .map { withAlgo =>
          val path = hashPath(withAlgo)
          (
            withAlgo,
            withAlgo.mapK(new FunctionK[HashValue, [A] =>> Hashed[A, P]] {
              def apply[A](fn: HashValue[A]) = Hashed(fn, path)
            })
          )
        }
        .to(SortedMap)

    def libFromCas(
        dep: proto.LibDependency
    ): F[Option[Hashed[Algo.Blake3, proto.Library]]] =
      casPaths(dep).values.toList.collectFirstSomeM { hashed =>
        val path = hashed.value.arg
        platformIO.fileExists(path).flatMap {
          case true  => platformIO.readLibrary(path).map(h => Some(h))
          case false => Monad[F].pure(None)
        }
      }

    private def validateCachedDependency(
        dep: proto.LibDependency,
        cached: Hashed[Algo.Blake3, proto.Library]
    ): ValidatedNec[Doc, Unit] = {
      val cachedLib = cached.arg
      val requestedVersion = Library.getVersion(dep)
      val cachedVersion = Library.getVersion(cachedLib)

      val nameCheck =
        if (dep.name == cachedLib.name) Validated.validNec(())
        else
          Validated.invalidNec(
            Doc.text(
              show"name mismatch: dependency=${dep.name}, cached=${cachedLib.name}"
            )
          )

      val versionCheck =
        requestedVersion match {
          case None                                 => Validated.validNec(())
          case Some(v) if cachedVersion.contains(v) =>
            Validated.validNec(())
          case Some(v) =>
            val cachedVersionStr = cachedVersion.fold("unspecified")(_.render)
            Validated.invalidNec(
              Doc.text(
                show"version mismatch: dependency=${v.render}, cached=$cachedVersionStr"
              )
            )
        }

      (nameCheck, versionCheck).mapN((_, _) => ())
    }

    private def cachedMismatchDoc(
        dep: proto.LibDependency,
        cached: Hashed[Algo.Blake3, proto.Library],
        mismatches: NonEmptyChain[Doc]
    ): Doc =
      Doc.text(
        show"cached object ${cached.hash.toIdent} for dependency ${dep.name}:"
      ) +
        (Doc.line + Doc.intercalate(Doc.line, mismatches.toNonEmptyList.toList))
          .nested(2)

    def depsFromCas(
        pubDeps: List[proto.LibDependency],
        privDeps: List[proto.LibDependency]
    ): F[
      (
          List[Hashed[Algo.Blake3, proto.Library]],
          List[Hashed[Algo.Blake3, proto.Library]]
      )
    ] =
      (
        pubDeps.parTraverse(dep => libFromCas(dep).map(dep -> _)),
        privDeps.parTraverse(dep => libFromCas(dep).map(dep -> _))
      ).parTupled
        .flatMap { case (pubLibs, privLibs) =>
          val cacheValidation = (pubLibs ::: privLibs).traverse_ {
            case (_, None)        => Validated.validNec(())
            case (dep, Some(lib)) =>
              validateCachedDependency(dep, lib).leftMap { mismatches =>
                NonEmptyChain.one(cachedMismatchDoc(dep, lib, mismatches))
              }
          }
          val missingPubs = pubLibs.collect { case (dep, None) => dep }
          val missingPrivs = privLibs.collect { case (dep, None) => dep }

          cacheValidation match {
            case Validated.Invalid(errs) =>
              moduleIOMonad.raiseError(
                CliException(
                  "cached library descriptor mismatch",
                  Doc.intercalate(
                    Doc.hardLine + Doc.hardLine,
                    errs.toNonEmptyList.toList
                  )
                )
              )
            case Validated.Valid(_) =>
              if (missingPubs.isEmpty && missingPrivs.isEmpty) {
                moduleIOMonad.pure(
                  (
                    pubLibs.collect { case (_, Some(lib)) => lib },
                    privLibs.collect { case (_, Some(lib)) => lib }
                  )
                )
              } else {
                // report the missing libraries and suggest running fetch
                val pubDoc = Doc.text("public dependencies:") + (
                  Doc.line + Doc.intercalate(
                    Doc.comma + Doc.line,
                    missingPubs.map(dep => Doc.text(dep.name))
                  )
                ).nested(4).grouped

                val privDoc = Doc.text("private dependencies:") + (
                  Doc.line + Doc.intercalate(
                    Doc.comma + Doc.line,
                    missingPrivs.map(dep => Doc.text(dep.name))
                  )
                ).nested(4).grouped

                moduleIOMonad
                  .raiseError(
                    CliException(
                      "missing deps from cas",
                      Doc.text(
                        "missing "
                      ) + pubDoc + Doc.line + privDoc + Doc.line + Doc.text(
                        "run `fetch` to insert these libraries into the cas."
                      )
                    )
                  )
              }
          }
        }

    def depUris(dep: proto.LibDependency): List[String] =
      dep.desc.toList.flatMap(_.uris)

    def versionOf(dep: proto.LibDependency): Version =
      Library.versionOrZero(dep)

    def putIfAbsent(lib: Hashed[Algo.Blake3, proto.Library]): F[Unit] = {
      val path = hashPath(Algo.WithAlgo(lib.hash))

      platformIO
        .fileExists(path)
        .flatMap {
          case true  => moduleIOMonad.unit
          case false => platformIO.writeLibrary(lib.arg, path)
        }
    }

    private def downloadFailureSummary(count: Int): String = {
      val label = if (count == 1) "failure" else "failures"
      show"download failed ($count $label)"
    }

    private def renderFetchError(err: Throwable): Doc =
      err match {
        case ce: CliException =>
          val summary =
            Option(ce.getMessage).filter(_.nonEmpty).map(Doc.text(_))
          summary match {
            case Some(summaryDoc) =>
              summaryDoc + (Doc.line + ce.errDoc).nested(2)
            case None => ce.errDoc
          }
        case other =>
          Doc.text(Option(other.getMessage).getOrElse(other.getClass.getName))
      }

    // What a cached copy of `dep` is worth: Right(false), since nothing was
    // downloaded, unless it is some other library.
    private def checkCachedDescriptor(
        dep: proto.LibDependency,
        cached: Hashed[Algo.Blake3, proto.Library]
    ): DownloadRes =
      validateCachedDependency(dep, cached)
        .leftMap { mismatches =>
          CliException(
            "cached library descriptor mismatch",
            cachedMismatchDoc(dep, cached, mismatches)
          )
        }
        .toEither
        .map(_ => false)

    // One artifact serves every hash a descriptor gives for it. Once it is
    // in the cache under one of them, file it under the others after checking
    // it against them. Left says why the copy's bytes cannot be vouched for,
    // so the caller downloads by that hash instead.
    private def fileUnder(
        dep: proto.LibDependency,
        cached: Hashed[Algo.Blake3, proto.Library],
        hashValue: Algo.WithAlgo[HashValue],
        path: P
    ): F[Either[LibraryDigestError, DownloadRes]] =
      LibraryDigests.artifactBytes(cached) match {
        case Left(why)    => moduleIOMonad.pure(Left(why))
        case Right(bytes) =>
          val digests = LibraryDigests.ofBytes(bytes)
          val ident = hashValue.toIdent
          if (!digests.idents.contains(ident))
            // Either the declared hashes are not of one artifact, or the
            // cached copy is not what it was filed as. Both are reported.
            moduleIOMonad.pure(
              Right(
                Left(
                  CliException(
                    "cached library does not match a declared hash",
                    Doc.text(
                      show"${dep.name} is in the cache with " +
                        digests.idents.mkString(" and ") +
                        show", which does not match the declared $ident"
                    )
                  )
                )
              )
            )
          else
            checkCachedDescriptor(dep, cached) match {
              case mismatch @ Left(_) => moduleIOMonad.pure(Right(mismatch))
              case ok @ Right(_)      =>
                // Staged and installed whole, as a download is: a partial file
                // at a content address would later be read as the artifact.
                platformIO
                  .writeFileSetAtomic((path, bytes) :: Nil)
                  .attempt
                  .map(written => Right(written.flatMap(_ => ok)))
            }
      }

    def fetchIfNeeded(
        dep: proto.LibDependency
    ): F[SortedMap[Algo.WithAlgo[HashValue], DownloadRes]] = {
      val paths = casPaths(dep).toList.map { case (hashValue, hashed) =>
        (hashValue, hashed.value.arg)
      }
      val uris = depUris(dep)

      def checkCached(path: P): F[DownloadRes] =
        platformIO
          .readLibrary(path)
          .attempt
          .map(_.flatMap(checkCachedDescriptor(dep, _)))

      // `unusedCopy` says why a copy cached under another hash did not serve,
      // which is reported with a failed download.
      def download(
          hashValue: Algo.WithAlgo[HashValue],
          path: P,
          unusedCopy: Option[LibraryDigestError]
      ): F[DownloadRes] = {
        uris
          .foldM((List.empty[PlatformIO.FetchHashFailure], false)) {
            case ((fails, false), uri) =>
              platformIO
                .fetchHash(hashValue.algo, hashValue.value, path, uri)
                .map {
                  case Right(_) => ((fails, true))
                  case Left(e)  => ((e :: fails, false))
                }
                .handleError { e =>
                  val message = Option(e.getMessage).getOrElse(e.toString)
                  (
                    PlatformIO.FetchHashFailure.Network(uri, message) :: fails,
                    false
                  )
                }
            case (done, _) => Monad[F].pure(done)
          }
          .map {
            case (_, true) =>
              // we were able to download
              Right(true)
            case (fails, false) =>
              // couldn't download
              val inOrderFails = fails.reverse
              val failuresDoc =
                if (inOrderFails.isEmpty)
                  Doc.text("reason=no uris configured")
                else
                  Doc.intercalate(
                    Doc.line + Doc.line,
                    inOrderFails.map(PlatformIO.FetchHashFailure.toDoc)
                  )
              val detailDoc = unusedCopy.fold(failuresDoc) { why =>
                failuresDoc + Doc.line + Doc.line + Doc.text(
                  s"a copy cached under another hash was not used: ${why.message}"
                )
              }
              Left(
                CliException(
                  downloadFailureSummary(inOrderFails.size),
                  detailDoc
                )
              )
          }
      }
        .widen[DownloadRes]

      def readCached(path: P): F[Option[Hashed[Algo.Blake3, proto.Library]]] =
        platformIO.readLibrary(path).attempt.map(_.toOption)

      type Results = SortedMap[Algo.WithAlgo[HashValue], DownloadRes]

      for {
        present <- paths.filterA { case (_, path) =>
          platformIO.fileExists(path)
        }
        inCache = present.iterator.map(_._1).to(SortedSet)
        alreadyCached <- present.headOption.flatTraverse { case (_, path) =>
          readCached(path)
        }
        // In order, not in parallel: the copy read or downloaded for one hash
        // is filed under the hashes after it, so the artifact is downloaded
        // at most once.
        done <- paths.foldM((SortedMap.empty: Results, alreadyCached)) {
          case ((results, cached), (hashValue, path)) =>
            val fetched: F[DownloadRes] =
              if (inCache(hashValue)) checkCached(path)
              else
                cached.traverse(fileUnder(dep, _, hashValue, path)).flatMap {
                  case Some(Right(filed)) => moduleIOMonad.pure(filed)
                  case Some(Left(why)) => download(hashValue, path, Some(why))
                  case None            => download(hashValue, path, None)
                }
            for {
              res <- fetched
              nextCached <- (cached, res) match {
                case (None, Right(_)) => readCached(path)
                case _                => moduleIOMonad.pure(cached)
              }
            } yield (results.updated(hashValue, res), nextCached)
        }
      } yield done._1
    }

    private def fetchStateDoc(fs: FetchState): Doc = {
      val depStr = if (fs.size == 1) "dependency" else "dependencies"
      val header = Doc.text(show"fetched ${fs.size} transitive ${depStr}.")

      header + Doc.line + Doc.intercalate(
        Doc.hardLine,
        fs.toList.map { case ((n, v), hashes) =>
          val sortedHashes = hashes.toList.sortBy(_._1.toIdent)
          val hashDoc = Doc.intercalate(
            Doc.hardLine,
            sortedHashes.map { case (wh, msg) =>
              val ident = wh.toIdent
              msg match {
                case Right(true)  => Doc.text(show"fetched $ident")
                case Right(false) => Doc.text(show"cached $ident")
                case Left(err)    =>
                  Doc.text(show"failed: $ident") + (Doc.line + renderFetchError(
                    err
                  )).nested(2)
              }
            }
          )

          Doc.text(show"$n $v:") + (Doc.line + hashDoc).nested(4).grouped
        }
      )
    }

    private def fetchSucceeded(fs: FetchState): Boolean =
      fs.forall { case (_, dl) =>
        dl.forall { case (_, res) => res.isRight }
      }

    private def requireSuccessfulFetch(fs: FetchState): F[Unit] =
      if (fetchSucceeded(fs)) moduleIOMonad.unit
      else
        moduleIOMonad.raiseError(
          CliException("failed to fetch", err = fetchStateDoc(fs))
        )

    def fetchSummary(fs: FetchState, quiet: Boolean): F[Doc] =
      requireSuccessfulFetch(fs).as {
        if (quiet) Doc.text("")
        else {
          val fetchedObjects = fs.toList.flatMap { case (_, hashes) =>
            hashes.toList.collect { case (wh, Right(true)) =>
              wh.toIdent
            }
          }.sorted
          val fetchCount = fetchedObjects.size
          val objectStr = if (fetchCount == 1) "object" else "objects"
          val summary = Doc.text(show"fetched $fetchCount $objectStr.")
          if (fetchedObjects.isEmpty) summary
          else
            Doc.intercalate(
              Doc.hardLine,
              fetchedObjects
                .map(ident => Doc.text(show"fetched $ident")) :+ summary
            )
        }
      }

    def fetchAllDepsState(deps: List[proto.LibDependency]): F[FetchState] = {

      def step(
          fetched: FetchState,
          batch: List[proto.LibDependency]
      ): F[(FetchState, List[proto.LibDependency])] =
        batch
          .parTraverse { dep =>
            fetchIfNeeded(dep).map(fetchMap => (dep, fetchMap))
          }
          .flatMap { thisFetched =>
            val nextFetched = fetched ++ thisFetched.map { case (dep, fm) =>
              (dep.name, versionOf(dep)) -> fm
            }

            val nextBatchF: F[List[proto.LibDependency]] =
              thisFetched
                .parTraverse { case (dep, _) =>
                  libFromCas(dep)
                }
                .map { fetchedLibsOpt =>
                  fetchedLibsOpt.flatMap {
                    case None      => Nil
                    case Some(dep) =>
                      // we will find the transitivies by walking them
                      (dep.arg.publicDependencies.toList ::: dep.arg.privateDependencies.toList)
                        .filterNot { dep =>
                          nextFetched.contains((dep.name, versionOf(dep)))
                        }
                  }

                }

            nextBatchF.map((nextFetched, _))
          }

      moduleIOMonad.tailRecM((SortedMap.empty: FetchState, deps)) {
        case (fetched, deps) =>
          step(fetched, deps).map {
            case (state, Nil) => Right(state)
            case next         => Left(next)
          }
      }
    }

    def fetchAllDeps(deps: List[proto.LibDependency]): F[Doc] =
      fetchAllDepsState(deps).flatMap { fs =>
        requireSuccessfulFetch(fs).as(fetchStateDoc(fs))
      }
  }
}
