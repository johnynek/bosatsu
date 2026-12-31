package dev.bosatsu.tool

import cats.Order
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{Identifier, Json, PackageName, PlatformIO}
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.library.{LibraryIdentity, libraryIdentityOrdering}
import scala.collection.immutable.{SortedMap, SortedSet}

sealed private[bosatsu] trait LocalRuntimeManifest[P] {
  def packages: List[P]
}

private[bosatsu] object LocalRuntimeManifest {
  final case class Local[P](
      bundles: NonEmptyList[P],
      externals: SortedMap[PackageName, SortedSet[Identifier.Bindable]]
  ) extends LocalRuntimeManifest[P] {
    def packages: List[P] = bundles.toList
  }

  final case class ScopeMapInput[P](
      bundle: P,
      scopeMap: P,
      directInterfaces: List[P]
  )
  final case class MatchedSource[P](
      bundle: P,
      packageName: PackageName,
      source: P
  )
  final case class Mixed[P](
      packages: List[P],
      scopeMaps: SortedMap[P, ScopeMapInput[P]],
      dependencyContext: P,
      toolchainManifest: Option[P],
      externals: SortedMap[PackageBindings.PackageOwner, SortedSet[
        Identifier.Bindable
      ]],
      nativeProviders: SortedMap[PackageBindings.PackageOwner, NativeProvider[
        P
      ]],
      coreLibrary: Option[P],
      // Libraries whose exported packages bundles compiled without a scope
      // map import directly, besides the selected core. Each needs a file in
      // the dependency context.
      libraryRoots: List[LibraryIdentity],
      matchedSources: List[MatchedSource[P]],
      runtimeArchive: Option[P],
      advertisedRuntimeHash: Option[String]
  ) extends LocalRuntimeManifest[P]

  /** A declared C implementation and the Bosatsu externals it provides.
    * `sha256` becomes an implementation identity only after LocalRuntime has
    * checked the bytes at `implementation`.
    */
  final case class NativeProvider[P](
      implementation: P,
      sha256: HashValue[Algo.Sha256],
      header: String,
      symbols: SortedMap[Identifier.Bindable, Option[String]]
  )

  final private case class Binding(
      pack: PackageName,
      symbols: List[Identifier.Bindable]
  )
  final private case class RawScopeMap(
      bundle: String,
      scopeMap: String,
      directInterfaces: List[String]
  )
  final private case class RawExternal(
      scope: PackageBindings.Scope,
      pack: PackageName,
      symbols: List[Identifier.Bindable]
  )
  final private case class RawNativeSymbol(
      name: Identifier.Bindable,
      cSymbol: Option[String]
  )
  final private case class RawNativeProvider(
      scope: PackageBindings.Scope,
      pack: PackageName,
      implementation: String,
      sha256: HashValue[Algo.Sha256],
      header: String,
      symbols: List[RawNativeSymbol]
  )
  final private case class RawMatchedSource(
      bundle: String,
      pack: PackageName,
      source: String
  )

  sealed private trait RawManifest
  private object RawManifest {
    final case class Local(
        packages: NonEmptyList[String],
        bindings: List[Binding]
    ) extends RawManifest
    final case class Mixed(
        packages: List[String],
        scopeMaps: List[RawScopeMap],
        dependencyContext: String,
        toolchainManifest: Option[String],
        externals: List[RawExternal],
        nativeProviders: List[RawNativeProvider],
        coreLibrary: Option[String],
        libraryRoots: List[LibraryIdentity],
        matchedSources: List[RawMatchedSource],
        runtimeArchive: Option[String],
        advertisedRuntimeHash: Option[String]
    ) extends RawManifest
  }

  private given Json.Reader[Identifier.Bindable] =
    Json.Reader.fromParser("Bosatsu binding name", Identifier.bindableParser)

  private val sha256Reader: Json.Reader[HashValue[Algo.Sha256]] =
    Json.Reader.fromParser("SHA-256 hash", Algo.parseHashHex(Algo.sha256Algo))

  private given Json.Reader[Binding] =
    BuildManifest.obj("native binding provider") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "native binding",
          Set("package", "symbols")
        )
        pack <- from.field[PackageName]("package")
        symbols <- from.field[List[Identifier.Bindable]]("symbols")
        _ <- Either.cond(
          symbols.nonEmpty,
          (),
          (
            "expected at least one external symbol",
            from.j,
            from.path.key("symbols")
          )
        )
      } yield Binding(pack, symbols)
    }

  private given Json.Reader[RawScopeMap] =
    BuildManifest.obj("bundle scope map") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "bundle scope map",
          Set("bundle", "scope_map", "direct_interfaces")
        )
        bundle <- from.field[String]("bundle")(using BuildManifest.nonEmpty)
        scopeMap <- from.field[String]("scope_map")(using
          BuildManifest.nonEmpty
        )
        directInterfaces <- from.field[List[String]]("direct_interfaces")(using
          Json.Reader.listReader(using BuildManifest.nonEmpty)
        )
      } yield RawScopeMap(bundle, scopeMap, directInterfaces)
    }

  private given Json.Reader[RawExternal] =
    BuildManifest.obj("scoped native binding provider") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "scoped native binding",
          Set("scope", "package", "symbols")
        )
        scope <- from.field[PackageBindings.Scope]("scope")(using
          PackageBindings.scopeJsonReader
        )
        pack <- from.field[PackageName]("package")
        symbols <- from.field[List[Identifier.Bindable]]("symbols")
        _ <- Either.cond(
          symbols.nonEmpty,
          (),
          (
            "expected at least one external symbol",
            from.j,
            from.path.key("symbols")
          )
        )
      } yield RawExternal(scope, pack, symbols)
    }

  private given Json.Reader[RawNativeSymbol] =
    BuildManifest.obj("native symbol mapping") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "native symbol mapping",
          Set("name", "c_symbol")
        )
        name <- from.field[Identifier.Bindable]("name")
        cSymbol <- from.optional[String]("c_symbol")(using
          BuildManifest.nonEmpty
        )
        _ <- cSymbol.filterNot(isCIdentifier).toLeft(()).leftMap { symbol =>
          (
            s"expected a valid C identifier that is not a C keyword, found $symbol",
            from.j,
            from.path.key("c_symbol")
          )
        }
      } yield RawNativeSymbol(name, cSymbol)
    }

  // C23 keywords, a superset of the earlier standards. The generated C sets no
  // -std flag, and newer compilers default to C23, so a mapped symbol must
  // avoid all of them to declare a function in the generated header.
  private val cKeywords: Set[String] = Set(
    "alignas",
    "alignof",
    "auto",
    "bool",
    "break",
    "case",
    "char",
    "const",
    "constexpr",
    "continue",
    "default",
    "do",
    "double",
    "else",
    "enum",
    "extern",
    "false",
    "float",
    "for",
    "goto",
    "if",
    "inline",
    "int",
    "long",
    "nullptr",
    "register",
    "restrict",
    "return",
    "short",
    "signed",
    "sizeof",
    "static",
    "static_assert",
    "struct",
    "switch",
    "thread_local",
    "true",
    "typedef",
    "typeof",
    "typeof_unqual",
    "union",
    "unsigned",
    "void",
    "volatile",
    "while",
    "_Alignas",
    "_Alignof",
    "_Atomic",
    "_BitInt",
    "_Bool",
    "_Complex",
    "_Decimal128",
    "_Decimal32",
    "_Decimal64",
    "_Generic",
    "_Imaginary",
    "_Noreturn",
    "_Static_assert",
    "_Thread_local"
  )

  private def isCIdentifier(value: String): Boolean =
    !cKeywords(value) && value.nonEmpty &&
      (value.head == '_' || (value.head >= 'A' && value.head <= 'Z') ||
        (value.head >= 'a' && value.head <= 'z')) &&
      value.tail.forall(char =>
        char == '_' || (char >= 'A' && char <= 'Z') ||
          (char >= 'a' && char <= 'z') || (char >= '0' && char <= '9')
      )

  private def isHeaderBasename(value: String): Boolean =
    value.nonEmpty && value != "." && value != ".." &&
      value.forall(char =>
        (char >= 'A' && char <= 'Z') || (char >= 'a' && char <= 'z') ||
          (char >= '0' && char <= '9') || char == '_' || char == '-' || char == '.'
      )

  private given Json.Reader[RawNativeProvider] = BuildManifest.obj(
    "native provider"
  ) { from =>
    for {
      _ <- BuildManifest.onlyFields(
        from,
        "native provider",
        Set("scope", "package", "implementation", "sha256", "header", "symbols")
      )
      scope <- from.field[PackageBindings.Scope]("scope")(using
        PackageBindings.scopeJsonReader
      )
      pack <- from.field[PackageName]("package")
      implementation <- from.field[String]("implementation")(using
        BuildManifest.nonEmpty
      )
      sha256 <- from.field[HashValue[Algo.Sha256]]("sha256")(using sha256Reader)
      header <- from.field[String]("header")(using BuildManifest.nonEmpty)
      _ <- Either.cond(
        isHeaderBasename(header),
        (),
        ("expected a header basename", from.j, from.path.key("header"))
      )
      symbols <- from.field[List[RawNativeSymbol]]("symbols")
      _ <- Either.cond(
        symbols.nonEmpty,
        (),
        (
          "expected at least one native symbol mapping",
          from.j,
          from.path.key("symbols")
        )
      )
    } yield RawNativeProvider(
      scope,
      pack,
      implementation,
      sha256,
      header,
      symbols
    )
  }

  private given Json.Reader[RawMatchedSource] =
    BuildManifest.obj("matched core source") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "matched core source",
          Set("bundle", "package", "source")
        )
        bundle <- from.field[String]("bundle")(using BuildManifest.nonEmpty)
        pack <- from.field[PackageName]("package")
        source <- from.field[String]("source")(using BuildManifest.nonEmpty)
      } yield RawMatchedSource(bundle, pack, source)
    }

  private def readPackages(
      from: Json.Reader.FromObj
  ): BuildManifest.Result[NonEmptyList[String]] =
    for {
      files <- from.field[List[String]]("packages")(using
        Json.Reader.listReader(using BuildManifest.nonEmpty)
      )
      packages <- NonEmptyList
        .fromList(files)
        .toRight(
          (
            "expected at least one implementation bundle",
            from.j,
            from.path.key("packages")
          )
        )
    } yield packages

  private def readLocal(
      from: Json.Reader.FromObj
  ): BuildManifest.Result[RawManifest] =
    for {
      kind <- from.field[String]("kind")
      _ <- Either.cond(
        kind == "local",
        (),
        (s"unsupported runtime scope '$kind'", from.j, from.path.key("kind"))
      )
      _ <- BuildManifest.onlyFields(
        from,
        "local runtime",
        Set("schema_version", "kind", "packages", "externals")
      )
      packages <- readPackages(from)
      bindings <- from.field[List[Binding]]("externals")
    } yield RawManifest.Local(packages, bindings)

  private def readMixed(
      from: Json.Reader.FromObj,
      forEvaluation: Boolean
  ): BuildManifest.Result[RawManifest.Mixed] =
    for {
      kind <- from.field[String]("kind")
      _ <- Either.cond(
        kind == "mixed",
        (),
        (
          s"unsupported schema version 2 for runtime scope '$kind'",
          from.j,
          from.path.key("kind")
        )
      )
      _ <- BuildManifest.onlyFields(
        from,
        "mixed runtime",
        Set(
          "schema_version",
          "kind",
          "packages",
          "scope_maps",
          "dependency_context",
          "toolchain_manifest",
          "externals",
          "native_providers",
          "core_library",
          "library_roots",
          "matched_sources",
          "runtime_archive",
          "advertised_runtime_hash"
        )
      )
      packages <- from.field[List[String]]("packages")(using
        Json.Reader.listReader(using BuildManifest.nonEmpty)
      )
      _ <- Either.cond(
        forEvaluation || packages.nonEmpty,
        (),
        (
          "expected at least one implementation bundle",
          from.j,
          from.path.key("packages")
        )
      )
      // Empty when every bundle was compiled without a scope map, for example
      // against the selected toolchain core's interface.
      scopeMaps <- from.field[List[RawScopeMap]]("scope_maps")
      dependencyContext <- from.field[String]("dependency_context")(using
        BuildManifest.nonEmpty
      )
      toolchainManifest <- from.optional[String]("toolchain_manifest")(using
        BuildManifest.nonEmpty
      )
      _ <- Either.cond(
        forEvaluation || toolchainManifest.nonEmpty,
        (),
        (
          "expected a toolchain manifest",
          from.j,
          from.path.key("toolchain_manifest")
        )
      )
      externals <- from.field[List[RawExternal]]("externals")
      nativeProviders <- from
        .optional[List[RawNativeProvider]]("native_providers")(using
          Json.Reader.listReader(using summon[Json.Reader[RawNativeProvider]])
        )
        .map(_.getOrElse(Nil))
      coreLibrary <- from.optional[String]("core_library")(using
        BuildManifest.nonEmpty
      )
      libraryRoots <- from
        .optional[List[LibraryIdentity]]("library_roots")(using
          Json.Reader.listReader(using PackageBindings.identityReader)
        )
        .map(_.getOrElse(Nil))
      matchedSources <- from
        .optional[List[RawMatchedSource]]("matched_sources")(using
          Json.Reader.listReader(using summon[Json.Reader[RawMatchedSource]])
        )
        .map(_.getOrElse(Nil))
      runtimeArchive <- from.optional[String]("runtime_archive")(using
        BuildManifest.nonEmpty
      )
      advertisedRuntimeHash <- from.optional[String]("advertised_runtime_hash")(
        using BuildManifest.nonEmpty
      )
      _ <- Either.cond(
        !forEvaluation || (externals.isEmpty && nativeProviders.isEmpty &&
          matchedSources.isEmpty && runtimeArchive.isEmpty && advertisedRuntimeHash.isEmpty),
        (),
        ("evaluation cannot use native runtime inputs", from.j, from.path)
      )
      _ <- Either.cond(
        coreLibrary.isEmpty || toolchainManifest.nonEmpty,
        (),
        (
          "core_library requires a toolchain manifest",
          from.j,
          from.path.key("toolchain_manifest")
        )
      )
    } yield RawManifest.Mixed(
      packages,
      scopeMaps,
      dependencyContext,
      toolchainManifest,
      externals,
      nativeProviders,
      coreLibrary,
      libraryRoots,
      matchedSources,
      runtimeArchive,
      advertisedRuntimeHash
    )

  private val nativeReader: Json.Reader[RawManifest] =
    BuildManifest.obj("runtime manifest") { from =>
      from.field[Int]("schema_version").flatMap {
        case 1       => readLocal(from)
        case 2       => readMixed(from, forEvaluation = false)
        case version =>
          Left(
            (
              s"unsupported schema version $version, expected 1 or 2",
              from.j,
              from.path.key("schema_version")
            )
          )
      }
    }

  private val evaluationReader: Json.Reader[RawManifest.Mixed] =
    BuildManifest.obj("evaluation manifest") { from =>
      for {
        version <- from.field[Int]("schema_version")
        _ <- Either.cond(
          version == 2,
          (),
          (
            s"unsupported evaluation schema version $version, expected 2",
            from.j,
            from.path.key("schema_version")
          )
        )
        manifest <- readMixed(from, forEvaluation = true)
      } yield manifest
    }

  private def resolvePath[F[_], P](
      platform: PlatformIO[F, P],
      name: String,
      field: String
  ): Either[String, P] =
    platform
      .path(name)
      .toEither
      .leftMap(errors =>
        s"invalid $field '$name': ${errors.toList.mkString(", ")}"
      )

  private def localBindings(
      bindings: List[Binding]
  ): Either[String, SortedMap[PackageName, SortedSet[Identifier.Bindable]]] =
    bindings.foldM(
      SortedMap.empty[PackageName, SortedSet[Identifier.Bindable]]
    ) { case (prev, Binding(pack, names)) =>
      names
        .foldM(prev.getOrElse(pack, SortedSet.empty[Identifier.Bindable])) {
          (symbols, name) =>
            Either.cond(
              !symbols(name),
              symbols + name,
              show"duplicate native binding for $pack::${name.sourceCodeRepr}"
            )
        }
        .map(prev.updated(pack, _))
    }

  private def mixedBindings(
      bindings: List[RawExternal]
  ): Either[String, SortedMap[PackageBindings.PackageOwner, SortedSet[
    Identifier.Bindable
  ]]] =
    bindings.foldM(
      SortedMap
        .empty[PackageBindings.PackageOwner, SortedSet[Identifier.Bindable]](
          using PackageBindings.packageOwnerOrdering
        )
    ) { case (prev, RawExternal(scope, pack, names)) =>
      val owner = PackageBindings.PackageOwner(scope, pack)
      names
        .foldM(prev.getOrElse(owner, SortedSet.empty[Identifier.Bindable])) {
          (symbols, name) =>
            Either.cond(
              !symbols(name),
              symbols + name,
              show"duplicate native binding for $scope:$pack::${name.sourceCodeRepr}"
            )
        }
        .map(prev.updated(owner, _))
    }

  private def mixedNativeProviders[F[_], P](
      platform: PlatformIO[F, P],
      providers: List[RawNativeProvider]
  ): Either[String, SortedMap[PackageBindings.PackageOwner, NativeProvider[
    P
  ]]] =
    providers.foldM(
      SortedMap.empty[PackageBindings.PackageOwner, NativeProvider[P]](using
        PackageBindings.packageOwnerOrdering
      )
    ) {
      case (
            prev,
            RawNativeProvider(scope, pack, rawPath, sha256, header, rawSymbols)
          ) =>
        val owner = PackageBindings.PackageOwner(scope, pack)
        if (prev.contains(owner))
          Left(show"duplicate native provider for $scope:$pack")
        else
          for {
            path <- resolvePath(platform, rawPath, "native implementation path")
            symbols <- rawSymbols.foldM(
              SortedMap.empty[Identifier.Bindable, Option[String]]
            ) { case (resolved, RawNativeSymbol(name, cSymbol)) =>
              Either.cond(
                !resolved.contains(name),
                resolved.updated(name, cSymbol),
                show"duplicate native symbol mapping for $scope:$pack::${name.sourceCodeRepr}"
              )
            }
          } yield prev.updated(
            owner,
            NativeProvider(path, sha256, header, symbols)
          )
    }

  private def validateNativeProviders[P](
      externals: SortedMap[PackageBindings.PackageOwner, SortedSet[
        Identifier.Bindable
      ]],
      providers: SortedMap[PackageBindings.PackageOwner, NativeProvider[P]]
  ): Either[String, Unit] =
    providers.toList.traverse_ { case (owner, provider) =>
      val declared = externals.get(owner)
      val names = provider.symbols.keySet
      owner.scope match {
        case PackageBindings.Scope.Predef =>
          Left(
            "Predef native providers are supplied by the existing runtime contract"
          )
        case _ if declared.isEmpty =>
          Left(
            show"native provider ${owner.scope}:${owner.packageName} has no scoped external declaration"
          )
        case _ =>
          val externalNames =
            declared.getOrElse(SortedSet.empty[Identifier.Bindable])
          val missing = names.filterNot(externalNames.contains)
          Either.cond(
            missing.isEmpty,
            (),
            show"native provider ${owner.scope}:${owner.packageName} maps undeclared external symbols: " +
              missing.iterator.map(_.sourceCodeRepr).mkString(", ")
          )
      }
    }

  private def resolveMixed[F[_], P](
      platform: PlatformIO[F, P],
      raw: RawManifest.Mixed
  ): Either[String, Mixed[P]] = {
    import platform.showPath
    val RawManifest.Mixed(
      rawPackages,
      rawScopeMaps,
      dependencyContext,
      toolchainManifest,
      rawExternals,
      rawNativeProviders,
      rawCoreLibrary,
      libraryRoots,
      rawMatchedSources,
      runtimeArchive,
      advertisedRuntimeHash
    ) = raw
    def path(name: String, field: String): Either[String, P] =
      resolvePath(platform, name, field)
    for {
      packagePaths <- rawPackages.traverse(path(_, "package path"))
      packageSet = SortedSet.from(packagePaths)(using platform.pathOrdering)
      scopeMaps <- rawScopeMaps.foldM(
        SortedMap.empty[P, ScopeMapInput[P]](using platform.pathOrdering)
      ) { (resolved, rawScope) =>
        for {
          bundle <- path(rawScope.bundle, "scope-map bundle path")
          scopeMap <- path(rawScope.scopeMap, "scope-map path")
          directInterfaces <- rawScope.directInterfaces.traverse(
            path(_, "direct interface path")
          )
          _ <- Either.cond(
            packageSet(bundle),
            (),
            show"scope map is associated with absent bundle $bundle"
          )
          _ <- Either.cond(
            !resolved.contains(bundle),
            (),
            show"duplicate scope-map association for bundle $bundle"
          )
        } yield resolved.updated(
          bundle,
          ScopeMapInput(bundle, scopeMap, directInterfaces)
        )
      }
      contextPath <- path(dependencyContext, "dependency context path")
      toolchainPath <- toolchainManifest.traverse(
        path(_, "toolchain manifest path")
      )
      externalBindings <- mixedBindings(rawExternals)
      nativeProviders <- mixedNativeProviders(platform, rawNativeProviders)
      _ <- validateNativeProviders(externalBindings, nativeProviders)
      corePath <- rawCoreLibrary.traverse(path(_, "core library path"))
      _ <- Either.cond(
        SortedSet
          .from(libraryRoots)(using libraryIdentityOrdering)
          .size == libraryRoots.size,
        (),
        "duplicate identity in library_roots"
      )
      matchedSources <- rawMatchedSources.traverse { matched =>
        for {
          bundle <- path(matched.bundle, "matched-source bundle path")
          source <- path(matched.source, "matched core source path")
          _ <- Either.cond(
            packageSet(bundle),
            (),
            show"matched source is associated with absent bundle $bundle"
          )
        } yield MatchedSource(bundle, matched.pack, source)
      }
      _ <- Either.cond(
        corePath.isEmpty || matchedSources.isEmpty,
        (),
        "core_library and matched_sources cannot both qualify the selected core"
      )
      selectedPackages = matchedSources.map(_.packageName)
      _ <- Either.cond(
        selectedPackages.distinct.size == selectedPackages.size,
        (),
        "duplicate package selection in matched_sources"
      )
      runtimePath <- runtimeArchive.traverse(path(_, "runtime archive path"))
      _ <- Either.cond(
        advertisedRuntimeHash.isEmpty || runtimePath.nonEmpty,
        (),
        "advertised_runtime_hash requires runtime_archive"
      )
    } yield Mixed(
      packageSet.toList,
      scopeMaps,
      contextPath,
      toolchainPath,
      externalBindings,
      nativeProviders,
      corePath,
      libraryRoots.sorted(using libraryIdentityOrdering),
      matchedSources,
      runtimePath,
      advertisedRuntimeHash
    )
  }

  def read[F[_], P](
      platform: PlatformIO[F, P],
      file: P
  ): F[LocalRuntimeManifest[P]] = {
    import platform.{moduleIOMonad, pathOrdering, showPath}
    given Order[P] = Order.fromOrdering(using pathOrdering)
    BuildManifest.read(platform, file, nativeReader).flatMap { raw =>
      val result = raw match {
        case RawManifest.Local(rawPackages, bindings) =>
          for {
            paths <- rawPackages.traverse(
              resolvePath(platform, _, "package path")
            )
            externalBindings <- localBindings(bindings)
          } yield Local(
            paths.distinct.sorted,
            externalBindings
          )
        case mixed: RawManifest.Mixed => resolveMixed(platform, mixed)
      }
      moduleIOMonad.fromEither(
        result.leftMap(reason =>
          CliException.Basic(show"invalid runtime manifest $file: $reason")
        )
      )
    }
  }

  def readForEvaluation[F[_], P](
      platform: PlatformIO[F, P],
      file: P
  ): F[Mixed[P]] = {
    import platform.{moduleIOMonad, showPath}
    BuildManifest.read(platform, file, evaluationReader).flatMap { raw =>
      moduleIOMonad.fromEither(
        resolveMixed(platform, raw).leftMap(reason =>
          CliException.Basic(show"invalid runtime manifest $file: $reason")
        )
      )
    }
  }
}
