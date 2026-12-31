package dev.bosatsu.tool

import _root_.bosatsu.{TypedAst => proto}
import cats.{Order, Show}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{
  ExportedName,
  Identifier,
  Kind,
  Package,
  PackageMap,
  PackageName,
  PackageSignatures,
  PlatformIO,
  ProtoConverter,
  Referant
}
import dev.bosatsu.graph.Toposort
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.library.{
  DecodedLibrary,
  LibraryIdentity,
  libraryIdentityOrdering
}
import dev.bosatsu.library.VerifiedLibraryGraph
import dev.bosatsu.tool.PackageBindings.{PackageOwner, Scope}
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable
import scala.util.Try

/** All loose bundles in one executable share a scope. Keep file membership
  * separately so a runtime consumer can select roots from one specific bundle.
  */
final private[bosatsu] class LocalRuntime[P] private (
    val packages: PackageMap.Compiled,
    val members: SortedMap[P, NonEmptyList[PackageName]],
    bindings: SortedMap[PackageName, SortedSet[Identifier.Bindable]],
    val mixed: Option[LocalRuntime.CheckedMixed[P]]
) {
  def hasBinding(pack: PackageName, name: Identifier.Bindable): Boolean =
    pack.isPredef || bindings.get(pack).exists(_.contains(name))
}

private[bosatsu] object LocalRuntime {
  final case class VerifiedNativeProvider[P](
      implementation: P,
      identity: HashValue[Algo.Sha256],
      header: String,
      symbols: SortedMap[Identifier.Bindable, Option[String]]
  )

  final case class CheckedMixed[P](
      localImplementations: SortedMap[PackageName, Package.Compiled],
      memberContexts: SortedMap[PackageName, List[
        PackageBindings.CheckedBinding[P]
      ]],
      scopeMaps: SortedMap[P, PackageBindings.CheckedScopeMap[P]],
      graph: Option[VerifiedLibraryGraph[P]],
      decodedLibraries: SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]],
      // Loose members that replace a toolchain core package, each with the
      // source digest its bundle recorded, which equals the manifest's
      // `core_sources` entry. See `coreSourceReplacements`.
      sourceOrigins: SortedMap[PackageName, HashValue[Algo.Sha256]],
      externals: SortedMap[PackageOwner, SortedSet[Identifier.Bindable]],
      nativeProviders: SortedMap[PackageOwner, VerifiedNativeProvider[P]],
      declaredInputs: SortedSet[P],
      core: Option[CoreScope],
      // The libraries that bundles compiled without a scope map import from:
      // the selected core and the manifest's library roots, sorted. Each
      // package they export has exactly one of them as its provider.
      unscopedLibraries: List[LibraryIdentity],
      // The toolchain manifest's C runtime. It implements the externals of
      // the selected core and of every source replacement under their
      // standard C names.
      runtimeSha256: Option[HashValue[Algo.Sha256]]
  )

  /** The toolchain core selected by `core_library`. Bundles compiled without a
    * scope map bind an import that no loose bundle supplies to this library or
    * to a library root, after their recorded interface digests match its
    * exports. The runtime implements the core's externals.
    */
  final case class CoreScope(identity: LibraryIdentity)

  final private case class Bundle[P](
      path: P,
      wireBundle: proto.Packages,
      members: NonEmptyList[PackageName],
      scopedRequirements: Option[List[PackageSignatures.MemberRequirements]]
  )

  final case class LoadedMixed[P](
      packages: PackageMap.Compiled,
      members: SortedMap[P, NonEmptyList[PackageName]],
      checked: CheckedMixed[P]
  )

  /** Renders a declared bundle with its build label, when one was supplied. */
  def labeledShow[P](base: Show[P], labels: SortedMap[P, String]): Show[P] =
    if (labels.isEmpty) base
    else
      Show.show(path =>
        labels
          .get(path)
          .fold(base.show(path))(label => s"${base.show(path)} ($label)")
      )

  def load[F[_], P](
      platform: PlatformIO[F, P],
      manifest: LocalRuntimeManifest[P]
  ): F[LocalRuntime[P]] =
    load(
      platform,
      manifest,
      SortedMap.empty[P, String](using platform.pathOrdering)
    )

  def load[F[_], P](
      platform: PlatformIO[F, P],
      manifest: LocalRuntimeManifest[P],
      labels: SortedMap[P, String]
  ): F[LocalRuntime[P]] = {
    import platform.moduleIOMonad
    given Show[P] = labeledShow(platform.showPath, labels)
    given Order[P] = Order.fromOrdering(using platform.pathOrdering)
    manifest match {
      case mixed: LocalRuntimeManifest.Mixed[P] =>
        loadMixed(platform, mixed, labels).map { loaded =>
          new LocalRuntime(
            loaded.packages,
            loaded.members,
            SortedMap.empty[PackageName, SortedSet[Identifier.Bindable]],
            Some(loaded.checked)
          )
        }
      case LocalRuntimeManifest.Local(paths, externals) =>
        for {
          bundles <- paths.traverse { path =>
            platform
              .readPackageBundle(path)
              .map(path -> _)
              .adaptError { case err =>
                CliException.Basic(
                  show"cannot read implementation bundle $path: ${err.getMessage}"
                )
              }
          }
          tryDecode <- platform.canPromiseF.compute(decode(bundles, externals))
          scope <- moduleIOMonad.fromTry(tryDecode)
        } yield scope
    }
  }

  def loadMixed[F[_], P](
      platform: PlatformIO[F, P],
      mixed: LocalRuntimeManifest.Mixed[P],
      labels: SortedMap[P, String]
  ): F[LoadedMixed[P]] = {
    given Order[P] = Order.fromOrdering(using platform.pathOrdering)
    given Show[P] = labeledShow(platform.showPath, labels)
    import platform.{moduleIOMonad, pathOrdering}
    import platform.canPromiseF
    for {
      bundles <- mixed.packages.traverse { path =>
        platform
          .readPackageBundle(path)
          .map(path -> _)
          .adaptError { case err =>
            CliException.Basic(
              show"cannot read implementation bundle $path: ${err.getMessage}"
            )
          }
      }
      indexed <- moduleIOMonad.fromTry(
        Try(
          indexBundles(
            bundles.toList,
            SortedSet.from(mixed.scopeMaps.keysIterator)(using pathOrdering)
          )
        )
      )
      dependencyContext <- LibraryInspection.readDependencyContext(
        platform,
        mixed.dependencyContext
      )
      toolchain <- mixed.toolchainManifest.traverse(
        ToolchainManifest.read(platform, _)
      )
      nativeProviders <- verifyNativeProviders(platform, mixed.nativeProviders)
      core = toolchain.map(_.core)
      coreIdentity = mixed.coreLibrary.flatMap(_ =>
        core.map(c => c.libraryName -> c.version)
      )
      coreScope = coreIdentity.map(CoreScope(_))
      verifiedContext = (mixed.coreLibrary, core)
        .mapN { (corePath, selected) =>
          dependencyContext.copy(libraries =
            dependencyContext.libraries :+
              LibraryInspection.DeclaredLibraryFile(
                selected.libraryName,
                selected.version,
                corePath,
                List(s"sha256:${selected.sha256.hex}"),
                // What the core stands in for comes from the caller's own entry
                // for it: declarations of one release are combined.
                Nil
              )
          )
        }
        .getOrElse(dependencyContext)
      scopeMaps <- mixed.scopeMaps.toList
        .traverse { case (bundlePath, input) =>
          PackageBindings
            .read(platform, input.scopeMap, input.directInterfaces)
            .map(bundlePath -> _)
        }
        .map(SortedMap.from(_)(using pathOrdering))
      matchedOrigins <- toolchain.fold(
        moduleIOMonad.pure(
          SortedMap.empty[PackageName, HashValue[Algo.Sha256]]
        )
      )(readMatchedSources(platform, mixed, _, indexed))
      replacementOrigins <- moduleIOMonad.fromEither(
        toolchain
          .filter(_ => mixed.coreLibrary.isEmpty)
          .traverse(coreSourceReplacements(_, indexed))
          .map(
            _.getOrElse(SortedMap.empty[PackageName, HashValue[Algo.Sha256]])
          )
      )
      _ <- toolchain.traverse_ { selected =>
        ToolchainManifest.verifySelections(
          platform,
          selected,
          mixed.coreLibrary.fold[ToolchainManifest.CoreSelection[P]](
            ToolchainManifest.CoreSelection.None
          )(ToolchainManifest.CoreSelection.Binary(_)),
          mixed.runtimeArchive,
          mixed.advertisedRuntimeHash.getOrElse("")
        )
      }
      _ <- moduleIOMonad.fromEither(
        Either.cond(
          mixed.matchedSources.isEmpty || matchedOrigins.size == mixed.matchedSources.size,
          (),
          CliException.Basic(
            "matched core source selection did not produce all source origins"
          )
        )
      )
      extraRoots = coreIdentity.toList ::: mixed.libraryRoots
      imported <- LibraryInspection.loadImportedInputs(
        platform,
        scopeMaps.valuesIterator.toList,
        extraRoots,
        verifiedContext,
        core
      )
      localSignatures <- readLocalSignatures(platform, mixed, scopeMaps)
      tryDecode <- canPromiseF.compute(
        decodeMixed(
          indexed,
          mixed,
          scopeMaps,
          imported,
          localSignatures,
          matchedOrigins ++ replacementOrigins,
          nativeProviders,
          coreScope,
          mixed.libraryRoots,
          toolchain.map(_.cRuntime.sha256),
          verifiedContext.libraries.map(_.path) ::: mixed.coreLibrary.toList :::
            mixed.runtimeArchive.toList ::: mixed.matchedSources.map(_.source),
          mixed.scopeMaps.valuesIterator
            .flatMap(input => input.scopeMap :: input.directInterfaces)
            .toList :::
            (mixed.dependencyContext :: mixed.toolchainManifest.toList),
          Show[P].show(_)
        )
      )
      result <- moduleIOMonad.fromTry(tryDecode)
    } yield result
  }

  private def indexBundles[P: Show: Order](
      bundles: List[(P, proto.Packages)],
      scopedAssociations: SortedSet[P]
  ): List[Bundle[P]] = {
    given Ordering[P] = Order[P].toOrdering
    val owners = mutable.Map.empty[PackageName, P]
    val indexed = bundles.map { case (file, bundle) =>
      val names = bundle.packages.iterator.map { pack =>
        val raw = ProtoConverter.pname(pack)
        val name = PackageName
          .parse(raw)
          .getOrElse(
            throw CliException.Basic(
              show"invalid package name '$raw' in implementation bundle $file"
            )
          )
        if (name.isPredef)
          throw CliException.Basic(
            show"$file contains Bosatsu/Predef, supplied by the compiler"
          )
        owners.put(name, file).foreach { previous =>
          throw CliException.Basic(
            show"duplicate implementation of $name in $previous and $file"
          )
        }
        name
      }.toList
      val sortedNames = NonEmptyList
        .fromList(names.sorted)
        .getOrElse(
          throw CliException.Basic(show"empty implementation bundle $file")
        )
      if (names.distinct.size != names.size)
        throw CliException.Basic(
          show"duplicate package in implementation bundle $file"
        )
      val requirements = bundle.buildRequirements match {
        case Some(raw) =>
          PackageSignatures
            .parseBuildRequirements(raw)
            .recover { case err =>
              throw CliException.Basic(
                show"invalid build requirements in $file: ${err.getMessage}"
              )
            }
            .get
        case None => PackageSignatures.ParsedBuildRequirements.Legacy(Nil)
      }
      val scoped = requirements match {
        case PackageSignatures.ParsedBuildRequirements.Scoped(members) =>
          Some(members)
        case PackageSignatures.ParsedBuildRequirements.Legacy(_) => None
      }
      scoped.foreach { memberRequirements =>
        if (memberRequirements.map(_.member).sorted != sortedNames.toList)
          throw CliException.Basic(
            "member requirements do not match packages in scoped bundle"
          )
      }
      Bundle(file, bundle, sortedNames, scoped)
    }
    val requiredAssociations = SortedSet.from(indexed.iterator.collect {
      case bundle if bundle.scopedRequirements.nonEmpty => bundle.path
    })
    val missing = requiredAssociations.diff(scopedAssociations).toList.sorted
    val excess = scopedAssociations.diff(requiredAssociations).toList.sorted
    if (missing.nonEmpty)
      throw CliException.Basic(
        show"missing scope-map association for context-bearing bundle ${missing.head}"
      )
    if (excess.nonEmpty)
      throw CliException.Basic(
        show"scope-map association refers to bundle without scoped requirements ${excess.head}"
      )
    indexed
  }

  private def readLocalSignatures[F[_], P](
      platform: PlatformIO[F, P],
      manifest: LocalRuntimeManifest.Mixed[P],
      checkedMaps: SortedMap[P, PackageBindings.ScopeMap[P]]
  ): F[SortedMap[P, proto.Interfaces]] = {
    import platform.{moduleIOMonad, pathOrdering, showPath}
    val localPaths = SortedSet.from(manifest.scopeMaps.iterator.flatMap {
      case (bundle, input) =>
        val libraryPaths = SortedSet.from(
          checkedMaps(bundle).imports.valuesIterator.map(_.signature.path)
        )(using pathOrdering)
        input.directInterfaces.iterator.filterNot(libraryPaths)
    })(using pathOrdering)
    localPaths.toList
      .traverse { path =>
        platform
          .readInterfaceBundle(path)
          .adaptError { case error =>
            CliException.Basic(
              show"cannot read direct interface $path: ${error.getMessage}"
            )
          }
          .map(path -> _)
      }
      .map(SortedMap.from(_)(using pathOrdering))
  }

  private def readMatchedSources[F[_], P: Order: Show](
      platform: PlatformIO[F, P],
      manifest: LocalRuntimeManifest.Mixed[P],
      toolchain: ToolchainManifest,
      bundles: List[Bundle[P]]
  ): F[SortedMap[PackageName, HashValue[Algo.Sha256]]] = {
    import platform.{moduleIOMonad, pathOrdering}
    val associations = manifest.matchedSources.map { source =>
      val bundle =
        bundles.find(value => Order[P].eqv(value.path, source.bundle))
      bundle match {
        case None =>
          Left(
            CliException.Basic(
              s"matched source names missing bundle ${source.bundle}"
            )
          )
        case Some(value)
            if !value.members.toList.contains(source.packageName) =>
          Left(
            CliException.Basic(
              s"matched source package ${source.packageName.asString} is not a member of ${source.bundle}"
            )
          )
        case Some(_) => Right(source)
      }
    }.sequence

    moduleIOMonad.fromEither(associations).flatMap { selected =>
      ToolchainManifest
        .verifySources(platform, toolchain, selected.map(_.source))
        .flatMap { verified =>
          val hashesByPath =
            SortedMap.from(verified.map { case (path, name, hash) =>
              path -> (name -> hash)
            })(using pathOrdering)
          val origins = selected.traverse { source =>
            val (sourcePackage, sourceHash) = hashesByPath.getOrElse(
              source.source,
              throw CliException
                .Basic(s"missing verified source bytes for ${source.source}")
            )
            if (sourcePackage != source.packageName)
              Left(
                CliException.Basic(
                  s"matched source ${source.source} declares ${sourcePackage.asString}, " +
                    s"expected ${source.packageName.asString}"
                )
              )
            else {
              val bundle = bundles
                .find(value => Order[P].eqv(value.path, source.bundle))
                .get
              recordedOrigin(bundle, source.packageName).flatMap { origin =>
                Either.cond(
                  origin.hex == sourceHash.hex,
                  source.packageName -> sourceHash,
                  CliException.Basic(
                    show"source origin mismatch for ${source.packageName} in ${source.bundle}"
                  )
                )
              }
            }
          }
          moduleIOMonad.fromEither(origins.map(SortedMap.from(_)))
        }
    }
  }

  /** Loose members that the toolchain manifest lists in `core_sources` replace
    * those core packages. compile-packages records the SHA-256 of the exact
    * source bytes it compiled for each member, so a replacement is verified
    * when its recorded origin equals the listed digest; a modified source fails
    * here, before any C is emitted. A verified replacement is byte-identical to
    * the source the release built its core from, so the manifest's C runtime
    * implements its externals, as it does core's, once emission checks that its
    * imports are verified replacements too
    * (`EmitCCommand.checkReplacementImports`). Explicit `matched_sources`
    * entries also re-read their source files. A loose member the manifest does
    * not list gets no runtime binding.
    */
  private def coreSourceReplacements[P: Show](
      toolchain: ToolchainManifest,
      bundles: List[Bundle[P]]
  ): Either[Throwable, SortedMap[PackageName, HashValue[Algo.Sha256]]] = {
    val listed = toolchain.coreSources.getOrElse(
      Map.empty[PackageName, HashValue[Algo.Sha256]]
    )
    bundles
      .flatTraverse { bundle =>
        bundle.members.filter(listed.contains).traverse { name =>
          val expected = listed(name)
          recordedOrigin(bundle, name).flatMap { origin =>
            Either.cond(
              origin.hex == expected.hex,
              name -> origin,
              CliException.Basic(
                show"$name in ${bundle.path} is not the toolchain's core source: it was compiled " +
                  s"from sha256:${origin.hex}, and the toolchain manifest lists sha256:${expected.hex}"
              )
            )
          }
        }
      }
      .map(SortedMap.from(_))
  }

  /** The SHA-256 of the source compile-packages compiled `name` from, as
    * recorded in its bundle.
    */
  private def recordedOrigin[P: Show](
      bundle: Bundle[P],
      name: PackageName
  ): Either[Throwable, HashValue[Algo.Sha256]] =
    ProtoConverter
      .sourceOriginsFromProto(bundle.wireBundle)
      .toEither
      .leftMap { error =>
        CliException.Basic(
          show"invalid source origins in ${bundle.path}: ${error.getMessage}"
        )
      }
      .flatMap(
        _.get(name).toRight(
          CliException
            .Basic(show"missing source origin for $name in ${bundle.path}")
        )
      )

  private def decodeMixed[P: Show: Order](
      bundles: List[Bundle[P]],
      manifest: LocalRuntimeManifest.Mixed[P],
      rawScopeMaps: SortedMap[P, PackageBindings.ScopeMap[P]],
      imported: LibraryInspection.ImportedInputs[P],
      localSignatures: SortedMap[P, proto.Interfaces],
      origins: SortedMap[PackageName, HashValue[Algo.Sha256]],
      nativeProviders: SortedMap[PackageOwner, VerifiedNativeProvider[P]],
      core: Option[CoreScope],
      libraryRoots: List[LibraryIdentity],
      runtimeSha256: Option[HashValue[Algo.Sha256]],
      declaredLibraryPaths: List[P],
      otherDeclaredInputs: List[P],
      pathText: P => String
  ): Try[LoadedMixed[P]] = Try {
    given Ordering[P] = Order[P].toOrdering
    given Ordering[LibraryIdentity] = libraryIdentityOrdering

    val members =
      SortedMap.from(bundles.map(bundle => bundle.path -> bundle.members))
    val bundleByMember = bundles.iterator
      .flatMap(bundle => bundle.members.toList.map(_ -> bundle.path))
      .toMap
    val packageWires = bundles.iterator
      .flatMap(_.wireBundle.packages.iterator)
      .map { wire =>
        val name = PackageName.parse(ProtoConverter.pname(wire)).get
        name -> wire
      }
      .toMap

    // Bundles compiled without a scope map name no owners. Each import that no
    // loose bundle supplies binds to the selected toolchain core or to a
    // library root. Like the loose packages, these form one namespace: each
    // package they export must have exactly one provider in this program.
    def unscopedProvider(identity: LibraryIdentity): String =
      if (
        core.exists(scope =>
          libraryIdentityOrdering.equiv(scope.identity, identity)
        )
      )
        show"the toolchain core ${identity._1.name} ${identity._2.render}"
      else show"library ${identity._1.name} ${identity._2.render}"
    val unscopedLibraries =
      SortedSet.from(core.map(_.identity).toList ::: libraryRoots).toList
    val unscopedProviders
        : SortedMap[PackageName, (LibraryIdentity, Package.Interface)] =
      unscopedLibraries.foldLeft(
        SortedMap.empty[PackageName, (LibraryIdentity, Package.Interface)]
      ) { (providers, identity) =>
        val library = imported.decodedLibraries.getOrElse(
          identity,
          throw CliException.Basic(
            show"missing authenticated ${unscopedProvider(identity)}"
          )
        )
        library.interfaces.foldLeft(providers) { (all, iface) =>
          all.get(iface.name).foreach { case (other, _) =>
            throw CliException.Basic(
              show"${iface.name} is exported by both ${unscopedProvider(other)} and " +
                show"${unscopedProvider(identity)}, which loose bundles import directly"
            )
          }
          all.updated(iface.name, identity -> iface)
        }
      }
    val unscopedInterfaces: SortedMap[PackageName, Package.Interface] =
      unscopedProviders.map { case (name, (_, iface)) => name -> iface }
    bundles.foreach { bundle =>
      bundle.members.toList.iterator
        .flatMap(name => unscopedProviders.get(name).map(name -> _._1))
        .nextOption()
        .foreach { case (name, identity) =>
          throw CliException.Basic(
            show"$name is supplied by both ${bundle.path} and ${unscopedProvider(identity)}"
          )
        }
    }

    val checkedMaps =
      mutable.TreeMap.empty[P, PackageBindings.CheckedScopeMap[P]]

    def visibleIndex(
        scope: PackageBindings.ScopeMap[P]
    ): PackageBindings.PublicIndex =
      (imported.graph, scope.imports.keysIterator.toList) match {
        case (None, Nil)          => PackageBindings.indexFromPackages(Nil, Nil)
        case (Some(graph), roots) =>
          val visible = mutable.Set.empty[LibraryIdentity]
          val pending = mutable.ArrayDeque.from(roots)
          while (pending.nonEmpty) {
            val identity = pending.removeHead()
            if (visible.add(identity))
              graph
                .dependencyEdges(identity)
                .foreach(edge => pending.append(edge.targetIdentity))
          }
          LibraryInspection
            .publicIndex(
              graph,
              imported.decodedLibraries,
              visible.toList.sorted,
              pathText
            )
            .fold(
              error => throw CliException.Basic(error),
              identity
            )
        case (None, roots) =>
          throw CliException.Basic(
            show"missing authenticated graph for imported scopes ${roots.mkString(", ")}"
          )
      }

    bundles.filter(_.scopedRequirements.nonEmpty).foreach { bundle =>
      val scope = rawScopeMaps.getOrElse(
        bundle.path,
        throw CliException
          .Basic(show"missing checked scope map for ${bundle.path}")
      )
      val association = manifest.scopeMaps(bundle.path)
      val importedPaths = SortedSet.from(
        scope.imports.valuesIterator.map(_.signature.path)
      )
      val localBundles = SortedSet
        .from(association.directInterfaces)
        .toList
        .filterNot(importedPaths)
        .map(path =>
          PackageSignatures.Input(path, None) -> localSignatures.getOrElse(
            path,
            throw CliException
              .Basic(show"missing direct interface bundle $path")
          )
        )
      val localInterfaces = PackageSignatures.localInterfaces(localBundles).get

      val memberExposures = bundle.scopedRequirements.get.map { requirement =>
        val imports = wireImportNames(
          packageWires(requirement.member),
          requirement.member
        ).toSet
        val exposed = requirement.bindings.iterator
          .collect {
            case binding
                if binding.referrer == Scope.Member(requirement.member) &&
                  !imports(binding.packageName) =>
              binding.packageName
          }
          .toList
          .distinct
          .sorted
        requirement.member -> Some(exposed)
      }.toMap
      val index = visibleIndex(scope)
      val checked = PackageBindings
        .validateDeclaredBindingsAgainstInspection(
          scope,
          index,
          memberExposures,
          localInterfaces
        )
        .fold(
          error =>
            throw CliException
              .Basic(show"invalid scope map for ${bundle.path}: $error"),
          identity
        )
      checkedMaps.update(bundle.path, checked)
    }

    val dependencies = bundles.iterator.map { bundle =>
      val localDependencies = bundle.scopedRequirements match {
        case None =>
          bundle.wireBundle.packages.iterator.flatMap { wire =>
            val member = PackageName.parse(ProtoConverter.pname(wire)).get
            wireImportNames(wire, member).flatMap(bundleByMember.get)
          }
        case Some(_) =>
          checkedMaps(bundle.path).bindings.valuesIterator.flatMap { binding =>
            binding.owner.scope match {
              case Scope.Local(name)               => bundleByMember.get(name)
              case Scope.Member(name)              => bundleByMember.get(name)
              case Scope.Library(_) | Scope.Predef => None
            }
          }
      }
      bundle.path -> SortedSet
        .from(
          localDependencies
            .filterNot(path => Order[P].eqv(path, bundle.path))
        )
        .toList
    }.toMap
    val sortedBundles = Toposort.sort(bundles.map(_.path))(path =>
      dependencies.getOrElse(path, Nil)
    )
    val order = sortedBundles.toSuccess
      .getOrElse {
        throw CliException.Basic(
          s"circular local implementation dependencies: ${sortedBundles.loopNodes.map(pathText).mkString(", ")}"
        )
      }
      .iterator
      .flatMap(_.toList)
      .toList

    val local = mutable.TreeMap.empty[PackageName, Package.Compiled]
    val contexts = mutable.TreeMap
      .empty[PackageName, List[PackageBindings.CheckedBinding[P]]]

    order.foreach { bundlePath =>
      val bundle =
        bundles.find(value => Order[P].eqv(value.path, bundlePath)).get
      bundle.scopedRequirements match {
        case None =>
          ProtoConverter
            .validateStandalonePackageBundles(List(bundle.wireBundle))
            .get
          val interfaces =
            local.valuesIterator.map(Package.interfaceOf).toList ++
              unscopedInterfaces.valuesIterator
          val decoded = ProtoConverter
            .packagesFromProto(Nil, bundle.wireBundle.packages, interfaces)
            .recover { case error =>
              throw CliException.Basic(
                show"invalid local implementation graph in $bundlePath: ${error.getMessage}"
              )
            }
            .get
            ._2
          if (decoded.size != bundle.members.size)
            throw CliException.Basic(
              show"incomplete implementation bundle $bundlePath"
            )
          decoded.foreach(pack => local.update(pack.name, pack))

        case Some(_) =>
          val checked = checkedMaps(bundlePath)
          val ownerInterfaces =
            mutable.Map.empty[PackageOwner, Package.Interface]
          checked.bindings.valuesIterator.map(_.owner).toList.distinct.foreach {
            owner =>
              owner.scope match {
                case Scope.Library(identity) =>
                  val iface = imported.decodedLibraries
                    .get(identity)
                    .flatMap(_.interfaces.find(_.name == owner.packageName))
                    .getOrElse(
                      throw CliException.Basic(
                        show"missing authenticated interface for ${identity._1.name} ${identity._2.render}:${owner.packageName}"
                      )
                    )
                  ownerInterfaces.update(owner, iface)
                case Scope.Local(name) =>
                  val provider = local.getOrElse(
                    name,
                    throw CliException.Basic(
                      show"missing loose implementation for local signature ${name.asString}"
                    )
                  )
                  if (provider.name != owner.packageName)
                    throw CliException.Basic(
                      show"local signature ${name.asString} has no unique loose provider"
                    )
                  ownerInterfaces.update(owner, Package.interfaceOf(provider))
                case Scope.Member(_) | Scope.Predef => ()
              }
          }
          val decoded = ProtoConverter
            .packagesFromProtoScoped(
              bundle.wireBundle,
              checked,
              ownerInterfaces.toMap
            )
            .recover { case error =>
              throw CliException.Basic(
                show"invalid scoped implementation bundle $bundlePath: ${error.getMessage}"
              )
            }
            .get
          decoded.foreach { member =>
            local.update(member.pack.name, member.pack)
            contexts.update(member.pack.name, member.context)
          }

          val allSignatureBundles = {
            val importedBundles =
              checked.scopeMap.imports.valuesIterator.toList.map {
                importedScope =>
                  val signature = imported.signatureBundles.getOrElse(
                    importedScope.identity,
                    throw CliException.Basic(
                      show"missing authenticated signature for ${importedScope.identity._1.name} ${importedScope.identity._2.render}"
                    )
                  )
                  PackageSignatures.Input(
                    importedScope.signature.path,
                    importedScope.signature.label
                  ) -> signature
              }
            val localBundles = SortedSet
              .from(manifest.scopeMaps(bundlePath).directInterfaces)
              .toList
              .filterNot(path =>
                checked.scopeMap.imports.valuesIterator.exists(importedScope =>
                  Order[P].eqv(importedScope.signature.path, path)
                )
              )
              .map(path =>
                PackageSignatures.Input(path, None) -> localSignatures(path)
              )
            val all = importedBundles ::: localBundles
            val paths =
              SortedSet.from(all.map(_._1.path))(using Order[P].toOrdering)
            val declared = SortedSet.from(
              manifest.scopeMaps(bundlePath).directInterfaces
            )(using Order[P].toOrdering)
            val samePaths = paths.size == declared.size && paths.iterator
              .zip(declared.iterator)
              .forall { case (left, right) =>
                Order[P].eqv(left, right)
              }
            if (!samePaths)
              throw CliException.Basic(
                show"loaded interface files do not match scope map for $bundlePath"
              )
            all
          }
          val sourceRequirements = decoded.map { member =>
            PackageSignatures.SourceRequirements(
              member.pack.name,
              member.pack.imports.map(_.pack.name),
              Package.interfaceOf(member.pack).exposedDepPackages
            )
          }
          val resolution = PackageSignatures
            .planScoped(
              allSignatureBundles,
              sourceRequirements,
              checked,
              builtinPredef = true
            )
            .get
          val sourceInterfaces =
            decoded.map(member => Package.interfaceOf(member.pack))
          decoded.foreach { member =>
            val selected = resolution.members(member.pack.name)
            val bound = resolution
              .bindMember(
                member.pack.name,
                sourceInterfaces,
                builtinPredef = true
              )
              .get
            selected.interfaces.zip(bound).foreach {
              case (selectedInterface, interface) =>
                val actual = (selectedInterface.owner.scope match {
                  case Scope.Local(name) =>
                    local.get(name).map(Package.interfaceOf)
                  case Scope.Library(identity) =>
                    imported.decodedLibraries
                      .get(identity)
                      .flatMap(
                        _.interfaces
                          .find(_.name == selectedInterface.owner.packageName)
                      )
                  case _ => None
                }).getOrElse(interface)
                val expectedDigest =
                  PackageSignatures.interfaceDigest(actual).get.blake3
                val declaredDigest =
                  PackageSignatures.interfaceDigest(interface).get.blake3
                if (expectedDigest != declaredDigest)
                  throw CliException.Basic(
                    show"declared interface for ${selectedInterface.owner.packageName.asString} " +
                      s"does not match its selected implementation in ${bundlePath}"
                  )
            }
          }
      }
    }

    val allPackages = PackageMap.fromIterable(
      PackageMap.predefCompiled :: local.valuesIterator.toList
    )
    checkRequirements(
      bundles.map(bundle => bundle.path -> bundle.wireBundle),
      members,
      allPackages,
      unscopedInterfaces
    )
    val legacyImplementations = bundles
      .filter(_.scopedRequirements.isEmpty)
      .flatMap(bundle => bundle.members.toList.flatMap(local.get))
    checkImports(
      exportTags(
        allPackages.toMap.iterator.map { case (name, pack) =>
          name -> pack.exports
        } ++
          unscopedInterfaces.iterator.map { case (name, iface) =>
            name -> iface.exports
          }
      ),
      legacyImplementations
    )

    manifest.externals.foreach { case (owner, symbols) =>
      val pack = (owner.scope match {
        case Scope.Member(name) if name == owner.packageName => local.get(name)
        case Scope.Local(name) if name == owner.packageName  => local.get(name)
        case Scope.Library(identity)                         =>
          imported.decodedLibraries
            .get(identity)
            .flatMap(_.implementations.toMap.get(owner.packageName))
        case Scope.Predef if owner.packageName.isPredef =>
          Some(PackageMap.predefCompiled)
        case _ => None
      }).getOrElse(
        throw CliException.Basic(
          show"native bindings refer to missing scoped package ${owner.scope.show}:${owner.packageName}"
        )
      )
      val declarations = pack.externalDefs.toSet
      symbols.foreach { symbol =>
        if (!declarations(symbol))
          throw CliException.Basic(
            show"native binding ${owner.scope.show}:${owner.packageName}::${symbol.sourceCodeRepr} has no external declaration"
          )
      }
    }

    val declared = SortedSet.from(
      bundles.map(_.path) ::: declaredLibraryPaths ::: otherDeclaredInputs :::
        manifest.scopeMaps.valuesIterator
          .flatMap(input => input.scopeMap :: input.directInterfaces)
          .toList :::
        nativeProviders.valuesIterator.map(_.implementation).toList :::
        checkedMaps.valuesIterator
          .flatMap(_.scopeMap.imports.valuesIterator.map(_.exposuresPath))
          .toList
    )
    val checkedMixed = CheckedMixed(
      SortedMap.from(local),
      SortedMap.from(contexts),
      SortedMap.from(checkedMaps),
      imported.graph,
      imported.decodedLibraries,
      origins,
      manifest.externals,
      nativeProviders,
      declared,
      core,
      unscopedLibraries,
      runtimeSha256
    )
    LoadedMixed(allPackages, members, checkedMixed)
  }

  private def wireImportNames(
      wire: proto.Package,
      member: PackageName
  ): List[PackageName] =
    wire.imports.iterator.map { imported =>
      val raw = wire.strings
        .lift(imported.packageName - 1)
        .getOrElse(
          throw CliException.Basic(
            s"invalid import package name in ${member.asString}"
          )
        )
      PackageName
        .parse(raw)
        .getOrElse(
          throw CliException.Basic(
            s"invalid import package name '$raw' in ${member.asString}"
          )
        )
    }.toList

  /** Resolve every declared implementation pin against the exact bytes the
    * emitter will consume. A symbol or header declaration is not a provider.
    */
  private[bosatsu] def verifyNativeProviders[F[_], P](
      platform: PlatformIO[F, P],
      providers: SortedMap[PackageOwner, LocalRuntimeManifest.NativeProvider[P]]
  ): F[SortedMap[PackageOwner, VerifiedNativeProvider[P]]] = {
    import platform.{moduleIOMonad, pathOrdering, showPath}
    val paths = SortedSet.from(providers.valuesIterator.map(_.implementation))(
      using pathOrdering
    )
    paths.toList
      .traverse { path =>
        platform
          .readBytes(path)
          .adaptError { case err =>
            CliException.Basic(
              show"cannot read native implementation $path: ${err.getMessage}"
            )
          }
          .map(bytes => path -> Algo.hash[Algo.Sha256](bytes))
      }
      .flatMap { hashes =>
        val actualByPath = SortedMap.from(hashes)(using pathOrdering)
        providers.toList
          .traverse { case (owner, provider) =>
            val actual = actualByPath(provider.implementation)
            if (actual.hex == provider.sha256.hex)
              moduleIOMonad.pure(
                owner -> VerifiedNativeProvider(
                  provider.implementation,
                  actual,
                  provider.header,
                  provider.symbols
                )
              )
            else
              moduleIOMonad
                .raiseError[(PackageOwner, VerifiedNativeProvider[P])](
                  CliException.Basic(
                    show"native implementation SHA-256 mismatch for ${provider.implementation} " +
                      s"used by ${owner.scope}:${owner.packageName}: expected ${provider.sha256.hex}, " +
                      s"found ${actual.hex}"
                  )
                )
          }
          .map(values =>
            SortedMap.from(values)(using PackageBindings.packageOwnerOrdering)
          )
      }
  }

  private def decode[P: Show: Order](
      bundles: NonEmptyList[(P, proto.Packages)],
      bindings: SortedMap[PackageName, SortedSet[Identifier.Bindable]]
  ): Try[LocalRuntime[P]] = Try {
    given Ordering[P] = Order[P].toOrdering
    val owners = mutable.Map.empty[PackageName, P]
    val members = SortedMap.from(bundles.toList.map { case (file, bundle) =>
      val names = bundle.packages.iterator
        .map { pack =>
          val raw = ProtoConverter.pname(pack)
          val name = PackageName
            .parse(raw)
            .getOrElse(
              throw CliException.Basic(
                show"invalid package name '$raw' in implementation bundle $file"
              )
            )
          if (name.isPredef)
            throw CliException.Basic(
              show"$file contains Bosatsu/Predef, supplied by the compiler"
            )
          owners.put(name, file).foreach { previous =>
            throw CliException.Basic(
              show"duplicate implementation of $name in $previous and $file"
            )
          }
          name
        }
        .toList
        .sorted
      file -> NonEmptyList
        .fromList(names)
        .getOrElse(
          throw CliException.Basic(show"empty implementation bundle $file")
        )
    })

    // Inspect each bundle's whole-bundle requirements before package
    // extraction, naming the bundle in any rejection. Then decode jointly so
    // imports can bind to actual declarations across bundle boundaries. The
    // codec uses the compiler's implicit Predef interface.
    bundles.toList.foreach { case (file, bundle) =>
      ProtoConverter
        .validateStandalonePackageBundles(bundle :: Nil)
        .recover { case err =>
          throw CliException.Basic(
            show"invalid implementation bundle $file: ${err.getMessage}"
          )
        }
        .get
    }
    val (_, decoded) =
      ProtoConverter
        .packagesFromProto(Nil, bundles.toList.flatMap(_._2.packages))
        .recover { case err =>
          throw CliException.Basic(
            s"invalid local implementation graph: ${err.getMessage}"
          )
        }
        .get
    val packages = PackageMap.fromIterable(PackageMap.predefCompiled :: decoded)
    checkImports(packages)
    checkRequirements(
      bundles.toList,
      members,
      packages,
      SortedMap.empty[PackageName, Package.Interface]
    )
    bindings.foreach { case (name, symbols) =>
      val pack = packages.toMap.getOrElse(
        name,
        throw CliException.Basic(
          show"native bindings refer to missing package $name"
        )
      )
      val declarations = pack.externalDefs.toSet
      symbols.foreach { symbol =>
        if (!declarations(symbol))
          throw CliException.Basic(
            show"native binding $name::${symbol.sourceCodeRepr} has no external declaration"
          )
      }
    }
    new LocalRuntime(packages, members, bindings, None)
  }

  // Legacy packages also retain the caller's imported names and value types.
  // Imported type definitions can already be rebound to the implementation by
  // the codec. Check their original export names and owners here.
  private def checkImports(packages: PackageMap.Compiled): Unit =
    checkImports(
      exportTags(packages.toMap.iterator.map { case (name, pack) =>
        name -> pack.exports
      }),
      packages.toMap.valuesIterator.toList
    )

  private type ExportTags =
    Map[PackageName, Map[Identifier, List[Referant[Kind.Arg]]]]

  private def exportTags(
      providers: Iterator[(PackageName, List[ExportedName[Referant[Kind.Arg]]])]
  ): ExportTags =
    providers.map { case (name, exports) =>
      name -> exports.groupMap(_.name)(_.tag)
    }.toMap

  private def checkImports(
      exports: ExportTags,
      implementations: Iterable[Package.Compiled]
  ): Unit = {
    def matches(a: Referant[Kind.Arg], b: Referant[Kind.Arg]): Boolean =
      (a, b) match {
        case (Referant.Value(x), Referant.Value(y))       => x.sameAs(y)
        case (Referant.DefinedT(x), Referant.DefinedT(y)) =>
          x.toTypeConst == y.toTypeConst
        case (Referant.Constructor(x, cx), Referant.Constructor(y, cy)) =>
          x.toTypeConst == y.toTypeConst && cx.name == cy.name
        case (Referant.TypeAliasT(x), Referant.TypeAliasT(y)) =>
          x.toTypeConst == y.toTypeConst
        case _ => false
      }

    implementations.foreach { pack =>
      pack.imports.foreach { imp =>
        val provider = imp.pack.name
        exports.get(provider).foreach { names =>
          imp.items.toList.foreach { item =>
            val current = names.getOrElse(item.originalName, Nil)
            if (
              !item.tag.forall(expected => current.exists(matches(expected, _)))
            )
              throw CliException.Basic(
                show"stale import in ${pack.name}: $provider::${item.originalName.sourceCodeRepr} no longer exports the required declaration"
              )
          }
        }
      }
    }
  }

  /** `libraries` holds the exported interfaces of the selected toolchain core
    * and of the library roots, if any. No loose bundle supplies those packages,
    * so a requirement on one is checked against its library's own interface.
    */
  private def checkRequirements[P: Show](
      bundles: List[(P, proto.Packages)],
      members: SortedMap[P, NonEmptyList[PackageName]],
      packages: PackageMap.Compiled,
      libraries: SortedMap[PackageName, Package.Interface]
  ): Unit = {
    // Cache only inside this graph load. Several callers can share a wide
    // provider and the next worker request can replace the bytes at its path.
    val verified = mutable.Map.empty[PackageName, (String, List[PackageName])]
    bundles.foreach { case (file, bundle) =>
      val local = members(file).toList.toSet
      val imports = local.iterator.flatMap(packages.toMap(_).imports)
      bundle.buildRequirements match {
        case None =>
          // The legacy codec can rebind a constructor to the *current*
          // owner's layout. A match compiled against an older family can
          // have lost branches already; re-reading that owner cannot prove
          // exhaustiveness. Builtins and same-bundle types have one owner.
          val unverifiable = for {
            imp <- imports
            item <- imp.items.toList.iterator
            ref <- item.tag.toList.iterator
            pn <- ref.depPackages.iterator if !pn.isPredef && !local(pn)
          } yield pn
          val owners = unverifiable.toSet.toList.sorted
          if (owners.nonEmpty)
            throw CliException.Basic(
              show"recompile legacy bundle $file to verify external types from ${owners.map(_.asString).mkString(", ")}"
            )
        case Some(requirements) =>
          PackageSignatures
            .parseBuildRequirements(requirements)
            .recover { case err =>
              throw CliException.Basic(show"${err.getMessage} in $file")
            }
            .get match {
            case PackageSignatures.ParsedBuildRequirements.Legacy(records) =>
              checkInterfaceRequirements(
                file,
                local,
                imports.map(_.pack.name).toList,
                records,
                pn =>
                  packages.toMap
                    .get(pn)
                    .map(Package.interfaceOf)
                    .orElse(libraries.get(pn)),
                verified
              )
            case PackageSignatures.ParsedBuildRequirements.Scoped(_) =>
              // validateStandalonePackageBundles has already rejected library
              // and local signature owners, and required a same-bundle member
              // binding for every import. A scoped bundle loaded here is
              // therefore self-contained and has no interface requirements.
              ()
          }
      }
    }
  }

  private def checkInterfaceRequirements[P: Show](
      file: P,
      local: Set[PackageName],
      imports: List[PackageName],
      requirements: List[PackageSignatures.InterfaceDigest],
      interfaceOf: PackageName => Option[Package.Interface],
      verified: mutable.Map[PackageName, (String, List[PackageName])]
  ): Unit = {
    val recorded = mutable.Set.empty[PackageName]
    val needed = mutable.Set.empty[PackageName]
    needed ++= imports
    requirements.foreach { req =>
      val pn = req.packageName
      if (pn.isPredef || local(pn) || !recorded.add(pn))
        throw CliException.Basic(
          show"unexpected or repeated interface requirement $pn in $file"
        )
      val (digest, exposed) = verified.getOrElseUpdate(
        pn, {
          val iface = interfaceOf(pn).getOrElse(
            throw CliException.Basic(
              show"missing implementation of $pn required by $file"
            )
          )
          (
            PackageSignatures.interfaceDigest(iface).get.blake3,
            iface.exposedDepPackages
          )
        }
      )
      if (digest != req.blake3)
        throw CliException.Basic(
          show"stale interface for $pn in $file: expected ${req.blake3}, found $digest"
        )
      needed ++= exposed
    }
    val missing = needed.iterator
      .filterNot(n => n.isPredef || local(n) || recorded(n))
      .toList
      .sorted
    if (missing.nonEmpty)
      throw CliException.Basic(
        show"missing interface requirements in $file: ${missing.map(_.asString).mkString(", ")}"
      )
  }
}
