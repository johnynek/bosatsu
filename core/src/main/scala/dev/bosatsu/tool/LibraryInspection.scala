package dev.bosatsu.tool

import _root_.bosatsu.{TypedAst => proto}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.{
  Bytes,
  Json,
  Kind,
  PackageName,
  PackageSignatures,
  PlatformIO
}
import dev.bosatsu.graph.CanPromise
import dev.bosatsu.hashing.Algo
import dev.bosatsu.library.{
  DeclaredReleases,
  DecodedLibrary,
  DecodedLibraryWithDeps,
  LibraryDependencyVisibility,
  LibraryIdentity,
  Name,
  StandInError,
  VerifiedLibraryGraph,
  VerifiedLibrarySnapshot,
  Version,
  libraryIdentityOrdering,
  libraryIdentityText
}
import dev.bosatsu.tool.PackageBindings.{
  PublicIndex,
  PublicPackage,
  PublicProvider
}
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable
import scala.util.Try

/** Caller-declared files available to a full library inspection. The same
  * identity may have multiple paths so the verifier can authenticate aliases
  * and reject conflicting bytes instead of silently selecting one.
  */
private[bosatsu] object LibraryInspection {
  final case class DeclaredLibraryFile[Path](
      name: Name,
      version: Version,
      path: Path,
      hashes: List[String],
      // Older releases of this major version whose dependency edges this
      // file answers; see DeclaredReleases.
      standsInFor: List[Version]
  )

  final case class DependencyContext[Path](
      libraries: List[DeclaredLibraryFile[Path]]
  ) {

    /** Which declared release answers each recorded dependency edge. */
    def releases: Either[StandInError, DeclaredReleases] =
      DeclaredReleases.of(
        libraries.map(library =>
          (library.name, library.version) -> library.standsInFor
        )
      )
  }

  /** Authenticated imported inputs shared by graph validation and compilation.
    * Signature bundles are the exact parsed bytes checked against the
    * authenticated public projections, keyed by their declared library.
    */
  final case class ImportedInputs[Path](
      graph: Option[VerifiedLibraryGraph[Path]],
      publicIndex: PublicIndex,
      signatureBundles: SortedMap[LibraryIdentity, proto.Interfaces],
      decodedLibraries: SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]]
  )

  final private case class RawLibraryFile(
      name: Name,
      version: Version,
      path: String,
      hashes: List[String],
      standsInFor: List[Version]
  )

  final private case class RawDependencyContext(libraries: List[RawLibraryFile])

  private given Ordering[LibraryIdentity] = libraryIdentityOrdering

  final private[bosatsu] case class DescriptorEntry(
      visibility: LibraryDependencyVisibility,
      identity: LibraryIdentity,
      hashes: List[String],
      uris: List[String]
  )

  private def visibilityName(visibility: LibraryDependencyVisibility): String =
    visibility match {
      case LibraryDependencyVisibility.Public                 => "public"
      case LibraryDependencyVisibility.Private                => "private"
      case LibraryDependencyVisibility.UnusedTransitivePublic =>
        "unused_transitive_public"
    }

  private def identityJson(identity: LibraryIdentity): Json =
    Json.JObject(
      List(
        "name" -> Json.JString(identity._1.name),
        "version" -> Json.JString(identity._2.render)
      )
    )

  private def stringsJson(values: IterableOnce[String]): Json =
    Json.JArray(values.iterator.map(Json.JString(_)).toVector)

  private def identitiesJson(values: Iterable[LibraryIdentity]): Json =
    Json.JArray(values.iterator.map(identityJson).toVector)

  private def compareStrings(left: List[String], right: List[String]): Int = {
    @annotation.tailrec
    def loop(leftRest: List[String], rightRest: List[String]): Int =
      (leftRest, rightRest) match {
        case (Nil, Nil)                                     => 0
        case (Nil, _)                                       => -1
        case (_, Nil)                                       => 1
        case (leftHead :: leftTail, rightHead :: rightTail) =>
          val comparison = leftHead.compareTo(rightHead)
          if (comparison == 0) loop(leftTail, rightTail) else comparison
      }
    loop(left, right)
  }

  private def descriptorJson(snapshot: VerifiedLibrarySnapshot[?]): Json =
    snapshot.protoLib.descriptor match {
      case None        => Json.JNull
      case Some(value) =>
        Json.JObject(
          List(
            "version" -> value.version.fold[Json](Json.JNull)(_ =>
              Json.JString(snapshot.version.render)
            ),
            "hashes" -> stringsJson(value.hashes),
            "uris" -> stringsJson(value.uris)
          )
        )
    }

  private[bosatsu] def dependencyEntries(
      library: proto.Library,
      identity: LibraryIdentity
  ): Either[String, List[DescriptorEntry]] = {
    val dependencies =
      library.publicDependencies.toList.map(
        LibraryDependencyVisibility.Public -> _
      ) :::
        library.privateDependencies.toList.map(
          LibraryDependencyVisibility.Private -> _
        ) :::
        library.unusedTransitivePublicDependencies.toList.map(
          LibraryDependencyVisibility.UnusedTransitivePublic -> _
        )

    dependencies
      .traverse { case (visibility, dependency) =>
        val owner = s"${identity._1.name} ${identity._2.render}"
        for {
          descriptor <- dependency.desc.toRight(
            s"missing descriptor for dependency '${dependency.name}' of $owner"
          )
          version <- descriptor.version.toRight(
            s"missing version for dependency '${dependency.name}' of $owner"
          )
          targetVersion <- Version
            .fromProtoChecked(version)
            .toRight(
              s"invalid version for dependency '${dependency.name}' of $owner"
            )
          _ <- Either.cond(
            descriptor.hashes.nonEmpty,
            (),
            s"missing expected hashes for dependency '${dependency.name}' of $owner"
          )
        } yield DescriptorEntry(
          visibility,
          (Name(dependency.name), targetVersion),
          descriptor.hashes.toList,
          descriptor.uris.toList
        )
      }
      .map(_.sortWith { (left, right) =>
        val visibility = left.visibility.rank.compare(right.visibility.rank)
        if (visibility != 0) visibility < 0
        else {
          val identity = summon[Ordering[LibraryIdentity]].compare(
            left.identity,
            right.identity
          )
          if (identity != 0) identity < 0
          else {
            val hashes = compareStrings(left.hashes, right.hashes)
            if (hashes != 0) hashes < 0
            else compareStrings(left.uris, right.uris) < 0
          }
        }
      })
  }

  /** Version-1 file-only descriptor metadata for an already authenticated root.
    * This deliberately inspects only the root snapshot; callers may use the
    * returned descriptors to acquire children before constructing a full graph.
    */
  def descriptorProjection[Path](
      snapshot: VerifiedLibrarySnapshot[Path]
  ): Either[String, Json] = {
    val identity = (snapshot.name, snapshot.version)
    for {
      entries <- dependencyEntries(snapshot.protoLib, identity)
    } yield Json.JObject(
      List(
        "schema_version" -> Json.JNumberStr("1"),
        "identity" -> identityJson(identity),
        "digests" -> Json.JObject(
          List(
            "sha256" -> Json.JString(snapshot.sha256.hex),
            "blake3" -> Json.JString(snapshot.blake3.hex)
          )
        ),
        "descriptor" -> descriptorJson(snapshot),
        "dependencies" -> Json.JArray(entries.iterator.map { entry =>
          Json.JObject(
            List(
              "identity" -> identityJson(entry.identity),
              "visibility" -> Json.JString(visibilityName(entry.visibility)),
              "hashes" -> stringsJson(entry.hashes),
              "uris" -> stringsJson(entry.uris)
            )
          )
        }.toVector)
      )
    )
  }

  /** Step 0s: the caller declares the root's direct dependency edges, and the
    * root's descriptor must contain exactly those edges. A public or legacy
    * unused-transitive-public edge must be declared public and a private edge
    * private, and every declared identity must be the target of an edge of the
    * same class. Only identities are compared: graph verification then
    * authenticates the file the caller supplies for each edge, against the
    * edge's pins when the recorded release answers it and against the supplied
    * file's own declared pins when a stand-in does. Every mismatch is reported,
    * in identity order.
    *
    * The target of an edge is the release that answers it among `releases`, so
    * the caller declares a stand-in, not the release the root recorded.
    */
  def checkDeclaredDependencies[P](
      root: VerifiedLibrarySnapshot[P],
      releases: DeclaredReleases,
      declaredPublic: List[LibraryIdentity],
      declaredPrivate: List[LibraryIdentity]
  ): Either[String, Unit] = {
    given Ordering[LibraryIdentity] = libraryIdentityOrdering
    val publicClass = "public"
    val privateClass = "private"
    val rootText = libraryIdentityText((root.name, root.version))
    def classes(
        entries: List[(LibraryIdentity, String)]
    ): SortedMap[LibraryIdentity, SortedSet[String]] =
      entries.foldLeft(SortedMap.empty[LibraryIdentity, SortedSet[String]]) {
        case (all, (identity, edgeClass)) =>
          all.updated(
            identity,
            all.getOrElse(identity, SortedSet.empty[String]) + edgeClass
          )
      }

    VerifiedLibraryGraph
      .directDependencies(root)
      .flatMap { recordedEdges =>
        recordedEdges.traverse { case (visibility, recorded) =>
          releases
            .resolve(recorded)
            .bimap(
              error => s"${error.message} for a dependency of $rootText",
              target => (visibility, recorded, target)
            )
        }
      }
      .flatMap { edges =>
        // What each stand-in answers for, so a report names both releases.
        val recordedBy =
          edges.foldLeft(SortedMap.empty[LibraryIdentity, SortedSet[Version]]) {
            case (all, (_, recorded, target))
                if !summon[Ordering[LibraryIdentity]].equiv(recorded, target) =>
              all.updated(
                target,
                all.getOrElse(target, SortedSet.empty[Version]) + recorded._2
              )
            case (all, _) => all
          }
        def text(identity: LibraryIdentity): String = {
          val standsInFor = recordedBy
            .get(identity)
            .fold(List.empty[String])(_.toList.map(_.render))
          libraryIdentityText(identity) +
            (if (standsInFor.isEmpty) ""
             else s" (standing in for ${standsInFor.mkString(", ")})")
        }
        val actual = classes(edges.map { case (visibility, _, target) =>
          target -> (visibility match {
            case LibraryDependencyVisibility.Private => privateClass
            case LibraryDependencyVisibility.Public |
                LibraryDependencyVisibility.UnusedTransitivePublic =>
              publicClass
          })
        })
        val declared = classes(
          declaredPublic.map(_ -> publicClass) ::: declaredPrivate
            .map(_ -> privateClass)
        )
        val problems = (actual.keySet ++ declared.keySet).toList.flatMap {
          identity =>
            val edgeClasses =
              actual.getOrElse(identity, SortedSet.empty[String])
            val declaredClasses =
              declared.getOrElse(identity, SortedSet.empty[String])
            if (edgeClasses === declaredClasses) Nil
            else if (edgeClasses.isEmpty)
              List(
                s"${text(identity)} is declared ${declaredClasses.mkString(" and ")} but is not a dependency"
              )
            else if (declaredClasses.isEmpty)
              List(
                s"${edgeClasses.mkString(" and ")} dependency ${text(identity)} is not declared" +
                  releases.missingHint(identity)
              )
            else
              List(
                s"${edgeClasses.mkString(" and ")} dependency ${text(identity)} is declared " +
                  declaredClasses.mkString(" and ")
              )
        }
        Either.cond(
          problems.isEmpty,
          (),
          s"declared dependencies of $rootText do not match its descriptor: " +
            problems.mkString("; ")
        )
      }
  }

  /** The existing protobuf signature format is the public interface projection.
    * It intentionally contains no artifact paths, hashes, or implementation
    * data.
    */
  def signatureProjection(
      library: DecodedLibrary[Algo.Blake3]
  ): Try[proto.Interfaces] =
    PackageSignatures.encode(library.interfaces)

  /** Search public dependency edges once for all the packages exposed by a
    * library. Breadth-first discovery preserves the first shortest witness.
    * Reversed paths share tails until we retain a witness for an actual owner.
    */
  private def providerPaths[Path](
      graph: VerifiedLibraryGraph[Path],
      referring: LibraryIdentity,
      candidates: Set[LibraryIdentity]
  ): Map[LibraryIdentity, List[LibraryIdentity]] = {
    val pending = mutable.ArrayDeque(List(referring))
    val seen = mutable.Set(referring)
    val paths = mutable.Map.empty[LibraryIdentity, List[LibraryIdentity]]
    while (pending.nonEmpty && paths.size < candidates.size) {
      val path = pending.removeHead()
      val current = path.head
      if (candidates(current)) paths.update(current, path.reverse)
      if (paths.size < candidates.size)
        graph.dependencyEdges(current).foreach { edge =>
          if (
            edge.visibility != LibraryDependencyVisibility.Private && seen.add(
              edge.targetIdentity
            )
          )
            pending.append(edge.targetIdentity :: path)
        }
    }
    paths.toMap
  }

  /** Compute typed public package ownership in each decoded scope. Public and
    * legacy unused-transitive-public edges are followed; private implementation
    * edges remain present only in the implementation projection.
    */
  def publicIndex[Path](
      graph: VerifiedLibraryGraph[Path],
      decoded: SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]],
      pathText: Path => String
  ): Either[String, PublicIndex] =
    publicIndex(graph, decoded, graph.identities, pathText)

  /** Project the authenticated graph for one set of caller-visible roots.
    * Several scope maps can share the authenticated union while exposing
    * different library closures to their members.
    */
  private[bosatsu] def publicIndex[Path](
      graph: VerifiedLibraryGraph[Path],
      decoded: SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]],
      visibleIdentities: List[LibraryIdentity],
      pathText: Path => String
  ): Either[String, PublicIndex] = {
    val visible = visibleIdentities.toSet
    val ownersByPackage = decoded.iterator
      .flatMap { case (id, library) =>
        if (visible(id)) library.publicPackageNames.iterator.map(_ -> id)
        else Iterator.empty
      }
      .toList
      .groupMap(_._1)(_._2)

    def oneLibrary(
        identity: LibraryIdentity
    ): Either[String, List[PublicPackage]] =
      decoded
        .get(identity)
        .toRight(
          s"missing decoded library ${identity._1.name} ${identity._2.render}"
        )
        .flatMap { library =>
          val interfaces =
            library.interfaces.sortBy(_.name.asString).map { iface =>
              iface -> iface
                .visibleDepPackages[Kind.Arg]
                .filterNot(_ == iface.name)
                .distinct
                .sorted
            }
          val required =
            interfaces.iterator.flatMap(_._2).filterNot(_.isPredef).toSet
          val candidateOwners =
            required.iterator.flatMap(ownersByPackage.getOrElse(_, Nil)).toSet
          val paths = providerPaths(graph, identity, candidateOwners)
          val providersByPackage = required.iterator.map { name =>
            name -> ownersByPackage
              .getOrElse(name, Nil)
              .flatMap(owner => paths.get(owner).map(owner -> _))
          }.toMap
          interfaces.traverse { case (iface, exposed) =>
            exposed
              .traverse { packageName =>
                if (packageName == PackageName.PredefName) {
                  Right(packageName -> PublicProvider.CompilerPredef)
                } else {
                  val providers = providersByPackage(packageName)
                  val sourcePath =
                    graph.snapshot(identity).fold(identity._1.name) { snapshot =>
                      pathText(snapshot.path)
                    }
                  providers match {
                    case Nil =>
                      Left(
                        s"missing provider for exposed package ${packageName.asString} " +
                          s"from ${identity._1.name} ${identity._2.render} at $sourcePath"
                      )
                    case (provider, witness) :: Nil =>
                      Right(
                        packageName -> PublicProvider.Library(provider, witness)
                      )
                    case many =>
                      val details = many
                        .map { case (provider, witness) =>
                          val path = witness
                            .map(id => s"${id._1.name} ${id._2.render}")
                            .mkString(" -> ")
                          s"${provider._1.name} ${provider._2.render} via $path"
                        }
                        .mkString("; ")
                      Left(
                        s"ambiguous providers for exposed package ${packageName.asString} " +
                          s"from ${identity._1.name} ${identity._2.render} at $sourcePath: $details"
                      )
                  }
                }
              }
              .map { edges =>
                PublicPackage(
                  identity,
                  iface.name,
                  SortedMap.from(edges)(using summon[Ordering[PackageName]])
                )
              }
          }
        }

    visibleIdentities.distinct.sorted.traverse(oneLibrary).map { entries =>
      PackageBindings.indexFromPackages(entries.flatten, visibleIdentities)
    }
  }

  /** Preserve the established version-1 exposure projection while exposing its
    * typed records to scoped binding validation.
    */
  def exposureProjection[Path](
      graph: VerifiedLibraryGraph[Path],
      decoded: SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]],
      pathText: Path => String
  ): Either[String, Json] =
    publicIndex(graph, decoded, pathText).map(_.toJson)

  /** List package membership independently from both public signatures and full
    * artifact references.
    */
  def membershipProjection[Path](
      graph: VerifiedLibraryGraph[Path],
      decoded: SortedMap[LibraryIdentity, DecodedLibrary[Algo.Blake3]]
  ): Either[String, Json] =
    graph.identities
      .traverse { identity =>
        decoded
          .get(identity)
          .toRight(
            s"missing decoded library ${identity._1.name} ${identity._2.render}"
          )
          .map { library =>
            Json.JObject(
              List(
                "identity" -> identityJson(identity),
                "internal_packages" -> stringsJson(
                  library.internalPackageNames.iterator.map(_.asString)
                ),
                "exported_packages" -> stringsJson(
                  library.publicPackageNames.iterator.map(_.asString)
                )
              )
            )
          }
      }
      .map { entries =>
        Json.JObject(
          List(
            "schema_version" -> Json.JNumberStr("1"),
            "libraries" -> Json.JArray(entries.toVector)
          )
        )
      }

  /** Reference the verified source artifacts and every scoped edge rather than
    * defining a second codec for library implementations.
    */
  def implementationProjection[Path](
      graph: VerifiedLibraryGraph[Path],
      pathText: Path => String
  ): Json = {
    val artifacts = graph.identities.map { identity =>
      val snapshot = graph.snapshot(identity).get
      val paths =
        graph.aliases(identity).map(s => pathText(s.path)).distinct.sorted
      Json.JObject(
        List(
          "identity" -> identityJson(identity),
          "sha256" -> Json.JString(snapshot.sha256.hex),
          "blake3" -> Json.JString(snapshot.blake3.hex),
          "paths" -> stringsJson(paths)
        )
      )
    }
    val edges = graph.edges.map { edge =>
      Json.JObject(
        List(
          "from" -> identityJson(edge.referringIdentity),
          "to" -> identityJson(edge.targetIdentity)
        ) ::: (
          // Present only when `to` stands in for the release `from` recorded;
          // `hashes` and `uris` are then those of the recorded release.
          if (edge.isStandIn)
            List("recorded" -> identityJson(edge.recordedIdentity))
          else Nil
        ) ::: List(
          "visibility" -> Json.JString(visibilityName(edge.visibility)),
          "hashes" -> stringsJson(edge.expectedHashes),
          "uris" -> stringsJson(edge.mirrorUris),
          "witness_path" -> identitiesJson(edge.witnessPath)
        )
      )
    }
    Json.JObject(
      List(
        "schema_version" -> Json.JNumberStr("1"),
        "root" -> identityJson(graph.rootIdentity),
        "artifacts" -> Json.JArray(artifacts.toVector),
        "edges" -> Json.JArray(edges.toVector)
      )
    )
  }

  private val rawLibraryFileReader: Json.Reader[RawLibraryFile] =
    BuildManifest.obj("declared library file") { from =>
      for {
        _ <- BuildManifest.onlyFields(
          from,
          "declared library file",
          Set("name", "version", "path", "hashes", "stands_in_for")
        )
        name <- from.field[Name]("name")(using BuildManifest.libraryName)
        version <- from.field[Version]("version")
        path <- from.field[String]("path")(using BuildManifest.nonEmpty)
        hashes <- from.field[List[String]]("hashes")(using
          Json.Reader.listReader(using BuildManifest.nonEmpty)
        )
        _ <- Either.cond(
          hashes.nonEmpty,
          (),
          (
            "expected at least one recorded hash",
            from.j,
            from.path.key("hashes")
          )
        )
        standsInFor <- from
          .optional[List[Version]]("stands_in_for")(using
            Json.Reader.listReader(using Version.versionReader)
          )
          .map(_.getOrElse(Nil))
        _ <- standsInFor.traverse_ { older =>
          DeclaredReleases.checkStandIn(name, version, older).leftMap { error =>
            (error.message, from.j, from.path.key("stands_in_for"))
          }
        }
      } yield RawLibraryFile(name, version, path, hashes, standsInFor)
    }

  private val rawContextReader: Json.Reader[RawDependencyContext] =
    BuildManifest.obj("library dependency context") { from =>
      for {
        _ <- BuildManifest.version1(from)
        _ <- BuildManifest.onlyFields(
          from,
          "library dependency context",
          Set("schema_version", "libraries")
        )
        libraries <- from.field[List[RawLibraryFile]]("libraries")(using
          Json.Reader.listReader(using rawLibraryFileReader)
        )
      } yield RawDependencyContext(libraries)
    }

  /** Read only the context JSON. Paths are interpreted by the platform's
    * argument parser; the declarations do not trigger file reads or fetching.
    */
  def readDependencyContext[F[_], Path](
      platform: PlatformIO[F, Path],
      file: Path
  ): F[DependencyContext[Path]] = {
    import platform.{moduleIOMonad, showPath}

    BuildManifest.read(platform, file, rawContextReader).flatMap { raw =>
      raw.libraries.zipWithIndex
        .traverse { case (library, index) =>
          moduleIOMonad.fromEither(
            platform
              .path(library.path)
              .toEither
              .leftMap { errors =>
                CliException.Basic(
                  show"invalid dependency path '${library.path}' in $file at " +
                    s"/libraries[$index].path: ${errors.toList.mkString(", ")}"
                )
              }
              .map { path =>
                DeclaredLibraryFile(
                  library.name,
                  library.version,
                  path,
                  library.hashes,
                  library.standsInFor
                )
              }
          )
        }
        .map(DependencyContext(_))
    }
  }

  /** Authenticate all imported scopes and retain the signature bundles that
    * were checked against their authenticated projections. Consumers must use
    * these parsed bundles rather than reopening the signature paths after
    * verification.
    */
  def loadImportedInputs[F[_], Path](
      platform: PlatformIO[F, Path],
      scopeMap: PackageBindings.ScopeMap[Path],
      dependencyContext: DependencyContext[Path],
      toolchain: ToolchainManifest
  )(using CanPromise[F]): F[ImportedInputs[Path]] =
    loadImportedInputs(
      platform,
      List(scopeMap),
      Nil,
      dependencyContext,
      Some(toolchain.core)
    )

  /** Authenticate the union of imported roots for several loose bundles in a
    * single graph operation. Additional roots are used for an explicitly
    * selected core artifact, even when no package member directly imports it.
    */
  def loadImportedInputs[F[_], Path](
      platform: PlatformIO[F, Path],
      scopeMaps: List[PackageBindings.ScopeMap[Path]],
      additionalRoots: List[LibraryIdentity],
      dependencyContext: DependencyContext[Path],
      core: Option[ToolchainManifest.Core]
  )(using CanPromise[F]): F[ImportedInputs[Path]] = {
    import platform.{moduleIOMonad, pathOrdering, showPath}

    val importedScopes = scopeMaps.flatMap(_.imports.valuesIterator.toList)
    val rootIdentities =
      (importedScopes.map(_.identity) ::: additionalRoots).distinct.sorted
    NonEmptyList.fromList(rootIdentities) match {
      case None =>
        val empty = PackageBindings.indexFromPackages(Nil, Nil)
        moduleIOMonad.pure(
          ImportedInputs(
            None,
            empty,
            SortedMap.empty[LibraryIdentity, proto.Interfaces],
            SortedMap.empty[LibraryIdentity, DecodedLibrary[Algo.Blake3]]
          )
        )
      case Some(roots) =>
        for {
          graph <- VerifiedLibraryGraph.verifyDeclaredRoots(
            platform,
            roots,
            dependencyContext
          )
          _ <- moduleIOMonad.fromEither(
            core
              .traverse_(ToolchainManifest.validateCoreReferences(graph, _))
              .leftMap(CliException.Basic(_))
          )
          (_, decoded) <- DecodedLibraryWithDeps
            .decodeVerifiedGraphWithLibraries(graph)
          publicIndex <- moduleIOMonad.fromEither(
            LibraryInspection
              .publicIndex(graph, decoded, platform.pathToString)
              .leftMap(CliException.Basic(_))
          )
          // A signature file may represent several library identities. Read it
          // once so every identity is checked against the same snapshot.
          signaturesByPath <- SortedSet
            .from(importedScopes.map(_.signature.path))
            .toList
            .traverse { path =>
              platform
                .readInterfaceBundle(path)
                .adaptError { case error =>
                  CliException.Basic(
                    show"cannot read imported interface $path: ${error.getMessage}"
                  )
                }
                .map(path -> _)
            }
            .map(SortedMap.from(_))
          signatureBundles <- importedScopes.traverse { imported =>
            // Graph decoding includes every root passed to verifyDeclaredRoots.
            moduleIOMonad
              .fromTry(signatureProjection(decoded(imported.identity)))
              .flatMap { expected =>
                val actual = signaturesByPath(imported.signature.path)
                if (
                  Bytes
                    .fromMessage(actual)
                    .sameBytes(Bytes.fromMessage(expected))
                )
                  moduleIOMonad.pure(imported.identity -> actual)
                else
                  moduleIOMonad.raiseError(
                    CliException.Basic(
                      show"imported interface ${imported.signature.path} does not match " +
                        s"${imported.identity._1.name} ${imported.identity._2.render}"
                    )
                  )
              }
          }
        } yield ImportedInputs(
          Some(graph),
          publicIndex,
          SortedMap.from(signatureBundles),
          decoded
        )
    }
  }
}
