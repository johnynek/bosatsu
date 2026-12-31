package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.{Applicative, MonadError}
import cats.data.{NonEmptyChain, StateT, Validated, ValidatedNec}
import cats.syntax.all._
import dev.bosatsu.hashing.{Algo, Hashed, HashValue}
import dev.bosatsu.graph.CanPromise
import dev.bosatsu.tool.CliException
import dev.bosatsu.{
  Kind,
  Package,
  PackageName,
  PackageMap,
  ProtoConverter,
  Referant
}
import scala.collection.immutable.{SortedMap, SortedSet}
import org.typelevel.paiges.Doc

/** A major release needs the previous artifact's hash and history, but never
  * uses its packages. They may require a different runtime. Only fully decoded
  * libraries can be used as dependencies or compared by API.
  */
sealed trait PreviousLibrary[A] {
  def version: Version
  def hashValue: HashValue[A]
  def protoLib: proto.Library
  def publicDepsForDiff: List[proto.LibDependency]
}

object PreviousLibrary {
  final private[library] case class History[A](
      version: Version,
      hashValue: HashValue[A],
      protoLib: proto.Library
  ) extends PreviousLibrary[A] {
    def publicDepsForDiff: List[proto.LibDependency] = Nil
  }

  private def historyOnly[A](
      lib: Hashed[A, proto.Library],
      next: Version
  ): Option[History[A]] =
    Library.getVersion(lib.arg).collect {
      case v if v.justBefore(next) && v.diffKindTo(next).isMajor =>
        History(v, lib.hash, lib.arg)
    }

  private[bosatsu] def load[F[_]: Applicative, A](
      lib: Hashed[A, proto.Library],
      next: Version
  )(
      decode: Hashed[A, proto.Library] => F[DecodedLibrary[A]]
  ): F[PreviousLibrary[A]] =
    historyOnly(lib, next) match {
      case Some(history) => Applicative[F].pure(history)
      case None          => decode(lib).widen[PreviousLibrary[A]]
    }

  // Resolve the old public dependencies before decoding. Both the previous
  // packages and the API comparison need their interfaces. A major release
  // skips both operations, even if the old dependencies are unavailable.
  private[bosatsu] def loadForAssembly[F[_], A: Algo](
      previous: Option[Hashed[A, proto.Library]],
      next: Version,
      supplied: Map[(Name, Version), DecodedLibrary[A]]
  )(
      resolvePublic: List[proto.LibDependency] => F[List[DecodedLibrary[A]]]
  )(implicit
      F: MonadError[F, Throwable],
      C: CanPromise[F]
  ): F[(Option[PreviousLibrary[A]], List[DecodedLibrary[A]])] =
    previous match {
      case None      => F.pure((None, Nil))
      case Some(lib) =>
        historyOnly(lib, next) match {
          case Some(history) => F.pure((Some(history), Nil))
          case None          =>
            resolvePublic(lib.arg.publicDependencies.toList).flatMap { public =>
              val available =
                supplied ++ public.map(dep => (dep.name, dep.version) -> dep)
              val interfaces = DecodedLibrary.allDeps(lib.arg).flatMap { dep =>
                available
                  .get((Name(dep.name), Library.versionOrZero(dep)))
                  .toList
                  .flatMap(_.interfaces)
              }
              DecodedLibrary
                .decode(lib, interfaces)
                .map(decoded => (Some(decoded), public))
            }
        }
    }
}

case class DecodedLibrary[A](
    name: Name,
    version: Version,
    hashValue: HashValue[A],
    protoLib: proto.Library,
    interfaces: List[Package.Interface],
    implementations: PackageMap.Typed[Any]
) extends PreviousLibrary[A] {
  def publicDepsForDiff: List[proto.LibDependency] =
    protoLib.publicDependencies.toList

  def docBaseUrl: Option[String] =
    DecodedLibrary.normalizeDocBaseUrl(protoLib.docBaseUrl)

  lazy val interfaceMap: PackageMap.Interface =
    PackageMap.fromIterable[Nothing, Nothing, Referant[Kind.Arg], Unit](
      interfaces
    )

  lazy val internalPackageNames: SortedSet[PackageName] =
    implementations.toMap.keySet

  lazy val missingInterfaceImplementations: List[PackageName] =
    interfaces.iterator
      .map(_.name)
      .filterNot(internalPackageNames)
      .toList
      .sorted

  def isFullLibrary: Boolean =
    missingInterfaceImplementations.isEmpty

  lazy val publicPackageNames: SortedSet[PackageName] =
    interfaceMap.toMap.keySet

  lazy val toHashed: Hashed[A, proto.Library] = Hashed(hashValue, protoLib)

  def toDep(using Algo[A]): proto.LibDependency =
    DecodedLibrary.toDep(toHashed, version)
}

object DecodedLibrary {
  private[bosatsu] def toDep[A: Algo](
      lib: Hashed[A, proto.Library],
      version: Version
  ): proto.LibDependency = {
    val desc0 = lib.arg.descriptor.getOrElse(proto.LibDescriptor())
    val depVersion = desc0.version.orElse(Some(version.toProto))
    val depHashes = (lib.hash.toIdent :: desc0.hashes.toList).distinct
    proto.LibDependency(
      name = lib.arg.name,
      desc = Some(
        proto.LibDescriptor(
          version = depVersion,
          hashes = depHashes,
          uris = desc0.uris
        )
      )
    )
  }

  def normalizeDocBaseUrl(raw: Option[String]): Option[String] =
    raw.flatMap(normalizeDocBaseUrl(_))

  def normalizeDocBaseUrl(raw: String): Option[String] = {
    val trimmed = raw.trim
    if (trimmed.isEmpty) None
    else {
      val normalized = trimmed.reverse.dropWhile(_ == '/').reverse
      if (normalized.isEmpty) None else Some(normalized)
    }
  }

  enum DepClosureError {
    case MissingVersion(dep: DecodedLibrary[Algo.Blake3])
    case MissingTransitiveDep(name: Name, version: Version)
  }

  final case class PublicDepRef(
      dep: proto.LibDependency,
      name: Name,
      version: Version
  ) {
    def depKey: (Name, Version) = (name, version)
  }

  object DepClosureError {
    def toDoc(err: DepClosureError): Doc =
      err match {
        case DepClosureError.MissingVersion(dep) =>
          Doc.text(
            s"dependency ${dep.name.name} ${dep.version.render} has a public dependency without a version."
          )
        case DepClosureError.MissingTransitiveDep(name, version) =>
          Doc.text(
            s"missing transitive dependency ${name.name} ${version.render}."
          )
      }

    def toDoc(errs: NonEmptyChain[DepClosureError]): Doc =
      Doc.intercalate(Doc.line, errs.toNonEmptyList.toList.map(toDoc))
  }

  private type DepKey = (Name, Version)

  private def publicDepsOf(
      lib: DecodedLibrary[Algo.Blake3]
  ): List[proto.LibDependency] =
    lib.protoLib.publicDependencies.toList :::
      lib.protoLib.unusedTransitivePublicDependencies.toList

  def publicDepReferences(
      lib: DecodedLibrary[Algo.Blake3]
  ): ValidatedNec[DepClosureError, List[PublicDepRef]] =
    publicDepsOf(lib).traverse { dep =>
      Library.getVersion(dep) match {
        case Some(v) =>
          Validated.valid(PublicDepRef(dep, Name(dep.name), v))
        case None =>
          Validated.invalidNec(DepClosureError.MissingVersion(lib))
      }
    }

  def publicDepClosure(
      startLibs: List[DecodedLibrary[Algo.Blake3]],
      depMap: Map[DepKey, DecodedLibrary[Algo.Blake3]]
  ): ValidatedNec[DepClosureError, List[DecodedLibrary[Algo.Blake3]]] = {
    type SeenMap = SortedMap[DepKey, DecodedLibrary[Algo.Blake3]]

    @annotation.tailrec
    def loop(
        todo: List[DecodedLibrary[Algo.Blake3]],
        seen: SeenMap,
        errors: List[DepClosureError]
    ): (SeenMap, List[DepClosureError]) =
      todo match {
        case Nil =>
          (seen, errors)
        case lib :: rest =>
          val key = (lib.name, lib.version)
          if (seen.contains(key)) loop(rest, seen, errors)
          else {
            val seen1 = seen.updated(key, lib)
            publicDepReferences(lib) match {
              case Validated.Invalid(errs) =>
                loop(rest, seen1, errs.toNonEmptyList.toList ::: errors)
              case Validated.Valid(depRefs) =>
                val (nextTodo, nextErrors) =
                  depRefs.foldLeft((rest, errors)) {
                    case ((todo0, errs0), depRef) =>
                      val depKey = depRef.depKey
                      depMap.get(depKey) match {
                        case Some(depLib) =>
                          if (
                            seen1.contains(depKey) || todo0.exists(d =>
                              Ordering[DepKey]
                                .equiv(
                                  (d.name, d.version),
                                  (depLib.name, depLib.version)
                                )
                            )
                          )
                            (todo0, errs0)
                          else (depLib :: todo0, errs0)
                        case None =>
                          (
                            todo0,
                            DepClosureError
                              .MissingTransitiveDep(
                                depKey._1,
                                depKey._2
                              ) :: errs0
                          )
                      }
                  }

                loop(nextTodo, seen1, nextErrors)
            }
          }
      }

    val initSeen = SortedMap.empty[DepKey, DecodedLibrary[Algo.Blake3]]
    val (closure, errs0) = loop(startLibs, initSeen, Nil)
    NonEmptyChain.fromSeq(errs0.reverse.distinct) match {
      case Some(errs) => Validated.invalid(errs)
      case None       => Validated.valid(closure.values.toList)
    }
  }

  def versionOf[A: Algo](
      protoLib: Hashed[A, proto.Library]
  ): Either[Throwable, Version] =
    Library.getVersion(protoLib.arg) match {
      case Some(v) => Right(v)
      case None    =>
        Left(
          CliException(
            "missing version",
            Doc.text(
              show"while decoding library ${protoLib.arg.name} with hash ${protoLib.hash.toIdent} has missing version."
            )
          )
        )
    }

  def decode[F[_], A: Algo](
      protoLib: Hashed[A, proto.Library],
      dependencyIfaces: Iterable[Package.Interface] = Nil
  )(implicit
      F: MonadError[F, Throwable],
      C: CanPromise[F]
  ): F[DecodedLibrary[A]] =
    for {
      version <- F.fromEither(versionOf(protoLib))
      tryDecoded <- C
        .compute {
          ProtoConverter
            .packagesFromProto(
              protoLib.arg.exportedIfaces,
              protoLib.arg.internalPackages,
              dependencyIfaces
            )
            .map { case (ifs, impls) =>
              DecodedLibrary[A](
                Name(protoLib.arg.name),
                version,
                protoLib.hash,
                protoLib.arg,
                ifs,
                PackageMap(
                  impls.iterator.map(pack => (pack.name, pack)).to(SortedMap)
                )
              )
            }
        }
      decoded <- F.fromTry(tryDecoded)
    } yield decoded

  private[library] def allDeps(lib: proto.Library): List[proto.LibDependency] =
    (
      lib.publicDependencies.toList :::
        lib.privateDependencies.toList :::
        lib.unusedTransitivePublicDependencies.toList
    ).distinct

  def decodeWithDeps[F[_], A: Algo](
      protoLib: Hashed[A, proto.Library]
  )(getDep: proto.LibDependency => F[Hashed[A, proto.Library]])(implicit
      F: MonadError[F, Throwable],
      C: CanPromise[F]
  ): F[DecodedLibrary[A]] = {
    type Key = (Name, Version)
    type Cache = Map[Key, DecodedLibrary[A]]
    type Cached[T] = StateT[F, Cache, T]

    def depKey(dep: proto.LibDependency): F[Key] =
      Library.getVersion(dep) match {
        case Some(version) =>
          F.pure((Name(dep.name), version))
        case None =>
          F.raiseError(
            CliException(
              "missing version",
              Doc.text(
                s"dependency ${dep.name} is missing a version in descriptor ${dep.desc}"
              )
            )
          )
      }

    def keyOf(hashed: Hashed[A, proto.Library]): F[Key] =
      F.fromEither(versionOf(hashed).map(v => (Name(hashed.arg.name), v)))

    def getCached(key: Key): Cached[Option[DecodedLibrary[A]]] =
      StateT.get[F, Cache].map(_.get(key))

    def decodeOne(hashed: Hashed[A, proto.Library]): Cached[DecodedLibrary[A]] =
      for {
        key <- StateT.liftF[F, Cache, Key](keyOf(hashed))
        cached <- getCached(key)
        decoded <- cached match {
          case Some(dec) => StateT.pure[F, Cache, DecodedLibrary[A]](dec)
          case None      =>
            for {
              depLibs <- allDeps(hashed.arg).traverse(fetchDep)
              depIfaces = depLibs.flatMap(_.interfaces)
              dec <- StateT.liftF[F, Cache, DecodedLibrary[A]](
                decode(hashed, depIfaces)
              )
              _ <- StateT.modify[F, Cache](_.updated(key, dec))
            } yield dec
        }
      } yield decoded

    def fetchDep(dep: proto.LibDependency): Cached[DecodedLibrary[A]] =
      for {
        requestedKey <- StateT.liftF[F, Cache, Key](depKey(dep))
        cached <- getCached(requestedKey)
        decoded <- cached match {
          case Some(dec) => StateT.pure[F, Cache, DecodedLibrary[A]](dec)
          case None      =>
            for {
              dependency <- StateT.liftF[F, Cache, Hashed[A, proto.Library]](
                getDep(dep)
              )
              result <- decodeOne(dependency)
            } yield result
        }
        _ <-
          if (
            Ordering[Key].equiv(requestedKey, (decoded.name, decoded.version))
          ) {
            StateT.pure[F, Cache, Unit](())
          } else {
            val (requestedName, requestedVersion) = requestedKey
            StateT.liftF[F, Cache, Unit](
              F.raiseError(
                CliException(
                  "dependency mismatch",
                  Doc.text(
                    show"requested ${requestedName.name} ${requestedVersion.render}, found ${decoded.name.name} ${decoded.version.render}"
                  )
                )
              )
            )
          }
      } yield decoded

    decodeOne(protoLib).runA(Map.empty)
  }
}
