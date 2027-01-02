package dev.bosatsu.tool

import dev.bosatsu.matchless.{
  LocalPassOptions,
  FromTypedExpr,
  GlobalInlining,
  MatchlessEdn
}
import cats.{Eval, Order, Show}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource, MatchlessTranspiler}
import dev.bosatsu.edn.{Edn, EdnCodec}
import dev.bosatsu.graph.{Dag, Toposort}
import dev.bosatsu.library.{LibraryEvaluation, LibraryIdentity, libraryIdentityOrdering}
import dev.bosatsu.{
  EntryPoints,
  Identifier,
  Kind,
  Package,
  PackageMap,
  PackageName,
  Par,
  Predef,
  TypedExpr,
  Value,
  ValueToJson
}
import dev.bosatsu.rankn.{DefinedType, Type, TypeEnv}
import scala.annotation.tailrec
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable.TreeMap

/** Runtime lowering scopes. Loose packages keep their ordinary generated
  * names, while library implementations retain their exact release identity.
  */
private[bosatsu] enum MixedScopeKey derives CanEqual {
  case LooseRoot
  case LooseMember(packageName: PackageName)
  case Library(identity: LibraryIdentity)
  case Predef
}

private[bosatsu] object MixedScopeKey {
  given EdnCodec[MixedScopeKey] with {
    import Edn.*
    private val library = MatchlessEdn.Origin.scope.codec

    def encode(key: MixedScopeKey): Edn = key match {
      case LooseMember(pn) => EString(pn.asString)
      case Library(id)     => library.encode(id)
      case Predef          => EKeyword("predef")
      case LooseRoot       => throw CliException.Basic("the loose root dispatcher has no bundle origin")
    }

    def decode(edn: Edn): Either[String, MixedScopeKey] = edn match {
      case EString(name) => PackageName.parse(name).toRight(s"invalid package origin: $name").map(LooseMember(_))
      case EKeyword("predef") => Right(Predef)
      case other => library.decode(other).map(Library(_))
    }
  }

  val ordering: Ordering[MixedScopeKey] = new Ordering[MixedScopeKey] {
    def compare(left: MixedScopeKey, right: MixedScopeKey): Int =
      (left, right) match {
        case (MixedScopeKey.LooseRoot, MixedScopeKey.LooseRoot) => 0
        case (MixedScopeKey.LooseRoot, _) => -1
        case (_, MixedScopeKey.LooseRoot) => 1
        case (MixedScopeKey.LooseMember(a), MixedScopeKey.LooseMember(b)) =>
          summon[Ordering[PackageName]].compare(a, b)
        case (MixedScopeKey.LooseMember(_), _) => -1
        case (_, MixedScopeKey.LooseMember(_)) => 1
        case (MixedScopeKey.Library(a), MixedScopeKey.Library(b)) =>
          libraryIdentityOrdering.compare(a, b)
        case (MixedScopeKey.Library(_), MixedScopeKey.Predef) => -1
        case (MixedScopeKey.Predef, MixedScopeKey.Library(_)) => 1
        case (MixedScopeKey.Predef, MixedScopeKey.Predef) => 0
      }
  }

  given Order[MixedScopeKey] = Order.fromOrdering(using ordering)
  val show: Show[MixedScopeKey] = Show.show {
    case MixedScopeKey.LooseRoot => "loose root dispatcher"
    case MixedScopeKey.LooseMember(packageName) => show"loose member $packageName"
    case MixedScopeKey.Library((name, version)) => show"${name.name}@${version.render}"
    case MixedScopeKey.Predef => "compiler Predef"
  }
}

private[bosatsu] object MixedCompilationSource {
  import MixedScopeKey.{Library => LibraryKey, LooseMember, LooseRoot, Predef => PredefKey}
  import PackageBindings.Scope

  type ScopeKey = MixedScopeKey
  private type PackageRef = (ScopeKey, PackageName)
  private type Packages = SortedMap[ScopeKey, PackageMap.Typed[Any]]
  private type Resolution = SortedMap[PackageRef, ScopeKey]

  private given Ordering[ScopeKey] = MixedScopeKey.ordering
  private given Ordering[PackageRef] = Ordering.Tuple2(using
    MixedScopeKey.ordering,
    summon[Ordering[PackageName]]
  )
  implicit def compilationSource[P](implicit
      ec: Par.EC
  ): CompilationSource[LocalRuntime.CheckedMixed[P]] {
    type ScopeKey = MixedScopeKey
  } =
    new CompilationSource[LocalRuntime.CheckedMixed[P]] {
      type ScopeKey = MixedScopeKey

      def namespace(mixed: LocalRuntime.CheckedMixed[P]): CompilationNamespace[MixedScopeKey] = {
        val packages = packageScopes(mixed)
        val resolution = checkedResolution(mixed, packages)
        new MixedCompilationNamespace(mixed, packages, resolution, None)
      }
    }

  private def libraryDependencies[P](
      mixed: LocalRuntime.CheckedMixed[P],
      id: LibraryIdentity
  ): List[LibraryIdentity] = {
    val graph = mixed.graph.getOrElse(throw CliException.Basic(
      show"missing authenticated library graph for ${id._1.name} ${id._2.render}"
    ))
    SortedSet.from(graph.dependencyEdges(id).iterator.map(_.targetIdentity))(
      using libraryIdentityOrdering
    ).toList
  }

  def bundleInputs[P: Show](
      loaded: LocalRuntime.LoadedMixed[P],
      bundles: List[P],
      libraries: List[LibraryIdentity]
  )(using Par.EC): Either[CliException.Basic, (
      CompilationNamespace[ScopeKey],
      NonEmptyList[MatchlessTranspiler.Root[ScopeKey]]
  )] = {
    import MatchlessTranspiler.{Access, Root}
    val mixed = loaded.checked
    val available = SortedSet.from(mixed.unscopedLibraries)(using libraryIdentityOrdering)
    val packages = packageScopes(mixed)
    var resolution = checkedResolution(mixed, packages)

    def memberRoot(member: PackageName): Root[ScopeKey] = {
      val key = LooseMember(member)
      val pack = mixed.localImplementations(member)
      // A factory can return a type its caller never imports directly.
      // Follow only public exposures, keeping the type checker and the
      // bundle's :deps on the same provider even after inlining.
      val scoped = mixed.memberContexts.contains(member)
      def exposed(pn: PackageName): Package.Interface = {
        val ref = key -> pn
        // A scope map already records the complete checked closure.
        // Only unscoped members need to add type-only dependencies.
        val provider = resolution.getOrElse(ref, {
          val owner = if (scoped) None else unscopedOwner(mixed, pn)
          val selected = owner.getOrElse(throw CliException.Basic(
            show"missing exposed dependency $pn for loose member $member"
          ))
          resolution = resolution.updated(ref, selected)
          selected
        })
        val interface = provider match {
          case LooseMember(name) => mixed.localImplementations.get(name).map(Package.interfaceOf)
          case LibraryKey(id) => mixed.decodedLibraries(id).interfaceMap.toMap.get(pn)
          case PredefKey | LooseRoot => None
        }
        interface.getOrElse(throw CliException.Basic(
          show"missing public interface for $pn exposed to loose member $member"
        ))
      }
      val imports = pack.imports.collect { case imp if !imp.pack.name.isPredef => imp.pack }
      // A checked member has exactly one provider per visible package name.
      val visible = Dag.transitiveSet(imports)(_.exposedDepPackages.map(exposed))(
        using Ordering.by(_.name)
      )
      // The compiler can omit an unused implicit Predef import. Its
      // types are still visible to explicitly configured runners.
      val scope = EntryPoints.forRoot(
        PackageMap.fromIterable(List(pack, PackageMap.predefCompiled)),
        visible.toList
      )
      Root(key, scope, SortedMap(member -> Access.Discover))
    }

    for {
      groups <- bundles.traverse { path =>
        loaded.members.get(path).toRight(CliException.Basic(show"unknown root bundle $path"))
      }
      imported <- libraries.traverse { id =>
        val key = LibraryKey(id)
        mixed.decodedLibraries.get(id).filter(_ => available(id))
          .toRight(CliException.Basic(s"unknown root library ${MixedScopeKey.show.show(key)}"))
          .map { lib =>
            // Libraries may omit Predef or embed another copy. As in
            // lowering, all runners see the compiler's single Predef.
            val scope = EntryPoints.forRoot(
              lib.implementations + PackageMap.predefCompiled,
              libraryDependencies(mixed, id).flatMap(mixed.decodedLibraries(_).interfaces)
            )
            Root(key, scope, lib.interfaceMap.toMap.transform((_, iface) => Access.Exports(iface)))
          }
      }
      members = groups.flatMap(_.toList).distinct.sorted.map(memberRoot)
      roots <- NonEmptyList.fromList(members ::: imported)
        .toRight(CliException.Basic("expected at least one --root-bundle or --root-library"))
    } yield (new MixedCompilationNamespace(mixed, packages, resolution, None), roots)
  }

  private def packageScopes[P](mixed: LocalRuntime.CheckedMixed[P]): Packages = {
    val loose = mixed.localImplementations.iterator.map { case (packageName, pack) =>
      val packageMap: PackageMap.Typed[Any] = PackageMap.fromIterable(List(pack))
      LooseMember(packageName) -> packageMap
    }
    val libraries = mixed.decodedLibraries.iterator.map { case (identity, library) =>
      val implementations: PackageMap.Typed[Any] = PackageMap.fromIterable(
        library.implementations.toMap.valuesIterator.filterNot(_.name.isPredef).toList
      )
      LibraryKey(identity) -> implementations
    }
    val predef: PackageMap.Typed[Any] =
      PackageMap.fromIterable(List(PackageMap.predefCompiled))
    SortedMap.from(loose ++ libraries ++ Iterator.single(PredefKey -> predef))
  }

  private def libraryProvider[P](
      mixed: LocalRuntime.CheckedMixed[P],
      source: LibraryIdentity,
      packageName: PackageName
  ): ScopeKey = {
    if (packageName.isPredef) PredefKey
    else {
      val library = mixed.decodedLibraries.getOrElse(
        source,
        throw CliException.Basic(
          show"missing authenticated library ${source._1.name} ${source._2.render}"
        )
      )
      if (library.implementations.toMap.contains(packageName)) LibraryKey(source)
      else {
        val candidates = libraryDependencies(mixed, source).filter { identity =>
          mixed.decodedLibraries.get(identity).exists { dependency =>
            dependency.publicPackageNames.contains(packageName) &&
              dependency.implementations.toMap.contains(packageName)
          }
        }
        candidates match {
          case identity :: Nil => LibraryKey(identity)
          case Nil =>
            throw CliException.Basic(
              show"library ${source._1.name} ${source._2.render} has no implementation " +
                s"provider for $packageName"
            )
          case many =>
            throw CliException.Basic(
              show"library ${source._1.name} ${source._2.render} has ambiguous " +
                s"providers for $packageName: " +
                many.map { case (name, version) =>
                  s"${name.name} ${version.render}"
                }.mkString(", ")
            )
        }
      }
    }
  }

  private def checkedMemberResolution[P](
      mixed: LocalRuntime.CheckedMixed[P],
      member: PackageName
  ): SortedMap[PackageName, ScopeKey] = {
    val bindings = mixed.memberContexts.getOrElse(member,
      throw CliException.Basic(show"missing checked context for loose member $member"))
    val owners = TreeMap.empty[
      PackageName,
      PackageBindings.PackageOwner
    ](using summon[Ordering[PackageName]])
    val resolution = TreeMap.empty[PackageName, ScopeKey](
      using summon[Ordering[PackageName]]
    )

    def add(owner: PackageBindings.PackageOwner, packageName: PackageName): Unit = {
      if (owner.packageName != packageName)
        throw CliException.Basic(
          show"checked binding for $member -> $packageName has no matching implementation owner"
        )

      val normalizedScope = owner.scope match {
        case Scope.Member(name) => Scope.Member(name)
        case Scope.Local(name) => Scope.Member(name)
        case scope => scope
      }
      val normalizedOwner = PackageBindings.PackageOwner(normalizedScope, owner.packageName)
      val key = owner.scope match {
        case Scope.Member(name) => LooseMember(name)
        case Scope.Local(name) => LooseMember(name)
        case Scope.Library(identity) => LibraryKey(identity)
        case Scope.Predef => PredefKey
      }
      val exists = key match {
        case LooseMember(name) => mixed.localImplementations.contains(name)
        case LibraryKey(identity) =>
          mixed.decodedLibraries.get(identity)
            .exists(_.implementations.toMap.contains(owner.packageName))
        case PredefKey => packageName.isPredef
        case LooseRoot => false
      }
      if (!exists)
        throw CliException.Basic(
          show"checked binding for $member -> $packageName has no matching implementation owner"
        )

      owners.get(packageName) match {
        case Some(previous) if !PackageBindings.samePackageOwner(previous, normalizedOwner) =>
          throw CliException.Basic(
            show"ambiguous checked dependency $packageName for loose member $member"
          )
        case _ =>
          owners.update(packageName, normalizedOwner)
          resolution.update(packageName, key)
      }
    }

    // These owners do not require a serialized binding. Predef is always the
    // compiler package, and a member implementation owns its own package.
    val predefName = PackageMap.predefCompiled.name
    add(PackageBindings.PackageOwner(Scope.Predef, predefName), predefName)
    if (mixed.localImplementations.contains(member))
      add(PackageBindings.PackageOwner(Scope.Member(member), member), member)

    bindings.foreach { binding =>
      add(binding.owner, binding.key.requiredPackage)
    }
    SortedMap.from(resolution)
  }

  /** The owner of a package that a loose member compiled without a scope map
    * imports: Predef, another loose bundle, or else the selected toolchain
    * core or a library root. The loader has already rejected a loose bundle
    * that duplicates one of their packages, and a package two of them export,
    * so at most one of these applies.
    */
  private def unscopedOwner[P](
      mixed: LocalRuntime.CheckedMixed[P],
      packageName: PackageName
  ): Option[ScopeKey] =
    if (packageName.isPredef) Some(PredefKey)
    else if (mixed.localImplementations.contains(packageName)) Some(LooseMember(packageName))
    else mixed.unscopedLibraries.find { identity =>
      mixed.decodedLibraries.get(identity).exists(_.publicPackageNames.contains(packageName))
    }.map(LibraryKey(_))

  private def checkedOwner(
      owners: SortedMap[PackageName, ScopeKey],
      member: PackageName,
      packageName: PackageName
  ): ScopeKey = owners.getOrElse(packageName,
    throw CliException.Basic(
      show"missing checked dependency $packageName for loose member $member"
    ))

  /** Find a member's exact checked implementation for a package reference.
    * Runner layout checks use this before lowering, so same-named private
    * providers are inspected in the same context as the member itself.
    */
  def typeEnvForMember[P](
      mixed: LocalRuntime.CheckedMixed[P],
      member: PackageName,
      packageName: PackageName
  ): Option[TypeEnv[Kind.Arg]] = {
    val key = if (mixed.memberContexts.contains(member))
      checkedOwner(checkedMemberResolution(mixed, member), member, packageName)
    else unscopedOwner(mixed, packageName) match {
      case Some(owner) => owner
      case None => return None
    }

    key match {
      case LooseMember(name) => mixed.localImplementations.get(name).map(_.types)
      case LibraryKey(identity) =>
        mixed.decodedLibraries.get(identity)
          .flatMap(_.implementations.toMap.get(packageName)).map(_.types)
      case PredefKey => Some(PackageMap.predefCompiled.types)
      case LooseRoot => None
    }
  }

  private def checkedResolution[P](
      mixed: LocalRuntime.CheckedMixed[P],
      packages: Packages
  ): Resolution = {
    val entries = TreeMap.empty[PackageRef, ScopeKey]
    val memberResolutions = SortedMap.from(
      mixed.memberContexts.keysIterator.map(member =>
        member -> checkedMemberResolution(mixed, member)
      )
    )

    def add(source: ScopeKey, packageName: PackageName, provider: ScopeKey): Unit = {
      val key = source -> packageName
      entries.get(key) match {
        case Some(previous) if MixedScopeKey.ordering.compare(previous, provider) != 0 =>
          throw CliException.Basic(
            show"ambiguous package dependency ${MixedScopeKey.show.show(source)} -> $packageName"
          )
        case _ => entries.update(key, provider)
      }
    }

    // Root-facing C APIs accept only selected loose package names. This
    // dispatcher does not provide an implementation for unresolved imports.
    mixed.localImplementations.keysIterator.foreach { packageName =>
      add(LooseRoot, packageName, LooseMember(packageName))
    }

    // A checked closure includes owners reached through each provider's
    // public exposures. Record all of them before consumers ask for layouts,
    // nominal ABI owners, topology, inlining, or reachability.
    memberResolutions.foreach { case (member, owners) =>
      owners.foreach { case (packageName, provider) =>
        add(LooseMember(member), packageName, provider)
      }
    }

    packages.iterator.foreach { case (source, packageMap) =>
      packageMap.toMap.valuesIterator.foreach { pack =>
        add(source, pack.name, source)
        pack.allImportPacks.foreach { dependency =>
          val provider = source match {
            case LooseRoot =>
              throw CliException.Basic("the loose root dispatcher cannot own implementations")
            case LooseMember(member) =>
              if (dependency == member && mixed.localImplementations.contains(member))
                LooseMember(member)
              else if (memberResolutions.get(member).isDefined)
                checkedOwner(memberResolutions(member), member, dependency)
              else
                unscopedOwner(mixed, dependency).getOrElse(throw CliException.Basic(
                  show"missing loose implementation for dependency $dependency used by $member"
                ))
            case LibraryKey(identity) =>
              libraryProvider(mixed, identity, dependency)
            case PredefKey if dependency.isPredef => PredefKey
            case PredefKey =>
              throw CliException.Basic(
                show"compiler Predef has an unresolved dependency $dependency"
              )
          }
          add(source, dependency, provider)
        }
      }
    }

    SortedMap.from(entries)
  }

  private def dependencies(resolution: Resolution): SortedMap[ScopeKey, SortedSet[ScopeKey]] =
    resolution.iterator
      .foldLeft(SortedMap.empty[ScopeKey, SortedSet[ScopeKey]]) {
        case (edges, ((source, _), target)) if !MixedScopeKey.ordering.equiv(source, target) =>
          edges.updated(source, edges.getOrElse(source, SortedSet.empty[ScopeKey]) + target)
        case (edges, _) => edges
      }

  def jsonValue[P](
      mixed: LocalRuntime.CheckedMixed[P],
      scope: ScopeKey,
      pack: PackageName,
      binding: Identifier.Bindable,
      renderScope: ScopeKey => String
  )(using Par.EC): Either[LibraryEvaluation.LookupError, (Eval[Value], Type, ValueToJson)] = {
    val packages = packageScopes(mixed)
    val resolution = checkedResolution(mixed, packages)
    val scopes = packages.transform { (source, contents) =>
      LibraryEvaluation.ScopeData(contents, name =>
        if (name.isPredef) Some(PredefKey) else resolution.get((source, name))
      )
    }
    val evaluator = LibraryEvaluation.fromScopes(
      scope,
      scopes,
      renderScope,
      (owner, pn, name) => {
        val trusted = owner == PredefKey ||
          mixed.core.exists(core => MixedScopeKey.ordering.equiv(owner, LibraryKey(core.identity)))
        if (trusted) Predef.pureExternals.toMap.get((pn, name))
        else None
      }
    )

    evaluator.evaluateNameInScope(scope, pack, binding).map { case (_, value, tpe) =>
      val codec = new ScopedJsonTypes(mixed, packages, resolution)
      (value, codec.qualify(scope, tpe), ValueToJson(codec.definedType))
    }
  }

  /** The codec's type substitutions and caches use nominal constants as keys.
    * Preserve the owning scope in those keys when a private library package
    * has more than one implementation in the graph.
    */
  private final class ScopedJsonTypes[P](
      mixed: LocalRuntime.CheckedMixed[P],
      packages: Packages,
      resolution: Resolution
  ) {
    private val repeatedPackages = packages.valuesIterator
      .flatMap(_.toMap.keysIterator).toList.groupMapReduce(identity)(_ => 1)(_ + _)
    private val references = TreeMap.empty[PackageName, PackageRef]
    private val qualifiedNames = TreeMap.empty[PackageRef, PackageName]
    private lazy val scopeIds = SortedMap.from(packages.keysIterator.zipWithIndex)
    private lazy val scopeDependencies = dependencies(resolution)

    // A binding may infer a type exposed through another package's API.
    // Prefer its checked binding, then look through its import contexts.
    private def owner(from: ScopeKey, pack: PackageName): Option[ScopeKey] = {
      def direct(source: ScopeKey): Option[ScopeKey] =
        resolution.get((source, pack)).orElse {
          source match {
            case LooseMember(member) if !mixed.memberContexts.contains(member) =>
              unscopedOwner(mixed, pack)
            case _ => None
          }
        }

      // Direct bindings are authoritative. An inferred type can also come
      // through a referenced package's API. A nominal constant carries no
      // path, so the fallback must agree across all reachable bindings.
      @tailrec
      def search(
          frontier: List[ScopeKey],
          seen: SortedSet[ScopeKey],
          found: SortedSet[ScopeKey]
      ): Option[ScopeKey] =
        frontier match {
          case source :: rest if seen(source) => search(rest, seen, found)
          case source :: rest =>
            val next = scopeDependencies.getOrElse(source, SortedSet.empty[ScopeKey]).toList
            search(next ::: rest, seen + source, found ++ resolution.get((source, pack)))
          case Nil if found.size <= 1 => found.headOption
          case Nil =>
            val owners = found.iterator.map(MixedScopeKey.show.show).mkString(", ")
            throw CliException.Basic(show"ambiguous JSON type from $pack: $owners")
        }

      if (pack.isPredef) Some(PredefKey)
      else direct(from).orElse(search(List(from), SortedSet.empty, SortedSet.empty))
    }

    def qualify(from: ScopeKey, tpe: Type): Type = {
      def loop(t: Type): Eval[Type] = t match {
        case Type.TyConst(const) =>
          val defined = const.toDefined
          val original = defined.packageName
          val qualified = qualifiedNames.getOrElseUpdate((from, original), {
            val provider = owner(from, original).getOrElse(
              throw CliException.Basic(show"no implementation owner for JSON type $original")
            )
            // Brackets are outside the source package grammar. The ordinal
            // comes from the sorted scope index, independent of diagnostics.
            val qualified =
              if (repeatedPackages.getOrElse(original, 0) > 1)
                PackageName.parts(s"${original.asString}[${scopeIds(provider)}]")
              else original
            references.update(qualified, (provider, original))
            qualified
          })
          Eval.now(Type.TyConst(defined.copy(packageName = qualified)))
        case Type.TyApply(on, arg) =>
          Eval.defer(loop(on)).flatMap(fn => Eval.defer(loop(arg)).map(Type.apply1(fn, _)))
        case Type.ForAll(vars, in) =>
          Eval.defer(loop(in)).map(Type.forAll(vars.toList, _))
        case Type.Exists(vars, in) =>
          Eval.defer(loop(in)).map(Type.exists(vars, _))
        case leaf => Eval.now(leaf)
      }
      loop(tpe).value
    }

    def definedType(const: Type.Const): Option[DefinedType[Any]] = {
      val defined = const.toDefined
      val qualified = defined.packageName
      for {
        (scope, name) <- references.get(qualified)
        pack <- packages.get(scope).flatMap(_.toMap.get(name))
        dt <- pack.types.getType(name, defined.name)
      } yield dt.copy(
        packageName = qualified,
        constructors = dt.constructors.map { ctor =>
          ctor.copy(args = ctor.args.map(param =>
            param.copy(tpe = qualify(scope, param.tpe))
          ))
        }
      )
    }
  }

  private final class MixedCompilationNamespace[P](
      mixed: LocalRuntime.CheckedMixed[P],
      scopedPackages: Packages,
      resolution: Resolution,
      emissionRoots: Option[Set[(PackageName, Identifier)]]
  )(implicit ec: Par.EC)
      extends CompilationNamespace[MixedScopeKey] {
    override implicit val keyOrder: Ordering[MixedScopeKey] = MixedScopeKey.ordering
    override val keyShow: Show[MixedScopeKey] = MixedScopeKey.show

    def rootKey: MixedScopeKey = LooseRoot

    def identOf(key: MixedScopeKey, packageName: PackageName): NonEmptyList[String] =
      key match {
        case LooseRoot | LooseMember(_) | PredefKey => packageName.parts
        case LibraryKey((name, version)) =>
          packageName.parts.prependList(List(s"_${name.name}", version.render))
      }

    def depFor(source: MixedScopeKey, packageName: PackageName): MixedScopeKey =
      if (packageName.isPredef) PredefKey
      else resolution.getOrElse(source -> packageName, source match {
        // A runner may name an exported type of a direct dependency
        // even when the library has no runtime imports from it.
        case LibraryKey(id) => libraryProvider(mixed, id, packageName)
        case _ => throw CliException.Basic(
          show"unresolved mixed package dependency " +
            s"${MixedScopeKey.show.show(source)} -> $packageName"
        )
      })

    override lazy val bundleSource = {
      val edges = dependencies(resolution)
      Some(CompilationNamespace.BundleSource[ScopeKey](scopedPackages, {
        case PredefKey | LooseRoot => Nil
        case LibraryKey(id) => PredefKey :: libraryDependencies(mixed, id).map(LibraryKey(_))
        case key => (edges.getOrElse(key, SortedSet.empty[ScopeKey]) + PredefKey).toList
      }))
    }

    lazy val topoSort: Toposort.Result[(MixedScopeKey, PackageName)] = {
      val nodes = SortedSet.from(scopedPackages.iterator.flatMap { case (key, packageMap) =>
        packageMap.toMap.keysIterator.map(key -> _)
      })
      Toposort.sort(nodes) { case (key, packageName) =>
        scopedPackages(key).toMap(packageName).allImportPacks.map { dependency =>
          (depFor(key, dependency), dependency)
        }
      }
    }

    private def startRaw(): SortedMap[
      MixedScopeKey,
      FromTypedExpr.Compiled[MixedScopeKey]
    ] = {
      val tasks = SortedMap.from(scopedPackages.iterator.map { case (key, packageMap) =>
        // The shared predef scope owns emitted Predef values, but Matchless
        // also needs its constructor layouts while lowering each loose or
        // library scope, including members whose imports omit Predef.
        val compilePackages = if (key == PredefKey) packageMap
        else PackageMap.fromIterable(
          packageMap.toMap.valuesIterator.filterNot(_.name.isPredef).toList :+
            PackageMap.predefCompiled
        )
        key -> FromTypedExpr.startCompileRaw(key, compilePackages)
      })
      tasks.transform { (key, task) =>
        val compiled = Par.await(task)
        if (key == PredefKey) compiled else compiled - PackageMap.predefCompiled.name
      }
    }

    def compiledWithMatchlessOptions(
        localPassOptions: LocalPassOptions,
        enableGlobalInlining: Boolean
    ): SortedMap[MixedScopeKey, FromTypedExpr.Compiled[MixedScopeKey]] = {
      val raw = startRaw()
      if (enableGlobalInlining)
        GlobalInlining.optimize(raw, topoSort, depFor, localPassOptions)
      else
        raw.transform((_, packages) => FromTypedExpr.cleanup(packages, localPassOptions))
    }

    lazy val compiled = compileForEmission(emissionRoots)

    lazy val entryPackages = PackageMap.fromIterable(mixed.localImplementations.valuesIterator.toList)

    // Each loose member can see its own version of a library.
    override def mainValues(entries: List[Type]): Map[PackageName, (Identifier.Bindable, Type)] =
      mixed.localImplementations.iterator.flatMap { case (pn, pack) =>
        EntryPoints.forPackage(pack).main(pack, entries).map(pn -> _)
      }.toMap

    lazy val externals: Either[
      Package.UnknownExternals,
      CompilationNamespace.TypedExternals[MixedScopeKey]
    ] =
      scopedPackages.toList
        .traverse { case (key, packageMap) => packageMap.allExternals.map(key -> _) }
        .map(_.to(SortedMap))

    def treeShake(roots: Set[(PackageName, Identifier)]): CompilationNamespace[MixedScopeKey] = {
      val rootRefs = roots.iterator.map { case (packageName, identifier) =>
        (depFor(rootKey, packageName), packageName, identifier)
      }.toList
      val reached = Dag.transitiveSet(rootRefs) { case (key, packageName, identifier) =>
        identifier match {
          case bindable: Identifier.Bindable =>
            scopedPackages.get(key).flatMap(_.toMap.get(packageName))
              .flatMap(_.program._1.getLet(bindable)).toList
              .flatMap { case (_, expr) => TypedExpr.globalsForCodegen(expr) }
              .map { case (dependency, name) =>
                (depFor(key, dependency), dependency, name)
              }
          case _ => Nil
        }
      }
      val keepByScope = reached.groupMap(_._1) {
        case (_, packageName, identifier) => packageName -> identifier
      }.view.mapValues(_.toSet).toMap

      val local = SortedMap.from(
        mixed.localImplementations.iterator.map { case (packageName, pack) =>
          val keep = keepByScope.getOrElse(LooseMember(packageName), Set.empty)
          packageName -> pack.filterLets(name => keep((packageName, name)))
        }
      )
      val libraries = SortedMap.from(
        mixed.decodedLibraries.iterator.map { case (identity, library) =>
          val keep = keepByScope.getOrElse(LibraryKey(identity), Set.empty)
          identity -> library.copy(implementations = PackageMap.filterLets(
            library.implementations,
            (packageName, name) => keep((packageName, name))
          ))
        }
      )(using libraryIdentityOrdering)
      val filtered = mixed.copy(localImplementations = local, decodedLibraries = libraries)
      val keepPredef = keepByScope.getOrElse(PredefKey, Set.empty)
      val predef = PackageMap.filterLets(scopedPackages(PredefKey), keepPredef)
      val packages = packageScopes(filtered).updated(PredefKey, predef)
      new MixedCompilationNamespace(filtered, packages, resolution, Some(roots))
    }

    def rootPackages: SortedSet[PackageName] = mixed.localImplementations.keySet
  }
}
