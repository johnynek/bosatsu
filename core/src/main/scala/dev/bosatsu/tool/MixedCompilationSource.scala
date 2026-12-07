package dev.bosatsu.tool

import cats.{Order, Show}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource}
import dev.bosatsu.graph.{Dag, Toposort}
import dev.bosatsu.library.{LibraryIdentity, libraryIdentityOrdering}
import dev.bosatsu.{
  ExportedName,
  Identifier,
  Kind,
  Matchless,
  MatchlessFromTypedExpr,
  MatchlessGlobalInlining,
  Package,
  PackageMap,
  PackageName,
  Par,
  Referant
}
import dev.bosatsu.rankn.{Type, TypeEnv}
import scala.collection.immutable.{SortedMap, SortedSet}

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

  private def packageScopes[P](mixed: LocalRuntime.CheckedMixed[P]): Packages = {
    val loose = mixed.localImplementations.iterator.map { case (packageName, pack) =>
      val packageMap: PackageMap.Typed[Any] = PackageMap.fromIterable(List(pack))
      LooseMember(packageName) -> packageMap
    }
    val libraries = mixed.decodedLibraries.iterator.map { case (identity, library) =>
      LibraryKey(identity) -> library.implementations
    }
    val predef: PackageMap.Typed[Any] =
      PackageMap.fromIterable(List(PackageMap.predefCompiled))
    SortedMap.from(loose ++ libraries ++ Iterator.single(PredefKey -> predef))
  }

  private def libraryDependencies[P](
      mixed: LocalRuntime.CheckedMixed[P],
      identity: LibraryIdentity
  ): Set[LibraryIdentity] = {
    val graph = mixed.graph.getOrElse(throw CliException.Basic(
      show"missing authenticated library graph for ${identity._1.name} ${identity._2.render}"
    ))
    val seen = scala.collection.mutable.Set(identity)
    val pending = scala.collection.mutable.ArrayDeque(identity)
    while (pending.nonEmpty) {
      graph.dependencyEdges(pending.removeHead()).foreach { edge =>
        if (seen.add(edge.targetIdentity)) pending.append(edge.targetIdentity)
      }
    }
    seen.toSet - identity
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
        val candidates = libraryDependencies(mixed, source).iterator.filter { identity =>
          mixed.decodedLibraries.get(identity).exists { dependency =>
            dependency.publicPackageNames.contains(packageName) &&
              dependency.implementations.toMap.contains(packageName)
          }
        }.toList.sorted(using libraryIdentityOrdering)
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

  private def checkedOwner[P](
      mixed: LocalRuntime.CheckedMixed[P],
      member: PackageName,
      packageName: PackageName
  ): ScopeKey = {
    if (packageName.isPredef) PredefKey
    else if (packageName == member && mixed.localImplementations.contains(member))
      LooseMember(member)
    else {
      val bindings = mixed.memberContexts.getOrElse(member,
        throw CliException.Basic(show"missing checked context for loose member $member"))
      val selected = bindings.filter { binding =>
        binding.key.referrer == Scope.Member(member) &&
          binding.key.requiredPackage == packageName
      }
      selected match {
        case binding :: Nil =>
          val key = binding.owner.scope match {
            case Scope.Member(name) => LooseMember(name)
            case Scope.Local(name) => LooseMember(name)
            case Scope.Library(identity) => LibraryKey(identity)
            case Scope.Predef => PredefKey
          }
          val exists = key match {
            case LooseMember(name) => mixed.localImplementations.contains(name)
            case LibraryKey(identity) =>
              mixed.decodedLibraries.get(identity)
                .exists(_.implementations.toMap.contains(binding.owner.packageName))
            case PredefKey => packageName.isPredef
            case LooseRoot => false
          }
          if (!exists || binding.owner.packageName != packageName)
            throw CliException.Basic(
              show"checked binding for $member -> $packageName has no matching implementation owner"
            )
          key
        case Nil =>
          throw CliException.Basic(
            show"missing checked dependency $packageName for loose member $member"
          )
        case _ =>
          throw CliException.Basic(
            show"ambiguous checked dependency $packageName for loose member $member"
          )
      }
    }
  }

  /** Find a member's exact checked implementation for a package reference.
    * Runner layout checks use this before lowering, so same-named private
    * providers are inspected in the same context as the member itself.
    */
  def typeEnvForMember[P](
      mixed: LocalRuntime.CheckedMixed[P],
      member: PackageName,
      packageName: PackageName
  ): Option[TypeEnv[Kind.Arg]] = {
    val key =
      if (packageName.isPredef) PredefKey
      else if (mixed.memberContexts.contains(member)) checkedOwner(mixed, member, packageName)
      else if (mixed.localImplementations.contains(packageName)) LooseMember(packageName)
      else return None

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
    val entries = scala.collection.mutable.TreeMap.empty[PackageRef, ScopeKey]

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
              else if (mixed.memberContexts.contains(member))
                checkedOwner(mixed, member, dependency)
              else if (dependency.isPredef) PredefKey
              else if (mixed.localImplementations.contains(dependency))
                LooseMember(dependency)
              else
                throw CliException.Basic(
                  show"missing loose implementation for dependency $dependency used by $member"
                )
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

  private def globals(expression: Matchless.Expr[ScopeKey]): Set[Matchless.Global[ScopeKey]] = {
    def cheap(value: Matchless.CheapExpr[ScopeKey]): Set[Matchless.Global[ScopeKey]] =
      value match {
        case Matchless.Global(from, packageName, name) =>
          Set(Matchless.Global(from, packageName, name))
        case _ => Set.empty
      }

    def bool(value: Matchless.BoolExpr[ScopeKey]): Set[Matchless.Global[ScopeKey]] =
      value match {
        case Matchless.CompareLit(expr, _, _) => cheap(expr)
        case Matchless.CompareInt(left, _, right) => cheap(left) ++ cheap(right)
        case Matchless.CompareInt64(left, _, right) => cheap(left) ++ cheap(right)
        case Matchless.CompareFloat64(left, _, right) => cheap(left) ++ cheap(right)
        case Matchless.EqualsNat(expr, _) => cheap(expr)
        case Matchless.And(left, right) => bool(left) ++ bool(right)
        case Matchless.CheckVariant(expr, _, _, _) => cheap(expr)
        case Matchless.CheckVariantSet(expr, _, _, _) => cheap(expr)
        case Matchless.SetMut(_, expr) => loop(expr)
        case Matchless.TrueConst => Set.empty
        case Matchless.LetBool(_, expr, in) => loop(expr) ++ bool(in)
        case Matchless.LetMutBool(_, span) => bool(span)
      }

    def loop(value: Matchless.Expr[ScopeKey]): Set[Matchless.Global[ScopeKey]] =
      value match {
        case Matchless.Global(from, packageName, name) =>
          Set(Matchless.Global(from, packageName, name))
        case Matchless.Lambda(captures, _, _, body) =>
          captures.iterator.flatMap(loop).toSet ++ loop(body)
        case Matchless.WhileExpr(cond, effect, _) => bool(cond) ++ loop(effect)
        case Matchless.Local(_) | Matchless.ClosureSlot(_) | Matchless.LocalAnon(_) |
            Matchless.LocalAnonMut(_) | Matchless.Literal(_) | Matchless.LitInt64(_) |
            Matchless.MakeEnum(_, _, _) | Matchless.MakeStruct(_) | Matchless.ZeroNat |
            Matchless.SuccNat => Set.empty
        case Matchless.App(fn, args) => loop(fn) ++ args.iterator.flatMap(loop).toSet
        case Matchless.Let(_, expr, in) => loop(expr) ++ loop(in)
        case Matchless.LetMut(_, in) => loop(in)
        case Matchless.If(cond, thenExpr, elseExpr) =>
          bool(cond) ++ loop(thenExpr) ++ loop(elseExpr)
        case Matchless.SwitchVariant(on, _, cases, default) =>
          cheap(on) ++ cases.iterator.flatMap { case (_, branch) => loop(branch) }.toSet ++
            default.fold(Set.empty[Matchless.Global[ScopeKey]])(loop)
        case Matchless.Always(cond, thenExpr) => bool(cond) ++ loop(thenExpr)
        case Matchless.GetEnumElement(arg, _, _, _) => loop(arg)
        case Matchless.GetStructElement(arg, _, _) => loop(arg)
        case Matchless.PrevNat(of) => loop(of)
      }

    loop(expression)
  }

  private final class MixedCompilationNamespace[P](
      mixed: LocalRuntime.CheckedMixed[P],
      basePackages: Packages,
      resolution: Resolution,
      predefKeep: Option[Set[(PackageName, Identifier)]]
  )(implicit ec: Par.EC)
      extends CompilationNamespace[MixedScopeKey] {
    override implicit val keyOrder: Ordering[MixedScopeKey] = MixedScopeKey.ordering
    override val keyShow: Show[MixedScopeKey] = MixedScopeKey.show

    private val scopedPackages: Packages = predefKeep match {
      case None => basePackages
      case Some(keep) =>
        val predef = basePackages(PredefKey)
        val filtered = PackageMap.filterLets(
          predef,
          (packageName, name) => keep((packageName, name))
        )
        basePackages.updated(PredefKey, filtered)
    }

    def rootKey: MixedScopeKey = LooseRoot

    def identOf(key: MixedScopeKey, packageName: PackageName): NonEmptyList[String] =
      key match {
        case LooseRoot | LooseMember(_) | PredefKey => packageName.parts
        case LibraryKey((name, version)) =>
          packageName.parts.prependList(List(s"_${name.name}", version.render))
      }

    def depFor(source: MixedScopeKey, packageName: PackageName): MixedScopeKey =
      resolution.getOrElse(
        source -> packageName,
        throw CliException.Basic(
          show"unresolved mixed package dependency " +
            s"${MixedScopeKey.show.show(source)} -> $packageName"
        )
      )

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
      MatchlessFromTypedExpr.Compiled[MixedScopeKey]
    ] = {
      val tasks = SortedMap.from(scopedPackages.iterator.map { case (key, packageMap) =>
        key -> MatchlessFromTypedExpr.startCompileRaw(key, packageMap)
      })
      tasks.transform((_, task) => Par.await(task))
    }

    private def compileWithOptions(
        localPassOptions: Matchless.LocalPassOptions,
        enableGlobalInlining: Boolean
    ): SortedMap[MixedScopeKey, MatchlessFromTypedExpr.Compiled[MixedScopeKey]] = {
      val raw = startRaw()
      if (enableGlobalInlining)
        MatchlessGlobalInlining.optimize(raw, topoSort, depFor, localPassOptions)
      else
        raw.transform((_, packages) => MatchlessFromTypedExpr.cleanup(packages, localPassOptions))
    }

    lazy val compiled = compileWithOptions(
      Matchless.LocalPassOptions.Default,
      enableGlobalInlining = true
    )

    def compiledWithMatchlessOptions(
        localPassOptions: Matchless.LocalPassOptions,
        enableGlobalInlining: Boolean
    ): SortedMap[MixedScopeKey, MatchlessFromTypedExpr.Compiled[MixedScopeKey]] =
      compileWithOptions(localPassOptions, enableGlobalInlining)

    private def loosePack(packageName: PackageName): Option[Package.Compiled] =
      mixed.localImplementations.get(packageName)

    def exportedValues(
        packageName: PackageName
    ): Option[Map[Identifier.Bindable, Type]] =
      loosePack(packageName).map { pack =>
        pack.exports.iterator.collect {
          case ExportedName.Binding(name, Referant.Value(tpe)) => name -> tpe
        }.toMap
      }

    def exportedTestEntry(
        packageName: PackageName,
        bindable: Identifier.Bindable
    ): Option[Package.TestEntry[Any]] =
      loosePack(packageName).flatMap(Package.testEntryForBindable(_, bindable))

    lazy val testEntries: Map[
      PackageName,
      Either[Package.TestDiscoveryError, Package.TestEntry[Any]]
    ] =
      PackageMap.fromIterable(mixed.localImplementations.valuesIterator.toList).testEntries

    def mainValues(mainTypeFn: Type => Boolean): Map[PackageName, (Identifier.Bindable, Type)] =
      mixed.localImplementations.iterator.flatMap { case (packageName, pack) =>
        pack.lets.findLast { case (_, _, expression) => mainTypeFn(expression.getType) }
          .map { case (name, _, expression) => packageName -> (name -> expression.getType) }
      }.toMap

    lazy val externals: SortedMap[
      MixedScopeKey,
      Map[PackageName, List[(Identifier.Bindable, Type)]]
    ] =
      SortedMap.from(scopedPackages.iterator.map { case (key, packageMap) =>
        key -> packageMap.allExternals
      })

    def treeShake(roots: Set[(PackageName, Identifier)]): CompilationNamespace[MixedScopeKey] = {
      val raw = startRaw()
      val rootRefs = roots.iterator.map { case (packageName, identifier) =>
        (depFor(rootKey, packageName), packageName, identifier)
      }.toList
      val reached = Dag.transitiveSet(rootRefs) { case (key, packageName, identifier) =>
        identifier match {
          case bindable: Identifier.Bindable =>
            raw.get(key).flatMap(_.get(packageName)).toList
              .flatMap(_.collectFirst { case (`bindable`, expression) => expression })
              .flatMap(globals)
              .map(global => (depFor(global.from, global.pack), global.pack, global.name))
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
      val predef = keepByScope.getOrElse(PredefKey, Set.empty)
      new MixedCompilationNamespace(filtered, packageScopes(filtered), resolution, Some(predef))
    }

    def rootPackages: SortedSet[PackageName] = mixed.localImplementations.keySet
  }
}
