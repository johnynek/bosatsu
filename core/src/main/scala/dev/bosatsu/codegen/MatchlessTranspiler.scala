package dev.bosatsu.codegen

import cats.{Eq, Show}
import cats.data.NonEmptyList
import cats.syntax.all.*
import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.{CompileOptions, EntryPoints, Package, PackageMap, PackageName, Par, Parser, PlatformIO}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.edn.Edn
import dev.bosatsu.graph.Toposort
import dev.bosatsu.matchless.{MatchlessDoc, MatchlessEdn, Name, PassOptions, TreeShake}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.BundleFile.FileType
import dev.bosatsu.tool.{BundleFile, CliException, ExitCode, MainIdentifier, ShowEdn, ShowSupport}
import org.typelevel.paiges.Doc
import scala.collection.immutable.SortedMap
import scala.collection.mutable

object MatchlessTranspiler extends Transpiler {
  import Edn.*

  final case class Arguments[F[_], P](
      mains: List[(PackageName, Option[Bindable])],
      entries: EntryPoints,
      format: Option[FileType],
      output: P,
      platformIO: PlatformIO[F, P]
  ) {
    def withDefaults(default: Option[PackageName], config: EntryPoints): Arguments[F, P] = {
      val effective = EntryPoints(
        entries.configuredTestTypes.orElse(config.configuredTestTypes),
        if (entries.mainTypes.isEmpty) config.mainTypes else entries.mainTypes
      )
      val named =
        if (mains.isEmpty && effective.mainTypes.isEmpty) default.toList.map(_ -> None)
        else mains
      copy(mains = named, entries = effective)
    }
  }

  type Args[F[_], P] = Arguments[F, P]

  def entryPoints[F[_], P](args: Arguments[F, P]): EntryPoints = args.entries

  private implicit val entryArgument: Argument[Type] =
    Parser.argFromParser(Type.fullyResolvedParser, "type", "entry type",
      "Use a fully qualified type, such as Bosatsu/Predef::Test.")

  private val types: Opts[EntryPoints] = {
    val tests = Opts.options[Type]("test-type", "test runner input type, in priority order")
      .map(_.toList)
      .orElse(Opts.flag("no-tests", "omit package tests from the bundle").as(List.empty[Type]))
      .orNone
    val mains = Opts.options[Type](
      "main-type", "discover mains and check named mains against runner types in priority order"
    ).orEmpty
    (tests, mains).mapN(EntryPoints(_, _))
  }

  def arguments[F[_], P](platformIO: PlatformIO[F, P]): Opts[Arguments[F, P]] = {
    import MainIdentifier.argument
    arguments(platformIO, Opts.options[(PackageName, Option[Bindable])]("main", MainIdentifier.help).orEmpty)
  }

  private[bosatsu] def arguments[F[_], P](
      platformIO: PlatformIO[F, P],
      mains: Opts[List[(PackageName, Option[Bindable])]]
  ): Opts[Arguments[F, P]] = {
    import platformIO.pathArg
    (
      mains,
      types,
      BundleFile.fileType,
      Opts.option[P]("output", "file to write the Matchless bundle to", "o")
    ).mapN(Arguments(_, _, _, _, platformIO))
  }

  // A flat file namespace includes dependencies. `sources` names the explicit
  // inputs, the only packages searched for tests and mains, as tool test does.
  def renderFiles[F[_], P, A](
      packs: PackageMap.Typed[A],
      sources: List[PackageName],
      args: Arguments[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {
    val entries = args.entries
    val types = Type.allConsts(entries.configured)
    val discover = entries.testTypes.nonEmpty || entries.mainTypes.nonEmpty
    val roots = args.mains.map(_._1) ::: types.map(_.tpe.toDefined.packageName) :::
      (if (discover) sources else Nil)
    render(
      CompilationSource.matchlessFiles(packs, Nil, roots),
      args,
      sources.toSet
    )
  }

  def renderAll[F[_], P, K](
      ns: CompilationNamespace[K],
      args: Arguments[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] =
    // Every library embeds the compiler's Predef. A broad selector such as
    // `exists a. a` must not turn its final helper into an application entry.
    render(ns, args, ns.rootPackages - PackageName.PredefName)

  private[bosatsu] enum Access derives CanEqual {
    case Discover, Named
    case Exports(iface: Package.Interface)
  }

  private[bosatsu] final case class Root[K](
      key: K,
      scope: EntryPoints.Scope,
      packages: SortedMap[PackageName, Access]
  )

  private def render[F[_], P, K](
      ns: CompilationNamespace[K],
      args: Arguments[F, P],
      sourcePackages: Set[PackageName]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {
    val access = ns.entryPackages.toMap.transform { (pn, _) =>
      if (sourcePackages(pn)) Access.Discover else Access.Named
    }
    renderRoots(ns, args, NonEmptyList.one(Root(ns.rootKey, ns.entryScope, access)))
  }

  // Default runners need no validation. Each configured runner must
  // be visible somewhere and can select values only in those scopes
  // where the entire type is visible and well-kinded.
  private def visibleEntries[K: Ordering](
      roots: NonEmptyList[Root[K]],
      types: EntryPoints
  ): Either[String, SortedMap[K, EntryPoints]] = {
    val configured = types.configured.distinct
    val seen = mutable.Set.empty[Type]
    val visible = SortedMap.from(roots.toList.iterator.map { root =>
      val valid = configured.filter(t => root.scope.validate(t :: Nil).isRight).toSet
      seen ++= valid
      root.key -> EntryPoints(
        types.configuredTestTypes.map(_.filter(valid)),
        types.mainTypes.filter(valid)
      )
    })
    roots.head.scope.validate(configured.filterNot(seen)).as(visible)
  }

  private[bosatsu] def renderRoots[F[_], P, K](
      ns: CompilationNamespace[K],
      args: Arguments[F, P],
      roots: NonEmptyList[Root[K]]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {
    // A package name has a unique owner among the selected roots. Its
    // dependencies, however, may resolve differently in every root.
    val types = args.entries
    val targets = SortedMap.from(roots.toList.iterator.flatMap { root =>
      root.packages.iterator.map { case (pn, access) => pn -> (root, access) }
    })
    def owner(pn: PackageName): K = targets(pn)._1.key

    // Intersect the interface with the implementation. Equivalent source
    // spellings in a flag and a declaration lower to the same Matchless key.
    val mainNames = mutable.Map.empty[PackageName, Map[Bindable, Type]]
    def names[A](pack: Package.Typed[A], access: Access): Map[Bindable, Type] =
      mainNames.getOrElseUpdate(pack.name, {
        val stable = access match {
          case Access.Exports(iface) => Package.exportedValues(iface.exports)
          case _                     => Package.stableValues(pack)
        }
        val declared = pack.lets.iterator.map(_._1) ++ pack.externalDefs.iterator
        declared.flatMap(n => stable.get(n).map(n -> _)).toMap
      })

    val result = for {
      source <- ns.bundleSource.toRight("this compilation has no Matchless origin encoding")
      visible <- visibleEntries(roots, types)(using ns.keyOrder)
      candidates = targets.iterator.collect {
        case (pn, (root, Access.Discover)) =>
          (pn, source.packages(root.key).toMap(pn), root.scope, visible(root.key))
      }.toList
      discovered = if (types.mainTypes.isEmpty) Nil else candidates.flatMap {
        case (pn, pack, scope, entries) =>
          scope.main(pack, entries.mainTypes).map { case (b, entry) => (pn, b, Some(entry)) }
      }
      tests <- if (types.testTypes.isEmpty) Right(Nil)
        else candidates.traverseFilter { case (pn, pack, scope, entries) =>
          scope.discoverTest(pack, entries.testTypes).leftMap(_.message).map(_.map(t => pn -> t))
        }
      // An explicit selector may also name a private binding selected by type.
      selectedNames = if (args.mains.isEmpty) Set.empty[(PackageName, Bindable)]
        else (tests.iterator.map((pn, t) => (pn, t.name)) ++
          discovered.iterator.map((pn, b, _) => (pn, b))).toSet
      named <- args.mains.traverse { case (pn, name) =>
        // A library's published interface can outlive a missing
        // implementation. Report the broken input before looking up a let.
        val target = for {
          pair <- targets.get(pn).toRight(s"unknown main package ${pn.asString}")
          (root, access) = pair
          pack <- source.packages(root.key).toMap.get(pn).toRight(
            s"missing implementation of ${pn.asString} in ${ns.keyShow.show(root.key)}"
          )
        } yield (root, access, pack)
        target.flatMap { case (root, access, pack) =>
          val binding = name match {
            case None =>
              Package.mainValue(pack).map(t => t._1 -> t._3.getType)
                .toRight(s"no final value in ${pn.asString}")
            case Some(b) =>
              val selected =
                if (selectedNames((pn, b))) pack.program._1.getLet(b).map(_._2.getType)
                else None
              selected.orElse(names(pack, access).get(b)).map(b -> _).toRight {
                val id = s"${pn.asString}::${b.sourceCodeRepr}"
                access match {
                  case Access.Exports(_) => s"$id is not exported by ${ns.keyShow.show(root.key)}"
                  case _ => s"cannot select $id as a main. Select an export, the package test or the final value."
                }
              }
          }
          binding.flatMap { case (b, actual) =>
            if (types.mainTypes.isEmpty) {
              // A named main can be any value. Record a standard runner when
              // possible without enabling discovery or excluding other values.
              val entry = Option.when(root.scope.accepts(actual, Type.ProgMainType))(Type.ProgMainType)
              Right((pn, b, entry))
            } else {
              root.scope.first(actual, visible(root.key).mainTypes)
                .map(entry => (pn, b, Some(entry)))
                .toRight(s"main ${pn.asString}::${b.sourceCodeRepr} has type ${EntryPoints.render(actual)}" +
                  s", expected one of ${types.mainTypes.map(EntryPoints.render).mkString(", ")}")
            }
          }
        }
      }
      scopes <- Toposort.sort(source.packages.keys)(source.dependencies)(using ns.keyOrder)
        .toEither.leftMap(failure =>
          s"cyclic library dependencies in Matchless bundle: ${failure.showCycle(using ns.keyShow)}"
        )
      packages <- ns.topoSort.toEither.leftMap(failure =>
        s"cyclic package dependencies in Matchless bundle: ${failure.showCycle(using packageShow(ns))}"
      )
      selected = (named ::: discovered).distinct
      bindings = tests.map((pn, test) => (owner(pn), pn, test.name)) :::
        selected.map((pn, name, _) => (owner(pn), pn, name))
      origins <- encodeOrigins(
        ns,
        source,
        scopes.toList.flatMap(_.toList),
        packages.toList.flatMap(_.toList),
        bindings,
        tests.map((pn, test) => owner(pn) -> test.entry) :::
          selected.flatMap((pn, _, tpe) => tpe.map(owner(pn) -> _))
      )
    } yield {
      val data = bundle(
        args.platformIO.buildInfo.version,
        pn => source.origin.codec.encode(owner(pn)),
        tests,
        selected,
        origins
      )
      val doc = BundleFile.encoding(args.platformIO, args.output, args.format) match {
        case FileType.Json => ShowEdn.ednToJson(data).toDoc
        case FileType.Edn  => MatchlessDoc(data)
      }
      List(args.output -> doc)
    }
    args.platformIO.moduleIOMonad.fromEither(result.leftMap(CliException.Basic(_, ExitCode.Error)))
  }

  // Only a package outside the root needs its scope to identify it.
  private def packageShow[K](ns: CompilationNamespace[K]): Show[(K, PackageName)] =
    Show.show { case (key, pn) =>
      if (ns.isRoot(key)) pn.asString
      else s"${pn.asString} in ${ns.keyShow.show(key)}"
    }

  private def encodeOrigins[K](
      ns: CompilationNamespace[K],
      source: CompilationNamespace.BundleSource[K],
      scopes: List[K],
      packages: List[(K, PackageName)],
      roots: List[(K, PackageName, Bindable)],
      entryTypes: List[(K, Type)]
  ): Either[String, List[Edn]] = {
    given Ordering[K] = ns.keyOrder
    given Eq[K] = Eq.instance(ns.keyOrder.equiv)
    given MatchlessEdn.Origin[K] = source.origin
    val origin = source.origin.codec

    // Resolve each reachable Global from its original scope. Inlining may
    // leave an origin with no definitions but still needing its :deps.
    val deps = mutable.TreeMap.empty[K, SortedMap[PackageName, K]]
    val compiled = ns.compiled
    def resolve(from: K, pn: PackageName): K = {
      val provider = ns.depFor(from, pn)
      if (!ns.keyOrder.equiv(from, provider)) {
        val prev = deps.getOrElse(from, SortedMap.empty[PackageName, K])
        deps.update(from, prev.updated(pn, provider))
      }
      provider
    }
    val keep = TreeShake.reachable(compiled, roots.map { case (k, p, n) =>
      (k, p, Name.fromBindable(n))
    }, resolve)
    // A type can name a dependency even after inlining erased its last
    // runtime reference. Its origin is still needed to interpret the entry.
    val typeOrigins = entryTypes.flatMap { case (from, entry) =>
      Type.allConsts(entry :: Nil).map(tc => resolve(from, tc.tpe.toDefined.packageName))
    }
    val needed = keep.map((key, pn, _) => (key, pn))
    packages.filter(needed).traverse { case (key, pn) =>
      ShowSupport.matchlessPackage(
        source.packages(key).toMap(pn),
        compiled(key).getOrElse(pn, Nil),
        name => keep((key, pn, name))
      ).bimap(_.message, pack => (key, pack))
    }.flatMap { shown =>
      // Standalone inputs can refer to an implementation that wasn't supplied.
      // Every reachable name needs a definition or an external declaration.
      val missing = shown.foldLeft(keep) { case (names, (key, pack)) =>
        val found = pack.defs.iterator.map(_._1) ++ pack.externals.iterator.map(_._1)
        names -- found.map(name => (key, pack.name, name))
      }
      missing.headOption match {
        case Some((key, pn, name)) =>
          Left(
            s"missing implementation of ${pn.asString}::${name.asString} " +
              s"in ${ns.keyShow.show(key)}"
          )
        case None =>
          val typeScopes = SortedMap.from(typeOrigins.map(_ -> List.empty[Edn]))
          val byScope = shown.foldRight(typeScopes) {
            case ((key, pack), forms) =>
              val form = ShowEdn.encodeMatchlessPackage(pack)
              forms.updated(key, form :: forms.getOrElse(key, Nil))
          }
          Right(scopes.collect {
            case key if ns.isRoot(key) || byScope.contains(key) || deps.contains(key) =>
              val imports = deps.get(key).toList.flatMap { mapping =>
                val entries = mapping.iterator.map { case (pn, target) =>
                  EString(pn.asString) -> origin.encode(target)
                }
                List(EKeyword("deps"), EMap(entries.toList))
              }
              EList(
                ESymbol("origin") :: origin.encode(key) :: imports :::
                  List(EKeyword("packages"), EVector(byScope.getOrElse(key, Nil)))
              )
          })
      }
    }
  }

  private def bundle(
      compiler: String,
      origin: PackageName => Edn,
      tests: List[(PackageName, EntryPoints.SelectedTest[Any])],
      mains: List[(PackageName, Bindable, Option[Type])],
      origins: List[Edn]
  ): Edn = {
    def entry(tag: String, pn: PackageName, name: Bindable, tpe: Option[Type]): Edn =
      EList(
        ESymbol(tag) :: origin(pn) :: EString(pn.asString) ::
          MatchlessEdn.nameKey(Name.fromBindable(name)) :: tpe.toList.map(ShowEdn.encodeType)
      )

    val testForms = tests.map { case (pn, test) =>
      entry("test", pn, test.name, Some(test.entry))
    }
    val mainForms = mains.map((pn, name, tpe) => entry("main", pn, name, tpe))
    val passes = ShowEdn.matchlessPassFields(
      CompileOptions.Default.enabledTypedPasses,
      PassOptions.Default.enabledPasses
    )
    EList(
      List(
        ESymbol("bundle"),
        EKeyword("format"), ESymbol("1"),
        EKeyword("compiler"), EString(compiler)
      ) ::: passes ::: List(
        EKeyword("tests"), EVector(testForms),
        EKeyword("mains"), EVector(mainForms),
        EKeyword("origins"), EVector(origins)
      )
    )
  }
}
