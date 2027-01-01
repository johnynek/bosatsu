package dev.bosatsu.codegen

import cats.{Eq, Show}
import cats.syntax.all.*
import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.{CompileOptions, EntryPoints, Package, PackageMap, PackageName, Par, Parser, PlatformIO}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.edn.Edn
import dev.bosatsu.graph.Toposort
import dev.bosatsu.matchless.{MatchlessDoc, MatchlessEdn, PassOptions, TreeShake}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{CliException, ExitCode, MainIdentifier, ShowEdn, ShowSupport}
import org.typelevel.paiges.Doc
import scala.collection.immutable.SortedMap
import scala.collection.mutable

object MatchlessTranspiler extends Transpiler {
  import Edn.*

  final case class Arguments[F[_], P](
      mains: List[(PackageName, Option[Bindable])],
      entries: EntryPoints,
      json: Boolean,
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
    val mains = Opts.options[Type]("main-type", "discover mains by runner input type, in priority order").orEmpty
    (tests, mains).mapN(EntryPoints(_, _))
  }

  def arguments[F[_], P](platformIO: PlatformIO[F, P]): Opts[Arguments[F, P]] = {
    import MainIdentifier.argument
    import platformIO.pathArg
    (
      Opts.options[(PackageName, Option[Bindable])]("main", MainIdentifier.help).orEmpty,
      types,
      Opts.flag("json", "write the same JSON projection as show --json").orFalse,
      Opts.option[P]("output", "file to write the Matchless bundle to", "o")
    ).mapN(Arguments(_, _, _, _, platformIO))
  }

  def opts[F[_], P](plat: PlatformIO[F, P]): Opts[Arguments[F, P]] =
    Opts.subcommand("matchless", "write a self-contained Matchless bundle")(
      arguments(plat)
    )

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

  private def render[F[_], P, K](
      ns: CompilationNamespace[K],
      args: Arguments[F, P],
      sourcePackages: Set[PackageName]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {
    // A backticked name can compare equal to a plain name but encode
    // differently. Serialize the binder from the declaration, never the flag.
    val mainNames = mutable.Map.empty[PackageName, Map[Bindable, (Bindable, Type)]]
    def names[A](pack: Package.Typed[A]): Map[Bindable, (Bindable, Type)] =
      mainNames.getOrElseUpdate(pack.name, {
        val stable = Package.stableValues(pack)
        val declared = pack.lets.iterator.map(_._1) ++ pack.externalDefs.iterator
        declared.flatMap(n => stable.get(n).map(t => n -> (n, t))).toMap
      })

    val result = for {
      source <- ns.bundleSource.toRight("this compilation has no Matchless origin encoding")
      root = source.packages(ns.rootKey)
      scope = ns.entryScope
      types = args.entries
      _ <- scope.validate(types.configured)
      candidates = root.toMap.toList.filter(p => sourcePackages(p._1))
      discovered = if (types.mainTypes.isEmpty) Nil else candidates.flatMap { case (pn, pack) =>
        scope.main(pack, types.mainTypes).map { case (b, entry) => (pn, b, Some(entry)) }
      }
      tests <- candidates.traverseFilter { case (pn, pack) =>
        scope.test(pack, types.testTypes).leftMap(_.message).map(_.map(t => pn -> t))
      }
      // An explicit selector may also name a private binding already
      // selected by type. Preserve its declaration spelling and deduplicate
      // the two routes to the same main below.
      selectedNames = if (args.mains.isEmpty) Map.empty[(PackageName, Bindable), Bindable]
        else (tests.map((pn, t) => (pn, t.name) -> t.name) :::
          discovered.map((pn, b, _) => (pn, b) -> b)).toMap
      named <- args.mains.traverse { case (pn, name) =>
        root.toMap.get(pn).toRight(s"unknown main package ${pn.asString}").flatMap { pack =>
          val binding = name match {
            case None =>
              Package.mainValue(pack).map(t => t._1 -> t._3.getType)
                .toRight(s"no final value in ${pn.asString}")
            case Some(b) =>
              val selected = selectedNames.get((pn, b)).flatMap { n =>
                pack.program._1.getLet(n).map(binding => n -> binding._2.getType)
              }
              selected.orElse(names(pack).get(b)).toRight(
                s"cannot select ${pn.asString}::${b.sourceCodeRepr} as a main. " +
                  "Select an export, the package test or the final value."
              )
          }
          binding.flatMap { case (b, actual) =>
            if (types.mainTypes.isEmpty) Right((pn, b, Option.empty[Type]))
            else {
              scope.first(actual, types.mainTypes)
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
      roots = tests.map((pn, test) => (ns.rootKey, pn, test.name)) :::
        selected.map((pn, name, _) => (ns.rootKey, pn, name))
      origins <- encodeOrigins(
        ns,
        source,
        scopes.toList.flatMap(_.toList),
        packages.toList.flatMap(_.toList),
        roots,
        tests.map(_._2.entry) ::: selected.flatMap(_._3)
      )
    } yield {
      val data = bundle(
        args.platformIO.buildInfo.version,
        source.origin.codec.encode(ns.rootKey),
        tests,
        selected,
        origins
      )
      val doc = if (args.json) ShowEdn.ednToJson(data).toDoc else MatchlessDoc(data)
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
      entryTypes: List[Type]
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
    val keep = TreeShake.reachable(compiled, roots, resolve)
    // A type can name a dependency even after inlining erased its last
    // runtime reference. Its origin is still needed to interpret the entry.
    val typeOrigins = Type.allConsts(entryTypes).map(tc =>
      resolve(ns.rootKey, tc.tpe.toDefined.packageName)
    )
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
            s"missing implementation of ${pn.asString}::${name.sourceCodeRepr} " +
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
      root: Edn,
      tests: List[(PackageName, EntryPoints.SelectedTest[Any])],
      mains: List[(PackageName, Bindable, Option[Type])],
      origins: List[Edn]
  ): Edn = {
    def entry(tag: String, pn: PackageName, name: Bindable, tpe: Option[Type]): Edn =
      EList(
        ESymbol(tag) :: root :: EString(pn.asString) ::
          MatchlessEdn.bindable(name) :: tpe.toList.map(ShowEdn.encodeType)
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
