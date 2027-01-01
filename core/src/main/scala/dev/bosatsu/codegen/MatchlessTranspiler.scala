package dev.bosatsu.codegen

import cats.Eq
import cats.syntax.all.*
import com.monovore.decline.Opts
import dev.bosatsu.{CompileOptions, Package, PackageMap, PackageName, Par, PlatformIO}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.edn.Edn
import dev.bosatsu.graph.Toposort
import dev.bosatsu.matchless.{MatchlessDoc, MatchlessEdn, PassOptions, TreeShake}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{CliException, MainIdentifier, ShowEdn, ShowSupport}
import org.typelevel.paiges.Doc
import scala.collection.immutable.SortedMap
import scala.collection.mutable

object MatchlessTranspiler extends Transpiler {
  import Edn.*

  final case class Arguments[F[_], P](
      mains: List[(PackageName, Option[Bindable])],
      noTests: Boolean,
      json: Boolean,
      output: P,
      platformIO: PlatformIO[F, P]
  ) {
    def withDefaultMain(default: Option[PackageName]): Arguments[F, P] =
      if (mains.nonEmpty) this else copy(mains = default.toList.map(_ -> None))
  }

  type Args[F[_], P] = Arguments[F, P]

  def arguments[F[_], P](platformIO: PlatformIO[F, P]): Opts[Arguments[F, P]] = {
    import MainIdentifier.argument
    import platformIO.pathArg
    (
      Opts.options[(PackageName, Option[Bindable])]("main", MainIdentifier.help).orEmpty,
      Opts.flag("no-tests", "omit package tests from the bundle").orFalse,
      Opts.flag("json", "write the same JSON projection as show --json").orFalse,
      Opts.option[P]("output", "file to write the Matchless bundle to", "o")
    ).mapN(Arguments(_, _, _, _, platformIO))
  }

  def opts[F[_], P](plat: PlatformIO[F, P]): Opts[Transpiler.Optioned[F, P]] =
    Opts.subcommand("matchless", "write a self-contained Matchless bundle")(
      arguments(plat).map(args => Transpiler.optioned(this)(args))
    )

  override private[codegen] def renderFiles[F[_], P, A](
      packs: PackageMap.Typed[A],
      inputs: List[(P, PackageName)],
      args: Arguments[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {
    val testPackages = if (args.noTests) Nil else inputs.map(_._2)
    val roots = args.mains.map(_._1) ::: testPackages
    render(
      CompilationSource.matchlessFiles(packs, Nil, roots),
      args,
      testPackages.toSet
    )
  }

  def renderAll[F[_], P, K](
      ns: CompilationNamespace[K],
      args: Arguments[F, P]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] =
    render(ns, args, ns.rootPackages)

  private def render[F[_], P, K](
      ns: CompilationNamespace[K],
      args: Arguments[F, P],
      testPackages: Set[PackageName]
  )(implicit ec: Par.EC): F[List[(P, Doc)]] = {
    // A backticked name can compare equal to a plain name but encode
    // differently. Serialize the binder from the declaration, never the flag.
    val mainNames = mutable.Map.empty[PackageName, Map[Bindable, Bindable]]
    def names[A](pack: Package.Typed[A]): Map[Bindable, Bindable] =
      mainNames.getOrElseUpdate(pack.name, {
        val stable = Package.stableValues(pack)
        val declared = pack.lets.iterator.map(_._1) ++ pack.externalDefs.iterator
        declared.filter(stable.contains).map(n => n -> n).toMap
      })

    val result = for {
      source <- ns.bundleSource.toRight("this compilation has no Matchless origin encoding")
      root = source.packages(ns.rootKey)
      mains <- args.mains.traverse { case (pn, name) =>
        root.toMap.get(pn).toRight(s"unknown main package ${pn.asString}").flatMap { pack =>
          name match {
            case None =>
              Package.mainValue(pack).map(t => pn -> t._1)
                .toRight(s"no final value in ${pn.asString}")
            case Some(b) =>
              names(pack).get(b).map(pn -> _).toRight(
                s"cannot select ${pn.asString}::${b.sourceCodeRepr} as a main. " +
                  "Select an export, the package test or the final value."
              )
          }
        }
      }
      discovered =
        if (args.noTests) Nil
        else ns.testEntries.iterator.filter(t => testPackages(t._1)).toList.sortBy(_._1)
      tests <- discovered.traverse { case (pn, test) =>
        test.leftMap(_.message).map(entry => pn -> entry)
      }
      scopes <- Toposort.sort(source.packages.keys)(source.dependencies)(using ns.keyOrder)
        .toSuccess.toRight("cyclic library dependencies in Matchless bundle")
      packages <- ns.topoSort.toSuccess
        .toRight("cyclic package dependencies in Matchless bundle")
      selected = mains.distinct
      roots = tests.map((pn, test) => (ns.rootKey, pn, test.bindable)) :::
        selected.map((pn, name) => (ns.rootKey, pn, name))
      origins <- encodeOrigins(
        ns,
        source,
        scopes.toList.flatMap(_.toList),
        packages.toList.flatMap(_.toList),
        roots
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
    args.platformIO.moduleIOMonad.fromEither(result.leftMap(CliException.Basic(_)))
  }

  private def encodeOrigins[K](
      ns: CompilationNamespace[K],
      source: CompilationNamespace.BundleSource[K],
      scopes: List[K],
      packages: List[(K, PackageName)],
      roots: List[(K, PackageName, Bindable)]
  ): Either[String, List[Edn]] = {
    given Ordering[K] = ns.keyOrder
    given Eq[K] = Eq.instance(ns.keyOrder.equiv)
    given MatchlessEdn.Origin[K] = source.origin
    val origin = source.origin.codec

    // Resolve each reachable Global from its original scope. Inlining may
    // leave an origin with no definitions but still needing its :deps.
    val deps = mutable.TreeMap.empty[K, SortedMap[PackageName, K]]
    val compiled = ns.compiled
    val keep = TreeShake.reachable(compiled, roots, { (from, pn) =>
      val provider = ns.depFor(from, pn)
      if (!ns.keyOrder.equiv(from, provider)) {
        val prev = deps.getOrElse(from, SortedMap.empty[PackageName, K])
        deps.update(from, prev.updated(pn, provider))
      }
      provider
    })
    val needed = keep.map((key, pn, _) => (key, pn))
    val byScope = mutable.TreeMap.empty[K, List[Edn]]
    // Standalone inputs can refer to an implementation that wasn't supplied.
    // Every reachable name needs a definition or an external declaration.
    var missing = keep
    packages.reverseIterator.foreach { case (key, pn) =>
      if (needed((key, pn))) {
        val pack = ShowSupport.matchlessPackage(
          source.packages(key).toMap(pn),
          compiled(key).getOrElse(pn, Nil),
          name => keep((key, pn, name))
        )
        val names = pack.defs.iterator.map(_._1) ++ pack.externals.iterator.map(_._1)
        missing = missing -- names.map(name => (key, pn, name))
        val form = ShowEdn.encodeMatchlessPackage(pack)
        byScope.update(key, form :: byScope.getOrElse(key, Nil))
      }
    }

    missing.headOption match {
      case Some((key, pn, name)) =>
        Left(
          s"missing implementation of ${pn.asString}::${name.sourceCodeRepr} " +
            s"in ${ns.keyShow.show(key)}"
        )
      case None =>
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

  private def bundle(
      compiler: String,
      root: Edn,
      tests: List[(PackageName, Package.TestEntry[Any])],
      mains: List[(PackageName, Bindable)],
      origins: List[Edn]
  ): Edn = {
    def entry(tag: String, pn: PackageName, name: Bindable, tpe: Option[Type]): Edn =
      EList(
        ESymbol(tag) :: root :: EString(pn.asString) ::
          MatchlessEdn.bindable(name) :: tpe.toList.map(ShowEdn.encodeType)
      )

    val testForms = tests.map { case (pn, test) =>
      val tpe = test match {
        case Package.TestEntry.PlainTest(_, _, _) => Type.TestType
        case Package.TestEntry.ProgTest(_, _, _)  => Type.ProgTestType
      }
      entry("test", pn, test.bindable, Some(tpe))
    }
    val mainForms = mains.map((pn, name) => entry("main", pn, name, None))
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
