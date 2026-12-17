package dev.bosatsu.tool_command

import cats.Show
import cats.data.NonEmptyList
import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{
  Identifier,
  Kind,
  Package,
  PackageName,
  Par,
  PlatformIO,
  Region,
  ReservedPackage,
  TypeName
}
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource}
import dev.bosatsu.codegen.clang.{ClangGen, ClangTranspiler, Code}
import dev.bosatsu.rankn.{Type, TypeEnv}
import dev.bosatsu.tool.{
  CliException,
  InterfaceLabels,
  LocalRuntime,
  LocalRuntimeManifest,
  MixedCompilationSource,
  MixedScopeKey,
  Output,
  PackageBindings
}
import org.typelevel.paiges.Doc
import scala.annotation.tailrec
import scala.collection.immutable.{SortedMap, SortedSet}

object EmitCCommand {
  // The native Prog runners call the unboxed one-field wrapper directly and
  // pass List[String] to its callback. A loose package controls the
  // definitions behind these nominal names, so recognizing the wrapper type
  // alone cannot authorize those calls.
  private def supportsNativeProgWrapper(
      progTypes: Option[TypeEnv[Kind.Arg]],
      wrapperName: TypeName,
      resultType: Type
  ): Boolean = {
    val owner = ReservedPackage.Prog.name
    val progName = ReservedPackage.Prog.typeName("Prog")
    val progType = Type.const(owner, progName)
    val argsType = Type.TyApply(Type.ListType, Type.StrType)

    def validCallback(tpe: Type): Boolean =
      Type.splitQuantifiers(tpe)._3 match {
        case Type.Fun(NonEmptyList(arg, Nil), result) if arg.sameAs(argsType) =>
          Type.splitQuantifiers(result)._3 match {
            case Type.TyApply(Type.TyApply(`progType`, _), actual) =>
              actual.sameAs(resultType)
            case _ => false
          }
        case _ => false
      }

    progTypes.exists { types =>
      types.getType(owner, progName).exists { prog =>
        prog.isOpaque && prog.annotatedTypeParams
          .map(_._2) === List(Kind.Type.co, Kind.Type.co)
      } && types.getType(owner, wrapperName).exists { wrapper =>
        wrapper.constructors match {
          case ctor :: Nil if ctor.isSingleArg =>
            validCallback(ctor.args.head.tpe)
          case _ => false
        }
      }
    }
  }

  private def supportsNativeProgTest(
      progTypes: Option[TypeEnv[Kind.Arg]]
  ): Boolean =
    supportsNativeProgWrapper(
      progTypes,
      ReservedPackage.Prog.typeName("ProgTest"),
      Type.TestType
    )

  private def supportsNativeProgMain(
      progTypes: Option[TypeEnv[Kind.Arg]]
  ): Boolean =
    supportsNativeProgWrapper(
      progTypes,
      ReservedPackage.Prog.typeName("Main"),
      Type.IntType
    )

  private def progTypesForMember[P](
      scope: LocalRuntime[P],
      member: PackageName
  ): Option[TypeEnv[Kind.Arg]] =
    scope.mixed match {
      case Some(mixed) =>
        MixedCompilationSource.typeEnvForMember(
          mixed,
          member,
          ReservedPackage.Prog.name
        )
      case None =>
        scope.packages.toMap.get(ReservedPackage.Prog.name).map(_.types)
    }

  private def declaredExternals[P](
      gen: ClangGen[Unit],
      scope: LocalRuntime[P]
  ) =
    gen.ExternalResolver.stdExternals.filter((_, pack, name) =>
      scope.hasBinding(pack, name)
    )

  private def checkedNativeExternals[P](
      gen: ClangGen[MixedScopeKey],
      namespace: CompilationNamespace[MixedScopeKey],
      mixed: LocalRuntime.CheckedMixed[P]
  ): Either[ClangGen.Error, gen.ExternalResolver] = {
    import PackageBindings.Scope
    val bindings = mixed.nativeProviders.toList.flatMap {
      case (owner, provider) =>
        val key = owner.scope match {
          case Scope.Member(name)      => MixedScopeKey.LooseMember(name)
          case Scope.Local(name)       => MixedScopeKey.LooseMember(name)
          case Scope.Library(identity) => MixedScopeKey.Library(identity)
          case Scope.Predef            => MixedScopeKey.Predef
        }
        provider.symbols.iterator.map { case (name, cSymbol) =>
          (
            (key, owner.packageName, name),
            gen.ExternalResolver.NativeBinding(
              provider.identity,
              provider.header,
              cSymbol
            )
          )
        }
    }
    // The toolchain manifest pairs its core with one C runtime, which
    // implements every core external under the standard header and C name,
    // as it does Predef's. A verified core source replacement compiles the
    // same source, so the runtime implements its externals too. An explicit
    // provider for one of these symbols still wins.
    val explicit = bindings.iterator.map(_._1).toSet
    def runtimeBindings(selected: MixedScopeKey => Boolean) =
      gen.ExternalResolver.stdExternals.names.iterator
        .filter { case (scope, _, _) => selected(scope) }
        .flatMap { case (scope, packageName, names) =>
          names.iterator
            .map(name => (scope, packageName, name))
            .filterNot(explicit)
            .map { external =>
              external -> gen.ExternalResolver.NativeBinding(
                mixed.runtimeSha256,
                gen.ExternalResolver.stdExtFileName(packageName),
                None
              )
            }
        }
        .toList
    val coreBindings = mixed.core.toList.flatMap { core =>
      runtimeBindings(_ == MixedScopeKey.Library(core.identity))
    }
    val replacementBindings = runtimeBindings {
      case MixedScopeKey.LooseMember(packageName) =>
        mixed.sourceOrigins.contains(packageName)
      case _ => false
    }
    val bound = SortedSet.from(replacementBindings.iterator.map {
      case ((_, packageName, _), _) => packageName
    })
    checkReplacementImports(namespace, mixed, bound) *>
      gen.ExternalResolver.nativeBindings(
        bindings ::: coreBindings ::: replacementBindings
      )
  }

  /** The runtime's C for a replacement's externals was compiled with the
    * release's own packages, so it matches their layouts only if every package
    * the replacement reaches through its imports is the release's too: Predef
    * or another verified replacement. Otherwise a listed source importing an
    * unlisted or modified package would link runtime C against layouts it was
    * not compiled for. core_sources lists only Bosatsu/Prog today, which
    * imports nothing but Predef.
    */
  private def checkReplacementImports[P](
      namespace: CompilationNamespace[MixedScopeKey],
      mixed: LocalRuntime.CheckedMixed[P],
      bound: SortedSet[PackageName]
  ): Either[ClangGen.Error, Unit] = {
    def released(key: MixedScopeKey): Boolean =
      key match {
        case MixedScopeKey.Predef              => true
        case MixedScopeKey.LooseMember(member) =>
          mixed.sourceOrigins.contains(member)
        case MixedScopeKey.LooseRoot | MixedScopeKey.Library(_) => false
      }

    // Each replacement is visited once; `seen` holds every one queued.
    @tailrec
    def loop(
        pending: List[PackageName],
        seen: SortedSet[PackageName]
    ): Either[ClangGen.Error, Unit] =
      pending match {
        case Nil                 => Right(())
        case replacement :: rest =>
          val source = MixedScopeKey.LooseMember(replacement)
          val imports = mixed.localImplementations
            .get(replacement)
            .toList
            .flatMap(_.allImportPacks)
            .filterNot(_ == replacement)
            .map(dependency =>
              dependency -> namespace.depFor(source, dependency)
            )
          imports.collectFirst {
            case (dependency, key) if !released(key) => (dependency, key)
          } match {
            case Some((dependency, key)) =>
              Left(
                ClangGen.Error.NativeBindingConflict(
                  show"the runtime implements the externals of $replacement, a core source replacement, " +
                    show"only beside the release's own sources, but it imports $dependency from " +
                    MixedScopeKey.show.show(
                      key
                    ) + ", which is not a verified core source"
                )
              )
            case None =>
              val next = SortedSet.from(imports.iterator.collect {
                case (_, MixedScopeKey.LooseMember(member)) => member
              }) -- seen
              loop(next.toList ::: rest, seen ++ next)
          }
      }

    loop(bound.toList, bound)
  }

  private def hasDeclaredExternal[P](
      scope: LocalRuntime[P],
      packageName: PackageName,
      name: Identifier.Bindable
  ): Boolean =
    scope.packages.toMap
      .get(packageName)
      .exists(_.externalDefs.contains(name)) ||
      scope.mixed.exists { mixed =>
        mixed.externals.exists { case (owner, names) =>
          owner.packageName == packageName && names.contains(name)
        }
      }

  private def renderOutput[P: Show, K](
      scope: LocalRuntime[P],
      namespace: CompilationNamespace[K],
      roots: Set[(PackageName, Identifier)],
      headers: List[(String, P)],
      out: P
  )(
      render: ClangGen[K] => Either[
        ClangGen.Error,
        (Doc, SortedMap[String, Doc])
      ]
  )(using Par.EC): Either[Throwable, Output[P]] = {
    val ns = namespace.treeShake(roots)
    val gen = new ClangGen(ns)
    for {
      rendered <- render(gen).leftMap {
        case err @ ClangGen.Error.UnknownValue(_, pack, name, _)
            if hasDeclaredExternal(scope, pack, name) =>
          CliException.Basic(
            show"missing native binding for $pack::${name.sourceCodeRepr}\n${err.display.render(80)}"
          )
        case err => CliException.Basic(err.display.render(80))
      }
      (program, stubs) = rendered
      headerDocs <- headers.traverse { case (name, path) =>
        stubs
          .get(name)
          .map(path -> _)
          .toRight(
            CliException.Basic(
              show"no declared external bindings generate header $path"
            )
          )
      }
    } yield Output.TranspileOut((out -> program) :: headerDocs)
  }

  private def renderTests[P](
      scope: LocalRuntime[P],
      selected: P,
      members: NonEmptyList[PackageName],
      headers: List[(String, P)],
      out: P,
      pathShow: Show[P]
  )(using Par.EC): Either[Throwable, Output[P]] = {
    given Show[P] = pathShow
    // Membership comes from the implementation file itself. The declaration
    // order inside each decoded package determines its private test entry.
    val discovered = members.toList.flatMap { pn =>
      Package.testEntry(scope.packages.toMap(pn)).sequence.map(pn -> _)
    }
    for {
      tests <- ClangTranspiler.discoveredTests(discovered)
      _ <- Either.cond(
        tests.nonEmpty,
        (),
        CliException.Basic(
          show"no tests found in $selected (searched ${members.toList.map(_.asString).mkString(", ")})"
        )
      )
      progTestMembers = tests.collect {
        case (member, Package.TestEntry.ProgTest(_, _, _)) => member
      }.distinct
      _ <- Either.cond(
        progTestMembers.forall(member =>
          supportsNativeProgTest(progTypesForMember(scope, member))
        ),
        (),
        CliException.Basic(
          "incompatible Bosatsu/Prog::ProgTest for the native test runner: expected a single " +
            "List[String] -> Prog[err, Test] field and the external Bosatsu/Prog::Prog type"
        )
      )
      roots = tests.iterator.map { case (pack, entry) =>
        (pack, entry.bindable: Identifier)
      }.toSet
      output <- scope.mixed match {
        case None =>
          val namespace =
            CompilationSource.packageMapSrc[Region].namespace(scope.packages)
          renderOutput(scope, namespace, roots, headers, out) { gen =>
            // Resolve standard native names only when the runtime manifest declares
            // the implementation, after tree shaking and inlining have removed dead
            // references.
            val bindings = declaredExternals(gen, scope)
            gen
              .renderTests(tests, bindings)
              .map(doc => doc -> bindings.generateExternalsStub)
          }
        case Some(mixed) =>
          import MixedCompilationSource.compilationSource
          val namespace = CompilationSource.namespace(mixed)
          renderOutput(scope, namespace, roots, headers, out) { gen =>
            checkedNativeExternals(gen, namespace, mixed).flatMap { bindings =>
              gen
                .renderTests(tests, bindings)
                .map(doc => doc -> bindings.generateExternalsStub)
            }
          }
      }
    } yield output
  }

  private def renderMainInNamespace[P: Show, K](
      scope: LocalRuntime[P],
      namespace: CompilationNamespace[K],
      members: NonEmptyList[PackageName],
      mainPackage: PackageName,
      headers: List[(String, P)],
      out: P
  )(
      render: (ClangGen[K], Identifier.Bindable, Code.Ident) => Either[
        ClangGen.Error,
        (Doc, SortedMap[String, Doc])
      ]
  )(using Par.EC): Either[Throwable, Output[P]] =
    if (!members.toList.contains(mainPackage))
      Left(
        CliException.Basic(
          show"main package $mainPackage is not a member of the selected program bundle"
        )
      )
    else {
      namespace
        .mainValues(ClangTranspiler.validMain(_).isRight)
        .get(mainPackage) match {
        case None =>
          Left(
            CliException.Basic(
              show"no valid Bosatsu/Prog::Main value found in $mainPackage"
            )
          )
        case Some((bindable, tpe)) =>
          ClangTranspiler.validMain(tpe) match {
            case Left(invalid) =>
              Left(
                CliException.Basic(
                  show"invalid main value in $mainPackage: $invalid"
                )
              )
            case Right(_)
                if !supportsNativeProgMain(
                  progTypesForMember(scope, mainPackage)
                ) =>
              Left(
                CliException.Basic(
                  "incompatible Bosatsu/Prog::Main for the native program runner: expected a single " +
                    "List[String] -> Prog[err, Int] field and the external Bosatsu/Prog::Prog type"
                )
              )
            case Right(runner) =>
              val roots = Set((mainPackage, bindable: Identifier))
              renderOutput(scope, namespace, roots, headers, out) { gen =>
                render(gen, bindable, runner)
              }
          }
      }
    }

  private def renderMain[P: Show](
      scope: LocalRuntime[P],
      members: NonEmptyList[PackageName],
      mainPackage: PackageName,
      headers: List[(String, P)],
      out: P
  )(using Par.EC): Either[Throwable, Output[P]] =
    scope.mixed match {
      case None =>
        val namespace =
          CompilationSource.packageMapSrc[Region].namespace(scope.packages)
        renderMainInNamespace(
          scope,
          namespace,
          members,
          mainPackage,
          headers,
          out
        ) { (gen, bindable, runner) =>
          val bindings = declaredExternals(gen, scope)
          gen
            .renderMain(mainPackage, bindable, runner, bindings)
            .map(doc => doc -> bindings.generateExternalsStub)
        }
      case Some(mixed) =>
        import MixedCompilationSource.compilationSource
        val namespace = CompilationSource.namespace(mixed)
        renderMainInNamespace(
          scope,
          namespace,
          members,
          mainPackage,
          headers,
          out
        ) { (gen, bindable, runner) =>
          checkedNativeExternals(gen, namespace, mixed).flatMap { bindings =>
            gen
              .renderMain(mainPackage, bindable, runner, bindings)
              .map(doc => doc -> bindings.generateExternalsStub)
          }
        }
    }

  def opts[F[_], P](platform: PlatformIO[F, P]): Opts[F[Output[P]]] = {
    import platform.{moduleIOMonad, pathArg, pathOrdering, showPath}
    val modeOpts = Opts
      .option[P](
        "test-packages",
        "implementation bundle whose package tests to run"
      )
      .map(_.asLeft[(P, PackageName)])
      .orElse(
        Opts
          .option[P](
            "main-packages",
            "implementation bundle containing the program main package"
          )
          .product(
            Opts.option[PackageName](
              "main-package",
              "package containing a Bosatsu/Prog::Main value"
            )
          )
          .map(_.asRight[P])
      )
    Opts.subcommand("emit-c", "emit C from declared compiled packages") {
      (
        Opts.option[P]("runtime-manifest", "local runtime graph JSON"),
        modeOpts,
        Opts.option[P]("out", "generated C translation unit"),
        Opts
          .options[P](
            "extern-header-out",
            "generated external declaration header (repeatable)"
          )
          .orEmpty,
        Opts
          .option[P](
            "implementation-labels",
            "JSON map from each runtime manifest bundle to the build label diagnostics print"
          )
          .orNone
      ).mapN { (file, mode, out, headerPaths, labelsFile) =>
        platform.withEC {
          val selected = mode.fold(identity, _._1)
          for {
            manifest <- LocalRuntimeManifest.read(platform, file)
            labels <- labelsFile.traverse(
              InterfaceLabels.readImplementations(
                platform,
                _,
                manifest.packages.toList
              )
            )
            labeled = LocalRuntime.labeledShow(
              showPath,
              labels.getOrElse(Map.empty[P, String])
            )
            _ <- moduleIOMonad.raiseUnless(
              manifest.packages.exists(pathOrdering.equiv(_, selected))
            )(
              mode match {
                case Left(_) =>
                  CliException.Basic(
                    show"test bundle $selected is absent from runtime manifest $file"
                  )
                case Right(_) =>
                  CliException.Basic(
                    show"program bundle $selected is absent from runtime manifest $file"
                  )
              }
            )
            outputs = out :: headerPaths
            _ <- moduleIOMonad.raiseWhen(
              SortedSet.from(outputs).size != outputs.size
            )(
              CliException.Basic(
                "emit-c requires distinct C and header output paths"
              )
            )
            headers = headerPaths.map(path =>
              OutputPathChecks.fileName(platform, path) -> path
            )
            scope <- LocalRuntime.load(
              platform,
              manifest,
              labels.getOrElse(Map.empty[P, String])
            )
            inputs = SortedSet.from(
              manifest.packages.toList ::: (file :: labelsFile.toList)
            ) ++
              scope.mixed.fold(SortedSet.empty[P](using pathOrdering))(
                _.declaredInputs
              )
            _ <- outputs
              .find(inputs)
              .traverse_(p =>
                moduleIOMonad.raiseError[Unit](
                  CliException.Basic(show"output $p is also a runtime input")
                )
              )
            _ <- OutputPathChecks.checkOutputFiles(
              platform,
              inputs.toList,
              outputs
            )
            rendered = mode match {
              case Left(selectedBundle) =>
                renderTests(
                  scope,
                  selectedBundle,
                  scope.members(selectedBundle),
                  headers,
                  out,
                  labeled
                )
              case Right((selectedBundle, main)) =>
                renderMain(
                  scope,
                  scope.members(selectedBundle),
                  main,
                  headers,
                  out
                )
            }
            result <- platform.canPromiseF
              .compute(rendered)
              .flatMap(moduleIOMonad.fromEither)
          } yield result
        }
      }
    }
  }
}
