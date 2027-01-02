package dev.bosatsu.tool

import dev.bosatsu.codegen.CompilationNamespace
import dev.bosatsu.matchless.{Expr, FromTypedExpr, MatchlessEdn, Name, Pass, PassOptions}
import dev.bosatsu.rankn.Type
import cats.data.{Validated, ValidatedNec, ValidatedNel}
import cats.syntax.all._
import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.{CompileOptions, ExportedName, Package, PackageMap, Par}

object ShowSupport {
  enum Mode derives CanEqual {
    case Summary
    case Ir(ir: Output.ShowIr)
  }

  final case class Request(
      selection: ShowSelection.Request,
      mode: Mode,
      compileOptions: CompileOptions,
      matchlessPassOptions: PassOptions,
      packageNamesOnly: Boolean,
      validateTypedExpr: Boolean
  ) {
    def typedPasses: List[CompileOptions.TypedPass] =
      compileOptions.enabledTypedPasses

    def output[P](
        packs: List[Package.Typed[Any]],
        interfaces: List[Package.Interface],
        json: Boolean,
        path: Option[P]
    )(
        matchless: => Either[Package.UnknownExternals, Output.ShowValue.Matchless]
    ): Either[CliException.Basic, Output[P]] =
      mode match {
        case Mode.Summary => ShowSummary.output(packs, interfaces, json, path)
        case Mode.Ir(ir) =>
          val shown = ir match {
            case Output.ShowIr.TypedExpr => Right(typedShowValue(packs, interfaces, this))
            case Output.ShowIr.Matchless => matchless
          }
          shown.bimap(
            unknown => CliException.Basic(unknown.message, ExitCode.Error),
            value =>
              if (json) Output.JsonOutput(ShowEdn.showJson(value), path)
              else Output.ShowOutput(value, path)
          )
      }
  }

  private def invalidChoice(
      kind: String,
      value: String,
      valid: List[String]
  ): String =
    s"invalid $kind: $value. Expected one of: ${valid.mkString(", ")}"

  private def argumentFor[A](
      metavar: String,
      kind: String,
      valid: List[String]
  )(
      fromCliName: String => Option[A]
  ): Argument[A] =
    new Argument[A] {
      def defaultMetavar: String = metavar

      def read(
          string: String
      ): ValidatedNel[String, A] =
        fromCliName(string).toValidNel(invalidChoice(kind, string, valid))
    }

  implicit val showIrArgument: Argument[Output.ShowIr] =
    argumentFor(
      "ir",
      "IR",
      Output.ShowIr.values.toList.map(_.cliName)
    )(Output.ShowIr.fromCliName)

  val modeOpt: Opts[Mode] =
    Opts.flag("summary", "list exported values and the selected test and main")
      .as(Mode.Summary)
      .orElse(
        Opts.option[Output.ShowIr]("ir", "which IR to render: typedexpr or matchless")
          .map(Mode.Ir(_))
      )
      .withDefault(Mode.Ir(Output.ShowIr.TypedExpr))

  implicit val typedPassArgument: Argument[CompileOptions.TypedPass] =
    argumentFor(
      "typed-pass",
      "typed pass",
      CompileOptions.TypedPass.ordered.map(_.cliName)
    )(CompileOptions.TypedPass.fromCliName)

  implicit val matchlessPassArgument: Argument[Pass] =
    argumentFor(
      "matchless-pass",
      "matchless pass",
      Pass.ordered.map(_.cliName)
    )(Pass.fromCliName)

  def request(
      selection: ShowSelection.Request,
      mode: Mode,
      noOpt: Boolean,
      disabledTypedPasses: Set[CompileOptions.TypedPass],
      disabledMatchlessPasses: Set[Pass],
      packageNamesOnly: Boolean,
      validateTypedExpr: Boolean
  ): ValidatedNec[String, Request] = {
    val noOptValidation =
      Validated.condNec(
        !(noOpt && disabledTypedPasses.nonEmpty),
        (),
        "cannot combine --no-opt with --disable-typed-pass"
      )
    val matchlessValidation =
      Validated.condNec(
        (mode == Mode.Ir(Output.ShowIr.Matchless)) || disabledMatchlessPasses.isEmpty,
        (),
        "--disable-matchless-pass requires --ir matchless"
      )
    val validateTypedExprValidation =
      Validated.condNec(
        (mode != Mode.Ir(Output.ShowIr.Matchless)) || !validateTypedExpr,
        (),
        "--validate-typedexpr requires --ir typedexpr"
      )
    val summaryValidation =
      Validated.condNec(
        mode != Mode.Summary ||
          (selection.types.isEmpty && selection.values.isEmpty &&
            !selection.externalsOnly && !packageNamesOnly),
        (),
        "--summary cannot be combined with --type, --value, --externals or --package-names"
      )

    (
      noOptValidation,
      matchlessValidation,
      validateTypedExprValidation,
      summaryValidation
    ).mapN { (_, _, _, _) =>
      val compileOptions =
        if (noOpt) CompileOptions.NoOptimize
        else
          CompileOptions.fromDisabledTypedPasses(
            disabledTypedPasses,
            CompileOptions.Mode.Emit
          )
      val matchlessPassOptions =
        PassOptions(Pass.defaultSet -- disabledMatchlessPasses)

      Request(
        selection = selection,
        mode = mode,
        compileOptions = compileOptions,
        matchlessPassOptions = matchlessPassOptions,
        packageNamesOnly = packageNamesOnly,
        validateTypedExpr = validateTypedExpr
      )
    }
  }

  def typedShowValue(
      packs: List[Package.Typed[Any]],
      ifaces: List[Package.Interface],
      request: Request
  ): Output.ShowValue.Typed =
    Output.ShowValue.Typed(
      packages = packs,
      interfaces = ifaces,
      typedPasses = request.typedPasses,
      packageNamesOnly = request.packageNamesOnly
    )

  // Both show and bundle print definitions in source order, even when a
  // selection or the lowering pass supplied them in a different order.
  def matchlessPackage[A: MatchlessEdn.Origin: cats.Eq, T](
      pack: Package.Typed[T],
      defs: List[(Name, Expr[A])],
      keep: Name => Boolean
  ): Either[Package.UnknownExternals, Output.ShowValue.MatchlessPackage[A]] =
    pack.typedExternals.map { externals =>
      val byName = defs.toMap
      Output.ShowValue.MatchlessPackage(
        name = pack.name,
        imports = pack.imports,
        exportedValues = pack.exports.collect {
          case ExportedName.Binding(name, _)     => name
          case ExportedName.Constructor(name, _) => name
        },
        externals = externals.flatMap { case (n, tpe) =>
          val name = Name.fromBindable(n)
          Option.when(keep(name))(name -> Type.Fun.arity(tpe))
        },
        defs = pack.lets.flatMap { case (n, _, _) =>
          val name = Name.fromBindable(n)
          if (keep(name)) byName.get(name).map(name -> _) else None
        }
      )
    }

  def matchlessForShow[K: MatchlessEdn.Origin: cats.Eq](
      packs: List[Package.Typed[Any]],
      request: Request,
      namespace: => CompilationNamespace[K]
  )(implicit ec: Par.EC): Either[Package.UnknownExternals, Output.ShowValue.Matchless] = {
    val localPassOptions = request.matchlessPassOptions.localPassOptions
    if (request.packageNamesOnly || packs.forall(_.lets.isEmpty))
      matchlessShowValue[K](packs, request, _ => Nil)
    else if (request.matchlessPassOptions.enableGlobalInlining) {
      // Lower the same packages as the bundle before selecting definitions.
      // Dropping earlier lets can renumber locals in a later or inlined body.
      val ns = namespace
      val compiled = ns.compiledWithMatchlessOptions(
        localPassOptions,
        enableGlobalInlining = true
      )
      matchlessShowValue(packs, request, pack => {
        val scope = ns.depFor(ns.rootKey, pack.name)
        compiled.get(scope).flatMap(_.get(pack.name)).getOrElse(Nil)
      })
    } else {
      val compiled = FromTypedExpr.compile(
        (),
        PackageMap.fromIterable(packs),
        localPassOptions
      )
      matchlessShowValue(packs, request, pack =>
        compiled.getOrElse(pack.name, Nil)
      )
    }
  }

  def matchlessShowValue[A: MatchlessEdn.Origin: cats.Eq](
      packs: List[Package.Typed[Any]],
      request: Request,
      defsFor: Package.Typed[Any] => List[(Name, Expr[A])]
  ): Either[Package.UnknownExternals, Output.ShowValue.Matchless] =
    packs.traverse(pack => matchlessPackage(pack, defsFor(pack), _ => true)).map { packages =>
      Output.ShowValue.Matchless(
        packages = packages,
        typedPasses = request.typedPasses,
        matchlessPasses = request.matchlessPassOptions.enabledPasses,
        packageNamesOnly = request.packageNamesOnly
      )
    }
}
