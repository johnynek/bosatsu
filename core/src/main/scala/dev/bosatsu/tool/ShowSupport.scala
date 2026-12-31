package dev.bosatsu.tool

import dev.bosatsu.matchless.{Expr, MatchlessEdn, Pass, PassOptions}
import cats.data.{Validated, ValidatedNec, ValidatedNel}
import cats.syntax.all._
import com.monovore.decline.{Argument, Opts}
import dev.bosatsu.{CompileOptions, ExportedName, Identifier, Package}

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
        matchless: => Output.ShowValue.Matchless
    ): Either[CliException.Basic, Output[P]] =
      mode match {
        case Mode.Summary => ShowSummary.output(packs, interfaces, json, path)
        case Mode.Ir(ir)  =>
          val value = ir match {
            case Output.ShowIr.TypedExpr =>
              typedShowValue(packs, interfaces, this)
            case Output.ShowIr.Matchless => matchless
          }
          Right(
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
    Opts
      .flag("summary", "list exported values and the selected test and main")
      .as(Mode.Summary)
      .orElse(
        Opts
          .option[Output.ShowIr](
            "ir",
            "which IR to render: typedexpr or matchless"
          )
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
        (mode == Mode.Ir(
          Output.ShowIr.Matchless
        )) || disabledMatchlessPasses.isEmpty,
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

  def matchlessRoots(
      packs: List[Package.Typed[Any]]
  ): Set[(dev.bosatsu.PackageName, Identifier)] =
    packs.iterator
      .flatMap(pack =>
        pack.lets.iterator.map { case (name, _, _) =>
          (pack.name, name: Identifier)
        }
      )
      .toSet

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

  def matchlessShowValue[A: MatchlessEdn.Origin: cats.Eq](
      packs: List[Package.Typed[Any]],
      request: Request,
      defsFor: Package.Typed[Any] => List[(Identifier.Bindable, Expr[A])]
  ): Output.ShowValue.Matchless =
    Output.ShowValue.Matchless(
      packages = packs.map { pack =>
        val exportedValues =
          pack.exports.collect {
            case ExportedName.Binding(name, _)     => name
            case ExportedName.Constructor(name, _) => name
          }

        Output.ShowValue.MatchlessPackage(
          name = pack.name,
          imports = pack.imports,
          exportedValues = exportedValues,
          externals = pack.externalDefs,
          defs = defsFor(pack)
        )
      },
      typedPasses = request.typedPasses,
      matchlessPasses = request.matchlessPassOptions.enabledPasses,
      packageNamesOnly = request.packageNamesOnly
    )
}
