package dev.bosatsu.tool_command

import cats.Traverse
import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{Json, JsonEncodingError, LocationMap, PlatformIO, rankn}
import dev.bosatsu.tool.{CliException, CommonOpts, ExitCode, Output}
import org.typelevel.paiges.Doc

object JsonCommand {
  def opts[F[_], Path](
      platformIO: PlatformIO[F, Path],
      commonOpts: CommonOpts[F, Path]
  ): Opts[F[Output[Path]]] = {
    import platformIO.moduleIOMonad
    import LocationMap.Colorize

    enum JsonInput {
      case FromString(asString: String)
      case FromPath(path: Path)

      def read: F[String] =
        this match {
          case JsonInput.FromString(asString) => moduleIOMonad.pure(asString)
          case JsonInput.FromPath(path)       => platformIO.readUtf8(path)
        }
    }

    enum JsonMode derives CanEqual {
      case Write
      case Apply(in: JsonInput)
      case Traverse(in: JsonInput)
    }

    def ioJson(io: F[String]): F[Json] =
      io.flatMap { jsonString =>
        Json.parserFile.parseAll(jsonString) match {
          case Right(j)  => moduleIOMonad.pure(j)
          case Left(err) =>
            val idx = err.failedAtOffset
            val errMsg0 = jsonString.substring(idx + 1)
            val errMsg =
              if (errMsg0.length > 20)
                errMsg0.take(20) + show"... (and ${errMsg0.length - 20} more)"
              else errMsg0

            moduleIOMonad.raiseError(
              CliException.Basic(
                show"could not parse a JSON record at ${idx + 1}: $errMsg"
              )
            )
        }
      }

    def outputFor(
        json: Json,
        yamlOut: Boolean,
        outputOpt: Option[Path]
    ): Output[Path] =
      if (yamlOut) Output.Basic(Json.toYamlDoc(json), outputOpt)
      else Output.JsonOutput(json, outputOpt)

    def toJsonOpt(modeOpt: Opts[JsonMode]): Opts[F[Output[Path]]] =
      (
        commonOpts.sourcePathOpts,
        commonOpts.includePathOpts,
        commonOpts.packageResolverOpts,
        commonOpts.publicDependencyOpts,
        commonOpts.privateDependencyOpts,
        commonOpts.compileCacheDirOpt,
        modeOpt,
        Opts
          .flag(
            "yaml",
            help =
              "emit YAML output; --json_input and --json_string remain JSON-only"
          )
          .orFalse,
        commonOpts.mainIdentifierOpt,
        commonOpts.outputPathOpt.orNone,
        Colorize.optsConsoleDefault
      ).mapN {
        (
            srcs,
            includes,
            packageResolver,
            publicDependencies,
            privateDependencies,
            compileCacheDirOpt,
            mode,
            yamlOut,
            mainPackage,
            outputOpt,
            errColor
        ) =>
          platformIO.withEC {
            EvalCommand
              .runEval(
                platformIO,
                srcs,
                includes,
                packageResolver,
                publicDependencies,
                privateDependencies,
                compileCacheDirOpt,
                "json",
                mainPackage,
                errColor
              )
              .flatMap { case (ev, res) =>
                val valueToJson = ev.valueToJson

                def unsupported[A](
                    j: JsonEncodingError.UnsupportedType
                ): F[A] = {
                  def typeDoc(t: rankn.Type) =
                    rankn.Type.fullyResolvedDocument.document(t)

                  val path = j.path.init
                  val badType = j.path.last
                  val pathMsg = path match {
                    case Nil  => Doc.empty
                    case nonE =>
                      val sep =
                        Doc.lineOrSpace + Doc.text("contains") + Doc.lineOrSpace
                      val pd =
                        (Doc.intercalate(
                          sep,
                          nonE.map(typeDoc(_))
                        ) + sep + typeDoc(
                          badType
                        )).nested(4)
                      pd + Doc.hardLine + Doc.hardLine + Doc.text("but") +
                        Doc.hardLine +
                        Doc.hardLine
                  }
                  val msg =
                    pathMsg + Doc.text("the type") + Doc.space + typeDoc(
                      badType
                    ) + Doc.space + Doc.text("isn't supported")
                  val tpeStr = msg.render(80)
                  // Only write checks the output type alone. Apply and
                  // traverse also check the JSON input types, even with --yaml.
                  val format = mode match {
                    case JsonMode.Write if yamlOut => "YAML"
                    case _                         => "Json"
                  }

                  moduleIOMonad.raiseError(
                    CliException.Basic(
                      show"cannot convert type to $format: $tpeStr",
                      ExitCode.Error
                    )
                  )
                }

                def process[G[_]: Traverse](
                    io: F[String],
                    extract: Json => F[G[Json]],
                    inject: G[Json] => Json
                ): F[Output[Path]] =
                  valueToJson.valueFnToJsonFn(res.tpe) match {
                    case Left(unsup)           => unsupported(unsup)
                    case Right((arity, fnGen)) =>
                      fnGen(res.value.value) match {
                        case Right(fn) =>
                          ioJson(io)
                            .flatMap(extract)
                            .flatMap {
                              _.traverse {
                                case ary @ Json.JArray(items)
                                    if items.length == arity =>
                                  fn(ary) match {
                                    case Left(dataError) =>
                                      moduleIOMonad.raiseError[Json](
                                        CliException.Basic(
                                          show"invalid input json: $dataError"
                                        )
                                      )
                                    case Right(json) =>
                                      moduleIOMonad.pure(json)
                                  }
                                case otherJson =>
                                  moduleIOMonad.raiseError[Json](
                                    CliException.Basic(
                                      show"required a json array of size $arity, found:\n\n${otherJson.render}"
                                    )
                                  )
                              }
                            }
                            .map { fjson =>
                              outputFor(inject(fjson), yamlOut, outputOpt)
                            }
                        // $COVERAGE-OFF$ defensive fallback for ill-typed runtime values
                        case Left(valueError) =>
                          moduleIOMonad.raiseError(
                            CliException.Basic(
                              show"unexpected value error: $valueError"
                            )
                          )
                        // $COVERAGE-ON$
                      }
                  }

                mode match {
                  case JsonMode.Write =>
                    valueToJson.toJson(res.tpe) match {
                      case Left(unsup) => unsupported(unsup)
                      case Right(fn)   =>
                        fn(res.value.value) match {
                          // $COVERAGE-OFF$ defensive fallback for ill-typed runtime values
                          case Left(valueError) =>
                            moduleIOMonad.raiseError(
                              CliException.Basic(
                                show"unexpected value error: $valueError"
                              )
                            )
                          // $COVERAGE-ON$
                          case Right(j) =>
                            moduleIOMonad.pure(outputFor(j, yamlOut, outputOpt))
                        }
                    }

                  case JsonMode.Apply(in) =>
                    process[cats.Id](
                      in.read,
                      json => moduleIOMonad.pure(json),
                      json => json
                    )
                  case JsonMode.Traverse(in) =>
                    valueToJson.valueFnToJsonFn(res.tpe) match {
                      case Left(unsup)           => unsupported(unsup)
                      case Right((arity, fnGen)) =>
                        fnGen(res.value.value) match {
                          case Right(fn) =>
                            def applyFnToArgArray(otherJson: Json): F[Json] =
                              otherJson match {
                                case ary @ Json.JArray(items)
                                    if items.length == arity =>
                                  fn(ary) match {
                                    case Left(dataError) =>
                                      moduleIOMonad.raiseError(
                                        CliException.Basic(
                                          show"invalid input json: $dataError"
                                        )
                                      )
                                    case Right(json) =>
                                      moduleIOMonad.pure(json)
                                  }
                                case invalid =>
                                  moduleIOMonad.raiseError(
                                    CliException.Basic(
                                      show"required a json array of size $arity, found:\n\n${invalid.render}"
                                    )
                                  )
                              }

                            ioJson(in.read).flatMap {
                              case Json.JArray(items) =>
                                items
                                  .traverse(applyFnToArgArray)
                                  .map { out =>
                                    outputFor(
                                      Json.JArray(out),
                                      yamlOut,
                                      outputOpt
                                    )
                                  }
                              case obj @ Json.JObject(_) =>
                                obj.keys
                                  .traverse { key =>
                                    applyFnToArgArray(obj.toMap(key)).map(
                                      key -> _
                                    )
                                  }
                                  .map { out =>
                                    outputFor(
                                      Json.JObject(out),
                                      yamlOut,
                                      outputOpt
                                    )
                                  }
                              case other =>
                                moduleIOMonad.raiseError(
                                  CliException.Basic(
                                    show"require an array of argument arrays or an object of argument arrays for traverse, found: ${other.getClass.getName}"
                                  )
                                )
                            }
                          // $COVERAGE-OFF$ defensive fallback for ill-typed runtime values
                          case Left(valueError) =>
                            moduleIOMonad.raiseError(
                              CliException.Basic(
                                show"unexpected value error: $valueError"
                              )
                            )
                          // $COVERAGE-ON$
                        }
                    }
                }
              }
          }
      }

    import platformIO.pathArg

    val input: Opts[JsonInput] =
      Opts
        .option[Path](
          "json_input",
          help =
            "json input path (JSON only; --yaml changes output format only)"
        )
        .map(JsonInput.FromPath(_))
        .orElse(
          Opts
            .option[String](
              "json_string",
              help =
                "json string argument (JSON only; --yaml changes output format only)"
            )
            .map(JsonInput.FromString(_))
        )

    val applyInput = input.map(JsonMode.Apply(_))
    val traverseInput = input.map(JsonMode.Traverse(_))

    val subcommands = Opts
      .subcommand("write", "write a bosatsu expression into json")(
        toJsonOpt(Opts(JsonMode.Write))
      )
      .orElse(
        Opts.subcommand(
          "apply",
          "apply a bosatsu function to a json array argument list"
        )(toJsonOpt(applyInput))
      )
      .orElse(
        Opts.subcommand(
          "traverse",
          "apply a bosatsu function to each element of an array or each value in an object"
        )(toJsonOpt(traverseInput))
      )

    Opts.subcommand("json", "json writing and transformation tools")(
      subcommands
    )
  }
}
