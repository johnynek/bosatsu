package dev.bosatsu.tool_command

import cats.data.{NonEmptyList, Validated}
import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{
  ExportedName,
  Identifier,
  Json,
  PackageName,
  Par,
  PlatformIO
}
import dev.bosatsu.JsonEncodingError.BadArgument
import dev.bosatsu.library.{LibraryIdentity, libraryIdentityOrdering}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{
  CliException,
  InterfaceLabels,
  LocalRuntime,
  LocalRuntimeManifest,
  MainIdentifier,
  MixedCompilationSource,
  MixedScopeKey,
  Output
}
import scala.collection.immutable.SortedMap

private[bosatsu] object RenderJsonCommand {
  import InspectLibraryCommand.given

  private enum Mode[+A] {
    case Write()
    case Transform(input: Either[NonEmptyList[A], A])

    def inputFiles: List[A] = this match {
      case Write()          => Nil
      case Transform(input) => input.fold(_.toList, _ :: Nil)
    }
  }

  private case class JsonInput(value: Json, path: String)

  private def selectRoot[P](
      loaded: LocalRuntime.LoadedMixed[P],
      root: Either[P, LibraryIdentity],
      label: String,
      pack: PackageName,
      name: Identifier.Bindable
  ): Either[CliException.Basic, MixedScopeKey] =
    root match {
      case Left(bundle) =>
        Either.cond(
          loaded.members.get(bundle).exists(_.exists(_ == pack)),
          MixedScopeKey.LooseMember(pack),
          CliException.Basic(
            s"${pack.asString} is not in the selected bundle $label"
          )
        )
      case Right(identity) =>
        val mixed = loaded.checked
        val exported = mixed.unscopedLibraries.exists(
          libraryIdentityOrdering.equiv(identity, _)
        ) && mixed.decodedLibraries.get(identity).exists { lib =>
          lib.interfaceMap.toMap
            .get(pack)
            .exists(_.exports.exists {
              case ExportedName.Binding(binding, _) => binding == name
              case _                                => false
            })
        }
        Either.cond(
          exported,
          MixedScopeKey.Library(identity),
          CliException.Basic(
            s"${pack.asString}::${name.sourceCodeRepr} is not exported by $label"
          )
        )
    }

  def opts[F[_], P](platform: PlatformIO[F, P]): Opts[F[Output[P]]] = {
    import platform.{moduleIOMonad, pathArg, pathOrdering, showPath}
    import MainIdentifier.argument

    def readJson(path: P): F[JsonInput] =
      platform
        .readBytes(path)
        .adaptError { case err =>
          CliException.Basic(
            show"cannot read JSON input $path: ${err.getMessage}"
          )
        }
        .flatMap { bytes =>
          moduleIOMonad.fromEither(
            bytes.decodeUtf8
              .leftMap(_ =>
                CliException.Basic(show"invalid UTF-8 in JSON file $path")
              )
              .flatMap { input =>
                Json.parserFile
                  .parseAll(input)
                  .leftMap(err =>
                    CliException.Basic(
                      show"invalid JSON in $path at offset ${err.failedAtOffset}"
                    )
                  )
              }
              .map(JsonInput(_, path.show))
          )
        }

    def loadInputs(mode: Mode[P]): F[Mode[JsonInput]] = mode match {
      case Mode.Write()          => moduleIOMonad.pure(Mode.Write())
      case Mode.Transform(input) =>
        input.bitraverse(_.traverse(readJson), readJson).map(Mode.Transform(_))
    }

    val selector = Opts
      .option[P]("root-bundle", "implementation bundle owning the binding")
      .map(_.asLeft[LibraryIdentity])
      .orElse(
        Opts
          .option[LibraryIdentity](
            "root-library",
            "NAME@VERSION of the library exporting the binding"
          )
          .map(_.asRight[P])
      )

    val main = Opts
      .option[(PackageName, Option[Identifier.Bindable])](
        "main",
        "Package::binding to evaluate"
      )
      .mapValidated {
        case (pack, Some(name)) => Validated.valid((pack, name))
        case _ => Validated.invalidNel("expected --main Package::binding")
      }

    val mode = (
      Opts
        .options[P]("json-arg", "one JSON file per positional argument")
        .orNone,
      Opts
        .option[P]("traverse-input", "array or object of argument arrays")
        .orNone
    ).tupled.mapValidated {
      case (None, None)        => Validated.valid(Mode.Write())
      case (Some(args), None)  => Validated.valid(Mode.Transform(Left(args)))
      case (None, Some(batch)) => Validated.valid(Mode.Transform(Right(batch)))
      case (Some(_), Some(_))  =>
        Validated.invalidNel(
          "--json-arg and --traverse-input are mutually exclusive"
        )
    }

    Opts.subcommand(
      "render-json",
      "render JSON from declared compiled Bosatsu implementations"
    ) {
      (
        Opts.option[P]("manifest", "declared implementation graph"),
        Opts
          .option[P]("implementation-labels", "bundle label attribution JSON")
          .orNone,
        selector,
        Opts
          .option[String](
            "root-label",
            "label of the selected group or library"
          )
          .orNone,
        main,
        mode,
        Opts.option[P]("out", "declared JSON output")
      ).mapN { (file, labelsFile, root, rootLabel, entry, pathMode, out) =>
        platform.withEC {
          val (pack, name) = entry
          val label = rootLabel.getOrElse(
            root.fold(
              showPath.show,
              { case (name, version) =>
                s"${name.name}@${version.render}"
              }
            )
          )
          for {
            manifest <- LocalRuntimeManifest.readForEvaluation(platform, file)
            labels <- labelsFile
              .traverse(
                InterfaceLabels
                  .readImplementations(platform, _, manifest.packages)
              )
              .map(_.getOrElse(SortedMap.empty[P, String]))
            loaded <- LocalRuntime.loadMixed(platform, manifest, labels)
            inputs =
              (file :: labelsFile.toList) ::: pathMode.inputFiles ::: loaded.checked.declaredInputs.toList
            _ <- OutputPathChecks.checkOutputFiles(platform, inputs, out :: Nil)
            selected <- moduleIOMonad.fromEither(
              selectRoot(loaded, root, label, pack, name)
            )
            inputMode <- loadInputs(pathMode)
            localLabels = loaded.members.iterator.flatMap {
              case (bundle, names) =>
                val bundleLabel = labels.getOrElse(bundle, bundle.show)
                names.iterator.map(_ -> bundleLabel)
            }.toMap
            result <- platform.canPromiseF
              .compute(
                render(
                  loaded.checked,
                  selected,
                  pack,
                  name,
                  label,
                  localLabels,
                  inputMode
                )
              )
              .flatMap(moduleIOMonad.fromEither)
          } yield Output.JsonOutput(result, Some(out))
        }
      }
    }
  }

  private def render[P](
      mixed: LocalRuntime.CheckedMixed[P],
      scope: MixedScopeKey,
      pack: PackageName,
      name: Identifier.Bindable,
      label: String,
      localLabels: Map[PackageName, String],
      mode: Mode[JsonInput]
  )(using Par.EC): Either[CliException.Basic, Json] = {
    val entry = s"$label (${pack.asString}::${name.sourceCodeRepr})"
    def error(message: String) = CliException.Basic(s"$entry: $message")
    def display(key: MixedScopeKey): String = key match {
      case MixedScopeKey.LooseMember(pn)                 => localLabels(pn)
      case _ if MixedScopeKey.ordering.equiv(key, scope) => label
      case _ => MixedScopeKey.show.show(key)
    }

    def unsupported(path: NonEmptyList[Type]): CliException.Basic = {
      val types =
        path.toList.map(Type.fullyResolvedDocument.document(_).render(80))
      error(s"cannot convert type to JSON: ${types.mkString(" -> ")}")
    }

    for {
      evaluation <- MixedCompilationSource
        .jsonValue(mixed, scope, pack, name, display)
        .leftMap(err => error(err.messageFor("tool render-json", "tool show")))
      (value, tpe, codec) = evaluation
      result <- mode match {
        case Mode.Write() =>
          codec
            .toJson(tpe)
            .leftMap(err => unsupported(err.path))
            .flatMap(encode =>
              encode(value.value).leftMap(err => error(show"$err"))
            )
        case Mode.Transform(input) =>
          val positional = input.left.toOption.map(_.toList.toVector)
          def argumentLocation(index: Int): String = {
            val position = s"argument ${index + 1}"
            // The codec checks arity before decoding any argument.
            positional.fold(position)(args =>
              s"$position (${args(index).path})"
            )
          }
          codec
            .valueFnToJsonFn(
              tpe,
              (index, err) => BadArgument(argumentLocation(index), err)
            )
            .leftMap(err => unsupported(err.path))
            .flatMap { case (arity, prepare) =>
              prepare(value.value).leftMap(err => error(show"$err")).flatMap {
                call =>
                  def applyArgs(input: Json, location: String)
                      : Either[CliException.Basic, Json] = input match {
                    case arr: Json.JArray if arr.toVector.size == arity =>
                      call(arr).leftMap(err => error(show"$location: $err"))
                    case _ =>
                      Left(
                        error(
                          s"$location: expected a JSON argument array of size $arity"
                        )
                      )
                  }
                  input match {
                    case Left(args) =>
                      applyArgs(
                        Json.JArray(args.toList.iterator.map(_.value).toVector),
                        "positional arguments"
                      )
                    case Right(JsonInput(Json.JArray(rows), path)) =>
                      rows.zipWithIndex
                        .traverse { case (row, idx) =>
                          applyArgs(row, s"$path, batch index $idx")
                        }
                        .map(Json.JArray(_))
                    case Right(JsonInput(obj: Json.JObject, path)) =>
                      obj.keys
                        .traverse { key =>
                          applyArgs(obj.toMap(key), s"$path, batch key $key")
                            .map(key -> _)
                        }
                        .map(Json.JObject(_))
                    case Right(JsonInput(_, path)) =>
                      Left(
                        error(
                          s"$path: expected an array or object of JSON argument arrays"
                        )
                      )
                  }
              }
            }
      }
    } yield result
  }
}
