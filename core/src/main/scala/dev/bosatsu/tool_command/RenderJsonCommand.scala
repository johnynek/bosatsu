package dev.bosatsu.tool_command

import cats.syntax.all._
import com.monovore.decline.Opts
import dev.bosatsu.{ExportedName, Identifier, Json, PackageName, Par, PlatformIO}
import dev.bosatsu.JsonEncodingError.BadArgument
import dev.bosatsu.library.LibraryIdentity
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

private[bosatsu] object RenderJsonCommand {
  import InspectLibraryCommand.given

  private def selectRoot[P](
      loaded: LocalRuntime[P],
      mixed: LocalRuntime.CheckedMixed[P],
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
          CliException.Basic(s"${pack.asString} is not in the selected bundle $label")
        )
      case Right(identity) =>
        val exported = mixed.unscopedLibraries.contains(identity) &&
          mixed.decodedLibraries.get(identity).exists { lib =>
            lib.interfaces.exists { iface =>
              iface.name == pack && iface.exports.exists {
                case ExportedName.Binding(binding, _) => binding == name
                case _ => false
              }
            }
          }
        Either.cond(
          exported,
          MixedScopeKey.Library(identity),
          CliException.Basic(s"${pack.asString}::${name.sourceCodeRepr} is not exported by $label")
        )
    }

  def opts[F[_], P](platform: PlatformIO[F, P]): Opts[F[Output[P]]] = {
    import platform.{moduleIOMonad, pathArg, showPath}
    import MainIdentifier.argument

    def readJson(path: P): F[Json] =
      platform.readBytes(path).flatMap { bytes =>
        moduleIOMonad.fromEither(
          bytes.decodeUtf8.leftMap(_ => CliException.Basic(show"invalid UTF-8 in JSON file $path"))
            .flatMap { input =>
              Json.parserFile.parseAll(input).leftMap(err =>
                CliException.Basic(show"invalid JSON in $path at offset ${err.failedAtOffset}")
              )
            }
        )
      }

    val selector = Opts.option[P]("root-bundle", "implementation bundle owning the binding")
      .map(_.asLeft[LibraryIdentity])
      .orElse(
        Opts.option[LibraryIdentity]("root-library", "NAME@VERSION of the library exporting the binding")
          .map(_.asRight[P])
      )

    Opts.subcommand("render-json", "render JSON from declared compiled Bosatsu implementations") {
      (
        Opts.option[P]("manifest", "declared implementation graph"),
        Opts.option[P]("implementation-labels", "bundle label attribution JSON").orNone,
        selector,
        Opts.option[String]("root-label", "label of the selected group or library").orNone,
        Opts.option[(PackageName, Option[Identifier.Bindable])]("main", "Package::binding to evaluate"),
        Opts.options[P]("json-arg", "one JSON file per positional argument").orEmpty,
        Opts.option[P]("traverse-input", "array or object of argument arrays").orNone,
        Opts.option[P]("out", "declared JSON output")
      ).mapN { (file, labelsFile, root, rootLabel, entry, argFiles, batchFile, out) =>
        platform.withEC {
          val (pack, maybeName) = entry
          val label = rootLabel.getOrElse(root.fold(showPath.show, {
            case (name, version) => s"${name.name}@${version.render}"
          }))
          for {
            name <- moduleIOMonad.fromOption(maybeName, CliException.Basic("expected --main Package::binding"))
            _ <- moduleIOMonad.raiseWhen(argFiles.nonEmpty && batchFile.nonEmpty)(
              CliException.Basic("--json-arg and --traverse-input are mutually exclusive")
            )
            manifest <- LocalRuntimeManifest.read(platform, file, forEvaluation = true)
            labels <- labelsFile.traverse(
              InterfaceLabels.readImplementations(platform, _, manifest.packages)
            ).map(_.getOrElse(Map.empty[P, String]))
            loaded <- LocalRuntime.load(platform, manifest, labels)
            mixed <- moduleIOMonad.fromOption(loaded.mixed, CliException.Basic("expected a mixed implementation graph"))
            inputs = (file :: labelsFile.toList) ::: argFiles ::: batchFile.toList ::: mixed.declaredInputs.toList
            _ <- OutputPathChecks.checkOutputFiles(platform, inputs, out :: Nil)
            selected <- moduleIOMonad.fromEither(selectRoot(loaded, mixed, root, label, pack, name))
            args <- argFiles.traverse(readJson)
            batch <- batchFile.traverse(readJson)
            result <- platform.canPromiseF.compute(
              render(mixed, selected, pack, name, label, loaded.members.iterator.flatMap {
                case (bundle, names) =>
                  names.iterator.map(pn => pn -> labels.getOrElse(bundle, showPath.show(bundle)))
              }.toMap, args, argFiles.map(showPath.show), batch.zip(batchFile.map(showPath.show)))
            ).flatMap(moduleIOMonad.fromEither)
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
      rootLabel: String,
      localLabels: Map[PackageName, String],
      args: List[Json],
      argLabels: List[String],
      batch: Option[(Json, String)]
  )(using Par.EC): Either[CliException.Basic, Json] = {
    val entry = s"$rootLabel (${pack.asString}::${name.sourceCodeRepr})"
    def error(message: String) = CliException.Basic(s"$entry: $message")
    def display(key: MixedScopeKey): String = key match {
      case MixedScopeKey.LooseMember(pn) => localLabels(pn)
      case _ if key == scope => rootLabel
      case _ => MixedScopeKey.show.show(key)
    }

    def argumentLocation(index: Int): String = {
      val position = s"argument ${index + 1}"
      argLabels.lift(index).fold(position)(path => s"$position ($path)")
    }
    def unsupported(path: cats.data.NonEmptyList[Type]): CliException.Basic = {
      val types = path.toList.map(Type.fullyResolvedDocument.document(_).render(80))
      error(s"cannot convert type to JSON: ${types.mkString(" -> ")}")
    }

    for {
      evaluation <- MixedCompilationSource.jsonValue(mixed, scope, pack, name, display)
        .leftMap(err => error(err.message))
      (value, tpe, codec) = evaluation
      result <- if (args.isEmpty && batch.isEmpty)
        codec.toJson(tpe).leftMap(err => unsupported(err.path))
          .flatMap(encode => encode(value.value).leftMap(err => error(show"$err")))
      else codec.valueFnToJsonFn(tpe, (index, err) => BadArgument(argumentLocation(index), err))
        .leftMap(err => unsupported(err.path))
        .flatMap { case (arity, prepare) =>
          prepare(value.value).leftMap(err => error(show"$err")).flatMap { call =>
            def applyArgs(input: Json, location: String): Either[CliException.Basic, Json] = input match {
              case arr: Json.JArray if arr.toVector.size == arity =>
                call(arr).leftMap(err => error(show"$location: $err"))
              case _ =>
                Left(error(s"$location: expected a JSON argument array of size $arity"))
            }
            batch match {
              case None =>
                applyArgs(Json.JArray(args.toVector), "positional arguments")
              case Some((Json.JArray(rows), path)) =>
                rows.zipWithIndex.traverse { case (row, idx) =>
                  applyArgs(row, s"$path, batch index $idx")
                }.map(Json.JArray(_))
              case Some((obj: Json.JObject, path)) =>
                obj.keys.traverse { key =>
                  applyArgs(obj.toMap(key), s"$path, batch key $key").map(key -> _)
                }.map(Json.JObject(_))
              case Some((_, path)) =>
                Left(error(s"$path: expected an array or object of JSON argument arrays"))
            }
          }
        }
    } yield result
  }
}
