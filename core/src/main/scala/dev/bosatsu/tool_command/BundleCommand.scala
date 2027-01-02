package dev.bosatsu.tool_command

import cats.Eval
import cats.syntax.all.*
import com.monovore.decline.Opts
import dev.bosatsu.{EntryPoints, Json, PackageName, PlatformIO, Predef}
import dev.bosatsu.LocationMap.Colorize
import dev.bosatsu.codegen.MatchlessTranspiler
import dev.bosatsu.matchless.Bundle
import dev.bosatsu.matchless.Bundle.{Address, Entry, Selector}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{BundleFile, CliException, CommonOpts, ExitCode, MainIdentifier, Output, ShowEdn, ShowSelection}
import org.typelevel.paiges.Doc
import scala.util.control.NonFatal

private[bosatsu] object BundleCommand {
  private type Action = Bundle => Either[String, Output[Nothing]]

  def opts[F[_], P](
      platform: PlatformIO[F, P],
      common: CommonOpts[F, P],
      passthrough: List[String]
  ): Opts[F[Output[P]]] = {
    import MainIdentifier.argument
    import ShowSelection.valueArgument
    import platform.{moduleIOMonad, pathArg, showPath}

    def command(name: String, help: String, action: Opts[Action]): Opts[F[Output[P]]] =
      Opts.subcommand(name, help) {
        val input = Opts.option[P]("input", "Matchless bundle to read")
        (input, BundleFile.fileType, action).mapN { (path, format, execute) =>
          platform.readBytes(path).adaptError { case err =>
            val detail = Option(err.getMessage).filterNot(_ == path.show).fold("")(msg => s": $msg")
            CliException.Basic(show"cannot read bundle $path$detail", ExitCode.Error)
          }.flatMap { bytes =>
            val result = for {
              text <- bytes.decodeUtf8.leftMap(_ => "invalid UTF-8 in bundle")
              bundle <- BundleFile.read(BundleFile.encoding(platform, path, format), text)
              output <- execute(bundle)
            } yield output
            moduleIOMonad.fromEither(result.leftMap(msg => CliException.Basic(show"$path: $msg", ExitCode.Error)))
          }
        }
      }

    val build = Opts.subcommand("build", "compile explicit sources into a Matchless bundle") {
      val target = MatchlessTranspiler.arguments(platform).map(moduleIOMonad.pure(_))
      TranspileCommand.fromSources(platform, common, "bundle build", target)(_.entries, _.output :: Nil) {
        (args, packs, inputs) => MatchlessTranspiler.renderFiles(packs, inputs.map(_._2), args)
      }
    }

    val listOpts = Opts.flag("output-json", "print the entry list as JSON").orFalse.map { json =>
      (bundle: Bundle) => Right(list(bundle, json))
    }
    val runOpts = (
      Opts.option[Selector]("main", "package or package::name (optional for a single main)").orNone,
      Opts.arguments[String]("arg").orEmpty
    ).mapN { (selector, args) =>
      (bundle: Bundle) => bundle.progMain(Predef.evalExternals, selector).map { case (address, main) =>
        val result = Output.runMain(main, args ::: passthrough)
        Output.RunMainResult(evaluate(address, result.run))
      }
    }
    val selectors = Opts.options[ShowSelection.ValueSelector]("value", "test value to run (package::name)")
      .map(_.map { case (pack, name) => pack -> Option(name) })
      .orElse(Opts.options[PackageName]("test_package", "package for which to run tests")
        .map(_.map(_ -> None)))
      .orEmpty
    val testOpts = (
      selectors,
      Colorize.optsConsoleDefault,
      Opts.flag("quiet", "only print failure details and final test summary").orFalse
    ).mapN { (selected, color, quiet) =>
      (bundle: Bundle) => bundle.runTests(Predef.evalExternals, selected).map { tests =>
        Output.TestOutput(tests.map { case (address, result) =>
          address.pack -> Some(evaluate(address, result))
        }, color, quiet)
      }
    }
    Opts.subcommand("bundle", "write, inspect or execute a Matchless bundle") {
      build.orElse(EmitBundleCommand.opts(platform))
        .orElse(command("list", "list mains and tests without running them", listOpts))
        .orElse(command("run", "run a Bosatsu/Prog::Main and return its exit code", runOpts))
        .orElse(command("test", "run all or selected bundle tests", testOpts))
    }
  }

  private def list(bundle: Bundle, json: Boolean): Output[Nothing] = {
    val tests = bundle.tests.map(t => Entry(t.address, Some(t.runner)))
    if (json) {
      def entries(es: List[Entry[Option[Type]]]): Json =
        Json.JArray(es.iterator.map { case Entry(address, runner) =>
          Json.JObject(List(
            "value" -> Json.JString(address.selector),
            "runner" -> runner.fold[Json](Json.JNull)(t => Json.JString(EntryPoints.render(t))),
            "origin" -> ShowEdn.ednToJson(address.origin)
          ))
        }.toVector)
      Output.JsonOutput(Json.JObject(List("mains" -> entries(bundle.mains), "tests" -> entries(tests))), None)
    } else {
      def section(kind: String, es: List[Entry[Option[Type]]]): List[Doc] =
        es.map { case Entry(address, runner) =>
          Doc.text(s"$kind  ${address.display}  ${runner.fold("(no runner)")(EntryPoints.render)}")
        }
      val lines = section("main", bundle.mains) ::: section("test", tests)
      Output.Basic(if (lines.isEmpty) Doc.text("No entry points") else Doc.intercalate(Doc.line, lines), None)
    }
  }

  // Runtime layout constraints cannot all be checked statically. Keep
  // evaluation lazy and identify the selected entry if execution fails.
  private def evaluate[A](address: Address, result: Eval[A]): Eval[A] =
    Eval.later {
      try result.value
      catch {
        case NonFatal(err) =>
          throw CliException.Basic(s"error running ${address.display}: ${err.getMessage}", ExitCode.Error)
      }
    }
}
