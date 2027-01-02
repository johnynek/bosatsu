package dev.bosatsu.tool_command

import cats.Eval
import cats.syntax.all.*
import com.monovore.decline.Opts
import dev.bosatsu.{EntryPoints, Json, PackageName, PlatformIO, Predef, Test, Value}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.LocationMap.Colorize
import dev.bosatsu.matchless.{Bundle, Name}
import dev.bosatsu.matchless.Bundle.{Address, Entry}
import dev.bosatsu.rankn.Type
import dev.bosatsu.tool.{BundleFile, CliException, ExitCode, MainIdentifier, Output, ShowEdn, ShowSelection}
import org.typelevel.paiges.Doc
import scala.util.control.NonFatal

private[bosatsu] object BundleCommand {
  private type Selector = (PackageName, Option[Bindable])
  private type Action = Bundle => Either[String, Output[Nothing]]

  def opts[F[_], P](platform: PlatformIO[F, P], passthrough: List[String]): Opts[F[Output[P]]] = {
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
              data <- BundleFile.parse(BundleFile.encoding(platform, path, format), text)
              bundle <- Bundle.read(data)
              output <- execute(bundle)
            } yield output
            moduleIOMonad.fromEither(result.leftMap(msg => CliException.Basic(show"$path: $msg", ExitCode.Error)))
          }
        }
      }

    val listOpts = Opts.flag("output-json", "print the entry list as JSON").orFalse.map { json =>
      (bundle: Bundle) => Right(list(bundle, json))
    }
    val runOpts = (
      Opts.option[Selector]("main", "package or package::name (optional for a single main)").orNone,
      Opts.arguments[String]("arg").orEmpty
    ).mapN { (selector, args) =>
      (bundle: Bundle) => run(bundle, selector, args ::: passthrough)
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
      (bundle: Bundle) => test(bundle, selected, color, quiet)
    }
    Opts.subcommand("bundle", "inspect or execute a written Matchless bundle") {
      command("list", "list mains and tests without running them", listOpts)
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

  private def matches(address: Address, selector: Selector): Boolean =
    address.pack == selector._1 && selector._2.forall(b => Name.fromBindable(b) == address.name)

  private def display(selector: Selector): String =
    selector._1.asString + selector._2.fold("")(b => "::" + b.sourceCodeRepr)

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

  private def run(
      bundle: Bundle,
      selector: Option[Selector],
      args: List[String]
  ): Either[String, Output[Nothing]] =
    bundle.mains.filter(m => selector.forall(matches(m.address, _))) match {
      case Nil =>
        Left(selector.fold("bundle has no mains")(s => s"unknown bundle main ${display(s)}"))
      case Entry(address, Some(tpe)) :: Nil if tpe.sameAs(Type.ProgMainType) =>
        bundle.link(Predef.evalExternals).map { env =>
          val result = Output.runMain(env(address), args)
          Output.RunMainResult(evaluate(address, result.run))
        }
      case Entry(address, Some(tpe)) :: Nil =>
        Left(s"unsupported main runner ${EntryPoints.render(tpe)} for ${address.display}, expected Bosatsu/Prog::Main")
      case Entry(address, None) :: Nil =>
        Left(s"${address.display} has no runner type. Rebuild with --main-type Bosatsu/Prog::Main.")
      case choices =>
        Left(s"multiple mains, select one with --main: ${choices.map(_.address.display).mkString(", ")}")
    }

  private def test(
      bundle: Bundle,
      selectors: List[Selector],
      color: Colorize,
      quiet: Boolean
  ): Either[String, Output[Nothing]] = {
    // Validate every selection and runner before forcing even the first test.
    // Filtering the original vector preserves order and runs each test once.
    lazy val byPackage = bundle.tests.iterator.map(t => t.address.pack -> t.address).toMap
    for {
      _ <- Either.cond(bundle.tests.nonEmpty, (), "bundle has no tests")
      _ <- selectors.traverse_ { s =>
        Either.cond(byPackage.get(s._1).exists(matches(_, s)), (), s"unknown bundle test ${display(s)}")
      }
      selected = selectors.iterator.map(_._1).toSet
      tests = if (selected.isEmpty) bundle.tests else bundle.tests.filter(t => selected(t.address.pack))
      runners <- tests.traverse { case Entry(address, tpe) =>
        val runner: Either[String, Value => Test] =
          if (tpe.sameAs(Type.TestType)) Right(Test.fromValue)
          else if (tpe.sameAs(Type.ProgTestType)) Right(Test.fromProg(_, address.selector))
          else Left(s"unsupported test runner ${EntryPoints.render(tpe)} for ${address.display}")
        runner.map(address -> _)
      }
      env <- bundle.link(Predef.evalExternals)
    } yield Output.TestOutput(runners.map { case (address, runTest) =>
      address.pack -> Some(evaluate(address, env(address).map(runTest)))
    }, color, quiet)
  }
}
