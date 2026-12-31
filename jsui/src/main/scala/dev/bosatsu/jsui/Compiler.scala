package dev.bosatsu.jsui

import cats.data.Chain
import cats.syntax.all._
import dev.bosatsu.{CompilerBuildInfo, MemoryMain, PackageName, Test, rankn}
import dev.bosatsu.codegen.python.PythonGen
import dev.bosatsu.matchless.Pass
import dev.bosatsu.tool.{ExitCode, Output, ShowEdn}
import org.typelevel.paiges.Doc

/** Runs the command line compiler on a project, in memory. The page passes the
  * generated `BuildInfo`; tests pass `CompilerBuildInfo.constant`.
  */
final class Compiler(buildInfo: CompilerBuildInfo) {
  import Compiler._

  private val memoryMain = MemoryMain.withBuildInfo[ErrorOr](buildInfo)

  private def describe(err: Throwable): String =
    memoryMain.mainExceptionToString(err) match {
      case Some(message) => message
      case None          => s"unknown error: $err"
    }

  private def rendered(
      cmd: Cmd,
      project: Project,
      out: Output[Chain[String]]
  ): Result =
    (cmd, out) match {
      case (Cmd.Run, Output.RunMainResult(result)) =>
        val run = result.value
        val (code, error) = Output.mainRunResult(run)
        // Keep stdout verbatim, even when the program exits unsuccessfully.
        // The evaluator buffers the two streams separately.
        def append(text: String, more: String): String =
          if (more.isEmpty) text
          else if (text.isEmpty || text.endsWith("\n")) text + more
          else text + "\n" + more

        val text = append(run.stdout, run.stderr)
        if (code == ExitCode.Success) Result.Succeeded(text)
        else {
          val reason =
            error.fold(s"Exited with code ${code.toInt}.")(_.render(width))
          Result.Failed(append(text, reason))
        }
      case (_, Output.EvaluationResult(_, tpe, resDoc)) =>
        val tDoc = rankn.Type.fullyResolvedDocument.document(tpe)
        val doc =
          resDoc.value + (Doc.lineOrEmpty + Doc.text(": ") + tDoc).nested(4)
        Result.Succeeded(doc.render(width))
      case (Cmd.Json, Output.JsonOutput(json, None)) =>
        Result.Succeeded(json.toDoc.render(width))
      case (Cmd.Yaml, Output.Basic(doc, None)) =>
        Result.Succeeded(doc.render(width))
      case (_, Output.TestOutput(resMap, color, quiet)) =>
        // The command leaves out packages with no test, so that only a
        // project with no test at all has nothing to report.
        if (resMap.isEmpty) Result.Succeeded(noTests)
        else {
          val evaluated =
            resMap.map { case (p, test) => (p, test.map(_.value)) }
          val report = Test.outputFor(evaluated, color, quiet)
          val text = report.doc.render(width)
          if (report.fails == 0) Result.Succeeded(text)
          else Result.Failed(text)
        }
      case (_, Output.ShowOutput(show, _)) =>
        Result.Succeeded(ShowEdn.showDoc(show).render(width))
      // A generator answers with every file it would write. The page shows
      // one of them.
      case (Cmd.Inspect(Inspection.C), Output.TranspileOut(files)) =>
        generated(files, cProgram)
      case (Cmd.Inspect(Inspection.Python), Output.TranspileOut(files)) =>
        generated(files, pythonModule(frontName(project)))
      case (_, other) =>
        Result.Failed(s"internal error. got unexpected result: $other")
    }

  /** Run `cmd` on `project` in a file system left by an earlier run, or in
    * [[Compiler.emptyFileSystem]]. The file system that comes back holds the
    * compile cache, which is what makes the next run of the same packages fast.
    */
  def run(
      cmd: Cmd,
      project: Project,
      fileSystem: MemoryMain.State
  ): (MemoryMain.State, Result) =
    Either.catchNonFatal(withSources(fileSystem, project)) match {
      case Left(err)   => (fileSystem, Result.Failed(describe(err)))
      case Right(None) =>
        (
          fileSystem,
          Result.Failed("internal error. could not lay out the packages")
        )
      case Right(Some(start)) =>
        // The compiler reports most failures as values, but it can also
        // throw, and so can rendering, which is when evaluation happens.
        Either
          .catchNonFatal(
            memoryMain.runIn(start)(args(cmd, project)).map {
              case (after, out) => (after, rendered(cmd, project, out))
            }
          )
          .flatten match {
          case Right(done) => done
          // What a failed run wrote is not kept: only a finished run's cache is.
          case Left(err) => (start, Result.Failed(describe(err)))
        }
    }
}

object Compiler {
  private type ErrorOr[A] = Either[Throwable, A]

  private val width: Int = 80

  /** What a test run says when no package has a test. */
  val noTests: String =
    "No tests found. A package's test is a top-level value of type Test, made with Assertion or TestSuite."

  /** What a run printed, colored as for a terminal: read it with [[Ansi]]. */
  enum Result derives CanEqual {
    case Succeeded(output: String)
    case Failed(output: String)

    def output: String
  }

  val emptyFileSystem: MemoryMain.State = MemoryMain.State.empty

  private val sourceDir: Chain[String] = Chain.one("src")
  private val coreAlpha = "core_alpha.bosatsu_package"
  private val cacheDir: String = "cache"

  // Where a generator is told to write. Nothing is written: a run answers
  // with the files, by the paths they would have.
  private val generatedDir: Chain[String] = Chain.one("generated")
  private val cFile: String = "tests.c"

  /** Where the C generator files the tests' program. */
  val cProgram: Chain[String] = generatedDir :+ cFile

  /** Where the Python generator files a package's module: in a directory for
    * each part of its name, as the generator spells a part. Today it spells
    * every part a package can have as it is written; asking it keeps this the
    * path it uses if that changes.
    */
  def pythonModule(name: PackageName): Chain[String] =
    generatedDir ++
      Chain.fromSeq(name.parts.toList.map(PythonGen.escapeModule(_).name)) :+
      "__init__.py"

  /** The one of a generator's `files` the page shows, which is the one at
    * `path`.
    */
  def generated(
      files: List[(Chain[String], Doc)],
      path: Chain[String]
  ): Result =
    files.collectFirst {
      case (written, doc) if written === path => doc
    } match {
      case Some(doc) => Result.Succeeded(doc.render(width))
      case None      =>
        Result.Failed(
          s"internal error. ${pathArg(path)} was not generated, only: ${files
              .map { case (written, _) => pathArg(written) }
              .mkString(", ")}"
        )
    }

  /** Where a package's source is written for the compiler. */
  def sourcePath(name: PackageName): Chain[String] =
    sourceDir ++ Chain.fromSeq(
      name.parts.init
    ) :+ (name.parts.last + ".bosatsu")

  private def pathArg(path: Chain[String]): String =
    path.mkString_("/")

  /** What the compiler reads for a package. A text with no `package` line is
    * given the one that names it as it is filed, so a snippet runs as pasted.
    * The compiler then counts that text's lines from the line after the two
    * added: what it says about such a text is two lines further down.
    */
  def sourceText(name: PackageName, text: String): String =
    Project.header(text) match {
      case Project.Header.Missing => Project.packageLine(name) + text
      case Project.Header.Named(_) | Project.Header.Malformed => text
    }

  /** Replace the sources and their library dependencies together, keeping the
    * compile cache and dropping what earlier runs printed.
    */
  def withSources(
      fileSystem: MemoryMain.State,
      project: Project
  ): Option[MemoryMain.State] = {
    val sources = project.files.toSortedMap.toList.map { case (name, text) =>
      (name, sourceText(name, text))
    }
    sources
      .foldM(
        fileSystem
          .remove(sourceDir)
          .copy(stdOut = Doc.empty, stdErr = Doc.empty)
      ) { case (state, (name, text)) =>
        state.withFile(
          sourcePath(name),
          MemoryMain.FileContent.Str(text)
        )
      }
      .flatMap { state =>
        state.withFile(
          Chain.one(coreAlpha),
          MemoryMain.FileContent
            .Packages(CoreAlpha.dependencies(sources.map(_._2)))
        )
      }
  }

  /** The name the compiler knows the package in front by: the one its `package`
    * line gives, or the one it is filed under when it has no such line.
    */
  private def frontName(project: Project): PackageName =
    Project.declaredName(project.activeText).getOrElse(project.active)

  // Unoptimized, the typed tree is the one the type checker made.
  private def typedPassArgs(level: Inspection.Level): List[String] =
    level match {
      case Inspection.Level.Optimized   => Nil
      case Inspection.Level.Unoptimized => "--no-opt" :: Nil
    }

  // Matchless has optional passes of its own. With every one of them off,
  // what is shown is the lowering of the typed tree and the cleanup the
  // lowering always does.
  private def matchlessPassArgs(level: Inspection.Level): List[String] =
    level match {
      case Inspection.Level.Optimized   => Nil
      case Inspection.Level.Unoptimized =>
        Pass.ordered.flatMap { pass =>
          "--disable-matchless-pass" :: pass.cliName :: Nil
        }
    }

  /** The command line for `cmd`. Every package is an input. Evaluate, Run, JSON
    * and YAML use the last value of the package in front. Inspect shows that
    * package too, except for C, which shows the test program for all packages.
    */
  def args(cmd: Cmd, project: Project): List[String] = {
    val inputs = project.names.toList.flatMap { name =>
      "--input" :: pathArg(sourcePath(name)) :: Nil
    }
    val common =
      inputs ::: List(
        "--include",
        coreAlpha,
        "--cache_dir",
        cacheDir,
        "--color",
        "ansi"
      )
    val front = frontName(project).asString
    val main = "--main" :: front :: common
    val outDir = "--outdir" :: pathArg(generatedDir) :: Nil
    cmd match {
      case Cmd.Eval => "tool" :: "eval" :: main
      case Cmd.Run  => "tool" :: "eval" :: "--run" :: main
      case Cmd.Json => "tool" :: "json" :: "write" :: main
      case Cmd.Yaml => "tool" :: "json" :: "write" :: "--yaml" :: main
      case Cmd.Test => "tool" :: "test" :: common
      case Cmd.Inspect(inspection) =>
        inspection match {
          case Inspection.Typed(level) =>
            ("tool" :: "show" :: "--package" :: front :: common) :::
              typedPassArgs(level)
          case Inspection.Matchless(level) =>
            ("tool" :: "show" :: "--package" :: front :: "--ir" :: "matchless" :: common) :::
              typedPassArgs(level) ::: matchlessPassArgs(level)
          // A generator's own options follow its name, after the options
          // every command takes.
          case Inspection.C =>
            ("tool" :: "transpile" :: common) :::
              ("c" :: "--test" :: "--output" :: cFile :: outDir)
          case Inspection.Python =>
            ("tool" :: "transpile" :: common) ::: ("python" :: outDir)
        }
    }
  }
}
