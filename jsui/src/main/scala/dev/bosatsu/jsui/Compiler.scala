package dev.bosatsu.jsui

import cats.data.Chain
import cats.syntax.all._
import dev.bosatsu.{CompilerBuildInfo, MemoryMain, PackageName, Test, rankn}
import dev.bosatsu.tool.{Output, ShowEdn}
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

  private def rendered(out: Output[Chain[String]]): Result =
    out match {
      case Output.EvaluationResult(_, tpe, resDoc) =>
        val tDoc = rankn.Type.fullyResolvedDocument.document(tpe)
        val doc =
          resDoc.value + (Doc.lineOrEmpty + Doc.text(": ") + tDoc).nested(4)
        Result.Succeeded(doc.render(width))
      case Output.TestOutput(resMap, color, quiet) =>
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
      case Output.ShowOutput(show, _) =>
        Result.Succeeded(ShowEdn.showDoc(show).render(width))
      case other =>
        Result.Failed(s"internal error. got unexpected result: $other")
    }

  /** Run `cmd` on `project` in a file system left by an earlier run, or in
    * [[Compiler.emptyFileSystem]]. The file system that comes back holds the
    * compile cache, which is what makes the next run of the same packages
    * fast.
    */
  def run(
      cmd: Cmd,
      project: Project,
      fileSystem: MemoryMain.State
  ): (MemoryMain.State, Result) =
    withSources(fileSystem, project) match {
      case None =>
        (fileSystem, Result.Failed("internal error. could not lay out the packages"))
      case Some(start) =>
        // The compiler reports most failures as values, but it can also
        // throw, and so can rendering, which is when evaluation happens.
        Either
          .catchNonFatal(
            memoryMain.runIn(start)(args(cmd, project)).map {
              case (after, out) => (after, rendered(out))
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
  private val cacheDir: String = "cache"

  /** Where a package's source is written for the compiler. */
  def sourcePath(name: PackageName): Chain[String] =
    sourceDir ++ Chain.fromSeq(name.parts.init) :+ (name.parts.last + ".bosatsu")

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

  /** `fileSystem` with exactly the project's packages as its sources. Nothing
    * else in it changes, and what earlier runs printed is dropped.
    */
  def withSources(
      fileSystem: MemoryMain.State,
      project: Project
  ): Option[MemoryMain.State] =
    project.files.toSortedMap.toList.foldM(
      fileSystem
        .remove(sourceDir)
        .copy(stdOut = Doc.empty, stdErr = Doc.empty)
    ) { case (state, (name, text)) =>
      state.withFile(
        sourcePath(name),
        MemoryMain.FileContent.Str(sourceText(name, text))
      )
    }

  /** The command line for `cmd`. Every package is an input; evaluating and
    * showing are about the package in front, by the name the compiler knows it
    * by: the one its `package` line gives, or the one it is filed under when
    * it has no such line.
    */
  def args(cmd: Cmd, project: Project): List[String] = {
    val inputs = project.names.toList.flatMap { name =>
      "--input" :: pathArg(sourcePath(name)) :: Nil
    }
    val common = inputs ::: List("--cache_dir", cacheDir, "--color", "ansi")
    val front =
      Project.declaredName(project.activeText).getOrElse(project.active).asString
    cmd match {
      case Cmd.Eval => "tool" :: "eval" :: "--main" :: front :: common
      case Cmd.Test => "tool" :: "test" :: common
      case Cmd.Show => "tool" :: "show" :: "--package" :: front :: common
    }
  }
}
