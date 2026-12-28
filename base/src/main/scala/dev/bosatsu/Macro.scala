package dev.bosatsu

import java.io.File
import scala.annotation.tailrec
import scala.io.Source
import scala.quoted.{Expr, Quotes}
import scala.util.control.NonFatal

object Macro {

  /** The file at `path`, relative to the repository root, which is the
    * compiler's working directory under sbt. Under bazel the repository is at
    * external/org_bykn_bosatsu instead.
    */
  private def repoFile(path: String): Option[File] =
    List(path, s"external/org_bykn_bosatsu/$path").iterator
      .map(new File(_))
      .find(_.exists())

  /** Reads `file`, joining its lines with `\n` */
  private def readFile(file: File)(using quotes: Quotes): String = {
    import quotes.reflect.report

    try {
      val src = Source.fromFile(file, "UTF-8")
      try src.getLines().mkString("\n")
      finally src.close()
    } catch {
      case NonFatal(err) =>
        report.errorAndAbort(
          s"could not read existing file: ${file.getPath}. Exception: $err"
        )
    }
  }

  /** Reads the repo file at `path`, or aborts compilation */
  def readRepoFile(path: String)(using quotes: Quotes): String =
    repoFile(path) match {
      case Some(file) => readFile(file)
      case None       =>
        quotes.reflect.report.errorAndAbort(
          s"no file found at: $path. working directory is ${System.getProperty("user.dir")}"
        )
    }

  // A class file holds at most 65535 bytes in one string constant, and a Char
  // takes at most 3 of them.
  private val maxConstantChars: Int = 65535 / 3

  /** Splits `str` into pieces that each fit in one string constant. No piece
    * ends inside a surrogate pair.
    */
  private def constantPieces(str: String): List[String] = {
    @tailrec
    def loop(start: Int, revPieces: List[String]): List[String] =
      if (str.length - start <= maxConstantChars)
        (str.substring(start) :: revPieces).reverse
      else {
        val limit = start + maxConstantChars
        val end =
          if (Character.isHighSurrogate(str.charAt(limit - 1))) limit - 1
          else limit
        loop(end, str.substring(start, end) :: revPieces)
      }

    loop(0, Nil)
  }

  def loadFileInCompileImpl(
      fileExpr: Expr[String]
  )(using quotes: Quotes): Expr[String] = {
    import quotes.reflect.report

    fileExpr.value match {
      case Some(path) =>
        constantPieces(readRepoFile(path)) match {
          case piece :: Nil => Expr(piece)
          case pieces       => '{ ${ Expr(pieces) }.mkString }
        }
      case None =>
        report.errorAndAbort(
          s"expected string literal, found: ${fileExpr.show}"
        )
    }
  }
}
