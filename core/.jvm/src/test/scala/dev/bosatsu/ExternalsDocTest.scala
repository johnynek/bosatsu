package dev.bosatsu

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters._

/** Checks docs/src/main/paradox/externals.md against the sources. The page
  * gives the reason for every `external` of Predef and test_workspace, so
  * this fails when one is added or removed and the page is not updated.
  * build.sbt hashes the page into coreJVM's test cache key (see
  * reservedNamesDigest), so editing it reruns this.
  */
class ExternalsDocTest extends munit.FunSuite {
  import ExternalsDocTest._

  private val page = "docs/src/main/paradox/externals.md"
  private val predef = "core/src/main/resources/bosatsu/predef.bosatsu"
  private val workspace = "test_workspace"

  private val reasons: Set[String] =
    Set(
      "kernel",
      "host",
      "math",
      "runtime",
      "effect",
      "totality",
      "abort",
      "compiler",
      "speed"
    )

  private val packageLine = raw"^package\s+(\S+)\s*$$".r
  // `external def f`, `external type T` and the value form `external x: T`
  private val externalDecl =
    raw"^external\s+(?:def\s+|type\s+)?([A-Za-z_][A-Za-z0-9_]*)".r
  private val progImport = raw"^from\s+Bosatsu/Prog(?:/\S+)?\s+import".r
  private val groupHeading = raw"^### (Without Prog|With Prog)$$".r
  private val packageHeading = raw"^#### ([A-Za-z0-9_/]+)$$".r
  private val codeSpan = raw"`([A-Za-z_][A-Za-z0-9_]*)`".r

  private def first(regex: scala.util.matching.Regex, line: String): Option[String] =
    regex.findFirstMatchIn(line).map(_.group(1).nn)

  private def read(path: Path): List[String] =
    new String(Files.readAllBytes(path), StandardCharsets.UTF_8).linesIterator.toList

  private lazy val pageLines: List[String] = read(Paths.get(page))

  /** What each package with an `external` declares, by package name. */
  private lazy val declared: Map[String, Source] = {
    val stream = Files.walk(Paths.get(workspace))
    val sources =
      try stream.iterator().asScala.filter(_.toString.endsWith(".bosatsu")).toList
      finally stream.close()

    (Paths.get(predef) :: sources).flatMap { path =>
      val lines = read(path)
      val names = lines.filter(_.startsWith("external ")).map { line =>
        first(externalDecl, line).getOrElse(
          fail(s"$path: cannot read the external declaration `$line`")
        )
      }
      if (names.isEmpty) None
      else {
        val pack = lines.iterator
          .flatMap(first(packageLine, _))
          .nextOption()
          .getOrElse(fail(s"$path has no `package` line"))
        val usesProg =
          (pack == "Bosatsu/Prog") || lines.exists(progImport.findFirstIn(_).nonEmpty)
        Some((pack, Source(names, usesProg)))
      }
    }.toMap
  }

  private def cells(row: String): List[String] =
    row.split('|').toList.drop(1).map(_.trim.nn)

  private def isRow(line: String): Boolean =
    line.startsWith("|") && !line.startsWith("|---")

  /** The rows of the `#### <package>` tables of the page. The header row of
    * a table has no code span, so it gives no names.
    */
  private lazy val documented: List[Row] = {
    final case class State(group: Option[String], pack: Option[String], rows: List[Row])

    pageLines
      .foldLeft(State(None, None, Nil)) { (state, line) =>
        (first(groupHeading, line), first(packageHeading, line)) match {
          case (Some(group), _) => state.copy(group = Some(group), pack = None)
          case (_, Some(pack))  => state.copy(pack = Some(pack))
          case _ if line.startsWith("#") => state.copy(group = None, pack = None)
          case _ =>
            (state.group, state.pack) match {
              case (Some(group), Some(pack)) if isRow(line) =>
                cells(line) match {
                  case names :: reason :: _ =>
                    val rows = codeSpan
                      .findAllMatchIn(names)
                      .map(m => Row(group == "With Prog", pack, m.group(1).nn, reason))
                      .toList
                    state.copy(rows = rows reverse_::: state.rows)
                  case _ =>
                    fail(s"$page: a row of $pack has fewer than two cells: $line")
                }
              case _ => state
            }
        }
      }
      .rows
      .reverse
  }

  /** The `## Reasons` table: for each reason, or `Total`, the count without
    * Prog and the count with it.
    */
  private lazy val summary: Map[String, (Int, Int)] =
    pageLines
      .dropWhile(_ != "## Reasons")
      .drop(1)
      .takeWhile(!_.startsWith("#"))
      .filter(isRow)
      .flatMap { line =>
        cells(line) match {
          case name :: without :: withProg :: _ =>
            for {
              a <- without.toIntOption
              b <- withProg.toIntOption
            } yield (name.filterNot(_ == '`'), (a, b))
          case _ => None
        }
      }
      .toMap

  /** The table under `### Without Prog`, before the first package: for
    * each package its externals, and how many of them have the reason
    * `speed` or `compiler`.
    */
  private lazy val withoutProgPackages: Map[String, (Int, Int)] =
    pageLines
      .dropWhile(_ != "### Without Prog")
      .drop(1)
      .takeWhile(!_.startsWith("#"))
      .filter(isRow)
      .flatMap { line =>
        cells(line) match {
          case pack :: all :: definable :: _ =>
            for {
              a <- all.toIntOption
              b <- definable.toIntOption
            } yield (pack, (a, b))
          case _ => None
        }
      }
      .toMap

  /** True if the row's reason says that a Bosatsu definition exists. */
  private def definable(row: Row): Boolean =
    row.reason == "speed" || row.reason == "compiler"

  private def failIfAny(errors: List[String]): Unit =
    if (errors.nonEmpty) fail(errors.mkString("\n"))

  test("the page lists the externals of each package, each once") {
    val onPage = documented.groupMap(_.pack)(_.name)
    val packs = (declared.keySet ++ onPage.keySet).toList.sorted
    failIfAny(packs.flatMap { pack =>
      val inSource = declared.get(pack).fold(List.empty[String])(_.externals)
      val listed = onPage.getOrElse(pack, Nil)
      val missing = inSource.filterNot(listed.toSet)
      val extra = listed.filterNot(inSource.toSet)
      val twice = listed.diff(listed.distinct).distinct
      List(
        Option.when(missing.nonEmpty)(
          s"$pack: add a row to $page for ${missing.mkString(", ")}"
        ),
        Option.when(extra.nonEmpty)(
          s"$pack: $page lists ${extra.mkString(", ")}, which the package does not declare external"
        ),
        Option.when(twice.nonEmpty)(
          s"$pack: $page lists ${twice.mkString(", ")} more than once"
        )
      ).flatten
    })
  }

  // The Prog side is Bosatsu/Prog and the packages that import it. No
  // external of another package can have Prog in its type.
  test("a package is under With Prog exactly when it is or imports Bosatsu/Prog") {
    failIfAny(documented.map(r => (r.pack, r.withProg)).distinct.flatMap {
      case (pack, withProg) =>
        declared.get(pack).filter(_.usesProg != withProg).map { source =>
          val where = if (source.usesProg) "With Prog" else "Without Prog"
          s"$pack belongs under `### $where` in $page"
        }
    })
  }

  test("each row gives one of the reasons, and the counts add up") {
    val unknown = documented.filterNot(r => reasons(r.reason)).map(r => (r.name, r.reason))
    assertEquals(unknown, Nil, s"reasons are: ${reasons.toList.sorted.mkString(", ")}")

    def count(rows: List[Row]): (Int, Int) =
      (rows.count(!_.withProg), rows.count(_.withProg))
    val counted =
      documented.groupBy(_.reason).view.mapValues(count).toMap +
        ("Total" -> count(documented))
    assertEquals(summary, counted, s"update the counts in the Reasons table of $page")

    val without = documented.filterNot(_.withProg)
    assertEquals(
      withoutProgPackages,
      without.groupBy(_.pack).view.mapValues(rs => (rs.size, rs.count(definable))).toMap,
      s"update the table of packages under `### Without Prog` in $page"
    )

    // the sentences that repeat a count
    def says(text: String): Unit =
      assert(pageLines.exists(_.contains(text)), s"$page should say `$text`")
    says(s"each of the ${documented.size} in")
    says(s"most these ${without.size}.")
    says(s"Of these, ${without.count(definable)} have the reason")
    says(s"${without.filterNot(definable).size} would remain")
    says(s"These ${documented.count(_.withProg)} are reached only through")
  }
}

object ExternalsDocTest {
  /** A package's `external` names, and whether it is or imports
    * Bosatsu/Prog.
    */
  final case class Source(externals: List[String], usesProg: Boolean)

  /** One external of a table of the page, with the group heading and the
    * package heading it is under.
    */
  final case class Row(withProg: Boolean, pack: String, name: String, reason: String)
}
