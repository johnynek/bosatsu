package dev.bosatsu.tool

import dev.bosatsu.{CompileOptions, Identifier, Json, matchless, PackageName}
import dev.bosatsu.edn.Edn
import dev.bosatsu.matchless.{MatchlessEdn, MatchlessEdnLaws}

/** Read back the public formats and compare every definition with the selected
  * tree, including its original scopes. Comparing the two formats alone would
  * miss a rewrite applied before both printers.
  */
private[bosatsu] object MatchlessShowLaws extends munit.Assertions {
  import Edn.*
  import MatchlessEdnLaws.{exact, parse, read}

  def report[A: MatchlessEdn.Origin: cats.Eq](
      defs: List[(Identifier.Bindable, matchless.Expr[A])]
  ): Output.ShowValue.Matchless =
    Output.ShowValue.Matchless(
      packages = List(
        Output.ShowValue.MatchlessPackage(
          PackageName.parts("ShowEdn", "Sample"),
          Nil,
          Nil,
          Nil,
          defs.map { case (n, e) => (matchless.Name.fromBindable(n), e) }
        )
      ),
      typedPasses = CompileOptions.Default.enabledTypedPasses,
      matchlessPasses = matchless.PassOptions.Default.enabledPasses,
      packageNamesOnly = false
    )

  private def fields(form: Edn, head: String): Map[String, Edn] =
    form match {
      case EList(ESymbol(`head`) :: args) =>
        args
          .grouped(2)
          .map {
            case EKeyword(k) :: v :: Nil => k -> v
            case other                   => fail(s"invalid $head field: $other")
          }
          .toMap
      case other => fail(s"expected $head, found $other")
    }

  private def checkPackage[A](
      pack: Output.ShowValue.MatchlessPackage[A],
      namesOnly: Boolean,
      data: Edn
  ): Unit = {
    val attrs = fields(data, "package")
    exact(attrs("name"), EString(pack.name.asString))
    if (namesOnly || pack.defs.isEmpty) assert(!attrs.contains("defs"))
    else
      attrs("defs") match {
        case EVector(entries) =>
          assertEquals(entries.size, pack.defs.size)
          entries.zip(pack.defs).foreach {
            case (
                  EList(ESymbol("def") :: binder :: body :: Nil),
                  (name, tree)
                ) =>
              exact(binder, ESymbol(name.asString))
              exact(read(pack.exprCodec.decode(body)), tree)(using pack.originEq)
              exact(body, pack.exprCodec.encode(tree))
            case (entry, _) => fail(s"invalid Matchless definition: $entry")
          }
        case other => fail(s"expected a vector of definitions, found $other")
      }
  }

  def checkDefinitions(show: Output.ShowValue.Matchless, data: Edn): Unit =
    fields(data, "show")("packages") match {
      case EVector(items) =>
        assertEquals(items.size, show.packages.size)
        show.packages.zip(items).foreach { case (pack, item) =>
          checkPackage(pack, show.packageNamesOnly, item)
        }
      case other => fail(s"expected a vector of packages, found $other")
    }

  def check(show: Output.ShowValue.Matchless, widths: Int*): Unit = {
    val json = Json.parserFile
      .parseAll(ShowEdn.showJson(show).render)
      .fold(err => fail(err.toString), identity)
    val fromJson = read(ShowEdn.jsonToEdn(json))
    val doc = ShowEdn.showDoc(show)
    widths.foreach { width =>
      val data = parse(doc.render(width))
      exact(data, fromJson)
      checkDefinitions(show, data)
    }
  }
}
