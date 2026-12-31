package dev.bosatsu.tool

import cats.syntax.all._
import dev.bosatsu.{Identifier, Json, Package, PackageName}
import dev.bosatsu.rankn.Type
import org.typelevel.paiges.Doc

/** Versioned package metadata, independent of the EDN and JSON IR formats. */
private[tool] object ShowSummary {
  final private case class Binding(name: Identifier.Bindable, tpe: Type) {
    def spelling: String = name.sourceCodeRepr

    // Optimized expressions can retain source type-variable names while
    // interfaces and unoptimized expressions use canonical binders.
    private def signatureType: String =
      Type.fullyResolvedDocument
        .document(tpe.normalize)
        .renderWideStream
        .mkString

    def signature: String = s"$spelling: $signatureType"

    def fields: List[(String, Json)] =
      List(
        "name" -> Json.JString(spelling),
        "type" -> Json.JString(signatureType)
      )
  }

  final private case class Roles(test: Option[Binding], main: Option[Binding])

  final private case class Summary(
      name: PackageName,
      exports: List[Binding],
      roles: Option[Roles]
  ) {
    // A backticked export can spell the same identifier differently.
    private def exportedAs(value: Binding): Option[String] =
      exports.find(_.name == value.name).map(_.spelling)

    private def roleJson(role: Option[Binding]): Json =
      role match {
        case None        => Json.JNull
        case Some(value) =>
          val publicName =
            exportedAs(value).fold[Json](Json.JNull)(Json.JString(_))
          Json.JObject(value.fields :+ ("exported_as" -> publicName))
      }

    def json: Json =
      Json.JObject(
        List(
          "package" -> Json.JString(name.asString),
          "exports" -> Json.JArray(
            exports.toVector.map(v => Json.JObject(v.fields))
          ),
          "interface_only" -> Json.JBool(roles.isEmpty),
          "test" -> roleJson(roles.flatMap(_.test)),
          "main" -> roleJson(roles.flatMap(_.main))
        )
      )

    def doc: Doc = {
      def role(label: String, select: Roles => Option[Binding]): Doc = {
        val description = roles match {
          case None          => "unavailable (interface only)"
          case Some(entries) =>
            select(entries) match {
              case None        => "none"
              case Some(value) =>
                val visibility = exportedAs(value) match {
                  case None => "private"
                  case Some(publicName) if publicName == value.spelling =>
                    "exported"
                  case Some(publicName) => s"exported as $publicName"
                }
                s"${value.signature} ($visibility)"
            }
        }
        Doc.text(s"  $label $description")
      }

      Doc.intercalate(
        Doc.hardLine,
        Doc.text(s"package ${name.asString}") ::
          exports.map(v => Doc.text(s"  export ${v.signature}")) :::
          List(role("test", _.test), role("main", _.main))
      )
    }
  }

  private def sortedExports(
      exports: Map[Identifier.Bindable, Type]
  ): List[Binding] =
    exports.iterator
      .map { case (name, tpe) => Binding(name, tpe) }
      .toList
      .sortBy(_.spelling)

  private def summarize(
      pack: Package.Typed[Any]
  ): Either[CliException.Basic, Summary] =
    Package
      .testEntry(pack)
      .leftMap(err =>
        CliException.Basic(s"invalid test discovery:\n${err.message}")
      )
      .map { test =>
        val roles = Roles(
          test.map(e => Binding(e.bindable, e.expr.getType)),
          Package.mainValue(pack).map { case (name, _, expr) =>
            Binding(name, expr.getType)
          }
        )
        Summary(
          pack.name,
          sortedExports(Package.exportedValues(pack.exports)),
          Some(roles)
        )
      }

  def output[P](
      packs: List[Package.Typed[Any]],
      interfaces: List[Package.Interface],
      json: Boolean,
      path: Option[P]
  ): Either[CliException.Basic, Output[P]] = {
    // A dependency can supply both its interface and its implementation.
    // Only the latter has the complete list of test and main candidates.
    val implemented = packs.iterator.map(_.name).toSet
    val interfaceOnly =
      interfaces.filterNot(i => implemented(i.name)).groupBy(_.name)
    for {
      full <- packs.sortBy(_.name).traverse(summarize)
      partial <- interfaceOnly.toList.sortBy(_._1).traverse {
        case (name, iface :: Nil) =>
          Right(
            Summary(
              name,
              sortedExports(Package.exportedValues(iface.exports)),
              None
            )
          )
        case (name, _) =>
          Left(CliException.Basic(s"duplicate interfaces for ${name.asString}"))
      }
    } yield {
      val summaries = (full ::: partial).sortBy(_.name)
      if (json)
        Output.JsonOutput(
          Json.JObject(
            List(
              "schema_version" -> Json.JNumberStr("1"),
              "packages" -> Json.JArray(summaries.toVector.map(_.json))
            )
          ),
          path
        )
      else
        Output.Basic(
          Doc.intercalate(Doc.hardLine + Doc.hardLine, summaries.map(_.doc)),
          path
        )
    }
  }
}
