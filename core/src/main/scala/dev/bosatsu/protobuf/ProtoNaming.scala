package dev.bosatsu.protobuf

import dev.bosatsu.PackageName
import java.util.Locale
import scala.collection.mutable

object ProtoNaming {

  private val bindableKeywords: Set[String] = Set(
    "as",
    "case",
    "def",
    "elif",
    "else",
    "enum",
    "export",
    "external",
    "False",
    "for",
    "from",
    "if",
    "import",
    "in",
    "match",
    "matches",
    "operator",
    "package",
    "recur",
    "struct",
    "True"
  )

  private val splitBoundary = "([a-z0-9])([A-Z])".r
  private val stripNonAlphaNum = "[^A-Za-z0-9]+".r

  private def tokens(raw: String): Vector[String] = {
    val withWordBreaks = splitBoundary.replaceAllIn(raw, "$1 $2")
    val normalized = stripNonAlphaNum.replaceAllIn(withWordBreaks, " ").trim
    if (normalized.isEmpty) Vector("value")
    else normalized.split("\\s+").toVector.filter(_.nonEmpty)
  }

  private def capitalizeToken(token: String): String =
    token.headOption match {
      case Some(ch) =>
        ch.toUpper.toString + token.drop(1).toLowerCase(Locale.ROOT)
      case None => ""
    }

  def constructorBaseName(raw: String): String = {
    val joined = tokens(raw).map(capitalizeToken).mkString
    val prefixed =
      joined.headOption match {
        case Some(ch) if ch.isDigit => s"T$joined"
        case Some(_)                => joined
        case None                   => "TValue"
      }

    if (prefixed.nonEmpty) prefixed else "TValue"
  }

  def bindableBaseName(raw: String): String = {
    val parts = tokens(raw).map(_.toLowerCase(Locale.ROOT))
    val head =
      parts.headOption match {
        case Some(h) if h.headOption.exists(_.isDigit) => s"v_$h"
        case Some(h)                                   => h
        case None                                      => "value"
      }

    val joined = (head +: parts.drop(1)).mkString("_")
    if (bindableKeywords(joined)) s"${joined}_value" else joined
  }

  // A field scope uses snake_case suffixes. Types and constructors share
  // a package-wide scope and use PascalCase, including numeric suffixes.
  final private[protobuf] class NameScope(
      reserved: Set[String],
      separator: String
  ) {
    private val used = mutable.Set.from(reserved)
    private val next = mutable.Map.empty[String, Int]

    def fresh(base: String): String =
      if (used.add(base)) base
      else {
        var n = next.getOrElse(base, 2)
        while (!used.add(s"$base$separator$n")) n += 1
        next.update(base, n + 1)
        s"$base$separator$n"
      }
  }

  // Protobuf enums commonly repeat their name in each value (MODE_ACTIVE).
  // Only remove a complete sequence of words, e.g. keep MODE in MODEL.
  private[protobuf] def enumCaseName(
      owner: String,
      typeName: String,
      value: String
  ): String = {
    val prefix = tokens(owner).map(capitalizeToken)
    val words = tokens(value).map(capitalizeToken)
    if (words.size > prefix.size && words.startsWith(prefix))
      typeName + words.drop(prefix.size).mkString
    else typeName + constructorBaseName(value)
  }

  // Shared with Gazelle's index. Only the logical proto path is needed.
  def filePackage(fileName: String): PackageName = {
    val parts =
      fileName.stripSuffix(".proto").split("/").toList.map(constructorBaseName)
    PackageName.parts("Proto", parts*)
  }

  def packageName(
      protoPackage: Option[String],
      fileName: String
  ): PackageName = {
    val protoParts =
      protoPackage
        .map(_.split("\\.").toVector.filter(_.nonEmpty))
        .getOrElse(Vector.empty)

    val fromFileName =
      tokens(fileName.stripSuffix(".proto")).map(capitalizeToken)

    val packageParts =
      if (protoParts.nonEmpty) protoParts.map(constructorBaseName)
      else fromFileName

    val normalizedParts =
      if (packageParts.isEmpty) Vector("Generated")
      else packageParts

    PackageName.parts("Proto", normalizedParts*)
  }

  def flattenedTypeName(path: List[String]): String =
    path.map(constructorBaseName).mkString match {
      // A schema type must not shadow the numeric type used by its fields.
      case "Int64"   => "ProtoInt64"
      case "Float64" => "ProtoFloat64"
      case other     => other
    }

  def outputFilePath(pkg: PackageName): String =
    pkg.parts.toList.mkString("/") + ".bosatsu"
}
