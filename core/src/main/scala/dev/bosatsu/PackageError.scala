package dev.bosatsu

import cats.data.{Chain, NonEmptyList, NonEmptyMap}
import cats.parse.{Parser => P}
import cats.syntax.all._
import org.typelevel.paiges.{Doc, Document}
import scala.collection.immutable.LongMap

import rankn._
import LocationMap.Colorize

sealed abstract class PackageError {
  def message(
      sourceMap: Map[PackageName, (LocationMap, String)],
      errColor: Colorize
  ): String
}

object PackageError {
  final case class ShownTypes(
      typeDocs: Map[Type, Doc],
      unknownTypeVars: List[(String, Kind)]
  ) extends (Type => Doc) {
    def apply(tpe: Type): Doc = typeDocs(tpe)

    private def unknownTypeVarDoc(name: String, kind: Kind): Doc =
      if (kind == Kind.Type) Doc.text(name)
      else Doc.text(name) + Doc.text(": ") + Kind.toDoc(kind)

    val unknownTypesDoc: Doc =
      unknownTypeVars match {
        case Nil =>
          Doc.empty
        case (name, kind) :: Nil =>
          Doc.hardLine + Doc.text("where ") + unknownTypeVarDoc(
            name,
            kind
          ) + Doc.text(" is an unknown type.")
        case many =>
          val docs = many.map { case (name, kind) =>
            unknownTypeVarDoc(name, kind)
          }
          Doc.hardLine + Doc.text("where unknown types are ") +
            Doc.intercalate(Doc.text(",") + Doc.space, docs) +
            Doc.char('.')
      }

    def withUnknownTypes(doc: Doc): Doc =
      doc + unknownTypesDoc
  }

  private def renameTypeMetas(
      tpe: Type,
      renameMeta: Map[Type.Meta, Type.Var.Bound]
  ): Type = {
    def renameLeaf(leaf: Type.Leaf): Type.Leaf =
      leaf match {
        case Type.TyMeta(meta) =>
          renameMeta.get(meta) match {
            case Some(bound) => Type.TyVar(bound)
            case None        => leaf
          }
        case _ =>
          leaf
      }

    def renameLeafApply(
        in: Type.Leaf | Type.TyApply
    ): Type.Leaf | Type.TyApply =
      in match {
        case leaf: Type.Leaf     => renameLeaf(leaf)
        case Type.TyApply(on, a) =>
          Type.TyApply(renameLeafApply(on), renameType(a))
      }

    def renameRho(rho: Type.Rho): Type.Rho =
      rho match {
        case leaf: Type.Leaf        => renameLeaf(leaf)
        case Type.TyApply(on, a)    =>
          Type.TyApply(renameLeafApply(on), renameType(a))
        case Type.Exists(vars, la: (Type.Leaf | Type.TyApply)) =>
          Type.Exists(vars, renameLeafApply(la))
        case Type.Exists(vars, fa: Type.ForAll) =>
          Type.Exists(vars, renameForAll(fa))
      }

    def renameForAll(fa: Type.ForAll): Type.ForAll =
      Type.ForAll(fa.vars, renameRho(fa.in))

    def renameType(in: Type): Type =
      in match {
        case rho: Type.Rho    => renameRho(rho)
        case fa: Type.ForAll => renameForAll(fa)
      }

    renameType(tpe)
  }

  def showTypes(
      pack: PackageName,
      tpes: List[Type],
      localTypeNames: Set[TypeName] = Set.empty
  ): ShownTypes = {
    // TODO: we should use the imports in each package to talk about (https://github.com/johnynek/bosatsu/issues/4)
    // types in ways that are local to that package
    Require(pack ne null)
    val usedBounds: Set[Type.Var.Bound] =
      Type.tyVarBinders(tpes) ++ Type.freeTyVars(tpes).collect {
        case b: Type.Var.Bound => b
      }
    val metaToBound: List[(Type.Meta, Type.Var.Bound)] =
      Type.alignBinders(Type.metaTvs(tpes).toList, usedBounds.contains)
    val metaSubs = metaToBound.toMap
    val ctx = TypeRenderer.Context(pack, localTypeNames)
    val rendered =
      tpes.iterator
        .map { tpe =>
          val shown =
            if (metaSubs.isEmpty) tpe
            else renameTypeMetas(tpe, metaSubs)
          tpe -> TypeRenderer.document(shown, ctx, 80)
        }
        .toMap

    ShownTypes(
      rendered,
      metaToBound.map { case (meta, bound) => (bound.name, meta.kind) }
    )
  }

  def nearest[A](
      ident: Identifier,
      existing: Iterable[(Identifier, A)],
      count: Int
  ): List[(Identifier, A)] =
    NameSuggestion
      .nearest(
        ident,
        existing.iterator.map { case (i, a) =>
          NameSuggestion.Candidate(i, a)
        }.toList,
        count
      )
      .map(c => (c.ident, c.value))

  private def quoted(ident: Identifier): Doc =
    Doc.char('`') + Doc.text(ident.sourceCodeRepr) + Doc.char('`')

  private def quotedPackageName(pn: PackageName): Doc =
    Doc.char('`') + Doc.text(pn.asString) + Doc.char('`')

  private def exposesSetDoc(packages: List[PackageName]): Doc =
    packages match {
      case Nil =>
        Doc.text("()")
      case nonEmpty =>
        Doc
          .intercalate(
            Doc.text(",") + Doc.lineOrSpace,
            nonEmpty.map(pn => Doc.text(pn.asString))
          )
          .grouped
    }

  private def groupedParensDoc(items: List[Doc]): Doc =
    items match {
      case Nil =>
        Doc.text("()")
      case nonEmpty =>
        val body = Doc.intercalate(Doc.comma + Doc.line, nonEmpty)
        (Doc.char('(') + (Doc.lineOrEmpty + body).nested(4) + Doc.lineOrEmpty + Doc
          .char(')')).grouped
    }

  private def exposesLineDoc(packages: List[PackageName]): Option[Doc] =
    packages match {
      case Nil      => None
      case nonEmpty => Some(Doc.text("exposes ") + exposesSetDoc(nonEmpty))
    }

  private def canonicalExposesLineDoc(packages: List[PackageName]): Option[Doc] =
    packages match {
      case Nil => None
      case nonEmpty @ (_ :: Nil) =>
        Some(Doc.text("exposes ") + exposesSetDoc(nonEmpty))
      case nonEmpty =>
        Some(
          (Doc.text("exposes ") + groupedParensDoc(
            nonEmpty.map(pn => Doc.text(pn.asString))
          )).grouped
        )
    }

  private def sectionDoc(title: String, body: Doc): Doc =
    Doc.text(title) + (Doc.hardLine + body).nested(4)

  private val exposesRegionParser =
    (Package.headerPackageNameParser.void *>
      Package.headerImportsParser.void *>
      Package.headerExportsParser.void *>
      Package.headerExposeRegionsParser) <* P.anyChar.rep0.void

  private def declaredExposesRegion(source: String): Option[Region] =
    Parser
      .parse(exposesRegionParser, source)
      .toOption
      .flatMap(_._2.headOption)

  private def suggestedName(
      ident: Identifier,
      label: Option[String]
  ): Doc =
    label match {
      case None          => quoted(ident)
      case Some(lblText) => Doc.text(lblText) + Doc.space + quoted(ident)
    }

  private def didYouMeanDoc(
      suggestions: List[(Identifier, Option[String])]
  ): Doc =
    suggestions match {
      case Nil                   => Doc.empty
      case (ident, label) :: Nil =>
        Doc.hardLine + Doc.text("Did you mean ") + suggestedName(
          ident,
          label
        ) + Doc.char('?')
      case many =>
        val docs = many.map { case (ident, label) =>
          suggestedName(ident, label)
        }
        Doc.hardLine + Doc.text("Did you mean one of: ") +
          Doc
            .intercalate(Doc.text(",") + Doc.lineOrSpace, docs)
            .grouped + Doc.char('?')
    }

  private def checkModeTodoHint(name: Identifier): Doc =
    name match {
      case b: Identifier.Bindable if b.sourceCodeRepr == "todo" =>
        Doc.hardLine + (
          Doc.text(
            "hint: built-in `todo` is only available in relaxed `check` modes."
          ) + Doc.lineOrSpace +
            Doc.text(
              "`check --warn` warns and `check --lax` allows it silently."
            ) + Doc.lineOrSpace +
            Doc.text(
              "Strict `tool check`, strict `check`, and emit/run commands do not include `todo`."
            )
        ).grouped
      case _ =>
        Doc.empty
    }

  private def unknownOperatorHint(
      name: Identifier,
      region: Region,
      lets: List[(Identifier.Bindable, RecursionKind, Expr[Declaration])]
  ): Doc =
    name match {
      case op: Identifier.Operator =>
        OperatorHints
          .hint(op, region, lets)
          .fold(Doc.empty)(msg => Doc.hardLine + Doc.text(msg))
      case _ =>
        Doc.empty
    }

  private def nearestConstructorsDoc(
      suggestions: List[Identifier.Constructor]
  ): Doc =
    suggestions match {
      case Nil        => Doc.empty
      case one :: Nil =>
        Doc.hardLine + Doc.text("Did you mean constructor ") + quoted(
          one
        ) + Doc.char('?')
      case many =>
        Doc.hardLine + Doc.text("Nearest constructors in scope: ") +
          Doc
            .intercalate(
              Doc.text(",") + Doc.lineOrSpace,
              many.map(quoted)
            )
            .grouped + Doc.char('.')
    }

  private val emptyLocMap = LocationMap("")

  type SourceMap = Map[PackageName, (LocationMap, String)]
  implicit class SourceMapMethods(private val sm: SourceMap) extends AnyVal {
    def headLine(packageName: PackageName, region: Option[Region]): Doc = {
      val (lm, sourceName) = getMapSrc(packageName)
      val suffix = (region.flatMap(r => lm.toLineCol(r.start))) match {
        case Some((line, col)) => s":${line + 1}:${col + 1}"
        case None              => ""
      }
      Doc.text(s"in file: $sourceName$suffix, package ${packageName.asString}")
    }

    def getMapSrc(pack: PackageName): (LocationMap, String) =
      sm.get(pack) match {
        case None        => (emptyLocMap, "<unknown source>")
        case Some(found) => found
      }
  }

  // These are the non-soundness diagnostics that `check` / `test`
  // may demote to warnings (`--warn`) or silence (`--lax`) during local
  // iteration. Everything else remains a hard correctness error.
  def isPostponable(err: PackageError): Boolean =
    err match {
      case _: PackageError.UnusedImport           => true
      case _: PackageError.UnusedLetError         => true
      case _: PackageError.UnusedLets             => true
      case _: PackageError.TodoUsage              => true
      case _: PackageError.RecursionLint          => true
      case _: PackageError.ExposesMismatch        => true
      case _: PackageError.ShadowedBindingTypeError =>
        true
      case PackageError.TotalityCheckError(
            _,
            _: TotalityCheck.UnreachableBranches[?]
          ) =>
        true
      case _ =>
        false
    }

  private val importWithRegionParser: P[
    (
        (Region, PackageName),
        NonEmptyList[(Region, ImportedName[Unit])]
    )
  ] = {
    import Parser.Combinators

    val pyimps = ImportedName.parser.region.itemsMaybeParens.map(_._2)

    (
      (P.string("from") ~ Parser.spaces).backtrack *> PackageName.parser.region <* Parser.spaces,
      P.string("import") *> Parser.spaces *> pyimps
    ).tupled
  }

  private def shiftedRegion(region: Region, amount: Int): Region =
    Region(region.start + amount, region.end + amount)

  private case class ImportRegions(
      packageRegion: Region,
      importedNames: NonEmptyList[(Region, ImportedName[Unit])]
  )

  private def findImportRegions(
      sourceMap: SourceMap,
      importingPackage: PackageName,
      importedPackage: PackageName
  ): Option[ImportRegions] = {
    val source = sourceMap.getMapSrc(importingPackage)._1.fromString

    var startAt = 0
    var result: Option[ImportRegions] = None
    while (startAt >= 0 && result.isEmpty) {
      val idx = source.indexOf("from", startAt)
      if (idx < 0) {
        startAt = -1
      } else {
        if (startsLineToken(source, idx)) {
          importWithRegionParser.parse(source.substring(idx)) match {
            case Right((_, ((packRegion, `importedPackage`), imports))) =>
              val shiftedImports =
                imports.map { case (region, imported) =>
                  (shiftedRegion(region, idx), imported)
                }
              result = Some(
                ImportRegions(
                  shiftedRegion(packRegion, idx),
                  shiftedImports
                )
              )
            case _ =>
              ()
          }
        }
        startAt = idx + 4
      }
    }

    result
  }

  private def startsLineToken(source: String, idx: Int): Boolean = {
    var cursor = idx - 1
    while (cursor >= 0 && {
      val c = source.charAt(cursor)
      c == ' ' || c == '\t'
    }) {
      cursor = cursor - 1
    }

    cursor < 0 || {
      val c = source.charAt(cursor)
      c == '\n' || c == '\r'
    }
  }

  private def findImportNameRegion(
      sourceMap: SourceMap,
      importingPackage: PackageName,
      importedPackage: PackageName,
      importedName: Identifier
  ): Option[Region] =
    findImportRegions(sourceMap, importingPackage, importedPackage)
      .flatMap(_.importedNames.toList.collectFirst {
        case (region, imported) if imported.originalName == importedName =>
          region
      })

  private def findImportPackageRegion(
      sourceMap: SourceMap,
      importingPackage: PackageName,
      importedPackage: PackageName
  ): Option[Region] =
    findImportRegions(sourceMap, importingPackage, importedPackage)
      .map(_.packageRegion)

  private def unknownImportPackageHint(pack: PackageName): Doc =
    Doc.text("Hint: add source containing package ") +
      quotedPackageName(pack) +
      Doc.text(
        " to --input/--input_dir, or include a dependency library with --pub_dep/--priv_dep. Also check for package-name typos."
      )

  private def unknownImportPackageTypoHint(
      sourceMap: SourceMap,
      importingPackage: PackageName,
      importedPackage: PackageName
  ): Doc = {
    val query = Identifier.Name(importedPackage.asString)
    val knownPackages =
      sourceMap.keysIterator
        .filterNot(pn => (pn == importingPackage) || (pn == importedPackage))
        .map { pn =>
          (Identifier.Name(pn.asString): Identifier, ())
        }
        .toList
    val suggestions =
      nearest(query, knownPackages, 3)
        .map { case (ident, _) => (ident, Some("package")) }

    didYouMeanDoc(suggestions)
  }

  case class UnknownExport[A](
      ex: ExportedName[A],
      in: PackageName,
      candidatesWithRegions: List[(Identifier.Bindable, Region)]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, sourceName) = sourceMap.getMapSrc(in)
      val header =
        s"in $sourceName unknown export ${ex.name.sourceCodeRepr}"
      val candidateMap: Map[Identifier, Region] =
        candidatesWithRegions.iterator.map { case (n, r) => (n: Identifier, r) }.toMap
      val candidates =
        nearest(ex.name, candidateMap, 3)
          .map { case (n, r) =>
            val pos = lm
              .toLineCol(r.start)
              .map { case (l, c) => s":${l + 1}:${c + 1}" }
              .getOrElse("")
            s"${n.sourceCodeRepr}$pos"
          }
      val candstr = candidates.mkString("\n\t", "\n\t", "\n")
      val suggestion =
        if (candidates.nonEmpty) "\n" + s"perhaps you meant:$candstr"
        else ""
      header + suggestion
    }
  }

  case class UncompiledExport[A](
      ex: ExportedName[A],
      in: PackageName
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (_, sourceName) = sourceMap.getMapSrc(in)
      s"in $sourceName cannot export ${ex.name.sourceCodeRepr} " +
        "because its definition did not compile"
    }
  }

  case class PrivateTypeEscape[A](
      ex: ExportedName[A],
      exType: Type,
      in: PackageName,
      privateType: Type.Const
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (_, sourceName) = sourceMap.getMapSrc(in)
      val pt = Type.TyConst(privateType)
      val tpeMap = showTypes(in, exType :: pt :: Nil)
      val first =
        s"in $sourceName export ${ex.name.sourceCodeRepr} of type ${tpeMap(exType).render(80)}"
      if (exType == (pt: Type)) {
        s"$first has an unexported (private) type."
      } else {
        s"$first references an unexported (private) type ${tpeMap(pt).render(80)}."
      }
    }
  }

  case class UnknownImportPackage[A, B, C](
      pack: PackageName,
      fromName: PackageName
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val region = findImportPackageRegion(sourceMap, fromName, pack)
      val (lm, _) = sourceMap.getMapSrc(fromName)
      val context =
        region.map { r =>
          lm.showRegion(r, 2, errColor).getOrElse(Doc.str(r.show))
        }
      val base =
        sourceMap.headLine(fromName, region) + Doc.hardLine +
          Doc.text("Unknown package ") + quotedPackageName(pack) +
          Doc.text(" in import.") +
          unknownImportPackageTypoHint(sourceMap, fromName, pack)
      (context match {
        case Some(ctx) =>
          base + Doc.hardLine + ctx + Doc.hardLine + unknownImportPackageHint(
            pack
          )
        case None =>
          base + Doc.hardLine + unknownImportPackageHint(pack)
      }).render(80)
    }
  }

  case class DuplicatedImport(
      inPackage: PackageName,
      duplicates: NonEmptyList[(PackageName, ImportedName[Unit])]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (_, sourceName) = sourceMap.getMapSrc(inPackage)
      val first =
        s"duplicate import in $sourceName package ${inPackage.asString}"

      duplicates
        .sortBy(_._2.localName)
        .toList
        .iterator
        .map { case (pack, imp) =>
          if (imp.isRenamed) {
            s"\tfrom ${pack.asString} import ${imp.originalName.sourceCodeRepr} as ${imp.localName.sourceCodeRepr}"
          } else {
            s"\tfrom ${pack.asString} import ${imp.originalName.sourceCodeRepr}"
          }
        }
        .mkString(first + "\n", "\n", "\n")
    }
  }

  // We could check if we forgot to export the name in the package and give that error
  case class UnknownImportName[A, B](
      in: PackageName,
      importedPackage: PackageName,
      letMap: Map[Identifier, Unit],
      iname: ImportedName[A],
      exports: List[ExportedName[B]]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val ipname = importedPackage

      val (_, sourceName) = sourceMap.getMapSrc(in)
      letMap
        .get(iname.originalName) match {
        case Some(_) =>
          s"in $sourceName package: ${ipname.asString} has ${iname.originalName.sourceCodeRepr} but it is not exported. Add to exports"
        case None =>
          val cands = nearest(iname.originalName, letMap, 3)
            .map { case (n, _) => n.sourceCodeRepr }

          val near =
            if (cands.nonEmpty) cands.mkString(" Nearest: ", ", ", "")
            else ""

          s"in $sourceName package: ${ipname.asString} does not have name ${iname.originalName.sourceCodeRepr}.$near"
      }
    }
  }

  case class UnknownImportFromInterface[A, B](
      in: PackageName,
      importedPackage: PackageName,
      exportNames: List[Identifier],
      iname: ImportedName[A],
      exports: List[ExportedName[B]]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val region =
        findImportNameRegion(sourceMap, in, importedPackage, iname.originalName)
      val (lm, _) = sourceMap.getMapSrc(in)
      val context =
        region.map { r =>
          lm.showRegion(r, 2, errColor).getOrElse(Doc.str(r.show))
        }

      val exportMap = exportNames.map(e => (e, ())).toMap

      val candidates =
        nearest(iname.originalName, exportMap, 3)
          .map(ident => Doc.text(ident._1.sourceCodeRepr))

      val near =
        if (candidates.isEmpty) {
          Doc.empty
        } else {
          Doc.text(" Nearest: ") +
            Doc
              .intercalate(Doc.text(",") + Doc.line, candidates)
              .nested(4)
              .grouped
        }

      val base =
        sourceMap.headLine(in, region) + Doc.hardLine + Doc.text(
          s"imported interface package ${importedPackage.asString} does not export name ${iname.originalName.sourceCodeRepr}."
        ) + near

      (context match {
        case Some(ctx) => base + Doc.hardLine + ctx
        case None      => base
      }).render(80)
    }
  }

  case class CircularDependency[A, B, C](
      from: PackageName,
      path: NonEmptyList[PackageName]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val packs = from :: (path.toList)
      val msg = packs.map { p =>
        val (_, src) = sourceMap.getMapSrc(p)
        s"${p.asString} in $src"
      }
      val tab = "\n\t"
      s"circular package dependency:\n${msg.mkString(tab)}"
    }
  }

  case class VarianceInferenceFailure(
      from: PackageName,
      failed: NonEmptyList[rankn.DefinedType[Unit]]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) =
      s"failed to infer variance in ${from.asString} of " + failed.toList
        .map(_.name.ident.sourceCodeRepr)
        .sorted
        .mkString(", ")
  }

  case class TypeErrorIn(
      tpeErr: Infer.Error,
      pack: PackageName,
      lets: List[(Identifier.Bindable, RecursionKind, Expr[Declaration])],
      externals: Map[Identifier.Bindable, (Type, Region)],
      letNameRegions: Map[Identifier.Bindable, Region],
      localTypeNames: Set[TypeName]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val renderCtx = TypeRenderer.Context(pack, localTypeNames)

      def contextDoc(region: Region): Doc =
        lm.showRegion(region, 2, errColor).getOrElse(Doc.str(region.show))

      def renderedTypeKey(tpe: Type): String =
        TypeRenderer.render(tpe, renderCtx, 80)

      def orient(
          left: (Type, Region),
          right: (Type, Region),
          direction: Infer.Error.Direction
      ): ((Type, Region), (Type, Region)) =
        direction match {
          case Infer.Error.Direction.ExpectLeft  => (left, right)
          case Infer.Error.Direction.ExpectRight => (right, left)
        }

      def baseMismatch(
          tpeErr: Infer.Error.TypeError
      ): Option[((Type, Region), (Type, Region), Infer.Error.Direction)] =
        tpeErr match {
          case Infer.Error.NotUnifiable(t0, t1, r0, r1, direction) =>
            Some(((t0, r0), (t1, r1), direction))
          case Infer.Error.SubsumptionCheckFailure(
                t0,
                t1,
                r0,
                r1,
                _,
                direction
              ) =>
            Some(((t0, r0), (t1, r1), direction))
          case Infer.Error.ContextualTypeError(_, direction, cause) =>
            baseMismatch(cause).map { case (left, right, causeDirection) =>
              val finalDirection =
                if (causeDirection == direction) causeDirection
                else direction
              (left, right, finalDirection)
            }
          case _ =>
            None
        }

      def expectedFound(
          tpeErr: Infer.Error.TypeError
      ): Option[((Type, Region), (Type, Region))] =
        baseMismatch(tpeErr).map { case (left, right, direction) =>
          orient(left, right, direction)
        }

      def mismatchEvidenceRegions(
          tpeErr: Infer.Error.Single
      ): List[Region] =
        tpeErr match {
          case te: Infer.Error.TypeError =>
            expectedFound(te)
              .map { case ((_, expectedRegion), (_, foundRegion)) =>
                if (expectedRegion === foundRegion) expectedRegion :: Nil
                else expectedRegion :: foundRegion :: Nil
              }
              .getOrElse(Nil)
          case _ =>
            Nil
        }

      def dedupKey(
          tpeErr: Infer.Error.Single
      ): Option[(String, Int, String, String)] =
        tpeErr match {
          case c @ Infer.Error.ContextualTypeError(site, _, _) =>
            val (siteKey, siteHash) =
              site match {
                case Infer.Error.MismatchSite.AppArg(
                      _,
                      _,
                      _,
                      _,
                      _,
                      functionRegion,
                      argumentRegion,
                      callRegion
                    ) =>
                  (
                    "context:app-arg",
                    (functionRegion, argumentRegion, callRegion).hashCode
                  )
                case Infer.Error.MismatchSite.MatchPattern(
                      _,
                      _,
                      _,
                      scrutineeRegion,
                      patternRegion
                    ) =>
                  (
                    "context:match-pattern",
                    (scrutineeRegion, patternRegion).hashCode
                  )
                case Infer.Error.MismatchSite.MatchBranchResult(
                      _,
                      _,
                      scrutineeRegion,
                      patternRegion,
                      branchRegion
                    ) =>
                  (
                    "context:match-branch-result",
                    (scrutineeRegion, patternRegion, branchRegion).hashCode
                  )
              }
            val (expectedKey, foundKey) =
              expectedFound(c)
                .map { case ((exp, _), (found, _)) =>
                  (renderedTypeKey(exp), renderedTypeKey(found))
                }
                .getOrElse(("", ""))
            Some((siteKey, siteHash, expectedKey, foundKey))
          case e @ Infer.Error.NotUnifiable(_, _, r0, r1, _) =>
            val (expectedKey, foundKey) =
              expectedFound(e)
                .map { case ((exp, _), (found, _)) =>
                  (renderedTypeKey(exp), renderedTypeKey(found))
                }
                .getOrElse(("", ""))
            Some(
              (
                "not-unifiable",
                math.min(r0.start, r1.start),
                expectedKey,
                foundKey
              )
            )
          case e @ Infer.Error.SubsumptionCheckFailure(_, _, r0, r1, _, _) =>
            val (expectedKey, foundKey) =
              expectedFound(e)
                .map { case ((exp, _), (found, _)) =>
                  (renderedTypeKey(exp), renderedTypeKey(found))
                }
                .getOrElse(("", ""))
            Some(
              (
                "subsume",
                math.min(r0.start, r1.start),
                expectedKey,
                foundKey
              )
            )
          case _ =>
            None
        }

      def dedupSingles(
          singles: List[Infer.Error.Single]
      ): List[(Infer.Error.Single, List[Region])] = {
        val keyToIdx = scala.collection.mutable.Map
          .empty[(String, Int, String, String), Int]
        val acc =
          scala.collection.mutable.ArrayBuffer
            .empty[(Infer.Error.Single, List[Region])]

        singles.foreach { single =>
          val evidence = mismatchEvidenceRegions(single)
          dedupKey(single) match {
            case Some(key) =>
              keyToIdx.get(key) match {
                case Some(idx) =>
                  val (keep, regions) = acc(idx)
                  acc.update(idx, (keep, regions ::: evidence))
                case None =>
                  keyToIdx.update(key, acc.size)
                  acc.append((single, evidence))
              }
            case None =>
              acc.append((single, evidence))
          }
        }

        acc.toList
      }

      def occurrenceDoc(label: String, count: Int): Doc =
        if (count > 1)
          Doc.hardLine + Doc.text(s"This unknown $label appears $count times.")
        else Doc.empty

      def kindHintDoc(label: String, tpe: Type): Option[Doc] =
        tpe match {
          case Type.TyMeta(m) =>
            val role =
              if (m.existential) "existential meta"
              else "meta"
            Some(
              Doc.text(s"$label has kind ") + Kind.toDoc(m.kind) +
                Doc.text(s" ($role)")
            )
          case Type.TyVar(sk: Type.Var.Skolem) =>
            Some(Doc.text(s"$label has kind ") + Kind.toDoc(sk.kind))
          case _ =>
            None
        }

      def extraTypeLayerHint(expectedType: Type, foundType: Type): Doc =
        foundType match {
          case Type.TyApply(_, arg) if arg.sameAs(expectedType) =>
            Doc.hardLine + Doc.text(
              "hint: found type is the expected type wrapped one extra time."
            )
          case _ =>
            Doc.empty
        }

      def guessedExtraLayerType(
          expectedType: Type,
          foundType: Type
      ): Option[Type] =
        (expectedType, foundType) match {
          case (expected @ Type.TyApply(expectedOn, _), Type.TyApply(foundOn, _))
              if Type.rootConst(expectedOn).nonEmpty &&
                Type.rootConst(foundOn).isEmpty =>
            Some(Type.TyApply(expectedOn, expected))
          case _ =>
            None
        }

      def evidenceDocOrDefault(
          evidenceRegions: List[Region],
          baselineRegions: List[Region],
          defaultDoc: Doc
      ): Doc = {
        val distinctEvidence = evidenceRegions.distinct.sortBy(_.start)
        val distinctBaseline = baselineRegions.distinct.sortBy(_.start)
        val extraEvidence = distinctEvidence.filterNot(distinctBaseline.contains)

        if (extraEvidence.nonEmpty) {
          val docs = (distinctBaseline ::: extraEvidence)
            .distinct
            .sortBy(_.start)
            .map(contextDoc)
          Doc.text("evidence sites:") + Doc.hardLine +
            Doc.intercalate(Doc.hardLine + Doc.hardLine, docs)
        } else {
          defaultDoc
        }
      }

      def isUseBeforeDef(name: Identifier, region: Region): Boolean =
        name match {
          case b: Identifier.Bindable =>
            letNameRegions.get(b).exists(_.start > region.start)
          case _ =>
            false
        }

      def singleToDoc(
          tpeErr: Infer.Error.Single,
          occurrences: Int,
          evidenceRegions: List[Region]
      ): Doc = {
        val (teMessage, region) = tpeErr match {
          case c @ Infer.Error.ContextualTypeError(site, _, cause) =>
            site match {
              case appSite: Infer.Error.MismatchSite.AppArg =>
                val expectedType = appSite.expectedArgType
                val expectedFromCause =
                  expectedFound(c)
                val expected =
                  expectedFromCause
                    .map(_._1)
                    .getOrElse((expectedType, appSite.functionRegion))
                val found =
                  expectedFromCause
                    .map(_._2)
                    .orElse {
                      baseMismatch(cause).flatMap {
                        case ((left, _), (right, rightRegion), _)
                            if (left == expectedType) && (right =!= expectedType) =>
                          Some((right, rightRegion))
                        case ((left, leftRegion), (right, _), _)
                            if (right == expectedType) && (left =!= expectedType) =>
                          Some((left, leftRegion))
                        case _ =>
                          None
                      }
                    }
                    .getOrElse((expectedType, appSite.argumentRegion))

                val tmap = showTypes(
                  pack,
                  List(expected._1, found._1, appSite.functionType),
                  localTypeNames
                )
                val fnLabel = appSite.functionName
                  .map { case (optPack, name) =>
                    optPack match {
                      case Some(pn) if pn =!= pack =>
                        s"${pn.asString}::${name.sourceCodeRepr}"
                      case _ =>
                        name.sourceCodeRepr
                    }
                  }
                  .getOrElse("function")
                val fnContext =
                  if (appSite.functionRegion =!= appSite.argumentRegion) {
                    Doc.hardLine + Doc.text("function site:") + Doc.hardLine +
                      contextDoc(appSite.functionRegion)
                  } else {
                    Doc.empty
                  }

                (
                  tmap.withUnknownTypes(
                  Doc.text(
                    s"type mismatch in call to $fnLabel, argument ${appSite.argIndex + 1} of ${appSite.argCount}:"
                  ) + Doc.hardLine +
                    Doc.text("expected: ") + tmap(expected._1) + Doc.hardLine +
                    Doc.text("found: ") + tmap(found._1) + Doc.hardLine +
                    Doc.text("function type: ") + tmap(appSite.functionType) +
                    Doc.hardLine + Doc.text("argument site:") + Doc.hardLine +
                    contextDoc(appSite.argumentRegion) + fnContext,
                  ),
                  Some(appSite.argumentRegion)
                )

              case branchSite: Infer.Error.MismatchSite.MatchBranchResult =>
                val expected = branchSite.expectedResultType
                val inferredFound =
                  branchSite.inferredResultType
                    .filterNot(_.sameAs(expected))
                    .map(_ -> branchSite.branchRegion)
                val foundFromCause =
                  expectedFound(c).map(_._2).orElse {
                    baseMismatch(cause).flatMap {
                      case ((left, leftRegion), (right, rightRegion), _) =>
                        if (!left.sameAs(expected)) Some((left, leftRegion))
                        else if (!right.sameAs(expected))
                          Some((right, rightRegion))
                        else None
                    }
                  }
                val found =
                  inferredFound
                    .orElse(foundFromCause)
                    .getOrElse((expected, branchSite.branchRegion))
                val guessedExtra =
                  guessedExtraLayerType(expected, found._1)

                val tmap = showTypes(
                  pack,
                  List(expected, found._1) ::: guessedExtra.toList,
                  localTypeNames
                )
                val patternContext =
                  if (branchSite.patternRegion =!= branchSite.branchRegion) {
                    Doc.hardLine + Doc.text("pattern site:") + Doc.hardLine +
                      contextDoc(branchSite.patternRegion)
                  } else {
                    Doc.empty
                  }
                val scrutineeContext =
                  if (
                    (branchSite.scrutineeRegion =!= branchSite.branchRegion) &&
                      (branchSite.scrutineeRegion =!= branchSite.patternRegion)
                  ) {
                    Doc.hardLine + Doc.text("scrutinee site:") +
                      Doc.hardLine +
                      contextDoc(branchSite.scrutineeRegion)
                  } else {
                    Doc.empty
                  }

                (
                  tmap.withUnknownTypes(
                    Doc.text("match branch result type mismatch:") +
                      Doc.hardLine +
                      Doc.text("expected branch type: ") + tmap(expected) +
                      Doc.hardLine +
                      Doc.text("found branch type: ") + tmap(found._1) +
                      extraTypeLayerHint(expected, found._1) +
                      guessedExtra.fold(Doc.empty) { extra =>
                        Doc.hardLine + Doc.text(
                          "hint: this may be one extra layer, for example "
                        ) + tmap(extra) + Doc.text(" instead of ") +
                          tmap(expected) + Doc.char('.')
                      } +
                      Doc.hardLine +
                      Doc.text("branch site:") + Doc.hardLine +
                      contextDoc(branchSite.branchRegion) +
                      patternContext +
                      scrutineeContext
                  ),
                  Some(branchSite.branchRegion)
                )

              case patSite: Infer.Error.MismatchSite.MatchPattern =>
                val tmap = showTypes(
                  pack,
                  List(
                    patSite.expectedScrutineeType,
                    patSite.foundPatternType
                  ),
                  localTypeNames
                )
                given Document[Type] =
                  Document.instance(t =>
                    TypeRenderer.document(t, renderCtx, 80)
                  )
                val patternDoc =
                  Pattern
                    .compiledDocument[Type]
                    .document(patSite.pattern)
                    .render(80)
                val scrutineeContext =
                  if (patSite.scrutineeRegion =!= patSite.patternRegion) {
                    Doc.hardLine + Doc.text("scrutinee site:") + Doc.hardLine +
                      contextDoc(patSite.scrutineeRegion)
                  } else {
                    Doc.empty
                  }

                (
                  tmap.withUnknownTypes(
                  Doc.text("pattern type mismatch:") + Doc.hardLine +
                    Doc.text("pattern: ") + Doc.text(
                      patternDoc
                    ) + Doc.hardLine +
                    Doc.text("expected scrutinee type: ") + tmap(
                      patSite.expectedScrutineeType
                    ) + Doc.hardLine +
                    Doc.text("found pattern type: ") + tmap(
                      patSite.foundPatternType
                    ) + Doc.hardLine +
                    Doc.text("pattern site:") + Doc.hardLine +
                    contextDoc(patSite.patternRegion) + scrutineeContext,
                  ),
                  Some(patSite.patternRegion)
                )
            }

          case Infer.Error.NotUnifiable(t0, t1, r0, r1, direction) =>
            val ((expectedType, expectedRegion), (foundType, foundRegion)) =
              orient((t0, r0), (t1, r1), direction)
            val context0 =
              if (expectedRegion === foundRegion)
                Doc.space // sometimes the region of the error is the same on right and left
              else {
                val m = contextDoc(expectedRegion)
                Doc.hardLine + m + Doc.hardLine
              }
            val context1 = contextDoc(foundRegion)

            val fnHint =
              (expectedType, foundType) match {
                case (
                      Type.RootConst(Type.FnType(_, leftSize)),
                      Type.RootConst(Type.FnType(_, rightSize))
                    ) =>
                  // both are functions
                  def args(n: Int) =
                    if (n == 1) "one argument" else s"$n arguments"
                  Doc.text(
                    s"hint: the first type is a function with ${args(leftSize)} and the second is a function with ${args(rightSize)}."
                  ) + Doc.hardLine
                case (Type.Fun(_, _), _) | (_, Type.Fun(_, _)) =>
                  Doc.text(
                    "hint: this often happens when you apply the wrong number of arguments to a function."
                  ) + Doc.hardLine
                case _ =>
                  Doc.empty
              }

            val tmap =
              showTypes(pack, List(expectedType, foundType), localTypeNames)
            val evidenceDoc = evidenceDocOrDefault(
              evidenceRegions,
              expectedRegion :: foundRegion :: Nil,
              context1
            )
            val doc = tmap.withUnknownTypes(
              Doc.text("type error: expected type ") + tmap(expectedType) +
                context0 + Doc.text("but found type ") + tmap(foundType) +
                Doc.hardLine + fnHint + evidenceDoc
            )
            (doc, Some(expectedRegion))

          case Infer.Error.VarNotInScope((_, name), scope, region) =>
            val ctx = contextDoc(region)

            val qname = "\"" + name.sourceCodeRepr + "\""
            val laterTopLevelDef =
              name match {
                case b: Identifier.Bindable =>
                  letNameRegions.get(b).filter(_.start > region.start)
                case _ =>
                  None
              }

            laterTopLevelDef match {
              case Some(defRegion) =>
                val defPos = lm
                  .toLineCol(defRegion.start)
                  .map { case (line, col) => s"${line + 1}:${col + 1}" }
                  .getOrElse(defRegion.show)
                val defCtx = contextDoc(defRegion)

                (
                  Doc.text("name ") + Doc.text(qname) + Doc.text(
                    " is used before it is defined."
                  ) + Doc.hardLine +
                    Doc.text(
                      s"this use site uses ${name.sourceCodeRepr}, but ${name.sourceCodeRepr} is defined later in this file at $defPos."
                    ) + Doc.hardLine +
                    Doc.text(
                      s"move ${name.sourceCodeRepr} before its first use site."
                    ) + Doc.hardLine +
                    Doc.text("Use site:") + Doc.hardLine + ctx + Doc.hardLine +
                    Doc.text("Definition site:") + Doc.hardLine + defCtx,
                  Some(region)
                )
              case None =>
                val inScopeCandidates = scope.iterator.map { case ((p, n), _) =>
                  val pri =
                    p match {
                      case None => NameSuggestion.ScopePriority.Local
                      case Some(pn) if pn == pack =>
                        NameSuggestion.ScopePriority.SamePackage
                      case Some(_) => NameSuggestion.ScopePriority.Imported
                    }
                  NameSuggestion.Candidate(n, pri, pri)
                }
                val letCandidates = lets.iterator.map { case (n, _, _) =>
                  NameSuggestion.Candidate(
                    n,
                    NameSuggestion.ScopePriority.Local,
                    NameSuggestion.ScopePriority.Local
                  )
                }
                val allCandidates =
                  inScopeCandidates.toList ::: letCandidates.toList
                val candidates = NameSuggestion
                  .nearest(name, allCandidates, 3)
                  .map { cand =>
                    val label =
                      cand.value match {
                        case NameSuggestion.ScopePriority.Local |
                            NameSuggestion.ScopePriority.SamePackage =>
                          Some("local value")
                        case NameSuggestion.ScopePriority.Imported =>
                          None
                      }
                    (cand.ident, label)
                  }
                (
                  Doc.text("Unknown name ") + quoted(name) + Doc.char('.') +
                    didYouMeanDoc(candidates) +
                    unknownOperatorHint(name, region, lets) + occurrenceDoc(
                      "name",
                      occurrences
                    ) + checkModeTodoHint(name) + Doc.hardLine + ctx,
                  Some(region)
                )
            }

          case Infer.Error.SubsumptionCheckFailure(
                t0,
                t1,
                r0,
                r1,
                _,
                direction
              ) =>
            val ((expectedType, expectedRegion), (foundType, foundRegion)) =
              orient((t0, r0), (t1, r1), direction)
            val context0 =
              if (foundRegion === expectedRegion)
                Doc.space // sometimes the region of the error is the same on right and left
              else {
                val m = contextDoc(foundRegion)
                Doc.hardLine + m + Doc.hardLine
              }
            val context1 = contextDoc(expectedRegion)

            val tmap =
              showTypes(pack, List(expectedType, foundType), localTypeNames)
            val evidenceDoc = evidenceDocOrDefault(
              evidenceRegions,
              foundRegion :: expectedRegion :: Nil,
              context1
            )
            val kindHints = List(
              kindHintDoc("found type", foundType),
              kindHintDoc("expected type", expectedType)
            ).flatten
            val kindHintSection =
              if (kindHints.isEmpty) Doc.empty
              else Doc.hardLine + Doc.intercalate(Doc.hardLine, kindHints)
            val doc = tmap.withUnknownTypes(
              Doc.text("type ") + tmap(foundType) + context0 +
              Doc.text("does not subsume expected type ") + tmap(
                expectedType
              ) + Doc.hardLine +
              evidenceDoc +
              kindHintSection
            )

            (doc, Some(foundRegion))

          case uc @ Infer.Error.UnknownConstructor((_, n), region, _) =>
            val near = NameSuggestion
              .nearest(
                n,
                uc.knownConstructors.map { case (p, c) =>
                  val pri =
                    if (p == pack) NameSuggestion.ScopePriority.SamePackage
                    else NameSuggestion.ScopePriority.Imported
                  NameSuggestion.Candidate(c, c, pri)
                },
                3
              )
              .map(_.value)

            val context = contextDoc(region)

            val doc =
              Doc.text("Unknown constructor ") + quoted(n) + Doc.char('.') +
                nearestConstructorsDoc(near) + occurrenceDoc(
                  "constructor",
                  occurrences
                ) + Doc.hardLine + context
            (doc, Some(region))

          case Infer.Error.KindCannotTyApply(applied, region) =>
            val tmap = showTypes(pack, applied :: Nil, localTypeNames)
            val context = contextDoc(region)
            val doc = tmap.withUnknownTypes(
              Doc.text("kind error: for kind of the left of ") +
              tmap(applied) + Doc.text(
                " is *. Cannot apply to kind *."
              ) + Doc.hardLine +
              context
            )

            (doc, Some(region))

          case Infer.Error.KindExpectedType(tpe, kind, region) =>
            val tmap = showTypes(pack, tpe :: Nil, localTypeNames)
            val context = contextDoc(region)
            val doc = tmap.withUnknownTypes(
              Doc.text("expected type ") +
              tmap(tpe) + Doc.text(
                " to have kind *, which is to say be a valid value, but it is kind "
              ) + Kind.toDoc(kind) + Doc.hardLine +
              context
            )

            (doc, Some(region))

          case Infer.Error.KindInvalidApply(applied, leftK, rightK, region) =>
            val leftT = applied.on
            val rightT = applied.arg
            val tmap = showTypes(
              pack,
              applied :: leftT :: rightT :: Nil,
              localTypeNames
            )
            val context = contextDoc(region)
            val doc = tmap.withUnknownTypes(
              Doc.text("kind error: ") + Doc.text("the type: ") + tmap(
              applied
            ) +
              Doc.text(" is invalid because the left ") + tmap(leftT) + Doc
                .text(" has kind ") + Kind.toDoc(leftK) +
              Doc.text(" and the right ") + tmap(rightT) + Doc.text(
                " has kind "
              ) + Kind.toDoc(rightK) +
              Doc.text(s" but left cannot accept the kind of the right:") +
              Doc.hardLine +
              context
            )

            (doc, Some(region))

          case Infer.Error.KindMismatch(
                meta,
                metaK,
                rightT,
                rightK,
                metaR,
                rightR
              ) =>
            val tmap = showTypes(pack, meta :: rightT :: Nil, localTypeNames)
            val context0 = contextDoc(metaR)
            val context1 =
              if (metaR =!= rightR) {
                Doc.text(" at: ") + Doc.hardLine +
                  contextDoc(rightR) +
                  Doc.hardLine
              } else {
                Doc.empty
              }

            val doc = tmap.withUnknownTypes(
              Doc.text("kind error: ") + Doc.text("the type: ") + tmap(meta) +
                Doc.text(" of kind: ") + Kind.toDoc(metaK) + Doc.text(
                  " at: "
                ) + Doc.hardLine +
                context0 + Doc.hardLine + Doc.hardLine +
                Doc.text("cannot be unified with the type ") + tmap(rightT) +
                Doc.text(" of kind: ") + Kind.toDoc(rightK) + context1 +
                Doc.hardLine +
                Doc.text("because the first kind does not subsume the second.")
            )

            (doc, Some(metaR))

          case Infer.Error.UnexpectedMeta(meta, in, metaR, rightR) =>
            val tymeta = Type.TyMeta(meta)
            val tmap = showTypes(pack, tymeta :: in :: Nil, localTypeNames)
            val context0 = contextDoc(metaR)
            val context1 =
              if (metaR =!= rightR) {
                Doc.text(" at: ") + Doc.hardLine +
                  contextDoc(rightR) +
                  Doc.hardLine
              } else {
                Doc.empty
              }

            val doc = tmap.withUnknownTypes(
              Doc.text("Unexpected unknown: the type: ") + tmap(tymeta) +
                Doc.text(" of kind: ") + Kind.toDoc(meta.kind) + Doc.text(
                  " at: "
                ) + Doc.hardLine +
                context0 + Doc.hardLine + Doc.hardLine +
                Doc.text("inside the type ") + tmap(in) + context1 +
                Doc.hardLine +
                Doc.text(
                  "this sometimes happens when a function arg has been omitted, or an illegal recursive type or function."
                )
            )

            (doc, Some(metaR))

          case Infer.Error.ExistentialEscape(escaped, into, region) =>
            val tmap = showTypes(pack, into :: escaped.toList, localTypeNames)
            val context = contextDoc(region)
            val hidden =
              Doc.intercalate(Doc.text(", "), escaped.toList.map(tmap(_)))

            (
              tmap.withUnknownTypes(
                Doc.text("the hidden type ") + hidden + Doc.text(
                  " of an existential value unpacked here would escape into the type "
                ) + tmap(into) + Doc.char('.') + Doc.hardLine +
                  Doc.text(
                    "Each of the values unpacked here, such as one per call of a function or one per item of a list, can hide a different type, so no one type outside can name it."
                  ) + Doc.hardLine + context
              ),
              Some(region)
            )

          case Infer.Error.HiddenTypeCycle(hidden, meta, region) =>
            val tymeta = Type.TyMeta(meta)
            val tmap = showTypes(pack, tymeta :: hidden.toList, localTypeNames)
            val context = contextDoc(region)
            val hiddenDoc =
              Doc.intercalate(Doc.text(", "), hidden.toList.map(tmap(_)))

            (
              tmap.withUnknownTypes(
                Doc.text("the type ") + tmap(tymeta) +
                  Doc.text(" would be the hidden type ") + hiddenDoc +
                  Doc.text(" of an existential value whose own type depends on it.") +
                  Doc.hardLine +
                  Doc.text(
                    "A type chosen for a forall is chosen before the value it gives hides its type, so it can't be that hidden type."
                  ) + Doc.hardLine + context
              ),
              Some(region)
            )

          case Infer.Error.NotPolymorphicEnough(tpe, _, _, region) =>
            val tmap = showTypes(pack, tpe :: Nil, localTypeNames)
            val context = contextDoc(region)

            (
              tmap.withUnknownTypes(
              Doc.text("the type ") + tmap(tpe) + Doc.text(
                " is not polymorphic enough"
              ) + Doc.hardLine + context,
              ),
              Some(region)
            )

          case Infer.Error.ConstructorArityMismatch(
                (optPack, cons),
                expectedArity,
                foundArity,
                region
              ) =>
            def args(n: Int) =
              if (n == 0) "no arguments"
              else if (n == 1) "one argument"
              else s"$n arguments"

            val constructorName =
              optPack match {
                case Some(pn) if pn =!= pack =>
                  s"${pn.asString}::${cons.sourceCodeRepr}"
                case _ =>
                  cons.sourceCodeRepr
              }

            (
              Doc.text(
                s"$constructorName is a constructor that takes ${args(expectedArity)}, but this call passes ${args(foundArity)}."
              ) + Doc.hardLine + contextDoc(region),
              Some(region)
            )

          case Infer.Error.ArityMismatch(leftA, leftR, rightA, rightR) =>
            val context0 = contextDoc(leftR)
            val context1 =
              if (leftR =!= rightR) {
                Doc.text(" at: ") + Doc.hardLine + contextDoc(rightR)
              } else {
                Doc.empty
              }

            def args(n: Int) =
              if (n == 1) "one argument" else s"$n arguments"

            (
              Doc.text(
                s"function with ${args(leftA)} at:"
              ) + Doc.hardLine + context0 +
                Doc.text(
                  s" does not match function with ${args(rightA)}"
                ) + context1,
              Some(leftR)
            )

          case Infer.Error.ArityTooLarge(found, max, region) =>
            val context = contextDoc(region)

            (
              Doc.text(
                s"function with $found arguments is too large. Maximum function argument count is $max."
              ) + Doc.hardLine + context,
              Some(region)
            )

          case Infer.Error.UnexpectedBound(bound, _, reg, _) =>
            val tyvar = Type.TyVar(bound)
            val tmap = showTypes(pack, tyvar :: Nil, localTypeNames)
            val context = contextDoc(reg)

            (
              Doc.text("unexpected bound: ") + tmap(
                tyvar
              ) + Doc.hardLine + context,
              Some(reg)
            )

          case Infer.Error.UnionPatternBindMismatch(_, names, region) =>
            val context = contextDoc(region)

            val uniqueSets = graph.Tree.distinctBy(names)(_.toSet)
            val uniqs = Doc.intercalate(
              Doc.char(',') + Doc.line,
              uniqueSets.toList.map { names =>
                Doc.text(
                  names.iterator.map(_.sourceCodeRepr).mkString("[", ", ", "]")
                )
              }
            )
            (
              Doc.text("not all union elements bind the same names: ") +
                (Doc.line + uniqs + context).nested(4).grouped,
              Some(region)
            )

          case Infer.Error.UnknownDefined(const, reg) =>
            val context = contextDoc(reg)

            (
              Doc.text(
                s"Use of unimported type. Add `from ${const.packageName.asString} import ${const.name.ident.sourceCodeRepr}`"
              ) + Doc.hardLine + context,
              Some(reg)
            )

          case ie: Infer.Error.InternalError =>
            val context = contextDoc(ie.region)
            (Doc.text(ie.message) + Doc.hardLine + context, Some(ie.region))

        }
        val h = sourceMap.headLine(pack, region)
        h + Doc.hardLine + teMessage
      }

      def aggregateSingles(
          errs: List[(Infer.Error.Single, List[Region])]
      ): List[(Infer.Error.Single, Int, List[Region])] = {
        val bldr = scala.collection.mutable.ArrayBuffer
          .empty[(Infer.Error.Single, Int, List[Region])]
        type AggregateSingleKey =
          Either[(Int, Identifier), (Type.Const.Defined, Region)]
        val indexOfKey =
          scala.collection.mutable.Map.empty[AggregateSingleKey, Int]

        def add(err: Infer.Error.Single, evidence: List[Region]): Unit =
          bldr.append((err, 1, evidence))

        errs.foreach { case (err, evidence) =>
          val keyOpt =
            err match {
              case Infer.Error.VarNotInScope((_, n), _, region)
                  if !isUseBeforeDef(n, region) =>
                Some(Left((0, n)))
              case Infer.Error.UnknownConstructor((_, n), _, _) =>
                Some(Left((1, n)))
              case Infer.Error.UnknownDefined(const, region) =>
                Some(Right((const, region)))
              case _ =>
                None
            }

          keyOpt match {
            case Some(key) =>
              indexOfKey.get(key) match {
                case Some(idx) =>
                  val (first, count, currentEvidence) = bldr(idx)
                  bldr.update(
                    idx,
                    (first, count + 1, currentEvidence ::: evidence)
                  )
                case None =>
                  indexOfKey.update(key, bldr.size)
                  add(err, evidence)
              }
            case None =>
              add(err, evidence)
          }
        }
        bldr.toList
      }

      val finalDoc = tpeErr match {
        case s: Infer.Error.Single =>
          singleToDoc(
            s,
            occurrences = 1,
            evidenceRegions = mismatchEvidenceRegions(s)
          )
        case c @ Infer.Error.Combine(_, _) =>
          val twoLines = Doc.hardLine + Doc.hardLine
          aggregateSingles(dedupSingles(c.flatten.iterator.toList))
            .map { case (single, occurrences, evidenceRegions) =>
              singleToDoc(single, occurrences, evidenceRegions)
            }
            .reduce((a, b) => a + (twoLines + b))
      }
      finalDoc.render(80)
    }
  }

  case class SourceConverterErrorsIn(
      region: Region,
      errs: NonEmptyList[SourceConverter.Error],
      pack: PackageName
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val context =
        lm.showRegion(region, 2, errColor)
          .getOrElse(
            Doc.str(region.show)
          ) // we should highlight the whole region
      val headDoc = sourceMap.headLine(pack, Some(region))

      val (missing, notMissing) = errs.toList.partitionMap {
        case ma: SourceConverter.MissingArg => Left(ma)
        case notMa                          => Right(notMa)
      }
      val mdocs = missing
        .groupBy(ma => (ma.name, ma.syntax))
        .toList
        .sortBy { case ((name, _), _) => name }
        .map { case ((_, syn), mas) =>
          val allMissing = mas.map(_.missing)

          val missingDoc = Doc.intercalate(
            Doc.comma + Doc.space,
            allMissing.sorted.map(m => Doc.text(m.sourceCodeRepr))
          )

          val fieldStr =
            if (allMissing.lengthCompare(1) == 0) "field" else "fields"

          val hint =
            syn match {
              case SourceConverter.ConstructorSyntax.Pat(_) =>
                Doc.line + Doc.text(
                  "if you want to ignore those fields, add a ... to signify ignoring missing."
                )
              case _ =>
                // we can't ignore fields when constructing
                Doc.empty
            }
          (Doc.text(s"missing $fieldStr: ") + missingDoc + Doc.line + Doc.text(
            "in"
          ) +
            Doc.line + syn.toDoc + hint).nested(4)
        }

      val mdoc = Doc.intercalate(Doc.hardLine, mdocs)
      val notMDoc = Doc.intercalate(
        Doc.hardLine,
        notMissing.map(se => Doc.text(se.message))
      )
      val msg = if (missing.nonEmpty) {
        if (notMissing.nonEmpty) {
          mdoc + Doc.hardLine + notMDoc
        } else mdoc
      } else {
        notMDoc
      }

      val doc = headDoc + Doc.hardLine + msg + Doc.hardLine + context

      doc.render(80)
    }
  }

  case class TotalityCheckError[A: HasRegion](
      pack: PackageName,
      err: TotalityCheck.ExprError[A]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val region = HasRegion.region(err.matchExpr.tag)
      val context1 =
        lm.showRegion(region, 2, errColor)
          .getOrElse(Doc.str(region.show)) // we should highlight the whole region
      val teMessage = err match {
        case TotalityCheck.NonTotalMatch(_, missing) =>
          val allTypes = missing
            .traverse(_.traverseType(t => Writer(Chain.one(t), ())))
            .run
            ._1
            .toList
            .distinct
          val showT = showTypes(pack, allTypes)

          given Document[Type] = Document.instance(showT)
          val doc = Pattern.compiledDocument[Type]
          val guardHint =
            if (err.matchExpr.branches.exists(_.guard.nonEmpty)) {
              Doc.hardLine + Doc.text(
                "guarded branches do not count toward totality; add an unguarded fallback case"
              )
            } else Doc.empty

          Doc.text("non-total match, missing: ") +
            (Doc.intercalate(
              Doc.char(',') + Doc.lineOrSpace,
              missing.toList.map(doc.document(_))
            )) + guardHint
        case TotalityCheck.UnreachableBranches(_, unreachableBranches) =>
          val allTypes = unreachableBranches
            .traverse(_.traverseType(t => Writer(Chain.one(t), ())))
            .run
            ._1
            .toList
            .distinct
          val showT = showTypes(pack, allTypes)

          given Document[Type] = Document.instance(showT)
          val doc = Pattern.compiledDocument[Type]

          Doc.text("unreachable branches: ") +
            (Doc.intercalate(
              Doc.char(',') + Doc.lineOrSpace,
              unreachableBranches.toList.map(doc.document(_))
            ))
        case TotalityCheck.MatchesAlwaysTrue(matchExpr) =>
          val scrutineeType = matchExpr.arg.getType
          val showT = showTypes(pack, scrutineeType :: Nil)

          given Document[Type] = Document.instance(showT)

          matchExpr.tag match {
            case Declaration.Matches(_, pattern, None) =>
              Doc.text("`matches` pattern covers all values of type ") +
                Document[Type].document(scrutineeType) +
                Doc.text(", so this expression is always `True`:") +
                Doc.hardLine +
                Document[Pattern.Parsed].document(pattern) +
                Doc.hardLine +
                Doc.text(
                  "use explicit equality if comparison was intended, or a more specific pattern."
                )
            case _ =>
              Doc.text("`matches` expression is always `True`")
          }
        case TotalityCheck.InvalidPattern(_, err) =>
          import TotalityCheck._
          err match {
            case ArityMismatch((_, n), _, _, exp, found) =>
              Doc.text(
                s"arity mismatch: ${n.sourceCodeRepr} expected $exp parameters, found $found"
              )
            case UnknownConstructor((_, n), _, env) =>
              val near = NameSuggestion
                .nearest(
                  n,
                  env.typeConstructors.keysIterator.map { case (p, c) =>
                    val pri =
                      if (p == pack) NameSuggestion.ScopePriority.SamePackage
                      else NameSuggestion.ScopePriority.Imported
                    NameSuggestion.Candidate(c, c, pri)
                  }.toList,
                  3
                )
                .map(_.value)
              Doc.text("Unknown constructor ") + quoted(n) + Doc.char('.') +
                nearestConstructorsDoc(near)
            case InvalidStrPat(pat, _) =>
              Doc.text(s"invalid string pattern: ") +
                Document[Pattern.Parsed].document(pat) +
                Doc.text(" (adjacent string bindings aren't allowed)")
            case MultipleSplicesInPattern(_, _) =>
              // TODO: get printing of compiled patterns working well (https://github.com/johnynek/bosatsu/issues/4)
              // val docp = Document[Pattern.Parsed].document(Pattern.ListPat(pat)) +
              Doc.text(
                "multiple splices in pattern, only one per match allowed"
              )
          }
      }
      val prefix = sourceMap.headLine(pack, Some(region))
      val doc = prefix + Doc.hardLine +
        context1 + Doc.hardLine + teMessage

      doc.render(80)
    }
  }

  private def unusedValueMessage(
      pack: PackageName,
      errs: NonEmptyList[(Identifier.Bindable, Region)],
      sourceMap: Map[PackageName, (LocationMap, String)],
      errColor: Colorize,
      hints: List[String]
  ): String = {
    val (lm, _) = sourceMap.getMapSrc(pack)
    val sorted = errs.sortBy(_._2)
    val unusedDocs = sorted.map { case (bn, region) =>
      val rdoc = lm
        .showRegion(region, 2, errColor)
        .getOrElse(Doc.str(region.show)) // we should highlight the whole region
      val message = Doc.text(s"unused value '${bn.sourceCodeRepr}'")
      message + Doc.hardLine + rdoc
    }

    val maybeCount =
      if (sorted.tail.isEmpty) None
      else Some(Doc.text(s"found ${sorted.length} unused values."))

    val maybeHints =
      if (hints.isEmpty) None
      else {
        Some(
          Doc.text("How to resolve:") + Doc.hardLine +
            Doc.intercalate(
              Doc.hardLine,
              hints.map { hint =>
                Doc.text(s"- $hint")
              }
            )
        )
      }

    val bodyBlocks = unusedDocs.toList ::: List(maybeCount, maybeHints).flatten
    val line2 = Doc.hardLine + Doc.hardLine
    val packDoc = sourceMap.headLine(pack, Some(sorted.head._2))
    (packDoc + (line2 + Doc.intercalate(line2, bodyBlocks)).nested(2))
      .render(80)
  }

  private def todoUsageMessage(
      pack: PackageName,
      regions: NonEmptyList[Region],
      sourceMap: Map[PackageName, (LocationMap, String)],
      errColor: Colorize
  ): String = {
    val (lm, _) = sourceMap.getMapSrc(pack)
    val sorted = regions.toList.distinct.sorted
    val occurrenceDocs = sorted.map { region =>
      val context = lm
        .showRegion(region, 2, errColor)
        .getOrElse(Doc.str(region.show))
      Doc.text("temporary `todo` placeholder used here") +
        Doc.hardLine +
        context
    }

    val countDoc =
      if (sorted.tail.isEmpty) None
      else Some(Doc.text(s"found ${sorted.length} `todo` placeholders."))

    val hintDoc =
      Doc.text("How to resolve:") +
        Doc.hardLine +
        Doc.intercalate(
          Doc.hardLine,
          List(
            Doc.text("- replace each `todo` with the real implementation"),
            Doc.text(
              "- keep using `check --warn` or `check --lax` only while iterating"
            ),
            Doc.text(
              "- remove all `todo` calls before strict `tool check` / `check` or any emit/run command"
            )
          )
        )

    val line2 = Doc.hardLine + Doc.hardLine
    val packDoc = sourceMap.headLine(pack, Some(sorted.head))
    val intro =
      Doc.text(
        "`todo` is a temporary placeholder. It is only accepted during relaxed `check` runs."
      )

    (packDoc + (line2 + Doc.intercalate(
      line2,
      intro :: occurrenceDocs ::: List(countDoc, Some(hintDoc)).flatten
    )).nested(2)).render(80)
  }

  case class UnusedLetError(
      pack: PackageName,
      errs: NonEmptyList[(Identifier.Bindable, Region)]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) =
      unusedValueMessage(
        pack,
        errs,
        sourceMap,
        errColor,
        List(
          "use the value in an expression that contributes to the result",
          "if intentional, ignore it with `_` (for example: `_ = <expr>`)"
        )
      )
  }

  // Matchless and codegen rewrite Bosatsu/Num/Int64 intrinsics by name, so
  // a source package with that name must match the core declarations.
  case class Int64IntrinsicMismatch(mismatch: Int64Intrinsics.Mismatch)
      extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) =
      (sourceMap.headLine(Int64Intrinsics.packageName, None) +
        Doc.hardLine + Doc.text(mismatch.message)).render(80)
  }

  case class TodoUsage(
      pack: PackageName,
      regions: NonEmptyList[Region]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) =
      todoUsageMessage(pack, regions, sourceMap, errColor)
  }

  case class RecursionError(
      pack: PackageName,
      err: RecursionCheck.Error
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val ctx = lm
        .showRegion(err.region, 2, errColor)
        .getOrElse(Doc.str(err.region.show)) // we should highlight the whole region
      val errMessage = err.message
      // TODO use the sourceMap/regions in RecursionError (https://github.com/johnynek/bosatsu/issues/4)
      val packDoc = sourceMap.headLine(pack, Some(err.region))
      val doc = packDoc + Doc.hardLine + Doc.text(errMessage) +
        Doc.hardLine + ctx + Doc.hardLine

      doc.render(80)
    }
  }

  case class RecursionLint(
      pack: PackageName,
      lint: RecursionCheck.Lint
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val ctx = lm
        .showRegion(lint.region, 2, errColor)
        .getOrElse(Doc.str(lint.region.show))
      val packDoc = sourceMap.headLine(pack, Some(lint.region))
      val doc = packDoc + Doc.hardLine + Doc.text(lint.message) +
        Doc.hardLine + ctx + Doc.hardLine

      doc.render(80)
    }
  }

  case class ShadowedBindingTypeError(
      pack: PackageName,
      err: ShadowedBindingTypeCheck.Error,
      localTypeNames: Set[TypeName] = Set.empty
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val current = err.current
      val previous = err.previous
      val tmap = showTypes(
        pack,
        List(previous.tpe, current.tpe),
        localTypeNames
      )
      val currentContext = lm
        .showRegion(current.region, 2, errColor)
        .getOrElse(Doc.str(current.region.show))
      val previousContext = lm
        .showRegion(previous.region, 2, errColor)
        .getOrElse(Doc.str(previous.region.show))
      val prefix = sourceMap.headLine(pack, Some(current.region))
      val doc =
        prefix + Doc.hardLine +
          Doc.text("shadowed binding ") +
          quoted(err.name) +
          Doc.text(" changes type.") + Doc.hardLine +
          Doc.text("previous type: ") + tmap(previous.tpe) + Doc.hardLine +
          Doc.text("current type: ") + tmap(current.tpe) + Doc.hardLine +
          Doc.text("previous binding site: ") + Doc.text(previous.site.label) +
          Doc.hardLine +
          Doc.text("current binding site: ") + Doc.text(current.site.label) +
          Doc.hardLine +
          Doc.text(
            "hint: rename the binding or keep the same type when shadowing."
          ) +
          Doc.hardLine +
          Doc.text("previous binding context:") +
          Doc.hardLine +
          previousContext +
          Doc.hardLine +
          Doc.text("current binding context:") +
          Doc.hardLine +
          currentContext

      doc.render(80)
    }
  }

  case class DuplicatedPackageError(
      dups: NonEmptyMap[PackageName, (String, NonEmptyList[String])]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val packDoc = Doc.text("package ")
      val dupInDoc = Doc.text(" duplicated in ")
      val dupMessages = dups.toSortedMap
        .map { case (pname, (one, nelist)) =>
          val dupsrcs = Doc
            .intercalate(
              Doc.comma + Doc.lineOrSpace,
              (one :: nelist.toList).sorted
                .map(Doc.text(_))
            )
            .nested(4)
          packDoc + Doc.text(pname.asString) + dupInDoc + dupsrcs
        }

      Doc.intercalate(Doc.line, dupMessages).render(80)
    }
  }

  case class DuplicateExposes(
      pack: PackageName,
      declarations: NonEmptyList[List[PackageName]]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val prefix = sourceMap.headLine(pack, None)
      val declCount = declarations.length
      val renderedDecls =
        declarations.toList.flatMap(exposesLineDoc)
      val body =
        Doc.text("at most one `exposes` declaration is allowed, but found ") +
          Doc.text(declCount.toString) +
          Doc.text(" declarations.") +
          (
            if (renderedDecls.isEmpty) Doc.empty
            else
              Doc.hardLine +
                Doc.text("keep exactly one of:") +
                Doc.hardLine +
                Doc
                  .intercalate(
                    Doc.hardLine,
                    renderedDecls
                  )
                  .nested(2)
          )

      (prefix + Doc.hardLine + body).render(80)
    }
  }

  case class ExposesMismatch(
      pack: PackageName,
      declared: List[PackageName],
      actual: List[PackageName],
      missingCauses: Map[PackageName, NonEmptyList[String]]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val prefix = sourceMap.headLine(pack, None)
      val (lm, _) = sourceMap.getMapSrc(pack)
      val missing = actual.filterNot(declared.toSet)
      val extra = declared.filterNot(actual.toSet)
      val declaredDoc =
        declaredExposesRegion(lm.fromString)
          .flatMap(lm.showRegion(_, 0, errColor))
          .getOrElse {
            exposesLineDoc(declared).getOrElse(
              Doc.text("no `exposes` declaration found.")
            )
          }
      val fixDoc =
        if (actual.isEmpty)
          Doc.text("omit `exposes` (equivalent to `exposes ()`).")
        else
          canonicalExposesLineDoc(actual).get + Doc.char('.')

      val missingDoc =
        NonEmptyList.fromList(missing).map { missingNel =>
          val lines = missingNel.toList.flatMap { dep =>
            missingCauses.get(dep).map { exports =>
              val exportWord =
                if (exports.tail.isEmpty) "export" else "exports"
              val exportDocs =
                exports.toList.map(name =>
                  Doc.char('`') + Doc.text(name) + Doc.char('`')
                )

              Doc.text(dep.asString) + Doc.text(" escapes via ") +
                Doc.text(exportWord) + Doc.space +
                Doc
                  .intercalate(Doc.text(",") + Doc.lineOrSpace, exportDocs)
                  .grouped
            }
          }

          sectionDoc(
            "missing declarations:",
            Doc.intercalate(Doc.hardLine, lines)
          )
        }

      val extraDoc =
        NonEmptyList
          .fromList(extra)
          .map(extraNel =>
            sectionDoc("extra declarations:", exposesSetDoc(extraNel.toList))
          )

      val sections =
        List(
          Some(sectionDoc("declared here:", declaredDoc)),
          Some(sectionDoc("canonical fix:", fixDoc)),
          missingDoc,
          extraDoc
        ).flatten

      val body =
        Doc.intercalate(
          Doc.hardLine + Doc.hardLine,
          Doc.text("declared `exposes` does not match the exported API.") ::
            sections
        )

      (prefix + Doc.hardLine + body).render(80)
    }
  }

  private def varianceDoc(v: Variance): Doc =
    Doc.text(
      v match {
        case Variance.Covariant     => "covariant (+)"
        case Variance.Contravariant => "contravariant (-)"
        case Variance.Invariant     => "invariant"
        case Variance.Phantom       => "phantom"
      }
    )

  private def inferredVariance(
      varianceId: Long,
      constraints: LongMap[NonEmptyList[KindFormula.Constraint]],
      existing: LongMap[Variance]
  ): Option[(Variance, Option[KindFormula.Constraint])] = {
    val fixedByConstraint: List[(Variance, KindFormula.Constraint)] =
      constraints
        .get(varianceId)
        .map(_.toList)
        .getOrElse(Nil)
        .collect {
          case c @ KindFormula.Constraint.DeclaredParam(_, kindArg) =>
            (kindArg.variance, c: KindFormula.Constraint)
          case c @ KindFormula.Constraint.DeclaredType(_, _, _, _, kindArg) =>
            (kindArg.variance, c: KindFormula.Constraint)
          case c @ KindFormula.Constraint.ImportedConst(_, _, _, _, kindArg) =>
            (kindArg.variance, c: KindFormula.Constraint)
          case c @ KindFormula.Constraint.UnifyVariance(_, _, _, variance) =>
            (variance, c: KindFormula.Constraint)
        }

    val fixedUnique: Option[(Variance, KindFormula.Constraint)] =
      fixedByConstraint match {
        case Nil =>
          None
        case (v, c) :: tail
            if tail.forall { case (v1, _) =>
              v1 == v
            } =>
          Some((v, c))
        case _ =>
          None
      }

    existing.get(varianceId) match {
      case Some(v) => Some((v, fixedUnique.map(_._2)))
      case None    => fixedUnique.map { case (v, c) => (v, Some(c)) }
    }
  }

  private def unsatisfiableVarianceHint(
      pack: PackageName,
      unsat: KindFormula.Error.Unsatisfiable
  ): Option[Doc] = {
    val selfType: Type = unsat.dte.toTypeTyConst

    val candidate = unsat.constraints.iterator
      .flatMap { case (_, constraintsOnView) =>
        if (constraintsOnView.exists(_.isInstanceOf[KindFormula.Constraint.RecursiveView])) {
          constraintsOnView.toList.iterator.flatMap {
            case KindFormula.Constraint.IsProduct(_, argVariance, tapply)
                if (tapply.arg: Type) == selfType =>
              inferredVariance(argVariance.id, unsat.constraints, unsat.existing) match {
                case Some((argVar, _)) if argVar != Variance.co =>
                  Iterator.single((tapply, argVar))
                case _ =>
                  Iterator.empty
              }
            case _ =>
              Iterator.empty
          }
        } else Iterator.empty
      }
      .take(1)
      .toList
      .headOption

    candidate.map { case (tapply, argVariance) =>
      val shown = showTypes(pack, tapply :: tapply.arg :: Nil)
      val appDoc = shown(tapply)
      val argDoc = shown(tapply.arg)
      val (_, args) = Type.unapplyAll(tapply)
      val argPos = args.length

      val base =
        Doc.text("hint: recursive occurrences must be covariant.") +
          Doc.hardLine +
          Doc.text("In type application ") +
          appDoc +
          Doc.text(", argument #") +
          Doc.text(argPos.toString) +
          Doc.text(" (") +
          argDoc +
          Doc.text(") is constrained to ") +
          varianceDoc(argVariance) +
          Doc.text(
            ", so this recursive use cannot satisfy the required covariant recursive view."
          )

      val hkHint =
        if (argVariance == Variance.Invariant)
          Doc.hardLine +
            Doc.text(
              "For higher-kinded parameters, `f: +* -> *` constrains f's input kind; use `f: +(+* -> *)` to make f itself covariant."
            )
        else Doc.empty

      base + hkHint
    }
  }

  case class KindInferenceError(
      pack: PackageName,
      kindError: KindFormula.Error,
      regions: Map[Type.Const.Defined, Region]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val (lm, _) = sourceMap.getMapSrc(pack)
      val region = regions(kindError.typeDecl.toTypeConst)
      val ctx = lm
        .showRegion(region, 2, errColor)
        .getOrElse(Doc.str(region.show)) // we should highlight the whole region
      val prefix = sourceMap.headLine(pack, Some(region))
      def typeDeclPrefix(td: rankn.TypeDecl[?], body: String): Doc = {
        val tdoc = showTypes(pack, td.toTypeTyConst :: Nil)(td.toTypeTyConst)
        val lead =
          td match {
            case _: rankn.TypeAlias[?] => Doc.text("in type alias ")
            case _                     => Doc.text("in type ")
          }
        lead + tdoc + Doc.text(body)
      }

      def sourceDoc(source: Shape.Source): Doc =
        source match {
          case Shape.Source.ConstructorFn(cons) =>
            Doc.text(s" in the constructor ${cons.name.sourceCodeRepr}")
          case Shape.Source.AliasBody         =>
            Doc.text(" in the alias body")
        }
      val message = kindError match {
        case unsat @ KindFormula.Error.Unsatisfiable(_, _, _, _) =>
          val base = Doc.text("could not solve for valid variances")
          unsatisfiableVarianceHint(pack, unsat) match {
            case Some(hint) => base + Doc.hardLine + hint
            case None       => base
          }
        case KindFormula.Error.FromShapeError(se) =>
          se match {
            case Shape.UnificationError(_, source, left, right) =>
              Doc.text("shape error: expected ") + Shape.shapeDoc(left) + Doc
                .text(" and ") + Shape.shapeDoc(right) +
                Doc.text(" to match") + sourceDoc(source) + Doc.hardLine
            case Shape.ShapeMismatch(_, source, outer, tyApp, right) =>
              val tmap = showTypes(pack, outer :: tyApp :: Nil)
              val typeDoc =
                if (outer != (tyApp: Type))
                  (tmap(outer) + Doc.text(" at application ") + tmap(tyApp))
                else tmap(outer)

              Doc.text("shape error: expected ") + Shape.shapeDoc(right) + Doc
                .text(" -> ?") + Doc.text(" but found *") +
                sourceDoc(source) +
                Doc.text(" inside type ") +
                typeDoc +
                Doc.hardLine
            case Shape.FinishFailure(td, left, right) =>
              typeDeclPrefix(td, " could not unify shapes: ") +
                Shape.shapeDoc(left) + Doc.text(" and ") +
                Shape.shapeDoc(right)
            case Shape.ShapeLoop(td, tpe, _) =>
              val tpe2 = tpe match {
                case Left(ap) => ap
                case Right(v) => Type.TyVar(v)
              }
              val tdocs = showTypes(pack, td.toTypeTyConst :: tpe2 :: Nil)

              typeDeclPrefix(td, " cyclic dependency encountered in ") +
                tdocs(tpe2)
            case Shape.UnboundVar(td, source, v) =>
              val tpe2 = Type.TyVar(v)
              val tdocs = showTypes(pack, td.toTypeTyConst :: tpe2 :: Nil)
              typeDeclPrefix(td, " unbound type variable ") + tdocs(tpe2) +
                sourceDoc(source)
            case Shape.UnknownConst(td, source, c) =>
              val tpe2 = Type.TyConst(c)
              val tdocs = showTypes(pack, td.toTypeTyConst :: tpe2 :: Nil)
              typeDeclPrefix(td, " unknown type ") + tdocs(tpe2) +
                sourceDoc(source)
          }
      }
      (prefix + Doc.hardLine + message + Doc.hardLine + ctx).render(80)
    }
  }

  case class UnusedImport(
      inPack: PackageName,
      badImports: NonEmptyList[Import[PackageName, Unit]]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) = {
      val prefix = sourceMap.headLine(inPack, None)
      val di = (Doc.hardLine + Doc.intercalate(
        Doc.hardLine,
        badImports.toList.map(Document[Import[PackageName, Unit]].document(_))
      ))
        .nested(2)

      val imports =
        if (badImports.tail.lengthCompare(0) == 0) "import" else "imports"
      (prefix + Doc.hardLine + Doc.text(
        s"unused $imports of:"
      ) + di + Doc.hardLine).render(80)
    }
  }

  case class UnusedLets(
      inPack: PackageName,
      unusedLets: NonEmptyList[
        (Identifier.Bindable, RecursionKind, Region)
      ]
  ) extends PackageError {
    def message(
        sourceMap: Map[PackageName, (LocationMap, String)],
        errColor: Colorize
    ) =
      unusedValueMessage(
        inPack,
        unusedLets.map { case (b, _, r) => (b, r) },
        sourceMap,
        errColor,
        if (unusedLets.tail.isEmpty) {
          val name = unusedLets.head._1.sourceCodeRepr
          List(
            s"add '$name' to exports",
            "rebind it as `_ = <expr>`",
            "use it from `tests` (reachable from the final value of type Bosatsu::Test)",
            "use it from `main` (reachable from the final non-test value)"
          )
        } else {
          List(
            "add needed values to exports",
            "rebind intentionally unused values as `_ = <expr>`",
            "use them from `tests` (reachable from the final value of type Bosatsu::Test)",
            "use them from `main` (reachable from the final non-test value)"
          )
        }
      )
  }
}
