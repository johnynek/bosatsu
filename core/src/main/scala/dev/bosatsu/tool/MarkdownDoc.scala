package dev.bosatsu.tool

import _root_.cats.syntax.all._
import dev.bosatsu.{
  BindingStatement,
  CommentStatement,
  Declaration,
  ExportedName,
  Identifier,
  Kind,
  Package,
  PackageName,
  Pattern,
  PlatformIO,
  Referant,
  Statement,
  TypeRenderer,
  TypeDefinitionStatement,
  TypeName
}
import dev.bosatsu.rankn.{
  ConstructorParam,
  DefinedType,
  Type,
  TypeAlias,
  TypeDecl,
  TypeEnv
}
import org.typelevel.paiges.Doc
import java.util.Locale

object MarkdownDoc {
  enum PackageVisibility derives CanEqual {
    case Exported
    case Private
  }

  final private case class LinkContext(
      packageBaseUrls: Map[PackageName, String],
      localPackages: Set[PackageName],
      remoteDocLinksHtml: Boolean,
      exportedTypes: Map[PackageName, TypeEnv[Kind.Arg]]
  ) {
    // A constructor field can have a type or an alias that its package does not
    // export, and another package can then infer a type that names it. No page
    // has an entry for that name. We know the exports of every package we were
    // given, and assume any other package exports the types we see.
    def hasTypeEntry(typeConst: Type.Const.Defined): Boolean =
      exportedTypes
        .get(typeConst.packageName)
        .forall(_.hasTypeConst(typeConst))
  }

  private val fnTypeRegex = raw"^Fn\d+$$".r
  private val fnInputTypeParamRegex = raw"^i\d+$$".r

  private def trailingNumberParts(name: String): Option[(String, BigInt)] = {
    val lastNonDigit = name.lastIndexWhere(ch => !ch.isDigit)
    val digitStart = lastNonDigit + 1
    if (digitStart >= name.length) None
    else {
      val prefix = name.substring(0, digitStart)
      val digits = name.substring(digitStart)
      Some((prefix, BigInt(digits)))
    }
  }

  private def compareNames(left: String, right: String): Int =
    (trailingNumberParts(left), trailingNumberParts(right)) match {
      case (Some((leftPrefix, leftDigits)), Some((rightPrefix, rightDigits)))
          if leftPrefix == rightPrefix =>
        val cmp = leftDigits.compare(rightDigits)
        if (cmp == 0) left.compareTo(right) else cmp
      case _ =>
        left.compareTo(right)
    }

  private def sortByName[A](items: List[A])(nameFn: A => String): List[A] =
    items.sortWith { (left, right) =>
      compareNames(nameFn(left), nameFn(right)) < 0
    }

  private def orderedTypeParams[A](
      typeName: String,
      params: List[(String, A)]
  ): List[(String, A)] =
    typeName match {
      case fnTypeRegex() =>
        val inputParams = params.filter { case (name, _) =>
          fnInputTypeParamRegex.matches(name)
        }
        val zParams = params.filter { case (name, _) =>
          name == "z"
        }
        val recognizedCount = inputParams.size + zParams.size
        if (recognizedCount == params.size) {
          sortByName(inputParams)(_._1) ::: zParams
        } else params
      case _ =>
        params
    }

  final private case class ValueDocInfo(
      comment: List[String],
      params: List[Option[Identifier.Bindable]]
  ) {
    def merge(that: ValueDocInfo): ValueDocInfo =
      ValueDocInfo(
        comment = if (comment.nonEmpty) comment else that.comment,
        params = if (params.nonEmpty) params else that.params
      )
  }

  private object ValueDocInfo {
    val empty: ValueDocInfo = ValueDocInfo(Nil, Nil)
  }

  final private case class SourceDocs(
      values: Map[Identifier.Bindable, ValueDocInfo],
      types: Map[Identifier.Constructor, List[String]]
  ) {
    def merge(that: SourceDocs): SourceDocs = {
      val mergedValues = that.values.foldLeft(values) {
        case (acc, (name, info)) =>
          acc.updatedWith(name) {
            case Some(existing) => Some(existing.merge(info))
            case None           => Some(info)
          }
      }

      SourceDocs(
        values = mergedValues,
        types = types ++ that.types.filterNot { case (k, _) =>
          types.contains(k)
        }
      )
    }
  }

  private object SourceDocs {
    val empty: SourceDocs = SourceDocs(Map.empty, Map.empty)

    // A line with nothing but #s, as above and below a section title.
    private def isRule(line: String): Boolean = {
      val trimmed = line.trim
      trimmed.nonEmpty && trimmed.forall(_ == '#')
    }

    // Blank lines stay, since Markdown needs them to separate paragraphs and
    // to start a list.
    private def normalizeComment(lines: List[String]): List[String] = {
      val trimmed = lines.map(_.replaceAll("\\s+$", ""))
      val text = trimmed.filterNot(line => line.isEmpty || isRule(line))

      if (text.nonEmpty && text.forall(_.startsWith(" ")))
        trimmed.map(line => if (isRule(line)) line else line.drop(1))
      else trimmed
    }

    // A title between two rules names a section of the file, so it is not part
    // of the docs that follow it. Docs that are boxed in rules have no text
    // after the second rule, and stay.
    @annotation.tailrec
    private def dropSectionTitles(lines: List[String]): List[String] =
      lines.dropWhile(_.isEmpty) match {
        case first :: rest if isRule(first) =>
          rest.dropWhile(line => !isRule(line)) match {
            case _ :: after
                if after.exists(line => line.nonEmpty && !isRule(line)) =>
              dropSectionTitles(after)
            case _ => lines
          }
        case _ => lines
      }

    // `pending` is every comment since the last statement, as one list of
    // normalized lines.
    private def docLines(pending: List[String]): List[String] =
      dropSectionTitles(pending)
        .filterNot(isRule)
        .dropWhile(_.isEmpty)
        .reverse
        .dropWhile(_.isEmpty)
        .reverse

    private def paramNameFromPattern(
        pat: Pattern.Parsed
    ): Option[Identifier.Bindable] =
      pat match {
        case Pattern.Var(name)        => Some(name)
        case Pattern.Annotation(p, _) => paramNameFromPattern(p)
        case Pattern.Named(name, _)   => Some(name)
        case _                        => pat.topNames.headOption
      }

    @annotation.tailrec
    private def topLambdaParamNames(
        decl: Declaration.NonBinding,
        acc: List[Option[Identifier.Bindable]]
    ): List[Option[Identifier.Bindable]] = {
      val unwrapped = decl match {
        case Declaration.Annotation(fn, _) =>
          Some(fn)
        case Declaration.Parens(nb: Declaration.NonBinding) =>
          Some(nb)
        case Declaration.CommentNB(comment) =>
          Some(comment.on.padded)
        case _ =>
          None
      }

      unwrapped match {
        case Some(next) =>
          topLambdaParamNames(next, acc)
        case None =>
          decl match {
            case Declaration.Lambda(args, body) =>
              val acc1 = acc ::: args.toList.map(paramNameFromPattern)
              body match {
                case nb: Declaration.NonBinding => topLambdaParamNames(nb, acc1)
                case _                          => acc1
              }
            case _ =>
              acc
          }
      }
    }

    private def sourceParamNames(
        value: Statement.ValueStatement
    ): List[Option[Identifier.Bindable]] =
      value match {
        case Statement.ExternalDef(_, _, params, _) =>
          params.map { case (name, _) => Some(name) }
        case Statement.Def(defstatement) =>
          defstatement.args.toList
            .flatMap(_.toList)
            .map(paramNameFromPattern)
        case Statement.Bind(BindingStatement(bound, decl, _))
            if bound.topNames.size == 1 =>
          topLambdaParamNames(decl, Nil)
        case _ =>
          Nil
      }

    def fromStatements(statements: List[Statement]): SourceDocs = {
      @annotation.tailrec
      def loop(
          rest: List[Statement],
          pending: List[String],
          valueDocs: Map[Identifier.Bindable, ValueDocInfo],
          typeDocs: Map[Identifier.Constructor, List[String]]
      ): SourceDocs =
        rest match {
          case Nil =>
            SourceDocs(valueDocs, typeDocs)

          case Statement.Comment(CommentStatement(message, _)) :: tail =>
            val lines = normalizeComment(message.toList)
            val nextPending =
              if (pending.isEmpty) lines else pending ::: ("" :: lines)
            loop(tail, nextPending, valueDocs, typeDocs)

          case Statement.PaddingStatement(_) :: tail =>
            // Preserve pending comments over spacing so that doc blocks
            // separated by blank lines still attach to the next declaration.
            loop(tail, pending, valueDocs, typeDocs)

          case (value: Statement.ValueStatement) :: tail =>
            val nextInfo = ValueDocInfo(
              comment = docLines(pending),
              params = sourceParamNames(value)
            )
            val nextValues =
              if (nextInfo.comment.isEmpty && nextInfo.params.isEmpty) valueDocs
              else
                value.names.foldLeft(valueDocs) { case (m, name) =>
                  m.updatedWith(name) {
                    case Some(existing) => Some(existing.merge(nextInfo))
                    case None           => Some(nextInfo)
                  }
                }

            loop(tail, Nil, nextValues, typeDocs)

          case (tds: TypeDefinitionStatement) :: tail =>
            val comment = docLines(pending)
            val nextTypes =
              if (comment.isEmpty) typeDocs
              else
                typeDocs.updatedWith(tds.name) {
                  case Some(existing) => Some(existing)
                  case None           => Some(comment)
                }

            loop(tail, Nil, valueDocs, nextTypes)

          case Statement.TypeAlias(name, _, _) :: tail =>
            val comment = docLines(pending)
            val nextTypes =
              if (comment.isEmpty) typeDocs
              else
                typeDocs.updatedWith(name) {
                  case Some(existing) => Some(existing)
                  case None           => Some(comment)
                }

            loop(tail, Nil, valueDocs, nextTypes)
        }

      loop(statements, Nil, Map.empty, Map.empty)
    }
  }

  private type RenderCtx = TypeRenderer.Context

  // The function types are built in, so no source comment can describe them.
  private def fnTypeDoc(arity: Int): List[String] =
    if (arity == 1)
      "The type of a function from one argument of type `i0` to a result of" ::
        "type `z`, written `i0 -> z`." :: Nil
    else {
      val args =
        if (arity <= 3) (0 until arity).map(i => show"i$i").mkString(", ")
        else show"i0, i1, ..., i${arity - 1}"
      show"The type of a function of $arity arguments with a result of type `z`," ::
        show"written `($args) -> z`. Functions have at most ${Type.FnType.MaxSize} arguments." ::
        Nil
    }

  private lazy val predefSourceDocs: SourceDocs = {
    val sourceDocs = SourceDocs.fromStatements(Package.predefPackage.program)
    val fnDocs =
      (1 to Type.FnType.MaxSize).iterator.map { arity =>
        Type.FnType(arity).tpe.toDefined.name.ident -> fnTypeDoc(arity)
      }.toMap

    sourceDocs.merge(SourceDocs(Map.empty, fnDocs))
  }

  final private case class ConstructorDoc(
      name: Identifier.Constructor,
      fields: List[ConstructorParam],
      exists: List[Type.Var.Bound],
      tpe: Type
  )

  private enum TypeDoc {
    case Defined(
        dt: DefinedType[Kind.Arg],
        constructors: List[ConstructorDoc]
    )
    case Alias(ta: TypeAlias[Kind.Arg])

    def decl: TypeDecl[Kind.Arg] =
      this match {
        case Defined(dt, _) => dt
        case Alias(ta)      => ta
      }

    // The types of its constructors, or the type that an alias stands for.
    def shownTypes: List[Type] =
      this match {
        case Defined(_, constructors) => constructors.map(_.tpe)
        case Alias(ta)                => ta.rhs :: Nil
      }
  }

  private val markdownRenderWidth: Int = 100

  private def groupedTypeParamList(items: List[Doc]): Doc =
    if (items.isEmpty) Doc.empty
    else {
      val body = Doc.intercalate(Doc.comma + Doc.line, items)
      (Doc
        .char('[') + (Doc.lineOrEmpty + body).nested(4) + Doc.lineOrEmpty + Doc
        .char(']')).grouped
    }

  private def groupedParamList(items: List[Doc]): Doc =
    if (items.isEmpty) Doc.text("()")
    else {
      val inline =
        Doc.char('(') + Doc.intercalate(Doc.text(", "), items) + Doc.char(')')
      val wrappedBody = Doc.intercalate(Doc.comma + Doc.line, items)
      val wrapped =
        (Doc.char('(') + (Doc.line + wrappedBody).nested(4) + Doc.line + Doc
          .char(')')).grouped

      val inlineLen = inline.render(markdownRenderWidth).length
      if (inlineLen <= markdownRenderWidth) inline else wrapped
    }

  private def inlineCode(str: String): Doc =
    Doc.char('`') + Doc.text(str.replace("`", "\\`")) + Doc.char('`')

  private def markdownCodeLink(label: String, href: String): Doc =
    Doc.text(show"[`${label.replace("`", "\\`")}`]($href)")

  private def anchorSlug(raw: String): String = {
    val lowered = raw.toLowerCase(Locale.ROOT)
    val mapped = lowered.map { ch =>
      if (ch.isLetterOrDigit) ch else '-'
    }
    val collapsed = mapped.split("-+").toList.filter(_.nonEmpty).mkString("-")
    if (collapsed.isEmpty) "item" else collapsed
  }

  private def typeAnchorId(typeName: TypeName): String =
    show"type-${anchorSlug(typeName.asString)}"

  // An operator has no letters for a slug, so name it by its code points. All
  // the operators in a package would share one anchor otherwise.
  private def valueAnchorId(name: Identifier.Bindable): String =
    name match {
      case Identifier.Operator(symbols) =>
        val codePoints = symbols.map(ch => ch.toInt.toHexString).mkString("-")
        show"value-operator-$codePoints"
      case _ =>
        show"value-${anchorSlug(name.sourceCodeRepr)}"
    }

  private def packageDocParts(packageName: PackageName): List[String] = {
    val parts = packageName.parts.toList
    parts.init ::: ((parts.last + ".md") :: Nil)
  }

  private def remotePackageDocParts(
      packageName: PackageName,
      remoteDocLinksHtml: Boolean
  ): List[String] = {
    val parts = packageName.parts.toList
    val extension = if (remoteDocLinksHtml) ".html" else ".md"
    parts.init ::: ((parts.last + extension) :: Nil)
  }

  private def relativePath(
      fromDir: List[String],
      toPath: List[String]
  ): String = {
    val commonPrefix = fromDir
      .zip(toPath)
      .takeWhile { case (from, to) => from == to }
      .length

    val up = List.fill(fromDir.length - commonPrefix)("..")
    val down = toPath.drop(commonPrefix)
    (up ::: down).mkString("/")
  }

  private def packageDocHref(
      fromPackage: PackageName,
      toPackage: PackageName,
      linkContext: LinkContext
  ): String =
    linkContext.packageBaseUrls
      .get(toPackage)
      .filterNot(_ => linkContext.localPackages(toPackage)) match {
      case Some(baseUrl) =>
        val docPath =
          remotePackageDocParts(
            toPackage,
            linkContext.remoteDocLinksHtml
          ).mkString("/")
        show"$baseUrl/$docPath"
      case None =>
        relativePath(fromPackage.parts.toList.init, packageDocParts(toPackage))
    }

  private def typeHref(
      currentPackage: PackageName,
      typePackage: PackageName,
      typeName: TypeName,
      linkContext: LinkContext
  ): String = {
    val anchor = typeAnchorId(typeName)
    if (typePackage == currentPackage) show"#$anchor"
    else
      show"${packageDocHref(currentPackage, typePackage, linkContext)}#$anchor"
  }

  private def fenced(language: String, content: Doc): Doc =
    Doc.text(show"```$language") + Doc.hardLine + content + Doc.hardLine + Doc
      .text("```")

  private def maybeComment(lines: List[String]): Option[Doc] =
    if (lines.forall(_.isEmpty)) None
    else Some(Doc.intercalate(Doc.hardLine, lines.map(Doc.text(_))))

  private def renderType(tpe: Type, ctx: RenderCtx): String =
    TypeRenderer.render(tpe, ctx, markdownRenderWidth)

  private def typeReferences(
      tpe: Type,
      currentPackage: PackageName,
      linkContext: LinkContext,
      ctx: RenderCtx
  ): List[(String, Option[String])] =
    sortByName(
      Type
        .allConsts(tpe :: Nil)
        .map(_.tpe.toDefined)
        .collect {
          case typeConst @ Type.Const.Defined(typePackage, typeName)
              if !fnTypeRegex.matches(typeName.asString) =>
            val label =
              TypeRenderer
                .typeNamePrefix(typePackage, typeName, ctx) + typeName.asString
            val href =
              Option.when(linkContext.hasTypeEntry(typeConst))(
                typeHref(
                  currentPackage,
                  typePackage,
                  typeName,
                  linkContext
                )
              )
            (label, href)
        }
        .distinct
    )(_._1)

  private def typeNamePrefix(
      decl: TypeDecl[Kind.Arg],
      ctx: RenderCtx
  ): String =
    TypeRenderer.typeNamePrefix(decl.packageName, decl.name, ctx)

  private def orderedTypeParamDocs(
      decl: TypeDecl[Kind.Arg]
  ): List[Doc] =
    orderedTypeParams(
      decl.name.asString,
      decl.annotatedTypeParams.map { case (tv, kindArg) =>
        (tv.name, kindArg)
      }
    ).map { case (name, kindArg) =>
      Doc.text(name) + Doc.text(": ") + Kind.argDoc(kindArg)
    }

  private def quantifiedTypeParamDocs(
      params: List[(Type.Var.Bound, Kind)]
  ): List[Doc] =
    params.map { case (tv, kind) =>
      if (kind == Kind.Type) Doc.text(tv.name)
      else Doc.text(tv.name) + Doc.text(": ") + Kind.toDoc(kind)
    }

  private def typeSignatureDoc(
      td: TypeDoc,
      ctx: RenderCtx
  ): Doc = {
    val head = Doc.text("type ") + Doc.text(typeIndexName(td.decl, ctx)) +
      groupedTypeParamList(orderedTypeParamDocs(td.decl))
    td match {
      case TypeDoc.Defined(_, _) => head
      case TypeDoc.Alias(ta)     =>
        // Lay the head out on its own, or a long definition after it would
        // split type parameters that fit on the line.
        Doc.text(head.render(markdownRenderWidth)) + Doc.text(" = ") +
          TypeRenderer.document(ta.rhs, ctx, markdownRenderWidth)
    }
  }

  private def typeDisplayName(
      decl: TypeDecl[Kind.Arg],
      ctx: RenderCtx
  ): String = {
    val localName = decl.name.asString
    val prefix = typeNamePrefix(decl, ctx)
    val params = orderedTypeParams(
      localName,
      decl.typeParams.map(tv => (tv.name, ()))
    ).map(_._1)
    val suffix =
      if (params.isEmpty) ""
      else params.mkString("[", ", ", "]")

    prefix + localName + suffix
  }

  private def typeIndexName(decl: TypeDecl[Kind.Arg], ctx: RenderCtx): String =
    typeNamePrefix(decl, ctx) + decl.name.asString

  private def localTypeNames(pack: Package.Typed[Any]): Set[TypeName] =
    (pack.types.definedTypes.keysIterator ++
      pack.types.typeAliases.keysIterator).collect {
      case (pn, tn) if pn == pack.name => tn
    }.toSet

  private def defSignature(
      name: Identifier.Bindable,
      tpe: Type,
      sourceParams: List[Option[Identifier.Bindable]],
      ctx: RenderCtx
  ): Option[Doc] = {
    val (foralls, exists, rho) = Type.splitQuantifiers(tpe)
    if (exists.nonEmpty) None
    else
      rho match {
        case Type.Fun(args, out) =>
          val fparams = groupedTypeParamList(quantifiedTypeParamDocs(foralls))
          val params =
            args.toList.zipWithIndex
              .map { case (argT, idx) =>
                val paramName =
                  sourceParams
                    .lift(idx)
                    .flatten
                    .map(_.sourceCodeRepr)
                    .getOrElse(show"arg${idx + 1}")
                Doc.text(show"$paramName: ${renderType(argT, ctx)}")
              }
          Some(
            Doc.text(show"def ${name.sourceCodeRepr}") +
              fparams +
              groupedParamList(params) +
              Doc.text(show" -> ${renderType(out, ctx)}")
          )
        case _ =>
          None
      }
  }

  private def valueSignature(
      name: Identifier.Bindable,
      tpe: Type,
      sourceParams: List[Option[Identifier.Bindable]],
      ctx: RenderCtx
  ): Doc =
    defSignature(name, tpe, sourceParams, ctx)
      .getOrElse(
        Doc.text(show"${name.sourceCodeRepr}: ${renderType(tpe, ctx)}")
      )

  private def typeReferencesDoc(
      tpe: Type,
      currentPackage: PackageName,
      linkContext: LinkContext,
      ctx: RenderCtx
  ): Option[Doc] = {
    val refs =
      typeReferences(
        tpe,
        currentPackage,
        linkContext,
        ctx
      )
    if (refs.isEmpty) None
    else
      Some(
        Doc.text("references: ") + Doc.intercalate(
          Doc.text(", "),
          refs.map {
            case (label, Some(href)) => markdownCodeLink(label, href)
            case (label, None)       => inlineCode(label)
          }
        )
      )
  }

  private def renderValueSection(
      values: List[(Identifier.Bindable, Type)],
      docs: SourceDocs,
      currentPackage: PackageName,
      linkContext: LinkContext,
      ctx: RenderCtx
  ): Option[Doc] =
    if (values.isEmpty) None
    else {
      val entries = values.map { case (name, tpe) =>
        val valueInfo = docs.values.getOrElse(name, ValueDocInfo.empty)
        val anchor = Doc.text(show"<a id=\"${valueAnchorId(name)}\"></a>")
        val title = Doc.text("### ") + inlineCode(name.sourceCodeRepr)
        val comment = maybeComment(valueInfo.comment)
        val references =
          typeReferencesDoc(
            tpe,
            currentPackage,
            linkContext,
            ctx
          )
        val signature =
          fenced("bosatsu", valueSignature(name, tpe, valueInfo.params, ctx))

        Doc.intercalate(
          Doc.hardLine + Doc.hardLine,
          List(
            Some(anchor),
            Some(title),
            comment,
            references,
            Some(signature)
          ).flatten
        )
      }

      Some(
        Doc.text("## Values") + Doc.hardLine + Doc.hardLine + Doc.intercalate(
          Doc.hardLine + Doc.hardLine,
          entries
        )
      )
    }

  private def ctorFieldDoc(
      c: ConstructorDoc,
      typeParams: Set[Type.Var.Bound],
      ctx: RenderCtx
  ): Doc = {
    val existentialTypeParams = c.exists.filterNot(typeParams).map(_.name)
    val ctorName = Doc.text(c.name.sourceCodeRepr) + groupedTypeParamList(
      existentialTypeParams.map(Doc.text(_))
    )
    val nameWithFields =
      c.fields match {
        case Nil =>
          ctorName
        case nonEmpty =>
          val fields =
            nonEmpty
              .map { field =>
                Doc.text(
                  show"${field.name.sourceCodeRepr}: ${renderType(field.tpe, ctx)}"
                )
              }
          ctorName + groupedParamList(fields)
      }
    nameWithFields
  }

  private def renderTypeSection(
      types: List[TypeDoc],
      docs: SourceDocs,
      currentPackage: PackageName,
      linkContext: LinkContext,
      ctx: RenderCtx
  ): Option[Doc] =
    if (types.isEmpty) None
    else {
      val entries = types.map { td =>
        val decl = td.decl
        val anchor = Doc.text(show"<a id=\"${typeAnchorId(decl.name)}\"></a>")
        val title = Doc.text("### ") + inlineCode(typeDisplayName(decl, ctx))
        val comment = docs.types.get(decl.name.ident).flatMap(maybeComment)
        val typeSig = fenced("bosatsu", typeSignatureDoc(td, ctx))
        val references =
          td match {
            case TypeDoc.Defined(_, _) => None
            case TypeDoc.Alias(ta)     =>
              typeReferencesDoc(ta.rhs, currentPackage, linkContext, ctx)
          }
        val constructors =
          td match {
            case TypeDoc.Alias(_) | TypeDoc.Defined(_, Nil) => None
            case TypeDoc.Defined(dt, ctors)                 =>
              val ctorItems =
                ctors.map { c =>
                  val ctorDoc = ctorFieldDoc(c, dt.typeParams.toSet, ctx)
                  val rendered = ctorDoc.render(markdownRenderWidth)
                  if (rendered.contains('\n')) {
                    Doc.text("- ") + ctorDoc.nested(2)
                  } else {
                    Doc.text("- ") + inlineCode(rendered)
                  }
                }
              Some(
                Doc.text(
                  "#### Constructors"
                ) + Doc.hardLine + Doc.hardLine + Doc
                  .intercalate(Doc.hardLine, ctorItems)
              )
          }

        Doc.intercalate(
          Doc.hardLine + Doc.hardLine,
          List(
            Some(anchor),
            Some(title),
            comment,
            references,
            Some(typeSig),
            constructors
          ).flatten
        )
      }

      Some(
        Doc.text("## Types") + Doc.hardLine + Doc.hardLine + Doc.intercalate(
          Doc.hardLine + Doc.hardLine,
          entries
        )
      )
    }

  private def typeDocs(pack: Package.Typed[Any]): List[TypeDoc] = {
    val definedTypes =
      pack.exports.foldLeft(
        Map.empty[Identifier.Constructor, DefinedType[Kind.Arg]]
      ) {
        case (acc, ExportedName.TypeName(name, Referant.DefinedT(dt))) =>
          acc.updated(name, dt)
        case (acc, ExportedName.Constructor(_, Referant.Constructor(dt, _))) =>
          acc.updated(dt.name.ident, dt)
        case (acc, _) =>
          acc
      }

    val constructorTypes =
      pack.exports.foldLeft(
        Map.empty[Identifier.Constructor, Map[
          Identifier.Constructor,
          ConstructorDoc
        ]]
      ) { case (acc, exp) =>
        exp match {
          case ExportedName.Constructor(name, Referant.Constructor(dt, cfn)) =>
            val existing = acc.getOrElse(dt.name.ident, Map.empty)
            val ctorDoc =
              ConstructorDoc(
                name,
                cfn.args,
                cfn.exists.map(_._1),
                dt.fnTypeOf(cfn)
              )
            acc.updated(dt.name.ident, existing.updated(name, ctorDoc))
          case _ =>
            acc
        }
      }

    val defined =
      definedTypes.valuesIterator.map { dt =>
        val ctors =
          sortByName(
            constructorTypes
              .getOrElse(dt.name.ident, Map.empty)
              .values
              .toList
          )(_.name.asString)
        TypeDoc.Defined(dt, ctors)
      }.toList

    val aliases =
      pack.exports.collect {
        case ExportedName.TypeName(_, Referant.TypeAliasT(ta)) =>
          TypeDoc.Alias(ta)
      }

    sortByName(defined ::: aliases)(_.decl.name.asString)
  }

  private def valueDocs(
      pack: Package.Typed[Any]
  ): List[(Identifier.Bindable, Type)] =
    val pairs = pack.exports
      .foldLeft(Map.empty[Identifier.Bindable, Type]) { (acc, exp) =>
        exp match {
          case ExportedName.Binding(name, Referant.Value(tpe)) =>
            acc.updated(name, tpe)
          case _ =>
            acc
        }
      }
      .toList
    sortByName(pairs)(_._1.sourceCodeRepr)

  private def escapingDependencies(
      pack: Package.Typed[Any],
      values: List[(Identifier.Bindable, Type)],
      types: List[TypeDoc]
  ): List[PackageName] =
    (values.map { case (_, tpe) => tpe } ::: types.flatMap(_.shownTypes))
      .flatMap(Type.packageNamesIn(_))
      .distinct
      .sorted
      .filterNot(pn => (pn == pack.name) || (pn == PackageName.PredefName))

  private def dependenciesDoc(
      currentPackage: PackageName,
      deps: List[PackageName],
      linkContext: LinkContext
  ): Option[Doc] =
    if (deps.isEmpty) None
    else {
      val list =
        Doc.intercalate(
          Doc.text(", "),
          deps.map(pn =>
            markdownCodeLink(
              pn.asString,
              packageDocHref(currentPackage, pn, linkContext)
            )
          )
        )
      Some(Doc.text("public dependencies: ") + list)
    }

  private def packageVisibilityDoc(
      packageName: PackageName,
      packageVisibility: Map[PackageName, PackageVisibility]
  ): Option[Doc] =
    packageVisibility.get(packageName) match {
      case Some(PackageVisibility.Private) => Some(Doc.text("private package"))
      case _                               => None
    }

  private def sourceCodeLinksDoc(
      sourceLinks: List[(String, String)]
  ): Option[Doc] =
    if (sourceLinks.isEmpty) None
    else {
      val list =
        Doc.intercalate(
          Doc.hardLine,
          sourceLinks.map { case (path, url) =>
            Doc.text(show"- [`${path.replace("`", "\\`")}`]($url)")
          }
        )

      Some(
        Doc.text("source code:") + Doc.hardLine + list
      )
    }

  private def packageDoc(
      pack: Package.Typed[Any],
      docs: SourceDocs,
      sourceLinks: List[(String, String)],
      linkContext: LinkContext,
      packageVisibility: Map[PackageName, PackageVisibility]
  ): Doc = {
    val ctx = TypeRenderer.Context(pack.name, localTypeNames(pack))
    val values = valueDocs(pack)
    val types = typeDocs(pack)

    val typeLinks =
      types.map { td =>
        (typeIndexName(td.decl, ctx), typeAnchorId(td.decl.name))
      }
    val valueLinks =
      values.map { case (name, _) =>
        (name.sourceCodeRepr, valueAnchorId(name))
      }
    val indexItems = List(
      if (typeLinks.isEmpty) None
      else
        Some(
          (Doc.text("- Types: ") + Doc
            .intercalate(
              Doc.comma + Doc.lineOrSpace,
              typeLinks.map { case (label, id) =>
                markdownCodeLink(label, show"#$id")
              }
            )).grouped
        ),
      if (valueLinks.isEmpty) None
      else
        Some(
          (Doc.text("- Values: ") + Doc
            .intercalate(
              Doc.comma + Doc.lineOrSpace,
              valueLinks.map { case (label, id) =>
                markdownCodeLink(label, show"#$id")
              }
            )).grouped
        )
    ).flatten
    val indexSection =
      if (indexItems.isEmpty) None
      else
        Some(
          Doc.text("## Index") + Doc.hardLine + Doc.hardLine + Doc.intercalate(
            Doc.hardLine,
            indexItems
          )
        )

    val sections = List(
      indexSection,
      renderTypeSection(types, docs, pack.name, linkContext, ctx),
      renderValueSection(
        values,
        docs,
        pack.name,
        linkContext,
        ctx
      )
    ).flatten

    val body =
      if (sections.isEmpty) Doc.text("No exported values or types.")
      else Doc.intercalate(Doc.hardLine + Doc.hardLine, sections)

    val deps = escapingDependencies(pack, values, types)
    val header = Doc.text("# ") + inlineCode(pack.name.asString)
    Doc.intercalate(
      Doc.hardLine + Doc.hardLine,
      header ::
        packageVisibilityDoc(pack.name, packageVisibility).toList :::
        sourceCodeLinksDoc(sourceLinks).toList :::
        dependenciesDoc(
          pack.name,
          deps,
          linkContext
        ).toList ::: body :: Nil
    )
  }

  private def outputPath[F[_], Path](
      platformIO: PlatformIO[F, Path],
      outdir: Path,
      packageName: PackageName
  ): Path = {
    val parts = packageName.parts.toList
    val dir = platformIO.resolve(outdir, parts.init)
    platformIO.resolve(dir, parts.last + ".md")
  }

  private def docsByPackage[F[_], Path](
      platformIO: PlatformIO[F, Path],
      sourcePaths: List[(Path, PackageName)],
      color: dev.bosatsu.LocationMap.Colorize
  ): F[Map[PackageName, SourceDocs]] = {
    import platformIO.moduleIOMonad

    sourcePaths
      .traverse { case (path, packageName) =>
        for {
          source <- platformIO.readUtf8(path)
          parsed <- CommandSupport.liftParseErrors(
            platformIO,
            PathParseError.parseString(
              Package.parser,
              path,
              source
            ),
            color
          )
          (_, parsedPackage) = parsed
          docs = SourceDocs.fromStatements(parsedPackage.program)
        } yield (packageName, docs)
      }
      .map { pairs =>
        val sourceDocs = pairs.foldLeft(Map.empty[PackageName, SourceDocs]) {
          case (acc, (name, docs)) =>
            acc.updatedWith(name) {
              case None       => Some(docs)
              case Some(prev) => Some(prev.merge(docs))
            }
        }
        sourceDocs.updatedWith(PackageName.PredefName) {
          case None       => Some(predefSourceDocs)
          case Some(prev) => Some(prev.merge(predefSourceDocs))
        }
      }
  }

  /** One page for each of `packages`. `interfaces` are the packages that they
    * were compiled against, whose exports decide which types a page can link
    * to.
    */
  def generate[F[_], Path](
      platformIO: PlatformIO[F, Path],
      packages: List[Package.Typed[Any]],
      interfaces: List[Package.Interface],
      sourcePaths: List[(Path, PackageName)],
      outdir: Path,
      color: dev.bosatsu.LocationMap.Colorize,
      sourceLinksByPackage: Map[PackageName, List[(String, String)]],
      packageBaseUrls: Map[PackageName, String],
      packageVisibility: Map[PackageName, PackageVisibility],
      remoteDocLinksHtml: Boolean
  ): F[List[(Path, Doc)]] = {
    import platformIO.moduleIOMonad

    docsByPackage(platformIO, sourcePaths, color)
      .map { packageDocs =>
        val localPackages = packages.iterator.map(_.name).toSet
        val exportedTypes =
          (interfaces.iterator.map(i => (i.name, i.exportedTypeEnv)) ++
            packages.iterator.map(p => (p.name, p.exportedTypeEnv))).toMap
        val linkContext =
          LinkContext(
            packageBaseUrls = packageBaseUrls,
            localPackages = localPackages,
            remoteDocLinksHtml = remoteDocLinksHtml,
            exportedTypes = exportedTypes
          )
        sortByName(packages)(_.name.asString)
          .map { pack =>
            val path = outputPath(platformIO, outdir, pack.name)
            val docs = packageDocs.getOrElse(pack.name, SourceDocs.empty)
            (
              path,
              packageDoc(
                pack,
                docs,
                sourceLinksByPackage.getOrElse(pack.name, Nil),
                linkContext,
                packageVisibility
              )
            )
          }
      }
  }
}
