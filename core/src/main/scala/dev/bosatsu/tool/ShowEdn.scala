package dev.bosatsu.tool

import cats.Eval
import cats.data.NonEmptyList
import cats.parse.{Parser => P}
import cats.syntax.all._
import dev.bosatsu.Declaration.MatchKind
import dev.bosatsu.edn.{Edn, EdnCodec}
import dev.bosatsu.rankn.{
  ConstructorFn,
  ConstructorParam,
  DataRepr,
  DefinedType,
  RefSpace,
  SubtypeProof,
  Type,
  TypeAlias,
  TypeEnv
}
import dev.bosatsu.Pattern.{ListPart, StrPart}
import dev.bosatsu.Identifier.{Bindable, Constructor}
import dev.bosatsu.{
  CompileOptions,
  ExportedName,
  Import,
  ImportMap,
  ImportedName,
  Json,
  Kind,
  Lit,
  Package,
  PackageName,
  Region,
  Pattern,
  RecursionKind,
  Referant,
  TypedExpr,
  TypeName,
  Identifier,
  Matchless,
  Variance,
  Program
}
import org.typelevel.paiges.Doc

object ShowEdn {
  type ErrorOr[A] = Either[String, A]

  import Edn.*

  private def sym(name: String): Edn = ESymbol(name)
  private def kw(name: String): Edn = EKeyword(name)
  private def str(value: String): Edn = EString(value)
  private val reservedSymbols: Set[String] =
    Set("nil", "true", "false")
  private def isSafeSymbolToken(value: String): Boolean =
    value.nonEmpty && {
      val slashCount = value.count(_ == '/')
      val slashOk =
        (slashCount == 0) ||
          ((slashCount == 1) && !value.startsWith("/") && !value.endsWith("/"))
      slashOk
    } &&
      !reservedSymbols(value) &&
      value.forall { ch =>
        !ch.isWhitespace &&
          (ch != ':') &&
          !",()[]{}\";`".contains(ch)
      }
  private def nameAtom(value: String): Edn =
    if (isSafeSymbolToken(value)) sym(value) else str(value)

  private def packageNameAtom(
      packageName: PackageName,
      quotePackageNames: Boolean
  ): Edn =
    if (quotePackageNames) str(packageName.asString)
    else nameAtom(packageName.asString)

  private def constructorRefAtom(
      packageName: PackageName,
      constructor: Constructor,
      quotePackageNames: Boolean
  ): Edn = {
    val constructorRef = s"${packageName.asString}/${constructor.asString}"
    if (quotePackageNames) str(constructorRef)
    else nameAtom(constructorRef)
  }

  private def err[A](message: String): ErrorOr[A] =
    Left(message)

  private def rendered(edn: Edn): String =
    Edn.toDoc(edn).render(100)

  private def asVector(edn: Edn): ErrorOr[List[Edn]] =
    edn match {
      case EVector(items) => Right(items)
      case other          => err(s"expected vector, found: ${rendered(other)}")
    }

  private def asKeyword(edn: Edn): ErrorOr[String] =
    edn match {
      case EKeyword(v) => Right(v)
      case other       => err(s"expected keyword, found: ${rendered(other)}")
    }

  private def asStringAtom(edn: Edn): ErrorOr[String] =
    edn match {
      case EString(v) => Right(v)
      case ESymbol(v) => Right(v)
      case other      => err(s"expected symbol/string, found: ${rendered(other)}")
    }

  private def decodeKeywordArgs(items: List[Edn]): ErrorOr[Map[String, Edn]] = {
    @annotation.tailrec
    def loop(
        rest: List[Edn],
        acc: Map[String, Edn]
    ): ErrorOr[Map[String, Edn]] =
      rest match {
        case Nil => Right(acc)
        case key :: value :: tail =>
          asKeyword(key) match {
            case Left(e) => Left(e)
            case Right(k) =>
              loop(tail, acc.updated(k, value))
          }
        case _ => err("expected keyword/value pairs")
      }

    loop(items, Map.empty)
  }

  private def requiredField(
      args: Map[String, Edn],
      field: String
  ): ErrorOr[Edn] =
    args.get(field) match {
      case Some(v) => Right(v)
      case None    => err(s"missing required field :$field")
    }

  private def optionalField(
      args: Map[String, Edn],
      field: String
  ): Option[Edn] =
    args.get(field)

  private def parseAllWith[A](label: String, input: String, p: P[A]): ErrorOr[A] =
    p.parseAll(input).leftMap(e => s"failed to parse $label: $input, err: $e")

  private def decodePackageName(edn: Edn): ErrorOr[PackageName] =
    asStringAtom(edn).flatMap(s => parseAllWith("package", s, PackageName.parser))

  private def decodeIdentifier(edn: Edn): ErrorOr[Identifier] =
    asStringAtom(edn).flatMap(s =>
      parseAllWith("identifier", s, Identifier.parser)
    )

  private def decodeBindable(edn: Edn): ErrorOr[Bindable] =
    asStringAtom(edn).flatMap(s =>
      parseAllWith("bindable identifier", s, Identifier.bindableParser)
    )

  private def decodeConstructor(edn: Edn): ErrorOr[Constructor] =
    asStringAtom(edn).flatMap(s =>
      parseAllWith("constructor", s, Identifier.consParser)
    )

  private def decodeTypeName(edn: Edn): ErrorOr[TypeName] =
    decodeConstructor(edn).map(TypeName(_))

  private def encodeVariance(v: Variance): Edn =
    kw(
      v match {
        case Variance.Covariant     => "co"
        case Variance.Contravariant => "contra"
        case Variance.Invariant     => "in"
        case Variance.Phantom       => "phantom"
      }
    )

  private def decodeVariance(edn: Edn): ErrorOr[Variance] =
    asKeyword(edn).flatMap {
      case "co"      => Right(Variance.co)
      case "contra"  => Right(Variance.contra)
      case "in"      => Right(Variance.in)
      case "phantom" => Right(Variance.phantom)
      case other     => err(s"unknown variance keyword: $other")
    }

  private def kindToString(k: Kind): String =
    Kind.toDoc(k).render(100)

  private def encodeKind(k: Kind): Edn =
    str(kindToString(k))

  private def decodeKind(edn: Edn): ErrorOr[Kind] =
    asStringAtom(edn).flatMap(s => parseAllWith("kind", s, Kind.parser))

  private def encodeKindBinder(item: (Type.Var.Bound, Kind)): Edn = {
    val (tv, kind) = item
    if (kind.isType) nameAtom(tv.name)
    else EVector(List(nameAtom(tv.name), encodeKind(kind)))
  }

  private def decodeKindBinder(edn: Edn): ErrorOr[(Type.Var.Bound, Kind)] =
    edn match {
      case ESymbol(name) => Right((Type.Var.Bound(name), Kind.Type))
      case EString(name) => Right((Type.Var.Bound(name), Kind.Type))
      case EVector(List(nameEdn, kindEdn)) =>
        (asStringAtom(nameEdn), decodeKind(kindEdn)).mapN { (nm, k) =>
          (Type.Var.Bound(nm), k)
        }
      case other =>
        err(s"invalid type binder: ${rendered(other)}")
    }

  private def encodeKindArgBinder(item: (Type.Var.Bound, Kind.Arg)): Edn = {
    val (tv, arg) = item
    if ((arg.variance == Variance.in) && arg.kind.isType) nameAtom(tv.name)
    else EVector(List(nameAtom(tv.name), encodeVariance(arg.variance), encodeKind(arg.kind)))
  }

  private def decodeKindArgBinder(edn: Edn): ErrorOr[(Type.Var.Bound, Kind.Arg)] =
    edn match {
      case ESymbol(name) => Right((Type.Var.Bound(name), Kind.Type.in))
      case EString(name) => Right((Type.Var.Bound(name), Kind.Type.in))
      case EVector(List(nameEdn, varianceEdn, kindEdn)) =>
        (asStringAtom(nameEdn), decodeVariance(varianceEdn), decodeKind(kindEdn))
          .mapN { (nm, variance, kind) =>
            (Type.Var.Bound(nm), Kind.Arg(variance, kind))
          }
      case other =>
        err(s"invalid kind arg binder: ${rendered(other)}")
    }

  private val typeConstSeparator = "::"

  private def typeConstSymbol(p: PackageName, t: TypeName): String =
    s"${p.asString}$typeConstSeparator${t.asString}"

  private def parseConstSymbolWith(
      symValue: String,
      separator: String
  ): Option[Type.Const.Defined] = {
    val idx = symValue.lastIndexOf(separator)
    if ((idx <= 0) || (idx >= (symValue.length - separator.length))) None
    else {
      val pkgStr = symValue.substring(0, idx)
      val typeStr = symValue.substring(idx + separator.length)
      (PackageName.parser.parseAll(pkgStr).toOption, Identifier.consParser
        .parseAll(typeStr)
        .toOption).mapN { (p, c) =>
        Type.Const.Defined(p, TypeName(c))
      }
    }
  }

  private def parseConstSymbol(symValue: String): Option[Type.Const.Defined] =
    parseConstSymbolWith(symValue, typeConstSeparator)
      .orElse(parseConstSymbolWith(symValue, "/"))

  private def encodeTypeLeaf(t: Type): Edn =
    t match {
      case Type.TyConst(Type.Const.Defined(p, n)) =>
        str(typeConstSymbol(p, n))
      case Type.TyVar(Type.Var.Bound(name)) =>
        nameAtom(name)
      case Type.TyVar(Type.Var.Skolem(name, kind, existential, id)) =>
        EList(
          List(
            sym("skolem"),
            nameAtom(name),
            encodeKind(kind),
            EBool(existential),
            str(id.toString)
          )
        )
      case Type.TyMeta(Type.Meta(kind, id, existential, _, _)) =>
        EList(
          List(
            sym("meta"),
            encodeKind(kind),
            EBool(existential),
            str(id.toString)
          )
        )
      case other =>
        str(Type.fullyResolvedDocument.document(other).render(100))
    }

  private def encodeTypeRho(t: Type.Rho): Edn = {
    val (fn, args) = Type.unapplyAll(t)
    val fnEdn = encodeTypeLeaf(fn)
    if (args.isEmpty) fnEdn
    else EList(fnEdn :: args.map(encodeType))
  }

  def encodeType(t: Type): Edn =
    t match {
      case Type.ForAll(vars, in) =>
        EList(
          List(
            sym("forall"),
            EVector(vars.toList.map(encodeKindBinder)),
            encodeType(in)
          )
        )
      case Type.Exists(vars, in) =>
        EList(
          List(
            sym("exists"),
            EVector(vars.toList.map(encodeKindBinder)),
            encodeType(in)
          )
        )
      case rho: Type.Rho =>
        encodeTypeRho(rho)
    }

  private def decodeTypeLeaf(edn: Edn): ErrorOr[Type] =
    edn match {
      case ESymbol(s) =>
        parseConstSymbol(s) match {
          case Some(c) => Right(Type.TyConst(c))
          case None    => Right(Type.TyVar(Type.Var.Bound(s)))
        }
      case EString(s) =>
        parseConstSymbol(s) match {
          case Some(c) => Right(Type.TyConst(c))
          case None    => Right(Type.TyVar(Type.Var.Bound(s)))
        }
      case EList(ESymbol("skolem") :: nameEdn :: kindEdn :: EBool(ex) :: idEdn :: Nil) =>
        (asStringAtom(nameEdn), decodeKind(kindEdn), asStringAtom(idEdn))
          .tupled
          .flatMap { case (name, kind, idStr) =>
            Either
              .catchNonFatal(idStr.toLong)
              .leftMap(_ => s"invalid skolem id: $idStr")
              .map { id =>
                Type.TyVar(Type.Var.Skolem(name, kind, ex, id))
              }
          }
      case EList(ESymbol("meta") :: kindEdn :: EBool(ex) :: idEdn :: Nil) =>
        (decodeKind(kindEdn), asStringAtom(idEdn)).tupled.flatMap {
          case (kind, idStr) =>
            Either
              .catchNonFatal(idStr.toLong)
              .leftMap(_ => s"invalid meta id: $idStr")
              .map { id =>
                Type.TyMeta(
                  Type.Meta(
                    kind,
                    id,
                    ex,
                    level = 0,
                    RefSpace.constRef(Option.empty)
                  )
                )
              }
        }
      case other =>
        err(s"invalid type leaf: ${rendered(other)}")
    }

  def decodeType(edn: Edn): ErrorOr[Type] =
    edn match {
      case EList(ESymbol("forall") :: bindersEdn :: onEdn :: Nil) =>
        for {
          binders <- asVector(bindersEdn)
          vars <- binders.traverse(decodeKindBinder)
          on <- decodeType(onEdn)
        } yield Type.forAll(vars, on)
      case EList(ESymbol("exists") :: bindersEdn :: onEdn :: Nil) =>
        for {
          binders <- asVector(bindersEdn)
          vars <- binders.traverse(decodeKindBinder)
          on <- decodeType(onEdn)
        } yield Type.exists(vars, on)
      case EList(head :: args) =>
        for {
          fn <- decodeTypeLeaf(head)
          decodedArgs <- args.traverse(decodeType)
        } yield Type.applyAll(fn, decodedArgs)
      case _ =>
        decodeTypeLeaf(edn)
    }

  given typeCodec: EdnCodec[Type] with {
    def encode(a: Type): Edn = encodeType(a)
    def decode(edn: Edn): ErrorOr[Type] = decodeType(edn)
  }

  private def encodeLit(lit: Lit): Edn =
    lit match {
      case Lit.Integer(i) =>
        EList(List(sym("int"), str(i.toString)))
      case Lit.Str(s) =>
        EList(List(sym("str"), str(s)))
      case c @ Lit.Chr(_) =>
        EList(List(sym("char"), str(c.asStr)))
      case f: Lit.Float64 =>
        EList(List(sym("f64"), str(Lit.Float64.toLiteralString(f))))
    }

  private def decodeLit(edn: Edn): ErrorOr[Lit] =
    edn match {
      case EList(ESymbol("int") :: valueEdn :: Nil) =>
        asStringAtom(valueEdn).flatMap { s =>
          Either
            .catchNonFatal(new java.math.BigInteger(s))
            .leftMap(_ => s"invalid integer literal: $s")
            .map(Lit.Integer(_))
        }
      case EList(ESymbol("str") :: EString(value) :: Nil) =>
        Right(Lit.Str(value))
      case EList(ESymbol("char") :: EString(value) :: Nil) =>
        if (value.codePointCount(0, value.length) == 1)
          Right(Lit.Chr.fromCodePoint(value.codePointAt(0)))
        else err(s"char literal must have one codepoint: $value")
      case EList(ESymbol("f64") :: valueEdn :: Nil) =>
        asStringAtom(valueEdn).flatMap(s =>
          parseAllWith("float64 literal", s, Lit.float64Parser).map(identity)
        )
      case other =>
        err(s"invalid literal encoding: ${rendered(other)}")
    }

  private def encodePattern(
      pat: Pattern[(PackageName, Constructor), Type],
      quotePackageNames: Boolean
  ): Edn =
    pat match {
      case Pattern.WildCard =>
        EList(List(sym("wild")))
      case Pattern.Literal(lit) =>
        EList(List(sym("plit"), encodeLit(lit)))
      case Pattern.Var(name) =>
        EList(List(sym("pvar"), nameAtom(name.sourceCodeRepr)))
      case Pattern.Named(name, p) =>
        EList(
          List(
            sym("pnamed"),
            nameAtom(name.sourceCodeRepr),
            encodePattern(p, quotePackageNames)
          )
        )
      case Pattern.StrPat(parts) =>
        EList(
          List(
            sym("pstr"),
            EVector(parts.toList.map {
              case StrPart.WildStr      => kw("wild-str")
              case StrPart.WildChar     => kw("wild-char")
              case StrPart.NamedStr(n)  =>
                EList(List(sym("named-str"), nameAtom(n.sourceCodeRepr)))
              case StrPart.NamedChar(n) =>
                EList(List(sym("named-char"), nameAtom(n.sourceCodeRepr)))
              case StrPart.LitStr(s)    =>
                EList(List(sym("lit-str"), str(s)))
            })
          )
        )
      case Pattern.ListPat(parts) =>
        EList(
          List(
            sym("plist"),
            EVector(parts.map {
              case ListPart.WildList      => kw("wild-list")
              case ListPart.NamedList(n)  =>
                EList(List(sym("named-list"), nameAtom(n.sourceCodeRepr)))
              case ListPart.Item(pat)     =>
                EList(List(sym("item"), encodePattern(pat, quotePackageNames)))
            })
          )
        )
      case Pattern.Annotation(pattern, tpe) =>
        EList(List(sym("pann"), encodePattern(pattern, quotePackageNames), encodeType(tpe)))
      case Pattern.PositionalStruct((pack, cons), params) =>
        EList(
          List(
            sym("pstruct"),
            constructorRefAtom(pack, cons, quotePackageNames),
            EVector(params.map(encodePattern(_, quotePackageNames)))
          )
        )
      case Pattern.Union(head, rest) =>
        EList(
          List(
            sym("punion"),
            EVector((head :: rest.toList).map(encodePattern(_, quotePackageNames)))
          )
        )
    }

  private def decodePattern(
      edn: Edn
  ): ErrorOr[Pattern[(PackageName, Constructor), Type]] =
    edn match {
      case EList(ESymbol("wild") :: Nil) =>
        Right(Pattern.WildCard)
      case EList(ESymbol("wildcard") :: Nil) =>
        Right(Pattern.WildCard)
      case EList(ESymbol("plit") :: litEdn :: Nil) =>
        decodeLit(litEdn).map(Pattern.Literal(_))
      case EList(ESymbol("pvar") :: nameEdn :: Nil) =>
        decodeBindable(nameEdn).map(Pattern.Var(_))
      case EList(ESymbol("pnamed") :: nameEdn :: patEdn :: Nil) =>
        (decodeBindable(nameEdn), decodePattern(patEdn)).mapN(Pattern.Named(_, _))
      case EList(ESymbol("pstr") :: partsEdn :: Nil) =>
        for {
          partsRaw <- asVector(partsEdn)
          parts <- partsRaw.traverse {
            case EKeyword("wild-str") =>
              Right(StrPart.WildStr)
            case EKeyword("wild-char") =>
              Right(StrPart.WildChar)
            case EList(ESymbol("named-str") :: nameEdn :: Nil) =>
              decodeBindable(nameEdn).map(StrPart.NamedStr(_))
            case EList(ESymbol("named-char") :: nameEdn :: Nil) =>
              decodeBindable(nameEdn).map(StrPart.NamedChar(_))
            case EList(ESymbol("lit-str") :: EString(value) :: Nil) =>
              Right(StrPart.LitStr(value))
            case other =>
              err[StrPart](s"invalid string pattern part: ${rendered(other)}")
          }
          nel <- NonEmptyList
            .fromList(parts)
            .toRight("string pattern cannot be empty")
        } yield Pattern.StrPat(nel)
      case EList(ESymbol("plist") :: partsEdn :: Nil) =>
        for {
          partsRaw <- asVector(partsEdn)
          parts <- partsRaw.traverse {
            case EKeyword("wild-list") =>
              Right(ListPart.WildList)
            case EList(ESymbol("named-list") :: nameEdn :: Nil) =>
              decodeBindable(nameEdn).map(ListPart.NamedList(_))
            case EList(ESymbol("item") :: itemEdn :: Nil) =>
              decodePattern(itemEdn).map(ListPart.Item(_))
            case other =>
              err[ListPart[Pattern[(PackageName, Constructor), Type]]](
                s"invalid list pattern part: ${rendered(other)}"
              )
          }
        } yield Pattern.ListPat(parts)
      case EList(ESymbol("pann") :: patEdn :: typeEdn :: Nil) =>
        (decodePattern(patEdn), decodeType(typeEdn)).mapN(Pattern.Annotation(_, _))
      case EList(ESymbol("pstruct") :: fqnEdn :: paramsEdn :: Nil) =>
        for {
          fqn <- asStringAtom(fqnEdn)
          idx <- {
            val last = fqn.lastIndexOf('/')
            if ((last <= 0) || (last >= (fqn.length - 1)))
              err[Int](s"invalid constructor reference: $fqn")
            else Right(last)
          }
          pack <- parseAllWith("package name", fqn.substring(0, idx), PackageName.parser)
          cons <- parseAllWith("constructor", fqn.substring(idx + 1), Identifier.consParser)
          paramsRaw <- asVector(paramsEdn)
          params <- paramsRaw.traverse(decodePattern)
        } yield Pattern.PositionalStruct((pack, cons), params)
      case EList(ESymbol("punion") :: patsEdn :: Nil) =>
        for {
          patsRaw <- asVector(patsEdn)
          pats <- patsRaw.traverse(decodePattern)
          head <- pats.headOption.toRight("union requires at least two patterns")
          tail = pats.drop(1)
          _ <- Either.cond(tail.nonEmpty, (), "union requires at least two patterns")
        } yield Pattern.union(head, tail)
      case other =>
        err(s"invalid pattern: ${rendered(other)}")
    }

  given patternCodec: EdnCodec[Pattern[(PackageName, Constructor), Type]] with {
    def encode(a: Pattern[(PackageName, Constructor), Type]): Edn =
      encodePattern(a, quotePackageNames = false)
    def decode(edn: Edn): ErrorOr[Pattern[(PackageName, Constructor), Type]] =
      decodePattern(edn)
  }

  private def encodeQuant(q: TypedExpr.Quantification): Edn =
    EList(
      List(
        sym(if (q.opensValue) "open-quant" else "quant"),
        EVector(q.forallList.map(encodeKindBinder)),
        EVector(q.existList.map(encodeKindBinder))
      )
    )

  private def decodeQuant(edn: Edn): ErrorOr[TypedExpr.Quantification] =
    edn match {
      case EList(ESymbol(mode @ ("quant" | "open-quant")) :: forallEdn :: existsEdn :: Nil) =>
        for {
          forallRaw <- asVector(forallEdn)
          existsRaw <- asVector(existsEdn)
          foralls <- forallRaw.traverse(decodeKindBinder)
          exists <- existsRaw.traverse(decodeKindBinder)
          quant <-
            (mode, foralls) match {
              case ("open-quant", Nil) =>
                NonEmptyList.fromList(exists).map(TypedExpr.Quantification.Opening(_))
                  .toRight("an existential opening must bind types")
              case ("open-quant", _) => Left("an existential opening only binds hidden types")
              case _ => TypedExpr.Quantification.fromLists(foralls, exists)
                .toRight("quantification cannot be empty")
            }
        } yield quant
      case other =>
        err(s"invalid quantification: ${rendered(other)}")
    }

  private def encodeSolvedQuantifierMap(
      solved: scala.collection.immutable.SortedMap[Type.Var.Bound, (Kind, Type)]
  ): Edn =
    EVector(solved.toList.map { case (b, (k, tpe)) =>
      EVector(List(encodeKindBinder((b, k)), encodeType(tpe)))
    })

  private def decodeSolvedQuantifierMap(
      edn: Edn
  ): ErrorOr[scala.collection.immutable.SortedMap[Type.Var.Bound, (Kind, Type)]] =
    for {
      raw <- asVector(edn)
      parsed <- raw.toList.traverse {
        case EVector(List(binderEdn, typeEdn)) =>
          (decodeKindBinder(binderEdn), decodeType(typeEdn))
            .mapN { case ((b, k), tpe) => (b, (k, tpe)) }
        case other =>
          err[(Type.Var.Bound, (Kind, Type))](
            s"invalid quantifier solution: ${rendered(other)}"
          )
      }
    } yield scala.collection.immutable.SortedMap.from(parsed)(
      using Ordering.by[Type.Var.Bound, String](_.name)
    )

  private def encodeQuantifierEvidence(
      qev: TypedExpr.QuantifierEvidence
  ): Edn =
    EList(
      List(
        sym("qe"),
        encodeType(qev.sourceAtSolve),
        encodeType(qev.targetAtSolve),
        encodeSolvedQuantifierMap(qev.forallSolved),
        encodeSolvedQuantifierMap(qev.existsHidden)
      )
    )

  private def decodeQuantifierEvidence(
      edn: Edn
  ): ErrorOr[TypedExpr.QuantifierEvidence] =
    edn match {
      case EList(
            ESymbol("qe") :: sourceEdn :: targetEdn :: forallEdn :: existsEdn :: Nil
          ) =>
        (
          decodeType(sourceEdn),
          decodeType(targetEdn),
          decodeSolvedQuantifierMap(forallEdn),
          decodeSolvedQuantifierMap(existsEdn)
        ).mapN(TypedExpr.QuantifierEvidence(_, _, _, _))
      case other =>
        err(s"invalid quantifier evidence: ${rendered(other)}")
    }

  private def encodeSubtypeProof(proof: SubtypeProof): Edn = {
    import SubtypeProof.{Argument, Derivation}

    def step(name: String, args: List[Edn], body: SubtypeProof): Edn =
      EList(List(sym(name), EVector(args), encodeSubtypeProof(body)))

    proof match {
      case Derivation.Same => sym("same")
      case Derivation.Apply(prefix, argument) =>
        val arg = argument match {
          case Argument.Co(p)     => EList(List(sym("co"), encodeSubtypeProof(p)))
          case Argument.Contra(p) => EList(List(sym("contra"), encodeSubtypeProof(p)))
          case Argument.Invariant(lr, rl) =>
            EList(List(sym("invariant"), encodeSubtypeProof(lr), encodeSubtypeProof(rl)))
          case Argument.Phantom => sym("phantom")
        }
        EList(List(sym("apply"), encodeSubtypeProof(prefix), arg))
      case Derivation.ForallLeft(ws, body) => step("forall-left", ws.toList.map(encodeType), body)
      case Derivation.ExistsRight(ws, body) => step("exists-right", ws.toList.map(encodeType), body)
      case Derivation.ForallRight(ns, body) => step("forall-right", ns.toList.map(b => nameAtom(b.name)), body)
      case Derivation.ExistsLeft(ns, body) => step("exists-left", ns.toList.map(b => nameAtom(b.name)), body)
      case Derivation.LiftForall(path, body) => step("lift-forall", path.toList.map(i => sym(i.toString)), body)
      case Derivation.Rebase(source, body) =>
        EList(List(sym("prenex-source"), encodeType(source), encodeSubtypeProof(body)))
    }
  }

  private def decodeSubtypeProof(edn: Edn): ErrorOr[SubtypeProof] = {
    import SubtypeProof.{Argument, Derivation}

    def args[A](values: Edn)(decode: Edn => ErrorOr[A]): ErrorOr[NonEmptyList[A]] =
      asVector(values).flatMap(_.traverse(decode))
        .flatMap(items => NonEmptyList.fromList(items).toRight("empty subtype proof step"))

    def name(e: Edn): ErrorOr[Type.Var.Bound] =
      asStringAtom(e).map(Type.Var.Bound(_))

    def index(e: Edn): ErrorOr[Int] =
      e match {
        case ESymbol(s) => s.toIntOption.filter(_ >= 0).toRight("invalid subtype proof path")
        case _          => Left("invalid subtype proof path")
      }

    def arg(e: Edn): ErrorOr[Argument[Type.Var.Bound]] =
      e match {
        case ESymbol("phantom") => Right(Argument.Phantom)
        case EList(ESymbol("co") :: p :: Nil) => decodeSubtypeProof(p).map(Argument.Co(_))
        case EList(ESymbol("contra") :: p :: Nil) => decodeSubtypeProof(p).map(Argument.Contra(_))
        case EList(ESymbol("invariant") :: lr :: rl :: Nil) =>
          (decodeSubtypeProof(lr), decodeSubtypeProof(rl)).mapN(Argument.Invariant(_, _))
        case _ => Left("invalid subtype proof argument")
      }

    edn match {
      case ESymbol("same") => Right(Derivation.Same)
      case EList(ESymbol("apply") :: prefix :: argument :: Nil) =>
        (decodeSubtypeProof(prefix), arg(argument)).mapN(Derivation.Apply(_, _))
      case EList(ESymbol("forall-left") :: ws :: body :: Nil) =>
        (args(ws)(decodeType), decodeSubtypeProof(body)).mapN(Derivation.ForallLeft(_, _))
      case EList(ESymbol("exists-right") :: ws :: body :: Nil) =>
        (args(ws)(decodeType), decodeSubtypeProof(body)).mapN(Derivation.ExistsRight(_, _))
      case EList(ESymbol("forall-right") :: ns :: body :: Nil) =>
        (args(ns)(name), decodeSubtypeProof(body)).mapN(Derivation.ForallRight(_, _))
      case EList(ESymbol("exists-left") :: ns :: body :: Nil) =>
        (args(ns)(name), decodeSubtypeProof(body)).mapN(Derivation.ExistsLeft(_, _))
      case EList(ESymbol("lift-forall") :: path :: body :: Nil) =>
        (args(path)(index), decodeSubtypeProof(body)).mapN(Derivation.LiftForall(_, _))
      case EList(ESymbol("prenex-source") :: source :: body :: Nil) =>
        (decodeType(source), decodeSubtypeProof(body)).mapN(Derivation.Rebase(_, _))
      case _ => Left("invalid subtype proof rule")
    }
  }

  private def encodeTypedExpr(
      te: TypedExpr[Unit],
      quotePackageNames: Boolean = false
  ): Edn =
    te match {
      case TypedExpr.Generic(quant, in) =>
        EList(
          List(sym("generic"), encodeQuant(quant), encodeTypedExpr(in, quotePackageNames))
        )
      case TypedExpr.Annotation(_, _, Some(_: TypedExpr.PendingOpening)) =>
        sys.error("cannot serialize an unscoped existential opening")
      case TypedExpr.Annotation(term, coerce, None) =>
        EList(
          List(sym("widen"), encodeType(coerce), encodeTypedExpr(term, quotePackageNames))
        )
      case TypedExpr.Annotation(term, coerce, Some(TypedExpr.SubtypeEvidence(proof))) =>
        EList(List(sym("certify"), encodeType(coerce), encodeSubtypeProof(proof),
          encodeTypedExpr(term, quotePackageNames)))
      case TypedExpr.Annotation(term, coerce, Some(qev: TypedExpr.QuantifierEvidence)) =>
        EList(
          List(
            sym("instantiate"),
            encodeType(coerce),
            encodeQuantifierEvidence(qev),
            encodeTypedExpr(term, quotePackageNames)
          )
        )
      case TypedExpr.AnnotatedLambda(args, expr, ()) =>
        EList(
          List(
            sym("lambda"),
            EVector(args.toList.map { case (name, tpe) =>
              EVector(List(nameAtom(name.sourceCodeRepr), encodeType(tpe)))
            }),
            encodeTypedExpr(expr, quotePackageNames)
          )
        )
      case TypedExpr.Local(name, tpe, ()) =>
        EList(List(sym("local"), nameAtom(name.sourceCodeRepr), encodeType(tpe)))
      case TypedExpr.Global(pack, name, tpe, ()) =>
        EList(
          List(
            sym("global"),
            packageNameAtom(pack, quotePackageNames),
            nameAtom(name.sourceCodeRepr),
            encodeType(tpe)
          )
        )
      case app @ TypedExpr.App(fn, args, result, ()) =>
        def encodeChild(child: TypedExpr[Unit]): Edn =
          encodeTypedExpr(child, quotePackageNames)

        def encodeApp(callee: TypedExpr[Unit], args: List[Edn], result: Type): Edn =
          EList(List(sym("app"), encodeChild(callee), EVector(args), encodeType(result)))

        TypedExpr.flattenApp2(app) match {
          case Some((steps, last)) =>
            steps.toList.foldRight(encodeChild(last)) { (step, tail) =>
              encodeApp(step.fn, encodeChild(step.arg) :: tail :: Nil, step.result)
            }
          case None =>
            encodeApp(fn, args.toList.map(encodeChild), result)
        }
      case TypedExpr.Let(arg, expr, in, rec, ()) =>
        EList(
          List(
            sym(if (rec.isRecursive) "letrec" else "let"),
            nameAtom(arg.sourceCodeRepr),
            encodeTypedExpr(expr, quotePackageNames),
            encodeTypedExpr(in, quotePackageNames)
          )
        )
      case TypedExpr.Loop(args, body, ()) =>
        EList(
          List(
            sym("loop"),
            EVector(args.toList.map { case (name, rhs) =>
              EVector(List(nameAtom(name.sourceCodeRepr), encodeTypedExpr(rhs, quotePackageNames)))
            }),
            encodeTypedExpr(body, quotePackageNames)
          )
        )
      case TypedExpr.Recur(args, tpe, ()) =>
        EList(
          List(
            sym("recur"),
            EVector(args.toList.map(encodeTypedExpr(_, quotePackageNames))),
            encodeType(tpe)
          )
        )
      case TypedExpr.Literal(lit, tpe, ()) =>
        EList(List(sym("lit"), encodeLit(lit), encodeType(tpe)))
      case m @ TypedExpr.Match(arg, branches, ()) =>
        EList(
          List(
            sym(m.matchKind.keyword),
            encodeTypedExpr(arg, quotePackageNames),
            EVector(branches.toList.map { branch =>
              branch.guardNode match {
                case None =>
                  EList(
                    List(
                      sym("branch"),
                      encodePattern(branch.pattern, quotePackageNames),
                      encodeTypedExpr(branch.expr, quotePackageNames)
                    )
                  )
                case Some(g) =>
                  EList(
                    List(
                      sym("branch"),
                      encodePattern(branch.pattern, quotePackageNames),
                      encodeBranchGuard(g, quotePackageNames),
                      encodeTypedExpr(branch.expr, quotePackageNames)
                    )
                  )
              }
            })
          )
        )
    }

  private def encodeBranchGuard(
      guard: TypedExpr.BranchGuard[Unit],
      quotePackageNames: Boolean
  ): Edn =
    guard match {
      case TypedExpr.BoolGuard(expr) =>
        EList(List(sym("bool-guard"), encodeTypedExpr(expr, quotePackageNames)))
      case TypedExpr.MatchGuard(argExpr, pattern, guardExpr) =>
        val suffix = guardExpr.toList.map(encodeTypedExpr(_, quotePackageNames))
        EList(
          sym("match-guard") ::
            encodeTypedExpr(argExpr, quotePackageNames) ::
            encodePattern(pattern, quotePackageNames) ::
            suffix
        )
    }

  private def decodeBranchGuard(edn: Edn): ErrorOr[TypedExpr.BranchGuard[Unit]] =
    edn match {
      case EList(ESymbol("bool-guard") :: exprEdn :: Nil) =>
        decodeTypedExpr(exprEdn).map(TypedExpr.BoolGuard(_))
      case EList(ESymbol("match-guard") :: argEdn :: patternEdn :: Nil) =>
        (decodeTypedExpr(argEdn), decodePattern(patternEdn)).mapN { (argExpr, pattern) =>
          TypedExpr.MatchGuard(argExpr, pattern, None)(using Region.empty)
        }
      case EList(
            ESymbol("match-guard") :: argEdn :: patternEdn :: guardEdn :: Nil
          ) =>
        (
          decodeTypedExpr(argEdn),
          decodePattern(patternEdn),
          decodeTypedExpr(guardEdn)
        ).mapN { (argExpr, pattern, guardExpr) =>
          TypedExpr.MatchGuard(argExpr, pattern, Some(guardExpr))(using Region.empty)
        }
      case other =>
        // Backward-compatible decoder for older serialized branch shapes.
        decodeTypedExpr(other).map(TypedExpr.BoolGuard(_))
    }

  private def decodeTypedExpr(edn: Edn): ErrorOr[TypedExpr[Unit]] =
    edn match {
      case EList(ESymbol("generic") :: quantEdn :: inEdn :: Nil) =>
        (decodeQuant(quantEdn), decodeTypedExpr(inEdn)).mapN(TypedExpr.Generic(_, _))
      case EList(ESymbol("widen") :: typeEdn :: termEdn :: Nil) =>
        (decodeType(typeEdn), decodeTypedExpr(termEdn)).mapN {
          (coerce, term) => TypedExpr.Annotation(term, coerce, None)
        }
      case EList(
            ESymbol("instantiate") :: typeEdn :: evidenceEdn :: termEdn :: Nil
          ) =>
        (
          decodeType(typeEdn),
          decodeQuantifierEvidence(evidenceEdn),
          decodeTypedExpr(termEdn)
        ).mapN { (coerce, qev, term) =>
          TypedExpr.Annotation(term, coerce, Some(qev))
        }
      case EList(ESymbol("certify") :: typeEdn :: proofEdn :: termEdn :: Nil) =>
        (decodeType(typeEdn), decodeSubtypeProof(proofEdn), decodeTypedExpr(termEdn))
          .mapN { (coerce, proof, term) =>
            TypedExpr.Annotation(term, coerce, Some(TypedExpr.SubtypeEvidence(proof)))
          }
      case EList(ESymbol("ann") :: typeEdn :: termEdn :: Nil) =>
        // Backward-compatible decoder for older serialized forms.
        (decodeType(typeEdn), decodeTypedExpr(termEdn)).mapN {
          (coerce, term) => TypedExpr.Annotation(term, coerce, None)
        }
      case EList(ESymbol("lambda") :: argsEdn :: bodyEdn :: Nil) =>
        for {
          argsRaw <- asVector(argsEdn)
          args <- argsRaw.traverse {
            case EVector(List(nameEdn, typeEdn)) =>
              (decodeBindable(nameEdn), decodeType(typeEdn)).tupled
            case other =>
              err[(Bindable, Type)](s"invalid lambda arg: ${rendered(other)}")
          }
          nel <- NonEmptyList.fromList(args).toRight("lambda args cannot be empty")
          body <- decodeTypedExpr(bodyEdn)
        } yield TypedExpr.AnnotatedLambda(nel, body, ())
      case EList(ESymbol("local") :: nameEdn :: typeEdn :: Nil) =>
        (decodeBindable(nameEdn), decodeType(typeEdn)).mapN(TypedExpr.Local(_, _, ()))
      case EList(ESymbol("global") :: packEdn :: nameEdn :: typeEdn :: Nil) =>
        (
          decodePackageName(packEdn),
          decodeIdentifier(nameEdn),
          decodeType(typeEdn)
        ).mapN(TypedExpr.Global(_, _, _, ()))
      case EList(ESymbol("app") :: fnEdn :: argsEdn :: resultEdn :: Nil) =>
        for {
          fn <- decodeTypedExpr(fnEdn)
          argsRaw <- asVector(argsEdn)
          args <- argsRaw.traverse(decodeTypedExpr)
          nel <- NonEmptyList.fromList(args).toRight("app args cannot be empty")
          res <- decodeType(resultEdn)
        } yield TypedExpr.App(fn, nel, res, ())
      case EList(ESymbol("let") :: nameEdn :: rhsEdn :: bodyEdn :: Nil) =>
        (decodeBindable(nameEdn), decodeTypedExpr(rhsEdn), decodeTypedExpr(bodyEdn))
          .mapN(TypedExpr.Let(_, _, _, RecursionKind.NonRecursive, ()))
      case EList(ESymbol("letrec") :: nameEdn :: rhsEdn :: bodyEdn :: Nil) =>
        (decodeBindable(nameEdn), decodeTypedExpr(rhsEdn), decodeTypedExpr(bodyEdn))
          .mapN(TypedExpr.Let(_, _, _, RecursionKind.Recursive, ()))
      case EList(ESymbol("loop") :: argsEdn :: bodyEdn :: Nil) =>
        for {
          argsRaw <- asVector(argsEdn)
          args <- argsRaw.traverse {
            case EVector(List(nameEdn, rhsEdn)) =>
              (decodeBindable(nameEdn), decodeTypedExpr(rhsEdn)).tupled
            case other =>
              err[(Bindable, TypedExpr[Unit])](
                s"invalid loop binding: ${rendered(other)}"
              )
          }
          nel <- NonEmptyList.fromList(args).toRight("loop args cannot be empty")
          body <- decodeTypedExpr(bodyEdn)
        } yield TypedExpr.Loop(nel, body, ())
      case EList(ESymbol("recur") :: argsEdn :: typeEdn :: Nil) =>
        for {
          argsRaw <- asVector(argsEdn)
          args <- argsRaw.traverse(decodeTypedExpr)
          nel <- NonEmptyList.fromList(args).toRight("recur args cannot be empty")
          tpe <- decodeType(typeEdn)
        } yield TypedExpr.Recur(nel, tpe, ())
      case EList(ESymbol("lit") :: litEdn :: typeEdn :: Nil) =>
        (decodeLit(litEdn), decodeType(typeEdn)).mapN(TypedExpr.Literal(_, _, ()))
      case EList(ESymbol(matchKeyword) :: argEdn :: branchesEdn :: Nil)
          if Set("match", "recur", "loop")(matchKeyword) =>
        for {
          arg <- decodeTypedExpr(argEdn)
          branchesRaw <- asVector(branchesEdn)
          branches <- branchesRaw.traverse {
            case EList(ESymbol("branch") :: patEdn :: exprEdn :: Nil) =>
              (decodePattern(patEdn), decodeTypedExpr(exprEdn)).mapN {
                (pat, expr) => TypedExpr.Branch(pat, None, expr)(using Region.empty)
              }
            case EList(
                  ESymbol("branch") :: patEdn :: guardEdn :: exprEdn :: Nil
                ) =>
              (
                decodePattern(patEdn),
                decodeBranchGuard(guardEdn),
                decodeTypedExpr(exprEdn)
              ).mapN { (pat, guard, expr) =>
                TypedExpr.Branch.fromGuardNode(pat, Some(guard), expr)(using
                  Region.empty
                )
              }
            case other =>
              err[TypedExpr.Branch[Unit]](s"invalid branch: ${rendered(other)}")
          }
          nel <- NonEmptyList.fromList(branches).toRight("match branches cannot be empty")
          matchKind <- matchKeyword match {
            case "match" => Right(MatchKind.Match)
            case "recur" => Right(MatchKind.Recur)
            case "loop"  => Right(MatchKind.Loop)
            case other   => Left(s"invalid match keyword: $other")
          }
        } yield TypedExpr.Match(matchKind, arg, nel, ())
      case other =>
        err(s"invalid typed expression: ${rendered(other)}")
    }

  given typedExprCodec: EdnCodec[TypedExpr[Unit]] with {
    def encode(a: TypedExpr[Unit]): Edn = encodeTypedExpr(a)
    def decode(edn: Edn): ErrorOr[TypedExpr[Unit]] = decodeTypedExpr(edn)
  }

  private def encodeConstructorFn(cf: ConstructorFn[Kind.Arg]): Edn = {
    val base = List(sym("constructor-fn"), nameAtom(cf.name.sourceCodeRepr))
    val attrs =
      List(
        if (cf.args.isEmpty) None
        else
          Some(
            kw("fields") -> EVector(cf.args.map { param =>
              val defaultPart =
                param.defaultBinding match {
                  case None =>
                    Nil
                  case Some(defaultName) =>
                    nameAtom(defaultName.sourceCodeRepr) ::
                      param.defaultType.toList.map(encodeType)
                }
              EVector(
                List(nameAtom(param.name.sourceCodeRepr), encodeType(param.tpe)) ++
                  defaultPart
              )
            })
          ),
        if (cf.exists.isEmpty) None
        else
          Some(
            kw("exists") -> EVector(cf.exists.map(encodeKindArgBinder))
          )
      ).flatten

    EList(base ++ attrs.flatMap { case (k, v) => List(k, v) })
  }

  private def decodeConstructorFn(edn: Edn): ErrorOr[ConstructorFn[Kind.Arg]] =
    edn match {
      case EList(ESymbol("constructor-fn") :: nameEdn :: rest) =>
        for {
          name <- decodeConstructor(nameEdn)
          kv <- decodeKeywordArgs(rest)
          fields <- optionalField(kv, "fields") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(
                _.traverse {
                  case EVector(List(nameEdn, typeEdn)) =>
                    (decodeBindable(nameEdn), decodeType(typeEdn)).mapN {
                      ConstructorParam(_, _, None, None)
                    }
                  case EVector(List(nameEdn, typeEdn, defaultEdn)) =>
                    (
                      decodeBindable(nameEdn),
                      decodeType(typeEdn),
                      decodeBindable(defaultEdn)
                    ).mapN { (name, tpe, defaultName) =>
                      ConstructorParam(name, tpe, Some(defaultName), None)
                    }
                  case EVector(List(nameEdn, typeEdn, defaultEdn, defaultTypeEdn)) =>
                    (
                      decodeBindable(nameEdn),
                      decodeType(typeEdn),
                      decodeBindable(defaultEdn),
                      decodeType(defaultTypeEdn)
                    ).mapN { (name, tpe, defaultName, defaultType) =>
                      ConstructorParam(
                        name,
                        tpe,
                        Some(defaultName),
                        Some(defaultType)
                      )
                    }
                  case other =>
                    err[ConstructorParam](
                      s"invalid constructor field: ${rendered(other)}"
                    )
                }
              )
          }
          exists <- optionalField(kv, "exists") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeKindArgBinder))
          }
        } yield ConstructorFn(name = name, args = fields, exists = exists)
      case other =>
        err(s"invalid constructor-fn: ${rendered(other)}")
    }

  private def encodeDefinedType(
      dt: DefinedType[Kind.Arg],
      quotePackageNames: Boolean = false
  ): Edn = {
    val base = List(
      sym("defined-type"),
      packageNameAtom(dt.packageName, quotePackageNames),
      nameAtom(dt.name.asString)
    )
    val attrs =
      List(
        if (dt.annotatedTypeParams.isEmpty) None
        else
          Some(
            kw("params") -> EVector(dt.annotatedTypeParams.map(encodeKindArgBinder))
          ),
        if (dt.constructors.isEmpty) None
        else
          Some(
            kw("constructors") -> EVector(dt.constructors.map(encodeConstructorFn))
          )
      ).flatten

    EList(base ++ attrs.flatMap { case (k, v) => List(k, v) })
  }

  private def decodeDefinedType(edn: Edn): ErrorOr[DefinedType[Kind.Arg]] =
    edn match {
      case EList(ESymbol("defined-type") :: packageEdn :: nameEdn :: rest) =>
        for {
          packageName <- decodePackageName(packageEdn)
          name <- decodeTypeName(nameEdn)
          kv <- decodeKeywordArgs(rest)
          params <- optionalField(kv, "params") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeKindArgBinder))
          }
          constructors <- optionalField(kv, "constructors") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeConstructorFn))
          }
        } yield DefinedType(
          packageName = packageName,
          name = name,
          annotatedTypeParams = params,
          constructors = constructors
        )
      case other =>
        err(s"invalid defined type: ${rendered(other)}")
    }

  private def encodeTypeAlias(
      ta: TypeAlias[Kind.Arg],
      quotePackageNames: Boolean = false
  ): Edn = {
    val base = List(
      sym("type-alias"),
      packageNameAtom(ta.packageName, quotePackageNames),
      nameAtom(ta.name.asString)
    )
    val attrs =
      List(
        if (ta.annotatedTypeParams.isEmpty) None
        else
          Some(
            kw("params") -> EVector(ta.annotatedTypeParams.map(encodeKindArgBinder))
          ),
        Some(kw("rhs") -> encodeType(ta.rhs))
      ).flatten

    EList(base ++ attrs.flatMap { case (k, v) => List(k, v) })
  }

  private def decodeTypeAlias(edn: Edn): ErrorOr[TypeAlias[Kind.Arg]] =
    edn match {
      case EList(ESymbol("type-alias") :: packageEdn :: nameEdn :: rest) =>
        for {
          packageName <- decodePackageName(packageEdn)
          name <- decodeTypeName(nameEdn)
          kv <- decodeKeywordArgs(rest)
          params <- optionalField(kv, "params") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeKindArgBinder))
          }
          rhs <- requiredField(kv, "rhs").flatMap(decodeType)
        } yield TypeAlias(
          packageName = packageName,
          name = name,
          annotatedTypeParams = params,
          rhs = rhs
        )
      case other =>
        err(s"invalid type alias: ${rendered(other)}")
    }

  private def encodeReferant(ref: Referant[Kind.Arg]): Edn =
    ref match {
      case Referant.Value(tpe) =>
        EList(List(sym("ref-value"), encodeType(tpe)))
      case Referant.DefinedT(dt) =>
        EList(List(sym("ref-defined"), encodeDefinedType(dt)))
      case Referant.TypeAliasT(ta) =>
        EList(List(sym("ref-alias"), encodeTypeAlias(ta)))
      case Referant.Constructor(dt, fn) =>
        EList(List(sym("ref-constructor"), encodeDefinedType(dt), encodeConstructorFn(fn)))
    }

  private def decodeReferant(edn: Edn): ErrorOr[Referant[Kind.Arg]] =
    edn match {
      case EList(ESymbol("ref-value") :: typeEdn :: Nil) =>
        decodeType(typeEdn).map(Referant.Value(_))
      case EList(ESymbol("ref-defined") :: dtEdn :: Nil) =>
        decodeDefinedType(dtEdn).map(Referant.DefinedT(_))
      case EList(ESymbol("ref-alias") :: taEdn :: Nil) =>
        decodeTypeAlias(taEdn).map(Referant.TypeAliasT(_))
      case EList(ESymbol("ref-constructor") :: dtEdn :: fnEdn :: Nil) =>
        (decodeDefinedType(dtEdn), decodeConstructorFn(fnEdn)).mapN {
          (dt, fn) => Referant.Constructor(dt, fn)
        }
      case other =>
        err(s"invalid referant: ${rendered(other)}")
    }

  private def encodeImportedName(
      in: ImportedName[NonEmptyList[Referant[Kind.Arg]]]
  ): Edn = {
    val itemKind =
      in match {
        case ImportedName.OriginalName(_, _) => kw("original")
        case ImportedName.Renamed(_, _, _)   => kw("renamed")
      }

    EList(
      List(
        sym("item"),
        str(in.originalName.sourceCodeRepr),
        str(in.localName.sourceCodeRepr),
        EVector(in.tag.toList.map(encodeReferant)),
        kw("kind"),
        itemKind
      )
    )
  }

  private def decodeImportedName(
      edn: Edn
  ): ErrorOr[ImportedName[NonEmptyList[Referant[Kind.Arg]]]] =
    edn match {
      case EList(ESymbol("item") :: origEdn :: localEdn :: refsEdn :: rest) =>
        for {
          original <- decodeIdentifier(origEdn)
          local <- decodeIdentifier(localEdn)
          refsRaw <- asVector(refsEdn)
          refs <- refsRaw.traverse(decodeReferant)
          nel <- NonEmptyList.fromList(refs).toRight("import item referants cannot be empty")
          args <- decodeKeywordArgs(rest)
          kind <- optionalField(args, "kind") match {
            case None =>
              Right(if (original == local) "original" else "renamed")
            case Some(value) =>
              asKeyword(value).flatMap {
                case "original" => Right("original")
                case "renamed"  => Right("renamed")
                case other      => err(s"unknown import item kind: $other")
              }
          }
          res <- kind match {
            case "original" =>
              Either.cond(
                original == local,
                ImportedName.OriginalName(original, nel),
                s"import item kind :original requires matching names: ${original.sourceCodeRepr} vs ${local.sourceCodeRepr}"
              )
            case "renamed" =>
              Right(ImportedName.Renamed(original, local, nel))
            case _ =>
              err[ImportedName[NonEmptyList[Referant[Kind.Arg]]]](
                s"invalid import item kind: $kind"
              )
          }
        } yield res
      case other =>
        err(s"invalid import item: ${rendered(other)}")
    }

  private def emptyInterface(name: PackageName): Package.Interface =
    Package(name = name, imports = Nil, exports = Nil, program = ())

  private def encodeImport(
      imp: Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]
  ): Edn =
    EList(
      List(
        sym("import"),
        str(imp.pack.name.asString),
        EVector(imp.items.toList.map(encodeImportedName))
      )
    )

  private def decodeImport(
      edn: Edn
  ): ErrorOr[Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]] =
    edn match {
      case EList(ESymbol("import") :: packageEdn :: itemsEdn :: Nil) =>
        for {
          packageName <- decodePackageName(packageEdn)
          itemsRaw <- asVector(itemsEdn)
          decodedItems <- itemsRaw.traverse(decodeImportedName)
          nel <- NonEmptyList.fromList(decodedItems).toRight("import items cannot be empty")
        } yield Import(emptyInterface(packageName), nel)
      case other =>
        err(s"invalid import: ${rendered(other)}")
    }

  private def encodeExport(exp: ExportedName[Referant[Kind.Arg]]): Edn =
    exp match {
      case ExportedName.Binding(name, tag) =>
        EList(
          List(
            sym("export"),
            kw("binding"),
            str(name.sourceCodeRepr),
            encodeReferant(tag)
          )
        )
      case ExportedName.TypeName(name, tag) =>
        EList(
          List(
            sym("export"),
            kw("typename"),
            str(name.sourceCodeRepr),
            encodeReferant(tag)
          )
        )
      case ExportedName.Constructor(name, tag) =>
        EList(
          List(
            sym("export"),
            kw("constructor"),
            str(name.sourceCodeRepr),
            encodeReferant(tag)
          )
        )
    }

  private def decodeExport(edn: Edn): ErrorOr[ExportedName[Referant[Kind.Arg]]] =
    edn match {
      case EList(ESymbol("export") :: kindEdn :: nameEdn :: tagEdn :: Nil) =>
        for {
          kind <- asKeyword(kindEdn)
          tag <- decodeReferant(tagEdn)
          res <- kind match {
            case "binding" =>
              decodeBindable(nameEdn).map(ExportedName.Binding(_, tag))
            case "typename" =>
              decodeConstructor(nameEdn).map(ExportedName.TypeName(_, tag))
            case "constructor" =>
              decodeConstructor(nameEdn).map(ExportedName.Constructor(_, tag))
            case other =>
              err[ExportedName[Referant[Kind.Arg]]](s"unknown export kind: $other")
          }
        } yield res
      case other =>
        err(s"invalid export: ${rendered(other)}")
    }

  private def encodeExternal(ext: (Bindable, Type)): Edn =
    EVector(List(nameAtom(ext._1.sourceCodeRepr), encodeType(ext._2)))

  private def decodeExternal(edn: Edn): ErrorOr[(Bindable, Type)] =
    edn match {
      case EVector(List(nameEdn, typeEdn)) =>
        (decodeBindable(nameEdn), decodeType(typeEdn)).tupled
      case other =>
        err(s"invalid external definition: ${rendered(other)}")
    }

  private def encodeTopLet(
      item: (Bindable, RecursionKind, TypedExpr[Unit]),
      quotePackageNames: Boolean = false
  ): Edn = {
    val (name, rec, expr) = item
    EList(
      List(
        sym(if (rec.isRecursive) "defrec" else "def"),
        nameAtom(name.sourceCodeRepr),
        encodeTypedExpr(expr, quotePackageNames)
      )
    )
  }

  private def decodeTopLet(
      edn: Edn
  ): ErrorOr[(Bindable, RecursionKind, TypedExpr[Unit])] =
    edn match {
      case EList(ESymbol("def") :: nameEdn :: exprEdn :: Nil) =>
        (decodeBindable(nameEdn), decodeTypedExpr(exprEdn)).mapN {
          (name, expr) => (name, RecursionKind.NonRecursive, expr)
        }
      case EList(ESymbol("defrec") :: nameEdn :: exprEdn :: Nil) =>
        (decodeBindable(nameEdn), decodeTypedExpr(exprEdn)).mapN {
          (name, expr) => (name, RecursionKind.Recursive, expr)
        }
      case other =>
        err(s"invalid top-level def: ${rendered(other)}")
    }

  private def referantOrderKey(ref: Referant[Kind.Arg]): String =
    rendered(encodeReferant(ref))

  private def normalizeImportedName(
      item: ImportedName[NonEmptyList[Referant[Kind.Arg]]]
  ): ImportedName[NonEmptyList[Referant[Kind.Arg]]] = {
    val refs =
      item.tag.toList.distinct.sortBy(referantOrderKey)
    item.map(_ => NonEmptyList.fromListUnsafe(refs))
  }

  private def normalizeImport(
      imp: Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]
  ): Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]] = {
    val normalizedItems =
      imp.items.toList.map(normalizeImportedName)

    val merged = normalizedItems
      .groupBy(item => (item.originalName, item.localName))
      .values
      .map { group =>
        val head = group.head
        val refs = group.toList
          .flatMap(_.tag.toList)
          .distinct
          .sortBy(referantOrderKey)
        head.map(_ => NonEmptyList.fromListUnsafe(refs))
      }
      .toList
      .sortBy(item => (item.localName.sourceCodeRepr, item.originalName.sourceCodeRepr))

    imp.copy(items = NonEmptyList.fromListUnsafe(merged))
  }

  private def exportOrder(exp: ExportedName[Referant[Kind.Arg]]): Int =
    exp match {
      case ExportedName.TypeName(_, _)    => 0
      case ExportedName.Constructor(_, _) => 1
      case ExportedName.Binding(_, _)     => 2
    }

  private def normalizeExport(
      exp: ExportedName[Referant[Kind.Arg]]
  ): ExportedName[Referant[Kind.Arg]] = {
    val refs = exp.tag match {
      case r => r
    }
    exp match {
      case ExportedName.TypeName(name, _) =>
        ExportedName.TypeName(name, refs)
      case ExportedName.Constructor(name, _) =>
        ExportedName.Constructor(name, refs)
      case ExportedName.Binding(name, _) =>
        ExportedName.Binding(name, refs)
    }
  }

  def normalizeForRoundTrip(pack: Package.Typed[Unit]): ErrorOr[Package.Typed[Unit]] = {
    val imports1 = pack.imports
      .map(imp => imp.copy(pack = emptyInterface(imp.pack.name)))
      .map(normalizeImport)
      .sortBy(_.pack.name)
    val exports1 = pack.exports
      .map(normalizeExport)
      .distinct
      .sortBy(exp =>
        (exportOrder(exp), exp.name.sourceCodeRepr, referantOrderKey(exp.tag))
      )
    val (collisions, importMap1) =
      ImportMap.fromImports(imports1)((_, _) => ImportMap.Unify.Error)
    NonEmptyList.fromList(collisions) match {
      case Some(nel) =>
        val names = nel.toList.map { case (_, in) =>
          in.localName.sourceCodeRepr
        }.distinct.sorted
        err(s"import collisions while normalizing package ${pack.name.asString}: ${names.mkString(", ")}")
      case None =>
        val prog0 = pack.program._1
        val prog1 =
          Program(
            types = prog0.types,
            lets = prog0.lets,
            externalDefs = prog0.externalDefs,
            from = ()
          )
        Right(pack.copy(imports = imports1, exports = exports1, program = (prog1, importMap1)))
    }
  }

  private def encodePackage(pack: Package.Typed[Unit]): Edn = {
    val normalized = normalizeForRoundTrip(pack).getOrElse(pack)
    val prog = normalized.program._1

    val localTypes =
      prog.types.allDefinedTypes.filter(_.packageName == normalized.name)

    val externals =
      prog.externalDefs.flatMap { name =>
        prog.types
          .getExternalValue(normalized.name, name)
          .map(name -> _)
      }

    val exportedTypes =
      normalized.exports.collect {
        case ExportedName.TypeName(name, _) => name.sourceCodeRepr
      }
    val exportedValues =
      normalized.exports.collect {
        case ExportedName.Binding(name, _)     => name.sourceCodeRepr
        case ExportedName.Constructor(name, _) => name.sourceCodeRepr
      }

    val attrs =
      List(
        Some(kw("imports") -> EVector(normalized.imports.map(encodeImport))),
        if (exportedTypes.isEmpty) None
        else Some(kw("exported-types") -> EVector(exportedTypes.map(str))),
        if (exportedValues.isEmpty) None
        else Some(kw("exported-values") -> EVector(exportedValues.map(str))),
        if (normalized.exports.isEmpty) None
        else Some(kw("exports") -> EVector(normalized.exports.map(encodeExport))),
        Some(kw("types") -> EVector(localTypes.map(dt => encodeDefinedType(dt)))),
        Some(kw("externals") -> EVector(externals.map(encodeExternal))),
        Some(kw("defs") -> EVector(prog.lets.map(item => encodeTopLet(item))))
      ).flatten

    EList(
      List(sym("package"), kw("name"), str(normalized.name.asString)) ++
        attrs.flatMap { case (k, v) => List(k, v) }
    )
  }

  private def decodePackage(edn: Edn): ErrorOr[Package.Typed[Unit]] =
    edn match {
      case EList(ESymbol("package") :: argsRaw) =>
        for {
          args <- decodeKeywordArgs(argsRaw)
          name <- requiredField(args, "name").flatMap(decodePackageName)
          imports <- optionalField(args, "imports") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeImport))
          }
          exports <- optionalField(args, "exports") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeExport))
          }
          definedTypes <- optionalField(args, "types") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeDefinedType))
          }
          externals <- optionalField(args, "externals") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeExternal))
          }
          lets <- optionalField(args, "defs") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeTopLet))
          }
          // local external defs are stored for this package name
          localTypeEnv = externals.foldLeft(TypeEnv.fromDefinitions(definedTypes)) {
            case (acc, (extName, tpe)) => acc.addExternalValue(name, extName, tpe)
          }
          externalDefNames = externals.map(_._1)
          (collisions, importMap) =
            ImportMap.fromImports(imports)((_, _) => ImportMap.Unify.Error)
          _ <- Either.cond(
            collisions.isEmpty,
            (),
            s"import collisions while decoding package ${name.asString}"
          )
          program =
            Program(
              types = localTypeEnv,
              lets = lets,
              externalDefs = externalDefNames,
              from = ()
            )
          pack = Package(name, imports, exports, (program, importMap))
          normalized <- normalizeForRoundTrip(pack)
        } yield normalized
      case other =>
        err(s"invalid package value: ${rendered(other)}")
    }

  given packageCodec: EdnCodec[Package.Typed[Unit]] with {
    def encode(a: Package.Typed[Unit]): Edn = encodePackage(a)
    def decode(edn: Edn): ErrorOr[Package.Typed[Unit]] = decodePackage(edn)
  }

  private def encodeInterface(iface: Package.Interface): Edn =
    EList(
      List(
        sym("interface"),
        kw("name"),
        str(iface.name.asString),
        kw("exports"),
        EVector(iface.exports.map(encodeExport))
      )
    )

  private def decodeInterface(edn: Edn): ErrorOr[Package.Interface] =
    edn match {
      case EList(ESymbol("interface") :: argsRaw) =>
        for {
          args <- decodeKeywordArgs(argsRaw)
          name <- requiredField(args, "name").flatMap(decodePackageName)
          exports <- optionalField(args, "exports") match {
            case None => Right(Nil)
            case Some(value) =>
              asVector(value).flatMap(_.traverse(decodeExport))
          }
        } yield Package(name = name, imports = Nil, exports = exports, program = ())
      case other =>
        err(s"invalid interface: ${rendered(other)}")
    }

  given interfaceCodec: EdnCodec[Package.Interface] with {
    def encode(a: Package.Interface): Edn = encodeInterface(a)
    def decode(edn: Edn): ErrorOr[Package.Interface] = decodeInterface(edn)
  }

  private def importNameForShow(
      item: ImportedName[NonEmptyList[Referant[Kind.Arg]]]
  ): Edn = {
    val original = nameAtom(item.originalName.sourceCodeRepr)
    if (item.originalName == item.localName) original
    else
      EMap(
        List(
          kw("name") -> original,
          kw("as") -> nameAtom(item.localName.sourceCodeRepr)
        )
      )
  }

  private def importRefBucket(ref: Referant[Kind.Arg]): String =
    ref match {
      case Referant.DefinedT(_)       => "types"
      case Referant.TypeAliasT(_)     => "types"
      case Referant.Constructor(_, _) => "ctors"
      case Referant.Value(_)          => "values"
    }

  private def encodeImportForShow(
      imp: Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]],
      includeTypes: Boolean = true,
      quotePackageNames: Boolean
  ): Edn = {
    val bucketedNames =
      imp.items.toList.flatMap(item =>
        item.tag.toList.map(ref => importRefBucket(ref) -> importNameForShow(item))
      )

    def bucketItems(bucket: String): List[Edn] =
      bucketedNames.collect { case (`bucket`, name) => name }.distinct

    val grouped =
      List(
        {
          val types = bucketItems("types")
          if (!includeTypes || types.isEmpty) None
          else Some(kw("types") -> EVector(types))
        },
        {
          val values = bucketItems("values")
          if (values.isEmpty) None else Some(kw("values") -> EVector(values))
        },
        {
          val ctors = bucketItems("ctors")
          if (ctors.isEmpty) None else Some(kw("ctors") -> EVector(ctors))
        }
      ).flatten

    EList(
      List(
        sym("import"),
        packageNameAtom(imp.pack.name, quotePackageNames),
        EMap(grouped)
      )
    )
  }

  private def encodeExportsMapForShow(
      exports: List[ExportedName[Referant[Kind.Arg]]]
  ): Option[Edn] = {
    val exportedTypes =
      exports.collect {
        case ExportedName.TypeName(name, _) => name.sourceCodeRepr
      }
    val exportedCtors =
      exports.collect {
        case ExportedName.Constructor(name, _) => name.sourceCodeRepr
      }
    val exportedValues =
      exports.collect {
        case ExportedName.Binding(name, _) => name.sourceCodeRepr
      }

    val items =
      List(
        if (exportedTypes.isEmpty) None
        else Some(kw("types") -> EVector(exportedTypes.map(nameAtom))),
        if (exportedValues.isEmpty) None
        else Some(kw("values") -> EVector(exportedValues.map(nameAtom))),
        if (exportedCtors.isEmpty) None
        else Some(kw("ctors") -> EVector(exportedCtors.map(nameAtom)))
      ).flatten

    if (items.isEmpty) None
    else Some(EMap(items))
  }

  private def encodeInterfaceForShow(
      iface: Package.Interface,
      quotePackageNames: Boolean
  ): Edn = {
    val attrs = encodeExportsMapForShow(iface.exports) match {
      case Some(exportsMap) => List(kw("exports"), exportsMap)
      case None             => Nil
    }

    EList(
      List(sym("interface"), kw("name"), packageNameAtom(iface.name, quotePackageNames)) ++ attrs
    )
  }

  private def encodePackageForShow(
      normalized: Package.Typed[Unit],
      quotePackageNames: Boolean
  ): Edn = {
    val prog = normalized.program._1

    val localTypes =
      prog.types.allDefinedTypes.filter(_.packageName == normalized.name)

    val externals =
      prog.externalDefs.flatMap { name =>
        prog.types
          .getExternalValue(normalized.name, name)
          .map(name -> _)
      }

    val exportsMap = encodeExportsMapForShow(normalized.exports)

    val attrs =
      List(
        if (normalized.imports.isEmpty) None
        else
          Some(
            kw("imports") -> EVector(
              normalized.imports.map(
                encodeImportForShow(_, quotePackageNames = quotePackageNames)
              )
            )
          ),
        exportsMap.map(kw("exports") -> _),
        if (localTypes.isEmpty) None
        else Some(
          kw("types") -> EVector(localTypes.map(encodeDefinedType(_, quotePackageNames)))
        ),
        if (externals.isEmpty) None
        else Some(kw("externals") -> EVector(externals.map(encodeExternal))),
        if (prog.lets.isEmpty) None
        else Some(kw("defs") -> EVector(prog.lets.map(encodeTopLet(_, quotePackageNames))))
      ).flatten

    EList(
      List(sym("package"), kw("name"), packageNameAtom(normalized.name, quotePackageNames)) ++
        attrs.flatMap { case (k, v) => List(k, v) }
    )
  }

  private def encodePackageNameOnlyForShow(
      name: PackageName,
      quotePackageNames: Boolean
  ): Edn =
    EList(List(sym("package"), kw("name"), packageNameAtom(name, quotePackageNames)))

  private def intAtom(value: Int): Edn =
    sym(value.toString)

  private def encodeAnonName(anon: Matchless.LocalAnon): Edn =
    nameAtom(s"anon$$${anon.ident}")

  private def encodeAnonMutName(anon: Matchless.LocalAnonMut): Edn =
    nameAtom(s"mut$$${anon.ident}")

  private def encodeMatchlessBinder(
      binder: Either[Matchless.LocalAnon, Bindable]
  ): Edn =
    binder match {
      case Left(anon)  => encodeAnonName(anon)
      case Right(name) => nameAtom(name.sourceCodeRepr)
    }

  private def encodeNat(nat: DataRepr.Nat): Edn =
    nat match {
      case DataRepr.ZeroNat => sym("zero-nat")
      case DataRepr.SuccNat => sym("succ-nat")
    }

  private def encodeCompareRel(rel: Matchless.CompareRel): Edn =
    rel match {
      case Matchless.CompareRel.Eq  => sym("eq")
      case Matchless.CompareRel.Ne  => sym("ne")
      case Matchless.CompareRel.Lt  => sym("lt")
      case Matchless.CompareRel.Lte => sym("lte")
      case Matchless.CompareRel.Gt  => sym("gt")
      case Matchless.CompareRel.Gte => sym("gte")
    }

  private def encodeMatchlessCheapExpr(
      expr: Matchless.CheapExpr[?],
      quotePackageNames: Boolean
  ): Edn =
    encodeMatchlessExpr(expr, quotePackageNames)

  private def encodeMatchlessBoolExpr(
      expr: Matchless.BoolExpr[?],
      quotePackageNames: Boolean
  ): Edn =
    expr match {
      case Matchless.CompareLit(arg, rel, lit) =>
        EList(
          List(
            sym("compare-lit"),
            encodeMatchlessCheapExpr(arg, quotePackageNames),
            encodeCompareRel(rel),
            encodeLit(lit)
          )
        )
      case Matchless.CompareInt(left, rel, right) =>
        EList(
          List(
            sym("compare-int"),
            encodeMatchlessCheapExpr(left, quotePackageNames),
            encodeCompareRel(rel),
            encodeMatchlessCheapExpr(right, quotePackageNames)
          )
        )
      case Matchless.CompareInt64(left, rel, right) =>
        EList(
          List(
            sym("compare-int64"),
            encodeMatchlessCheapExpr(left, quotePackageNames),
            encodeCompareRel(rel),
            encodeMatchlessCheapExpr(right, quotePackageNames)
          )
        )
      case Matchless.CompareFloat64(left, rel, right) =>
        EList(
          List(
            sym("compare-float64"),
            encodeMatchlessCheapExpr(left, quotePackageNames),
            encodeCompareRel(rel),
            encodeMatchlessCheapExpr(right, quotePackageNames)
          )
        )
      case Matchless.EqualsNat(arg, nat) =>
        EList(
          List(
            sym("equals-nat"),
            encodeMatchlessCheapExpr(arg, quotePackageNames),
            encodeNat(nat)
          )
        )
      case Matchless.And(left, right)    =>
        EList(
          List(
            sym("and"),
            encodeMatchlessBoolExpr(left, quotePackageNames),
            encodeMatchlessBoolExpr(right, quotePackageNames)
          )
        )
      case Matchless.CheckVariant(arg, expect, size, famArities) =>
        EList(
          List(
            sym("check-variant"),
            encodeMatchlessCheapExpr(arg, quotePackageNames),
            intAtom(expect),
            intAtom(size),
            EVector(famArities.map(intAtom))
          )
        )
      case Matchless.CheckVariantSet(arg, expect, size, famArities) =>
        EList(
          List(
            sym("check-variant-set"),
            encodeMatchlessCheapExpr(arg, quotePackageNames),
            EVector(expect.toList.map(intAtom)),
            intAtom(size),
            EVector(famArities.map(intAtom))
          )
        )
      case Matchless.SetMut(target, value) =>
        EList(
          List(
            sym("set-mut"),
            encodeAnonMutName(target),
            encodeMatchlessExpr(value, quotePackageNames)
          )
        )
      case Matchless.TrueConst =>
        EBool(true)
      case Matchless.LetBool(arg, value, in) =>
        EList(
          List(
            sym("let-bool"),
            encodeMatchlessBinder(arg),
            encodeMatchlessExpr(value, quotePackageNames),
            encodeMatchlessBoolExpr(in, quotePackageNames)
          )
        )
      case Matchless.LetMutBool(name, span) =>
        EList(
          List(
            sym("let-mut-bool"),
            encodeAnonMutName(name),
            encodeMatchlessBoolExpr(span, quotePackageNames)
          )
        )
    }

  private def encodeMatchlessExpr(
      expr: Matchless.Expr[?],
      quotePackageNames: Boolean
  ): Edn =
    expr match {
      case Matchless.Lambda(captures, recursiveName, args, body) =>
        val attrs =
          List(
            if (captures.isEmpty) None
            else Some(
              kw("captures") -> EVector(captures.map(encodeMatchlessExpr(_, quotePackageNames)))
            ),
            recursiveName.map(name =>
              kw("recursive-name") -> nameAtom(name.sourceCodeRepr)
            ),
            Some(kw("args") -> EVector(args.toList.map(arg =>
              nameAtom(arg.sourceCodeRepr)
            ))),
            Some(kw("body") -> encodeMatchlessExpr(body, quotePackageNames))
          ).flatten

        EList(
          sym("lambda") :: attrs.flatMap { case (k, v) => List(k, v) }
        )
      case Matchless.WhileExpr(cond, effectExpr, result) =>
        EList(
          List(
            sym("while"),
            encodeMatchlessBoolExpr(cond, quotePackageNames),
            encodeMatchlessExpr(effectExpr, quotePackageNames),
            encodeAnonMutName(result)
          )
        )
      case Matchless.Global(_, pack, name) =>
        EList(
          List(
            sym("global"),
            packageNameAtom(pack, quotePackageNames),
            nameAtom(name.sourceCodeRepr)
          )
        )
      case Matchless.Local(arg) =>
        nameAtom(arg.sourceCodeRepr)
      case Matchless.ClosureSlot(idx) =>
        nameAtom(s"closure$$$idx")
      case anon: Matchless.LocalAnon =>
        encodeAnonName(anon)
      case anon: Matchless.LocalAnonMut =>
        encodeAnonMutName(anon)
      case app @ Matchless.App(fn, args) =>
        def encodeChild(child: Matchless.Expr[?]): Edn =
          encodeMatchlessExpr(child, quotePackageNames)

        def encodeApp(callee: Matchless.Expr[?], args: List[Edn]): Edn =
          EList(sym("app") :: encodeChild(callee) :: args)

        Matchless.flattenApp2(app) match {
          case Some((steps, last)) =>
            steps.toList.foldRight(encodeChild(last)) { case ((callee, arg), tail) =>
              encodeApp(callee, encodeChild(arg) :: tail :: Nil)
            }
          case None =>
            encodeApp(fn, args.toList.map(encodeChild))
        }
      case Matchless.Let(arg, value, in) =>
        EList(
          List(
            sym("let"),
            encodeMatchlessBinder(arg),
            encodeMatchlessExpr(value, quotePackageNames),
            encodeMatchlessExpr(in, quotePackageNames)
          )
        )
      case Matchless.LetMut(name, span) =>
        EList(
          List(
            sym("let-mut"),
            encodeAnonMutName(name),
            encodeMatchlessExpr(span, quotePackageNames)
          )
        )
      case Matchless.If(cond, thenExpr, elseExpr) =>
        EList(
          List(
            sym("if"),
            encodeMatchlessBoolExpr(cond, quotePackageNames),
            encodeMatchlessExpr(thenExpr, quotePackageNames),
            encodeMatchlessExpr(elseExpr, quotePackageNames)
          )
        )
      case Matchless.SwitchVariant(on, famArities, cases, default) =>
        val attrs =
          List(
            kw("fam-arities") -> EVector(famArities.map(intAtom)),
            kw("cases") -> EVector(cases.toList.map { case (variant, branch) =>
              EVector(List(intAtom(variant), encodeMatchlessExpr(branch, quotePackageNames)))
            })
          ) :::
            default.toList.map(expr =>
              kw("default") -> encodeMatchlessExpr(expr, quotePackageNames)
            )

        EList(
          List(sym("switch"), encodeMatchlessCheapExpr(on, quotePackageNames)) ++
            attrs.flatMap { case (k, v) => List(k, v) }
        )
      case Matchless.Always(cond, thenExpr) =>
        EList(
          List(
            sym("always"),
            encodeMatchlessBoolExpr(cond, quotePackageNames),
            encodeMatchlessExpr(thenExpr, quotePackageNames)
          )
        )
      case Matchless.GetEnumElement(arg, variant, index, size) =>
        EList(
          List(
            sym("get-enum"),
            encodeMatchlessCheapExpr(arg, quotePackageNames),
            intAtom(variant),
            intAtom(index),
            intAtom(size)
          )
        )
      case Matchless.GetStructElement(arg, index, size) =>
        EList(
          List(
            sym("get-struct"),
            encodeMatchlessCheapExpr(arg, quotePackageNames),
            intAtom(index),
            intAtom(size)
          )
        )
      case Matchless.Literal(lit) =>
        EList(List(sym("lit"), encodeLit(lit)))
      case Matchless.LitInt64(value) =>
        EList(List(sym("lit-int64"), sym(value.toString)))
      case Matchless.MakeEnum(1, 0, 0 :: 0 :: Nil) =>
        EBool(true)
      case Matchless.MakeEnum(0, 0, 0 :: 0 :: Nil) =>
        EBool(false)
      case Matchless.MakeEnum(variant, arity, famArities) =>
        EList(
          List(
            sym("make-enum"),
            intAtom(variant),
            intAtom(arity),
            EVector(famArities.map(intAtom))
          )
        )
      case Matchless.MakeStruct(arity) =>
        EList(List(sym("make-struct"), intAtom(arity)))
      case Matchless.ZeroNat =>
        sym("zero-nat")
      case Matchless.SuccNat =>
        sym("succ-nat")
      case Matchless.PrevNat(of) =>
        EList(List(sym("prev-nat"), encodeMatchlessExpr(of, quotePackageNames)))
    }

  private def encodeMatchlessTopLet(
      item: (Bindable, Matchless.Expr[?]),
      quotePackageNames: Boolean
  ): Edn = {
    val (name, expr0) = item
    val expr = Matchless.recoverTopLevelLambda(expr0)
    val defName =
      expr match {
        case Matchless.Lambda(_, Some(recName), _, _)
            if recName == name =>
          "defrec"
        case _ =>
          "def"
      }

    EList(
      List(
        sym(defName),
        nameAtom(name.sourceCodeRepr),
        encodeMatchlessExpr(expr, quotePackageNames)
      )
    )
  }

  private def encodeMatchlessPackageForShow(
      pack: Output.ShowValue.MatchlessPackage,
      quotePackageNames: Boolean
  ): Edn = {
    val attrs =
      List(
        if (pack.imports.isEmpty) None
        else
          Some(
            kw("imports") -> EVector(
              pack.imports.map(
                encodeImportForShow(
                  _,
                  includeTypes = false,
                  quotePackageNames = quotePackageNames
                )
              )
            )
          ),
        if (pack.exportedValues.isEmpty) None
        else
          Some(
            kw("exported-values") -> EVector(
              pack.exportedValues.map(name => nameAtom(name.sourceCodeRepr))
            )
          ),
        if (pack.externals.isEmpty) None
        else
          Some(
            kw("externals") -> EVector(
              pack.externals.map(name => nameAtom(name.sourceCodeRepr))
            )
          ),
        if (pack.defs.isEmpty) None
        else Some(
          kw("defs") -> EVector(pack.defs.map(encodeMatchlessTopLet(_, quotePackageNames)))
        )
      ).flatten

    EList(
      List(sym("package"), kw("name"), packageNameAtom(pack.name, quotePackageNames)) ++
        attrs.flatMap { case (k, v) => List(k, v) }
    )
  }

  private val showFormField = "$form"
  private val listField = "$list"
  private val vectorField = "$vec"
  private val symbolField = "$sym"
  private val stringField = "$str"
  private val keywordField = "$kw"
  private val fallbackMapField = "$map"
  private val reservedJsonFields: Set[String] =
    Set(
      showFormField,
      listField,
      vectorField,
      symbolField,
      stringField,
      keywordField,
      fallbackMapField
    )

  private def decodeKeywordPairs(items: List[Edn]): Option[List[(String, Edn)]] = {
    @annotation.tailrec
    def loop(
        rest: List[Edn],
        acc: List[(String, Edn)]
    ): Option[List[(String, Edn)]] =
      rest match {
        case Nil =>
          Some(acc.reverse)
        case EKeyword(k) :: v :: tail =>
          loop(tail, (k, v) :: acc)
        case _ =>
          None
      }

    loop(items, Nil)
  }

  private def uniqueKeys(keys: List[String]): Boolean =
    keys.toSet.size == keys.size

  private def canUsePlainJsonObject(keys: List[String]): Boolean =
    uniqueKeys(keys) && !keys.exists(reservedJsonFields)

  private[tool] def ednToJson(edn: Edn): Json = {
    def loop(value: Edn): Eval[Json] = Eval.defer {
      def array(items: List[Edn]): Eval[Json] =
        items.traverse(loop).map(values => Json.JArray(values.toVector))

      def fields(items: List[(String, Edn)]): Eval[List[(String, Json)]] =
        items.traverse { case (key, child) => loop(child).map(key -> _) }

      value match {
        case _: ENil.type => Eval.now(Json.JNull)
        case EBool(value) => Eval.now(Json.JBool(value))
        case EString(value) =>
          Eval.now(Json.JObject(List(stringField -> Json.JString(value))))
        case ESymbol(value) => Eval.now(Json.JString(value))
        case EKeyword(value) =>
          Eval.now(Json.JObject(List(keywordField -> Json.JString(value))))
        case EVector(items) =>
          array(items).map(values => Json.JObject(List(vectorField -> values)))
        case EList(items @ (ESymbol(form) :: rest)) =>
          decodeKeywordPairs(rest) match {
            case Some(pairs) if canUsePlainJsonObject(pairs.map(_._1)) =>
              fields(pairs).map { values =>
                Json.JObject((showFormField -> Json.JString(form)) :: values)
              }
            case _ => array(items)
          }
        case EList(items) =>
          array(items)
        case EMap(items) =>
          val keyValues = items.collect { case (EKeyword(key), child) => (key, child) }
          if (keyValues.size == items.size && canUsePlainJsonObject(keyValues.map(_._1)))
            fields(keyValues).map(Json.JObject(_))
          else
            items.traverse { case (k, v) => array(k :: v :: Nil) }.map { pairs =>
              Json.JObject(List(fallbackMapField -> Json.JArray(pairs.toVector)))
            }
      }
    }

    loop(edn).value
  }

  private[tool] def jsonToEdn(json: Json): ErrorOr[Edn] =
    json match {
      case Json.JNull =>
        Right(ENil)
      case Json.JBool.True =>
        Right(EBool(true))
      case Json.JBool.False =>
        Right(EBool(false))
      case Json.JString(value) =>
        Right(ESymbol(value))
      case Json.JNumberStr(value) =>
        err(s"cannot decode JSON number into EDN atom: $value")
      case Json.JArray(items) =>
        items.toList.traverse(jsonToEdn).map(EList(_))
      case Json.JObject((`vectorField`, Json.JArray(items)) :: Nil) =>
        items.toList.traverse(jsonToEdn).map(EVector(_))
      case Json.JObject((`vectorField`, other) :: Nil) =>
        err(s"invalid $vectorField field in JSON object: ${other.render}")
      case Json.JObject((`stringField`, Json.JString(value)) :: Nil) =>
        Right(EString(value))
      case Json.JObject((`stringField`, other) :: Nil) =>
        err(s"invalid $stringField field in JSON object: ${other.render}")
      case Json.JObject((`symbolField`, Json.JString(value)) :: Nil) =>
        Right(ESymbol(value))
      case Json.JObject((`symbolField`, other) :: Nil) =>
        err(s"invalid $symbolField field in JSON object: ${other.render}")
      case Json.JObject((`keywordField`, Json.JString(value)) :: Nil) =>
        Right(EKeyword(value))
      case Json.JObject((`keywordField`, other) :: Nil) =>
        err(s"invalid $keywordField field in JSON object: ${other.render}")
      case Json.JObject((`listField`, Json.JArray(items)) :: Nil) =>
        items.toList.traverse(jsonToEdn).map(EList(_))
      case Json.JObject((`listField`, other) :: Nil) =>
        err(s"invalid $listField field in JSON object: ${other.render}")
      case Json.JObject((`fallbackMapField`, Json.JArray(entries)) :: Nil) =>
        entries.toList
          .traverse {
            case Json.JArray(Vector(k, v)) =>
              (jsonToEdn(k), jsonToEdn(v)).mapN((_, _))
            case other =>
              err[(Edn, Edn)](
                s"invalid entry in $fallbackMapField array: ${other.render}"
              )
          }
          .map(EMap(_))
      case Json.JObject((`fallbackMapField`, other) :: Nil) =>
        err(
          s"invalid $fallbackMapField field in JSON object: ${other.render}"
        )
      case Json.JObject(items) =>
        val byKey = items.toMap
        byKey.get(showFormField) match {
          case Some(Json.JString(form)) =>
            items
              .filterNot(_._1 == showFormField)
              .traverse { case (k, v) =>
                jsonToEdn(v).map(List(EKeyword(k), _))
              }
              .map(parts => EList(ESymbol(form) :: parts.flatten))
          case Some(other) =>
            err(
              s"invalid $showFormField field in JSON object: ${other.render}"
            )
          case None =>
            items
              .traverse { case (k, v) =>
                jsonToEdn(v).map((EKeyword(k), _))
              }
              .map(EMap(_))
        }
    }

  private def encodeTypedPasses(
      passes: List[CompileOptions.TypedPass]
  ): Edn =
    EVector(passes.map(pass => sym(pass.cliName)))

  private def encodeMatchlessPasses(
      passes: List[Matchless.Pass]
  ): Edn =
    EVector(passes.map(pass => sym(pass.cliName)))

  private def showEdnValue(
      show: Output.ShowValue,
      quotePackageNames: Boolean
  ): Edn =
    show match {
      case typed: Output.ShowValue.Typed =>
        EList(
          List(
            sym("show"),
            kw("ir"),
            sym(typed.ir.cliName),
            kw("typed-passes"),
            encodeTypedPasses(typed.typedPasses),
            kw("interfaces"),
            EVector(typed.interfaces.map(encodeInterfaceForShow(_, quotePackageNames))),
            kw("packages"),
            EVector(
              if (typed.packageNamesOnly)
                typed.packages.map(p =>
                  encodePackageNameOnlyForShow(p.name, quotePackageNames)
                )
              else
                typed.packages.map(p => normalizeForRoundTrip(p.void).fold(msg =>
                  EList(List(sym("show-error"), str(msg), str(p.name.asString))),
                  encodePackageForShow(_, quotePackageNames)
                ))
            )
          )
        )
      case matchless: Output.ShowValue.Matchless =>
        EList(
          List(
            sym("show"),
            kw("ir"),
            sym(matchless.ir.cliName),
            kw("typed-passes"),
            encodeTypedPasses(matchless.typedPasses),
            kw("matchless-passes"),
            encodeMatchlessPasses(matchless.matchlessPasses),
            kw("packages"),
            EVector(
              if (matchless.packageNamesOnly)
                matchless.packages.map(p =>
                  encodePackageNameOnlyForShow(p.name, quotePackageNames)
                )
              else
                matchless.packages.map(encodeMatchlessPackageForShow(_, quotePackageNames))
            )
          )
        )
    }

  def packageDoc(pack: Package.Typed[Any]): Doc = {
    normalizeForRoundTrip(pack.void) match {
      case Right(normalized) => EdnCodec.toDoc(normalized)
      case Left(message)     =>
        Edn.toDoc(EList(List(sym("show-error"), str(message), str(pack.name.asString))))
    }
  }

  def interfaceDoc(iface: Package.Interface): Doc =
    EdnCodec.toDoc(iface)

  def showJson(
      show: Output.ShowValue
  ): Json =
    ednToJson(showEdnValue(show, quotePackageNames = true))

  def showJson(
      packs: List[Package.Typed[Any]],
      ifaces: List[Package.Interface],
      packageNamesOnly: Boolean
  ): Json =
    showJson(
      Output.ShowValue.Typed(
        packages = packs,
        interfaces = ifaces,
        typedPasses = CompileOptions.Default.enabledTypedPasses,
        packageNamesOnly = packageNamesOnly
      )
    )

  def showDoc(
      show: Output.ShowValue
  ): Doc =
    Edn.toDoc(showEdnValue(show, quotePackageNames = true))

  def showDoc(
      packs: List[Package.Typed[Any]],
      ifaces: List[Package.Interface],
      packageNamesOnly: Boolean
  ): Doc =
    showDoc(
      Output.ShowValue.Typed(
        packages = packs,
        interfaces = ifaces,
        typedPasses = CompileOptions.Default.enabledTypedPasses,
        packageNamesOnly = packageNamesOnly
      )
    )
}
