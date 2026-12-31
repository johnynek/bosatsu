package dev.bosatsu.tool

import dev.bosatsu.matchless.{
  FromTypedExpr,
  LocalPassOptions,
  MatchlessEdn,
  MatchlessEdnGen,
  MatchlessEdnLaws,
  PassOptions
}
import cats.data.NonEmptyList
import dev.bosatsu.{
  CompileOptions,
  Generators,
  ImportMap,
  Json,
  Lit,
  LocationMap,
  Package,
  PackageMap,
  Par,
  Pattern,
  Parser,
  Platform
}
import dev.bosatsu.rankn.{
  ConstructorFn,
  ConstructorParam,
  DefinedType,
  SubtypeProof,
  Type,
  TypeEnv
}
import dev.bosatsu.{
  ExportedName,
  Identifier,
  Kind,
  PackageName,
  Program,
  RecursionKind,
  Referant,
  Region,
  TestUtils,
  TypeName,
  TypedExpr
}
import dev.bosatsu.edn.Edn
import dev.bosatsu.matchless.Syntax.ml
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class ShowEdnRoundTripTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 40 else 4
    )

  private def interfaceWithDefaultType(
      defaultBinding: Option[Identifier.Bindable],
      defaultType: Option[Type]
  ): Package.Interface = {
    val pack = PackageName.parts("ShowEdn", "Defaults")
    val ctor = Identifier.Constructor("Rec")
    val dt = DefinedType[Kind.Arg](
      packageName = pack,
      name = TypeName(ctor),
      annotatedTypeParams = Nil,
      constructors = List(
        ConstructorFn[Kind.Arg](
          name = ctor,
          args = List(
            ConstructorParam(
              name = Identifier.Name("a"),
              tpe = Type.IntType,
              defaultBinding = defaultBinding,
              defaultType = defaultType
            )
          )
        )
      )
    )
    val cfn = dt.constructors.head
    Package[Nothing, Nothing, Referant[Kind.Arg], Unit](
      pack,
      Nil,
      ExportedName.Constructor(ctor, Referant.Constructor(dt, cfn)) :: Nil,
      ()
    )
  }

  private def firstConstructorParam(
      iface: Package.Interface
  ): ConstructorParam =
    iface.exports
      .collectFirst {
        case ExportedName.Constructor(_, Referant.Constructor(_, cf))
            if cf.args.nonEmpty =>
          cf.args.head
      }
      .getOrElse(fail("expected constructor with at least one field"))

  private def normalized(pack: Package.Typed[Unit]): Package.Typed[Unit] =
    ShowEdn.normalizeForRoundTrip(pack) match {
      case Right(value) => value
      case Left(err)    => fail(err)
    }

  test(
    "typedExpr EDN writes an annotation without its proof and reads the older forms"
  ) {
    import SubtypeProof.Derivation.{ExistsRight, ForallLeft, Same, Trans}

    val a = Type.Var.Bound("a")
    val poly = Type.forAll(NonEmptyList.one((a, Kind.Type)), Type.TyVar(a))
    val hidden = Type.exists(NonEmptyList.one((a, Kind.Type)), Type.TyVar(a))
    val ints = NonEmptyList.one(Type.IntType: Type)
    val term = TypedExpr.Local(Identifier.Name("x"), poly, ())
    val proof: SubtypeProof =
      Trans(Type.IntType, ForallLeft(ints, Same), ExistsRight(ints, Same))
    assertEquals(
      proof.validate(TypeEnv.empty, poly, hidden, Map.empty),
      Right(())
    )
    val proved: TypedExpr[Unit] =
      TypedExpr.Annotation(term, hidden, TypedExpr.SubtypeEvidence(proof))
    val unrecorded: TypedExpr[Unit] =
      TypedExpr.Annotation(term, hidden, TypedExpr.SubtypeEvidence.Unrecorded)

    // a proof stays in memory: the rendered tree has the two types only
    val local = ShowEdn.typedExprCodec.render(term, 120)
    val tpe = ShowEdn.typeCodec.render(hidden, 120)
    List(proved, unrecorded).foreach { expr =>
      assertEquals(
        ShowEdn.typedExprCodec.render(expr, 120),
        s"(ann $tpe $local)"
      )
    }
    List(s"(ann $tpe $local)", s"(instantiate $tpe (qe) $local)").foreach {
      written =>
        assertEquals(
          ShowEdn.typedExprCodec.parse(written),
          Right(unrecorded),
          written
        )
    }
  }

  test("pattern EDN round trips an annotation that names an existential slot") {
    val a = Type.Var.Bound("a")
    val hidden = Type.TyVar(Type.Var.Bound("hidden"))
    val source = Type.exists(List(a -> Kind.Type), Type.TyVar(a))
    val subject = TypedExpr.Local(Identifier.Name("x"), source, ())
    val pattern = Pattern.Annotation(Pattern.WildCard, hidden)
    val branch = TypedExpr.Branch(
      pattern,
      None,
      TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    )(using Region.empty)
    val expr = TypedExpr.Match(subject, NonEmptyList.one(branch), ())
    assertEquals(
      ShowEdn.typedExprCodec.parse(ShowEdn.typedExprCodec.render(expr, 120)),
      Right(expr)
    )
  }

  test("typedExpr EDN round trips an existential let") {
    val a = Type.Var.Bound("a")
    val q = TypedExpr.Quantification.Exists(NonEmptyList.one(a -> Kind.Type))
    val x = Identifier.Name("x")
    val rhs = TypedExpr.Local(
      Identifier.Name("pkg"),
      Type.exists(q.vars, Type.TyVar(a)),
      ()
    )
    val body = TypedExpr.Local(x, Type.TyVar(a), ())
    val term = TypedExpr.Let(
      x,
      rhs,
      TypedExpr.Generic(q, body),
      RecursionKind.NonRecursive,
      ()
    )
    val rendered = ShowEdn.typedExprCodec.render(term, 120)
    assertEquals(ShowEdn.typedExprCodec.parse(rendered), Right(term))
  }

  test("typedExpr EDN rejects a generic that binds nothing") {
    val local = ShowEdn.typedExprCodec.render(
      TypedExpr.Local(Identifier.Name("x"), Type.IntType, ()),
      120
    )
    val parsed = ShowEdn.typedExprCodec.parse(s"(generic (quant [] []) $local)")
    assert(
      parsed.left.exists(_.contains("quantification cannot be empty")),
      parsed
    )
  }

  test("typedExpr codec round trips explicit BoolGuard branches") {
    val intType = Type.IntType
    val boolType = Type.BoolType
    val value = Identifier.Name("value")
    val valueExpr = TypedExpr.Local(value, intType, ())
    val eqInt = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      Type.Fun(NonEmptyList.of(intType, intType), boolType),
      ()
    )
    val guardExpr = TypedExpr.App(
      eqInt,
      NonEmptyList
        .of(valueExpr, TypedExpr.Literal(Lit.fromInt(1), intType, ())),
      boolType,
      ()
    )
    val expr = TypedExpr.Match(
      valueExpr,
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.WildCard,
          Some(guardExpr),
          TypedExpr.Literal(Lit.fromInt(7), intType, ())
        )(using Region.empty),
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Literal(Lit.fromInt(0), intType, ())
        )(using Region.empty)
      ),
      ()
    )

    val rendered = ShowEdn.typedExprCodec.render(expr, 120)
    assert(rendered.contains("bool-guard"))

    val parsed = ShowEdn.typedExprCodec.parse(rendered) match {
      case Right(value) => value
      case Left(err)    => fail(s"failed to parse typedExpr EDN: $err")
    }

    assertEquals(parsed, expr)
  }

  test("typedExpr codec round trips MatchGuard branches") {
    val intType = Type.IntType
    val boolType = Type.BoolType
    val pairPack = PackageName.parts("ShowEdn", "MatchGuard")
    val pairCtor = Identifier.Constructor("Pair")
    val pairType =
      Type.TyConst(Type.Const.Defined(pairPack, TypeName(pairCtor)))
    val value = Identifier.Name("value")
    val even = Identifier.Name("even")
    val valueExpr = TypedExpr.Local(value, pairType, ())
    val eqInt = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      Type.Fun(NonEmptyList.of(intType, intType), boolType),
      ()
    )
    val innerGuardExpr = TypedExpr.App(
      eqInt,
      NonEmptyList.of(
        TypedExpr.Local(even, intType, ()),
        TypedExpr.Literal(Lit.fromInt(4), intType, ())
      ),
      boolType,
      ()
    )
    val guardPattern =
      Pattern.PositionalStruct(
        (pairPack, pairCtor),
        Pattern.Var(even) :: Pattern.WildCard :: Nil
      )
    val expr = TypedExpr.Match(
      valueExpr,
      NonEmptyList.of(
        TypedExpr.Branch.fromGuardNode(
          Pattern.WildCard,
          Some(
            TypedExpr.MatchGuard(valueExpr, guardPattern, Some(innerGuardExpr))(
              using Region.empty
            )
          ),
          TypedExpr.Local(even, intType, ())
        )(using Region.empty),
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Literal(Lit.fromInt(0), intType, ())
        )(using Region.empty)
      ),
      ()
    )

    val rendered = ShowEdn.typedExprCodec.render(expr, 120)
    assert(rendered.contains("match-guard"))

    val parsed = ShowEdn.typedExprCodec.parse(rendered) match {
      case Right(value) => value
      case Left(err)    => fail(s"failed to parse typedExpr EDN: $err")
    }

    assertEquals(parsed, expr)
  }

  private def sampleMatchlessShowValue(): Output.ShowValue.Matchless = {
    val source =
      """package ShowEdn/Sample
        |
        |export main
        |
        |main = 42
        |""".stripMargin
    val parsed = Parser.unsafeParse(Package.parser, source)
    val checked = Par.noParallelism {
      PackageMap.typeCheckParsed(
        NonEmptyList.one((("sample", LocationMap(source)), parsed)),
        Nil,
        "<predef>",
        CompileOptions.Default
      )
    }
    val pm = checked.toOption.getOrElse(fail(s"typecheck failed: $checked"))
    val packs = pm.toMap.values.toList.map(Package.typedFunctor.void)
    val compiled = Par.withEC {
      FromTypedExpr.compile(
        (),
        pm,
        LocalPassOptions.Default
      )
    }
    val request =
      ShowSupport.Request(
        selection = ShowSelection.Request(Nil, Nil, Nil),
        mode = ShowSupport.Mode.Ir(Output.ShowIr.Matchless),
        compileOptions = CompileOptions.Default,
        matchlessPassOptions = PassOptions.Default,
        packageNamesOnly = false,
        validateTypedExpr = false
      )

    ShowSupport.matchlessShowValue(
      packs,
      request,
      pack => compiled.getOrElse(pack.name, Nil)
    )
  }

  private def collectPatternConstructorAtoms(edn: Edn): List[Edn] =
    edn match {
      case Edn.EList(Edn.ESymbol("pstruct") :: constructorEdn :: _ :: Nil) =>
        constructorEdn :: Nil
      case Edn.EList(items) =>
        items.flatMap(collectPatternConstructorAtoms)
      case Edn.EVector(items) =>
        items.flatMap(collectPatternConstructorAtoms)
      case Edn.EMap(items) =>
        items.flatMap { case (key, value) =>
          collectPatternConstructorAtoms(
            key
          ) ::: collectPatternConstructorAtoms(value)
        }
      case _ =>
        Nil
    }

  private def collectPatternConstructorJsonAtoms(json: Json): List[Json] =
    json match {
      case Json.JArray(Vector(Json.JString("pstruct"), constructorJson, _)) =>
        constructorJson :: Nil
      case Json.JArray(items) =>
        items.toList.flatMap(collectPatternConstructorJsonAtoms)
      case Json.JObject(fields) =>
        fields.flatMap { case (_, value) =>
          collectPatternConstructorJsonAtoms(value)
        }
      case _ =>
        Nil
    }

  private def showValueWithMixedDepthPatternPackages()
      : Output.ShowValue.Typed = {
    val shallowPattern =
      Pattern.PositionalStruct(
        (PackageName.parts("Foo"), Identifier.Constructor("Box")),
        Pattern.Var(Identifier.Name("x")) :: Nil
      )
    val deepPattern =
      Pattern.PositionalStruct(
        (PackageName.parts("Foo", "Bar"), Identifier.Constructor("Box")),
        Pattern.Var(Identifier.Name("y")) :: Nil
      )
    val matchExpr =
      TypedExpr.Match(
        TypedExpr.Local(Identifier.Name("value"), Type.IntType, ()),
        NonEmptyList.of(
          TypedExpr.Branch(
            shallowPattern,
            None,
            TypedExpr.Local(Identifier.Name("x"), Type.IntType, ())
          )(using Region.empty),
          TypedExpr.Branch(
            deepPattern,
            None,
            TypedExpr.Local(Identifier.Name("y"), Type.IntType, ())
          )(using Region.empty)
        ),
        ()
      )
    val prog =
      Program(
        types = TypeEnv.empty,
        lets = List(
          (
            Identifier.Name("main"),
            RecursionKind.NonRecursive,
            matchExpr
          )
        ),
        externalDefs = Nil,
        from = ()
      )
    val pack: Package.Typed[Unit] =
      Package(
        name = PackageName.parts("ShowEdn", "TypedPatterns"),
        imports = Nil,
        exports = Nil,
        program = (
          prog,
          ImportMap.empty[Package.Interface, NonEmptyList[Referant[Kind.Arg]]]
        )
      )

    Output.ShowValue.Typed(
      packages = List(pack),
      interfaces = Nil,
      typedPasses = CompileOptions.Default.enabledTypedPasses,
      packageNamesOnly = false
    )
  }

  test("package codec render/parse round trips normalized typed packages") {
    forAll(Generators.genPackage(Gen.const(()), 8)) { packMap =>
      packMap.values.foreach { pack0 =>
        val pack = normalized(Package.typedFunctor.void(pack0))
        val rendered = ShowEdn.packageCodec.render(pack, 120)
        val parsed = ShowEdn.packageCodec.parse(rendered) match {
          case Right(value) => value
          case Left(err)    =>
            fail(s"failed to parse encoded package ${pack.name.asString}: $err")
        }
        // the rendered package has no proofs
        assertEquals(parsed, TestUtils.unrecordedPackage(pack))
      }
    }
  }

  test("edn/json conversion round trips losslessly") {
    forAll(Generators.genEdn) { edn =>
      val json = ShowEdn.ednToJson(edn)
      val decoded = ShowEdn.jsonToEdn(json) match {
        case Right(value) => value
        case Left(err)    =>
          fail(s"failed to decode generated json ${json.render}: $err")
      }
      assertEquals(decoded, edn)
    }
  }

  test("showDoc output is parseable EDN") {
    forAll(Generators.genPackage(Gen.const(()), 5)) { packMap =>
      val packs = packMap.values.toList.map(Package.typedFunctor.void)
      val ifaces = packs.map(Package.interfaceOf)
      val rendered =
        ShowEdn.showDoc(packs, ifaces, packageNamesOnly = false).render(120)
      Edn.parseAll(rendered) match {
        case Right(_)  => ()
        case Left(err) => fail(s"failed to parse showDoc output as EDN: $err")
      }
    }
  }

  test("showJson output is parseable JSON with a tagged top-level form") {
    forAll(Generators.genPackage(Gen.const(()), 5)) { packMap =>
      val packs = packMap.values.toList.map(Package.typedFunctor.void)
      val ifaces = packs.map(Package.interfaceOf)
      val rendered =
        ShowEdn.showJson(packs, ifaces, packageNamesOnly = false).render
      Json.parserFile.parseAll(rendered) match {
        case Right(Json.JObject(fields)) =>
          assertEquals(fields.toMap.get("$form"), Some(Json.JString("show")))
        case Right(other) =>
          fail(s"expected show json object, found: $other")
        case Left(err) =>
          fail(s"failed to parse showJson output as JSON: $err")
      }
    }
  }

  test("showDoc omits :externals for packages without external defs") {
    import Edn._

    def hasExternalsKey(packEdn: Edn): Boolean =
      packEdn match {
        case EList(ESymbol("package") :: args) =>
          args.grouped(2).exists {
            case EKeyword("externals") :: _ :: Nil => true
            case _                                 => false
          }
        case other =>
          fail(s"expected package form, found: ${Edn.toDoc(other).render(120)}")
      }

    forAll(Generators.genPackage(Gen.const(()), 5)) { packMap =>
      val packs = packMap.values.toList.map(Package.typedFunctor.void)
      packs.foreach { pack =>
        val normalized = ShowEdn.normalizeForRoundTrip(pack) match {
          case Right(value) => value
          case Left(err)    => fail(err)
        }

        val rendered =
          ShowEdn
            .showDoc(List(normalized), Nil, packageNamesOnly = false)
            .render(120)
        val showEdn = Edn.parseAll(rendered) match {
          case Right(value) => value
          case Left(err)    => fail(s"failed parsing showDoc EDN: $err")
        }

        val packageEdn = showEdn match {
          case EList(
                ESymbol("show") :: EKeyword("ir") :: _ :: EKeyword(
                  "typed-passes"
                ) :: _ :: EKeyword("interfaces") :: _ :: EKeyword(
                  "packages"
                ) :: EVector(packages) :: Nil
              ) =>
            packages.headOption.getOrElse(
              fail("missing package in show output")
            )
          case other =>
            fail(s"unexpected show output: ${Edn.toDoc(other).render(120)}")
        }

        if (normalized.program._1.externalDefs.isEmpty) {
          assert(!hasExternalsKey(packageEdn), rendered)
        }
      }
    }
  }

  test("interface codec round trips constructor defaults with default types") {
    val expectedDefault = Some(Identifier.Name("default_value"))
    val expectedType = Some(
      Type.forAll(
        List((Type.Var.Bound("a"), Kind.Type)),
        Type.TyApply(Type.OptionType, Type.TyVar(Type.Var.Bound("a")))
      )
    )
    val iface = interfaceWithDefaultType(expectedDefault, expectedType)
    val rendered = ShowEdn.interfaceCodec.render(iface, 120)
    val parsed = ShowEdn.interfaceCodec.parse(rendered) match {
      case Right(value) => value
      case Left(err)    => fail(s"failed to parse encoded interface: $err")
    }
    val param = firstConstructorParam(parsed)
    assertEquals(param.defaultBinding, expectedDefault)
    assertEquals(param.defaultType, expectedType)
  }

  test(
    "matchless showDoc output is parseable EDN without typed-only sections"
  ) {
    import Edn._

    val show = sampleMatchlessShowValue()
    MatchlessShowLaws.check(show, 24, 80, 120)
    val rendered = ShowEdn.showDoc(show).render(120)
    val parsed = Edn.parseAll(rendered) match {
      case Right(value) => value
      case Left(err) => fail(s"failed to parse Matchless showDoc output: $err")
    }

    parsed match {
      case EList(
            ESymbol("show") :: EKeyword("ir") :: ESymbol(
              "matchless"
            ) :: EKeyword(
              "typed-passes"
            ) :: _ :: EKeyword("matchless-passes") :: _ :: EKeyword(
              "packages"
            ) :: EVector(packages) :: Nil
          ) =>
        val packageEdn = packages.headOption.getOrElse(fail("missing package"))
        val packageFields = packageEdn match {
          case EList(ESymbol("package") :: _ :: _ :: args) =>
            args
              .grouped(2)
              .collect { case EKeyword(k) :: value :: Nil =>
                k -> value
              }
              .toMap
          case other =>
            fail(s"unexpected package form: ${Edn.toDoc(other).render(120)}")
        }
        assert(!packageFields.contains("types"))
      case other =>
        fail(
          s"unexpected Matchless show output: ${Edn.toDoc(other).render(120)}"
        )
    }
  }

  property(
    "Matchless definitions decode exactly at every width and agree with JSON"
  ) {
    val gen = new MatchlessEdnGen(Gen.chooseNum(-2, 2))
    forAll(gen.expr(5), gen.expr(4), Gen.choose(1, 140)) { (a, b, width) =>
      val show = MatchlessShowLaws.report(
        List(
          Identifier.Name("first") -> a,
          Identifier.Backticked("second") -> b
        )
      )
      MatchlessShowLaws.check(show, width, 120)
    }
  }

  test("Matchless globals are qualified symbols in both output formats") {
    val expr = ml"(Bosatsu.Prog/await Zafu.Tool.Cat/emit_stderr_line)"
    val show = MatchlessShowLaws.report(List(Identifier.Name("main") -> expr))
    val doc = ShowEdn.showDoc(show).render(120)
    assert(
      doc.contains(
        "(def main (Bosatsu.Prog/await Zafu.Tool.Cat/emit_stderr_line))"
      ),
      doc
    )
    MatchlessShowLaws.check(show, 24, 80, 120)
    MatchlessShowLaws.check(show.copy(packageNamesOnly = true), 24, 120)
  }

  test("show omits enum sizes that the reader can recover from the family") {
    val expr = ml"""
      (cond
        (variant? x 1 [0 2 2]) (get-enum x 1 0 [0 2 2])
        (variant-set? x [1 2] [0 2 2]) (make-enum 2 [0 2 2])
        :else nil)
    """
    val show = MatchlessShowLaws.report(List(Identifier.Name("choose") -> expr))
    val text = ShowEdn.showDoc(show).render(240)
    assert(text.contains("(variant? x 1 [0 2 2])"), text)
    assert(text.contains("(get-enum x 1 0 [0 2 2])"), text)
    assert(text.contains("(variant-set? x [1 2] [0 2 2])"), text)
    assert(text.contains("(make-enum 2 [0 2 2])"), text)
    MatchlessShowLaws.check(show, 12, 80, 240)
  }

  test(
    "show keeps branches of lambdas and recursive names on the original nodes"
  ) {
    import dev.bosatsu.matchless.ApplyArgs.recoverTopLevelLambda
    val self = Identifier.Name("self")
    val branch = ml"(if x (fn [x] x) (fn [x] nil))"
    assert(
      MatchlessEdnLaws
        .difference[Unit](branch, recoverTopLevelLambda(branch))
        .nonEmpty
    )
    val rec = ml"(fn self [x] {:captures [k]} slot-0)"
    val show = MatchlessShowLaws.report[Unit](
      List(
        Identifier.Backticked("f") -> branch,
        self -> rec
      )
    )
    MatchlessShowLaws.check(show, 16, 80, 120)
    val doc = ShowEdn.showDoc(show).render(120)
    assert(
      doc.contains("""(def (backtick "f") (if x (fn [x] x) (fn [x] nil)))"""),
      doc
    )
    assert(doc.contains("(def self (fn self [x] {:captures [k]} slot-0))"), doc)
  }

  test("a copied definition body preserves multiple library versions") {
    import dev.bosatsu.library.{Name, Version}
    type Scope = (Name, Version)
    val text =
      """(with-origins [["math" "1.0.0"] ["math" "2.0.0"]]
        |  (fn [x] [(Math.Core/f x) ((at 1 Math.Core/f) x)]))""".stripMargin
    val expr = MatchlessEdnLaws.read(MatchlessEdn.parseExpr[Scope](text))
    val show = MatchlessShowLaws.report(List(Identifier.Name("both") -> expr))
    MatchlessShowLaws.check(show, 24, 80, 120)
    val rendered = ShowEdn.showDoc(show).render(140)
    assert(rendered.contains(MatchlessEdn.exprDoc(expr).render(140)), rendered)
  }

  test("long list literals survive the complete Matchless show document") {
    import dev.bosatsu.matchless.Literal
    val end = ml"(enum 0 [0 2])"
    val size = if (Platform.isScalaJvm) 20000 else 3000
    val tree = (0 until size).foldLeft(end) { (tail, i) =>
      ml"(enum 1 [0 2] ${Literal(Lit(i))} $tail)"
    }
    val show = MatchlessShowLaws.report(List(Identifier.Name("xs") -> tree))
    val parsed = MatchlessEdnLaws.parse(ShowEdn.showDoc(show).render(80))
    MatchlessShowLaws.checkDefinitions(show, parsed)
  }

  test("typed showDoc renders constructor pattern package paths consistently") {
    val rendered =
      ShowEdn.showDoc(showValueWithMixedDepthPatternPackages()).render(120)
    val parsed = Edn.parseAll(rendered) match {
      case Right(value) => value
      case Left(err)    => fail(s"failed to parse typed showDoc output: $err")
    }
    val constructorAtoms = collectPatternConstructorAtoms(parsed)

    assertEquals(
      constructorAtoms.map {
        case Edn.EString(value) => value
        case Edn.ESymbol(value) => value
        case other => fail(s"unexpected constructor atom in pattern: $other")
      },
      List("Foo/Box", "Foo/Bar/Box")
    )
    assertEquals(
      constructorAtoms.map {
        case _: Edn.EString => "string"
        case _: Edn.ESymbol => "symbol"
        case other => fail(s"unexpected constructor atom in pattern: $other")
      }.distinct,
      List("string")
    )
  }

  test(
    "typed showJson renders constructor pattern package paths consistently"
  ) {
    val rendered =
      ShowEdn.showJson(showValueWithMixedDepthPatternPackages()).render
    val parsed = Json.parserFile.parseAll(rendered) match {
      case Right(value) => value
      case Left(err)    =>
        fail(s"failed to parse typed showJson output as JSON: $err")
    }
    val constructorAtoms = collectPatternConstructorJsonAtoms(parsed)
    assertEquals(
      constructorAtoms,
      List(
        Json.JObject(List("$str" -> Json.JString("Foo/Box"))),
        Json.JObject(List("$str" -> Json.JString("Foo/Bar/Box")))
      )
    )

    val decoded = ShowEdn.jsonToEdn(parsed) match {
      case Right(value) => value
      case Left(err)    =>
        fail(s"failed to decode typed showJson output back to EDN: $err")
    }
    val decodedConstructorAtoms = collectPatternConstructorAtoms(decoded)

    assertEquals(
      decodedConstructorAtoms.map {
        case Edn.EString(value) => value
        case Edn.ESymbol(value) => value
        case other => fail(s"unexpected constructor atom in pattern: $other")
      },
      List("Foo/Box", "Foo/Bar/Box")
    )
    assertEquals(
      decodedConstructorAtoms.map {
        case _: Edn.EString => "string"
        case _: Edn.ESymbol => "symbol"
        case other => fail(s"unexpected constructor atom in pattern: $other")
      }.distinct,
      List("string")
    )
  }

  test("matchless showJson output is parseable JSON without interfaces") {
    val rendered = ShowEdn.showJson(sampleMatchlessShowValue()).render
    Json.parserFile.parseAll(rendered) match {
      case Right(Json.JObject(fields)) =>
        val byKey = fields.toMap
        assertEquals(byKey.get("$form"), Some(Json.JString("show")))
        assert(!byKey.contains("interfaces"))
      case Right(other) =>
        fail(s"expected show json object, found: $other")
      case Left(err) =>
        fail(s"failed to parse Matchless showJson output as JSON: $err")
    }
  }
}
