package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.Eq
import cats.data.NonEmptyList
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.rankn.{ConstructorFn, ConstructorParam, DefinedType, Infer, SubtypeProof, Type, TypeEnv}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.util.{Failure, Success, Try}
import cats.implicits._

import Identifier.Constructor

class ProtoConverterTest extends munit.ScalaCheckSuite with ParTest {
  private given Eq[Package.Interface] =
    // Safe: Package.Interface is immutable and uses structural equals.
    Eq.fromUniversalEquals
  private given Eq[TypedExpr[Region]] =
    // Safe: TypedExpr[Region] is immutable and uses structural equals.
    Eq.fromUniversalEquals
  private given Eq[Package.Compiled] =
    // Safe: Package.Compiled is immutable and uses structural equals.
    Eq.fromUniversalEquals
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 100 else 5
    )

  private val genRegion: Gen[Region] =
    for {
      start <- Gen.choose(0, 200)
      length <- Gen.choose(0, 50)
    } yield Region(start, start + length)

  private val genSmallInt: Gen[Int] =
    Gen.choose(0, 20)

  private val genCompiledPackageSource: Gen[String] = {
    val genLiteralPackage =
      genSmallInt.map { value =>
        s"""package Proto/RoundTrip
           |
           |export main
           |
           |main = $value
           |""".stripMargin
      }

    val genIdentityPackage =
      genSmallInt.map { value =>
        s"""package Proto/RoundTrip
           |
           |export main
           |
           |def id(x: Int) -> Int:
           |  x
           |
           |main = id($value)
           |""".stripMargin
      }

    val genMatchPackage =
      for {
        someValue <- genSmallInt
        noneValue <- genSmallInt
      } yield
        s"""package Proto/RoundTrip
           |
           |export main
           |
           |def select(opt: Option[Int]) -> Int:
           |  match opt:
           |    case Some(v): v
           |    case None: $noneValue
           |
           |main = select(Some($someValue))
           |""".stripMargin

    Gen.frequency(
      (2, genLiteralPackage),
      (2, genIdentityPackage),
      (3, genMatchPackage)
    )
  }

  def law[A: Eq, B](a: A, fn: A => Try[B], gn: B => Try[A]) = {
    val maybeProto = fn(a)
    assert(maybeProto.isSuccess, maybeProto.toString)
    val proto = maybeProto.get

    val orig = gn(proto) match {
      case Success(o)   => o
      case Failure(err) =>
        err.printStackTrace
        fail(s"expected to deserialize: $err")
        sys.error(s"could not deserialize: $err")
    }

    lazy val diffIdx =
      a.toString
        .zip(orig.toString)
        .zipWithIndex
        .dropWhile { case ((a, b), _) => a == b }
        .headOption
        .map(_._2)
        .getOrElse(0)

    val context = 1000
    assert(
      Eq[A].eqv(a, orig),
      s"${a.toString.drop(diffIdx - context / 2).take(context)} != ${orig.toString.drop(diffIdx - context / 2).take(context)}"
    )
    // assert(Eq[A].eqv(a, orig), s"$a\n\n!=\n\n$orig")
  }

  def tabLaw[A: Eq, B](
      f: A => ProtoConverter.Tab[B]
  )(g: (ProtoConverter.SerState, B) => ProtoConverter.DTab[A]) = { (a: A) =>
    ProtoConverter.runTab(f(a)) match {
      case Success((ss, b)) =>
        val ds = ProtoConverter.DecodeState.init(ss.strings.inOrder)
        g(ss, b).run(ds) match {
          case Success(finalA) =>
            assert(Eq[A].eqv(a, finalA), s"$a\n\nnot equalto\n\n$finalA")
          case Failure(err) =>
            fail(s"on decode $b (from $a), got: ${err.toString}")
        }
      case Failure(err) =>
        fail(s"on encode $a, got: ${err.toString}")
    }
  }

  test("we can roundtrip types through proto") {
    val testFn = tabLaw(ProtoConverter.typeToProto(_: Type)) { (ss, idx) =>
      ProtoConverter.buildTypes(ss.types.inOrder).map(_(idx - 1))
    }

    forAll(rankn.NTypeGen.genDepth03)(testFn)
  }

  test("we can roundtrip patterns through proto") {
    val testFn = tabLaw(
      ProtoConverter.patternToProto(
        _: Pattern[(PackageName, Constructor), Type]
      )
    ) { (ss, idx) =>
      for {
        tps <- ProtoConverter.buildTypes(ss.types.inOrder)
        pats = ProtoConverter.buildPatterns(ss.patterns.inOrder).map(_(idx - 1))
        res <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
      } yield res
    }

    forAll(Generators.genCompiledPattern(5))(testFn)
  }

  test("we can roundtrip TypedExpr through proto") {
    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          expr = ProtoConverter
            .buildExprs(ss.expressions.inOrder)
            .map(_(idx - 1))
          res <- expr.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    forAll(
      Generators.genTypedExpr(genRegion, 4, rankn.NTypeGen.genDepth03)
    )(testFn)
  }

  test(
    "TypedExpr proto roundtrip keeps synthetic and backticked underscore names distinct"
  ) {
    val intType = rankn.Type.IntType
    val synthetic = Identifier.synthetic("x")
    val backticked = Identifier.Backticked("_x")
    val literal = TypedExpr.Literal(Lit.fromInt(1), intType, Region(1, 2))
    val expr = TypedExpr.Let(
      synthetic,
      literal,
      TypedExpr.Let(
        backticked,
        TypedExpr.Local(synthetic, intType, Region(2, 3)),
        TypedExpr.Local(backticked, intType, Region(3, 4)),
        RecursionKind.NonRecursive,
        Region(4, 5)
      ),
      RecursionKind.NonRecursive,
      Region(5, 6)
    )

    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          decodedExpr = ProtoConverter
            .buildExprs(ss.expressions.inOrder)
            .map(_(idx - 1))
          res <- decodedExpr.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    testFn(expr)
  }

  test("protobuf round trips an existential let and its subtype certificate") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val name = Identifier.Name("value")
    val region = Region.empty
    val target = Type.exists(NonEmptyList.one(a -> Kind.Type), Type.TyVar(a))
    val pack = TypedExpr.Annotation(
      TypedExpr.Literal(Lit.fromInt(1), Type.IntType, region),
      target,
      TypedExpr.SubtypeEvidence(
        SubtypeProof.Derivation.ExistsRight(NonEmptyList.one(Type.IntType), SubtypeProof.Derivation.Same)
      )
    )
    val q = TypedExpr.Quantification.Exists(NonEmptyList.one(b -> Kind.Type))
    val x = TypedExpr.Local(name, Type.TyVar(b), region)
    val term = TypedExpr.Let(name, pack, TypedExpr.Generic(q, x), RecursionKind.NonRecursive, region)

    val (state, root) = ProtoConverter.runTab(ProtoConverter.typedExprToProto(term)).get
    val expressions = state.expressions.inOrder.map(e => proto.TypedExpr.parseFrom(e.toByteArray))
    val read = for {
      tps <- ProtoConverter.buildTypes(state.types.inOrder)
      result <- ProtoConverter.buildExprs(expressions)
        .map(_(root - 1)).local[ProtoConverter.DecodeState](_.withTypes(tps))
    } yield result
    val decoded = read.run(ProtoConverter.DecodeState.init(state.strings.inOrder)).get
    assertEquals(decoded, term: TypedExpr[Region])
    assert(TestUtils.validateTypes(decoded, Map.empty, TypeEnv.empty).isValid)
  }

  test("deep certificates survive a binary protobuf round trip") {
    import SubtypeProof.Derivation.{Rebase, Same, Trans}
    val proof = (1 to 10000).foldLeft[SubtypeProof](Same) { (p, i) =>
      if (i % 2 == 0) Rebase(Type.IntType, p) else Trans(Type.IntType, Same, p)
    }
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, Region.empty)
    val term = TypedExpr.Annotation(one, Type.IntType, TypedExpr.SubtypeEvidence(proof))
    val (state, root) = ProtoConverter.runTab(ProtoConverter.typedExprToProto(term)).get
    val expressions = state.expressions.inOrder.map(e => proto.TypedExpr.parseFrom(e.toByteArray))
    val read = for {
      types <- ProtoConverter.buildTypes(state.types.inOrder)
      expr <- ProtoConverter.buildExprs(expressions)
        .map(_(root - 1)).local[ProtoConverter.DecodeState](_.withTypes(types))
    } yield expr
    val decoded = read.run(ProtoConverter.DecodeState.init(state.strings.inOrder)).get
    assertEquals(decoded, term: TypedExpr[Region])
    assert(TestUtils.validateTypes(decoded, Map.empty, TypeEnv.empty).isValid)
  }

  test("annotation protobuf prefers a proof over obsolete quantifier evidence") {
    val a = Type.Var.Bound("a")
    val target = Type.exists(NonEmptyList.one((a, Kind.Type)), Type.TyVar(a))
    val term = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, Region.empty)
    val proof = SubtypeProof.Derivation.ExistsRight(NonEmptyList.one(Type.IntType), SubtypeProof.Derivation.Same)
    val expr = TypedExpr.Annotation(term, target, TypedExpr.SubtypeEvidence(proof))
    val (state, root) = ProtoConverter.runTab(ProtoConverter.typedExprToProto(expr)).get
    val raw = state.expressions.inOrder(root - 1)
    val annotation = raw.value match {
      case proto.TypedExpr.Value.AnnotationExpr(value) => value
      case other => fail(s"expected an annotation, got $other")
    }
    assert(annotation.subtypeProof.nonEmpty)
    assertEquals(annotation.quantifierEvidence, None)

    def read(value: proto.AnnotationExpr): TypedExpr[Region] = {
      val bytes = raw.copy(value = proto.TypedExpr.Value.AnnotationExpr(value)).toByteArray
      val expressions = state.expressions.inOrder.updated(root - 1, proto.TypedExpr.parseFrom(bytes))
      val decoded = for {
        types <- ProtoConverter.buildTypes(state.types.inOrder)
        expression <- ProtoConverter.buildExprs(expressions)
          .map(_(root - 1))
          .local[ProtoConverter.DecodeState](_.withTypes(types))
      } yield expression
      decoded.run(ProtoConverter.DecodeState.init(state.strings.inOrder)).get
    }

    // an annotation written without a proof is read as it is
    assertEquals(read(annotation.clearSubtypeProof),
      TypedExpr.Annotation(term, target, TypedExpr.SubtypeEvidence.Unrecorded))

    val decoded = read(annotation.copy(quantifierEvidence = Some(proto.QuantifierEvidence())))
    assertEquals(decoded, expr)
    decoded match {
      case TypedExpr.Annotation(inner, target, TypedExpr.SubtypeEvidence.Proved(certificate)) =>
        assertEquals(certificate.validate(TypeEnv.empty, inner.getType, target, Map.empty), Right(()))
      case other => fail(s"expected a certified annotation, got $other")
    }
  }

  // A package written before subtype proofs were stored has none on its
  // annotations. The encoder writes the proofs it has, so remove them on the
  // wire.
  private def withoutProofs(pack: proto.Package): proto.Package =
    pack.copy(expressions = pack.expressions.map { e =>
      e.value.annotationExpr.fold(e)(ann => e.withAnnotationExpr(ann.clearSubtypeProof))
    })

  // Reading an old package leaves its trees as they were written. This
  // brings one up to date: every widening explicit, each with its proof.
  private def certifyLegacy(expr: TypedExpr[Region]): Either[Infer.Error, TypedExpr[Region]] =
    Infer.certifyTypeConnections(expr, legacy = true).runFully(Map.empty, Map.empty, Type.builtInKinds, Map.empty)

  test("a legacy tree with bare applications is read as written and can then be certified") {
    val base = compilePackage("package Legacy\n\nmain = 1\n")
    val (program, imports) = base.program
    val a = Type.Var.Bound("a")
    def arrow(t: Type): Type = Type.Fun(NonEmptyList.one(t), t)
    val scheme = Type.forAll(List(a -> Kind.Type), arrow(Type.TyVar(a)))
    val f = TypedExpr.Local(Identifier.Name("f"), scheme, Region.empty)
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, Region.empty)
    def tree(ann: Type, arg: TypedExpr[Region]) = {
      val call = TypedExpr.App(f, NonEmptyList.one(arg), Type.IntType, Region.empty)
      val pat = Pattern.Annotation(Pattern.WildCard, ann)
      val branch = TypedExpr.Branch(pat, None, call)(using Region.empty)
      TypedExpr.AnnotatedLambda(NonEmptyList.one(f.name -> scheme),
        TypedExpr.Match(f, NonEmptyList.one(branch), Region.empty), Region.empty)
    }
    def encode(expr: TypedExpr[Region]) = {
      val lets = List((Identifier.Name("main"), RecursionKind.NonRecursive, expr))
      ProtoConverter.packageToProto(base.copy(program = (program.copy(lets = lets), imports))).get
    }
    def decode(p: proto.Package) = ProtoConverter.packagesFromProto(Nil, proto.Package.parseFrom(p.toByteArray) :: Nil)
      .map(_._2.head.lets.head._3)
    def check(e: TypedExpr[Region]) = TestUtils.validateTypes(e, Map.empty, TypeEnv.empty)
    val bare = tree(arrow(Type.IntType), one)
    // the pattern needs no stored proof, but the call needs a widening
    val rawErrors = check(bare).toString
    assert(rawErrors.contains("application type mismatch"), rawErrors)
    assert(!rawErrors.contains("pattern"), rawErrors)
    // reading does not repair the tree
    val read = decode(encode(bare).copy(explicitTypeConnections = false)).get
    assertEquals(read, bare)
    val migrated = certifyLegacy(read).fold(err => fail(err.toString), identity)
    assert(check(migrated).isValid, check(migrated).toString)
    val wire = encode(migrated)
    assert(wire.expressions.exists(_.value.annotationExpr.exists(_.subtypeProof.isDefined)))
    assertEquals(decode(wire).get, migrated)
    val badArg = TypedExpr.Literal(Lit.Str("s"), Type.StrType, Region.empty)
    assert(certifyLegacy(tree(arrow(Type.IntType), badArg)).isLeft)
    assert(certifyLegacy(tree(Type.IntType, one)).isLeft)
  }

  test("an annotation read without a proof is unrecorded, and validation finds the proof or rejects it") {
    val pack = compilePackage("package Legacy\n\nmain = 1\n")
    val (program, imports) = pack.program
    val a = Type.Var.Bound("a")
    val f = Type.Var.Bound("f")
    val x = Identifier.Name("x")
    val arg = Type.apply1(Type.TyVar(f), Type.IntType)
    val target = Type.exists(List(a -> Kind.Type), Type.apply1(Type.TyVar(f), Type.TyVar(a)))
    val local = TypedExpr.Local(x, arg, Region.empty)
    val scope = NonEmptyList.one(f -> Kind.Cons(Kind.Type.co, Kind.Type))
    def decode(tpe: Type) = {
      val old = TypedExpr.Generic(TypedExpr.Quantification.ForAll(scope),
        TypedExpr.AnnotatedLambda(NonEmptyList.one(x -> arg),
          TypedExpr.Annotation(local, tpe, TypedExpr.SubtypeEvidence.same), Region.empty))
      val lets = List((Identifier.Name("main"), RecursionKind.NonRecursive, old))
      val source = pack.copy(program = (program.copy(lets = lets), imports))
      ProtoConverter.packageToProto(source)
        .flatMap(p => ProtoConverter.packagesFromProto(Nil, withoutProofs(p) :: Nil)).get._2.head
    }
    def check(p: Package.Typed[Region]) = TestUtils.validateTypes(p.lets.head._3, Map.empty, TypeEnv.empty)

    val read = decode(target)
    assert(TypedExpr.existsIn(read.lets.head._3) {
      case TypedExpr.Annotation(_, _, TypedExpr.SubtypeEvidence.Unrecorded) => true
      case _ => false
    })
    assert(check(read).isValid, check(read).toString)
    // nothing is derived on the way back out either
    val annotations = ProtoConverter.packageToProto(read).get.expressions.flatMap(_.value.annotationExpr)
    assert(annotations.nonEmpty && annotations.forall(_.subtypeProof.isEmpty))
    // F[Int] is not a String: the package still reads, and validation rejects it
    val wrong = check(decode(Type.StrType)).toString
    assert(wrong.contains("no annotation proof found"), wrong)
  }

  test("certifying a legacy tree restores universal result binders and existential packing") {
    val pack = compilePackage("package Legacy\n\nmain = 1\n")
    val (program, imports) = pack.program
    val a = Type.Var.Bound("a")
    val v = Type.Var.Bound("v")
    def list(t: Type): Type = Type.apply1(Type.ListType, t)
    val allLists = Type.forAll(NonEmptyList.one(a -> Kind.Type), list(Type.TyVar(a)))
    val nil = TypedExpr.Global(PackageName.PredefName, Identifier.Constructor("EmptyList"), allLists, Region.empty)
    val result = TypedExpr.Annotation(nil, list(Type.TyVar(v)), TypedExpr.SubtypeEvidence.same)
    val args = NonEmptyList.one(Identifier.Name("x") -> Type.IntType)
    val lam = TypedExpr.AnnotatedLambda(args, result, Region.empty)
    val old = TypedExpr.Annotation(lam, Type.Fun(NonEmptyList.one(Type.IntType), allLists), TypedExpr.SubtypeEvidence.same)
    val oldPack = TypedExpr.Generic(TypedExpr.Quantification.Exists(NonEmptyList.one(v -> Kind.Type)),
      TypedExpr.Annotation(TypedExpr.Literal(Lit.Integer(1), Type.IntType, Region.empty), Type.TyVar(v), TypedExpr.SubtypeEvidence.same))
    val lets = List((Identifier.Name("main"), RecursionKind.NonRecursive, old),
      (Identifier.Name("packed"), RecursionKind.NonRecursive, oldPack))
    val source = pack.copy(program = (program.copy(lets = lets), imports))
    val read = ProtoConverter.packageToProto(source)
      .flatMap(p => ProtoConverter.packagesFromProto(Nil, withoutProofs(p) :: Nil)).get._2.head.lets.map(_._3)
    val known: Map[TypedExpr.Name[Region], Type] = Map(nil -> allLists)
    read.foreach { expr =>
      val upgraded = certifyLegacy(expr).fold(err => fail(err.toString), identity)
      assert(upgraded.freeTyVars.isEmpty, upgraded.reprString)
      val checked = TypeValidator.validateTypes(upgraded, known, TypeEnv.empty)
      assert(checked.isValid, checked.toString)
    }
  }

  test("we can roundtrip Loop/Recur TypedExpr through proto") {
    val intType = rankn.Type.IntType
    val x = Identifier.Name("x")
    val xExpr = TypedExpr.Local(x, intType, Region(1, 2))
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.one((x, TypedExpr.Literal(Lit.fromInt(1), intType, Region(2, 3)))),
      TypedExpr.Match(
        xExpr,
        NonEmptyList.of(
          TypedExpr.Branch(
            Pattern.Literal(Lit.fromInt(0)),
            None,
            xExpr
          )(using Region(3, 4)),
          TypedExpr.Branch(
            Pattern.WildCard,
            None,
            TypedExpr.Recur(NonEmptyList.one(xExpr), intType, Region(4, 5))
          )(using Region(5, 6))
        ),
        Region(6, 7)
      ),
      Region(7, 8)
    )

    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          expr = ProtoConverter
            .buildExprs(ss.expressions.inOrder)
            .map(_(idx - 1))
          res <- expr.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    testFn(loopExpr)
  }

  test("we can roundtrip Match kind through proto") {
    val intType = rankn.Type.IntType
    val x = Identifier.Name("x")
    val expr = TypedExpr.Match(
      Declaration.MatchKind.Recur,
      TypedExpr.Local(x, intType, Region(1, 2)),
      NonEmptyList.one(
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Literal(Lit.fromInt(0), intType, Region(2, 3))
        )(using Region(3, 4))
      ),
      Region(4, 5)
    )

    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          decoded = ProtoConverter.buildExprs(ss.expressions.inOrder).map(_(idx - 1))
          res <- decoded.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    testFn(expr)
  }

  test("we can roundtrip guarded match branches through proto") {
    val intType = rankn.Type.IntType
    val boolType = rankn.Type.BoolType
    val x = Identifier.Name("x")
    val xExpr = TypedExpr.Local(x, intType, Region(1, 2))
    val eqInt = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      rankn.Type.Fun(NonEmptyList.of(intType, intType), boolType),
      Region(2, 3)
    )
    val guardExpr = TypedExpr.App(
      eqInt,
      NonEmptyList.of(
        xExpr,
        TypedExpr.Literal(Lit.fromInt(1), intType, Region(3, 4))
      ),
      boolType,
      Region(4, 5)
    )
    val guardedMatch = TypedExpr.Match(
      xExpr,
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.WildCard,
          Some(guardExpr),
          TypedExpr.Literal(Lit.fromInt(7), intType, Region(5, 6))
        )(using Region(6, 7))
      ),
      Region(7, 8)
    )

    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          expr = ProtoConverter
            .buildExprs(ss.expressions.inOrder)
            .map(_(idx - 1))
          res <- expr.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    testFn(guardedMatch)
  }

  test("TypedExpr proto encodes BoolGuard on legacy guardExpr field") {
    val intType = rankn.Type.IntType
    val boolType = rankn.Type.BoolType
    val x = Identifier.Name("x")
    val xExpr = TypedExpr.Local(x, intType, Region(1, 2))
    val eqInt = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      rankn.Type.Fun(NonEmptyList.of(intType, intType), boolType),
      Region(2, 3)
    )
    val guardExpr = TypedExpr.App(
      eqInt,
      NonEmptyList.of(
        xExpr,
        TypedExpr.Literal(Lit.fromInt(1), intType, Region(3, 4))
      ),
      boolType,
      Region(4, 5)
    )
    val guardedMatch = TypedExpr.Match(
      xExpr,
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.WildCard,
          Some(guardExpr),
          TypedExpr.Literal(Lit.fromInt(7), intType, Region(5, 6))
        )(using Region(6, 7))
      ),
      Region(7, 8)
    )

    val encoded = ProtoConverter.runTab(
      ProtoConverter.typedExprToProto(guardedMatch)
    ).map { case (ss, idx) =>
      ss.expressions.inOrder(idx - 1)
    }

    encoded match {
      case Success(rootExprProto) =>
        rootExprProto.value match {
          case proto.TypedExpr.Value.MatchExpr(matchProto) =>
            val branch = matchProto.branches.head
            assertNotEquals(branch.guardExpr, 0)
            assertEquals(branch.matchGuard, None)
          case other =>
            fail(s"expected encoded match expr, got $other")
        }
      case Failure(err) =>
        fail(s"expected encoding to succeed, got $err")
    }
  }

  test("we can roundtrip match branch pattern regions through proto") {
    val intType = rankn.Type.IntType
    val x = Identifier.Name("x")
    val xExpr = TypedExpr.Local(x, intType, Region(1, 2))
    val matchExpr = TypedExpr.Match(
      xExpr,
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.Literal(Lit.fromInt(1)),
          None,
          TypedExpr.Literal(Lit.fromInt(7), intType, Region(2, 3))
        )(using Region(10, 11)),
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Literal(Lit.fromInt(9), intType, Region(3, 4))
        )(using Region(11, 12))
      ),
      Region(4, 5)
    )

    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          expr = ProtoConverter
            .buildExprs(ss.expressions.inOrder)
            .map(_(idx - 1))
          res <- expr.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    testFn(matchExpr)
  }

  test("we can roundtrip interface through proto") {
    forAll(Generators.interfaceGen) { iface =>
      law(
        iface,
        ProtoConverter.interfaceToProto,
        ProtoConverter.interfaceFromProto
      )
    }
  }

  val sortedEq: Eq[List[Package.Interface]] =
    new Eq[List[Package.Interface]] {
      def eqv(l: List[Package.Interface], r: List[Package.Interface]) =
        // we are only sorting the left because we expect the right
        // to come out sorted
        l.sortBy(_.name.asString) === r
    }

  test("we can roundtrip interfaces through proto") {
    forAll(Generators.smallDistinctByList(Generators.interfaceGen)(_.name)) {
      ifaces =>
        law(
          ifaces,
          ProtoConverter.interfacesToProto[List],
          ProtoConverter.interfacesFromProto
        )(using sortedEq)
    }
  }

  test("we can roundtrip interfaces from full packages through proto") {
    forAll(Generators.genPackage(genRegion, 10)) { packMap =>
      val ifaces = packMap.iterator.map { case (_, p) =>
        Package.interfaceOf(p)
      }.toList
      law(
        ifaces,
        ProtoConverter.interfacesToProto[List],
        ProtoConverter.interfacesFromProto
      )(using sortedEq)
    }
  }

  test("test some hand written packages") {
    def ser(p: List[Package.Compiled]): Try[List[proto.Package]] =
      p.traverse(ProtoConverter.packageToProto)
    def deser(ps: List[proto.Package]): Try[List[Package.Compiled]] =
      ProtoConverter.packagesFromProto(Nil, ps).map { case (_, p) =>
        p.sortBy(_.name)
      }

    TestUtils.testInferred(
      List(
        """package Foo

export bar

bar = 1
"""
      ),
      "Foo",
      (packs, _) =>
        law(
          packs.toMap.values.toList.sortBy(_.name),
          ser,
          deser
        )
    )
  }

  test("we can roundtrip packages through proto") {
    forAll(Generators.genPackage(genRegion, 10)) { packMap =>
      def ser(p: List[Package.Compiled]): Try[List[proto.Package]] =
        p.traverse(ProtoConverter.packageToProto)
      def deser(ps: List[proto.Package]): Try[List[Package.Compiled]] =
        ProtoConverter.packagesFromProto(Nil, ps).map { case (_, p) =>
          p.sortBy(_.name)
        }

      val packList = packMap.toList.sortBy(_._1).map(_._2)
      law(packList, ser, deser)
    }
  }

  test("interface proto preserves exported type aliases") {
    val compiled = compilePackage(
      """package Proto/AliasIface
        |
        |export Box, Foo, mkFoo
        |
        |struct Box(item)
        |
        |type Foo = Box[Int]
        |
        |mkFoo: Foo = Box(1)
        |""".stripMargin
    )
    val iface = Package.interfaceOf(compiled)
    law(iface, ProtoConverter.interfaceToProto, ProtoConverter.interfaceFromProto)
  }

  test("compiled package roundtrip preserves local type aliases") {
    val compiled = compilePackage(
      """package Proto/AliasPack
        |
        |export main
        |
        |struct Box(item)
        |
        |type Foo = Box[Int]
        |
        |def unwrap(box: Foo) -> Int:
        |  match box:
        |    case Box(v): v
        |
        |foo: Foo = Box(1)
        |
        |main = unwrap(foo)
        |""".stripMargin
    )

    assertEquals(roundTrip(compiled), compiled)
  }

  private def compilePackage(source: String): Package.Compiled = {
    val parsed = Parser.unsafeParse(Package.parser, source)
    val withPath =
      NonEmptyList.one((("proto-roundtrip", LocationMap(source)), parsed))

    Par.noParallelism {
      PackageMap
        .typeCheckParsed(withPath, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(
          errs => fail(errs.toList.mkString("typecheck failed: ", "\n", "")),
          _.toMap.getOrElse(parsed.name, fail(s"missing package ${parsed.name}"))
        )
    }
  }

  @annotation.tailrec
  private def stripWrappers(
      expr: TypedExpr[Region]
  ): TypedExpr[Region] =
    expr match {
      case TypedExpr.Generic(_, in)       => stripWrappers(in)
      case TypedExpr.Annotation(in, _, _) => stripWrappers(in)
      case _                              => expr
    }

  private def roundTrip(pack: Package.Compiled): Package.Compiled =
    ProtoConverter.packageToProto(pack) match {
      case Failure(err) => fail(s"failed to encode package: $err")
      case Success(protoPack) =>
        ProtoConverter.packagesFromProto(Nil, protoPack :: Nil) match {
          case Failure(err) =>
            fail(s"failed to decode package: $err")
          case Success((_, decoded :: Nil)) =>
            decoded
          case Success((_, other)) =>
            fail(s"expected one package after roundtrip, got ${other.map(_.name)}")
        }
    }

  property("compiled package roundtrip law holds for generated sources") {
    forAll(genCompiledPackageSource) { source =>
      val compiled = compilePackage(source)
      assertEquals(roundTrip(compiled), compiled)
    }
  }

  test("compiled package roundtrip preserves typed-expression regions") {
    val source =
      """package Proto/Regions
        |
        |export main
        |
        |def id(x: Int) -> Int:
        |  x
        |
        |main = id(1)
        |""".stripMargin

    val compiled = compilePackage(source)
    assertEquals(roundTrip(compiled), compiled)
  }

  test("compiled package roundtrip preserves branch pattern regions") {
    val source =
      """package Proto/MatchRegions
        |
        |export select
        |
        |def select(opt: Option[Int]) -> Int:
        |  match opt:
        |    case Some(v): v
        |    case None: 0
        |""".stripMargin

    val compiled = compilePackage(source)
    val roundTripped = roundTrip(compiled)

    def branchesOf(pack: Package.Compiled): NonEmptyList[TypedExpr.Branch[Region]] = {
      val selectExpr = pack.lets.collectFirst {
        case (Identifier.Name("select"), _, te) => te
      }.getOrElse(fail(s"missing select in ${pack.name}"))

      stripWrappers(selectExpr) match {
        case TypedExpr.AnnotatedLambda(_, body, _) =>
          stripWrappers(body) match {
            case TypedExpr.Match(_, branches, _) => branches
            case other                           =>
              fail(s"expected select body to be a match expression, got $other")
          }
        case other =>
          fail(s"expected select to be a lambda, got $other")
      }
    }

    val originalBranches = branchesOf(compiled)
    val decodedBranches = branchesOf(roundTripped)

    assert(originalBranches.exists(b => !b.patternRegion.eqv(Region.empty)))
    assertEquals(decodedBranches.map(_.patternRegion), originalBranches.map(_.patternRegion))
  }

  test("TypedExpr proto roundtrip preserves MatchGuard branches") {
    val intType = rankn.Type.IntType
    val boolType = rankn.Type.BoolType
    val pairPack = PackageName.parts("Proto", "MatchGuard")
    val pairCtor = Constructor("Pair")
    val pairType =
      Type.TyConst(Type.Const.Defined(pairPack, TypeName(pairCtor)))
    val value = Identifier.Name("value")
    val even = Identifier.Name("even")
    val valueExpr = TypedExpr.Local(value, pairType, Region(1, 2))
    val eqInt = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      Type.Fun(NonEmptyList.of(intType, intType), boolType),
      Region(2, 3)
    )
    val innerGuardExpr = TypedExpr.App(
      eqInt,
      NonEmptyList.of(
        TypedExpr.Local(even, intType, Region(3, 4)),
        TypedExpr.Literal(Lit.fromInt(4), intType, Region(4, 5))
      ),
      boolType,
      Region(5, 6)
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
            TypedExpr.MatchGuard(valueExpr, guardPattern, Some(innerGuardExpr))(using
              Region(6, 7)
            )
          ),
          TypedExpr.Local(even, intType, Region(7, 8))
        )(using Region(8, 9)),
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Literal(Lit.fromInt(0), intType, Region(9, 10))
        )(using Region(10, 11))
      ),
      Region(11, 12)
    )

    val testFn = tabLaw(ProtoConverter.typedExprToProto(_: TypedExpr[Region])) {
      (ss, idx) =>
        for {
          tps <- ProtoConverter.buildTypes(ss.types.inOrder)
          pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
          patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
          decodedExpr = ProtoConverter
            .buildExprs(ss.expressions.inOrder)
            .map(_(idx - 1))
          res <- decodedExpr.local[ProtoConverter.DecodeState](
            _.withTypes(tps).withPatterns(patTab)
          )
        } yield res
    }

    testFn(expr)
  }

  test("TypedExpr proto decode rejects branches with both guard encodings set") {
    val intType = rankn.Type.IntType
    val value = Identifier.Name("value")
    val expr = TypedExpr.Match(
      TypedExpr.Local(value, intType, Region(1, 2)),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Literal(Lit.fromInt(0), intType, Region(2, 3))
        )(using Region(3, 4))
      ),
      Region(4, 5)
    )

    val decoded = ProtoConverter.runTab(ProtoConverter.typedExprToProto(expr)).flatMap {
      case (ss, idx) =>
        val decodedExpr = for {
          rootExprProto <- ss.expressions.inOrder.lift(idx - 1) match {
            case Some(exprProto) => Success(exprProto)
            case None =>
              Failure(new Exception(s"missing root expression at index $idx"))
          }
          matchProto <- rootExprProto.value match {
            case proto.TypedExpr.Value.MatchExpr(m) => Success(m)
            case other =>
              Failure(new Exception(s"expected encoded match expr, got $other"))
          }
          mutatedRoot = rootExprProto.copy(
            value = proto.TypedExpr.Value.MatchExpr(
              matchProto.copy(
                branches = matchProto.branches.updated(
                  0,
                  matchProto.branches.head.copy(
                    guardExpr = 1,
                    matchGuard = Some(proto.MatchGuard())
                  )
                )
              )
            )
          )
          mutatedExprs = ss.expressions.inOrder.updated(idx - 1, mutatedRoot)
          ds = ProtoConverter.DecodeState.init(ss.strings.inOrder)
          res <- {
            for {
              tps <- ProtoConverter.buildTypes(ss.types.inOrder)
              pats = ProtoConverter.buildPatterns(ss.patterns.inOrder)
              patTab <- pats.local[ProtoConverter.DecodeState](_.withTypes(tps))
              res <- ProtoConverter
                .buildExprs(mutatedExprs)
                .map(_(idx - 1))
                .local[ProtoConverter.DecodeState](
                  _.withTypes(tps).withPatterns(patTab)
                )
            } yield res
          }.run(ds)
        } yield res

        decodedExpr
    }

    decoded match {
      case Failure(err) =>
        assert(err.getMessage.contains("both guardExpr and matchGuard set"))
      case Success(decodedValue) =>
        fail(s"expected invalid guard decode failure, got $decodedValue")
    }
  }

  test("packagesFromProto accepts interface/package name overlap") {
    forAll(Generators.genPackage(genRegion, 5)) { packMap =>
      val packs = packMap.values.toList
      val ifaces = packs.map(Package.interfaceOf(_))
      val res = for {
        ifacesProto <- ifaces.traverse(ProtoConverter.interfaceToProto)
        packsProto <- packs.traverse(ProtoConverter.packageToProto)
        decoded <- ProtoConverter.packagesFromProto(ifacesProto, packsProto)
      } yield decoded

      assert(res.isSuccess, res.toString)
    }
  }

  test(
    "packagesFromProto can decode package with external dependency interfaces"
  ) {
    TestUtils.testInferred(
      List(
        """package Other/Dep

export dep_value

dep_value = 42
""",
        """package Main

from Other/Dep import dep_value

export main

main = dep_value
"""
      ),
      "Main",
      (packs, _) => {
        val typedPacks = packs.toMap.values.toList
          .filterNot(_.name == PackageName.PredefName)

        val depPack = typedPacks.find(_.name.asString == "Other/Dep")
        val mainPack = typedPacks.find(_.name.asString == "Main")
        assert(depPack.nonEmpty, typedPacks.map(_.name.asString).toString)
        assert(mainPack.nonEmpty, typedPacks.map(_.name.asString).toString)

        val res = for {
          protoMain <- ProtoConverter.packageToProto(mainPack.get)
        } yield {
          val failWithoutDeps =
            ProtoConverter.packagesFromProto(Nil, protoMain :: Nil)
          val successWithDeps = ProtoConverter.packagesFromProto(
            Nil,
            protoMain :: Nil,
            Package.interfaceOf(depPack.get) :: Nil
          )
          (failWithoutDeps, successWithDeps)
        }

        assert(res.isSuccess, res.toString)
        val (failWithoutDeps, successWithDeps) = res.get
        assert(failWithoutDeps.isFailure, failWithoutDeps.toString)
        assert(successWithDeps.isSuccess, successWithDeps.toString)
        assert(successWithDeps.get._2.nonEmpty)
      }
    )
  }

  private def interfaceWithConstructorDefault(
      defaultBinding: Option[Identifier.Bindable],
      defaultType: Option[Type] = None
  ): Package.Interface = {
    val pack = PackageName.parts("Proto", "Defaults")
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

  private def firstConstructorDefault(
      iface: Package.Interface
  ): Option[Identifier.Bindable] =
    iface.exports.collectFirst {
      case ExportedName.Constructor(_, Referant.Constructor(_, cf))
          if cf.args.nonEmpty =>
        cf.args.head.defaultBinding
    }.flatten

  private def firstConstructorDefaultType(
      iface: Package.Interface
  ): Option[Type] =
    iface.exports.collectFirst {
      case ExportedName.Constructor(_, Referant.Constructor(_, cf))
          if cf.args.nonEmpty =>
        cf.args.head.defaultType
    }.flatten

  test("interface proto preserves constructor default bindings") {
    val expectedDefault = Some(Identifier.Name("default_value"))
    val iface = interfaceWithConstructorDefault(expectedDefault)
    val protoIface = ProtoConverter.interfaceToProto(iface) match {
      case Success(p)   => p
      case Failure(err) => fail(s"failed to encode interface: $err")
    }

    val encodedDefaultIdx =
      protoIface.definedTypes.head.constructors.head.params.head.defaultBindingName
    assert(encodedDefaultIdx > 0, s"expected non-zero proto default index")

    val decoded = ProtoConverter.interfaceFromProto(protoIface) match {
      case Success(i)   => i
      case Failure(err) => fail(s"failed to decode interface: $err")
    }
    assertEquals(firstConstructorDefault(decoded), expectedDefault)
  }

  test("interface proto decodes missing constructor default field as None") {
    val iface = interfaceWithConstructorDefault(Some(Identifier.Name("default")))
    val protoIface = ProtoConverter.interfaceToProto(iface) match {
      case Success(p)   => p
      case Failure(err) => fail(s"failed to encode interface: $err")
    }

    val legacyProto = protoIface.copy(
      definedTypes = protoIface.definedTypes.map { dt =>
        dt.copy(
          constructors = dt.constructors.map { cf =>
            cf.copy(params = cf.params.map(_.copy(defaultBindingName = 0)))
          }
        )
      }
    )

    val decodedLegacy = ProtoConverter.interfaceFromProto(legacyProto) match {
      case Success(i)   => i
      case Failure(err) => fail(s"failed to decode legacy interface: $err")
    }
    assertEquals(firstConstructorDefault(decodedLegacy), None)
  }

  test("interface proto preserves constructor default helper types") {
    val expectedType = Some(
      Type.forAll(
        List((Type.Var.Bound("a"), Kind.Type)),
        Type.TyApply(Type.OptionType, Type.TyVar(Type.Var.Bound("a")))
      )
    )
    val iface = interfaceWithConstructorDefault(
      Some(Identifier.Name("default_value")),
      expectedType
    )
    val protoIface = ProtoConverter.interfaceToProto(iface) match {
      case Success(p)   => p
      case Failure(err) => fail(s"failed to encode interface: $err")
    }

    val encodedDefaultTypeIdx =
      protoIface.definedTypes.head.constructors.head.params.head.defaultTypeOf
    assert(encodedDefaultTypeIdx > 0, s"expected non-zero proto default type index")

    val decoded = ProtoConverter.interfaceFromProto(protoIface) match {
      case Success(i)   => i
      case Failure(err) => fail(s"failed to decode interface: $err")
    }
    assertEquals(firstConstructorDefaultType(decoded), expectedType)
  }

  test("interface proto decodes missing constructor default type field as None") {
    val iface = interfaceWithConstructorDefault(
      Some(Identifier.Name("default")),
      Some(Type.IntType)
    )
    val protoIface = ProtoConverter.interfaceToProto(iface) match {
      case Success(p)   => p
      case Failure(err) => fail(s"failed to encode interface: $err")
    }

    val legacyProto = protoIface.copy(
      definedTypes = protoIface.definedTypes.map { dt =>
        dt.copy(
          constructors = dt.constructors.map { cf =>
            cf.copy(params = cf.params.map(_.copy(defaultTypeOf = 0)))
          }
        )
      }
    )

    val decodedLegacy = ProtoConverter.interfaceFromProto(legacyProto) match {
      case Success(i)   => i
      case Failure(err) => fail(s"failed to decode legacy interface: $err")
    }
    assertEquals(firstConstructorDefaultType(decodedLegacy), None)
  }

}
