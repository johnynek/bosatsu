package dev.bosatsu.rankn

import cats.data.{Ior, NonEmptyList}
import dev.bosatsu._

import Expr._
import Type.Var.Bound
import Type.forAll

import TestUtils.{checkEnvExpr, checkLast, predefResolvedImport, testPackage}

import Identifier.Constructor

import cats.syntax.all._

class RankNInferTest extends munit.FunSuite with ParTest {

  val emptyRegion: Region = Region(0, 0)

  def tv(a: String): Type.Leaf = Type.TyVar(Type.Var.Bound(a))

  implicit val unitRegion: HasRegion[Unit] =
    HasRegion.instance(_ => emptyRegion)

  private def strToConst(str: Identifier.Constructor): Type.Const =
    str.asString match {
      case "Int"    => Type.Const.predef("Int")
      case "String" => Type.Const.predef("String")
      case "List"   => Type.Const.predef("List")
      case _        => Type.Const.Defined(testPackage, TypeName(str))
    }

  def asFullyQualified(
      ns: Iterable[(Identifier, Type)]
  ): Map[Infer.Name, Type] =
    ns.iterator.map { case (n, t) => ((Some(testPackage), n), t) }.toMap

  def typeFrom(str: String): Type = {
    val typeRef = Parser.unsafeParse(TypeRef.parser, str)
    TypeRefConverter[cats.Id](typeRef)(strToConst(_))
  }

  def runUnify(left: String, right: String) = {
    val t1 = typeFrom(left)
    val t2 = typeFrom(right)

    (Infer.substitutionCheck(t1, t2, emptyRegion, emptyRegion) >>
      Infer.substitutionCheck(t2, t1, emptyRegion, emptyRegion))
      .runFully(Map.empty, Map.empty, Type.builtInKinds)
  }

  private def assertReplayableSubtype(left: Type, right: Type): Unit = {
    val proof = Infer
      .subtypeProof(left, right, Map.empty, emptyRegion, emptyRegion)
      .runFully(Map.empty, Map.empty, Type.builtInKinds)
      .fold(
        error =>
          fail(s"failed to derive ${left.show} <: ${right.show}: $error"),
        identity
      )
    assertEquals(
      proof.validate(TypeEnv.empty, left, right, Map.empty),
      Right(())
    )
  }

  def assertTypesUnify(left: String, right: String) = {
    val res = runUnify(left, right)
    assert(res.isRight, s"$left does not unify with $right\n\n$res")
    assertReplayableSubtype(typeFrom(left), typeFrom(right))
    assertReplayableSubtype(typeFrom(right), typeFrom(left))
  }

  // Test that left is strictly smaller (not equal to right)
  def assert_:<:(left: String, right: String) = {
    val t1 = typeFrom(left)
    val t2 = typeFrom(right)

    val res1 = Infer
      .substitutionCheck(t1, t2, emptyRegion, emptyRegion)
      .runFully(Map.empty, Map.empty, Type.builtInKinds)
    assert(res1.isRight, s"$left is not :<: $right\n\n$res1")
    assertReplayableSubtype(t1, t2)

    val res2 = Infer
      .substitutionCheck(t2, t1, emptyRegion, emptyRegion)
      .runFully(Map.empty, Map.empty, Type.builtInKinds)
    assert(res2.isLeft, s"$left is unexpectedly = $right\n\n$res2")
  }

  def assertTypesDisjoint(left: String, right: String) = {
    val t1 = typeFrom(left)
    val t2 = typeFrom(right)

    val res1 = Infer
      .substitutionCheck(t1, t2, emptyRegion, emptyRegion)
      .runFully(Map.empty, Map.empty, Type.builtInKinds)
    val res2 = Infer
      .substitutionCheck(t2, t1, emptyRegion, emptyRegion)
      .runFully(Map.empty, Map.empty, Type.builtInKinds)

    assert(res1.isLeft, s"$left is unexpectedly :<: $right\n\n$res1")
    assert(res2.isLeft, s"$right is unexpectedly :<: $left\n\n$res2")
  }

  def defType(n: String): Type.Const.Defined =
    Type.Const.Defined(testPackage, TypeName(Identifier.Constructor(n)))

  def b(a: String) = (Type.Var.Bound(a), Kind.Type)
  def b1(a: String) = (Type.Var.Bound(a), Kind(Kind.Type.in))

  val withBools: Map[Infer.Name, Type] =
    Map(
      (
        Some(PackageName.PredefName),
        Identifier.literal("True")
      ) -> Type.BoolType,
      (
        Some(PackageName.PredefName),
        Identifier.literal("False")
      ) -> Type.BoolType
    )
  val boolTypes: Map[(PackageName, Constructor), Infer.Cons] =
    Map(
      (
        (PackageName.PredefName, Constructor("True")),
        (Nil, Nil, Nil, Type.Const.predef("Bool"))
      ),
      (
        (PackageName.PredefName, Constructor("False")),
        (Nil, Nil, Nil, Type.Const.predef("Bool"))
      )
    )

  private val predefKinds: Map[Type.Const.Defined, Kind] =
    Package.interfaceOf(PackageMap.predefCompiled).exportedTypeEnv.toKindMap

  def testType[A: HasRegion](term: Expr[A], ty: Type) =
    Infer.typeCheck(term).runFully(withBools, boolTypes, predefKinds) match {
      case Left(err)  => assert(false, err)
      case Right(tpe) => assert(tpe.getType.sameAs(ty), term.toString)
    }

  def testLetTypes[A: HasRegion](terms: List[(String, Expr[A], Type)]) =
    Infer
      .typeCheckLets(
        testPackage,
        terms.map { case (k, v, _) =>
          (Identifier.Name(k), RecursionKind.NonRecursive, v)
        },
        Map.empty
      )
      .runFully(withBools, boolTypes, Type.builtInKinds) match {
      case Left(err)   => assert(false, err)
      case Right(tpes) =>
        assertEquals(tpes.size, terms.size)
        terms.zip(tpes).foreach { case ((n, exp, expt), (n1, _, te)) =>
          assertEquals(
            n,
            n1.sourceCodeRepr,
            s"the name changed: $n != $n1"
          )
          assertEquals(
            te.getType,
            expt,
            s"$n = $exp failed to typecheck to $expt, got ${te.getType}"
          )
        }
    }

  def lit(i: Int): Expr[Unit] = Literal(Lit(i.toLong), ())
  def lit(b: Boolean): Expr[Unit] =
    if (b) Global(PackageName.PredefName, Identifier.Constructor("True"), ())
    else Global(PackageName.PredefName, Identifier.Constructor("False"), ())
  def let(n: String, expr: Expr[Unit], in: Expr[Unit]): Expr[Unit] =
    Let(Identifier.Name(n), expr, in, RecursionKind.NonRecursive, ())
  def lambda(arg: String, result: Expr[Unit]): Expr[Unit] =
    Lambda(NonEmptyList.one((Identifier.Name(arg), None)), result, ())
  def v(name: String): Expr[Unit] =
    Identifier.unsafe(name) match {
      case c @ Identifier.Constructor(_) => Global(testPackage, c, ())
      case b: Identifier.Bindable        => Local(b, ())
    }
  def ann(expr: Expr[Unit], t: Type): Expr[Unit] = Annotation(expr, t, ())

  def app(fn: Expr[Unit], arg: Expr[Unit]): Expr[Unit] =
    App(fn, NonEmptyList.one(arg), ())
  def alam(arg: String, tpe: Type, res: Expr[Unit]): Expr[Unit] =
    Lambda(NonEmptyList.one((Identifier.Name(arg), Some(tpe))), res, ())

  def ife(cond: Expr[Unit], ift: Expr[Unit], iff: Expr[Unit]): Expr[Unit] =
    Expr.ifExpr(cond, ift, iff, ())
  def matche(
      arg: Expr[Unit],
      branches: NonEmptyList[(Pattern[String, Type], Expr[Unit])]
  ): Expr[Unit] =
    Match(
      arg,
      branches.map { case (p, e) =>
        val p1 = p.mapName(n => (testPackage, Constructor(n)))
        Expr.Branch(p1, None, e)(using Region.empty)
      },
      ()
    )

  /** Check that a no import program has a given type
    */
  def parseProgram(statement: String, tpe: String) =
    checkLast(statement) { te0 =>
      val te = te0 // TypedExprNormalization.normalize(te0).getOrElse(te0)
      te.traverseType[cats.Id] {
        case t @ Type.TyVar(Type.Var.Skolem(_, _, _, _)) =>
          fail(s"illegate skolem ($t) escape in $te")
          t
        case t @ Type.TyMeta(_) =>
          fail(s"illegate meta ($t) escape in $te")
          t
        case good =>
          good
      }: Unit
      // make sure we can render repr:
      val rendered = te.repr
      val tp = te.getType
      lazy val teStr = Type.fullyResolvedDocument.document(tp).render(80)
      assert(
        Type.freeTyVars(tp :: Nil).isEmpty,
        s"illegal inferred type: $teStr, in: $rendered"
      )

      assert(Type.metaTvs(tp :: Nil).isEmpty, s"illegal inferred type: $teStr")
      val expectedTpe = typeFrom(tpe)
      val expectedTpeStr =
        Type.fullyResolvedDocument.document(expectedTpe).render(80)
      assert(
        te.getType.sameAs(expectedTpe),
        s"$teStr != $expectedTpeStr\n\nfound: ${te.repr.render(80)}"
      )
    }

  // this could be used to test the string representation of expressions
  def checkTERepr(statement: String, repr: String) =
    checkLast(statement)(te => assertEquals(te.repr.render(80), repr))

  /** Test that a program is ill-typed
    */
  def parseProgramIllTyped(statement: String) = {
    val stmts = Parser.unsafeParse(Statement.parser, statement)
    Package.inferBody(testPackage, Nil, stmts) match {
      case Ior.Left(_) | Ior.Both(_, _) => assert(true)
      case Ior.Right(program)           =>
        fail(
          "expected an invalid program, but got:\n\n" + program.lets
            .map { case (b, r, t) =>
              s"$b: $r = ${t.repr.render(80)}"
            }
            .mkString("\n\n")
        )
    }
  }

  test("assert some basic unifications") {
    assertTypesUnify("forall a. a", "forall b. b")
    assertTypesUnify("exists a. a", "exists b. b")
    assert_:<:("forall a. a", "Int")
    assert_:<:("forall a. a", "exists a. a")
    // function is contravariant in first arg test that against the above
    assert_:<:("Int -> Int", "(forall a. a) -> Int")

    assert_:<:("forall a, b. a -> b", "forall b. b -> Int")
    assert_:<:("forall a, b. a -> b", "forall a. a -> (forall b. b -> b)")

    // forall commutes with covariant types
    assertTypesUnify("forall b. Int -> b", "Int -> (forall b. b)")
    assertTypesUnify("forall a, b. a -> b", "forall a. a -> (forall b. b)")
    assertTypesUnify("forall a. List[a]", "List[forall a. a]")

    // exists a. a is a top type
    assert_:<:("Int", "exists a. a")
    assert_:<:("(exists a. a) -> Int", "exists a. (a -> Int)")
    assert_:<:("(exists a. a) -> Int", "Int -> Int")
    assertTypesUnify("(exists a. a) -> Int", "forall a. a -> Int")
    assertTypesUnify("exists a. List[a]", "List[exists a. a]")
    assertTypesUnify("exists a. (Int -> a)", "Int -> (exists a. a)")
    assertTypesUnify("(exists a. a) -> Int", "(exists a. a) -> Int")
    assert_:<:("forall a. a -> a", "(exists a. a) -> (exists a. a)")

    assert_:<:("forall a. a -> Int", "(forall a. a) -> Int")
    assertTypesUnify(
      "((forall a. a) -> Int) -> Int",
      "forall a. (a -> Int) -> Int"
    )
    assert_:<:("List[forall a. a -> Int]", "List[(forall a. a) -> Int]")

    assertTypesUnify(
      "forall f: +* -> *. f[forall a. a]",
      "forall a. forall f: +* -> *. f[a]"
    )
    assert_:<:("forall f: * -> *. f[Int]", "forall f: +* -> *. f[Int]")
    assert_:<:("forall f: * -> *. f[Int]", "forall f: -* -> *. f[Int]")
    assert_:<:("forall f: +* -> *. f[Int]", "forall f: 👻* -> *. f[Int]")
    assert_:<:("forall f: -* -> *. f[Int]", "forall f: 👻* -> *. f[Int]")
    assert_:<:(
      "forall a. forall f: * -> *. f[a]",
      "forall f: * -> *. f[forall a. a]"
    )
    assert_:<:(
      "forall a. forall f: -* -> *. f[a]",
      "forall f: -* -> *. f[forall a. a]"
    )

    assertTypesUnify("(forall a. a) -> Int", "(forall a. a) -> Int")
    assertTypesUnify(
      "(forall a. a -> Int) -> Int",
      "(forall a. a -> Int) -> Int"
    )
    assert_:<:("forall a, b. a -> b -> b", "forall a. a -> a -> a")
    assert_:<:("forall a, b. a -> b", "forall b, c. b -> (c -> Int)")
    assert_:<:("forall a, f: * -> *. f[a]", "forall x. List[x]")
    assert_:<:("forall a, f: +* -> *. f[a]", "forall x. List[x]")
    assertTypesDisjoint("forall a, f: -* -> *. f[a]", "forall x. List[x]")

    assertTypesDisjoint("Int", "String")
    assertTypesDisjoint("Int -> Unit", "String")
    assertTypesDisjoint("Int -> Unit", "String -> a")
    assertTypesUnify("forall a. Int", "Int")

    // Test unbound vars
    assertTypesDisjoint("a", "Int")
    assertTypesDisjoint("Int", "a")

    assert_:<:(
      "forall f: * -> *, a, b. (f[a], a -> f[b]) -> f[b]",
      "forall f: +* -> *, a, b. (f[a], a -> f[b]) -> f[b]"
    )
  }

  test("Basic inferences") {

    testType(lit(100), Type.IntType)
    testType(let("x", lambda("y", v("y")), lit(100)), Type.IntType)
    testType(
      lambda("y", v("y")),
      forAll(
        NonEmptyList.of(b("a")),
        Type.Fun(Type.TyVar(Bound("a")), Type.TyVar(Bound("a")))
      )
    )
    testType(
      lambda("y", lambda("z", v("y"))),
      forAll(
        NonEmptyList.of(b("a"), b("b")),
        Type.Fun(
          Type.TyVar(Bound("a")),
          Type.Fun(Type.TyVar(Bound("b")), Type.TyVar(Bound("a")))
        )
      )
    )

    testType(app(lambda("x", v("x")), lit(100)), Type.IntType)
    testType(
      ann(app(lambda("x", v("x")), lit(100)), Type.IntType),
      Type.IntType
    )
    testType(app(alam("x", Type.IntType, v("x")), lit(100)), Type.IntType)

    // test branches
    testType(ife(lit(true), lit(0), lit(1)), Type.IntType)
    testType(let("x", lit(0), ife(lit(true), v("x"), lit(1))), Type.IntType)

    val identFnType =
      forAll(
        NonEmptyList.of(b("a")),
        Type.Fun(Type.TyVar(Bound("a")), Type.TyVar(Bound("a")))
      )
    testType(
      let(
        "x",
        lambda("y", v("y")),
        ife(lit(true), v("x"), ann(lambda("x", v("x")), identFnType))
      ),
      identFnType
    )

    // test some lets
    testLetTypes(
      List(
        ("x", lit(100), Type.IntType),
        ("y", Expr.Global(testPackage, Identifier.Name("x"), ()), Type.IntType)
      )
    )
  }

  test("match inference") {
    testType(
      matche(
        lit(10),
        NonEmptyList.of(
          (Pattern.WildCard, lit(0))
        )
      ),
      Type.IntType
    )

    testType(
      matche(
        lit(true),
        NonEmptyList.of(
          (Pattern.WildCard, lit(0))
        )
      ),
      Type.IntType
    )

    testType(
      matche(
        lit(true),
        NonEmptyList.of(
          (Pattern.Annotation(Pattern.WildCard, Type.BoolType), lit(0))
        )
      ),
      Type.IntType
    )
  }

  test(
    "match guards typecheck in pattern scope and do not leak to later branches"
  ) {
    val vname = Identifier.Name("v")
    val guarded = Expr.Match(
      lit(true),
      NonEmptyList.of(
        Expr.Branch(Pattern.Var(vname), Some(v("v")), lit(0))(using
          Region.empty
        ),
        Expr.Branch(Pattern.WildCard, None, lit(1))(using Region.empty)
      ),
      ()
    )

    testType(guarded, Type.IntType)

    val leaked = Expr.Match(
      lit(true),
      NonEmptyList.of(
        Expr.Branch(Pattern.Var(vname), Some(lit(true)), lit(0))(using
          Region.empty
        ),
        Expr.Branch(Pattern.WildCard, None, v("v"))(using Region.empty)
      ),
      ()
    )

    Infer
      .typeCheck(leaked)
      .runFully(withBools, boolTypes, Type.builtInKinds) match {
      case Left(_)    => ()
      case Right(tpe) =>
        fail(s"expected branch-local binding to be unavailable, inferred: $tpe")
    }
  }

  test("match guards must be Bool") {
    val badGuard = Expr.Match(
      lit(true),
      NonEmptyList.of(
        Expr.Branch(Pattern.WildCard, Some(lit(0)), lit(0))(using
          Region.empty
        ),
        Expr.Branch(Pattern.WildCard, None, lit(1))(using Region.empty)
      ),
      ()
    )

    Infer
      .typeCheck(badGuard)
      .runFully(withBools, boolTypes, Type.builtInKinds) match {
      case Left(_)    => ()
      case Right(tpe) =>
        fail(s"expected non-Bool guard to fail typechecking, inferred: $tpe")
    }
  }

  object OptionTypes {
    val optName = defType("Option")
    val optType: Type.Leaf = Type.TyConst(optName)

    val pn = testPackage
    val definedOption = Map(
      ((pn, Constructor("Some")), (Nil, Nil, List(Type.IntType), optName)),
      ((pn, Constructor("None")), (Nil, Nil, Nil, optName))
    )

    val definedOptionGen = Map(
      (
        (pn, Constructor("Some")),
        (
          List((Bound("a"), Kind.Type.co)),
          Nil,
          List(Type.TyVar(Bound("a"))),
          optName
        )
      ),
      (
        (pn, Constructor("None")),
        (List((Bound("a"), Kind.Type.co)), Nil, Nil, optName)
      )
    )
  }

  test("match with custom non-generic types") {
    import OptionTypes._

    val constructors = Map(
      (
        Identifier.literal("Some"),
        Type.Fun(Type.IntType, optType)
      )
    )
    val kinds = Type.builtInKinds.updated(optName, Kind(Kind.Type.co))
    val kindNotGen = Type.builtInKinds.updated(optName, Kind.Type)

    def testWithOpt[A: HasRegion](term: Expr[A], ty: Type) =
      Infer
        .typeCheck(term)
        .runFully(
          withBools ++ asFullyQualified(constructors),
          definedOption ++ boolTypes,
          kindNotGen
        ) match {
        case Left(err)  => assert(false, err)
        case Right(tpe) => assertEquals(tpe.getType, ty, term.toString)
      }

    def failWithOpt[A: HasRegion](term: Expr[A]) =
      Infer
        .typeCheck(term)
        .runFully(
          withBools ++ asFullyQualified(constructors),
          definedOption ++ boolTypes,
          kinds
        ) match {
        case Left(_)    => assert(true)
        case Right(tpe) =>
          assert(false, s"expected to fail, but inferred type $tpe")
      }

    testWithOpt(
      matche(
        app(v("Some"), lit(1)),
        NonEmptyList.of(
          (Pattern.WildCard, lit(0))
        )
      ),
      Type.IntType
    )

    testWithOpt(
      matche(
        app(v("Some"), lit(1)),
        NonEmptyList.of(
          (
            Pattern.PositionalStruct(
              "Some",
              List(Pattern.Var(Identifier.Name("a")))
            ),
            v("a")
          ),
          (Pattern.PositionalStruct("None", Nil), lit(42))
        )
      ),
      Type.IntType
    )

    failWithOpt(
      matche(
        app(v("Some"), lit(1)),
        NonEmptyList.of(
          (Pattern.PositionalStruct("Foo", List(Pattern.WildCard)), lit(0))
        )
      )
    )
  }

  test("match with custom generic types") {
    import OptionTypes._

    val kinds = Type.builtInKinds.updated(optName, Kind(Kind.Type.co))

    val constructors = Map(
      (
        Identifier.literal("Some"),
        Type.forAll(
          NonEmptyList.of(b("a")),
          Type.Fun(
            tv("a"),
            Type.TyApply(optType, tv("a"))
          )
        )
      ),
      (
        Identifier.literal("None"),
        Type.forAll(
          NonEmptyList.of(b("a")),
          Type.TyApply(optType, tv("a"))
        )
      )
    )

    def testWithOpt[A: HasRegion](term: Expr[A], ty: Type) =
      Infer
        .typeCheck(term)
        .runFully(
          withBools ++ asFullyQualified(constructors),
          definedOptionGen ++ boolTypes,
          kinds
        ) match {
        case Left(err)  => assert(false, err)
        case Right(tpe) => assertEquals(tpe.getType, ty, term.toString)
      }

    def failWithOpt[A: HasRegion](term: Expr[A]) =
      Infer
        .typeCheck(term)
        .runFully(
          withBools ++ asFullyQualified(constructors),
          definedOptionGen ++ boolTypes,
          kinds
        ) match {
        case Left(_)    => assert(true)
        case Right(tpe) =>
          assert(false, s"expected to fail, but inferred type $tpe")
      }

    testWithOpt(
      matche(
        app(v("Some"), lit(1)),
        NonEmptyList.of(
          (Pattern.WildCard, lit(0))
        )
      ),
      Type.IntType
    )

    testWithOpt(
      matche(
        app(v("Some"), lit(1)),
        NonEmptyList.of(
          (
            Pattern.PositionalStruct(
              "Some",
              List(Pattern.Var(Identifier.Name("a")))
            ),
            v("a")
          ),
          (Pattern.PositionalStruct("None", Nil), lit(42))
        )
      ),
      Type.IntType
    )

    // Nested Some
    testWithOpt(
      matche(
        app(v("Some"), app(v("Some"), lit(1))),
        NonEmptyList.of(
          (
            Pattern.PositionalStruct(
              "Some",
              List(Pattern.Var(Identifier.Name("a")))
            ),
            v("a")
          )
        )
      ),
      Type.TyApply(optType, Type.IntType)
    )

    failWithOpt(
      matche(
        app(v("Some"), lit(1)),
        NonEmptyList.of(
          (Pattern.PositionalStruct("Foo", List(Pattern.WildCard)), lit(0))
        )
      )
    )
  }

  test("Test a constructor with ForAll") {

    val pureName = defType("Pure")
    val optName = defType("Option")
    val optType: Type.Leaf = Type.TyConst(optName)

    val pn = testPackage

    /** struct Pure(pure: forall a. a -> f[a])
      */
    val defined = Map(
      (
        (pn, Constructor("Pure")),
        (
          List((Type.Var.Bound("f"), Kind(Kind.Type.in).in)),
          Nil,
          List(
            Type.forAll(
              NonEmptyList.of((Type.Var.Bound("a"), Kind.Type)),
              Type.Fun(tv("a"), Type.TyApply(tv("f"), tv("a")))
            )
          ),
          pureName
        )
      ),
      (
        (pn, Constructor("Some")),
        (List((Type.Var.Bound("a"), Kind.Type.co)), Nil, List(tv("a")), optName)
      ),
      (
        (pn, Constructor("None")),
        (List((Type.Var.Bound("a"), Kind.Type.co)), Nil, Nil, optName)
      )
    )

    val constructors = Map(
      (
        Identifier.literal("Pure"),
        Type.forAll(
          NonEmptyList.of(b1("f")),
          Type.Fun(
            Type.forAll(
              NonEmptyList.of(b("a")),
              Type.Fun(tv("a"), Type.TyApply(tv("f"), tv("a")))
            ),
            Type.TyApply(Type.TyConst(pureName), tv("f"))
          )
        )
      ),
      (
        Identifier.literal("Some"),
        Type.forAll(
          NonEmptyList.of(b("a")),
          Type.Fun(
            tv("a"),
            Type.TyApply(optType, tv("a"))
          )
        )
      ),
      (
        Identifier.literal("None"),
        Type.forAll(
          NonEmptyList.of(b("a")),
          Type.TyApply(optType, tv("a"))
        )
      )
    )

    def testWithTypes[A: HasRegion](term: Expr[A], ty: Type) =
      Infer
        .typeCheck(term)
        .runFully(
          withBools ++ asFullyQualified(constructors),
          defined ++ boolTypes,
          Type.builtInKinds.updated(optName, Kind(Kind.Type.co))
        ) match {
        case Left(err)  => assert(false, err)
        case Right(tpe) => assertEquals(tpe.getType, ty, term.toString)
      }

    testWithTypes(
      app(v("Pure"), v("Some")),
      Type.TyApply(Type.TyConst(pureName), optType)
    )
  }

  test("test inference of basic expressions") {
    parseProgram(
      """#
main = (x -> x)(1)
""",
      "Int"
    )

    parseProgram(
      """#
x = 1
y = x
main = y
""",
      "Int"
    )
  }

  test("test inference with partial def annotation") {
    parseProgram(
      """#

ident: forall a. a -> a =
  x -> x

main = ident(1)
""",
      "Int"
    )

    parseProgram(
      """#

def ident(x: a): x

main = ident(1)
""",
      "Int"
    )

    parseProgram(
      """#

def ident(x) -> a: x

main = ident(1)
""",
      "Int"
    )

    parseProgram(
      """#

enum MyBool: T, F
struct Pair(fst, snd)

def swap_maybe(x: a, y, swap) -> Pair[a, a]:
  match swap:
    case T: Pair(y, x)
    case F: Pair(x, y)

res = (
  Pair(r, _) = swap_maybe(1, 2, F)
  r
)

main = res
""",
      "Int"
    )

    parseProgram(
      """#

struct Pair(fst: a, snd: a)

def mkPair(y, x: a):
  Pair(x, y)

fst = (
  Pair(f, _) = mkPair(1, 2)
  f
)

main = fst
""",
      "Int"
    )
  }

  test("test inference with some defined types") {
    parseProgram(
      """#
struct Unit

main = Unit
""",
      "Unit"
    )

    parseProgram(
      """#
enum Option:
  None
  Some(a)

main = Some(1)
""",
      "Option[Int]"
    )

    parseProgram(
      """#
enum Option:
  None
  Some(a)

main = Some
""",
      "forall a. a -> Option[a]"
    )

    parseProgram(
      """#
id = x -> x
main = id
""",
      "forall a. a -> a"
    )

    parseProgram(
      """#
id = x -> x
main = id(1)
""",
      "Int"
    )

    parseProgram(
      """#
enum Option:
  None
  Some(a)

x = Some(1)
main = match x:
  case None: 0
  case Some(y): y
""",
      "Int"
    )

    parseProgram(
      """#
enum List:
  Empty
  NonEmpty(a: a, tail: b)

x = NonEmpty(1, Empty)
main = match x:
  case Empty: 0
  case NonEmpty(y, _): y
""",
      "Int"
    )

    parseProgram(
      """#
enum Opt:
  None, Some(a)

struct Monad(pure: forall a. a -> f[a], bind: forall a, b. (f[a], a -> f[b]) -> f[b])

def optBind(opt, bindFn):
  match opt:
    case None: None
    case Some(a): bindFn(a)

main = Monad(Some, optBind)
""",
      "Monad[Opt]"
    )

    parseProgram(
      """#
type Foo = Option[Int]

main: Foo = Some(1)
""",
      "Foo"
    )

    parseProgram(
      """#
type Result = Option[Int]

struct Box(item: Result)

def read(box: Box) -> Result:
  match box:
    case Box(item): item

main = read(Box(Some(1)))
""",
      "Result"
    )

    parseProgram(
      """#
struct Quux(first, second)

type Alias[a] = Quux[a, Int]

struct Monad(pure: forall a. a -> f[a], bind: forall a, b. (f[a], a -> f[b]) -> f[b])

def alias_bind(value, bind_fn):
  match value:
    case Quux(a, _): bind_fn(a)

main: Monad[Alias] = Monad((a) -> Quux(a, 0), alias_bind)
""",
      "Monad[Alias]"
    )

    parseProgram(
      """#
enum Either[a, b]:
  Left(left: a), Right(right: b)

type EitherFlip[b, a] = Either[a, b]

struct Monad(pure: forall a. a -> f[a], bind: forall a, b. (f[a], a -> f[b]) -> f[b])

def either_flip_bind(value, bind_fn):
  match value:
    case Left(a): bind_fn(a)
    case Right(b): Right(b)

main: forall b. Monad[EitherFlip[b]] = Monad(Left, either_flip_bind)
""",
      "forall b. Monad[EitherFlip[b]]"
    )

    checkEnvExpr(
      """#
type Contra[a] = a -> Int

main = 1
"""
    ) { (typeEnv, _) =>
      val alias =
        typeEnv
          .getTypeAlias(testPackage, TypeName(Identifier.Constructor("Contra")))
          .getOrElse(fail("expected Contra alias"))
      assertEquals(alias.kindOf, Kind(Kind.Arg(Variance.contra, Kind.Type)))
    }

    parseProgramIllTyped(
      """#
type Bad[a: +*] = a -> Int

main = 1
"""
    )

    parseProgram(
      """#
enum Opt:
  None, Some(a)

struct Monad(pure: forall a. a -> f[a], bind: forall a, b. (f[a], a -> f[b]) -> f[b])

def opt_bind(opt, bind_fn):
  match opt:
    case None: None
    case Some(a): bind_fn(a)

option_monad = Monad(Some, opt_bind)

# todo support syntax
#def use_bind[f: * -> *](m: Monad[f], a, b, c):
def use_bind(m, a, b, c):
  Monad { pure, bind } = m
  a1 = bind(a, pure)
  b1 = bind(b, pure)
  c1 = bind(c, pure)
  a1.bind(_ -> b1.bind(_ -> c1))

main = use_bind(option_monad, None, None, None)
""",
      "forall a. Opt[a]"
    )

    // TODO:
    // The challenge here is that the naive curried form of the
    // def will not see the forall until the final parameter
    // we need to bubble up the forall on the whole function.
    //
    // same as the above with a different order in use_bind
    parseProgram(
      """#
enum Opt:
  None, Some(a)

struct Monad(pure: forall a. a -> f[a], bind: forall a, b. (f[a], a -> f[b]) -> f[b])

def opt_bind(opt, bind_fn):
  match opt:
    case None: None
    case Some(a): bind_fn(a)

option_monad = Monad(Some, opt_bind)

# TODO support
#def use_bind[f: * -> *](a, b, c, m: Monad[f]):
def use_bind(a, b, c, m):
  Monad { pure, bind } = m
  a1 = bind(a, pure)
  b1 = bind(b, pure)
  c1 = bind(c, pure)
  a1.bind(_ -> b1.bind(_ -> c1))

main = use_bind(None, None, None, option_monad)
""",
      "forall a. Opt[a]"
    )
  }

  test("test zero arg defs") {
    parseProgram(
      """#

struct Foo

fst: Foo = Foo

main = fst
""",
      "Foo"
    )

    parseProgram(
      """#

enum Foo:
  Bar, Baz(a)

fst: Foo[a] = Bar

main = fst
""",
      "forall a. Foo[a]"
    )
  }

  test("substition works correctly") {

    parseProgram(
      """#
(id: forall a. a -> a) = x -> x

struct Foo

def apply(fn, arg: Foo): fn(arg)

main = apply(id, Foo)
""",
      "Foo"
    )

    parseProgram(
      """#
(id: forall a. a -> a) = x -> x

struct Foo

(idFoo: Foo -> Foo) = id

def apply(fn, arg: Foo): fn(arg)

main = apply(id, Foo)
""",
      "Foo"
    )

    parseProgram(
      """#

struct FnWrapper(fn: a -> a)

(id: forall a. FnWrapper[a]) = FnWrapper(x -> x)

struct Foo

(idFoo: FnWrapper[Foo]) = id

def apply(fn, arg: Foo):
  FnWrapper(f) = fn
  f(arg)

main = apply(id, Foo)
""",
      "Foo"
    )

    parseProgram(
      """#
struct Foo
(id: forall a. a -> Foo) = _ -> Foo

(idFoo: Foo -> Foo) = id

(id2: Foo -> Foo) = x -> x
(idGen2: (forall a. a) -> Foo) = id2

main = Foo
""",
      "Foo"
    )

    parseProgramIllTyped("""#

struct Foo
(idFooRet: forall a. a -> Foo) = _ -> Foo

(id: forall a. a -> a) = idFooRet

main = Foo
""")

    parseProgram(
      """#
enum Foo: Bar, Baz

(bar1: forall a. (Foo -> a) -> a) = fn -> fn(Bar)
(baz1: forall a. (Foo -> a) -> a) = fn -> fn(Baz)
(bar2: forall a. (a -> Foo) -> Foo) = _ -> Bar
(baz2: forall a. (a -> Foo) -> Foo) = _ -> Baz
(bar3: ((forall a. a) -> Foo) -> Foo) = _ -> Bar
(baz3: ((forall a. a) -> Foo) -> Foo) = _ -> Baz

(bar41: (Foo -> Foo) -> Foo) = bar1
(bar42: (Foo -> Foo) -> Foo) = bar2
(baz41: (Foo -> Foo) -> Foo) = baz1
(baz42: (Foo -> Foo) -> Foo) = baz2
# since (a -> b) -> b is covariant in a, we can substitute bar3 and baz3
(baz43: (Foo -> Foo) -> Foo) = baz3
(baz43: (Foo -> Foo) -> Foo) = baz3

(producer: Foo -> (forall a. (Foo -> a) -> a)) = _ -> bar1
# in the covariant position, we can substitute
(producer1: Foo -> ((Foo -> Foo) -> Foo)) = producer

main = Bar
""",
      "Foo"
    )
    parseProgram(
      """#
enum Foo: Bar, Baz

struct Cont[b: +*, a](cont: (b -> a) -> a)

(bar1: forall a. Cont[Foo, a]) = Cont(fn -> fn(Bar))
(baz1: forall a. Cont[Foo, a]) = Cont(fn -> fn(Baz))
(bar2: forall a. Cont[a, Foo]) = Cont(_ -> Bar)
(baz2: forall a. Cont[a, Foo]) = Cont(_ -> Baz)
(bar3: Cont[forall a. a, Foo]) = Cont(_ -> Bar)
(baz3: Cont[forall a. a, Foo]) = Cont(_ -> Baz)

(bar41: Cont[Foo, Foo]) = bar1
(bar42: Cont[Foo, Foo]) = bar2
(baz41: Cont[Foo, Foo]) = baz1
(baz42: Cont[Foo, Foo]) = baz2
# Cont is covariant in a, this should be allowed
(baz43: Cont[Foo, Foo]) = baz3
(baz43: Cont[Foo, Foo]) = baz3

(producer: Foo -> (forall a. Cont[Foo, a])) = _ -> bar1
# in the covariant position, we can substitute
(producer1: Foo -> Cont[Foo, Foo]) = producer

main = Bar
""",
      "Foo"
    )

    parseProgramIllTyped("""#
enum Foo: Bar, Baz

struct Cont(cont: (b -> a) -> a)

(consumer: (forall a. Cont[Foo, a]) -> Foo) = x -> Bar
# in the contravariant position, we cannot substitute
(consumer1: Cont[Foo, Foo] -> Foo) = consumer

main = Bar
""")

    parseProgram(
      """#
struct Foo
enum Opt: Nope, Yep(a)

(producer: Foo -> forall a. Opt[a]) = _ -> Nope
# in the covariant position, we can substitute
(producer1: Foo -> Opt[Foo]) = producer
(consumer: Opt[Foo]-> Foo) = _ -> Foo
# in the contravariant position, we can generalize
(consumer1: (forall a. Opt[a]) -> Foo) = consumer

main = Foo
""",
      "Foo"
    )

    parseProgramIllTyped("""#
struct Foo
enum Opt: Nope, Yep(a)

(consumer: (forall a. Opt[a]) -> Foo) = x -> Foo
# in the contravariant position, we cannot substitute
(consumer1: Opt[Foo] -> Foo) = consumer

main = Foo
""")
    parseProgramIllTyped("""#
struct Foo
enum Opt: Nope, Yep(a)

(producer: Foo -> Opt[Foo]) = x -> Nope
# the variance forbid generalizing in this direction
(producer1: Foo -> forall a. Opt[a]) = producer

main = Foo
""")

    parseProgram(
      """#
struct Foo
enum Opt: Nope, Yep(a)

struct FnWrapper(fn: a -> b)

(producer: FnWrapper[Foo, forall a. Opt[a]]) = FnWrapper(_ -> Nope)
# in the covariant position, we can substitute
(producer1: FnWrapper[Foo, Opt[Foo]]) = producer
(consumer: FnWrapper[Opt[Foo], Foo]) = FnWrapper(_ -> Foo)
# in the contravariant position, we can generalize
(consumer1: FnWrapper[forall a. Opt[a], Foo]) = consumer

main = Foo
""",
      "Foo"
    )

    parseProgramIllTyped("""#
struct Foo
enum Opt: Nope, Yep(a)

struct FnWrapper(fn: a -> b)

(consumer: FnWrapper[forall a. Opt[a], Foo]) = FnWrapper(x -> Foo)
# in the contravariant position, we cannot substitute
(consumer1: FnWrapper[Opt[Foo], Foo]) = consumer

main = Foo
""")
    parseProgramIllTyped("""#
struct Foo
enum Opt: Nope, Yep(a)

struct FnWrapper(fn: a -> b)

(producer: FnWrapper[Foo, Opt[Foo]]) = FnWrapper(x -> Nope)
# in the covariant position, we can't generalize
(producer1: FnWrapper[Foo, forall a. Opt[a]]) = producer

main = Foo
""")

  }

  test("def with type annotation and use the types inside") {
    parseProgram(
      """#

struct Pair(fst, snd)

def fst(p: Pair[a, b]) -> a:
  Pair(f, _) = p
  f

main = fst(Pair(1, "1"))
""",
      "Int"
    )
  }

  test("test that we see some ill typed programs") {
    parseProgramIllTyped("""#

def foo(i: Int): i

main = foo("Not an Int")
""")
  }

  test("using a literal the wrong type is ill-typed") {

    parseProgramIllTyped("""#

x = "foo"

main = match x:
  case 1: "can't really be an int"
  case y: y
""")

    parseProgramIllTyped("""#

x = 1

main = match x:
  case "1": "can't really be a string"
  case y: y
""")
  }

  test("badly shaped top-level match fails to compile") {
    parseProgramIllTyped("""#

struct Foo(x)
x = 1

Foo(_) = x
main = 1
""")

    parseProgramIllTyped("""#

enum LR: L(a), R(b)

# this isn't legit: it is a non-total match
L(_) = L(1)
main = 1
""")
  }

  test("structural recursion can be typed") {
    parseProgram(
      """#

enum Nat: Zero, Succ(prev: Nat)

def len(l):
  loop l:
    case Zero: 0
    case Succ(p): len(p)

main = len(Succ(Succ(Zero)))
""",
      "Int"
    )

    parseProgram(
      """#

enum Nat: Zero, Succ(prev: Nat)

def len(l):
  def len0(l):
    loop l:
      case Zero: 0
      case Succ(p): len0(p)
  len0(l)

main = len(Succ(Succ(Zero)))
""",
      "Int"
    )
  }

  test("nested def example") {

    parseProgram(
      """#
struct Pair(first, second)

def bar(x):
  def baz(y):
    Pair(x, y)

  baz(10)

main = bar(5)
""",
      "Pair[Int, Int]"
    )
  }

  test("test checkRho on annotated lambda") {

    parseProgram(
      """#
struct Foo
struct Bar

(fn: forall a. a -> Bar) = _ -> Bar
#(fn: Bar -> Bar) = x -> Bar

#dontCall = (fn: forall a. a -> Bar) -> Foo
#dontCall = (fn: Bar -> Bar) -> Foo
dontCall = (_: (forall a. a) -> Bar) -> Foo

(main: Foo) = dontCall(fn)
""",
      "Foo"
    )
  }

  test("polymorphic result from application") {
    parseProgram(
      """#
enum Opt:
  None, Some(a)

def make_none(_):
  None

main: forall a. Opt[a] = make_none(1)
""",
      "forall a. Opt[a]"
    )
  }

  test("application can be checked against existential result annotations") {
    parseProgram(
      """#
struct Arg
struct Box[a](item: a)

external def choose[a](n: Arg) -> Box[a]

main: exists a. Box[a] = choose(Arg)
""",
      "exists a. Box[a]"
    )

    parseProgram(
      """#
struct Arg
struct Tup(a, b)

external def pairWithArg[a](n: Arg) -> Tup[Arg, a]

main: exists b. Tup[b, Arg] = pairWithArg(Arg)
""",
      "exists b. Tup[b, Arg]"
    )
  }

  test("an application does not choose an argument's existential") {
    // x hides the type of its first field, so it might not be Out
    parseProgramIllTyped("""#
struct Out
struct Pair(a, b)

def consume[a](p: Pair[Out, a]) -> Out:
  Pair(out, _) = p
  out

x: exists e. Pair[e, Out] = Pair(Out, Out)
main = consume(x)
""")

    parseProgramIllTyped("""#
def use_int(i: Int, _: b) -> Int: i
x: exists a. a = "s"
main = use_int(x, 1)
""")

    // accepting this would give coerce: forall a, b. a -> b
    parseProgramIllTyped("""#
def fst2(y: b, _: c) -> b: y
def coerce_with(g: forall c. (b, c) -> b, v: a) -> b:
  x: exists z. z = v
  g(x, 1)
def coerce(v: a) -> b: coerce_with(fst2, v)
""")
  }

  test("an application accepts args whose existentials it leaves hidden") {
    parseProgram(
      """#
def use_int(i: Int, _: b) -> Int: i
main = use_int(1, 1)
""",
      "Int"
    )

    parseProgram(
      """#
def use_int(i: Int, _: b) -> Int: i
x: exists a. a = "s"
main = use_int(1, x)
""",
      "Int"
    )

    parseProgram(
      """#
struct Out
struct Pair(a, b)

def consume[a](p: Pair[Out, a]) -> Out:
  Pair(out, _) = p
  out

x: exists e. Pair[Out, e] = Pair(Out, Out)
main = consume(x)
""",
      "Out"
    )

    parseProgram(
      """#
def fst2(y: b, _: c) -> b: y
def keep(g: forall c. (b, c) -> b, v: b) -> b:
  x: exists z. z = v
  g(v, x)
main = keep(fst2, 1)
""",
      "Int"
    )
  }

  test("an application checks the kinds of the type parameters it solves") {
    // List is covariant, so it can't be the phantom f
    parseProgramIllTyped("""#
def ph[f: 👻* -> *](x: f[String]) -> f[Int]: x
xs = ["s"]
main = ph(xs)
""")

    // Con[b] is contravariant, so it can't be the covariant f; accepting this
    // would give coerce: forall a, b. a -> b
    parseProgramIllTyped("""#
struct Con[r, a](f: a -> r)
def widen[f: +* -> *, b](x: f[b]) -> f[exists z. z]: x
def coerce(v: a) -> b:
  c: Con[b, b] = Con(y -> y)
  Con(g) = widen(c)
  g(v)
""")

    parseProgram(
      """#
struct Ph[a]
def ph[f: 👻* -> *](x: f[String]) -> f[Int]: x
p: Ph[String] = Ph
main = ph(p)
""",
      "Ph[Int]"
    )

    parseProgram(
      """#
def widen[f: +* -> *, b](x: f[b]) -> f[exists z. z]: x
main = widen(["s"])
""",
      "List[exists z. z]"
    )
  }

  test(
    "a pattern annotation's binders don't capture the scrutinee's variables"
  ) {
    // the annotation's `a` is its own forall binder, not f's `a` solved
    // to String
    parseProgramIllTyped("""#
struct Box[a](v: a)
def f(x: a) -> Box[exists b. (a, b)]: Box((x, 1))
main = match f:
  case (g: forall a. String -> Box[exists b. (a, b)]):
    match g("s"):
      case Box((n, _)): n
""")

    // accepting this would give coerce: forall c, d. c -> d
    parseProgramIllTyped("""#
struct Box[a](v: a)
def f(x: a) -> Box[exists b. (a, b)]: Box((x, 1))
def coerce(v: c) -> d:
  match f:
    case (g: forall a. c -> Box[exists b. (a, b)]):
      Box((n, _)) = g(v)
      n
""")

    // the same with the binders renamed was already rejected
    parseProgramIllTyped("""#
struct Box[a](v: a)
def f(x: a) -> Box[exists b. (a, b)]: Box((x, 1))
main = match f:
  case (g: forall q. String -> Box[exists r. (q, r)]):
    match g("s"):
      case Box((n, _)): n
""")

    parseProgram(
      """#
struct Box[a](v: a)
def f(x: a) -> Box[exists b. (a, b)]: Box((x, 1))
main = match f:
  case (g: forall a. a -> Box[exists b. (a, b)]):
    match g(1):
      case Box((n, _)): n
""",
      "Int"
    )

    parseProgram(
      """#
struct Box[a](v: a)
def f(x: a) -> Box[exists b. (a, b)]: Box((x, 1))
main = match f:
  case (g: forall q. q -> Box[exists r. (q, r)]):
    match g(1):
      case Box((n, _)): n
""",
      "Int"
    )

    parseProgram(
      """#
struct Box[a](v: a)
def f(x: a) -> Box[exists b. (a, b)]: Box((x, 1))
main = match f:
  case (g: Int -> Box[exists b. (Int, b)]):
    match g(1):
      case Box((n, _)): n
""",
      "Int"
    )
  }

  test("an inner forall in an annotation shadows its outer existential") {
    // `forall x. Box[x]` is a Box that has every type, not Box[String]
    parseProgramIllTyped("""#
struct Box[a](v: a)
p = Box(Box("s"))
main = match p:
  case (Box(Box(n)): exists x. Box[forall x. Box[x]]): n
""")

    // accepting this would give coerce: forall a, b. a -> b
    parseProgramIllTyped("""#
struct Box[a](v: a)
def idf(a): a
def coerce(v: a) -> b:
  bb = Box(Box(v))
  Box(inner) = (idf(bb): exists x. Box[forall x. Box[x]])
  Box(w) = inner
  w
""")

    parseProgram(
      """#
struct Box[a](v: a)
p = Box(Box("s"))
main = match p:
  case (Box(Box(_)): exists x. Box[Box[x]]): 1
""",
      "Int"
    )
  }

  test("a solution can't carry a nested forall binder out of its scope") {
    // f's `b` would match the first `forall r`, then be read as the second
    parseProgramIllTyped("""#
struct Box[a](v: a)
def f(k: Box[b] -> Int) -> ((exists q. (b, q)) -> Int):
  p -> match p:
    case (y, _): k(Box(y))
main = match f:
  case (ff: ((forall r. Box[r]) -> Int) -> (forall r. (exists q. (r, q)) -> Int)): ff
""")

    parseProgramIllTyped("""#
struct Box[a](v: a)
def f(k: Box[b] -> Int) -> (b -> Int): y -> k(Box(y))
main = match f:
  case (ff: ((forall r. Box[r]) -> Int) -> (forall r. r -> Int)): ff
""")

    // matching b to the nested `forall r` would leave r unbound in the
    // solution: the general path checks this instead
    parseProgram(
      """#
def snd_of(p: (List[b], Int)) -> Int:
  (_, i) = p
  i
def go(x: (forall r. List[List[r]], Int)) -> Int: snd_of(x)
main = go(([], 1))
""",
      "Int"
    )
  }

  test(
    "an application doesn't match a nested forall of the parameter by name"
  ) {
    // p needs a function that takes a polymorphic value, but g takes the
    // value at each type, and only gets a String
    parseProgramIllTyped("""#
def g(h: forall a. (exists b. (a, b)) -> Int) -> Int: h(("s", 1))
def f(p: ((forall a. exists b. (a, b)) -> Int) -> Int, _: z) -> Int: p(_ -> 1)
main = f(g, 1)
""")

    parseProgram(
      """#
def g(_: (forall a. exists b. (a, b)) -> Int) -> Int: 1
def f(p: ((forall a. exists b. (a, b)) -> Int) -> Int, _: z) -> Int: p(_ -> 1)
main = f(g, 1)
""",
      "Int"
    )
  }

  test(
    "applyViaInst falls back when existential argument witness remains abstract"
  ) {
    parseProgram(
      """#
struct Box[a](item: a)
enum Flag: T, F
struct Seed

external def getFlag(seed: Seed) -> Flag

def anyBox(f) -> exists e. Box[e]:
  match f:
    case T: (Box(1): exists e. Box[e])
    case F: (Box("x"): exists e. Box[e])

external def unbox[a](b: Box[a]) -> a

seed: Seed = Seed
x = anyBox(getFlag(seed))
main = unbox(x)
""",
      "exists a. a"
    )
  }

  // From the Quick Look paper on impredicativity examples.
  test("quick look paper examples") {
    val quickLookPrelude =
      """#
enum QList[a: +*]: QNil, QCons(head: a, tail: QList[a])

def id[a](x: a) -> a: x
def single[a](x: a) -> QList[a]: QCons(x, QNil)
external def head[a](xs: QList[a]) -> a
external def append[a](xs: QList[a], ys: QList[a]) -> QList[a]

ids: QList[forall a. a -> a] = QCons(id, QNil)
"""

    parseProgram(
      quickLookPrelude + "main = head(ids)\n",
      "forall a. a -> a"
    )

    parseProgram(
      quickLookPrelude + "main = single(id)\n",
      "forall a. QList[a -> a]"
    )

    parseProgram(
      quickLookPrelude + "main: QList[forall a. a -> a] = single(id)\n",
      "QList[forall a. a -> a]"
    )

    parseProgram(
      quickLookPrelude + "main: QList[forall a. a -> a] = QCons(id, ids)\n",
      "QList[forall a. a -> a]"
    )

    parseProgram(
      quickLookPrelude + "main: QList[forall a. a -> a] = append(QNil, ids)\n",
      "QList[forall a. a -> a]"
    )

    parseProgram(
      quickLookPrelude + "main: QList[forall a. a -> a] = QCons(id, QCons(id, ids))\n",
      "QList[forall a. a -> a]"
    )

    /*
    It would be nice for these to infer without type application, but applying types isn't so bad
    parseProgram(
      quickLookPrelude + "main = QCons(id, ids)\n",
      "QList[forall a. a -> a]"
    )

    parseProgram(
      quickLookPrelude + "main = append(QNil, ids)\n",
      "QList[forall a. a -> a]"
    )

    parseProgram(
      quickLookPrelude + "main = QCons(id, QCons(id, ids))\n",
      "QList[forall a. a -> a]"
    )
     */
  }

  test("apply with nested forall in argument type") {
    parseProgram(
      """#
struct Wrap(f)

(id: forall a. a -> a) = x -> x

(wrap_id: Wrap[forall a. a -> a]) = Wrap(id)

def unwrap_apply(w, x):
  Wrap(f) = w
  f(x)

main = unwrap_apply(wrap_id, 1)
""",
      "Int"
    )
  }

  test("wrap polymorphic function via higher-rank arg") {
    parseProgram(
      """#
struct Wrap(f)

(id: forall a. a -> a) = x -> x

(wrap: forall a. (a -> a) -> Wrap[a -> a]) = f -> Wrap(f)

main: Wrap[forall a. a -> a] = wrap(id)
""",
      "Wrap[forall a. a -> a]"
    )
  }

  test("argument checked against a nested forall result keeps a valid type") {
    // checking an argument against `Int -> Int -> forall b. b -> b` gives it
    // the weak-prenex type `forall b. Int -> Int -> b -> b`, which the
    // validator has to accept as the same parameter type
    parseProgram(
      """#
(id: forall a. a -> a) = x -> x
(k: Int -> (Int -> (forall b. b -> b))) = _ -> _ -> id

def ap3(h: Int -> (Int -> (forall b. b -> b))) -> String: h(1)(2)("x")

main = ap3(k)
""",
      "String"
    )

    parseProgram(
      """#
def ap2(_: Int -> (Int -> (forall b. b -> b))) -> Int: 1

main = ap2(_ -> _ -> x -> x)
""",
      "Int"
    )

    parseProgramIllTyped("""#
(k: Int -> (Int -> (Int -> Int))) = _ -> _ -> x -> x

def ap3(h: Int -> (Int -> (forall b. b -> b))) -> String: h(1)(2)("x")

main = ap3(k)
""")

    parseProgramIllTyped("""#
def ap2(_: Int -> (Int -> (forall b. b -> b))) -> Int: 1

main = ap2(_ -> _ -> _ -> 1)
""")
  }

  test("argument checked against an existential result keeps a valid type") {
    // checking `_ -> [1]` against `Int -> exists b. List[b]` solves b to Int,
    // so the lambda keeps `List[Int]` inside and an annotation hides the
    // witness as `exists b. Int -> List[b]`, the parameter's weak-prenex form
    parseProgram(
      """#
def ap(_: Int -> (exists b. List[b])) -> Int: 1

main = ap(_ -> [1])
""",
      "Int"
    )

    parseProgram(
      """#
def ap(_: Int -> (Int -> (exists b. List[b]))) -> Int: 1

main = ap(_ -> _ -> [1])
""",
      "Int"
    )

    parseProgram(
      """#
def ap(f: Int -> (exists b. (b, b -> Int))) -> Int:
  match f(1):
    case (x, g): g(x)

main = ap(_ -> (1, x -> add(x, 1)))
""",
      "Int"
    )

    parseProgramIllTyped("""#
def ap(_: Int -> (exists b. List[b])) -> Int: 1

main = ap(_ -> 1)
""")

    parseProgramIllTyped("""#
def ap(_: Int -> (Int -> (exists b. List[b]))) -> Int: 1

main = ap(_ -> [1])
""")

    parseProgramIllTyped("""#
def ap(_: Int -> (exists b. (b, b -> Int))) -> Int: 1

main = ap(_ -> (1, (_: String) -> 0))
""")
  }

  test("existential results validate with other kinds of witnesses") {
    // one existential solved, one left free
    parseProgram(
      """#
def ap(_: Int -> (exists a, b. (List[a], List[b]))) -> Int: 1

main = ap(_ -> ([], [1]))
""",
      "Int"
    )

    // the lambda's own type, Int -> Int, does not mention the existential
    parseProgram(
      """#
def ap(_: Int -> (exists b. b)) -> Int: 1

main = ap(_ -> 1)
""",
      "Int"
    )

    // the witness is the argument's universally quantified type
    parseProgram(
      """#
def ap(_: forall a. a -> (exists b. List[b])) -> Int: 1

main = ap(x -> [x])
""",
      "Int"
    )

    // the witness is a type parameter of the enclosing def
    parseProgram(
      """#
def ap[a](_: a, f: Int -> (exists b. (b, b -> a))) -> a:
  match f(1):
    case (y, g): g(y)

def use[a](x: a) -> a: ap(x, _ -> (x, y -> y))
""",
      "forall a. a -> a"
    )

    // the match repacks the pattern's existential, so the lambda has the
    // type `(exists a. Box[a]) -> exists b. b` without a witness
    parseProgram(
      """#
struct Box(a)

def ap(_: (exists a. Box[a]) -> (exists b. b)) -> Int: 1

main = ap(e -> match e:
  case Box(x): x)
""",
      "Int"
    )
  }

  test("ForAll as function arg") {
    parseProgram(
      """#
struct Wrap[bbbb](y1: bbbb)
struct Foo[cccc](y2: cccc)
struct Nil

def foo(cra_fn: Wrap[(forall ssss. ssss) -> Nil]):
  Wrap(_: ((forall x. x) -> Nil)) = cra_fn
  Nil
main = foo
""",
      "Wrap[(forall ssss. ssss) -> Nil] -> Nil"
    )

    parseProgram(
      """#
struct Wrap[bbbb](y1: bbbb)
struct Foo[cccc](y2: cccc)
struct Nil

def foo(cra_fn: Wrap[(forall ssss. Foo[ssss]) -> Nil]):
  match cra_fn:
    case (_: Wrap[(forall x. Foo[x]) -> Nil]): Nil
main = foo
""",
      "Wrap[(forall ssss. Foo[ssss]) -> Nil] -> Nil"
    )
  }

  test("use a type annotation inside a def") {
    parseProgram(
      """#
struct Foo
struct Bar
def ignore(_): Foo
def add(x):
  (y: Foo) = x
  _ = ignore(y)
  Bar
""",
      "Foo -> Bar"
    )

    parseProgram(
      """#
struct Foo
struct Bar(f: Foo)
def ignore(_): Foo
def add(x):
  ((y: Foo) as b) = x
  _ = ignore(y)
  Bar(b)
""",
      "Foo -> Bar"
    )
  }

  test("a lambda argument checked against a polytype is a type error") {
    // A lambda argument has a meta type, which checking it against a
    // skolemized annotation solves to a type with the skolems in it. The
    // escape check has to run after the check to see that.
    def assertOnlyTypeErrors(statements: String): Unit = {
      val stmts = Parser.unsafeParse(Statement.parser, statements)
      val errs =
        Package.inferBody(
          testPackage,
          predefResolvedImport :: Nil,
          stmts
        ) match {
          case Ior.Left(errs)    => errs.toList
          case Ior.Both(errs, _) => errs.toList
          case Ior.Right(_) => fail(s"expected a type error in: $statements")
        }
      val inferErrors = errs.flatMap {
        case te: PackageError.TypeErrorIn =>
          te.tpeErr match {
            case combined: Infer.Error.Combine => combined.flatten.toList
            case single: Infer.Error.Single    => single :: Nil
          }
        case other => fail(s"expected only inference errors, found: $other")
      }
      assert(inferErrors.nonEmpty, s"expected an inference error, found: $errs")
      inferErrors.foreach {
        case _: Infer.Error.TypeError => ()
        case other                    =>
          fail(s"expected only type errors, found: $other")
      }
    }

    assertOnlyTypeErrors("""#
main = x -> (x: forall a. a -> a)
""")
    // the skolem is under a type constructor
    assertOnlyTypeErrors("""#
main = x -> (x: forall a. List[a])
""")
    // the forall is in a function result, which skolemize also opens
    assertOnlyTypeErrors("""#
main = x -> (x: Int -> (forall a. a -> a))
""")
    // an annotated let checks its right hand side the same way
    assertOnlyTypeErrors("""#
def main(x):
  (y: forall a. a -> a) = x
  y(1)
""")
    // the skolem can escape through an outer lambda's argument too
    assertOnlyTypeErrors("""#
main = x -> _ -> (x: forall a. a -> a)
""")
  }

  test("a lambda argument checked against an existential is its witness") {
    // The existential meta is made in a scope inside the one x's meta is
    // made in, so unifying them solves the existential meta to x's meta, not
    // the other way around. x's type is then the hidden witness, and it
    // generalizes.
    parseProgram(
      """#
main = x -> (x: exists a. a)
""",
      "forall b. b -> (exists a. a)"
    )
    // x's meta is solved to List[c], and c has to be lowered out of the
    // existential's scope: it is solved to a meta from x's scope
    parseProgram(
      """#
main = x -> (x: exists a. List[a])
""",
      "forall b. List[b] -> (exists a. List[a])"
    )
    parseProgram(
      """#
def main(x) -> exists a. a: x
""",
      "forall b. b -> (exists a. a)"
    )
    // an annotated let checks its right hand side the same way
    parseProgram(
      """#
def main(x):
  (y: exists a. List[a]) = x
  y
""",
      "forall b. List[b] -> (exists a. List[a])"
    )
    // the second check sees x's meta solved by the first one, and only the
    // metas of x's scope are in its solution
    parseProgram(
      """#
def main(x):
  (y: exists a. List[a]) = x
  (z: exists b. List[b]) = x
  (y, z)
""",
      "forall c. List[c] -> (exists a, b. (List[a], List[b]))"
    )
    // the witness is x's type, which a later use can still solve
    parseProgram(
      """#
def main(x):
  (_: exists a. a) = x
  x.add(1)
""",
      "Int -> Int"
    )
    // a function argument checked against an existential parameter
    parseProgram(
      """#
def f(_: exists a. List[a]) -> Int: 1
def main(x): f(x)
""",
      "forall b. List[b] -> Int"
    )
    // [1] solves the existential meta to Int, and x's meta gets that
    // solution, in either order: x's meta can't refer to the existential
    // meta even once it is solved
    parseProgram(
      """#
main = x -> ((x, [1]): exists a. (List[a], List[a]))
""",
      "List[Int] -> (exists a. (List[a], List[a]))"
    )
    parseProgram(
      """#
main = x -> (([1], x): exists a. (List[a], List[a]))
""",
      "List[Int] -> (exists a. (List[a], List[a]))"
    )
    // the metas of f's type made inside the existential's scope are lowered
    // when f's meta is solved to a function type
    parseProgram(
      """#
def main(f): (f([]): exists a. a)
""",
      "forall b, c. (List[b] -> c) -> (exists a. a)"
    )
  }

  test("match branches under a lambda each pack their own witness") {
    // exists a. Int -> a is checked as Int -> exists a. a, the same type, so
    // each call, and so each branch, hides its own type: a branch returning
    // x doesn't constrain x's type.
    parseProgram(
      """#
main = x -> ((n -> x if eq_Int(n, 0) else 1): exists a. Int -> a)
""",
      "forall c. c -> (exists a. Int -> a)"
    )
    parseProgram(
      """#
main = x -> ((n -> 1 if eq_Int(n, 0) else x): exists a. Int -> a)
""",
      "forall c. c -> (exists a. Int -> a)"
    )
    parseProgram(
      """#
def main(x, y): ((n -> x if eq_Int(n, 0) else y): exists a. Int -> a)
""",
      "forall c, d. (c, d) -> (exists a. Int -> a)"
    )
    parseProgram(
      """#
main = x -> ((n -> [x] if eq_Int(n, 0) else x): exists a. Int -> a)
""",
      "forall c. c -> (exists a. Int -> a)"
    )
  }

  test("one hidden type for every call of a function needs agreeing branches") {
    // a is not covariant in (a, a -> Int), so exists a. Int -> (a, a -> Int)
    // hides one type for every call, and both branches have to give it.
    // A branch returning x makes it x's type, and the other branch agrees.
    parseProgram(
      """#
def inc(i: Int) -> Int: i.add(1)

main = x -> ((n -> (x, inc) if eq_Int(n, 0) else (1, inc)): exists a. Int -> (a, a -> Int))
""",
      "Int -> (exists a. Int -> (a, a -> Int))"
    )
    // branches that hide different types are rejected
    assertExistentialEscape("""#
def inc(i: Int) -> Int: i.add(1)
def len(_: String) -> Int: 0

main = (n -> (1, inc) if eq_Int(n, 0) else ("s", len)): exists a. Int -> (a, a -> Int)
""")
  }

  /** The inference errors of a program that fails to type, which must have no
    * other kind of error.
    */
  def inferErrorsIn(statements: String): List[Infer.Error.Single] = {
    val stmts = Parser.unsafeParse(Statement.parser, statements)
    val errs =
      Package.inferBody(testPackage, predefResolvedImport :: Nil, stmts) match {
        case Ior.Left(errs)    => errs.toList
        case Ior.Both(errs, _) => errs.toList
        case Ior.Right(_)      => fail(s"expected a type error in: $statements")
      }
    errs.flatMap {
      case te: PackageError.TypeErrorIn =>
        te.tpeErr match {
          case combined: Infer.Error.Combine => combined.flatten.toList
          case single: Infer.Error.Single    => single :: Nil
        }
      case other => fail(s"expected only inference errors, found: $other")
    }
  }

  /** Check that a program fails to type with an ExistentialEscape, and no other
    * kind of error.
    */
  def assertExistentialEscape(statements: String): Unit = {
    val inferErrors = inferErrorsIn(statements)
    assert(
      inferErrors.exists {
        case _: Infer.Error.ExistentialEscape => true
        case _                                => false
      },
      s"expected an ExistentialEscape, found: $inferErrors"
    )
  }

  /** Check that a program fails to type with a NotPolymorphicEnough, and no
    * other kind of error.
    */
  def assertNotPolymorphicEnough(statements: String): Unit = {
    val inferErrors = inferErrorsIn(statements)
    assert(
      inferErrors.exists {
        case _: Infer.Error.NotPolymorphicEnough => true
        case _                                   => false
      },
      s"expected a NotPolymorphicEnough, found: $inferErrors"
    )
  }

  test("a hidden type can't be shared by the calls of a function") {
    // Each of these was accepted, and a caller could unpack the result once,
    // then apply the function from one call to the value from another:
    //   def bad(f: exists a. Bool -> (a, a -> Int)) -> Int:
    //     match f:
    //       case g:
    //         (_, h) = g(True)
    //         (v, _) = g(False)
    //         h(v)
    // which fails at runtime with h adding 1 to "s".

    // the branches give different witnesses to one hidden type
    assertExistentialEscape("""#
mk = (b -> (1, x -> x.add(1)) if b else ("s", _ -> 0)): exists a. Bool -> (a, a -> Int)
""")
    // the same with each branch packing its own value
    assertExistentialEscape("""#
mk = (b -> ((1, x -> x.add(1)): exists e. (e, e -> Int)) if b else (("s", _ -> 0): exists e. (e, e -> Int))): exists a. Bool -> (a, a -> Int)
""")
    // the result of each call hides its own type, so no one type fits them
    assertExistentialEscape("""#
def hoist(f: Bool -> exists a. (a, a -> Int)) -> exists a. Bool -> (a, a -> Int): f
""")
    // the argument of each call hides its own type
    assertExistentialEscape("""#
main = (x -> x): exists e. (exists a. (a, a -> Int)) -> (e, e -> Int)
""")
    // unpacking the argument in the body names its hidden type there, so
    // each call packs the result again, here once for each projection
    parseProgram(
      """#
def fst(p: (a, b)) -> a:
  (x, _) = p
  x
def snd(p: (a, b)) -> b:
  (_, y) = p
  y
def f(x: exists a. (a, a -> Int)): (fst(x), snd(x))
""",
      "(exists a. (a, a -> Int)) -> (exists b, c. (b, c -> Int))"
    )
    // a constructor's own type parameter is hidden like an existential. Only
    // its match could pack it again, so without an annotation on the result
    // it can't leave the function
    assertExistentialEscape("""#
struct Tup(a, b)
enum FreeF[a]:
  Pure(a: a)
  Mapped[b](prev: FreeF[b], fn: b -> a)

enum Opt[a]: None, Some(a: a)

def branch(b: FreeF[a]):
  match b:
    case Mapped(prev, fn): Some(Tup(prev, fn))
    case _: None
""")
    // each call packs the list of its x again
    parseProgram(
      """#
def f(x: exists a. (a, a -> Int)): [x]
""",
      "(exists a. (a, a -> Int)) -> (exists b. List[(b, b -> Int)])"
    )
  }

  test("a hidden type can't be shared by the items of a List or struct") {
    // Each of these was accepted, and bad applied the function from one item
    // to the value from another, adding 1 to "s" at runtime.
    val prelude = """#
def inc(x: Int) -> Int: x.add(1)
def len(_: String) -> Int: 0

def bad(zs: exists a. List[(a, a -> Int)]) -> Int:
  match zs:
    case [(_, h), (v, _)]: h(v)
    case _: 0

xs: List[exists a. (a, a -> Int)] = [((1, inc): exists a. (a, a -> Int)), (("s", len): exists a. (a, a -> Int))]
"""
    // each item hides its own type, which is fine
    parseProgram(prelude, "List[exists a. (a, a -> Int)]")
    // but they aren't one hidden type for the whole list
    assertExistentialEscape(prelude + """
ys: exists a. List[(a, a -> Int)] = xs
""")
    assertExistentialEscape(prelude + """
def to_one(xs: List[exists a. (a, a -> Int)]) -> exists a. List[(a, a -> Int)]: xs
""")
    assertExistentialEscape(prelude + """
main = bad(xs)
""")
    // the results of mapping a function whose calls hide their own types
    assertExistentialEscape(prelude + """
def mk(i: Int) -> exists a. (a, a -> Int):
  (1, inc) if i.eq_Int(1) else ("s", len)
def go(f: Int -> exists a. (a, a -> Int)) -> Int: bad([1, 2].map_List(f))
""")
    // the items of a list literal are compared with one another
    parseProgramIllTyped(prelude + """
def mk(i: Int) -> exists a. (a, a -> Int):
  (1, inc) if i.eq_Int(1) else ("s", len)
ys = [mk(1), mk(2)]
main = bad(ys)
""")
    // the fields of a struct are like the items of a list
    assertExistentialEscape("""#
def inc(x: Int) -> Int: x.add(1)
def len(_: String) -> Int: 0

struct Two[a](x: a, y: a)

t: Two[exists a. (a, a -> Int)] = Two(((1, inc): exists a. (a, a -> Int)), (("s", len): exists a. (a, a -> Int)))
u: exists a. Two[(a, a -> Int)] = t
""")
  }

  test("an existential's witness can't depend on a forall under it") {
    // exists a. Option[forall b. (b -> a, a -> b)] chooses a once for every
    // b, so a can't be b. With a := b, bad turned "hello" into an Int.
    parseProgramIllTyped("""#
def inc(x: Int) -> Int: x.add(1)
def ident(i: b) -> b: i
p: forall b. (b -> b, b -> b) = (ident, ident)
y: exists a. Option[forall b. (b -> a, a -> b)] = Some(p)
def bad3(z: exists a. Option[forall b. (b -> a, a -> b)]) -> Int:
  match z:
    case Some(q):
      (to_a, _) = q
      (_, from_a) = q
      inc(from_a(to_a("hello")))
    case _: 0
main = bad3(y)
""")
    // Checking a Wrap's field against forall r. Iso[r, ?e] solved the
    // existential meta ?e of the annotation to the skolem for r, which the
    // escape check didn't look past. The let makes the field be checked
    // against ?e itself rather than against an ordinary meta.
    assertNotPolymorphicEnough("""#
struct Iso[r, b](to: r -> b, from: b -> r)
struct Wrap[b](p: forall r. Iso[r, b])
w: exists b. Wrap[b] = (
  f = y -> y
  Wrap(Iso(f, f)))
""")
    // the same through the exists on the right of a subsumption
    parseProgramIllTyped("""#
struct Box[a](v: a)
struct Iso[r, b](to: r -> b, from: b -> r)
bx: Box[forall r. Iso[r, r]] = Box(Iso(x -> x, x -> x))
mk: Int -> exists b. Box[forall r. Iso[r, b]] = _ -> bx
""")
  }

  /** Check that a program fails to type because a skolem escaped, into the
    * witness of an existential or out of its scope, and with no other kind of
    * error. Checking a term against the type gives NotPolymorphicEnough, and
    * comparing a type with it gives a SubsumptionCheckFailure, which the site
    * of the mismatch can wrap.
    */
  def assertSkolemEscapes(statements: String): Unit = {
    val inferErrors = inferErrorsIn(statements)
    assert(
      inferErrors.exists {
        case _: Infer.Error.NotPolymorphicEnough          => true
        case _: Infer.Error.SubsumptionCheckFailure       => true
        case Infer.Error.ContextualTypeError(_, _, cause) =>
          cause match {
            case _: Infer.Error.SubsumptionCheckFailure => true
            case _                                      => false
          }
        case _ => false
      },
      s"expected a skolem to escape, found: $inferErrors"
    )
  }

  // Option and Unit are local, so the types the tests expect can name them
  val existsRootPrelude = """#
enum Option:
  None
  Some(a)
struct Unit
"""

  test("a lambda can rebase a covariant witness hidden by each call") {
    // Hoisting the result's exists exposes the forall in its covariant
    // Option argument. The two spellings keep it beneath the shared exists.
    checkEnvExpr(
      existsRootPrelude + """
h: Unit -> exists a. (Unit -> Option[forall b. b -> a]) = _ -> (_ -> Some(_ -> 1))
"""
    ) { (env, lets) =>
      val term = lets.last._3
      assert(
        TypedExpr.existsIn(term) {
          case TypedExpr.Annotation(
                lam @ TypedExpr.AnnotatedLambda(_, _, _),
                target: Type.Exists,
                TypedExpr.SubtypeEvidence
                  .Proved(proof @ SubtypeProof.Derivation.Rebase(_, _))
              ) =>
            proof.validate(env, lam.getType, target, Map.empty).isRight
          case _ => false
        },
        term.reprString
      )
    }
  }

  test("a lambda checked against an existential packs a contravariant witness") {
    // Addition fixes the contravariant witness to Int. The forall over
    // the other argument stays inside the existential pack.
    checkEnvExpr(
      existsRootPrelude + """
h: Unit -> exists a. (Unit -> Option[forall b. (a, b) -> Int]) = _ -> (_ -> Some((n, _) -> n.add(1)))
"""
    ) { (env, lets) =>
      val term = lets.last._3
      assert(
        TypedExpr.existsIn(term) {
          case TypedExpr.Annotation(
                inner,
                target @ Type.Exists(_, Type.Fun(_, _)),
                TypedExpr.SubtypeEvidence
                  .Proved(proof @ SubtypeProof.Derivation.ExistsRight(ws, _))
              ) =>
            ws.toList == List(Type.IntType) &&
            proof.validate(env, inner.getType, target, Map.empty).isRight
          case _ => false
        },
        term.reprString
      )
    }
  }

  test("a term checked against an existential chooses its witness") {
    // Weak prenex form stops at an existential, so a lambda body can be
    // checked against one that has a forall under it. An application there
    // checked its arguments before a witness was chosen, and a lambda
    // unpacked the existential instead of choosing one.
    parseProgram(
      existsRootPrelude + """
f: Unit -> exists a. Option[forall b. b -> a] = _ -> Some(_ -> 1)
""",
      "Unit -> exists a. Option[forall b. b -> a]"
    )
    parseProgram(
      existsRootPrelude + """
g: exists a. Option[forall b. b -> a] = Some(_ -> 1)
""",
      "exists a. Option[forall b. b -> a]"
    )
    // a polymorphic argument, which applyViaInst instantiates
    parseProgram(
      existsRootPrelude + """
k: forall b. b -> Int = _ -> 1
f: Unit -> exists a. Option[forall b. b -> a] = _ -> Some(k)
""",
      "Unit -> exists a. Option[forall b. b -> a]"
    )
    parseProgram(
      existsRootPrelude + """
f: Unit -> exists a. Option[forall b. b -> a] = _ -> Some((_ -> 1): forall b. b -> Int)
""",
      "Unit -> exists a. Option[forall b. b -> a]"
    )
    parseProgram(
      existsRootPrelude + """
k: forall b. b -> Int = _ -> 1
g = (Some(k): exists a. Option[forall b. b -> a])
""",
      "exists a. Option[forall b. b -> a]"
    )
    // the annotation is read as Unit -> forall b. exists a. b -> a (#2567)
    parseProgram(
      existsRootPrelude + """
f: Unit -> exists a. (forall b. b -> a) = _ -> (_ -> 1)
""",
      "Unit -> exists a. (forall b. b -> a)"
    )
    // a lambda checked against an existential, which moves into its result
    parseProgram(
      existsRootPrelude + """
h: Unit -> exists a. (Unit -> Option[forall b. b -> a]) = _ -> (_ -> Some(_ -> 1))
""",
      "Unit -> exists a. (Unit -> Option[forall b. b -> a])"
    )
    // and one that doesn't, whose witness is left for any type
    parseProgram(
      existsRootPrelude + """
f: Unit -> exists a. (a -> a) = _ -> (x -> x)
""",
      "Unit -> exists a. (a -> a)"
    )
    // a value whose type has a forall at its root
    parseProgram(
      existsRootPrelude + """
x: forall b. Option[b -> Int] = Some(_ -> 1)
f: Unit -> exists a. Option[forall b. b -> a] = _ -> x
""",
      "Unit -> exists a. Option[forall b. b -> a]"
    )
    parseProgram(
      existsRootPrelude + """
x: forall b. Option[b -> Int] = Some(_ -> 1)
g: exists a. Option[forall b. b -> a] = x
""",
      "exists a. Option[forall b. b -> a]"
    )
    // through an alias, a list, and an annotation on the body
    parseProgram(
      existsRootPrelude + """
type E = exists a. Option[forall b. b -> a]
f: Unit -> E = _ -> Some(_ -> 1)
""",
      "Unit -> E"
    )
    parseProgram(
      existsRootPrelude + """
f: Unit -> exists a. List[forall b. b -> a] = _ -> [_ -> 1, _ -> 2]
""",
      "Unit -> exists a. List[forall b. b -> a]"
    )
    parseProgram(
      existsRootPrelude + """
f: Unit -> exists a. Option[forall b. b -> a] = _ -> (Some(_ -> 1): exists a. Option[forall b. b -> a])
""",
      "Unit -> exists a. Option[forall b. b -> a]"
    )
    // each branch of a match chooses its own witness
    parseProgram(
      existsRootPrelude + """
f: Int -> exists a. Option[forall b. b -> a] = x -> match x:
  case 0: Some(_ -> 1)
  case _: Some(_ -> "s")
""",
      "Int -> exists a. Option[forall b. b -> a]"
    )
    // opening a leaves P[?a], an alias of an existential, which is opened
    // in turn
    parseProgram(
      existsRootPrelude + """
type P[a] = exists c. Option[(a, c)]
f: Unit -> exists a. P[a] = _ -> Some((1, "s"))
""",
      "Unit -> exists a. P[a]"
    )
    // the inner lambda's calls share a's witness, which can be a type
    // unpacked once, outside them
    parseProgram(
      existsRootPrelude + """
def inc(x: Int) -> Int: x.add(1)
def mk(_: Int) -> exists c. (c, c -> Int): (1, inc)
h: Unit -> exists a. (Int -> (a, a -> Int)) = _ -> (
  (v, g) = mk(0)
  _ -> (v, g))
""",
      "Unit -> exists a. (Int -> (a, a -> Int))"
    )
  }

  // idpair's two functions have one type for each c
  val idpairPrelude = existsRootPrelude + """
idpair: forall c. (c -> c, c -> c) = (x -> x, x -> x)
op: Option[forall c. (c -> c, c -> c)] = Some(idpair)
"""

  test("a witness chosen in check mode can't depend on a forall under it") {
    // a's one witness would be b, so bad would turn "hello" into an Int
    assertSkolemEscapes(idpairPrelude + """
def inc(x: Int) -> Int: x.add(1)
f: Unit -> exists a. Option[forall b. (b -> a, a -> b)] = _ -> op
def bad(z: exists a. Option[forall b. (b -> a, a -> b)]) -> Int:
  match z:
    case Some(q):
      (to_a, _) = q
      (_, from_a) = q
      inc(from_a(to_a("hello")))
    case None: 0
main = bad(f(Unit))
""")
    // an application, in a lambda body and not
    assertSkolemEscapes(idpairPrelude + """
f: Unit -> exists a. Option[forall b. (b -> a, a -> b)] = _ -> Some(idpair)
""")
    assertSkolemEscapes(idpairPrelude + """
g: exists a. Option[forall b. (b -> a, a -> b)] = Some(idpair)
""")
    assertSkolemEscapes(idpairPrelude + """
g = (Some(idpair): exists a. Option[forall b. (b -> a, a -> b)])
""")
    // a List
    assertSkolemEscapes(idpairPrelude + """
ol: List[forall c. (c -> c, c -> c)] = [idpair]
f: Unit -> exists a. List[forall b. (b -> a, a -> b)] = _ -> ol
""")
    assertSkolemEscapes(idpairPrelude + """
f: Unit -> exists a. List[forall b. (b -> a, a -> b)] = _ -> [idpair]
""")
    // the annotation on the body
    assertSkolemEscapes(idpairPrelude + """
f = _ -> (op: exists a. Option[forall b. (b -> a, a -> b)])
""")
    assertSkolemEscapes(idpairPrelude + """
f: Unit -> exists a. Option[forall b. (b -> a, a -> b)] = _ -> (op: exists a. Option[forall b. (b -> a, a -> b)])
""")
    assertSkolemEscapes(idpairPrelude + """
f: Unit -> exists a. Option[forall b. (b -> a, a -> b)] = _ -> (Some(idpair): exists a. Option[forall b. (b -> a, a -> b)])
""")
    // a function that returns op
    assertSkolemEscapes(idpairPrelude + """
def konst(x: t) -> (Int -> t): _ -> x
f = (konst(op): Int -> exists a. Option[forall b. (b -> a, a -> b)])
""")
    // a value whose type has a forall at its root
    assertSkolemEscapes(idpairPrelude + """
x: forall c. Option[(c -> c, c -> c)] = Some((y -> y, y -> y))
f: Unit -> exists a. Option[forall b. (b -> a, a -> b)] = _ -> x
""")
    assertSkolemEscapes(idpairPrelude + """
x: forall c. Option[(c -> c, c -> c)] = Some((y -> y, y -> y))
g: exists a. Option[forall b. (b -> a, a -> b)] = x
""")
    // through an alias, a nested lambda, and a match branch
    assertSkolemEscapes(idpairPrelude + """
type E = exists a. Option[forall b. (b -> a, a -> b)]
f: Unit -> E = _ -> Some(idpair)
""")
    assertSkolemEscapes(idpairPrelude + """
h: Unit -> exists a. (Unit -> Option[forall b. (b -> a, a -> b)]) = _ -> (_ -> Some(idpair))
""")
    assertSkolemEscapes(idpairPrelude + """
f: Int -> exists a. Option[forall b. (b -> a, a -> b)] = x -> match x:
  case 0: Some(idpair)
  case _: op
""")
    // the inner lambda's calls share a's witness, so it can't be the hidden
    // type of a value each call unpacks: a caller could apply one call's
    // function to another call's value
    assertExistentialEscape(existsRootPrelude + """
def inc(x: Int) -> Int: x.add(1)
def len(_: String) -> Int: 0
def mk(i: Int) -> exists c. (c, c -> Int):
  (1, inc) if i.eq_Int(0) else ("s", len)
h: Unit -> exists a. (Int -> (a, a -> Int)) = _ -> (i -> mk(i))
""")
  }

  // hidden's witness for b is Box[r], so each r has its own hidden type
  val isoPrelude = """#
struct Box[a](v: a)
struct Iso[r, b](to: r -> b, from: b -> r)
def get(b: Box[a]) -> a:
  match b:
    case Box(v): v
hidden: forall r. exists b. Iso[r, b] = Iso(Box, get)
"""
  // use2 needs one b for every r, so it can go from any c to any d
  val use2Prelude = isoPrelude + """
def use2(p: forall r. Iso[r, b], v: c) -> d:
  Iso(m, _) = (p: Iso[c, b])
  Iso(_, g) = (p: Iso[d, b])
  g(m(v))
"""

  test("a hidden type under a forall is one per instantiation") {
    // Each of these was accepted as coerce: forall c, d. c -> d, and
    // coerce("s").add(1) failed at runtime with "expected integer". Checking
    // hidden against forall r. Iso[r, ?b] unpacks hidden at the skolem for
    // r, and ?b can't be that hidden type, which depends on the skolem.
    assertNotPolymorphicEnough(use2Prelude + """
def coerce(v: c) -> d: use2(hidden, v)
""")
    // the same without a function around it
    assertNotPolymorphicEnough(use2Prelude + """
main = use2(hidden, "s").add(1)
""")
    // with the type parameters given, or none of the types
    assertNotPolymorphicEnough(use2Prelude + """
def coerce[c, d](v: c) -> d: use2(hidden, v)
""")
    assertNotPolymorphicEnough(use2Prelude + """
def coerce(v): use2(hidden, v)
""")
    // through a local name for hidden
    assertNotPolymorphicEnough(use2Prelude + """
def coerce(v: c) -> d:
  h = hidden
  use2(h, v)
""")
    // the annotation exists b. forall r. ... is read as
    // forall r. exists b. ..., which this value's witness r has
    assertNotPolymorphicEnough(use2Prelude + """
hidden2: exists b. forall r. Iso[r, b] = Iso(x -> x, x -> x)
main = use2(hidden2, "s").add(1)
""")
    // with the type of hidden spelled with an alias
    assertNotPolymorphicEnough(use2Prelude + """
type Hidden[r] = exists b. Iso[r, b]
hiddenA: forall r. Hidden[r] = Iso(Box, get)
main = use2(hiddenA, "s").add(1)
""")
    assertNotPolymorphicEnough(use2Prelude + """
type HiddenAll = forall r. exists b. Iso[r, b]
hiddenA: HiddenAll = Iso(Box, get)
main = use2(hiddenA, "s").add(1)
""")
    // into a struct field that needs one b for every r
    assertNotPolymorphicEnough(isoPrelude + """
struct Wrap[b](p: forall r. Iso[r, b])
w: exists b. Wrap[b] = Wrap(hidden)
""")
    // the same with the field checked against the existential meta itself
    assertNotPolymorphicEnough(isoPrelude + """
struct Wrap[b](p: forall r. Iso[r, b])
w: exists b. Wrap[b] = (
  h = hidden
  Wrap(h))
""")
    // the witness of an exists over a forall can't be a hidden type of
    // one instantiation of that forall
    assertNotPolymorphicEnough(isoPrelude + """
y: exists b. Box[forall r. Iso[r, b]] = (
  h = hidden
  Box(h))
""")
    // a constructor's own type parameter, from a value made at the skolem
    assertNotPolymorphicEnough(use2Prelude + """
enum Ex[r]:
  Ex1[b](to: r -> b, from: b -> r)
hiddenE: forall r. Ex[r] = Ex1(Box, get)
def coerce(v: c) -> d:
  use2(match hiddenE:
    case Ex1(t, f): Iso(t, f), v)
""")
    // a pattern that only names the scrutinee binds it at hidden's own
    // type, as `p = hidden` would, so each destructuring of p unpacks its
    // own instantiation
    parseProgramIllTyped(isoPrelude + """
def coerce(v: c) -> d:
  match hidden:
    case p:
      Iso(m, _) = p
      Iso(_, g) = p
      g(m(v))
""")
    // a constructor pattern can't move the forall into the field that has
    // r once the hidden type is unpacked: p would be one Iso for every r
    parseProgramIllTyped(isoPrelude + """
x: forall r. exists b. (b -> Int, Iso[r, b]) = (_ -> 0, Iso(Box, get))
def coerce(v: c) -> d:
  match x:
    case (_, p):
      Iso(m, _) = p
      Iso(_, g) = p
      g(m(v))
""")
    parseProgramIllTyped(isoPrelude + """
type HiddenAll = forall r. exists b. Iso[r, b]
hiddenA: HiddenAll = Iso(Box, get)
def coerce(v: c) -> d:
  match hiddenA:
    case p:
      Iso(m, _) = p
      Iso(_, g) = p
      g(m(v))
""")
    parseProgramIllTyped(isoPrelude + """
def coerce(v: c) -> d:
  match hidden:
    case _ if hidden matches q:
      Iso(m, _) = q
      Iso(_, g) = q
      g(m(v))
""")
    // A field keeps the scrutinee's forall only if it mentions none of the
    // hidden types, so each of these Isos takes the match's one
    // instantiation, and use2 needs one for every r.
    // through a data type parameter whose argument mentions b
    assertNotPolymorphicEnough(use2Prelude + """
struct W2[p, q](k: p -> Int, iso: q)
x: forall r. exists b. W2[b, Iso[r, b]] = W2(_ -> 0, Iso(Box, get))
def coerce(v: c) -> d:
  match x:
    case W2(_, p): use2(p, v)
""")
    // with r and b in two fields of one struct
    assertNotPolymorphicEnough(use2Prelude + """
struct S[b, r](to: r -> b, from: b -> r)
x: forall r. exists b. S[b, r] = S(Box, get)
def coerce(v: c) -> d:
  match x:
    case S(t, f): use2(Iso(t, f), v)
""")
    // through a constructor's own type parameter
    assertNotPolymorphicEnough(use2Prelude + """
enum E2[r, b]:
  E21[c](iso: Iso[r, c], k: b)
x: forall r. exists b. E2[r, b] = E21(Iso(Box, get), 1)
def coerce(v: c) -> d:
  match x:
    case E21(p, _): use2(p, v)
""")
    // a field with no b, whose own existential depends on r
    assertNotPolymorphicEnough(use2Prelude + """
x: forall r. exists b. (b, exists c. Iso[r, c]) = (1, Iso(Box, get))
def coerce(v: c) -> d:
  match x:
    case (_, Iso(t, f)): use2(Iso(t, f), v)
""")
    // the alternatives of a union pattern
    assertNotPolymorphicEnough(use2Prelude + """
enum U[b, r]:
  UA(k: b -> Int, iso: Iso[r, b])
  UB(k: b -> Int, iso: Iso[r, b])
x: forall r. exists b. U[b, r] = UA(_ -> 0, Iso(Box, get))
def coerce(v: c) -> d:
  match x:
    case UA(_, p) | UB(_, p): use2(p, v)
""")
    // a field of a field that mentions b
    assertNotPolymorphicEnough(use2Prelude + """
x: forall r. exists b. (b -> Int, (Int, Iso[r, b])) = (_ -> 0, (1, Iso(Box, get)))
def coerce(v: c) -> d:
  match x:
    case (_, (_, p)): use2(p, v)
""")
    // a name for the whole scrutinee next to a branch that destructures it
    assertNotPolymorphicEnough(use2Prelude + """
def coerce(v: c, dflt: d) -> d:
  match hidden:
    case Iso(_, _) if False: dflt
    case p: use2(p, v)
""")
    // a let that destructures is a match
    assertNotPolymorphicEnough(use2Prelude + """
x: forall r. exists b. (b -> Int, Iso[r, b]) = (_ -> 0, Iso(Box, get))
def coerce(v: c) -> d:
  (_, p) = x
  use2(p, v)
""")
    // a name for the whole value has the scrutinee's own type, so matching
    // it again unpacks a new instantiation
    assertNotPolymorphicEnough(use2Prelude + """
x: forall r. exists b. (b -> Int, Iso[r, b]) = (_ -> 0, Iso(Box, get))
def coerce(v: c) -> d:
  match x:
    case (_, _) as whole:
      match whole:
        case (_, q): use2(q, v)
""")
    // a name for a value that only names its scrutinee has hidden's type
    assertNotPolymorphicEnough(use2Prelude + """
def coerce(v: c) -> d:
  match hidden:
    case p as q: use2(p, use2(q, v))
""")
    assertNotPolymorphicEnough(use2Prelude + """
def coerce(v: c) -> d:
  match hidden:
    case Iso(_, _) as q: use2(q, v)
""")
  }

  test("a hidden type under a forall can be used one instantiation at a time") {
    // a hidden type that doesn't depend on the skolem can leave its scope
    checkEnvExpr(
      """#
struct Pair[a, b](fst: a, snd: b)
hidden2: exists b. (b, b -> Int) = (1, x -> x.add(1))
def use(p: forall r. Pair[r -> r, (b, b -> Int)]) -> Int:
  Pair(_, (x, f)) = p
  f(x)
main = use(Pair(x -> x, hidden2))
"""
    ) { (env, lets) =>
      val term = lets.last._3
      assertEquals(term.getType, Type.IntType)
      assert(
        TypedExpr.existsIn(term) {
          case TypedExpr.Let(
                _,
                TypedExpr.Global(_, Identifier.Name("hidden2"), _, _),
                TypedExpr.Generic(TypedExpr.Quantification.Exists(_), body),
                RecursionKind.NonRecursive,
                _
              ) =>
            body.getType.sameAs(Type.IntType)
          case _ => false
        },
        term.reprString
      )
      val globals = lets.iterator.map { case (name, _, expr) =>
        val ref: TypedExpr.Name[Declaration] =
          TypedExpr.Global(testPackage, name, expr.getType, expr.tag)
        ref -> expr.getType
      }.toMap
      val validated = TestUtils.validateTypes(term, globals, env)
      assert(validated.isValid, validated.toString)
    }
    // a parameter that lets each r hide its own type
    parseProgram(
      isoPrelude + """
def use3(p: forall r. exists b. Iso[r, b], v: c) -> c:
  match (p: exists b. Iso[c, b]):
    case Iso(m, g): g(m(v))
def round(v: c) -> c: use3(hidden, v)
""",
      "forall c. c -> c"
    )
    // one instantiation at a time
    parseProgram(
      isoPrelude + """
def use_int(p: Iso[Int, b], v: Int) -> Int:
  match p:
    case Iso(m, g): g(m(v))
main = use_int(hidden, 2)
""",
      "Int"
    )
    parseProgram(
      isoPrelude + """
def poly(x: r) -> r:
  match hidden:
    case Iso(m, g): g(m(x))
""",
      "forall r. r -> r"
    )
    parseProgram(
      isoPrelude + """
def poly(x: r) -> r:
  match hidden:
    case p:
      Iso(m, g) = p
      g(m(x))
""",
      "forall r. r -> r"
    )
    // ordinary unpacking inside a polymorphic function
    parseProgram(
      """#
def f(x: exists b. (b, b -> a)) -> a:
  match x:
    case (v, g): g(v)
""",
      "forall a. (exists b. (b, b -> a)) -> a"
    )
  }

  // use3 takes a value that lets each r hide its own type
  val use3Prelude = isoPrelude + """
def use3(p: forall r. exists b. Iso[r, b], v: c) -> c:
  match (p: exists b. Iso[c, b]):
    case Iso(m, g): g(m(v))
"""

  test("a match that only names its scrutinee binds it at its own type") {
    // also when another branch destructures it
    parseProgram(
      use3Prelude + """
def f(i: Int) -> Int:
  match hidden:
    case Iso(_, _) if i.eq_Int(0): 0
    case p: use3(p, 1)
main = f(1)
""",
      "Int"
    )
    // like `p = hidden`, so this checks as use3(hidden, 1) does
    parseProgram(
      use3Prelude + """
main = match hidden:
  case p: use3(p, 1)
""",
      "Int"
    )
    parseProgram(
      use3Prelude + """
main = match hidden:
  case (p: forall r. exists b. Iso[r, b]): use3(p, 1)
""",
      "Int"
    )
    parseProgram(
      use3Prelude + """
main = match hidden:
  case p as q: (use3(p, 1), use3(q, "s"))
""",
      "(Int, String)"
    )
    // a union of such patterns
    parseProgram(
      use3Prelude + """
main = match hidden:
  case p | p: use3(p, 1)
""",
      "Int"
    )
    parseProgram(
      use3Prelude + """
def f(i: Int) -> Int:
  match i:
    case 1 if hidden matches q: use3(q, 2)
    case _: 0
main = f(1)
""",
      "Int"
    )
  }

  test("a field that mentions no hidden type keeps the scrutinee's forall") {
    // v and f share the one instantiation, id is the same value at every r
    parseProgram(
      """#
x: forall r. exists b. (b, b -> Int, r -> r) = (41, n -> n.add(1), z -> z)
main = match x:
  case (v, f, id): (id(f(v)), id("s"))
""",
      "(Int, String)"
    )
    // through a struct's own type arguments, and with r in two fields
    parseProgram(
      """#
struct T[b, r](v: b, f: b -> Int, id: r -> r, rs: List[r])
x: forall r. exists b. T[b, r] = T(41, n -> n.add(1), z -> z, [])
main = match x:
  case T(v, f, id, rs): (id(f(v)), id("s"), (rs: List[Int]), (rs: List[String]))
""",
      "(Int, String, List[Int], List[String])"
    )
    // a name for the whole value gets the scrutinee's own type
    parseProgram(
      """#
x: forall r. exists b. (b, b -> Int, r -> r) = (41, n -> n.add(1), z -> z)
def run(t: exists b. (b, b -> Int, Int -> Int)) -> Int:
  match t:
    case (w, g, _): g(w)
main = match x:
  case (v, f, id) as whole: (id(f(v)), id("s"), run(whole))
""",
      "(Int, String, Int)"
    )
    // a field of a field
    parseProgram(
      """#
x: forall r. exists b. (b, (b -> Int, r -> r)) = (41, (n -> n.add(1), z -> z))
main = match x:
  case (v, (f, id)): (id(f(v)), id("s"))
""",
      "(Int, String)"
    )
    // in a guard
    parseProgram(
      """#
x: forall r. exists b. (b, b -> Int, r -> r) = (41, n -> n.add(1), z -> z)
def g(i: Int) -> (Int, String):
  match i:
    case 1 if x matches (v, f, id): (id(f(v)), id("s"))
    case _: (0, "")
main = g(1)
""",
      "(Int, String)"
    )
  }

  test("inferred annotations carry nested subtype judgments") {
    checkEnvExpr(
      """external source: List[(exists a. a) -> Int]
        |
        |result: List[Int -> Int] = source
        |""".stripMargin
    ) { (env, lets) =>
      lets.last._3 match {
        case TypedExpr.Annotation(
              term,
              tpe,
              TypedExpr.SubtypeEvidence.Proved(proof)
            ) =>
          assertEquals(
            proof.validate(env, term.getType, tpe, Map.empty),
            Right(())
          )
        case other =>
          fail(s"expected a certified annotation, got ${other.reprString}")
      }
    }
  }

  test("updating a generic record keeps type binders on its copied fields") {
    parseProgram(
      """struct Step[a](title: String, payload: Option[a] = None)
        |base = Step { title: "base" }
        |result = Step { title: "changed", ..base }
        |""".stripMargin,
      "Step[forall a. a]"
    )
  }

  test(
    "constructor patterns check aliases at the root and below an existential"
  ) {
    List("(Int, Int -> Int)", "exists a. (a, a -> Int)").foreach { target =>
      parseProgram(
        s"""type P = $target
           |(p: P) = (1, x -> x)
           |main = match p:
           |  case (v, f): f(v)
           |""".stripMargin,
        "Int"
      )
    }
    parseProgram(
      """struct Box[a](v: a)
        |struct Iso[r, b](to: r -> b, from: b -> r)
        |def get(b: Box[a]) -> a:
        |  match b:
        |    case Box(v): v
        |type G[a] = forall b. exists c. (a, a -> Int, Iso[b, c])
        |(x: exists a. G[a]) = (41, n -> n.add(1), Iso(Box, get))
        |main = match x:
        |  case (n, f, _): f(n)
        |""".stripMargin,
      "Int"
    )
  }

  test("a let shares its existential witness across separate uses") {
    val prelude = """external pair: exists a. (a, a -> Int)
        |external def fst[a, b](p: (a, b)) -> a
        |external def snd[a, b](p: (a, b)) -> b
        |""".stripMargin
    parseProgram(
      prelude + """result = (
        |  p = pair
        |  snd(p)(fst(p)))
        |""".stripMargin,
      "Int"
    )
    parseProgram(
      prelude + """result = (
        |  p = pair
        |  p)
        |""".stripMargin,
      "exists a. (a, a -> Int)"
    )
    parseProgram(
      prelude + """external def consume[t](p: (t, t -> Int)) -> Int
        |result = consume((
        |  p = pair
        |  p))
        |""".stripMargin,
      "Int"
    )
    parseProgramIllTyped(prelude + """external other: exists a. (a, a -> Int)
        |result = (
        |  p = pair
        |  q = other
        |  snd(p)(fst(q)))
        |""".stripMargin)
  }

  test(
    "two opened arguments scope their consumer with distinct generic and let binders"
  ) {
    checkEnvExpr(
      """external left: exists a. (a, a -> Int)
        |external right: exists a. (a, a -> Int)
        |external def use[a, b](x: (a, a -> Int), y: (b, b -> Int)) -> Int
        |result = use(left, right)
        |""".stripMargin
    ) { (env, lets) =>
      val term = lets.last._3
      val binders = List.newBuilder[Type.Var.Bound]
      term.traverseUp[cats.Id] { node =>
        node match {
          case TypedExpr.Let(
                _,
                _,
                TypedExpr.Generic(TypedExpr.Quantification.Exists(vars), _),
                RecursionKind.NonRecursive,
                _
              ) =>
            binders ++= vars.toList.map(_._1)
          case _ => ()
        }
        node
      }: Unit
      val opened = binders.result()
      assertEquals(opened.length, 2, term.reprString)
      assertEquals(opened.distinct.length, 2)
      assertEquals(term.getType, Type.IntType)
      val validated = TestUtils.validateTypes(term, Map.empty, env)
      assert(validated.isValid, validated.toString)
      val normalized = TypedExprNormalization.normalize(term).getOrElse(term)
      val checked = TestUtils.validateTypes(normalized, Map.empty, env)
      assert(checked.isValid, checked.toString)
    }
  }

  test("opening a later operand keeps strict computations in order") {
    checkEnvExpr(
      """external def first(i: Int) -> Int
        |external def make(i: Int) -> exists a. (a, a -> Int)
        |external def use[t](i: Int, p: (t, t -> Int)) -> Int
        |result = use(first(1), make(2))
        |""".stripMargin
    ) { (env, lets) =>
      val term = lets.last._3
      def producers(expr: TypedExpr[Declaration]): List[String] = expr match {
        case TypedExpr.Let(_, rhs, body, RecursionKind.NonRecursive, _) =>
          val name = List("first", "make").filter { n =>
            TypedExpr.existsIn(rhs) {
              case TypedExpr.Global(_, Identifier.Name(fn), _, _) => n == fn
              case _                                              => false
            }
          }
          name ::: producers(body)
        case TypedExpr.Generic(_, body) => producers(body)
        case _                          => Nil
      }
      val normalized = TypedExprNormalization.normalize(term).getOrElse(term)
      List(term, normalized).foreach { tree =>
        assertEquals(producers(tree), List("first", "make"), tree.reprString)
        val checked = TestUtils.validateTypes(tree, Map.empty, env)
        assert(checked.isValid, checked.toString)
      }
    }
  }

  test("an annotation can open a quantified value and repack the witness") {
    checkEnvExpr(
      """external value: exists a. (a, a -> Int)
        |external def consume(x: exists b. (b, b -> exists c. c)) -> Int
        |
        |result = consume(value)
        |""".stripMargin
    ) { (env, lets) =>
      val term = lets.last._3
      term match {
        case TypedExpr.App(
              _,
              NonEmptyList(
                TypedExpr.Annotation(
                  inner,
                  target,
                  TypedExpr.SubtypeEvidence.Proved(
                    proof @ SubtypeProof.Derivation.ExistsLeft(_, _)
                  )
                ),
                Nil
              ),
              _,
              _
            ) =>
          assertEquals(
            proof.validate(env, inner.getType, target, Map.empty),
            Right(())
          )
        case other =>
          fail(s"expected a scoped opening proof, got ${other.reprString}")
      }
    }
  }

  test("a pack keeps a single witness outside a nested forall") {
    checkEnvExpr(
      """enum Box: Hide(value: a)
        |
        |packed: exists a. Box[forall b. b -> a] = Hide(_ -> 1)
        |""".stripMargin
    ) { (env, lets) =>
      lets.last._3 match {
        case TypedExpr.Annotation(
              inner,
              target,
              TypedExpr.SubtypeEvidence.Proved(
                proof @ SubtypeProof.Derivation.ExistsRight(ws, _)
              )
            ) =>
          assertEquals(ws, NonEmptyList.one(Type.IntType: Type))
          assertEquals(
            proof.validate(env, inner.getType, target, Map.empty),
            Right(())
          )
        case other =>
          fail(s"expected a uniform witness, got ${other.reprString}")
      }
    }
  }

  test(
    "inferred annotations retain the subtype proofs for separate branch witnesses"
  ) {
    checkEnvExpr(
      """enum Flag: Yes, No
        |
        |def pack(flag: Flag) -> exists a. a:
        |  match flag:
        |    case Yes: 1
        |    case No: "s"
        |""".stripMargin
    ) { (env, lets) =>
      val term = lets.last._3
      val witnesses = List.newBuilder[Type]
      term.traverseUp[cats.Id] { node =>
        node match {
          case TypedExpr.Annotation(
                _,
                _,
                TypedExpr.SubtypeEvidence.Proved(
                  SubtypeProof.Derivation.ExistsRight(ws, _)
                )
              ) =>
            witnesses ++= ws.toList.filter(t =>
              Type.freeTyVars(t :: Nil).isEmpty
            )
          case _ => ()
        }
        node
      }: Unit
      assertEquals(
        witnesses.result().toSet,
        Set(Type.IntType: Type, Type.StrType: Type),
        term.reprString
      )
      val validation = TestUtils.validateTypes(term, Map.empty, env)
      assert(validation.isValid, validation.toString)
    }
  }

  test("separately packed match branches preserve the result alias") {
    parseProgram(
      """#
enum Flag: Yes, No
type Hidden = exists a. a

def pack(flag: Flag) -> Hidden:
  match flag:
    case Yes: 1
    case No: "s"
""",
      "Flag -> Hidden"
    )
  }

  test("match branches can each pack their own witness") {
    // A def's result type is per call, so one branch can hide Int and the
    // other String in exists a. (a, a -> b): a call only ever applies the
    // function it gets to the value it gets.
    parseProgram(
      """#
enum Flag: Yes, No

def mk[b](flag: Flag, fi: Int -> b, fs: String -> b) -> exists a. (a, a -> b):
  match flag:
    case Yes: ((1, fi): exists a. (a, a -> b))
    case No: (("s", fs): exists a. (a, a -> b))
""",
      "forall b. (Flag, Int -> b, String -> b) -> (exists a. (a, a -> b))"
    )
    // the same without annotating the branches
    parseProgram(
      """#
enum Flag: Yes, No

def mk[b](flag: Flag, fi: Int -> b, fs: String -> b) -> exists a. (a, a -> b):
  match flag:
    case Yes: (1, fi)
    case No: ("s", fs)
""",
      "forall b. (Flag, Int -> b, String -> b) -> (exists a. (a, a -> b))"
    )
    // a lambda checked against the same per call type
    parseProgram(
      """#
enum Flag: Yes, No

main: Flag -> (exists a. (a, a -> Int)) = flag -> (1, x -> x.add(1)) if flag matches Yes else ("s", _ -> 10)
""",
      "Flag -> (exists a. (a, a -> Int))"
    )
  }

  test("annotations with quantifiers inside a lambda still type check") {
    // the argument's type is closed, so nothing escapes
    parseProgram(
      """#
def f(x: forall a. a -> a) -> Int: (x: forall a. a -> a)(1)
""",
      "(forall a. a -> a) -> Int"
    )
    parseProgram(
      """#
main = (x: Int) -> (x: exists a. a)
""",
      "Int -> (exists a. a)"
    )
    // only a local term is checked against the polytype
    parseProgram(
      """#
def main(x):
  (y: forall a. a -> a) = z -> z
  y(x)
""",
      "forall a. a -> a"
    )
  }

  test("top level matches don't introduce colliding bindings") {
    parseProgramIllTyped("""#
struct Pair(fst, snd)

Pair(a, b) = Pair(1, 2)
d = c
""")
  }

  test("check that annotations work") {
    parseProgramIllTyped("""#
struct Foo
struct Bar

x = (
  f = Foo
  f: Bar
)
""")

    parseProgramIllTyped("""#
struct Foo
struct Bar

x = (
  f: Bar = Foo
  f
)
""")
    parseProgramIllTyped("""#
struct Pair(a, b)
struct Foo
struct Bar

x = (
  Pair(f: Bar, g) = Pair(Foo, Foo)
  f
)
""")

    parseProgramIllTyped("""#
struct Pair(a, b)
struct Foo
struct Bar

x = (
  Pair(f, g) = Pair(Foo: Bar, Foo)
  f
)
""")

    parseProgramIllTyped("""#
struct Foo
struct Bar

x: Bar = Foo
""")

    parseProgram(
      """#
struct Foo
struct Bar

x = (
  f = Foo
  f: Foo
)
""",
      "Foo"
    )

    parseProgram(
      """#
struct Foo
struct Bar

x = (
  f: Foo = Foo
  f
)
""",
      "Foo"
    )
    parseProgram(
      """#
struct Pair(a, b)
struct Foo

def ignore(_): Foo

x = (
  Pair(f: Foo, g) = Pair(Foo, Foo)
  _ = ignore(g)
  f
)
""",
      "Foo"
    )

    parseProgram(
      """#
struct Pair(a, b)
struct Foo

x = (
  Pair(f, _) = Pair(Foo: Foo, Foo)
  f
)
""",
      "Foo"
    )

    parseProgram(
      """#
struct Foo

x: Foo = Foo
""",
      "Foo"
    )
  }

  test("test inner quantification") {
    parseProgram(
      """#
struct Foo

# this should just be: type Foo
foo = (
  # TODO, we would like this test to pass with
  # the annotations below
  #def ident(x: a) -> a: x
  def ident(x): x
  ident(Foo)
)

""",
      "Foo"
    )
  }

  test("widening inside a match") {
    parseProgram(
      """#
enum B: True, False

def not(b):
  match b:
    case True: False
    case False: True

def branch(x):
  match x:
    case True: (x -> x): forall a. a -> a    
    case False: i -> not(i)

res = branch(True)(True)
""",
      "B"
    )

    parseProgramIllTyped("""#
enum B: True, False

def not(b):
  match b:
    case True: False
    case False: True

def branch[a](x: B) -> (a -> a):
  match x:
    case True: (x -> x): forall a. a -> a    
    case False: i -> not(i)

res = branch(True)(True)
""")
  }

  test("basic existential types") {
    parseProgram(
      """#
x: exists b. b = 1
""",
      "exists b. b"
    )

    parseProgram(
      """#
def hide[b](x: b) -> exists a. a: x
""",
      "forall a. a -> (exists a. a)"
    )

    parseProgram(
      """#
def hide[b](x: b) -> exists a. a: x
x = hide(1)
""",
      "exists a. a"
    )

    parseProgram(
      """#
def hide[b](x: b) -> exists a. a: x
y: exists x. x = 1
x = hide(y)
""",
      "exists a. a"
    )

    parseProgram(
      """#
def hide[b](x: b) -> exists a. a: x
y = hide(1)
x = hide(y)
""",
      "exists a. a"
    )

    parseProgram(
      """#
struct Tup(a, b)

def hide[b](x: b) -> exists a. a: x
x = hide(1)
y = hide("1")
z: Tup[exists a. a, exists b. b] = Tup(x, y)
""",
      "Tup[exists a. a, exists b. b]"
    )
    parseProgram(
      """#
struct Tup(a, b)

def hide[b](x: b) -> exists a. a: x
def makeTup[a, b](x: a, y: b) -> Tup[a, b]: Tup(x, y)
x = hide(1)
y = hide("1")
z: Tup[exists a. a, exists b. b] = makeTup(x, y)
""",
      "Tup[exists a. a, exists b. b]"
    )
    parseProgram(
      """#
enum B: T, F

struct Inv[a: *](item: a)

any: exists a. a = T
x: exists a. Inv[a] = Inv(any)
""",
      "exists a. Inv[a]"
    )

    parseProgram(
      """#
enum B: T, F

struct Inv[a: *](item: a)

any: exists a. a = T
x: Inv[exists a. a] = Inv(any)
""",
      "Inv[exists a. a]"
    )
  }

  test("invariant annotations with existentials are accepted") {
    parseProgram(
      """#
struct Inv[a: *](item: a)

def f(x: exists a. a):
  (inv: Inv[exists a. a]) = Inv(x)
  (invE1: Inv[exists a. a]) = inv
  (invE2: Inv[exists b. b]) = inv
  _ = invE1
  _ = invE2
  0

main = f
""",
      "(exists a. a) -> Int"
    )
  }

  test(
    "an unannotated parameter is never inferred to have an existential type"
  ) {
    // inv: Inv[t] for the type t of x, and Inv is invariant, so checking inv
    // against Inv[exists a. a] would have to solve t to exists a. a. A meta
    // is only solved to a tau, which has no quantifier, so this is rejected,
    // as it is with a forall in place of the exists.
    assertTypeErrorsOnly(
      """#
struct Inv[a: *](item: a)

def f(x):
  inv = Inv(x)
  (invE: Inv[exists a. a]) = inv
  _ = invE
  0

main = f
"""
    )
    assertTypeErrorsOnly(
      """#
struct Inv[a: *](item: a)

def f(x):
  inv = Inv(x)
  (invE: Inv[forall a. a -> a]) = inv
  _ = invE
  0

main = f
"""
    )

    // The binds of a union pattern are unified, so x: b in L and
    // x: exists a. a in R would have to solve b to exists a. a.
    assertTypeErrorsOnly(
      """#
enum E[b]: L(x: b), R(x: exists a. a)
def f(v):
  match v:
    case L(x) | R(x): x
main = f
"""
    )
    assertTypeErrorsOnly(
      """#
enum E[b]: L(x: b), R(x: forall a. a -> a)
def f(v):
  match v:
    case L(x) | R(x): x
main = f
"""
    )
    // with the parameter's type written out, the binds agree
    parseProgram(
      """#
enum E[b]: L(x: b), R(x: exists a. a)
def f(v: E[exists a. a]) -> exists a. a:
  match v:
    case L(x) | R(x): x
main = f
""",
      "E[exists a. a] -> exists a. a"
    )
  }

  test("invariant annotation with exists then concrete type is rejected") {
    parseProgramIllTyped(
      """#
struct Inv[a: *](item: a)

def f(x):
  inv = Inv(x)
  (invE: Inv[exists a. a]) = inv
  (invI: Inv[Int]) = inv
  _ = invE
  0

main = f
"""
    )
  }

  test("we can use existentials in branches") {
    parseProgram(
      """#
enum MyBool: T, F

def branch(b) -> exists a. a:
  match b:
    case T: 1
    case F: "1"

x = branch(T)
""",
      "exists a. a"
    )

    parseProgram(
      """#
enum Maybe: Nothing, Something(item: exists a. a)
enum Opt[a]: None, Some(a: a)

x = Something(1: exists a. a)

def branch(b: Maybe) -> exists a. Opt[a]:
  match b:
    case Something(x): Some(x)
    case Nothing: None

x = branch(x)
""",
      "exists a. Opt[a]"
    )

    parseProgram(
      """#
struct MyTup(a, b)
enum MyBool: T, F

b = T

x = MyTup((match b:
  case T: F
  case F: T), (x: MyBool) -> x): exists a. MyTup[a, a -> MyBool]
""",
      "exists a. MyTup[a, a -> MyBool]"
    )

    parseProgramIllTyped("""#
struct MyTup(a, b)
enum MyBool: T, F

b = T

x = MyTup((match b:
  case T: F
  case F: 1), (x: MyBool) -> x): exists a. MyTup[a, a -> MyBool]
""")
  }

  test("infer match result from existential scrutinee") {
    parseProgram(
      """#
enum Either[a]: Left(a: a), Right(a: a)

def unwrap(e: exists a. Either[a]):
  match e:
    case Left(x): x
    case Right(y): y
""",
      "(exists a. Either[a]) -> exists a. a"
    )

    parseProgram(
      """#
struct Tup(fst, snd)
enum Either[a]: Left(a: a), Right(a: a)
struct Foo

def unwrap(e: exists a. Tup[Either[a], a -> Foo]):
  Tup(either, fn) = e
  a = match either:
    case Left(x): x
    case Right(y): y
  fn(a)
""",
      "(exists a. Tup[Either[a], a -> Foo]) -> Foo"
    )
  }

  test("use existentials in ADTs") {
    parseProgram(
      """#
struct Tup(a, b)
enum FreeF[a]:
  Pure(a: a)
  Mapped(tup: exists b. Tup[FreeF[b], b -> a])

enum Opt[a]: None, Some(a: a)

# this seems to work
n: exists b. Opt[Tup[FreeF[b], b -> a]] = None

def branch[a](b: FreeF[a]) -> exists b. Opt[Tup[FreeF[b], b -> a]]:
  match b:
    case Mapped(x): Some(x)
    case _: None

""",
      "forall a. FreeF[a] -> exists b. Opt[Tup[FreeF[b], b -> a]]"
    )

  }

  test("use branch type parameters in ADTs") {
    parseProgram(
      """#
struct Tup(a, b)
enum FreeF[a]:
  Pure(a: a)
  Mapped[b](prev: FreeF[b], fn: b -> a)

enum Opt[a]: None, Some(a: a)

def branch[a](b: FreeF[a]) -> exists b. Opt[Tup[FreeF[b], b -> a]]:
  match b:
    case Mapped(prev, fn): Some(Tup(prev, fn))
    case _: None

""",
      "forall a. FreeF[a] -> exists b. Opt[Tup[FreeF[b], b -> a]]"
    )
  }

  test("same branch-local type variable names can be reused across branches") {
    parseProgram(
      """#
enum List[a]:
  Empty
  NonEmpty(head: a, tail: List[a])

enum Foo[a]:
  Bar[b](b: b, fn: b -> a)
  Baz[b](list: List[b], fn: List[b] -> a)

def run[a](fa: Foo[a]) -> a:
  match fa:
    case Bar(b, fn): fn(b)
    case Baz(list, fn): fn(list)
""",
      "forall a. Foo[a] -> a"
    )
  }

  test("missing enum branch type params is rejected") {
    parseProgramIllTyped(
      """#
enum FreeF[a]:
  Pure(a: a)
  Mapped(prev: FreeF[b], fn: b -> a)
"""
    )
  }

  test("ill-kinded enum branch type params is rejected") {
    parseProgramIllTyped(
      """#
enum FreeF[a]:
  Pure(a: a)
  Mapped[b](prev: FreeF[b], fn: b[a])
"""
    )
  }

  test("we can use existentials to delay calls") {
    parseProgram(
      """#
struct MyTup(a, b)

def delay[a, b](fn: a -> b, a: a) -> exists c. MyTup[c -> b, c]:
  MyTup(fn, a)

def call[a](tup: exists c. MyTup[c -> a, c]) -> a:
  MyTup(fn, arg) = tup
  fn(arg)

x = call(delay(x -> x, 1))
""",
      "Int"
    )
  }

  test("we can't see through existentials") {
    parseProgramIllTyped("""#
enum MyBool: T, F

b: exists a. a = T
c: MyBool = b
""")
  }

  test("pattern instantiation doesn't violate kinds") {
    parseProgramIllTyped("""#
struct B[f: * -> *]
struct C[f: +* -> *]

def foo[f: * -> *](b: B[f]) -> C[f]:
  match b:
    case B: C
x = 1
""")
  }

  test("list patterns can consume forall-list scrutinees") {
    val a = Type.Var.Bound("a")
    val forallListA = Type.forAll(
      NonEmptyList.one((a, Kind.Type)),
      Type.apply1(Type.ListType, Type.TyVar(a))
    )

    val nonEmptyPat: Pattern[String, Type] =
      Pattern.ListPat(
        List(
          Pattern.ListPart.Item(Pattern.WildCard),
          Pattern.ListPart.WildList
        )
      )
    val anyListPat: Pattern[String, Type] =
      Pattern.ListPat(List(Pattern.ListPart.WildList))

    val term =
      alam(
        "xs",
        forallListA,
        matche(
          v("xs"),
          NonEmptyList.of((nonEmptyPat, lit(1)), (anyListPat, lit(0)))
        )
      )

    testType(term, typeFrom("(forall a. List[a]) -> Int"))
  }

  test("list patterns can consume monomorphic-list scrutinees") {
    val listInt = Type.apply1(Type.ListType, Type.IntType)
    val nonEmptyPat: Pattern[String, Type] =
      Pattern.ListPat(
        List(
          Pattern.ListPart.Item(Pattern.WildCard),
          Pattern.ListPart.WildList
        )
      )
    val anyListPat: Pattern[String, Type] =
      Pattern.ListPat(List(Pattern.ListPart.WildList))

    val term =
      alam(
        "xs",
        listInt,
        matche(
          v("xs"),
          NonEmptyList.of((nonEmptyPat, lit(1)), (anyListPat, lit(0)))
        )
      )

    testType(term, typeFrom("List[Int] -> Int"))
  }

  test("list patterns can infer list shape from unknown scrutinees") {
    val nonEmptyPat: Pattern[String, Type] =
      Pattern.ListPat(
        List(
          Pattern.ListPart.Item(Pattern.WildCard),
          Pattern.ListPart.WildList
        )
      )
    val anyListPat: Pattern[String, Type] =
      Pattern.ListPat(List(Pattern.ListPart.WildList))

    val term =
      lambda(
        "xs",
        matche(
          v("xs"),
          NonEmptyList.of((nonEmptyPat, lit(1)), (anyListPat, lit(0)))
        )
      )

    testType(term, typeFrom("forall a. List[a] -> Int"))
  }

  test(
    "pattern instantiation pushes forall through mixed-variance constructor args"
  ) {
    parseProgram(
      """#
struct Ret
struct Mix[a: *, b: +*](left: a, right: b)

def rightRet(v: forall t. Mix[t, Ret]) -> Ret:
  match v:
    case Mix(_, r): r
""",
      "(forall t. Mix[t, Ret]) -> Ret"
    )
  }

  test("rule out unsound kind operations") {
    parseProgramIllTyped("""#
def cast[f: 👻* -> *, a, b](in: f[a]) -> f[b]: in

struct Box(item)
struct Foo
struct Bar

x = Box(Foo)
y: Box[Bar] = cast(x)
""")
    parseProgramIllTyped("""#
def widen[f: +* -> *](in: f[forall a. a]) -> forall a. f[a]: in

enum B: T, F

struct Contra[a](fn: a -> B)

c: Contra[forall a. a] = Contra(nothing -> nothing)

# this is unsound
d: forall a. Contra[a] = widen(c) 
""")
    parseProgramIllTyped("""#
def narrow[f: -* -> *](in: f[exists a. a]) -> forall a. f[a]: in

enum B: T, F

struct Co[a](item: a)

x: Co[exists a. a] = Co(T)

# this is unsound
y: forall a. Co[a] = narrow(x) 
""")

    parseProgramIllTyped("""#
struct Pair(a, b)

def narrow(
  in: exists f: -* -> *. Pair[f[exists a. a],
  forall c. f[c] -> c]) -> forall a. exists f: -* -> *. Pair[f[a], forall c. f[c] -> c]: in

def unsound[f: * -> *](fany: f[exists a. a], get: forall a. f[a] -> a) -> forall a. a:
  Pair(fa, ex) = narrow(Pair(fany, get))
  ex(fa)
""")
  }

  test("we can use existentials with invariant types") {
    parseProgram(
      """#
struct Box(a)

x: exists a. a = 1

fn: (exists a. a) -> Box[exists a. a] = Box
y = fn(x)
""",
      "Box[exists a. a]"
    )

    parseProgram(
      """#
struct Box(a)

x: exists a. a = 1

y: Box[exists a. a] = Box(x)
""",
      "Box[exists a. a]"
    )
  }

  test("invariant instantiation regression") {
    parseProgram(
      """#
struct Box[x: *](a: x)
struct One
enum Opt[a]: None, Some(a: a)

# we could infer this as forall a. Box[Opt[a]]
#   or: Box[forall a. Opt[a]]
#   if we infer Box[forall a. Opt[a]], then we need to see that
#   Box[forall a. Opt[a]] <:< Box[Opt[One]]
#   but that's not true in general for an invariant type is it?
# consider: struct C[a](fn: a -> List[a])
# C[forall a. a] is like (forall a. a) -> List[forall a. a]
# but forall a. C[a] is forall a. (a -> List[a])
# the first one could be x -> x, but that's not a valid member of the second
# so, C[forall a. a] can't be <:< forall a. C[a]
# but possibly forall a. C[a] <:< C[forall a. a]
y: forall a. Box[Opt[a]] = Box(None)
def process(o: Box[Opt[One]]) -> One:
  match o:
    case Box(Some(v)): v
    case Box(None): One

z = process(y)
""",
      "One"
    )
  }

  test("some subtyping relationships") {
    parseProgram(
      """
struct Foo[a: *]

f1: forall a. Foo[a] = Foo
f2: Foo[forall a. a] = Foo

f3: Foo[forall a. a] = f1
""",
      "Foo[forall a. a]"
    )
  }

  test("test Liskov example") {
    parseProgram(
      """
struct Sub[a: -*, b: +*](sub: forall f: +* -> *. f[a] -> f[b])
struct Tup(a, b, c, d)
struct Foo

refl_sub: forall a. Sub[a, a] = Sub(x -> x) 
refl_bottom: forall b. Sub[forall a. a, b] = refl_sub
refl_bottom1: Sub[forall a. a, forall a. a] = refl_sub
refl_Foo: Sub[forall a. a, Foo] = refl_sub
refl_any: Sub[forall a. a, exists a. a] = refl_sub
refl_any1: Sub[exists a. a, exists a. a] = refl_sub
refl_Foo_any: Sub[Foo, exists a. a] = refl_sub

ignore = Tup(refl_bottom, refl_bottom1, refl_Foo, refl_any)
""",
      "forall a. Tup[Sub[forall a. a, a], Sub[forall a. a, forall a. a]," +
        "Sub[forall a. a, Foo], Sub[forall a. a, exists a. a]]"
    )

    parseProgram(
      """
struct Sub[a: -*, b: +*](sub: forall f: +* -> *. f[a] -> f[b])
struct Tup(a, b, c, d)
struct Foo

refl_sub: forall a. Sub[a, a] = Sub(x -> x) 
refl_bottom: forall b. Sub[forall a. a, b] = refl_sub
refl_bottom1: Sub[forall a. a, forall a. a] = refl_sub
refl_Foo: Sub[forall a. a, Foo] = refl_sub
refl_any: Sub[forall a. a, exists a. a] = refl_sub
refl_any1: Sub[exists a. a, exists a. a] = refl_sub
refl_Foo_any: Sub[Foo, exists a. a] = refl_sub

ignore: exists a. a = Tup(refl_bottom, refl_bottom1, refl_Foo, refl_any)
""",
      "exists a. a"
    )
  }

  test("test external def with kinds") {
    parseProgram(
      """
struct Foo
external def foo[f: * -> *](f: f[Foo]) -> Foo

struct Box[a](item: a)

f = foo(Box(Foo))
    """,
      "Foo"
    )
  }

  test("ill kinded external defs are not allowed") {
    parseProgramIllTyped("""#
struct Foo
external def foo[f: * -> *](function: f) -> f

f = Foo
""")

    parseProgramIllTyped("""#
struct Box[a](item: a)
external foo: Box

struct Foo
f = Foo
""")
  }

  test("identity function with existential") {
    parseProgram(
      """
struct Prog[a: -*, e: +*, b: +*]

def pass_thru(f: Prog[exists a. a, e, b]) -> Prog[exists a. a, e, b]:
  f
    """,
      "forall e, b. Prog[exists a. a, e, b] -> Prog[exists a. a, e, b]"
    )

    parseProgram(
      """
struct Foo
struct Prog[a: -*, e: +*, b: +*]

def pass_thru(f: Prog[exists a. a, Foo, Foo]) -> Prog[exists a. a, Foo, Foo]:
  f
    """,
      "Prog[exists a. a, Foo, Foo] -> Prog[exists a. a, Foo, Foo]"
    )
  }

  test("Infer.peek does not commit meta writes") {
    val infer: Infer[Option[Type.Tau]] =
      for {
        ref <- Infer.lift(RefSpace.newRef[Option[Type.Tau]](None))
        meta = Type.Meta(Kind.Type, 9999L, existential = false, level = 0, ref)
        tmeta = Type.TyMeta(meta)
        _ <- Infer
          .substitutionCheck(tmeta, Type.IntType, emptyRegion, emptyRegion)
          .peek
        res <- Infer.lift(ref.get)
      } yield res

    val res = infer.runFully(Map.empty, Map.empty, Type.builtInKinds)
    assertEquals(res, Right(None))
  }

  test("Infer.substitutionCheck commits meta writes") {
    val infer: Infer[Option[Type.Tau]] =
      for {
        ref <- Infer.lift(RefSpace.newRef[Option[Type.Tau]](None))
        meta = Type.Meta(Kind.Type, 10000L, existential = false, level = 0, ref)
        tmeta = Type.TyMeta(meta)
        _ <- Infer.substitutionCheck(
          tmeta,
          Type.IntType,
          emptyRegion,
          emptyRegion
        )
        res <- Infer.lift(ref.get)
      } yield res

    val res = infer.runFully(Map.empty, Map.empty, Type.builtInKinds)
    val intTau: Type.Tau = Type.Tau.tauConst(Type.Const.predef("Int"))
    assertEquals(res, Right(Some(intTau)))
  }

  // Unifying an unsolved meta with a solved one where exactly one of them
  // is existential points the ordinary one at the existential one, so the
  // ordinary one's terms are seen to have the existential's type. A meta is
  // solved and then met again within one unification under an invariant
  // type constructor, which unifies its argument whole.
  private def metaAt(
      id: Long,
      existential: Boolean,
      solution: Option[Type.Tau]
  ): Infer[(Type.Meta, Ref[Option[Type.Tau]])] =
    Infer.lift(RefSpace.newRef[Option[Type.Tau]](solution)).map { ref =>
      (Type.Meta(Kind.Type, id, existential, level = 0, ref), ref)
    }

  private val invariantBox: Type.Const.Defined =
    Type.Const.Defined(testPackage, TypeName(Identifier.Constructor("Box")))
  private val invariantBoxKinds =
    Type.builtInKinds.updated(invariantBox, Kind(Kind.Type.in))
  // Box[(x, y)] for the invariant Box, whose kinds are the only ones the
  // checks below see besides the built in ones
  private def boxOfPair(x: Type, y: Type): Type =
    Type.TyApply(Type.TyConst(invariantBox), Type.Tuple(List(x, y)))
  private val intTau: Type.Tau = Type.Tau.tauConst(Type.Const.predef("Int"))

  test("an unsolved ordinary meta points at a solved existential meta") {
    val infer =
      for {
        (ex, exRef) <- metaAt(30000L, existential = true, None)
        (ord, ordRef) <- metaAt(30001L, existential = false, None)
        // ex is solved to Int first, then ord meets ex
        _ <- Infer.substitutionCheck(
          boxOfPair(
            Type.IntType,
            Type.TyApply(Type.TyConst(invariantBox), Type.TyMeta(ord))
          ),
          boxOfPair(
            Type.TyMeta(ex),
            Type.TyApply(Type.TyConst(invariantBox), Type.TyMeta(ex))
          ),
          emptyRegion,
          emptyRegion
        )
        exSolution <- Infer.lift(exRef.get)
        ordSolution <- Infer.lift(ordRef.get)
      } yield (ex, exSolution, ordSolution)
    infer.runFully(Map.empty, Map.empty, invariantBoxKinds) match {
      case Right((ex, exSolution, ordSolution)) =>
        assertEquals(exSolution, Some(intTau))
        assertEquals(ordSolution, Some(Type.Tau.tauMeta(ex)))
      case Left(err) => fail(s"expected the types to unify, got $err")
    }
  }

  // Pointing the ordinary meta at the existential one gives it the
  // existential's solution, which here mentions the ordinary meta: a cycle
  // that zonking would follow forever.
  test(
    "an ordinary meta is not pointed at an existential meta solved to a type of it"
  ) {
    val infer =
      for {
        (ex, _) <- metaAt(30010L, existential = true, None)
        (ord, _) <- metaAt(30011L, existential = false, None)
        // ex is solved to Box[ord] first, then ord meets ex
        _ <- Infer.substitutionCheck(
          boxOfPair(
            Type.TyApply(Type.TyConst(invariantBox), Type.TyMeta(ord)),
            Type.TyMeta(ord)
          ),
          boxOfPair(Type.TyMeta(ex), Type.TyMeta(ex)),
          emptyRegion,
          emptyRegion
        )
      } yield ()
    infer.runFully(Map.empty, Map.empty, invariantBoxKinds) match {
      case Left(Infer.Error.UnexpectedMeta(_, _, _, _)) => ()
      case other => fail(s"expected UnexpectedMeta, got $other")
    }
  }

  test("an unsolved existential meta takes a solved ordinary meta's solution") {
    val infer =
      for {
        (ex, exRef) <- metaAt(30020L, existential = true, None)
        (ord, ordRef) <- metaAt(30021L, existential = false, None)
        // ord is solved to Int first, then ex meets ord
        _ <- Infer.substitutionCheck(
          boxOfPair(Type.TyMeta(ord), Type.TyMeta(ex)),
          boxOfPair(Type.IntType, Type.TyMeta(ord)),
          emptyRegion,
          emptyRegion
        )
        exSolution <- Infer.lift(exRef.get)
        ordSolution <- Infer.lift(ordRef.get)
      } yield (ex, exSolution, ordSolution)
    infer.runFully(Map.empty, Map.empty, invariantBoxKinds) match {
      case Right((ex, exSolution, ordSolution)) =>
        assertEquals(exSolution, Some(intTau))
        assertEquals(ordSolution, Some(Type.Tau.tauMeta(ex)))
      case Left(err) => fail(s"expected the types to unify, got $err")
    }
  }

  test("unifyRho guard rejects meta with non-tau rho (via invariant type)") {
    val a = Bound("a")
    val polyId: Type =
      forAll(
        NonEmptyList.of((a, Kind.Type)),
        Type.Fun(Type.TyVar(a), Type.TyVar(a))
      )
    val nonTauRho: Type.Rho = Type.Fun(polyId, Type.IntType)

    val boxConst =
      Type.Const.Defined(testPackage, TypeName(Identifier.Constructor("Box")))
    val boxTy: Type.Leaf = Type.TyConst(boxConst)
    val kinds = Type.builtInKinds.updated(boxConst, Kind(Kind.Type.in))

    val infer: Infer[Unit] =
      for {
        ref <- Infer.lift(RefSpace.newRef[Option[Type.Tau]](None))
        meta = Type.Meta(Kind.Type, 20000L, existential = false, level = 0, ref)
        tmeta = Type.TyMeta(meta)
        t1 = Type.TyApply(boxTy, tmeta)
        t2 = Type.TyApply(boxTy, nonTauRho)
        _ <- Infer.substitutionCheck(t1, t2, emptyRegion, emptyRegion)
      } yield ()

    val res = infer.runFully(Map.empty, Map.empty, kinds)
    res match {
      case Left(Infer.Error.NotUnifiable(_, _, _, _, _)) => assert(true)
      case other => fail(s"expected NotUnifiable, got: $other")
    }
  }

  test("unifyRho guard rejects meta with non-tau rho (opposite order)") {
    val a = Bound("a")
    val polyId: Type =
      forAll(
        NonEmptyList.of((a, Kind.Type)),
        Type.Fun(Type.TyVar(a), Type.TyVar(a))
      )
    val nonTauRho: Type.Rho = Type.Fun(polyId, Type.IntType)

    val boxConst =
      Type.Const.Defined(testPackage, TypeName(Identifier.Constructor("Box")))
    val boxTy: Type.Leaf = Type.TyConst(boxConst)
    val kinds = Type.builtInKinds.updated(boxConst, Kind(Kind.Type.in))

    val infer: Infer[Unit] =
      for {
        ref <- Infer.lift(RefSpace.newRef[Option[Type.Tau]](None))
        meta = Type.Meta(Kind.Type, 20001L, existential = false, level = 0, ref)
        tmeta = Type.TyMeta(meta)
        t1 = Type.TyApply(boxTy, nonTauRho)
        t2 = Type.TyApply(boxTy, tmeta)
        _ <- Infer.substitutionCheck(t1, t2, emptyRegion, emptyRegion)
      } yield ()

    val res = infer.runFully(Map.empty, Map.empty, kinds)
    res match {
      case Left(Infer.Error.NotUnifiable(_, _, _, _, _)) => assert(true)
      case other => fail(s"expected NotUnifiable, got: $other")
    }
  }

  test("match branch order does not affect inferred type") {
    parseProgram(
      """#
enum Option:
  None
  Some(a)

def f(x):
  match x:
    case None: 1
    case Some(y): y

main = f
""",
      "Option[Int] -> Int"
    )

    parseProgram(
      """#
enum Option:
  None
  Some(a)

def f(x):
  match x:
    case Some(y): y
    case None: 1

main = f
""",
      "Option[Int] -> Int"
    )
  }

  test("match branch order with polymorphic branch") {
    parseProgram(
      """#
enum Option:
  None
  Some(a)

def branch(x):
  match x:
    case None: (z -> z)
    case Some(y): y

main = branch
""",
      "forall a. Option[a -> a] -> a -> a"
    )

    parseProgram(
      """#
enum Option:
  None
  Some(a)

def branch(x):
  match x:
    case Some(y): y
    case None: (z -> z)

main = branch
""",
      "forall a. Option[a -> a] -> a -> a"
    )
  }

  test("match polymorphic branch with annotated input") {
    parseProgram(
      """#
enum Option:
  None
  Some(a)

def branch(x: Option[forall a. a -> a]) -> forall a. a -> a:
  match x:
    case None: (z -> z)
    case Some(y): y

main = branch
""",
      "Option[forall a. a -> a] -> (forall a. a -> a)"
    )
  }

  test(
    "polymorphic match result can be instantiated at higher-order call sites"
  ) {
    parseProgram(
      """#
enum Option:
  None
  Some(a)

struct Ret

def branch(x):
  match x:
    case None: (z -> z)
    case Some(y): y

def useRet(fn: Ret -> Ret) -> Ret:
  fn(Ret)

main = useRet(branch(None))
""",
      "Ret"
    )
  }

  test("issue 2424: external Box cannot coerce unrelated types") {
    val source = """package Unsound

export (unsafe_coerce, int_is_string)

external type Box[a]

external def box[a](x: a) -> Box[a]
external def unbox[a](b: Box[a]) -> a

def unsafe_coerce[a, b](x: a) -> b:
  unbox(box(x))

def int_is_string(n: Int) -> String:
  unsafe_coerce(n)
"""
    TestUtils.evalFail(source :: Nil) { case _: PackageError.TypeErrorIn =>
      ()
    }
  }

  test("external Box round trips preserve the input type") {
    parseProgram(
      """#
external type Box[a]
external def box[a](x: a) -> Box[a]
external def unbox[a](b: Box[a]) -> a

def round_trip(x):
  unbox(box(x))

main = round_trip
""",
      "forall a. a -> a"
    )
  }

  test("recover/ignore_err keeps env and error vars distinct under await") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def flat_map(prog: Prog[env, err, res], fn: res -> Prog[env, err, res1]) -> Prog[env, err, res1]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]

struct U

def await(p, fn): p.flat_map(fn)

def ignore_err[env, err, res](p: Prog[env, err, res], default: res) -> forall e. Prog[env, e, res]:
  p.recover(_ -> pure(default))

def show_error[env, err0](p: Prog[env, err0, U]) -> forall e. Prog[env, e, U]:
  p.recover(_ -> (
    _ <- ignore_err(pure(U), U).await()
    pure(U)
  ))

main = show_error
""",
      "forall env, err0. Prog[env, err0, U] -> forall e. Prog[env, e, U]"
    )
  }

  test("recover/ignore_err keeps env and error vars distinct without await") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]

struct U

def ignore_err[env, err, res](p: Prog[env, err, res], default: res) -> forall e. Prog[env, e, res]:
  p.recover(_ -> pure(default))

def show_error[env, err0](p: Prog[env, err0, U]) -> forall e. Prog[env, e, U]:
  p.recover(_ -> ignore_err(pure(U), U))

main = show_error
""",
      "forall env, err0. Prog[env, err0, U] -> forall e. Prog[env, e, U]"
    )
  }

  test("direct ignore_err application preserves env and abstracts error") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]

struct U

def ignore_err[env, err, res](p: Prog[env, err, res], default: res) -> forall e. Prog[env, e, res]:
  p.recover(_ -> pure(default))

def foo[env](u: U) -> forall e. Prog[env, e, U]:
  ignore_err(pure(u), u)

main = foo
""",
      "forall env. U -> forall e. Prog[env, e, U]"
    )
  }

  test("ignore_err declaration keeps env separate from quantified error") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]

def ignore_err[env, err, res](p: Prog[env, err, res], default: res) -> forall e. Prog[env, e, res]:
  p.recover(_ -> pure(default))

main = ignore_err
""",
      "forall env, err, res. (Prog[env, err, res], res) -> forall e. Prog[env, e, res]"
    )
  }

  test("ignore_err explicit lambda keeps env separate from quantified error") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]
external def keep_default[err, res](e: err, r: res) -> res

def ignore_err[env, err, res](p: Prog[env, err, res], default: res) -> forall e. Prog[env, e, res]:
  p.recover(errv -> pure(keep_default(errv, default)))

main = ignore_err
""",
      "forall env, err, res. (Prog[env, err, res], res) -> forall e. Prog[env, e, res]"
    )
  }

  test("recover declaration without nested forall keeps env separate") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]

def ignore_err_plain[env, err, res, err1](p: Prog[env, err, res], default: res) -> Prog[env, err1, res]:
  p.recover(_ -> pure(default))

main = ignore_err_plain
""",
      "forall env, err, res, err1. (Prog[env, err, res], res) -> Prog[env, err1, res]"
    )
  }

  test("recover declaration with concrete env still abstracts error") {
    parseProgram(
      """#
external type Prog[env: -*, err: +*, res: +*]
external def pure[env, err, res](a: res) -> Prog[env, err, res]
external def recover(prog: Prog[env, err, res], fn: err -> Prog[env, err1, res]) -> Prog[env, err1, res]

struct Env

def ignore_env_fixed[err, res](p: Prog[Env, err, res], default: res) -> forall e. Prog[Env, e, res]:
  p.recover(_ -> pure(default))

main = ignore_env_fixed
""",
      "forall err, res. (Prog[Env, err, res], res) -> forall e. Prog[Env, e, res]"
    )
  }

  test("subsumption against a function type whose result has a forall") {
    // These expected types reach the function rule without being
    // skolemized, so the function's result is a forall: first the widest
    // branch type of an inferred match, then an annotation on an application.
    parseProgram(
      """#
(id: forall a. a -> a) = x -> x
(konst: Int -> (forall a. a -> a)) = _ -> id

def pick(b: Bool, f: Int -> (forall a. a -> a), g: Int -> (forall b. b -> b)):
  match b:
    case True: f
    case False: g

main = pick(True, konst, konst)(1)("x")
""",
      "String"
    )

    parseProgram(
      """#
(id: forall a. a -> a) = x -> x
(k: Int -> (Int -> (forall b. b -> b))) = _ -> _ -> id

def ap(h: Int -> (Int -> (forall b. b -> b))) -> (Int -> (forall a. a -> a)):
  h(1)

main = ap(k)(1)("x")
""",
      "String"
    )

    // the results are not just renamings of each other: the expected
    // result needs an instance of the actual one
    parseProgram(
      """#
(const: forall a, b. a -> b -> a) = x -> _ -> x
(k: Int -> (Int -> (forall a, b. a -> b -> a))) = _ -> _ -> const

def ap(h: Int -> (Int -> (forall a, b. a -> b -> a))) -> (Int -> (forall c. c -> Int -> c)):
  h(1)

main = ap(k)(1)("x")(2)
""",
      "String"
    )
  }

  // Infer the statements against Predef and check that they fail with
  // inference type errors only, and no internal errors.
  private def assertTypeErrorsOnly(statements: String): Unit = {
    val stmts = Parser.unsafeParse(Statement.parser, statements)
    val errs =
      Package.inferBody(testPackage, predefResolvedImport :: Nil, stmts) match {
        case Ior.Left(errs)    => errs.toList
        case Ior.Both(errs, _) => errs.toList
        case Ior.Right(_)      => fail("expected a type error")
      }
    val inferErrors = errs.flatMap {
      case te: PackageError.TypeErrorIn =>
        te.tpeErr match {
          case combined: Infer.Error.Combine => combined.flatten.toList
          case single: Infer.Error.Single    => single :: Nil
        }
      case other => fail(s"expected only inference errors, found: $other")
    }
    assert(inferErrors.nonEmpty, s"expected an inference error, found: $errs")
    inferErrors.foreach {
      case _: Infer.Error.TypeError => ()
      case other                    =>
        fail(s"expected only type errors, found: $other")
    }
  }

  test("a function result with a forall that does not subsume is a type error") {
    assertTypeErrorsOnly(
      """#
def bad(h: Int -> (Int -> (forall a. a -> a))) -> (Int -> (forall a. a -> Int)):
  h(1)
"""
    )
  }

  test("subsumption against an alias of a forall type") {
    // Poly is spelled as a Rho but expands to a ForAll. Checking a
    // polymorphic value against it must skolemize the expansion before
    // instantiating the value: an annotated binding, an annotation on an
    // application, and a function result that checkApply does not skolemize.
    // Each infers the type the alias stands for.
    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
(main: Poly) = id
""",
      "forall a. a -> a"
    )

    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
(f: Int -> (forall a. a -> a)) = _ -> id
main = (f(1): Poly)
""",
      "forall a. a -> a"
    )

    parseProgram(
      """#
type Const[b] = forall a. a -> b
(f: Int -> (forall a. a -> Int)) = _ -> (_ -> 1)
main = (f(1): Const[Int])
""",
      "forall a. a -> Int"
    )

    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
(g: Int -> Int -> (forall a. a -> a)) = _ -> _ -> id
main = (g(1): Int -> Poly)
""",
      "Int -> Poly"
    )

    // the alias is also on the left of a check here, when the match
    // compares the types of its branches in both directions
    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
def pick(b: Bool, f: Poly, g: forall a. a -> a):
  match b:
    case True: f
    case False: g
main = pick(True, id, id)(1)
""",
      "Int"
    )
  }

  test("an alias of a forall type that does not subsume is a type error") {
    // the function's result is a Rho that is not polymorphic enough
    assertTypeErrorsOnly(
      """#
type Poly = forall a. a -> a
(f: Int -> (Int -> Int)) = _ -> (x -> x)
main = (f(1): Poly)
"""
    )
    // the function's result is a forall that does not subsume Poly
    assertTypeErrorsOnly(
      """#
type Poly = forall a. a -> a
(f: Int -> (forall a. a -> Int)) = _ -> (_ -> 1)
main = (f(1): Poly)
"""
    )
  }

  test("values of an alias of a forall type are polymorphic") {
    // An alias of a forall is skolemized and instantiated as its expansion,
    // so a value declared with it is checked as polymorphic and is
    // instantiated at each use.
    parseProgram(
      """#
type Poly = forall a. a -> a
(id: Poly) = x -> x
main = (id(1), id("s"))
""",
      "(Int, String)"
    )

    parseProgram(
      """#
type Poly = forall a. a -> a
def both(f: Poly) -> (Int, String): (f(1), f("s"))
main = both(x -> x)
""",
      "(Int, String)"
    )

    parseProgram(
      """#
type Poly = forall a. a -> a
struct Box(f: Poly)
main = match Box(x -> x):
  case Box(f): (f(1), f("s"))
""",
      "(Int, String)"
    )

    // in a contravariant position the alias is not skolemized, and the
    // function's argument is instantiated where the body uses it
    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
def use(f: Poly -> Int) -> Int: f(id)
main = use(p -> p(1))
""",
      "Int"
    )

    // an alias with parameters, and a forall over one
    parseProgram(
      """#
type Twice[b] = forall a. a -> b -> b
type K = forall b. Twice[b]
(k: K) = _ -> y -> y
main = k("s")(1)
""",
      "Int"
    )
  }

  test("an alias of a forall type in a function result or type argument") {
    // the forall floats out of the covariant result, as it does when
    // written out, so the lambda is checked against Int -> a -> a
    parseProgram(
      """#
type Poly = forall a. a -> a
type Q = Int -> Poly
(g: Q) = _ -> x -> x
main = (g(1)(2), g(1)("s"))
""",
      "(Int, String)"
    )

    // applying the result of type Poly instantiates it
    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
(f: Int -> Poly) = _ -> id
main = f(1)(2)
""",
      "Int"
    )

    // an alias in a covariant type argument also floats, and keeps its
    // spelling in the type of the binding
    parseProgram(
      """#
type Poly = forall a. a -> a
(xs: List[Poly]) = [x -> x]
main = xs
""",
      "List[Poly]"
    )

    // an alias of a function type with no forall is applied through its
    // expansion
    parseProgram(
      """#
type F = Int -> Int
(f: F) = x -> x
main = f(1)
""",
      "Int"
    )
  }

  test("a meta is never solved to an alias of a forall type") {
    // p is instantiated where it is used, as if it were declared with the
    // forall its alias stands for, so the list's element type is a -> a,
    // not Poly
    parseProgram(
      """#
type Poly = forall a. a -> a
(id: forall a. a -> a) = x -> x
(p: Poly) = x -> x
def pair(a: x, b: x) -> List[x]: [a, b]
main = pair(p, id)
""",
      "forall a. List[a -> a]"
    )

    parseProgram(
      """#
type Poly = forall a. a -> a
(p: Poly) = x -> x
main = [p]
""",
      "forall a. List[a -> a]"
    )
  }

  test(
    "a meta is never solved to a type that names an alias of a quantified type"
  ) {
    // Inv's parameter is invariant, so checking ip against Inv[t] unifies t
    // with Int -> Poly. That is a tau as written, but Poly is an alias of a
    // forall, so a meta can't hold it, as it can't hold
    // Int -> (forall a. a -> a) (see Infer.Env.isTauThroughAliases). An alias
    // of an exists is the same. get_same(1) is not a name, so no quick look
    // guesses t, and each application is rejected whichever way its type is
    // spelled. Before #2571, the alias spellings solved t to Int -> Poly and
    // Int -> Hidden.
    val prelude = """#
type Poly = forall a. a -> a
type Hidden = exists a. (a, a -> Int)
type F = Int -> Int
type Const[a] = Int
struct Inv[a](get: a, put: a -> Int)
def use(i: Inv[t], g: t) -> t:
  match i:
    case Inv(_, _): g
def same(i: Inv[t], _: Inv[t]) -> t:
  match i:
    case Inv(g, _): g
def get_same(_: Int) -> ((Inv[t], Inv[t]) -> t): same
def pack(i: Inv[a]) -> exists b. Inv[b]: i
(p2: Int -> Poly) = _ -> x -> x
(ip: Inv[Int -> Poly]) = Inv(p2, _ -> 0)
(ipw: Inv[Int -> (forall a. a -> a)]) = Inv(p2, _ -> 0)
(ih: Inv[Int -> Hidden]) = Inv(_ -> (1, x -> x), _ -> 0)
(ihw: Inv[Int -> (exists a. (a, a -> Int))]) = Inv(_ -> (1, x -> x), _ -> 0)
(iF: Inv[List[F]]) = Inv([x -> x], _ -> 0)
(ic: Inv[List[Const[Poly]]]) = Inv([1], _ -> 0)
(icw: Inv[List[Const[forall a. a -> a]]]) = Inv([1], _ -> 0)
(icc: Inv[Const[Poly]]) = Inv(1, _ -> 0)
(ich: Inv[Const[Hidden]]) = Inv(1, _ -> 0)
def three(_: Inv[t], _: Int -> Int) -> Inv[List[t]]: Inv([], _ -> 0)
def apply_it(f: Int -> r) -> r: f(0)
"""
    // Const[Poly] is Int, since Const drops its argument, but the check
    // looks at every argument and expands no alias, so it is rejected, as
    // Const[forall a. a -> a] is. Before #2571, Const[Poly] was a meta's
    // solution.
    //
    // Annotating get_same(1) with its type lets each of these read t off the
    // arguments' types, as for a name (see Infer.applyViaInst and
    // Infer.quickLookApply), and no meta holds it.
    val annotatedHead = "(get_same(1): forall t. (Inv[t], Inv[t]) -> t)"
    List(
      "ip" -> "Int -> Poly",
      "ipw" -> "Int -> (forall a. a -> a)",
      "ih" -> "Int -> Hidden",
      "ihw" -> "Int -> (exists a. (a, a -> Int))",
      "ic" -> "List[Const[Poly]]",
      "icw" -> "List[Const[forall a. a -> a]]"
    ).foreach { case (i, tpe) =>
      assertTypeErrorsOnly(prelude + s"main = get_same(1)($i, $i)\n")
      parseProgram(prelude + s"main = $annotatedHead($i, $i)\n", tpe)
    }

    // An alias of a tau can be a meta's solution, which keeps the alias's
    // spelling.
    parseProgram(prelude + "main = get_same(1)(iF, iF)\n", "List[F]")

    // A quick look guesses t := Int -> Poly from ip, as it does for the type
    // written out, and checks each argument against the guess, which
    // skolemizes Poly. With ic, the arguments' types match the parameter
    // types exactly, so applyViaInst gives t := List[Const[Poly]].
    parseProgram(prelude + "main = same(ip, ip)\n", "Int -> Poly")
    parseProgram(prelude + "main = same(ic, ic)\n", "List[Const[Poly]]")
    parseProgram(prelude + "main = use(ip, p2)\n", "Int -> Poly")
    parseProgram(prelude + "main = use(ip, _ -> y -> y)\n", "Int -> Poly")

    // A quick look commits to a guess no meta can hold, and Const[Poly]
    // names Poly though it is Int (see Infer.Env.metaCanHold). So
    // ic guesses t := List[Const[Poly]], and [1] checks against it.
    // applyViaInst can't take this, since a list literal is not simple.
    // With icc, the alias at the guess's head expands to Int, which a meta
    // can hold, so the general path solves t := Int, as before.
    parseProgram(prelude + "main = use(ic, [1])\n", "List[Const[Poly]]")
    parseProgram(prelude + "main = use(icc, (x -> x)(1))\n", "Int")

    // Const[Hidden] names an exists only in the argument Const drops, so it
    // is Int too, which has none, and it is left to the general path, as
    // before. Committing t := Const[Hidden] would make x an
    // Inv[List[Const[Hidden]]], which no meta can hold, so apply_it would
    // reject the lambda.
    parseProgram(
      prelude + "x = three(ich, z -> z)\nmain = apply_it(_ -> x)\n",
      "Inv[List[Int]]"
    )

    // too monomorphic for Int -> Poly, so these are type errors
    assertTypeErrorsOnly(
      prelude + "(h: Int -> Int -> Int) = _ -> y -> y\nmain = use(ip, h)\n"
    )
    assertTypeErrorsOnly(prelude + "main = use(ip, _ -> y -> y.add(1))\n")

    // A list literal's quick look guesses its item type from ip, and packing
    // into an existential reads its witness off ip's type, as for the type
    // written out (see "an item of a list literal can give it a polytype"
    // and "a term packs into an existential whose witness no meta can
    // hold"). Before #2571, the types written out were rejected.
    List("ip" -> "Int -> Poly", "ipw" -> "Int -> (forall a. a -> a)").foreach {
      case (i, tpe) =>
        parseProgram(prelude + s"main = [$i]\n", s"List[Inv[$tpe]]")
        parseProgram(
          prelude + s"(main: List[Inv[Int -> Poly]]) = [$i]\n",
          "List[Inv[Int -> Poly]]"
        )
        parseProgram(
          prelude + s"(main: exists a. Inv[a]) = $i\n",
          "exists a. Inv[a]"
        )
        parseProgram(
          prelude + s"(main: exists a. Inv[a]) = pack($i)\n",
          "exists a. Inv[a]"
        )
    }
  }

  test("a term packs into an existential whose witness no meta can hold") {
    // Checking a term against an existential makes a meta for each of its
    // variables, and the term's type solves them to its witnesses. A meta
    // can't hold Int -> Poly, so a witness no meta can hold is read off the
    // term's type first (see Infer.quickLookWitnesses).
    val prelude = """#
type Poly = forall a. a -> a
struct Inv[a](get: a, put: a -> Int)
struct BoxE(i: exists a. Inv[a])
def cons(h: t, tl: List[t]) -> List[t]: [h, *tl]
def pack(i: Inv[a]) -> exists b. Inv[b]: i
(p2: Int -> Poly) = _ -> x -> x
(ip: Inv[Int -> Poly]) = Inv(p2, _ -> 0)
(ies: List[exists x. Inv[x]]) = []
(ie: Inv[exists a. (a, a -> Int)]) = Inv((1, x -> x), _ -> 0)
"""
    List(
      "(main: exists a. Inv[a]) = ip" -> "exists a. Inv[a]",
      "(main: exists a. a) = ip" -> "exists a. a",
      "main = BoxE(ip)" -> "BoxE",
      // a quick look guesses t := exists x. Inv[x] from ies, and checks ip
      // against it
      "main = cons(ip, ies)" -> "List[exists x. Inv[x]]",
      // the witness can come from the type a quick look gives an
      // application, here a list literal
      "(main: exists a. List[Inv[a]]) = [ip]" -> "exists a. List[Inv[a]]",
      // or an annotation, where a quick look can't type a tuple of p2,
      // which gives no guess, and ip
      "(main: exists a. (a, Inv[a])) = ((p2, ip): (Int -> Poly, Inv[Int -> Poly]))" ->
        "exists a. (a, Inv[a])",
      // pack reads its type parameter off ie's type
      "(main: exists a. Inv[a]) = pack(ie)" -> "exists a. Inv[a]"
    ).foreach { case (stmt, tpe) =>
      parseProgram(prelude + stmt + "\n", tpe)
    }

    List(
      // the term is checked against the witness: ip is no Inv of a pair
      "(main: exists a. Inv[(a, a)]) = ip",
      // see the annotated tuple above
      "(main: exists a. (a, Inv[a])) = (p2, ip)",
      // A witness with an exists is left to the metas, which can't hold
      // one, since a guess with one can be too big. pack, above, packs ie.
      "(main: exists a. Inv[a]) = ie"
    ).foreach { stmt =>
      assertTypeErrorsOnly(prelude + stmt + "\n")
    }
  }

  test("an item of a list literal can give it a polytype") {
    // A list literal is a nest of NonEmptyList applications, whose item
    // parameter is a bare type parameter. The general path solves it as a
    // meta. ip's type has Int -> Poly under Inv's invariant type argument,
    // so no type a meta can hold is a supertype of it, and the general path
    // fails. A quick look guesses the item type from it instead (see
    // Infer.quickLookPlan). Before #2571, [ip] was a List[Inv[Int -> Poly]]
    // and [ipw] was rejected.
    val prelude = """#
type Poly = forall a. a -> a
struct Inv[a](get: a, put: a -> Int)
struct Tag[a](item: a, f: Int -> Int)
def head_or(xs: List[t], d: t) -> t:
  match xs:
    case [h, *_]: h
    case []: d
def g(f: t -> Int, x: t) -> Inv[t]: Inv(x, f)
def h(f: Poly -> Int) -> Int: f(x -> x)
def y(f: Int -> Int) -> Int: f(0)
(p2: Int -> Poly) = _ -> x -> x
(ip: Inv[Int -> Poly]) = Inv(p2, _ -> 0)
(ipw: Inv[Int -> (forall a. a -> a)]) = Inv(p2, _ -> 0)
(ips: List[Inv[Int -> Poly]]) = [ip]
(ie: Inv[exists a. (a, a -> Int)]) = Inv((1, x -> x), _ -> 0)
(x: (Inv[Int -> Poly], Poly)) = (ip, z -> z)
(pi: forall b. Inv[b -> Poly]) = Inv(_ -> z -> z, _ -> 0)
"""
    val ipT = "Inv[Int -> Poly]"
    val ieT = "Inv[exists a. (a, a -> Int)]"
    List(
      "[ip]" -> s"List[$ipT]",
      "[ip, ip]" -> s"List[$ipT]",
      // The guesses agree up to aliases. The one from the tail comes first,
      // since the tail's parameter type, List[a], is not a bare type
      // parameter, so the last item's spelling is the list's.
      "[ip, ipw]" -> "List[Inv[Int -> (forall a. a -> a)]]",
      "[ipw, ip]" -> s"List[$ipT]",
      "[*ips, ip]" -> s"List[$ipT]",
      // any bare type parameter, as a struct's or a tuple's, where an
      // argument is a lambda, so applyViaInst can't take it
      "Tag(ip, x -> x)" -> s"Tag[$ipT]",
      "(ip, x -> x)" -> s"forall a. ($ipT, a -> a)",
      // nor does the general path unpack an exists under an invariant type
      // argument
      "[ie]" -> s"List[$ieT]",
      // a lower bound from a place under a type constructor is a guess for
      // the same reason: Inv(p2, _ -> 0) is not simple, so applyViaInst
      // can't take this
      "head_or(ips, Inv(p2, _ -> 0))" -> ipT,
      // Int -> Poly is a polytype only at a covariant place, which the
      // general path instantiates, so there is no guess
      "[p2]" -> "forall a. List[Int -> a -> a]",
      // An application's type is not a guess: the type a quick look gives
      // g(h, y) is Inv[Poly -> Int], with t := Poly -> Int from h, but the
      // general path finds Inv[(Int -> Int) -> Int], as it did before bare
      // type parameters gave guesses.
      "[g(h, y)]" -> "List[Inv[(Int -> Int) -> Int]]",
      // so an application of a polytype needs an annotation
      s"[([ip]: List[$ipT])]" -> s"List[List[$ipT]]",
      // as does an item with a quantifier outside an invariant place, which
      // the check of each item would skolemize again (see
      // Infer.Env.polytypeOnlyAtInvariantPlaces)
      s"([x]: List[($ipT, Poly)])" -> s"List[($ipT, Poly)]",
      "([pi]: List[forall b. Inv[b -> Poly]])" ->
        "List[forall b. Inv[b -> Poly]]"
    ).foreach { case (main, tpe) =>
      parseProgram(prelude + s"main = $main\n", tpe)
    }

    // Annotated, it checks too. The general path's typed tree for this
    // fails TypeValidator, as it did before bare type parameters gave
    // guesses, so this only checks inference.
    checkEnvExpr(
      prelude + "(main: List[Inv[(Int -> Int) -> Int]]) = [g(h, y)]\n"
    )((_, lets) => assert(lets.nonEmpty))

    List(
      // p2 is checked against the guess, Inv[Int -> Poly]
      "[ip, p2]",
      // see the annotated lists above
      "[[ip]]",
      "[x]",
      "[pi]"
    ).foreach { main =>
      assertTypeErrorsOnly(prelude + s"main = $main\n")
    }

    // The check of each item's application fails at "s". Below the first,
    // each is left to checkApplyDom, which makes the quick look's guess, so
    // none falls back and checks the items after it again (see
    // Infer.quickLookOrElse, and LongListLiteralTest for 10,000 items).
    val items = List.fill(200)("ip").mkString(", ")
    assertTypeErrorsOnly(prelude + s"main = [$items, \"s\"]\n")
  }

  test(
    "a meta of a higher kind is never solved to a quantified type lambda"
  ) {
    // Wrap, given no argument, has kind * -> * and is the type lambda
    // λa. forall b. b -> a, so a meta of that kind can't hold it (see
    // Infer.Env.isTauThroughAliases). K[Poly0] is λb. b, but it names
    // Poly0, so it can't either, as for Const[Poly] at kind *.
    val prelude = """#
type Wrap[a] = forall b. b -> a
type K[a, b] = b
type Const[a] = Int
type Poly0 = forall a. a -> a
struct Inv[a](get: a, put: a -> Int)
struct InvF[f: * -> *](get: f[Int], put: f[Int] -> Int)
struct CoF[f](get: f[Int])
def sameF[f: * -> *](i: InvF[f], _: InvF[f]) -> f[Int]:
  match i:
    case InvF(g, _): g
def get_sameF[f: * -> *](_: Int) -> ((InvF[f], InvF[f]) -> f[Int]): sameF
def useF[f: * -> *](i: InvF[f], g: f[Int]) -> f[Int]:
  match i:
    case InvF(_, _): g
external def mk[g: * -> *](i: InvF[g], f: Int -> Int) -> Inv[g[Poly0]]
(iw: InvF[Wrap]) = InvF(_ -> 1, _ -> 0)
(ik: InvF[K[Poly0]]) = InvF(1, _ -> 0)
(ic: InvF[Const]) = InvF(1, _ -> 0)
(cw: CoF[Wrap]) = CoF(_ -> 1)
"""
    // Through unifyRho, where an invariant type argument is unified. As at
    // kind *, naming sameF, or annotating get_sameF(1) with its type, lets
    // applyViaInst read f off the arguments' types instead.
    val annotatedHead =
      "(get_sameF(1): forall f: * -> *. (InvF[f], InvF[f]) -> f[Int])"
    List("iw" -> "forall a. a -> Int", "ik" -> "K[Poly0, Int]").foreach {
      case (i, tpe) =>
        assertTypeErrorsOnly(prelude + s"main = get_sameF(1)($i, $i)\n")
        parseProgram(prelude + s"main = sameF($i, $i)\n", tpe)
        parseProgram(prelude + s"main = $annotatedHead($i, $i)\n", tpe)
    }

    // A lambda is not simple, so applyViaInst can't take this, and a quick
    // look reads f := Wrap off iw's type. No meta can hold Wrap, so the
    // quick look commits to it and checks the lambda against Wrap[Int].
    parseProgram(prelude + "main = useF(iw, _ -> 1)\n", "forall a. a -> Int")

    // mk(ic, x -> x) is an Inv[?g[Poly0]], with ?g solved to Const from ic.
    // ?g[Poly0] names Poly0, so it is no meta's solution, though it is Int.
    // Before #2571, the list was a List[Inv[Const[Poly0]]], and annotated
    // with that type, it checks.
    assertTypeErrorsOnly(prelude + "main = [mk(ic, x -> x)]\n")
    parseProgram(
      prelude + "(main: List[Inv[Const[Poly0]]]) = [mk(ic, x -> x)]\n",
      "List[Inv[Const[Poly0]]]"
    )

    // through unifyTau: CoF's kind is inferred as +(* -> *) -> *, so CoF is
    // covariant in f, and subsCheckRho2 compares Wrap, a leaf, with the
    // list's element meta there. (CoF[f: +* -> *] would be invariant in f,
    // a constructor of covariant kind, and go through unifyRho instead.)
    assertTypeErrorsOnly(prelude + "main = [cw]\n")
    parseProgram(
      prelude + "(main: List[CoF[Wrap]]) = [cw]\n",
      "List[CoF[Wrap]]"
    )
  }

  test("a meta's solution is checked without expanding its aliases") {
    // Each alias squares the size of the one before, so P64[Int] has 2^32
    // leaves once every alias in it is expanded. Checking t's solution looks
    // at each alias's body once (see Infer.Env.isTauThroughAliases), so this
    // is as quick as it was before #2571. t is solved to P64[Int] with only
    // the alias at its root expanded. This only infers the program:
    // parseProgram also validates its types, which expands every alias.
    val program = """#
type P2[a] = (a, a)
type P4[a] = P2[P2[a]]
type P8[a] = P4[P4[a]]
type P16[a] = P8[P8[a]]
type P32[a] = P16[P16[a]]
type P64[a] = P32[P32[a]]
struct Inv[a](get: a, put: a -> Int)
def one(i: Inv[t]) -> t:
  match i:
    case Inv(g, _): g
def get_one(_: Int) -> (Inv[t] -> t): one
external def inv64(i: Int) -> Inv[P64[Int]]
main = get_one(1)(inv64(1))
"""
    val stmts = Parser.unsafeParse(Statement.parser, program)
    Package.inferBody(testPackage, predefResolvedImport :: Nil, stmts) match {
      case Ior.Right(prog) =>
        val tpe = prog.lets.last._3.getType
        val half = "P2[P4[P8[P16[P32[Int]]]]]"
        assert(tpe.sameAs(typeFrom(s"($half, $half)")), tpe.toString)
      case other =>
        fail(s"expected a well-typed program, found: $other")
    }
  }

  test("a quick look's guesses are checked without expanding their aliases") {
    // As above, P64[Int] has 2^32 leaves once every alias in it is
    // expanded. A quick look commits to a guess for a type parameter, or to
    // a witness, without expanding one: one(inv64(1)) guesses
    // t := P64[Int], which a meta can hold, so it is left to the general
    // path, and (Poly, P64[Int]), which none can hold, is the item type of
    // [xp] and the witness for invp64(1). Checking invp64(1) against an
    // annotation walks no place of its type without a type parameter (see
    // Infer.quickLookGuesses). This only infers each program, as above.
    val prelude = """#
type P2[a] = (a, a)
type P4[a] = P2[P2[a]]
type P8[a] = P4[P4[a]]
type P16[a] = P8[P8[a]]
type P32[a] = P16[P16[a]]
type P64[a] = P32[P32[a]]
type Poly = forall a. a -> a
struct Inv[a](get: a, put: a -> Int)
def one(i: Inv[t]) -> t:
  match i:
    case Inv(g, _): g
external def inv64(i: Int) -> Inv[P64[Int]]
external def invp64(i: Int) -> Inv[(Poly, P64[Int])]
"""
    List(
      "main = one(inv64(1))",
      "(xp: Inv[(Poly, P64[Int])]) = invp64(1)\nmain = [xp]",
      "(main: exists a. Inv[a]) = invp64(1)"
    ).foreach { stmt =>
      val stmts = Parser.unsafeParse(Statement.parser, prelude + stmt + "\n")
      Package.inferBody(testPackage, predefResolvedImport :: Nil, stmts) match {
        case Ior.Right(_) => ()
        case other        =>
          fail(s"expected $stmt to be well-typed, found: $other")
      }
    }
  }

  test("a meta is never solved to an existential type") {
    // Inv's parameter is invariant, so checking ie against Inv[t] would solve
    // t to exists a. (a, a -> Int) if a tau could have an exists. Packing
    // makes p's type a subtype of that type but not the reverse, so whether
    // use accepted p would then depend on whether ie or p were checked first.
    // A tau has no quantifier, so t is never solved to an existential.
    // Instead a quick look reads t := exists a. (a, a -> Int) off ie's type
    // before it checks either argument, so both orders check, and p is
    // packed, as for an Inv of a forall type.
    val prelude = """#
struct Inv[a](get: a, put: a -> Int)
def use(i: Inv[t], g: t) -> t:
  match i:
    case Inv(_, _): g
def use2(g: t, i: Inv[t]) -> t:
  match i:
    case Inv(_, _): g
def useE(i: Inv[exists a. (a, a -> Int)], g: exists a. (a, a -> Int)) -> exists a. (a, a -> Int):
  match i:
    case Inv(_, _): g
(ie: Inv[exists a. (a, a -> Int)]) = Inv((1, x -> x), _ -> 0)
(p: (Int, Int -> Int)) = (1, x -> x)
(e: exists a. (a, a -> Int)) = p
"""
    // with the type written out, p and e are each packed
    parseProgram(prelude + "main = useE(ie, p)\n", "exists a. (a, a -> Int)")
    parseProgram(prelude + "main = useE(ie, e)\n", "exists a. (a, a -> Int)")

    List("use(ie, p)", "use(ie, e)", "use2(p, ie)", "use2(e, ie)").foreach {
      main =>
        parseProgram(prelude + s"main = $main\n", "exists a. (a, a -> Int)")
    }

    // When the exists hides only a phantom type, Inv still forces t to it,
    // and Ph(2) packs into it.
    val phantom = prelude + """struct Ph[a](i: Int)
(iph: Inv[exists a. Ph[a]]) = Inv(Ph(1), _ -> 0)
"""
    parseProgram(phantom + "main = use(iph, Ph(2))\n", "exists a. Ph[a]")
    // Without a quick look, which can't see the type of a lambda's
    // argument, t is solved to a tau that each way of comparing it with the
    // exists accepts: unpacking gives a skolem that is never compared, so it
    // does not escape into t.
    parseProgram(
      phantom + "main = (i -> use(i, Ph(2)))(iph)\n",
      "forall a. Ph[a]"
    )

    // the same holds for a forall in the type argument
    val withForAll = prelude + """(id: forall a. a -> a) = x -> x
(ifa: Inv[Int -> (forall a. a -> a)]) = Inv(_ -> id, _ -> 0)
"""
    parseProgram(
      withForAll + "main = use(ifa, _ -> id)\n",
      "Int -> (forall a. a -> a)"
    )
  }

  test("ill-typed uses of an alias of a forall type are type errors") {
    assertTypeErrorsOnly(
      """#
type Poly = forall a. a -> a
(id: Poly) = _ -> 1
"""
    )
    assertTypeErrorsOnly(
      """#
type Poly = forall a. a -> a
def app(f: Poly) -> Int: f(1)
main = app(_ -> 1)
"""
    )
    assertTypeErrorsOnly(
      """#
type Poly = forall a. a -> a
def app(f: Poly) -> Int: f("s")
"""
    )
    assertTypeErrorsOnly(
      """#
type Poly = forall a. a -> a
type Q = Int -> Poly
(g: Q) = x -> _ -> x
"""
    )
  }

  // The definitions the quick look tests share (see Infer.quickLookApply).
  private val quickLookPrelude = """#
enum Option:
  None
  Some(a)
struct Inv[a](get: a, put: a -> Int)
def use(i: Inv[t], g: t) -> t:
  match i:
    case Inv(_, _): g
def use2(g: t, i: Inv[t]) -> t:
  match i:
    case Inv(_, _): g
def head_or(xs: List[t], d: t) -> t:
  match xs:
    case [h, *_]: h
    case []: d
def cons(h: t, tl: List[t]) -> List[t]: [h, *tl]
def single(x: t) -> List[t]: [x]
def first(xs: List[t]) -> Option[t]:
  match xs:
    case [h, *_]: Some(h)
    case []: None
def apply_to(f: t -> Int, x: t) -> Int: f(x)
(id: forall a. a -> a) = x -> x
(ids: List[forall a. a -> a]) = []
(ie: Inv[exists a. (a, a -> Int)]) = Inv((1, x -> x), _ -> 0)
(p: (Int, Int -> Int)) = (1, x -> x)
(e: exists a. (a, a -> Int)) = p
(es: List[exists a. (a, a -> Int)]) = [p]
(ef: (exists a. (a, a -> Int)) -> Int) = _ -> 0
(idf: Int -> (forall a. a -> a)) = _ -> id
(ifa: Inv[Int -> (forall a. a -> a)]) = Inv(idf, _ -> 0)
(inc: Int -> Int) = x -> x.add(1)
type Hidden = exists a. (a, a -> Int)
(ih: Inv[Hidden]) = Inv((1, x -> x), _ -> 0)
(eh: Hidden) = p
"""

  private val existsE = "exists a. (a, a -> Int)"

  // each main, with the type it should get
  private def assertQuickLookTypes(rows: (String, String)*): Unit =
    rows.foreach { case (main, tpe) =>
      parseProgram(quickLookPrelude + s"main = $main\n", tpe)
    }

  test("an application guesses a type parameter from an argument's type") {
    // the existential is the type argument of List, Inv or a function
    // type, so it is the type parameter, and the other argument has it
    assertQuickLookTypes(
      "use(ie, e)" -> existsE,
      "use2(e, ie)" -> existsE,
      "cons(e, es)" -> s"List[$existsE]",
      "[e, *es]" -> s"List[$existsE]",
      "head_or(es, e)" -> existsE,
      "apply_to(ef, e)" -> "Int"
    )
  }

  test("an application packs an argument into the existential it guesses") {
    // the order of the arguments does not matter
    assertQuickLookTypes(
      "use(ie, p)" -> existsE,
      "use2(p, ie)" -> existsE,
      "cons(p, es)" -> s"List[$existsE]",
      "cons((1, x -> x), es)" -> s"List[$existsE]",
      "[p, *es]" -> s"List[$existsE]",
      "head_or(es, p)" -> existsE,
      "head_or(es, (1, x -> x))" -> existsE,
      "apply_to(ef, p)" -> "Int"
    )

    // a guess can come from the type a nested application is guessed to
    // have, as a list literal is one
    assertQuickLookTypes(
      "cons(p, cons(e, es))" -> s"List[$existsE]",
      "cons(p, cons(p, es))" -> s"List[$existsE]",
      "[p, e, p, *es]" -> s"List[$existsE]"
    )

    // or have, when the function has no type parameters
    parseProgram(
      quickLookPrelude + s"""def mk_es(_: Int) -> List[$existsE]: es
main = cons(p, mk_es(1))
""",
      s"List[$existsE]"
    )

    // or from the type an annotation gives
    assertQuickLookTypes(
      s"cons(p, ([p]: List[$existsE]))" -> s"List[$existsE]"
    )
  }

  test("a place under a phantom type argument is not a guess") {
    // Ph[Int] says nothing about t, so it does not disagree with es
    parseProgram(
      quickLookPrelude + """struct Ph[a](i: Int)
def pick(_: Ph[t], xs: List[t]) -> List[t]: xs
(pi: Ph[Int]) = Ph(1)
main = pick(pi, es)
""",
      s"List[$existsE]"
    )
  }

  test(
    "an application guesses a forall type under an invariant type argument"
  ) {
    val idfT = "Int -> (forall a. a -> a)"
    assertQuickLookTypes(
      "use(ifa, idf)" -> idfT,
      "use(ifa, _ -> id)" -> idfT,
      "use2(_ -> id, ifa)" -> idfT
    )
  }

  test("an application's guess sees through an alias of an existential") {
    assertQuickLookTypes(
      "use(ih, eh)" -> "Hidden",
      "use(ih, e)" -> "Hidden",
      "use(ie, eh)" -> existsE,
      "use(ih, p)" -> "Hidden",
      // a bare type parameter unpacks the argument and packs the result,
      // whichever way the argument's type is spelled
      "single(eh)" -> "exists a. List[(a, a -> Int)]",
      "Some(eh)" -> "exists a. Option[(a, a -> Int)]"
    )
  }

  test("an application's guess uses the type it is checked against") {
    assertQuickLookTypes(
      s"(cons(p, es): List[$existsE])" -> s"List[$existsE]",
      s"(use2(p, ie): $existsE)" -> existsE,
      s"(head_or(es, p): $existsE)" -> existsE,
      s"(Some(p): Option[$existsE])" -> s"Option[$existsE]"
    )

    // checked against a type with an existential at its root, the
    // application is checked as a sigma type, and the quick look happens
    // once the existential is opened
    List(
      s"f: Int -> $existsE = _ -> use(ie, p)" -> s"Int -> $existsE",
      s"f: Int -> $existsE = _ -> head_or(es, p)" -> s"Int -> $existsE",
      "f: Int -> Hidden = _ -> use(ie, p)" -> "Int -> Hidden",
      s"main = (use(ie, p): $existsE)" -> existsE,
      "main = (use(ie, p): Hidden)" -> "Hidden"
    ).foreach { case (stmt, tpe) =>
      parseProgram(quickLookPrelude + stmt + "\n", tpe)
    }

    // an annotation that solves no type parameter: the quick look still
    // reads t off the arguments, as it does without the annotation
    val consume = quickLookPrelude + "def consume(_: Inv[t], _: t) -> Int: 0\n"
    List(
      "consume(ifa, idf)",
      "(consume(ifa, idf): Int)",
      "consume(ie, p)",
      "(consume(ie, p): Int)"
    ).foreach { main =>
      parseProgram(consume + s"main = $main\n", "Int")
    }
  }

  test("an application keeps the types it had without a quick look") {
    assertQuickLookTypes(
      // a bare type parameter gets the tighter type the general path gives
      "single(e)" -> "exists a. List[(a, a -> Int)]",
      "Some(e)" -> "exists a. Option[(a, a -> Int)]",
      "(e, e)" -> "exists a, b. ((a, a -> Int), (b, b -> Int))",
      // applyViaInst matches these exactly
      "first(es)" -> s"Option[$existsE]",
      "first(ids)" -> "Option[forall a. a -> a]",
      // a forall that only bounds t from below is not a guess
      "cons(id, ids)" -> "forall a. List[a -> a]",
      "cons(x -> x, ids)" -> "forall a. List[a -> a]",
      "single(id)" -> "forall a. List[a -> a]",
      "cons(inc, ids)" -> "List[Int -> Int]",
      "[inc, *ids]" -> "List[Int -> Int]",
      "head_or(ids, inc)" -> "Int -> Int"
    )
  }

  test("an application's guess does not accept an ill-typed argument") {
    // the check fails, and so does the general path it falls back to
    List(
      "use(ie, \"s\")",
      "use2(_ -> 1, ie)",
      "use(ifa, inc)",
      "cons(\"s\", es)",
      "head_or(es, 1)",
      "cons(p, cons(\"s\", es))",
      "apply_to(ef, \"s\")",
      // a literal's type gives no guess for List[t]
      "head_or(1, p)",
      // concat's two List[t] give guesses for t that disagree, so there is
      // no quick look
      "[*es, *ids]"
    ).foreach { main =>
      assertTypeErrorsOnly(quickLookPrelude + s"main = $main\n")
    }
  }

  test("an application falls back to the general path when its guess fails") {
    // ef's type guesses t := exists a. (a, a -> Int), an upper bound, but
    // the second argument needs t := (Int, Int -> Int), which the general
    // path finds from it. The quick look can't see the type of an
    // application of a lambda.
    val prelude = quickLookPrelude + """
def both(f: t -> Int, g: t -> Int) -> (t -> Int, t -> Int): (f, g)
(fp: ((Int, Int -> Int)) -> Int) = _ -> 1
"""
    val fpT = "((Int, Int -> Int)) -> Int"
    List("both(ef, (x -> x)(fp))", "both((x -> x)(fp), ef)").foreach { main =>
      parseProgram(prelude + s"main = $main\n", s"($fpT, $fpT)")
    }

    // Checked against an existential type, the application is checked as a
    // sigma type and comes back to the quick look with the existential
    // opened, where it falls back to the general path, as without a quick
    // look. Check the certificates produced by that path as well.
    val pair = "exists c. (c -> Int, c -> Int)"
    List(
      s"main = (both(ef, (x -> x)(fp)): $pair)" -> pair,
      s"f: Unit -> $pair = _ -> both(ef, (x -> x)(fp))" -> s"() -> $pair"
    ).foreach { case (stmt, result) =>
      parseProgram(prelude + stmt + "\n", result)
    }
  }

  test(
    "a quick look reads the type of a lambda whose parameters are annotated"
  ) {
    assertQuickLookTypes(
      // t := exists a. (a, a -> Int), which p packs into
      s"apply_to((y: $existsE) -> ef(y), p)" -> "Int",
      // t := forall a. a -> a, which a meta can't hold
      "apply_to((g: forall a. a -> a) -> g(1).add(1), id)" -> "Int"
    )
  }

  test("nested applications whose quick looks fail take polynomial time") {
    // Each head_or guesses t := exists a. (a, a -> Int) from es. With a
    // fallback at each level the time would double with each level, so
    // this would not finish.
    def nest(leaf: String): String =
      (1 to 30).foldLeft(leaf)((acc, _) => s"head_or(es, $acc)")
    assertTypeErrorsOnly(quickLookPrelude + s"main = ${nest("\"s\"")}\n")
    parseProgram(quickLookPrelude + s"main = ${nest("p")}\n", existsE)
  }

  test("an application checkApplyDom would guess the same way goes to it") {
    // Each NonEmptyList application of a list literal checked against a
    // list type, the outermost one, or those below the first item of an
    // unannotated literal, is checked against the list's type. The quick
    // look guesses the item type from it, and checkApplyDom gets the same
    // type by matching the result type with it, and makes the same checks.
    // So the application goes to checkApplyDom, which has no fallback that
    // checks the rest of the list again (see Infer.quickLookOrElse). The
    // types and typed trees stay valid. LongListLiteralTest checks that
    // such lists with 10,000 items and a bad last one fail quickly.
    val ifaT = "Inv[Int -> (forall a. a -> a)]"
    List(
      s"(main: List[$ifaT]) = [ifa, ifa, ifa]" -> s"List[$ifaT]",
      "main = [ifa, ifa, ifa]" -> s"List[$ifaT]",
      s"(main: List[$existsE]) = [p, p, p]" -> s"List[$existsE]",
      s"(main: List[$existsE]) = [p, e, *es]" -> s"List[$existsE]",
      // cons's guesses, from es and the annotation, are the same too
      s"(main: List[$existsE]) = cons(p, es)" -> s"List[$existsE]"
    ).foreach { case (stmt, tpe) =>
      parseProgram(quickLookPrelude + stmt + "\n", tpe)
    }

    List(
      s"(main: List[$ifaT]) = [ifa, ifa, \"s\"]",
      "main = [ifa, ifa, \"s\"]",
      s"(main: List[$existsE]) = [p, p, \"s\"]",
      s"(main: List[$existsE]) = cons(\"s\", es)"
    ).foreach { stmt =>
      assertTypeErrorsOnly(quickLookPrelude + stmt + "\n")
    }
  }

  test("nested annotated arguments are checked once") {
    // applyViaInst leaves each use to the quick look before it checks the
    // annotated argument. Checking it there too would make this take time
    // exponential in its depth: about 2.4 times longer for each level, so
    // more than munit's 30 second timeout here.
    val nest = (1 to 16).foldLeft("p")((acc, _) => s"use(ie, ($acc: $existsE))")
    parseProgram(quickLookPrelude + s"main = $nest\n", existsE)
  }

  test("nested match branches whose checks fail take polynomial time") {
    // Each branch's check fails and is retried to explain the error, around
    // a quick look that fails and falls back. Retries don't nest (see
    // Infer.RetryScope). If they did, each level would take about twice as
    // long, so this would take more than munit's 30 second timeout.
    val nest = (1 to 18).foldLeft("head_or(es, \"s\")") { (acc, _) =>
      s"(head_or(es, $acc) if True else p)"
    }
    assertTypeErrorsOnly(quickLookPrelude + s"main = $nest\n")
  }
}
