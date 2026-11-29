package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.rankn.{Type, TypeAlias, TypeEnv}
import Identifier.Constructor
import scala.collection.immutable.SortedMap

class TestUtilsTypeValidationTest extends munit.FunSuite {
  private val tag = ()

  private def renderErrors(
      res: cats.data.ValidatedNec[TestUtils.TypeValidationError, Unit]
  ): String =
    res.fold(_.toNonEmptyList.toList.map(_.toString).mkString("\n"), _ => "")

  test("validateTypes accepts NamedChar bindings from string patterns") {
    val input = Identifier.Name("input")
    val ch = Identifier.Name("ch")

    val scrutinee = TypedExpr.Local(input, Type.StrType, tag)
    val pattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(
        Pattern.StrPat(NonEmptyList.one(Pattern.StrPart.NamedChar(ch))),
        Type.StrType
      )
    val body = TypedExpr.Local(ch, Type.CharType, tag)
    val te = TypedExpr.Match(
      scrutinee,
      NonEmptyList.one(TypedExpr.Branch(pattern, None, body)(using Region.empty)),
      tag
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(scrutinee -> Type.StrType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes rejects mismatched NamedChar binding type") {
    val input = Identifier.Name("input")
    val ch = Identifier.Name("ch")

    val scrutinee = TypedExpr.Local(input, Type.StrType, tag)
    val pattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(
        Pattern.StrPat(NonEmptyList.one(Pattern.StrPart.NamedChar(ch))),
        Type.StrType
      )
    val body = TypedExpr.Local(ch, Type.StrType, tag)
    val te = TypedExpr.Match(
      scrutinee,
      NonEmptyList.one(TypedExpr.Branch(pattern, None, body)(using Region.empty)),
      tag
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(scrutinee -> Type.StrType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("local type mismatch"), err)
  }

  test("validateTypes rejects application argument type mismatch") {
    val fnName = Identifier.Name("f")
    val fnType = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    val fn = TypedExpr.Local(fnName, fnType, tag)
    val badArg = TypedExpr.Literal(Lit.Str("x"), Type.StrType, tag)
    val te = TypedExpr.App(fn, NonEmptyList.one(badArg), Type.IntType, tag)

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(
      err.contains("application type mismatch") || err.contains(
        "app arg type mismatch"
      ),
      err
    )
  }

  test("validateTypes accepts application with scoped generic bound type") {
    val a = Type.Var.Bound("a")
    val fnName = Identifier.Name("f")
    val argName = Identifier.Name("x")

    val aType = Type.TyVar(a)
    val fnType = Type.Fun(NonEmptyList.one(aType), aType)
    val fn = TypedExpr.Local(fnName, fnType, tag)
    val arg = TypedExpr.Local(argName, aType, tag)
    val app = TypedExpr.App(fn, NonEmptyList.one(arg), aType, tag)
    val te = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      app
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType, arg -> aType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    assert(res.isValid, renderErrors(res))
  }

  // `ap: (Int -> Int -> forall b. b -> b) -> String` applied to `k: argType`
  private def validateNestedForallResultArg(argType: Type) = {
    val b = Type.Var.Bound("b")
    val bType = Type.TyVar(b)
    val paramType = Type.Fun(
      NonEmptyList.one(Type.IntType),
      Type.Fun(
        NonEmptyList.one(Type.IntType),
        Type.forAll(
          List(b -> Kind.Type),
          Type.Fun(NonEmptyList.one(bType), bType)
        )
      )
    )
    val fnType = Type.Fun(NonEmptyList.one(paramType), Type.StrType)
    val fn = TypedExpr.Local(Identifier.Name("ap"), fnType, tag)
    val arg = TypedExpr.Local(Identifier.Name("k"), argType, tag)
    val te = TypedExpr.App(fn, NonEmptyList.one(arg), Type.StrType, tag)

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType, arg -> argType)
    TestUtils.validateTypes(te, names, TypeEnv.empty)
  }

  test("validateTypes accepts a weak-prenex arg for a nested forall result") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val argType = Type.forAll(
      List(a -> Kind.Type),
      Type.Fun(
        NonEmptyList.one(Type.IntType),
        Type.Fun(
          NonEmptyList.one(Type.IntType),
          Type.Fun(NonEmptyList.one(aType), aType)
        )
      )
    )
    val res = validateNestedForallResultArg(argType)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes rejects a less polymorphic arg for a nested forall result") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val argType = Type.forAll(
      List(a -> Kind.Type),
      Type.Fun(
        NonEmptyList.one(Type.IntType),
        Type.Fun(
          NonEmptyList.one(Type.IntType),
          Type.Fun(NonEmptyList.one(aType), Type.IntType)
        )
      )
    )
    val res = validateNestedForallResultArg(argType)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("app arg type mismatch"), err)
  }

  // `ap: paramType -> String` applied to `k: argType`
  private def validateArg(paramType: Type, argType: Type) = {
    val fnType = Type.Fun(NonEmptyList.one(paramType), Type.StrType)
    val fn = TypedExpr.Local(Identifier.Name("ap"), fnType, tag)
    val arg = TypedExpr.Local(Identifier.Name("k"), argType, tag)
    val te = TypedExpr.App(fn, NonEmptyList.one(arg), Type.StrType, tag)

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType, arg -> argType)
    TestUtils.validateTypes(te, names, TypeEnv.empty)
  }

  private def intToIntTo(res: Type): Type =
    Type.Fun(
      NonEmptyList.one(Type.IntType),
      Type.Fun(NonEmptyList.one(Type.IntType), res)
    )

  test("validateTypes accepts a weak-prenex arg for a nested exists result") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    // Int -> Int -> exists b. List[b]
    val paramType = intToIntTo(
      Type.exists(
        List(b -> Kind.Type),
        Type.apply1(Type.ListType, Type.TyVar(b))
      )
    )
    // exists a. Int -> Int -> List[a]
    val argType = Type.exists(
      List(a -> Kind.Type),
      intToIntTo(Type.apply1(Type.ListType, Type.TyVar(a)))
    )
    val res = validateArg(paramType, argType)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes does not choose a nested existential in an arg") {
    val a = Type.Var.Bound("a")
    // Int -> Int -> List[Int]
    val paramType = intToIntTo(Type.apply1(Type.ListType, Type.IntType))
    // Int -> Int -> exists a. List[a]
    val argType = intToIntTo(
      Type.exists(
        List(a -> Kind.Type),
        Type.apply1(Type.ListType, Type.TyVar(a))
      )
    )
    val res = validateArg(paramType, argType)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("app arg type mismatch"), err)
  }

  private given Ordering[Type.Var.Bound] =
    Type.Var.Bound.orderBound.toOrdering

  private def fn1(arg: Type, res: Type): Type =
    Type.Fun(NonEmptyList.one(arg), res)

  test("validateTypes rejects a monomorphic arg where a polymorphic one is expected") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    // forall a. a -> a
    val paramType = Type.forAll(List(a -> Kind.Type), fn1(aType, aType))
    val res = validateArg(paramType, fn1(Type.IntType, Type.IntType))
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("app arg type mismatch"), err)
  }

  test("validateTypes rejects a monomorphic arg for a nested forall result") {
    val res = validateNestedForallResultArg(
      intToIntTo(fn1(Type.IntType, Type.IntType))
    )
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("app arg type mismatch"), err)
  }

  test("validateTypes accepts a polymorphic arg where a monomorphic one is expected") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val argType = Type.forAll(List(a -> Kind.Type), fn1(aType, aType))
    val res = validateArg(fn1(Type.IntType, Type.IntType), argType)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes accepts an arg whose type the param's existential hides") {
    val a = Type.Var.Bound("a")
    val listInt = Type.apply1(Type.ListType, Type.IntType)
    val existsList =
      Type.exists(
        List(a -> Kind.Type),
        Type.apply1(Type.ListType, Type.TyVar(a))
      )
    val res = validateArg(existsList, listInt)
    assert(res.isValid, renderErrors(res))

    // but an existential arg can't be passed where its witness is expected
    val back = validateArg(listInt, existsList)
    val err = renderErrors(back)
    assert(back.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("app arg type mismatch"), err)
  }

  // `f: forall t. (t, t) -> String` applied to `x: arg0Type` and `y: arg1Type`
  private def validateTwoArgGenericApp(arg0Type: Type, arg1Type: Type) = {
    val t = Type.Var.Bound("t")
    val tType = Type.TyVar(t)
    val fnType = Type.forAll(
      List(t -> Kind.Type),
      Type.Fun(NonEmptyList.of(tType, tType), Type.StrType)
    )
    val fn = TypedExpr.Local(Identifier.Name("f"), fnType, tag)
    val arg0 = TypedExpr.Local(Identifier.Name("x"), arg0Type, tag)
    val arg1 = TypedExpr.Local(Identifier.Name("y"), arg1Type, tag)
    val te = TypedExpr.App(fn, NonEmptyList.of(arg0, arg1), Type.StrType, tag)
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType, arg0 -> arg0Type, arg1 -> arg1Type)
    TestUtils.validateTypes(te, names, TypeEnv.empty)
  }

  test("validateTypes solves a function's type parameter from its args") {
    val ok = validateTwoArgGenericApp(Type.IntType, Type.IntType)
    assert(ok.isValid, renderErrors(ok))

    val bad = validateTwoArgGenericApp(Type.IntType, Type.StrType)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("app arg type mismatch"), err)
  }

  private val polyIdType: Type = {
    val a = Type.Var.Bound("a")
    Type.forAll(List(a -> Kind.Type), fn1(Type.TyVar(a), Type.TyVar(a)))
  }
  private val intToInt: Type = fn1(Type.IntType, Type.IntType)

  // a reference with type `refType` to a local bound with type `boundType`
  private def validateLocalRef(boundType: Type, refType: Type) = {
    val name = Identifier.Name("f")
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(TypedExpr.Local(name, boundType, tag) -> boundType)
    TestUtils.validateTypes(TypedExpr.Local(name, refType, tag), names, TypeEnv.empty)
  }

  test("validateTypes checks a local's binding type fits its reference") {
    val ok = validateLocalRef(boundType = polyIdType, refType = intToInt)
    assert(ok.isValid, renderErrors(ok))

    val bad = validateLocalRef(boundType = intToInt, refType = polyIdType)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("local type mismatch"), err)
  }

  // a reference with type `refType` to a global defined with type `defType`
  private def validateGlobalRef(defType: Type, refType: Type) = {
    val pack = PackageName.parts("TypeValidatorTest")
    val name = Identifier.Name("f")
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(TypedExpr.Global(pack, name, defType, tag) -> defType)
    TestUtils.validateTypes(
      TypedExpr.Global(pack, name, refType, tag),
      names,
      TypeEnv.empty
    )
  }

  test("validateTypes checks a global's type fits its reference") {
    val ok = validateGlobalRef(defType = polyIdType, refType = intToInt)
    assert(ok.isValid, renderErrors(ok))

    val bad = validateGlobalRef(defType = intToInt, refType = polyIdType)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("global type mismatch"), err)
  }

  // a match whose branches return locals of `branch0Type` and `branch1Type`,
  // so the match has type `branch0Type`
  private def validateTwoBranchMatch(branch0Type: Type, branch1Type: Type) = {
    val scrutinee = TypedExpr.Local(Identifier.Name("x"), Type.IntType, tag)
    val body0 = TypedExpr.Local(Identifier.Name("p"), branch0Type, tag)
    val body1 = TypedExpr.Local(Identifier.Name("q"), branch1Type, tag)
    val te = TypedExpr.Match(
      scrutinee,
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.WildCard, None, body0)(using Region.empty),
        TypedExpr.Branch(Pattern.WildCard, None, body1)(using Region.empty)
      ),
      tag
    )
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(
        scrutinee -> Type.IntType,
        body0 -> branch0Type,
        body1 -> branch1Type
      )
    TestUtils.validateTypes(te, names, TypeEnv.empty)
  }

  test("validateTypes checks each branch's type fits the match's type") {
    val ok = validateTwoBranchMatch(intToInt, polyIdType)
    assert(ok.isValid, renderErrors(ok))

    val bad = validateTwoBranchMatch(polyIdType, intToInt)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("branch result type mismatch"), err)
  }

  test("validateTypes rejects a monomorphic recur arg for a polymorphic loop arg") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val polyId = Type.forAll(List(a -> Kind.Type), fn1(aType, aType))
    val intToInt = fn1(Type.IntType, Type.IntType)
    val seed = TypedExpr.Local(Identifier.Name("seed"), polyId, tag)
    val step = TypedExpr.Local(Identifier.Name("step"), intToInt, tag)
    val loop = TypedExpr.Loop(
      NonEmptyList.one((Identifier.Name("f"), seed)),
      TypedExpr.Recur(NonEmptyList.one(step), Type.IntType, tag),
      tag
    )
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(seed -> polyId, step -> intToInt)
    val res = TestUtils.validateTypes(loop, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("recur arg type mismatch"), err)
  }

  // `xs: List[Int]` annotated as `exists b. List[b]`, hiding `witness` for b
  private def validateIntListPack(witness: Type) = {
    val b = Type.Var.Bound("b")
    val listInt = Type.apply1(Type.ListType, Type.IntType)
    val coerce = Type.exists(
      List(b -> Kind.Type),
      Type.apply1(Type.ListType, Type.TyVar(b))
    )
    val term = TypedExpr.Local(Identifier.Name("xs"), listInt, tag)
    val evidence = TypedExpr.QuantifierEvidence(
      sourceAtSolve = listInt,
      targetAtSolve = coerce,
      forallSolved = SortedMap.empty,
      existsHidden = SortedMap(b -> (Kind.Type, witness))
    )
    val te = TypedExpr.Annotation(term, coerce, Some(evidence))
    val names: Map[TypedExpr.Name[Unit], Type] = Map(term -> listInt)
    TestUtils.validateTypes(te, names, TypeEnv.empty)
  }

  test("validateTypes accepts an annotation hiding the term's witness") {
    val res = validateIntListPack(Type.IntType)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes rejects an annotation hiding another witness") {
    val res = validateIntListPack(Type.StrType)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("annotation hides witnesses"), err)
  }

  test("validateTypes accepts alias-expanded nested foralls without crashing") {
    val aliasPack = PackageName.parts("TypeValidatorTest")
    val aliasName = TypeName(Constructor("Poly"))
    val polyVar = Type.Var.Bound("poly_a")
    val outerVar = Type.Var.Bound("outer")
    val actualVar = Type.Var.Bound("actual")
    val localName = Identifier.Name("poly")

    val polyAlias =
      TypeAlias(
        aliasPack,
        aliasName,
        Nil,
        Type.ForAll(
          NonEmptyList.one((polyVar, Kind.Type)),
          Type.Fun(
            NonEmptyList.one(Type.TyVar(polyVar)),
            Type.TyVar(polyVar)
          )
        )
      )

    val expected = Type.ForAll(
      NonEmptyList.one((outerVar, Kind.Type)),
      Type.TyConst(polyAlias.toTypeConst)
    )
    val actual = Type.ForAll(
      NonEmptyList.of((outerVar, Kind.Type), (actualVar, Kind.Type)),
      Type.Fun(
        NonEmptyList.one(Type.TyVar(actualVar)),
        Type.TyVar(actualVar)
      )
    )
    val te = TypedExpr.Local(localName, actual, tag)
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(te -> expected)
    val env = TypeEnv.empty.addTypeAlias(polyAlias)

    val res = TestUtils.validateTypes(te, names, env)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes accepts higher-kinded application solved from result type") {
    val wrap = Type.Var.Bound("wrap")
    val f = Type.Var.Bound("f")
    val g = Type.Var.Bound("g")
    val a = Type.Var.Bound("a")
    val fnName = Identifier.Name("mk")
    val argName = Identifier.Name("pure_g")

    val starToStar = Kind(Kind.Type.in)
    val wrapperKind = Kind(starToStar.in)

    def pureType(on: Type.Var.Bound): Type =
      Type.ForAll(
        NonEmptyList.one((a, Kind.Type)),
        Type.Fun(
          NonEmptyList.one(Type.TyVar(a)),
          Type.TyApply(Type.TyVar(on), Type.TyVar(a))
        )
      )

    val fnType = Type.ForAll(
      NonEmptyList.one((f, starToStar)),
      Type.Fun(
        NonEmptyList.one(pureType(f)),
        Type.TyApply(Type.TyVar(wrap), Type.TyVar(f))
      )
    )
    val argType = pureType(g)
    val fn = TypedExpr.Local(fnName, fnType, tag)
    val arg = TypedExpr.Local(argName, argType, tag)
    val app = TypedExpr.App(
      fn,
      NonEmptyList.one(arg),
      Type.TyApply(Type.TyVar(wrap), Type.TyVar(g)),
      tag
    )
    val te = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(
        NonEmptyList.of((wrap, wrapperKind), (g, starToStar))
      ),
      app
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType, arg -> argType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    assert(res.isValid, renderErrors(res))
  }

  // `match x: case (_: annType): 1` where `x: scrutType`, inside a Generic
  // that binds `inScope` when it isn't empty
  private def validatePatternAnnotation(
      scrutType: Type,
      annType: Type,
      inScope: List[Type.Var.Bound] = Nil
  ) = {
    val x = TypedExpr.Local(Identifier.Name("x"), scrutType, tag)
    val pattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.WildCard, annType)
    val body = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
    val m = TypedExpr.Match(
      x,
      NonEmptyList.one(TypedExpr.Branch(pattern, None, body)(using Region.empty)),
      tag
    )
    val te = NonEmptyList.fromList(inScope) match {
      case None => m
      case Some(vs) =>
        TypedExpr.Generic(
          TypedExpr.Quantification.ForAll(vs.map(_ -> Kind.Type)),
          m
        )
    }
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> scrutType)
    TestUtils.validateTypes(te, names, TypeEnv.empty)
  }

  private def listOf(t: Type): Type = Type.apply1(Type.ListType, t)
  private def fn(a: Type, b: Type): Type = Type.Fun(NonEmptyList.one(a), b)

  test("validateTypes does not choose a scrutinee's existential in a pattern annotation") {
    val e = Type.Var.Bound("e")
    val q = Type.Var.Bound("q")
    val local = Type.TyVar(Type.Var.Bound("b"))
    val scrut = Type.exists(List(e -> Kind.Type), listOf(Type.TyVar(e)))

    // x might be a List[String]
    val bad = validatePatternAnnotation(scrut, listOf(Type.IntType))
    assert(bad.isInvalid, "expected invalid but got valid")
    assert(renderErrors(bad).contains("pattern annotation type mismatch"))

    // unpacking: the local type var `b` names the hidden type
    val unpacked = validatePatternAnnotation(scrut, listOf(local))
    assert(unpacked.isValid, renderErrors(unpacked))

    // here `b` is also Int, so this chooses the hidden type too
    val bad2 = validatePatternAnnotation(
      Type.exists(
        List(e -> Kind.Type),
        fn(listOf(Type.TyVar(e)), listOf(Type.IntType))
      ),
      fn(listOf(local), listOf(local))
    )
    assert(bad2.isInvalid, "expected invalid but got valid")

    val same = validatePatternAnnotation(
      scrut,
      Type.exists(List(q -> Kind.Type), listOf(Type.TyVar(q)))
    )
    assert(same.isValid, renderErrors(same))

    val wider = validatePatternAnnotation(
      scrut,
      listOf(Type.exists(List(q -> Kind.Type), Type.TyVar(q)))
    )
    assert(wider.isValid, renderErrors(wider))

    // choosing a type that isn't a type constant
    val bad3 = validatePatternAnnotation(scrut, listOf(listOf(Type.IntType)))
    assert(bad3.isInvalid, "expected invalid but got valid")

    // the annotation's own binder: x is not a List[q] for every q
    val bad4 = validatePatternAnnotation(
      scrut,
      Type.forAll(List(q -> Kind.Type), listOf(Type.TyVar(q)))
    )
    assert(bad4.isInvalid, "expected invalid but got valid")
  }

  test("validateTypes does not name a hidden type with a type variable the scrutinee uses") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val c = Type.Var.Bound("c")
    val e = Type.Var.Bound("e")
    // exists e. e -> a, with a and b in scope
    val scrut = Type.exists(List(e -> Kind.Type), fn(Type.TyVar(e), Type.TyVar(a)))
    val inScope = List(a, b)

    // `a` was in scope before x was built, so it can't be the name of the
    // type x hides: this chooses e := a
    val bad = validatePatternAnnotation(scrut, fn(Type.TyVar(a), Type.TyVar(a)), inScope)
    assert(bad.isInvalid, "expected invalid but got valid")

    // a type variable in scope that the scrutinee doesn't use can name it,
    // as can a local var of the annotation
    List(b, c).foreach { name =>
      val ok = validatePatternAnnotation(scrut, fn(Type.TyVar(name), Type.TyVar(a)), inScope)
      assert(ok.isValid, renderErrors(ok))
    }
  }

  test("validateTypes keeps a pattern annotation's binders apart from the scrutinee's") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def scrutLike(arg: Type => Type, fa: Type.Var.Bound, ex: Type.Var.Bound) =
      Type.forAll(
        List(fa -> Kind.Type),
        fn(
          arg(Type.TyVar(fa)),
          listOf(
            Type.exists(List(ex -> Kind.Type), fn(Type.TyVar(fa), Type.TyVar(ex)))
          )
        )
      )
    // forall a. a -> List[exists b. a -> b]
    val scrut = scrutLike(identity, a, b)

    // the annotation's `a` is its own binder, not the scrutinee's `a`
    // solved to String
    val bad = validatePatternAnnotation(scrut, scrutLike(_ => Type.StrType, a, b))
    assert(bad.isInvalid, "expected invalid but got valid")

    val renamed = validatePatternAnnotation(
      scrut,
      scrutLike(identity, Type.Var.Bound("q"), Type.Var.Bound("r"))
    )
    assert(renamed.isValid, renderErrors(renamed))
  }

  private def polyId(r: Type.Var.Bound): Type =
    Type.forAll(List(r -> Kind.Type), fn(Type.TyVar(r), Type.TyVar(r)))

  test("validateTypes instantiates a forall under a function argument of a pattern annotation") {
    val a = Type.Var.Bound("a")
    val r = Type.Var.Bound("r")
    // forall a. (a -> a) -> Int widens into (forall r. r -> r) -> Int: given
    // a polymorphic function, it can use it at any a
    val scrut = Type.forAll(
      List(a -> Kind.Type),
      fn(fn(Type.TyVar(a), Type.TyVar(a)), Type.IntType)
    )
    val ok = validatePatternAnnotation(scrut, fn(polyId(r), Type.IntType))
    assert(ok.isValid, renderErrors(ok))

    // (Int -> Int) -> Int too: it uses the polymorphic function at Int
    val ok2 = validatePatternAnnotation(
      fn(fn(Type.IntType, Type.IntType), Type.IntType),
      fn(polyId(r), Type.IntType)
    )
    assert(ok2.isValid, renderErrors(ok2))

    // under two function arguments the forall is rigid again: a function
    // that hands out an Int -> Int is not one that hands out a polymorphic
    // function
    val bad = validatePatternAnnotation(
      fn(fn(fn(Type.IntType, Type.IntType), Type.IntType), Type.IntType),
      fn(fn(polyId(r), Type.IntType), Type.IntType)
    )
    assert(bad.isInvalid, "expected invalid but got valid")
  }

  test("validateTypes instantiates a forall under a function argument of an arg's parameter") {
    val b = Type.Var.Bound("b")
    val r = Type.Var.Bound("r")
    // `apply_rank2: ((forall r. r -> r) -> Int) -> Int` applied to
    // `k: (b -> b) -> Int` with b in scope
    val paramType = fn(polyId(r), Type.IntType)
    val fnType = fn(paramType, Type.IntType)
    val argType = fn(fn(Type.TyVar(b), Type.TyVar(b)), Type.IntType)
    val fnTe = TypedExpr.Local(Identifier.Name("apply_rank2"), fnType, tag)
    val arg = TypedExpr.Local(Identifier.Name("k"), argType, tag)
    val te = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((b, Kind.Type))),
      TypedExpr.App(fnTe, NonEmptyList.one(arg), Type.IntType, tag)
    )
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fnTe -> fnType, arg -> argType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    assert(res.isValid, renderErrors(res))
  }

  test("validateTypes rejects free bound type vars in root type") {
    val a = Type.Var.Bound("a")
    val leaked = Identifier.Name("leaked")
    val te = TypedExpr.Local(leaked, Type.TyVar(a), tag)

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(te -> Type.TyVar(a))
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("illegal inferred type"), err)
  }

  test("validateTypes rejects inconsistent instantiation of the same free bound var across app args") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val fnName = Identifier.Name("f")
    val fnType = Type.Fun(NonEmptyList.of(aType, aType), Type.IntType)
    val fn = TypedExpr.Local(fnName, fnType, tag)
    val arg0 = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
    val arg1 = TypedExpr.Literal(Lit.Str("x"), Type.StrType, tag)
    val app = TypedExpr.App(fn, NonEmptyList.of(arg0, arg1), Type.IntType, tag)
    val te = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      app
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
  }

  test("validateTypes rejects inconsistent instantiation of the same free bound var across match branches") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val input = Identifier.Name("input")
    val fnName = Identifier.Name("f")
    val fnType = Type.Fun(NonEmptyList.one(aType), aType)
    val scrutinee = TypedExpr.Local(input, Type.IntType, tag)
    val fn = TypedExpr.Local(fnName, fnType, tag)
    val branch0 = TypedExpr.Branch(
      Pattern.WildCard,
      None,
      TypedExpr.App(
        fn,
        NonEmptyList.one(TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)),
        aType,
        tag
      )
    )(using Region.empty)
    val branch1 = TypedExpr.Branch(
      Pattern.WildCard,
      None,
      TypedExpr.App(
        fn,
        NonEmptyList.one(TypedExpr.Literal(Lit.Str("x"), Type.StrType, tag)),
        aType,
        tag
      )
    )(using Region.empty)
    val m = TypedExpr.Match(scrutinee, NonEmptyList.of(branch0, branch1), tag)
    val te = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      m
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(scrutinee -> Type.IntType, fn -> fnType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
  }

  test("validateTypes rejects inconsistent instantiation of the same free bound var across recur args") {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val seed0 = Identifier.Name("seed0")
    val seed1 = Identifier.Name("seed1")
    val loop0 = Identifier.Name("loop0")
    val loop1 = Identifier.Name("loop1")

    val init0 = TypedExpr.Local(seed0, aType, tag)
    val init1 = TypedExpr.Local(seed1, aType, tag)
    val recur = TypedExpr.Recur(
      NonEmptyList.of(
        TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag),
        TypedExpr.Literal(Lit.Str("x"), Type.StrType, tag)
      ),
      aType,
      tag
    )
    val loop = TypedExpr.Loop(
      NonEmptyList.of((loop0, init0), (loop1, init1)),
      recur,
      tag
    )
    val te = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      loop
    )

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(init0 -> aType, init1 -> aType)
    val res = TestUtils.validateTypes(te, names, TypeEnv.empty)
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
  }
}
