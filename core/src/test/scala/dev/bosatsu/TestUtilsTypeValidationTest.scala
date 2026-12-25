package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.rankn.{Infer, SubtypeProof, Type, TypeAlias, TypeEnv}
import Identifier.Constructor

class TestUtilsTypeValidationTest extends munit.FunSuite {
  import cats.syntax.all._
  private val tag = ()

  private def renderErrors(
      res: cats.data.ValidatedNec[TestUtils.TypeValidationError, Unit]
  ): String =
    res.fold(_.toNonEmptyList.toList.map(_.toString).mkString("\n"), _ => "")

  // Most fixtures here leave their connections implicit, as a tree read from
  // a package can: a name used at an instance of its type has no Annotation,
  // and no Annotation has a proof. The pass inference runs makes each one
  // explicit and proves it, and the result is validated. A connection it
  // cannot prove is left without a proof, which the validator reports.
  private def validateElaborated(
      tree: TypedExpr[Unit],
      names: Map[TypedExpr.Name[Unit], Type],
      env: TypeEnv[Kind.Arg]
  ) = {
    given HasRegion[Unit] = HasRegion.instance(_ => Region.empty)
    val vars: Map[Infer.Name, Type] = names.iterator.map {
      case (TypedExpr.Local(n, _, _), t)     => (None, n) -> t
      case (TypedExpr.Global(p, n, _, _), t) => (Some(p), n) -> t
    }.toMap
    val full = PackageMap.predefCompiled.types ++ env
    val aliases =
      full.allTypeAliases.iterator.map(a => a.toTypeConst -> a).toMap
    Infer
      .certifyTypeConnections(TestUtils.unrecorded(tree))
      .runFully(
        vars,
        full.typeConstructors,
        Type.builtInKinds ++ full.toKindMap,
        aliases
      ) match {
      case Right(result) =>
        val missing = TypedExpr.existsIn(result) {
          case TypedExpr.Annotation(
                _,
                _,
                TypedExpr.SubtypeEvidence.Unrecorded
              ) =>
            true
          case _ => false
        }
        // where a connection has no proof, the tree as written says what
        // does not fit
        if (missing)
          TestUtils.validateTypes(tree, names, env) *> TestUtils.validateTypes(
            result,
            names,
            full
          )
        else TestUtils.validateTypes(result, names, full)
      case Left(err) => fail(s"the pass after inference does not fail: $err")
    }
  }

  // `exists b: k. T` hides some type of kind k. Every kind has a type (a
  // struct can be declared with any parameters), though it need not be in
  // scope, so the validator asks for none: what validates can't depend on
  // the types the environment happens to have. This pins only that the
  // binder is accepted; AlternatingQuantifierTest replays proofs that use
  // such a binder as a witness.
  test("an existential binder needs no type of its kind in the environment") {
    val b = Type.Var.Bound("b")
    def hiding(kind: Kind): TypedExpr[Unit] =
      TypedExpr.Generic(
        TypedExpr.Quantification.Exists(NonEmptyList.one(b -> kind)),
        TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
      )
    List(
      Kind.Type,
      Kind(Kind.Type.co),
      Kind(Kind.Type.contra, Kind.Type.contra),
      Kind(Kind(Kind.Type.in).in)
    ).foreach { kind =>
      val res = TestUtils.validateTypes(hiding(kind), Map.empty, TypeEnv.empty)
      assert(
        res.isValid,
        s"${Kind.toDoc(kind).render(80)}: ${renderErrors(res)}"
      )
    }
  }

  test("two packages cannot use the same opened witness") {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val a = Type.Var.Bound("a")
    val hidden = Type.Var.Bound("hidden")
    val tpe = Type.exists(NonEmptyList.one(a -> Kind.Type), Type.TyVar(a))
    val left = TypedExpr.Local(Identifier.Name("left"), tpe, tag)
    val right = TypedExpr.Local(Identifier.Name("right"), tpe, tag)
    val vars =
      TypedExpr.Quantification.Exists(NonEmptyList.one(hidden -> Kind.Type))
    val valid = TypedExpr.Let(
      x,
      left,
      TypedExpr.Generic(vars, TypedExpr.Local(x, Type.TyVar(hidden), tag)),
      RecursionKind.NonRecursive,
      tag
    )
    val invalid = TypedExpr.Let(
      x,
      left,
      TypedExpr.Generic(
        vars,
        TypedExpr.Let(
          y,
          right,
          TypedExpr.Generic(vars, TypedExpr.Local(y, Type.TyVar(hidden), tag)),
          RecursionKind.NonRecursive,
          tag
        )
      ),
      RecursionKind.NonRecursive,
      tag
    )
    val names: Map[TypedExpr.Name[Unit], Type] = Map(left -> tpe, right -> tpe)
    val accepted = TestUtils.validateTypes(valid, names, TypeEnv.empty)
    assert(accepted.isValid, renderErrors(accepted))
    val rejected = TestUtils.validateTypes(invalid, names, TypeEnv.empty)
    assert(rejected.isInvalid)
    assert(
      renderErrors(rejected).contains("fresh binder"),
      renderErrors(rejected)
    )
  }

  test("a universal cannot capture the type hidden by a let") {
    val a = Type.Var.Bound("a")
    val s = Type.Var.Bound("s")
    val x = Identifier.Name("x")
    val packed = Type.exists(List(a -> Kind.Type), Type.TyVar(a))
    val rhs = TypedExpr.Local(Identifier.Name("packed"), packed, tag)
    val slots = NonEmptyList.one(s -> Kind.Type)
    val forged = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(slots),
      TypedExpr.Local(x, Type.TyVar(s), tag)
    )
    val tree = TypedExpr.Let(
      x,
      rhs,
      TypedExpr.Generic(TypedExpr.Quantification.Exists(slots), forged),
      RecursionKind.NonRecursive,
      tag
    )
    assert(
      TestUtils.validateTypes(tree, Map(rhs -> packed), TypeEnv.empty).isInvalid
    )
  }

  test("a packed local cannot exchange quantifiers hidden by an alias") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val s = Type.Var.Bound("s")
    val pair = Type.Tuple(
      List(fn1(Type.TyVar(a), Type.TyVar(b)), fn1(Type.TyVar(b), Type.TyVar(a)))
    )
    val alias = TypeAlias(
      PackageName.parts("Review"),
      TypeName(Constructor("Uniform")),
      List(a -> Kind.Type.in),
      Type.forAll(List(b -> Kind.Type), pair)
    )
    val uniform = Type.exists(
      List(a -> Kind.Type),
      Type.apply1(alias.toTypeTyConst, Type.TyVar(a))
    )
    val perType =
      Type.forAll(List(b -> Kind.Type), Type.exists(List(a -> Kind.Type), pair))
    def packageOf(t: Type) =
      Type.exists(List(b -> Kind.Type), Type.Tuple(List(Type.TyVar(b), t)))
    val source = packageOf(perType)
    val rhs = TypedExpr.Local(Identifier.Name("packed"), source, tag)
    val x = Identifier.Name("x")
    val forged = TypedExpr.Generic(
      TypedExpr.Quantification.Exists(NonEmptyList.one(s -> Kind.Type)),
      TypedExpr.Local(x, packageOf(uniform), tag)
    )
    val tree = TypedExpr.Let(x, rhs, forged, RecursionKind.NonRecursive, tag)
    assert(
      TestUtils
        .validateTypes(
          tree,
          Map(rhs -> source),
          TypeEnv.empty.addTypeAlias(alias)
        )
        .isInvalid
    )
  }

  test(
    "projected fields share an existential only at the same universal instantiation"
  ) {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val hidden = Type.TyVar(Type.Var.Bound("hidden"))
    val at = Type.TyVar(a)
    val bt = Type.TyVar(b)
    val pkg = Type.forAll(
      List(b -> Kind.Type),
      Type.exists(
        List(a -> Kind.Type),
        Type.Tuple(List(fn1(bt, at), fn1(at, bt)))
      )
    )
    val value = TypedExpr.Local(Identifier.Name("package"), pkg, tag)
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
    def check(other: Type) = {
      val f =
        TypedExpr.Local(Identifier.Name("f"), fn1(Type.IntType, hidden), tag)
      val g = TypedExpr.Local(Identifier.Name("g"), fn1(hidden, other), tag)
      def field(v: TypedExpr.Local[Unit]) =
        Pattern.Annotation(Pattern.Var(v.name), v.getType)
      val tuple = Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("Tuple2")),
        List(field(f), field(g))
      )
      val first = TypedExpr.App(f, NonEmptyList.one(one), hidden, tag)
      val body = TypedExpr.App(g, NonEmptyList.one(first), other, tag)
      val tree = TypedExpr.Match(
        value,
        NonEmptyList.one(
          TypedExpr.Branch(tuple, None, body)(using Region.empty)
        ),
        tag
      )
      val env = PackageMap.predefCompiled.types
      given HasRegion[Unit] = HasRegion.instance(_ => Region.empty)
      val generated = Infer
        .certifyTypeConnections(TestUtils.unrecorded(tree))
        .runFully(
          Map((None, value.name) -> pkg),
          env.typeConstructors,
          Type.builtInKinds ++ env.toKindMap,
          Map.empty
        )
      // the pass rejects nothing: a pattern it cannot type leaves its
      // branch as written, and the validator reports the conflict
      assertEquals(generated, Right(tree))
      TestUtils.validateTypes(tree, Map(value -> pkg), env)
    }
    val accepted = check(Type.IntType)
    assert(accepted.isValid, renderErrors(accepted))
    val rejected = check(Type.StrType)
    assert(
      renderErrors(rejected).contains("fields instantiate"),
      renderErrors(rejected)
    )
  }

  test("normalization composes two widenings by transitivity") {
    import SubtypeProof.Derivation.{ExistsRight, ForallLeft, Same, Trans}
    val a = Type.Var.Bound("a")
    val at = Type.TyVar(a)
    val poly = Type.forAll(List(a -> Kind.Type), fn1(at, at))
    val mono = fn1(Type.IntType, Type.IntType)
    val hidden = Type.exists(List(a -> Kind.Type), fn1(at, at))
    val id = TypedExpr.Local(Identifier.Name("id"), poly, tag)
    val ints = NonEmptyList.one(Type.IntType: Type)
    val instantiate: SubtypeProof = ForallLeft(ints, Same)
    val hide: SubtypeProof = ExistsRight(ints, Same)
    val tree = TypedExpr.Annotation(
      TypedExpr.Annotation(id, mono, TypedExpr.SubtypeEvidence(instantiate)),
      hidden,
      TypedExpr.SubtypeEvidence(hide)
    )
    val composed: TypedExpr[Unit] =
      TypedExpr.Annotation(
        id,
        hidden,
        TypedExpr.SubtypeEvidence(Trans(mono, instantiate, hide))
      )
    assertEquals(TypedExprNormalization.normalize(tree), Some(composed))
    val names: Map[TypedExpr.Name[Unit], Type] = Map(id -> poly)
    List(tree, composed).foreach { e =>
      val result = TestUtils.validateTypes(e, names, TypeEnv.empty)
      assert(result.isValid, renderErrors(result))
    }
    // the middle type is what the first proof reaches, not any type
    val wrong = TypedExpr.Annotation(
      id,
      hidden,
      TypedExpr.SubtypeEvidence(
        Trans(fn1(Type.StrType, Type.StrType), instantiate, hide)
      )
    )
    assert(TestUtils.validateTypes(wrong, names, TypeEnv.empty).isInvalid)
  }

  test(
    "normalization drops two widenings that return to the type of the term"
  ) {
    import SubtypeProof.Derivation.{Rebase, Same}
    val a = Type.Var.Bound("a")
    val at = Type.TyVar(a)
    // the same type in two weak-prenex spellings
    val outside = Type.forAll(List(a -> Kind.Type), fn1(Type.IntType, at))
    val inside = fn1(Type.IntType, Type.forAll(List(a -> Kind.Type), at))
    val f = TypedExpr.Local(Identifier.Name("f"), outside, tag)
    val tree = TypedExpr.Annotation(
      TypedExpr
        .Annotation(f, inside, TypedExpr.SubtypeEvidence(Rebase(inside, Same))),
      outside,
      TypedExpr.SubtypeEvidence(Rebase(outside, Same))
    )
    val names: Map[TypedExpr.Name[Unit], Type] = Map(f -> outside)
    val result = TestUtils.validateTypes(tree, names, TypeEnv.empty)
    assert(result.isValid, renderErrors(result))
    assertEquals(
      TypedExprNormalization.normalize(tree),
      Some(f: TypedExpr[Unit])
    )
  }

  test(
    "normalization carries a proof to an operand whose type it spelled another way"
  ) {
    import SubtypeProof.Argument.Co
    import SubtypeProof.Derivation.{Apply, ForallLeft, Rebase, Same, Trans}
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val outside =
      Type.forAll(List(a -> Kind.Type), fn1(Type.IntType, Type.TyVar(a)))
    val target = fn1(Type.IntType, Type.StrType)
    val g = TypedExpr.Local(Identifier.Name("g"), outside, tag)
    val names: Map[TypedExpr.Name[Unit], Type] = Map(g -> outside)
    // (x -> g)(1) is used at another spelling of g's type, and reduces to g
    def call(used: Type): TypedExpr[Unit] = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one(Identifier.Name("x") -> Type.IntType),
        g,
        tag
      ),
      NonEmptyList.one(TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)),
      used,
      tag
    )
    def check(used: Type, proof: SubtypeProof, reduced: SubtypeProof): Unit = {
      val tree = TypedExpr.Annotation(
        call(used),
        target,
        TypedExpr.SubtypeEvidence(proof)
      )
      val expected: TypedExpr[Unit] =
        TypedExpr.Annotation(g, target, TypedExpr.SubtypeEvidence(reduced))
      assertEquals(TypedExprNormalization.normalize(tree), Some(expected))
      List(tree, expected).foreach { e =>
        val result = TestUtils.validateTypes(e, names, TypeEnv.empty)
        assert(result.isValid, renderErrors(result))
      }
    }

    // only the binder's name differs, so the reduction needs no node, and
    // the proof restates g's type as the one it was derived for
    val renamed =
      Type.forAll(List(b -> Kind.Type), fn1(Type.IntType, Type.TyVar(b)))
    assert(renamed != outside && renamed.sameAs(outside))
    val instantiate: SubtypeProof =
      ForallLeft(NonEmptyList.one(Type.StrType), Same)
    check(renamed, instantiate, Rebase(renamed, instantiate))

    // with the forall in the result, the reduction widens g to that
    // spelling, and the two widenings compose
    val inside =
      fn1(Type.IntType, Type.forAll(List(a -> Kind.Type), Type.TyVar(a)))
    val result: SubtypeProof = Apply(Same, Co(instantiate))
    check(inside, result, Trans(inside, Rebase(inside, Same), result))
    // the proof for the inside spelling does not apply to g's own type
    val stale =
      TypedExpr.Annotation(g, target, TypedExpr.SubtypeEvidence(result))
    assert(TestUtils.validateTypes(stale, names, TypeEnv.empty).isInvalid)
  }

  test("normalization keeps the hidden type used only by a branch guard") {
    import SubtypeProof.Derivation.{ForallLeft, Same}
    val a = Type.Var.Bound("a")
    val s = Type.Var.Bound("s")
    val at = Type.TyVar(a)
    val st = Type.TyVar(s)
    def poly(t: Type) = Type.forAll(List(a -> Kind.Type), t)
    val packed = Type.exists(List(a -> Kind.Type), at)
    val x = TypedExpr.Local(Identifier.Name("x"), packed, tag)
    val id = TypedExpr.Local(Identifier.Name("id"), poly(fn1(at, at)), tag)
    val pred = TypedExpr.Local(
      Identifier.Name("pred"),
      poly(fn1(fn1(at, at), Type.BoolType)),
      tag
    )
    val inst = TypedExpr.SubtypeEvidence(ForallLeft(NonEmptyList.one(st), Same))
    val guard = TypedExpr.App(
      TypedExpr.Annotation(pred, fn1(fn1(st, st), Type.BoolType), inst),
      NonEmptyList.one(TypedExpr.Annotation(id, fn1(st, st), inst)),
      Type.BoolType,
      tag
    )
    val pattern = Pattern.Annotation(Pattern.WildCard, st)
    def int(i: Int) = TypedExpr.Literal(Lit.fromInt(i), Type.IntType, tag)
    val tree = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr.Branch(pattern, Some(guard), int(1))(using Region.empty),
        TypedExpr.Branch(Pattern.WildCard, None, int(0))(using Region.empty)
      ),
      tag
    )
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(x -> packed, id -> id.getType, pred -> pred.getType)
    // the guard folds into an if over the two bodies, which matches on Bool
    val env = PackageMap.predefCompiled.types
    val normalized = TypedExprNormalization
      .normalize(tree, env)
      .getOrElse(fail("the guard was not folded"))
    List(tree, normalized).foreach { e =>
      val result = TestUtils.validateTypes(e, names, env)
      assert(result.isValid, renderErrors(result))
    }
    // the guard is still under the pattern that names s
    normalized match {
      case TypedExpr.Match(
            _,
            NonEmptyList(TypedExpr.Branch.Unguarded(kept, body), Nil),
            _
          ) =>
        assertEquals(kept, pattern)
        assert(body.freeTyVars.contains(s), body.reprString)
      case other => fail(other.reprString)
    }
  }

  test("deep chains of certified applications validate without recursion") {
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
    val id = TypedExpr.Local(
      Identifier.Name("id"),
      fn1(Type.IntType, Type.IntType),
      tag
    )
    val same = TypedExpr.SubtypeEvidence(SubtypeProof.Derivation.Same)
    val expr = (0 until 10000).foldLeft[TypedExpr[Unit]](one) { (arg, _) =>
      TypedExpr.Annotation(
        TypedExpr.App(id, NonEmptyList.one(arg), Type.IntType, tag),
        Type.IntType,
        same
      )
    }
    val result =
      TestUtils.validateTypes(expr, Map(id -> id.getType), TypeEnv.empty)
    assert(result.isValid, renderErrors(result))
  }

  private val predefTypes = PackageMap.predefCompiled.types
  private val tuple2: (PackageName, Constructor) =
    (PackageName.PredefName, Constructor("Tuple2"))
  private val intOne = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
  private val pairType = Type.Tuple(List(Type.IntType, Type.IntType))
  private val pairLocal = TypedExpr.Local(Identifier.Name("p"), pairType, tag)
  private def matchOn(
      scrutinee: TypedExpr[Unit],
      pattern: Pattern[(PackageName, Constructor), Type]
  ): TypedExpr[Unit] =
    TypedExpr.Match(
      scrutinee,
      NonEmptyList.one(
        TypedExpr.Branch(pattern, None, intOne)(using Region.empty)
      ),
      tag
    )
  private val pairNames: Map[TypedExpr.Name[Unit], Type] = Map(
    pairLocal -> pairType
  )

  test(
    "validateTypes rejects a pattern that cannot match the type of its scrutinee"
  ) {
    def errors(tree: TypedExpr[Unit]): String =
      renderErrors(TestUtils.validateTypes(tree, pairNames, predefTypes))

    // a tuple pattern against an Int
    val tuple = errors(
      matchOn(
        intOne,
        Pattern.PositionalStruct(
          tuple2,
          List(Pattern.WildCard, Pattern.WildCard)
        )
      )
    )
    assert(tuple.contains("does not match scrutinee type"), tuple)
    // a list pattern against an Int
    val list = errors(
      matchOn(
        intOne,
        Pattern.ListPat(List(Pattern.ListPart.Item(Pattern.WildCard)))
      )
    )
    assert(list.contains("list pattern expects List scrutinee"), list)
    // a tuple pattern with one field against a pair
    val arity = errors(
      matchOn(
        pairLocal,
        Pattern.PositionalStruct(tuple2, List(Pattern.WildCard))
      )
    )
    assert(arity.contains("constructor arg arity mismatch"), arity)
    // and the pair itself is fine
    assertEquals(
      errors(
        matchOn(
          pairLocal,
          Pattern
            .PositionalStruct(tuple2, List(Pattern.WildCard, Pattern.WildCard))
        )
      ),
      ""
    )
  }

  test(
    "validateTypes rejects a union whose alternatives bind a name at unrelated types"
  ) {
    val x = Identifier.Name("x")
    // match p: case (x, _) | (_, x): 1, for p: (Int, String)
    val mixed = Type.Tuple(List(Type.IntType, Type.StrType))
    val p = TypedExpr.Local(Identifier.Name("p"), mixed, tag)
    def side(first: Boolean): Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        tuple2,
        if (first) List(Pattern.Var(x), Pattern.WildCard)
        else List(Pattern.WildCard, Pattern.Var(x))
      )
    val union = Pattern.Union(side(true), NonEmptyList.one(side(false)))
    val errors = renderErrors(
      TestUtils.validateTypes(matchOn(p, union), Map(p -> mixed), predefTypes)
    )
    assert(errors.contains("pattern binding type mismatch"), errors)
    // (x, _) | (x, _) binds it at one type
    val same = Pattern.Union(side(true), NonEmptyList.one(side(true)))
    assertEquals(
      renderErrors(
        TestUtils.validateTypes(matchOn(p, same), Map(p -> mixed), predefTypes)
      ),
      ""
    )
    // (x, y) | (x, y) binds two names, each at one type
    val both: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        tuple2,
        List(Pattern.Var(x), Pattern.Var(Identifier.Name("y")))
      )
    val twoNames = Pattern.Union(both, NonEmptyList.one(both))
    assertEquals(
      renderErrors(
        TestUtils
          .validateTypes(matchOn(p, twoNames), Map(p -> mixed), predefTypes)
      ),
      ""
    )
  }

  test(
    "validateTypes rejects a lambda parameter at a type variable nothing binds"
  ) {
    import SubtypeProof.Derivation.{ForallLeft, Same}
    val a = Type.Var.Bound("a")
    val ta = Type.TyVar(a)
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val f = Identifier.Name("f")
    val binder =
      TypedExpr.Quantification.ForAll(NonEmptyList.one(a -> Kind.Type))
    // f = (x: a) -> ((forall a. x): Int), with no binder for the lambda's a.
    // The Generic inside would capture it and make x a value of every type.
    val cast = TypedExpr.AnnotatedLambda(
      NonEmptyList.one(x -> ta),
      TypedExpr.Annotation(
        TypedExpr.Generic(binder, TypedExpr.Local(x, ta, tag)),
        Type.IntType,
        TypedExpr.SubtypeEvidence(
          ForallLeft(NonEmptyList.one(Type.IntType), Same)
        )
      ),
      tag
    )
    // forall a. (y: a) -> f(y), which would be a function from any type to Int
    val body = TypedExpr.Generic(
      binder,
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one(y -> ta),
        TypedExpr.App(
          TypedExpr.Local(f, fn1(ta, Type.IntType), tag),
          NonEmptyList.one(TypedExpr.Local(y, ta, tag)),
          Type.IntType,
          tag
        ),
        tag
      )
    )
    val tree: TypedExpr[Unit] =
      TypedExpr.Let(f, cast, body, RecursionKind.NonRecursive, tag)
    val errors =
      renderErrors(TestUtils.validateRecorded(tree, Map.empty, predefTypes))
    assert(
      errors.contains(
        "lambda parameter types name type variables that are not in scope: a"
      ),
      errors
    )
    // under a binder for a, the same lambda is in scope
    val identity: TypedExpr[Unit] = TypedExpr.Generic(
      binder,
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one(x -> ta),
        TypedExpr.Local(x, ta, tag),
        tag
      )
    )
    assertEquals(
      renderErrors(
        TestUtils.validateRecorded(identity, Map.empty, predefTypes)
      ),
      ""
    )
  }

  test(
    "validateTypes rejects a literal, a guard and a recur at the wrong type"
  ) {
    def errors(tree: TypedExpr[Unit]): String =
      renderErrors(TestUtils.validateTypes(tree, Map.empty, predefTypes))

    val literal = errors(TypedExpr.Literal(Lit.fromInt(1), Type.StrType, tag))
    assert(literal.contains("literal type mismatch"), literal)

    // `match 1: case _ if 1: 1`
    val guarded = TypedExpr.Match(
      intOne,
      NonEmptyList.one(
        TypedExpr.Branch(Pattern.WildCard, Some(intOne), intOne)(using
          Region.empty
        )
      ),
      tag
    )
    assert(errors(guarded).contains("guard must be Bool"), errors(guarded))

    // a loop whose result is a Str, with a recur that says it gives an Int
    val n = Identifier.Name("n")
    val str = TypedExpr.Literal(Lit.Str("s"), Type.StrType, tag)
    val body = TypedExpr.Match(
      TypedExpr.Local(n, Type.IntType, tag),
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), None, str)(using
          Region.empty
        ),
        TypedExpr.Branch(
          Pattern.WildCard,
          None,
          TypedExpr.Recur(
            NonEmptyList.one(TypedExpr.Local(n, Type.IntType, tag)),
            Type.IntType,
            tag
          )
        )(using Region.empty)
      ),
      tag
    )
    val recur = errors(TypedExpr.Loop(NonEmptyList.one((n, intOne)), body, tag))
    assert(recur.contains("recur result type mismatch"), recur)
  }

  test(
    "a loop whose connections are explicit validates, and a stray recur is reported"
  ) {
    val n = Identifier.Name("n")
    val local = TypedExpr.Local(n, Type.IntType, tag)
    def loop(body: TypedExpr[Unit]): TypedExpr[Unit] =
      TypedExpr.Loop(NonEmptyList.one((n, intOne)), body, tag)
    val counting = loop(
      TypedExpr.Match(
        local,
        NonEmptyList.of(
          TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), None, local)(using
            Region.empty
          ),
          TypedExpr.Branch(
            Pattern.WildCard,
            None,
            TypedExpr.Recur(NonEmptyList.one(local), Type.IntType, tag)
          )(using Region.empty)
        ),
        tag
      )
    )
    val valid = validateElaborated(counting, Map.empty, TypeEnv.empty)
    assert(valid.isValid, renderErrors(valid))

    // a recur with no loop around it, or with the wrong number of arguments,
    // is left for the validator to report
    val bare = renderErrors(
      validateElaborated(
        TypedExpr.Recur(NonEmptyList.one(intOne), Type.IntType, tag),
        Map.empty,
        TypeEnv.empty
      )
    )
    assert(bare.contains("recur found outside loop"), bare)
    val wide = renderErrors(
      validateElaborated(
        loop(TypedExpr.Recur(NonEmptyList.of(local, local), Type.IntType, tag)),
        Map.empty,
        TypeEnv.empty
      )
    )
    assert(wide.contains("recur arity mismatch"), wide)
  }

  test("a let-bound package can be named at its packed type inside its scope") {
    val a = Type.Var.Bound("a")
    val h = Type.Var.Bound("h")
    val packed = Type.exists(
      List(a -> Kind.Type),
      Type.Tuple(List(Type.TyVar(a), Type.TyVar(a)))
    )
    val opened = Type.Tuple(List(Type.TyVar(h), Type.TyVar(h)))
    val source = TypedExpr.Local(Identifier.Name("source"), packed, tag)
    val q = Identifier.Name("q")
    // q = source; (r = (q: the package); (q: the opened pair)), hiding h
    val tree: TypedExpr[Unit] = TypedExpr.Let(
      q,
      source,
      TypedExpr.Generic(
        TypedExpr.Quantification.Exists(NonEmptyList.one(h -> Kind.Type)),
        TypedExpr.Let(
          Identifier.Name("r"),
          TypedExpr.Local(q, packed, tag),
          TypedExpr.Local(q, opened, tag),
          RecursionKind.NonRecursive,
          tag
        )
      ),
      RecursionKind.NonRecursive,
      tag
    )
    val result = validateElaborated(tree, Map(source -> packed), TypeEnv.empty)
    assert(result.isValid, renderErrors(result))
  }

  test("literal patterns must match the type of the scrutinee") {
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
    val branch =
      TypedExpr.Branch(Pattern.Literal(Lit.Str("one")), None, one)(using
        Region.empty
      )
    assert(
      TestUtils
        .validateTypes(
          TypedExpr.Match(one, NonEmptyList.one(branch), tag),
          Map.empty,
          TypeEnv.empty
        )
        .isInvalid
    )
  }

  // A let names the hidden types in the binder order of the normal form of
  // its package's type (ExistentialLets.opening), which is first appearance
  // in the body. So the order the binders are written in does not matter:
  // a rewrite that respells the type keeps the same names on the same
  // hidden types.
  test("an existential let's slot order survives type normalization") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val s = Type.Var.Bound("s")
    val t = Type.Var.Bound("t")
    val x = Identifier.Name("x")
    val body = Type.Tuple(List(Type.TyVar(a), Type.TyVar(b)))
    val spellings = List(
      Type.exists(List(b -> Kind.Type, a -> Kind.Type), body),
      Type.exists(List(a -> Kind.Type, b -> Kind.Type), body)
    )
    val binders = TypedExpr.Quantification.Exists(
      NonEmptyList.of(s -> Kind.Type, t -> Kind.Type)
    )
    spellings.foreach { source =>
      val rhs = TypedExpr.Local(Identifier.Name("source"), source, tag)
      def tree(
          first: Type.Var.Bound,
          second: Type.Var.Bound
      ): TypedExpr[Unit] = {
        val local = TypedExpr.Local(
          x,
          Type.Tuple(List(Type.TyVar(first), Type.TyVar(second))),
          tag
        )
        TypedExpr.Let(
          x,
          rhs,
          TypedExpr.Generic(binders, local),
          RecursionKind.NonRecursive,
          tag
        )
      }
      val names: Map[TypedExpr.Name[Unit], Type] = Map(rhs -> source)
      // s names a, which appears first, and t names b
      val correct = tree(s, t)
      List(
        correct,
        TypedExprNormalization.normalize(correct).getOrElse(correct)
      ).foreach { expr =>
        val res = TestUtils.validateTypes(expr, names, TypeEnv.empty)
        assert(res.isValid, renderErrors(res))
      }
      assert(
        TestUtils.validateTypes(tree(t, s), names, TypeEnv.empty).isInvalid
      )
    }
  }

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
      NonEmptyList.one(
        TypedExpr.Branch(pattern, None, body)(using Region.empty)
      ),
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
      NonEmptyList.one(
        TypedExpr.Branch(pattern, None, body)(using Region.empty)
      ),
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
    assert(err.contains("application type mismatch"), err)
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
    validateElaborated(te, names, TypeEnv.empty)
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

  test(
    "validateTypes rejects a less polymorphic arg for a nested forall result"
  ) {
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
    assert(err.contains("application type mismatch"), err)
  }

  // `ap: paramType -> String` applied to `k: argType`
  private def validateArg(paramType: Type, argType: Type) = {
    val fnType = Type.Fun(NonEmptyList.one(paramType), Type.StrType)
    val fn = TypedExpr.Local(Identifier.Name("ap"), fnType, tag)
    val arg = TypedExpr.Local(Identifier.Name("k"), argType, tag)
    val te = TypedExpr.App(fn, NonEmptyList.one(arg), Type.StrType, tag)

    val names: Map[TypedExpr.Name[Unit], Type] =
      Map(fn -> fnType, arg -> argType)
    validateElaborated(te, names, TypeEnv.empty)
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
    assert(err.contains("application type mismatch"), err)
  }

  private def fn1(arg: Type, res: Type): Type =
    Type.Fun(NonEmptyList.one(arg), res)

  test(
    "validateTypes rejects a monomorphic arg where a polymorphic one is expected"
  ) {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    // forall a. a -> a
    val paramType = Type.forAll(List(a -> Kind.Type), fn1(aType, aType))
    val res = validateArg(paramType, fn1(Type.IntType, Type.IntType))
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("application type mismatch"), err)
  }

  test("validateTypes rejects a monomorphic arg for a nested forall result") {
    val res = validateNestedForallResultArg(
      intToIntTo(fn1(Type.IntType, Type.IntType))
    )
    val err = renderErrors(res)
    assert(res.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("application type mismatch"), err)
  }

  test(
    "validateTypes accepts a polymorphic arg where a monomorphic one is expected"
  ) {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val argType = Type.forAll(List(a -> Kind.Type), fn1(aType, aType))
    val res = validateArg(fn1(Type.IntType, Type.IntType), argType)
    assert(res.isValid, renderErrors(res))
  }

  test(
    "validateTypes accepts an arg whose type the param's existential hides"
  ) {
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
    assert(err.contains("application type mismatch"), err)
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
    validateElaborated(te, names, TypeEnv.empty)
  }

  test(
    "application validation requires and replays the callee's instantiation"
  ) {
    val f = TypedExpr.Local(Identifier.Name("f"), polyIdType, tag)
    val arg = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
    val names: Map[TypedExpr.Name[Unit], Type] = Map(f -> polyIdType)
    def check(callee: TypedExpr[Unit]) = TestUtils.validateTypes(
      TypedExpr.App(callee, NonEmptyList.one(arg), Type.IntType, tag),
      names,
      TypeEnv.empty
    )
    def at(witness: Type) = TypedExpr.Annotation(
      f,
      intToInt,
      TypedExpr.SubtypeEvidence(
        SubtypeProof.Derivation
          .ForallLeft(NonEmptyList.one(witness), SubtypeProof.Derivation.Same)
      )
    )
    assert(check(f).isInvalid)
    assert(check(at(Type.IntType)).isValid)
    assert(check(at(Type.StrType)).isInvalid)
  }

  test("validateTypes solves a function's type parameter from its args") {
    val ok = validateTwoArgGenericApp(Type.IntType, Type.IntType)
    assert(ok.isValid, renderErrors(ok))

    val bad = validateTwoArgGenericApp(Type.IntType, Type.StrType)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("application type mismatch"), err)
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
    validateElaborated(
      TypedExpr.Local(name, refType, tag),
      names,
      TypeEnv.empty
    )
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
    validateElaborated(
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
    validateElaborated(te, names, TypeEnv.empty)
  }

  test("validateTypes checks each branch's type fits the match's type") {
    val ok = validateTwoBranchMatch(intToInt, polyIdType)
    assert(ok.isValid, renderErrors(ok))

    val bad = validateTwoBranchMatch(polyIdType, intToInt)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("branch result type mismatch"), err)
  }

  test(
    "validateTypes rejects a monomorphic recur arg for a polymorphic loop arg"
  ) {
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
    val res = validateElaborated(loop, names, TypeEnv.empty)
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
    val evidence = TypedExpr.SubtypeEvidence(
      SubtypeProof.Derivation
        .ExistsRight(NonEmptyList.one(witness), SubtypeProof.Derivation.Same)
    )
    val te = TypedExpr.Annotation(term, coerce, evidence)
    val names: Map[TypedExpr.Name[Unit], Type] = Map(term -> listInt)
    // the proof as written is what is checked: validateLegacy would derive
    // every annotation's proof again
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
    assert(err.contains("invalid annotation proof"), err)
  }

  test("validateTypes rejects Same between two types that disagree") {
    val term = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
    def widen(to: Type) = TestUtils.validateTypes(
      TypedExpr.Annotation(term, to, TypedExpr.SubtypeEvidence.same),
      Map.empty,
      TypeEnv.empty
    )
    val res = widen(Type.StrType)
    assert(
      renderErrors(res).contains("invalid annotation proof: types disagree"),
      renderErrors(res)
    )
    val valid = widen(Type.IntType)
    assert(valid.isValid, renderErrors(valid))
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

  test(
    "validateTypes accepts higher-kinded application solved from result type"
  ) {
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
    val res = validateElaborated(te, names, TypeEnv.empty)
    assert(res.isValid, renderErrors(res))
  }

  // `match x: case (_: annType): 1` where `x: scrutType`
  private def validatePatternAnnotation(scrutType: Type, annType: Type) =
    validatePatternAnnotationIn(Nil, scrutType, annType)

  // as validatePatternAnnotation, under a Generic binding `scope`
  private def validatePatternAnnotationIn(
      scope: List[(Type.Var.Bound, Kind)],
      scrutType: Type,
      annType: Type
  ) = {
    val x = TypedExpr.Local(Identifier.Name("x"), scrutType, tag)
    val pattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.WildCard, annType)
    val body = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
    val m = TypedExpr.Match(
      x,
      NonEmptyList.one(
        TypedExpr.Branch(pattern, None, body)(using Region.empty)
      ),
      tag
    )
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> scrutType)
    validateElaborated(inScope(scope, m), names, TypeEnv.empty)
  }

  private def inScope(
      scope: List[(Type.Var.Bound, Kind)],
      te: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    NonEmptyList.fromList(scope) match {
      case None       => te
      case Some(vars) =>
        TypedExpr.Generic(TypedExpr.Quantification.ForAll(vars), te)
    }

  private def listOf(t: Type): Type = Type.apply1(Type.ListType, t)
  private def fn(a: Type, b: Type): Type = Type.Fun(NonEmptyList.one(a), b)

  test(
    "validateTypes does not choose a scrutinee's existential in a pattern annotation"
  ) {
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

  test("a pattern cannot return its hidden payload as a caller's universal") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val hidden = Type.TyVar(b)
    val x = TypedExpr.Local(
      Identifier.Name("pkg"),
      Type.exists(List(a -> Kind.Type), Type.TyVar(a)),
      tag
    )
    val value = TypedExpr.Local(Identifier.Name("value"), hidden, tag)
    val pat = Pattern.Annotation(Pattern.Var(value.name), hidden)
    val tree = inScope(
      List(b -> Kind.Type),
      TypedExpr.Match(
        x,
        NonEmptyList.one(
          TypedExpr.Branch(pat, None, value)(using Region.empty)
        ),
        tag
      )
    )
    assert(
      TestUtils.validateTypes(tree, Map(x -> x.tpe), TypeEnv.empty).isInvalid
    )
  }

  test("projecting a pair keeps independent existential slots distinct") {
    val a = Type.Var.Bound("a")
    val payload = Type.TyVar(a)
    val hidden = Type.TyVar(Type.Var.Bound("b"))
    val field = Pattern.Annotation(Pattern.WildCard, hidden)
    val pat = Pattern.PositionalStruct(
      (PackageName.PredefName, Constructor("Tuple2")),
      List(field, field)
    )
    def checked(source: Type) = {
      val x = TypedExpr.Local(Identifier.Name("pair"), source, tag)
      val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, tag)
      val expr = TypedExpr.Match(
        x,
        NonEmptyList.one(TypedExpr.Branch(pat, None, one)(using Region.empty)),
        tag
      )
      TestUtils.validateTypes(
        expr,
        Map(x -> source),
        PackageMap.predefCompiled.types
      )
    }
    val ex = Type.exists(List(a -> Kind.Type), payload)
    val independent = checked(Type.Tuple(List(ex, ex)))
    assert(
      renderErrors(independent).contains("different hidden types"),
      renderErrors(independent)
    )
    val shared = checked(
      Type.exists(List(a -> Kind.Type), Type.Tuple(List(payload, payload)))
    )
    assert(shared.isValid, renderErrors(shared))
  }

  test(
    "a packed pattern witness is shared only across mutually exclusive branches"
  ) {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val hidden = Type.TyVar(b)
    val source = Type.exists(List(a -> Kind.Type), Type.TyVar(a))
    val p = TypedExpr.Local(Identifier.Name("p"), source, tag)
    val q = TypedExpr.Local(Identifier.Name("q"), source, tag)
    val x = TypedExpr.Local(Identifier.Name("x"), hidden, tag)
    def unpack(value: TypedExpr[Unit]) =
      TypedExpr.Match(
        value,
        NonEmptyList.one(
          TypedExpr.Branch(
            Pattern.Annotation(Pattern.Var(x.name), hidden),
            None,
            x
          )(using Region.empty)
        ),
        tag
      )
    def checked(body: TypedExpr[Unit]) =
      TestUtils.validateTypes(
        TypedExpr.Generic(
          TypedExpr.Quantification.Exists(NonEmptyList.one(b -> Kind.Type)),
          body
        ),
        Map(p -> source, q -> source),
        TypeEnv.empty
      )
    val fn = TypedExpr.AnnotatedLambda(
      NonEmptyList.of(x.name -> hidden, Identifier.Name("y") -> hidden),
      x,
      tag
    )
    val both = checked(
      TypedExpr.App(fn, NonEmptyList.of(unpack(p), unpack(q)), hidden, tag)
    )
    assert(
      renderErrors(both).contains("another match already supplied"),
      renderErrors(both)
    )
    val one = Lit.fromInt(1)
    val either = checked(
      TypedExpr.Match(
        TypedExpr.Literal(one, Type.IntType, tag),
        NonEmptyList.of(
          TypedExpr.Branch(Pattern.Literal(one), None, unpack(p))(using
            Region.empty
          ),
          TypedExpr.Branch(Pattern.WildCard, None, unpack(q))(using
            Region.empty
          )
        ),
        tag
      )
    )
    assert(either.isValid, renderErrors(either))
  }

  test(
    "a pattern introduces a higher-kinded existential at its declared kind"
  ) {
    val f = Type.Var.Bound("f")
    val g = Type.Var.Bound("g")
    val kind = Kind(Kind.Type.co)
    val source =
      Type.exists(List(f -> kind), Type.apply1(Type.TyVar(f), Type.IntType))
    val checked = validatePatternAnnotation(
      source,
      Type.apply1(Type.TyVar(g), Type.IntType)
    )
    assert(checked.isValid, renderErrors(checked))
  }

  test(
    "validateTypes does not name a hidden type with a type variable the scrutinee uses"
  ) {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val c = Type.Var.Bound("c")
    val e = Type.Var.Bound("e")
    // exists e. e -> a, with a and b in scope
    val scrut =
      Type.exists(List(e -> Kind.Type), fn(Type.TyVar(e), Type.TyVar(a)))
    val scope = List(a -> Kind.Type, b -> Kind.Type)

    // `a` was in scope before x was built, so it can't be the name of the
    // type x hides: this chooses e := a
    val bad =
      validatePatternAnnotationIn(
        scope,
        scrut,
        fn(Type.TyVar(a), Type.TyVar(a))
      )
    assert(bad.isInvalid, "expected invalid but got valid")

    // a type variable in scope that the scrutinee doesn't use can name it,
    // as can a local var of the annotation
    List(b, c).foreach { name =>
      val ok =
        validatePatternAnnotationIn(
          scope,
          scrut,
          fn(Type.TyVar(name), Type.TyVar(a))
        )
      assert(ok.isValid, renderErrors(ok))
    }
  }

  test(
    "validateTypes keeps a pattern annotation's binders apart from the scrutinee's"
  ) {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def scrutLike(arg: Type => Type, fa: Type.Var.Bound, ex: Type.Var.Bound) =
      Type.forAll(
        List(fa -> Kind.Type),
        fn(
          arg(Type.TyVar(fa)),
          listOf(
            Type.exists(
              List(ex -> Kind.Type),
              fn(Type.TyVar(fa), Type.TyVar(ex))
            )
          )
        )
      )
    // forall a. a -> List[exists b. a -> b]
    val scrut = scrutLike(identity, a, b)

    // the annotation's `a` is its own binder, not the scrutinee's `a`
    // solved to String
    val bad =
      validatePatternAnnotation(scrut, scrutLike(_ => Type.StrType, a, b))
    assert(bad.isInvalid, "expected invalid but got valid")

    val renamed = validatePatternAnnotation(
      scrut,
      scrutLike(identity, Type.Var.Bound("q"), Type.Var.Bound("r"))
    )
    assert(renamed.isValid, renderErrors(renamed))
  }

  private def polyId(r: Type.Var.Bound): Type =
    Type.forAll(List(r -> Kind.Type), fn(Type.TyVar(r), Type.TyVar(r)))

  test(
    "validateTypes instantiates a forall under a function argument of a pattern annotation"
  ) {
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

  test(
    "validateTypes instantiates a forall under a function argument of an arg's parameter"
  ) {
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
    val res = validateElaborated(te, names, TypeEnv.empty)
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

  test("an exact application still checks the local function's declared type") {
    val f =
      TypedExpr.Local(Identifier.Name("f"), fn(Type.IntType, Type.IntType), tag)
    val arg = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
    val app = TypedExpr.App(f, NonEmptyList.one(arg), Type.IntType, tag)
    val res = TestUtils.validateTypes(
      app,
      Map(f -> fn(Type.StrType, Type.StrType)),
      TypeEnv.empty
    )
    assert(res.isInvalid, renderErrors(res))
  }

  test(
    "validateTypes rejects inconsistent instantiation of the same free bound var across app args"
  ) {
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

  test(
    "validateTypes rejects inconsistent instantiation of the same free bound var across match branches"
  ) {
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

  test(
    "validateTypes rejects inconsistent instantiation of the same free bound var across recur args"
  ) {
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

  test(
    "validateTypes keeps a type variable in scope fixed in a pattern annotation"
  ) {
    val a = Type.Var.Bound("a")
    val scope = List(a -> Kind.Type)
    val scrut = listOf(Type.TyVar(a))

    // the caller chose `a`, and it might not be Int
    val bad = validatePatternAnnotationIn(scope, scrut, listOf(Type.IntType))
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("pattern annotation type mismatch"), err)

    val same = validatePatternAnnotationIn(scope, scrut, listOf(Type.TyVar(a)))
    assert(same.isValid, renderErrors(same))

    // a universal can still be instantiated, and an existential can still
    // be unpacked to a type variable in scope
    val b = Type.Var.Bound("b")
    val poly = validatePatternAnnotationIn(
      scope,
      Type.forAll(List(b -> Kind.Type), listOf(Type.TyVar(b))),
      listOf(Type.IntType)
    )
    assert(poly.isValid, renderErrors(poly))
    val unpacked = validatePatternAnnotationIn(
      scope,
      Type.exists(List(b -> Kind.Type), listOf(Type.TyVar(b))),
      listOf(Type.TyVar(a))
    )
    assert(unpacked.isValid, renderErrors(unpacked))
  }

  test(
    "validateTypes keeps a type variable in scope fixed in an application's result"
  ) {
    val b = Type.Var.Bound("b")
    val bType = Type.TyVar(b)
    // `f(y)` with type `resultType`, where `f: b -> List[b]` and `y: b`
    def check(resultType: Type) = {
      val fnType = fn(bType, listOf(bType))
      val f = TypedExpr.Local(Identifier.Name("f"), fnType, tag)
      val y = TypedExpr.Local(Identifier.Name("y"), bType, tag)
      val app = TypedExpr.App(f, NonEmptyList.one(y), resultType, tag)
      val names: Map[TypedExpr.Name[Unit], Type] = Map(f -> fnType, y -> bType)
      TestUtils.validateTypes(
        inScope(List(b -> Kind.Type), app),
        names,
        TypeEnv.empty
      )
    }

    val bad = check(listOf(Type.IntType))
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("application type mismatch"), err)

    val ok = check(listOf(bType))
    assert(ok.isValid, renderErrors(ok))
  }

  private val phantomToType: Kind = Kind(Kind.Type.phantom)
  private val coToType: Kind = Kind(Kind.Type.co)

  // `forall f: fKind. in(f)`
  private def forallHk(fKind: Kind)(in: Type => Type): Type = {
    val f = Type.Var.Bound("f")
    Type.forAll(List(f -> fKind), in(Type.TyVar(f)))
  }

  test("validateTypes kind-checks a type parameter solved from an app arg") {
    // `g(xs)` where `g: forall f: fKind. f[Int] -> Int` and `xs: List[Int]`
    def check(fKind: Kind) = {
      val fnType =
        forallHk(fKind)(f => fn(Type.apply1(f, Type.IntType), Type.IntType))
      val g = TypedExpr.Local(Identifier.Name("g"), fnType, tag)
      val xs = TypedExpr.Local(Identifier.Name("xs"), listOf(Type.IntType), tag)
      val app = TypedExpr.App(g, NonEmptyList.one(xs), Type.IntType, tag)
      val names: Map[TypedExpr.Name[Unit], Type] =
        Map(g -> fnType, xs -> listOf(Type.IntType))
      validateElaborated(app, names, TypeEnv.empty)
    }

    // List is covariant, so it can't solve a phantom `f`
    val bad = check(phantomToType)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("application type mismatch"), err)

    val ok = check(coToType)
    assert(ok.isValid, renderErrors(ok))
  }

  test("validateTypes kind-checks a universal instantiated at a reference") {
    def bound(fKind: Kind) = forallHk(fKind)(f => Type.apply1(f, Type.IntType))

    val bad = validateLocalRef(bound(phantomToType), listOf(Type.IntType))
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("local type mismatch"), err)

    val ok = validateLocalRef(bound(coToType), listOf(Type.IntType))
    assert(ok.isValid, renderErrors(ok))
  }

  test(
    "validateTypes kind-checks a universal instantiated by a pattern annotation"
  ) {
    def scrut(fKind: Kind) = forallHk(fKind)(f => Type.apply1(f, Type.IntType))

    val bad =
      validatePatternAnnotation(scrut(phantomToType), listOf(Type.IntType))
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("pattern annotation type mismatch"), err)

    val ok = validatePatternAnnotation(scrut(coToType), listOf(Type.IntType))
    assert(ok.isValid, renderErrors(ok))
  }

  test(
    "validateTypes kind-checks a universal of a pattern annotation on a contravariant path"
  ) {
    // `match x: case (_: (forall g: gKind. g[Int] -> g[String]) -> Int): 1`
    // where `x: (List[Int] -> List[String]) -> Int`. The annotation's `g` is
    // chosen, as `List`, so the branch could pass a phantom coercion to `x`.
    def ann(gKind: Kind) =
      fn(
        forallHk(gKind)(g =>
          fn(Type.apply1(g, Type.IntType), Type.apply1(g, Type.StrType))
        ),
        Type.IntType
      )
    val scrut = fn(fn(listOf(Type.IntType), listOf(Type.StrType)), Type.IntType)

    val bad = validatePatternAnnotation(scrut, ann(phantomToType))
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("pattern annotation type mismatch"), err)

    val ok = validatePatternAnnotation(scrut, ann(coToType))
    assert(ok.isValid, renderErrors(ok))
  }

  test(
    "validateTypes kind-checks a type parameter solved from an application's result"
  ) {
    val intList = TypeAlias(
      PackageName.parts("TypeValidatorTest"),
      TypeName(Constructor("IntList")),
      Nil,
      listOf(Type.IntType)
    )
    val env = TypeEnv.empty.addTypeAlias(intList)
    // `mk(1)` with type `resultType`, where `mk: forall f: fKind. Int -> f[Int]`
    def check(fKind: Kind, resultType: Type) = {
      val fnType =
        forallHk(fKind)(f => fn(Type.IntType, Type.apply1(f, Type.IntType)))
      val mk = TypedExpr.Local(Identifier.Name("mk"), fnType, tag)
      val one = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
      val app = TypedExpr.App(mk, NonEmptyList.one(one), resultType, tag)
      val names: Map[TypedExpr.Name[Unit], Type] = Map(mk -> fnType)
      validateElaborated(app, names, env)
    }

    // solved before the args are checked
    val bad = check(phantomToType, listOf(Type.IntType))
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("application type mismatch"), err)
    val ok = check(coToType, listOf(Type.IntType))
    assert(ok.isValid, renderErrors(ok))

    // solved only when the result is checked, after expanding the alias
    val aliased = Type.TyConst(intList.toTypeConst)
    val badAliased = check(phantomToType, aliased)
    val errAliased = renderErrors(badAliased)
    assert(badAliased.isInvalid, s"expected invalid but got valid: $errAliased")
    assert(errAliased.contains("application type mismatch"), errAliased)
    val okAliased = check(coToType, aliased)
    assert(okAliased.isValid, renderErrors(okAliased))
  }

  // `enum Foo[a]: Bar[b](b: b, fn: b -> a)`
  private lazy val fooEnv: TypeEnv[Kind.Arg] =
    TestUtils.checkEnvExpr(
      """#
enum Foo[a]:
  Bar[b](b: b, fn: b -> a)

x = 1
"""
    )((env, _) => env)

  // `match fa: case Bar(x: hidden, f: hidden -> param): 1` where
  // `fa: Foo[param]`, with `a` and `b` in scope
  private def validateBarUnpack(param: Type, hidden: Type) =
    validateBarUnpackIn(
      List(Type.Var.Bound("a") -> Kind.Type, Type.Var.Bound("b") -> Kind.Type),
      param,
      hidden,
      Nil,
      Type.IntType,
      true
    )

  private def fooOf(param: Type): Type =
    Type.apply1(
      Type.TyConst(
        Type.Const.Defined(TestUtils.testPackage, TypeName(Constructor("Foo")))
      ),
      param
    )

  // as validateBarUnpack, under a Generic binding `scope`, with `locals` in
  // scope and a body of type `resultType`; `f` is a wildcard unless
  // `bindFn`
  private def validateBarUnpackIn(
      scope: List[(Type.Var.Bound, Kind)],
      param: Type,
      hidden: Type,
      locals: List[(TypedExpr.Local[Unit], Type)],
      resultType: Type,
      bindFn: Boolean
  ) = {
    val (fa, m) = barUnpackMatch(param, hidden, resultType, bindFn)
    val names: Map[TypedExpr.Name[Unit], Type] =
      Map[TypedExpr.Name[Unit], Type](fa -> fa.tpe) ++ locals
    validateElaborated(inScope(scope, m), names, fooEnv)
  }

  // `fa: Foo[param]` and the match of validateBarUnpackIn on it
  private def barUnpackMatch(
      param: Type,
      hidden: Type,
      resultType: Type,
      bindFn: Boolean
  ): (TypedExpr.Local[Unit], TypedExpr[Unit]) = {
    val fa = TypedExpr.Local(Identifier.Name("fa"), fooOf(param), tag)
    val pattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (TestUtils.testPackage, Constructor("Bar")),
        List(
          Pattern.Annotation(Pattern.Var(Identifier.Name("x")), hidden),
          if (bindFn)
            Pattern
              .Annotation(Pattern.Var(Identifier.Name("f")), fn(hidden, param))
          else Pattern.WildCard
        )
      )
    // the body is `x` when the match has the hidden type
    val body =
      if (resultType.sameAs(hidden))
        TypedExpr.Local(Identifier.Name("x"), hidden, tag)
      else TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
    val m = TypedExpr.Match(
      fa,
      NonEmptyList.one(
        TypedExpr.Branch(pattern, None, body)(using Region.empty)
      ),
      tag
    )
    (fa, m)
  }

  test(
    "validateTypes does not choose a constructor's existential in a pattern annotation"
  ) {
    // `Bar`'s `b` might not be Int, even with a type variable `b` in scope
    val bad = validateBarUnpack(Type.IntType, Type.IntType)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("pattern annotation type mismatch"), err)

    // unpacking: the type variable `a` names the hidden type
    val ok = validateBarUnpack(Type.IntType, Type.TyVar(Type.Var.Bound("a")))
    assert(ok.isValid, renderErrors(ok))
  }

  test(
    "validateTypes keeps a constructor's existential apart from the type args"
  ) {
    // the scrutinee is `Foo[b]`: substituting `b` for `Foo`'s `a` must not
    // capture `Bar`'s `b`, so `fn: b -> a` is `exists b1. b1 -> b`
    val res = validateBarUnpack(
      Type.TyVar(Type.Var.Bound("b")),
      Type.TyVar(Type.Var.Bound("a"))
    )
    assert(res.isValid, renderErrors(res))
  }

  // `enum P: Pair[b, c](x: b, f: c -> Int)`
  private lazy val pairEnv: TypeEnv[Kind.Arg] =
    TestUtils.checkEnvExpr(
      """#
enum P:
  Pair[b, c](x: b, f: c -> Int)

z = 1
"""
    )((env, _) => env)

  test("validateTypes rejects naming two constructor type parameters alike") {
    val a = Type.Var.Bound("a")
    val q = Type.Var.Bound("q")
    // `match p: case Pair(x: xName, f: fName -> Int): 1` with `a` and `q` in scope
    def check(xName: Type.Var.Bound, fName: Type.Var.Bound) = {
      val pType = Type.TyConst(
        Type.Const.Defined(TestUtils.testPackage, TypeName(Constructor("P")))
      )
      val p = TypedExpr.Local(Identifier.Name("p"), pType, tag)
      val pattern: Pattern[(PackageName, Constructor), Type] =
        Pattern.PositionalStruct(
          (TestUtils.testPackage, Constructor("Pair")),
          List(
            Pattern
              .Annotation(Pattern.Var(Identifier.Name("x")), Type.TyVar(xName)),
            Pattern.Annotation(
              Pattern.Var(Identifier.Name("f")),
              fn(Type.TyVar(fName), Type.IntType)
            )
          )
        )
      val body = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
      val m = TypedExpr.Match(
        p,
        NonEmptyList.one(
          TypedExpr.Branch(pattern, None, body)(using Region.empty)
        ),
        tag
      )
      val names: Map[TypedExpr.Name[Unit], Type] = Map(p -> pType)
      validateElaborated(
        inScope(List(a -> Kind.Type, q -> Kind.Type), m),
        names,
        pairEnv
      )
    }

    // `b` and `c` might be different types, so `f(x)` would be unsound
    val bad = check(a, a)
    val err = renderErrors(bad)
    assert(bad.isInvalid, s"expected invalid but got valid: $err")
    assert(
      err.contains("different hidden types with the same type variable a"),
      err
    )

    val ok = check(a, q)
    assert(ok.isValid, renderErrors(ok))
  }

  test(
    "validateTypes rejects naming a constructor type parameter with a type in use"
  ) {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val scope = List(a -> Kind.Type)

    // the scrutinee is `Foo[a]`: naming `Bar`'s `b` as `a` too would make
    // `fn: b -> a` an `a -> a`. Binding `f` already fails to widen
    // (existentialUnpacks), and without `f` the pattern's names are checked.
    List(
      true -> "pattern annotation type mismatch",
      false -> "which already names a type here"
    )
      .foreach { case (bindFn, message) =>
        val inScrutinee =
          validateBarUnpackIn(scope, aType, aType, Nil, Type.IntType, bindFn)
        val err = renderErrors(inScrutinee)
        assert(inScrutinee.isInvalid, s"expected invalid but got valid: $err")
        assert(err.contains(message), err)
      }

    // a local `y: a` is in scope
    val y = TypedExpr.Local(Identifier.Name("y"), aType, tag)
    val inLocal = validateBarUnpackIn(
      scope,
      Type.IntType,
      aType,
      List(y -> aType),
      Type.IntType,
      true
    )
    assert(inLocal.isInvalid, "expected invalid but got valid")
    assert(renderErrors(inLocal).contains("which already names a type here"))

    // the match has type `a`, which a forall binds, so the hidden type would
    // leave the match as any type the caller chose
    val inResult =
      validateBarUnpackIn(scope, Type.IntType, aType, Nil, aType, true)
    assert(inResult.isInvalid, "expected invalid but got valid")
    assert(renderErrors(inResult).contains("which already names a type here"))

    // a name used nowhere else is fine, even one a forall binds
    val fresh =
      validateBarUnpackIn(scope, Type.IntType, aType, Nil, Type.IntType, true)
    assert(fresh.isValid, renderErrors(fresh))
  }

  test(
    "validateTypes lets a hidden type leave the match into a Generic that packs it"
  ) {
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    // `match fa: case Bar(x: a, f: a -> Int): x`, of type `a`
    val (fa, m) = barUnpackMatch(Type.IntType, aType, aType, true)
    def packA(te: TypedExpr[Unit]): TypedExpr[Unit] =
      TypedExpr.Generic(
        TypedExpr.Quantification.Exists(NonEmptyList.one(a -> Kind.Type)),
        te
      )
    def lambda(body: TypedExpr[Unit]): TypedExpr[Unit] =
      TypedExpr.AnnotatedLambda(NonEmptyList.one(fa.name -> fa.tpe), body, tag)
    def validate(te: TypedExpr[Unit]) =
      validateElaborated(te, Map(fa -> fa.tpe), fooEnv)

    // `exists a. a`: the Generic packs the hidden type again
    val packed = validate(packA(m))
    assert(packed.isValid, renderErrors(packed))

    // inside a function whose type doesn't have `a`, as when quantifyFree
    // binds the hidden type of a match in a def's body
    val y = Identifier.Name("y")
    val one = TypedExpr.Literal(Lit.Integer(1), Type.IntType, tag)
    val inFn = validate(
      packA(lambda(TypedExpr.Let(y, m, one, RecursionKind.NonRecursive, tag)))
    )
    assert(inFn.isValid, renderErrors(inFn))

    // `exists a. Foo[Int] -> a` would say every call returns the same hidden
    // type
    val perCall = validate(packA(lambda(m)))
    val err = renderErrors(perCall)
    assert(perCall.isInvalid, s"expected invalid but got valid: $err")
    assert(err.contains("which already names a type here"), err)
  }

  test(
    "validateTypes accepts what inference gives a match whose hidden type leaves it"
  ) {
    val foo = """#
enum Foo[a]:
  Bar[b](b: b, fn: b -> a)

"""
    List(
      // quantifyFree binds `b` around the let's value
      """
def use(foo: Foo[Int]) -> Int:
  pair = match foo:
    case Bar(x, f): (x, f)
  (y, g) = pair
  g(y)
""",
      // and around a match's scrutinee
      """
def use(foo: Foo[Int]) -> Int:
  match (match foo:
      case Bar(x, f): (x, f)):
    case (y, g): g(y)
""",
      // and around the def, outside the function
      """
def ignore(t: t) -> Int:
  _ = t
  0

def use(foo: Foo[Int]) -> Int:
  ignore(match foo:
    case Bar(x, _): x)
"""
    ).foreach { src =>
      // checkLast validates every let
      TestUtils.checkLast(foo + src)(_ => ())
    }
  }

  test("validateTypes rejects a witness whose kind it cannot check") {
    // `f(x)` where `f: forall t. t -> Int` and `x: Dep::Foo`, a type from a
    // package the environment doesn't have
    val t = Type.Var.Bound("t")
    val fnType =
      Type.forAll(List(t -> Kind.Type), fn(Type.TyVar(t), Type.IntType))
    val depFoo = Type.TyConst(
      Type.Const.Defined(PackageName.parts("Dep"), TypeName(Constructor("Foo")))
    )
    val f = TypedExpr.Local(Identifier.Name("f"), fnType, tag)
    val x = TypedExpr.Local(Identifier.Name("x"), depFoo, tag)
    val app = TypedExpr.App(f, NonEmptyList.one(x), Type.IntType, tag)
    val names: Map[TypedExpr.Name[Unit], Type] = Map(f -> fnType, x -> depFoo)
    val res = validateElaborated(app, names, TypeEnv.empty)
    assert(res.isInvalid)
  }

  test(
    "validateTypes accepts a solution that mentions a binder of the target"
  ) {
    val a = Type.Var.Bound("a")
    val x = Type.Var.Bound("x")
    // forall a. List[a]
    val nilType = Type.forAll(List(a -> Kind.Type), listOf(Type.TyVar(a)))
    // forall x. List[Option[x]], which solves `a := Option[x]`
    val target = Type.forAll(
      List(x -> Kind.Type),
      listOf(Type.apply1(Type.OptionType, Type.TyVar(x)))
    )

    val arg = validateArg(target, nilType)
    assert(arg.isValid, renderErrors(arg))

    val ann = validatePatternAnnotation(nilType, target)
    assert(ann.isValid, renderErrors(ann))
  }
}
