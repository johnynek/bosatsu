package dev.bosatsu.rankn

import cats.Id
import cats.data.NonEmptyList
import dev.bosatsu.{
  Identifier,
  Kind,
  PackageName,
  Par,
  Parser,
  Region,
  TestUtils,
  TypeName,
  TypeRef,
  TypeRefConverter
}
import Type.Var.Bound

class InferSubtypeProofTest extends munit.FunSuite {
  import SubtypeProof.Derivation._

  private def parse(input: String): Type =
    TypeRefConverter[Id](Parser.unsafeParse(TypeRef.parser, input))(n =>
      Type.Const.predef(n.asString)
    )

  private def prove(
      left: Type,
      right: Type,
      env: TypeEnv[Kind.Arg],
      scope: Map[Bound, Kind]
  ): Either[Infer.Error, SubtypeProof] =
    Infer
      .subtypeProof(left, right, scope, Region.empty, Region.empty)
      .runFully(
        Map.empty,
        Map.empty,
        Type.builtInKinds ++ env.toKindMap,
        env.allTypeAliases.iterator
          .map(alias => alias.toTypeConst -> alias)
          .toMap
      )

  private def check(left: String, right: String): SubtypeProof = {
    val l = parse(left)
    val r = parse(right)
    val proof = prove(l, r, TypeEnv.empty, Map.empty)
      .fold(err => fail(err.toString), identity)
    assertEquals(
      proof.validate(TypeEnv.empty, l, r, Map.empty),
      Right(()),
      s"$left <: $right"
    )
    proof
  }

  test("scope closes over a witness solved to a universal skolem") {
    check("forall a. a -> a", "forall b. b -> exists c. c") match {
      case ForallRight(names, ForallLeft(types, _)) =>
        assertEquals(types.head, Type.TyVar(names.head))
      case proof => fail(s"expected a scoped instantiation, got $proof")
    }
  }

  test("an existential opening can supply the witness of a new package") {
    check("exists a. (a, a -> Int)", "exists b. (b, b -> exists c. c)") match {
      case ExistsLeft(names, ExistsRight(types, _)) =>
        assertEquals(types.head, Type.TyVar(names.head))
      case proof => fail(s"expected a scoped repacking, got $proof")
    }
  }

  test("existential openings can nest inside covariant results") {
    check(
      "exists a. (a, a -> List[exists b. (b, b -> a)])",
      "exists a. (a, a -> List[exists b. (b, b -> exists c. c)])"
    )
  }

  test("rebasing across a prenex rewrite requires the same witness scope") {
    val actual = parse("forall a. Int -> a -> a")
    val declared = parse("Int -> (forall a. a -> a)")
    assertEquals(
      Rebase(declared, Same)
        .validate(TypeEnv.empty, actual, declared, Map.empty),
      Right(())
    )

    val perCall = parse("Int -> (exists a. (a, a -> Int))")
    val shared = parse("exists a. Int -> (a, a -> Int)")
    assert(
      Rebase(shared, Same)
        .validate(TypeEnv.empty, perCall, shared, Map.empty)
        .isLeft
    )
  }

  test("deep skolemization records its covariant path") {
    check(
      "forall a. List[a -> Int]",
      "List[forall b. b -> exists c. c]"
    ) match {
      case LiftForall(path, _) => assertEquals(path, NonEmptyList.one(0))
      case proof => fail(s"expected a lift through List, got $proof")
    }
    val contra = parse("(forall a. a) -> Int")
    // the argument, counted from the last one: a contravariant place
    val forged = LiftForall(NonEmptyList.one(1), Same)
    assert(forged.validate(TypeEnv.empty, contra, contra, Map.empty).isLeft)
  }

  test("a covariant alias exposes its forall before source specialization") {
    val alias = TypeAlias(
      PackageName.parts("ProofTest"),
      TypeName(Identifier.Constructor("Poly")),
      Nil,
      parse("forall a. a -> a")
    )
    val env = TypeEnv.empty.addTypeAlias(alias)
    val l = parse("forall a. List[a -> a]")
    val r = Type.apply1(Type.ListType, alias.toTypeTyConst)
    val proof =
      prove(l, r, env, Map.empty).fold(err => fail(err.toString), identity)
    assertEquals(proof.validate(env, l, r, Map.empty), Right(()))
  }

  test(
    "invariant arguments preserve both judgments behind quantified aliases"
  ) {
    val pack = PackageName.parts("ProofTest")
    def alias(name: String, body: String) =
      TypeAlias(pack, TypeName(Identifier.Constructor(name)), Nil, parse(body))
    val lifted = alias("Lifted", "forall a. Int -> a")
    val nested = alias("Nested", "Int -> (forall a. a)")
    val box = DefinedType(
      pack,
      TypeName(Identifier.Constructor("Box")),
      List(Bound("a") -> Kind.Type.in),
      Nil
    )
    val env = TypeEnv.empty
      .addDefinedType(box)
      .addTypeAlias(lifted)
      .addTypeAlias(nested)
    def boxed(tpe: Type): Type =
      Type.apply1(box.toTypeTyConst, Type.apply1(Type.ListType, tpe))

    val l = boxed(lifted.toTypeTyConst)
    val r = boxed(nested.toTypeTyConst)
    val proof =
      prove(l, r, env, Map.empty).fold(err => fail(err.toString), identity)
    assertEquals(proof.validate(env, l, r, Map.empty), Right(()))
  }

  test("negative argument compares in the reverse direction") {
    val proof = check("(exists a. a) -> Int", "Int -> Int")
    assert(
      SubtypeProof
        .steps(proof)
        .contains(SubtypeProof.Step.ExistsRight(NonEmptyList.one(Type.IntType)))
    )
    check("List[(exists a. a) -> Int]", "List[Int -> Int]")
  }

  test(
    "higher-kinded witnesses can have more specific variance than their binder"
  ) {
    val witness = NonEmptyList.one[Type](Type.ListType)
    assertEquals(
      check("forall f: * -> *. f", "List"),
      ForallLeft(witness, Same)
    )
    assertEquals(
      check("List", "exists f: * -> *. f"),
      ExistsRight(witness, Same)
    )

    val poly = parse("forall f: * -> *. f")
    assert(prove(poly, Type.IntType, TypeEnv.empty, Map.empty).isLeft)
    assert(
      ForallLeft(NonEmptyList.one(Type.IntType), Same)
        .validate(TypeEnv.empty, poly, Type.IntType, Map.empty)
        .isLeft
    )
  }

  test("even reflexive subtype judgments require well-kinded endpoints") {
    val invalid = parse("Int[Int]")
    assert(prove(invalid, invalid, TypeEnv.empty, Map.empty).isLeft)
    assert(Same.validate(TypeEnv.empty, invalid, invalid, Map.empty).isLeft)
  }

  test("scope supplied by the caller can be used as a witness") {
    val l = parse("forall a. a")
    val b = Bound("b")
    val r = Type.TyVar(b)
    val scope = Map(b -> Kind.Type)
    val proof = prove(l, r, TypeEnv.empty, scope)
      .fold(err => fail(err.toString), identity)
    assertEquals(proof, ForallLeft(NonEmptyList.one(r), Same))
    assertEquals(proof.validate(TypeEnv.empty, l, r, scope), Right(()))
    assert(proof.validate(TypeEnv.empty, l, r, Map.empty).isLeft)
    assert(prove(parse("exists a. a"), r, TypeEnv.empty, scope).isLeft)
  }

  test("an existential witness cannot depend on a universal inside it") {
    val l = parse("List[forall a. (a -> a, a -> a)]")
    val r = parse("exists b. List[forall a. (a -> b, b -> a)]")
    assert(prove(l, r, TypeEnv.empty, Map.empty).isLeft)
  }

  test("expanding an alias cannot move a universal outside an existential") {
    val a = Bound("a")
    val alias = TypeAlias(
      PackageName.parts("ProofTest"),
      TypeName(Identifier.Constructor("G")),
      List(a -> Kind.Type.in),
      parse("forall b. (b -> a, a -> b)")
    )
    val env = TypeEnv.empty.addTypeAlias(alias)
    val perType = parse("forall b. exists a. (b -> a, a -> b)")
    val uniform = Type.exists(
      NonEmptyList.one(a -> Kind.Type),
      Type.apply1(alias.toTypeTyConst, Type.TyVar(a))
    )
    assert(Same.validate(env, perType, uniform, Map.empty).isLeft)
    assert(
      Rebase(uniform, Same).validate(env, perType, uniform, Map.empty).isLeft
    )
    assert(prove(perType, uniform, env, Map.empty).isLeft)
  }

  test("applying a higher-kinded witness can expose an alias") {
    val alias = TypeAlias(
      PackageName.parts("ProofTest"),
      TypeName(Identifier.Constructor("Box")),
      List(Bound("a") -> Kind.Type.co),
      parse("List[a]")
    )
    val env = TypeEnv.empty.addTypeAlias(alias)
    val left = parse("forall f: +* -> *. f[Int]")
    val right = parse("List[Int]")
    val proof = ForallLeft(NonEmptyList.one(alias.toTypeTyConst), Same)
    assertEquals(proof.validate(env, left, right, Map.empty), Right(()))
  }

  test("replay checks witness kinds after alias expansion") {
    val alias = TypeAlias(
      PackageName.parts("ProofTest"),
      TypeName(Identifier.Constructor("Hidden")),
      Nil,
      parse("exists a. a")
    )
    val env = TypeEnv.empty.addTypeAlias(alias)
    val left = Type.IntType
    val right = alias.toTypeTyConst
    val proof = prove(left, right, env, Map.empty)
      .fold(err => fail(err.toString), identity)
    assertEquals(proof.validate(env, left, right, Map.empty), Right(()))
    val illKinded = ExistsRight(NonEmptyList.one(Type.ListType), Same)
    assert(illKinded.validate(env, left, right, Map.empty).isLeft)
  }

  test("an existential packs at the bound its variance allows") {
    // each call hides its own type, and every one of them takes forall a. a
    check(
      "Unit -> exists a. (a -> Int)",
      "exists a. Unit -> (a -> Int)"
    ) match {
      case ExistsRight(types, _) =>
        assertEquals(types.toList, List(Type.bottom))
      case proof => fail(s"expected a pack at the bottom type, got $proof")
    }
    // one variable at each bound
    check(
      "Unit -> exists a, b. (a -> Int, List[b])",
      "exists a, b. Unit -> (a -> Int, List[b])"
    ) match {
      case ExistsRight(types, _) =>
        assertEquals(types.toList, List(Type.bottom, Type.top))
      case proof => fail(s"expected a pack at both bounds, got $proof")
    }
    // a variable that occurs both ways has no bound
    val left = parse("Unit -> exists a. (a, a -> Int)")
    val right = parse("exists a. Unit -> (a, a -> Int)")
    assert(prove(left, right, TypeEnv.empty, Map.empty).isLeft)
    // and the other direction needs no bound at all
    check("exists a. Unit -> (a, a -> Int)", "Unit -> exists a. (a, a -> Int)")
  }

  // Issue 2586. No one type is what every argument, or every item, hides,
  // so a meta can't be the instance. The least instance of the forall is.
  test(
    "a forall is instantiated at a bound where the other side hides a type in each of many places"
  ) {
    def witnesses(left: String, right: String): List[Type] =
      check(left, right) match {
        case ForallLeft(ws, _) => ws.toList
        case proof             => fail(s"expected an instantiation, got $proof")
      }
    // a is contravariant in the function's type, so the least instance has
    // the greatest a
    assertEquals(
      witnesses("forall a. List[a] -> Int", "(exists a. List[a]) -> Int"),
      List(Type.top)
    )
    assertEquals(
      witnesses(
        "forall a. (List[a], List[a]) -> Int",
        "(exists a. List[a], exists a. List[a]) -> Int"
      ),
      List(Type.top)
    )
    assertEquals(
      witnesses(
        "forall a. List[List[a]] -> Int",
        "List[exists a. List[a]] -> Int"
      ),
      List(Type.top)
    )
    // and covariant here, so it has the least
    assertEquals(
      witnesses("forall a. (a -> Int) -> Int", "(exists a. (a -> Int)) -> Int"),
      List(Type.bottom)
    )
    // both ways: there is no least instance, and one of the bounds works
    assertEquals(
      witnesses(
        "forall a. List[a] -> List[a]",
        "(exists a. List[a]) -> exists a. List[a]"
      ),
      List(Type.top)
    )
    // b is solved for, as it was, and a is at its bound
    assertEquals(
      witnesses(
        "forall a, b. (List[a], b) -> b",
        "(exists a. List[a], Int) -> Int"
      ),
      List(Type.top, Type.IntType: Type)
    )
    // under a constructor
    check(
      "List[forall a. List[a] -> Int]",
      "List[(exists a. List[a]) -> Int]"
    ): Unit
  }

  test("an existential under a constructor packs at its bound") {
    check(
      "List[Unit -> exists a. (a -> Int)]",
      "List[exists a. Unit -> (a -> Int)]"
    ): Unit
  }

  test("packing at a bound still infers higher-kinded witnesses") {
    check(
      "Unit -> exists a. (a -> Int, List[Int])",
      "exists a, f: +* -> *. Unit -> (a -> Int, f[Int])"
    ) match {
      case ExistsRight(witnesses, _) =>
        assertEquals(witnesses.toList, List(Type.bottom, Type.ListType: Type))
      case proof =>
        fail(
          s"expected a pack at the bound with List as the other witness, got $proof"
        )
    }
  }

  test(
    "a bound does not prove a judgment that does not hold, or one that fails over no hidden type"
  ) {
    def unproved(left: String, right: String): Unit =
      assert(
        prove(parse(left), parse(right), TypeEnv.empty, Map.empty).isLeft,
        s"$left <: $right"
      )
    // the variable is both ways in what each call hides
    unproved(
      "Unit -> exists a. (a, a -> Int)",
      "exists a. Unit -> (a, a -> Int)"
    )
    // a := exists x. x for the argument, and then the result is too big
    unproved("forall a. List[a] -> List[a]", "(exists b. List[b]) -> List[Int]")
    unproved("forall a. (List[a], a) -> a", "(exists b. List[b], Int) -> Int")
    // This one holds, with a := exists x. x. But Int and String differ for
    // no hidden type, and that is what a type error is for.
    unproved("forall a. (a, a) -> Int", "(Int, String) -> Int")
  }

  test("the bound rule has no witness for a hidden type constructor") {
    // top and bottom are types of kind Type
    val left = parse("Unit -> exists f: * -> *. (f[Int] -> Int)")
    val right = parse("exists f: * -> *. Unit -> (f[Int] -> Int)")
    assert(prove(left, right, TypeEnv.empty, Map.empty).isLeft)
  }

  // No type in the environment has the kind `-* -> 👻* -> *`, so a proof
  // could not name a witness for a binder of that kind. A binder nothing
  // uses needs none: the proof goes through the type without it.
  test("an unused binder needs no witness, whatever its kind") {
    // a forall on the left: Rebase restates it without the binder
    check(
      "forall t3: -* -> 👻* -> *. (exists x. x) -> Int",
      "Int -> Int"
    ) match {
      case Rebase(source, _) =>
        assertEquals(source, parse("(exists x. x) -> Int"))
      case proof => fail(s"expected the left restated, got $proof")
    }
    // with a binder that is used, and has to be instantiated
    check(
      "forall t3: -* -> 👻* -> *, a. (a, exists x. x) -> a",
      "(Int, Int) -> Int"
    ) match {
      case Rebase(source, ForallLeft(witnesses, _)) =>
        assertEquals(source, parse("forall a. (a, exists x. x) -> a"))
        assertEquals(witnesses.toList, List(Type.IntType: Type))
      case proof =>
        fail(s"expected the left restated and then instantiated, got $proof")
    }
    // an exists on the right: the proof ends at the type without the binder
    check(
      "forall a. List[(String, a) -> Int]",
      "exists t3: -* -> 👻* -> *. List[forall t1. (String, t1) -> Int]"
    ) match {
      case Trans(middle, _, Same) =>
        assertEquals(middle, parse("List[forall t1. (String, t1) -> Int]"))
      case proof =>
        fail(
          s"expected a proof through the type without the binder, got $proof"
        )
    }
    // only the unused binder of a block is dropped: a still gets a witness
    check(
      "List[forall t1. (String, t1) -> Int]",
      "exists t3: -* -> 👻* -> *, a. List[forall t1. (a, t1) -> Int]"
    ) match {
      case Trans(middle, ExistsRight(witnesses, _), Same) =>
        assertEquals(middle, parse("exists a. List[forall t1. (a, t1) -> Int]"))
        assertEquals(witnesses.toList, List(Type.StrType: Type))
      case proof => fail(s"expected a witness for a alone, got $proof")
    }
    // Dropping the unused forall lets the two existential blocks pack together.
    check(
      "List[forall t1. (String, (Int, t1)) -> Int]",
      "exists a. forall u: -* -> 👻* -> *. exists b. List[forall t1. (a, (b, t1)) -> Int]"
    ) match {
      case Trans(middle, ExistsRight(witnesses, _), Same) =>
        assertEquals(
          middle,
          parse("exists a, b. List[forall t1. (a, (b, t1)) -> Int]")
        )
        assertEquals(
          witnesses.toList,
          List(Type.StrType: Type, Type.IntType: Type)
        )
      case proof => fail(s"expected both witnesses in one pack, got $proof")
    }
    // both sides at once
    check(
      "forall u: -* -> 👻* -> *, a. List[(String, a) -> Int]",
      "exists t3: -* -> 👻* -> *. List[forall t1. (String, t1) -> Int]"
    ): Unit
  }

  test("a witness nothing constrains is filled in by its kind") {
    var found: Option[TypeEnv[Kind.Arg]] = None
    Par.withEC {
      TestUtils.testInferred(
        List("""package Test

export (Ph(), PhK(), PhOdd(), main)

struct Ph[a: 👻*](n: Int)
struct PhK[f: 👻(* -> *)](n: Int)
struct PhOdd[f: 👻((* -> *) -> (* -> *) -> (* -> *) -> *)](n: Int)

main = 1
"""),
        "Test",
        (pm, pack) => found = Some(pm.toMap(pack).types)
      )
    }
    val env = found.getOrElse(fail("no types"))
    def con(name: String): Type.TyConst =
      Type.TyConst(
        Type.Const.Defined(PackageName.parse("Test").get, TypeName(name))
      )
    val v = Bound("v")
    val b = Bound("b")
    val g = Bound("g")
    val idAll = Type.forAll(
      NonEmptyList.one(b -> Kind.Type),
      Type.Fun(NonEmptyList.one(Type.TyVar(b)), Type.TyVar(b))
    )
    val idInt = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    // forall v. (P[v], forall b. b -> b)  <:  (P[at], Int -> Int)
    // The phantom argument compares nothing, so nothing says what v is.
    def judgment(phantom: String, kind: Kind, at: Type): (Type, Type) =
      (
        Type.forAll(
          NonEmptyList.one(v -> kind),
          Type.Tuple(List(Type.TyApply(con(phantom), Type.TyVar(v)), idAll))
        ),
        Type.Tuple(List(Type.TyApply(con(phantom), at), idInt))
      )
    def witness(
        left: Type,
        right: Type,
        scope: Map[Bound, Kind]
    ): Either[Infer.Error, Type] =
      prove(left, right, env, scope).map {
        case proof @ ForallLeft(witnesses, _) =>
          assertEquals(proof.validate(env, left, right, scope), Right(()))
          witnesses.head
        case proof => fail(s"expected an instantiation, got $proof")
      }

    // Int does for a type
    val (l1, r1) = judgment("Ph", Kind.Type, Type.StrType)
    assertEquals(witness(l1, r1, Map.empty), Right(Type.IntType))
    // a type constructor of the kind does for one, where there is one
    val unary = Kind(Kind.Type.in)
    val (l2, r2) = judgment("PhK", unary, Type.ListType)
    assert(witness(l2, r2, Map.empty).isRight)
    // and there is no proof where there is none
    val odd = Kind(unary.in, unary.in, unary.in)
    val (l3, r3) = judgment("PhOdd", odd, Type.TyVar(g))
    assert(prove(l3, r3, env, Map(g -> odd)).isLeft)
  }

  test("the proof of the bound rule is the one its comment walks through") {
    import SubtypeProof.Argument.{Co, Contra}
    // This is the derivation in the comment on Infer.deriveSubtypeOrBound.
    // Keep the two in step.
    //
    // Each call hides its own type `s`. A function that takes `s` is also
    // one that takes the bottom type, which instantiates to `s`.
    check(
      "Bool -> exists a. (a -> Int)",
      "exists a. Bool -> (a -> Int)"
    ) match {
      case ExistsRight(witnesses, inFunction) =>
        assertEquals(witnesses.toList, List(Type.bottom))
        inFunction match {
          case Apply(Same, Co(ExistsLeft(hidden, inResult))) =>
            val s: Type = Type.TyVar(hidden.head)
            assertEquals(
              inResult,
              Apply(
                Apply(Same, Contra(ForallLeft(NonEmptyList.one(s), Same))),
                Co(Same)
              )
            )
          case proof => fail(s"expected an opening in the result, got $proof")
        }
      case proof => fail(s"expected a pack at the bottom type, got $proof")
    }
  }
}
