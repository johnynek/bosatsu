package dev.bosatsu

import cats.data.NonEmptyList
import cats.Hash
import dev.bosatsu.rankn.{Infer, SubtypeProof, Type, TypeEnv}

/** Once inference has accepted a term, nothing after it rejects the term or
  * declines to rewrite it. A step that lacks a proof leaves the annotation's
  * evidence unrecorded, and TypeValidator finds the proof again or reports that
  * there is none.
  */
class RewriteEvidenceTest extends munit.FunSuite {
  private val unrecorded: TypedExpr[Any] => Boolean = {
    case TypedExpr.Annotation(_, _, TypedExpr.SubtypeEvidence.Unrecorded) =>
      true
    case _ => false
  }

  private def optimized(source: String, name: String): TypedExpr[Any] = {
    var out: Option[TypedExpr[Any]] = None
    Par.withEC {
      // this validates the trees before and after the rewrites
      TestUtils.testInferred(
        List(source),
        "Test",
        (pm, pack) =>
          out = pm.toMap(pack).lets.collectFirst {
            case (Identifier.Name(`name`), _, te) => te
          }
      )
    }
    out.getOrElse(fail(s"missing $name"))
  }

  test(
    "type parameters declared out of their order of appearance keep their proofs"
  ) {
    // The type of a definition lists its binders in order of appearance,
    // whatever order they are declared in, and a proof lists its witnesses
    // in the order of the type it instantiates.
    List(
      """
package Test

def swap[b, a](x: a, y: b) -> (b, a): (y, x)

main = swap(1, "a")
""" -> "swap",
      """
package Test

export (Sub(), widen)

struct Sub[a: -*, b: +*](sub: forall f: +* -> *. f[a] -> f[b])

def widen[f: +* -> *, a, b](s: Sub[a, b], fa: f[a]) -> f[b]:
  Sub { sub } = s
  sub(fa)

main = 1
""" -> "widen"
    ).foreach { case (source, name) =>
      // optimized validates the tree at every stage
      assert(!TypedExpr.existsIn(optimized(source, name))(unrecorded))
    }
  }

  test(
    "a pattern proof comes from matching the two types, and only a read tree is searched"
  ) {
    val a = Type.Var.Bound("a")
    val h = Type.Var.Bound("h")
    def fn(x: Type, y: Type): Type = Type.Fun(NonEmptyList.one(x), y)
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val env = PackageMap.predefCompiled.types
    def matching(
        scrutinee: Type,
        annotation: Type
    ): (TypedExpr[Unit], Map[TypedExpr.Name[Unit], Type]) = {
      val x = TypedExpr.Local(Identifier.Name("x"), scrutinee, ())
      val pattern: Pattern[(PackageName, Identifier.Constructor), Type] =
        Pattern.Annotation(Pattern.WildCard, annotation)
      (
        TypedExpr.Match(
          x,
          NonEmptyList.one(
            TypedExpr.Branch(pattern, None, one)(using Region.empty)
          ),
          ()
        ),
        Map(x -> scrutinee)
      )
    }

    // naming a hidden type, and picking an instance, need no search
    List(
      matching(
        Type.exists(List(a -> Kind.Type), fn(Type.TyVar(a), Type.IntType)),
        fn(Type.TyVar(h), Type.IntType)
      ),
      matching(
        Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a), Type.TyVar(a))),
        fn(Type.IntType, Type.IntType)
      )
    ).foreach { case (tree, names) =>
      val checked = TestUtils.validateRecorded(tree, names, env)
      assert(checked.isValid, checked.toString)
    }

    // Int -> Int is a (forall a. a) -> Int by comparing the arguments, which
    // matching does part by part
    val (deep, deepNames) = matching(
      fn(Type.IntType, Type.IntType),
      fn(Type.forAll(List(a -> Kind.Type), Type.TyVar(a)), Type.IntType)
    )
    val recorded = TestUtils.validateRecorded(deep, deepNames, env)
    assert(recorded.isValid, recorded.toString)

    // forall a. (a, forall b. b -> b) is an (Int, Int -> Int), but no
    // instance of the outer forall is exactly that type: the inner one has
    // to be instantiated as well. A search finds that, and matching guesses
    // nothing.
    val b = Type.Var.Bound("b")
    val nested = Type.forAll(
      List(a -> Kind.Type),
      Type.Tuple(
        List(
          Type.TyVar(a),
          Type.forAll(List(b -> Kind.Type), fn(Type.TyVar(b), Type.TyVar(b)))
        )
      )
    )
    val (both, names) = matching(
      nested,
      Type.Tuple(List(Type.IntType, fn(Type.IntType, Type.IntType)))
    )
    assert(TestUtils.validateTypes(both, names, env).isValid)
    val strict = TestUtils.validateRecorded(both, names, env).toString
    assert(
      strict.contains("matching the two types gives no pattern proof"),
      strict
    )
  }

  test(
    "giving a closure its captures as parameters keeps the proof at each use"
  ) {
    // len captures y, and each call uses it at an instance of its type
    val count = optimized(
      """
package Test

def count(y: Int, items: List[String], nums: List[Int]) -> Int:
  def len[a](xs: List[a], acc: Int) -> Int:
    recur xs:
      case []: acc.add(y)
      case [_, *t]: len(t, acc).add(1)
  len(items, 0).add(len(nums, 0))

main = count(1, ["a"], [2])
""",
      "count"
    )

    val len = Identifier.Name("len")
    def instance(item: Type): TypedExpr[Any] => Boolean = {
      case TypedExpr.App(
            TypedExpr.Annotation(
              TypedExpr.Local(`len`, _, _),
              Type.Fun(params, _),
              TypedExpr.SubtypeEvidence.Proved(_)
            ),
            args,
            _,
            _
          ) =>
        // the capture comes first, in the instance's type as in the call
        (args.length == 3) && params.toList.sameElements(
          List(Type.IntType, Type.TyApply(Type.ListType, item), Type.IntType)
        )
      case _ => false
    }
    List(Type.StrType, Type.IntType).foreach { item =>
      assert(TypedExpr.existsIn(count)(instance(item)), count.reprString)
    }
    assert(!TypedExpr.existsIn(count)(unrecorded), count.reprString)
  }

  private val isMatch: TypedExpr[Any] => Boolean = {
    case TypedExpr.Match(_, _, _) => true
    case _                        => false
  }

  test(
    "a match on a known constructor uses the types its arguments show for the hidden ones"
  ) {
    // Link hides b. The pattern names it, and the call shows it is Int.
    val use = optimized(
      """
package Test

export (Chain(), use, main)

enum Chain[a: +*]:
  Leaf(value: a)
  Link[b](prev: Chain[b], fn: b -> Chain[a])

def depth(c: Chain[a]) -> Int:
  match c:
    case Leaf(_): 0
    case Link(_, _): 1

def use(x: Chain[Int], f: Int -> Chain[String]) -> Int:
  match Link(x, f):
    case Leaf(_): 0
    case Link(prev, fn):
      match prev:
        case Leaf(v): depth(fn(v))
        case Link(_, _): 2

main = use(Leaf(1), _ -> Leaf("a"))
""",
      "use"
    )

    // only the match on x is left, and nothing names a hidden type
    val onConstructor: TypedExpr[Any] => Boolean = {
      case TypedExpr.Match(TypedExpr.Local(_, _, _), _, _) => false
      case other                                           => isMatch(other)
    }
    assert(!TypedExpr.existsIn(use)(onConstructor), use.reprString)
    assertEquals(use.freeTyVars, Nil, use.reprString)
    assert(!TypedExpr.existsIn(use)(unrecorded), use.reprString)
  }

  test("a name for a matched nullary constructor is bound to the constructor") {
    import SubtypeProof.Derivation.{ForallLeft, Same}
    val a = Type.Var.Bound("a")
    def option(t: Type): Type = Type.TyApply(Type.OptionType, t)
    val scheme = Type.forAll(List(a -> Kind.Type), option(Type.TyVar(a)))
    val noneName = (PackageName.PredefName, Identifier.Constructor("None"))
    val none = TypedExpr.Global(noneName._1, noneName._2, scheme, ())
    def at(term: TypedExpr[Unit], t: Type): TypedExpr[Unit] =
      TypedExpr.Annotation(
        term,
        option(t),
        TypedExpr.SubtypeEvidence(ForallLeft(NonEmptyList.one(t), Same))
      )
    val n = Identifier.Name("n")
    // match (None: Option[Int]): case None as n: (n: Option[String])
    // n is None at every Option type, not only at the type of the value
    val named: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.Named(n, Pattern.PositionalStruct(noneName, Nil))
    val some: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Identifier.Constructor("Some")),
        Pattern.WildCard :: Nil
      )
    val tree: TypedExpr[Unit] = TypedExpr.Match(
      at(none, Type.IntType),
      NonEmptyList.of(
        TypedExpr.Branch(
          named,
          None,
          at(TypedExpr.Local(n, scheme, ()), Type.StrType)
        )(using Region.empty),
        TypedExpr.Branch(some, None, at(none, Type.StrType))(using Region.empty)
      ),
      ()
    )
    val env = PackageMap.predefCompiled.types
    assert(TestUtils.validateRecorded(tree, Map.empty, env).isValid)

    val rewritten = TypedExprNormalization
      .normalize(tree, env)
      .getOrElse(fail("the match was kept"))
    assert(!TypedExpr.existsIn(rewritten)(isMatch), rewritten.reprString)
    assertEquals(rewritten.getType, option(Type.StrType))
    val checked = TestUtils.validateRecorded(rewritten, Map.empty, env)
    assert(checked.isValid, checked.toString)
  }

  test(
    "a pattern annotation that picks an instance becomes a widening with its proof"
  ) {
    import SubtypeProof.Derivation.{ForallLeft, Same}
    val a = Type.Var.Bound("a")
    def fn(t: Type): Type = Type.Fun(NonEmptyList.one(t), t)
    val poly = Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a)))
    val x = TypedExpr.Local(Identifier.Name("x"), poly, ())
    val y = Identifier.Name("y")
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    // match x: case (y: Int -> Int): y(1), for x: forall a. a -> a
    val pattern: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.Annotation(Pattern.Var(y), fn(Type.IntType))
    val body = TypedExpr.App(
      TypedExpr.Local(y, fn(Type.IntType), ()),
      NonEmptyList.one(one),
      Type.IntType,
      ()
    )
    val tree: TypedExpr[Unit] =
      TypedExpr.Match(
        x,
        NonEmptyList.one(
          TypedExpr.Branch(pattern, None, body)(using Region.empty)
        ),
        ()
      )
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> poly)
    val env = PackageMap.predefCompiled.types

    val rewritten = TypedExprNormalization
      .normalize(tree, env)
      .getOrElse(fail("the match was kept"))
    assert(!TypedExpr.existsIn(rewritten)(isMatch), rewritten.reprString)
    val instance = TypedExpr.SubtypeEvidence(
      ForallLeft(NonEmptyList.one(Type.IntType), Same)
    )
    assert(
      TypedExpr.existsIn(rewritten) {
        case TypedExpr.Annotation(TypedExpr.Local(_, _, _), tpe, evidence) =>
          tpe.sameAs(fn(Type.IntType)) && (evidence == instance)
        case _ => false
      },
      rewritten.reprString
    )
    val checked = TestUtils.validateRecorded(rewritten, names, env)
    assert(checked.isValid, checked.toString)
  }

  test(
    "a pattern that names a hidden type is dropped only when nothing uses the name"
  ) {
    val a = Type.Var.Bound("a")
    val s = Type.Var.Bound("s")
    val packed = Type.exists(List(a -> Kind.Type), Type.TyVar(a))
    val x = TypedExpr.Local(Identifier.Name("x"), packed, ())
    val y = Identifier.Name("y")
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> packed)
    val env = PackageMap.predefCompiled.types
    def matching(
        pattern: Pattern[(PackageName, Identifier.Constructor), Type],
        body: TypedExpr[Unit]
    ): TypedExpr[Unit] =
      TypedExpr.Match(
        x,
        NonEmptyList.one(
          TypedExpr.Branch(pattern, None, body)(using Region.empty)
        ),
        ()
      )

    // match x: case (_: s): 1
    val unused =
      matching(Pattern.Annotation(Pattern.WildCard, Type.TyVar(s)), one)
    assertEquals(
      TypedExprNormalization.normalize(unused, env),
      Some(one: TypedExpr[Unit])
    )

    // match x: case (y: s): (z: s) -> y, whose type has the hidden s: only
    // the match gives s a meaning, so it stays
    val used = matching(
      Pattern.Annotation(Pattern.Var(y), Type.TyVar(s)),
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one(Identifier.Name("z") -> Type.TyVar(s)),
        TypedExpr.Local(y, Type.TyVar(s), ()),
        ()
      )
    )
    val kept = TypedExprNormalization.normalize(used, env).getOrElse(used)
    assert(TypedExpr.existsIn(kept)(isMatch), kept.reprString)
    assert(TestUtils.validateTypes(unused, names, env).isValid)
  }

  test(
    "a rewrite of an ill typed tree goes ahead and leaves the mismatch for validation"
  ) {
    val x = Identifier.Name("x")
    val lam = TypedExpr.AnnotatedLambda(
      NonEmptyList.one(x -> Type.IntType),
      TypedExpr.Local(x, Type.IntType, ()),
      ()
    )
    val arg = TypedExpr.Literal(Lit.Str("s"), Type.StrType, ())
    // ((x: Int) -> x)("s")
    val app: TypedExpr[Unit] =
      TypedExpr.App(lam, NonEmptyList.one(arg), Type.IntType, ())
    val rewritten = TypedExprNormalization
      .normalize(app)
      .getOrElse(fail("the application was not reduced"))
    assert(
      !TypedExpr.existsIn(rewritten) {
        case TypedExpr.App(_, _, _, _) => true; case _ => false
      },
      rewritten.reprString
    )
    assert(TypedExpr.existsIn(rewritten)(unrecorded), rewritten.reprString)
    val errors =
      TestUtils.validateTypes(rewritten, Map.empty, TypeEnv.empty).toString
    assert(errors.contains("no annotation proof found"), errors)

    // (y = 1; (y: String)) packed as exists a. a: the let reduces to 1, an
    // Int, and the proof was for a String, so it is not kept
    val ill = TypedExpr.Let(
      x,
      TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ()),
      TypedExpr.Local(x, Type.StrType, ()),
      RecursionKind.NonRecursive,
      ()
    )
    val hidden = Type.exists(
      List(Type.Var.Bound("a") -> Kind.Type),
      Type.TyVar(Type.Var.Bound("a"))
    )
    val packed: TypedExpr[Unit] = TypedExpr.Annotation(
      ill,
      hidden,
      TypedExpr.SubtypeEvidence(
        SubtypeProof.Derivation.ExistsRight(
          NonEmptyList.one(Type.StrType),
          SubtypeProof.Derivation.Same
        )
      )
    )
    val reduced = TypedExprNormalization
      .normalize(packed)
      .getOrElse(fail("the let was kept"))
    assert(TypedExpr.existsIn(reduced)(unrecorded), reduced.reprString)

    // a lambda of one parameter called with two arguments is not reduced
    val two: TypedExpr[Unit] =
      TypedExpr.App(lam, NonEmptyList.of(arg, arg), Type.IntType, ())
    assert(
      TypedExprNormalization
        .normalize(two)
        .forall(TypedExpr.existsIn(_) {
          case TypedExpr.App(_, _, _, _) => true
          case _                         => false
        })
    )
    // a check that searches for nothing reports the missing proof itself
    val strict =
      TestUtils.validateRecorded(rewritten, Map.empty, TypeEnv.empty).toString
    assert(strict.contains("annotation has no recorded proof"), strict)
  }

  test(
    "unrecorded evidence has no proof to change, and evidence hashes with its equality"
  ) {
    import TypedExpr.SubtypeEvidence
    import SubtypeProof.Derivation.{Same, Trans}
    val none: SubtypeEvidence = SubtypeEvidence.Unrecorded
    assertEquals(none.proofOption, None)
    assertEquals(none.mapProof(Trans(Type.IntType, _, Same)), none)
    assertEquals(none.traverseProof[Option](_ => None), Some(none))
    val proved = SubtypeEvidence(Same)
    assertEquals(
      proved.mapProof(Trans(Type.IntType, _, Same)),
      SubtypeEvidence(Trans(Type.IntType, Same, Same))
    )
    assertEquals(proved.traverseProof[Option](_ => None), None)
    val hash = summon[Hash[SubtypeEvidence]]
    assert(hash.eqv(proved, SubtypeEvidence.same))
    assertEquals(hash.hash(proved), hash.hash(SubtypeEvidence.same))
    assert(!hash.eqv(proved, none))
  }

  test("findIn looks inside a loop and its arguments") {
    val n = Identifier.Name("n")
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val two = TypedExpr.Literal(Lit.fromInt(2), Type.IntType, ())
    val local = TypedExpr.Local(n, Type.IntType, ())
    val loop: TypedExpr[Unit] = TypedExpr.Loop(
      NonEmptyList.one((n, one)),
      TypedExpr.Recur(NonEmptyList.one(two), Type.IntType, ()),
      ()
    )
    def literal(i: Int): TypedExpr[Unit] => Boolean = {
      case TypedExpr.Literal(lit, _, _) => lit.equals(Lit.fromInt(i))
      case _                            => false
    }
    assert(TypedExpr.existsIn(loop)(literal(1)))
    assert(TypedExpr.existsIn(loop)(literal(2)))
    assert(!TypedExpr.existsIn(loop)(literal(3)))
    assert(!TypedExpr.existsIn(local)(literal(1)))
  }

  test("giving an arrow new parameters keeps each rule of its proof in place") {
    import SubtypeProof.Derivation._
    val env = PackageMap.predefCompiled.types
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val k: Kind = Kind.Type
    def fn(args: List[Type], res: Type): Type =
      Type.Fun(NonEmptyList.fromListUnsafe(args), res)
    def all(v: Type.Var.Bound, t: Type): Type =
      Type.forAll(NonEmptyList.one(v -> k), t)
    val extra = List(Type.StrType)
    def prepend(t: Type): Type =
      TypedExprNormalization.prependCallArgTypes(t, extra)
    def moved(p: SubtypeProof): SubtypeProof =
      TypedExprNormalization.prependCallArgProof(p, extra)

    val idAll = all(a, fn(List(Type.TyVar(a)), Type.TyVar(a)))
    val idInt = fn(List(Type.IntType), Type.IntType)
    assertEquals(
      prepend(idInt),
      fn(List(Type.StrType, Type.IntType), Type.IntType)
    )
    assertEquals(
      prepend(idAll),
      all(a, fn(List(Type.StrType, Type.TyVar(a)), Type.TyVar(a)))
    )
    // only an arrow takes parameters
    assertEquals(prepend(Type.IntType), Type.IntType)
    assertEquals(TypedExprNormalization.prependCallArgProof(Same, Nil), Same)

    // Int -> forall a. a -> a, and the same type with the forall at the root
    val inner =
      fn(List(Type.IntType), all(a, fn(List(Type.TyVar(a)), Type.TyVar(a))))
    val outer =
      all(a, fn(List(Type.IntType), fn(List(Type.TyVar(a)), Type.TyVar(a))))
    // each judgment holds before, and with the new parameter on both sides
    val judgments: List[(SubtypeProof, Type, Type)] = List(
      (ForallLeft(NonEmptyList.one(Type.IntType), Same), idAll, idInt),
      (
        ForallRight(
          NonEmptyList.one(b),
          ForallLeft(NonEmptyList.one(Type.TyVar(b)), Same)
        ),
        idAll,
        idAll
      ),
      // the path to the result counts from the last argument, so the new
      // parameter, in front, does not move it
      (LiftForall(NonEmptyList.one(0), Same), outer, inner),
      (Rebase(outer, Same), inner, outer),
      (
        Trans(idInt, ForallLeft(NonEmptyList.one(Type.IntType), Same), Same),
        idAll,
        idInt
      )
    )
    judgments.foreach { case (proof, left, right) =>
      assertEquals(
        proof.validate(env, left, right, Map.empty),
        Right(()),
        s"$proof"
      )
      assertEquals(
        moved(proof).validate(env, prepend(left), prepend(right), Map.empty),
        Right(()),
        s"$proof"
      )
    }
    assertEquals(
      moved(LiftForall(NonEmptyList.one(0), Same)),
      LiftForall(NonEmptyList.one(0), Same)
    )
    assertEquals(moved(Rebase(outer, Same)), Rebase(prepend(outer), Same))
    // An arrow is not an existential, so no proof between two arrows packs
    // or opens one at a place this visits. The two rules are passed through.
    val one = NonEmptyList.one(Type.IntType: Type)
    assertEquals(
      moved(ExistsRight(one, Rebase(idInt, Same))),
      ExistsRight(one, Rebase(prepend(idInt), Same))
    )
    assertEquals(
      moved(ExistsLeft(NonEmptyList.one(b), Rebase(idInt, Same))),
      ExistsLeft(NonEmptyList.one(b), Rebase(prepend(idInt), Same))
    )
  }

  test("the types a pattern's names stand for are read off the argument") {
    val h = Type.Var.Bound("h")
    val names = Set(h)
    def list(t: Type): Type = Type.TyApply(Type.ListType, t)
    def pair(x: Type, y: Type): Type = Type.Tuple(List(x, y))
    def shown(annotated: Type, actual: Type) =
      TypedExprNormalization.shownTypes(annotated, actual, names, Map.empty)
    assertEquals(
      shown(list(Type.TyVar(h)), list(Type.IntType)),
      Some(Map[Type.Var, Type](h -> Type.IntType))
    )
    assertEquals(
      shown(
        pair(Type.TyVar(h), Type.TyVar(h)),
        pair(Type.IntType, Type.IntType)
      ),
      Some(Map[Type.Var, Type](h -> Type.IntType))
    )
    // one name cannot stand for two types
    assertEquals(
      shown(
        pair(Type.TyVar(h), Type.TyVar(h)),
        pair(Type.IntType, Type.StrType)
      ),
      None
    )
    // and the rest of the two types has to agree
    assertEquals(
      shown(
        pair(Type.TyVar(h), Type.IntType),
        pair(Type.IntType, Type.StrType)
      ),
      None
    )
    assertEquals(shown(list(Type.TyVar(h)), Type.IntType), None)
  }

  test(
    "widenings whose proofs are not all recorded compose to an unrecorded one"
  ) {
    val x = TypedExpr.Local(Identifier.Name("x"), Type.IntType, ())
    val a = Type.Var.Bound("a")
    val hidden = Type.exists(List(a -> Kind.Type), Type.TyVar(a))
    val pair = Type.exists(
      List(a -> Kind.Type),
      Type.Tuple(List(Type.TyVar(a), Type.IntType))
    )
    val pack = TypedExpr.SubtypeEvidence(
      SubtypeProof.Derivation.ExistsRight(
        NonEmptyList.one(Type.IntType),
        SubtypeProof.Derivation.Same
      )
    )
    // ((x: exists a. a): exists a. (a, Int)), whatever the second step is
    def twice(
        first: TypedExpr.SubtypeEvidence,
        second: TypedExpr.SubtypeEvidence
    ): TypedExpr[Unit] =
      TypedExpr.Annotation(TypedExpr.Annotation(x, hidden, first), pair, second)
    List(
      twice(pack, TypedExpr.SubtypeEvidence.Unrecorded),
      twice(TypedExpr.SubtypeEvidence.Unrecorded, pack)
    ).foreach { tree =>
      val composed = TypedExprNormalization
        .normalize(tree)
        .getOrElse(fail("the two were kept"))
      assertEquals(
        composed,
        TypedExpr.Annotation(
          x,
          pair,
          TypedExpr.SubtypeEvidence.Unrecorded
        ): TypedExpr[Unit]
      )
    }
  }

  test(
    "a known value is read through a Generic and a constructor call of the wrong arity is not"
  ) {
    val env = PackageMap.predefCompiled.types
    val a = Type.Var.Bound("a")
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val two = TypedExpr.Literal(Lit.fromInt(2), Type.IntType, ())
    def matching(
        scrutinee: TypedExpr[Unit],
        p: Pattern[(PackageName, Identifier.Constructor), Type]
    ): TypedExpr[Unit] =
      TypedExpr.Match(
        scrutinee,
        NonEmptyList.of(
          TypedExpr.Branch(p, None, two)(using Region.empty),
          TypedExpr.Branch(Pattern.WildCard, None, one)(using Region.empty)
        ),
        ()
      )

    // match (1 under a binder nothing uses): case 1: 2, case _: 1
    val generic = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one(a -> Kind.Type)),
      one
    )
    assertEquals(
      TypedExprNormalization
        .normalize(matching(generic, Pattern.Literal(Lit.fromInt(1))), env),
      Some(two: TypedExpr[Unit])
    )

    // Tuple2(1), which is ill typed, annotated as a pair: its fields cannot
    // be given the types of a pair's fields, so the match stays
    val tuple2 = (PackageName.PredefName, Identifier.Constructor("Tuple2"))
    val pairType = Type.Tuple(List(Type.IntType, Type.IntType))
    val cons = TypedExpr.Global(
      tuple2._1,
      tuple2._2,
      Type.forAll(
        List(a -> Kind.Type),
        Type.Fun(NonEmptyList.one(Type.TyVar(a)), pairType)
      ),
      ()
    )
    val short = TypedExpr.Annotation(
      TypedExpr.App(
        cons,
        NonEmptyList.one(one),
        Type.Tuple(List(Type.IntType, Type.StrType)),
        ()
      ),
      pairType,
      TypedExpr.SubtypeEvidence.Unrecorded
    )
    val kept = matching(
      short,
      Pattern.PositionalStruct(tuple2, List(Pattern.WildCard, Pattern.WildCard))
    )
    assert(
      TypedExprNormalization
        .normalize(kept, env)
        .forall(TypedExpr.existsIn(_)(isMatch))
    )
  }

  test(
    "a match on a known constructor gives each field the type its pattern picks"
  ) {
    import SubtypeProof.Derivation.{ForallLeft, Same}
    val env = PackageMap.predefCompiled.types
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def fn(t: Type): Type = Type.Fun(NonEmptyList.one(t), t)
    val poly = Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a)))
    val x = TypedExpr.Local(Identifier.Name("x"), poly, ())
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> poly)
    val tuple2 = (PackageName.PredefName, Identifier.Constructor("Tuple2"))
    val scheme = Type.forAll(
      List(a -> Kind.Type, b -> Kind.Type),
      Type.Fun(
        NonEmptyList.of(Type.TyVar(a), Type.TyVar(b)),
        Type.Tuple(List(Type.TyVar(a), Type.TyVar(b)))
      )
    )
    // (x, 1): (forall a. a -> a, Int)
    def pair(
        first: TypedExpr[Unit],
        second: TypedExpr[Unit]
    ): TypedExpr[Unit] = {
      val tpe = Type.Tuple(List(first.getType, second.getType))
      TypedExpr.App(
        TypedExpr.Annotation(
          TypedExpr.Global(tuple2._1, tuple2._2, scheme, ()),
          Type.Fun(NonEmptyList.of(first.getType, second.getType), tpe),
          TypedExpr.SubtypeEvidence(
            ForallLeft(NonEmptyList.of(first.getType, second.getType), Same)
          )
        ),
        NonEmptyList.of(first, second),
        tpe,
        ()
      )
    }
    type Pat = Pattern[(PackageName, Identifier.Constructor), Type]
    def struct(ps: Pat*): Pat = Pattern.PositionalStruct(tuple2, ps.toList)
    val g = Identifier.Name("g")
    val y = Identifier.Name("y")
    val w = Identifier.Name("w")
    val callG = TypedExpr.App(
      TypedExpr.Local(g, fn(Type.IntType), ()),
      NonEmptyList.one(TypedExpr.Local(y, Type.IntType, ())),
      Type.IntType,
      ()
    )
    def matching(
        scrutinee: TypedExpr[Unit],
        p: Pat,
        body: TypedExpr[Unit]
    ): TypedExpr[Unit] =
      TypedExpr.Match(
        scrutinee,
        NonEmptyList.one(TypedExpr.Branch(p, None, body)(using Region.empty)),
        ()
      )
    def rewritten(tree: TypedExpr[Unit]): TypedExpr[Unit] = {
      val before = TestUtils.validateRecorded(tree, names, env)
      assert(before.isValid, before.toString)
      val after = TypedExprNormalization.normalize(tree, env).getOrElse(tree)
      val checked = TestUtils.validateRecorded(after, names, env)
      assert(checked.isValid, s"$checked\n${after.reprString}")
      after
    }

    // match (x, 1): case (g: Int -> Int, y): g(y)
    val named = rewritten(
      matching(
        pair(x, one),
        struct(
          Pattern.Annotation(Pattern.Var(g), fn(Type.IntType)),
          Pattern.Var(y)
        ),
        callG
      )
    )
    assert(!TypedExpr.existsIn(named)(isMatch), named.reprString)
    // match (x, 1): case (_: Int -> Int, y): y
    val ignored = rewritten(
      matching(
        pair(x, one),
        struct(
          Pattern.Annotation(Pattern.WildCard, fn(Type.IntType)),
          Pattern.Var(y)
        ),
        TypedExpr.Local(y, Type.IntType, ())
      )
    )
    assert(!TypedExpr.existsIn(ignored)(isMatch), ignored.reprString)
    // match ((x, 1), 1): case ((g: Int -> Int, y), _): g(y). The pattern
    // that changes a type is inside a field's pattern, where this rewrite
    // does not reach, so it validates whether or not a match is left.
    val nested = rewritten(
      matching(
        pair(pair(x, one), one),
        struct(
          struct(
            Pattern.Annotation(Pattern.Var(g), fn(Type.IntType)),
            Pattern.Var(y)
          ),
          Pattern.WildCard
        ),
        callG
      )
    )
    assert(nested.getType.sameAs(Type.IntType))
    // match (x, 1): case ((_, _) as w: (Int -> Int, Int)): w. The name for
    // the whole value has a type that is not the scrutinee's, and this
    // rewrite binds a root name to the scrutinee as it is.
    val instance = Type.Tuple(List(fn(Type.IntType), Type.IntType))
    val whole = rewritten(
      matching(
        pair(x, one),
        Pattern.Annotation(
          Pattern.Named(w, struct(Pattern.WildCard, Pattern.WildCard)),
          instance
        ),
        TypedExpr.Local(w, instance, ())
      )
    )
    assert(TypedExpr.existsIn(whole)(isMatch), whole.reprString)
    assert(whole.getType.sameAs(instance))
  }

  test(
    "a local function used at a wider type gets its captures as parameters with its proof"
  ) {
    import SubtypeProof.Derivation.{Apply, ForallLeft, Same}
    import SubtypeProof.Argument.Co
    val env = PackageMap.predefCompiled.types
    val a = Type.Var.Bound("a")
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    val poly =
      Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a), Type.TyVar(a)))
    val idInt = fn(Type.IntType, Type.IntType)
    val id = TypedExpr.Local(Identifier.Name("id"), poly, ())
    val hType = Type.Fun(NonEmptyList.of(idInt, idInt), Type.IntType)
    val h = TypedExpr.Local(Identifier.Name("h"), hType, ())
    val names: Map[TypedExpr.Name[Unit], Type] = Map(id -> poly, h -> hType)
    val x = Identifier.Name("x")
    val f = Identifier.Name("f")
    // f = ((x: Int) -> id): Int -> (Int -> Int), which captures id
    val arrow = fn(Type.IntType, idInt)
    val widened = TypedExpr.Annotation(
      TypedExpr.AnnotatedLambda(NonEmptyList.one(x -> Type.IntType), id, ()),
      arrow,
      TypedExpr.SubtypeEvidence(
        Apply(Same, Co(ForallLeft(NonEmptyList.one(Type.IntType), Same)))
      )
    )
    def call(n: Int): TypedExpr[Unit] = TypedExpr.App(
      TypedExpr.Local(f, arrow, ()),
      NonEmptyList.one(TypedExpr.Literal(Lit.fromInt(n), Type.IntType, ())),
      idInt,
      ()
    )
    // h(f(1), f(2))
    val tree: TypedExpr[Unit] = TypedExpr.Let(
      f,
      widened,
      TypedExpr.App(h, NonEmptyList.of(call(1), call(2)), Type.IntType, ()),
      RecursionKind.NonRecursive,
      ()
    )
    val before = TestUtils.validateRecorded(tree, names, env)
    assert(before.isValid, before.toString)
    val rewritten = TypedExprNormalization.normalize(tree, env).getOrElse(tree)
    val after = TestUtils.validateRecorded(rewritten, names, env)
    assert(after.isValid, s"$after\n${rewritten.reprString}")
    // the definition takes id first, at an arrow with that parameter, and
    // keeps a proof
    assert(
      TypedExpr.existsIn(rewritten) {
        case TypedExpr.Annotation(
              TypedExpr.AnnotatedLambda(params, _, _),
              Type.Fun(types, _),
              TypedExpr.SubtypeEvidence.Proved(_)
            ) =>
          (params.length == 2) && types.toList.sameElements(
            List(poly, Type.IntType)
          )
        case _ => false
      },
      rewritten.reprString
    )
    assert(!TypedExpr.existsIn(rewritten)(unrecorded), rewritten.reprString)
  }

  test(
    "matching a constructor that is reached by name does not compute a field again"
  ) {
    val calls: TypedExpr[Any] => Boolean = {
      case TypedExpr.Global(_, Identifier.Name("expensive"), _, _) => true
      case _                                                       => false
    }
    val expensive = """
def expensive(xs: List[Int]) -> Int:
  recur xs:
    case []: 0
    case [h, *t]: expensive(t).add(h)
"""
    // table is built once. Reading its field in get must not build it again
    // on every call.
    val get = optimized(
      s"""
package Test

export (Box(), table, get, main)

struct Box(a: Int, b: Int)
$expensive
table = Box(expensive([1, 2, 3]), 1)

def get(z: Int) -> Int:
  match table:
    case Box(a, _): a.add(z)

main = get(1)
""",
      "get"
    )
    assert(!TypedExpr.existsIn(get)(calls), get.reprString)

    // x is built once per call of use, outside the function given to map
    val use = optimized(
      s"""
package Test

export (Box(), use, main)

struct Box(a: Int, b: Int)
$expensive
def use(ys: List[Int], zs: List[Int]) -> List[Int]:
  x = Box(expensive(ys), 1)
  zs.map_List(z -> (
    match x:
      case Box(a, _): a.add(z)))

main = use([1], [2])
""",
      "use"
    )
    assert(
      !TypedExpr.existsIn(use) {
        case TypedExpr.AnnotatedLambda(params, body, _) =>
          (params.length == 1) && TypedExpr.existsIn(body)(calls)
        case _ => false
      },
      use.reprString
    )

    // a field that is a name or a function costs nothing to read again, so
    // the match on it still goes
    val cheap = optimized(
      """
package Test

export (Box(), cheap, main)

struct Box(a: Int, b: Int)

def cheap(y: Int, z: Int) -> Int:
  match Box(y, z):
    case Box(a, _): a.add(1)

main = cheap(1, 2)
""",
      "cheap"
    )
    assert(!TypedExpr.existsIn(cheap)(isMatch), cheap.reprString)
  }

  test(
    "a pattern whose names the branch does not use is dropped with its match"
  ) {
    val env = PackageMap.predefCompiled.types
    val ints = Type.TyApply(Type.ListType, Type.IntType)
    val xs = TypedExpr.Local(Identifier.Name("xs"), ints, ())
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val e = Identifier.Name("e")
    // match xs: case ([] as e) | ([_, *_] as e): 1
    // `[] as e` gives e the scheme of the empty list, which is a type the
    // pattern changes. Nothing reads e or a type the pattern names.
    val union: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.Union(
        Pattern.Named(e, Pattern.ListPat(Nil)),
        NonEmptyList.one(
          Pattern.Named(
            e,
            Pattern.ListPat(
              List(
                Pattern.ListPart.Item(Pattern.WildCard),
                Pattern.ListPart.WildList
              )
            )
          )
        )
      )
    val tree: TypedExpr[Unit] =
      TypedExpr.Match(
        xs,
        NonEmptyList.one(
          TypedExpr.Branch(union, None, one)(using Region.empty)
        ),
        ()
      )
    assert(TestUtils.validateRecorded(tree, Map(xs -> ints), env).isValid)
    assertEquals(
      TypedExprNormalization.normalize(tree, env),
      Some(one: TypedExpr[Unit])
    )

    // match x: case (_ as y: Int -> Int): y(1), for x: forall a. a -> a
    val a = Type.Var.Bound("a")
    def fn(t: Type): Type = Type.Fun(NonEmptyList.one(t), t)
    val poly = Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a)))
    val x = TypedExpr.Local(Identifier.Name("x"), poly, ())
    val y = Identifier.Name("y")
    val named: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.Annotation(Pattern.Named(y, Pattern.WildCard), fn(Type.IntType))
    val body = TypedExpr.App(
      TypedExpr.Local(y, fn(Type.IntType), ()),
      NonEmptyList.one(one),
      Type.IntType,
      ()
    )
    val use: TypedExpr[Unit] =
      TypedExpr.Match(
        x,
        NonEmptyList.one(
          TypedExpr.Branch(named, None, body)(using Region.empty)
        ),
        ()
      )
    val rewritten = TypedExprNormalization
      .normalize(use, env)
      .getOrElse(fail("the match was kept"))
    assert(!TypedExpr.existsIn(rewritten)(isMatch), rewritten.reprString)
    val checked = TestUtils.validateRecorded(rewritten, Map(x -> poly), env)
    assert(checked.isValid, checked.toString)
  }

  test(
    "the pass after inference never rejects a tree, and validation reports what it could not prove"
  ) {
    val f = Identifier.Name("f")
    val fnType = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    val str = TypedExpr.Literal(Lit.Str("s"), Type.StrType, Region.empty)
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, Region.empty)
    // f("s") for f: Int -> Int
    val call = TypedExpr.AnnotatedLambda(
      NonEmptyList.one(f -> fnType),
      TypedExpr.App(
        TypedExpr.Local(f, fnType, Region.empty),
        NonEmptyList.one(str),
        Type.IntType,
        Region.empty
      ),
      Region.empty
    )
    // a match on a constructor that does not exist
    val missing: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Identifier.Constructor("NoSuchConstructor")),
        Nil
      )
    val matched = TypedExpr.Match(
      one,
      NonEmptyList.one(
        TypedExpr.Branch(missing, None, one)(using Region.empty)
      ),
      Region.empty
    )

    def certify(tree: TypedExpr[Region]) =
      Infer
        .certifyTypeConnections(tree)
        .runFully(Map.empty, Map.empty, Type.builtInKinds, Map.empty)

    List[TypedExpr[Region]](call, matched).foreach { tree =>
      val kept = certify(tree).fold(err => fail(err.toString), identity)
      assert(!TestUtils.validateTypes(kept, Map.empty, TypeEnv.empty).isValid)
    }
    val kept = certify(call).fold(err => fail(err.toString), identity)
    assert(TypedExpr.existsIn(kept)(unrecorded), kept.reprString)
    val errors =
      TestUtils.validateTypes(kept, Map.empty, TypeEnv.empty).toString
    assert(errors.contains("no annotation proof found"), errors)
    assertEquals(certify(matched), Right(matched))
    // and so does a branch whose guard matches on one
    given Region = Region.empty
    val guarded = TypedExpr.Match(
      one,
      NonEmptyList.one(
        TypedExpr.Branch.fromGuardNode(
          Pattern.WildCard,
          Some(TypedExpr.MatchGuard(one, missing, None)),
          one
        )
      ),
      Region.empty
    )
    assertEquals(certify(guarded), Right(guarded))
    // An annotation that has no proof gets one, where there is one
    val a = Type.Var.Bound("a")
    val poly = Type.forAll(
      List(a -> Kind.Type),
      Type.Fun(NonEmptyList.one(Type.TyVar(a)), Type.TyVar(a))
    )
    val id = TypedExpr.Local(Identifier.Name("id"), poly, Region.empty)
    val bare: TypedExpr[Region] =
      TypedExpr.Annotation(id, fnType, TypedExpr.SubtypeEvidence.Unrecorded)
    val proved = Infer
      .certifyTypeConnections(bare)
      .runFully(
        Map((None, id.name) -> poly),
        Map.empty,
        Type.builtInKinds,
        Map.empty
      )
      .fold(err => fail(err.toString), identity)
    assert(!TypedExpr.existsIn(proved)(unrecorded), proved.reprString)
    assert(
      TestUtils.validateRecorded(proved, Map(id -> poly), TypeEnv.empty).isValid
    )

    // Each of these patterns cannot match the type of its scrutinee: a pair
    // pattern with one field, a pair pattern on an Int, and a list pattern
    // on an Int. Their branches are left as they are too.
    val predef = PackageMap.predefCompiled.types
    def certifyIn(tree: TypedExpr[Region], names: Map[Infer.Name, Type]) =
      Infer
        .certifyTypeConnections(tree)
        .runFully(
          names,
          predef.typeConstructors,
          Type.builtInKinds ++ predef.toKindMap,
          Map.empty
        )
    val tuple2 = (PackageName.PredefName, Identifier.Constructor("Tuple2"))
    val pairType = Type.Tuple(List(Type.IntType, Type.IntType))
    val p = TypedExpr.Local(Identifier.Name("p"), pairType, Region.empty)
    def on(
        scrutinee: TypedExpr[Region],
        pat: Pattern[(PackageName, Identifier.Constructor), Type]
    ): TypedExpr[Region] =
      TypedExpr.Match(
        scrutinee,
        NonEmptyList.one(TypedExpr.Branch(pat, None, one)(using Region.empty)),
        Region.empty
      )
    List(
      on(p, Pattern.PositionalStruct(tuple2, List(Pattern.WildCard))),
      on(
        one,
        Pattern.PositionalStruct(
          tuple2,
          List(Pattern.WildCard, Pattern.WildCard)
        )
      ),
      on(one, Pattern.ListPat(List(Pattern.ListPart.Item(Pattern.WildCard))))
    ).foreach { tree =>
      assertEquals(
        certifyIn(tree, Map((None, p.name) -> pairType)),
        Right(tree)
      )
    }
    // A loop is built after this pass, by loop lowering. One given to it is
    // left as it is.
    val n = Identifier.Name("n")
    val loop: TypedExpr[Region] = TypedExpr.Loop(
      NonEmptyList.one((n, one)),
      TypedExpr.Recur(
        NonEmptyList.one(TypedExpr.Local(n, Type.IntType, Region.empty)),
        Type.IntType,
        Region.empty
      ),
      Region.empty
    )
    assertEquals(certify(loop), Right(loop))
  }
}
