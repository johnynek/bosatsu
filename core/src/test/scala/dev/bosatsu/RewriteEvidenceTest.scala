package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.rankn.{Infer, Type, TypeEnv}

/** Once inference has accepted a term, nothing after it rejects the term or
  * declines to rewrite it. A step that lacks a proof leaves the annotation's
  * evidence unrecorded, and TypeValidator finds the proof again or reports
  * that there is none.
  */
class RewriteEvidenceTest extends munit.FunSuite {
  private val unrecorded: TypedExpr[Any] => Boolean = {
    case TypedExpr.Annotation(_, _, TypedExpr.SubtypeEvidence.Unrecorded) => true
    case _                                                               => false
  }

  private def optimized(source: String, name: String): TypedExpr[Any] = {
    var out: Option[TypedExpr[Any]] = None
    Par.withEC {
      // this validates the trees before and after the rewrites
      TestUtils.testInferred(List(source), "Test", { (pm, pack) =>
        out = pm.toMap(pack).lets.collectFirst { case (Identifier.Name(`name`), _, te) => te }
      })
    }
    out.getOrElse(fail(s"missing $name"))
  }

  test("type parameters declared out of their order of appearance keep their proofs") {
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

  test("a pattern proof comes from matching the two types, and only a read tree is searched") {
    val a = Type.Var.Bound("a")
    val h = Type.Var.Bound("h")
    def fn(x: Type, y: Type): Type = Type.Fun(NonEmptyList.one(x), y)
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val env = PackageMap.predefCompiled.types
    def matching(scrutinee: Type, annotation: Type): (TypedExpr[Unit], Map[TypedExpr.Name[Unit], Type]) = {
      val x = TypedExpr.Local(Identifier.Name("x"), scrutinee, ())
      val pattern: Pattern[(PackageName, Identifier.Constructor), Type] =
        Pattern.Annotation(Pattern.WildCard, annotation)
      (TypedExpr.Match(x, NonEmptyList.one(TypedExpr.Branch(pattern, None, one)(using Region.empty)), ()),
        Map(x -> scrutinee))
    }

    // naming a hidden type, and picking an instance, need no search
    List(
      matching(Type.exists(List(a -> Kind.Type), fn(Type.TyVar(a), Type.IntType)), fn(Type.TyVar(h), Type.IntType)),
      matching(Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a), Type.TyVar(a))), fn(Type.IntType, Type.IntType))
    ).foreach { case (tree, names) =>
      val checked = TestUtils.validateRecorded(tree, names, env)
      assert(checked.isValid, checked.toString)
    }

    // Int -> Int is a (forall a. a) -> Int, but only by comparing the
    // arguments: a search finds that, and matching does not
    val (deep, names) = matching(fn(Type.IntType, Type.IntType),
      fn(Type.forAll(List(a -> Kind.Type), Type.TyVar(a)), Type.IntType))
    assert(TestUtils.validateTypes(deep, names, env).isValid)
    val strict = TestUtils.validateRecorded(deep, names, env).toString
    assert(strict.contains("matching the two types gives no pattern proof"), strict)
  }

  test("giving a closure its captures as parameters keeps the proof at each use") {
    // len captures y, and each call uses it at an instance of its type
    val count = optimized("""
package Test

def count(y: Int, items: List[String], nums: List[Int]) -> Int:
  def len[a](xs: List[a], acc: Int) -> Int:
    recur xs:
      case []: acc.add(y)
      case [_, *t]: len(t, acc).add(1)
  len(items, 0).add(len(nums, 0))

main = count(1, ["a"], [2])
""", "count")

    val len = Identifier.Name("len")
    def instance(item: Type): TypedExpr[Any] => Boolean = {
      case TypedExpr.App(
            TypedExpr.Annotation(TypedExpr.Local(`len`, _, _), Type.Fun(params, _), TypedExpr.SubtypeEvidence.Proved(_)),
            args, _, _) =>
        // the capture comes first, in the instance's type as in the call
        (args.length == 3) && params.toList.sameElements(
          List(Type.IntType, Type.TyApply(Type.ListType, item), Type.IntType))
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

  test("a match on a known constructor uses the types its arguments show for the hidden ones") {
    // Link hides b. The pattern names it, and the call shows it is Int.
    val use = optimized("""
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
""", "use")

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
    import rankn.SubtypeProof.Derivation.{ForallLeft, Same}
    val a = Type.Var.Bound("a")
    def option(t: Type): Type = Type.TyApply(Type.OptionType, t)
    val scheme = Type.forAll(List(a -> Kind.Type), option(Type.TyVar(a)))
    val noneName = (PackageName.PredefName, Identifier.Constructor("None"))
    val none = TypedExpr.Global(noneName._1, noneName._2, scheme, ())
    def at(term: TypedExpr[Unit], t: Type): TypedExpr[Unit] =
      TypedExpr.Annotation(term, option(t), TypedExpr.SubtypeEvidence(ForallLeft(NonEmptyList.one(t), Same)))
    val n = Identifier.Name("n")
    // match (None: Option[Int]): case None as n: (n: Option[String])
    // n is None at every Option type, not only at the type of the value
    val named: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.Named(n, Pattern.PositionalStruct(noneName, Nil))
    val some: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.PositionalStruct((PackageName.PredefName, Identifier.Constructor("Some")), Pattern.WildCard :: Nil)
    val tree: TypedExpr[Unit] = TypedExpr.Match(at(none, Type.IntType), NonEmptyList.of(
      TypedExpr.Branch(named, None, at(TypedExpr.Local(n, scheme, ()), Type.StrType))(using Region.empty),
      TypedExpr.Branch(some, None, at(none, Type.StrType))(using Region.empty)
    ), ())
    val env = PackageMap.predefCompiled.types
    assert(TestUtils.validateRecorded(tree, Map.empty, env).isValid)

    val rewritten = TypedExprNormalization.normalize(tree, env).getOrElse(fail("the match was kept"))
    assert(!TypedExpr.existsIn(rewritten)(isMatch), rewritten.reprString)
    assertEquals(rewritten.getType, option(Type.StrType))
    val checked = TestUtils.validateRecorded(rewritten, Map.empty, env)
    assert(checked.isValid, checked.toString)
  }

  test("a pattern annotation that picks an instance becomes a widening with its proof") {
    import rankn.SubtypeProof.Derivation.{ForallLeft, Same}
    val a = Type.Var.Bound("a")
    def fn(t: Type): Type = Type.Fun(NonEmptyList.one(t), t)
    val poly = Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a)))
    val x = TypedExpr.Local(Identifier.Name("x"), poly, ())
    val y = Identifier.Name("y")
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    // match x: case (y: Int -> Int): y(1), for x: forall a. a -> a
    val pattern: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.Annotation(Pattern.Var(y), fn(Type.IntType))
    val body = TypedExpr.App(TypedExpr.Local(y, fn(Type.IntType), ()), NonEmptyList.one(one), Type.IntType, ())
    val tree: TypedExpr[Unit] =
      TypedExpr.Match(x, NonEmptyList.one(TypedExpr.Branch(pattern, None, body)(using Region.empty)), ())
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> poly)
    val env = PackageMap.predefCompiled.types

    val rewritten = TypedExprNormalization.normalize(tree, env).getOrElse(fail("the match was kept"))
    assert(!TypedExpr.existsIn(rewritten)(isMatch), rewritten.reprString)
    val instance = TypedExpr.SubtypeEvidence(ForallLeft(NonEmptyList.one(Type.IntType), Same))
    assert(TypedExpr.existsIn(rewritten) {
      case TypedExpr.Annotation(TypedExpr.Local(_, _, _), tpe, evidence) =>
        tpe.sameAs(fn(Type.IntType)) && (evidence == instance)
      case _ => false
    }, rewritten.reprString)
    val checked = TestUtils.validateRecorded(rewritten, names, env)
    assert(checked.isValid, checked.toString)
  }

  test("a pattern that names a hidden type is dropped only when nothing uses the name") {
    val a = Type.Var.Bound("a")
    val s = Type.Var.Bound("s")
    val packed = Type.exists(List(a -> Kind.Type), Type.TyVar(a))
    val x = TypedExpr.Local(Identifier.Name("x"), packed, ())
    val y = Identifier.Name("y")
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    val names: Map[TypedExpr.Name[Unit], Type] = Map(x -> packed)
    val env = PackageMap.predefCompiled.types
    def matching(pattern: Pattern[(PackageName, Identifier.Constructor), Type], body: TypedExpr[Unit]): TypedExpr[Unit] =
      TypedExpr.Match(x, NonEmptyList.one(TypedExpr.Branch(pattern, None, body)(using Region.empty)), ())

    // match x: case (_: s): 1
    val unused = matching(Pattern.Annotation(Pattern.WildCard, Type.TyVar(s)), one)
    assertEquals(TypedExprNormalization.normalize(unused, env), Some(one: TypedExpr[Unit]))

    // match x: case (y: s): (z: s) -> y, whose type has the hidden s: only
    // the match gives s a meaning, so it stays
    val used = matching(
      Pattern.Annotation(Pattern.Var(y), Type.TyVar(s)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one(Identifier.Name("z") -> Type.TyVar(s)),
        TypedExpr.Local(y, Type.TyVar(s), ()), ())
    )
    val kept = TypedExprNormalization.normalize(used, env).getOrElse(used)
    assert(TypedExpr.existsIn(kept)(isMatch), kept.reprString)
    assert(TestUtils.validateTypes(unused, names, env).isValid)
  }

  test("a rewrite of an ill typed tree goes ahead and leaves the mismatch for validation") {
    val x = Identifier.Name("x")
    val lam = TypedExpr.AnnotatedLambda(NonEmptyList.one(x -> Type.IntType), TypedExpr.Local(x, Type.IntType, ()), ())
    val arg = TypedExpr.Literal(Lit.Str("s"), Type.StrType, ())
    // ((x: Int) -> x)("s")
    val app: TypedExpr[Unit] = TypedExpr.App(lam, NonEmptyList.one(arg), Type.IntType, ())
    val rewritten = TypedExprNormalization.normalize(app).getOrElse(fail("the application was not reduced"))
    assert(!TypedExpr.existsIn(rewritten) { case TypedExpr.App(_, _, _, _) => true; case _ => false },
      rewritten.reprString)
    assert(TypedExpr.existsIn(rewritten)(unrecorded), rewritten.reprString)
    val errors = TestUtils.validateTypes(rewritten, Map.empty, TypeEnv.empty).toString
    assert(errors.contains("no annotation proof found"), errors)
    // a check that searches for nothing reports the missing proof itself
    val strict = TestUtils.validateRecorded(rewritten, Map.empty, TypeEnv.empty).toString
    assert(strict.contains("annotation has no recorded proof"), strict)
  }

  test("the pass after inference never rejects a tree, and validation reports what it could not prove") {
    val f = Identifier.Name("f")
    val fnType = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    val str = TypedExpr.Literal(Lit.Str("s"), Type.StrType, Region.empty)
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, Region.empty)
    // f("s") for f: Int -> Int
    val call = TypedExpr.AnnotatedLambda(NonEmptyList.one(f -> fnType),
      TypedExpr.App(TypedExpr.Local(f, fnType, Region.empty), NonEmptyList.one(str), Type.IntType, Region.empty),
      Region.empty)
    // a match on a constructor that does not exist
    val missing: Pattern[(PackageName, Identifier.Constructor), Type] =
      Pattern.PositionalStruct((PackageName.PredefName, Identifier.Constructor("NoSuchConstructor")), Nil)
    val matched = TypedExpr.Match(one,
      NonEmptyList.one(TypedExpr.Branch(missing, None, one)(using Region.empty)), Region.empty)

    def certify(tree: TypedExpr[Region], legacy: Boolean) =
      Infer.certifyTypeConnections(tree, legacy).runFully(Map.empty, Map.empty, Type.builtInKinds, Map.empty)

    List[TypedExpr[Region]](call, matched).foreach { tree =>
      // no inference stands behind a tree from an older compiler
      assert(certify(tree, legacy = true).isLeft)
      val kept = certify(tree, legacy = false).fold(err => fail(err.toString), identity)
      assert(!TestUtils.validateTypes(kept, Map.empty, TypeEnv.empty).isValid)
    }
    val kept = certify(call, legacy = false).fold(err => fail(err.toString), identity)
    assert(TypedExpr.existsIn(kept)(unrecorded), kept.reprString)
    val errors = TestUtils.validateTypes(kept, Map.empty, TypeEnv.empty).toString
    assert(errors.contains("no annotation proof found"), errors)
    assertEquals(certify(matched, legacy = false), Right(matched))
  }
}
