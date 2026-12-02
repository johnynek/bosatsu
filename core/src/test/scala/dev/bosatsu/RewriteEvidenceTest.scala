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
