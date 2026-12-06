package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.rankn.Type
import Identifier.Name
import Type.Var.Bound

/** ExistentialLets.scope on trees built by hand, for the shapes inference
  * does not give it: the pass must leave them as they are and report an
  * opening that has no scope.
  */
class ExistentialLetsTest extends munit.FunSuite {
  import TypedExpr._

  private val a = Bound("a")
  private val c = Bound("c")
  private val h = Bound("h")
  private val k: Kind = Kind.Type
  private def pair(x: Type, y: Type): Type = Type.Tuple(List(x, y))
  // exists a. (a, a)
  private val packed = Type.exists(List(a -> k), pair(Type.TyVar(a), Type.TyVar(a)))
  private val p: TypedExpr[Unit] = Local(Name("p"), packed, ())
  private val opened = pair(Type.TyVar(h), Type.TyVar(h))
  // `x = source; x`, with x at a type that is not the type of source: an
  // opening of source when that has an existential type
  private def opening(name: String, source: TypedExpr[Unit], as: Type): TypedExpr[Unit] =
    Let(Name(name), source, Local(Name(name), as, ()), RecursionKind.NonRecursive, ())
  private def hiding(names: List[Bound], in: TypedExpr[Unit]): TypedExpr[Unit] =
    Generic(Quantification.Exists(NonEmptyList.fromListUnsafe(names.map(_ -> k))), in)
  private def scope(e: TypedExpr[Unit]) = ExistentialLets.scope(e, identity)

  private val bindsHidden: TypedExpr[Unit] => Boolean = TypedExpr.bindsExistential(_)

  test("an opening is scoped by the binder of its hidden type") {
    val tree = hiding(List(h), opening("x", p, opened))
    val scoped = scope(tree).fold(left => fail(s"unscoped: $left"), identity)
    assert(TypedExpr.existsIn(scoped)(bindsHidden), scoped.reprString)
    assert(scoped.getType.sameAs(tree.getType), scoped.reprString)
  }

  test("a let on the way to an opening keeps its name where it was") {
    val one: TypedExpr[Unit] = Literal(Lit.fromInt(1), Type.IntType, ())
    val y = Name("y")
    // y = 1; (the opening). The opening's scope is outside the let, so the
    // definition of y moves out with it under another name, and y stays as
    // a let of that name.
    val tree = hiding(List(h), Let(y, one, opening("x", p, opened), RecursionKind.NonRecursive, ()))
    val scoped = scope(tree).fold(left => fail(s"unscoped: $left"), identity)
    assert(TypedExpr.existsIn(scoped) {
      case Let(`y`, Local(moved, Type.IntType, _), _, _, _) => moved != y
      case _                                              => false
    }, scoped.reprString)
    assert(scoped.getType.sameAs(tree.getType), scoped.reprString)
    // with nothing to scope after it, a let is left alone
    val plain: TypedExpr[Unit] = Let(y, one, Local(y, Type.IntType, ()), RecursionKind.NonRecursive, ())
    assertEquals(scope(hiding(List(h), Let(Name("q"), opening("x", p, opened), plain, RecursionKind.NonRecursive, ()))).map(
      TypedExpr.existsIn(_) {
        case Let(`y`, Literal(_, _, _), Local(`y`, _, _), _, _) => true
        case _                                                  => false
      }), Right(true))
  }

  test("a let opens an existential only when it binds a type the body uses") {
    assertEquals(ExistentialLets.opening(packed, identity).map(_.sameAs(packed)), Some(true))
    // exists a. Int hides nothing
    assertEquals(ExistentialLets.opening(Type.exists(List(a -> k), Type.IntType), identity), None)
    assertEquals(ExistentialLets.opening(Type.IntType, identity), None)
  }

  test("an opening with no binder for its hidden type is reported") {
    val tree = opening("x", p, opened)
    assertEquals(scope(tree), Left((p, opened)))
  }

  test("a let that renames a value at another type is an opening only for an existential") {
    val one: TypedExpr[Unit] = Literal(Lit.fromInt(1), Type.IntType, ())
    // x = 1; (x: String) is ill typed, and it is not an opening
    val renamed = opening("x", one, Type.StrType)
    assertEquals(scope(renamed), Right(renamed))
    // beside a real opening it is left as it is
    val tree = hiding(List(h),
      Let(Name("y"), renamed, opening("z", p, opened), RecursionKind.NonRecursive, ()))
    val scoped = scope(tree).fold(left => fail(s"unscoped: $left"), identity)
    assert(TypedExpr.existsIn(scoped)(bindsHidden), scoped.reprString)
    assert(TypedExpr.existsIn(scoped) {
      case Let(_, Literal(_, _, _), Local(_, Type.StrType, _), _, _) => true
      case _                                                       => false
    }, scoped.reprString)
  }

  test("an opening whose type is not the package's body at the hidden names stays unscoped") {
    // (h, Int) is not (a, a) at any name for a
    val wrong = pair(Type.TyVar(h), Type.IntType)
    assertEquals(scope(hiding(List(h), opening("x", p, wrong))), Left((p, wrong)))
  }

  // A let names the binders of its package's normalized type
  // (ExistentialLets.opening), as Infer and TypeValidator do, and that type
  // has no binder its body does not mention.
  test("a binder the package's body does not mention gets no name") {
    // exists a, c. List[a], whose c stands for nothing
    val list = Type.TyApply(Type.ListType, Type.TyVar(a))
    val vacuous: Type = Type.Exists(NonEmptyList.of(a -> k, c -> k), list)
    val source: TypedExpr[Unit] = Local(Name("p"), vacuous, ())
    val tree = hiding(List(h), opening("x", source, Type.TyApply(Type.ListType, Type.TyVar(h))))
    val scoped = scope(tree).fold(left => fail(s"unscoped: $left"), identity)
    assert(TypedExpr.existsIn(scoped) {
      case Let(_, _, Generic(Quantification.Exists(vars), _), _, _) => vars.length == 1
      case _                                                       => false
    }, scoped.reprString)
  }

  test("an operand evaluated before a package cannot be a call at its hidden type") {
    // f(g(1), opening), where the package that is opened is the call mk(1):
    // g(1) has the type (h, h), and h is named only once the package after
    // it is opened. A name or a lambda there is fine, since it can wait. A
    // call cannot be stored before the opening at a type that does not
    // exist yet.
    val one: TypedExpr[Unit] = Literal(Lit.fromInt(1), Type.IntType, ())
    val g: TypedExpr[Unit] = Local(Name("g"), Type.Fun(NonEmptyList.one(Type.IntType), opened), ())
    val f: TypedExpr[Unit] = Local(Name("f"), Type.Fun(NonEmptyList.of(opened, opened), Type.IntType), ())
    val mk: TypedExpr[Unit] = Local(Name("mk"), Type.Fun(NonEmptyList.one(Type.IntType), packed), ())
    val made = App(mk, NonEmptyList.one(one), packed, ())
    val early = App(g, NonEmptyList.one(one), opened, ())
    val tree = hiding(List(h), App(f, NonEmptyList.of(early, opening("x", made, opened)), Type.IntType, ()))
    assert(scope(tree).isLeft)
    // a name in that place is left where it is
    val named: TypedExpr[Unit] = Local(Name("y"), opened, ())
    val fine = hiding(List(h), App(f, NonEmptyList.of(named, opening("x", made, opened)), Type.IntType, ()))
    assert(scope(fine).isRight)
  }

  test("an operand in front of a package a name holds stays where it is") {
    // f(g(1), opening), where the package that is opened is the name p.
    // Opening it runs nothing, so g(1) still runs first when the let for p
    // is in front of the application, and it is not stored: the call is
    // still an operand of f, at its type (h, h), under the binder of h.
    val one: TypedExpr[Unit] = Literal(Lit.fromInt(1), Type.IntType, ())
    val g: TypedExpr[Unit] = Local(Name("g"), Type.Fun(NonEmptyList.one(Type.IntType), opened), ())
    val f: TypedExpr[Unit] = Local(Name("f"), Type.Fun(NonEmptyList.of(opened, opened), Type.IntType), ())
    val early = App(g, NonEmptyList.one(one), opened, ())
    val tree = hiding(List(h), App(f, NonEmptyList.of(early, opening("x", p, opened)), Type.IntType, ()))
    val scoped = scope(tree).fold(left => fail(s"unscoped: $left"), identity)
    assert(scoped.getType.sameAs(tree.getType), scoped.reprString)
    val pName = Name("p")
    val gName = Name("g")
    scoped match {
      case Let(_, Local(`pName`, _, _), Generic(Quantification.Exists(_), App(_, args, _, _)), _, _) =>
        args.head match {
          case App(Local(`gName`, _, _), _, _, _) => ()
          case other => fail(s"expected the call of g as the first operand: ${other.reprString}")
        }
      case other => fail(s"expected the let of p around the application: ${other.reprString}")
    }
    // The same under a Generic whose variable is in the operand's type: a
    // let for the operand would have to stay under it, and the opening
    // after it too, inside a term that names the hidden type from outside.
    val listC = Type.TyApply(Type.ListType, Type.TyVar(c))
    val nil: TypedExpr[Unit] = Local(Name("nil"), Type.Fun(NonEmptyList.one(Type.IntType), listC), ())
    // the result has the hidden type, so its binder cannot be under the forall
    val take: TypedExpr[Unit] = Local(Name("take"), Type.Fun(NonEmptyList.of(listC, opened), opened), ())
    val under = Generic(Quantification.ForAll(NonEmptyList.one(c -> k)),
      App(take, NonEmptyList.of(App(nil, NonEmptyList.one(one), listC, ()), opening("x", p, opened)), opened, ()))
    scope(hiding(List(h), under)).fold(left => fail(s"unscoped: $left"), identity) match {
      case Let(_, Local(`pName`, _, _), Generic(Quantification.Exists(_), Generic(Quantification.ForAll(_), _)), _, _) => ()
      case other => fail(s"expected the let of p outside the forall: ${other.reprString}")
    }
    // a package that is a call keeps the operand before it in a let, which
    // has to be under the forall, so this one finds no scope
    val mk: TypedExpr[Unit] = Local(Name("mk"), Type.Fun(NonEmptyList.one(Type.IntType), packed), ())
    val made = App(mk, NonEmptyList.one(one), packed, ())
    val strict = Generic(Quantification.ForAll(NonEmptyList.one(c -> k)),
      App(take, NonEmptyList.of(App(nil, NonEmptyList.one(one), listC, ()), opening("x", made, opened)), opened, ()))
    assert(scope(hiding(List(h), strict)).isLeft)
  }

  test("two openings cannot share one hidden name") {
    val f: TypedExpr[Unit] =
      Local(Name("f"), Type.Fun(NonEmptyList.of(opened, opened), Type.IntType), ())
    val tree = hiding(List(h),
      App(f, NonEmptyList.of(opening("x", p, opened), opening("y", p, opened)), Type.IntType, ()))
    assert(scope(tree).isLeft)
  }
}
