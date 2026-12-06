package dev.bosatsu

import SubtypeJudgmentHunt.{Outcome, check}

/** Issue 2586: a witness that has to stand for the hidden types of many
  * values at once. No one type is what every call of a function hides, or
  * every item of a list, but `exists x. x` is above them all and
  * `forall x. x` is below them all, and one of the two is a witness where
  * the variable occurs only one way.
  *
  * Each program is type checked and, when accepted, its recorded proofs are
  * replayed by TypeValidator (SubtypeJudgmentHunt.check).
  */
class ExistentialBoundsTest extends munit.FunSuite {
  private val prelude =
    """struct Pred[a: -*](fn: a -> Bool)
      |struct Wrap(f: exists a. Bool -> (a -> Int))
      |def pick(b: Bool) -> exists a. (a -> Int):
      |  if b: (x: Int) -> x
      |  else: (_: String) -> 0
      |def lens(b: Bool) -> exists a. (List[a] -> Int):
      |  if b: (_: List[Int]) -> 1
      |  else: (_: List[String]) -> 0
      |def mixed(b: Bool) -> exists a, c. (a -> Int, List[c]):
      |  if b: ((x: Int) -> x, [1])
      |  else: ((_: String) -> 0, ["a"])
      |def pick2(b: Bool) -> Int -> exists a. (a -> Int):
      |  _ -> pick(b)
      |def preds(b: Bool) -> exists a. Pred[a]:
      |  if b: Pred((_: Int) -> True)
      |  else: Pred((_: String) -> False)
      |def use(_: exists a. Bool -> (a -> Int)) -> Int: 0
      |def both(b: Bool) -> exists a. (a, a -> Int):
      |  if b: (1, (x: Int) -> x)
      |  else: ("a", (_: String) -> 0)
      |def len(_: List[a]) -> Int: 0
      |def total(_: List[List[a]]) -> Int: 0
      |def both_len(_: List[a], _: List[a]) -> Int: 0
      |def same(_: a, _: a) -> Bool: True
      |def cons(h: t, tl: List[t]) -> List[t]: [h, *tl]
      |def pkgs(b: Bool) -> exists a. List[a]:
      |  if b: [1]
      |  else: ["a"]
      |def hide(b: Bool) -> exists a. a:
      |  if b: 1
      |  else: "a"
      |def hk[f: -* -> *](b: Bool) -> exists a. ((f[a] -> Int) -> Int):
      |  if b: (_: f[Int] -> Int) -> 0
      |  else: (_: f[String] -> Int) -> 1
      |def total3(_: List[List[a]], _: Int) -> Int: 0
      |def total2(_: List[List[a]], _: List[List[a]]) -> Int: 0
      |def feed(_: a -> Int, _: List[a]) -> Int: 0
      |def f3(_: (a, Int), _: a) -> Int: 0
      |def app2(f: a -> Int, x: a) -> Int: f(x)
      |def app3(f: (a, a, a) -> Int, x: a) -> Int: f(x, x, x)
      |def poly(_: b, _: Int, _: String) -> Int: 0
      |def on_pkg(f: (exists a. List[a]) -> Int, p: exists a. List[a]) -> Int: f(p)
      |ps: List[exists a. List[a]] = [pkgs(True), pkgs(False)]
      |es: List[exists a. (a, a -> Int)] = []
      |""".stripMargin

  private def accepted(src: String)(using munit.Location): Unit =
    check(prelude + src + "\n") match {
      case Outcome.Accepted => ()
      case other            => fail(s"expected the program to type check, got ${other.kind}:\n$src\n$other")
    }

  private def rejected(src: String)(using munit.Location): Unit =
    check(prelude + src + "\n") match {
      case Outcome.Rejected(_) => ()
      case other               => fail(s"expected a type error, got ${other.kind}:\n$src\n$other")
    }

  private def reports(src: String, errors: List[String])(using munit.Location): Unit =
    check(prelude + src + "\n") match {
      case Outcome.Rejected(message) =>
        errors.foreach { error =>
          assert(message.contains(error), s"expected the error `$error` in:\n$message")
        }
      case other => fail(s"expected a type error, got ${other.kind}")
    }

  // `exists a. Bool -> (a -> Int)` promises one hidden type for every call,
  // and each call of pick hides its own. It still has that type, with
  // `a := forall x. x`: whoever opens it can only pass the result a value
  // that has every type, which is fine whatever a call hid.
  test("a function whose calls each hide a contravariant type has one hidden type for them all") {
    // a name, a lambda, and a lambda whose branches hide different types
    accepted("main: exists a. Bool -> (a -> Int) = pick")
    accepted("main: exists a. Bool -> (a -> Int) = b -> pick(b)")
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  if b: (x: Int) -> x
        |  else: (_: String) -> 0)""".stripMargin
    )
    // under a covariant constructor in the argument, and a user's own
    // contravariant type
    accepted("main: exists a. Bool -> (List[a] -> Int) = lens")
    accepted("main: exists a. Bool -> Pred[a] = preds")
    // two variables, one each way: `forall x. x` for a, `exists x. x` for c
    accepted("main: exists a, c. Bool -> (a -> Int, List[c]) = mixed")
    // curried: the existential moves to the innermost result
    accepted("main: exists a. Bool -> Int -> (a -> Int) = pick2")
    // as a function argument, a list item, a constructor argument and a
    // branch
    accepted("main = use(pick)")
    accepted("main: List[exists a. Bool -> (a -> Int)] = [pick]")
    accepted("main = Wrap(pick)")
    accepted(
      """def main(c: Bool) -> exists a. Bool -> (a -> Int):
        |  if c: pick
        |  else: _ -> ((x: Int) -> x)""".stripMargin
    )
    // packed, and then used at the one hidden type
    accepted(
      """packed: exists a. Bool -> (List[a] -> Int) = lens
        |main = (
        |  p = packed
        |  p(True)([]))""".stripMargin
    )
    // the variance is that of a type constructor the type itself binds:
    // under a contravariant f, the a of `(f[a] -> Int) -> Int` is
    // contravariant
    accepted("main: forall f: -* -> *. exists a. Bool -> ((f[a] -> Int) -> Int) = hk")
  }

  // The first check, with one hidden type for the whole term, is always
  // tried first, so what it accepts is typed as it was. These were accepted
  // before, and each has a contravariant variable that the second check
  // would move: of a higher kind, where no bound is a witness, and in an
  // existential that an unused forall splits in two.
  test("a term that has one hidden type for every call is checked as it was") {
    accepted(
      """def main(v: forall t0. exists t1. Box[Ph[t1]] -> Sink[Lift[Lift[Lift[Lift[List]]], t1]]) -> exists t4, t3: +* -> *. Box[Ph[t4]] -> Sink[t3[t4]]:
        |  v""".stripMargin
    )
    accepted(
      """def main(take: (exists t8. forall t7, t6. exists t5. String -> String -> t8 -> t5) -> Int, v: forall t0: +* -> *. exists t1. t0[t0[t0[t1]]]) -> Int:
        |  take(v)""".stripMargin
    )
    accepted(
      """def main(v: forall t0: +* -> *. exists t1. t0[t0[t0[t1]]]) -> exists t8. forall t7, t6. exists t5. String -> String -> t8 -> t5:
        |  v""".stripMargin
    )
  }

  // With the variable both ways there is no such witness, and accepting
  // this would be unsound: the first component of one call could be given
  // to the second component of another, an Int to a function on Strings.
  test("a function whose calls hide an invariant type does not") {
    rejected("main: exists a. Bool -> (a, a -> Int) = both")
    // a term that does use one witness for every call has the type
    accepted(
      """main: exists a. Bool -> (a, a -> Int) = b -> (
        |  if b: (1, (x: Int) -> x)
        |  else: (2, (x: Int) -> x.add(1)))""".stripMargin
    )
    // and one hidden type can always be hidden again by each call
    accepted("def main(f: exists a. Bool -> (a, a -> Int)) -> (Bool -> exists a. (a, a -> Int)): f")
  }

  // A polymorphic function is a function on packages: `len` takes a
  // `List[exists x. x]`, and each `exists a. List[a]` is one.
  test("a polymorphic function is used where one on existential packages is expected") {
    accepted("main: (exists a. List[a]) -> Int = len")
    accepted("main = on_pkg(len, pkgs(True))")
    accepted("main: List[(exists a. List[a]) -> Int] = [len]")
    accepted("main = ps.map_List(len)")
    // a is both ways in feed's type, and each bound is tried: the function
    // takes whatever a call hides only with `a := forall x. x`
    accepted("main: (exists a. (a -> Int), List[forall x. x]) -> Int = feed")
    // a term whose type is a forall over an existential, against an
    // existential: the forall is instantiated at its bound
    accepted(
      """def main(v: forall a. exists b. (List[a] -> Int, b)) -> exists c. ((exists d. List[d]) -> Int, c):
        |  v""".stripMargin
    )
    accepted(
      """def main(v: List[forall a. exists b. (List[a] -> Int, b)]) -> List[exists c. ((exists d. List[d]) -> Int, c)]:
        |  v""".stripMargin
    )
    // the eta-expanded forms were the way to write these before
    accepted("main = on_pkg(p -> len(p), pkgs(True))")
    accepted("main = ps.foldl_List(0, (n, p) -> n.add(len(p)))")
  }

  test("a term cannot specialize at a bound that would change its result type") {
    reports(
      """def main(v: forall a. exists b. (List[a] -> List[a], b)) -> exists c. ((exists d. List[d]) -> List[Int], c):
        |  v""".stripMargin,
      List("would escape into the type")
    )
  }

  test("an alias can erase a hidden type moved into a function result") {
    // pick forces the per-call retry, where checking local moves the
    // existential into the result before expanding Ignore.
    accepted(
      """type Ignore[a: -*] = exists x. List[x]
        |main: exists a. Bool -> (a -> Int) = b -> (
        |  local: exists a. Bool -> Ignore[a] = pkgs
        |  pick(eq_Int(len(local(b)), 0)))""".stripMargin
    )
  }

  // Here no annotation names the instance: the function's own type
  // parameter is put at the bound, where it is not in the result type.
  test("a polymorphic function is applied to packages that hide different types") {
    accepted("main = total(ps)")
    accepted("main = total([pkgs(True), pkgs(False)])")
    accepted("main = both_len(pkgs(True), pkgs(False))")
    // each of the two arguments fails over hidden types of its own
    accepted("main = total2(ps, ps)")
    // an application that needs a bound, used by another that does, when
    // it has a name
    accepted(
      """main = (
        |  n = total(ps)
        |  total3(ps, n))""".stripMargin
    )
  }

  // A bound makes these check as well, with `a := exists x. x`, and they are
  // errors: no hidden type is why the two arguments differ, or the result
  // would get a type nobody wrote.
  test("a bound is not a way around an argument of the wrong type") {
    rejected("main = same(1, \"x\")")
    rejected("main = both_len([1], [\"x\"])")
    rejected("main = same(pkgs(True), \"x\")")
    rejected("main = cons(\"s\", es)")
    rejected("main = [1, \"x\"]")
    rejected("main: (Int, String) -> Bool = same")
    // a hidden type is one side of this mismatch, and Int is the other
    rejected("main = same(hide(True), 1)")
  }

  // These fail over two hidden types, as the applications above that are
  // accepted do. What differs is that the type parameter is in the result:
  // at a bound, the application would be a `List[exists x. x]`, a type
  // nobody wrote, where every other application gets a type read off its
  // arguments.
  test("a type parameter in the result of an application is never put at a bound") {
    rejected("main = cons(hide(True), pkgs(False))")
    rejected(
      """def main(p: exists a. List[a], q: exists a. a) -> Int:
        |  _ = cons(q, p)
        |  0""".stripMargin
    )
    // with the type written, it is an ordinary check against it
    accepted(
      """def main(p: exists a. List[a], q: exists a. a) -> List[exists a. a]:
        |  cons(q, p)""".stripMargin
    )
  }

  // Checking an argument again can't be allowed to undo what the first
  // check learned where there is nothing to try: the first argument here
  // makes `a` an Int, which is what makes the second one wrong as well.
  test("an application that fails still reports each argument that is wrong") {
    reports(
      "main = f3((1, \"x\"), \"s\")",
      List("type mismatch in call to f3, argument 1 of 2", "type mismatch in call to f3, argument 2 of 2")
    )
    // the same one level up: the lambda fails inside an application that
    // could be tried at a bound, and what its check learned, that `a` is a
    // String, is why the second argument of app2 is wrong
    reports(
      "main = app2(n -> f3((n, \"x\"), \"s\"), 1)",
      List("type mismatch in call to f3, argument 1 of 2", "type mismatch in call to app2, argument 2 of 2")
    )
    // and for a judgment that could be tried at a bound: poly against
    // `(a, a, a) -> Int` fails, and makes `a` an Int on the way
    reports(
      "main = app3(poly, True)",
      List("type mismatch in call to app3, argument 1 of 2", "type mismatch in call to app3, argument 2 of 2")
    )
  }
}
