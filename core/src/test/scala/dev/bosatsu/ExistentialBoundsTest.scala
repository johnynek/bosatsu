package dev.bosatsu

import dev.bosatsu.rankn.Type
import SubtypeJudgmentHunt.{Outcome, check}

/** Issue 2586: a witness that has to stand for the hidden types of many values
  * at once. No one type is what every call of a function hides, or every item
  * of a list, but `exists x. x` is above them all and `forall x. x` is below
  * them all, and one of the two is a witness where the variable occurs only one
  * way.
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
      |type PickFn[a] = Bool -> (a -> Int)
      |def pick_c(b: Bool) -> exists a, c. (a -> Int, c): (pick(b), 1)
      |def nestf(_: List[a]) -> Option[forall c. List[c] -> Int]: None
      |def use_nest(_: (exists b. List[b]) -> Option[(exists d. List[d]) -> Int]) -> Int: 0
      |def take(_: exists a. List[List[a]]) -> Int: 0
      |def take_pair(_: exists a. (a -> Int, a -> Int)) -> Int: 0
      |def total4(_: List[List[a]], _: b) -> Int: 0
      |external ef: (exists a. (a, a -> Int)) -> Int
      |def both2(f: t -> Int, g: t -> Int) -> (t -> Int, t -> Int): (f, g)
      |(fp: ((Int, Int -> Int)) -> Int) = _ -> 1
      |def with_all(_: List[List[a]], _: List[List[a]] -> Int) -> Int: 0
      |def use_ll(_: (exists b. List[b]) -> exists b. List[b]) -> Int: 0
      |def idl(xs: List[a]) -> List[a]: xs
      |def same2(_: a, _: a, _: Int) -> Int: 0
      |def inv3(_: a, _: a -> Int, _: Int) -> Int: 0
      |def use_pc(_: exists a. Bool -> (a -> Int)) -> Int: 0
      |type Pk[a] = exists c. (a, a -> Int, c -> Int, c -> Int, Int)
      |def take_p(_: exists a. Pk[a]) -> Int: 0
      |def take4(_: exists a, c. (a -> Int, a -> Int, c, c -> Int, Int)) -> Int: 0
      |def feed2(_: b -> Int, _: b, _: b, _: List[List[c]]) -> Int: 0
      |def tp3(_: exists c. (c -> Int, c -> Int, (exists x. x) -> Int)) -> Int: 0
      |""".stripMargin

  private def accepted(src: String)(using munit.Location): Unit =
    check(prelude + src + "\n") match {
      case Outcome.Accepted => ()
      case other            =>
        fail(
          s"expected the program to type check, got ${other.kind}:\n$src\n$other"
        )
    }

  private def rejected(src: String)(using munit.Location): Unit =
    check(prelude + src + "\n") match {
      case Outcome.Rejected(_) => ()
      case other               =>
        fail(s"expected a type error, got ${other.kind}:\n$src\n$other")
    }

  private def reports(src: String, errors: List[String])(using
      munit.Location
  ): Unit =
    check(prelude + src + "\n") match {
      case Outcome.Rejected(message) =>
        errors.foreach { error =>
          assert(
            message.contains(error),
            s"expected the error `$error` in:\n$message"
          )
        }
      case other => fail(s"expected a type error, got ${other.kind}")
    }

  // `exists a. Bool -> (a -> Int)` promises one hidden type for every call,
  // and each call of pick hides its own. It still has that type, with
  // `a := forall x. x`: whoever opens it can only pass the result a value
  // that has every type, which is fine whatever a call hid.
  test(
    "a function whose calls each hide a contravariant type has one hidden type for them all"
  ) {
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
    // curried, under an alias of the function type, and with another
    // existential in the result
    accepted("main: exists a. Bool -> Int -> (a -> Int) = pick2")
    accepted("main: exists a. PickFn[a] = pick")
    accepted("main: List[exists a. PickFn[a]] = [pick]")
    accepted("main: exists a. Bool -> exists c. (a -> Int, c) = pick_c")
    accepted(
      "main: exists a. Bool -> exists c. (a -> Int, c) = b -> (pick(b), 1)"
    )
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
    accepted(
      "main: forall f: -* -> *. exists a. Bool -> ((f[a] -> Int) -> Int) = hk"
    )
    // and with a variable each way under it, neither bound is right for
    // both: read as invariant, they would be tried at one bound together
    accepted(
      """def hk2[f: -* -> *](b: Bool) -> exists a, c. ((f[a] -> Int) -> Int, f[c] -> Int):
        |  if b: ((_: f[Int] -> Int) -> 0, (_: f[Int]) -> 1)
        |  else: ((_: f[String] -> Int) -> 1, (_: f[String]) -> 0)
        |main: forall f: -* -> *. exists a, c. Bool -> ((f[a] -> Int) -> Int, f[c] -> Int) = hk2""".stripMargin
    )
    // and the same where no function is around them to hide them per call
    accepted(
      """def hk2[f: -* -> *](b: Bool) -> exists a, c. ((f[a] -> Int) -> Int, f[c] -> Int):
        |  if b: ((_: f[Int] -> Int) -> 0, (_: f[Int]) -> 1)
        |  else: ((_: f[String] -> Int) -> 1, (_: f[String]) -> 0)
        |main: forall f: -* -> *. exists a, c. (((f[a] -> Int) -> Int, f[c] -> Int), ((f[a] -> Int) -> Int, f[c] -> Int)) = (hk2(True), hk2(False))""".stripMargin
    )
  }

  // Checked with what each call hides in the function's result, the body
  // of the function has a type of its own for the hidden type, as for any
  // existential. With `forall x. x` in its place, a parameter of that type
  // would be one no pattern matches.
  test(
    "the body of a function whose calls each hide a type is checked with a type for it"
  ) {
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  if b: (x -> (
        |    match x:
        |      case 0: 1
        |      case _: 2))
        |  else: (_: String) -> 0)""".stripMargin
    )
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  if b: ((x, y)) -> x.add(y)
        |  else: (_: String) -> 0)""".stripMargin
    )
    // one such function inside another: the inner one is checked the same
    // way when the outer one is checked again
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  n = use_pc(q -> (
        |    if q: ((x, y)) -> x.add(y)
        |    else: (_: String) -> 0))
        |  f = pick(b)
        |  x -> f(x).add(n))""".stripMargin
    )
    // and a check inside it has its own retries, as outside any: `a` of
    // with_all, and of idl, is both ways, and needs `exists x. x`
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  n = with_all(ps, _ -> 0)
        |  f = pick(b)
        |  x -> f(x).add(n))""".stripMargin
    )
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  n = use_ll(idl)
        |  f = pick(b)
        |  x -> f(x).add(n))""".stripMargin
    )
  }

  // The first check, with one hidden type for the whole term, is always
  // tried first, so what it accepts is typed as it was. These were accepted
  // before, and each has a contravariant variable that a bound is no
  // witness for: of a higher kind, and in an existential that an unused
  // forall splits in two.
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
    accepted(
      "def main(f: exists a. Bool -> (a, a -> Int)) -> (Bool -> exists a. (a, a -> Int)): f"
    )
  }

  // A polymorphic function is a function on packages: `len` takes a
  // `List[exists x. x]`, and each `exists a. List[a]` is one.
  test(
    "a polymorphic function is used where one on existential packages is expected"
  ) {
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
  test(
    "a polymorphic function is applied to packages that hide different types"
  ) {
    accepted("main = total(ps)")
    accepted("main = total([pkgs(True), pkgs(False)])")
    accepted("main = both_len(pkgs(True), pkgs(False))")
    // each of the two arguments fails over hidden types of its own
    accepted("main = total2(ps, ps)")
    // an application that needs a bound, used by another that does
    accepted(
      """main = (
        |  n = total(ps)
        |  total3(ps, n))""".stripMargin
    )
  }

  // Not a function this time, but a constructor: no one type is what every
  // item of the list hides, or both parts of the pair, and the witness is
  // the bound that all of them are below, or above.
  test(
    "a constructor applied to values that each hide a type is checked against an existential"
  ) {
    accepted("main: exists a. List[List[a]] = [pkgs(True), pkgs(False)]")
    accepted("main: exists a. (a -> Int, a -> Int) = (pick(True), pick(False))")
    accepted(
      "main: exists a. Bool -> (a -> Int, a -> Int) = b -> (pick(b), pick(b))"
    )
    accepted(
      "main: exists a. Option[(Pred[a], Pred[a])] = Some((preds(True), preds(False)))"
    )
    // as an argument, a result, and the branches of a match
    accepted("main = take([pkgs(True), pkgs(False)])")
    accepted("main = take_pair((pick(True), pick(False)))")
    accepted(
      "def main(b: Bool) -> exists a. (a -> Int, a -> Int): (pick(b), pick(True))"
    )
    accepted(
      """def main(b: Bool) -> exists a. (a -> Int, a -> Int):
        |  if b: (pick(b), pick(True))
        |  else: (pick(False), pick(b))""".stripMargin
    )
    // the existential is under a forall, over one, and both
    accepted(
      "main: forall b. exists a. (b -> (a -> Int), b -> (a -> Int)) = (_ -> pick(True), _ -> pick(False))"
    )
    accepted(
      "main: exists a. forall c. (a -> Int, a -> Int, c -> c) = (pick(True), pick(False), x -> x)"
    )
    accepted(
      "main: forall b. exists a. forall c. (b -> (a -> Int), b -> (a -> Int), c -> c) = (_ -> pick(True), _ -> pick(False), x -> x)"
    )
    accepted(
      "main: forall b. exists a, d. forall c. (b -> (a -> Int), b -> (a -> Int), d, c -> d) = (_ -> pick(True), _ -> pick(False), 1, _ -> 2)"
    )
    // two variables: a bound for each, and a bound for one where the
    // other is the one type the term gives it
    accepted(
      "main: exists a, c. (a -> Int, a -> Int, List[c], List[c]) = (pick(True), pick(False), pkgs(True), pkgs(False))"
    )
    accepted(
      "main: exists a, c. (a -> Int, a -> Int, c, c -> Int) = (pick(True), pick(False), 1, (x: Int) -> x)"
    )
    // a variable that is both ways, at each bound
    accepted(
      "main: exists a. (List[List[a]], a -> a) = ([pkgs(True), pkgs(False)], x -> x)"
    )
    accepted(
      "main: exists a. (a -> Int, a -> Int, List[a] -> List[a]) = (pick(True), pick(False), xs -> xs)"
    )
    // the variable that is solved for moves into the function's result,
    // so the term comes back with its type written that way
    accepted(
      "main: exists a, g: +* -> *. Bool -> (a -> Int, g[Int]) = b -> (pick(b), [1])"
    )
    accepted(
      """def pickl(b: Bool) -> exists a. (a -> Int, List[Int]): (pick(b), [1])
        |main: exists a, g: +* -> *. Bool -> (a -> Int, g[Int]) = pickl""".stripMargin
    )
  }

  test(
    "a constructor is not checked against an existential that has no witness"
  ) {
    // the hidden type is both ways, so no bound is above and below it
    rejected("main: exists a. (a, a -> Int) = (hide(True), pick(False))")
    // the forall around the existential is still one the term has to be
    // polymorphic in
    rejected(
      "main: forall b. exists a. (b -> (a -> Int), b -> (a -> Int), b) = (_ -> pick(True), _ -> pick(False), 1)"
    )
    // a hidden type is one side of this mismatch and Int is the other, so
    // no bound is tried, though `exists x. x` is a type for every item
    rejected("main: exists a. List[a] = [hide(True), 1]")
    // `exists a. a` at its bound is itself, so there is nothing to try
    rejected("main: exists a. a = inv3(hide(True), pick(False), 0)")
    // and these fail over no hidden type at all
    rejected("main: exists a. List[List[a]] = [pkgs(True), 1]")
    rejected(
      "main: exists f: * -> *. (f[Int], f[Int]) = (pkgs(True), pkgs(False))"
    )
  }

  // The retry of the outer check makes the inner one again. A term is
  // then checked the way that worked for it before, or has its own retries
  // if it was not reached before (Infer.Impl.retryTerm), and a judgment
  // inside the retry of another goes to its bounds at once
  // (Infer.RetryScope.JudgmentAllAtBounds).
  test("a check that needs a bound inside another that does is accepted") {
    // an application in an argument of an application
    accepted("main = total3(ps, total(ps))")
    accepted("main = total3(ps, total3(ps, total(ps)))")
    accepted(
      "main = on_pkg(xs -> total3(ps, len(xs).add(total(ps))), pkgs(True))"
    )
    // a forall inside the instance of another: `exists x. x` for both a
    // and c of nestf
    accepted("main = use_nest(nestf)")
    // a term checked against an existential in an argument of an
    // application, an application inside such a term, and such a term
    // inside another
    accepted("main = total3(ps, take([pkgs(True), pkgs(False)]))")
    accepted(
      "main: exists a. (a -> Int, a -> Int, Int) = (pick(True), pick(False), total(ps))"
    )
    accepted(
      "main: exists a. (a -> Int, a -> Int, exists c. List[List[c]]) = (pick(True), pick(False), [pkgs(True), pkgs(False)])"
    )
    // a forall over an existential under another, each instantiated at
    // `exists x. x`
    accepted(
      """def main(v: forall a. exists b. forall c. exists d. (List[a] -> Int, List[c] -> Int, b, d)) -> exists p, q. ((exists x. List[x]) -> Int, (exists y. List[y]) -> Int, p, q):
        |  v""".stripMargin
    )
    // a name whose type is a forall over an existential, in an argument
    accepted(
      """def take_fe(_: List[List[a]], _: exists c. ((exists d. List[d]) -> Int, c)) -> Int: 0
        |def main(v: forall a. exists b. (List[a] -> Int, b)) -> Int:
        |  x = v
        |  take_fe(ps, x)""".stripMargin
    )
    // an argument is checked against `exists x. x`, which is its own
    // instance at its bound: that check is made as it always is
    accepted("main = total3(ps, total4(ps, 1))")
    // the inner check needs a bound for a variable that is both ways
    accepted("main = total3(ps, with_all(ps, _ -> 0))")
    accepted(
      "main: exists a. (a -> Int, a -> Int, Int) = (pick(True), pick(False), with_all(ps, _ -> 0))"
    )
    // the inner check comes after the failure, so the retry is where it is
    // first reached
    accepted(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  n = k(hide(True)).add(k(hide(False)))
        |  p = total(ps)
        |  n.add(p))""".stripMargin
    )
  }

  // One term can be checked against an existential more than once: against
  // an alias of another existential inside the first, and against what is
  // left of the existential once some of its variables are at their
  // bounds. Each of those checks has retries of its own
  // (Infer.RetrySite), also when the term is inside one that is retried.
  test(
    "a term checked against an existential inside another is retried as each of them needs"
  ) {
    val one = "(1, (x: Int) -> x, pick(True), pick(False), 0)"
    accepted(s"main = take_p($one)")
    accepted(s"main = total3(ps, take_p($one))")
    accepted(
      s"main = take_p((1, (x: Int) -> x, pick(True), pick(False), take_p($one)))"
    )
    // two variables, one at a bound and one that is solved for, three deep
    def nest(depth: Int): String =
      if (depth == 0) "0"
      else
        s"take4((pick(True), pick(False), 1, (x: Int) -> x, ${nest(depth - 1)}))"
    accepted(s"main = ${nest(3)}")
    accepted(s"main = total3(ps, total3(ps, ${nest(2)}))")
    // before and after the failure that gets the term around them retried
    accepted(
      s"""main: exists a. (a -> Int) -> Int = k -> (
         |  t = take_p($one)
         |  n = k(hide(True)).add(k(hide(False)))
         |  n.add(t))""".stripMargin
    )
    accepted(
      s"""main: exists a. (a -> Int) -> Int = k -> (
         |  n = k(hide(True)).add(k(hide(False)))
         |  t = take_p($one)
         |  n.add(t))""".stripMargin
    )
  }

  // The inner tuple here checks the ordinary way, with `a := Int`, and so
  // does the outer one, whose own check is only made again for `c`, with
  // `forall x. x`. The second check of the outer one is of the same term
  // against another existential, and has a record of its own
  // (Infer.RetrySite): read as the first one's, it would put `a` at
  // `exists x. x` for a tuple whose check never failed.
  test(
    "a check of a term inside another check of it is not made the way the outer one was"
  ) {
    val src = prelude +
      """type P2[a] = exists c. (a, c -> Int, c -> Int, Int)
        |def take_p2(_: exists a. P2[a]) -> Int: 0
        |main = take_p2((1, pick(True), pick(False), take_p2((1, pick(True), pick(False), 0))))
        |""".stripMargin
    def mentionsTop(t: Type): Boolean =
      t.sameAs(Type.top) || (t match {
        case Type.TyApply(on, arg) => mentionsTop(on) || mentionsTop(arg)
        case Type.ForAll(_, in)    => mentionsTop(in)
        case Type.Exists(_, in)    => mentionsTop(in)
        case _                     => false
      })
    assertEquals(check(src), Outcome.Accepted)
    SubtypeJudgmentHunt.infer(SubtypeJudgmentHunt.preamble + src) match {
      case Right((_, program)) =>
        val atTop = program.lets.collect {
          case (name, _, te) if name.sourceCodeRepr == "main" =>
            te.allTypes.filter(mentionsTop)
        }.flatten
        assertEquals(atTop.map(SubtypeJudgmentHunt.render), Nil)
      case Left(err) => fail(err)
    }
  }

  // These fail every way while the type of `k` is still to be solved for,
  // and check once the lambda is retried with it at a bound. A failure
  // outside any retry is not held against them (Infer.Impl.retryTerm).
  // One inside a retry is: the same application as an argument of another
  // that is retried first, `total3([[1]], feed2(...))`, is still rejected.
  test(
    "a term that fails every retry outside any has them again when the term around it is retried"
  ) {
    accepted(
      "main: exists a. (a -> Int) -> Int = k -> feed2(k, hide(True), hide(False), ps)"
    )
    accepted(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  r = feed2(k, hide(True), hide(False), ps)
        |  n = k(hide(True)).add(k(hide(False)))
        |  n.add(r))""".stripMargin
    )
    accepted(
      "main: exists a. (a -> Int) -> Int = k -> tp3((pick(True), pick(False), k))"
    )
  }

  // What is recorded for a term names the attempt that checked. `a` is
  // both ways in feedx and in the type of main, so each has `exists x. x`
  // tried first and `forall x. x` second, and needs the second. The inner
  // application is checked again inside both attempts for the tuple, and
  // inside the second it has to be checked the way it was recorded.
  test(
    "a term checked again is checked by the attempt that was recorded for it"
  ) {
    val feedx = "def feedx(_: a -> Int, _: a -> Int, _: List[a]) -> Int: 0\n"
    accepted(feedx + "main = feedx(pick(True), pick(False), [])")
    accepted(
      feedx +
        """main: exists a. (a -> Int, a -> Int, List[a]) = (pick(True), pick(False), (
          |  _ = feedx(pick(True), pick(False), [])
          |  []))""".stripMargin
    )
  }

  // A retry checks again the terms inside the one it retries, and puts
  // none of them at a bound that did not fail over hidden types itself, in
  // this check or an earlier one. A judgment inside the retry of another
  // goes to a bound only for a variable that faces hidden types and
  // nothing else.
  test(
    "a mismatch inside a term or a judgment that is retried at its bounds is still an error"
  ) {
    rejected(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  n = k(hide(True)).add(k(hide(False)))
        |  p = total(ps)
        |  same2(1, "x", n.add(p)))""".stripMargin
    )
    rejected(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  n = k(hide(True)).add(k(hide(False)))
        |  p = total(ps)
        |  same2(hide(True), 1, n.add(p)))""".stripMargin
    )
    rejected("main = total3(ps, total3(ps, same2(1, \"x\", 0)))")
    // a judgment inside the retry of another: `c` is not put at a bound
    // to make an Int and a String one type
    rejected(
      """def nestm(_: List[a]) -> Option[forall c. (c, c) -> Bool]: None
        |def use_nestm(_: (exists b. List[b]) -> Option[(Int, String) -> Bool]) -> Int: 0
        |main = use_nestm(nestm)""".stripMargin
    )
    // the same after a judgment that does need its bound, which is what
    // gets the last retry made: neither `d` goes to a bound, the forall's
    // or the existential's, since the other side hides no type
    def afterOne(second: String, target: String): String =
      s"""def nestm2(_: List[a]) -> Option[(forall c. List[c] -> Int, $second)]: None
         |def use_nestm2(_: (exists b. List[b]) -> Option[((exists e. List[e]) -> Int, $target)]) -> Int: 0
         |main = use_nestm2(nestm2)""".stripMargin
    rejected(afterOne("forall d. (d, d) -> Bool", "(Int, String) -> Bool"))
    accepted(afterOne("forall d. (d, d) -> Bool", "(Int, Int) -> Bool"))
    rejected(afterOne("(Int, String)", "exists d. (d, d)"))
    accepted(afterOne("(Int, Int)", "exists d. (d, d)"))
    // nor where the other side hides a type somewhere else: what `d`
    // faces is an Int and a String, or an Int and a hidden type
    rejected(
      afterOne(
        "forall d. (d, d) -> Option[Int]",
        "(Int, String) -> exists g. Option[g]"
      )
    )
    accepted(
      afterOne(
        "forall d. (d, d) -> Option[Int]",
        "(Int, Int) -> exists g. Option[g]"
      )
    )
    rejected(afterOne("forall d. (d, d) -> Int", "(Int, exists g. g) -> Int"))
    rejected(
      afterOne(
        "forall d. (List[d], d, d) -> Int",
        "(exists g. List[g], Int, String) -> Int"
      )
    )
    // nor where what `d` faces only has a hidden type in it: two function
    // types that differ in their results, two type constructors, and two
    // types that name an existential through an alias and are a List[Int]
    // and an Option[Int]
    rejected(
      afterOne(
        "forall d. (d, d) -> Int",
        "((exists g. g) -> Int, (exists h. h) -> String) -> Int"
      )
    )
    rejected(
      afterOne(
        "forall d. Int -> (d, d)",
        "Int -> (Ph[exists g. g], Pred[exists h. h])"
      )
    )
    rejected(
      "type Const[a] = Int\n" +
        afterOne(
          "forall d. (d, d) -> Int",
          "(List[Const[Hide]], Option[Const[Hide]]) -> Int"
        )
    )
    // and where it faces the two hidden types themselves, it does
    accepted(afterOne("forall d. (d, d) -> Int", "exists g, h. (g, h) -> Int"))
    // the same for a forall over an existential inside another, at the
    // root of a term's type: `c` faces a hidden type in the second part,
    // and an Int and a String in the third
    def underAnother(third: String): String =
      s"""def main(v: forall a. exists b. forall c. exists d. (List[a] -> Int, List[c] -> Int, (c, c) -> Bool, b, d)) -> exists p, q. ((exists x. List[x]) -> Int, (exists y. List[y]) -> Int, $third, p, q):
         |  v""".stripMargin
    rejected(underAnother("(Int, String) -> Bool"))
    accepted(underAnother("(exists z. z, exists w. w) -> Bool"))
  }

  // The first check stops at the first failure, so it never reaches a
  // mismatch that comes after one over hidden types in a sequence of lets.
  // The retry then checks the whole term with `a := exists x. x`, where
  // `k(1)` and `k("x")` are both right. This is a type the term has, and
  // not a mismatch that a bound hides: `k -> k(1).add(k("x"))` alone fails
  // over an Int and a String, and is not retried.
  test("a term retried at its bounds is checked whole at them") {
    accepted(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  n = k(hide(True)).add(k(hide(False)))
        |  m = k(1).add(k("x"))
        |  n.add(m))""".stripMargin
    )
    rejected("main: exists a. (a -> Int) -> Int = k -> k(1).add(k(\"x\"))")
  }

  // The retry gives the parameter of the lambda the type `forall x. x`,
  // and a constructor pattern on a value of that type is accepted by
  // inference with a tree that TypeValidator rejects: the match has no
  // instance of the type to read the constructor off. Inside a retry that
  // pattern is refused (Infer.Impl.instDataCon), so the program is
  // rejected as it was, and not accepted with a proof that does not
  // replay. It is a sound program, and accepting it needs the match to say
  // which instance it is of.
  test("a retry does not accept a pattern on a value of type forall x. x") {
    rejected(
      """main: exists a. ((a -> Int) -> Int) -> Int = h -> (
        |  n = h(pick(True)).add(h(pick(False)))
        |  m = h(((x, y)) -> x.add(y))
        |  n.add(m))""".stripMargin
    )
    // without the pattern it is accepted
    accepted(
      """main: exists a. ((a -> Int) -> Int) -> Int = h -> (
        |  n = h(pick(True)).add(h(pick(False)))
        |  m = h(_ -> 1)
        |  n.add(m))""".stripMargin
    )
  }

  // What is recorded for a term is read without regard to the types around
  // it. `g(x, 1, hide(True), hide(False))` fails over the two hidden types
  // of `b` while the type of `x` is still to be solved for, and checks with
  // both `c` and `b` at `exists x. x`. When `f` is then retried with
  // `a := exists x. x`, the application is checked that way at once, and
  // `x`, now of a hidden type, and 1 are both a `c`. Checked for the first
  // time with `x` of that type, as in f2, the same application fails over
  // a hidden type and an Int, and is not retried. Both are pinned here so
  // that a change to either is seen.
  test(
    "a term checked again at a recorded bound is not checked the ordinary way first"
  ) {
    val g = "def g(_: c, _: c, _: b, _: b) -> Int: 0\n"
    accepted(
      g + """def f(_: a -> Int, _: a, _: a) -> Int: 0
            |main = f(x -> g(x, 1, hide(True), hide(False)), hide(True), hide(False))""".stripMargin
    )
    rejected(
      g + """def f2(_: (exists x. x) -> Int) -> Int: 0
            |main = f2(x -> g(x, 1, hide(True), hide(False)))""".stripMargin
    )
  }

  // A retry of a term checks again every term inside it, and one of those
  // can need a second try of its own: the general path after a quick look
  // (Infer.Impl.quickLookOrElse), or the other order of quantifiers
  // (Infer.Impl.orElseOtherOrder).
  test("a check inside the retry of a term can have its own second try") {
    // both2's quick look guesses t from ef, and only the general path
    // finds the instance its second argument needs
    accepted(
      """main: exists a. Bool -> (a -> Int) = b -> (
        |  _ = both2(ef, (x -> x)(fp))
        |  pick(b))""".stripMargin
    )
    accepted("main = total4(ps, both2(ef, (x -> x)(fp)))")
    // whichever of the two comes first
    accepted(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  n = k(hide(True)).add(k(hide(False)))
        |  _ = both2(ef, (x -> x)(fp))
        |  n)""".stripMargin
    )
    accepted(
      """main: exists a. (a -> Int) -> Int = k -> (
        |  _ = both2(ef, (x -> x)(fp))
        |  n = k(hide(True)).add(k(hide(False)))
        |  n)""".stripMargin
    )
    // x has to be instantiated after the forall under t5 is skolemized,
    // which is the second order of the two
    accepted(
      """def use7(_: List[List[a]], _: exists t5. forall t1. exists t2. (t1, t5, t2)) -> Int: 0
        |def main(v: forall a. exists b. (a, Int, b)) -> Int:
        |  use7(ps, (
        |    x = v
        |    x))""".stripMargin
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
  test(
    "a type parameter in the result of an application is never put at a bound"
  ) {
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
    // a function with a parameter of each kind: b goes to its bound, and t,
    // which is in the result, does not
    val cons2 =
      "def cons2(h: t, tl: List[t], _: List[List[b]]) -> List[t]: [h, *tl]\n"
    accepted(cons2 + "main = cons2(1, [2], ps)")
    rejected(cons2 + "main = cons2(hide(True), pkgs(False), ps)")
  }

  // Checking an argument again can't be allowed to undo what the first
  // check learned where there is nothing to try: the first argument here
  // makes `a` an Int, which is what makes the second one wrong as well.
  test("an application that fails still reports each argument that is wrong") {
    reports(
      "main = f3((1, \"x\"), \"s\")",
      List(
        "type mismatch in call to f3, argument 1 of 2",
        "type mismatch in call to f3, argument 2 of 2"
      )
    )
    // the same one level up: the lambda fails inside an application that
    // could be tried at a bound, and what its check learned, that `a` is a
    // String, is why the second argument of app2 is wrong
    reports(
      "main = app2(n -> f3((n, \"x\"), \"s\"), 1)",
      List(
        "type mismatch in call to f3, argument 1 of 2",
        "type mismatch in call to app2, argument 2 of 2"
      )
    )
    // and for a judgment that could be tried at a bound: poly against
    // `(a, a, a) -> Int` fails, and makes `a` an Int on the way
    reports(
      "main = app3(poly, True)",
      List(
        "type mismatch in call to app3, argument 1 of 2",
        "type mismatch in call to app3, argument 2 of 2"
      )
    )
  }
}
