package dev.bosatsu

import scala.concurrent.duration._
import SubtypeJudgmentHunt.{Outcome, check, timed}

/** Programs that SubtypeJudgmentHunt found, minimized. Each is checked the
  * way the hunt checks them: inference, then TypeValidator replays the
  * proofs inference recorded. The types Box, Sink, Ref and Ph come from
  * SubtypeJudgmentHunt.preamble.
  */
class SubtypeHuntRegressionTest extends munit.FunSuite {

  private def accepted(src: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Accepted => ()
      case other            => fail(s"expected the program to type check, got ${other.kind}:\n$other")
    }

  private def rejected(src: String)(using munit.Location): String =
    check(src) match {
      case Outcome.Rejected(message) => message
      case other                     => fail(s"expected a type error, got ${other.kind}:\n$other")
    }

  // Naming the hidden type of an opened package avoided only the free type
  // variables of the tree, and the substitution does not rename the binders
  // of a Generic, so the name was captured by one. With binders named a and
  // b in the source the names happen not to collide.
  test("a hidden type's name is not captured by a binder in the tree") {
    accepted(
      """def use(v: forall x. exists y. (x, y)) -> exists c, d. (c, d):
        |  v
        |""".stripMargin
    )
    accepted(
      """def use(v: forall t0. exists t1. Sink[(t0, t1)]) -> exists t4, t3. Sink[(t4, t3)]:
        |  v
        |""".stripMargin
    )
  }

  // The def's type parameter r0 was generalized to the name d, which a
  // binder in its own parameter type also has, giving exists d. d.
  test("a generalized type parameter is not captured by a binder in its type") {
    accepted(
      """def use[r0](v: exists a. (Box[forall b. exists c. b], exists d. r0)) -> (Box[Int], r0):
        |  v
        |""".stripMargin
    )
  }

  // Issue #2588. k is instantiated before the hidden a exists, so k can't
  // be a, yet both b and k are forced to equal a. The witness chosen for k
  // must not name a type opened after it.
  test("an instantiation does not name a type hidden by the package it produces") {
    rejected(
      """def use(v: forall k. exists a. (a -> k, k -> a)) -> exists b. (b -> b, b -> b):
        |  v
        |""".stripMargin
    ): Unit
    rejected(
      """def use[r](v: forall k. exists a. ((a, k) -> r, (k -> r) -> a)) -> exists b. ((b, b) -> r, (b -> r) -> b):
        |  v
        |""".stripMargin
    ): Unit
    rejected(
      """def mk(f: m -> m) -> exists a. (a, m -> a):
        |  (f, x -> (_ -> x))
        |
        |main = (mk(x -> x): exists b. (b, b -> b))
        |""".stripMargin
    ): Unit
    // the same judgment with the two hidden types kept apart holds
    accepted(
      """def use(v: forall k. exists a. (a -> k, k -> a)) -> exists b, c. (b -> c, c -> b):
        |  v
        |""".stripMargin
    )
  }

  // The same judgments with List[b] for b. Solving b to the hidden a first
  // left a solved existential meta in k's solution List[?b], and the check
  // above looked only at the solution as zonk leaves it, so it missed a.
  test("an instantiation does not name a hidden type behind a solved existential meta") {
    rejected(
      """def use(v: forall k. exists a. (a -> k, k -> a)) -> exists b. (b -> List[b], List[b] -> b):
        |  v
        |""".stripMargin
    ): Unit
    rejected(
      """def mk(f: m -> m) -> exists a. (a, m -> a):
        |  (f, x -> (_ -> x))
        |
        |main = (mk(x -> x): exists b. (b, List[b] -> b))
        |""".stripMargin
    ): Unit
    // Here a type the hidden a was unpacked from came to name a itself,
    // through k := List[a], and walking those dependencies never ended
    // (a stack overflow).
    rejected(
      """def use(v: forall k. exists a. (a, k, a)) -> exists b, c. (b, List[b], c):
        |  v
        |""".stripMargin
    ): Unit
  }

  // A let that opens a package with binders written out of the order of
  // their first use: the hidden types went to the wrong binders.
  test("a let opens its package in the binder order of its type") {
    accepted(
      """def use(v: forall a. exists b. (b, a)) -> exists c, d. (d, c):
        |  x: exists c, d. (d, c) = v
        |  x
        |""".stripMargin
    )
  }

  // The forall in (b, forall a. a) is under exists b. Moving it to the root
  // gives forall a. exists b. (b, a), which is weaker: b may then depend on
  // a. The callee's parameter was annotated at that weaker type, and the
  // same move made the return type reject a value that has it.
  test("a forall under an exists is not moved outside it") {
    accepted(
      """def use(take: (forall z. exists b. (b, forall a. a)) -> Int, v: (Bool, forall a. a)) -> Int:
        |  take(v)
        |""".stripMargin
    )
    accepted(
      """def use(v: (Bool, forall a. a)) -> forall z. exists b. (b, forall a. a):
        |  v
        |""".stripMargin
    )
  }

  // exists b. G[b] is exists b. forall a. (a -> b, b -> a), which no total
  // value has, so a function out of it can be written. Inhabitedness
  // expanded the alias and moved the forall out, read the argument as
  // inhabited and Fake's field as uninhabited, and accepted a match
  // without Fake. Evaluating it failed with no branch matched.
  test("a match is not total by reading exists-forall as forall-exists") {
    val message = rejected(
      """type G[b] = forall a. (a -> b, b -> a)
        |
        |struct Never(n: forall a. a)
        |
        |def from_g[b](g: G[b]) -> Never:
        |  (to, _) = g
        |  (_, from) = g
        |  from(to(()))
        |
        |def absurd(x: exists b. G[b]) -> Never:
        |  from_g(x)
        |
        |enum Choice:
        |  Real(n: Int)
        |  Fake(f: (exists b. G[b]) -> Never)
        |
        |def get(c: Choice) -> Int:
        |  match c:
        |    case Real(n): n
        |
        |main = get(Fake(absurd))
        |""".stripMargin
    )
    assert(message.contains("Fake"), message)
  }

  // The tests below were found once the hunt also replayed the proofs of
  // the trees each rewrite builds, through normalization. Each one fails the
  // same way on the commit this branch started from.

  // A match whose result type is a top type under a forall: the branch's
  // value is packed, and that pack was left without a proof.
  test("a match packs a branch at a top type under a forall") {
    accepted(
      """def use(v: Int) -> forall t2. exists t1. t1:
        |  match v:
        |    case y: y
        |""".stripMargin
    )
  }

  // Normalization inlined the let and kept a proof that instantiates Poly at
  // a variable no longer in scope.
  test("normalizing a let of a polymorphic value keeps its proof in scope") {
    accepted(
      """def use(v: Poly) -> exists t4. t4:
        |  x: exists t4. t4 = v
        |  x
        |""".stripMargin
    )
  }

  // After normalization a local's type named the def's type parameter by
  // another name than the one the tree around it uses.
  test("normalizing an application keeps the type parameter's name") {
    accepted(
      """def use[r1](v: forall t0. Ph[List[(r1, t0)]]) -> Box[Ph[Ph[Ref[Int]]]]:
        |  Box(v)
        |""".stripMargin
    )
    accepted(
      """def use[r0](v: forall t1. Ref[(r0, t1)]) -> Box[exists t0. Ref[(r0, Bool)]]:
        |  Box(v)
        |""".stripMargin
    )
  }

  // Normalization replayed a ForallLeft against a type with no forall.
  test("normalizing an opened let of a top type keeps a proof that matches") {
    accepted(
      """def use[r0](v: r0) -> forall t2. exists t1. t1:
        |  x: forall t2. exists t1. t1 = v
        |  x
        |""".stripMargin
    )
  }

  // An opened let whose package type has an unused binder: every reader
  // pairs names with the binders of the normalized type, which has none.
  test("an opened let ignores an unused binder of its package") {
    accepted(
      """def use(v: forall t6. exists t5, t4. t6 -> t4) -> exists t0, t1. t0:
        |  v
        |""".stripMargin
    )
  }

  // A witness nothing constrains: v at a bottom type fixes no b. The term
  // is still packed in order, rather than given the weaker type with every
  // universal at the root.
  test("an argument packs an exists-forall parameter with an unconstrained witness") {
    accepted(
      """def use(take: (exists t6. forall t5. List[(t5 -> t6, String)]) -> Int, v: forall t0, t1. t0) -> Int:
        |  take(v)
        |""".stripMargin
    )
    accepted(
      """def use(take: (forall t4. exists t3, t2. (t3 -> forall t0. t0, (forall t0. t0) -> t2)) -> Int, v: G[forall t0. t0]) -> Int:
        |  take(v)
        |""".stripMargin
    )
  }

  // Naming the hidden type of a pattern matches the scrutinee's body
  // against the annotation. A quantifier inside both is matched binder by
  // binder, and a binder one side dropped as unused does not matter.
  test("a pattern names a hidden type under a nested quantifier") {
    accepted(
      """def use(v: exists t0. Box[forall t1. t1 -> t0]) -> exists t0. Box[exists t1. t1 -> t0]:
        |  match v:
        |    case y: y
        |""".stripMargin
    )
    accepted(
      """def use(v: exists t0. (forall t1. t0) -> Int) -> exists t0. (forall t1. t0) -> exists t2. t2:
        |  match v:
        |    case y: y
        |""".stripMargin
    )
    accepted(
      """def use(v: exists t3. forall t2. Ph[t2 -> t3]) -> exists t0. Ph[Poly]:
        |  match v:
        |    case y: y
        |""".stripMargin
    )
  }

  // Checking this never ended, on the commit this branch started from too.
  // The occurs check missed the meta being solved behind a solved
  // existential meta, which zonk does not look past, and the solution made
  // a cycle that zonking then followed forever. It holds only with a
  // polytype witness (t8 := forall x. x), so a rejection is fine; what
  // matters is that the check ends.
  test("solving a meta behind an existential meta does not make a cycle") {
    val src =
      """def use(v: Poly) -> exists t8. t8 -> Sink[exists t7. Option[t8]]:
        |  v
        |""".stripMargin
    timed(60.seconds)(check(src)) match {
      case Right(Some(_)) => ()
      case Right(None)    => fail("type checking did not end within a minute")
      case Left(err)      => fail(s"type checking crashed: $err")
    }
  }

  // Calling a polymorphic function with simple arguments matches the
  // parameter types against the argument types (Type.instantiate) and
  // trusts the match. A quantifier nested on both sides was paired binder by
  // binder without checking that both were the same quantifier, so a
  // forall matched an exists. Both programs type checked, and evaluating
  // the first used a String as an Int.
  test("an exact match does not pair a forall with an exists") {
    val first = rejected(
      """def call_with_str(f: (exists a. a) -> Int, _: t) -> Int:
        |  f("hello")
        |
        |def use_int(g: forall a. a) -> Int:
        |  g
        |
        |main = call_with_str(use_int, 1).add(1)
        |""".stripMargin
    )
    assert(first.contains("main"), first)
    val second = rejected(
      """def take_list(xs: List[forall a. a], _: t) -> Int:
        |  match xs:
        |    case [h, *_]: h
        |    case []: 0
        |
        |def use(xs: List[exists a. a]) -> Int:
        |  take_list(xs, 1)
        |""".stripMargin
    )
    assert(second.contains("take_list(xs, 1)"), second)
    // the same quantifier on both sides still matches
    accepted(
      """def take_list(xs: List[exists a. a], _: t) -> Int:
        |  match xs:
        |    case [_, *_]: 1
        |    case []: 0
        |
        |def use(xs: List[exists a. a]) -> Int:
        |  take_list(xs, 1)
        |""".stripMargin
    )
  }

  // Found by generating higher-kinded variables. A variable of kind
  // +* -> * or -* -> * can be solved to Ph, whose parameter is phantom. The
  // proof inference built against the variable's kind relates the
  // arguments covariantly or contravariantly, and the checker took only a
  // phantom proof for a phantom parameter.
  test("a proof for a variable's variance holds for a phantom constructor") {
    accepted(
      """def use[r1](v: forall t3. Ph[t3]) -> forall t0. exists t1: +* -> *. t1[Ref[t1[r1]]]:
        |  v
        |""".stripMargin
    )
    accepted(
      """def use(v: exists t5: -* -> *. forall t4. Ph[t4]) -> forall t0. exists t1: -* -> *. t1[String]:
        |  v
        |""".stripMargin
    )
  }

  // t9 is solved to Fn2[Ph[(Bool, String)]], a constructor applied to one
  // argument, which puts that argument in front of t9's own. A path to a
  // forall, recorded while the head was t9, counted arguments from the
  // first one, so it selected the wrong argument afterwards.
  test("a path to a forall still selects its argument after the head is solved") {
    accepted(
      """def use(k: (exists t9: -* -> +* -> *. t9[exists t4: +* -> *. List[Feed[Ph, Int]], (exists t6. Int) -> forall t8. Int]) -> Int) -> ((forall t0: * -> *. exists t1: * -> *. (Ph[(Bool, String)], List[t0[Int]]) -> Int -> Int) -> Int):
        |  k
        |""".stripMargin
    )
  }

  // An argument checked against exists t0: * -> *, t1. forall a. ..., where
  // t0 is unused. Packing it in the order of the target needs a witness for
  // every existential, and none was picked for an unconstrained one of a
  // higher kind, so the argument got the weaker forall a. exists ... type
  // and the call had no proof. A binder the body does not use needs no
  // witness.
  test("an argument packs at an exists-forall parameter with an unused higher-kinded binder") {
    accepted(
      """def use(take: (exists t0: * -> *, t1. G[t1]) -> Int, v: forall t7, t6. (t6 -> t7, t7 -> t6)) -> Int:
        |  take(v)
        |""".stripMargin
    )
    accepted(
      """def use(take: (exists t0, t1: * -> *. forall t2: -* -> *. Feed[t2, t0]) -> Int, v: forall t2: -* -> *. Feed[t2, Int]) -> Int:
        |  take(v)
        |""".stripMargin
    )
    // t2 is used but nothing constrains it: forall t0. t0 is below
    // forall t0. t2[t0, t0] for any t2. Its witness is a constructor of its
    // kind, as Unit is for one of kind `*`.
    accepted(
      """def use[r0: +* -> *](take: (exists t2: +* -> +* -> *, t1: +* -> *. t1[forall t0. t2[t0, t0]]) -> Int, v: r0[forall t0. t0]) -> Int:
        |  take(v)
        |""".stripMargin
    )
    // and a value of the weaker type still can't be passed
    rejected(
      """def use(take: (exists t0: * -> *, t1. G[t1]) -> Int, v: forall a. exists b. (a -> b, b -> a)) -> Int:
        |  take(v)
        |""".stripMargin
    ): Unit
  }

  // Holds with the witness b := exists a. a, a polytype. Inference only
  // guesses monotypes for b, so it rejects this.
  test("a covariant existential packs at a polytype witness".ignore) {
    accepted(
      """def use(v: Option[exists a. a]) -> exists b. Option[b]:
        |  v
        |""".stripMargin
    )
  }
}
