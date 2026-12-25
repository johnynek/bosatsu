package dev.bosatsu

import SubtypeJudgmentHunt.{Outcome, check}

/** Programs that SubtypeJudgmentHunt found, minimized. Each is checked the way
  * the hunt checks them: inference, then TypeValidator replays the proofs
  * inference recorded. The types Box, Sink, Ref and Ph come from
  * SubtypeJudgmentHunt.preamble. One that needs a time limit, which only the
  * JVM can enforce, is in SubtypeJudgmentHuntTest.
  */
class SubtypeHuntRegressionTest extends munit.FunSuite {

  private def accepted(src: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Accepted => ()
      case other            =>
        fail(s"expected the program to type check, got ${other.kind}:\n$other")
    }

  private def rejected(src: String)(using munit.Location): String =
    check(src) match {
      case Outcome.Rejected(message) => message
      case other => fail(s"expected a type error, got ${other.kind}:\n$other")
    }

  // After v -> Box(v) reduces to Box, the proof has to compare the
  // parameter types forall a. r -> a and r -> forall t. t directly.
  test("eta reduction preserves a parameter's quantifier equivalence") {
    accepted(
      """def use[r](v: forall a. exists h. r -> a) -> Box[r -> forall t. t]:
        |  Box(v)
        |""".stripMargin
    )
  }

  // Choosing bottom for x leaves f and g hidden. The checked term
  // quantifies g before f, in order of use, but the proof opens f first.
  test("packing at a bound respects the order of the remaining existentials") {
    accepted(
      """def use(v: forall t. exists a, b. a -> b -> t) -> exists x, f: -* -> +* -> *, g: -* -> +* -> *. g[x, f[x, Int]]:
        |  v
        |""".stripMargin
    )
  }

  test(
    "an unused existential in an alternating parameter annotation is vacuous"
  ) {
    accepted(
      "def use[f: * -> *](_: exists a. forall b. exists c. forall d. exists e. f[(a, b, c, d)]) -> Int: 0\n"
    )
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
  test(
    "an instantiation does not name a type hidden by the package it produces"
  ) {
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
  test(
    "an instantiation does not name a hidden type behind a solved existential meta"
  ) {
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

  // The hidden types of y1 and y2 were each unpacked from a type that names
  // the hidden type of p, so checking a solution that names both reaches
  // that one twice, and looks at it once.
  test("a hidden type two packages were unpacked from is checked once") {
    accepted(
      """def wrap(x: t) -> exists b. (b, b -> t):
        |  (x, y -> y)
        |
        |def use(p: exists a. (a, a -> Int)) -> Int:
        |  match p:
        |    case (x0, f0):
        |      match wrap(x0):
        |        case (y1, g1):
        |          match wrap(x0):
        |            case (y2, g2):
        |              (z1, z2) = (w -> w)((y1, y2))
        |              f0(g1(z1)).add(f0(g2(z2)))
        |""".stripMargin
    )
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
  test(
    "an argument packs an exists-forall parameter with an unconstrained witness"
  ) {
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
  test(
    "a path to a forall still selects its argument after the head is solved"
  ) {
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
  test(
    "an argument packs at an exists-forall parameter with an unused higher-kinded binder"
  ) {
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
    // forall t0. t2[t0, t0] for any t2. Its witness stays abstract, a
    // variable bound by an exists around the pack.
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

  // Holds with the witness b := exists a. a, a polytype. Solving for b
  // with a meta finds only monotypes, and the bound is tried after that
  // fails over the hidden type (issue 2586).
  test("a covariant existential packs at a polytype witness") {
    accepted(
      """def use(v: Option[exists a. a]) -> exists b. Option[b]:
        |  v
        |""".stripMargin
    )
  }

  // Issue #2590. Opening `exists a. forall b. exists c. T` gives two lets,
  // one for each exists, and only the inner one mentions the forall's
  // variable. ExistentialLets closed both of them inside the forall's
  // Generic, which put the hidden a under it, so the lets stayed as
  // inference built them, and their proofs did not replay. Instantiating
  // an unused forall in front of the package is one way to get there, and
  // calling a function that returns one is another.
  test(
    "a package of exists-forall-exists opens with a let outside the forall"
  ) {
    val r = "exists t5. forall t1. exists t2. (t1, t5) -> t2"
    accepted(
      s"""def use(f: Int -> $r) -> $r:
         |  f(1)
         |""".stripMargin
    )
    accepted(
      s"""def use(v: forall t6. $r) -> $r:
         |  v
         |""".stripMargin
    )
    accepted(
      s"""def use(v: $r) -> forall t6. $r:
         |  v
         |""".stripMargin
    )
    accepted(
      """def use(v: forall t0. exists t1: -* -> *. Feed[Feed[t1], Box[t1[t0]]]) -> forall t12, t11. exists t10. forall t9. exists t8: -* -> *. Feed[Feed[t8], Box[t8[exists t4, t5. t10]]]:
        |  x: forall t12, t11. exists t10. forall t9. exists t8: -* -> *. Feed[Feed[t8], Box[t8[exists t4, t5. t10]]] = v
        |  x
        |""".stripMargin
    )
  }

  // Issue #2590. A let names the hidden types of a package in the order of
  // its normal form, which drops the unused forall t8 and so merges
  // `exists t9. forall t8. exists t7.` into one block. Inference opened t9
  // alone, so the let had one hidden type where its readers looked for two.
  test("a package opens the leading block of its normal form") {
    accepted(
      """def use[r0](v: forall t0. exists t1. Option[(t0, t0) -> t1]) -> exists t9, t7. Option[(r0, t9) -> t7]:
        |  x: forall t10. exists t9. forall t8. exists t7. forall t6. Option[(r0, t9) -> t7] = v
        |  x
        |""".stripMargin
    )
  }

  // Issue #2590. The two sides of opening a package without its unused
  // binders. Where the opening becomes a proof, ExistsLeft is checked
  // against the type as written, so the proof first says the type is
  // respelled (Rebase): here the unused t0 is dropped from the block. And a
  // match opens its scrutinee as written, since its patterns are matched
  // against that type, here `exists t0` alone.
  test("a package opened without its unused binders says it was respelled") {
    accepted(
      """def use(v: exists t0, t1. Box[exists t2: -* -> *. t1]) -> Box[exists t8. t8]:
        |  v
        |""".stripMargin
    )
    accepted(
      """def use(v: exists t0. forall t1. exists t2. List[t2]) -> forall t10: -* -> *. exists t9. forall t8. t9:
        |  match v:
        |    case y: y
        |""".stripMargin
    )
  }

  // Issue #2590. Each was rejected as written and accepted with its aliases
  // expanded. `forall t0. HideT[t0]` is a forall over an existential once
  // HideT is expanded, and its instance has to be opened before the target
  // is packed; `exists t0. Poly` and `forall t6. exists t5. t6 -> t6` are
  // one type once Poly is expanded and the unused binders are dropped.
  test("an alias at the head of a quantifier's body is part of its prefix") {
    accepted(
      """type HideT[x] = exists a. (a, a -> x)
        |def use(v: List[forall t0. HideT[t0]]) -> exists t5. List[exists t4. (t4, t4 -> t5)]:
        |  v
        |""".stripMargin
    )
    accepted(
      """def use(v: List[forall t0. Hide]) -> exists t5. List[exists t4. (t4, t4 -> t5)]:
        |  v
        |""".stripMargin
    )
    accepted(
      """def use(v: Option[forall t6. exists t5. t6 -> t6]) -> Option[exists t0. Poly]:
        |  v
        |""".stripMargin
    )
    // the same with an alias that has no quantifier, under the forall
    accepted(
      """type Endo[x] = x -> x
        |def use(v: Option[forall t6. exists t5. t6 -> t6]) -> Option[exists t0. forall a. Endo[a]]:
        |  v
        |""".stripMargin
    )
  }

  // Issue #2590. checkSigma makes metas for the leading exists block and
  // skolemizes the foralls under it, and leaves a later exists where it
  // is. The unused u0 split `exists t7. forall t0. ...` from t8, so t7 was
  // left and v was instantiated before t0 was skolemized. The hunt found
  // this by adding unused binders to a judgment it accepted.
  test("an unused binder does not split an exists block of the expected type") {
    accepted(
      """def use(v: forall t0. exists t1. (t0, Bool)) -> exists t8. forall u0. exists t7. forall t0. (t0, t7):
        |  v
        |""".stripMargin
    )
    accepted(
      """def use(v: forall u0, t0. exists t1: * -> *. ((t0, Bool)) -> (t0, t0) -> Bool) -> forall u1. exists t8: -* -> +* -> *. forall u0. exists t7, t3. forall t0. exists t1: * -> *. t8[(t0, t7), (t0, t0) -> t3]:
        |  v
        |""".stripMargin
    )
  }

  // Issue #2590. The witness t5 := t0[exists t1. t0[t1]] is a polytype,
  // which only SubtypeProof.exact chooses. The matcher solves only a binder
  // that occurs, so exact found no witness for the unused u and gave up:
  // the judgment held without u and was rejected with it. It now matches
  // the binders that occur, so the kind of the others doesn't matter, and
  // a kind can have no closed type to give one.
  test("the exact matcher needs no witness for an unused binder") {
    val right = "forall t0: -* -> *. t0[exists t1. t0[t1]]"
    List("", "u, ", "u: * -> *, ", "u: -* -> -* -> -* -> *, ").foreach { unused =>
      accepted(
        s"""def use(v: forall ${unused}t5. t5) -> $right:
           |  v
           |""".stripMargin
      )
    }
  }

  // Issue #2591. A let's body is checked against an existential as it is,
  // and a let-bound name of type `forall t1. exists t2. (t1, h, t2)` was
  // instantiated before the forall under the target's exists t5 was
  // skolemized, so t1 couldn't be that skolem. Returning v directly
  // skolemizes the target first, which is why only lets failed.
  test(
    "a forall under the target's leading exists is skolemized before a let-bound name is instantiated"
  ) {
    val r = "exists t5. forall t1. exists t2. (t1, t5, t2)"
    val fn = "exists t5. forall t1. exists t2. (t1, t5) -> t2"
    accepted(
      s"""def use(v: $r) -> $r:
         |  x = v
         |  x
         |""".stripMargin
    )
    accepted(
      s"""def use(v: $r) -> $r:
         |  x: $r = v
         |  x
         |""".stripMargin
    )
    accepted(
      s"""def use(v: forall t1. (t1, Int) -> Int) -> $fn:
         |  x: $fn = v
         |  x
         |""".stripMargin
    )
    accepted(
      s"""def use[h](v: forall a. exists b. (a, h, b)) -> $r:
         |  x = v
         |  x
         |""".stripMargin
    )
    accepted(
      s"""def use(v: $r, c: Bool) -> $r:
         |  x = v
         |  if c: x
         |  else: x
         |""".stripMargin
    )
    // The same judgment inside a type argument, where the target's forall is
    // behind the alias G[b] = forall a. (a -> b, b -> a): Sink is
    // contravariant, so this needs forall t6, t4. exists t3. (...) to be
    // a subtype of exists t0. G[t0].
    accepted(
      """def use(v: Sink[exists t0. G[t0]]) -> Sink[forall t6, t4. exists t3. (t4 -> t6, t6 -> t4)]:
        |  v
        |""".stripMargin
    )
    // The order tried first still comes first: c := b needs b opened before
    // c is packed, and d is not what a is instantiated to.
    accepted(
      """def use(v: forall a. exists b. (b, forall e. e -> e, List[a])) -> exists c. forall d. (c, d -> d, List[Int]):
        |  x = v
        |  x
        |""".stripMargin
    )
    // and this does not hold, in either order: each a can hide its own b
    rejected(
      """def use(v: forall a. exists b. (b, a -> a)) -> exists c. forall d. (c, d -> d):
        |  x = v
        |  x
        |""".stripMargin
    ): Unit
    // A nest that fails at its bottom: inside the retry of the outer check,
    // each inner check tries only the first order.
    rejected(
      """def use(v: forall a4. exists b4. Box[(forall a3. exists b3. Box[(forall a2. exists b2. Box[(forall a1. exists b1. Box[(Int, b1, a1 -> a1)], b2, a2 -> a2)], b3, a3 -> a3)], b4, a4 -> a4)]) -> exists c4. forall d4. Box[(exists c3. forall d3. Box[(exists c2. forall d2. Box[(exists c1. forall d1. Box[(String, c1, d1 -> d1)], c2, d2 -> d2)], c3, d3 -> d3)], c4, d4 -> d4)]:
        |  x = v
        |  x
        |""".stripMargin
    ): Unit
  }

  // Found by the hunt over pairs of known relation (KnownPairHuntTest). The
  // parameter type has a binder nothing uses, of a kind no type in scope
  // has, and the callee is used at a parameter type with its forall written
  // elsewhere. Proving that packed the existential with a witness for every
  // binder, and there was no type to name for the unused one, so the
  // annotation on the callee had no proof. Now the proof goes through the
  // existential without the binder, which is the same type.
  test("an unused binder of a packed existential needs no witness") {
    accepted(
      """def use(take: (exists t3: -* -> 👻* -> *. List[forall t1. (String, t1) -> Int]) -> Int, v: List[forall t1. (String, t1) -> Int]) -> Int:
        |  take(v)
        |""".stripMargin
    )
    // with a second unused binder, and an unused forall under them
    accepted(
      """def use(take: (exists t2, t3: -* -> 👻* -> *. List[forall t0, t1. (String, t1) -> Int]) -> Int, v: List[forall t0, t1. (String, t1) -> Int]) -> Int:
        |  take(v)
        |""".stripMargin
    )
    // the binder is unused because the exists was written around the whole
    // type, and the forall that needs moving is under another constructor
    accepted(
      """struct K2[p0: +*](n: Int)
        |struct K3[p0: *, p1: +*](n: Int)
        |struct K6(n: Int)
        |def use(take: (exists t29: +* -> -* -> 👻* -> *. K3[forall t27. K2[Bool], forall t28, t30: * -> *. t30[K6]]) -> Int, v: K3[forall t27. K2[Bool], exists t29: +* -> -* -> 👻* -> *. forall t28, t30: * -> *. t30[K6]]) -> Int:
        |  take(v)
        |""".stripMargin
    )
    // the type under the unused binder is an alias of a quantified type
    accepted(
      """def use(take: (exists t3: -* -> 👻* -> *. List[Poly]) -> Int, v: forall a. List[a -> a]) -> Int:
        |  take(v)
        |""".stripMargin
    )
    // The exact matcher can give t1 a witness of the wrong kind from under
    // the phantom argument. The ordinary rules can still prove the judgment.
    List("", "exists t6. ").foreach { unused =>
      accepted(
        s"""def use(k: (forall t0. exists t1: -* -> *. Ph[t1[Ph[t0]]]) -> Int) -> ((forall t7. ${unused}Ph[G[t7]]) -> Int):
           |  k
           |""".stripMargin
      )
    }
    // a binder that is used still needs its witness, and a wrong one fails
    rejected(
      """def use(take: (exists t3: * -> *. List[forall t1. t3[t1] -> Int]) -> Int, v: List[forall t1. (String, t1) -> Int]) -> Int:
        |  take(v)
        |""".stripMargin
    ): Unit
  }

  // Issue #2597. The witness for `c` is the hidden type of `h`, which the
  // let for a name of a package type opens. That let has to be around the
  // pack, and so outside the `forall a` under it. An operand in front of the
  // name, here `[]` at `List[a]`, was stored in a let of its own so it would
  // still run first, and that let has to stay under `forall a`, which kept
  // the opening under it too. Opening a package a name already holds runs
  // nothing, so the operand is left where it is.
  test(
    "a name of a package type opens outside the forall under the pack of its hidden type"
  ) {
    accepted(
      """def use(h: exists a. a) -> exists c. forall a. (List[a], c):
        |  ([], h)
        |""".stripMargin
    )
    accepted(
      """def use(h: exists a. a) -> exists c. forall a. Box[(List[a], c)]:
        |  Box(([], h))
        |""".stripMargin
    )
    // the operand in front is a call, at an instance of its forall
    accepted(
      """def use(h: exists a. a, g: Int -> forall a. List[a]) -> exists c. forall a. (List[a], c):
        |  (g(1), h)
        |""".stripMargin
    )
    // and a call at the forall's variable, which a let outside it could not hold
    accepted(
      """def use(h: exists a. a, g: forall a. List[a] -> List[a]) -> exists c. forall a. (List[a], c):
        |  (g([]), h)
        |""".stripMargin
    )
    // the package is a top level value
    accepted(
      """top: exists a. a = 1
        |use: exists c. forall a. (List[a], c) = ([], top)
        |""".stripMargin
    )
    // these each give `c` two types
    rejected(
      """def use(h: exists a. a, k: exists a. (a -> Int)) -> exists c. forall a. Box[(List[a], (c, c -> Int))]:
        |  Box(([], (h, k)))
        |""".stripMargin
    ): Unit
    rejected(
      """def use(h: exists a. a) -> exists c. forall a. Box[(List[a], (c, c -> Int))]:
        |  Box(([], (h, (y: Int) -> y.add(1))))
        |""".stripMargin
    ): Unit
  }

  // Issue #2597. The witness for `c` is the hidden type of `h`, which the
  // match opens inside the term that is packed. The tree had two variables
  // for that one type, and an annotation from one to the other that no
  // proof supports. For `h: Hide` the pattern opened the alias once in each
  // branch, so the witness was a hidden type of the branch, and the match
  // made a new variable for it. For `h: exists a. (a, a -> Int)` the match
  // opened it, then bound the hidden type at the match, under the pack that
  // names it. Now the match opens an alias as it opens the existential, and
  // a hidden type that is in the match's own type is bound where the term
  // around the match is generalized.
  test("a match inside a pack names the hidden type of its scrutinee once") {
    accepted(
      """def use(h: Hide) -> exists c. Box[(Int -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case (x, f): (_ -> x, f))
        |""".stripMargin
    )
    accepted(
      """def use(h: exists a. (a, a -> Int)) -> exists c. Box[(Int -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case (x, f): (_ -> x, f))
        |""".stripMargin
    )
    // with a forall under the exists, so the pack is inside the forall's Generic
    accepted(
      """def use(h: Hide) -> exists c. forall a. Box[(a -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case (x, f): (_ -> x, f))
        |""".stripMargin
    )
    // a function in place of the constructor
    accepted(
      """def idb[a](x: a) -> a: x
        |def use(h: Hide) -> exists c. (Int -> c, c -> Int):
        |  idb(
        |    match h:
        |      case (x, f): (_ -> x, f))
        |""".stripMargin
    )
    // two branches name the one hidden type
    accepted(
      """def use(h: Hide) -> exists c. Box[(Int -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case (x, f) if f(x) matches 0: (_ -> x, f)
        |      case (x, f): (_ -> x, f))
        |""".stripMargin
    )
    // these each give `c` two types
    rejected(
      """def use(h: exists a. a) -> exists c. Box[(Int -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case x: (_ -> x, (y: Int) -> y.add(1)))
        |""".stripMargin
    ): Unit
    rejected(
      """def use(h: exists a. a, k: exists a. (a -> Int)) -> exists c. Box[(Int -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case x:
        |        match k:
        |          case f: (_ -> x, f))
        |""".stripMargin
    ): Unit
    rejected(
      """def use(h: Hide, k: Hide) -> exists c. Box[(Int -> c, c -> Int)]:
        |  Box(
        |    match h:
        |      case (x, _):
        |        match k:
        |          case (_, f): (_ -> x, f))
        |""".stripMargin
    ): Unit
  }

  // Issue #2597. A pattern that takes apart a scrutinee whose type is an
  // alias of an existential opened the alias itself, once in each branch, so
  // two branches had two hidden types for the one value: the first program
  // was a type error, and the others type checked into trees that did not
  // validate. The match now opens the alias once, as it opens an existential
  // that is written out. A pattern that only names the whole value does not
  // open it, and the name keeps the type as written.
  test(
    "the branches of a match on an alias of an existential share its hidden type"
  ) {
    accepted(
      """def use(h: Hide, b: Bool) -> Int:
        |  p = match h:
        |    case (x, f) if b: (x, f)
        |    case (x, f): (x, f)
        |  (y, g) = p
        |  g(y)
        |""".stripMargin
    )
    // a guard uses the hidden type, and the branch returns the scrutinee
    accepted(
      """def use(h: Hide) -> Hide:
        |  match h:
        |    case (x, f) if f(x) matches 0: h
        |    case whole: whole
        |""".stripMargin
    )
    // a name for the whole value is still at the alias, beside a branch that opens it
    accepted(
      """def take(h: Hide) -> Int:
        |  _ = h
        |  0
        |def use(h: Hide) -> Int:
        |  match h:
        |    case (x, f) if f(x) matches 0: 1
        |    case whole: take(whole)
        |""".stripMargin
    )
    // the hidden type is in the type of the match, which is an argument
    accepted(
      """def ignore[a](x: a) -> Int:
        |  _ = x
        |  0
        |def use(h: exists a. (a, a -> Int)) -> Int:
        |  ignore(
        |    match h:
        |      case (x, _): x)
        |""".stripMargin
    )
    // the hidden type of a package opened in a function body does not leave it
    rejected(
      """def use(h: Hide) -> exists c. Int -> Box[(c, c -> Int)]:
        |  _ -> Box(
        |    match h:
        |      case (x, f): (x, f))
        |""".stripMargin
    ): Unit
    // nor can it stand for a type under a forall it may depend on
    rejected(
      """def use(h: forall r. exists b. (b, b -> r, r -> b)) -> exists c. forall a. Box[(c, c -> a)]:
        |  Box(
        |    match h:
        |      case (x, f, _): (x, f))
        |""".stripMargin
    ): Unit
  }

  // The hunt's PackedBranches programs found these. Checking against
  // `exists c. forall a. exists d. T` makes the meta for `d` after the
  // skolem for `a`, and the witness a branch has for `d` can be a type
  // hidden by a value that exists only for that `a`. Every merged
  // variable was packed outside the forall, where that witness is not in
  // scope, so the tree did not validate. The package now has the
  // quantifiers in the order of the type: `d` is packed inside the forall.
  test(
    "a branch inside a pack packs a variable under a forall inside that forall"
  ) {
    // found by the hunt, reduced
    accepted(
      """def use(b: Bool, v: forall t0. exists t1. (Int, t1, t0 -> Int), k: exists t2. forall t0. exists t1. (t2, t1, t0 -> Int)) -> exists t2. forall t0. exists t1. Box[(t2, t1, t0 -> Int)]:
        |  Box(
        |    match b:
        |      case True: v
        |      case False: k)
        |""".stripMargin
    )
    // the inner witness is opened in the branch from a value made for the forall's variable
    accepted(
      """def use(b: Bool, h: forall a. exists d. (d, a -> d)) -> exists c. forall a. exists d. Box[(c, d, a -> d)]:
        |  Box(
        |    match b:
        |      case True:
        |        (d, f) = h
        |        (1, d, f)
        |      case False: ("a", 2, _ -> 3))
        |""".stripMargin
    )
    // the inner witness of one branch is the forall's own variable, which
    // is in scope inside the forall
    accepted(
      """def use(b: Bool, h: exists a. a) -> exists c. forall a. exists d. Box[(c, a -> d)]:
        |  Box(
        |    match b:
        |      case True: (1, x -> x)
        |      case False: (h, _ -> 2))
        |""".stripMargin
    )
    // a branch that leaves the inner variable open
    accepted(
      """def use(b: Bool, h: exists a. a) -> exists c. forall a. exists d. Box[(c, d, a -> a)]:
        |  Box(
        |    match b:
        |      case True: (1, [], x -> x)
        |      case False: (h, [h], x -> x))
        |""".stripMargin
    )
    // three packs with a forall between each two
    accepted(
      """def use(b: Bool, h: exists a. a) -> exists c. forall a. exists d. forall e. exists f. Box[(c, d, f, a -> e -> a)]:
        |  Box(
        |    match b:
        |      case True: (1, "x", h, x -> _ -> x)
        |      case False: (h, 2, 3, x -> _ -> x))
        |""".stripMargin
    )
    // and the match's own type is an existential
    accepted(
      """def use(b: Bool, h: exists a. a) -> exists c. forall a. exists d. Box[exists g. (c, d, g, a -> a)]:
        |  Box(
        |    match b:
        |      case True: (1, "x", h, x -> x)
        |      case False: (h, 2, 3, x -> x))
        |""".stripMargin
    )
    // a witness chosen for each `a` can't be the one chosen before `a`
    rejected(
      """def use(b: Bool, v: forall t0. exists t1. (t1, t0 -> t1)) -> exists t2. forall t0. Box[(t2, t0 -> t2)]:
        |  Box(
        |    match b:
        |      case True: v
        |      case False: v)
        |""".stripMargin
    ): Unit
  }

  // If a branch's pack can't be built, inference fails with
  // Infer.Error.BranchNotAtCheckedType, whose message says to name the
  // match at a type that hides the type itself. Checked against
  // `exists c. T`, each branch packs on its own and nothing is merged, so
  // this is a way around that error. No program is known to need it.
  test("a match named at an exists type packs each branch on its own") {
    accepted(
      """def use(b: Bool) -> exists c. Box[(c, c -> Int)]:
        |  p: exists c. (c, c -> Int) = match b:
        |    case True: (1, (x: Int) -> x)
        |    case False: ("a", (_: String) -> 2)
        |  Box(p)
        |""".stripMargin
    )
    accepted(
      """def use(b: Bool, h: exists a. a) -> exists c. Box[(c, Int)]:
        |  p: exists c. (c, Int) = match b:
        |    case True: (h, 1)
        |    case False: (2, 2)
        |  Box(p)
        |""".stripMargin
    )
  }

  // Follow-up to issue #2597. A match inside a pack is checked against a
  // type with the pack's variable in it, and each branch gives that variable
  // a witness. Where the branches disagree, or a witness is a hidden type
  // that exists only in its branch, the variable becomes a new hidden type
  // that stands for whichever branch ran. The tree gave every branch that
  // one type, which none of them has: these type checked into trees that
  // did not validate. Each branch now packs its own witness, the match is
  // the package, and it is opened where it stands.
  test("the branches of a match inside a pack each pack their own witness") {
    // the branches disagree
    accepted(
      """def use(b: Bool) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (_: String) -> 2))
        |""".stripMargin
    )
    // each witness is a hidden type opened in its branch
    accepted(
      """def use(b: Bool, h: exists a. a, k: exists a. a) -> exists c. Box[c]:
        |  Box(
        |    match b:
        |      case True: h
        |      case False: k)
        |""".stripMargin
    )
    // one of them is
    accepted(
      """def use(b: Bool, h: exists a. a) -> exists c. Box[(c, Int)]:
        |  Box(
        |    match b:
        |      case True: (h, 1)
        |      case False: (2, 2))
        |""".stripMargin
    )
    // the witness is the scrutinee's hidden type in one branch only
    accepted(
      """def use(b: Bool, h: Hide) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match h:
        |      case (x, f) if b: (x, f)
        |      case _: (1, (x: Int) -> x))
        |""".stripMargin
    )
    // the package is used
    accepted(
      """def use(b: Bool, h: Hide, k: Hide) -> Int:
        |  p: exists c. Box[(c, c -> Int)] = Box(
        |    match b:
        |      case True: h
        |      case False: k)
        |  Box((x, f)) = p
        |  f(x)
        |""".stripMargin
    )
    // two packs, each with a match of its own
    accepted(
      """def pick(b: Bool) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (_: String) -> 2))
        |
        |def use(b: Bool) -> Int:
        |  Box((x, f)) = pick(b)
        |  y = (Box(
        |    match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (_: String) -> 2)): exists c. Box[(c, c -> Int)])
        |  Box((x1, f1)) = y
        |  f(x).add(f1(x1))
        |""".stripMargin
    )
    // a match in a branch of the match
    accepted(
      """def use(b: Bool, c: Bool) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match b:
        |      case True:
        |        y = 1
        |        match c:
        |          case True: (y, (x: Int) -> x)
        |          case False: ("a", (_: String) -> 2)
        |      case False: ("a", (_: String) -> 2))
        |""".stripMargin
    )
    // the pack is two constructors out
    accepted(
      """def use(b: Bool) -> exists c. Box[Box[(c, c -> Int)]]:
        |  Box(Box(
        |    match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (_: String) -> 2)))
        |""".stripMargin
    )
    // the branches agree on one of two variables
    accepted(
      """def use(b: Bool) -> exists c, d. Box[(c, d)]:
        |  Box(
        |    match b:
        |      case True: (1, 1)
        |      case False: ("a", 1))
        |""".stripMargin
    )
    // under a forall that is outside the pack
    accepted(
      """def use[a](b: Bool, x: a) -> exists c. Box[(c, a)]:
        |  Box(
        |    match b:
        |      case True: (1, x)
        |      case False: ("a", x))
        |""".stripMargin
    )
    accepted(
      """def use(b: Bool) -> forall a. a -> (exists c. Box[(c, a)]):
        |  x -> Box(
        |    match b:
        |      case True: (1, x)
        |      case False: ("a", x))
        |""".stripMargin
    )
    // an if is a match
    accepted(
      """def use(b: Bool) -> exists c. Box[(c, c -> Int)]:
        |  Box(if b: (1, (x: Int) -> x)
        |  else: ("a", (_: String) -> 2))
        |""".stripMargin
    )
  }

  // The witness can be the hidden type of a constructor's own type
  // parameter, which a pattern binds in its branch.
  test("a branch inside a pack packs the hidden type its pattern binds") {
    accepted(
      """enum Foo: Bar[b](x: b, f: b -> Int), Baz
        |def use(foo: Foo) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match foo:
        |      case Bar(x, f): (x, f)
        |      case Baz: (1, (x: Int) -> x))
        |""".stripMargin
    )
    accepted(
      """enum Foo: Bar[b](x: b, f: b -> Int)
        |def use(foo: Foo) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match foo:
        |      case Bar(x, f): (x, f))
        |""".stripMargin
    )
    // the inner match is a package inside a branch of the outer one
    accepted(
      """enum Foo: Bar[b](x: b, f: b -> Int), Baz
        |def use(foo: Foo, g: Foo) -> exists c. Box[(c, c -> Int)]:
        |  Box(
        |    match foo:
        |      case Bar(x, f):
        |        match g:
        |          case Bar(x1, f1): (x1, f1)
        |          case Baz: (x, f)
        |      case Baz: (1, (x: Int) -> x))
        |""".stripMargin
    )
  }

  // A branch that puts no constraint on the variable has the type for any
  // witness, so it packs a variable of its own.
  test(
    "a branch inside a pack that leaves the witness open packs a new variable"
  ) {
    accepted(
      """def use(b: Option[Bool]) -> exists c. Box[List[c]]:
        |  Box(
        |    match b:
        |      case Some(True): [1]
        |      case Some(False): ["a"]
        |      case None: [])
        |""".stripMargin
    )
    // the type of a match is the type of its first branch
    accepted(
      """def use(b: Option[Bool]) -> exists c. Box[List[c]]:
        |  Box(
        |    match b:
        |      case None: []
        |      case Some(True): [1]
        |      case Some(False): ["a"])
        |""".stripMargin
    )
    accepted(
      """def use(b: Option[Bool]) -> exists c. Box[Option[(c, c -> Int)]]:
        |  Box(
        |    match b:
        |      case None: None
        |      case Some(True): Some((1, (x: Int) -> x))
        |      case Some(False): Some(("a", (_: String) -> 2)))
        |""".stripMargin
    )
  }

  // Packing the branches changes the tree and not what type checks: the
  // new hidden type is still that of one run of the match.
  test(
    "a match inside a pack is still rejected where its hidden type would escape"
  ) {
    // each call runs the match again
    rejected(
      """def use(b: Bool) -> exists c. Bool -> Box[c]:
        |  y -> Box(
        |    match y:
        |      case True: 1
        |      case False: "a")
        |""".stripMargin
    ): Unit
    // Here each call runs the match again too, and its hidden type can't
    // be the one `c` of every call. But `c` only occurs covariantly, so
    // `exists x. x` is a type for it that every run packs into, and the
    // term is checked again with `c` there (issue 2586,
    // Infer.Impl.checkAtBounds).
    accepted(
      """def use(b: Bool) -> exists c. forall a. a -> Box[(c, a)]:
        |  x -> Box(
        |    match b:
        |      case True: (1, x)
        |      case False: ("a", x))
        |""".stripMargin
    )
    // the argument would be an Int in one branch and a String in the other
    rejected(
      """def use(b: Bool) -> exists c. c -> Int:
        |  x -> match b:
        |    case True: x.add(1)
        |    case False: (match x:
        |      case "a": 1
        |      case _: 2)
        |""".stripMargin
    ): Unit
    // two matches can't share the hidden type of one of them
    rejected(
      """def use(b: Bool) -> exists c. (Box[c], Box[c -> Int]):
        |  (Box(
        |    match b:
        |      case True: 1
        |      case False: "a"), Box((x: Int) -> x))
        |""".stripMargin
    ): Unit
    rejected(
      """def use(b: Bool) -> exists c. List[(c, c -> Int)]:
        |  [
        |    (match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (_: String) -> 2)),
        |    (match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (_: String) -> 2))]
        |""".stripMargin
    ): Unit
  }

  // With a forall under the pack, the type the match is checked against has
  // that forall's variable in it. The let that opens the match is outside
  // the pack, and so outside the forall, so each branch generalizes the
  // variable before it packs, and the opened package is instantiated at it.
  test("a branch inside a pack generalizes a forall that is under the pack") {
    accepted(
      """def use(b: Bool) -> exists c. Box[forall a. a -> (c, a)]:
        |  Box(
        |    match b:
        |      case True: x -> (1, x)
        |      case False: x -> ("a", x))
        |""".stripMargin
    )
    accepted(
      """def use(b: Bool) -> exists c. Box[(c, forall a. a -> a)]:
        |  Box(
        |    match b:
        |      case True: (1, x -> x)
        |      case False: ("a", x -> x))
        |""".stripMargin
    )
    accepted(
      """def use(b: Bool) -> exists c. forall a. Box[(c, a -> a)]:
        |  Box(
        |    match b:
        |      case True: (1, x -> x)
        |      case False: ("a", x -> x))
        |""".stripMargin
    )
    // the forall is behind an alias
    accepted(
      """def use(b: Bool) -> exists c. Box[(c, Poly)]:
        |  Box(
        |    match b:
        |      case True: (1, x -> x)
        |      case False: ("a", x -> x))
        |""".stripMargin
    )
    // a branch with no witness, and a match in a branch
    accepted(
      """def use(b: Option[Bool]) -> exists c. Box[(List[c], forall a. a -> a)]:
        |  Box(
        |    match b:
        |      case None: ([], x -> x)
        |      case Some(True): ([1], x -> x)
        |      case Some(False): (["a"], x -> x))
        |""".stripMargin
    )
    accepted(
      """def use(b: Bool, c: Bool) -> exists c. Box[(c, forall a. a -> a)]:
        |  Box(
        |    match b:
        |      case True:
        |        match c:
        |          case True: (1, x -> x)
        |          case False: ("b", x -> x)
        |      case False: ("a", x -> x))
        |""".stripMargin
    )
    // an exists under the forall stays there
    accepted(
      """def use(b: Bool) -> exists c. Box[forall a. exists d. (c, d, a -> a)]:
        |  Box(
        |    match b:
        |      case True: (1, 1, x -> x)
        |      case False: ("a", "b", x -> x))
        |""".stripMargin
    )
    // the types written out
    accepted(
      """def use(b: Bool) -> exists c. Box[forall a. a -> (c, a)]:
        |  Box((match b:
        |      case True: x -> (1, x)
        |      case False: x -> ("a", x)): exists n. forall a. a -> (n, a))
        |""".stripMargin
    )
    // A witness is chosen once for every instance of the forall, so it
    // can't be its variable.
    rejected(
      """def use(b: Bool) -> exists c. Box[forall a. a -> (c, a)]:
        |  Box(
        |    match b:
        |      case True: x -> (x, x)
        |      case False: x -> ("a", x))
        |""".stripMargin
    ): Unit
    // A branch that can see a value of the variable's type can't be
    // generalized over it. The match is then in the body of the function
    // that binds that value, which its hidden type can't leave. So `c`
    // can't be that hidden type, but it only occurs covariantly, and the
    // term is checked again with `c := exists x. x`, which every run of
    // the match packs into (issue 2586, Infer.Impl.checkAtBounds).
    accepted(
      """def use(b: Bool) -> exists c. Box[forall a. a -> (c, a)]:
        |  Box(x -> (
        |    match b:
        |      case True: (1, x)
        |      case False: ("a", x)))
        |""".stripMargin
    )
    // With `c` both ways there is no such type, and it is still rejected.
    rejected(
      """def use(b: Bool) -> exists c. Box[forall a. a -> (c, c -> Int, a)]:
        |  Box(x -> (
        |    match b:
        |      case True: (1, (n: Int) -> n, x)
        |      case False: ("a", (_: String) -> 0, x)))
        |""".stripMargin
    ): Unit
  }

  // The type the match is checked against can have an exists of its own at
  // its root. Its binders and the package's are then one block, which a let
  // opens whole, so they are opened together and the inner ones packed again.
  test("a match inside a pack whose own type is an existential opens both") {
    accepted(
      """def use(b: Bool) -> exists c. Box[exists a. (a, c)]:
        |  Box(
        |    match b:
        |      case True: (1, 1)
        |      case False: ("a", "b"))
        |""".stripMargin
    )
    accepted(
      """def use(b: Bool) -> exists c. Box[exists a. (a, a -> c)]:
        |  Box(
        |    match b:
        |      case True: (1, (x: Int) -> x)
        |      case False: ("a", (x: String) -> x))
        |""".stripMargin
    )
    // a forall under that exists
    accepted(
      """def use(b: Bool) -> exists c. Box[exists a. forall d. (a, c, d -> d)]:
        |  Box(
        |    match b:
        |      case True: (1, 1, x -> x)
        |      case False: ("a", "b", x -> x))
        |""".stripMargin
    )
    // an alias of an existential is not opened: its binder is not in the block
    accepted(
      """type Pair[c] = exists a. (a, c)
        |def use(b: Bool) -> exists c. Box[Pair[c]]:
        |  Box(
        |    match b:
        |      case True: (1, 1)
        |      case False: ("a", "b"))
        |""".stripMargin
    )
    // the witness is a type constructor
    accepted(
      """def use(b: Bool) -> exists f: * -> *. Box[f[Int]]:
        |  Box(
        |    match b:
        |      case True: [1]
        |      case False: Some(1))
        |""".stripMargin
    )
  }

  // A lambda's own type has each parameter annotation as the type of that
  // parameter. Checked against a function type that passes a strict subtype
  // of one, the lambda was returned with its own type and no proof that it
  // has the one it was checked against. A match takes each branch to have
  // the type of the match, which it reads off the first branch, so the
  // second branch here had no proof to be an `Int -> Int`, and there is
  // none.
  test(
    "a lambda checked against a parameter type below its annotation has the type it was checked against"
  ) {
    accepted(
      """main: Bool -> ((forall x. x) -> Int) = b -> (
        |  if b: (x: Int) -> x
        |  else: (_: String) -> 0)
        |""".stripMargin
    )
    accepted(
      """main: Bool -> ((forall a. a -> a) -> Int) = b -> (
        |  if b: (f: Int -> Int) -> f(1)
        |  else: (_: String -> String) -> 0)
        |""".stripMargin
    )
    accepted(
      """main: List[(forall a. a -> a) -> Int] = [(f: Int -> Int) -> f(1), (_: String -> String) -> 0]
        |""".stripMargin
    )
    // an annotation that is not above the parameter type is still an error
    rejected(
      """main: Bool -> (Int -> Int) = b -> (
        |  if b: (x: Int) -> x
        |  else: (_: String) -> 0)
        |""".stripMargin
    ): Unit
  }
}
