package dev.bosatsu

import SubtypeJudgmentHunt.{Outcome, check}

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
