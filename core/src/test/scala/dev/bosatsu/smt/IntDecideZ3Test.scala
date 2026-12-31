package dev.bosatsu.smt

import dev.bosatsu.Platform
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.{forAll, forAllNoShrink, propBoolean}
import org.scalacheck.rng.Seed

import IntDecide.Result
import LinearBoundsGens.evalBool

/** IntDecide replaced z3 in the recursion check, so the two must never
  * contradict each other: IntDecide must never prove a goal z3 refutes (z3
  * finds the facts and the negated goal sat), and never refute one z3 proves
  * (unsat). Either may fail to answer, and the embedded z3 sometimes does (it
  * traps on some valid queries), but in the fragment IntDecide decides, with a
  * limit large enough (`IntDecideGens.decide`), it must always answer, so its
  * giving up fails these properties too.
  *
  * Three kinds of goals, from IntDecideGens:
  *   - refutable: facts built to hold at a point where the goal fails, so the
  *     answer must be a counterexample
  *   - provable: goals built to follow from the facts, so the answer must be a
  *     proof
  *   - any: small random goals and facts, either way
  *
  * When z3 can't answer, a counterexample is still checked on the facts and
  * goal, and a proof on a grid of values.
  */
class IntDecideZ3Test extends Z3BatchSuite {
  import IntDecideGens.*

  // z3 is slower under Scala.js, and the JVM run checks the same code
  protected def minCases: Int = if (Platform.isJvm) 200 else 50

  /** What a case is built to be. */
  private enum Expect derives CanEqual {
    case Proof, Counterexample, Either
  }

  private def checkAgainstZ3(
      cases: List[(List[SmtExpr.BoolExpr], SmtExpr.BoolExpr)],
      ints: Vector[String],
      bools: Vector[String],
      expect: Expect
  ): Prop = {
    val questions = cases.map { case (facts, goal) =>
      Z3Oracle.Question(goal, facts.toVector, ints, bools)
    }
    val z3Answers = Z3Oracle.answers(questions.toVector)
    Prop.all(cases.zip(z3Answers).map { case ((facts, goal), z3) =>
      checkAnswer(facts, goal, z3, expect)
    }*)
  }

  private def checkAnswer(
      facts: List[SmtExpr.BoolExpr],
      goal: SmtExpr.BoolExpr,
      z3: Z3Oracle.Answer,
      expect: Expect
  ): Prop = {
    val decided = decide(goal, facts)
    val clue =
      s"facts: $facts\ngoal: $goal\nIntDecide: $decided\nz3: $z3\nexpected: $expect"
    // z3's answer, when it has one: Some(true) is unsat (proved)
    val z3Proved: Option[Boolean] = z3.toOption.flatten

    def real(m: IntDecide.Model): Prop = {
      val env = envOf(m, LinearBoundsGens.byZeroChoices.head)
      (facts.forall(evalBool(_, env)) && !evalBool(
        goal,
        env
      )) :| s"not a counterexample\n$clue"
    }

    decided match {
      case Result.Proved =>
        if (z3Proved.contains(false))
          Prop.falsified :| s"proved, but z3 found a counterexample\n$clue"
        else if (expect == Expect.Counterexample)
          Prop.falsified :| s"proved a goal built to fail\n$clue"
        else if (z3Proved.isEmpty) {
          val bad = counterexample(grid, facts, goal)
          bad.isEmpty :| s"z3 can't answer, and the grid has a counterexample $bad\n$clue"
        } else Prop.passed
      case Result.Refuted(m) =>
        if (z3Proved.contains(true))
          Prop.falsified :| s"refuted, but z3 proved it\n$clue"
        else if (expect == Expect.Proof)
          Prop.falsified :| s"refuted a goal built to follow\n$clue"
        else real(m)
      case Result.Unknown(reason) =>
        Prop.falsified :| s"gave up ($reason) on a goal in the fragment\n$clue"
    }
  }

  property(
    "goals built to fail at a point: IntDecide refutes them, and z3 never proves them"
  ) {
    val gen = refutableCaseGen.map { case (facts, goal, _) => (facts, goal) }
    forAll(batchOf(gen)) { cases =>
      checkAgainstZ3(cases, intNames, boolNames, Expect.Counterexample)
    }
  }

  property(
    "goals built to follow from the facts: IntDecide proves them, and z3 never refutes them"
  ) {
    forAllNoShrink(batchOf(provableCaseGen)) { cases =>
      checkAgainstZ3(cases, intNames, boolNames, Expect.Proof)
    }
  }

  property("small random goals: IntDecide and z3 never contradict each other") {
    forAll(batchOf(caseGen(nonlinear = false))) { cases =>
      checkAgainstZ3(cases, intNames, boolNames, Expect.Either)
    }
  }

  property(
    "small random goals with every Int variable bounded: no contradiction"
  ) {
    forAll(batchOf(caseGen(nonlinear = false))) { cases =>
      val boxed = cases.map { case (facts, goal) => (boxFacts ::: facts, goal) }
      checkAgainstZ3(boxed, intNames, boolNames, Expect.Either)
    }
  }

  property("the LinearBounds goals: no contradiction") {
    // linear, with div and mod by negative constants read as SMT-LIB's
    forAll(batchOf(LinearBoundsGens.z3CaseGen)) { cases =>
      checkAgainstZ3(
        cases,
        LinearBoundsGens.varNames,
        Vector.empty,
        Expect.Either
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Outside the fragment: products of terms and division by a term
  //
  // There IntDecide may give up, and so may z3, so only answers are
  // compared: a proof of a goal z3 refutes, or a counterexample to one z3
  // proves, fails. A counterexample must hold under every interpretation
  // of division by zero, and a proof z3 can't confirm is checked on the grid
  // under each of them.

  private def checkOutsideFragment(
      cases: List[(List[SmtExpr.BoolExpr], SmtExpr.BoolExpr)],
      envs: List[LinearBoundsGens.Env]
  ): Prop = {
    val questions = cases.map { case (facts, goal) =>
      Z3Oracle.Question(goal, facts.toVector, intNames, boolNames)
    }
    val z3Answers = Z3Oracle.answers(questions.toVector)
    Prop.all(cases.zip(z3Answers).map { case ((facts, goal), z3) =>
      val decided = decide(goal, facts)
      val clue = s"facts: $facts\ngoal: $goal\nIntDecide: $decided\nz3: $z3"
      val z3Proved: Option[Boolean] = z3.toOption.flatten
      decided match {
        case Result.Proved =>
          if (z3Proved.contains(false))
            Prop.falsified :| s"proved, but z3 found a counterexample\n$clue"
          else if (z3Proved.isEmpty) {
            val bad = counterexample(envs, facts, goal)
            bad.isEmpty :| s"z3 can't answer, and the grid has a counterexample $bad\n$clue"
          } else Prop.passed
        case Result.Refuted(m) =>
          if (z3Proved.contains(true))
            Prop.falsified :| s"refuted, but z3 proved it\n$clue"
          else {
            val real = LinearBoundsGens.byZeroChoices.forall { bz =>
              val env = envOf(m, bz)
              facts.forall(evalBool(_, env)) && !evalBool(goal, env)
            }
            real :| s"not a counterexample\n$clue"
          }
        case Result.Unknown(reason) =>
          (reason != IntDecide.Reason.UnverifiedCounterexample) :|
            s"unverified counterexample\n$clue"
      }
    }*)
  }

  property(
    "goals about division by a variable: IntDecide and z3 never contradict each other"
  ) {
    forAll(batchOf(divModCaseGen)) { cases =>
      checkOutsideFragment(cases, divModGrid)
    }
  }

  property(
    "small random goals with products and division by terms: no contradiction"
  ) {
    forAll(batchOf(caseGen(nonlinear = true))) { cases =>
      checkOutsideFragment(cases, gridAllByZero)
    }
  }

  test("IntDecide proves most of what z3 proves about division by a variable") {
    val cases = (0 until 300)
      .flatMap(i => divModCaseGen(Gen.Parameters.default, Seed(i.toLong)))
      .toVector
    val z3Answers = Z3Oracle.answers(cases.map { case (facts, goal) =>
      Z3Oracle.Question(goal, facts.toVector, intNames, boolNames)
    })
    val decided = cases.map { case (facts, goal) =>
      IntDecide.implies(goal, facts, IntDecide.DefaultWorkLimit)
    }
    val z3Proved = cases.indices.filter(i => z3Answers(i) == Right(Some(true)))
    val z3Refuted =
      cases.indices.filter(i => z3Answers(i) == Right(Some(false)))
    val both = z3Proved.count(i => decided(i) == Result.Proved)
    val missed = z3Proved.filter(i => decided(i) != Result.Proved).map(cases)
    // of 300: z3 proves 63 and refutes 233, and IntDecide proves those 63
    // z3 answers nearly all of them, so the properties above compare answers
    assert(
      (z3Proved.size + z3Refuted.size) * 10 >= cases.size * 9,
      s"${z3Proved.size} + ${z3Refuted.size} of ${cases.size}"
    )
    assert(
      z3Proved.size * 10 >= cases.size,
      s"z3 proves ${z3Proved.size} of ${cases.size}"
    )
    assert(
      both * 20 >= z3Proved.size * 19,
      s"IntDecide proves $both of the ${z3Proved.size} z3 proves: $missed"
    )
  }

  test("the random goals go both ways") {
    val cases = (0 until 200).flatMap(i =>
      caseGen(nonlinear = false)(Gen.Parameters.default, Seed(i.toLong))
    )
    val results = cases.map { case (facts, goal) =>
      IntDecide.implies(goal, facts, IntDecide.DefaultWorkLimit)
    }
    assert(results.count(_ == Result.Proved) >= 20, results.toString)
    assert(
      results.count { case Result.Refuted(_) => true; case _ => false } >= 20,
      results.toString
    )
  }
}
