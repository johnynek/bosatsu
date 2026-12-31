package dev.bosatsu.smt

import dev.bosatsu.Platform
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.{forAllNoShrink, propBoolean}

/** LinearBounds and pathImplies replace z3 for goals they can prove, so every
  * goal they prove, z3 has to prove too.
  */
class LinearBoundsZ3Test extends Z3BatchSuite {
  import SmtExpr.*
  import LinearBoundsGens.*

  // z3 is slower under Scala.js, and the JVM run checks the same code
  protected def minCases: Int = if (Platform.isJvm) 300 else 50

  // Only the cases the prover proves, so each one is a real agreement check.
  // A generator that stops producing them fails the property, because
  // retryUntil gives up, instead of letting it pass vacuously.
  private def provedCases(
      proves: (BoolExpr, List[BoolExpr]) => Boolean
  ): Gen[List[(List[BoolExpr], BoolExpr)]] =
    batchOf(z3CaseGen.retryUntil { case (facts, goal) => proves(goal, facts) })

  private def agreesWithZ3(
      facts: List[BoolExpr],
      goal: BoolExpr,
      question: Z3Oracle.Question,
      answer: Z3Oracle.Answer
  ): Prop =
    answer match {
      case Right(Some(true))  => Prop.passed
      case Right(Some(false)) =>
        val smt2 = SmtLibRender.renderScript(Z3Oracle.query(question).script)
        // the script ends with its check-sat command, of either form
        val raw = Z3Oracle.runner(smt2 + "\n(get-model)")
        Prop.falsified :| s"proved, but z3 found a counterexample\nfacts: $facts\ngoal: $goal\n$smt2\nz3: $raw"
      case Right(None) | Left(_) =>
        // z3 can answer unknown, and the embedded z3 traps on some valid
        // queries, for example z > -1, z <= 2, not ((z div 4) <= z). Check
        // those on the grid instead, so neither counts as agreement.
        val bad = gridCounterexample(facts, goal)
        bad.isEmpty :| s"z3 can't answer, and the grid has a counterexample ${bad.map(_.vars)}\nfacts: $facts\ngoal: $goal"
    }

  private def allAgreeWithZ3(cases: List[(List[BoolExpr], BoolExpr)]): Prop = {
    val questions = cases.map { case (facts, goal) =>
      Z3Oracle.Question(goal, facts.toVector, varNames, Vector.empty)
    }
    val answers = Z3Oracle.answers(questions.toVector)
    Prop.all(cases.zip(questions).zip(answers).map {
      case (((facts, goal), question), answer) =>
        agreesWithZ3(facts, goal, question, answer)
    }*)
  }

  property("every goal LinearBounds proves, z3 proves too") {
    forAllNoShrink(provedCases(LinearBounds.implies(_, _)))(allAgreeWithZ3)
  }

  property("every goal pathImplies proves, z3 proves too") {
    val proves = (goal: BoolExpr, facts: List[BoolExpr]) =>
      pathImplies(
        normalizeBoolForSolver(goal),
        facts.map(normalizeBoolForSolver)
      )
    forAllNoShrink(provedCases(proves))(allAgreeWithZ3)
  }
}
