package dev.bosatsu.smt

import dev.bosatsu.Predef
import scala.concurrent.duration.DurationInt

import IntDecide.Result

/** Replays real obligations of the recursion check (see the headers of the
  * files in core/src/test/resources/int_obligations for where they come from)
  * and checks that IntDecide and z3 agree on every one.
  *
  * IntDecide replaced z3 in the compiler, so a goal z3 proves that IntDecide
  * doesn't is a program that compiled before and is rejected now.
  */
class IntObligationCorpusTest extends munit.FunSuite {
  import IntObligationReader.Obligation

  // z3 answers a few hundred obligations here: see Z3BatchSuite for how
  // much slower that can be than on a laptop
  override val munitTimeout = 5.minutes

  private val testWorkspace: String =
    Predef.loadFileInCompile(
      "core/src/test/resources/int_obligations/test_workspace.smt2"
    )
  private val recursionCheckTest: String =
    Predef.loadFileInCompile(
      "core/src/test/resources/int_obligations/recursion_check_test.smt2"
    )

  private def obligations(
      text: String
  )(using munit.Location): Vector[Obligation] =
    IntObligationReader.parseAll(text) match {
      case Right(os) => os
      case Left(err) => fail(err)
    }

  private def check(name: String, text: String, expectedCount: Int)(using
      munit.Location
  ): Unit = {
    val os = obligations(text)
    // a reader that dropped lines would make this pass vacuously
    assertEquals(os.size, expectedCount, s"obligations read from $name")
    val z3Answers =
      Z3Oracle.answers(
        os.map(o => Z3Oracle.Question(o.goal, o.facts, o.ints, o.bools))
      )
    assertEquals(z3Answers.size, os.size)
    os.zip(z3Answers).foreach { case (o, z3) =>
      val decided =
        IntDecide.implies(o.goal, o.facts, IntDecide.DefaultWorkLimit)
      val clue =
        s"$name\nfacts: ${o.facts.map(SmtLibRender.renderExpr(_).render(120))}\n" +
          s"goal: ${SmtLibRender.renderExpr(o.goal).render(120)}\nIntDecide: $decided\nz3: $z3"
      (decided, z3) match {
        case (Result.Proved, Right(Some(true)))      => ()
        case (Result.Refuted(m), Right(Some(false))) =>
          assert(o.facts.forall(IntDecide.evalBool(_, m).contains(true)), clue)
          assertEquals(IntDecide.evalBool(o.goal, m), Some(false), clue)
        // outside linear arithmetic (a product of variables, division by a
        // variable) either may fail to answer. IntDecide keeps only some
        // facts about such terms, so its proofs stay sound, and it may give
        // up on a goal that z3 refutes. One that z3 proves and it doesn't
        // still fails here.
        case (Result.Proved | Result.Unknown(_), Right(None) | Left(_)) => ()
        case (
              Result.Unknown(IntDecide.Reason.OutsideFragment),
              Right(Some(false))
            ) =>
          ()
        case _ => fail(s"IntDecide and z3 disagree\n$clue")
      }
    }
  }

  test("IntDecide and z3 agree on every obligation from test_workspace") {
    check("test_workspace", testWorkspace, 28)
  }

  test("IntDecide proves every obligation from test_workspace, which compiles") {
    obligations(testWorkspace).foreach { o =>
      assertEquals(
        IntDecide.implies(o.goal, o.facts, IntDecide.DefaultWorkLimit),
        Result.Proved,
        SmtLibRender.renderExpr(o.goal).render(120)
      )
    }
  }

  test(
    "IntDecide and z3 agree on every obligation from TypedExprRecursionCheckTest"
  ) {
    check("TypedExprRecursionCheckTest", recursionCheckTest, 476)
  }

  test("the reader gives back what SmtToSExpr renders") {
    (testWorkspace + "\n" + recursionCheckTest).linesIterator
      .filter(_.startsWith("(obligation"))
      .foreach { line =>
        val o = obligations(line).head
        val rendered =
          s"(facts${o.facts.map(f => " " + SmtLibRender.renderExpr(f).render(100000)).mkString}) " +
            s"(goal ${SmtLibRender.renderExpr(o.goal).render(100000)}))"
        assert(line.endsWith(rendered), s"$line\n$rendered")
      }
  }
}
