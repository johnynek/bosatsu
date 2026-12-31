package dev.bosatsu.smt

import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.{forAllNoShrink, propBoolean}

/** pathImplies may decline to judge, but a goal it proves, z3 proves too. */
class PathImpliesZ3Test extends Z3BatchSuite {
  import SmtExpr.*

  protected def minCases: Int = 100

  private val varNames: Vector[String] =
    Vector("x", "y", "z", "a", "b", "u", "v")

  private def question(
      goal: BoolExpr,
      facts: List[BoolExpr]
  ): Z3Oracle.Question =
    Z3Oracle.Question(goal, facts.toVector, varNames, Vector.empty)

  private val smallIntAtomGen: Gen[IntExpr] =
    Gen.frequency(
      2 -> Gen.oneOf(varNames).map(Var[SmtSort.IntSort](_)),
      1 -> Gen.chooseNum(-8, 8).map(n => IntConst(BigInt(n)))
    )

  private def smallIntExprGen(depth: Int): Gen[IntExpr] =
    if (depth <= 0) smallIntAtomGen
    else {
      val rec = smallIntExprGen(depth - 1)
      val add = for {
        left <- rec
        right <- rec
      } yield Add(Vector(left, right))
      val sub = for {
        left <- rec
        right <- rec
      } yield Sub(Vector(left, right))
      Gen.frequency(
        5 -> smallIntAtomGen,
        2 -> add,
        2 -> sub
      )
    }

  private val cmpGen: Gen[BoolExpr] = {
    val cmpCtorGen: Gen[(IntExpr, IntExpr) => BoolExpr] = Gen.oneOf(
      (left: IntExpr, right: IntExpr) => Lt(left, right),
      (left: IntExpr, right: IntExpr) => Lte(left, right),
      (left: IntExpr, right: IntExpr) => Gt(left, right),
      (left: IntExpr, right: IntExpr) => Gte(left, right),
      (left: IntExpr, right: IntExpr) => EqInt(left, right)
    )
    for {
      left <- smallIntExprGen(2)
      right <- smallIntExprGen(2)
      mk <- cmpCtorGen
    } yield mk(left, right)
  }

  private val goalGenForZ3Soundness: Gen[BoolExpr] = {
    val nonNegSub = for {
      base <- smallIntExprGen(1)
      by <- smallIntExprGen(1)
    } yield Gte(Sub(Vector(base, by)), IntConst(BigInt(0)))
    val strictDec = for {
      base <- smallIntExprGen(1)
      by <- smallIntExprGen(1)
    } yield Lt(Sub(Vector(base, by)), base)

    Gen.frequency(
      6 -> cmpGen,
      2 -> nonNegSub,
      2 -> strictDec
    )
  }

  private val factGenForZ3Soundness: Gen[BoolExpr] = {
    val geOr = for {
      left <- smallIntExprGen(1)
      right <- smallIntExprGen(1)
    } yield Or(Vector(EqInt(left, right), Gt(left, right)))
    val leOr = for {
      left <- smallIntExprGen(1)
      right <- smallIntExprGen(1)
    } yield Or(Vector(EqInt(left, right), Lt(left, right)))

    Gen.frequency(
      5 -> cmpGen,
      2 -> cmpGen.map(Not(_)),
      2 -> geOr,
      2 -> leOr,
      1 -> geOr.map(Not(_)),
      1 -> leOr.map(Not(_))
    )
  }

  private val z3SoundnessCaseGen: Gen[(BoolExpr, List[BoolExpr])] =
    for {
      goal <- goalGenForZ3Soundness
      size <- Gen.choose(0, 5)
      facts <- Gen.listOfN(size, factGenForZ3Soundness)
    } yield (goal, facts)

  test("pathImplies soundness handles the reported scalawasiz3 trap case") {
    val goal = Lte(IntConst(BigInt(1)), Var[SmtSort.IntSort]("z"))
    val facts =
      List(
        Lt(
          Var[SmtSort.IntSort]("v"),
          Add(Vector(Var[SmtSort.IntSort]("z"), Var[SmtSort.IntSort]("v")))
        )
      )

    assertEquals(Z3Oracle.answer(question(goal, facts)), Right(Some(true)))
  }

  property("pathImplies either declines to judge or agrees with z3") {
    forAllNoShrink(batchOf(z3SoundnessCaseGen)) { cases =>
      val questions = cases.map { case (goal, facts) => question(goal, facts) }
      val answers = Z3Oracle.answers(questions.toVector)
      Prop.all(questions.zip(answers).map { case (q, answer) =>
        val agrees = answer match {
          case Right(implied) =>
            !pathImplies(q.goal, q.facts) || implied.contains(true)
          case Left(_) => false
        }
        agrees :| s"z3: $answer\n${SmtLibRender.renderScript(Z3Oracle.query(q).script)}"
      }*)
    }
  }
}
