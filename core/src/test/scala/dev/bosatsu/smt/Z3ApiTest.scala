package dev.bosatsu.smt

import dev.bosatsu.scalawasiz3.{Z3Platform, Z3Result}
import scala.concurrent.duration.DurationInt

class Z3ApiTest extends munit.FunSuite {
  import SmtCommand._
  import SmtExpr._

  override val munitTimeout = 2.minutes

  private val z3Solver = Z3Platform.create()
  private val liveRunner: Z3Api.RunSmt2 = { smt2 =>
    z3Solver.runSmt2(smt2) match {
      case Z3Result.Success(stdout, stderr, _) =>
        Right(Z3Api.SolverOutput(stdout, stderr))
      case Z3Result.Failure(msg, _, stdout, stderr, _) =>
        Left(Z3Api.RunError.ExecutionFailure(msg, stdout, stderr))
    }
  }

  private def runOrFail(script: SmtScript): Z3Api.StructuredResult =
    Z3Api.run(script, liveRunner) match {
      case Right(res) => res
      case Left(err)  => fail(s"unexpected Z3Api error: ${err.message}")
    }

  test("render script with define-fun and ite") {
    val x = Var[SmtSort.IntSort]("x")
    val script = SmtScript(
      Vector(
        SetLogic.QF_LIA,
        DefineFun(
          "clamp_nonneg",
          Vector("x" -> SmtSort.IntS),
          SmtSort.IntS,
          Ite(
            Gte(x, IntConst(0)),
            x,
            IntConst(0)
          )
        ),
        Assert(
          EqInt(
            App[SmtSort.IntSort]("clamp_nonneg", Vector(IntConst(-7))),
            IntConst(0)
          )
        ),
        CheckSat
      )
    )

    val out = SmtLibRender.renderScript(script)
    assert(out.contains("(define-fun clamp_nonneg"))
    assert(out.contains("(ite (>= x 0) x 0)"))
    assert(out.contains("(assert (= (clamp_nonneg (- 7)) 0))"))
  }

  test("unsat output parses to structured result with live solver") {
    val script = SmtScript(
      Vector(
        SetLogic.QF_LIA,
        Assert(
          And(
            Vector(
              BoolConst(true),
              Not(BoolConst(true))
            )
          )
        ),
        CheckSat
      )
    )

    val res = runOrFail(script)
    assertEquals(res.status, Z3Api.Status.Unsat)
    assertEquals(res.model, None)
  }

  test("sat output with get-model parses model with live solver") {
    val script = SmtScript(
      Vector(
        SetLogic.QF_LIA,
        DeclareConst("x", SmtSort.IntS),
        Assert(Gt(Var[SmtSort.IntSort]("x"), IntConst(0))),
        CheckSat,
        GetModel
      )
    )

    val res = runOrFail(script)
    assertEquals(res.status, Z3Api.Status.Sat)
    assert(res.model.nonEmpty)
    assert(res.model.exists(_.nonEmpty))
  }

  test("runSmt2 convenience path parses status with live solver") {
    val smt2 =
      """(set-logic QF_LIA)
        |(declare-const x Int)
        |(assert (> x 1))
        |(check-sat)
        |(get-model)
        |""".stripMargin

    Z3Api.runSmt2(smt2, liveRunner) match {
      case Right(res) =>
        assertEquals(res.status, Z3Api.Status.Sat)
        assertEquals(res.model, None)
      case Left(err) =>
        fail(s"unexpected error: ${err.message}")
    }
  }

  test("malformed SMT program returns an error") {
    val smt2 =
      """(set-logic QF_LIA)
        |(assert true)
        |(check-sat
        |""".stripMargin

    val out = Z3Api.runSmt2(smt2, liveRunner)
    assert(out.isLeft)
  }

  test("parseModel=false skips model extraction with live solver") {
    val script = SmtScript(
      Vector(
        SetLogic.QF_LIA,
        DeclareConst("x", SmtSort.IntS),
        Assert(Gte(Var[SmtSort.IntSort]("x"), IntConst(10))),
        CheckSat,
        GetModel
      )
    )

    Z3Api.run(script, parseModel = false, liveRunner) match {
      case Right(res) =>
        assertEquals(res.status, Z3Api.Status.Sat)
        assertEquals(res.model, None)
      case Left(err) =>
        fail(s"unexpected error: ${err.message}")
    }
  }

  private val x = Var[SmtSort.IntSort]("x")

  private def intQuery(assertion: BoolExpr): Z3Api.Query =
    Z3Api.Query(
      SetLogic.QF_LIA,
      Vector("x" -> SmtSort.IntS),
      Vector(assertion)
    )

  // a valid query the embedded z3 traps on
  private val trapQuery: Z3Api.Query =
    intQuery(
      And(
        Vector(
          Gt(x, IntConst(-1)),
          Lte(x, IntConst(2)),
          Not(Lte(Div(x, IntConst(4)), x))
        )
      )
    )

  private val y = Var[SmtSort.IntSort]("y")

  // x * y == 6 with both above 1, which is not linear, and holds at 2 and 3
  private val productQuery: Z3Api.Query =
    Z3Api.Query(
      SetLogic.QF_NIA,
      Vector("x" -> SmtSort.IntS, "y" -> SmtSort.IntS),
      Vector(
        EqInt(Mul(Vector(x, y)), IntConst(6)),
        Gt(x, IntConst(1)),
        Gt(y, IntConst(1))
      )
    )

  test("a query that isn't linear goes to the SMT core with a resource limit") {
    val commands = productQuery.script.commands
    assertEquals(
      commands.take(2),
      Vector[SmtCommand](
        SetLogic.QF_NIA,
        SetOption("rlimit", Z3Api.NonlinearResourceLimit)
      )
    )
    assertEquals(commands.last, CheckSatUsing("smt"))
    assert(
      SmtLibRender
        .renderScript(productQuery.script)
        .contains("(set-option :rlimit 100000)")
    )
    assertEquals(
      Z3Api
        .run(productQuery.script, parseModel = false, liveRunner)
        .toOption
        .map(_.status),
      Some(Z3Api.Status.Sat)
    )
    // a linear one has neither
    assertEquals(
      intQuery(Gt(x, IntConst(0))).script.commands,
      Vector[SmtCommand](
        SetLogic.QF_LIA,
        DeclareConst("x", SmtSort.IntS),
        Assert(Gt(x, IntConst(0))),
        CheckSat
      )
    )
  }

  test("the embedded z3 stops at its resource limit") {
    // the same query with one step allowed. z3 gives up, which traps.
    val oneStep = productQuery.script.commands.map {
      case SetOption("rlimit", _) => SetOption("rlimit", BigInt(1))
      case other                  => other
    }
    assertNotEquals(oneStep, productQuery.script.commands)
    assert(Z3Api.run(SmtScript(oneStep), parseModel = false, liveRunner).isLeft)
  }

  test(
    "runAll answers many queries in one run, each with its own declarations"
  ) {
    var runs = 0
    val counting: Z3Api.RunSmt2 = { smt2 =>
      runs += 1
      Z3Oracle.runner(smt2)
    }
    val boolX =
      Z3Api.Query(
        SetLogic.QF_LIA,
        Vector("x" -> SmtSort.BoolS),
        Vector(Var[SmtSort.BoolSort]("x"))
      )
    val queries = Vector(
      intQuery(Gt(x, IntConst(0))),
      intQuery(Lt(x, x)),
      boolX,
      intQuery(Lt(x, IntConst(0)))
    )
    assertEquals(
      Z3Api.runAll(queries, counting),
      Vector(
        Z3Api.Status.Sat,
        Z3Api.Status.Unsat,
        Z3Api.Status.Sat,
        Z3Api.Status.Sat
      ).map(Right(_))
    )
    assertEquals(runs, 1)
    assertEquals(Z3Api.runAll(Vector.empty, counting), Vector.empty)
    assertEquals(runs, 1)
  }

  test("runAll gives the answers around a query z3 fails on") {
    val sat = intQuery(Gt(x, IntConst(0)))
    val unsat = intQuery(Lt(x, x))
    val undeclared =
      Z3Api.Query(SetLogic.QF_LIA, Vector.empty, Vector(Gt(x, IntConst(0))))

    // z3 fails on the first query, on the last and on one between
    val queries = Vector(trapQuery, sat, undeclared, unsat, trapQuery)
    val alone = queries.map { query =>
      Z3Api
        .run(query.script, parseModel = false, liveRunner)
        .toOption
        .map(_.status)
    }
    assertEquals(
      alone,
      Vector(None, Some(Z3Api.Status.Sat), None, Some(Z3Api.Status.Unsat), None)
    )
    assertEquals(Z3Api.runAll(queries, liveRunner).map(_.toOption), alone)
  }
}
