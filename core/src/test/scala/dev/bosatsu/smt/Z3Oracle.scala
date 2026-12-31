package dev.bosatsu.smt

import dev.bosatsu.scalawasiz3.{Z3Platform, Z3Result}

/** z3, through scalawasiz3, as the reference the in-house decision procedures
  * (IntDecide, LinearBounds, pathImplies) are checked against. The compiler
  * itself never runs z3.
  */
object Z3Oracle {
  import SmtExpr.*
  import SmtCommand.*

  private lazy val solver = Z3Platform.create()

  val runner: Z3Api.RunSmt2 = { smt2 =>
    solver.runSmt2(smt2) match {
      case Z3Result.Success(stdout, stderr, _) =>
        Right(Z3Api.SolverOutput(stdout, stderr))
      case Z3Result.Failure(msg, _, stdout, stderr, _) =>
        Left(Z3Api.RunError.ExecutionFailure(msg, stdout, stderr))
    }
  }

  // QF_LIA does not allow products of terms or division by a term
  def isNonlinear(e: SmtExpr[?]): Boolean = {
    def isConst(i: IntExpr) = LinearBounds.linear(i).exists(_.coeffs.isEmpty)
    e match {
      case Mul(args)     =>
        args.count(a => !isConst(a)) > 1 || args.exists(isNonlinear)
      case Div(n, d)     => !isConst(d) || isNonlinear(n) || isNonlinear(d)
      case Mod(n, d)     => !isConst(d) || isNonlinear(n) || isNonlinear(d)
      case Add(args)     => args.exists(isNonlinear)
      case Sub(args)     => args.exists(isNonlinear)
      case Ite(p, a, b)  => isNonlinear(p) || isNonlinear(a) || isNonlinear(b)
      case Lt(a, b)      => isNonlinear(a) || isNonlinear(b)
      case Lte(a, b)     => isNonlinear(a) || isNonlinear(b)
      case Gt(a, b)      => isNonlinear(a) || isNonlinear(b)
      case Gte(a, b)     => isNonlinear(a) || isNonlinear(b)
      case EqInt(a, b)   => isNonlinear(a) || isNonlinear(b)
      case EqBool(a, b)  => isNonlinear(a) || isNonlinear(b)
      case Xor(a, b)     => isNonlinear(a) || isNonlinear(b)
      case Implies(a, b) => isNonlinear(a) || isNonlinear(b)
      case Not(a)        => isNonlinear(a)
      case And(args)     => args.exists(isNonlinear)
      case Or(args)      => args.exists(isNonlinear)
      case _             => false
    }
  }

  /** "Do the facts imply the goal?", over these constants. */
  final case class Question(
      goal: BoolExpr,
      facts: Vector[BoolExpr],
      ints: Vector[String],
      bools: Vector[String]
  )

  /** Right(Some(true)) if facts and not goal is unsat, Right(Some(false)) if
    * sat, Right(None) if z3 says unknown, and Left if z3 failed (the embedded
    * z3 traps on some valid queries, mostly ones that aren't linear: see
    * `Z3Api.Query`).
    */
  type Answer = Either[String, Option[Boolean]]

  /** "facts and not goal", normalized as the recursion check once normalized
    * what it sent to z3, with QF_NIA when a term isn't linear.
    */
  def query(question: Question): Z3Api.Query = {
    val pathCond = normalizeBoolForSolver(And(question.facts))
    val goal1 = normalizeBoolForSolver(question.goal)
    val logic =
      if (isNonlinear(pathCond) || isNonlinear(goal1)) SetLogic.QF_NIA
      else SetLogic.QF_LIA
    Z3Api.Query(
      logic,
      question.ints.map(_ -> SmtSort.IntS) ++
        question.bools.map(_ -> SmtSort.BoolS),
      Vector(pathCond, Not(goal1))
    )
  }

  /** z3's answer to each question, in order. Ask all the questions a test has
    * at once: see `Z3Api.runAll` for what a run of z3 costs.
    */
  def answers(questions: Vector[Question]): Vector[Answer] =
    Z3Api.runAll(questions.map(query), runner).map(toAnswer)

  def answer(question: Question): Answer =
    toAnswer(
      Z3Api
        .run(query(question).script, parseModel = false, runner)
        .map(_.status)
    )

  private def toAnswer(result: Either[Z3Api.RunError, Z3Api.Status]): Answer =
    result match {
      case Right(Z3Api.Status.Unsat)   => Right(Some(true))
      case Right(Z3Api.Status.Sat)     => Right(Some(false))
      case Right(Z3Api.Status.Unknown) => Right(None)
      case Left(err)                   => Left(err.message)
    }
}
