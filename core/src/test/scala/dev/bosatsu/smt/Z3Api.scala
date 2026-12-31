package dev.bosatsu.smt

object Z3Api {
  sealed trait Status derives CanEqual
  object Status {
    case object Sat extends Status
    case object Unsat extends Status
    case object Unknown extends Status
  }

  final case class SolverOutput(stdout: String, stderr: String)

  sealed trait RunError {
    def message: String
  }
  object RunError {
    final case class ExecutionFailure(
        message: String,
        stdout: String,
        stderr: String
    ) extends RunError
    final case class InvalidOutput(
        message: String,
        stdout: String,
        stderr: String
    ) extends RunError
    final case class ModelParseFailure(
        message: String,
        stdout: String,
        stderr: String
    ) extends RunError
  }

  final case class StructuredResult(
      status: Status,
      model: Option[Vector[SExpr]],
      smt2: String,
      stdout: String,
      stderr: String
  )

  type RunSmt2 = String => Either[RunError.ExecutionFailure, SolverOutput]

  /** Declarations and assertions with one question at the end: are the
    * assertions satisfiable? So z3 answers each query with one status.
    *
    * In QF_NIA the question goes to z3's SMT core. The tactic z3 picks for that
    * logic traps in the embedded (wasm) z3 on every query with a product of
    * terms or a division by one, and the SMT core doesn't. It knows what `div`
    * and `mod` by a term mean (`n == d * q + r` and `0 <= r < |d|` for
    * `d != 0`) and reasons about products by linearization, so it gives up more
    * often than the tactic would, but `sat` and `unsat` mean what they say.
    *
    * In QF_NIA the work of z3 is also limited to `NonlinearResourceLimit`.
    */
  final case class Query(
      logic: SmtCommand.SetLogic,
      consts: Vector[(String, SmtSort)],
      asserts: Vector[SmtExpr.BoolExpr]
  ) {
    private def nonlinear: Boolean = logic == SmtCommand.SetLogic.QF_NIA

    def script: SmtScript = {
      val limit =
        if (nonlinear)
          Vector(SmtCommand.SetOption("rlimit", NonlinearResourceLimit))
        else Vector.empty
      val check =
        if (nonlinear) SmtCommand.CheckSatUsing("smt") else SmtCommand.CheckSat
      SmtScript(
        ((logic +: limit) ++ consts.map(SmtCommand.DeclareConst(_, _))) ++
          asserts.map(SmtCommand.Assert(_)) :+
          check
      )
    }
  }

  /** z3's `rlimit` for a query that isn't linear: a count of the steps z3
    * takes, so the same queries reach it on every machine.
    *
    * z3 gives up on a query by throwing, and the embedded z3 traps on a throw.
    * So a query it can't answer costs all the time it spends before it gives
    * up, and `runAll` then asks it again alone. Without a limit that is 1 to 6
    * seconds each time on the JVM for `x == (x div y) * y + x mod y`, which is
    * one goal in 75 of `IntDecideGens.divModCaseGen`, and was most of the time
    * of the tests about division by a variable. With the limit it is a few
    * tenths of a second.
    *
    * The queries z3 answers are far below the limit. Of 300 goals from
    * `divModCaseGen`, z3 answers 296, with a count of 600 at the median and
    * 16,875 at most, and it answers the same 296 with a limit of 30,000. The
    * nonlinear obligations recorded from the recursion check need 4,293 at
    * most.
    */
  val NonlinearResourceLimit: BigInt = BigInt(100000)

  def run(
      script: SmtScript,
      runSmt2: RunSmt2
  ): Either[RunError, StructuredResult] =
    run(script, parseModel = true, runSmt2)

  def run(
      script: SmtScript,
      parseModel: Boolean,
      runSmt2: RunSmt2
  ): Either[RunError, StructuredResult] = {
    val smt2 = SmtLibRender.renderScript(script)
    runSmt2(smt2).flatMap(parse(_, smt2, parseModel && hasGetModel(script)))
  }

  def runSmt2(
      smt2: String,
      runSmt2Fn: RunSmt2
  ): Either[RunError, StructuredResult] =
    runSmt2Fn(smt2).flatMap(parse(_, smt2, parseModel = false))

  /** The answer to each query, in order: the one z3 gives when it is asked that
    * query alone.
    *
    * Starting the embedded z3 costs far more than answering a small query
    * (under Scala.js every run decompresses and compiles its 17 MB of wasm
    * again), so one run is asked all of them. `(reset)` between two queries
    * drops the logic, the declarations and the assertions of the first. When z3
    * traps on a query, or reports an error for it, that query is asked alone
    * and the queries after it go to a new run.
    */
  def runAll(
      queries: Vector[Query],
      runSmt2: RunSmt2
  ): Vector[Either[RunError, Status]] = {
    def alone(query: Query): Either[RunError, Status] =
      run(query.script, parseModel = false, runSmt2).map(_.status)

    @annotation.tailrec
    def loop(
        rest: Vector[Query],
        answers: Vector[Either[RunError, Status]]
    ): Vector[Either[RunError, Status]] =
      rest match {
        case Vector()      => answers
        case Vector(query) => answers :+ alone(query)
        case _             =>
          val smt2 =
            rest.iterator
              .map(query => SmtLibRender.renderScript(query.script))
              .mkString("\n(reset)\n")
          // a run that fails still printed the answers before the failure
          val stdout = runSmt2(smt2).fold(_.stdout, _.stdout)
          val statuses = leadingStatuses(stdout).take(rest.size)
          val answers1 = answers ++ statuses.map(Right(_))
          rest.drop(statuses.size) match {
            case stopped +: later => loop(later, answers1 :+ alone(stopped))
            case _                => answers1
          }
      }

    loop(queries, Vector.empty)
  }

  private def leadingStatuses(stdout: String): Vector[Status] = {
    @annotation.tailrec
    def loop(rest: String, acc: Vector[Status]): Vector[Status] =
      parseStatusAndRemainder(rest) match {
        case Right((status, next)) => loop(next, acc :+ status)
        case Left(_)               => acc
      }

    loop(stdout, Vector.empty)
  }

  private def parse(
      output: SolverOutput,
      smt2: String,
      parseModel: Boolean
  ): Either[RunError, StructuredResult] =
    parseStatusAndRemainder(output.stdout).flatMap { case (status, rest) =>
      val modelEither: Either[RunError, Option[Vector[SExpr]]] =
        status match {
          case Status.Sat if parseModel =>
            val trimmed = rest.trim
            if (trimmed.isEmpty) Right(None)
            else {
              SExprParser.parseAll(trimmed) match {
                case Left(err) =>
                  Left(
                    RunError.ModelParseFailure(
                      err.message,
                      output.stdout,
                      output.stderr
                    )
                  )
                case Right(parsed) =>
                  Right(Some(parsed))
              }
            }
          case _ =>
            Right(None)
        }

      modelEither.map { model =>
        StructuredResult(status, model, smt2, output.stdout, output.stderr)
      }
    }

  private def hasGetModel(script: SmtScript): Boolean =
    script.commands.contains(SmtCommand.GetModel)

  private def parseStatusAndRemainder(
      stdout: String
  ): Either[RunError.InvalidOutput, (Status, String)] = {
    val trimmed = stdout.dropWhile(_.isWhitespace)
    if (trimmed.isEmpty)
      Left(RunError.InvalidOutput("empty solver output", stdout, ""))
    else {
      val statusTokens =
        List(
          "sat" -> Status.Sat,
          "unsat" -> Status.Unsat,
          "unknown" -> Status.Unknown
        )

      statusTokens.iterator
        .map { case (token, status) =>
          readToken(trimmed, token).map(rest => (status, rest))
        }
        .collectFirst { case Some(value) => value }
        .toRight {
          RunError.InvalidOutput(
            s"expected leading status token in solver output, found: ${trimmed.take(120)}",
            stdout,
            ""
          )
        }
    }
  }

  private def readToken(in: String, token: String): Option[String] =
    if (in.startsWith(token) && boundary(in, token.length))
      Some(in.substring(token.length))
    else None

  private def boundary(in: String, idx: Int): Boolean =
    (idx >= in.length) || in.charAt(idx).isWhitespace
}
