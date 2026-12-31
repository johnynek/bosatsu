package dev.bosatsu.smt

sealed trait SmtCommand derives CanEqual
object SmtCommand {
  final case class SetLogic(logic: String) extends SmtCommand
  object SetLogic {
    val QF_LIA: SetLogic = SetLogic("QF_LIA")
    // with products of terms and division by a term
    val QF_NIA: SetLogic = SetLogic("QF_NIA")
  }

  /** `(set-option :name value)`, for an option whose value is a number, such as
    * z3's `rlimit`.
    */
  final case class SetOption(name: String, value: BigInt) extends SmtCommand

  final case class DeclareConst[S <: SmtSort](name: String, sort: S)
      extends SmtCommand
  final case class DeclareFun[S <: SmtSort](
      name: String,
      args: Vector[SmtSort],
      result: S
  ) extends SmtCommand
  final case class DefineFun[S <: SmtSort](
      name: String,
      args: Vector[(String, SmtSort)],
      result: S,
      body: SmtExpr[S]
  ) extends SmtCommand
  final case class Assert(expr: SmtExpr[SmtSort.BoolSort]) extends SmtCommand
  case object CheckSat extends SmtCommand

  /** `(check-sat-using tactic)`, which is z3's own and not SMT-LIB's: the
    * question `CheckSat` asks, answered by the named tactic instead of the one
    * z3 picks for the logic.
    */
  final case class CheckSatUsing(tactic: String) extends SmtCommand
  case object GetModel extends SmtCommand
}
