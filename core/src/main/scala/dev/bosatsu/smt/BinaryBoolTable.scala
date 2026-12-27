package dev.bosatsu.smt

import cats.implicits._
import scala.collection.immutable.SortedMap

import SmtExpr.*

/** The four results of a binary Boolean function, in input order FF, FT,
  * TF, TT. Emit a conjunction when only one input pair can make it true,
  * so that a hit gives both facts directly.
  */
private[bosatsu] final case class BinaryBoolTable(
    ff: Boolean,
    ft: Boolean,
    tf: Boolean,
    tt: Boolean
) derives CanEqual {
  def apply(a: BoolExpr, b: BoolExpr): BoolExpr = {
    def row(low: Boolean, high: Boolean): BoolExpr =
      if (low == high) BoolConst(low)
      else if (high) b
      else Not(b)

    // The two rows are identical, one is constant, or they are b and
    // not(b) in some order. Use each operand at most once, even for xor.
    if (ff == tf && ft == tt) row(ff, ft)
    else if (ff == ft)
      if (ff) Or(Not(a), row(tf, tt)) else And(a, row(tf, tt))
    else if (tf == tt)
      if (tf) Or(a, row(ff, ft)) else And(Not(a), row(ff, ft))
    else if (ff) EqBool(a, b)
    else Xor(a, b)
  }
}

private[bosatsu] object BinaryBoolTable {
  val and = BinaryBoolTable(false, false, false, true)
  val or = BinaryBoolTable(false, true, true, true)
  val xor = BinaryBoolTable(false, true, true, false)
  val implies = BinaryBoolTable(true, true, false, true)

  def fromExpr(a: String, b: String, body: BoolExpr): Option[BinaryBoolTable] = {
    // evalBool defaults missing variables to false or zero. Never sample a
    // captured value or an opaque operation that way: it could turn
    // flag || (a && b) into a conjunction when flag is actually true.
    if (SmtScriptScope.undeclaredVars(List(body), Set(a, b)).nonEmpty) None
    else {
      def at(x: Boolean, y: Boolean): Option[Boolean] =
        IntDecide.evalBool(body, IntDecide.Model(SortedMap.empty, SortedMap(a -> x, b -> y)))

      (at(false, false), at(false, true), at(true, false), at(true, true))
        .mapN(BinaryBoolTable(_, _, _, _))
    }
  }
}
