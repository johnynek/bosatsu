package dev.bosatsu.smt

import cats.implicits._
import scala.collection.immutable.SortedMap

import SmtExpr.*

/** The four results of a binary Boolean function, in input order FF, FT, TF,
  * TT. Emit a conjunction when only one input pair can make it true, so that a
  * hit gives both facts directly.
  */
final private[bosatsu] case class BinaryBoolTable(
    ff: Boolean,
    ft: Boolean,
    tf: Boolean,
    tt: Boolean
) derives CanEqual {
  // Select the builder once. Each call only supplies the new operands,
  // using each at most once.
  val apply: (BoolExpr, BoolExpr) => BoolExpr =
    (ff, ft, tf, tt) match {
      case (false, false, false, false) => (_, _) => BoolConst.False
      case (false, false, false, true) => (a, b) => if (a == b) a else And(a, b)
      case (false, false, true, false) => (a, b) => And(a, Not(b))
      case (false, false, true, true)  => (a, _) => a
      case (false, true, false, false) => (a, b) => And(Not(a), b)
      case (false, true, false, true)  => (_, b) => b
      case (false, true, true, false)  => (a, b) => Xor(a, b)
      case (false, true, true, true)   => (a, b) => if (a == b) a else Or(a, b)
      case (true, false, false, false) => (a, b) => And(Not(a), Not(b))
      case (true, false, false, true)  => (a, b) => EqBool(a, b)
      case (true, false, true, false)  => (_, b) => Not(b)
      case (true, false, true, true)   => (a, b) => Or(a, Not(b))
      case (true, true, false, false)  => (a, _) => Not(a)
      case (true, true, false, true)   => (a, b) => Or(Not(a), b)
      case (true, true, true, false)   => (a, b) => Or(Not(a), Not(b))
      case (true, true, true, true)    => (_, _) => BoolConst.True
    }
}

private[bosatsu] object BinaryBoolTable {
  val and = BinaryBoolTable(false, false, false, true)
  val or = BinaryBoolTable(false, true, true, true)
  val xor = BinaryBoolTable(false, true, true, false)
  val implies = BinaryBoolTable(true, true, false, true)

  def fromExpr(a: String, b: String, body: BoolExpr): Option[BinaryBoolTable] =
    // evalBool defaults missing variables to false or zero. Never sample a
    // captured value or an opaque operation that way: it could turn
    // flag || (a && b) into a conjunction when flag is actually true.
    if (SmtScriptScope.undeclaredVars(List(body), Set(a, b)).nonEmpty) None
    else {
      def at(x: Boolean, y: Boolean): Option[Boolean] =
        IntDecide.evalBool(
          body,
          IntDecide.Model(SortedMap.empty, SortedMap(a -> x, b -> y))
        )

      (at(false, false), at(false, true), at(true, false), at(true, true))
        .mapN(BinaryBoolTable(_, _, _, _))
    }
}
