package dev.bosatsu

import cats.parse.{Parser => P}

object Operators {

  import Declaration.{ApplyOp, Literal, NonBinding}
  import Parser.Combinators

  private enum Angle derives CanEqual {
    case Plain, Leading, Trailing
  }

  final private case class Rule(level: Precedence, angle: Angle)

  // Weakest first. A spelling determines grouping even when the function
  // bound to it is local or imported under an alias.
  private enum Precedence derives CanEqual {
    case Unknown, Or, And, Comparison, BitOr, BitXor, BitAnd, Shift, Sum,
      Product, Power

    val plain = Rule(this, Angle.Plain)
    val leading = Rule(this, Angle.Leading)
    val trailing = Rule(this, Angle.Trailing)
  }

  private def base(op: String): Precedence = {
    import Precedence.*

    op match {
      case "||"                                  => Or
      case "&&"                                  => And
      case "<" | "<=" | ">" | ">=" | "==" | "!=" => Comparison
      case "===" | "=!=" | "/=" | "=/="          => Comparison
      case "|"                                   => BitOr
      case "^"                                   => BitXor
      case "&"                                   => BitAnd
      case "<<" | ">>"                           => Shift
      case "+" | "-"                             => Sum
      case "*" | "/" | "//" | "%"                => Product
      case "**"                                  => Power
      case _                                     => Unknown
    }
  }

  // Exact names (especially << and >>) win. Strip at most one decoration.
  // A full wrapper never counts as two one-sided angles.
  private def rule(op: String): Rule = {
    val exact = base(op)
    if (exact != Precedence.Unknown || op.length < 2) exact.plain
    else if (op == "<$>") Precedence.Product.plain
    else if (op.endsWith(".")) base(op.dropRight(1)).plain
    else if (
      (op.startsWith("<") && op.endsWith(">")) ||
      (op.startsWith("|") && op.endsWith("|"))
    ) base(op.substring(1, op.length - 1)).plain
    else if (op.startsWith("<")) base(op.drop(1)).leading
    else if (op.endsWith(">")) base(op.dropRight(1)).trailing
    else Precedence.Unknown.plain
  }

  private[bosatsu] def isPower(op: String): Boolean =
    rule(op).level == Precedence.Power

  private def bindsRight(first: Precedence, second: Precedence): Boolean = {
    import Precedence.*
    first != Unknown &&
    (first.ordinal < second.ordinal || (first == Power && second == Power))
  }

  private[bosatsu] enum Reason derives CanEqual {
    case Unrelated, ChainedComparison, ReversedAngles, ChainedPower,
      ChainedShift, ShiftArithmetic
  }

  private[bosatsu] enum Conflict {
    case Pair(first: ApplyOp, reason: Reason, second: ApplyOp)
    case NegativeBase(base: Literal)
  }

  // Powers, shifts and comparisons cannot chain. Other levels associate left.
  // Stop at the nearest one-sided angle so the scans never overlap.
  @annotation.tailrec
  private def reversedAngle(
      expr: NonBinding,
      level: Precedence
  ): Option[ApplyOp] =
    expr match {
      case op: ApplyOp =>
        val other = rule(op.op.asString)
        if (other.level != level) None
        else if (other.angle == Angle.Plain) reversedAngle(op.left, level)
        else Option.when(other.angle == Angle.Leading)(op)
      case _ => None
    }

  // Parentheses end an infix tree. Check both edges: a shift may have
  // arithmetic on either side, and power chains nest on the right.
  private[bosatsu] def conflicts(node: ApplyOp): List[Conflict] = {
    import Conflict.*
    import Precedence.*
    val here = rule(node.op.asString)
    val right = node.right match {
      case next: ApplyOp
          if here.level == Power && rule(next.op.asString).level == Power =>
        Pair(node, Reason.ChainedPower, next) :: Nil
      case next: ApplyOp if here.level == Shift =>
        // Only arithmetic binds tighter than a shift.
        Pair(node, Reason.ShiftArithmetic, next) :: Nil
      case _ => Nil
    }
    node.left match {
      case prev: ApplyOp =>
        val before = rule(prev.op.asString).level
        if (here.level == Unknown || before == Unknown) {
          if (prev.op == node.op) right
          else Pair(prev, Reason.Unrelated, node) :: right
        } else if (here.level == Comparison && before == Comparison)
          Pair(prev, Reason.ChainedComparison, node) :: right
        else if (here.level == Shift && before.ordinal > Shift.ordinal)
          Pair(prev, Reason.ShiftArithmetic, node) :: right
        else if (here.level == Shift && before == Shift)
          Pair(prev, Reason.ChainedShift, node) :: right
        else if (here.angle == Angle.Trailing)
          reversedAngle(prev, here.level) match {
            case Some(left) => Pair(left, Reason.ReversedAngles, node) :: right
            case None       => right
          }
        else right
      case base: Literal if here.level == Power && base.hasLeadingMinus =>
        NegativeBase(base) :: right
      case _ => right
    }
  }

  /** strings for operators allowed in single character operators (excludes =
    * and .)
    */
  val singleToks: List[String] =
    List("/", "%", "*", "-", "+", "<", ">", "!", "$", "&", "^", "|", "?", "~")
      .map(_.intern)

  private def from(strs: Iterable[String]): P[Unit] =
    P.stringIn(strs).void

  /** strings for operators allowed in single character operators includes
    * singleToks and . and =
    */
  val multiToks: List[String] =
    ".".intern :: singleToks ::: List("=".intern)

  val multiToksP: P[Unit] =
    from(multiToks)

  /** Here are a list of operators we allow
    */
  val operatorToken: P[String] = {
    val singles = from(singleToks)

    // write this in a way to avoid backtracking
    (((P.string("<-") | P.char('=') | P.string("->")) ~ multiToksP.rep).void |
      (singles ~ multiToksP.rep0).void |
      multiToksP.rep(min = 2).void).string
      .map(_.intern)
  }

  /** Keep a pending left operand for each operator until its entire right
    * operand is known. Each operator is pushed and reduced exactly once. For
    * unrelated operators and chained comparisons, reduce left so
    * SourceConverter can report the conflict and keep checking the program.
    */
  def infixOps1(p: P[NonBinding]): P[NonBinding => NonBinding] = {
    val opArg = operatorToken.region ~ (Parser.maybeSpacesAndLines.with1 *> p)
    P.repSep(opArg, min = 1, sep = Parser.maybeSpace).map { rest => first =>
      var pending = List.empty[(NonBinding, Region, String, Precedence)]
      var current = first

      def reduce(): Unit = {
        val (left, region, op, _) = pending.head
        pending = pending.tail
        current = ApplyOp(left, Identifier.Operator(op), current)(using region)
      }

      rest.toList.foreach { case ((region, op), right) =>
        val level = rule(op).level
        while (pending.nonEmpty && !bindsRight(pending.head._4, level))
          reduce()
        pending = (current, region, op, level) :: pending
        current = right
      }
      while (pending.nonEmpty) reduce()
      current
    }
  }
}
