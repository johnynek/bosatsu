package dev.bosatsu

import cats.parse.{Parser => P}

object Operators {

  import Declaration.{ApplyOp, NonBinding}
  import Parser.Combinators

  // Weakest first. A spelling determines grouping even when the function
  // bound to it is local or imported under an alias.
  private enum Precedence derives CanEqual {
    case Unknown, Or, And, Comparison, BitOr, BitXor, BitAnd, Shift, Sum,
      Product, Power
  }

  private def precedence(op: String): Precedence = {
    import Precedence.*

    // Strip exactly one decoration. This never changes the name we resolve.
    val base =
      if (op.endsWith(".")) op.dropRight(1)
      else if (
        op.length >= 3 &&
        ((op.startsWith("<") && op.endsWith(">")) ||
          (op.startsWith("|") && op.endsWith("|")))
      ) op.substring(1, op.length - 1)
      else op

    base match {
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

  private[bosatsu] enum Grouping derives CanEqual {
    case Left, Right, Unrelated, ChainedComparison
  }

  private[bosatsu] def grouping(first: String, second: String): Grouping = {
    import Precedence.*
    val a = precedence(first)
    val b = precedence(second)
    if (a == Unknown || b == Unknown)
      if (first == second) Grouping.Left else Grouping.Unrelated
    else if (a == Comparison && b == Comparison) Grouping.ChainedComparison
    else if (a.ordinal < b.ordinal || (a == Power && b == Power)) Grouping.Right
    else Grouping.Left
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
    * operand is known. Each operator is pushed and reduced exactly once.
    * For an unsupported pair, reduce left so SourceConverter can report the
    * conflict and continue checking the rest of the program.
    */
  def infixOps1(p: P[NonBinding]): P[NonBinding => NonBinding] = {
    val opArg = operatorToken.region ~ (Parser.maybeSpacesAndLines.with1 *> p)
    P.repSep(opArg, min = 1, sep = Parser.maybeSpace).map { rest => first =>
      var pending = List.empty[(NonBinding, Region, String)]
      var current = first

      def reduce(): Unit = {
        val (left, region, op) = pending.head
        pending = pending.tail
        current = ApplyOp(left, Identifier.Operator(op), current)(using region)
      }

      rest.toList.foreach { case ((region, op), right) =>
        while (pending.nonEmpty && grouping(pending.head._3, op) != Grouping.Right)
          reduce()
        pending = (current, region, op) :: pending
        current = right
      }
      while (pending.nonEmpty) reduce()
      current
    }
  }
}
