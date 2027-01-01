package dev.bosatsu.matchless

import dev.bosatsu.Identifier.{Bindable, Name, Synthetic, Backticked, Operator}

/** Local names survive as bare symbols in EDN and strings in JSON. User
  * names start with a lower-case letter, synthetic names with an underscore.
  * This also keeps both disjoint from %N, !N, slot-N and qualified globals.
  */
private[matchless] object LocalNames {
  private def lower(c: Char): Boolean = 'a' <= c && c <= 'z'

  private def simple(c: Char): Boolean =
    lower(c) || c == '_' || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9')

  private def literal(s: String): Boolean =
    s == "nil" || s == "true" || s == "false"

  def bare(s: String): Boolean =
    s.nonEmpty && !literal(s) && s != "_" && s.forall(simple)

  def direct(n: Bindable): Boolean = n match {
    case Name(s)      => bare(s) && lower(s.head)
    case Synthetic(s) => bare(s) && s.head == '_'
    case _            => false
  }

  private def clean(s: String): String =
    s.map(c => if (simple(c)) c else '_')

  // Only the preferred spelling. The binder supply reserves original names
  // throughout the definition before assigning any of these suggestions.
  def preferred(n: Bindable): Bindable = n match {
    case Operator(s) =>
      val parts = s.iterator.map {
        case '+' => "plus"
        case '-' => "minus"
        case '*' => "star"
        case '/' => "slash"
        case '%' => "percent"
        case '=' => "eq"
        case '<' => "lt"
        case '>' => "gt"
        case '!' => "bang"
        case '&' => "amp"
        case '|' => "bar"
        case '^' => "caret"
        case '?' => "question"
        case '~' => "tilde"
        case '.' => "dot"
        case '$' => "dollar"
        case c   => c.toInt.toString
      }
      Name(parts.mkString("op_", "_", ""))
    case Synthetic(s) =>
      val text = clean(s)
      if (text.length > 1 && text.head == '_') Synthetic(text)
      else Synthetic("_" + (if (text.isEmpty) "v" else text))
    case Name(s)       => userName(s)
    case Backticked(s) => userName(s)
  }

  private def userName(s: String): Name = {
    val text = clean(s)
    if (text.isEmpty) Name("v")
    else if (literal(text)) Name(text + "_")
    else if (lower(text.head)) Name(text)
    else if (text.head == '_') Name("v" + text)
    else Name("v_" + text)
  }
}
