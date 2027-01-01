package dev.bosatsu.matchless

import dev.bosatsu.Identifier.{Bindable, Name, Synthetic, Backticked, Operator}
import dev.bosatsu.codegen.Idents

/** Reversible on Bindable identity. A backticked use of x and an ordinary
  * x denote the same name. A synthetic with the same text is distinct.
  * The three prefixes reserve space for operators, quoted names and
  * synthetics without changing common names such as op_plus or _tmp.
  */
private[matchless] object LocalNames {
  private val op = "op__"
  private val quoted = "q__"
  private val synthetic = "__"

  private val words = Map(
    '+' -> "plus", '-' -> "minus", '*' -> "star", '/' -> "slash",
    '%' -> "percent", '=' -> "eq", '<' -> "lt", '>' -> "gt",
    '!' -> "bang", '&' -> "amp", '|' -> "bar", '^' -> "caret",
    '?' -> "question", '~' -> "tilde", '.' -> "dot", '$' -> "dollar"
  )
  private val characters = words.map(_.swap)

  private def lower(c: Char): Boolean = 'a' <= c && c <= 'z'

  def bare(s: String): Boolean =
    s.nonEmpty && s != "nil" && s != "true" && s != "false" && s != "_" &&
      s.forall(c => lower(c) || c == '_' || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9'))

  private def plain(s: String): Boolean =
    bare(s) && lower(s.head) && !s.startsWith(op) && !s.startsWith(quoted)

  /** Encode exactly once, from source names to Matchless keys. A source
    * name that looks like an encoded key must itself be escaped.
    */
  def encode(n: Bindable): Bindable = replacement(n).getOrElse(n)

  // None means even the spelling is unchanged. In particular, a backticked
  // x needs a replacement although it compares equal to the plain name x.
  def replacement(n: Bindable): Option[Bindable] = n match {
    case Name(s) if plain(s) => None
    case Synthetic(s) =>
      if (bare(s) && s.head == '_' && !s.startsWith(synthetic)) None
      else Some(Synthetic(Idents.escape(synthetic, s)))
    case _ =>
      val s = n.asString
      if (plain(s)) Some(Name(s))
      else if (s.nonEmpty && s.forall(words.contains))
        Some(Name(s.iterator.map(words).mkString(op, "_", "")))
      else Some(Name(Idents.escape(quoted, s)))
  }

  /** Recover the source identity before any suffixes for shadowing.
    * Re-encoding rejects malformed escapes and noncanonical aliases.
    */
  def decode(key: Bindable): Option[Bindable] = {
    val result = key match {
      case Name(s) if s.startsWith(op) =>
        val tokens = s.drop(op.length).split('_')
        Option.when(tokens.forall(characters.contains)) {
          Operator(tokens.iterator.map(characters).mkString)
        }
      case Name(s) if s.startsWith(quoted) =>
        Idents.unescape(quoted, s).map(Backticked(_))
      case Synthetic(s) if s.startsWith(synthetic) =>
        Idents.unescape(synthetic, s).map(Synthetic(_))
      case _: Name | _: Synthetic => Some(key)
      case _ => None
    }
    result.filter(encode(_) == key)
  }
}
