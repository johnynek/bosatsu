package dev.bosatsu.matchless

import cats.{Hash, Order, Show}
import cats.kernel.instances.string.catsKernelStdOrderForString
import dev.bosatsu.Identifier
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.codegen.Idents

/** The same string is used for equality, lookup and serialization.
  * Source spellings are resolved once, before Matchless transformations.
  */
opaque type Name = String

object Name {
  given CanEqual[Name, Name] = CanEqual.derived
  given Ordering[Name] = Ordering.String
  given (Order[Name] & Hash[Name]) = catsKernelStdOrderForString
  given Show[Name] = Show.show(_.asString)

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

  private def bare(s: String): Boolean =
    s.nonEmpty && s != "nil" && s != "true" && s != "false" && s != "_" &&
      s.forall(c => lower(c) || c == '_' || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9'))

  /** Read a Matchless key verbatim, including fresh suffixes. */
  def parse(s: String): Option[Name] =
    Option.when(bare(s) && (lower(s.head) || s.head == '_'))(s)

  /** Equivalent source names share a key. Synthetic names occupy a
    * separate namespace. Escape prefix lookalikes to keep this injective.
    */
  def fromBindable(b: Bindable): Name = {
    val s = b.asString
    b match {
      case Identifier.Synthetic(_) =>
        if (bare(s) && s.head == '_' && !s.startsWith(synthetic)) s
        else Idents.escape(synthetic, s)
      case _ =>
        if (bare(s) && lower(s.head) && !s.startsWith(op) && !s.startsWith(quoted)) s
        else if (s.nonEmpty && s.forall(words.contains))
          s.iterator.map(words).mkString(op, "_", "")
        else Idents.escape(quoted, s)
    }
  }

  /** Inverse of fromBindable on source identity. Fresh local names need
    * not have a source identity. Reject noncanonical encodings.
    */
  def decode(key: Name): Option[Bindable] = {
    val result =
      if (key.startsWith(op)) {
        val tokens = key.drop(op.length).split('_')
        Option.when(tokens.forall(characters.contains)) {
          Identifier.Operator(tokens.iterator.map(characters).mkString)
        }
      } else if (key.startsWith(quoted))
        Idents.unescape(quoted, key).map(Identifier.Backticked(_))
      else if (key.startsWith(synthetic))
        Idents.unescape(synthetic, key).map(Identifier.Synthetic(_))
      else if (key.head == '_') Some(Identifier.Synthetic(key))
      else Some(Identifier.Name(key))
    result.filter(fromBindable(_) == key)
  }

  extension (name: Name) {
    def asString: String = name

    private[matchless] def withSuffix(index: Long): Name =
      name + "_" + java.lang.Long.toUnsignedString(index)
  }
}
