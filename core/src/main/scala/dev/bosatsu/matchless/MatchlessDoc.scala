package dev.bosatsu.matchless

import dev.bosatsu.edn.Edn
import org.typelevel.paiges.Doc

/** Layout for both a standalone Matchless form and the enclosing show report.
  * Operate on the encoded data so changing the width can only change
  * whitespace.
  */
private[bosatsu] object MatchlessDoc {
  import Edn.*

  def apply(edn: Edn): Doc = loop(edn, 0)

  // Align subsequent entries with the first one just inside the bracket.
  private def delimited(open: Char, body: Doc, close: Char): Doc =
    Doc.char(open) + body.aligned + Doc.char(close)

  private def vector(items: List[Doc]): Doc =
    delimited('[', Doc.intercalate(Doc.line, items).grouped, ']')

  private def pair(key: Doc, value: Doc): Doc =
    (key + (Doc.line + value).nested(2)).grouped

  // Break all the clauses together, while allowing each to fit on one line.
  private def form(header: Doc, clauses: List[Doc]): Doc = {
    val body =
      if (clauses.isEmpty) Doc.empty
      else (Doc.line + Doc.intercalate(Doc.line, clauses)).nested(2)
    (Doc.char('(') + header + body + Doc.char(')')).grouped
  }

  private def loop(edn: Edn, depth: Int): Doc = {
    def child(e: Edn): Doc = loop(e, depth + 1)
    def header(op: Edn, arg: Edn): Doc =
      child(op) + Doc.space + child(arg).aligned

    def signature(prefix: Doc, rest: List[Edn]): Doc = rest match {
      case (captures: EMap) :: body :: Nil =>
        form(pair(prefix, child(captures)), List(child(body)))
      case _ => form(prefix, rest.map(child))
    }

    def pairs(items: List[Edn], keepTag: Boolean = false): List[Doc] =
      items
        .grouped(2)
        .map {
          // Short integer case tags stay next to the first line of their arm.
          case key :: value :: Nil if keepTag => header(key, value)
          case key :: value :: Nil            => pair(child(key), child(value))
          case last => Doc.intercalate(Doc.space, last.map(child))
        }
        .toList

    edn match {
      case _ if depth >= Edn.MaxPrettyDepth => Edn.compact(edn)
      case EList(
            (op @ ESymbol(
              "show" | "package" | "bundle"
            )) :: (key: EKeyword) :: value :: fields
          ) =>
        form(header(op, key) + Doc.space + child(value), pairs(fields))
      case EList((op @ ESymbol("origin")) :: key :: fields) =>
        form(header(op, key), pairs(fields))
      case EList((op @ ESymbol("let")) :: EVector(bindings) :: body) =>
        form(child(op) + Doc.space + vector(pairs(bindings)), body.map(child))
      case EList((op @ ESymbol("fn")) :: (params: EVector) :: rest) =>
        signature(header(op, params), rest)
      case EList((op @ ESymbol("fn")) :: name :: (params: EVector) :: rest) =>
        signature(header(op, name) + Doc.space + child(params), rest)
      case EList((op @ ESymbol("case")) :: selector :: arms) =>
        form(header(op, selector), pairs(arms, keepTag = true))
      case EList((op @ ESymbol("cond")) :: arms) =>
        form(child(op), pairs(arms))
      case EList(
            (op @ ESymbol(
              "def" | "import" | "if" | "when" | "when-not" | "while" |
              "let-mut" | "with-origins" | "set!"
            )) :: arg :: rest
          ) =>
        form(header(op, arg), rest.map(child))
      case EList(head :: tail) =>
        form(child(head).aligned, tail.map(child))
      case EVector(items) if items.forall {
            case _: ESymbol | _: EString => true
            case _                       => false
          } =>
        delimited('[', Doc.fill(Doc.line, items.map(child)), ']')
      case EVector(items) => vector(items.map(child))
      case EMap(items)    =>
        val fields = items.map((key, value) => pair(child(key), child(value)))
        delimited('{', Doc.intercalate(Doc.line, fields).grouped, '}')
      case other => Edn.toDoc(other)
    }
  }
}
