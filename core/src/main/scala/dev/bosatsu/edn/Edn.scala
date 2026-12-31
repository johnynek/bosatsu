package dev.bosatsu.edn

import cats.Hash
import cats.parse.{Parser => P, Parser0 => P0}
import dev.bosatsu.Parser
import org.typelevel.paiges.{Doc, Document}
import scala.util.hashing.MurmurHash3

enum Edn {
  case ENil
  case EBool(value: Boolean)
  case EString(value: String)
  case ESymbol(value: String)
  case EKeyword(value: String)
  case EList(items: List[Edn])
  case EVector(items: List[Edn])
  case EMap(items: List[(Edn, Edn)])
}

object Edn {
  // Constructor and arity delimit a group in preorder. Compare and hash only
  // these headers and atom values, never the recursive case-class fields.
  private def preorder(root: Edn): Iterator[Edn] = new Iterator[Edn] {
    private var pending: List[Edn] = List(root)
    def hasNext: Boolean = pending.nonEmpty
    def next(): Edn = {
      val node = pending.head
      pending = pending.tail
      node match {
        case EList(xs)   => pending = xs ::: pending
        case EVector(xs) => pending = xs ::: pending
        case EMap(kvs)   =>
          kvs.reverseIterator.foreach { case (k, v) =>
            pending = k :: v :: pending
          }
        case _ => ()
      }
      node
    }
  }

  given Hash[Edn] with {
    def eqv(left: Edn, right: Edn): Boolean =
      preorder(left).corresponds(preorder(right)) {
        case (EList(xs), EList(ys))       => xs.length == ys.length
        case (EVector(xs), EVector(ys))   => xs.length == ys.length
        case (EMap(xs), EMap(ys))         => xs.length == ys.length
        case (EString(a), EString(b))     => a == b
        case (ESymbol(a), ESymbol(b))     => a == b
        case (EKeyword(a), EKeyword(b))   => a == b
        case (EBool(a), EBool(b))         => a == b
        case (_: ENil.type, _: ENil.type) => true
        case _                            => false
      }

    def hash(root: Edn): Int = {
      var h = MurmurHash3.seqSeed
      var count = 0
      preorder(root).foreach { node =>
        val field = node match {
          case EList(xs)    => xs.length
          case EVector(xs)  => xs.length
          case EMap(xs)     => xs.length
          case EString(s)   => Hash[String].hash(s)
          case ESymbol(s)   => Hash[String].hash(s)
          case EKeyword(s)  => Hash[String].hash(s)
          case EBool(value) => if (value) 1 else 0
          case _: ENil.type => 0
        }
        h = MurmurHash3.mix(MurmurHash3.mix(h, node.ordinal), field)
        count += 2
      }
      MurmurHash3.finalizeHash(h, count)
    }
  }

  private def isTerminator(c: Char): Boolean =
    c.isWhitespace ||
      c == ',' || c == '(' || c == ')' || c == '[' || c == ']' ||
      c == '{' || c == '}' || c == '"' || c == ';'

  private val ws0: P0[Unit] =
    P.charIn(" \n\r\t,").rep0.void

  private val token: P[String] =
    P.charsWhile(ch => !isTerminator(ch) && ch != ':')

  private val keyword: P[Edn] =
    (P.char(':') *> token).map(EKeyword(_))

  private val symbolOrConst: P[Edn] =
    token.map {
      case "nil"   => ENil
      case "true"  => EBool(true)
      case "false" => EBool(false)
      case other   => ESymbol(other)
    }

  private val str: P[Edn] =
    Parser.escapedString('"').map(EString(_))

  // A recursive Parser consumes the JVM/JS stack on long application spines.
  // Keep open delimiters and the reversed children of each group explicitly.
  private case class Frame(close: Char, rev: List[Edn])

  private val start: P[Either[Char, Edn]] =
    P.charIn("([{")
      .map(Left(_))
      .orElse(keyword.orElse(str).orElse(symbolOrConst).map(Right(_)))

  private val inside: P[Either[Char, Edn]] =
    ws0.with1 *> P.charIn(")]}").map(Left(_)).orElse(start)

  val parser: P[Edn] =
    P.tailRecM[List[Frame], Edn](Nil) { stack =>
      def push(value: Edn, frames: List[Frame]): Either[List[Frame], Edn] =
        frames match {
          case Nil                       => Right(value)
          case Frame(close, rev) :: tail =>
            Left(Frame(close, value :: rev) :: tail)
        }

      // At the root, leave a closing delimiter for the enclosing parser.
      // Consuming it before failing would commit a surrounding rep0 or orElse.
      val next = if (stack.isEmpty) start else inside
      next.mapFilter {
        case Right(atom) => Some(push(atom, stack))
        case Left('(')   => Some(Left(Frame(')', Nil) :: stack))
        case Left('[')   => Some(Left(Frame(']', Nil) :: stack))
        case Left('{')   => Some(Left(Frame('}', Nil) :: stack))
        case Left(close) =>
          stack match {
            case Frame(`close`, rev) :: tail =>
              close match {
                case ')' => Some(push(EList(rev.reverse), tail))
                case ']' => Some(push(EVector(rev.reverse), tail))
                case '}' if rev.length % 2 == 0 =>
                  val pairs = rev.reverse
                    .grouped(2)
                    .collect { case k :: v :: Nil =>
                      (k, v)
                    }
                    .toList
                  Some(push(EMap(pairs), tail))
                case _ => None
              }
            case _ => None
          }
      }
    }

  def parseAll(input: String): Either[P.Error, Edn] =
    (ws0.with1 *> parser <* ws0).parseAll(input)

  private def block(open: Char, close: Char, docs: List[Doc]): Doc =
    docs match {
      case Nil =>
        Doc.char(open) + Doc.char(close)
      case _ =>
        (Doc.char(open) + Doc.intercalate(Doc.line, docs) + Doc.char(close))
          .nested(2)
          .grouped
    }

  private def escapeEdnString(str: String): String = {
    val sb = new java.lang.StringBuilder(str.length)
    str.foreach {
      case '"'                            => sb.append("\\\"")
      case '\\'                           => sb.append("\\\\")
      case '\n'                           => sb.append("\\n")
      case '\r'                           => sb.append("\\r")
      case '\t'                           => sb.append("\\t")
      case '\b'                           => sb.append("\\b")
      case '\f'                           => sb.append("\\f")
      case c if Character.isISOControl(c) =>
        sb.append(f"\\u${c.toInt}%04x")
      case c =>
        sb.append(c)
    }
    sb.toString
  }

  private def renderString(str: String): Doc =
    Doc.char('"') + Doc.text(escapeEdnString(str)) + Doc.char('"')

  private[bosatsu] val MaxPrettyDepth = 20

  // Keep the same EDN forms at depth, without growing the call stack or
  // padding every line of a long application spine with its full indentation.
  private[bosatsu] def compact(edn: Edn): Doc = {
    val out = new java.lang.StringBuilder
    var pending: List[Edn | Char] = edn :: Nil

    def group(open: Char, close: Char, items: List[Edn]): Unit = {
      out.append(open)
      val reversed = items.reverseIterator
      pending = close :: pending
      if (reversed.hasNext) pending = reversed.next() :: pending
      while (reversed.hasNext) pending = reversed.next() :: ' ' :: pending
    }

    while (pending.nonEmpty) {
      val node = pending.head
      pending = pending.tail
      node match {
        case EList(items)   => group('(', ')', items)
        case EVector(items) => group('[', ']', items)
        case EMap(items)    =>
          group(
            '{',
            '}',
            items.flatMap { case (key, value) => key :: value :: Nil }
          )
        case c: Char   => out.append(c): Unit
        case atom: Edn => out.append(docOf(atom, 0).render(80)): Unit
      }
    }

    Doc.text(out.toString)
  }

  private def docOf(edn: Edn, depth: Int): Doc =
    edn match {
      case _: ENil.type    => Doc.text("nil")
      case EBool(true)     => Doc.text("true")
      case EBool(false)    => Doc.text("false")
      case EString(value)  => renderString(value)
      case ESymbol(value)  => Doc.text(value)
      case EKeyword(value) =>
        Doc.char(':') + Doc.text(value)
      case _ if depth >= MaxPrettyDepth =>
        compact(edn)
      case EList(items) =>
        block('(', ')', items.map(docOf(_, depth + 1)))
      case EVector(items) =>
        block('[', ']', items.map(docOf(_, depth + 1)))
      case EMap(items) =>
        val docs = items.map { case (k, v) =>
          docOf(k, depth + 1) + Doc.space + docOf(v, depth + 1)
        }
        block('{', '}', docs)
    }

  given documentEdn: Document[Edn] =
    Document.instance(docOf(_, 0))

  def toDoc(edn: Edn): Doc =
    Document[Edn].document(edn)
}
