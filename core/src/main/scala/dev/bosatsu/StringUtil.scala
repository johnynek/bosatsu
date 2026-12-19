package dev.bosatsu

import cats.parse.{Parser0 => P0, Parser => P, Accumulator, Appender}

abstract class GenericStringUtil {
  protected def decodeTable: Map[Char, Char]
  protected def allowEscapedNewlineContinuation: Boolean = false

  private val encodeTable = decodeTable.iterator.map { case (v, k) =>
    (k, s"\\$v")
  }.toMap

  private val nonPrintEscape: Array[String] =
    (0 until 32).map { c =>
      val strHex = c.toHexString
      val strPad = List.fill(4 - strHex.length)('0').mkString
      s"\\u$strPad$strHex"
    }.toArray

  /** Whether a \u escape of a high surrogate followed by a \u escape of a
    * low surrogate is one code point. JSON writes a code point above 0xFFFF
    * as such a UTF-16 pair. Bosatsu strings are sequences of Unicode scalar
    * values, and Bosatsu writes such a code point as one \U escape, so in
    * Bosatsu any escape of a surrogate is an error. Either way a lone
    * surrogate is never a character: on the JVM two lone surrogates in a row
    * would merge into one code point. This is a def, not a val, because
    * escapedToken reads it while this class is constructed.
    */
  protected def combineSurrogateEscapes: Boolean = false

  val escapedToken: P[Int] = {
    def parseIntStr(p: P[Any], base: Int): P[Int] =
      p.string.map(java.lang.Integer.parseInt(_, base))

    // 8 hex digits can exceed Int.MaxValue
    def parseLongStr(p: P[Any], base: Int): P[Long] =
      p.string.map(java.lang.Long.parseLong(_, base))

    val notScalar: P[Unit => Int] =
      P.failWith(
        "a \\u or \\U escape must be a Unicode scalar value: at most 10FFFF and not a surrogate (D800 to DFFF)"
      )

    def scalarValue(p: P[Long]): P[Int] =
      P.select(p.map { cp =>
        if (GenericStringUtil.isScalarValue(cp)) Right(cp.toInt)
        else Left(())
      })(notScalar)

    val escapes = P.charIn(decodeTable.keys.toSeq).map(decodeTable(_).toInt)

    val oct = P.charIn('0' to '7')
    val octP = P.char('o') *> parseIntStr(oct ~ oct, 8)

    val hex = P.charIn(('0' to '9') ++ ('a' to 'f') ++ ('A' to 'F'))
    val hex2 = hex ~ hex
    val hexP = P.char('x') *> parseIntStr(hex2, 16)

    val hex4 = hex2 ~ hex2
    val hex4Long = parseLongStr(hex4, 16)
    val u4Value: P[Long] =
      if (combineSurrogateEscapes) {
        val lowEscape: P[Long => Long] =
          (P.string("\\u") *> hex4Long.filter(GenericStringUtil.isLowSurrogate))
            .map { low => high => GenericStringUtil.combineSurrogates(high, low) }
        P.select(hex4Long.map { cp =>
          if (GenericStringUtil.isHighSurrogate(cp)) Left(cp) else Right(cp)
        })(lowEscape)
      } else hex4Long
    val u4 = P.char('u') *> scalarValue(u4Value)
    val hex8 = hex4 ~ hex4
    val u8 = P.char('U') *> scalarValue(parseLongStr(hex8, 16))

    // do the oneOf in a guess order of likelihood
    val after = P.oneOf(escapes :: u4 :: hexP :: u8 :: octP :: Nil)
    P.char('\\') *> after
  }

  val utf16Codepoint: P[Int] = {
    // see: https://en.wikipedia.org/wiki/UTF-16
    // A high surrogate must be followed by a low one, and the pair is one
    // code point. A low surrogate on its own is not a character.
    val first = P
      .charWhere(c => !GenericStringUtil.isLowSurrogate(c.toLong))
      .map { c =>
        val ci = c.toInt
        if (GenericStringUtil.isHighSurrogate(ci.toLong)) Left(ci)
        else Right(ci)
      }

    val second: P[Int => Int] =
      P.charWhere(c => GenericStringUtil.isLowSurrogate(c.toLong)).map { low =>
        { high =>
          GenericStringUtil.combineSurrogates(high.toLong, low.toLong).toInt
        }
      }

    P.select(first)(second)
  }

  private class CodePointAppender extends Appender[Int, String] {
    private val builder = new java.lang.StringBuilder

    def append(item: Int): this.type = {
      builder.appendCodePoint(item): Unit
      this
    }
    final def finish(): String = builder.toString
  }

  val codePointAccumulator: Accumulator[Int, String] =
    new Accumulator[Int, String] {
      def newAppender(first: Int): Appender[Int, String] =
        new CodePointAppender().append(first)
    }

  // A continuation produces no character. Use a value outside the range of
  // Unicode scalar values so no parsed character can be mistaken for one.
  private val lineContinuation = -1

  private val continuedCodePointAccumulator: Accumulator[Int, String] =
    new Accumulator[Int, String] {
      def newAppender(first: Int): Appender[Int, String] = {
        val appender = new CodePointAppender {
          override def append(item: Int): this.type =
            if (item == lineContinuation) this else super.append(item)
        }
        appender.append(first)
      }
    }

  /** String content without the delimiter
    */
  def undelimitedString1(endP: P[Unit]): P[String] = {
    val escapedOrLiteral =
      escapedToken.orElse((!endP).with1 *> utf16Codepoint)

    if (allowEscapedNewlineContinuation) {
      val continuation =
        (P.char('\\').soft ~ P.char('\n')).as(lineContinuation)
      continuation
        .orElse(escapedOrLiteral)
        .repAs(using continuedCodePointAccumulator)
    } else escapedOrLiteral.repAs(using codePointAccumulator)
  }

  def codepoint(startP: P[Any], endP: P[Any]): P[Int] =
    startP *>
      escapedToken.orElse((!endP).with1 *> utf16Codepoint) <*
      endP

  def escapedString(q: Char): P[String] = {
    val end: P[Unit] = P.char(q)
    end *> undelimitedString1(end).orElse(P.pure("")) <* end
  }

  def interpolatedString[A, B](
      quoteChar: Char,
      istart: P[A => B],
      interp: P0[A],
      iend: P[Unit]
  ): P[List[Either[B, (Region, String)]]] = {
    val strQuote = P.char(quoteChar)

    val strLit: P[String] = undelimitedString1(strQuote.orElse(istart.void))
    val notStr: P[B] = (istart ~ interp ~ iend).map { case ((fn, a), _) =>
      fn(a)
    }

    val either: P[Either[B, (Region, String)]] =
      ((P.index.with1 ~ strLit ~ P.index)
        .map { case ((s, str), l) => Right((Region(s, l), str)) })
        .orElse(notStr.map(Left(_)))

    (strQuote ~ either.rep0 ~ strQuote).map { case ((_, lst), _) => lst }
  }

  def escape(quoteChar: Char, str: String): String = {
    // We can ignore escaping the opposite character used for the string
    // x isn't escaped anyway and is kind of a hack here
    val ignoreEscape =
      if (quoteChar == '\'') '"' else if (quoteChar == '"') '\'' else 'x'
    str.flatMap { c =>
      if (c == ignoreEscape) c.toString
      else
        encodeTable.get(c) match {
          case None =>
            if (c < ' ') nonPrintEscape(c.toInt)
            else c.toString
          case Some(esc) => esc
        }
    }
  }

  def unescape(str: String): Either[Int, String] = {
    val sb = new java.lang.StringBuilder
    // a \u or \U escape (codePoint) must name a Unicode scalar value,
    // as escapedToken requires
    def decodeNum(idx: Int, size: Int, base: Int, codePoint: Boolean): Int = {
      val end = idx + size
      if (end <= str.length) {
        val numStr = str.substring(idx, end)
        val asLong =
          try java.lang.Long.parseLong(numStr, base)
          catch { case _: NumberFormatException => -1L }
        if (asLong < 0L) ~idx
        else if (!codePoint) {
          sb.append(asLong.toChar)
          end
        } else if (GenericStringUtil.isScalarValue(asLong)) {
          sb.appendCodePoint(asLong.toInt)
          end
        } else ~idx
      } else ~(str.length)
    }
    @annotation.tailrec
    def loop(idx: Int): Int =
      if (idx >= str.length) {
        // done
        idx
      } else if (idx < 0) {
        // error from decodeNum
        idx
      } else {
        val c0 = str.charAt(idx)
        if (c0 != '\\') {
          sb.append(c0)
          loop(idx + 1)
        } else {
          // str(idx) == \
          val nextIdx = idx + 1
          if (nextIdx >= str.length) {
            // error we expect there to be a character after \
            ~idx
          } else {
            val c = str.charAt(nextIdx)
            decodeTable.get(c) match {
              case Some(d) =>
                sb.append(d)
                loop(idx + 2)
              case None =>
                c match {
                  case 'o'   => loop(decodeNum(idx + 2, 2, 8, codePoint = false))
                  case 'x'   => loop(decodeNum(idx + 2, 2, 16, codePoint = false))
                  case 'u'   => loop(decodeNum(idx + 2, 4, 16, codePoint = true))
                  case 'U'   => loop(decodeNum(idx + 2, 8, 16, codePoint = true))
                  case other =>
                    // \c is interpretted as just \c, if the character isn't escaped
                    sb.append('\\')
                    sb.append(other)
                    loop(idx + 2)
                }
            }
          }
        }
      }

    val res = loop(0)
    if (res < 0) Left(~res)
    else Right(sb.toString)
  }
}

object GenericStringUtil {
  def isHighSurrogate(cp: Long): Boolean =
    (0xd800L <= cp) && (cp <= 0xdbffL)

  def isLowSurrogate(cp: Long): Boolean =
    (0xdc00L <= cp) && (cp <= 0xdfffL)

  // the code points a Bosatsu Char or String may hold
  def isScalarValue(cp: Long): Boolean =
    (0L <= cp) && (cp <= 0x10ffffL) && !((0xd800L <= cp) && (cp <= 0xdfffL))

  def combineSurrogates(high: Long, low: Long): Long =
    ((high - 0xd800L) * 0x400L) + (low - 0xdc00L) + 0x10000L
}

object StringUtil extends GenericStringUtil {
  override protected val allowEscapedNewlineContinuation: Boolean = true
  // Here are the rules for escaping in python/bosatsu
  lazy val decodeTable: Map[Char, Char] =
    Map(
      ('\\', '\\'),
      ('\'', '\''),
      ('\"', '\"'),
      ('$', '$'), // for interpolation
      ('`', '`'),
      ('a', 7.toChar), // bell
      ('b', 8.toChar), // backspace
      ('f', 12.toChar), // form-feed
      ('n', '\n'),
      ('r', '\r'),
      ('t', '\t'),
      ('v', 11.toChar)
    ) // vertical tab

  def codePoints(s: String): List[Int] = {
    // .codePoints isn't available in scalajs
    var idx = 0
    val bldr = List.newBuilder[Int]
    while (idx < s.length) {
      val cp = s.codePointAt(idx)
      idx += Character.charCount(cp)
      bldr += cp
    }

    bldr.result()
  }

  // Bosatsu string/char ordering is by Unicode scalar value, not host UTF-16 code unit order.
  def codePointCompare(left: String, right: String): Int = {
    var leftIdx = 0
    var rightIdx = 0
    val leftLen = left.length
    val rightLen = right.length

    while ((leftIdx < leftLen) && (rightIdx < rightLen)) {
      val leftCp = left.codePointAt(leftIdx)
      val rightCp = right.codePointAt(rightIdx)
      if (leftCp != rightCp) {
        return java.lang.Integer.compare(leftCp, rightCp)
      }
      leftIdx += Character.charCount(leftCp)
      rightIdx += Character.charCount(rightCp)
    }

    if (leftIdx < leftLen) 1
    else if (rightIdx < rightLen) -1
    else 0
  }

  /** The least string above every string that starts with `prefix`, in
    * codePointCompare order, or None when `prefix` is empty or all U+10FFFF,
    * since no string is above those. It drops the trailing U+10FFFF code
    * points of `prefix`, then replaces the last code point left with the next
    * scalar value.
    *
    * So, for a bound `upper`, a string s starts with `prefix` exactly when
    * prefix <= s < upper. If prefix <= s and s does not start with `prefix`,
    * s first differs from `prefix` at a code point that is greater. That is
    * not a dropped U+10FFFF, and if it comes before the replaced code point
    * then s > upper. If it is the replaced code point, it is at least the next
    * scalar value, so s >= upper.
    */
  def prefixUpperBound(prefix: String): Option[String] =
    codePoints(prefix).reverse.dropWhile(_ == Character.MAX_CODE_POINT) match {
      case Nil             => None
      case last :: initRev =>
        // surrogates are not scalar values, so a String never holds one
        val next = if (last == 0xd7ff) 0xe000 else last + 1
        Some(fromCodePoints((next :: initRev).reverse))
    }

  def fromCodePoints(it: Iterable[Int]): String = {
    val bldr = new java.lang.StringBuilder
    it.foreach(bldr.appendCodePoint(_))
    bldr.toString
  }
}

object JsonStringUtil extends GenericStringUtil {
  override protected def combineSurrogateEscapes: Boolean = true
  // Here are the rules for escaping in json
  lazy val decodeTable: Map[Char, Char] =
    Map(
      ('\\', '\\'),
      ('\'', '\''),
      ('\"', '\"'),
      ('b', 8.toChar), // backspace
      ('f', 12.toChar), // form-feed
      ('n', '\n'),
      ('r', '\r'),
      ('t', '\t')
    )
}
