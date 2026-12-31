package dev.bosatsu

import org.typelevel.paiges.{Document, Doc}
import java.math.BigInteger
import cats.parse.{Parser0 => P0, Parser => P}
import cats.Eq

import Parser.escape

sealed abstract class Lit {
  def repr: String =
    this match {
      case Lit.Integer(i) => i.toString
      case Lit.Int64(i)   => s"${i}i64"
      case c @ Lit.Chr(_) =>
        ".'" + escape('\'', c.asStr) + "'"
      case Lit.Str(s)     => "\"" + escape('"', s) + "\""
      case f: Lit.Float64 =>
        Lit.Float64.toLiteralString(f)
    }

  def unboxToAny: Any
}
object Lit {
  // Two literals are equal when they are the same value, so either can
  // replace the other in any expression. For Float64 that means the same
  // bits: -0.0 and 0.0 differ, since divf(1.0, -0.0) is -∞, and so do NaNs
  // with different payloads, which float64_bits_to_Int can see. Passes that
  // share or merge expressions rely on this, through this instance, ==,
  // hashCode or litOrdering, which all agree; pattern matching uses
  // semanticEquals instead.
  implicit val eqLit: Eq[Lit] =
    Eq.instance {
      case (Integer(a), Integer(b)) => a == b
      case (Int64(a), Int64(b))     => a == b
      case (Str(a), Str(b))         => a == b
      case (Chr(a), Chr(b))         => a == b
      case (a: Float64, b: Float64) => a.toRawLongBits == b.toRawLongBits
      case _                        => false
    }

  /** Bosatsu's runtime equality on literals: whether a value equal to `a`
    * matches the literal pattern `b`. It agrees with eqLit except on Float64,
    * where -0.0 equals 0.0 and every NaN equals every NaN, as in eq_Float64.
    * Use it to decide pattern matches and pattern overlap, never to decide that
    * two expressions are interchangeable.
    */
  def semanticEquals(a: Lit, b: Lit): Boolean =
    (a, b) match {
      case (fa: Float64, fb: Float64) => Float64.semanticEquals(fa, fb)
      case _                          => eqLit.eqv(a, b)
    }

  case class Integer(toBigInteger: BigInteger) extends Lit {
    def unboxToAny: Any = toBigInteger
  }

  object Integer {
    private val INT_MAX_CACHE = 1023
    private val INT_MIN_CACHE = -1024
    private val cache: Array[Integer] =
      (INT_MIN_CACHE to INT_MAX_CACHE).map { i =>
        new Integer(BigInteger.valueOf(i.toLong))
      }.toArray

    def apply(bi: BigInteger): Integer = {
      val i = bi.intValue
      if ((INT_MIN_CACHE <= i) && (i <= INT_MAX_CACHE)) {
        val int = cache(i - INT_MIN_CACHE)
        if (bi == int.toBigInteger) int
        else new Integer(bi)
      } else new Integer(bi)
    }

    def apply(l: Long): Integer =
      if ((INT_MIN_CACHE <= l) && (l <= INT_MAX_CACHE)) {
        cache(l.toInt - INT_MIN_CACHE)
      } else new Integer(BigInteger.valueOf(l))
  }

  final case class Int64(toLong: Long) extends Lit {
    def unboxToAny: Any = toLong
  }

  // Means this lit could be the result of a string match
  sealed abstract class StringMatchResult extends Lit {
    def asStr: String
  }
  case class Str(toStr: String) extends StringMatchResult {
    def unboxToAny: Any = toStr
    def asStr = toStr
  }
  case class Chr(asStr: String) extends StringMatchResult {
    def toCodePoint: Int = asStr.codePointAt(0)
    def unboxToAny: Any = asStr
  }
  // equals and hashCode are the case class's, on the raw bits (see eqLit)
  final case class Float64 private (toRawLongBits: Long) extends Lit {
    def toDouble: Double = java.lang.Double.longBitsToDouble(toRawLongBits)
    def unboxToAny: Any = java.lang.Double.valueOf(toDouble)
  }
  object Float64 {
    def semanticEquals(a: Float64, b: Float64): Boolean = {
      val ad = a.toDouble
      val bd = b.toDouble
      // runtime Float64 equality, as eq_Float64 and literal patterns use
      // it: -0.0 == 0.0 and NaN == NaN (see Lit.semanticEquals)
      (ad == bd) || (java.lang.Double.isNaN(ad) && java.lang.Double.isNaN(bd))
    }

    private val NegZeroBits: Long =
      java.lang.Double.doubleToRawLongBits(-0.0d)

    private def finiteLiteralString(bits: Long, d: Double): String =
      if (bits == NegZeroBits) "-0.0"
      else {
        val raw = java.lang.Double.toString(d)
        if (
          raw.indexOf('.') >= 0 || raw
            .indexOf('e') >= 0 || raw.indexOf('E') >= 0
        ) raw
        else raw + ".0"
      }

    def fromDouble(d: Double): Float64 =
      Float64(java.lang.Double.doubleToRawLongBits(d))

    def fromRawLongBits(bits: Long): Float64 =
      Float64(bits)

    // This is the canonical Bosatsu source literal rendering used by repr/document.
    // Keep this aligned with float64Parser.
    def toLiteralString(f: Float64): String = {
      val bits = f.toRawLongBits
      val d = f.toDouble
      if (java.lang.Double.isNaN(d)) ".NaN"
      else if (d == java.lang.Double.POSITIVE_INFINITY) "\u221E"
      else if (d == java.lang.Double.NEGATIVE_INFINITY) "-\u221E"
      else finiteLiteralString(bits, d)
    }
  }
  object Chr {
    private def build(cp: Int): Chr =
      Chr((new java.lang.StringBuilder).appendCodePoint(cp).toString)

    private val cache: Array[Chr] =
      (0 until 256).map(build).toArray

    /** @throws IllegalArgumentException
      *   on a bad codepoint
      */
    def fromCodePoint(cp: Int): Chr =
      if ((0 <= cp) && (cp < 256)) cache(cp)
      else build(cp)
  }

  val EmptyStr: Str = Str("")

  def fromInt(i: Int): Lit = Integer(i.toLong)

  def fromChar(c: Char): Lit =
    if (0xd800 <= c && c < 0xe000)
      throw new IllegalArgumentException(
        s"utf-16 character int=${c.toInt} is not a valid single codepoint"
      )
    else Chr.fromCodePoint(c.toInt)

  def fromCodePoint(cp: Int): Lit = Chr.fromCodePoint(cp)

  def apply(i: Long): Lit = Integer(i)
  def apply(bi: BigInteger): Lit = Integer(bi)
  def apply(str: String): Lit = Str(str)

  // Parse the sign before checking the range, including -2^63. Nondecimal
  // literals can also spell a whole word, e.g. 0xffff_ffff_ffff_ffffi64.
  val integerParser: P[Lit] =
    (Parser.integerWithBase ~ P.string("i64").?).flatMap {
      case ((n, _), None)       => P.pure(Integer(n))
      case ((n, base), Some(_)) =>
        if (
          n.bitLength <= 63 || (base != 10 && n.signum >= 0 && n.bitLength <= 64)
        )
          P.pure(Int64(n.longValue))
        else P.failWith("Int64 literal out of range")
    }

  private val float64TrailingDotEnd: P0[Unit] =
    P.not(P.charIn("abcdefghijklmnopqrstuvwxyz`(")).void

  private val digit: P[Char] = P.charIn('0' to '9')
  private val digits: P[String] = digit.rep.string
  private val digitPart: P[String] =
    (digits ~ (P.char('_') ~ digits).rep0).string
  private val exponentPart: P[String] =
    (P.charIn("eE") ~ P.charIn("+-").?.string ~ digitPart).string

  // This accepts python-style decimal float syntax plus optional leading sign.
  private val float64StringParser: P[String] = {
    val nanLiteral = P.string(".NaN").as("NaN")
    val leadingDot = (P.char('.') ~ digitPart ~ exponentPart.?).string
    val dotTail =
      (P.char('.') ~ (
        (digitPart ~ exponentPart.?).string
          .orElse(exponentPart)
          .orElse(P.pure("") <* float64TrailingDotEnd)
      )).string
    val digitStartBody = (digitPart ~ (dotTail.orElse(exponentPart))).string
    val body = leadingDot.orElse(digitStartBody)

    val infinity = P.char('\u221E').as("Infinity")
    val signed = (P.charIn("+-") ~ (infinity.orElse(body))).map {
      case ('-', "Infinity") => "-Infinity"
      case ('+', "Infinity") => "Infinity"
      case (sign, value)     => sign.toString + value
    }

    nanLiteral.orElse(signed).orElse(infinity).orElse(body)
  }

  private def parseFloat64(str: String): Option[Float64] = {
    val clean =
      if (str.indexOf('_') >= 0) str.filter(_ != '_')
      else str
    try Some(Float64.fromDouble(java.lang.Double.parseDouble(clean)))
    catch {
      case _: NumberFormatException => None
    }
  }

  val float64Parser: P[Float64] =
    float64StringParser.mapFilter(parseFloat64)

  val stringParser: P[Str] = {
    val q1 = '\''
    val q2 = '"'
    def str(q: Char): P[Str] =
      Parser.escapedString(q).map(Str(_))

    str(q1).orElse(str(q2))
  }

  val codePointParser: P[Chr] =
    (StringUtil.codepoint(P.string(".\""), P.char('"')) |
      StringUtil.codepoint(P.string(".'"), P.char('\'')))
      .map(Chr.fromCodePoint(_))

  // Agrees with ==, so sorted collections of expressions don't merge
  // distinct Float64 values (see eqLit).
  implicit val litOrdering: Ordering[Lit] =
    new Ordering[Lit] {
      // NaNs first, ordered by bits, then the other values in numeric order
      // with -0.0 before 0.0. Double.compare is 0 on two non-NaN values only
      // when they have the same bits.
      private def compareFloat64(a: Float64, b: Float64): Int = {
        val ad = a.toDouble
        val bd = b.toDouble
        val aNaN = java.lang.Double.isNaN(ad)
        val bNaN = java.lang.Double.isNaN(bd)
        if (aNaN) {
          if (bNaN) java.lang.Long.compare(a.toRawLongBits, b.toRawLongBits)
          else -1
        } else if (bNaN) {
          1
        } else {
          java.lang.Double.compare(ad, bd)
        }
      }

      def compare(a: Lit, b: Lit): Int =
        (a, b) match {
          case (Integer(a), Integer(b)) => a.compareTo(b)
          case (Integer(_), _)          => -1
          case (_, Integer(_))          => 1
          case (Int64(a), Int64(b))     => a.compare(b)
          case (Int64(_), _)            => -1
          case (_, Int64(_))            => 1
          case (a: Float64, b: Float64) => compareFloat64(a, b)
          case (_: Float64, _)          => -1
          case (_, _: Float64)          => 1
          case (Chr(a), Chr(b))         => StringUtil.codePointCompare(a, b)
          case (Chr(_), Str(_))         => -1
          case (Str(_), Chr(_))         => 1
          case (Str(a), Str(b))         => StringUtil.codePointCompare(a, b)
        }
    }

  val parser: P[Lit] =
    float64Parser.backtrack | integerParser | stringParser | codePointParser

  implicit val document: Document[Lit] =
    Document.instance[Lit] {
      case n @ (Integer(_) | Int64(_)) =>
        Doc.text(n.repr)
      case Str(str) =>
        val q = if (str.contains('\'') && !str.contains('"')) '"' else '\''
        Doc.char(q) + Doc.text(escape(q, str)) + Doc.char(q)
      case c @ Chr(_) =>
        val str = c.asStr
        val (start, end) =
          if (str.contains('\'') && !str.contains('"')) (".\"", '"')
          else (".'", '\'')
        Doc.text(start) + Doc.text(escape(end, str)) + Doc.char(end)
      case f: Float64 =>
        Doc.text(Float64.toLiteralString(f))
    }
}
