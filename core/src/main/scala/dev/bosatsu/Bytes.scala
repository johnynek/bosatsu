package dev.bosatsu

import cats.{Hash, Order, Show}
import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.util.Arrays
import scalapb.GeneratedMessage

/** Immutable serialized bytes, backed by an unboxed array. */
opaque type Bytes = Array[Byte]

object Bytes {
  val empty: Bytes = Array.emptyByteArray

  inline def fromUTF8String(value: String): Bytes =
    value.getBytes(StandardCharsets.UTF_8)

  inline def fromMessage(message: GeneratedMessage): Bytes = message.toByteArray

  /** Copy caller-owned mutable storage. */
  inline def copyFromArray(value: Array[Byte]): Bytes = value.clone()

  /** Take ownership of fresh storage. The caller must not retain a mutable
    * alias.
    */
  private[bosatsu] inline def unsafeFromArray(value: Array[Byte]): Bytes = value

  // Share Eq between Hash and Order so implicit Eq lookup is unambiguous.
  given bytesInstances: (Hash[Bytes] & Order[Bytes]) =
    new Hash[Bytes] with Order[Bytes] {
      override def eqv(left: Bytes, right: Bytes): Boolean =
        left.sameBytes(right)

      def hash(bytes: Bytes): Int = bytes.contentHashCode

      def compare(left: Bytes, right: Bytes): Int =
        compareSlices(left, 0, left.length, right, 0, right.length)
    }

  /** Lexicographic order of unsigned bytes, with shorter prefixes first. */
  private[bosatsu] def compareSlices(
      left: Bytes,
      leftOffset: Int,
      leftLength: Int,
      right: Bytes,
      rightOffset: Int,
      rightLength: Int
  ): Int = {
    val limit = math.min(leftLength, rightLength)
    var i = 0
    while (i < limit) {
      val diff = (left(leftOffset + i) & 255) - (right(rightOffset + i) & 255)
      if (diff != 0) return diff
      i += 1
    }
    leftLength - rightLength
  }

  // Check before narrowing so an unrepresentable string fails like an
  // allocation failure, including on hosts with a smaller string limit.
  private[bosatsu] def hexLength(length: Int, limit: Int): Int = {
    val size = 2L * length
    if (size > limit) throw new OutOfMemoryError("hex string too long")
    size.toInt
  }

  private[bosatsu] def hexSlice(
      bytes: Bytes,
      offset: Int,
      length: Int,
      limit: Int
  ): String = {
    val digits = "0123456789abcdef"
    val result = new Array[Char](hexLength(length, limit))
    var index = 0
    while (index < length) {
      val byte = bytes(offset + index) & 0xff
      result(2 * index) = digits.charAt(byte >>> 4)
      result(2 * index + 1) = digits.charAt(byte & 0x0f)
      index += 1
    }
    new String(result)
  }

  /** Render binary content as lowercase hexadecimal. */
  given Show[Bytes] = Show.show { bytes =>
    hexSlice(bytes, 0, bytes.length, Int.MaxValue)
  }

  extension (bytes: Bytes) {
    inline def length: Int = bytes.length

    /** Read one byte without copying. Reads cannot change the storage. */
    inline def apply(index: Int): Byte = bytes(index)

    /** Decode strict UTF-8: malformed input is an error, never replaced. */
    inline def decodeUtf8: Either[CharacterCodingException, String] =
      decodeUtf8Slice(0, bytes.length)

    /** Decode `length` bytes starting at `offset` as strict UTF-8. */
    inline def decodeUtf8Slice(
        offset: Int,
        length: Int
    ): Either[CharacterCodingException, String] =
      try {
        val buffer = ByteBuffer.wrap(bytes, offset, length)
        Right(StandardCharsets.UTF_8.newDecoder().decode(buffer).toString)
      } catch { case error: CharacterCodingException => Left(error) }

    inline def copyToArray: Array[Byte] = bytes.clone()

    inline def sameBytes(other: Bytes): Boolean = Arrays.equals(bytes, other)

    inline def contentHashCode: Int = Arrays.hashCode(bytes)

    /** Zero-copy view for read-only foreign APIs. The caller must neither
      * mutate this array nor pass it to an API that may mutate it.
      */
    private[bosatsu] inline def unsafeReadOnlyView: Array[Byte] = bytes
  }
}
