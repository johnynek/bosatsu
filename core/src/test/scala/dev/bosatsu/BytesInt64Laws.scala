package dev.bosatsu

import Value.*
import EqCompare.given
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

/** `Bosatsu/Bytes` takes and gives `Int64` indexes, lengths and byte values.
  * These laws compare the evaluator with a `Vector[Byte]` model, with indexes
  * drawn from the whole `Int64` range.
  */
class BytesInt64Laws extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(if (Platform.isScalaJvm) 2000 else 200)

  private def int64(value: Long): Value =
    VInt64(value)

  private def int64Value(value: Value): Long =
    value match {
      case ExternalValue(v: java.lang.Long) => v.longValue
      case other => fail(s"expected Int64 value, found: ${other.show}")
    }

  private def int64Option(value: Value): Option[Long] =
    value match {
      case VOption(found) => found.map(int64Value)
      case other => fail(s"expected Option[Int64], found: ${other.show}")
    }

  private def bytesValue(values: Vector[Byte]): Value =
    if (values.isEmpty) PredefImpl.emptyBytes
    else
      ExternalValue(
        PredefImpl
          .BytesValue(Bytes.copyFromArray(values.toArray), 0, values.length)
      )

  private def readBytes(value: Value): Vector[Byte] =
    value match {
      case ExternalValue(bytes: PredefImpl.BytesValue) =>
        Vector.tabulate(bytes.len)(idx => bytes.data(bytes.offset + idx))
      case other =>
        fail(s"expected bytes value, found: ${other.show}")
    }

  // What reading a byte gives: its unsigned value, from 0 through 255.
  private def unsigned(byte: Byte): Long = (byte & 0xff).toLong

  // Positions around a sequence of the given length, both ends of the
  // range, and some that are in range only if wrongly narrowed to 32 bits.
  private def genPosition(length: Int): Gen[Long] =
    Gen.frequency(
      8 -> Gen.choose(-2L, length.toLong + 2L),
      1 -> Gen.oneOf(Long.MinValue, Long.MaxValue),
      1 -> Gen.choose(0L, length.toLong).map(_ + (1L << 32))
    )

  // A small alphabet makes a needle likely to occur, and to occur twice.
  private val genBytes: Gen[Vector[Byte]] =
    Gen.listOf(Gen.oneOf[Byte](0, 1, 127, -128, -1)).map(_.toVector)

  private val genSliceCase: Gen[(Vector[Byte], Long, Long, Long)] =
    for {
      values <- genBytes
      start <- genPosition(values.length)
      end <- genPosition(values.length)
      idx <- genPosition(values.length)
    } yield (values, start, end, idx)

  // The model of slice_Bytes: each end is clamped into the sequence, and a
  // range that holds no byte is empty.
  private def sliceModel(
      values: Vector[Byte],
      start: Long,
      end: Long
  ): Vector[Byte] = {
    val from = math.max(start, 0L)
    val until = math.min(end, values.length.toLong)
    if (from < until) values.slice(from.toInt, until.toInt)
    else Vector.empty
  }

  test("slice_Bytes, length_Bytes and the getters match a Vector model") {
    forAll(genSliceCase) { case (values, start, end, idx) =>
      val sliced =
        PredefImpl.slice_Bytes(bytesValue(values), int64(start), int64(end))
      val visible = sliceModel(values, start, end)

      assertEquals(readBytes(sliced), visible)
      assertEquals(
        int64Value(PredefImpl.length_Bytes(sliced)),
        visible.length.toLong
      )

      // A miss hands the index it was asked for to the default function.
      val expected =
        if (0L <= idx && idx < visible.length.toLong)
          Right(unsigned(visible(idx.toInt)))
        else Left(idx)
      val got = PredefImpl.get_map_Bytes(
        sliced,
        int64(idx),
        FnValue { args =>
          assertEquals(int64Value(args.head), idx)
          VOption.none
        },
        FnValue(args => VOption.some(args.head))
      )
      assertEquals(int64Option(got).toRight(idx), expected)

      val fallback = Long.MinValue + 7L
      assertEquals(
        int64Value(
          // get_or_else_Bytes is get_map_Bytes with the identity
          PredefImpl.get_map_Bytes(
            sliced,
            int64(idx),
            FnValue(_ => int64(fallback)),
            FnValue(args => args.head)
          )
        ),
        expected.getOrElse(fallback)
      )
    }
  }

  // Bytes of any value: the readers below combine them, so each bit of
  // each byte matters. Up to 20, to cover reads at several positions.
  private val genWordCase: Gen[(Vector[Byte], Long, Long, Long, Long)] =
    for {
      size <- Gen.choose(0, 20)
      values <- Gen.listOfN(size, Gen.choose(Byte.MinValue, Byte.MaxValue))
      start <- genPosition(size)
      end <- genPosition(size)
      idx <- genPosition(size)
      default <- Gen.oneOf(
        Gen.const(-1L),
        Gen.choose(Long.MinValue, Long.MaxValue)
      )
    } yield (values.toVector, start, end, idx, default)

  test(
    "the 16, 32 and 64 bit readers combine the bytes that get_or_else_Bytes reads"
  ) {
    forAll(genWordCase) { case (values, start, end, idx, default) =>
      val sliced =
        PredefImpl.slice_Bytes(bytesValue(values), int64(start), int64(end))
      val visible = sliceModel(values, start, end)

      // The model: `width` bytes from idx, the first one the most
      // significant, or None when one of them is out of range.
      def model(width: Int, isBig: Boolean): Option[Long] =
        if (0L <= idx && idx <= visible.length.toLong - width) {
          val read = visible.slice(idx.toInt, idx.toInt + width)
          Some(
            (if (isBig) read else read.reverse)
              .foldLeft(0L)((acc, byte) => (acc << 8) | unsigned(byte))
          )
        } else None

      // Two and four bytes are unsigned. A miss returns the given default.
      List(
        (2, false, PredefImpl.get_le16_or_Bytes),
        (2, true, PredefImpl.get_be16_or_Bytes),
        (4, false, PredefImpl.get_le32_or_Bytes),
        (4, true, PredefImpl.get_be32_or_Bytes)
      ).foreach { case (width, isBig, reader) =>
        val got = int64Value(reader(sliced, int64(idx), int64(default)))
        val bits = width * 8
        model(width, isBig) match {
          case Some(value) =>
            assertEquals(got, value, s"$bits bits, big endian $isBig")
            assert(0L <= got && got < (1L << bits), got.toString)
          case None =>
            assertEquals(got, default, s"$bits bits, big endian $isBig")
        }
      }

      // A 64-bit read is any Int64, so a hit and a miss are told apart by
      // which function was called: exactly one of them, once.
      List(
        (false, PredefImpl.get_le64_map_Bytes),
        (true, PredefImpl.get_be64_map_Bytes)
      ).foreach { case (isBig, reader) =>
        var calls = List.empty[Option[Long]]
        val missed = Value.Str("missed")
        val got = reader(
          sliced,
          int64(idx),
          FnValue { args =>
            assertEquals(int64Value(args.head), idx)
            calls = None :: calls
            missed
          },
          FnValue { args =>
            val bits = int64Value(args.head)
            calls = Some(bits) :: calls
            // not the identity, to show the result is what fn returned
            int64(~bits)
          }
        )
        val expected = model(8, isBig)
        assertEquals(calls, expected :: Nil, s"64 bits, big endian $isBig")
        expected match {
          case Some(bits) => assertEquals(int64Value(got), ~bits)
          case None       => assertEquals(got, missed)
        }
      }
    }
  }

  test("64-bit arrays read only complete words in the slice, up to the limit") {
    val cases = for {
      size <- Gen.choose(0, 256)
      values <- Gen.listOfN(size, Gen.choose(Byte.MinValue, Byte.MaxValue))
      idx <- genPosition(size)
      limit <- genPosition(size / 8)
    } yield (values.toVector, idx, limit)

    forAll(cases) { case (values, idx, limit) =>
      val padded = bytesValue(0.toByte +: values :+ 0.toByte)
      val sliced =
        PredefImpl.slice_Bytes(padded, int64(1L), int64(values.length + 1L))
      List(false, true).foreach { isBig =>
        val result = PredefImpl.get64_array_Bytes(
          sliced,
          int64(idx),
          int64(limit),
          VBool(isBig)
        )
        val got = result match {
          case ExternalValue(arr: PredefImpl.ArrayValue) =>
            Vector.tabulate(arr.len)(i => int64Value(arr.data(arr.offset + i)))
          case other => fail(s"expected array, found: ${other.show}")
        }
        val expected =
          if (idx < 0 || idx >= values.length || limit <= 0) Vector.empty
          else
            values
              .drop(idx.toInt)
              .grouped(8)
              .filter(_.size == 8)
              .take(math.min(limit, Int.MaxValue.toLong).toInt)
              .map { word =>
                (if (isBig) word else word.reverse)
                  .foldLeft(0L)((acc, byte) => (acc << 8) | unsigned(byte))
              }
              .toVector
        assertEquals(got, expected, s"big endian $isBig")
      }
    }
  }

  test("foldl_Bytes visits each unsigned byte from left to right") {
    forAll(genSliceCase) { case (values, start, end, _) =>
      val sliced =
        PredefImpl.slice_Bytes(bytesValue(values), int64(start), int64(end))
      val folded = PredefImpl.foldl_Bytes(
        sliced,
        int64(1L),
        FnValue { args =>
          int64(int64Value(args.head) * 31L + int64Value(args.tail.head))
        }
      )
      val expected =
        sliceModel(values, start, end).foldLeft(1L)((acc, byte) =>
          acc * 31L + unsigned(byte)
        )
      assertEquals(int64Value(folded), expected)
    }
  }

  test("foldr_Bytes visits each unsigned byte from right to left") {
    forAll(genSliceCase) { case (values, start, end, _) =>
      val sliced =
        PredefImpl.slice_Bytes(bytesValue(values), int64(start), int64(end))
      // The byte is the first argument and the result so far the second.
      val folded = PredefImpl.foldr_Bytes(
        sliced,
        FnValue { args =>
          int64(int64Value(args.tail.head) * 31L + int64Value(args.head))
        },
        int64(1L)
      )
      val expected =
        sliceModel(values, start, end).foldRight(1L)((byte, acc) =>
          acc * 31L + unsigned(byte)
        )
      assertEquals(int64Value(folded), expected)
    }
  }

  test(
    "tabulate_Bytes keeps the low eight bits of each result, in index order"
  ) {
    forAll(Gen.choose(-3L, 300L), Gen.long, Gen.oneOf(Long.MinValue, -1L, 0L)) {
      (size, offset, nonPositive) =>
        val made =
          PredefImpl.tabulate_Bytes(
            int64(size),
            FnValue(args => int64(int64Value(args.head) + offset))
          )
        val expected =
          Vector.tabulate(math.max(size, 0L).toInt)(idx =>
            (idx.toLong + offset).toByte
          )
        assertEquals(readBytes(made), expected)

        // A count of zero or less never calls the function.
        val empty = PredefImpl.tabulate_Bytes(
          int64(nonPositive),
          FnValue(_ => fail("called for an empty result"))
        )
        assertEquals(readBytes(empty), Vector.empty)
    }
  }

  test("index_of_Bytes matches indexOfSlice from a clamped start") {
    val genCase = for {
      values <- genBytes
      needle <- Gen.oneOf(
        Gen.listOfN(2, Gen.oneOf[Byte](0, 1, 127, -128, -1)).map(_.toVector),
        Gen.const(Vector.empty[Byte]),
        Gen.choose(0, values.length).flatMap { from =>
          Gen.choose(from, values.length).map(values.slice(from, _))
        }
      )
      start <- genPosition(values.length)
    } yield (values, needle, start)

    forAll(genCase) { case (values, needle, start) =>
      val found = PredefImpl.index_of_Bytes(
        bytesValue(values),
        bytesValue(needle),
        int64(start)
      )
      val from = math.max(0L, math.min(start, values.length.toLong)).toInt
      val expected =
        Some(values.indexOfSlice(needle, from).toLong).filter(_ >= 0L)
      assertEquals(int64Option(found), expected)
    }
  }

  test(
    "get_utf8_Char_Bytes decodes at an Int64 index and rejects every other index"
  ) {
    val text = "a\u00e9\u20ac\ud83d\udc4b"
    val encoded = Bytes.fromUTF8String(text)
    val value = ExternalValue(PredefImpl.BytesValue(encoded, 0, encoded.length))
    // The byte offset at which each code point starts.
    val starts =
      Map(0L -> "a", 1L -> "\u00e9", 3L -> "\u20ac", 6L -> "\ud83d\udc4b")

    forAll(genPosition(encoded.length)) { idx =>
      val got = PredefImpl.get_utf8_Char_Bytes(value, int64(idx)) match {
        case VOption(None)            => None
        case VOption(Some(Str(char))) => Some(char)
        case other => fail(s"expected Option[Char], found: ${other.show}")
      }
      assertEquals(got, starts.get(idx))
    }
  }

  test("concat_all_Bytes joins its chunks in order") {
    // An empty list, and a list of nothing but empty chunks, give the
    // empty value.
    forAll(Gen.listOf(genBytes)) { chunks =>
      val got = PredefImpl.concat_all_Bytes(VList(chunks.map(bytesValue)))
      assertEquals(readBytes(got), chunks.toVector.flatten)
    }
  }

  test("an oversized wire payload reports the length and protocol limit") {
    val err = intercept[IllegalArgumentException] {
      PredefImpl.oversized_payload(int64(1L << 31), int64(Int.MaxValue.toLong))
    }
    assertEquals(
      err.getMessage,
      "field_length_delimited: length 2147483648 exceeds supported max (2147483647)"
    )
  }

  test(
    "a Bytes result too long to represent fails instead of coming back empty"
  ) {
    // MUnit's intercept rethrows fatal errors, including this one.
    def assertOutOfMemory(operation: String)(result: => Value): Unit =
      try {
        val value = result
        fail(
          s"$operation returned ${value.show} for a length no Bytes can have"
        )
      } catch {
        case err: OutOfMemoryError =>
          assert(
            err.getMessage.startsWith(s"$operation: length "),
            err.getMessage
          )
      }

    assertOutOfMemory("tabulate_Bytes") {
      PredefImpl.tabulate_Bytes(int64(Long.MaxValue), FnValue(_.head))
    }
    assertOutOfMemory("tabulate_Bytes") {
      PredefImpl.tabulate_Bytes(int64(1L << 31), FnValue(_.head))
    }
    // 2^16 views of the same 2^16 bytes: 2^32 bytes in all, with no large
    // allocation to describe them.
    val side = 1 << 16
    val block = bytesValue(Vector.fill[Byte](side)(1))
    assertOutOfMemory("concat_all_Bytes") {
      PredefImpl.concat_all_Bytes(VList(List.fill(side)(block)))
    }
  }
}
