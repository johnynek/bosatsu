package dev.bosatsu

import Value.*
import EqCompare.given
import java.math.BigInteger
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class ArrayInt64Laws extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(if (Platform.isScalaJvm) 2000 else 200)

  private def int64Value(value: Value): Long =
    value match {
      case ExternalValue(v: java.lang.Long) => v.longValue
      case other => fail(s"expected Int64 value, found: ${other.show}")
    }

  private def intValue(value: Value): Int =
    value match {
      case VInt(v) => v.intValueExact()
      case other   => fail(s"expected Int value, found: ${other.show}")
    }

  private def floatValue(value: Value): Double =
    value match {
      case VFloat(v) => v
      case other     => fail(s"expected Float64 value, found: ${other.show}")
    }

  private def intArray(values: Vector[Int]): Value =
    if (values.isEmpty) PredefImpl.emptyArray
    else
      ExternalValue(
        PredefImpl.ArrayValue(
          values.iterator.map(v => VInt(BigInteger.valueOf(v.toLong))).toArray,
          0,
          values.length
        )
      )

  private def int64(value: Int): Value =
    VInt64(value.toLong)

  private def floatArray(values: Vector[Double]): Value =
    if (values.isEmpty) PredefImpl.emptyArray
    else
      ExternalValue(
        PredefImpl
          .ArrayValue(values.iterator.map(VFloat(_)).toArray, 0, values.length)
      )

  private def readIntArray(value: Value): Vector[Int] =
    value match {
      case ExternalValue(arr: PredefImpl.ArrayValue) =>
        arr.data
          .slice(arr.offset, arr.offset + arr.len)
          .iterator
          .map(intValue)
          .toVector
      case other =>
        fail(s"expected array value, found: ${other.show}")
    }

  private val genSliceCase: Gen[(Vector[Int], Int, Int)] =
    for {
      values <- Gen.listOf(Gen.choose(-50, 50)).map(_.toVector)
      start <- Gen.choose(0, values.length)
      end <- Gen.choose(start, values.length)
    } yield (values, start, end)

  private val genZipCase: Gen[(Vector[Int], Vector[Int])] =
    for {
      left <- Gen.listOf(Gen.choose(-50, 50)).map(_.toVector)
      right <- Gen.listOf(Gen.choose(-50, 50)).map(_.toVector)
    } yield (left, right)

  private val genFloatSliceCase: Gen[(Vector[Double], Int, Int)] =
    for {
      values <- Gen.listOf(Gen.choose(-25, 25).map(_.toDouble)).map(_.toVector)
      start <- Gen.choose(0, values.length)
      end <- Gen.choose(start, values.length)
    } yield (values, start, end)

  // Indexes around a slice of the given length, and some that are in
  // range only if wrongly narrowed to 32 bits.
  private def genIndex(length: Int): Gen[Long] =
    Gen.frequency(
      8 -> Gen.choose(-2L, length.toLong + 2L),
      1 -> Gen.oneOf(Long.MinValue, Long.MaxValue),
      1 -> Gen.choose(0L, length.toLong).map(_ + (1L << 32))
    )

  private val genUpdateCase: Gen[(Vector[Int], Int, Int, Long, Int)] =
    for {
      (values, start, end) <- genSliceCase
      idx <- genIndex(end - start)
      item <- Gen.choose(-50, 50)
    } yield (values, start, end, idx, item)

  private def int64Index(value: Long): Value =
    VInt64(value)

  test("insert and remove match a Vector model and leave the input alone") {
    forAll(genUpdateCase) { case (values, start, end, idx, item) =>
      val sliced =
        PredefImpl.slice_Array(intArray(values), int64(start), int64(end))
      val visible = values.slice(start, end)
      val itemValue = VInt(BigInteger.valueOf(item.toLong))

      val inserted =
        PredefImpl.insert_or_self_Array(sliced, int64Index(idx), itemValue)
      val removed = PredefImpl.remove_or_self_Array(sliced, int64Index(idx))
      // append_Array is an insert at the length
      val appended =
        PredefImpl.insert_or_self_Array(
          sliced,
          int64Index(visible.length.toLong),
          itemValue
        )

      // The length itself is a valid place to insert, but not to remove.
      val insertExpected =
        if (0L <= idx && idx <= visible.length.toLong)
          visible.patch(idx.toInt, Vector(item), 0)
        else visible
      val removeExpected =
        if (0L <= idx && idx < visible.length.toLong)
          visible.patch(idx.toInt, Vector.empty, 1)
        else visible

      assertEquals(readIntArray(inserted), insertExpected)
      assertEquals(readIntArray(removed), removeExpected)
      assertEquals(readIntArray(appended), visible :+ item)
      assertEquals(readIntArray(sliced), visible)
      assertEquals(readIntArray(intArray(values)), values)
    }
  }

  test("concat_all_Array and flat_map_Array join their parts in order") {
    val genParts = Gen.listOf(Gen.listOf(Gen.choose(-3, 3)).map(_.toVector))
    // An empty list, and a list of nothing but empty arrays, give the
    // empty array.
    forAll(genParts) { parts =>
      val expected = parts.toVector.flatten
      val arrays = parts.map(intArray)
      assertEquals(
        readIntArray(PredefImpl.concat_all_Array(VList(arrays))),
        expected
      )
      val outer =
        if (arrays.isEmpty) PredefImpl.emptyArray
        else
          ExternalValue(
            PredefImpl.ArrayValue(arrays.toArray, 0, arrays.length)
          )
      assertEquals(
        readIntArray(PredefImpl.flat_map_Array(outer, FnValue(_.head))),
        expected
      )
    }
  }

  // MUnit's intercept rethrows fatal errors, including this one.
  private def assertOutOfMemory(operation: String)(result: => Value): Unit =
    try {
      val value = result
      fail(s"$operation returned ${value.show} for a length no array can have")
    } catch {
      case err: OutOfMemoryError =>
        assert(
          err.getMessage.startsWith(s"$operation: length "),
          err.getMessage
        )
    }

  test(
    "an Array result too long to represent fails instead of coming back empty"
  ) {
    // 2^16 views of the same 2^16 items: 2^32 items in all, with no large
    // allocation to describe them.
    val side = 1 << 16
    val block = intArray(Vector.fill(side)(0))
    val blocks = ExternalValue(
      PredefImpl.ArrayValue(Array.fill[Value](side)(block), 0, side)
    )
    val blockList = VList(List.fill(side)(block))

    assertOutOfMemory("range_Array") {
      PredefImpl.oversized_range(VInt(BigInteger.ONE.shiftLeft(63)))
    }
    assertOutOfMemory("tabulate_Array") {
      PredefImpl.tabulate_Array(int64Index(Long.MaxValue), FnValue(_.head))
    }
    assertOutOfMemory("tabulate_Array") {
      PredefImpl.tabulate_Array(int64Index(1L << 31), FnValue(_.head))
    }
    assertOutOfMemory("flat_map_Array") {
      PredefImpl.flat_map_Array(blocks, FnValue(_.head))
    }
    assertOutOfMemory("concat_all_Array") {
      PredefImpl.concat_all_Array(blockList)
    }
  }

  test("map_with_index_Array uses visible slice indices") {
    forAll(genSliceCase) { case (values, start, end) =>
      val sliced =
        PredefImpl.slice_Array(intArray(values), int64(start), int64(end))
      val mapped =
        PredefImpl.map_with_index_Array(
          sliced,
          FnValue { args =>
            val item = intValue(args.head)
            val idx = int64Value(args.tail.head)
            VInt(BigInteger.valueOf(item.toLong + idx))
          }
        )

      val expected =
        values
          .slice(start, end)
          .zipWithIndex
          .map { case (item, idx) => item + idx }

      assertEquals(readIntArray(mapped), expected)
    }
  }

  test("zip helpers stop at the shorter visible length") {
    forAll(genZipCase) { case (left, right) =>
      val mapped =
        PredefImpl.zip_map_Array(
          intArray(left),
          intArray(right),
          FnValue { args =>
            val l = intValue(args.head)
            val r = intValue(args.tail.head)
            VInt(BigInteger.valueOf((l - r).toLong))
          }
        )

      val folded =
        intValue(
          PredefImpl.zip_foldl_Array(
            intArray(left),
            intArray(right),
            VInt(0),
            FnValue { args =>
              val acc = intValue(args.head)
              val l = intValue(args.tail.head)
              val r = intValue(args.tail.tail.head)
              VInt(BigInteger.valueOf((acc + l - r).toLong))
            }
          )
        )

      val expectedPrefix = left.zip(right).map { case (l, r) => l - r }
      assertEquals(readIntArray(mapped), expectedPrefix.toVector)
      assertEquals(folded, expectedPrefix.sum)
    }
  }

  test("Float64 Array reductions follow visible left-to-right order") {
    forAll(genFloatSliceCase, genFloatSliceCase) {
      case (
            (leftValues, leftStart, leftEnd),
            (rightValues, rightStart, rightEnd)
          ) =>
        val leftSlice = leftValues.slice(leftStart, leftEnd)
        val rightSlice = rightValues.slice(rightStart, rightEnd)
        val left =
          PredefImpl.slice_Array(
            floatArray(leftValues),
            int64(leftStart),
            int64(leftEnd)
          )
        val right =
          PredefImpl.slice_Array(
            floatArray(rightValues),
            int64(rightStart),
            int64(rightEnd)
          )

        val sumExpected = leftSlice.foldLeft(0.0)(_ + _)
        val sumsqExpected = leftSlice.foldLeft(0.0) { (acc, item) =>
          acc + (item * item)
        }
        val dotExpected =
          leftSlice.zip(rightSlice).foldLeft(0.0) { case (acc, (l, r)) =>
            acc + (l * r)
          }

        // sumf_Array, sumsqf_Array and dotf_Array are these three calls
        def zipSum(right: Value)(fn: (Double, Double) => Double): Double =
          floatValue(
            PredefImpl.zip_sumf_Array(
              left,
              right,
              FnValue { args =>
                VFloat(fn(floatValue(args.head), floatValue(args.tail.head)))
              }
            )
          )

        assertEquals(zipSum(left)((l, _) => l), sumExpected)
        assertEquals(zipSum(left)(_ * _), sumsqExpected)
        assertEquals(zipSum(right)(_ * _), dotExpected)
    }
  }
}
