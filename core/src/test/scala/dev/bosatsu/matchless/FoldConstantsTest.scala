package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, Lit, PackageName, Par}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.graph.Toposort
import java.math.BigInteger
import munit.FunSuite
import scala.collection.immutable.SortedMap
import Syntax.ml

class FoldConstantsTest extends FunSuite {
  private val pack = PackageName.parts("Test")
  private val result = Identifier.Name("result")

  private def optimize(e: Expr[Unit]): Expr[Unit] =
    optimize(e, Nil)

  private def optimize(
      e: Expr[Unit],
      defs: List[(Bindable, Expr[Unit])]
  ): Expr[Unit] = {
    val raw = SortedMap(() -> Map(pack -> ((result -> e) :: defs)))
    val order = Toposort.sort(List(((), pack)))(_ => Nil)
    Par.noParallelism {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.Default)
    }.apply(())(pack).toMap.apply(result)
  }

  test("publish a folded value before rewriting its callers in either package") {
    val other = PackageName.parts("Other")
    val code = Identifier.Name("code")
    val offset = Identifier.Name("offset")
    val codeExpr = ml"""(Bosatsu.Predef/char_to_Int (char "😀"))"""
    val offsetExpr = ml"(Bosatsu.Predef/sub Test/code 128500)"
    val caller = ml"""
      (if (let [%0 (Bosatsu.Predef/mul Test/offset 3)
                x (Bosatsu.Predef/add %0 6)]
            (int/< x 42))
          0 1)
    """
    val raw = SortedMap(() -> Map(
      pack -> List(offset -> offsetExpr, code -> codeExpr),
      other -> List(result -> caller)
    ))
    val order = Toposort.sort(List(((), other), ((), pack))) {
      case (_, p) => if (p == other) List(((), pack)) else Nil
    }
    val compiled = Par.noParallelism {
      GlobalInlining.optimize(raw, order, (_, _) => (), LocalPassOptions.Default)
    }.apply(())
    assertEquals(compiled(pack).toMap.apply(code), ml"128512")
    assertEquals(compiled(pack).toMap.apply(offset), ml"12")
    assertEquals(compiled(other).toMap.apply(result), ml"1")
    assertEquals(
      PostLoweringCleanup.postLoweringCleanup(
        codeExpr,
        LocalPassOptions.Default,
        CleanupPhase.Local
      ),
      codeExpr
    )
  }

  test("an inlined Int64 operator wraps and selects the signed comparison branch") {
    val add = Identifier.Name("plus")
    val wrapper = ml"(fn [a b] (Bosatsu.Num.Int64/add_Int64 a b))"
    val caller = ml"""
      (let [one (Bosatsu.Num.Int64/int_low_bits_to_Int64 1)
            sum (Test/plus Bosatsu.Num.Int64/max_value_Int64 one)]
        (if (i64/< sum (i64 0))
          (Bosatsu.Num.Int64/int64_to_Int sum)
          0))
    """
    assertEquals(optimize(caller, List(add -> wrapper)), ml"-9223372036854775808")
  }

  test("fold through both Int64 conversions and decide an Option tag") {
    val power = ml"(Bosatsu.Predef/shift_left_Int 1 63)"
    val checked = ml"""
      (let [x (Bosatsu.Num.Int64/int_to_Int64 $power)]
        (if (variant? x 1 [0 1]) 1 0))
    """
    assertEquals(optimize(checked), ml"0")
    val wrapped = ml"""
      (let [x (Bosatsu.Num.Int64/int_low_bits_to_Int64 $power)
            y (Bosatsu.Num.Int64/mul_Int64 x (i64 -1))
            z (Bosatsu.Num.Int64/sub_Int64 y (i64 1))]
        (if (i64/= z Bosatsu.Num.Int64/max_value_Int64) 1 0))
    """
    assertEquals(optimize(wrapped), ml"1")
  }

  test("an Int comparison sees the converted result of Int64 arithmetic") {
    val caller = ml"""
      (let [opt (Bosatsu.Num.Int64/int_to_Int64 (Bosatsu.Predef/sub 7 5))]
        (if (variant? opt 1 [0 1])
          (if (let [x (get-enum opt 1 0 [0 1])
                    sum (Bosatsu.Num.Int64/add_Int64 x (i64 3))
                    n (Bosatsu.Num.Int64/int64_to_Int sum)]
                (int/= n 5))
            42 0)
          -1))
    """
    assertEquals(optimize(caller), ml"42")
  }

  test("Int arithmetic stays exact, with floor division and total zero divisors") {
    assertEquals(
      optimize(ml"(Bosatsu.Predef/mul 9223372036854775808N 2)"),
      ml"18446744073709551616N"
    )
    assertEquals(optimize(ml"(Bosatsu.Predef/div -5 3)"), ml"-2")
    assertEquals(optimize(ml"(Bosatsu.Predef/mod_Int 5 -3)"), ml"-1")
    assertEquals(optimize(ml"(Bosatsu.Predef/div_mod -5 0)"), ml"[0 -5]")
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/div_Int64 Bosatsu.Num.Int64/min_value_Int64 (i64 -1))"),
      ml"(i64 -9223372036854775808)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/mod_Int64 (i64 -5) (i64 0))"),
      ml"(i64 -5)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/div_Int64 (i64 5) (i64 -3))"),
      ml"(i64 -2)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/mod_Int64 (i64 5) (i64 -3))"),
      ml"(i64 -1)"
    )
  }

  test("shifts check the count before narrowing and bound the size of Int results") {
    assertEquals(optimize(ml"(Bosatsu.Predef/shift_right_Int 3 -2)"), ml"12")
    assertEquals(optimize(ml"(Bosatsu.Predef/shift_left_Int -7 -1)"), ml"-4")
    assertEquals(
      optimize(ml"(Bosatsu.Predef/shift_left_Int 1 1023)"),
      Literal(Lit(BigInteger.ONE.shiftLeft(1023)))
    )
    val large = Literal(Lit(BigInteger.ONE.shiftLeft(3000)))
    val min = Literal(Lit(BigInteger.ONE.shiftLeft(4096).negate()))
    List(
      ml"(Bosatsu.Predef/div_mod $min -1)",
      ml"(Bosatsu.Predef/shift_left_Int 1 1024)",
      ml"(Bosatsu.Predef/shift_right_Int 1 -1024)",
      ml"(Bosatsu.Predef/shift_left_Int 1 18446744073709551617N)",
      ml"(Bosatsu.Predef/mul $large $large)"
    ).foreach(e => assertEquals(optimize(e), e))
  }

  test("Int64 shift counts do not wrap modulo 64") {
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_left_Int64 (i64 1) (i64 64))"),
      ml"(i64 0)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_right_Int64 (i64 -1) (i64 65))"),
      ml"(i64 -1)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_right_unsigned_Int64 (i64 -1) (i64 1))"),
      ml"(i64 9223372036854775807)"
    )
    assertEquals(
      optimize(ml"(Bosatsu.Num.Int64/shift_left_Int64 (i64 -4) (i64 -9223372036854775808))"),
      ml"(i64 -1)"
    )
  }

  test("unknown, mutable, effectful and unrelated operands stay at runtime") {
    List(
      ml"(Bosatsu.Predef/mul x 0)",
      ml"(Bosatsu.Predef/sub !0 2)",
      ml"(Bosatsu.Predef/add (do (set! !0 1) 2) 3)",
      ml"(Other/add 1 2)",
      ml"(Other/add_Int64 (i64 2) (i64 3))",
      ml"(Other/int64_to_Int (i64 3))",
      ml"(Bosatsu.Num.Int64/shift_left_Int64 (i64 1) 2)",
      ml"(Bosatsu.Predef/add 1)",
      ml"(Bosatsu.Predef/add 1 2 3)",
      ml"""(Bosatsu.Predef/char_to_Int "a")"""
    ).foreach(e => assertEquals(optimize(e), e))
    val shadowed = ml"(let [x 1] (fn [x] (Bosatsu.Predef/add x 2)))"
    assertEquals(optimize(shadowed), ml"(fn [x] (Bosatsu.Predef/add x 2))")
  }
}
