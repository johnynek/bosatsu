package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.show.*
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.library.LibraryEvaluation
import Value._
import EqCompare.given
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import java.util.concurrent.atomic.AtomicInteger
import org.scalacheck.Gen
import org.scalacheck.Prop.forAllNoShrink

import scala.concurrent.duration.DurationInt

class EvaluationTest extends munit.ScalaCheckSuite with ParTest {
  override val munitTimeout = 180.seconds

  import TestUtils._

  test("simple evaluation") {
    evalTest(
      List("""
package Foo

x = 1
"""),
      "Foo",
      VInt(1)
    )

    evalTest(List("x = 1"), "Package0", VInt(1))

    evalTest(
      List("""
# test shadowing
x = match 1: case x: x
"""),
      "Package0",
      VInt(1)
    )

    evalTest(
      List("""
package Foo

# exercise calling directly a lambda
x = (y -> y)("hello")
"""),
      "Foo",
      Str("hello")
    )

    runBosatsuTest(
      List("""
package Foo

foo = "hello"

def eq_String(a, b):
  match cmp_String(a, b):
    case EQ: True
    case _: False

test = Assertion(eq_String("hello", foo), "checking equality")
"""),
      "Foo",
      1
    )

    runBosatsuTest(
      List("""
package Foo

def let(arg, in): in(arg)

foo = (
  x <- let(3)
  x.add(1)
)

test = Assertion(foo matches 4, "checking equality")
"""),
      "Foo",
      1
    )

    runBosatsuTest(
      List("""
package Foo

test = TestSuite("three trivial tests", [ Assertion(True, "t0"),
    Assertion(True, "t1"),
    Assertion(True, "t2"),
    ])
"""),
      "Foo",
      3
    )
  }

  test("sharing repeated values keeps recursive calls inside their def") {
    // shareImmutableValues bound the repeated f(0) outside f, where f is not
    // defined: evaluation failed with a missing local binding
    evalTest(
      List("""
package H3

def f(n: Int) -> Int:
  recur n:
    case 2: f(0).add(1)
    case 1: f(0).add(2)
    case _: 7

main = f(2).mul(100).add(f(1))
"""),
      "H3",
      VInt(809)
    )

    // with the same call twice in one branch, and in both recursive branches
    evalTest(
      List("""
package H3b

def f(n: Int) -> Int:
  recur n:
    case 2: f(0).add(f(0))
    case 1: f(0).add(f(0)).add(1)
    case _: 1

main = f(2).mul(10).add(f(1))
"""),
      "H3b",
      VInt(23)
    )
  }

  test("sharing repeated values never runs an untaken branch") {
    // deep(n) twice in the True branch was bound above the if, so f(False)
    // ran it. deep is not tail recursive, so running it overflows the stack
    // at once instead of looping for a long time.
    evalTest(
      List("""
package H6

def deep(n: Int) -> Int:
  recur n:
    case _ if cmp_Int(n, 0) matches GT: deep(n.sub(1)).add(1)
    case _: 0

def f(b: Bool) -> Int:
  if b: deep(100000000).add(deep(100000000))
  else: 0

def g(b: Bool) -> Int:
  if b: deep(3).add(deep(3))
  else: 1

main = f(False).add(g(True)).add(g(False).mul(10))
"""),
      "H6",
      VInt(16)
    )
  }

  test("test if/else") {
    evalTest(
      List("""
package Foo

x = 1

z = match x.cmp_Int(1):
  case EQ:
    "foo"
  case _:
    "bar"
"""),
      "Foo",
      Str("foo")
    )

    evalTest(
      List("""
package Foo

x = 1

# here if the single expression python style
z = "foo" if x.eq_Int(2) else "bar"
"""),
      "Foo",
      Str("bar")
    )
  }

  test("exercise option from predef") {
    evalTest(
      List("""
package Foo

x = Some(1)

z = match x:
  case Some(v): add(v, 10)
  case None: 0
"""),
      "Foo",
      VInt(11)
    )

    // Use a local name collision and see it not have a problem
    evalTest(
      List("""
package Foo

enum Option: None, Some(get)

x = Some(1)

z = match x:
  case Some(v): add(v, 10)
  case None: 0
"""),
      "Foo",
      VInt(11)
    )

    evalTest(
      List("""
package Foo

# try the above example, with Some first
enum Option: Some(get), None

x = Some(1)

z = match x:
  case None: 0
  case Some(v): add(v, 10)
"""),
      "Foo",
      VInt(11)
    )
  }

  test("test matching literals") {
    evalTest(
      List("""
package Foo

x = 1

main = match x:
  case 1: "good"
  case _: "bad"
"""),
      "Foo",
      Str("good")
    )

    evalTest(
      List("""
package Foo

x = [1]

# test using List literals
main = match x:
  case EmptyList: "empty"
  case NonEmptyList(...): "notempty"
"""),
      "Foo",
      Str("notempty")
    )

    evalTest(
      List("""
package Foo

x = "1"

main = match x:
  case "1": "good"
  case _: "bad"
"""),
      "Foo",
      Str("good")
    )

    evalTest(
      List("""
package Foo

struct Pair(fst, snd)

x = Pair(1, "1")

main = match x:
  case Pair(_, "1"): "good"
  case _: "bad"
"""),
      "Foo",
      Str("good")
    )
  }

  test("test tuples") {
    evalTest(
      List("""
package Foo

x = (1, "1")

main = match x:
  case (_, "1"): "good"
  case _: "bad"
"""),
      "Foo",
      Str("good")
    )

    evalTest(
      List("""
package Foo

x = (1, "1")

def go(u):
  # ignore that u is unused
  _ = u
  (_, y) = x
  match y:
    case "1": "good"
    case _: "bad"

main = go(())
"""),
      "Foo",
      Str("good")
    )
  }

  test(
    "unused locals can be consumed with unnamed patterns in blocks and defs"
  ) {
    evalTest(
      List("""
package A

x = (
  foo = 2
  _ = foo
  3
)

main = x
"""),
      "A",
      VInt(3)
    )

    evalTest(
      List("""
package A

def x(z):
  foo = 2
  _ = foo
  z

main = x(7)
"""),
      "A",
      VInt(7)
    )
  }

  test("do a fold") {
    evalTest(
      List("""
package Foo

three = [1, 2]

def sum(ls):
  ls.foldl_List(0, add)

sum0 = sum(three)
sum1 = three.foldl_List(0, (x, y) -> add(x, y))

same = sum0.eq_Int(sum1)
"""),
      "Foo",
      True
    )

    evalTest(
      List("""
package Foo

three = [1, 2]

sum0 = three.foldl_List(0, add)
sum1 = three.foldl_List(0, (x, y) -> add(x, y))

same = sum0.eq_Int(sum1)
"""),
      "Foo",
      True
    )

  }

  test("test Int functions") {
    evalTest(
      List("""
package Foo

main = 6.mod_Int(4)
"""),
      "Foo",
      VInt(2)
    )

    evalTest(
      List("""
package Foo

main = match 6.div(4):
  case 0: 42
  case 1: 100
  case x: x
"""),
      "Foo",
      VInt(100)
    )

    evalTest(
      List("""
package Foo

main = 6.gcd_Int(3)
"""),
      "Foo",
      VInt(3)
    )

    evalTest(
      List("""
package Foo

main = popcount_Int(7)
"""),
      "Foo",
      VInt(3)
    )

    evalTest(
      List("""
package Foo

main = popcount_Int(-1)
"""),
      "Foo",
      VInt(0)
    )
  }

  test("test Float64 functions") {
    runBosatsuTest(
      List("""
package Foo

def eqf(a, b): cmp_Float64(a, b) matches EQ

nan0 = divf(0.0, 0.0)
inf0 = divf(1.0, 0.0)
ninf0 = divf(-1.0, 0.0)

def classify(x):
  match x:
    case .NaN: 0
    case 0.0: 1
    case 1.5: 2
    case _: 3

test = TestSuite("float", [
  Assertion(eqf(addf(1.25, 2.5), 3.75), "addf"),
  Assertion(eqf(subf(5.5, 2.25), 3.25), "subf"),
  Assertion(eqf(mulf(1.5, 2.0), 3.0), "mulf"),
  Assertion(eqf(divf(7.5, 2.5), 3.0), "divf"),
  Assertion(eqf(.NaN, nan0), "nan equality"),
  Assertion(eqf(∞, inf0), "literal infinity"),
  Assertion(eqf(-∞, ninf0), "literal negative infinity"),
  Assertion(cmp_Float64(nan0, 0.0) matches LT, "nan sorts first"),
  Assertion(cmp_Float64(0.0, nan0) matches GT, "non-nan sorts after"),
  Assertion(cmp_Float64(-0.0, 0.0) matches EQ, "signed zero compare"),
  Assertion(cmp_Float64(inf0, ninf0) matches GT, "inf order"),
  Assertion(classify(nan0) matches 0, "nan literal pattern"),
  Assertion(classify(.NaN) matches 0, "explicit nan pattern"),
  Assertion(classify(-0.0) matches 1, "signed zero pattern equality got ${int_to_String(classify(-0.0))}"),
  Assertion(classify(0.0) matches 1, "zero pattern"),
])
"""),
      "Foo",
      15
    )
  }

  test("test Float64 string conversion function") {
    runBosatsuTest(
      List(
        """
package Bosatsu/Num/Int64

export Int64, int64_bits_to_Float64, int_low_bits_to_Int64

external type Int64
external def int_low_bits_to_Int64(i: Int) -> Int64
external def int64_bits_to_Float64(bits: Int64) -> Float64
""",
        """
package Bosatsu/Num/Float64

from Bosatsu/Predef import Float64
from Bosatsu/Num/Int64 import int64_bits_to_Float64, int_low_bits_to_Int64

export (
  float64_bits_to_Int,
  float64_to_String,
  inf,
  int_bits_to_Float64,
  neg_inf,
  string_to_Float64,
)

external def float64_bits_to_Int(x: Float64) -> Int
external def float64_to_String(x: Float64) -> String
external def string_to_Float64(s: String) -> Option[Float64]

def int_bits_to_Float64(int: Int) -> Float64:
  int64_bits_to_Float64(int_low_bits_to_Int64(int))

inf: Float64 = ∞
neg_inf: Float64 = -∞
""",
        """
package Foo

from Bosatsu/Num/Float64 import (
  float64_bits_to_Int,
  float64_to_String,
  inf,
  int_bits_to_Float64,
  neg_inf,
  string_to_Float64,
)

nan0 = divf(0.0, 0.0)
test = TestSuite("float64_to_String", [
  Assertion(float64_to_String(1.0) matches "1.0", "1.0"),
  Assertion(float64_to_String(1.25) matches "1.25", "1.25"),
  Assertion(float64_to_String(inf) matches "∞", "inf"),
  Assertion(float64_to_String(neg_inf) matches "-∞", "neg inf"),
  Assertion(float64_bits_to_Int(int_bits_to_Float64(0x8000_0000_0000_0000)) matches 0x8000_0000_0000_0000, "signed zero bits"),
  Assertion(float64_bits_to_Int(int_bits_to_Float64(-1)) matches 0xffff_ffff_ffff_ffff, "int bits low64"),
  Assertion(
    (
      nanf = int_bits_to_Float64(0x7ff8_0000_0000_00ab)
      parsed = string_to_Float64(float64_to_String(nanf))
      match parsed:
        case Some(v): float64_bits_to_Int(v) matches 0x7ff8_0000_0000_00ab
        case None: False
    ),
    "nan payload roundtrip"),
  Assertion(string_to_Float64("not-a-float") matches None, "invalid parse"),
  Assertion(
    (
      match string_to_Float64(".NaN"):
        case Some(_): True
        case None: False
    ),
    ".NaN parses"),
  Assertion(
    (
      match string_to_Float64(float64_to_String(nan0)):
        case Some(_): True
        case None: False
    ),
    "nan string parses"),
])
"""
      ),
      "Foo",
      10
    )
  }

  test("Float64 values that eq_Float64 calls equal keep their bits") {
    val float64Pack = Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
    // Float64 imports it
    val int64Pack = Predef.loadFileInCompile("test_workspace/Int64.bosatsu")
    runBosatsuTest(
      List(
        int64Pack,
        float64Pack,
        """
package Foo

from Bosatsu/Num/Float64 import (
  float64_bits_to_Int,
  pow,
)

def eqf(a, b): eq_Float64(a, b)

# eq_Float64 says each pair's literals are equal, but the values differ, so
# normalization must not bind one value for both.
quotients = (divf(1.0, 0.0), divf(1.0, -0.0))
poles = (pow(0.0, -1.0), pow(-0.0, -1.0))
zeros = (mulf(0.0, 1.0), mulf(-0.0, 1.0))

# A literal pattern matches by eq_Float64: -0.0 matches the pattern 0.0
# when normalization folds the match, on a literal or on a field of a known
# constructor ...
folded = (
  match -0.0:
    case 0.0: 1
    case _: 2
)

def folded_field(x: Int) -> Int:
  match (-0.0, x):
    case (0.0, _): 1
    case _: 2

# ... and in a decision tree: under the test for -0.0, the 0.0 row matches
# both zeros too.
def guarded(x, take_first):
  match (x, take_first):
    case (-0.0, True): 0
    case (0.0, _): 1
    case _: 2

test = TestSuite("Float64 identity", [
  Assertion(quotients matches (∞, -∞), "1/0 and 1/-0"),
  Assertion(poles matches (∞, -∞), "pow(0, -1) and pow(-0, -1)"),
  Assertion(
    (
      (z, nz) = zeros
      (float64_bits_to_Int(z), float64_bits_to_Int(nz)) matches (0, 0x8000_0000_0000_0000)
    ),
    "0.0 * 1.0 and -0.0 * 1.0 keep their signs"),
  Assertion(folded matches 1, "-0.0 matches 0.0 when folded"),
  Assertion(folded_field(0) matches 1, "a -0.0 field matches 0.0 when folded"),
  Assertion(guarded(0.0, True) matches 0, "0.0 matches -0.0"),
  Assertion(guarded(0.0, False) matches 1, "0.0 falls to the 0.0 row"),
  Assertion(guarded(-0.0, False) matches 1, "-0.0 falls to the 0.0 row"),
  Assertion(guarded(1.0, True) matches 2, "1.0 matches neither zero"),
  Assertion(eqf(divf(1.0, -0.0), -∞), "1/-0 alone"),
])
"""
      ),
      "Foo",
      10
    )
  }

  test("test Int64 functions and Rand outputs") {
    val float64Pack = Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
    val int64Pack = Predef.loadFileInCompile("test_workspace/Int64.bosatsu")
    val randPack = Predef.loadFileInCompile("test_workspace/Rand.bosatsu")
    val natPack = Predef.loadFileInCompile("test_workspace/Nat.bosatsu")
    val binNatPack = Predef.loadFileInCompile("test_workspace/BinNat.bosatsu")

    runBosatsuTest(
      List(
        float64Pack,
        int64Pack,
        natPack,
        binNatPack,
        randPack,
        """
package Foo

from Bosatsu/Num/Int64 import (
  cmp_Int64,
  div_Int64,
  float64_to_Int64,
  int64_to_Int,
  int_to_Int64,
  max_value_Int64,
  min_value_Int64,
  shift_right_Int64,
)
from Bosatsu/Rand import (
  bool_Rand,
  geometric_Int,
  int_range,
  run_Rand,
  sequence_Rand,
)

def eq_i64_opt(opt, expected: Int) -> Bool:
  match opt:
    case Some(v): cmp_Int(int64_to_Int(v), expected) matches EQ
    case None: False

bools_42 = run_Rand(sequence_Rand(replicate_List(bool_Rand, 10)), 42)
range_42 = run_Rand(sequence_Rand(replicate_List(int_range(1000), 5)), 42)
range_neg_5 = run_Rand(sequence_Rand(replicate_List(int_range(1000), 5)), -5)
# The Xoshiro state transition is unchanged. These expected sequences changed
# because bool_Rand now computes parity with popcount_Int64(i) & 1 instead of
# the old recursive xor-based parity helper, so the derived Bool stream differs.
geometric_42 = run_Rand(sequence_Rand(replicate_List(geometric_Int, 10)), 42)

test = TestSuite("int64-eval", [
  Assertion(eq_i64_opt(int_to_Int64(9223372036854775807), 9223372036854775807), "checked conversion max"),
  Assertion(int_to_Int64(9223372036854775808) matches None, "checked conversion out of range"),
  Assertion(float64_to_Int64(9223372036854775808.0) matches None, "float conversion rejects 2^63"),
  Assertion(eq_i64_opt(float64_to_Int64(-9223372036854775808.0), -9223372036854775808),
    "float conversion accepts -2^63"),
  Assertion(int64_to_Int(div_Int64(min_value_Int64, -1i64)) matches -9223372036854775808,
    "division overflow wraps to min_value_Int64"),
  Assertion(int64_to_Int(shift_right_Int64(1i64, -63i64)) matches -9223372036854775808,
    "negative right shift becomes wrapped left shift"),
  Assertion(eq_i64_opt(float64_to_Int64(2.5), 2), "float conversion uses ties-to-even"),
  Assertion(cmp_Int64(min_value_Int64, max_value_Int64) matches LT, "signed comparison"),
  Assertion(bools_42 matches [False, False, True, True, False, False, False, True, True, True],
    "bool_Rand deterministic sequence after popcount parity change"),
  Assertion(range_42 matches [891, 934, 750, 416, 109],
    "int_range deterministic sequence"),
  Assertion(range_neg_5 matches [108, 345, 489, 216, 813],
    "int_range deterministic negative-seed sequence"),
  Assertion(geometric_42 matches [2, 0, 3, 0, 0, 3, 1, 2, 0, 2],
    "geometric_Int deterministic sequence after popcount parity change"),
])
"""
      ),
      "Foo",
      12
    )
  }

  test(
    "comparison observations preserve semantics across Int, Float64, and Int64"
  ) {
    val float64Pack = Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
    val int64Pack = Predef.loadFileInCompile("test_workspace/Int64.bosatsu")

    runBosatsuTest(
      List(
        float64Pack,
        int64Pack,
        """
package Foo

from Bosatsu/Num/Int64 import (
  cmp_Int64,
  eq_Int64,
  int_to_Int64,
)

nan0 = divf(0.0, 0.0)

def let_cmp():
  cmp = cmp_Int(add(1, 2), sub(10, 7))
  match cmp:
    case LT | EQ: True
    case GT: False

test = TestSuite("comparison-lowering", [
  Assertion(cmp_Int(-1, 0) matches LT | EQ, "int <= 0"),
  Assertion(cmp_Int(7, 7) matches GT | EQ, "int >= dynamic"),
  Assertion(
    (
      match cmp_Int(4, 5):
        case LT: True
        case GT: True
        case _: False
    ),
    "explicit bool match"
  ),
  Assertion(eq_Int(0, 0), "eq_Int"),
  Assertion(let_cmp(), "let-bound cmp observation"),
  Assertion(eq_Float64(nan0, .NaN), "float equality keeps NaN behavior"),
  Assertion(cmp_Float64(-0.0, 0.0) matches EQ, "float signed zero"),
  Assertion(
    eq_Int64(-1i64, -1i64),
    "Int64 equality"
  ),
  Assertion(
    cmp_Int64(-1i64, 0i64) matches LT | EQ,
    "Int64 comparison"
  ),
  Assertion(
    (
      match int_to_Int64(9223372036854775808):
        case None: True
        case Some(_): False
    ),
    "Int64 literal conversion fallback"
  ),
])
"""
      ),
      "Foo",
      10
    )
  }

  test("use range") {
    evalTest(
      List("""
package Foo

export zip

three = [0, 1]
# exercise the built-in range function
threer = range(3)

def zip(as, bs):
  recur as:
    case []: []
    case [ah, *atail]:
      match bs:
        case []: []
        case [bh, *btail]: [(ah, bh), *zip(atail, btail)]

def and(a, b):
  b if a else False

def same_items(items, eq):
  def test(p):
    (a, b) = p
    eq(a, b)

  items.foldl_List(True, (res, t) -> and(res, test(t)))

def eq_list(a, b, fn):
  same_items(zip(a, b), fn)

same = eq_list(three, threer, eq_Int)
"""),
      "Foo",
      True
    )

    evalTest(
      List("""
package Foo
export zip

def zip(as: List[a], bs: List[b]) -> List[(a, b)]:
  recur as:
    case []: []
    case [ah, *atail]:
      match bs:
        case []: []
        case [bh, *btail]: [(ah, bh), *zip(atail, btail)]

main = 1
"""),
      "Foo",
      VInt(1)
    )

  }

  test("test range_fold") {
    evalTest(
      List("""
package Foo

def range_fold(inclusiveLower: Int, exclusiveUpper: Int, init: a, fn: (a, Int) -> a) -> a:
  def go(diff0: Int, acc: a) -> a:
    loop diff0:
      case _ if cmp_Int(diff0, 0) matches GT:
        idx = exclusiveUpper.sub(diff0)
        go(diff0.sub(1), fn(acc, idx))
      case _:
        acc

  go(exclusiveUpper.sub(inclusiveLower), init)

main = range_fold(0, 10, 0, add)
"""),
      "Foo",
      VInt(45)
    )

    evalTest(
      List("""
package Foo

def range_fold(inclusiveLower: Int, exclusiveUpper: Int, init: a, fn: (a, Int) -> a) -> a:
  def go(diff0: Int, acc: a) -> a:
    loop diff0:
      case _ if cmp_Int(diff0, 0) matches GT:
        idx = exclusiveUpper.sub(diff0)
        go(diff0.sub(1), fn(acc, idx))
      case _:
        acc

  go(exclusiveUpper.sub(inclusiveLower), init)

main = range_fold(0, 10, 0, (_, y) -> y)
"""),
      "Foo",
      VInt(9)
    )

    evalTest(
      List("""
package Foo

def range_fold(inclusiveLower: Int, exclusiveUpper: Int, init: a, fn: (a, Int) -> a) -> a:
  def go(diff0: Int, acc: a) -> a:
    loop diff0:
      case _ if cmp_Int(diff0, 0) matches GT:
        idx = exclusiveUpper.sub(diff0)
        go(diff0.sub(1), fn(acc, idx))
      case _:
        acc

  go(exclusiveUpper.sub(inclusiveLower), init)

main = range_fold(0, 10, 100, (x, _) -> x)
"""),
      "Foo",
      VInt(100)
    )
  }

  test("test some list matches") {
    evalTest(
      List("""
package Foo

def headOption(as):
  match as:
    case []: None
    case [a, *_]: Some(a)

main = headOption([1])
"""),
      "Foo",
      SumValue(1, ProductValue.single(VInt(1)))
    )

    runBosatsuTest(
      List("""
package Foo

def exists(as):
  as matches [*_, True, *_]

def not(x): False if x else True

test = TestSuite("exists", [
  Assertion(exists([True]), "[True]"),
  Assertion(exists([False, True]), "[False, True]"),
  Assertion(exists([True, False]), "[True, False]"),
  Assertion(not(exists([])), "![]"),
  Assertion(not(exists([False])), "![False]"),
  ])
"""),
      "Foo",
      5
    )

    runBosatsuTest(
      List("""
package GuardedMatches

def exists(as, pred):
  as matches [*_, x, *_] if pred(x)

test = TestSuite("guarded matches", [
  Assertion(exists([2], x -> x matches 2), "guarded true"),
  Assertion(exists([2], x -> x matches 4) matches False, "guarded false"),
  Assertion([3] matches [*_, x, *_] if x matches 3, "direct true"),
  Assertion(([3] matches [*_, x, *_] if x matches 9) matches False, "direct false"),
  ])
"""),
      "GuardedMatches",
      4
    )

    runBosatsuTest(
      List("""
package GuardedListSearch

def not(x): False if x else True

def exists(as, pred):
  as matches [*_, x, *_] if pred(x)

def forall(as, pred):
  match as:
    case [*_, x, *_] if not(pred(x)): False
    case _: True

test = TestSuite("guarded list search", [
  Assertion(exists([1, 2, 3], x -> x matches 2), "exists middle hit"),
  Assertion(exists([2, 1, 3], x -> x matches 2), "exists head hit"),
  Assertion(not(exists([1, 3], x -> x matches 2)), "exists miss"),
  Assertion(forall([1, 2, 3], x -> x matches (1 | 2 | 3)), "forall all true"),
  Assertion(forall([], _ -> False), "forall empty"),
  Assertion(not(forall([1, 2, 3], x -> x matches (1 | 3))), "forall middle failure"),
  ])
"""),
      "GuardedListSearch",
      6
    )

    runBosatsuTest(
      List("""
package GuardedMatchesCoherence

def not(x): False if x else True
def eq_Bool(a, b): b if a else not(b)

test = TestSuite("guarded matches coherence", [
  Assertion(eq_Bool(2 matches 2 if True else False, (2 matches 2) if True else False), "binding-free guard groups like ternary"),
  Assertion(eq_Bool(2 matches 3 if True else False, (2 matches 3) if True else False), "binding-free guard groups like ternary no match"),
  Assertion(eq_Bool(True if (2 matches 2) else False, (2 matches 2) if True else False), "commuted and when both true"),
  Assertion(eq_Bool(True if (2 matches 3) else False, (2 matches 3) if True else False), "commuted and when match is false"),
  Assertion(eq_Bool(False if (2 matches 2) else False, (2 matches 2) if False else False), "commuted and when pred is false"),
  Assertion(eq_Bool([1] matches [x] if x matches 1 else True, True if ([1] matches [x] if x matches 1) else True), "normalized form with bindings true"),
  Assertion(eq_Bool([2] matches [x] if x matches 1 else False, True if ([2] matches [x] if x matches 1) else False), "normalized form with bindings false"),
  ])
"""),
      "GuardedMatchesCoherence",
      7
    )

    runBosatsuTest(
      List("""
package GuardedMatchesParens

def not(x): False if x else True
def eq_Bool(a, b): b if a else not(b)

p1 = [0] matches [1] if ([0] matches [1] if True) else True
p2 = [0] matches [1] if ([0] matches [1] if True else True)

test = TestSuite("guarded matches parens", [
  Assertion(p1, "outer else grouping"),
  Assertion(p2 matches False, "inner else grouping"),
  Assertion(not(eq_Bool(p1, p2)), "explicit parens pick different meanings"),
  ])
"""),
      "GuardedMatchesParens",
      3
    )

    evalTest(
      List("""
package Foo

def hasTwo(as):
  as matches [*_, 2, *_]

main = match (hasTwo([1, 2, 3]), hasTwo([1, 3])):
  case (True, False): 1
  case _: 0
"""),
      "Foo",
      VInt(1)
    )
  }

  test("test generics in defs") {
    evalTest(
      List("""
package Foo

def id(x: a) -> a:
  x

main = id(1)
"""),
      "Foo",
      VInt(1)
    )
  }

  test("exercise struct creation") {
    evalTest(
      List("""
package Foo

struct Bar(a: Int)

main = Bar(1)
"""),
      "Foo",
      VInt(1)
    )

    evalTest(
      List("""
package Foo

struct Bar(a: Int)

# destructuring top-level let
Bar(main) = Bar(1)
"""),
      "Foo",
      VInt(1)
    )

    evalTest(
      List("""
package Foo

struct Bar(a: Int)

# destructuring top-level let
Bar(main: Int) = Bar(1)
"""),
      "Foo",
      VInt(1)
    )

    evalTest(
      List("""
package Foo

struct Bar(a: Int)

y = Bar(1)
# destructuring top-level let
Bar(main: Int) = y
"""),
      "Foo",
      VInt(1)
    )

    evalTestJson(
      List("""
package Foo

struct Bar(a: Int, s: String)

main = Bar(1, "foo")
"""),
      "Foo",
      Json.JObject(
        List("a" -> Json.JNumberStr("1"), "s" -> Json.JString("foo"))
      )
    )
  }

  test("test some type errors") {
    evalFail(List("""
package Foo

main = if True:
  1
else:
  "1"
""")) { case _: PackageError.TypeErrorIn => () }
  }

  test(
    "test the list literals work even when we have conflicting local names"
  ) {
    evalTest(
      List("""
package Foo

struct EmptyList

main = [1, 2]
"""),
      "Foo",
      VList.Cons(VInt(1), VList.Cons(VInt(2), VList.VNil))
    )

    evalTest(
      List("""
package Foo

struct NonEmptyList

main = [1, 2]
"""),
      "Foo",
      VList.Cons(VInt(1), VList.Cons(VInt(2), VList.VNil))
    )

    evalTest(
      List("""
package Foo

def concat_List(a): a

main = concat_List([1, 2])
"""),
      "Foo",
      VList.Cons(VInt(1), VList.Cons(VInt(2), VList.VNil))
    )
  }

  test("check type aligned enum") {
    evalTest(
      List("""
package A

enum GoodOrBad:
  Bad(a: a), Good(a: a)

def unbox(gb: GoodOrBad[a]):
  match gb:
    case Good(g): g
    case Bad(b): b

(main: Int) = unbox(Good(42))
"""),
      "A",
      VInt(42)
    )

    evalTest(
      List("""
package A

enum GoodOrBad:
  Bad(a: a), Good(a: a)

Bad(main) | Good(main) = Good(42)
"""),
      "A",
      VInt(42)
    )
  }

  test("nontotal matches fail even if not at runtime") {
    evalFail(List("""
package Total

enum Opt: Nope, Yep(get)

something = Yep(
  1)

one = match something:
  case Yep(a): a

main = one
""")) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test("unreachable patterns are an error") {
    evalFail(List("""
package Total

enum Opt: Nope, Yep(get)

something = Yep(
  1)

one = match something:
  case Yep(a): a
  case Nope: 0
  case _: 42

main = one
""")) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test(
    "guard canonicalization handles True, False, and locally shadowed True"
  ) {
    evalTest(
      List("""
package GuardCanonTrue

main = match True:
  case _ if True: 1
"""),
      "GuardCanonTrue",
      VInt(1)
    )

    evalFail(List("""
package GuardCanonFalse

main = match True:
  case _ if False: 1
""")) { case PackageError.TotalityCheckError(_, _) => () }

    evalFail(List("""
package GuardCanonShadow

from Bosatsu/Predef import False as True

main = match True:
  case _ if True: 1
""")) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test(
    "pattern guards evaluate correctly in matrix and ordered match compilation"
  ) {
    // matrix path (orthogonal constructor patterns)
    evalTest(
      List("""
package GuardMatrix

main = match Some(1):
  case Some(v) if v.eq_Int(0): 0
  case Some(v) if v.eq_Int(1): 7
  case Some(v): v
  case None: -1
"""),
      "GuardMatrix",
      VInt(7)
    )

    // ordered path (non-orthogonal list glob patterns)
    evalTest(
      List("""
package GuardOrdered

main = match [1, 2, 3]:
  case [*_, 2, *_] if False: 0
  case [*_, 2, *_]: 1
  case _: 2
"""),
      "GuardOrdered",
      VInt(1)
    )
  }

  test("string glob capture before char rest matches with accumulated prefix") {
    evalTest(
      List("""
package StringGlobCapture

def check(s):
  match s:
    case "${prefix}$.{ch}z":
      if prefix matches "ab":
        ch matches .'c'
      else:
        False
    case _:
      False

input = concat_all_String([char_to_String(.'a'), char_to_String(.'b'), char_to_String(.'c'), "z"])
main = check(input)
"""),
      "StringGlobCapture",
      True
    )

    evalTest(
      List("""
package StringGlobCaptureUnicode

def check(s):
  match s:
    case "${prefix}$.{ch}z":
      if prefix matches "é":
        ch matches .'β'
      else:
        False
    case _:
      False

input = concat_all_String([char_to_String(.'é'), char_to_String(.'β'), "z"])
main = check(input)
"""),
      "StringGlobCaptureUnicode",
      True
    )

    evalTest(
      List("""
package StringGlobCaptureNoMatch

def check(s):
  match s:
    case "${prefix}$.{ch}z":
      if prefix matches "ab":
        ch matches .'c'
      else:
        False
    case _:
      True

input = concat_all_String([char_to_String(.'a'), char_to_String(.'b'), char_to_String(.'c')])
main = check(input)
"""),
      "StringGlobCaptureNoMatch",
      True
    )
  }

  test("Leibniz type equality example") {
    evalTest(
      List("""
package A

export just_foo

struct Leib(subst: forall f: * -> *. f[a] -> f[b])

struct Id(a)

def coerce(a, leib):
  Leib(subst) = leib
  Id(b) = subst(Id(a))
  b

# there is really only one (polymorphic) value of Leib
refl = Leib(x -> x)

enum StringOrInt:
  IsStr(s: String, leib: Leib[String, a])
  IsInt(i: Int, leib: Leib[Int, a])

str = IsStr("foo", refl)
int = IsInt(42, refl)

# this takes StringOrInt[a] and returns a
def getValue(v: StringOrInt[a]) -> a:
  match v:
    case IsStr(s, leib): coerce(s, leib)
    case IsInt(i, leib): coerce(i, leib)

just_foo = getValue(str)
main = getValue(int)
"""),
      "A",
      VInt(42)
    )

    // If we leave out the coerce it fails
    evalFail(List("""
package A

struct Leib(subst: forall f. f[a] -> f[b])

# there is really only one (polymorphic) value of Leib
refl = Leib(x -> x)

enum StringOrInt:
  IsStr(s: String, leib: Leib[String, a])
  IsInt(i: Int, leib: Leib[Int, a])

str = IsStr("foo", refl)
int = IsInt(42, refl)

# this takes StringOrInt[a] and returns a
def getValue(v):
  match v:
    case IsStr(s, _): s
    case IsInt(i, _): i

main = getValue(int)
""")) {
      case _: PackageError.KindInferenceError => ()
      case _: PackageError.TypeErrorIn        => ()
    }

  }

  test("overly generic methods fail compilation") {
    evalFail(List("""
package A

# this shouldn't compile, a is too generic
def plus(x: a, y):
  x.add(y)

main = plus(1, 2)
""")) { case _: PackageError.TypeErrorIn => () }
  }

  test(
    "issue 2820: a partial application survives mixed polymorphic recursion"
  ) {
    runBosatsuTest(
      List("""
package Probe/Mixed

struct Box[a](value: a)

def grouped[a](x: a, acc: Int)(xs: List[Int]) -> Int:
  recur xs:
    case []: acc
    case [0, *t]: grouped(Box(x), acc)(t).add(1)
    case [h, *t]: grouped(Box(x), acc.add(h))(t)

# The only ordinary call is inside an argument of the jump.
def nested[a](x: a, acc: Int)(xs: List[Int]) -> Int:
  recur xs:
    case []: acc
    case [h, *t]: nested(Box(x), nested(Box(x), acc.add(h))(t))(t)

p = grouped(1, 0)
test = TestSuite("Mixed", [
  Assertion(p(range(200000)).eq_Int(19999900001), "one pending addition"),
  Assertion(p([2, 0, 3, 0, 4]).eq_Int(11), "reuse the initial accumulator"),
  Assertion(nested(1, 0)([1, 2]).eq_Int(5), "call inside a jump argument"),
])
"""),
      "Probe/Mixed",
      3
    )
  }

  test(
    "issue 2813: a partially applied polymorphic loop starts fresh on each call"
  ) {
    runBosatsuTest(
      List("""
package Probe/Poly

struct Box[a](value: a)

def poly[a](x: a)(xs: List[Int], acc: Int) -> Int:
  loop xs:
    case []: acc
    case [h, *t]: poly(Box(x))(t, acc.add(h))

def count[a](x: a, n: Int)(xs: List[Int]) -> Int:
  loop xs:
    case []: n
    case [_, *t]: count(Box(x), n.add(1))(t)

p = poly(1)
c = count(1, 5)
test = TestSuite("Poly", [
  Assertion(poly(1)(range(200000), 0).eq_Int(19999900000), "long list"),
  Assertion(p([2, 3], 1).eq_Int(poly(1)([2, 3], 1)), "first call"),
  Assertion(p([4], 10).eq_Int(poly(1)([4], 10)), "second call"),
  Assertion(c([2, 3]).eq_Int(7), "update a captured argument"),
  Assertion(c([4]).eq_Int(6), "start from the original capture"),
])
"""),
      "Probe/Poly",
      5
    )
  }

  test("issue 2764: grouped list equality runs in constant stack space") {
    runBosatsuTest(
      List("""
package Check/Eq0

def eq_List(fn: (a, a) -> Bool)(a: List[a], b: List[a]) -> Bool:
  loop (a, b):
    case ([ah, *at], [bh, *bt]) if fn(ah, bh): eq_List(fn)(at, bt)
    case ([], []): True
    else: False

same = eq_List(eq_Int)
test = TestSuite("Eq0", [
  Assertion(eq_List(eq_Int)([1, 2], [1, 2]), "Eq0"),
  Assertion(same(range(100000), range(100000)), "long lists"),
  Assertion(same([1, 2], [1, 3]) matches False, "different elements"),
  Assertion(same([1], [1, 2]) matches False, "different lengths"),
])
"""),
      "Check/Eq0",
      4
    )
  }

  test(
    "issue 2764: a local grouped loop recomputes lets from changing arguments"
  ) {
    evalTest(
      List("""
def total(xs: List[Int]) -> Int:
  def go(acc: Int)(item: Int)(rest: List[Int]) -> Int:
    next = acc.add(item)
    loop rest:
      case []: next
      case [h, *tail]: go(next)(h)(tail)

  go(0)(0)(xs)

main = total([2, 3, 4])
"""),
      "Package0",
      VInt(9)
    )
  }

  test(
    "issue 2764: a grouped recur with one non-tail call recomputes its leading let"
  ) {
    // go is a helper of all its arguments with a loop for the tail call. A
    // `next` computed once outside that loop gives 1001.
    evalTest(
      List("""
def go(acc: Int)(rest: List[Int]) -> Int:
  next = acc.add(1)
  recur rest:
    case []: next
    case [h, *tail]:
      if h.eq_Int(0): go(next)(tail).add(1000)
      else: go(next)(tail)

main = go(0)([1, 0, 3])
"""),
      "Package0",
      VInt(1004)
    )
  }

  // Each of these makes 100000 calls of a grouped loop, more than the stack
  // holds, so a wrong shape fails here and not only in a tree comparison.
  test(
    "issue 2764: a grouped loop around a nested loop runs in constant stack space"
  ) {
    evalTest(
      List("""
def total(acc: Int)(xss: List[List[Int]]) -> Int:
  def sum(xs: List[Int], a: Int) -> Int:
    loop xs:
      case []: a
      case [h, *t]: sum(t, a.add(h))

  loop xss:
    case []: acc
    case [h, *t]: total(sum(h, acc))(t)

main = total(0)([[x, 1] for x in range(100000)])
"""),
      "Package0",
      // the sum of x + 1 for x below 100000
      VInt(BigInt("5000050000"))
    )
  }

  test("issue 2764: a loop over three groups runs in constant stack space") {
    evalTest(
      List("""
def go(step: Int)(acc: Int)(rest: List[Int]) -> Int:
  next = acc.add(step)
  loop rest:
    case []: next
    case [h, *tail]: go(h)(next)(tail)

main = go(0)(0)(range(100000))
"""),
      "Package0",
      // each call adds the item before it, so this is the sum below 100000
      VInt(BigInt("4999950000"))
    )
  }

  test("issue 2764: a forwarding lambda call runs in constant stack space") {
    evalTest(
      List("""
def go(xs: List[Int])(acc: Int, k: Int) -> Int:
  loop xs:
    case []: acc.add(k)
    case [h, *t]: ((x, y) -> go(t)(x, y))(acc.add(h), k)

main = go(range(100000))(0, 1)
"""),
      "Package0",
      VInt(BigInt("4999950001"))
    )
  }

  test("structual recursion is allowed") {
    evalTest(
      List("""
package A

def len(lst, acc):
  loop lst:
    case []: acc
    case [_, *tail]: len(tail, acc.add(1))

main = len([1, 2, 3], 0)
"""),
      "A",
      VInt(3)
    )

    evalTest(
      List("""
package A

enum PNat: One, Even(of: PNat), Odd(of: PNat)

def toInt(pnat):
  recur pnat:
    case One: 1
    case Even(of): toInt(of).mul(2)
    case Odd(of): toInt(of).mul(2).add(1)

main = toInt(Even(Even(One)))
"""),
      "A",
      VInt(4)
    )

    evalFail(List("""
package A

enum Foo: Bar, Baz

def bad(foo):
  recur foo:
    case Bar: 0
    case baz: bad(baz)

main = bad(Bar)
""")) { case PackageError.RecursionError(_, _) => () }

    evalTest(
      List("""
package A

big_list = range(3_000)

main = big_list.foldl_List(0, add)
"""),
      "A",
      VInt((0 until 3000).sum)
    )

    def sumFn(n: Int): Int = if (n <= 0) 0 else { sumFn(n - 1) + n }
    evalTest(
      List("""
package A

enum Nat: Zero, Succ(of: Nat)

def toInt(pnat):
  recur pnat:
    case Zero: 0
    case Succ(n): toInt(n).add(1)

def sum(nat):
  recur nat:
    case Zero: 0
    case Succ(n): sum(n).add(toInt(nat))

main = sum(Succ(Succ(Succ(Zero))))
"""),
      "A",
      VInt(sumFn(3))
    )

    // try with Succ first in the Nat
    evalTest(
      List("""
package A

enum Nat: Zero, Succ(of: Nat)

def toInt(pnat):
  recur pnat:
    case Succ(n): toInt(n).add(1)
    case Zero: 0

def sum(nat):
  recur nat:
    case Succ(n): sum(n).add(toInt(nat))
    case Zero: 0

main = sum(Succ(Succ(Succ(Zero))))
"""),
      "A",
      VInt(sumFn(3))
    )
  }

  test("we can mix literal and enum forms of List") {
    evalTest(
      List("""
package A

def len(lst, acc):
  loop lst:
    case EmptyList: acc
    case [_, *tail]: len(tail, acc.add(1))

main = len([1, 2, 3], 0)
"""),
      "A",
      VInt(3)
    )
    evalTest(
      List("""
package A

def len(lst, acc):
  loop lst:
    case []: acc
    case NonEmptyList(_, tail): len(tail, acc.add(1))

main = len([1, 2, 3], 0)
"""),
      "A",
      VInt(3)
    )
  }

  test("list comphension test") {
    evalTest(
      List("""
package A

main = [x for x in range(4)].foldl_List(0, add)
"""),
      "A",
      VInt(6)
    )
    evalTest(
      List("""
package A

main = [*[x] for x in range(4)].foldl_List(0, add)
"""),
      "A",
      VInt(6)
    )

    evalTest(
      List("""
package A

doub = [(x, x) for x in range(4)]

main = [x.mul(y) for (x, y) in doub].foldl_List(0, add)
"""),
      "A",
      VInt(1 + 4 + 9)
    )
    evalTest(
      List("""
package A

main = [x for x in range(4) if x.eq_Int(2)].foldl_List(0, add)
"""),
      "A",
      VInt(2)
    )

    evalTest(
      List("""
package A

main = [*[x, x] for x in range(4) if x.eq_Int(2)].foldl_List(0, add)
"""),
      "A",
      VInt(4)
    )

    evalTest(
      List("""
package A

def eq_List(lst1, lst2):
  loop lst1:
    case []:
      match lst2:
        case []: True
        case _: False
    case [h1, *t1]:
      match lst2:
        case []: False
        case [h2, *t2]:
          eq_List(t1, t2) if eq_Int(h1, h2) else False

lst1 = [0, 0, 1, 1, 2, 2, 3, 3]
lst2 = [*[x, x] for x in range(4)]
lst3 = [*[y, y] for (_, y) in [(x, x) for x in range(4)]]

main = match (eq_List(lst1, lst2), eq_List(lst1, lst3)):
  case (True, True): 1
  case _           : 0
"""),
      "A",
      VInt(1)
    )
  }

  test("test fib using recursion") {
    evalTest(
      List("""
package A

enum Nat: Z, S(p: Nat)

def fib(n):
  recur n:
    case Z: 1
    case S(Z): 1
    case S(S(n2) as n1): fib(n1).add(fib(n2))

# fib(5) = 1, 1, 2, 3, 5, 8
main = fib(S(S(S(S(S(Z))))))
"""),
      "A",
      VInt(8)
    )

    evalTest(
      List("""
package A

enum Nat[a]: Z, S(p: Nat[a])

def fib(n):
  recur n:
    case Z: 1
    case S(Z): 1
    case S(S(n2) as n1): fib(n1).add(fib(n2))

# fib(5) = 1, 1, 2, 3, 5, 8
main = fib(S(S(S(S(S(Z))))))
"""),
      "A",
      VInt(8)
    )

    evalTest(
      List("""
package A

enum Nat: S(p: Nat), Z

def fib(n):
  recur n:
    case Z: 1
    case S(Z): 1
    case S(S(n2) as n1): fib(n1).add(fib(n2))

# fib(5) = 1, 1, 2, 3, 5, 8
main = fib(S(S(S(S(S(Z))))))
"""),
      "A",
      VInt(8)
    )
  }

  test("test matching the front of a list") {
    evalTest(
      List("""
package A

def bad_len(list):
  recur list:
    case []: 0
    case [*init, _]: bad_len(init).add(1)

main = bad_len([1, 2, 3, 5])
"""),
      "A",
      VInt(4)
    )

    evalTest(
      List("""
package A

def last(list):
  match list:
    case []: -1
    case [*_, s]: s

main = last([1, 2, 3, 5])
"""),
      "A",
      VInt(5)
    )
  }
  test("test a named pattern that doesn't match") {
    evalTest(
      List("""
package A

def bad_len(list):
  recur list:
    case []: 0
    case [2] | [3]: -1
    case [*_, 4 as four]:
      #ignore_binding,
      _ = four
      -1
    case [100, *_]: -1
    case [*init, (_: Int) as last]:
      #ignore binding
      _ = last
      bad_len(init).add(1)

main = bad_len([1, 2, 3, 5])
"""),
      "A",
      VInt(4)
    )
  }
  test("uncurry2") {
    evalTest(
      List("""
package A

struct TwoVar(one, two)

def uncurry2(f: t1 -> t2 -> r) -> (t1, t2) -> r:
  (x1, x2) -> f(x1)(x2)

constructed = uncurry2(x -> y -> TwoVar(x, y))(1, "two")

main = match constructed:
  case TwoVar(1, "two"): "good"
  case _: "bad"
"""),
      "A",
      Str("good")
    )
  }
  test("uncurry3") {
    evalTest(
      List("""
package A

struct ThreeVar(one, two, three)

def uncurry3(f: t1 -> t2 -> t3 -> r) -> (t1, t2, t3) -> r:
  (x1, x2, x3) -> f(x1)(x2)(x3)

constructed = uncurry3(x -> y -> z -> ThreeVar(x, y, z))(1, "two", 3)

main = match constructed:
  case ThreeVar(1, "two", 3): "good"
  case _: "bad"
"""),
      "A",
      Str("good")
    )
  }

  test("dict entries must agree with the base and default to String keys") {
    List(
      "{1: 2}",
      "{1: 2, ..string_Dict}",
      "{1: 2, ..42}",
      "{x: x for x in [1], ..string_Dict}",
      """{x: x for x in [1], ..{1: "a", ..int_Dict}}"""
    ).foreach { expr =>
      evalFail(List(s"package Foo\n\nmain = $expr\n")) {
        case _: PackageError.TypeErrorIn => ()
      }
    }
  }

  test("set items must agree with the base and default to String items") {
    List(
      "{1, 2}",
      "{1, ..string_Set}",
      "{1, ..42}",
      """{1, "a", ..int_Set}""",
      "{x for x in [1]}",
      "{x for x in [1], ..string_Set}",
      // A dict is not a base for a set, and a set is not one for a dict.
      "{1, ..int_Dict}",
      "{1: 2, ..int_Set}"
    ).foreach { expr =>
      evalFail(List(s"package Foo\n\nmain = $expr\n")) {
        case _: PackageError.TypeErrorIn => ()
      }
    }
  }

  test("Set methods") {
    def run(expr: String, expect: Value): Unit =
      evalTest(
        List(s"""
package A

s = {3, 1, 2, 1, ..int_Set}

main = $expr
"""),
        "A",
        expect
      )

    run("s.length_Set()", VInt(3))
    run("""s.length_Set().add({"b", "a"}.length_Set())""", VInt(5))
    run("s.contains_Set(2)", True)
    run("s.contains_Set(4)", False)
    run("s.remove_Set(2).contains_Set(2)", False)
    run("s.add_Set(4).length_Set()", VInt(4))
    run("s.add_all_Set([4, 5, 4]).length_Set()", VInt(5))
    run("s.remove_all_Set([1, 3, 9]).length_Set()", VInt(1))
    run("clear_Set(s).length_Set()", VInt(0))
    run("s.set_to_List()", VList(List(VInt(1), VInt(2), VInt(3))))
    val desc = "empty_Set(Order((x, y) -> cmp_Int(y, x)))"
    run(
      s"{i for i in s.set_to_List() if eq_Int(i, 2) matches False, ..$desc}.set_to_List()",
      VList(List(VInt(3), VInt(1)))
    )
    // A comprehension can take each input apart with a total pattern.
    run(
      "{k for (k, _) in [(5, s), (4, s), (5, s)], ..int_Set}.set_to_List()",
      VList(List(VInt(4), VInt(5)))
    )
  }

  test("a set comprehension needs a pattern that matches every input") {
    evalFail(List("""
package A

main = {x for Some(x) in [Some(1), None], ..int_Set}
""")) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test("Dict methods") {
    evalTest(
      List("""
package A

e = empty_Dict(string_Order)

e1 = e.add_Dict("hello", "world")

main = e1.get_Dict("hello")
"""),
      "A",
      VOption.some(Str("world"))
    )

    evalTest(
      List("""
package A

e = empty_Dict(string_Order)

e1 = e.clear_Dict().add_Dict("hello2", "world2")

main = e1.get_Dict("hello")
"""),
      "A",
      VOption.none
    )

    evalTest(
      List("""
package A

e = empty_Dict(string_Order)

e1 = e.add_Dict("hello", "world")
e2 = e1.remove_Dict("hello")

main = e2.get_Dict("hello")
"""),
      "A",
      VOption.none
    )

    evalTest(
      List("""
package A

e1 = empty_Dict(string_Order).add_Dict("hello", "world")
e2 = e1.add_Dict("hello1", "world1").add_Dict("hello", "again")

# length_Dict counts a key once, and the empty dictionary has none
main = [e2.length_Dict(), e2.remove_Dict("hello").length_Dict(), clear_Dict(e2).length_Dict()]
"""),
      "A",
      VList(List(VInt(2), VInt(1), VInt(0)))
    )

    evalTest(
      List("""
package A

e1 = empty_Dict(string_Order)
e2 = e1.add_Dict("hello", "world").add_Dict("hello1", "world1")
lst = e2.items_Dict()

main = match lst:
  case [("hello", "world"), ("hello1", "world1")]: "good"
  case _: "bad"
"""),
      "A",
      Str("good")
    )

    evalTest(
      List("""
package A

e1 = {}
e2 = e1.add_Dict("hello", "world").add_Dict("hello1", "world1")
lst = e2.items_Dict()

main = match lst:
  case [("hello", "world"), ("hello1", "world1")]: "good"
  case _: "bad"
"""),
      "A",
      Str("good")
    )

    evalTest(
      List("""
package A

e = {
      "hello": "world",
      "hello1":
        "world1" }
lst = e.items_Dict()

main = match lst:
  case [("hello", "world"), ("hello1", "world1")]: "good"
  case _: "bad"
"""),
      "A",
      Str("good")
    )

    evalTest(
      List("""
package A

pairs = [("hello", "world"), ("hello1", "world1")]

e = { k: v for (k, v) in pairs }
lst = e.items_Dict()

main = match lst:
  case [("hello", "world"), ("hello1", "world1")]: "good"
  case _: "bad"
"""),
      "A",
      Str("good")
    )

    evalTest(
      List("""
package A

pairs = [("hello", 42), ("hello1", 24)]

def is_hello(s):
  s.cmp_String("hello") matches EQ

e = { k: v for (k, v) in pairs if is_hello(k) }
lst = e.items_Dict()

main = match lst:
  case [("hello", res)]: res
  case _: -1
"""),
      "A",
      VInt(42)
    )

    evalTestJson(
      List("""
package Foo

bar = {'a': '1', 's': 'foo' }

main = bar
"""),
      "Foo",
      Json.JObject(List("a" -> Json.JString("1"), "s" -> Json.JString("foo")))
    )

    evalTestJson(
      List("""
package Foo

# we need a static type to convert to json
bar: Dict[String, Option[Int]] = {'a': None, 's': None }

main = bar
"""),
      "Foo",
      Json.JObject(List("a" -> Json.JNull, "s" -> Json.JNull))
    )

    evalTestJson(
      List("""
package Foo

bar = {'a': None, 's': Some(1) }

main = bar
"""),
      "Foo",
      Json.JObject(List("a" -> Json.JNull, "s" -> Json.JNumberStr("1")))
    )

    evalTestJson(
      List("""
package Foo

bar = {'a': [], 's': [1] }

main = bar
"""),
      "Foo",
      Json.JObject(
        List(
          "a" -> Json.JArray(Vector.empty),
          "s" -> Json.JArray(Vector(Json.JNumberStr("1")))
        )
      )
    )

    evalTestJson(
      List("""
package Foo

bar = {'a': True, 's': False }

main = bar
"""),
      "Foo",
      Json.JObject(List("a" -> Json.JBool(true), "s" -> Json.JBool(false)))
    )

    evalTestJson(
      List("""
package Foo

main = 1.25
"""),
      "Foo",
      Json.JNumberStr("1.25")
    )

    evalTestJson(
      List("""
package Foo

main = (1, "1", ())
"""),
      "Foo",
      Json.JArray(Vector(Json.JNumberStr("1"), Json.JString("1"), Json.JNull))
    )

    evalTestJson(
      List("""
package Foo

main = [Some(Some(1)), Some(None), None]
"""),
      "Foo",
      Json.JArray(
        Vector(
          Json.JArray(Vector(Json.JNumberStr("1"))),
          Json.JArray(Vector(Json.JNull)),
          Json.JArray(Vector.empty)
        )
      )
    )

    evalTestJson(
      List("""
package Foo

enum FooBar: Foo(foo), Bar(bar)

main = [Foo(1), Bar("1")]
"""),
      "Foo",
      Json.JArray(
        Vector(
          Json.JObject(List("foo" -> Json.JNumberStr("1"))),
          Json.JObject(List("bar" -> Json.JString("1")))
        )
      )
    )
  }

  test("Dict duplicate keys retain the last source-order value") {
    evalTest(
      List("""
package A

literal = {"k": 1, "k": 2}
comprehension = {"k": n for n in [1, 2]}
explicit = empty_Dict(string_Order).add_Dict("k", 1).add_Dict("k", 2)

main = (
  literal.get_Dict("k"),
  comprehension.get_Dict("k"),
  explicit.get_Dict("k"),
)
"""),
      "A",
      Tuple(
        VOption.some(VInt(2)),
        VOption.some(VInt(2)),
        VOption.some(VInt(2))
      )
    )
  }

  test("Dict duplicate keys compare evaluated keys, not key expressions") {
    val expectedItems = VList(
      List(Tuple(Str("k"), VInt(2)), Tuple(Str("other"), VInt(9)))
    )

    evalTest(
      List("""
package A

def items_for(k):
  pairs = [(k, 1), ("other", 9), (concat_all_String(["", k]), 2)]
  literal = {k: 1, "other": 9, concat_all_String(["", k]): 2}
  comprehension = {key: value for (key, value) in pairs}
  explicit = pairs.foldl_List(
    empty_Dict(string_Order),
    (dict, (key, value)) -> dict.add_Dict(key, value))
  (literal.items_Dict(), comprehension.items_Dict(), explicit.items_Dict())

main = items_for("k")
"""),
      "A",
      Tuple(expectedItems, expectedItems, expectedItems)
    )
  }

  test("Dict comprehensions insert only the entries their filter keeps") {
    evalTest(
      List("""
package A

kept = {"k": n for n in [1, 2, 3] if n.cmp_Int(3) matches LT}
none_kept = {"k": n for n in [1, 2, 3] if n.cmp_Int(0) matches LT}

main = (kept.get_Dict("k"), none_kept.items_Dict())
"""),
      "A",
      Tuple(VOption.some(VInt(2)), VList.VNil)
    )
  }

  test("json handling of Nat special case") {
    evalTestJson(
      List("""
package Foo

enum Nat: Z, S(n: Nat)

main = [Z, S(Z), S(S(Z))]
"""),
      "Foo",
      Json.JArray(
        Vector(Json.JNumberStr("0"), Json.JNumberStr("1"), Json.JNumberStr("2"))
      )
    )
  }

  test("json with backticks") {
    evalTestJson(
      List("""
package Foo

struct Foo(`struct`, `second key`, `enum`, `def`)

`package` = 2

main = Foo(1, `package`, 3, 4)
"""),
      "Foo",
      Json.JObject(
        List(
          ("struct" -> Json.JNumberStr("1")),
          ("second key" -> Json.JNumberStr("2")),
          ("enum" -> Json.JNumberStr("3")),
          ("def" -> Json.JNumberStr("4"))
        )
      )
    )
  }

  test("test operators") {
    evalTest(
      List("""
package A

operator + = add
operator * = mul

main = 1 + 2 * 3
"""),
      "A",
      VInt(7)
    )
  }

  test("patterns in lambdas") {
    runBosatsuTest(
      List("""
package A

# you can't write x: Int -> x.add(1)
# since Int -> looks like a type
# you need to protect it in a ( )
inc: Int -> Int = x -> x.add(1)
inc2: Int -> Int = (x: Int) -> x.add(1)

test = Assertion(inc(1).eq_Int(inc2(1)), "inc(1) == 2")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

def inc(x: Int): x.add(1)

test = Assertion(inc(1).eq_Int(2), "inc(1) == 2")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

struct Foo(v)

inc = Foo(x) -> x.add(1)

test0 = Assertion(inc(Foo(1)).eq_Int(2), "inc(Foo(1)) == 2")

enum FooBar: F(x), B(x)

inc2 = (F(x) | B(x), Foo(y)) -> x.add(y)
test1 = Assertion(inc2(F(1), Foo(1)).eq_Int(2), "inc2(F(1), Foo(1)) == 2")
test2 = Assertion(inc2(B(1), Foo(1)).eq_Int(2), "inc2(B(1), Foo(1)) == 2")

# with an outer tuple wrapping
inc3 = ((F(x) | B(x), Foo(y))) -> x.add(y)
test3 = Assertion(inc3((F(1), Foo(1))).eq_Int(2), "inc3((F(1), Foo(1))) == 2")
test4 = Assertion(inc3((B(1), Foo(1))).eq_Int(2), "inc3((B(1), Foo(1))) == 2")

# with a custom struct
struct Pair(x, y)
inc4 = Pair(F(x) | B(x), Foo(y)) -> x.add(y)
test5 = Assertion(inc4(Pair(F(1), Foo(1))).eq_Int(2), "inc4(Pair(F(1), Foo(1))) == 2")
test6 = Assertion(inc4(Pair(B(1), Foo(1))).eq_Int(2), "inc4(Pair(B(1), Foo(1))) == 2")

suite = TestSuite("match tests", [test0, test1, test2, test3, test4, test5, test6])
"""),
      "A",
      7
    )

    runBosatsuTest(
      List("""
package A

struct Foo(v)

def inc(Foo(x)): x.add(1)

test0 = Assertion(inc(Foo(1)).eq_Int(2), "inc(Foo(1)) == 2")

enum FooBar: F(x), B(x)

def inc2(F(x) | B(x), Foo(y)): x.add(y)
test1 = Assertion(inc2(F(1), Foo(1)).eq_Int(2), "inc2(F(1), Foo(1)) == 2")
test2 = Assertion(inc2(B(1), Foo(1)).eq_Int(2), "inc2(B(1), Foo(1)) == 2")

# with an outer tuple wrapping
def inc3((F(x) | B(x), Foo(y))): x.add(y)
test3 = Assertion(inc3((F(1), Foo(1))).eq_Int(2), "inc3((F(1), Foo(1))) == 2")
test4 = Assertion(inc3((B(1), Foo(1))).eq_Int(2), "inc3((B(1), Foo(1))) == 2")

# with a custom struct
struct Pair(x, y)
def inc4(Pair(F(x) | B(x), Foo(y))): x.add(y)
test5 = Assertion(inc4(Pair(F(1), Foo(1))).eq_Int(2), "inc4(Pair(F(1), Foo(1))) == 2")
test6 = Assertion(inc4(Pair(B(1), Foo(1))).eq_Int(2), "inc4(Pair(B(1), Foo(1))) == 2")

suite = TestSuite("match tests", [test0, test1, test2, test3, test4, test5, test6])
"""),
      "A",
      7
    )
  }

  test("pattern example from pair to triple") {
    runBosatsuTest(
      List("""
package A

struct Pair(f, s)
struct Trip(f, s, t)

Trip(a, b, c) = match Pair(1, "two"):
  case Pair(f, s): Trip(3, s, f)

bgood = match b:
  case "two": True
  case _: False

tests = TestSuite("test triple",
  [ Assertion(a.eq_Int(3), "a == 3"),
    Assertion(bgood, b),
    Assertion(c.eq_Int(1), "c == 1") ])
"""),
      "A",
      3
    )
  }

  test("regression from a map_List/list comprehension example from snoble") {
    runBosatsuTest(
      List("""
package RecordSet/Library

enum RowEntry[w]:
  REBool(value: w[Bool])
  REInt(value: w[Int])
  REString(value: w[String])

struct RecordField[t](name: String, to_entry: forall w: * -> *. w[t] -> RowEntry[w])
struct RecordValue[t](value: t)
struct RecordGetter[shape, t](
  field: shape[RecordField] -> RecordField[t],
  value: shape[RecordValue] -> RecordValue[t]
)
struct RecordRowEntry[w, t](row_entry: RowEntry[w])

struct RecordSet[shape](
  fields: shape[RecordField],
  rows: List[shape[RecordValue]],
  getters: shape[RecordGetter[shape]],
  traverse: forall w1: * -> *, w2: * -> *. shape[w1] -> (forall ss. w1[ss] -> w2[ss]) -> shape[w2],
  record_to_list: forall w: * -> *. shape[RecordRowEntry[w]] -> List[RowEntry[w]]
)

def get[shape: (* -> *) -> *, t](sh: shape[RecordValue], RecordGetter(_, getter): RecordGetter[shape, t]) -> t:
  RecordValue(result) = sh.getter()
  result

def create_field[shape: (* -> *) -> *, t](rf: RecordField[t], fn: shape[RecordValue] -> t):
 RecordGetter(_ -> rf, sh -> RecordValue(fn(sh)))

def list_of_rows[shape: (* -> *) -> *](RecordSet(fields, rows, getters, traverse, record_to_list): RecordSet[shape]):
  def getter_to_row_entry(row: shape[RecordValue]):
    (result_fn: forall tt. RecordGetter[shape, tt] -> RecordRowEntry[RecordValue, tt]) = RecordGetter(get_field, get_value) ->
      RecordField(_, to_entry) = get_field(fields)
      RecordRowEntry(to_entry(get_value(row)))
    result_fn
  # This code should work the same if, map_List or list comprehension, but didn't previously
  #rows.map_List(row -> record_to_list(getters.traverse(getter_to_row_entry(row))))
  [record_to_list(getters.traverse()(getter_to_row_entry(row))) for row in rows]

struct RestructureOutput[shape1, shape2](
  reshaperFields: shape1[RecordField] -> shape2[RecordField],
  reshaperValues: shape1[RecordValue] -> shape2[RecordValue],
  getters: shape2[RecordGetter[shape2]],
  traverse: forall w1: * -> *, w2: * -> *. shape2[w1] -> (forall ss. w1[ss] -> w2[ss]) -> shape2[w2],
  record_to_list: forall w: * -> *. shape2[RecordRowEntry[w]] -> List[RowEntry[w]]
)
def restructure[
    shape1: (* -> *) -> *,
    shape2: (* -> *) -> *
  ](RecordSet(fields, rows, getters, _, _): RecordSet[shape1], f: shape1[RecordGetter[shape1]] -> RestructureOutput[shape1, shape2]) -> RecordSet[shape2]:
  RestructureOutput(reshaperF, reshaperV, new_getters, traverse, record_to_list) = f(getters)
  RecordSet(reshaperF(fields), rows.map_List(reshaperV), new_getters, traverse, record_to_list)

def concat_records(RecordSet(fields, rows, getters, traverse, record_to_list), more_rows):
  RecordSet(fields, rows.concat_List(more_rows), getters, traverse, record_to_list)

struct NilShape[w: * -> *]
struct PS[t, rest, w](left: w[t], right: rest[w])

new_record_set = RecordSet(NilShape, [], NilShape, NilShape -> _ -> NilShape, NilShape -> [])

(ps_end: forall t: (* -> *) -> *. RestructureOutput[t, NilShape]) = RestructureOutput(
  _ -> NilShape,
  _ -> NilShape,
  NilShape,
  _ -> _ -> NilShape,
  _ -> []
)

def ps[
    shape1: (* -> *) -> *,
    shape2: (* -> *) -> *,
    t
](
  RecordGetter(fF, fV): RecordGetter[shape1, t],
  RestructureOutput(reshaper1F, reshaper1V, getters1, traverse1, record_to_list1): RestructureOutput[shape1, shape2]):
  getters2 = getters1.traverse1()(RecordGetter(f1, v1) -> RecordGetter(PS(_, sh2) -> f1(sh2), PS(_, sh2) -> v1(sh2)))
  RestructureOutput(
    sh1 -> PS(fF(sh1), reshaper1F(sh1)),
    sh1 -> PS(fV(sh1), reshaper1V(sh1)),
    PS(RecordGetter(PS(x,_) -> x, PS(x,_) -> x), getters2),
    PS(x, sh2) -> g -> PS(g(x), sh2.traverse1()(g)),
    PS(RecordRowEntry(row_entry), sh2) -> [row_entry].concat_List(record_to_list1(sh2))
  )

def string_field[shape: (* -> *) -> *](name, fn: shape[RecordValue] -> String): RecordField(name, REString).create_field(fn)
def int_field[shape: (* -> *) -> *](name, fn: shape[RecordValue] -> Int): RecordField(name, REInt).create_field(fn)
def bool_field[shape: (* -> *) -> *](name, fn: shape[RecordValue] -> Bool): RecordField(name, REBool).create_field(fn)

##################################################

def and(x, y):
  y if x else False

operator && = and

def equals(compare, x, y):
  compare(x,y) matches EQ

def cmp_Bool(x, y):
  match (x, y):
    case (True, False): GT
    case (False, True): LT
    case _: EQ

def equal_List(is_equal, l1, l2):
  recur l1:
    case []: match l2:
      case []: True
      case _: False
    case [h1, *r1]: match l2:
      case []: False
      case [h2, *r2]: is_equal(h1, h2) && equal_List(is_equal, r1, r2)

def equal_RowEntry(re1, re2):
  match (re1, re2):
    case (REBool(RecordValue(x1)), REBool(RecordValue(x2))): cmp_Bool.equals(x1, x2)
    case (REInt(RecordValue(x1)), REInt(RecordValue(x2))): cmp_Int.equals(x1, x2)
    case (REString(RecordValue(x1)), REString(RecordValue(x2))): cmp_String.equals(x1, x2)
    case _: False

equal_rows = (a, b) -> equal_List(equal_RowEntry, a, b)

##################################################

rs_empty = new_record_set.restructure(
  _ -> ps("String field".string_field(_ -> ""),
  ps("Int field".int_field(_ -> 0),
  ps("Bool field".bool_field(_ -> True),
  ps_end))))

rs = rs_empty.concat_records([PS(RecordValue("a"), PS(RecordValue(1), PS(RecordValue(False), NilShape)))])

rs0 = rs.restructure(PS(a, PS(b, PS(c, _))) -> ps(c, ps(b, ps(a, ps("Plus 2".int_field( r -> r.get(b).add(2) ), ps_end)))))

tests = TestSuite("reordering",
  [
    Assertion(equal_rows.equal_List(rs0.list_of_rows(), [[REBool(RecordValue(False)), REInt(RecordValue(1)), REString(RecordValue("a")), REInt(RecordValue(3))]]), "swap")
  ]
)
"""),
      "RecordSet/Library",
      1
    )
  }

  test("exercise total matching inside of a struct with a list") {
    runBosatsuTest(
      List("""package A

struct ListWrapper(items: List[a], b: Bool)

w = ListWrapper([], True)

ListWrapper([*_], r) = w

tests = Assertion(r, "match with total list pattern")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""package A

struct ListWrapper2(items: List[a], others: List[b], b: Bool)

w = ListWrapper2([], [], True)

ListWrapper2(_, _, r) = w

tests = Assertion(r, "match with total list pattern")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""package A

struct ListWrapper(items: List[(a, b)], b: Bool)

w = ListWrapper([], True)

ListWrapper(_, r) = w

tests = Assertion(r, "match with total list pattern")
"""),
      "A",
      1
    )
  }

  test("test scoping bug (issue #311)") {

    runBosatsuTest(
      List("""package A

struct Foo(x, y)

Foo { x, ... } = Foo(42, "42")

tests = TestSuite("test record",
  [
    Assertion(x.eq_Int(42), "x == 42"),
  ])
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""package A

struct Foo(x, y)

a = Foo(42, "42")
x = match a:
  case Foo(y, _): y

tests = TestSuite("test record",
  [
    Assertion(x.eq_Int(42), "x == 42"),
  ])
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""package A

struct Foo(x, y)

a = Foo(42, "42")
x = match a:
  case Foo(y, _): y

def add_x(a):
  # note x has a closure over a, but
  # evaluated here the local a might
  # shadow in the case of the bug
  add(a, x)

# should be 43
y = add_x(1)

tests = TestSuite("test record",
  [
    Assertion(y.eq_Int(43), "y == 43"),
  ])
"""),
      "A",
      1
    )

  }

  test("test ordered shadowing issue #328") {
    runBosatsuTest(
      List("""package A

one = 1

two = one.add(1)

one = "one"

good = match (one, two):
  case ("one", 2): True
  case _:     False

tests = TestSuite("test",
  [
    Assertion(good, ""),
  ])
"""),
      "A",
      1
    )

    // test record syntax
    runBosatsuTest(
      List("""package A

struct Foo(one)

one = 1

two = one.add(1)

foo = Foo { one }

one = "one"

good = match (one, two, foo):
  case ("one", 2, Foo(1)): True
  case _:     False

tests = TestSuite("test",
  [
    Assertion(good, ""),
  ])
"""),
      "A",
      1
    )

    // test local shadowing of a duplicate
    runBosatsuTest(
      List("""package A

one = 1

two = one.add(1)

incA = one -> one.add(1)
def incB(one): one.add(1)

one = "one"

good = match (one, two, incA(0), incB(1)):
  case ("one", 2, 1, 2): True
  case _:     False

tests = TestSuite("test",
  [
    Assertion(good, ""),
  ])
"""),
      "A",
      1
    )

    // test an example using a predef function, like add
    runBosatsuTest(
      List("""package A
export add

# this should be add from predef
two = add(1, 1)

def add(x, y):
  x.sub(y)

good = match two:
  case 2: True
  case _:     False

tests = TestSuite("test",
  [
    Assertion(good, ""),
  ])
"""),
      "A",
      1
    )
  }

  test("test meta escape bug") {
    runBosatsuTest(
      List("""
package A

struct Build[f]
struct File

def useList(args: List[Build[File]]):
  # ignore args
  _ = args
  True

check = useList([])

tests = Assertion(check, "none")
"""),
      "A",
      1
    )
  }

  test("test parsing type annotations") {
    runBosatsuTest(
      List("""
package A

x: Int = 1

y = (
  z: Int = x
  z
)

tests = Assertion(y.eq_Int(x), "none")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

x: Int = 1

y = (
  z: Int = x
  z: Int
)

tests = Assertion(y.eq_Int(x), "none")
"""),
      "A",
      1
    )
  }

  test("improve coverage of typedexpr normalization") {
    runBosatsuTest(
      List("""
package A

enum MyBool: T, F
main = match T:
  case T: (x -> x)(True)
  case F: False

tests = Assertion(main, "t1")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

f = _ -> True

fn = x -> f(x)

# trigger an optimization to remove y
tests = Assertion(fn((y = 1
# ignore y
_ = y
2)), "t1")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

def inc(x):
  w = 1
  y = x
  z = y
  y = w
  z.add(y)

tests = Assertion(inc(1).eq_Int(2), "t1")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

w = 1

def inc(x):
  match w:
    case 1:
      y = x
      z = y
      y = w
      z.add(y)
    case x: x

tests = Assertion(inc(1).eq_Int(2), "t1")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package QueueTest

struct Queue[a](front: List[a], back: List[a])

def fold_Queue(Queue(f, b): Queue[a], binit: b, fold_fn: (b, a) -> b) -> b:
  front = f.foldl_List(binit, fold_fn)
  b.reverse_List().foldl_List(front, fold_fn)

test = Assertion(Queue([1], [2]).fold_Queue(0, add).eq_Int(3), "foldQueue")
"""),
      "QueueTest",
      1
    )

    runBosatsuTest(
      List("""
package A

three = (x = 1
y -> x.add(y))(2)

test = Assertion(three.eq_Int(3), "let inside apply")
"""),
      "A",
      1
    )

    runBosatsuTest(
      List("""
package A

substitute = (
  x = 40
  y = x.add(1)
  y.add(1)
)

test = Assertion(substitute.eq_Int(42), "basis substitution")
"""),
      "A",
      1
    )
  }

  test("we can use .( ) to get |> like syntax for lambdas") {
    runBosatsuTest(
      List("""
package A

three = 2.(x -> add(x, 1))()

test = Assertion(three.eq_Int(3), "let inside apply")
"""),
      "A",
      1
    )
  }

  test("recursion check with _ pattern: issue 573") {
    runBosatsuTest(
      List("""
package VarSet/Recursion

test = Assertion(True, "")

enum Thing:
  Thing1, Thing2(a: Int, t: Thing)

def bar(y, _: String, x):
  loop x:
    case Thing1: y
    case Thing2(i, t): bar(i, "boom", t)
"""),
      "VarSet/Recursion",
      1
    )
  }

  test("test some complex list patterns, issue 574") {
    runBosatsuTest(
      List("""
package Foo

out = match [(True, 2), (True, 0)]:
  case [*_, (True, x), *_, (False, _)]: x
  case [*_, (True, _), *_, (_, y)]: y
  case _: -1

test = Assertion(out.eq_Int(0), "")
"""),
      "Foo",
      1
    )
  }

  test("Match on constructors from another package") {
    runBosatsuTest(
      """
package Foo

export FooE()

enum FooE: Foo1, Foo2
""" ::
        """
package Bar

from Foo import Foo1, Foo2

x = Foo1
m = match x:
      case Foo1: True
      case Foo2: False

test = Assertion(m, "x matches Foo1")
""" :: Nil,
      "Bar",
      1
    )
  }

  test("ill-kinded functions fail to compile") {

    evalFail(List("""
package Foo

struct RecordValue[t](value: t)
struct RecordGetter[shape, t](
  value: shape[RecordValue] -> RecordValue[t]
)

# shape is (* -> *) -> *
def get[shape](sh: shape[RecordValue], RecordGetter(getter): RecordGetter[shape, t]) -> t:
  RecordValue(result) = sh.getter()
  result
""")) { case _: PackageError.TypeErrorIn => () }
  }

  test("test quicklook example") {
    runBosatsuTest(
      List("""
package Foo

export comp, ignore

def f(fn: forall a. List[a] -> List[a]) -> Int:
  fn([1]).foldl_List(0, (x, _) -> x.add(1))

def g(b: Bool) -> (forall a. List[a] -> List[a]):
  match b:
    case True: x -> x
    case False: _ -> []

h = b -> f(g(b))

def id(a): a
def single(a): [a]    

def foo1(fn) -> Int:
  fn.foldl_List(0, (x, _) -> x.add(1))

def foo2(fn: List[forall a. a -> a]) -> Int:
  fn.foldl_List(0, (x, _) -> x.add(1))

count0 = foo1(single(id))
count = foo2(single(id))

single_id1: forall a. List[a -> a] = single(id)
single_id2: List[forall a. a -> a] = single(id)

struct Pair1(fst: a, snd: a)

pair = Pair1(single_id1, single_id2)

comp = x -> f(g(x))

ignore: exists a. a = (pair, h, count, foo1, count0)

test = Assertion(True, "")
"""),
      "Foo",
      1
    )
  }

  test("example from issue #264") {
    runBosatsuTest(
      """
package SubsumeTest

def lengths(l1: List[Int], l2: List[String], maybeFn: Option[forall tt. List[tt] -> Int]):
  match maybeFn:
    case Some(fn): fn(l1).add(fn(l2))
    case None: 0

def lengths2(l1: List[Int], l2: List[String], maybeFn: forall tt. Option[List[tt] -> Int]):
  match maybeFn:
    case Some(fn): fn(l1).add(fn(l2))
    case None: 0

test = Assertion(lengths([], [], None).add(lengths2([], [], None)) matches 0, "test")

# this is a test that doesn't forget that we have the empty list:
x = match []:
      case []: 0
      case [h, *_]: (h: forall a. a)
    """ :: Nil,
      "SubsumeTest",
      1
    )
  }

  test("declaring a generic parameter works fine") {
    runBosatsuTest(
      List("""
package Generic

enum NEList[a: +*]:
  One(head: a)
  Many(head: a, tail: NEList[a])  

def head(nel: NEList[a]) -> a:
  match nel:
    case One(a) | Many(a, _): a

test = Assertion(head(One(True)), "")
"""),
      "Generic",
      1
    )

    runBosatsuTest(
      List("""
package Generic

enum NEList[a: +*]:
  One(head: a)
  Many(head: a, tail: NEList[a])  

def head[a](nel: NEList[a]) -> a:
  match nel:
    case One(a) | Many(a, _): a

test = Assertion(head(One(True)), "")
"""),
      "Generic",
      1
    )

    // With recursion
    runBosatsuTest(
      List("""
package Generic

enum NEList[a: +*]:
  One(head: a)
  Many(head: a, tail: NEList[a])  

def last(nel: NEList[a]) -> a:
  loop nel:
    case One(a): a
    case Many(_, tail): last(tail)

test = Assertion(last(One(True)), "")
"""),
      "Generic",
      1
    )

    // With recursion
    runBosatsuTest(
      List("""
package Generic

enum NEList[a: +*]:
  One(head: a)
  Many(head: a, tail: NEList[a])  

def last[a](nel: NEList[a]) -> a:
  loop nel:
    case One(a): a
    case Many(_, tail): last(tail)

test = Assertion(last(One(True)), "")
"""),
      "Generic",
      1
    )
  }

  test("support polymorphic recursion") {
    runBosatsuTest(
      List("""
package PolyRec

test = Assertion(True, "")         

enum Nat: NZero, NSucc(n: Nat)

def poly_rec(count: Nat, a: a) -> a:
    recur count:
        case NZero: a
        case NSucc(prev):
          # make a call with a different type
          (_, b) = poly_rec(prev, ("foo", a))
          b
"""),
      "PolyRec",
      1
    )

    runBosatsuTest(
      List("""
package PolyRec

test = Assertion(True, "")         

enum Nat: NZero, NSucc(n: Nat)

def call(a):
    def poly_rec(count: Nat, a: a) -> a:
        recur count:
            case NZero: a
            case NSucc(prev):
              # make a call with a different type
              (_, b) = poly_rec(prev, ("foo", a))
              b
    # call a polymorphic recursion internally to exercise different code paths
    poly_rec(NZero, a)
"""),
      "PolyRec",
      1
    )

  }

  test("polymorphic recursion runs in non-tail position") {
    evalTest(
      List("""
package PolyRec

enum Nat: Z, S(prev: Nat)

struct Box[a](value: a)

def box_more[a](count: Nat, box: Box[a]) -> Nat:
  recur count:
    case Z: Z
    case S(prev): S(box_more(prev, Box(box)))

def to_int(n: Nat) -> Int:
  recur n:
    case Z: 0
    case S(prev): to_int(prev).add(1)

start = S(S(S(Z)))
main = to_int(box_more(start, Box("x")))
"""),
      "PolyRec",
      VInt(3)
    )
  }

  test("recursion on continuations") {
    evalTest(
      List("""
package A
enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> Int)

def map(ca: Cont, fn: Int -> Int) -> Cont:
  Next(cont -> fn(cont(ca)))

b = Item(1).map(x -> x.add(1))

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn):
      cont_fn(cont -> loop(cont))

v = loop(b)
main = v
"""),
      "A",
      VInt(2)
    )

    // Generic version
    evalTest(
      List("""
package A

export ignore

enum Cont[a: *]:
  Item(a: a)
  Next(use: (Cont[a] -> a) -> a)

def map[a](ca: Cont[a], fn: a -> a) -> Cont[a]:
  Next(cont -> fn(cont(ca)))

def loop[a](box: Cont[a]) -> a:
  recur box:
    case Item(a): a
    case Next(cont_fn): cont_fn(loop)

loopgen: forall a. Cont[a] -> a = loop

ignore: exists a. a = loopgen

b: Cont[Int] = Item(1).map(x -> x.add(1))
main: Int = loop(b)
"""),
      "A",
      VInt(2)
    )

    // this example also exercises polymorphic recursion
    evalTest(
      List("""
package A
enum Box[a: +*]:
  Item(a: a)
  Next(fn: forall res. (forall b. (Box[b], b -> a) -> res) -> res)

b = Item(1)

def loop[a](box: Box[a]) -> a:
  recur box:
    case Item(a): a
    case Next(cont): cont((bx, fn) -> fn(loop(bx)))

v = loop(b)
main = v
"""),
      "A",
      VInt(1)
    )
  }

  test("test character literals") {
    runBosatsuTest(
      List("""
package Foo

good1 = match .'x':
  case .'y': False
  case .'x': True
  case _: False

test1 = Assertion(good1, "simple match")

just_x = .'x'
good2 = match "$.{just_x}":
  case "$.{x}": x matches .'x'
  case _: False

test2 = Assertion(good2, "interpolation match")

def last(str) -> Option[Char]:
  match str:
    case "": None
    case "${_}$.{c}": Some(c)

test3 = Assertion(last("foo") matches Some(.'o'), "last test")   
all = TestSuite("chars", [test1, test2, test3])
"""),
      "Foo",
      3
    )
  }

  test("test universal quantified list match") {
    runBosatsuTest(
      List("""
package Foo

empty: (forall a. List[a]) = []

res = match empty:
  case []: 0
  case [_, *_]: 1

test = Assertion(res matches 0, "one")
"""),
      "Foo",
      1
    )

  }

  test("existential quantification in a match") {
    runBosatsuTest(
      List("""
package Foo
export maybeMapped, FreeF

enum FreeF[a]:
  Pure(a: a)
  Mapped(tup: exists b. (FreeF[b], b -> a))

def pure(a: a) -> FreeF[a]: Pure(a)
def map[a, b](f: FreeF[a], fn: a -> b) -> FreeF[b]:
  tup: exists x. (FreeF[x], x -> b) = (f, fn)
  Mapped(tup)

def maybeMapped[a](f: FreeF[a]) -> exists b. Option[(FreeF[b], b -> a)]:
  match f:
    case Mapped(e_print): Some(e_print)
    case _: None

def run[a](fa: FreeF[a]) -> a:
  recur fa:
    case Pure(a): a
    case Mapped((prev, fn)):
      fn(run(prev))

res = run(pure(0).map(x -> x.add(1)))
test = Assertion(res matches 1, "one")
"""),
      "Foo",
      1
    )

    runBosatsuTest(
      List("""
package Foo

enum ListE[a]:
  Empty
  Cons(a: a, tail: exists b. (b, ListE[b]))

def cons[a, b](tup: (a, b), tail: ListE[b]) -> ListE[a]:
  (a, b) = tup
  Cons(a, (b, tail))

def uncons[a](l: ListE[a]) -> exists b. Option[((a, b), ListE[b])]: 
  match l:
    case Empty: None
    case Cons(a, (b, t)): Some(((a, b), t))

res = cons((1, 0), Empty).uncons()
test = Assertion(res matches Some(((1, _), Empty)), "one")
"""),
      "Foo",
      1
    )
  }

  // Issue #2597: these typed trees name a hidden type from inside the pack
  // of an enclosing existential. This runs them through the stages after
  // type checking.
  test("a hidden type opened inside the pack that names it evaluates") {
    runBosatsuTest(
      List("""
package Foo

struct Box[a](get: a)
type Hide = exists a. (a, a -> Int)

def keep(h: Hide) -> exists c. Box[(Int -> c, c -> Int)]:
  Box(
    match h:
      case (x, f): (_ -> x, f))

def beside(h: exists a. a) -> exists c. forall a. (List[a], c):
  ([], h)

h: Hide = (41, x -> x.add(1))

res = match keep(h):
  case Box((mk, f)): f(mk(0))

size = match beside(3):
  case ([], _): 0
  case _: 1

tests = TestSuite("hidden types inside a pack", [
  Assertion(res matches 42, "a match inside the pack"),
  Assertion(size matches 0, "a name beside an operand under a forall"),
])
"""),
      "Foo",
      2
    )
  }

  // Follow-up to issue #2597: the branches of these matches each pack a
  // witness of their own, and the match is opened as a package. This runs
  // those trees through the stages after type checking.
  test("a match whose branches pack their own witnesses evaluates") {
    runBosatsuTest(
      List("""
package Foo

struct Box[a](get: a)
enum Foo: Bar[b](x: b, f: b -> Int), Baz

def pick(b: Bool) -> exists c. Box[(c, c -> Int)]:
  Box(
    match b:
      case True: (1, (x: Int) -> x.add(41))
      case False: ("a", (_: String) -> 2))

def run(b: Bool) -> Int:
  Box((x, f)) = pick(b)
  f(x)

def unbar(foo: Foo) -> exists c. Box[(c, c -> Int)]:
  Box(
    match foo:
      case Bar(x, f): (x, f)
      case Baz: (1, (x: Int) -> x))

def bar(foo: Foo) -> Int:
  Box((x, f)) = unbar(foo)
  f(x)

def items(b: Option[Bool]) -> exists c. Box[List[c]]:
  Box(
    match b:
      case None: []
      case Some(True): [1]
      case Some(False): ["a", "b"])

def size(b: Option[Bool]) -> Int:
  Box(xs) = items(b)
  xs.foldl_List(0, (n, _) -> n.add(1))

tests = TestSuite("matches that are packages", [
  Assertion(run(True) matches 42, "the first branch"),
  Assertion(run(False) matches 2, "the second branch"),
  Assertion(bar(Bar("abc", _ -> 7)) matches 7, "a hidden type a pattern binds"),
  Assertion(bar(Baz) matches 1, "beside one that binds none"),
  Assertion(size(None) matches 0, "a branch with no witness"),
  Assertion(size(Some(False)) matches 2, "beside ones with witnesses"),
])
"""),
      "Foo",
      6
    )
  }

  test("existential quantification in enum branch type params") {
    runBosatsuTest(
      List("""
package Foo
export maybeMapped, FreeF

enum FreeF[a]:
  Pure(a: a)
  Mapped[b](prev: FreeF[b], fn: b -> a)

def pure(a: a) -> FreeF[a]: Pure(a)
def map[a, b](f: FreeF[a], fn: a -> b) -> FreeF[b]:
  Mapped(f, fn)

def maybeMapped[a](f: FreeF[a]) -> exists b. Option[(FreeF[b], b -> a)]:
  match f:
    case Mapped(prev, fn): Some((prev, fn))
    case _: None

def run[a](fa: FreeF[a]) -> a:
  recur fa:
    case Pure(a): a
    case Mapped(prev, fn):
      fn(run(prev))

res = run(pure(0).map(x -> x.add(1)))
test = Assertion(res matches 1, "one")
"""),
      "Foo",
      1
    )
  }

  test("match branches pack their own witness of exists a. (a, a -> b)") {
    // A def's result type is per call, so each branch can hide its own type,
    // and the function a branch packs is only ever applied to the value of
    // the same branch.
    runBosatsuTest(
      List("""
package Foo

def mk[b](flag: Bool, fi: Int -> b, fs: String -> b) -> exists a. (a, a -> b):
  match flag:
    case True: ((1, fi): exists a. (a, a -> b))
    case False: (("s", fs): exists a. (a, a -> b))

# the same without annotating the branches
def mk2[b](flag: Bool, fi: Int -> b, fs: String -> b) -> exists a. (a, a -> b):
  match flag:
    case True: (1, fi)
    case False: ("s", fs)

# a lambda checked against the same per call type
mk3: Bool -> (exists a. (a, a -> Int)) = flag -> (1, x -> x.add(1)) if flag else ("s", _ -> 10)

def use(p: exists a. (a, a -> b)) -> b:
  (v, f) = p
  f(v)

def inc(x: Int) -> Int: x.add(1)
def ten(_: String) -> Int: 10

test = TestSuite("packed witnesses", [
  Assertion(use(mk(True, inc, ten)) matches 2, "mk True"),
  Assertion(use(mk(False, inc, ten)) matches 10, "mk False"),
  Assertion(use(mk2(True, inc, ten)) matches 2, "mk2 True"),
  Assertion(use(mk2(False, inc, ten)) matches 10, "mk2 False"),
  Assertion(use(mk3(True)) matches 2, "mk3 True"),
  Assertion(use(mk3(False)) matches 10, "mk3 False"),
])
"""),
      "Foo",
      6
    )
  }

  test("test non-base 10 literals") {
    runBosatsuTest(
      List("""
package Foo

test = TestSuite("bases",
  [
    Assertion(0x10 matches 16, "1"),
    Assertion(0X10 matches 16, "2"),
    Assertion(0o10 matches 8, "3"),
    Assertion(0O10 matches 8, "4"),
    Assertion(0b10 matches 2, "5"),
    Assertion(0B10 matches 2, "6"),
    Assertion(16 matches 0x10, "7"),
    Assertion(16 matches 0X10, "8"),
    Assertion(8 matches 0o10, "9"),
    Assertion(8 matches 0O10, "10"),
    Assertion(2 matches 0b10, "11"),
    Assertion(2 matches 0B10, "12"),
  ])
"""),
      "Foo",
      12
    )
  }

  test("test nested if matches") {
    runBosatsuTest(
      List("""
package Foo

export fn

def fn(x):
  if x matches True: False
  elif x matches False: True
  else: False

test = Assertion(fn(False), "")
"""),
      "Foo",
      1
    )
  }

  test(
    "conditional matches in if/elif and ternary evaluate like explicit matches"
  ) {
    runBosatsuTest(
      List("""
package Foo

def pick(left, right, flag):
  if left matches Some(x):
    x
  elif right matches Some(y):
    y
  elif flag:
    99
  else:
    0

def guarded(opt):
  if opt matches Some(x) if x.mod_Int(2) matches 0:
    x
  else:
    77

test = TestSuite("conditional matches", [
  Assertion(pick(Some(1), Some(2), False) matches 1, "first arm"),
  Assertion(pick(None, Some(2), False) matches 2, "elif binding arm"),
  Assertion(pick(None, None, True) matches 99, "boolean fallback arm"),
  Assertion(pick(None, None, False) matches 0, "else arm"),
  Assertion(guarded(Some(4)) matches 4, "guard pass"),
  Assertion(guarded(Some(3)) matches 77, "guard fail"),
  Assertion(guarded(None) matches 77, "pattern fail"),
  Assertion((int_to_String(v) if Some(5) matches Some(v) else "miss") matches "5", "ternary true"),
  Assertion((int_to_String(v) if None matches Some(v) else "miss") matches "miss", "ternary false")
])
"""),
      "Foo",
      9
    )
  }

  test("match branch MatchGuards evaluate like explicit nested matches") {
    runBosatsuTest(
      List("""
package Foo

def split_even(i: Int) -> (Int, Int):
  (i, i.mod_Int(2))

def guarded(pair):
  match pair:
    case (x, y) if split_even(x) matches (even_x, 0):
      add(even_x, y)
    case (_, 0):
      99
    case (_, y):
      y

def explicit(pair):
  match pair:
    case (x, y):
      match split_even(x):
        case (even_x, 0):
          add(even_x, y)
        case _:
          match pair:
            case (_, 0):
              99
            case (_, y):
              y

def guarded_with_inner(pair):
  match pair:
    case (x, y) if split_even(x) matches (even_x, 0) if y.mod_Int(2) matches 1:
      add(even_x, y)
    case (_, y):
      y

def explicit_with_inner(pair):
  match pair:
    case (x, y):
      match split_even(x):
        case (even_x, 0) if y.mod_Int(2) matches 1:
          add(even_x, y)
        case _:
          y

test = TestSuite("match branch MatchGuards", [
  Assertion(guarded((4, 2)).eq_Int(explicit((4, 2))), "success"),
  Assertion(guarded((3, 0)).eq_Int(explicit((3, 0))), "guard pattern failure reaches later branch"),
  Assertion(guarded((3, 2)).eq_Int(explicit((3, 2))), "guard pattern failure reaches fallback"),
  Assertion(guarded_with_inner((4, 1)).eq_Int(explicit_with_inner((4, 1))), "inner guard success"),
  Assertion(guarded_with_inner((4, 2)).eq_Int(explicit_with_inner((4, 2))), "inner guard failure")
])
"""),
      "Foo",
      5
    )
  }

  test("MatchGuard shadowing preserves closure semantics after normalization") {
    runBosatsuTest(
      List("""
package Foo

def shadow_fn():
  n -> n.add(100)

def closure_guarded(y, cond):
  f = z -> y.add(z)
  match cond:
    case 0 if shadow_fn() matches f if f(1).eq_Int(101):
      f(2)
    case _:
      f(3)

def closure_explicit(y, cond):
  f = z -> y.add(z)
  match cond:
    case 0:
      match shadow_fn():
        case f if f(1).eq_Int(101):
          f(2)
        case _:
          f(3)
    case _:
      f(3)

test = TestSuite("MatchGuard shadowing", [
  Assertion(closure_guarded(10, 0).eq_Int(closure_explicit(10, 0)), "shadowed closure binder matches explicit nested match"),
  Assertion(closure_guarded(10, 0).eq_Int(102), "shadowed closure binder keeps inner lambda calls"),
  Assertion(closure_guarded(10, 1).eq_Int(closure_explicit(10, 1)), "outer fallback still uses captured closure")
])
"""),
      "Foo",
      3
    )
  }

  test(
    "MatchGuard shadowing keeps explicit loop/recur slots through normalization"
  ) {
    runBosatsuTest(
      List("""
package Foo

enum Nat: Z, S(prev: Nat)

def to_int(n: Nat) -> Int:
  recur n:
    case Z: 0
    case S(prev): to_int(prev).add(1)

def keep_nat(n: Nat) -> Option[Nat]:
  Some(n)

def guarded(n: Nat, x: Nat) -> Nat:
  loop (n, x):
    case (S(prev), _) if keep_nat(prev) matches Some(x):
      guarded(prev, x)
    case (_, final_x):
      final_x

def explicit(n: Nat, x: Nat) -> Nat:
  loop (n, x):
    case (S(prev), _):
      match keep_nat(prev):
        case Some(x):
          explicit(prev, x)
        case _:
          x
    case (_, final_x):
      final_x

start_n = S(S(Z))
start_x = S(S(S(Z)))

test = TestSuite("MatchGuard loop/recur shadowing", [
  Assertion(
    to_int(guarded(start_n, start_x)).eq_Int(to_int(explicit(start_n, start_x))),
    "guarded loop matches explicit nested match"
  ),
  Assertion(
    to_int(guarded(start_n, start_x)).eq_Int(0),
    "shadowed recur slot follows the inner MatchGuard binder"
  )
])
"""),
      "Foo",
      2
    )
  }

  test(
    "explicit boolean recursive guards keep guard binders local to the guard"
  ) {
    runBosatsuTest(
      List("""
package Foo

enum Nat: Z, S(prev: Nat)

def to_int(n: Nat) -> Int:
  recur n:
    case Z: 0
    case S(prev): to_int(prev).add(1)

def keep_nat(n: Nat) -> Option[Nat]:
  Some(n)

def use_nat(n: Nat) -> Bool:
  match n:
    case Z: True
    case S(_): True

def id_nat(n: Nat) -> Nat:
  n

def match_loop(n: Nat, x: Nat) -> Nat:
  loop (n, x):
    case (S(prev), _) if keep_nat(prev) matches Some(x):
      match_loop(prev, x)
    case (_, final_x):
      final_x

def bool_loop(n: Nat, x: Nat) -> Nat:
  loop (n, x):
    case (S(prev), _) if (match keep_nat(prev):
      case Some(x): use_nat(x)
      case _: False):
      bool_loop(prev, x)
    case (_, final_x):
      final_x

def explicit_bool_loop(n: Nat, x: Nat) -> Nat:
  loop (n, x):
    case (S(prev), _) if (match keep_nat(prev):
      case Some(inner_x): use_nat(inner_x)
      case _: False):
      explicit_bool_loop(prev, x)
    case (_, final_x):
      final_x

def bool_recur(n: Nat, x: Nat) -> Nat:
  recur n:
    case S(prev) if (match keep_nat(prev):
      case Some(x): use_nat(x)
      case _: False):
      id_nat(bool_recur(prev, x))
    case _:
      x

def explicit_bool_recur(n: Nat, x: Nat) -> Nat:
  recur n:
    case S(prev) if (match keep_nat(prev):
      case Some(inner_x): use_nat(inner_x)
      case _: False):
      id_nat(explicit_bool_recur(prev, x))
    case _:
      x

start_n = S(S(Z))
start_x = S(S(S(Z)))

test = TestSuite("recursive bool guards", [
  Assertion(
    to_int(match_loop(start_n, start_x)).eq_Int(0),
    "whole-guard matches still shadow the recur slot"
  ),
  Assertion(
    to_int(bool_loop(start_n, start_x)).eq_Int(to_int(explicit_bool_loop(start_n, start_x))),
    "explicit boolean loop guard matches explicit guard evaluation"
  ),
  Assertion(
    to_int(bool_loop(start_n, start_x)).eq_Int(3),
    "explicit boolean loop guard keeps the outer branch binder"
  ),
  Assertion(
    to_int(bool_recur(start_n, start_x)).eq_Int(to_int(explicit_bool_recur(start_n, start_x))),
    "explicit boolean recur guard matches explicit guard evaluation"
  ),
  Assertion(
    to_int(bool_recur(start_n, start_x)).eq_Int(3),
    "explicit boolean recur guard keeps the outer branch binder"
  )
])
"""),
      "Foo",
      5
    )
  }

  test("List and Option skip callbacks with and without optimization") {
    val client = """package ShortCircuit
      |from Bosatsu/List import any_List, all_List, find_List, sort_List, split_at_List
      |from Bosatsu/Option import get_or_else_Option, or_else_Option, if_Some, map_Option
      |
      |external def unexpected(n: Int) -> Int
      |
      |def pred(n: Int) -> Bool:
      |  if eq_Int(n, 0): True
      |  else: eq_Int(unexpected(n), 0)
      |
      |main = (
      |  any_List([0, 1], pred),
      |  all_List([0, 2], n -> not(pred(n))),
      |  find_List([0, 3], pred),
      |  get_or_else_Option(Some(1), () -> unexpected(4)),
      |  or_else_Option(Some(2), () -> Some(unexpected(5))),
      |  if_Some(None, n -> Some(unexpected(n))),
      |  map_Option(None, unexpected),
      |  sort_List([(1, 0), (0, 1), (1, 2)], ((x, _), (y, _)) -> cmp_Int(x, y)) matches [(0, 1), (1, 0), (1, 2)],
      |  split_at_List([1, 2, 3], 1) matches ([1], [2, 3]),
      |  split_at_List([], 0) matches ([], []),
      |)
      |""".stripMargin
    val inputs = NonEmptyList
      .of(
        Predef.loadFileInCompile("test_workspace/List.bosatsu"),
        Predef.loadFileInCompile("test_workspace/Option.bosatsu"),
        client
      )
      .map { source =>
        val pack = Parser.unsafeParse(Package.parser, source)
        ((pack.name.asString, LocationMap(source)), pack)
      }
    val name = PackageName.parts("ShortCircuit")
    val externals = Predef.jvmExternals.add(
      name,
      Identifier.Name("unexpected"),
      FfiCall.Fn1(n => fail(s"evaluated skipped callback with $n"))
    )
    val expected = Tuple(
      True,
      False,
      VOption.some(VInt(0)),
      VInt(1),
      VOption.some(VInt(2)),
      VOption.none,
      VOption.none,
      True,
      True,
      True
    )
    List(CompileOptions.NoOptimize, CompileOptions.Default).foreach { options =>
      val pm = PackageMap
        .typeCheckParsed(inputs, Nil, "<predef>", options)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
      val (result, _) = LibraryEvaluation
        .fromPackageMap(pm, externals)
        .evaluateMainValue(name)
        .fold(err => fail(err.toString), identity)
      assertEquals(result.value, expected: Value)
    }
  }

  test("array externals evaluate") {
    runBosatsuTest(
      List(
        """
package Bosatsu/Num/Int64

export Int64, int_low_bits_to_Int64, int64_to_Int, eq_Int64

external type Int64
external def int_low_bits_to_Int64(i: Int) -> Int64
external def int64_to_Int(i: Int64) -> Int
external def eq_Int64(a: Int64, b: Int64) -> Bool
""",
        """
package Bosatsu/Num/Float64

from Bosatsu/Predef import eq_Float64 as eq_Float64_predef

export eq_Float64, float64_bits_to_Int, int_to_Float64, is_nan

external def float64_bits_to_Int(x: Float64) -> Int
external def int_to_Float64(i: Int) -> Float64

def is_nan(x: Float64) -> Bool: eq_Float64_predef(x, .NaN)

def eq_Float64(a, b): eq_Float64_predef(a, b)
""",
        """
package Bosatsu/Array

from Bosatsu/Num/Float64 import (
  eq_Float64,
  float64_bits_to_Int,
  int_to_Float64,
  is_nan,
)
from Bosatsu/Num/Int64 import (
  Int64,
  eq_Int64,
  int64_to_Int,
  int_low_bits_to_Int64,
)

external type Array[a: +*]

external empty_Array: forall a. Array[a]
external def tabulate_Array[a](n: Int64, fn: Int64 -> a) -> Array[a]
external def list_to_Array[a](xs: List[a]) -> Array[a]
external def length_Array[a](ary: Array[a]) -> Int64
external def get_map_Array[a, b](ary: Array[a], idx: Int64, default: Int64 -> b, fn: a -> b) -> b
external def foldl_Array[a, b](ary: Array[a], init: b, fn: (b, a) -> b) -> b
external def foldl_with_index_Array[a, b](ary: Array[a], init: b, fn: (b, a, Int64) -> b) -> b
external def foldr_Array[a, b](ary: Array[a], fn: (a, b) -> b, init: b) -> b
external def map_Array[a, b](ary: Array[a], fn: a -> b) -> Array[b]
external def map_with_index_Array[a, b](ary: Array[a], fn: (a, Int64) -> b) -> Array[b]
external def filter_Array[a](ary: Array[a], fn: a -> Bool) -> Array[a]
external def flat_map_Array[a, b](ary: Array[a], fn: a -> Array[b]) -> Array[b]
external def zip_map_Array[a, b, c](left: Array[a], right: Array[b], fn: (a, b) -> c) -> Array[c]
external def zip_foldl_Array[a, b, c](left: Array[a], right: Array[b], init: c, fn: (c, a, b) -> c) -> c
external def zip_sumf_Array[a, b](left: Array[a], right: Array[b], fn: (a, b) -> Float64) -> Float64
external def set_or_self_Array[a](ary: Array[a], idx: Int64, value: a) -> Array[a]
external def insert_or_self_Array[a](ary: Array[a], idx: Int64, item: a) -> Array[a]
external def remove_or_self_Array[a](ary: Array[a], idx: Int64) -> Array[a]
external def sort_Array[a](ary: Array[a], fn: (a, a) -> Comparison) -> Array[a]
external def concat_all_Array[a](arrays: List[Array[a]]) -> Array[a]
external def slice_Array[a](ary: Array[a], start: Int64, end: Int64) -> Array[a]

# The library defines these six the same way.
def array_to_List[a](ary: Array[a]) -> List[a]:
  foldr_Array(ary, (item, tail) -> [item, *tail], [])

def get_or_else_Array[a](ary: Array[a], idx: Int64, default: Int64 -> a) -> a:
  get_map_Array(ary, idx, default, item -> item)

def sumf_Array(ary: Array[Float64]) -> Float64:
  zip_sumf_Array(ary, ary, (item, _) -> item)

def sumsqf_Array(ary: Array[Float64]) -> Float64:
  zip_sumf_Array(ary, ary, mulf)

def dotf_Array(left: Array[Float64], right: Array[Float64]) -> Float64:
  zip_sumf_Array(left, right, mulf)

def append_Array[a](ary: Array[a], item: a) -> Array[a]:
  insert_or_self_Array(ary, length_Array(ary), item)

def i64(i: Int) -> Int64:
  int_low_bits_to_Int64(i)

def range_from_Array(start: Int, end: Int) -> Array[Int]:
  tabulate_Array(i64(end.sub(start)), idx -> add(start, int64_to_Int(idx)))

def cmp_pair(left: (Int, String), right: (Int, String)) -> Comparison:
  (li, _) = left
  (ri, _) = right
  cmp_Int(li, ri)

a5 = tabulate_Array(5i64, int64_to_Int)
a5_tail = slice_Array(a5, 2i64, 5i64)
f5 = map_Array(a5, int_to_Float64)
f3 = map_Array(range_from_Array(10, 13), int_to_Float64)

tests = TestSuite("array eval", [
  Assertion(array_to_List(a5) matches [0, 1, 2, 3, 4], "tabulate"),
  Assertion(eq_Int64(length_Array(a5), 5i64), "size"),
  Assertion(array_to_List(tabulate_Array(-3i64, int64_to_Int)) matches [], "tabulate negative"),
  Assertion(get_or_else_Array(a5, 20i64, int64_to_Int) matches 20, "get_or forwards miss idx"),
  Assertion(get_or_else_Array(a5_tail, 0i64, int64_to_Int) matches 2, "slice index is relative"),
  Assertion(foldl_Array(a5, 0, add) matches 10, "fold"),
  Assertion(
    foldl_with_index_Array(
      a5_tail,
      0,
      (acc, x, idx) -> add(acc, add(x, int64_to_Int(idx)))
    ) matches 12,
    "foldl_with_index"
  ),
  Assertion(foldr_Array(a5, (x, acc) -> sub(x, acc), 0) matches 2, "foldr"),
  Assertion(
    array_to_List(map_with_index_Array(a5_tail, (x, idx) -> sub(x, int64_to_Int(idx)))) matches [2, 2, 2],
    "map_with_index"
  ),
  Assertion(array_to_List(filter_Array(a5, x -> x.mod_Int(2) matches 0)) matches [0, 2, 4], "filter"),
  Assertion(
    array_to_List(flat_map_Array(a5_tail, x -> list_to_Array([x, x.add(20)]))) matches [2, 22, 3, 23, 4, 24],
    "flat_map slice"
  ),
  Assertion(
    array_to_List(zip_map_Array(a5, range_from_Array(10, 13), (x, y) -> add(x, y))) matches [10, 12, 14],
    "zip_map"
  ),
  Assertion(
    zip_foldl_Array(a5, range_from_Array(10, 13), 0, (acc, x, y) -> add(acc, add(x, y))) matches 36,
    "zip_foldl"
  ),
  Assertion(
    zip_foldl_Array(empty_Array, a5, 99, (acc, x, y) -> add(acc, add(x, y))) matches 99,
    "zip_foldl empty prefix"
  ),
  Assertion(
    eq_Float64(zip_sumf_Array(a5, range_from_Array(10, 13), (x, y) -> int_to_Float64(mul(x, y))), 35.0),
    "zip_sumf"
  ),
  Assertion(eq_Float64(sumf_Array(empty_Array), 0.0), "sumf empty"),
  Assertion(eq_Float64(sumsqf_Array(empty_Array), 0.0), "sumsqf empty"),
  Assertion(eq_Float64(dotf_Array(empty_Array, f3), 0.0), "dotf empty prefix"),
  Assertion(eq_Float64(sumf_Array(f5), 10.0), "sumf"),
  Assertion(eq_Float64(sumsqf_Array(f5), 30.0), "sumsqf"),
  Assertion(eq_Float64(dotf_Array(f5, f3), 35.0), "dotf"),
  Assertion(eq_Float64(dotf_Array(list_to_Array([∞]), list_to_Array([1.0, .NaN])), ∞), "dotf truncates"),
  Assertion(float64_bits_to_Int(sumf_Array(list_to_Array([-0.0]))) matches 0x8000_0000_0000_0000, "negative zero"),
  Assertion(is_nan(sumf_Array(list_to_Array([.NaN, 1.0]))), "nan propagates"),
  Assertion(array_to_List(set_or_self_Array(a5, 1i64, 9)) matches [0, 9, 2, 3, 4], "set in range"),
  Assertion(array_to_List(insert_or_self_Array(a5_tail, 1i64, 9)) matches [2, 9, 3, 4], "insert in a slice"),
  Assertion(array_to_List(insert_or_self_Array(a5_tail, 4i64, 9)) matches [2, 3, 4], "insert out of range"),
  Assertion(array_to_List(remove_or_self_Array(a5_tail, 1i64)) matches [2, 4], "remove in a slice"),
  Assertion(array_to_List(remove_or_self_Array(a5_tail, 3i64)) matches [2, 3, 4], "remove out of range"),
  Assertion(array_to_List(append_Array(a5_tail, 9)) matches [2, 3, 4, 9], "append to a slice"),
  Assertion(array_to_List(slice_Array(a5, 1i64, 4i64)) matches [1, 2, 3], "slice"),
  Assertion(array_to_List(concat_all_Array([a5, tabulate_Array(2i64, int64_to_Int)])) matches [0, 1, 2, 3, 4, 0, 1], "concat"),
  Assertion(
    array_to_List(
      sort_Array(
        list_to_Array([(1, "a"), (0, "z"), (1, "b"), (1, "c")]),
        cmp_pair
      )
    ) matches [(0, "z"), (1, "a"), (1, "b"), (1, "c")],
    "sort"
  ),
])
"""
      ),
      "Bosatsu/Array",
      33
    )
  }

  test("bytes externals evaluate") {
    runBosatsuTest(
      List(
        """
package Bosatsu/Num/Int64

export Int64, add_Int64, int_low_bits_to_Int64, int64_to_Int

external type Int64
external def add_Int64(a: Int64, b: Int64) -> Int64
external def int_low_bits_to_Int64(i: Int) -> Int64
external def int64_to_Int(i: Int64) -> Int
""",
        """
package Bosatsu/Array

export (
  Array,
  list_to_Array,
  array_to_List,
)

external type Array[a: +*]

external def list_to_Array[a](xs: List[a]) -> Array[a]
external def foldr_Array[a, b](ary: Array[a], fn: (a, b) -> b, init: b) -> b

def array_to_List[a](ary: Array[a]) -> List[a]:
  foldr_Array(ary, (item, tail) -> [item, *tail], [])
""",
        """
package Bosatsu/Bytes

from Bosatsu/Array import Array, list_to_Array, array_to_List
from Bosatsu/Num/Int64 import (
  Int64,
  add_Int64,
  int64_to_Int,
  int_low_bits_to_Int64 as i64,
)

external type Bytes

external empty_Bytes: Bytes
external def tabulate_Bytes(n: Int64, fn: Int64 -> Int64) -> Bytes
external def int_List_to_Bytes(ints: List[Int]) -> Bytes
external def int_Array_to_Bytes(ints: Array[Int]) -> Bytes
external def bytes_to_Int_Array(bytes: Bytes) -> Array[Int]
external def length_Bytes(bytes: Bytes) -> Int64
external def get_map_Bytes[a](bytes: Bytes, idx: Int64, default: Int64 -> a, fn: Int64 -> a) -> a
external def foldl_Bytes[a](bytes: Bytes, init: a, fn: (a, Int64) -> a) -> a
external def foldr_Bytes[a](bytes: Bytes, fn: (Int64, a) -> a, init: a) -> a
external def concat_all_Bytes(chunks: List[Bytes]) -> Bytes
external def slice_Bytes(bytes: Bytes, start: Int64, end: Int64) -> Bytes
external def starts_with_Bytes(bytes: Bytes, prefix: Bytes) -> Bool
external def ends_with_Bytes(bytes: Bytes, suffix: Bytes) -> Bool
external def index_of_Bytes(bytes: Bytes, needle: Bytes, start: Int64) -> Option[Int64]

# The library defines these two the same way.
def bytes_to_Int_List(bytes: Bytes) -> List[Int]:
  foldr_Bytes(bytes, (byte, tail) -> [int64_to_Int(byte), *tail], [])

def get_or_else_Bytes(bytes: Bytes, idx: Int64, default: Int64 -> Int64) -> Int64:
  get_map_Bytes(bytes, idx, default, byte -> byte)

def get_Bytes(bytes: Bytes, idx: Int64) -> Option[Int]:
  get_map_Bytes(bytes, idx, _ -> None, x -> Some(int64_to_Int(x)))

def find(bytes: Bytes, needle: Bytes, start: Int) -> Option[Int]:
  match index_of_Bytes(bytes, needle, i64(start)):
    case Some(at): Some(int64_to_Int(at))
    case None: None

b = int_List_to_Bytes([-1, 0, 1, 255, 256, 257])

tests = TestSuite("bytes eval", [
  Assertion(bytes_to_Int_List(b) matches [255, 0, 1, 255, 0, 1], "normalize"),
  Assertion(array_to_List(bytes_to_Int_Array(b)) matches [255, 0, 1, 255, 0, 1], "to array"),
  Assertion(int64_to_Int(length_Bytes(b)) matches 6, "size"),
  Assertion(get_Bytes(b, 1i64) matches Some(0), "get some"),
  Assertion(get_Bytes(b, 6i64) matches None, "get none"),
  Assertion(int64_to_Int(get_or_else_Bytes(b, 100i64, _ -> 7i64)) matches 7, "get_or"),
  Assertion(int64_to_Int(foldl_Bytes(b, 0i64, add_Int64)) matches 512, "foldl"),
  Assertion(bytes_to_Int_List(slice_Bytes(b, 1i64, 4i64)) matches [0, 1, 255], "slice"),
  Assertion(
    bytes_to_Int_List(tabulate_Bytes(3i64, idx -> add_Int64(idx, 255i64))) matches [255, 0, 1],
    "tabulate"
  ),
  Assertion(starts_with_Bytes(b, int_List_to_Bytes([255, 0])), "starts_with"),
  Assertion(ends_with_Bytes(b, int_List_to_Bytes([0, 1])), "ends_with"),
  Assertion(find(b, int_List_to_Bytes([1, 255]), 0) matches Some(2), "find"),
  Assertion(find(b, int_List_to_Bytes([]), -3) matches Some(0), "find empty"),
  Assertion(
    bytes_to_Int_List(concat_all_Bytes([int_List_to_Bytes([1]), int_List_to_Bytes([2, 3]), empty_Bytes])) matches [1, 2, 3],
    "concat"
  ),
  Assertion(
    bytes_to_Int_List(int_Array_to_Bytes(list_to_Array([511, -1, 0, 1]))) matches [255, 255, 0, 1],
    "from array"
  ),
])
"""
      ),
      "Bosatsu/Bytes",
      15
    )
  }

  test("lazy externals evaluate") {
    runBosatsuTest(
      List(
        """
package Bosatsu/Lazy

export (Lazy, lazy, get_Lazy)

external type Lazy[a: +*]

external def lazy[a](fn: Unit -> a) -> Lazy[a]
external def get_Lazy[a](l: Lazy[a]) -> a
""",
        """
package LazyEval

from Bosatsu/Lazy import Lazy, lazy, get_Lazy

def force_twice[a](l: Lazy[a]) -> (a, a):
  (get_Lazy(l), get_Lazy(l))

tests = TestSuite("lazy eval", [
  Assertion(get_Lazy(lazy(_ -> 1)) matches 1, "force"),
  Assertion(force_twice(lazy(_ -> 2)) matches (2, 2), "force twice"),
  Assertion(get_Lazy(lazy(_ -> (1, "x"))) matches (1, "x"), "tuple"),
])
"""
      ),
      "LazyEval",
      3
    )
  }

  test("lazy runtime memoizes and is non-strict") {
    var calls = 0
    val thunk = FnValue { case NonEmptyList(_, _) =>
      calls += 1
      VInt(42)
    }

    val lazyValue = PredefImpl.lazy_Lazy(thunk)
    assertEquals(calls, 0)
    assertEquals(PredefImpl.get_Lazy(lazyValue), VInt(42))
    assertEquals(calls, 1)
    assertEquals(PredefImpl.get_Lazy(lazyValue), VInt(42))
    assertEquals(calls, 1)
  }

  test("lazy runtime retries after failed force") {
    var calls = 0
    val thunk = FnValue { case NonEmptyList(_, _) =>
      calls += 1
      if (calls == 1) throw new RuntimeException("boom")
      else VInt(7)
    }

    val lazyValue = PredefImpl.lazy_Lazy(thunk)
    val _ = intercept[RuntimeException](PredefImpl.get_Lazy(lazyValue))
    assertEquals(calls, 1)
    assertEquals(PredefImpl.get_Lazy(lazyValue), VInt(7))
    assertEquals(PredefImpl.get_Lazy(lazyValue), VInt(7))
    assertEquals(calls, 2)
  }

  test("prog constructors keep flat_map and recover as written") {
    val pureFn = FnValue { case NonEmptyList(a, _) =>
      PredefImpl.prog_pure(a)
    }
    val raiseFn = FnValue { case NonEmptyList(a, _) =>
      PredefImpl.prog_raise_error(a)
    }

    // Every runner pushes one frame per bind, so each must see the same
    // tree to spend its turn budget at the same points.
    val innerFlat =
      PredefImpl.prog_flat_map(PredefImpl.prog_pure(VInt(1)), pureFn)
    val outerFlat = PredefImpl.prog_flat_map(innerFlat, pureFn).asSum
    assertEquals(outerFlat.variant, 2)
    assertEquals(outerFlat.get(0), innerFlat)
    assertEquals(outerFlat.get(1), pureFn)

    val innerRecover =
      PredefImpl.prog_recover(PredefImpl.prog_raise_error(Str("boom")), raiseFn)
    val outerRecover = PredefImpl.prog_recover(innerRecover, raiseFn).asSum
    assertEquals(outerRecover.variant, 3)
    assertEquals(outerRecover.get(0), innerRecover)
    assertEquals(outerRecover.get(1), raiseFn)
  }

  test("binds nested on the left run without growing the JVM stack") {
    val depth = 100000
    val inc = FnValue {
      case NonEmptyList(VInt(n), _) =>
        PredefImpl.prog_pure(VInt(n.intValue + 1))
      case other => fail(s"expected an integer: ${other.show}")
    }
    val maps = (0 until depth).foldLeft(PredefImpl.prog_pure(VInt(0))) {
      (acc, _) => PredefImpl.prog_flat_map(acc, inc)
    }
    assertEquals(PredefImpl.runProg(maps).result, Right(VInt(depth)))

    val reraise = FnValue { case NonEmptyList(a, _) =>
      PredefImpl.prog_raise_error(a)
    }
    val fails =
      (0 until depth).foldLeft(PredefImpl.prog_raise_error(Str("boom"))) {
        (acc, _) => PredefImpl.prog_recover(acc, reraise)
      }
    assertEquals(PredefImpl.runProg(fails).result, Left(Str("boom")))
  }

  test("prog black_box evaluates to unit and composes with flat_map") {
    val observed = PredefImpl.prog_black_box(VInt(123))
    assertEquals(PredefImpl.runProg(observed).result, Right(UnitValue))

    val continueWith = FnValue { case NonEmptyList(_, _) =>
      PredefImpl.prog_pure(VInt(99))
    }
    val chained = PredefImpl.prog_flat_map(observed, continueWith)
    assertEquals(PredefImpl.runProg(chained).result, Right(VInt(99)))
  }

  test("prog var allocates on run and preserves sequential semantics") {
    val alloc = PredefImpl.prog_new_var(VInt(1))

    val firstCell = PredefImpl.runProg(alloc).result match {
      case Right(value) => value
      case Left(err)    =>
        fail(s"unexpected error allocating first var: ${err.show}")
    }
    val secondCell = PredefImpl.runProg(alloc).result match {
      case Right(value) => value
      case Left(err)    =>
        fail(s"unexpected error allocating second var: ${err.show}")
    }

    assertNotEquals(firstCell, secondCell)
    assertEquals(
      PredefImpl.runProg(PredefImpl.prog_var_get(firstCell)).result,
      Right(VInt(1))
    )
    assertEquals(
      PredefImpl.runProg(PredefImpl.prog_var_set(firstCell, VInt(2))).result,
      Right(UnitValue)
    )
    assertEquals(
      PredefImpl.runProg(PredefImpl.prog_var_swap(firstCell, VInt(5))).result,
      Right(VInt(2))
    )

    val updateFn = FnValue { case NonEmptyList(current, _) =>
      Tuple(PredefImpl.add(current, VInt(1)), PredefImpl.mul(current, VInt(10)))
    }
    assertEquals(
      PredefImpl
        .runProg(PredefImpl.prog_var_modify(firstCell, updateFn))
        .result,
      Right(VInt(50))
    )
    assertEquals(
      PredefImpl.runProg(PredefImpl.prog_var_get(firstCell)).result,
      Right(VInt(6))
    )
  }

  test("prog var helper functions compose in Bosatsu code") {
    val progPack = Predef.loadFileInCompile("test_workspace/Prog.bosatsu")
    val progVarPack = """
package ProgVarEval

from Bosatsu/Prog import ProgTest, await, get, get_and_update, modify, new_var, pure, set, swap, update, update_and_get

tests = ProgTest(_ -> (
    v <- new_var(1).await()
    initial <- get(v).await()
    _ <- set(v, 2).await()
    after_set <- get(v).await()
    swapped <- swap(v, 5).await()
    modify_result <- modify(v, current -> (add(current, 1), mul(current, 10))).await()
    old_value <- get_and_update(v, current -> add(current, 3)).await()
    new_value <- update_and_get(v, current -> mul(current, 2)).await()
    _ <- update(v, current -> sub(current, 1)).await()
    final <- get(v).await()
    pure(
      TestSuite(
        "prog var",
        [
          Assertion(initial matches 1, "initial"),
          Assertion(after_set matches 2, "get after set"),
          Assertion(swapped matches 2, "swap returns old value"),
          Assertion(modify_result matches 50, "modify returns projection"),
          Assertion(old_value matches 6, "get_and_update returns old value"),
          Assertion(new_value matches 18, "update_and_get returns new value"),
          Assertion(final matches 17, "update changes final state")
        ]
      )
    )
  ))
"""

    runBosatsuTest(List(progPack, progVarPack), "ProgVarEval", 7)
  }

  // The same scenarios run on the Python and C runners. Each one fixes
  // its interleaving with gates, so every backend must agree on the result.
  test("the Prog concurrency scenarios pass on the evaluator") {
    runBosatsuTest(
      List(
        Predef.loadFileInCompile("test_workspace/Prog.bosatsu"),
        Predef.loadFileInCompile(
          "test_workspace/Bosatsu/Prog/Concurrent.bosatsu"
        ),
        Predef.loadFileInCompile("test_workspace/Bosatsu/Eval.bosatsu"),
        Predef.loadFileInCompile("test_workspace/Bosatsu/Lazy.bosatsu"),
        Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Error.bosatsu"),
        Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Time.bosatsu"),
        Predef.loadFileInCompile(
          "test_workspace/Bosatsu/Prog/ConcurrentTest.bosatsu"
        )
      ),
      "Bosatsu/Prog/ConcurrentTest",
      71
    )
  }

  // IO/Path uses Bytes operations on native paths. Exercise the actual
  // workspace package and its dependencies in every IO evaluation test.
  private lazy val ioPackageDependencies = List(
    Predef.loadFileInCompile("test_workspace/Prog.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Char.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Array.bosatsu"),
    Predef.loadFileInCompile("test_workspace/List.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Option.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Properties.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Rand.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Nat.bosatsu"),
    Predef.loadFileInCompile("test_workspace/BinNat.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Error.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Bytes.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Eval.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Lazy.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Time.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/Prog/Concurrent.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Handle.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Random.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/File.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Process.bosatsu"),
    Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Std.bosatsu")
  )

  private lazy val ioPackages =
    ioPackageDependencies :+
      Predef.loadFileInCompile("test_workspace/Bosatsu/IO/Path.bosatsu")

  private val absolutePathEvalPack = """
package Evaluation/AbsolutePath

from Bosatsu/Bytes import Bytes
from Bosatsu/IO/Error import IOError, NotFound
from Bosatsu/IO/Path import Path, bytes_to_Path, path_to_Bytes
from Bosatsu/IO/System import absolute_path
from Bosatsu/Prog import Prog, map, raise_error

export (path_from_bytes, absolute_bytes, not_found)
exposes Bosatsu/Bytes, Bosatsu/IO/Error, Bosatsu/IO/Path, Bosatsu/Prog

def path_from_bytes(bytes: Bytes) -> Option[Path]:
  bytes_to_Path(bytes)

def absolute_bytes(bytes: Bytes) -> Prog[IOError, Bytes]:
  match bytes_to_Path(bytes):
    case Some(path): absolute_path(path).map(path_to_Bytes)
    case None: raise_error(NotFound("invalid fixture path"))

not_found: IOError = NotFound("fixture working_dir")
"""

  private val absolutePathEvalPackage =
    PackageName.parse("Evaluation/AbsolutePath").get

  private lazy val absolutePathPackageMap: PackageMap.Compiled = {
    // Read the code under test at runtime so that incremental Scala builds
    // observe changes to these Bosatsu sources.
    val sources =
      List(ReservedPackage.IoPath.source, ReservedPackage.IoSystem.source)
        .map(source =>
          Files.readString(Paths.get(source), StandardCharsets.UTF_8)
        )
    var compiled: Option[PackageMap.Compiled] = None
    testInferred(
      ioPackageDependencies ::: sources ::: List(absolutePathEvalPack),
      "Evaluation/AbsolutePath",
      (pm, _) => compiled = Some(pm)
    )
    compiled.getOrElse(fail("absolute_path evaluator fixture did not compile"))
  }

  final private case class AbsolutePathFixture(
      absoluteBytes: Value,
      notFound: Value,
      cwdReads: AtomicInteger
  ) {
    def check(
        input: Array[Byte],
        expected: Either[Value, Value],
        reads: Int
    ): Unit = {
      val before = cwdReads.get()
      val program = absoluteBytes.applyAll(NonEmptyList.one(bytesValue(input)))
      assertEquals(
        cwdReads.get(),
        before,
        "constructing the Prog must defer cwd"
      )
      assertEquals(PredefImpl.runProg(program, stdin = "").result, expected)
      assertEquals(cwdReads.get() - before, reads)
    }

    def succeeds(input: Array[Byte], expected: Array[Byte], reads: Int): Unit =
      check(input, Right(bytesValue(expected)), reads)
  }

  private def bytesValue(bytes: Array[Byte]): Value =
    ExternalValue(
      PredefImpl.BytesValue(Bytes.copyFromArray(bytes), 0, bytes.length)
    )

  private def evaluatedFixtureValue(
      evaluator: LibraryEvaluation[Unit],
      name: String
  ): Value =
    evaluator
      .evaluateNameValue(absolutePathEvalPackage, Identifier.Name(name))
      .fold(
        err => fail(s"could not evaluate $name: $err"),
        { case (evaluated, _) => evaluated.value }
      )

  private def absolutePathFixture(
      pathSep: String,
      cwdBytes: Option[Array[Byte]]
  )(implicit ec: Par.EC): AbsolutePathFixture = {
    val pathExternals = Predef.jvmExternals.add(
      ReservedPackage.IoPath.external("path_sep"),
      FfiCall.Const(Str(pathSep))
    )
    val pathEvaluator = LibraryEvaluation.fromPackageMap(
      absolutePathPackageMap,
      pathExternals
    )
    val pathFromBytes = evaluatedFixtureValue(pathEvaluator, "path_from_bytes")
    val notFound = evaluatedFixtureValue(pathEvaluator, "not_found")
    val cwdValue = cwdBytes match {
      case None        => Left(notFound)
      case Some(bytes) =>
        Right(
          pathFromBytes.applyAll(NonEmptyList.one(bytesValue(bytes))) match {
            case VOption(Some(path)) => path
            case other               =>
              fail(s"expected a valid cwd Path, found: ${other.show}")
          }
        )
    }

    val cwdReads = new AtomicInteger(0)
    val cwdEffect = PredefImpl.prog_effect(
      UnitValue,
      _ => {
        cwdReads.incrementAndGet()
        cwdValue match {
          case Left(err)   => PredefImpl.prog_raise_error(err)
          case Right(path) => PredefImpl.prog_pure(path)
        }
      }
    )
    val systemExternals = pathExternals.add(
      ReservedPackage.IoSystem.external("working_dir"),
      FfiCall.Const(cwdEffect)
    )
    val systemEvaluator = LibraryEvaluation.fromPackageMap(
      absolutePathPackageMap,
      systemExternals
    )

    AbsolutePathFixture(
      evaluatedFixtureValue(systemEvaluator, "absolute_bytes"),
      notFound,
      cwdReads
    )
  }

  private val genPathTail: Gen[Array[Byte]] =
    for {
      size <- Gen.choose(1, 12)
      bytes <- Gen.listOfN(size, Gen.choose(1, 255).map(_.toByte))
      invalidUtf8Index <- Gen.choose(0, size - 1)
    } yield bytes.updated(invalidUtf8Index, 0xff.toByte).toArray

  private def utf8(text: String): Array[Byte] =
    text.getBytes(StandardCharsets.UTF_8)

  if (Platform.isScalaJvm) {
    test("absolute_path returns / without reading a failed working directory") {
      val fixture = absolutePathFixture("/", None)
      val root = utf8("/")
      fixture.succeeds(root, root, reads = 0)
    }

    test("absolute_path preserves .. in absolute and relative paths") {
      val fixture = absolutePathFixture("/", Some(utf8("/base")))
      val path = utf8("/link/../child")
      fixture.succeeds(path, path, reads = 0)
      fixture.succeeds(
        utf8("link/../child"),
        utf8("/base/link/../child"),
        reads = 1
      )
    }

    property(
      "absolute_path preserves generated POSIX bytes under a failing cwd"
    ) {
      val fixture = absolutePathFixture("/", None)
      forAllNoShrink(genPathTail) { tail =>
        val path = Array('/'.toByte) ++ tail
        fixture.succeeds(path, path, reads = 0)
      }
    }

    property(
      "absolute_path propagates cwd errors and joins relative bytes lexically"
    ) {
      val failedCwd = absolutePathFixture("/", None)
      val joinedPrefix = utf8("/base/")
      val healthyCwd = absolutePathFixture("/", Some(utf8("/base")))
      val healthyCwdWithSlash = absolutePathFixture("/", Some(joinedPrefix))

      forAllNoShrink(genPathTail) { tail =>
        val relative = utf8("relative/") ++ tail
        val expected = joinedPrefix ++ relative
        failedCwd.check(relative, Left(failedCwd.notFound), reads = 1)
        healthyCwd.succeeds(relative, expected, reads = 1)
        healthyCwdWithSlash.succeeds(relative, expected, reads = 1)
      }
    }

    test("absolute_path skips cwd for Windows drive and UNC paths") {
      val fixture = absolutePathFixture("\\", None)
      val drive = utf8("C:/child")
      val unc = utf8("//server/share/child")
      fixture.succeeds(drive, drive, reads = 0)
      fixture.succeeds(unc, unc, reads = 0)
    }

    test("absolute_path preserves Windows and POSIX relative classifications") {
      val windows = absolutePathFixture("\\", Some(utf8("C:/base")))
      windows.succeeds(utf8("child"), utf8("C:/base/child"), reads = 1)

      val posix = absolutePathFixture("/", Some(utf8("/base")))
      posix.succeeds(utf8("C:/child"), utf8("/base/C:/child"), reads = 1)
    }
  }

  if (Platform.isScalaJvm)
    test("prog and io/std externals evaluate and run recursively") {
      val progRunPack = """
package ProgRun

from Bosatsu/Prog import Prog, Main, pure, recover, await, recursive, black_box
from Bosatsu/IO/Std import println, print, print_err, print_errln
from Bosatsu/IO/Handle import stdin, read_utf8
from Bosatsu/Option import get_or_else_Option
from Bosatsu/IO/Error import IOError

sum_to = recursive(loop -> (
    def go(state):
      (i, acc) = state
      if cmp_Int(i, 0) matches EQ | LT:
        pure(acc)
      else:
        loop((i.sub(1), add(acc, i)))
    go
  ))

main = Main(args -> (
    bad_chunk <- read_utf8(stdin, -1).recover(_ -> pure(Some("<bad>"))).await()
    chunk <- read_utf8(stdin, 1).await()
    bad = get_or_else_Option(bad_chunk, () -> "")
    text = get_or_else_Option(chunk, () -> "")
    _ <- print("start|").await()
    _ <- println("stdin=${text}|bad=${bad}").await()
    arg_count = args.foldl_List(0, (n, _) -> add(n, 1))
    _ <- print_err("args=").await()
    _ <- print_errln(int_to_String(arg_count)).await()
    s <- sum_to((10000, 0)).await()
    _ <- black_box(s).await()
    _ <- println("sum=${int_to_String(s)}").await()
    pure(0)
  ).recover(_ -> pure(0))
)
"""

      testInferred(
        ioPackages :+ progRunPack,
        "ProgRun",
        { (pm, mainPack) =>
          val ev =
            library.LibraryEvaluation.fromPackageMap(pm, Predef.jvmExternals)
          val (mainEval, _) =
            ev.evaluateMainValue(mainPack)
              .fold(err => fail(err.toString), identity)

          val run =
            PredefImpl.runProgMain(
              mainEval.value,
              List("one", "two"),
              "\u00E9xyz"
            )

          run.result match {
            case Right(VInt(i)) => assertEquals(i.intValue, 0)
            case other => fail(s"unexpected prog result: ${other.show}")
          }

          assertEquals(
            run.stdout,
            "start|stdin=\u00E9|bad=<bad>\nsum=50005000\n"
          )
          assertEquals(run.stderr, "args=2\n")
        }
      )
    }

  if (Platform.isScalaJvm)
    test("process wait is stable and idempotent in JVM evaluation") {
      val processWaitPack =
        Predef.loadFileInCompile(
          "test_workspace/Bosatsu/IO/ProcessWaitMain.bosatsu"
        )

      testInferred(
        ioPackages :+ processWaitPack,
        "Bosatsu/IO/ProcessWaitMain",
        { (pm, mainPack) =>
          val ev =
            library.LibraryEvaluation.fromPackageMap(pm, Predef.jvmExternals)
          val (mainEval, _) =
            ev.evaluateMainValue(mainPack)
              .fold(err => fail(err.toString), identity)

          val run =
            PredefImpl.runProgMain(mainEval.value, Nil, "")

          run.result match {
            case Right(VInt(i)) =>
              assertEquals(i.intValue, 0, s"stderr: ${run.stderr}")
            case other =>
              fail(
                s"unexpected prog result: ${other.show}; stderr: ${run.stderr}"
              )
          }
        }
      )
    }

  if (Platform.isScalaJvm)
    test("create_dir and stat externals are registered for JVM evaluation") {
      val mkdirEvalPack = """
package MkdirWithModeEval

from Bosatsu/Prog import Main, Prog, pure, recover, await
from Bosatsu/IO/Error import IOError, Unsupported
from Bosatsu/IO/Path import Path, string_to_Path, path_join
from Bosatsu/IO/File import (
  PosixMode,
  FileStat,
  create_temp_dir,
  stat,
  create_dir,
  WithMode,
  remove_dir,
  int_to_PosixMode,
  posix_mode_to_Int,
)

def stat_mode_bits(stat_res: Option[FileStat]) -> Int:
  match stat_res:
    case Some(FileStat { kind: _, size_bytes: _, mtime: _, posix_mode: Some(mode) }):
      posix_mode_to_Int(mode)
    case _:
      -1

def stat_has_mode(stat_res: Option[FileStat]) -> Bool:
  stat_mode_bits(stat_res).eq_Int(-1) matches False

def is_unsupported_error(err: IOError) -> Bool:
  match err:
    case Unsupported(_): True
    case _: False

def mkdir_unsupported(path: Path, mode: PosixMode) -> Prog[IOError, Bool]:
  recover(
    (
      _ <- create_dir(path, WithMode(mode)).await()
      pure(False)
    ),
    err -> pure(is_unsupported_error(err))
  )

main = Main(_ ->
  match (string_to_Path("leaf"), int_to_PosixMode(488)):
    case (Some(leaf_name), Some(mode)):
      recover(
        (
          root <- create_temp_dir(None, "bosatsu_eval_mkdir_mode").await()
          root_stat <- stat(root).await()
          leaf = path_join(root, leaf_name)
          exit_code <- (if stat_has_mode(root_stat):
            (
              _ <- create_dir(leaf, WithMode(mode)).await()
              leaf_stat <- stat(leaf).await()
              _ <- remove_dir(leaf).await()
              _ <- remove_dir(root).await()
              exit_code = if stat_mode_bits(leaf_stat).and_Int(488).eq_Int(stat_mode_bits(leaf_stat)):
                0
              else:
                1
              pure(exit_code)
            )
          else:
            (
              unsupported <- mkdir_unsupported(leaf, mode).await()
              _ <- remove_dir(root).await()
              exit_code = if unsupported:
                0
              else:
                1
              pure(exit_code)
            )).await()
          pure(exit_code)
        ),
        _ -> pure(1)
      )
    case _:
      pure(1)
)
"""

      testInferred(
        ioPackages :+ mkdirEvalPack,
        "MkdirWithModeEval",
        { (pm, mainPack) =>
          val ev =
            library.LibraryEvaluation.fromPackageMap(pm, Predef.jvmExternals)
          val (mainEval, _) =
            ev.evaluateMainValue(mainPack)
              .fold(err => fail(err.toString), identity)

          val run =
            PredefImpl.runProgMain(
              mainEval.value,
              Nil,
              ""
            )

          run.result match {
            case Right(VInt(i)) => assertEquals(i.intValue, 0)
            case other => fail(s"unexpected prog result: ${other.show}")
          }
        }
      )
    }

  test(
    "default-backed constructor calls work across package boundaries with partial fields and stable record-field order"
  ) {
    evalTest(
      List(
        """package Provider
export (Rec(), AllDefault())

struct Rec(a: Int, b: Int = 7, c: Int = 9)
struct AllDefault(x: Int = 11, y: Int = 22)
""",
        """package Consumer
from Provider import Rec, AllDefault

main = match (Rec { a: 1 }, Rec { c: 4, a: 2 }, Rec { a: 3, c: 5 }, AllDefault {}):
  case (Rec(1, 7, 9), Rec(2, 7, 4), Rec(3, 7, 5), AllDefault(11, 22)): 1
  case _: 0
"""
      ),
      "Consumer",
      VInt(1)
    )
  }

  test(
    "struct update syntax evaluates by overriding explicit fields and copying omitted ones"
  ) {
    evalTest(
      List(
        """package Test
struct Foo(a: Int, b: Int, c: Int)

base = Foo(1, 2, 3)
main = match Foo { b: 9, ..base }:
  case Foo(1, 9, 3): 1
  case _: 0
"""
      ),
      "Test",
      VInt(1)
    )
  }

  test("tuple update syntax works through TupleN record constructors") {
    evalTest(
      List(
        """package Test

t = (1, 2)
main = match Tuple2 { item1: 9, ..t }:
  case (9, 2): 1
  case _: 0
"""
      ),
      "Test",
      VInt(1)
    )
  }

  test(
    "enum default field can reference an earlier constructor and typechecks polymorphically"
  ) {
    evalTest(
      List(
        """package Test
enum MyList[a]:
  MyEmpty
  MyCons(head: a, tail: MyList[a] = MyEmpty)

main = match MyCons { head: 1 }:
  case MyCons(1, MyEmpty): 1
  case _: 0
"""
      ),
      "Test",
      VInt(1)
    )
  }

  test(
    "generic constructor defaults close explicit type vars and evaluate at call sites"
  ) {
    evalTest(
      List(
        """package Test
struct G[with_t](with: Option[with_t] = None)

main = match (G {}, G { with: Some(1) }):
  case (G(None), G(Some(1))): 1
  case _: 0
"""
      ),
      "Test",
      VInt(1)
    )
  }

  test(
    "generic constructor defaults with non-canonical names work across package boundaries"
  ) {
    evalTest(
      List(
        """package Provider
export (Step())

struct Step[with_t](with: Option[with_t] = None, name: Option[String] = None)
""",
        """package Consumer
from Provider import Step

main = match (Step { name: Some("x") }, Step { with: Some(1) }):
  case (Step(None, Some("x")), Step(Some(1), None)): 1
  case _: 0
"""
      ),
      "Consumer",
      VInt(1)
    )
  }

  // Name capture. Bosatsu's scoping is lexical: a branch's pattern names are
  // not in scope in later branches or in its own scrutinee, and a name that a
  // pattern, guard, let or lambda binds hides the outer one only below it.
  // Each program is evaluated as `tool eval` runs it (loop lowering and
  // normalization) and as type checking leaves it, which is the program the
  // recursion check reasons about.
  private def evalBothPipelines(source: String, expected: Value): Unit = {
    evalTest(List(source), "Package0", expected)
    assertEquals(evalUnnormalizedMain(source), expected, "unnormalized")
  }

  test("a guarded branch's pattern names do not reach the next branch") {
    // normalizing `case y if g: 0; case _: y` into `case y: if g: 0 else: y`
    // read the pattern's y in the fallthrough
    evalBothPipelines(
      """
def target(x: Int, y: Int) -> Int:
  match x:
    case y if eq_Int(0, y): 0
    case _: y

main = target(2, -1)
""",
      VInt(-1)
    )
  }

  test("a let sunk into match branches is not captured by a branch pattern") {
    // after the guarded branch takes the fallthrough, sinking `q` into it put
    // `cmp_Int(0, x)` under `as x`
    evalBothPipelines(
      """
def target(x: Int, y: Int) -> Int:
  q = cmp_Int(0, x)
  match mod_Int(4, 1):
    case 3: 0
    case (-3 | 0) as x if (cmp_Int(0, 0) matches LT):
      match x:
        case 0: 1
        case _: 2
    case _:
      match cmp_Int(y, 0):
        case GT if (q matches LT): 3
        case _: 4

main = target(1, 784)
""",
      VInt(3)
    )
  }

  test("a let sunk into a branch is not captured by its guard pattern") {
    evalBothPipelines(
      """
def target(x: Int, y: Option[Int]) -> Int:
  z = x
  match y:
    case Some(w) if Some(add(w, 10)) matches Some(x): add(z, add(x, mul(w, 0)))
    case _: 0

main = target(1, Some(10))
""",
      VInt(21)
    )
    evalBothPipelines(
      """
def target(x: Int) -> Int:
  def inner(y: Option[Int]) -> Int:
    z = x
    match y:
      case Some(w) if Some(add(w, 10)) matches Some(x): add(z, add(x, mul(w, 0)))
      case _: 0
  inner(Some(10))

main = target(1)
""",
      VInt(21)
    )
  }

  test(
    "matching a constructor call binds its items without capturing a later item"
  ) {
    // the items were bound in order, so the second item's `n` (or `y`) read
    // the name the first item's pattern had just bound
    evalBothPipelines(
      """
struct P2(a: Option[Int], b: Option[Int])

def target(y: Int) -> Int:
  n = Some(y)
  match P2(Some(0), n):
    case P2(n, b):
      match (n, b):
        case (Some(i), Some(j)): add(i, mul(j, 10))
        case _: 99

main = target(7)
""",
      VInt(70)
    )
    evalBothPipelines(
      """
def target(y: Int) -> Int:
  match (0, y):
    case (y, b): add(b, mul(y, 0))

main = target(7)
""",
      VInt(7)
    )
    evalBothPipelines(
      """
def target(y: Int, o: Option[Int]) -> Int:
  match (0, y):
    case (y, b) if o matches Some(v): add(b, mul(add(y, v), 0))
    case _: 99

main = target(7, Some(1))
""",
      VInt(7)
    )
    // n and m both name the whole value, and binding m read Link(1, n) after
    // the pattern's n was bound
    evalBothPipelines(
      """
enum Chain:
  End
  Link(v: Int, next: Chain)

def second(c: Chain) -> Int:
  match c:
    case Link(_, Link(v, _)): v
    case _: 0

def target(k: Int) -> Int:
  n = Link(k, End)
  match Link(1, n):
    case (Link(_, _) as m) as n: add(second(m), mul(second(n), 10))
    case _: 0

main = target(5)
""",
      VInt(55)
    )
  }

  test(
    "a known value is not read under a pattern or lambda that rebinds a name it reads"
  ) {
    // `n` is known to be P2(Some(0), Some(y)) for the argument y; reading it
    // as that under a binder that rebinds y read the wrong y
    evalBothPipelines(
      """
struct P2(a: Option[Int], b: Option[Int])

def target(y: Int, z: Int) -> Int:
  n = P2(Some(0), Some(y))
  match z:
    case y if eq_Int(y, 8):
      match n:
        case P2(_, b):
          match b:
            case Some(k): add(k, mul(y, 100))
            case None: 99
    case _: 0

main = target(7, 8)
""",
      VInt(807)
    )
    evalBothPipelines(
      """
struct P2(a: Option[Int], b: Option[Int])
struct Box(f: Int -> Int)

def target(y: Int) -> Int:
  n = P2(Some(0), Some(y))
  bx = Box(y -> (
      match n:
        case P2(_, b):
          match b:
            case Some(k): add(k, mul(y, 100))
            case None: 99
    ))
  Box(f) = bx
  f(8)

main = target(7)
""",
      VInt(807)
    )
  }

  test("a local `p as n = value` binding reads value once, outside n's scope") {
    def ints(is: Int*): Value = VList(is.toList.map(VInt(_)))

    // `p` was matched against a second copy of `value`, inside the scope of
    // `n`, so the copy's `x` read the new `x`: t was [1, 1, 5]
    evalBothPipelines(
      """
def g(x: List[Int]) -> (List[Int], List[Int]):
  [*t] as x = [1, *x]
  (t, x)

main = g([5])
""",
      Tuple(ints(1, 5), ints(1, 5))
    )

    // annotations under and over the name, and a name under a name
    evalBothPipelines(
      """
def id(x: List[Int]) -> List[Int]: x

def g(x: List[Int]) -> (List[Int], List[Int], List[Int], List[Int], List[Int]):
  (([*a]: List[Int]) as x) = [1, *x]
  (([*c] as x): List[Int]) = [2, *x]
  (([*e] as f) as x) = [3, *id(x)]
  (a, c, e, f, x)

main = g([5])
""",
      Tuple(
        ints(1, 5),
        ints(2, 1, 5),
        ints(3, 2, 1, 5),
        ints(3, 2, 1, 5),
        ints(3, 2, 1, 5)
      )
    )

    // a var under the name
    evalBothPipelines(
      """
def g(x: Int) -> (Int, Int):
  y as x = x.add(1)
  (y, x)

main = g(5)
""",
      Tuple(VInt(6), VInt(6))
    )

    // names and annotations alternating several levels deep; the value
    // mentions names that the outer and inner levels shadow
    evalBothPipelines(
      """
def g(x: List[Int], y: List[Int]) -> (List[Int], List[Int], List[Int], List[Int]):
  (((((([*t]: List[Int]) as y): List[Int]) as z): List[Int]) as x) = [1, *x, *y]
  (t, y, z, x)

main = g([5], [7])
""",
      Tuple(ints(1, 5, 7), ints(1, 5, 7), ints(1, 5, 7), ints(1, 5, 7))
    )
  }

  test(
    "a recur in the value of a local `p as n = value` binding is one recursion"
  ) {
    // the second copy of the value made a second recur
    evalBothPipelines(
      """
def f(xs: List[Int]) -> List[Int]:
  [*_] as xs = recur xs:
    case []: []
    case [_, *t]: f(t)
  xs

main = f([1, 2])
""",
      VList.VNil
    )
  }

  test(
    "a pattern that rebinds the scrutinee's name reads the scrutinee before binding"
  ) {
    evalBothPipelines(
      """
enum T: Leaf, Node(left: T, right: T)

def size(t: T) -> Int:
  match t:
    case Leaf: 0
    case Node(Leaf, _): 1
    case Node(_, _): 2

def target(t: T, o: Option[Int]) -> Int:
  match t:
    case Leaf: 0
    case Node(t, r) if o matches Some(v): add(size(t), mul(add(size(r), v), 10))
    case _: 5

main = target(Node(Node(Leaf, Node(Leaf, Leaf)), Leaf), Some(1))
""",
      VInt(11)
    )
  }

  test(
    "a let, def, pattern or guard pattern in a lambda that rebinds a captured name hides the capture"
  ) {
    evalBothPipelines(
      """
def target(x: Int) -> Int:
  def inner(y: Int) -> Int:
    z = x
    x = y
    add(z, x)
  inner(10)

main = target(1)
""",
      VInt(11)
    )
    evalBothPipelines(
      """
def target(x: Int) -> Int:
  def inner(y: Int) -> Int:
    z = x
    match y:
      case x: add(z, x)
  inner(10)

main = target(1)
""",
      VInt(11)
    )
    evalBothPipelines(
      """
def target(x: Int) -> Int:
  def inner(y: Int) -> Int:
    z = x
    match y:
      case _ if Some(y) matches Some(x): add(z, x)
      case _: 0
  inner(10)

main = target(1)
""",
      VInt(11)
    )
    // the call f([1, 2]) is to the local recursive f, not the captured one
    evalBothPipelines(
      """
def size_hint(xs: List[Int]) -> Int:
  match xs:
    case []: 0
    case _: 100

def target(f: List[Int] -> Int) -> Int:
  def inner(y: Int) -> Int:
    z = f([y])
    def f(xs: List[Int]) -> Int:
      recur xs:
        case []: z
        case [_, *t]: add(f(t), 1)
    f([1, 2])
  inner(7)

main = target(size_hint)
""",
      VInt(102)
    )
  }

  test(
    "renaming a branch's pattern names leaves the names its guard pattern rebinds"
  ) {
    // renaming the branch's p, which clashes with the argument p, also
    // renamed the guard pattern's p in the inner guard and the body
    evalBothPipelines(
      """
def target(p: Bool) -> Bool:
  match p:
    case _ as p if (xor(p, True) matches _ as p if p): False
    case p: p

main = target(True)
""",
      True
    )
    evalBothPipelines(
      """
def target(p: Int) -> Int:
  match p:
    case _ as p if (Some(add(p, 1)) matches Some(p) if eq_Int(p, 6)): p
    case _: 0

main = target(5)
""",
      VInt(6)
    )
  }

  test("an if on a match is not pushed under the match's pattern names") {
    // `if (match 0: case ... as x: False ...): 0 else: x` was rewritten to
    // `match 0: case ... as x: x ...`, which read the pattern's x
    evalBothPipelines(
      """
def target(x: Int) -> Int:
  match (
      if (
        match 0:
          case (0 | 1) as x if eq_Int(x, 0): False
          case _: False
      ):
        0
      else:
        x
  ):
    case z: z

main = target(4)
""",
      VInt(4)
    )
  }

  test("normalizing Int arithmetic in a match branch terminates") {
    // the Int optimizer kept mul(z, sub(add(y, x), z)) as it was, but rewrote
    // its argument on its own into add(y, sub(x, z)) and the whole product
    // back, and normalizing the match repeated while the branch changed, so
    // normalization overflowed the stack
    evalBothPipelines(
      """
def target(x: Int, y: Int, z: Int) -> Int:
  match 0:
    case 0: mul(z, add(sub(y, z), x))
    case _: 0

main = target(1, 2, 3)
""",
      VInt(0)
    )
  }

  test("normalizing Int arithmetic that RingOpt alternates on terminates") {
    // RingOpt rewrites this branch into a form A, then A into B and B back
    // into A, so normalizing A again must report no change: a match
    // re-normalizes its branches while any reports one
    evalBothPipelines(
      """
def target(w: Int, x: Int, y: Int, z: Int) -> Int:
  match w:
    case 0: sub(add(mul(sub(x, z), sub(z, 1)), add(sub(y, y), mul(x, x))), z)
    case _: 0

main = target(0, 3, -2, 5)
""",
      VInt(-4)
    )
  }

  test(
    "a list search window over a known list does not fold to a constructor"
  ) {
    // the second slot of the window reads the tail of a known list, which is
    // a constructor application, not a cheap expression
    evalBothPipelines(
      """
main = match [1, 2, 3]:
  case [*_, 2, 3, *_]: 1
  case _: 0
""",
      VInt(1)
    )
    evalBothPipelines(
      """
main = match [1, 2, 3]:
  case [*_, 3, 2, *_]: 1
  case _: 0
""",
      VInt(0)
    )
    // global inlining substitutes the small top-level list
    evalBothPipelines(
      """
xs = [1, 2, 3]

main = match xs:
  case [*_, 2, 3, *_]: 1
  case _: 0
""",
      VInt(1)
    )
  }

  test("binders inside top-level union alternatives in a matrix match") {
    evalBothPipelines(
      """
enum E: A, B, C

def code(e: E) -> Int:
  match e:
    case A: 1
    case B: 2
    case C: 3

def f(x: E, z: Option[E]) -> E:
  match (x, z):
    case ((A as y) | (B as y), None): y
    case (C, Some((A as w) | (C as w))): w
    case (q, _): q

cases = [(A, None), (B, None), (C, Some(C)), (C, Some(A)), (C, Some(B)), (B, Some(A))]

def step(acc: Int, pair: (E, Option[E])) -> Int:
  (x, z) = pair
  acc.mul(10).add(code(f(x, z)))

main = cases.foldl_List(0, step)
""",
      VInt(123132)
    )
  }

  test("binders inside union alternatives before a costly wildcard fallback") {
    // A wildcard last branch whose right-hand side is heavy enough makes the
    // matrix compiler count how many leaves the fallback would fill
    // (matrixFallbackMultiplicity), a second pass over the rows that must
    // also bind each union alternative's names.
    evalBothPipelines(
      """
enum E: A, B, C

def code(e: E) -> Int:
  match e:
    case A: 1
    case B: 2
    case C: 3

def g(x: E, z: Option[E]) -> Int:
  match (x, z):
    case ((A as y) | (B as y), None): code(y)
    case _: code(x).mul(10).add(code(x)).mul(10).add(code(x)).mul(10)

cases = [(A, None), (B, None), (C, None), (A, Some(A))]

def step(acc: Int, pair: (E, Option[E])) -> Int:
  (x, z) = pair
  acc.mul(10000).add(g(x, z))

main = cases.foldl_List(0, step)
""",
      // 1, 2, 3330, 1110 in four-digit groups
      VInt(BigInt("1000233301110"))
    )
  }

  test("an annotation with an alias of a forall type evaluates") {
    // (f(1): Poly) checks against the expansion of Poly, and q reads p
    // back through the alias
    evalBothPipelines(
      """
type Poly = forall a. a -> a

(id: forall a. a -> a) = x -> x
(f: Int -> (forall a. a -> a)) = _ -> id

p = (f(1): Poly)
(q: forall a. a -> a) = p

main = (q("x"), q(2))
""",
      Tuple(Str("x"), VInt(2))
    )
  }

  test("values of an alias of a forall type evaluate polymorphically") {
    evalBothPipelines(
      """
type Poly = forall a. a -> a
type Q = Int -> Poly

(id: Poly) = x -> x
def both(f: Poly) -> (Int, String): (f(1), f("s"))
(q: Q) = _ -> id
struct Box(f: Poly)

main = match Box(q(0)):
  case Box(f): (both(f), f(3), q(1)(4))
""",
      Tuple(Tuple(VInt(1), Str("s")), VInt(3), VInt(4))
    )
  }

  test("a match on an exported type alias still needs all its branches") {
    // Inhabitedness saw the alias's TyConst unexpanded and called the
    // missing None branch uninhabited
    evalFail(
      List(
        """
package Hunt/Lib
export MaybeInt
type MaybeInt = Option[Int]
""",
        """
package Hunt/Use
from Hunt/Lib import MaybeInt

def f(x: MaybeInt) -> Int:
  match x:
    case Some(y): y

main = f(None)
"""
      )
    ) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test(
    "a match on an alias from a package this one doesn't import needs all its branches"
  ) {
    // the totality check had only the aliases this package imports, so it
    // couldn't expand B, from Rev/L1, and dropped the missing branch
    val lib = """
package Rev/L1
export B
type B = Option[Int]
"""
    evalFail(
      List(
        lib,
        """
package Rev/L2
from Rev/L1 import B
export A
exposes Rev/L1
type A = B
""",
        """
package Rev/Use
from Rev/L2 import A

def f(x: A) -> Int:
  match x:
    case Some(y): y

main = f(None)
"""
      )
    ) { case PackageError.TotalityCheckError(_, _) => () }
    evalFail(
      List(
        lib,
        """
package Rev/M2
from Rev/L1 import B
export E()
exposes Rev/L1
enum E: A(b: B), C
""",
        """
package Rev/UseM
from Rev/M2 import E, A, C

def f(x: E) -> Int:
  match x:
    case A(Some(i)): i
    case C: 0

main = f(A(None))
"""
      )
    ) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test(
    "a parametric alias in an enum field matches its expansion's constructors"
  ) {
    evalBothPipelines(
      """
type Box[a] = Option[a]
enum E: A(b: Box[Int]), B

def f(x: E) -> Int:
  match x:
    case A(Some(i)): i
    case A(None): 0
    case B: -1

main = (f(A(Some(3))), f(A(None)), f(B))
""",
      Tuple(VInt(3), VInt(0), VInt(-1))
    )
  }

  test("wildcard separators preserve guarded string splits") {
    evalBothPipelines(
      """
def suffix(s: String) -> String:
  match s:
    case "${_}$.{_}${rest}" if rest matches "c": rest
    case _: "miss"

def two(s: String) -> String:
  match Some(s):
    case Some("${_}$.{_}$.{_}${rest}") if rest matches "": rest
    case _: "miss"

main = (suffix("abc"), suffix("xx😄c"), suffix("abcd"), two("a😄bc"), two("😄"))
""",
      Tuple(Str("c"), Str("c"), Str("miss"), Str(""), Str("miss"))
    )
  }

  test("wildcard separators preserve guarded list splits") {
    evalBothPipelines(
      """
def suffix(xs: List[Int]) -> List[Int]:
  match xs:
    case [*_, _, *rest] if rest matches [3]: rest
    case _: []

def two(xs: List[Int]) -> Int:
  match Some(xs):
    case Some([*_, _, _, *rest]) if rest matches []: 1
    case _: 0

def first(xs: List[Int]) -> List[Int]:
  match xs:
    case [*_, _, *rest]: rest
    case _: []

main = (
  suffix([1, 2, 3]), suffix([1, 3, 4]),
  two([1, 2, 3]), two([1]), first([1, 2, 3]),
)
""",
      Tuple(
        VList(List(VInt(3))),
        VList.VNil,
        VInt(1),
        VInt(0),
        VList(List(VInt(2), VInt(3)))
      )
    )
  }

  test(
    "guarded string and list searches agree with exhaustive split enumeration"
  ) {
    // All inputs of length 0 to 5 over two symbols. The string version
    // includes a code point that takes two UTF-16 code units.
    val inputs = (0 to 5).toList.flatMap { size =>
      (0 until (1 << size)).toList.map { bits =>
        List.tabulate(size)(i => (bits >> i) & 1)
      }
    }
    def stringOf(xs: List[Int]): String =
      xs.map(n => if (n == 1) "a" else "😄").mkString

    // Each split consumes the leading glob and exactly one more item.
    val suffixes = inputs.map { xs =>
      xs.tails.drop(1).find(_.headOption.contains(1)).getOrElse(Nil)
    }

    // Exhaust each union arm in order. For each length of the first
    // capture, try the middle capture from shortest to longest.
    val triples = inputs.map { xs =>
      val candidates = for {
        first <- Iterator(1, 0)
        i <- xs.indices.iterator if xs(i) == first
        j <- (i + 1 until xs.length).iterator if xs(j) == 1
        middle = xs.slice(i + 1, j)
        end = xs.drop(j + 1)
        if middle == List(0) || end.headOption.contains(1)
      } yield (xs.take(i), middle, end)
      candidates.nextOption().getOrElse((Nil, Nil, Nil))
    }

    def stringValue(xs: List[Int]): Value = Str(stringOf(xs))
    def listValue(xs: List[Int]): Value = VList(xs.map(VInt(_)))
    def captures(toValue: List[Int] => Value): Value =
      VList(triples.map { case (a, b, c) =>
        Tuple(toValue(a), toValue(b), toValue(c))
      })

    val strings =
      inputs.map(xs => Lit.Str(stringOf(xs)).repr).mkString("[", ", ", "]")
    val lists = inputs.map(_.mkString("[", ", ", "]")).mkString("[", ", ", "]")
    evalBothPipelines(
      """
def string_suffix(s: String) -> String:
  match s:
    case "${_}$.{_}${rest}" if rest matches "a${_}": rest
    case _: ""

def list_suffix(xs: List[Int]) -> List[Int]:
  match xs:
    case [*_, _, *rest] if rest matches [1, *_]: rest
    case _: []

def string_parts(s: String) -> (String, String, String):
  match s:
    case ("${a}a${b}a${c}" | "${a}😄${b}a${c}") if (b, c) matches (("😄", _) | (_, "a${_}")): (a, b, c)
    case _: ("", "", "")

def list_parts(xs: List[Int]) -> (List[Int], List[Int], List[Int]):
  match xs:
    case ([*a, 1, *b, 1, *c] | [*a, 0, *b, 1, *c]) if (b, c) matches (([0], _) | (_, [1, *_])): (a, b, c)
    case _: ([], [], [])

""" + s"""
strings = $strings
lists = $lists
main = (
  strings.map_List(string_suffix), lists.map_List(list_suffix),
  strings.map_List(string_parts), lists.map_List(list_parts),
)
""",
      Tuple(
        VList(suffixes.map(stringValue)),
        VList(suffixes.map(listValue)),
        captures(stringValue),
        captures(listValue)
      )
    )
  }

  test("a failed guard keeps every glob of a string search going") {
    evalBothPipelines(
      """
def b(x: Bool) -> String: "T" if x else "F"

def leading(s: String) -> Bool:
  s matches "${a}-${_}=${_}" if eq_String(a, "k")

def one_segment(s: String) -> Bool:
  s matches "${_}-${y}" if eq_String(y, "c")

def one_char(s: String) -> Bool:
  s matches "${_}$.{c}${_}" if eq_Char(c, .'b')

def left_biased(s: String) -> String:
  match s:
    case "${a}-${_}=${z}" if eq_String(z, "2"): a
    case _: "none"

main = (
  b(leading("k-v=1")),
  b(one_segment("a-b-c")),
  b(one_char("abc")),
  left_biased("k-v=1-w=2"),
  b(leading("x-v=1")),
)
""",
      Tuple(Str("T"), Str("T"), Str("T"), Str("k"), Str("F"))
    )
  }

  test("a failed guard keeps every glob of a list search going") {
    evalBothPipelines(
      """
def b(x: Bool) -> String: "T" if x else "F"

def after_head(xs: List[Int]) -> Bool:
  xs matches [_, *_, y, *_] if y.eq_Int(1)

def after_item(xs: List[Int]) -> Bool:
  xs matches [*_, 5, *_, y, *_] if y.eq_Int(1)

def in_tuple(xs: List[Int]) -> Bool:
  (0, xs) matches (_, [*_, x, *_]) if x.eq_Int(2)

def in_as(xs: List[Int]) -> Bool:
  xs matches ([*_, x, *_] as ys) if ys.length_List().eq_Int(x.add(1))

def in_some(xs: List[Int]) -> Bool:
  Some(xs) matches Some([*_, x, *_]) if x.eq_Int(2)

def inner_matches(p: (Int, List[Int])) -> Int:
  match p:
    case (_, xs) if xs matches [*_, x, *_] if x.eq_Int(3): 1
    case _: 0

main = (
  b(after_head([2, 3, 1])),
  b(after_item([5, 3, 1])),
  b(in_tuple([1, 2, 3])),
  b(in_as([1, 2, 3])),
  b(in_some([1, 2, 3])),
  inner_matches((0, [1, 2, 3])),
  b(after_item([1, 5, 3])),
)
""",
      Tuple(Str("T"), Str("T"), Str("T"), Str("T"), Str("T"), VInt(1), Str("F"))
    )
  }

  test("a list search tries each position before a union's arms") {
    evalBothPipelines(
      """
def before(xs: List[Int]) -> List[Int]:
  match xs:
    case [*pre, (2 | 1), *_]: pre
    case _: [99]

def before_named(xs: List[Int]) -> (List[Int], Int):
  match xs:
    case [*pre, ((2 as x) | (1 as x)), *_, 3]: (pre, x)
    case _: ([99], 0)

main = (before([1, 2]), before_named([1, 2, 3]))
""",
      Tuple(VList.VNil, Tuple(VList.VNil, VInt(1)))
    )
  }

  test("a guard that fails on a union's first arm tries the later arms") {
    // a union is tried arm by arm, and a failed guard moves on to the next
    // arm that matches, in every shape of the match around it
    evalBothPipelines(
      """
def wild(v: (Option[Int], Option[Int])) -> String:
  match v:
    case ((Some(x), _) | (_, Some(x))) if x.eq_Int(2): "U"
    case _: "none"

def middle(v: (Option[Int], Option[Int])) -> String:
  match v:
    case ((Some(x), _) | (_, Some(x))) if x.eq_Int(2): "U"
    case (None, None): "nn"
    case _: "none"

def named_fallback(v: (Option[Int], Option[Int])) -> String:
  match v:
    case ((Some(x), _) | (_, Some(x))) if x.eq_Int(2): "U"
    case q: "nn" if q matches (None, None) else "none"

def total_arm(v: (Int, Int)) -> String:
  match v:
    case ((x, _) | (_, x)) if x.eq_Int(2): "U"
    case _: "none"

def nested(v: ((Option[Int], Option[Int]), Int)) -> String:
  match v:
    case (((Some(x), _) | (_, Some(x))), _) if x.eq_Int(2): "U"
    case _: "none"

v = (Some(1), Some(2))

main = (wild(v), middle(v), named_fallback(v), total_arm((1, 2)), nested((v, 0)), wild((Some(1), None)))
""",
      Tuple(Str("U"), Str("U"), Str("U"), Str("U"), Str("U"), Str("none"))
    )
  }

  test(
    "a guard over two unions sees their arms in one order whatever branches follow"
  ) {
    // the earlier union's arms vary slowest, so (1, 3) is rejected and y
    // moves on to 4. The matrix compiler split each union when it chose its
    // column, so later branches could change which match was tried first.
    evalBothPipelines(
      """
def ok(x: Int, y: Int) -> Bool:
  match (x, y):
    case (1, 3): False
    case _: True

def wild(v: (Option[(Int, Int)], Option[(Int, Int)])) -> (Int, Int):
  match v:
    case (Some(((x, _) | (_, x))), Some(((y, _) | (_, y)))) if ok(x, y): (x, y)
    case _: (0, 0)

def more(v: (Option[(Int, Int)], Option[(Int, Int)])) -> (Int, Int):
  match v:
    case (Some(((x, _) | (_, x))), Some(((y, _) | (_, y)))) if ok(x, y): (x, y)
    case (_, None): (-1, -1)
    case (_, Some(_)): (-2, -2)

def shallow(v: (Option[(Int, Int)], (Int, Int))) -> (Int, Int):
  match v:
    case (Some(((x, _) | (_, x))), ((y, _) | (_, y))) if ok(x, y): (x, y)
    case _: (0, 0)

def shallow3(v: (Option[(Int, Int)], (Int, Int))) -> (Int, Int):
  match v:
    case (Some(((x, _) | (_, x))), ((y, _) | (_, y))) if ok(x, y): (x, y)
    case (None, _): (-1, -1)
    case _: (0, 0)

v = (Some((1, 2)), Some((3, 4)))
w = (Some((1, 2)), (3, 4))

main = (wild(v), more(v), shallow(w), shallow3(w))
""",
      Tuple(
        Tuple(VInt(1), VInt(4)),
        Tuple(VInt(1), VInt(4)),
        Tuple(VInt(1), VInt(4)),
        Tuple(VInt(1), VInt(4))
      )
    )
  }

  test("evaluating a guarded match on a known value tries every match") {
    // the scrutinees are literals, so normalization can pick the branch
    evalBothPipelines(
      """
d1 = match "a-b-c":
  case "${_}-${y}" if y matches "c": 1
  case "zz": 2
  case _: 3

d2 = match "ab":
  case ("${x}b" | "a${x}") if x matches "b": 1
  case "zz": 2
  case _: 0

d3 = match ((Some(1), Some(2)), 0):
  case (((Some(x), _) | (_, Some(x))), _) if x matches 2: 1
  case _: 0

d4 = match [1, 2, 3]:
  case [*_, x, *_] if x matches 3: 1
  case [5]: 2
  case _: 0

main = (d1, d2, d3, d4)
""",
      Tuple(VInt(1), VInt(1), VInt(1), VInt(1))
    )
  }
}
