package dev.bosatsu

import EqCompare.given

class OperatorTest extends ParserTestBase {

  import Declaration.{ApplyOp, NonBinding, Parens}
  import TestUtils.runBosatsuTest

  private def parseSame(left: String, right: String): Unit = {
    def strip(expr: NonBinding): NonBinding =
      expr match {
        case Parens(inner: NonBinding) => strip(inner)
        case ApplyOp(l, op, r)         => ApplyOp(strip(l), op, strip(r))
        case other                     => other
      }

    def parse(s: String) =
      strip(Parser.unsafeParse(Declaration.nonBindingParser(""), s))

    assertEquals(parse(left), parse(right), left)
  }

  test("we can parse integer formulas") {
    parseSame("1+2", "1 + 2")
    parseSame("1<2", "1 < 2")
    parseSame("1+(2*3)", "1 + 2*3")
    parseSame("1+2+3", "(1 + 2) + 3")
    parseSame("1+2+3+4", "((1 + 2) + 3) + 4")
    parseSame("1*2+3*4", "(1 * 2) + (3 * 4)")
    parseSame("1&2|3&4", "(1 & 2) | (3 & 4)")
    parseSame("1&2^3&4", "(1 & 2) ^ (3 & 4)")
    parseSame("1 < 2 & 3", "1 < (2 & 3)")
    parseSame("1 | 2 <= 3", "(1 | 2) <= 3")
    parseSame("a | b & c", "a | (b & c)")
    parseSame("a & b == c", "(a & b) == c")
    parseSame("a && b || c", "(a && b) || c")
    parseSame("1 << 2 & 3", "(1 << 2) & 3")
    parseSame("24 / 6 / 2", "(24 / 6) / 2")
    parseSame("1 / 2 ** 3", "1 / (2 ** 3)")
    parseSame("1 * 2 // 3 % 4", "((1 * 2) // 3) % 4")
    parseSame("a < b && c == d || e", "((a < b) && (c == d)) || e")
    parseSame("a || b && c == d", "a || (b && (c == d))")
    parseSame("1 ** 2 * 3", "(1 ** 2) * 3")
    parseSame("3 * 1 ** 2", "3 * (1 ** 2)")
    parseSame("1 + 2 == 2 + 1", "(1 + 2) == (2 + 1)")
    parseSame("1 + 2 - 3", "(1 + 2) - 3")
    parseSame("1 - 2 + 3", "(1 - 2) + 3")
    parseSame("1 + 2 * 3 == 1 + (2 * 3)", "(1 + (2*3)) == (1 + (2 * 3))")
    parseSame("1 +. 2 * 3 == 1 +. (2 * 3)", "(1 +. (2*3)) == (1 +. (2 * 3))")
    parseSame("20 > 2 + 3 * 4", "20 > (2 + (3 * 4))")
    parseSame("2 + 10 - 3 * 2", "(2 + 10) - (3 * 2)")
    parseSame("a == b + c + d * e", "a == ((b + c) + (d * e))")
    parseSame("a >>= b >>= c", "(a >>= b) >>= c")
  }

  test("additional comparisons bind between bitwise OR and logical AND") {
    List("===", "=!=", "/=", "=/=").foreach { op =>
      parseSame(
        s"a && b | c $op d | e && f",
        s"(a && ((b | c) $op (d | e))) && f"
      )
    }
  }

  test("operator families inherit precedence and associativity") {
    parseSame("a <+> b </> c", "a <+> (b </> c)")
    parseSame("a <+> b <+> c", "(a <+> b) <+> c")
    parseSame("a |+| b |*| c", "a |+| (b |*| c)")
    parseSame("a+.b*.c", "a +. (b *. c)")
    parseSame("1+.2", "1 +. 2")
    parseSame("a <*> b + c", "(a <*> b) + c")
    parseSame("a + b -. c", "(a + b) -. c")
    parseSame("a <**> b * c **. d", "(a <**> b) * (c **. d)")
    parseSame("a |+| b <-> c *. d", "(a |+| b) <-> (c *. d)")
    parseSame("a +> b <* c <+ d", "(a +> (b <* c)) <+ d")
    parseSame("f<$>x<*>y<*z", "((f <$> x) <*> y) <* z")
    parseSame("a + f <$> b ** c", "a + (f <$> (b ** c))")
  }

  test(
    "explicit grouping resolves shifts and powers, and boolean and bitwise mixes still work"
  ) {
    val source = """operator << = shift_left_Int
                   |operator >> = shift_right_Int
                   |operator - = sub
                   |operator / = div
                   |operator & = and_Int
                   |operator | = or_Int
                   |operator == = eq_Int
                   |operator && = (a, b) -> b if a else False
                   |operator || = (a, b) -> True if a else b
                   |def operator **(n, e):
                   |  foldl_List(range(e), 1, (p, _) -> mul(p, n))
                   |main = [
                   |  (1 << 2) >> 3, 1 << (2 >> 3),
                   |  (1 << 3) - 1, 1 << (3 - 1),
                   |  (2 ** 3) ** 2, 2 ** (3 ** 2),
                   |  (-2) ** 2, sub(0, 2 ** 2),
                   |  24 / 6 / 2, 1 | 2 & 4,
                   |  1 if 6 & 3 == 2 || False && False else 0
                   |]
                   |""".stripMargin
    assertEquals(
      TestUtils.evalUnnormalizedMain(source),
      Value.VList(List(0, 1, 7, 4, 64, 512, 4, -4, 2, 1, 1).map(Value.VInt(_)))
    )
  }

  test("applicative operators group left and support surrounding delimiters") {
    val source = """operator <$> = (f, x) -> f(x)
                   |operator <*> = (f, x) -> f(x)
                   |operator <* = (x, _) -> x
                   |operator *> = (_, y) -> y
                   |def plus(x): y -> add(x, y)
                   |main = [
                   |  plus <$> 2 <*> 3 <* 0,
                   |  1 *> 2 <* 3,
                   |  (1 <* 2) *> 3,
                   |  1 <* (2 *> 3)
                   |]
                   |""".stripMargin
    assertEquals(
      TestUtils.evalUnnormalizedMain(source),
      Value.VList(List(5, 2, 3, 1).map(Value.VInt(_)))
    )
  }

  test(
    "source order and local bindings determine which function an operator calls"
  ) {
    val source = """operator ++ = add
                   |def first(x): x ++ 2
                   |def local(x):
                   |  operator ++ = mul
                   |  x ++ 3
                   |operator ++ = sub
                   |x = 9
                   |x = x ++ 1
                   |main = [first(4), local(4), x, 4 ++ 3]
                   |""".stripMargin
    assertEquals(
      TestUtils.evalUnnormalizedMain(source),
      Value.VList(List(6, 12, 8, 1).map(Value.VInt(_)))
    )
  }

  test("operator grouping regression examples from 0.0.71") {
    runBosatsuTest(
      List("""
package Test

from Bosatsu/Predef import add as operator +, sub as operator -, mul as operator *, div as operator /, mod_Int as operator %, cmp_Int

def operator >(a: Int, b: Int) -> Bool:
  match cmp_Int(a, b):
    case GT: True
    case _: False

test = TestSuite("grouping", [
  Assertion(20 > 2 + 3 * 4, "comparison"),
  Assertion(eq_Int(2 + 10 - 3 * 2, 6), "additive chain"),
  Assertion(eq_Int(2 + 3 * 4, 14), "addition"),
  Assertion(eq_Int(10 - 3 * 2, 4), "subtraction"),
  Assertion(eq_Int(3 * 5 / 2, 7), "division"),
  Assertion(eq_Int(3 * 3 % 4, 1), "remainder"),
  Assertion(eq_Int(10 - 3 + 2, 9), "subtract then add"),
  Assertion(eq_Int(10 - 3 - 2, 5), "subtract twice"),
  Assertion(eq_Int(100 / 10 * 2, 20), "divide then multiply")
])
"""),
      "Test",
      9
    )
  }

  test("test operator precedence in real programs") {
    runBosatsuTest(
      List("""
package Test

operator + = add
operator * = mul
operator == = eq_Int
def operator %(a, b): mod_Int(a, b)

test = TestSuite("precedence",
  [
    Assertion(1 + 2 * 3 == 1 + (2 * 3), "p1"),
    Assertion(1 * 2 * 3 == (1 * 2) * 3, "p1"),
    Assertion(1 + 2 % 3 == 1 + (2 % 3), "p1")
  ])
"""),
      "Test",
      3
    )

    runBosatsuTest(
      List("""
package Test

# this is non-associative so we can test order
operator *> = (x, y) -> (x, y)

operator == = (x, y) ->
  # kind of an interesting style to make local operators
  `=*=` = eq_Int
  `&` = (lx, ly) -> ly if lx else False
  (((a, b), c), ((d, e), f)) = (x, y)
  (a =*= d) & (b =*= e) & (c =*= f)

test = TestSuite("precedence",
  [
    Assertion((1 *> 2 *> 3) == ((1 *> 2) *> 3), "p1"),
  ])
"""),
      "Test",
      1
    )

    runBosatsuTest(
      List(
        """
package T1

export operator +, operator *, operator ==

operator + = add
operator * = mul
operator == = eq_Int
""",
        """
package T2

from T1 import operator + as operator ++, `*`, `==`

`.+` = `++`
`+.` = `++`

test = TestSuite("import export",
  [ Assertion(1 +. (2 * 3) == (1 .+ (2 * 3)), "p1"),
    Assertion((1 .+ 2) * 3 == 9, "p1") ])
"""
      ),
      "T2",
      2
    )
  }

  test("test ternary operator precedence") {
    runBosatsuTest(
      List("""
package Test

operator == = eq_Int
operator + = add

left1 = 1 + 2 if False else 4
# should be 4 not 1 + 4
right1 = 4

left2 = 1 if True else 2 + 3
# above should be 1 not (1 + 3)
right2 = 1

test = TestSuite("precedence",
  [
    Assertion(left1 == right1, "p1"),
    Assertion(left2 == right2, "p2"),
  ])
"""),
      "Test",
      2
    )
  }

  test(
    "String and Float64 equality predicates can be imported as operator =="
  ) {
    runBosatsuTest(
      List("""
package Test

from Bosatsu/Predef import eq_String as operator ==

equal = 1 if "a" == "a" else 0
unequal = 1 if "a" == "b" else 0

test = TestSuite("String equality alias", [
  Assertion(equal matches 1, "equal strings"),
  Assertion(unequal matches 0, "unequal strings")
])
"""),
      "Test",
      2
    )

    runBosatsuTest(
      List("""
package Test

from Bosatsu/Predef import eq_Float64 as operator ==

equal = 1 if 1.0 == 1.0 else 0
unequal = 1 if 1.0 == 2.0 else 0

test = TestSuite("Float64 equality alias", [
  Assertion(equal matches 1, "equal floats"),
  Assertion(unequal matches 0, "unequal floats")
])
"""),
      "Test",
      2
    )
  }
}
