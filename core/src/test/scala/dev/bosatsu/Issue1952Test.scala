package dev.bosatsu

class Issue1952Test extends munit.FunSuite with ParTest {
  import TestUtils._

  private val charPack = Predef.loadFileInCompile("test_workspace/Char.bosatsu")
  private val reproPack = """
package Repro/Issue1952

from Bosatsu/Char import max_value_Char, char_to_Int, int_to_Char
from Bosatsu/Char import cmp_Char, range_Char, char_List_to_Int_List

def max_char_round_trip() -> Bool:
  match int_to_Char(1114111):
    case Some(c):
      eq_Int(char_to_Int(c), char_to_Int(max_value_Char))
    case None:
      False

tests = TestSuite("Issue1952", [
  Assertion(eq_Int(char_to_Int(max_value_Char), 1114111), "max_value_Char codepoint"),
  Assertion(max_char_round_trip(), "max_value_Char round trip"),
  Assertion(cmp_Char(.'a', .'b') matches LT, "cmp_Char export"),
  Assertion(char_List_to_Int_List(range_Char(.'x', .'z')) matches [120, 121], "range_Char export"),
])
"""

  test("issue 1952: Bosatsu/Char exports max_value_Char") {
    runBosatsuTest(
      List(charPack, reproPack),
      "Repro/Issue1952",
      4
    )
  }
}
