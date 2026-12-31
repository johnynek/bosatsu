package dev.bosatsu.matchless

import cats.data.NonEmptyList
import cats.Eval
import dev.bosatsu.IorMethods.*
import dev.bosatsu.pattern.StrPart
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  Lit,
  LocationMap,
  Package,
  PackageMap,
  Par,
  Parser
}
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.codegen.clang.{ClangGen, Code}
import dev.bosatsu.codegen.python.PythonGen

class CursorCodegenTest extends munit.FunSuite {
  private def render(source: String): (String, String) = Par.noParallelism {
    val pack = Parser.unsafeParse(Package.parser, source)
    val pm = PackageMap
      .typeCheckParsed(
        NonEmptyList.one((("probe", LocationMap(source)), pack)),
        Nil,
        "<predef>",
        CompileOptions.Default
      )
      .strictToValidated
      .fold(errs => fail(errs.toList.mkString("\n")), identity)
    val ns = CompilationSource.namespace(pm)
    val c = new ClangGen(ns)
      .renderMain(pack.name, Identifier.Name("main"), Code.Ident("run_main"))
      .fold(err => fail(err.toString), _.render(120))
    val python =
      PythonGen.renderAll(ns, Map.empty, Map.empty)(using summon[Par.EC])
    (c, python(())(pack.name)._2.render(120))
  }

  test("the public compilation pipeline always generates cursor operations") {
    val (c, py) = render(CursorFixtures.source)
    assert(c.contains("bsts_cursor_matches("))
    assert(c.contains("bsts_cursor_next("))
    assert(!c.contains("bsts_cursor_find("))
    assert(py.contains(""".startswith(u"http://")"""))
    assert(py.contains(""".endswith(u"b", 1)"""))
    assert(py.contains("""u"foo" in """))
    assert(py.contains(""".find(u"aa","""))
    assert(!py.contains(".partition("))
  }

  test("a single code point is read directly into its capture") {
    val result = StringMatcher(
      Local(Identifier.Name("s")),
      List(StrPart.IndexChar),
      List(LocalAnonMut(7)),
      None,
      Eval.now(8L)
    ).value
    assert(
      ExprTraversal
        .allLocalAnonMutIds(Always(result, Expr.UnitExpr))
        .contains(7L)
    )
    val usesCursor = ExprTraversal.foldNodes(result, false) {
      case (_, StringNext(_, _, _, Some(LocalAnonMut(7L)), _)) => true
      case (found, _)                                          => found
    }
    assert(usesCursor)
  }

  test("empty literal runs compact away and cannot separate adjacent globs") {
    val input = Local(Identifier.Name("s"))
    def compile(parts: List[StrPart]): BoolExpr[Unit] =
      StringMatcher[Eval, Unit](input, parts, Nil, None, Eval.now(0L)).value

    val empty = StrPart.LitStr("")
    assertEquals(compile(List(empty)), EqualsLit(input, Lit.Str("")))
    val _ = intercept[IllegalArgumentException] {
      compile(List(StrPart.WildStr, empty, StrPart.WildStr))
    }
    val _ = intercept[IllegalArgumentException] {
      compile(List(StrPart.IndexChar))
    }
  }

  test("mixed runs and nested guarded retries scan the original string") {
    val (c, py) = render("""package MixedSearch
export main
def main(s: String) -> String:
  match s:
    case "${left}$.{c}a${mid}b${right}" if (c, mid, right) matches (.'👋', "b", ""):
      left
    case _: "#"
""")
    assert(c.contains("bsts_cursor_next("), c)
    assert(c.contains("bsts_cursor_find("), c)
    // Predef defines uncons_String, so look at this package's code alone.
    val own = c.substring(c.indexOf("bsts_glob_MixedSearch_l_main("))
    assert(
      !own.contains("partition__String") && !own.contains("uncons__String"),
      c
    )
    assert(py.contains(""".find(u"b","""), py)
    assert(!py.contains(".partition(") && !py.contains(".rpartition("), py)
  }

  test(
    "loop bodies, unanchored lists and overlapping guards use cursor operations"
  ) {
    val (c, py) = render("""package CursorLoops
export (main, count, segment, split, retry)
def count(rest: String, n: Int) -> Int:
  loop rest:
    case "": n
    case "$.{_}${tail}": count(tail, n.add(1))
def segment(s: List[Char]) -> Bool: s matches [*_, .'a', *_, .'b', *_]
def split(s: String) -> String:
  match s:
    case "p${capture}z": capture
    case _: "#"
def retry(s: String) -> Bool: s matches "${_}aa${right}" if right matches "b${_}"
main = (count, segment, split, retry)
""")
    assert(c.contains("bsts_cursor_matches("), c)
    assert(c.contains("bsts_cursor_next("), c)
    assert(py.contains(""".find(u"aa","""), py)
  }

  test(
    "a matrix match shares a large terminal fallback containing cursor captures"
  ) {
    val (c, py) = render("""package CursorFallback
export main
def main(key: Option[Option[Int]], s: String) -> (String, String):
  match key:
    case Some(Some(0)): ("zero", "")
    case _:
      match s:
        case "prefix${tail}": ("prefix hit", tail)
        case "${a}=${b}": (a, b)
        case _: ("", "")
""")
    // Both searches must occur once, independent of which part of the
    // nested Option pattern failed.
    assertEquals(c.split("bsts_cursor_matches\\(", -1).length, 3, c)
    assertEquals(
      py.linesIterator.count(_.contains(""".startswith(u"prefix")""")),
      1,
      py
    )
    assertEquals(py.linesIterator.count(_.contains(""".find(u"=",""")), 1, py)
  }

  test("multiple interior runs keep both searches bounded by the suffix") {
    val (c, py) = render("""package Bounded
export main
def main(s: String) -> (String, String, String):
  match s:
    case "p${a}ab${b}c${d}z": (a, b, d)
    case _: ("", "", "")
""")
    assert(c.contains("BSTS_CURSOR_PREFIX"), c)
    assert(c.contains("BSTS_CURSOR_SUFFIX"), c)
    assertEquals(c.split("BSTS_CURSOR_ANYWHERE", -1).length, 3)
    assert(py.contains(""".find(u"ab","""), py)
    assert(py.contains(""".find(u"c","""), py)
  }
}
