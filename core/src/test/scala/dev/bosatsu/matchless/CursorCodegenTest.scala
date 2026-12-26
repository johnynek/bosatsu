package dev.bosatsu.matchless

import cats.data.NonEmptyList
import cats.Eval
import dev.bosatsu.IorMethods.*
import dev.bosatsu.pattern.StrPart
import dev.bosatsu.{
  CompileOptions, Identifier, LocationMap, Package, PackageMap, Par, Parser
}
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.codegen.clang.{ClangGen, Code}
import dev.bosatsu.codegen.python.PythonGen

class CursorCodegenTest extends munit.FunSuite {
  private def render(source: String, useCursors: Boolean): (String, String) = Par.noParallelism {
    val pack = Parser.unsafeParse(Package.parser, source)
    val pm = PackageMap.typeCheckParsed(
      NonEmptyList.one((("probe", LocationMap(source)), pack)),
      Nil,
      "<predef>",
      CompileOptions.Default
    ).strictToValidated.fold(errs => fail(errs.toList.mkString("\n")), identity)
    def namespace[A](typed: PackageMap.Typed[A]) =
      CompilationSource.packageMapWithLowering[A](new Lowering(useCursors)).namespace(typed)
    val ns = namespace(pm)
    val c = new ClangGen(ns)
      .renderMain(pack.name, Identifier.Name("main"), Code.Ident("run_main"))
      .fold(err => fail(err.toString), _.render(120))
    val python = PythonGen.renderAll(ns, Map.empty, Map.empty)(using summon[Par.EC])
    (c, python(())(pack.name)._2.render(120))
  }

  test("the same package can use either lowering in a single compiler process") {
    val (c, py) = render(CursorFixtures.source, useCursors = true)
    assert(c.contains("bsts_cursor_matches("))
    assert(c.contains("bsts_cursor_next("))
    assert(!c.contains("bsts_cursor_find("))
    assert(py.contains(""".startswith(u"http://")"""))
    assert(py.contains(""".endswith(u"b", 1)"""))
    assert(py.contains("""u"foo" in """))
    assert(py.contains(""".find(u"aa","""))
    assert(!py.contains(".partition("))
    val (plainC, plainPy) = render(CursorFixtures.source, useCursors = false)
    assert(!plainC.contains("bsts_cursor_"))
    assertNotEquals(plainPy, py)
  }

  test("the public matcher uses the configured lowering and reads the right capture") {
    val result = StringMatcher(
      Local(Identifier.Name("s")),
      List(StrPart.IndexChar),
      Vector(LocalAnonMut(7)),
      0,
      mustMatch = false,
      None,
      Eval.now(8L),
      (),
      (PackageMap.empty + PackageMap.predefCompiled).getDataRepr
    ).value
    assert(ExprTraversal.allLocalAnonMutIds(Always(result, Expr.UnitExpr)).contains(7L))
    val usesCursor = ExprTraversal.foldNodes(result, false) {
      case (_, StringNext(_, _, _, Some(LocalAnonMut(7L)), _)) => true
      case (found, _) => found
    }
    assertEquals(usesCursor, StringMatcher.cursorSpike)
  }

  test("loop bodies, unanchored lists and overlapping guards use cursor operations") {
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
""", useCursors = true)
    assert(c.contains("bsts_cursor_matches("), c)
    assert(c.contains("bsts_cursor_next("), c)
    assert(py.contains(""".find(u"aa","""), py)
  }

  test("a matrix match shares a large terminal fallback containing cursor captures") {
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
""", useCursors = true)
    // Both searches must occur once, independent of which part of the
    // nested Option pattern failed.
    assertEquals(c.split("bsts_cursor_matches\\(", -1).length, 3, c)
    assertEquals(py.linesIterator.count(_.contains(""".startswith(u"prefix")""")), 1, py)
    assertEquals(py.linesIterator.count(_.contains(""".find(u"=",""")), 1, py)
  }

  test("multiple interior runs keep both searches bounded by the suffix") {
    val (c, py) = render("""package Bounded
export main
def main(s: String) -> (String, String, String):
  match s:
    case "p${a}ab${b}c${d}z": (a, b, d)
    case _: ("", "", "")
""", useCursors = true)
    assert(c.contains("BSTS_CURSOR_PREFIX"), c)
    assert(c.contains("BSTS_CURSOR_SUFFIX"), c)
    assertEquals(c.split("BSTS_CURSOR_ANYWHERE", -1).length, 3)
    assert(py.contains(""".find(u"ab","""), py)
    assert(py.contains(""".find(u"c","""), py)
  }
}
