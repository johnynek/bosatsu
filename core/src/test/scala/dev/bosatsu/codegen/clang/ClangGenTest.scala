package dev.bosatsu.codegen.clang

import dev.bosatsu.matchless.FromTypedExpr
import dev.bosatsu.matchless.Syntax.ml
import dev.bosatsu.matchless
import cats.Show
import cats.data.NonEmptyList
import dev.bosatsu.Generators.genValidUtf
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.{
  CompileOptions,
  Generators,
  Identifier,
  Lit,
  LocationMap,
  Package,
  PackageMap,
  Par,
  Parser,
  Platform,
  Predef,
  PredefImpl,
  PredefNames,
  PackageName,
  TestUtils,
  Require,
  StringUtil
}
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource}
import dev.bosatsu.graph.Toposort
import dev.bosatsu.rankn.Type
import java.math.BigInteger
import scala.collection.immutable.{SortedMap, SortedSet}
import org.scalacheck.{Prop, Gen}

class ClangGenTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(if (Platform.isScalaJvm) 250000 else 1000)
      .withMaxDiscardRatio(10)

  private val float64Pack =
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
  private val int64Pack =
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu")

  private def typeCheckPackage(src: String): PackageMap.Typed[Any] = {
    val pack = Parser.unsafeParse(Package.parser, src)
    val nel = NonEmptyList.one((("test", LocationMap(src)), pack))
    Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }
  }

  private def typeCheckPackages(srcs: List[String]): PackageMap.Typed[Any] = {
    val parsed = srcs.zipWithIndex.map { case (src, idx) =>
      val pack = Parser.unsafeParse(Package.parser, src)
      ((s"test$idx", LocationMap(src)), pack)
    }
    val nel = NonEmptyList.fromListUnsafe(parsed)
    Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, Nil, "<predef>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }
  }

  private def extractCFunction(code: String, mangledNameFragment: String): String = {
    val start = code.indexOf(mangledNameFragment)
    assert(start >= 0, code)
    val headerStart = code.lastIndexOf("BValue ", start)
    assert(headerStart >= 0, code)
    // generated functions are static, and a runner is declared before main
    val nextFn = code.indexOf("\n\nBValue ", start)
    val nextStatic = code.indexOf("\n\nstatic ", start)
    val nextMain = code.indexOf("\n\nint ", start)
    val end =
      List(nextFn, nextStatic, nextMain)
        .filter(_ > headerStart)
        .sorted
        .headOption
        .getOrElse(code.length)
    code.slice(headerStart, end)
  }

  // the C rendered for a value of the last of these packages
  private def renderedC(srcs: List[String], main: String): String = {
    val pm = typeCheckPackages(srcs)
    val pack = Parser.unsafeParse(Package.parser, srcs.last).name
    Par.withEC {
      ClangGen(pm).renderMain(pack, Identifier.Name(main), Code.Ident("run_main"))
    } match {
      case Left(err)  => fail(err.toString)
      case Right(doc) => doc.render(120)
    }
  }

  private def deadCTemps(code: String): Set[String] = {
    val tempRe = raw"bsts_c_(?:a_\d+|l_branch__res\d+|l_cond\d+)".r
    val names = tempRe.findAllIn(code).toSet

    def lineReads(name: String, line: String): Boolean = {
      val trimmed = line.trim
      if (trimmed.startsWith(s"BValue $name") || trimmed.startsWith(s"_Bool $name")) {
        val eqIdx = line.indexOf('=')
        (eqIdx >= 0) && line.substring(eqIdx + 1).contains(name)
      } else if (trimmed.startsWith(s"$name =")) {
        val eqIdx = line.indexOf('=')
        (eqIdx >= 0) && line.substring(eqIdx + 1).contains(name)
      } else line.contains(name)
    }

    names.filterNot(name => code.linesIterator.exists(lineReads(name, _)))
  }

  private def canonicalizeGeneratedLocals(code: String): String = {
    def canonicalizeFamily(
        input: String,
        pattern: scala.util.matching.Regex,
        prefix: String
    ): String = {
      val mapping = scala.collection.mutable.Map.empty[String, String]
      var next = 0

      pattern.replaceAllIn(
        input,
        mat => {
          val matched = mat.matched.nn
          mapping.getOrElseUpdate(
            matched,
            {
              val renamed = s"$prefix$next"
              next += 1
              renamed
            }
          )
        }
      )
    }

    val normalizedTemps =
      canonicalizeFamily(code, raw"bsts_c_a_\d+".r, "bsts_c_a_")
    val normalizedConds =
      canonicalizeFamily(
        normalizedTemps,
        raw"bsts_c_l_cond\d+".r,
        "bsts_c_l_cond"
      )
    canonicalizeFamily(
      normalizedConds,
      raw"bsts_c_l_branch__res\d+".r,
      "bsts_c_l_branch__res"
    )
  }

  def assertPredefFns(
      fns: String*
  )(matches: String)(implicit loc: munit.Location) =
    TestUtils.checkPackageMap("""
x = 1    
""") { pm =>
      val fnSet = fns.toSet
      val predef = pm.toMap(PackageName.PredefName)
      val filtered =
        predef.filterLets(ident => fnSet(ident.sourceCodeRepr))
      val pm1 = PackageMap.fromIterable(filtered :: Nil)

      val res = Par.withEC {
        ClangGen(pm1).renderMain(
          PackageName.PredefName,
          Identifier.Name(fns.last),
          Code.Ident("run_main")
        )
      }

      res match {
        case Right(d) =>
          val rendered = canonicalizeGeneratedLocals(d.render(80))
          val expected = canonicalizeGeneratedLocals(matches)
          assertEquals(rendered, expected)
        case Left(e) => fail(e.toString)
      }
    }

  def md5HashToHex(content: String): String = {
    val md = java.security.MessageDigest.getInstance("MD5")
    val digest = md.digest(content.getBytes("UTF-8"))
    digest.map("%02x".format(_)).mkString
  }

  test("global keys preserve the declared C symbols for operators and literal names") {
    val pm = typeCheckPackage(
      """package Demo
        |external def operator +(x: Int, y: Int) -> Int
        |external def op__plus(x: Int, y: Int) -> Int
        |answer = op__plus(`+`(1, 2), 3)
        |""".stripMargin
    )
    Par.withEC {
      val gen = ClangGen(pm)
      val pack = PackageName.parts("Demo")
      val op = gen.generatedName((), pack, Identifier.Operator("+")).name
      val literal = gen.generatedName((), pack, Identifier.Name("op__plus")).name
      val code = gen.renderMain(pack, Identifier.Name("answer"), Code.Ident("run_main"))
        .fold(err => fail(err.toString), _.render(120))
      assertNotEquals(op, literal)
      assert(code.contains(s"$op("), code)
      assert(code.contains(s"$literal("), code)
    }
  }

  test("check build_List") {
    assertPredefFns("build_List")("""#include "bosatsu_runtime.h"
#include <stdlib.h>
#include "gc.h"

_Static_assert(BSTS_RUNTIME_ABI == 3, "Incompatible Bosatsu C runtime ABI");

static BValue bsts_c_t_lambda0(BValue bsts_c_b_a0, BValue bsts_c_b_b0) {
    return alloc_tagless2(bsts_c_b_a0, bsts_c_b_b0);
}

static const BSTS_Closure bsts_c_fn_0 = BSTS_STATIC_FN_INIT(2,
    bsts_c_t_lambda0);

static BValue bsts_glob_Bosatsu_l_Predef_l_build__List(BValue bsts_c_b_fn0) {
    return call_fn2(bsts_c_b_fn0,
        BSTS_VALUE_FROM_PTR(&bsts_c_fn_0),
        alloc_enum0(0));
}

static const BSTS_Closure bsts_c_fn_1 = BSTS_STATIC_FN_INIT(1,
    bsts_glob_Bosatsu_l_Predef_l_build__List);

int run_main(BValue main_value, int argc, char** argv);

int main(int argc, char** argv) {
    BSTS_GC_INIT();
    init_statics();
    atexit(free_statics);
    BValue main_value = BSTS_VALUE_FROM_PTR(&bsts_c_fn_1);
    return run_main(main_value, argc, argv);
}""")

  }
  test("check foldr_List") {
    assertPredefFns("foldr_List")("""#include "bosatsu_runtime.h"
#include <stdlib.h>
#include "gc.h"

_Static_assert(BSTS_RUNTIME_ABI == 3, "Incompatible Bosatsu C runtime ABI");

static BValue bsts_c_t_lambda__loop0(BValue bsts_c_b___a0,
    BValue bsts_c_b___b0,
    BValue bsts_c_b_list00) {
    if (bsts_c_b_list00 == alloc_enum0(0)) {
        return bsts_c_b___a0;
    }
    else {
        BValue bsts_c_a_0 = get_tagless_index(bsts_c_b_list00, 0);
        BValue bsts_c_a_1 = get_tagless_index(bsts_c_b_list00, 1);
        BValue bsts_c_b_h0 = bsts_c_a_0;
        BValue bsts_c_b_t0 = bsts_c_a_1;
        return call_fn2(bsts_c_b___b0,
            bsts_c_b_h0,
            bsts_c_t_lambda__loop0(bsts_c_b___a0, bsts_c_b___b0, bsts_c_b_t0));
    }
}

static BValue bsts_glob_Bosatsu_l_Predef_l_foldr__List(BValue bsts_c_b_list0,
    BValue bsts_c_b_fn0,
    BValue bsts_c_b_acc0) {
    return bsts_c_t_lambda__loop0(bsts_c_b_acc0, bsts_c_b_fn0, bsts_c_b_list0);
}

static const BSTS_Closure bsts_c_fn_0 = BSTS_STATIC_FN_INIT(3,
    bsts_glob_Bosatsu_l_Predef_l_foldr__List);

int run_main(BValue main_value, int argc, char** argv);

int main(int argc, char** argv) {
    BSTS_GC_INIT();
    init_statics();
    atexit(free_statics);
    BValue main_value = BSTS_VALUE_FROM_PTR(&bsts_c_fn_0);
    return run_main(main_value, argc, argv);
}""")
  }

  test("direct call for local non-closure recursive lambda") {
    TestUtils.checkPackageMap("""
enum MyList:
  Empty
  More(tail: MyList)

def foldr_local(list, fn, acc):
  def loop(acc1, fn1, list1):
    recur list1:
      case Empty: acc1
      case More(t): fn1(loop(acc1, fn1, t))
  loop(acc, fn, list)

main = foldr_local
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("foldr_local"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(
            "return bsts_c_t_lambda__loop\\d*\\(".r
              .findFirstIn(rendered)
              .nonEmpty
          )
          assert(!rendered.contains("return call_fn3(bsts_c_b_loop"))
          assert(
            """BSTS_STATIC_FN_INIT\(3,\s*bsts_c_t_lambda__loop""".r
              .findFirstIn(rendered).isEmpty
          )
      }
    }
  }

  test("guarded middle list search lowers to a scan loop in C") {
    val pm = typeCheckPackage("""package Test

def has_two(xs):
  xs matches [*_, x, *_] if x matches 2

main = has_two
""")
    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        TestUtils.testPackage,
        Identifier.Name("has_two"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(120)
        val hasTwo = extractCFunction(rendered, "_l_has__two(BValue")

        val loopPattern =
          """(?s)while \(bsts_c_l_cond\d+\) \{\s*BValue bsts_c_b_x\d+ = get_tagless_index\(bsts_c_a_\d+, 0\);\s*if \(bsts_integer_equals\(bsts_c_b_x\d+,\s*bsts_integer_from_int\(2\)\)\) \{\s*bsts_c_a_\d+ = \(BValue\)\(0\);\s*bsts_c_a_\d+ = \(BValue\)\(1\);\s*\}\s*else if \(bsts_is_tagless_boxed\(bsts_c_a_\d+\)\) \{\s*bsts_c_a_\d+ = bsts_c_a_\d+;\s*bsts_c_a_\d+ = get_tagless_index\(bsts_c_a_\d+, 1\);""".r

        assert(loopPattern.findFirstIn(hasTwo).nonEmpty, hasTwo)
        assertEquals(deadCTemps(hasTwo), Set.empty, hasTwo)
    }
  }

  test("segmented end-anchored list search lowers to one suffix-positioning loop in C") {
    val pm = typeCheckPackage("""package Test

def find_before_one(xs):
  match xs:
    case [*_, x, *_, 1]: x
    case _: 0

main = find_before_one
""")
    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        TestUtils.testPackage,
        Identifier.Name("find_before_one"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(120)
        val findBeforeOne = extractCFunction(rendered, "_l_find__before__one(BValue")
        val whileCount = "while \\(".r.findAllMatchIn(findBeforeOne).length
        val selfAdvancingTemps =
          """(bsts_c_a_\d+) = get_tagless_index\(\1, 1\);""".r
            .findAllMatchIn(findBeforeOne)
            .map(_.group(1))
            .toSet
        val trailingOnePattern =
          """(?s)bsts_integer_equals\(bsts_c_a_\d+,\s*bsts_integer_from_int\(1\)\) && \(bsts_c_a_\d+ == alloc_enum0\(0\)\);""".r

        assertEquals(whileCount, 2, findBeforeOne)
        assert(
          selfAdvancingTemps.size == 2,
          findBeforeOne
        )
        assert(
          trailingOnePattern.findFirstIn(findBeforeOne).nonEmpty,
          findBeforeOne
        )
        assertEquals(deadCTemps(findBeforeOne), Set.empty, findBeforeOne)
    }
  }

  test("string literals of at most five bytes are immediates") {
    val pm = typeCheckPackage("""package Test

def classify(s):
  match s:
    case "": 0
    case "abcde": 1
    case "abcdef": 2
    case "\u00e9": 3
    case _: 4

main = classify
""")
    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        TestUtils.testPackage,
        Identifier.Name("classify"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        // a long call can be laid out over several lines
        val rendered = doc.render(120).replaceAll("\\s+", " ")
        assert(
          rendered.contains("BSTS_TINY_STRING_LITERAL(0, 0, 0, 0, 0, 0)"),
          rendered
        )
        assert(
          rendered.contains("BSTS_TINY_STRING_LITERAL(5, 97, 98, 99, 100, 101)"),
          rendered
        )
        // one code point, two bytes of UTF-8
        assert(
          rendered.contains("BSTS_TINY_STRING_LITERAL(2, 195, 169, 0, 0, 0)"),
          rendered
        )
        // six bytes do not fit in the value, so this one is a static object
        assert(
          rendered.contains("BSTS_STATIC_STRING_INIT(6, \"abcdef\")"),
          rendered
        )
        // and it is the only literal classify reads from memory
        val classify =
          extractCFunction(doc.render(120), "_l_classify(BValue")
            .takeWhile(_ != '}')
        assertEquals("bsts_c_t_strlit".r.findAllIn(classify).length, 1, classify)
        assertEquals(
          "BSTS_TINY_STRING_LITERAL".r.findAllIn(classify).length,
          3,
          classify
        )
    }
  }

  test("direct comparisons use the zero, string, and code point operations") {
    val fn = ml"""
      (fn [n s t a b]
        [(if (= n 0) 1 0)
         (if (int/< 0 n) 1 0)
         (if (str/< s t) 1 0)
         (if (str/= s t) 1 0)
         (if (char/> a b) 1 0)
         (if (char/= a b) 1 0)])
    """
    val code = renderMatchlessMain(fn, Map.empty)
    assertEquals("bsts_integer_cmp_zero".r.findAllIn(code).length, 2, code)
    assertEquals("bsts_string_cmp".r.findAllIn(code).length, 1, code)
    assertEquals("bsts_string_equals".r.findAllIn(code).length, 1, code)
    assertEquals("bsts_char_code_point_from_value".r.findAllIn(code).length, 2, code)
  }

  test("embedded NUL string comparisons negate equality and share one literal") {
    val fn = ml"""
      (fn [s]
        [(if (= s "ab\u0000cde") 1 0)
         (if (not= s "ab\u0000cde") 1 0)])
    """
    val code = renderMatchlessMain(fn, Map.empty)
    assertEquals("bsts_string_equals".r.findAllIn(code).length, 2, code)
    assertEquals("!bsts_string_equals".r.findAllIn(code).length, 1, code)
    assertEquals("BSTS_STATIC_STRING_INIT".r.findAllIn(code).length, 1, code)
    assert(code.contains("""BSTS_STATIC_STRING_INIT(6, "ab" "\x0" "cde")"""), code)
    assert(!code.contains("bsts_string_from_utf8_bytes_copy"), code)
  }

  test("numeric literal inequalities negate the runtime equality predicates") {
    val fn = ml"""
      (fn [n f]
        [(if (not= n 18446744073709551617N) 1 0)
         (if (not= f -0.0) 1 0)])
    """
    val code = renderMatchlessMain(fn, Map.empty)
    assert(code.contains("!bsts_integer_equals"), code)
    assert(code.contains("!bsts_float64_equals"), code)
  }

  test("segmented string search lowers cleanly in C") {
    val hasFooPm = typeCheckPackage("""package Test

def has_foo(s):
  s matches "${_}foo${_}"

main = has_foo
""")
    val fooBeforeBarPm = typeCheckPackage("""package Test

def foo_before_bar(s):
  s matches "${_}foo${_}bar"

main = foo_before_bar
""")
    val hasFooRenderedE = Par.withEC {
      ClangGen(hasFooPm).renderMain(
        TestUtils.testPackage,
        Identifier.Name("has_foo"),
        Code.Ident("run_main")
      )
    }
    val fooBeforeBarRenderedE = Par.withEC {
      ClangGen(fooBeforeBarPm).renderMain(
        TestUtils.testPackage,
        Identifier.Name("foo_before_bar"),
        Code.Ident("run_main")
      )
    }

    (hasFooRenderedE, fooBeforeBarRenderedE) match {
      case (Right(hasFooDoc), Right(fooBeforeBarDoc)) =>
        val hasFoo = extractCFunction(hasFooDoc.render(120), "_l_has__foo(BValue")
        val fooBeforeBar =
          extractCFunction(fooBeforeBarDoc.render(120), "_l_foo__before__bar(BValue")

        assertEquals("while \\(".r.findAllMatchIn(hasFoo).length, 0, hasFoo)
        assert(hasFoo.contains("foo"), hasFoo)
        assertEquals(deadCTemps(hasFoo), Set.empty, hasFoo)

        assert(!fooBeforeBar.contains("while ("), fooBeforeBar)
        assert(hasFoo.contains("bsts_cursor_matches("), hasFoo)
        assert(fooBeforeBar.contains("bsts_cursor_matches("), fooBeforeBar)
        assert(!fooBeforeBar.contains("bsts_cursor_find("), fooBeforeBar)
        assert(!fooBeforeBar.contains("substring"), fooBeforeBar)
        assert(fooBeforeBar.contains("foo"), fooBeforeBar)
        assert(fooBeforeBar.contains("bar"), fooBeforeBar)
        assertEquals(deadCTemps(fooBeforeBar), Set.empty, fooBeforeBar)
      case (Left(err), _) =>
        fail(err.toString)
      case (_, Left(err)) =>
        fail(err.toString)
    }
  }

  test("a cursor step known to succeed still advances once before slicing") {
    val main = ml"""
      (fn [s]
        (let-mut [!0 !1]
          (do (set! !0 str/zero)
              (set! !1 s)
              (while (str/next? :advance s !0 nil nil)
                (do (assert (str/next? :advance s !0 nil !0))
                    (set! !1 (str/slice s !0 nil)) nil))
              !1)))
    """
    val code = renderMatchlessMain(main, Map.empty)
    assert(!code.contains("bsts_cursor_index("), code)
    assert(!code.contains("bsts_integer_from_int(0)"), code)
    val step = code.linesIterator.filter(_.trim.startsWith("bsts_cursor_next(")).toList
    assertEquals(step.size, 1, code)
    assert(step.head.contains("&"), code)
    assert(code.indexOf(step.head) < code.indexOf("bsts_string_substring_tail("), code)
  }

  test("a literal window can fuse private cursors and publish both slices") {
    val split = ml"""
      (fn [s] (let-mut [!0 !1]
        (if (let-mut [!2 !3]
              (and (str/find? :anywhere s str/zero nil "👋" !2 !3)
                   (set! !0 (str/slice s str/zero !2))
                   (set! !1 (str/slice s !3 nil))))
            [!0 !1] ["" ""])))
    """
    val code = renderMatchlessMain(split, Map.empty)
    assert(code.contains("bsts_cursor_matches("), code)
    assert(!code.contains("bsts_cursor_find("), code)
    assert(!code.contains("bsts_string_substring"), code)
  }

  test("only an exact character equality can become whole-string equality") {
    val exact = ml"""
      (fn [s] (let-mut [!0]
        (if (str/next? :require-end s str/zero !0 nil)
            (let [c !0] (if (= c (char "👋")) true false)) false)))
    """
    val advance = ml"""
      (fn [s] (let-mut [!0]
        (if (str/next? :advance s str/zero !0 nil)
            (let [c !0] (if (= c (char "👋")) true false)) false)))
    """
    val code = renderMatchlessMain(exact, Map.empty)
    assert(code.contains("bsts_string_equals("), code)
    assert(!code.contains("bsts_cursor_next("), code)
    assert(renderMatchlessMain(advance, Map.empty).contains("bsts_cursor_next("))
  }

  private def staticUnaryFunctions(code: String): Map[String, String] =
    """static const BSTS_Closure (bsts_c_fn_\d+) = BSTS_STATIC_FN_INIT\(1,\s*(\w+)\);""".r
      .findAllMatchIn(code)
      .map(m => m.group(1).nn -> m.group(2).nn)
      .toMap

  private def staticFunctionRefs(code: String): List[String] =
    """BSTS_VALUE_FROM_PTR\(&(bsts_c_fn_\d+)\)""".r
      .findAllMatchIn(code)
      .map(_.group(1).nn)
      .toList

  test("a lifted callback can call its enclosing function without boxing it") {
    val fn = ml"(fn loop [x] (if x (Test/use (fn [a] (if a true (Test/loop a)))) false))"
    val code = renderMatchlessProgram(
      List(
        Identifier.Name("use") -> ml"(fn [f] (f false))",
        Identifier.Name("loop") -> fn,
        Identifier.Name("main") -> ml"(Test/loop true)"
      ),
      Map.empty
    )
    val symbol = "bsts_glob_Test_l_loop"
    val decl = code.indexOf(s"static BValue $symbol(")
    val lifted = code.indexOf("static BValue bsts_c_t_lambda")
    val call = code.indexOf(s"$symbol(", lifted)
    val body = code.lastIndexOf(s"static BValue $symbol(")
    assert(decl >= 0 && decl < lifted && lifted < call && call < body, code)
    assert(!staticUnaryFunctions(code).valuesIterator.contains(symbol), code)
  }

  test("an indirect global callee inside a loop is prepared once") {
    val make = ml"(fn [x] (fn [s] {:captures [x]} (if s slot-0 false)))"
    val fn = ml"""
      (fn [x] (let-mut [!0]
        (do (set! !0 x) (while !0 (do (set! !0 (Test/digit !0)) nil)) !0)))
    """
    val code = renderMatchlessProgram(
      List(
        Identifier.Name("make") -> make,
        Identifier.Name("digit") -> ml"(Test/make false)",
        Identifier.Name("main") -> fn
      ),
      Map.empty
    )
    val prepare = code.indexOf("bsts_prepare_call(bsts_glob_Test_l_digit())")
    val loop = code.indexOf("while (")
    assert(prepare >= 0 && prepare < loop && loop < code.indexOf("call_prepared1("), code)
  }

  test("a recursive function passed as a value has a declaration before its static closure") {
    val code = renderedC(
      List("""package Test
        |
        |enum Cont[a: *]:
        |  Item(a: a)
        |  Next(use: (Cont[a] -> a) -> a)
        |
        |def loop[a](box: Cont[a]) -> a:
        |  recur box:
        |    case Item(a): a
        |    case Next(cont_fn): cont_fn(loop)
        |
        |main = loop
        |""".stripMargin),
      "loop"
    )
    val symbol = "bsts_glob_Test_l_loop"
    val values = staticUnaryFunctions(code).filter(_._2 == symbol)
    assertEquals(values.size, 1)
    val name = values.head._1
    val decl = code.indexOf(s"static BValue $symbol(")
    val init = code.indexOf(s"static const BSTS_Closure $name =")
    val body = code.lastIndexOf(s"static BValue $symbol(")
    assert(decl >= 0 && decl < init && init < body)
    val loop = extractCFunction(code.substring(body), s"$symbol(")
    assertEquals(staticFunctionRefs(loop), List(name))
    assert(code.contains(s"BValue main_value = BSTS_VALUE_FROM_PTR(&$name);"))
  }

  test("identity definitions and first-class constructors share one C function pointer") {
    TestUtils.checkPackageMap("""
      |struct Box(value: Int)
      |def keep(x: Int): x
      |def same(other: Int): other
      |wrap = Box
      |main = (keep, same, wrap, Box)
      |""".stripMargin) { pm =>
      Par.withEC {
        val gen = ClangGen(pm)
        val pack = TestUtils.testPackage
        val code = gen.renderMain(pack, Identifier.Name("main"), Code.Ident("run_main"))
          .fold(err => fail(err.display.render(80)), _.render(120))
        val targets = List("keep", "same", "wrap").map { name =>
          val symbol = gen.generatedName((), pack, Identifier.Name(name)).name
          val prefix = s"#define $symbol "
          code.linesIterator.find(_.startsWith(prefix))
            .getOrElse(fail(s"missing alias for $name")).stripPrefix(prefix)
        }
        assertEquals(targets.distinct.size, 1)
        val shared = targets.head
        assertEquals(code.linesIterator.count(_.startsWith(s"static BValue $shared(")), 1)
        val values = staticUnaryFunctions(code).filter(_._2 == shared)
        assertEquals(values.size, 1)
        val main = extractCFunction(code, "bsts_init_Test_l_main(void)")
        assertEquals(staticFunctionRefs(main), List.fill(4)(values.head._1))
        assert(!code.contains("alloc_struct1("))
      }
    }
  }

  test("tree shaking keeps reverse for named list splices before other items") {
    TestUtils.checkPackageMap("""
def before(xs: List[Int]) -> List[Int]:
  match xs:
    case ([*pre, 1, *rest] | [*pre, 0, *rest]) if rest matches [1, *_]: pre
    case _: []

def after(xs: List[Int]) -> List[Int]:
  match xs:
    case [*_, 1, *rest]: rest
    case _: []

def guard(xs: List[Int]) -> List[Int]:
  match xs:
    case _ if xs matches [*pre, 1, *_]: pre
    case _: []
""") { pm =>
      val pack = TestUtils.testPackage
      val predef = PackageName.PredefName
      def check(name: String, needsReverse: Boolean): Unit = {
        val main = Identifier.Name(name)
        val (_, expr) = pm.toMap(pack).program._1.getLet(main)
          .getOrElse(fail(s"missing $name"))
        assert(!expr.globals((predef, PredefNames.reverse_List)))
        val shaken = PackageMap.treeShake(pm, Set((pack, main)))
        assertEquals(
          shaken.toMap(predef).program._1.getLet(PredefNames.reverse_List).isDefined,
          needsReverse
        )
        Par.withEC {
          ClangGen(shaken).renderMain(pack, main, Code.Ident("run_main"))
            .fold(err => fail(err.display.render(80)), _ => ())
        }
      }
      check("before", needsReverse = true)
      check("after", needsReverse = false)
      check("guard", needsReverse = true)
    }
  }

  test("lifting an outer function keeps the identity first lifted in its body") {
    TestUtils.checkPackageMap("""
      |struct Box(value: Int)
      |main = ((n -> (n, Box)), (m -> (Box, m)))
      |""".stripMargin) { pm =>
      val pack = TestUtils.testPackage
      val main = Identifier.Name("main")
      // Keep Predef from introducing an earlier identity.
      val onlyMain = PackageMap.treeShake(pm, Set((pack, main)))
      Par.withEC {
        val code = ClangGen(onlyMain).renderMain(pack, main, Code.Ident("run_main"))
          .fold(err => fail(err.display.render(80)), _.render(120))
        // Both outer lambdas refer to the same constructor.
        val lifted = code.linesIterator.filter(_.startsWith("static BValue bsts_c_t_lambda"))
        assertEquals(lifted.size, 3, code)
      }
    }
  }

  test("top-level unit-arg function compiles to direct C function") {
    TestUtils.checkPackageMap("""
enum Nat:
  Z
  S(prev: Nat)

def source(n):
  loop n:
    case Z: 0
    case S(prev): source(prev)

def set_in_range_ok(_):
  match source(S(Z)):
    case 0: 0
    case _: 1

main = set_in_range_ok
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("set_in_range_ok"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(
            "BValue bsts_glob_.*set__in__range__ok\\(BValue ".r
              .findFirstIn(rendered)
              .nonEmpty
          )
          assert(
            "bsts_stat_.*set__in__range__ok".r
              .findFirstIn(rendered)
              .isEmpty
          )
          assert(
            "bsts_read_or_build\\(&bsts_stat_.*set__in__range__ok".r
              .findFirstIn(rendered)
              .isEmpty
          )
      }
    }
  }

  test("alpha-equivalent lifted functions share one definition and static closure") {
    val main = ml"""
      [(fn [x] (let [a (x 0)] (x a)))
       (fn [y] (let [%8 (y 0)] (y %8)))
       (fn [z] (let [b (z 0)] (z z)))]
    """
    val code = renderMatchlessMain(main, Map.empty)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_lambda")), 2, code)
    assertEquals(staticUnaryFunctions(code).size, 2, code)
    val refs = staticFunctionRefs(code)
    assertEquals(refs.length, 3, code)
    assertEquals(refs(0), refs(1), code)
    assertNotEquals(refs(0), refs(2), code)
  }

  test("shared code still takes each closure's own captures") {
    val main = ml"""
      (fn [left right]
        [(fn [x] {:captures [left]} (slot-0 x))
         (fn [y] {:captures [right]} (slot-0 y))])
    """
    val code = renderMatchlessMain(main, Map.empty)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_closure")), 1, code)
    assertEquals(code.linesIterator.count(_.contains("BSTS_NEW_CLOSURE(1, 1,")), 2, code)
    assert(code.contains("->slots[0] = bsts_c_b_left0;"), code)
    assert(code.contains("->slots[0] = bsts_c_b_right0;"), code)
  }

  test("the lifted key retains the number of slots even when they are unused") {
    val main = ml"""
      (fn [a b]
        [(fn [x] x)
         (fn [y] {:captures [a]} y)
         (fn [z] {:captures [a b]} z)])
    """
    val code = renderMatchlessMain(main, Map.empty)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_lambda")), 1, code)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_closure")), 2, code)
  }

  test("a nested closure's capture selection distinguishes its enclosing functions") {
    val main = ml"""
      [(fn [a b] (fn [x] {:captures [a]} [slot-0 x]))
       (fn [a b] (fn [y] {:captures [b]} [slot-0 y]))]
    """
    val code = renderMatchlessMain(main, Map.empty)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_lambda")), 2, code)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_closure")), 1, code)
    assert(code.contains("->slots[0] = bsts_c_b_a0;"), code)
    assert(code.contains("->slots[0] = bsts_c_b_b0;"), code)
  }

  test("an argument shadows self even when its lambda is lifted first") {
    val main = ml"[(fn f [f] f) (fn g [x] x) (fn h [y] h)]"
    val code = renderMatchlessMain(main, Map.empty)
    assertEquals(staticUnaryFunctions(code).values.toSet.size, 2, code)
    assert(code.contains("return bsts_c_b_f1;"), code)
  }

  test("a repeated argument binds the last parameter when its code is shared") {
    val main = ml"[(fn [x x] x) (fn [a b] b) (fn [a b] a)]"
    val code = renderMatchlessMain(main, Map.empty)
    assertEquals(code.linesIterator.count(_.startsWith("static BValue bsts_c_t_lambda")), 2, code)
    assert(code.contains("(BValue bsts_c_b_x0, BValue bsts_c_b_x1)"), code)
    assert(code.contains("return bsts_c_b_x1;"), code)
  }

  test("lifted lambdas keep distinct accessors for different enum families") {
    val main = ml"""
      [(fn [x] (get-enum x 1 0 [0 1]))
       (fn [x] (get-enum x 1 0 [1 1]))]
    """
    val code = renderMatchlessMain(main, Map.empty)
    assert(code.contains("get_tagless_index("), code)
    assert(code.contains("get_enum_index("), code)
  }

  test("lambdas that differ only in the sign of a zero stay two C functions") {
    // C caches lifted lambdas by their Matchless expression, so the cache
    // key has to tell 0.0 from -0.0
    TestUtils.checkPackageMap("""
fns = [x -> divf(x, 0.0), x -> divf(x, -0.0)]

def use(_):
  fns.map_List(f -> f(1.0))

main = use
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("use"),
          Code.Ident("run_main")
        )
      }

      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(100)
          // the bits of 0.0 and of -0.0
          assert(rendered.contains("UINT64_C(0)"), rendered)
          assert(rendered.contains("UINT64_C(9223372036854775808)"), rendered)
      }
    }
  }

  test("top-level captured lambda stays a cached closure value in C") {
    TestUtils.checkPackageMap("""
def choose(eq):
  (left, right) -> eq(left, right)

eq_int_alias = choose(eq_Int)

def use(_):
  eq_int_alias(1, 2)

main = use
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("use"),
          Code.Ident("run_main")
        )
      }

      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(100)
          assert(
            "static _Atomic BValue bsts_stat_.*eq__int__alias".r
              .findFirstIn(rendered)
              .nonEmpty
          )
          assert(
            "bsts_read_or_build\\(&bsts_stat_.*eq__int__alias".r
              .findFirstIn(rendered)
              .nonEmpty
          )
          assert(
            "BValue bsts_glob_.*eq__int__alias\\(BValue ".r
              .findFirstIn(rendered)
              .isEmpty
          )
      }
    }
  }

  test("tree shaking drops the getter and cache of a bypassed newtype alias") {
    val pm = typeCheckPackages(List(
      """package Wrapper
        |export Box(), compare
        |struct Box(value: Int)
        |external def raw(x: Int, y: Int) -> Comparison
        |def compare(Box(x): Box, Box(y): Box) -> Comparison: raw(x, y)
        |""".stripMargin,
      """package Test
        |from Wrapper import Box, compare
        |def check(x: Box): compare(x, Box(1))
        |""".stripMargin
    ))
    val pack = PackageName.parts("Test")
    val check = Identifier.Name("check")
    val wrapper = PackageName.parts("Wrapper")
    val compare = Identifier.Name("compare")
    val getter = "bsts_glob_Wrapper_l_compare"
    val cache = "bsts_stat_Wrapper_l_compare"
    Par.withEC {
      val ns = CompilationSource.namespace(pm)
      def render(mode: ClangTranspiler.EmitMode, roots: Set[(PackageName, Identifier)]): String =
        new ClangGen(mode(ns, roots))
          .renderMain(pack, check, Code.Ident("run_main"))
          .fold(err => fail(err.display.render(80)), _.render(120))

      val roots = Set(pack -> (check: Identifier))
      val shaken = render(ClangTranspiler.EmitMode.Shake, roots)
      val caller = extractCFunction(shaken, "bsts_glob_Test_l_check(BValue")
      assert(caller.contains("bsts_glob_Wrapper_l_raw("), caller)
      assert(!shaken.contains(getter), shaken)
      assert(!shaken.contains(cache), shaken)

      val selected = render(ClangTranspiler.EmitMode.Shake, roots + (wrapper -> compare))
      val all = render(ClangTranspiler.EmitMode.All, roots)
      List(selected, all).foreach { code =>
        assert(code.contains(getter), code)
        assert(code.contains(cache), code)
      }
    }
  }

  test("top-level function alias chains stay direct calls in C") {
    val pm = typeCheckPackages(
      List(
        int64Pack,
        """package Test
          |
          |from Bosatsu/Num/Int64 import (
          |  Int64,
          |  add_Int64,
          |)
          |
          |add_alias = add_Int64
          |add_alias2 = add_alias
          |
          |def add1(x: Int64) -> Int64:
          |  add_alias2(x, 1i64)
          |
          |main = add1
          |""".stripMargin
      )
    )

    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        PackageName.parse("Test").get,
        Identifier.Name("add1"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(120)
        val add1Fn = extractCFunction(rendered, "_l_add1(BValue")
        assert(
          add1Fn.contains("bsts_glob_Bosatsu_l_Num_l_Int64_l_add__Int64"),
          add1Fn
        )
        assert(!add1Fn.contains("call_fn2("), add1Fn)
        assert(!add1Fn.contains("bsts_glob_Test_l_add__alias2"), add1Fn)
      }
    }

  test(
    "top-level unit-arg function remains direct when nested matches share False branches"
  ) {
    TestUtils.checkPackageMap("""
enum Nat:
  Z
  S(prev: Nat)

enum Dig:
  D0
  D1
  D2
  D3
  D4
  D8

enum L:
  E
  N(h: Dig, t: L)

enum MaybeL:
  Some(arr: L)
  None

def mk(n):
  loop n:
    case Z: Some(N(D0, N(D1, N(D2, N(D3, N(D4, E))))))
    case S(prev): mk(prev)

def set_in_range_ok(_: ()):
  match mk(S(Z)):
    case Some(arr):
      match arr:
        case N(D0, N(D8, N(D2, N(D3, N(D4, E))))): 1
        case _: 0
    case None: 0

main = set_in_range_ok
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("set_in_range_ok"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(
            "BValue bsts_glob_.*set__in__range__ok\\(BValue ".r
              .findFirstIn(rendered)
              .nonEmpty
          )
          assert(
            "bsts_stat_.*set__in__range__ok".r
              .findFirstIn(rendered)
              .isEmpty
          )
          assert(
            "bsts_read_or_build\\(&bsts_stat_.*set__in__range__ok".r
              .findFirstIn(rendered)
              .isEmpty
          )
          assert(
            "call_fn1\\(bsts_glob_.*set__in__range__ok\\(\\)".r
              .findFirstIn(rendered)
              .isEmpty
          )
      }
    }
  }

  test(
    "matrix column scoring checks discriminating literal before wide struct projection in C"
  ) {
    TestUtils.checkPackageMap("""
struct Triple(a, b, c)
struct Pair(left, right)

def pick(p):
  match p:
    case Pair(Triple(a, _, _), 0): a
    case Pair(Triple(_, b, _), 1): b
    case Pair(Triple(_, _, c), _): c

main = pick
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("pick"),
          Code.Ident("run_main")
        )
      }

      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          val pickStart = rendered.indexOf("_l_pick(BValue")
          assert(pickStart >= 0, rendered)
          val mainStart = rendered.indexOf("int main(", pickStart)
          val pickFn =
            if (mainStart > pickStart) rendered.slice(pickStart, mainStart)
            else rendered.drop(pickStart)

          val firstDiscriminatingCheck =
            "bsts_integer_equals\\(bsts_c_a_\\d+".r
              .findFirstMatchIn(pickFn)
              .map(_.start)
              .getOrElse(-1)
          assert(firstDiscriminatingCheck >= 0, pickFn)
          val firstWideProj =
            "get_struct_index\\([^\\n]*, 2\\)".r
              .findFirstMatchIn(pickFn)
              .map(_.start)
              .getOrElse(-1)
          assert(firstWideProj >= 0, pickFn)
          assert(firstWideProj > firstDiscriminatingCheck, pickFn)
      }
    }
  }

  test("CheckVariantSet guards compile to direct variant membership comparisons") {
    val mainExpr = ml"""
      (fn [v]
        (cond
          (variant-set? v [0 1] [0 0 0 0 0]) 1
          (variant-set? v [3 4] [0 0 0 0 0]) 2
          (variant-set? v [1 3] [0 0 0 0 0]) 3
          (variant-set? v [0 2 4] [0 0 0 0 0]) 4
          (variant-set? v [0 1 2 3 4] [0 0 0 0 0]) 5
          :else 0))
    """
    val rendered = renderMatchlessMain(mainExpr, Map.empty)
    assert(rendered.contains("< 2"), rendered)
    assert(rendered.contains(">= 3"), rendered)
    assert(rendered.contains("== 1"), rendered)
    assert(rendered.contains("== 3"), rendered)
    assert(rendered.contains("!= 1"), rendered)
    assert(rendered.contains("!= 3"), rendered)
    assert(rendered.contains("||"), rendered)
    assert(rendered.contains("&&"), rendered)
    assert(
      // no variant of this enum has fields: the value is the variant
      "int bsts_c_l_variant\\d+ = \\(int\\)bsts_c_b_v\\d+;".r
        .findFirstIn(rendered)
        .nonEmpty,
      rendered
    )
    assert(!rendered.contains("get_variant"), rendered)
  }

  private def renderMatchlessMain(
      mainExpr: matchless.Expr[Unit],
      externalFns: Map[PackageName, List[(Identifier.Bindable, Type)]]
  ): String =
    renderMatchlessProgram(List(Identifier.Name("main") -> mainExpr), externalFns)

  private def renderMatchlessProgram(
      definitions: List[(Identifier.Bindable, matchless.Expr[Unit])],
      externalFns: Map[PackageName, List[(Identifier.Bindable, Type)]]
  ): String = {
    val pn = PackageName.parts("Test")
    val ns: CompilationNamespace[Unit] = new CompilationNamespace[Unit] {
      implicit val keyOrder: Ordering[Unit] = new Ordering[Unit] {
        def compare(x: Unit, y: Unit): Int = 0
      }
      val keyShow: Show[Unit] = Show.show(_ => "root")
      def identOf(k: Unit, p: PackageName): NonEmptyList[String] = p.parts
      def depFor(src: Unit, p: PackageName): Unit = ()
      def rootKey: Unit = ()
      val topoSort: Toposort.Result[(Unit, PackageName)] =
        Toposort.Success(Vector(NonEmptyList.one(((), pn))))
      val compiled = SortedMap(() -> Map(pn -> definitions.map { case (n, e) =>
        matchless.Name.fromBindable(n) -> e
      }))
      def compiledWithMatchlessOptions(
          localPassOptions: matchless.LocalPassOptions,
          enableGlobalInlining: Boolean
      ): SortedMap[Unit, FromTypedExpr.Compiled[Unit]] = compiled
      val entryPackages: PackageMap.Typed[Any] = PackageMap.empty
      val externals = Right(SortedMap(() -> externalFns))
      def treeShake(
          roots: Set[(PackageName, Identifier)]
      ): CompilationNamespace[Unit] = this
      def rootPackages =
        SortedSet(pn)
    }
    new ClangGen(ns)
      .renderMain(pn, Identifier.Name("main"), Code.Ident("run_main"))
      .fold(err => fail(err.toString), _.render(120))
  }

  test("C prepares a stable loop parameter once and retains its original value") {
    def render(update: matchless.Expr[Unit]): String = {
      val main = ml"""
        (fn [f g]
          (let-mut [!0 !1]
            (do (set! !0 f)
                (set! !1 true)
                (while !1 (do (set! !1 $update) nil))
                !1)))
      """
      renderMatchlessMain(main, Map.empty)
    }

    val twice = ml"(!0 (!0 !1))"
    val stable = render(twice)
    val prepare = stable.indexOf("bsts_prepare_call(bsts_c_a_0)")
    assert(prepare > stable.indexOf("bsts_c_a_0 = bsts_c_b_f0;"), stable)
    assert(prepare < stable.indexOf("while ("), stable)
    assertEquals(stable.lastIndexOf("bsts_prepare_call("), prepare, stable)
    assertEquals("call_prepared1".r.findAllIn(stable).length, 2, stable)

    // Passing the callback on still needs the BValue, even in the same call.
    val forwarded = render(ml"(g !0)")
    assert(forwarded.contains("bsts_prepare_call(bsts_c_b_g0)"), forwarded)
    assert(forwarded.contains("call_prepared1(bsts_c_l_call0, bsts_c_a_0)"), forwarded)

    // A write on just one path invalidates dispatch for the entire loop.
    val changes = render(ml"(if !1 $twice (do (set! !0 g) false))")
    assert(!changes.contains("bsts_prepare_call("), changes)
    assert(changes.contains("call_fn1(bsts_c_a_0,"), changes)

    val shadow = render(ml"(let [f g] (f !1))")
    assert(!shadow.contains("bsts_prepare_call("), shadow)
    assert(shadow.contains("call_fn1(bsts_c_b_f1,"), shadow)
  }

  test("a lifted closure has its own loop scope and retains its captures") {
    val closure = ml"(fn [x] {:captures [f]} (slot-0 x))"
    val main = ml"""
      (fn [f]
        (let-mut [!0]
          (do (set! !0 true)
              (while !0 (do (set! !0 ($closure !0)) nil))
              !0)))
    """
    val code = renderMatchlessMain(main, Map.empty)
    assert(code.contains("BSTS_NEW_CLOSURE(1, 1,"), code)
    assert(code.contains("->slots[0] = bsts_c_b_f0;"), code)
    assert(code.contains("BSTS_VALUE_FROM_PTR(bsts_c_l_captures"), code)
    assert(code.contains("call_fn1(bsts_c_slots[0],"), code)
    assert(!code.contains("bsts_prepare_call("), code)
  }

  test("folding a known tag leaves no box, projection or duplicate call in C") {
    // The immediate match used to be the only way to split these enums.
    // Exercise the handoff from cleanup to the backend with a dynamic field.
    val some = ml"""
      (let [opt (enum 1 [0 1] (f x))]
        (if (variant? opt 1 [0 1]) (get-enum opt 1 0 [0 1]) 0))
    """
    val tagged = ml"""
      (let [e (enum 0 [1 1 0] (f x))]
        (case (tag e [1 1 0]) 0 (get-enum e 0 0 [1 1 0]) 1 0 2 1))
    """
    val pair = ml"""
      (let [opt (enum 1 [0 1] [x (f x)])]
        (if (variant? opt 1 [0 1])
          (let [p (get-enum opt 1 0 [0 1])] (get-struct p 1 2))
          0))
    """
    def check(main: matchless.Expr[Unit]): Unit = {
      val fn = extractCFunction(renderMatchlessMain(main, Map.empty), "_l_main(BValue")
      assertEquals("call_fn1\\(".r.findAllIn(fn).length, 1, fn)
      assert(!fn.contains("alloc_"), fn)
      assert(!fn.contains("get_"), fn)
      assert(!fn.contains("if (") && !fn.contains("switch ("), fn)
    }
    val phase = matchless.CleanupPhase.AfterGlobalInlining
    List(some, tagged, pair).foreach { body =>
      val main = ml"(fn [f x] $body)"
      check(matchless.SimplifyKnownConditions.simplifyKnownConditions(main, phase))
      check(matchless.PostLoweringCleanup.postLoweringCleanup(
        main,
        matchless.LocalPassOptions.Default,
        phase
      ))
    }
  }

  test("C keeps a nonescaping Option loop argument in tag and payload locals") {
    val code = renderedC(List("""
package Pending

export run

def run(limit: Int, value: Int) -> Int:
  def go(n: Int, pending: Option[Int]) -> Int:
    loop n:
      if cmp_Int(n, 0) matches LT | EQ:
        match pending:
          case Some(x): x
          case None: 0
      else:
        match pending:
          case None: go(n.sub(1), Some(value))
          case Some(_): go(n.sub(1), None)
  go(limit, None)
"""), "run")
    val fn = extractCFunction(code, "Pending_l_run(")
    assert(fn.contains("while ("), fn)
    assert(!fn.contains("alloc_tagless1("), fn)
    assert(!fn.contains("get_tagless_index("), fn)
  }

  test("C unboxes a fixed countdown and a resetting counter without cloning") {
    val code = renderedC(List("""
package Fixed

export run

def run(stop: Int) -> Int:
  def go(rem: Int, bit: Int) -> Int:
    loop rem:
      if bit.eq_Int(stop): rem
      if cmp_Int(rem, 0) matches LT | EQ: bit
      else:
        next = bit.add(1)
        if next.eq_Int(8):
          go(rem.sub(1), 0)
        else:
          go(rem.sub(1), next)
  go(50, 0)
"""), "run")
    val fn = extractCFunction(code, "Fixed_l_run(")
    assertEquals("while ".r.findAllIn(fn).length, 1, fn)
    assertEquals("int64_t ".r.findAllIn(fn).length, 2, fn)
    assert(fn.contains(" = 50;"), fn)
    assert(fn.contains(" + 1) == 8"), fn)
    assert(fn.contains("bsts_integer_from_int64("), fn)
    assert(!fn.contains("bsts_integer_is_small("), fn)
    assert(!fn.contains("bsts_integer_cmp_zero("), fn)
    assert(!fn.contains("bsts_integer_dec("), fn)
    assert(!fn.contains("bsts_integer_inc("), fn)
  }

  test("a boxed literal in a native loop still uses the shared literal cache") {
    val exit = ml"(do (set! !0 false) (set! !1 !3) nil)"
    val update = ml"""
      (let [big -9223372036854775808]
        (do (set! !3 (f big)) (set! !2 (Bosatsu.Predef/sub !2 1)) nil))
    """
    val main = ml"""
      (fn [f]
        (let-mut [!0 !1 !2 !3]
          (do (set! !2 50)
              (set! !3 0)
              (set! !0 true)
              (while !0 (if (int/<= !2 0) $exit $update))
              !1)))
    """
    val code = renderMatchlessMain(main, Map.empty)
    val fn = extractCFunction(code, "_l_main(BValue")
    assert(fn.contains("int64_t bsts_c_a_2 = 50;"), fn)
    assert(fn.contains("bsts_c_t_lit__read"), fn)
    assert(!fn.contains("bsts_integer_from_int64(INT64_MIN)"), fn)
    assert(fn.contains("bsts_prepare_call("), fn)
    assert(fn.indexOf("bsts_prepare_call(") < fn.indexOf("while ("), fn)
  }

  test("C tests a computed seed once and keeps the original loop on failure") {
    val code = renderedC(List("""
package Guarded

export run

def run(n: Int, initial: Int) -> (Int, Int, Int):
  def go(rem: Int, done: Int, acc: Int) -> (Int, Int, Int):
    loop rem:
      if cmp_Int(rem, 0) matches LT | EQ: (rem, done, acc)
      if done.eq_Int(2): (rem, done, acc)
      else: go(rem.sub(1), done.add(1), acc.add(1))
  go(n.mul(n).add(1), 0, initial)
"""), "run")
    val fn = extractCFunction(code, "Guarded_l_run(")
    val check = fn.indexOf("bsts_integer_is_small(")
    assertEquals("Predef_l_mul".r.findAllIn(fn).length, 1, fn)
    assert(check > fn.indexOf("Predef_l_mul"), fn)
    assertEquals(check, fn.lastIndexOf("bsts_integer_is_small("), fn)
    assert(check < fn.indexOf("while ("), fn)
    assertEquals("while ".r.findAllIn(fn).length, 2, fn)
    assertEquals("int64_t ".r.findAllIn(fn).length, 2, fn)
    val hot = fn.slice(fn.indexOf("while ("), fn.lastIndexOf("while ("))
    assert(hot.contains("bsts_integer_inc("), hot)
    assert(!hot.contains("bsts_integer_dec("), hot)
    assert(hot.contains("bsts_integer_from_int64("), hot)
    val slow = fn.drop(fn.lastIndexOf("while ("))
    assert(slow.contains("bsts_integer_dec("), slow)
    assertEquals("bsts_integer_inc".r.findAllIn(slow).length, 2, slow)
  }

  test("C keeps a pair in a loop and saves both old fields before a swap") {
    val code = renderedC(List("""
package Products
export rotate

struct Pair(first: Int, second: Int)

def rotate(n: Int, a: Int, b: Int) -> Int:
  def go(rem: Int, pair: Pair) -> Int:
    Pair(x, y) = pair
    loop rem:
      if cmp_Int(rem, 0) matches LT | EQ: x
      if x.eq_Int(17): y
      else: go(rem.sub(1), Pair(y, x))
  go(n, Pair(a, b))
"""), "rotate")
    val fn = extractCFunction(code, "Products_l_rotate(")
    assert(!fn.contains("alloc_struct"), fn)
    assert(!fn.contains("get_struct_index"), fn)
    assert(!fn.contains("bsts_c_product"), fn)
    val loop = fn.drop(fn.indexOf("while ("))
    assert(loop.contains(" = bsts_c_b_y0;"), fn)
    assert(loop.contains(" = bsts_c_b_x0;"), fn)
  }

  test("C selects a flat worker for projections but boxes the same function as a value") {
    val code = renderedC(List("""
package Products
export move, use

def move(a: Int, b: Int) -> (Int, Int):
  x = a.mul(a).add(b).mul(3).add(1)
  y = b.mul(b).add(a).mul(4).add(5)
  (x.add(y), y.sub(x))

def use(a: Int, b: Int, call: ((Int, Int) -> (Int, Int), Int, Int) -> Int) -> Int:
  (x, y) = move(a, b)
  x.add(y).add(call(move, b, a))
"""), "use")
    val fn = extractCFunction(code, "Products_l_use(")
    assert(fn.contains("bsts_c_fields_bsts_glob_Products_l_move("), fn)
    assert(fn.contains(".f0;") && fn.contains(".f1;"), fn)
    assert(code.contains("BSTS_STATIC_FN_INIT(2, bsts_glob_Products_l_move)"), code)
    assert(code.contains("return alloc_struct2(bsts_c_result.f0, bsts_c_result.f1);"), code)
  }

  test("a product worker preserves parameter order and lets that shadow parameters") {
    // Construct the final Matchless body so inlining cannot remove the
    // call or rename the shadowing let before the worker is selected.
    val swap = Identifier.Name("swap")
    val fn = ml"(fn [z a] (let [saved z z a] [z saved]))"
    val main = ml"(fn [z a] (let [%0 (Test/swap a z)] (get-struct %0 0 2)))"
    val code = renderMatchlessProgram(
      List(swap -> fn, Identifier.Name("main") -> main),
      Map.empty
    ).linesIterator.map(_.trim).mkString(" ")

    val worker = "bsts_c_fields_bsts_glob_Test_l_swap"
    assert(code.contains(s"$worker(BValue bsts_c_b_z0, BValue bsts_c_b_a0)"), code)
    assert(code.contains("BValue bsts_c_b_saved0 = bsts_c_b_z0;"), code)
    assert(code.contains("BValue bsts_c_b_z1 = bsts_c_b_a0;"), code)
    assert(code.contains("return (struct bsts_c_product2){bsts_c_b_z1, bsts_c_b_saved0};"), code)
    assert(code.contains(s"$worker(bsts_c_b_z0, bsts_c_b_a0)"), code)
    assert(code.contains(s"$worker(bsts_c_b_a0, bsts_c_b_z0)"), code)
  }

  test("C specializes direct Predef Int unit adjustments and bounds chain depth") {
    import matchless.{Expr, Literal}

    val predef = PackageName.PredefName
    val other = PackageName.parts("Other")
    val operand = ml"(f x)"

    val intBinType =
      Type.Fun(NonEmptyList.of(Type.IntType, Type.IntType), Type.IntType)
    val externals = Map[PackageName, List[(Identifier.Bindable, Type)]](
      predef -> List(PredefNames.add -> intBinType, PredefNames.sub -> intBinType),
      other -> List(PredefNames.add -> intBinType)
    )

    def render(body: Expr[Unit]): String = {
      val main = ml"(fn [f g x] $body)"
      extractCFunction(renderMatchlessMain(main, externals), "_l_main(BValue")
    }

    val inc = "bsts_integer_inc("
    val dec = "bsts_integer_dec("
    val genericAdd = "bsts_glob_Bosatsu_l_Predef_l_add("
    val genericSub = "bsts_glob_Bosatsu_l_Predef_l_sub("
    def occurrences(code: String, text: String): Int =
      code.sliding(text.length).count(_ == text)

    // Supply Matchless directly to cover both operand orders before any
    // normalization can commute or combine the literals.
    val specialized = List(
      ml"(Bosatsu.Predef/add 1 $operand)" -> inc,
      ml"(Bosatsu.Predef/add $operand 1)" -> inc,
      ml"(Bosatsu.Predef/add -1 $operand)" -> dec,
      ml"(Bosatsu.Predef/add $operand -1)" -> dec,
      ml"(Bosatsu.Predef/sub $operand 1)" -> dec,
      ml"(Bosatsu.Predef/sub $operand -1)" -> inc
    )
    specialized.foreach { case (body, helper) =>
      val code = render(body)
      assertEquals(occurrences(code, helper), 1, code)
      assertEquals(occurrences(code, "call_fn1("), 1, code)
      assert(!code.contains(genericAdd), code)
      assert(!code.contains(genericSub), code)
    }

    val huge = BigInteger.ONE.shiftLeft(64)
    val ordinary = List(
      ml"(Bosatsu.Predef/add $operand 2)" -> genericAdd,
      ml"(Bosatsu.Predef/add ${Literal(Lit(huge.add(BigInteger.ONE)))} $operand)" -> genericAdd,
      ml"(Bosatsu.Predef/add $operand ${Literal(Lit(huge.subtract(BigInteger.ONE)))})" -> genericAdd,
      ml"(Bosatsu.Predef/sub 1 $operand)" -> genericSub,
      ml"(Other/add 1 $operand)" -> "bsts_glob_Other_l_add(",
      ml"(g 1 $operand)" -> "call_fn2("
    )
    ordinary.foreach { case (body, callee) =>
      val code = render(body)
      assert(code.contains(callee), code)
      assert(!code.contains(inc), code)
      assert(!code.contains(dec), code)
    }

    val rounds = 75
    val chain = (0 until rounds).foldLeft(operand: Expr[Unit]) { (tail, _) =>
      val afterIncrements = ml"(Bosatsu.Predef/add (Bosatsu.Predef/add 1 $tail) 1)"
      ml"(Bosatsu.Predef/add (Bosatsu.Predef/add -1 $afterIncrements) -1)"
    }
    val code = render(chain)
    assertEquals(occurrences(code, inc), rounds * 2, code)
    assertEquals(occurrences(code, dec), rounds * 2, code)
    assertEquals(occurrences(code, "call_fn1("), 1, code)
    assert(occurrences(code, "BValue bsts_c_l_app__tail") > 1, code)
    assert(maxParenDepth(code) <= 40, code)

    val mixed = render(ml"(Bosatsu.Predef/add (g x) $chain)")
    val first = mixed.indexOf("call_fn1(bsts_c_b_g")
    val last = mixed.indexOf("call_fn1(bsts_c_b_f")
    assert(first >= 0 && last > first, mixed)
  }

  test("SwitchVariant lowers to C switch for wide enum matches") {
    TestUtils.checkPackageMap("""
enum Many:
  A
  B
  C
  D
  E
  F
  G
  H
  I

def pick(v):
  match v:
    case A: 0
    case B: 1
    case C: 2
    case D: 3
    case E: 4
    case F: 5
    case G: 6
    case H: 7
    case I: 8

main = pick
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("pick"),
          Code.Ident("run_main")
        )
      }

      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(rendered.contains("switch ("), rendered)
          assert(rendered.contains("case 0:"), rendered)
          assert(rendered.contains("case 7:"), rendered)
          // the match is total, so the last variant is the default: the C
          // compiler then sees that every path through the switch assigns
          assertEquals(rendered.contains("case 8:"), false, rendered)
          assertEquals(
            "default:".r.findAllIn(rendered).length,
            "switch \\(".r.findAllIn(rendered).length,
            rendered
          )
          assert(rendered.contains("break;"), rendered)
          assert(!rendered.contains("get_variant"), rendered)
      }
    }
  }

  test("SwitchVariant on an enum with one variant with fields reads no tag word") {
    TestUtils.checkPackageMap("""
enum Many:
  A(x)
  B
  C
  D
  E

def pick(v):
  match v:
    case A(_): 0
    case B: 1
    case C: 2
    case D: 3
    case E: 4

main = pick
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("pick"),
          Code.Ident("run_main")
        )
      }

      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(rendered.contains("switch ("), rendered)
          // A is the only variant with fields, so it is stored without a
          // tag, and the variant comes from get_variant_tagless
          assert(
            "int bsts_c_l_variant\\d+ = get_variant_tagless\\(bsts_c_b_v\\d+, 0\\);".r
              .findFirstIn(rendered)
              .nonEmpty,
            rendered
          )
      }
    }
  }

  test("an enum with fields in more than one variant keeps its tag word") {
    val rendered = renderedC(
      List("""package Test

enum Shape:
  Circle(r: Int)
  Rect(w: Int, h: Int)
  Empty

def scale(s: Shape, by: Int) -> Shape:
  match s:
    case Circle(r): Circle(r.mul(by))
    case Rect(w, h): Rect(w.mul(by), h.mul(by))
    case Empty: Empty

enum Op:
  Push(n: Int)
  Add
  Mul
  Neg
  Jump(to: Int)

def run(op: Op) -> Int:
  match op:
    case Push(n): n
    case Add: 1
    case Mul: 2
    case Neg: 3
    case Jump(to): to

main = (scale, run)
"""),
      "main"
    )
    // a long call can be laid out over several lines
    val scale = extractCFunction(rendered, "_l_scale(BValue").replaceAll("\\s+", " ")
    // the variant is read from the tag word
    assert(scale.contains("if (get_variant(bsts_c_b_s0) == 0)"), scale)
    assert(scale.contains("else if (get_variant(bsts_c_b_s0) == 1)"), scale)
    // and the fields come after it
    assert("= get_enum_index\\(bsts_c_b_s0, 1\\);".r.findFirstIn(scale).nonEmpty, scale)
    // every variant is built with its tag: with fields it is allocated,
    // without it is an immediate
    assert(scale.contains("return alloc_enum1(0, "), scale)
    assert(scale.contains("return alloc_enum2(1, "), scale)
    assert(scale.contains("return alloc_enum0(2);"), scale)
    assert(!scale.contains("tagless"), scale)

    val run = extractCFunction(rendered, "_l_run(BValue")
    assert(
      "int bsts_c_l_variant\\d+ = get_variant\\(bsts_c_b_op0\\);".r
        .findFirstIn(run)
        .nonEmpty,
      run
    )
    // Jump is the last variant, so it is the default of a total match
    assertEquals("case \\d+:".r.findAllIn(run).toList, List("case 0:", "case 1:", "case 2:", "case 3:"), run)
    assertEquals("default:".r.findAllIn(run).length, 1, run)
    assertEquals("get_enum_index\\(bsts_c_b_op0, 0\\)".r.findAllIn(run).length, 2, run)
  }

  test("a choice between two constants of an enum is a choice between their tags") {
    val rendered = renderedC(
      List("""package Test

enum Tri:
  Zero
  One
  Many(n: Int)

def pick(b: Bool) -> Tri:
  if b: Zero
  else: One

enum Dir:
  Up
  Down

def flip(b: Bool) -> Dir:
  if b: Down
  else: Up

main = (pick, flip)
"""),
      "main"
    )
    // Tri has a variant with fields, so its constants are alloc_enum0(tag)
    val pick = extractCFunction(rendered, "_l_pick(BValue")
    assert(pick.contains("return alloc_enum0(bsts_c_b_b0 != 1);"), pick)
    // Dir has none, so a constant is its tag
    val flip = extractCFunction(rendered, "_l_flip(BValue")
    assert(flip.contains("return (BValue)(bsts_c_b_b0 == 1);"), flip)
  }

  test("SwitchVariant with a wildcard branch lowers to a C switch with that default") {
    val rendered = renderedC(
      List("""package Test

enum Wide:
  A
  B
  C
  D
  E
  F
  G

def classify(w: Wide) -> Int:
  match w:
    case A: 1
    case B: 2
    case C: 3
    case D: 4
    case _: 0

main = classify
"""),
      "classify"
    )
    val classify = extractCFunction(rendered, "_l_classify(BValue").replaceAll("\\s+", " ")
    assertEquals(
      "case \\d+:".r.findAllIn(classify).toList,
      List("case 0:", "case 1:", "case 2:", "case 3:"),
      classify
    )
    assert(
      "case 3: \\{ (bsts_c_l_switch__res\\d+) = bsts_integer_from_int\\(4\\); break; \\} default: \\{ \\1 = bsts_integer_from_int\\(0\\); break; \\} \\}".r
        .findFirstIn(classify)
        .nonEmpty,
      classify
    )
  }

  test("the last branch of a total match runs its bindings without its tests") {
    val rendered = renderedC(
      List("""package Test

def last_char(s: String) -> Option[Char]:
  match s:
    case "": None
    case "${_}$.{l}": Some(l)

def chars(s: String) -> List[(Char, String)]:
  def loop(remaining: String, rev_chars: List[(Char, String)]) -> List[(Char, String)]:
    loop remaining:
      case "":
        rev_chars.reverse_List()
      case "$.{c}${tail}":
        loop(tail, [(c, tail), *rev_chars])

  loop(s, [])

main = (last_char, chars)
"""),
      "main"
    )
    // The search for the last character sets a flag when it matches. The
    // match is total, so the flag is not tested after the search loop, and
    // the C compiler sees that the binding is always assigned.
    val lastChar = extractCFunction(rendered, "_l_last__char(BValue")
    assert(lastChar.contains("while ("), lastChar)
    val afterLoop = lastChar.substring(lastChar.lastIndexOf("== 1;"))
    assert(!afterLoop.contains("if ("), lastChar)
    assert(
      "BValue bsts_c_b_l0 = bsts_c_a_\\d+;\\s+return alloc_tagless1\\(bsts_c_b_l0\\);".r
        .findFirstIn(afterLoop)
        .nonEmpty,
      lastChar
    )

    // Saving the suffix requires a real String.
    val chars = extractCFunction(rendered, "_l_chars(BValue")
    assert(chars.contains("bsts_cursor_next("), chars)
    assert(chars.contains("bsts_string_substring_tail("), chars)
    assert(!chars.contains("= bsts_cursor_next("), chars)
    assert(!chars.contains("bsts_is_tagless_boxed"), chars)
  }

  test("string folds use a cursor and only unbox bounded counts") {
    val code = renderedC(
      List("""package Test

def offset(s: String, seed: Int) -> Int:
  def loop(n: Int, rest: String) -> Int:
    loop rest:
      case "": n
      case "$.{_}${t}": loop(n.add(1), t)

  loop(seed, s)

def dots(s: String) -> Int:
  def loop(rest: String, n: Int) -> Int:
    loop rest:
      case "": n
      case "$.{c}${t}": loop(t, n.add(1) if c matches .'.' else n)

  loop(s, 0)

def collect(s: String) -> List[Char]:
  def loop(rest: String, acc: List[Char]) -> List[Char]:
    loop rest:
      case "": acc.reverse_List()
      case "$.{c}${t}": loop(t, [c, *acc])

  loop(s, [])

def observed(s: String) -> Int:
  def loop(rest: String, n: Int) -> Int:
    loop rest:
      case "": n
      case "$.{_}${t}": loop(t, n.add(1) if n matches 0 else n)

  loop(s, 0)

def suffixes(s: String) -> List[String]:
  def loop(rest: String, acc: List[String]) -> List[String]:
    loop rest:
      case "": acc
      case "$.{_}${t}": loop(t, [t, *acc])

  loop(s, [])

def stride(s: String) -> Int:
  def loop(rest: String, n: Int) -> Int:
    loop rest:
      case "": n
      case "$.{_}${t}": loop(t, n.add(2))

  loop(s, 0)

def prefix(s: String) -> Int:
  def loop(rest: String, n: Int) -> Int:
    loop rest:
      case "": n
      case "$.{c}${t}":
        if c matches .'.': n
        else: loop(t, n.add(1))

  loop(s, 0)

main = (offset, dots, collect, observed, suffixes, stride, prefix)
"""),
      "main"
    )

    def cursor(name: String): String = {
      val fn = extractCFunction(code, s"_l_$name(BValue")
      assertEquals("bsts_string_view_ref".r.findAllIn(fn).length, 1, fn)
      assert(fn.contains("GC_reachable_here("), fn)
      assert(!fn.contains("tail__or__empty__String("), fn)
      assert(!fn.contains("uncons__String("), fn)
      fn
    }

    val offset = cursor("offset")
    assert(!offset.contains("bsts_string_char_at("), offset)
    assert(offset.contains("uint8_t "), offset)
    assert(offset.contains(" < 128"), offset)
    assert(!offset.contains("_l_add("), offset)
    assert(offset.indexOf("bsts_integer_from_uint64(") > offset.lastIndexOf("while ("), offset)
    assert(offset.indexOf("bsts_integer_add(") > offset.lastIndexOf("while ("), offset)

    val dots = cursor("dots")
    assert(dots.contains("bsts_char_from_code_point((unsigned char)"), dots)
    assert(dots.contains("bsts_string_char_at("), dots)
    assert(dots.contains("bsts_integer_from_uint64("), dots)
    assert(!dots.contains("_l_add("), dots)
    assert(!dots.contains("bsts_integer_add("), dots)

    val collect = cursor("collect")
    assert(collect.contains("bsts_char_from_code_point((unsigned char)"), collect)
    assert(collect.contains("bsts_string_char_at("), collect)
    assert(!collect.contains("bsts_integer_from_uint64("), collect)

    val observed = cursor("observed")
    assert(observed.contains("bsts_integer_inc("), observed)
    assert(!observed.contains("bsts_integer_from_uint64("), observed)

    val stride = cursor("stride")
    assert(stride.contains("_l_add("), stride)
    assert(!stride.contains("bsts_integer_from_uint64("), stride)

    val prefix = extractCFunction(code, "_l_prefix(BValue")
    assert(prefix.contains("bsts_cursor_next("), prefix)
    assert(prefix.contains("bsts_string_substring_tail("), prefix)
    assert(!prefix.contains("bsts_string_view_ref("), prefix)

    val suffixes = extractCFunction(code, "_l_suffixes(BValue")
    assert(suffixes.contains("bsts_cursor_next("), suffixes)
    assert(suffixes.contains("bsts_string_substring_tail("), suffixes)
    assert(!suffixes.contains("bsts_string_view_ref("), suffixes)
  }

  test("an integer literal beyond int64 is built once and shared") {
    val rendered = renderedC(
      List("""package Test

def plus(x: Int) -> Int:
  x.add(123456789012345678901234567890)

def times(x: Int) -> Int:
  x.mul(123456789012345678901234567890)

def minus(x: Int) -> Int:
  x.add(-123456789012345678901234567890)

main = (plus, times, minus)
"""),
      "main"
    )
    // one builder for each of the two literals, the second one negative
    val builders =
      "bsts_integer_from_words_copy\\((\\d), 4, bsts_c_l_int\\d+\\);".r
        .findAllMatchIn(rendered)
        .map(_.group(1))
        .toList
    assertEquals(builders, List("1", "0"), rendered)
    // the words are data of the program: an array a function fills in on
    // its stack costs the copy and a stack protector check
    assertEquals(
      "static const uint32_t bsts_c_l_int\\d+\\[4\\] = \\{ 1312754386, 3279151342, 2397638646, 1 \\};".r
        .findAllIn(rendered)
        .length,
      2,
      rendered
    )
    assertEquals("uint32_t bsts_c_l_int".r.findAllIn(rendered).length, 2, rendered)
    // built on first use and kept, as a top level value is
    val reads =
      "return bsts_read_or_build\\(&bsts_c_t_lit\\d+, bsts_c_t_lit__cons\\d+\\);".r
    assertEquals(reads.findAllIn(rendered).length, 2, rendered)
    val readFn = "bsts_c_t_lit__read\\d+\\(\\)".r
    val plus = readFn.findFirstIn(extractCFunction(rendered, "_l_plus(BValue"))
    val times = readFn.findFirstIn(extractCFunction(rendered, "_l_times(BValue"))
    val minus = readFn.findFirstIn(extractCFunction(rendered, "_l_minus(BValue"))
    assert(plus.nonEmpty, rendered)
    assertEquals(times, plus, rendered)
    assert(minus.nonEmpty && (minus != plus), rendered)
  }

  test("an integer literal is cached exactly when the runtime would allocate it") {
    // The runtime holds a signed 63 bit Int in the BValue itself. Any other
    // is allocated, also one that an int64_t holds.
    val rendered = renderedC(
      List("""package Test

def int32_max(x: Int) -> Int: x.add(2147483647)
def past_int32(x: Int) -> Int: x.add(2147483648)
def below_int32(x: Int) -> Int: x.add(-2147483649)
def immediate_max(x: Int) -> Int: x.add(4611686018427387903)
def immediate_min(x: Int) -> Int: x.add(-4611686018427387904)
def past_immediate(x: Int) -> Int: x.add(4611686018427387904)
def below_immediate(x: Int) -> Int: x.add(-4611686018427387905)
def int64_max(x: Int) -> Int: x.add(9223372036854775807)
def int64_min(x: Int) -> Int: x.add(-9223372036854775808)

main = (
  int32_max, past_int32, below_int32, immediate_max, immediate_min,
  past_immediate, below_immediate, int64_max, int64_min,
)
"""),
      "main"
    )
    def body(name: String): String =
      extractCFunction(rendered, s"_l_$name(BValue")

    assert(body("int32__max").contains("bsts_integer_from_int(2147483647)"), rendered)
    List(
      "past__int32" -> "2147483648",
      "below__int32" -> "-2147483649",
      "immediate__max" -> "4611686018427387903",
      "immediate__min" -> "-4611686018427387904"
    ).foreach { case (name, value) =>
      val fn = body(name)
      assert(fn.contains(s"bsts_integer_from_int64($value)"), fn)
      assert(!fn.contains("bsts_c_t_lit__read"), fn)
    }

    val readFn = "bsts_c_t_lit__read\\d+\\(\\)".r
    val cached =
      List("past__immediate", "below__immediate", "int64__max", "int64__min")
        .map { name =>
          val fn = body(name)
          assert(!fn.contains("bsts_integer_from_int"), fn)
          readFn.findFirstIn(fn).getOrElse(fail(s"$name builds its literal on each call: $fn"))
        }
    assertEquals(cached.distinct.length, 4, rendered)

    // each is built from its sign and the words of its magnitude: 2^62,
    // 2^62 + 1, 2^63 - 1 and 2^63
    val builders =
      "static const uint32_t (bsts_c_l_int\\d+)\\[2\\] = \\{ (\\d+), (\\d+) \\};\\s+return bsts_integer_from_words_copy\\((\\d), 2, \\1\\);".r
        .findAllMatchIn(rendered)
        .map(m => (m.group(4).nn, m.group(2).nn, m.group(3).nn))
        .toList
    assertEquals(builders.length, 4, rendered)
    assertEquals(
      builders.toSet,
      Set(
        ("1", "0", "1073741824"),
        ("0", "1", "1073741824"),
        ("1", "4294967295", "2147483647"),
        ("0", "0", "2147483648")
      ),
      rendered
    )
    assert(!rendered.contains("INT64_MIN"), rendered)
  }

  test("a fallback helper called with a constant default allocates no closure") {
    val rendered = renderedC(
      List(
        """package Helper

export get_or, get_or_else

external def get_or_else(xs: List[Int], idx: Int, on_miss: Int -> Int) -> Int

def get_or(xs: List[Int], idx: Int, default: Int) -> Int:
  get_or_else(xs, idx, _ -> default)
""",
        """package Test

from Helper import get_or

def constant(xs, idx): get_or(xs, idx, 0)
# The parameters are in another order so that this is not an alias of get_or.
def passed(default, xs, idx): get_or(xs, idx, default)
main = (constant, passed)
"""
      ),
      "main"
    )
    // get_or builds its closure on every call: the default is a parameter.
    val getOr = extractCFunction(rendered, "bsts_glob_Helper_l_get__or(")
    assert(getOr.contains("BSTS_NEW_CLOSURE(1, 1,"), getOr)
    // Inlined with a literal default, the closure captures nothing, so the
    // caller passes a static function and allocates nothing.
    val constant = extractCFunction(rendered, "bsts_glob_Test_l_constant(")
    assert(!constant.contains("BSTS_NEW_CLOSURE"), constant)
    assert(!constant.contains("bsts_glob_Helper_l_get__or("), constant)
    assert(
      """bsts_glob_Helper_l_get__or__else\(bsts_c_b_xs0,\s*bsts_c_b_idx0,\s*BSTS_VALUE_FROM_PTR\(&bsts_c_fn_\d+\)\)""".r
        .findFirstIn(constant)
        .nonEmpty,
      constant
    )
    // A default that is a local still goes through get_or.
    val passed = extractCFunction(rendered, "bsts_glob_Test_l_passed(")
    assert(passed.contains("bsts_glob_Helper_l_get__or("), passed)
  }

  test("map and update called with a function that captures nothing allocate no closure") {
    val rendered = renderedC(
      List(
        // The definitions of map and update in Bosatsu/Prog.
        """package Helper

export Prog, Var, pure, flat_map, modify, map, update

external type Prog[a: +*]
external type Var[a]
external def pure[a](a: a) -> Prog[a]
external def flat_map[a, b](prog: Prog[a], fn: a -> Prog[b]) -> Prog[b]
external def modify[a, b](v: Var[a], fn: a -> (a, b)) -> Prog[b]

def map[a, b](prog: Prog[a], fn: a -> b) -> Prog[b]:
  prog.flat_map(res -> pure(fn(res)))

def update[a](v: Var[a], fn: a -> a) -> Prog[Unit]:
  modify(v, value -> (fn(value), ()))
""",
        """package Test

from Helper import Prog, Var, map, update

def mapped(prog: Prog[Int]) -> Prog[Int]: prog.map(x -> x.add(1))
def updated(v: Var[Int]) -> Prog[Unit]: v.update(x -> x.add(1))
def captured(n: Int, prog: Prog[Int]) -> Prog[Int]: prog.map(x -> x.add(n))
def passed(fn: Int -> Int, prog: Prog[Int]) -> Prog[Int]: prog.map(fn)
main = (mapped, updated, captured, passed)
"""
      ),
      "main"
    )
    // Each helper builds its closure on every call: fn is a parameter.
    List("map", "update").foreach { helper =>
      val fn = extractCFunction(rendered, s"bsts_glob_Helper_l_$helper(")
      assert(fn.contains("BSTS_NEW_CLOSURE(1, 1,"), fn)
    }

    // Inlined with a function that captures nothing, the closure captures
    // nothing either, so the caller passes a static function.
    def staticCallback(caller: String, helper: String, primitive: String, arg: String): String = {
      val fn = extractCFunction(rendered, s"bsts_glob_Test_l_$caller(")
      assert(!fn.contains("BSTS_NEW_CLOSURE"), fn)
      assert(!fn.contains(s"bsts_glob_Helper_l_$helper("), fn)
      val call =
        s"""bsts_glob_Helper_l_$primitive\\($arg,\\s*BSTS_VALUE_FROM_PTR\\(&(bsts_c_fn_\\d+)\\)\\)""".r
      val static = call.findFirstMatchIn(fn).getOrElse(fail(fn)).group(1).nn
      val lifted =
        s"""$static = BSTS_STATIC_FN_INIT\\(1,\\s*(bsts_c_t_lambda\\d+)\\)""".r
          .findFirstMatchIn(rendered)
          .getOrElse(fail(rendered))
          .group(1)
          .nn
      extractCFunction(rendered, s"$lifted(")
    }

    // That function calls no closure: the caller's function is inlined in it.
    val mapped = staticCallback("mapped", "map", "flat__map", "bsts_c_b_prog0")
    assert(mapped.contains("bsts_glob_Helper_l_pure("), mapped)
    assert(!mapped.contains("call_fn"), mapped)
    assert(!mapped.contains("bsts_c_slots"), mapped)
    val updated = staticCallback("updated", "update", "modify", "bsts_c_b_v0")
    assert(!updated.contains("call_fn"), updated)
    assert(!updated.contains("bsts_c_slots"), updated)

    // A function that captures a local needs a closure, but one is
    // enough: the closure that map would build holds n, and runs the
    // function of the caller in place of calling it.
    val captured = extractCFunction(rendered, "bsts_glob_Test_l_captured(")
    assert(!captured.contains("bsts_glob_Helper_l_map("), captured)
    assertEquals("BSTS_NEW_CLOSURE".r.findAllIn(captured).length, 1, captured)
    val closure =
      """BSTS_NEW_CLOSURE\(1, 1, (bsts_c_t_closure\d+)\)""".r
        .findFirstMatchIn(captured)
        .getOrElse(fail(captured))
        .group(1)
        .nn
    assert(captured.contains("->slots[0] = bsts_c_b_n0;"), captured)
    assert(
      """bsts_glob_Helper_l_flat__map\(bsts_c_b_prog0,""".r.findFirstIn(captured).nonEmpty,
      captured
    )
    val closureBody = extractCFunction(rendered, s"$closure(")
    assert(closureBody.contains("bsts_glob_Helper_l_pure("), closureBody)
    assert(!closureBody.contains("call_fn"), closureBody)

    // A function that is a parameter is a value, and is still passed to map.
    val passed = extractCFunction(rendered, "bsts_glob_Test_l_passed(")
    assert(passed.contains("bsts_glob_Helper_l_map("), passed)
    assert(!passed.contains("BSTS_NEW_CLOSURE"), passed)
  }

  test("an Int64 conversion of a literal exposed by inlining a helper is folded") {
    val rendered = renderedC(
      List(
        float64Pack,
        int64Pack,
        """package Helper

from Bosatsu/Num/Int64 import Int64, int_low_bits_to_Int64, int_to_Int64

export conv, i64
exposes Bosatsu/Num/Int64

def conv(i: Int) -> Option[Int64]:
  int_to_Int64(i)

def i64(i: Int) -> Int64:
  int_low_bits_to_Int64(i)
""",
        """package Test

from Bosatsu/Num/Int64 import add_Int64
from Helper import conv, i64

small = conv(5)
large = conv(9223372036854775808)
seven = i64(7)
def add_seven(x): add_Int64(x, i64(7))
main = (small, large, seven, add_seven)
"""
      ),
      "main"
    )
    // The literal reaches int_to_Int64 only when conv is inlined, which is
    // after the lowering that folds such a call in its own package. The
    // Matchless cleanup folds it then, to the same Some and None that
    // lowering builds: alloc_tagless1 is what bsts_option_some expands to,
    // and alloc_enum0(0) is bsts_option_none.
    val small = extractCFunction(rendered, "bsts_init_Test_l_small(void)")
    assert(
      small.contains("return alloc_tagless1(bsts_int64_from_int64(5));"),
      small
    )
    // 2^63 is not an Int64
    val large = extractCFunction(rendered, "bsts_init_Test_l_large(void)")
    assert(large.contains("return alloc_enum0(0);"), large)
    // A program's own i64 helper folds to the same constant as 7i64.
    val seven = extractCFunction(rendered, "bsts_init_Test_l_seven(void)")
    assert(seven.contains("return bsts_int64_from_int64(7);"), seven)
    val addSeven =
      extractCFunction(rendered, "bsts_glob_Test_l_add__seven(BValue bsts_c_b_x0)")
    assert(addSeven.contains("bsts_int64_from_int64(7)"), addSeven)
    assert(!addSeven.contains("bsts_integer_from_int"), addSeven)
    // Float64 defines int_bits_to_Float64 with this conversion, of its
    // argument. No other call is left.
    val withoutIntBits = rendered.replace(
      extractCFunction(rendered, "_l_int__bits__to__Float64(BValue"),
      ""
    )
    assert(!withoutIntBits.contains("int__low__bits__to__Int64("), rendered)
    assert(!rendered.contains("int__to__Int64("), rendered)
  }

  test("a variant with one field is a cell of its own, whatever the field is") {
    // An enum with one variant that has fields tells it from the others by
    // its being a pointer. A Bool, an Int64 or an inner None is a word that
    // could be read as one of those others (True and the Int64 1 are the
    // word of None), so the variant is allocated even when it has a single
    // field. A struct with a single field is the field: nothing else has
    // its type.
    val rendered = renderedC(
      List(
        float64Pack,
        int64Pack,
        """package Test

from Bosatsu/Num/Int64 import Int64

enum Middle: Before, Holds(x: Int64), After
struct Wrap(x: Int64)

def some_bool(b: Bool) -> Option[Bool]: Some(b)
def some_i64(x: Int64) -> Option[Int64]: Some(x)
def some_none(o: Option[Int64]) -> Option[Option[Int64]]: Some(o)
def holds(x: Int64) -> Middle: Holds(x)
def wrap(x: Int64) -> Wrap: Wrap(x)
def middle_number(m: Middle) -> Int:
  match m:
    case Before: 0
    case Holds(_): 1
    case After: 2

main = (some_bool, some_i64, some_none, holds, wrap, middle_number, None, Before, After)
"""
      ),
      "main"
    )
    // main holds each function as a value, in order. The bodies are small
    // enough to be shared, so find each by the name main gives it.
    val main = extractCFunction(rendered, "bsts_init_Test_l_main(void)")
    val fns = staticFunctionRefs(main).map(staticUnaryFunctions(rendered))
    assertEquals(fns.length, 6, main)
    val bodies = fns.map(name => extractCFunction(rendered, s"$name(BValue"))
    // some_bool, some_i64, some_none and holds
    bodies.take(4).foreach { body =>
      assert(
        "return alloc_tagless1\\(bsts_c_b_\\w+\\);".r.findFirstIn(body).nonEmpty,
        body
      )
    }
    // wrap returns its argument
    val wrap = bodies(4)
    assert(!wrap.contains("alloc_"), wrap)
    assert(
      "\\(BValue (bsts_c_b_\\w+)\\) \\{\\s+return \\1;".r.findFirstIn(wrap).nonEmpty,
      wrap
    )

    // The variants without fields are immediates, also the one that comes
    // after the variant with a field, and telling the variant with a field
    // from them asks only whether the value is a pointer.
    val number = bodies(5)
    assert(number.contains("== alloc_enum0(0)"), number)
    assert(number.contains("bsts_is_tagless_boxed("), number)
    assert(!number.contains("get_variant("), number)
    assert(!number.contains("get_enum_index("), number)
    // None, Before and After
    assert(
      "alloc_enum0\\(0\\),\\s+alloc_enum0\\(0\\),\\s+alloc_enum0\\(2\\)\\);".r
        .findFirstIn(main)
        .nonEmpty,
      main
    )
  }

  test("Int64 operators compile to direct calls of the runtime's inline functions") {
    val rendered = renderedC(
      List(
        float64Pack,
        int64Pack,
        """package Test

from Bosatsu/Num/Int64 import (
  Int64,
  mod_Int64,
  popcount_Int64,
  shift_right_unsigned_Int64,
  operator +,
  operator -,
  operator *,
  operator /,
  operator &,
  operator |,
  operator ^,
  operator <<,
  operator >>,
)

def arith(a: Int64, b: Int64) -> Int64:
  q = ((a + b) * (a - b)) / b
  r = mod_Int64(q, b)
  bits = ((q & r) | (a ^ b)) << 3i64
  popcount_Int64(shift_right_unsigned_Int64(bits >> 1i64, b))

main = (arith, 0)
"""
      ),
      "main"
    )
    val arith = extractCFunction(
      rendered,
      "bsts_glob_Test_l_arith(BValue bsts_c_b_a0, BValue bsts_c_b_b0)"
    )
    val int64Prefix = "bsts_glob_Bosatsu_l_Num_l_Int64_l_"
    val expected = List(
      "add",
      "sub",
      "mul",
      "div",
      "mod",
      "and",
      "shift__left",
      "shift__right",
      "shift__right__unsigned",
      "popcount"
    ).map(op => s"$int64Prefix${op}__Int64")
    // Each operator wrapper is inlined to the external it names, and the
    // external is called by name with its arguments. The header defines
    // that name inline, so the C compiler sees the operation itself.
    val called = "bsts_glob_[A-Za-z0-9_]+(?=\\()".r
      .findAllIn(arith)
      .toSet - "bsts_glob_Test_l_arith"
    // `|` and `^` are Bosatsu definitions over add, sub and and. Each uses
    // its arguments more than once, so the call of the wrapper stays. The
    // wrapper is a static function of the same file that calls only those
    // externals, so the C compiler still sees the operations.
    val (wrappers, externals) =
      called.partition(_.startsWith(s"${int64Prefix}operator_"))
    assertEquals(externals, expected.toSet, arith)
    assertEquals(wrappers.size, 2, arith)
    wrappers.foreach { wrapper =>
      assert(rendered.contains(s"static BValue $wrapper(BValue "), wrapper)
      // a call passes a value, so only the definition has `(BValue `
      val body = extractCFunction(rendered, s"$wrapper(BValue ")
      val inWrapper = "bsts_glob_[A-Za-z0-9_]+(?=\\()".r.findAllIn(body).toSet - wrapper
      assertEquals(
        inWrapper,
        Set("add", "sub", "and").map(op => s"$int64Prefix${op}__Int64"),
        body
      )
    }
    // Nothing is called through a function value.
    assert(!arith.contains("call_fn"), arith)
    // A literal shift count is a constant, not a conversion at run time.
    assert(arith.contains("bsts_int64_from_int64(3)"), arith)
    assert(!arith.contains("bsts_integer_from_int"), arith)
  }

  test("the C header defines every Int64 external inline but the checked conversions") {
    // An Int64 operation is promised to compile to fixed machine code.
    // Generated C calls each external by name, so that holds when the
    // header it includes defines the function inline.
    val header =
      Predef.loadFileInCompile("c_runtime/bosatsu_ext_Bosatsu_l_Num_l_Int64.h")
    // `external def name(` and `external name:`, but not `external type`.
    // Matched a line at a time: Scala.js has no multiline flag.
    val externalDecl = "external (?:def )?([a-z][A-Za-z0-9_]*)[(:].*".r
    val externals = int64Pack.linesIterator.collect {
      case externalDecl(name) => name.nn
    }.toList
    // These two branch on the size of an Int or the range of a Float64
    // and call into the runtime.
    val outOfLine = Set("int_to_Int64", "float64_to_Int64")
    assert(outOfLine.subsetOf(externals.toSet), externals)
    assert(externals.contains("add_Int64"), externals)
    assert(externals.contains("min_value_Int64"), externals)
    externals.foreach { name =>
      val symbol =
        s"BValue bsts_glob_Bosatsu_l_Num_l_Int64_l_${name.replace("_", "__")}("
      assert(header.contains(symbol), name)
      assertEquals(
        header.contains(s"static inline $symbol"),
        !outOfLine(name),
        name
      )
    }
  }

  test(
    "global helper inlining with lambda argument avoids boxed lambda call at call site"
  ) {
    val src =
      """package Euler/P6
        |
        |operator + = add
        |operator - = sub
        |operator * = mul
        |
        |def int_loop(i: Int, state: a, fn: (Int, a) -> (Int, a)) -> a:
        |  loop i:
        |    case _ if cmp_Int(i, 0) matches GT:
        |      (next_i, next_state) = fn(i, state)
        |      if cmp_Int(next_i, 0) matches GT:
        |        if cmp_Int(next_i, i) matches LT:
        |          int_loop(next_i, next_state, fn)
        |        else:
        |          next_state
        |      else:
        |        next_state
        |    case _:
        |      state
        |
        |def sum(fn, n):
        |  int_loop(n, 0, (i, r) ->
        |    i = i - 1
        |    (i, r + fn(i)))
        |
        |diff = n -> sum((x ->
        |  x1 = x + 1
        |  x2 = x1 * x1
        |  x * x2), n)
        |""".stripMargin
    val pm = typeCheckPackage(src)
    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        PackageName.parts("Euler", "P6"),
        Identifier.Name("diff"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(80)
        assert(
          rendered.contains(
            "BValue bsts_glob_Euler_l_P6_l_diff(BValue bsts_c_b_n0)"
          )
        )
        assert(
          rendered.contains(
            "bsts_glob_Euler_l_P6_l_int__loop(bsts_c_b_n0,"
          )
        )
        val staticLambda = """BSTS_STATIC_FN_INIT\(2,\s*bsts_c_t_lambda\d+\)""".r
        assert(staticLambda.findFirstIn(rendered).nonEmpty)
        assert(
          !rendered.contains("call_fn2(bsts_glob_Euler_l_P6_l_int__loop")
        )
    }
  }

  test("C list spills bound expression depth and preserve operand evaluation order") {
    val size = 300
    val firstTrace = 12345
    val lastTrace = 67890
    val first = s"""trace("list", $firstTrace)"""
    val last = s"""trace("list", $lastTrace)"""
    val items = List.tabulate(size) {
      case 0                          => first
      case index if index == size - 1 => last
      case index if index == size / 2 => "*middle"
      case index                      => s"offset.add($index)"
    }.mkString(", ")
    def renderBuild(body: String): String = {
      val pm = typeCheckPackage(
        s"""package Test
           |
           |def build(offset: Int, middle: List[Int]) -> List[Int]:
           |  $body
           |
           |main = build
           |""".stripMargin
      )
      val rendered = Par.withEC {
        ClangGen(pm).renderMain(
          PackageName.parts("Test"),
          Identifier.Name("main"),
          Code.Ident("run_main")
        )
      }.fold(err => fail(err.toString), _.render(120))
      extractCFunction(rendered, "_l_build(BValue")
    }

    def assertTraceOrder(build: String): Unit = {
      val firstCall = build.indexOf(s"bsts_integer_from_int($firstTrace)")
      val lastCall = build.indexOf(s"bsts_integer_from_int($lastTrace)")
      assert(firstCall >= 0 && lastCall > firstCall, "expected traces in list order")
    }

    val build = renderBuild(s"[$items]")
    val spills = build.linesIterator.count { line =>
      line.trim.startsWith("BValue bsts_c_l_app__tail")
    }
    assert(spills > 1, s"expected multiple application tail temporaries, got $spills")
    assertTraceOrder(build)

    val maxDepth = maxParenDepth(build)
    assert(maxDepth <= 40, s"generated C nested parentheses $maxDepth levels deep")

    val nestedItems =
      (List.fill(34)("offset") ::: "*middle" :: last :: Nil).mkString(", ")
    assertTraceOrder(renderBuild(s"[$first, *reverse_List([$nestedItems])]"))
  }

  private def maxParenDepth(code: String): Int =
    code.foldLeft((0, 0)) {
      case ((depth, maxDepth), '(') => (depth + 1, math.max(maxDepth, depth + 1))
      case ((depth, maxDepth), ')') => (depth - 1, maxDepth)
      case (acc, _)                 => acc
    }._2

  test("check foldl_List and reverse_concat_List") {
    assertPredefFns("foldl_List", "reverse_concat_List")(
      """#include "bosatsu_runtime.h"
#include <stdlib.h>
#include "gc.h"

_Static_assert(BSTS_RUNTIME_ABI == 3, "Incompatible Bosatsu C runtime ABI");

static BValue bsts_glob_Bosatsu_l_Predef_l_foldl__List(BValue bsts_c_b_lst0,
    BValue bsts_c_b_item0,
    BValue bsts_c_b_fn0) {
    BValue bsts_c_a_0;
    BValue bsts_c_a_1;
    BValue bsts_c_a_2;
    BValue bsts_c_a_3;
    bsts_c_a_2 = bsts_c_b_lst0;
    bsts_c_a_3 = bsts_c_b_item0;
    bsts_c_a_0 = (BValue)(1);
    const BSTS_Call bsts_c_l_call0 = bsts_prepare_call(bsts_c_b_fn0);
    _Bool bsts_c_l_cond0;
    bsts_c_l_cond0 = bsts_c_a_0 == 1;
    while (bsts_c_l_cond0) {
        if (bsts_c_a_2 == alloc_enum0(0)) {
            bsts_c_a_0 = (BValue)(0);
            bsts_c_a_1 = bsts_c_a_3;
        }
        else {
            BValue bsts_c_a_4 = get_tagless_index(bsts_c_a_2, 0);
            BValue bsts_c_a_5 = get_tagless_index(bsts_c_a_2, 1);
            BValue bsts_c_b_head0 = bsts_c_a_4;
            BValue bsts_c_b_tail0 = bsts_c_a_5;
            BValue bsts_c_a_6 = bsts_c_b_tail0;
            BValue bsts_c_a_7 = call_prepared2(bsts_c_l_call0,
                bsts_c_a_3,
                bsts_c_b_head0);
            bsts_c_a_2 = bsts_c_a_6;
            bsts_c_a_3 = bsts_c_a_7;
        }
        bsts_c_l_cond0 = bsts_c_a_0 == 1;
    }
    return bsts_c_a_1;
}

static BValue bsts_glob_Bosatsu_l_Predef_l_reverse__concat__List(BValue bsts_c_b_front0,
    BValue bsts_c_b_back0) {
    BValue bsts_c_a_8;
    BValue bsts_c_a_9;
    BValue bsts_c_a_10;
    BValue bsts_c_a_11;
    bsts_c_a_10 = bsts_c_b_front0;
    bsts_c_a_11 = bsts_c_b_back0;
    bsts_c_a_8 = (BValue)(1);
    _Bool bsts_c_l_cond1;
    bsts_c_l_cond1 = bsts_c_a_8 == 1;
    while (bsts_c_l_cond1) {
        if (bsts_c_a_10 == alloc_enum0(0)) {
            bsts_c_a_8 = (BValue)(0);
            bsts_c_a_9 = bsts_c_a_11;
        }
        else {
            BValue bsts_c_a_12 = get_tagless_index(bsts_c_a_10, 0);
            BValue bsts_c_a_13 = get_tagless_index(bsts_c_a_10, 1);
            BValue bsts_c_b_head0 = bsts_c_a_12;
            BValue bsts_c_b_tail0 = bsts_c_a_13;
            BValue bsts_c_a_14 = bsts_c_b_tail0;
            BValue bsts_c_a_15 = alloc_tagless2(bsts_c_b_head0, bsts_c_a_11);
            bsts_c_a_10 = bsts_c_a_14;
            bsts_c_a_11 = bsts_c_a_15;
        }
        bsts_c_l_cond1 = bsts_c_a_8 == 1;
    }
    return bsts_c_a_9;
}

static const BSTS_Closure bsts_c_fn_0 = BSTS_STATIC_FN_INIT(2,
    bsts_glob_Bosatsu_l_Predef_l_reverse__concat__List);

int run_main(BValue main_value, int argc, char** argv);

int main(int argc, char** argv) {
    BSTS_GC_INIT();
    init_statics();
    atexit(free_statics);
    BValue main_value = BSTS_VALUE_FROM_PTR(&bsts_c_fn_0);
    return run_main(main_value, argc, argv);
}"""
    )
  }

  test("float literals use packed bits") {
    TestUtils.checkPackageMap("""
main = 1.5
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("main"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(rendered.contains("bsts_float64_from_bits"))
      }
    }
  }

  test("int literals in int64 range use bsts_integer_from_int64") {
    TestUtils.checkPackageMap("""
main = 4294967296
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("main"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(rendered.contains("bsts_integer_from_int64(4294967296)"))
          assert(!rendered.contains("bsts_integer_from_words_copy"))
      }
    }
  }

  test("wide integer literal matches use ordered bsts_integer_cmp checks") {
    TestUtils.checkPackageMap("""
def classify_int(n):
  match n:
    case 1: 10
    case 2: 20
    case 3: 30
    case 4: 40
    case 5: 50
    case _: 0

main = classify_int
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("classify_int"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(rendered.contains("bsts_integer_cmp"), rendered)
          assert(rendered.contains("<= 0"), rendered)
      }
    }
  }

  test("wide char literal matches use ordered codepoint comparisons") {
    TestUtils.checkPackageMap("""
def classify_char(ch):
  match ch:
    case .'a': 1
    case .'b': 2
    case .'c': 3
    case .'d': 4
    case .'e': 5
    case _: 0

main = classify_char
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("classify_char"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(120)
          assert(rendered.contains("bsts_char_code_point_from_value"), rendered)
          assert(rendered.contains("<="), rendered)
      }
    }
  }

  test("int64 literal arguments are C11-safe constants") {
    TestUtils.checkPackageMap("""
a = -9223372036854775808
b = -9223372036854775807
c = 4294967296
main = a
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("main"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          val int64Args =
            "bsts_integer_from_int64\\(([^)]*)\\)".r
              .findAllMatchIn(rendered)
              .map(_.group(1).nn.trim)
              .toList

          assert(int64Args.nonEmpty)
          assert(!int64Args.contains("-9223372036854775808"))
          assert(
            int64Args.forall { arg =>
              (arg == "INT64_MIN") || {
                val parsed = BigInt(arg)
                (parsed > BigInt(Long.MinValue)) &&
                (parsed <= BigInt(Long.MaxValue))
              }
            }
          )
        }
    }
  }

  test("Int64 literal conversions lower directly to raw Int64 constants") {
    val pm = typeCheckPackages(
      List(
        float64Pack,
        int64Pack,
        """package Test
          |
          |from Bosatsu/Num/Int64 import (
          |  int_to_Int64,
          |  int_low_bits_to_Int64,
          |)
          |
          |safe_in = int_to_Int64(-9223372036854775808)
          |safe_out = int_to_Int64(9223372036854775808)
          |low_bits = int_low_bits_to_Int64(18446744073709551615)
          |def classify(x):
          |  match x:
          |    case -9223372036854775808i64: -1i64
          |    case 1i64: 2i64
          |    case 3i64: 4i64
          |    case 7i64: 8i64
          |    else: 0i64
          |main = (safe_in, safe_out, low_bits, classify)
          |""".stripMargin
      )
    )

    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        PackageName.parse("Test").get,
        Identifier.Name("main"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(120)
        val main = extractCFunction(rendered, "bsts_init_Test_l_main(void)")
        val classify = extractCFunction(rendered, "_l_classify(BValue")
        assert(main.contains("alloc_tagless1(bsts_int64_from_int64(INT64_MIN))"), main)
        assert(main.contains("alloc_enum0(0)"), main)
        assert(main.contains("bsts_int64_from_int64(-1)"), main)
        assert(classify.contains("bsts_int64_from_int64(8)"), classify)
        assert(classify.contains("<= bsts_int64_to_int64("), classify)
        assert(!classify.contains("bsts_integer_from_int("), classify)
        assert(
          !rendered.contains(
            "bsts_glob_Bosatsu_l_Num_l_Int64_l_int__to__Int64"
          ),
          rendered
        )
        // Float64 defines int_bits_to_Float64 with this conversion, of its
        // argument. No other use is left.
        val withoutIntBits = rendered.replace(
          extractCFunction(rendered, "_l_int__bits__to__Float64(BValue"),
          ""
        )
        assert(
          !withoutIntBits.contains(
            "bsts_glob_Bosatsu_l_Num_l_Int64_l_int__low__bits__to__Int64"
          ),
          rendered
        )
        assert(!rendered.contains("bsts_integer_from_words_copy"), rendered)
    }
  }

  test("float literals with sign bit use unsigned bit literals") {
    TestUtils.checkPackageMap("""
main = -0.0
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("main"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(rendered.contains("UINT64_C(9223372036854775808)"))
      }
    }
  }

  test("float literal pattern matching uses float equality helper") {
    TestUtils.checkPackageMap("""
def is_one(x):
  match x:
    case 1.0: 1
    case _: 0

main = is_one
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("main"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(80)
          assert(rendered.contains("bsts_float64_equals"))
      }
    }
  }

  test("eq_Float64 applications lower to the direct float equality helper") {
    TestUtils.checkPackageMap("""
def same(a, b):
  1 if eq_Float64(a, b) else 0

main = same
""") { pm =>
      val renderedE = Par.withEC {
        ClangGen(pm).renderMain(
          TestUtils.testPackage,
          Identifier.Name("same"),
          Code.Ident("run_main")
        )
      }
      renderedE match {
        case Left(err) =>
          fail(err.toString)
        case Right(doc) =>
          val rendered = doc.render(120)
          val same = extractCFunction(rendered, "_l_same(BValue")
          assert(same.contains("bsts_float64_equals"), same)
          assert(!same.contains("get_variant("), same)
      }
    }
  }

  test("builtin comparison observations avoid Comparison tag inspection in C") {
    val pm = typeCheckPackages(
      List(
        float64Pack,
        int64Pack,
        """package Test
          |
          |from Bosatsu/Num/Int64 import eq_Int64, cmp_Int64
          |
          |def before_string(x, y):
          |  cmp_String(x, y) matches LT
          |
          |def before_char(x, y):
          |  cmp_Char(x, y) matches LT
          |
          |def lte_zero(x):
          |  cmp_Int(x, 0) matches LT | EQ
          |
          |def gte(x, y):
          |  cmp_Int(x, y) matches GT | EQ
          |
          |def neq(x, y):
          |  match cmp_Int(x, y):
          |    case LT: True
          |    case GT: True
          |    case _: False
          |
          |def same_float(x, y):
          |  1 if eq_Float64(x, y) else 0
          |
          |def neq_float(x, y):
          |  cmp_Float64(x, y) matches LT | GT
          |
          |def same_i64(x, y):
          |  1 if eq_Int64(x, y) else 0
          |
          |def gte_i64(x, y):
          |  cmp_Int64(x, y) matches GT | EQ
          |
          |def lt_float(x, y):
          |  cmp_Float64(x, y) matches LT
          |
          |def lte_float(x, y):
          |  cmp_Float64(x, y) matches LT | EQ
          |
          |def gte_float(x, y):
          |  cmp_Float64(x, y) matches GT | EQ
          |
          |def escaped(x: Float64, steps: Int) -> Int:
          |  match cmp_Float64(x, 4.0):
          |    case GT: steps
          |    case _: steps.add(1)
          |
          |def clamp(x: Int, y: Int) -> Int:
          |  match cmp_Int(x, y):
          |    case LT: x
          |    case EQ: x
          |    case GT: y
          |
          |main = (
          |  before_string,
          |  before_char,
          |  lte_zero,
          |  gte,
          |  neq,
          |  same_float,
          |  neq_float,
          |  same_i64,
          |  gte_i64,
          |  lt_float,
          |  lte_float,
          |  gte_float,
          |  escaped,
          |  clamp,
          |)
          |""".stripMargin
      )
    )

    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        PackageName.parse("Test").get,
        Identifier.Name("main"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(120)

        val beforeString = extractCFunction(rendered, "_l_before__string(BValue")
        assert(beforeString.contains("bsts_string_cmp("), beforeString)
        assert(!beforeString.contains("get_variant("), beforeString)

        val beforeChar = extractCFunction(rendered, "_l_before__char(BValue")
        assert(beforeChar.contains("bsts_char_code_point_from_value("), beforeChar)
        assert(!beforeChar.contains("get_variant("), beforeChar)

        val lteZero = extractCFunction(rendered, "_l_lte__zero(BValue")
        assert(lteZero.contains("bsts_integer_cmp_zero"), lteZero)
        assert(!lteZero.contains("get_variant("), lteZero)

        val gte = extractCFunction(rendered, "_l_gte(BValue")
        assert(gte.contains("bsts_integer_cmp"), gte)
        assert(gte.contains(">= 0"), gte)
        assert(!gte.contains("get_variant("), gte)

        val neq = extractCFunction(rendered, "_l_neq(BValue")
        assert(
          neq.contains("bsts_integer_equals") || neq.contains("bsts_integer_cmp"),
          neq
        )
        assert(!neq.contains("get_variant("), neq)

        val sameFloat = extractCFunction(rendered, "_l_same__float(BValue")
        assert(sameFloat.contains("bsts_float64_equals"), sameFloat)
        assert(!sameFloat.contains("get_variant("), sameFloat)

        val neqFloat = extractCFunction(rendered, "_l_neq__float(BValue")
        assert(neqFloat.contains("bsts_float64_equals"), neqFloat)
        assert(
          neqFloat.contains("!") || neqFloat.contains("== 0"),
          neqFloat
        )
        assert(!neqFloat.contains("get_variant("), neqFloat)

        // each ordered relation is its own predicate, with no three-way
        // result to test the sign of
        List(
          "_l_lt__float(BValue" -> "bsts_float64_lt(",
          "_l_lte__float(BValue" -> "bsts_float64_lte(",
          "_l_gte__float(BValue" -> "bsts_float64_gte("
        ).foreach { case (fnName, predicate) =>
          val body = extractCFunction(rendered, fnName)
          assert(body.contains(predicate), body)
          assert(!body.contains("bsts_float64_cmp_total"), body)
          assert(!body.contains("get_variant("), body)
        }

        // a comparison that picks between two results that are not
        // booleans is one relation too: no Comparison value is made
        val escaped = extractCFunction(rendered, "_l_escaped(BValue")
        assert(escaped.contains("bsts_float64_gt("), escaped)
        assert(!escaped.contains("cmp__Float64"), escaped)

        val clamp = extractCFunction(rendered, "_l_clamp(BValue")
        assert(clamp.contains("bsts_integer_cmp"), clamp)
        assert(clamp.contains("<= 0"), clamp)
        assert(!clamp.contains("cmp__Int("), clamp)

        val sameI64 = extractCFunction(rendered, "_l_same__i64(BValue")
        assert(sameI64.contains("bsts_int64_to_int64"), sameI64)
        assert(
          sameI64.contains("==") || sameI64.contains("!bsts_int64_to_int64"),
          sameI64
        )
        assert(!sameI64.contains("get_variant("), sameI64)

        val gteI64 = extractCFunction(rendered, "_l_gte__i64(BValue")
        assert(gteI64.contains("bsts_int64_to_int64"), gteI64)
        assert(gteI64.contains(">="), gteI64)
        assert(!gteI64.contains("get_variant("), gteI64)
    }
  }

  def mockCodePointFn(bytes: Array[Byte], offset: Int): Int = {
    def s(i: Int) = bytes(offset + i).toInt & 0xff

    val c = s(0);
    var code_point: Int = 0
    val remaining = bytes.length - offset
    if (c <= 0x7f) {
      // 1-byte sequence (ASCII)
      code_point = c;
    } else if ((c & 0xe0) == 0xc0) {
      // 2-byte sequence
      if (remaining < 2 || (s(1) & 0xc0) != 0x80) {
        // Invalid continuation byte
        return -1;
      }
      code_point = ((c & 0x1f) << 6) | (s(1) & 0x3f);
    } else if ((c & 0xf0) == 0xe0) {
      // 3-byte sequence
      if (remaining < 3 || (s(1) & 0xc0) != 0x80 || (s(2) & 0xc0) != 0x80) {
        // Invalid continuation bytes
        return -1;
      }
      code_point = ((c & 0x0f) << 12) | ((s(1) & 0x3f) << 6) | (s(2) & 0x3f);
    } else if ((c & 0xf8) == 0xf0) {
      // 4-byte sequence
      if (
        remaining < 4 || (s(1) & 0xc0) != 0x80 || (s(2) & 0xc0) != 0x80 || (s(
          3
        ) & 0xc0) != 0x80
      ) {
        // Invalid continuation bytes
        return -1;
      }
      code_point =
        ((c & 0x07) << 18) | ((s(1) & 0x3f) << 12) | ((s(2) & 0x3f) << 6) | (s(
          3
        ) & 0x3f);
    } else {
      // Invalid UTF-8 leading byte
      return -1;
    }

    code_point
  }

  def bsts_string_code_point_bytes(bytes: Array[Byte]) = {
    // cast to an unsigned char for the math below
    def s(o: Int) = bytes(o).toInt & 0xff
    val c = s(0)
    val remaining = bytes.length;

    if (c <= 0x7f) {
      // 1-byte sequence (ASCII)
      1;
    } else if ((c & 0xe0) == 0xc0) {
      // 2-byte sequence
      if (remaining < 1 || (s(1) & 0xc0) != 0x80) {
        // Invalid continuation byte
        sys.error("invalid")
      } else {
        2;
      }
    } else if ((c & 0xf0) == 0xe0) {
      // 3-byte sequence
      if (remaining < 2 || (s(1) & 0xc0) != 0x80 || (s(2) & 0xc0) != 0x80) {
        // Invalid continuation bytes
        sys.error("invalid")
      } else {
        3;
      }
    } else if ((c & 0xf8) == 0xf0) {
      // 4-byte sequence
      if (
        remaining < 3 || (s(1) & 0xc0) != 0x80 || (s(2) & 0xc0) != 0x80 || (s(
          3
        ) & 0xc0) != 0x80
      ) {
        // Invalid continuation bytes
        sys.error("invalid")
      } else {
        4;
      }
    } else {
      // Invalid UTF-8 leading byte
      sys.error("invalid")
    }
  }

  def utf8ByteArray(cp: Int): Array[Byte] = {
    val sb = new java.lang.StringBuilder
    sb.appendCodePoint(cp).toString.getBytes("UTF-8")
  }
  def utf8Bytes(cp: Int): Int = utf8ByteArray(cp).length

  def allCodePoints(s: String): List[Int] = {
    val bytes = s.getBytes("UTF-8")
    def loop(o: Int): List[Int] =
      if (o >= bytes.length) Nil
      else {
        val cp = mockCodePointFn(bytes, o)
        val inc = utf8Bytes(cp)
        cp :: loop(o + inc)
      }

    loop(0)
  }

  def utf8Hex(s: String): String =
    s.getBytes("UTF-8").map(byte => f"$byte%02x").mkString

  property("our implementation of codepoint matches java") {
    Prop.forAll(genValidUtf) { (str: String) =>
      val cp1 = allCodePoints(str)
      val expected = StringUtil.codePoints(str)
      assertEquals(cp1, expected)
    }
  }

  property("our codepoint size mathces java") {
    Prop.forAll(Generators.genCodePoints) { cp =>
      val utf8Size = utf8Bytes(cp)
      val implSize = bsts_string_code_point_bytes(utf8ByteArray(cp))
      assertEquals(implSize, utf8Size)
    }
  }

  val wordSize = 32
  val maxWord: BigInt = BigInt(1) << wordSize
  val maskWord: BigInt = maxWord - 1
  // This is a test of the divmod algorithm where it is easy to property check
  def divMod(l: BigInt, r: BigInt) = {

    def divModPos(l: BigInt, r: BigInt): (BigInt, BigInt) = {
      // we know that l >= d * r and l < (d + 1) * r
      // low <= d <= high
      def search(low0: BigInt, high0: BigInt): (BigInt, BigInt) = {
        // we know that d fits in a 64 bit number
        Require(low0.bitLength <= wordSize * 2)
        Require(high0.bitLength <= wordSize * 2)
        // we know that div >= 1
        Require(low0 >= 1)
        Require(high0 >= low0)

        var low = low0
        var high = high0
        var cont = true
        var result: (BigInt, BigInt) = (BigInt(0), BigInt(0))
        while (cont) {
          val mid = (high + low) >> 1
          val mod = l - mid * r
          // println(s"with l = $l, r = $r search($low, $high) gives mid = $mid, c = $c")
          if (mod >= r) {
            // mid is too small
            low = mid
          } else if (mod < 0) {
            // mid is too big
            high = mid
            Require(
              high != low,
              s"low == high but mid ($low) is isn't correct: from search($low0, $high0)"
            )
          } else {
            cont = false
            // the div result fits in 2 words
            Require(mid.bitLength <= 2 * wordSize)
            result = (mid, mod)
          }
        }

        result
      }

      // when maxWord * n > m > n
      def divModTop(l: BigInt, r: BigInt): (BigInt, BigInt) = {
        Require(l < (r << wordSize))
        Require(r < l)
        Require(r > 1)
        val nwords = {
          val rlen = r.bitLength
          val wSize = rlen / wordSize
          if (rlen % wordSize == 0) wSize else (wSize + 1)
        }
        // we keep the top most word of n and divide
        val shiftCount0 = (nwords - 1) * wordSize
        val shiftCount = if (shiftCount0 > 0) shiftCount0 else 0
        val m1 = l >> shiftCount
        val n1 = r >> shiftCount
        // at this point, we have to have a relatively small number
        Require(
          m1.bitLength <= 2 * wordSize,
          s"m1 = $m1, bitlength = ${m1.bitLength}, n1 = $n1, bitlength = ${n1.bitLength}"
        )
        Require(
          n1.bitLength <= wordSize,
          s"m1 = $m1, bitlength = ${m1.bitLength}, n1 = $n1, bitlength = ${n1.bitLength}"
        )
        // this division can be done with unsigned longs
        val divGuess = m1 / n1
        val mod = l - divGuess * r
        if (mod < 0) {
          // divGuess is too big
          search(m1 / (n1 + 1), divGuess)
        } else if (mod > r) {
          // divGuess is too small
          search(divGuess, (m1 + 1) / n1)
        } else {
          // it's good
          (divGuess, mod)
        }
      }

      val l1 = l >> wordSize
      if (l1 >= r) {
        // we can use the recursive algo:
        val (d1, m1) = divModPos(l1, r)
        // we know that d1 >= 1, because l1 >= r
        // l = l1 * b + l0
        // l1 = d1 * r + m1
        // l = (d1 * r + m1) * b + l0
        // l = d1 * r * b + (m1 * b + l0)
        val l0 = l & maskWord
        // we know that m1 * b + l0 < l
        val nextL = (m1 << wordSize) | l0
        if (nextL >= l) {
          sys.error(
            s"loop error: l = $l, r = $r, l1 = $l1, l0 = $l0, nextL = $nextL"
          )
        }
        val (md1, mm1) = divModPos(nextL, r)
        // m1 * b + l0 == md1 * r + mm1
        // l = d1 * r * b + md1 * r + mm1 = (d1 * b + md1) * r + mm1
        ((d1 << wordSize) + md1, mm1)
      } else {
        val c = l.compare(r)
        if (c > 0) {
          // r < l < b * r
          divModTop(l, r)
        } else if (c < 0) {
          // r < l
          (BigInt(0), l)
        } else {
          // l == n
          (BigInt(1), BigInt(0))
        }
      }
    }

    if (r == BigInt(0)) {
      (BigInt(0), l)
    } else if (r.abs == BigInt(1)) {
      (l * r.sign, BigInt(0))
    } else {
      val (div, mod) = divModPos(l.abs, r.abs)
      // println(s"divModPos(${l.abs}, ${r.abs}) = ($div, $mod)")
      if (mod != BigInt(0)) {
        if (l > 0) {
          if (r > 0) {
            // l = d r + m
            (div, mod)
          } else {
            // l = dr + m
            // l = (-d)(-r) + m - r + r
            // l = -(d + 1) (-r) + (m + (-r))
            (-(div + 1), mod + r)
          }
        } else {
          if (r > 0) {
            // -l = (-d - 1) r + (r - m)
            (-(div + 1), r - mod)
          } else {
            //  l = d * r + m
            // -l = d (-r) + -m
            (div, -mod)
          }
        }
      } else {
        (div * l.sign * r.sign, BigInt(0))
      }
    }
  }

  test("float32 conversion externals are referenced in C codegen") {
    val src =
      """package Test
        |
        |from Bosatsu/Num/Float64 import (
        |  float32_bits_to_Float64,
        |  float64_to_float32_bits,
        |)
        |
        |def roundtrip(bits):
        |  float64_to_float32_bits(float32_bits_to_Float64(bits))
        |
        |main = roundtrip
        |""".stripMargin

    val floatPkg =
      """package Bosatsu/Num/Float64
        |
        |from Bosatsu/Predef import Float64
        |
        |export (
        |  float32_bits_to_Float64,
        |  float64_to_float32_bits,
        |)
        |
        |external def float32_bits_to_Float64(x: Int) -> Float64
        |external def float64_to_float32_bits(x: Float64) -> Int
        |""".stripMargin

    val parsed = NonEmptyList.of(
      (("float", LocationMap(floatPkg)), Parser.unsafeParse(Package.parser, floatPkg)),
      (("test", LocationMap(src)), Parser.unsafeParse(Package.parser, src))
    )
    val pm = Par.noParallelism {
      PackageMap
        .typeCheckParsed(parsed, Nil, "<test>", CompileOptions.Default)
        .strictToValidated
        .fold(errs => fail(errs.toList.mkString("\n")), identity)
    }
    val renderedE = Par.withEC {
      ClangGen(pm).renderMain(
        PackageName.parts("Test"),
        Identifier.Name("main"),
        Code.Ident("run_main")
      )
    }

    renderedE match {
      case Left(err) =>
        fail(err.toString)
      case Right(doc) =>
        val rendered = doc.render(120)
        assert(
          rendered.contains(
            "bsts_glob_Bosatsu_l_Num_l_Float64_l_float32__bits__to__Float64"
          ),
          rendered
        )
        assert(
          rendered.contains(
            "bsts_glob_Bosatsu_l_Num_l_Float64_l_float64__to__float32__bits"
          ),
          rendered
        )
    }
  }

  val genBigInt: Gen[BigInt] = {
    val longBig = for {
      sign <- Gen.oneOf(-1, 1)
      exp <- Gen.choose(0, 62)
      l <- Gen.choose(0L, 1L << exp)
    } yield BigInt(l) * sign

    Gen.oneOf(longBig, Gen.zip(longBig, longBig).map { case (a, b) => a * b })
  }

  def law(l: BigInt, r: BigInt)(implicit loc: munit.Location) = {
    val (d, m) = divMod(l, r)

    val d1 = PredefImpl.divBigInteger(l.underlying, r.underlying)
    val m1 = PredefImpl.modBigInteger(l.underlying, r.underlying)

    assertEquals(d.underlying, d1, s"l = $l, r = $r")
    assertEquals(m.underlying, m1, s"l = $l, r = $r")
  }

  test("check some example divMods") {
    law(BigInt(9), BigInt(2))
    law(BigInt(9), BigInt(-2))
    law(BigInt(-9), BigInt(2))
    law(BigInt(-9), BigInt(-2))
    law(BigInt(9), BigInt(3))
    law(BigInt(9), BigInt(-3))
    law(BigInt(-9), BigInt(3))
    law(BigInt(-9), BigInt(-3))
    law(BigInt(2), BigInt(3))
    law(BigInt(2), BigInt(-3))
    law(BigInt(-2), BigInt(3))
    law(BigInt(-2), BigInt(-3))
    law(BigInt("-15934641381326140386510"), BigInt(599767409L))
    law(BigInt("2885517232792582372714"), BigInt(-7104274460L))
    law(BigInt("671836834585"), BigInt("7104274460"))
  }

  property("implementation of divMod matches predef") {
    Prop.forAll(genBigInt, genBigInt)((l, r) => law(l, r))
  }

  property("check upper bound property") {
    Prop.forAll(genBigInt, genBigInt) { (l0, r0) =>
      val l = l0.abs
      val r = r0.abs
      if (r > 1) {
        assert(((l + 1) / r) <= ((l >> 1) + 1) / (r >> 1))
      }
    }
  }

  test("main rendering uses an explicit external resolver") {
    val floatPkg =
      """package Bosatsu/Num/Float64
        |
        |from Bosatsu/Predef import Float64
        |
        |export (float32_bits_to_Float64)
        |
        |external def float32_bits_to_Float64(x: Int) -> Float64
        |""".stripMargin
    val extPackage = PackageName.parts("Bosatsu", "Num", "Float64")
    val externalName = Identifier.Name("float32_bits_to_Float64")
    val directSource =
      """package Test
        |
        |from Bosatsu/Num/Float64 import float32_bits_to_Float64
        |
        |def main(x: Int) -> Float64:
        |  float32_bits_to_Float64(x)
        |""".stripMargin
    val firstClassSource =
      """package Test
        |
        |from Bosatsu/Num/Float64 import float32_bits_to_Float64
        |
        |def apply(f: Int -> Float64) -> Int -> Float64:
        |  f
        |
        |main = apply(float32_bits_to_Float64)
        |""".stripMargin

    def render(source: String, allowExternal: Boolean) = Par.withEC {
      val gen = ClangGen(typeCheckPackages(List(floatPkg, source)))
      gen.ExternalResolver.stdExternals.flatMap { std =>
        val resolver =
          if (allowExternal) std
          else std.filter((_, packageName, name) =>
            packageName != extPackage || name != externalName
          )
        gen.renderMain(
          PackageName.parts("Test"),
          Identifier.Name("main"),
          Code.Ident("run_main"),
          resolver
        )
      }
    }

    val directAllowed = render(directSource, allowExternal = true)
    val directLegacy = Par.withEC {
      ClangGen(typeCheckPackages(List(floatPkg, directSource))).renderMain(
        PackageName.parts("Test"),
        Identifier.Name("main"),
        Code.Ident("run_main")
      )
    }
    val directExplicitStandard = Par.withEC {
      val gen = ClangGen(typeCheckPackages(List(floatPkg, directSource)))
      gen.ExternalResolver.stdExternals.flatMap(
        gen.renderMain(
          PackageName.parts("Test"),
          Identifier.Name("main"),
          Code.Ident("run_main"),
          _
        )
      )
    }
    assertEquals(directExplicitStandard, directLegacy)
    val directCode = directAllowed.fold(err => fail(err.toString), _.render(120))
    assert(
      directCode.contains("bosatsu_ext_Bosatsu_l_Num_l_Float64.h"),
      directCode
    )
    assert(
      directCode.contains(
        "bsts_glob_Bosatsu_l_Num_l_Float64_l_float32__bits__to__Float64"
      ),
      directCode
    )

    val deniedDirect = render(directSource, allowExternal = false)
    assert(
      deniedDirect.swap.toOption.exists(_.isInstanceOf[ClangGen.Error.UnknownValue]),
      deniedDirect.toString
    )

    val firstClass = render(firstClassSource, allowExternal = true)
    val firstClassCode = firstClass.fold(err => fail(err.toString), _.render(120))
    assert(
      firstClassCode.contains(
        "bsts_glob_Bosatsu_l_Num_l_Float64_l_float32__bits__to__Float64"
      ),
      firstClassCode
    )
    val deniedFirstClass = render(firstClassSource, allowExternal = false)
    assert(
      deniedFirstClass.swap.toOption.exists(_.isInstanceOf[ClangGen.Error.UnknownValue]),
      deniedFirstClass.toString
    )
  }

  test("main rendering declares its runner with and without Prog externals") {
    val progPackage =
      """package Bosatsu/Prog
        |
        |export (Prog, pure)
        |
        |external type Prog[err: +*, res: +*]
        |external def pure[err, res](value: res) -> Prog[err, res]
        |""".stripMargin
    val rootPackage = PackageName.parts("Test")
    val mainName = Identifier.Name("main")
    val runner = Code.Ident("run_main")

    for {
      usesProgExternal <- List(false, true)
      explicitResolver <- List(false, true)
    } {
      val mainPackage =
        if (usesProgExternal) "package Test\nfrom Bosatsu/Prog import pure\nmain = pure(1)"
        else "package Test\nmain = 1"
      val sources =
        if (usesProgExternal) List(progPackage, mainPackage)
        else List(mainPackage)
      val rendered = Par.withEC {
        val gen = ClangGen(typeCheckPackages(sources))
        if (explicitResolver)
          gen.ExternalResolver.stdExternals
            .flatMap(gen.renderMain(rootPackage, mainName, runner, _))
        else gen.renderMain(rootPackage, mainName, runner)
      }.fold(err => fail(err.toString), _.render(120))

      val declaration = "int run_main(BValue main_value, int argc, char** argv);"
      val declarationIndex = rendered.indexOf(declaration)
      val mainIndex = rendered.indexOf("int main(")
      val callIndex = rendered.indexOf("run_main(main_value, argc, argv)")
      assert(declarationIndex >= 0, rendered)
      assert(declarationIndex < mainIndex, rendered)
      assert(mainIndex < callIndex, rendered)
      assertEquals(rendered.contains("bosatsu_ext_Bosatsu_l_Prog.h"), usesProgExternal)
    }
  }
}
