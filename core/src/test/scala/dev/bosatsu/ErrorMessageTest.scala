package dev.bosatsu

import Value._

import cats.Show
import cats.data.{Ior, NonEmptyList, Validated}
import cats.syntax.all._
import dev.bosatsu.LocationMap.Colorize
import dev.bosatsu.rankn.{
  ConstructorFn,
  ConstructorParam,
  DefinedType,
  TypeEnv,
  Type => RankNType
}
import scala.concurrent.duration.DurationInt

class ErrorMessageTest extends munit.FunSuite with ParTest {
  override val munitTimeout = 180.seconds

  import TestUtils._

  private def unusedLetMessage(source: String): String = {
    val parsed = Parser.parse(Package.parser, source) match {
      case Validated.Valid((lm, pack)) =>
        NonEmptyList.one((("0", lm), pack))
      case Validated.Invalid(errs) =>
        fail(s"parse failed: $errs")
    }

    implicit val showString: Show[String] = Show.fromToString
    val errsOpt =
      PackageMap
        .typeCheckParsed(parsed, Nil, "predef", CompileOptions.Default)
        .left
    val errs = errsOpt.getOrElse(fail("expected unused let error"))
    val sourceMap = PackageMap.buildSourceMap(parsed)
    val msgOpt = errs.toList.collectFirst {
      case e @ PackageError.UnusedLets(_, _) =>
        e.message(sourceMap, Colorize.None)
      case e @ PackageError.UnusedLetError(_, _) =>
        e.message(sourceMap, Colorize.None)
    }
    msgOpt.getOrElse(fail(s"expected unused let error, found: $errs"))
  }

  private def compileErrors(
      packages: List[String]
  ): (
      NonEmptyList[PackageError],
      Map[PackageName, (LocationMap, String)]
  ) = {
    val parsed = packages.zipWithIndex.traverse { case (pack, i) =>
      Parser.parse(Package.parser, pack).map { case (lm, parsed) =>
        ((i.toString, lm), parsed)
      }
    }

    val parsedPaths = parsed match {
      case Validated.Valid(vs)     => NonEmptyList.fromListUnsafe(vs)
      case Validated.Invalid(errs) => fail(s"parse fail: $errs")
    }

    val errs =
      PackageMap
        .typeCheckParsed(parsedPaths, Nil, "predef", CompileOptions.Default)
        .left
        .getOrElse(fail("expected compilation errors"))

    (errs, PackageMap.buildSourceMap(parsedPaths))
  }

  private def assertInvalidRecursionHint(source: String): Unit = {
    val (errs, sourceMap) = compileErrors(List(source))
    val invalidRecursionErrors = errs.toList.collect {
      case err @ PackageError.RecursionError(
            _,
            _: RecursionCheck.InvalidRecursion
          ) =>
        err
    }
    assertEquals(invalidRecursionErrors.length, 1)
    val message = invalidRecursionErrors.head.message(sourceMap, Colorize.None)
    assert(
      message.contains(
        "Consider replacing `match` with `loop` if all recursive calls are in tail position, " +
          "or with `recur` if work remains after a recursive call."
      ),
      message
    )
    assert(
      message.contains("Both forms must still pass the termination check."),
      message
    )
  }

  private def unknownOperatorMessage(
      source: String,
      operator: String
  ): String = {
    val (errs, sourceMap) = compileErrors(source :: Nil)
    val messages = errs.toList.map(_.message(sourceMap, Colorize.None))
    val matching = messages.filter(
      _.contains(s"Unknown name `operator $operator`.")
    )
    assert(matching.nonEmpty, messages.mkString("\n"))
    matching.mkString("\n")
  }

  private def formatHintCandidates(functions: List[String]): String =
    functions match {
      case Nil               => ""
      case one :: Nil        => one
      case one :: two :: Nil => s"$one or $two"
      case many              => s"${many.init.mkString(", ")}, or ${many.last}"
    }

  private def assertEqualityCandidates(
      message: String,
      expectedFunctions: List[String]
  ): Unit = {
    val rendered =
      "Bosatsu/Predef::([^.]*)".r
        .findFirstMatchIn(message)
        .map(_.group(1))
    assertEquals(
      rendered,
      Some(formatHintCandidates(expectedFunctions)),
      message
    )
    assert(!message.contains("cmp_"), message)
  }

  private def assertNoEvidenceEqualityGuidance(message: String): Unit = {
    assertEqualityCandidates(
      message,
      List("eq_Int", "eq_Float64", "eq_String")
    )
    assert(
      message.contains("Bosatsu has no built-in equality operator."),
      message
    )
    assert(
      message.contains("Each type needs its own equality function"),
      message
    )
    assert(message.contains("Import it as `operator ==`"), message)
    assert(
      message.contains("define a local `operator ==` alias for it"),
      message
    )
    assert(
      message.contains(
        "The Predef predicates below are possible choices, not universal equality"
      ),
      message
    )
  }

  private def exportSourceForm(exportName: ExportedName[?]): String =
    exportName match {
      case ExportedName.Binding(name, _)  => s"binding:${name.sourceCodeRepr}"
      case ExportedName.TypeName(name, _) => s"type:${name.sourceCodeRepr}"
      case ExportedName.Constructor(name, _) =>
        s"constructor:${name.sourceCodeRepr}()"
    }

  private def exportClassifications(
      diagnostics: List[PackageError]
  ): List[(String, String, String)] =
    diagnostics.flatMap {
      case PackageError.UncompiledExport(exportName, pack) =>
        ("uncompiled", exportSourceForm(exportName), pack.asString) :: Nil
      case PackageError.UnknownExport(exportName, pack, _) =>
        ("unknown", exportSourceForm(exportName), pack.asString) :: Nil
      case _ => Nil
    }.sorted

  private def circularCycles(
      errs: NonEmptyList[PackageError]
  ): List[List[String]] =
    errs.toList.collect {
      case circular: PackageError.CircularDependency[?, ?, ?] =>
        (circular.from :: circular.path.toList).map(_.asString)
    }

  test("circular dependency errors report canonical minimal loops") {
    val a =
      """package A
        |from B import main as bMain
        |from C import main as cMain
        |from D import main as dMain
        |
        |main = 1
        |""".stripMargin

    val b =
      """package B
        |from A import main as aMain
        |from C import main as cMain
        |from D import main as dMain
        |
        |main = 2
        |""".stripMargin

    val c =
      """package C
        |from A import main as aMain
        |from B import main as bMain
        |from D import main as dMain
        |
        |main = 3
        |""".stripMargin

    val d =
      """package D
        |from A import main as aMain
        |from B import main as bMain
        |from C import main as cMain
        |
        |main = 4
        |""".stripMargin

    val (errs, _) = compileErrors(List(a, b, c, d))
    val cycles = circularCycles(errs)

    assertEquals(
      cycles,
      List(
        List("A", "B", "A"),
        List("A", "C", "A"),
        List("A", "D", "A"),
        List("B", "C", "B"),
        List("B", "D", "B"),
        List("C", "D", "C")
      )
    )
  }

  test("circular dependency loop path is trimmed to the cycle itself") {
    val root =
      """package Root
        |from A import main as aMain
        |
        |main = 0
        |""".stripMargin

    val a =
      """package A
        |from B import main as bMain
        |
        |main = 1
        |""".stripMargin

    val b =
      """package B
        |from C import main as cMain
        |
        |main = 2
        |""".stripMargin

    val c =
      """package C
        |from A import main as aMain
        |
        |main = 3
        |""".stripMargin

    val (errs, _) = compileErrors(List(root, a, b, c))
    val cycles = circularCycles(errs)
    assertEquals(cycles, List(List("A", "B", "C", "A")))
  }

  test("unused top-level let points to the whole binding") {
    val source =
      """package A
        |export main
        |
        |x = 1
        |main = 2
        |""".stripMargin

    val message = unusedLetMessage(source)
    assert(message.contains("unused value 'x'"), message)
    assert(message.contains("x = 1"), message)
    assert(message.contains("How to resolve:"), message)
    assert(message.contains("add 'x' to exports"), message)
    assert(message.contains("rebind it as `_ = <expr>`"), message)
    assert(
      message.contains("use it from the selected test value (if any)"),
      message
    )
    assert(
      message.contains(
        "use it from the final top-level value in source order (which may be a test)"
      ),
      message
    )
    assert(!message.contains("use it from `tests`"), message)
    assert(!message.contains("use it from `main`"), message)
    assert(!message.contains("final non-test value"), message)

    val pointerLines = message.linesIterator.filter(_.contains("^")).toList
    assertEquals(pointerLines.length, 1, message)

    val pointerWidth = pointerLines.head.count(_ == '^')
    assert(pointerWidth >= 3, message)
  }

  test("multiple unused top-level values show a shared count and hint block") {
    val source =
      """package A
        |export main
        |
        |x = 1
        |y = 2
        |main = 3
        |""".stripMargin

    val message = unusedLetMessage(source)
    assert(message.contains("unused value 'x'"), message)
    assert(message.contains("unused value 'y'"), message)
    assert(message.contains("found 2 unused values."), message)
    assert(message.contains("How to resolve:"), message)
    assert(message.contains("add needed values to exports"), message)
    assert(
      message.contains("use them from the selected test value (if any)"),
      message
    )
    assert(
      message.contains(
        "use them from the final top-level value in source order (which may be a test)"
      ),
      message
    )
    assert(!message.contains("use them from `tests`"), message)
    assert(!message.contains("use them from `main`"), message)
    assert(!message.contains("final non-test value"), message)
    assertEquals(
      message.split("How to resolve:").length - 1,
      1,
      message
    )
  }

  test("unused top-level value can precede the final test value") {
    val source =
      """package Demo/Unused
        |
        |quote = 5
        |test = Assertion(5.eq_Int(5), "shipping")
        |""".stripMargin

    val message = unusedLetMessage(source)
    assert(message.contains("unused value 'quote'"), message)
    assert(!message.contains("unused value 'test'"), message)
    assert(
      message.contains("use it from the selected test value (if any)"),
      message
    )
    assert(
      message.contains(
        "use it from the final top-level value in source order (which may be a test)"
      ),
      message
    )
  }

  test("plural unused values can use a separate test and final value") {
    val source =
      """package Demo/UnusedPlural
        |
        |quote = 5
        |spare = 6
        |checks = Assertion(5.eq_Int(5), "shipping")
        |result = 7
        |""".stripMargin

    val message = unusedLetMessage(source)
    assert(message.contains("unused value 'quote'"), message)
    assert(message.contains("unused value 'spare'"), message)
    assert(message.contains("found 2 unused values."), message)
    assert(!message.contains("unused value 'checks'"), message)
    assert(!message.contains("unused value 'result'"), message)
    assert(
      message.contains("use them from the selected test value (if any)"),
      message
    )
    assert(
      message.contains(
        "use them from the final top-level value in source order (which may be a test)"
      ),
      message
    )
  }

  test("unused name of a local `p as n = value` binding is reported") {
    // the pattern is matched against the bound value, which must not count
    // as a use of `n`
    val destructured =
      """package A
        |
        |main = (
        |  x = [1]
        |  [*t] as y = x
        |  t
        |)
        |""".stripMargin

    val m1 = unusedLetMessage(destructured)
    assert(m1.contains("unused value 'y'"), m1)
    assert(!m1.contains("unused value 't'"), m1)

    val aliased =
      """package A
        |
        |main = (
        |  x = 1
        |  z as y = x
        |  z
        |)
        |""".stripMargin

    val m2 = unusedLetMessage(aliased)
    assert(m2.contains("unused value 'y'"), m2)
    assert(!m2.contains("unused value 'z'"), m2)
    // the hidden name the value is bound to is never reported
    assert(!m2.contains("unused value '_"), m2)
  }

  test("unused local def points to only that def body") {
    val source =
      """package A
        |
        |main = (
        |  limit = 10
        |
        |  def fuel_for_take(rem: Int) -> Int:
        |    rem.add(1)
        |
        |  def step(rem: Int) -> Int:
        |    rem
        |
        |  step(limit)
        |)
        |""".stripMargin

    val message = unusedLetMessage(source)
    assert(message.contains("unused value 'fuel_for_take'"), message)
    assert(message.contains("def fuel_for_take(rem: Int) -> Int:"), message)
    assert(message.contains("rem.add(1)"), message)
    assert(!message.contains("def step(rem: Int) -> Int:"), message)
    assert(!message.contains("step(limit)"), message)
  }

  test("matches identifier binding is reported as a source-converter error") {
    evalFail(List("""
package MatchesBinding

main = int_to_String(42) matches str
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = sce.message(Map.empty, Colorize.None)
      assert(
        msg.contains(
          "`matches` only allows pattern bindings when they are scoped to an `if` guard:"
        ),
        msg
      )
      assert(
        msg.contains(
          "`matches` pattern is definitely total, so this expression is always `True`:"
        ),
        msg
      )
      assert(msg.contains("use explicit equality"), msg)
      ()
    }
  }

  test("guarded matches bindings stay scoped to the guard") {
    val source =
      """package GuardScope
        |
        |main = [1] matches [x] if x matches 1 else x
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(source :: Nil)
    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")

    assert(rendered.contains("Unknown name `x`."), rendered)
  }

  test("conditional matches bindings do not leak to later elif arms or else") {
    val source =
      """package ConditionalScope
        |
        |main = if opt matches Some(x):
        |  x
        |elif pred(x):
        |  1
        |else:
        |  x
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(source :: Nil)
    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")

    assert(rendered.contains("Unknown name `x`."), rendered)
  }

  test("conditional matches ternary bindings do not leak to the false branch") {
    val source =
      """package ConditionalTernaryScope
        |
        |main = int_to_String(x) if opt matches Some(x) else x
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(source :: Nil)
    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")

    assert(rendered.contains("Unknown name `x`."), rendered)
  }

  test(
    "match branch guard bindings are in scope for the inner guard and same branch body"
  ) {
    Par.withEC {
      testInferred(
        List(
          """package MatchBranchGuardScope
            |
            |def keep_even(i: Int) -> Option[Int]:
            |  if i.mod_Int(2) matches 0:
            |    Some(i)
            |  else:
            |    None
            |
            |main = match (2, 2):
            |  case (x, y) if keep_even(x) matches Some(even_x) if even_x.eq_Int(y):
            |    even_x
            |  case _:
            |    0
            |""".stripMargin
        ),
        "MatchBranchGuardScope",
        (_, _) => ()
      )
    }
  }

  test(
    "match branch guard bindings do not leak to later guards branches or after the match"
  ) {
    val source =
      """package MatchBranchGuardLeak
        |
        |def keep_even(i: Int) -> Option[Int]:
        |  if i.mod_Int(2) matches 0:
        |    Some(i)
        |  else:
        |    None
        |
        |tmp = match (2, 2):
        |  case (x, y) if keep_even(x) matches Some(even_x) if even_x.eq_Int(y):
        |    even_x
        |  case _ if even_x.eq_Int(0):
        |    even_x
        |  case _:
        |    even_x
        |
        |main = even_x
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(source :: Nil)
    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")

    assert(rendered.contains("Unknown name `even_x`."), rendered)
    assert(rendered.contains("This unknown name appears 4 times."), rendered)
  }

  test(
    "fully shadowed outer branch binders still use the existing unused-binding diagnostic path"
  ) {
    val source =
      """package MatchBranchGuardUnused
        |
        |main = match (1, Some(2)):
        |  case (x, opt) if opt matches Some(x):
        |    x
        |  case _:
        |    0
        |""".stripMargin

    val message = unusedLetMessage(source)
    assert(message.contains("unused value 'x'"), message)
  }

  test("conditional matches preserve bad outer type annotations") {
    val source =
      """package ConditionalMatchAnnotation
        |
        |main = if ((((1, 2) matches (x, _)) : String)):
        |  x
        |else:
        |  0
        |""".stripMargin

    val packs =
      Map(
        PackageName.parts("ConditionalMatchAnnotation") -> (
          LocationMap(source),
          "<test>"
        )
      )

    evalFail(List(source)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(packs, Colorize.None)
      assert(msg.contains("expected type String"), msg)
      assert(msg.contains("found type Bool"), msg)
      ()
    }
  }

  test("nested guarded matches in a guard require parentheses") {
    evalFail(List("""
package GuardAmbiguity

main = [0] matches [1] if [0] matches [1] if True else True
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = sce.message(Map.empty, Colorize.None)
      assert(
        msg.contains(
          "`matches` guards cannot be another guarded `matches` without parentheses:"
        ),
        msg
      )
      assert(
        msg.contains(
          "add parentheses around the inner guarded `matches` to choose the grouping explicitly."
        ),
        msg
      )
      ()
    }
  }

  test("typed-irrefutable matches get an always-true diagnostic") {
    def assertMatchesAlwaysTrueMessage(
        source: String,
        pack: String,
        typeRepr: String
    ): Unit = {
      val (errs, sourceMap) = compileErrors(source :: Nil)
      errs.toList
        .collectFirst { case te @ PackageError.TotalityCheckError(_, _) =>
          val msg = te.message(sourceMap, Colorize.None)
          assert(
            msg.contains(
              s"`matches` pattern covers all values of type $typeRepr"
            ),
            msg
          )
          assert(msg.contains("always `True`"), msg)
          assert(!msg.contains("unreachable branches"), msg)
          assert(msg.contains(pack), msg)
          ()
        }
        .getOrElse(fail(s"expected totality error, found: $errs"))
    }

    assertMatchesAlwaysTrueMessage(
      """package UnitMatch
        |
        |x = ()
        |
        |main = x matches ()
        |""".stripMargin,
      "UnitMatch",
      "()"
    )

    assertMatchesAlwaysTrueMessage(
      """package StructMatch
        |
        |struct Foo
        |
        |x = Foo
        |
        |main = x matches Foo
        |""".stripMargin,
      "StructMatch",
      "Foo"
    )
  }

  test("shadowed binding type mismatch has a focused message") {
    val source =
      """package Shadowed
        |
        |main = (
        |  x = 1
        |  x = "str"
        |  x
        |)
        |""".stripMargin

    val sourceMap =
      Map(PackageName.parts("Shadowed") -> (LocationMap(source), "<test>"))

    evalFail(List(source)) {
      case se @ PackageError.ShadowedBindingTypeError(_, _, _) =>
        val message = se.message(sourceMap, Colorize.None)
        assert(message.contains("shadowed binding `x` changes type."), message)
        assert(message.contains("previous type: Int"), message)
        assert(message.contains("current type: String"), message)
        assert(
          message.contains(
            "hint: rename the binding or keep the same type when shadowing."
          ),
          message
        )
        assert(message.contains("previous binding context:"), message)
        assert(message.contains("current binding context:"), message)
        assert(message.contains("x = 1"), message)
        assert(message.contains("x = \"str\""), message)
        assert(!message.contains("_shadow_t"), message)
        ()
    }
  }

  test("test matching unions") {
    evalTest(
      List("""
package Foo

struct Pair(a, b)

x = Pair(Pair(1, "1"), "2")

main = match x:
  case Pair(_, "2" | "3"): "good"
  case _: "bad"
"""),
      "Foo",
      Str("good")
    )

    evalTest(
      List("""package Foo

enum Res: Err(a), Good(a)

x = Err('good')

def run(z):
  Err(y) | Good(y) = z
  y

main = run(x)
"""),
      "Foo",
      Str("good")
    )

    evalTest(
      List("""
package Foo

enum Res[a, b]: Err(a: a), Good(a:a, b: b)

x = Err("good")

def run(z):
  Err(y) | Good(y, _) = z
  y

main = run(x)
"""),
      "Foo",
      Str("good")
    )

    evalFail(List("""
package Err

enum IntOrString: IntCase(i: Int), StringCase(i: Int, s: String)

def go(x):
  # if we remove z, this is well typed, but an error nonetheless
  IntCase(y) | StringCase(y, z) = x
  y

main = go(IntCase(42))
""")) { case _: PackageError.TypeErrorIn => () }

    val errPack = """
package Err

enum IntOrString: IntCase(i: Int), StringCase(s: String)

def go(x):
  # this is illtyped
  IntCase(y) | StringCase(y) = x
  y

main = go(IntCase(42))
"""
    val packs =
      Map((PackageName.parts("Err"), (LocationMap(errPack), "Err.bosatsu")))
    evalFail(List(errPack)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(packs, Colorize.None)
      assert(
        msg.contains(
          "type error: expected type Int but found type String"
        )
      )
      ()
    }

    evalTest(
      List("""
package Union

enum IntOrString: IntCase(i: Int), StringCase(s: String)

def go(x):
  # this is a total match, and doesn't bind incompatible
  # types to the same name
  IntCase(_) | StringCase(_) = x
  42

main = go(IntCase(42))
"""),
      "Union",
      VInt(42)
    )
  }

  test("forbid the y-combinator") {
    evalFail(List("""
package Y

struct W(fn: W[a, b] -> a -> b)

def call(w0, w1):
  match w0:
    case W(fn): trace("fn(w1)", fn(w1))

def y(f):
  g = w -> a -> trace("calling f", f(call(w, w), a))
  g(W(g))

def ltEqZero(i):
  i.cmp_Int(0) matches (LT | EQ)

fac = trace("made fac", y((f, i) -> 1 if ltEqZero(i) else f(i).mul(i)))

main = fac(6)
""")) { case PackageError.KindInferenceError(_, _, _) =>
      ()
    }

    evalFail(List("""
package Y
struct W(wf: f[a, b] -> a -> b)

def apply(w):
  W(fn) = w
  fn(w)
""")) { case err: PackageError.TypeErrorIn =>
      val message = err.message(Map.empty, Colorize.None)
      assert(message.contains("illegal recursive type or function"))
      ()
    }
  }

  test(
    "guarded branches do not establish totality and unguarded fallback restores it"
  ) {
    evalFail(List("""
package Total

main = match True:
  case x if x matches True: 1
""")) { case te @ PackageError.TotalityCheckError(_, _) =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(msg.contains("guarded branches do not count toward totality"))
      ()
    }

    evalTest(
      List("""
package Total

main = match True:
  case x if x matches True: 1
  case _: 0
"""),
      "Total",
      VInt(1)
    )

    evalFail(List("""
package Total

main = match True:
  case _: 1
  case True if (True matches True): 2
""")) { case PackageError.TotalityCheckError(_, _) => () }
  }

  test("record update source-converter errors have actionable messages") {
    evalFail(List("""
package UpdateSingle

enum Foo:
  A(a: Int, b: Int)
  B(c: Int)

base = A(1, 2)
main = A { a: 3, ..base }
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(
        msg.contains(
          "record update syntax for A is only supported on single-constructor types."
        ),
        msg
      )
      assert(msg.contains("Foo has 2 constructors."), msg)
      ()
    }

    evalFail(List("""
package UpdateNoBase

struct Foo(a: Int, b: Int)
base = Foo(1, 2)
main = Foo { a: 3, b: 4, ..base }
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(
        msg.contains(
          "record update syntax for Foo uses no fields from the base expression."
        ),
        msg
      )
      ()
    }

    evalFail(List("""
package UpdateExplicit

struct Foo(a: Int, b: Int)
base = Foo(1, 2)
main = Foo { ..base }
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(
        msg.contains(
          "record update syntax for Foo requires at least one explicit field override."
        ),
        msg
      )
      ()
    }

    evalFail(List("""
package UpdateDup

struct Foo(a: Int, b: Int)
base = Foo(1, 2)
main = Foo { a: 1, a: 2, ..base }
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(
        msg.contains("duplicate explicit field in record update for Foo: a."),
        msg
      )
      assert(
        msg.contains("the last explicit value wins while checking continues."),
        msg
      )
      ()
    }

    evalFail(List("""
package UpdateDupPlural

struct Foo(a: Int, b: Int, c: Int)
base = Foo(1, 2, 3)
main = Foo { a: 1, a: 2, b: 3, b: 4, ..base }
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(
        msg.contains(
          "duplicate explicit fields in record update for Foo: a, b."
        ),
        msg
      )
      ()
    }
  }

  test("unused let fails compilation") {
    evalFail(List("""
package A

# this shouldn't compile, z is unused
def plus(x, y):
  z = 1
  x.add(y)

main = plus(1, 2)
""")) { case le @ PackageError.UnusedLetError(_, _) =>
      val msg = le.message(Map.empty, Colorize.None)
      assert(!msg.contains("Name("))
      assert(msg.contains("unused value 'z'\n  [68, 73)"))
      assert(
        msg.contains("if intentional, ignore it with `_`"),
        msg
      )
      ()
    }

    evalFail(List("""
package A

# this shouldn't compile, z is unused
z = 1

def plus(x, y):
  x.add(y)

main = plus(1, 2)
    """)) { case le @ PackageError.UnusedLets(_, _) =>
      val msg = le.message(Map.empty, Colorize.None)
      assert(!msg.contains("Name("))
      assert(msg.contains("unused value 'z'\n  ["))
      assert(msg.contains("add 'z' to exports"))
      ()
    }
  }

  test("test some error messages") {
    if (!Platform.isScalaJvm) {
      evalFail(List("""
package B

from A import a

main = a""")) { case PackageError.UnknownImportPackage(_, _) => () }

      evalFail(List("""
package B

main = a""")) { case te: PackageError.TypeErrorIn =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(!msg.contains("Name("))
        assert(msg.contains("package B\nUnknown name `a`."))
        ()
      }

      evalFail(List("""
package A

def fn(x):
  recur x:
    case y: 0

main = fn
""")) { case te @ PackageError.RecursionLint(_, _) =>
        assert(
          te.message(Map.empty, Colorize.None)
            .contains(
              "recur but no recursive call to fn"
            )
        )
        ()
      }
    } else {
      evalFail(
        List(
          """
package A

a = 1
""",
          """
package B

from A import a

main = a"""
        )
      ) { case PackageError.UnknownImportName(_, _, _, _, _) => () }

      evalFail(List("""
package B

from A import a

main = a""")) { case PackageError.UnknownImportPackage(_, _) => () }

      evalFail(List("""
package B

main = a""")) { case te: PackageError.TypeErrorIn =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(!msg.contains("Name("))
        assert(msg.contains("package B\nUnknown name `a`."))
        ()
      }

      evalFail(List("""
package A

x = missing_name
y = missing_name

main = 1
""")) { case te: PackageError.TypeErrorIn =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(msg.contains("Unknown name `missing_name`."))
        assert(msg.contains("This unknown name appears 2 times."))
        ()
      }

      val useBeforeDefCode = """
package P

main = foo

foo = 1
"""
      val useBeforeDefMap =
        Map(
          (PackageName.parts("P"), (LocationMap(useBeforeDefCode), "P.bosatsu"))
        )

      evalFail(List(useBeforeDefCode)) { case te: PackageError.TypeErrorIn =>
        val msg = te.message(useBeforeDefMap, Colorize.None)
        assert(msg.contains("""name "foo" is used before it is defined."""))
        assert(
          msg.contains(
            "this use site uses foo, but foo is defined later in this file"
          )
        )
        assert(msg.contains("Use site:"))
        assert(msg.contains("main = foo"))
        assert(msg.contains("Definition site:"))
        assert(msg.contains("foo = 1"))
        ()
      }

      evalFail(List("""
package B

x = 1

main = match x:
  case Foo: 2
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(!msg.contains("Name("))
        assert(msg.contains("package B\nUnknown constructor `Foo`."))
        ()
      }

      evalFail(List("""
package B

struct X

main = match 1:
  case X1: 0
""")) { case te @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package B\nUnknown constructor `X1`.\nDid you mean constructor `X`?\n[45, 47)"
        )
        ()
      }

      evalFail(List("""
package A

main = match [1, 2, 3]:
  case []: 0
  case [*a, *b, _]: 2
""")) { case te @ PackageError.TotalityCheckError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\n[19, 70)\nmultiple splices in pattern, only one per match allowed"
        )
        ()
      }

      evalFail(List("""
package A

enum Foo: Bar(a), Baz(b)

main = match Bar(1):
  case Baz(b): b
""")) { case te @ PackageError.TotalityCheckError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\n[45, 75)\nnon-total match, missing: Bar(_)"
        )
        ()
      }

      // R has no values, so Neg(absurd) is a value of Neg[R] and X can't be
      // left out. Otherwise f(C) -> f(D) -> f(X(neg_r)) runs another branch,
      // and loops.
      evalFail(List("""
package A

enum Never: Never(n: Never)
struct Neg[a](f: a -> Never)
enum R: R1(r: R), R2(g: Neg[R] -> Never)

def absurd(r: R) -> Never:
  loop r:
    case R1(r1): absurd(r1)

neg_r: Neg[R] = Neg(absurd)

enum E: X(n: Neg[R]), D, C

def f(e: E) -> Int:
  loop e:
    case D: f(X(neg_r))
    case C: f(D)

main = f(C)
""")) { case te @ PackageError.TotalityCheckError(_, _) =>
        assert(
          te.message(Map.empty, Colorize.None)
            .endsWith("non-total match, missing: X(_)"),
          te.message(Map.empty, Colorize.None)
        )
        ()
      }

      // The same loop with R's recursion passing through a higher-kinded
      // argument. RF's definition doesn't mention Neg, but RF[Neg] applies it.
      evalFail(List("""
package A

enum Never: Never(n: Never)
struct Neg[a](f: a -> Never)
enum RF[f]: R1(r: RF[f]), R2(g: f[RF[f]] -> Never)

def absurd(r: RF[Neg]) -> Never:
  loop r:
    case R1(r1): absurd(r1)

neg_r: Neg[RF[Neg]] = Neg(absurd)

enum E: X(n: Neg[RF[Neg]]), D, C

def f(e: E) -> Int:
  loop e:
    case D: f(X(neg_r))
    case C: f(D)

main = f(C)
""")) { case te @ PackageError.TotalityCheckError(_, _) =>
        assert(
          te.message(Map.empty, Colorize.None)
            .endsWith("non-total match, missing: X(_)"),
          te.message(Map.empty, Colorize.None)
        )
        ()
      }

      // ... and with the higher-kinded argument under a quantifier:
      // forall y. Wr[y] applied to a is forall y. a -> y.
      evalFail(List("""
package A

enum Never: Never(n: Never)
struct Wr[x, a](f: a -> x)
enum RF[f: -* -> *]: R1(r: RF[f]), R2(g: f[RF[f]] -> Never)

def absurd[x](r: RF[forall y. Wr[y]]) -> x:
  loop r:
    case R1(r1): absurd(r1)

neg: forall x. Wr[x, RF[forall y. Wr[y]]] = Wr(absurd)

enum E: X(n: forall x. Wr[x, RF[forall y. Wr[y]]]), D, C

def f(e: E) -> Int:
  loop e:
    case D: f(X(neg))
    case C: f(D)

main = f(C)
""")) { case te @ PackageError.TotalityCheckError(_, _) =>
        assert(
          te.message(Map.empty, Colorize.None)
            .endsWith("non-total match, missing: X(_)"),
          te.message(Map.empty, Colorize.None)
        )
        ()
      }

      evalFail(List("""
package A

def fn(x):
  recur x:
    case y: 0

main = fn
""")) { case te @ PackageError.RecursionLint(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\nrecur but no recursive call to fn.\nUse `match` for non-recursive branching.\n[25, 47)\n"
        )
        ()
      }

      evalFail(List("""
package A

def fn(x):
  loop x:
    case y: 0

main = fn
""")) { case te @ PackageError.RecursionLint(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\nloop but no recursive call to fn.\nUse `match` if this code is not recursive.\n[25, 46)\n"
        )
        ()
      }

      evalFail(List("""
package A

def len(lst, acc):
  recur lst:
    case []: acc
    case [_, *tail]: len(tail, acc)

main = len
""")) { case te @ PackageError.RecursionLint(_, _) =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(
          msg.contains(
            "recursive calls to len are all tail-position; use `loop` to make the stack-safety guarantee explicit."
          ),
          msg
        )
        ()
      }

      evalFail(List("""
package A

enum Nat: Zero, Succ(prev: Nat)

def len(lst):
  loop lst:
    case []: Zero
    case [_, *tail]: Succ(len(tail))

main = len
""")) { case te @ PackageError.RecursionError(_, _) =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(
          msg.contains(
            "loop requires all recursive calls to len to be in tail position."
          ),
          msg
        )
        ()
      }

      evalFail(List("""
package A

def parse_loop(x): x

def parse_loopTypo(x):
  recur x:
    case 0: parse_loop(x)
    case _: parse_loop(x)

main = parse_loopTypo
""")) { case te @ PackageError.RecursionLint(_, _) =>
        val msg = te.message(Map.empty, Colorize.None)
        assert(
          msg.contains(
            "Use `match` for non-recursive branching."
          )
        )
        assert(
          msg.contains(
            "Function name looks renamed: declared `parse_loopTypo`, but recursive calls use `parse_loop`."
          )
        )
        assert(
          msg.contains(
            "Did you mean `parse_loopTypo` in recursive calls? (2 occurrences)"
          )
        )
        ()
      }

      evalFail(List("""
package A

def fn(x):
  recur 10:
    case y: 0

main = fn
""")) { case te @ PackageError.RecursionError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\nrecur target for fn must be a name or tuple of names bound to def args\n[31, 33)\n"
        )
        ()
      }

      evalFail(List("""
package A

def fn(x):
  y = x
  recur y:
    case y: 0

main = fn
""")) { case te @ PackageError.RecursionError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\nrecur not on an argument to the def of fn, args: (x)\n[33, 55)\n"
        )
        ()
      }

      evalFail(List("""
package A

def fn(x):
  recur x:
    case y:
      recur x:
        case z: 100

main = fn
""")) { case te @ PackageError.RecursionError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\nunexpected recur: may only appear unnested inside a def\n[52, 80)\n"
        )
        ()
      }

      evalFail(List("""
package A

def fn(x):
  fn = 100
  recur x:
    case y:
      recur x:
        case z: 100

main = fn
""")) { case te @ PackageError.RecursionError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\nillegal shadowing on: fn. Recursive shadowing of def names disallowed\n[25, 91)\n"
        )
        ()
      }

      evalFail(List("""
package A

def fn(x, y):
  match x:
    case 0: y
    case x: fn(x, y)

main = fn
""")) { case te @ PackageError.RecursionError(_, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in file: <unknown source>, package A\n" +
            "invalid recursion on fn. Consider replacing `match` with `loop` " +
            "if all recursive calls are in tail position, or with `recur` " +
            "if work remains after a recursive call. Both forms must still " +
            "pass the termination check.\n" +
            "[63, 71)\n"
        )
        ()
      }

      evalFail(List("""
package A

def fn(x, y):
  match x:
    case 0: y
    case x: x

main = fn(0, 1, 2)
""")) { case te: PackageError.TypeErrorIn =>
        assert(
          te.message(Map.empty, Colorize.None)
            .contains("does not match function with 3 arguments at:")
        )
        ()
      }

      // we should have the region set inside
      val code1571 = """
package A

def fn(x):
  recur x:
    case []: 0
    case [_, *y]: fn(y, 1)

main = fn([1, 2])
"""
      evalFail(code1571 :: Nil) { case te: PackageError.TypeErrorIn =>
        // Make sure we point at the function directly
        assertEquals(code1571.substring(67, 69), "fn")
        val msg = te.message(Map.empty, Colorize.None)
        assert(
          msg.contains(
            "the first type is a function with one argument and the second is a function with 2 arguments"
          ) ||
            msg.contains(
              "the first type is a function with 2 arguments and the second is a function with one argument"
            )
        )
        assert(
          msg.contains("[67, 69)")
        )
        ()
      }

      evalFail(
        List(
          """
package A

export foo

foo = 3
""",
          """
package B
from A import fooz

baz = fooz
"""
        )
      ) { case te @ PackageError.UnknownImportName(_, _, _, _, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in <unknown source> package: A does not have name fooz. Nearest: foo"
        )
        ()
      }

      evalFail(
        List(
          """
package A

export foo

foo = 3
bar = 3
""",
          """
package B
from A import bar

baz = bar
"""
        )
      ) { case te @ PackageError.UnknownImportName(_, _, _, _, _) =>
        assertEquals(
          te.message(
            Map.empty,
            Colorize.None
          ),
          "in <unknown source> package: A has bar but it is not exported. Add to exports"
        )
        ()
      }

      val importingPackage = PackageName.parts("MyLib", "Fib")
      val importedIfacePackage = PackageName.parts("Bosatsu", "Prog")
      val missingIfaceImport = PackageError.UnknownImportFromInterface(
        importingPackage,
        importedIfacePackage,
        Identifier.Name("read_envv") :: Nil,
        ImportedName.OriginalName(Identifier.Name("read_env"), ()),
        Nil
      )

      val importSourceNoParens =
        """package MyLib/Fib
        |from Bosatsu/Prog import Prog, Main, await, pure, read_env, recover
        |""".stripMargin
      val noParensMap = Map(
        importingPackage -> (
          LocationMap(importSourceNoParens),
          "src/MyLib/Fib.bosatsu"
        )
      )
      val noParensMessage =
        missingIfaceImport.message(noParensMap, Colorize.None)
      assert(
        noParensMessage.contains("in file: src/MyLib/Fib.bosatsu:"),
        noParensMessage
      )
      assert(noParensMessage.contains("package MyLib/Fib"), noParensMessage)
      assert(
        noParensMessage.contains(
          "imported interface package Bosatsu/Prog does not export name read_env."
        ),
        noParensMessage
      )
      assert(noParensMessage.contains("Nearest: read_envv"), noParensMessage)
      assert(
        noParensMessage.contains(
          "from Bosatsu/Prog import Prog, Main, await, pure, read_env, recover"
        ),
        noParensMessage
      )
      assert(
        noParensMessage.linesIterator.exists(_.contains("^^^^^^^^")),
        noParensMessage
      )

      val importSourceWithParens =
        """package MyLib/Fib
        |from Bosatsu/Prog import (
        |  Prog,
        |  Main,
        |  await,
        |  pure,
        |  read_env,
        |  recover,
        |)
        |""".stripMargin
      val withParensMessage = missingIfaceImport.message(
        Map(
          importingPackage -> (
            LocationMap(importSourceWithParens),
            "src/MyLib/Fib.bosatsu"
          )
        ),
        Colorize.None
      )
      assert(
        withParensMessage.contains("in file: src/MyLib/Fib.bosatsu:"),
        withParensMessage
      )
      assert(withParensMessage.contains("package MyLib/Fib"), withParensMessage)
      assert(withParensMessage.contains("  read_env,"), withParensMessage)
      assert(
        withParensMessage.linesIterator.exists(_.contains("^^^^^^^^")),
        withParensMessage
      )

      val badImportSource =
        """package MyLib/Fib
        |from Bosatsu/Prog
        |""".stripMargin
      val fallbackMessage = missingIfaceImport.message(
        Map(
          importingPackage -> (
            LocationMap(badImportSource),
            "src/MyLib/Fib.bosatsu"
          )
        ),
        Colorize.None
      )
      assert(
        fallbackMessage.contains(
          "in file: src/MyLib/Fib.bosatsu, package MyLib/Fib"
        ),
        fallbackMessage
      )
      assert(!fallbackMessage.contains("<unknown source>"), fallbackMessage)
    }
  }

  test("record patterns") {
    if (!Platform.isScalaJvm) {
      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair(first, ...) -> first

res = get(Pair(1, "two"))

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      evalFail(List("""
package A

struct Pair(first, second)

main = Nope { first: 1, second: "two" }
""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val msg = s.message(Map.empty, Colorize.None)
        assert(msg.contains("Unknown constructor `Nope`."))
        ()
      }
    } else {
      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

f2 = match Pair(1, "1"):
  case Pair { first, ... }: first

tests = TestSuite("test record",
  [
    Assertion(f2.eq_Int(1), "f2 == 1"),
  ])
"""),
        "A",
        1
      )

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

res = (
  Pair { first, ... } = Pair(1, 2)
  first
)

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair { first, ...} -> first

res = get(Pair(1, "two"))

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair { first: f, ...} -> f

res = get(Pair(1, "two"))

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair(first, ...) -> first

res = get(Pair(1, "two"))

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair(first, ...) -> first

res = get(Pair { first: 1, second: "two" })

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair(first, ...) -> first

first = 1

res = get(Pair { first, second: "two" })

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      evalFail(List("""
package A

struct Pair(first, second)

get = Pair(first, ...) -> first

# missing second
first = 1
res = get(Pair { first })
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

get = Pair(first, ...) -> first

# third is unknown
first = 1
second = 3
res = get(Pair { first, second, third })
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

get = Pair { first } -> first

res = get(Pair(1, "two"))
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

# Pair has two fields
get = Pair(first) -> first

res = get(Pair(1, "two"))
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

# Pair does not have a field called sec
get = Pair { first, sec: _ } -> first

res = get(Pair(1, "two"))
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

# Pair does not have a field called sec
get = Pair { first, sec: _, ... } -> first

res = get(Pair(1, "two"))
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

# Pair has two fields, not three
get = Pair(first, _, _) -> first

res = get(Pair(1, "two"))
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      evalFail(List("""
package A

struct Pair(first, second)

# Pair has two fields, not three
get = Pair(first, _, _, ...) -> first

res = get(Pair(1, "two"))
    """)) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        s.message(Map.empty, Colorize.None): Unit
      }

      runBosatsuTest(
        List("""
package A

struct Pair(first, second)

get = Pair(first, _, ...) -> first

res = get(Pair(1, "two"))

tests = TestSuite("test record",
  [
    Assertion(res.eq_Int(1), "res == 1"),
  ])
"""),
        "A",
        1
      )

      evalFail(List("""
package A

struct Pair(first, second)

main = Nope { first: 1, second: "two" }
""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val msg = s.message(Map.empty, Colorize.None)
        assert(msg.contains("Unknown constructor `Nope`."))
        ()
      }

      evalFail(List("""
package A

struct Pair(first, second)

get = Nope(first, ...) -> first

main = get(Pair(1, "two"))
""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val msg = s.message(Map.empty, Colorize.None)
        assert(msg.contains("Unknown constructor `Nope`."))
        ()
      }

      evalFail(List("""
package A

struct Pair(first, second)

get = Nope { first } -> first

main = get(Pair(1, "two"))
""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val msg = s.message(Map.empty, Colorize.None)
        assert(msg.contains("Unknown constructor `Nope`."))
        ()
      }

      evalFail(List("""
package A

struct Pair(first, second)

get = Nope { first, ... } -> first

main = get(Pair(1, "two"))
""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val msg = s.message(Map.empty, Colorize.None)
        assert(msg.contains("Unknown constructor `Nope`."))
        ()
      }
    }
  }

  test("shadowing of external def isn't allowed") {
    evalFail(List("""
package A

external def foo(x: String) -> List[String]

def foo(x): x

""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        s.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package A\nbind names foo shadow external def\n[57, 71)"
      )
      ()
    }

    evalFail(List("""
package A

external def foo(x: String) -> List[String]

foo = 1

""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        s.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package A\nbind names foo shadow external def\n[57, 65)"
      )
      ()
    }

    evalFail(List("""
package A

external def foo(x: String) -> List[String]

external def foo(x: String) -> List[String]
""")) { case s @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        s.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package A\nexternal def: foo defined multiple times\n[21, 55)"
      )
      ()
    }
  }

  test("type parameters must be supersets for structs and enums fails") {
    evalFail(List("""
package Err

struct Foo[a](a)

main = Foo(1, "2")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Err\nFoo found declared: [a], not a superset of [b]\n[14, 30)"
      )
      ()
    }

    evalFail(List("""
package Err

struct Foo[a](a: a, b: b)

main = Foo(1, "2")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Err\nFoo found declared: [a], not a superset of [a, b]\n[14, 39)"
      )
      ()
    }

    evalFail(List("""
package Err

enum Enum[a]: Foo(a)

main = Foo(1, "2")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = sce.message(Map.empty, Colorize.None)
      assert(
        msg.contains("type variable `a` is ambiguous in Enum[a]")
      )
      assert(
        msg.contains("Either remove it or use it in one of the enum variants")
      )
      assert(msg.contains("[14, 34)"))
      ()
    }

    evalFail(List("""
package Err

enum Enum[a]: Foo(a: a), Bar(a: b)

main = Foo(1, "2")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = sce.message(Map.empty, Colorize.None)
      assert(
        msg.contains("Enum.Bar is missing type parameter declarations for [b]")
      )
      assert(msg.contains("enum Enum[a, b]"))
      assert(msg.contains("Bar[b]("))
      assert(msg.contains("["))
      ()
    }
  }

  test("test duplicate package message") {
    val pack =
      """
        |package Err
        |
        |from Bosatsu/Predef import foldl_List
        |
        |main = 1
        |""".stripMargin

    evalFail(List(pack, pack)) {
      case sce @ PackageError.DuplicatedPackageError(_) =>
        assertEquals(
          sce.message(
            Map.empty,
            Colorize.None
          ),
          "package Err duplicated in 0, 1"
        )
        ()
    }
  }

  test("test bad list pattern message") {
    evalFail(List("""
package Err

x = [1, 2, 3]

main = match x:
  case [*_, *_]: "bad"
  case _: "still bad"

""")) { case sce @ PackageError.TotalityCheckError(_, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Err\n[36, 89)\nmultiple splices in pattern, only one per match allowed"
      )
      ()
    }
  }

  test("test bad string pattern message") {
    val dollar = '$'
    evalFail(List(s"""
package Err

x = "foo bar"

main = match x:
  case "$dollar{_}$dollar{_}": "bad"
  case _: "still bad"

""")) { case sce @ PackageError.TotalityCheckError(_, _) =>
      val dollar = '$'
      assertEquals(
        sce.message(Map.empty, Colorize.None),
        s"in file: <unknown source>, package Err\n[36, 91)\ninvalid string pattern: '$dollar{_}$dollar{_}' (adjacent string bindings aren't allowed)"
      )
      ()
    }
  }

  test("colliding type names cause errors") {
    evalFail(List(s"""
package Err

struct Foo

struct Foo(x)

main = Foo(1)
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Err\ntype name: Foo defined multiple times\n[14, 24)"
      )
      ()
    }
  }

  test("colliding constructor names cause errors") {
    evalFail(List(s"""
package Err

enum Bar: Foo

struct Foo(x)

main = Foo(1)
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Err\nconstructor: Foo defined multiple times\n[14, 27)"
      )
      ()
    }
  }

  test("non binding top levels are allowed: issue 1639") {
    evalTest(
      List("""
package A

# this is basically a typecheck only
_ = add(1, 2)
main = 10
"""),
      "A",
      VInt(10)
    )

    evalTest(
      List("""
package A

# this is basically a typecheck only
(_, _) = (1, "1")
main = 10
"""),
      "A",
      VInt(10)
    )

    evalTest(
      List("""
package A

struct Foo(x, y)
# this is basically a typecheck only
Foo(_, _) = Foo(1, "1")
main = 10
"""),
      "A",
      VInt(10)
    )

    evalTest(
      List("""
package A

x = 1
_ = x
(_, _) = (x, 1)
main = 10
"""),
      "A",
      VInt(10)
    )

    evalFail(List("""
package A

(_, _) = add(1, "x")
main = 10
""")) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(msg.contains("package A"), msg)
      assert(msg.contains("type mismatch in call to Bosatsu/Predef::add"), msg)
      assert(msg.contains("[28, 31)"), msg)
      ()
    }
  }

  test("match pattern mismatch reports scrutinee and pattern types") {
    val src = """
package A

def under_twenty(n: Int) -> Int:
  match n:
    case "oops" | 2 | 6: 3

main = under_twenty(3)
"""

    evalFail(List(src)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(msg.contains("pattern type mismatch"), msg)
      assert(msg.contains("expected scrutinee type: Int"), msg)
      assert(msg.contains("found pattern type: String"), msg)
      ()
    }
  }

  test("destructuring binding mismatch reports scrutinee and pattern types") {
    val src = """
package A

struct Lazy[a](value: a)
struct LazyList[a](bound: Int, list: a)

def bad(tail: Lazy[LazyList[Int]], size: Int) -> LazyList[Int]:
  if size matches 0:
    LazyList(0, 0)
  else:
    LazyList(tail_size, tailv) = tail
    LazyList(tail_size, tailv)
"""

    evalFail(List(src)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(msg.contains("pattern type mismatch"), msg)
      assert(msg.contains("expected scrutinee type: Lazy[LazyList[Int]]"), msg)
      assert(msg.contains("found pattern type: LazyList["), msg)
      assert(!msg.contains("match branch result type mismatch"), msg)
      ()
    }
  }

  test("union destructuring mismatch is not duplicated") {
    val src = """
package A

struct Lazy[a](value: a)
enum LazyList[a]:
  LazyList1(bound: Int, list: a), LazyList2(bound: Int, list: a)

def bad(tail: Lazy[LazyList[Int]], size: Int) -> LazyList[Int]:
  if size matches 0:
    LazyList1(0, 0)
  else:
    LazyList1(tail_size, tailv) | LazyList2(tail_size, tailv) = tail
    LazyList1(tail_size, tailv)
"""

    evalFail(List(src)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(Map.empty, Colorize.None)
      val mismatchCount =
        "pattern type mismatch".r.findAllMatchIn(msg).length
      assertEquals(mismatchCount, 1, msg)
      assert(msg.contains("expected scrutinee type: Lazy[LazyList[Int]]"), msg)
      assert(msg.contains("found pattern type: LazyList["), msg)
      ()
    }
  }

  test(
    "match branch mismatch reports expected and inferred branch result types"
  ) {
    val src = """
package A

enum LazyList[a]:
  Mapped[b](source: LazyList[b], fn: b -> a)

def flat_map(ll: LazyList[a], fn: a -> LazyList[b]) -> LazyList[b]:
  match ll:
    case Mapped(source, fn1):
      Mapped(source, x -> fn(fn1(x)))
"""

    evalFail(List(src)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(msg.contains("match branch result type mismatch"), msg)
      assert(msg.contains("expected branch type: LazyList["), msg)
      assert(msg.contains("found branch type: a[b]"), msg)
      assert(
        msg.contains(
          "hint: this may be one extra layer, for example LazyList[LazyList["
        ),
        msg
      )
      ()
    }
  }

  test(
    "repeated related mismatches show all evidence sites in combined errors"
  ) {
    val region0 = Region(10, 11)
    val region1 = Region(20, 21)
    val region2 = Region(30, 31)
    val err = rankn.Infer.Error.Combine(
      rankn.Infer.Error.NotUnifiable(
        rankn.Type.IntType,
        rankn.Type.StrType,
        region0,
        region1,
        rankn.Infer.Error.Direction.ExpectRight
      ),
      rankn.Infer.Error.NotUnifiable(
        rankn.Type.IntType,
        rankn.Type.StrType,
        region0,
        region2,
        rankn.Infer.Error.Direction.ExpectRight
      )
    )

    val pe = PackageError.TypeErrorIn(
      err,
      PackageName.parts("A"),
      lets = Nil,
      externals = Map.empty,
      letNameRegions = Map.empty,
      localTypeNames = Set.empty
    )
    val msg = pe.message(Map.empty, Colorize.None)
    assert(msg.contains("evidence sites:"), msg)
    assert(msg.contains("[20, 21)"), msg)
    assert(msg.contains("[30, 31)"), msg)
  }

  test("call mismatch keeps expected/found orientation after meta solving") {
    val src = """
package A

def same(x: a, y: a) -> Bool:
  True

main = same(1, "x")
"""

    evalFail(List(src)) { case te: PackageError.TypeErrorIn =>
      val msg = te.message(Map.empty, Colorize.None)
      assert(msg.contains("type mismatch in call to same"), msg)
      assert(msg.contains("expected: Int"), msg)
      assert(msg.contains("found: String"), msg)
      ()
    }
  }

  test(
    "invalid recursion hint recommends loop for tail calls in match (issue 2801)"
  ) {
    assertInvalidRecursionHint("""package Demo/Last

def last(items: List[Int]) -> Option[Int]:
  match items:
    case []: None
    case [x]: Some(x)
    case [_, *rest]: last(rest)
""")
  }

  test(
    "invalid recursion hint explains recur when work follows a call (issue 2801)"
  ) {
    assertInvalidRecursionHint("""package Demo/Length

def len(items: List[Int]) -> Int:
  match items:
    case []: 0
    case [_, *rest]: len(rest).add(1)
""")
  }

  test("recursion check with shadowing") {
    evalFail(List("""
package S

enum Thing:
  Thing1, Thing2(a: Int, t: Thing)

def bar(y, _: String, x):
  x = Thing2(0, x)
  recur x:
    case Thing1: y
    case Thing2(i, t): bar(i, "boom", t)

test = Assertion(True, "")
""")) { case re @ PackageError.RecursionError(_, _) =>
      assertEquals(
        re.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package S\nrecur not on an argument to the def of bar, args: (y, _: String, x)\n[107, 175)\n"
      )
      ()
    }
  }

  test("bindings can't be duplicated in patterns, issue 584") {
    evalFail(List("""
package Foo

out = match (1,2):
  case (a, a): a

test = Assertion(True, "")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Foo\nrepeated bindings in pattern: a\n[40, 46)"
      )
      ()
    }
    evalFail(List("""
package Foo

out = match [(1,2), (1, 0)]:
  case [(a, a), (1, 0)]: a
  case _: 0

test = Assertion(True, "")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Foo\nrepeated bindings in pattern: a\n[50, 66)"
      )
      ()
    }
    evalFail(List("""
package Foo

x = Some(1)

out = match x:
  case Some(y) as y: y
  case _: 0

test = Assertion(True, "")
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val msg = sce.message(
        Map.empty,
        Colorize.None
      )
      assert(msg.contains("repeated bindings in pattern: y"), msg)
      ()
    }
    runBosatsuTest(
      List("""
package Foo

out = match [(1,2), (1, 0)]:
  case [(a, _) | (_, a), (1, 0)]: a
  case _: 0

test = Assertion(out.eq_Int(1), "")
"""),
      "Foo",
      1
    )
  }

  test("unknown type constructor message is good. issue 653") {
    evalFail(List("""
package Foo

struct Bar(baz: Either[Int, String])

test = Assertion(True, "")

""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Foo\nunknown type: Either\n[14, 50)"
      )
      ()
    }
  }

  test("its an error to export a value and not its type. issue 782") {
    evalFail("""
package Foo

export bar

struct Bar

bar = Bar

""" :: """
package UseBar
from Foo import bar

x = bar
""" :: Nil) { case sce =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in <unknown source> export bar of type Bar has an unexported (private) type."
      )
      ()
    }
  }

  test("test def with type params") {
    runBosatsuTest(
      List("""
package Foo

def foo[a](a: a) -> a:
  x: a = a
  def again(x: a): x
  def and_again[b](y: b): y
  and_again(again(x))
  
test = Assertion(foo(True), "")
"""),
      "Foo",
      1
    )

    evalFail(List("""
package Foo

def foo[a](a: a) -> a:
  x: a = a
  def again(x: a): x
  def and_again[b](x: a): x
  and_again(again(x))

""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      assertEquals(
        sce.message(
          Map.empty,
          Colorize.None
        ),
        "in file: <unknown source>, package Foo\nand_again found declared types: [b], not a subset of [a]\n[71, 118)"
      )
      ()
    }
  }

  test("ill-kinded structs point to the right region") {

    evalFail(List("""
package Foo

struct Foo(a: f[a], b: f)
""")) { case kie @ PackageError.KindInferenceError(_, _, _) =>
      assertEquals(
        kie.message(Map.empty, Colorize.None),
        """in file: <unknown source>, package Foo
shape error: expected kind(f) and * to match in the constructor Foo

[14, 39)"""
      )
      ()
    }

    evalFail(List("""
package Foo

struct Foo[a: *](a: a[Int])
""")) { case kie @ PackageError.KindInferenceError(_, _, _) =>
      assertEquals(
        kie.message(Map.empty, Colorize.None),
        """in file: <unknown source>, package Foo
shape error: expected * -> ? but found * in the constructor Foo inside type a[Int]

[14, 41)"""
      )
      ()
    }
  }

  test("ill kinded code examples") {
    evalFail(List("""
package Foo

# this is an higher kinded apply
struct Foo[t: (* -> *) -> *, a: (* -> *)](value: t[a])

struct Id(a)
# this code could run if we ignored kinds
def makeFoo(v: Int): Foo(Id(v))

""")) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(
        message.contains("kind error: the type: a of kind: (* -> *) -> *"),
        message
      )
      assert(message.contains("cannot be unified with the type Id"), message)
      assert(
        message.contains("where a: (* -> *) -> * is an unknown type."),
        message
      )
      ()
    }

    evalFail(List("""
package Foo

# this is an higher kinded apply
struct Foo[t: (* -> *) -> *, a: (* -> *)](value: t[a])

struct Id(a)
# this code could run if we ignored kinds
def makeFoo(v: Int) -> Foo[Id, Int]: Foo(Id(v))

""")) { case kie: PackageError.TypeErrorIn =>
      assertEquals(
        kie.message(Map.empty, Colorize.None),
        """in file: <unknown source>, package Foo
kind error: the type: Foo[Id] is invalid because the left Foo has kind ((* -> *) -> *) -> (* -> *) -> * and the right Id has kind +* -> * but left cannot accept the kind of the right:
[195, 205)"""
      )
      ()
    }

  }

  test("print a decent message when arguments are omitted") {
    evalFail(List("""
package QS

def quick_sort0(cmp, left, right):
  recur left:
    case []: right
    case [pivot, *tail]:
      if right matches ([] | [_]): right
      else:
        smaller = [x for x in right if cmp(x, pivot) matches (LT | EQ)]
        bigger = [x for x in right if cmp(x, pivot) matches GT]
        smalls = quick_sort0(cmp, tail, smaller)
        # we accidentally omit bigger below
        bigs = quick_sort0(cmp, tail)
        [*smalls, *bigs]
""")) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("type error: expected type Fn2"), message)
      assert(message.contains("but found type Fn3[("), message)
      assert(message.contains("-> Comparison]"), message)
      assert(
        message.contains(
          "hint: the first type is a function with 2 arguments and the second is a function with 3 arguments."
        ),
        message
      )
      assert(message.contains("where unknown types are a, b."), message)
      assert(!"\\?[0-9]+".r.findFirstIn(message).isDefined, message)
      ()
    }

  }

  test("a hidden type escaping a function body explains why") {
    evalFail(List("""
package Escape

def hoist(f: Bool -> exists a. (a, a -> Int)) -> exists a. Bool -> (a, a -> Int): f
""")) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(
        message.contains(
          "of an existential value unpacked here would escape into the type"
        ),
        message
      )
      assert(
        message.contains(
          "such as one per call of a function or one per item of a list, can hide a different type"
        ),
        message
      )
      ()
    }
  }

  test(
    "recursive local function mismatch points at definition and names unknowns"
  ) {
    evalFail(List("""
package RecOrder

enum Tree:
  Single(a: a)
  Branch(size: Int, head: a, left: Tree[a], right: Tree[a])

struct TreeList(trees: List[Tree[a]])

operator - = sub

def get(TreeList(trees): TreeList[a], idx: Int) -> Option[a]:
  def go(trees, idx):
    loop (idx, trees):
      case _ if cmp_Int(idx, 0) matches LT: None
      case (_, []): None
      case (idx, [Single(h), *rest]):
        if eq_Int(idx, 0): Some(h)
        else: go(idx - 1, rest)
      case (_, [Branch(s, _, t1, t2), *rest]):
        match cmp_Int(idx, s):
          case LT: go(idx - 1, [t1, t2, *rest])
          case _: go(idx - s, rest)
  go(trees, idx)
""")) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(
        message.contains("type error: expected type Int but found type"),
        message
      )
      assert(message.contains("type List[Tree[a]]"), message)
      assert(message.contains("[227, 250)"), message)
      assert(message.contains("where a is an unknown type."), message)
      assert(!"\\?[0-9]+".r.findFirstIn(message).isDefined, message)
      ()
    }
  }

  test("recur pattern tuple mismatch points at the pattern site") {
    val testCode = """
package RecurPattern

def go(rem: Int, current: Int, pending: Int) -> Int:
  recur (rem, pending, current):
    case (_, _):
      rem
"""
    val pattern = "(_, _)"
    val start = testCode.indexOf(pattern)
    assert(start >= 0, testCode)
    val end = start + pattern.length

    evalFail(List(testCode)) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("pattern type mismatch"), message)
      assert(
        message.contains("expected scrutinee type: (Int, Int, Int)"),
        message
      )
      assert(message.contains("found pattern type: ("), message)
      assert(message.contains(s"[$start, $end)"), message)
      assertEquals(testCode.substring(start, end), pattern)
      ()
    }
  }

  test("error early on a bad type in a recursive function") {
    val testCode = """
package BadRec

enum N: Z, S(n: N)

def toInt(n: N, acc: Int) -> Int:
  recur n:
    case Z: acc
    case S(n): toInt(n, "foo")

"""
    evalFail(List(testCode)) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("[122, 127)"))
      val badRegion = testCode.substring(122, 127)
      assertEquals(badRegion, "\"foo\"")
      ()
    }
  }

  test("we get error messages from multiple type errors top level") {
    val testCode = """
package ErrorCheck

x: Int = "1"
y: String = 1

"""
    evalFail(List(testCode)) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("[30, 33)"))
      assertEquals(testCode.substring(30, 33), "\"1\"")
      assert(message.contains("[46, 47)"))
      assertEquals(testCode.substring(46, 47), "1")
      ()
    }
  }

  test("we get error messages from multiple type errors top nested") {
    val testCode = """
package ErrorCheck

z = (
  x: Int = "1"
  y: String = 1
  (x, y)
)

"""
    evalFail(List(testCode)) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("[38, 41)"))
      assertEquals(testCode.substring(38, 41), "\"1\"")
      assert(message.contains("[56, 57)"))
      assertEquals(testCode.substring(56, 57), "1")
      ()
    }
  }

  test("missing enum branch type params reports branch-scoped error") {
    val testCode = """
package ErrorCheck

enum FreeF[a]:
  Pure(a: a)
  Mapped(prev: FreeF[b], fn: b -> a)
"""

    evalFail(List(testCode)) {
      case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val message = sce.message(Map.empty, Colorize.None)
        assert(
          message.contains(
            "FreeF.Mapped is missing type parameter declarations for [b]"
          )
        )
        assert(message.contains("enum FreeF[a, b]"))
        assert(message.contains("Mapped[b]("))
        ()
    }
  }

  test("ill-kinded enum branch type params reports constructor context") {
    val testCode = """
package ErrorCheck

enum FreeF[a]:
  Pure(a: a)
  Mapped[b](prev: FreeF[b], fn: b[a])
"""

    def assertMessage(message: String): Unit = {
      assert(message.contains("constructor Mapped"))
      assert(message.contains("b[a]"))
    }

    evalFail(List(testCode)) {
      case kie @ PackageError.KindInferenceError(_, _, _) =>
        assertMessage(kie.message(Map.empty, Colorize.None))
      case kie @ PackageError.TypeErrorIn(_, _, _, _, _, _) =>
        assertMessage(kie.message(Map.empty, Colorize.None))
    }
  }

  test(
    "variance solving failures do not cascade into unknown constructor errors"
  ) {
    val testCode =
      """
package ErrorCheck
export main

enum Leaf[a]:
  Leaf(value: a)

enum BindChain[f: * -> *, a: *, b: *]:
  One(fn: a -> f[b])
  Many[c](first: BindChain[f, a, c], last: c -> f[b])

enum Eval[a: +*]:
  Pure(value: Leaf[a])
  FlatMap[b](prev: Leaf[b], chain: BindChain[Eval, b, a])

main = Pure(Leaf(1))
"""

    val (errs, sourceMap) = compileErrors(List(testCode))
    val kindErrors = errs.toList.collect {
      case kie: PackageError.KindInferenceError => kie
    }
    val typeErrors = errs.toList.collect { case te: PackageError.TypeErrorIn =>
      te
    }

    assert(kindErrors.nonEmpty, errs.toList.mkString("\n"))
    assertEquals(typeErrors, Nil)

    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")
    assert(!rendered.contains("Unknown constructor `Pure`"), rendered)
    assert(!rendered.contains("Unknown constructor `FlatMap`"), rendered)
  }

  test("ill-kinded dependency chain reports precise recursive-variance hint") {
    val testCode = """
package ErrorCheck

enum Leaf[a: +*]:
  Done(done: a)

enum BindChain[f: +* -> *, a: -*, b: +*]:
  Single(fn: a -> f[b])
  Many[c](first: BindChain[f, a, c], last: c -> f[b])

enum Eval[a: +*]:
  Pure(value: Leaf[a])
  FlatMap[b](prev: Leaf[b], chain: BindChain[Eval, b, a])

enum Stack[a, b]:
  Last(fn: a -> Eval[b])
  More[c](first: a -> Eval[c], rest: Stack[c, b])
"""

    evalFail(List(testCode)) {
      case kie @ PackageError.KindInferenceError(_, _, _) =>
        val message = kie.message(Map.empty, Colorize.None)
        assert(message.contains("could not solve for valid variances"), message)
        assert(
          message.contains("recursive occurrences must be covariant"),
          message
        )
        assert(message.contains("For higher-kinded parameters"), message)
        assert(message.contains("f: +(+* -> *)"), message)
        assert(!message.contains("unknown const"), message)
    }
  }

  test("recursive occurrences through Bosatsu/Prog Var are rejected") {
    val progSrc = Predef.loadFileInCompile("test_workspace/Prog.bosatsu")
    val testCode = """
package ErrorCheck

from Bosatsu/Prog import Var

enum Bad:
  Step(next: Var[Bad])
"""

    val (errs, sourceMap) = compileErrors(List(progSrc, testCode))
    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")

    assert(
      rendered.contains("recursive occurrences must be covariant"),
      rendered
    )
    assert(!rendered.contains("Unknown type"), rendered)
  }

  test("failed local types do not render dependent unknown-type errors") {
    val testCode = """
package Repro
export Bad, UsesBad

enum Bad:
  Bad(x: Missing)

enum UsesBad:
  UsesBad(x: Bad)

enum UsesUsesBad:
  UsesUsesBad(x: UsesBad)
"""

    val (errs, sourceMap) = compileErrors(List(testCode))
    val kindErrors = errs.toList.collect {
      case kie: PackageError.KindInferenceError => kie
    }
    val renderedKindErrors = kindErrors.map(_.message(sourceMap, Colorize.None))
    val rootUnknown = kindErrors.exists {
      case PackageError.KindInferenceError(
            _,
            KindFormula.Error.FromShapeError(
              Shape.UnknownConst(typeDecl, _, missing)
            ),
            _
          ) =>
        typeDecl.name.asString == "Bad" &&
        missing == RankNType.Const.Defined(
          PackageName.parts("Repro"),
          TypeName("Missing")
        )
      case _ => false
    }
    val dependentOwners = Set("UsesBad", "UsesUsesBad")

    assert(rootUnknown, errs.toList.mkString("\n"))
    assert(
      kindErrors.forall(kie =>
        !dependentOwners(kie.kindError.typeDecl.name.asString)
      ),
      kindErrors.mkString("\n")
    )
    assert(
      errs.toList.exists {
        case PackageError.SourceConverterErrorsIn(_, sourceErrors, _) =>
          sourceErrors.toList.exists {
            case SourceConverter.UnknownTypeName(name, _) =>
              name.sourceCodeRepr == "Missing"
            case _ => false
          }
        case _ => false
      },
      errs.toList.mkString("\n")
    )
    assert(
      renderedKindErrors.exists(_.contains("in type Bad unknown type")),
      renderedKindErrors.mkString("\n")
    )
    assert(
      renderedKindErrors.forall(message =>
        !message.contains("unknown type Bad") &&
          !message.contains("unknown type UsesBad") &&
          !message.contains("unknown type UsesUsesBad")
      ),
      renderedKindErrors.mkString("\n")
    )
  }

  test(
    "exports of declarations that failed to compile are reported accurately"
  ) {
    val source =
      """
package Repro
export Module

struct Module(a: Missing)
"""

    val (errs, sourceMap) = compileErrors(List(source))
    val diagnostics = errs.toList
    val rendered = diagnostics.map(_.message(sourceMap, Colorize.None))
    val packageName = PackageName.parts("Repro")
    val uncompiled = diagnostics.collect {
      case error: PackageError.UncompiledExport[?] => error
    }

    assertEquals(diagnostics.length, 3, diagnostics.mkString("\n"))
    assertEquals(uncompiled.length, 1, diagnostics.mkString("\n"))
    assertEquals(uncompiled.head.ex.name.sourceCodeRepr, "Module")
    assertEquals(uncompiled.head.in, packageName)
    assert(!PackageError.isPostponable(uncompiled.head))
    assertEquals(
      rendered.find(_.contains("cannot export Module")),
      sourceMap.get(packageName).map { case (_, sourceName) =>
        s"in $sourceName cannot export Module because its definition did not compile"
      }
    )
    assert(
      !uncompiled.head
        .message(sourceMap, Colorize.None)
        .contains("perhaps you meant")
    )
    assert(
      !diagnostics.exists {
        case PackageError.UnknownExport(ex, _, _) =>
          ex.name.sourceCodeRepr == "Module"
        case _ => false
      },
      diagnostics.mkString("\n")
    )
    assert(
      diagnostics.exists {
        case PackageError.SourceConverterErrorsIn(_, sourceErrors, pack) =>
          pack == packageName && sourceErrors.toList.exists {
            case SourceConverter.UnknownTypeName(name, _) =>
              name.sourceCodeRepr == "Missing"
            case _ => false
          }
        case _ => false
      },
      diagnostics.mkString("\n")
    )
    assert(
      diagnostics.exists {
        case PackageError.KindInferenceError(
              pack,
              KindFormula.Error.FromShapeError(
                Shape.UnknownConst(typeDecl, _, missing)
              ),
              _
            ) =>
          pack == packageName &&
          typeDecl.name.asString == "Module" &&
          missing == RankNType.Const.Defined(
            packageName,
            TypeName("Missing")
          )
        case _ => false
      },
      diagnostics.mkString("\n")
    )
  }

  test("unresolved source declarations keep export assembly unsuccessful") {
    val parsed = Parser.parse(
      Package.parser,
      """package ReproAssembly
         |export Module
         |
         |struct Module(a: Int)
         |""".stripMargin
    ) match {
      case Validated.Valid((_, package0)) => package0
      case Validated.Invalid(errors)      => fail(s"parse failed: $errors")
    }
    val program: Program[
      rankn.TypeEnv[Kind.Arg],
      TypedExpr[Declaration],
      List[Statement]
    ] = Program(rankn.TypeEnv.empty, Nil, Nil, parsed.program)

    val assembled = PackageCustoms.assemble(
      parsed.name,
      Nil,
      ImportMap.empty,
      parsed.exports,
      program,
      Nil
    )

    assembled match {
      case Ior.Left(errors) =>
        assertEquals(
          errors.toList.collect {
            case error: PackageError.UncompiledExport[?] =>
              error.ex.name.sourceCodeRepr
          },
          List("Module")
        )
      case Ior.Both(errors, _) =>
        fail(s"expected assembly failure without a typed package: $errors")
      case Ior.Right(pack) =>
        fail(s"expected assembly failure, got typed package: $pack")
    }
  }

  test(
    "export recovery classifications follow declared kind and dependencies"
  ) {
    case class Fixture(
        packageName: String,
        sourceExports: List[String],
        declarations: String,
        expectedUncompiled: List[String],
        rootFailure: String
    )

    val fixtures = List(
      Fixture(
        "MatrixStruct",
        List("Broken", "Broken()"),
        "struct Broken(value: Missing)",
        List("type:Broken", "constructor:Broken()"),
        "missing"
      ),
      Fixture(
        "MatrixEnum",
        List("Broken", "Broken()"),
        "enum Broken:\n  First(value: Missing)",
        List("type:Broken", "constructor:Broken()"),
        "missing"
      ),
      Fixture(
        "MatrixAlias",
        List("Broken"),
        "type Broken = Missing",
        List("type:Broken"),
        "missing"
      ),
      Fixture(
        "MatrixDependents",
        List("Bad", "UsesBad", "UsesUsesBad"),
        """struct Bad(value: Missing)
          |struct UsesBad(value: Bad)
          |struct UsesUsesBad(value: UsesBad)""".stripMargin,
        List("type:Bad", "type:UsesBad", "type:UsesUsesBad"),
        "missing"
      ),
      Fixture(
        "MatrixShapeAliases",
        List("Bad", "UsesBad", "UsesUsesBad"),
        """type Bad = Int[Int]
          |type UsesBad = Bad
          |type UsesUsesBad = UsesBad""".stripMargin,
        List("type:Bad", "type:UsesBad", "type:UsesUsesBad"),
        "shape"
      ),
      Fixture(
        "MatrixValues",
        List(
          "Bad",
          "Bad()",
          "topLevel",
          "patterned",
          "patternOther",
          "direct",
          "dependent",
          "externalValue"
        ),
        """enum Bad:
          |  Make(value: Missing)
          |def topLevel():
          |  Make(1)
          |(patterned, patternOther) = (Make(2), 3)
          |direct = Make(4)
          |dependent = direct
          |external externalValue: Int""".stripMargin,
        List(
          "type:Bad",
          "constructor:Bad()",
          "binding:topLevel",
          "binding:patterned",
          "binding:patternOther",
          "binding:direct",
          "binding:dependent"
        ),
        "missing"
      )
    )

    fixtures.foreach { fixture =>
      List(false, true).foreach { includeAbsentType =>
        val exports =
          fixture.sourceExports :::
            (if (includeAbsentType) "Absent" :: Nil else Nil)
        val source =
          s"package ${fixture.packageName}\n" +
            s"export ${exports.mkString(", ")}\n\n" +
            fixture.declarations + "\n"
        val (errors, _) = compileErrors(List(source))
        val diagnostics = errors.toList
        val packageName = PackageName.parts(fixture.packageName)
        val expected =
          fixture.expectedUncompiled.map(name =>
            ("uncompiled", name, fixture.packageName)
          ) :::
            (if (includeAbsentType)
               List(("unknown", "type:Absent", fixture.packageName))
             else Nil)

        assertEquals(
          exportClassifications(diagnostics),
          expected.sorted,
          s"${fixture.packageName}: ${diagnostics.mkString("\n")}"
        )
        assert(
          diagnostics.exists {
            case PackageError.SourceConverterErrorsIn(_, sourceErrors, pack)
                if fixture.rootFailure == "missing" && pack == packageName =>
              sourceErrors.toList.exists {
                case SourceConverter.UnknownTypeName(name, _) =>
                  name.sourceCodeRepr == "Missing"
                case _ => false
              }
            case PackageError.KindInferenceError(
                  pack,
                  KindFormula.Error.FromShapeError(shapeError),
                  _
                ) if fixture.rootFailure == "shape" && pack == packageName =>
              shapeError.typeDecl.name.asString == "Bad"
            case _ => false
          },
          s"root ${fixture.rootFailure} failure missing for ${fixture.packageName}: ${diagnostics.mkString("\n")}"
        )
        diagnostics
          .collect { case error: PackageError.UncompiledExport[?] =>
            error
          }
          .foreach { error =>
            assertEquals(error.in, packageName)
            assert(!PackageError.isPostponable(error))
          }
      }
    }
  }

  test("alias constructors and enum branch type exports stay unknown") {
    val aliasSource = """
package AliasConstructorExport
export Alias()

type Alias = Missing
"""
    val (aliasErrors, _) = compileErrors(List(aliasSource))
    assertEquals(
      exportClassifications(aliasErrors.toList),
      List(("unknown", "constructor:Alias()", "AliasConstructorExport"))
    )

    val branchSource = """
package EnumBranchTypeExport
export Branch

enum Broken:
  Branch(value: Missing)
"""
    val (branchErrors, _) = compileErrors(List(branchSource))
    assertEquals(
      exportClassifications(branchErrors.toList),
      List(("unknown", "type:Branch", "EnumBranchTypeExport"))
    )
  }

  test("imported and nested declarations are not local assembly matches") {
    val importedSource = """
package ImportedExportDependency
export ImportedType
struct ImportedType
"""
    val importingSource = """
package ImportedExportConsumer
from ImportedExportDependency import ImportedType
export ImportedType
"""
    val (importErrors, _) =
      compileErrors(List(importedSource, importingSource))
    assertEquals(
      exportClassifications(importErrors.toList),
      List(("unknown", "type:ImportedType", "ImportedExportConsumer"))
    )

    val nested = Parser.parse(
      Package.parser,
      """package NestedExportBoundary
         |export inner
         |
         |def outer():
         |  inner = 1
         |  inner
         |""".stripMargin
    ) match {
      case Validated.Valid((_, parsed)) => parsed
      case Validated.Invalid(errors)    => fail(s"parse failed: $errors")
    }
    val program: Program[
      rankn.TypeEnv[Kind.Arg],
      TypedExpr[Declaration],
      List[Statement]
    ] = Program(rankn.TypeEnv.empty, Nil, Nil, nested.program)

    PackageCustoms.assemble(
      nested.name,
      Nil,
      ImportMap.empty,
      nested.exports,
      program,
      Nil
    ) match {
      case Ior.Left(errors) =>
        assertEquals(
          exportClassifications(errors.toList),
          List(("unknown", "binding:inner", "NestedExportBoundary"))
        )
      case Ior.Both(errors, _) =>
        fail(s"expected assembly failure for nested name, got: $errors")
      case Ior.Right(pack) =>
        fail(s"expected nested binding to remain unknown, got package: $pack")
    }

    val external = Parser.parse(
      Package.parser,
      """package ExternalExportBoundary
         |export externalValue
         |
         |external externalValue: Int
         |""".stripMargin
    ) match {
      case Validated.Valid((_, parsed)) => parsed
      case Validated.Invalid(errors)    => fail(s"parse failed: $errors")
    }
    val externalProgram: Program[
      rankn.TypeEnv[Kind.Arg],
      TypedExpr[Declaration],
      List[Statement]
    ] = Program(rankn.TypeEnv.empty, Nil, Nil, external.program)

    PackageCustoms.assemble(
      external.name,
      Nil,
      ImportMap.empty,
      external.exports,
      externalProgram,
      Nil
    ) match {
      case Ior.Left(errors) =>
        assertEquals(
          exportClassifications(errors.toList),
          List(
            ("uncompiled", "binding:externalValue", "ExternalExportBoundary")
          )
        )
      case Ior.Both(errors, _) =>
        fail(
          s"expected assembly failure for external declaration, got: $errors"
        )
      case Ior.Right(pack) =>
        fail(
          s"expected external declaration without recovery to be unresolved: $pack"
        )
    }
  }

  test(
    "successful exports retain type alias constructor and binding referants"
  ) {
    val source = """
package SuccessfulExportControl
export Shape, Choice(), Number, topLevel, patternValue, patternOther, externalValue

struct Shape(value)
enum Choice: Left, Right
type Number = Int
def topLevel():
  1
(patternValue, patternOther) = (2, 3)
external def externalValue(value: Int) -> Int
"""

    Par.withEC {
      testInferred(
        List(source),
        "SuccessfulExportControl",
        { (compiled, packName) =>
          val pack = compiled.toMap.getOrElse(
            packName,
            fail(s"compiled package missing: $packName")
          )
          val actual = pack.exports.map {
            case ExportedName.TypeName(name, Referant.DefinedT(_)) =>
              ("type", name.sourceCodeRepr, "defined")
            case ExportedName.TypeName(name, Referant.TypeAliasT(_)) =>
              ("type", name.sourceCodeRepr, "alias")
            case ExportedName.Constructor(name, Referant.Constructor(_, _)) =>
              ("constructor", name.sourceCodeRepr, "constructor")
            case ExportedName.Binding(name, Referant.Value(_)) =>
              ("binding", name.sourceCodeRepr, "value")
            case unexpected =>
              throw new AssertionError(
                s"unexpected referant for export ${exportSourceForm(unexpected)}: $unexpected"
              )
          }.sorted

          assertEquals(
            actual,
            List(
              ("type", "Shape", "defined"),
              ("type", "Choice", "defined"),
              ("constructor", "Left", "constructor"),
              ("constructor", "Right", "constructor"),
              ("type", "Number", "alias"),
              ("binding", "topLevel", "value"),
              ("binding", "patternValue", "value"),
              ("binding", "patternOther", "value"),
              ("binding", "externalValue", "value")
            ).sorted
          )
        }
      )
    }
  }

  test("missing exported binding suggestion points to a surviving binding") {
    val source = """
package ExportSuggestion
export mian

main = 1
"""
    val (errors, sourceMap) = compileErrors(List(source))
    val unknown = errors.toList
      .collectFirst {
        case error @ PackageError.UnknownExport(
              ExportedName.Binding(name, _),
              pack,
              candidates
            )
            if name.sourceCodeRepr == "mian" &&
              pack == PackageName.parts("ExportSuggestion") =>
          assert(candidates.exists(_._1.sourceCodeRepr == "main"))
          error
      }
      .getOrElse(fail(s"expected unknown exported binding, got: $errors"))
    val message = unknown.message(sourceMap, Colorize.None)
    assert(message.contains("perhaps you meant:"), message)
    assert(message.contains("main:5:8"), message)
  }

  test("shape-failed aliases suppress dependent package inference errors") {
    val testCode = """
package ReproShape

type Bad = Int[Int]
type UsesBad = Bad

enum UsesUsesBad:
  UsesUsesBad(x: UsesBad)
"""

    val (errs, sourceMap) = compileErrors(List(testCode))
    val kindErrors = errs.toList.collect {
      case kie: PackageError.KindInferenceError => kie
    }
    val renderedKindErrors = kindErrors.map(_.message(sourceMap, Colorize.None))
    val hasRootShapeError = kindErrors.exists {
      case PackageError.KindInferenceError(
            _,
            KindFormula.Error.FromShapeError(shapeError),
            _
          ) =>
        shapeError.typeDecl.name.asString == "Bad"
      case _ => false
    }
    val dependentOwners = Set("UsesBad", "UsesUsesBad")

    assert(hasRootShapeError, errs.toList.mkString("\n"))
    assert(
      kindErrors.forall(kie =>
        !dependentOwners(kie.kindError.typeDecl.name.asString)
      ),
      kindErrors.mkString("\n")
    )
    assert(
      renderedKindErrors.exists(_.contains("shape error")),
      renderedKindErrors.mkString("\n")
    )
    assert(
      renderedKindErrors.forall(!_.contains("unknown type")),
      renderedKindErrors.mkString("\n")
    )
  }

  test(
    "variance failures still allow independent lets to report actionable errors"
  ) {
    val testCode =
      """
package ErrorCheck
export main

enum Leaf[a]:
  Leaf(value: a)

enum BindChain[f: * -> *, a: *, b: *]:
  One(fn: a -> f[b])
  Many[c](first: BindChain[f, a, c], last: c -> f[b])

enum Eval[a: +*]:
  Pure(value: Leaf[a])
  FlatMap[b](prev: Leaf[b], chain: BindChain[Eval, b, a])

blocked = Pure(Leaf(1))
other = missing_name
main = other
"""

    val (errs, sourceMap) = compileErrors(List(testCode))
    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")
    val typeMessages = errs.toList.collect {
      case te: PackageError.TypeErrorIn =>
        te.message(sourceMap, Colorize.None)
    }

    assert(
      errs.toList.exists(_.isInstanceOf[PackageError.KindInferenceError]),
      rendered
    )
    assert(
      typeMessages.exists(_.contains("Unknown name `missing_name`.")),
      rendered
    )
    assert(!rendered.contains("Unknown constructor `Pure`"), rendered)
  }

  test("enum type parameter ownership collisions report scopes") {
    val testCode = """
package ErrorCheck

enum Foo[a]:
  Bar[a](get: a)
"""

    evalFail(List(testCode)) {
      case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val message = sce.message(Map.empty, Colorize.None)
        assert(
          message.contains(
            "Foo has intersecting explicit type parameter declarations"
          )
        )
        assert(
          message.contains(
            "All explicit type-parameter groups must have non-intersecting type variable sets"
          )
        )
        assert(
          message.contains(
            "a: enum Foo[a], branch Bar[a]"
          )
        )
        ()
    }
  }

  test("tuples bigger than 32 fail") {
    val testCode = """
package ErrorCheck

z = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10,
  11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
  21, 22, 23, 24, 25, 26, 27, 28, 29, 30,
  31, 32, 33)

"""
    evalFail(List(testCode)) {
      case kie @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val message = kie.message(Map.empty, Colorize.None)
        assert(
          message.contains(
            "invalid tuple size. Found 33, but maximum allowed 32"
          )
        )
        assert(message.contains("[25, 154)"))
        ()
    }

    val testCode1 = """
package ErrorCheck

z = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10,
  11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
  21, 22, 23, 24, 25, 26, 27, 28, 29, 30,
  31, 32)

res = z matches (1, 2, 3, 4, 5, 6, 7, 8, 9, 10,
  11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
  21, 22, 23, 24, 25, 26, 27, 28, 29, 30,
  31, 32, 33)

"""
    evalFail(List(testCode1)) {
      case kie @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val message = kie.message(Map.empty, Colorize.None)
        assert(
          message.contains(
            "invalid tuple size. Found 33, but maximum allowed 32"
          )
        )
        assert(message.contains("[158, 297)"))
        ()
    }
  }

  test("kind errors show the region of the type") {
    val testCode = """
package ErrorCheck

struct Foo[a: -*](get: a)

"""
    evalFail(List(testCode)) {
      case kie @ PackageError.KindInferenceError(_, _, _) =>
        val message = kie.message(Map.empty, Colorize.None)
        assert(message.contains("[21, 46)"))
        assertEquals(testCode.substring(21, 46), "struct Foo[a: -*](get: a)")
        ()
    }
  }

  test("external defs with explicit type parameters exactly match") {
    val testCode = """
package ErrorCheck

external def foo[b](lst: List[a]) -> a

"""
    evalFail(List(testCode)) {
      case kie @ PackageError.SourceConverterErrorsIn(_, _, _) =>
        val message = kie.message(Map.empty, Colorize.None)
        assert(message.contains("[30, 59)"))
        assert(message.contains("[b], not the same as [a]"))
        assertEquals(
          testCode.substring(30, 59),
          "def foo[b](lst: List[a]) -> a"
        )
        ()
    }
  }

  test("test duplicate import error messages") {
    val testCode = List(
      """
package P1
export foo

foo = 1

""",
      """
package P2
export foo

foo = 2
""",
      """
package P3

from P1 import foo
from P2 import foo

main = foo
"""
    )

    evalFail(testCode) { case kie @ PackageError.DuplicatedImport(_, _) =>
      val message = kie.message(Map.empty, Colorize.None)
      assertEquals(
        message,
        "duplicate import in <unknown source> package P3\n\tfrom P1 import foo\n\tfrom P2 import foo\n"
      )
      ()
    }

    // explicit predefs are allowed
    runBosatsuTest(
      List("""
package P

from Bosatsu/Predef import foldl_List

main = Assertion(True, "")
"""),
      "P",
      1
    )
    // explicit predefs renamed are allowed
    runBosatsuTest(
      List("""
package P

from Bosatsu/Predef import foldl_List as fl

res = [].fl(True, (_, _) -> False)

main = Assertion(res, "")
"""),
      "P",
      1
    )
    evalFail(List("""
package P

from Bosatsu/Predef import concat as fl
from Bosatsu/Predef import foldl_List as fl

res = [].fl(True, (_, _) -> False)

main = Assertion(res, "")
    """)) { case kie @ PackageError.DuplicatedImport(_, _) =>
      val message = kie.message(Map.empty, Colorize.None)
      assertEquals(
        message,
        "duplicate import in <unknown source> package P\n\tfrom Bosatsu/Predef import concat as fl\n\tfrom Bosatsu/Predef import foldl_List as fl\n"
      )
      ()
    }
  }

  test(
    "unknown name suggestions prefer local names and include substring matches"
  ) {
    val testCode = List("""
package P1

fofoooooooo = 1

ofof = 2

main = fof
""")

    evalFail(testCode) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("in file: <unknown source>, package P1"))
      assert(message.contains("Unknown name `fof`."))
      assert(
        message.contains(
          "Did you mean one of: local value `fofoooooooo`, local value `ofof`?"
        )
      )
      assert(message.contains("[47, 50)"))
      ()
    }
  }

  test("unknown name suggestions include candidates when one is a substring") {
    val testCode = List("""
package P1

foo = 1

main = xxfoo
""")

    evalFail(testCode) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("Unknown name `xxfoo`."))
      assert(message.contains("Did you mean local value `foo`?"))
      ()
    }
  }

  test("multiple distinct unknown names are reported in one run") {
    val (errs, sourceMap) =
      compileErrors(
        List(
          """
package P

first = missing_a
second = missing_b

main = 1
"""
        )
      )

    val rendered =
      errs.toList.map(_.message(sourceMap, Colorize.None)).mkString("\n")
    assert(rendered.contains("Unknown name `missing_a`."), rendered)
    assert(rendered.contains("Unknown name `missing_b`."), rendered)
  }

  test("unknown export bindable is reported even when name checking fails") {
    val testCode =
      List("""
package ExportCheck
export missing_export

broken = missing_name
main = 1
""")

    evalFail(testCode) { case ue: PackageError.UnknownExport[?] =>
      val message = ue.message(Map.empty, Colorize.None)
      assert(message.contains("unknown export missing_export"), message)
      ()
    }

    evalFail(testCode) { case te: PackageError.TypeErrorIn =>
      val message = te.message(Map.empty, Colorize.None)
      assert(message.contains("Unknown name `missing_name`."), message)
      ()
    }
  }

  test("unused imported bindable is reported even when name checking fails") {
    val (errs, sourceMap) =
      compileErrors(
        List(
          """
package Dep
export foo

foo = 1
""",
          """
package UsesDep

from Dep import foo

broken = missing_name
main = 1
"""
        )
      )

    val messages =
      errs.toList.map(_.message(sourceMap, Colorize.None))
    val all = messages.mkString("\n")
    assert(messages.exists(_.contains("unused import")), all)
    assert(messages.exists(_.contains("from Dep import foo")), all)
    assert(messages.exists(_.contains("Unknown name `missing_name`.")), all)
  }

  test(
    "independent type errors are reported with name errors from blocked lets"
  ) {
    val (errs, sourceMap) =
      compileErrors(
        List(
          """
package MixedErrors

bad = missing_name

x = 1
y = x("bad")

main = 1
"""
        )
      )

    val messages =
      errs.toList.collect { case te: PackageError.TypeErrorIn =>
        te.message(sourceMap, Colorize.None)
      }

    val all = messages.mkString("\n")
    assert(messages.exists(_.contains("Unknown name `missing_name`.")), all)
    assert(messages.exists(_.contains("type error: expected type")), all)
  }

  test("unknown operator suggestions exclude unrelated local operators") {
    val testCode = List("""
package Repro/Issue2

def operator +(a, b): a
def operator *(a, b): a

x = 1 << 2
""")

    evalFail(testCode) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("Unknown name `operator <<`."), message)
      assert(
        message.contains("Bosatsu/Predef::shift_left_Int"),
        message
      )
      assert(!message.contains("local value `operator *`"), message)
      assert(!message.contains("local value `operator +`"), message)
      ()
    }
  }

  test(
    "ambiguous operators point to the second token and show both groupings"
  ) {
    val code = """package Repro/Operators
                 |operator >>= = add
                 |operator <$> = mul
                 |operator + = add
                 |first = 1 >>= 2 <$> 3
                 |main = first + 4   >>=
                 |  5
                 |""".stripMargin
    val (errors, sourceMap) = compileErrors(List(code))
    val namedSource = sourceMap.map { case (pkg, (lm, _)) =>
      pkg -> (lm, "operators.bosatsu")
    }
    val messages = errors.toList.map(_.message(namedSource, Colorize.None))
    assertEquals(messages.length, 2, messages.mkString("\n"))
    val first = messages.head
    assert(first.contains("operators.bosatsu:5:17"), first)
    assert(first.contains("first = 1 >>= 2 <$> 3"), first)
    assert(first.contains("precedence of `>>=` and `<$>` is undefined"), first)
    assert(first.contains("(1 >>= 2) <$> 3"), first)
    assert(first.contains("1 >>= (2 <$> 3)"), first)
    val second = messages.last
    assert(second.contains("operators.bosatsu:6:20"), second)
    assert(second.contains("main = first + 4   >>="), second)
    assert(second.contains("(first + 4) >>= 5"), second)
    assert(second.contains("first + (4 >>= 5)"), second)
  }

  test("unknown operator + with Int literals hints add") {
    val testCode = List("""
package Repro/Issue2

x = 1 + 2
""")

    evalFail(testCode) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("Unknown name `operator +`."), message)
      assert(message.contains("Bosatsu/Predef::add."), message)
      assert(!message.contains("Bosatsu/Predef::add or addf"), message)
      ()
    }
  }

  test("unknown operator + with Float64 literals hints addf") {
    val testCode = List("""
package Repro/Issue2

x = 1.0 + 2.0
""")

    evalFail(testCode) { case kie: PackageError.TypeErrorIn =>
      val message = kie.message(Map.empty, Colorize.None)
      assert(message.contains("Unknown name `operator +`."), message)
      assert(message.contains("Bosatsu/Predef::addf."), message)
      assert(!message.contains("Bosatsu/Predef::add or addf"), message)
      ()
    }
  }

  test(
    "unknown == in the issue's String and Float64 examples hints equality predicates"
  ) {
    val examples = List(
      (
        """
package Repro/EqualityString

main = 1 if "a" == "a" else 0
""",
        "eq_String"
      ),
      (
        """
package Repro/EqualityFloat64

main = 1 if 1.0 == 1.0 else 0
""",
        "eq_Float64"
      )
    )

    examples.foreach { case (source, expectedFunction) =>
      val message = unknownOperatorMessage(source, "==")
      assertEqualityCandidates(message, List(expectedFunction))
      assert(message.contains("Unknown name `operator ==`."), message)
    }
  }

  test(
    "unknown == suggestions follow recognized literal evidence on either side"
  ) {
    final case class Operand(
        name: String,
        literal: Option[String],
        kind: Option[String]
    )

    val operands = List(
      Operand("Int literal", Some("1"), Some("Int")),
      Operand("Float64 literal", Some("1.0"), Some("Float64")),
      Operand("String literal", Some("\"a\""), Some("String")),
      Operand("unannotated parameter", None, None)
    )
    val typeFunctions = List(
      "Int" -> "eq_Int",
      "Float64" -> "eq_Float64",
      "String" -> "eq_String"
    )
    val allEqualityFunctions = typeFunctions.map(_._2)

    for (left <- operands; right <- operands) {
      val leftExpression = left.literal.getOrElse("left")
      val rightExpression = right.literal.getOrElse("right")
      val source = s"""
package Repro/EqualityEvidence

def same(left, right): 1 if $leftExpression == $rightExpression else 0
"""
      val message = unknownOperatorMessage(source, "==")
      val evidencedKinds = typeFunctions.collect {
        case (kind, _)
            if left.kind.contains(kind) || right.kind.contains(kind) =>
          kind
      }
      val expectedFunctions =
        if (evidencedKinds.isEmpty) allEqualityFunctions
        else
          typeFunctions.collect {
            case (kind, fn) if evidencedKinds.contains(kind) => fn
          }

      assert(message.contains("Unknown name `operator ==`."), message)
      assertEqualityCandidates(message, expectedFunctions)
      if (evidencedKinds.isEmpty) assertNoEvidenceEqualityGuidance(message)
      else assert(!message.contains("no built-in equality operator"), message)
    }
  }

  test("unknown == recognizes annotation-wrapped String and Float64 literals") {
    val annotatedLiterals = List(
      ("String", "(\"a\" : String)", "eq_String"),
      ("Float64", "(1.0 : Float64)", "eq_Float64")
    )

    annotatedLiterals.foreach { case (kind, literal, equalityFunction) =>
      List(true, false).foreach { literalOnLeft =>
        val left = if (literalOnLeft) literal else "value"
        val right = if (literalOnLeft) "value" else literal
        val source = s"""
package Repro/AnnotatedEquality

def same(value): 1 if $left == $right else 0
"""
        val message = unknownOperatorMessage(source, "==")
        assertEqualityCandidates(message, List(equalityFunction))
        assert(
          message.contains(s"Unknown name `operator ==`."),
          s"$kind: $message"
        )
      }
    }
  }

  test("operator hints for Int64 literals name the core package") {
    List(
      "+" -> "operator +",
      "==" -> "eq_Int64 as operator ==",
      "%" -> "mod_Int64 as operator %",
      "<" -> "cmp_Int64"
    ).foreach { case (op, name) =>
      val message =
        unknownOperatorMessage(s"package Client\nmain = 42i64 $op 1i64\n", op)
      assert(message.contains(s"from Bosatsu/Num/Int64 import $name"), message)
    }
    List("42i64", "42").foreach { n =>
      val message =
        unknownOperatorMessage(s"package Client\nmain = $n ** $n\n", "**")
      assert(!message.contains("Bosatsu/Num/Int64"), message)
    }
  }

  test(
    "unknown equality hints explain explicit aliases when no call site is available"
  ) {
    val message =
      OperatorHints
        .hint(Identifier.Operator("=="), Region.empty, Nil)
        .getOrElse(fail("expected equality hint without a call site"))

    assertNoEvidenceEqualityGuidance(message)
  }

  test("relational operator hints keep their comparator suggestions") {
    val operators = List("<>", "<", "<=", ">", ">=")
    val expectedComparators =
      "Bosatsu/Predef::cmp_Int, cmp_Float64, or cmp_String"

    operators.foreach { operator =>
      val message =
        OperatorHints
          .hint(Identifier.Operator(operator), Region.empty, Nil)
          .getOrElse(fail(s"expected hint for operator $operator"))

      assert(message.contains(expectedComparators), message)
      assert(!message.contains("eq_"), message)
      assert(!message.contains("built-in equality"), message)
    }
  }

  test("unknown constructor in type errors suggests nearest constructors") {
    val pack = PackageName.parts("P")
    val miss = Identifier.Constructor("JNul")
    val known = Identifier.Constructor("JNull")
    val inferEnv = new rankn.Infer.Env(
      rankn.RefSpace.constRef(0L),
      rankn.RefSpace.constRef(rankn.Infer.Unpacks.empty),
      rankn.RefSpace.constRef(
        scala.collection.immutable.SortedMap
          .empty[rankn.Infer.RetrySite, rankn.Infer.RetryOutcome]
      ),
      Map.empty,
      Map(
        (pack, known) -> (
          Nil,
          Nil,
          Nil,
          rankn.Type.Const
            .Defined(pack, TypeName(Identifier.Constructor("Json")))
        )
      ),
      Map.empty,
      Map.empty
    )
    val err = PackageError.TypeErrorIn(
      rankn.Infer.Error
        .UnknownConstructor((pack, miss), Region(0, 1), inferEnv),
      pack,
      Nil,
      Map.empty,
      Map.empty,
      Set.empty
    )
    val message = err.message(Map.empty, Colorize.None)
    assert(message.contains("Unknown constructor `JNul`."), message)
    assert(message.contains("Did you mean constructor `JNull`?"), message)
  }

  test("repeated unknown constructors are aggregated with occurrence counts") {
    val pack = PackageName.parts("P")
    val miss = Identifier.Constructor("JNul")
    val known = Identifier.Constructor("JNull")
    val inferEnv = new rankn.Infer.Env(
      rankn.RefSpace.constRef(0L),
      rankn.RefSpace.constRef(rankn.Infer.Unpacks.empty),
      rankn.RefSpace.constRef(
        scala.collection.immutable.SortedMap
          .empty[rankn.Infer.RetrySite, rankn.Infer.RetryOutcome]
      ),
      Map.empty,
      Map(
        (pack, known) -> (
          Nil,
          Nil,
          Nil,
          rankn.Type.Const
            .Defined(pack, TypeName(Identifier.Constructor("Json")))
        )
      ),
      Map.empty,
      Map.empty
    )
    val err = PackageError.TypeErrorIn(
      rankn.Infer.Error.Combine(
        rankn.Infer.Error
          .UnknownConstructor((pack, miss), Region(0, 1), inferEnv),
        rankn.Infer.Error
          .UnknownConstructor((pack, miss), Region(2, 3), inferEnv)
      ),
      pack,
      Nil,
      Map.empty,
      Map.empty,
      Set.empty
    )
    val message = err.message(Map.empty, Colorize.None)
    assert(message.contains("Unknown constructor `JNul`."), message)
    assert(
      message.contains("This unknown constructor appears 2 times."),
      message
    )
  }

  test("cross-package arity mismatch shows caller source for both sites") {
    val rightSource =
      """package Right
        |
        |export combine_n
        |
        |def combine_n(inst, value, n):
        |  inst.add(value).add(n)
        |""".stripMargin

    val unrelated = "UNRELATED_MARKER"
    val leftSource =
      s"""package Left
         |
         |from Right import combine_n
         |
         |# $unrelated
         |main = combine_n(1, 2)
         |""".stripMargin

    val (errs, sourceMap) = compileErrors(List(rightSource, leftSource))
    val message =
      errs.toList
        .collectFirst { case te: PackageError.TypeErrorIn =>
          te.message(sourceMap, Colorize.None)
        }
        .getOrElse(fail(s"expected TypeErrorIn, found: ${errs.toList}"))

    assert(message.contains("function with 3 arguments at:"), message)
    assert(
      message.contains("does not match function with 2 arguments at:"),
      message
    )
    assert(message.contains("main = combine_n(1, 2)"), message)
    assert(!message.contains(s"at:\n["), message)
    val markerLines =
      message.linesIterator.filter(_.contains(unrelated)).toList
    assert(markerLines.nonEmpty, message)
    assert(markerLines.forall(!_.contains("^")), message)

    val pointers = message.linesIterator.filter(_.contains("^")).toList
    assert(pointers.length >= 2, message)
    assert(pointers.distinct.length >= 2, message)
  }

  test("constructor arity mismatch reports constructor-specific message") {
    val source =
      """package Repro
        |
        |struct Foo(a: Int, b: Int)
        |
        |x = Foo(1)
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(List(source))
    val message =
      errs.toList
        .collectFirst { case te: PackageError.TypeErrorIn =>
          te.message(sourceMap, Colorize.None)
        }
        .getOrElse(fail(s"expected TypeErrorIn, found: ${errs.toList}"))

    assert(
      message.contains("Foo is a constructor that takes 2 arguments"),
      message
    )
    assert(message.contains("this call passes one argument"), message)
    assert(message.contains("x = Foo(1)"), message)
    assert(!message.contains("does not match function with"), message)
    val pointers = message.linesIterator.filter(_.contains("^")).toList
    assertEquals(pointers.length, 1, message)
  }

  test(
    "inferred imported types from direct dependencies do not require type imports"
  ) {
    val libSrc =
      """package Repro/Issue3/Lib
        |
        |export (P, mk, use)
        |
        |struct P(i: Int)
        |
        |def mk(i): P(i)
        |
        |def use(ps: List[P]) -> Int:
        |  if ps matches []: 0
        |  else: 1
        |""".stripMargin

    val mainSrc =
      """package Repro/Issue3
        |
        |from Repro/Issue3/Lib import mk, use
        |
        |x = use([mk(1), mk(2)])
        |main = x
        |""".stripMargin

    evalTest(List(libSrc, mainSrc), "Repro/Issue3", VInt(1))
  }

  test(
    "explicit type annotations from dependencies still require type imports"
  ) {
    val libSrc =
      """package Repro/Issue3/Lib
        |
        |export (P, mk, use)
        |
        |struct P(i: Int)
        |
        |def mk(i): P(i)
        |
        |def use(ps: List[P]) -> Int:
        |  if ps matches []: 0
        |  else: 1
        |""".stripMargin

    val mainSrc =
      """package Repro/Issue3
        |
        |from Repro/Issue3/Lib import mk, use
        |
        |x = [mk(1), mk(2)]: List[P]
        |""".stripMargin

    evalFail(List(libSrc, mainSrc)) { case pe: PackageError.TypeErrorIn =>
      val message = pe.message(Map.empty, Colorize.None)
      assert(
        message.contains("Use of unimported type") ||
          message.contains("unknown type: P"),
        message
      )
      ()
    }
  }

  test(
    "transitive inferred types still require explicit direct dependencies and deduplicate diagnostics"
  ) {
    val libSrc =
      """package Repro/Issue3/Lib
        |
        |export (P, mk, use)
        |
        |struct P(i: Int)
        |
        |def mk(i): P(i)
        |
        |def use(ps: List[P]) -> Int:
        |  if ps matches []: 0
        |  else: 1
        |""".stripMargin

    val midSrc =
      """package Repro/Issue3/Mid
        |
        |from Repro/Issue3/Lib import mk, use
        |
        |export (mk2, use2)
        |
        |def mk2(i): mk(i)
        |
        |def use2(ps): use(ps)
        |""".stripMargin

    val mainSrc =
      """package Repro/Issue3
        |
        |from Repro/Issue3/Mid import mk2, use2
        |
        |x = use2([mk2(1), mk2(2)])
        |""".stripMargin

    val needle = "Use of unimported type"
    evalFail(List(libSrc, midSrc, mainSrc)) {
      case te: PackageError.TypeErrorIn =>
        val message = te.message(Map.empty, Colorize.None)
        assertEquals(
          message.sliding(needle.length).count(_ == needle),
          1,
          message
        )
        assert(
          message.contains("from Repro/Issue3/Lib import P"),
          message
        )
        ()
    }
  }

  test(
    "unknown constructor in totality diagnostics suggests nearest constructors"
  ) {
    val pack = PackageName.parts("P")
    val known = Identifier.Constructor("JNull")
    val miss = Identifier.Constructor("JNul")
    val jsonDt = rankn.DefinedType[Nothing](
      packageName = pack,
      name = TypeName(Identifier.Constructor("Json")),
      annotatedTypeParams = Nil,
      constructors = List(rankn.ConstructorFn(known, Nil))
    )
    val typeEnv = rankn.TypeEnv.fromDefinitions(List(jsonDt))
    given Region = Region(0, 1)
    val tag = Declaration.Var(Identifier.Name("x"))
    val pat: Pattern[(PackageName, Identifier.Constructor), rankn.Type] =
      Pattern.PositionalStruct((pack, miss), Nil)
    val lit =
      TypedExpr.Literal[Declaration](Lit.Integer(0L), rankn.Type.IntType, tag)
    val matchExpr = TypedExpr.Match(
      lit,
      cats.data.NonEmptyList
        .one(TypedExpr.Branch(pat, None, lit)(using Region(0, 1))),
      tag
    )
    val totalityErr = PackageError.TotalityCheckError(
      pack,
      TotalityCheck.InvalidPattern(
        matchExpr,
        TotalityCheck.UnknownConstructor((pack, miss), pat, typeEnv)
      )
    )
    val message = totalityErr.message(Map.empty, Colorize.None)
    assert(message.contains("Unknown constructor `JNul`."))
    assert(message.contains("Did you mean constructor `JNull`?"))
  }

  test("totality arity mismatch expects the constructor's arity") {
    val pack = PackageName.parts("P")
    val pairCons = Identifier.Constructor("Pair")
    val pairDt = DefinedType[Nothing](
      packageName = pack,
      name = TypeName(Identifier.Constructor("PairT")),
      annotatedTypeParams = Nil,
      constructors = List(
        ConstructorFn(
          pairCons,
          List(
            ConstructorParam(Identifier.Name("a"), RankNType.IntType, None),
            ConstructorParam(Identifier.Name("b"), RankNType.IntType, None)
          )
        )
      )
    )
    val typeEnv = TypeEnv.fromDefinitions(List(pairDt))
    // three arguments for a constructor that takes two
    val pat: Pattern[(PackageName, Identifier.Constructor), RankNType] =
      Pattern.PositionalStruct(
        (pack, pairCons),
        List(Pattern.WildCard, Pattern.WildCard, Pattern.WildCard)
      )
    val err = TotalityCheck(typeEnv).validatePattern(pat) match {
      case Left(
            NonEmptyList(e @ TotalityCheck.ArityMismatch(_, _, _, _, _), Nil)
          ) =>
        e
      case other =>
        fail(s"expected one arity mismatch, found: $other")
    }
    assertEquals((err.expected, err.found), (2, 3))

    given Region = Region(0, 1)
    val tag = Declaration.Var(Identifier.Name("x"))
    val lit =
      TypedExpr.Literal[Declaration](Lit.Integer(0L), RankNType.IntType, tag)
    val matchExpr = TypedExpr.Match(
      lit,
      NonEmptyList.one(TypedExpr.Branch(pat, None, lit)(using Region(0, 1))),
      tag
    )
    val message = PackageError
      .TotalityCheckError(pack, TotalityCheck.InvalidPattern(matchExpr, err))
      .message(Map.empty, Colorize.None)
    assert(
      message.contains("arity mismatch: Pair expected 2 parameters, found 3"),
      message
    )
  }

  test(
    "source converter unknown constructor supports multiple suggestions and context"
  ) {
    val miss = Identifier.Constructor("JBoool")
    val pat = Pattern.PositionalStruct(
      Pattern.StructKind.Named(miss, Pattern.StructKind.Style.TupleLike),
      Pattern.WildCard :: Nil
    )
    val err = SourceConverter.UnknownConstructor(
      miss,
      pat,
      List(
        Identifier.Constructor("JBool"),
        Identifier.Constructor("JBoole"),
        Identifier.Constructor("JBooolX")
      ),
      Region(0, 1)
    )
    val message = err.message
    assert(message.contains("Unknown constructor `JBoool`."))
    assert(message.contains("Nearest constructors in scope:"))
    assert(message.contains(" in"))
  }

  test("source converter unknown constructor can omit suggestions") {
    val miss = Identifier.Constructor("Nope")
    val pat = Pattern.PositionalStruct(
      Pattern.StructKind.Named(miss, Pattern.StructKind.Style.TupleLike),
      Nil
    )
    val err = SourceConverter.UnknownConstructor(miss, pat, Nil, Region(0, 1))
    val message = err.message
    assertEquals(message, "Unknown constructor `Nope`.")
  }

  test("constructor default message for referencing a constructor parameter") {
    evalFail(List("""
package DefaultErr

struct S(a: Int, b: Int = a)

main = S { a: 1 }
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val message = sce.message(Map.empty, Colorize.None)
      assert(
        message.contains(
          "default value for field b in S cannot reference constructor parameter a"
        )
      )
      ()
    }
  }

  test("constructor default message for out-of-scope references") {
    evalFail(List("""
package DefaultErr

struct S(a: Int = later)
later = 1

main = S {}
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val message = sce.message(Map.empty, Colorize.None)
      assert(
        message.contains(
          "default value for field a in S cannot reference later; only imports, earlier top-level values, and earlier defaults are allowed"
        )
      )
      ()
    }
  }

  test("constructor default message for missing explicit type annotation") {
    evalFail(List("""
package DefaultErr

struct S(a = 1)

main = S {}
""")) { case sce @ PackageError.SourceConverterErrorsIn(_, _, _) =>
      val message = sce.message(Map.empty, Colorize.None)
      assert(
        message.contains(
          "default value for field a in S requires an explicit type annotation"
        )
      )
      ()
    }
  }

  test(
    "name suggestion helper handles edge inputs and low-confidence candidates"
  ) {
    val zeroCount = NameSuggestion.nearest(
      Identifier.Name("abc"),
      List(NameSuggestion.Candidate(Identifier.Name("abcd"), "x")),
      0
    )
    assertEquals(zeroCount, Nil)

    val emptyQuery = NameSuggestion.nearest(
      Identifier.Name(""),
      List(NameSuggestion.Candidate(Identifier.Name("abcd"), "x")),
      3
    )
    assertEquals(emptyQuery, Nil)

    val emptyCandidate = NameSuggestion.nearest(
      Identifier.Name("abcd"),
      List(NameSuggestion.Candidate(Identifier.Name(""), "x")),
      3
    )
    assertEquals(emptyCandidate, Nil)

    val lowConfidence = NameSuggestion.nearest(
      Identifier.Name("abcdef"),
      List(NameSuggestion.Candidate(Identifier.Name("uvwxyz"), "x")),
      3
    )
    assertEquals(lowConfidence, Nil)
  }

  test(
    "name suggestion fallback heuristic catches close edits without shared prefixes"
  ) {
    val suggestions = NameSuggestion.nearest(
      Identifier.Name("abbbbbbb"),
      List(
        NameSuggestion.Candidate(Identifier.Name("axbbbbbb"), "fallback-hit")
      ),
      3
    )
    assertEquals(suggestions.map(_.value), List("fallback-hit"))
  }

  test("name suggestion deduplicates names and keeps strongest scope match") {
    val suggestions = NameSuggestion.nearest(
      Identifier.Name("computd"),
      List(
        NameSuggestion.Candidate(
          Identifier.Name("computed"),
          "imported",
          NameSuggestion.ScopePriority.Imported
        ),
        NameSuggestion.Candidate(
          Identifier.Name("computed"),
          "local",
          NameSuggestion.ScopePriority.Local
        )
      ),
      3
    )
    assertEquals(suggestions.map(_.value), List("local"))
  }

  test("exposes mismatch message shows declared source context and sections") {
    val dep =
      """package Dep/Api
        |export Dep()
        |
        |struct Dep
        |""".stripMargin

    val bad =
      """package App/Main
        |from Dep/Api import Dep
        |export Wrapped()
        |exposes Dep/Wrong
        |
        |struct Wrapped(value: Dep)
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(List(dep, bad))
    val mismatch =
      errs.toList
        .collectFirst { case e: PackageError.ExposesMismatch => e }
        .getOrElse(fail(s"missing exposes mismatch error: $errs"))

    val msg = mismatch.message(sourceMap, Colorize.None)
    assert(
      msg.contains("declared `exposes` does not match the exported API."),
      msg
    )
    assert(msg.contains("declared here:\n"), msg)
    assert(msg.contains("exposes Dep/Wrong"), msg)
    assert(msg.contains("canonical fix:\n    exposes Dep/Api."), msg)
    assert(msg.contains("missing declarations:\n"), msg)
    assert(msg.contains("Dep/Api escapes via export `Wrapped()`"), msg)
    assert(msg.contains("extra declarations:\n    Dep/Wrong"), msg)
    assert(!msg.contains("\nactual:"), msg)
    assert(!msg.contains("\ndeclared: "), msg)
  }

  test("exposes mismatch canonical fix uses parens for multiple packages") {
    val pack = PackageName.parts("App", "Main")
    val depOne = PackageName.parts("Dep", "One")
    val depTwo = PackageName.parts("Dep", "Two")
    val source =
      """package App/Main
        |export Wrapped()
        |exposes Dep/One
        |
        |struct Wrapped
        |""".stripMargin

    val msg =
      PackageError
        .ExposesMismatch(
          pack,
          declared = depOne :: Nil,
          actual = List(depOne, depTwo),
          missingCauses = Map(depTwo -> NonEmptyList.one("Wrapped()"))
        )
        .message(Map(pack -> (LocationMap(source), "<test>")), Colorize.None)

    assert(msg.contains("declared here:\n"), msg)
    assert(msg.contains("exposes Dep/One"), msg)
    assert(msg.contains("canonical fix:\n    exposes (Dep/One, Dep/Two)."), msg)
  }

  test("duplicate exposes message lists both declarations") {
    val bad =
      """package App/Main
        |export main
        |exposes Dep/One
        |exposes ()
        |
        |main = 1
        |""".stripMargin

    val (errs, sourceMap) = compileErrors(List(bad))
    val duplicate =
      errs.toList
        .collectFirst { case e: PackageError.DuplicateExposes => e }
        .getOrElse(fail(s"missing duplicate exposes error: $errs"))

    val msg = duplicate.message(sourceMap, Colorize.None)
    assert(msg.contains("at most one `exposes` declaration is allowed"), msg)
    assert(msg.contains("exposes Dep/One"), msg)
    assert(!msg.contains("exposes ()"), msg)
  }

  // No program is known to make inference fail this way: it is the guard
  // on a branch in Infer's packBranches. So the error is made by hand here.
  // The program it is about may be fine, so the message has to say where
  // the branch is and how the match can be written to avoid it.
  test(
    "a branch whose pack can't be built says where it is and how to rewrite it"
  ) {
    val pack = PackageName.parts("A")
    val src = """package A

struct Box[a](get: a)

def use(b: Bool) -> exists c. Box[(c, c -> Int)]:
  Box(
    match b:
      case True: (1, (x: Int) -> x)
      case False: ("a", (_: String) -> 2))
"""
    val branch = "(1, (x: Int) -> x)"
    val start = src.indexOf(branch)
    val err = PackageError.TypeErrorIn(
      rankn.Infer.Error.BranchNotAtCheckedType(
        rankn.Type.IntType,
        rankn.Type.StrType,
        Region(start, start + branch.length)
      ),
      pack,
      Nil,
      Map.empty,
      Map.empty,
      Set.empty
    )
    val msg =
      err.message(Map(pack -> (LocationMap(src), "A.bosatsu")), Colorize.None)
    // the file, line and column of the branch, and the branch itself
    assert(msg.contains("in file: A.bosatsu:8:18, package A"), msg)
    assert(msg.contains("case True: (1, (x: Int) -> x)"), msg)
    assert(
      msg.contains("compiler bug: this branch of a match has the type"),
      msg
    )
    assert(msg.contains("Please report this."), msg)
    assert(msg.contains("Rewriting the code may avoid it"), msg)
    assert(msg.contains("x: exists a. ... = match ..."), msg)
  }

}
