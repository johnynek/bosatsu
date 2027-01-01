package dev.bosatsu.codegen.python

import dev.bosatsu.matchless.FromTypedExpr
import dev.bosatsu.matchless.Syntax.ml
import dev.bosatsu.matchless
import cats.data.NonEmptyList
import dev.bosatsu.Generators.bindIdentGen
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  LocationMap,
  Package,
  PackageMap,
  PackageName,
  Par,
  Parser,
  Predef,
  TestUtils
}
import dev.bosatsu.codegen.CompilationNamespace
import dev.bosatsu.graph.Toposort
import org.scalacheck.Prop.forAll

class PythonGenTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    // PropertyCheckConfiguration(minSuccessful = 50000)
    super.scalaCheckTestParameters.withMinSuccessfulTests(5000)
  // PropertyCheckConfiguration(minSuccessful = 500)

  val PythonName = "[_A-Za-z][_A-Za-z0-9]*".r.pattern
  private val float64Pack =
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
  private val int64Pack =
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu")

  private def normalizeGeneratedTemps(code: String): String = {
    val tempName = "___[A-Za-z]\\d+".r
    val mapping = scala.collection.mutable.LinkedHashMap.empty[String, String]
    var next = 0
    tempName.replaceAllIn(
      code,
      m =>
        mapping.getOrElseUpdate(
          m.matched.nn, {
            val nm = s"___v$next"
            next = next + 1
            nm
          }
      )
    )
  }

  private def extractPythonDef(code: String, name: String): String = {
    val start = code.indexOf(s"def $name(")
    assert(start >= 0, code)
    val end = code.indexOf("\n\n", start)
    if (end >= 0) code.slice(start, end) else code.drop(start)
  }

  private def deadPythonTemps(code: String): Set[String] = {
    val assignRe = raw"^\s*(___v\d+)\s*=".r
    val names =
      code.linesIterator
        .flatMap(line => assignRe.findFirstMatchIn(line).map(_.group(1).nn))
        .toSet

    def lineReads(name: String, line: String): Boolean = {
      val trimmed = line.trim
      if (trimmed.startsWith(s"$name =")) {
        val eqIdx = line.indexOf('=')
        (eqIdx >= 0) && line.substring(eqIdx + 1).contains(name)
      } else line.contains(name)
    }

    names.filterNot(name => code.linesIterator.exists(lineReads(name, _)))
  }

  private def typeCheckPackage(src: String): PackageMap.Typed[Any] =
    typeCheckPackage(src, Nil, CompileOptions.Default)

  private def typeCheckPackage(
      src: String,
      ifaces: List[Package.Interface]
  ): PackageMap.Typed[Any] =
    typeCheckPackage(src, ifaces, CompileOptions.Default)

  private def typeCheckPackage(
      src: String,
      ifaces: List[Package.Interface],
      options: CompileOptions
  ): PackageMap.Typed[Any] = {
    val pack = Parser.unsafeParse(Package.parser, src)
    val nel = NonEmptyList.one((("test", LocationMap(src)), pack))
    Par.noParallelism {
      PackageMap
        .typeCheckParsed(nel, ifaces, "<predef>", options)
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

  test("all escapes are valid python identifiers") {
    forAll(bindIdentGen) { b =>
      val str = PythonGen.escape(b).name

      assert(
        PythonName.matcher(str).matches(),
        s"escaped: ${b.sourceCodeRepr} to $str"
      )
    }
  }

  test("top-level names that are Python keywords or builtins are escaped") {
    // a top-level `int` would shadow the builtin int(...) that generated
    // code calls in the same module
    List("int", "float", "pow", "divmod", "list", "lambda", "nonlocal", "async")
      .foreach { n =>
        val escaped = PythonGen.escape(Identifier.Name(n)).name
        assertNotEquals(escaped, n)
        assert(PythonName.matcher(escaped).matches(), escaped)
      }
    assertEquals(PythonGen.escape(Identifier.Name("integer")).name, "integer")
  }

  test("we can parse an example externals file") {
    val extstr = """
      { IO: { foo: bar.baz, quux: quux.quux_impl }, Bop: { foo: collections.queue } }
    """
    assertEquals(
      PythonGen.externalParser.parseAll(extstr).map(_ => ()),
      Right(())
    )
  }

  test("we can parse an example evals file") {
    val str = """
      {
        IO::IO: IOPy.run_io,
        Build/Foo::Bar: BuildImpl.run_build,
      }
    """
    assertEquals(
      PythonGen.evaluatorParser.parseAll(str).map(_ => ()),
      Right(())
    )
  }

  test("top-level lets around lambda avoid closure tuples") {
    val src =
      """|enum Nat:
         |  Zero
         |  Succ(pred: Nat)
         |
         |def count_chars(s):
         |  def loop(s, acc: Nat):
         |    loop s:
         |      case "": acc
         |      case "$.{_}${tail}": loop(tail, Succ(acc))
         |
         |  loop(s, Zero)
         |""".stripMargin

    TestUtils.checkPackageMap(src) { pm =>
      Par.withEC {
        val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
        val doc = rendered(())(TestUtils.testPackage)._2
        val code = doc.render(120)

        val expected =
          "\n\n" +
            """def count_chars(___bs0):
    ___a4 = ___bs0
    ___a6 = 0
    ___a1 = 1
    ___t1 = True
    while ___t1:
        if ___a4 == u"":
            ___a1 = 0
            ___a2 = ___a6
        else:
            ___a4 = ___a4[1:]
            ___a6 = ___a6 + 1
        ___t1 = ___a1 == 1
    return ___a2"""
        assertEquals(
          normalizeGeneratedTemps(code),
          normalizeGeneratedTemps(expected)
        )
      }
    }
  }

  test("identity definitions and first-class constructors share one Python function") {
    TestUtils.checkPackageMap("""
      |struct Box(value: Int)
      |def keep(x: Int): x
      |def same(other: Int): other
      |wrap = Box
      |main = (keep, same, wrap, Box)
      |""".stripMargin) { pm =>
      Par.withEC {
        val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
        val code = rendered(())(TestUtils.testPackage)._2.render(120)
        val targets = List("keep", "same", "wrap").map { name =>
          val prefix = s"$name = "
          code.linesIterator.find(_.startsWith(prefix))
            .getOrElse(fail(code)).stripPrefix(prefix)
        }
        assertEquals(targets.distinct.size, 1, code)
        val shared = targets.head
        val predef = rendered(())(PackageName.PredefName)._2.render(120)
        assert(shared.endsWith(".___identity"), code)
        assertEquals(predef.linesIterator.count(_.startsWith("def ___identity(")), 1)
        assert(code.contains(s"main = ($shared, $shared, $shared, $shared)"), code)
      }
    }
  }

  test("standalone Python output shares an identity without importing Predef") {
    TestUtils.checkPackageMap("""
      |struct Box(value: Int)
      |def keep(x: Int): x
      |wrap = Box
      |""".stripMargin) { pm =>
      val pack = TestUtils.testPackage
      val standalone = PackageMap.fromIterable(List(pm.toMap(pack)))
      Par.withEC {
        val rendered = PythonGen.renderSource(standalone, Map.empty, Map.empty)
        val code = rendered(())(pack)._2.render(120)
        val helper = code.linesIterator.find(_.startsWith("keep = "))
          .getOrElse(fail(code)).stripPrefix("keep = ")
        assert(code.contains(s"wrap = $helper"), code)
        assertEquals(code.linesIterator.count(_.startsWith(s"def $helper(")), 1, code)
        assert(!code.contains("import "), code)
      }
    }
  }

  test("guarded middle list search lowers to a scan loop in Python") {
    val pm = typeCheckPackage("""package Test

def has_two(xs):
  xs matches [*_, x, *_] if x matches 2

main = has_two
""")
    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(TestUtils.testPackage)._2
      val code = doc.render(120)
      val hasTwo = normalizeGeneratedTemps(extractPythonDef(code, "has_two"))
      assert(hasTwo.contains("while ___v4:"), hasTwo)
      assert(hasTwo.contains("if ___v2[1] == 2:"), hasTwo)
      assert(hasTwo.contains("elif ___v3[0] == 1:"), hasTwo)
      assert(hasTwo.contains("___v3 = ___v3[2]"), hasTwo)

      val whileIdx = hasTwo.indexOf("while ___v4:")
      val guardIdx = hasTwo.indexOf("if ___v2[1] == 2:")
      val advanceIdx = hasTwo.indexOf("___v3 = ___v3[2]")

      assert(whileIdx >= 0, hasTwo)
      assert(guardIdx > whileIdx, hasTwo)
      assert(advanceIdx > guardIdx, hasTwo)
      assertEquals(deadPythonTemps(hasTwo), Set.empty, hasTwo)
    }
  }

  test("numeric comparison observations lower to direct Python comparisons") {
    val pm = typeCheckPackages(
      List(
        float64Pack,
        int64Pack,
        """package Test
          |
          |from Bosatsu/Num/Int64 import eq_Int64, cmp_Int64, float64_bits_to_Int64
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
          |def match_i64(x):
          |  x matches 0x8000_0000_0000_0000i64
          |
          |def same_i64(x, y):
          |  1 if eq_Int64(x, y) else 0
          |
          |def gte_i64(x, y):
          |  cmp_Int64(x, y) matches GT | EQ
          |
          |def has_bits_of_inf(x):
          |  eq_Int64(x, float64_bits_to_Int64(∞))
          |
          |main = (
          |  lte_zero,
          |  gte,
          |  neq,
          |  same_float,
          |  neq_float,
          |  match_i64,
          |  same_i64,
          |  gte_i64,
          |  has_bits_of_inf,
          |)
          |""".stripMargin
      )
    )

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(PackageName.parse("Test").get)._2
      val code = doc.render(120)

      val lteZero = normalizeGeneratedTemps(extractPythonDef(code, "lte_zero"))
      assert(
        lteZero.contains("return not (0 < ___") || lteZero.contains(" <= 0"),
        lteZero
      )
      assert(!lteZero.contains("cmp_Int"), lteZero)

      val gte = normalizeGeneratedTemps(extractPythonDef(code, "gte"))
      assert(
        gte.contains("return not (___") || gte.contains(" >= ___"),
        gte
      )
      assert(!gte.contains("cmp_Int"), gte)

      val neq = normalizeGeneratedTemps(extractPythonDef(code, "neq"))
      assert(
        neq.contains(" != ___") || neq.contains("return not (___"),
        neq
      )
      assert(!neq.contains("cmp_Int"), neq)

      val sameFloat =
        normalizeGeneratedTemps(extractPythonDef(code, "same_float"))
      assert(sameFloat.contains("isnan"), sameFloat)
      assert(sameFloat.contains("== 1") || sameFloat.contains(" else "), sameFloat)
      assert(!sameFloat.contains("eq_Float64"), sameFloat)
      assert(!sameFloat.contains("cmp_Float64"), sameFloat)

      val neqFloat =
        normalizeGeneratedTemps(extractPythonDef(code, "neq_float"))
      assert(neqFloat.contains("isnan"), neqFloat)
      assert(!neqFloat.contains("cmp_Float64"), neqFloat)

      val matchI64 = normalizeGeneratedTemps(extractPythonDef(code, "match_i64"))
      // The value is unboxed and the literal is the number itself.
      assert(matchI64.contains("== -9223372036854775808"), matchI64)
      assertEquals("int64_to_Int".r.findAllIn(matchI64).length, 1, matchI64)
      assert(!matchI64.contains("int_low_bits_to_Int64"), matchI64)

      val sameI64 = normalizeGeneratedTemps(extractPythonDef(code, "same_i64"))
      assert(sameI64.contains("int64_to_Int"), sameI64)
      assert(sameI64.contains("=="), sameI64)
      assert(!sameI64.contains("eq_Int64"), sameI64)

      val gteI64 = normalizeGeneratedTemps(extractPythonDef(code, "gte_i64"))
      assert(gteI64.contains("int64_to_Int"), gteI64)
      assert(
        gteI64.contains(">=") || gteI64.contains("return not ("),
        gteI64
      )
      assert(!gteI64.contains("cmp_Int64"), gteI64)

      // The bits of a Float64 literal are an Int64 literal when the
      // comparison is lowered, so they are compared as that number.
      val bitsOfInf =
        normalizeGeneratedTemps(extractPythonDef(code, "has_bits_of_inf"))
      assert(bitsOfInf.contains("== 9218868437227405312"), bitsOfInf)
      assert(!bitsOfInf.contains("float64_bits_to_Int64"), bitsOfInf)
      assert(!bitsOfInf.contains("int_low_bits_to_Int64"), bitsOfInf)
    }
  }

  // Generated names of Bosatsu parameters, without their numbers.
  private def plainParams(code: String): String =
    "___b([A-Za-z_]+?)\\d+".r.replaceAllIn(code, m => m.group(1).nn)

  test("an expansion that writes an argument twice evaluates it once in Python") {
    val pm = typeCheckPackages(
      List(
        float64Pack,
        int64Pack,
        """package Test
          |
          |from Bosatsu/Num/Float64 import float64_to_String, int_to_Float64
          |
          |# Recursive, so it is not inlined: the call stays a call.
          |def slow(cfgs: List[Int]) -> Int:
          |  recur cfgs:
          |    case []: 0
          |    case [h, *t]: slow(t).add(h)
          |
          |def ord(c: Comparison) -> Int:
          |  match c:
          |    case LT: -1
          |    case EQ: 0
          |    case GT: 1
          |
          |def cmp_slow(a: List[Int], b: List[Int]) -> Comparison:
          |  cmp_Int(slow(a), slow(b))
          |
          |# The inner comparison is an argument of the outer one.
          |def nested(a: List[Int], b: List[Int], c: List[Int]) -> Comparison:
          |  cmp_Int(ord(cmp_Int(slow(a), slow(b))), slow(c))
          |
          |def div_slow(a: List[Int], b: List[Int]) -> Int:
          |  slow(a).div(slow(b))
          |
          |def mod_slow(a: List[Int], b: List[Int]) -> Int:
          |  slow(a).mod_Int(slow(b))
          |
          |def divmod_slow(a: List[Int], b: List[Int]) -> (Int, Int):
          |  divmod(slow(a), slow(b))
          |
          |def trace_slow(a: List[Int]) -> Int:
          |  trace("x", slow(a))
          |
          |# Each conversion is an argument of the comparison.
          |def cmpf_slow(a: List[Int], b: List[Int]) -> Comparison:
          |  cmp_Float64(int_to_Float64(slow(a)), int_to_Float64(slow(b)))
          |
          |def show_slow(a: List[Int]) -> String:
          |  float64_to_String(int_to_Float64(slow(a)))
          |
          |def add_slow(a: List[Int], b: List[Int]) -> Int:
          |  slow(a).add(slow(b))
          |
          |def div_by(a: List[Int], n: Int) -> Int:
          |  slow(a).div(n)
          |
          |def cmp_fields(p: (Int, Int)) -> Comparison:
          |  (a, b) = p
          |  cmp_Int(a, b)
          |
          |def first(p: (a, b)) -> a:
          |  (a, _) = p
          |  a
          |
          |# Once `first` is inlined the argument is a field read of a field read.
          |def cmp_nested(p: ((Int, Int), Int), q: Int) -> Comparison:
          |  cmp_Int(first(first(p)), q)
          |
          |def cmp_sum(a: Int, b: Int, c: Int) -> Comparison:
          |  cmp_Int(a.mul(b).add(1), c)
          |
          |def trace_none(msg: String) -> Option[Int]:
          |  trace(msg, None)
          |
          |# Each argument prints when it is evaluated.
          |def div_traced(a: List[Int], b: List[Int]) -> Int:
          |  div(trace("dividend", slow(a)), trace("divisor", slow(b)))
          |
          |def partition_traced(s: String, a: List[Int]) -> Option[(String, String)]:
          |  partition_String(trace("string", s), trace("separator", int_to_String(slow(a))))
          |
          |def rpartition_traced(s: String, a: List[Int]) -> Option[(String, String)]:
          |  rpartition_String(trace("string", s), trace("separator", int_to_String(slow(a))))
          |
          |main = (
          |  cmp_slow, nested, div_slow, mod_slow, divmod_slow, trace_slow,
          |  cmpf_slow, show_slow, add_slow, div_by, cmp_fields, cmp_nested,
          |  cmp_sum, trace_none, div_traced, partition_traced, rpartition_traced,
          |)
          |""".stripMargin
      )
    )

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val code = rendered(())(PackageName.parts("Test"))._2.render(120)
      def body(name: String): String =
        plainParams(normalizeGeneratedTemps(extractPythonDef(code, name)))
      def callsOfSlow(name: String): Int =
        "\\bslow\\(".r.findAllIn(body(name)).length

      // one call for each argument
      List(
        "cmp_slow" -> 2,
        "nested" -> 3,
        "div_slow" -> 2,
        "mod_slow" -> 2,
        "divmod_slow" -> 2,
        "trace_slow" -> 1,
        "cmpf_slow" -> 2,
        "show_slow" -> 1
      ).foreach { case (name, calls) =>
        assertEquals(callsOfSlow(name), calls, body(name))
      }

      assertEquals(
        body("cmp_slow"),
        """def cmp_slow(a, b):
          |    ___v0 = slow(a)
          |    ___v1 = slow(b)
          |    return 0 if ___v0 < ___v1 else 1 if ___v0 == ___v1 else 2""".stripMargin
      )
      // Only the divisor is written twice, and it is tested first.
      assertEquals(
        body("div_slow"),
        """def div_slow(a, b):
          |    ___v0 = slow(b)
          |    return slow(a) // ___v0 if ___v0 else 0""".stripMargin
      )

      // So is arithmetic with more than one operator. (Code's copy
      // propagation, which runs later, copies one operator on names back to
      // each use, as it does for every assignment.)
      assertEquals(
        body("cmp_sum"),
        """def cmp_sum(a, b, c):
          |    ___v0 = 1 + (a * b)
          |    return 0 if ___v0 < c else 1 if ___v0 == c else 2""".stripMargin
      )

      // The statements of the first argument run first, also where only
      // the second argument is assigned: a trace prints in argument order.
      assertEquals(
        body("div_traced"),
        """def div_traced(a, b):
          |    ___v0 = slow(a)
          |    print(u"dividend", ___v0)
          |    ___v1 = slow(b)
          |    print(u"divisor", ___v1)
          |    return ___v0 // ___v1 if ___v1 else 0""".stripMargin
      )
      List("partition_traced", "rpartition_traced").foreach { name =>
        val code = body(name)
        val string = code.indexOf("print(u\"string\"")
        val separator = code.indexOf("print(u\"separator\"")
        assert((0 <= string) && (string < separator), code)
      }

      // An argument written once, and one that is a name, a field read or
      // a constructor without fields, is left where it was.
      assertEquals(
        body("add_slow"),
        """def add_slow(a, b):
          |    return slow(a) + slow(b)""".stripMargin
      )
      assertEquals(
        body("div_by"),
        """def div_by(a, n):
          |    return slow(a) // n if n else 0""".stripMargin
      )
      assertEquals(
        body("cmp_fields"),
        """def cmp_fields(p):
          |    return 0 if p[0] < p[1] else 1 if p[0] == p[1] else 2""".stripMargin
      )
      assertEquals(
        body("cmp_nested"),
        """def cmp_nested(p, q):
          |    return 0 if p[0][0] < q else 1 if p[0][0] == q else 2""".stripMargin
      )
      assertEquals(
        body("trace_none"),
        """def trace_none(msg):
          |    print(msg, (0,))
          |    return (0,)""".stripMargin
      )
    }
  }

  test("a captured lambda reads the outer x before its let shadows x") {
    // Leave shadowing in the typed source for Matchless to resolve. Return
    // the closure too, so inlining the call cannot remove its factory.
    val pm = typeCheckPackage(
      """package Test
        |export (main)
        |def main(x: Int -> Int):
        |  x = (
        |    p = x(1)
        |    flag = 42
        |    y -> (x(9) if flag matches 42 else add(p, y))
        |  )
        |  (x(2), x)
        |""".stripMargin,
      Nil,
      CompileOptions.NoOptimize
    )

    Par.noParallelism {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val code = rendered(())(TestUtils.testPackage)._2.render(120)
      val main = extractPythonDef(code, "main")
      // After folding flag the factory takes just the outer x. Match the
      // actual parameter name so renumbering temporaries is harmless.
      val arg = """def main\((\w+)\):""".r
        .findFirstMatchIn(main)
        .map(_.group(1).nn)
        .getOrElse(fail(main))
      val call = raw"""___h\d+\($arg\)""".r
      assert(call.findFirstIn(main).nonEmpty, main)
    }
  }

  test("loop-created closures freeze captures through a factory in Python") {
    val pm = typeCheckPackage("""package Test

def mk():
  [_ -> i for i in range(3)]

main = mk
""")

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(TestUtils.testPackage)._2
      val code = doc.render(120)
      val mk = normalizeGeneratedTemps(extractPythonDef(code, "mk"))
      val factories = """def (___v\d+)\(___v\d+\):""".r.findAllMatchIn(mk)
        .map(_.group(1).nn)
        .toList
      // The closure must capture the head read on this iteration, even
      // when inlining chooses a different name for the loop variable.
      val head = """(\w+) = ___v\d+\[1\]""".r.findFirstMatchIn(mk)
        .map(_.group(1).nn)
        .getOrElse(fail(mk))

      assert(mk.contains("while ___v"), mk)
      assertEquals(factories.size, 1, mk)
      assert(mk.contains("return lambda ___"), mk)
      assert(mk.contains(s"${factories.head}($head)"), mk)
    }
  }

  test("ProgTest exports generate unittest wrappers in Python") {
    val predefIface = Package.interfaceOf(PackageMap.predefCompiled)

    val progPm = typeCheckPackage(
      """package Bosatsu/Prog
        |
        |export Prog(), ProgTest(), pure
        |
        |enum Prog[e, a]:
        |  Pure(get: a)
        |
        |def pure[a](a: a) -> forall e. Prog[e, a]:
        |  Pure(a)
        |
        |struct ProgTest(test_fn: List[String] -> Prog[String, Test])
        |""".stripMargin,
      predefIface :: Nil
    )
    val progIface =
      Package.interfaceOf(progPm.toMap(PackageName.parts("Bosatsu", "Prog")))

    val rootPm = typeCheckPackage(
      """package Root/Main
        |
        |from Bosatsu/Prog import ProgTest, pure
        |
        |tests = ProgTest(_ -> pure(Assertion(True, "ok")))
        |""".stripMargin,
      predefIface :: progIface :: Nil
    )

    val pm =
      (PackageMap.empty + PackageMap.predefInferred) ++
        progPm.toMap.values ++
        rootPm.toMap.values

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(PackageName.parts("Root", "Main"))._2
      val code = doc.render(120)

      assert(code.contains("class BosatsuTests("), code)
      assert(code.contains(".TestCase):"), code)
      assert(code.contains("def test_all(self):"), code)
      assert(code.contains("run_test(tests)"), code)
    }
  }

  test("Array Int64 helpers lower to direct Python loops") {
    val int64Pm = typeCheckPackage(
      """package Bosatsu/Num/Int64
        |
        |export Int64
        |
        |external type Int64
        |""".stripMargin
    )
    val int64Iface =
      Package.interfaceOf(int64Pm.toMap(PackageName.parts("Bosatsu", "Num", "Int64")))

    val arrayPm = typeCheckPackage(
      """package Bosatsu/Array
        |
        |from Bosatsu/Num/Int64 import Int64
        |
        |export Array, foldl_with_index_Array, get_map_Array, map_with_index_Array, length_Array, tabulate_Array, zip_sumf_Array
        |exposes Bosatsu/Num/Int64
        |
        |external type Array[a: +*]
        |external def foldl_with_index_Array[a, b](ary: Array[a], init: b, fn: (b, a, Int64) -> b) -> b
        |external def get_map_Array[a, b](ary: Array[a], idx: Int64, default: Int64 -> b, fn: a -> b) -> b
        |external def map_with_index_Array[a, b](ary: Array[a], fn: (a, Int64) -> b) -> Array[b]
        |external def length_Array[a](ary: Array[a]) -> Int64
        |external def tabulate_Array[a](n: Int64, fn: Int64 -> a) -> Array[a]
        |external def zip_sumf_Array[a, b](left: Array[a], right: Array[b], fn: (a, b) -> Float64) -> Float64
        |""".stripMargin,
      int64Iface :: Nil
    )
    val arrayIface =
      Package.interfaceOf(
        arrayPm.toMap(PackageName.parts("Bosatsu", "Array"))
      )

    val rootPm = typeCheckPackage(
      """package Test
        |
        |from Bosatsu/Array import (
        |  Array,
        |  foldl_with_index_Array,
        |  get_map_Array,
        |  map_with_index_Array,
        |  length_Array,
        |  tabulate_Array,
        |  zip_sumf_Array,
        |)
        |from Bosatsu/Num/Int64 import Int64
        |
        |def build(n: Int64):
        |  tabulate_Array(n, _ -> 0)
        |
        |def miss(xs: Array[Int], idx: Int64):
        |  get_map_Array(xs, idx, _ -> 0, x -> x)
        |
        |def size_only(xs: Array[Int]):
        |  length_Array(xs)
        |
        |def indexed(xs: Array[Int]):
        |  foldl_with_index_Array(xs, 0, (acc, _, _) -> acc)
        |
        |def mapped(xs: Array[Int]):
        |  map_with_index_Array(xs, (x, _) -> x)
        |
        |def float_ops(xs: Array[Float64], ys: Array[Float64]):
        |  (zip_sumf_Array(xs, xs, (x, _) -> x), zip_sumf_Array(xs, ys, mulf))
        |
        |main = (build, miss, size_only, indexed, mapped, float_ops)
        |""".stripMargin,
      List(arrayIface, int64Iface)
    )

    val pm =
      (PackageMap.empty + PackageMap.predefInferred) ++
        int64Pm.toMap.values ++
        arrayPm.toMap.values ++
        rootPm.toMap.values

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(PackageName.parts("Test"))._2
      val code = doc.render(120)

      val build = normalizeGeneratedTemps(extractPythonDef(code, "build"))
      val miss = normalizeGeneratedTemps(extractPythonDef(code, "miss"))
      val normalizedCode = normalizeGeneratedTemps(code)
      val indexed = normalizeGeneratedTemps(extractPythonDef(code, "indexed"))
      val mapped = normalizeGeneratedTemps(extractPythonDef(code, "mapped"))
      val floatOps = normalizeGeneratedTemps(extractPythonDef(code, "float_ops"))

      // A Python tuple has no 32-bit length limit, so the size is not capped.
      assert(!build.contains("2147483647"), build)
      assert(build.contains("while ___v"), build)
      assert(normalizedCode.contains("int64_to_Int"), normalizedCode)
      assert(normalizedCode.contains("int_low_bits_to_Int64"), normalizedCode)
      assert(indexed.contains("___bxs1[2]"), indexed)
      assert(indexed.contains("while ___v"), indexed)
      assert(mapped.contains("tuple(___v"), mapped)
      assert(miss.contains("return (lambda"), miss)
      assert(miss.contains("(___bidx0)"), miss)
      assert(
        floatOps.contains("___v4 = ___v4 + ___v0[___v1 + ___v3]"),
        floatOps
      )
      assert(
        floatOps.contains(
          "___v12 = ___v12 + (___v6[___v7 + ___v11] * ___v8[___v9 + ___v11])"
        ),
        floatOps
      )
      assert(floatOps.contains("return (___v5, ___v13)"), floatOps)
      assertEquals(deadPythonTemps(build), Set.empty, build)
      assertEquals(deadPythonTemps(indexed), Set.empty, indexed)
      assertEquals(deadPythonTemps(mapped), Set.empty, mapped)
      assertEquals(deadPythonTemps(floatOps), Set.empty, floatOps)
    }
  }

  test("segmented end-anchored list search lowers to one suffix-positioning loop in Python") {
    val pm = typeCheckPackage("""package Test

def find_before_one(xs):
  match xs:
    case [*_, x, *_, 1]: x
    case _: 0

main = find_before_one
""")
    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(TestUtils.testPackage)._2
      val code = doc.render(120)
      val findBeforeOne = normalizeGeneratedTemps(extractPythonDef(code, "find_before_one"))
      val whileCount = "while ___v".r.findAllMatchIn(findBeforeOne).length

      assertEquals(whileCount, 2, findBeforeOne)
      assert(findBeforeOne.contains("___v6 = ___v6[2]"), findBeforeOne)
      assert(findBeforeOne.contains("___v5 = ___v5[2]"), findBeforeOne)
      assert(findBeforeOne.contains("(___v5[1] == 1) and (___v5[2][0] == 0)"), findBeforeOne)
      assertEquals(deadPythonTemps(findBeforeOne), Set.empty, findBeforeOne)
    }
  }

  test("segmented string search lowers cleanly in Python") {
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
    Par.withEC {
      val hasFooRendered = PythonGen.renderSource(hasFooPm, Map.empty, Map.empty)
      val fooBeforeBarRendered =
        PythonGen.renderSource(fooBeforeBarPm, Map.empty, Map.empty)
      val hasFooCode =
        hasFooRendered(())(TestUtils.testPackage)
          ._2
          .render(120)
      val fooBeforeBarCode =
        fooBeforeBarRendered(())(TestUtils.testPackage)
          ._2
          .render(120)
      val hasFoo = normalizeGeneratedTemps(extractPythonDef(hasFooCode, "has_foo"))
      val fooBeforeBar =
        normalizeGeneratedTemps(extractPythonDef(fooBeforeBarCode, "foo_before_bar"))

      assertEquals("while ___v".r.findAllMatchIn(hasFoo).length, 0, hasFoo)
      assert(hasFoo.contains("""u"foo" in """), hasFoo)
      assertEquals(deadPythonTemps(hasFoo), Set.empty, hasFoo)

      assert(!fooBeforeBar.contains("while "), fooBeforeBar)
      assert(fooBeforeBar.contains(""".endswith(u"bar")"""), fooBeforeBar)
      assert(fooBeforeBar.contains(""".find(u"foo", 0,"""), fooBeforeBar)
      assert(!fooBeforeBar.contains(".partition("), fooBeforeBar)
      assertEquals(deadPythonTemps(fooBeforeBar), Set.empty, fooBeforeBar)
    }
  }

  test("cmp_String emits one semantic-probe helper per Python module") {
    val pm = typeCheckPackage("""package Test
from Bosatsu/Predef import cmp_String

def compare_three(a, b, c):
  (cmp_String(a, b), cmp_String(b, c), cmp_String(a, c))

main = compare_three
""")

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val code = rendered(())(TestUtils.testPackage)
        ._2
        .render(120)
      val compareThree =
        normalizeGeneratedTemps(extractPythonDef(code, "compare_three"))

      assertEquals(
        "u\"\\\\ue000\" < u\"\\\\U00010000\"".r.findAllMatchIn(code).length,
        1,
        code
      )
      assertEquals(
        """encode\(u"utf-8"\)""".r.findAllMatchIn(code).length,
        2,
        code
      )
      assert(!compareThree.contains("""encode(u"utf-8")"""), compareThree)
    }
  }

  test("Literal string predicates keep the Python string helper") {
    val astral = new String(Character.toChars(0x10000))
    val pm = typeCheckPackage(s"""package Test
from Bosatsu/Predef import cmp_String

def before_astral(s):
  cmp_String(s, "$astral") matches LT

main = before_astral
""")

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val code = rendered(())(TestUtils.testPackage)
        ._2
        .render(120)
      val beforeAstral =
        normalizeGeneratedTemps(extractPythonDef(code, "before_astral"))

      assertEquals(
        "u\"\\\\ue000\" < u\"\\\\U00010000\"".r.findAllMatchIn(code).length,
        1,
        code
      )
      assert(!beforeAstral.contains("< u\"\\U00010000\""), beforeAstral)
      assert(!beforeAstral.contains("""cmp_String"""), beforeAstral)
      assert(
        beforeAstral.contains("== 0") || beforeAstral.contains("0 =="),
        beforeAstral
      )
    }
  }

  test("CheckVariantSet guards compile to direct Python membership comparisons") {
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
    val pn = PackageName.parts("Test", "GuardCoverage")
    val code = renderPredicate(pn, mainExpr)
    assert(code.contains("< 2"), code)
    assert(code.contains("not"), code)
    assert(code.contains("< 3"), code)
    assert(code.contains("== 1"), code)
    assert(code.contains("== 3"), code)
    assert(code.contains("!= 1"), code)
    assert(code.contains("!= 3"), code)
    assert(code.contains(" or "), code)
    assert(code.contains(" and "), code)
  }

  test("cursor writes use the original position when a character replaces it") {
    val fn = ml"""
      (fn [s]
        (let-mut [!0 !1]
          (do (set! !0 str/zero)
              (if (str/next? :advance s !0 !0 !1)
                  [!0 (str/slice s !1 nil)]
                  nil))))
    """
    val code = renderPredicate(PackageName.parts("Test", "AliasedPosition"), fn)
    assert(!code.contains("_BosatsuInt64"), code)
    assert(code.linesIterator.exists(line => line.contains(",") && line.contains(" = ") &&
      line.contains("[") && line.contains("+ 1")), code)
  }

  private def renderPredicate(pn: PackageName, mainExpr: matchless.Expr[Unit]): String = {
    val ns: CompilationNamespace[Unit] = new CompilationNamespace[Unit] {
      implicit val keyOrder: Ordering[Unit] = new Ordering[Unit] {
        def compare(x: Unit, y: Unit): Int = 0
      }
      val keyShow: cats.Show[Unit] = cats.Show.show(_ => "root")
      def identOf(k: Unit, p: PackageName): NonEmptyList[String] = p.parts
      def depFor(src: Unit, p: PackageName): Unit = ()
      def rootKey: Unit = ()
      val topoSort: Toposort.Result[(Unit, PackageName)] =
        Toposort.Success(Vector(NonEmptyList.one(((), pn))))
      val compiled = scala.collection.immutable.SortedMap(
        () -> Map(pn -> List((Identifier.Name("main"), mainExpr)))
      )
      def compiledWithMatchlessOptions(
          localPassOptions: matchless.LocalPassOptions,
          enableGlobalInlining: Boolean
      ): scala.collection.immutable.SortedMap[Unit, FromTypedExpr.Compiled[
        Unit
      ]] =
        compiled
      def exportedValues(
          packageName: PackageName
      ): Option[Map[Identifier.Bindable, dev.bosatsu.rankn.Type]] =
        None
      def exportedTestEntry(
          packageName: PackageName,
          bindable: Identifier.Bindable
      ): Option[dev.bosatsu.Package.TestEntry[Any]] =
        None
      val testEntries = Map.empty
      def mainValues(
          mainTypeFn: dev.bosatsu.rankn.Type => Boolean
      ): Map[PackageName, (Identifier.Bindable, dev.bosatsu.rankn.Type)] =
        Map.empty
      val externals = scala.collection.immutable.SortedMap(
        () -> Map.empty[PackageName, List[
          (Identifier.Bindable, dev.bosatsu.rankn.Type)
        ]]
      )
      def treeShake(
          roots: Set[(PackageName, Identifier)]
      ): CompilationNamespace[Unit] = this
      def rootPackages =
        scala.collection.immutable.SortedSet(pn)
    }
    Par.withEC {
      val rendered = PythonGen.renderAll(ns, Map.empty, Map.empty)
      val doc = rendered(())(pn)._2
      doc.render(120)
    }
  }

  test("wide integer literal matches use ordered comparisons in Python") {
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
      Par.withEC {
        val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
        val doc = rendered(())(TestUtils.testPackage)._2
        val code = doc.render(120)

        assert(code.contains(" < "), code)
        assert(code.contains("not"), code)
      }
    }
  }

  test("wide char literal matches use ordered comparisons in Python") {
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
      Par.withEC {
        val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
        val doc = rendered(())(TestUtils.testPackage)._2
        val code = doc.render(120)

        assert(code.contains("""u"\ue000" < u"\U00010000""""), code)
        assert(code.contains(" != 2"), code)
        assert(!code.contains("cmp_Char"), code)
      }
    }
  }

  test("SwitchVariant compiles through toIfElse in Python") {
    val mainExpr = ml"""
      (fn [v]
        (case (tag v [0 0 1 0 0])
          0 1
          1 2
          3 3
          4 4
          0))
    """
    val pn = PackageName.parts("Test", "SwitchCoverage")
    val ns: CompilationNamespace[Unit] = new CompilationNamespace[Unit] {
      implicit val keyOrder: Ordering[Unit] = new Ordering[Unit] {
        def compare(x: Unit, y: Unit): Int = 0
      }
      val keyShow: cats.Show[Unit] = cats.Show.show(_ => "root")
      def identOf(k: Unit, p: PackageName): NonEmptyList[String] = p.parts
      def depFor(src: Unit, p: PackageName): Unit = ()
      def rootKey: Unit = ()
      val topoSort: Toposort.Result[(Unit, PackageName)] =
        Toposort.Success(Vector(NonEmptyList.one(((), pn))))
      val compiled = scala.collection.immutable.SortedMap(
        () -> Map(pn -> List((Identifier.Name("main"), mainExpr)))
      )
      def compiledWithMatchlessOptions(
          localPassOptions: matchless.LocalPassOptions,
          enableGlobalInlining: Boolean
      ): scala.collection.immutable.SortedMap[Unit, FromTypedExpr.Compiled[
        Unit
      ]] =
        compiled
      def exportedValues(
          packageName: PackageName
      ): Option[Map[Identifier.Bindable, dev.bosatsu.rankn.Type]] =
        None
      def exportedTestEntry(
          packageName: PackageName,
          bindable: Identifier.Bindable
      ): Option[dev.bosatsu.Package.TestEntry[Any]] =
        None
      val testEntries = Map.empty
      def mainValues(
          mainTypeFn: dev.bosatsu.rankn.Type => Boolean
      ): Map[PackageName, (Identifier.Bindable, dev.bosatsu.rankn.Type)] =
        Map.empty
      val externals = scala.collection.immutable.SortedMap(
        () -> Map.empty[PackageName, List[
          (Identifier.Bindable, dev.bosatsu.rankn.Type)
        ]]
      )
      def treeShake(
          roots: Set[(PackageName, Identifier)]
      ): CompilationNamespace[Unit] = this
      def rootPackages =
        scala.collection.immutable.SortedSet(pn)
    }
    Par.withEC {
      val rendered = PythonGen.renderAll(ns, Map.empty, Map.empty)
      val doc = rendered(())(pn)._2
      val code = doc.render(120)

      assert(code.contains("[0] < 2"), code)
      assert(code.contains("[0] == 0"), code)
      assert(code.contains("[0] == 2"), code)
      assert(code.contains("[0] == 3"), code)
      assert(!code.contains("elif"), code)
    }
  }

  test("copysign with a positive literal sign is Python's abs") {
    // copysign is a definition in the library. The lowering goes by the
    // name and the literal, so this body only has to be as large as the
    // real one: a small body would be inlined before PythonGen sees the
    // call.
    val floatPm = typeCheckPackage(
      """package Bosatsu/Num/Float64
        |
        |from Bosatsu/Predef import Float64
        |
        |export copysign
        |
        |def copysign(x: Float64, sign: Float64) -> Float64:
        |  a = mulf(addf(x, sign), divf(x, sign))
        |  b = mulf(addf(sign, x), divf(sign, x))
        |  addf(mulf(a, b), divf(a, b))
        |""".stripMargin
    )
    val floatIface =
      Package.interfaceOf(
        floatPm.toMap(PackageName.parts("Bosatsu", "Num", "Float64"))
      )

    val rootPm = typeCheckPackage(
      """package Test
        |
        |from Bosatsu/Num/Float64 import copysign
        |
        |export (magnitude, positive, negative, negative_zero, variable)
        |
        |def magnitude(x: Float64) -> Float64: copysign(x, 0.0)
        |def positive(x: Float64) -> Float64: copysign(mulf(x, x), 2.5)
        |def negative(x: Float64) -> Float64: copysign(x, -2.5)
        |def negative_zero(x: Float64) -> Float64: copysign(x, -0.0)
        |def variable(x: Float64, sign: Float64) -> Float64: copysign(sign, x)
        |""".stripMargin,
      floatIface :: Nil
    )

    val pm =
      (PackageMap.empty + PackageMap.predefInferred) ++
        floatPm.toMap.values ++
        rootPm.toMap.values

    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val code = rendered(())(PackageName.parts("Test"))._2.render(120)
      def body(name: String): String = extractPythonDef(code, name)

      // the sign bit is known to be clear: the builtin, and no call of copysign
      assert(body("magnitude").contains("return abs(___bx0)"), body("magnitude"))
      assert(body("positive").contains("return abs(___bx1 * ___bx1)"), body("positive"))
      List("magnitude", "positive").foreach { name =>
        assert(!body(name).contains("copysign"), body(name))
      }
      // every other sign goes to the definition
      List("negative", "negative_zero", "variable").foreach { name =>
        assert(body(name).contains(".copysign("), body(name))
        assert(!body(name).contains("abs("), body(name))
      }
    }
  }

  test("float32 conversion externals render in python codegen") {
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

    val pm = typeCheckPackages(List(floatPkg, src))
    Par.withEC {
      val rendered = PythonGen.renderSource(pm, Map.empty, Map.empty)
      val doc = rendered(())(PackageName.parts("Test"))._2
      val code = doc.render(120)
      def containsFmtCall(kind: String, fmt: String): Boolean =
        code.contains(s".$kind(u\"$fmt\"") || code.contains(s".$kind(\"$fmt\"")

      assert(code.contains("import struct as"), code)
      assert(containsFmtCall("pack", ">I"), code)
      assert(containsFmtCall("pack", ">f"), code)
      assert(containsFmtCall("unpack", ">I"), code)
      assert(containsFmtCall("unpack", ">f"), code)
    }
  }

}
