package dev.bosatsu.codegen.python

import cats.data.Ior
import dev.bosatsu.{SourceConverter, TestUtils, Value}
import dev.bosatsu.EqCompare.given
import org.python.antlr.ast.{BinOp, BoolOp, Compare, Expression, Name}
import org.python.antlr.base.{expr => PyExpr}
import org.python.core.{CompileMode, CompilerFlags, ParserFacade, PySystemState}
import org.python.util.PythonInterpreter
import org.scalacheck.Gen
import org.scalacheck.Prop.forAllNoShrink
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters.*

class OperatorPythonTest extends munit.ScalaCheckSuite {
  override val munitTimeout = 2.minutes

  private val python = JythonBarrier.run(
    new PythonInterpreter(null, new PySystemState())
  )

  override def afterAll(): Unit = JythonBarrier.run(python.close())

  private val terms = Gen.frequency(1 -> 3, 6 -> 4, 2 -> 5, 1 -> 6)

  private def spellings(op: String): List[String] =
    List(op, s"<$op>", s"|$op|", s"$op.")

  // Point both halves inward. Avoid the reserved arrows, shifts and
  // existing full wrappers when adding a single angle.
  private def inward(ops: List[String]): List[String] = {
    val split = ops.length / 2
    ops.zipWithIndex.map { case (op, index) =>
      if (op == "-" || op.startsWith("<") || op.endsWith(">")) op
      else if (index < split) s"$op>"
      else s"<$op"
    }
  }

  private def expression(values: List[String], ops: List[String]): String =
    ops.zip(values.tail).foldLeft(values.head) { case (left, (op, right)) =>
      s"$left $op $right"
    }

  private def variantsOf(
      ops: List[String],
      mixed: List[String]
  ): List[List[String]] =
    ops.map(spellings).transpose :+ mixed :+ inward(ops)

  // Evaluate the original, each family, and a mix of families in one program.
  private def check(
      values: List[String],
      ops: List[String],
      mixed: List[String],
      binding: String => String,
      expected: Value
  ): Unit = {
    val variants = variantsOf(ops, mixed)
    val aliases = variants.flatMap(_.zip(ops)).distinct.map { case (name, op) =>
      s"operator $name = ${binding(op)}"
    }
    val expressions = variants.map(expression(values, _))
    val source = aliases.mkString("", "\n", "\n") +
      expressions.mkString("main = [", ", ", "]\n")
    assertEquals(
      TestUtils.evalUnnormalizedMain(source),
      Value.VList(variants.map(_ => expected)),
      source
    )
  }

  private val integers = Map(
    "+" -> "add",
    "-" -> "sub",
    "*" -> "mul",
    "//" -> "div",
    "%" -> "mod_Int",
    "&" -> "and_Int",
    "|" -> "or_Int",
    "^" -> "xor_Int"
  )
  private val floats = Map(
    "+" -> "addf",
    "-" -> "subf",
    "*" -> "mulf",
    "/" -> "divf"
  )

  private def mixedSpellings(ops: List[String]): Gen[List[String]] =
    Gen.sequence[List[String], String](ops.map(op => Gen.oneOf(spellings(op))))

  property("integer and floating-point evaluations agree with Python") {
    val examples = for {
      count <- terms
      isFloat <- Gen.oneOf(true, false)
      bindings = if (isFloat) floats else integers
      ops <- Gen.listOfN(count - 1, Gen.oneOf(bindings.keys.toList))
      mixed <- mixedSpellings(ops)
      // Divisors are positive literals since all multiplicative operators
      // associate left and there are no powers in these examples.
      numbers <- Gen.listOfN(count, Gen.choose(1, 20))
    } yield (isFloat, ops, mixed, numbers)

    forAllNoShrink(examples) { case (isFloat, ops, mixed, numbers) =>
      val values = numbers.map(n => if (isFloat) s"$n.0" else n.toString)
      val expr = expression(values, ops)
      val expected = JythonBarrier.run {
        val result = python.eval(expr)
        // Float operands give true division on Jython. Integer cases use
        // floor division (//) and fit in an Int even at 20 ** 6.
        if (isFloat) Value.VFloat(result.asDouble())
        else Value.VInt(result.asInt())
      }
      check(values, ops, mixed, if (isFloat) floats else integers, expected)
    }
  }

  // Evaluate with non-associative functions so even a change like
  // a + (b - c) vs (a + b) - c is observable. Ask Python for its tree,
  // avoiding unbounded powers and shifts or mixed operand type errors.
  private def pythonTree(source: String): String = JythonBarrier.run {
    def tree(node: PyExpr): String =
      node match {
        case name: Name => name.getInternalId()
        case bin: BinOp =>
          s"(${tree(bin.getInternalLeft())}${tree(bin.getInternalRight())})"
        case cmp: Compare =>
          val rights = cmp.getInternalComparators()
          assertEquals(rights.size(), 1, source)
          s"(${tree(cmp.getInternalLeft())}${tree(rights.get(0))})"
        case bool: BoolOp =>
          // Python flattens runs of 'and' and 'or'. Fold them left.
          bool.getInternalValues().asScala.iterator.map(tree).reduceLeft {
            (left, right) => s"($left$right)"
          }
        case other => fail(s"unexpected Python expression $other in $source")
      }

    ParserFacade.parse(
      source,
      CompileMode.eval,
      "operators.py",
      new CompilerFlags()
    ) match {
      case expr: Expression => tree(expr.getInternalBody())
      case other            => fail(s"expected an expression, got $other")
    }
  }

  property(
    "operator families respect grouping restrictions and otherwise agree with Python"
  ) {
    val comparisons =
      List("<", "<=", ">", ">=", "!=", "==", "===", "=!=", "/=", "=/=")
    val binary =
      integers.keys.toList ::: List("/", "**", "<<", ">>", "&&", "||")
    // An independent check on the flat token stream. Arithmetic occupies
    // every level above shifts, so a shift/arithmetic boundary is adjacent.
    val arithmetic = Set("+", "-", "*", "/", "//", "%", "**")
    val shifts = Set("<<", ">>")
    def permitted(a: String, b: String): Boolean =
      if (shifts(a)) !shifts(b) && !arithmetic(b)
      else if (shifts(b)) !arithmetic(a)
      else a != "**" || b != "**"

    val examples = for {
      count <- terms
      ops <- Gen.listOfN(count - 1, Gen.oneOf(binary ::: comparisons))
      if ops.count(comparisons.contains) <= 1
      mixed <- mixedSpellings(ops)
    } yield (ops, mixed)

    forAllNoShrink(examples) { case (ops, mixed) =>
      val names = "abcdef".take(ops.length + 1).toList.map(_.toString)
      if (ops.zip(ops.tail).forall { case (a, b) => permitted(a, b) }) {
        val pythonOps = ops.map {
          case "&&"                 => "and"
          case "||"                 => "or"
          case "==="                => "=="
          case "=!=" | "/=" | "=/=" => "!="
          case op                   => op
        }
        val result = pythonTree(expression(names, pythonOps))
        val pair = """(a, b) -> '(${a}${b})'"""
        check(names.map(n => s"'$n'"), ops, mixed, _ => pair, Value.Str(result))
      } else {
        variantsOf(ops, mixed).foreach { variant =>
          val source = s"main = ${expression(names, variant)}\n"
          val result = SourceConverter.toProgram(
            TestUtils.testPackage,
            Nil,
            TestUtils.statementsOf(source)
          )
          result match {
            case Ior.Both(errors, _) =>
              assert(
                errors.toChain.iterator.exists {
                  case _: SourceConverter.AmbiguousOperators => true
                  case _                                     => false
                },
                source
              )
            case _ => fail(s"expected a recoverable grouping error in $source")
          }
        }
      }
    }
  }
}
