package dev.bosatsu

import cats.data.Ior
import munit.FunSuite
import scala.concurrent.duration.DurationInt

class LongElifChainTest extends FunSuite {
  override val munitTimeout = 2.minutes

  private val size = 10000

  test(
    "type check and normalize a 10,000-branch if/elif chain on a 1 MiB stack"
  ) {
    val elifs = (1 until size).map(i => s"  elif eq_Int(x, $i): $i\n").mkString
    val source =
      s"def classify(x: Int) -> Int:\n  if eq_Int(x, 0): 0\n${elifs}  else: -1\n"

    def intLit(te: TypedExpr[Declaration]): Int =
      te match {
        case TypedExpr.Literal(Lit.Integer(i), _, _) => i.intValue
        case other => fail(s"expected an Int literal, got ${other.reprString}")
      }

    // The first branch literal of each match nested in the last branch of
    // the one before, and the innermost last branch body.
    @annotation.tailrec
    def chain(
        te: TypedExpr[Declaration],
        acc: List[Int]
    ): (List[Int], TypedExpr[Declaration]) =
      te match {
        case TypedExpr.Match(_, branches, _) =>
          chain(branches.last.expr, intLit(branches.head.expr) :: acc)
        case other =>
          (acc.reverse, other)
      }

    SmallStack.run("long-elif-chain") {
      val stmts = Parser.unsafeParse(Statement.parser, source)
      val program =
        Package.inferBody(
          TestUtils.testPackage,
          TestUtils.predefResolvedImport :: Nil,
          stmts
        ) match {
          case Ior.Right(program) => program
          case other => fail(s"expected a typed program, got $other")
        }

      // Normalization folds each elif guard into a match nested in the last
      // branch of the match before.
      program.lets match {
        case (_, _, fn @ TypedExpr.AnnotatedLambda(args, body, _)) :: Nil =>
          val checked = TypeValidator.validateTypes(
            fn,
            Map.empty,
            PackageMap.predefCompiled.types,
            TypeValidator.Evidence.Recorded
          )
          assert(
            checked.isValid,
            TypeValidator
              .validationFailureMessage("long-elif", checked)
              .getOrElse("")
          )
          val (literals, innermost) = chain(body, Nil)
          assertEquals(literals, (0 until size).toList)
          assertEquals(intLit(innermost), -1)
          assertEquals(body.freeVarsDup, List.fill(size)(args.head._1))
          assert(body.size > size)
        case other =>
          fail(s"expected one lambda, got ${other.map(_._1)}")
      }
    }
  }
}
