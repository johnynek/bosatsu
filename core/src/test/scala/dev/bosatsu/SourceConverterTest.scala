package dev.bosatsu

import org.scalacheck.Gen
import EqCompare.given
import org.scalacheck.Prop.forAll

import cats.data.{Ior, NonEmptyChain, NonEmptyList}
import Identifier.Bindable

import cats.implicits._

class SourceConverterTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 3000 else 20
    )

  val genRec = Gen.oneOf(RecursionKind.NonRecursive, RecursionKind.Recursive)

  private def convertProgram(code: String): Program[
    (rankn.TypeEnv[Kind.Arg], rankn.ParsedTypeEnv[Option[Kind.Arg]]),
    Expr[Declaration],
    List[Statement]
  ] =
    TestUtils.sourceConvertedProgramOf(TestUtils.testPackage, code)

  private def convertProgramResult(
      code: String
  ): Ior[
    cats.data.NonEmptyChain[SourceConverter.Error],
    Program[
      (rankn.TypeEnv[Kind.Arg], rankn.ParsedTypeEnv[Option[Kind.Arg]]),
      Expr[Declaration],
      List[Statement]
    ]
  ] =
    SourceConverter.toProgram(
      TestUtils.testPackage,
      Nil,
      Parser.unsafeParse(Statement.parser, code)
    )

  private def conversionErrors(code: String): List[SourceConverter.Error] =
    convertProgramResult(code) match {
      case Ior.Left(errs)    => errs.toList
      case Ior.Both(errs, _) => errs.toList
      case Ior.Right(_)      => Nil
    }

  test("infix errors accumulate with a left-associated recovery tree") {
    val code = """first = a >>= b <~> c + d
                 |second = a < b + c <= d
                 |third = a =*= b =*= c
                 |""".stripMargin
    convertProgramResult(code) match {
      case Ior.Both(errors, program) =>
        val conflicts = errors.toList.collect {
          case e: SourceConverter.AmbiguousOperators => e
        }
        assertEquals(conflicts.size, 3)
        assertEquals(
          conflicts.map(e => code.substring(e.region.start, e.region.end)),
          List("<~>", "+", "<=")
        )
        assertEquals(program.lets.length, 3)
        assert(conflicts(1).message.contains("((a >>= b) <~> c) + d"))
        assert(conflicts.last.message.contains("a < ((b + c) <= d)"))
      case other => fail(s"expected partial conversion, got $other")
    }
  }

  test(
    "later bindings cannot change earlier precedence checks or source names"
  ) {
    val prefix = """operator ++ = add
                   |operator * = mul
                   |x = 2
                   |value = x ++ 3 * 4
                   |""".stripMargin
    val original = conversionErrors(prefix)
    assertEquals(original.size, 1)
    assert(original.head.message.contains("x ++ (3 * 4)"))
    List("operator ++ = sub", "operator * = sub", "x = 3").foreach { binding =>
      val errors = conversionErrors(s"$prefix$binding\n")
      assertEquals(errors.map(_.message), original.map(_.message), binding)
      assertEquals(errors.map(_.region), original.map(_.region), binding)
    }
  }

  test("a local as-pattern cannot capture a shadowed recursive definition") {
    val source = """def f(xs: List[Int]) -> Int:
                   |  recur xs:
                   |    case []: 0
                   |    case [x, *rest]:
                   |      y as z = x
                   |      add(add(y, z), f(rest))
                   |previous = f([1, 2])
                   |def f(xs: List[Int]) -> Int: length_List(xs)
                   |main = [previous, f([1, 2])]
                   |""".stripMargin
    assertEquals(
      TestUtils.evalUnnormalizedMain(source),
      Value.VList(List(Value.VInt(6), Value.VInt(2)))
    )
  }

  test(
    "source conversion and diagnostics handle deep infix trees on both sides"
  ) {
    val count = 5000
    List("+", "**").foreach { op =>
      val chain = "1" + (s" $op 1" * count)
      val source =
        s"operator $op = add\noperator ++ = sub\nmain = $chain ++ 2\n"
      convertProgramResult(source) match {
        case Ior.Both(errors, program) =>
          val globals = program.lets.last._3.globals
          assertEquals(
            globals.map(_.name),
            Set[Identifier](Identifier.Operator(op), Identifier.Operator("++"))
          )
          val expected = if (op == "**") count.toLong else 1L
          assertEquals(errors.length, expected)
          val err = errors.last
          assertEquals(err.region.start, source.lastIndexOf("++"))
          assert(err.message.contains(s"(a $op b) ++ c"))
          assert(err.message.contains(s"a $op (b ++ c)"))
          assert(err.message.length < 256)
        case _ =>
          fail(
            s"expected recoverable conflicts after $count occurrences of $op"
          )
      }
    }
  }

  test(
    "only a repeated unknown spelling or parentheses resolve unknown precedence"
  ) {
    val unknown =
      List(
        ">>=",
        "++>",
        "<++",
        "<>",
        "$",
        ".+",
        "=*=",
        "<++>",
        "|!|",
        "?.",
        "<+>.",
        "+.."
      )
    unknown.foreach { op =>
      def errors(expr: String) = conversionErrors(s"main = $expr\n")
      assertEquals(errors(s"a $op b $op c"), Nil, op)
      assertEquals(errors(s"(a $op b) + c"), Nil, op)
      assertEquals(errors(s"a $op (b + c)"), Nil, op)
      assertEquals(errors(s"a + (b $op c)"), Nil, op)
      assertEquals(errors(s"(a + b) $op c"), Nil, op)
      assertEquals(errors(s"a $op b + c").size, 1, op)
      assertEquals(errors(s"a + b $op c").size, 1, op)
    }
  }

  test("one-sided angles point inward within each precedence level") {
    List(
      "a *> b <* c",
      "a *> b *> c <$> d <*> e <* f <* g",
      "a +> b <+ c",
      "a <* b + c *> d",
      "a <+ b *> c",
      "a **> (b ** c) <+ d",
      "a <* (b *> c)",
      "(a <+ b) +> c"
    ).foreach { expr =>
      assertEquals(conversionErrors(s"main = $expr\n"), Nil, expr)
    }

    def check(first: String, middle: String, second: String): Unit = {
      val code = s"main = a $first $middle $second z\n"
      val errors = conversionErrors(code)
      assertEquals(errors.size, 1, code)
      val error = errors.head
      assertEquals(error.region.start, code.lastIndexOf(second), code)
      assert(error.message.contains(s"`$second` cannot follow `$first`"), code)
      val left = s"(a $first $middle) $second z"
      val right = s"a $first ($middle $second z)"
      List(left, right).foreach { fix =>
        assert(error.message.contains(fix), code)
        assertEquals(conversionErrors(s"main = $fix\n"), Nil, fix)
      }
    }
    check("<*", "b", "*>")
    check("<*", "b <*> c <$> d", "*>")
    check("<*", "b ** c", "/>")
    check("<+", "b * c <+> d", "+>")
  }

  test("shifts and powers require explicit grouping at ambiguous boundaries") {
    def check(first: String, second: String, reason: String): Unit = {
      val code = s"main = a $first b $second c\n"
      val errors = conversionErrors(code)
      assertEquals(errors.size, 1, code)
      val error = errors.head
      assertEquals(error.region.start, code.lastIndexOf(second), code)
      assertEquals(error.region.end, error.region.start + second.length, code)
      assert(error.message.contains(reason), error.message)
      List(s"(a $first b) $second c", s"a $first (b $second c)").foreach {
        fix =>
          assert(error.message.contains(fix), error.message)
          assertEquals(conversionErrors(s"main = $fix\n"), Nil, fix)
      }
    }

    check("**", "**", "Powers")
    check("<**>", "|**|", "Powers")
    check("**.", "**>", "Powers")
    check("<<", "<<", "Shifts")
    check(">>", ">>", "Shifts")
    check("<<", ">>", "Shifts")
    check(">>", "<<", "Shifts")
    check("|<<|", ">>.", "Shifts")
    check("<>>>", "<<<", "Shifts")
    check("<<", "<<.", "Shifts")
    List("+", "-", "*", "/", "//", "%", "**", "<+>", "|*|", "-.", "<*", "<$>")
      .foreach { op =>
        check("<<", op, "shifts and arithmetic")
        check(op, ">>", "shifts and arithmetic")
      }
  }

  test(
    "a minus on the base of a power needs parentheses, even for negative zero"
  ) {
    List("-2", "-0", "-0xA", "-0.0", "-.5", "-1e3", "-∞").foreach { base =>
      List("**", "<**>", "**.").foreach { op =>
        val code = s"main = $base $op 2\n"
        val errors = conversionErrors(code)
        assertEquals(errors.size, 1, code)
        assertEquals(errors.head.region.start, code.indexOf(op), code)
        assert(errors.head.message.contains("negative literal"), code)
        assertEquals(conversionErrors(s"main = ($base) $op 2\n"), Nil, code)
      }
    }
    val int = conversionErrors("main = -2 ** 2\n").head.message
    assert(int.contains("(-2) ** 2"), int)
    assert(int.contains("sub(0, 2 ** 2)"), int)
    val int64 = conversionErrors("main = -2i64 ** 2i64\n").head.message
    assert(int64.contains("(-2i64) ** 2i64"), int64)
    assert(int64.contains("sub_Int64(0i64, 2i64 ** 2i64)"), int64)
    val min =
      conversionErrors("main = -9223372036854775808i64 ** 2i64\n").head.message
    assert(min.contains("sub_Int64(0i64, 2i64 ** n)"), min)
    val float = conversionErrors("main = -0.0 **. x\n").head.message
    assert(float.contains("(-0.0) **. x"), float)
    assert(float.contains("subf(0.0, 0.0 **. x)"), float)
  }

  test("report each conflicting edge of a shift or power in one conversion") {
    val code = """first = a + b << c - d
                 |second = -2 ** 3 ** 4
                 |""".stripMargin
    convertProgramResult(code) match {
      case Ior.Both(errors, program) =>
        assertEquals(program.lets.length, 2)
        assertEquals(
          errors.toList.map(_.region.start),
          List(
            code.indexOf("<<"),
            code.indexOf("-"),
            code.indexOf("**"),
            code.lastIndexOf("**")
          )
        )
        val fixes = errors.toList.flatMap(
          _.message.linesIterator.filter(_.startsWith("    "))
        )
        assertEquals(fixes.size, 8)
        fixes.foreach { fix =>
          assertEquals(conversionErrors(s"main = ${fix.trim}\n"), Nil, fix)
        }
      case _ => fail("expected four recoverable conflicts")
    }
  }

  test("only unparenthesized shift and power neighbors are restricted") {
    List(
      "(a << b) << c",
      "a >> (b >>. c)",
      "a << b & c >> d",
      "a << b == c >> d",
      "a ** b * c ** d",
      "a ** -2",
      "a ** ((-2) ** b)",
      "a / b / c",
      "a | b & c",
      "a & b == c",
      "a && b || c",
      "a || b && c"
    ).foreach { expr =>
      assertEquals(conversionErrors(s"main = $expr\n"), Nil, expr)
    }
  }

  test("angle order checks are stack safe and recover across a long chain") {
    val chain = "a <* b" + (" <*> c" * 5000) + " *> d <* e *> f"
    val errors = conversionErrors(s"main = $chain\n")
    assertEquals(errors.size, 2)
    assert(errors.forall(_.message.length < 512))
  }

  test(
    "comparisons require grouping unless a lower precedence operator separates them"
  ) {
    List(
      "a < b < c",
      "a == b != c",
      "a < b & c < d",
      "a |<=| b <==> c",
      "a === b === c",
      "a =!= b == c",
      "a /= b =/= c",
      "a <===> b |=!=| c",
      "a /=. b < c"
    ).foreach { expr =>
      val errors = conversionErrors(s"main = $expr\n")
      assertEquals(errors.size, 1, expr)
      assert(errors.head.message.contains("cannot be chained"), expr)
    }
    List(
      "(a < b) < c",
      "a < (b < c)",
      "a < b && c == d",
      "a < b || c != d",
      "(a === b) === c",
      "a === b && c =!= d",
      "a /= b || c =/= d"
    ).foreach { expr =>
      assertEquals(conversionErrors(s"main = $expr\n"), Nil, expr)
    }
  }

  test("duplicate parameters fail source conversion") {
    val programs = List(
      "main = (x, x) -> x",
      "def main(x, x): x",
      "def main(x)(x): x",
      """def main():
        |  def local(x, x): x
        |  local(1, 2)""".stripMargin,
      "external def main(x: Int, x: Int) -> Int"
    )
    programs.foreach { source =>
      val code = source + "\n"
      convertProgramResult(code) match {
        case Ior.Left(errors) =>
          assert(
            errors.exists(_.message == "duplicate parameter names: x"),
            code
          )
        case other => fail(s"$code converted: $other")
      }
    }
  }

  test("union parameter alternatives can bind the same name") {
    assertEquals(
      conversionErrors("main = (((_, e) | (e, _)), n) -> (e, n)\n"),
      Nil
    )
    val repeated = conversionErrors("main = (((e, e) | (e, _)), n) -> (e, n)\n")
    assert(repeated.exists {
      case _: SourceConverter.PatternShadow => true
      case _                                => false
    })
  }

  private def defaultBindingAt(
      code: String,
      constructorName: Identifier.Constructor,
      paramIndex: Int
  ): Bindable = {
    val params = rankn.TypeEnv
      .fromParsed(convertProgram(code).types._2)
      .getConstructorParams(
        TestUtils.testPackage,
        constructorName
      )
    val found = for {
      ps <- params
      p <- ps.lift(paramIndex)
      b <- p.defaultBinding
    } yield b

    found.getOrElse {
      fail(
        s"expected default binding for ${constructorName.sourceCodeRepr} index $paramIndex"
      )
    }
  }

  private def defaultBindingNameAt(
      code: String,
      constructorName: Identifier.Constructor,
      paramIndex: Int
  ): String =
    defaultBindingAt(code, constructorName, paramIndex).sourceCodeRepr

  private def assertSameDefaultBindingName(
      leftCode: String,
      rightCode: String,
      constructorName: Identifier.Constructor,
      paramIndex: Int
  ): Unit = {
    val left = defaultBindingNameAt(leftCode, constructorName, paramIndex)
    val right = defaultBindingNameAt(rightCode, constructorName, paramIndex)
    assertEquals(left, right)
  }

  private def stripWrapperExpr(
      expr: Expr[Declaration]
  ): Expr[Declaration] =
    expr match {
      case Expr.Annotation(in, _, _) => stripWrapperExpr(in)
      case Expr.Generic(_, in)       => stripWrapperExpr(in)
      case other                     => other
    }

  private def localName(expr: Expr[Declaration]): String =
    stripWrapperExpr(expr) match {
      case Expr.Local(Identifier.Name(name), _) => name
      case other                                =>
        fail(s"expected local name expression, got: $other")
    }

  private def mainBranches(
      code: String
  ): NonEmptyList[Expr.Branch[Declaration]] =
    stripWrapperExpr(mainExpr(code)) match {
      case Expr.Match(_, branches, _) => branches
      case other => fail(s"expected match expression, got: $other")
    }

  private def mainOf(
      program: TestUtils.SourceConvertedProgram
  ): Expr[Declaration] =
    program
      .getLet(Identifier.Name("main"))
      .getOrElse(fail("expected a `main` binding"))
      ._2

  private def mainExpr(code: String): Expr[Declaration] =
    mainOf(convertProgram(code))

  private def assertBoolGuardLocal(
      branch: Expr.Branch[Declaration],
      expected: String
  ): Unit =
    branch.guardNode match {
      case Some(Expr.BoolGuard(expr)) =>
        assertEquals(localName(expr), expected)
      case other =>
        fail(s"expected BoolGuard local $expected, got: $other")
    }

  private def assertMatchGuardLocal(
      branch: Expr.Branch[Declaration],
      expectedArg: String,
      expectedBound: String,
      expectCheckExpr: Boolean
  ): Unit =
    branch.guardNode match {
      case Some(
            guard @ Expr.MatchGuard(
              arg,
              pattern,
              guardOpt,
              wholeGuardCheckExpr
            )
          ) =>
        assertEquals(localName(arg), expectedArg)
        assertEquals(
          pattern.names,
          Parser.unsafeParse(Identifier.bindableParser, expectedBound) :: Nil
        )
        assertEquals(guardOpt, None)
        assertEquals(wholeGuardCheckExpr.isDefined, expectCheckExpr)
        assertEquals(localName(branch.expr), expectedBound)
        assertEquals(branch.isEffectivelyUnguarded, pattern.definitelyTotal)
        val _ = guard.patternRegion
      case other =>
        fail(
          s"expected MatchGuard local $expectedArg/$expectedBound, got: $other"
        )
    }

  private def genericBinders(
      expr: Expr[Declaration]
  ): List[NonEmptyList[(rankn.Type.Var.Bound, Kind)]] =
    expr match {
      case Expr.Annotation(in, _, _)  => genericBinders(in)
      case Expr.Local(_, _)           => Nil
      case Expr.Global(_, _, _)       => Nil
      case Expr.Generic(typeVars, in) =>
        typeVars :: genericBinders(in)
      case Expr.App(fn, args, _) =>
        genericBinders(fn) ::: args.toList.flatMap(genericBinders)
      case Expr.Lambda(_, in, _) =>
        genericBinders(in)
      case Expr.Let(_, ex, in, _, _) =>
        genericBinders(ex) ::: genericBinders(in)
      case Expr.Literal(_, _) =>
        Nil
      case Expr.Match(arg, branches, _) =>
        genericBinders(arg) ::: branches.toList.flatMap { b =>
          b.foldGuardExpr(
            Nil: List[NonEmptyList[(rankn.Type.Var.Bound, Kind)]]
          ) { (acc, guardExpr) =>
            acc ::: genericBinders(guardExpr)
          } ::: genericBinders(b.expr)
        }
    }

  private def firstMatchGuard(
      expr: Expr[Declaration]
  ): Option[Expr.MatchGuard[Declaration]] =
    expr match {
      case Expr.Annotation(in, _, _) =>
        firstMatchGuard(in)
      case Expr.Local(_, _) | Expr.Global(_, _, _) | Expr.Literal(_, _) =>
        None
      case Expr.Generic(_, in) =>
        firstMatchGuard(in)
      case Expr.App(fn, args, _) =>
        firstMatchGuard(fn).orElse(
          args.toList.collectFirstSome(firstMatchGuard)
        )
      case Expr.Lambda(_, in, _) =>
        firstMatchGuard(in)
      case Expr.Let(_, ex, in, _, _) =>
        firstMatchGuard(ex).orElse(firstMatchGuard(in))
      case Expr.Match(arg, branches, _) =>
        firstMatchGuard(arg).orElse {
          branches.toList.collectFirstSome { branch =>
            branch.guardNode
              .collect { case guard: Expr.MatchGuard[Declaration] =>
                guard
              }
              .orElse(
                branch.foldGuardExpr(
                  None: Option[Expr.MatchGuard[Declaration]]
                ) { (acc, guardExpr) =>
                  acc.orElse(firstMatchGuard(guardExpr))
                }
              )
              .orElse(firstMatchGuard(branch.expr))
          }
        }
    }

  private def assertMainDesugarsAs(
      actualCode: String,
      expectedCode: String
  ): Unit = {
    val actual = mainExpr(actualCode).eraseTags
    val expected = mainExpr(expectedCode).eraseTags
    assertEquals(actual, expected)
  }

  test(
    "addErrorKeepGoing preserves successful values while accumulating errors"
  ) {
    val e1 = SourceConverter.UnknownTypeName(
      Identifier.Constructor("One"),
      Region(0, 0)
    )
    val e2 = SourceConverter.UnknownTypeName(
      Identifier.Constructor("Two"),
      Region(1, 1)
    )

    val fromRight =
      SourceConverter.addErrorKeepGoing(SourceConverter.success(1), e1)
    assertEquals(fromRight, Ior.Both(NonEmptyChain.one(e1), 1))

    val fromLeft = SourceConverter.addErrorKeepGoing[Int](
      Ior.Left(NonEmptyChain.one(e1)),
      e2
    )
    fromLeft match {
      case Ior.Left(errs) =>
        assertEquals(errs.toList, List(e1, e2))
      case other =>
        fail(s"expected Left with accumulated errors, got: $other")
    }

    val fromBoth = SourceConverter.addErrorKeepGoing(
      Ior.Both(NonEmptyChain.one(e1), 7),
      e2
    )
    fromBoth match {
      case Ior.Both(errs, value) =>
        assertEquals(value, 7)
        assertEquals(errs.toList, List(e1, e2))
      case other =>
        fail(s"expected Both with accumulated errors, got: $other")
    }
  }

  test("makeLetsUnique preserves let count") {
    val genLets = for {
      cnt <- Gen.choose(0, 100)
      lets <- Gen.listOfN(
        cnt,
        Gen.zip(Generators.bindIdentGen, genRec, Gen.const(()))
      )
    } yield lets

    forAll(genLets) { lets =>
      val p1 = SourceConverter.makeLetsUnique(lets) { (b, idx) =>
        (
          Identifier.Backticked(b.sourceCodeRepr + s"____${idx}"),
          identity[Unit]
        )
      }

      val p1sz = p1.size
      // the total number of lets is unchanged
      assertEquals(p1sz, lets.size)
      // the result has distinct names
      assertEquals(p1sz, p1.iterator.map(_._1).toSet.size)
      // recursiveness is not changed:
      assertEquals(p1.map(_._2), lets.map(_._2))
    }
  }

  test("makeLetsUnique is identity if binds are unique") {
    val genLets = for {
      cnt <- Gen.choose(0, 100)
      names <- Gen.listOfN(cnt, Generators.bindIdentGen)
      namesDistinct = names.distinct
      lets <- Generators.traverseGen(namesDistinct) { nm =>
        Gen
          .zip(genRec, Gen.choose(0, 10))
          .map { case (r, d) => (nm, r, d) }
      }
    } yield lets

    forAll(genLets) { lets =>
      val p1 = SourceConverter.makeLetsUnique(lets) { (b, idx) =>
        (
          Identifier.Backticked(b.sourceCodeRepr + s"____${idx}"),
          { _ =>
            -idx
          }
        )
      }

      assert(p1 eq lets)
    }
  }

  test("makeLetsUnique applies to rhs for recursive binds") {
    val genLets = for {
      cnt <- Gen.choose(0, 100)
      lets <- Gen.listOfN(
        cnt,
        Generators.bindIdentGen.map(b => (b, RecursionKind.Recursive, b))
      )
    } yield lets

    forAll(genLets) { lets =>
      val p1 = SourceConverter.makeLetsUnique(lets) { (b, idx) =>
        val res = Identifier.Backticked(b.sourceCodeRepr + s"____${idx}")
        (res, { (br: Bindable) => if (br == b) res else br })
      }

      p1.foreach { case (bl, _, br) =>
        assertEquals(bl, br)
      }
    }
  }

  test("test some examples") {
    {
      // non recursive
      val l1 = List(
        (
          Identifier.Name("b"),
          RecursionKind.NonRecursive,
          Option.empty[String]
        ),
        (
          Identifier.Name("a"),
          RecursionKind.NonRecursive,
          Option.empty[String]
        ),
        (
          Identifier.Name("c"),
          RecursionKind.NonRecursive,
          Option.empty[String]
        ),
        (
          Identifier.Name("a"),
          RecursionKind.NonRecursive,
          Option.empty[String]
        ),
        (
          Identifier.Name("d"),
          RecursionKind.NonRecursive,
          Option.empty[String]
        ),
        (Identifier.Name("a"), RecursionKind.NonRecursive, Option.empty[String])
      )

      val up1 = SourceConverter.makeLetsUnique(l1) {
        case (Identifier.Name(n), idx) =>
          val b1 = Identifier.Name(n + idx)
          val fn: Option[String] => Option[String] = { _ => Some(n + idx) }

          (b1, fn)
        case (b, _) => (b, identity[Option[String]])
      }

      val expectl1 = List(
        (Identifier.Name("b"), RecursionKind.NonRecursive, None),
        (Identifier.Name("a0"), RecursionKind.NonRecursive, None),
        (Identifier.Name("c"), RecursionKind.NonRecursive, Some("a0")),
        (Identifier.Name("a1"), RecursionKind.NonRecursive, Some("a0")),
        (Identifier.Name("d"), RecursionKind.NonRecursive, Some("a1")),
        (Identifier.Name("a"), RecursionKind.NonRecursive, Some("a1"))
      )
      assertEquals(up1, expectl1)
    }

    {
      // recursive
      val l1 = List(
        (Identifier.Name("b"), RecursionKind.Recursive, Option.empty[String]),
        (Identifier.Name("a"), RecursionKind.Recursive, Option.empty[String]),
        (Identifier.Name("c"), RecursionKind.Recursive, Option.empty[String]),
        (Identifier.Name("a"), RecursionKind.Recursive, Option.empty[String]),
        (Identifier.Name("d"), RecursionKind.Recursive, Option.empty[String]),
        (Identifier.Name("a"), RecursionKind.Recursive, Option.empty[String])
      )

      val up1 = SourceConverter.makeLetsUnique(l1) {
        case (Identifier.Name(n), idx) =>
          val b1 = Identifier.Name(n + idx)
          val fn: Option[String] => Option[String] = { _ => Some(n + idx) }

          (b1, fn)
        case (b, _) => (b, identity[Option[String]])
      }

      val expectl1 = List(
        (Identifier.Name("b"), RecursionKind.Recursive, None),
        (Identifier.Name("a0"), RecursionKind.Recursive, Some("a0")),
        (Identifier.Name("c"), RecursionKind.Recursive, Some("a0")),
        (Identifier.Name("a1"), RecursionKind.Recursive, Some("a1")),
        (Identifier.Name("d"), RecursionKind.Recursive, Some("a1")),
        (Identifier.Name("a"), RecursionKind.Recursive, None)
      )
      assertEquals(up1, expectl1)
    }
  }

  test("non-Predef constructor named True is not canonicalized as bool True") {
    val branches = mainBranches("""#
enum LocalBool: True, False

main = match True:
  case x if True: x
  case _: False
""")

    branches.head.guard match {
      case Some(Expr.Global(p, Identifier.Constructor("True"), _))
          if p == TestUtils.testPackage =>
        ()
      case other =>
        fail(s"expected local True guard to remain guarded, got: $other")
    }
  }

  test("no-arg call syntax desugars to an explicit unit argument") {
    assertMainDesugarsAs(
      """main = later()""",
      """main = later(())"""
    )
    assertMainDesugarsAs(
      """main = later()()""",
      """main = later(())(())"""
    )
  }

  test("if/elif desugars to one match with guarded false branches") {
    val code =
      """main = if c1:
  t1
elif c2:
  t2
elif c3:
  t3
else:
  e"""
    val truePat = Pattern.PositionalStruct(
      (PackageName.PredefName, Identifier.Constructor("True")),
      Nil
    )
    val falsePat = Pattern.PositionalStruct(
      (PackageName.PredefName, Identifier.Constructor("False")),
      Nil
    )

    val branchList = mainBranches(code).toList
    assertEquals(branchList.length, 4)

    assertEquals(branchList(0).pattern, truePat)
    assertEquals(branchList(0).guard, None)
    assertEquals(localName(branchList(0).expr), "t1")

    assertEquals(branchList(1).pattern, falsePat)
    assertEquals(branchList(1).guard.map(localName), Some("c2"))
    assertBoolGuardLocal(branchList(1), "c2")
    assertEquals(localName(branchList(1).expr), "t2")

    assertEquals(branchList(2).pattern, falsePat)
    assertEquals(branchList(2).guard.map(localName), Some("c3"))
    assertBoolGuardLocal(branchList(2), "c3")
    assertEquals(localName(branchList(2).expr), "t3")

    assertEquals(branchList(3).pattern, falsePat)
    assertEquals(branchList(3).guard, None)
    assertEquals(localName(branchList(3).expr), "e")
  }

  test("shorthand match branches lower as wildcard branches in order") {
    assertMainDesugarsAs(
      """main = match foo:
        |  if cond: yes
        |  case (x, _): x
        |  if bar matches (y, _): y
        |  else: no
        |""".stripMargin,
      """main = match foo:
        |  case _ if cond: yes
        |  case (x, _): x
        |  case _ if bar matches (y, _): y
        |  case _: no
        |""".stripMargin
    )
  }

  test(
    "plain boolean match guards lower as BoolGuard while unguarded branches stay empty"
  ) {
    val branchList = mainBranches(
      """main = match foo:
        |  case x if cond:
        |    yes
        |  case _:
        |    no
        |""".stripMargin
    ).toList

    assertEquals(branchList.length, 2)
    assertBoolGuardLocal(branchList.head, "cond")
    assertEquals(branchList.last.guardNode, None)
  }

  test(
    "top-level conditional match branch guards lower as MatchGuard and preserve annotations"
  ) {
    val branchList = mainBranches(
      """main = match foo:
        |  case x if ((x matches (even_x, _)) : Int):
        |    even_x
        |  case y if cond:
        |    y
        |  case z if z matches matched_z:
        |    matched_z
        |  case _:
        |    miss
        |""".stripMargin
    ).toList

    assertEquals(branchList.length, 4)
    assertMatchGuardLocal(
      branchList.head,
      expectedArg = "x",
      expectedBound = "even_x",
      expectCheckExpr = true
    )
    assertBoolGuardLocal(branchList(1), "cond")
    assertMatchGuardLocal(
      branchList(2),
      expectedArg = "z",
      expectedBound = "matched_z",
      expectCheckExpr = false
    )
    assert(branchList(2).isEffectivelyUnguarded)
    assertEquals(branchList.last.guardNode, None)
  }

  test("conditional matches in if/elif desugar to nested matches") {
    assertMainDesugarsAs(
      """main = if foo matches (a, _):
        |  fn(a)
        |elif bar matches (_, b):
        |  gn(b)
        |else:
        |  h
        |""".stripMargin,
      """main = match foo:
        |  case (a, _): fn(a)
        |  case _:
        |    match bar:
        |      case (_, b): gn(b)
        |      case _: h
        |""".stripMargin
    )
  }

  test(
    "mixed boolean and conditional chains lower with a nested fallback match"
  ) {
    assertMainDesugarsAs(
      """main = if c1:
        |  t1
        |elif foo matches (a, _):
        |  fn(a)
        |else:
        |  h
        |""".stripMargin,
      """main = if c1:
        |  t1
        |else:
        |  match foo:
        |    case (a, _): fn(a)
        |    case _: h
        |""".stripMargin
    )

    assertMainDesugarsAs(
      """main = if foo matches (a, _):
        |  fn(a)
        |elif c1:
        |  t1
        |else:
        |  h
        |""".stripMargin,
      """main = match foo:
        |  case (a, _): fn(a)
        |  case _:
        |    if c1:
        |      t1
        |    else:
        |      h
        |""".stripMargin
    )
  }

  test(
    "conditional matches ternary and guarded forms desugar like explicit matches"
  ) {
    assertMainDesugarsAs(
      """main = fn(a) if foo matches (a, _) else h""",
      """main = match foo:
        |  case (a, _): fn(a)
        |  case _: h
        |""".stripMargin
    )

    assertMainDesugarsAs(
      """main = fn(a) if (foo matches (a, _) if pred(a)) else h""",
      """main = match foo:
        |  case (a, _) if pred(a): fn(a)
        |  case _: h
        |""".stripMargin
    )
  }

  test(
    "a local `p as n = value` binding converts value once and matches p against it"
  ) {
    // the value is bound once to a fresh synthetic name, each name aliases
    // it, and p is matched against it, rather than against a second copy of
    // value inside the scope of n
    val n = Identifier.Name("n")
    val m = Identifier.Name("m")
    val nr = RecursionKind.NonRecursive
    val valueSrc = "[1, *n]"

    // the body of `def main(n): ...`, where n is an argument
    def mainBody(code: String): Expr[Declaration] =
      mainExpr(code) match {
        case Expr.Lambda(_, body, _) => body
        case other                   => fail(s"expected a lambda, got: $other")
      }

    val value = mainBody(s"""def main(n):
  $valueSrc""").eraseTags

    def bindingMain(binding: String): String =
      s"""def main(n):
  $binding = $valueSrc
  t"""

    def isFresh(v: Bindable): Boolean = Identifier.isSynthetic(v)

    mainBody(bindingMain("[*t] as n")).eraseTags match {
      case Expr.Let(
            v,
            rhs,
            Expr.Let(
              `n`,
              Expr.Local(v1, _),
              Expr.Match(Expr.Local(v2, _), _, _),
              `nr`,
              _
            ),
            `nr`,
            _
          ) if isFresh(v) && v1 == v && v2 == v =>
        assertEquals(rhs, value)
      case other => fail(s"unexpected desugaring: $other")
    }

    // a name under a name aliases the same value
    mainBody(bindingMain("(([*t] as m) as n)")).eraseTags match {
      case Expr.Let(
            v,
            rhs,
            Expr.Let(
              `n`,
              Expr.Local(v1, _),
              Expr.Let(
                `m`,
                Expr.Local(v2, _),
                Expr.Match(Expr.Local(v3, _), _, _),
                `nr`,
                _
              ),
              `nr`,
              _
            ),
            `nr`,
            _
          ) if isFresh(v) && List(v1, v2, v3).forall(_ == v) =>
        assertEquals(rhs, value)
      case other => fail(s"unexpected desugaring: $other")
    }

    // an annotation over the name annotates the value n is bound to
    mainBody(bindingMain("(([*t] as n): List[Int])")).eraseTags match {
      case Expr.Let(
            v,
            Expr.Annotation(rhs, _, _),
            Expr.Let(
              `n`,
              Expr.Local(v1, _),
              Expr.Match(Expr.Local(v2, _), _, _),
              `nr`,
              _
            ),
            `nr`,
            _
          ) if isFresh(v) && v1 == v && v2 == v =>
        assertEquals(rhs, value)
      case other => fail(s"unexpected desugaring: $other")
    }

    // an annotation under the name annotates what p matches, as in a match
    // branch, so n keeps the value's own type
    mainBody(bindingMain("(([*t]: List[Int]) as n)")).eraseTags match {
      case Expr.Let(
            v,
            rhs,
            Expr.Let(
              `n`,
              Expr.Local(v1, _),
              Expr.Match(
                Expr.Annotation(Expr.Local(v2, _), _, _),
                _,
                _
              ),
              `nr`,
              _
            ),
            `nr`,
            _
          ) if isFresh(v) && v1 == v && v2 == v =>
        assertEquals(rhs, value)
      case other => fail(s"unexpected desugaring: $other")
    }

    // a name under an annotation under a name: the annotated value gets a
    // second fresh name, so the inner binding doesn't shadow the outer one
    mainBody(bindingMain("((([*t] as m): List[Int]) as n)")).eraseTags match {
      case Expr.Let(
            v,
            rhs,
            Expr.Let(
              `n`,
              Expr.Local(v1, _),
              Expr.Let(
                w,
                Expr.Annotation(Expr.Local(v2, _), _, _),
                Expr.Let(
                  `m`,
                  Expr.Local(w1, _),
                  Expr.Match(Expr.Local(w2, _), _, _),
                  `nr`,
                  _
                ),
                `nr`,
                _
              ),
              `nr`,
              _
            ),
            `nr`,
            _
          )
          if isFresh(v) && isFresh(w) && v != w &&
            v1 == v && v2 == v && w1 == w && w2 == w =>
        assertEquals(rhs, value)
      case other => fail(s"unexpected desugaring: $other")
    }

    // however deeply names and annotations alternate, and across a chain of
    // such bindings, each synthetic binder has its own name, so none
    // shadows another
    def syntheticLets(e: Expr[Unit]): List[Bindable] =
      e match {
        case Expr.Let(arg, ex, in, _, _) =>
          (if (isFresh(arg)) arg :: Nil else Nil) :::
            syntheticLets(ex) ::: syntheticLets(in)
        case Expr.Annotation(ex, _, _) => syntheticLets(ex)
        case Expr.Generic(_, in)       => syntheticLets(in)
        case Expr.App(fn, args, _)     =>
          (fn :: args.toList).flatMap(syntheticLets)
        case Expr.Lambda(_, body, _)             => syntheticLets(body)
        case Expr.MatchExpr(_, arg, branches, _) =>
          syntheticLets(arg) ::: branches.toList.flatMap(b =>
            syntheticLets(b.expr)
          )
        case Expr.Local(_, _) | Expr.Global(_, _, _) | Expr.Literal(_, _) =>
          Nil
      }

    val chain = mainBody("""def main(n):
  (((((([*t]: List[Int]) as y): List[Int]) as z): List[Int]) as x) = [1, *n]
  ((([*u] as m): List[Int]) as k) = [2, *x]
  [*w] as j = [3, *k]
  (t, y, z, u, m, w, j)""").eraseTags
    val binders = syntheticLets(chain)
    // three levels in the first binding, two in the second, one in the third
    assertEquals(binders.length, 6, binders)
    assertEquals(binders.distinct.length, 6, binders)

    // errors about what p matches point at the value
    val code = bindingMain("[*t] as n")
    val valueStart = code.indexOf(valueSrc)
    mainBody(code) match {
      case Expr.Let(
            _,
            _,
            Expr.Let(_, _, Expr.Match(Expr.Local(_, tag), _, _), _, _),
            _,
            _
          ) =>
        assertEquals(
          tag.region,
          Region(valueStart, valueStart + valueSrc.length)
        )
      case other => fail(s"unexpected desugaring: $other")
    }
  }

  test("zero-arg defs desugar to explicit unit-pattern defs") {
    assertMainDesugarsAs(
      """def later():
  1
main = later()""",
      """def later(()):
  1
main = later(())"""
    )
  }

  private def mainWithPredef(code: String): Expr[Unit] =
    mainOf(TestUtils.sourceConvertedProgramWithPredefOf(code)).eraseTags

  test("dict literals desugar to add_Dict calls in source order") {
    // Later duplicate keys must replace earlier ones, exactly as chained
    // add_Dict calls do, so the literal must insert entries left to right.
    val genEntries = for {
      size <- Gen.choose(0, 8)
      entries <- Gen.listOfN(
        size,
        Gen.zip(Gen.oneOf("a", "b", "c"), Gen.choose(0, 10))
      )
    } yield entries

    def law(entries: List[(String, Int)]): Unit = {
      val literal = entries
        .map { case (key, value) => s"\"$key\": $value" }
        .mkString("{", ", ", "}")
      val inserted = entries.foldLeft("string_Dict") {
        case (dict, (key, value)) => s"$dict.add_Dict(\"$key\", $value)"
      }
      assertEquals(
        mainWithPredef(s"main = $literal"),
        mainWithPredef(s"main = $inserted")
      )
    }

    law(Nil)
    law(List("a" -> 1))
    law(List("a" -> 1, "b" -> 2, "a" -> 3))

    forAll(genEntries)(law)
  }

  test("dict comprehensions default to the shared string_Dict") {
    val body = "int_to_String(x): x for x in [1, 2]"
    assertEquals(
      mainWithPredef(s"main = {$body}"),
      mainWithPredef(s"main = {$body, ..string_Dict}")
    )
  }

  test("dict updates use the base once, outside the comprehension step") {
    val base = "int_Dict.add_Dict(0, 10)"
    assertEquals(
      mainWithPredef(s"main = {1: 20, 1: 30, ..$base}"),
      mainWithPredef(s"main = $base.add_Dict(1, 20).add_Dict(1, 30)")
    )

    val comp = mainWithPredef(
      s"main = {x: x for x in [1, 2] if eq_Int(x, 1), ..$base}"
    )
    comp match {
      case Expr.App(
            Expr.Global(pack, Identifier.Name("foldl_List"), _),
            NonEmptyList(_, start :: step :: Nil),
            _
          ) =>
        assertEquals(pack, PackageName.PredefName)
        assertEquals(start, mainWithPredef(s"main = $base"))
        val seed = (pack, Identifier.Name("int_Dict"))
        assert(!Expr.globalRefs(step).contains(seed))
      case other => fail(s"expected a dictionary fold, got $other")
    }
  }

  test("set literals desugar to add_Set calls in source order") {
    // A later item must replace an earlier one that compares equal, exactly
    // as chained add_Set calls do, so the literal must add items left to
    // right.
    val genItems: Gen[List[String]] = for {
      n <- Gen.choose(1, 6)
      items <- Gen.listOfN(n, Gen.oneOf("a", "b", "c"))
    } yield items

    def law(items: List[String]): Unit = {
      val quoted = items.map(item => s"\"$item\"")
      val literal = quoted.mkString("{", ", ", "}")
      val added = quoted.foldLeft("string_Set") { (set, item) =>
        s"$set.add_Set($item)"
      }
      assertEquals(
        mainWithPredef(s"main = $literal"),
        mainWithPredef(s"main = $added"),
        s"literal: $literal"
      )
    }

    law(List("a", "b", "a"))
    forAll(genItems)(law)
  }

  test("set comprehensions default to the shared string_Set") {
    val body = "int_to_String(x) for x in [1, 2]"
    assertEquals(
      mainWithPredef(s"main = {$body}"),
      mainWithPredef(s"main = {$body, ..string_Set}")
    )
  }

  test("set updates use the base once, outside the comprehension step") {
    val base = "int_Set.add_Set(0)"
    assertEquals(
      mainWithPredef(s"main = {1, 2, 1, ..$base}"),
      mainWithPredef(s"main = $base.add_Set(1).add_Set(2).add_Set(1)")
    )

    val comp = mainWithPredef(
      s"main = {x for x in [1, 2] if eq_Int(x, 1), ..$base}"
    )
    comp match {
      case Expr.App(
            Expr.Global(pack, Identifier.Name("foldl_List"), _),
            NonEmptyList(_, start :: step :: Nil),
            _
          ) =>
        assertEquals(pack, PackageName.PredefName)
        assertEquals(start, mainWithPredef(s"main = $base"))
        val seed = (pack, Identifier.Name("int_Set"))
        assert(!Expr.globalRefs(step).contains(seed))
        // Each step adds one item to the set built so far.
        val addSet = (pack, Identifier.Name("add_Set"))
        assert(Expr.globalRefs(step).contains(addSet))
      case other => fail(s"expected a set fold, got $other")
    }
  }

  test("constructor empty-parens syntax is rejected in source conversion") {
    val errs = conversionErrors("""#
struct Foo
main = Foo()
""")

    assert(
      errs.exists {
        case SourceConverter.ConstructorEmptyParens(
              Identifier.Constructor("Foo"),
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing ConstructorEmptyParens in errors: $errs"
    )
  }

  test("left-apply desugars by appending continuation to the outermost apply") {
    val examples = List(
      (
        """main = foo(a, b)""",
        """main = foo(a, b)"""
      ),
      (
        """main = x.await()""",
        """main = x.await()"""
      ),
      (
        """main = (
  p <- foo(a, b)
  p
)""",
        """main = foo(a, b, p -> p)"""
      ),
      (
        """main = (
  p <- foo(a)(b)
  p
)""",
        """main = foo(a)(b, p -> p)"""
      ),
      (
        """main = (
  p <- x.await()
  p
)""",
        """main = await(x, p -> p)"""
      ),
      (
        """main = (
  p <- x.await().map(f)
  p
)""",
        """main = map(await(x), f, p -> p)"""
      ),
      (
        """main = (
  p <- (foo(a))
  p
)""",
        """main = foo(a, p -> p)"""
      )
    )

    examples.foreach { case (actual, expected) =>
      assertMainDesugarsAs(actual, expected)
    }
  }

  test("record constructors fill omitted fields with default helpers") {
    val expr = stripWrapperExpr(mainExpr("""#
struct S(a: Int = 1, b: Int, c: Int = 3)
main = S { b: 2 }
"""))

    expr match {
      case Expr.App(
            Expr.Global(pack, Identifier.Constructor("S"), _),
            args,
            _
          ) =>
        assertEquals(pack, TestUtils.testPackage)
        val argList = args.toList
        assertEquals(argList.length, 3)

        def assertSyntheticGlobal(in: Expr[Declaration]): Unit =
          stripWrapperExpr(in) match {
            case Expr.Global(p, b: Identifier.Bindable, _) =>
              assertEquals(p, TestUtils.testPackage)
              assert(
                Identifier.isSynthetic(b),
                s"expected synthetic binding, got: $b"
              )
            case other =>
              fail(s"expected synthetic global, got: $other")
          }

        assertSyntheticGlobal(argList(0))
        stripWrapperExpr(argList(1)) match {
          case Expr.Literal(lit, _) =>
            assertEquals(lit, Lit.fromInt(2))
          case other =>
            fail(s"expected explicit literal argument, got: $other")
        }
        assertSyntheticGlobal(argList(2))
      case other =>
        fail(s"expected constructor application, got: $other")
    }
  }

  test("positional constructor calls do not use default filling") {
    val expr = stripWrapperExpr(mainExpr("""#
struct S(a: Int = 1, b: Int = 2)
main = S(9)
"""))

    expr match {
      case Expr.App(
            Expr.Global(_, Identifier.Constructor("S"), _),
            args,
            _
          ) =>
        assertEquals(args.length, 1)
      case other =>
        fail(s"expected constructor application, got: $other")
    }
  }

  test(
    "record update desugars to a single-branch match for single-constructor structs"
  ) {
    val expr = stripWrapperExpr(mainExpr("""#
struct Foo(a, b, c)
base = Foo(1, 2, 3)
main = Foo { b: 9, ..base }
"""))

    expr match {
      case Expr.Match(scrutinee, branches, _) =>
        assertEquals(branches.length, 1)
        stripWrapperExpr(scrutinee) match {
          case Expr.Global(p, Identifier.Name("base"), _) =>
            assertEquals(p, TestUtils.testPackage)
          case other =>
            fail(s"expected base scrutinee, got: $other")
        }

        val branch = branches.head
        branch.pattern match {
          case Pattern.PositionalStruct(
                (pack, Identifier.Constructor("Foo")),
                List(aPat, bPat, cPat)
              ) =>
            assertEquals(pack, TestUtils.testPackage)
            val aName = aPat match {
              case Pattern.Var(v) => v
              case other          =>
                fail(s"expected var pattern for field a, got: $other")
            }
            assertEquals(bPat, Pattern.WildCard)
            val cName = cPat match {
              case Pattern.Var(v) => v
              case other          =>
                fail(s"expected var pattern for field c, got: $other")
            }

            branch.expr match {
              case Expr.App(
                    Expr.Global(p, Identifier.Constructor("Foo"), _),
                    args,
                    _
                  ) =>
                assertEquals(p, TestUtils.testPackage)
                val argList = args.toList
                assertEquals(argList.length, 3)

                stripWrapperExpr(argList(0)) match {
                  case Expr.Local(v, _) => assertEquals(v, aName)
                  case other            =>
                    fail(s"expected copied local for field a, got: $other")
                }
                stripWrapperExpr(argList(1)) match {
                  case Expr.Literal(lit, _) =>
                    assertEquals(lit, Lit.fromInt(9))
                  case other =>
                    fail(s"expected explicit literal for field b, got: $other")
                }
                stripWrapperExpr(argList(2)) match {
                  case Expr.Local(v, _) => assertEquals(v, cName)
                  case other            =>
                    fail(s"expected copied local for field c, got: $other")
                }
              case other =>
                fail(s"expected rebuilt Foo constructor, got: $other")
            }
          case other =>
            fail(s"expected Foo positional pattern, got: $other")
        }
      case other =>
        fail(s"expected match expression, got: $other")
    }
  }

  test("record update supports shorthand explicit fields") {
    val code = """#
struct Foo(a, b, c)
a = 9
base = Foo(1, 2, 3)
main = Foo { a, ..base }
"""

    assertEquals(conversionErrors(code), Nil)

    mainBranches(code).head.expr match {
      case Expr.App(
            Expr.Global(_, Identifier.Constructor("Foo"), _),
            args,
            _
          ) =>
        val argList = args.toList
        stripWrapperExpr(argList(0)) match {
          case Expr.Global(p, Identifier.Name("a"), _) =>
            assertEquals(p, TestUtils.testPackage)
          case other =>
            fail(
              s"expected shorthand field `a` to resolve to global, got: $other"
            )
        }
      case other =>
        fail(s"expected rebuilt Foo constructor, got: $other")
    }
  }

  test("record update errors on non-single-constructor enum types") {
    val errs = conversionErrors("""#
enum Foo:
  A(a, b)
  B(v)
base = A(1, 2)
main = A { a: 3, ..base }
""")

    assert(
      errs.exists {
        case SourceConverter.RecordUpdateRequiresSingleConstructor(
              Identifier.Constructor("A"),
              TypeName(Identifier.Constructor("Foo")),
              2,
              _,
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing RecordUpdateRequiresSingleConstructor in errors: $errs"
    )
  }

  test("record update errors when no fields are sourced from base") {
    val errs = conversionErrors("""#
struct Foo(a, b)
base = Foo(1, 2)
main = Foo { a: 3, b: 4, ..base }
""")

    assert(
      errs.exists {
        case SourceConverter.RecordUpdateNoFieldsFromBase(
              Identifier.Constructor("Foo"),
              _,
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing RecordUpdateNoFieldsFromBase in errors: $errs"
    )
  }

  test("record update errors when there are no explicit field overrides") {
    val errs = conversionErrors("""#
struct Foo(a, b)
base = Foo(1, 2)
main = Foo { ..base }
""")

    assert(
      errs.exists {
        case SourceConverter.RecordUpdateRequiresExplicitField(
              Identifier.Constructor("Foo"),
              _,
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing RecordUpdateRequiresExplicitField in errors: $errs"
    )
  }

  test(
    "record update duplicate fields report an error and use last-write-wins"
  ) {
    val code = """#
struct Foo(a, b)
base = Foo(1, 2)
main = Foo { a: 3, a: 4, ..base }
"""
    val errs = conversionErrors(code)

    assert(
      errs.exists {
        case SourceConverter.RecordUpdateDuplicateField(
              Identifier.Constructor("Foo"),
              _,
              duplicated,
              _
            ) =>
          duplicated.toList.contains(Identifier.Name("a"))
        case _ =>
          false
      },
      s"missing RecordUpdateDuplicateField in errors: $errs"
    )

    mainBranches(code).head.expr match {
      case Expr.App(
            Expr.Global(_, Identifier.Constructor("Foo"), _),
            args,
            _
          ) =>
        stripWrapperExpr(args.toList.head) match {
          case Expr.Literal(lit, _) =>
            assertEquals(lit, Lit.fromInt(4))
          case other =>
            fail(s"expected last explicit `a` value to win, got: $other")
        }
      case other =>
        fail(s"expected rebuilt Foo constructor, got: $other")
    }
  }

  test(
    "record update duplicate fields listed once even with repeated duplicates"
  ) {
    val code = """#
struct Foo(a, b)
base = Foo(1, 2)
main = Foo { a: 3, a: 4, a: 5, ..base }
"""
    val errs = conversionErrors(code)

    val dups = errs.collect {
      case SourceConverter.RecordUpdateDuplicateField(
            Identifier.Constructor("Foo"),
            _,
            duplicated,
            _
          ) =>
        duplicated.toList
    }

    assertEquals(dups, List(List(Identifier.Name("a"))))

    mainBranches(code).head.expr match {
      case Expr.App(
            Expr.Global(_, Identifier.Constructor("Foo"), _),
            args,
            _
          ) =>
        stripWrapperExpr(args.toList.head) match {
          case Expr.Literal(lit, _) =>
            assertEquals(lit, Lit.fromInt(5))
          case other =>
            fail(s"expected final explicit `a` value to win, got: $other")
        }
      case other =>
        fail(s"expected rebuilt Foo constructor, got: $other")
    }
  }

  test("record update retains unexpected-field validation behavior") {
    val errs = conversionErrors("""#
struct Foo(a, b)
base = Foo(1, 2)
main = Foo { a: 3, nope: 4, ..base }
""")

    assert(
      errs.exists {
        case SourceConverter.UnexpectedField(
              Identifier.Constructor("Foo"),
              _,
              unexpected,
              expected,
              _
            ) =>
          unexpected.toList.contains(Identifier.Name("nope")) &&
          expected == List(Identifier.Name("a"), Identifier.Name("b"))
        case _ =>
          false
      },
      s"missing UnexpectedField in errors: $errs"
    )
  }

  test("constructor defaults cannot reference constructor parameters") {
    val errs = conversionErrors("""#
struct S(a: Int, b: Int = a)
main = S { a: 1 }
""")

    assert(
      errs.exists {
        case SourceConverter.ConstructorDefaultReferencesParam(
              Identifier.Constructor("S"),
              Identifier.Name("b"),
              Identifier.Name("a"),
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing ConstructorDefaultReferencesParam in errors: $errs"
    )
  }

  test("constructor defaults cannot reference later top-level bindings") {
    val errs = conversionErrors("""#
struct S(a: Int = later)
later = 1
main = S {}
""")

    assert(
      errs.exists {
        case SourceConverter.ConstructorDefaultOutOfScope(
              Identifier.Constructor("S"),
              Identifier.Name("a"),
              Identifier.Name("later"),
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing ConstructorDefaultOutOfScope in errors: $errs"
    )
  }

  test(
    "constructor defaults may reference earlier top-level values and earlier defaults"
  ) {
    val code = """#
enum I:
  I1
seed = I1
struct Foo(a: I = seed)
struct Bar(f: Foo = Foo { })
main = Bar { }
"""

    assertEquals(conversionErrors(code), Nil)

    val fooDefault = defaultBindingAt(code, Identifier.Constructor("Foo"), 0)
    val barDefault = defaultBindingAt(code, Identifier.Constructor("Bar"), 0)
    val program = convertProgram(code)

    val fooHelperExpr = program
      .getLet(fooDefault)
      .getOrElse(
        fail(s"missing helper binding for ${fooDefault.sourceCodeRepr}")
      )
      ._2
    val barHelperExpr = program
      .getLet(barDefault)
      .getOrElse(
        fail(s"missing helper binding for ${barDefault.sourceCodeRepr}")
      )
      ._2

    assert(
      fooHelperExpr.globals.exists(g =>
        (g.pack == TestUtils.testPackage) && (g.name == Identifier.Name("seed"))
      ),
      s"expected helper ${fooDefault.sourceCodeRepr} to reference seed, got: $fooHelperExpr"
    )
    assert(
      barHelperExpr.globals.exists(g =>
        (g.pack == TestUtils.testPackage) && (g.name == (fooDefault: Identifier))
      ),
      s"expected helper ${barDefault.sourceCodeRepr} to reference helper ${fooDefault.sourceCodeRepr}, got: $barHelperExpr"
    )
  }

  test("constructor defaults require explicit type annotations") {
    val errs = conversionErrors("""#
struct S(a = 1)
main = S {}
""")

    assert(
      errs.exists {
        case SourceConverter.ConstructorDefaultRequiresTypeAnnotation(
              Identifier.Constructor("S"),
              Identifier.Name("a"),
              _
            ) =>
          true
        case _ =>
          false
      },
      s"missing ConstructorDefaultRequiresTypeAnnotation in errors: $errs"
    )
  }

  test("default helper naming is stable across default body changes") {
    val ctor = Identifier.Constructor("S")
    val expected =
      "_default$36294736f849c2349886d1d73449f07eec152f7063e7efdcf18e38b58f20dd4e"
    val d1 = defaultBindingAt(
      """#
struct S(a: Int = 1)
main = S {}
""",
      ctor,
      0
    )
    val d2 = defaultBindingAt(
      """#
struct S(a: Int = 2)
main = S {}
""",
      ctor,
      0
    )

    assertEquals(d1, d2)
    assertEquals(d1.sourceCodeRepr, expected)
    assertEquals(d2.sourceCodeRepr, expected)
  }

  test("default helper names for struct params are golden") {
    val code = """#
struct S(a: Int = 1, b: Int = 2)
main = S {}
"""
    val expected = List(
      "_default$36294736f849c2349886d1d73449f07eec152f7063e7efdcf18e38b58f20dd4e",
      "_default$6c758775f4a15b41049ac536a8e9acbf6b0f23735edde50976ee815531afe650"
    )
    val actual = List(
      defaultBindingAt(code, Identifier.Constructor("S"), 0).sourceCodeRepr,
      defaultBindingAt(code, Identifier.Constructor("S"), 1).sourceCodeRepr
    )

    assertEquals(actual, expected)
  }

  test("default helper names for enum constructor params are golden") {
    val code = """#
enum E:
  A(x: Int = 1)
  B(y: String = "")
main = A {}
"""
    val expected = List(
      "_default$65c012a00b9f18e2b592cdca73543d7addbd8824c51ed8da36f0bd46f141424a",
      "_default$c2d538919e2883cb892e2c9b039ab4bdb14f8d47543f7c8af96f5b698b5205e3"
    )
    val actual = List(
      defaultBindingAt(code, Identifier.Constructor("A"), 0).sourceCodeRepr,
      defaultBindingAt(code, Identifier.Constructor("B"), 0).sourceCodeRepr
    )

    assertEquals(actual, expected)
  }

  test("default helper names for generic default param are golden") {
    val code = """#
struct G[a](x: Option[a] = None)
"""
    val expected =
      "_default$43205cc34d8d5b50a14c22ce333dd339473994c654f3d567f702deb279f65967"
    val actual =
      defaultBindingAt(code, Identifier.Constructor("G"), 0).sourceCodeRepr

    assertEquals(actual, expected)
  }

  test(
    "generic default helper naming is stable across type parameter renaming"
  ) {
    val codeA = """#
struct Foo[a](opt: Option[a] = None)
"""
    val codeB = """#
struct Foo[b](opt: Option[b] = None)
"""

    assertSameDefaultBindingName(codeA, codeB, Identifier.Constructor("Foo"), 0)
  }

  test("generic default helper naming is stable across many alpha renames") {
    val names = List("a", "b", "with_t", "x", "value", "qq")
    val ctor = Identifier.Constructor("Foo")
    val mkCode = (tv: String) => s"""#
struct Foo[$tv](opt: Option[$tv] = None)
"""

    val base = defaultBindingNameAt(mkCode(names.head), ctor, 0)
    names.foreach { tv =>
      val next = defaultBindingNameAt(mkCode(tv), ctor, 0)
      assertEquals(
        next,
        base,
        s"type parameter rename changed default hash: $tv"
      )
    }
  }

  test("generic default helper naming is stable for multiple type parameters") {
    val codeAB = """#
struct Foo[a, b](pair: (Option[a], Option[b]) = (None, None))
"""
    val codeXY = """#
struct Foo[x, y](pair: (Option[x], Option[y]) = (None, None))
"""

    assertSameDefaultBindingName(
      codeAB,
      codeXY,
      Identifier.Constructor("Foo"),
      0
    )
  }

  test("generic default helper naming is stable in nested function types") {
    val codeA = """#
struct Foo[a](fn: a -> Option[a] = x -> None)
"""
    val codeT = """#
struct Foo[t](fn: t -> Option[t] = y -> None)
"""

    assertSameDefaultBindingName(codeA, codeT, Identifier.Constructor("Foo"), 0)
  }

  test("generic default helper naming ignores explicit vs implicit * kind") {
    val codeImplicit = """#
struct Foo[a](opt: Option[a] = None)
"""
    val codeExplicit = """#
struct Foo[a: *](opt: Option[a] = None)
"""

    assertSameDefaultBindingName(
      codeImplicit,
      codeExplicit,
      Identifier.Constructor("Foo"),
      0
    )
  }

  test(
    "generic default helper naming is stable for equivalent type-arg parenthesization"
  ) {
    val codeFlat = """#
struct Foo[a](opt: Option[Option[a]] = None)
"""
    val codeParen = """#
struct Foo[a](opt: Option[(Option[a])] = None)
"""

    assertSameDefaultBindingName(
      codeFlat,
      codeParen,
      Identifier.Constructor("Foo"),
      0
    )
  }

  test(
    "generic default helper naming is stable for equivalent function parenthesization"
  ) {
    val codeFlat = """#
struct Foo[a](fn: a -> Option[a] -> Option[a] = x -> y -> None)
"""
    val codeParen = """#
struct Foo[a](fn: a -> (Option[a] -> Option[a]) = x -> y -> None)
"""

    assertSameDefaultBindingName(
      codeFlat,
      codeParen,
      Identifier.Constructor("Foo"),
      0
    )
  }

  test(
    "generic default helper naming is stable for equivalent tuple parenthesization"
  ) {
    val codeFlat = """#
struct Foo[a, b](pair: (Option[a], Option[b]) = (None, None))
"""
    val codeParen = """#
struct Foo[a, b](pair: ((Option[a]), (Option[b])) = (None, None))
"""

    assertSameDefaultBindingName(
      codeFlat,
      codeParen,
      Identifier.Constructor("Foo"),
      0
    )
  }

  test("generic default helper naming is stable under forall binder renaming") {
    val codeA = """#
struct Foo[a](fn: forall t. t -> Option[a] = x -> None)
"""
    val codeB = """#
struct Foo[a](fn: forall z. z -> Option[a] = y -> None)
"""

    assertSameDefaultBindingName(codeA, codeB, Identifier.Constructor("Foo"), 0)
  }

  test(
    "enum branch existential default helper naming is stable across branch type-parameter renaming"
  ) {
    val codeB = """#
enum FreeF[a]:
  Pure(a: a)
  Mapped[b](opt: Option[b] = None, fn: b -> a)
"""
    val codeZ = """#
enum FreeF[a]:
  Pure(a: a)
  Mapped[z](opt: Option[z] = None, fn: z -> a)
"""

    assertSameDefaultBindingName(
      codeB,
      codeZ,
      Identifier.Constructor("Mapped"),
      0
    )
  }

  test(
    "enum branch existential default helper naming is stable across many renames"
  ) {
    val names = List("b", "x", "with_t", "inner", "elem")
    val ctor = Identifier.Constructor("Mapped")
    def mkCode(tv: String): String = s"""#
enum FreeF[a]:
  Pure(a: a)
  Mapped[$tv](opt: Option[$tv] = None, fn: $tv -> a)
"""

    val base = defaultBindingNameAt(mkCode(names.head), ctor, 0)
    names.foreach { tv =>
      val next = defaultBindingNameAt(mkCode(tv), ctor, 0)
      assertEquals(
        next,
        base,
        s"branch type parameter rename changed default hash: $tv"
      )
    }
  }

  test("generic struct defaults close non-canonical type variable names") {
    val code = """#
enum O[a]:
  N
  S(value: a)
struct G[with_t](x: O[with_t] = N)
main = G {}
"""

    assertEquals(conversionErrors(code), Nil)

    val helper = defaultBindingAt(code, Identifier.Constructor("G"), 0)
    val helperExpr = convertProgram(code)
      .getLet(helper)
      .getOrElse(fail(s"missing helper binding for ${helper.sourceCodeRepr}"))
      ._2

    def annotatedTypeOf(expr: Expr[Declaration]): Option[rankn.Type] =
      expr match {
        case Expr.Annotation(_, tpe, _) => Some(tpe)
        case Expr.Generic(_, in)        => annotatedTypeOf(in)
        case _                          => None
      }

    val actualType = annotatedTypeOf(helperExpr)
      .getOrElse(fail(s"missing annotation on helper expression: $helperExpr"))

    val withT = rankn.Type.Var.Bound("with_t")
    val oTy = rankn.Type.TyConst(
      rankn.Type.Const.Defined(
        TestUtils.testPackage,
        TypeName(Identifier.Constructor("O"))
      )
    )
    val expectedType = rankn.Type.forAll(
      List((withT, Kind.Type)),
      rankn.Type.TyApply(oTy, rankn.Type.TyVar(withT))
    )

    assert(
      actualType.sameAs(expectedType),
      s"expected helper type ${expectedType} but found ${actualType}"
    )
  }

  test("enum defaults to earlier constructors with polymorphic helper type") {
    val code = """#
enum MyList[a]:
  MyEmpty
  MyCons(head: a, tail: MyList[a] = MyEmpty)

main = MyCons { head: 1 }
"""

    assertEquals(conversionErrors(code), Nil)

    val helper = defaultBindingAt(code, Identifier.Constructor("MyCons"), 1)
    val helperExpr = convertProgram(code)
      .getLet(helper)
      .getOrElse(fail(s"missing helper binding for ${helper.sourceCodeRepr}"))
      ._2

    def annotatedTypeOf(expr: Expr[Declaration]): Option[rankn.Type] =
      expr match {
        case Expr.Annotation(_, tpe, _) => Some(tpe)
        case Expr.Generic(_, in)        => annotatedTypeOf(in)
        case _                          => None
      }

    val actualType = annotatedTypeOf(helperExpr)
      .getOrElse(fail(s"missing annotation on helper expression: $helperExpr"))

    val a = rankn.Type.Var.Bound("a")
    val myList = rankn.Type.TyConst(
      rankn.Type.Const.Defined(
        TestUtils.testPackage,
        TypeName(Identifier.Constructor("MyList"))
      )
    )
    val expectedType = rankn.Type.forAll(
      List((a, Kind.Type)),
      rankn.Type.TyApply(myList, rankn.Type.TyVar(a))
    )

    assert(
      actualType.sameAs(expectedType),
      s"expected helper type ${expectedType} but found ${actualType}"
    )
  }

  test(
    "nested def reuses outer type parameter instead of introducing inner generic"
  ) {
    val code = """#
def foo[a](lst: List[a]) -> Int:
  def loop(list: List[a], acc: Int) -> Int:
    match list:
      case []: acc
      case [_, *t]: loop(t, acc.add(1))
  loop(lst, 0)

main = foo([1, 2, 3])
"""

    val fooExpr = convertProgram(code)
      .getLet(Identifier.Name("foo"))
      .getOrElse(fail("expected a `foo` binding"))
      ._2

    val generics = genericBinders(fooExpr)
    assertEquals(generics.length, 1)
    assertEquals(generics.head.map(_._1.name).toList, List("a"))
  }

  test(
    "nested def reuses inferred outer type parameter instead of introducing inner generic"
  ) {
    val code = """#
def foo(lst: List[a]) -> Int:
  def loop(list: List[a], acc: Int) -> Int:
    match list:
      case []: acc
      case [_, *t]: loop(t, acc.add(1))
  loop(lst, 0)

main = foo([1, 2, 3])
"""

    val fooExpr = convertProgram(code)
      .getLet(Identifier.Name("foo"))
      .getOrElse(fail("expected a `foo` binding"))
      ._2

    val generics = genericBinders(fooExpr)
    assertEquals(generics.length, 1)
    assertEquals(generics.head.map(_._1.name).toList, List("a"))
  }

  test(
    "nested def with explicit inner type parameter introduces a second generic"
  ) {
    val code = """#
def foo(lst: List[a]) -> Int:
  def loop[a](list: List[a], acc: Int) -> Int:
    match list:
      case []: acc
      case [_, *t]: loop(t, acc.add(1))
  loop(lst, 0)

main = foo([1, 2, 3])
"""

    val fooExpr = convertProgram(code)
      .getLet(Identifier.Name("foo"))
      .getOrElse(fail("expected a `foo` binding"))
      ._2

    val generics = genericBinders(fooExpr)
    assertEquals(generics.length, 2)
    assertEquals(
      generics.map(_.map(_._1.name).toList),
      List(List("a"), List("a"))
    )
  }

  test(
    "nested defs quantify free type vars from MatchGuard wrapper annotations"
  ) {
    val code = """#
type AsBool[a] = Bool

def foo(x):
  def helper(y):
    match y:
      case _ if ((y matches matched) : AsBool[a]):
        0
      case _:
        1
  helper(x)

main = foo(1)
"""

    val fooExpr = convertProgram(code)
      .getLet(Identifier.Name("foo"))
      .getOrElse(fail("expected a `foo` binding"))
      ._2

    val generics = genericBinders(fooExpr)
    assertEquals(generics.length, 1)
    assertEquals(generics.head.map(_._1.name).toList, List("a"))
    firstMatchGuard(fooExpr) match {
      case Some(guard) =>
        assertEquals(guard.wholeGuardCheckExpr.isDefined, true)
      case None =>
        fail("expected nested helper to contain a MatchGuard")
    }
  }

  test(
    "nested defs quantify free type vars from MatchGuard guard-pattern annotations"
  ) {
    val code = """#
def foo(x):
  def helper(y):
    match y:
      case _ if y matches (_: a):
        0
      case _:
        1
  helper(x)

main = foo(1)
"""

    val fooExpr = convertProgram(code)
      .getLet(Identifier.Name("foo"))
      .getOrElse(fail("expected a `foo` binding"))
      ._2

    val generics = genericBinders(fooExpr)
    assertEquals(generics.length, 1)
    assertEquals(generics.head.map(_._1.name).toList, List("a"))
    firstMatchGuard(fooExpr) match {
      case Some(
            Expr.MatchGuard(
              _,
              Pattern.Annotation(
                Pattern.WildCard,
                rankn.Type.TyVar(a: rankn.Type.Var.Bound)
              ),
              None,
              _
            )
          ) =>
        assertEquals(a.name, "a")
      case other =>
        fail(
          s"expected MatchGuard with annotated wildcard pattern, got: $other"
        )
    }
  }
}
