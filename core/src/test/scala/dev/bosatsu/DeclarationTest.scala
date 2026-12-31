package dev.bosatsu

import cats.data.NonEmptyList
import org.scalacheck.Gen
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll

import Identifier.Bindable

import Parser.unsafeParse
import scala.util.hashing.MurmurHash3

class DeclarationTest extends munit.ScalaCheckSuite {

  import Generators.shrinkDecl

  override def scalaCheckTestParameters =
    // PropertyCheckConfiguration(minSuccessful = 5000)
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 200 else 20
    )
  // PropertyCheckConfiguration(minSuccessful = 50)

  implicit val emptyRegion: Region = Region(0, 0)

  val genDecl = Generators.genDeclaration(depth = 4)

  private val reservedNames =
    Set(
      "scrutinee",
      "guard_input",
      "guard_pred",
      "branch_body",
      "fallback",
      "target",
      "replacement"
    )

  private lazy val simpleNameGen: Gen[String] =
    Gen
      .nonEmptyListOf(Gen.alphaLowerChar)
      .map(_.mkString)
      .suchThat(n => !Declaration.keywords(n) && !reservedNames(n))

  lazy val genNonFree: Gen[Declaration.NonBinding] =
    genDecl.flatMap {
      case decl: Declaration.NonBinding if decl.freeVars.isEmpty =>
        Gen.const(decl)
      case _ => genNonFree
    }

  property("the hash each declaration keeps is the hash of its fields") {
    forAll(genDecl)(d => assertEquals(d.hashCode, MurmurHash3.caseClassHash(d)))
  }

  test("freeVarsSet is a subset of allVars") {
    forAll(genDecl) { decl =>
      val frees = decl.freeVars
      val av = decl.allNames
      val missing = frees -- av
      assert(
        missing.isEmpty,
        s"expression:\n\n${decl}\n\nallVars: $av\n\nfrees: $frees"
      )
    }
  }

  test("after substitution, a variable is no longer free") {
    forAll(genDecl, genNonFree) { (d0, d1) =>
      d0.freeVars.toList match {
        case Nil    => ()
        case b :: _ =>
          Declaration.substitute(b, d1, d0) match {
            case None =>
              // te1 has no free variables, this shouldn't fail
              assert(false)

            case Some(d0sub) =>
              val d0Str = d0.toDoc.render(80)
              val d1Str = d1.toDoc.render(80)
              val dSubStr = d0sub.toDoc.render(80)

              assert(
                !d0sub.freeVars.contains(b),
                s"subs:\n\n$d0Str\n\n===============\n\n$d1Str===============\n\n$dSubStr"
              )
          }
      }
    }
  }

  test("substituting a non-free variable is identity") {
    val genDNF: Gen[(Declaration, Bindable)] =
      genDecl.flatMap { decl =>
        val frees = decl.freeVars
        lazy val notFree: Gen[Bindable] =
          Generators.bindIdentGen.flatMap {
            case b if frees(b) => notFree
            case b             => Gen.const(b)
          }

        notFree.map((decl, _))
      }

    def law(b: Bindable, d1: Declaration.NonBinding, d0: Declaration) = {
      val frees = d0.freeVars

      // shrinking can cause us to call this law for free variables
      if (frees(b)) assert(true)
      else {
        val subsD0 = Declaration.substitute(b, d1, d0)
        if (subsD0.contains(d0)) assert(true)
        else {
          subsD0 match {
            case None      => assert(false, "substitute failed")
            case Some(sub) =>
              val left = sub.toDoc.render(80)
              val right = d0.toDoc.render(80)

              // there must be some diff
              val diffPos =
                left.iterator
                  .zip(right.iterator)
                  .zipWithIndex
                  .dropWhile { case ((a, b), _) => a == b }
                  .next()
                  ._2

              val line = ("=" * 80) + "\n\n"
              val leftAt = left.drop(diffPos).take(50)
              val rightAt = right.drop(diffPos).take(50)
              val diff = s"offset: $diffPos$line$leftAt\n\n$line$rightAt"
              val msg =
                s"left$line${left}\n\nright$line$right\n\ndiff$line$diff"
              assert(false, msg)
          }
        }
      }
    }

    val prop = forAll(genDNF, genNonFree) { case ((d0, b), d1) =>
      law(b, d1, d0)
    }

    val regressions: List[(Bindable, Declaration.NonBinding, Declaration)] =
      List {
        import Declaration._
        import Identifier.{Name, Constructor, Backticked}
        import OptIndent._

        val b = Identifier.Backticked("")
        val d1 = Literal(Lit.fromInt(0))
        val d0 = DefFn(
          DefStatement(
            Name("mfLjwok"),
            None,
            NonEmptyList.one(Pattern.Var(Name("foo")) :: Nil),
            None,
            (
              NotSameLine(Padding(10, Indented(10, Var(Backticked(""))))),
              Padding(
                10,
                Binding(
                  BindingStatement(
                    Pattern.Var(Backticked("")),
                    Var(Constructor("Rgt")),
                    Padding(
                      1,
                      DefFn(
                        DefStatement(
                          Backticked(""),
                          None,
                          NonEmptyList.one(
                            Pattern.Var(Name("bar")) :: Nil
                          ),
                          None,
                          (
                            NotSameLine(
                              Padding(
                                2,
                                Indented(4, Literal(Lit.fromInt(42)))
                              )
                            ),
                            Padding(
                              2,
                              DefFn(
                                DefStatement(
                                  Name("gkxAckqpatu"),
                                  None,
                                  NonEmptyList.one(
                                    Pattern.Var(Name("quux")) :: Nil
                                  ),
                                  Some(
                                    TypeRef.TypeName(
                                      TypeName(Constructor("Y"))
                                    )
                                  ),
                                  (
                                    NotSameLine(
                                      Padding(
                                        6,
                                        Indented(8, Literal(Lit("oimsu")))
                                      )
                                    ),
                                    Padding(2, Var(Name("j")))
                                  )
                                )
                              )
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )

        (b, d1, d0)
      }

    regressions.foreach { case (b, d1, d0) => law(b, d1, d0) }
    prop

  }

  test("substituting a free variable with itself is identity") {
    lazy val genFrees: Gen[(Declaration, Bindable)] =
      genDecl.flatMap { decl =>
        val frees = decl.freeVars.toList
        frees match {
          case Nil      => genFrees
          case nonEmpty => Gen.oneOf(nonEmpty).map((decl, _))
        }
      }

    def law(b: Bindable, d0: Declaration) = {
      val d1 = Declaration.Var(b)
      Declaration.substitute(b, d1, d0) match {
        case None =>
          // this mean the free variable is also shadowed
          // at some point
          ()
        case Some(res) => assertEquals(res, d0)
      }
    }

    val prop = forAll(genFrees) { case (d, b) => law(b, d) }

    val regressions: List[(String, String)] =
      List(
        ("Foo { a }", "a")
      )

    regressions.foreach { case (decl, v) =>
      val d = unsafeParse(Declaration.parser(""), decl)
      val bind = unsafeParse(Identifier.bindableParser, v)
      law(bind, d)
    }
    prop
  }

  test("test example substitutions") {
    def law(bStr: String, to: String, in: String, res: Option[String]) = {
      val d1 = unsafeParse(Declaration.parser(""), to)
      val d0 = unsafeParse(Declaration.parser(""), in)
      val resD = res.map(unsafeParse(Declaration.parser(""), _))
      val b = unsafeParse(Identifier.bindableParser, bStr)

      assertEquals(Declaration.substitute(b, d1.toNonBinding, d0), resD)
    }

    law(
      "b",
      "12",
      """x = b
x""",
      Some("""x = 12
x""")
    )

    law("b", "12", """[x for b in y]""", Some("""[x for b in y]"""))
    law("b", "12", """[b for z in y]""", Some("""[12 for z in y]"""))
    law("b", "12", """[b for b in b]""", Some("""[b for b in 12]"""))
    law("b", "12", """[b for b in b if b]""", Some("""[b for b in 12 if b]"""))
    law("b", "12", """Foo { b }""", Some("Foo { b: 12 }"))
    law("operator +", "add", "a + b + c", Some("add(add(a, b), c)"))
    law("operator +", "operator -", "a + b + c", Some("a - b - c"))
  }

  test("visiting a long infix declaration preserves its names and spelling") {
    val source = "x" + (" + x" * 5000)
    val decl = unsafeParse(Declaration.nonBindingParser(""), source)
    val names = Set[Bindable](Identifier.Name("x"), Identifier.Operator("+"))
    assertEquals(decl.freeVars.toSet, names)
    assertEquals(decl.allNames.toSet, names)
    val withoutRegions = decl.replaceRegions(Region.empty)
    assertEquals(decl.hashCode, withoutRegions.hashCode)
    val replaced = Declaration.substitute(
      Identifier.Name("x"),
      Declaration.Var(Identifier.Name("y")),
      withoutRegions
    )
    assertEquals(
      replaced.map(_.toDoc.render(80)),
      Some(source.replace('x', 'y'))
    )
  }

  test("conditional matches bind names only in their true arm") {
    def bind(name: String) = unsafeParse(Identifier.bindableParser, name)

    val decl = unsafeParse(
      Declaration.parser(""),
      """if foo matches Some(a):
        |  fn(a)
        |elif bar matches Some(b):
        |  gn(b)
        |else:
        |  h""".stripMargin
    )

    assertEquals(
      decl.freeVars.toSet,
      Set(bind("foo"), bind("fn"), bind("bar"), bind("gn"), bind("h"))
    )
    assert(decl.allNames(bind("a")))
    assert(decl.allNames(bind("b")))
  }

  test("substitute respects conditional matches scopes") {
    val target = unsafeParse(Identifier.bindableParser, "target")
    val y = unsafeParse(Identifier.bindableParser, "y")
    val xExpr = unsafeParse(Declaration.parser(""), "x").toNonBinding
    val zExpr = unsafeParse(Declaration.parser(""), "z").toNonBinding

    val masked =
      unsafeParse(
        Declaration.parser(""),
        """if opt matches Some(x):
          |  target
          |else:
          |  0""".stripMargin
      )

    assertEquals(Declaration.substitute(target, xExpr, masked), None)

    val original =
      unsafeParse(
        Declaration.parser(""),
        """if opt matches Some(x):
          |  x
          |else:
          |  y""".stripMargin
      )
    val expected =
      unsafeParse(
        Declaration.parser(""),
        """if opt matches Some(x):
          |  x
          |else:
          |  z""".stripMargin
      )

    assertEquals(Declaration.substitute(y, zExpr, original), Some(expected))
  }

  test(
    "substitution preserves shorthand and scopes bindings from an if guard"
  ) {
    val value = unsafeParse(Identifier.bindableParser, "value")
    val source = unsafeParse(
      Declaration.parser(""),
      """match input:
        |  if value matches Some(value): value
        |  else: value""".stripMargin
    )
    val replacement = unsafeParse(Declaration.parser(""), "other").toNonBinding
    val expected = unsafeParse(
      Declaration.parser(""),
      """match input:
        |  if other matches Some(value): value
        |  else: other""".stripMargin
    )

    assert(source.freeVars(value))
    assert(source.allNames(value))
    assertEquals(
      Declaration.substitute(value, replacement, source),
      Some(expected)
    )
  }

  test(
    "conditional match branch guards expose inner bindings only in that branch body"
  ) {
    val scrutinee = unsafeParse(Identifier.bindableParser, "scrutinee")
    val guardInput = unsafeParse(Identifier.bindableParser, "guard_input")
    val guardPred = unsafeParse(Identifier.bindableParser, "guard_pred")
    val branchBody = unsafeParse(Identifier.bindableParser, "branch_body")
    val fallback = unsafeParse(Identifier.bindableParser, "fallback")

    forAll(simpleNameGen, simpleNameGen) { (outer, inner) =>
      Prop.classify(outer == inner, "duplicate names skipped") {
        if (outer == inner) Prop.passed
        else {
          val decl = unsafeParse(
            Declaration.parser(""),
            s"""match scrutinee:
               |  case Some($outer) if guard_input matches Some($inner) if guard_pred($outer, $inner):
               |    branch_body($outer, $inner)
               |  case _:
               |    fallback""".stripMargin
          )

          assertEquals(
            decl.freeVars.toSet,
            Set(scrutinee, guardInput, guardPred, branchBody, fallback)
          )
          assert(
            decl.allNames(unsafeParse(Identifier.bindableParser, outer)),
            s"expected $outer in allNames"
          )
          assert(
            decl.allNames(unsafeParse(Identifier.bindableParser, inner)),
            s"expected $inner in allNames"
          )
          Prop.passed
        }
      }
    }
  }

  test(
    "substitute treats outer and inner match-guard binders as masking the guarded branch"
  ) {
    val target = unsafeParse(Identifier.bindableParser, "target")

    forAll(simpleNameGen, simpleNameGen) { (outer, inner) =>
      Prop.classify(outer == inner, "duplicate names skipped") {
        if (outer == inner) Prop.passed
        else {
          val decl = unsafeParse(
            Declaration.parser(""),
            s"""match scrutinee:
               |  case Some($outer) if guard_input matches Some($inner) if guard_pred(target, $outer, $inner):
               |    target
               |  case _:
               |    fallback""".stripMargin
          )

          val outerExpr =
            unsafeParse(Declaration.parser(""), outer).toNonBinding
          val innerExpr =
            unsafeParse(Declaration.parser(""), inner).toNonBinding

          assertEquals(Declaration.substitute(target, outerExpr, decl), None)
          assertEquals(Declaration.substitute(target, innerExpr, decl), None)
          Prop.passed
        }
      }
    }
  }

  test("test freeVars with explicit examples") {
    def law(decls: String, frees: List[String], all: List[String]) = {
      val binds = frees.map(unsafeParse(Identifier.bindableParser, _))
      val alls = all.map(unsafeParse(Identifier.bindableParser, _))
      val decl = unsafeParse(Declaration.parser(""), decls)

      assertEquals(decl.freeVars.toSet, binds.toSet, "freeVars don't match")
      assertEquals(decl.allNames.toSet, alls.toSet, "allVars don't match")
    }

    law("a", List("a"), List("a"))
    law("[a for b in c]", List("a", "c"), List("a", "b", "c"))
    law("[a for b in c if d]", List("a", "c", "d"), List("a", "b", "c", "d"))
    law("[a for b in c if b]", List("a", "c"), List("a", "b", "c"))
    law("[b for b in c if d]", List("c", "d"), List("b", "c", "d"))
    law("[b for b in c if b]", List("c"), List("b", "c"))
    law(
      "{ k: a for b in c if d}",
      List("k", "a", "c", "d"),
      List("k", "a", "b", "c", "d")
    )
    law(
      "{ k: a for b in c if b}",
      List("k", "a", "c"),
      List("k", "a", "b", "c")
    )
    law("{k: v, ..d}", List("k", "v", "d"), List("k", "v", "d"))
    law("{b: b for b in c, ..b}", List("b", "c"), List("b", "c"))
    law("{b: b for b in c, ..d}", List("c", "d"), List("b", "c", "d"))
    law("{a, b}", List("a", "b"), List("a", "b"))
    law("{a, b, ..d}", List("a", "b", "d"), List("a", "b", "d"))
    law("{a for b in c if d}", List("a", "c", "d"), List("a", "b", "c", "d"))
    law("{b for b in c if b}", List("c"), List("b", "c"))
    law("{b for b in c, ..b}", List("b", "c"), List("b", "c"))
    law("{b for b in c, ..d}", List("c", "d"), List("b", "c", "d"))
    law("Foo { a }", List("a"), List("a"))
    law("Foo { a: b }", List("b"), List("b"))
  }

  test("a comprehension binding does not shadow the dict base") {
    val parser = Declaration.parser("")
    val comp = unsafeParse(parser, "{d: d for d in xs if keep(d), ..d}")
    val sub = Declaration.substitute(
      Identifier.Name("d"),
      unsafeParse(parser, "base").toNonBinding,
      comp
    )
    assertEquals(
      sub.map(_.toDoc.render(80)),
      Some("{d: d for d in xs if keep(d), ..base}")
    )
  }

  test("substitution reaches set items and the set base, not bound names") {
    val parser = Declaration.parser("")
    def law(src: String, expect: Option[String]): Unit = {
      val sub = Declaration.substitute(
        Identifier.Name("d"),
        unsafeParse(parser, "base").toNonBinding,
        unsafeParse(parser, src)
      )
      assertEquals(sub.map(_.toDoc.render(80)), expect)
    }

    law("{d, x, ..d}", Some("{base, x, ..base}"))
    law(
      "{f(d) for x in d if keep(d)}",
      Some("{f(base) for x in base if keep(base)}")
    )
    // The loop variable shadows `d` in the item and the filter, but the base
    // is outside the comprehension.
    law(
      "{d for d in xs if keep(d), ..d}",
      Some("{d for d in xs if keep(d), ..base}")
    )
    // Substituting here would capture the free `base` of the new expression.
    law("{d for base in xs}", None)
  }

  test("cached hashCode on hot Declaration nodes matches equality") {
    val regionA = Region(0, 0)
    val regionB = Region(9, 12)

    val varProp = forAll(Generators.identifierGen) { id =>
      val v0 = Declaration.Var(id)(using regionA)
      val v1 = Declaration.Var(id)(using regionB)
      assertEquals(v0, v1)
      assertEquals(v0.hashCode, v1.hashCode)
    }

    val litProp = forAll(Generators.genLit) { lit =>
      val l0 = Declaration.Literal(lit)(using regionA)
      val l1 = Declaration.Literal(lit)(using regionB)
      assertEquals(l0, l1)
      assertEquals(l0.hashCode, l1.hashCode)
    }

    val genApplyPair =
      for {
        fn <- Generators.genNonBinding(2)
        args <- Generators.smallNonEmptyList(Generators.genNonBinding(2), 4)
        kind <- Gen.oneOf(
          Declaration.ApplyKind.Dot,
          Declaration.ApplyKind.Parens
        )
      } yield (
        Declaration.Apply(fn, args, kind)(using regionA),
        Declaration.Apply(fn, args, kind)(using regionB)
      )

    val applyProp = forAll(genApplyPair) { case (a0, a1) =>
      assertEquals(a0, a1)
      assertEquals(a0.hashCode, a1.hashCode)
    }

    Prop.all(varProp, litProp, applyProp)
  }

  test("isCheap is constant under Annotation or Parens") {
    val prop = forAll(genDecl) { d =>
      val an = Declaration.Annotation(d.toNonBinding, TypeRef.TypeVar("a"))
      assertEquals(an.isCheap, d.isCheap)
      val p = Declaration.Parens(d)
      assertEquals(p.isCheap, d.isCheap)
    }

    assert(Declaration.Var(Identifier.Name("")).isCheap)
    assert(Declaration.Literal(Lit("")).isCheap)
    assert(Declaration.Literal(Lit.fromInt(0)).isCheap)
    prop
  }
}
