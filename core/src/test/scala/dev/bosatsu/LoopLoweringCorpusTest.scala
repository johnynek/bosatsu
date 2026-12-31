package dev.bosatsu

import cats.data.{NonEmptyList, Validated}
import dev.bosatsu.CompileOptions.{Mode, TypedPass}
import dev.bosatsu.IorMethods.IorExtension
import dev.bosatsu.Value.{VInt, VList}
import dev.bosatsu.matchless.{Expr as MatchlessExpr, ExprTraversal, WhileExpr}
import EqCompare.given
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.concurrent.duration.DurationInt

/** Runs one recursive function written in every combination of the things loop
  * lowering has to handle, with the lowering and without it.
  *
  * A tree comparison says the lowering gave the shape somebody expected. This
  * says the shape computes the right answer: a rewrite that reads a stale
  * value, or drops a call, gives a different number here.
  */
class LoopLoweringCorpusTest extends munit.ScalaCheckSuite with ParTest {
  import LoopLoweringCorpusTest.*

  override val munitTimeout = 5.minutes

  // Each case runs all 216 definitions in three builds.
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 100 else 25
    )

  // One compile of the corpus. It also checks the kinds: a `loop` that is
  // not one is an error, and so is a `recur` that could be a `loop`.
  final private class Build(options: CompileOptions) {
    lazy val pm: PackageMap.Compiled = {
      val parsed = Parser.unsafeParse(Package.parser, source)
      val locations = LocationMap(source)
      PackageMap
        .typeCheckParsed(
          NonEmptyList.one((("corpus", locations), parsed)),
          Nil,
          "predef",
          options
        )
        .strictToValidated match {
        case Validated.Valid(pm) =>
          TestUtils.assertPackageMapTypeConnections(pm, "loop lowering corpus")
          pm
        case Validated.Invalid(errs) =>
          val sources = Map(packageName -> (locations, "corpus"))
          fail(
            errs.toList
              .map(_.message(sources, LocationMap.Colorize.None))
              .mkString("\n")
          )
      }
    }

    private lazy val evaluation = Evaluation(pm, Predef.jvmExternals)

    private def entry(name: String): Value =
      evaluation
        .evaluateName(packageName, Identifier.Name(name))
        .getOrElse(fail(s"no $name in the corpus"))
        ._1
        .value

    // The deep inputs for pure loops and mixed recursion differ.
    lazy val main: Value = entry("main")
    lazy val deep: Value = entry("deep")
    lazy val mixed: Value = entry("mixed")
  }

  private val lowered = new Build(CompileOptions.Default)
  private val notLowered =
    new Build(
      CompileOptions.fromDisabledTypedPasses(
        Set(TypedPass.LoopRecurLowering),
        Mode.Emit
      )
    )
  // Without normalization no definition is renamed, moved or inlined after
  // the lowering.
  private val onlyLowered =
    new Build(
      CompileOptions.fromDisabledTypedPasses(
        Set(TypedPass.Normalize, TypedPass.DiscardUnused),
        Mode.Emit
      )
    )

  // Check the value `entry` gives for each definition of `defs`, in order,
  // against the model.
  private def assertModel(
      entry: Value,
      defs: List[RecDef],
      in: Input,
      what: String
  ): Unit = {
    val args =
      NonEmptyList.of(
        VInt(in.step),
        VInt(in.bias),
        VList(in.items.map(VInt(_)))
      )
    val got =
      entry.applyAll(args) match {
        case VList(values) =>
          values.map {
            case VInt(i) => BigInt(i)
            case other   => fail(s"expected an Int: ${other.show}")
          }
        case other => fail(s"expected a List: ${other.show}")
      }
    assertEquals(got.length, defs.length, what)
    defs.zip(got).foreach { case (d, value) =>
      assertEquals(value, d.model(in), s"${d.name} $what on $in")
    }
  }

  private def typedLet(
      pm: PackageMap.Compiled,
      d: RecDef
  ): TypedExpr[Region] =
    pm.toMap(packageName)
      .lets
      .collectFirst {
        case (name, _, te) if name.sourceCodeRepr == d.name => te
      }
      .getOrElse(fail(s"no ${d.name} in the corpus"))

  // The names of the top-level lets with a lambda that still calls itself.
  private def selfCalling(pm: PackageMap.Compiled): Set[String] =
    LoopLoweringEvidence
      .matchless(pm)(packageName)
      .collect {
        case (name, expr) if LoopLoweringEvidence.selfCalling(expr).nonEmpty =>
          name.sourceCodeRepr
      }
      .toSet

  private def names(defs: List[RecDef]): Set[String] =
    defs.iterator.map(_.name).toSet

  test("the corpus has every combination and each kind of definition") {
    assertEquals(all.length, 216)
    assertEquals(all.map(_.name).distinct.length, 216)
    assertEquals(loops.length, 72)
    assertEquals(all.count(_.typedLoop), 96)
  }

  property("lowering on and off both compute what the definition says") {
    forAll(genInput) { in =>
      assertModel(lowered.main, all, in, "with lowering")
      assertModel(notLowered.main, all, in, "without lowering")
      assertModel(onlyLowered.main, all, in, "with only lowering")
    }
  }

  test("every loop of the corpus runs in constant stack space") {
    // Far more calls than the stack holds. On Scala.js the loops that are not
    // lowered already overflow it at 1,000.
    val calls = if (Platform.isScalaJvm) 100000 else 20000
    val in =
      Input(BigInt(3), BigInt(-2), List.tabulate(calls)(i => BigInt(i % 10)))
    assertModel(lowered.deep, loops, in, "with lowering")
  }

  test("issue 2820: long tail runs between non-tail calls reuse the frame") {
    // Each odd item leaves an addition pending. The even items between
    // them make far more calls than the stack holds.
    val items =
      List.tabulate(40000)(i => BigInt(if (i % 10000 == 0) 3 else i % 5 * 2))
    assertModel(
      lowered.mixed,
      mixed,
      Input(BigInt(3), BigInt(-2), items),
      "mixed"
    )
  }

  test("issue 2820: normalization keeps mixed recursion on an earlier group") {
    // The annotation and the forwarding lambda both accept a polymorphic
    // id. Missing a jump lets normalization float the match on xs out of
    // the last lambda.
    def check(step: String): Unit = {
      val program = s"""
struct Box[a](value: a)

def id(x): x

def local(items: List[Int], bias: Int) -> Int:
  def go[a](xs: List[Int], x: a)(fn: Int -> Int, acc: Int) -> Int:
    recur xs:
      case []: fn(acc).add(bias)
      case [0, *t]: go(t, Box(x))(fn, acc).add(1)
      case [h, *t]: $step
  go(items, 0)(i -> i.add(1), 0)

main = local(range(20000), 7)
"""
      TestUtils.checkMatchless(program) { binds =>
        val expr =
          binds(TestUtils.testPackage).toMap.apply(Identifier.Name("local"))
        assert(LoopLoweringEvidence.selfCalling(expr).nonEmpty, step)
        assert(hasWhile(expr), step)
      }
      TestUtils.evalTest(List(program), "Package0", VInt(199990008))
    }

    check("go(t, Box(x))(id, acc.add(h))")
    check("(go(t, Box(x)): (forall b. b -> b, Int) -> Int)(id, acc.add(h))")
    check(
      "((g: forall b. b -> b, n: Int) -> go(t, Box(x))(g, n))(id, acc.add(h))"
    )
  }

  test("typed lowering makes a loop of every tail call it can type") {
    all.foreach { d =>
      assertEquals(
        LoopLoweringEvidence.hasTypedLoop(typedLet(onlyLowered.pm, d)),
        d.typedLoop,
        d.name
      )
      assert(
        !LoopLoweringEvidence.hasTypedLoop(typedLet(notLowered.pm, d)),
        d.name
      )
    }
  }

  private def hasWhile(expr: MatchlessExpr[Unit]): Boolean =
    ExprTraversal.existsValue(expr, enterBodies = true) {
      case WhileExpr(_, _, _) => true
      case _                  => false
    }

  test(
    "issue 2820: only mixed definitions have both a while and a recursive call"
  ) {
    List(lowered, onlyLowered).foreach { build =>
      val defs = LoopLoweringEvidence.matchless(build.pm)(packageName).toMap
      all.foreach { d =>
        val expr = defs(Identifier.Name(d.name))
        assertEquals(hasWhile(expr), d.calls != Calls.NonTail, d.name)
        assertEquals(
          LoopLoweringEvidence.selfCalling(expr).nonEmpty,
          !d.isLoop,
          d.name
        )
      }
      val report = LoopLoweringEvidence.report(build.pm)
      assertEquals(report.notLoops, Nil)
      assert(report.loops >= loops.length, report.toString)
    }
  }

  test("a loop left as a recursive function is seen as one") {
    // With typed lowering disabled, Matchless still handles single-group
    // calls and type-changing grouped calls. The remaining grouped calls
    // serve as a negative control for the evidence.
    val grouped = loops.filter(d => d.groups != Groups.One && d.typedLoop)
    assertEquals(grouped.length, 32)
    assertEquals(
      selfCalling(notLowered.pm) & names(loops),
      names(grouped)
    )
    val found =
      LoopLoweringEvidence
        .report(notLowered.pm)
        .notLoops
        .collect { case (`packageName`, top, _) => top.sourceCodeRepr }
        .toSet
    assertEquals(found, names(grouped))
  }
}

object LoopLoweringCorpusTest {
  val packageName: PackageName = PackageName.parts("LoopCorpus")

  enum Groups derives CanEqual {
    case One, Two, Three
  }

  enum Calls derives CanEqual {
    // every recursive call is a tail call, none is, or one of the two is
    case Tail, NonTail, Mixed
  }

  enum Poly derives CanEqual {
    // no type parameter, one that every call keeps, or one that every call
    // changes (polymorphic recursion)
    case Mono, Generic, Recursive
  }

  final case class Input(step: BigInt, bias: BigInt, items: List[BigInt])

  val genInput: Gen[Input] =
    for {
      step <- Gen.choose(-3, 3)
      bias <- Gen.choose(-3, 3)
      // the definitions branch on parity, which is clearest without negative
      // numbers
      items <- Gen.choose(0, 12).flatMap(Gen.listOfN(_, Gen.choose(0, 9)))
    } yield Input(BigInt(step), BigInt(bias), items.map(BigInt(_)))

  /** One recursive definition over (step, acc, rest), in source as `source` and
    * in Scala as `model`.
    *
    * With an even item h it calls itself with h as the step and acc plus h
    * times the old step, with an odd one it keeps the step and takes h from
    * acc. So a value that should have changed and did not shows in the result.
    *
    * @param groups
    *   how the parameters are split into groups
    * @param calls
    *   which recursive calls are tail calls
    * @param leadingLet
    *   whether a let before the match reads acc, so it has to be computed again
    *   on every call
    * @param nested
    *   whether it is a def inside another one whose parameter bias it reads
    * @param guard
    *   whether the two calls are two branches with a guard or the two sides of
    *   an if
    * @param poly
    *   what it does with a type parameter
    */
  final case class RecDef(
      groups: Groups,
      calls: Calls,
      leadingLet: Boolean,
      nested: Boolean,
      guard: Boolean,
      poly: Poly
  ) {
    val name: String = {
      val parts =
        List(
          groups.toString,
          calls.toString,
          if (leadingLet) "let" else "nolet",
          if (nested) "nested" else "top",
          if (guard) "guard" else "if",
          poly.toString
        )
      parts.map(_.toLowerCase).mkString("f_", "_", "")
    }

    // Type-changing calls must wait for erasure, for any number of groups.
    val isLoop: Boolean = calls == Calls.Tail

    /** Whether typed lowering leaves a loop: it has a tail call to make one of,
      * and the types to do it.
      */
    val typedLoop: Boolean =
      calls != Calls.NonTail && poly != Poly.Recursive

    private def fn: String = if (nested) "go" else name

    private def applied(first: String, acc: String, rest: String): String =
      groups match {
        case Groups.One   => s"$fn($first, $acc, $rest)"
        case Groups.Two   => s"$fn($first)($acc, $rest)"
        case Groups.Three => s"$fn($first)($acc)($rest)"
      }

    private def recursiveCall(step: String, acc: String): String = {
      val first =
        poly match {
          case Poly.Mono    => step
          case Poly.Generic => s"$step, x, show"
          // a new function each time: one that called the old show would
          // be as deep as the list is long
          case Poly.Recursive => s"$step, Box(x), (_ -> h)"
        }
      applied(first, acc, "tail")
    }

    private def defLines: List[String] = {
      val a = if (leadingLet) "next" else "acc"
      val (typeParams, first) =
        if (poly == Poly.Mono) ("", "step: Int")
        else ("[a]", "step: Int, x: a, show: a -> Int")
      val params =
        groups match {
          case Groups.One   => s"($first, acc: Int, rest: List[Int])"
          case Groups.Two   => s"($first)(acc: Int, rest: List[Int])"
          case Groups.Three => s"($first)(acc: Int)(rest: List[Int])"
        }
      val base =
        a + (if (nested) ".add(bias)" else "") +
          (if (poly == Poly.Mono) "" else ".add(show(x))")
      val evenCall = recursiveCall("h", s"$a.add(h.mul(step))")
      val oddCall = recursiveCall("step", s"$a.sub(h)")
      val (even, odd) =
        calls match {
          case Calls.Tail    => (evenCall, oddCall)
          case Calls.NonTail => (s"$evenCall.add(1)", s"$oddCall.mul(2)")
          case Calls.Mixed   => (evenCall, s"$oddCall.add(h)")
        }
      val isEven = "h.mod_Int(2).eq_Int(0)"
      val steps =
        if (guard)
          List(
            s"    case [h, *tail] if $isEven: $even",
            s"    case [h, *tail]: $odd"
          )
        else
          List(
            "    case [h, *tail]:",
            s"      if $isEven: $even",
            s"      else: $odd"
          )

      List(s"def $fn$typeParams$params -> Int:") :::
        (if (leadingLet) List("  next = acc.add(1)") else Nil) :::
        List(
          s"  ${if (isLoop) "loop" else "recur"} rest:",
          s"    case []: $base"
        ) ::: steps
    }

    private def firstCall: String = {
      val first =
        if (poly == Poly.Mono) "step"
        else "step, step, (i -> i.mul(3))"
      applied(first, "0", "xs")
    }

    /** The definition, at the top level of a package. */
    def source: String =
      if (nested)
        (s"def $name(step: Int, bias: Int, xs: List[Int]) -> Int:" ::
          defLines.map("  " + _) ::: List("", s"  $firstCall")).mkString("\n")
      else defLines.mkString("\n")

    /** Its value, as an expression where step, bias and xs are in scope. */
    def call: String =
      if (nested) s"$name(step, bias, xs)" else firstCall

    /** What `call` computes. The calls that are not tail calls are done after
      * the base case, last call first.
      */
    def model(in: Input): BigInt = {
      val start = Model(in.step, BigInt(0), in.step * 3, Nil)
      val end =
        in.items.foldLeft(start) { (m, h) =>
          val a = if (leadingLet) m.acc + 1 else m.acc
          val shown = if (poly == Poly.Recursive) h else m.shown
          if (h % 2 == 0) {
            val after =
              if (calls == Calls.NonTail) ((r: BigInt) => r + 1) :: m.after
              else m.after
            Model(h, a + h * m.step, shown, after)
          } else {
            val after =
              calls match {
                case Calls.Tail    => m.after
                case Calls.NonTail => ((r: BigInt) => r * 2) :: m.after
                case Calls.Mixed   => ((r: BigInt) => r + h) :: m.after
              }
            Model(m.step, a - h, shown, after)
          }
        }
      val base =
        (if (leadingLet) end.acc + 1 else end.acc) +
          (if (nested) in.bias else BigInt(0)) +
          (if (poly == Poly.Mono) BigInt(0) else end.shown)
      end.after.foldLeft(base)((result, fn) => fn(result))
    }
  }

  // The arguments of the call in progress, what show(x) is now, and what is
  // still to be done with the result of each call that is not a tail call.
  final private case class Model(
      step: BigInt,
      acc: BigInt,
      shown: BigInt,
      after: List[BigInt => BigInt]
  )

  val all: List[RecDef] =
    for {
      groups <- Groups.values.toList
      calls <- Calls.values.toList
      leadingLet <- List(false, true)
      nested <- List(false, true)
      guard <- List(false, true)
      poly <- Poly.values.toList
    } yield RecDef(groups, calls, leadingLet, nested, guard, poly)

  val loops: List[RecDef] = all.filter(_.isLoop)
  val mixed: List[RecDef] = all.filter(_.calls == Calls.Mixed)

  private def entry(name: String, defs: List[RecDef]): String =
    s"def $name(step: Int, bias: Int, xs: List[Int]) -> List[Int]:\n" +
      defs.map(_.call).mkString("  [", ", ", "]")

  val source: String =
    (List(
      s"package ${packageName.asString}",
      "export main, deep, mixed",
      "struct Box[a](value: a)"
    ) ::: all.map(_.source) ::: List(
      entry("main", all),
      entry("deep", loops),
      entry("mixed", mixed)
    )).mkString("", "\n\n", "\n")
}
