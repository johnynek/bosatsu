package example.backend

import cats.data.NonEmptyList
import dev.bosatsu.{
  CompileOptions,
  Identifier,
  LocationMap,
  Package,
  PackageMap,
  Par,
  Parser
}
import dev.bosatsu.IorMethods.*
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.matchless.*
import dev.bosatsu.matchless.Syntax.{ml, mlBool}

// Keep these uses outside dev.bosatsu so a package-private API fails to compile.
class MatchlessPlanningPublicApiTest extends munit.FunSuite {
  test(
    "a trailing glob changes the last required run from anchored to searchable"
  ) {
    val rest: List[Either[String, Char]] =
      List(Right('b'), Left("y"), Right('c'))
    val first = SequencePlan.Segment("x", NonEmptyList.of('a', 'b'))
    val last = SequencePlan.Segment("y", NonEmptyList.one('c'))
    val anchored: SequencePlan[String, Char] =
      SequencePlan.build("x", 'a', rest)(identity)
    assertEquals(anchored.runs, (List(first), Some(last)))
    val open = SequencePlan.build("x", 'a', rest :+ Left("z"))(identity)
    assertEquals(open.runs, (List(first, last), None))
    assertEquals(open.trailingGlob, Some("z"))
  }

  test("a bounded literal window keeps the anchors and interior in order") {
    val window = mlBool"""
      (let-mut [!0]
        (and (str/find? :prefix s str/zero nil "p" nil !0)
          (let-mut [!1]
            (and (str/find? :suffix s !0 nil "b" !1 nil)
                 (str/find? :anywhere s !0 !1 "a" nil nil)))))
    """
    assertEquals(
      StringWindow.unapply(window),
      Some(
        StringWindow.Plan(
          Local(Identifier.Name("s")),
          "p",
          "a",
          "b",
          None,
          None
        )
      )
    )
  }

  test("a window publishes the gaps on the correct sides of the delimiter") {
    val split = mlBool"""
      (let-mut [!2 !3]
        (and (str/find? :anywhere s str/zero nil "=" !2 !3)
             (set! !0 (str/slice s str/zero !2))
             (set! !1 (str/slice s !3 nil))))
    """
    split match {
      case StringWindow(plan) =>
        assertEquals(plan.middle, "=")
        assertEquals(plan.before, Some(LocalAnonMut(0)))
        assertEquals(plan.after, Some(LocalAnonMut(1)))
      case _ => fail("expected a split at the first delimiter")
    }
  }

  test("window fusion preserves owners, bounds, scope and visible writes") {
    val fallback = List(
      mlBool"""(let-mut [!0] (and (str/find? :prefix s str/zero nil "x" nil !0)
                                   (str/find? :anywhere t !0 nil "y" nil nil)))""",
      mlBool"""(let-mut [!0] (and (str/find? :suffix s str/zero nil "x" !0 nil)
                                   (str/find? :anywhere s str/zero nil "y" nil nil)))""",
      mlBool"""(let-mut [!0] (and (str/find? :prefix s str/zero nil "x" nil !1)
                                   (str/find? :suffix s !1 nil "y" nil nil)))""",
      mlBool"""(let-mut [!0] (and (str/find? :anywhere s str/zero nil "x" nil !0)
                                   (set! !0 (str/slice s !0 nil))))""",
      mlBool"""(let-mut [!0 !1] (and (str/find? :anywhere s str/zero nil "=" !0 !1)
                                      (set! !2 (str/slice s str/zero !0))
                                      (set! !3 (str/slice s !0 nil))))"""
    )
    fallback.foreach(test => assertEquals(StringWindow.unapply(test), None))
    val exact = mlBool"""
      (let-mut [!0] (and (str/next? :require-end s str/zero !1 !0)
                         (set! !2 (str/slice s !0 nil))))
    """
    assertEquals(StringWindow.HeadTail.unapply(exact), None)
  }

  test(
    "a backend can emit a character step with tail or a whole-string comparison"
  ) {
    val headTail = mlBool"""
      (let-mut [!0] (and (str/next? :advance s str/zero !1 !0)
                         (set! !2 (str/slice s !0 nil))))
    """
    headTail match {
      case StringWindow.HeadTail(step, tail) =>
        assertEquals(step.positions, List(CursorZero))
        assertEquals(step.outputs, List(LocalAnonMut(1)))
        assertEquals(tail, LocalAnonMut(2))
      case _ => fail("expected a character step with tail")
    }
    val exact = ml"""
      (let-mut [!0]
        (if (str/next? :require-end s str/zero !0 nil)
            (let [c !0] (if (= c (char "👋")) true false)) false))
    """
    exact match {
      case StringWindow.ExactChar(test) =>
        assertEquals(test, mlBool"""(= s "👋")""")
      case _ => fail("expected a string comparison")
    }
  }

  test(
    "cursor slots follow lexical scopes and retain the order of reads and writes"
  ) {
    val pred = mlBool"""
      (let-mut [!4]
        (and (str/find? :suffix s str/zero nil "b" !4 nil)
             (let-mut [!5]
               (and (str/find? :anywhere s str/zero !4 "=" nil !5)
                    (set! !6 (str/slice s !5 !4))))
             (str/next? :advance s str/zero !7 !5)))
    """
    val plan = pred match {
      case block: LetMutBool[Unit] => CursorBlock.plan(block)
      case _                       => fail("expected a block")
    }
    import CursorBlock.Step.{Slice, Test}
    val outer = Map(LocalAnonMut(4) -> 0)
    val inner = outer.updated(LocalAnonMut(5), 1)
    plan match {
      case Some(
            CursorBlock.Plan(
              2,
              List(
                Test(_, `outer`),
                Test(find, `inner`),
                Slice(dest, slice, `inner`),
                Test(next, `outer`)
              )
            )
          ) =>
        assertEquals(find.positions, List(CursorZero, LocalAnonMut(4)))
        assertEquals(slice.positions, List(LocalAnonMut(5), LocalAnonMut(4)))
        assertEquals(dest, LocalAnonMut(6))
        assertEquals(next.outputs, List(LocalAnonMut(7), LocalAnonMut(5)))
      case _ => fail(s"unexpected cursor plan $plan")
    }
  }

  test("loop dispatch excludes shadowed bindings and computed callees") {
    val body = ml"""
      (let-mut [!0]
        (let [%0 f]
          (if (let [g %0] (let-mut [!1] (and (set! !1 g) true)))
              (%0 x)
              (g x))))
    """
    val stable = ExprAnalysis.stableLoopCallees(body, Set(LocalAnonMut(0)))
    assert(!stable(ml"g"))
    assert(!stable(ml"%0"))
    assert(!stable(ml"!0"))
    assert(!stable(ml"(make x)"))
    assert(stable(ml"%1"))
    assert(stable(ml"slot-0"))
    assert(stable(ml"Demo/f"))
  }

  test(
    "loop dispatch and closure analysis distinguish mutable outputs from reads"
  ) {
    val pred = mlBool"(str/next? :advance s str/zero !0 !1)"
    val body = ml"(let [f g] (if $pred (f !0) (g s)))"
    val stable = ExprAnalysis.stableLoopCallees(
      body,
      Set(LocalAnonMut(0), LocalAnonMut(2))
    )
    assert(stable(ml"g"))
    assert(!stable(ml"f"))
    assert(!stable(ml"!0"))
    assert(stable(ml"!2"))
    assert(!stable(ml"!3"))
    assert(!ExprTraversal.existsValue(pred, enterBodies = false) {
      case _: LocalAnonMut => true
      case _               => false
    })
    val nested =
      ml"(fn [x] {:captures [slot-1]} (str/slice slot-0 str/zero nil))"
    assertEquals(ExprTraversal.usedSlots(nested, 2), Set(1))
  }

  test(
    "an external backend can split enum projections independently of product planning"
  ) {
    val expr = ml"""
      (let [e (enum 1 [0 2] (f x) (g x))]
        [(get-enum e 1 1 [0 2]) (get-enum e 1 0 [0 2]) (get-enum e 1 1 [0 2])])
    """
    assertEquals(
      SplitEnumProjections(expr),
      ml"(let [%0 (f x) %1 (g x)] [%1 %0 %1])"
    )
  }

  test(
    "an external backend can plan optimized definitions from a compilation namespace"
  ) {
    val source = """package Demo
export (pair, count, down)

def pair(n: Int) -> (Int, Int): (n, n)
def count(rest: String, n: Int) -> Int:
  loop rest:
    case "": n
    case "$.{_}${tail}": count(tail, n.add(1))
def down(n: Int) -> Int:
  loop n:
    if cmp_Int(n, 0) matches LT | EQ: n
    else: down(n.sub(1))
"""
    Par.noParallelism {
      val pack = Parser.unsafeParse(Package.parser, source)
      val packages = PackageMap
        .typeCheckParsed(
          NonEmptyList.one((("demo", LocationMap(source)), pack)),
          Nil,
          "<predef>",
          CompileOptions.Default
        )
        .strictToValidated
        .fold(errors => fail(errors.toList.mkString("\n")), identity)
      val definitions =
        CompilationSource.namespace(packages).compiled(())(pack.name).toMap
      def plan(name: String) =
        SplitProducts.plan(definitions(Identifier.Name(name)))
      assertEquals(plan("pair").result.map(_.fields.length), Some(2))
      plan("count").expr match {
        case Lambda(_, _, _, StringLoop(fold)) =>
          assertEquals(
            StringLoop.countWhen(fold.state, fold.update),
            Some(TrueConst)
          )
        case other => fail(s"expected a string fold in $other")
      }
      plan("down").expr match {
        case Lambda(_, _, _, block: LetMut[Unit]) =>
          val (intPlan, remaining) =
            IntLoop.plan(block, IntLoop.compilationBudget)
          assert(intPlan.exists(_.guard.isDefined))
          assert(remaining < IntLoop.compilationBudget)
        case other => fail(s"expected a countdown loop in $other")
      }
    }
  }
}
