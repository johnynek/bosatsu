package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Lit, PackageName, PredefImpl, Value}
import dev.bosatsu.EqCompare.given
import dev.bosatsu.Identifier.Bindable
import org.scalacheck.Gen
import org.scalacheck.Prop.forAllNoShrink
import scala.util.Random
import HoistLoopClosures.hoistLoopClosures
import HoistLoopClosuresTest.closuresCreatedInLoops
import Syntax.mlBool

object HoistLoopClosuresTest {

  /** How many lambdas with captures are written where a loop of `expr`
    * creates one on each pass that gets there: in the condition or the
    * body of a loop, and not in the body of a lambda inside that loop,
    * which creates its closures when it is called.
    */
  def closuresCreatedInLoops[A](expr: Expr[A]): Int = {
    def count(e: ExprOrBool[A], inLoop: Boolean): Int =
      e match {
        case Lambda(captures, _, _, body) =>
          (if (inLoop && captures.nonEmpty) 1 else 0) + count(body, false)
        case WhileExpr(cond, effect, _) => count(cond, true) + count(effect, true)
        case App(fn, args) =>
          args.foldLeft(count(fn, inLoop))(_ + count(_, inLoop))
        case Let(_, value, in)   => count(value, inLoop) + count(in, inLoop)
        case LetMut(_, in)       => count(in, inLoop)
        case If(cond, yes, no)   =>
          count(cond, inLoop) + count(yes, inLoop) + count(no, inLoop)
        case SwitchVariant(_, _, cases, default) =>
          cases.foldLeft(default.fold(0)(count(_, inLoop))) {
            case (n, (_, branch)) => n + count(branch, inLoop)
          }
        case Always(cond, in)     => count(cond, inLoop) + count(in, inLoop)
        case PrevNat(of)          => count(of, inLoop)
        case And(left, right)     => count(left, inLoop) + count(right, inLoop)
        case SetMut(_, value)     => count(value, inLoop)
        case LetBool(_, value, in) => count(value, inLoop) + count(in, inLoop)
        case LetMutBool(_, in)    => count(in, inLoop)
        // Nothing else holds a lambda.
        case _ => 0
      }
    count(expr, false)
  }
}

class HoistLoopClosuresTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(500)

  private def parse(text: String): Expr[Unit] =
    Syntax.tryMl(text).fold(err => fail(s"$err in:\n$text"), identity)

  /** A loop over the list `items` as Lowering writes one. Its cells are !n
    * (run), !n+1 (result), !n+2 (the rest of the list) and !n+3 (the value
    * so far). Each pass binds `h` to the head and writes `step` to the
    * value. The pass that finds the list empty writes `exit` to the result.
    */
  private def loop(n: Int, items: String, step: String, exit: String): String =
    loopBinding(n, "h", items, step, exit)

  // The same with another name for the head.
  private def loopBinding(
      n: Int,
      head: String,
      items: String,
      step: String,
      exit: String
  ): String =
    s"""(let-mut [!$n !${n + 1} !${n + 2} !${n + 3}]
       |  (do
       |    (set! !${n + 2} $items)
       |    (set! !${n + 3} 0)
       |    (set! !$n true)
       |    (while !$n
       |      (if (variant? !${n + 2} 0 [0 2])
       |        (do (set! !$n false) (set! !${n + 1} $exit) nil)
       |        (let [$head (get-enum !${n + 2} 1 0 [0 2])
       |              %${n + 4} $step]
       |          (do
       |            (set! !${n + 2} (get-enum !${n + 2} 1 1 [0 2]))
       |            (set! !${n + 3} %${n + 4})
       |            nil))))
       |    !${n + 1}))""".stripMargin

  private def fn(body: String): String = s"(fn [items y] $body)"

  // Closures that capture the parameter `y`, the head `h` of a pass, and
  // the first slot of the enclosing closure.
  private val ofY = "(fn [x] {:captures [y]} (Test/add x slot-0))"
  private val ofH = "(fn [x] {:captures [h]} (Test/add x slot-0))"
  private val ofSlot = "(fn [x] {:captures [slot-0]} (Test/add x slot-0))"

  private def assertHoisted(before: String, after: String): Unit = {
    val result = hoistLoopClosures(parse(before))
    assertEquals(result, parse(after))
    // There is nothing left to move.
    assert(hoistLoopClosures(result) eq result)
  }

  private def assertKept(text: String): Unit = {
    val expr = parse(text)
    assert(hoistLoopClosures(expr) eq expr, text)
  }

  test("a closure that no pass changes is created in front of the loop") {
    // In front of the cell binders and the writes too: IntLoop and
    // StringLoop need those next to the loop.
    assertHoisted(
      fn(loop(0, "items", s"(Test/use $ofY h)", "!3")),
      fn(s"(let [%5 $ofY] ${loop(0, "items", "(Test/use %5 h)", "!3")})")
    )
    // The closure of a recursive function is one like any other.
    val rec = "(fn go [x] {:captures [y]} (go (Test/add x slot-0)))"
    assertHoisted(
      fn(loop(0, "items", s"(let [f $rec] (f h))", "!3")),
      fn(s"(let [%5 $rec] ${loop(0, "items", "(let [f %5] (f h))", "!3")})")
    )
  }

  test("each closure gets a binding, in the order they are written") {
    val ofItems = "(fn [x] {:captures [items y]} (Test/add slot-0 slot-1))"
    assertHoisted(
      fn(loop(0, "items", s"(Test/add (Test/use $ofY h) (Test/use $ofItems (Test/use $ofY h)))", "!3")),
      fn(
        s"(let [%5 $ofY %6 $ofItems %7 $ofY] ${loop(0, "items", "(Test/add (Test/use %5 h) (Test/use %6 (Test/use %7 h)))", "!3")})"
      )
    )
  }

  test("the new local is above every anonymous local and every cell") {
    assertHoisted(
      s"""(fn [p y]
         |  (let-mut [!7 !8]
         |    (do
         |      (set! !7 true)
         |      (while !7
         |        (if p
         |          (do (set! !7 false) (set! !8 0) nil)
         |          (do (set! !8 (Test/use $ofY 1)) nil)))
         |      !8)))""".stripMargin,
      s"""(fn [p y]
         |  (let [%9 $ofY]
         |    (let-mut [!7 !8]
         |      (do
         |        (set! !7 true)
         |        (while !7
         |          (if p
         |            (do (set! !7 false) (set! !8 0) nil)
         |            (do (set! !8 (Test/use %9 1)) nil)))
         |        !8))))""".stripMargin
    )
    // A closure inside another one has ids of its own function, and the
    // new local is above those as well.
    val inner = s"(fn [z] {:captures [y]} (let [%40 z] (Test/add %40 slot-0)))"
    assertHoisted(
      fn(loop(0, "items", s"(Test/use $inner h)", "!3")),
      fn(s"(let [%41 $inner] ${loop(0, "items", "(Test/use %41 h)", "!3")})")
    )
  }

  test("the branch that ends the loop keeps its closure") {
    assertKept(fn(loop(0, "items", "h", s"(Test/use $ofY !3)")))
    // A let or a branch in front of the writes is part of that branch.
    assertKept(
      s"""(fn [p y]
         |  (let-mut [!0 !1]
         |    (do
         |      (set! !0 true)
         |      (while !0
         |        (let [f $ofY]
         |          (if p
         |            (do (set! !0 false) (set! !1 (f 1)) nil)
         |            (do (set! !0 false) (set! !1 (f 2)) nil))))
         |      !1)))""".stripMargin
    )
  }

  test("a closure that captures a local of the loop body stays in the loop") {
    assertKept(fn(loop(0, "items", s"(Test/use $ofH h)", "!3")))
    val ofAnon = "(fn [x] {:captures [%9 y]} (Test/add slot-0 slot-1))"
    assertKept(fn(loop(0, "items", s"(let [%9 (Test/f h)] (Test/use $ofAnon h))", "!3")))
    // One capture of several is enough.
    val ofBoth = "(fn [x] {:captures [y h]} (Test/add slot-0 slot-1))"
    assertKept(fn(loop(0, "items", s"(Test/use $ofBoth h)", "!3")))
    // So is a local bound in a condition, for the rest of that condition.
    assertKept(
      s"""(fn [p y]
         |  (let-mut [!0 !1]
         |    (do
         |      (set! !0 true)
         |      (while !0
         |        (if (let [h (Test/f p)] (set! !1 (Test/use $ofH 1)))
         |          nil
         |          (do (set! !0 false) nil)))
         |      !1)))""".stripMargin
    )
  }

  test("a lambda without captures stays where it is") {
    assertKept(fn(loop(0, "items", "(Test/use (fn [x] (Test/add x 1)) h)", "!3")))
  }

  test("a binder inside the loop shadows a name only in its own scope") {
    // The first closure reads the `y` of the pass, the second the
    // parameter.
    assertHoisted(
      fn(loop(0, "items", s"(Test/add (let [y (Test/f h)] (Test/use $ofY h)) (Test/use $ofY h))", "!3")),
      fn(
        s"(let [%5 $ofY] ${loop(0, "items", s"(Test/add (let [y (Test/f h)] (Test/use $ofY h)) (Test/use %5 h))", "!3")})"
      )
    )
    // The same for an anonymous local.
    val ofAnon = "(fn [x] {:captures [%20]} (Test/add x slot-0))"
    assertHoisted(
      fn(
        s"(let [%20 (Test/f y)] ${loop(0, "items", s"(Test/add (let [%20 h] (Test/use $ofAnon h)) (Test/use $ofAnon h))", "!3")})"
      ),
      fn(
        s"(let [%20 (Test/f y) %21 $ofAnon] ${loop(0, "items", s"(Test/add (let [%20 h] (Test/use $ofAnon h)) (Test/use %21 h))", "!3")})"
      )
    )
    // A binder in front of the loop is not one of the loop.
    assertHoisted(
      fn(s"(let [h (Test/f y)] ${loopBinding(0, "k", "items", s"(Test/use $ofH k)", "!3")})"),
      fn(s"(let [h (Test/f y) %5 $ofH] ${loopBinding(0, "k", "items", "(Test/use %5 k)", "!3")})")
    )
  }

  test("a closure goes in front of the outermost loop that does not change it") {
    // Nothing of either loop is captured: in front of both.
    assertHoisted(
      fn(loop(0, "items", loop(10, "h", s"(Test/use $ofY h)", "!13"), "!3")),
      fn(s"(let [%15 $ofY] ${loop(0, "items", loop(10, "h", "(Test/use %15 h)", "!13"), "!3")})")
    )
    // The outer loop repeats the branch that ends the inner one.
    assertHoisted(
      fn(loop(0, "items", loop(10, "h", "h", s"(Test/use $ofY !13)"), "!3")),
      fn(s"(let [%15 $ofY] ${loop(0, "items", loop(10, "h", "h", "(Test/use %15 !13)"), "!3")})")
    )
    // `k` is a local of the outer body: in front of the inner loop only.
    val ofK = "(fn [x] {:captures [k]} (Test/add x slot-0))"
    assertHoisted(
      fn(loop(0, "items", s"(let [k (Test/f h)] ${loop(10, "k", s"(Test/use $ofK h)", "!13")})", "!3")),
      fn(
        loop(
          0,
          "items",
          s"(let [k (Test/f h) %15 $ofK] ${loop(10, "k", "(Test/use %15 h)", "!13")})",
          "!3"
        )
      )
    )
    // And in the branch that ends the inner loop it is created once for
    // each run of that loop already.
    assertKept(
      fn(loop(0, "items", s"(let [k (Test/f h)] ${loop(10, "k", "h", s"(Test/use $ofK !13)")})", "!3"))
    )
    // A loop in the branch that ends the outer one runs once.
    assertHoisted(
      fn(loop(0, "items", "h", loop(10, "items", s"(Test/use $ofY h)", "!13"))),
      fn(loop(0, "items", "h", s"(let [%15 $ofY] ${loop(10, "items", "(Test/use %15 h)", "!13")})"))
    )
  }

  test("the body of a lambda is another function") {
    // The inner closure captures a slot of the outer one, which a pass
    // creates anew. There is no loop in that body to move it out of.
    assertKept(
      fn(loop(0, "items", s"(Test/use (fn [z] {:captures [h]} (Test/use $ofSlot z)) h)", "!3"))
    )
    // A loop in the body is rewritten on its own: the closure goes in
    // front of it, inside the body, whatever loop the lambda is in.
    def outer(body: String): String = s"(fn [z] {:captures [h]} $body)"
    assertHoisted(
      fn(loop(0, "items", s"(Test/use ${outer(loop(10, "z", s"(Test/use $ofSlot h)", "!13"))} h)", "!3")),
      fn(
        loop(
          0,
          "items",
          s"(Test/use ${outer(s"(let [%15 $ofSlot] ${loop(10, "z", "(Test/use %15 h)", "!13")})")} h)",
          "!3"
        )
      )
    )
    // The outer lambda is moved with its rewritten body.
    def outerOfY(body: String): String = s"(fn [z] {:captures [y]} $body)"
    assertHoisted(
      fn(loop(0, "items", s"(Test/use ${outerOfY(loop(10, "z", s"(Test/use $ofSlot h)", "!13"))} h)", "!3")),
      fn(
        s"(let [%16 ${outerOfY(s"(let [%15 $ofSlot] ${loop(10, "z", "(Test/use %15 h)", "!13")})")}] ${loop(0, "items", "(Test/use %16 h)", "!3")})"
      )
    )
  }

  test("a loop with another condition repeats all of its body and its condition") {
    // No cell says which branch ends this loop.
    assertHoisted(
      s"""(fn [p y]
         |  (let-mut [!0 !1]
         |    (do
         |      (set! !0 0)
         |      (while (= !0 0) (do (set! !0 1) (set! !1 (Test/use $ofY 1)) nil))
         |      !1)))""".stripMargin,
      s"""(fn [p y]
         |  (let [%2 $ofY]
         |    (let-mut [!0 !1]
         |      (do
         |        (set! !0 0)
         |        (while (= !0 0) (do (set! !0 1) (set! !1 (Test/use %2 1)) nil))
         |        !1))))""".stripMargin
    )
    assertHoisted(
      s"""(fn [p y]
         |  (let-mut [!0 !1]
         |    (do
         |      (set! !0 true)
         |      (while (and (set! !1 (Test/use $ofY 1)) !0) (do (set! !0 false) nil))
         |      !1)))""".stripMargin,
      s"""(fn [p y]
         |  (let [%2 $ofY]
         |    (let-mut [!0 !1]
         |      (do
         |        (set! !0 true)
         |        (while (and (set! !1 (Test/use %2 1)) !0) (do (set! !0 false) nil))
         |        !1))))""".stripMargin
    )
  }

  /** A loop in `(fn [p y] ...)` that `p` ends: the pass that finds `p`
    * true evaluates `last`, and every other pass evaluates `step`. Its
    * cells are !0 (run) and !1 (result).
    */
  private def until(step: String, last: String): String =
    s"""(let-mut [!0 !1]
       |  (do
       |    (set! !0 true)
       |    (while !0 (if p (do (set! !0 false) (set! !1 $last) nil) $step))
       |    !1))""".stripMargin

  private def fnOfP(body: String): String = s"(fn [p y] $body)"

  test("a closure is moved from every place where a pass can create it") {
    // Each of these is `step` with a closure at `c`, and the highest id
    // that it uses.
    val places: List[(String => String, Int)] = List(
      // The function of a call.
      (c => s"(do (set! !1 ((Test/use $c 1) 2)) nil)", 1),
      // The value of a let. It is outside the scope of the let, so the
      // `y` that the closure captures is the parameter.
      (c => s"(let [y (Test/use $c 1)] (do (set! !1 y) nil))", 1),
      // A value bound in the condition of a branch.
      (c => s"(if (let [%5 (Test/use $c 1)] (= %5 0)) (do (set! !1 1) nil) nil)", 5),
      // A condition that is only evaluated.
      (c => s"(do (assert (let [%5 (Test/use $c 1)] (= %5 0))) nil)", 5),
      // The right side of a conjunction, under a cell of the condition.
      (c => s"(if (let-mut [!5] (and (= y 0) (set! !5 (Test/use $c 1)))) (do (set! !1 1) nil) nil)", 5),
      (c => s"(do (set! !1 (nat/prev (Test/use $c 1))) nil)", 1),
      // A case of a switch, and its default.
      (c => s"(case (tag y [0 2 2]) 0 nil 1 (do (set! !1 (Test/use $c 1)) nil) nil)", 1),
      (c => s"(case (tag y [0 2 2]) 0 nil 1 nil (do (set! !1 (Test/use $c 1)) nil))", 1)
    )
    places.foreach { case (step, maxId) =>
      val name = s"%${maxId + 1}"
      assertHoisted(
        fnOfP(until(step(ofY), "0")),
        fnOfP(s"(let [$name $ofY] ${until(step(name), "0")})")
      )
    }
  }

  test("the branch that ends the loop is found in every position") {
    // Written second.
    def exitSecond(step: String, last: String): String =
      s"""(let-mut [!0 !1]
         |  (do
         |    (set! !0 true)
         |    (while !0 (if p $step (do (set! !0 false) (set! !1 $last) nil)))
         |    !1))""".stripMargin
    assertKept(fnOfP(exitSecond("nil", s"(Test/use $ofY 1)")))
    assertHoisted(
      fnOfP(exitSecond(s"(do (set! !1 (Test/use $ofY 1)) nil)", s"(Test/use $ofY 2)")),
      fnOfP(s"(let [%2 $ofY] ${exitSecond("(do (set! !1 (Test/use %2 1)) nil)", s"(Test/use $ofY 2)")})")
    )
    // A case of a switch, and its default.
    def switched(zero: String, one: String, other: String): String =
      s"""(let-mut [!0 !1]
         |  (do
         |    (set! !0 true)
         |    (while !0 (case (tag y [0 2 2]) 0 $zero 1 $one $other))
         |    !1))""".stripMargin
    def exit(last: String): String = s"(do (set! !0 false) (set! !1 $last) nil)"
    def step(value: String): String = s"(do (set! !1 $value) nil)"
    val use = s"(Test/use $ofY 1)"
    assertHoisted(
      fnOfP(switched(step(use), exit(use), step(use))),
      fnOfP(s"(let [%2 $ofY %3 $ofY] ${switched(step("(Test/use %2 1)"), exit(use), step("(Test/use %3 1)"))})")
    )
    assertHoisted(
      fnOfP(switched(step(use), step(use), exit(use))),
      fnOfP(s"(let [%2 $ofY %3 $ofY] ${switched(step("(Test/use %2 1)"), step("(Test/use %3 1)"), exit(use))})")
    )
    assertKept(fnOfP(switched(exit(use), exit(use), exit(use))))
  }

  test("a closure is bound after a let between the writes of a loop") {
    // HoistInvariantLoopLets leaves a let there, and the closure can
    // capture its local. In front of the first write, `k` is not bound.
    val ofK = "(fn [x] {:captures [k]} (Test/add x slot-0))"
    def loopOf(front: String, closure: String): String =
      s"""(fn [items y]
         |  (let-mut [!0 !1 !2]
         |    (do
         |      (set! !2 items)
         |      (let [k (Test/f y)$front]
         |        (do
         |          (set! !0 true)
         |          (while !0
         |            (if (variant? !2 0 [0 2])
         |              (do (set! !0 false) (set! !1 k) nil)
         |              (do (set! !2 (Test/use $closure (get-enum !2 1 1 [0 2]))) nil)))
         |          !1)))))""".stripMargin
    assertHoisted(loopOf("", ofK), loopOf(s" %3 $ofK", "%3"))
  }

  test("a counting loop can be planned once its closure is in front of it") {
    // IntLoop declines a loop whose body holds a lambda. The counter
    // starts at a literal: with a call in the body, IntLoop plans only a
    // loop that needs no second copy for counters out of range.
    val body =
      s"""(if (int/<= !2 0)
         |  (do (set! !0 false) (set! !1 !3) nil)
         |  (let [%6 (Test/use $ofY 1)
         |        %4 (Bosatsu.Predef/add !2 -1)
         |        %5 (Bosatsu.Predef/add !3 1)]
         |    (do (set! !2 %4) (set! !3 %5) nil)))""".stripMargin
    def counting(body: String): String =
      s"""(let-mut [!0 !1 !2 !3]
         |  (do (set! !2 5) (set! !3 0) (set! !0 true) (while !0 $body) !1))""".stripMargin
    def planned(expr: Expr[Unit]): Boolean =
      expr match {
        case block @ LetMut(_, _) =>
          IntLoop.plan(block, IntLoop.compilationBudget)._1.isDefined
        case other => fail(s"not a loop: $other")
      }

    val before = parse(counting(body))
    assertEquals(planned(before), false)
    hoistLoopClosures(parse(fnOfP(counting(body)))) match {
      case Lambda(_, _, _, Let(Left(_), Lambda(_, _, _, _), block)) =>
        assertEquals(planned(block), true)
      case other => fail(s"unexpected result: $other")
    }
    // The lambda is the only reason that it was declined.
    assertEquals(planned(parse(counting(body.replace(ofY, "y")))), true)
  }

  test("a definition without a loop is returned as it is") {
    assertKept(s"(fn [items y] (Test/use $ofY items))")
    assertKept("(fn [items y] (let-mut [!0] (do (set! !0 y) !0)))")
  }

  /** Random closed programs `(fn [p q] body)` over Int, in which every
    * loop ends: each loop counts a cell down from a literal.
    *
    * They are made to put closures everywhere the pass has to decide:
    * inside and outside loops, in the branch that ends a loop, in
    * conditions, in nested loops and in the bodies of other closures,
    * capturing locals bound outside the loop, locals bound between the
    * writes of a loop, locals bound in a pass (which differ from pass to
    * pass), and names that a pass binds again.
    */
  private final class Programs(rng: Random) {
    private var nextId = 0L
    private def freshId(): Long = {
      val id = nextId
      nextId += 1
      id
    }

    /** What a subexpression can read.
      *
      * @param ints
      *   the locals and slots that hold an Int
      * @param fns
      *   the locals and slots that hold a function from Int to Int
      * @param cells
      *   the cells of the loops around it, which hold an Int and cannot be
      *   captured
      */
    private case class Scope(
        ints: List[Capture],
        fns: List[Capture],
        cells: List[LocalAnonMut]
    )

    private val intNames = List("a", "b", "c").map(Identifier.Name(_))
    private val fnNames = List("f", "g").map(Identifier.Name(_))
    private val add = Global((), PackageName.parts("Test"), Identifier.Name("add"))

    private def pick[T](items: List[T]): T = items(rng.nextInt(items.length))

    private def int(n: Int): Expr[Unit] = Literal(Lit.fromInt(n))

    private def sum(left: Expr[Unit], right: Expr[Unit]): Expr[Unit] =
      App(add, NonEmptyList.of(left, right))

    // A named binder is one of few, so that it is often bound again. An
    // anonymous one is new, as Lowering makes them.
    private def binder(names: List[Bindable]): (Either[LocalAnon, Bindable], Capture) =
      if (rng.nextBoolean()) {
        val name = pick(names)
        (Right(name), Local(name))
      } else {
        val anon = LocalAnon(freshId())
        (Left(anon), anon)
      }

    private def intExpr(scope: Scope, depth: Int): Expr[Unit] = {
      val atoms: List[CheapExpr[Unit]] = scope.ints ::: scope.cells
      rng.nextInt(if (depth <= 0) 3 else 11) match {
        case 0     => int(rng.nextInt(5))
        case 1 | 2 => pick(atoms)
        case 3     => sum(intExpr(scope, depth - 1), intExpr(scope, depth - 1))
        case 4 =>
          val (name, atom) = binder(intNames)
          Let(
            name,
            intExpr(scope, depth - 1),
            intExpr(scope.copy(ints = (atom :: scope.ints).distinct), depth - 1)
          )
        case 5 =>
          val (name, atom) = binder(fnNames)
          Let(
            name,
            fnExpr(scope, depth - 1),
            intExpr(scope.copy(fns = (atom :: scope.fns).distinct), depth - 1)
          )
        case 6 | 7 | 8 =>
          App(fnExpr(scope, depth - 1), NonEmptyList.one(intExpr(scope, depth - 1)))
        case 9 =>
          If(testExpr(scope, depth - 1), intExpr(scope, depth - 1), intExpr(scope, depth - 1))
        case _ => loopExpr(scope, depth - 1)
      }
    }

    // A test of an atom, or of a value that the condition binds first, so
    // that conditions create closures too.
    private def testExpr(scope: Scope, depth: Int): BoolExpr[Unit] = {
      def test(atom: CheapExpr[Unit]): BoolExpr[Unit] =
        if (rng.nextBoolean()) mlBool"(int/= $atom 0)" else mlBool"(int/<= $atom 1)"
      if ((depth <= 0) || (rng.nextInt(3) > 0)) test(pick(scope.ints ::: scope.cells))
      else {
        val anon = LocalAnon(freshId())
        LetBool(Left(anon), intExpr(scope, depth), test(anon))
      }
    }

    private def fnExpr(scope: Scope, depth: Int): Expr[Unit] =
      if (scope.fns.nonEmpty && rng.nextInt(4) == 0) pick(scope.fns)
      else {
        val capturable = scope.ints.map((_, true)) ::: scope.fns.map((_, false))
        val captures = rng.shuffle(capturable).take(rng.nextInt(3))
        val slots = captures.zipWithIndex
        val param = pick(intNames)
        val body = Scope(
          ints = Local(param) :: slots.collect { case ((_, true), i) => ClosureSlot(i) },
          fns = slots.collect { case ((_, false), i) => ClosureSlot(i) },
          cells = Nil
        )
        Lambda(captures.map(_._1), None, NonEmptyList.one(param), intExpr(body, depth - 1))
      }

    // The shape that Lowering gives a loop. The pass that finds the
    // counter at zero writes the result. Every other pass binds a local to
    // the counter, which differs from pass to pass, and writes the value.
    // One loop in three has a let between its writes, where
    // HoistInvariantLoopLets puts one: a local that no pass changes.
    private def loopExpr(scope: Scope, depth: Int): Expr[Unit] = {
      val run = LocalAnonMut(freshId())
      val result = LocalAnonMut(freshId())
      val counter = LocalAnonMut(freshId())
      val value = LocalAnonMut(freshId())
      val front =
        if (rng.nextInt(3) == 0) Some(binder(intNames)) else None
      val around =
        front.fold(scope) { case (_, atom) =>
          scope.copy(ints = (atom :: scope.ints).distinct)
        }
      val inLoop = around.copy(cells = counter :: value :: around.cells)
      val (name, atom) = binder(intNames)
      val next = LocalAnon(freshId())
      val exit = Always(
        SetMut(run, Expr.FalseExpr),
        Always(SetMut(result, intExpr(inLoop, depth)), Expr.UnitExpr)
      )
      val step = Let(
        name,
        counter,
        Let(
          Left(next),
          intExpr(inLoop.copy(ints = (atom :: inLoop.ints).distinct), depth),
          Always(
            SetMut(counter, sum(counter, int(-1))),
            Always(SetMut(value, next), Expr.UnitExpr)
          )
        )
      )
      // The branch that ends the loop is written first or second.
      val body =
        if (rng.nextBoolean()) If(mlBool"(int/<= $counter 0)", exit, step)
        else If(mlBool"(int/< 0 $counter)", step, exit)
      val loop = Always(
        SetMut(run, Expr.TrueExpr),
        WhileExpr(Expr.isTrueExpr(run), body, result)
      )
      LetMut.bindAll(
        List(run, result, counter, value),
        Always.setAll(
          List(counter -> int(rng.nextInt(4)), value -> intExpr(scope, depth)),
          front.fold(loop) { case (name, _) =>
            Let(name, intExpr(scope, depth), loop)
          }
        )
      )
    }

    def program(depth: Int): Lambda[Unit] = {
      val p = Identifier.Name("p")
      val q = Identifier.Name("q")
      Lambda(
        Nil,
        None,
        NonEmptyList.of(p, q),
        // Most of a program of this size is in no loop unless it starts
        // with one.
        loopExpr(Scope(List(Local(p), Local(q)), Nil, Nil), depth)
      )
    }
  }

  private def run(program: Expr[Unit], p: Int, q: Int): Value =
    ToValue
      .traverse(List(program)) {
        case (_, _, Identifier.Name("add")) =>
          Eval.now(Value.FnValue.fn2(PredefImpl.add(_, _)))
        case (_, pack, name) => fail(s"unexpected global $pack/$name")
      }
      .head
      .value
      .applyAll(NonEmptyList.of(Value.VInt(p), Value.VInt(q)))

  private def closures(expr: Expr[Unit]): Int =
    ExprTraversal.foldNodes(expr, 0) {
      case (n, Lambda(captures, _, _, _)) if captures.nonEmpty => n + 1
      case (n, _)                                              => n
    }

  property("a program computes the same result with its closures moved") {
    forAllNoShrink(Gen.long, Gen.choose(-3, 3), Gen.choose(-3, 3)) { (seed, p, q) =>
      val program = new Programs(new Random(seed)).program(5)
      val moved = hoistLoopClosures(program)
      def clue =
        s"seed $seed, p $p, q $q:\n${MatchlessEdn.exprDoc(program).render(100)}"

      assertEquals(run(moved, p, q), run(program, p, q), clue)
      // Every closure is still there, and nothing is left to move.
      assertEquals(closures(moved), closures(program), clue)
      assert(hoistLoopClosures(moved) eq moved, clue)
    }
  }

  test("the generated programs have closures to move and closures to keep") {
    // What these seeds generate, not what every seed does: 122, 171 and
    // 115 programs when this was written. The bounds leave room for a
    // change of the generator.
    val programs = (0L until 200L).map(seed => new Programs(new Random(seed)).program(5))
    val counts = programs.map { program =>
      (
        closuresCreatedInLoops(program),
        closuresCreatedInLoops(hoistLoopClosures(program))
      )
    }
    val moved = counts.count { case (before, after) => after < before }
    val kept = counts.count { case (_, after) => after > 0 }
    val both = counts.count { case (before, after) => (after > 0) && (after < before) }
    assert(moved >= 95, s"moved in $moved programs of 200")
    assert(kept >= 130, s"kept in $kept programs of 200")
    assert(both >= 90, s"both in $both programs of 200")
  }
}
