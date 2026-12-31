package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, PackageName, Value}
import dev.bosatsu.EqCompare.given
import Syntax.{ml, mlBool}

class SplitProductsTest extends munit.FunSuite {

  private def checkValue(expr: Expr[Unit], expected: Value): Unit = {
    val split = SplitProducts.plan(expr).expr
    val values = ToValue.traverse(List(expr, split)) { (_, _, _) =>
      fail("unexpected global")
    }
    assertEquals(values.map(_.value), List(expected, expected))
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, App(MakeStruct(_), _) | GetStructElement(_, _, _)) => true
      case (acc, _)                                               => acc
    })
  }

  test("rewrite cursor operands when the owner is a field of a split pair") {
    val pair = ml"""["a👋" str/zero]"""
    val expr = ml"""
      (let [p $pair]
        (let-mut [!0]
          (if (str/next? :advance (get-struct p 0 2) (get-struct p 1 2) nil !0)
            (str/slice (get-struct p 0 2) !0 nil)
            "")))
    """
    checkValue(expr, Value.Str("👋"))
  }

  test("bind each field once, including repeated reads through an alias") {
    val call = ml"(b 0)"
    val expr = ml"""
      (let [a [$call 1] %0 a]
        [(get-struct %0 0 2) (get-struct %0 0 2)])
    """
    SplitProducts.plan(expr).expr match {
      case Let(
            Left(x),
            rhs,
            Let(Left(_), y, Let(Left(z), src, Let(Left(_), _, in)))
          ) =>
        assertEquals(rhs, call)
        assertEquals(y, ml"1")
        assertEquals(src, x)
        assertEquals(in, ml"[$z $z]")
      case other => fail(s"unexpected split: $other")
    }
  }

  test("evaluate fields in order and save both old fields before swapping") {
    val swap = ml"""
      (let-mut [!1]
        (do (set! !1 [0 1])
            (set! !1 [(get-struct !1 1 2) (get-struct !1 0 2)])
            (if (int/= (get-struct !1 0 2) 1) (get-struct !1 1 2) 1)))
    """
    checkValue(swap, Value.VInt(0))
    val init = ml"[(do (set! !1 1) 0) !1]"
    checkValue(
      ml"(let-mut [!1] (let [%0 $init] (get-struct %0 1 2)))",
      Value.VInt(1)
    )
  }

  test("a branch evaluates the test once and its selected fields in order") {
    // The guard succeeds only once. The last field reads the write in
    // the first, even though the continuation ignores the first field.
    val guard = mlBool"(and (int/= !1 0) (set! !1 1))"
    val yes = ml"[(do (set! !1 2) 0) !1]"
    val no = ml"[(do (set! !1 0) 1) 1]"
    val expr = ml"""
      (let-mut [!1]
        (do (set! !1 0)
            (let [%0 (if $guard $yes $no)]
              (if (int/= !1 2) (get-struct %0 1 2) 0))))
    """
    checkValue(expr, Value.VInt(2))
  }

  test(
    "a boolean binding reads earlier fields after the whole branch has run"
  ) {
    val triple = ml"[0 1 (do (set! !1 1) 0)]"
    val read = mlBool"""
      (let [%0 (case (tag a [0 0]) 0 $triple 1 $triple)]
        (and (int/= (get-struct %0 0 3) 0)
             (int/= (get-struct %0 1 3) !1)))
    """
    val expr = ml"(let [a true] (let-mut [!1] (do (set! !1 0) (if $read 1 0))))"
    checkValue(expr, Value.VInt(1))
  }

  test(
    "nested switches share one continuation and keep branch bindings local"
  ) {
    val switch = ml"""
      (case (tag b [0 0 0])
        0 (let [a 0] [1 a])
        1 (if true [0 1] [1 0])
        (let-mut [!1] (do (set! !1 1) [!1 2])))
    """
    def choose(tag: Expr[Unit]) =
      ml"""
        (let [a 1 b $tag %0 $switch %2 %0]
          (if (int/= (get-struct %2 0 2) a) (get-struct %2 1 2) 1))
      """
    val first = choose(ml"(enum 0 [0 0 0])")
    checkValue(first, Value.VInt(0))
    checkValue(choose(ml"(enum 1 [0 0 0])"), Value.VInt(1))
    checkValue(choose(ml"(enum 2 [0 0 0])"), Value.VInt(2))
    assertEquals(
      ExprTraversal.foldNodes(SplitProducts.plan(first).expr, 0) {
        case (n, Compare(BuiltinCompareDomain.IntDomain, _, _, _)) => n + 1
        case (n, _)                                                => n
      },
      1
    )
  }

  test(
    "an opaque exit, different arities or a whole use keep branch results boxed"
  ) {
    val init = ml"[0 1]"
    val mixed = ml"(case (tag a [0 0 0]) 0 $init 1 $init b)"
    List(
      ml"(let [%0 (if true $init a)] (get-struct %0 0 2))",
      ml"(let [%0 (if true [1 1 1] $init)] (get-struct %0 0 2))",
      ml"(let [%0 $mixed] (get-struct %0 1 2))",
      ml"(let [%0 (if true $init $init)] [(get-struct %0 0 2) %0])"
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  private val payload = ml"(get-enum %0 1 0 [0 1])"
  private def select(rhs: Expr[Unit], some: Expr[Unit]): Expr[Unit] =
    ml"(let [%0 $rhs] (if (variant? %0 1 [0 1]) $some 0))"

  private def checkEnum(expr: Expr[Unit], expected: Int): Expr[Unit] = {
    val split = SplitProducts.plan(expr).expr
    val values =
      ToValue.traverse(List(expr, split))((_, _, _) => fail("global"))
    assertEquals(values.map(_.value), List.fill(2)(Value.VInt(expected)))
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, App(MakeEnum(_, _, _), _) | GetEnumElement(_, _, _, _, _)) =>
        true
      case (acc, _) => acc
    })
    split
  }

  test(
    "a folded match evaluates fields once in order, even for repeated and unused fields"
  ) {
    val value = ml"(enum 1 [0 3] (do (set! !1 1) 3) !1 (do (set! !1 2) 4))"
    val first = ml"(get-enum e 1 0 [0 3])"
    val second = ml"(get-enum e 1 1 [0 3])"
    val reads = ml"""
      (if (and (int/= $second 1) (int/= $first 3) (int/= $first 3)) !1 0)
    """
    val expr = ml"""
      (let-mut [!1]
        (do (set! !1 0)
          (let [e $value] (if (variant? e 1 [0 3]) $reads 0))))
    """
    val folded =
      SimplifyKnownConditions.simplifyKnownConditions(expr, CleanupPhase.Local)
    assertEquals(
      folded,
      ml"(let-mut [!1] (do (set! !1 0) (let [e $value] $reads)))"
    )
    val split = checkEnum(folded, 2)
    assertEquals(
      ExprTraversal.foldNodes(split, 0) {
        case (n, SetMut(_, _)) => n + 1
        case (n, _)            => n
      },
      3
    )
  }

  test("a folded tag with no remaining reads still evaluates its payload") {
    val expr = ml"""
      (let-mut [!1]
        (do (set! !1 0)
          (let [%0 (enum 1 [0 1] (do (set! !1 1) 2))]
            (if (variant? %0 0 [0 1]) 0 !1))))
    """
    val folded =
      SimplifyKnownConditions.simplifyKnownConditions(expr, CleanupPhase.Local)
    checkEnum(folded, 1)
  }

  test(
    "projection-only lets split nested pairs and boolean bindings without tag slots"
  ) {
    val fresh = ml"(enum 1 [0 1] [0 1])"
    val read = ml"(let [p $payload] (get-struct p 1 2))"
    val expr = ml"(let [%0 $fresh] $read)"
    val split = checkEnum(expr, 1)
    checkValue(expr, Value.VInt(1))
    val cond = mlBool"(let [%0 (enum 1 [0 1] 1)] (int/= $payload 1))"
    val boolSplit = checkEnum(ml"(if $cond 1 0)", 1)
    List(split, boolSplit).foreach { body =>
      assert(!ExprTraversal.foldNodes(body, false) {
        case (_, MakeEnum(_, _, _) | LetMut(_, _) | LetMutBool(_, _)) => true
        case (acc, _)                                                 => acc
      })
    }
  }

  test(
    "final planning splits the nested constructor exposed by the last cleanup round"
  ) {
    // Each round replaces one layer of projections with a new let. Exercise
    // both compilation paths, with and without the second cleanup phase.
    def nested(depth: Int): Expr[Unit] = {
      val value = (1 to depth).foldLeft(ml"(f x)") { (v, _) =>
        ml"(enum 1 [0 1] $v)"
      }
      val read = (1 to depth).foldLeft(ml"e") { (v, _) =>
        ml"(get-enum $v 1 0 [0 1])"
      }
      ml"(fn [f x] (let [e $value] $read))"
    }
    def cleanup(e: Expr[Unit], phase: CleanupPhase): Expr[Unit] =
      PostLoweringCleanup.postLoweringCleanup(
        e,
        LocalPassOptions.Default,
        phase
      )

    val local = cleanup(nested(5), CleanupPhase.Local)
    val inlined = cleanup(
      cleanup(nested(9), CleanupPhase.Local),
      CleanupPhase.AfterGlobalInlining
    )
    List(local, inlined).foreach { cleaned =>
      assertEquals(
        RefreshAnonBinders.refreshAnonBindersFrom(cleaned, 0L),
        ml"(fn [f x] (let [%0 (enum 1 [0 1] (f x))] $payload))"
      )
      val planned = SplitProducts.plan(cleaned).expr
      assertEquals(
        RefreshAnonBinders.refreshAnonBindersFrom(planned, 0L),
        ml"(fn [f x] (let [%0 (f x)] %0))"
      )
    }
  }

  test(
    "fresh payload bindings cannot shadow anonymous locals at either end of Long"
  ) {
    val expr = ml"""
      (let [%9223372036854775806 1
            %9223372036854775807 2
            %-9223372036854775808 3
            %0 (enum 1 [0 1] %9223372036854775806)]
        (if (and (int/= $payload 1) (int/= %-9223372036854775808 3))
          %9223372036854775807
          0))
    """
    val split = checkEnum(ml"(let-mut [!-9223372036854775807] $expr)", 2)
    val locals = ExprTraversal.allLocalAnonIds(split)
    assert(locals.intersect(ExprTraversal.allLocalAnonMutIds(split)).isEmpty)
  }

  test("without a match every read must project the constructed variant") {
    val fresh = ml"(enum 1 [1 1] 1)"
    val read = ml"(get-enum %0 1 0 [1 1])"
    List(
      ml"(get-enum %0 0 0 [1 1])",
      ml"(get-enum %0 1 1 [1 1])",
      ml"(get-enum %0 1 0 2 [1 1])",
      payload,
      ml"[$read %0]",
      ml"(fn [x] {:captures [%0]} slot-0)",
      ml"(let [a %0] (get-enum a 1 0 [1 1]))",
      ml"(let [%0 $fresh] $read)"
    ).foreach { body =>
      val expr = ml"(let [%0 $fresh] $body)"
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test("a local match splits Some and a projected pair through aliases") {
    val read = ml"(let [a $payload b a] (get-struct b 1 2))"
    val yes = ml"(let [%3 1] (enum 1 [0 1] [0 %3]))"
    val no = ml"(enum 0 [0 1])"
    val rhs = ml"(cond true $yes true $no :else $yes)"
    val split = checkEnum(select(rhs, read), 1)
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, MakeStruct(2) | GetStructElement(_, _, _)) => true
      case (acc, _)                                       => acc
    })
    checkEnum(select(ml"(if true $no $yes)", read), 0)
  }

  test(
    "a switch shares the widest payload and evaluates its fields once in order"
  ) {
    val narrow = ml"(enum 1 [0 1 2] 1)"
    val wide = ml"(enum 2 [0 1 2] (do (set! !1 2) 0) !1)"
    val read = ml"""
      (case (tag %0 [0 1 2])
        0 0
        1 (get-enum %0 1 0 [0 1 2])
        2 (get-enum %0 2 1 [0 1 2]))
    """
    def run(tag: Expr[Unit]): Expr[Unit] = {
      val choose = ml"(case (tag a [0 0 0]) 0 (enum 0 [0 1 2]) 1 $narrow $wide)"
      ml"(let [a $tag] (let-mut [!1] (do (set! !1 0) (let [%0 $choose] $read))))"
    }
    val _ = checkEnum(run(ml"(enum 0 [0 0 0])"), 0)
    val _ = checkEnum(run(ml"(enum 1 [0 0 0])"), 1)
    val split = checkEnum(run(ml"(enum 2 [0 0 0])"), 2)
    assertEquals(
      ExprTraversal.foldNodes(split, 0) {
        case (n, LetMut(_, _)) => n + 1
        case (n, _)            => n
      },
      3
    )
    // The wide arm is unreachable here, but its projection still rewrites.
    checkEnum(ml"(let [%0 $narrow] $read)", 1)
  }

  test("a variant set uses the new tag and leaves the consumer shared") {
    val rhs = ml"(if true (enum 0 [1 0 0] 1) (enum 2 [1 0 0]))"
    val expr = ml"""
      (let [%0 $rhs]
        (if (variant-set? %0 [1 2] [1 0 0])
          0
          (get-enum %0 0 0 [1 0 0])))
    """
    val split = checkEnum(expr, 1)
    assertEquals(
      ExprTraversal.foldNodes(split, 0) {
        case (n, CheckVariantSet(_, _, None, List(0, 0, 0))) => n + 1
        case (n, _)                                          => n
      },
      1
    )
  }

  test(
    "keep the pair boxed if the payload escapes or comes from an existing pair"
  ) {
    val fresh = ml"(enum 1 [0 1] [0 1])"
    val escaped = ml"""
      (let [b (let [%0 $fresh] (if (variant? %0 1 [0 1]) $payload [0 0]))]
        (get-struct b 1 2))
    """
    val repeated =
      select(fresh, ml"(let [a $payload] (get-struct $payload 1 2))")
    val choice = ml"(if true (enum 1 [0 1] b) $fresh)"
    val read = ml"(let [a $payload] (get-struct a 1 2))"
    val mixed = ml"(let [b [0 1]] ${select(choice, read)})"
    List(escaped, repeated, mixed).foreach { expr =>
      val split = checkEnum(expr, 1)
      assert(ExprTraversal.foldNodes(split, false) {
        case (_, MakeStruct(2)) => true
        case (acc, _)           => acc
      })
    }
  }

  test(
    "opaque exits, whole enum uses, shadowing and incompatible families stay boxed"
  ) {
    val fresh = ml"(enum 1 [0 1] 1)"
    List(
      select(ml"(if true $fresh a)", payload),
      select(ml"(if true $fresh (enum 0 [0 2]))", payload),
      select(fresh, ml"[$payload %0]"),
      select(fresh, ml"%0"),
      select(fresh, ml"(fn [a] {:captures [%0]} slot-0)"),
      select(fresh, ml"(let [%0 0] %0)"),
      select(fresh, ml"(get-enum %0 1 1 [0 1])"),
      select(fresh, ml"(get-enum %0 1 0 [1 1])"),
      select(ml"(enum 0 [0 1])", payload)
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test(
    "a search loop returns an existing entry and keeps the final Some(value)"
  ) {
    def exit(value: Expr[Unit]) = ml"(do (set! !2 2) (set! !1 $value) nil)"
    val found = exit(ml"(enum 1 [0 1] a)")
    val missing = exit(ml"(enum 0 [0 1])")

    def lookup(target: CheapExpr[Unit], expected: Value): Unit = {
      val step = ml"""
        (cond
          (int/= !2 $target) (let [a [!2 1]] $found)
          (int/= !2 0) (do (set! !2 1) nil)
          :else $missing)
      """
      val search =
        ml"(let-mut [!1 !2] (do (set! !2 0) (while (int/< !2 2) $step) !1))"
      val expr = ml"""
        (let [%0 $search]
          (if (variant? %0 1 [0 1])
            (enum 1 [0 1] (get-struct $payload 1 2))
            (enum 0 [0 1])))
      """
      val split = SplitProducts.plan(expr).expr
      val values =
        ToValue.traverse(List(expr, split))((_, _, _) => fail("global"))
      assertEquals(values.map(_.value), List.fill(2)(expected))
      assertEquals(
        ExprTraversal.foldNodes(split, 0) {
          case (n, App(MakeEnum(_, _, _), _)) => n + 1
          case (n, _)                         => n
        },
        1
      )
    }
    lookup(ml"0", Value.VOption.some(Value.VInt(1)))
    lookup(ml"1", Value.VOption.some(Value.VInt(1)))
    lookup(ml"2", Value.VOption.none)
  }

  test(
    "zero iterations use the initial payload and later exits can change the tag"
  ) {
    val step = ml"(do (set! !1 (enum 0 [0 1])) (set! !2 false) nil)"
    def search(start: Expr[Unit]) = {
      val rhs = ml"""
        (let-mut [!2 !1]
          (do (set! !1 (enum 1 [0 1] [1 0]))
              (set! !2 $start)
              (while !2 $step)
              !1))
      """
      select(rhs, ml"(let [a $payload] (get-struct a 0 2))")
    }
    val split = checkEnum(search(ml"false"), 1)
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, MakeStruct(2)) => true
      case (acc, _)           => acc
    })
    checkEnum(search(ml"true"), 0)
  }

  test(
    "a nested assignment in a later field cannot overwrite the first field"
  ) {
    val secondField = ml"(do (set! !1 (enum 1 [0 2] 0 0)) 0)"
    val rhs = ml"""
      (let-mut [!1]
        (do (set! !1 (enum 1 [0 2] 1 $secondField))
            (while (int/= 0 1) nil)
            !1))
    """
    val read = ml"(if (variant? %0 1 [0 2]) (get-enum %0 1 0 [0 2]) 0)"
    checkEnum(ml"(let [%0 $rhs] $read)", 1)
  }

  test("shared slots, other reads and opaque loop writes stay boxed") {
    val init = mlBool"(set! !1 (enum 1 [0 1] 1))"
    def loop(step: Expr[Unit]) = ml"(do (while (int/= 0 1) $step) !1)"
    def search(step: Expr[Unit]) =
      select(ml"(let-mut [!1] (do (assert $init) ${loop(step)}))", payload)
    val overwrite = ml"(do (set! !1 (enum 1 [0 1] 0)) $payload)"
    val read = select(loop(ml"nil"), overwrite)
    List(
      ml"(let-mut [!1] (do (assert $init) $read))",
      search(ml"!1"),
      // The Let helper would erase this alias and repeat the direct read.
      search(ml"(let [a !1] a)"),
      search(ml"(do (set! !1 b) nil)"),
      search(ml"(do (set! !1 (enum 0 [0 2])) nil)"),
      search(ml"(let-mut [!1] (do (assert $init) nil))")
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test("a pending value crosses a back edge through a tail-call temporary") {
    val step = ml"""
      (if (variant? !1 0 [0 1])
        (let [%0 (enum 1 [0 1] 42)] (do (set! !1 %0) nil))
        (do (set! !3 (get-enum !1 1 0 [0 1])) (set! !2 false) nil))
    """
    val run = ml"""
      (let-mut [!1 !2 !3]
        (do (set! !1 (enum 0 [0 1])) (set! !2 true) (while !2 $step) !3))
    """
    checkEnum(run, 42)
  }

  test("carried tags and payloads change together and preserve snapshots") {
    val swap = ml"""
      (enum 2 [0 1 2] (get-enum !1 2 1 [0 1 2]) (get-enum !1 2 0 [0 1 2]))
    """
    val read = ml"""
      (case (tag !1 [0 1 2])
        0 0
        1 (get-enum !1 1 0 [0 1 2])
        2 (get-enum !1 2 1 [0 1 2]))
    """
    val run = ml"""
      (let-mut [!1]
        (do (set! !1 (enum 2 [0 1 2] 7 3))
            (set! !1 $swap)
            (let [saved !1]
              (do (set! !1 (enum 0 [0 1 2]))
                  (set! !1 (enum 1 [0 1 2] (get-enum saved 2 1 [0 1 2])))
                  $read))))
    """
    checkEnum(run, 7)
  }

  test("evaluate every field before a loop update overwrites the old payload") {
    val late = ml"(do (set! !1 (enum 1 [0 2] 3 4)) 5)"
    val run = ml"""
      (let-mut [!1]
        (do (set! !1 (enum 1 [0 2] 1 2))
            (set! !1 (enum 1 [0 2] (get-enum !1 1 1 [0 2]) $late))
            (if (variant? !1 1 [0 2]) (get-enum !1 1 0 [0 2]) 0)))
    """
    checkEnum(run, 2)
  }

  test(
    "an escaping alias, opaque input or mismatched family keeps loop state boxed"
  ) {
    val read = ml"(if (variant? !1 1 [0 1]) (get-enum !1 1 0 [0 1]) 0)"
    def run(body: Expr[Unit]) =
      ml"(let-mut [!1] (do (set! !1 (enum 1 [0 1] 42)) $body))"
    List(
      run(ml"(let [saved !1 n $read] (if (int/= n 42) saved (enum 0 [0 1])))"),
      run(ml"(let [n $read] (fn [x] {:captures [!1]} slot-0))"),
      run(ml"(let-mut [!1] (do (set! !1 (enum 0 [0 1])) $read))"),
      run(ml"(do (set! !1 (f 0)) $read)"),
      run(ml"(do (set! !1 (enum 0 [0 2])) $read)"),
      run(ml"(let [a !1] (if (variant? a 1 [0 2]) $read 0))"),
      run(ml"(if (variant? !1 1 [0 1]) (get-enum !1 1 1 [0 1]) 0)"),
      ml"(fn [arg] ${run(ml"(do (set! !1 arg) $read)")})"
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test("a snapshot through an immutable alias survives a subsequent write") {
    val save = ml"(let [%0 !1] (do (set! !1 [1 0]) (get-struct %0 0 2)))"
    checkValue(ml"(let-mut [!1] (do (set! !1 [0 1]) $save))", Value.VInt(0))
  }

  test("destructure a loop result when only the last field is read") {
    val step = ml"""
      (let [a (let [b (get-struct !1 0 2)] [(get-struct !1 1 2) b])]
        (do (set! !3 a) (set! !2 false) nil))
    """
    val loop = ml"""
      (let-mut [!2 !1 !3]
        (do (set! !1 [0 1]) (set! !2 true) (while !2 $step) !3))
    """
    checkValue(ml"(let [%0 $loop] (get-struct %0 1 2))", Value.VInt(0))
    // The returned pair must stay boxed. Its independent inputs can split.
    val boxed = SplitProducts.plan(loop).expr
    assertEquals(
      ExprTraversal.foldNodes(boxed, 0) {
        case (n, MakeStruct(2)) => n + 1
        case (n, _)             => n
      },
      1
    )
  }

  test("the second field of a loop result uses the Let inside the loop body") {
    val step = ml"(let [a 1] (do (set! !1 [0 a]) (set! !2 false) nil))"
    val loop = ml"(do (while !2 $step) !1)"
    val read = ml"(do (set! !2 true) (let [%0 $loop] (get-struct %0 1 2)))"
    // Evaluating Local(a) after the loop would pick up the outer zero.
    checkValue(ml"(let [a 0] (let-mut [!2 !1] $read))", Value.VInt(1))
  }

  test(
    "bind a loop directly and snapshot a field computed from a body-local slot"
  ) {
    val step = ml"""
      (let-mut [!2]
        (do (set! !2 (get-struct !1 0 2)) (set! !1 [1 !2]) nil))
    """
    val loop = ml"(do (while (int/= (get-struct !1 0 2) 0) $step) !1)"
    // Overwrite the result after the loop, before reading the saved field.
    val read = ml"(let [%0 $loop] (do (set! !1 [0 1]) (get-struct %0 1 2)))"
    def run(initial: Expr[Unit]) =
      ml"(let-mut [!1] (do (set! !1 $initial) $read))"

    checkValue(run(ml"[0 1]"), Value.VInt(0))
    checkValue(run(ml"[1 2]"), Value.VInt(2)) // zero iterations
  }

  test("a producer's inner let must not capture a name in the continuation") {
    val init = ml"(let [a 1] [a 0])"
    val expr = ml"(let [a 0 %0 $init] [(get-struct %0 0 2) a])"
    assertEquals(SplitProducts.plan(expr).expr, expr)
    val use = ml"(if (int/= a 1) 1 0)"
    checkValue(ml"(let [%0 $init a (get-struct %0 0 2)] $use)", Value.VInt(1))
  }

  test("split boolean bindings and preserve nested boxed fields") {
    val test = mlBool"""
      (let-mut [!1]
        (let [%0 [1 0]]
          (and (set! !1 %0) (= (get-struct !1 1 2) 0))))
    """
    checkValue(ml"(if $test 1 0)", Value.VInt(1))
    val nested = ml"(let [%0 [[1 0] 0]] (get-struct (get-struct %0 0 2) 0 2))"
    val split = SplitProducts.plan(nested).expr
    assertEquals(
      ToValue.traverse(List(split))((_, _, _) => fail("global")).head.value,
      Value.VInt(1)
    )
    assertEquals(
      ExprTraversal.foldNodes(split, 0) {
        case (n, MakeStruct(2)) => n + 1
        case (n, _)             => n
      },
      1
    )
  }

  test(
    "whole uses, ambiguous writes, bad projections and shadowing keep the group boxed"
  ) {
    val init = ml"[0 1]"
    val use = ml"(get-struct %0 0 2)"
    def write(v: Expr[Unit]) =
      ml"(let-mut [!1] (do (set! !1 %0) (set! !1 $v) (get-struct !1 0 2)))"
    List(
      ml"[$use %0]",
      ml"(b $use %0)",
      ml"(fn [a] {:captures [%0]} slot-0)",
      ml"(let [%0 $init] $use)",
      ml"(let [a %0] [$use a])",
      ml"(get-struct %0 2 2)",
      ml"(get-struct %0 0 3)",
      write(ml"[1 1 1]"),
      write(ml"a"),
      ml"(let-mut [!1] (do (set! !1 %0) (while true (get-struct !1 0 2)) !1))"
    ).foreach { body =>
      val expr = ml"(let [%0 $init] $body)"
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test(
    "only saturated calls to known fresh producers with projected results qualify"
  ) {
    val a = Identifier.Name("a")
    val fields = ml"[b 0]"
    val producer = ml"(fn [b] $fields)"
    val summary = SplitProducts.plan(producer).result
    def selected(call: Expr[Unit], in: Expr[Unit]) =
      SplitProducts.plan(ml"(let [%0 $call] $in)").directCalls {
        (_, pack, name) =>
          if (pack == PackageName.PredefName && name == a)
            summary.map(r => (name, r))
          else None
      }
    val direct = ml"(Bosatsu.Predef/a 1)"
    val first = ml"(get-struct %0 0 2)"
    assertEquals(
      selected(direct, ml"(get-struct %0 1 2)").get(Left(LocalAnon(0))),
      Some(a)
    )
    assert(selected(direct, ml"[$first %0]").isEmpty)
    assert(selected(ml"(Bosatsu.Predef/a 1 1)", first).isEmpty)
    assert(selected(ml"(Bosatsu.Predef/b 1)", first).isEmpty)
    assert(selected(ml"(a 1)", first).isEmpty)
    assert(SplitProducts.result(ml"(fn a [b] $fields)").isEmpty)
    assert(SplitProducts.result(ml"(fn [b] {:captures [k]} $fields)").isEmpty)
    assert(SplitProducts.result(ml"(fn [b] (if true $fields b))").isEmpty)
  }

  test("a deep expression can be rewritten without using the call stack") {
    val body =
      (1 to 20000).foldLeft[Expr[Unit]](ml"(get-struct %0 0 2)") { (acc, _) =>
        ml"(a 1 $acc)"
      }
    val split = SplitProducts.plan(ml"(let [%0 [0 1]] $body)").expr
    assertEquals(
      ExprTraversal.foldNodes(split, 0) {
        case (n, Let(_, _, _)) => n + 1
        case (n, _)            => n
      },
      2
    )
  }

  test(
    "projection-only splitting is stack safe under a deep application spine"
  ) {
    val body =
      (1 to 20000).foldLeft[Expr[Unit]](payload)((acc, _) => ml"(a 1 $acc)")
    val split = SplitEnumProjections(ml"(let [%0 (enum 1 [0 1] (f x))] $body)")
    assert(!ExprTraversal.existsValue(split, enterBodies = true) {
      case MakeEnum(_, _, _) | GetEnumElement(_, _, _, _, _) => true
      case _                                                 => false
    })
  }

  test("deeply nested product exits are stack safe") {
    val init = ml"[1 0]"
    val rhs =
      (1 to 20000).foldLeft(init)((rest, _) => ml"(if true $init $rest)")
    val split = SplitProducts.plan(ml"(let [%0 $rhs] (get-struct %0 0 2))").expr
    assertEquals(
      ExprTraversal.foldNodes(split, 0) {
        case (n, SetMut(_, _)) => n + 1
        case (n, _)            => n
      },
      20001
    )
  }
}
