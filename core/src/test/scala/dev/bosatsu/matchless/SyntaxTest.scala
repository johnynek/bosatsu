package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.library.{Name, Version}
import dev.bosatsu.{Identifier, Lit, PackageName}

class SyntaxTest extends munit.FunSuite {
  import Expr.{TrueExpr, UnitExpr, isTrueExpr}
  import Syntax.*
  import MatchlessEdnLaws.{exact, read}

  private inline def checkExpr(inline text: String): Unit =
    exact(ml(text), read(MatchlessEdn.parseExpr[Unit](text)))

  private inline def checkBool(inline text: String): Unit =
    exact(mlBool(text), read(MatchlessEdn.parseBool[Unit](text)))

  test("runtime strings use the same roots and errors as the EDN codec") {
    def body(value: Int): String = s"(let [x $value] true)"
    exact(tryMl(body(42)).get, ml("(let [x 42] true)"))
    exact(tryMlBool(body(42)).get, mlBool("(let [x 42] true)"))
    List("(", "(let [x] true)", "(with-origins [1] A/x)").foreach { text =>
      assertEquals(
        tryMl(text).failed.get.getMessage,
        MatchlessEdn.parseExpr[Unit](text).swap.toOption.get
      )
      assertEquals(
        tryMlBool(text).failed.get.getMessage,
        MatchlessEdn.parseBool[Unit](text).swap.toOption.get
      )
    }
    assert(tryMl("false").isSuccess)
    assert(tryMlBool("false").isFailure)
  }

  test("interpolate typed subtrees in both roots without rebuilding them") {
    val init: Expr[Unit] = ml"(Demo/f x)"
    val cond: BoolExpr[Unit] = mlBool"(int/< x 10)"
    val body = ml"(if $cond $init nil)"
    exact(ml"(fn [x] $body)", ml("(fn [x] (if (int/< x 10) (Demo/f x) nil))"))
    exact(
      mlBool"(let [y $init] $cond)",
      mlBool("(let [y (Demo/f x)] (int/< x 10))")
    )
    assert(ml"$init" eq init)
    assert(mlBool"$cond" eq cond)
    exact(ml"($init $body)", App(init, NonEmptyList.one(body)))
    exact(mlBool"(and $cond $cond)", And(cond, cond))
  }

  test("enum sizes inferred at compile time agree with the runtime readers") {
    val x = ml"x"
    val test = mlBool"(variant-set? $x [1 2] [0 2 2])"
    val projection = ml"(get-enum $x 2 1 [0 2 2])"
    val ctor = ml"(make-enum 1 [0 2 2])"
    exact(test, CheckVariantSet(x, NonEmptyList.of(1, 2), None, List(0, 2, 2)))
    exact(mlBool"(variant? $x 1 [0 2])", CheckVariantSet.one(x, 1, List(0, 2)))
    exact(projection, GetEnumElement(x, 2, 1, 2, List(0, 2, 2)))
    exact(ctor, MakeEnum(1, 2, List(0, 2, 2)))
    exact(tryMl("(make-enum 1 [0 2 2])").get, ctor)
    exact(tryMlBool("(variant-set? x [1 2] [0 2 2])").get, test)
  }

  test("str/zero is the only cursor literal") {
    exact(ml"str/zero", CursorZero)
    checkExpr("str/zero")
    checkExpr("(let-mut [!0] (do (set! !0 str/zero) (str/slice s !0 nil)))")
    assert(tryMl("(str/slice s 0 nil)").isFailure)
    assert(tryMl("(str/slice s str/zero 1)").isFailure)
    assert(tryMlBool("(str/next? :advance s (i64 0) nil nil)").isFailure)
    assert(
      tryMlBool("""(str/find? :prefix s str/zero 0 "x" nil nil)""").isFailure
    )
  }

  test("cursor modes, bounds and output cells agree with the runtime reader") {
    checkExpr("(str/slice s !0 !1)")
    checkBool("(str/next? :advance s !0 !1 !0)")
    checkBool("(str/next? :require-end s str/zero nil !1)")
    checkBool("""(str/find? :prefix s str/zero nil "👋" !0 !1)""")
    checkBool("""(str/find? :suffix s !0 !1 "z" !0 nil)""")
    checkBool("""(str/find? :anywhere s !0 !1 "x" nil !1)""")
  }

  test("cheap operands and predicate splices stay distinct") {
    val x = ml"x"
    exact(mlBool"(true? $x)", isTrueExpr(x))
    exact(mlBool"(int/< $x $x)", mlBool("(int/< x x)"))
    exact(ml"(get-struct $x 1 2)", ml("(get-struct x 1 2)"))
    exact(ml"(if ${mlBool"(= $x 1)"} $x 0)", ml("(if (= x 1) x 0)"))
    val projected = ml"(get-struct $x 1 2)"
    exact(mlBool"(= $projected 1)", mlBool("(= (get-struct x 1 2) 1)"))
  }

  test(
    "interpolator leaves EDN escapes, dollar signs and literal text intact"
  ) {
    val arg = ml"slot-0"
    exact(
      ml"""["#ml0# $$" $arg "a\nλ" \space (global "Bosatsu/Predef" splice)]""",
      ml(
        """["#ml0# $" slot-0 "a\nλ" \space (global "Bosatsu/Predef" splice)]"""
      )
    )
  }

  test("printed closure slots work verbatim in both interpolators") {
    val slot = ClosureSlot(1)
    val cond = isTrueExpr(slot)
    assertEquals(MatchlessEdn.exprDoc[Unit](slot).render(80), "slot-1")
    assertEquals(MatchlessEdn.boolDoc[Unit](cond).render(80), "slot-1")
    exact(ml"slot-1", slot)
    exact(mlBool"slot-1", cond)
    val arg = ml"x"
    exact(ml"(slot-1 $arg)", App(slot, NonEmptyList.one(arg)))
    exact(ml"""(name "slot-1")""", Local(Identifier.Name("slot-1")))
    exact(ml("slot$1"), slot)
    exact(mlBool"slot$$1", cond)
    exact(tryMl("slot$1").get, slot)
    exact(tryMlBool("slot$1").get, cond)
  }

  test("splices run once in source order across deferred subtrees") {
    val calls = List.newBuilder[Int]
    def value(n: Int): Expr[Unit] = {
      calls += n
      Literal(Lit(n))
    }
    def pred(n: Int): BoolExpr[Unit] = {
      calls += n
      TrueConst
    }
    val tree = ml"""(if ${pred(1)}
       (let [a 1 b 2 c 3 d 4 e 5 f 6 g 7 h 8 i 9 j 0 k 1 l 2 m 3 n 4 o 5 p 6]
         ${value(2)})
       (if ${pred(3)} ${value(4)} ${value(5)}))"""
    assertEquals(calls.result(), List(1, 2, 3, 4, 5))
    exact(
      tree,
      ml("""(if true
       (let [a 1 b 2 c 3 d 4 e 5 f 6 g 7 h 8 i 9 j 0 k 1 l 2 m 3 n 4 o 5 p 6] 2)
       (if true 4 5))""")
    )
  }

  test("the root determines every let, including the terminal true") {
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val init = Literal(Lit(1))
    inline val text = "(let [x 1 y x] true)"
    exact(ml(text), Let(Right(x), init, Let(Right(y), Local(x), TrueExpr)))
    exact(
      mlBool(text),
      LetBool(Right(x), init, LetBool(Right(y), Local(x), TrueConst))
    )
    exact(ml("(let [x y] x)"), Let(Right(x), Local(y), Local(x)))
    checkBool("(let-mut [!0 !1] (let [x (let [y 1] y)] (and (set! !0 x) !1)))")
  }

  test(
    "preserve raw closures, constructor applications, branches and effects"
  ) {
    checkExpr("""
      (fn dispatch [x (backtick "x")] {:captures [k A.B/f]}
        (case (tag x [0 0 2 0])
          0 nil
          2 (let [%0 (get-enum x 2 0 [0 0 2 0])
                  %1 (get-enum x 2 1 [0 0 2 0])]
              (slot-0 [%1 %0]))
          (dispatch Test/fallback)))
    """)
    checkExpr("(case (tag x [0 0]) 1 true 0 false)")
    checkExpr("""
      (let-mut [!0 !1]
        (do (set! !0 true)
            (assert (and (set! !1 false) true))
            (while !0
              (if (let [x (get-struct pair 1 2)] (int/< x 3))
                (do (set! !0 false) nil)
                (do (set! !1 (nat/prev !1)) nil)))
            !1))
    """)
    checkExpr("""
      (fn [x]
        [((app if x) x)
         (make-struct 3)
         (make-enum 1 [0 2])
         (enum 1 [0 2] nat/zero (nat/succ x))
         (global "A/B" (operator "/"))
         (synthetic "_with/slash")
         (name "true")])
    """)
  }

  test("lift exact integer, character, string, and floating-point values") {
    checkExpr("""
      [18446744073709551617N -9223372036854775809N
       (i64 -9223372036854775808) (i64 9223372036854775807)
       "a\nλ" (char "😀") \space -0.0 (f64-bits "fff8000000000001")]
    """)
    exact(
      ml("""(f64-bits "7ff8000000000002")"""),
      Literal(Lit.Float64.fromRawLongBits(0x7ff8000000000002L))
    )
    checkBool("""
      (and (and (= x "a") (not= x 1))
           (int/< x y) (i64/<= x (i64 2))
           (f64/> x -0.0) (>= x 0)
           (nat/zero? %0) (nat/succ? !1)
           (variant? x 1 [0 2])
           (variant-set? y [0] [0 0]))
    """)
  }

  test("flat vectors and conjunctions lift 256 nested nodes at both roots") {
    inline val bindings =
      "x 0 x 1 x 2 x 3 x 4 x 5 x 6 x 7 x 8 x 9 x 10 x 11 x 12 x 13 x 14 x 15 "
    inline val group = bindings + bindings + bindings + bindings
    inline val all = group + group + group + group
    inline val terms = "a b c d e f g h i j k l m n o p "
    inline val block = terms + terms + terms + terms
    checkExpr("(let [" + all + "] x)")
    checkBool("(and " + block + block + block + block + ")")
  }

  test("deferred macro subtrees share the caller's origin across branches") {
    inline val fields = "x A/x y B/y z C/z w D/w "
    inline val bindings = fields + fields + fields + fields + fields
    inline val body = "(let [" + bindings + "] A/x)"
    inline val text =
      "(if (let [" + bindings + "] B/y) " + body + " " + body + ")"
    var calls = 0
    def next(): Int = {
      calls += 1
      calls
    }
    val tree = matchless(next())(text)
    assertEquals(calls, 1)
    exact(
      tree,
      read(MatchlessEdn.parseExpr[Int]("(with-origins [1] " + text + ")"))
    )
  }

  test("opaque origins are evaluated once even with zero or repeated globals") {
    given cats.Eq[Object] = cats.Eq.instance(_ eq _)
    var calls = 0
    val token = new Object
    def next(): Object = {
      calls += 1
      token
    }
    val pack = PackageName.parts("A", "B")
    val global = Global(token, pack, Identifier.Name("x"))
    exact(matchless(next())("nil"), UnitExpr)
    assertEquals(calls, 1)
    exact(matchless(next())("A.B/x"), global)
    assertEquals(calls, 2)
    exact(
      matchless(next())("(A.B/x A.B/x)"),
      App(global, NonEmptyList.one(global))
    )
    assertEquals(calls, 3)
    exact(matchlessBool(next())("true"), TrueConst)
    assertEquals(calls, 4)
    exact(matchlessBool(next())("A.B/x"), isTrueExpr(global))
    assertEquals(calls, 5)
    exact(
      matchlessBool(next())("(int/= A.B/x A.B/x)"),
      Compare(BuiltinCompareDomain.IntDomain, global, CompareRel.Eq, global)
    )
    assertEquals(calls, 6)
  }

  test("interpolation compacts static slots only after resolving the splices") {
    val foo: Expr[Unit] = ml"42"
    val capture: Expr[Unit] = ml"slot-0"
    val input = ml"""
      (fn [x] {:captures [$foo $capture Other/v !0]}
        (fn [y] {:captures [slot-1 slot-0 slot-3 slot-2]} [slot-0 slot-1 slot-2 slot-3]))
    """
    val expected = ml"""
      (let [%0 !0]
        (fn [x] {:captures [slot-0 %0]}
          (fn [y] {:captures [slot-0 slot-1]} [slot-0 42 slot-1 Other/v])))
    """
    exact(input, expected)
  }

  test("predicate and library readers preserve captures in nested lambdas") {
    checkBool("(let [f (fn [x] {:captures [y]} slot-0)] true)")
    inline val expr = """
      (with-origins [["math" "1.0.0"] ["math" "2.0.0"]]
        (fn [x] {:captures [Math.Core/f (at 1 Math.Core/f)]} (slot-1 (slot-0 x))))
    """
    inline val pred = """
      (with-origins [["math" "1.0.0"] ["math" "2.0.0"]]
        (let [f (fn [x] {:captures [(at 1 Math.Core/f)]} (slot-0 x))]
          (let [y (f 1)] (= y 0))))
    """
    exact(mlLibrary(expr), read(MatchlessEdn.parseExpr[LibraryScope](expr)))
    exact(mlLibraryBool(pred), read(MatchlessEdn.parseBool[LibraryScope](pred)))
  }

  test("a body copied from library show retains its defining scope") {
    // ./bosatsuj show --name core_alpha --value Bosatsu/Char::char_to_Int --ir matchless
    val tree = mlLibrary("""
      (with-origins [["core_alpha" "9.1.0"]]
        Bosatsu.Predef/char_to_Int)
    """)
    val expected = Global(
      (Name("core_alpha"), Version(9, 1, 0)),
      PackageName.PredefName,
      Identifier.Name("char_to_Int")
    )
    exact(tree, expected)
    assertEquals(
      MatchlessEdn.exprDoc(tree).render(52),
      """(with-origins [["core_alpha" "9.1.0"]]
        |  Bosatsu.Predef/char_to_Int)""".stripMargin
    )
  }

  test(
    "library readers preserve distinct versions of the same global at both roots"
  ) {
    inline val expr = """
      (with-origins [["math" "1.0.0-rc.1+build.2"] ["math" "2.0.0"]]
        (fn [x] [(Math.Core/f x) ((at 1 Math.Core/f) x)]))
    """
    inline val pred = """
      (with-origins [["math" "1.0.0-rc.1+build.2"] ["math" "2.0.0"]]
        (int/not= Math.Core/f (at 1 Math.Core/f)))
    """
    exact(mlLibrary(expr), read(MatchlessEdn.parseExpr[LibraryScope](expr)))
    exact(mlLibraryBool(pred), read(MatchlessEdn.parseBool[LibraryScope](pred)))
  }
}
