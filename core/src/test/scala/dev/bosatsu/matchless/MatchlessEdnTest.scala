package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.edn.{Edn, EdnCodec}
import dev.bosatsu.{Identifier, Lit, PackageName, Platform, library}
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop.forAll

class MatchlessEdnTest extends munit.ScalaCheckSuite {
  import Expr.{TrueExpr, UnitExpr, isTrueExpr}
  import MatchlessEdn.*
  import MatchlessEdnLaws.{exact, read, parse, difference}

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 60 else 15
    )

  private val generated = new MatchlessEdnGen(Gen.chooseNum(-2, 2))
  private val widths = Gen.choose(1, 140)

  property("runtime readers and interpolators preserve trees at both roots") {
    import Syntax.*
    val nodes = new MatchlessEdnGen(Gen.const(()))
    forAll(nodes.expr(4), nodes.bool(4), widths) { (e, b, width) =>
      val value = tryMl(exprDoc(e).render(width)).get
      val cond = tryMlBool(boolDoc(b).render(width)).get
      exact(ml"(if $cond $value nil)", If(b, e, UnitExpr))
      exact(
        mlBool"(let [x $value] $cond)",
        LetBool(Right(TestName("x")), e, b)
      )
    }
  }

  test("capture computations become ordered lets and preserve existing locals") {
    import Syntax.*
    val input = ml"""
      (fn [x] {:captures [!0 %0 (do (set! !0 2) !0) (get-struct p 0 2)]} slot-0)
    """
    val expected = ml"""
      (let [%1 !0 %2 (do (set! !0 2) !0) %3 (get-struct p 0 2)]
        (fn [x] {:captures [%1 %0 %2 %3]} slot-0))
    """
    exact(input, expected)
    exact(tryMl(exprDoc(input).render(40)).get, expected)
  }

  test("choose snapshot ids and order after expanding expression splices") {
    import Syntax.*
    val first = ml"(do (set! !0 1) 3)"
    val local = ml"%0"
    exact(
      ml"(fn [x] {:captures [$first !0 $local]} slot-1)",
      ml"(let [%1 $first %2 !0] (fn [x] {:captures [%1 %2 %0]} slot-1))"
    )
  }

  generated.exprRoots(4).foreach { case (kind, gen) =>
    property(s"Expr: exact EDN and text round trip for $kind") {
      forAll(gen, widths)((e, w) => MatchlessEdnLaws.expr(e, w))
    }
  }
  generated.boolRoots(4).foreach { case (kind, gen) =>
    property(s"BoolExpr: exact EDN and text round trip for $kind") {
      forAll(gen, widths)((b, w) => MatchlessEdnLaws.bool(b, w))
    }
  }

  private val x = TestName("x")
  private val y = TestName("y")
  private val one = Literal(Lit(1))
  private val zero = Literal(Lit(0))
  private val variable = Local(x)
  private val pack = PackageName.parts("A", "B")
  private val codec = exprCodec[Unit]
  private val predicate = boolCodec[Unit]

  private def value(s: String): Expr[Unit] = read(parseExpr[Unit](s))
  private def testOf(s: String): BoolExpr[Unit] = read(parseBool[Unit](s))

  test("a cursor constant cannot be abbreviated as a predicate reference") {
    // The structural codec also round trips untyped trees.
    val tree = Expr.isTrueExpr(CursorZero)
    assertEquals(predicate.render(tree, 80), "(true? str/zero)")
    exact(testOf("(true? str/zero)"), tree)
    assert(parseBool[Unit]("str/zero").isLeft)
  }

  test("a surrounding parser owns its closing delimiter") {
    import cats.parse.{Parser as P}
    List(('(', ')'), ('[', ']'), ('{', '}')).foreach { case (open, close) =>
      val group = P.char(open) *> Edn.parser.rep0 <* P.char(close)
      val expressions = P.char(open) *> codec.parser.rep0 <* P.char(close)
      assertEquals(group.parseAll(s"$open$close"), Right(Nil))
      assertEquals(group.parseAll(s"${open}x$close"), Right(List(Edn.ESymbol("x"))))
      assertEquals(
        expressions.parseAll(s"${open}(f x)[x y]$close"),
        Right(List(value("(f x)"), value("[x y]")))
      )
    }
    assert(Edn.parseAll("([)]").isLeft)
  }

  test("a wide switch preserves every arm and checks the last tag against the family size") {
    val size = if (Platform.isScalaJvm) 32768 else 4096
    val family = Edn.EVector(List.fill(size)(Edn.ESymbol("0")))
    val header = Edn.EList(List(Edn.ESymbol("tag"), Edn.ESymbol("x"), family))
    def switch(last: Int): Edn = {
      val arms = List.tabulate(size)(i =>
        List(Edn.ESymbol((if (i == size - 1) last else i).toString), Edn.ENil)
      )
      Edn.EList(Edn.ESymbol("case") :: header :: arms.flatten)
    }
    read(codec.decode(switch(size - 1))) match {
      case SwitchVariant(_, _, arms, None) =>
        assertEquals(arms.toList.map(_._1), (0 until size).toList)
      case _ => fail("expected a switch without a default")
    }
    assert(codec.decode(switch(size)).isLeft)
  }

  test(
    "narrow layouts keep captures, case arms and sequential bindings together"
  ) {
    val text =
      """(fn dispatch [x] {:captures [k]}
        |  (case (tag x [0 0 2 0])
        |    0 nil
        |    2 (let [%0 (get-enum x 2 0 [0 0 2 0])
        |            %1 (get-enum x 2 1 [0 0 2 0])]
        |        (slot-0 [%1 %0]))
        |    (dispatch Test/fallback)))""".stripMargin
    val tree = value(text)
    assertEquals(exprDoc(tree).render(48), text)
    assertEquals(codec.render(tree, 48), text)
    assertEquals(
      codec.render(tree, 200),
      text.linesIterator.map(_.trim).mkString(" ")
    )
    val condition =
      """(let [x (parse raw)
        |      y (normalize x)]
        |  (and (< y 20) (> y 0)))""".stripMargin
    val b = testOf(condition)
    assertEquals(boolDoc(b).render(34), condition)
    assertEquals(predicate.render(b, 34), condition)
  }

  test("all depth-one lets, applications, and branches over a small domain") {
    val atoms = List(variable, LocalAnon(0), zero, TrueExpr, UnitExpr)
    val conditions =
      List(TrueConst, isTrueExpr(variable), EqualsLit(variable, Lit(0)))
    val binders = List(Right(x), Left(LocalAnon(0)))
    for (a <- atoms; b <- atoms) {
      MatchlessEdnLaws.expr[Unit](App(a, NonEmptyList.one(b)), 24)
      binders.foreach(arg => MatchlessEdnLaws.expr[Unit](Let(arg, a, b), 24))
      conditions.foreach(c => MatchlessEdnLaws.expr[Unit](If(c, a, b), 24))
      for (default <- List(None, Some(UnitExpr)))
        MatchlessEdnLaws.expr[Unit](
          SwitchVariant(
            variable,
            List(0, 0),
            NonEmptyList.of(0 -> a, 1 -> b),
            default
          ),
          24
        )
    }
    for (b <- conditions) {
      conditions.foreach(c => MatchlessEdnLaws.bool[Unit](And(b, c), 24))
      for (arg <- binders; a <- atoms)
        MatchlessEdnLaws.bool[Unit](LetBool(arg, a, b), 24)
    }
  }

  test(
    "the expected root selects every binder, but initializers are always expressions"
  ) {
    val text = "(let [x 1 y x] true)"
    exact(value(text), Let(Right(x), one, Let(Right(y), variable, TrueExpr)))
    exact(
      testOf(text),
      LetBool(Right(x), one, LetBool(Right(y), variable, TrueConst))
    )
    assertEquals(codec.render(value(text)), text)
    assertEquals(predicate.render(testOf(text)), text)
    val inner = Let(Right(x), one, variable)
    val b = LetBool(Right(x), inner, EqualsLit(variable, Lit(1)))
    exact(
      value("\n (if (let [x (let [x 1] x)] (= x 1)) x 0) \n"),
      If(b, variable, zero)
    )
    val cells = "(let-mut [!0 !1] true)"
    exact(
      value(cells),
      LetMut(LocalAnonMut(0), LetMut(LocalAnonMut(1), TrueExpr))
    )
    exact(
      testOf(cells),
      LetMutBool(LocalAnonMut(0), LetMutBool(LocalAnonMut(1), TrueConst))
    )
  }

  test(
    "readable forms have the intended raw trees, including noncanonical calls and branches"
  ) {
    exact(
      value("(app if x)"),
      App(Local(TestName("if")), NonEmptyList.one(variable))
    )
    exact(
      value("(A.B/if x)"),
      App(Global((), pack, TestName("if")), NonEmptyList.one(variable))
    )
    exact(
      value("(fn self [x] {:captures [y]} (slot-0 x))"),
      Lambda(
        List(Local(y)),
        Some(TestName("self")),
        NonEmptyList.one(x),
        App(ClosureSlot(0), NonEmptyList.one(variable))
      )
    )
    exact(
      value("(cond x 1 true 0 :else nil)"),
      If(isTrueExpr(variable), one, If(TrueConst, zero, UnitExpr))
    )
    exact(value("(do (assert true) x)"), Always(TrueConst, variable))
    exact(
      value("[x y]"),
      App(MakeStruct(2), NonEmptyList.of(variable, Local(y)))
    )
    exact(
      value("(enum 1 [0 1] x)"),
      App(MakeEnum(1, 1, List(0, 1)), NonEmptyList.one(variable))
    )
    exact(
      value("((fn [x] x) 1)"),
      App(
        Lambda(Nil, None, NonEmptyList.one(x), variable),
        NonEmptyList.one(one)
      )
    )
    exact(
      testOf("(and true true true)"),
      And(TrueConst, And(TrueConst, TrueConst))
    )
    exact(testOf("(= x 0)"), Compare.literal(variable, CompareRel.Eq, Lit(0)))
    exact(
      testOf("(int/= x 0)"),
      Compare(BuiltinCompareDomain.IntDomain, variable, CompareRel.Eq, zero)
    )
    exact(
      testOf("(variant-set? x [1] [0 0])"),
      CheckVariantSet.one(variable, 1, List(0, 0))
    )
  }

  test("enum forms infer the selected arity and omit only redundant sizes") {
    val family = List(0, 2, 2)
    def checkExpr(tree: Expr[Unit], printed: String): Unit = {
      assertEquals(codec.render(tree, 100), printed)
      exact(value(printed), tree)
      MatchlessEdnLaws.expr(tree, 12)
    }
    def checkBool(tree: BoolExpr[Unit], printed: String): Unit = {
      assertEquals(predicate.render(tree, 100), printed)
      exact(testOf(printed), tree)
      MatchlessEdnLaws.bool(tree, 12)
    }
    checkExpr(MakeEnum(1, 2, family), "(make-enum 1 [0 2 2])")
    checkExpr(
      GetEnumElement(variable, 2, 1, 2, family),
      "(get-enum x 2 1 [0 2 2])"
    )
    checkBool(CheckVariantSet.one(variable, 1, family), "(variant? x 1 [0 2 2])")
    val same = NonEmptyList.of(1, 2)
    val mixed = NonEmptyList.of(0, 2)
    checkBool(
      CheckVariantSet(variable, same, None, family),
      "(variant-set? x [1 2] [0 2 2])"
    )
    checkBool(
      CheckVariantSet(variable, mixed, None, family),
      "(variant-set? x [0 2] [0 2 2])"
    )

    // Raw constructors and tag-only tests can carry an independent size.
    checkExpr(MakeEnum(1, 0, family), "(make-enum 1 0 [0 2 2])")
    checkExpr(MakeEnum(3, 1, family), "(make-enum 3 1 [0 2 2])")
    checkExpr(
      GetEnumElement(variable, 2, 0, 1, family),
      "(get-enum x 2 0 1 [0 2 2])"
    )
    checkBool(
      CheckVariantSet.withSize(variable, NonEmptyList.one(1), 0, family),
      "(variant? x 1 0 [0 2 2])"
    )
    checkBool(
      CheckVariantSet(variable, same, Some(0), family),
      "(variant-set? x [1 2] 0 [0 2 2])"
    )
    checkBool(
      CheckVariantSet(variable, mixed, Some(2), family),
      "(variant-set? x [0 2] 2 [0 2 2])"
    )
    checkBool(
      CheckVariantSet(variable, mixed, Some(0), family),
      "(variant-set? x [0 2] 0 [0 2 2])"
    )
  }

  test("explicit sizes in older forms normalize only when the family agrees") {
    exact(value("(make-enum 1 2 [0 2])"), value("(make-enum 1 [0 2])"))
    exact(value("(get-enum x 1 0 2 [0 2])"), value("(get-enum x 1 0 [0 2])"))
    exact(testOf("(variant? x 1 2 [0 2])"), testOf("(variant? x 1 [0 2])"))
    exact(
      testOf("(variant-set? x [1] 2 [0 2])"),
      testOf("(variant-set? x [1] [0 2])")
    )
  }

  test("field order, shadowing, sets, and loop results survive grouping") {
    val forms = List(
      "(let [x 1 x x %0 x] %0)",
      "(let-mut [!0 !1] (do (set! !0 x) (set! !1 nil) (while !0 (do (set! !0 false) nil)) !1))",
      "(do (assert (and (set! !0 x) (set! !1 y))) !1)",
      "(case (tag x [0 1 0]) 2 0 1 (get-enum x 1 0 [0 1 0]) nil)",
      "(when x y)",
      "(when-not x y)",
      "((x y) 1)",
      "(app app x)",
      "A.B/op__slash"
    )
    forms.foreach { s =>
      val e = value(s)
      assertEquals(codec.render(e, 500), s)
      MatchlessEdnLaws.expr(e, 24)
    }
    exact(
      value("(do (set! !0 1) (while x nil) !0)"),
      Always(
        SetMut(LocalAnonMut(0), one),
        WhileExpr(isTrueExpr(variable), UnitExpr, LocalAnonMut(0))
      )
    )
  }

  test(
    "same package and name retain distinct library versions throughout both roots"
  ) {
    val first = (library.Name("math"), library.Version(1, 0, 0, None, None))
    val second = (
      first._1,
      library.Version(1, 0, 0, None, Some(library.Version.Build("two")))
    )
    val g = Global(first, pack, x)
    val h = Global(second, pack, x)
    val b = Compare(BuiltinCompareDomain.IntDomain, g, CompareRel.Ne, h)
    val tree = Lambda.withCaptures(
      List(g, h), None, NonEmptyList.one(x), If(b, ClosureSlot(1), ClosureSlot(0))
    )
    assertEquals(tree, Lambda(Nil, None, NonEmptyList.one(x), If(b, h, g)))
    MatchlessEdnLaws.expr(tree, 20)
    MatchlessEdnLaws.bool(b, 80)
    assertEquals(
      boolDoc(b).render(200),
      """(with-origins [["math" "1.0.0"] ["math" "1.0.0+two"]] (int/not= A.B/x (at 1 A.B/x)))"""
    )
    given cats.Eq[Object] = cats.Eq.instance(_ eq _)
    val opaque = new Object
    val other = new Object
    val test =
      Compare(
        BuiltinCompareDomain.IntDomain,
        Global(opaque, pack, x),
        CompareRel.Eq,
        Global(other, pack, x)
      )
    val (body, table) = encodeIndexed(test)
    assert(table.corresponds(Vector(opaque, other))(_ eq _))
    exact(
      read(decodeIndexedBool(parse(Edn.toDoc(body).render(80)), table)),
      test
    )
    val (data, scopes) = encodeIndexed(tree)
    assertEquals(scopes, Vector(first, second, second, first))
    exact(read(decodeIndexedExpr(data, scopes)), tree)
  }

  test("swapping equal but distinct opaque origins fails both tree comparisons") {
    final case class Scope(label: String)
    given cats.Eq[Scope] = cats.Eq.instance(_ eq _)
    val first = Scope("same")
    val second = Scope("same")
    assertEquals(first, second)
    assert(first ne second)
    val a = Global(first, pack, x)
    val b = Global(second, pack, x)
    val tree = App(a, NonEmptyList.one(b))
    val predicate = Compare(BuiltinCompareDomain.IntDomain, a, CompareRel.Eq, b)
    val (body, refs) = encodeIndexed(tree)
    val (test, scopes) = encodeIndexed(predicate)
    exact(read(decodeIndexedExpr(body, refs)), tree)
    exact(read(decodeIndexedBool(test, scopes)), predicate)
    assert(difference(read(decodeIndexedExpr(body, refs.reverse)), tree).nonEmpty)
    assert(difference(read(decodeIndexedBool(test, scopes.reverse)), predicate).nonEmpty)
  }

  property("opaque origin tables are sufficient for both root kinds") {
    given cats.Eq[Object] = cats.Eq.instance(_ eq _)
    val gen = new MatchlessEdnGen(Gen.oneOf(new Object, new Object))
    forAll(gen.expr(4), gen.bool(4)) { (e, b) =>
      val (body, refs) = encodeIndexed(e)
      exact(read(decodeIndexedExpr(parse(Edn.toDoc(body).render(24)), refs)), e)
      val (cond, bs) = encodeIndexed(b)
      exact(read(decodeIndexedBool(parse(Edn.toDoc(cond).render(24)), bs)), b)
    }
  }

  property(
    "library scopes preserve build and prerelease metadata at both roots"
  ) {
    val versions = Gen.oneOf("0.0.0", "1.2.3-alpha.2", "1.2.3+42", "1.2.3+43")
    val scopes =
      versions.map(v => (library.Name("math"), library.Version.unsafe(v)))
    val gen = new MatchlessEdnGen(scopes)
    forAll(gen.expr(5), gen.bool(5), widths) { (e, b, w) =>
      MatchlessEdnLaws.expr(e, w)
      MatchlessEdnLaws.bool(b, w)
    }
  }

  test("a caller-supplied origin codec determines the table representation") {
    given EdnCodec[String] with {
      def encode(s: String): Edn = Edn.EString(s)
      def decode(e: Edn): Either[String, String] = e match {
        case Edn.EString(s) => Right(s)
        case _              => Left("expected a string")
      }
    }
    val first = Global("first", pack, x)
    val second = Global("second", pack, x)
    val test = Compare(BuiltinCompareDomain.IntDomain, first, CompareRel.Eq, second)
    val tree = Let(Right(y), second, If(test, first, second))
    MatchlessEdnLaws.expr(tree, 24)
    MatchlessEdnLaws.bool(test, 24)
    assertEquals(
      exprDoc(tree).render(200),
      """(with-origins ["second" "first"] (let [y A.B/x] (if (int/= (at 1 A.B/x) A.B/x) (at 1 A.B/x) A.B/x)))"""
    )
    assert(parseExpr[String]("(with-origins [nil] A/x)").isLeft)
  }

  test("deep origin keys deduplicate on structure and preserve distinct leaves") {
    given EdnCodec[Expr[Unit]] = codec
    given cats.Eq[Expr[Unit]] = cats.Eq.instance((a, b) =>
      difference[Unit](a, b).isEmpty
    )
    val depth = if (Platform.isScalaJvm) 10000 else 2000
    def nested(leaf: Expr[Unit]): Expr[Unit] =
      (0 until depth).foldLeft(leaf)((tail, _) => App(variable, NonEmptyList.one(tail)))

    // "Aa" and "BB" have the same string hash. Force the table to compare
    // both distinct and equal keys all the way down to their leaves.
    val a = Global(nested(Literal(Lit.Str("Aa"))), pack, x)
    val b = Global(nested(Literal(Lit.Str("BB"))), pack, x)
    val again = Global(nested(Literal(Lit.Str("Aa"))), pack, x)
    val tree = App(a, NonEmptyList.of(b, again))
    val c = exprCodec[Expr[Unit]]
    c.encode(tree) match {
      case Edn.EList(Edn.ESymbol("with-origins") :: Edn.EVector(entries) :: _ :: Nil) =>
        assertEquals(entries.size, 2)
        val hash = cats.Hash[Edn]
        assertEquals(hash.hash(entries.head), hash.hash(entries.last))
        assert(!hash.eqv(entries.head, entries.last))
      case _ => fail("expected an origin table")
    }
    exact(read(c.parse(c.render(tree, 80))), tree)
    val p = boolCodec[Expr[Unit]]
    val check = Compare(BuiltinCompareDomain.IntDomain, a, CompareRel.Eq, again)
    exact(read(p.parse(p.render(check, 80))), check)
  }

  property("changing one global origin changes the encoding") {
    forAll(Arbitrary.arbitrary[Int]) { n =>
      val a = Global(n, pack, x)
      val b = Global(~n, pack, x)
      val first = Compare(BuiltinCompareDomain.IntDomain, a, CompareRel.Eq, a)
      val second = Compare(BuiltinCompareDomain.IntDomain, a, CompareRel.Eq, b)
      assert(difference(first, second).nonEmpty)
      assertNotEquals(boolDoc(first).render(80), boolDoc(second).render(80))
      MatchlessEdnLaws.bool(second, 80)
    }
  }

  test(
    "different constructors, fields and names remain distinguishable"
  ) {
    def distinct[T <: MatchlessTreeDiff.Node[Unit]](c: EdnCodec[T], a: T, b: T): Unit = {
      assert(difference[Unit](a, b).nonEmpty)
      assert(!cats.Eq[Edn].eqv(c.encode(a), c.encode(b)))
      assertNotEquals(c.render(a), c.render(b))
      exact[Unit](read(c.parse(c.render(a))), a)
      exact[Unit](read(c.parse(c.render(b))), b)
    }
    exact(variable, value("""(backtick "x")"""))
    distinct(
      codec,
      Local(Name.fromBindable(Identifier.Synthetic("_x"))),
      Local(Name.fromBindable(Identifier.Backticked("_x")))
    )
    distinct(
      codec,
      value("(case (tag x [0 0]) 0 1 1 2)"),
      value("(case (tag x [0 0]) 0 1 1 2 nil)")
    )
    distinct(
      codec,
      GetEnumElement(variable, 1, 0, 1, List(0, 1)),
      GetEnumElement(variable, 1, 0, 1, List(2, 1))
    )
    distinct(codec, one, Literal(Lit.Int64(1)))
    distinct(codec, ClosureSlot(0), ClosureSlot(1))
    distinct(
      codec,
      Literal(Lit.Float64.fromRawLongBits(0x7ff8000000000001L)),
      Literal(Lit.Float64.fromRawLongBits(0x7ff8000000000002L))
    )
    distinct(
      codec,
      value("(do (set! !0 x) (set! !1 y) nil)"),
      value("(do (assert (and (set! !0 x) (set! !1 y))) nil)")
    )
    distinct(
      predicate,
      testOf("(and (and x y) true)"),
      testOf("(and x y true)")
    )
    distinct(predicate, testOf("(char/< x y)"), testOf("(str/< x y)"))
    distinct(predicate, testOf("(= x 0)"), testOf("(f64/= x 0)"))
  }

  test("legacy source spellings normalize once, bare Matchless keys stay verbatim") {
    exact(value("""(global "A/B" (operator "/"))"""), value("A.B/op__slash"))
    exact(value("""(global "A/B" (backtick "+"))"""), value("A.B/op__plus"))
    exact(value("""(name "op__plus")"""), value("q__op____plus"))
    exact(value("(fn [+] +)"), value("(fn [op__plus] op__plus)"))
    exact(value("""(fn [x] (backtick "x"))"""), value("(fn [x] x)"))
    exact(value("""(fn [_x] (backtick "_x"))"""), value("(fn [_x] q____x)"))
  }

  test("compact and qualified spellings share one tree") {
    exact(testOf("(variant-set? x [1] [0 0])"), testOf("x"))
    exact(testOf("(= x 0)"), testOf("(int/= x 0)"))
    exact(testOf("""(< x "a")"""), testOf("""(str/< x "a")"""))
    exact(testOf("""(< x (char "a"))"""), testOf("""(char/< x (char "a"))"""))
    assertEquals(predicate.render(testOf("(int/= x 0)")), "(= x 0)")
    assertEquals(predicate.render(testOf("(f64/= x 0)")), "(f64/= x 0)")
  }

  test(
    "literal boundaries, escaped text, raw float bits and every comparison relation"
  ) {
    val bits = List(
      0L,
      Long.MinValue,
      1L,
      0x7ff0000000000000L,
      0xfff0000000000000L,
      0x7ff8000000000001L,
      0x7ff8000000000002L,
      0xfff8000000000001L
    )
    val literals = bits.map(Lit.Float64.fromRawLongBits) :::
      List(0, 9, 10, 13, 32, 41, 97, 955, 0x1f600).map(
        Lit.Chr.fromCodePoint
      ) :::
      List(
        Lit.Str("\u0000\n\b\f\"\\😄"),
        Lit.Integer((BigInt(1) << 100).bigInteger)
      )
    literals.foreach { l =>
      MatchlessEdnLaws.expr[Unit](Literal(l), 12)
      CompareRel.values.foreach { rel =>
        MatchlessEdnLaws.bool[Unit](Compare.literal(variable, rel, l), 12)
      }
    }
    List(Long.MinValue, Long.MaxValue).foreach { n =>
      MatchlessEdnLaws
        .expr[Unit](Let(Left(LocalAnon(n)), Literal(Lit.Int64(n)), LocalAnonMut(n)), 12)
    }
  }

  test("malformed syntax and invalid operand kinds are errors") {
    List(
      "",
      "x y",
      "([)]",
      "{x}",
      "(app x)",
      "(x)",
      "(fn [] x)",
      "(let [] true)",
      "(let [x] true)",
      "(let-mut [x] x)",
      "(fn [x] {:captures [] :captures []} x)",
      "(fn [x] {:extra []} x)",
      "(if false x y)",
      "(do (while true nil) x)",
      "(case (tag x [0 0]) 0 nil)",
      "(case (tag x [0 0]) 1 1 1 0)",
      "(case (tag x [0 0]) 0 1 2 0)",
      "(get-struct x 0 1)",
      "(get-enum x 1 0 1)",
      "(get-enum x -1 0 [0 1])",
      "(make-enum 2 [0 1])",
      "(make-enum 0 [])",
      "(make-struct 1)",
      "(enum 1 [0 1])",
      "(get-struct (f x) 0 2)",
      "(i64 9223372036854775808)",
      "(char \"ab\")",
      "(f64-bits \"bad\")",
      "A/B/c",
      "(at 1 A/x)",
      "(with-origins [0] A/x)"
    ).foreach(s => assert(parseExpr[Unit](s).isLeft, s))
    List(
      "false",
      "(and true)",
      "(= x y)",
      "(set! x 1)",
      "(variant? x 1 [0])",
      "(variant-set? x [1 2] [0 2])",
      "(variant-set? x [-1 1] [0 2])",
      "(variant-set? x [] [0 0])",
      "(compare x y)",
      "(i64/< (f x) x)"
    ).foreach(s => assert(parseBool[Unit](s).isLeft, s))
    List(
      "A/x",
      "(with-origins [] A/x)",
      "(with-origins [0] (at 1 A/x))",
      "(with-origins [0] (at 0 x))"
    ).foreach(s => assert(parseExpr[Int](s).isLeft, s))
    val failure = parseExpr[Unit]("(fn [x] (if (= (f x) 1) x 0))")
    assert(
      failure.left.exists(_.contains("fn.body.if.condition.=.left")),
      failure.toString
    )
  }

  test("compaction remaps projections, predicates, loops and both switch paths") {
    val body = """
      (case (tag slot-1 [0 2 0])
        0 nil
        1 (let [item (get-struct (get-enum slot-1 1 0 [0 2 0]) 1 2)]
            (if (let-mut [!0]
                  (let [p slot-0]
                    (and (set! !0 p) (nat/succ? slot-0) (true? !0))))
              (nat/prev slot-0)
              item))
        (let-mut [!1]
          (do (set! !1 slot-0) (while (nat/succ? !1) (do (set! !1 (nat/prev !1)) nil)) !1)))
    """
    val expected = body.replace("slot-0", "Test/n").replace("slot-1", "slot-0")
    exact(
      value(s"(fn [x] {:captures [Test/n obj]} $body)"),
      value(s"(fn [x] {:captures [obj]} $expected)")
    )
  }

  test("an out-of-range slot stays out of range when compacting an open fragment") {
    exact(
      value("(fn [x] {:captures [42]} [slot-0 slot-9])"),
      value("(fn [x] [42 slot-9])")
    )
    // An unbound slot must not count toward the early exit when all
    // live indices have been seen, even if it occurs first.
    val open = value("(fn [x] {:captures [a b]} [slot-9 slot-1])")
    exact(
      SimplifyKnownConditions.simplifyKnownConditions(open, CleanupPhase.Local),
      value("(fn [x] {:captures [b]} [slot-9 slot-0])")
    )
  }

  test("static capture substitution is stack safe through deep expressions and conditions") {
    val n = if (Platform.isScalaJvm) 20000 else 3000
    val deep = (0 until n).foldLeft(TrueConst: BoolExpr[Unit])((test, _) =>
      And(TrueConst, test)
    )
    val input = If(deep, ClosureSlot(0), ClosureSlot(1))
    val fn = Lambda.withCaptures(List(one, variable), None, NonEmptyList.one(x), input)
    exact(fn, Lambda(List(variable), None, NonEmptyList.one(x), If(deep, one, ClosureSlot(0))))
  }

  test("deep spines round trip through the text reader and both decoders") {
    val n = if (Platform.isScalaJvm) 20000 else 3000
    val app = (0 until n).foldLeft(zero: Expr[Unit])((tail, _) =>
      App(variable, NonEmptyList.of(one, tail))
    )
    val lets = (0 until n).foldLeft(zero: Expr[Unit])((tail, i) =>
      Let(Left(LocalAnon(i.toLong)), one, tail)
    )
    val and = (0 until n).foldLeft(TrueConst: BoolExpr[Unit])((tail, _) =>
      And(TrueConst, tail)
    )
    val cond = (0 until n).foldLeft(zero: Expr[Unit])((tail, i) =>
      If(TrueConst, Literal(Lit.Int64(i.toLong)), tail)
    )
    exact(read(codec.parse(codec.render(app))), app)
    exact(read(codec.parse(codec.render(lets))), lets)
    exact(read(codec.parse(codec.render(cond))), cond)
    exact(read(predicate.parse(predicate.render(and))), and)
  }
}
