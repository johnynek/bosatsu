package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Lit, PackageName, Value}

class SplitProductsTest extends munit.FunSuite {
  private val a = Identifier.Name("a")
  private val b = Identifier.Name("b")
  private val p = LocalAnon(0)
  private val slot = LocalAnonMut(1)
  private val zero = Literal(Lit(0))
  private val one = Literal(Lit(1))

  private def pair(x: Expr[Unit], y: Expr[Unit]): Expr[Unit] =
    App(MakeStruct(2), NonEmptyList.of(x, y))

  private def first(x: CheapExpr[Unit]) = GetStructElement(x, 0, 2)
  private def second(x: CheapExpr[Unit]) = GetStructElement(x, 1, 2)

  private def checkValue(expr: Expr[Unit], expected: Value): Unit = {
    val split = SplitProducts.plan(expr).expr
    val values = ToValue.traverse(List(expr, split)) { (_, _, _) =>
      fail("unexpected global")
    }
    assertEquals(values.map(_.value), List(expected, expected))
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, App(MakeStruct(_), _) | GetStructElement(_, _, _)) => true
      case (acc, _) => acc
    })
  }

  test("bind each field once, including repeated reads through an alias") {
    val call = App(Local(b), NonEmptyList.one(zero))
    val expr = Let(a, pair(call, one), Let(p, Local(a), pair(first(p), first(p))))
    SplitProducts.plan(expr).expr match {
      case Let(Left(x), rhs, Let(Left(_), y, Let(Left(z), src, Let(Left(_), _, in)))) =>
        assertEquals(rhs, call)
        assertEquals(y, one)
        assertEquals(src, x)
        assertEquals(in, pair(z, z))
      case other => fail(s"unexpected split: $other")
    }
  }

  test("evaluate fields in order and save both old fields before swapping") {
    val swap = SetMut(slot, pair(second(slot), first(slot)))
    val read = If(CompareInt(first(slot), CompareRel.Eq, one), second(slot), one)
    checkValue(
      LetMut(slot, Always(SetMut(slot, pair(zero, one)), Always(swap, read))),
      Value.VInt(0)
    )
    val init = pair(Always(SetMut(slot, one), zero), slot)
    checkValue(LetMut(slot, Let(p, init, second(p))), Value.VInt(1))
  }

  test("a branch evaluates the test once and its selected fields in order") {
    // The guard succeeds only once. The last field reads the write in
    // the first, even though the continuation ignores the first field.
    val guard = And(CompareInt(slot, CompareRel.Eq, zero), SetMut(slot, one))
    val two = Literal(Lit(2))
    val yes = pair(Always(SetMut(slot, two), zero), slot)
    val no = pair(Always(SetMut(slot, zero), one), one)
    val use = If(CompareInt(slot, CompareRel.Eq, two), second(p), zero)
    val choose = Let(p, If(guard, yes, no), use)
    checkValue(LetMut(slot, Always(SetMut(slot, zero), choose)), Value.VInt(2))
  }

  test("a boolean binding reads earlier fields after the whole branch has run") {
    val triple = App(
      MakeStruct(3),
      NonEmptyList.of(zero, one, Always(SetMut(slot, one), zero))
    )
    val family = List(0, 0)
    val rhs = SwitchVariant(
      Local(a),
      family,
      NonEmptyList.of(0 -> triple, 1 -> triple),
      None
    )
    val check = And(
      CompareInt(GetStructElement(p, 0, 3), CompareRel.Eq, zero),
      CompareInt(GetStructElement(p, 1, 3), CompareRel.Eq, slot)
    )
    val read = If(LetBool(Left(p), rhs, check), one, zero)
    val expr = Let(a, MakeEnum(1, 0, family), LetMut(slot, Always(SetMut(slot, zero), read)))
    checkValue(expr, Value.VInt(1))
  }

  test("nested switches share one continuation and keep branch bindings local") {
    val family = List(0, 0, 0)
    val cases = NonEmptyList.of(
      0 -> Let(a, zero, pair(one, Local(a))),
      1 -> If(TrueConst, pair(zero, one), pair(one, zero))
    )
    val other = LetMut(slot, Always(SetMut(slot, one), pair(slot, Literal(Lit(2)))))
    val alias = LocalAnon(2)
    val use = If(CompareInt(first(alias), CompareRel.Eq, Local(a)), second(alias), one)
    def choose(i: Int) = {
      val switch = SwitchVariant(Local(b), family, cases, Some(other))
      Let(a, one, Let(b, MakeEnum(i, 0, family), Let(p, switch, Let(alias, p, use))))
    }
    checkValue(choose(0), Value.VInt(0))
    checkValue(choose(1), Value.VInt(1))
    checkValue(choose(2), Value.VInt(2))
    assertEquals(ExprTraversal.foldNodes(SplitProducts.plan(choose(0)).expr, 0) {
      case (n, CompareInt(_, _, _)) => n + 1
      case (n, _)                   => n
    }, 1)
  }

  test("an opaque exit, different arities or a whole use keep branch results boxed") {
    val init = pair(zero, one)
    val triple = App(MakeStruct(3), NonEmptyList.of(one, one, one))
    val cases = NonEmptyList.of(0 -> init, 1 -> init)
    val mixed = SwitchVariant(Local(a), List(0, 0, 0), cases, Some(Local(b)))
    List(
      Let(p, If(TrueConst, init, Local(a)), first(p)),
      Let(p, If(TrueConst, triple, init), first(p)),
      Let(p, mixed, second(p)),
      Let(p, If(TrueConst, init, init), pair(first(p), p))
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  private val option = List(0, 1)
  private def payload = GetEnumElement(p, 1, 0, 1, option)
  private def select(rhs: Expr[Unit], some: Expr[Unit]): Expr[Unit] =
    Let(p, rhs, If(CheckVariant(p, 1, 1, option), some, zero))

  private def checkEnum(expr: Expr[Unit], expected: Int): Expr[Unit] = {
    val split = SplitProducts.plan(expr).expr
    val values = ToValue.traverse(List(expr, split)) { (_, _, _) => fail("global") }
    assertEquals(values.map(_.value), List.fill(2)(Value.VInt(expected)))
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, App(MakeEnum(_, _, _), _) | GetEnumElement(_, _, _, _, _)) => true
      case (acc, _) => acc
    })
    split
  }

  test("a local match splits Some and a projected pair through aliases") {
    val read = Let(a, payload, Let(b, Local(a), second(Local(b))))
    val slotName = LocalAnon(3)
    val yes = Let(slotName, one, OptionExpr.some(pair(zero, slotName)))
    val no = OptionExpr.None
    val rhs = If(TrueConst, yes, If(TrueConst, no, yes))
    val split = checkEnum(select(rhs, read), 1)
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, MakeStruct(2) | GetStructElement(_, _, _)) => true
      case (acc, _) => acc
    })
    checkEnum(select(If(TrueConst, no, yes), read), 0)
  }

  test("a switch shares the widest payload and evaluates its fields once in order") {
    val family = List(0, 1, 2)
    val narrow = App(MakeEnum(1, 1, family), NonEmptyList.one(one))
    val wide = App(
      MakeEnum(2, 2, family),
      NonEmptyList.of(Always(SetMut(slot, Literal(Lit(2))), zero), slot)
    )
    val cases = NonEmptyList.of(
      0 -> zero,
      1 -> GetEnumElement(p, 1, 0, 1, family),
      2 -> GetEnumElement(p, 2, 1, 2, family)
    )
    val read = SwitchVariant(p, family, cases, None)
    def run(i: Int): Expr[Unit] = {
      val tags = List(0, 0, 0)
      val choose = SwitchVariant(
        Local(a),
        tags,
        NonEmptyList.of(0 -> MakeEnum(0, 0, family), 1 -> narrow),
        Some(wide)
      )
      Let(
        a,
        MakeEnum(i, 0, tags),
        LetMut(slot, Always(SetMut(slot, zero), Let(p, choose, read)))
      )
    }
    val _ = checkEnum(run(0), 0)
    val _ = checkEnum(run(1), 1)
    val split = checkEnum(run(2), 2)
    assertEquals(ExprTraversal.foldNodes(split, 0) {
      case (n, LetMut(_, _)) => n + 1
      case (n, _)            => n
    }, 3)
    // The wide arm is unreachable here, but its projection still rewrites.
    checkEnum(Let(p, narrow, read), 1)
  }

  test("a variant set uses the new tag and leaves the consumer shared") {
    val family = List(1, 0, 0)
    val value = App(MakeEnum(0, 1, family), NonEmptyList.one(one))
    val test = CheckVariantSet(p, NonEmptyList.of(1, 2), 0, family)
    val rhs = If(TrueConst, value, MakeEnum(2, 0, family))
    val expr = Let(p, rhs, If(test, zero, GetEnumElement(p, 0, 0, 1, family)))
    val split = checkEnum(expr, 1)
    assertEquals(ExprTraversal.foldNodes(split, 0) {
      case (n, CheckVariantSet(_, _, 0, List(0, 0, 0))) => n + 1
      case (n, _) => n
    }, 1)
  }

  test("keep the pair boxed if the payload escapes or comes from an existing pair") {
    val fresh = OptionExpr.some(pair(zero, one))
    val escaped = Let(
      b,
      Let(p, fresh, If(CheckVariant(p, 1, 1, option), payload, pair(zero, zero))),
      second(Local(b))
    )
    val repeated = select(fresh, Let(a, payload, second(payload)))
    val mixed = Let(
      b,
      pair(zero, one),
      select(If(TrueConst, OptionExpr.some(Local(b)), fresh), Let(a, payload, second(Local(a))))
    )
    List(escaped, repeated, mixed).foreach { expr =>
      val split = checkEnum(expr, 1)
      assert(ExprTraversal.foldNodes(split, false) {
        case (_, MakeStruct(2)) => true
        case (acc, _) => acc
      })
    }
  }

  test("opaque exits, whole enum uses, shadowing and incompatible families stay boxed") {
    val fresh = OptionExpr.some(one)
    List(
      select(If(TrueConst, fresh, Local(a)), payload),
      select(If(TrueConst, fresh, MakeEnum(0, 0, List(0, 2))), payload),
      select(fresh, pair(payload, p)),
      select(fresh, Let(a, p, Local(a))),
      select(fresh, Lambda(List(p), None, NonEmptyList.one(a), ClosureSlot(0))),
      select(fresh, Let(Left(p), zero, p)),
      select(fresh, GetEnumElement(p, 1, 1, 1, option)),
      select(fresh, GetEnumElement(p, 1, 0, 1, List(1, 1))),
      select(OptionExpr.None, payload)
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test("a search loop returns an existing entry and keeps the final Some(value)") {
    val index = LocalAnonMut(2)
    val done = Literal(Lit(2))
    def exit(value: Expr[Unit]) =
      Always.setAll(List(index -> done, slot -> value), Expr.UnitExpr)

    def lookup(key: Int, expected: Value): Unit = {
      val step = If(
        CompareInt(index, CompareRel.Eq, Literal(Lit(key))),
        Let(a, pair(index, one), exit(OptionExpr.some(Local(a)))),
        If(
          CompareInt(index, CompareRel.Eq, zero),
          Always(SetMut(index, one), Expr.UnitExpr),
          exit(OptionExpr.None)
        )
      )
      val loop = WhileExpr(CompareInt(index, CompareRel.Lt, done), step, slot)
      val search = LetMut.bindAll(List(slot, index), Always(SetMut(index, zero), loop))
      val read = If(
        CheckVariant(p, 1, 1, option),
        OptionExpr.some(second(payload)),
        OptionExpr.None
      )
      val expr = Let(p, search, read)
      val split = SplitProducts.plan(expr).expr
      val values = ToValue.traverse(List(expr, split)) { (_, _, _) => fail("global") }
      assertEquals(values.map(_.value), List.fill(2)(expected))
      assertEquals(ExprTraversal.foldNodes(split, 0) {
        case (n, App(MakeEnum(_, _, _), _)) => n + 1
        case (n, _) => n
      }, 1)
    }
    lookup(0, Value.VOption.some(Value.VInt(1)))
    lookup(1, Value.VOption.some(Value.VInt(1)))
    lookup(2, Value.VOption.none)
  }

  test("zero iterations use the initial payload and later exits can change the tag") {
    val run = LocalAnonMut(2)
    val init = OptionExpr.some(pair(one, zero))
    val step = Always.setAll(List(slot -> OptionExpr.None, run -> Expr.FalseExpr), Expr.UnitExpr)
    def search(start: Expr[Unit]) = {
      val loop = WhileExpr(Expr.isTrueExpr(run), step, slot)
      val rhs = LetMut.bindAll(
        List(run, slot),
        Always.setAll(List(slot -> init, run -> start), loop)
      )
      select(rhs, Let(a, payload, first(Local(a))))
    }
    val split = checkEnum(search(Expr.FalseExpr), 1)
    assert(!ExprTraversal.foldNodes(split, false) {
      case (_, MakeStruct(2)) => true
      case (acc, _)           => acc
    })
    checkEnum(search(Expr.TrueExpr), 0)
  }

  test("a nested assignment in a later field cannot overwrite the first field") {
    val fam = List(0, 2)
    def wide(x: Expr[Unit], y: Expr[Unit]) =
      App(MakeEnum(1, 2, fam), NonEmptyList.of(x, y))
    val secondField = Always(SetMut(slot, wide(zero, zero)), zero)
    val skip = WhileExpr(CompareInt(zero, CompareRel.Eq, one), Expr.UnitExpr, slot)
    val rhs = LetMut(slot, Always(SetMut(slot, wide(one, secondField)), skip))
    val read = If(CheckVariant(p, 1, 2, fam), GetEnumElement(p, 1, 0, 2, fam), zero)
    checkEnum(Let(p, rhs, read), 1)
  }

  test("shared slots, other reads and opaque loop writes stay boxed") {
    val init = SetMut(slot, OptionExpr.some(one))
    val loop = WhileExpr(CompareInt(zero, CompareRel.Eq, one), Expr.UnitExpr, slot)
    def search(step: Expr[Unit]) =
      select(LetMut(slot, Always(init, loop.copy(effectExpr = step))), payload)
    val overwrite = Always(SetMut(slot, OptionExpr.some(zero)), payload)
    List(
      LetMut(slot, Always(init, select(loop, overwrite))),
      search(slot),
      search(Let(a, slot, Local(a))),
      search(Always(SetMut(slot, Local(b)), Expr.UnitExpr)),
      search(Always(SetMut(slot, MakeEnum(0, 0, List(0, 2))), Expr.UnitExpr)),
      search(LetMut(slot, Always(init, Expr.UnitExpr)))
    ).foreach { expr =>
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test("a snapshot through an immutable alias survives a subsequent write") {
    val write = Always(SetMut(slot, pair(one, zero)), first(p))
    val save = Let(p, slot, write)
    checkValue(
      LetMut(slot, Always(SetMut(slot, pair(zero, one)), save)),
      Value.VInt(0)
    )
  }

  test("destructure a loop result when only the last field is read") {
    val run = LocalAnonMut(2)
    val result = LocalAnonMut(3)
    val init = List(slot -> pair(zero, one), run -> Expr.TrueExpr)
    val step = Let(
      a,
      Let(b, first(slot), pair(second(slot), Local(b))),
      Always.setAll(List(result -> Local(a), run -> Expr.FalseExpr), Expr.UnitExpr)
    )
    val loop = LetMut.bindAll(
      List(run, slot, result),
      Always.setAll(init, WhileExpr(Expr.isTrueExpr(run), step, result))
    )
    checkValue(Let(p, loop, second(p)), Value.VInt(0))
    // The returned pair must stay boxed. Its independent inputs can split.
    val boxed = SplitProducts.plan(loop).expr
    assertEquals(ExprTraversal.foldNodes(boxed, 0) {
      case (n, MakeStruct(2)) => n + 1
      case (n, _)             => n
    }, 1)
  }

  test("the second field of a loop result uses the Let inside the loop body") {
    val run = LocalAnonMut(2)
    val step = Let(
      a,
      one,
      Always.setAll(
        List(slot -> pair(zero, Local(a)), run -> Expr.FalseExpr),
        Expr.UnitExpr
      )
    )
    val loop = WhileExpr(Expr.isTrueExpr(run), step, slot)
    val read = Always(SetMut(run, Expr.TrueExpr), Let(p, loop, second(p)))
    // Evaluating Local(a) after the loop would pick up the outer zero.
    checkValue(Let(a, zero, LetMut.bindAll(List(run, slot), read)), Value.VInt(1))
  }

  test("bind a loop directly and snapshot a field computed from a body-local slot") {
    val tmp = LocalAnonMut(2)
    val step = LetMut(
      tmp,
      Always.setAll(List(tmp -> first(slot), slot -> pair(one, tmp)), Expr.UnitExpr)
    )
    val loop = WhileExpr(CompareInt(first(slot), CompareRel.Eq, zero), step, slot)
    // Overwrite the result after the loop, before reading the saved field.
    val read = Let(p, loop, Always(SetMut(slot, pair(zero, one)), second(p)))
    def run(initial: Expr[Unit]) = LetMut(slot, Always(SetMut(slot, initial), read))

    checkValue(run(pair(zero, one)), Value.VInt(0))
    checkValue(run(pair(one, Literal(Lit(2)))), Value.VInt(2)) // zero iterations
  }

  test("a producer's inner let must not capture a name in the continuation") {
    val init = Let(a, one, pair(Local(a), zero))
    val expr = Let(a, zero, Let(p, init, pair(first(p), Local(a))))
    assertEquals(SplitProducts.plan(expr).expr, expr)
    val use = If(CompareInt(Local(a), CompareRel.Eq, one), one, zero)
    checkValue(Let(p, init, Let(a, first(p), use)), Value.VInt(1))
  }

  test("split boolean bindings and preserve nested boxed fields") {
    val test = LetMutBool(slot, LetBool(Left(p), pair(one, zero),
      And(SetMut(slot, p), CompareLit(second(slot), CompareRel.Eq, Lit(0)))))
    checkValue(If(test, one, zero), Value.VInt(1))
    val nested = Let(p, pair(pair(one, zero), zero), first(first(p)))
    val split = SplitProducts.plan(nested).expr
    assertEquals(ToValue.traverse(List(split))((_, _, _) => fail("global")).head.value, Value.VInt(1))
    assertEquals(ExprTraversal.foldNodes(split, 0) {
      case (n, MakeStruct(2)) => n + 1
      case (n, _)             => n
    }, 1)
  }

  test("whole uses, ambiguous writes, bad projections and shadowing keep the group boxed") {
    val init = pair(zero, one)
    val triple = App(MakeStruct(3), NonEmptyList.of(one, one, one))
    val use = first(p)
    def write(v: Expr[Unit]) =
      LetMut(slot, Always(SetMut(slot, p), Always(SetMut(slot, v), first(slot))))
    List[Expr[Unit]](
      pair(use, p),
      App(Local(b), NonEmptyList.of(use, p)),
      Lambda(List(p), None, NonEmptyList.one(a), ClosureSlot(0)),
      Let(p, init, use),
      Let(a, p, pair(use, Local(a))),
      GetStructElement(p, 2, 2),
      GetStructElement(p, 0, 3),
      write(triple),
      write(Local(a)),
      LetMut(slot, Always(SetMut(slot, p), WhileExpr(TrueConst, first(slot), slot)))
    ).foreach { body =>
      val expr = Let(p, init, body)
      assertEquals(SplitProducts.plan(expr).expr, expr)
    }
  }

  test("only saturated calls to known fresh producers with projected results qualify") {
    val fn = Global((), PackageName.PredefName, a)
    val producer = Lambda(Nil, None, NonEmptyList.one(b), pair(Local(b), zero))
    val summary = SplitProducts.plan(producer).result
    def selected(call: Expr[Unit], in: Expr[Unit]) =
      SplitProducts.plan(Let(p, call, in)).directCalls { (_, pack, name) =>
        if (pack == fn.pack && name == a) summary.map(r => (name, r))
        else None
      }
    val direct = App(fn, NonEmptyList.one(one))
    assertEquals(selected(direct, second(p)).get(Left(p)), Some(a))
    assert(selected(direct, pair(first(p), p)).isEmpty)
    assert(selected(App(fn, NonEmptyList.of(one, one)), first(p)).isEmpty)
    assert(selected(App(fn.copy(name = b), NonEmptyList.one(one)), first(p)).isEmpty)
    assert(selected(App(Local(a), NonEmptyList.one(one)), first(p)).isEmpty)
    assert(SplitProducts.result(producer.copy(recursiveName = Some(a))).isEmpty)
    assert(SplitProducts.result(producer.copy(captures = List(one))).isEmpty)
    assert(SplitProducts.result(producer.copy(body = If(TrueConst, producer.body, Local(b)))).isEmpty)
  }

  test("a deep expression can be rewritten without using the call stack") {
    val body = (1 to 20000).foldLeft[Expr[Unit]](first(p)) { (acc, _) =>
      App(Local(a), NonEmptyList.of(one, acc))
    }
    val split = SplitProducts.plan(Let(p, pair(zero, one), body)).expr
    assertEquals(ExprTraversal.foldNodes(split, 0) {
      case (n, Let(_, _, _)) => n + 1
      case (n, _)            => n
    }, 2)
  }

  test("deeply nested product exits are stack safe") {
    val init = pair(one, zero)
    val rhs = (1 to 20000).foldLeft(init)((rest, _) => If(TrueConst, init, rest))
    val split = SplitProducts.plan(Let(p, rhs, first(p))).expr
    assertEquals(ExprTraversal.foldNodes(split, 0) {
      case (n, SetMut(_, _)) => n + 1
      case (n, _)            => n
    }, 20001)
  }
}
