package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Lit, PackageName}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.DataRepr
import org.scalacheck.{Arbitrary, Gen}

/** Raw constructors, including open and deliberately unoptimized trees that do
  * not usually survive lowering. Generate by root so that uncommon nodes have
  * the same coverage as literals and locals.
  */
final private[bosatsu] class MatchlessEdnGen[A](origin: Gen[A]) {
  import Expr.{FalseExpr, TrueExpr}

  private val id = Gen.frequency(
    4 -> Gen.chooseNum(-3L, 12L),
    1 -> Arbitrary.arbitrary[Long]
  )
  private val name: Gen[Bindable] = Gen.oneOf(
    Identifier.Name("x"),
    Identifier.Name("fn"),
    Identifier.Name("true"),
    Identifier.Name("nil"),
    Identifier.Name("case"),
    Identifier.Name("app"),
    Identifier.Operator("+"),
    Identifier.Operator("/"),
    Identifier.Operator("!="),
    Identifier.Backticked("x"),
    Identifier.Backticked("line\n\"\\λ"),
    Identifier.Synthetic("_x"),
    Identifier.Synthetic("_a/b")
  )
  private val anon = id.map(LocalAnon(_))
  private val cell = id.map(LocalAnonMut(_))
  private val text = Gen.oneOf("", "x", "👋", "a\u0000b", "a\n\"")
  private val outputs = for {
    a <- Gen.option(cell)
    b <- Gen.option(cell)
  } yield (a, b.filterNot(a.contains))
  private val binder: Gen[Either[LocalAnon, Bindable]] =
    Gen.oneOf(name.map(Right(_)), anon.map(Left(_)))

  private val lit: Gen[Lit] = Gen.oneOf(
    id.map(n => Lit.Integer(n)),
    id.map(n => Lit.Integer((BigInt(n) << 90).bigInteger)),
    Gen.oneOf("", "foo", "λ😄", "\"\n\\", "\t\b\r\f", "nil").map(Lit.Str(_)),
    Gen.chooseNum(0, 0x10ffff - 0x800).map { n =>
      Lit.Chr.fromCodePoint(if (n < 0xd800) n else n + 0x800)
    },
    Arbitrary.arbitrary[Long].map(Lit.Float64.fromRawLongBits)
  )
  private val global = for {
    from <- origin
    pack <- Gen.oneOf(
      PackageName.parts("Test"),
      PackageName.parts("A", "B", "C")
    )
    n <- name
  } yield Global(from, pack, n)

  private def pick[T](gs: List[(String, Gen[T])]): Gen[T] =
    Gen.oneOf(gs).flatMap(_._2)

  private def nel[T](g: Gen[T]): Gen[NonEmptyList[T]] =
    for {
      head <- g
      n <- Gen.choose(0, 2)
      tail <- Gen.listOfN(n, g)
    } yield NonEmptyList(head, tail)

  private val captureRoots: List[(String, Gen[Capture])] =
    List(
      "Local" -> name.map(Local(_)),
      "ClosureSlot" -> Gen.chooseNum(0, Int.MaxValue).map(ClosureSlot(_)),
      "LocalAnon" -> anon
    )

  private val atomRoots: List[(String, Gen[Atom[A]])] =
    captureRoots ::: List(
      "Global" -> global,
      "Literal" -> lit.map(Literal(_)),
      "LitInt64" -> id.map(LitInt64(_)),
      "CursorZero" -> Gen.const(CursorZero)
    )

  private def cheapRoots(depth: Int): List[(String, Gen[CheapExpr[A]])] = {
    val atoms = ("LocalAnonMut" -> cell) :: atomRoots
    if (depth <= 0) atoms
    else {
      val arg = Gen.lzy(pick(cheapRoots(depth - 1)))
      atoms ::: List(
        "GetStructElement" -> (for {
          x <- arg
          size <- Gen.choose(2, 5)
          index <- Gen.choose(0, size - 1)
        } yield GetStructElement(x, index, size)),
        "GetEnumElement" -> (for {
          x <- arg
          tag <- Gen.choose(0, 3)
          size <- Gen.choose(1, 5)
          index <- Gen.choose(0, size - 1)
          family <- Gen.listOfN(4, Gen.choose(0, 5))
        } yield GetEnumElement(x, tag, index, size, family.updated(tag, size)))
      )
    }
  }

  private def cursor(depth: Int): Gen[CheapExpr[A]] =
    pick(cheapRoots(depth)).map {
      case Literal(_) | LitInt64(_) => CursorZero
      case ref                     => ref
    }

  private val constructors: List[(String, Gen[Expr[A]])] = List(
    "MakeStruct" -> Gen.oneOf(0, 2, 3).map(MakeStruct(_)),
    "MakeEnum" -> Gen.oneOf(
      TrueExpr,
      FalseExpr,
      MakeEnum(0, 0, List(0, 2)),
      MakeEnum(1, 2, List(0, 2))
    ),
    "ZeroNat" -> Gen.const(ZeroNat),
    "SuccNat" -> Gen.const(SuccNat)
  )

  def exprRoots(depth: Int): List[(String, Gen[Expr[A]])] = {
    val bases: List[(String, Gen[Expr[A]])] = cheapRoots(depth) ::: constructors
    if (depth <= 0) bases
    else {
      val e = expr(depth - 1)
      val b = bool(depth - 1)
      val c = pick(cheapRoots(depth - 1))
      bases ::: List(
        "Lambda" -> (for {
          cs <- Gen.choose(0, 2).flatMap(Gen.listOfN(_, pick(captureRoots)))
          rec <- Gen.option(name)
          params <- nel(name)
          body <- e
        } yield Lambda(cs, rec, params, body)),
        "App" -> (for {
          fn <- Gen.oneOf(
            e,
            Gen.const(MakeStruct(2)),
            Gen.const(MakeEnum(1, 2, List(0, 2)))
          )
          args <- nel(e)
        } yield App(fn, args)),
        "Let" -> (for { n <- binder; v <- e; body <- e } yield Let(n, v, body)),
        "LetMut" -> (for { m <- cell; body <- e } yield LetMut(m, body)),
        "If" -> (for { test <- b; yes <- e; no <- e } yield If(test, yes, no)),
        "Always" -> (for { test <- b; body <- e } yield Always(test, body)),
        "WhileExpr" -> (for { test <- b; eff <- e; m <- cell } yield WhileExpr(
          test,
          eff,
          m
        )),
        "SwitchVariant" -> (for {
          on <- c
          first <- e
          second <- e
          default <- Gen.option(e)
        } yield SwitchVariant(
          on,
          List(0, 0, 2),
          NonEmptyList.of(2 -> first, 0 -> second),
          default
        )),
        "StringSlice" -> (for {
          s <- c
          i <- cursor(depth)
          end <- Gen.option(cursor(depth))
        } yield StringSlice(s, i, end)),
        "PrevNat" -> e.map(PrevNat(_))
      )
    }
  }

  def boolRoots(depth: Int): List[(String, Gen[BoolExpr[A]])] = {
    val c = pick(cheapRoots(depth))
    val rel = Gen.oneOf(CompareRel.values.toList)
    val two = for { l <- c; op <- rel; r <- c } yield (l, op, r)
    val tests: List[(String, Gen[BoolExpr[A]])] = List(
      "StringFind" -> (for {
        mode <- Gen.oneOf(StringFindMode.values.toList)
        s <- c
        i <- cursor(depth)
        limit <- Gen.option(cursor(depth))
        lit <- text
        (a, b) <- outputs
      } yield StringFind(mode, s, i, limit, lit, a, b)),
      "StringNext" -> (for {
        mode <- Gen.oneOf(StringNextMode.values.toList)
        s <- c
        i <- cursor(depth)
        (a, b) <- outputs
      } yield StringNext(mode, s, i, a, b)),
      "TrueConst" -> Gen.const(TrueConst),
      "literal comparison" -> (for { x <- c; op <- rel; l <- lit } yield Compare.literal(
        x,
        op,
        l
      )),
      "Compare" -> (for {
        domain <- Gen.oneOf(BuiltinCompareDomain.values.toList)
        (l, op, r) <- two
      } yield Compare(domain, l, op, r)),
      "EqualsNat" -> (for {
        x <- c
        n <- Gen.oneOf(DataRepr.ZeroNat, DataRepr.SuccNat)
      } yield EqualsNat(x, n)),
      "singleton tag" -> (for {
        x <- c
        fam <- Gen.oneOf(List(0, 0), List(0, 2), List(1, 0, 3))
        v <- Gen.choose(0, fam.length - 1)
        size <- Gen.oneOf(0, fam(v))
      } yield CheckVariantSet.withSize(x, NonEmptyList.one(v), size, fam)),
      "CheckVariantSet" -> (for {
        x <- c
        tags <- Gen.oneOf(NonEmptyList.one(1), NonEmptyList.of(0, 1))
        family <- Gen.oneOf(List(0, 0, 0), List(2, 2, 0), List(0, 2, 1))
        size <- Gen.option(Gen.oneOf(0, family(tags.head)))
      } yield CheckVariantSet(x, tags, size, family))
    )
    if (depth <= 0) tests
    else {
      val e = expr(depth - 1)
      val b = bool(depth - 1)
      tests ::: List(
        "And" -> (for { l <- b; r <- b } yield And(l, r)),
        "SetMut" -> (for { m <- cell; v <- e } yield SetMut(m, v)),
        "LetBool" -> (for { n <- binder; v <- e; body <- b } yield LetBool(
          n,
          v,
          body
        )),
        "LetMutBool" -> (for { m <- cell; body <- b } yield LetMutBool(m, body))
      )
    }
  }

  def expr(depth: Int): Gen[Expr[A]] = Gen.lzy(pick(exprRoots(depth)))
  def bool(depth: Int): Gen[BoolExpr[A]] = Gen.lzy(pick(boolRoots(depth)))
}
