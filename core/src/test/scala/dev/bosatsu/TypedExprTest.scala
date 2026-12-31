package dev.bosatsu

import cats.{Applicative, Eq, Eval, Id, Monad, Order}
import cats.data.{Chain, NonEmptyList, State, Writer}
import cats.implicits._
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll
import scala.collection.immutable.SortedSet

import Arbitrary.arbitrary
import Identifier.{Bindable, Constructor}
import TestUtils.{checkEnvExpr, checkLast}
import rankn.{NTypeGen, RefSpace, SubtypeProof, Type, TypeEnv}

class TypedExprTest extends munit.ScalaCheckSuite {
  given Region = Region.empty

  test(
    "foldAppChildren visits both deep arguments in function then argument order"
  ) {
    val int = Type.IntType
    val fn = TypedExpr.Local(
      Identifier.Name("f"),
      Type.Fun(NonEmptyList.of(int, int), int),
      "f"
    )
    val x = TypedExpr.Literal(Lit.fromInt(0), int, "x")
    def app(l: TypedExpr[String], r: TypedExpr[String]) =
      TypedExpr.App(fn, NonEmptyList.of(l, r), int, "app")

    val depth = 5000
    val left =
      (0 until depth).foldLeft(x: TypedExpr[String])((l, _) => app(l, x))
    val right =
      (0 until depth).foldLeft(x: TypedExpr[String])((r, _) => app(x, r))
    val tags = TypedExpr.foldAppChildren(app(left, right), List.empty[String]) {
      (acc, child) => child.tag :: acc
    }
    assertEquals(
      tags.reverse.mkString,
      ("f" * (depth + 1)) + ("x" * (depth + 1)) + ("fx" * depth) + "x"
    )
  }

  test("typed expression equality walks a common application spine once") {
    val size = 10000
    val int = Type.IntType
    val fn = TypedExpr.Local(
      Identifier.Name("f"),
      Type.Fun(NonEmptyList.of(int, int), int),
      ()
    )
    val zero = TypedExpr.Literal(Lit.fromInt(0), int, ())

    def spine(length: Int): TypedExpr[Unit] =
      (0 until length).foldLeft(zero: TypedExpr[Unit]) { (tail, _) =>
        TypedExpr.App(fn, NonEmptyList.of(zero, tail), int, ())
      }

    val equal = Eq[TypedExpr[Unit]]
    val long = spine(size)
    assert(equal.eqv(long, spine(size)))
    assert(!equal.eqv(long, spine(size - 1)))
  }

  override def scalaCheckTestParameters =
    // PropertyCheckConfiguration(minSuccessful = 5000)
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 500 else 50
    )

  private val predefInterface: Package.Interface =
    Package.interfaceOf(PackageMap.predefCompiled)

  private val predefResolvedImport
      : Import[Package.Interface, NonEmptyList[Referant[Kind.Arg]]] = {
    val items =
      predefInterface.exports
        .groupBy(_.name)
        .iterator
        .map { case (name, exports) =>
          ImportedName.OriginalName(
            name,
            NonEmptyList.fromListUnsafe(exports.map(_.tag))
          )
        }
        .toList

    Import(predefInterface, NonEmptyList.fromListUnsafe(items))
  }

  /** Assert two bits of code normalize to the same thing
    */
  def normSame(s1: String, s2: String) =
    checkLast(s1) { t1 =>
      checkLast(s2) { t2 =>
        assertEquals(t1.void, t2.void)
      }
    }

  private def parseBindPattern(s: String): Pattern.Parsed =
    Parser.unsafeParse(Pattern.bindParser, s)

  private def normalizeSource(source: String): String = {
    val lines = source.linesIterator.toList
    val nonEmpty = lines.filter(_.trim.nonEmpty)
    val sharedIndent =
      nonEmpty
        .map(_.takeWhile(_.isWhitespace).length)
        .minOption
        .getOrElse(0)

    lines
      .map { line =>
        if (line.length >= sharedIndent) line.drop(sharedIndent)
        else line.trim
      }
      .mkString("\n")
      .trim
  }

  private def stripLambdaWrappers(
      te: TypedExpr[Declaration]
  ): TypedExpr[Declaration] =
    te match {
      case TypedExpr.Generic(_, in)         => stripLambdaWrappers(in)
      case TypedExpr.Annotation(term, _, _) => stripLambdaWrappers(term)
      case other                            => other
    }

  private def assertLambdaArgsFromLast(
      statement: String,
      args: List[String]
  ): Unit =
    checkEnvExpr(normalizeSource(statement)) { (_, lets) =>
      val te =
        lets.lastOption match {
          case Some((_, _, expr)) => expr
          case None               => fail("expected at least one typed let")
        }
      stripLambdaWrappers(te) match {
        case lam @ TypedExpr.AnnotatedLambda(_, _, _) =>
          assertEquals(
            TypedExpr.sourceLambdaArgs(lam),
            args.map(parseBindPattern)
          )
        case other =>
          fail(s"expected annotated lambda, found: ${other.reprString}")
      }
    }

  test("freeVarsSet is a subset of allVars") {
    def law[A](te: TypedExpr[A]) = {
      val frees = TypedExpr.freeVarsSet(te :: Nil).toSet
      val av = TypedExpr.allVarsSet(te :: Nil).toSet
      val missing = frees -- av
      assert(
        missing.isEmpty,
        s"expression:\n\n${te.repr}\n\nallVars: $av\n\nfrees: $frees"
      )
    }

    val allVarsProp = forAll(genTypedExpr)(law)

    checkLast("""
enum AB: A, B(x)
x = match B(100):
  case A: 10
  case B(b): b
""")(law)
    allVarsProp
  }

  test("allVars includes binders from lambdas, lets, and matches") {
    val tag = ()
    val x = Identifier.Name("x")
    val y = Identifier.Name("y")
    val z = Identifier.Name("z")
    val intT = Type.IntType

    val pat: Pattern[(PackageName, Constructor), Type] = Pattern.Var(y)
    val matchExpr =
      TypedExpr.Match(
        TypedExpr.Local(x, intT, tag),
        NonEmptyList(
          TypedExpr.Branch(pat, None, TypedExpr.Local(y, intT, tag)),
          Nil
        ),
        tag
      )
    val letExpr =
      TypedExpr.Let(
        z,
        TypedExpr.Literal(Lit.fromInt(1), intT, tag),
        matchExpr,
        RecursionKind.NonRecursive,
        tag
      )
    val te =
      TypedExpr.AnnotatedLambda(
        NonEmptyList((x, intT), Nil),
        letExpr,
        tag
      )

    val av = TypedExpr.allVarsSet(te :: Nil)
    assert(av.contains(x))
    assert(av.contains(y))
    assert(av.contains(z))

  }

  test(
    "evaluatesNothing holds for names, literals and lambdas, through annotations, generics and lets"
  ) {
    val tag = ()
    val x = Identifier.Name("x")
    val intT = Type.IntType
    val one: TypedExpr[Unit] = TypedExpr.Literal(Lit.fromInt(1), intT, tag)
    val local: TypedExpr[Unit] = TypedExpr.Local(x, intT, tag)
    val global: TypedExpr[Unit] =
      TypedExpr.Global(
        PackageName.PredefName,
        Identifier.Name("add"),
        intT,
        tag
      )
    val fn: TypedExpr[Unit] =
      TypedExpr.Local(
        Identifier.Name("f"),
        Type.Fun(NonEmptyList.one(intT), intT),
        tag
      )
    val call: TypedExpr[Unit] =
      TypedExpr.App(fn, NonEmptyList.one(one), intT, tag)
    // the body of a lambda is a call, which runs only when the lambda does
    val lambda: TypedExpr[Unit] =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((x, intT)), call, tag)
    val let: TypedExpr[Unit] =
      TypedExpr.Let(x, one, local, RecursionKind.NonRecursive, tag)
    val pat: Pattern[(PackageName, Constructor), Type] = Pattern.Var(x)
    val matched: TypedExpr[Unit] =
      TypedExpr.Match(
        one,
        NonEmptyList.one(TypedExpr.Branch(pat, None, local)),
        tag
      )
    val loop: TypedExpr[Unit] =
      TypedExpr.Loop(NonEmptyList.one((x, one)), local, tag)
    val recur: TypedExpr[Unit] =
      TypedExpr.Recur(NonEmptyList.one(one), intT, tag)

    def annotated(e: TypedExpr[Unit]): TypedExpr[Unit] =
      TypedExpr.Annotation(e, e.getType, TypedExpr.SubtypeEvidence.Unrecorded)
    def generic(e: TypedExpr[Unit]): TypedExpr[Unit] =
      TypedExpr.Generic(
        TypedExpr.Quantification.ForAll(
          NonEmptyList.one((Type.Var.Bound("a"), Kind.Type))
        ),
        e
      )

    // a let of a value in front of a value runs nothing, and one with a
    // call in its definition or in its body does
    val callFirst: TypedExpr[Unit] =
      TypedExpr.Let(x, call, local, RecursionKind.NonRecursive, tag)
    val callLast: TypedExpr[Unit] =
      TypedExpr.Let(x, one, call, RecursionKind.NonRecursive, tag)
    val nested: TypedExpr[Unit] =
      TypedExpr.Let(x, let, let, RecursionKind.NonRecursive, tag)
    val nestedCall: TypedExpr[Unit] =
      TypedExpr.Let(x, callLast, local, RecursionKind.NonRecursive, tag)
    // a chain of lets long enough to overflow a recursive walk
    val chain: TypedExpr[Unit] =
      (0 until 100000).foldLeft(local) { (in, _) =>
        TypedExpr.Let(x, one, in, RecursionKind.NonRecursive, tag)
      }
    val deep: TypedExpr[Unit] =
      (0 until 100000).foldLeft(local) { (rhs, _) =>
        TypedExpr.Let(x, rhs, local, RecursionKind.NonRecursive, tag)
      }
    assert(chain.evaluatesNothing)
    assert(deep.evaluatesNothing)

    val values = List(one, local, global, lambda, let, nested)
    val runs = List(call, callFirst, callLast, nestedCall, matched, loop, recur)
    values.foreach { v =>
      assert(v.evaluatesNothing, v.reprString)
      assert(annotated(v).evaluatesNothing, v.reprString)
      assert(generic(annotated(v)).evaluatesNothing, v.reprString)
    }
    runs.foreach { r =>
      assert(!r.evaluatesNothing, r.reprString)
      assert(!annotated(r).evaluatesNothing, r.reprString)
      assert(!generic(annotated(r)).evaluatesNothing, r.reprString)
    }
  }

  test("TypedExpr.flattenLets peels and rebuilds leading non-recursive lets") {
    val tag = ()
    val intT = Type.IntType
    val a = Identifier.Name("a")
    val b = Identifier.Name("b")
    val c = Identifier.Name("c")

    val recursiveTail =
      TypedExpr.Let(
        c,
        TypedExpr.Local(c, intT, tag),
        TypedExpr.Local(c, intT, tag),
        RecursionKind.Recursive,
        tag
      )

    val expr =
      TypedExpr.Let(
        a,
        TypedExpr.Literal(Lit.fromInt(1), intT, tag),
        TypedExpr.Let(
          b,
          TypedExpr.Literal(Lit.fromInt(2), intT, tag),
          recursiveTail,
          RecursionKind.NonRecursive,
          tag
        ),
        RecursionKind.NonRecursive,
        tag
      )

    val (lets, tail) = TypedExpr.flattenLets(expr)
    assertEquals(lets.map(_._1), List(a, b))
    assertEquals(tail, recursiveTail)
    assertEquals(TypedExpr.letAllNonRecWithTags(lets, tail), expr)
  }

  Platform.onJvm(
    test("TypedExpr.flattenLets handles deep non-recursive let chains") {
      val depth = sys.props.get("repro.letDepth").fold(10000)(_.toInt)
      val tag = ()
      val intT = Type.IntType
      val baseName = Identifier.Name("z")
      val base = TypedExpr.Local(baseName, intT, tag)

      val chain =
        (0 until depth).foldRight(base: TypedExpr[Unit]) { (idx, acc) =>
          val n = Identifier.Name(s"n$idx")
          TypedExpr.Let(
            n,
            TypedExpr.Literal(Lit.fromInt(idx), intT, tag),
            acc,
            RecursionKind.NonRecursive,
            tag
          )
        }

      val (lets, tail) = TypedExpr.flattenLets(chain)
      assertEquals(lets.length, depth)
      assertEquals(tail, base)
      assertEquals(TypedExpr.letAllNonRecWithTags(lets, tail), chain)
    }
  )

  test("freeVars on top level TypedExpr is Nil") {
    // all of the names are local to a TypedExpr, nothing can be free
    // id and x are fully resolved to top level
    checkLast("""#
x = 1
def id(x): x
y = id(x)
""")(te => assertEquals(TypedExpr.freeVars(te :: Nil), Nil))

    checkLast("""#
x = 1
""")(te => assertEquals(TypedExpr.freeVars(te :: Nil), Nil))

    checkLast("""#
struct Tup2(a, b)

x = Tup2(1, 2)
""")(te => assertEquals(TypedExpr.freeVars(te :: Nil), Nil))

    checkLast("""#
struct Tup2(a, b)

x = 23
x = Tup2(1, 2)
y = match x:
  case Tup2(a, _): a
""")(te => assertEquals(TypedExpr.freeVars(te :: Nil), Nil))
  }

  test(
    "TypedExpr.sourceLambdaArgs returns source lambda args for var, annotation and wildcard patterns"
  ) {
    assertLambdaArgsFromLast(
      """
      main = (x, y) -> (
        _ = y
        x
      )
      """,
      List("x", "y")
    )

    assertLambdaArgsFromLast(
      """
      enum X: X0
      enum Y: Y0
      main = (x: X, y: Y) -> (
        _ = y
        x
      )
      """,
      List("x: X", "y: Y")
    )

    assertLambdaArgsFromLast(
      """
      main = (_, y) -> y
      """,
      List("_", "y")
    )
  }

  test("TypedExpr.sourceLambdaArgs returns source def args") {
    assertLambdaArgsFromLast(
      """
      def pair_left(x, y):
        _ = y
        x
      """,
      List("x", "y")
    )

    assertLambdaArgsFromLast(
      """
      enum X: X0
      def pick(x: X, y: X):
        match y:
          case X0: x
      """,
      List("x", "y")
    )
  }

  test("we can inline struct/destruct") {
    checkLast("""#
struct Tup2(a, b)

x = 23
x = Tup2(1, 2)
y = match x:
  case Tup2(a, _): a
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    normSame(
      """#
struct Tup2(a, b)

x = 23
x = Tup2(1, 2)
y = match x:
  case Tup2(a, _): a
""",
      """#
y = 1
"""
    )

    checkLast("""#
struct Tup2(a, b)

inner = (
  z = 1
  fn = Tup2
  x = fn(z, 2)
  match x:
    case Tup2(a, _): a
)
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
struct Tup2(a, b)

inner = (
  x = Tup2(1, 2)
  match x:
    case Tup2(a, _): a
)

y = inner
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
struct Tup2(a, b)

x = 23
cons = Tup2
x = cons(1, 2)
y = match x:
  case Tup2(a, _): a
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
struct Tup2(a, b)

x = 23
cons = Tup2
x = cons(1, 2)
y = match x:
  case Tup2(_, _) as t:
    Tup2(a, _) = t
    a
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
struct Tup2(a, b)

x = 23
x = Tup2(Tup2(1, 3), 2)
y = match x:
  case Tup2(Tup2(a, _), _): a
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
struct Tup2(a, b)

x = 23
x = Tup2(0, Tup2(1, 2))
y = match x:
  case Tup2(_, Tup2(a, _)): a
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
enum E: Left(l), Right(r)

x = 23
x = Left(1)
y = match x:
  case Left(l): l
  case Right(r): r
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
enum E: Left(l), Right(r)

inner = (
  x = Left(1)
  z = 1
  match x:
    case Left(_): z
    case Right(r):
      match z:
        case 1: 1
        case _: r
)
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(1))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }

    checkLast("""#
x = 23
y = match x:
  case 42: 0
  case 23 as y: y
  case _: -1
""") {
      case TypedExpr.Literal(lit, _, _) => assertEquals(lit, Lit.fromInt(23))
      case notLit => fail(s"expected Literal got: ${notLit.repr}")
    }
  }

  test("we can lift a match above a lambda") {
    normSame(
      """#
struct Tup2(a, b)

y = Tup2(1, 2)

def inner_match(x):
  match y:
    case Tup2(a, _): Tup2(a, x)
""",
      """#
struct Tup2(a, b)
inner_match = x -> Tup2(1, x)
"""
    )

    normSame(
      """#
struct Tup2(a, b)
enum Eith: L(left), R(right)

def run(y):
  def inner_match(x):
    match y:
      case L(a): Tup2(a, x)
      case R(b): Tup2(x, b)

  inner_match
""",
      """#
struct Tup2(a, b)
enum Eith: L(left), R(right)

def run(y):
  match y:
    case L(a): x -> Tup2(a, x)
    case R(b): x -> Tup2(x, b)
"""
    )
  }

  test("we can push lets into match") {
    normSame(
      """#
struct Tup2(a, b)
enum Eith: L(left), R(right)

def run(y, x):
  z = y
  match x:
    case L(_): z
    case R(r): r
""",
      """#
struct Tup2(a, b)
enum Eith: L(left), R(right)

def run(y, x):
  match x:
    case L(_): y
    case R(r): r
"""
    )
  }

  test("we can evaluate constant matches") {
    normSame(
      """#
x = match 1:
  case (1 | 2) as x: x
  case _: -1
""",
      """#
x = 1
"""
    )

    normSame(
      """#
x = match 1:
  case _: -1
""",
      """#
x = -1
"""
    )

    normSame(
      """#
y = 21

def foo(_):
  match y:
    case 42: 0
    case x: x
""",
      """#
foo = _ -> 21
"""
    )

    /*
     * This does not yet work
    normSame("""#
struct Tup2(a, b)

def foo(_):
  y = 1
  z = Tup2(y, y)
  y = 0
  match z:
    case Tup2(0, 0): y
    case Tup2(1, 1): 1
    case _: 2
""", """#
foo = _ -> 1
""")
     */
  }

  val intTpe = Type.IntType
  val boolTpe = Type.BoolType

  def lit(l: Lit): TypedExpr[Unit] =
    TypedExpr.Literal(l, Type.getTypeOf(l), ())

  def int(i: Int): TypedExpr[Unit] =
    lit(Lit.fromInt(i))

  def bool(b: Boolean): TypedExpr[Unit] =
    TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Constructor(if (b) "True" else "False"),
      boolTpe,
      ()
    )

  def varTE(n: String, tpe: Type): TypedExpr[Unit] =
    TypedExpr.Local(Identifier.Name(n), tpe, ())

  val PredefAdd: TypedExpr[Unit] =
    TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("add"),
      Type.Fun(NonEmptyList.of(Type.IntType, Type.IntType), Type.IntType),
      ()
    )

  val PredefMul: TypedExpr[Unit] =
    TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("mul"),
      Type.Fun(NonEmptyList.of(Type.IntType, Type.IntType), Type.IntType),
      ()
    )

  val PredefSub: TypedExpr[Unit] =
    TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("sub"),
      Type.Fun(NonEmptyList.of(Type.IntType, Type.IntType), Type.IntType),
      ()
    )

  val PredefEqInt: TypedExpr[Unit] =
    TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      Type.Fun(NonEmptyList.of(Type.IntType, Type.IntType), boolTpe),
      ()
    )

  def let(
      n: String,
      ex1: TypedExpr[Unit],
      ex2: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    TypedExpr.Let(Identifier.Name(n), ex1, ex2, RecursionKind.NonRecursive, ())

  def letrec(
      n: String,
      ex1: TypedExpr[Unit],
      ex2: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    TypedExpr.Let(Identifier.Name(n), ex1, ex2, RecursionKind.Recursive, ())

  def app(
      fn: TypedExpr[Unit],
      arg: TypedExpr[Unit],
      tpe: Type
  ): TypedExpr[Unit] =
    TypedExpr.App(fn, NonEmptyList.one(arg), tpe, ())

  def lam(n: String, nt: Type, res: TypedExpr[Unit]): TypedExpr[Unit] =
    TypedExpr.AnnotatedLambda(
      NonEmptyList.one((Identifier.Name(n), nt)),
      res,
      ()
    )

  def branch(
      p: Pattern[(PackageName, Constructor), Type],
      e: TypedExpr[Unit]
  ): TypedExpr.Branch[Unit] =
    TypedExpr.Branch(p, None, e)(using Region.empty)

  def eqIntExpr(
      left: TypedExpr[Unit],
      right: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    TypedExpr.App(PredefEqInt, NonEmptyList.of(left, right), boolTpe, ())

  def addExpr(
      left: TypedExpr[Unit],
      right: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    TypedExpr.App(PredefAdd, NonEmptyList.of(left, right), intTpe, ())

  def matchGuardBranch(
      pattern: Pattern[(PackageName, Constructor), Type],
      argExpr: TypedExpr[Unit],
      guardPattern: Pattern[(PackageName, Constructor), Type],
      guardOpt: Option[TypedExpr[Unit]],
      expr: TypedExpr[Unit]
  ): TypedExpr.Branch[Unit] =
    TypedExpr.Branch.fromGuardNode(
      pattern,
      Some(
        TypedExpr.MatchGuard(argExpr, guardPattern, guardOpt)(using
          Region.empty
        )
      ),
      expr
    )(using Region.empty)

  def hasLoop(te: TypedExpr[Unit]): Boolean =
    te match {
      case TypedExpr.Loop(_, _, _) =>
        true
      case TypedExpr.Generic(_, in) =>
        hasLoop(in)
      case TypedExpr.Annotation(in, _, _) =>
        hasLoop(in)
      case TypedExpr.AnnotatedLambda(_, in, _) =>
        hasLoop(in)
      case TypedExpr.App(fn, args, _, _) =>
        hasLoop(fn) || args.exists(hasLoop)
      case TypedExpr.Let(_, expr, in, _, _) =>
        hasLoop(expr) || hasLoop(in)
      case TypedExpr.Recur(args, _, _) =>
        args.exists(hasLoop)
      case TypedExpr.Match(arg, branches, _) =>
        hasLoop(arg) || branches.exists { case TypedExpr.Branch(_, guard, b) =>
          guard.exists(hasLoop) || hasLoop(b)
        }
      case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
          TypedExpr.Literal(_, _, _) =>
        false
    }

  def hasRecursiveLet(te: TypedExpr[Unit]): Boolean =
    te match {
      case TypedExpr.Let(_, expr, in, rec, _) =>
        rec.isRecursive || hasRecursiveLet(expr) || hasRecursiveLet(in)
      case TypedExpr.Generic(_, in) =>
        hasRecursiveLet(in)
      case TypedExpr.Annotation(in, _, _) =>
        hasRecursiveLet(in)
      case TypedExpr.AnnotatedLambda(_, in, _) =>
        hasRecursiveLet(in)
      case TypedExpr.App(fn, args, _, _) =>
        hasRecursiveLet(fn) || args.exists(hasRecursiveLet)
      case TypedExpr.Loop(args, body, _) =>
        args.exists { case (_, init) =>
          hasRecursiveLet(init)
        } || hasRecursiveLet(body)
      case TypedExpr.Recur(args, _, _) =>
        args.exists(hasRecursiveLet)
      case TypedExpr.Match(arg, branches, _) =>
        hasRecursiveLet(arg) || branches.exists {
          case TypedExpr.Branch(_, guard, b) =>
            guard.exists(hasRecursiveLet) || hasRecursiveLet(b)
        }
      case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
          TypedExpr.Literal(_, _, _) =>
        false
    }

  def hasMatchGuard[A](te: TypedExpr[A]): Boolean =
    te match {
      case TypedExpr.Generic(_, in) =>
        hasMatchGuard(in)
      case TypedExpr.Annotation(in, _, _) =>
        hasMatchGuard(in)
      case TypedExpr.AnnotatedLambda(_, in, _) =>
        hasMatchGuard(in)
      case TypedExpr.App(fn, args, _, _) =>
        hasMatchGuard(fn) || args.exists(hasMatchGuard)
      case TypedExpr.Let(_, expr, in, _, _) =>
        hasMatchGuard(expr) || hasMatchGuard(in)
      case TypedExpr.Loop(args, body, _) =>
        args.exists { case (_, initExpr) =>
          hasMatchGuard(initExpr)
        } || hasMatchGuard(body)
      case TypedExpr.Recur(args, _, _) =>
        args.exists(hasMatchGuard)
      case TypedExpr.Match(arg, branches, _) =>
        hasMatchGuard(arg) || branches.exists { branch =>
          branch.guardNode match {
            case Some(_: TypedExpr.MatchGuard[?]) =>
              true
            case Some(TypedExpr.BoolGuard(guardExpr)) =>
              hasMatchGuard(guardExpr) || hasMatchGuard(branch.expr)
            case None =>
              hasMatchGuard(branch.expr)
          }
        }
      case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
          TypedExpr.Literal(_, _, _) =>
        false
    }

  def branchGuardKinds[A](te: TypedExpr[A]): List[TypedExpr.BranchGuardKind] =
    te match {
      case TypedExpr.Generic(_, in) =>
        branchGuardKinds(in)
      case TypedExpr.Annotation(in, _, _) =>
        branchGuardKinds(in)
      case TypedExpr.AnnotatedLambda(_, in, _) =>
        branchGuardKinds(in)
      case TypedExpr.App(fn, args, _, _) =>
        branchGuardKinds(fn) ::: args.toList.flatMap(branchGuardKinds)
      case TypedExpr.Let(_, expr, in, _, _) =>
        branchGuardKinds(expr) ::: branchGuardKinds(in)
      case TypedExpr.Loop(args, body, _) =>
        args.toList.flatMap { case (_, initExpr) =>
          branchGuardKinds(initExpr)
        } ::: branchGuardKinds(body)
      case TypedExpr.Recur(args, _, _) =>
        args.toList.flatMap(branchGuardKinds)
      case TypedExpr.Match(arg, branches, _) =>
        branchGuardKinds(arg) ::: branches.toList.flatMap { branch =>
          branch.guardNode.toList.map(TypedExpr.BranchGuard.kind) :::
            branch.guardExprIterator.toList.flatMap(branchGuardKinds) :::
            branchGuardKinds(branch.expr)
        }
      case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
          TypedExpr.Literal(_, _, _) =>
        Nil
    }

  def lowerAndNormalize(te: TypedExpr[Unit]): TypedExpr[Unit] = {
    val lowered = TypedExprLoopRecurLowering.lower(te).getOrElse(te)
    TypedExprNormalization.normalize(lowered).getOrElse(lowered)
  }

  def countExpr[A](te: TypedExpr[A], target: TypedExpr[?]): Int =
    te match {
      case t if t.void === target.void         => 1
      case TypedExpr.Generic(_, in)            => countExpr(in, target)
      case TypedExpr.Annotation(in, _, _)      => countExpr(in, target)
      case TypedExpr.AnnotatedLambda(_, in, _) => countExpr(in, target)
      case TypedExpr.App(fn, args, _, _)       =>
        countExpr(fn, target) + args.toList.map(countExpr(_, target)).sum
      case TypedExpr.Let(_, ex, in, _, _) =>
        countExpr(ex, target) + countExpr(in, target)
      case TypedExpr.Loop(args, body, _) =>
        args.toList.map { case (_, init) =>
          countExpr(init, target)
        }.sum + countExpr(
          body,
          target
        )
      case TypedExpr.Recur(args, _, _) =>
        args.toList.map(countExpr(_, target)).sum
      case TypedExpr.Match(arg, branches, _) =>
        countExpr(arg, target) + branches.toList.map {
          case TypedExpr.Branch(_, guard, b) =>
            guard.fold(0)(countExpr(_, target)) + countExpr(b, target)
        }.sum
      case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
          TypedExpr.Literal(_, _, _) =>
        0
    }

  test("test let substitution") {
    {
      // substitution in let
      val let1 = let("y", varTE("x", intTpe), varTE("y", intTpe))
      assertEquals(
        TypedExpr.substitute(Identifier.Name("x"), int(2), let1),
        let("y", int(2), varTE("y", intTpe))
      )
    }

    {
      // substitution in let with a masking
      val let1 = let("y", varTE("x", intTpe), varTE("y", intTpe))
      assertEquals(
        TypedExpr
          .substitute(Identifier.Name("x"), varTE("y", intTpe), let1)
          .reprString,
        "(let y0 (var y Bosatsu/Predef::Int) (var y0 Bosatsu/Predef::Int))"
      )
    }

    {
      // substitution in let with a shadowing in result
      val let1 = let("y", varTE("y", intTpe), varTE("y", intTpe))
      assertEquals(
        TypedExpr.substitute(Identifier.Name("y"), int(42), let1),
        let("y", int(42), varTE("y", intTpe))
      )
    }

    {
      // substitution in letrec with a shadowing in bind and result
      val let1 = letrec("y", varTE("y", intTpe), varTE("y", intTpe))
      assertEquals(
        TypedExpr.substitute(Identifier.Name("y"), int(42), let1),
        let1
      )
    }
  }

  test("substituteNoLambda refuses any expression with a lambda") {
    val x = Identifier.Name("x")
    val noLambda = let("y", varTE("x", intTpe), varTE("y", intTpe))
    assertEquals(
      TypedExpr.substituteNoLambda(Map(x -> int(2)), noLambda),
      Some(let("y", int(2), varTE("y", intTpe)))
    )

    // the lambda does not mention x, but is still refused
    val withLambda =
      let("y", varTE("x", intTpe), lam("z", intTpe, varTE("z", intTpe)))
    assertEquals(
      TypedExpr.substituteNoLambda(Map(x -> int(2)), withLambda),
      None
    )
    assertEquals(
      TypedExpr.substituteAll(Map(x -> int(2)), withLambda),
      let("y", int(2), lam("z", intTpe, varTE("z", intTpe)))
    )

    // a loop is refused too
    val withLoop =
      TypedExpr.Loop(
        NonEmptyList.one((Identifier.Name("i"), varTE("x", intTpe))),
        varTE("i", intTpe),
        ()
      )
    assertEquals(TypedExpr.substituteNoLambda(Map(x -> int(2)), withLoop), None)
  }

  // Match(s, [Branch(_, MatchGuard(a, _, Some(g)), b)]) with the given tags
  private def guardedMatch(
      scrutinee: Int,
      arg: Int,
      inner: Int,
      body: Int,
      matchTag: Int
  ): TypedExpr[Int] = {
    def local(n: String, tag: Int): TypedExpr[Int] =
      TypedExpr.Local(Identifier.Name(n), intTpe, tag)
    val guard =
      TypedExpr.MatchGuard(
        local("a", arg),
        Pattern.WildCard,
        Some(local("g", inner))
      )(using
        Region.empty
      )
    val branch =
      TypedExpr.Branch.fromGuardNode(
        Pattern.WildCard,
        Some(guard),
        local("b", body)
      )(using
        Region.empty
      )
    TypedExpr.MatchExpr(
      Declaration.MatchKind.Match,
      local("s", scrutinee),
      NonEmptyList.one(branch),
      matchTag
    )
  }

  // Assert that traverse visits the tags of te in the expected order, and
  // that map, foldLeft and foldRight call their functions on them in that
  // order too. Traverse's laws need foldMap to agree with traverse.
  private def assertVisitOrder(
      te: TypedExpr[Int],
      expected: List[Int]
  ): Unit = {
    type W[X] = Writer[List[Int], X]
    val (traversed, traverseResult) =
      te.traverse[W, Int](t => Writer(List(t), t)).run
    assertEquals(traverseResult, te)
    assertEquals(traversed, expected, "traverse")

    val mapCalls = List.newBuilder[Int]
    val mapped = te.map { t =>
      mapCalls.addOne(t): Unit
      t
    }
    assertEquals(mapped, te)
    assertEquals(mapCalls.result(), expected, "map")

    val foldedLeft = te.foldLeft(List.empty[Int])((acc, t) => t :: acc).reverse
    assertEquals(foldedLeft, expected, "foldLeft")

    val foldedRight =
      te.foldRight(Eval.now(List.empty[Int]))((t, rest) => rest.map(t :: _))
        .value
    assertEquals(foldedRight, expected, "foldRight")
  }

  test(
    "map, traverse and the folds visit a match guard's argument, inner guard and body in order"
  ) {
    assertVisitOrder(guardedMatch(0, 1, 2, 3, 4), List(0, 1, 2, 3, 4))
  }

  test(
    "map, traverse and the folds visit each branch's guard and body in order"
  ) {
    def local(n: String, tag: Int): TypedExpr[Int] =
      TypedExpr.Local(Identifier.Name(n), intTpe, tag)
    def guarded(
        guard: Option[TypedExpr.BranchGuard[Int]],
        body: Int
    ): TypedExpr.Branch[Int] =
      TypedExpr.Branch.fromGuardNode(Pattern.WildCard, guard, local("b", body))(
        using Region.empty
      )
    val branches = NonEmptyList.of(
      guarded(
        Some(
          TypedExpr.MatchGuard(local("a", 1), Pattern.WildCard, None)(using
            Region.empty
          )
        ),
        2
      ),
      guarded(Some(TypedExpr.BoolGuard(local("g", 3))), 4),
      guarded(None, 5),
      guarded(
        Some(
          TypedExpr.MatchGuard(
            local("a", 6),
            Pattern.WildCard,
            Some(local("g", 7))
          )(using
            Region.empty
          )
        ),
        8
      )
    )
    val te =
      TypedExpr.MatchExpr(
        Declaration.MatchKind.Match,
        local("s", 0),
        branches,
        9
      )
    assertVisitOrder(te, (0 to 9).toList)
  }

  test("size counts a match guard's argument, inner guard and body") {
    // the scrutinee, the guard's argument, its inner guard and the body
    assertEquals(guardedMatch(0, 1, 2, 3, 4).size, 4)
  }

  test("map keeps traverse's order where it hands a deep subtree to traverse") {
    // more levels of single-branch matches than map recurses through directly
    val depth = 600
    var te = guardedMatch(0, 1, 2, 3, 4)
    var level = 0
    while (level < depth) {
      val branch =
        TypedExpr.Branch.fromGuardNode(Pattern.WildCard, None, te)(using
          Region.empty
        )
      te = TypedExpr.MatchExpr(
        Declaration.MatchKind.Match,
        TypedExpr.Local(Identifier.Name(s"s$level"), intTpe, 100 + 2 * level),
        NonEmptyList.one(branch),
        101 + 2 * level
      )
      level = level + 1
    }
    // the outer scrutinees, outermost first, then the guarded match, then the
    // outer match tags, innermost first
    val expected =
      (depth - 1 to 0 by -1).map(l => 100 + 2 * l).toList :::
        List(0, 1, 2, 3, 4) :::
        (0 until depth).map(l => 101 + 2 * l).toList
    assertVisitOrder(te, expected)
  }

  test(
    "traverseType visits a match guard's patterns and expressions in order"
  ) {
    def tpe(n: String): Type =
      Type.TyConst(
        Type.Const.Defined(TestUtils.testPackage, TypeName(Constructor(n)))
      )
    def local(n: String, t: String): TypedExpr[Unit] =
      TypedExpr.Local(Identifier.Name(n), tpe(t), ())
    val guard =
      TypedExpr.MatchGuard(
        local("a", "Arg"),
        Pattern.Annotation(Pattern.WildCard, tpe("GuardPattern")),
        Some(local("g", "Inner"))
      )(using Region.empty)
    val branch =
      TypedExpr.Branch.fromGuardNode(
        Pattern.Annotation(Pattern.WildCard, tpe("Pattern")),
        Some(guard),
        local("b", "Body")
      )(using Region.empty)
    val m = TypedExpr.MatchExpr(
      Declaration.MatchKind.Match,
      local("s", "Scrutinee"),
      NonEmptyList.one(branch),
      ()
    )
    type W[X] = Writer[List[Type], X]
    val (seen, result) = m.traverseType[W](t => Writer(List(t), t)).run
    assertEquals(result, m)
    assertEquals(
      seen,
      List("Scrutinee", "Pattern", "GuardPattern", "Arg", "Inner", "Body").map(
        tpe
      )
    )
  }

  lazy val genNonFree: Gen[TypedExpr[Unit]] =
    genTypedExpr.flatMap { te =>
      if (TypedExpr.freeVars(te :: Nil).isEmpty) Gen.const(te)
      else genNonFree
    }

  test("after substitution, a variable is no longer free") {
    forAll(genTypedExpr, genNonFree) { (te0, te1) =>
      TypedExpr.freeVars(te0 :: Nil) match {
        case Nil    => ()
        case b :: _ =>
          val te0sub = TypedExpr.substitute(b, te1, te0)
          assert(!TypedExpr.freeVarsSet(te0sub :: Nil)(b))
      }
    }
  }

  test("substituting a non-free variable is identity") {
    def genNotFree[A](te: TypedExpr[A]): Gen[Bindable] = {
      val frees = TypedExpr.freeVarsSet(te :: Nil).toSet
      lazy val nf: Gen[Bindable] =
        Generators.bindIdentGen.flatMap {
          case isfree if frees(isfree) => nf
          case notfree                 => Gen.const(notfree)
        }

      nf
    }

    val pair = for {
      te <- genTypedExpr
      nf <- genNotFree(te)
    } yield (nf, te)

    forAll(pair, genNonFree) { case ((b, te0), te1) =>
      assertEquals(TypedExpr.substitute(b, te1, te0), te0)
    }
  }

  test("substituteAll respects outer and MatchGuard binders") {
    val binders = for {
      outer <- Generators.bindIdentGen
      inner <- Generators.bindIdentGen.suchThat(_ != outer)
    } yield (outer, inner)

    forAll(binders) { case (outer, inner) =>
      val outerLocal = TypedExpr.Local(outer, intTpe, ())
      val innerLocal = TypedExpr.Local(inner, intTpe, ())
      val guardExpr = TypedExpr.App(
        PredefEqInt,
        NonEmptyList.of(innerLocal, outerLocal),
        boolTpe,
        ()
      )
      val branch = TypedExpr.Branch.fromGuardNode(
        Pattern.Var(outer): Pattern[(PackageName, Constructor), Type],
        Some(
          TypedExpr.MatchGuard(
            outerLocal,
            Pattern.Var(inner): Pattern[(PackageName, Constructor), Type],
            Some(guardExpr)
          )(using Region.empty)
        ),
        TypedExpr.App(
          PredefAdd,
          NonEmptyList.of(innerLocal, outerLocal),
          intTpe,
          ()
        )
      )(using Region.empty)
      val expr = TypedExpr.Match(int(0), NonEmptyList.one(branch), ())

      val outerSub = TypedExpr.substituteAll(Map(outer -> int(11)), expr)
      val innerSub = TypedExpr.substituteAll(Map(inner -> int(17)), expr)

      assertEquals(outerSub, expr)
      assertEquals(innerSub, expr)
    }
  }

  test("substituteAll alpha-renames MatchGuard binders to avoid capture") {
    val optName = Identifier.Name("opt")
    val xName = Identifier.Name("x")
    val xLocal = TypedExpr.Local(xName, intTpe, ())
    val branch = TypedExpr.Branch.fromGuardNode(
      Pattern.WildCard,
      Some(
        TypedExpr.MatchGuard(
          TypedExpr.Local(optName, intTpe, ()),
          Pattern.Var(xName): Pattern[(PackageName, Constructor), Type],
          Some(
            TypedExpr.App(
              PredefEqInt,
              NonEmptyList.of(xLocal, int(1)),
              boolTpe,
              ()
            )
          )
        )(using Region.empty)
      ),
      TypedExpr.App(PredefAdd, NonEmptyList.of(xLocal, int(1)), intTpe, ())
    )(using Region.empty)
    val expr = TypedExpr.Match(int(0), NonEmptyList.one(branch), ())

    val substituted = TypedExpr.substituteAll(Map(optName -> xLocal), expr)

    substituted match {
      case TypedExpr.Match(_, NonEmptyList(branch1, Nil), _) =>
        branch1.guardNode match {
          case Some(TypedExpr.MatchGuard(argExpr, pattern, Some(innerGuard))) =>
            assertEquals(argExpr, xLocal)
            pattern match {
              case Pattern.Var(fresh) =>
                assert(fresh != xName)
                assertEquals(
                  TypedExpr.freeVarsSet(innerGuard :: Nil).toSet,
                  Set(fresh)
                )
                assertEquals(
                  TypedExpr.freeVarsSet(branch1.expr :: Nil).toSet,
                  Set(fresh)
                )
              case other =>
                fail(s"expected renamed MatchGuard binder, got: $other")
            }
          case other =>
            fail(s"expected MatchGuard after substitution, got: $other")
        }
      case other =>
        fail(s"expected single-branch match after substitution, got: $other")
    }
  }

  test(
    "substituteAll renames a branch pattern name but not a guard pattern's rebinding of it"
  ) {
    // substituting y := p into
    //   match 0: case p if (p matches p if eq_Int(p, 7)): add(y, p)
    // renames the branch's p so it does not capture the new p. The inner guard
    // and the body's second p read the guard pattern's p, not the branch's.
    val pName = Identifier.Name("p")
    val yName = Identifier.Name("y")
    val pLocal = TypedExpr.Local(pName, intTpe, ())
    val yLocal = TypedExpr.Local(yName, intTpe, ())
    val branch = TypedExpr.Branch.fromGuardNode(
      Pattern.Var(pName): Pattern[(PackageName, Constructor), Type],
      Some(
        TypedExpr.MatchGuard(
          pLocal,
          Pattern.Var(pName): Pattern[(PackageName, Constructor), Type],
          Some(
            TypedExpr.App(
              PredefEqInt,
              NonEmptyList.of(pLocal, int(7)),
              boolTpe,
              ()
            )
          )
        )(using Region.empty)
      ),
      TypedExpr.App(PredefAdd, NonEmptyList.of(yLocal, pLocal), intTpe, ())
    )(using Region.empty)
    val expr = TypedExpr.Match(int(0), NonEmptyList.one(branch), ())

    val substituted = TypedExpr.substituteAll(Map(yName -> pLocal), expr)

    substituted match {
      case TypedExpr.Match(_, NonEmptyList(branch1, Nil), _) =>
        (branch1.pattern, branch1.guardNode, branch1.expr) match {
          case (
                Pattern.Var(outer1),
                Some(
                  TypedExpr.MatchGuard(
                    argExpr,
                    Pattern.Var(inner1),
                    Some(innerGuard)
                  )
                ),
                TypedExpr.App(_, NonEmptyList(first, second :: Nil), _, _)
              ) =>
            assert(outer1 != pName)
            assert(inner1 != pName)
            assert(inner1 != outer1)
            assertEquals(argExpr, TypedExpr.Local(outer1, intTpe, ()))
            assertEquals(
              TypedExpr.freeVarsSet(innerGuard :: Nil).toSet,
              Set(inner1)
            )
            assertEquals(first, pLocal)
            assertEquals(second, TypedExpr.Local(inner1, intTpe, ()))
          case other =>
            fail(s"expected renamed branch and MatchGuard, got: $other")
        }
      case other =>
        fail(s"expected single-branch match after substitution, got: $other")
    }
  }

  test(
    "mapGuardNodeExprScoped preserves and rebuilds MatchGuard nodes correctly"
  ) {
    val region = Region(1, 2)
    val argExpr = TypedExpr.Local(Identifier.Name("x"), intTpe, ())
    val innerGuard = TypedExpr.Local(Identifier.Name("cond"), boolTpe, ())
    val pattern =
      Pattern.Var(Identifier.Name("matched")): Pattern[
        (PackageName, Constructor),
        Type
      ]
    val branch = TypedExpr.Branch.fromGuardNode(
      Pattern.WildCard,
      Some(
        TypedExpr.MatchGuard(argExpr, pattern, Some(innerGuard))(using region)
      ),
      int(0)
    )(using Region.empty)

    val unchanged = branch.mapGuardNodeExprScoped(identity, identity)
    assert(unchanged eq branch.guardNode)

    val changed = branch.mapGuardNodeExprScoped(
      identity,
      TypedExpr.Annotation(_, boolTpe, TypedExpr.SubtypeEvidence.same)
    )
    assert(!(changed eq branch.guardNode))

    changed match {
      case Some(
            guard @ TypedExpr.MatchGuard(
              argExpr1,
              pattern1,
              Some(TypedExpr.Annotation(innerGuard1, guardTpe, _))
            )
          ) =>
        assertEquals(argExpr1, argExpr)
        assertEquals(pattern1, pattern)
        assertEquals(innerGuard1, innerGuard)
        assertEquals(guardTpe, boolTpe)
        assertEquals(guard.patternRegion, region)
      case other =>
        fail(s"expected rebuilt MatchGuard with preserved region, got: $other")
    }
  }

  test(
    "eqTypedExpr distinguishes MatchGuard from equivalent BoolGuard desugaring"
  ) {
    val guardPattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Var(Identifier.Name("captured"))
    val matchGuard =
      TypedExpr.MatchGuard(
        int(0),
        guardPattern,
        Some(bool(true))
      )(using Region.empty)

    val withMatchGuard =
      TypedExpr.Match(
        int(1),
        NonEmptyList.one(
          TypedExpr.Branch.fromGuardNode(
            Pattern.WildCard,
            Some(matchGuard),
            int(2)
          )(using Region.empty)
        ),
        ()
      )

    val withBoolGuard =
      TypedExpr.Match(
        int(1),
        NonEmptyList.one(
          TypedExpr.Branch(
            Pattern.WildCard,
            Some(TypedExpr.BranchGuard.toExpr(matchGuard)),
            int(2)
          )(using Region.empty)
        ),
        ()
      )

    assertEquals(
      TypedExpr.eqTypedExpr(using Eq[Unit]).eqv(withMatchGuard, withBoolGuard),
      false
    )
  }

  test(
    "usedGlobals includes constructors referenced only in MatchGuard patterns"
  ) {
    val guardPkg = PackageName.parts("Guard", "Only")
    val guardCtor = Identifier.Constructor("Hit")
    val guardPattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct((guardPkg, guardCtor), Nil)

    val expr =
      TypedExpr.Match(
        int(0),
        NonEmptyList.one(
          TypedExpr.Branch.fromGuardNode(
            Pattern.WildCard,
            Some(
              TypedExpr.MatchGuard(int(1), guardPattern, None)(using
                Region.empty
              )
            ),
            int(2)
          )(using Region.empty)
        ),
        ()
      )

    assertEquals(
      TypedExpr.usedGlobals(expr).runS(Set.empty).value,
      Set((guardPkg, guardCtor: Identifier))
    )
  }

  test("globals includes constructors referenced only in MatchGuard patterns") {
    val guardPkg = PackageName.parts("Guard", "Globals")
    val guardCtor = Identifier.Constructor("Hit")
    val guardPattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct((guardPkg, guardCtor), Nil)

    val expr =
      TypedExpr.Match(
        int(0),
        NonEmptyList.one(
          TypedExpr.Branch.fromGuardNode(
            Pattern.WildCard,
            Some(
              TypedExpr.MatchGuard(int(1), guardPattern, None)(using
                Region.empty
              )
            ),
            int(2)
          )(using Region.empty)
        ),
        ()
      )

    assertEquals(
      expr.globals,
      Set((guardPkg, guardCtor: Identifier))
    )
  }

  test("normalize keeps MatchGuard outer and inner binders non-free") {
    val (_, normalized) = inferLoweredAndNormalizedExpr(
      """
      main = foo -> opt ->
        match foo:
          case 0 if opt matches Some(inner): inner
          case outer if Some(outer) matches Some(bound): bound
          case _: 9
      """,
      "main"
    )
    val frees = TypedExpr.freeVarsSet(normalized :: Nil).toSet

    assert(!frees(Identifier.Name("inner")), normalized.reprString)
    assert(!frees(Identifier.Name("outer")), normalized.reprString)
    assert(!frees(Identifier.Name("bound")), normalized.reprString)
  }

  test("normalize keeps MatchGuard scope for leading wildcard guard rewrites") {
    val (lowered, normalized) = inferLoweredAndNormalizedExpr(
      """
      main = foo -> opt ->
        match foo:
          case _ if opt matches Some(x): x
          case 1: 7
          case _: 9
      """,
      "main"
    )
    val xName = Identifier.Name("x")
    val guardArg =
      lowered match {
        case TypedExpr.AnnotatedLambda(
              _,
              TypedExpr.AnnotatedLambda(
                _,
                TypedExpr.Match(_, NonEmptyList(branch, _ :: _), _),
                _
              ),
              _
            ) =>
          branch.guardNode match {
            case Some(TypedExpr.MatchGuard(argExpr, _, _)) =>
              argExpr
            case other =>
              fail(s"expected lowered MatchGuard, got: $other")
          }
        case other =>
          fail(s"expected lowered lambda/match shape, got: ${other.reprString}")
      }
    val frees = TypedExpr.freeVarsSet(normalized :: Nil).toSet

    assert(hasMatchGuard(lowered), lowered.reprString)
    assert(!frees(xName), normalized.reprString)
    assertEquals(countExpr(normalized, guardArg), 1, normalized.reprString)
  }

  test("normalize keeps MatchGuard scope for trailing guard pair rewrites") {
    val (lowered, normalized) = inferLoweredAndNormalizedExpr(
      """
      main = foo -> opt ->
        match foo:
          case 0 if opt matches Some(x): x
          case _: 9
      """,
      "main"
    )
    val xName = Identifier.Name("x")
    val guardArg =
      lowered match {
        case TypedExpr.AnnotatedLambda(
              _,
              TypedExpr.AnnotatedLambda(
                _,
                TypedExpr.Match(_, NonEmptyList(branch, _), _),
                _
              ),
              _
            ) =>
          branch.guardNode match {
            case Some(TypedExpr.MatchGuard(argExpr, _, _)) =>
              argExpr
            case other =>
              fail(s"expected lowered MatchGuard, got: $other")
          }
        case other =>
          fail(s"expected lowered lambda/match shape, got: ${other.reprString}")
      }
    val frees = TypedExpr.freeVarsSet(normalized :: Nil).toSet

    assert(hasMatchGuard(lowered), lowered.reprString)
    assert(!frees(xName), normalized.reprString)
    assertEquals(countExpr(normalized, guardArg), 1, normalized.reprString)
  }

  test(
    "normalize keeps MatchGuard scope for literal constant branch selection"
  ) {
    val (lowered, normalized) = inferLoweredAndNormalizedExpr(
      """
      main = match 0:
        case 0 if Some(1) matches Some(x): x
        case _: 9
      """,
      "main"
    )
    val frees = TypedExpr.freeVarsSet(normalized :: Nil).toSet

    assert(hasMatchGuard(lowered), lowered.reprString)
    assert(!frees(Identifier.Name("x")), normalized.reprString)
  }

  test(
    "normalize keeps MatchGuard scope for constructor constant branch selection"
  ) {
    val (lowered, normalized) = inferLoweredAndNormalizedExpr(
      """
      main = match True:
        case True if Some(1) matches Some(x): x
        case _: 9
      """,
      "main"
    )
    val frees = TypedExpr.freeVarsSet(normalized :: Nil).toSet

    assert(hasMatchGuard(lowered), lowered.reprString)
    assert(!frees(Identifier.Name("x")), normalized.reprString)
  }

  test(
    "normalize does not pick nested constructor branch from outer tag alone"
  ) {
    val normalized = Par.withEC {
      var out: Option[TypedExpr[Unit]] = None
      TestUtils.testInferred(
        List("""
package Test

enum Nat:
  Zero
  Succ(prev: Nat)

one = Succ(Zero)
two = Succ(one)

main = match two:
  case Zero if Zero matches Zero: 100
  case Zero: 200
  case Succ(Zero): 1
  case Succ(_): 2
"""),
        "Test",
        { (pm, mainPack) =>
          val pack = pm.toMap(mainPack)
          val mainExpr = pack.lets.find(_._1 == Identifier.Name("main")) match {
            case Some((_, _, te)) => te
            case None             =>
              fail(s"missing let main in ${pack.lets.map(_._1)}")
          }
          out = Some(
            TypedExprNormalization.normalize(mainExpr).getOrElse(mainExpr).void
          )
        }
      )
      out.getOrElse(fail("failed to infer normalized expression for main"))
    }

    normalized match {
      case TypedExpr.Literal(lit, _, _) =>
        assertEquals(lit, Lit.fromInt(2))
      case other =>
        fail(s"expected normalized literal, got: ${other.repr}")
    }
  }

  test("normalize does not hoist MatchGuard-bound immutable values") {
    val (_, normalized) = inferLoweredAndNormalizedExpr(
      """
      main = opt ->
        match 0:
          case _ if opt matches Some(x):
            match Some(x):
              case Some(_): Some(x)
              case None: None
          case _: None
      """,
      "main"
    )
    val frees = TypedExpr.freeVarsSet(normalized :: Nil).toSet

    assert(!frees(Identifier.Name("x")), normalized.reprString)
  }

  test("let x = y in x == y") {
    // inline lets of vars
    assertEquals(
      TypedExprNormalization.normalize(
        let("x", varTE("y", intTpe), varTE("x", intTpe))
      ),
      Some(varTE("y", intTpe))
    )
  }

  test("we can normalize addition") {
    val three = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(int(1), int(2)),
      Type.IntType,
      ()
    )
    assertEquals(TypedExprNormalization.normalize(three), Some(int(3)))
  }

  test("we can normalize multiplication") {
    val six = TypedExpr.App(
      PredefMul,
      NonEmptyList.of(int(2), int(3)),
      Type.IntType,
      ()
    )
    assertEquals(TypedExprNormalization.normalize(six), Some(int(6)))

    val zeroR = TypedExpr.App(
      PredefMul,
      NonEmptyList.of(varTE("x", intTpe), int(0)),
      Type.IntType,
      ()
    )
    assertEquals(TypedExprNormalization.normalize(zeroR), Some(int(0)))

    val zeroL = TypedExpr.App(
      PredefMul,
      NonEmptyList.of(int(0), varTE("x", intTpe)),
      Type.IntType,
      ()
    )
    assertEquals(TypedExprNormalization.normalize(zeroL), Some(int(0)))
  }

  test("we can normalize subtraction") {
    val minusOne = TypedExpr.App(
      PredefSub,
      NonEmptyList.of(int(1), int(2)),
      Type.IntType,
      ()
    )
    assertEquals(TypedExprNormalization.normalize(minusOne), Some(int(-1)))

    val minusTwo = TypedExpr.App(
      PredefSub,
      NonEmptyList.of(int(0), int(2)),
      Type.IntType,
      ()
    )
    assertEquals(TypedExprNormalization.normalize(minusTwo), Some(int(-2)))
  }

  private def arith(
      fn: TypedExpr[Unit],
      left: TypedExpr[Unit],
      right: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    TypedExpr.App(fn, NonEmptyList.of(left, right), intTpe, ())

  // the value of Int arithmetic over Locals and non-recursive lets (which
  // normalization adds to share repeated values), or None for anything else
  private def evalArith(
      te: TypedExpr[Unit],
      env: Map[Bindable, BigInt]
  ): Option[BigInt] =
    te match {
      case TypedExpr.Literal(Lit.Integer(bi), _, _) => Some(BigInt(bi))
      case TypedExpr.Local(n, _, _)                 => env.get(n)
      case TypedExpr.Let(n, value, in, RecursionKind.NonRecursive, _) =>
        evalArith(value, env).flatMap(v => evalArith(in, env.updated(n, v)))
      case TypedExpr.App(
            TypedExpr.Global(PackageName.PredefName, Identifier.Name(op), _, _),
            NonEmptyList(left, right :: Nil),
            _,
            _
          ) =>
        (evalArith(left, env), evalArith(right, env)).flatMapN { (l, r) =>
          op match {
            case "add" => Some(l + r)
            case "sub" => Some(l - r)
            case "mul" => Some(l * r)
            case _     => None
          }
        }
      case _ => None
    }

  test("normalizing Int arithmetic reaches a fixed point") {
    // RingOpt kept mul(z, sub(add(y, x), z)) as it was, but rewrote its
    // argument sub(add(y, x), z) on its own into add(y, sub(x, z)), and
    // rewrote mul(z, add(y, sub(x, z))) back, so this never settled
    val x = varTE("x", intTpe)
    val y = varTE("y", intTpe)
    val z = varTE("z", intTpe)
    val expr =
      arith(PredefMul, z, arith(PredefAdd, arith(PredefSub, y, z), x))
    val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
    assertEquals(
      TypedExprNormalization.normalize(norm).map(_.reprString),
      None,
      norm.reprString
    )
    val env = Map[Bindable, BigInt](
      Identifier.Name("x") -> BigInt(1),
      Identifier.Name("y") -> BigInt(2),
      Identifier.Name("z") -> BigInt(3)
    )
    assertEquals(evalArith(norm, env), Some(BigInt(0)), norm.reprString)
  }

  test("normalizing Int arithmetic settles when RingOpt alternates") {
    // RingOpt rewrites this, then rewrites the result into a second form and
    // the second form back into the first, so repeating it never settles
    // without stopping at the form that repeats
    val x = varTE("x", intTpe)
    val y = varTE("y", intTpe)
    val z = varTE("z", intTpe)
    val expr =
      arith(
        PredefSub,
        arith(
          PredefAdd,
          arith(
            PredefMul,
            arith(PredefSub, x, z),
            arith(PredefSub, z, int(1))
          ),
          arith(PredefAdd, arith(PredefSub, y, y), arith(PredefMul, x, x))
        ),
        z
      )
    val norm = TypedExprNormalization.normalize(expr)
    assert(norm.nonEmpty)
    val norm1 = norm.getOrElse(expr)
    assertEquals(
      TypedExprNormalization.normalize(norm1).map(_.reprString),
      None,
      norm1.reprString
    )
    val env = Map[Bindable, BigInt](
      Identifier.Name("x") -> BigInt(3),
      Identifier.Name("y") -> BigInt(-2),
      Identifier.Name("z") -> BigInt(5)
    )
    assertEquals(evalArith(norm1, env), evalArith(expr, env), norm1.reprString)

    // `normalize` returns None for a result equal to its input, which hides
    // a pass that reports a change without making one. A match re-normalizes
    // its branches while any reports a change, so in a branch such a pass
    // never stops.
    val inMatch = TypedExpr.Match(
      varTE("w", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), expr),
        branch(Pattern.WildCard, int(0))
      ),
      ()
    )
    assert(TypedExprNormalization.normalize(inMatch).nonEmpty)
  }

  // Normalizing settles Int arithmetic, and keeps its value. `normalize` ends
  // with shareImmutableValues, which may bind a repeated subterm such as
  // add(z, z) to a let. Normalizing that again sees the let's name as an
  // opaque leaf, a different tree that RingOpt may still rewrite. That pass
  // runs once, outside the passes that repeat until nothing changes, so
  // settling is only checked when it shared nothing.
  property("normalizing Int arithmetic settles and keeps its value") {
    def hasLet(te: TypedExpr[Unit]): Boolean =
      te match {
        case TypedExpr.Let(_, _, _, _, _) => true
        case TypedExpr.App(_, args, _, _) => args.exists(hasLet)
        case _                            => false
      }
    val names = List("x", "y", "z").map(Identifier.Name(_))
    val leafGen: Gen[TypedExpr[Unit]] =
      Gen.frequency(
        3 -> Gen.oneOf(names).map(TypedExpr.Local(_, intTpe, ())),
        1 -> Gen.choose(-3, 3).map(int)
      )
    def arithGen(depth: Int): Gen[TypedExpr[Unit]] =
      if (depth <= 0) leafGen
      else
        Gen.frequency(
          1 -> leafGen,
          3 -> Gen
            .zip(
              Gen.oneOf(PredefAdd, PredefSub, PredefMul),
              Gen.lzy(arithGen(depth - 1)),
              Gen.lzy(arithGen(depth - 1))
            )
            .map { case (fn, l, r) => arith(fn, l, r) }
        )
    val envGen: Gen[Map[Bindable, BigInt]] =
      Gen
        .listOfN(names.length, Gen.choose(-5, 5))
        .map(vs => names.zip(vs.map(BigInt(_))).toMap)

    forAll(arithGen(4), envGen) { (expr, env) =>
      val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
      if (!hasLet(norm)) {
        assertEquals(
          TypedExprNormalization.normalize(norm).map(_.reprString),
          None,
          s"${expr.reprString} normalized to ${norm.reprString}"
        )
      }
      assertEquals(
        evalArith(norm, env),
        evalArith(expr, env),
        s"${expr.reprString} normalized to ${norm.reprString}"
      )
    }
  }

  private val allIntOps: Set[String] = Set("add", "sub", "mul")

  // the number of references to the Predef Int functions in ops inside te,
  // which in these tests are all calls
  private def intCalls[A](te: TypedExpr[A], ops: Set[String]): Int = {
    type W[X] = Writer[Int, X]
    te.traverseUp[W] {
      case g @ TypedExpr.Global(
            PackageName.PredefName,
            Identifier.Name(op),
            _,
            _
          ) if ops(op) =>
        Writer(1, g)
      case other => Writer(0, other)
    }.written
  }

  test("normalizing a literal minus a value keeps one sub") {
    // RingOpt priced c - x as an add and a Neg, the same as -(-c + x), and
    // picked the second, which is sub(0, add(-c, x)): two calls for one
    val x = varTE("x", intTpe)
    List(64, -1, 0).foreach { c =>
      val expr = arith(PredefSub, int(c), x)
      val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
      assertEquals(intCalls(norm, allIntOps), 1, norm.reprString)
      val env = Map[Bindable, BigInt](Identifier.Name("x") -> BigInt(5))
      assertEquals(evalArith(norm, env), Some(BigInt(c - 5)), norm.reprString)
    }
  }

  test(
    "normalize div by a constant positive power of two to an arithmetic shift"
  ) {
    val x = varTE("x", intTpe)
    def op(name: Bindable) =
      TypedExpr.Global(PackageName.PredefName, name, PredefAdd.getType, ())
    val div = op(PredefNames.div)
    val shift = op(PredefNames.shift_right_Int)
    def divideBy(d: TypedExpr[Unit]) =
      TypedExprNormalization.normalize(arith(div, x, d))

    assertEquals(divideBy(int(1)), Some(x))
    List(1, 3, 8, 65, 128).foreach { k =>
      val divisor = lit(Lit((BigInt(1) << k).bigInteger))
      assertEquals(divideBy(divisor), Some(arith(shift, x, int(k))))
    }
    assertEquals(
      divideBy(arith(PredefAdd, int(5), int(3))),
      Some(arith(shift, x, int(3)))
    )
    List(int(0), int(-2), int(-8), int(3), int(255), varTE("y", intTpe))
      .foreach { d =>
        assertEquals(divideBy(d), None, d.reprString)
      }
  }

  test("normalizing multiplication by a small constant") {
    // an Int mul costs about what an add does: x * 2 becomes x + x, but
    // x * 3 stays one mul, and 2 * w + 2 * h becomes 2 * (w + h)
    val x = varTE("x", intTpe)
    val w = varTE("w", intTpe)
    val h = varTE("h", intTpe)
    def norm(e: TypedExpr[Unit]) =
      TypedExprNormalization.normalize(e).getOrElse(e)

    val times2 = norm(arith(PredefMul, x, int(2)))
    assertEquals(intCalls(times2, allIntOps), 1, times2.reprString)
    assertEquals(intCalls(times2, Set("add")), 1, times2.reprString)

    val times3 = norm(arith(PredefMul, x, int(3)))
    assertEquals(intCalls(times3, allIntOps), 1, times3.reprString)
    assertEquals(intCalls(times3, Set("mul")), 1, times3.reprString)

    val perimeter = norm(
      arith(
        PredefAdd,
        arith(PredefMul, int(2), w),
        arith(PredefMul, int(2), h)
      )
    )
    assertEquals(intCalls(perimeter, allIntOps), 2, perimeter.reprString)
    val env = Map[Bindable, BigInt](
      Identifier.Name("w") -> BigInt(3),
      Identifier.Name("h") -> BigInt(4)
    )
    assertEquals(evalArith(perimeter, env), Some(BigInt(14)))
  }

  test("normalizing Int arithmetic written with operator aliases") {
    // `operator - = sub` is inlined to Predef sub by the App case, which
    // returned the result without letting RingOpt see the arithmetic
    checkLast("""
operator + = add
operator - = sub
def f(a: Int, b: Int) -> Int: (a + b) - a
""") { te =>
      assertEquals(intCalls(te, allIntOps), 0, te.reprString)
    }

    // RingOpt rewrites the inner sub(add(y, x), z) on its own here before
    // the whole tree, which must still settle (see the fixed point test above)
    checkLast("""
operator + = add
operator - = sub
operator * = mul
def g(x: Int, y: Int, z: Int) -> Int: z * ((y - z) + x)
""") { te =>
      assertEquals(
        TypedExprNormalization.normalize(te.void).map(_.reprString),
        None,
        te.reprString
      )
    }
  }

  test("normalization rewrites opaque arithmetic with identity elements") {
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaque = app(varTE("f", fnType), int(1), intTpe)
    val expr =
      TypedExpr.App(PredefMul, NonEmptyList.of(opaque, int(1)), intTpe, ())

    val normalized = TypedExprNormalization.normalize(expr)
    assert(normalized.nonEmpty)
    val norm = normalized.get
    assertEquals(norm.void, opaque.void)
    assert(countExpr(norm, opaque) <= 1, norm.reprString)
  }

  test("normalization shares repeated immutable values in scope") {
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaque = app(varTE("f", fnType), int(1), intTpe)
    val expr =
      TypedExpr.App(PredefAdd, NonEmptyList.of(opaque, opaque), intTpe, ())

    val normalized = TypedExprNormalization.normalize(expr)
    assert(normalized.nonEmpty)
    val norm = normalized.get
    assert(countExpr(norm, opaque) <= 1, norm.reprString)
    norm match {
      case TypedExpr.Let(_, bound, _, RecursionKind.NonRecursive, _) =>
        assertEquals(bound.void, opaque.void)
      case other =>
        fail(s"expected shared let binding, got: ${other.reprString}")
    }
  }

  test(
    "normalization shares branch-independent immutable values across match branches"
  ) {
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaque = app(varTE("f", fnType), int(1), intTpe)
    val expr = TypedExpr.Match(
      varTE("x", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), opaque),
        branch(Pattern.WildCard, opaque)
      ),
      ()
    )

    val normalized = TypedExprNormalization.normalize(expr)
    assert(normalized.nonEmpty)
    val norm = normalized.get
    assert(countExpr(norm, opaque) <= 1, norm.reprString)
    norm match {
      case TypedExpr.Let(
            _,
            bound,
            TypedExpr.Match(_, _, _),
            RecursionKind.NonRecursive,
            _
          ) =>
        assertEquals(bound.void, opaque.void)
      case other =>
        fail(s"expected let hoisted around match, got: ${other.reprString}")
    }
  }

  test(
    "normalization does not introduce sharing lets for simple repeated values"
  ) {
    val x = varTE("x", intTpe)
    val expr = TypedExpr.App(PredefAdd, NonEmptyList.of(x, x), intTpe, ())
    assertEquals(TypedExprNormalization.normalize(expr), None)
  }

  test(
    "normalization does not hoist shared values above generic type binders"
  ) {
    val a = Type.Var.Bound("a")
    val aTy = Type.TyVar(a)
    val x = Identifier.Name("x")
    val polyId = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((x, aTy)),
      TypedExpr.Local(x, aTy, ()),
      ()
    )
    val polyFnTy = Type.Fun(
      NonEmptyList.of(
        Type.Fun(NonEmptyList.one(aTy), aTy),
        Type.Fun(NonEmptyList.one(aTy), aTy)
      ),
      boolTpe
    )
    val opaquePolyFn = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("opaque_poly_fn"),
      polyFnTy,
      ()
    )
    val genericExpr = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      TypedExpr.App(opaquePolyFn, NonEmptyList.of(polyId, polyId), boolTpe, ())
    )

    val norm =
      TypedExprNormalization.normalize(genericExpr).getOrElse(genericExpr)
    norm match {
      case TypedExpr.Let(_, _, TypedExpr.Generic(_, _), _, _) =>
        fail(
          s"unexpected sharing let hoisted above Generic: ${norm.reprString}"
        )
      case _ =>
        assert(true)
    }
  }

  test(
    "normalization can hoist shared values above generic when type-independent"
  ) {
    val a = Type.Var.Bound("a")
    val monoFnTy = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaqueMonoFn = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("opaque_mono_fn"),
      monoFnTy,
      ()
    )
    val mono = app(opaqueMonoFn, int(1), intTpe)
    val genericExpr = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      TypedExpr.App(PredefEqInt, NonEmptyList.of(mono, mono), boolTpe, ())
    )

    val normalized = TypedExprNormalization.normalize(genericExpr)
    assert(normalized.nonEmpty)
    val norm = normalized.get
    assert(countExpr(norm, mono) <= 1, norm.reprString)
    norm match {
      case TypedExpr.Let(_, bound, _, RecursionKind.NonRecursive, _) =>
        assertEquals(bound.void, mono.void)
      case other =>
        fail(
          s"expected shared let for generic-independent value, got: ${other.reprString}"
        )
    }
  }

  test(
    "normalization evaluates constructor matches with named, annotation, and union patterns"
  ) {
    type Pat = Pattern[(PackageName, Constructor), Type]

    def cons(name: String): TypedExpr[Unit] =
      TypedExpr.Global(
        PackageName.PredefName,
        Identifier.Constructor(name),
        Type.Fun(NonEmptyList.one(intTpe), intTpe),
        ()
      )

    def consPat(name: String, argPat: Pat): Pat =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Identifier.Constructor(name)),
        argPat :: Nil
      )

    val vName = Identifier.Name("v")
    val wholeName = Identifier.Name("whole")
    val cExpr = TypedExpr.App(cons("C"), NonEmptyList.one(int(1)), intTpe, ())
    val cPat = consPat("C", Pattern.Var(vName))
    val dPat = consPat("D", Pattern.Var(vName))
    val unionPat = Pattern.union(cPat, dPat :: Nil)
    val namedPat: Pat =
      Pattern.Named(wholeName, Pattern.Annotation(unionPat, intTpe))

    val matchExpr = TypedExpr.Match(
      cExpr,
      NonEmptyList.of(
        branch(namedPat, TypedExpr.Local(vName, intTpe, ())),
        branch(Pattern.WildCard, int(0))
      ),
      ()
    )

    assertEquals(TypedExprNormalization.normalize(matchExpr), Some(int(1)))
  }

  test(
    "normalization prunes impossible constructor branches while keeping runtime matches"
  ) {
    type Pat = Pattern[(PackageName, Constructor), Type]

    def cons(name: String): TypedExpr[Unit] =
      TypedExpr.Global(
        PackageName.PredefName,
        Identifier.Constructor(name),
        Type.Fun(NonEmptyList.one(intTpe), intTpe),
        ()
      )

    def consPat(name: String, argPat: Pat): Pat =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Identifier.Constructor(name)),
        argPat :: Nil
      )

    val cExpr = TypedExpr.App(cons("C"), NonEmptyList.one(int(1)), intTpe, ())
    val noMatchPat = consPat("D", Pattern.WildCard)
    val exactPat = consPat("C", Pattern.Literal(Lit.fromInt(1)))

    val matchExpr = TypedExpr.Match(
      cExpr,
      NonEmptyList.of(
        branch(noMatchPat, int(-1)),
        branch(exactPat, int(1)),
        branch(Pattern.WildCard, int(0))
      ),
      ()
    )

    TypedExprNormalization.normalize(matchExpr) match {
      case Some(TypedExpr.Match(_, branches, _)) =>
        assertEquals(branches.length, 2)
        assertEquals(branches.head.pattern, exactPat)
      case other =>
        fail(s"expected branch-pruned match, got: $other")
    }
  }

  test("normalization folds guard True and drops guard False branches") {
    val x = varTE("x", intTpe)

    val guardTrue = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr
          .Branch(Pattern.Literal(Lit.fromInt(1)), Some(bool(true)), int(1)),
        TypedExpr.Branch(Pattern.WildCard, None, int(0))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardTrue) match {
      case Some(TypedExpr.Match(_, branches, _)) =>
        assertEquals(branches.head.guard, None)
      case other =>
        fail(s"expected normalized match, got: $other")
    }

    val guardFalse = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr
          .Branch(Pattern.Literal(Lit.fromInt(1)), Some(bool(false)), int(1)),
        TypedExpr.Branch(Pattern.WildCard, None, int(0))
      ),
      ()
    )

    assertEquals(TypedExprNormalization.normalize(guardFalse), Some(int(0)))
  }

  test(
    "normalization rewrites terminal guarded bool branches to branch expressions"
  ) {
    val x = varTE("x", boolTpe)
    val guardExpr = varTE("f", boolTpe)
    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )

    val guardedTail = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr.Branch(truePat, Some(guardExpr), bool(true)),
        TypedExpr.Branch(Pattern.WildCard, None, bool(false))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedTail) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, x)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, truePat)
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, guardExpr)
        assertEquals(branches1.last.pattern, Pattern.WildCard)
        assertEquals(branches1.last.guard, None)
        assertEquals(branches1.last.expr, bool(false))
      case other =>
        fail(s"expected terminal bool rewrite, got: $other")
    }
  }

  test(
    "normalization drops terminal False fallback when its pattern is a subset"
  ) {
    val x = varTE("x", boolTpe)
    val guardExpr = varTE("f", boolTpe)
    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )
    val falsePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("False")),
        Nil
      )

    val guardedTail = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr.Branch(truePat, None, bool(true)),
        TypedExpr.Branch(Pattern.WildCard, Some(guardExpr), bool(true)),
        TypedExpr.Branch(falsePat, None, bool(false))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedTail) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, x)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, truePat)
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, bool(true))
        assertEquals(branches1.last.pattern, Pattern.WildCard)
        assertEquals(branches1.last.guard, None)
        assertEquals(branches1.last.expr, guardExpr)
      case other =>
        fail(s"expected subset-pruned terminal bool rewrite, got: $other")
    }
  }

  test(
    "normalization rewrites leading wildcard guards to a bool selector match"
  ) {
    val x = varTE("x", intTpe)
    val guardExpr =
      TypedExpr.App(PredefEqInt, NonEmptyList.of(x, int(0)), boolTpe, ())
    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )
    val falsePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("False")),
        Nil
      )

    val guardedLeading = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.WildCard, Some(guardExpr), int(10)),
        TypedExpr.Branch(Pattern.Literal(Lit.fromInt(1)), None, int(11)),
        TypedExpr.Branch(Pattern.WildCard, None, int(12))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedLeading) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, guardExpr)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, truePat)
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, int(10))

        branches1.tail.head match {
          case TypedExpr.Branch(
                `falsePat`,
                None,
                TypedExpr.Match(innerArg, innerBranches, _)
              ) =>
            assertEquals(innerArg, x)
            assertEquals(innerBranches.length, 2)
            assertEquals(
              innerBranches.head.pattern,
              Pattern.Literal(Lit.fromInt(1))
            )
            assertEquals(innerBranches.last.pattern, Pattern.WildCard)
          case other =>
            fail(s"expected False branch to contain tail match, got: $other")
        }
      case other =>
        fail(s"expected rewritten bool selector match, got: $other")
    }
  }

  test(
    "normalization rewrites leading nameless top guards to a bool selector match"
  ) {
    val x = varTE("x", intTpe)
    val guardExpr =
      TypedExpr.App(PredefEqInt, NonEmptyList.of(x, int(0)), boolTpe, ())
    val topPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.WildCard, intTpe)
    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )
    val falsePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("False")),
        Nil
      )

    val guardedLeading = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr.Branch(topPat, Some(guardExpr), int(10)),
        TypedExpr.Branch(Pattern.Literal(Lit.fromInt(1)), None, int(11)),
        TypedExpr.Branch(Pattern.WildCard, None, int(12))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedLeading) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, guardExpr)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, truePat)
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, int(10))
        branches1.tail.head match {
          case TypedExpr.Branch(
                `falsePat`,
                None,
                TypedExpr.Match(innerArg, innerBranches, _)
              ) =>
            assertEquals(innerArg, x)
            assertEquals(innerBranches.length, 2)
            assertEquals(
              innerBranches.head.pattern,
              Pattern.Literal(Lit.fromInt(1))
            )
            assertEquals(innerBranches.last.pattern, Pattern.WildCard)
          case other =>
            fail(s"expected False branch to contain tail match, got: $other")
        }
      case other =>
        fail(s"expected rewritten bool selector match, got: $other")
    }
  }

  test(
    "normalization rewrites terminal guarded bool branches for deterministic search bindings"
  ) {
    val listIntTpe = Type.apply1(Type.ListType, intTpe)
    val xs = varTE("xs", listIntTpe)
    val xName = Identifier.Name("x")
    val xExpr = TypedExpr.Local(xName, intTpe, ())
    val suffixPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.ListPat(
        Pattern.ListPart.WildList ::
          Pattern.ListPart.Item(Pattern.Var(xName)) ::
          Nil
      )
    val guardExpr =
      TypedExpr.App(PredefEqInt, NonEmptyList.of(xExpr, int(2)), boolTpe, ())

    val guardedTail = TypedExpr.Match(
      xs,
      NonEmptyList.of(
        TypedExpr.Branch(suffixPat, Some(guardExpr), bool(true)),
        TypedExpr.Branch(Pattern.WildCard, None, bool(false))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedTail) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, xs)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, suffixPat)
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, guardExpr)
        assertEquals(branches1.last.pattern, Pattern.WildCard)
        assertEquals(branches1.last.guard, None)
        assertEquals(branches1.last.expr, bool(false))
      case other =>
        fail(s"expected rewritten trailing bool match, got: $other")
    }
  }

  test(
    "normalization drops redundant terminal False fallback after rewriting deterministic search bindings"
  ) {
    val listIntTpe = Type.apply1(Type.ListType, intTpe)
    val xs = varTE("xs", listIntTpe)
    val xName = Identifier.Name("x")
    val xExpr = TypedExpr.Local(xName, intTpe, ())
    val emptyPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.ListPat(Nil)
    val suffixPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.ListPat(
        Pattern.ListPart.WildList ::
          Pattern.ListPart.Item(Pattern.Var(xName)) ::
          Nil
      )
    val guardExpr =
      TypedExpr.App(PredefEqInt, NonEmptyList.of(xExpr, int(2)), boolTpe, ())

    val guardedTail = TypedExpr.Match(
      xs,
      NonEmptyList.of(
        TypedExpr.Branch(emptyPat, None, bool(false)),
        TypedExpr.Branch(suffixPat, Some(guardExpr), bool(true)),
        TypedExpr.Branch(suffixPat, None, bool(false))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedTail) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, xs)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.toList.count(_.pattern == suffixPat), 1)
        assertEquals(branches1.last.pattern, suffixPat)
        assertEquals(branches1.last.guard, None)
        assertEquals(branches1.last.expr, guardExpr)
      case other =>
        fail(s"expected redundant False fallback to be removed, got: $other")
    }
  }

  test(
    "normalization keeps terminal guarded bool branches when search bindings are ambiguous"
  ) {
    val listIntTpe = Type.apply1(Type.ListType, intTpe)
    val xs = varTE("xs", listIntTpe)
    val xName = Identifier.Name("x")
    val xExpr = TypedExpr.Local(xName, intTpe, ())
    val ambiguousPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.ListPat(
        Pattern.ListPart.WildList ::
          Pattern.ListPart.Item(Pattern.Var(xName)) ::
          Pattern.ListPart.WildList ::
          Nil
      )
    val guardExpr =
      TypedExpr.App(PredefEqInt, NonEmptyList.of(xExpr, int(2)), boolTpe, ())

    val guardedTail = TypedExpr.Match(
      xs,
      NonEmptyList.of(
        TypedExpr.Branch(ambiguousPat, Some(guardExpr), bool(true)),
        TypedExpr.Branch(Pattern.WildCard, None, bool(false))
      ),
      ()
    )

    val normalized =
      TypedExprNormalization.normalize(guardedTail).getOrElse(guardedTail)

    normalized match {
      case TypedExpr.Match(arg1, branches1, _) =>
        assertEquals(arg1, xs)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, ambiguousPat)
        assertEquals(branches1.head.guard, Some(guardExpr))
        assertEquals(branches1.head.expr, bool(true))
      case other =>
        fail(
          s"expected guarded ambiguous search match to stay ordered, got: $other"
        )
    }
  }

  test(
    "normalization rewrites terminal guarded bool branches when the guard ignores ambiguous bindings"
  ) {
    val listIntTpe = Type.apply1(Type.ListType, intTpe)
    val xs = varTE("xs", listIntTpe)
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val xExpr = TypedExpr.Local(xName, intTpe, ())
    val partiallyAmbiguousPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.ListPat(
        Pattern.ListPart.Item(Pattern.Var(xName)) ::
          Pattern.ListPart.WildList ::
          Pattern.ListPart.Item(Pattern.Var(yName)) ::
          Pattern.ListPart.WildList ::
          Nil
      )
    val expectedPat = partiallyAmbiguousPat.filterVars(Set(xName))
    val guardExpr =
      TypedExpr.App(PredefEqInt, NonEmptyList.of(xExpr, int(2)), boolTpe, ())

    val guardedTail = TypedExpr.Match(
      xs,
      NonEmptyList.of(
        TypedExpr.Branch(partiallyAmbiguousPat, Some(guardExpr), bool(true)),
        TypedExpr.Branch(Pattern.WildCard, None, bool(false))
      ),
      ()
    )

    TypedExprNormalization.normalize(guardedTail) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, xs)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, expectedPat)
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, guardExpr)
        assertEquals(branches1.last.pattern, Pattern.WildCard)
        assertEquals(branches1.last.expr, bool(false))
      case other =>
        fail(
          s"expected rewrite when guard ignores ambiguous bindings, got: $other"
        )
    }
  }

  test(
    "normalization flattens bool selector matches with a nameless top fallback pattern"
  ) {
    val x = varTE("x", intTpe)
    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )
    val topBoolPat: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.WildCard, boolTpe)

    val inner = TypedExpr.Match(
      x,
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), None, bool(true)),
        TypedExpr.Branch(Pattern.WildCard, None, bool(false))
      ),
      ()
    )

    val outer = TypedExpr.Match(
      inner,
      NonEmptyList.of(
        TypedExpr.Branch(truePat, None, int(1)),
        TypedExpr.Branch(topBoolPat, None, int(2))
      ),
      ()
    )

    TypedExprNormalization.normalize(outer) match {
      case Some(TypedExpr.Match(arg1, branches1, _)) =>
        assertEquals(arg1, x)
        assertEquals(branches1.length, 2)
        assertEquals(branches1.head.pattern, Pattern.Literal(Lit.fromInt(0)))
        assertEquals(branches1.head.guard, None)
        assertEquals(branches1.head.expr, int(1))
        assertEquals(branches1.last.pattern, Pattern.WildCard)
        assertEquals(branches1.last.guard, None)
        assertEquals(branches1.last.expr, int(2))
      case other =>
        fail(s"expected flattened bool-selector match, got: $other")
    }
  }

  test(
    "normalization rewrites let substitutions in guard and branch body consistently"
  ) {
    val xName = Identifier.Name("x")
    val xExpr = TypedExpr.Local(xName, intTpe, ())
    val yExpr = varTE("y", intTpe)
    val guardExpr = TypedExpr.App(
      PredefEqInt,
      NonEmptyList.of(xExpr, int(1)),
      boolTpe,
      ()
    )
    val matchExpr = TypedExpr.Match(
      yExpr,
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.WildCard, Some(guardExpr), xExpr),
        TypedExpr.Branch(Pattern.WildCard, None, int(0))
      ),
      ()
    )
    val root = let("x", int(1), matchExpr)

    val normalized = TypedExprNormalization.normalize(root).getOrElse(root)
    assertEquals(
      TypedExpr.freeVarsSet(normalized :: Nil).contains(xName),
      false
    )
    normalized match {
      case TypedExpr.Match(_, branches, _) =>
        assertEquals(branches.length, 2)
        assert(branches.forall(_.guard.isEmpty))
        assertEquals(branches.head.expr, int(1))
      case lit @ TypedExpr.Literal(_, _, _) =>
        assertEquals(lit, int(1))
      case other =>
        fail(s"expected normalized match expression, got: $other")
    }
  }

  test("normalization sinks lets through annotations around matches") {
    val xName = Identifier.Name("x")
    val unaryInt = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaque = app(varTE("opaque", unaryInt), int(1), intTpe)
    val xExpr = TypedExpr.Local(xName, intTpe, ())
    val yExpr = varTE("y", intTpe)
    val wrappedMatch =
      TypedExpr.Annotation(
        TypedExpr.Match(
          yExpr,
          NonEmptyList.of(
            TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), None, int(0)),
            TypedExpr.Branch(Pattern.WildCard, None, xExpr)
          ),
          ()
        ),
        intTpe,
        TypedExpr.SubtypeEvidence.same
      )
    val root =
      TypedExpr.Let(xName, opaque, wrappedMatch, RecursionKind.NonRecursive, ())

    val normalized = TypedExprNormalization.normalize(root).getOrElse(root)
    val (arg1, branches1) =
      normalized match {
        case TypedExpr.Annotation(TypedExpr.Match(arg, branches, _), tpe, _) =>
          assert(Type.normalize(tpe).sameAs(intTpe))
          (arg, branches)
        case TypedExpr.Match(arg, branches, _) =>
          (arg, branches)
        case other =>
          fail(s"expected match after sinking, got: ${other.reprString}")
      }

    assertEquals(arg1, yExpr)
    assertEquals(branches1.length, 2)
    assertEquals(branches1.head.expr, int(0))
    assertEquals(branches1.last.expr.void, opaque.void)
    assertEquals(countLet(normalized), 0, normalized.reprString)
  }

  test(
    "normalization can lift non-simple lets outside lambdas when binders do not shadow args"
  ) {
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val unaryInt = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val boundExpr = app(varTE("opaque", unaryInt), int(1), intTpe)
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val body = TypedExpr.Let(
      yName,
      boundExpr,
      TypedExpr.App(PredefAdd, NonEmptyList.of(yVar, yVar), intTpe, ()),
      RecursionKind.NonRecursive,
      ()
    )
    val lamExpr =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), body, ())

    TypedExprNormalization.normalize(lamExpr) match {
      case Some(norm) =>
        assert(countLet(norm) > 0, norm.reprString)
      case None =>
        fail("expected normalized result for non-simple lambda let body")
    }
  }

  test("normalization keeps non-simple lets inside Unit suspension lambdas") {
    val unitName = Identifier.Name("unit")
    val yName = Identifier.Name("y")
    val unaryInt = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val boundExpr = app(varTE("opaque", unaryInt), int(1), intTpe)
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val body = TypedExpr.Let(
      yName,
      boundExpr,
      TypedExpr.App(PredefAdd, NonEmptyList.of(yVar, yVar), intTpe, ()),
      RecursionKind.NonRecursive,
      ()
    )
    val lamExpr =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((unitName, Type.UnitType)),
        body,
        ()
      )

    val normalized =
      TypedExprNormalization.normalize(lamExpr).getOrElse(lamExpr)
    normalized match {
      case TypedExpr.AnnotatedLambda(args, lamBody, _) =>
        assertEquals(args.length, 1)
        assert(Type.normalize(args.head._2).sameAs(Type.UnitType))
        assert(countLet(lamBody) > 0, normalized.reprString)
      case other =>
        fail(
          s"expected Unit lambda to remain outermost, got: ${other.reprString}"
        )
    }
  }

  test("normalization keeps matches inside Unit suspension lambdas") {
    val unitName = Identifier.Name("unit")
    val body = TypedExpr.Match(
      varTE("z", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(1)),
        branch(Pattern.WildCard, int(2))
      ),
      ()
    )
    val lamExpr =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((unitName, Type.UnitType)),
        body,
        ()
      )

    val normalized =
      TypedExprNormalization.normalize(lamExpr).getOrElse(lamExpr)
    normalized match {
      case TypedExpr.AnnotatedLambda(args, TypedExpr.Match(_, _, _), _) =>
        assert(Type.normalize(args.head._2).sameAs(Type.UnitType))
      case other =>
        fail(s"expected Unit lambda with inner match, got: ${other.reprString}")
    }
  }

  test(
    "normalization does not share immutable values outside Unit suspension lambdas"
  ) {
    val unitName = Identifier.Name("unit")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaque = app(varTE("f", fnType), int(1), intTpe)
    val body =
      TypedExpr.App(PredefAdd, NonEmptyList.of(opaque, opaque), intTpe, ())
    val lamExpr =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((unitName, Type.UnitType)),
        body,
        ()
      )

    val normalized =
      TypedExprNormalization.normalize(lamExpr).getOrElse(lamExpr)
    normalized match {
      case TypedExpr.Let(
            _,
            bound,
            TypedExpr.AnnotatedLambda(args, _, _),
            RecursionKind.NonRecursive,
            _
          )
          if bound.void === opaque.void &&
            Type.normalize(args.head._2).sameAs(Type.UnitType) =>
        fail(
          s"unexpected shared let hoisted above Unit thunk: ${normalized.reprString}"
        )
      case TypedExpr.AnnotatedLambda(args, lamBody, _) =>
        assert(Type.normalize(args.head._2).sameAs(Type.UnitType))
        assert(countExpr(lamBody, opaque) > 0, normalized.reprString)
      case other =>
        fail(s"expected Unit lambda result, got: ${other.reprString}")
    }
  }

  // a value used twice by an opaque two-argument function, so RingOpt does
  // not rewrite the use
  private val opaqueFn2: TypedExpr[Unit] =
    varTE("g", Type.Fun(NonEmptyList.of(intTpe, intTpe), intTpe))

  private def useTwice(
      left: TypedExpr[Unit],
      right: TypedExpr[Unit]
  ): TypedExpr[Unit] =
    TypedExpr.App(opaqueFn2, NonEmptyList.of(left, right), intTpe, ())

  test("normalization does not share a value used by only some branches") {
    // binding opaque above the match would evaluate it on the last branch,
    // which never did
    val opaque = app(
      varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)),
      int(1),
      intTpe
    )
    val expr = TypedExpr.Match(
      varTE("x", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), useTwice(opaque, int(1))),
        branch(Pattern.Literal(Lit.fromInt(1)), useTwice(opaque, int(2))),
        branch(Pattern.WildCard, int(7))
      ),
      ()
    )
    val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
    norm match {
      case TypedExpr.Match(_, branches, _) =>
        assertEquals(branches.length, 3, norm.reprString)
        assertEquals(countLet(norm), 0, norm.reprString)
        assertEquals(countExpr(norm, opaque), 2, norm.reprString)
      case other =>
        fail(s"expected the match to stay outermost, got: ${other.reprString}")
    }
  }

  test(
    "normalization does not share values whose Float64 literals differ in bits"
  ) {
    // eq_Float64 says 0.0 equals -0.0 and that any two NaNs are equal, but
    // divf(1.0, -0.0) is -∞ and float64_bits_to_Int sees a NaN's payload,
    // so f(0.0) can't stand in for f(-0.0)
    val f = varTE("f", Type.Fun(NonEmptyList.one(Type.Float64Type), intTpe))
    def callF(lit: Lit.Float64): TypedExpr[Unit] =
      app(f, TypedExpr.Literal(lit, Type.Float64Type, ()), intTpe)

    val pairs = List(
      (Lit.Float64.fromDouble(0.0), Lit.Float64.fromDouble(-0.0)),
      (
        Lit.Float64.fromDouble(Double.NaN),
        Lit.Float64.fromRawLongBits(0x7ff0000000000001L)
      )
    )
    pairs.foreach { case (left, right) =>
      val expr = useTwice(callF(left), callF(right))
      val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
      assertEquals(countLet(norm), 0, norm.reprString)
      assertEquals(countExpr(norm, callF(left)), 1, norm.reprString)
      assertEquals(countExpr(norm, callF(right)), 1, norm.reprString)
    }
  }

  test("normalization shares a value inside the one branch that uses it") {
    val opaque = app(
      varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)),
      int(1),
      intTpe
    )
    val expr = TypedExpr.Match(
      varTE("x", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), useTwice(opaque, opaque)),
        branch(Pattern.WildCard, int(7))
      ),
      ()
    )
    val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
    norm match {
      case TypedExpr.Match(_, branches, _) =>
        branches.head.expr match {
          case TypedExpr.Let(_, bound, _, RecursionKind.NonRecursive, _) =>
            assertEquals(bound.void, opaque.void)
          case other =>
            fail(
              s"expected a let in the first branch, got: ${other.reprString}"
            )
        }
        assertEquals(countExpr(norm, opaque), 1, norm.reprString)
      case other =>
        fail(s"expected the match to stay outermost, got: ${other.reprString}")
    }
  }

  test("normalization shares a value inside a lambda body, not above it") {
    // opaque reads nothing the lambda binds, but the body runs only when the
    // lambda is called, so binding opaque outside would run it without a call
    val opaque = app(
      varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)),
      int(1),
      intTpe
    )
    val lamExpr = lam("y", intTpe, useTwice(opaque, opaque))
    val norm = TypedExprNormalization.normalize(lamExpr).getOrElse(lamExpr)
    norm match {
      case TypedExpr.AnnotatedLambda(
            _,
            TypedExpr.Let(_, bound, _, RecursionKind.NonRecursive, _),
            _
          ) =>
        assertEquals(bound.void, opaque.void)
        assertEquals(countExpr(norm, opaque), 1, norm.reprString)
      case other =>
        fail(s"expected a let inside the lambda, got: ${other.reprString}")
    }
  }

  test(
    "normalization shares a value that reads a lambda argument in its body"
  ) {
    val yVar = varTE("y", intTpe)
    val opaque =
      app(varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)), yVar, intTpe)
    val lamExpr = lam("y", intTpe, useTwice(opaque, opaque))
    val norm = TypedExprNormalization.normalize(lamExpr).getOrElse(lamExpr)
    norm match {
      case TypedExpr.AnnotatedLambda(
            _,
            TypedExpr.Let(_, bound, _, RecursionKind.NonRecursive, _),
            _
          ) =>
        assertEquals(bound.void, opaque.void)
      case other =>
        fail(s"expected a let inside the lambda, got: ${other.reprString}")
    }
  }

  test("normalization shares a value that every branch uses above the match") {
    // each branch evaluates opaque, so the match always does
    val opaque = app(
      varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)),
      int(1),
      intTpe
    )
    val expr = TypedExpr.Match(
      varTE("x", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), useTwice(opaque, int(1))),
        branch(Pattern.WildCard, useTwice(int(2), opaque))
      ),
      ()
    )
    val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
    norm match {
      case TypedExpr.Let(
            _,
            bound,
            TypedExpr.Match(_, _, _),
            RecursionKind.NonRecursive,
            _
          ) =>
        assertEquals(bound.void, opaque.void)
        assertEquals(countExpr(norm, opaque), 1, norm.reprString)
      case other =>
        fail(s"expected a let above the match, got: ${other.reprString}")
    }
  }

  test(
    "normalization does not count a guard's values as evaluated by every branch"
  ) {
    // opaque is in the first branch's guard and the second branch's body.
    // When x is 5 neither runs: the guard runs only when its pattern
    // matches. So opaque must stay below the match.
    val opaque = app(
      varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)),
      int(1),
      intTpe
    )
    val guard = eqIntExpr(opaque, int(3))
    val expr = TypedExpr.Match(
      varTE("x", intTpe),
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), Some(guard), int(1))(
          using Region.empty
        ),
        branch(Pattern.Literal(Lit.fromInt(1)), useTwice(opaque, int(2))),
        branch(Pattern.WildCard, int(3))
      ),
      ()
    )
    val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
    norm match {
      case TypedExpr.Match(_, _, _) =>
        assertEquals(countLet(norm), 0, norm.reprString)
        assertEquals(countExpr(norm, opaque), 2, norm.reprString)
      case other =>
        fail(s"expected the match to stay outermost, got: ${other.reprString}")
    }
  }

  test("normalization counts a guard's values as evaluated by its branch") {
    // the first branch's body runs only after its guard evaluated opaque,
    // and the second branch's body evaluates it, so every way through the
    // match evaluates opaque: when x is 0 the guard runs either way
    val opaque = app(
      varTE("f", Type.Fun(NonEmptyList.one(intTpe), intTpe)),
      int(1),
      intTpe
    )
    val guard = eqIntExpr(opaque, int(3))
    val expr = TypedExpr.Match(
      varTE("x", intTpe),
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.Literal(Lit.fromInt(0)), Some(guard), int(1))(
          using Region.empty
        ),
        branch(Pattern.WildCard, useTwice(opaque, int(2)))
      ),
      ()
    )
    val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
    norm match {
      case TypedExpr.Let(
            _,
            bound,
            TypedExpr.Match(_, _, _),
            RecursionKind.NonRecursive,
            _
          ) =>
        assertEquals(bound.void, opaque.void)
        assertEquals(countExpr(norm, opaque), 1, norm.reprString)
      case other =>
        fail(s"expected a let above the match, got: ${other.reprString}")
    }
  }

  // the number of applications of the function named fn in te, Local or
  // Global
  private def appsOf[A](te: TypedExpr[A], fn: String): Int =
    count(te) {
      case TypedExpr.App(TypedExpr.Local(Identifier.Name(n), _, _), _, _, _) =>
        n == fn
      case TypedExpr.App(
            TypedExpr.Global(_, Identifier.Name(n), _, _),
            _,
            _,
            _
          ) =>
        n == fn
    }

  test("normalization shares a value at the start of a loop body") {
    // g(n) reads the loop variable, so it cannot leave the loop, but every
    // branch of the body uses it, so each iteration computes it once
    checkLast("""
external def g(x: Int) -> Int
external def h(a: Int, b: Int) -> Int

def f(n: Int, acc: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 0) matches GT: f(n.sub(1), h(g(n), acc))
    case _: h(g(n), acc)
""") { te =>
      assertEquals(appsOf(te, "g"), 1, te.reprString)
      val loopBodyLets = count(te) {
        case TypedExpr.Loop(
              _,
              TypedExpr.Let(_, rhs, _, RecursionKind.NonRecursive, _),
              _
            ) =>
          appsOf(rhs, "g") == 1
      }
      assertEquals(loopBodyLets, 1, te.reprString)
    }
  }

  test("normalization shares a value in the body of a recursive let") {
    // go(a) reads go, which is bound by the recursive let, so only the
    // let's body can bind it; g(x) reads nothing the let binds and goes to
    // the start of f
    checkLast("""
external def g(x: Int) -> Int
external def h(a: Int, b: Int) -> Int

def f(x: Int) -> Int:
  def go(n: Int) -> Int:
    recur n:
      case _ if cmp_Int(n, 0) matches GT: go(n.sub(1)).add(1)
      case _: 0
  h(go(g(x)), go(g(x)))
""") { te =>
      val recLets = count(te) {
        case TypedExpr.Let(_, _, _, RecursionKind.Recursive, _) => true
      }
      assertEquals(recLets, 1, te.reprString)
      assertEquals(appsOf(te, "g"), 1, te.reprString)
      // the self-call inside go and the one shared call in the body
      assertEquals(appsOf(te, "go"), 2, te.reprString)
    }
  }

  test("normalization shares a value that reads a let in the let's body") {
    // k(z) reads z, so it can only be bound after z is
    checkLast("""
external def g(x: Int) -> Int
external def h(a: Int, b: Int) -> Int
external def k(x: Int) -> Int

def f(x: Int) -> Int:
  y = g(x)
  z = h(y, y)
  h(k(z), k(z))
""") { te =>
      assertEquals(appsOf(te, "k"), 1, te.reprString)
    }
  }

  test("normalization shares a value inside the guard that uses it") {
    // g(a) reads the pattern's a, so only the guard can bind it. The
    // second branch keeps normalization from turning the guard into a
    // match inside the first branch.
    checkLast("""
external def g(x: Int) -> Int
external def p(a: Int, b: Int) -> Bool

def f(xs: List[Int]) -> Int:
  match xs:
    case [a, *_] if p(g(a), g(a)): a
    case [_, b, *_]: b
    case _: 0
""") { te =>
      assertEquals(appsOf(te, "g"), 1, te.reprString)
      te match {
        case TypedExpr.AnnotatedLambda(_, TypedExpr.Match(_, branches, _), _) =>
          val guardLets =
            branches.toList.flatMap(_.guardExprIterator.toList).count {
              case TypedExpr.Let(_, _, _, RecursionKind.NonRecursive, _) => true
              case _ => false
            }
          assertEquals(guardLets, 1, te.reprString)
        case other =>
          fail(s"expected a lambda around the match, got: ${other.reprString}")
      }
    }
  }

  test("normalization binds a shared value's shared parts first") {
    // inner is shared on its own (once outside outer) and inside the
    // shared outer, so it must be bound before outer and outer's binding
    // must use it: inner then runs once
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val inner = app(varTE("f", fnType), int(1), intTpe)
    def check(outer: TypedExpr[Unit]): Unit = {
      val fn3 = varTE(
        "g3",
        Type.Fun(NonEmptyList.of(outer.getType, outer.getType, intTpe), intTpe)
      )
      val expr =
        TypedExpr.App(fn3, NonEmptyList.of(outer, outer, inner), intTpe, ())
      val norm = TypedExprNormalization.normalize(expr).getOrElse(expr)
      // one let for each, and outer's uses inner's name
      assertEquals(countLet(norm), 2, norm.reprString)
      assertEquals(countExpr(norm, inner), 1, norm.reprString)
    }

    check(app(varTE("m", fnType), inner, intTpe))
    // packing inner into an existential keeps the Annotation through
    // normalization, and TypedExpr.size does not count Annotation nodes,
    // so outer and inner have the same size: the order to bind them must
    // not depend on it
    val b = Type.Var.Bound("b")
    val packed = Type.exists(List((b, Kind.Type)), Type.TyVar(b))
    check(
      TypedExpr.Annotation(
        inner,
        packed,
        TypedExpr.SubtypeEvidence(
          SubtypeProof.Derivation
            .ExistsRight(NonEmptyList.one(intTpe), SubtypeProof.Derivation.Same)
        )
      )
    )
  }

  test("normalization never shares a recursive call outside its definition") {
    // f(0) appears twice but must not be bound outside f, where f is not
    // yet defined, nor moved to the start of f, where it would run on
    // every call
    checkLast("""
def f(n: Int) -> Int:
  recur n:
    case 2: f(0).add(1)
    case 1: f(0).add(2)
    case _: 7
""") { te =>
      te match {
        case TypedExpr.AnnotatedLambda(_, body, _) =>
          assertEquals(countLet(te), 0, te.reprString)
          assert(
            body match {
              case TypedExpr.Match(_, _, _) => true; case _ => false
            },
            te.reprString
          )
        case other =>
          fail(s"expected f to stay a lambda, got: ${other.reprString}")
      }
    }

    // nor when one branch makes the same call twice
    checkLast("""
def g(n: Int) -> Int:
  recur n:
    case 1: g(0).add(g(0))
    case _: 0
""") { te =>
      assertEquals(countLet(te), 0, te.reprString)
    }
  }

  test("normalization does not move work out of an untaken branch") {
    // count(...) twice in the True branch is shared inside it, so f(False)
    // never runs the loop
    checkLast("""
def count(n: Int, acc: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 0) matches GT: count(n.sub(1), acc.add(1))
    case _: acc
def f(b: Bool) -> Int:
  if b: count(1000000000000, 0).add(count(1000000000000, 0))
  else: 0
""") { te =>
      te match {
        case TypedExpr.AnnotatedLambda(_, TypedExpr.Match(_, branches, _), _) =>
          assertEquals(branches.length, 2, te.reprString)
          val trueBranch = branches.find(_.pattern match {
            case Pattern
                  .PositionalStruct((_, Identifier.Constructor("True")), _) =>
              true
            case _ => false
          })
          trueBranch match {
            case Some(b) =>
              assert(
                b.expr match {
                  case TypedExpr.Let(_, _, _, _, _) => true; case _ => false
                },
                te.reprString
              )
            case None =>
              fail(s"expected a True branch: ${te.reprString}")
          }
        case other =>
          fail(
            s"expected f to be a lambda around the match, got: ${other.reprString}"
          )
      }
    }
  }

  test(
    "normalization keeps lambda-match shape when branch guards depend on lambda args"
  ) {
    val xName = Identifier.Name("x")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val unaryInt = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val opaqueApp = app(varTE("opaque", unaryInt), int(1), intTpe)
    val guardExpr = TypedExpr.App(
      PredefEqInt,
      NonEmptyList.of(xVar, int(0)),
      boolTpe,
      ()
    )
    val body = TypedExpr.Match(
      TypedExpr.Annotation(opaqueApp, intTpe, TypedExpr.SubtypeEvidence.same),
      NonEmptyList.one(
        TypedExpr.Branch(Pattern.WildCard, Some(guardExpr), int(1))
      ),
      ()
    )
    val lamExpr =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), body, ())

    TypedExprNormalization.normalize(lamExpr) match {
      case Some(
            TypedExpr.AnnotatedLambda(_, TypedExpr.Match(_, branches, _), _)
          ) =>
        assertEquals(branches.length, 1)
        assert(branches.head.guard.nonEmpty)
      case other =>
        fail(s"expected lambda preserving guarded match, got: $other")
    }
  }

  test(
    "normalization rewrites lambda guarded matches when lifting is blocked"
  ) {
    val xName = Identifier.Name("x")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val guardExpr = TypedExpr.App(
      PredefEqInt,
      NonEmptyList.of(xVar, int(0)),
      boolTpe,
      ()
    )
    val body = TypedExpr.Match(
      int(1),
      NonEmptyList.of(
        TypedExpr.Branch(Pattern.WildCard, Some(guardExpr), int(1)),
        TypedExpr.Branch(Pattern.WildCard, None, int(2))
      ),
      ()
    )
    val lamExpr =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), body, ())

    TypedExprNormalization.normalize(lamExpr) match {
      case Some(
            TypedExpr.AnnotatedLambda(_, TypedExpr.Match(_, branches, _), _)
          ) =>
        assertEquals(branches.length, 2)
        assert(branches.forall(_.guard.isEmpty))
      case other =>
        fail(
          s"expected normalized lambda with unguarded match branches, got: $other"
        )
    }
  }

  test("normalization can evaluate guarded constructor matches to constants") {
    val normalized = Par.withEC {
      var out: Option[TypedExpr[Unit]] = None
      TestUtils.testInferred(
        List("""
package Test

main = match Some(1):
  case Some(v) if v matches 0: 0
  case Some(v) if v matches 1: 7
  case Some(v): v
  case None: -1
"""),
        "Test",
        { (pm, mainPack) =>
          val pack = pm.toMap(mainPack)
          val mainExpr = pack.lets.find(_._1 == Identifier.Name("main")) match {
            case Some((_, _, te)) => te
            case None             =>
              fail(s"missing let main in ${pack.lets.map(_._1)}")
          }
          // removing the Some patterns needs the type of Some's field
          out = Some(
            TypedExprNormalization
              .normalize(mainExpr, PackageMap.predefCompiled.types)
              .getOrElse(mainExpr)
              .void
          )
        }
      )
      out.getOrElse(fail("failed to infer normalized expression for main"))
    }

    normalized match {
      case TypedExpr.Literal(lit, _, _) =>
        assertEquals(lit, Lit.fromInt(7))
      case other =>
        fail(s"expected normalized literal, got: ${other.repr}")
    }
  }

  test("normalization can inline a tail-recursive function via Loop") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())

    val fBody = TypedExpr.Match(
      xVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, app(fVar, int(0), intTpe))
      ),
      ()
    )
    val fDef =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), fBody, ())
    val useOnce =
      lam("g", fnType, app(varTE("g", fnType), int(1), intTpe))
    val root = letrec("f", fDef, app(useOnce, fVar, intTpe))

    val norm = lowerAndNormalize(root)
    assert(hasLoop(norm), norm.reprString)
    assertEquals(hasRecursiveLet(norm), false)
    assertEquals(TypedExpr.allVarsSet(norm :: Nil).contains(fName), false)
  }

  test("normalization does not lower recursive lets to loop/recur") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())

    val fBody = TypedExpr.Match(
      xVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, app(fVar, int(0), intTpe))
      ),
      ()
    )
    val fDef =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), fBody, ())
    val root = letrec("f", fDef, fVar)

    val normalizedOnly = TypedExprNormalization.normalize(root).getOrElse(root)
    assertEquals(hasLoop(normalizedOnly), false, normalizedOnly.reprString)

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
  }

  test("loop/recur lowering keeps non-tail self-calls and lowers tail ones") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())

    val tailSelfCall = app(fVar, int(0), intTpe)
    val nonTailSelfCall = app(fVar, int(1), intTpe)
    val withNonTail = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(int(1), nonTailSelfCall),
      intTpe,
      ()
    )
    val fBody = TypedExpr.Match(
      xVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), tailSelfCall),
        branch(Pattern.WildCard, withNonTail)
      ),
      ()
    )
    val fDef =
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), fBody, ())
    val root = letrec("f", fDef, fVar)

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)

    def hasRecur(te: TypedExpr[Unit]): Boolean =
      te match {
        case TypedExpr.Recur(_, _, _) =>
          true
        case TypedExpr.Generic(_, in) =>
          hasRecur(in)
        case TypedExpr.Annotation(in, _, _) =>
          hasRecur(in)
        case TypedExpr.AnnotatedLambda(_, in, _) =>
          hasRecur(in)
        case TypedExpr.App(fn, args, _, _) =>
          hasRecur(fn) || args.exists(hasRecur)
        case TypedExpr.Let(_, ex, in, _, _) =>
          hasRecur(ex) || hasRecur(in)
        case TypedExpr.Loop(args, body, _) =>
          args.exists { case (_, init) => hasRecur(init) } || hasRecur(body)
        case TypedExpr.Match(arg, branches, _) =>
          hasRecur(arg) || branches.exists { case TypedExpr.Branch(_, g, b) =>
            g.exists(hasRecur) || hasRecur(b)
          }
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          false
      }

    def hasDirectSelfCall(te: TypedExpr[Unit]): Boolean =
      te match {
        case TypedExpr.App(TypedExpr.Local(`fName`, _, _), _, _, _) =>
          true
        case TypedExpr.Generic(_, in) =>
          hasDirectSelfCall(in)
        case TypedExpr.Annotation(in, _, _) =>
          hasDirectSelfCall(in)
        case TypedExpr.AnnotatedLambda(_, in, _) =>
          hasDirectSelfCall(in)
        case TypedExpr.App(fn, args, _, _) =>
          hasDirectSelfCall(fn) || args.exists(hasDirectSelfCall)
        case TypedExpr.Let(_, ex, in, _, _) =>
          hasDirectSelfCall(ex) || hasDirectSelfCall(in)
        case TypedExpr.Loop(args, body, _) =>
          args.exists { case (_, init) => hasDirectSelfCall(init) } ||
          hasDirectSelfCall(body)
        case TypedExpr.Recur(args, _, _) =>
          args.exists(hasDirectSelfCall)
        case TypedExpr.Match(arg, branches, _) =>
          hasDirectSelfCall(arg) || branches.exists {
            case TypedExpr.Branch(_, g, b) =>
              g.exists(hasDirectSelfCall) || hasDirectSelfCall(b)
          }
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          false
      }

    assert(hasRecur(lowered), lowered.reprString)
    assert(hasDirectSelfCall(lowered), lowered.reprString)
    assert(hasRecursiveLet(lowered), lowered.reprString)
  }

  test("loop/recur lowering skips recursive lets without tail self-calls") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())

    val onlyNonTail = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(int(1), app(fVar, xVar, intTpe)),
      intTpe,
      ()
    )
    val fDef =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((xName, intTpe)),
        onlyNonTail,
        ()
      )
    val root = letrec("f", fDef, fVar)

    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test("loop/recur lowering handles monomorphic recursive defs with wrappers") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val a = Type.Var.Bound("a")
    val aTy = Type.TyVar(a)
    val fnType = Type.Fun(NonEmptyList.one(aTy), aTy)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, aTy, ())

    val lam =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((xName, aTy)),
        app(fVar, xVar, aTy),
        ()
      )
    val ann = TypedExpr.Annotation(lam, fnType, TypedExpr.SubtypeEvidence.same)
    val polyDef = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      ann
    )
    val root = TypedExpr.Let(
      fName,
      polyDef,
      TypedExpr.Literal(Lit.fromInt(0), intTpe, ()),
      RecursionKind.Recursive,
      ()
    )

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    TestUtils.assertValid(lowered)
  }

  test(
    "loop/recur lowering rewrites grouped recursive calls with changing prefix args"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())

    def groupedCall(prefix: TypedExpr[Unit], inner: TypedExpr[Unit]) =
      TypedExpr.App(
        TypedExpr.App(fVar, NonEmptyList.one(prefix), innerFnType, ()),
        NonEmptyList.one(inner),
        intTpe,
        ()
      )

    val recurse = groupedCall(
      TypedExpr.App(PredefAdd, NonEmptyList.of(fnVar, int(1)), intTpe, ()),
      yVar
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, recurse)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering preserves MatchGuard branches during grouped rewrites"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val guardName = Identifier.Name("guarded")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    def groupedCall(prefix: TypedExpr[Unit], inner: TypedExpr[Unit]) =
      TypedExpr.App(
        TypedExpr.App(fVar, NonEmptyList.one(prefix), innerFnType, ()),
        NonEmptyList.one(inner),
        intTpe,
        ()
      )

    val recurse =
      groupedCall(
        TypedExpr.App(PredefAdd, NonEmptyList.of(fnVar, int(1)), intTpe, ()),
        yVar
      )
    val guardedBranch = TypedExpr.Branch.fromGuardNode(
      Pattern.WildCard,
      Some(
        TypedExpr.MatchGuard(
          yVar,
          Pattern.Var(guardName): Pattern[(PackageName, Constructor), Type],
          None
        )(using Region.empty)
      ),
      recurse
    )(using Region.empty)
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        guardedBranch
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assert(hasMatchGuard(lowered), lowered.reprString)
  }

  test("issue 2764: grouped tail calls lower to a loop over all arguments") {
    val (lowered, normalized) = inferLoweredAndNormalizedExpr(
      """
      def eq_List(fn: (a, a) -> Bool)(a: List[a], b: List[a]) -> Bool:
        loop (a, b):
          case ([ah, *at], [bh, *bt]) if fn(ah, bh): eq_List(fn)(at, bt)
          case ([], []): True
          else: False
      """,
      "eq_List"
    )

    assertEquals(
      count(lowered) { case TypedExpr.Loop(args, _, _) => args.length == 3 },
      1,
      lowered.reprString
    )
    assertEquals(
      count(lowered) { case TypedExpr.Recur(args, _, _) => args.length == 3 },
      1,
      lowered.reprString
    )
    val name = Identifier.Name("eq_List")
    List(lowered, normalized).foreach { expr =>
      TestUtils.assertValid(expr)
      assertEquals(SelfCallKind(name, expr), SelfCallKind.NoCall)
      assertEquals(
        SelfCallKind.afterLoopRecurLowering(name, expr),
        SelfCallKind.TailCall,
        expr.reprString
      )
    }
  }

  test("issue 2764: only a flat helper is limited by function arity") {
    val names = (0 until Type.FnType.MaxSize).map(i => s"x$i")
    val params = names.map(n => s"$n: Int").mkString(", ")
    val args = names.mkString(", ")
    def lower(kind: String, after: String) =
      inferLoweredAndNormalizedExpr(
        s"""
        def go($params)(xs: List[Int]) -> Int:
          $kind xs:
            case []: x0
            case [_, *tail]: go($args)(tail)$after
        """,
        "go"
      )._1

    val tail = lower("loop", "")
    TestUtils.assertValid(tail)
    assertEquals(
      count(tail) { case TypedExpr.Loop(slots, _, _) =>
        slots.length == names.length + 1
      },
      1
    )

    val nonTail = lower("recur", ".add(1)")
    TestUtils.assertValid(nonTail)
    assertEquals(
      SelfCallKind(Identifier.Name("go"), nonTail),
      SelfCallKind.NonTailCall
    )
  }

  test("issue 2764: an independent nested loop keeps its own recur target") {
    val (lowered, normalized) = inferLoweredAndNormalizedExpr(
      """
      def total(acc: Int)(xss: List[List[Int]]) -> Int:
        def sum(xs: List[Int], a: Int) -> Int:
          loop xs:
            case []: a
            case [h, *t]: sum(t, a.add(h))

        loop xss:
          case []: acc
          case [h, *t]: total(sum(h, acc))(t)
      """,
      "total"
    )
    TestUtils.assertValid(lowered)
    TestUtils.assertValid(normalized)
    assertEquals(count(lowered) { case TypedExpr.Loop(_, _, _) => true }, 2)
    assertEquals(count(lowered) { case TypedExpr.Recur(_, _, _) => true }, 2)
    assert(lowered.notFree(Identifier.Name("total")), lowered.reprString)
  }

  test("issue 2764: forwarding computed arguments lowers like a direct call") {
    def lower(step: String): TypedExpr[Unit] =
      checkLast(s"""#
def go(xs: List[Int], acc: Int)(item: Int) -> Int:
  loop xs:
    case []: acc.add(item)
    case [h, *tail]: $step
""")(_.void)

    val forwarded = lower("(x -> go(tail, acc.add(item))(x))(h.add(1))")
    assert(hasLoop(forwarded), forwarded.reprString)
    assertEquals(forwarded, lower("go(tail, acc.add(item))(h.add(1))"))
  }

  test("loop/recur lowering handles issue 1727 eta-expanded grouped calls") {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val etaArgName = Identifier.Name("eta")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val etaArgVar = TypedExpr.Local(etaArgName, intTpe, ())

    val etaBodyCall = TypedExpr.App(
      TypedExpr.App(
        fVar,
        NonEmptyList.one(fnVar),
        innerFnType,
        ()
      ),
      NonEmptyList.one(etaArgVar),
      intTpe,
      ()
    )
    val etaCall = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((etaArgName, intTpe)),
        etaBodyCall,
        ()
      ),
      NonEmptyList.one(
        TypedExpr.App(
          PredefSub,
          NonEmptyList.of(yVar, int(1)),
          intTpe,
          ()
        )
      ),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, etaCall)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test("loop/recur lowering handles monomorphic grouped recursive defs") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val a = Type.Var.Bound("a")
    val aTy = Type.TyVar(a)

    val innerFnType = Type.Fun(NonEmptyList.one(aTy), aTy)
    val fType = Type.Fun(NonEmptyList.one(aTy), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, aTy, ())
    val yVar = TypedExpr.Local(yName, aTy, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(xVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      aTy,
      ()
    )

    val monoShape = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, aTy)),
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((yName, aTy)),
        groupedSelf,
        ()
      ),
      ()
    )
    val polyDef = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      TypedExpr.Annotation(monoShape, fType, TypedExpr.SubtypeEvidence.same)
    )
    val root = TypedExpr.Let(
      fName,
      polyDef,
      TypedExpr.Literal(Lit.fromInt(0), intTpe, ()),
      RecursionKind.Recursive,
      ()
    )

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
    TestUtils.assertValid(lowered)
  }

  test(
    "issue 2764: a let between groups must not capture a changing parameter"
  ) {
    // f(0)(1) returns 1. Hoisting saved = x out of the loop would return 0.
    val inner = Type.Fun(intTpe, intTpe)
    val f = varTE("f", Type.Fun(intTpe, inner))
    val body = TypedExpr.Match(
      varTE("y", intTpe),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), varTE("saved", intTpe)),
        branch(Pattern.WildCard, app(app(f, int(1), inner), int(0), intTpe))
      ),
      ()
    )
    val rhs =
      lam("x", intTpe, let("saved", varTE("x", intTpe), lam("y", intTpe, body)))
    val root = letrec("f", rhs, app(app(f, int(0), inner), int(1), intTpe))
    TestUtils.assertValid(root)
    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test("issue 2764: a computed invariant can stay between parameter groups") {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val tmpName = Identifier.Name("tmp")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())

    val recurse = TypedExpr.App(
      TypedExpr.App(
        fVar,
        NonEmptyList.one(fnVar),
        innerFnType,
        ()
      ),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val innerBody = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(
          Pattern.Literal(Lit.fromInt(0)),
          TypedExpr.Local(tmpName, intTpe, ())
        ),
        branch(Pattern.WildCard, recurse)
      ),
      ()
    )
    val innerLam =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((yName, intTpe)),
        innerBody,
        ()
      )
    val invariant =
      TypedExpr.App(PredefAdd, NonEmptyList.of(int(1), int(1)), intTpe, ())
    val withLetBetween =
      TypedExpr.Let(
        tmpName,
        invariant,
        innerLam,
        RecursionKind.NonRecursive,
        ()
      )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      withLetBetween,
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering rewrites non-tail grouped calls without loop/recur lowering"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(fnVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val nonTail = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(int(1), groupedSelf),
      intTpe,
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), nonTail, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assertEquals(hasLoop(lowered), false, lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
    TestUtils.assertValid(lowered)
  }

  test("loop/recur lowering skips grouped rewrite for partial grouped calls") {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val partialName = Identifier.Name("partial")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())

    val partialSelf =
      TypedExpr.App(fVar, NonEmptyList.one(fnVar), innerFnType, ())
    val innerBody =
      TypedExpr.Let(
        partialName,
        partialSelf,
        int(0),
        RecursionKind.NonRecursive,
        ()
      )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr
        .AnnotatedLambda(NonEmptyList.one((yName, intTpe)), innerBody, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test("loop/recur lowering skips grouped rewrite when group binders collide") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(int(1)), innerFnType, ()),
      NonEmptyList.one(xVar),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      xVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, groupedSelf)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test(
    "loop/recur lowering skips grouped rewrite when loop/recur already appear"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val zName = Identifier.Name("z")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())

    val loopBody = TypedExpr.Loop(
      NonEmptyList.one((zName, int(0))),
      TypedExpr.Recur(NonEmptyList.one(int(1)), intTpe, ()),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr
        .AnnotatedLambda(NonEmptyList.one((yName, intTpe)), loopBody, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test(
    "loop/recur lowering supports grouped wrappers and wrapped grouped self heads"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val a = Type.Var.Bound("a")
    val q = TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type)))

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val wrappedHead = TypedExpr.Generic(
      q,
      TypedExpr.Annotation(fVar, fType, TypedExpr.SubtypeEvidence.same)
    )
    val groupedSelf = TypedExpr.App(
      TypedExpr.App(wrappedHead, NonEmptyList.one(xVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val innerBody = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, groupedSelf)
      ),
      ()
    )
    val innerLam =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((yName, intTpe)),
        innerBody,
        ()
      )
    val wrappedInner = TypedExpr.Generic(
      q,
      TypedExpr.Annotation(
        innerLam,
        innerFnType,
        TypedExpr.SubtypeEvidence.same
      )
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      wrappedInner,
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering traverses grouped terminal wrappers, lambdas, and app fallbacks"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val lamArgName = Identifier.Name("z")
    val a = Type.Var.Bound("a")
    val q = TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type)))

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val lamArgVar = TypedExpr.Local(lamArgName, intTpe, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(xVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val genericSelf = TypedExpr.Generic(q, groupedSelf)
    val annotationSelf =
      TypedExpr.Annotation(groupedSelf, intTpe, TypedExpr.SubtypeEvidence.same)

    val lambdaApp = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((lamArgName, intTpe)),
        lamArgVar,
        ()
      ),
      NonEmptyList.one(int(7)),
      intTpe,
      ()
    )
    val fallbackApp = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(int(1), int(2)),
      intTpe,
      ()
    )

    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), genericSelf),
        branch(Pattern.Literal(Lit.fromInt(1)), annotationSelf),
        branch(Pattern.Literal(Lit.fromInt(2)), lambdaApp),
        branch(Pattern.WildCard, fallbackApp)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering handles unchanged grouped generic and annotation branches"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val a = Type.Var.Bound("a")
    val q = TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type)))

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(xVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val unchangedGeneric = TypedExpr.Generic(q, int(0))
    val unchangedAnnotation =
      TypedExpr.Annotation(int(1), intTpe, TypedExpr.SubtypeEvidence.same)
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), unchangedGeneric),
        branch(Pattern.Literal(Lit.fromInt(1)), unchangedAnnotation),
        branch(Pattern.WildCard, groupedSelf)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering traverses unchanged grouped matches inside let bindings"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val wName = Identifier.Name("w")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(xVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val unchangedMatch = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, int(1))
      ),
      ()
    )
    val body = TypedExpr.Let(
      wName,
      unchangedMatch,
      groupedSelf,
      RecursionKind.NonRecursive,
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowerAll traverses grouped recursive top-level definitions"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(xVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, groupedSelf)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )

    val lowered = TypedExprLoopRecurLowering.lowerAll(
      List((fName, RecursionKind.Recursive, expr))
    )
    assertEquals(lowered.length, 1)
    val loweredExpr = lowered.head._3
    assert(hasLoop(loweredExpr), loweredExpr.reprString)
    assertEquals(SelfCallKind(fName, loweredExpr), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering skips eta-expanded grouped calls with no inner groups"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val etaArgName = Identifier.Name("eta")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val etaCall = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((etaArgName, intTpe)),
        TypedExpr.Local(fName, intTpe, ()),
        ()
      ),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, etaCall)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test(
    "loop/recur lowering still rewrites nested grouped calls when eta-expanded final args are non-local"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val etaArgName = Identifier.Name("eta")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val etaBody = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(fnVar), innerFnType, ()),
      NonEmptyList.one(int(1)),
      intTpe,
      ()
    )
    val etaCall = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((etaArgName, intTpe)),
        etaBody,
        ()
      ),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, etaCall)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
    TestUtils.assertValid(lowered)
  }

  test(
    "loop/recur lowering still rewrites nested grouped calls when eta-expanded outer arity mismatches"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val etaArgName = Identifier.Name("eta")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val etaBodyCall = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(fnVar), innerFnType, ()),
      NonEmptyList.one(TypedExpr.Local(etaArgName, intTpe, ())),
      intTpe,
      ()
    )
    val etaCall = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((etaArgName, intTpe)),
        etaBodyCall,
        ()
      ),
      NonEmptyList.of(yVar, int(1)),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, etaCall)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
    TestUtils.assertValid(lowered)
  }

  test(
    "loop/recur lowering rewrites non-tail eta-expanded grouped calls without loop/recur lowering"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val etaArgName = Identifier.Name("eta")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val etaArgVar = TypedExpr.Local(etaArgName, intTpe, ())

    val etaBodyCall = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(fnVar), innerFnType, ()),
      NonEmptyList.one(etaArgVar),
      intTpe,
      ()
    )
    val etaCall = TypedExpr.App(
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((etaArgName, intTpe)),
        etaBodyCall,
        ()
      ),
      NonEmptyList.one(
        TypedExpr.App(PredefSub, NonEmptyList.of(yVar, int(1)), intTpe, ())
      ),
      intTpe,
      ()
    )
    val nonTail = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(int(1), etaCall),
      intTpe,
      ()
    )
    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, nonTail)
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assertEquals(hasLoop(lowered), false, lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
    TestUtils.assertValid(lowered)
  }

  test(
    "loop/recur lowering handles grouped let branch shadowing combinations"
  ) {
    val fName = Identifier.Name("f")
    val fnArgName = Identifier.Name("fn")
    val yName = Identifier.Name("y")
    val wName = Identifier.Name("w")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val fnVar = TypedExpr.Local(fnArgName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val groupedSelf = TypedExpr.App(
      TypedExpr.App(fVar, NonEmptyList.one(fnVar), innerFnType, ()),
      NonEmptyList.one(yVar),
      intTpe,
      ()
    )

    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(
          Pattern.Literal(Lit.fromInt(0)),
          TypedExpr.Let(
            fName,
            int(1),
            int(2),
            RecursionKind.Recursive,
            ()
          )
        ),
        branch(
          Pattern.Literal(Lit.fromInt(1)),
          TypedExpr.Let(
            fName,
            int(3),
            int(4),
            RecursionKind.NonRecursive,
            ()
          )
        ),
        branch(
          Pattern.WildCard,
          TypedExpr.Let(
            wName,
            int(5),
            groupedSelf,
            RecursionKind.NonRecursive,
            ()
          )
        )
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((fnArgName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assertEquals(SelfCallKind(fName, lowered), SelfCallKind.NoCall)
  }

  test(
    "loop/recur lowering skips grouped rewrite on bare grouped self references"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")

    val innerFnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fType = Type.Fun(NonEmptyList.one(intTpe), innerFnType)
    val fVar = TypedExpr.Local(fName, fType, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val body = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), int(0)),
        branch(Pattern.WildCard, TypedExpr.Local(fName, intTpe, ()))
      ),
      ()
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((xName, intTpe)),
      TypedExpr.AnnotatedLambda(NonEmptyList.one((yName, intTpe)), body, ()),
      ()
    )
    val root = TypedExpr.Let(fName, expr, fVar, RecursionKind.Recursive, ())

    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test(
    "loop/recur lowering handles shadowing, guards, and explicit loop/recur nodes"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val zName = Identifier.Name("z")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val zVar = TypedExpr.Local(zName, intTpe, ())
    val idVar = TypedExpr.Local(Identifier.Name("id"), fnType, ())
    val a = Type.Var.Bound("a")
    val q = TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type)))

    val tailSelf = TypedExpr.App(
      TypedExpr.Generic(q, fVar),
      NonEmptyList.one(xVar),
      intTpe,
      ()
    )

    val nestedUnchanged = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((zName, intTpe)),
      TypedExpr.App(idVar, NonEmptyList.one(zVar), intTpe, ()),
      ()
    )
    val nestedChanged = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((zName, intTpe)),
      TypedExpr.Generic(q, zVar),
      ()
    )

    val shadowRec = TypedExpr.Let(
      fName,
      int(1),
      int(2),
      RecursionKind.Recursive,
      ()
    )
    val shadowNonRec = TypedExpr.Let(
      fName,
      int(3),
      int(4),
      RecursionKind.NonRecursive,
      ()
    )
    val nonShadow = TypedExpr.Let(
      Identifier.Name("w"),
      int(2),
      int(3),
      RecursionKind.NonRecursive,
      ()
    )

    val loopUnchanged = TypedExpr.Loop(
      NonEmptyList.one((fName, int(1))),
      TypedExpr.Recur(NonEmptyList.one(int(2)), intTpe, ()),
      ()
    )
    val loopChanged = TypedExpr.Loop(
      NonEmptyList.one((Identifier.Name("acc"), TypedExpr.Generic(q, int(4)))),
      TypedExpr.Recur(
        NonEmptyList.one(TypedExpr.Generic(q, int(5))),
        intTpe,
        ()
      ),
      ()
    )

    val unchangedMatch = TypedExpr.Match(
      int(1),
      NonEmptyList.one(TypedExpr.Branch(Pattern.WildCard, None, int(1))),
      ()
    )
    val guardedMatch = TypedExpr.Match(
      int(0),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.WildCard,
          Some(bool(true)),
          tailSelf
        ),
        TypedExpr.Branch(Pattern.WildCard, None, nonShadow)
      ),
      ()
    )

    val body =
      TypedExpr.Let(
        Identifier.Name("a"),
        nestedUnchanged,
        TypedExpr.Let(
          Identifier.Name("b"),
          nestedChanged,
          TypedExpr.Let(
            Identifier.Name("c"),
            shadowRec,
            TypedExpr.Let(
              Identifier.Name("d"),
              shadowNonRec,
              TypedExpr.Let(
                Identifier.Name("e"),
                loopUnchanged,
                TypedExpr.Let(
                  Identifier.Name("g"),
                  loopChanged,
                  TypedExpr.Let(
                    Identifier.Name("h"),
                    unchangedMatch,
                    guardedMatch,
                    RecursionKind.NonRecursive,
                    ()
                  ),
                  RecursionKind.NonRecursive,
                  ()
                ),
                RecursionKind.NonRecursive,
                ()
              ),
              RecursionKind.NonRecursive,
              ()
            ),
            RecursionKind.NonRecursive,
            ()
          ),
          RecursionKind.NonRecursive,
          ()
        ),
        RecursionKind.NonRecursive,
        ()
      )

    val fDef = TypedExpr.Generic(
      q,
      TypedExpr.Annotation(
        TypedExpr.AnnotatedLambda(
          NonEmptyList.one((xName, intTpe)),
          body,
          ()
        ),
        fnType,
        TypedExpr.SubtypeEvidence.same
      )
    )
    val root = TypedExpr.Let(fName, fDef, fVar, RecursionKind.Recursive, ())

    def hasRecur(te: TypedExpr[Unit]): Boolean =
      te match {
        case TypedExpr.Recur(_, _, _) =>
          true
        case TypedExpr.Generic(_, in) =>
          hasRecur(in)
        case TypedExpr.Annotation(in, _, _) =>
          hasRecur(in)
        case TypedExpr.AnnotatedLambda(_, in, _) =>
          hasRecur(in)
        case TypedExpr.App(fn, args, _, _) =>
          hasRecur(fn) || args.exists(hasRecur)
        case TypedExpr.Let(_, ex, in, _, _) =>
          hasRecur(ex) || hasRecur(in)
        case TypedExpr.Loop(args, in, _) =>
          args.exists { case (_, init) => hasRecur(init) } || hasRecur(in)
        case TypedExpr.Match(arg, branches, _) =>
          hasRecur(arg) || branches.exists { case TypedExpr.Branch(_, g, b) =>
            g.exists(hasRecur) || hasRecur(b)
          }
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          false
      }

    val lowered = TypedExprLoopRecurLowering.lower(root).getOrElse(root)
    assert(hasLoop(lowered), lowered.reprString)
    assert(hasRecur(lowered), lowered.reprString)
  }

  test("loop/recur lowering skips recursive non-lambda bindings") {
    val root = TypedExpr.Let(
      Identifier.Name("f"),
      int(1),
      int(2),
      RecursionKind.Recursive,
      ()
    )
    assertEquals(TypedExprLoopRecurLowering.lower(root), None)
  }

  test("loop/recur lowering rewrites changed shadow lets and guards") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val fnType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnType, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val a = Type.Var.Bound("a")
    val q = TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type)))

    val shadowRecChanged = TypedExpr.Let(
      fName,
      TypedExpr.Generic(q, int(1)),
      int(2),
      RecursionKind.Recursive,
      ()
    )
    val shadowNonRecChanged = TypedExpr.Let(
      fName,
      TypedExpr.Generic(q, int(3)),
      int(4),
      RecursionKind.NonRecursive,
      ()
    )
    val guarded = TypedExpr.Match(
      int(0),
      NonEmptyList.of(
        TypedExpr.Branch(
          Pattern.WildCard,
          Some(TypedExpr.Generic(q, bool(true))),
          app(fVar, xVar, intTpe)
        ),
        TypedExpr.Branch(Pattern.WildCard, None, int(0))
      ),
      ()
    )
    val body = TypedExpr.Let(
      Identifier.Name("a"),
      shadowRecChanged,
      TypedExpr.Let(
        Identifier.Name("b"),
        shadowNonRecChanged,
        guarded,
        RecursionKind.NonRecursive,
        ()
      ),
      RecursionKind.NonRecursive,
      ()
    )
    val root = TypedExpr.Let(
      fName,
      TypedExpr.AnnotatedLambda(NonEmptyList.one((xName, intTpe)), body, ()),
      fVar,
      RecursionKind.Recursive,
      ()
    )

    val lowered = TypedExprLoopRecurLowering.lower(root)
    assert(lowered.nonEmpty)
    assert(hasLoop(lowered.getOrElse(root)), lowered.get.reprString)
  }

  test("loop/recur lowering traverses app/loop/recur containers") {
    val hName = Identifier.Name("h")
    val uName = Identifier.Name("u")
    val hType = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val hVar = TypedExpr.Local(hName, hType, ())
    val uVar = TypedExpr.Local(uName, intTpe, ())
    val hDef =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((uName, intTpe)),
        app(hVar, uVar, intTpe),
        ()
      )
    val innerRec = TypedExpr.Let(hName, hDef, hVar, RecursionKind.Recursive, ())

    val useTy = Type.Fun(NonEmptyList.one(hType), intTpe)
    val appContainer = TypedExpr.App(
      TypedExpr.Local(Identifier.Name("use"), useTy, ()),
      NonEmptyList.one(innerRec),
      intTpe,
      ()
    )
    assert(TypedExprLoopRecurLowering.lower(appContainer).nonEmpty)

    val unchangedLoop = TypedExpr.Loop(
      NonEmptyList.one((Identifier.Name("x0"), int(1))),
      int(2),
      ()
    )
    assertEquals(TypedExprLoopRecurLowering.lower(unchangedLoop), None)
    val changedLoop = TypedExpr.Loop(
      NonEmptyList.one((Identifier.Name("x1"), innerRec)),
      int(0),
      ()
    )
    assert(TypedExprLoopRecurLowering.lower(changedLoop).nonEmpty)

    val unchangedRecur =
      TypedExpr.Recur(NonEmptyList.one(int(1)), intTpe, ())
    assertEquals(TypedExprLoopRecurLowering.lower(unchangedRecur), None)
    val changedRecur =
      TypedExpr.Recur(NonEmptyList.one(innerRec), intTpe, ())
    assert(TypedExprLoopRecurLowering.lower(changedRecur).nonEmpty)
  }

  test("lowerAll lowers top-level monomorphic generic len recursion") {
    TestUtils.checkPackageMap("""
enum List[a]: EmptyList, NonEmptyList(head: a, tail: List[a])
enum Nat: Z, S(prev: Nat)

def inc(n: Nat) -> Nat: S(n)

def len[a](list: List[a], acc: Nat) -> Nat:
  loop list:
    case EmptyList: acc
    case NonEmptyList(_, tail): len(tail, inc(acc))
    """) { pm =>
      val pack = pm.toMap(TestUtils.testPackage)
      val loweredLets = TypedExprLoopRecurLowering.lowerAll(
        pack.lets.map { case (n, rec, te) => (n, rec, te.void) }
      )
      val (name, _, te) =
        loweredLets.find(_._1 == Identifier.Name("len")).get
      assertEquals(name, Identifier.Name("len"))
      assert(hasLoop(te), te.reprString)
      TestUtils.assertValid(te)
    }
  }

  test("lowerAll skips top-level type-changing polymorphic recursion") {
    TestUtils.checkPackageMap("""
enum Nat: Z, S(prev: Nat)
enum Box[a]: Box(value: a)

def poly[a](n: Nat, x: a) -> Nat:
  loop n:
    case Z: Z
    case S(prev): poly(prev, Box(x))
    """) { pm =>
      val pack = pm.toMap(TestUtils.testPackage)
      val loweredLets = TypedExprLoopRecurLowering.lowerAll(
        pack.lets.map { case (n, rec, te) => (n, rec, te.void) }
      )
      val (name, _, te) =
        loweredLets.find(_._1 == Identifier.Name("poly")).get
      assertEquals(name, Identifier.Name("poly"))
      assertEquals(hasLoop(te), false, te.reprString)
      TestUtils.assertValid(te)
    }
  }

  test("normalization removes Loop when Recur is normalized away") {
    val xName = Identifier.Name("x")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val loopBody = TypedExpr.Match(
      int(0),
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), xVar),
        branch(
          Pattern.WildCard,
          TypedExpr.Recur(NonEmptyList.one(xVar), intTpe, ())
        )
      ),
      ()
    )
    val loopExpr =
      TypedExpr.Loop(NonEmptyList.one((xName, int(1))), loopBody, ())
    assertEquals(TypedExprNormalization.normalize(loopExpr), Some(int(1)))
  }

  test("normalization lifts invariant loop arguments into let bindings") {
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val yPlusOne = TypedExpr.App(
      PredefAdd,
      NonEmptyList.of(yVar, int(1)),
      intTpe,
      ()
    )
    val loopBody = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), xVar),
        branch(
          Pattern.WildCard,
          TypedExpr.Recur(NonEmptyList.of(xVar, yPlusOne), intTpe, ())
        )
      ),
      ()
    )
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.of((xName, int(10)), (yName, int(1))),
      loopBody,
      ()
    )

    val normalized = TypedExprNormalization.normalize(loopExpr)
    val maybeLoop = normalized match {
      case Some(TypedExpr.Loop(loopArgs, normBody, _)) =>
        Some((loopArgs, normBody))
      case Some(
            TypedExpr.Let(
              `xName`,
              _,
              TypedExpr.Loop(loopArgs, normBody, _),
              RecursionKind.NonRecursive,
              _
            )
          ) =>
        Some((loopArgs, normBody))
      case _ =>
        None
    }

    maybeLoop match {
      case Some((loopArgs, normBody)) =>
        assertEquals(loopArgs.toList.map(_._1), List(yName))
        normBody match {
          case TypedExpr.Match(_, branches, _) =>
            val recurArgs = branches.toList.collect {
              case TypedExpr.Branch(_, _, TypedExpr.Recur(args, _, _)) => args
            }
            assertEquals(recurArgs.map(_.length), List(1))
            assert(!recurArgs.exists(_.exists(_.freeVarsDup.contains(xName))))
          case other =>
            fail(s"expected normalized loop body match, got: ${other.repr}")
        }
      case None =>
        fail(s"expected invariant lift into single-arg loop, got: $normalized")
    }
  }

  test("normalization keeps final loop argument even when invariant") {
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val loopBody = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), xVar),
        branch(
          Pattern.WildCard,
          TypedExpr.Recur(NonEmptyList.of(xVar, yVar), intTpe, ())
        )
      ),
      ()
    )
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.of((xName, int(10)), (yName, int(1))),
      loopBody,
      ()
    )

    val normalized = TypedExprNormalization.normalize(loopExpr)
    val maybeLoop = normalized match {
      case Some(TypedExpr.Loop(loopArgs, normBody, _)) =>
        Some((loopArgs, normBody))
      case Some(
            TypedExpr.Let(
              `xName`,
              _,
              TypedExpr.Loop(loopArgs, normBody, _),
              RecursionKind.NonRecursive,
              _
            )
          ) =>
        Some((loopArgs, normBody))
      case _ =>
        None
    }

    maybeLoop match {
      case Some((loopArgs, normBody)) =>
        // Even when every recur argument is invariant, we retain one slot.
        assertEquals(loopArgs.toList.map(_._1), List(yName))
        normBody match {
          case TypedExpr.Match(_, branches, _) =>
            val recurArities = branches.toList.collect {
              case TypedExpr.Branch(_, _, TypedExpr.Recur(args, _, _)) =>
                args.length
            }
            assertEquals(recurArities, List(1))
          case other =>
            fail(s"expected normalized loop body match, got: ${other.repr}")
        }
      case None =>
        fail(
          s"expected lifted invariant with retained final loop arg, got: $normalized"
        )
    }
  }

  test(
    "normalization keeps shadowed MatchGuard loop args in outer recur slots"
  ) {
    val xName = Identifier.Name("x")
    val yName = Identifier.Name("y")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())
    val yMinusOne =
      TypedExpr.App(PredefSub, NonEmptyList.of(yVar, int(1)), intTpe, ())
    val loopBody = TypedExpr.Match(
      yVar,
      NonEmptyList.of(
        branch(Pattern.Literal(Lit.fromInt(0)), xVar),
        matchGuardBranch(
          Pattern.WildCard,
          yMinusOne,
          Pattern.Var(xName): Pattern[(PackageName, Constructor), Type],
          None,
          TypedExpr.Recur(NonEmptyList.of(xVar, yMinusOne), intTpe, ())
        )
      ),
      ()
    )
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.of((xName, int(10)), (yName, int(2))),
      loopBody,
      ()
    )
    val normalized =
      TypedExprNormalization.normalize(loopExpr).getOrElse(loopExpr)

    def findLoop(
        expr: TypedExpr[Unit]
    ): Option[(NonEmptyList[(Bindable, TypedExpr[Unit])], TypedExpr[Unit])] =
      expr match {
        case TypedExpr.Loop(args, body, _) =>
          Some((args, body))
        case TypedExpr.Annotation(in, _, _) =>
          findLoop(in)
        case TypedExpr.Generic(_, in) =>
          findLoop(in)
        case TypedExpr.Let(_, _, in, RecursionKind.NonRecursive, _) =>
          findLoop(in)
        case _ =>
          None
      }

    def recurArities(expr: TypedExpr[Unit]): List[Int] =
      expr match {
        case TypedExpr.Recur(args, _, _) =>
          List(args.length)
        case TypedExpr.Generic(_, in) =>
          recurArities(in)
        case TypedExpr.Annotation(in, _, _) =>
          recurArities(in)
        case TypedExpr.AnnotatedLambda(_, in, _) =>
          recurArities(in)
        case TypedExpr.App(fn, args, _, _) =>
          recurArities(fn) ::: args.toList.flatMap(recurArities)
        case TypedExpr.Let(_, expr0, in, _, _) =>
          recurArities(expr0) ::: recurArities(in)
        case TypedExpr.Loop(args, body, _) =>
          args.toList.flatMap { case (_, init) =>
            recurArities(init)
          } ::: recurArities(body)
        case TypedExpr.Match(arg, branches, _) =>
          recurArities(arg) ::: branches.toList.flatMap { branch =>
            branch.guardExprIterator.toList.flatMap(
              recurArities
            ) ::: recurArities(
              branch.expr
            )
          }
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          Nil
      }

    TestUtils.assertValid(normalized)
    findLoop(normalized) match {
      case Some((loopArgs, body)) =>
        assertEquals(
          loopArgs.toList.map(_._1),
          List(xName, yName),
          normalized.reprString
        )
        assertEquals(recurArities(body), List(2), normalized.reprString)
      case None =>
        fail(
          s"expected normalized loop with both recur slots, got: ${normalized.repr}"
        )
    }
  }

  test(
    "source-level loop/recur shadowing keeps MatchGuard recur slots through normalization"
  ) {
    val source = normalizeSource(
      """
      enum Nat: Z, S(prev: Nat)

      def keep_nat(n: Nat) -> Option[Nat]:
        Some(n)

      def loop_guarded(n: Nat, x: Nat) -> Nat:
        loop (n, x):
          case (S(prev), _) if keep_nat(prev) matches Some(x):
            loop_guarded(prev, x)
          case (_, final_x):
            final_x
      """
    )
    val (lowered, normalized) =
      inferLoweredAndNormalizedExpr(source, "loop_guarded")

    assert(hasMatchGuard(lowered), lowered.reprString)
    assert(
      branchGuardKinds(lowered).contains(TypedExpr.BranchGuardKind.Match),
      lowered.reprString
    )
    TestUtils.assertValid(normalized)
    assertEquals(
      count(normalized) {
        case TypedExpr.Loop(args, _, _) if args.length == 2 =>
          true
      },
      1,
      normalized.reprString
    )
    assertEquals(
      count(normalized) {
        case TypedExpr.Recur(args, _, _) if args.length == 2 =>
          true
      },
      1,
      normalized.reprString
    )
    assertEquals(
      count(normalized) {
        case TypedExpr.Recur(args, _, _) if args.length != 2 =>
          true
      },
      0,
      normalized.reprString
    )
  }

  test("source-level loop bool guards keep recursive lowering on BoolGuard") {
    val source = normalizeSource(
      """
      enum Nat: Z, S(prev: Nat)

      def keep_nat(n: Nat) -> Option[Nat]:
        Some(n)

      def use_nat(n: Nat) -> Bool:
        match n:
          case Z: True
          case S(_): True

      def bool_loop(n: Nat, x: Nat) -> Nat:
        loop (n, x):
          case (S(prev), _) if (match keep_nat(prev):
            case Some(x): use_nat(x)
            case _: False):
            bool_loop(prev, x)
          case (_, final_x):
            final_x
      """
    )
    val (lowered, normalized) =
      inferLoweredAndNormalizedExpr(source, "bool_loop")

    assertEquals(
      branchGuardKinds(lowered),
      List(TypedExpr.BranchGuardKind.Bool)
    )
    assertEquals(hasMatchGuard(lowered), false, lowered.reprString)
    TestUtils.assertValid(normalized)
    assertEquals(
      count(normalized) {
        case TypedExpr.Loop(args, _, _) if args.length == 2 =>
          true
      },
      1,
      normalized.reprString
    )
    assertEquals(
      count(normalized) {
        case TypedExpr.Recur(args, _, _) if args.length == 2 =>
          true
      },
      1,
      normalized.reprString
    )
    assertEquals(
      count(normalized) {
        case TypedExpr.Recur(args, _, _) if args.length != 2 =>
          true
      },
      0,
      normalized.reprString
    )
  }

  test("source-level recur bool guards keep recursive lowering on BoolGuard") {
    val source = normalizeSource(
      """
      enum Nat: Z, S(prev: Nat)

      def keep_nat(n: Nat) -> Option[Nat]:
        Some(n)

      def use_nat(n: Nat) -> Bool:
        match n:
          case Z: True
          case S(_): True

      def id_nat(n: Nat) -> Nat:
        n

      def bool_recur(n: Nat, x: Nat) -> Nat:
        recur n:
          case S(prev) if (match keep_nat(prev):
            case Some(x): use_nat(x)
            case _: False):
            id_nat(bool_recur(prev, x))
          case _:
            x
      """
    )
    val (lowered, normalized) =
      inferLoweredAndNormalizedExpr(source, "bool_recur")

    assertEquals(
      branchGuardKinds(lowered),
      List(TypedExpr.BranchGuardKind.Bool)
    )
    assertEquals(hasMatchGuard(lowered), false, lowered.reprString)
    TestUtils.assertValid(normalized)
  }

  test(
    "annotation pushdown preserves MatchGuard scope for existential scrutinees"
  ) {
    checkEnvExpr(
      normalizeSource(
        """
        enum Option[a]: None, Some(value: a)
        enum Nat: Z, S(prev: Nat)
        struct Packed(f, x)

        def id_nat(x: Nat) -> Nat:
          x

        keep: exists a. Option[Packed[a -> Nat, a]] = Some(Packed(id_nat, Z))

        main = ((match keep:
          case _ if keep matches Some(Packed(fn, x)): fn(x)
          case _: Z): Nat)
        """
      )
    ) { (_, lets) =>
      val te = lets.lastOption match {
        case Some((_, _, expr)) => expr
        case None               => fail("expected at least one typed let")
      }

      assert(hasMatchGuard(te), te.reprString)
      te.traverseType[cats.Id] {
        case t @ Type.TyVar(Type.Var.Skolem(_, _, _, _)) =>
          fail(s"illegal skolem ($t) escaped in ${te.reprString}")
          t
        case t @ Type.TyMeta(_) =>
          fail(s"illegal meta ($t) escaped in ${te.reprString}")
          t
        case good =>
          good
      }: Unit
      TestUtils.assertValid(te)
    }
  }

  test("normalization removes non-recursive identity let bindings") {
    val xName = Identifier.Name("x")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val wrappedX =
      TypedExpr.Annotation(xVar, intTpe, TypedExpr.SubtypeEvidence.same)
    val body =
      TypedExpr.App(PredefAdd, NonEmptyList.of(xVar, int(1)), intTpe, ())
    val identLet =
      TypedExpr.Let(xName, wrappedX, body, RecursionKind.NonRecursive, ())

    assertEquals(
      TypedExprNormalization.normalize(identLet),
      TypedExprNormalization.normalize(body)
    )
  }

  test("normalization removes direct non-recursive identity let bindings") {
    val xName = Identifier.Name("x")
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val body =
      TypedExpr.App(PredefAdd, NonEmptyList.of(xVar, int(1)), intTpe, ())
    val identLet =
      TypedExpr.Let(xName, xVar, body, RecursionKind.NonRecursive, ())

    assertEquals(
      TypedExprNormalization.normalize(identLet),
      TypedExprNormalization.normalize(body)
    )
  }

  val normalLet =
    let(
      "x",
      varTE("y", intTpe),
      let(
        "y",
        app(varTE("z", intTpe), int(43), intTpe),
        app(
          app(varTE("x", intTpe), varTE("y", intTpe), intTpe),
          varTE("y", intTpe),
          intTpe
        )
      )
    )

  test("we can inline using a shadow: let x = y in let y = z(43) in x(y)(y)") {
    // we can inline a shadow by unshadowing y to be y1
    // x = y
    // y = z(43)
    // x(y, y)
    val normed = TypedExprNormalization.normalize(normalLet)
    assertEquals(
      normed.map(_.repr.render(80)),
      Some("""(let
    y0
    (ap
        (var z Bosatsu/Predef::Int)
        (lit 43 Bosatsu/Predef::Int)
        Bosatsu/Predef::Int)
    (ap
        (ap
            (var y Bosatsu/Predef::Int)
            (var y0 Bosatsu/Predef::Int)
            Bosatsu/Predef::Int)
        (var y0 Bosatsu/Predef::Int)
        Bosatsu/Predef::Int))""")
    )
  }

  test("if w doesn't have x free: (app (let x y z) w) == let x y (app z w)") {
    assertEquals(
      TypedExprNormalization
        .normalize(
          app(normalLet, varTE("w", intTpe), intTpe)
        )
        .map(_.reprString),
      Some(
        let(
          "y0",
          app(varTE("z", intTpe), int(43), intTpe),
          app(
            app(
              app(varTE("y", intTpe), varTE("y0", intTpe), intTpe),
              varTE("y0", intTpe),
              intTpe
            ),
            varTE("w", intTpe),
            intTpe
          )
        ).reprString
      )
    )

  }

  test("x -> f(x) == f") {
    val f = varTE("f", Type.Fun(intTpe, intTpe))
    val left = lam("x", intTpe, app(f, varTE("x", intTpe), intTpe))

    assertEquals(TypedExprNormalization.normalize(left), Some(f))

    checkLast("""
struct Foo(a)
x = (y) -> Foo(y)
g = a -> x(a)
    """) { te1 =>
      checkLast("""
struct Foo(a)
x = Foo
      """) { te2 =>
        assertEquals(te1.void, te2.void, s"${te1.repr} != ${te2.repr}")
      }
    }

    checkLast("""
struct Foo(a)
x = Foo
    """) {
      case TypedExpr.Global(_, Identifier.Constructor("Foo"), _, _) =>
        assert(true)
      case notNorm =>
        fail(notNorm.repr.render(80))
    }
  }

  test("(x -> f(x, z))(y) == f(y, z)") {
    val int2int = Type.Fun(intTpe, intTpe)
    val f = varTE("f", Type.Fun(intTpe, int2int))
    val z = varTE("z", intTpe)
    val lamf =
      lam("x", intTpe, app(app(f, varTE("x", intTpe), int2int), z, intTpe))
    val y = varTE("y", intTpe)
    val left = app(lamf, y, intTpe)
    val right = app(app(f, y, int2int), z, intTpe)
    val res = TypedExprNormalization.normalize(left)

    assertEquals(res, Some(right), s"${res.map(_.repr)} != Some(${right.repr}")

    checkLast("""
res = (
  f = (_, y) -> y
  z = 1
  y -> (x -> f(x, z))(y)
)
""") { te1 =>
      checkLast("""
res = _ -> 1
      """) { te2 =>
        assertEquals(
          te1.void,
          te2.void,
          s"${te1.repr.render(80)} != ${te2.repr.render(80)}"
        )
      }
    }

    checkLast("""
f = (_, y) -> y
z = 1
res = y -> (x -> f(x, z))(y)
""") { te1 =>
      checkLast("""
res = _ -> 1
      """) { te2 =>
        assertEquals(te1.void, te2.void, s"${te1.repr} != ${te2.repr}")
      }
    }
  }

  test("let de-nesting") {
    checkLast("""
struct Tup(a, b)
def f(x): x
res = (
   x = (
    y = f(1)
    Tup(y, y)
   ) 
   Tup(x, x)
)
""") { te1 =>
      checkLast("""
struct Tup(a, b)
def f(x): x
res = (
   y = f(1)
   x = Tup(y, y)
   Tup(x, x)
)
      """) { te2 =>
        assertEquals(te1.void, te2.void, s"${te1.repr} != ${te2.repr}")
      }
    }
  }

  test("lift let above lambda") {
    checkLast("""
enum FooBar: Foo, Bar

z = Foo
fn = (
  x -> (
    y = z
    match y:
      case Foo: x
      case Bar: y
  )
)
""") { te1 =>
      checkLast("""
enum FooBar: Foo, Bar

fn = (x: FooBar) -> x
    """) { te2 =>
        assertEquals(te1.void, te2.void, s"${te1.repr} != ${te2.repr}")
      }
    }
  }

  test("we destructure known structs") {
    checkLast("""
struct Data(a, b, c)
enum FooBar: Foo, Bar

x = (
  Data(_, _, c) = Data(Foo, Bar, Foo)
  c
)
""") { te1 =>
      checkLast("""
enum FooBar: Foo, Bar

x = Foo
    """) { te2 =>
        assertEquals(te1.void, te2.void, s"${te1.repr} != ${te2.repr}")
      }
    }
  }

  def gen[A](g: Gen[A]): Gen[TypedExpr[A]] =
    Generators.genTypedExpr(g, 3, NTypeGen.genDepth03)

  val genTypedExpr: Gen[TypedExpr[Unit]] =
    gen(Gen.const(()))

  val genTypedExprInt: Gen[TypedExpr[Int]] =
    gen(Gen.choose(Int.MinValue, Int.MaxValue))

  val genTypedExprChar: Gen[TypedExpr[Char]] =
    gen(Gen.choose('a', 'z'))

  private def allTypesViaTraverseType[A](te: TypedExpr[A]): SortedSet[Type] =
    te.traverseType(t => Writer[SortedSet[Type], Type](SortedSet(t), t)).run._1

  private def allBoundViaTraverseType[A](
      te: TypedExpr[A]
  ): SortedSet[Type.Var.Bound] = {
    val tpes = allTypesViaTraverseType(te).toList
    val free = Type.freeBoundTyVars(tpes).toSet
    SortedSet.from(Type.tyVarBinders(tpes) ++ free)
  }

  private def allPatternTypesViaTraverseType[N](
      p: Pattern[N, Type]
  ): SortedSet[Type] =
    p.traverseType(t => Writer[SortedSet[Type], Type](SortedSet(t), t)).run._1

  private def freeTyVarsReference[A](te: TypedExpr[A]): List[Type.Var] = {
    def loop(self: TypedExpr[A]): Set[Type.Var] =
      self match {
        case TypedExpr.Generic(quant, expr) =>
          loop(expr) -- quant.vars.iterator.map(_._1)
        case TypedExpr.Annotation(of, tpe, qev) =>
          // a proof binder is in scope only in the witnesses under it
          val witnessed = qev.proofOption.iterator
            .flatMap(SubtypeProof.witnesses(_))
            .flatMap { case (t, scope) =>
              Type.freeTyVars(t :: Nil).filter {
                case b: Type.Var.Bound => !scope(b)
                case _                 => true
              }
            }
          loop(of) ++ Type.freeTyVars(tpe :: Nil) ++ witnessed
        case TypedExpr.AnnotatedLambda(args, res, _) =>
          loop(res) ++ Type.freeTyVars(args.toList.map { case (_, t) => t })
        case TypedExpr.Local(_, tpe, _) =>
          Type.freeTyVars(tpe :: Nil).toSet
        case TypedExpr.Global(_, _, tpe, _) =>
          Type.freeTyVars(tpe :: Nil).toSet
        case TypedExpr.App(f, args, tpe, _) =>
          args.foldLeft(loop(f))(_ | loop(_)) ++ Type.freeTyVars(tpe :: Nil)
        case TypedExpr.Let(_, exp, in, _, _) =>
          loop(exp) | loop(in)
        case TypedExpr.Loop(args, body, _) =>
          args.foldLeft(loop(body)) { case (acc, (_, expr)) =>
            acc | loop(expr)
          }
        case TypedExpr.Recur(args, tpe, _) =>
          args.foldLeft(Type.freeTyVars(tpe :: Nil).toSet)(_ | loop(_))
        case TypedExpr.Literal(_, tpe, _) =>
          Type.freeTyVars(tpe :: Nil).toSet
        case TypedExpr.Match(expr, branches, _) =>
          branches.foldLeft(loop(expr)) { case (acc, branch) =>
            val acc1 = (acc | loop(branch.expr)) | branch.guard.fold(
              Set.empty[Type.Var]
            )(loop)
            acc1 ++ allPatternTypesViaTraverseType(branch.pattern).iterator
              .collect { case Type.TyVar(v) =>
                v
              }
          }
      }

    loop(te).toList.sorted
  }

  test("TypedExpr.substituteTypeVar of identity is identity") {
    forAll(genTypedExpr, Gen.listOf(NTypeGen.genBound)) { (te, bounds) =>
      val identMap: Map[Type.Var, Type] = bounds.map { b =>
        (b, Type.TyVar(b))
      }.toMap
      assertEquals(TypedExpr.substituteTypeVar(te, identMap), te)
    }
  }

  test("TypedExpr.substituteTypeVar is idempotent") {
    forAll(genTypedExpr, Gen.listOf(NTypeGen.genBound)) { (te, bounds) =>
      val tpes = te.allTypes
      val avoid = tpes.toSet | bounds.map(Type.TyVar(_)).toSet
      val replacements = Type.allBinders.iterator.filterNot { t =>
        avoid(Type.TyVar(t))
      }
      val identMap: Map[Type.Var, Type] =
        bounds.iterator
          .zip(replacements)
          .map { case (b, v) => (b, Type.TyVar(v)) }
          .toMap
      val te1 = TypedExpr.substituteTypeVar(te, identMap)
      val te2 = TypedExpr.substituteTypeVar(te1, identMap)
      assertEquals(te2, te1)
    }
  }

  test(
    "TypedExpr.substituteTypeVar can be identity for shadowed generic binders"
  ) {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val te: TypedExpr[Unit] =
      TypedExpr.Generic(
        TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
        TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
      )

    val tpes: Set[Type.Var] = te.allTypes.iterator.collect {
      case Type.TyVar(v) => v
    }.toSet

    // This mirrors the old property logic: it can miss Generic binders because
    // te.getType is normalized for vacuous quantifiers.
    val boundsFromQuantifiedTypes: Set[Type.Var] = te
      .traverseType { (t: Type) =>
        Writer(
          SortedSet[Type.Var](
            Type.prefix(t)._1.flatMap(_._2.toList).map(_._1)*
          ),
          t
        )
      }
      .run
      ._1
      .toSet[Type.Var]

    val identMap: Map[Type.Var, Type] =
      tpes
        .filterNot(boundsFromQuantifiedTypes)
        .iterator
        .zip((b :: Nil).iterator)
        .map { case (v, rep) => (v, Type.TyVar(rep)) }
        .toMap

    assertEquals(identMap, Map[Type.Var, Type](a -> Type.TyVar(b)))
    assertEquals(TypedExpr.substituteTypeVar(te, identMap), te)
  }

  test("substituteTypeVar renames a forall apart from an exists inside it") {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val c = Type.Var.Bound("c")
    // forall a. exists b. (a, b, c), with c := a: the forall binder has to
    // be renamed, and if to b, the exists binder must be renamed too
    val te: TypedExpr[Unit] = TypedExpr.quantVars(
      List((a, Kind.Type)),
      List((b, Kind.Type)),
      TypedExpr.Local(
        Identifier.Name("x"),
        Type.Tuple(List(Type.TyVar(a), Type.TyVar(b), Type.TyVar(c))),
        ()
      )
    )
    val te1 =
      TypedExpr.substituteTypeVar(te, Map[Type.Var, Type](c -> Type.TyVar(a)))
    val d = Type.Var.Bound("d")
    val expected = Type.forAll(
      NonEmptyList.one((d, Kind.Type)),
      Type.exists(
        NonEmptyList.one((b, Kind.Type)),
        Type.Tuple(List(Type.TyVar(d), Type.TyVar(b), Type.TyVar(a)))
      )
    )
    assert(te1.getType.sameAs(expected), te1.reprString)
  }

  test("TypedExpr.substituteTypeVar is not an identity function") {
    // if we replace all the current types with some bound types, things won't be the same
    forAll(genTypedExpr) { te =>
      val tpes: Set[Type.Var] = te.allTypes.iterator.collect {
        case Type.TyVar(b) => b
      }.toSet

      // Type vars bound by Generic/type quantification should not be chosen as
      // replacement candidates since substitution is shadowed under binders.
      val bounds: Set[Type.Var] = te.allBound.toSet[Type.Var]

      val replacements = Type.allBinders.iterator.filterNot(tpes)
      val identMap: Map[Type.Var, Type] =
        tpes
          .filterNot(bounds)
          .iterator
          .zip(replacements)
          .map { case (b, v) => (b, Type.TyVar(v)) }
          .toMap

      if (identMap.nonEmpty) {
        val te1 = TypedExpr.substituteTypeVar(te, identMap)
        assert(te1 =!= te, s"mapping: $identMap, $bounds")
      }
    }
  }

  test("TypedExpr.allTypes contains the type") {
    forAll(genTypedExpr) { te =>
      assert(te.allTypes.contains(te.getType))
    }
  }

  test("TypedExpr.traverseType matches recursive oracle with writer chain") {
    type W[X] = Writer[Chain[Type], X]
    val chainEq = Eq[Chain[Type]]
    val fn: Type => W[Type] = t => Writer(Chain.one(t), t)

    forAll(genTypedExpr) { te =>
      val oldRes = RecursiveTraverseTypeOracle.traverse(te)(fn)
      val newRes = te.traverseType(fn)
      assert(
        chainEq.eqv(oldRes.written, newRes.written),
        s"type traversal mismatch:\nold=${oldRes.written.toList}\nnew=${newRes.written.toList}\nexpr=${te.reprString}"
      )
      assertEquals(newRes.value, oldRes.value)
    }
  }

  test("TypedExpr.allTypes matches traverseType oracle") {
    forAll(genTypedExpr) { te =>
      assertEquals(te.allTypes, allTypesViaTraverseType(te))
    }
  }

  test("TypedExpr.allBound matches traverseType oracle") {
    forAll(genTypedExpr) { te =>
      assertEquals(te.allBound, allBoundViaTraverseType(te))
    }
  }

  test("TypedExpr.freeTyVars matches reference oracle") {
    forAll(genTypedExpr) { te =>
      assertEquals(te.freeTyVars, freeTyVarsReference(te))
    }
  }

  // freeVarsDup and size as defined before they walked matches nested in
  // last branches in a loop: recursive on every node.
  private object RecursiveFreeVarsOracle {
    def freeVarsDup[A](te: TypedExpr[A]): List[Bindable] =
      te match {
        case TypedExpr.Generic(_, expr)              => freeVarsDup(expr)
        case TypedExpr.Annotation(t, _, _)           => freeVarsDup(t)
        case TypedExpr.Local(ident, _, _)            => ident :: Nil
        case TypedExpr.Global(_, _, _, _)            => Nil
        case TypedExpr.Literal(_, _, _)              => Nil
        case TypedExpr.AnnotatedLambda(args, res, _) =>
          val nameSet = args.toList.iterator.map(_._1).toSet
          freeVarsDup(res).filterNot(nameSet)
        case TypedExpr.App(fn, args, _, _) =>
          freeVarsDup(fn) ::: args.toList.flatMap(freeVarsDup(_))
        case TypedExpr.Let(arg, argE, in, rec, _) =>
          // only a recursive let has its own name in scope in its value:
          // in a nonrecursive `x = x`, the second x is the outer one
          val argFree = freeVarsDup(argE)
          (if (rec.isRecursive) argFree.filterNot(_ == arg) else argFree) :::
            freeVarsDup(in).filterNot(_ == arg)
        case TypedExpr.Loop(args, body, _) =>
          val argsSet = args.iterator.map(_._1).toSet
          args.toList.flatMap(a => freeVarsDup(a._2)) :::
            freeVarsDup(body).filterNot(argsSet)
        case TypedExpr.Recur(args, _, _) =>
          args.toList.flatMap(freeVarsDup(_))
        case TypedExpr.Match(arg, branches, _) =>
          val branchFrees = branches.toList.map { branch =>
            val outerBinds = branch.pattern.names.toSet
            val bodyBinds = branch.allBindings.toSet
            val guardFree =
              branch.guardNode match {
                case None =>
                  Nil
                case Some(TypedExpr.BoolGuard(guardExpr)) =>
                  freeVarsDup(guardExpr).filterNot(outerBinds)
                case Some(TypedExpr.MatchGuard(argExpr, pattern, guardOpt)) =>
                  val innerBinds = pattern.names.toSet
                  freeVarsDup(argExpr).filterNot(outerBinds) :::
                    guardOpt.fold(List.empty[Bindable]) { inner =>
                      freeVarsDup(inner).filterNot(outerBinds | innerBinds)
                    }
              }
            guardFree ::: freeVarsDup(branch.expr).filterNot(bodyBinds)
          }
          val branchFreeMax = branchFrees.zipWithIndex
            .flatMap { case (names, br) => names.map((_, br)) }
            .groupBy(identity)
            .map { case ((name, branch), names) =>
              (names.length, branch, name)
            }
            .groupBy(_._3)
            .toList
            .flatMap { case (_, vs) =>
              val (cnt, branch, name) = vs.maxBy(_._1)
              List.fill(cnt)((branch, name))
            }
            .sorted
            .map(_._2)
          freeVarsDup(arg) ::: branchFreeMax
      }

    def size[A](te: TypedExpr[A]): Int =
      te match {
        case TypedExpr.Generic(_, g)              => size(g)
        case TypedExpr.Annotation(a, _, _)        => size(a)
        case TypedExpr.AnnotatedLambda(_, res, _) => size(res)
        case TypedExpr.Local(_, _, _) | TypedExpr.Literal(_, _, _) |
            TypedExpr.Global(_, _, _, _) =>
          1
        case TypedExpr.App(fn, args, _, _) =>
          size(fn) + args.toList.map(size(_)).sum
        case TypedExpr.Let(_, e, in, _, _) => size(e) + size(in)
        case TypedExpr.Loop(args, body, _) =>
          args.toList.map(a => size(a._2)).sum + size(body)
        case TypedExpr.Recur(args, _, _)     => args.toList.map(size(_)).sum
        case TypedExpr.Match(a, branches, _) =>
          size(a) + branches.toList.map { branch =>
            size(branch.expr) + branch.guardExprIterator.map(size(_)).sum
          }.sum
      }
  }

  // Matches nested in last branches, as an if/elif chain normalizes to, over
  // a few names, so that branches often list a name equally often.
  private val genLastBranchMatches: Gen[TypedExpr[Unit]] = {
    val names = List("a", "b", "c").map(Identifier.Name(_))
    val local = Gen.oneOf(names).map(TypedExpr.Local(_, Type.IntType, ()))
    val fn = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("add"),
      Type.IntType,
      ()
    )
    val leaf: Gen[TypedExpr[Unit]] =
      Gen.choose(0, 3).flatMap(Gen.listOfN(_, local)).map {
        case Nil    => TypedExpr.Literal(Lit.fromInt(0), Type.IntType, ())
        case h :: t => TypedExpr.App(fn, NonEmptyList(h, t), Type.IntType, ())
      }
    val pattern: Gen[Pattern[(PackageName, Constructor), Type]] =
      Gen.oneOf(Pattern.WildCard :: names.map(Pattern.Var(_)))
    val guard: Gen[Option[TypedExpr.BranchGuard[Unit]]] =
      Gen.frequency(
        (3, Gen.const(None)),
        (2, leaf.map(g => Some(TypedExpr.BoolGuard(g)))),
        (
          1,
          Gen.zip(leaf, pattern, Gen.option(leaf)).map { case (arg, p, inner) =>
            Some(TypedExpr.MatchGuard(arg, p, inner)(using Region.empty))
          }
        )
      )
    def branch(body: Gen[TypedExpr[Unit]]): Gen[TypedExpr.Branch[Unit]] =
      Gen.zip(pattern, guard, body).map { case (p, g, b) =>
        TypedExpr.Branch.fromGuardNode(p, g, b)(using Region.empty)
      }
    def level(inner: TypedExpr[Unit]): Gen[TypedExpr[Unit]] =
      Gen
        .zip(
          leaf,
          Gen.choose(0, 2).flatMap(Gen.listOfN(_, branch(leaf))),
          branch(Gen.const(inner))
        )
        .map { case (arg, others, last) =>
          TypedExpr.Match(arg, NonEmptyList.ofInitLast(others, last), ())
        }

    Gen.choose(1, 30).flatMap { depth =>
      (1 to depth).foldLeft(leaf)((acc, _) => acc.flatMap(level))
    }
  }

  test("a let's own name is free in its value unless the let is recursive") {
    val x = Identifier.Name("x")
    val ref = TypedExpr.Local(x, Type.IntType, ())
    val one = TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ())
    def let(rec: RecursionKind): TypedExpr[Unit] =
      TypedExpr.Let(x, ref, one, rec, ())
    // x = x; 1
    assertEquals(let(RecursionKind.NonRecursive).freeVarsDup, x :: Nil)
    assertEquals(let(RecursionKind.Recursive).freeVarsDup, Nil)
    List(RecursionKind.NonRecursive, RecursionKind.Recursive).foreach { rec =>
      assertEquals(
        RecursiveFreeVarsOracle.freeVarsDup(let(rec)),
        let(rec).freeVarsDup
      )
    }
  }

  test("TypedExpr.freeVarsDup and size match recursive oracle") {
    forAll(Gen.oneOf(genTypedExpr, genLastBranchMatches)) { te =>
      assertEquals(te.freeVarsDup, RecursiveFreeVarsOracle.freeVarsDup(te))
      assertEquals(te.size, RecursiveFreeVarsOracle.size(te))
      // the inner matches, which the outer ones did not compute
      te match {
        case m @ TypedExpr.Match(_, _, _) =>
          TypedExpr.lastBranchMatches(m).toList.foreach { level =>
            assertEquals(
              level.freeVarsDup,
              RecursiveFreeVarsOracle.freeVarsDup(level)
            )
            assertEquals(level.size, RecursiveFreeVarsOracle.size(level))
          }
        case _ =>
          ()
      }
    }
  }

  test(
    "TypedExpr.quantVars nests a forall over an exists, and concat merges one quantifier"
  ) {
    val a = (Type.Var.Bound("a"), Kind.Type)
    val b = (Type.Var.Bound("b"), Kind.Type)
    val c = (Type.Var.Bound("c"), Kind.Type)
    val one = TypedExpr.Literal[Unit](Lit.fromInt(1), Type.IntType, ())

    val faq = TypedExpr.Quantification.ForAll(NonEmptyList.one(a))
    val exq = TypedExpr.Quantification.Exists(NonEmptyList.one(b))

    assertEquals(
      TypedExpr.quantVars(List(a), Nil, one),
      TypedExpr.Generic(faq, one)
    )
    assertEquals(
      TypedExpr.quantVars(Nil, List(b), one),
      TypedExpr.Generic(exq, one)
    )
    assertEquals(
      TypedExpr.quantVars(List(a), List(b), one),
      TypedExpr.Generic(faq, TypedExpr.Generic(exq, one))
    )
    assertEquals(TypedExpr.quantVars(Nil, Nil, one), one)

    assertEquals(
      faq.concat(TypedExpr.Quantification.ForAll(NonEmptyList.one(c))),
      Some(TypedExpr.Quantification.ForAll(NonEmptyList.of(a, c)))
    )
    assertEquals(
      exq.concat(TypedExpr.Quantification.Exists(NonEmptyList.one(c))),
      Some(TypedExpr.Quantification.Exists(NonEmptyList.of(b, c)))
    )
    // binders of different quantifiers don't commute: they stay in two
    // Generic nodes
    assertEquals(faq.concat(exq), None)
    assertEquals(exq.concat(faq), None)

    // a forall comes before an exists in the order, either way round
    val order = Order[TypedExpr.Quantification]
    assert(order.compare(faq, exq) < 0)
    assert(order.compare(exq, faq) > 0)
    assert(!order.eqv(faq, exq))
  }

  test(
    "TypedExpr.normalizeQuantVars merges into a Generic of the same quantifier only"
  ) {
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def q(v: Type.Var.Bound) = NonEmptyList.one((v, Kind.Type: Kind))
    val fn = TypedExpr.Local[Unit](
      Identifier.Name("f"),
      Type.Fun(Type.TyVar(a), Type.TyVar(b)),
      ()
    )

    TypedExpr.normalizeQuantVars(
      TypedExpr.Quantification.ForAll(q(a)),
      TypedExpr.Generic(TypedExpr.Quantification.ForAll(q(b)), fn)
    ) match {
      case g @ TypedExpr.Generic(
            TypedExpr.Quantification.ForAll(vs),
            TypedExpr.Local(_, _, _)
          ) =>
        assertEquals(vs.length, 2)
        assert(
          g.getType.sameAs(
            Type.forAll(
              NonEmptyList.of((a, Kind.Type), (b, Kind.Type)),
              fn.getType
            )
          )
        )
      case other =>
        fail(s"expected one forall Generic, got ${other.reprString}")
    }

    // an exists over a forall stays two Generic nodes
    TypedExpr.normalizeQuantVars(
      TypedExpr.Quantification.Exists(q(a)),
      TypedExpr.Generic(TypedExpr.Quantification.ForAll(q(b)), fn)
    ) match {
      case TypedExpr.Generic(
            TypedExpr.Quantification.Exists(_),
            TypedExpr.Generic(TypedExpr.Quantification.ForAll(_), _)
          ) =>
        ()
      case other =>
        fail(s"expected an exists over a forall, got ${other.reprString}")
    }
  }

  test(
    "TypedExpr.normalizeQuantVars keeps a binder the annotated term still names"
  ) {
    val d = Type.Var.Bound("d")
    val e = Type.Var.Bound("e")
    val f = Type.Var.Bound("f")
    def kinded(v: Type.Var.Bound): (Type.Var.Bound, Kind) = (v, Kind.Type)
    def opt(t: Type): Type = Type.TyApply(Type.OptionType, t)
    val poly = Type.forAll(NonEmptyList.one(kinded(e)), opt(Type.TyVar(e)))

    // term: forall e. Option[e], and names `over` only below its root
    def term(over: Type.Var.Bound): TypedExpr[Unit] = {
      val argT = opt(Type.TyVar(over))
      TypedExpr.App(
        TypedExpr.Local(Identifier.Name("run"), Type.Fun(argT, poly), ()),
        NonEmptyList.one(TypedExpr.Local(Identifier.Name("arg"), argT, ())),
        poly,
        ()
      )
    }
    // forall d, f. (term: Option[f]) has the type of term, so the Generic
    // and the Annotation undo each other: all that is left for the Generic
    // to do is bind the names term has free.
    def roundTrip(over: Type.Var.Bound): TypedExpr[Unit] =
      TypedExpr.normalizeQuantVars(
        TypedExpr.Quantification.ForAll(NonEmptyList.of(kinded(d), kinded(f))),
        TypedExpr.Annotation(
          term(over),
          opt(Type.TyVar(f)),
          TypedExpr.SubtypeEvidence.Unrecorded
        )
      )

    assertEquals(term(d).freeTyVars, List[Type.Var](d))
    roundTrip(d) match {
      case res @ TypedExpr.Generic(
            TypedExpr.Quantification.ForAll(NonEmptyList((b, k), Nil)),
            in
          ) =>
        // the binder is kept under whatever name normalizing gives it
        assertEquals(k, Kind.Type: Kind)
        assertEquals(in, term(b))
        assertEquals(res.freeTyVars, Nil)
        assert(res.getType.sameAs(poly), res.getType.show)
      case other =>
        fail(s"expected a forall Generic of the term, got ${other.reprString}")
    }

    // a term that names no binder needs no Generic at all
    val outer = Type.Var.Bound("z")
    assertEquals(roundTrip(outer), term(outer))

    // the same for an exists, where an annotation to the type the term has
    // already is the only one that gets back to it
    TypedExpr.normalizeQuantVars(
      TypedExpr.Quantification.Exists(NonEmptyList.one(kinded(d))),
      TypedExpr.Annotation(term(d), poly, TypedExpr.SubtypeEvidence.Unrecorded)
    ) match {
      case res @ TypedExpr.Generic(
            TypedExpr.Quantification.Exists(NonEmptyList((b, _), Nil)),
            in
          ) =>
        assertEquals(in, term(b))
        assertEquals(res.freeTyVars, Nil)
        assert(res.getType.sameAs(poly), res.getType.show)
      case other =>
        fail(s"expected an exists Generic of the term, got ${other.reprString}")
    }
  }

  test("normalization keeps the binder of a type only a lambda argument names") {
    // Nothing fixes the value type of raise_error(5), so inference binds it
    // with a forall around `x` that the type of `x` does not mention. The
    // annotation under that forall only instantiates the forall of run's
    // result to generalize it again.
    checkLast("""
external struct Prog[e: +*, a: +*]
external def pure[e, a](a: a) -> Prog[e, a]
external def raise_error[e, a](e: e) -> Prog[e, a]
external def both_of[e, a, b](left: Prog[e, a], right: Prog[e, b]) -> Prog[e, b]

def run(body: Unit -> Prog[Int, String]) -> forall e. Prog[e, Int]:
  _ = body
  pure(0)

x = run(_ -> both_of(raise_error(5), pure("body")))
""") { te =>
      assertEquals(te.freeTyVars, Nil, te.reprString)
      te match {
        case TypedExpr.Generic(
              TypedExpr.Quantification.ForAll(vs),
              TypedExpr.App(_, _, _, _)
            ) =>
          // only the phantom binder is left: the round trip through the
          // annotation is gone
          assertEquals(vs.length, 1, te.reprString)
        case other =>
          fail(
            s"expected a forall Generic of the application, got ${other.reprString}"
          )
      }
    }
  }

  def count[A](
      te: TypedExpr[A]
  )(fn: PartialFunction[TypedExpr[A], Boolean]): Int = {
    type W[B] = Writer[Int, B]
    val (count, _) =
      te.traverseUp[W] { inner =>
        val c = if (fn.isDefinedAt(inner) && fn(inner)) 1 else 0
        Writer(c, inner)
      }.run

    count
  }

  def countMatch[A](te: TypedExpr[A]) = count(te) {
    case TypedExpr.Match(_, _, _) => true
  }
  def countLet[A](te: TypedExpr[A]) = count(te) {
    case TypedExpr.Let(_, _, _, _, _) => true
  }
  def countLambdaCapturing[A](te: TypedExpr[A], name: Bindable): Int =
    count(te) { case lam @ TypedExpr.AnnotatedLambda(_, _, _) =>
      TypedExpr.freeVars(lam :: Nil).contains(name)
    }

  def inferUnoptimizedAndNormalizedExpr(
      statement: String,
      letName: String
  ): (TypedExpr[Declaration], TypedExpr[Declaration]) = {
    val stmts = Parser.unsafeParse(Statement.parser, statement)
    val (fullTypeEnv, unoptProgram) =
      Package.inferBodyUnopt(
        TestUtils.testPackage,
        predefResolvedImport :: Nil,
        Nil,
        stmts
      ) match {
        case cats.data.Ior.Right(res) =>
          res
        case cats.data.Ior.Both(errs, _) =>
          fail(s"inference failure:\n${errs.toList.mkString("\n")}")
        case cats.data.Ior.Left(errs) =>
          fail(s"inference failure:\n${errs.toList.mkString("\n")}")
      }

    val targetName = Identifier.Name(letName)
    val unoptimizedExpr = unoptProgram.lets.find(_._1 == targetName) match {
      case Some((_, _, te)) => te
      case None             =>
        fail(s"missing let: $letName in ${unoptProgram.lets.map(_._1)}")
    }
    val loweredLets = TypedExprLoopRecurLowering.lowerAll(unoptProgram.lets)
    val normalizedLets =
      TypedExprNormalization.normalizeAll(
        TestUtils.testPackage,
        loweredLets,
        fullTypeEnv
      )
    val normalizedExpr = normalizedLets.find(_._1 == targetName) match {
      case Some((_, _, te)) => te
      case None             =>
        fail(s"missing normalized let: $letName in ${normalizedLets.map(_._1)}")
    }
    (unoptimizedExpr, normalizedExpr)
  }

  def inferLoweredAndNormalizedExpr(
      statement: String,
      letName: String
  ): (TypedExpr[Declaration], TypedExpr[Declaration]) = {
    val stmts = Parser.unsafeParse(Statement.parser, normalizeSource(statement))
    val (fullTypeEnv, unoptProgram) =
      Package.inferBodyUnopt(
        TestUtils.testPackage,
        predefResolvedImport :: Nil,
        Nil,
        stmts
      ) match {
        case cats.data.Ior.Right(res) =>
          res
        case cats.data.Ior.Both(errs, _) =>
          fail(s"inference failure:\n${errs.toList.mkString("\n")}")
        case cats.data.Ior.Left(errs) =>
          fail(s"inference failure:\n${errs.toList.mkString("\n")}")
      }

    val targetName = Identifier.Name(letName)
    val loweredLets = TypedExprLoopRecurLowering.lowerAll(unoptProgram.lets)
    val loweredExpr = loweredLets.find(_._1 == targetName) match {
      case Some((_, _, te)) => te
      case None             =>
        fail(s"missing lowered let: $letName in ${loweredLets.map(_._1)}")
    }
    val normalizedLets =
      TypedExprNormalization.normalizeAll(
        TestUtils.testPackage,
        loweredLets,
        fullTypeEnv
      )
    val normalizedExpr = normalizedLets.find(_._1 == targetName) match {
      case Some((_, _, te)) => te
      case None             =>
        fail(s"missing normalized let: $letName in ${normalizedLets.map(_._1)}")
    }
    (loweredExpr, normalizedExpr)
  }

  private def normalizedLetFromPackage(
      packSrc: String,
      letName: String
  ): TypedExpr[Unit] =
    Par.withEC {
      var out: Option[TypedExpr[Unit]] = None
      TestUtils.testInferred(
        List(packSrc),
        "Test",
        { (pm, mainPack) =>
          val pack = pm.toMap(mainPack)
          val target = Identifier.Name(letName)
          val te = pack.lets.find(_._1 == target) match {
            case Some((_, _, expr)) => expr
            case None               =>
              fail(s"missing let $letName in ${pack.lets.map(_._1)}")
          }
          out = Some(TypedExprNormalization.normalize(te).getOrElse(te).void)
        }
      )
      out.getOrElse(
        fail(s"failed to infer normalized expression for $letName")
      )
    }

  test("if matches normalizes to same code as equivalent match") {
    val ifNormalized = normalizedLetFromPackage(
      """
package Test

enum E: Left(l), Right(r)

def f(x):
  if x matches Left(_): 1
  else: -1
""",
      "f"
    )

    val matchNormalized = normalizedLetFromPackage(
      """
package Test

enum E: Left(l), Right(r)

def f(x):
  match x:
    case Left(_): 1
    case _: -1
""",
      "f"
    )

    assertEquals(ifNormalized, matchNormalized)
  }

  test(
    "package-local bool helpers normalize nested if matches into direct matches"
  ) {
    val (_, helperNormalized) = inferLoweredAndNormalizedExpr(
      """
def is_newline(ch): ch matches .'\n'

def step(ch, line):
  if is_newline(ch):
    line.add(1)
  else:
    line
""",
      "step"
    )

    val (_, matchNormalized) = inferLoweredAndNormalizedExpr(
      """
def step(ch, line):
  match ch:
    case .'\n': line.add(1)
    case _: line
""",
      "step"
    )

    assertEquals(helperNormalized.void, matchNormalized.void)
    assertEquals(countMatch(helperNormalized), 1, helperNormalized.reprString)
  }

  test(
    "normalization rewrites wildcard guarded recur branches into a single match"
  ) {
    val normalizedExpr =
      Par.withEC {
        var out: Option[TypedExpr[Unit]] = None
        TestUtils.testInferred(
          List("""
package Test

def loop(n, cnt):
  loop n:
    case _ if cmp_Int(n, 0) matches GT:
      loop(n.div(2), cnt.add(1))
    case _:
      cnt
"""),
          "Test",
          { (pm, mainPack) =>
            val pack = pm.toMap(mainPack)
            val loopExpr =
              pack.lets.find(_._1 == Identifier.Name("loop")) match {
                case Some((_, _, te)) => te
                case None             =>
                  fail(s"missing let loop in ${pack.lets.map(_._1)}")
              }
            val lowered = TypedExprLoopRecurLowering
              .lower(loopExpr)
              .getOrElse(
                loopExpr
              )
            val normalized =
              TypedExprNormalization.normalize(lowered).getOrElse(lowered).void
            out = Some(normalized)
          }
        )
        out.getOrElse(fail("failed to infer normalized expression for loop"))
      }

    assertEquals(
      count(normalizedExpr) { case TypedExpr.Loop(_, _, _) => true },
      1,
      normalizedExpr.reprString
    )
    assertEquals(
      count(normalizedExpr) { case TypedExpr.Recur(_, _, _) => true },
      1,
      normalizedExpr.reprString
    )
    assertEquals(
      countMatch(normalizedExpr),
      1,
      normalizedExpr.reprString
    )
    assertEquals(
      count(normalizedExpr) {
        case TypedExpr.Match(_, branches, _)
            if branches.length == 2 && branches.forall(_.guard.isEmpty) =>
          true
      },
      1,
      normalizedExpr.reprString
    )
  }

  test(
    "normalization rewrites wildcard guarded termination branches into a single match"
  ) {
    val normalizedExpr =
      Par.withEC {
        var out: Option[TypedExpr[Unit]] = None
        TestUtils.testInferred(
          List("""
package Test

def loop(n, cnt):
  loop n:
    case _ if cmp_Int(n, 0) matches LT | EQ:
      cnt
    case _:
      loop(n.sub(1), cnt.add(1))
"""),
          "Test",
          { (pm, mainPack) =>
            val pack = pm.toMap(mainPack)
            val loopExpr =
              pack.lets.find(_._1 == Identifier.Name("loop")) match {
                case Some((_, _, te)) => te
                case None             =>
                  fail(s"missing let loop in ${pack.lets.map(_._1)}")
              }
            val lowered = TypedExprLoopRecurLowering
              .lower(loopExpr)
              .getOrElse(
                loopExpr
              )
            val normalized =
              TypedExprNormalization.normalize(lowered).getOrElse(lowered).void
            out = Some(normalized)
          }
        )
        out.getOrElse(fail("failed to infer normalized expression for loop"))
      }

    assertEquals(
      count(normalizedExpr) { case TypedExpr.Loop(_, _, _) => true },
      1,
      normalizedExpr.reprString
    )
    assertEquals(
      count(normalizedExpr) { case TypedExpr.Recur(_, _, _) => true },
      1,
      normalizedExpr.reprString
    )
    assertEquals(
      countMatch(normalizedExpr),
      1,
      normalizedExpr.reprString
    )
    assertEquals(
      count(normalizedExpr) {
        case TypedExpr.Match(_, branches, _)
            if branches.length == 2 && branches.forall(_.guard.isEmpty) =>
          true
      },
      1,
      normalizedExpr.reprString
    )
  }

  test("test match removed from some examples") {
    checkLast("""
x = _ -> 1
""")(te => assertEquals(countMatch(te), 0))

    checkLast("""
x = 10
y = match x:
  case z: z
""")(te => assertEquals(countMatch(te), 0))

    checkLast("""
x = 10
y = match x:
  case _: 20
""")(te => assertEquals(countMatch(te), 0))
  }

  test("test let removed from some examples") {
    // this should turn into `y = 20` as the last expression
    checkLast("""
x = 10
y = match x:
  case _: 20
""")(te => assertEquals(countLet(te), 0))

    checkLast("""
foo = (
  x = 1
  _ = x
  42
)
""")(te => assertEquals(countLet(te), 0))
  }

  test("test normalization let shadowing bug in lambda") {
    checkLast("""
enum L[a]: E, NE(head: a, tail: L[a])

x = (
  def go(y, z):
    def loop(z):
      loop z:
        case E: y
        case NE(_, t): loop(t)

    loop(z)

  fn1 = z -> go(1, z)
  fn1(NE(1, NE(2, E)))
)
""") { te1 =>
      checkLast("""
enum L[a]: E, NE(head: a, tail: L[a])

x = (
  def go(y, z):
    def loop(z):
      loop z:
        case E: y
        case NE(_, t): loop(t)

    loop(z)

  fn1 = z -> go(1, z)
  fn1(NE(1, NE(2, E)))
)
    """) { te2 =>
        TestUtils.assertValid(te1)
        TestUtils.assertValid(te2)
        assert(
          te1.getType.sameAs(te2.getType),
          s"type mismatch:\n${te1.getType}\n\n!=\n\n${te2.getType}"
        )
        // `void` still includes bindable names, so alpha-equivalent locals
        // (`z` vs `z1`) remain unequal. Normalize that one binder spelling.
        assertEquals(
          te1.reprString.replace("z1", "z"),
          te2.reprString.replace("z1", "z"),
          s"\n${te1.reprString}\n\n!=\n\n${te2.reprString}"
        )
      }
    }
  }

  test("normalization rewrites non-escaping recursive local loop closures") {
    val fnName = Identifier.Name("fn")
    val (unoptimizedExpr, normalizedExpr) = inferUnoptimizedAndNormalizedExpr(
      """
enum L[a]: E, NE(head: a, tail: L[a])

x = (
  def go(y, z, fn):
    def loop(lst):
      recur lst:
        case E: y
        case NE(_, t): fn(loop(t))
    loop(z)

  go(1, NE(2, E), x -> x)
)
""",
      "x"
    )

    assert(
      countLambdaCapturing(unoptimizedExpr, fnName) > 0,
      unoptimizedExpr.reprString
    )
    assertEquals(
      countLambdaCapturing(normalizedExpr, fnName),
      0,
      normalizedExpr.reprString
    )
  }

  test("normalization rewrites non-escaping non-recursive local closures") {
    val capturedName = Identifier.Name("y")
    val (unoptimizedExpr, normalizedExpr) = inferUnoptimizedAndNormalizedExpr(
      """
def use(y: Int) -> Int:
  fn = z -> y.add(z)
  fn(2).add(fn(3))
""",
      "use"
    )

    assert(
      countLambdaCapturing(unoptimizedExpr, capturedName) > 0,
      unoptimizedExpr.reprString
    )
    assertEquals(
      countLambdaCapturing(normalizedExpr, capturedName),
      0,
      normalizedExpr.reprString
    )
  }

  test("closure rewrite keeps normalized non-recursive locals type valid") {
    checkLast(
      """
def use(y: Int) -> Int:
  fn = z -> y.add(z)
  fn(2).add(fn(3))
"""
    )(_ => ())
  }

  test("normalization keeps closures when recursive local loops escape") {
    val fnName = Identifier.Name("fn")
    val (unoptimizedExpr, normalizedExpr) = inferUnoptimizedAndNormalizedExpr(
      """
enum L[a]: E, NE(head: a, tail: L[a])

def makeLoop(fn):
  def loop(lst):
    recur lst:
      case E: 1
      case NE(_, t): fn(loop(t))
  loop
""",
      "makeLoop"
    )

    assert(
      countLambdaCapturing(unoptimizedExpr, fnName) > 0,
      unoptimizedExpr.reprString
    )
    assert(
      countLambdaCapturing(normalizedExpr, fnName) > 0,
      normalizedExpr.reprString
    )
  }

  test("closure rewrite keeps normalized recursive locals type valid") {
    checkLast(
      """
enum L[a]: E, NE(head: a, tail: L[a])

def sum_plus(y: Int, zs: L[Int]) -> Int:
  def loop(lst):
    recur lst:
      case E: y
      case NE(_, t): loop(t).add(y)
  loop(zs)
"""
    )(_ => ())
  }

  test(
    "closure rewrite keeps MatchGuard-shadowed capture types from inner binders"
  ) {
    val xName = Identifier.Name("x")
    val condName = Identifier.Name("cond")
    val fName = Identifier.Name("f")
    val yName = Identifier.Name("y")
    val fnTpe = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val xIntVar = TypedExpr.Local(xName, intTpe, ())
    val xBoolVar = TypedExpr.Local(xName, boolTpe, ())
    val condVar = TypedExpr.Local(condName, intTpe, ())
    val fVar = TypedExpr.Local(fName, fnTpe, ())
    val yVar = TypedExpr.Local(yName, intTpe, ())

    val truePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("True")),
        Nil
      )
    val falsePat: Pattern[(PackageName, Constructor), Type] =
      Pattern.PositionalStruct(
        (PackageName.PredefName, Constructor("False")),
        Nil
      )

    val innerBoolMatch =
      TypedExpr.Match(
        xBoolVar,
        NonEmptyList.of(
          TypedExpr.Branch(truePat, None, int(0))(using Region.empty),
          TypedExpr.Branch(falsePat, None, int(1))(using Region.empty)
        ),
        ()
      )

    val guardedBranch = TypedExpr.Branch.fromGuardNode(
      Pattern.Literal(Lit.fromInt(0)),
      Some(
        TypedExpr.MatchGuard(
          bool(true),
          Pattern.Var(xName): Pattern[(PackageName, Constructor), Type],
          None
        )(using Region.empty)
      ),
      innerBoolMatch
    )(using Region.empty)
    val fallbackBranch =
      branch(Pattern.WildCard, addExpr(xIntVar, yVar))

    val outerLambda =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((yName, intTpe)),
        TypedExpr.App(
          PredefAdd,
          NonEmptyList.of(
            TypedExpr.Match(
              condVar,
              NonEmptyList.of(guardedBranch, fallbackBranch),
              ()
            ),
            yVar
          ),
          intTpe,
          ()
        ),
        ()
      )

    val root =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.of((xName, intTpe), (condName, intTpe)),
        TypedExpr.Let(
          fName,
          outerLambda,
          TypedExpr.App(
            PredefAdd,
            NonEmptyList.of(
              TypedExpr.App(fVar, NonEmptyList.one(int(1)), intTpe, ()),
              TypedExpr.App(fVar, NonEmptyList.one(int(2)), intTpe, ())
            ),
            intTpe,
            ()
          ),
          RecursionKind.NonRecursive,
          ()
        ),
        ()
      )

    val normalized = TypedExprNormalization.normalize(root).getOrElse(root)

    assert(countLambdaCapturing(root, xName) > 0, root.reprString)
    assertEquals(
      countLambdaCapturing(normalized, xName),
      0,
      normalized.reprString
    )
    TestUtils.assertValid(normalized)
  }

  test("closure rewrite keeps MatchGuard-shadowed local calls in inner scope") {
    val xName = Identifier.Name("x")
    val condName = Identifier.Name("cond")
    val fName = Identifier.Name("f")
    val zName = Identifier.Name("z")
    val innerArgName = Identifier.Name("inner")
    val fnTpe = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val xVar = TypedExpr.Local(xName, intTpe, ())
    val condVar = TypedExpr.Local(condName, intTpe, ())
    val outerFVar = TypedExpr.Local(fName, fnTpe, ())
    val zVar = TypedExpr.Local(zName, intTpe, ())
    val innerArgVar = TypedExpr.Local(innerArgName, intTpe, ())
    val outerLambda =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((zName, intTpe)),
        addExpr(xVar, zVar),
        ()
      )
    val shadowLambda =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((innerArgName, intTpe)),
        innerArgVar,
        ()
      )

    def directLocalCall(name: Bindable, arg: Int): TypedExpr[Unit] =
      TypedExpr.App(
        TypedExpr.Local(name, fnTpe, ()),
        NonEmptyList.one(int(arg)),
        intTpe,
        ()
      )

    val guardedBranch = TypedExpr.Branch.fromGuardNode(
      Pattern.Literal(Lit.fromInt(0)),
      Some(
        TypedExpr.MatchGuard(
          shadowLambda,
          Pattern.Var(fName): Pattern[(PackageName, Constructor), Type],
          Some(eqIntExpr(directLocalCall(fName, 1), int(1)))
        )(using Region.empty)
      ),
      directLocalCall(fName, 2)
    )(using Region.empty)
    val fallbackBranch =
      branch(
        Pattern.WildCard,
        TypedExpr.App(outerFVar, NonEmptyList.one(int(3)), intTpe, ())
      )
    val root = TypedExpr.AnnotatedLambda(
      NonEmptyList.of((xName, intTpe), (condName, intTpe)),
      TypedExpr.Let(
        fName,
        outerLambda,
        TypedExpr
          .Match(condVar, NonEmptyList.of(guardedBranch, fallbackBranch), ()),
        RecursionKind.NonRecursive,
        ()
      ),
      ()
    )
    val normalized = TypedExprNormalization.normalize(root).getOrElse(root)

    def findShadowedBranch(
        expr: TypedExpr[Unit]
    ): Option[TypedExpr.Branch[Unit]] =
      expr match {
        case TypedExpr.Match(_, branches, _) =>
          branches.toList
            .find(_.guardBindings.contains(fName))
            .orElse(
              branches.toList.collectFirst(
                Function.unlift(branch => findShadowedBranch(branch.expr))
              )
            )
        case TypedExpr.Generic(_, in) =>
          findShadowedBranch(in)
        case TypedExpr.Annotation(in, _, _) =>
          findShadowedBranch(in)
        case TypedExpr.AnnotatedLambda(_, in, _) =>
          findShadowedBranch(in)
        case TypedExpr.App(fn, args, _, _) =>
          findShadowedBranch(fn).orElse(
            args.toList.collectFirst(Function.unlift(findShadowedBranch))
          )
        case TypedExpr.Let(_, expr0, in, _, _) =>
          findShadowedBranch(expr0).orElse(findShadowedBranch(in))
        case TypedExpr.Loop(args, body, _) =>
          args.toList
            .map(_._2)
            .collectFirst(Function.unlift(findShadowedBranch))
            .orElse(findShadowedBranch(body))
        case TypedExpr.Recur(args, _, _) =>
          args.toList.collectFirst(Function.unlift(findShadowedBranch))
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          None
      }

    def directLocalCallArities(
        expr: TypedExpr[Unit],
        name: Bindable
    ): List[Int] =
      expr match {
        case TypedExpr.App(TypedExpr.Local(`name`, _, _), args, _, _) =>
          args.length :: args.toList.flatMap(directLocalCallArities(_, name))
        case TypedExpr.Generic(_, in) =>
          directLocalCallArities(in, name)
        case TypedExpr.Annotation(in, _, _) =>
          directLocalCallArities(in, name)
        case TypedExpr.AnnotatedLambda(_, in, _) =>
          directLocalCallArities(in, name)
        case TypedExpr.App(fn, args, _, _) =>
          directLocalCallArities(fn, name) ::: args.toList.flatMap(
            directLocalCallArities(_, name)
          )
        case TypedExpr.Let(_, expr0, in, _, _) =>
          directLocalCallArities(expr0, name) ::: directLocalCallArities(
            in,
            name
          )
        case TypedExpr.Loop(args, body, _) =>
          args.toList.flatMap { case (_, init) =>
            directLocalCallArities(init, name)
          } ::: directLocalCallArities(body, name)
        case TypedExpr.Recur(args, _, _) =>
          args.toList.flatMap(directLocalCallArities(_, name))
        case TypedExpr.Match(arg, branches, _) =>
          directLocalCallArities(arg, name) ::: branches.toList.flatMap {
            branch =>
              branch.guardExprIterator.toList.flatMap(
                directLocalCallArities(_, name)
              ) :::
                directLocalCallArities(branch.expr, name)
          }
        case TypedExpr.Local(_, _, _) | TypedExpr.Global(_, _, _, _) |
            TypedExpr.Literal(_, _, _) =>
          Nil
      }

    TestUtils.assertValid(normalized)
    findShadowedBranch(normalized) match {
      case Some(branch) =>
        val innerGuardArities =
          branch.guardNode match {
            case Some(TypedExpr.MatchGuard(_, _, Some(innerGuard))) =>
              directLocalCallArities(innerGuard, fName)
            case _ =>
              fail(
                s"expected MatchGuard with inner predicate, got: ${branch.guardNode}"
              )
          }
        val bodyArities = directLocalCallArities(branch.expr, fName)
        assertEquals(innerGuardArities, List(1), normalized.reprString)
        assertEquals(bodyArities, List(1), normalized.reprString)
      case None =>
        fail(
          s"expected MatchGuard branch that shadows $fName, got: ${normalized.repr}"
        )
    }
  }

  test(
    "normalization keeps closures when non-recursive local functions escape"
  ) {
    val capturedName = Identifier.Name("y")
    val (unoptimizedExpr, normalizedExpr) = inferUnoptimizedAndNormalizedExpr(
      """
def make(y: Int):
  fn = z -> y.add(z)
  fn
""",
      "make"
    )

    assert(
      countLambdaCapturing(unoptimizedExpr, capturedName) > 0,
      unoptimizedExpr.reprString
    )
    assert(
      countLambdaCapturing(normalizedExpr, capturedName) > 0,
      normalizedExpr.reprString
    )
  }

  test(
    "closure rewrite traverses lets loops and recur nodes in recursive bindings"
  ) {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val aName = Identifier.Name("a")
    val iName = Identifier.Name("i")
    val yName = Identifier.Name("y")
    val zName = Identifier.Name("z")
    val wName = Identifier.Name("w")
    val keepName = Identifier.Name("keep")
    val recName = Identifier.Name("r")
    val fnTpe = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val fVar = TypedExpr.Local(fName, fnTpe, ())
    val xVar = TypedExpr.Local(xName, intTpe, ())
    val aVar = TypedExpr.Local(aName, intTpe, ())
    val iVar = TypedExpr.Local(iName, intTpe, ())

    val callFOnA = TypedExpr.App(fVar, NonEmptyList.one(aVar), intTpe, ())
    val callFOnI = TypedExpr.App(fVar, NonEmptyList.one(iVar), intTpe, ())
    val callFOnOne = TypedExpr.App(fVar, NonEmptyList.one(int(1)), intTpe, ())

    val defLoop = TypedExpr.Loop(
      NonEmptyList.one((iName, xVar)),
      TypedExpr.Recur(NonEmptyList.one(callFOnI), intTpe, ()),
      ()
    )

    val defBody = TypedExpr.Let(
      keepName,
      xVar,
      TypedExpr.Let(
        recName,
        TypedExpr.Local(recName, intTpe, ()),
        defLoop,
        RecursionKind.Recursive,
        ()
      ),
      RecursionKind.NonRecursive,
      ()
    )

    val defExpr = TypedExpr.Annotation(
      TypedExpr.AnnotatedLambda(NonEmptyList.one((aName, intTpe)), defBody, ()),
      fnTpe,
      TypedExpr.SubtypeEvidence.same
    )

    val shadowNoChange =
      TypedExpr.Let(fName, int(5), int(6), RecursionKind.NonRecursive, ())
    val shadowChanged =
      TypedExpr.Let(fName, callFOnA, int(7), RecursionKind.NonRecursive, ())
    val shadowRecursive =
      TypedExpr.Let(fName, int(8), int(9), RecursionKind.Recursive, ())

    val annotationNoChange =
      TypedExpr.Annotation(int(10), intTpe, TypedExpr.SubtypeEvidence.same)
    val genericNoChange = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(
        NonEmptyList.one((Type.Var.Bound("qa"), Kind.Type))
      ),
      int(11)
    )
    val lambdaNoChange =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((Identifier.Name("u"), intTpe)),
        int(12),
        ()
      )
    val matchNoChange =
      TypedExpr.Match(
        int(0),
        NonEmptyList.one(branch(Pattern.WildCard, int(0))),
        ()
      )

    val inLoop = TypedExpr.Loop(
      NonEmptyList.one((iName, callFOnOne)),
      TypedExpr.Recur(NonEmptyList.one(callFOnI), intTpe, ()),
      ()
    )

    val inExpr = TypedExpr.Let(
      yName,
      shadowNoChange,
      TypedExpr.Let(
        zName,
        shadowChanged,
        TypedExpr.Let(
          wName,
          shadowRecursive,
          TypedExpr.Let(
            Identifier.Name("ann"),
            annotationNoChange,
            TypedExpr.Let(
              Identifier.Name("gen"),
              genericNoChange,
              TypedExpr.Let(
                Identifier.Name("lam"),
                lambdaNoChange,
                TypedExpr.Let(
                  Identifier.Name("mat"),
                  matchNoChange,
                  inLoop,
                  RecursionKind.NonRecursive,
                  ()
                ),
                RecursionKind.NonRecursive,
                ()
              ),
              RecursionKind.NonRecursive,
              ()
            ),
            RecursionKind.NonRecursive,
            ()
          ),
          RecursionKind.NonRecursive,
          ()
        ),
        RecursionKind.NonRecursive,
        ()
      ),
      RecursionKind.NonRecursive,
      ()
    )

    val root =
      TypedExpr.Let(fName, defExpr, inExpr, RecursionKind.Recursive, ())
    val normalized = TypedExprNormalization.normalize(root)
    assert(normalized.nonEmpty)
    assertEquals(
      countLambdaCapturing(normalized.get, xName),
      0,
      normalized.get.reprString
    )
  }

  test("closure rewrite detects escaping references in loop initializers") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val aName = Identifier.Name("a")
    val iName = Identifier.Name("i")
    val fnTpe = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val fVar = TypedExpr.Local(fName, fnTpe, ())
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.one((iName, fVar)),
      TypedExpr
        .Recur(NonEmptyList.one(TypedExpr.Local(iName, fnTpe, ())), fnTpe, ()),
      ()
    )
    val recExpr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((aName, intTpe)),
      TypedExpr.Local(xName, intTpe, ()),
      ()
    )
    val root =
      TypedExpr.Let(fName, recExpr, loopExpr, RecursionKind.Recursive, ())
    val normalized = TypedExprNormalization.normalize(root)
    assert(normalized.nonEmpty)
    assert(
      countLambdaCapturing(normalized.get, xName) > 0,
      normalized.get.reprString
    )
  }

  test("closure rewrite detects escaping references in recur arguments") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val aName = Identifier.Name("a")
    val iName = Identifier.Name("i")
    val fnTpe = Type.Fun(NonEmptyList.one(intTpe), intTpe)

    val fVar = TypedExpr.Local(fName, fnTpe, ())
    val loopExpr = TypedExpr.Loop(
      NonEmptyList.one((iName, int(0))),
      TypedExpr.Recur(NonEmptyList.one(fVar), fnTpe, ()),
      ()
    )
    val recExpr = TypedExpr.AnnotatedLambda(
      NonEmptyList.one((aName, intTpe)),
      TypedExpr.Local(xName, intTpe, ()),
      ()
    )
    val root =
      TypedExpr.Let(fName, recExpr, loopExpr, RecursionKind.Recursive, ())
    val normalized = TypedExprNormalization.normalize(root)
    assert(normalized.nonEmpty)
    assert(
      countLambdaCapturing(normalized.get, xName) > 0,
      normalized.get.reprString
    )
  }

  test("closure rewrite falls back when recursive binding is not a lambda") {
    val fName = Identifier.Name("f")
    val xName = Identifier.Name("x")
    val fnTpe = Type.Fun(NonEmptyList.one(intTpe), intTpe)
    val fVar = TypedExpr.Local(fName, fnTpe, ())
    val root = TypedExpr.Let(
      fName,
      TypedExpr.Local(xName, fnTpe, ()),
      TypedExpr.App(fVar, NonEmptyList.one(int(1)), intTpe, ()),
      RecursionKind.Recursive,
      ()
    )
    assert(TypedExprNormalization.normalize(root).nonEmpty)
  }

  test("toArgsBody always terminates") {
    forAll(Gen.choose(0, 10), genTypedExpr) { (arity, te) =>
      // this is a pretty weak test.
      assert(TypedExpr.toArgsBody(arity, te) ne null)
    }
  }

  private object RecursiveTraverseTypeOracle {
    def traverse[F[_]: Applicative, A](
        self: TypedExpr[A]
    )(fn: Type => F[Type]): F[TypedExpr[A]] =
      self match {
        case gen @ TypedExpr.Generic(quant, expr) =>
          // params shadow below, so they are not free values
          // and can easily create bugs if passed into fn
          val params = quant.vars
          val shadowed: Set[Type.Var.Bound] =
            params.toList.iterator.map(_._1).toSet
          val shadowFn: Type => F[Type] = {
            case tvar @ Type.TyVar(v: Type.Var.Bound) if shadowed(v) =>
              Applicative[F].pure(tvar)
            case notShadowed =>
              fn(notShadowed)
          }

          val paramsF = params.traverse_(v => fn(Type.TyVar(v._1)))
          (paramsF *> fn(gen.getType) *> traverse(expr)(shadowFn))
            .map(TypedExpr.Generic(quant, _))
        case TypedExpr.Annotation(of, tpe, qev) =>
          (
            traverse(of)(fn),
            fn(tpe),
            qev.traverseProof(
              SubtypeProof.traverseWitnesses(_)((t, _) => fn(t))
            )
          ).mapN(TypedExpr.Annotation(_, _, _))
        case lam @ TypedExpr.AnnotatedLambda(args, res, tag) =>
          val a1 = args.traverse { case (n, t) => fn(t).map(n -> _) }
          fn(lam.getType) *> (a1, traverse(res)(fn)).mapN {
            TypedExpr.AnnotatedLambda(_, _, tag)
          }
        case TypedExpr.Local(v, tpe, tag) =>
          fn(tpe).map(TypedExpr.Local(v, _, tag))
        case TypedExpr.Global(p, v, tpe, tag) =>
          fn(tpe).map(TypedExpr.Global(p, v, _, tag))
        case TypedExpr.App(f, args, tpe, tag) =>
          (traverse(f)(fn), args.traverse(traverse(_)(fn)), fn(tpe))
            .mapN {
              TypedExpr.App(_, _, _, tag)
            }
        case TypedExpr.Let(v, exp, in, rec, tag) =>
          (traverse(exp)(fn), traverse(in)(fn)).mapN {
            TypedExpr.Let(v, _, _, rec, tag)
          }
        case TypedExpr.Loop(args, body, tag) =>
          (
            args.traverse { case (v, expr) =>
              traverse(expr)(fn).map((v, _))
            },
            traverse(body)(fn)
          ).mapN {
            TypedExpr.Loop(_, _, tag)
          }
        case TypedExpr.Recur(args, tpe, tag) =>
          (args.traverse(traverse(_)(fn)), fn(tpe)).mapN {
            TypedExpr.Recur(_, _, tag)
          }
        case TypedExpr.Literal(lit, tpe, tag) =>
          fn(tpe).map(TypedExpr.Literal(lit, _, tag))
        case TypedExpr.Match(expr, branches, tag) =>
          // all branches have the same type:
          val tbranch = branches.traverse { branch =>
            // a MatchGuard's pattern, then its argument, then its inner guard
            val guardF: F[Option[TypedExpr.BranchGuard[A]]] =
              branch.guardNode.traverse {
                case TypedExpr.BoolGuard(guard) =>
                  traverse(guard)(fn).map(TypedExpr.BoolGuard(_))
                case mg @ TypedExpr.MatchGuard(arg, pattern, inner) =>
                  (
                    pattern.traverseType(fn),
                    traverse(arg)(fn),
                    inner.traverse(traverse(_)(fn))
                  ).mapN { (pattern1, arg1, inner1) =>
                    TypedExpr.MatchGuard(arg1, pattern1, inner1)(using
                      mg.patternRegion
                    )
                  }
              }
            (
              branch.pattern.traverseType(fn),
              guardF,
              traverse(branch.expr)(fn)
            ).mapN { (pattern, guard, expr1) =>
              TypedExpr.Branch.fromGuardNode(pattern, guard, expr1)(using
                branch.patternRegion
              )
            }
          }
          (traverse(expr)(fn), tbranch).mapN(TypedExpr.Match(_, _, tag))
      }
  }

  private object RecursiveTraverseOracle {
    // a branch's guard expressions in the order traverse visits them: a
    // MatchGuard's argument, then its inner guard
    private def guardExprs[T](branch: TypedExpr.Branch[T]): List[TypedExpr[T]] =
      branch.guardNode match {
        case None                                      => Nil
        case Some(TypedExpr.BoolGuard(guard))          => guard :: Nil
        case Some(TypedExpr.MatchGuard(arg, _, inner)) => arg :: inner.toList
      }

    private def traverseGuard[F[_]: Applicative, T, S](
        guard: TypedExpr.BranchGuard[T]
    )(fn: TypedExpr[T] => F[TypedExpr[S]]): F[TypedExpr.BranchGuard[S]] =
      guard match {
        case TypedExpr.BoolGuard(expr) =>
          fn(expr).map(TypedExpr.BoolGuard(_))
        case mg @ TypedExpr.MatchGuard(arg, pattern, inner) =>
          (fn(arg), inner.traverse(fn)).mapN { (arg1, inner1) =>
            TypedExpr.MatchGuard(arg1, pattern, inner1)(using mg.patternRegion)
          }
      }

    def traverse[F[_]: Applicative, T, S](
        typedExprT: TypedExpr[T]
    )(fn: T => F[S]): F[TypedExpr[S]] =
      typedExprT match {
        case TypedExpr.Generic(params, expr) =>
          traverse(expr)(fn).map(TypedExpr.Generic(params, _))
        case TypedExpr.Annotation(of, tpe, qev) =>
          traverse(of)(fn).map(TypedExpr.Annotation(_, tpe, qev))
        case TypedExpr.AnnotatedLambda(args, res, tag) =>
          (traverse(res)(fn), fn(tag)).mapN {
            TypedExpr.AnnotatedLambda(args, _, _)
          }
        case TypedExpr.Local(v, tpe, tag) =>
          fn(tag).map(TypedExpr.Local(v, tpe, _))
        case TypedExpr.Global(p, v, tpe, tag) =>
          fn(tag).map(TypedExpr.Global(p, v, tpe, _))
        case TypedExpr.App(f, args, tpe, tag) =>
          (
            traverse(f)(fn),
            args.traverse(arg => traverse(arg)(fn)),
            fn(tag)
          ).mapN {
            TypedExpr.App(_, _, tpe, _)
          }
        case TypedExpr.Let(v, exp, in, rec, tag) =>
          (traverse(exp)(fn), traverse(in)(fn), fn(tag)).mapN {
            TypedExpr.Let(v, _, _, rec, _)
          }
        case TypedExpr.Loop(args, body, tag) =>
          (
            args.traverse { case (v, expr) =>
              traverse(expr)(fn).map((v, _))
            },
            traverse(body)(fn),
            fn(tag)
          ).mapN {
            TypedExpr.Loop(_, _, _)
          }
        case TypedExpr.Recur(args, tpe, tag) =>
          (args.traverse(arg => traverse(arg)(fn)), fn(tag)).mapN {
            TypedExpr.Recur(_, tpe, _)
          }
        case TypedExpr.Literal(lit, tpe, tag) =>
          fn(tag).map(TypedExpr.Literal(lit, tpe, _))
        case TypedExpr.Match(expr, branches, tag) =>
          val tbranch = branches.traverse { branch =>
            (
              branch.guardNode.traverse(guard =>
                traverseGuard(guard)(expr => traverse(expr)(fn))
              ),
              traverse(branch.expr)(fn)
            ).mapN { (guard, expr1) =>
              TypedExpr.Branch.fromGuardNode(
                branch.pattern,
                guard,
                expr1
              )(using branch.patternRegion)
            }
          }
          (traverse(expr)(fn), tbranch, fn(tag)).mapN {
            (expr1, branches1, tag1) =>
              TypedExpr.Match(expr1, branches1, tag1)
          }
      }

    def traverseUp[F[_]: Monad, A](
        te: TypedExpr[A]
    )(fn: TypedExpr[A] => F[TypedExpr[A]]): F[TypedExpr[A]] = {
      // be careful not to mistake loop with fn
      def loop(term: TypedExpr[A]): F[TypedExpr[A]] = traverseUp(term)(fn)
      val mon = Monad[F]

      te match {
        case TypedExpr.Generic(params, expr) =>
          loop(expr).flatMap { fx =>
            fn(TypedExpr.Generic(params, fx))
          }
        case TypedExpr.Annotation(of, tpe, qev) =>
          loop(of).flatMap { o2 =>
            fn(TypedExpr.Annotation(o2, tpe, qev))
          }
        case TypedExpr.AnnotatedLambda(args, res, tag) =>
          loop(res).flatMap { res1 =>
            fn(TypedExpr.AnnotatedLambda(args, res1, tag))
          }
        case v @ (TypedExpr.Global(_, _, _, _) | TypedExpr.Local(_, _, _) |
            TypedExpr.Literal(_, _, _)) =>
          fn(v)
        case TypedExpr.App(f, args, tpe, tag) =>
          mon
            .map2(loop(f), args.traverse(loop(_))) { (f1, args1) =>
              TypedExpr.App(f1, args1, tpe, tag)
            }
            .flatMap(fn)
        case TypedExpr.Let(v, exp, in, rec, tag) =>
          mon
            .map2(loop(exp), loop(in)) { (exp1, in1) =>
              TypedExpr.Let(v, exp1, in1, rec, tag)
            }
            .flatMap(fn)
        case TypedExpr.Loop(args, body, tag) =>
          mon
            .map2(
              args.traverse { case (v, expr) =>
                loop(expr).map((v, _))
              },
              loop(body)
            ) { (args1, body1) =>
              TypedExpr.Loop(args1, body1, tag)
            }
            .flatMap(fn)
        case TypedExpr.Recur(args, tpe, tag) =>
          args.traverse(loop(_)).map(TypedExpr.Recur(_, tpe, tag)).flatMap(fn)
        case TypedExpr.Match(expr, branches, tag) =>
          val tbranch = branches.traverse { branch =>
            mon.map2(
              branch.guardNode.traverse(traverseGuard(_)(loop)),
              loop(branch.expr)
            ) { (guard, expr1) =>
              TypedExpr.Branch.fromGuardNode(
                branch.pattern,
                guard,
                expr1
              )(using branch.patternRegion)
            }
          }
          mon
            .map2(loop(expr), tbranch) { (expr1, branches1) =>
              TypedExpr.Match(expr1, branches1, tag)
            }
            .flatMap(fn)
      }
    }

    def foldLeft[A, B](typedExprA: TypedExpr[A], b: B)(f: (B, A) => B): B =
      typedExprA match {
        case TypedExpr.Generic(_, e) =>
          foldLeft(e, b)(f)
        case TypedExpr.Annotation(e, _, _) =>
          foldLeft(e, b)(f)
        case TypedExpr.AnnotatedLambda(_, e, tag) =>
          val b1 = foldLeft(e, b)(f)
          f(b1, tag)
        case n: TypedExpr.Name[A] =>
          f(b, n.tag)
        case TypedExpr.App(fn, args, _, tag) =>
          val b1 = foldLeft(fn, b)(f)
          val b2 = args.foldLeft(b1)((bnext, a) => foldLeft(a, bnext)(f))
          f(b2, tag)
        case TypedExpr.Let(_, exp, in, _, tag) =>
          val b1 = foldLeft(exp, b)(f)
          val b2 = foldLeft(in, b1)(f)
          f(b2, tag)
        case TypedExpr.Loop(args, body, tag) =>
          val b1 = args.foldLeft(b) { case (bnext, (_, expr)) =>
            foldLeft(expr, bnext)(f)
          }
          val b2 = foldLeft(body, b1)(f)
          f(b2, tag)
        case TypedExpr.Recur(args, _, tag) =>
          val b1 = args.foldLeft(b)((bnext, a) => foldLeft(a, bnext)(f))
          f(b1, tag)
        case TypedExpr.Literal(_, _, tag) =>
          f(b, tag)
        case TypedExpr.Match(arg, branches, tag) =>
          val b1 = foldLeft(arg, b)(f)
          val b2 = branches.foldLeft(b1) { case (bnext, branch) =>
            val bnext1 =
              guardExprs(branch).foldLeft(bnext)((b, guard) =>
                foldLeft(guard, b)(f)
              )
            foldLeft(branch.expr, bnext1)(f)
          }
          f(b2, tag)
      }

    def foldRight[A, B](typedExprA: TypedExpr[A], lb: Eval[B])(
        f: (A, Eval[B]) => Eval[B]
    ): Eval[B] = typedExprA match {
      case TypedExpr.Generic(_, e) =>
        foldRight(e, lb)(f)
      case TypedExpr.Annotation(e, _, _) =>
        foldRight(e, lb)(f)
      case TypedExpr.AnnotatedLambda(_, e, tag) =>
        val lb1 = f(tag, lb)
        foldRight(e, lb1)(f)
      case n: TypedExpr.Name[A] =>
        f(n.tag, lb)
      case TypedExpr.App(fn, args, _, tag) =>
        val b1 = f(tag, lb)
        val b2 = args.toList.foldRight(b1)((a, bnext) => foldRight(a, bnext)(f))
        foldRight(fn, b2)(f)
      case TypedExpr.Let(_, exp, in, _, tag) =>
        val b1 = f(tag, lb)
        val b2 = foldRight(in, b1)(f)
        foldRight(exp, b2)(f)
      case TypedExpr.Loop(args, body, tag) =>
        val b1 = f(tag, lb)
        val b2 = foldRight(body, b1)(f)
        args.toList.foldRight(b2) { case ((_, expr), bnext) =>
          foldRight(expr, bnext)(f)
        }
      case TypedExpr.Recur(args, _, tag) =>
        val b1 = f(tag, lb)
        args.toList.foldRight(b1)((a, bnext) => foldRight(a, bnext)(f))
      case TypedExpr.Literal(_, _, tag) =>
        f(tag, lb)
      case TypedExpr.Match(arg, branches, tag) =>
        val b1 = f(tag, lb)
        val b2 = branches.foldRight(b1) { case (branch, bnext) =>
          val bnext1 = foldRight(branch.expr, bnext)(f)
          guardExprs(branch).foldRight(bnext1)((guard, b) =>
            foldRight(guard, b)(f)
          )
        }
        foldRight(arg, b2)(f)
    }

    def map[A, B](te: TypedExpr[A])(fn: A => B): TypedExpr[B] =
      te match {
        case TypedExpr.Generic(tv, in) =>
          TypedExpr.Generic(tv, map(in)(fn))
        case TypedExpr.Annotation(term, tpe, qev) =>
          TypedExpr.Annotation(map(term)(fn), tpe, qev)
        case TypedExpr.AnnotatedLambda(args, expr, tag) =>
          TypedExpr.AnnotatedLambda(args, map(expr)(fn), fn(tag))
        case l @ TypedExpr.Local(_, _, _) =>
          l.copy(tag = fn(l.tag))
        case g @ TypedExpr.Global(_, _, _, _) =>
          g.copy(tag = fn(g.tag))
        case TypedExpr.App(fnT, args, tpe, tag) =>
          TypedExpr.App(map(fnT)(fn), args.map(map(_)(fn)), tpe, fn(tag))
        case TypedExpr.Let(b, e, in, r, t) =>
          TypedExpr.Let(b, map(e)(fn), map(in)(fn), r, fn(t))
        case TypedExpr.Loop(args, body, tag) =>
          TypedExpr.Loop(
            args.map { case (b, expr) => (b, map(expr)(fn)) },
            map(body)(fn),
            fn(tag)
          )
        case TypedExpr.Recur(args, tpe, tag) =>
          TypedExpr.Recur(args.map(a => map(a)(fn)), tpe, fn(tag))
        case lit @ TypedExpr.Literal(_, _, _) =>
          lit.copy(tag = fn(lit.tag))
        case TypedExpr.Match(arg, branches, tag) =>
          TypedExpr.Match(
            map(arg)(fn),
            branches.map { branch =>
              TypedExpr.Branch.fromGuardNode(
                branch.pattern,
                branch.guardNode.map(guard =>
                  traverseGuard[Id, A, B](guard)(expr => map(expr)(fn))
                ),
                map(branch.expr)(fn)
              )(using branch.patternRegion)
            },
            fn(tag)
          )
      }
  }

  private def deepLetChain(depth: Int): TypedExpr[Int] = {
    val intT = Type.IntType
    var cursor: TypedExpr[Int] =
      TypedExpr.Local(Identifier.Name("base"), intT, -1)
    var idx = depth - 1
    while (idx >= 0) {
      val name = Identifier.Name(s"n$idx")
      val rhs = TypedExpr.Literal(Lit.fromInt(idx), intT, idx)
      cursor = TypedExpr.Let(name, rhs, cursor, RecursionKind.NonRecursive, idx)
      idx = idx - 1
    }
    cursor
  }

  private def deepAppChain(depth: Int): TypedExpr[Int] = {
    val intT = Type.IntType
    val fnT = Type.Fun(NonEmptyList.one(intT), intT)
    var cursor: TypedExpr[Int] =
      TypedExpr.Local(Identifier.Name("f"), fnT, -1)
    var idx = 0
    while (idx < depth) {
      val arg = TypedExpr.Literal(Lit.fromInt(idx), intT, idx)
      cursor = TypedExpr.App(cursor, NonEmptyList.one(arg), intT, idx)
      idx = idx + 1
    }
    cursor
  }

  private def deepRightApp2Chain(depth: Int): TypedExpr[Int] = {
    val intT = Type.IntType
    val fnT = Type.Fun(NonEmptyList.of(intT, intT), intT)
    var cursor: TypedExpr[Int] =
      TypedExpr.Local(Identifier.Name("z"), intT, -1)
    var idx = depth - 1
    while (idx >= 0) {
      val fn = TypedExpr.Local(Identifier.Name(s"f$idx"), fnT, idx)
      val arg = TypedExpr.Literal(Lit.fromInt(idx), intT, idx)
      cursor = TypedExpr.App(fn, NonEmptyList.of(arg, cursor), intT, idx)
      idx = idx - 1
    }
    cursor
  }

  // ((base: Int): Int)...: deep nesting that map walks by recursion, not by
  // one of its App or Let loops. (A deep lambda chain would not do: getType
  // recurses through lambdas.)
  private def deepAnnotationChain(depth: Int): TypedExpr[Int] = {
    val intT = Type.IntType
    var cursor: TypedExpr[Int] =
      TypedExpr.Local(Identifier.Name("base"), intT, -1)
    var idx = 0
    while (idx < depth) {
      cursor =
        TypedExpr.Annotation(cursor, intT, TypedExpr.SubtypeEvidence.same)
      idx = idx + 1
    }
    cursor
  }

  Platform.onJvm(
    test("TypedExpr map is stack safe on deep annotation nesting") {
      val depth = 12000
      @volatile var result
          : Either[Throwable, (TypedExpr[Int], TypedExpr[Int])] =
        Left(new IllegalStateException("did not run"))

      val thread = new Thread(
        null,
        new Runnable {
          def run(): Unit =
            result =
              try {
                val expr = deepAnnotationChain(depth)
                Right((expr.map(_ + 1), expr.traverse[Id, Int](_ + 1)))
              } catch {
                case t: Throwable => Left(t)
              }
        },
        "typed-expr-map-small-stack",
        96L * 1024L
      )
      thread.start()
      thread.join()

      result match {
        case Right((mapped, traversed)) =>
          assertEquals(mapped, traversed)
          assertEquals(mapped.foldLeft(0)((count, _) => count + 1), 1)
        case Left(err) =>
          val trace = err.getStackTrace.iterator.take(40).mkString("\n")
          fail(s"map failed on a deep annotation chain: $err\n$trace")
      }
    }
  )

  test("TypedExpr traverse/map/folds match recursive oracle") {
    forAll(genTypedExprInt, Gen.choose(0, 1000)) { (te, seed) =>
      val mapFn: Int => Int = i => (i * 31) + seed
      assertEquals(te.map(mapFn), RecursiveTraverseOracle.map(te)(mapFn))

      val foldFn: (Int, Int) => Int = (acc, i) => (acc * 17) + i + 1
      assertEquals(
        te.foldLeft(seed)(foldFn),
        RecursiveTraverseOracle.foldLeft(te, seed)(foldFn)
      )

      val foldRightFn: (Int, Eval[Int]) => Eval[Int] =
        (i, eb) => eb.map(b => (b * 13) ^ (i + seed))
      assertEquals(
        te.foldRight(Eval.now(seed))(foldRightFn).value,
        RecursiveTraverseOracle.foldRight(te, Eval.now(seed))(foldRightFn).value
      )

      type W[X] = Writer[List[Int], X]
      val traverseFn: Int => W[Int] = i => Writer(List(i), i + seed)
      assertEquals(
        te.traverse(traverseFn).run,
        RecursiveTraverseOracle.traverse(te)(traverseFn).run
      )
    }
  }

  test("TypedExpr.traverseUp matches recursive oracle with Writer[Chain, _]") {
    forAll(genTypedExprInt) { te =>
      type W[X] = Writer[Chain[TypedExpr[Int]], X]
      val record: TypedExpr[Int] => W[TypedExpr[Int]] =
        t => Writer(Chain.one(t), t)

      val got = te.traverseUp[W](record).run
      val expected = RecursiveTraverseOracle.traverseUp(te)(record).run
      assertEquals(got, expected)
    }
  }

  Platform.onJvm(
    test(
      "TypedExpr traverseUp/traverse/map/folds are stack safe on deep let/app trees"
    ) {
      val depth =
        sys.props.get("repro.typedExprTraverseDepth").fold(12000)(_.toInt)
      val stackBytes =
        sys.props.get("repro.stackBytes").fold(96L * 1024L)(_.toLong)

      @volatile var failure: Option[Throwable] = None

      val thread = new Thread(
        null,
        new Runnable {
          def run(): Unit =
            try {
              val letExpr = deepLetChain(depth)
              val appExpr = deepAppChain(depth)

              def runChecks(label: String, expr: TypedExpr[Int]): Unit = {
                val mapped = expr.map(_ + 1)
                val traversed: TypedExpr[Int] = expr.traverse[Id, Int](_ + 1)
                val traversedType: TypedExpr[Int] =
                  expr.traverseType[Id](identity)
                type W[X] = Writer[Int, X]
                val (traverseUpCount, traverseUpRes) =
                  expr.traverseUp[W](t => Writer(1, t)).run

                val expectedTagCount = (2 * depth) + 1
                val leftCount = expr.foldLeft(0)((count, _) => count + 1)
                val rightCount =
                  expr.foldRight(Eval.now(0))((_, eb) => eb.map(_ + 1)).value
                val mappedCount = mapped.foldLeft(0)((count, _) => count + 1)
                val traversedCount =
                  traversed.foldLeft(0)((count, _) => count + 1)
                val traversedTypeCount =
                  traversedType.foldLeft(0)((count, _) => count + 1)
                val traverseUpResCount =
                  traverseUpRes.foldLeft(0)((count, _) => count + 1)
                assertEquals(leftCount, expectedTagCount, label)
                assertEquals(rightCount, expectedTagCount, label)
                assertEquals(mappedCount, expectedTagCount, label)
                assertEquals(traversedCount, expectedTagCount, label)
                assertEquals(traversedTypeCount, expectedTagCount, label)
                assertEquals(traverseUpCount, expectedTagCount, label)
                assertEquals(traverseUpResCount, expectedTagCount, label)
              }

              runChecks("let", letExpr)
              runChecks("app", appExpr)
            } catch {
              case t: Throwable =>
                failure = Some(t)
            }
        },
        "typed-expr-traverse-small-stack",
        stackBytes
      )

      thread.start()
      thread.join()

      failure match {
        case Some(so: StackOverflowError) =>
          val trace = so.getStackTrace.iterator.take(40).mkString("\n")
          fail(
            s"TypedExpr traverse/map/folds overflowed on deep trees (depth=$depth, stackBytes=$stackBytes)\n$trace"
          )
        case Some(other) =>
          val trace = other.getStackTrace.iterator.take(40).mkString("\n")
          fail(s"unexpected failure: $other\n$trace")
        case None =>
          ()
      }
    }
  )

  Platform.onJvm(
    test(
      "TypedExpr recursive app utilities are stack safe on right-deep binary app chains"
    ) {
      val depth = sys.props.get("repro.typedExprApp2Depth").fold(4000)(_.toInt)
      val stackBytes =
        sys.props.get("repro.stackBytes").fold(96L * 1024L)(_.toLong)

      @volatile var failure: Option[Throwable] = None

      val thread = new Thread(
        null,
        new Runnable {
          def run(): Unit =
            try {
              val expr = deepRightApp2Chain(depth)
              val expectedNameCount = depth + 1

              assertEquals(expr.size, (2 * depth) + 1)
              assertEquals(expr.freeVarsDup.length, expectedNameCount)
              assertEquals(expr.allVarsDup.length, expectedNameCount)
              assert(expr.allTypes(Type.IntType))
              assert(TypedExpr.eqTypedExpr(using Eq[Int]).eqv(expr, expr))

              val missing = Identifier.Name("missing")
              val subRes =
                TypedExpr.substituteAll(Map(missing -> missing), expr)
              assert(TypedExpr.eqTypedExpr(using Eq[Int]).eqv(subRes, expr))

              val tsub = TypedExpr.substituteTypeVar(
                expr,
                Map((Type.Var.Bound("a"): Type.Var) -> Type.IntType)
              )
              assertEquals(tsub.size, expr.size)
              assertEquals(expr.map(_ + 1).size, expr.size)

              val quantified: TypedExpr[Int] =
                TypedExpr.quantify[Id, Int](
                  Map.empty,
                  TypedExpr.Rho.assertRho(expr),
                  (_: Type.Meta) => None,
                  (_: Type.Meta, _: Type.Tau) => ()
                )
              assertEquals(quantified.size, expr.size)
            } catch {
              case t: Throwable =>
                failure = Some(t)
            }
        },
        "typed-expr-app2-small-stack",
        stackBytes
      )

      thread.start()
      thread.join()

      failure match {
        case Some(so: StackOverflowError) =>
          val trace = so.getStackTrace.iterator.take(40).mkString("\n")
          fail(
            s"TypedExpr recursive app utilities overflowed on right-deep app2 chains (depth=$depth, stackBytes=$stackBytes)\n$trace"
          )
        case Some(other) =>
          val trace = other.getStackTrace.iterator.take(40).mkString("\n")
          fail(s"unexpected failure: $other\n$trace")
        case None =>
          ()
      }
    }
  )

  test("TypedExpr.fold matches traverse") {
    def law[A, B](init: A, te: TypedExpr[B])(fn: (A, B) => A) = {
      type StateA[X] = State[A, X]
      val viaFold = te.foldLeft(init)(fn)
      val viaTraverse = te.traverse_[StateA, Unit] { b =>
        for {
          i <- State.get[A]
          i1 = fn(i, b)
          _ <- State.set(i1)
        } yield ()
      }

      assertEquals(viaFold, viaTraverse.runS(init).value, s"${te.repr}")
    }

    def lawR[A, B](te: TypedExpr[B], a: A)(fn: (B, A) => A) = {
      type StateA[X] = State[A, X]
      val viaFold = te
        .foldRight(cats.Eval.now(a))((b, r) => r.map(j => fn(b, j)))
        .value
      val viaTraverse: State[A, Unit] = te.traverse_[StateA, Unit] { b =>
        for {
          i <- State.get[A]
          i1 = fn(b, i)
          _ <- State.set(i1)
        } yield ()
      }

      assertEquals(viaFold, viaTraverse.runS(a).value, s"${te.repr}")
    }

    forAll(genTypedExprInt, Gen.choose(0, 1000)) { (te, init) =>
      // make a commutative int function
      law(init, te)((a, b) => (a + 1) * b)
      lawR(te, init)((a, b) => (a + 1) + b)
      law(init, te)((a, b) => a + b)
    }
  }

  test("foldMap from traverse matches foldMap") {
    import cats.data.Const
    import cats.Monoid

    def law[A, B: Monoid](te: TypedExpr[A])(fn: A => B) = {
      type ConstB[X] = Const[B, X]
      val viaFold = te.foldMap(fn)
      val viaTraverse: Const[B, Unit] = te
        .traverse[ConstB, Unit] { b =>
          Const[B, Unit](fn(b))
        }
        .void

      assertEquals(viaFold, viaTraverse.getConst, s"${te.repr}")
    }

    val propInt = forAll(genTypedExprChar, arbitrary[Char => Int])(law(_)(_))
    // non-commutative
    val propString =
      forAll(genTypedExprChar, arbitrary[Char => String])(law(_)(_))

    val lamconst: TypedExpr[String] =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.one((Identifier.Name("x"), intTpe)),
        int(1).as("a"),
        "b"
      )

    assertEquals(lamconst.foldMap(identity), "ab")
    assertEquals(lamconst.traverse(a => Const[String, Unit](a)).getConst, "ab")
    Prop.all(propInt, propString)
  }

  test("TypedExpr.traverse.void matches traverse_") {
    import cats.data.Const
    forAll(genTypedExprInt, arbitrary[Int => String]) { (te, fn) =>
      assertEquals(
        te.traverse(i => Const[String, Unit](fn(i))).void,
        te.traverse_(i => Const[String, Unit](fn(i)))
      )
    }
  }

  test("TypedExpr.foldRight matches foldRight for commutative funs") {
    forAll(genTypedExprInt, Gen.choose(0, 1000)) { (te, init) =>
      val right =
        te.foldRight(cats.Eval.now(init))((i, ej) => ej.map(_ + i)).value
      val left = te.foldLeft(init)(_ + _)
      assertEquals(right, left)
    }
  }

  test("TypedExpr.foldRight matches foldRight for non-commutative funs") {
    forAll(genTypedExprInt) { te =>
      val right = te
        .foldRight(cats.Eval.now("")) { (i, ej) =>
          ej.map(j => i.toString + j)
        }
        .value
      val left = te.foldLeft("")((i, j) => i + j.toString)
      assertEquals(right, left)
    }
  }

  test("TypedExpr.map matches traverse with Id") {
    forAll(genTypedExprInt, arbitrary[Int => Int]) { (te, fn) =>
      assertEquals(te.map(fn), te.traverse[cats.Id, Int](fn))
    }
  }

  test("freeTyVars is a superset of the frees in the outer type") {
    forAll(genTypedExpr) { te =>
      assert(
        Type
          .freeTyVars(te.getType :: Nil)
          .toSet
          .subsetOf(
            te.freeTyVars.toSet
          )
      )
    }
  }

  test("TypedExpr.zonkMeta zonks the witnesses of a subtype proof") {
    import SubtypeProof.Derivation.{ExistsRight, ForallLeft, Same, Trans}

    val k = Kind.Type
    val m1 = Type.Meta(
      k,
      1001L,
      existential = false,
      level = 0,
      RefSpace.constRef(None)
    )
    val m2 = Type.Meta(
      k,
      1002L,
      existential = true,
      level = 0,
      RefSpace.constRef(None)
    )
    val proof: SubtypeProof = Trans(
      Type.TyMeta(m1),
      ForallLeft(NonEmptyList.one(Type.TyMeta(m1)), Same),
      ExistsRight(NonEmptyList.one(Type.TyMeta(m2)), Same)
    )
    val te: TypedExpr[Unit] = TypedExpr.Annotation(
      TypedExpr.Local(Identifier.Name("x"), Type.TyMeta(m1), ()),
      Type.TyMeta(m2),
      TypedExpr.SubtypeEvidence(proof)
    )

    val zonked = TypedExpr.zonkMeta[cats.Id, Unit](te) { m =>
      if (m.id == m1.id) Some(Type.Tau(Type.IntType))
      else if (m.id == m2.id) Some(Type.Tau(Type.StrType))
      else None
    }

    zonked match {
      case TypedExpr.Annotation(
            TypedExpr.Local(_, localTpe, _),
            coerce,
            TypedExpr.SubtypeEvidence.Proved(proof1)
          ) =>
        assertEquals(localTpe, Type.IntType)
        assertEquals(coerce, Type.StrType)
        assertEquals(
          SubtypeProof.witnesses(proof1).map(_._1).toList,
          List[Type](Type.IntType, Type.IntType, Type.StrType)
        )
      case other =>
        fail(s"expected annotation with evidence, got: ${other.reprString}")
    }

    assertEquals(
      Type.metaTvs(zonked.allTypes.toList),
      SortedSet.empty[Type.Meta]
    )
  }

  test("TypedExpr.zonkMeta zonks MatchGuard guard-pattern annotation types") {
    val meta = Type.Meta(
      Kind.Type,
      3001L,
      existential = false,
      level = 0,
      RefSpace.constRef(None)
    )
    val guardPattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.WildCard, Type.TyMeta(meta))
    val branch = TypedExpr.Branch.fromGuardNode(
      Pattern.WildCard,
      Some(
        TypedExpr.MatchGuard(
          int(0),
          guardPattern,
          None
        )(using Region.empty)
      ),
      int(1)
    )(using Region.empty)
    val expr: TypedExpr[Unit] =
      TypedExpr.Match(int(2), NonEmptyList.one(branch), ())

    val zonked = TypedExpr.zonkMeta[cats.Id, Unit](expr) { m =>
      if (m.id == meta.id) Some(Type.Tau(Type.IntType)) else None
    }

    zonked match {
      case TypedExpr.Match(_, NonEmptyList(branch1, Nil), _) =>
        branch1.guardNode match {
          case Some(
                TypedExpr.MatchGuard(
                  _,
                  Pattern.Annotation(Pattern.WildCard, annTpe),
                  None
                )
              ) =>
            assertEquals(annTpe: Type, Type.IntType)
          case other =>
            fail(
              s"expected MatchGuard with zonked annotated wildcard pattern, got: $other"
            )
        }
      case other =>
        fail(
          s"expected single-branch match after zonking, got: ${other.reprString}"
        )
    }
  }

  test(
    "TypedExpr.quantify quantifies MatchGuard guard-pattern annotation metas"
  ) {
    val meta = Type.Meta(
      Kind.Type,
      3002L,
      existential = false,
      level = 0,
      RefSpace.constRef(None)
    )
    val guardPattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.WildCard, Type.TyMeta(meta))
    val branch = TypedExpr.Branch.fromGuardNode(
      Pattern.WildCard,
      Some(
        TypedExpr.MatchGuard(
          int(0),
          guardPattern,
          None
        )(using Region.empty)
      ),
      int(1)
    )(using Region.empty)
    val rho = TypedExpr.Rho.assertRho(
      TypedExpr.Match(int(2), NonEmptyList.one(branch), ())
    )

    type S[A] = State[Map[Type.Meta, Type.Tau], A]
    val readFn: Type.Meta => S[Option[Type.Tau]] = m => State.inspect(_.get(m))
    val writeFn: (Type.Meta, Type.Tau) => S[Unit] =
      (m, t) => State.modify(_.updated(m, t))

    val quantified =
      TypedExpr
        .quantify[S, Unit](
          Map.empty,
          rho,
          readFn,
          writeFn
        )
        .runA(Map.empty)
        .value

    quantified match {
      case TypedExpr.Generic(
            quant,
            TypedExpr.Match(_, NonEmptyList(branch1, Nil), _)
          ) =>
        branch1.guardNode match {
          case Some(
                TypedExpr.MatchGuard(
                  _,
                  Pattern.Annotation(
                    Pattern.WildCard,
                    Type.TyVar(v: Type.Var.Bound)
                  ),
                  None
                )
              ) =>
            assertEquals(quant.forallList.map(_._1.name).toList, List(v.name))
          case other =>
            fail(
              s"expected quantified MatchGuard guard pattern annotation, got: $other"
            )
        }
      case other =>
        fail(s"expected quantified generic match, got: ${other.reprString}")
    }
  }

  test(
    "TypedExpr.quantify does not add nested generics for MatchGuard-bound local meta types"
  ) {
    val xName = Identifier.Name("x")
    val meta = Type.Meta(
      Kind.Type,
      3003L,
      existential = false,
      level = 0,
      RefSpace.constRef(None)
    )
    val guardPattern: Pattern[(PackageName, Constructor), Type] =
      Pattern.Annotation(Pattern.Var(xName), Type.TyMeta(meta))
    val body =
      TypedExpr.Annotation(
        TypedExpr.Local(xName, Type.TyMeta(meta), ()),
        Type.IntType,
        TypedExpr.SubtypeEvidence.same
      )
    val branch = TypedExpr.Branch.fromGuardNode(
      Pattern.WildCard,
      Some(
        TypedExpr.MatchGuard(
          int(0),
          guardPattern,
          None
        )(using Region.empty)
      ),
      body
    )(using Region.empty)
    val rho = TypedExpr.Rho.assertRho(
      TypedExpr.Match(int(2), NonEmptyList.one(branch), ())
    )

    @annotation.tailrec
    def stripOuterGenerics(te: TypedExpr[Unit]): TypedExpr[Unit] =
      te match {
        case TypedExpr.Generic(_, in) => stripOuterGenerics(in)
        case other                    => other
      }

    type S[A] = State[Map[Type.Meta, Type.Tau], A]
    val readFn: Type.Meta => S[Option[Type.Tau]] = m => State.inspect(_.get(m))
    val writeFn: (Type.Meta, Type.Tau) => S[Unit] =
      (m, t) => State.modify(_.updated(m, t))

    val quantified =
      TypedExpr
        .quantify[S, Unit](
          Map.empty,
          rho,
          readFn,
          writeFn
        )
        .runA(Map.empty)
        .value

    stripOuterGenerics(quantified) match {
      case TypedExpr.Match(_, NonEmptyList(branch1, Nil), _) =>
        branch1.expr match {
          case _: TypedExpr.Generic[?] =>
            fail(
              s"expected MatchGuard-bound branch body to stay in scope, got: ${branch1.expr.reprString}"
            )
          case _ =>
            ()
        }
      case other =>
        fail(s"expected quantified match, got: ${other.reprString}")
    }
  }

  test("TypedExpr.quantify handles metas and skolems inside a subtype proof") {
    import SubtypeProof.Derivation.{ExistsRight, ForallLeft, Same}

    type S[A] = State[Map[Type.Meta, Type.Tau], A]
    val k = Kind.Type
    val mForall = Type.Meta(
      k,
      2001L,
      existential = false,
      level = 0,
      RefSpace.constRef(None)
    )
    val mExists = Type.Meta(
      k,
      2002L,
      existential = true,
      level = 0,
      RefSpace.constRef(None)
    )
    val exSkolem = Type.Var.Skolem("ex", k, existential = true, id = 99L)
    val proof: SubtypeProof = ForallLeft(
      NonEmptyList.one(Type.TyMeta(mForall)),
      ExistsRight(
        NonEmptyList.one(
          Type.TyApply(Type.TyMeta(mExists), Type.TyVar(exSkolem))
        ),
        Same
      )
    )
    val rho: TypedExpr.Rho[Unit] = TypedExpr.Rho.assertRho(
      TypedExpr.Annotation(
        TypedExpr.Literal(Lit.fromInt(1), Type.IntType, ()),
        Type.IntType,
        TypedExpr.SubtypeEvidence(proof)
      )
    )

    val readFn: Type.Meta => S[Option[Type.Tau]] = m => State.inspect(_.get(m))
    val writeFn: (Type.Meta, Type.Tau) => S[Unit] =
      (m, t) => State.modify(_.updated(m, t))

    val quantified =
      TypedExpr
        .quantify[S, Unit](
          Map.empty,
          rho,
          readFn,
          writeFn
        )
        .runA(Map.empty)
        .value

    assertEquals(
      Type.metaTvs(quantified.allTypes.toList),
      SortedSet.empty[Type.Meta]
    )
    assert(
      !Type.freeTyVars(quantified.allTypes.toList).contains(exSkolem),
      quantified.reprString
    )

    // a forall over an exists: one Generic node for each
    quantified match {
      case TypedExpr.Generic(
            TypedExpr.Quantification.ForAll(_),
            TypedExpr.Generic(TypedExpr.Quantification.Exists(_), _)
          ) =>
        ()
      case other =>
        fail(s"expected a forall over an exists, got: ${other.reprString}")
    }
  }

  test(
    "instantiateTo substitutes the witnesses of a proof that instantiates every binder"
  ) {
    import SubtypeProof.Derivation.{ForallLeft, Same}

    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val fromBody = Type.Tuple(List(Type.TyVar(a), Type.TyVar(b)))
    val target = Type.Tuple(List(Type.IntType, Type.StrType))
    val gen: TypedExpr.Generic[Unit] = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(
        NonEmptyList.of((a, Kind.Type), (b, Kind.Type))
      ),
      TypedExpr.Local(Identifier.Name("x"), fromBody, ())
    )
    val evidence = TypedExpr.SubtypeEvidence.Proved(
      ForallLeft(NonEmptyList.of(Type.IntType, Type.StrType), Same)
    )
    assertEquals(
      evidence.proof.validate(TypeEnv.empty, gen.getType, target, Map.empty),
      Right(())
    )

    assertEquals(
      TypedExpr.instantiateTo(gen, target, evidence): TypedExpr[Unit],
      TypedExpr.Local(Identifier.Name("x"), target, ())
    )
  }

  test(
    "instantiateTo renames a binder that shadows a variable of its witness"
  ) {
    import SubtypeProof.Derivation.{ForallLeft, Same}

    // forall a, b. (a, b) at a := b0, b := Int, where the witness b0 is the
    // outer variable named like the second binder
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    val fromBody = Type.Tuple(List(Type.TyVar(a), Type.TyVar(b)))
    val target = Type.Tuple(List(Type.TyVar(b), Type.IntType))
    val gen: TypedExpr.Generic[Unit] = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(
        NonEmptyList.of((a, Kind.Type), (b, Kind.Type))
      ),
      TypedExpr.Local(Identifier.Name("x"), fromBody, ())
    )
    val evidence = TypedExpr.SubtypeEvidence.Proved(
      ForallLeft(NonEmptyList.of(Type.TyVar(b), Type.IntType), Same)
    )
    assertEquals(
      evidence.proof
        .validate(TypeEnv.empty, gen.getType, target, Map(b -> Kind.Type)),
      Right(())
    )

    assertEquals(
      TypedExpr.instantiateTo(gen, target, evidence): TypedExpr[Unit],
      TypedExpr.Local(Identifier.Name("x"), target, ())
    )
  }

  test(
    "instantiateTo keeps the Generic under its proof when the proof does more than instantiate"
  ) {
    import SubtypeProof.Derivation.{ExistsRight, ForallLeft, Same}

    val a = Type.Var.Bound("a")
    val gen: TypedExpr.Generic[Unit] = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(NonEmptyList.one((a, Kind.Type))),
      TypedExpr.Local(Identifier.Name("x"), Type.TyVar(a), ())
    )
    val hidden: Type.Rho =
      Type.exists(NonEmptyList.one((a, Kind.Type)), Type.TyVar(a))
    val evidence = TypedExpr.SubtypeEvidence.Proved(
      ForallLeft(
        NonEmptyList.one(Type.IntType),
        ExistsRight(NonEmptyList.one(Type.IntType), Same)
      )
    )
    assertEquals(
      evidence.proof.validate(TypeEnv.empty, gen.getType, hidden, Map.empty),
      Right(())
    )

    assertEquals(
      TypedExpr.instantiateTo(gen, hidden, evidence): TypedExpr[Unit],
      TypedExpr.Annotation(gen, hidden, evidence)
    )

    // too few witnesses leave a binder, so nothing is substituted
    val two: TypedExpr.Generic[Unit] = TypedExpr.Generic(
      TypedExpr.Quantification.ForAll(
        NonEmptyList.of((a, Kind.Type), (Type.Var.Bound("b"), Kind.Type))
      ),
      TypedExpr.Local(Identifier.Name("x"), Type.TyVar(a), ())
    )
    val partial = TypedExpr.SubtypeEvidence(
      ForallLeft(NonEmptyList.one(Type.IntType), Same)
    )
    assertEquals(
      TypedExpr.instantiateTo(two, Type.IntType, partial): TypedExpr[Unit],
      TypedExpr.Annotation(two, Type.IntType, partial)
    )
  }

  test("lifting an argument's quantifiers proves its renamed instantiation") {
    val a = Type.Var.Bound("a")
    val tpe = Type.forAll(NonEmptyList.one(a -> Kind.Type), Type.TyVar(a))
    val term = TypedExpr.Local(Identifier.Name("polymorphic"), tpe, ())
    val (quantification, args) =
      TypedExpr.liftQuantification(NonEmptyList.one(term), Set(a))
    val scope = quantification.get.vars.toList.toMap
    assert(!scope.contains(a))

    args.head match {
      case TypedExpr.Annotation(
            inner,
            target,
            TypedExpr.SubtypeEvidence.Proved(proof)
          ) =>
        assertEquals(
          proof.validate(TypeEnv.empty, inner.getType, target, scope),
          Right(())
        )
      case other =>
        fail(s"expected proof of instantiation, got ${other.reprString}")
    }
  }

  test("TypedExpr.liftQuantification makes all args Rho types") {

    forAll(
      Generators.smallNonEmptyList(genTypedExpr, 10),
      Gen.containerOf[Set, Type.Var.Bound](NTypeGen.genBound)
    ) { (tes, avoid) =>
      val (optQuant, args) = TypedExpr.liftQuantification(tes, avoid)
      args.toList.foreach { te =>
        te.getType match {
          case _: Type.Rho => ()
          case notRho => fail(s"expected: $te to have rho type, got: $notRho")
        }
      }
      val allRhos = tes.forall(_.getType.isInstanceOf[Type.Rho])
      assertEquals(allRhos, optQuant.isEmpty)
    }
  }
}
