package dev.bosatsu

import cats.Show
import cats.data.{NonEmptyList, Validated}
import cats.data.Ior
import IorMethods.IorExtension
import dev.bosatsu.rankn.{Type, TypeEnv}
import scala.concurrent.duration.DurationInt
import scala.util.Try

class TypedExprRecursionCheckTest extends munit.FunSuite with ParTest {
  override val munitTimeout = 2.minutes

  private val pack = PackageName.parts("TypedRecursionCheck")

  private def formatErrors(
      source: String,
      errs: NonEmptyList[PackageError]
  ): String =
    formatErrors(source, errs, pack)

  private def formatErrors(
      source: String,
      errs: NonEmptyList[PackageError],
      packageName: PackageName
  ): String = {
    val sm = Map(packageName -> (LocationMap(source), "<test>"))
    errs.toList
      .map(_.message(sm, LocationMap.Colorize.None))
      .mkString("\n-----\n")
  }

  private def recursionErrorsOf(
      source: String,
      packageName: PackageName
  ): Either[NonEmptyList[PackageError], Unit] = {
    val stmts = TestUtils.statementsOf(source)
    val parsed = Package.fromStatements(packageName, stmts)
    given Show[String] = Show.fromToString
    TestUtils
      .typeCheckParsedInferred(
        NonEmptyList.one((("<generated>", LocationMap(source)), parsed)),
        Nil,
        "<predef>",
        CompileOptions.Default
      )
      .strictToValidated match {
      case Validated.Valid(_) =>
        Right(())
      case Validated.Invalid(errs) =>
        Left(errs)
      }
  }

  private def recursionDiagnosticsOf(
      source: String,
      packageName: PackageName = pack
  ): (List[PackageError.RecursionError], List[PackageError.RecursionLint]) = {
    val stmts = TestUtils.statementsOf(source)
    val parsed = Package.fromStatements(packageName, stmts)
    given Show[String] = Show.fromToString
    TestUtils
      .typeCheckParsedInferred(
        NonEmptyList.one((("<generated>", LocationMap(source)), parsed)),
        Nil,
        "<predef>",
        CompileOptions.Default
      ) match {
      case Ior.Right(_) =>
        (Nil, Nil)
      case Ior.Left(errs) =>
        (
          errs.toList.collect { case err: PackageError.RecursionError => err },
          errs.toList.collect { case lint: PackageError.RecursionLint => lint }
        )
      case Ior.Both(errs, _) =>
        (
          errs.toList.collect { case err: PackageError.RecursionError => err },
          errs.toList.collect { case lint: PackageError.RecursionLint => lint }
        )
    }
  }

  // What a test source writes above one of its lines: given the line's
  // indentation, the comment lines to put there, or nothing.
  private type CommentAt = String => String

  private val noComment: CommentAt = _ => ""

  private val comments: List[CommentAt] =
    List(
      indent => s"$indent# one line\n",
      // the blank line ends the first comment, so the second one is a
      // comment on a comment
      indent => s"$indent# first\n$indent# still the first\n\n$indent# second\n"
    )

  // The messages of the recursion errors and of the recursion lints of
  // `source`, which must have no other error. They leave out the regions,
  // which a comment moves.
  private def recursionMessagesOf(source: String): (List[String], List[String]) = {
    val stmts = TestUtils.statementsOf(source)
    val parsed = Package.fromStatements(pack, stmts)
    given Show[String] = Show.fromToString
    val errs =
      TestUtils
        .typeCheckParsedInferred(
          NonEmptyList.one((("<generated>", LocationMap(source)), parsed)),
          Nil,
          "<predef>",
          CompileOptions.Default
        )
        .left
        .fold(List.empty[PackageError])(_.toList)
    val notRecursion = errs.filter {
      case _: PackageError.RecursionError | _: PackageError.RecursionLint => false
      case _                                                              => true
    }
    NonEmptyList.fromList(notRecursion).foreach { other =>
      fail(
        s"expected only recursion errors and lints, got:\n${formatErrors(source, other)}"
      )
    }
    (
      errs.collect { case err: PackageError.RecursionError => err.err.message },
      errs.collect { case lint: PackageError.RecursionLint => lint.lint.message }
    )
  }

  // Checks with `expected` what the recursion check says of `source`
  // without a comment, then that it says the same with each of `comments`.
  private def sameWithComments(source: CommentAt => String)(
      expected: (List[String], List[String]) => Unit
  ): Unit = {
    val plain = recursionMessagesOf(source(noComment))
    expected.tupled(plain)
    comments.foreach { comment =>
      val commented = source(comment)
      assertEquals(recursionMessagesOf(clue(commented)), plain)
    }
  }

  private def allowedWithComments(source: CommentAt => String): Unit =
    sameWithComments(source) { (errors, lints) =>
      assertEquals(errors, Nil)
      assertEquals(lints, Nil)
    }

  // `source` has one recursion error and no lint, with and without
  // comments, and the error's message contains `message`.
  private def disallowedWithComments(message: String)(
      source: CommentAt => String
  ): Unit =
    sameWithComments(source) { (errors, lints) =>
      assertEquals(errors.length, 1, clue(errors))
      assert(clue(errors.head).contains(message))
      assertEquals(lints, Nil)
    }

  private def allowed(
      source: String
  ): Unit =
    allowed(source, pack)

  private def allowed(
      source: String,
      packageName: PackageName
  ): Unit =
    recursionErrorsOf(source, packageName) match {
      case Right(_) =>
        ()
      case Left(errs) =>
        fail(
          s"expected success, got errors:\n${formatErrors(source, errs, packageName)}"
        )
    }

  private def disallowed(
      source: String
  ): Unit =
    disallowed(source, pack)

  private def disallowed(
      source: String,
      packageName: PackageName
  ): Unit =
    recursionErrorsOf(source, packageName) match {
      case Right(_) =>
        fail("expected recursion-check failure")
      case Left(errs) =>
        val recursionErrs = errs.toList.collect { case r: PackageError.RecursionError =>
          r
        }
        if (recursionErrs.nonEmpty) ()
        else
          fail(
            s"expected recursion error, got:\n${formatErrors(source, errs, packageName)}"
          )
    }

  private def disallowedWithMessage(
      source: String
  )(assertMessage: String => Unit): Unit =
    disallowedWithMessage(source, pack)(assertMessage)

  private def disallowedWithMessage(
      source: String,
      packageName: PackageName
  )(assertMessage: String => Unit): Unit =
    recursionErrorsOf(source, packageName) match {
      case Right(_) =>
        fail("expected recursion-check failure")
      case Left(errs) =>
        val recursionErrs = errs.toList.collect { case r: PackageError.RecursionError =>
          r
        }
        recursionErrs match {
          case Nil =>
            fail(
              s"expected recursion error, got:\n${formatErrors(source, errs, packageName)}"
            )
          case _   =>
            assertMessage(recursionErrs.map(_.err.message).mkString("\n-----\n"))
        }
    }

  // Type checks full packages, with `package` headers and imports, together:
  // the errors, and how they render.
  private def packageErrorsOf(
      sources: NonEmptyList[String]
  ): (List[PackageError], String) = {
    val parsed = sources.zipWithIndex.map { case (source, idx) =>
      (
        (s"<test $idx>", LocationMap(source)),
        Parser.unsafeParse(Package.parser, source)
      )
    }
    given Show[String] = Show.fromToString
    TestUtils
      .typeCheckParsedInferred(parsed, Nil, "<predef>", CompileOptions.Default)
      .strictToValidated match {
      case Validated.Valid(_)      => (Nil, "")
      case Validated.Invalid(errs) =>
        val sourceMap = parsed.toList.map { case ((path, lm), pack) =>
          pack.name -> (lm, path)
        }.toMap
        val rendered = errs.toList
          .map(_.message(sourceMap, LocationMap.Colorize.None))
          .mkString("\n-----\n")
        (errs.toList, rendered)
    }
  }

  private def recursionErrorsOfPackages(
      sources: NonEmptyList[String]
  ): Either[String, Unit] =
    packageErrorsOf(sources) match {
      case (Nil, _)            => Right(())
      case (errs, rendered) =>
        val onlyRecursion = errs.forall {
          case _: PackageError.RecursionError => true
          case _                              => false
        }
        if (onlyRecursion) Left(rendered)
        else fail(s"expected only recursion errors, got:\n$rendered")
    }

  private def allowedPackages(first: String, rest: String*): Unit =
    recursionErrorsOfPackages(NonEmptyList(first, rest.toList)) match {
      case Right(_)    => ()
      case Left(errs) => fail(s"expected success, got errors:\n$errs")
    }

  private def disallowedPackages(first: String, rest: String*): Unit =
    recursionErrorsOfPackages(NonEmptyList(first, rest.toList)) match {
      case Right(_) => fail("expected recursion-check failure")
      case Left(_)  => ()
    }

  private val coreLazySrc =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Lazy.bosatsu")
  private val coreEvalSrc =
    Predef.loadFileInCompile("test_workspace/Bosatsu/Eval.bosatsu")

  // The recursion check trusts `Eval` only with its core declaration, so
  // these tests check a package that imports the core Bosatsu/Eval.
  private def evalClient(imports: String, body: String): NonEmptyList[String] =
    NonEmptyList.of(
      coreLazySrc,
      coreEvalSrc,
      s"package EvalClient\n\nfrom Bosatsu/Eval import $imports\n$body"
    )

  private def allowedWithEval(imports: String, body: String): Unit =
    recursionErrorsOfPackages(evalClient(imports, body)) match {
      case Right(_)   => ()
      case Left(errs) => fail(s"expected success, got errors:\n$errs")
    }

  private def disallowedWithEval(imports: String, body: String)(
      assertMessage: String => Unit
  ): Unit =
    recursionErrorsOfPackages(evalClient(imports, body)) match {
      case Right(_)   => fail("expected recursion-check failure")
      case Left(errs) => assertMessage(errs)
    }

  private def typedLetsOf(
      source: String
  ): (
      rankn.TypeEnv[Kind.Arg],
      List[(Identifier.Bindable, RecursionKind, TypedExpr[Declaration])],
      List[Statement]
  ) = {
    val stmts = TestUtils.statementsOf(source)
    val parsed = Package.fromStatements(pack, stmts)
    given Show[String] = Show.fromToString
    TestUtils
      .typeCheckParsedInferred(
        NonEmptyList.one((("<generated>", LocationMap(source)), parsed)),
        Nil,
        "<predef>",
        CompileOptions.Default
      ) match {
      case cats.data.Ior.Left(errs) =>
        fail(s"failed to infer test source:\n${formatErrors(source, errs)}")
      case cats.data.Ior.Right(inferred) =>
        inferred.toMap.get(pack) match {
          case Some(pkg) =>
            val (prog, _) = pkg.program
            (prog.types, prog.lets, stmts)
          case None      =>
            fail("internal test error: inferred package missing")
        }
      case cats.data.Ior.Both(errs, inferred) =>
        fail(s"unexpected warnings/errors while inferring test source:\n${formatErrors(source, errs)}")
        inferred.toMap.get(pack) match {
          case Some(pkg) =>
            val (prog, _) = pkg.program
            (prog.types, prog.lets, stmts)
          case None      =>
            fail("internal test error: inferred package missing")
        }
    }
  }

  test("substructural recursion remains allowed in typed checker") {
    allowed("""#
def len(lst):
  loop lst:
    case []: 0
    case [_, *tail]: len(tail)
""")
  }

  test("loop accepts tail-recursive structural recursion") {
    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def len(lst, acc):
  loop lst:
    case []: acc
    case [_, *tail]: len(tail, Succ(acc))
""")
  }

  test("issue 2764: fully applied grouped recur suggests loop") {
    val (errors, lints) = recursionDiagnosticsOf("""#
def len(acc: Int)(xs: List[Int]) -> Int:
  recur xs:
    case []: acc
    case [_, *tail]: len(acc.add(1))(tail)
""")
    assertEquals(errors, Nil)
    assertEquals(lints.length, 1)
    assert(
      clue(lints.head.message(Map.empty, LocationMap.Colorize.None))
        .contains("use `loop` to make the stack-safety guarantee explicit")
    )
  }

  test("issue 2764: loop rejects non-tail and partial grouped calls") {
    def reject(branch: String): Unit =
      disallowedWithMessage(s"""#
def len(xs: List[Int])(acc: Int) -> Int:
  loop xs:
    case []: acc
    case [_, *tail]: $branch
""") { message =>
        assert(message.contains("loop requires all recursive calls to len"), message)
      }

    reject("len(tail)(acc).add(1)")
    reject("len(tail)(len(tail)(acc))")
    reject("""
      partial = len(tail)
      partial(acc)""")

    // The lambda's parameter is also used in the first group. Dropping
    // this lambda as though it merely forwarded its argument is unsafe.
    disallowedWithMessage("""#
def go(xs: List[Int], a: Int)(b: Int) -> Int:
  loop xs:
    case []: a
    case [_, *tail]: (x -> go(tail, x)(x))(a.add(b))
""")(msg => assert(msg.contains("loop requires all recursive calls to go"), msg))
  }

  test("issue 2764: grouped calls must decrease") {
    disallowedWithMessage("""#
def bad(acc: Int)(xs: List[Int]) -> Int:
  loop xs:
    case []: acc
    case [_, *_]: bad(acc.add(1))(xs)
""")(msg => assert(msg.contains("not lexicographically smaller"), msg))
  }

  test("issue 2813: changing types is allowed only for fully applied tail calls in a loop") {
    def source(step: String): String = s"""#
def poly[a](value: a)(xs: List[Int]) -> Int:
  loop xs:
    case []: 0
    case [_, *tail]: $step
"""
    def reject(step: String): Unit =
      disallowedWithMessage(source(step)) { msg =>
        assert(msg.contains("loop requires all recursive calls to poly"), msg)
      }

    val call = "poly((value, value))(tail)"
    allowed(source(call))
    val (errors, lints) = recursionDiagnosticsOf(source(call).replace("loop xs", "recur xs"))
    assertEquals(errors, Nil)
    assertEquals(lints.length, 1)
    reject(s"$call.add(1)")
    reject(s"poly($call)(tail)")
    reject(s"$call if tail matches [] else $call.add(1)")
    disallowedWithMessage(source("""
      partial = poly((value, value))
      partial(tail)""")) { msg =>
      assert(msg.contains("not enough args to poly"), msg)
    }
  }

  test("issue 2820: typed lowering respects a widening between parameter groups") {
    // Dropping the annotation in TypedExpr would put the polymorphic id
    // directly in a slot of type Int -> Int, with no instantiation proof.
    TestUtils.checkLast("""#
def id(x): x

def go(xs: List[Int])(fn: Int -> Int) -> Int:
  recur xs:
    case []: fn(0)
    case [_, *t]: (go(t): (forall b. b -> b) -> Int)(id)

main = go([1])(id)
""") { expr =>
      assertEquals(expr.getType, Type.IntType)
    }
  }

  test("issue 2764: forwarding lambdas must preserve loop slot types") {
    // x is instantiated at Int in the lambda. Passing id directly to Recur
    // instead would put a polymorphic value in a monomorphic loop slot.
    def source(kind: String): String = s"""#
def id(x): x

def go(xs: List[Int])(fn: Int -> Int) -> Int:
  $kind xs:
    case []: fn(0)
    case [_, *tail]: ((x: forall a. a -> a) -> go(tail)(x))(id)

main = go([2])(id)
"""
    disallowedWithMessage(source("loop")) { msg =>
      assert(msg.contains("loop requires all recursive calls to go"), msg)
    }
    TestUtils.checkLast(source("recur")) { expr =>
      assertEquals(expr.getType, Type.IntType)
    }
  }

  test("loop rejects non-tail recursive branch results") {
    disallowed("""#
enum Nat: Zero, Succ(prev: Nat)

def len(lst):
  loop lst:
    case []: Zero
    case [_, *tail]: Succ(len(tail))
""")
  }

  test("recur continues to allow non-tail recursive branch results") {
    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def len(lst):
  recur lst:
    case []: Zero
    case [_, *tail]: Succ(len(tail))
""")
  }

  test("recur in the value of a local `p as n = value` binding is allowed") {
    // source conversion used to copy the value under the pattern, so the
    // checker saw two recurs on the argument
    allowed("""#
def f(xs: List[Int]) -> List[Int]:
  [*_] as xs = recur xs:
    case []: []
    case [_, *t]: f(t)
  xs
""")

    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def len(lst: List[Int]) -> Nat:
  ((Zero | Succ(_)) as n) = recur lst:
    case []: Zero
    case [_, *tail]: Succ(len(tail))
  n
""")
  }

  test("recur with no recursive call is a recursion-form lint") {
    val (errors, lints) = recursionDiagnosticsOf("""#
def fn(x):
  recur x:
    case y: 0
""")
    assertEquals(errors, Nil)
    assertEquals(lints.length, 1)
    assert(
      clue(lints.head.message(Map.empty, LocationMap.Colorize.None))
        .contains("Use `match` for non-recursive branching.")
    )
  }

  test("loop with no recursive call is a recursion-form lint") {
    val (errors, lints) = recursionDiagnosticsOf("""#
def fn(x):
  loop x:
    case y: 0
""")
    assertEquals(errors, Nil)
    assertEquals(lints.length, 1)
    assert(
      clue(lints.head.message(Map.empty, LocationMap.Colorize.None))
        .contains("Use `match` if this code is not recursive.")
    )
  }

  test("tail-recursive recur is a recursion-form lint") {
    val (errors, lints) = recursionDiagnosticsOf("""#
def len(lst, acc):
  recur lst:
    case []: acc
    case [_, *tail]: len(tail, acc)
""")
    assertEquals(errors, Nil)
    assertEquals(lints.length, 1)
    assert(
      clue(lints.head.message(Map.empty, LocationMap.Colorize.None))
        .contains("use `loop` to make the stack-safety guarantee explicit")
    )
  }

  test("nested defs also report recursion-form lints") {
    val (errors, lints) = recursionDiagnosticsOf("""#
main = (
  def go(xs, acc):
    recur xs:
      case []: acc
      case [_, *tail]: go(tail, acc)

  go([], 0)
)
""")
    assertEquals(errors, Nil)
    assertEquals(lints.length, 1)
  }

  test("a comment above a loop or recur does not hide it") {
    // a loop on an Int, as the body of the def
    allowedWithComments(c => s"""#
def count(i: Int, acc: Int) -> Int:
${c("  ")}  loop i:
    case _ if cmp_Int(i, 0) matches GT: count(i.sub(1), acc.add(1))
    case _: acc
""")

    // a recur on an Int
    allowedWithComments(c => s"""#
def count(i: Int) -> Int:
${c("  ")}  recur i:
    case _ if cmp_Int(i, 0) matches GT: count(i.sub(1)).add(1)
    case _: 0
""")

    // a structural recur on a list
    allowedWithComments(c => s"""#
def len(lst):
${c("  ")}  recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(1)
""")

    // after a let
    allowedWithComments(c => s"""#
def len(lst):
  one = 1
${c("  ")}  recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(one)
""")

    // in a branch of a match
    allowedWithComments(c => s"""#
def len(lst, count):
  match count:
    case True:
${c("      ")}      recur lst:
        case []: 0
        case [_, *tail]: len(tail, count).add(1)
    case False: 0
""")

    // in a local def
    allowedWithComments(c => s"""#
def len(lst):
  def go(rest):
${c("    ")}    recur rest:
      case []: 0
      case [_, *tail]: go(tail).add(1)
  go(lst)
""")
  }

  test("parentheses around a loop or recur do not hide it") {
    allowedWithComments(c => s"""#
def len(lst):
${c("  ")}  (recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(1))
""")

    // the comment is inside the parentheses
    allowedWithComments(c => s"""#
def len(lst, acc):
  (
${c("    ")}    loop lst:
      case []: acc
      case [_, *tail]: len(tail, acc.add(1))
  )
""")
  }

  test("a commented loop or recur is rejected where it is without the comment") {
    // a second recur, in a branch of the first
    disallowedWithComments("unexpected recur")(c => s"""#
def len(lst):
  recur lst:
    case []: 0
    case [_, *tail]:
${c("      ")}      recur tail:
        case []: 1
        case [_, *rest]: len(rest).add(2)
""")

    // not in a def
    disallowedWithComments("unexpected recur")(c => s"""#
items = [1]
size = (
${c("  ")}  recur items:
    case []: 0
    case [_, *_]: 1
)
""")

    // on a name that is not a parameter
    disallowedWithComments("recur not on an argument")(c => s"""#
def len(lst):
  same = lst
${c("  ")}  recur same:
    case []: 0
    case [_, *tail]: len(tail).add(1)
""")

    // a call that is not on a smaller value
    disallowedWithComments("not lexicographically smaller")(c => s"""#
def len(lst):
${c("  ")}  recur lst:
    case []: 0
    case [_, *_]: len(lst).add(1)
""")

    // a loop with a call that is not a tail call
    disallowedWithComments("to be in tail position")(c => s"""#
def len(lst):
${c("  ")}  loop lst:
    case []: 0
    case [_, *tail]: len(tail).add(1)
""")
  }

  test("a commented loop or recur has the lints it has without the comment") {
    def oneLint(message: String)(source: CommentAt => String): Unit =
      sameWithComments(source) { (errors, lints) =>
        assertEquals(errors, Nil)
        assertEquals(lints.length, 1, clue(lints))
        assert(clue(lints.head).contains(message))
      }

    oneLint("Use `match` for non-recursive branching.")(c => s"""#
def fn(x):
${c("  ")}  recur x:
    case _: 0
""")

    oneLint("Use `match` if this code is not recursive.")(c => s"""#
def fn(x):
${c("  ")}  loop x:
    case _: 0
""")

    oneLint("use `loop` to make the stack-safety guarantee explicit")(c => s"""#
def len(lst, acc):
${c("  ")}  recur lst:
    case []: acc
    case [_, *tail]: len(tail, acc)
""")
  }

  test("a comment above a local def does not make it a plain let") {
    // the call in go is of the def around it: it is allowed because go is
    // only called on the smaller tail
    allowedWithComments(c => s"""#
def len(lst):
  recur lst:
    case []: 0
    case [_, *tail]:
${c("      ")}      def go(rest): len(rest).add(1)
      go(tail)
""")

    // a recur in a local def that is not recursive is on the local def's
    // parameter, not on a parameter of the def around it
    sameWithComments(c => s"""#
def len(lst):
${c("  ")}  def is_empty(items):
    recur items:
      case []: True
      case [_, *_]: False
  if is_empty(lst): 0
  else: 1
""") { (errors, lints) =>
      assertEquals(errors, Nil)
      assertEquals(lints.length, 1, clue(lints))
      assert(clue(lints.head).contains("recur but no recursive call to is_empty"))
    }
  }

  test("loop allows constructor-rank decrease from Some(_) to None") {
    allowed("""#
enum Option[a]:
  None
  Some(value: a)

def drop(opt: Option[a]) -> Option[a]:
  loop opt:
    case Some(_):
      drop(None)
    case None:
      None
""")
  }

  test("loop allows constructor-rank decrease from non-empty to empty custom ADT") {
    allowed("""#
enum Seq[a]:
  Empty
  NonEmpty(head: a, tail: Seq[a])

def reset(xs: Seq[a]) -> Seq[a]:
  loop xs:
    case NonEmpty(_, _):
      reset(Empty)
    case Empty:
      Empty
""")
  }

  test("loop allows constructor-rank decrease followed by structural recursion") {
    allowed("""#
enum BinNat:
  Zero
  Odd(prev: BinNat)
  Even(prev: BinNat)

def step(n: BinNat) -> BinNat:
  loop n:
    case Even(prev):
      step(Odd(prev))
    case Odd(prev):
      step(prev)
    case Zero:
      Zero
""")
  }

  test("recur rejects constructor-rank step with wrapped recursive payload") {
    disallowed("""#
enum T:
  A(xs: List[T])
  B(t: T)
  Z

def bad(v: T) -> T:
  recur v:
    case B(x):
      bad(A([B(x)]))
    case A(_):
      Z
    case Z:
      Z
""")
  }

  test("recur rejects constructor-rank step when direct recursive payload is not a smaller local") {
    disallowed("""#
enum T:
  A(t: T)
  B(t: T)
  Z

def bad(v: T) -> T:
  recur v:
    case B(x):
      bad(A(B(x)))
    case A(x):
      bad(x)
    case Z:
      Z
""")
  }

  test("constructor-rank payloads at the target's type with other arguments must be smaller") {
    // E's field has a fixed type, so the T[List[Int]] value E(t) holds the
    // T[Int] target: bad(C(1)) -> bad(D(E(C(1)))) -> bad(C(1)) -> ...
    disallowed("""#
enum T[x]:
  E(z: T[Int])
  D(y: T[List[x]])
  C(v: x)

def bad(t: T[Int]) -> Int:
  loop t:
    case C(_): bad(D(E(t)))
    case D(E(z)): bad(z)
    case D(_): 0
    case E(_): 0

main = bad(C(1))
""")

    // through an existential and polymorphic recursion:
    // bad(C(1)) -> bad(D(C(1))) -> bad(C(1)) -> ...
    disallowed("""#
enum T[a]:
  D[b](x: T[b])
  C(v: a)

def bad[a](t: T[a]) -> Int:
  loop t:
    case C(_): bad(D(t))
    case D(x): bad(x)

main = bad(C(1))
""")

    // Conservative: no T[String] can hold a T[Int] here, but the field's
    // type alone can't tell that apart from E(z: T[Int]) above, where a
    // T[List[Int]] holds the target. Every T counts.
    disallowed("""#
enum T[x]:
  E(z: T[String])
  C(v: x)

def step(t: T[Int]) -> Int:
  recur t:
    case C(_): step(E(C("s"))).add(1)
    case E(_): 0
""")

    // a nested datatype: the T[List[a]] payload is never smaller, and the
    // list nesting grows on every step
    disallowed("""#
enum T[a]:
  L(v: a)
  D(x: T[List[a]])
  C(t: T[a])

def bad[a](t: T[a]) -> Int:
  loop t:
    case L(_): 0
    case D(x): bad(x)
    case C(L(v)): bad(D(C(L([v]))))
    case C(_): 0

main = bad(C(L(1)))
""")
  }

  test("constructor-rank payloads of types that contain the target must be smaller") {
    // Wrap is declared after T and contains it
    disallowed("""#
enum T[x]:
  D(v: x)
  C

struct Wrap(w: T[Wrap])

def bad(t: T[Wrap]) -> Int:
  loop t:
    case C: bad(D(Wrap(t)))
    case D(Wrap(w)): bad(w)

main = bad(C)
""")

    // so does one that hands the target to a callback: k gives the
    // callback t back, bad(C) -> k(cb) -> cb(C) -> bad(C) -> ...
    disallowed("""#
enum T[x]:
  D(v: x)
  C

struct Cont(k: (T[Cont] -> Int) -> Int)

def bad(t: T[Cont]) -> Int:
  recur t:
    case C: bad(D(Cont(cb -> cb(t)))).add(1)
    case D(Cont(k)): k(y -> bad(y))

main = bad(C)
""")

    // an alias declared after T hides it
    disallowed("""#
enum T[x]:
  E(z: T[T[Int]])
  D(v: x)
  C

type TI = T[Int]

def bad(t: T[TI]) -> Int:
  loop t:
    case C: bad(D(E(t)))
    case D(E(z)): bad(z)
    case D(_): 0
    case E(_): 0

main = bad(C)
""")
  }

  test("constructor-rank payloads of other types may be smaller values") {
    // a wrapped payload is fine when it is already smaller
    allowed("""#
enum T:
  Z
  A(xs: List[T])
  B(xs: List[T])

def step(v: T) -> Int:
  recur v:
    case B(xs): step(A(xs)).add(1)
    case A([x, *_]): step(x)
    case A([]): 0
    case Z: 0
""")

    // and so is a nested-type payload, here with polymorphic recursion
    allowed("""#
enum T[a]:
  L(v: a)
  D(x: T[List[a]])
  C(t: T[List[a]])

def depth[a](t: T[a]) -> Int:
  recur t:
    case L(_): 0
    case C(x): depth(D(x)).add(1)
    case D(x): depth(x)
""")

    // a field whose type is a type variable of the def is never read as a
    // target value, even when polymorphic recursion puts one there
    allowed("""#
enum T[a]:
  D(x: a)
  C(t: T[a])

def wrap[a](t: T[a]) -> Int:
  recur t:
    case C(_): wrap(D(t)).add(1)
    case D(_): 0
""")

    // nor is an existential field
    allowed("""#
enum T:
  D[b](x: b)
  C

def wrap(t: T) -> Int:
  recur t:
    case C: wrap(D(t)).add(1)
    case D(_): 0
""")
  }

  test("constructor-rank existentials another field takes as input must be smaller") {
    // f knows what b is, so it can hand x, the target, to a callback:
    // bad(C(g)) -> bad(D(C(g), g)) -> g(C(g), cb) -> bad(C(g)) -> ...
    disallowed("""#
enum T:
  D[b](x: b, f: (b, T -> Int) -> Int)
  C(g: forall a. (a, a -> Int) -> Int)

def bad(t: T) -> Int:
  recur t:
    case C(g): bad(D(t, g))
    case D(x, f): f(x, y -> bad(y))

main = bad(C((z, cb) -> cb(z)))
""")

    // a dangerous existential needs a smaller value wherever it is output:
    // in a list, bad(C(g)) -> bad(D([C(g)], g)) -> g(C(g), cb) -> ...
    disallowed("""#
enum T:
  D[b](ys: List[b], f: (b, T -> Int) -> Int)
  C(g: forall a. (a, a -> Int) -> Int)

def bad(t: T) -> Int:
  recur t:
    case C(g): bad(D([t], g))
    case D(ys, f):
      match ys:
        case [x, *_]: f(x, y -> bad(y))
        case []: 0

main = bad(C((z, cb) -> cb(z)))
""")

    // or returned by a thunk
    disallowed("""#
enum T:
  D[b](th: () -> b, f: (b, T -> Int) -> Int)
  C(g: forall a. (a, a -> Int) -> Int)

def bad(t: T) -> Int:
  recur t:
    case C(g): bad(D(() -> t, g))
    case D(th, f): f(th(), y -> bad(y))

main = bad(C((z, cb) -> cb(z)))
""")

    // the callback can be hidden in a named type:
    // bad(C(g)) -> bad(D(C(g), g)) -> h(C(g), cb) -> bad(C(g)) -> ...
    disallowed("""#
struct Box[a, r](h: (a, r -> Int) -> Int)

enum T:
  D[b](x: b, fs: Box[b, T])
  C(g: forall a. Box[a, a])

def bad(t: T) -> Int:
  recur t:
    case C(g): bad(D(t, g))
    case D(x, Box(h)): h(x, y -> bad(y))

main = bad(C(Box((z, cb) -> cb(z))))
""")

    // or behind a thunk, whose result the trusted force reads as smaller
    disallowed("""#
struct Box[a, r](h: (a, r -> Int) -> Int)

enum T:
  D[b](x: b, th: () -> Box[b, T])
  C(g: forall a. () -> Box[a, a])

def bad(t: T) -> Int:
  recur t:
    case C(g): bad(D(t, g))
    case D(x, th):
      match th(()):
        case Box(h): h(x, y -> bad(y))

main = bad(C(() -> Box((z, cb) -> cb(z))))
""")

    // or in the target's own type at another argument. The checker
    // accepted this one before this rule, and it loops.
    disallowed("""#
enum T[w]:
  E(h: (w, T[Int] -> Int) -> Int)
  D[b](x: b, fs: T[b])
  C(g: forall a. (a, a -> Int) -> Int)

def bad(t: T[Int]) -> Int:
  recur t:
    case C(g): bad(D(t, E(g)))
    case D(x, E(h)): h(x, y -> bad(y))
    case _: 0

main = bad(C((z, cb) -> cb(z)))
""")

    // Conservative: out returns a value holding the target, which the def
    // can't read as smaller, but a result can't be told apart from one it
    // can read, such as a thunk's, so st needs a smaller value too
    disallowed("""#
enum M[r]:
  Done(n: Int)
  Step[s](st: s, out: s -> r)
  Start(n: Int, out: Int -> r)

struct Res(m: M[Int])

def run(m: M[Res]) -> Int:
  loop m:
    case Start(n, out): run(Step(n.add(1), out))
    case Step(_, _): 1
    case Done(n): n
""")

    // through a chain: f1 turns b into c, which f2 hands to a callback
    disallowed("""#
enum T:
  D[b, c](x: b, f1: b -> c, f2: (c, T -> Int) -> Int)
  C(g: forall a. (a, a -> Int) -> Int, i: forall a. a -> a)

def bad(t: T) -> Int:
  recur t:
    case C(g, i): bad(D(t, i, g))
    case D(x, f1, f2): f2(f1(x), y -> bad(y))

main = bad(C((z, cb) -> cb(z), z -> z))
""")
  }

  test("constructor-rank existentials only consumed by fields that hand out nothing take any value") {
    // k takes the existential but returns an Int, so x stays opaque
    allowed("""#
enum State:
  Done(n: Int)
  Step[b](x: b, k: b -> Int)
  Start(n: Int)

def run(s: State) -> Int:
  loop s:
    case Start(n): run(Step(n.add(1), x -> x.mul(2)))
    case Step(x, k): run(Done(k(x)))
    case Done(n): n
""")

    // and with several consumers and a list payload
    allowed("""#
enum State:
  Done(n: Int)
  Step[b](x: b, show: b -> String, k: b -> Int)
  Start(n: Int)

def run(s: State) -> Int:
  loop s:
    case Start(n): run(Step([n, n], _ -> "list", xs -> xs.foldl_List(0, add)))
    case Step(x, _, k): run(Done(k(x)))
    case Done(n): n
""")
  }

  test("constructor-rank existentials are not confused with binders of the same name") {
    // g's `forall b` binds its own b, so g takes nothing of type Lo's b.
    // Renaming the binder must not change whether this is accepted.
    allowed("""#
enum T[w]:
  Lo[b](x: b, f: (b, w -> Int) -> Int, g: forall b. b -> b)
  Hi[b](x: b, f: (b, w -> Int) -> Int)

struct Wrap(t: T[Int])

def bad(t: T[Wrap]) -> Int:
  loop t:
    case Hi(x, f): bad(Lo(x, f, z -> z))
    case Lo(_, _, _): 0
""")
  }

  test("constructor-rank sees the target in nested, let-bound and matched constructors") {
    // E(t) is a T[T[Int]] here, so its field holds t, a T[Int]:
    // bad(C(0)) -> bad(D(E(C(0)))) -> bad(C(0)) -> ...
    disallowed("""#
enum T[w]:
  E(z: w)
  D(y: T[T[Int]])
  C(n: Int)

def bad(t: T[Int]) -> Int:
  loop t:
    case C(_): bad(D(E(t)))
    case D(E(z)): bad(z)
    case _: 0

main = bad(C(0))
""")

    // so does a let-bound value. The checker accepted this one before this
    // rule, and it loops
    disallowed("""#
enum T[w]:
  E(z: w)
  C(n: Int)

def bad(t: T[Int]) -> Int:
  loop t:
    case C(_):
      u: T[T[Int]] = E(t)
      match u:
        case E(z): bad(z)
        case _: 0
    case _: 0

main = bad(C(0))
""")

    // and a match scrutinee, which the checker also accepted before, and
    // which loops
    disallowed("""#
enum T[w]:
  E(z: w)
  C(n: Int)

def bad(t: T[Int]) -> Int:
  loop t:
    case C(_):
      match E((t, 1)):
        case E((z, _)): bad(z)
        case _: 0
    case _: 0

main = bad(C(0))
""")
  }

  test("constructor-rank reads a let-generalized constructor") {
    // n has type forall a. Option[a], which holds nothing at a
    allowed("""#
def f(o: Option[Int]) -> Int:
  loop o:
    case Some(_):
      n = None
      f(n)
    case None: 0
""")

    allowed("""#
def len(xs: List[Int]) -> Int:
  recur xs:
    case []: 0
    case [_, *tl]:
      e = []
      len(e).add(len(tl)).add(1)
""")
  }

  test("constructor-rank reads a payload at its field's type") {
    // The next call reads B's field as a T[a], so E(t)'s field is an
    // opaque a there, though E(t) has type T[T[a]] here
    allowed("""#
enum T[w]:
  E(z: w)
  B(x: T[w])
  C(n: Int)

def g(t: T[a]) -> Int:
  loop t:
    case C(_): g(B(E(t)))
    case _: 0
""")

    // but not when the field's type has a dangerous existential: f was
    // packed at the real b, so it hands x's contents back as a target.
    // g(C(h)) -> g(K(E(C(h)), h)) -> h(C(h), cb) -> g(C(h)) -> ...
    disallowed("""#
enum T[w]:
  E(z: w)
  K[b](x: T[b], f: (b, T[w] -> Int) -> Int)
  C(h: forall q. (q, q -> Int) -> Int)

def g(t: T[a]) -> Int:
  recur t:
    case E(_): 0
    case K(x, f):
      match x:
        case E(z): f(z, y -> g(y))
        case _: 0
    case C(h): g(K(E(t), h))

main = g(C((z, k) -> k(z)))
""")

    // the same through a let-bound value
    disallowed("""#
enum T[w]:
  E(z: w)
  K[b](x: T[b], f: (b, T[w] -> Int) -> Int)
  C(h: forall q. (q, q -> Int) -> Int)

def g(t: T[a]) -> Int:
  recur t:
    case E(_): 0
    case K(x, f):
      match x:
        case E(z): f(z, y -> g(y))
        case _: 0
    case C(h):
      u = K(E(t), h)
      g(u)

main = g(C((z, k) -> k(z)))
""")

    // and through a match scrutinee, which loops within one call
    disallowed("""#
enum T[w]:
  E(z: w)
  K[b](x: T[b], f: (b, T[w] -> Int) -> Int)
  C(h: forall q. (q, q -> Int) -> Int)

def g(t: T[a]) -> Int:
  recur t:
    case C(h):
      match K(E(t), h):
        case K(x, f):
          match x:
            case E(z): f(z, y -> g(y))
            case _: 0
        case _: 0
    case _: 0

main = g(C((z, k) -> k(z)))
""")

    // An enclosing constructor's existential is opaque in its fields' types,
    // and an inner constructor's existentials are named apart from it. Here
    // O's b is opaque, so K(E(t), h)'s y is a T[b] holding nothing the def
    // can read. K's own b is dangerous, but it is a different variable, so
    // the verdict must not depend on what O names its existential.
    allowed("""#
enum T[w]:
  E(z: w)
  K[b](y: T[w], f: (b, T[Int] -> Int) -> Int)
  O[b](x: T[b])
  C(n: Int, h: forall q. (q, T[Int] -> Int) -> Int)

def g(t: T[Int]) -> Int:
  loop t:
    case C(_, h): g(O(K(E(t), h)))
    case _: 0
""")

    allowed("""#
enum T[w]:
  E(z: w)
  K[b](y: T[w], f: (b, T[Int] -> Int) -> Int)
  O[c](x: T[c])
  C(n: Int, h: forall q. (q, T[Int] -> Int) -> Int)

def g(t: T[Int]) -> Int:
  loop t:
    case C(_, h): g(O(K(E(t), h)))
    case _: 0
""")

    // the same with the target directly in K's field of type w := O's b
    allowed("""#
enum T[w]:
  E(z: w)
  K[b](y: w, f: (b, T[Int] -> Int) -> Int)
  O[b](x: T[b])
  C(n: Int, h: forall q. (q, T[Int] -> Int) -> Int)

def g(t: T[Int]) -> Int:
  loop t:
    case C(_, h): g(O(K(t, h)))
    case _: 0
""")

    allowed("""#
enum T[w]:
  E(z: w)
  K[b](y: w, f: (b, T[Int] -> Int) -> Int)
  O[c](x: T[c])
  C(n: Int, h: forall q. (q, T[Int] -> Int) -> Int)

def g(t: T[Int]) -> Int:
  loop t:
    case C(_, h): g(O(K(t, h)))
    case _: 0
""")

    // Conservative: x mixes a type variable of the def (at w) with K's
    // dangerous b (at v), so P(t, s) is read at its own type, and its l
    // holds the target, though the next call reads l as an opaque a and f
    // only gets r
    disallowed("""#
enum T[w, v]:
  P(l: w, r: v)
  K[b](x: T[w, b], f: (b, T[Int, Int] -> Int) -> Int)
  C(h: forall q. (q, q -> Int) -> Int, s: T[Int, Int])

def g(t: T[a, Int]) -> Int:
  recur t:
    case C(h, s): g(K(P(t, s), h))
    case K(x, f):
      match x:
        case P(_, r): f(r, y -> g(y))
        case _: 0
    case P(_, _): 0
""")

    // Conservative: conv makes b dangerous by returning a plain T, which
    // the def can't read as smaller, so E(t) is read at its own type
    disallowed("""#
enum T[w]:
  E(z: w)
  K[b](x: T[b], conv: b -> T[Int])
  C(c: forall q. q -> T[Int])

def g(t: T[a]) -> Int:
  loop t:
    case E(_): 0
    case K(_, _): 1
    case C(c): g(K(E(t), c))
""")

    // A dangerous existential field still takes a payload that is smaller
    // at its own type: A(1) holds no T
    allowed("""#
enum T:
  A(n: Int)
  D[b](x: b, f: (b, T -> Int) -> Int)
  C(g: forall q. (q, q -> Int) -> Int)

def ok(t: T) -> Int:
  recur t:
    case C(g): ok(D(A(1), g))
    case D(x, f): f(x, y -> ok(y))
    case A(n): n
""")

    // Conservative: a let-bound value is read at its own type, as the
    // current call would read it, though the next call reads it as a T[a]
    disallowed("""#
enum T[w]:
  E(z: w)
  C(n: Int)

def g(t: T[a]) -> Int:
  loop t:
    case C(_):
      u = E(t)
      g(u)
    case E(_): 0
""")
  }

  test("constructor-rank payload functions that can return the target must be smaller") {
    // the thunk hands back t: bad(C(1)) -> bad(E(_ -> C(1))) -> bad(C(1))
    disallowed("""#
enum T[x]:
  E(th: Unit -> T[Int])
  C(v: x)

def bad(t: T[Int]) -> Int:
  loop t:
    case C(_): bad(E(_ -> t))
    case E(th): bad(th(()))

main = bad(C(1))
""")
  }

  test("constructor-rank payload functions that only take the target take any value") {
    // a T[Int] -> Int can't hand out a T, so its value needn't be smaller
    allowed("""#
enum T[x]:
  D(v: x)
  C(n: Int)

def step(t: T[T[Int] -> Int]) -> Int:
  recur t:
    case C(n): step(D(_ -> n)).add(1)
    case D(_): 0
""")

    // nor can a type declared after T whose field only takes a T
    allowed("""#
enum T[x]:
  D(v: x)
  C(n: Int)

struct Handler(h: T[Int] -> Int)

def step(t: T[Handler]) -> Int:
  recur t:
    case C(n): step(D(Handler(_ -> n))).add(1)
    case D(_): 0
""")
  }

  test("constructor-rank fields of types the package can't see take any value") {
    // Foo is private to RankDepA, so RankDepB's type environment doesn't
    // have it. It was declared before T, so it can't hold a T.
    allowedPackages(
      """package RankDepA

export T()

struct Foo(i: Int)

enum T:
  D(f: Foo)
  C(n: Int)
""",
      """package RankDepB

from RankDepA import T, D, C

def mk(t: T) -> T:
  match t:
    case D(f): D(f)
    case C(_): t

def step(t: T) -> Int:
  recur t:
    case C(_):
      match mk(t):
        case D(f): step(D(f)).add(1)
        case C(_): 0
    case D(_): 0
"""
    )
  }

  test("constructor-rank type arguments the package can't see are opaque") {
    // the target's type comes from a dependency, and Foo's field Bar is
    // private to it, so this package can't read a T out of a Foo
    allowedPackages(
      """package RankOpaqueA

export T(), mk_foo, Foo()

struct Bar(i: Int)
struct Foo(b: Bar)

enum T[x]:
  D(v: x)
  C(n: Int)

def mk_foo(i: Int) -> Foo: Foo(Bar(i))
""",
      """package RankOpaqueB

from RankOpaqueA import T, D, C, mk_foo, Foo

def step(t: T[Foo]) -> Int:
  recur t:
    case C(n): step(D(mk_foo(n))).add(1)
    case D(_): 0
"""
    )
  }

  test("constructor-rank payloads through a dependency's alias must be smaller") {
    // TI = T[Int] comes into bad's inferred type through `same` without
    // being imported, and inference expands it: t has type T[T[Int]], and
    // the payload E(t) is a T[Int] that holds the target:
    // bad(C) -> bad(D(E(C))) -> bad(C) -> ...
    disallowedPackages(
      """package AliasDepA

export T(), TI, same

enum T[x]:
  E(z: T[T[Int]])
  D(v: x)
  C

type TI = T[Int]

def same(_: T[TI], _: T[TI]) -> Int: 0
""",
      """package AliasDepB

from AliasDepA import T, E, D, C, same

def bad(t) -> Int:
  n = same(t, t)
  recur t:
    case C: bad(D(E(t))).add(n)
    case D(E(z)): bad(z)
    case D(_): 0
    case E(_): 0

main = bad(C)
"""
    )
  }

  test("constructor-rank reads the definition of an imported type") {
    // Wrap is imported with its constructor, so its definition, which holds
    // a T, must be what the check sees: bad(C) -> bad(D(Wrap(C))) -> ...
    disallowedPackages(
      """package WrapDepA

export T(), Wrap()

enum T[x]:
  D(v: x)
  C

struct Wrap(w: T[Wrap])
""",
      """package WrapDepB

from WrapDepA import T, D, C, Wrap

def bad(t: T[Wrap]) -> Int:
  loop t:
    case C: bad(D(Wrap(t)))
    case D(Wrap(w)): bad(w)

main = bad(C)
"""
    )
  }

  test("recur does not use constructor-rank rule when current constructor is ambiguous") {
    disallowed("""#
enum Option[a]:
  None
  Some(value: a)

def bad(opt: Option[a]) -> Option[a]:
  recur opt:
    case Some(_) | None:
      bad(None)
""")
  }

  test("loop allows union branches when recursive args are smaller for every branch") {
    allowed("""#
enum T:
  Z
  A(t: T)
  B(t: T)

def ok(v: T) -> T:
  loop v:
    case A(x) | B(x):
      ok(x)
    case Z:
      Z
""")
  }

  test("tuple recur targets allow lexicographic decrease") {
    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def ack(n, m):
  recur (n, m):
    case (Zero, _): Succ(m)
    case (Succ(n_prev), Zero): ack(n_prev, Succ(Zero))
    case (Succ(n_prev), Succ(m_prev)): ack(n_prev, ack(n, m_prev))
""")
  }

  test("tuple loop targets still allow lexicographic decrease") {
    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def down2(n, m):
  loop (n, m):
    case (Zero, _): m
    case (Succ(n_prev), Zero): down2(n_prev, Zero)
    case (Succ(_), Succ(m_prev)): down2(n, m_prev)
""")
  }

  test("tuple recur targets reject non-lexicographic recursion") {
    disallowed("""#
enum Nat: Zero, Succ(prev: Nat)

def bad(n, m):
  recur (n, m):
    case (Succ(n_prev), _): bad(n_prev, Succ(m))
    case (Zero, Succ(m_prev)): bad(Succ(Zero), m_prev)
    case (Zero, Zero): Zero
""")
  }

  test("tuple loop allows singleton empty list literal in unchanged earlier component") {
    allowed("""#
enum Nat:
  Z
  S(prev: Nat)

enum LL[a]:
  Empty
  Cons(head: a, tail: LL[a])
  Mapped[b](source: LL[b], fn: b -> a)

def step(rem: Nat, current: LL[a], pending: List[LL[a]]) -> Int:
  loop (rem, pending, current):
    case (_, _, Cons(_, tail)):
      step(rem, tail, pending)
    case (_, [], Mapped(source, _)):
      step(rem, source, [])
    case (_, [next, *rest], Empty):
      step(rem, next, rest)
    case _:
      0
""")
  }

  test("tuple loop allows singleton alias substitution ([] as e then e)") {
    allowed("""#
enum Nat:
  Z
  S(prev: Nat)

enum LL[a]:
  Empty
  Cons(head: a, tail: LL[a])
  Mapped[b](source: LL[b], fn: b -> a)

def step(rem: Nat, current: LL[a], pending: List[LL[a]]) -> Int:
  loop (rem, pending, current):
    case (_, _, Cons(_, tail)):
      step(rem, tail, pending)
    case (_, [] as e, Mapped(source, _)):
      step(rem, source, e)
    case (_, [next, *rest], Empty):
      step(rem, next, rest)
    case _:
      0
""")
  }

  test("tuple loop allows mixing [] and EmptyList singleton forms") {
    allowed("""#
enum Nat:
  Z
  S(prev: Nat)

enum LL[a]:
  Empty
  Cons(head: a, tail: LL[a])
  Mapped[b](source: LL[b], fn: b -> a)

def step(rem: Nat, current: LL[a], pending: List[LL[a]]) -> Int:
  loop (rem, pending, current):
    case (_, _, Cons(_, tail)):
      step(rem, tail, pending)
    case (_, [], Mapped(source, _)):
      step(rem, source, EmptyList)
    case (_, EmptyList, Empty):
      0
    case (_, [next, *rest], Empty):
      step(rem, next, rest)
    case _:
      0
""")
  }

  test("tuple loop allows custom singleton constructor literal in unchanged earlier component") {
    allowed("""#
enum Nat:
  Z
  S(prev: Nat)

enum MyList[a]:
  EList
  NList(head: a, tail: MyList[a])

enum LL[a]:
  Empty
  Cons(head: a, tail: LL[a])
  Mapped[b](source: LL[b], fn: b -> a)

def step(rem: Nat, current: LL[a], pending: MyList[LL[a]]) -> Int:
  loop (rem, pending, current):
    case (_, _, Cons(_, tail)):
      step(rem, tail, pending)
    case (_, EList, Mapped(source, _)):
      step(rem, source, EList)
    case (_, NList(next, rest), Empty):
      step(rem, next, rest)
    case _:
      0
""")
  }

  test("tuple loop allows custom singleton alias substitution (EList as e then e)") {
    allowed("""#
enum Nat:
  Z
  S(prev: Nat)

enum MyList[a]:
  EList
  NList(head: a, tail: MyList[a])

enum LL[a]:
  Empty
  Cons(head: a, tail: LL[a])
  Mapped[b](source: LL[b], fn: b -> a)

def step(rem: Nat, current: LL[a], pending: MyList[LL[a]]) -> Int:
  loop (rem, pending, current):
    case (_, _, Cons(_, tail)):
      step(rem, tail, pending)
    case (_, EList as e, Mapped(source, _)):
      step(rem, source, e)
    case (_, NList(next, rest), Empty):
      step(rem, next, rest)
    case _:
      0
""")
  }

  test("loop supports Int targets with provable decrease and non-negative next values") {
    allowed("""#
def int_loop[a](i: Int, state: a, fn: (Int, a) -> (Int, a)) -> a:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      (next_i, next_state) = fn(i, state)
      c = match cmp_Int(next_i, 0):
        case LT | EQ: False
        case _: True
      if c:
        cmp = cmp_Int(next_i, i)
        decreasing = match cmp:
          case LT | EQ: cmp matches LT
          case _: False
        if decreasing:
          int_loop(next_i, next_state, fn)
        else:
          next_state
      else:
        next_state
    case _:
      state
""")
  }

  test("tuple loop targets allow mixed structural and Int decreases") {
    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def mixed(n: Nat, i: Int) -> Int:
  loop (n, i):
    case (Zero, _):
      i
    case (Succ(prev), (1 | 2) as one_or_two):
      mixed(prev, one_or_two.sub(1))
    case (Succ(prev), i1):
      next_i = i1.sub(1)
      if cmp_Int(next_i, 0) matches GT:
        mixed(n, next_i)
      else:
        mixed(prev, 10)
""")
  }

  test("Int recursion allows i.sub(2) when guard proves i > 1") {
    allowed("""#
def ok(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 1) matches GT:
      ok(i.sub(2))
    case _:
      i
""")
  }

  test("Int recursion keeps the bound in a tuple loop guard") {
    allowed("""#
def run(n: Int, xs: List[Int]) -> Int:
  loop (n, xs):
    case (_, []) if cmp_Int(n, 0) matches GT: run(n.sub(1), [])
    case _: n
""")
  }

  test("Int recursion keeps the bound with a named list test") {
    allowedPackages("""package Repro/Named
export run

def run(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _:
      empty = xs matches []
      if and(cmp_Int(n, 0) matches GT, empty): run(n.sub(1), xs)
      else: n
""")
  }

  test("Int recursion keeps the bound with an inline list test") {
    allowedPackages("""package Repro/Inline
export run

def run(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _:
      if and(cmp_Int(n, 0) matches GT, xs matches []): run(n.sub(1), xs)
      else: n
""")
  }

  test("Int recursion keeps the bound with an inline predicate on the left") {
    allowed("""#
def run(n: Int, p: Int -> Bool) -> Int:
  loop n:
    case _ if and(p(n), cmp_Int(n, 0) matches GT): run(n.sub(1), p)
    case _: n
""")
  }

  test("Int recursion keeps the bound when an or with an inline test misses") {
    allowed("""#
def run(n: Int, s: String) -> Int:
  loop n:
    case _ if or(cmp_Int(n, 0) matches LT | EQ, s matches ""): n
    case _: run(n.sub(1), s)
""")
  }

  test("Int recursion keeps inline tests in fallthrough guards with renamed binders") {
    // Both list patterns match. The guard on k must have failed, so
    // n > step. The other operand reads a List from the outer scope.
    allowed("""#
def run(n: Int, xs: List[Int], ys: List[Int]) -> Int:
  loop n:
    case _:
      match xs:
        case [k, *_] if or(cmp_Int(n, k) matches LT | EQ, ys matches []): n
        case [step, *_] if cmp_Int(step, 0) matches GT: run(n.sub(step), xs, ys)
        case _: n
""")
  }

  test("Int recursion checks both decrements under an inline list test") {
    allowed("""#
def run(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _ if cmp_Int(n, 1) matches GT:
      next = if xs matches []: n.sub(1)
             else: n.sub(2)
      run(next, xs)
    case _: n
""")
  }

  test("Int recursion uses all known conjuncts around an inline test") {
    // n > k and k > 0 are both needed for the step.
    allowed("""#
both = and

def run(n: Int, k: Int, xs: List[Int]) -> Int:
  loop n:
    case _ if both(
      cmp_Int(n, k) matches GT,
      both(xs matches [_, *_], cmp_Int(k, 0) matches GT)
    ): run(n.sub(k), k, xs)
    case _: n
""")
  }

  test("Int recursion uses both bounds of a locally defined conjunction") {
    allowed("""#
def run(n: Int, k: Int, xs: List[Int]) -> Int:
  def both(a: Bool, b: Bool) -> Bool:
    match (a, b):
      case (True, True): True
      case _: False

  loop n:
    case _ if both(cmp_Int(n, k) matches GT, both(xs matches [], cmp_Int(k, 0) matches GT)):
      run(n.sub(k), k, xs)
    case _: n
""")
  }

  test("Int recursion recognizes a rewritten inline conjunction and its alias") {
    allowed("""#
def run(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _:
      both = (a, b) -> not(or(not(a), not(b)))
      check = both
      if check(xs matches [], cmp_Int(n, 0) matches GT): run(n.sub(1), xs)
      else: n
""")
  }

  test("Int recursion uses a bound implied by every alternative of a guard") {
    // Neither list test is understood. Whichever alternative was true,
    // n is positive. There is no top-level conjunction to split.
    allowed("""#
def run(n: Int, xs: List[Int], ys: List[Int]) -> Int:
  loop n:
    case _ if or(
      and(cmp_Int(n, 0) matches GT, xs matches []),
      and(ys matches [], cmp_Int(n, 1) matches GT)
    ): run(n.sub(1), xs, ys)
    case _: n
""")
  }

  test("Int recursion keeps a bound implied by a local helper with three inputs") {
    allowed("""#
def run(n: Int, xs: List[Int], ys: List[Int]) -> Int:
  def check(bound: Bool, x: Bool, y: Bool) -> Bool:
    or(and(bound, x), and(bound, y))

  loop n:
    case _ if check(cmp_Int(n, 0) matches GT, xs matches [], ys matches []):
      run(n.sub(1), xs, ys)
    case _: n
""")
  }

  test("Int recursion keeps a bound when a local helper captures an unknown test") {
    allowed("""#
def run(n: Int, xs: List[Int], ys: List[Int]) -> Int:
  def check(bound: Bool, x: Bool) -> Bool:
    or(and(bound, x), and(bound, ys matches []))

  loop n:
    case _ if check(cmp_Int(n, 0) matches GT, xs matches []):
      run(n.sub(1), xs, ys)
    case _: n
""")
  }

  test("Int recursion needs a bound on every possible path through a helper") {
    // bad(0, [], [1]) can keep taking the second alternative.
    intObligationFails("bad")("""#
def bad(n: Int, xs: List[Int], ys: List[Int]) -> Int:
  def check(bound: Bool, x: Bool, y: Bool) -> Bool:
    or(and(bound, y), x)

  loop n:
    case _ if check(cmp_Int(n, 0) matches GT, xs matches [], ys matches []):
      bad(n.sub(1), xs, ys)
    case _: n
""")
  }

  test("Int recursion cannot infer a bound from the arguments of an unknown function") {
    // A caller can supply a function that always returns True.
    intObligationFails("bad")("""#
def bad(n: Int, p: (Bool, Bool) -> Bool) -> Int:
  loop n:
    case _ if p(cmp_Int(n, 0) matches GT, True): bad(n.sub(1), p)
    case _: n
""")
  }

  test("Int recursion recognizes an unknown predicate both inline and through a helper") {
    allowed("""#
def run(n: Int, p: Int -> Bool) -> Int:
  def check(x: Int) -> Bool:
    p(x)

  loop n:
    case _ if or(cmp_Int(n, 0) matches GT, check(n)):
      if p(n): n
      else: run(n.sub(1), p)
    case _: n
""")
  }

  test("Int recursion keeps the bound through nested helpers with a capture") {
    def source(op: String) = s"""#
def count(n: Int, flag: Bool) -> Int:
  def gate(x: Bool) -> Bool:
    $op($op(x, flag), x)

  loop n:
    case _ if gate(gate(gate(cmp_Int(n, 0) matches GT))): count(n.sub(1), flag)
    case _: n
"""
    allowed(source("and"))
    // At flag = True, disjunction permits the call even when n = 0.
    intObligationFails("count")(source("or"))
  }

  test("Int recursion cannot take a bound from a shadowed capture in a helper") {
    // The helper closed over the original flag. Calling bad(0, True)
    // recurses even though the flag at the call site is False.
    intObligationFails("bad")("""#
def bad(n: Int, flag: Bool) -> Int:
  def check(bound: Bool, x: Bool) -> Bool:
    or(flag, and(bound, x))

  loop n:
    case _:
      flag = False
      if check(cmp_Int(n, 0) matches GT, not(flag)): bad(n.sub(1), True)
      else: n
""")
  }

  test("Int recursion cannot assume an inline helper ignores captured values") {
    // At flag = True this guard is always true, even for n <= 0.
    intObligationFails("bad")("""#
def bad(n: Int, flag: Bool) -> Int:
  def both(a: Bool, b: Bool) -> Bool:
    if flag: True
    else: and(a, b)

  loop n:
    case _ if both(cmp_Int(n, 0) matches GT, True): bad(n.sub(1), flag)
    case _: n
""")
  }

  test("Int recursion drops a local conjunction when its name is rebound") {
    // At n = 0 and flag = True the inner disjunction can still be true.
    intObligationFails("bad")("""#
def bad(n: Int, flag: Bool) -> Int:
  both = and
  loop n:
    case _ if both(flag, flag):
      both = (a, b) -> or(a, b)
      if both(cmp_Int(n, 0) matches GT, flag): bad(n.sub(1), flag)
      else: n
    case _: n
""")
  }

  test("Int recursion keeps a bound in a Boolean match with an opaque arm") {
    allowed("""#
def run(n: Int, p: Int -> Bool) -> Int:
  loop n:
    case _:
      check = p(n) if cmp_Int(n, 0) matches GT else False
      if check: run(n.sub(1), p)
      else: n
""")
  }

  test("Int recursion keeps a bound in a tuple with an inline list pattern") {
    allowed("""#
def run(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _:
      if (cmp_Int(n, 0), xs) matches (GT, []): run(n.sub(1), xs)
      else: n
""")
  }

  test("Int recursion keeps the same test when used twice inline") {
    allowed("""#
def run(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _ if or(cmp_Int(n, 0) matches GT, xs matches []):
      if xs matches []: n
      else: run(n.sub(1), xs)
    case _: n
""")
  }

  test("Int recursion cannot infer which operand made an and false or an or true") {
    // At n = 0 and xs = [1] the and is false. At n = 0 and xs = [] the
    // or is true. Neither branch proves n > 0.
    disallowed("""#
def bad(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _ if and(cmp_Int(n, 0) matches LT | EQ, xs matches []): n
    case _: bad(n.sub(1), xs)
""")
    disallowed("""#
def bad(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _ if or(cmp_Int(n, 0) matches GT, xs matches []): bad(n.sub(1), xs)
    case _: n
""")
  }

  test("Int recursion keeps unrelated inline tests independent") {
    // bad(0, [], [1]) counts down forever.
    intObligationFails("bad")("""#
def bad(n: Int, xs: List[Int], ys: List[Int]) -> Int:
  loop n:
    case _ if and(xs matches [], not(ys matches [])): bad(n.sub(1), xs, ys)
    case _: n
""")
  }

  test("Int recursion does not reuse a test after a name it reads is rebound") {
    // The first xs is empty and the second is not.
    intObligationFails("bad")("""#
def bad(n: Int, xs: List[Int]) -> Int:
  loop n:
    case _ if xs matches []:
      xs = [1]
      if xs matches []: n
      else: bad(n.sub(1), [])
    case _: n
""")
    // With p = x -> eq_Int(x, 0) and k = 0, the earlier guard fails
    // and the later guard succeeds. They read different k's.
    intObligationFails("bad")("""#
def bad(n: Int, k: Int, p: Int -> Bool) -> Int:
  loop n:
    case _:
      match 1:
        case k if p(k): n
        case _ if p(k): bad(n.sub(1), k, p)
        case _: n
""")
  }

  test("Int recursion keeps the bound through a repeated predicate call") {
    allowed("""#
def run(n: Int, p: Int -> Bool) -> Int:
  loop n:
    case _ if and(p(n), implies(p(n), cmp_Int(n, 0) matches GT)):
      run(n.sub(1), p)
    case _: n
""")
  }

  test("Int recursion keeps inline tests of sibling pattern bindings independent") {
    // With p = x -> eq_Int(x, 1), the first k is 0 and the second is 1.
    // Sharing p(k) would make the recursive call look unreachable.
    intObligationFails("bad")("""#
def bad(n: Int, p: Int -> Bool) -> Int:
  loop n:
    case _:
      match (0, 1):
        case (k, _) if p(k): n
        case (_, k) if p(k): bad(n.sub(1), p)
        case _: n
""")
  }

  test("Int recursion can use a guard on the very expression passed to the call") {
    allowed("""#
def run(n: Int, f: Int -> Int) -> Int:
  loop n:
    case _ if and(cmp_Int(f(n), 0) matches EQ | GT, cmp_Int(f(n), n) matches LT):
      run(f(n), f)
    case _: n
""")
    // The bound on f(n) says nothing about g(n).
    intObligationFails("bad")("""#
def bad(n: Int, f: Int -> Int, g: Int -> Int) -> Int:
  loop n:
    case _ if and(cmp_Int(f(n), 0) matches EQ | GT, cmp_Int(f(n), n) matches LT):
      bad(g(n), f, g)
    case _: n
""")
  }

  test("Int recursion keeps comparison results of matches on lists") {
    allowed("""#
def run(n: Int, xs: List[Int], f: Int -> Comparison) -> Int:
  loop n:
    case _:
      c = match xs:
        case []: cmp_Int(n, 0)
        case _: f(n)
      if and(c matches GT, xs matches []): run(n.sub(1), xs, f)
      else: n
""")
  }

  test("Int recursion checks opaque arms only where they can be taken") {
    allowed("""#
def run(n: Int, f: Int -> Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 0) matches GT:
      next = f(n) if eq_Int(n, 0) else n.sub(1)
      run(next, f)
    case _: n
""")
    intObligationFails("bad")("""#
def bad(n: Int, f: Int -> Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 0) matches GT:
      next = f(n) if eq_Int(n, 1) else n.sub(1)
      bad(next, f)
    case _: n
""")
  }

  test("Int recursion lowers predef and/or/not aliases into SMT guard facts") {
    allowed("""#
both = and
either = or
neg = not

def ok(i: Int) -> Int:
  loop i:
    case _ if both(
      neg(cmp_Int(i, 0) matches LT | EQ),
      either(cmp_Int(i, 2) matches GT, cmp_Int(i, 2) matches EQ)
    ):
      ok(i.sub(2))
    case _:
      i
""")
  }

  test("Int recursion lowers predef xor/implies aliases into SMT guard facts") {
    allowed("""#
both = and
exclusive = xor
follows = implies

def ok(i: Int) -> Int:
  loop i:
    case _ if both(
      follows(cmp_Int(i, 0) matches LT, False),
      follows(
        exclusive(
          cmp_Int(i, 0) matches LT,
          cmp_Int(i, 0) matches LT | EQ
        ),
        False
      )
    ):
      ok(i.sub(1))
    case _:
      i
""")
  }

  test("Int recursion lowers total string-pattern guard matches via final fallback") {
    allowed("""#
def walk(idx: Int, txt: String) -> Int:
  loop idx:
    case _ if (
      match txt:
        case "${_}": cmp_Int(idx, 0) matches GT
    ):
      walk(idx.sub(1), txt)
    case _:
      idx
""")
  }

  test("loop Int recursion accepts equivalent add(-1) decrement") {
    allowed("""#
def demo(n: Int) -> Int:
  def go(rem: Int, acc: Int) -> Int:
    loop rem:
      case _ if cmp_Int(rem, 0) matches GT:
        go(rem.add(-1), acc.add(rem))
      case _:
        acc

  go(n, 0)
""")
  }

  test("loop Int recursion accepts infix decrement via top-level operator alias") {
    allowed("""#
def operator +(a, b): a.add(b)
def operator -(a, b): a.sub(b)
def operator >(a, b): cmp_Int(a, b) matches GT

def demo(n: Int) -> Int:
  def go(rem: Int, acc: Int) -> Int:
    loop rem:
      case _ if rem > 0:
        go(rem - 1, acc + rem)
      case _:
        acc

  go(n, 0)
""")
  }

  test("loop Int recursion accepts infix decrement via operator assignment alias") {
    allowed("""#
operator - = sub

def demo(n: Int) -> Int:
  def go(rem: Int, acc: Int) -> Int:
    loop rem:
      case _ if cmp_Int(rem, 0) matches GT:
        go(rem - 1, acc.add(rem))
      case _:
        acc

  go(n, 0)
""")
  }

  test("loop allows thunk force on branch-proven smaller local") {
    allowed("""#
enum Stream:
  End
  More(next: () -> Stream)

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case More(th):
      consume(th())
""")
  }

  test("tuple loop targets allow lexicographic decrease via thunk force") {
    allowed("""#
enum Stream:
  End
  More(next: () -> Stream)

def keep_flag(flag: Bool, s: Stream) -> Stream:
  loop (flag, s):
    case (_, End):
      End
    case (f0, More(th)):
      keep_flag(f0, th())
""")
  }

  test("recur rejects thunk recursion through non-local helper function") {
    disallowed("""#
enum Stream:
  End
  More(next: () -> Stream)

def force(th: () -> Stream) -> Stream:
  th()

def bad(s: Stream) -> Stream:
  recur s:
    case End:
      End
    case More(th):
      bad(force(th))
""")
  }

  test("function fields: any input in a fixed domain selects a child") {
    allowed("""#
enum Stream:
  End
  Step(next: Int -> Stream)

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case Step(step):
      consume(step(0))
""")

    allowed("""#
enum Stream:
  End
  More(next: () -> Stream)

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case More(th):
      unit = ()
      consume(th(unit))
""")

    allowed("""#
type Key = (Int, Bool)
enum Tree[a]:
  Leaf(value: a)
  Node[b](child: Key -> Tree[b], finish: b -> a)

def read[a](t: Tree[a], i: Int) -> a:
  recur t:
    case Leaf(x): x
    case Node(child, finish):
      next = child((i.add(1), True))
      finish(read(next, i))
""")
  }

  test("function fields: use the paired input of the same target") {
    allowed("""#
enum Foo:
  Done(result: Int)
  More[x](foo: x, fn: x -> Foo)

def run(t: Foo) -> Int:
  loop t:
    case Done(n): n
    case More(x, fn):
      arg = x
      step = fn
      run(step(arg))

main = run(More(Done(42), x -> x))
""")

    allowed("""#
enum Foo[a]:
  Done
  More(x: a, next: a -> Foo[a])

def run[a](flag: Bool, t: Foo[a]) -> Int:
  loop (flag, t):
    case (b, whole):
      match whole:
        case Done: 0
        case More(x, next): run(b, next(x))
""")
  }

  test("function fields: constructor rank cannot smuggle the parent to identity") {
    def rejectsRank(source: String): Unit = {
      val (errors, _) = recursionDiagnosticsOf(source)
      assertEquals(errors.map(_.err.region.start), List(source.indexOf("bad(More(t,")))
    }

    // Seed(id) -> More(Seed(id), id) -> Seed(id). Only the first call
    // should fail. The second call is a valid paired projection.
    rejectsRank("""#
enum T:
  Done
  More[x](arg: x, fn: x -> T)
  Seed(ident: forall b. b -> b)

def bad(t: T) -> Int:
  loop t:
    case Done: 0
    case More(x, fn): bad(fn(x))
    case Seed(ident): bad(More(t, ident))

main = bad(Seed(x -> x))
""")

    // Same cycle with a := T[a] at the first call. The input field is a
    // parameter of T, and the existential is in the function's result.
    rejectsRank("""#
enum T[a]:
  More[b](arg: a, fn: a -> T[b])
  Seed(ident: forall b. b -> b)

def bad[a](t: T[a]) -> Int:
  loop t:
    case More(x, fn): bad(fn(x))
    case Seed(ident): bad(More(t, ident))

main = bad(Seed(x -> x): T[Int])
""")

    allowed("""#
enum T:
  Done
  More[x](arg: x, fn: x -> T)
  Seed(child: T, ident: forall b. b -> b)

def run(t: T) -> Int:
  loop t:
    case Done: 0
    case More(x, fn): run(fn(x))
    case Seed(child, ident): run(More(child, ident))
""")
  }

  test("function fields: a caller-chosen instantiation cannot return the parent") {
    disallowed("""#
struct Relay(f: forall a. a -> a)

def bad(t: Relay) -> Int:
  loop t:
    case Relay(f):
      g: Relay -> Relay = f
      bad(g(t))

main = bad(Relay(x -> x))
""")

    // The rank step is valid. But at a := T[a] we could then supply
    // the original parent as an unrelated argument of the new call.
    val source = """#
enum T[a]:
  More[b](fn: a -> T[b], saved: b)
  Seed(ident: forall z. z -> z, value: a)

def bad[a](t: T[a], other: a) -> Int:
  loop t:
    case More(fn, saved): bad(fn(other), saved)
    case Seed(ident, value): bad(More(ident, value), t)

main = bad(Seed(x -> x, 1), 1)
"""
    val (errors, _) = recursionDiagnosticsOf(source)
    assertEquals(errors.map(_.err.region.start), List(source.indexOf("bad(fn(other)")))
  }

  test("function fields: rebinding either name drops its role") {
    disallowed("""#
enum T:
  Done
  More(fn: Int -> T)

def bad(t: T) -> Int:
  loop t:
    case Done: 0
    case More(fn):
      fn = (i: Int) -> t
      bad(fn(0))
""")

    disallowed("""#
enum T[a]:
  Done
  More(arg: a, fn: a -> T[a])

def bad[a](t: T[a], other: a) -> Int:
  loop t:
    case Done: 0
    case More(x, fn):
      x = other
      bad(fn(x), other)
""")
  }

  test("function fields: matching types alone do not identify a paired input") {
    disallowed("""#
enum T[a, b]:
  Done
  More(x: a, fn: b -> T[a, b])

def run(t: T[Int, Int]) -> Int:
  loop t:
    case Done: 0
    case More(x, fn): run(fn(x))
""")

    // The outer recursive call decreases, but computing its input loops.
    val source = """#
enum T:
  Done
  More(fn: Int -> T)

def bad(t: T) -> Int:
  recur t:
    case Done: 0
    case More(fn): bad(fn(bad(t)))
"""
    val (errors, _) = recursionDiagnosticsOf(source)
    assertEquals(errors.map(_.err.region.start), List(source.indexOf("bad(t)")))
  }

  test("function fields: callbacks cannot inject the target or inherit a shadowed field") {
    disallowed("""#
enum T:
  Done
  More(step: Int -> T, send: forall a. (a, a -> Int) -> Int)

def bad(t: T) -> Int:
  recur t:
    case Done: 0
    case More(step, send):
      send((_: Int) -> t, step -> bad(step(0)))

main = bad(More(_ -> Done, (a, k) -> k(a)))
""")

    // As with fn(x), the callback can recover t from the abstract a
    // chosen by the rank step. send has type (a, T[b] -> Int) -> Int.
    val source = """#
enum T[a]:
  More[b](arg: a, send: (a, T[b] -> Int) -> Int)
  Seed(g: forall z. (z, z -> Int) -> Int)

def bad[a](t: T[a]) -> Int:
  recur t:
    case More(x, send): send(x, y -> bad(y))
    case Seed(g): bad(More(t, g))

main = bad(Seed((z, k) -> k(z)): T[Int])
"""
    val (errors, _) = recursionDiagnosticsOf(source)
    assertEquals(errors.map(_.err.region.start), List(source.indexOf("bad(More(t,")))

    // Covariant but outside the fixed-domain rule.
    disallowed("""#
enum T:
  Done
  More(fn: (T -> Int) -> T)

def bad(t: T) -> Int:
  loop t:
    case Done: 0
    case More(fn): bad(fn(_ -> 1))
""")

    // A projection can also be the source of a parametric callback.
    allowed("""#
enum T:
  Done
  More(fn: Int -> T)

def each[a](x: a, cb: a -> Int) -> Int: cb(x)

def count(t: T) -> Int:
  recur t:
    case Done: 0
    case More(fn): each(fn(0), child -> count(child))
""")

    allowed("""#
enum T:
  Done
  More(fn: Bool -> T, use: (T -> Int) -> Int)

def count(t: T) -> Int:
  recur t:
    case Done: 0
    case More(fn, use):
      use(child -> count(child).add(count(fn(False))))
""")
  }

  test("reachable callbacks: polymorphic recursion cannot supply the parent separately") {
    // Starting at Seed((z, k) -> k(z), 1), a := T[Int] in the second
    // call. The saved field is fine. It is other that holds the parent.
    val data = """#
enum T[a]:
  More[b](send: (a, T[b] -> Int) -> Int, saved: b)
  Seed(g: forall z. (z, z -> Int) -> Int, value: a)
"""
    def rejectCallback(types: String, body: String): Unit = {
      val source = types + body
      val (errors, _) = recursionDiagnosticsOf(source)
      assertEquals(errors.map(_.err.region.start), List(source.indexOf("bad(y")))
    }

    rejectCallback(data, """
def bad[a](t: T[a], other: a) -> Int:
  recur t:
    case More(send, saved): send(other, y -> bad(y, saved))
    case Seed(g, value): bad(More(g, value), t)
""")

    rejectCallback(data, """
def bad[a](t: T[a]) -> (a -> Int):
  recur t:
    case More(send, saved): other -> send(other, y -> bad(y)(saved))
    case Seed(g, value): _ -> bad(More(g, value))(t)
""")

    // The parent need not reach send as an a. Here pack converts it to
    // the existential c first. After the rank step pack is the identity
    // and c is T[Int], so send still hands the parent to the callback.
    val converted = """#
enum T[a]:
  More[b, c](send: (c, T[b] -> Int) -> Int, pack: a -> c, saved: b)
  Seed(g: forall z. (z, z -> Int) -> Int, idf: forall z. z -> z, value: a)
"""

    rejectCallback(converted, """
def bad[a](t: T[a], other: a) -> Int:
  recur t:
    case More(send, pack, saved): send(pack(other), y -> bad(y, saved))
    case Seed(g, idf, value): bad(More(g, idf, value), t)

main = bad(Seed((z, k) -> k(z), x -> x, 1), 1)
""")

    rejectCallback(converted, """
def bad[a](t: T[a]) -> (a -> Int):
  recur t:
    case More(send, pack, saved): other -> send(pack(other), y -> bad(y)(saved))
    case Seed(g, idf, value): _ -> bad(More(g, idf, value))(t)
""")
  }

  test("reachable callbacks: with a separate input, only variables the target cannot know are passed in") {
    // T is covariant in a, so nothing reachable from t can take default.
    allowed("""#
enum T[a]:
  Leaf(value: a)
  More(each: (T[a] -> Int) -> Int)

def count[a](t: T[a], default: a) -> Int:
  recur t:
    case Leaf(_): 1
    case More(each): each(child -> count(child, default))
""")

    val rose = """#
enum Rose[a]:
  Leaf(value: a)
  Node(each: forall r. (r, (r, Rose[a]) -> r) -> r)
"""

    // b is not in the target's type, so each is parametric in it.
    allowed(rose + """
def fold[a, b](t: Rose[a], default: a, init: b, fn: (b, a) -> b) -> b:
  recur t:
    case Leaf(_): fn(init, default)
    case Node(each): each(init, (acc, kid) -> fold(kid, default, acc, fn))
""")

    // The same for a variable of a def around the recursive one.
    allowed(rose + """
def bump[b](pair: (b, Int), n: Int) -> (b, Int):
  (acc, m) = pair
  (acc, m.add(n))

def count_all[a, b](root: Rose[a], init: b) -> Int:
  def go[e](t: Rose[e], default: e) -> Int:
    recur t:
      case Leaf(_): 1
      case Node(each):
        (_, total) = each((init, 0), (pair, kid) -> bump(pair, go(kid, default)))
        total
  match root:
    case Leaf(v): go(root, v)
    case Node(_): 0
""")

    // At r := a the caller's default could be handed in.
    disallowed(rose + """
def last[a](t: Rose[a], default: a) -> a:
  recur t:
    case Leaf(v): v
    case Node(each): each(default, (_, kid) -> last(kid, default))
""")

    val packed = """#
enum T[a]:
  Leaf(value: a)
  More[c](seed: c, send: (c, T[a] -> Int) -> Int)
"""

    // The input is packed with send, and the caller supplies nothing else.
    allowed(packed + """
def count[a](t: T[a]) -> Int:
  recur t:
    case Leaf(_): 1
    case More(seed, send): send(seed, child -> count(child))
""")

    // Conservative: no field of T can make a c from default.
    disallowed(packed + """
def count[a](t: T[a], default: a) -> Int:
  recur t:
    case Leaf(_): 1
    case More(seed, send): send(seed, child -> count(child, default))
""")

    // A second variable of the target is as unsafe as the supplied one:
    // pack makes an e from the caller's a.
    disallowed("""#
enum T[a, e]:
  Leaf(value: a)
  More(pack: a -> e, send: (e, T[a, e] -> Int) -> Int)

def count[a, e](t: T[a, e], default: a) -> Int:
  recur t:
    case Leaf(_): 1
    case More(pack, send): send(pack(default), child -> count(child, default))
""")
  }

  test("function fields: other tuple components do not justify a decrease") {
    disallowed("""#
enum T:
  Done
  More(fn: Int -> T)

def bad(a: T, b: T) -> Int:
  loop (a, b):
    case (_, Done): 0
    case (_, More(fn)): bad(fn(0), b)
""")
  }

  test("thunk-force rule allows polymorphic recursion when recur target type is unchanged") {
    allowed("""#
enum Fuel:
  Done
  Step(next: () -> Fuel)

def run[a](fuel: Fuel, value: a) -> a:
  recur fuel:
    case Done:
      value
    case Step(next):
      (_, out) = run(next(), (value, value))
      out
""")
  }

  test("recur allows thunk force when thunk returns a polymorphic recur target") {
    allowed("""#
enum FreeF[a]:
  Done(value: a)
  Mapped[b](thunk: () -> FreeF[b], fn: b -> a)

def eval[a](ff: FreeF[a]) -> a:
  recur ff:
    case Done(v):
      v
    case Mapped(thunk, fn):
      fn(eval(thunk()))
""")
  }

  test("loop allows let-bound thunk force from equal wrapper") {
    allowed("""#
enum Stream:
  End
  More(next: () -> Stream)

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case More(th):
      next = th()
      consume(next)
""")
  }

  test("loop allows nested match after thunk force") {
    allowed("""#
enum Tree:
  Leaf
  Node(next: () -> Tree)

def step(t: Tree) -> Tree:
  loop t:
    case Leaf:
      Leaf
    case Node(th):
      match th():
        case Leaf:
          Leaf
        case Node(next):
          step(next())
""")
  }

  test("recur allows nested match after thunk force on wrapped payload") {
    allowed("""#
enum LazyList[a: +*]:
  Empty
  Cons(head: () -> a, tail: () -> LazyList[a])

struct Tree(value: Int, children: LazyList[Tree])

def map_Trees(trees: LazyList[Tree]) -> LazyList[Tree]:
  recur trees:
    case Empty:
      Empty
    case Cons(head, tail):
      mapped_head = () -> (
        Tree(h, hs) = head()
        Tree(h, map_Trees(hs))
      )
      mapped_tail = () -> map_Trees(tail())
      Cons(mapped_head, mapped_tail)
""")
  }

  test("loop allows trusted Bosatsu/Lazy.get_Lazy force on smaller local") {
    val lazyPack = PackageName.parts("Bosatsu", "Lazy")
    allowed(
      """#
external type Lazy[a: +*]
external def get_Lazy[a](l: Lazy[a]) -> a

enum Stream:
  End
  More(next: Lazy[Stream])

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case More(l):
      consume(get_Lazy(l))
""",
      lazyPack
    )
  }

  test("loop allows let-bound trusted lazy force from equal wrapper") {
    val lazyPack = PackageName.parts("Bosatsu", "Lazy")
    allowed(
      """#
external type Lazy[a: +*]
external def get_Lazy[a](l: Lazy[a]) -> a

enum Stream:
  End
  More(next: Lazy[Stream])

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case More(l):
      next = get_Lazy(l)
      consume(next)
""",
      lazyPack
    )
  }

  test("loop allows nested match after trusted lazy force") {
    val lazyPack = PackageName.parts("Bosatsu", "Lazy")
    allowed(
      """#
external type Lazy[a: +*]
external def get_Lazy[a](l: Lazy[a]) -> a

enum Tree:
  Leaf
  Node(next: Lazy[Tree])

def step(t: Tree) -> Tree:
  loop t:
    case Leaf:
      Leaf
    case Node(l):
      match get_Lazy(l):
        case Leaf:
          Leaf
        case Node(next):
          step(get_Lazy(next))
""",
      lazyPack
    )
  }

  test("recur allows nested match after trusted lazy force on wrapped payload") {
    val lazyPack = PackageName.parts("Bosatsu", "Lazy")
    allowed(
      """#
external type Lazy[a: +*]
external def lazy[a](fn: () -> a) -> Lazy[a]
external def get_Lazy[a](l: Lazy[a]) -> a

enum LazyList[a: +*]:
  Empty
  Cons(head: Lazy[a], tail: Lazy[LazyList[a]])

struct Tree(value: Int, children: LazyList[Tree])

def map_Trees(trees: LazyList[Tree]) -> LazyList[Tree]:
  recur trees:
    case Empty:
      Empty
    case Cons(head, tail):
      mapped_head = lazy(() -> (
        Tree(h, hs) = get_Lazy(head)
        Tree(h, map_Trees(hs))
      ))
      mapped_tail = lazy(() -> map_Trees(get_Lazy(tail)))
      Cons(mapped_head, mapped_tail)
""",
      lazyPack
    )
  }

  test("recur allows trusted lazy force when lazy returns a polymorphic recur target") {
    val lazyPack = PackageName.parts("Bosatsu", "Lazy")
    allowed(
      """#
external type Lazy[a: +*]
external def get_Lazy[a](l: Lazy[a]) -> a

enum FreeF[a]:
  Done(value: a)
  Mapped[b](thunk: Lazy[FreeF[b]], fn: b -> a)

def eval[a](ff: FreeF[a]) -> a:
  recur ff:
    case Done(v):
      v
    case Mapped(thunk, fn):
      fn(eval(get_Lazy(thunk)))
""",
      lazyPack
    )
  }

  test("lazy-force rule allows polymorphic recursion when recur target type is unchanged") {
    val lazyPack = PackageName.parts("Bosatsu", "Lazy")
    allowed(
      """#
external type Lazy[a: +*]
external def get_Lazy[a](l: Lazy[a]) -> a

enum Fuel:
  Done
  Step(next: Lazy[Fuel])

def run[a](fuel: Fuel, value: a) -> a:
  recur fuel:
    case Done:
      value
    case Step(next):
      (_, out) = run(get_Lazy(next), (value, value))
      out
""",
      lazyPack
    )
  }

  test("recur rejects local get_Lazy when package is not trusted Bosatsu/Lazy") {
    disallowed("""#
external type Lazy[a: +*]
external def get_Lazy[a](l: Lazy[a]) -> a

enum Stream:
  End
  More(next: Lazy[Stream])

def bad(s: Stream) -> Stream:
  recur s:
    case End:
      End
    case More(l):
      bad(get_Lazy(l))
""")
  }

  test("loop allows trusted Bosatsu/Eval.eval force on smaller local") {
    allowedWithEval(
      "Eval, eval",
      """#
enum Stream:
  End
  More(next: Eval[Stream])

def consume(s: Stream) -> Stream:
  loop s:
    case End:
      End
    case More(ev):
      consume(eval(ev))
"""
    )
  }

  // StreamClient gets its Lazy and Eval values from fields of types it
  // imports. It sees the two declarations through what Streams exposes.
  test("Lazy and Eval are trusted in a package that imports neither") {
    allowedPackages(
      coreLazySrc,
      coreEvalSrc,
      """package Streams

from Bosatsu/Lazy import Lazy, get_Lazy
from Bosatsu/Eval import Eval, eval

export Stream(), Later(), force, run
exposes Bosatsu/Eval, Bosatsu/Lazy

enum Stream:
  End
  More(next: Lazy[Stream])

enum Later:
  Stop
  Go(next: Eval[Later])

def force[a](l: Lazy[a]) -> a: get_Lazy(l)

def run[a](e: Eval[a]) -> a: eval(e)
""",
      """package StreamClient

from Streams import Stream, End, More, Later, Stop, Go, force, run

export consume, finish
exposes Streams

def consume(s: Stream) -> Stream:
  loop s:
    case End: End
    case More(next): consume(force(next))

def finish(l: Later) -> Later:
  loop l:
    case Stop: Stop
    case Go(next): finish(run(next))
"""
    )
  }

  test("loop allows nested match after trusted Eval.eval force") {
    allowedWithEval(
      "Eval, eval",
      """#
enum Tree:
  Leaf
  Node(next: Eval[Tree])

def step(t: Tree) -> Tree:
  loop t:
    case Leaf:
      Leaf
    case Node(ev):
      match eval(ev):
        case Leaf:
          Leaf
        case Node(next):
          step(eval(next))
"""
    )
  }

  test("recur allows pattern matching on trusted Eval.flat_map binder args") {
    allowedWithEval(
      "Eval, done, flat_map",
      """#
enum Tree:
  Leaf
  Node(next: Eval[Tree])

def step(t: Tree) -> Eval[Tree]:
  recur t:
    case Leaf:
      done(Leaf)
    case Node(ev):
      flat_map(ev, next -> (
        match next:
          case Leaf:
            done(Leaf)
          case Node(_):
            step(next)
      ))
"""
    )
  }

  test("Eval.flat_map's argument is read outside its lambda, even when the binder shadows it") {
    val imports = "Eval, done, flat_map"
    val header = """#
enum Tree:
  Leaf
  Node(next: Eval[Tree])
"""
    allowedWithEval(
      imports,
      header + """
def walk(t: Tree) -> Eval[Int]:
  recur t:
    case Leaf: done(0)
    case Node(x): flat_map(x, x -> walk(x))
"""
    )

    // walk(t) -> walk(t) -> ...: the outer x is not smaller, so neither is
    // the binder
    disallowedWithEval(
      imports,
      header + """
def walk(t: Tree) -> Eval[Int]:
  recur t:
    case Leaf: done(0)
    case Node(_):
      x = done(t)
      flat_map(x, x -> walk(x))
"""
    )(msg => assert(msg.contains("not lexicographically smaller"), msg))

    // walk(t) -> walk(t) -> ...: the inner binder shadows the smaller x,
    // but is bound to t
    disallowedWithEval(
      imports,
      header + """
def walk(t: Tree) -> Eval[Int]:
  recur t:
    case Leaf: done(0)
    case Node(x): flat_map(x, _ -> flat_map(done(t), x -> walk(x)))
"""
    )(msg => assert(msg.contains("not lexicographically smaller"), msg))
  }

  test("foldl_List proves only source-list elements are strict children") {
    allowedWithEval(
      "Eval, done, defer, flat_map",
      """#
enum Tree:
  Leaf
  Arr(items: List[Tree])
  Obj(items: List[(String, Tree)])

def node_count(tree: Tree) -> Eval[Int]:
  recur tree:
    case Leaf:
      done(1)
    case Arr(items):
      items.foldl_List(done(1), (acc, child) -> (
        n <- acc.flat_map()
        child_n <- defer(_ -> node_count(child)).flat_map()
        done(n.add(child_n))
      ))
    case Obj(items):
      items.foldl_List(done(1), (acc, item) -> (
        n <- acc.flat_map()
        (_, child) = item
        child_n <- defer(_ -> node_count(child)).flat_map()
        done(n.add(child_n))
      ))
"""
    )

    // The list expression is read before the lambda binders enter scope. Its
    // second callback argument still denotes an element when it shadows the
    // source list's name.
    allowed(
      """#
enum Tree:
  Leaf
  Branch(children: List[Tree])

def count(tree: Tree) -> Int:
  recur tree:
    case Leaf: 1
    case Branch(children):
      children.foldl_List(1, (n, children) -> n.add(count(children)))
"""
    )

    // The accumulator starts at the target, so its binder cannot inherit the
    // element descent proof, even when it shadows the source list name.
    disallowedWithMessage("""#
enum Tree:
  Leaf
  Branch(children: List[Tree])

def bad_accumulator(tree: Tree) -> Tree:
  recur tree:
    case Leaf: Leaf
    case Branch(children):
      children.foldl_List(tree, (acc, _) -> bad_accumulator(acc))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }

    disallowedWithMessage("""#
def bad_shadowed_accumulator(items: List[Int]) -> List[Int]:
  recur items:
    case []: []
    case [_, *_]:
      items.foldl_List(items, (items, _) -> bad_shadowed_accumulator(items))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  test("foldl_List trusts only the canonical function over a smaller list") {
    disallowedWithMessage("""#
enum Tree:
  Leaf
  Branch(children: List[Tree])

def bad_unrelated_list(tree: Tree) -> Tree:
  recur tree:
    case Leaf: Leaf
    case Branch(_):
      [tree].foldl_List(Leaf, (_, child) -> bad_unrelated_list(child))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }

    disallowedWithMessage("""#
enum Tree:
  Leaf
  Branch(children: List[Tree])

def foldl_List(
  items: List[Tree],
  initial: Tree,
  callback: (Tree, Tree) -> Tree
) -> Tree:
  callback(initial, initial)

def bad_local_fold(tree: Tree) -> Tree:
  recur tree:
    case Leaf: Leaf
    case Branch(children):
      foldl_List(children, tree, (_, child) -> bad_local_fold(child))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  test("Int recursion rejects non-decreasing recursive calls") {
    disallowedWithMessage("""#
def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT:
      bad(i)
    case _:
      i
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for bad"))
      assert(clue(msg).contains("recur target: i"))
      assert(clue(msg).contains("path condition:"))
    }
  }

  test("Int recursion rejects a call whose next value can be negative and no closer to zero") {
    disallowedWithMessage("""#
def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT:
      bad(i.sub(2))
    case _:
      i
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for bad: (>= "))
      assert(clue(msg).contains("(- "))
      assert(!clue(msg).contains("(* (- 1)"))
      assert(clue(msg).contains("recur target: i"))
      assert(clue(msg).contains("path condition:"))
    }
  }

  test("Int recursion lowers bool matches to ite when computing next Int") {
    allowed("""#
def bool_if(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      next_i = match cmp_Int(i, 1) matches GT:
        case True: i.sub(2)
        case False: i.sub(1)
      bool_if(next_i)
    case _:
      i
""")
  }

  test("Int recursion lowers comparison matches with let-bound guards") {
    allowed("""#
def cmp_guarded(i: Int) -> Int:
  loop i:
    case _ if (
      c = match cmp_Int(i, 2):
        case LT if cmp_Int(i, 0) matches GT: GT
        case LT: LT
        case EQ: GT
        case GT: LT
      c
    ) matches GT:
      next_i = match cmp_Int(i, 2):
        case LT: 0
        case EQ: 1
        case GT: i.sub(1)
      cmp_guarded(next_i)
    case _:
      i
""")
  }

  test("Int recursion reports unsupported SMT Int lowering in recursive args") {
    disallowedWithMessage("""#
def id(i: Int) -> Int:
  f = x -> x
  f(i)

def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT:
      bad(id(i))
    case _:
      i
""") { msg =>
      assert(clue(msg).contains("unable to lower recursive argument"))
      assert(clue(msg).contains("recur target: i"))
      assert(clue(msg).contains("hint: rewrite recursive argument using canonical Int operations"))
    }
  }

  test("Int recursion rejects non-local Int expressions that are equal to current value") {
    disallowed("""#
def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT:
      bad(i.add(0))
    case _:
      i
""")
  }

  test("Int recursion rejects increasing Int expressions immediately") {
    disallowed("""#
def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT:
      bad(i.add(1))
    case _:
      i
""")
  }

  test("Int recursion lowering handles div/mod by zero semantics") {
    disallowed("""#
def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT:
      bad(i.div(0).add(i.mod_Int(0)))
    case _:
      i
""")
  }

  // Bosatsu's 5.mod_Int(-3) is -1, while SMT-LIB's (mod 5 (- 3)) is 2: so
  // here bad(5) calls bad(5) forever, but reading mod_Int as SMT-LIB mod
  // makes the argument look like it decreases.
  test("Int recursion uses Bosatsu's mod_Int for a negative divisor") {
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 2) matches GT:
      bad(i.sub(i.mod_Int(-3)).sub(1))
    case _:
      i
""")
    // i.mod_Int(-3) is in [-2, 0], so this decreases, and stays >= 0
    allowed("""#
def good(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 2) matches GT:
      good(i.add(i.mod_Int(-3)).sub(1))
    case _:
      i
""")
  }

  // mod_Int(a, b) is in [0, b - 1] for b > 0, for a b that is not a constant
  test("Int recursion on a remainder by a variable: Euclid's algorithm") {
    allowed("""#
def gcd(a: Int, b: Int) -> Int:
  loop b:
    case _ if cmp_Int(b, 0) matches GT:
      gcd(b, mod_Int(a, b))
    case _:
      a
""")
    // the same, recursing on the first argument
    allowed("""#
def gcd(a: Int, b: Int) -> Int:
  loop a:
    case _ if cmp_Int(a, 0) matches GT:
      gcd(mod_Int(b, a), a)
    case _:
      b
""")
    // a remainder is smaller than a numerator that is at least the divisor
    allowed("""#
def reduce(a: Int, b: Int) -> Int:
  loop a:
    case _ if cmp_Int(b, 0) matches GT:
      if cmp_Int(a, b) matches GT | EQ:
        reduce(mod_Int(a, b), b)
      else:
        a
    case _:
      a
""")
  }

  test("Int recursion on a remainder by a variable needs the sign of the divisor") {
    // mod_Int(a, 0) is a, which can be anything
    disallowedWithMessage("""#
def bad(a: Int, b: Int) -> Int:
  loop b:
    case _ if cmp_Int(b, 0) matches GT | EQ:
      bad(b, mod_Int(a, b))
    case _:
      a
""") { msg =>
      assert(clue(msg).contains("recur target: b"))
    }
    // and a remainder is not smaller than a numerator below the divisor:
    // bad(1, 2) calls bad(1, 2)
    disallowed("""#
def bad(a: Int, b: Int) -> Int:
  loop a:
    case _ if cmp_Int(b, 0) matches GT:
      if cmp_Int(a, 0) matches GT:
        bad(mod_Int(a, b), b)
      else:
        a
    case _:
      a
""")
  }

  // An Int target decreases when the argument is closer to zero than the
  // target, `|next| < |current|`, which `0 <= next < current` is one way to
  // show.
  test("Int recursion toward zero from below") {
    // for b > 0 the remainder is in [0, b - 1] and for b < 0 it is in
    // [b + 1, 0]: closer to zero than b either way
    allowed("""#
def gcd(a: Int, b: Int) -> Int:
  loop b:
    case 0:
      a
    case _:
      gcd(b, mod_Int(a, b))
""")
    allowed("""#
def count_up(i: Int, acc: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      count_up(i.add(1), acc.add(1))
    case _:
      acc
""")
    // one call is shown smaller by `0 <= next < i` and the other by
    // `|next| < |i|`: both are steps down in the absolute value
    allowed("""#
def to_zero(i: Int, acc: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      to_zero(i.sub(1), acc.add(1))
    case _ if cmp_Int(i, 0) matches LT:
      to_zero(i.add(1), acc.add(1))
    case _:
      acc
""")
    // a step that crosses zero: for i < -1, -(i + 1) is in [1, -i - 1]
    allowed("""#
def flip(i: Int, acc: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, -1) matches LT:
      flip(0.sub(i.add(1)), acc.add(1))
    case _:
      acc
""")
    // not tail calls, and two targets: the second gets closer to zero
    // while the first is the same, or the first gets closer
    allowed("""#
def steps(a: Int, b: Int) -> Int:
  recur (a, b):
    case _ if cmp_Int(b, 0) matches LT:
      steps(a, b.add(1)).add(1)
    case _ if cmp_Int(a, 0) matches LT:
      steps(a.add(1), -5).add(1)
    case _:
      0
""")
  }

  test("Int recursion toward zero: a step has to be strictly closer") {
    // the same distance from zero: bad(1) calls bad(-1), which calls bad(1)
    disallowedWithMessage("""#
def bad(i: Int) -> Int:
  loop i:
    case 0:
      0
    case _:
      bad(0.sub(i))
""") { msg =>
      // what is reported is the half of `0 <= next < i` that failed
      assert(clue(msg).contains("cannot prove Int recursion obligation for bad: (>= (- 0 i_0) 0)"))
      assert(msg.contains("recur target: i"))
    }
    // div rounds down, so div(-1, 2) is -1: bad(-1) calls itself forever
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case 0:
      0
    case _:
      bad(i.div(2))
""")
    // but toward zero from above it does get closer
    allowed("""#
def halve(i: Int, acc: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      halve(i.div(2), acc.add(1))
    case _:
      acc
""")
    // away from zero
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      bad(i.sub(1))
    case _:
      i
""")
    // mod_Int(b, a) is b when a is 0
    disallowed("""#
def bad(a: Int, b: Int) -> Int:
  loop b:
    case 0:
      a
    case _:
      bad(a, mod_Int(b, a))
""")
  }

  // From below zero, `i < next` alone is not enough: the next value also
  // has to be below `-i`. Each def here steps up from a negative `i`.
  test("Int recursion toward zero: a step from below may not pass the other side") {
    // the same distance on the other side, and then it stops, so this one
    // does end. It is rejected because the step is not strictly closer.
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      bad(0.sub(i))
    case _:
      i
""")
    // -1 goes to 1, which is no closer
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      bad(i.add(2))
    case _:
      i
""")
    // farther on the other side
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      bad(0.sub(i).mul(2))
    case _:
      i
""")
    // with a step back that is allowed, it never ends: bad(-1) calls
    // bad(2), which calls bad(-1)
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      bad(0.sub(i).mul(2))
    case _ if cmp_Int(i, 0) matches GT:
      bad(1.sub(i))
    case _:
      0
""")
    // one short of the other side is closer
    allowed("""#
def flip(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches LT:
      flip(0.sub(i).sub(1))
    case _ if cmp_Int(i, 0) matches GT:
      flip(1.sub(i))
    case _:
      0
""")
  }

  // div(n, base) is in [0, n] for n >= 0 and base >= 0, and below n for
  // n > 0 and base >= 2
  test("Int recursion on a quotient by a variable") {
    allowed("""#
def digits(n: Int, base: Int, count: Int) -> Int:
  loop n:
    case _ if cmp_Int(base, 1) matches GT:
      if cmp_Int(n, 0) matches GT:
        digits(n.div(base), base, count.add(1))
      else:
        count
    case _:
      count
""")
    // the same step written with the remainder: n is base * q + r
    allowed("""#
def digits(n: Int, base: Int, count: Int) -> Int:
  loop n:
    case _ if cmp_Int(base, 1) matches GT:
      if cmp_Int(n, 0) matches GT:
        digits(n.sub(n.mod_Int(base)).sub(n.div(base).mul(base)).add(n.div(base)), base, count.add(1))
      else:
        count
    case _:
      count
""")
    // n.div(1) is n: bad(1, 1, 0) calls itself forever
    disallowed("""#
def bad(n: Int, base: Int, count: Int) -> Int:
  loop n:
    case _ if cmp_Int(base, 0) matches GT:
      if cmp_Int(n, 0) matches GT:
        bad(n.div(base), base, count.add(1))
      else:
        count
    case _:
      count
""")
    // n.div(-2) rounds down, so 1.div(-2) is -1, which is no closer to zero
    disallowed("""#
def bad(n: Int, base: Int, count: Int) -> Int:
  loop n:
    case _ if cmp_Int(base, -1) matches LT:
      if cmp_Int(n, 0) matches GT:
        bad(n.div(base), base, count.add(1))
      else:
        count
    case _:
      count
""")
  }

  // Bosatsu's 5.div(-3) is -2, while SMT-LIB's (div 5 (- 3)) is -1: here
  // i.add(i.div(-3).mul(3)) is Bosatsu's i.mod_Int(-3), in [-2, 0], so bad(5)
  // calls bad(5) forever, but with SMT-LIB div it is in [0, 2].
  test("Int recursion uses Bosatsu's div for a negative divisor") {
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 3) matches GT:
      bad(i.sub(i.add(i.div(-3).mul(3))).sub(1))
    case _:
      i
""")
    // i.div(-2) is -ceil(i / 2), so this is floor(i / 2)
    allowed("""#
def good(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      good(i.add(i.div(-2)))
    case _:
      i
""")
  }

  // Each def below does not terminate, and each was accepted while the
  // lowering got the meaning of a match or a binding wrong.

  // bad(6) calls bad(6): the first branch is taken. Lowering the second
  // branch's condition as "the first branch misses" made the first branch
  // unreachable, so next looked like i - 1.
  test("Int recursion lowers overlapping match branches in order") {
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      next = match i:
        case _ if cmp_Int(i, 5) matches GT: i
        case _ if cmp_Int(i, 0) matches GT: i.sub(1)
        case _: 0
      bad(next)
    case _:
      i
""")
    allowed("""#
def good(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      next = match i:
        case _ if cmp_Int(i, 5) matches GT: i.sub(5)
        case _ if cmp_Int(i, 0) matches GT: i.sub(1)
        case _: 0
      good(next)
    case _:
      i
""")
  }

  // bad(1, 0) calls bad(1, 0): the guard's y is i + 10, which is not less
  // than 5. The guard was lowered before the pattern bound y, so it read
  // the argument y, which is.
  test("Int recursion lowers a guard with the names its pattern binds") {
    disallowed("""#
def bad(i: Int, y: Int) -> Int:
  loop i:
    case _ if and((cmp_Int(i, 0) matches GT), (cmp_Int(y, 5) matches LT)):
      next = match i.add(10):
        case y if cmp_Int(y, 5) matches LT: i.sub(1)
        case _: i
      bad(next, y)
    case _:
      i
""")
  }

  // bad(5, 100) calls bad(100, 5), which calls bad(5, 100). The j bound
  // inside the argument of add leaked out, so bad's first argument looked
  // like i - 1.
  test("Int recursion keeps a let's binding inside the let") {
    disallowed("""#
def bad(i: Int, j: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      k = add((
          j = i.sub(1)
          j
        ), 0)
      bad(j, i.add(k.mul(0)))
    case _:
      i
""")
  }

  // bad(5, 100) calls bad(99, 100) forever: the i in the branch is j. The
  // tuple pattern's i got no binding, so it read the argument i.
  test("Int recursion does not read a name bound inside a struct pattern as the outer name") {
    disallowed("""#
def bad(i: Int, j: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      next = match (j, 0):
        case (i, _): i.sub(1)
      bad(next, j)
    case _:
      i
""")
  }

  // bad(1, 0) calls bad(10, 11), then bad(20, 21), and so on: j = bump(j) is
  // 10 more than i. The second j does not lower, and it kept the first j's
  // value, i.
  test("Int recursion gives a binding that does not lower a fresh symbol") {
    disallowed("""#
def bump(i: Int) -> Int:
  f = x -> x.add(10)
  f(i)

def bad(i: Int, j: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      j = i
      j = bump(j)
      bad(j.sub(1), j)
    case _:
      i
""")
  }

  test("Int recursion allows divide-and-conquer recursion on integer splits") {
    allowed("""#
def split_sum(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 1) matches GT:
      i1 = i.div(2)
      i2 = i.sub(i1)
      split_sum(i1).add(split_sum(i2))
    case _:
      i
""")
  }

  test("nested matches in loop branches contribute pattern and guard path facts") {
    allowed("""#
def via_match(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      match cmp_Int(i, 2):
        case LT if eq_Int(i, 1):
          via_match(0)
        case EQ:
          via_match(1)
        case _:
          via_match(i.sub(1))
    case _:
      i
""")
  }

  test("loop branches inherit negated guarded fallthrough facts for Int recursion") {
    allowed("""#
def countdown(fuel, stack):
  loop (fuel, stack):
    case (_, []): fuel
    case (_, _) if cmp_Int(fuel, 0) matches LT | EQ: fuel
    case (_, [_, *tail]): countdown(fuel.sub(1), tail)
""")
  }

  test("vector-style loop uses negated guarded fallthrough facts for Int recursion") {
    allowed("""#
enum Vector[a: *]:
  Leaf(size: Int, items: List[a])
  Branch(depth: Int, left: Int, right: Int, children: List[Vector[a]])

def foldl_Array[a: *, b: *](arr: List[a], init: b, fn: (b, a) -> b) -> b:
  loop (arr, init):
    case ([], acc): acc
    case ([head, *tail], acc):
      foldl_Array(tail, fn(acc, head), fn)

def push_children_ltr[a: *](_: List[Vector[a]], tail: List[Vector[a]]) -> List[Vector[a]]:
  tail

def traversal_fuel[a: *](_: Vector[a]) -> Int:
  2

def foldl_Vector[a: *, b: *](vec: Vector[a], init: b, fn: (b, a) -> b) -> b:
  def go(fuel, stack, acc):
    loop (fuel, stack):
      case (_, []): acc
      case (_, _) if cmp_Int(fuel, 0) matches LT | EQ: acc
      case (_, [Leaf(_, items), *tail]):
        next_acc = foldl_Array(items, acc, fn)
        go(fuel.sub(1), tail, next_acc)
      case (_, [Branch(_, _, _, children), *tail]):
        next_stack = push_children_ltr(children, tail)
        go(fuel.sub(1), next_stack, acc)
  go(traversal_fuel(vec), [vec], init)
""")
  }

  test("loop uses negated guard fallthrough when total branch pattern is not directly lowerable") {
    allowed("""#
enum Node:
  Leaf
  Branch

enum Frame:
  Frame(stack: List[Node])

def walk(fuel: Int, frame: Frame) -> Int:
  loop (fuel, frame):
    case (_, Frame([])): fuel
    case (_, Frame(_)) if cmp_Int(fuel, 0) matches LT | EQ: fuel
    case (_, Frame([Leaf, *tail])):
      walk(fuel.sub(1), Frame(tail))
    case (_, Frame([Branch, *tail])):
      walk(fuel.sub(1), Frame(tail))
""")
  }

  test("loop uses negated guard fallthrough when prior non-lowerable pattern subsumes current") {
    allowed("""#
def walk(idx: Int, stack: List[Int]) -> Int:
  loop (idx, stack):
    case _ if cmp_Int(idx, 0) matches LT: idx
    case (_, []): idx
    case (_, [s, *_]) if cmp_Int(idx, s) matches LT: idx
    case (_, [s, *tail]) if cmp_Int(s, 0) matches GT:
      walk(idx.sub(s), tail)
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts when current branch renames pattern bindings") {
    allowed("""#
enum Node:
  Branch(size: Int)

def walk(idx: Int, stack: List[Node]) -> Int:
  loop (idx, stack):
    case _ if cmp_Int(idx, 0) matches LT: idx
    case (_, []): idx
    case (_, [Branch(s), *_]) if cmp_Int(idx, s) matches LT: idx
    case (_, [Branch(t), *tail]) if cmp_Int(t, 0) matches GT:
      walk(idx.sub(t), tail)
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts when current branch shadows recur names") {
    allowed("""#
enum Node:
  Branch(size: Int)

def walk(idx: Int, stack: List[Node]) -> Int:
  loop (idx, stack):
    case _ if cmp_Int(idx, 0) matches LT: idx
    case (_, []): idx
    case (i0, [Branch(s), *_]) if cmp_Int(i0, s) matches LT: i0
    case (i0, [Branch(idx), *tail]) if cmp_Int(idx, 0) matches GT:
      walk(i0.sub(idx), tail)
    case _:
      idx
""")
  }

  test("guard-bound names report illegal recursion shadowing before body use") {
    val source = """#
def f(opt: Int, y: Int) -> Int:
  if opt.eq_Int(y):
    opt
  else:
    y
"""

    val (env, lets, stmts) = typedLetsOf(source)
    val fName = Identifier.Name("f")
    val optName = Identifier.Name("opt")
    val yName = Identifier.Name("y")
    val intType = Type.IntType
    val boolType = Type.BoolType
    val fTag =
      lets.collectFirst { case (`fName`, _, expr) => expr.tag } match {
        case Some(tag) => tag
        case None      => fail("expected typed let for f")
      }
    val eqInt = TypedExpr.Global(
      PackageName.PredefName,
      Identifier.Name("eq_Int"),
      Type.Fun(NonEmptyList.of(intType, intType), boolType),
      fTag
    )
    val optLocal = TypedExpr.Local(optName, intType, fTag)
    val yLocal = TypedExpr.Local(yName, intType, fTag)
    val shadowedLocal = TypedExpr.Local(fName, intType, fTag)
    val guardedBody = TypedExpr.Match(
      optLocal,
      NonEmptyList.of(
        TypedExpr.Branch.fromGuardNode(
          Pattern.WildCard,
          Some(
            TypedExpr.MatchGuard(
              yLocal,
              Pattern.Var(fName): Pattern[(PackageName, Identifier.Constructor), Type],
              Some(
                TypedExpr.App(
                  eqInt,
                  NonEmptyList.of(shadowedLocal, yLocal),
                  boolType,
                  fTag
                )
              )
            )(using Region.empty)
          ),
          shadowedLocal
        )(using Region.empty),
        TypedExpr.Branch(Pattern.WildCard, None, TypedExpr.Literal(Lit.fromInt(0), intType, fTag))(using
          Region.empty
        )
      ),
      fTag
    )
    val guardedExpr =
      TypedExpr.AnnotatedLambda(
        NonEmptyList.of((optName, intType), (yName, intType)),
        guardedBody,
        fTag
      )

    val rewrittenLets = lets.map {
      case (`fName`, rec, _) =>
        (fName, rec, guardedExpr)
      case other =>
        other
    }

    // a single package: its types and Predef's are all in env
    TypedExprRecursionCheck.checkLets(
      pack,
      env,
      TypeEnv.empty,
      rewrittenLets,
      TypedExprRecursionCheck.topLevelDefArgs(stmts)
    ) match {
      case Validated.Invalid(errs) =>
        val errList = errs.iterator.toList
        val illegalShadows = errList.collect {
          case err: RecursionCheck.IllegalShadow =>
            err.fnname
        }
        val invalidRecursions = errList.collect {
          case err: RecursionCheck.InvalidRecursion =>
            err.name
        }
        assert(illegalShadows.contains(fName), errList.mkString(", "))
        assert(!invalidRecursions.contains(fName), errList.mkString(", "))
      case Validated.Valid(_) =>
        fail("expected recursion checker to reject the guard-bound shadow")
    }
  }

  test("loop combines renamed subsumed guards with shared loop-variable guards") {
    allowed("""#
enum Node:
  Branch(size: Int)

def walk(idx: Int, stack: List[Node]) -> Int:
  loop (idx, stack):
    case _ if cmp_Int(idx, 0) matches LT: idx
    case (_, []): idx
    case (_, [Branch(s), *_]) if cmp_Int(s, 0) matches LT | EQ: idx
    case (_, [Branch(t), *tail]) if cmp_Int(idx, t) matches EQ | GT:
      walk(idx.sub(t), tail)
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts through union super patterns") {
    allowed("""#
enum Either:
  Left(value: Int)
  Right(value: Int)

def walk(stack: List[Either]) -> Int:
  loop stack:
    case []: 0
    case [((Left(s) | Right(s))), *_] if cmp_Int(s, 0) matches LT:
      0
    case [Right(t), *tail] if cmp_Int(t, 0) matches GT:
      walk(tail)
    case _:
      0
""")
  }

  // A union binds s by its first arm that matches, Pair(s, _), so falling
  // through says idx >= x, and nothing about y.
  test("loop uses the union arm that binds the names for Int recursion proofs") {
    allowed("""#
enum Duo:
  Pair(left: Int, right: Int)

def walk(idx: Int, node: Duo) -> Int:
  loop (idx, node):
    case _ if cmp_Int(idx, 0) matches LT:
      idx
    case (_, (Pair(s, _) | Pair(_, s))) if cmp_Int(idx, s) matches LT:
      idx
    case (_, Pair(x, y)) if cmp_Int(x, 1) matches GT | EQ:
      walk(idx.sub(1), Pair(x, y))
    case _:
      idx
""")
  }

  test("a union's later arms give no subsumed guard fact") {
    // bad(3, Pair(1, 0)) -> bad(3, Pair(1, 0)) -> ...: the first arm always
    // binds s to x, but the guard being false was also read as y >= 1
    disallowed("""#
enum Duo:
  Pair(left: Int, right: Int)

def bad(idx: Int, node: Duo) -> Int:
  loop (idx, node):
    case (_, (Pair(s, _) | Pair(_, s))) if cmp_Int(s, 1) matches LT: idx
    case (_, Pair(x, y)) if cmp_Int(idx, y) matches GT | EQ:
      bad(idx.sub(y), Pair(x, y))
    case _: idx
""")
  }

  test("a union arm that can match but does not align gives no subsumed guard fact") {
    // bad(0, 5) -> bad(0, 5) -> ...: the arm (0, a) binds a to i, but only
    // the arm (a, _) aligned, so the guard being false was read as j >= 1
    disallowed("""#
def bad(j: Int, i: Int) -> Int:
  loop (j, i):
    case (0, a) | (a, _) if cmp_Int(a, 1) matches LT: 0
    case (b, _): bad(mul(b, 0), i)
""")
  }

  test("loop int obligations keep union-fallthrough symbols declared") {
    allowed("""#
enum Either:
  Left(value: Int)
  Right(value: Int)

def walk(idx: Int, node: Either) -> Int:
  loop (idx, node):
    case _ if cmp_Int(idx, 0) matches LT:
      idx
    case (_, (Left(s) | Right(s))) if cmp_Int(idx, s) matches LT:
      idx
    case (_, Right(t)) if cmp_Int(t, 0) matches GT:
      walk(idx.sub(1), Right(t))
    case _:
      idx
""")
  }

  test("loop aligns list prefix wildcard-to-named splice bindings in subsumed branches") {
    allowed("""#
def walk(idx: Int, stack: List[Int]) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match stack:
        case [*_, x] if cmp_Int(idx, x) matches LT:
          idx
        case [*prefix, x] if cmp_Int(x, 0) matches GT:
          walk(idx.sub(x), prefix)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop aligns list prefix named-to-wildcard splice bindings in subsumed branches") {
    allowed("""#
def walk(idx: Int, stack: List[Int]) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match stack:
        case [*prefix, x] if cmp_Int(idx, x) matches LT:
          match prefix:
            case _:
              idx
        case [*_, x] if cmp_Int(x, 0) matches GT:
          walk(idx.sub(x), stack)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop aligns list prefix named-to-named splice bindings in subsumed branches") {
    allowed("""#
def walk(idx: Int, stack: List[Int]) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match stack:
        case [*before, s] if cmp_Int(idx, s) matches LT:
          match before:
            case _:
              idx
        case [*tail, t] if cmp_Int(t, 0) matches GT:
          walk(idx.sub(1), tail)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts for string patterns with wildcard captures") {
    allowed("""#
def walk(idx: Int, txt: String) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match txt:
        case "${_}$.{_}" if cmp_Int(idx, 1) matches GT:
          idx
        case "${prefix}$.{ch}" if cmp_Int(idx, 0) matches GT:
          match ch:
            case _:
              walk(idx.sub(1), prefix)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts for string patterns with named-to-wildcard captures") {
    allowed("""#
def walk(idx: Int, txt: String) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match txt:
        case "${prefix}$.{ch}" if cmp_Int(idx, 1) matches GT:
          match ch:
            case _:
              match prefix:
                case _:
                  idx
        case "${_}$.{_}" if cmp_Int(idx, 0) matches GT:
          walk(idx.sub(1), txt)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts for string patterns with literal prefixes and renamed captures") {
    allowed("""#
def walk(idx: Int, txt: String) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match txt:
        case "ab${left}$.{lc}" if cmp_Int(idx, 1) matches GT:
          match lc:
            case _:
              match left:
                case _:
                  idx
        case "ab${right}$.{rc}" if cmp_Int(idx, 0) matches GT:
          match rc:
            case _:
              walk(idx.sub(1), right)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop tolerates non-lowerable aligned subsumed guards") {
    allowed("""#
def walk(idx: Int, stack: List[Int]) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match stack:
        case [*_, x] if (
          id = y -> y
          id(cmp_Int(idx, x) matches LT)
        ):
          idx
        case [*prefix, x] if cmp_Int(x, 0) matches GT:
          walk(idx.sub(1), prefix)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop aligns subsumed guard facts through whole-pattern alias alternatives") {
    allowed("""#
enum Node:
  Branch(size: Int)

def walk(idx: Int, stack: List[Int], node: Node) -> Int:
  loop (idx, stack, node):
    case _ if cmp_Int(idx, 0) matches LT:
      idx
    case (_, [*whole], Branch(s)) if cmp_Int(idx, s) matches LT:
      _ = whole
      idx
    case (_, [*tail] as alias, Branch(t)) if cmp_Int(t, 0) matches GT:
      _ = alias
      walk(idx.sub(t), tail, Branch(t))
    case _:
      idx
""")
  }

  test("loop ignores subsumed guard facts when required Int binders cannot align") {
    disallowed("""#
def walk(idx: Int, pair: (Int, Int)) -> Int:
  loop idx:
    case _ if cmp_Int(idx, 0) matches GT:
      match pair:
        case (x, y) if cmp_Int(idx, x) matches LT:
          idx
        case (_, y) if cmp_Int(y, 0) matches GT:
          walk(idx.sub(y), pair)
        case _:
          idx
    case _:
      idx
""")
  }

  test("loop does not conflate subsumed guard names bound at different pattern positions") {
    disallowed("""#
enum Node:
  Pair(left: Int, right: Int)

def walk(idx: Int, stack: List[Node]) -> Int:
  loop (idx, stack):
    case _ if cmp_Int(idx, 0) matches LT: idx
    case (_, []): idx
    case (_, [Pair(a, _), *_]) if cmp_Int(idx, a) matches LT: idx
    case (_, [Pair(_, a), *tail]) if cmp_Int(a, 0) matches GT:
      walk(idx.sub(a), tail)
    case _:
      idx
""")
  }

  // A let, pattern or guard may rebind a loop target's name. The target's
  // value is still its value at loop entry, and an earlier guard that reads
  // an outer name is about that outer name.

  test("an Int obligation compares with the target at entry, not a let that rebinds it") {
    // bad(1) -> bad(10) -> bad(19) -> ...: the obligation took the target
    // to be the rebound i, i + 10, so sub(i, 1) looked smaller
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      i = add(i, 10)
      bad(sub(i, 1))
    case _: i
""")
  }

  test("an Int obligation compares with the target at entry, not a pattern that rebinds it") {
    // bad(1) -> bad(10) -> bad(19) -> ...: the nested pattern rebinds i to
    // i + 10
    disallowed("""#
def bad(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      match add(i, 10):
        case i if cmp_Int(i, 0) matches GT: bad(sub(i, 1))
        case _: 0
    case _: i
""")
  }

  test("a rebound target name is not an equal lexicographic Int argument") {
    // bad(1, 1) -> bad(11, 0) -> bad(10, 1) -> bad(20, 0) -> ...: passing the
    // rebound i as the first argument was taken as passing the target
    // unchanged, so the smaller j made the call decrease
    disallowed("""#
def bad(i: Int, j: Int) -> Int:
  loop (i, j):
    case _ if cmp_Int(i, 0) matches GT:
      match cmp_Int(j, 0):
        case GT:
          i = add(i, 10)
          bad(i, sub(j, 1))
        case _: bad(sub(i, 1), 1)
    case _: i
""")
  }

  test("tuple loop aliases that swap the target names bind the entry values") {
    // bad(1, 1) -> bad(0, 6) -> bad(5, 5) -> bad(4, 10) -> bad(9, 9) -> ...:
    // binding j to the first target and then i to the second, read by name,
    // made both names the same fresh value
    disallowed("""#
def bad(i: Int, j: Int) -> Int:
  loop (i, j):
    case (j, i) if cmp_Int(i, 0) matches GT: bad(sub(i, 1), add(j, 5))
    case _: 0
""")
  }

  test("tuple loop aliases that swap the target names still prove decreasing calls") {
    allowed("""#
def count(i: Int, j: Int) -> Int:
  loop (i, j):
    case (j, i) if cmp_Int(j, 0) matches GT: count(sub(j, 1), i)
    case _: 0
""")
  }

  test("a loop pattern that rebinds the target name to the target keeps Int proofs") {
    allowed("""#
def count(i: Int) -> Int:
  loop i:
    case i if cmp_Int(i, 0) matches GT: count(sub(i, 1))
    case _: 0
""")
  }

  test("a structural target name rebound by a loop pattern is not the target") {
    // bad(Zero, 1) -> bad(1, 0) -> bad(0, 2) -> bad(2, 1) -> bad(1, 3) ->
    // bad(0, 5) -> bad(5, 4) -> ...: in the second branch n is the second
    // argument, but was taken as the first, unchanged
    disallowed("""#
enum Nat: Zero, Succ(prev: Nat)

def bad(n: Nat, m: Nat) -> Nat:
  loop (n, m):
    case (Succ(a), m): bad(a, Succ(Succ(m)))
    case (Zero, n):
      match n:
        case Succ(p): bad(n, p)
        case Zero: Zero
""")
  }

  test("a structural target name rebound by a guard pattern is not the target") {
    // bad(Zero, 1) -> bad(1, 0) -> bad(0, 2) -> bad(2, 1) -> ...: the guard
    // binds n to the second argument, which was taken as the first, unchanged
    disallowed("""#
enum Nat: Zero, Succ(prev: Nat)

def bad(n: Nat, m: Nat) -> Nat:
  loop (n, m):
    case (Succ(a), m): bad(a, Succ(Succ(m)))
    case (Zero, Succ(p)) if Succ(Succ(p)) matches Succ(n): bad(n, p)
    case _: Zero
""")
  }

  test("a structural target matched into a pattern that rebinds its name stays smaller") {
    allowed("""#
enum Nat: Zero, Succ(prev: Nat)

def count(n: Nat) -> Int:
  loop n:
    case Zero: 0
    case Succ(_):
      match n:
        case Succ(n): count(n)
        case Zero: 0
""")
  }

  test("subsumed guard facts skip a guard about an outer name the pattern rebinds") {
    // bad(0, 5) -> bad(-1, 5) -> ...: the first guard is about the argument
    // m, but was read as the second pattern's m, i, giving i >= 1
    disallowed("""#
def bad(i: Int, m: Int) -> Int:
  loop i:
    case _:
      mm = m
      match i:
        case _ if cmp_Int(m, 1) matches LT: 0
        case m: bad(sub(i, 1), add(mm, mul(m, 0)))
""")
  }

  test("an earlier guard about a name the pattern rebinds to the same value gives a fact") {
    allowed("""#
def count(m: Int, i: Int) -> Int:
  loop (m, i):
    case (_, 0) if cmp_Int(m, 1) matches LT: 0
    case (m, 0): count(sub(m, 1), 0)
    case _: 0
""")
  }

  test("a guard name bound by a list search gives no subsumed guard fact") {
    // bad(3, [(5, 1), (0, 0)]) -> bad(3, ...) -> ...: x is the first pair's
    // first item, 5, and y the first item of the first pair ending in 0, 0,
    // but the guard being false was read as y >= 1
    disallowed("""#
def bad(idx: Int, xs: List[(Int, Int)]) -> Int:
  loop idx:
    case _:
      match xs:
        case [*_, (x, _), *_] if cmp_Int(x, 1) matches LT: 0
        case [*_, (y, 0), *_] if cmp_Int(idx, y) matches GT | EQ:
          bad(sub(idx, y), xs)
        case _: 0
""")
  }

  test("a nested def drops the facts of the name it shadows") {
    // g(Node(_ -> Node(_ -> Leaf))) -> g(t) -> ...: the inner next returns t,
    // but kept the outer next's fact that it is smaller than t
    disallowed("""#
enum T: Leaf, Node(next: Unit -> T)

def g(t: T) -> Int:
  loop t:
    case Leaf: 0
    case Node(next):
      match next(()):
        case Leaf: 0
        case _:
          def next(u: Unit) -> T:
            match u:
              case (): t
          g(next(()))
""")
  }

  test("a nested def that shadows a parameter before the recur is not the recur target") {
    // `loop th` matches the nested def, so g() is Go(orig) and k is the
    // original th: bad(f) -> bad(f) -> ...
    disallowed("""#
enum S:
  Stop
  Go(k: () -> S)

def bad(th: () -> S) -> Int:
  orig = th
  def th() -> S: Go(orig)
  loop th:
    case g:
      match g():
        case Go(k): bad(k)
        case Stop: 0
""")

    // and as one name of a tuple target
    disallowed("""#
enum S:
  Stop
  Go(k: () -> S)

def bad(n: Int, th: () -> S) -> Int:
  orig = th
  def th() -> S: Go(orig)
  loop (th, n):
    case (g, _):
      match g():
        case Go(k): bad(n.add(1), k)
        case Stop: n
""")

    // a nested def may still shadow a parameter that is not the target
    allowed("""#
enum S:
  Stop
  Go(k: () -> S)

def walk(th: () -> S, alt: () -> S) -> Int:
  base = alt
  def alt() -> S: base()
  loop th:
    case g:
      match g():
        case Go(k): walk(k, alt)
        case Stop: 0
""")
  }

  private def assertRecurNotOnArg(msg: String): Unit =
    assert(msg.contains("recur not on an argument"), msg)

  test("a let's value is outside the let's scope, so it can recur on the name the let shadows") {
    allowed("""#
def f(xs: List[Int]) -> List[Int]:
  xs = recur xs:
    case []: []
    case [_, *t]: f(t)
  xs
""")
  }

  test("a let's name shadows the parameter in the let's body") {
    // f([1]) -> xs is [1, 1] -> f([1]) -> ...: t is the original xs
    disallowedWithMessage("""#
def f(xs: List[Int]) -> List[Int]:
  xs = [1, *xs]
  loop xs:
    case []: []
    case [_, *t]: f(t)
""")(assertRecurNotOnArg)
  }

  test("a binder whose scope has ended does not block a later loop on the parameter") {
    // the nested def's scope ends with the match branch
    allowed("""#
enum S:
  Stop
  Go(k: () -> S)

def f(th: () -> S) -> Int:
  x = match th:
    case _:
      def th() -> S: Stop
      match th():
        case Stop: 0
        case Go(_): 1
  loop th:
    case g:
      match g():
        case Go(k): f(k)
        case Stop: x
""")

    // a let
    allowed("""#
def f(xs: List[Int]) -> Int:
  n = match xs:
    case _:
      xs = [1]
      match xs:
        case []: 0
        case _: 1
  loop xs:
    case []: n
    case [_, *t]: f(t)
""")

    // a match pattern
    allowed("""#
def f(xs: List[Int]) -> Int:
  n = match ([1], 2):
    case (xs, m): match xs:
      case []: m
      case _: 1
  loop xs:
    case []: n
    case [_, *t]: f(t)
""")

    // a match guard pattern
    allowed("""#
def f(xs: List[Int]) -> Int:
  n = match 1:
    case _ if ([1], 2) matches (xs, m): match xs:
      case []: m
      case _: 1
    case _: 0
  loop xs:
    case []: n
    case [_, *t]: f(t)
""")

    // a lambda: `xs <- ...` binds xs in a lambda around the rest of the
    // branch
    allowed("""#
def use_list(x: Int, fn: List[Int] -> Int) -> Int: fn([x])

def f(xs: List[Int]) -> Int:
  n = match xs:
    case _:
      xs <- use_list(1)
      match xs:
        case []: 0
        case _: 1
  loop xs:
    case []: n
    case [_, *t]: f(t)
""")

    // a pattern of an earlier branch of the same match
    allowed("""#
enum S:
  Stop
  Go(k: () -> S)

def f(th: () -> S) -> Int:
  match th():
    case Go(th):
      match th():
        case Stop: 0
        case Go(_): 1
    case Stop:
      loop th:
        case g:
          match g():
            case Go(k): f(k)
            case Stop: 1
""")
  }

  test("a binder whose scope encloses a loop still shadows the parameter") {
    // bad(p): th is () -> Go(p), so k is p and bad(p) -> bad(p) -> ...
    // The nested def's scope ends before the loop, but the let's does not.
    disallowedWithMessage("""#
enum S:
  Stop
  Go(k: () -> S)

def bad(th: () -> S) -> Int:
  orig = th
  th = () -> Go(orig)
  x = match th:
    case _:
      def th() -> S: Stop
      match th():
        case Stop: 0
        case Go(_): 1
  loop th:
    case g:
      match g():
        case Go(k): bad(k)
        case Stop: x
""")(assertRecurNotOnArg)

    // a match pattern
    disallowedWithMessage("""#
enum S:
  Stop
  Go(k: () -> S)

def bad(th: () -> S) -> Int:
  orig = th
  wrapped = () -> Go(orig)
  match wrapped:
    case th:
      loop th:
        case g:
          match g():
            case Go(k): bad(k)
            case Stop: 0
""")(assertRecurNotOnArg)

    // a match guard pattern: bad(() -> Stop) -> bad(orig) -> ...
    disallowedWithMessage("""#
enum S:
  Stop
  Go(k: () -> S)

def bad(th: () -> S) -> Int:
  orig = th
  wrapped = () -> Go(orig)
  match th():
    case Stop if wrapped matches th:
      loop th:
        case g:
          match g():
            case Go(k): bad(k)
            case Stop: 0
    case _: 0
""")(assertRecurNotOnArg)

    // a lambda: `th <- ...` binds th in a lambda around the rest
    disallowedWithMessage("""#
enum S:
  Stop
  Go(k: () -> S)

def apply_to(th: () -> S, fn: (() -> S) -> Int) -> Int: fn(th)

def bad(th: () -> S) -> Int:
  orig = th
  th <- apply_to(() -> Go(orig))
  loop th:
    case g:
      match g():
        case Go(k): bad(k)
        case Stop: 0
""")(assertRecurNotOnArg)
  }

  test("subsumed loop guard facts skip a guard about an outer name the pattern rebinds") {
    // bad(0, 5) -> bad(-1, 5) -> ...: as above, in the loop match itself
    disallowed("""#
def bad(i: Int, m: Int) -> Int:
  loop i:
    case _ if cmp_Int(m, 1) matches LT: 0
    case m: bad(sub(i, 1), add(5, mul(m, 0)))
""")
  }

  test("an Int target passed unchanged before a smaller target need not be non-negative") {
    allowed("""#
def f(n: Int, xs: List[Int]) -> Int:
  loop (n, xs):
    case (_, []): n
    case (_, [_, *t]): f(n, t)
""")
  }

  test("a failed Int obligation shows values that break it") {
    // i > 0 and i - 2 < 0 hold only at i == 1
    disallowedWithMessage("""#
def bad(i: Int) -> Int:
  recur i:
    case _ if cmp_Int(i, 0) matches GT: bad(i.sub(2))
    case _: i
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for bad: (>= "))
      assert(clue(msg).contains("model:\n(define-fun i_"))
      assert(clue(msg).contains(" () Int 1)"))
    }
  }

  test("a failed Int obligation shows values at which the step is no closer to zero") {
    // i + 1 >= 0 is the half that fails first, at i == -2. But up(-2) calls
    // up(-1), which is a step toward zero. What breaks the rule is an i
    // above zero.
    disallowedWithMessage("""#
def up(i: Int) -> Int:
  loop i:
    case 0: 0
    case _: up(i.add(1))
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for up: (< (+ i_0 1) i_0)"))
      assert(clue(msg).contains("model:\n(define-fun i_0 () Int 1)"))
    }
    // the other half, from below: -3 goes to 4
    disallowedWithMessage("""#
def over(i: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, -2) matches LT: over(1.sub(i))
    case _: i
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for over: (< (- 1 i_0) i_0)"))
      assert(clue(msg).contains("model:\n(define-fun i_0 () Int "))
    }
  }

  test("unchanged Int targets with none smaller report the first target's failed obligation") {
    // n is unchanged, so its error is built only when m doesn't decrease
    // either: n >= 0 holds there, and n < n fails at any n > 0
    disallowedWithMessage("""#
def bad(n: Int, m: Int) -> Int:
  loop (n, m):
    case _ if cmp_Int(n, 0) matches GT: bad(n, m)
    case _: 0
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for bad: (< n_"))
      assert(clue(msg).contains("recur target: n"))
      assert(clue(msg).contains("model:\n(define-fun "))
    }
  }

  test("an unchanged Int target on a path that can't be taken is smaller") {
    // every obligation holds where the guards contradict each other, as it
    // did when each one was proved
    allowed("""#
def f(n: Int, m: Int) -> Int:
  loop (n, m):
    case _ if cmp_Int(n, 0) matches GT:
      match cmp_Int(n, 0):
        case LT: f(n, m)
        case _: 0
    case _: 0
""")
  }

  test("Int recursion proves steps that need a case split or a fact relating two variables") {
    // an ite on a Bool argument: n - 2 or n - 1, both >= 0 and < n
    allowed("""#
def f(n: Int, fast: Bool) -> Int:
  loop n:
    case _ if cmp_Int(n, 1) matches GT:
      next = match fast:
        case True: n.sub(2)
        case False: n.sub(1)
      f(next, fast)
    case _: 0
""")
    // n > k, so n - k - 1 >= 0
    allowed("""#
def g(n: Int, k: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, k) matches GT:
      match cmp_Int(k, 0):
        case GT: g(n.sub(k), k)
        case _: 0
    case _: 0
""")
    // the first branch missed: n > 0 or not done, so with done, n > 0
    allowed("""#
def h(n: Int, done: Bool) -> Int:
  loop n:
    case _ if and(cmp_Int(n, 0) matches LT | EQ, done): 0
    case _ if done: h(n.sub(1), done)
    case _: 1
""")
  }

  test("an earlier Int target that changes is not an equal lexicographic step") {
    // bad(0, []) -> bad(-1, [1]) -> bad(-1, []) -> bad(-2, [1]) -> ...: n
    // goes down without a lower bound
    disallowed("""#
def bad(n: Int, xs: List[Int]) -> Int:
  loop (n, xs):
    case (_, []): bad(n.sub(1), [1])
    case (_, [_, *t]): bad(n, t)
""")
    // bad(0, []) -> bad(1, [1]) -> bad(1, []) -> bad(2, [1]) -> ...
    disallowed("""#
def bad(n: Int, xs: List[Int]) -> Int:
  loop (n, xs):
    case (_, []): bad(n.add(1), [1])
    case (_, [_, *t]): bad(n, t)
""")
  }

  test("literal parts of a tuple loop pattern give facts") {
    allowed("""#
def f(i: Int, j: Int) -> Int:
  loop (i, j):
    case (_, _) if cmp_Int(i, 0) matches LT: 0
    case (0, _): j
    case (_, _): f(i.sub(1), j)
""")
  }

  test("an earlier tuple branch's miss reads its part names as the targets") {
    allowed("""#
def f(i: Int, j: Int) -> Int:
  loop (i, j):
    case (a, _) if cmp_Int(a, 0) matches LT: 0
    case (0, _): j
    case (_, _): f(i.sub(1), j)
""")
  }

  test("a literal part of a tuple pattern is a fact about its own item") {
    // bad(0, 1) -> bad(0, 1) -> ...: the literal is about j, not i
    disallowed("""#
def bad(i: Int, j: Int) -> Int:
  loop (i, j):
    case (_, _) if cmp_Int(i, 0) matches LT: 0
    case (_, 0): j
    case (_, _): bad(i.div(2), j)
""")
  }

  test("a tuple pattern can miss even when its Int part matches") {
    // bad(0, [1]) -> bad(0, [1]) -> ...: (0, [1]) misses (0, []) though
    // i is 0
    disallowed("""#
def bad(i: Int, xs: List[Int]) -> Int:
  loop (i, xs):
    case (_, _) if cmp_Int(i, 0) matches LT: 0
    case (0, []): 0
    case (_, _): bad(i.div(2), xs)
""")
  }

  test("names in a tuple pattern part bind the matched tuple's items") {
    allowed("""#
def count(i: Int, j: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      match (j, i):
        case (_, k): count(sub(k, 1), j)
    case _: j
""")
  }

  test("tuple pattern names that swap the matched names bind the outer values") {
    // bad(1, 3) -> bad(2, 6) -> bad(5, 7) -> bad(6, 10) -> ...: in the
    // inner match i is the outer j
    disallowed("""#
def bad(i: Int, j: Int) -> Int:
  loop i:
    case _ if cmp_Int(i, 0) matches GT:
      match (j, i):
        case (i, j): bad(sub(i, 1), add(j, 5))
    case _: 0
""")
  }

  test("earlier branch misses about a name a struct pattern bound give facts") {
    allowed("""#
struct P(a: Int)

def f(n: Int, p: P) -> Int:
  loop n:
    case _ if cmp_Int(n, 10) matches GT:
      P(k) = p
      match k:
        case 0: 0
        case _ if cmp_Int(k, 0) matches LT: 0
        case _ if cmp_Int(k, n) matches LT: f(n.sub(k), p)
        case _: 0
    case _: 0
""")
    // the first pattern rebinds k to the scrutinee k, and the later guard
    // reads the outer k
    allowed("""#
struct P(a: Int)

def f(n: Int, p: P) -> Int:
  loop n:
    case _ if cmp_Int(n, 10) matches GT:
      P(k) = p
      match k:
        case k if cmp_Int(k, 1) matches LT: 0
        case _ if cmp_Int(k, n) matches LT: f(n.sub(k), p)
        case _: 0
    case _: 0
""")
    // the same in the loop match itself
    allowed("""#
struct P(a: Int)

def f(n: Int, p: P) -> Int:
  P(k) = p
  loop n:
    case 0: 0
    case _ if cmp_Int(k, 1) matches LT: 0
    case _ if cmp_Int(n, k) matches LT: n
    case _: f(n.sub(k), p)
""")
  }

  test("a name a struct pattern bound that may not be positive does not decrease") {
    // bad(11, P(-1)) -> bad(12, P(-1)) -> ...
    disallowed("""#
struct P(a: Int)

def bad(n: Int, p: P) -> Int:
  loop n:
    case _ if cmp_Int(n, 10) matches GT:
      P(k) = p
      match k:
        case 0: 0
        case _ if cmp_Int(k, n) matches LT: bad(n.sub(k), p)
        case _: 0
    case _: 0
""")
  }

  test("an earlier miss about an unbound outer name says nothing of a pattern name") {
    // bad(11, P(5), -1) -> bad(12, P(5), -1) -> ...: the first guard is
    // about the k of P(k), and the second pattern's k is q
    disallowed("""#
struct P(a: Int)

def bad(n: Int, p: P, q: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 10) matches GT:
      P(k) = p
      match q:
        case _ if cmp_Int(k, 1) matches LT: 0
        case k if cmp_Int(k, n) matches LT: bad(n.sub(k), p, q)
        case _: 0
    case _: 0
""")
  }

  test("a name an earlier branch binds is not the outer name a later guard reads") {
    // bad(11, P(-1), 5) -> bad(12, P(-1), 5) -> ...: the first pattern's
    // k is q, and the second guard is about the k of P(k)
    disallowed("""#
struct P(a: Int)

def bad(n: Int, p: P, q: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 10) matches GT:
      P(k) = p
      match q:
        case k if cmp_Int(k, 1) matches LT: 0
        case _ if cmp_Int(k, n) matches LT: bad(n.sub(k), p, q)
        case _: 0
    case _: 0
""")
  }

  test("a name an earlier guard pattern binds is not the outer name a later guard reads") {
    // bad(11, P(-1), 5) -> bad(12, P(-1), 5) -> ...: the first guard's k
    // is q, and the second guard is about the k of P(k)
    disallowed("""#
struct P(a: Int)

def bad(n: Int, p: P, q: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 10) matches GT:
      P(k) = p
      match q:
        case _ if q matches k if cmp_Int(k, 1) matches LT: 0
        case _ if cmp_Int(k, n) matches LT: bad(n.sub(k), p, q)
        case _: 0
    case _: 0
""")
  }

  test("recur target must be argument name or tuple of names") {
    disallowed("""#
def invalid_target(x, y):
  recur (x, 1):
    case (_, _): invalid_target(x, y)
""")
  }

  test("a one-name tuple target matches a 1-tuple") {
    // (ys,) binds ys to xs itself, not to a part of it: bad(xs) -> bad(xs)
    disallowed("""#
def bad(xs: List[Int]) -> Int:
  recur (xs,):
    case (ys,): bad(ys).add(1)
""")

    disallowed("""#
def bad(xs: List[Int]) -> Int:
  loop (xs,):
    case (ys,): bad(ys)
""")

    // the parts of the 1-tuple pattern are matched against the target
    allowed("""#
def len(xs: List[Int]) -> Int:
  recur (xs,):
    case ([],): 0
    case ([_, *tl],): len(tl).add(1)
""")

    // and k names the Int target, so the guard bounds it
    allowed("""#
def count(i: Int) -> Int:
  loop (i,):
    case (k,) if cmp_Int(k, 0) matches GT: count(k.sub(1))
    case _: 0
""")
  }

  test("recur target tuple cannot contain duplicates") {
    disallowed("""#
def dup(x, y):
  recur (x, x):
    case (_, _): dup(x, y)
""")
  }

  test("recursive calls in guards follow same legality rules") {
    disallowed("""#
def len(lst):
  recur lst:
    case []: 0
    case [_, *tail] if len(lst) matches 0: 1
    case [_, *_]: 2
""")
  }

  test("loop rejects recursive calls in guards even when decreasing") {
    disallowed("""#
def len(lst):
  loop lst:
    case []: 0
    case [_, *tail] if len(tail) matches 0: 1
    case [_, *_]: 2
""")
  }

  test("loop inside def with wildcard argument patterns remains valid") {
    allowed("""#
enum Thing:
  Thing1
  Thing2(a: Int, t: Thing)

def bar(y, _: String, x):
  loop x:
    case Thing1: y
    case Thing2(i, t): bar(i, "boom", t)

main = bar(1, "", Thing1)
""")
  }

  test("passing recursive function value through reachable continuation is allowed") {
    allowed("""#
enum Cont[a: *]:
  Item(a: a)
  Next(use: (Cont[a] -> a) -> a)

def loop[a](box: Cont[a]) -> a:
  recur box:
    case Item(a): a
    case Next(cont_fn): cont_fn(loop)

main: Int = loop(Item(1))
""")
  }

  test("loop rejects passing recursive function values as non-tail calls") {
    disallowed("""#
enum Cont[a: *]:
  Item(a: a)
  Next(use: (Cont[a] -> a) -> a)

def loop[a](box: Cont[a]) -> a:
  loop box:
    case Item(a): a
    case Next(cont_fn): cont_fn(loop)

main: Int = loop(Item(1))
""")
  }

  test("reachable continuation callbacks are smaller for monomorphic fields") {
    allowed("""#
enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> Int)

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn): cont_fn(cont -> loop(cont))

main = loop(Next(k -> k(Next(k2 -> k2(Item(41)).add(1)))))
""")

    // a curried reachable function still gets the callback rule in every group
    allowed("""#
enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> Int -> Int)

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn): cont_fn(cont -> loop(cont))(0)

main = loop(Item(1))
""")

    // the callback param type does not depend on the caller's choice of r
    allowed("""#
enum Cont:
  Item(a: Int)
  Next(use: forall r. (Cont -> r) -> r)

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn): cont_fn(cont -> loop(cont))

main = loop(Next(k -> k(Item(1))))
""")
  }

  test("callbacks of rank-n reachable functions are not smaller") {
    // the caller picks a := Cb and the field function hands c straight back
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f): f(c, x -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")

    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f): f(c, bad)

main = bad(Cb((a, k) -> k(a)))
""")

    // Church numerals: fold(s, z) applies s to z
    disallowed("""#
struct Nat(fold: forall r. (r -> r, r) -> r)

one = Nat((s, z) -> s(z))

def bad(n: Nat) -> Nat:
  recur n:
    case Nat(fold): fold(x -> bad(x), n)

main = bad(one)
""")

    // instantiating the field through an annotated let does not hide it
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f):
      h: (Cb, Cb -> Int) -> Int = f
      h(c, x -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")

    // nor does wrapping the target in another type
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f):
      h: ((Cb, Int), ((Cb, Int)) -> Int) -> Int = f
      h((c, 0), ((x, _)) -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")

    // or in a type defined later that contains it
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)
struct Wrap(c: Cb)

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f):
      h: (Wrap, Wrap -> Int) -> Int = f
      h(Wrap(c), Wrap(x) -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")
  }

  test("type aliases do not hide the target from the callback rule") {
    // alias on the recur target's type
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)
type CbA = Cb

def bad(c: CbA) -> Int:
  recur c:
    case Cb(f):
      c1: Cb = c
      f(c1, x -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")

    // alias on the argument passed in
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)
type CbA = Cb

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f):
      c1: CbA = c
      f(c1, x -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")

    // alias inside the field of a type that wraps the target
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)
type CbA = Cb
struct Wrap(c: CbA)

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f):
      h: (Wrap, Wrap -> Int) -> Int = f
      h(Wrap(c), Wrap(x) -> bad(x))

main = bad(Cb((a, k) -> k(a)))
""")

    // alias hiding a function type that returns the target
    disallowed("""#
struct Cb(f: forall a. (a, a -> Int) -> Int)
type Th = Unit -> Cb

def bad(c: Cb) -> Int:
  recur c:
    case Cb(f):
      t: Th = _ -> c
      h: (Th, Th -> Int) -> Int = f
      h(t, th -> bad(th(())))

main = bad(Cb((a, k) -> k(a)))
""")
  }

  test("existentially encoded continuations keep the callback rule") {
    // the field function picks b, and is parametric in res
    allowed("""#
enum Box[a: +*]:
  Item(a: a)
  Next(fn: forall res. (forall b. (Box[b], b -> a) -> res) -> res)

def loop[a](box: Box[a]) -> a:
  recur box:
    case Item(a): a
    case Next(cont): cont((bx, fn) -> fn(loop(bx)))

main = loop(Item(1))
""")
  }

  test("a reachable function may not hand a callback back to the caller") {
    // f returns the callback in a Box, and the caller applies it to the
    // target: bad(s) -> h(s) -> bad(s) -> ...
    disallowed("""#
struct Box[a](get: a)

enum S:
  Done
  More(f: forall a. (a -> Int) -> Box[a -> Int])

def bad(s: S) -> Int:
  recur s:
    case Done: 0
    case More(f):
      Box(h) = f(y -> bad(y))
      h(s)

main = bad(More(k -> Box(k)))
""")

    // the same with the def passed by name and a tuple result
    disallowed("""#
enum S:
  Done
  More(f: forall a. (a -> Int) -> (a -> Int, Int))

def bad(s: S) -> Int:
  recur s:
    case Done: 0
    case More(f):
      (h, _) = f(bad)
      h(s)

main = bad(More(k -> (k, 0)))
""")

    // or a partial application whose remaining argument is the target. Type
    // checking eta-expands `h` to `_a -> f(cb)(_a)`, so the arguments already
    // show the target; a Box or tuple result is not eta-expanded
    disallowed("""#
enum S:
  Done
  More(f: forall a. (a -> Int) -> a -> Int)

def bad(s: S) -> Int:
  recur s:
    case Done: 0
    case More(f):
      h = f(y -> bad(y))
      h(s)

main = bad(More(k -> k))
""")

    // Conservative: f is parametric in r, so the Box it returns is one the
    // callback built, and this terminates. But the call's types match the
    // first example's, where f returns the callback itself, so it is
    // rejected too
    disallowed("""#
struct Box[a](get: a)

enum S:
  Done
  More(f: forall r. (S -> r) -> r)

def bad(s: S) -> Int:
  recur s:
    case Done: 0
    case More(f):
      Box(h) = f(y -> Box((z: S) -> match z:
        case Done: bad(y)
        case More(_): 1))
      h(Done)

main = bad(More(k -> k(Done)))
""")
  }

  test("a reachable function's result may hold the target type at output positions") {
    // the Cont in the result is one f built
    allowed("""#
enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> (Int, Cont))

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn):
      (n, _) = cont_fn(cont -> loop(cont))
      n

main = loop(Item(1))
""")

    // a function result that takes only values the target can't be in
    allowed("""#
enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> Int -> Int)

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn):
      h = cont_fn(cont -> loop(cont))
      h(0)

main = loop(Item(1))
""")
  }

  test("types a package can't see are opaque to the callback rule") {
    // Inner is private to its package, so CbDepB and CbDepD can't read it:
    // no target value they could recur on comes out of an Outer
    val outer = """package CbDepA

export Outer()

struct Inner(i: Int)
struct Outer(n: Inner)
"""
    allowedPackages(
      outer,
      """package CbDepB

from CbDepA import Outer

enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> (Outer -> Int, Int))

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn):
      (_, n) = cont_fn(cont -> loop(cont))
      n
"""
    )

    // the same with the target declared in the dependency
    allowedPackages(
      """package CbDepC

export Outer(), Cont()

struct Inner(i: Int)
struct Outer(n: Inner)

enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> (Outer -> Int, Int))
""",
      """package CbDepD

from CbDepC import Outer, Cont, Item, Next

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn):
      (_, n) = cont_fn(cont -> loop(cont))
      n
"""
    )
  }

  test("a type that wraps the target can't reach an input position of the callback rule") {
    // The callback rule treats an opaque type at an input position as
    // harmless. Handing g the target wrapped in O, which g can unwrap,
    // would loop, but O recurs through T's parameter, which g takes as
    // input, so the covariance check on recursive types rejects O.
    val (errs, rendered) = packageErrorsOf(
      NonEmptyList.of(
        """package OpaqueInA

export T(), O, wrap, unwrap

enum T[x]:
  Done
  More(g: x -> (T[x] -> Int) -> Int)

struct O(t: T[O])

def wrap(t: T[O]) -> O: O(t)

def unwrap(o: O) -> T[O]:
  O(t) = o
  t
""",
        """package OpaqueInB

from OpaqueInA import T, Done, More, O, wrap, unwrap

def bad(t: T[O]) -> Int:
  recur t:
    case Done: 0
    case More(g): g(wrap(t))(y -> bad(y))

main = bad(More(o -> k -> k(unwrap(o))))
"""
      )
    )
    assert(
      errs.exists {
        case _: PackageError.KindInferenceError => true
        case _                                  => false
      },
      s"expected the covariance check to reject O, got:\n$rendered"
    )
  }

  test("curried calls check every argument group") {
    disallowed("""#
def konst(a: Int) -> Int -> Int: _ -> a

def bad(n: List[Int]) -> Int:
  recur n:
    case []: 0
    case [_, *_]: konst(bad(n))(0)

main = bad([1])
""")

    disallowed("""#
struct Box(f: Int -> Int -> Int)

def bad(b: Box) -> Int:
  recur b:
    case Box(f): f(bad(b))(0)

main = bad(Box(x -> _ -> x))
""")
  }

  test("reachable callback binders drop facts about shadowed names") {
    // with several targets the callback binder y gets no facts, so it must
    // not inherit `y` from the pattern
    disallowed("""#
def len(xs: List[Int]) -> Int:
  recur xs:
    case []: 0
    case [_, *t]: len(t).add(1)

struct A(f: (List[Int] -> Int) -> Int)

def bad(a: A, b: List[Int]) -> Int:
  recur (a, b):
    case (_, []): 0
    case (A(f), [_, *y]): f(y -> bad(a, y)).add(len(y))

main = bad(A(k -> k([1, 2])), [0])
""")

    // nor may a pattern-lambda binder
    disallowed("""#
def len(xs: List[Int]) -> Int:
  recur xs:
    case []: 0
    case [_, *t]: len(t).add(1)

struct Box(xs: List[Int])
struct A(f: (Box -> Int) -> Int)

def bad(a: A, b: List[Int]) -> Int:
  recur (a, b):
    case (_, []): 0
    case (A(f), [_, *y]): f(Box(y) -> bad(a, y)).add(len(y))

main = bad(A(k -> k(Box([1, 2]))), [0])
""")

    // nor may it inherit SMT facts about the let-bound n. The callback
    // returns Bool, so the callback rule applies here.
    disallowed("""#
struct A(f: (Int -> Bool) -> Int)

def bad(a: A, i: Int) -> Int:
  recur (a, i):
    case (A(f), i):
      if i.cmp_Int(0) matches GT:
        n = i.sub(1)
        f(n -> bad(a, n).eq_Int(0)).add(n)
      else:
        0

main = bad(A(k -> 1 if k(5) else 0), 1)
""")

    // here the callback returns Int, one of the targets, so the rule does not
    // apply and the binder is checked like any other lambda binder
    disallowed("""#
struct A(f: (Int -> Int) -> Int)

def bad(a: A, i: Int) -> Int:
  recur (a, i):
    case (A(f), i):
      if i.cmp_Int(0) matches GT:
        n = i.sub(1)
        f(n -> bad(a, n)).add(n)
      else:
        0

main = bad(A(k -> k(5)), 1)
""")
  }

  test("match-guard pattern names drop facts about shadowed names") {
    // the guard rebinds y to the whole list, so y is no longer smaller
    disallowed("""#
def bad(xs: List[Int]) -> Int:
  recur xs:
    case [_, *y] if (y, xs) matches (_, y): bad(y).add(1)
    case _: 0

main = bad([1])
""")

    disallowed("""#
def bad(xs: List[Int]) -> Int:
  recur xs:
    case [x, *y] if [x, *y] matches y: bad(y).add(1)
    case _: 0

main = bad([1])
""")

    // the recursive call is in the inner guard, where y is also rebound
    disallowed("""#
def bad(xs: List[Int]) -> Int:
  recur xs:
    case [x, *y] if [x, *y] matches y if bad(y) matches 0: 1
    case _: 0

main = bad([1])
""")

    // a guard in a nested, non-recur match
    disallowed("""#
def bad(xs: List[Int]) -> Int:
  recur xs:
    case [x, *y]:
      match x:
        case _ if [x, *y] matches y: bad(y).add(1)
    case _: 0

main = bad([1])
""")

    // with several targets the rebound y must not keep its Smaller fact
    disallowed("""#
def bad(xs: List[Int], n: Int) -> Int:
  recur (xs, n):
    case ([x, *y], _) if ([0, x, *y], n) matches (y, _): bad(y, n).add(1)
    case _: 0

main = bad([1], 0)
""")
  }

  test("match-guard pattern names get facts from the guard scrutinee") {
    allowed("""#
def good(xs: List[Int]) -> Int:
  recur xs:
    case [_, *y] if y matches [_, *z]: good(z).add(1)
    case [_, *y]: good(y)
    case _: 0

main = good([1, 2, 3])
""")
  }

  test("reachable callback binders may not shadow the def") {
    disallowedWithMessage("""#
enum Cont:
  Item(a: Int)
  Next(use: (Cont -> Int) -> Int)

def get(c: Cont) -> Int:
  match c:
    case Item(a): a
    case Next(_): 0

def loop(box: Cont) -> Int:
  recur box:
    case Item(a): a
    case Next(cont_fn): cont_fn(loop -> get(loop))

main = loop(Item(1))
""") { msg =>
      assert(clue(msg).contains("illegal shadowing on: loop"))
    }
  }

  // The programs of issue 2628 share these. A program that tests nothing
  // with > leaves it out, since an unused def is an error.
  private val intGeOp = """#
def operator >=(a, b): cmp_Int(a, b) matches GT | EQ
"""
  private val intOrderOps = intGeOp + """
def operator >(a, b): cmp_Int(a, b) matches GT
"""

  // `source` is rejected because an Int obligation of `fn` is not proved
  private def intObligationFails(fn: String)(source: String): Unit =
    disallowedWithMessage(source) { msg =>
      assert(
        clue(msg).contains(s"cannot prove Int recursion obligation for $fn")
      )
    }

  test("a local def keeps the facts of the place it is written") {
    // step > 0 is tested once, around go
    allowed(intOrderOps + """
def fold_down_by(top: Int, step: Int, init: a, fn: (Int, a) -> a) -> a:
  if step > 0:
    def go(i: Int, acc: a) -> a:
      loop i:
        case _ if i >= step:
          next_i = i.sub(step)
          go(next_i, fn(next_i, acc))
        case _:
          acc

    go(top, init)
  else: init
""")

    // the same fact from the guard of an ordinary match
    allowed(intOrderOps + """
def fold_down_by(top: Int, step: Int, init: a, fn: (Int, a) -> a) -> a:
  match step:
    case _ if step > 0:
      def go(i: Int, acc: a) -> a:
        loop i:
          case _ if i >= step:
            next_i = i.sub(step)
            go(next_i, fn(next_i, acc))
          case _:
            acc

      go(top, init)
    case _: init
""")

    // and from a branch of the enclosing def's own loop
    allowed(intOrderOps + """
def outer(n: Int, step: Int, total: Int) -> Int:
  loop n:
    case _ if step > 0:
      def go(i: Int, acc: Int) -> Int:
        loop i:
          case _ if i >= step:
            go(i.sub(step), acc.add(1))
          case _:
            acc

      if n > 0: outer(n.sub(1), step, go(n, total))
      else: total
    case _:
      total
""")

    // a let is a fact about the name it binds
    allowed(intGeOp + """
def fold_down_by(top: Int, init: a, fn: (Int, a) -> a) -> a:
  step = 3
  def go(i: Int, acc: a) -> a:
    loop i:
      case _ if i >= step:
        next_i = i.sub(step)
        go(next_i, fn(next_i, acc))
      case _:
        acc

  go(top, init)
""")

    // two defs down from the fact
    allowed(intOrderOps + """
def fold_down_by(top: Int, step: Int, scale: Int) -> Int:
  if step > 0:
    def scaled(by: Int) -> Int:
      def go(i: Int, acc: Int) -> Int:
        loop i:
          case _ if i >= step:
            go(i.sub(step), acc.add(by))
          case _:
            acc

      go(top, 0)

    scaled(scale)
  else: 0
""")
  }

  test("a def in a top-level value keeps the facts of the place it is written") {
    allowed(intGeOp + """
main = (
  step = 3
  def go(i: Int, acc: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step), acc.add(1))
      case _:
        acc

  go(10, 0)
)
""")

    // nothing is known about this step
    intObligationFails("go")(intGeOp + """
main = (
  step = [1, 2].foldl_List(0, add)
  def go(i: Int, acc: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step), acc.add(1))
      case _:
        acc

  go(10, 0)
)
""")
  }

  test("facts before the recur match of a def hold in its branches") {
    allowed(intOrderOps + """
def count_down(i: Int, step: Int, acc: Int) -> Int:
  if step > 0:
    loop i:
      case _ if i >= step:
        count_down(i.sub(step), step, acc.add(1))
      case _:
        acc
  else: acc
""")

    // the other branch knows only that the test failed
    intObligationFails("count_down")(intOrderOps + """
def count_down(i: Int, step: Int, acc: Int) -> Int:
  if step > 0: acc
  else:
    loop i:
      case _ if i >= step:
        count_down(i.sub(step), step, acc.add(1))
      case _:
        acc
""")

    // a let before the match binds its name in the branches
    allowed(intGeOp + """
def count_down(i: Int, acc: Int) -> Int:
  step = 2
  loop i:
    case _ if i >= step:
      count_down(i.sub(step), acc.add(1))
    case _:
      acc
""")

    // with several targets, a pattern's alias of a target is still the
    // target's value at the def's entry
    allowed(intOrderOps + """
def walk(i: Int, j: Int, step: Int) -> Int:
  if step > 0:
    loop (i, j):
      case (i1, j1) if j1 >= step: walk(i1, j1.sub(step), step)
      case (i1, _) if i1 >= step: walk(i1.sub(step), i1, step)
      case _: 0
  else: 0
""")
  }

  test("conditional loop branches use enclosing and previous guard facts") {
    allowed(intOrderOps + """
def walk(i: Int, j: Int, step: Int) -> Int:
  if step > 0:
    loop (i, j):
      if j >= step: walk(i, j.sub(step), step)
      if i >= step: walk(i.sub(step), i, step)
      else: 0
  else: 0
""")

    // Only falling through the first guard establishes that i is positive.
    allowed(intGeOp + """
def count(i: Int, acc: Int) -> Int:
  loop i:
    if 0 >= i: acc
    else: count(i.sub(1), acc.add(1))
""")
    intObligationFails("count")(intGeOp + """
def count(i: Int, acc: Int) -> Int:
  loop i:
    if 0 >= i: acc
    else: count(i.add(1), acc.add(1))
""")
  }

  test("a fact where a local def is called is not a fact in its body") {
    // go is in scope in the else branch too, where step may be 0
    disallowedWithMessage(intOrderOps + """
def fold_down_by(top: Int, step: Int, init: a, fn: (Int, a) -> a) -> a:
  def go(i: Int, acc: a) -> a:
    loop i:
      case _ if i >= step:
        next_i = i.sub(step)
        go(next_i, fn(next_i, acc))
      case _:
        acc

  if step > 0: go(top, init)
  else: init
""") { msg =>
      assert(clue(msg).contains("cannot prove Int recursion obligation for go"))
    }
  }

  test("an enclosing fact about a name is not a fact about a name that shadows it") {
    // go's own step parameter
    intObligationFails("go")(intOrderOps + """
def fold_down_by(top: Int, step: Int) -> Int:
  if step > 0:
    def go(i: Int, step: Int) -> Int:
      loop i:
        case _ if i >= step:
          go(i.sub(step), step)
        case _:
          i

    go(top, step)
  else: 0
""")

    // a let after the test
    intObligationFails("go")(intOrderOps + """
def fold_down_by(top: Int, step: Int, other: Int) -> Int:
  if step > 0:
    step = other
    def go(i: Int) -> Int:
      loop i:
        case _ if i >= step:
          go(i.sub(step))
        case _:
          i

    go(top)
  else: 0
""")

    // a pattern after the test
    intObligationFails("go")(intOrderOps + """
def fold_down_by(top: Int, step: Int, other: (Int, Int)) -> Int:
  if step > 0:
    match other:
      case (step, _):
        def go(i: Int) -> Int:
          loop i:
            case _ if i >= step:
              go(i.sub(step))
            case _:
              i

        go(top)
  else: 0
""")

    // a lambda parameter after the test
    intObligationFails("go")(intOrderOps + """
def fold_down_by(top: Int, step: Int) -> Int:
  if step > 0:
    run = step -> (
      def go(i: Int) -> Int:
        loop i:
          case _ if i >= step:
            go(i.sub(step))
          case _:
            i

      go(top)
    )
    run(0)
  else: 0
""")

    // the parameter of a def between the test and go
    intObligationFails("go")(intOrderOps + """
def fold_down_by(top: Int, step: Int) -> Int:
  if step > 0:
    def run(step: Int) -> Int:
      def go(i: Int) -> Int:
        loop i:
          case _ if i >= step:
            go(i.sub(step))
          case _:
            i

      go(top)

    run(0)
  else: 0
""")

    // a match-guard pattern after the test
    intObligationFails("go")(intOrderOps + """
def fold_down_by(top: Int, step: Int, other: (Int, Int)) -> Int:
  if step > 0:
    match top:
      case _ if other matches (step, _):
        def go(i: Int) -> Int:
          loop i:
            case _ if i >= step:
              go(i.sub(step))
            case _:
              i

        go(top)
      case _: 0
  else: 0
""")

    // a let between the test and the def's own recur match
    intObligationFails("count_down")(intOrderOps + """
def count_down(i: Int, step: Int, other: Int) -> Int:
  if step > 0:
    step = other
    loop i:
      case _ if i >= step:
        count_down(i.sub(step), step, other)
      case _:
        i
  else: 0
""")
  }

  test("a name or fact is out of scope after the scope it was bound in") {
    // the let of step ends before go is written
    intObligationFails("go")(intGeOp + """
def fold_down_by(top: Int, step: Int) -> Int:
  bonus = (
    step = 3
    step
  )
  def go(i: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step))
      case _:
        i

  go(top.add(bonus))
""")

    // The last branch knows step is positive. No later branch replaces
    // its state, so only leaving the branch drops the fact.
    intObligationFails("go")(intGeOp + """
def fold_down_by(top: Int, step: Int) -> Int:
  bonus = 0 if 0 >= step else 1
  def go(i: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step))
      case _:
        i

  go(top.add(bonus))
""")

    // the same let in a top-level value
    intObligationFails("go")(intGeOp + """
main = (
  step = [1, 2].foldl_List(0, add)
  bonus = (
    step = 3
    step
  )
  def go(i: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step))
      case _:
        i

  go(bonus)
)
""")
  }

  test("a name bound around a recur match is out of scope after it") {
    // After the match, step is the parameter again, not 1.
    intObligationFails("go")(intGeOp + """
def sum_by(xs: List[Int], step: Int) -> Int:
  total = match 1:
    case step:
      recur xs:
        case []: step
        case [_, *tail]: sum_by(tail, step)

  def go(i: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step))
      case _:
        i

  go(total)
""")

    // a let after the recur match is still a fact for a later local def
    allowed(intGeOp + """
def sum_by(xs: List[Int]) -> Int:
  total = recur xs:
    case []: 0
    case [_, *tail]: sum_by(tail)

  step = 2
  def go(i: Int) -> Int:
    loop i:
      case _ if i >= step:
        go(i.sub(step))
      case _:
        i

  go(total)
""")
  }

  test("def loop remains a legal function name") {
    allowed("""#
def loop(x): x
main = loop(1)
""")
  }

  test("Platform.onJvm only evaluates on JVM") {
    assertEquals(Try(Platform.onJvm(sys.error("boom"))).isFailure, Platform.isJvm)
  }

  // Coverage instrumentation adds stack depth during normalization. Keep
  // this value large enough to stress recursion-check traversal without
  // making coverage CI non-deterministically overflow.
  private val largeListSize = 128

  Platform.onJvm(
    test("Int recursion checks long chains of top-level helpers on a small stack") {
      val size = 256
      val defs = (1 to size).map { i =>
        s"""def step$i(a: Bool) -> Bool: both${i - 1}(a, True)
def both$i(a: Bool, b: Bool) -> Bool: and(step$i(a), b)
def positive$i(n: Int) -> Bool: positive${i - 1}(n)"""
      }.mkString("\n")
      recursionCheckOnSmallStack(s"""#
def both0(a: Bool, b: Bool) -> Bool: and(a, b)
def positive0(n: Int) -> Bool: cmp_Int(n, 0) matches GT
$defs

def count(n: Int, p: Bool) -> Int:
  loop n:
    case _ if both$size(positive$size(n), p): count(n.sub(1), p)
    case _: n
""")
    }
  )

  test("Int recursion keeps an independent bound when helper arguments double in size") {
    val size = 24
    val defs = (1 to size).map { i =>
      s"def check$i(p: Bool) -> Bool: check${i - 1}(and(p, p))"
    }.mkString("\n")
    def source(op: String) = s"""#
def check0(p: Bool) -> Bool: p
$defs

def count(n: Int, flag: Bool) -> Int:
  loop n:
    case _ if $op(cmp_Int(n, 0) matches GT, check$size(flag)): count(n.sub(1), flag)
    case _: n
"""
    allowed(source("and"))
    intObligationFails("count")(source("or"))
  }

  Platform.onJvm(
    test("Int recursion checks a wide match in an inline guard on a small stack") {
      val cases =
        (0 until 512).map(i => s"""    case "s$i": False""").mkString("\n")
      recursionCheckOnSmallStack(s"""#
def count(n: Int, s: String) -> Int:
  keep = match s:
$cases
    case _: False
  loop n:
    case _ if and(cmp_Int(n, 0) matches GT, not(keep)): count(n.sub(1), s)
    case _: n
""")
    }
  )

  Platform.onJvm(
    test("large list literals do not overflow recursion checker stack") {
      val items = List.fill(largeListSize)("\"x\"").mkString(", ")
      recursionCheckOnSmallStack(s"""#
vals: List[String] = [$items]
main = vals
""")
    }
  )

  Platform.onJvm(
    test("a large list literal scrutinee in a recur branch does not overflow the stack") {
      val items = List.fill(largeListSize)("1").mkString(", ")
      recursionCheckOnSmallStack(s"""#
def count(n: Int) -> Int:
  loop n:
    case _ if cmp_Int(n, 0) matches GT:
      match [$items]:
        case []: 0
        case _: count(n.sub(1))
    case _: 0
""")
    }
  )

  Platform.onJvm(
    test("Int recursion shares a large inline predicate argument on a small stack") {
      val items = List.fill(largeListSize)("1").mkString(", ")
      recursionCheckOnSmallStack(s"""#
def count(n: Int, p: List[Int] -> Bool) -> Int:
  loop n:
    case _ if or(cmp_Int(n, 0) matches GT, p([$items])):
      if p([$items]): n
      else: count(n.sub(1), p)
    case _: n
""")
    }
  )

  test("Int recursion distinguishes inline predicates that differ deep inside a list") {
    val items = List.fill(largeListSize)("1").mkString(", ")
    // p can test the last item for equality with 0.
    intObligationFails("bad")(s"""#
def bad(n: Int, p: List[Int] -> Bool) -> Int:
  loop n:
    case _ if and(p([$items, 0]), not(p([$items, 1]))): bad(n.sub(1), p)
    case _: n
""")
  }

  Platform.onJvm(
    test("a long chain of lets before a recur match does not overflow the stack") {
      // the recur match lowers every let on the way to it at once
      val lets =
        (1 to largeListSize).map(i => s"  x$i = x${i - 1}.add(1)").mkString("\n")
      recursionCheckOnSmallStack(s"""#
def count(n: Int, x0: Int) -> Int:
$lets
  loop n:
    case _ if cmp_Int(n, 0) matches GT: count(n.sub(1), x$largeListSize)
    case _: x$largeListSize
""")
    }
  )

  // Runs the recursion check on `source`, which it accepts, in a thread
  // with a small stack.
  private def recursionCheckOnSmallStack(source: String): Unit = {
    // Use the actual input of the recursion checker. Normalization can
    // inline a whole chain of helpers or fold a match away before the test.
    val stmts = TestUtils.statementsOf(source)
    val (fullTypeEnv, program) = Package.inferBodyUnopt(
      pack,
      TestUtils.predefResolvedImport :: Nil,
      Nil,
      stmts
    ) match {
      case Ior.Right(result) => result
      case Ior.Left(errs)    => fail(formatErrors(source, errs))
      case Ior.Both(errs, _) => fail(formatErrors(source, errs))
    }
    val lets = program.lets
    val topLevelDefs = TypedExprRecursionCheck.topLevelDefArgs(stmts)
    var failure: Option[Throwable] = None
    var result: Option[TypedExprRecursionCheck.Res[Unit]] = None

    val thread = new Thread(
      null,
      new Runnable {
        def run(): Unit =
          try {
            result = Some(
              TypedExprRecursionCheck.checkLets(
                pack,
                fullTypeEnv,
                TypeEnv.empty,
                lets,
                topLevelDefs
              )
            )
          } catch {
            case t: Throwable =>
              failure = Some(t)
          }
      },
      "typed-recursion-check-small-stack",
      96L * 1024L
    )

    thread.start()
    thread.join()

    failure match {
      case Some(_: StackOverflowError) =>
        fail("recursion checker overflowed the stack")
      case Some(other) =>
        throw other
      case None =>
        result match {
          case Some(Validated.Valid(_)) => ()
          case Some(Validated.Invalid(errs)) =>
            fail(
              s"expected recursion checker success, got:\n${errs.iterator.mkString("\n")}"
            )
          case None =>
            fail("recursion checker thread did not produce a result")
        }
    }
  }

  // ---- the parametricity rule, local defs and package flows ----

  private val paramTree = """#
enum Tree:
  Leaf
  Branch(children: List[Tree])
"""

  private def paramAllowed(body: String): Unit =
    allowed(paramTree + body)

  private def paramDisallowed(body: String): Unit =
    disallowedWithMessage(paramTree + body) { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }

  test("parametricity: user defined folds and maps hand out parts") {
    // a user's own fold
    paramAllowed("""
def my_fold[a, b](xs: List[a], init: b, fn: (b, a) -> b) -> b:
  def loop(xs, acc):
    loop xs:
      case []: acc
      case [h, *t]: loop(t, fn(acc, h))
  loop(xs, init)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      my_fold(children, 1, (n, c) -> n.add(count(c)))
""")
    // the def itself as the callback, and an imported function
    paramAllowed("""
def depths(t: Tree) -> List[Int]:
  recur t:
    case Leaf: [0]
    case Branch(children):
      children.flat_map_List(depths)
""")
    // a container other than List
    paramAllowed("""
enum Rose:
  Tip
  Node(left: Option[Rose], right: Option[Rose])

def each_opt[a](o: Option[a], cb: a -> Int) -> Int:
  match o:
    case None: 0
    case Some(x): cb(x)

def size(r: Rose) -> Int:
  recur r:
    case Tip: 1
    case Node(left, right):
      each_opt(left, x -> size(x)).add(each_opt(right, x -> size(x)))
""")
    // a part taken out of the element
    paramAllowed("""
enum Obj:
  Null
  Fields(items: List[(String, Obj)])

def count(o: Obj) -> Int:
  recur o:
    case Null: 1
    case Fields(items):
      items.foldl_List(1, (n, item) -> (
        (_, child) = item
        n.add(count(child))
      ))
""")
    // a function handed in at a rank 2 type is parametric too
    paramAllowed("""
def count(t: Tree, each: forall a. (List[a], a -> Int) -> Int) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      each(children, c -> count(c, each))
""")
    // a result of the variable's type
    paramAllowed("""
def first_or[a](xs: List[a], default: a) -> a:
  match xs:
    case []: default
    case [h, *_]: h

def leftmost(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      leftmost(first_or(children, Leaf)).add(1)
""")
    // a smaller value at the bare variable
    paramAllowed("""
def apply[a, b](x: a, fn: a -> b) -> b:
  fn(x)

def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([h, *_]):
      apply(h, c -> depth(c)).add(1)
""")
  }

  test("parametricity: every way the caller can supply the variable is checked") {
    // the caller supplies an `a` to a function f hands it
    paramDisallowed("""
def relay[a](xs: List[a], cb1: a -> Int, cb2: (a -> Int) -> Int) -> Int:
  cb2(cb1)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      relay(children, c -> bad(c), k -> k(t))
""")
    // the caller supplies an `a` to a function f returns
    paramDisallowed("""
def give[a](xs: List[a], cb: a -> Int) -> (a -> Int):
  cb

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      give(children, c -> bad(c))(t)
""")
    // a callback returns an `a`
    paramDisallowed("""
def iter[a](xs: List[a], step: a -> a, use: a -> Int) -> Int:
  match xs:
    case []: 0
    case [h, *_]: use(step(h))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      iter(children, _ -> t, c -> bad(c))
""")
    // a second argument at the bare variable is the target
    paramDisallowed("""
def with_default[a](xs: List[a], d: a, cb: a -> Int) -> Int:
  cb(d)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      with_default(children, t, c -> bad(c))
""")
    // the target itself at the bare variable, also through an alias
    paramDisallowed("""
def apply[a, b](x: a, fn: a -> b) -> b:
  fn(x)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      apply(t, c -> bad(c))
""")
    // a list that is not a part of the target
    paramDisallowed("""
def each[a](xs: List[a], cb: a -> Int) -> Int:
  match xs:
    case []: 0
    case [h, *_]: cb(h)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      each([t], c -> bad(c))
""")
    // the accumulator shares the variable with the elements
    paramDisallowed("""
def fold1[a](xs: List[a], init: a, fn: (a, a) -> a) -> a:
  match xs:
    case []: init
    case [h, *_]: fn(init, h)

def bad(t: Tree) -> Tree:
  recur t:
    case Leaf: Leaf
    case Branch(children):
      fold1(children, t, (acc, _) -> bad(acc))
""")
    // the result rule: one source is the target
    paramDisallowed("""
def first_or[a](xs: List[a], default: a) -> a:
  match xs:
    case []: default
    case [h, *_]: h

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      bad(first_or(children, t))
""")
  }

  test("parametricity: a function that is not parametric in the element gets nothing") {
    paramDisallowed("""
def mono(xs: List[Tree], cb: Tree -> Int) -> Int:
  cb(Branch(xs))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      mono(children, c -> bad(c))
""")
    // the variable is the enclosing def's, so the helper can capture a
    // value of that type
    disallowedWithMessage("""#
enum PTree[a]:
  PLeaf(x: a)
  PBranch(children: List[PTree[a]])

def bad[a](t: PTree[a]) -> Int:
  recur t:
    case PLeaf(_): 0
    case PBranch(children):
      helper = (_: List[PTree[a]], cb: PTree[a] -> Int) -> cb(t)
      helper(children, c -> bad(c))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
    // a polymorphic function used at a monomorphic annotation is still
    // parametric, but a monomorphic one given the same shape is not
    paramDisallowed("""
def each(xs: List[Tree], cb: Tree -> Int) -> Int:
  match xs:
    case []: cb(Leaf)
    case [_, *_]: cb(Branch(xs))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      each(children, c -> bad(c))
""")
  }

  test("parametricity: only content positions of the argument are parts") {
    // a function field: results of a function in the argument are not
    // read as parts
    disallowedWithMessage("""#
struct Gen[a](mk: Int -> a)

enum T:
  L
  N(g: Gen[T])

def use[a](g: Gen[a], cb: a -> Int) -> Int:
  Gen(mk) = g
  cb(mk(0))

def bad(t: T) -> Int:
  recur t:
    case L: 0
    case N(g): use(g, c -> bad(c))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
    // under a type constructor variable the positions are the
    // instantiation's, which could be anything
    disallowedWithMessage("""#
struct Box[a](item: a)

enum Tree:
  Leaf
  Branch(children: List[Tree])

def hk[f: * -> *, a](fa: f[a], to_list: forall x. f[x] -> List[x], cb: a -> Int) -> Int:
  match to_list(fa):
    case []: 0
    case [h, *_]: cb(h)

def unbox[x](b: Box[x]) -> List[x]:
  Box(i) = b
  [i]

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      hk(Box(t), unbox, c -> bad(c))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
    // the variable under an existential in the argument
    disallowedWithMessage("""#
enum Tree:
  Leaf
  Branch(children: List[Tree])

struct Pack[a, b](seed: b, make: b -> a)

def open_pack[a](p: exists b. Pack[a, b], cb: a -> Int) -> Int:
  Pack(seed, make) = p
  cb(make(seed))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      open_pack(Pack(t, x -> x), c -> bad(c))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  test("parametricity: a contravariant wrapper is not a content position") {
    // found by the adversarial hunt: the same shape as a bare
    // `(a -> Int) -> Int` parameter, which is rejected
    disallowedWithMessage("""#
struct Sink[a](f: a -> Int)

enum T:
  L
  N(s: Sink[Sink[T]])

def use[a](s: Sink[Sink[a]], cb: a -> Int) -> Int:
  Sink(ff) = s
  ff(Sink(cb))

def bad(t: T) -> Int:
  recur t:
    case L: 0
    case N(s): use(s, c -> bad(c))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  private def localDisallowed(body: String): Unit =
    disallowedWithMessage(paramTree + body) { msg =>
      assert(
        msg.contains("not lexicographically smaller") ||
          msg.contains("invalid recursion"),
        msg
      )
    }

  test("local defs: a local def keeps the facts it captures") {
    // a local def is a named lambda
    paramAllowed("""
def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(n): depth(first).add(n)
      go(1)
""")
    // it may escape: what it captured does not change
    paramAllowed("""
def thunks(t: Tree) -> List[() -> Int]:
  recur t:
    case Leaf: []
    case Branch([]): []
    case Branch([first, *_]):
      def later(): thunks(first).foldl_List(0, (n, f) -> n.add(f()))
      [later]
""")
    // facts learned inside the local def, about names it captures
    paramAllowed("""
def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(n):
        match children:
          case []: n
          case [first, *_]: depth(first).add(n)
      go(1)
""")
    // a def inside a def inside the recur branch
    paramAllowed("""
def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def outer(n):
        def inner(m): depth(first).add(m)
        inner(n)
      outer(1)
""")
    // the parametricity rule inside a local def
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def total(start): children.foldl_List(start, (n, c) -> n.add(count(c)))
      total(1)
""")
    // an Int target: the local def starts from the branch's facts
    allowed("""#
def sum_to(n: Int) -> Int:
  recur n:
    case _ if cmp_Int(n, 0) matches GT:
      def rest(k): sum_to(n.sub(1)).add(k)
      rest(n)
    case _: 0
""")
  }

  test("local defs: a captured fact is lost when the name is rebound") {
    // the parameter shadows the smaller name
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(first): bad(first)
      go(t)
""")
    // the parameter shadows the target: its parts are not the target's
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def go(t):
        match t:
          case Leaf: 0
          case Branch([]): 0
          case Branch([c, *_]): bad(c)
      go(Branch([t]))
""")
    // a let inside the local def shadows the smaller name
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(n):
        first = t
        bad(first).add(n)
      go(1)
""")
    // a pattern inside the local def shadows it
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(xs):
        match xs:
          case []: 0
          case [first, *_]: bad(first)
      go([t])
""")
    // the target itself is not smaller
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def go(n): bad(t).add(n)
      go(1)
""")
    // a local def written before the recur has no facts
    localDisallowed("""
def bad(t: Tree) -> Int:
  def go(n): bad(t).add(n)
  recur t:
    case Leaf: 0
    case Branch(_): go(1)
""")
    // the enclosing def as a value
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def go(n):
        f = bad
        f(t).add(n)
      go(1)
""")
    // an Int target: the parameter shadows the target's name
    disallowed("""#
def bad(n: Int) -> Int:
  recur n:
    case _ if cmp_Int(n, 0) matches GT:
      def go(n):
        if cmp_Int(n, 0) matches GT: bad(n.sub(1))
        else: 0
      go(n.add(5))
    case _: 0
""")
    // a branch of the local def's own recur shadows the smaller name
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(xs):
        recur xs:
          case []: 0
          case [first, *rest]: bad(first).add(go(rest))
      go([t])
""")
    // and so does its guard
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(xs):
        recur xs:
          case [] if [t] matches [first, *_]: bad(first)
          case _: 0
      go([])
""")
  }

  test("local defs: a parameter every call passes a part is a part") {
    // a work loop over the children
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def go(items, acc):
        loop items:
          case []: acc
          case [h, *rest]: go(rest, acc.add(count(h)))
      go(children, 1)
""")
    // the same with recur, and the recursive call not in tail position
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def go(items):
        recur items:
          case []: 1
          case [h, *rest]: count(h).add(go(rest))
      go(children)
""")
    // a pairwise loop with an early exit, over two targets
    paramAllowed("""
def same(a: Tree, b: Tree) -> Bool:
  recur (a, b):
    case (Leaf, Leaf): True
    case (Branch(xs), Branch(ys)):
      def all_same(l, r):
        loop l:
          case []: r matches []
          case [lh, *lt]:
            match r:
              case []: False
              case [rh, *rt]:
                if same(lh, rh): all_same(lt, rt)
                else: False
      all_same(xs, ys)
    case _: False
""")
    // a helper that is not recursive itself
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch([]): 1
    case Branch([c1, *more]):
      def one(c): count(c).add(1)
      match more:
        case []: one(c1)
        case [c2, *_]: one(c1).add(one(c2))
""")
    // calls from a lambda and from a later local def
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def one(c): count(c).add(1)
      def all(n): children.foldl_List(n, (acc, c) -> acc.add(one(c)))
      all(0)
""")
    // a local def inside a local def, each with its own parameter fact
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def go(items):
        recur items:
          case []: 1
          case [h, *rest]:
            def one(c): count(c).add(1)
            one(h).add(go(rest))
      go(children)
""")
  }

  test("local defs: what fails with the parameter facts is what is reported") {
    val source = paramTree + """
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def go(items):
        recur items:
          case []: 1
          case [h, *rest]:
            if count(h) matches 1: go(rest)
            else: 2
      go(children)
"""
    recursionErrorsOf(source, pack) match {
      case Right(_)   =>
        fail("expected the tail recursive recur to be reported")
      case Left(errs) =>
        val msg = formatErrors(source, errs, pack)
        assert(!msg.contains("not lexicographically smaller"), msg)
        assert(msg.contains("use `loop`"), msg)
    }
  }

  test("local defs: every call must pass a part") {
    // one call from outside passes the target
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(items):
        recur items:
          case []: 1
          case [h, *rest]: bad(h).add(go(rest))
      go(children).add(go([t]))
""")
    // the only call passes something unrelated
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def go(items):
        recur items:
          case []: 1
          case [h, *rest]: bad(h).add(go(rest))
      go([Branch([t])])
""")
    // a call of itself passes the target
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(items, other):
        recur items:
          case []: 1
          case [_, *rest]: bad(other).add(go(rest, t))
      match children:
        case []: 0
        case [c, *_]: go(children, c)
""")
    // a fact that only holds until a later call of itself drops it
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(items, a, b):
        recur items:
          case []: 1
          case [_, *rest]: bad(a).add(go(rest, b, t))
      match children:
        case []: 0
        case [c, *_]: go(children, c, c)
""")
    // the local def is passed as a value
    localDisallowed("""
def apply_to(f: Tree -> Int, x: Tree) -> Int: f(x)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 0
    case Branch([c, *_]):
      def go(x): bad(x)
      go(c).add(apply_to(go, t))
""")
    // the local def is returned
    localDisallowed("""
def bad(t: Tree) -> Tree -> Int:
  recur t:
    case Leaf: _ -> 0
    case Branch([]): _ -> 0
    case Branch([c, *_]):
      def go(x): bad(x)(x)
      _ = go(c)
      go
""")
    // the local def is renamed and then called
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 0
    case Branch([c, *_]):
      def go(x): bad(x)
      other = go
      go(c).add(other(t))
""")
    // a call from a lambda passes the target
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(x): bad(x)
      children.foldl_List(0, (n, c) -> n.add(go(c)).add(go(t)))
""")
    // a call from a later local def passes that def's own parameter
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 0
    case Branch([c, *_]):
      def go(x): bad(x)
      def relay(y): go(y)
      go(c).add(relay(c)).add(relay(t))
""")
    // a curried call passes the target
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 0
    case Branch([c, *_]):
      def go(x): (n: Int) -> bad(x).add(n)
      go(c)(1).add(go(t)(1))
""")
    // an equal argument is not a part
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def go(x): bad(x)
      same = t
      go(same)
""")
  }

  test("package flows: a top-level helper hands its callback parts") {
    // a loop over the list
    paramAllowed("""
def sum_over(items: List[Tree], acc: Int, fn: Tree -> Int) -> Int:
  loop items:
    case []: acc
    case [h, *t]: sum_over(t, acc.add(fn(h)), fn)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, 1, c -> count(c))
""")
    // recur, with the callback applied before the helper calls itself
    paramAllowed("""
def sum_over(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(sum_over(t, fn))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, c -> count(c)).add(1)
""")
    // a helper written with a fold, and the def itself as the callback
    paramAllowed("""
def sum_over(items: List[Tree], fn: Tree -> Int) -> Int:
  items.foldl_List(0, (acc, c) -> acc.add(fn(c)))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, count).add(1)
""")
    // a helper that calls a helper
    paramAllowed("""
def sum_over(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(sum_over(t, fn))

def sum_twice(items: List[Tree], fn: Tree -> Int) -> Int:
  sum_over(items, x -> fn(x).add(fn(x)))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_twice(children, c -> count(c))
""")
    // elements inside tuples, and a callback with two parameters
    allowed("""#
struct Node(fields: List[(String, Node)])

def fold_fields(
  fields: List[(String, Node)],
  init: Int,
  fn: (Int, Node) -> Int
) -> Int:
  loop fields:
    case []: init
    case [(_, v), *t]: fold_fields(t, fn(init, v), fn)

def size(n: Node) -> Int:
  recur n:
    case Node(fields): fold_fields(fields, 1, (acc, c) -> acc.add(size(c)))
""")
    // a helper that applies the callback to the argument itself: the
    // argument must be a strict part
    paramAllowed("""
def on_tree(x: Tree, fn: Tree -> Int) -> Int:
  fn(x).add(1)

def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]): on_tree(c, y -> depth(y))
""")
    // the source is the parameter the parts were read from
    paramAllowed("""
def over(n: Int, other: List[Tree], fn: Tree -> Int) -> Int:
  other.foldl_List(n, (acc, c) -> acc.add(fn(c)))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): over(1, children, c -> count(c))
""")
  }

  test("package flows: the callback must only see parts of the argument") {
    // applied to another parameter
    localDisallowed("""
def sneaky(items: List[Tree], extra: Tree, fn: Tree -> Int) -> Int:
  match items:
    case []: 0
    case _: fn(extra)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): sneaky(children, t, c -> bad(c))
""")
    // applied to a value built around the argument
    localDisallowed("""
def wrap(items: List[Tree], fn: Tree -> Int) -> Int:
  fn(Branch(items))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): wrap(children, c -> bad(c))
""")
    // applied to the argument itself, which is the target
    localDisallowed("""
def on_tree(x: Tree, fn: Tree -> Int) -> Int:
  fn(x).add(1)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_): on_tree(t, y -> bad(y))
""")
    // handed to another function
    localDisallowed("""
def twice(f: Tree -> Int) -> Int:
  f(Branch([])).add(f(Branch([Leaf])))

def leak(items: List[Tree], fn: Tree -> Int) -> Int:
  match items:
    case []: 0
    case _: twice(fn)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): leak(children, c -> bad(c))
""")
    // renamed, then applied to something else
    localDisallowed("""
def rename(items: List[Tree], fn: Tree -> Int) -> Int:
  g = fn
  match items:
    case []: 0
    case [h, *_]: fn(h).add(g(Branch(items)))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): rename(children, c -> bad(c))
""")
    // the argument's name is rebound before the parts are read
    localDisallowed("""
def shadow(items: List[Tree], extra: List[Tree], fn: Tree -> Int) -> Int:
  items = extra
  match items:
    case []: 0
    case [h, *_]: fn(h)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): shadow(children, [t], c -> bad(c))
""")
    // a local def's parameter has the argument's name
    localDisallowed("""
def inner(items: List[Tree], extra: Tree, fn: Tree -> Int) -> Int:
  def go(items: List[Tree]) -> Int:
    match items:
      case []: 0
      case [h, *_]: fn(h)
  go([extra]).add(go(items))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): inner(children, t, c -> bad(c))
""")
    // the helper calls itself on another list
    localDisallowed("""
def walk(
  fuel: List[Tree],
  items: List[Tree],
  other: List[Tree],
  fn: Tree -> Int
) -> Int:
  recur fuel:
    case []: 0
    case [_, *rest]:
      match items:
        case []: 0
        case [h, *_]: fn(h).add(walk(rest, other, items, fn))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): walk(children, children, [t], c -> bad(c))
""")
    // the helper calls itself with the callback in another position
    localDisallowed("""
def swap(
  fuel: List[Tree],
  items: List[Tree],
  f: Tree -> Int,
  g: Tree -> Int
) -> Int:
  recur fuel:
    case []: 0
    case [_, *rest]:
      match items:
        case []: 0
        case [h, *_]: f(h).add(swap(rest, items, g, f))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      swap(children, children, c -> bad(c), _ -> bad(t))
""")
    // the parts came from another parameter
    localDisallowed("""
def over(n: Int, other: List[Tree], items: List[Tree], fn: Tree -> Int) -> Int:
  match items:
    case []: n
    case _: other.foldl_List(n, (acc, c) -> acc.add(fn(c)))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): over(1, [t], children, c -> bad(c))
""")
    // a value smaller only by its constructor is not a part
    localDisallowed("""
enum Nat: Z, S(prev: Nat)

def step(n: Nat, fn: Nat -> Int) -> Int:
  match n:
    case Z: 0
    case S(_): fn(Z)

def bad(n: Nat) -> Int:
  recur n:
    case Z: 0
    case S(Z): 1
    case S(p): step(p, m -> bad(m))
""")
  }

  test("package flows: a later binding of the name replaces the summary") {
    localDisallowed("""
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(each(t, fn))

def each(items: List[Tree], fn: Tree -> Int) -> Int:
  fn(Branch(items))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): each(children, c -> bad(c))
""")
  }

  test("package flows: another package sees only the type") {
    disallowedPackages(
      """package Helper

export Tree(), sum_over

enum Tree:
  Leaf
  Branch(children: List[Tree])

def sum_over(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(sum_over(t, fn))
""",
      """package User

from Helper import Tree, Leaf, Branch, sum_over

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, c -> count(c))
"""
    )
  }

  test("package flows: a local loop of the helper keeps the argument's parts") {
    // the usual accumulating loop
    paramAllowed("""
def sum_over(items: List[Tree], fn: Tree -> Int) -> Int:
  def go(rest, acc):
    loop rest:
      case []: acc
      case [h, *t]: go(t, acc.add(fn(h)))
  go(items, 0)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, c -> count(c)).add(1)
""")
    // a local def that applies the callback to the argument itself
    paramAllowed("""
def on_tree(x: Tree, fn: Tree -> Int) -> Int:
  def go(y): fn(y).add(1)
  go(x)

def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]): on_tree(c, y -> depth(y))
""")
    // which the target is not a strict part of
    localDisallowed("""
def on_tree(x: Tree, fn: Tree -> Int) -> Int:
  def go(y): fn(y).add(1)
  go(x)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_): on_tree(t, y -> bad(y))
""")
    // one call of the local loop is on another list
    localDisallowed("""
def both(items: List[Tree], other: List[Tree], fn: Tree -> Int) -> Int:
  def go(rest, acc):
    loop rest:
      case []: acc
      case [h, *t]: go(t, acc.add(fn(h)))
  go(items, 0).add(go(other, 0))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): both(children, [t], c -> bad(c))
""")
    // the local loop switches to another list when it calls itself
    localDisallowed("""
def trick(items: List[Tree], extra: List[Tree], fn: Tree -> Int) -> Int:
  def go(fuel: List[Tree], cur: List[Tree], acc: Int) -> Int:
    loop fuel:
      case []: acc
      case [_, *rest]:
        match cur:
          case []: acc
          case [h, *_]: go(rest, extra, acc.add(fn(h)))
  go(items, items, 0)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): trick(children, [t], c -> bad(c))
""")
    // the local loop is passed on as a value
    localDisallowed("""
def run(f: List[Tree] -> Int) -> Int: f([Branch([])])

def passed(items: List[Tree], fn: Tree -> Int) -> Int:
  def go(rest: List[Tree]) -> Int:
    match rest:
      case []: 0
      case [h, *_]: fn(h)
  go(items).add(run(go))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): passed(children, c -> bad(c))
""")
  }

  test("callback binders cannot reuse a parameter name") {
    val source = paramTree + """
def call[a, b](part: a, whole: b, fn: (a, b) -> Int) -> Int:
  fn(part, whole)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]): call(c, t, (x, x) -> count(x)).add(1)
"""
    recursionErrorsOf(source, pack) match {
      case Left(errors) =>
        val message = formatErrors(source, errors)
        assert(message.contains("duplicate parameter names: x"), message)
      case Right(_) => fail("expected duplicate parameter error")
    }
  }

  test("union parameter alternatives must bind the same names") {
    val source = "main = (((0, e) | (x, 0)), n) -> n\n"
    recursionErrorsOf(source, pack) match {
      case Left(errors) =>
        val message = formatErrors(source, errors)
        assert(message.contains("not all union elements bind the same names"), message)
      case Right(_) => fail("expected union bind mismatch")
    }
  }

  test("parametricity: an import with the name of the def being checked") {
    // A's for_each is not the def being checked, whatever it is called
    allowedPackages(
      """package A

export for_each

def for_each[a](xs: List[a], fn: a -> Int) -> Int:
  xs.foldl_List(0, (n, x) -> n.add(fn(x)))
""",
      """package B

from A import for_each as each_item

enum Tree:
  Leaf
  Branch(children: List[Tree])

def for_each(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): each_item(children, c -> for_each(c))
"""
    )
  }

  // only lints, and exactly `count` of them
  private def lintsOnly(body: String, count: Int): Unit = {
    val (errors, lints) = recursionDiagnosticsOf(paramTree + body)
    assertEquals(errors, Nil)
    assertEquals(lints.length, count, lints.map(_.lint.toString).mkString("\n"))
  }

  test("lints: a lint does not hide an error after it") {
    // the nested def is linted, and the call after it is checked
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      x = (
        def g(xs: List[Tree]) -> Int:
          recur xs:
            case []: 0
            case [_, *r]: g(r)
        g(children)
      )
      bad(t).add(x)
""")
    // with no error, every lint of the let is reported
    lintsOnly(
      """
def fine(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      x = (
        def g(xs: List[Tree]) -> Int:
          recur xs:
            case []: 0
            case [_, *r]: g(r)
        g(children)
      )
      def h(xs: List[Tree]) -> Int:
        recur xs:
          case []: x
          case [_, *r]: h(r)
      h(children).add(children.foldl_List(0, (n, c) -> n.add(fine(c))))
""",
      2
    )
  }

  test("local defs: facts that are not a fixed point are not kept by a lint") {
    // With the facts of the call in scope, bad(x) passes and the only
    // thing left is that go should be a loop. But go's own call passes
    // the target for x, so the facts do not hold.
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(items, x):
        recur items:
          case []: 0
          case [_, *rest]:
            if bad(x) matches 0: go(rest, t)
            else: 1
      match children:
        case []: 0
        case [c, *_]: go(children, c)
""")
    // the same def with facts that do hold is only linted
    lintsOnly(
      """
def fine(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      def go(items, x):
        recur items:
          case []: 0
          case [_, *rest]:
            if fine(x) matches 0: go(rest, x)
            else: 1
      match children:
        case []: 0
        case [c, *_]: go(children, c)
""",
      1
    )
    // a lint in the scope of a def does not stop the def's facts
    lintsOnly(
      """
def fine(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def go(items, acc):
        loop items:
          case []: acc
          case [h, *rest]: go(rest, acc.add(fine(h)))
      def len(xs: List[Tree], n: Int) -> Int:
        recur xs:
          case []: n
          case [_, *r]: len(r, n.add(1))
      go(children, len(children, 0))
""",
      1
    )
  }

  test("local defs: a run of defs that need facts is checked without doubling") {
    // Each go needs the facts of its calls. Checking the scope of each
    // one twice would check the last one 2^24 times.
    val defs = (1 to 24).map { i =>
      s"""      def go$i(items, acc):
        loop items:
          case []: acc
          case [h, *rest]: go$i(rest, acc.add(count(h)))"""
    }.mkString("\n")
    val calls = (1 to 24).map(i => s"go$i(children, 0)").mkString("[", ", ", "]")
    paramAllowed(s"""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
$defs
      $calls.foldl_List(0, (a, b) -> a.add(b))
""")
  }

  test("local defs: nested bodies that need parameter facts are checked without doubling") {
    val depth = 27
    val defs = (0 until depth).foldRight("") { (i, inner) =>
      val indent = " " * (6 + 4 * i)
      val body =
        if (i == depth - 1) s"${indent}  count(p$i)"
        else
          s"""${indent}  subtotal = (
$inner
${indent}    go${i + 1}(c)
${indent}  )
${indent}  count(p$i).add(subtotal)"""
      s"""${indent}def go$i(p$i):
$body"""
    }
    val program = s"""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
$defs
      go0(c).add(1)
"""
    paramAllowed(program)
    localDisallowed(
      program.replace(s"count(p${depth - 1})", s"count(p${depth - 1}).add(count(t))")
    )
  }

  test("local defs: a parenthesized block retains its parameter facts") {
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]): (
      def go(y): count(y)
      go(c).add(1)
    )
""")
  }

  test("local defs: nested defs and the facts of the def around them") {
    // relay is tried with facts itself, and calls go with a part
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_] as children):
      def go(items: List[Tree], a: Tree) -> Int:
        recur items:
          case []: count(a)
          case [_, *rest]:
            def relay(z: Tree) -> Int: count(z).add(go(rest, c))
            relay(c)
      go(children, c)
""")
    // and here with the target
    localDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_] as children):
      def go(items: List[Tree], a: Tree) -> Int:
        recur items:
          case []: bad(a)
          case [_, *rest]:
            def relay(z: Tree) -> Int: bad(z).add(go(rest, t))
            relay(c)
      go(children, c)
""")
    // A polymorphic local def is not read through while it is checked:
    // its result is not yet known to be one of its arguments. Every other
    // call here is accepted: only `bad(pick(c, []))` in pick's own body
    // is not.
    paramDisallowed("""
def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      def pick[a](x: a, ns: List[Int]) -> a:
        recur ns:
          case []: x
          case [_, *rest]:
            _ = bad(pick(c, []))
            pick(x, rest)
      bad(pick(c, [1]))
""")
    // and once its check is done it is
    paramAllowed("""
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      def pick[a](x: a, ns: List[Int]) -> a:
        loop ns:
          case []: x
          case [_, *rest]: pick(x, rest)
      count(pick(c, [1])).add(1)
""")
  }

  test("parametricity: a value smaller by its constructor as the argument") {
    val chain = """#
enum Chain:
  End
  Mid(items: List[Chain])
  Top(items: List[Chain])

def apply[a, b](x: a, fn: a -> b) -> b:
  fn(x)
"""
    // Mid(items) is smaller than a Top whose items it holds
    allowed(chain + """
def walk(c: Chain) -> Int:
  recur c:
    case End: 0
    case Mid(items): items.foldl_List(0, (n, i) -> n.add(walk(i)))
    case Top(items): apply(Mid(items), m -> walk(m))
""")
    // but not when it holds the target
    disallowedWithMessage(chain + """
def walk(c: Chain) -> Int:
  recur c:
    case End: 0
    case Mid(items): items.foldl_List(0, (n, i) -> n.add(walk(i)))
    case Top(_): apply(Mid([c]), m -> walk(m))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
    // a constructor is a function of a polymorphic type too, and what it
    // returns is not one of its arguments
    paramDisallowed("""
struct Pair[a](left: a, right: a)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      Pair(l, _) = Pair(c, t)
      bad(l).add(1)
""")
  }

  test("package flows: a helper whose local def needs facts keeps its flow") {
    // rest_sum is not accepted as written: the facts of its one call are
    // what make sum_over(r, fn) a call on a part
    paramAllowed("""
def sum_over(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]:
      def rest_sum(r): sum_over(r, fn)
      fn(h).add(rest_sum(t))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, c -> count(c))
""")
  }

  test("package flows: rebinding the helper's name with a let drops its flow") {
    localDisallowed("""
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(each(t, fn))

each = (items: List[Tree], fn: Tree -> Int) -> fn(Branch(items))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): each(children, c -> bad(c))
""")
    // and with a pattern
    localDisallowed("""
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(each(t, fn))

(each, other) = ((items: List[Tree], fn: Tree -> Int) -> fn(Branch(items)), 1)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: other
    case Branch(children): each(children, c -> bad(c))
""")
    // a def of the same name after the use is not the one used
    paramAllowed("""
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(each(t, fn))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): each(children, c -> count(c))

def each(items: List[Tree], fn: Tree -> Int) -> Int:
  fn(Branch(items))

main = (count(Leaf), each([], _ -> 0))
""")
  }

  test("package flows: near misses from the adversarial hunt") {
    // a fact that holds for the first two calls of the local loop
    localDisallowed("""
def g(s: List[Tree], extra: Tree, fn: Tree -> Int) -> Int:
  def go(rest: List[Tree], a: Tree, b: Tree, acc: Int) -> Int:
    loop rest:
      case []: acc
      case [h, *t]: go(t, b, extra, acc.add(fn(a)).add(fn(h)))
  match s:
    case []: 0
    case [h0, *_]: go(s, h0, h0, 0)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): g(children, t, x -> bad(x))
""")
    // the source itself inside a local def, a strict part outside it
    localDisallowed("""
def g(s: Tree, fn: Tree -> Int) -> Int:
  def go(y: Tree, n: Int) -> Int:
    match y:
      case Leaf: n
      case Branch([]): fn(y)
      case Branch([h, *_]): fn(h).add(n)
  match s:
    case Leaf: 0
    case Branch([]): 0
    case Branch([h, *_]): fn(h).add(go(s, 1))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_): g(t, x -> bad(x))
""")
    // a recursive local def that applies the callback to its parameter
    localDisallowed("""
def g(s: Tree, fn: Tree -> Int) -> Int:
  def go(y: Tree) -> Int:
    recur y:
      case Leaf: 0
      case Branch([]): fn(y)
      case Branch([h, *_]): go(h).add(1)
  go(s)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_): g(t, x -> bad(x))
""")
    // the helper's own recur branch rebinds the name of another source
    localDisallowed("""
def g(items: List[Tree], other: List[List[Tree]], fn: Tree -> Int) -> Int:
  recur other:
    case []:
      match items:
        case []: 0
        case [h, *_]: fn(h)
    case [items, *rest]:
      match items:
        case []: g(items, rest, fn)
        case [h, *_]: fn(h).add(g(items, rest, fn))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): g(children, [[t]], x -> bad(x))
""")
    // a guard pattern rebinds the source
    localDisallowed("""
def g(items: List[Tree], other: List[List[Tree]], fn: Tree -> Int) -> Int:
  match other:
    case _ if other matches [items, *_]:
      match items:
        case []: 0
        case [h, *_]: fn(h)
    case _:
      match items:
        case []: 0
        case [h, *_]: fn(h)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): g(children, [[t]], x -> bad(x))
""")
    // a union pattern, one side of which binds the whole value
    disallowedWithMessage("""#
enum Tree:
  Leaf
  Branch(children: List[Tree])

def g(s: List[Tree], fn: List[Tree] -> Int) -> Int:
  match s:
    case [_, *rest] | [*rest]: fn(rest)

def bad(ts: List[Tree]) -> Int:
  recur ts:
    case []: 0
    case [_]: 1
    case [_, *_]: g(ts, x -> bad(x))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
    // the callback escapes in a closure that applies it to anything
    localDisallowed("""
struct K(run: Tree -> Int)

def g(s: Tree, fn: Tree -> Int) -> K:
  match s:
    case Leaf: K(_ -> fn(s))
    case Branch(_): K(y -> fn(y))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      K(run) = g(c, x -> bad(x))
      run(t)
""")
    // the lambda rebinds the part's name to the binder that is not one
    localDisallowed("""
def g(items: List[Tree], fn: (Tree, Tree) -> Int) -> Int:
  match items:
    case []: 0
    case [h, *_]: fn(Branch(items), h)

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      g(children, (a, b) -> (
        match (a, b):
          case (b, _): bad(b)
      ))
""")
  }

  // The tests from here on each fail when one condition of the rules is
  // taken out of the checker: they were written for the conditions no
  // other test failed for.

  test("local defs: a parameter that is sometimes the target is not equal to it") {
    // go's x is the target at one call and a part of it at the other. Were
    // it a name equal to the target, `case Top(_)` would say the target is
    // a Top, and Mid(items), which is the target, would be smaller by its
    // constructor.
    disallowedWithMessage("""#
enum Chain:
  End
  Mid(items: List[Chain])
  Top(items: List[Chain])

def walk(c: Chain) -> Int:
  recur c:
    case End: 0
    case Top(_): 0
    case Mid(items):
      def go(x: Chain) -> Int:
        match x:
          case Top(_): walk(Mid(items))
          case _: 0
      match items:
        case [h, *_]: go(h).add(go(c))
        case []: 0
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  test("local defs: a def whose name is bound again gets no facts") {
    val helpers = """
struct Fn(run: Tree -> Int)

the_fn = Fn(_ -> 0)

def with_fn(use: (Tree -> Int) -> Int) -> Int:
  use(_ -> 0)
"""
    // by a let
    paramDisallowed(helpers + """
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      def go(x: Tree) -> Int: count(x)
      n = go(c)
      go = (y: Tree) -> match y:
        case Leaf: 0
        case Branch(_): 1
      n.add(go(c))
""")
    // by a lambda's parameter
    paramDisallowed(helpers + """
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      def go(x: Tree) -> Int: count(x)
      go(c).add(with_fn(go -> go(c)))
""")
    // by a pattern
    paramDisallowed(helpers + """
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([c, *_]):
      def go(x: Tree) -> Int: count(x)
      n = go(c)
      match the_fn:
        case Fn(go): n.add(go(c))
""")
  }

  test("local defs: a reachable function's callback is smaller only for its own def") {
    // k is a part of run's target, so the binder of its callback is
    // smaller for run. It is nothing of bad's target.
    localDisallowed("""
enum Prog:
  Done
  Ask(k: (Tree -> Int) -> Int, next: Prog)

def bad(t: Tree, p: Prog) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def run(q: Prog) -> Int:
        recur q:
          case Done: 0
          case Ask(k, next): k(c -> bad(c, p)).add(run(next))
      run(p)
""")
    // the same with a pattern for the binder
    localDisallowed("""
enum Prog:
  Done
  Ask(k: (((Tree, Int)) -> Int) -> Int, next: Prog)

def bad(t: Tree, p: Prog) -> Int:
  recur t:
    case Leaf: 0
    case Branch(_):
      def run(q: Prog) -> Int:
        recur q:
          case Done: 0
          case Ask(k, next): k(((c, _)) -> bad(c, p)).add(run(next))
      run(p)
""")
  }

  test("parametricity: the caller must not supply the variable through the result") {
    // the function returned takes an `a` and hands it to the callback
    paramDisallowed("""
def later[a](xs: List[a], cb: a -> Int) -> (a -> Int):
  x -> xs.foldl_List(cb(x), (n, y) -> n.add(cb(y)))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children):
      fn = later(children, c -> bad(c))
      fn(t)
""")
  }

  test("parametricity: a result that is not the variable is not a part") {
    // the list returned holds parts of the target's parts, and is the
    // target itself
    paramDisallowed("""
def same[a](xs: List[a], cb: a -> Int) -> List[a]:
  match xs:
    case []: []
    case [h, *_] if cb(h).eq_Int(0): xs
    case _: xs

def bad(ts: List[Tree]) -> Int:
  recur ts:
    case []: 0
    case [_, *_]: bad(same(ts, _ -> 0))
""")
  }

  test("parametricity: a type constructor variable beside a list of parts") {
    // xs is a list of parts, but the `a` in `f[a]` is the target
    paramDisallowed("""
struct Box[a](item: a)

def unbox[x](b: Box[x]) -> x:
  Box(i) = b
  i

def hk[f: * -> *, a](xs: List[a], fa: f[a], get: forall x. f[x] -> x, cb: a -> Int) -> Int:
  xs.foldl_List(cb(get(fa)), (n, y) -> n.add(cb(y)))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): hk(children, Box(t), unbox, c -> bad(c))
""")
  }

  test("package flows: a callback passed on at another position is not one") {
    // fn is handed on as `other`, which is applied to anything
    paramDisallowed("""
def g(items: List[Tree], fn: Tree -> Int, other: Tree -> Int, extra: Tree) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(other(extra)).add(g(t, other, fn, extra))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): g(children, c -> bad(c), _ -> 0, t)
""")
  }

  test("package flows: a helper that fails its check has no flow") {
    // each's body was not read to the end, so what was recorded of it is
    // not a summary: its caller is rejected as well
    val (errors, _) = recursionDiagnosticsOf(paramTree + """
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *_]: fn(h).add(each(items, fn))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): each(children, c -> count(c))
""")
    assertEquals(errors.length, 2, errors.map(_.toString).mkString("\n"))
  }

  test("package flows: a later let of the same name drops the flow") {
    // The compiler renames all but the last top-level binding of a name,
    // so two lets of one name reach checkLets only from another caller.
    val (fullTypeEnv, lets, stmts) = typedLetsOf(paramTree + """
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  recur items:
    case []: 0
    case [h, *t]: fn(h).add(each(t, fn))

def other(items: List[Tree], fn: Tree -> Int) -> Int:
  loop items:
    case []: fn(Branch([]))
    case [_, *t]: other(t, fn)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): each(children, c -> count(c))

main = (count(Leaf), other([], _ -> 0))
""")
    val topLevelDefs = TypedExprRecursionCheck.topLevelDefArgs(stmts)
    def check(
        ls: List[(Identifier.Bindable, RecursionKind, TypedExpr[Declaration])]
    ) =
      TypedExprRecursionCheck.checkLets(
        pack,
        fullTypeEnv,
        TypeEnv.empty,
        ls,
        topLevelDefs
      )

    assert(check(lets).isValid)
    val each: Identifier.Bindable = Identifier.Name("each")
    val other: Identifier.Bindable = Identifier.Name("other")
    assert(lets.exists(_._1 == other), lets.map(_._1).toString)
    // `other` under the name `each`, before count
    val rebound = lets.map { case (name, rec, expr) =>
      (if (name == other) each else name, rec, expr)
    }
    assert(check(rebound).isInvalid)
  }

  test("package flows: a let before the helper's recur match") {
    // the let's scope ends after the recur match, with the helper's flow
    // frames still to be put back
    paramAllowed("""
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  zero = 0
  recur items:
    case []: zero
    case [h, *t]: fn(h).add(each(t, fn))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): each(children, c -> count(c)).add(1)
""")
  }

  test("package flows: a local def of the helper that takes nothing from the flow") {
    // inc passes as written and loses nothing of the summary, so it is
    // not tried again
    paramAllowed("""
def each(items: List[Tree], fn: Tree -> Int) -> Int:
  def inc(n: Int) -> Int: n.add(1)
  recur items:
    case []: 0
    case [h, *t]: inc(fn(h)).add(each(t, fn))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): each(children, c -> count(c)).add(1)
""")
  }

  test("parametricity: deep result projections are stack safe") {
    import Identifier.Name

    given Region = Region.empty
    val source = Name("source")
    val callback = Name("callback")
    val helper = Name("helper")
    val identity = Name("identity")
    val a = Type.Var.Bound("a")
    val aType = Type.TyVar(a)
    val idType = Type.forAll(List((a, Kind.Type)), Type.Fun(aType, aType))
    val id = TypedExpr.Global(pack, identity, idType, Declaration.Var(identity))
    val sourceTag = Declaration.Var(source)
    val int = Type.IntType
    val callbackType = Type.Fun(int, int)
    val start: TypedExpr[Declaration] = TypedExpr.Local(source, int, sourceTag)
    val argument = (0 until 5000).foldLeft(start) { (inner, _) =>
      TypedExpr.App(id, NonEmptyList.one(inner), int, sourceTag)
    }
    val body = TypedExpr.App(
      TypedExpr.Local(callback, callbackType, Declaration.Var(callback)),
      NonEmptyList.one(argument),
      int,
      sourceTag
    )
    val expr = TypedExpr.AnnotatedLambda(
      NonEmptyList.of((source, int), (callback, callbackType)),
      body,
      sourceTag
    )
    val patterns = NonEmptyList.one(NonEmptyList.of(Pattern.Var(source), Pattern.Var(callback)))
    val result = TypedExprRecursionCheck.checkLets(
      pack,
      TypeEnv.empty,
      TypeEnv.empty,
      List((helper, RecursionKind.NonRecursive, expr)),
      Map(helper -> patterns)
    )
    assert(result.isValid, result)
  }

  test("parametricity: shared content constraints are visited once") {
    val depth = 32
    val structs = (1 to depth)
      .map(i => s"struct W$i[a](left: W${i - 1}[a], right: W${i - 1}[a])")
      .mkString("\n")
    val projections = (depth to 1 by -1)
      .map(i => s"  W$i(w${i - 1}, _) = w$i")
      .mkString("\n")
    allowed(s"""#
struct W0[a](value: a)
$structs

enum Tree:
  Leaf
  Branch(children: W$depth[Tree])

def first[a](w$depth: W$depth[a], fn: a -> Int) -> Int:
$projections
  W0(x) = w0
  fn(x)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): first(children, c -> count(c)).add(1)
""")
  }

  test("parametricity: a parameter known not to hold parts stays so inside another type") {
    // Bad's parameter is decided first, by the call of use_bad, and is not
    // content: its `a` is the result of a function. Wrap's parameter is
    // decided after it and reaches it.
    disallowedWithMessage("""#
struct Bad[a](get: Int -> a)
struct Wrap[a](inner: Bad[a])

enum Tree:
  Leaf
  Node(direct: Bad[Tree], wrapped: Wrap[Tree])

def use_bad[a](b: Bad[a], cb: a -> Int) -> Int:
  Bad(get) = b
  cb(get(0))

def use_wrap[a](w: Wrap[a], cb: a -> Int) -> Int:
  Wrap(Bad(get)) = w
  cb(get(0))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Node(direct, wrapped):
      first = use_bad(direct, _ -> 0)
      first.add(use_wrap(wrapped, c -> bad(c)))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  test("parametricity: a function's argument is not a content position") {
    val cont = """#
enum Cont:
  Stop
  More(k: (Cont -> Int) -> Int)

def run[a](k: (a -> Int) -> Int, cb: a -> Int) -> Int:
  k(cb)
"""
    // k is a part of the target, but the values it hands its callback are
    // ones it builds, not fields of it: nothing here says they are parts
    disallowedWithMessage(cont + """
def bad(c: Cont) -> Int:
  recur c:
    case Stop: 0
    case More(k): run(k, x -> bad(x))
""") { msg =>
      assert(msg.contains("not lexicographically smaller"), msg)
    }
  }

  test("parametricity: a quantified function that returns the variable") {
    // pick's result is an `a` the caller supplies, and not as a part of
    // an argument
    paramDisallowed("""
def run[a](xs: List[a], pick: forall b. (a, b) -> a, cb: a -> Int) -> Int:
  xs.foldl_List(0, (n, x) -> n.add(cb(pick(x, n))))

def bad(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch(children): run(children, (_, _) -> t, c -> bad(c))
""")
  }

  test("parametricity: a phantom parameter holds no value") {
    // Tag[a] has no `a` in it, so it is no way to supply one
    paramAllowed("""
struct Tag[a]

def each_tagged[a](xs: List[a], tag: Tag[a], cb: a -> Int) -> Int:
  Tag = tag
  xs.foldl_List(0, (n, x) -> n.add(cb(x)))

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): each_tagged(children, Tag, c -> count(c)).add(1)
""")
  }
}
