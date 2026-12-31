package dev.bosatsu

import cats.data.{Chain, Ior}
import dev.bosatsu.library.{LibConfig, Libraries, Name, Version}
import dev.bosatsu.matchless.{App, ExprTraversal, MatchlessEdnLaws}
import dev.bosatsu.tool.{MatchlessShowLaws, Output, ShowEdn}
import munit.FunSuite
import scala.collection.immutable.SortedMap
import scala.concurrent.duration.DurationInt

import TestUtils.{predefResolvedImport, testPackage}

class LongListLiteralTest extends FunSuite {
  override val munitTimeout = 2.minutes

  private type ErrorOr[A] = Either[Throwable, A]
  private val module = MemoryMain[ErrorOr]
  private val size = 10000
  private val literals = (0 until size).mkString(", ")
  private val sum = size * (size - 1) / 2

  test("check and evaluate 10,000-entry list literals on a 1 MiB stack") {
    val computed = Vector
      .tabulate(size) {
        case 0                          => "*start"
        case index if index == size / 2 => "*middle"
        case index if index == size - 1 => "*end"
        case index                      => s"offset.add($index)"
      }
      .mkString(", ")
    val source = s"""package BigList
|
|literal = [$literals]
|
|def build(offset: Int, start: List[Int], middle: List[Int], end: List[Int]) -> List[Int]:
|  items = [$computed]
|  items
|
|def recursive(i: Int) -> List[Int]:
|  loop i:
|    case 0: [$literals]
|    case 1: recursive(0)
|    case _: []
|
|def is_range(items: List[Int], first: Int) -> Bool:
|  def step((expected, ordered), item):
|    (expected.add(1), ordered.and(eq_Int(item, expected)))
|  (next, ordered) = items.foldl_List((first, True), step)
|  ordered.and(eq_Int(next, first.add($size)))
|
|plain_ok = is_range(literal, 0)
|local_ok = is_range(build(1, [1], [${size / 2 + 1}], [$size]), 1)
|main = plain_ok.and(local_ok).and(is_range(recursive(1), 0))
|""".stripMargin
    checkOnSmallStack(source)
  }

  test(
    "lower grouped recursion with a 10,000-element list around the self-call"
  ) {
    val source = s"""package BigList
|
|def build(offset: Int)(i: Int) -> List[Int]:
|  recur i:
|    case 0: [offset]
|    case 1: [2, $literals, *build(offset)(0)]
|    case _: []
|
|main = eq_Int(build(1)(1).foldl_List(0, add), ${sum + 3})
|""".stripMargin
    checkOnSmallStack(source)
  }

  test("normalize a captured local function returning a 10,000-element list") {
    val source = s"""package BigList
|
|def build(offset: Int, a: Int, b: Int) -> Int:
|  def items(x: Int, y: Int) -> List[Int]:
|    [$literals, offset.add(x).add(y)]
|  first = [$literals, *items(a, b)]
|  first.foldl_List(0, add).add(items(b, a).foldl_List(0, add))
|
|main = eq_Int(build(1, 2, 3), ${3 * sum + 12})
|""".stripMargin
    checkOnSmallStack(source)
  }

  test(
    "library check replays lints for top-level and function-local long lists"
  ) {
    onSmallStack {
      val name = Name("lists")
      val libs = Libraries(SortedMap(name -> "src"))
      val conf = LibConfig.init(name, "https://example.com", Version(0, 0, 1))
      val source = s"""package BigList
|
|literal = [$literals]
|
|def build(offset: Int) -> List[Int]:
|  [offset, *literal, $literals]
|
|main = build(0)
|""".stripMargin
      val files = List(
        Chain("repo", "bosatsu_libs.json") -> Json.Writer.write(libs).render,
        Chain("repo", "src", "lists_conf.json") -> Json.Writer
          .write(conf)
          .render,
        Chain("repo", "src", "BigList.bosatsu") -> source
      )
      module.runWith(files, Nil, Nil)(
        List("check", "--repo_root", "repo", "--no_cache")
      ) match {
        case Right(Output.Basic(_, _)) => ()
        case Right(other) => fail(s"expected check result, got $other")
        case Left(error)  => throw error
      }
    }
  }

  test(
    "show long lists in typed and Matchless IR, with optional type validation"
  ) {
    onSmallStack {
      val files = List(
        Chain.one(
          "BigList.bosatsu"
        ) -> s"package BigList\n\nmain = [$literals]\n"
      )
      val command = List("tool", "show", "--input", "BigList.bosatsu")
      val modes = List(
        Nil,
        List("--ir", "matchless"),
        List("--validate-typedexpr", "--json")
      )

      modes.foreach { flags =>
        val applications =
          module.runWith(files, Nil, Nil)(command ::: flags) match {
            case Right(
                  Output.ShowOutput(show: Output.ShowValue.Matchless, _)
                ) =>
              // Matchless prints constructor applications as enum forms. Check
              // the rendered trees exactly before counting their applications.
              val rendered = ShowEdn.showDoc(show).render(100)
              MatchlessShowLaws.checkDefinitions(
                show,
                MatchlessEdnLaws.parse(rendered)
              )
              show.packages.iterator
                .flatMap(_.defs)
                .map { case (_, expr) =>
                  ExprTraversal.foldNodes(expr, 0) {
                    case (n, App(_, _)) => n + 1
                    case (n, _)         => n
                  }
                }
                .sum
            case Right(Output.ShowOutput(show: Output.ShowValue.Typed, _)) =>
              raw"\(app\b".r.findAllIn(ShowEdn.showDoc(show).render(100)).size
            case Right(Output.JsonOutput(json, _)) =>
              "\"app\"".r.findAllIn(json.render).size
            case Right(other) =>
              fail(s"expected show result, got $other")
            case Left(error) =>
              throw error
          }
        assertEquals(applications, size, s"flags $flags")
      }
    }
  }

  test("check, show and evaluate 10,000-entry list literals of polytypes") {
    // ip's type has a forall under Inv's invariant type argument, which no
    // meta can hold, so a quick look types each application of
    // NonEmptyList in the literal, and annotates NonEmptyList with its
    // instantiation (see Infer.quickLookPlan). x's type also has a forall
    // at a covariant place, so its list needs an annotation, and each item
    // is checked against the type the annotation skolemizes once.
    def items(item: String): String = List.fill(size)(item).mkString(", ")
    val source = s"""package BigList
|
|type Poly = forall a. a -> a
|struct Inv[a](get: a, put: a -> Int)
|
|(p2: Int -> Poly) = _ -> x -> x
|(ip: Inv[Int -> Poly]) = Inv(p2, _ -> 0)
|(x: (Inv[Int -> Poly], Poly)) = (ip, z -> z)
|
|ips = [${items("ip")}]
|(xs: List[(Inv[Int -> Poly], Poly)]) = [${items("x")}]
|
|def count(n: Int, _: Inv[Int -> Poly]) -> Int: n.add(1)
|def count_x(n: Int, _: (Inv[Int -> Poly], Poly)) -> Int: n.add(1)
|
|ips_ok = eq_Int(ips.foldl_List(0, count), $size)
|main = ips_ok.and(eq_Int(xs.foldl_List(0, count_x), $size))
|""".stripMargin
    checkOnSmallStack(source)

    onSmallStack {
      val files = List(Chain.one("BigList.bosatsu") -> source)
      val command = List("tool", "show", "--input", "BigList.bosatsu")
      List(List("--ir", "matchless"), List("--validate-typedexpr", "--json"))
        .foreach { flags =>
          module.runWith(files, Nil, Nil)(command ::: flags) match {
            case Right(Output.ShowOutput(_, _) | Output.JsonOutput(_, _)) => ()
            case Right(other) => fail(s"expected show result, got $other")
            case Left(error)  => throw error
          }
        }
    }
  }

  test("reject ill-typed 10,000-entry list literals of polytypes quickly") {
    // "s" fails the check of each NonEmptyList application of a literal.
    // Below the first item, or the annotation, each application is checked
    // against the list's type, by checkApplyDom, which makes the guess the
    // quick look would (see Infer.quickLookOrElse). With a quick look at
    // each level, each fell back to the general path, which checked the rest
    // of the list again: at 1,000 items each of these took 10 to 20 seconds.
    def items(item: String): String = List.fill(size)(item).mkString(", ")
    val prelude = """type Poly = forall a. a -> a
struct Inv[a](get: a, put: a -> Int)

(p2: Int -> Poly) = _ -> x -> x
(ip: Inv[Int -> Poly]) = Inv(p2, _ -> 0)
(p: (Int, Int -> Int)) = (1, x -> x)
"""
    List(
      s"main = [${items("ip")}, \"s\"]",
      s"(main: List[Inv[Int -> Poly]]) = [${items("ip")}, \"s\"]",
      s"(main: List[exists a. (a, a -> Int)]) = [${items("p")}, \"s\"]"
    ).foreach { main =>
      onSmallStack {
        val stmts = Parser.unsafeParse(Statement.parser, prelude + main + "\n")
        val errors =
          Package.inferBody(
            testPackage,
            predefResolvedImport :: Nil,
            stmts
          ) match {
            case Ior.Left(errs)    => errs.toList
            case Ior.Both(errs, _) => errs.toList
            case Ior.Right(_)      => Nil
          }
        val typeErrors = errors.collect { case te: PackageError.TypeErrorIn =>
          te
        }
        assert(typeErrors.nonEmpty, main.take(80))
      }
    }
  }

  private def checkOnSmallStack(source: String): Unit =
    onSmallStack {
      val filename = "BigList.bosatsu"
      val files = List(Chain.one(filename) -> source)
      val inputs = List("--input", filename)

      module.runWith(files, Nil, Nil)(
        List("tool", "eval", "--main", "BigList::main") ::: inputs
      ) match {
        case Right(Output.EvaluationResult(value, _, _)) =>
          assertEquals(value.value, Value.True)
        case Right(other) =>
          fail(s"expected evaluation result, got $other")
        case Left(error) =>
          throw error
      }
    }

  private def onSmallStack(run: => Unit): Unit =
    SmallStack.run("long-list-literal")(run)
}
