package dev.bosatsu.matchless

import cats.data.NonEmptyList
import cats.Eval
import dev.bosatsu.IorMethods.*
import dev.bosatsu.EqCompare.given
import dev.bosatsu.{
  CompileOptions,
  Evaluation,
  Identifier,
  Lit,
  LocationMap,
  Package,
  PackageMap,
  PackageName,
  Par,
  Parser,
  Platform,
  Predef,
  StringUtil,
  Value
}
import org.scalacheck.{Gen, Shrink}
import org.scalacheck.Prop.forAll
import org.scalacheck.rng.Seed
import scala.concurrent.duration.DurationInt

/** Exercise the source patterns, including guard lowering and binding order.
  * Keep the reference search independent of both matching implementations.
  */
private[matchless] object SequencePatternLaws {
  type Points = Vector[Int]
  type Bindings = Map[String, Points]

  enum Part derives CanEqual {
    case Fixed(cp: Int)
    case Item(name: String)
    case Span(name: String)

    def binder: Option[String] = this match {
      case Item(n) if n != "_" => Some(n)
      case Span(n) if n != "_" => Some(n)
      case _                   => None
    }
  }
  import Part.*

  type Arm = List[Part]
  final case class Condition(name: String, target: Points, prefix: Boolean) {
    def accepts(env: Bindings): Boolean =
      if (prefix) env(name).startsWith(target) else env(name) == target
  }

  // A union has one body. Also emit separate cases with distinct result tags
  // to observe the selected branch even if its captures would be identical.
  enum Trial derives CanEqual {
    case Plain, AlwaysTrue, Guarded, SeparateCases

    def guarded: Boolean = this == Guarded || this == SeparateCases
  }

  // An empty list of conditions tests rejection of every candidate.
  final case class Example(
      input: Points,
      arms: List[Arm],
      guard: List[Condition]
  ) {
    def candidates: Iterator[(Int, Bindings)] =
      arms.iterator.zipWithIndex.flatMap { case (arm, index) =>
        splits(input, arm, Map.empty).map(index -> _)
      }

    def result(trial: Trial): Option[(Int, List[Points])] =
      candidates
        .find { case (_, env) =>
          !trial.guarded || (guard.nonEmpty && guard.forall(_.accepts(env)))
        }
        .map { case (arm, env) =>
          val branch = if (trial == Trial.SeparateCases) arm else 0
          (branch, arms.head.flatMap(_.binder).map(env))
        }
  }

  // Enumerate every possible width of a span, shortest first. Only a complete
  // match can run the guard. A rejection resumes the innermost search.
  private def splits(
      input: Points,
      parts: Arm,
      env: Bindings
  ): Iterator[Bindings] =
    parts match {
      case Nil => if (input.isEmpty) Iterator.single(env) else Iterator.empty
      case Fixed(c) :: rest =>
        if (input.headOption.contains(c)) splits(input.tail, rest, env)
        else Iterator.empty
      case part :: rest =>
        val widths = part match {
          case Span(_) => (0 to input.size).iterator
          case _ => if (input.nonEmpty) Iterator.single(1) else Iterator.empty
        }
        widths.flatMap { width =>
          val next =
            part.binder.fold(env)(n => env.updated(n, input.take(width)))
          splits(input.drop(width), rest, next)
        }
    }

  private def scalar(cp: Int): String = new String(Character.toChars(cp))
  private def chars(s: String): Points = StringUtil.codePoints(s).toVector

  private val alphabet = chars("abé€👋\u0000")
  private val point =
    Gen.frequency(3 -> Gen.const('a'.toInt), 5 -> Gen.oneOf(alphabet))
  private def points(max: Int): Gen[Points] =
    Gen.choose(0, max).flatMap(Gen.listOfN(_, point)).map(_.toVector)

  private def genPart(i: Int): Gen[Part] = {
    val name = Gen.oneOf("_", s"x$i")
    Gen.frequency(
      4 -> point.map(Fixed(_)),
      2 -> name.map(Item(_)),
      4 -> name.map(Span(_))
    )
  }

  // A single span is total and would make the fallback case unreachable.
  private def valid(arm: Arm): Boolean =
    arm match {
      case List(Span(_)) => false
      case _             =>
        !arm.zip(arm.drop(1)).exists {
          case (Span(_), Span(_)) => true
          case _                  => false
        }
    }

  private def genInput(arm: Arm): Gen[Points] =
    arm.foldLeft(Gen.const(Vector.empty[Int])) { (acc, part) =>
      val next = part match {
        case Fixed(cp) => Gen.const(Vector(cp))
        case Item(_)   => point.map(Vector(_))
        case Span(_)   => points(3)
      }
      for { xs <- acc; ys <- next } yield xs ++ ys
    }

  // Change one literal to form a competing union arm with identical binders.
  private def alternatives(arm: Arm): Gen[List[Arm]] = {
    val i = arm.indexWhere {
      case Fixed(_) => true
      case _        => false
    }
    if (i < 0) Gen.const(List(arm))
    else {
      val other =
        arm.updated(i, if (arm(i) == Fixed('a')) Fixed('b') else Fixed('a'))
      Gen.frequency(
        3 -> Gen.const(List(arm)),
        1 -> Gen.oneOf(List(arm, other), List(other, arm))
      )
    }
  }

  private def genGuard(e: Example): Gen[List[Condition]] = {
    val envs = e.candidates.map(_._2).toList
    val names = e.arms.head.flatMap(_.binder)
    if (envs.isEmpty || names.isEmpty) Gen.const(Nil)
    else
      for {
        env <- Gen.oneOf(envs)
        selected <- Gen.someOf(names)
        prefix <- Gen.oneOf(true, false)
      } yield selected.toList.map { n =>
        val value = env(n)
        val starts = prefix && value.nonEmpty && e.arms.head.contains(Span(n))
        Condition(n, if (starts) value.take(1) else value, starts)
      }
  }

  val examples: Gen[Example] = for {
    length <- Gen.choose(0, 7)
    arm <- Gen
      .sequence[List[Part], Part]((0 until length).map(genPart))
      .retryUntil(valid)
    arms <- alternatives(arm)
    input <- Gen.frequency(3 -> genInput(arm), 1 -> points(8))
    e = Example(input, arms, Nil)
    guard <- genGuard(e)
  } yield e.copy(guard = guard)

  // Force overlapping retries with an observable left and right capture.
  val retries: Gen[Example] = for {
    c <- point
    width <- Gen.choose(1, 3)
    extra <- Gen.choose(1, 4)
    skip <- Gen.choose(1, extra + 1)
    tail <- points(3)
    arm = Span("left") :: List.fill(width)(Fixed(c)) ::: List(Span("right"))
    input = Vector.fill(width + extra)(c) ++ tail
    guard = List(
      Condition("left", Vector.fill(skip)(c), false),
      Condition("right", input.drop(width + skip), false)
    )
  } yield Example(input, List(arm), guard)

  given Shrink[Example] = Shrink.withLazyList { e =>
    // Delete a column from every arm together, retaining legal globs and
    // removing any predicates that referred to the deleted binder.
    val shorter = e.arms.head.indices.iterator.flatMap { i =>
      val arms = e.arms.map(_.patch(i, Nil, 1)).distinct
      val binders = arms.head.flatMap(_.binder)
      Option.when(valid(arms.head))(
        e.copy(
          arms = arms,
          guard = e.guard.filter(g => binders.contains(g.name))
        )
      )
    }
    val fewer =
      if (e.arms.size > 1) e.arms.iterator.map(a => e.copy(arms = List(a)))
      else Iterator.empty
    LazyList.from(
      e.input.indices.iterator.map(i =>
        e.copy(input = e.input.patch(i, Nil, 1))
      ) ++
        fewer ++ shorter ++ e.guard.indices.iterator.map(i =>
          e.copy(guard = e.guard.patch(i, Nil, 1))
        )
    )
  }

  private enum Form derives CanEqual {
    case Text, Chars

    def pattern(parts: Arm): String = this match {
      case Text =>
        parts
          .map {
            case Fixed(cp) => Parser.escape('"', scalar(cp))
            case Item(n)   => "$.{" + n + "}"
            case Span(n)   => "${" + n + "}"
          }
          .mkString("\"", "", "\"")
      case Chars =>
        parts
          .map {
            case Fixed(cp) => Lit.Chr(scalar(cp)).repr
            case Item(n)   => n
            case Span(n)   => "*" + n
          }
          .mkString("[", ", ", "]")
    }

    def literal(xs: Points): String = pattern(xs.toList.map(Fixed(_)))

    def value(xs: Points): Value = this match {
      case Text  => Value.Str(StringUtil.fromCodePoints(xs))
      case Chars => Value.VList(xs.toList.map(cp => Value.Str(scalar(cp))))
    }

    def checks(examples: List[Example]): List[Probe] =
      for {
        (e, i) <- examples.zipWithIndex
        trial <- Trial.values.toList
        if trial != Trial.SeparateCases || e.arms.size > 1
      } yield check(e, i, trial)

    private def check(e: Example, index: Int, trial: Trial): Probe = {
      val (name, tpe) = this match {
        case Text  => (s"text${index}_${trial.ordinal}", "String")
        case Chars => (s"chars${index}_${trial.ordinal}", "List[Char]")
      }
      val arm = e.arms.head
      val bindings = arm
        .flatMap(_.binder)
        .map { n =>
          if (arm.contains(Item(n))) this match {
            case Text  => s"char_to_String($n)"
            case Chars => s"[$n]"
          }
          else n
        }
        .mkString("[", ", ", "]")
      def tuple(xs: List[String]) =
        if (xs.size == 1) xs.head else xs.mkString("(", ", ", ")")
      val guard =
        if (trial == Trial.AlwaysTrue) " if True"
        else if (trial == Trial.Plain) ""
        else if (e.guard.isEmpty) " if False"
        else {
          val names = tuple(e.guard.map(_.name))
          val pats = tuple(e.guard.map { g =>
            if (arm.contains(Item(g.name))) Lit.Chr(scalar(g.target.head)).repr
            else
              pattern(
                g.target.toList
                  .map(Fixed(_)) ++ Option.when(g.prefix)(Span("_"))
              )
          })
          s" if $names matches $pats"
        }

      val pats = e.arms.map(pattern)
      val cases =
        if (trial == Trial.SeparateCases || pats.size == 1) pats
        else List(pats.mkString("(", " | ", ")"))
      val lines = cases.zipWithIndex
        .map { case (pat, branch) =>
          s"    case $pat$guard: Some(($branch, $bindings))"
        }
        .mkString("\n")
      val definition =
        s"""def $name(x: $tpe) -> Option[(Int, List[$tpe])]:
           |  match x:
           |$lines
           |    case _: None
           |""".stripMargin

      // Embed the same normalized oracle result in each representation.
      val (expected, repr) = e.result(trial) match {
        case None                     => (Value.VOption.none, "None")
        case Some((branch, captures)) =>
          val result =
            Value.Tuple(Value.VInt(branch), Value.VList(captures.map(value)))
          val literals = captures.map(literal).mkString("[", ", ", "]")
          (Value.VOption.some(result), s"Some(($branch, $literals))")
      }
      Probe(name, definition, value(e.input), expected, literal(e.input), repr)
    }
  }

  final case class Probe(
      name: String,
      definition: String,
      input: Value,
      expected: Value,
      subject: String,
      result: String
  ) {
    def assertion(arg: String): String = s"$name($arg) matches $result"
  }

  def probes(examples: List[Example]): List[Probe] =
    Form.values.toList.flatMap(_.checks(examples))

  // Return pairs of functions and arguments so code generation cannot
  // specialize a matcher to its known input. The two lists have distinct types.
  def replaySource: String = {
    val strings = Form.Text.checks(replay)
    val lists = Form.Chars.checks(replay)
    def group(xs: List[Probe]): String =
      xs.map(p => s"  (x -> ${p.assertion("x")}, ${p.subject})")
        .mkString("[\n", ",\n", "\n]")
    "package SequenceReplay\nexport (main)\n\n" +
      (strings ::: lists).map(_.definition).mkString("\n") +
      s"\nmain = (${group(strings)}, ${group(lists)})\n"
  }

  private val boundaries: List[Example] = {
    val wave = "👋".codePointAt(0)
    val x = Span("x")
    val y = Span("y")
    val z = Span("z")
    val skip = Span("_")
    val a = Fixed('a')
    val b = Fixed('b')
    def equal(n: String, s: String) = Condition(n, chars(s), false)
    List(
      Example(chars(""), List(Nil), Nil),
      Example(chars(""), List(List(Item("c"), x)), Nil),
      Example(
        chars("👋"),
        List(List(Item("c"), x)),
        List(equal("c", "👋"), equal("x", ""))
      ),
      Example(chars("👋a"), List(List(Item("c"), skip)), Nil),
      // The first character-led run matches, but only the second
      // satisfies the guard. Keep the final literal anchored throughout.
      Example(
        chars("éa👋a-b"),
        List(List(x, Item("c"), a, y, b)),
        List(equal("c", "👋"), equal("y", "-"))
      ),
      // The middle run cannot share its last character with the suffix.
      Example(chars("👋ab"), List(List(x, Item("c"), a, y, a, b)), Nil),
      // Exhaust inner choices before moving the outer character cursor.
      Example(
        chars("éab👋abb"),
        List(List(x, Item("c"), a, y, b, z)),
        List(equal("c", "👋"), equal("y", "b"), equal("z", ""))
      ),
      Example(chars("aabb"), List(List(skip, a, skip, b, skip)), Nil),
      Example(chars("👋"), List(List(Item("c"))), List(equal("c", "👋"))),
      Example(
        chars("a"),
        List(List(x, a, y)),
        List(equal("x", ""), equal("y", ""))
      ),
      Example(
        chars("👋👋👋"),
        List(List(x, Fixed(wave), Fixed(wave), y)),
        List(equal("y", ""))
      ),
      Example(chars("aaa"), List(List(x, a, a, y)), List(equal("x", "aa"))),
      Example(chars("aaa"), List(List(skip, a, a, y)), List(equal("y", ""))),
      Example(chars("aaa"), List(List(x, a, a, skip)), List(equal("x", "a"))),
      Example(
        chars("é👋"),
        List(List(skip, Item("c"), skip)),
        List(equal("c", "👋"))
      ),
      Example(chars("👋a"), List(List(Item("_"), x)), List(equal("x", "a"))),
      Example(
        chars("éb\u0000👋a€"),
        List(List(x, Fixed(0), Item("c"), y)),
        List(Condition("y", chars("a"), true))
      ),
      Example(
        chars("ababa"),
        List(List(x, a, y, a, z)),
        List(equal("x", "ab"), equal("y", "b"))
      ),
      Example(
        chars("baab"),
        List(List(x, a, y), List(x, b, y)),
        List(equal("x", ""))
      ),
      Example(
        chars("baab"),
        List(List(x, a, y), List(x, b, y)),
        List(Condition("y", chars("a"), true))
      ),
      Example(
        chars("p👋a\u0000b"),
        List(List(Fixed('p'), skip, a, skip, b)),
        Nil
      ),
      Example(
        chars("p👋a\u0000a"),
        List(List(Fixed('p'), skip, a, skip, b)),
        Nil
      )
    )
  }

  // Run exactly these cases on all three backends.
  val replay: List[Example] =
    boundaries ++ Gen
      .listOfN(10, examples)
      .pureApply(Gen.Parameters.default, Seed(2737L)) ++
      Gen.listOfN(3, retries).pureApply(Gen.Parameters.default, Seed(2738L))
}

class SequencePatternLawsTest extends munit.ScalaCheckSuite {
  import SequencePatternLaws.*
  import SequencePatternLaws.given

  override val munitTimeout = 2.minutes

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 60 else 10
    )

  // The generated functions are closed except for Predef. Share its real
  // implementations across trials instead of lowering it for every example.
  private lazy val predef = Evaluation(
    PackageMap.empty + PackageMap.predefCompiled,
    Predef.jvmExternals
  )

  private def resolve(
      pack: PackageName,
      id: Identifier
  ): Eval[Value] =
    id match {
      case n: Identifier.Bindable if pack == PackageName.PredefName =>
        Predef.jvmExternals.toMap.get((pack, n)) match {
          case Some(ext) =>
            val tpe = PackageMap.predefCompiled.types.getValue(pack, n).get
            Eval.later(ext.call(tpe))
          case None => predef.evaluateName(pack, n).get._1
        }
      case _ => fail(s"unexpected global $pack.$id")
    }

  // Every example given together is one compile.
  private def verify(examples: List[Example]): Unit = Par.noParallelism {
    val checks = probes(examples)
    val names = checks.map(_.name).mkString(", ")
    val source = "package SequenceProbe\nexport (" + names + ")\n\n" + checks
      .map(_.definition)
      .mkString("\n")
    val pack = Parser.unsafeParse(Package.parser, source)
    List(CompileOptions.Default, CompileOptions.NoOptimize).foreach { options =>
      val pm = PackageMap
        .typeCheckParsed(
          NonEmptyList.one((("sequence", LocationMap(source)), pack)),
          Nil,
          "<predef>",
          options
        )
        .strictToValidated
        .fold(
          errs => fail(source + "\n" + errs.toList.mkString("\n")),
          identity
        )
      val byName = pm
        .toMap(pack.name)
        .lets
        .map { case (name, rec, te) =>
          val expr =
            if (options.optimize)
              Lowering.fromLet((), name, rec, te)(pm.getDataRepr)
            else Lowering.fromLetRaw((), name, rec, te)(pm.getDataRepr)
          name -> expr
        }
        .toMap
      val exprs = checks.map(c => byName(Identifier.Name(c.name)))
      val functions = ToValue.traverse(exprs)((_, p, n) => resolve(p, n))
      checks.zip(functions).foreach { case (check, f) =>
        val fn = f.value.asFn
        assertEquals(
          fn(NonEmptyList.one(check.input)),
          check.expected,
          s"$options\n${check.definition}${check.assertion(check.subject)}"
        )
      }
    }
  }

  test(
    "raw and optimized matches preserve Unicode boundaries, branch priority and seeded replay"
  ) {
    verify(replay)
  }

  test(
    "character-led runs preserve both captures when literal search cannot apply"
  ) {
    import Part.*
    val arm = List(
      Span("_"),
      Item("first"),
      Fixed('a'),
      Span("_"),
      Item("last"),
      Fixed('b')
    )
    val subject = StringUtil.codePoints("x👋a--éb").toVector
    verify(List(Example(subject, List(arm), Nil)))
  }

  property(
    "String and List[Char] agree with exhaustive splits with no guard, True and a generated guard"
  ) {
    forAll(examples)(e => verify(List(e)))
  }

  property(
    "rejected delimiters retry from the next code point, including overlaps"
  ) {
    forAll(retries)(e => verify(List(e)))
  }
}
