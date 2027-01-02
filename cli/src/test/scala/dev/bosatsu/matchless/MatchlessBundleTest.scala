package dev.bosatsu.matchless

import _root_.bosatsu.{TypedAst => proto}
import cats.Eval
import cats.data.{Chain, NonEmptyList}
import dev.bosatsu.{
  CompileOptions, EdnInterop, EntryPoints, Externals, FfiCall, Identifier, Json, LocationMap,
  MemoryMain, Package, PackageMap, PackageName, Par, Parser, Predef,
  Test, Value
}
import dev.bosatsu.codegen.MatchlessTranspiler
import dev.bosatsu.edn.Edn
import dev.bosatsu.edn.Edn.*
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.library.{
  DecodedLibrary, DecodedLibraryWithDeps, LibraryIdentity, Name, Version,
  libraryIdentityOrdering
}
import dev.bosatsu.tool.BundleFile.FileType
import dev.bosatsu.tool.{CliException, ExitCode, Output, ShowEdn}
import scala.collection.immutable.SortedMap

class MatchlessBundleTest extends munit.FunSuite {
  import MatchlessEdnLaws.{exact, parse, read}

  private type Result[A] = Either[Throwable, A]
  private val main = MemoryMain[Result]
  private val demo =
    """package Demo
      |
      |export answer, unused, seed
      |
      |external seed: Int
      |external def bump(x: Int) -> Int
      |external def unused(x: String) -> String
      |
      |answer = bump(seed)
      |check = Assertion(True, "example")
      |last = 42
      |""".stripMargin

  private def command(source: String, cmd: String, options: String*) =
    main.runWith(List(Chain("Demo.bosatsu") -> source), Nil, Nil)(
      List("tool", cmd, "--input", "Demo.bosatsu") ::: options.toList
    )

  private def checked(source: String): List[Package.Compiled] =
    command(source, "check").fold(throw _, identity) match {
      case Output.CompileOut(packages, _, _) => packages
      case _ => fail("expected compiled packages")
    }

  private def emit(source: String, options: String*) =
    command(source, "transpile", (List("matchless", "-o", "app.edn") ++ options)*)
      .fold(throw _, identity) match {
      case Output.TranspileOut(List((path, doc))) =>
        assertEquals(path, Chain("app.edn"))
        doc
      case _ => fail("expected one file")
    }

  test("file bundles reuse show EDN and JSON, link only live externals and run named mains") {
    val options = List("--main", "Demo::answer", "--main", "Demo", "--main", "Demo::last")
    val doc = emit(demo, options*)
    val text = doc.render(100)
    val data = parse(text)
    List(18, 80, 160).foreach { width =>
      val rendered = doc.render(width)
      EdnInterop.checkOneForm(rendered)
      exact(parse(rendered), data)
    }
    assertEquals(emit(demo, options*).render(100), text)
    val json = Json.parserFile.parseAll(emit(demo, ("--json" :: options)*).render(80))
      .fold(err => fail(err.toString), identity)
    exact(read(ShowEdn.jsonToEdn(json)), data)

    val pn = PackageName.parts("Demo")
    val host = Externals.empty
      .add(pn, Identifier.Name("seed"), FfiCall.Const(Value.VInt(40)))
      .add(pn, Identifier.Name("bump"), FfiCall.Fn1(Value.VInt.increment))
    val app = BundleReader.link[Unit](data, host)
    assertEquals(app.mains.map(_._1.name.asString), List("answer", "last"))
    assertEquals(app.mains.map(m => Value.VInt.unapply(m._2.value).get.intValue), List(41, 42))
    assertEquals(app.tests(pn).value, Test.Assertion(true, "example"))
    assert(text.contains(":externals [[seed 0] [bump 1]]"), text)

    val shown = command(demo, "show", "--ir", "matchless").fold(throw _, identity) match {
      case Output.ShowOutput(report, _) => ShowEdn.showDoc(report).render(100)
      case _ => fail("expected show")
    }
    assert(shown.contains("[unused 1]"), shown)
    app.checkToolShow(parse(shown))
  }

  test("EDN and JSON readers can look up locals by the emitted symbol alone") {
    val source =
      """package Demo
        |export foo, bar, capture
        |def foo(x: Int) -> (Int, Int): (`x`, x)
        |def bar(`y`: Int) -> (Int, Int): (y, `y`)
        |def capture(`two words`: Int) -> (Int -> Int):
        |  two_words -> sub(`two words`, two_words)
        |""".stripMargin
    val options = List("foo", "bar", "capture").flatMap(n => List("--main", s"Demo::$n"))
    val edn = parse(emit(source, options*).render(100))
    val json = Json.parserFile.parseAll(emit(source, ("--json" :: options)*).render(100))
      .fold(err => fail(err.toString), identity)

    // Decoding a body through Identifier would hide mismatched spellings.
    def definitions(data: Edn): List[(String, Edn)] = data match {
      case EList(ESymbol("def") :: ESymbol(n) :: body :: Nil) => List(n -> body)
      case EList(items)   => items.flatMap(definitions)
      case EVector(items) => items.flatMap(definitions)
      case _              => Nil
    }
    List(edn, read(ShowEdn.jsonToEdn(json))).foreach { data =>
      val defs = definitions(data).toMap
      List("foo" -> "x", "bar" -> "y").foreach { case (fn, expected) =>
        defs(fn) match {
          case EList(List(
                ESymbol("fn"), EVector(List(ESymbol(param))),
                EVector(List(ESymbol(first), ESymbol(second)))
              )) =>
            assertEquals(param, expected)
            val frame = Map(param -> 42)
            assertEquals(frame.get(first), Some(42))
            assertEquals(frame.get(second), Some(42))
          case other => fail(s"expected a direct parameter reference in $other")
        }
      }
      exact(defs("capture"), parse(
        """(fn [q__two_W_words]
          |  (fn [two_words] {:captures [q__two_W_words]}
          |    (Bosatsu.Predef/sub slot-0 two_words)))""".stripMargin
      ))
    }
  }

  test("global keys agree across show, bundle and host lookup without source spelling rules") {
    val source =
      """package Demo
        |export answer, operator +, `_a`, op__plus
        |external `_a`: Int
        |external def pair(x: Int) -> (Int, Int)
        |external def operator +(x: Int, y: Int) -> Int
        |external op__plus: Int
        |(a, b) = pair(`_a`)
        |answer = (`+`(a, b), b + `_a`, op__plus)
        |""".stripMargin
    val options = List("--main", "Demo::`answer`", "--main", "Demo::op__plus")
    val text = emit(source, options*).render(100)
    val data = parse(text)
    val json = Json.parserFile.parseAll(emit(source, ("--json" :: options)*).render(100))
      .fold(err => fail(err.toString), identity)
    exact(read(ShowEdn.jsonToEdn(json)), data)
    assert(text.contains(":format 1"), text)
    assert(text.contains(":exported-values [answer op__plus q____a q__op____plus]"), text)
    assert(text.contains(":externals [[q____a 0] [pair 1] [op__plus 2] [q__op____plus 0]]"), text)

    val pn = PackageName.parts("Demo")
    val host = Externals.empty
      .add(pn, Identifier.Backticked("_a"), FfiCall.Const(Value.VInt(3)))
      .add(pn, Identifier.Name("pair"), FfiCall.Fn1(x => Value.ProductValue(x, Value.VInt(7))))
      .add(pn, Identifier.Operator("+"), FfiCall.Fn2((x, _) => x))
      .add(pn, Identifier.Name("op__plus"), FfiCall.Const(Value.VInt(11)))
    val program = BundleReader.link[Unit](data, host)
    assertEquals(program.mains.map(_._1.name.asString), List("answer", "q__op____plus"))
    val fields = program.mains.head._2.value.asProduct.fields
    assertEquals(fields.iterator.map(v => Value.VInt.unapply(v).get.intValue).toList, List(3, 7, 11))

    // Inspect the serialized bodies directly. A source-aware decoder would
    // also accept unequal spellings of the same global.
    val defs = program.definitions.map { case (address, body) => address.name.asString -> body }
    exact(defs("_a"), parse("(Demo/pair Demo/q____a)"))
    exact(defs("answer"), parse(
      """[(Demo/op__plus (get-struct Demo/_a 0 2) (get-struct Demo/_a 1 2))
        | (Demo/op__plus (get-struct Demo/_a 1 2) Demo/q____a)
        | Demo/q__op____plus]""".stripMargin
    ))
    command(source, "show", "--ir", "matchless").fold(throw _, identity) match {
      case Output.ShowOutput(report, _) =>
        val shown = parse(ShowEdn.showDoc(report).render(100))
        exact(read(ShowEdn.jsonToEdn(ShowEdn.showJson(report))), shown)
        program.checkToolShow(shown)
      case _ => fail("expected show")
    }
  }

  test("file bundles discover only source tests and use the declared main spelling") {
    val dep =
      """package Dep
        |export `plus/one`
        |external def `plus/one`(n: Int) -> Int
        |test = Assertion(False, "dependency test")
        |""".stripMargin
    val source =
      """package App
        |from Dep import `plus/one` as plus
        |export answer
        |answer = plus(41)
        |test = Assertion(True, "source test")
        |""".stripMargin
    val output = main.runWith(
      List(Chain("App.bosatsu") -> source),
      List(Chain("dep.bosatsu_package") -> checked(dep)),
      Nil
    )(List(
      "tool", "transpile", "--input", "App.bosatsu", "--include", "dep.bosatsu_package",
      "matchless", "--main", "App::`answer`", "-o", "app.edn"
    ))
    val text = output.fold(throw _, identity) match {
      case Output.TranspileOut(List((_, doc))) => doc.render(100)
      case _ => fail("expected one bundle")
    }
    // Identifier equality alone would accept the wrong EDN key.
    assert(text.contains("""(main nil "App" answer)"""), text)
    assert(text.contains("""{:name q__plus_l_one :as plus}"""), text)
    EdnInterop.checkOneForm(text)
    val host = Externals.empty.add(
      PackageName.parts("Dep"),
      Identifier.Backticked("plus/one"),
      FfiCall.Fn1(Value.VInt.increment)
    )
    val program = BundleReader.link[Unit](parse(text), host)
    assertEquals(program.tests.keySet, Set(PackageName.parts("App")))
    assert(!program.definitions.keys.exists(_.pack.asString == "Dep"), text)
    assertEquals(Value.VInt.unapply(program.mains.head._2.value).map(_.intValue), Some(42))
  }

  test("a standalone tool check output links the implicit compiler Predef") {
    val root = checked(
      """package Root
        |export answer
        |external seed: Int
        |answer = add(seed, 2)
        |""".stripMargin
    )
    // An interface-only dependency isn't a node in this graph.
    assert(PackageMap.fromIterable(root).topoSort.isSuccess)
    def run(cmd: String, options: String*) =
      main.runWith(Nil, List(Chain("root.bosatsu_package") -> root), Nil)(
        List("tool", cmd, "--include", "root.bosatsu_package") ::: options.toList
      ).fold(throw _, identity)

    val data = run("transpile", "matchless", "--main", "Root", "-o", "root.edn") match {
      case Output.TranspileOut(List((_, doc))) => parse(doc.render(80))
      case _ => fail("expected a bundle")
    }
    // A host value keeps the call to Predef.add from folding to a literal.
    val host = Predef.evalExternals.add(
      PackageName.parts("Root"), Identifier.Name("seed"), FfiCall.Const(Value.VInt(40))
    )
    val app = BundleReader.link[Unit](data, host)
    assertEquals(Value.VInt.unapply(app.mains.head._2.value).map(_.intValue), Some(42))
    run("show", "--ir", "matchless") match {
      case Output.ShowOutput(report, _) =>
        app.checkToolShow(parse(ShowEdn.showDoc(report).render(80)))
      case _ => fail("expected show")
    }
  }

  test("a value selector keeps the same anonymous locals as the bundle") {
    val source =
      """package Demo
        |export first, second
        |def first(xs: List[Int]) -> Int:
        |  loop xs:
        |    case []: 0
        |    case [h, *tail]: first(tail) if h matches 0 else h
        |def second(ys: List[Int]) -> Int:
        |  loop ys:
        |    case []: 1
        |    case [h, *tail]: second(tail) if h matches 1 else h
        |""".stripMargin
    val selected = "Demo::second"
    val data = parse(emit(source, "--main", selected).render(80))
    val app = BundleReader.link[Unit](data, Externals.empty)
    val shown = command(source, "show", "--ir", "matchless", "--value", selected)
      .fold(throw _, identity) match {
        case Output.ShowOutput(report, _) => ShowEdn.showDoc(report).render(80)
        case _ => fail("expected show")
      }
    assert(shown.contains("let-mut"), shown)
    assertEquals(app.definitions.size, 1)
    app.checkToolShow(parse(shown))
  }

  test("a selected external is itself a root, and --no-tests drops private tests") {
    val data = parse(emit(demo, "--main", "Demo::seed", "--no-tests").render(100))
    val host = Externals.empty.add(PackageName.parts("Demo"), Identifier.Name("seed"),
      FfiCall.Const(Value.VInt(9)))
    val program = BundleReader.link[Unit](data, host)
    assert(program.tests.isEmpty && program.definitions.isEmpty)
    assertEquals(Value.VInt.unapply(program.mains.head._2.value).get.intValue, 9)
  }

  test("reserved and backticked names use the body codec throughout") {
    val source =
      """package Demo
        |export `a/b`, nil
        |external `a/b`: Int
        |nil = `a/b`
        |""".stripMargin
    val output = command(source, "transpile", "matchless", "--main", "Demo::nil",
      "--main", "Demo::`a/b`", "-o", "app.edn")
    val text = output.fold(throw _, identity) match {
      case Output.TranspileOut(List((_, doc))) => doc.render(60)
      case _ => fail("expected one bundle")
    }
    EdnInterop.checkOneForm(text)
    assert(text.contains("""[q__a_l_b q__nil]"""), text)
    val host = Externals.empty.add(PackageName.parts("Demo"), Identifier.Backticked("a/b"),
      FfiCall.Const(Value.VInt(3)))
    val program = BundleReader.link[Unit](parse(text), host)
    assertEquals(program.mains.map(_._1.name.asString), List("q__nil", "q__a_l_b"))
    assertEquals(program.mains.map(m => Value.VInt.unapply(m._2.value).get.intValue), List(3, 3))
  }

  private val jobs =
    """package Demo
      |export Work(), first
      |struct Work[a](item: a)
      |first = Work(1)
      |nightly = Work(42)
      |last = "other"
      |""".stripMargin
  private val anyWork = "exists a. Demo::Work[a]"
  private val intWork = "Demo::Work[Bosatsu/Predef::Int]"

  test("subsumption keeps a private main and test and records the first matching entry") {
    val options = List("--test-type", anyWork, "--main-type", anyWork, "--main-type", intWork)
    val text = emit(jobs, options*).render(64)
    EdnInterop.checkOneForm(text)
    val data = parse(text)
    val entry = read(EntryPoints.parse(anyWork))
    val missing = intercept[munit.FailException](BundleReader.link[Unit](data, Externals.empty))
    assert(missing.getMessage.contains("no test runner"))
    val app = BundleReader.linkWith[Unit](data, Externals.empty, Map(
      ShowEdn.encodeType(entry) -> { v =>
        Test.Assertion(Value.VInt.unapply(v).exists(_.intValue == 42), "nightly")
      }
    ))
    assertEquals(app.tests(PackageName.parts("Demo")).value, Test.Assertion(true, "nightly"))
    assertEquals(app.mains.map(_._1.name.asString), List("nightly"))
    assertEquals(app.mainTypes, List(Some(entry)))
    assertEquals(app.definitions.size, 1)
    val json = Json.parserFile.parseAll(emit(jobs, ("--json" :: options)*).render(80))
      .fold(err => fail(err.toString), identity)
    exact(read(ShowEdn.jsonToEdn(json)), data)
    val named = emit(jobs, ("--main" :: "Demo::nightly" :: options)*)
    exact(parse(named.render(64)), data)
    val reversed = emit(jobs, "--main-type", intWork, "--main-type", anyWork)
    val program = BundleReader.link[Unit](parse(reversed.render(80)), Externals.empty)
    assertEquals(program.mainTypes, List(Some(read(EntryPoints.parse(intWork)))))
  }

  test("a sibling's alias selects a private value without a source import") {
    val alias = "package Alias\nexport Count\ntype Count = Int\n"
    def compile(src: String) = main.runWith(
      List(Chain("Demo.bosatsu") -> src, Chain("Alias.bosatsu") -> alias), Nil, Nil
    )(List("tool", "transpile", "--input", "Demo.bosatsu", "--input", "Alias.bosatsu",
      "matchless", "-o", "out.edn", "--main-type", "Alias::Count"))
    val source = "package Demo\nmain = 42\nlast = \"other\"\n"
    compile(source).fold(throw _, identity) match {
      case Output.TranspileOut(List((_, doc))) =>
        val app = BundleReader.link[Unit](parse(doc.render(80)), Externals.empty)
        assertEquals(app.mains.map(_._1.name.asString), List("main"))
        assertEquals(app.mainTypes, List(Some(read(EntryPoints.parse("Alias::Count")))))
      case _ => fail("expected one bundle")
    }
    val unused = compile(source.replace("main =", "unrelated = 3\nmain ="))
    assert(unused.left.exists(_.getMessage.contains("unrelated")), unused)
  }

  test("Python dispatches a concrete value to the first subsuming evaluator") {
    val descriptors = s"{$anyWork: Generic.run, $intWork: Specific.run}"
    val result = main.runWith(
      List(Chain("Demo.bosatsu") -> jobs, Chain("hosts") -> descriptors), Nil, Nil
    )(List("tool", "transpile", "--input", "Demo.bosatsu", "python",
      "--outdir", "out", "--evaluators", "hosts"))
    result.fold(throw _, identity) match {
      case Output.TranspileOut(files) =>
        val code = files.map(_._2.render(100)).mkString("\n")
        assert(code.contains("Generic") && !code.contains("Specific"), code.takeRight(600))
      case _ => fail("expected python")
    }
  }

  test("entry types must be visible, closed and well-kinded and a named main must fit") {
    def rejected(why: String, args: String*): Unit = {
      val result = command(demo, "transpile", (List("matchless", "-o", "app.edn") ++ args)*)
      assert(result.left.exists(_.getMessage.contains(why)), result)
    }
    rejected("unknown type", "--main-type", "Missing::Work")
    rejected("unbound variable", "--test-type", "Bosatsu/Predef::List[a]")
    rejected("closed type", "--main-type", "?0")
    rejected("closed type", "--test-type", "Bosatsu/Predef::List[$x$1]")
    rejected("closed type", "--main-type", "Bosatsu/Predef::List[?e1]")
    val typo = command(jobs, "transpile", "matchless", "--main-type", "Demo::Wrok", "-o", "app.edn")
    assert(typo.left.exists(_.getMessage.contains("unknown type Demo::Wrok")), typo)
    rejected("expected kind", "--main-type", "Bosatsu/Predef::List")
    rejected("invalid type application", "--main-type", "Bosatsu/Predef::Int[Bosatsu/Predef::Int]")
    rejected("Demo::answer", "--main", "Demo::answer", "--main-type", "Bosatsu/Predef::String")
    rejected("excluded", "--test-type", "Bosatsu/Predef::String")
  }

  test("a plain test after a custom runner is an error") {
    val src = jobs.replace("last = \"other\"", "last = Assertion(True, \"after\")")
    val result = command(src, "transpile", "matchless", "--test-type", anyWork,
      "--test-type", "Bosatsu/Predef::Test", "-o", "app.edn")
    assert(result.left.exists(_.getMessage.contains("after")), result)
  }

  test("invalid mains fail before writing a bundle") {
    List("Missing", "Demo::missing").foreach { arg =>
      val result = command(demo, "transpile", "matchless", "--main", arg, "-o", "app.edn")
      assert(result.left.exists(_.getMessage.contains(arg)), result)
    }
  }

  private type Lib = DecodedLibraryWithDeps[Algo.Blake3]

  private def library(name: String, major: Int, source: String, deps: Lib*): Lib = {
    val version = Version(major, 0, 0)
    val parsed = Parser.unsafeParse(Package.parser, source)
    val interfaces = Package.interfaceOf(PackageMap.predefCompiled) :: deps.toList.flatMap(_.lib.interfaces)
    val result = Par.noParallelism {
      PackageMap.typeCheckParsed(
        NonEmptyList.one((("test", LocationMap(source)), parsed)),
        interfaces, "<predef>", CompileOptions.Default
      )
    }
    val pack = result.toOption.getOrElse(fail(s"typecheck failed: $result")).toMap(parsed.name)
    val lib = DecodedLibrary[Algo.Blake3](
      Name(name), version, HashValue[Algo.Blake3]("00"), proto.Library(name = name),
      List(Package.interfaceOf(pack)), PackageMap.fromIterable(List(pack, PackageMap.predefCompiled))
    )
    DecodedLibraryWithDeps(lib, SortedMap.from(deps.map(dep => dep.nameVersion -> dep))(using libraryIdentityOrdering))
  }

  private def render(lib: Lib, entries: EntryPoints, json: Boolean) = Par.withEC {
    val args = MatchlessTranspiler.Arguments(
      Nil, entries, Option.when(json)(FileType.Json), Chain("bundle.edn"), main.platformIO
    )
    MatchlessTranspiler.renderAll(lib, args).runA(MemoryMain.State.empty)
  }

  test("inlined library globals use the writing origin's private dependency version") {
    def wrapper(name: String, v: Int): Lib = {
      val api = library("shared", v,
        s"""package Shared/Api
           |export pick, Check
           |type Check = Test
           |def pick(xs: List[Int]) -> Int:
           |  loop xs:
           |    case []: $v
           |    case [h, *tail]: pick(tail) if h matches 0 else h
           |""".stripMargin)
      library(name, 1,
        s"""package $name
           |from Shared/Api import pick
           |export callback, Check
           |type Check = Test
           |callback = pick
           |test = Assertion(False, "dependency test")
           |""".stripMargin, api)
    }
    val root = library("app", 1,
      """package App
        |from Left import callback as left
        |from Right import callback as right
        |test = Assertion((left([]), right([])) matches (1, 2), "versions")
        |""".stripMargin, wrapper("Left", 1), wrapper("Right", 2))

    val incomplete = render(root.copy(deps = root.deps.empty), EntryPoints.default, json = false)
    assert(incomplete.left.exists(_.getMessage.contains("Left::callback")), incomplete)
    val text = render(root, EntryPoints.default, json = false).fold(throw _, identity).head._2.render(100)
    EdnInterop.checkOneForm(text)
    val data = parse(text)
    val jsonText = render(root, EntryPoints.default, json = true).fold(throw _, identity).head._2.render(80)
    val json = Json.parserFile.parseAll(jsonText).fold(err => fail(err.toString), identity)
    exact(read(ShowEdn.jsonToEdn(json)), data)
    val program = BundleReader.link[LibraryIdentity](data, Predef.evalExternals)
    assertEquals(program.tests.keySet, Set(PackageName.parts("App")))
    assertEquals(program.tests(PackageName.parts("App")).value, Test.Assertion(true, "versions"))
    assertEquals(program.definitions.keys.count(_.pack.asString == "Shared/Api"), 2)
    assert(!program.definitions.keys.exists(_.name.asString == "callback"), text)
    assert(text.contains("with-origins"), text)

    // Both private versions export Check, but the root can name only a
    // direct dependency's alias. The last call through Left was inlined,
    // so the entry is the only reason to record this edge from the root.
    def select(alias: String) =
      render(root, EntryPoints(Some(List(read(EntryPoints.parse(alias)))), Nil), json = false)
    val hidden = select("Shared/Api::Check")
    assert(hidden.left.exists(_.getMessage.contains("unknown type Shared/Api::Check")), hidden)
    val alias = select("Left::Check").fold(throw _, identity).head._2.render(100)
    EdnInterop.checkOneForm(alias)
    assert(alias.contains(""":deps {"Left" ["Left" "1.0.0"]}"""), alias)
    val resolved = BundleReader.linkWith[LibraryIdentity](parse(alias), Predef.evalExternals,
      Map(ShowEdn.encodeType(read(EntryPoints.parse("Left::Check"))) -> Test.fromValue))
    assertEquals(resolved.tests(PackageName.parts("App")).value, Test.Assertion(true, "versions"))
  }

  // Each package imports the one before it, and the first also imports the
  // second. Neither the type checker nor the decoder makes such a cycle.
  private val cyclicPackages: List[Package.Compiled] = {
    val files = List(
      "First" -> "export one\none = 1",
      "Second" -> "from First import one\nexport two\ntwo = one",
      "Third" -> "from Second import two\nexport three\nthree = two"
    ).map { case (name, body) => Chain(s"$name.bosatsu") -> s"package $name\n$body\n" }
    val inputs = files.flatMap { case (path, _) => List("--input", path.toList.mkString) }
    main.runWith(files, Nil, Nil)("tool" :: "check" :: inputs).fold(throw _, identity) match {
      case Output.CompileOut(packages, _, _) =>
        val byName = packages.map(pack => pack.name.asString -> pack).toMap
        val second = byName("Second")
        val backEdge = second.imports.map(_.copy(pack = Package.interfaceOf(second)))
        List(byName("First").copy(imports = backEdge), second, byName("Third"))
      case _ => fail("expected compiled packages")
    }
  }

  test("the conformance report forces a direct test once, including its assertion count") {
    val text =
      """(bundle :format 1
        |  :tests [(test nil "Demo" checks "Bosatsu/Predef::Test")]
        |  :mains []
        |  :origins [(origin nil
        |              :packages [(package :name "Demo"
        |                           :defs [(def checks (enum 0 [2 2] true "ok"))])])])""".stripMargin
    var calls = 0
    val direct = Eval.always {
      calls += 1
      Test.Assertion(true, "ok")
    }
    val result = Output.TestOutput(
      List(PackageName.parts("Demo") -> Some(direct)),
      LocationMap.Colorize.None,
      quiet = false
    )
    val corpus = MatchlessConformance.Corpus("demo.edn", Nil, Externals.empty)
    val report = MatchlessConformance.verify(corpus, text, result)
    assertEquals(report.counts, Json.JObject(List("Demo" -> Json.JNumberStr("1"))))
    assertEquals(calls, 1)
  }

  test("smoke qualification rejects precomputed assertions even when messages name the probes") {
    val message = ":captures (while (str/next? (str/find? (str/slice"
    val tests = List.fill(5)(Test.Assertion(true, message))
    val items = tests.foldRight("(enum 0 [0 2])") { (_, tail) =>
      s"""(enum 1 [0 2] (enum 0 [2 2] true "$message") $tail)"""
    }
    val text =
      s"""(bundle :format 1 :tests [(test nil "Conformance/Smoke" tests "Bosatsu/Predef::Test")]
         | :mains [] :origins [(origin nil :packages [(package :name "Conformance/Smoke"
         |   :defs [(def tests (enum 1 [2 2] "suite" $items))])])])""".stripMargin
    val direct = Output.TestOutput(
      List(PackageName.parts("Conformance", "Smoke") -> Some(Eval.now(Test.Suite("suite", tests)))),
      LocationMap.Colorize.None,
      quiet = false
    )
    val error = intercept[munit.FailException] {
      MatchlessConformance.verify(MatchlessConformance.smoke, text, direct)
    }
    assert(error.getMessage.contains("missing smoke probes"), error.getMessage)
  }

  test("conformance rejects invalid binders and layouts even in an untaken branch") {
    def link(body: String) =
      BundleReader.link[Unit](parse(
        s"""(bundle :format 1 :tests [] :mains [(main nil "Demo" answer)]
           | :origins [(origin nil :packages [
           |   (package :name "Demo" :defs [(def answer (if true 1 $body))])])])""".stripMargin
      ), Externals.empty)

    val invalid = List(
      "(make-enum 0 [0 -1])" -> "negative field count",
      "(make-struct -1)" -> "negative field count",
      "(let [x true] (if (variant? x 0 -1 [0 0]) 1 2))" -> "negative field count",
      "(let [x true] (if (variant? x 0 [0 -1]) 1 2))" -> "negative field count",
      "(let [x true] (case (tag x [0 -1]) 0 1 1 2))" -> "negative field count",
      "(let [x (enum 0 [1 0] 1)] (get-enum x 0 0 [1 -1]))" -> "negative field count",
      "(let [x 1 x 2] x)" -> "invalid binders",
      "(let [%1 1] (let-mut [!1] %1))" -> "invalid binders",
      "(fn [x] slot-0)" -> "invalid binders",
      "((make-struct 2) 1)" -> "wrong constructor arity",
      "((fn [x y] x) 1)" -> "wrong function arity",
      "(let [x true] (if (variant? x 2 0 [0 0]) 1 2))" -> "invalid tag test",
      "(let [x [1 2]] (get-struct x 2 2))" -> "invalid struct projection",
      "(let [x (enum 1 [0 2] 1 2)] (get-enum x 1 2 [0 2]))" -> "invalid enum projection",
      "(make-enum 1 0 [0 2])" -> "inconsistent enum constructor"
    )
    invalid.foreach { case (body, message) =>
      val error = intercept[munit.FailException](link(body))
      assert(error.getMessage.contains(message), clues(body, error.getMessage))
    }
  }

  test("conformance rejects standalone source spellings inside definition bodies") {
    val data = parse(
      """(bundle :format 1 :tests [] :mains [(main nil "Demo" answer)]
        | :origins [(origin nil :packages [(package :name "Demo"
        |   :defs [(def op__plus 42) (def answer Demo/+)])])])""".stripMargin
    )
    val error = intercept[munit.FailException](BundleReader.link[Unit](data, Externals.empty))
    assert(error.getMessage.contains("literal Matchless name"), error.getMessage)
  }

  test("conformance rejects duplicate fields and external addresses") {
    val host = Externals.empty.add(
      PackageName.parts("Demo"), Identifier.Name("seed"), FfiCall.Const(Value.VInt(1))
    )
    List(
      ":externals [[seed 0] [seed 0]]" -> "duplicate external",
      ":externals [] :externals [[seed 0]]" -> "duplicate field"
    ).foreach { case (fields, message) =>
      val data = parse(
        s"""(bundle :format 1 :tests [] :mains []
           | :origins [(origin nil :packages [(package :name "Demo" $fields)])])""".stripMargin
      )
      val error = intercept[munit.FailException](BundleReader.link[Unit](data, host))
      assert(error.getMessage.contains(message), error.getMessage)
    }
  }

  test("a package cycle is an error that names the packages on it") {
    val third = PackageName.parts("Third")
    val args = MatchlessTranspiler.Arguments(
      List(third -> None), EntryPoints.default, None, Chain("bundle.edn"), main.platformIO
    )
    val result = Par.withEC {
      MatchlessTranspiler
        .renderFiles(PackageMap.fromIterable(cyclicPackages), List(third), args)
        .runA(MemoryMain.State.empty)
    }
    assertEquals(result, Left(CliException.Basic(
      "cyclic package dependencies in Matchless bundle: First -> Second -> First",
      ExitCode.Error
    )))
  }

  test("a cycle outside the root library names the library of its packages") {
    val dep = library("dep", 1, "package Dep\nexport x\nx = 1\n")
    val cyclic = dep.copy(lib = dep.lib.copy(
      implementations = PackageMap.fromIterable(cyclicPackages)
    ))
    val app = library("app", 1, "package App\nexport y\ny = 2\n", cyclic)
    assertEquals(render(app, EntryPoints.default, json = false), Left(CliException.Basic(
      "cyclic package dependencies in Matchless bundle: " +
        "First in dep:1.0.0 -> Second in dep:1.0.0 -> First in dep:1.0.0",
      ExitCode.Error
    )))
  }

  test("a library cycle is an error that names the libraries on it") {
    val dep = library("dep", 1, "package Dep\nexport x\nx = 1\n")
    val app = library("app", 1, "package App\nexport y\ny = 2\n", dep)
    val cyclic = app.copy(deps = app.deps.updated(
      dep.nameVersion,
      dep.copy(deps = dep.deps.updated(app.nameVersion, app))
    ))
    assertEquals(render(cyclic, EntryPoints.default, json = false), Left(CliException.Basic(
      "cyclic library dependencies in Matchless bundle: app:1.0.0 -> dep:1.0.0 -> app:1.0.0",
      ExitCode.Error
    )))
  }
}
