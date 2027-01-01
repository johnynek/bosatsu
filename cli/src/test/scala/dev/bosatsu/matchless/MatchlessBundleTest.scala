package dev.bosatsu.matchless

import _root_.bosatsu.{TypedAst => proto}
import cats.data.{Chain, NonEmptyList}
import dev.bosatsu.{
  CompileOptions, EdnInterop, Externals, FfiCall, Identifier, Json, LocationMap,
  MemoryMain, Package, PackageMap, PackageName, Par, Parser, Predef,
  Test, Value
}
import dev.bosatsu.codegen.MatchlessTranspiler
import dev.bosatsu.hashing.{Algo, HashValue}
import dev.bosatsu.library.{
  DecodedLibrary, DecodedLibraryWithDeps, LibraryIdentity, Name, Version,
  libraryIdentityOrdering
}
import dev.bosatsu.tool.{Output, ShowEdn}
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
    assert(text.contains("""{:name (backtick "plus/one") :as plus}"""), text)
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
    assert(text.contains("""(backtick "a/b") (name "nil")"""), text)
    val host = Externals.empty.add(PackageName.parts("Demo"), Identifier.Backticked("a/b"),
      FfiCall.Const(Value.VInt(3)))
    val program = BundleReader.link[Unit](parse(text), host)
    assertEquals(program.mains.map(_._1.name.asString), List("nil", "a/b"))
    assertEquals(program.mains.map(m => Value.VInt.unapply(m._2.value).get.intValue), List(3, 3))
  }

  test("invalid mains fail before writing a bundle") {
    List("Missing", "Demo::missing").foreach { arg =>
      val result = command(demo, "transpile", "matchless", "--main", arg, "-o", "app.edn")
      assert(result.left.exists(_.getMessage.contains(arg)), result)
    }
  }

  test("inlined library globals use the writing origin's private dependency version") {
    type Lib = DecodedLibraryWithDeps[Algo.Blake3]
    def library(name: String, major: Int, source: String, deps: Lib*): Lib = {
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

    def wrapper(name: String, v: Int): Lib = {
      val api = library("shared", v,
        s"""package Shared/Api
           |export pick
           |def pick(xs: List[Int]) -> Int:
           |  loop xs:
           |    case []: $v
           |    case [h, *tail]: pick(tail) if h matches 0 else h
           |""".stripMargin)
      library(name, 1,
        s"""package $name
           |from Shared/Api import pick
           |export callback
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

    def render(lib: Lib, json: Boolean) = Par.withEC {
      val args = MatchlessTranspiler.Arguments(
        Nil, false, json, Chain("bundle.edn"), main.platformIO
      )
      MatchlessTranspiler.renderAll(lib, args).runA(MemoryMain.State.empty)
    }
    val incomplete = render(root.copy(deps = root.deps.empty), json = false)
    assert(incomplete.left.exists(_.getMessage.contains("Left::callback")), incomplete)
    val text = render(root, json = false).fold(throw _, identity).head._2.render(100)
    EdnInterop.checkOneForm(text)
    val data = parse(text)
    val jsonText = render(root, json = true).fold(throw _, identity).head._2.render(80)
    val json = Json.parserFile.parseAll(jsonText).fold(err => fail(err.toString), identity)
    exact(read(ShowEdn.jsonToEdn(json)), data)
    val program = BundleReader.link[LibraryIdentity](data, Predef.evalExternals)
    assertEquals(program.tests.keySet, Set(PackageName.parts("App")))
    assertEquals(program.tests(PackageName.parts("App")).value, Test.Assertion(true, "versions"))
    assertEquals(program.definitions.keys.count(_.pack.asString == "Shared/Api"), 2)
    assert(!program.definitions.keys.exists(_.name.asString == "callback"), text)
    assert(text.contains("with-origins"), text)
  }
}
