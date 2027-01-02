package example.backend

import dev.bosatsu.{FfiCall, Identifier, PackageName, Predef, Test, Value}
import dev.bosatsu.edn.Edn.{EString, EVector}
import dev.bosatsu.matchless.Bundle
import dev.bosatsu.tool.{BundleFile, ExitCode, Output, ShowEdn}
import dev.bosatsu.tool.BundleFile.FileType

// Exercise the same API available to a host outside dev.bosatsu.
class BundlePublicApiTest extends munit.FunSuite {
  private def read[A](result: Either[String, A]): A =
    result.fold(msg => fail(msg), identity)

  test("list, supply externals and run standard entries from either encoding") {
    val text =
      """(bundle :format 1
        | :mains [(main nil "Demo" launch "Bosatsu/Prog::Main") (main nil "Demo" number)]
        | :tests [(test nil "Demo" checks "Bosatsu/Predef::Test")]
        | :origins [(origin nil :packages [
        |   (package :name "Bosatsu/Prog" :externals [[pure 1]])
        |   (package :name "Demo" :externals [[number 0]]
        |    :defs [(def launch (fn [args] (Bosatsu.Prog/pure Demo/number)))
        |           (def checks (enum 0 [2 2] true "ok"))])])])""".stripMargin
    val data = read(BundleFile.parse(FileType.Edn, text))
    val json = ShowEdn.ednToJson(data)
    val demo = PackageName.parts("Demo")
    val host = Predef.evalExternals.add(demo, Identifier.Name("number"), FfiCall.Const(Value.VInt(7)))
    val selector: Bundle.Selector = demo -> Some(Identifier.Name("launch"))
    val entries = List(
      read(Bundle.read(read(ShowEdn.jsonToEdn(json)))),
      read(BundleFile.read(FileType.Edn, text)),
      read(BundleFile.read(FileType.Json, json.render))
    )
    entries.foreach { bundle =>
      assertEquals(bundle.mains.map(_.address.selector), List("Demo::launch", "Demo::number"))
      val required = bundle.externals.map { case (address, arity) => address.selector -> arity }
      assertEquals(required, List("Bosatsu/Prog::pure" -> 1, "Demo::number" -> 0))
      assert(bundle.link(Predef.pureExternals).isLeft)
      val raw = read(bundle.selectMain(Some(demo -> Some(Identifier.Name("number")))))
      val value = read(bundle.link(host))(raw.address).value
      assertEquals(Value.VInt.unapply(value).map(_.intValue), Some(7))
      val run = read(bundle.runMain(host, Some(selector), Nil, "")).value
      assertEquals(Output.mainRunResult(run)._1, ExitCode.Other(7))
      val tests = read(bundle.runTests(host, List(demo -> None)))
      assertEquals(tests.map(_._2.value), List(Test.Assertion(true, "ok")))
    }
  }

  test("a custom runner can resolve a type-only dependency in the entry's own origin") {
    val text =
      """(bundle :format 1 :tests [] :mains [(main "Demo" "Demo" value "Jobs::Work")]
        | :origins [(origin ["jobs" "1.0.0"] :packages [])
        |           (origin ["jobs" "2.0.0"] :packages [])
        |           (origin "Demo" :deps {"Jobs" ["jobs" "1.0.0"]}
        |             :packages [(package :name "Demo" :defs [(def value 7)])])])""".stripMargin
    val bundle = read(BundleFile.read(FileType.Edn, text))
    val from = read(bundle.selectMain(None)).address.origin
    val jobs = PackageName.parts("Jobs")
    val provider = EVector(List(EString("jobs"), EString("1.0.0")))
    assertEquals(bundle.originFor(from, jobs), Some(provider))
    assertEquals(bundle.originFor(from, PackageName.parts("Demo")), Some(from))
    assertEquals(bundle.originFor(EString("Missing"), jobs), None)
  }
}
