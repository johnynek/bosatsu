package dev.bosatsu

import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.rankn.Type

class EntryPointsTest extends munit.FunSuite {
  private def entry(s: String): Type =
    EntryPoints.parse(s).fold(msg => fail(msg), identity)

  test("only absent entry lists use the built-in runners") {
    val implicitRunners = EntryPoints(configuredTestTypes = None, configuredMainTypes = None)
    assertEquals(implicitRunners.testTypes, EntryPoints.standardTests)
    assertEquals(implicitRunners.mainTypes, List(Type.ProgMainType))
    assertEquals(implicitRunners.configured, Nil)

    val empty = EntryPoints(configuredTestTypes = Some(Nil), configuredMainTypes = Some(Nil))
    assertEquals(empty.testTypes, Nil)
    assertEquals(empty.mainTypes, Nil)
  }

  test("subsumption instantiates the value and packs the entry, never the reverse") {
    val scope = EntryPoints.forPackage(PackageMap.predefCompiled)
    val poly = entry("forall a. a -> a")
    val mono = entry("Bosatsu/Predef::Int -> Bosatsu/Predef::Int")
    val concrete = entry("Bosatsu/Predef::List[Bosatsu/Predef::Int]")
    val abstractList = entry("exists a. Bosatsu/Predef::List[a]")
    assert(scope.accepts(poly, mono))
    assert(!scope.accepts(mono, poly))
    assert(scope.accepts(concrete, abstractList))
    assert(!scope.accepts(abstractList, concrete))
    assert(!scope.accepts(abstractList, Type.TestType))
    assert(!scope.accepts(Type.top, Type.TestType))
  }

  test("the same polymorphic value qualifies for a named test and a concrete main") {
    // An external with this signature has no total implementation. Discovery
    // only inspects its type, so no value or evaluator is needed.
    val source =
      """package Poly
        |export impossible
        |external impossible: forall a. a
        |poly: forall a. a = impossible
        |""".stripMargin
    Par.noParallelism {
      TestUtils.testInferred(List(source), "Poly", { (pm, pn) =>
        val pack = pm.toMap(pn)
        val name = Identifier.Name("poly")
        assertEquals(Package.testEntry(pack).toOption.flatten.map(_.bindable), Some(name))
        assertEquals(Package.testEntryForBindable(pack, name).map(_.bindable), Some(name))
        val ns = CompilationSource.namespace(pm)
        assertEquals(ns.mainValues(List(Type.IntType)).get(pn), Some(name -> Type.IntType))
      })
    }
  }

  test("a private test using a local alias survives lint and optimization") {
    val source =
      """package Checks
        |type Check = Test
        |check: Check = Assertion(True, "ok")
        |last = 0
        |""".stripMargin
    Par.noParallelism {
      TestUtils.testInferred(List(source), "Checks", { (pm, pn) =>
        val check = Package.testEntry(pm.toMap(pn)).toOption.flatten
        assertEquals(check.map(_.bindable), Some(Identifier.Name("check")))
      })
    }
  }
}
