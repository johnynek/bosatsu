package dev.bosatsu

import scala.concurrent.duration.DurationInt

class PredefWorkspaceTest extends munit.FunSuite with ParTest {
  override val munitTimeout = 2.minutes

  import TestUtils.*

  private val loopsPack =
    Predef.loadFileInCompile("test_workspace/Loops.bosatsu")
  private val float64Pack =
    Predef.loadFileInCompile("test_workspace/Float64.bosatsu")
  private val int64Pack =
    Predef.loadFileInCompile("test_workspace/Int64.bosatsu")
  private val charPack = Predef.loadFileInCompile("test_workspace/Char.bosatsu")
  private val listPack = Predef.loadFileInCompile("test_workspace/List.bosatsu")
  private val optionPack =
    Predef.loadFileInCompile("test_workspace/Option.bosatsu")
  private val dictPack = Predef.loadFileInCompile("test_workspace/Dict.bosatsu")
  private val setPack = Predef.loadFileInCompile("test_workspace/Set.bosatsu")
  private val natPack = Predef.loadFileInCompile("test_workspace/Nat.bosatsu")
  private val binNatPack =
    Predef.loadFileInCompile("test_workspace/BinNat.bosatsu")
  private val randPack = Predef.loadFileInCompile("test_workspace/Rand.bosatsu")
  private val propertiesPack =
    Predef.loadFileInCompile("test_workspace/Properties.bosatsu")
  private val int64PropertiesPack =
    Predef.loadFileInCompile("test_workspace/Int64Properties.bosatsu")
  // Keep the Int64 wrapper and function smoke in its own package so `/` can
  // use the Int64 wrapper without colliding with the package-wide Int `/`
  // alias in PredefTests.bosatsu.
  private val int64WrapperSmokePack =
    Predef.loadFileInCompile("test_workspace/Int64WrapperSmoke.bosatsu")
  private val predefTestsPack =
    Predef.loadFileInCompile("test_workspace/PredefTests.bosatsu")
  private val backendEdgeCasesPack =
    Predef.loadFileInCompile("test_workspace/BackendEdgeCases.bosatsu")

  test("predef workspace tests run") {
    runBosatsuTest(
      List(loopsPack, float64Pack, int64Pack, predefTestsPack),
      "PredefTests",
      263
    )
  }

  test("dict updates, ordering properties and the functions on two dicts") {
    runBosatsuTest(
      List(
        charPack,
        float64Pack,
        int64Pack,
        natPack,
        binNatPack,
        randPack,
        listPack,
        optionPack,
        propertiesPack,
        dictPack
      ),
      "Bosatsu/Dict",
      2167
    )
  }

  test("set literals, updates and the functions on two sets") {
    runBosatsuTest(
      List(
        charPack,
        float64Pack,
        int64Pack,
        natPack,
        binNatPack,
        randPack,
        listPack,
        propertiesPack,
        setPack
      ),
      "Bosatsu/Set",
      1753
    )
  }

  test("backend edge case tests run") {
    runBosatsuTest(
      List(float64Pack, int64Pack, backendEdgeCasesPack),
      "BackendEdgeCases",
      103
    )
  }

  test("Int64 wrapper smoke tests run") {
    runBosatsuTest(
      List(int64Pack, int64WrapperSmokePack),
      "Int64WrapperSmoke",
      14
    )
  }

  test("Int64 property tests run") {
    runBosatsuTest(
      List(
        int64Pack,
        natPack,
        binNatPack,
        randPack,
        propertiesPack,
        int64PropertiesPack
      ),
      "Int64Properties",
      1869
    )
  }
}
