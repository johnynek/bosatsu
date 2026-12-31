package dev.bosatsu.matchless

import dev.bosatsu.{Identifier, PackageName}
import dev.bosatsu.Identifier.Name
import munit.FunSuite
import scala.collection.immutable.SortedMap
import Syntax.ml

class TreeShakeTest extends FunSuite {
  private val pack = PackageName.parts("Test")

  test(
    "keep globals used only by a closure or a condition in declaration order"
  ) {
    val entry = Name("entry")
    val body = ml"""
      (fn [x] {:captures [Test/captured]}
        (if (int/= Test/guard x) slot-0 x))
    """
    val lets = List(
      Name("guard") -> ml"1",
      Name("dead") -> ml"Test/dead",
      Name("captured") -> ml"2",
      entry -> body
    )
    val compiled = SortedMap(() -> Map(pack -> lets))
    val result = TreeShake(compiled, List(((), pack, entry)), (_, _) => ())
    assertEquals(
      result(())(pack).map(_._1),
      List(Name("guard"), Name("captured"), entry)
    )
  }

  test("reachability uses the compiled map's scope ordering") {
    type Scope = (Int, String)
    val scope = (1, "definition")
    val entry = Name("entry")
    val value = Name("value")
    val lets = List(
      value -> ZeroNat,
      entry -> Global((1, "reference"), pack, value)
    )
    val compiled = SortedMap(scope -> Map(pack -> lets))(using
      Ordering.by[Scope, Int](_._1)
    )
    val result =
      TreeShake(compiled, List((scope, pack, entry)), (from, _) => from)
    assertEquals(result(scope)(pack).map(_._1), List(value, entry))
  }

  test("deep dependency chains, bodies and cycles are stack safe") {
    val depth = 20000
    def name(i: Int): Identifier.Bindable = Name(s"v$i")
    val start = (0 until depth).foldLeft[Expr[Unit]](Global((), pack, name(1))) {
      (body, _) => PrevNat(body)
    }
    val chain = List.tabulate(depth) { i =>
      name(i + 1) -> Global((), pack, name((i + 2) % (depth + 1)))
    }
    val lets = (name(0) -> start) :: chain
    val compiled = SortedMap(() -> Map(pack -> lets))
    val result = TreeShake(compiled, List(((), pack, name(0))), (_, _) => ())
    assertEquals(result(())(pack).map(_._1), lets.map(_._1))
  }
}
