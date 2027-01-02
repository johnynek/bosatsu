package dev.bosatsu.graph

import cats.Order
import cats.data.NonEmptyList
import org.scalacheck.Gen
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll

import cats.implicits._

class ToposortTest extends munit.ScalaCheckSuite {
  override def scalaCheckTestParameters =
    // PropertyCheckConfiguration(minSuccessful = 5000)
    super.scalaCheckTestParameters.withMinSuccessfulTests(1000)

  test("mapping a failed sort preserves its blocked nodes, completed layers and cycle") {
    val failure: Toposort.Result[Int] =
      Toposort.Failure(NonEmptyList.of(2, 3), Vector(NonEmptyList.one(1)), NonEmptyList.one(3))
    assertEquals(failure.map(_.toString),
      Toposort.Failure(
        NonEmptyList.of("2", "3"),
        Vector(NonEmptyList.one("1")),
        NonEmptyList.one("3")
      ): Toposort.Result[String])
  }

  test("toposort can recover full sort") {
    def law[A: Order](items: Iterable[A]) = {
      def neighbor(a: A): List[A] =
        items
          .filter(Order[A].lt(_, a))
          .reduceLeftOption(Order[A].max(_, _))
          .toList

      val res = Toposort.sort(items)(neighbor(_))
      assert(res.isSuccess)
      assertEquals(res.isFailure, res.loopNodes.nonEmpty)
      assertEquals(res.toSuccess, Some(res.layers))
      assertEquals(
        res.layers,
        items.toVector
          .sorted(using Order[A].toOrdering)
          .map(NonEmptyList(_, Nil))
      )
      assert(res.layersAreTotalOrder)
    }

    val propInts = forAll((ints: List[Int]) => law(ints.distinct))
    val propStrings = forAll((strings: List[String]) => law(strings.distinct))
    Prop.all(propInts, propStrings)
  }

  /*
   * There can't be any edges from layer x into layer y if y >= x
   */
  def noEdgesToLater[A](layers: Vector[NonEmptyList[A]])(fn: A => List[A]) =
    layers.zipWithIndex.foreach { case (layer, id) =>
      // we can't point to any nodes in our layer or later
      layer.foldMap { n =>
        val nset = fn(n).toSet
        if (nset.nonEmpty) {
          (id until layers.size).foreach { id1 =>
            assert(
              layers(id1).filter(nset).isEmpty,
              s"node $n in layer $id has points to later layers: $id1"
            )
          }
        }
      }
    }

  def layersAreSorted[A: Order](layers: Vector[NonEmptyList[A]]) =
    layers.foreach(layer => assertEquals(layer.sorted, layer))

  test("we can sort general dags") {
    case class Dag(graph: Map[Int, List[Int]])

    val nid = Gen.choose(0, 100)
    val pair = for {
      n <- nid
      neighbor <- Gen
        .listOf(nid)
        .map(_.filter(_ < n).distinct) // make sure it is a dag
    } yield (n, neighbor)

    val genDag = Gen.mapOf(pair).map(Dag(_))
    forAll(genDag) { case Dag(graph) =>
      val allNodes = graph.flatMap { case (h, t) => h :: t }.toSet
      val Toposort.Success(sorted) =
        Toposort.sort(allNodes)(graph.getOrElse(_, Nil)).runtimeChecked
      assertEquals(
        sorted.flatMap(_.toList).toList.sorted,
        allNodes.toList.sorted
      )
      noEdgesToLater(sorted)(n => graph.getOrElse(n, Nil))
      layersAreSorted(sorted)
    }
  }

  test("good nodes obey the layer law, sets of nodes are distinct") {
    val nid = Gen.choose(0, 100)
    val pair = for {
      n <- nid
      neighbor <- Gen.listOf(nid).map(_.distinct)
    } yield (n, neighbor)
    forAll(Gen.mapOf(pair)) { graph =>
      val allNodes = graph.flatMap { case (h, t) => h :: t }.toSet
      val fn = graph.getOrElse(_: Int, Nil)
      val res = Toposort.sort(allNodes)(fn)
      val layers = res.layers
      noEdgesToLater(layers)(fn)
      layersAreSorted(layers)
      // all the nodes is the same set:
      val goodNodes = layers.flatMap(_.toList)
      assertEquals(
        (goodNodes.toList ::: res.loopNodes).sorted,
        allNodes.toList.sorted
      )
      // good nodes are distinct
      assertEquals(goodNodes, goodNodes.distinct)
      // loop nodes are distinct
      assertEquals(res.loopNodes, res.loopNodes.distinct)
      // no nodes is good and bad
      assert((res.loopNodes.toSet & goodNodes.toSet).isEmpty)
      // loop nodes are sorted
      assertEquals(res.loopNodes.sorted, res.loopNodes)
      assertEquals(res.isFailure, res.loopNodes.nonEmpty)
      assertEquals(res.isSuccess, res.loopNodes.isEmpty)
      assertEquals(
        res.toSuccess,
        (if (res.isSuccess) Some(res.layers) else None)
      )
      // a failure names a real cycle, which visits each of its nodes once
      res.toEither.left.foreach { failure =>
        val cycle = failure.cycle.toList
        assertEquals(cycle, cycle.distinct)
        cycle.zip(cycle.tail :+ cycle.head).foreach { case (node, next) =>
          assert(fn(node).contains(next), s"no edge from $node to $next in $cycle")
        }
        assert(cycle.forall(failure.loopNodes.contains), s"$cycle is not all blocked")
      }
    }
  }

  test("a failed sort names the cycle and leaves out the nodes that depend on it") {
    val graph = Map(1 -> List(2), 2 -> List(5, 3), 3 -> List(4), 4 -> List(2))
    val result = Toposort.sort(1 to 5)(graph.getOrElse(_, Nil))
    assertEquals(
      result,
      Toposort.Failure(
        NonEmptyList.of(1, 2, 3, 4),
        Vector(NonEmptyList.one(5)),
        NonEmptyList.of(2, 3, 4)
      )
    )
    assertEquals(result.toEither.leftMap(_.showCycle), Left("2 -> 3 -> 4 -> 2"))
  }

  test("a cycle can go through nodes that are not being sorted") {
    val graph = Map(1 -> List(2), 2 -> List(3), 3 -> List(2))
    assertEquals(
      Toposort.sort(List(1))(graph.getOrElse(_, Nil)),
      Toposort.Failure(NonEmptyList.one(1), Vector.empty, NonEmptyList.of(2, 3))
    )
  }

  test("a node that depends on itself is a cycle") {
    val one = NonEmptyList.one(1)
    val result = Toposort.sort(List(1))(List(_))
    assertEquals(result, Toposort.Failure(one, Vector.empty, one))
    assertEquals(result.toEither.leftMap(_.showCycle), Left("1 -> 1"))
  }

  test("we return the least node with a loop") {
    assertEquals(
      Toposort.sort(List(1, 2))(Function.const(List(1, 2))),
      Toposort.Failure(
        NonEmptyList.of(1, 2),
        Vector.empty,
        NonEmptyList.one(1)
      )
    )
    assertEquals(
      Toposort.sort(List("bb", "aa"))(
        Function.const(List("aa", "bb"))
      ),
      Toposort.Failure(NonEmptyList.of("aa", "bb"), Vector.empty, NonEmptyList.one("aa"))
    )
  }
}
