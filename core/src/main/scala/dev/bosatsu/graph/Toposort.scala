package dev.bosatsu.graph

import cats.{Eval, Functor, Show}
import cats.data.NonEmptyList
import cats.syntax.show.*
import scala.collection.immutable.SortedMap
import scala.collection.mutable

object Toposort {

  /** A result is the subdag in layers, as well as a set of loopNodes (a sorted
    * list of nodes that don't form a dag)
    */
  sealed abstract class Result[A] {
    // these are the nodes which depend on a cyclic subgraph
    def loopNodes: List[A]
    // This returns the dag portion of the graph
    def layers: Vector[NonEmptyList[A]]
    // if this is success, return Some with the layers
    def toSuccess: Option[Vector[NonEmptyList[A]]] =
      toEither.toOption

    // the layers of a complete sort, or the failure and its cycle
    def toEither: Either[Failure[A], Vector[NonEmptyList[A]]] =
      this match {
        case Success(res)        => Right(res)
        case failure: Failure[A] => Left(failure)
      }

    // true if each layer has exactly one item in it
    def layersAreTotalOrder: Boolean =
      layers.forall(_.tail.isEmpty)

    def isSuccess: Boolean =
      this match {
        case Success(_)       => true
        case Failure(_, _, _) => false
      }

    def isFailure: Boolean = !isSuccess
  }

  object Result {
    implicit val resultFunctor: Functor[Result] =
      new Functor[Result] {
        def map[A, B](fa: Result[A])(f: A => B): Result[B] =
          fa match {
            case Success(layers) =>
              Success(Functor[Vector].compose[NonEmptyList].map(layers)(f))
            case Failure(blocked, layers, cycle) =>
              Failure(
                blocked.map(f),
                Functor[Vector].compose[NonEmptyList].map(layers)(f),
                cycle.map(f)
              )
          }
      }
  }

  final case class Success[A](
      layers: Vector[NonEmptyList[A]]
  ) extends Result[A] {
    def loopNodes = List.empty[A]
  }

  /** `blocked` holds the nodes on a cycle and the nodes that depend on one.
    * `cycle` is one cycle that blocks them: each node depends on the next, and
    * the last depends on the first. It leaves out the dependents.
    */
  final case class Failure[A](
      blocked: NonEmptyList[A],
      layers: Vector[NonEmptyList[A]],
      cycle: NonEmptyList[A]
  ) extends Result[A] {
    def loopNodes: List[A] = blocked.toList

    // the cycle as a closed path, such as a -> b -> a
    def showCycle(using Show[A]): String =
      (cycle.toList :+ cycle.head).map(_.show).mkString(" -> ")
  }

  /** Every node that a cycle blocks has an edge in `blockedOn` to another such
    * node, so following those edges from any of them must repeat a node. The
    * path between the repeats is a cycle.
    */
  private def findCycle[A: Ordering](
      start: A,
      blockedOn: SortedMap[A, A]
  ): NonEmptyList[A] = {
    val positions = mutable.TreeMap.empty[A, Int]
    val path = mutable.ArrayBuffer.empty[A]
    var node = start
    while (!positions.contains(node)) {
      positions.update(node, path.size)
      path += node
      node = blockedOn(node)
    }
    NonEmptyList(node, path.iterator.drop(positions(node) + 1).toList)
  }

  /** Build a deterministic topological sort of a graph. The items in the
    * position i depend only on things at position i-1 or less.
    *
    * return a result which tells us the layers of the dag, and the non-dag
    * nodes
    */
  def sort[A: Ordering](n: Iterable[A])(fn: A => List[A]): Result[A] =
    if (n.isEmpty) Success(Vector.empty)
    else {
      // A pending node has no depth. Encountering it again marks the cycle
      // and its dependents. Eval trampolines arbitrarily long dependency paths.
      var depths = SortedMap.empty[A, Option[Int]]
      // For each node without a depth, the dependency that had none.
      var blockedOn = SortedMap.empty[A, A]
      def depth(node: A): Eval[Option[Int]] = Eval.defer {
        depths.get(node) match {
          case Some(cached) => Eval.now(cached)
          case None =>
            depths = depths.updated(node, None)
            def children(todo: List[A], level: Int): Eval[Option[Int]] =
              todo match {
                case Nil => Eval.now(Some(level))
                case child :: rest =>
                  depth(child).flatMap {
                    case None =>
                      blockedOn = blockedOn.updated(node, child)
                      Eval.now(None)
                    case Some(d) => children(rest, level.max(d + 1))
                  }
              }
            children(fn(node), 0).map { result =>
              depths = depths.updated(node, result)
              result
            }
        }
      }
      val res = n.toList
        // go through in a deterministic order
        .sorted
        .map { n =>
          depth(n).value match {
            case None    => Left(n)
            case Some(d) => Right((d, n))
          }
        }

      val layerCount = res.iterator.collect { case Right((depth, _)) => depth + 1 }.maxOption.getOrElse(0)
      val layers = Array.fill(layerCount)(List.newBuilder[A])
      val blocked = List.newBuilder[A]
      res.foreach {
        case Right((idx, node)) => layers(idx) += node
        case Left(node)         => blocked += node
      }
      // Each layer and the blocked list retain the sorted input order.
      val good = layers.iterator.map(b => NonEmptyList.fromListUnsafe(b.result())).toVector
      NonEmptyList.fromList(blocked.result()) match {
        case Some(nodes) => Failure(nodes, good, findCycle(nodes.head, blockedOn))
        case None        => Success(good)
      }
    }
}
