package dev.bosatsu.graph

import cats.{Eval, Functor}
import cats.data.NonEmptyList
import scala.collection.immutable.{SortedMap, SortedSet}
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
      this match {
        case Success(res)  => Some(res)
        case Failure(_, _) => None
      }

    // true if each layer has exactly one item in it
    def layersAreTotalOrder: Boolean =
      layers.forall(_.tail.isEmpty)

    def isSuccess: Boolean =
      this match {
        case Success(_)    => true
        case Failure(_, _) => false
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
            case Failure(loopNodes, layers) =>
              Failure(
                loopNodes.map(f),
                Functor[Vector].compose[NonEmptyList].map(layers)(f)
              )
          }
      }
  }

  final case class Success[A](
      layers: Vector[NonEmptyList[A]]
  ) extends Result[A] {
    def loopNodes = List.empty[A]
  }

  final case class Failure[A](
      loopNodes: List[A],
      layers: Vector[NonEmptyList[A]]
  ) extends Result[A] {
    /** For a closed scheduling graph, every blocked node depends on another
      * blocked node. Following one such edge until it repeats yields an actual
      * cycle without enumerating paths or including dependents in the error.
      */
    def cycleWitness(deps: A => List[A])(using Ordering[A]): NonEmptyList[A] = {
      val blocked = SortedSet.from(loopNodes)
      val positions = mutable.TreeMap.empty[A, Int]
      val path = mutable.ArrayBuffer.empty[A]
      var node = loopNodes.head
      while (!positions.contains(node)) {
        positions.update(node, path.size)
        path += node
        node = deps(node).find(blocked.contains).get
      }
      NonEmptyList(node, path.iterator.drop(positions(node) + 1).toList)
    }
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
                    case None    => Eval.now(None)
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

      // we use a var to avoid traversing twice in the common case of good
      // dags
      var bad = false
      val goodRes = {
        val goodIt = res.iterator.collect { case Right((d, _)) => d }
        if (!goodIt.hasNext) {
          // we have to be bad if we aren't good
          bad = true
          Vector.empty
        } else {
          val len = goodIt.max + 1
          val ary = Array.fill(len)(List.newBuilder[A])
          res.foreach {
            case Right((idx, a)) => ary(idx) += a
            case Left(_)         => bad = true
          }

          // the items are already sorted since we added them in sorted order
          ary.iterator.map { bldr =>
            // We know each layer must have at least 1 item
            NonEmptyList.fromListUnsafe(bldr.result())
          }.toVector
        }
      }
      if (bad) Failure(res.collect { case Left(n) => n }, goodRes)
      else Success(goodRes)
    }
}
