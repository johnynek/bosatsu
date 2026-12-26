package dev.bosatsu.matchless

import cats.data.NonEmptyList

/** An unguarded search after consuming its anchored prefix. Earlier runs
  * commit to their first match. Only the last run can be end-anchored.
  */
private[matchless] final case class SequencePlan[G, A](
    segments: NonEmptyList[SequencePlan.Segment[G, A]],
    trailingGlob: Option[G]
) {
  /** Find each interior run once, in order. The anchored run has only one
    * possible position. A string can test it up front, a list visits it last.
    */
  def runs: (List[SequencePlan.Segment[G, A]], Option[SequencePlan.Segment[G, A]]) =
    if (trailingGlob.isDefined) (segments.toList, None)
    else (segments.init, Some(segments.last))
}

private[matchless] object SequencePlan {
  final case class Segment[G, A](glob: G, items: NonEmptyList[A])

  // The first item proves that there is a run. Each subsequent glob
  // either starts another run or remains the trailing capture.
  def build[P, G, A](first: G, item: A, rest: List[P])(
      split: P => Either[G, A]
  ): SequencePlan[G, A] = {
    var current = Segment(first, NonEmptyList.one(item))
    var done = List.empty[Segment[G, A]]
    var pending = Option.empty[G]
    rest.foreach { part =>
      split(part) match {
        case Left(g) =>
          require(pending.isEmpty, "adjacent globs in sequence pattern")
          pending = Some(g)
        case Right(a) =>
          pending match {
            case None =>
              current = Segment(current.glob, a :: current.items)
            case Some(g) =>
              done = current :: done
              current = Segment(g, NonEmptyList.one(a))
              pending = None
          }
      }
    }
    val runs = NonEmptyList(current, done).reverse.map { run =>
      Segment(run.glob, run.items.reverse)
    }
    SequencePlan(runs, pending)
  }
}
