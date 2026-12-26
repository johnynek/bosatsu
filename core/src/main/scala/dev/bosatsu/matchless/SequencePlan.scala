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

  def build[P, G, A](first: G, rest: List[P])(
      split: P => Either[G, A]
  ): Option[SequencePlan[G, A]] = {
    var glob = first
    var items = List.empty[A]
    val segments = List.newBuilder[Segment[G, A]]
    def emit(): Unit = {
      segments += Segment(glob, NonEmptyList.fromListUnsafe(items.reverse))
      items = Nil
    }
    rest.foreach { part =>
      split(part) match {
        case Right(a) => items = a :: items
        case Left(g) =>
          emit()
          glob = g
      }
    }
    val trailing =
      if (items.isEmpty) Some(glob)
      else {
        emit()
        None
      }
    NonEmptyList.fromList(segments.result()).map(SequencePlan(_, trailing))
  }
}
