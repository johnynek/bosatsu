package dev.bosatsu.matchless

/** Assign private cursor cells to dense slots in a straight-line predicate.
  * Backends choose how to represent a slot, for example a local variable or an
  * index into invocation-local scratch storage.
  */
object CursorBlock {

  /** Only the cells in this map are private at the given step. Other reads and
    * writes use the enclosing scope.
    */
  type Slots = Map[LocalAnonMut, Int]

  enum Step[+A] {
    case Test(test: StringTest[A], slots: Slots)
    case Slice(dest: LocalAnonMut, value: StringSlice[A], slots: Slots)
  }

  /** Allocate slotCount fresh slots per invocation. Execute steps in order,
    * stopping at the first failed test. Earlier writes remain visible.
    */
  final case class Plan[+A](slotCount: Int, steps: List[Step[A]])

  /** Return None when the predicate needs ordinary mutable bindings. */
  def plan[A](root: LetMutBool[A]): Option[Plan[A]] = {
    // A private cell may only be used directly as a cursor. Reject
    // projections, shadowing and any non-cursor use of these cells.
    def simple(e: CheapExpr[A]): Boolean = e match {
      case LocalAnonMut(_) => true
      case _               => !Expr.readsMutable(e)
    }

    // Each pending subtree retains its own lexical environment.
    val steps = List.newBuilder[Step[A]]
    @annotation.tailrec
    def loop(todo: List[(BoolExpr[A], Slots)], size: Int): Option[Plan[A]] =
      todo match {
        case Nil => Some(Plan(size, steps.result()))
        case (LetMutBool(cell, body), slots) :: rest =>
          if (slots.contains(cell)) None
          else loop((body, slots.updated(cell, size)) :: rest, size + 1)
        case (And(left, right), slots) :: rest =>
          loop((left, slots) :: (right, slots) :: rest, size)
        case (StringNext(_, _, _, Some(ch), _), slots) :: _
            if slots.contains(ch) =>
          None
        case (t: StringTest[A], slots) :: rest
            if !Expr.readsMutable(t.str) && t.positions.forall(simple) =>
          steps += Step.Test(t, slots)
          loop(rest, size)
        case (SetMut(m, slice: StringSlice[A]), slots) :: rest
            if !slots.contains(m) && !Expr.readsMutable(
              slice.str
            ) && slice.positions.forall(simple) =>
          steps += Step.Slice(m, slice, slots)
          loop(rest, size)
        case _ => None
      }

    loop(List((root, Map.empty)), 0)
  }
}
