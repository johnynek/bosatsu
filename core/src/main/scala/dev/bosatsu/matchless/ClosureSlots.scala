package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable

/** Rewrites closure slots at a lambda boundary. Static substitution happens
  * before simplifying the body. Dynamic slot compaction happens afterwards.
  *
  * For example, `inlineStaticCaptures` in SimplifyKnownConditions can resolve
  * `foo` in `[a foo b]` to `42` in the enclosing scope. Given `[a 42 b]`,
  * `fromSlotValues` keeps `[a b]` and rewrites the body
  * `(if (int/= slot-1 42) slot-2 slot-0)` to
  * `(if (int/= 42 42) slot-1 slot-0)`.
  *
  * SimplifyKnownConditions can now fold the branch to `slot-1`.
  * Only `b` is still used, so `compactDynamicSlots` drops `a` and rewrites
  * the body to `slot-0`.
  *
  * A capture can also resolve to a closed value, such as `(fn [x] (f x 1))`
  * for `foo`. That is not a CheapExpr, so it cannot replace the slot in a
  * comparison. `fromSlotValues` binds it once at the top of the body, to a
  * local that no other binder in the body uses, and reads that local:
  * `(let [%3 (fn [x] (f x 1))] (slot-1 (%3 slot-0)))`. The known-value pass
  * then treats `%3` as it treats any local bound to a lambda.
  */
private[matchless] object ClosureSlots {
  /** When inlining a call, replace the callee's slots with references from
    * the caller. ApplyArgs has already made the binders safe for substitution.
    */
  def substitute[A](slots: Vector[Capture], body: Expr[A]): Expr[A] =
    if (slots.isEmpty) body else rewrite(slots, body).value

  /** Each input value corresponds to one slot in the original body.
    * Lambda.withCaptures supplies the initial atoms. SimplifyKnownConditions
    * calls this again when it resolves a capture to a literal, a global or
    * a closed value. Only the captures stay in the closure.
    */
  def fromSlotValues[A](
      captures: List[SlotValue[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Lambda[A] =
    buildWithStaticSubstitution(captures, recursiveName, args, body).value

  /** Remove unused or duplicate dynamic captures after simplifying the body.
    * `buildWithStaticSubstitution` has already replaced static atoms in the
    * body, so this rewrite only renumbers slots. Any work to create the
    * captured values is already bound outside the lambda.
    */
  def compactDynamicSlots[A](fn: Lambda[A]): Lambda[A] = {
    val count = fn.captures.length
    if (count == 0) fn
    else {
      val used = ExprTraversal.usedSlots(fn.body, count)
      val live =
        if (used.size == count) fn.captures
        else fn.captures.zipWithIndex.collect {
          case (value, i) if used(i) => value
        }
      val kept = live.distinct
      if (kept.length == count) fn
      else if (kept.isEmpty) fn.copy(captures = Nil)
      else {
        val indices = kept.zipWithIndex.toMap
        val slots = fn.captures.toVector
        def lookup(i: Int): ClosureSlot =
          ClosureSlot(slots.lift(i).flatMap(indices.get).getOrElse(i))
        fn.copy(captures = kept, body = rewrite(lookup, fn.body).value)
      }
    }
  }

  private def buildWithStaticSubstitution[A](
      captures: List[SlotValue[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Eval[Lambda[A]] = {
    val dynamicCaptures = captures.collect { case c: Capture => c }
    if (dynamicCaptures.length == captures.length)
      Eval.now(Lambda(dynamicCaptures, recursiveName, args, body))
    else {
      // A closed value is read through a local bound around the whole body.
      // No binder in the body may shadow that local before a read of the
      // slot, so its id is above every anonymous id in the body. Mutable
      // ids count too: C declares both kinds in one namespace. Only a body
      // that receives a closed value pays for these traversals.
      lazy val freshId = RefreshAnonBinders.freshIds(
        body,
        (RefreshAnonBinders.maxLocalAnonId(body) max
          RefreshAnonBinders.maxLocalAnonMutId(body)) + 1L
      )
      val closedValues = List.newBuilder[(LocalAnon, Expr[A])]
      // Index by the original slot. Only dynamic captures consume a new slot.
      var next = 0
      val replacements = captures.iterator.map[Atom[A]] {
        case v: StaticAtom[A] => v
        case _: Capture =>
          val slot = ClosureSlot(next)
          next += 1
          slot
        case ClosedValue(value) =>
          val local = LocalAnon(freshId())
          closedValues += ((local, value))
          local
      }.toVector
      // The EDN reader also builds open fragments. Preserve an unbound
      // index there. Applying a lambda still requires every slot to exist.
      def lookup(i: Int): Atom[A] = replacements.lift(i).getOrElse(ClosureSlot(i))
      // A closed value has no free local and no effect, so it is the same
      // value on every call of the closure as it was at creation. A nested
      // closure that captured the slot now captures the local, which is in
      // scope wherever the body creates that closure.
      rewrite(lookup, body).map { rewritten =>
        Lambda(
          dynamicCaptures,
          recursiveName,
          args,
          Let.bindAnons(closedValues.result(), rewritten)
        )
      }
    }
  }

  // EDN can contain deep spines of lets, predicates or forwarded captures.
  // Keep the entire rewrite, including transitions between lambdas, on Eval.
  private def rewrite[A](lookup: Int => Atom[A], body: Expr[A]): Eval[Expr[A]] = {
    def capture(c: Capture): Atom[A] =
      c match {
        case ClosureSlot(i) => lookup(i)
        case _              => c
      }

    val substitution = new ExprTraversal.Rewrite[A] {
      override protected def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = e match {
        case slot: ClosureSlot => Eval.now(capture(slot))
        case _                 => super.cheap(e)
      }

      override protected def lambda(fn: Lambda[A]): Eval[Lambda[A]] =
        // Only the captures use the parent's indices. If any become
        // static, rebuild the child's own slot mapping for its body.
        if (fn.captures.isEmpty) Eval.now(fn)
        else
          buildWithStaticSubstitution(
            fn.captures.map(capture), fn.recursiveName, fn.args, fn.body
          )
    }

    substitution.expr(body)
  }
}
