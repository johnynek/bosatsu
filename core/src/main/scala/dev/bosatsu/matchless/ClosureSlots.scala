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
  *
  * A capture that resolves to a lambda with captures, which the body only
  * calls, is bound in the same way (see CalledLambda). What that lambda
  * captured takes new slots after the ones that stay: with `foo` as
  * `(fn [x] {:captures [k]} (f x slot-0))` and the body
  * `(slot-2 (slot-1 slot-0))`, the closure keeps `[a b k]` and its body is
  * `(let [%3 (fn [x] {:captures [slot-2]} (f x slot-0))] (slot-1 (%3 slot-0)))`.
  * The known-value pass reduces the call of `%3`, and the closure never
  * creates that lambda.
  */
private[matchless] object ClosureSlots {
  /** When inlining a call, replace the callee's slots with references from
    * the caller. ApplyArgs has already made the binders safe for substitution.
    */
  def substitute[A](slots: Vector[Capture], body: Expr[A]): Expr[A] =
    if (slots.isEmpty) body else rewrite(slots, body).value

  /** Each input value corresponds to one slot in the original body.
    * Lambda.withCaptures supplies the initial atoms. SimplifyKnownConditions
    * calls this again when it resolves a capture to a literal, a global, a
    * closed value or a lambda that the body only calls. The closure keeps
    * the captures among `captures`, in their order, and then the captures
    * of each CalledLambda. It has as many slots as before, less one for
    * each static atom and closed value, plus one less than its number of
    * captures for each CalledLambda.
    */
  def fromSlotValues[A](
      captures: List[SlotValue[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Lambda[A] =
    buildWithStaticSubstitution(captures, recursiveName, args, body, None).value

  /** Rebuild a closure inside a definition. Any new local must also
    * avoid binders outside this closure, including later siblings.
    */
  def fromSlotValues[A](
      captures: List[SlotValue[A]],
      fn: Lambda[A],
      snapshot: () => LocalAnon
  ): Lambda[A] =
    buildWithStaticSubstitution(
      captures, fn.recursiveName, fn.args, fn.body, Some(snapshot)
    ).value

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
      body: Expr[A],
      allocate: Option[() => LocalAnon]
  ): Eval[Lambda[A]] = {
    val dynamicCaptures = captures.collect { case c: Capture => c }
    if (dynamicCaptures.length == captures.length)
      Eval.now(Lambda(dynamicCaptures, recursiveName, args, body))
    else {
      // Only standalone construction lacks a destination supply. A local
      // in the body must avoid both immutable and mutable anonymous ids.
      // Nested substitutions receive only atoms and never allocate.
      lazy val snapshot = allocate.getOrElse[() => LocalAnon](new Binders.Inlining(body).snapshot)
      val boundValues = List.newBuilder[(LocalAnon, Expr[A])]
      // What the lambdas that move in captured, in the order they are met.
      // The closure stores these after the captures that stay.
      val movedCaptures = List.newBuilder[Capture]
      var nextMoved = dynamicCaptures.length
      // Index by the original slot. Only dynamic captures consume a new slot.
      var next = 0
      val replacements = captures.iterator.map[Atom[A]] {
        case v: StaticAtom[A] => v
        case _: Capture =>
          val slot = ClosureSlot(next)
          next += 1
          slot
        case ClosedValue(value) =>
          val local = snapshot()
          boundValues += ((local, value))
          local
        case CalledLambda(lam) =>
          // The lambda is bound in the body like a closed value, but it is
          // not closed: each of its captures is a reference of the scope
          // that creates this closure. That scope now stores them in new
          // slots of this closure, and the lambda captures those slots.
          // A slot means the same everywhere in the body outside nested
          // closure bodies, so the lambda means the same wherever the body
          // calls the local.
          val local = snapshot()
          val slots = lam.captures.map { capture =>
            movedCaptures += capture
            val slot = ClosureSlot(nextMoved)
            nextMoved += 1
            slot
          }
          boundValues += ((local, lam.copy(captures = slots)))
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
          dynamicCaptures ::: movedCaptures.result(),
          recursiveName,
          args,
          Let.bindAnons(boundValues.result(), rewritten)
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
            fn.captures.map(capture), fn.recursiveName, fn.args, fn.body, None
          )
    }

    substitution.expr(body)
  }
}
