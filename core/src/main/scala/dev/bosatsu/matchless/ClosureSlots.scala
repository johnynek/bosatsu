package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import cats.implicits._
import dev.bosatsu.Identifier.Bindable

/** Rewrites closure slots at a lambda boundary. Static substitution happens
  * before simplifying the body. Dynamic slot compaction happens afterwards.
  *
  * For example, `inlineStaticCaptures` in SimplifyKnownConditions can resolve
  * `foo` in `[a foo b]` to `42` in the enclosing scope. Given `[a 42 b]`,
  * `fromAtoms` keeps `[a b]` and rewrites the body
  * `(if (int/= slot-1 42) slot-2 slot-0)` to
  * `(if (int/= 42 42) slot-1 slot-0)`.
  *
  * SimplifyKnownConditions can now fold the branch to `slot-1`.
  * Only `b` is still used, so `compactDynamicSlots` drops `a` and rewrites
  * the body to `slot-0`.
  */
private[matchless] object ClosureSlots {
  /** When inlining a call, replace the callee's slots with references from
    * the caller. ApplyArgs has already made the binders safe for substitution.
    */
  def substitute[A](slots: Vector[Capture], body: Expr[A]): Expr[A] =
    if (slots.isEmpty) body else rewrite(slots, body).value

  /** Each input capture corresponds to one slot in the original body.
    * Lambda.withCaptures supplies the initial atoms. SimplifyKnownConditions
    * calls this again when it resolves a capture to a literal or global.
    */
  def fromAtoms[A](
      captures: List[Atom[A]],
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
      captures: List[Atom[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Eval[Lambda[A]] = {
    val dynamicCaptures = captures.collect { case c: Capture => c }
    if (dynamicCaptures.length == captures.length)
      Eval.now(Lambda(dynamicCaptures, recursiveName, args, body))
    else {
      // Index by the original slot. Only dynamic captures consume a new slot.
      var next = 0
      val replacements = captures.iterator.map {
        case v: StaticAtom[A] => v
        case _: Capture =>
          val slot = ClosureSlot(next)
          next += 1
          slot
      }.toVector
      // The EDN reader also builds open fragments. Preserve an unbound
      // index there. Applying a lambda still requires every slot to exist.
      def lookup(i: Int): Atom[A] = replacements.lift(i).getOrElse(ClosureSlot(i))
      rewrite(lookup, body).map(Lambda(dynamicCaptures, recursiveName, args, _))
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

    def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] =
      e match {
        case slot: ClosureSlot => Eval.now(capture(slot))
        case ge: GetEnumElement[A] =>
          Eval.defer(cheap(ge.arg)).map(arg => ge.copy(arg = arg))
        case gs: GetStructElement[A] =>
          Eval.defer(cheap(gs.arg)).map(arg => gs.copy(arg = arg))
        case _: Atom[A] | LocalAnonMut(_) => Eval.now(e)
      }

    def expr(e: Expr[A]): Eval[Expr[A]] = Eval.defer {
      e match {
        case value: CheapExpr[A] => cheap(value)
        case fn @ Lambda(captures, rec, args, inner) =>
          // Only the captures use the parent's indices. If any become
          // static, rebuild the child's own slot mapping for its body.
          if (captures.isEmpty) Eval.now(fn)
          else buildWithStaticSubstitution(captures.map(capture), rec, args, inner)
        case App(fn, args) =>
          // Reducing here could introduce a binder that shadows a caller
          // argument before betaInline substitutes it.
          (expr(fn), args.traverse(expr)).mapN(App(_, _))
        case Let(arg, value, in) =>
          (expr(value), expr(in)).mapN(Let(arg, _, _))
        case LetMut(name, in) => expr(in).map(LetMut(name, _))
        case If(cond, yes, no) =>
          (bool(cond), expr(yes), expr(no)).mapN(If(_, _, _))
        case SwitchVariant(on, fam, cases, default) =>
          val arms = cases.traverse { case (tag, branch) =>
            expr(branch).map(tag -> _)
          }
          (cheap(on), arms, default.traverse(expr)).mapN(SwitchVariant(_, fam, _, _))
        case Always(cond, next) => (bool(cond), expr(next)).mapN(Always(_, _))
        case WhileExpr(cond, effect, result) =>
          (bool(cond), expr(effect)).mapN(WhileExpr(_, _, result))
        case v: StringSlice[A] => v.traverseInputs(cheap)
        case PrevNat(of) => expr(of).map(PrevNat(_))
        case _: ConsExpr => Eval.now(e)
      }
    }

    def bool(b: BoolExpr[A]): Eval[BoolExpr[A]] = Eval.defer {
      b match {
        case Compare(domain, left, rel, right) =>
          (cheap(left), cheap(right)).mapN(Compare(domain, _, rel, _))
        case EqualsNat(arg, nat) => cheap(arg).map(EqualsNat(_, nat))
        case And(left, right)    => (bool(left), bool(right)).mapN(And(_, _))
        case CheckVariantSet(arg, expect, size, fam) =>
          cheap(arg).map(CheckVariantSet(_, expect, size, fam))
        case v: StringTest[A] => v.traverseInputs(cheap)
        case SetMut(target, value) => expr(value).map(SetMut(target, _))
        case LetBool(arg, value, in) =>
          (expr(value), bool(in)).mapN(LetBool(arg, _, _))
        case LetMutBool(name, in) => bool(in).map(LetMutBool(name, _))
        case TrueConst            => Eval.now(TrueConst)
      }
    }

    expr(body)
  }
}
