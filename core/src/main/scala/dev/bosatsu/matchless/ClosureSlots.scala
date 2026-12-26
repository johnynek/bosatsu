package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import cats.implicits._
import dev.bosatsu.Identifier.Bindable

/** Substitution at a lambda boundary. Applying a lambda replaces its slots
  * with operands from the calling scope. Building a lambda replaces static
  * slots with their values and compacts the remaining slot indices.
  */
private[matchless] object ClosureSlots {
  def substitute[A](slots: Vector[Capture], body: Expr[A]): Expr[A] =
    if (slots.isEmpty) body else rewrite(slots, body).value

  def fromAtoms[A](
      values: List[Atom[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Lambda[A] =
    build(values, recursiveName, args, body).value

  // Folding a branch can remove the last use of a dynamic slot.
  // Inlining can also make two slots refer to the same immutable local.
  // Any work to create these values is already bound outside the lambda.
  def compact[A](fn: Lambda[A]): Lambda[A] = {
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
        def lookup(i: Int): Capture =
          ClosureSlot(slots.lift(i).flatMap(indices.get).getOrElse(i))
        fn.copy(captures = kept, body = rewrite(lookup, fn.body).value)
      }
    }
  }

  private def build[A](
      values: List[Atom[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Eval[Lambda[A]] = {
    val captures = values.collect { case c: Capture => c }
    if (captures.length == values.length)
      Eval.now(Lambda(captures, recursiveName, args, body))
    else {
      var next = 0
      val slots = values.iterator.map {
        case v: StaticAtom[A] => v
        case _: Capture =>
          val slot = ClosureSlot(next)
          next += 1
          slot
      }.toVector
      // The EDN reader also builds open fragments. Preserve an unbound
      // index there. Applying a lambda still requires every slot to exist.
      def lookup(i: Int): Atom[A] = slots.lift(i).getOrElse(ClosureSlot(i))
      rewrite(lookup, body).map(Lambda(captures, recursiveName, args, _))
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
          // static, build remaps the child's separate slot namespace.
          if (captures.isEmpty) Eval.now(fn)
          else build(captures.map(capture), rec, args, inner)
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
