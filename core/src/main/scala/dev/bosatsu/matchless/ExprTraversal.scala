package dev.bosatsu.matchless

import cats.Eval
import cats.syntax.all.*
import dev.bosatsu.Identifier.Bindable

object ExprTraversal {
  /** Stack-safe pre-order fold over expressions and boolean expressions.
    * This structural walk visits mutable binders and assignment targets as
    * well as reads, including shadowed names. Immutable binders are available
    * on the enclosing nodes. The traversal order need not match evaluation.
    */
  def foldNodes[A, B](expr: ExprOrBool[A], initial: B)(
      step: (B, ExprOrBool[A]) => B
  ): B =
    foldNodesWhile(expr, initial)(_ => true)(step)

  /** As `foldNodes`, but it visits no further node once `more` does not hold
    * of the value so far.
    */
  def foldNodesWhile[A, B](expr: ExprOrBool[A], initial: B)(
      more: B => Boolean
  )(
      step: (B, ExprOrBool[A]) => B
  ): B =
    walk(expr, initial, Walk.Structure)(more)(step)

  // A structural fold counts every mention of a cell. A value walk only
  // visits reads, including the result of a while. When checking effects of
  // evaluation, closure creation evaluates captures and defers the body.
  private enum Walk derives CanEqual {
    case Structure, Values, Evaluation, Scope
  }

  /** Visit binders and everything in their enclosing scope, including
    * right-hand sides, captures and write targets. The caller visits the
    * bodies separately with the corresponding bindings in scope.
    */
  private[matchless] def foreachInScope[A](root: ExprOrBool[A])(
      visit: ExprOrBool[A] => Unit
  ): Unit =
    walk(root, (), Walk.Scope)(_ => true)((_, node) => visit(node))

  /** Search for a value read, skipping mutable binders and destinations.
    * Always visit captures. Enter nested lambda bodies only when requested.
    */
  def existsValue[A](expr: ExprOrBool[A], enterBodies: Boolean)(
      test: ExprOrBool[A] => Boolean
  ): Boolean = {
    val mode = if (enterBodies) Walk.Values else Walk.Evaluation
    walk(expr, false, mode)(found => !found)((_, node) => test(node))
  }

  /** Fold over all value reads, including captures and deferred bodies.
    * Mutable declarations and write targets do not count as reads.
    */
  private[matchless] def foldValues[A, B](expr: ExprOrBool[A], initial: B)(
      step: (B, ExprOrBool[A]) => B
  ): B =
    walk(expr, initial, Walk.Values)(_ => true)(step)

  /** Indices of the enclosing lambda's first count slots read by body.
    * A nested lambda reads outer slots in its captures, then uses its own
    * slot numbering in its body.
    */
  def usedSlots[A](body: Expr[A], count: Int): Set[Int] =
    walk(body, Set.empty[Int], Walk.Evaluation)(_.size < count) {
      case (used, ClosureSlot(i)) if i >= 0 && i < count => used + i
      case (used, _) => used
    }

  /** How many times evaluating expr reads `of`, where creating a closure
    * that captures it is one read. Counting stops once the result is above
    * limit. A binder inside expr that shadows a local is not tracked, so
    * the count of a local can be too high and is never too low.
    */
  def countReads[A](expr: ExprOrBool[A], of: Capture, limit: Int): Int =
    walk(expr, 0, Walk.Evaluation)(_ <= limit) { (count, node) =>
      (node, of) match {
        case (Local(x), Local(y)) if x == y             => count + 1
        case (LocalAnon(x), LocalAnon(y)) if x == y     => count + 1
        case (ClosureSlot(x), ClosureSlot(y)) if x == y => count + 1
        case _                                          => count
      }
    }

  /** The calls that a closure body makes of the function in one of its
    * slots, if calling it is all that the body does with the slot.
    *
    * @return
    *   None if body reads the slot in any place that is not the function
    *   of a call: as an argument, as a result, as the value of a let, or
    *   in the captures of a nested closure. Otherwise the number of
    *   arguments of each call, one entry for each call. A nested closure
    *   body has its own slots and is not entered, and nothing in body can
    *   shadow a slot, so every read is seen.
    */
  def directCalls[A](body: ExprOrBool[A], slot: ClosureSlot): Option[List[Int]] = {
    // The walk visits a call and then its function before anything else.
    // So the reads and the calls are equal in number after each such pair,
    // and a read that is not the function of a call leaves one read more
    // from then on. The walk can stop there.
    val (reads, arities) =
      walk(body, (0, List.empty[Int]), Walk.Evaluation) { case (reads, arities) =>
        reads <= arities.length
      } {
        case ((reads, arities), App(ClosureSlot(slot.idx), args)) =>
          (reads, args.length :: arities)
        case ((reads, arities), ClosureSlot(slot.idx)) => (reads + 1, arities)
        case (acc, _)                                  => acc
      }
    Option.when(reads == arities.length)(arities)
  }

  private def walk[A, B](expr: ExprOrBool[A], initial: B, mode: Walk)(
      more: B => Boolean
  )(
      step: (B, ExprOrBool[A]) => B
  ): B = {
    val scoped = mode == Walk.Scope
    val targets = scoped || mode == Walk.Structure
    @annotation.tailrec
    def loop(todo: List[ExprOrBool[A]], previous: B): B =
      todo match {
        case head :: tail if more(previous) =>
          val acc = step(previous, head)
          head match {
            case Lambda(captures, _, _, body) =>
              val rest = captures ::: tail
              loop(if (scoped || mode == Walk.Evaluation) rest else body :: rest, acc)
            case WhileExpr(cond, effectExpr, result) =>
              loop(cond :: effectExpr :: result :: tail, acc)
            case App(fn, args) =>
              loop(fn :: args.toList ::: tail, acc)
            case Let(_, value, in) =>
              loop(if (scoped) value :: tail else value :: in :: tail, acc)
            case LetMut(name, in) =>
              if (scoped) loop(tail, acc)
              else loop(if (targets) name :: in :: tail else in :: tail, acc)
            case If(cond, thenExpr, elseExpr) =>
              loop(cond :: thenExpr :: elseExpr :: tail, acc)
            case SwitchVariant(on, _, cases, default) =>
              loop(on :: default.toList ::: cases.toList.map(_._2) ::: tail, acc)
            case Always(cond, thenExpr) =>
              loop(cond :: thenExpr :: tail, acc)
            case s: StringSlice[A] => loop(s.inputs ::: tail, acc)
            case s: StringTest[A] =>
              val rest = if (targets) s.outputs ::: tail else tail
              loop(s.inputs ::: rest, acc)
            case PrevNat(of) =>
              loop(of :: tail, acc)
            case GetEnumElement(arg, _, _, _, _) =>
              loop(arg :: tail, acc)
            case GetStructElement(arg, _, _) =>
              loop(arg :: tail, acc)
            case Compare(_, left, _, right) =>
              loop(left :: right :: tail, acc)
            case EqualsNat(arg, _) =>
              loop(arg :: tail, acc)
            case And(left, right) =>
              loop(left :: right :: tail, acc)
            case CheckVariantSet(arg, _, _, _) =>
              loop(arg :: tail, acc)
            case SetMut(target, value) =>
              loop(if (targets) target :: value :: tail else value :: tail, acc)
            case LetBool(_, value, in) =>
              loop(if (scoped) value :: tail else value :: in :: tail, acc)
            case LetMutBool(name, in) =>
              if (scoped) loop(tail, acc)
              else loop(if (targets) name :: in :: tail else in :: tail, acc)
            case Local(_) | Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) |
                LocalAnonMut(_) | Literal(_) | _: CursorZero.type | MakeEnum(_, _, _) |
                MakeStruct(_) | _: SuccNat.type | _: ZeroNat.type |
                _: TrueConst.type =>
              loop(tail, acc)
          }
        case _ => previous
      }

    loop(expr :: Nil, initial)
  }

  /** All immutable anonymous IDs bound or referenced in `expr`. */
  def allLocalAnonIds[A](expr: Expr[A]): Set[Long] =
    foldNodes(expr, Set.empty[Long]) {
      case (acc, LocalAnon(id))               => acc + id
      case (acc, Let(Left(name), _, _))       => acc + name.ident
      case (acc, LetBool(Left(name), _, _))   => acc + name.ident
      case (acc, _)                           => acc
    }

  /** All mutable anonymous IDs bound or referenced in `expr`. */
  def allLocalAnonMutIds[A](expr: Expr[A]): Set[Long] =
    foldNodes(expr, Set.empty[Long]) {
      case (acc, LocalAnonMut(id)) => acc + id
      case (acc, _)                => acc
    }

  /** Stack-safe structural rewrite. Keep applications and bindings intact by
    * default: reducing them during substitution could introduce shadowing.
    */
  private[matchless] abstract class Rewrite[A] {
    protected def lambda(fn: Lambda[A]): Eval[Lambda[A]] =
      expr(fn.body).map(body => fn.copy(body = body))

    protected def let(
        name: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: Expr[A]
    ): Expr[A] = Let(name, value, in)

    protected def letBool(
        name: Either[LocalAnon, Bindable],
        value: Expr[A],
        in: BoolExpr[A]
    ): BoolExpr[A] = LetBool(name, value, in)

    protected def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] =
      e match {
        case ge: GetEnumElement[A] =>
          Eval.defer(cheap(ge.arg)).map(arg => ge.copy(arg = arg))
        case gs: GetStructElement[A] =>
          Eval.defer(cheap(gs.arg)).map(arg => gs.copy(arg = arg))
        case _: Atom[A] | LocalAnonMut(_) => Eval.now(e)
      }

    final def expr(e: Expr[A]): Eval[Expr[A]] = Eval.defer(exprStep(e))

    protected def exprStep(e: Expr[A]): Eval[Expr[A]] =
      e match {
        case value: CheapExpr[A] => cheap(value)
        case fn: Lambda[A] => lambda(fn)
        case App(fn, args) =>
          (expr(fn), args.traverse(expr)).mapN(App(_, _))
        case Let(arg, value, in) =>
          (expr(value), expr(in)).mapN(let(arg, _, _))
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

    final def bool(b: BoolExpr[A]): Eval[BoolExpr[A]] = Eval.defer(boolStep(b))

    protected def boolStep(b: BoolExpr[A]): Eval[BoolExpr[A]] =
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
          (expr(value), bool(in)).mapN(letBool(arg, _, _))
        case LetMutBool(name, in) => bool(in).map(LetMutBool(name, _))
        case TrueConst            => Eval.now(TrueConst)
      }
  }
}
