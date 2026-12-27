package dev.bosatsu.matchless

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
    case Structure, Values, Evaluation
  }

  /** Search for a value read, skipping mutable binders and destinations.
    * Always visit captures. Enter nested lambda bodies only when requested.
    */
  def existsValue[A](expr: ExprOrBool[A], enterBodies: Boolean)(
      test: ExprOrBool[A] => Boolean
  ): Boolean = {
    val mode = if (enterBodies) Walk.Values else Walk.Evaluation
    walk(expr, false, mode)(found => !found)((_, node) => test(node))
  }

  /** Indices of the enclosing lambda's first count slots read by body.
    * A nested lambda reads outer slots in its captures, then uses its own
    * slot numbering in its body.
    */
  def usedSlots[A](body: Expr[A], count: Int): Set[Int] =
    walk(body, Set.empty[Int], Walk.Evaluation)(_.size < count) {
      case (used, ClosureSlot(i)) if i >= 0 && i < count => used + i
      case (used, _) => used
    }

  private def walk[A, B](expr: ExprOrBool[A], initial: B, mode: Walk)(
      more: B => Boolean
  )(
      step: (B, ExprOrBool[A]) => B
  ): B = {
    @annotation.tailrec
    def loop(todo: List[ExprOrBool[A]], previous: B): B =
      todo match {
        case head :: tail if more(previous) =>
          val acc = step(previous, head)
          head match {
            case Lambda(captures, _, _, body) =>
              val rest = captures ::: tail
              loop(if (mode == Walk.Evaluation) rest else body :: rest, acc)
            case WhileExpr(cond, effectExpr, result) =>
              loop(cond :: effectExpr :: result :: tail, acc)
            case App(fn, args) =>
              loop(fn :: args.toList ::: tail, acc)
            case Let(_, value, in) =>
              loop(value :: in :: tail, acc)
            case LetMut(name, in) =>
              loop(if (mode == Walk.Structure) name :: in :: tail else in :: tail, acc)
            case If(cond, thenExpr, elseExpr) =>
              loop(cond :: thenExpr :: elseExpr :: tail, acc)
            case SwitchVariant(on, _, cases, default) =>
              loop(on :: default.toList ::: cases.toList.map(_._2) ::: tail, acc)
            case Always(cond, thenExpr) =>
              loop(cond :: thenExpr :: tail, acc)
            case s: StringSlice[A] => loop(s.inputs ::: tail, acc)
            case s: StringTest[A] =>
              val rest = if (mode == Walk.Structure) s.outputs ::: tail else tail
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
              loop(if (mode == Walk.Structure) target :: value :: tail else value :: tail, acc)
            case LetBool(_, value, in) =>
              loop(value :: in :: tail, acc)
            case LetMutBool(name, in) =>
              loop(if (mode == Walk.Structure) name :: in :: tail else in :: tail, acc)
            case Local(_) | Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) |
                LocalAnonMut(_) | Literal(_) | LitInt64(_) | _: CursorZero.type | MakeEnum(_, _, _) |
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
}
