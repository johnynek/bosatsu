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
  ): B = {
    @annotation.tailrec
    def loop(todo: List[ExprOrBool[A]], previous: B): B =
      todo match {
        case head :: tail if more(previous) =>
          val acc = step(previous, head)
          head match {
            case Lambda(captures, _, _, body) =>
              loop(body :: captures ::: tail, acc)
            case WhileExpr(cond, effectExpr, result) =>
              loop(cond :: effectExpr :: result :: tail, acc)
            case App(fn, args) =>
              loop(fn :: args.toList ::: tail, acc)
            case Let(_, value, in) =>
              loop(value :: in :: tail, acc)
            case LetMut(name, in) =>
              loop(name :: in :: tail, acc)
            case If(cond, thenExpr, elseExpr) =>
              loop(cond :: thenExpr :: elseExpr :: tail, acc)
            case SwitchVariant(on, _, cases, default) =>
              loop(on :: default.toList ::: cases.toList.map(_._2) ::: tail, acc)
            case Always(cond, thenExpr) =>
              loop(cond :: thenExpr :: tail, acc)
            case PrevNat(of) =>
              loop(of :: tail, acc)
            case GetEnumElement(arg, _, _, _, _) =>
              loop(arg :: tail, acc)
            case GetStructElement(arg, _, _) =>
              loop(arg :: tail, acc)
            case CompareLit(arg, _, _) =>
              loop(arg :: tail, acc)
            case CompareInt(left, _, right) =>
              loop(left :: right :: tail, acc)
            case CompareInt64(left, _, right) =>
              loop(left :: right :: tail, acc)
            case CompareFloat64(left, _, right) =>
              loop(left :: right :: tail, acc)
            case EqualsNat(arg, _) =>
              loop(arg :: tail, acc)
            case And(left, right) =>
              loop(left :: right :: tail, acc)
            case CheckVariant(arg, _, _, _) =>
              loop(arg :: tail, acc)
            case CheckVariantSet(arg, _, _, _) =>
              loop(arg :: tail, acc)
            case SetMut(target, value) =>
              loop(target :: value :: tail, acc)
            case LetBool(_, value, in) =>
              loop(value :: in :: tail, acc)
            case LetMutBool(name, in) =>
              loop(name :: in :: tail, acc)
            case Local(_) | Global(_, _, _) | ClosureSlot(_) | LocalAnon(_) |
                LocalAnonMut(_) | Literal(_) | LitInt64(_) | MakeEnum(_, _, _) |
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
