package dev.bosatsu.matchless

import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.Identifier

object ExprAnalysis {
  private[matchless] def freshSyntheticNames(
      prefix: String,
      count: Int,
      usedNames: Set[Bindable]
  ): List[Bindable] =
    Identifier.Bindable
      .freshPrefixedSyntheticIterator(prefix, usedNames)
      .take(count)
      .toList

  // Applications cost two. A projection chain costs one in total,
  // contributed by its base. The value walk counts the result read of a
  // while loop, and skips mutable declarations and assignment targets.
  def exprWeight[A](expr: Expr[A]): Int =
    ExprTraversal.foldValues(expr, 0) {
      case (n, _: App[A])                                       => n + 2
      case (n, _: GetEnumElement[A] | _: GetStructElement[A])   => n
      case (n, _)                                               => n + 1
    }

  /** Cost estimate for inlining and loop hoisting. This includes some
    * computations outside CheapExpr, such as a single predecessor step.
    * Check Expr.isStable separately before moving work across writes.
    */
  def isTriviallyCheap[A](value: Expr[A]): Boolean =
    value match {
      case _: CheapExpr[?] =>
        true
      // A decrement of an existing operand is usually cheap even on
      // backends that may allocate the result.
      case PrevNat(_: CheapExpr[A]) => true
      case cons: ConsExpr =>
        cons.arity == 0
      case _ =>
        false
    }

  /** Find callees whose dispatch can be prepared once on entry to a loop.
    * Pass only mutable cells known to be initialized before the loop. Use
    * the resulting predicate for calls in this loop, outside nested lambda
    * bodies. Their parameters and closure slots have their own scope.
    */
  def stableLoopCallees[A](
      loop: Expr[A],
      initialized: Set[LocalAnonMut]
  ): Expr[A] => Boolean = {
    // Exclude any binding shadowed or written anywhere in the loop.
    val excluded = ExprTraversal.foldNodes(loop, Set.empty[Expr[Nothing]]) {
      case (acc, Let(name, _, _))     => acc + name.fold(identity, Local(_))
      case (acc, LetBool(name, _, _)) => acc + name.fold(identity, Local(_))
      case (acc, LetMut(m, _))        => acc + m
      case (acc, LetMutBool(m, _))    => acc + m
      case (acc, t: StringTest[A])    => acc ++ t.outputs
      case (acc, SetMut(m, _))        => acc + m
      case (acc, _)                   => acc
    }

    (fn: Expr[A]) => fn match {
      case m: LocalAnonMut => initialized(m) && !excluded(m)
      case name: Local     => !excluded(name)
      case anon: LocalAnon => !excluded(anon)
      case ClosureSlot(_) | Global(_, _, _) => true
      case _ => false
    }
  }

  def allNames[A](expr: Expr[A]): Set[Bindable] =
    ExprTraversal.foldNodes(expr, Set.empty[Bindable]) {
      case (acc, Local(n))                => acc + n
      case (acc, Global(_, _, n))         => acc + n
      case (acc, Let(Right(n), _, _))     => acc + n
      case (acc, LetBool(Right(n), _, _)) => acc + n
      case (acc, Lambda(_, rec, args, _)) => acc ++ rec ++ args.toList
      case (acc, _)                      => acc
    }
}
