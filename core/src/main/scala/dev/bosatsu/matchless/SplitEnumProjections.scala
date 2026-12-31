package dev.bosatsu.matchless

import cats.Eval
import dev.bosatsu.StackSafe
import scala.collection.mutable
import SplitProducts.{Binding, MaxFields, ref}

/** Replace a direct enum binding with immutable fields if all reads project the
  * constructed variant. This works both after folding a tag test and on a
  * constructor that never needed a test.
  */
object SplitEnumProjections {
  private type Ref = Local | LocalAnon

  final private class Candidate(val name: Binding, cons: MakeEnum) {
    val arity = cons.arity
    var declarations = 0
    var whole = 0

    def project(v: Int, i: Int, n: Int, family: List[Int]): Unit =
      if (
        v == cons.variant && n == cons.arity && i >= 0 && i < n &&
        family == cons.famArities
      )
        whole -= 1
  }

  def apply[A](expr: Expr[A]): Expr[A] = {
    // Allocate fields in declaration order, independent of hash order.
    val candidates = mutable.LinkedHashMap.empty[Ref, Candidate]
    def consider(name: Binding, rhs: Expr[A]): Unit = rhs match {
      case App(c: MakeEnum, args)
          if c.arity <= MaxFields && args.length == c.arity &&
            c.famArities.lift(c.variant).contains(c.arity) =>
        candidates.update(ref(name), new Candidate(name, c))
      case _ => ()
    }

    ExprTraversal.foldNodes(expr, ()) {
      case (_, Let(name, rhs, _))     => consider(name, rhs)
      case (_, LetBool(name, rhs, _)) => consider(name, rhs)
      case _                          => ()
    }
    if (candidates.isEmpty) expr
    else {
      var largestId = -1L
      def declare(id: Ref): Unit = {
        id match {
          case LocalAnon(n) => largestId = largestId.max(n)
          case Local(_)     => ()
        }
        candidates.get(id).foreach(_.declarations += 1)
      }

      // Count every read, including aliases and captures. Discount exactly
      // the one reference under each valid projection.
      ExprTraversal.foldNodes(expr, ()) {
        case (_, id: Ref) =>
          id match {
            case LocalAnon(n) => largestId = largestId.max(n)
            case Local(_)     => ()
          }
          candidates.get(id).foreach(_.whole += 1)
        case (_, LocalAnonMut(n))         => largestId = largestId.max(n)
        case (_, Let(name, _, _))         => declare(ref(name))
        case (_, LetBool(name, _, _))     => declare(ref(name))
        case (_, Lambda(_, rec, args, _)) =>
          rec.foreach(n => declare(Local(n)))
          args.toList.foreach(n => declare(Local(n)))
        case (_, GetEnumElement(id: Ref, v, i, n, family)) =>
          candidates.get(id).foreach(_.project(v, i, n, family))
        case _ => ()
      }

      // Cleanup also accepts open fragments. A projection in the initializer
      // can refer to a free variable with the same name as the new binding.
      val fresh = RefreshAnonBinders.freshIds(expr, largestId + 1)
      val fields = candidates.iterator.collect {
        case (id, c)
            if c.declarations == 1 && c.whole == 0 &&
              StackSafe.onStackOverflow(!Expr.usesBinding(expr, c.name))(
                false
              ) =>
          id -> List.fill(c.arity)(LocalAnon(fresh()))
      }.toMap
      if (fields.isEmpty) expr else new Rewrite[A](fields).expr(expr).value
    }
  }

  final private class Rewrite[A](fields: Map[Ref, List[LocalAnon]])
      extends ExprTraversal.Rewrite[A] {
    override protected def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] =
      e match {
        case GetEnumElement(id: Ref, _, i, _, _) if fields.contains(id) =>
          Eval.now(fields(id)(i))
        case _ => super.cheap(e)
      }

    // Keep every argument in source order, even for unused, repeated or
    // reordered projections. A later field may write a cell an earlier one read.
    private def bind[B](name: Binding, value: Expr[A], in: B)(
        make: (Binding, Expr[A], B) => B
    ): B = value match {
      case App(_: MakeEnum, args) if fields.contains(ref(name)) =>
        fields(ref(name)).zip(args.toList).foldRight(in) {
          case ((id, field), tail) => make(Left(id), field, tail)
        }
      case _ => make(name, value, in)
    }

    override protected def let(
        name: Binding,
        value: Expr[A],
        in: Expr[A]
    ): Expr[A] =
      bind(name, value, in)(Let(_, _, _))

    override protected def letBool(
        name: Binding,
        value: Expr[A],
        in: BoolExpr[A]
    ): BoolExpr[A] = bind(name, value, in)(LetBool(_, _, _))
  }
}
