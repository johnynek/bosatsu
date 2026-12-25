package dev.bosatsu.matchless

import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.PackageName

/** Inline a direct call when its result is destructured and at least one nested
  * product can also be eliminated. SplitProducts already handles the outer
  * product alone without copying the callee.
  */
private[matchless] object InlineProducts {
  // Limit the work across all expansions in a caller, including expressions
  // that we eventually discard. Never expand calls inside a copied body.
  // N-body has about 2,700 nodes after ten calls and emits fewer than
  // 400 lets. Bound the output let chain separately for downstream passes.
  private val MaxNodes = 4096
  private val MaxBindings = 512
  private val MaxDepth = 64

  // A nested constructor may occur directly in a result field, beneath
  // that field's lets, or in an earlier let referenced by the field.
  // This is only a cheap filter. The caller must actually project it.
  def candidate[A](expr: Expr[A]): Option[Lambda[A]] = {
    @annotation.tailrec
    def fresh(e: Expr[A]): Boolean = e match {
      case Let(_, _, in)            => fresh(in)
      case App(MakeStruct(n), args) => n >= 2 && args.length == n
      case _                        => false
    }

    def nested(res: SplitProducts.Result[A]): Boolean =
      res.fields.exists(fresh) || res.lets.exists { case (_, rhs) =>
        fresh(rhs)
      }

    expr match {
      case lam: Lambda[A] if SplitProducts.result(lam).exists(nested) =>
        Some(lam)
      case _ => None
    }
  }

  def apply[A](expr: Expr[A])(
      resolve: (A, PackageName, Bindable) => Option[Lambda[A]]
  ): Expr[A] = {
    @annotation.tailrec
    def hasCall(e: Expr[A]): Boolean = e match {
      case Let(_, App(Global(k, p, b), _), _) if resolve(k, p, b).isDefined =>
        true
      case Let(_, _, in) => hasCall(in)
      case _             => false
    }

    expr match {
      case lam @ Lambda(Nil, None, _, body) if hasCall(body) =>
        rewrite(lam, resolve).getOrElse(expr)
      case _ => expr
    }
  }

  private def rewrite[A](
      lam: Lambda[A],
      resolve: (A, PackageName, Bindable) => Option[Lambda[A]]
  ): Option[Expr[A]] = {
    // In let p = Pair(existing, Body(x, y)), p.0.x is still a projection
    // from existing, while p.1.x resolves to x. Passing p.1 to an unknown
    // function also keeps Body(x, y), without forcing a box for p.
    //
    // A projection selects an existing binding. An alias shares the same
    // value, so a whole use through any alias keeps its original box.
    // Only constructors we actually saw have fields. Projections from an
    // input or an opaque call remain ordinary GetStructElements.
    final class Value(val ref: CheapExpr[A], val fields: Vector[Value]) {
      var projected = false
      var whole = false

      def boxed: CheapExpr[A] = {
        whole = true
        ref
      }

      def split: Boolean = projected && !whole
    }

    type Env = Map[SplitProducts.Binding, Value]
    var remaining = MaxNodes
    var next = 0L
    var bindings = List.empty[(LocalAnon, Value, Expr[A])]
    var expanded = List.empty[Value]

    // Rebuild the entire body. Only the named parameters survive from
    // the input, so the new anonymous namespace can start at zero.
    def bind(rhs: Expr[A], fields: Vector[Value] = Vector.empty): Value = {
      val id = LocalAnon(next)
      next += 1
      val value = new Value(id, fields)
      bindings = (id, value, rhs) :: bindings
      value
    }

    def parameters(args: List[Bindable], values: List[Value]): Env =
      args.iterator.map(Right(_)).zip(values).toMap

    def loop(
        e: Expr[A],
        env: Env,
        depth: Int,
        inlineCalls: Boolean
    ): Option[Value] = {
      def nested(x: Expr[A]): Option[Value] =
        loop(x, env, depth + 1, inlineCalls)

      remaining -= 1
      if (remaining < 0 || depth > MaxDepth || next >= MaxBindings) None
      else
        e match {
          case Local(n)        => env.get(Right(n))
          case id: LocalAnon   => env.get(Left(id))
          case Let(n, rhs, in) =>
            nested(rhs) match {
              case Some(v) => loop(in, env.updated(n, v), depth, inlineCalls)
              case None    => None
            }
          case GetStructElement(arg, index, size)
              if index >= 0 && index < size =>
            nested(arg).flatMap { v =>
              if (v.fields.isEmpty)
                Some(bind(GetStructElement(v.ref, index, size)))
              else if (v.fields.size != size) None
              else {
                v.projected = true
                Some(v.fields(index))
              }
            }
          case App(make @ MakeStruct(n), args) if n >= 2 && n == args.length =>
            args.traverse(nested).map { fields =>
              bind(App(make, fields.map(_.ref)), fields.toList.toVector)
            }
          case App(g @ Global(k, p, b), args) =>
            args.traverse(nested).flatMap { actuals =>
              (if (inlineCalls) resolve(k, p, b) else None) match {
                case Some(fn) if fn.arity == args.length =>
                  // Start with just the actuals. No copied binder can
                  // capture a reference in the caller or in a sibling call.
                  val callee = parameters(fn.args.toList, actuals.toList)
                  loop(fn.body, callee, depth + 1, false).map { result =>
                    expanded = result :: expanded
                    result
                  }
                case _ => Some(bind(App(g, actuals.map(_.boxed))))
              }
            }
          case Literal(_) | LitInt64(_) | Global(_, _, _) => Some(bind(e))
          // Restrict speculation to immutable, straight-line code. In
          // particular, don't move reads across writes or branch guards.
          case _ => None
        }
    }

    val inputs = lam.args.toList
    val env =
      parameters(inputs, inputs.map(n => new Value(Local(n), Vector.empty)))
    loop(lam.body, env, 0, true).flatMap { result =>
      // Walk backwards so a required parent marks its fields before their
      // bindings are visited. Always keep the computations of arguments,
      // in order, even if the enclosing constructor disappears.
      val body = bindings.foldLeft[Expr[A]](result.boxed) {
        case (in, (id, value, rhs)) =>
          if (value.fields.nonEmpty && !value.whole) in
          else {
            value.fields.foreach(_.whole = true)
            Let(id, rhs, in)
          }
      }
      // A flat return is already cheap. Pay for copying a function only
      // when each copy also saves an allocation inside the return value.
      if (
        expanded.nonEmpty && next <= MaxBindings &&
        expanded.forall(v => v.split && v.fields.exists(_.split))
      )
        Some(lam.copy(body = body))
      else None
    }
  }
}
