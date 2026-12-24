package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all.*
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.{PackageName, StackSafe}
import scala.collection.mutable

/** Scalar replacement on final Matchless bodies, after inlining. The local
  * rewrite needs no special representation in the backend. For calls the
  * backend supplies the known callees and implements the return convention.
  */
object SplitProducts {
  type Binding = Either[LocalAnon, Bindable]
  private type Ref = Local | LocalAnon | LocalAnonMut

  private def ref(name: Binding): Local | LocalAnon =
    name.fold(identity, Local(_))

  // Unit has no fields and newtypes are erased. Each additional field can
  // cost a loop slot, a temporary for simultaneous updates and a word copied
  // on return if the worker isn't inlined. Start with the eight-word budget
  // suggested in #2710. Wider products are valid and stay boxed for now.
  private def supported(size: Int): Boolean = size >= 2 && size <= 8

  // Moving the continuation into an inlined producer must not capture a
  // reference. Include nested lets since they may themselves be split.
  private def canSink[A](value: Expr[A], in: Expr[A]): Boolean = {
    val bound = ExprTraversal.foldNodes(value, Set.empty[Ref]) {
      case (acc, Let(n, _, _)) => acc + ref(n)
      case (acc, LetMut(m, _)) => acc + m
      case (acc, _)            => acc
    }
    val conflicts = ExprTraversal.foldNodes(in, Set.empty[Ref]) {
      case (acc, id: Ref) if bound(id) => acc + id
      case (acc, _)                    => acc
    }
    conflicts.forall {
      // The continuation can bind the same name again. Only a free
      // reference to the outer name would be captured by the move.
      case Local(n) => StackSafe.onStackOverflow(!Expr.referencesBindable(in, n))(false)
      case _        => false
    }
  }

  /** The return of a nonrecursive function that builds a fresh product
    * after zero or more lets. The lets are innermost first so a left fold
    * around the fields restores their original scopes.
    *
    * The lets and fields may refer to the parameters of the lambda in
    * `Plan.expr`. They must be emitted under that lambda's bindings.
    * `arity` is only for checking that a direct call is saturated.
    */
  final case class Result[A](
      arity: Int,
      lets: List[(Binding, Expr[A])],
      fields: NonEmptyList[Expr[A]]
  )

  private[matchless] def result[A](expr: Expr[A]): Option[Result[A]] = {
    @annotation.tailrec
    def loop(
        arity: Int,
        body: Expr[A],
        lets: List[(Binding, Expr[A])]
    ): Option[Result[A]] =
      body match {
        case Let(name, rhs, in) => loop(arity, in, (name, rhs) :: lets)
        case App(MakeStruct(n), fields) if supported(n) && fields.length == n =>
          Some(Result(arity, lets, fields))
        case _ => None
      }

    expr match {
      // ClangGen.fnStatement binds this same lambda's args in order before
      // running the worker body. A direct global call supplies just those
      // arguments. A closure would also need its instance's captured slots.
      case Lambda(Nil, None, args, body) => loop(args.length, body, Nil)
      case _                            => None
    }
  }

  private final case class Call[A](fn: Global[A], arity: Int, size: Int)

  final class Plan[A] private[SplitProducts] (
      val expr: Expr[A],
      calls: Map[Binding, Call[A]]
  ) {
    val result: Option[Result[A]] = SplitProducts.result(expr)

    def directCalls[B](
        resolve: (A, PackageName, Bindable) => Option[(B, Result[A])]
    ): Map[Binding, B] =
      calls.flatMap { case (id, Call(Global(k, p, b), arity, size)) =>
        resolve(k, p, b).collect {
          case (target, res) if res.arity == arity && res.fields.length == size =>
            id -> target
        }
      }
  }

  /** Plan one complete top-level definition after inlining and cleanup.
    *
    * `Plan.expr` is equivalent to the input and can be emitted on its own.
    * It replaces projection-only local products with field bindings, leaving
    * calls and the function's calling convention unchanged.
    *
    * For a backend that supports returning fields directly, first collect
    * each definition's optional `Plan.result`. Then use `Plan.directCalls`
    * with a resolver for those results to map eligible caller bindings to
    * their callees. The map applies only to this plan's expression. Emit
    * each selected call and its projections together with the corresponding
    * callee's worker. All other calls keep the ordinary entry point.
    */
  def plan[A](expr: Expr[A]): Plan[A] = {
    // Each copy constrains both ends to use the same representation. A
    // repeated binder (including shadowing) rules out its entire group.
    class Uses {
      var declared = false
      var rebound = false
      var boxed = false
      var whole = 0
      var projected = false
      var size = 0
      var constructed = false
      var copies = List.empty[Ref]
      var scope = Option.empty[(Expr[A], Expr[A])]
      var call = Option.empty[(Binding, Global[A], Int)]

      def expect(n: Int): Unit =
        if (size == 0) size = n
        else if (size != n) boxed = true
    }

    val uses = mutable.LinkedHashMap.empty[Ref, Uses]
    var next = 0L
    def use(id: Ref): Uses =
      uses.getOrElseUpdate(id, {
        id match {
          case LocalAnon(n)    => next = next.max(n + 1)
          case LocalAnonMut(n) => next = next.max(n + 1)
          case Local(_)        => ()
        }
        new Uses
      })

    def declare(id: Ref): Uses = {
      val u = use(id)
      if (u.declared) u.rebound = true
      u.declared = true
      u
    }

    def write(id: Ref, value: Expr[A]): Unit = {
      val u = use(id)
      value match {
        case App(MakeStruct(n), fields) if supported(n) && fields.length == n =>
          u.expect(n)
          u.constructed = true
        case other: Ref =>
          val src = use(other)
          src.whole -= 1
          src.copies = id :: src.copies
          u.copies = other :: u.copies
        case _ => u.boxed = true
      }
    }

    def bind(name: Binding, value: Expr[A], in: Option[Expr[A]]): Unit = {
      val id = ref(name)
      val u = declare(id)

      @annotation.tailrec
      def producer(e: Expr[A]): Expr[A] = e match {
        case Let(_, _, tail) => producer(tail)
        case LetMut(_, tail) => producer(tail)
        case Always(_, tail) => producer(tail)
        case _               => e
      }

      // Only the exits supply fields to the join. An opaque or already
      // boxed exit disqualifies the binding, including all of its aliases.
      @annotation.tailrec
      def branches(todo: List[Expr[A]]): Unit = todo match {
        case head :: rest if !u.boxed =>
          producer(head) match {
            case If(_, t, f) => branches(t :: f :: rest)
            case SwitchVariant(_, _, cases, default) =>
              branches(cases.toList.map(_._2) ::: default.toList ::: rest)
            case product @ App(MakeStruct(_), _) =>
              write(id, product)
              branches(rest)
            case _ => u.boxed = true
          }
        case _ => ()
      }

      def writeResult(e: Expr[A]): Unit = e match {
        case If(_, _, _) | SwitchVariant(_, _, _, _) => branches(e :: Nil)
        case WhileExpr(_, _, result) if in.isDefined => write(id, result)
        case _ => write(id, e)
      }

      value match {
        case App(Global(k, p, b), args) =>
          u.call = Some((name, Global(k, p, b), args.length))
        case Let(_, _, _) | LetMut(_, _) | Always(_, _) if in.isDefined =>
          u.scope = in.map((value, _))
          writeResult(producer(value))
        case _ => writeResult(value)
      }
    }

    // foldNodes visits every reference, including mutable declarations
    // and assignment targets. Discount just the occurrences accounted for
    // here. A capture, return, argument or other whole read remains counted.
    ExprTraversal.foldNodes(expr, ()) {
      case (_, id: Ref)            => use(id).whole += 1
      case (_, Let(id, v, in))     => bind(id, v, Some(in))
      case (_, LetBool(id, v, _))  => bind(id, v, None)
      case (_, LetMut(id, _))      => declare(id).whole -= 1
      case (_, LetMutBool(id, _))  => declare(id).whole -= 1
      case (_, SetMut(id, v)) =>
        use(id).whole -= 1
        write(id, v)
      case (_, Lambda(_, rec, args, _)) =>
        rec.foreach(n => declare(Local(n)).boxed = true)
        args.toList.foreach(n => declare(Local(n)).boxed = true)
      case (_, GetStructElement(id: Ref, index, n)) if index >= 0 && index < n =>
        val u = use(id)
        u.whole -= 1
        u.expect(n)
        u.projected = true
      case _ => ()
    }

    val seen = mutable.Set.empty[Ref]
    def component(root: Ref): List[Ref] = {
      var pending = root :: Nil
      var group = List.empty[Ref]
      while (pending.nonEmpty) {
        val id = pending.head
        pending = pending.tail
        if (seen.add(id)) {
          group = id :: group
          pending = uses(id).copies ::: pending
        }
      }
      group
    }

    val split = Map.newBuilder[Ref, Int]
    val calls = Map.newBuilder[Binding, Call[A]]
    uses.foreach { case (id, u) =>
      if (u.declared && !u.rebound && !u.boxed && u.whole == 0) {
        if (u.constructed && !seen(id)) {
          val group = component(id)
          def compatible(other: Ref): Boolean = {
            val v = uses(other)
            v.declared && !v.rebound && !v.boxed && v.whole == 0 && v.call.isEmpty &&
              (v.size == 0 || v.size == u.size) &&
              v.scope.forall { case (value, in) => canSink(value, in) }
          }
          if (group.forall(compatible) && group.exists(uses(_).projected))
            group.foreach(k => split += k -> u.size)
        }
        // Only direct, projection-only let bindings use the worker ABI.
        if (u.projected && u.copies.isEmpty)
          u.call.foreach { case (name, fn, arity) =>
            calls += name -> Call(fn, arity, u.size)
          }
      }
    }
    val sizes = split.result()
    new Plan(if (sizes.isEmpty) expr else rewrite(expr, sizes, next), calls.result())
  }

  private def rewrite[A](expr: Expr[A], sizes: Map[Ref, Int], first: Long): Expr[A] = {
    var next = first
    def fresh(): Long = {
      val n = next
      next += 1
      n
    }
    // Allocate names on demand in traversal order, independent of hash order.
    val immutable = mutable.Map.empty[Ref, List[LocalAnon]]
    val slots = mutable.Map.empty[LocalAnonMut, List[LocalAnonMut]]
    def locals(id: Ref): List[LocalAnon] =
      immutable.getOrElseUpdate(id, List.fill(sizes(id))(LocalAnon(fresh())))
    def muts(id: LocalAnonMut): List[LocalAnonMut] =
      slots.getOrElseUpdate(id, List.fill(sizes(id))(LocalAnonMut(fresh())))
    def fields(id: Ref): List[CheapExpr[Nothing]] = id match {
      case m: LocalAnonMut => muts(m)
      case _               => locals(id)
    }

    def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = Eval.defer {
      e match {
        case GetStructElement(id: Ref, i, _) if sizes.contains(id) =>
          Eval.now(fields(id)(i))
        case GetStructElement(a, i, n) => cheap(a).map(GetStructElement(_, i, n))
        case GetEnumElement(a, v, i, n, fam) =>
          cheap(a).map(GetEnumElement(_, v, i, n, fam))
        case _ => Eval.now(e)
      }
    }

    def values(rhs: Expr[A]): Eval[List[Expr[A]]] = rhs match {
      case App(MakeStruct(_), args) => args.toList.traverse(loop)
      case id: Ref                  => Eval.now(fields(id))
      case WhileExpr(c, effect, result) =>
        // The LetMut or LetMutBool enclosing WhileExpr binds result and
        // is rewritten to bind every slot in ms at the same scope. A
        // SetMut of (x, y) under a body-local Let(y, ...) still evaluates
        // y inside that Let. Run the loop once for ms.head, then read
        // only the stored values in ms.tail before the continuation runs.
        val ms = muts(result)
        (bool(c), loop(effect)).mapN(WhileExpr(_, _, ms.head) :: ms.tail)
      case _ => sys.error("unexpected producer of a split product")
    }

    def bindings(
        name: Binding,
        rhs: Expr[A]
    ): Eval[(List[LocalAnonMut], List[(Binding, Expr[A])])] = {
      val id = ref(name)
      if (!sizes.contains(id)) loop(rhs).map(v => (Nil, (name, v) :: Nil))
      else rhs match {
        case If(_, _, _) | SwitchVariant(_, _, _, _) =>
          // Evaluate the branch once. It writes the first n-1 fields into
          // fresh slots and returns the last, preserving left-to-right order.
          // Bind the result before reading the slots in the shared continuation.
          val names = locals(id)
          val prefix = names.init.map(Left(_))
          val out = prefix.map(_ => LocalAnonMut(fresh()))
          loopInto(rhs, out).map { last =>
            (out, (Left(names.last), last) :: prefix.zip(out))
          }
        case _ => values(rhs).map(vs => (Nil, locals(id).map(Left(_)).zip(vs)))
      }
    }

    def bool(b: BoolExpr[A]): Eval[BoolExpr[A]] = Eval.defer {
      b match {
        case CompareLit(a, r, l) => cheap(a).map(CompareLit(_, r, l))
        case CompareInt(a, r, b) => (cheap(a), cheap(b)).mapN(CompareInt(_, r, _))
        case CompareInt64(a, r, b) => (cheap(a), cheap(b)).mapN(CompareInt64(_, r, _))
        case CompareFloat64(a, r, b) => (cheap(a), cheap(b)).mapN(CompareFloat64(_, r, _))
        case EqualsNat(a, n) => cheap(a).map(EqualsNat(_, n))
        case CheckVariant(a, v, n, fam) => cheap(a).map(CheckVariant(_, v, n, fam))
        case CheckVariantSet(a, vs, n, fam) => cheap(a).map(CheckVariantSet(_, vs, n, fam))
        case And(l, r) => (bool(l), bool(r)).mapN(And(_, _))
        case LetBool(name, rhs, in) =>
          (bindings(name, rhs), bool(in)).mapN { case ((ms, bs), tail) =>
            LetMutBool(ms, bs.foldRight(tail) { case ((n, v), rest) =>
              LetBool(n, v, rest)
            })
          }
        case LetMutBool(id, in) =>
          val ids = if (sizes.contains(id)) muts(id) else id :: Nil
          bool(in).map(tail => ids.foldRight(tail)(LetMutBool(_, _)))
        case SetMut(id, rhs) if sizes.contains(id) =>
          // A later field can read any old slot, as in (p.second, p.first).
          // Snapshot the entire right hand side before the first write.
          values(rhs).map { vs =>
            val saved = vs.map(_ => LocalAnon(fresh()))
            val writes: List[BoolExpr[A]] =
              muts(id).zip(saved).map { case (m, v) => SetMut(m, v) }
            vs.zip(saved).foldRight(writes.reduceRight(And(_, _))) {
              case ((v, n), rest) => LetBool(Left(n), v, rest)
            }
          }
        case SetMut(id, rhs) => loop(rhs).map(SetMut(id, _))
        case TrueConst       => Eval.now(TrueConst)
      }
    }

    def loop(e: Expr[A]): Eval[Expr[A]] = loopInto(e, Nil)

    // Only result positions checked by branches inherit the output slots.
    // Conditions, let initializers and constructor arguments start afresh.
    def loopInto(e: Expr[A], out: List[LocalAnonMut]): Eval[Expr[A]] = Eval.defer {
      e match {
        case c: CheapExpr[A] => cheap(c)
        case Lambda(cs, rec, args, body) =>
          (cs.traverse(loop), loop(body)).mapN(Lambda(_, rec, args, _))
        case WhileExpr(c, effect, result) =>
          (bool(c), loop(effect)).mapN(WhileExpr(_, _, result))
        case App(MakeStruct(_), args) if out.nonEmpty =>
          args.traverse(loop).map(vs => Always.setAll(out.zip(vs.init), vs.last))
        case App(fn, args) => (loop(fn), args.traverse(loop)).mapN(App(_, _))
        case Let(n, Let(x, v, tail), in) if sizes.contains(ref(n)) =>
          loopInto(Let(x, v, Let(n, tail, in)), out)
        case Let(n, LetMut(m, tail), in) if sizes.contains(ref(n)) =>
          loopInto(LetMut(m, Let(n, tail, in)), out)
        case Let(n, Always(c, tail), in) if sizes.contains(ref(n)) =>
          loopInto(Always(c, Let(n, tail, in)), out)
        case Let(name, rhs, in) =>
          (bindings(name, rhs), loopInto(in, out)).mapN { case ((ms, bs), tail) =>
            LetMut.bindAll(ms, Let.bindAll(bs, tail))
          }
        case LetMut(id, in) =>
          val ids = if (sizes.contains(id)) muts(id) else id :: Nil
          loopInto(in, out).map(LetMut.bindAll(ids, _))
        case If(c, t, f) =>
          (bool(c), loopInto(t, out), loopInto(f, out)).mapN(If(_, _, _))
        case SwitchVariant(on, fam, cases, default) =>
          (cheap(on), cases.traverse { case (v, branch) =>
            loopInto(branch, out).map((v, _))
          }, default.traverse(loopInto(_, out))).mapN(SwitchVariant(_, fam, _, _))
        // Lowering already saves tail-call arguments in immutable lets.
        // Preserve the assignment chain recognized by loop optimizations.
        case Always(SetMut(id, src: Ref), in) if sizes.contains(id) =>
          loopInto(in, out).map(Always.setAll(muts(id).zip(fields(src)), _))
        case Always(c, in) => (bool(c), loopInto(in, out)).mapN(Always(_, _))
        case PrevNat(of)   => loop(of).map(PrevNat(_))
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat => Eval.now(e)
      }
    }

    loop(expr).value
  }
}
