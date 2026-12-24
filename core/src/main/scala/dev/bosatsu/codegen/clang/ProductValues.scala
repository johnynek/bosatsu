package dev.bosatsu.codegen.clang

import cats.Eval
import cats.data.Chain
import cats.syntax.all.*
import scala.collection.mutable

/** Keep projection-only products in C locals. At this point names have
  * been resolved, closures lifted and loop arguments saved in temporaries.
  * Changing the representation of a whole copy chain preserves those
  * snapshots, even when an update reads the slot it replaces.
  */
private[clang] object ProductValues {
  import Code.*

  val getField: Ident = RuntimeIdent("get_struct_index")
  def allocator(size: Int): Ident = Ident(s"alloc_struct$size")

  private def field(i: Int): Ident = Ident(s"f$i")

  private final case class Layout(size: Int) {
    val tpe = TypeIdent.StructType(s"bsts_c_product$size")
    val alloc = allocator(size)
    def definition: Statement =
      DefineComplex(tpe, List.tabulate(size)(i => (TypeIdent.BValue, field(i))))
  }

  // Zero and one field use immediate or erased representations. Bound the
  // cost of copies for now, particularly when a worker fails to inline.
  private val maxFields = 8
  private val layouts = (2 to maxFields).map(Layout(_)).map(l => l.alloc -> l).toMap

  private def fresh(e: Expression): Option[Layout] = e match {
    case Apply(id: Ident, args) => layouts.get(id).filter(_.size == args.length)
    case _                      => None
  }

  private final case class Worker(fn: Ident, arity: Int, layout: Layout) {
    val name = Ident(s"bsts_c_fields_${fn.name}")

    def wrapper(decl: DeclareFn): DeclareFn = {
      val result = Ident("bsts_c_result")
      val call = name(decl.args.map(_.name)*)
      val fields = List.tabulate(layout.size)(i => result.select(field(i)))
      val body = block(
        DeclareVar(Nil, layout.tpe, result, Some(call)),
        layout.alloc(fields*).ret
      )
      decl.copy(value = Some(body))
    }
  }

  private final case class Plan(
      locals: Map[Ident, Layout],
      calls: Map[Ident, Worker],
      result: Option[Layout]
  )

  private def analyze(
      params: List[Param],
      body: Block,
      workers: collection.Map[Ident, Worker]
  ): Plan = {
    // ClangGen can repeat a declaration in disjoint scopes, for example
    // in both arms of a guarded loop. Decline reused names and arguments.
    val declared = mutable.Set.empty[Ident]
    val boxed = mutable.Set.from(params.iterator.map(_.name))
    val copies = mutable.Map.empty[Ident, List[Ident]]
    val producers = mutable.Map.empty[Ident, Layout]
    val calls = mutable.Map.empty[Ident, List[Worker]]
    val projections = mutable.Map.empty[Ident, Int]
    var returns = List.empty[Option[Layout]]
    var todo: List[Code] = body :: Nil

    def produce(id: Ident, layout: Layout): Unit =
      if (producers.getOrElseUpdate(id, layout).size != layout.size)
        boxed += id

    def write(id: Ident, rhs: Expression): Unit = rhs match {
      case other: Ident =>
        copies(id) = other :: copies.getOrElse(id, Nil)
        copies(other) = id :: copies.getOrElse(other, Nil)
      case Apply(fn: Ident, args) if workers.get(fn).exists(_.arity == args.length) =>
        val worker = workers(fn)
        calls(id) = worker :: calls.getOrElse(id, Nil)
        produce(id, worker.layout)
        todo = args ::: todo
      case _ =>
        fresh(rhs) match {
          case Some(layout) => produce(id, layout)
          case None         => boxed += id
        }
        todo = rhs :: todo
    }

    // Consume just the allowed uses here. Every other occurrence of a
    // name (including a capture, address or argument) requires a BValue.
    while (todo.nonEmpty) {
      val next = todo.head
      todo = todo.tail
      next match {
        case DeclareVar(Nil, TypeIdent.Named("BValue"), id, init) =>
          if (!declared.add(id)) boxed += id
          init.foreach(write(id, _))
        case Assignment(id: Ident, rhs) => write(id, rhs)
        case Apply(Ident(getField.name), (id: Ident) :: IntLiteral(i) :: Nil)
            if i >= 0 && i < maxFields =>
          projections(id) = projections.getOrElse(id, -1) max i.toInt
        case id: Ident => boxed += id
        case Return(value) =>
          returns = value.flatMap(fresh) :: returns
          todo = value.toList ::: todo
        case DeclareVar(_, _, id, init) =>
          boxed += id
          todo = init.toList ::: todo
        case DeclareArray(_, _, id, values) =>
          boxed += id
          todo = values.getOrElse(Nil) ::: todo
        case Assignment(lhs, rhs) => todo = lhs :: rhs :: todo
        case Effect(e)            => todo = e :: todo
        case Block(items)         => todo = items.toList ::: todo
        case Statements(items)    => todo = items.toNonEmptyList.toList ::: todo
        case IfElse(ifs, other)  =>
          todo = other.toList ::: todo
          ifs.toList.foreach { case (c, b) => todo = c :: b :: todo }
        case While(c, b)              => todo = c :: b :: todo
        case DoWhile(b, c)            => todo = b :: c :: todo
        case Switch(e, cases, d)      => todo = e :: d :: cases.map(_._2) ::: todo
        case Apply(fn, args)          => todo = fn :: args ::: todo
        case CompoundLiteral(_, args) => todo = args ::: todo
        case Select(e, _)             => todo = e :: todo
        case Cast(_, e)               => todo = e :: todo
        case PrefixExpr(_, e)         => todo = e :: todo
        case PostfixExpr(e, _)        => todo = e :: todo
        case BinExpr(a, _, b)         => todo = a :: b :: todo
        case Bracket(a, b)            => todo = a :: b :: todo
        case Ternary(c, a, b)         => todo = c :: a :: b :: todo
        case IntLiteral(_) | StrLiteral(_) | _: Break.type => ()
        case DeclareFn(_, _, _, _, _) | DefineComplex(_, _) | Typedef(_, _) |
            DefineAlias(_, _) | Include(_, _) =>
          return Plan(Map.empty, Map.empty, None)
      }
    }

    // Copies constrain both ends to the same representation. Start from
    // known producers only, so a cycle alone can never establish a shape.
    val seen = mutable.Set.empty[Ident]
    def component(root: Ident): List[Ident] = {
      var pending = root :: Nil
      var group = List.empty[Ident]
      while (pending.nonEmpty) {
        val id = pending.head
        pending = pending.tail
        if (seen.add(id)) {
          group = id :: group
          pending = copies.getOrElse(id, Nil) ::: pending
        }
      }
      group
    }

    val locals = Map.newBuilder[Ident, Layout]
    val used = Map.newBuilder[Ident, Worker]
    producers.foreach { case (root, layout) =>
      def compatible(id: Ident): Boolean =
        declared(id) && !boxed(id) &&
          projections.get(id).forall(_ < layout.size) &&
          producers.get(id).forall(_.size == layout.size)

      val group = component(root)
      if (group.exists(projections.contains) && group.forall(compatible))
        group.foreach { id =>
          locals += id -> layout
          calls.getOrElse(id, Nil).foreach(w => used += w.fn -> w)
        }
    }
    // A worker may only replace fresh allocations. In particular, never
    // unpack and rebox an existing value on one of the return paths.
    val result = returns match {
      case Some(l) :: rest if rest.forall(_.exists(_.size == l.size)) => Some(l)
      case _ => None
    }
    Plan(locals.result(), used.result(), result)
  }

  private def rewrite(body: Block, plan: Plan, worker: Option[Worker]): Block = {
    def expr(e: Expression): Eval[Expression] = Eval.defer {
      e match {
        case Apply(Ident(getField.name), (id: Ident) :: IntLiteral(i) :: Nil)
            if plan.locals.contains(id) =>
          Eval.now(id.select(field(i.toInt)))
        case Apply(fn, args) =>
          (expr(fn), args.traverse(expr)).mapN(Apply(_, _))
        case CompoundLiteral(t, args) =>
          args.traverse(expr).map(CompoundLiteral(t, _))
        case Select(v, f)       => expr(v).map(Select(_, f))
        case Cast(t, v)         => expr(v).map(Cast(t, _))
        case PrefixExpr(op, v)  => expr(v).map(PrefixExpr(op, _))
        case PostfixExpr(v, op) => expr(v).map(PostfixExpr(_, op))
        case BinExpr(a, op, b)  => (expr(a), expr(b)).mapN(BinExpr(_, op, _))
        case Bracket(a, b)      => (expr(a), expr(b)).mapN(Bracket(_, _))
        case Ternary(c, a, b) =>
          (expr(c), expr(a), expr(b)).mapN(Ternary(_, _, _))
        case Ident(_) | IntLiteral(_) | StrLiteral(_) => Eval.now(e)
      }
    }

    // Only the outermost producer changes. Its arguments still have the
    // usual BValue representation, even if they are products themselves.
    def value(e: Expression, layout: Option[Layout]): Eval[Expression] =
      (layout, e) match {
        case (Some(l), Apply(fn: Ident, args)) =>
          args.traverse(expr).map { fields =>
            if (fn.name == l.alloc.name) CompoundLiteral(l.tpe, fields)
            else Apply(plan.calls(fn).name, fields)
          }
        case _ => expr(e)
      }

    def nested(b: Block): Eval[Block] = b.items.traverse(stmt).map(Block(_))

    def stmt(s: Statement): Eval[Statement] = Eval.defer {
      s match {
        case DeclareVar(attrs, tpe, id, init) =>
          val layout = plan.locals.get(id)
          init.traverse(value(_, layout)).map { rhs =>
            DeclareVar(attrs, layout.fold(tpe)(_.tpe), id, rhs)
          }
        case DeclareArray(attrs, tpe, id, values) =>
          values.traverse(_.traverse(expr)).map(DeclareArray(attrs, tpe, id, _))
        case Assignment(id: Ident, rhs) =>
          value(rhs, plan.locals.get(id)).map(Assignment(id, _))
        case Assignment(lhs, rhs) => (expr(lhs), expr(rhs)).mapN(Assignment(_, _))
        case Return(v)         => v.traverse(value(_, worker.map(_.layout))).map(Return(_))
        case Effect(e)         => expr(e).map(Effect(_))
        case b: Block          => nested(b)
        case Statements(items) => items.traverse(stmt).map(Statements(_))
        case IfElse(ifs, other) =>
          val branches = ifs.traverse { case (c, b) => (expr(c), nested(b)).tupled }
          (branches, other.traverse(nested)).mapN(IfElse(_, _))
        case While(c, b)   => (expr(c), nested(b)).mapN(While(_, _))
        case DoWhile(b, c) => (nested(b), expr(c)).mapN(DoWhile(_, _))
        case Switch(e, cases, d) =>
          val branches = cases.traverse { case (i, b) => nested(b).map(i -> _) }
          (expr(e), branches, nested(d)).mapN(Switch(_, _, _))
        case _ => Eval.now(s)
      }
    }
    nested(body).value
  }

  def apply(stmts: Chain[Statement], direct: Set[Ident]): List[Statement] = {
    // Generated functions occur in dependency order. Use their resolved
    // identifiers, which already distinguish different library scopes.
    val workers = mutable.Map.empty[Ident, Worker]
    val used = mutable.Map.empty[Ident, Worker]
    val plans = mutable.Map.empty[Ident, Plan]
    val sizes = mutable.SortedSet.empty[Int]
    stmts.iterator.foreach {
      case DeclareFn(_, TypeIdent.Named("BValue"), id, args, Some(body)) =>
        val plan = analyze(args, body, workers)
        if (direct(id))
          plan.result.foreach(l => workers(id) = Worker(id, args.length, l))
        if (plan.locals.nonEmpty || workers.contains(id)) plans(id) = plan
        used ++= plan.calls
        sizes ++= plan.locals.valuesIterator.map(_.size)
      case _ => ()
    }

    // Emit a worker only if at least one complete copy chain can use it.
    val definitions = sizes.iterator.map(i => Layout(i).definition).toList
    definitions ::: stmts.toList.flatMap {
      case fn @ DeclareFn(_, _, id, _, Some(body)) if plans.contains(id) =>
        val plan = plans(id)
        val worker = used.get(id)
        if (worker.isEmpty && plan.locals.isEmpty) fn :: Nil
        else {
          val next = fn.copy(value = Some(rewrite(body, plan, worker)))
          worker match {
            case None    => next :: Nil
            case Some(w) =>
              next.copy(ident = w.name, returnTpe = w.layout.tpe) :: w.wrapper(fn) :: Nil
          }
        }
      case other => other :: Nil
    }
  }
}
