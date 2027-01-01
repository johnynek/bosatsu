package dev.bosatsu.matchless

import cats.Eval
import cats.syntax.all.*
import dev.bosatsu.Identifier
import dev.bosatsu.Identifier.Bindable
import ExprTraversal.Rewrite
import SplitProducts.{Binding, ref}

/** Local binder identities are unique across a whole definition, including
  * sibling branches and nested lambdas. Slot indices belong to one frame.
  * These utilities leave globals and the structure of the tree intact.
  */
object Binders {
  type Variable = Local | LocalAnon | LocalAnonMut

  enum Violation derives CanEqual {
    case Duplicate(binder: Variable)
    case Unbound(reference: Variable)
    case InvalidSlot(index: Int, slotCount: Int)
  }

  // The two kinds of anonymous variable share a namespace for allocation.
  // Resolution still distinguishes a cell from an immutable local.
  private type Key = Bindable | Long

  private def key(v: Variable): Key = v match {
    case Local(name)      => name
    case LocalAnon(id)    => id
    case LocalAnonMut(id) => id
  }

  /** Start with Supply.empty.reserve(destination), then thread the returned
    * supply through successive copies. Reservation includes free references.
    */
  final case class Supply private[Binders] (
      private[Binders] val used: Set[Key],
      private[Binders] val nextName: Long,
      private[Binders] val nextId: Long
  ) {
    def reserve[A](root: ExprOrBool[A]): Supply = {
      val all = ExprTraversal.foldNodes(root, used) {
        case (acc, v: Variable)             => acc + key(v)
        case (acc, Let(n, _, _))            => acc + key(ref(n))
        case (acc, LetBool(n, _, _))        => acc + key(ref(n))
        case (acc, Lambda(_, rec, args, _)) => acc ++ rec ++ args.toList
        // The structural walk visits mutable binders and all destinations.
        case (acc, _) => acc
      }
      copy(used = all)
    }
  }

  object Supply {
    val empty: Supply = Supply(Set.empty, 0L, 0L)
  }

  /** Check a complete definition. Open fragments may be renamed but their
    * free references require an enclosing scope before validation.
    */
  def validate[A](root: ExprOrBool[A]): Either[Violation, Unit] =
    inspect(root).error.toLeft(())

  /** Keep the first use of each binder unless the same name also occurs
    * free. A second call leaves the result structurally unchanged.
    */
  def uniquify[A](expr: Expr[A]): Expr[A] =
    unique[A, Expr[A]](expr)(_.expr(expr))

  def uniquify[A](expr: BoolExpr[A]): BoolExpr[A] =
    unique[A, BoolExpr[A]](expr)(_.bool(expr))

  /** Rename every binder in a copy, avoiding both the source and anything
    * reserved by the caller. Free references still denote the same locals.
    */
  def freshen[A](expr: Expr[A], supply: Supply): (Expr[A], Supply) =
    fresh[A, Expr[A]](expr, supply)(_.expr(expr))

  def freshen[A](expr: BoolExpr[A], supply: Supply): (BoolExpr[A], Supply) =
    fresh[A, BoolExpr[A]](expr, supply)(_.bool(expr))

  private def unique[A, E <: ExprOrBool[A]](root: E)(
      run: Rewrite[A] => Eval[E]
  ): E = {
    val info = inspect[A](root)
    if (!info.reused) root
    else {
      val supply = Supply(info.bound ++ info.free, 0L, 0L)
      run(new Rename[A](supply, info.free).empty).value
    }
  }

  private def fresh[A, E <: ExprOrBool[A]](root: E, supply: Supply)(
      run: Rewrite[A] => Eval[E]
  ): (E, Supply) = {
    val reserved = supply.reserve[A](root)
    val rename = new Rename[A](reserved, reserved.used)
    val copy = run(rename.empty).value
    (copy, rename.result)
  }

  private final case class Analysis(
      bound: Set[Key],
      free: Set[Key],
      reused: Boolean,
      error: Option[Violation]
  )

  // Check scope independently of the rewrite. All siblings share the set of
  // binder identities seen so far, but each body has its own lexical scope.
  private def inspect[A](root: ExprOrBool[A]): Analysis = {
    var bound = Set.empty[Key]
    var free = Set.empty[Key]
    var reused = false
    var error = Option.empty[Violation]

    def bind(v: Variable): Unit = {
      val k = key(v)
      if (bound(k)) {
        reused = true
        if (error.isEmpty) error = Some(Violation.Duplicate(v))
      }
      bound += k
    }

    type Scope = Set[Variable]
    var pending = List((root, Set.empty[Variable], 0))
    while (pending.nonEmpty) {
      val (node, scope, slots) = pending.head
      pending = pending.tail

      def body(v: Variable, in: ExprOrBool[A]): Unit = {
        bind(v)
        pending = (in, scope + v, slots) :: pending
      }

      ExprTraversal.foreachInScope(node) {
        case Let(n, _, in)     => body(ref(n), in)
        case LetBool(n, _, in) => body(ref(n), in)
        case LetMut(m, in)     => body(m, in)
        case LetMutBool(m, in) => body(m, in)
        case Lambda(captures, rec, args, in) =>
          var frame: Scope = Set.empty
          def param(n: Bindable): Unit = {
            val v = Local(n)
            bind(v)
            frame += v
          }
          rec.foreach(param)
          args.toList.foreach(param)
          pending = (in, frame, captures.length) :: pending
        case v: Variable if !scope(v) =>
          free += key(v)
          if (error.isEmpty) error = Some(Violation.Unbound(v))
        case ClosureSlot(i) if (i < 0 || i >= slots) && error.isEmpty =>
          error = Some(Violation.InvalidSlot(i, slots))
        case _ => ()
      }
    }
    Analysis(bound, free, reused || free.exists(bound), error)
  }

  // Allocation is local to a single rewrite. The cursors start at zero and
  // skip occupied keys, so extreme Long IDs in decoded trees need no special
  // treatment. Returning the cursors avoids rescanning earlier copies.
  private final class Rename[A](initial: Supply, avoid: Set[Key]) {
    // Reserve every input key before choosing any replacement. For
    // uniquify, only free variables and earlier binders prevent reuse of
    // the original key. For freshen, every reserved key prevents reuse.
    private var used = initial.used
    private var nextName = initial.nextName
    private var nextId = initial.nextId
    private var taken = avoid

    def result: Supply = Supply(used, nextName, nextId)

    private def keep(k: Key): Boolean =
      if (taken(k)) false
      else {
        taken += k
        true
      }

    private def name(n: Bindable): Bindable =
      if (keep(n)) n
      else {
        def candidate = Identifier.synthetic(s"bsts_unique_$nextName")
        var fresh = candidate
        while (used(fresh)) {
          nextName += 1L
          fresh = candidate
        }
        nextName += 1L
        used += fresh
        fresh
      }

    private def id(i: Long): Long =
      if (keep(i)) i
      else {
        while (used(nextId)) nextId += 1L
        val fresh = nextId
        nextId += 1L
        used += fresh
        fresh
      }

    val empty: Env = Env(Map.empty, Map.empty, Map.empty)

    final case class Env(
        names: Map[Bindable, Bindable],
        anons: Map[Long, Long],
        cells: Map[Long, Long]
    ) extends Rewrite[A] {
      private def capture(c: Capture): Capture = c match {
        case Local(n)       => names.get(n).fold(c)(Local(_))
        case LocalAnon(i)   => anons.get(i).fold(c)(LocalAnon(_))
        case _: ClosureSlot => c
      }

      private def cell(m: LocalAnonMut): LocalAnonMut =
        cells.get(m.ident).fold(m)(LocalAnonMut(_))

      private def bind(n: Binding): (Binding, Env) = n match {
        case Right(b) =>
          val fresh = name(b)
          (Right(fresh), copy(names = names.updated(b, fresh)))
        case Left(LocalAnon(i)) =>
          val fresh = id(i)
          (Left(LocalAnon(fresh)), copy(anons = anons.updated(i, fresh)))
      }

      private def bindCell(m: LocalAnonMut): (LocalAnonMut, Env) = {
        val fresh = id(m.ident)
        (LocalAnonMut(fresh), copy(cells = cells.updated(m.ident, fresh)))
      }

      override protected def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = e match {
        case c: Capture      => Eval.now(capture(c))
        case m: LocalAnonMut => Eval.now(cell(m))
        case _               => super.cheap(e)
      }

      override protected def lambda(fn: Lambda[A]): Eval[Lambda[A]] = {
        // Captures use this frame. In the new frame arguments shadow self
        // and earlier arguments, in the same order as ToValue.
        var frame = Map.empty[Bindable, Bindable]
        def param(n: Bindable): Bindable = {
          val fresh = name(n)
          frame = frame.updated(n, fresh)
          fresh
        }
        val rec = fn.recursiveName.map(param)
        val args = fn.args.map(param)
        empty.copy(names = frame).expr(fn.body).map { body =>
          Lambda(fn.captures.map(capture), rec, args, body)
        }
      }

      override protected def exprStep(e: Expr[A]): Eval[Expr[A]] = e match {
        case Let(n, value, in) =>
          val (fresh, inner) = bind(n)
          (expr(value), inner.expr(in)).mapN(Let(fresh, _, _))
        case LetMut(m, in) =>
          val (fresh, inner) = bindCell(m)
          inner.expr(in).map(LetMut(fresh, _))
        case WhileExpr(cond, effect, result) =>
          (bool(cond), expr(effect)).mapN(WhileExpr(_, _, cell(result)))
        case _ => super.exprStep(e)
      }

      override protected def boolStep(b: BoolExpr[A]): Eval[BoolExpr[A]] = b match {
        case LetBool(n, value, in) =>
          val (fresh, inner) = bind(n)
          (expr(value), inner.bool(in)).mapN(LetBool(fresh, _, _))
        case LetMutBool(m, in) =>
          val (fresh, inner) = bindCell(m)
          inner.bool(in).map(LetMutBool(fresh, _))
        case SetMut(m, value) => expr(value).map(SetMut(cell(m), _))
        case s: StringTest[A] => s.traverseInputs(cheap, cell)
        case _ => super.boolStep(b)
      }
    }
  }
}
