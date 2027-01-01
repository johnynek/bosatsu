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
      private[Binders] val nextSuffix: Map[Bindable, Long],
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
    val empty: Supply = Supply(Set.empty, Map.empty, 0L)
  }

  /** Check a complete definition. Open fragments may be renamed but their
    * free references require an enclosing scope before validation.
    */
  def validate[A](root: ExprOrBool[A]): Either[Violation, Unit] =
    inspect(root, directNames = false).error.toLeft(())

  /** Keep the first use of each binder unless the same name also occurs
    * free. A second call leaves the result structurally unchanged.
    */
  def uniquify[A](expr: Expr[A]): Expr[A] =
    unique[A, Expr[A]](expr, directNames = false)(_(expr))

  def uniquify[A](expr: BoolExpr[A]): BoolExpr[A] =
    unique[A, BoolExpr[A]](expr, directNames = false)(_(expr))

  /** Establish both uniqueness and one spelling per local before any
    * optimizer copies a definition. Standalone IR can retain its spelling.
    */
  private[matchless] def forLowering[A](expr: Expr[A]): Expr[A] =
    unique[A, Expr[A]](expr, directNames = true)(_(expr))

  /** Rename every binder in a copy, avoiding both the source and anything
    * reserved by the caller. Free references still denote the same locals.
    */
  def freshen[A](expr: Expr[A], supply: Supply): (Expr[A], Supply) =
    fresh[A, Expr[A]](expr, supply)(_(expr))

  def freshen[A](expr: BoolExpr[A], supply: Supply): (BoolExpr[A], Supply) =
    fresh[A, BoolExpr[A]](expr, supply)(_(expr))

  /** One per destination definition. Its original binders, including later
    * siblings, and every copy already made take priority over incoming names.
    * The input to each copy is either part of that destination or a closed
    * global summary. In both cases all caller references are already reserved.
    */
  private[matchless] final class Inlining[A](destination: Expr[A]) {
    private var supply = {
      val reserved = Supply.empty.reserve(destination)
      // Keep the inliner's numbering convention. Allocation still skips
      // occupied ids when Long.MaxValue causes the counter to wrap.
      val largest = reserved.used.foldLeft(-1L) {
        case (acc, id: Long) => acc max id
        case (acc, _)       => acc
      }
      reserved.copy(nextId = largest + 1L)
    }

    // Reserve the whole source before allocating suffixes. A closed
    // summary can keep its original names on the first copy.
    def callee(fn: Lambda[A]): Lambda[A] = {
      val rename = new Fresh[A](supply.reserve(fn), supply.used) {
        override protected def finishLet(n: Binding, value: Expr[A], in: Expr[A]): Expr[A] =
          n.fold(Let(_, value, in), Let(_, value, in))
      }
      val result = rename(fn)
      supply = rename.result
      result
    }

    def copyExpr(e: Expr[A]): Expr[A] = e match {
      case _: CheapExpr[A] | _: ConsExpr => e
      case _ =>
        val rename = new Fresh[A](supply.reserve(e), supply.used)
        val result = rename(e)
        supply = rename.result
        result
    }

    def snapshot(): LocalAnon = {
      val id = availableId(supply.used, supply.nextId)
      supply = supply.copy(used = supply.used + id, nextId = id + 1L)
      LocalAnon(id)
    }
  }

  private def availableId(used: Set[Key], start: Long): Long = {
    var next = start
    while (used(next)) next += 1L
    next
  }

  private def unique[A, E <: ExprOrBool[A]](root: E, directNames: Boolean)(
      run: Rename[A] => E
  ): E = {
    val info = inspect[A](root, directNames)
    if (!info.needsRewrite) root
    else {
      val supply = Supply(info.bound ++ info.free, Map.empty, 0L)
      run(new Fresh[A](supply, info.free) {
        override protected def canonicalNames: Boolean = directNames
      })
    }
  }

  private def fresh[A, E <: ExprOrBool[A]](root: E, supply: Supply)(
      run: Rename[A] => E
  ): (E, Supply) = {
    val reserved = supply.reserve[A](root)
    val rename = new Fresh[A](reserved, reserved.used)
    val copy = run(rename)
    (copy, rename.result)
  }

  private final case class Analysis(
      bound: Set[Key],
      free: Set[Key],
      needsRewrite: Boolean,
      error: Option[Violation]
  )

  // Check scope independently of the rewrite. All siblings share the set of
  // binder identities seen so far, but each body has its own lexical scope.
  private def inspect[A](root: ExprOrBool[A], directNames: Boolean): Analysis = {
    var bound = Set.empty[Key]
    var free = Set.empty[Key]
    var needsRewrite = false
    var error = Option.empty[Violation]

    def bind(v: Variable): Unit = {
      val k = key(v)
      if (bound(k)) {
        needsRewrite = true
        if (error.isEmpty) error = Some(Violation.Duplicate(v))
      }
      if (directNames && !needsRewrite) v match {
        case Local(n) => needsRewrite = !LocalNames.direct(n)
        case _        => ()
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
        // A plain binder can have a backticked use even without shadowing.
        case Local(Identifier.Backticked(_) | Identifier.Operator(_)) if directNames =>
          needsRewrite = true
        case ClosureSlot(i) if (i < 0 || i >= slots) && error.isEmpty =>
          error = Some(Violation.InvalidSlot(i, slots))
        case _ => ()
      }
    }
    Analysis(bound, free, needsRewrite || free.exists(bound), error)
  }

  // Copying a copy should give tree_2, not tree_1_1. Only advance a
  // positive decimal suffix in the form we generate. Keep padded numbers
  // and numbers too large for an Int as part of the original spelling.
  private def nextName(n: Bindable): (Bindable, Long) = {
    val text = n.asString
    val i = text.lastIndexOf('_')
    if (i <= 0) (n, 1L)
    else {
      val digits = text.substring(i + 1)
      digits.toIntOption match {
        case Some(k) if k > 0 && digits == k.toString =>
          val base = text.substring(0, i)
          val stem = n match {
            case Identifier.Name(_)       => Identifier.Name(base)
            case Identifier.Synthetic(_)  => Identifier.Synthetic(base)
            case Identifier.Backticked(_) => Identifier.Backticked(base)
            case op: Identifier.Operator  => op
          }
          (stem, k.toLong + 1L)
        case _ => (n, 1L)
      }
    }
  }

  // Remember a separate suffix for each stem, so repeated copies of x
  // and y can both start at _1 without rescanning previous suffixes.
  // Anonymous IDs start at zero and skip occupied keys, even at Long limits.
  private sealed class Fresh[A](initial: Supply, avoid: Set[Key]) extends Rename[A] {
    // Reserve every input key before choosing any replacement. For
    // uniquify, only free variables and earlier binders prevent reuse of
    // the original key. For freshen, every reserved key prevents reuse.
    private var used = initial.used
    private var nextSuffix = initial.nextSuffix
    private var nextId = initial.nextId
    private var taken = avoid

    def result: Supply = Supply(used, nextSuffix, nextId)

    private def keep(k: Key): Boolean =
      if (taken(k)) false
      else {
        taken += k
        true
      }

    private def suffixed(n: Bindable): Bindable = {
      val (stem, first) = nextName(n)
      var suffix = nextSuffix.getOrElse(stem, 1L) max first
      def candidate = Identifier.appendToName(stem, s"_$suffix")
      var fresh = candidate
      while (used(fresh)) {
        suffix += 1L
        fresh = candidate
      }
      nextSuffix = nextSuffix.updated(stem, suffix + 1L)
      used += fresh
      fresh
    }

    protected def name(n: Bindable): Bindable = {
      val preferred =
        if (canonicalNames && !LocalNames.direct(n)) LocalNames.preferred(n)
        else n
      // Equivalent spellings compete for the same original name. A new
      // encoding must also yield to names in later siblings.
      if (preferred == n) {
        if (keep(n)) preferred else suffixed(preferred)
      } else if (used(preferred)) suffixed(preferred)
      else {
        used += preferred
        preferred
      }
    }

    protected def id(i: Long): Long =
      if (keep(i)) i
      else {
        val fresh = availableId(used, nextId)
        nextId = fresh + 1L
        used += fresh
        fresh
      }
  }

  /** One instance per traversal. Callers choose the new identifiers and
    * any constructor simplifications. Scope and references are handled here.
    */
  private[matchless] abstract class Rename[A] {
    protected def canonicalNames: Boolean = false

    protected def name(n: Bindable): Bindable
    protected def id(i: Long): Long

    protected def binding(n: Binding): Binding =
      n.bimap(a => LocalAnon(id(a.ident)), name)

    protected def finishLet(n: Binding, value: Expr[A], in: Expr[A]): Expr[A] =
      Let(n, value, in)

    final def apply(e: Expr[A]): Expr[A] = empty.expr(e).value
    final def apply(b: BoolExpr[A]): BoolExpr[A] = empty.bool(b).value
    final def apply(fn: Lambda[A]): Lambda[A] = empty.lambda(fn).value

    private val empty = Env(Map.empty, Map.empty)

    private final case class Env(
        refs: Map[Capture, Capture],
        cells: Map[LocalAnonMut, LocalAnonMut]
    ) extends Rewrite[A] {
      private def capture(c: Capture): Capture = refs.getOrElse(c, c)
      private def cell(m: LocalAnonMut): LocalAnonMut = cells.getOrElse(m, m)

      // During lowering record even unchanged named binders. Identifier
      // equality can hide a different spelling at a use site. Other passes
      // such as anonymous renumbering preserve those spellings.
      private def bindRef(from: Capture, to: Capture): Env = from match {
        case Local(_) if canonicalNames => copy(refs = refs.updated(from, to))
        case _ if from != to            => copy(refs = refs.updated(from, to))
        case _ if refs.contains(from)   => copy(refs = refs - from)
        case _                          => this
      }

      private def bind(n: Binding): (Binding, Env) = {
        val fresh = binding(n)
        (fresh, bindRef(ref(n), ref(fresh)))
      }

      private def bindCell(m: LocalAnonMut): (LocalAnonMut, Env) = {
        val fresh = LocalAnonMut(id(m.ident))
        (fresh, copy(cells = cells.updated(m, fresh)))
      }

      override protected def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = e match {
        case c: Capture      => Eval.now(capture(c))
        case m: LocalAnonMut => Eval.now(cell(m))
        case _               => super.cheap(e)
      }

      override def lambda(fn: Lambda[A]): Eval[Lambda[A]] = {
        // Captures use this frame. In the new frame arguments shadow self
        // and earlier arguments, in the same order as ToValue.
        var frame = empty
        def param(n: Bindable): Bindable = {
          val fresh = name(n)
          frame = frame.bindRef(Local(n), Local(fresh))
          fresh
        }
        val rec = fn.recursiveName.map(param)
        val args = fn.args.map(param)
        frame.expr(fn.body).map { body =>
          Lambda(fn.captures.map(capture), rec, args, body)
        }
      }

      override protected def exprStep(e: Expr[A]): Eval[Expr[A]] = e match {
        case Let(n, value, in) =>
          // Allocate after the RHS to preserve anonymous numbering order.
          expr(value).flatMap { rhs =>
            val (fresh, inner) = bind(n)
            inner.expr(in).map(finishLet(fresh, rhs, _))
          }
        case LetMut(m, in) =>
          val (fresh, inner) = bindCell(m)
          inner.expr(in).map(LetMut(fresh, _))
        case WhileExpr(cond, effect, result) =>
          (bool(cond), expr(effect)).mapN(WhileExpr(_, _, cell(result)))
        case _ => super.exprStep(e)
      }

      override protected def boolStep(b: BoolExpr[A]): Eval[BoolExpr[A]] = b match {
        case LetBool(n, value, in) =>
          expr(value).flatMap { rhs =>
            val (fresh, inner) = bind(n)
            inner.bool(in).map(LetBool(fresh, rhs, _))
          }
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
