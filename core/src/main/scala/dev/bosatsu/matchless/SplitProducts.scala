package dev.bosatsu.matchless

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all.*
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.{PackageName, StackSafe}
import scala.collection.mutable

/** Scalar replacement for Matchless. Shared cleanup can split direct enum
  * constructors once their tag tests have folded. Final backend planning
  * also handles products, loops and the callee's return convention.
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
  private val MaxFields = 8
  private def supported(size: Int): Boolean = size >= 2 && size <= MaxFields

  // Follow only the result of each branch. Conditions, arguments and let
  // initializers can construct unrelated values.
  @annotation.tailrec
  private def exits[A](todo: List[Expr[A]])(accept: Expr[A] => Boolean): Boolean =
    todo match {
      case Nil => true
      case head :: rest =>
        head match {
          case Let(_, _, tail) => exits(tail :: rest)(accept)
          case LetMut(_, tail) => exits(tail :: rest)(accept)
          case Always(_, tail) => exits(tail :: rest)(accept)
          case If(_, t, f)     => exits(t :: f :: rest)(accept)
          case SwitchVariant(_, _, cases, default) =>
            exits(cases.toList.map(_._2) ::: default.toList ::: rest)(accept)
          case leaf => accept(leaf) && exits(rest)(accept)
        }
    }

  // An immediate match needs a nullary tag and slots shared by its arms.
  // After tag folding, projections alone need only immutable fields.
  private final case class EnumLayout(
      tags: List[Int],
      width: Int,
      unpack: Option[Int],
      result: Option[LocalAnonMut],
      projectionOnly: Boolean
  ) {
    def inputs[A](variant: Int, args: NonEmptyList[Expr[A]]): NonEmptyList[Expr[A]] =
      args.head match {
        case App(MakeStruct(_), fs) if unpack.contains(variant) => fs
        case _ => args
      }
  }

  private final class EnumMatch[A](
      val name: Binding,
      family: List[Int],
      rhs: Expr[A],
      direct: Option[MakeEnum],
      val result: Option[LocalAnonMut]
  ) {
    // An ordinary let produces its result directly. A loop produces it
    // at each write to its private result slot, including initialization
    // before a possible zero-trip loop.
    private var sources = if (result.isEmpty) rhs :: Nil else Nil
    def assign(value: Expr[A]): Unit = sources = value :: sources

    private var projections = 0
    private var nested = Option.empty[(Int, Ref)]

    // With a match, even unreachable arms can contain projections. Without
    // one, require every projection to agree with the actual constructor.
    private val width = direct.fold(family.maxOption.getOrElse(0))(_.arity)

    def fresh: Boolean = {
      // Nullary constructors are already immediate. Require at least one
      // allocation to remove before introducing any mutable slots.
      var allocates = false
      width <= MaxFields && exits(sources) {
        case MakeEnum(v, 0, fam) => fam == family && family.lift(v).contains(0)
        case App(MakeEnum(v, n, fam), args) =>
          allocates = true
          fam == family && family.lift(v).contains(n) && args.length == n
        case _ => false
      } && allocates
    }

    def project(v: Int, i: Int, n: Int, fam: List[Int]): Unit =
      if (
        fam == family && i >= 0 && i < n && family.lift(v).contains(n) &&
        direct.forall(_.variant == v)
      )
        projections += 1

    def projectionOnly: Boolean = direct.isDefined

    // Only a surviving match accounts for a tag read. A discarded result
    // can still have fields whose evaluation must be preserved.
    def local(whole: Int): Boolean =
      whole == projections + (if (projectionOnly) 0 else 1)

    // For Some((x, y)), let the product analysis decide whether the
    // pair itself can split. Require one projection of the payload and
    // the same fresh product arity on every exit producing that variant.
    def product(variant: Int, id: Ref): Option[Int] = {
      var size = Option.empty[Int]
      val consistent = projections == 1 && exits(sources) {
        case App(MakeEnum(v, _, _), args) if v == variant =>
          args.head match {
            case App(MakeStruct(n), fs)
                if supported(n) && fs.length == n && size.forall(_ == n) =>
              size = Some(n)
              true
            case _ => false
          }
        case _ => true
      }
      if (consistent && size.isDefined) {
        nested = Some((variant, id))
        size
      }
      else None
    }

    def layout(sizes: Map[Ref, Int]): EnumLayout = {
      val product = nested.flatMap { case (v, id) => sizes.get(id).map((v, _)) }
      EnumLayout(
        family.map(_ => 0),
        product.fold(width)(p => width.max(p._2)),
        product.map(_._1),
        result,
        projectionOnly
      )
    }
  }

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
    * It replaces projection-only products and direct enum constructors
    * with field bindings. Nonescaping enums that still need a tag use
    * a tag and shared payload slots. For loop arguments,
    * the replacement includes the temporaries that stage simultaneous
    * updates. Calls and the function's calling convention stay unchanged.
    *
    * For a backend that supports returning fields directly, first collect
    * each definition's optional `Plan.result`. Then use `Plan.directCalls`
    * with a resolver for those results to map eligible caller bindings to
    * their callees. The map applies only to this plan's expression. Emit
    * each selected call and its projections together with the corresponding
    * callee's worker. All other calls keep the ordinary entry point.
    */
  def plan[A](expr: Expr[A]): Plan[A] =
    new Analysis(expr).plan

  // Most cleanup rounds have no direct enum bindings. Avoid collecting
  // use counts and copy groups for those trees.
  private[matchless] def splitProjections[A](expr: Expr[A]): Expr[A] = {
    val candidate = ExprTraversal.existsValue(expr, enterBodies = true) {
      case Let(_, App(_: MakeEnum, _), _) | LetBool(_, App(_: MakeEnum, _), _) => true
      case _ => false
    }
    if (candidate) new Analysis(expr).splitProjections else expr
  }

  private final class Analysis[A](expr: Expr[A]) {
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

      // A loop argument and its tail-call temporaries must share one
      // representation. Allow only constructors and copies as inputs,
      // and tag tests and projections of a single family as other uses.
      var family = List.empty[Int]
      var enumReads = 0
      var allocates = false
      var canSplitEnum = true

      private def expectFamily(fam: List[Int]): Unit =
        if (family.isEmpty) family = fam
        else if (family != fam) canSplitEnum = false

      def readEnum(fam: List[Int]): Unit = {
        expectFamily(fam)
        enumReads += 1
      }

      def enumSource(value: Expr[A]): Unit = value match {
        case _: Ref => ()
        case MakeEnum(v, 0, fam) if fam.lift(v).contains(0) =>
          expectFamily(fam)
        case App(MakeEnum(v, n, fam), args)
            if fam.lift(v).contains(n) && args.length == n =>
          expectFamily(fam)
          allocates = true
        case _ => canSplitEnum = false
      }

      def expect(n: Int): Unit =
        if (size == 0) size = n
        else if (size != n) boxed = true
    }

    val uses = mutable.LinkedHashMap.empty[Ref, Uses]
    val matches = mutable.Map.empty[Ref, EnumMatch[A]]
    val loopResults = mutable.Map.empty[LocalAnonMut, EnumMatch[A]]
    var payloadReads = List.empty[(Ref, Int, Ref)]
    var largestId = -1L
    def use(id: Ref): Uses =
      uses.getOrElseUpdate(id, {
        id match {
          case LocalAnon(n)    => largestId = largestId.max(n)
          case LocalAnonMut(n) => largestId = largestId.max(n)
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
      u.enumSource(value)

      @annotation.tailrec
      def producer(e: Expr[A]): Expr[A] = e match {
        case Let(_, _, tail) => producer(tail)
        case LetMut(_, tail) => producer(tail)
        case Always(_, tail) => producer(tail)
        case _               => e
      }

      def writeResult(e: Expr[A]): Unit = e match {
        case If(_, _, _) | SwitchVariant(_, _, _, _) =>
          val fresh = exits(e :: Nil) {
            case product @ App(MakeStruct(_), _) =>
              write(id, product)
              !u.boxed
            case _ => false
          }
          if (!fresh) u.boxed = true
        // A matched enum uses the slot as its tag. It is not a copy
        // between two product bindings.
        case WhileExpr(_, _, result) if in.isDefined && !matches.contains(id) =>
          write(id, result)
        case _ => write(id, e)
      }

      // Folding a test can leave only projections of a direct constructor.
      // Other producers still require an immediate match to select an arm.
      val family = in.collect {
        case If(CheckVariantSet(x: Ref, _, _, fam), _, _) if x == id => fam
        case SwitchVariant(x: Ref, fam, _, _) if x == id => fam
      }
      val direct = value match {
        case App(cons: MakeEnum, _) if family.isEmpty => Some(cons)
        case _                                       => None
      }
      family.orElse(direct.map(_.famArities)).foreach { fam =>
        // foldNodes visits this Let before the RHS. A result slot already
        // declared here belongs to an enclosing scope, which could write
        // it again after the loop and invalidate a payload read.
        val result = producer(value) match {
          case WhileExpr(_, _, slot) if !use(slot).declared => Some(slot)
          case _                                           => None
        }
        val candidate = new EnumMatch(name, fam, value, direct, result)
        matches.update(id, candidate)
        result.foreach(slot => loopResults.update(slot, candidate))
      }

      value match {
        case App(Global(k, p, b), args) =>
          u.call = Some((name, Global(k, p, b), args.length))
        case GetEnumElement(src: Ref, v, 0, 1, _) if matches.contains(src) =>
          // Defer this write until all uses of the enum have been counted.
          payloadReads = (src, v, id) :: payloadReads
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
        val u = use(id)
        u.whole -= 1
        u.enumSource(v)
        loopResults.get(id).foreach(_.assign(v))
        write(id, v)
      case (_, Lambda(_, rec, args, _)) =>
        (rec.toList ::: args.toList).foreach { n =>
          val u = declare(Local(n))
          u.boxed = true
          u.canSplitEnum = false
        }
      case (_, CheckVariantSet(id: Ref, _, _, fam)) => use(id).readEnum(fam)
      case (_, SwitchVariant(id: Ref, fam, _, _))   => use(id).readEnum(fam)
      case (_, GetEnumElement(id: Ref, v, i, n, fam)) =>
        if (i >= 0 && i < n && fam.lift(v).contains(n)) use(id).readEnum(fam)
        matches.get(id).foreach(_.project(v, i, n, fam))
      case (_, GetStructElement(id: Ref, index, n)) if index >= 0 && index < n =>
        val u = use(id)
        u.whole -= 1
        u.expect(n)
        u.projected = true
      case _ => ()
    }

    // The product walk discounts aliases and struct projections from
    // whole, so rule those out explicitly before counting enum reads.
    def isolated(u: Uses): Boolean =
      u.declared && !u.rebound && u.copies.isEmpty && !u.projected

    val enums = matches.filter { case (id, candidate) =>
      val u = uses(id)
      // This layout only handles a private result slot. Loop arguments
      // need the separate copy-group analysis below.
      val privateResult = candidate.result.forall { slot =>
        val r = uses(slot)
        isolated(r) && r.whole == 1
      }
      isolated(u) && candidate.local(u.whole) && privateResult && candidate.fresh
    }

    private def replace(
        sizes: Map[Ref, Int],
        layouts: Map[Ref, EnumLayout],
        carried: Map[Ref, List[Int]]
    ): Expr[A] =
      if (sizes.isEmpty && layouts.isEmpty) expr
      else rewrite(expr, sizes, layouts, carried, largestId + 1, uses.contains)

    // Only introduce immutable field bindings here. The next cleanup round
    // can simplify their uses before the function is considered for inlining.
    def splitProjections: Expr[A] = {
      // Unlike a complete top-level definition, a cleanup input can have a
      // free use of the same name, even in the constructor's own arguments.
      def eligible(m: EnumMatch[A]): Boolean =
        m.projectionOnly && StackSafe.onStackOverflow(!Expr.usesBinding(expr, m.name))(false)

      val layouts = enums.iterator.collect {
        case (id, m) if eligible(m) => id -> m.layout(Map.empty)
      }.toMap
      replace(Map.empty, layouts, Map.empty)
    }

    def plan: Plan[A] = {
      // Resolve the deferred writes before considering any alias group.
      // If the enum escapes, its payload must come from the original box.
      payloadReads.foreach { case (src, variant, id) =>
        val dest = uses(id)
        enums.get(src).flatMap(_.product(variant, id)) match {
          case Some(n) =>
            dest.expect(n)
            dest.constructed = true
          case None => dest.boxed = true
        }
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
      // Use the existing simultaneous product updates for loop state. The
      // first field is the tag, followed by the widest variant's payload.
      val carried = Map.newBuilder[Ref, List[Int]]
      uses.foreach {
        case (slot: LocalAnonMut, u) if u.enumReads > 0 && !seen(slot) =>
          val group = component(slot)
          val width = u.family.maxOption.getOrElse(0)
          def compatible(id: Ref): Boolean = {
            val v = uses(id)
            v.declared && !v.rebound && v.canSplitEnum && !v.projected &&
              v.whole == v.enumReads && (v.family.isEmpty || v.family == u.family)
          }
          if (
            supported(width + 1) && group.forall(compatible) &&
            group.exists(uses(_).allocates)
          ) {
            val tags = u.family.map(_ => 0)
            group.foreach { id =>
              split += id -> (width + 1)
              carried += id -> tags
            }
          }
        case _ => ()
      }

      val sizes = split.result()
      val layouts = enums.iterator.map { case (id, m) => id -> m.layout(sizes) }.toMap
      new Plan(replace(sizes, layouts, carried.result()), calls.result())
    }
  }

  private def rewrite[A](
      expr: Expr[A],
      sizes: Map[Ref, Int],
      enums: Map[Ref, EnumLayout],
      carried: Map[Ref, List[Int]],
      first: Long,
      used: Ref => Boolean
  ): Expr[A] = {
    var next = first
    def fresh(): Long = {
      // Decoded IDs can span all of Long. After wrapping past Long.MaxValue
      // we can no longer assume the remaining IDs are free. C uses a single
      // namespace for immutable locals and mutable slots.
      if (next < 0L)
        while (used(LocalAnon(next)) || used(LocalAnonMut(next))) next += 1
      val n = next
      next += 1
      n
    }
    // Allocate names on demand in traversal order, independent of hash order.
    val immutable = mutable.Map.empty[Ref, List[LocalAnon]]
    val slots = mutable.Map.empty[LocalAnonMut, List[LocalAnonMut]]
    def locals(id: Ref): List[LocalAnon] =
      immutable.getOrElseUpdate(id, {
        val width = sizes.getOrElse(id, enums(id).width)
        List.fill(width)(LocalAnon(fresh()))
      })
    def muts(id: LocalAnonMut): List[LocalAnonMut] =
      slots.getOrElseUpdate(id, List.fill(sizes(id))(LocalAnonMut(fresh())))
    def fields(id: Ref): List[CheapExpr[Nothing]] = id match {
      case m: LocalAnonMut => muts(m)
      case _               => locals(id)
    }

    enum Output {
      case Value
      case Product(slots: List[LocalAnonMut])
      case Variant(slots: List[LocalAnonMut], layout: EnumLayout)
    }
    val owners = enums.iterator.flatMap { case (id, layout) =>
      layout.result.map(_ -> id)
    }.toMap
    val payloads = mutable.Map.empty[Ref, List[LocalAnonMut]]
    def payload(id: Ref): List[LocalAnonMut] =
      payloads.getOrElseUpdate(id, List.fill(enums(id).width)(LocalAnonMut(fresh())))
    def readPayload(id: Ref): List[CheapExpr[Nothing]] =
      if (enums(id).projectionOnly) locals(id) else payload(id)

    def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = Eval.defer {
      e match {
        case GetStructElement(id: Ref, i, _) if sizes.contains(id) =>
          Eval.now(fields(id)(i))
        case GetStructElement(a, i, n) => cheap(a).map(GetStructElement(_, i, n))
        case GetEnumElement(id: Ref, _, i, _, _) if carried.contains(id) =>
          Eval.now(fields(id)(i + 1))
        case GetEnumElement(id: Ref, _, i, _, _) if enums.contains(id) =>
          Eval.now(readPayload(id)(i))
        case GetEnumElement(a, v, i, n, fam) =>
          cheap(a).map(GetEnumElement(_, v, i, n, fam))
        case _ => Eval.now(e)
      }
    }

    // Padding initializes every field and drops the previous payload
    // when switching to a smaller variant.
    def variantFields(id: Ref, v: Int, vs: List[Expr[A]]): List[Expr[A]] =
      MakeEnum(v, 0, carried(id)) :: vs.padTo(sizes(id) - 1, Expr.UnitExpr)

    def values(dest: Ref, rhs: Expr[A]): Eval[List[Expr[A]]] = rhs match {
      case MakeEnum(v, 0, _) => Eval.now(variantFields(dest, v, Nil))
      case App(MakeEnum(v, _, _), args) =>
        args.toList.traverse(loop).map(variantFields(dest, v, _))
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
      def bindFields(vs: List[Expr[A]]) =
        (Nil, locals(id).map(Left(_)).zip(vs))

      if (enums.contains(id)) {
        val layout = enums(id)
        rhs match {
          case App(MakeEnum(v, _, _), args) if layout.projectionOnly =>
            // Bind in constructor order, even for repeated or reordered reads.
            layout.inputs(v, args).toList.traverse(loop).map(bindFields)
          case _ =>
            val ms = payload(id)
            loopInto(rhs, Output.Variant(ms, layout)).map(tag => (ms, (name, tag) :: Nil))
        }
      }
      else if (!sizes.contains(id)) loop(rhs).map(v => (Nil, (name, v) :: Nil))
      else rhs match {
        case GetEnumElement(src: Ref, _, _, _, _) =>
          Eval.now(bindFields(readPayload(src)))
        case If(_, _, _) | SwitchVariant(_, _, _, _) =>
          // Evaluate the branch once. It writes the first n-1 fields into
          // fresh slots and returns the last, preserving left-to-right order.
          // Bind the result before reading the slots in the shared continuation.
          val names = locals(id)
          val prefix = names.init.map(Left(_))
          val out = prefix.map(_ => LocalAnonMut(fresh()))
          loopInto(rhs, Output.Product(out)).map { last =>
            (out, (Left(names.last), last) :: prefix.zip(out))
          }
        case _ => values(id, rhs).map(bindFields)
      }
    }

    def bool(b: BoolExpr[A]): Eval[BoolExpr[A]] = Eval.defer {
      b match {
        case Compare(domain, a, r, b) => (cheap(a), cheap(b)).mapN(Compare(domain, _, r, _))
        case EqualsNat(a, n) => cheap(a).map(EqualsNat(_, n))
        case CheckVariantSet(id: Ref, vs, _, _) if carried.contains(id) =>
          Eval.now(CheckVariantSet(fields(id).head, vs, None, carried(id)))
        case CheckVariantSet(id: Ref, vs, _, _) if enums.contains(id) =>
          Eval.now(CheckVariantSet(id, vs, None, enums(id).tags))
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
        case v: StringTest[A] => v.traverseInputs(cheap)
        case SetMut(id, rhs) if owners.contains(id) =>
          // Keep the original slot and WhileExpr for the tag. The payload
          // slots enclose the let, so writes stay in scope at each exit
          // and the match can read them after the loop's private lets end.
          val owner = owners(id)
          loopInto(rhs, Output.Variant(payload(owner), enums(owner))).map(SetMut(id, _))
        case SetMut(id, rhs) if sizes.contains(id) =>
          // A later field can read any old slot, as in (p.second, p.first).
          // Snapshot the entire right hand side before the first write.
          values(id, rhs).map { vs =>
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

    def loop(e: Expr[A]): Eval[Expr[A]] = loopInto(e, Output.Value)

    // Only result positions checked by exits inherit the output slots.
    // Conditions, let initializers and constructor arguments start afresh.
    def loopInto(e: Expr[A], out: Output): Eval[Expr[A]] = Eval.defer {
      e match {
        case c: CheapExpr[A] => cheap(c)
        case Lambda(cs, rec, args, body) =>
          loop(body).map(Lambda(cs, rec, args, _))
        case WhileExpr(c, effect, result) =>
          (bool(c), loop(effect)).mapN(WhileExpr(_, _, result))
        case App(MakeStruct(n), args) =>
          args.traverse(loop).map { vs =>
            out match {
              case Output.Product(ms) => Always.setAll(ms.zip(vs.init), vs.last)
              case _                  => App(MakeStruct(n), vs)
            }
          }
        case MakeEnum(v, 0, _) =>
          out match {
            case Output.Variant(_, layout) => Eval.now(MakeEnum(v, 0, layout.tags))
            case _                         => Eval.now(e)
          }
        case App(fn @ MakeEnum(v, _, _), args) =>
          out match {
            case Output.Variant(ms, layout) =>
              // Only the selected variant can read these slots. Write all
              // its fields in source order before publishing the tag.
              layout.inputs(v, args).traverse(loop).map { vs =>
                val tag = MakeEnum(v, 0, layout.tags)
                if (layout.result.isDefined && vs.tail.nonEmpty) {
                  // A later field can itself write the result slot. Finish
                  // evaluating the outer assignment before publishing it.
                  val saved = vs.toList.map(_ => LocalAnon(fresh()))
                  Let.bindAnons(saved.zip(vs.toList), Always.setAll(ms.zip(saved), tag))
                }
                else Always.setAll(ms.zip(vs.toList), tag)
              }
            case _ => args.traverse(loop).map(App(fn, _))
          }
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
          val (tag, family) = on match {
            case id: Ref if carried.contains(id) => (fields(id).head, carried(id))
            case id: Ref if enums.contains(id)   => (id, enums(id).tags)
            case _                               => (on, fam)
          }
          (cheap(tag), cases.traverse { case (v, branch) =>
            loopInto(branch, out).map((v, _))
          }, default.traverse(loopInto(_, out))).mapN(SwitchVariant(_, family, _, _))
        // Lowering already saves tail-call arguments in immutable lets.
        // Preserve the assignment chain recognized by loop optimizations.
        case Always(SetMut(id, src: Ref), in) if sizes.contains(id) =>
          loopInto(in, out).map(Always.setAll(muts(id).zip(fields(src)), _))
        case Always(c, in) => (bool(c), loopInto(in, out)).mapN(Always(_, _))
        case v: StringSlice[A] => v.traverseInputs(cheap)
        case PrevNat(of)   => loop(of).map(PrevNat(_))
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat => Eval.now(e)
      }
    }

    loop(expr).value
  }
}
