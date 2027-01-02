package dev.bosatsu.matchless

import Expr.{foldApp2, isIdentity}
import dev.bosatsu.{
  InSetCompiler,
  PackageName,
  StringUtil,
  Value
}
import cats.{Eval, Functor}
import cats.data.NonEmptyList
import dev.bosatsu.BosatsuInt.compare
import java.lang.Long as JLong
import scala.collection.immutable.SortedMap

import Value._

/** Evaluates Matchless by compiling each expression to a tree of closures.
  *
  * A Matchless closure copies what it captures, so no variable is shared
  * between two calls. Each call therefore keeps its variables in an array of
  * its own, the frame, and the compiler replaces every variable by its index
  * in the frame.
  */
object ToValue {
  def traverse[F[_]: Functor, A](
      me: F[Expr[A]]
  )(resolve: (A, PackageName, Name) => Eval[Value]): F[Eval[Value]] = {
    val env = new Impl.Env(resolve)

    // Most programs use a small part of the packages they import, so nothing
    // is compiled before it is needed.
    Functor[F].map(me)(expr => Eval.later(env.evaluate(expr)))
  }

  private object Impl {
    // Only the interpreter sees these UTF-16 offsets. Keep cursors in
    // ordinary cells distinct from Bosatsu integers, just like scratch slots.
    private final case class Cursor(offset: Int)
    private val cursorZero = ExternalValue(Cursor(0))

    private val zeroNat: Value = VInt.Zero
    private val succNat: Value = FnValue.fn1(VInt.increment(_))

    // A constructor that is used as a function. Env.construct compiles the
    // usual case, a constructor that is applied.
    private def makeCons(c: ConsExpr): Value =
      c match {
        case MakeEnum(variant, arity, _) =>
          if (arity == 0) SumValue(variant, UnitValue)
          else FnValue(args => SumValue(variant, ProductValue.fromNonEmptyList(args)))
        case MakeStruct(arity) =>
          if (arity == 0) UnitValue
          else FnValue(ProductValue.fromNonEmptyList(_))
        case ZeroNat => zeroNat
        case SuccNat => succNat
      }

    private case object Uninitialized
    private val uninit: Value = ExternalValue(Uninitialized)

    /** The variables of one call: what the function captured, then its own name
      * if it is recursive, then its arguments, then what its body binds.
      */
    private type Frame = Array[Value]

    // Compiled code. These are traits and not function types, because calling
    // a function type casts the frame and boxes a Boolean or an Int.
    private trait Code {
      def run(frame: Frame): Value
    }
    private trait Cond {
      def run(frame: Frame): Boolean
    }
    private trait Text {
      def run(frame: Frame): String
    }
    // The next three also use the private cells of a cursor block.
    private trait Position {
      def run(frame: Frame, scratch: Array[Int]): Int
    }
    private trait SetPosition {
      def run(frame: Frame, scratch: Array[Int], position: Int): Unit
    }
    private trait Step {
      def run(frame: Frame, scratch: Array[Int]): Boolean
    }

    /** The result of compiling an expression: a constant, or code to run. */
    private enum Compiled[+A, +R] {
      case Static(value: A) extends Compiled[A, Nothing]
      case Dynamic(code: R) extends Compiled[Nothing, R]
    }
    import Compiled.{Dynamic, Static}

    private type CompiledValue = Compiled[Value, Code]
    private type CompiledBool = Compiled[Boolean, Cond]

    private def codeOf(c: CompiledValue): Code =
      c match {
        case Static(v)     => _ => v
        case Dynamic(code) => code
      }

    private def condOf(c: CompiledBool): Cond =
      c match {
        case Static(b)     => _ => b
        case Dynamic(cond) => cond
      }

    // These are inline so that each use has code of its own. Otherwise all of
    // them would share one call to a function that the JIT can't predict.
    private inline def mapValue(c: CompiledValue)(
        inline fn: Value => Value
    ): CompiledValue =
      c match {
        case Static(v)     => Static(fn(v))
        case Dynamic(code) => Dynamic(frame => fn(code.run(frame)))
      }

    private inline def testValue(c: CompiledValue)(
        inline fn: Value => Boolean
    ): CompiledBool =
      c match {
        case Static(v)     => Static(fn(v))
        case Dynamic(code) => Dynamic(frame => fn(code.run(frame)))
      }

    // A value that doesn't depend on the frame. It is computed when it is
    // first needed, and then kept.
    private final class Once(compute: => Value) extends Code {
      private lazy val value: Value = compute
      def run(frame: Frame): Value = value
    }

    /** Records how many slots the frame of one function needs. */
    private final class FrameSize(initial: Int) {
      private var size = initial
      def get: Int = size
      def include(index: Int): Unit =
        if (index >= size) size = index + 1
    }

    /** The slots of the variables in scope. A binding takes the next free slot,
      * so bindings that are never in scope together can share one.
      */
    private final case class Vars(
        named: SortedMap[Name, Int],
        anon: SortedMap[Long, Int],
        muts: SortedMap[Long, Int],
        captured: Int,
        next: Int,
        size: FrameSize
    ) {
      private def advance: Vars = {
        size.include(next)
        copy(next = next + 1)
      }

      def bind(name: Name): Vars =
        advance.copy(named = named.updated(name, next))

      def bindEither(name: Either[LocalAnon, Name]): Vars =
        name match {
          case Right(b)            => bind(b)
          case Left(LocalAnon(id)) => advance.copy(anon = anon.updated(id, next))
        }

      def bindMut(m: LocalAnonMut): Vars =
        advance.copy(muts = muts.updated(m.ident, next))

      def slot(c: Capture): Int =
        c match {
          case Local(b)         => named.getOrElse(b, unbound(b.asString))
          case LocalAnon(id)    => anon.getOrElse(id, unbound(s"anon $id"))
          case ClosureSlot(idx) =>
            if (idx < captured) idx else unbound(s"closure slot $idx")
        }

      def slot(m: LocalAnonMut): Int =
        muts.getOrElse(m.ident, unbound(s"mut ${m.ident}"))

      // Every variable in Matchless is bound, so this is a compiler bug.
      private def unbound(what: String): Nothing = {
        val names = named.keysIterator.map(_.asString).toList
        sys.error(
          s"no binding for $what. locals: $names, anons: ${anon.keys.toList}, muts: ${muts.keys.toList}, closure slots: $captured"
        )
      }
    }

    private object Vars {
      def captured(count: Int): Vars =
        Vars(
          SortedMap.empty,
          SortedMap.empty,
          SortedMap.empty,
          count,
          count,
          new FrameSize(count)
        )
    }

    private final class FnCode(val arity: Int, val frameSize: Int, val body: Code)

    // captured fills the start of each frame.
    private final class Closure(code: FnCode, captured: Array[Value]) extends Fn {
      private def newFrame(args: Int): Frame = {
        if (args != code.arity) FnValue.wrongArity(code.arity, args)
        val frame = new Array[Value](code.frameSize)
        var i = 0
        while (i < captured.length) {
          frame(i) = captured(i)
          i += 1
        }
        frame
      }

      override def apply(a: Value): Value = {
        val frame = newFrame(1)
        frame(captured.length) = a
        code.body.run(frame)
      }

      override def apply(a: Value, b: Value): Value = {
        val frame = newFrame(2)
        val i = captured.length
        frame(i) = a
        frame(i + 1) = b
        code.body.run(frame)
      }

      override def apply(a: Value, b: Value, c: Value): Value = {
        val frame = newFrame(3)
        val i = captured.length
        frame(i) = a
        frame(i + 1) = b
        frame(i + 2) = c
        code.body.run(frame)
      }

      def apply(args: NonEmptyList[Value]): Value = {
        val frame = newFrame(args.length)
        var i = captured.length
        args.iterator.foreach { a =>
          frame(i) = a
          i += 1
        }
        code.body.run(frame)
      }
    }

    class Env[F](resolve: (F, PackageName, Name) => Eval[Value]) {

      def evaluate(expr: Expr[F]): Value = {
        val vars = Vars.captured(0)
        compile(expr, vars) match {
          case Static(value) => value
          case Dynamic(code) => code.run(new Array[Value](vars.size.get))
        }
      }

      private inline def compareWith(left: CompiledValue, right: CompiledValue)(
          inline test: (Value, Value) => Boolean
      ): CompiledBool =
        (left, right) match {
          case (Static(l), Static(r)) => Static(test(l, r))
          // comparing with a literal is very common
          case (Dynamic(lhs), Static(r)) =>
            Dynamic(frame => test(lhs.run(frame), r))
          case _ =>
            val lhs = codeOf(left)
            val rhs = codeOf(right)
            Dynamic { frame =>
              val l = lhs.run(frame)
              val r = rhs.run(frame)
              test(l, r)
            }
        }

      private def compare(
          domain: BuiltinCompareDomain,
          left: CompiledValue,
          rel: CompareRel,
          right: CompiledValue
      ): CompiledBool =
        domain match {
          case BuiltinCompareDomain.IntDomain =>
            compareWith(left, right) { (l, r) =>
              rel.holds(VInt.get(l).compare(VInt.get(r)))
            }
          case BuiltinCompareDomain.Int64Domain =>
            compareWith(left, right) { (l, r) =>
              rel.holds(JLong.compare(VInt64.get(l), VInt64.get(r)))
            }
          case BuiltinCompareDomain.Float64Domain =>
            compareWith(left, right) { (l, r) =>
              rel.compareFloat64(VFloat.get(l), VFloat.get(r))
            }
          case BuiltinCompareDomain.CharDomain =>
            // a Char is a String with one code point
            compareWith(left, right) { (l, r) =>
              rel.holds(
                Integer.compare(Str.get(l).codePointAt(0), Str.get(r).codePointAt(0))
              )
            }
          case BuiltinCompareDomain.StringDomain =>
            compareWith(left, right) { (l, r) =>
              rel.holds(StringUtil.codePointCompare(Str.get(l), Str.get(r)))
            }
        }

      private def compileLambda(fn: Lambda[F], vars: Vars): CompiledValue = {
        val inner = Vars.captured(fn.captures.length)
        val withSelf = fn.recursiveName.fold(inner)(inner.bind(_))
        val withArgs = fn.args.foldLeft(withSelf)(_.bind(_))
        val body = codeOf(compile(fn.body, withArgs))
        val code = new FnCode(fn.args.length, withArgs.size.get, body)

        val captures = fn.captures.iterator.map(vars.slot(_)).toArray
        val size = captures.length
        val recursive = fn.recursiveName.isDefined

        def closure(frame: Frame): Value = {
          val captured = new Array[Value](withSelf.next)
          var i = 0
          while (i < size) {
            captured(i) = frame(captures(i))
            i += 1
          }
          val result = FnValue.fromFn(new Closure(code, captured))
          if (recursive) captured(size) = result
          result
        }

        // we can allocate once if there is no closure
        if (size == 0) Static(closure(Array.empty[Value]))
        else Dynamic(closure(_))
      }

      // Compile each operation once. Scans call String's UTF-16 primitives
      // directly, without an argument list or a partition object per attempt.
      private def stringAt(e: Expr[F], vars: Vars): Text = {
        val code = codeOf(compile(e, vars))
        frame =>
          code.run(frame) match {
            case ExternalValue(str: String) => str
            case other => sys.error(s"expected string, got ${other.show}")
          }
      }

      import CursorBlock.Slots

      private def position(e: CheapExpr[F], vars: Vars, slots: Slots): Position =
        e match {
          case m: LocalAnonMut if slots.contains(m) =>
            val i = slots(m)
            (_, scratch) => scratch(i)
          case CursorZero => (_, _) => 0
          case _ =>
            val code = codeOf(compile(e, vars))
            (frame, _) =>
              code.run(frame) match {
                case ExternalValue(Cursor(i)) => i
                case other => sys.error(s"expected position, got ${other.show}")
              }
        }

      private def setPosition(
          out: Option[LocalAnonMut],
          vars: Vars,
          slots: Slots
      ): SetPosition =
        out match {
          case None => (_, _, _) => ()
          case Some(m) if slots.contains(m) =>
            val i = slots(m)
            (_, scratch, pos) => scratch(i) = pos
          case Some(m) =>
            val i = vars.slot(m)
            (frame, _, pos) => frame(i) = ExternalValue(Cursor(pos))
        }

      private def stringTest(
          test: StringTest[F],
          vars: Vars,
          slots: Slots
      ): Step = {
        val subject = stringAt(test.str, vars)
        val start = position(test.start, vars, slots)

        test match {
          case StringFind(mode, _, _, limit, lit, at, end) =>
            val bound = limit.map(position(_, vars, slots))
            val setStart = setPosition(at, vars, slots)
            val setEnd = setPosition(end, vars, slots)
            (frame, scratch) => {
              val str = subject.run(frame)
              val i = start.run(frame, scratch)
              val last = bound.fold(str.length)(_.run(frame, scratch)) - lit.length
              val pos =
                if (i > last) -1
                else mode match {
                  case StringFindMode.Prefix => if (str.startsWith(lit, i)) i else -1
                  case StringFindMode.Suffix => if (str.startsWith(lit, last)) last else -1
                  case StringFindMode.Anywhere => str.indexOf(lit, i)
                }
              val hit = pos >= 0 && pos <= last
              if (hit) {
                setStart.run(frame, scratch, pos)
                setEnd.run(frame, scratch, pos + lit.length)
              }
              hit
            }
          case StringNext(mode, _, _, ch, end) =>
            val chSlot = ch.map(vars.slot(_))
            val setEnd = setPosition(end, vars, slots)
            val exact = mode == StringNextMode.RequireEnd
            (frame, scratch) => {
              val str = subject.run(frame)
              val i = start.run(frame, scratch)
              if (i >= str.length) false
              else {
                val j = i + Character.charCount(str.codePointAt(i))
                val hit = !exact || j == str.length
                if (hit) {
                  chSlot.foreach(c => frame(c) = Str(str.substring(i, j)))
                  setEnd.run(frame, scratch, j)
                }
                hit
              }
            }
        }
      }

      private def cursorBlock(plan: CursorBlock.Plan[F], vars: Vars): Cond = {
        val program = plan.steps.iterator.map[Step] {
          case CursorBlock.Step.Test(t, slots) => stringTest(t, vars, slots)
          case CursorBlock.Step.Slice(m, slice, slots) =>
            val dest = vars.slot(m)
            val subject = stringAt(slice.str, vars)
            val start = position(slice.start, vars, slots)
            val end = slice.end.map(position(_, vars, slots))
            (frame, scratch) => {
              val text = subject.run(frame)
              frame(dest) = Str(
                text.substring(
                  start.run(frame, scratch),
                  end.fold(text.length)(_.run(frame, scratch))
                )
              )
              true
            }
        }.toArray
        val size = plan.slotCount
        frame => {
          val scratch = new Array[Int](size)
          var i = 0
          while (i < program.length && program(i).run(frame, scratch)) i += 1
          i == program.length
        }
      }

      // Clear the cells each time they come into scope, so that no read can
      // see what an earlier iteration of a loop left in them.
      private def clearCells(frame: Frame, start: Int, end: Int): Unit = {
        var i = start
        while (i < end) {
          frame(i) = uninit
          i += 1
        }
      }

      // The EDN forms let, and, cond and do each unpack a flat sequence
      // into nested nodes. Compile and execute those sequences iteratively.
      // Keep the direct closures below for the common single-step cases.
      private def bindings[A](root: A, vars: Vars)(
          split: A => Option[(Either[LocalAnon, Name], Expr[F], A)]
      ): (Frame => Unit, A, Vars) = {
        val inits = Array.newBuilder[Code]
        @annotation.tailrec
        def loop(node: A, scope: Vars): (A, Vars) =
          split(node) match {
            case Some((name, value, rest)) =>
              inits += codeOf(compile(value, scope))
              loop(rest, scope.bindEither(name))
            case None => (node, scope)
          }
        val (body, inner) = loop(root, vars)
        val values = inits.result()
        // Each binding takes the next slot, after evaluating its initializer
        // in the previous scope. A nested initializer can reuse that slot.
        val start = vars.next
        def init(frame: Frame): Unit = {
          var i = 0
          while (i < values.length) {
            frame(start + i) = values(i).run(frame)
            i += 1
          }
        }
        (init, body, inner)
      }

      private def conjunction(root: And[F], vars: Vars): Cond = {
        val tests = Array.newBuilder[Cond]
        @annotation.tailrec
        def loop(todo: List[BoolExpr[F]]): Unit = todo match {
          case And(l, r) :: rest => loop(l :: r :: rest)
          case test :: rest =>
            tests += condOf(compileBool(test, vars))
            loop(rest)
          case Nil => ()
        }
        loop(root :: Nil)
        val checks = tests.result()
        frame => {
          var i = 0
          while (i < checks.length && checks(i).run(frame)) i += 1
          i == checks.length
        }
      }

      private def branches(root: If[F], vars: Vars): CompiledValue = {
        val (pairs, last) = root.flatten
        val cases = Array.newBuilder[(Cond, Code)]
        @annotation.tailrec
        def loop(rest: List[(BoolExpr[F], Expr[F])]): CompiledValue = rest match {
          case (test, yes) :: tail =>
            compileBool(test, vars) match {
              case Static(true)  => compile(yes, vars)
              case Static(false) => loop(tail)
              case Dynamic(cond) =>
                cases += ((cond, codeOf(compile(yes, vars))))
                loop(tail)
            }
          case Nil => compile(last, vars)
        }
        val fallback = loop(pairs.toList)
        val choices = cases.result()
        if (choices.isEmpty) fallback
        else {
          val default = codeOf(fallback)
          Dynamic { frame =>
            var i = 0
            while (i < choices.length && !choices(i)._1.run(frame)) i += 1
            if (i == choices.length) default.run(frame)
            else choices(i)._2.run(frame)
          }
        }
      }

      private def effects(root: Always[F], vars: Vars): Code = {
        val steps = Array.newBuilder[Cond]
        @annotation.tailrec
        def loop(node: Expr[F]): Code = node match {
          case Always(cond, rest) =>
            steps += condOf(compileBool(cond, vars))
            loop(rest)
          case result => codeOf(compile(result, vars))
        }
        val result = loop(root)
        val checks = steps.result()
        frame => {
          var i = 0
          while (i < checks.length) {
            assert(checks(i).run(frame))
            i += 1
          }
          result.run(frame)
        }
      }

      // running a condition can write to cells
      private def compileBool(ix: BoolExpr[F], vars: Vars): CompiledBool =
        ix match {
          case t: StringTest[F] =>
            val test = stringTest(t, vars, Map.empty)
            Dynamic(test.run(_, Array.emptyIntArray))
          case Compare(domain, left, rel, right) =>
            compare(domain, compile(left, vars), rel, compile(right, vars))
          case EqualsNat(nat, zeroOrSucc) =>
            val n = compile(nat, vars)
            if (zeroOrSucc.isZero) testValue(n)(v => VInt.isZero(v))
            else testValue(n)(v => !VInt.isZero(v))
          case TrueConst        => Static(true)
          case both @ And(_: And[F], _) => Dynamic(conjunction(both, vars))
          case both @ And(_, _: And[F]) => Dynamic(conjunction(both, vars))
          case And(left, right) =>
            val l = condOf(compileBool(left, vars))
            val r = condOf(compileBool(right, vars))
            Dynamic(frame => l.run(frame) && r.run(frame))
          case CheckVariantSet(enumV, NonEmptyList(idx, Nil), _, _) =>
            testValue(compile(enumV, vars))(v => v.asSum.variant == idx)
          case CheckVariantSet(enumV, idxs, _, famArities) =>
            val inSet = InSetCompiler.compile(famArities.length, idxs)
            testValue(compile(enumV, vars))(v => InSetCompiler.eval(inSet, v.asSum.variant))
          case SetMut(mut, expr) =>
            val slot = vars.slot(mut)
            val value = codeOf(compile(expr, vars))
            Dynamic { frame =>
              frame(slot) = value.run(frame)
              true
            }
          case seq @ LetBool(_, _, _: LetBool[F]) =>
            val (init, tail, inner) = bindings[BoolExpr[F]](seq, vars) {
              case LetBool(name, value, in) => Some((name, value, in))
              case _ => None
            }
            val body = condOf(compileBool(tail, inner))
            Dynamic { frame =>
              init(frame)
              body.run(frame)
            }
          case LetBool(name, value, in) =>
            val slot = vars.next
            val init = compile(value, vars)
            (init, compileBool(in, vars.bindEither(name))) match {
              case (Static(_), result @ Static(_)) => result
              // A constant body needs no binding, but the initializer can
              // write cells.
              case (Dynamic(code), Static(result)) =>
                Dynamic { frame =>
                  code.run(frame): Unit
                  result
                }
              case (_, Dynamic(body)) =>
                val code = codeOf(init)
                Dynamic { frame =>
                  frame(slot) = code.run(frame)
                  body.run(frame)
                }
            }
          case lm @ LetMutBool(_, _) =>
            val (cells, in) = lm.flatten
            val block = in match {
              case And(_: StringTest[F], _) => CursorBlock.plan(lm)
              case _                        => None
            }
            block match {
              case Some(plan) => Dynamic(cursorBlock(plan, vars))
              case None       =>
                val inner = cells.foldLeft(vars)(_.bindMut(_))
                val body = condOf(compileBool(in, inner))
                Dynamic { frame =>
                  clearCells(frame, vars.next, inner.next)
                  body.run(frame)
                }
            }
        }

      // Evaluate the function, then its arguments in order.
      private def call(fn: Code, args: NonEmptyList[Code]): Code =
        args match {
          case NonEmptyList(a, Nil) =>
            frame => {
              val f = fn.run(frame).asFn
              f(a.run(frame))
            }
          case NonEmptyList(a, b :: Nil) =>
            frame => {
              val f = fn.run(frame).asFn
              val av = a.run(frame)
              f(av, b.run(frame))
            }
          case NonEmptyList(a, b :: c :: Nil) =>
            frame => {
              val f = fn.run(frame).asFn
              val av = a.run(frame)
              val bv = b.run(frame)
              f(av, bv, c.run(frame))
            }
          case _ =>
            frame => {
              val f = fn.run(frame).asFn
              f(args.map(_.run(frame)))
            }
        }

      private def construct(cons: ConsExpr, args: NonEmptyList[Code]): Code =
        cons match {
          case MakeEnum(index, _, _) =>
            val variant = Variant(index)
            args match {
              case NonEmptyList(a, Nil)      => frame => variant(a.run(frame))
              case NonEmptyList(a, b :: Nil) =>
                frame => variant(a.run(frame), b.run(frame))
              case _ =>
                val fields = args.iterator.toArray
                frame => variant.tabulate(fields.length)(i => fields(i).run(frame))
            }
          case MakeStruct(_) =>
            args match {
              case NonEmptyList(a, b :: Nil) =>
                frame => ProductValue(a.run(frame), b.run(frame))
              case _ =>
                val fields = args.iterator.toArray
                frame =>
                  ProductValue.tabulate(fields.length)(i => fields(i).run(frame))
            }
          case SuccNat =>
            val prev = args.head
            frame => VInt.increment(prev.run(frame))
          case ZeroNat =>
            // $COVERAGE-OFF$ zero is not a function
            sys.error(s"nat/zero applied to ${args.length} arguments")
            // $COVERAGE-ON$
        }

      private def compileApp(
          fn: Expr[F],
          args: NonEmptyList[CompiledValue],
          vars: Vars
      ): CompiledValue = {
        val constants = args.traverse {
          case Static(a)  => Some(a)
          case Dynamic(_) => None
        }
        fn match {
          case cons: ConsExpr =>
            constants.fold(Dynamic(construct(cons, args.map(codeOf(_))))) {
              values => Static(makeCons(cons).applyAll(values))
            }
          case _ =>
            (compile(fn, vars), constants) match {
              // This can take a long time, and this code might never run.
              case (Static(f), Some(values)) =>
                Dynamic(new Once(f.applyAll(values)))
              case (f, _) =>
                Dynamic(call(codeOf(f), args.map(codeOf(_))))
            }
        }
      }

      // Compiling or running longer spines as nested calls could overflow the
      // stack.
      private val maxNestedSpine = 32

      // stepsRev has the functions and left arguments, innermost first.
      @annotation.tailrec
      private def compileSpine(
          stepsRev: List[(Expr[F], CompiledValue)],
          size: Int,
          tail: CompiledValue,
          vars: Vars
      ): CompiledValue =
        (stepsRev, tail) match {
          case (Nil, _)                                                 => tail
          case ((fn: ConsExpr, arg @ Static(_)) :: rest, Static(_)) =>
            compileSpine(rest, size - 1, compileApp(fn, NonEmptyList(arg, tail :: Nil), vars), vars)
          case ((fn, arg) :: rest, _) if size <= maxNestedSpine =>
            compileSpine(rest, size - 1, compileApp(fn, NonEmptyList(arg, tail :: Nil), vars), vars)
          case _ =>
            val steps = stepsRev.reverse
            val fns = steps.iterator.map { case (fn, _) => codeOf(compile(fn, vars)) }.toArray
            val args = steps.iterator.map { case (_, arg) => codeOf(arg) }.toArray
            val last = codeOf(tail)
            Dynamic { frame =>
              // Evaluate function and left argument before descending into
              // the right argument. Apply the functions on the way back out.
              val fnValues = new Array[Value](fns.length)
              val argValues = new Array[Value](fns.length)
              var i = 0
              while (i < fns.length) {
                fnValues(i) = fns(i).run(frame)
                argValues(i) = args(i).run(frame)
                i += 1
              }
              var result = last.run(frame)
              while (i > 0) {
                i -= 1
                result = fnValues(i).asFn(argValues(i), result)
              }
              result
            }
        }

      private def compileSwitch(
          switch: SwitchVariant[F],
          vars: Vars
      ): CompiledValue = {
        val on = codeOf(compile(switch.on, vars))
        val size = switch.famArities.length
        val default = switch.default.map(d => codeOf(compile(d, vars)))
        // Keep variant dispatch O(1) while preserving explicit default fallback.
        val branches = Array.tabulate[Code](size) { variant =>
          default.getOrElse { _ =>
            throw new IllegalStateException(
              s"SwitchVariant missing case for variant=$variant in family size=$size"
            )
          }
        }
        switch.cases.iterator.foreach { case (variant, branch) =>
          branches(variant) = codeOf(compile(branch, vars))
        }

        Dynamic { frame =>
          val variant = on.run(frame).asSum.variant
          if ((variant >= 0) && (variant < size)) branches(variant).run(frame)
          else
            throw new IllegalStateException(
              s"SwitchVariant variant out of bounds: variant=$variant, family size=$size"
            )
        }
      }

      private def compile(me: Expr[F], vars: Vars): CompiledValue =
        me match {
          case fn: Lambda[F] =>
            if (isIdentity(fn)) Static(FnValue.identity)
            else compileLambda(fn, vars)
          case WhileExpr(cond, effect, result) =>
            // conditions are never static
            // or a previous optimization/normalization
            // has failed
            val condC = condOf(compileBool(cond, vars))
            val effectC = codeOf(compile(effect, vars))
            val slot = vars.slot(result)
            Dynamic { frame =>
              while (condC.run(frame)) {
                effectC.run(frame): Unit
              }
              frame(slot)
            }
          case Global(f, p, n) =>
            // this has to be lazy because it could be
            // in this package, which isn't complete yet
            Dynamic(new Once(resolve(f, p, n).value))
          case c: Capture =>
            val slot = vars.slot(c)
            Dynamic(frame => frame(slot))
          case m: LocalAnonMut =>
            val slot = vars.slot(m)
            Dynamic(frame => frame(slot))
          case StringSlice(str, start, end) =>
            val subject = stringAt(str, vars)
            val i = position(start, vars, Map.empty)
            val j = end.map(position(_, vars, Map.empty))
            Dynamic { frame =>
              val text = subject.run(frame)
              val scratch = Array.emptyIntArray
              Str(
                text.substring(
                  i.run(frame, scratch),
                  j.fold(text.length)(_.run(frame, scratch))
                )
              )
            }
          case app @ App(_, NonEmptyList(_, App(_, NonEmptyList(_, _ :: Nil)) :: Nil)) =>
            val ((stepsRev, size), tail) =
              foldApp2(app, (List.empty[(Expr[F], CompiledValue)], 0)) {
                case ((acc, size), fn, arg) =>
                  ((fn, compile(arg, vars)) :: acc, size + 1)
              }
            compileSpine(stepsRev, size, compile(tail, vars), vars)
          case App(fn, args) =>
            // TODO: App(lambda(while
            // can be optimized into a while
            // loop, but there isn't any prior optimization
            // that would do this.... maybe it should
            // be in Matchless
            compileApp(fn, args.map(compile(_, vars)), vars)
          case seq @ Let(_, _, _: Let[F]) =>
            val (init, tail, inner) = bindings[Expr[F]](seq, vars) {
              case Let(name, value, in) => Some((name, value, in))
              case _ => None
            }
            val body = codeOf(compile(tail, inner))
            Dynamic { frame =>
              init(frame)
              body.run(frame)
            }
          case Let(name, value, in) =>
            val slot = vars.next
            val init = compile(value, vars)
            (init, compile(in, vars.bindEither(name))) match {
              case (Static(_), result @ Static(_)) => result
              // as in LetBool
              case (Dynamic(code), Static(result)) =>
                Dynamic { frame =>
                  code.run(frame): Unit
                  result
                }
              case (_, Dynamic(body)) =>
                val code = codeOf(init)
                Dynamic { frame =>
                  frame(slot) = code.run(frame)
                  body.run(frame)
                }
            }
          case lm @ LetMut(_, _) =>
            val (cells, in) = lm.flatten
            val inner = cells.foldLeft(vars)(_.bindMut(_))
            val body = codeOf(compile(in, inner))
            Dynamic { frame =>
              clearCells(frame, vars.next, inner.next)
              body.run(frame)
            }
          case Literal(lit)    => Static(Value.fromLit(lit))
          case CursorZero      => Static(cursorZero)
          case chain @ If(_, _, _: If[F]) => branches(chain, vars)
          case If(cond, thenExpr, elseExpr) =>
            compileBool(cond, vars) match {
              case Static(true)   => compile(thenExpr, vars)
              case Static(false)  => compile(elseExpr, vars)
              case Dynamic(condC) =>
                val thenC = codeOf(compile(thenExpr, vars))
                val elseC = codeOf(compile(elseExpr, vars))
                Dynamic { frame =>
                  if (condC.run(frame)) thenC.run(frame)
                  else elseC.run(frame)
                }
            }
          case switch: SwitchVariant[F]     => compileSwitch(switch, vars)
          case Always.SetChain(muts, expr) =>
            val slots = muts.iterator.map { case (m, _) => vars.slot(m) }.toArray
            val values =
              muts.iterator.map { case (_, e) => codeOf(compile(e, vars)) }.toArray
            val result = codeOf(compile(expr, vars))
            Dynamic { frame =>
              var i = 0
              while (i < slots.length) {
                frame(slots(i)) = values(i).run(frame)
                i += 1
              }
              result.run(frame)
            }
          case seq @ Always(_, _: Always[F]) => Dynamic(effects(seq, vars))
          case Always(cond, expr) =>
            val condC = condOf(compileBool(cond, vars))
            val result = codeOf(compile(expr, vars))
            Dynamic { frame =>
              assert(condC.run(frame))
              result.run(frame)
            }
          case GetEnumElement(expr, variant, idx, _, _) =>
            mapValue(compile(expr, vars)) { v =>
              val sum = v.asSum
              // we can comment this out when bugs
              // are fixed
              assert(sum.variant == variant)
              sum.get(idx)
            }
          case GetStructElement(expr, idx, _) =>
            mapValue(compile(expr, vars))(v => v.asProduct.get(idx))
          case PrevNat(expr) =>
            mapValue(compile(expr, vars))(v => VInt.decrement(v))
          case cons: ConsExpr =>
            Static(makeCons(cons))
        }
    }
  }
}
