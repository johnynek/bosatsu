package dev.bosatsu.matchless

import Expr.{foldApp2, isIdentity}
import dev.bosatsu.{
  Identifier,
  InSetCompiler,
  Nullable,
  PackageName,
  PredefImpl,
  StringUtil,
  Value
}
import cats.{Eval, Functor, Applicative}
import cats.data.NonEmptyList
import cats.evidence.Is
import dev.bosatsu.BosatsuInt as BInt

import Identifier.Bindable
import Value._
import BInt.*

object ToValue {
  // reuse some cache structures across a number of calls
  def traverse[F[_]: Functor, A](
      me: F[Expr[A]]
  )(resolve: (A, PackageName, Identifier) => Eval[Value]): F[Eval[Value]] = {
    val env = new Impl.Env(resolve)
    val fns = Functor[F].map(me) { expr =>
      env.loop(expr)
    }
    // now that we computed all the functions, compute the values

    Functor[F].map(fns) { fn =>
      Eval.later(fn(Impl.Scope.empty()))
    }
  }

  private object Impl {
    // Only the interpreter sees these UTF-16 offsets. Keep cursors in
    // ordinary cells distinct from Bosatsu integers, just like scratch slots.
    private final case class Cursor(offset: Int)
    private val cursorZero = ExternalValue(Cursor(0))

    private val zeroNat: Value = Value.VInt.Zero
    private val succNat: Value =
      FnValue { case NonEmptyList(a, _) => Value.VInt.increment(a) }

    def makeCons(c: ConsExpr): Value =
      c match {
        case MakeEnum(variant, arity, _) =>
          if (arity == 0) SumValue(variant, UnitValue)
          else if (arity == 1) {
            FnValue { case NonEmptyList(v, _) =>
              SumValue(variant, ProductValue.single(v))
            }
          } else
            // arity > 1
            FnValue { args =>
              val prod = ProductValue.fromNonEmptyList(args)
              SumValue(variant, prod)
            }
        case MakeStruct(arity) =>
          if (arity == 0) UnitValue
          else
            FnValue { args =>
              ProductValue.fromNonEmptyList(args)
            }
        case ZeroNat => zeroNat
        case SuccNat => succNat
      }

    case object Uninitialized
    val uninit: Value = ExternalValue(Uninitialized)

    class DebugStr(prefix: String = "") {
      private var message: String = ""
      def set(msg: String): Unit =
        message = msg;

      def append(msg: String): Unit =
        message = message + " :: " + msg

      override def toString = prefix + message

      def scope(outer: String): DebugStr =
        new DebugStr(prefix + "/" + outer)
    }

    class Cell {
      private var value = uninit
      def set(v: Value): Unit =
        value = v

      def get(): Value = value
    }

    sealed abstract class LocalEnv derives CanEqual {
      def get(b: Bindable): Value
      def updated(b: Bindable, v: Value): LocalEnv =
        LocalEnv.Node(b, v, this)

      def prependAll(bs: NonEmptyList[Bindable], vs: NonEmptyList[Value]): LocalEnv = {
        val b = bs.iterator
        val v = vs.iterator
        var env: LocalEnv = this
        while (b.hasNext) {
          env = LocalEnv.Node(b.next(), v.next(), env)
        }
        env
      }

      def keySet: Set[Bindable]
    }

    object LocalEnv {
      case object Empty extends LocalEnv {
        def get(b: Bindable): Value =
          sys.error(s"missing local binding: $b")
        val keySet: Set[Bindable] = Set.empty
      }

      final case class Node(
          name: Bindable,
          value: Value,
          tail: LocalEnv
      ) extends LocalEnv {
        def get(b: Bindable): Value = {
          @annotation.tailrec
          def loop(env: LocalEnv): Value =
            env match {
              case Node(n, v, t) =>
                if (n == b) v
                else loop(t)
              case LocalEnv.Empty =>
                sys.error(s"missing local binding: $b")
            }

          loop(this)
        }

        lazy val keySet: Set[Bindable] = tail.keySet + name
      }
    }

    // What one function call has bound to numbered names, latest first. A call
    // has few of them, so a scan is faster than the steps through a LongMap,
    // which work on 64-bit keys that Scala.js has to emulate.
    sealed abstract class IdEnv[+A] derives CanEqual {
      final def updated[B >: A](id: Long, value: B): IdEnv[B] =
        IdEnv.Node(id, value, this)

      final def get(id: Long): Nullable[A] = {
        @annotation.tailrec
        def loop(env: IdEnv[A]): Nullable[A] =
          env match {
            case IdEnv.Node(i, v, t) => if (i == id) Nullable(v) else loop(t)
            case IdEnv.Empty         => Nullable.empty
          }

        loop(this)
      }

      final def ids: List[Long] = {
        @annotation.tailrec
        def loop(env: IdEnv[A], acc: List[Long]): List[Long] =
          env match {
            case IdEnv.Node(i, _, t) => loop(t, i :: acc)
            case IdEnv.Empty         => acc.distinct.sorted
          }

        loop(this, Nil)
      }
    }

    object IdEnv {
      case object Empty extends IdEnv[Nothing]
      final case class Node[+A](id: Long, value: A, tail: IdEnv[A])
          extends IdEnv[A]
    }

    final case class Scope(
        locals: LocalEnv,
        anon: IdEnv[Value],
        muts: IdEnv[Cell],
        slots: Vector[Value],
        extra: DebugStr
    ) {

      def let(b: Bindable, v: Value): Scope =
        copy(locals = locals.updated(b, v))

      // The binding ids are fixed at compilation. Only allocate the cells per call.
      def letMuts(idxs: Array[Long]): Scope = {
        var next = muts
        var i = 0
        while (i < idxs.length) {
          next = next.updated(idxs(i), new Cell)
          i += 1
        }
        copy(muts = next)
      }
      def letMut(idx: Long): Scope =
        copy(muts = muts.updated(idx, new Cell))

      def letAll(bs: NonEmptyList[Bindable], vs: NonEmptyList[Value]): Scope = {
        copy(locals = locals.prependAll(bs, vs))
      }

      def debugString: String =
        s"local keys: ${locals.keySet}, anon keys: ${anon.ids}, anonMut keys: ${muts.ids}\nextra=$extra"

      def updateMut(mutIdx: Long, v: Value): Unit =
        muts.get(mutIdx).fold {
          sys.error(s"updateMut($mutIdx, _) but $mutIdx is empty: $debugString")
        }(_.set(v))

    }

    object Scope {
      def empty(): Scope =
        Scope(
          LocalEnv.Empty,
          IdEnv.Empty,
          IdEnv.Empty,
          Vector.empty,
          new DebugStr
        )

      def capture(it: Vector[Value], dbg: DebugStr = new DebugStr): Scope =
        Scope(
          LocalEnv.Empty,
          IdEnv.Empty,
          IdEnv.Empty,
          it,
          dbg.scope("capture")
        )
    }

    sealed abstract class Scoped[A] {
      def apply(s: Scope): A
      def map[B](fn: A => B): Scoped[B]
      def and(
          that: Scoped[Boolean]
      )(implicit ev: Is[A, Boolean]): Scoped[Boolean] = {
        // boolean conditions are generally never static, so we can't easily exercise
        // this code if we specialize it. So, we assume it is dynamic here
        val thisBool = ev.substitute[Scoped](this)
        Dynamic { scope =>
          // this must be lazy in that it only
          // calls that if thisBool is true
          thisBool(scope) && that(scope)
        }
      }
      def toFn: Scope => A

      // mapI builds each closure at the call site, so every
      // interpreter node gets its own monomorphic closure instead of sharing
      // one megamorphic andThen.
      inline def mapI[B](inline fn: A => B): Scoped[B] =
        this match {
          case Static(a)  => Static(fn(a))
          case Dynamic(f) => Dynamic(s => fn(f(s)))
        }
    }
    case class Dynamic[A](toFn: Scope => A) extends Scoped[A] {
      def apply(s: Scope) = toFn(s)
      def map[B](fn: A => B): Scoped[B] = Dynamic(toFn.andThen(fn))
    }
    case class Static[A](value: A) extends Scoped[A] {
      def apply(s: Scope) = value
      def map[B](fn: A => B): Scoped[B] = Static(fn(value))
      def toFn = Function.const(value)
    }

    object Scoped {
      implicit val matchlessScopedApplicative: Applicative[Scoped] =
        new Applicative[Scoped] {
          def pure[A](a: A): Scoped[A] = Static(a)
          override def map[A, B](aa: Scoped[A])(fn: A => B): Scoped[B] =
            aa.map(fn)
          override def map2[A, B, C](aa: Scoped[A], ab: Scoped[B])(
              fn: (A, B) => C
          ): Scoped[C] =
            (aa, ab) match {
              case (Static(a), Static(b)) => Static(fn(a, b))
              case (Static(a), db)        =>
                db.map(fn(a, _))
              case (da, Static(b)) =>
                da.map(fn(_, b))
              case (da, db) =>
                val fa = da.toFn
                val fb = db.toFn
                Dynamic(s => fn(fa(s), fb(s)))
            }
          override def ap[A, B](sf: Scoped[A => B])(sa: Scoped[A]): Scoped[B] =
            map2(sf, sa)(_(_))
        }
    }

    class Env[F](resolve: (F, PackageName, Identifier) => Eval[Value]) {
      private def compareValues(
          domain: BuiltinCompareDomain,
          left: Value,
          rel: CompareRel,
          right: Value
      ): Boolean =
        domain match {
          case BuiltinCompareDomain.IntDomain =>
            (left, right) match {
              case (ExternalValue(BInt(l)), ExternalValue(BInt(r))) =>
                rel.holds(l.compare(r))
              case _ => false
            }
          case BuiltinCompareDomain.Int64Domain =>
            (left, right) match {
              case (ExternalValue(l: java.lang.Long), ExternalValue(r: java.lang.Long)) =>
                rel.holds(java.lang.Long.compare(l.longValue, r.longValue))
              case _ => false
            }
          case BuiltinCompareDomain.Float64Domain =>
            (left, right) match {
              case (VFloat(l), VFloat(r)) => rel.compareFloat64(l, r)
              case _                      => false
            }
          case BuiltinCompareDomain.CharDomain =>
            (left, right) match {
              case (Str(l), Str(r)) if l.codePointCount(0, l.length) == 1 &&
                    r.codePointCount(0, r.length) == 1 =>
                rel.holds(Integer.compare(l.codePointAt(0), r.codePointAt(0)))
              case _ => false
            }
          case BuiltinCompareDomain.StringDomain =>
            (left, right) match {
              case (Str(l), Str(r)) => rel.holds(StringUtil.codePointCompare(l, r))
              case _                => false
            }
        }

      private def bind[A](
          name: Either[LocalAnon, Bindable],
          value: Scoped[Value],
          in: Scoped[A]
      ): Scoped[A] =
        in match {
          case Static(result) =>
            // A constant body needs no binding, but the initializer can write cells.
            value.mapI(_ => result)
          case Dynamic(body) =>
            name match {
              case Right(b) =>
                Dynamic(scope => body(scope.let(b, value(scope))))
              case Left(LocalAnon(id)) =>
                Dynamic { scope =>
                  val v = value(scope)
                  body(scope.copy(anon = scope.anon.updated(id, v)))
                }
            }
        }

      // Compile each operation once. Scans call String's UTF-16 primitives
      // directly, without an argument list or a partition object per attempt.
      private def stringAt(e: Expr[F]): Scope => String = {
        val v = loop(e).toFn
        s => v(s) match {
          case ExternalValue(str: String) => str
          case other => sys.error(s"expected string, got $other")
        }
      }

      private def offset(e: Expr[F]): Scope => Int = e match {
        case CursorZero => _ => 0
        case _ =>
          val v = loop(e).toFn
          s => v(s) match {
            case ExternalValue(Cursor(i)) => i
            case other => sys.error(s"expected position, got $other")
          }
      }

      import CursorBlock.Slots
      private type Step = (Scope, Array[Int]) => Boolean

      private def cursorRead(e: CheapExpr[F], slots: Slots): (Scope, Array[Int]) => Int =
        e match {
          case m: LocalAnonMut if slots.contains(m) =>
            val i = slots(m)
            (_, scratch) => scratch(i)
          case CursorZero => (_, _) => 0
          case _ =>
            val get = offset(e)
            (scope, _) => get(scope)
        }

      private def stringTest(test: StringTest[F], slots: Slots): Step = {
        val subject = stringAt(test.str)
        val start = cursorRead(test.start, slots)
        def writer(out: Option[LocalAnonMut]): (Scope, Array[Int], Int) => Unit =
          out match {
            case None => (_, _, _) => ()
            case Some(m) if slots.contains(m) =>
              val idx = slots(m)
              (_, scratch, pos) => scratch(idx) = pos
            case Some(m) => (s, _, pos) => s.updateMut(m.ident, ExternalValue(Cursor(pos)))
          }

        test match {
          case StringFind(mode, _, _, limit, lit, at, end) =>
            val bound = limit.map(cursorRead(_, slots))
            val writeStart = writer(at)
            val writeEnd = writer(end)
            (s, scratch) => {
              val str = subject(s)
              val i = start(s, scratch)
              val last = bound.fold(str.length)(_(s, scratch)) - lit.length
              val pos =
                if (i > last) -1
                else mode match {
                  case StringFindMode.Prefix => if (str.startsWith(lit, i)) i else -1
                  case StringFindMode.Suffix => if (str.startsWith(lit, last)) last else -1
                  case StringFindMode.Anywhere => str.indexOf(lit, i)
                }
              val hit = pos >= 0 && pos <= last
              if (hit) {
                writeStart(s, scratch, pos)
                writeEnd(s, scratch, pos + lit.length)
              }
              hit
            }
          case StringNext(mode, _, _, ch, end) =>
            val write = writer(end)
            val exact = mode == StringNextMode.RequireEnd
            (s, scratch) => {
              val str = subject(s)
              val i = start(s, scratch)
              if (i >= str.length) false
              else {
                val j = i + Character.charCount(str.codePointAt(i))
                val hit = !exact || j == str.length
                if (hit) {
                  ch.foreach(m => s.updateMut(m.ident, Str(str.substring(i, j))))
                  write(s, scratch, j)
                }
                hit
              }
            }
        }
      }

      private def cursorBlock(plan: CursorBlock.Plan[F]): Scoped[Boolean] = {
        val program = plan.steps.iterator.map[Step] {
          case CursorBlock.Step.Test(t, slots) => stringTest(t, slots)
          case CursorBlock.Step.Slice(m, slice, slots) =>
            val subject = stringAt(slice.str)
            val i = cursorRead(slice.start, slots)
            val j = slice.end.map(cursorRead(_, slots))
            (s, scratch) => {
              val text = subject(s)
              val result = text.substring(i(s, scratch), j.fold(text.length)(_(s, scratch)))
              s.updateMut(m.ident, Str(result))
              true
            }
        }.toArray
        val size = plan.slotCount
        Dynamic { scope =>
          val scratch = new Array[Int](size)
          var i = 0
          while (i < program.length && program(i)(scope, scratch)) i += 1
          i == program.length
        }
      }

      // evaluating boolExpr can mutate an existing value in muts
      private def boolExpr(ix: BoolExpr[F]): Scoped[Boolean] =
        ix match {
          case t: StringTest[F] =>
            val test = stringTest(t, Map.empty)
            Dynamic(s => test(s, Array.emptyIntArray))
          case Compare(domain, left, rel, right) =>
            Applicative[Scoped].map2(loop(left), loop(right)) { (lhs, rhs) =>
              compareValues(domain, lhs, rel, rhs)
            }

          case EqualsNat(nat, zeroOrSucc) =>
            val natF = loop(nat)

            if (zeroOrSucc.isZero)
              natF.mapI { v =>
                Value.VInt.isZero(v)
              }
            else
              natF.mapI { v =>
                !Value.VInt.isZero(v)
              }

          case TrueConst     => Static(true)
          case And(ix1, ix2) =>
            boolExpr(ix1).and(boolExpr(ix2))

          case CheckVariantSet(enumV, NonEmptyList(idx, Nil), _, _) =>
            loop(enumV).mapI(_.asSum.variant == idx)
          case CheckVariantSet(enumV, idxs, _, famArities) =>
            val inSet = InSetCompiler.compile(famArities.length, idxs)
            loop(enumV).mapI(v => InSetCompiler.eval(inSet, v.asSum.variant))

          case SetMut(LocalAnonMut(mut), expr) =>
            val exprF = loop(expr)
            // this is always dynamic
            Dynamic { (scope: Scope) =>
              scope.updateMut(mut, exprF(scope))
              true
            }
          case LetBool(localOrBind, value, in) =>
            bind(localOrBind, loop(value), boolExpr(in))
          case lm @ LetMutBool(_, _) =>
            val (anonMuts, in) = lm.flatten
            val compiled = in match {
              case And(_: StringTest[F], _) => CursorBlock.plan(lm).map(cursorBlock)
              case _ => None
            }
            compiled.getOrElse {
              val ids = anonMuts.iterator.map(_.ident).toArray
              val inF = boolExpr(in)
              Dynamic(scope => inF(scope.letMuts(ids)))
            }
        }

      private def compileAppSpine(app: Expr[F]): Scoped[Value] = {
        @annotation.tailrec
        def evaluateStaticTail(
            stepsRev: List[(Scoped[Value], Scoped[Value])],
            tail: Scoped[Value]
        ): Scoped[Value] =
          (stepsRev, tail) match {
            case (Nil, _) =>
              tail
            case ((Static(fn), Static(arg)) :: rest, Static(right)) =>
              evaluateStaticTail(
                rest,
                Static(fn.applyAll(NonEmptyList.of(arg, right)))
              )
            case _ =>
              val steps = stepsRev.reverse
              Dynamic { scope =>
                // Evaluate function and left argument before descending into
                // the right argument. Apply the functions on the way back out.
                val valuesRev = steps.foldLeft(List.empty[(Value, Value)]) {
                  case (acc, (fn, arg)) => (fn(scope), arg(scope)) :: acc
                }
                valuesRev.foldLeft(tail(scope)) { case (right, (fn, arg)) =>
                  fn.applyAll(NonEmptyList.of(arg, right))
                }
              }
          }

        val (stepsRev, tail) =
          foldApp2(app, List.empty[(Scoped[Value], Scoped[Value])]) { (acc, fn, arg) =>
            (loop(fn), loop(arg)) :: acc
          }
        evaluateStaticTail(stepsRev, loop(tail))
      }

      private def getMut(scope: Scope, id: Long): Value =
        scope.muts.get(id).fold {
          sys.error(s"could not get: $id. ${scope.debugString}")
        }(_.get())

      // Evaluate the function, then its arguments in order.
      private def compileApp(
          fn: Scoped[Value],
          args: NonEmptyList[Scoped[Value]]
      ): Scoped[Value] = {
        def dynamic: Scoped[Value] =
          args match {
            // most calls have one or two arguments
            case NonEmptyList(a, Nil) =>
              Dynamic { s =>
                val f = fn(s)
                f.applyAll(NonEmptyList(a(s), Nil))
              }
            case NonEmptyList(a, b :: Nil) =>
              Dynamic { s =>
                val f = fn(s)
                val av = a(s)
                f.applyAll(NonEmptyList(av, b(s) :: Nil))
              }
            case _ =>
              Dynamic { s =>
                val f = fn(s)
                f.applyAll(args.map(_(s)))
              }
          }

        fn match {
          case Static(f) =>
            args
              .traverse {
                case Static(a)  => Some(a)
                case Dynamic(_) => None
              }
              .fold(dynamic)(as => Static(f.applyAll(as)))
          case Dynamic(_) => dynamic
        }
      }

      def loop(me: Expr[F]): Scoped[Value] =
        me match {
          case fn: Lambda[F] if isIdentity(fn) =>
            Static(FnValue.identity)
          case Lambda(Nil, None, args, res) =>
            val resFn = loop(res)
            // we can allocate once if there is no closure
            val scope1 = Scope.empty()
            val fn = FnValue { argV =>
              val scope2 = scope1.letAll(args, argV)
              resFn(scope2)
            }
            Static(fn)
          case Lambda(caps, None, args, res) =>
            val resFn = loop(res)
            val capScoped = caps.map(loop).toVector
            Dynamic { scope =>
              val valuesInScope = capScoped.map(scoped => scoped(scope))
              // now we ignore the scope after reading from it
              val scope1 = Scope.capture(valuesInScope, scope.extra)

              // hopefully optimization/normalization has lifted anything
              // that doesn't depend on argV above this lambda
              FnValue { argV =>
                val scope2 = scope1.letAll(args, argV)
                resFn(scope2)
              }
            }
          case Lambda(caps, Some(name), args, res) =>
            val resFn = loop(res)
            val capScoped = caps.map(loop).toVector
            Dynamic { scope =>
              val valuesInScope = capScoped.map(scoped => scoped(scope))

              // The function reads scope1 only when it is called, after fn
              // is initialized, so the recursive name can hold fn itself.
              lazy val scope1: Scope = Scope
                .capture(valuesInScope)
                .let(name, fn)

              // hopefully optimization/normalization has lifted anything
              // that doesn't depend on argV above this lambda
              lazy val fn: Value = FnValue { argV =>
                val scope2 = scope1.letAll(args, argV)
                resFn(scope2)
              }

              fn
            }
          case WhileExpr(cond, effect, result) =>
            val condF = boolExpr(cond)
            val effectF = loop(effect)

            // conditions are never static
            // or a previous optimization/normalization
            // has failed
            Dynamic { (scope: Scope) =>
              var c = condF(scope)
              while (c) {
                effectF(scope): Unit
                c = condF(scope)
              }
              getMut(scope, result.ident)
            }
          case Global(f, p, n) =>
            val res = resolve(f, p, n)

            // this has to be lazy because it could be
            // in this package, which isn't complete yet
            Dynamic((_: Scope) => res.value)
          case Local(b)        => Dynamic(_.locals.get(b))
          case LocalAnon(a)    =>
            Dynamic { s =>
              s.anon.get(a).fold {
                sys.error(s"could not get: $a. ${s.debugString}")
              }(v => v)
            }
          case LocalAnonMut(m) => Dynamic(getMut(_, m))
          case ClosureSlot(idx) => Dynamic(_.slots(idx))
          case StringSlice(str, start, end) =>
            val subject = stringAt(str)
            val i = offset(start)
            val j = end.map(offset)
            Dynamic { s =>
              val text = subject(s)
              Str(text.substring(i(s), j.fold(text.length)(_(s))))
            }
          case app @ App(_, NonEmptyList(_, App(_, NonEmptyList(_, _ :: Nil)) :: Nil)) =>
            compileAppSpine(app)
          case App(expr, args)  =>
            // TODO: App(lambda(while
            // can be optimized into a while
            // loop, but there isn't any prior optimization
            // that would do this.... maybe it should
            // be in Matchless
            compileApp(loop(expr), args.map(loop(_)))
          case Let(localOrBind, value, in) =>
            bind(localOrBind, loop(value), loop(in))
          case lm @ LetMut(_, _) =>
            val (anonMuts, in) = lm.flatten
            val ids = anonMuts.iterator.map(_.ident).toArray
            val inF = loop(in)
            Dynamic { (scope: Scope) =>
              // we make sure there is
              // a value that will show up
              // strange in tests,
              // for an optimization we could
              // avoid this
              val scope1 = scope.letMuts(ids)
              inF(scope1)
            }
          case Literal(lit) =>
            Static(Value.fromLit(lit))
          case CursorZero => Static(cursorZero)
          case LitInt64(value) =>
            Static(ExternalValue(PredefImpl.Int64Value(value)))
          case If(cond, thenExpr, elseExpr) =>
            val condF = boolExpr(cond)
            // compile each branch at most once, and only if needed
            lazy val thenF = loop(thenExpr)
            lazy val elseF = loop(elseExpr)

            condF match {
              case Static(true)  => thenF
              case Static(false) => elseF
              case _             =>
                Dynamic { (scope: Scope) =>
                  if (condF(scope)) thenF(scope)
                  else elseF(scope)
                }
            }
          case SwitchVariant(on, famArities, cases, default) =>
            val onF = loop(on)
            // Keep variant dispatch O(1) while preserving explicit default fallback.
            val caseFns =
              Array.fill[Option[Scoped[Value]]](famArities.length)(None)
            cases.iterator.foreach { case (variant, branch) =>
              caseFns(variant) = Some(loop(branch))
            }
            lazy val defaultF = default.map(loop)

            Dynamic { (scope: Scope) =>
              val variant = onF(scope).asSum.variant
              if ((variant >= 0) && (variant < caseFns.length)) {
                caseFns(variant) match {
                  case Some(fn) => fn(scope)
                  case None     =>
                    defaultF match {
                      case Some(df) => df(scope)
                      case None     =>
                        throw new IllegalStateException(
                          s"SwitchVariant missing case for variant=$variant in family size=${caseFns.length}"
                        )
                    }
                }
              } else {
                throw new IllegalStateException(
                  s"SwitchVariant variant out of bounds: variant=$variant, family size=${caseFns.length}"
                )
              }
            }
          case Always.SetChain(muts, expr) =>
            val values = muts.map { case (m, e) => (m, loop(e)) }
            val exprF = loop(expr)

            Dynamic { scope =>
              values.iterator.foreach { case (m, e) =>
                val ev = e(scope)
                scope.updateMut(m.ident, ev)
              }

              exprF(scope)
            }
          case Always(cond, expr) =>
            val condF = boolExpr(cond)
            val exprF = loop(expr)

            Applicative[Scoped].map2(condF, exprF) { (cond, res) =>
              assert(cond)
              res
            }
          case GetEnumElement(expr, v, idx, _, _) =>
            loop(expr).mapI { e =>
              val sum = e.asSum
              // we could assert e.asSum.variant == v
              // we can comment this out when bugs
              // are fixed
              assert(sum.variant == v)
              sum.value.get(idx)
            }

          case GetStructElement(expr, idx, _) =>
            loop(expr).mapI(_.asProduct.get(idx))
          case PrevNat(expr) =>
            loop(expr).mapI { bv =>
              Value.VInt.decrement(bv)
            }
          case cons: ConsExpr =>
            val c = makeCons(cons)
            Static(c)
        }

    }
  }
}
