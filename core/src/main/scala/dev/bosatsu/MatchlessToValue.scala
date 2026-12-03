package dev.bosatsu

import cats.{Eval, Functor, Applicative}
import cats.data.NonEmptyList
import cats.evidence.Is
import scala.collection.immutable.LongMap
import dev.bosatsu.BosatsuInt as BInt

import Identifier.Bindable
import Value._
import BInt.*

object MatchlessToValue {
  import Matchless._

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
          else if (arity == 1) FnValue.identity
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

      def prependAll(
          bs: NonEmptyList[Bindable],
          vs: NonEmptyList[Value]
      ): LocalEnv = {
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

    final case class Scope(
        locals: LocalEnv,
        anon: LongMap[Value],
        muts: LongMap[Cell],
        slots: Vector[Value],
        extra: DebugStr
    ) {

      def let(b: Bindable, v: Value): Scope =
        copy(locals = locals.updated(b, v))

      def letMuts(idxs: Iterator[Long]): Scope = {
        val mut1 = muts ++ idxs.map(l => (l, new Cell))
        copy(muts = mut1)
      }
      def letMut(idx: Long): Scope =
        copy(muts = muts.updated(idx, new Cell))

      def letAll(bs: NonEmptyList[Bindable], vs: NonEmptyList[Value]): Scope =
        copy(locals = locals.prependAll(bs, vs))

      def debugString: String =
        s"local keys: ${locals.keySet}, anon keys: ${anon.keySet}, anonMut keys: ${muts.keySet}\nextra=$extra"

      def updateMut(mutIdx: Long, v: Value): Unit = {
        if (!muts.contains(mutIdx)) {
          sys.error(s"updateMut($mutIdx, _) but $mutIdx is empty: $debugString")
        }
        muts(mutIdx).set(v)
        ()
      }

    }

    object Scope {
      def empty(): Scope =
        Scope(
          LocalEnv.Empty,
          LongMap.empty,
          LongMap.empty,
          Vector.empty,
          new DebugStr
        )

      def capture(it: Vector[Value], dbg: DebugStr = new DebugStr): Scope =
        Scope(
          LocalEnv.Empty,
          LongMap.empty,
          LongMap.empty,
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
      def withScope(ws: Scope => Scope): Scoped[A]

      // map and withScope build each closure at the call site, so every
      // interpreter node gets its own monomorphic closure instead of sharing
      // one megamorphic andThen.
      inline def mapI[B](inline fn: A => B): Scoped[B] =
        this match {
          case Static(a)  => Static(fn(a))
          case Dynamic(f) => Dynamic(s => fn(f(s)))
        }

      inline def withScopeI(inline ws: Scope => Scope): Scoped[A] =
        this match {
          case st @ Static(_) => st
          case Dynamic(f)     => Dynamic(s => f(ws(s)))
        }
    }
    case class Dynamic[A](toFn: Scope => A) extends Scoped[A] {
      def apply(s: Scope) = toFn(s)
      def map[B](fn: A => B): Scoped[B] = Dynamic(toFn.andThen(fn))
      def withScope(ws: Scope => Scope): Scoped[A] =
        Dynamic(ws.andThen(toFn))
    }
    case class Static[A](value: A) extends Scoped[A] {
      def apply(s: Scope) = value
      def map[B](fn: A => B): Scoped[B] = Static(fn(value))
      def withScope(ws: Scope => Scope): Scoped[A] = this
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
      private def compareIntValues(
          left: Any,
          rel: CompareRel,
          right: Any
      ): Boolean =
        (left, right) match {
          case (BInt(lhs), BInt(rhs)) =>
            Matchless.compareRelHolds(rel, lhs.compare(rhs))
          case _ =>
            false
        }

      private def compareInt64Values(
          left: Any,
          rel: CompareRel,
          right: Any
      ): Boolean =
        (left, right) match {
          case (lhs: java.lang.Long, rhs: java.lang.Long) =>
            Matchless.compareRelHolds(
              rel,
              java.lang.Long.compare(lhs.longValue, rhs.longValue)
            )
          case _ =>
            false
        }

      private def compareLiteralValue(
          left: Any,
          rel: CompareRel,
          right: Lit
      ): Boolean =
        right match {
          case Lit.Integer(value) =>
            compareIntValues(left, rel, BInt.fromBigInteger(value))
          case rhs: Lit.Chr =>
            left match {
              case s: String if s.codePointCount(0, s.length) == 1 =>
                Matchless.compareRelHolds(
                  rel,
                  Integer.compare(s.codePointAt(0), rhs.toCodePoint)
                )
              case _ =>
                false
            }
          case rhs: Lit.StringMatchResult =>
            left match {
              case s: String =>
                Matchless.compareRelHolds(
                  rel,
                  StringUtil.codePointCompare(s, rhs.asStr)
                )
              case _ =>
                false
            }
          case rhs: Lit.Float64 =>
            left match {
              case d: java.lang.Double =>
                Matchless.compareFloat64Values(d.doubleValue, rel, rhs.toDouble)
              case _ =>
                false
            }
        }

      // evaluating boolExpr can mutate an existing value in muts
      private def boolExpr(ix: BoolExpr[F]): Scoped[Boolean] =
        ix match {
          case CompareLit(expr, rel, lit) =>
            loop(expr).mapI { e =>
              compareLiteralValue(e.asExternal.toAny, rel, lit)
            }
          case CompareInt(left, rel, right) =>
            Applicative[Scoped].map2(loop(left), loop(right)) { (lhs, rhs) =>
              compareIntValues(lhs.asExternal.toAny, rel, rhs.asExternal.toAny)
            }
          case CompareInt64(left, rel, right) =>
            Applicative[Scoped].map2(loop(left), loop(right)) { (lhs, rhs) =>
              compareInt64Values(
                lhs.asExternal.toAny,
                rel,
                rhs.asExternal.toAny
              )
            }
          case CompareFloat64(left, rel, right) =>
            Applicative[Scoped].map2(loop(left), loop(right)) { (lhs, rhs) =>
              (lhs.asExternal.toAny, rhs.asExternal.toAny) match {
                case (ld: java.lang.Double, rd: java.lang.Double) =>
                  Matchless.compareFloat64Values(
                    ld.doubleValue,
                    rel,
                    rd.doubleValue
                  )
                case _ =>
                  false
              }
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

          case CheckVariant(enumV, idx, _, _) =>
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
            val valueF = loop(value)
            val inF = boolExpr(in)

            localOrBind match {
              case Right(b) =>
                inF.withScopeI { (scope: Scope) =>
                  scope.let(b, valueF(scope))
                }
              case Left(LocalAnon(l)) =>
                inF.withScopeI { (scope: Scope) =>
                  val vv = valueF(scope)
                  scope.copy(anon = scope.anon.updated(l, vv))
                }
            }
          case lm @ LetMutBool(_, _) =>
            val (anonMuts, in) = lm.flatten
            val inF = boolExpr(in)
            Dynamic { (scope: Scope) =>
              val scope1 = scope.letMuts(anonMuts.iterator.map(_.ident))
              inF(scope1)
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
          foldApp2(app, List.empty[(Scoped[Value], Scoped[Value])]) {
            (acc, fn, arg) =>
              (loop(fn), loop(arg)) :: acc
          }
        evaluateStaticTail(stepsRev, loop(tail))
      }

      def loop(me: Expr[F]): Scoped[Value] =
        me match {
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
              scope.muts(result.ident).get()
            }
          case Global(f, p, n) =>
            val res = resolve(f, p, n)

            // this has to be lazy because it could be
            // in this package, which isn't complete yet
            Dynamic((_: Scope) => res.value)
          case Local(b)        => Dynamic(_.locals.get(b))
          case LocalAnon(a)    => Dynamic(_.anon(a))
          case LocalAnonMut(m) =>
            Dynamic { s =>
              s.muts.get(m) match {
                case Some(v) => v.get()
                case None => sys.error(s"could not get: $m. ${s.debugString}")
              }
            }
          case ClosureSlot(idx) => Dynamic(_.slots(idx))
          case app @ App(
                _,
                NonEmptyList(_, App(_, NonEmptyList(_, _ :: Nil)) :: Nil)
              ) =>
            compileAppSpine(app)
          case App(expr, args) =>
            // TODO: App(lambda(while
            // can be optimized into a while
            // loop, but there isn't any prior optimization
            // that would do this.... maybe it should
            // be in Matchless
            val exprFn = loop(expr)
            val argsFn = args.traverse(loop(_))

            Applicative[Scoped].map2(exprFn, argsFn) { (fn, args) =>
              fn.applyAll(args)
            }
          case Let(localOrBind, value, in) =>
            val valueF = loop(value)
            val inF = loop(in)

            localOrBind match {
              case Right(b) =>
                inF.withScopeI { (scope: Scope) =>
                  scope.let(b, valueF(scope))
                }
              case Left(LocalAnon(l)) =>
                inF.withScopeI { (scope: Scope) =>
                  val vv = valueF(scope)
                  scope.copy(anon = scope.anon.updated(l, vv))
                }
            }
          case lm @ LetMut(_, _) =>
            val (anonMuts, in) = lm.flatten
            val inF = loop(in)
            Dynamic { (scope: Scope) =>
              // we make sure there is
              // a value that will show up
              // strange in tests,
              // for an optimization we could
              // avoid this
              val scope1 = scope.letMuts(anonMuts.iterator.map(_.ident))
              inF(scope1)
            }
          case Literal(lit) =>
            Static(Value.fromLit(lit))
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
          case GetEnumElement(expr, v, idx, _) =>
            loop(expr).mapI { e =>
              val sum = e.asSum
              // we could assert e.asSum.variant == v
              // we can comment this out when bugs
              // are fixed
              assert(sum.variant == v)
              sum.value.get(idx)
            }

          case GetStructElement(expr, idx, sz) =>
            val loopFn = loop(expr)
            if (sz == 1) {
              // this is a newtype
              loopFn
            } else {
              loopFn.mapI { p =>
                p.asProduct.get(idx)
              }
            }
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
