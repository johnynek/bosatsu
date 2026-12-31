package dev.bosatsu.matchless

import cats.data.NonEmptyList
import cats.syntax.all.*
import dev.bosatsu.{Lit, PredefNames}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.smt.{IntDecide, SmtExpr as S}
import Expr.{FalseExpr, TrueExpr, UnitExpr}
import ExprTraversal.foldNodesWhile

/** Find loop counters a backend can represent as signed 64-bit integers after
  * Matchless cleanup and inlining. Only the control flow from
  * Lowering.buildLoopExpr is interpreted here.
  */
object IntLoop {
  type Name = Either[LocalAnon, Bindable]

  // Every nonconstant term reads the value at the start of this iteration.
  // Allow at most one adjustment, even through aliases. In particular we
  // never cancel two adjustments and lose the intermediate range obligation.
  enum Term {
    case Const(value: Long)
    case Read(slot: LocalAnonMut, step: -1 | 0 | 1)

    def available(slots: LocalAnonMut => Boolean): Boolean =
      this match {
        case Const(_)      => true
        case Read(slot, _) => slots(slot)
      }

    private[IntLoop] def integer: S.IntExpr =
      this match {
        case Const(n)         => S.IntConst(n)
        case Read(slot, step) =>
          val x = variable(slot)
          if (step == 0) x else S.Add(Vector(x, S.IntConst(step)))
      }
  }
  import Term.*

  // A single comparison supplies a fact on each branch and can be emitted
  // directly. Nested Ifs already accumulate facts along a path. For a
  // compound condition, a false conjunction does not tell us which operand
  // failed. Keep the original short-circuit evaluation and assume nothing
  // until we can model the paths through the operands.
  final case class Test(left: Term, rel: CompareRel, right: Term) {
    private[IntLoop] def fact: S.BoolExpr = {
      val a = left.integer
      val b = right.integer
      rel match {
        case CompareRel.Eq  => S.EqInt(a, b)
        case CompareRel.Ne  => S.Not(S.EqInt(a, b))
        case CompareRel.Lt  => S.Lt(a, b)
        case CompareRel.Lte => S.Lte(a, b)
        case CompareRel.Gt  => S.Gt(a, b)
        case CompareRel.Gte => S.Gte(a, b)
      }
    }
  }

  /** Retain the original expressions for uses that need an ordinary Int. In an
    * Update, evaluate boxed assignments before overwriting native slots. Each
    * native assignment reads only its own old slot or a constant.
    */
  enum Body[A] {
    case Bind(name: Name, rhs: Expr[A], term: Option[Term], in: Body[A])
    case Branch(
        cond: BoolExpr[A],
        test: Option[Test],
        yes: Body[A],
        no: Body[A]
    )
    case Finish(exit: Expr[A])
    case Update(
        boxed: List[(LocalAnonMut, Expr[A])],
        native: List[(LocalAnonMut, Term)]
    )
  }

  /** Evaluate initializers once in order. With no guard, emit only `body`.
    * Otherwise use `body` when the guard slot's initial Int is in [0, 2^63 -
    * 1]. A backend may use a narrower check. On failure run `loop` with the
    * original values. Only `slots` have a signed range proof.
    */
  final case class Plan[A](
      init: NonEmptyList[(LocalAnonMut, Expr[A])],
      loop: WhileExpr[A],
      constants: Map[LocalAnonMut, Long],
      guard: Option[LocalAnonMut],
      body: Body[A]
  ) {
    val slots: Set[LocalAnonMut] = constants.keySet ++ guard
  }

  private def variable(slot: LocalAnonMut): S.IntExpr =
    S.Var(s"x${slot.ident}")

  // BigInteger.bitLength excludes the sign bit. For negative n it is the
  // bit length of -n - 1, so both -2^63 and 2^63 - 1 need 63 bits. The
  // adjacent values outside the signed 64-bit range each need 64.
  private def literal[A](e: Expr[A]): Option[Long] = e match {
    case Literal(Lit.Integer(n)) if n.bitLength < 64 => Some(n.longValue)
    case _                                           => None
  }

  private type Aliases = Map[Name, Term]
  private def atom[A](e: Expr[A], env: Aliases): Option[Term] = e match {
    case m: LocalAnonMut => Some(Read(m, 0))
    case a: LocalAnon    => env.get(Left(a))
    case Local(n)        => env.get(Right(n))
    case _               => literal(e).map(Const(_))
  }

  private val one = Literal(Lit(1))
  private val minusOne = Literal(Lit(-1))

  // Keep the proof and the ordinary C lowering in agreement, including
  // subtraction of a negative unit and a unit on the left of addition.
  def unitStep[A](
      fn: Expr[A],
      left: Expr[A],
      right: Expr[A]
  ): Option[(Expr[A], -1 | 1)] =
    fn match {
      case PredefGlobal(PredefNames.add) =>
        (left, right) match {
          case (`one`, x)      => Some((x, 1))
          case (`minusOne`, x) => Some((x, -1))
          case (x, `one`)      => Some((x, 1))
          case (x, `minusOne`) => Some((x, -1))
          case _               => None
        }
      case PredefGlobal(PredefNames.sub) =>
        right match {
          case `one`      => Some((left, -1))
          case `minusOne` => Some((left, 1))
          case _          => None
        }
      case _ => None
    }

  private def term[A](e: Expr[A], env: Aliases): Option[Term] =
    e match {
      case App(fn, NonEmptyList(a, b :: Nil)) =>
        unitStep(fn, a, b).flatMap { step =>
          atom(step._1, env).collect { case Read(m, 0) => Read(m, step._2) }
        }
      case _ => atom(e, env)
    }

  private def comparison[A](c: BoolExpr[A], env: Aliases): Option[Test] =
    c match {
      case Compare(BuiltinCompareDomain.IntDomain, a, rel, b) =>
        (atom(a, env), atom(b, env)).mapN(Test(_, rel, _))
      case _ => None
    }

  private type Facts = List[S.BoolExpr]
  private case class Edge(
      facts: Facts,
      writes: Map[LocalAnonMut, Option[Term]]
  ) {
    def next(m: LocalAnonMut): Option[Term] =
      writes.getOrElse(m, Some(Read(m, 0)))
  }

  // The node limit also bounds recursion depth, alias chains and path length.
  // Never clone a nested loop or a lambda. A second call site can prevent
  // inlining a large worker even when the loop itself is tiny.
  private val maxNodes = 256
  private val maxSlots = 16
  private val maxClonedNodes = 64

  private def readOnly[A](
      e: ExprOrBool[A],
      hidden: Set[LocalAnonMut],
      visitCall: Expr[A] => Unit
  ): Boolean =
    foldNodesWhile(e, true)(identity) {
      case (_, t: StringTest[A]) if t.outputs.nonEmpty => false
      case (
            _,
            SetMut(_, _) | LetMut(_, _) | LetMutBool(_, _) | WhileExpr(_, _, _)
          ) =>
        false
      case (_, m: LocalAnonMut) => !hidden(m)
      case (ok, App(fn, _))     =>
        // This pre-order fold stops at the first false. Record the call
        // here, then let the fold check the function and every argument
        // for nested mutable bindings, writes and hidden reads.
        visitCall(fn)
        ok
      case (ok, _) => ok
    }

  // Limit both solver calls and the work of each call. Even the cheap
  // pathImplies shortcut consumes a call. Share the outer budget across
  // all functions rendered into this translation unit.
  val compilationBudget = 4096
  private val loopBudget = 64
  private val workLimit = 2000L

  /** Analyze a loop together with its initializers. Start with
    * `compilationBudget` and pass the remaining budget to the next call, even
    * when the result is None.
    */
  def plan[A](block: LetMut[A], budget: Int): (Option[Plan[A]], Int) = {
    var remaining = budget
    def prove(goal: S.BoolExpr, facts: Facts): Boolean =
      if (remaining <= 0 || budget - remaining >= loopBudget) false
      else {
        remaining -= 1
        IntDecide.implies(goal, facts, workLimit) == IntDecide.Result.Proved
      }

    // Match the binders and initializers together, in order. Bound the
    // prefix too, since this recognizer may see each suffix of a long run
    // of unrelated mutable bindings.
    @annotation.tailrec
    def start(
        e: Expr[A],
        rev: List[LocalAnonMut]
    ): Option[Plan[A]] = e match {
      case LetMut(m, in) if rev.length < maxSlots + 2 => start(in, m :: rev)
      case _                                          =>
        rev.reverse match {
          case run :: result :: args if args.nonEmpty =>
            val slots = args.toSet
            val all = slots + run + result
            val running = Expr.isTrueExpr(run)
            def inputs(
                rest: List[LocalAnonMut],
                cur: Expr[A],
                acc: List[(LocalAnonMut, Expr[A])]
            ): Option[Plan[A]] = (rest, cur) match {
              case (m :: tail, Always(SetMut(dest, rhs), in))
                  if m == dest && readOnly(rhs, all, _ => ()) =>
                inputs(tail, in, (m, rhs) :: acc)
              case (
                    Nil,
                    Always(
                      SetMut(`run`, TrueExpr),
                      WhileExpr(`running`, body, `result`)
                    )
                  ) =>
                val init = NonEmptyList(run -> TrueExpr, acc).reverse
                analyze(
                  init,
                  WhileExpr(running, body, result),
                  run,
                  slots,
                  prove
                )
              case _ => None
            }
            if (all.size == args.size + 2) inputs(args, e, Nil) else None
          case _ => None
        }
    }

    val result = if (budget > 0) start(block, Nil) else None
    (result, remaining)
  }

  private def analyze[A](
      init: NonEmptyList[(LocalAnonMut, Expr[A])],
      loop: WhileExpr[A],
      run: LocalAnonMut,
      slots: Set[LocalAnonMut],
      prove: (S.BoolExpr, Facts) => Boolean
  ): Option[Plan[A]] = {
    // ClangGen gives anonymous locals and slots the same C namespace.
    // Lowering normally freshens them. Decline a shadowed anonymous ID.
    var ids = (slots + run + loop.result).map(_.ident)
    val size = foldNodesWhile(loop.effectExpr, 0)(_ <= maxNodes) {
      case (_, WhileExpr(_, _, _) | Lambda(_, _, _, _)) => maxNodes + 1
      case (n, Let(Left(a), _, _))                      =>
        if (ids(a.ident)) maxNodes + 1
        else {
          ids += a.ident
          n + 1
        }
      case (_, LetBool(Left(_), _, _)) => maxNodes + 1
      case (n, _)                      => n + 1
    }
    if (size > maxNodes) return None

    // Duplicating the allocator in a list builder costs more than the
    // cheaper countdown saves. A constructor in the return value runs
    // only once. Neither restriction applies to a single, unguarded loop.
    var canClone = size <= maxClonedNodes
    val repeatedCall: Expr[A] => Unit = {
      case PredefGlobal(PredefNames.add | PredefNames.sub) => ()
      case _                                               => canClone = false
    }
    val exitCall: Expr[A] => Unit = {
      case MakeStruct(_) | MakeEnum(_, _, _) => ()
      case fn                                => repeatedCall(fn)
    }

    val hidden = Set(run, loop.result)
    val edges = List.newBuilder[Edge]
    val steps = List.newBuilder[(Read, Facts)]
    val tests = List.newBuilder[Test]

    def record(t: Option[Term], facts: Facts): Unit = t match {
      case Some(r @ Read(_, d)) if d != 0 => steps += ((r, facts))
      case _                              => ()
    }

    // Delay the representation choice until every back edge has been
    // seen. The resulting tree has no unsupported native assignments.
    type Build = Set[LocalAnonMut] => Body[A]
    def parse(e: Expr[A], env: Aliases, facts: Facts): Option[Build] =
      e match {
        case Let(name, rhs, in) if readOnly(rhs, hidden, repeatedCall) =>
          val t = term(rhs, env)
          record(t, facts)
          val next = t.fold(env - name)(v => env.updated(name, v))
          parse(in, next, facts).map { build => chosen =>
            Body.Bind(name, rhs, t.filter(_.available(chosen)), build(chosen))
          }
        case If(c, yes, no) if readOnly(c, hidden, repeatedCall) =>
          val test = comparison(c, env)
          test.foreach(t => tests += t)
          val fact = test.map(_.fact)
          for {
            y <- parse(yes, env, fact.fold(facts)(_ :: facts))
            n <- parse(no, env, fact.fold(facts)(f => S.Not(f) :: facts))
          } yield chosen => {
            val native = test.filter(t =>
              t.left.available(chosen) && t.right.available(chosen)
            )
            Body.Branch(c, native, y(chosen), n(chosen))
          }
        case Always(
              SetMut(`run`, FalseExpr),
              Always(SetMut(dest, ret), UnitExpr)
            ) if dest == loop.result && readOnly(ret, hidden, exitCall) =>
          Some(_ => Body.Finish(e))
        case Always.SetChain(sets, UnitExpr) =>
          // Only a terminal chain can write. Reject sequential dependencies
          // on an earlier write, but allow the old values saved by lowering.
          var written = Set.empty[LocalAnonMut]
          val ok = sets.forall { case (m, rhs) =>
            val valid = slots(m) && !written(m) && readOnly(
              rhs,
              hidden ++ written,
              repeatedCall
            )
            written += m
            valid
          }
          Option.when(ok) {
            val writes = sets.map { case (m, rhs) =>
              val t = term(rhs, env)
              record(t, facts)
              (m, rhs, t)
            }
            edges += Edge(facts, writes.iterator.map((m, _, t) => (m, t)).toMap)
            chosen =>
              val boxed = writes.toList.collect {
                case (m, rhs, _) if !chosen(m) => m -> rhs
              }
              val native = writes.toList.collect {
                case (m, _, Some(t)) if chosen(m) => m -> t
              }
              Body.Update(boxed, native)
          }
        case _ => None
      }

    parse(loop.effectExpr, Map.empty, Nil).flatMap { body =>
      val back = edges.result()
      val used = steps.result().distinct
      val comparisons = tests.result()
      // No guard can succeed for an out-of-range literal.
      val seeds = init.init.flatMap {
        case (m, e @ Literal(_)) => literal(e).map(n => m -> Some(n))
        case (_, CursorZero | MakeEnum(_, _, _) | MakeStruct(_)) => None
        case (m, _) => Some(m -> None)
      }
      if (back.isEmpty || used.isEmpty) None
      else {
        val (fixed, guarded) =
          select(seeds, back, used, comparisons, canClone, prove)
        val chosen = fixed ++ guarded.toList.flatMap(_._2)
        Option.when(chosen.nonEmpty) {
          val constants = seeds.collect {
            case (m, Some(n)) if chosen(m) => m -> n
          }.toMap
          Plan(init, loop, constants, guarded.map(_._1), body(chosen))
        }
      }
    }
  }

  private val zero = S.IntConst(0)
  private val max = S.IntConst(Long.MaxValue)
  private def signed(n: S.IntExpr): S.BoolExpr =
    S.And(S.Lte(S.IntConst(Long.MinValue), n), S.Lte(n, max))

  // Prove a whole group together. The sum bound is an invariant over
  // mathematical integers only. It is never computed by generated code.
  private def select(
      seeds: List[(LocalAnonMut, Option[Long])],
      back: List[Edge],
      used: List[(Read, Facts)],
      tests: List[Test],
      cloneSmall: Boolean,
      prove: (S.BoolExpr, Facts) => Boolean
  ): (Set[LocalAnonMut], Option[(LocalAnonMut, Set[LocalAnonMut])]) = {
    def safe(
        group: NonEmptyList[(LocalAnonMut, S.IntExpr)],
        entry: Facts
    )(inv: NonEmptyList[S.IntExpr] => S.BoolExpr): Boolean = {
      val names = group.map(_._1)
      val assumption = inv(names.map(variable))
      back.forall { e =>
        names.forall(m => e.next(m).exists(_.available(_ == m)))
      } &&
      prove(inv(group.map(_._2)), entry) &&
      used.forall { case (r, path) =>
        !names.exists(_ == r.slot) || prove(
          signed(r.integer),
          assumption :: path
        )
      } &&
      back.forall { e =>
        names.traverse(m => e.next(m).map(_.integer)).exists { next =>
          prove(inv(next), assumption :: e.facts)
        }
      }
    }

    def moves(m: LocalAnonMut, step: -1 | 1): Boolean =
      back.exists(_.next(m).contains(Read(m, step)))

    // An equality against the next count suggests a reset interval.
    // The prover still has to check the reset and every other back edge.
    def single(m: LocalAnonMut, seed: S.IntExpr, entry: Facts): Boolean = {
      val lower = seed match {
        case S.IntConst(n) if n < 0 => S.IntConst(Long.MinValue)
        case _                      => zero
      }
      val upper = tests
        .collectFirst {
          case Test(Read(`m`, 1), _, Const(n)) if n > 0 => S.IntConst(n - 1)
        }
        .getOrElse(max)
      (moves(m, -1) || moves(m, 1)) &&
      safe(NonEmptyList.one(m -> seed), entry) { xs =>
        S.And(S.Lte(lower, xs.head), S.Lte(xs.head, upper))
      }
    }

    def counters(
        m: LocalAnonMut,
        seed: S.IntExpr,
        entry: Facts
    ): Set[LocalAnonMut] = {
      val paired =
        if (!moves(m, -1)) None
        else
          seeds.collectFirst {
            case (other, Some(0L))
                if other != m && moves(other, 1) &&
                  safe(NonEmptyList.of(m -> seed, other -> zero), entry) { ns =>
                    val a = ns.head
                    val b = ns.last
                    S.And(
                      S.Lte(zero, a),
                      S.Lte(zero, b),
                      S.Lte(S.Add(Vector(a, b)), max)
                    )
                  } =>
              other
          }
      paired match {
        case Some(other)                    => Set(m, other)
        case None if single(m, seed, entry) => Set(m)
        case None                           => Set.empty
      }
    }

    val fixed = seeds.iterator
      .collect { case (m, Some(n)) =>
        counters(m, S.IntConst(n), Nil)
      }
      .flatten
      .toSet
    val guarded =
      if (!cloneSmall) None
      else {
        val seed: S.IntExpr = S.Var("seed")
        val entry = List(S.Lte(zero, seed), S.Lte(seed, max))
        seeds.iterator
          .collect {
            // Require an Int comparison as well as a resolved Predef decrement.
            // Never infer an Int just from a BValue tag or a loop position.
            case (m, None) if moves(m, -1) && tests.exists {
                  case Test(Read(`m`, 0), _, Const(_)) => true
                  case _                               => false
                } =>
              m -> counters(m, seed, entry)
          }
          .find(_._2.nonEmpty)
      }
    (fixed, guarded)
  }
}
