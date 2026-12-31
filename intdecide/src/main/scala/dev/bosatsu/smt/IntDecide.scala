package dev.bosatsu.smt

import cats.syntax.all.*
import scala.collection.immutable.{IntMap, SortedMap}
import scala.collection.mutable

import SmtExpr.*

/** Decides whether facts imply a goal over the integers, for the Int
  * obligations of the recursion check, without an external solver.
  *
  * Terms mean what they mean in the SMT-LIB that `SmtToSExpr` renders: `div`
  * and `mod` by a nonzero constant `k` are Euclidean (`n == k * q + r` with
  * `0 <= r < |k|`), `+`, `-` and `*` with one argument are that argument, and
  * Int and Bool variables are separate even when they share a name. Bosatsu's
  * own `div` and `mod_Int` are built from these by `SmtExpr.bosatsuDiv` and
  * `bosatsuMod`.
  *
  * The fragment it decides is linear integer arithmetic with booleans: Int
  * constants and variables, `+`, `-`, multiplication by a constant, `div` and
  * `mod` by a nonzero constant, `ite`, comparisons, Bool constants and
  * variables, and every connective. It works in three steps:
  *
  *   1. `SmtExpr.pathImplies` (with `LinearBounds`) proves the common goals
  *      quickly.
  *   2. Otherwise the facts and the negated goal are put in negation normal
  *      form over linear constraints. Each `div` or `mod` by a constant `k`
  *      becomes a fresh quotient `q` and remainder `r` with `n == k * q + r`
  *      and `0 <= r <= |k| - 1`, and each Int `ite` a fresh variable equal to
  *      one branch or the other. `ite`s whose conditions and branches translate
  *      the same share their variable, as do `ite c a b` and `ite (not c) b a`.
  *   3. A search looks for values making all of that true. Constraints that
  *      must hold go to the Omega test (`Omega`), which is exact over the
  *      integers. A disjunction is only split when the values found so far make
  *      it false, so disjunctions that don't matter cost nothing, and its parts
  *      that a constraint already asserted decides (one bounding the same
  *      terms) are dropped or end the disjunction without a split.
  *
  * No values means the goal is proved. Values found are checked on the facts
  * and goal themselves before they are reported as a counterexample.
  *
  * Terms outside the fragment (products of variables, uninterpreted functions)
  * are read as unknown integers or booleans, the same one for the same term.
  * That keeps every proof sound, since it only forgets what the term is, but
  * values found that way may not be a real counterexample; those that aren't
  * give `Unknown`.
  *
  * Division by a term `d` that isn't a nonzero constant is outside the fragment
  * too, and less is forgotten of it. It is read as three unknowns, the quotient
  * `q`, the remainder `r` and the product `p` of `d` and `q`, with linear facts
  * that hold of them: where `d` isn't zero, `n == p + r`, `0 <= r <= |d| - 1`,
  * and `p` is zero when `q` is, and otherwise at least as far from zero as `q`
  * and `d` are (see `Translator.termDivMod`). Where `d` is zero, SMT-LIB
  * doesn't say what `q` and `r` are, and they stay unknown. A quotient times
  * its divisor is read as `p`. So `0 <= a mod b < b` follows from `b > 0`,
  * which is what shows that Euclid's algorithm ends, as do `0 <= a div b <= a`
  * from `a >= 0` and `b > 0`, and `a == (a div b) * b + a mod b` from `b != 0`.
  *
  * The work is bounded by a limit: reaching it gives `Unknown`, which the
  * recursion check reports as a failure, as it did for z3's `unknown`.
  */
object IntDecide {

  /** A value for every variable of the facts and goal (those only inside an
    * uninterpreted function's arguments aside).
    */
  final case class Model(
      ints: SortedMap[String, BigInt],
      bools: SortedMap[String, Boolean]
  ) derives CanEqual

  enum Reason derives CanEqual {

    /** The work limit was reached. */
    case WorkLimit

    /** Values were found that make the facts true and the goal false when the
      * terms outside the fragment are read as unknowns, but not for the terms
      * themselves.
      */
    case OutsideFragment

    /** Values were found for terms in the fragment that don't make the facts
      * true and the goal false. This is a bug in this procedure, never a
      * property of the goal; it is reported rather than thrown so the compiler
      * still explains what it couldn't prove.
      */
    case UnverifiedCounterexample

    def message: String =
      this match {
        case WorkLimit =>
          "the Int decision procedure reached its work limit"
        case OutsideFragment =>
          "the obligation depends on terms outside linear integer arithmetic, such as a product of variables or division by a variable"
        case UnverifiedCounterexample =>
          "internal error: the Int decision procedure found values that do not refute the obligation"
      }
  }

  enum Result derives CanEqual {
    case Proved
    case Refuted(counterexample: Model)
    case Unknown(reason: Reason)
  }

  /** About 100 times the most work any obligation from test_workspace or the
    * recursion check's tests needs (under 2,000), and about 0.2 seconds on a
    * laptop when a call runs out.
    */
  val DefaultWorkLimit: Long = 200000L

  /** Whether the facts imply the goal.
    *
    * Laws, for every goal, facts and limit:
    *   - if the result is `Proved`, the goal holds at every value of the
    *     variables where every fact holds, under every interpretation of
    *     division by zero
    *   - if the result is `Refuted(m)`, every fact holds at `m` and the goal
    *     doesn't, under every interpretation of division by zero
    *   - for facts and a goal in the fragment, with a limit large enough, the
    *     result is never `Unknown`; so then it is `Proved` exactly when the
    *     goal follows
    */
  def implies(
      goal: BoolExpr,
      facts: Iterable[BoolExpr],
      workLimit: Long
  ): Result = {
    val factList = facts.toVector
    if (SmtExpr.pathImplies(goal, factList)) Result.Proved
    else decide(goal, factList, workLimit)
  }

  private def decide(
      goal: BoolExpr,
      facts: Vector[BoolExpr],
      workLimit: Long
  ): Result = {
    val budget = Omega.Budget(workLimit)
    val tr = new Translator(budget)
    // numbered in order of appearance, including those translating drops,
    // such as the condition of an ite with equal branches
    facts.foreach(tr.registerBool)
    tr.registerBool(goal)
    val parts =
      facts.map(tr.bool(_, positive = true)) :+ tr.bool(goal, positive = false)
    // the definitions of the fresh variables, built while translating
    val formula = Nnf.all(tr.definitions ::: parts.toList)
    if (budget.exhausted) Result.Unknown(Reason.WorkLimit)
    else
      new Search(budget).run(formula) match {
        case Search.Outcome.Unsat            => Result.Proved
        case Search.Outcome.GaveUp           => Result.Unknown(Reason.WorkLimit)
        case Search.Outcome.Sat(ints, bools) =>
          val model = tr.model(ints, bools)
          if (refutes(model, goal, facts)) Result.Refuted(model)
          else if (tr.abstracted) Result.Unknown(Reason.OutsideFragment)
          else Result.Unknown(Reason.UnverifiedCounterexample)
      }
  }

  // True when every fact holds at the model and the goal doesn't, with
  // nothing depending on division by zero or an uninterpreted function.
  private def refutes(
      model: Model,
      goal: BoolExpr,
      facts: Vector[BoolExpr]
  ): Boolean =
    facts.forall(evalBool(_, model).contains(true)) && evalBool(goal, model)
      .contains(false)

  // Euclidean division for d != 0: n == d * q + r with 0 <= r < |d|.
  private def euclid(n: BigInt, d: BigInt): (BigInt, BigInt) = {
    val r = n.mod(d.abs)
    ((n - r) / d, r)
  }

  /** The value of `e` at the model with SMT-LIB semantics, or None if it
    * depends on division by zero, an uninterpreted function, or `+`, `-` or `*`
    * with no arguments.
    *
    * Bosatsu's `n.div(0) == 0` and `n.mod_Int(0) == n` aren't SMT-LIB's, which
    * leaves `div` and `mod` by zero unspecified, and they don't need to be
    * here: `SmtExpr.bosatsuDiv` and `bosatsuMod` test the divisor for zero with
    * an `ite` and give those values themselves, so the `Div` and `Mod` they
    * build are only reached with a nonzero divisor. A `Div` or `Mod` by zero
    * can only come from a term built some other way, and since its value isn't
    * defined, it has none here.
    */
  private[smt] def evalInt(e: IntExpr, model: Model): Option[BigInt] =
    e match {
      case IntConst(n) => Some(n)
      case Var(name)   => Some(model.ints.getOrElse(name, BigInt(0)))
      case Add(args)   =>
        if (args.isEmpty) None else args.traverse(evalInt(_, model)).map(_.sum)
      case Sub(args) =>
        if (args.isEmpty) None
        else
          args
            .traverse(evalInt(_, model))
            .map(vs => vs.tail.foldLeft(vs.head)(_ - _))
      case Mul(args) =>
        if (args.isEmpty) None
        else args.traverse(evalInt(_, model)).map(_.product)
      case Div(n, d) =>
        (evalInt(n, model), evalInt(d, model)).tupled.flatMap { case (nv, dv) =>
          if (dv == 0) None else Some(euclid(nv, dv)._1)
        }
      case Mod(n, d) =>
        (evalInt(n, model), evalInt(d, model)).tupled.flatMap { case (nv, dv) =>
          if (dv == 0) None else Some(euclid(nv, dv)._2)
        }
      case Ite(c, t, f) =>
        evalBool(c, model).flatMap(b => evalInt(if (b) t else f, model))
      case App(_, _) => None
    }

  /** The value of `e` at the model with SMT-LIB semantics; None as for
    * `evalInt`.
    */
  private[bosatsu] def evalBool(e: BoolExpr, model: Model): Option[Boolean] = {
    def cmp(l: IntExpr, r: IntExpr)(
        fn: (BigInt, BigInt) => Boolean
    ): Option[Boolean] =
      (evalInt(l, model), evalInt(r, model)).mapN(fn)
    def both(l: BoolExpr, r: BoolExpr)(
        fn: (Boolean, Boolean) => Boolean
    ): Option[Boolean] =
      (evalBool(l, model), evalBool(r, model)).mapN(fn)
    def bools(args: Vector[BoolExpr]): Option[Vector[Boolean]] =
      args.traverse(evalBool(_, model))

    e match {
      case BoolConst(b)  => Some(b)
      case Var(name)     => Some(model.bools.getOrElse(name, false))
      case Lt(l, r)      => cmp(l, r)(_ < _)
      case Lte(l, r)     => cmp(l, r)(_ <= _)
      case Gt(l, r)      => cmp(l, r)(_ > _)
      case Gte(l, r)     => cmp(l, r)(_ >= _)
      case EqInt(l, r)   => cmp(l, r)(_ == _)
      case EqBool(l, r)  => both(l, r)(_ == _)
      case Xor(l, r)     => both(l, r)(_ != _)
      case Implies(l, r) => both(l, r)((a, b) => !a || b)
      case Not(in)       => evalBool(in, model).map(!_)
      case And(args)     => bools(args).map(_.forall(identity))
      case Or(args)      => bools(args).map(_.exists(identity))
      case Ite(c, t, f)  =>
        evalBool(c, model).flatMap(b => evalBool(if (b) t else f, model))
      case App(_, _) => None
    }
  }

  /** A formula in negation normal form over linear constraints and Bool
    * variables (numbered by Int, apart from the Int variables).
    */
  private enum Nnf derives CanEqual {
    case Atom(constraint: Omega.Constraint)
    case Lit(boolVar: Int, value: Boolean)
    // true when every part is; All(Nil) is true
    case All(parts: List[Nnf])
    // true when some part is; AnyOf(Nil) is false
    case AnyOf(parts: List[Nnf])
  }

  private object Nnf {
    val True: Nnf = All(Nil)
    val False: Nnf = AnyOf(Nil)

    def all(parts: List[Nnf]): Nnf = {
      val flat = parts.flatMap {
        case All(ps) => ps
        case other   => other :: Nil
      }
      if (flat.contains(False)) False
      else
        flat match {
          case one :: Nil => one
          case _          => All(flat)
        }
    }

    def anyOf(parts: List[Nnf]): Nnf = {
      val flat = parts.flatMap {
        case AnyOf(ps) => ps
        case other     => other :: Nil
      }
      if (flat.contains(True)) True
      else
        flat match {
          case one :: Nil => one
          case _          => AnyOf(flat)
        }
    }

    def geq(f: Omega.Form): Nnf =
      if (f.isConstant) { if (f.const >= 0) True else False }
      else Atom(Omega.Constraint.Geq(f))

    def eq(f: Omega.Form): Nnf =
      if (f.isConstant) { if (f.const == 0) True else False }
      else Atom(Omega.Constraint.Eq(f))
  }

  /** Translates facts and goal into Nnf, numbering variables as it goes. One
    * instance per call of `decide`, so its mutable state never escapes.
    */
  final private class Translator(budget: Omega.Budget) {
    private val intIds = mutable.LinkedHashMap.empty[String, Int]
    private val boolIds = mutable.LinkedHashMap.empty[String, Int]
    private var nextInt = 0
    private var nextBool = 0
    // the same term always gets the same fresh variable
    private val divMods =
      mutable.HashMap.empty[(Omega.Form, BigInt), (Int, Int)]
    private val termDivMods =
      mutable.HashMap.empty[(Omega.Form, Omega.Form), TermDivMod]
    // by quotient variable of a TermDivMod: its divisor and its product
    private val quotientProducts = mutable.HashMap.empty[Int, (Omega.Form, Int)]
    private val iteTerms = mutable.HashMap.empty[IntExpr, Omega.Form]
    private val iteVars =
      mutable.HashMap.empty[(Nnf, Omega.Form, Omega.Form), Int]
    // by the variable of an `ite`
    private val iteDefs = mutable.HashMap.empty[Int, IteDef]
    private val opaqueInts = mutable.HashMap.empty[IntExpr, Int]
    private val opaqueBools = mutable.HashMap.empty[BoolExpr, Int]
    private var defs = List.empty[Nnf]
    private var readUnknowns = false

    /** True once a term outside the fragment was read as an unknown. */
    def abstracted: Boolean = readUnknowns

    /** What the fresh variables mean, in the order they were made. */
    def definitions: List[Nnf] = defs.reverse

    private def freshInt(): Int = {
      val v = nextInt
      nextInt += 1
      v
    }

    private def freshBool(): Int = {
      val v = nextBool
      nextBool += 1
      v
    }

    private def intVar(name: String): Int =
      intIds.get(name) match {
        case Some(v) => v
        case None    =>
          val v = freshInt()
          intIds.update(name, v)
          v
      }

    private def boolVar(name: String): Int =
      boolIds.get(name) match {
        case Some(v) => v
        case None    =>
          val v = freshBool()
          boolIds.update(name, v)
          v
      }

    /** Numbers the variables of e, those only inside an uninterpreted
      * function's arguments aside: their sorts aren't known.
      */
    def registerInt(e: IntExpr): Unit = {
      val _ = budget.spend(1)
      e match {
        case IntConst(_)  => ()
        case Var(name)    => val _ = intVar(name)
        case Add(args)    => args.foreach(registerInt)
        case Sub(args)    => args.foreach(registerInt)
        case Mul(args)    => args.foreach(registerInt)
        case Div(n, d)    => registerInt(n); registerInt(d)
        case Mod(n, d)    => registerInt(n); registerInt(d)
        case Ite(c, t, f) => registerBool(c); registerInt(t); registerInt(f)
        case App(_, _)    => ()
      }
    }

    def registerBool(e: BoolExpr): Unit = {
      val _ = budget.spend(1)
      e match {
        case BoolConst(_)  => ()
        case Var(name)     => val _ = boolVar(name)
        case Not(in)       => registerBool(in)
        case And(args)     => args.foreach(registerBool)
        case Or(args)      => args.foreach(registerBool)
        case Implies(l, r) => registerBool(l); registerBool(r)
        case EqBool(l, r)  => registerBool(l); registerBool(r)
        case Xor(l, r)     => registerBool(l); registerBool(r)
        case Ite(c, t, f)  => registerBool(c); registerBool(t); registerBool(f)
        case Lt(l, r)      => registerInt(l); registerInt(r)
        case Lte(l, r)     => registerInt(l); registerInt(r)
        case Gt(l, r)      => registerInt(l); registerInt(r)
        case Gte(l, r)     => registerInt(l); registerInt(r)
        case EqInt(l, r)   => registerInt(l); registerInt(r)
        case App(_, _)     => ()
      }
    }

    // An unknown integer standing for a term outside the fragment.
    private def opaqueInt(e: IntExpr): Omega.Form = {
      readUnknowns = true
      val v = opaqueInts.get(e) match {
        case Some(v) => v
        case None    =>
          val v = freshInt()
          opaqueInts.update(e, v)
          v
      }
      Omega.Form.variable(v)
    }

    private def opaqueBool(e: BoolExpr): Int = {
      readUnknowns = true
      opaqueBools.get(e) match {
        case Some(v) => v
        case None    =>
          val v = freshBool()
          opaqueBools.update(e, v)
          v
      }
    }

    // The quotient and remainder of n by k != 0.
    private def divMod(n: Omega.Form, k: BigInt): (Int, Int) =
      divMods.get((n, k)) match {
        case Some(qr) => qr
        case None     =>
          val q = freshInt()
          val r = freshInt()
          val rf = Omega.Form.variable(r)
          // n == k * q + r and 0 <= r <= |k| - 1
          defs = Nnf.geq((-rf).plus(k.abs - 1)) :: Nnf.geq(rf) ::
            Nnf.eq(n - (Omega.Form.variable(q) * k) - rf) :: defs
          divMods.update((n, k), (q, r))
          (q, r)
      }

    // The quotient q and remainder r of n by d, for a d that isn't a nonzero
    // constant, and p, which stands for the product `d * q`.
    //
    // `n == d * q + r` has a product of unknowns in it, so it can't be given
    // to Omega. Instead q, r and p are three unknown integers, the same three
    // for the same n and d (`div` and `mod` are functions of the values of
    // their arguments, also by zero), and these facts are kept. Each is
    // linear, and each is true of Euclidean division:
    //
    //   - where d isn't zero, `n == p + r` and `0 <= r <= |d| - 1`
    //   - where d isn't zero, how p lies between its factors. Write e for
    //     `|d|` and t for q with the sign of d, so that `p == e * t` and
    //     `e >= 1`. Then
    //       `t >= 1` gives `(t - 1) * (e - 1) >= 0`, which is
    //         `p >= t + e - 1`,
    //       `t <= -1` gives `(-t - 1) * (e - 1) >= 0`, which is
    //         `p <= t - e + 1`,
    //       `t == 0` gives `p == 0`
    //   - where d is zero, `p == 0`
    //
    // Nothing is said of q and r where d is zero: SMT-LIB leaves `div` and
    // `mod` unspecified there. (For a d that is the constant zero the facts
    // for a nonzero d fold to true.)
    //
    // These are enough for what a recursion on a quotient or a remainder
    // needs. For d >= 1: `0 <= r < d`; `n >= 0` gives `0 <= q <= n` and
    // `r <= n`; `n < 0` gives `n <= q <= -1`; `0 <= n < d` gives `q == 0` and
    // `r == n`; and `n >= 1` with `d >= 2` gives `q < n`. They are not all
    // there is to know: `2 * q <= n` for `d >= 2` does not follow from them.
    //
    // Forgetting what q, r and p are keeps every proof sound, and, as with
    // `opaqueInt`, values found may not be a counterexample.
    private def termDivMod(n: Omega.Form, d: Omega.Form): TermDivMod = {
      readUnknowns = true
      termDivMods.get((n, d)) match {
        case Some(qrp) => qrp
        case None      =>
          val qrp = TermDivMod(freshInt(), freshInt(), freshInt())
          val qf = Omega.Form.variable(qrp.quotient)
          val rf = Omega.Form.variable(qrp.remainder)
          val pf = Omega.Form.variable(qrp.product)
          val one = BigInt(1)
          // What holds where `e >= 1`, for e and t as above: `d` and `q`, or
          // `-d` and `-q`.
          def nonzero(e: Omega.Form, t: Omega.Form): Nnf =
            Nnf.anyOf(
              Nnf.geq(-e) ::
                Nnf.all(
                  Nnf.eq(n - pf - rf) ::
                    Nnf.geq(rf) ::
                    // r <= e - 1
                    Nnf.geq(e - rf.plus(one)) ::
                    Nnf.anyOf(
                      // t >= 1 and p >= t + e - 1
                      Nnf.all(
                        Nnf.geq(t.plus(-one)) :: Nnf.geq(
                          pf - t - e.plus(-one)
                        ) :: Nil
                      ) ::
                        // t <= -1 and p <= t - e + 1
                        Nnf.all(
                          Nnf.geq((-t).plus(-one)) :: Nnf.geq(
                            t - e.plus(-one) - pf
                          ) :: Nil
                        ) ::
                        Nnf.all(Nnf.eq(t) :: Nnf.eq(pf) :: Nil) ::
                        Nil
                    ) ::
                    Nil
                ) ::
                Nil
            )
          // d >= 1, d <= -1 or p == 0
          val zero = Nnf.anyOf(
            Nnf.geq(d.plus(-one)) :: Nnf.geq((-d).plus(-one)) :: Nnf.eq(
              pf
            ) :: Nil
          )
          defs = zero :: nonzero(-d, -qf) :: nonzero(d, qf) :: defs
          termDivMods.update((n, d), qrp)
          quotientProducts.update(qrp.quotient, (d, qrp.product))
          qrp
      }
    }

    // The integer m with `y == d * m`, if there is one, for a y that isn't
    // constant.
    private def multipleOf(y: Omega.Form, d: Omega.Form): Option[BigInt] =
      d.coeffs.headOption.flatMap { case (v, dc) =>
        val yc = y.coeff(v)
        if ((yc != 0) && (yc % dc == 0)) {
          val m = yc / dc
          if (d * m == y) Some(m) else None
        } else None
      }

    // `x * y`, for an x and a y that aren't constant, when it is a quotient
    // of `termDivMod` times its divisor. None otherwise.
    //
    // A quotient times a multiple `d * m` of its divisor is `p * m`, for its
    // product p. To find one, a factor is taken apart: a sum times y is the
    // sum of its terms times y, and an `ite` times y is the `ite` of its
    // branches times y, down to constants and to quotients, each of which
    // has to meet a multiple of its own divisor in y. Any other variable
    // there gives None, as does finding no quotient at all. x is taken apart
    // first, then y.
    //
    // Bosatsu's `div(a, b)` is an `ite` on the sign of `b` with a quotient
    // in two of its branches, so this is what reads `div(a, b) * b` as a
    // quotient times its divisor in each branch, and makes
    // `a == div(a, b) * b + mod_Int(a, b)` follow for every `b`.
    //
    // The result is exact: it forgets nothing that the quotients it is built
    // from don't. It is built only once a reading is found, so a failed
    // attempt leaves no variables behind.
    private def product(x: Omega.Form, y: Omega.Form): Option[Omega.Form] = {
      // nested `ite`s multiply out, so the variables looked at are bounded
      var steps = Translator.ProductSteps

      // `x * y`, taking x apart: each variable of x times y, added up with
      // the constant part of x times y.
      def times(x: Omega.Form, y: Omega.Form): Option[ProductReading] =
        x.coeffs.toList
          .traverse { case (v, c) => timesVar(v, y).map((c, _)) }
          .map { parts =>
            ProductReading(
              () =>
                parts.foldLeft(y * x.const) { case (acc, (c, part)) =>
                  acc + (part.build() * c)
                },
              parts.exists { case (_, part) => part.metDivisor }
            )
          }

      // `v * y`, for a v that is a quotient or the variable of an `ite`
      def timesVar(v: Int, y: Omega.Form): Option[ProductReading] =
        if ((steps <= 0) || !budget.spend(1)) None
        else {
          steps -= 1
          quotientProducts.get(v) match {
            case Some((d, p)) =>
              multipleOf(y, d).map { m =>
                ProductReading(
                  () => Omega.Form.variable(p) * m,
                  metDivisor = true
                )
              }
            case None =>
              for {
                IteDef(pos, neg, tf, ff) <- iteDefs.get(v)
                ifTrue <- times(tf, y)
                ifFalse <- times(ff, y)
              } yield ProductReading(
                () => iteForm(pos, neg, ifTrue.build(), ifFalse.build()),
                ifTrue.metDivisor || ifFalse.metDivisor
              )
          }
        }

      times(x, y)
        .filter(_.metDivisor)
        .orElse(times(y, x).filter(_.metDivisor))
        .map(_.build())
    }

    private def nonzeroConstant(f: Omega.Form): Option[BigInt] =
      if (f.isConstant && (f.const != 0)) Some(f.const) else None

    def int(e: IntExpr): Omega.Form = {
      val _ = budget.spend(1)
      e match {
        case IntConst(n)                => Omega.Form.constant(n)
        case Var(name)                  => Omega.Form.variable(intVar(name))
        case Add(args) if args.nonEmpty =>
          args.foldLeft(Omega.Form.zero)(_ + int(_))
        case Sub(args) if args.nonEmpty =>
          // one argument renders as that argument, not its negation
          args.tail.foldLeft(int(args.head))(_ - int(_))
        case Mul(args) if args.nonEmpty =>
          val forms = args.map(int)
          val (consts, terms) = forms.partition(_.isConstant)
          val k = consts.foldLeft(BigInt(1))(_ * _.const)
          terms match {
            case Vector()       => Omega.Form.constant(k)
            case Vector(t)      => t * k
            case Vector(t1, t2) =>
              product(t1, t2) match {
                case Some(p) => p * k
                case None    => opaqueInt(e)
              }
            case _ => opaqueInt(e)
          }
        case Div(n, d) =>
          val nf = int(n)
          val df = int(d)
          nonzeroConstant(df) match {
            case Some(k) => Omega.Form.variable(divMod(nf, k)._1)
            case None    => Omega.Form.variable(termDivMod(nf, df).quotient)
          }
        case Mod(n, d) =>
          val nf = int(n)
          val df = int(d)
          nonzeroConstant(df) match {
            case Some(k) => Omega.Form.variable(divMod(nf, k)._2)
            case None    => Omega.Form.variable(termDivMod(nf, df).remainder)
          }
        case Ite(c, t, f) =>
          iteTerms.get(e) match {
            case Some(form) => form
            case None       =>
              val form = ite(c, int(t), int(f))
              iteTerms.update(e, form)
              form
          }
        case Add(_) | Sub(_) | Mul(_) | App(_, _) =>
          // no arguments, which is not valid SMT-LIB, or an uninterpreted
          // function
          opaqueInt(e)
      }
    }

    // `ite c tf ff`: a fresh variable, shared by every `ite` whose condition
    // and branches translate the same, and by `ite (not c) ff tf`, since
    // they are the same term.
    private def ite(c: BoolExpr, tf: Omega.Form, ff: Omega.Form): Omega.Form =
      if (tf == ff) tf
      else iteForm(bool(c, positive = true), bool(c, positive = false), tf, ff)

    // tf where pos holds and ff where neg, its negation, does. `ite` has
    // dealt with equal branches. `product` calls this with the products of
    // the branches of an `ite` it took apart, which differ when the branches
    // do; if two were equal, the variable made here would still be right,
    // only not needed.
    private def iteForm(
        pos: Nnf,
        neg: Nnf,
        tf: Omega.Form,
        ff: Omega.Form
    ): Omega.Form =
      if (pos == Nnf.True) tf
      else if (pos == Nnf.False) ff
      else
        iteVars.get((pos, tf, ff)) match {
          case Some(v) => Omega.Form.variable(v)
          case None    =>
            val v = freshInt()
            val vf = Omega.Form.variable(v)
            defs = Nnf.anyOf(
              Nnf.all(pos :: Nnf.eq(vf - tf) :: Nil) ::
                Nnf.all(neg :: Nnf.eq(vf - ff) :: Nil) ::
                Nil
            ) :: defs
            iteVars.update((pos, tf, ff), v)
            iteVars.update((neg, ff, tf), v)
            iteDefs.update(v, IteDef(pos, neg, tf, ff))
            vf
        }

    /** `e` when positive, else its negation, in negation normal form. */
    def bool(e: BoolExpr, positive: Boolean): Nnf =
      if (!budget.spend(1)) Nnf.False // the result is thrown away
      else {
        def both(l: BoolExpr, lp: Boolean, r: BoolExpr, rp: Boolean): Nnf =
          Nnf.all(bool(l, lp) :: bool(r, rp) :: Nil)
        // over the integers, not (l <= r) is r + 1 <= l
        def lte(l: IntExpr, r: IntExpr, pos: Boolean): Nnf =
          if (pos) Nnf.geq(int(r) - int(l))
          else Nnf.geq(int(l) - int(r) - Omega.Form.constant(BigInt(1)))

        e match {
          case BoolConst(b) => if (b == positive) Nnf.True else Nnf.False
          case Var(name)    => Nnf.Lit(boolVar(name), positive)
          case Not(in)      => bool(in, !positive)
          case And(args)    =>
            val parts = args.toList.map(bool(_, positive))
            if (positive) Nnf.all(parts) else Nnf.anyOf(parts)
          case Or(args) =>
            val parts = args.toList.map(bool(_, positive))
            if (positive) Nnf.anyOf(parts) else Nnf.all(parts)
          case Implies(l, r) =>
            if (positive) Nnf.anyOf(bool(l, false) :: bool(r, true) :: Nil)
            else both(l, true, r, false)
          case EqBool(l, r) =>
            if (positive)
              Nnf.anyOf(
                both(l, true, r, true) :: both(l, false, r, false) :: Nil
              )
            else
              Nnf.anyOf(
                both(l, true, r, false) :: both(l, false, r, true) :: Nil
              )
          case Xor(l, r)    => bool(EqBool(l, r), !positive)
          case Ite(c, t, f) =>
            Nnf.anyOf(
              both(c, true, t, positive) :: both(c, false, f, positive) :: Nil
            )
          case Lt(l, r) => lte(Add(Vector(l, IntConst(BigInt(1)))), r, positive)
          case Lte(l, r) => lte(l, r, positive)
          case Gt(l, r) => lte(Add(Vector(r, IntConst(BigInt(1)))), l, positive)
          case Gte(l, r)   => lte(r, l, positive)
          case EqInt(l, r) =>
            val diff = int(l) - int(r)
            if (positive) Nnf.eq(diff)
            else
              Nnf.anyOf(
                Nnf.geq(diff.plus(BigInt(-1))) :: Nnf.geq(
                  (-diff).plus(BigInt(-1))
                ) :: Nil
              )
          case App(_, _) => Nnf.Lit(opaqueBool(e), positive)
        }
      }

    /** The named variables at the values found; those not found are 0 or false,
      * which the search also assumed.
      */
    def model(ints: IntMap[BigInt], bools: IntMap[Boolean]): Model =
      Model(
        SortedMap.from(intIds.iterator.map { case (name, v) =>
          (name, ints.getOrElse(v, BigInt(0)))
        }),
        SortedMap.from(boolIds.iterator.map { case (name, v) =>
          (name, bools.getOrElse(v, false))
        })
      )
  }

  private object Translator {

    /** How many variables `product` looks at for one `*`. Bosatsu's
      * `div(a, b) * b` takes 4: two `ite`s and two quotients.
      */
    val ProductSteps: Int = 64
  }

  /** The variables for the quotient and remainder of a division by a term that
    * isn't a nonzero constant, and for the divisor times the quotient.
    */
  final private case class TermDivMod(
      quotient: Int,
      remainder: Int,
      product: Int
  )

  /** What the variable of an `ite` is: `ifTrue` where `pos` holds and `ifFalse`
    * where `neg`, the negation of `pos`, does.
    */
  final private case class IteDef(
      pos: Nnf,
      neg: Nnf,
      ifTrue: Omega.Form,
      ifFalse: Omega.Form
  )

  /** A way `Translator.product` found to read a product. `build` makes its
    * form, and the variables that needs, so it is only called once the whole
    * product is read. `metDivisor` is true if a quotient met a multiple of its
    * own divisor in it. A reading without one took apart only `ite`s of
    * constants, and `product` leaves such a product the unknown it was.
    */
  final private case class ProductReading(
      build: () => Omega.Form,
      metDivisor: Boolean
  )

  private object Search {
    enum Outcome derives CanEqual {
      // values for the Int variables of the constraints and the Bool
      // variables that were assigned; any others are 0 and false
      case Sat(ints: IntMap[BigInt], bools: IntMap[Boolean])
      case Unsat
      case GaveUp
    }
  }

  /** Looks for values making an Nnf true. A node holds the constraints and Bool
    * literals that must hold, and the disjunctions still open. It asks Omega
    * for values meeting the constraints, and only splits a disjunction those
    * values (with unassigned Bools false) make false: if they make every open
    * disjunction true they are an answer.
    *
    * Before that, a disjunction with a part that the literals or the bounds of
    * the constraints imply is dropped, and the parts they contradict are
    * dropped from the others; one left with a single part must hold.
    */
  final private class Search(budget: Omega.Budget) {
    import Search.Outcome

    def run(f: Nnf): Outcome =
      node(f :: Nil, Vector.empty, Map.empty, IntMap.empty, Vector.empty)

    // The bounds the constraints so far give, keyed by coefficients k with
    // gcd 1: the least c such that some constraint, tightened, is
    // `k * vars + c >= 0`. Another constraint on the same `k * vars`, or on
    // `-k * vars`, is then decided without Omega. Atoms are never constant
    // (Nnf.geq and Nnf.eq fold those), and one would find no bound here,
    // which only decides less.
    private type Bounds = Map[IntMap[BigInt], BigInt]

    private def boundGeq(bounds: Bounds, f: Omega.Form): Bounds = {
      val t = f.tightened
      bounds.get(t.coeffs) match {
        case Some(c) if c <= t.const => bounds
        case _                       => bounds.updated(t.coeffs, t.const)
      }
    }

    private def bound(bounds: Bounds, c: Omega.Constraint): Bounds =
      c match {
        case Omega.Constraint.Geq(f) => boundGeq(bounds, f)
        case Omega.Constraint.Eq(f)  => boundGeq(boundGeq(bounds, f), -f)
      }

    // Whether f >= 0 follows from the bounds: with f tightened to
    // `k * vars + c1`, they give `k * vars >= -c` for some c <= c1.
    private def impliesGeq(bounds: Bounds, f: Omega.Form): Boolean = {
      val t = f.tightened
      bounds.get(t.coeffs).exists(_ <= t.const)
    }

    // Whether f >= 0 contradicts the bounds: with f tightened to
    // `k * vars + c1`, they give `k * vars <= c2` for some c2 < -c1.
    private def refutesGeq(bounds: Bounds, f: Omega.Form): Boolean = {
      val t = f.tightened
      bounds.get((-t).coeffs).exists(_ + t.const < 0)
    }

    private def holds(
        f: Nnf,
        ints: IntMap[BigInt],
        bools: IntMap[Boolean]
    ): Boolean = {
      val _ = budget.spend(1)
      f match {
        case Nnf.Atom(c)       => c.holds(v => ints.getOrElse(v, BigInt(0)))
        case Nnf.Lit(v, value) => bools.getOrElse(v, false) == value
        case Nnf.All(ps)       => ps.forall(holds(_, ints, bools))
        case Nnf.AnyOf(ps)     => ps.exists(holds(_, ints, bools))
      }
    }

    // Moves what must hold out of todo, then drops the disjuncts that the
    // Bool literals or the bounds rule out, repeating while that leaves one.
    // None if the literals contradict each other or a disjunction is left
    // empty.
    @annotation.tailrec
    private def absorb(
        todo: List[Nnf],
        atoms: Vector[Omega.Constraint],
        bounds: Bounds,
        bools: IntMap[Boolean],
        disjs: Vector[List[Nnf]]
    ): Option[
      (Vector[Omega.Constraint], Bounds, IntMap[Boolean], Vector[List[Nnf]])
    ] =
      todo match {
        case Nnf.Atom(c) :: rest =>
          absorb(rest, atoms :+ c, bound(bounds, c), bools, disjs)
        case Nnf.Lit(v, value) :: rest =>
          bools.get(v) match {
            case Some(other) if other != value => None
            case _                             =>
              absorb(rest, atoms, bounds, bools.updated(v, value), disjs)
          }
        case Nnf.All(ps) :: rest =>
          absorb(ps ::: rest, atoms, bounds, bools, disjs)
        case Nnf.AnyOf(Nil) :: _         => None
        case Nnf.AnyOf(p :: Nil) :: rest =>
          absorb(p :: rest, atoms, bounds, bools, disjs)
        case Nnf.AnyOf(ps) :: rest =>
          absorb(rest, atoms, bounds, bools, disjs :+ ps)
        case Nil =>
          // false wherever the literals and constraints so far hold
          def ruledOut(p: Nnf): Boolean = {
            val _ = budget.spend(1)
            p match {
              case Nnf.Lit(v, value) => bools.get(v).contains(!value)
              case Nnf.Atom(Omega.Constraint.Geq(f)) => refutesGeq(bounds, f)
              case Nnf.Atom(Omega.Constraint.Eq(f))  =>
                refutesGeq(bounds, f) || refutesGeq(bounds, -f)
              case Nnf.All(ps)   => ps.exists(ruledOut)
              case Nnf.AnyOf(ps) => ps.forall(ruledOut)
            }
          }
          // true wherever the literals and constraints so far hold
          def satisfied(p: Nnf): Boolean = {
            val _ = budget.spend(1)
            p match {
              case Nnf.Lit(v, value) => bools.get(v).contains(value)
              case Nnf.Atom(Omega.Constraint.Geq(f)) => impliesGeq(bounds, f)
              case Nnf.Atom(Omega.Constraint.Eq(f))  =>
                impliesGeq(bounds, f) && impliesGeq(bounds, -f)
              case Nnf.All(ps)   => ps.forall(satisfied)
              case Nnf.AnyOf(ps) => ps.exists(satisfied)
            }
          }
          val open =
            disjs.filterNot(_.exists(satisfied)).map(_.filterNot(ruledOut))
          open.indexWhere(_.lengthCompare(1) <= 0) match {
            case -1 => Some((atoms, bounds, bools, open))
            case i  =>
              // empty is a conflict (AnyOf(Nil)), one must hold
              absorb(
                Nnf.AnyOf(open(i)) :: Nil,
                atoms,
                bounds,
                bools,
                open.patch(i, Nil, 1)
              )
          }
      }

    private def node(
        todo: List[Nnf],
        atoms0: Vector[Omega.Constraint],
        bounds0: Bounds,
        bools0: IntMap[Boolean],
        disjs0: Vector[List[Nnf]]
    ): Outcome =
      if (!budget.spend(1)) Outcome.GaveUp
      else
        absorb(todo, atoms0, bounds0, bools0, disjs0) match {
          case None                                => Outcome.Unsat
          case Some((atoms, bounds, bools, disjs)) =>
            Omega.solve(atoms.toList, budget) match {
              case Omega.Result.Unsat     => Outcome.Unsat
              case Omega.Result.GaveUp    => Outcome.GaveUp
              case Omega.Result.Sat(ints) =>
                disjs.indexWhere(d => !d.exists(holds(_, ints, bools))) match {
                  case -1 =>
                    if (budget.exhausted) Outcome.GaveUp
                    else Outcome.Sat(ints, bools)
                  case i =>
                    val rest = disjs.patch(i, Nil, 1)
                    // the first answer wins; GaveUp only if none is found
                    disjs(i).foldLeft(Outcome.Unsat: Outcome) { (acc, p) =>
                      acc match {
                        case Outcome.Sat(_, _) => acc
                        case _                 =>
                          node(p :: Nil, atoms, bounds, bools, rest) match {
                            case sat @ Outcome.Sat(_, _) => sat
                            case Outcome.GaveUp          => Outcome.GaveUp
                            case Outcome.Unsat           => acc
                          }
                      }
                    }
                }
            }
        }
  }
}
