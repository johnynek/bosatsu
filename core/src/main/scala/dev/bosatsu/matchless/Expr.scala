package dev.bosatsu.matchless

import cats.{Applicative, Eq, Id, Order}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{Identifier, InlineBenefitModel, Lit, PackageName, RecursionKind, Require}

import cats.implicits._

// Expr and BoolExpr refer to each other, and their sealed subclasses
// must be defined in the same source file.
sealed abstract class Expr[+A] derives CanEqual
object Expr {
  private def exprTag[A](expr: Expr[A]): Int =
    expr match {
      case _: Lambda[?]           => 0
      case _: WhileExpr[?]        => 1
      case _: Global[?]           => 2
      case Local(_)               => 3
      case ClosureSlot(_)         => 4
      case LocalAnon(_)           => 5
      case LocalAnonMut(_)        => 6
      case _: App[?]              => 7
      case _: Let[?]              => 8
      case _: LetMut[?]           => 9
      case _: If[?]               => 10
      case _: SwitchVariant[?]    => 11
      case _: Always[?]           => 12
      case _: GetEnumElement[?]   => 13
      case _: GetStructElement[?] => 14
      case Literal(_)             => 15
      case _: MakeEnum            => 16
      case _: MakeStruct          => 17
      case ZeroNat                => 18
      case SuccNat                => 19
      case _: PrevNat[?]          => 20
      case _: StringSlice[A]      => 21
      case CursorZero             => 22
    }

  private given Order[LocalAnon] = Order.by(_.ident)
  private given Order[LocalAnonMut] = Order.by(_.ident)
  private given Order[Bindable] = Identifier.Bindable.bindableOrder
  private given Order[Either[LocalAnon, Bindable]] =
    Order[Either[LocalAnon, Bindable]]
  private given Order[Lit] = Order.fromOrdering(using Lit.litOrdering)

  given exprOrder[A: Order]: Order[Expr[A]] with {
    @annotation.tailrec
    private def compareApp2(left: Expr[A], right: Expr[A]): Int =
      (left, right) match {
        case (
              App(fnL, NonEmptyList(argL, tailL :: Nil)),
              App(fnR, NonEmptyList(argR, tailR :: Nil))
            ) =>
          val fnCmp = compareExpr(fnL, fnR)
          if (fnCmp != 0) fnCmp
          else {
            val argCmp = compareExpr(argL, argR)
            if (argCmp != 0) argCmp
            else compareApp2(tailL, tailR)
          }
        case _ =>
          compareExpr(left, right)
      }

    private def compareExpr(left: Expr[A], right: Expr[A]): Int =
      (left, right) match {
        case (
              Lambda(capturesL, recNameL, argsL, bodyL),
              Lambda(capturesR, recNameR, argsR, bodyR)
            ) =>
          val c1 = Order[List[Expr[A]]].compare(capturesL, capturesR)
          if (c1 != 0) c1
          else {
            val c2 = Order[Option[Bindable]].compare(recNameL, recNameR)
            if (c2 != 0) c2
            else {
              val c3 = Order[NonEmptyList[Bindable]].compare(argsL, argsR)
              if (c3 != 0) c3
              else compareExpr(bodyL, bodyR)
            }
          }

        case (
              WhileExpr(condL, effectExprL, resultL),
              WhileExpr(condR, effectExprR, resultR)
            ) =>
          val c1 = Order[BoolExpr[A]].compare(condL, condR)
          if (c1 != 0) c1
          else {
            val c2 = compareExpr(effectExprL, effectExprR)
            if (c2 != 0) c2
            else Order[LocalAnonMut].compare(resultL, resultR)
          }

        case (
              Global(fromL, packL, nameL),
              Global(fromR, packR, nameR)
            ) =>
          val c1 = Order[A].compare(fromL, fromR)
          if (c1 != 0) c1
          else {
            val c2 = Order[PackageName].compare(packL, packR)
            if (c2 != 0) c2
            else Order[Bindable].compare(nameL, nameR)
          }

        case (Local(left), Local(right)) =>
          Order[Bindable].compare(left, right)

        case (ClosureSlot(left), ClosureSlot(right)) =>
          java.lang.Integer.compare(left, right)

        case (LocalAnon(left), LocalAnon(right)) =>
          java.lang.Long.compare(left, right)

        case (LocalAnonMut(left), LocalAnonMut(right)) =>
          java.lang.Long.compare(left, right)

        case (App(_, NonEmptyList(_, _ :: Nil)), App(_, NonEmptyList(_, _ :: Nil))) =>
          compareApp2(left, right)
        case (App(fnL, argsL), App(fnR, argsR)) =>
          val c1 = compareExpr(fnL, fnR)
          if (c1 != 0) c1
          else Order[NonEmptyList[Expr[A]]].compare(argsL, argsR)

        case (Let(argL, valueL, inL), Let(argR, valueR, inR)) =>
          val c1 = Order[Either[LocalAnon, Bindable]].compare(argL, argR)
          if (c1 != 0) c1
          else {
            val c2 = compareExpr(valueL, valueR)
            if (c2 != 0) c2
            else compareExpr(inL, inR)
          }

        case (LetMut(nameL, spanL), LetMut(nameR, spanR)) =>
          val c1 = Order[LocalAnonMut].compare(nameL, nameR)
          if (c1 != 0) c1
          else compareExpr(spanL, spanR)

        case (If(condL, thenL, elseL), If(condR, thenR, elseR)) =>
          val c1 = Order[BoolExpr[A]].compare(condL, condR)
          if (c1 != 0) c1
          else {
            val c2 = compareExpr(thenL, thenR)
            if (c2 != 0) c2
            else compareExpr(elseL, elseR)
          }

        case (
              SwitchVariant(onL, famAritiesL, casesL, defaultL),
              SwitchVariant(onR, famAritiesR, casesR, defaultR)
            ) =>
          val c1 = compareExpr(onL, onR)
          if (c1 != 0) c1
          else {
            val c2 = Order[List[Int]].compare(famAritiesL, famAritiesR)
            if (c2 != 0) c2
            else {
              val c3 =
                Order[NonEmptyList[(Int, Expr[A])]].compare(casesL, casesR)
              if (c3 != 0) c3
              else Order[Option[Expr[A]]].compare(defaultL, defaultR)
            }
          }

        case (Always(condL, thenL), Always(condR, thenR)) =>
          val c1 = Order[BoolExpr[A]].compare(condL, condR)
          if (c1 != 0) c1
          else compareExpr(thenL, thenR)

        case (
              GetEnumElement(argL, variantL, indexL, sizeL, famAritiesL),
              GetEnumElement(argR, variantR, indexR, sizeR, famAritiesR)
            ) =>
          val c1 = compareExpr(argL, argR)
          if (c1 != 0) c1
          else {
            val c2 = java.lang.Integer.compare(variantL, variantR)
            if (c2 != 0) c2
            else {
              val c3 = java.lang.Integer.compare(indexL, indexR)
              if (c3 != 0) c3
              else {
                val c4 = java.lang.Integer.compare(sizeL, sizeR)
                if (c4 != 0) c4
                // Other variants determine whether this field follows a tag in C.
                else Order[List[Int]].compare(famAritiesL, famAritiesR)
              }
            }
          }

        case (
              GetStructElement(argL, indexL, sizeL),
              GetStructElement(argR, indexR, sizeR)
            ) =>
          val c1 = compareExpr(argL, argR)
          if (c1 != 0) c1
          else {
            val c2 = java.lang.Integer.compare(indexL, indexR)
            if (c2 != 0) c2
            else java.lang.Integer.compare(sizeL, sizeR)
          }

        case (Literal(left), Literal(right)) =>
          Order[Lit].compare(left, right)

        case (
              MakeEnum(variantL, arityL, famAritiesL),
              MakeEnum(variantR, arityR, famAritiesR)
            ) =>
          val c1 = java.lang.Integer.compare(variantL, variantR)
          if (c1 != 0) c1
          else {
            val c2 = java.lang.Integer.compare(arityL, arityR)
            if (c2 != 0) c2
            else Order[List[Int]].compare(famAritiesL, famAritiesR)
          }

        case (MakeStruct(arityL), MakeStruct(arityR)) =>
          java.lang.Integer.compare(arityL, arityR)

        case (CursorZero, CursorZero) | (ZeroNat, ZeroNat) =>
          0

        case (SuccNat, SuccNat) =>
          0

        case (l: StringSlice[A], r: StringSlice[A]) =>
          Order[List[Expr[A]]].compare(l.inputs, r.inputs)

        case (PrevNat(ofL), PrevNat(ofR)) =>
          compareExpr(ofL, ofR)

        case _ =>
          java.lang.Integer.compare(exprTag(left), exprTag(right))
      }

    def compare(left: Expr[A], right: Expr[A]): Int =
      compareExpr(left, right)
  }

  def containsWhileExpr[A](expr: Expr[A]): Boolean =
    ExprTraversal.existsValue(expr, enterBodies = true) {
      case WhileExpr(_, _, _) => true
      case _                  => false
    }

  /** Can we re-evaluate this expression across writes to Matchless cells?
    * The bindings and the facts that make field reads valid must still hold.
    * This conservative check also excludes loops, which read a result cell.
    */
  def isStable[A](expr: Expr[A]): Boolean =
    !hasSideEffect(expr) && !readsMutable(expr)

  @annotation.tailrec
  def readsMutable[A](expr: Expr[A]): Boolean =
    expr match {
      case _: Atom[A] | _: ConsExpr => false
      // Cheap arguments are common when inlining. Follow a chain of
      // projections to its base without allocating a traversal worklist.
      case GetEnumElement(base, _, _, _, _) => readsMutable(base)
      case GetStructElement(base, _, _)     => readsMutable(base)
      case LocalAnonMut(_)                  => true
      case _ =>
        ExprTraversal.existsValue(expr, enterBodies = true) {
          case LocalAnonMut(_) | WhileExpr(_, _, _) => true
          case _                                    => false
        }
    }

  def referencesBindable[A](expr: Expr[A], target: Bindable): Boolean = {
    def checkExpr(expr: Expr[A]): Boolean =
      loopExpr(expr)

    @annotation.tailrec
    def loopExprList(todo: List[Expr[A]]): Boolean =
      todo match {
        case head :: tail =>
          if (checkExpr(head)) true
          else loopExprList(tail)
        case Nil          =>
          false
      }

    @annotation.tailrec
    def loopBranches(todo: List[(Int, Expr[A])]): Boolean =
      todo match {
        case (_, branch) :: tail =>
          if (checkExpr(branch)) true
          else loopBranches(tail)
        case Nil                 =>
          false
      }

    @annotation.tailrec
    def loopExpr(expr: Expr[A]): Boolean =
      expr match {
        case Local(name) =>
          name == target
        case Lambda(captures, recName, args, body) =>
          if (loopExprList(captures)) true
          else if (recName.contains(target) || args.exists(_ == target)) false
          else loopExpr(body)
        case WhileExpr(cond, effectExpr, _) =>
          if (BoolExpr.referencesBindable(cond, target)) true
          else loopExpr(effectExpr)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          existsApp2(app)(checkExpr)
        case App(fn, args) =>
          if (checkExpr(fn)) true
          else loopExprList(args.toList)
        case Let(arg, value, in) =>
          if (checkExpr(value)) true
          else
            arg match {
              case Right(name) if name == target => false
              case _                             => loopExpr(in)
            }
        case LetMut(_, in) =>
          loopExpr(in)
        case If(cond, thenExpr, elseExpr) =>
          if (BoolExpr.referencesBindable(cond, target)) true
          else if (checkExpr(thenExpr)) true
          else loopExpr(elseExpr)
        case SwitchVariant(on, _, cases, default) =>
          if (checkExpr(on)) true
          else if (loopBranches(cases.toList)) true
          else
            default match {
              case Some(defaultExpr) => loopExpr(defaultExpr)
              case None              => false
            }
        case Always(cond, thenExpr) =>
          if (BoolExpr.referencesBindable(cond, target)) true
          else loopExpr(thenExpr)
        case s: StringSlice[A] => loopExprList(s.inputs)
        case PrevNat(of) =>
          loopExpr(of)
        case ge: GetEnumElement[?] =>
          loopExpr(ge.arg)
        case gs: GetStructElement[?] =>
          loopExpr(gs.arg)
        case _: Atom[A] | LocalAnonMut(_) | _: ConsExpr =>
          false
      }

    loopExpr(expr)
  }

  def referencesLocalAnon[A](expr: Expr[A], target: Long): Boolean = {
    def checkExpr(expr: Expr[A]): Boolean =
      loopExpr(expr)

    @annotation.tailrec
    def loopExprList(todo: List[Expr[A]]): Boolean =
      todo match {
        case head :: tail =>
          if (checkExpr(head)) true
          else loopExprList(tail)
        case Nil          =>
          false
      }

    @annotation.tailrec
    def loopBranches(todo: List[(Int, Expr[A])]): Boolean =
      todo match {
        case (_, branch) :: tail =>
          if (checkExpr(branch)) true
          else loopBranches(tail)
        case Nil                 =>
          false
      }

    @annotation.tailrec
    def loopExpr(expr: Expr[A]): Boolean =
      expr match {
        case LocalAnon(id) =>
          id == target
        case Lambda(captures, _, _, body) =>
          if (loopExprList(captures)) true
          else loopExpr(body)
        case WhileExpr(cond, effectExpr, _) =>
          if (BoolExpr.referencesLocalAnon(cond, target)) true
          else loopExpr(effectExpr)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          existsApp2(app)(checkExpr)
        case App(fn, args) =>
          if (checkExpr(fn)) true
          else loopExprList(args.toList)
        case Let(arg, value, in) =>
          if (checkExpr(value)) true
          else
            arg match {
              case Left(LocalAnon(id)) if id == target => false
              case _                                   => loopExpr(in)
            }
        case LetMut(_, in) =>
          loopExpr(in)
        case If(cond, thenExpr, elseExpr) =>
          if (BoolExpr.referencesLocalAnon(cond, target)) true
          else if (checkExpr(thenExpr)) true
          else loopExpr(elseExpr)
        case SwitchVariant(on, _, cases, default) =>
          if (checkExpr(on)) true
          else if (loopBranches(cases.toList)) true
          else
            default match {
              case Some(defaultExpr) => loopExpr(defaultExpr)
              case None              => false
            }
        case Always(cond, thenExpr) =>
          if (BoolExpr.referencesLocalAnon(cond, target)) true
          else loopExpr(thenExpr)
        case s: StringSlice[A] => loopExprList(s.inputs)
        case PrevNat(of) =>
          loopExpr(of)
        case ge: GetEnumElement[?] =>
          loopExpr(ge.arg)
        case gs: GetStructElement[?] =>
          loopExpr(gs.arg)
        case _: Atom[A] | LocalAnonMut(_) | _: ConsExpr =>
          false
      }

    loopExpr(expr)
  }

  def usesBinding[A](expr: Expr[A], arg: Either[LocalAnon, Bindable]): Boolean =
    arg match {
      case Right(name) =>
        referencesBindable(expr, name)
      case Left(LocalAnon(id)) =>
        referencesLocalAnon(expr, id)
    }

  // Use this for erased newtype constructors. Recognize existing identities
  // by shape so their distinct parameter names survive simplification.
  val Identity: Lambda[Nothing] = {
    val arg = Identifier.Synthetic("_identity")
    Lambda(Nil, None, NonEmptyList.one(arg), Local(arg))
  }

  def isIdentity[A](expr: Expr[A]): Boolean =
    expr match {
      case Lambda(Nil, None, NonEmptyList(x, Nil), Local(y)) => x == y
      case _                                                => false
    }

  // Matchless retains the right-deep binary application shape of TypedExpr.
  def foldApp2[A, B](root: Expr[A], initial: B)(
      step: (B, Expr[A], Expr[A]) => B
  ): (B, Expr[A]) = {
    @annotation.tailrec
    def loop(expr: Expr[A], acc: B): (B, Expr[A]) =
      expr match {
        case App(fn, NonEmptyList(arg, tail :: Nil)) =>
          loop(tail, step(acc, fn, arg))
        case _ =>
          (acc, expr)
      }

    loop(root, initial)
  }

  def flattenApp2[A](
      root: Expr[A]
  ): Option[(NonEmptyList[(Expr[A], Expr[A])], Expr[A])] = {
    val (stepsRev, last) =
      foldApp2(root, List.empty[(Expr[A], Expr[A])]) { (acc, fn, arg) =>
        (fn, arg) :: acc
      }
    NonEmptyList.fromList(stepsRev.reverse).map((_, last))
  }

  private def existsApp2[A](root: Expr[A])(p: Expr[A] => Boolean): Boolean = {
    @annotation.tailrec
    def loop(expr: Expr[A]): Boolean =
      expr match {
        case App(fn, NonEmptyList(arg, tail :: Nil)) =>
          if (p(fn) || p(arg)) true else loop(tail)
        case _ =>
          p(expr)
      }

    loop(root)
  }

  def hasSideEffect[A](expr: ExprOrBool[A]): Boolean =
    expr match {
      case SetMut(_, _) | WhileExpr(_, _, _) => true
      case _: CheapExpr[A] | _: Lambda[A] | _: ConsExpr | _: TrueConst.type |
          CheckVariantSet(_, _, _, _) | Compare(_, _, _, _) | EqualsNat(_, _) =>
        false
      case _ =>
        ExprTraversal.existsValue(expr, enterBodies = false) {
          case SetMut(_, _) | WhileExpr(_, _, _) => true
          case s: StringTest[A] => s.outputs.nonEmpty
          case _                                  => false
        }
    }

  def always[A](cond: BoolExpr[A], thenExpr: Expr[A]): Expr[A] =
    if (hasSideEffect(cond)) Always(cond, thenExpr)
    else thenExpr

  private[matchless] val boolFamArities = 0 :: 0 :: Nil

  val FalseExpr: Expr[Nothing] = MakeEnum(0, boolFamArities)
  val TrueExpr: Expr[Nothing] = MakeEnum(1, boolFamArities)
  val UnitExpr: Expr[Nothing] = MakeStruct(0)

  def isTrueExpr[A](e: CheapExpr[A]): BoolExpr[A] =
    CheckVariantSet.one(e, 1, boolFamArities)
}

/** A side-effect-free Matchless operand. Start with a reference or literal
  * and optionally follow a chain of field reads. Predicates and projections
  * can use it directly because it contains no calls, bindings, control flow
  * or writes.
  *
  * Within the same scope and state, a valid read can be dropped or repeated.
  * A LocalAnonMut or a projection of it can change across a write. Check
  * Expr.isStable before moving a read across writes, or snapshot the value
  * with Let or LetBool. Keep field reads under the guards that justify them.
  *
  * Aim for loads or immediates with no fresh allocation per use. The type
  * makes no allocation guarantee. For example, C can initialize a global
  * or allocate a cached large Int literal on its first read.
  */
sealed trait CheapExpr[+A] extends Expr[A]

/** An immutable reference or literal. The sealed hierarchy groups the cases
  * by what a closure needs to store.
  *
  * {{{
  * Atom[A]       = Capture | StaticAtom[A]
  * Capture       = Local | LocalAnon | ClosureSlot
  * StaticAtom[A] = Global[A] | Literal | CursorZero
  * }}}
  *
  * A projection may depend on a guard and a mutable read may change, so
  * neither is an atom. Lambda.withCaptures binds each to a fresh local.
  */
sealed trait Atom[+A] extends CheapExpr[A] with SlotValue[A]

/** What the scope that creates a closure can supply for one of its slots.
  *
  * {{{
  * SlotValue[A] = Atom[A] | ClosedValue[A] | CalledLambda[A]
  * }}}
  *
  * Only a Capture has to be stored in the closure. ClosureSlots.fromSlotValues
  * moves the other kinds into the body. A CalledLambda brings its own
  * captures with it, and the closure stores those in its place.
  */
sealed trait SlotValue[+A]

/** A value that means the same in every scope and that no backend allocates:
  * a lambda with no captures and no recursive name, or a constructor that is
  * not applied. A constructor with no fields is a constant, and one with
  * fields is the function that builds a value. Building any of these again
  * inside a closure costs nothing, so the closure never has to store it.
  *
  * It is not a CheapExpr, so unlike a StaticAtom it cannot stand where a
  * predicate or projection reads the slot. ClosureSlots binds it to a local
  * at the top of the closure body instead.
  *
  * A recursive lambda with no captures is just as closed, but the known
  * values of SimplifyKnownConditions never include one, so nothing could
  * resolve a capture to it.
  */
final case class ClosedValue[+A] private (expr: Expr[A]) extends SlotValue[A] {

  /** Whether a closure may take this value out of a capture. A constructor
    * is no code, so it always may. A lambda is code: it goes to each place
    * where the closure body reads the slot, and the original stays behind
    * if anything else refers to it. So the move is free when the capture is
    * the only reference and the body reads the slot once. Otherwise it
    * makes copies, and ClosedValue.mayCopy has to allow them.
    *
    * @param slotReads
    *   how many times the closure body reads the slot, counting a capture
    *   by a nested closure as one read. The count may stop above one.
    * @param shared
    *   the scope that creates the closure refers to the lambda in some
    *   other place too
    */
  def movesCheaply(slotReads: Int, shared: Boolean): Boolean =
    expr match {
      case lam: Lambda[A] =>
        (!shared && (slotReads <= 1)) || ClosedValue.mayCopy(lam)
      case _ => true
    }
}

object ClosedValue {
  def fromExpr[A](expr: Expr[A]): Option[ClosedValue[A]] =
    expr match {
      case Lambda(Nil, None, _, _) | (_: ConsExpr) => Some(ClosedValue(expr))
      case _                                       => None
    }

  /** Whether the code of a closed lambda may go to more than one place:
    * every direct call of a local that holds it, and every closure that
    * captures that local. The limit is the largest callee GlobalInlining
    * copies into a caller.
    *
    * A larger lambda only ever moves, to the one place that refers to it.
    * Without this limit the size of a definition could double at each of a
    * sequence of local functions that use the one before twice: once a
    * local function can take the one before it out of its captures it is
    * closed as well, and the next one can take it in turn.
    */
  def mayCopy[A](lam: Lambda[A]): Boolean =
    ExprAnalysis.exprWeight(lam) <= InlineBenefitModel.MaxCallWeightBudget
}

/** A lambda with captures that a closure holds in a slot only to call it.
  * The closure can hold what the lambda captures instead, and run the code
  * of the lambda where it called the slot. Then there is one closure where
  * there were two, and one indirect call where there were two.
  *
  * `my_foldl(ary, init, fn)` is `foldl_idx(ary, init, (acc, x, _) -> fn(acc, x))`.
  * Once a call of it with `(acc, x) -> add(acc, add(x, k))` is inlined, the
  * scope has
  *
  * {{{
  * (let [%0 (fn [acc x] {:captures [k]} (add acc (add x slot-0)))]
  *   (fn [a b c] {:captures [%0]} (slot-0 a b)))
  * }}}
  *
  * and with `%0` as a CalledLambda the closure becomes
  * `(fn [a b c] {:captures [k]} (add a (add b slot-0)))`.
  *
  * Why this is the same program:
  *
  *   - The captures of a lambda are references, and creating the lambda
  *     only stores what they denote. The closure is created in a scope
  *     where each of them still denotes what it did when the lambda was
  *     created (the caller of `from` has to know that), so the closure
  *     stores the same values.
  *   - Creating a lambda runs none of its code and has no effect, so it
  *     does not matter that the lambda is no longer created where it was.
  *   - The body of the closure used the slot only as the function of a
  *     call with as many arguments as the lambda has parameters. Each such
  *     call ran the body of the lambda with the stored captures, and after
  *     the move it is that body, reading the same values from the slots of
  *     the closure.
  *
  * What it costs:
  *
  *   - No work is added. The body of the lambda runs when the closure
  *     reaches the place of a call, as before. The lambda is never created
  *     inside the closure, because no read of the slot is left that needs
  *     the function as a value: a slot that is passed on, returned, stored
  *     or captured again is refused here.
  *   - No closure is created that was not created before, and the lambda
  *     is not created at all once nothing else refers to it. The closure
  *     has a slot for each capture of the lambda where it had one slot for
  *     the lambda, so creating it stores that many values in place of one.
  *     A closure created in a loop pays that on each iteration, where the
  *     lambda stored them once outside the loop. In return each call of
  *     the closure makes one indirect call fewer.
  *   - The code of the lambda goes to each call in the closure body, and
  *     the original stays if the scope refers to it in another place. So,
  *     as for a ClosedValue, more than one copy needs ClosedValue.mayCopy.
  *     A larger lambda only moves: it is the function of one call in one
  *     closure and nothing else, before and after.
  *
  * A recursive lambda is refused: inlining a call of one binds the lambda
  * again at the call, which would create it on every call of the closure.
  * A lambda with no captures is a ClosedValue, which needs none of this.
  */
final case class CalledLambda[+A] private (lambda: Lambda[A]) extends SlotValue[A]

object CalledLambda {

  /** The lambda as something a closure can take out of a slot, if it may.
    *
    * @param lam
    *   the lambda that the slot holds. The caller knows that each capture
    *   of it means, where the closure is created, what it meant where the
    *   lambda was created.
    * @param calls
    *   ExprTraversal.directCalls of the slot in the body of the closure:
    *   None if the body does anything with the slot but call it, and
    *   otherwise the number of arguments of each call
    * @param shared
    *   the scope that creates the closure refers to the lambda in some
    *   other place too
    */
  def from[A](
      lam: Lambda[A],
      calls: Option[List[Int]],
      shared: Boolean
  ): Option[CalledLambda[A]] =
    calls.flatMap { arities =>
      val moves =
        lam.recursiveName.isEmpty &&
          lam.captures.nonEmpty &&
          arities.forall(_ == lam.arity) &&
          // One call and no other reference: the code moves. Anything
          // more is a copy of it.
          ((!shared && arities.lengthCompare(1) <= 0) || ClosedValue.mayCopy(lam))
      Option.when(moves)(CalledLambda(lam))
    }
}

/** A reference in the enclosing scope. The closure stores the value it
  * denotes at creation, even if a lambda parameter shadows its name.
  */
sealed trait Capture extends Atom[Nothing]

/** A literal or scoped global has the same meaning inside the lambda.
  * It can replace a slot directly in the body.
  */
sealed trait StaticAtom[+A] extends Atom[A]

// name is set for recursive (but not tail recursive) methods
case class Lambda[+A](
    captures: List[Capture],
    recursiveName: Option[Bindable],
    args: NonEmptyList[Bindable],
    body: Expr[A]
) extends Expr[A] {
  def recursionKind: RecursionKind =
    RecursionKind.recursive(recursiveName.isDefined)

  def arity: Int = args.length
}

object Lambda {
  /** The input captures correspond to the original slots in the body.
    * Evaluate each non-atom once, in capture order, in the enclosing scope.
    * ClosureSlots.fromSlotValues then substitutes static atoms and leaves
    * only dynamic references in Lambda.captures.
    */
  def withCaptures[A](
      captures: List[Expr[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A]
  ): Expr[A] = {
    // In an interpolated or decoded expression a later operand can already
    // read an anonymous local. Never shadow it with an earlier snapshot.
    lazy val used = captures.foldLeft(ExprTraversal.allLocalAnonIds(body)) {
      (ids, value) => ids ++ ExprTraversal.allLocalAnonIds(value)
    }
    var next = 0L
    def snapshot(): LocalAnon = {
      while (used(next)) next += 1
      val local = LocalAnon(next)
      next += 1
      local
    }
    withCaptures(captures, recursiveName, args, body, snapshot)
  }

  private[matchless] def withCaptures[A](
      captures: List[Expr[A]],
      recursiveName: Option[Bindable],
      args: NonEmptyList[Bindable],
      body: Expr[A],
      snapshot: () => LocalAnon
  ): Expr[A] = {
    val bindings = List.newBuilder[(LocalAnon, Expr[A])]
    val atoms = captures.map {
      case value: Atom[A] => value
      case value =>
        val local = snapshot()
        bindings += ((local, value))
        local
    }
    val fn = ClosureSlots.fromSlotValues(atoms, recursiveName, args, body)
    Let.bindAnons(bindings.result(), fn)
  }
}

// This is a while loop, the result of which is result and the body is evaluated
// while cond is true
case class WhileExpr[+A](
    cond: BoolExpr[A],
    effectExpr: Expr[A],
    result: LocalAnonMut
) extends Expr[A]

private[matchless] object PredefGlobal {
  def unapply[A](expr: Expr[A]): Option[Bindable] =
    expr match {
      case Global(_, PackageName.PredefName, name) => Some(name)
      case _                                      => None
    }
}

case class Global[+A](from: A, pack: PackageName, name: Bindable)
    extends StaticAtom[A]

// these are immutable (but can be shadowed)
case class Local(arg: Bindable) extends Capture
case class ClosureSlot(idx: Int) extends Capture
// Anonymous locals have a separate namespace from named locals.
case class LocalAnon(ident: Long) extends Capture
// As an operand this reads the current value of a cell. SetMut writes it.
case class LocalAnonMut(ident: Long) extends CheapExpr[Nothing]

// we aggregate all the applications to potentially make dispatch more efficient
// note fn is never an App
case class App[+A](fn: Expr[A], arg: NonEmptyList[Expr[A]]) extends Expr[A]

case class Let[+A](
    arg: Either[LocalAnon, Bindable],
    expr: Expr[A],
    in: Expr[A]
) extends Expr[A]

object Let {
  def apply[A](arg: Bindable, expr: Expr[A], in: Expr[A]): Expr[A] =
    // don't create let x = y in x, just return y
    in match {
      case Local(a) if a == arg => expr
      case _                    => Let(Right(arg), expr, in)
    }

  def apply[A](arg: LocalAnon, expr: Expr[A], in: Expr[A]): Expr[A] =
    // don't create let x = y in x, just return y
    in match {
      case LocalAnon(id) if id == arg.ident => expr
      case _                                => Let(Left(arg), expr, in)
    }

  def bindAll[A](
      binds: List[(Either[LocalAnon, Bindable], Expr[A])],
      in: Expr[A]
  ): Expr[A] =
    binds.foldRight(in) { case ((arg, value), acc) =>
      Let(arg, value, acc)
    }

  def bindNamed[A](binds: List[(Bindable, Expr[A])], in: Expr[A]): Expr[A] =
    binds.foldRight(in) { case ((arg, value), acc) =>
      Let(arg, value, acc)
    }

  def bindAnons[A](binds: List[(LocalAnon, Expr[A])], in: Expr[A]): Expr[A] =
    binds.foldRight(in) { case ((arg, value), acc) =>
      Let(arg, value, acc)
    }
}

case class LetMut[+A](name: LocalAnonMut, span: Expr[A]) extends Expr[A] {
  // often we have several LetMut at once, return all them
  def flatten: (NonEmptyList[LocalAnonMut], Expr[A]) = {
    var reverseNames: List[LocalAnonMut] = name :: Nil
    var tailExpr: Expr[A] = span
    var done = false

    while (!done) {
      tailExpr match {
        case LetMut(nextName, nextTail) =>
          reverseNames = nextName :: reverseNames
          tailExpr = nextTail
        case _ =>
          done = true
      }
    }

    (
      NonEmptyList.fromListUnsafe(reverseNames.reverse),
      tailExpr
    )
  }
}
object LetMut {
  private[matchless] def bindAll[A](
      binds: List[LocalAnonMut],
      in: Expr[A]
  ): Expr[A] =
    binds.foldRight(in) { case (anon, rest) =>
      // TODO: sometimes we generate code like
      // LetMut(x, Always(SetMut(x, y), f))
      // with no side effects in y or f
      // this would be better written as
      // Let(x, y, f)
      LetMut(anon, rest)
    }
}

case class Literal(lit: Lit) extends StaticAtom[Nothing]

// these result in Int values which are also used as booleans
// evaluating these CAN have side effects of mutating LocalAnon
// variables.
sealed abstract class BoolExpr[+A] derives CanEqual {
  final def &&[A1 >: A](that: BoolExpr[A1]): BoolExpr[A1] =
    (this, that) match {
      case (TrueConst, r) => r
      case (l, TrueConst) => l
      case _              => And(this, that)
    }
}

object BoolExpr {
  private def boolTag[A](boolExpr: BoolExpr[A]): Int =
    boolExpr match {
      case Compare(_, _, _, _)         => 0
      case EqualsNat(_, _)             => 1
      case And(_, _)                   => 2
      case CheckVariantSet(_, _, _, _) => 3
      case SetMut(_, _)                => 4
      case TrueConst                   => 5
      case LetBool(_, _, _)            => 6
      case LetMutBool(_, _)            => 7
      case _: StringFind[A]             => 8
      case _: StringNext[A]             => 9
    }

  private given Order[LocalAnon] = Order.by(_.ident)
  private given Order[LocalAnonMut] = Order.by(_.ident)
  private given Order[Bindable] = Identifier.Bindable.bindableOrder
  private given Order[Either[LocalAnon, Bindable]] =
    Order[Either[LocalAnon, Bindable]]
  private given Order[CompareRel] = Order.by {
    case CompareRel.Eq  => 0
    case CompareRel.Ne  => 1
    case CompareRel.Lt  => 2
    case CompareRel.Lte => 3
    case CompareRel.Gt  => 4
    case CompareRel.Gte => 5
  }
  private given Order[DataRepr.Nat] = Order.by {
    case DataRepr.ZeroNat => 0
    case DataRepr.SuccNat => 1
  }
  private def compareExprRelExpr[A: Order](
      leftL: Expr[A],
      relL: CompareRel,
      rightL: Expr[A],
      leftR: Expr[A],
      relR: CompareRel,
      rightR: Expr[A]
  ): Int = {
    val c1 = Order[Expr[A]].compare(leftL, leftR)
    if (c1 != 0) c1
    else {
      val c2 = Order[CompareRel].compare(relL, relR)
      if (c2 != 0) c2
      else Order[Expr[A]].compare(rightL, rightR)
    }
  }

  given [A: Order]: Order[BoolExpr[A]] with {
    def compare(left: BoolExpr[A], right: BoolExpr[A]): Int =
      (left, right) match {
        case (Compare(dl, l1, r1, x1), Compare(dr, l2, r2, x2)) =>
          val domain = Order[BuiltinCompareDomain].compare(dl, dr)
          if (domain != 0) domain
          else compareExprRelExpr(l1, r1, x1, l2, r2, x2)

        case (EqualsNat(exprL, natL), EqualsNat(exprR, natR)) =>
          val c1 = Order[Expr[A]].compare(exprL, exprR)
          if (c1 != 0) c1
          else Order[DataRepr.Nat].compare(natL, natR)

        case (And(leftL, rightL), And(leftR, rightR)) =>
          val c1 = compare(leftL, leftR)
          if (c1 != 0) c1
          else compare(rightL, rightR)

        case (
              CheckVariantSet(exprL, expectL, sizeL, famAritiesL),
              CheckVariantSet(exprR, expectR, sizeR, famAritiesR)
            ) =>
          val c1 = Order[Expr[A]].compare(exprL, exprR)
          if (c1 != 0) c1
          else {
            val c2 = Order[NonEmptyList[Int]].compare(expectL, expectR)
            if (c2 != 0) c2
            else {
              val c3 = Order[Option[Int]].compare(sizeL, sizeR)
              if (c3 != 0) c3
              else Order[List[Int]].compare(famAritiesL, famAritiesR)
            }
          }

        case (l: StringTest[A], r: StringTest[A]) =>
          type Key = (Int, Int, List[Expr[A]], String, Option[LocalAnonMut], Option[LocalAnonMut])
          def key(t: StringTest[A]): Key =
            t match {
              case StringFind(mode, _, _, _, lit, at, end) =>
                (boolTag(t), mode.ordinal, t.inputs, lit, at, end)
              case StringNext(mode, _, _, ch, end) =>
                (boolTag(t), mode.ordinal, t.inputs, "", ch, end)
            }
          Order[Key].compare(key(l), key(r))

        case (SetMut(targetL, exprL), SetMut(targetR, exprR)) =>
          val c1 = Order[LocalAnonMut].compare(targetL, targetR)
          if (c1 != 0) c1
          else Order[Expr[A]].compare(exprL, exprR)

        case (TrueConst, TrueConst) =>
          0

        case (LetBool(argL, exprL, inL), LetBool(argR, exprR, inR)) =>
          val c1 = Order[Either[LocalAnon, Bindable]].compare(argL, argR)
          if (c1 != 0) c1
          else {
            val c2 = Order[Expr[A]].compare(exprL, exprR)
            if (c2 != 0) c2
            else compare(inL, inR)
          }

        case (LetMutBool(nameL, spanL), LetMutBool(nameR, spanR)) =>
          val c1 = Order[LocalAnonMut].compare(nameL, nameR)
          if (c1 != 0) c1
          else compare(spanL, spanR)

        case _ =>
          java.lang.Integer.compare(boolTag(left), boolTag(right))
      }
  }

  def referencesBindable[A](boolExpr: BoolExpr[A], target: Bindable): Boolean = {
    def checkBool(boolExpr: BoolExpr[A]): Boolean =
      loopBool(boolExpr)

    @annotation.tailrec
    def loopBool(boolExpr: BoolExpr[A]): Boolean =
      boolExpr match {
        case Compare(_, left, _, right) =>
          Expr.referencesBindable(left, target) ||
            Expr.referencesBindable(right, target)
        case EqualsNat(expr, _) =>
          Expr.referencesBindable(expr, target)
        case And(left, right) =>
          if (checkBool(left)) true
          else loopBool(right)
        case CheckVariantSet(expr, _, _, _) =>
          Expr.referencesBindable(expr, target)
        case s: StringTest[A] => s.inputs.exists(Expr.referencesBindable(_, target))
        case SetMut(_, value) =>
          Expr.referencesBindable(value, target)
        case LetBool(arg, value, in) =>
          if (Expr.referencesBindable(value, target)) true
          else
            arg match {
              case Right(name) if name == target => false
              case _                             => loopBool(in)
            }
        case LetMutBool(_, in) =>
          loopBool(in)
        case TrueConst =>
          false
      }

    loopBool(boolExpr)
  }

  def referencesLocalAnon[A](boolExpr: BoolExpr[A], target: Long): Boolean = {
    def checkBool(boolExpr: BoolExpr[A]): Boolean =
      loopBool(boolExpr)

    @annotation.tailrec
    def loopBool(boolExpr: BoolExpr[A]): Boolean =
      boolExpr match {
        case Compare(_, left, _, right) =>
          Expr.referencesLocalAnon(left, target) ||
            Expr.referencesLocalAnon(right, target)
        case EqualsNat(expr, _) =>
          Expr.referencesLocalAnon(expr, target)
        case And(left, right) =>
          if (checkBool(left)) true
          else loopBool(right)
        case CheckVariantSet(expr, _, _, _) =>
          Expr.referencesLocalAnon(expr, target)
        case s: StringTest[A] => s.inputs.exists(Expr.referencesLocalAnon(_, target))
        case SetMut(_, value) =>
          Expr.referencesLocalAnon(value, target)
        case LetBool(arg, value, in) =>
          if (Expr.referencesLocalAnon(value, target)) true
          else
            arg match {
              case Left(LocalAnon(id)) if id == target => false
              case _                                   => loopBool(in)
            }
        case LetMutBool(_, in) =>
          loopBool(in)
        case TrueConst =>
          false
      }

    loopBool(boolExpr)
  }

  def usesBinding[A](
      boolExpr: BoolExpr[A],
      arg: Either[LocalAnon, Bindable]
  ): Boolean =
    arg match {
      case Right(name) =>
        referencesBindable(boolExpr, name)
      case Left(LocalAnon(id)) =>
        referencesLocalAnon(boolExpr, id)
    }
}
// returns 1 if it does, else 0
case class Compare[+A](
    domain: BuiltinCompareDomain,
    left: CheapExpr[A],
    rel: CompareRel,
    right: CheapExpr[A]
) extends BoolExpr[A]

object Compare {
  def literal[A](left: CheapExpr[A], rel: CompareRel, lit: Lit): Compare[A] =
    Compare(BuiltinCompareDomain.ofLiteral(lit), left, rel, Literal(lit))

  val intZero: Literal = Literal(Lit(0))
}

object EqualsLit {
  def apply[A](expr: CheapExpr[A], lit: Lit): BoolExpr[A] =
    Compare.literal(expr, CompareRel.Eq, lit)
}

object LtEqLit {
  def apply[A](expr: CheapExpr[A], lit: Lit): BoolExpr[A] =
    Compare.literal(expr, CompareRel.Lte, lit)
}
case class EqualsNat[+A](expr: CheapExpr[A], nat: DataRepr.Nat)
    extends BoolExpr[A]
// 1 if both are > 0
case class And[+A](e1: BoolExpr[A], e2: BoolExpr[A]) extends BoolExpr[A]
// Membership only depends on the tags and family. A raw EDN tree can also
// carry a size that cannot be inferred, including on a mixed-arity set.
case class CheckVariantSet[+A] private (
    expr: CheapExpr[A],
    expect: NonEmptyList[Int],
    sizeOverride: Option[Int],
    famArities: List[Int]
) extends BoolExpr[A]

object CheckVariantSet {
  def apply[A](
      expr: CheapExpr[A],
      expect: NonEmptyList[Int],
      sizeOverride: Option[Int],
      famArities: List[Int]
  ): CheckVariantSet[A] =
    sizeOverride match {
      case None    => new CheckVariantSet(expr, expect, None, famArities)
      case Some(n) => withSize(expr, expect, n, famArities)
    }

  def one[A](expr: CheapExpr[A], tag: Int, family: List[Int]): CheckVariantSet[A] =
    CheckVariantSet(expr, NonEmptyList.one(tag), None, family)

  def withSize[A](
      expr: CheapExpr[A],
      tags: NonEmptyList[Int],
      size: Int,
      family: List[Int]
  ): CheckVariantSet[A] = {
    // Only raw input can override an arity. Index a large family just once.
    val same = tags.tail match {
      case Nil => family.lift(tags.head).contains(size)
      case _ =>
        val arities = family.toVector
        tags.forall(tag => arities.lift(tag).contains(size))
    }
    new CheckVariantSet(expr, tags, Option.unless(same)(size), family)
  }
}
// set the mutable variable to the given expr and return true
case class SetMut[+A](target: LocalAnonMut, expr: Expr[A]) extends BoolExpr[A]
case object TrueConst extends BoolExpr[Nothing]
case class LetBool[+A](
    arg: Either[LocalAnon, Bindable],
    expr: Expr[A],
    in: BoolExpr[A]
) extends BoolExpr[A]

case class LetMutBool[+A](name: LocalAnonMut, span: BoolExpr[A])
    extends BoolExpr[A] {
  // often we have several LetMutBool at once, return all them
  def flatten: (NonEmptyList[LocalAnonMut], BoolExpr[A]) = {
    var reverseNames: List[LocalAnonMut] = name :: Nil
    var tailBool: BoolExpr[A] = span
    var done = false

    while (!done) {
      tailBool match {
        case LetMutBool(nextName, nextTail) =>
          reverseNames = nextName :: reverseNames
          tailBool = nextTail
        case _ =>
          done = true
      }
    }

    (
      NonEmptyList.fromListUnsafe(reverseNames.reverse),
      tailBool
    )
  }
}
object LetMutBool {
  def apply[A](lst: List[LocalAnonMut], span: BoolExpr[A]): BoolExpr[A] =
    lst.foldRight(span)(LetMutBool(_, _))
}

case class If[+A](cond: BoolExpr[A], thenExpr: Expr[A], elseExpr: Expr[A])
    extends Expr[A] {
  def flatten: (NonEmptyList[(BoolExpr[A], Expr[A])], Expr[A]) = {
    @annotation.tailrec
    def combine(
        expr: Expr[A],
        rev: NonEmptyList[(BoolExpr[A], Expr[A])]
    ): (NonEmptyList[(BoolExpr[A], Expr[A])], Expr[A]) =
      expr match {
        case If(c, t, e) => combine(e, (c, t) :: rev)
        case last        => (rev.reverse, last)
      }

    combine(elseExpr, NonEmptyList.one((cond, thenExpr)))
  }
}
case class SwitchVariant[+A](
    on: CheapExpr[A],
    famArities: List[Int],
    cases: NonEmptyList[(Int, Expr[A])],
    // Variants not listed in `cases` (for example via wildcard/default rows)
    // evaluate this branch.
    default: Option[Expr[A]]
) extends Expr[A] {
  private val caseVariants = cases.toList.map(_._1)
  private val familySize = famArities.length

  Require(cases.length >= 2, "SwitchVariant requires at least two cases")
  Require(
    caseVariants.distinct.length == caseVariants.length,
    s"SwitchVariant variants must be distinct, found: $caseVariants"
  )
  Require(
    caseVariants.forall(v => (0 <= v) && (v < familySize)),
    s"SwitchVariant variants must be in [0, $familySize), found: $caseVariants"
  )

  // Only lowering needs equality. Widen the input to Eq so the switch
  // remains covariant and the result keeps its original scope type.
  def toIfElse[B >: A: Eq]: Expr[A] = {
    val caseMap = cases.toList.toMap
    // A missing case without default is unreachable in well-typed lowered matches.
    // Keep this total by reusing one branch if such a gap remains.
    val fallbackExpr = default.getOrElse(cases.head._2)
    val variantBranches = Vector.tabulate(familySize) { variant =>
      caseMap.getOrElse(variant, fallbackExpr)
    }

    def sameExpr(from: Int, until: Int): Option[Expr[A]] = {
      val first = variantBranches(from)
      var idx = from + 1
      var isSame = true
      while (isSame && (idx < until)) {
        isSame = MatchlessTreeDiff.eqv[B](first, variantBranches(idx))
        idx = idx + 1
      }
      if (isSame) Some(first) else None
    }

    def build(from: Int, until: Int): Expr[A] =
      sameExpr(from, until) match {
        case Some(single) =>
          single
        case None         =>
          val split = from + ((until - from) / 2)
          val left = build(from, split)
          val right = build(split, until)
          if (MatchlessTreeDiff.eqv[B](left, right)) left
          else {
            val leftVariants =
              NonEmptyList.fromListUnsafe((from until split).toList)
            If(
              CheckVariantSet(on, leftVariants, None, famArities),
              left,
              right
            )
          }
      }

    build(0, familySize)
  }
}
case class Always[+A](cond: BoolExpr[A], thenExpr: Expr[A]) extends Expr[A]
object Always {
  object SetChain {
    // a common pattern is Always(SetMut(m, e), r)
    def unapply[A](
        expr: Expr[A]
    ): Option[(NonEmptyList[(LocalAnonMut, Expr[A])], Expr[A])] =
      expr match {
        case Always(SetMut(mut, v), res) =>
          val pair = (mut, v)
          unapply(res) match {
            case None              => Some((NonEmptyList.one(pair), res))
            case Some((muts, res)) => Some((pair :: muts, res))
          }
        case _ => None
      }
  }

  private[matchless] def setAll[A](
      ls: List[(LocalAnonMut, Expr[A])],
      ret: Expr[A]
  ): Expr[A] =
    ls.foldRight(ret) { case ((l, e), r) =>
      Always(SetMut(l, e), r)
    }
}

// The caller must know that arg has this variant before reading its fields.
case class GetEnumElement[+A](
    arg: CheapExpr[A],
    variant: Int,
    index: Int,
    size: Int,
    // the arity of every variant of the enum, as on CheckVariantSet: a
    // backend picks the layout of a variant by its whole family, and has
    // to read a field out of the layout it built
    famArities: List[Int]
) extends CheapExpr[A]

object GetEnumElement {
  def apply[A](
      arg: CheapExpr[A],
      variant: Int,
      index: Int,
      family: List[Int]
  ): GetEnumElement[A] =
    GetEnumElement(arg, variant, index, family(variant), family)
}

case class GetStructElement[+A](arg: CheapExpr[A], index: Int, size: Int)
    extends CheapExpr[A] {
  Require(size != 1)
}

sealed abstract class ConsExpr extends Expr[Nothing] {
  def arity: Int
}
// we need to compile calls to constructors into these
case class MakeEnum(variant: Int, arity: Int, famArities: List[Int])
    extends ConsExpr

object MakeEnum {
  // Lowering from DataRepr already has the arity. Keep it cached on the
  // node to avoid walking a List for every arity query and to round-trip
  // explicit raw layouts. Derive it when constructing from a family alone.
  def apply(variant: Int, family: List[Int]): MakeEnum =
    MakeEnum(variant, family(variant), family)
}

case class MakeStruct(arity: Int) extends ConsExpr {
  Require(arity != 1)
}
case object ZeroNat extends ConsExpr {
  def arity = 0
}
// this is the function Nat -> Nat
case object SuccNat extends ConsExpr {
  def arity = 1
}

// The predecessor of a known successor. BSTS_NAT_PREV subtracts 2 from
// the tagged word in C. The operand can be an arbitrary computation, so
// bind the result once when a CheapExpr is required.
case class PrevNat[+A](of: Expr[A]) extends Expr[A]

/** The initial cursor of any string. Cursors are opaque. The only ways
  * to obtain a cursor are CursorZero and the position outputs of a
  * successful StringFind or StringNext. An output is a code point boundary
  * in that same subject. It can be copied and passed to string operations,
  * but it cannot be inspected, compared or used in arithmetic.
  *
  * Each backend chooses its own representation. Neither an integer zero
  * nor any other numeric literal is a cursor.
  */
case object CursorZero extends StaticAtom[Nothing]

private[matchless] object StringCursor {
  // A reference or projection may carry a cursor. As with other Matchless
  // operands, lowering must ensure it actually has the required type.
  def isOperand[A](value: CheapExpr[A]): Boolean = value match {
    case Literal(_) => false
    case CursorZero | _: Capture | LocalAnonMut(_) | Global(_, _, _) |
        GetStructElement(_, _, _) | GetEnumElement(_, _, _, _, _) => true
  }
}

/** Slice between two ordered cursors of str. A missing upper boundary
  * denotes the subject's end. See [[CursorZero]] for the cursor invariant.
  */
final case class StringSlice[+A](
    str: CheapExpr[A],
    start: CheapExpr[A],
    end: Option[CheapExpr[A]]
) extends Expr[A] {
  Require(StringCursor.isOperand(start) && end.forall(StringCursor.isOperand))

  def inputs: List[CheapExpr[A]] = str :: positions

  /** Cursor inputs in evaluation order, excluding the subject. */
  def positions: List[CheapExpr[A]] = start :: end.toList

  def traverseInputs[F[_]: Applicative, B](
      f: CheapExpr[A] => F[CheapExpr[B]]
  ): F[StringSlice[B]] =
    (f(str), f(start), end.traverse(f)).mapN(StringSlice(_, _, _))

  def mapInputs[B](f: CheapExpr[A] => CheapExpr[B]): StringSlice[B] =
    traverseInputs[Id, B](f)
}

/** Read all operands before writing any destination. Only write on success.
  * Two requested results must use distinct cells. None skips the write.
  * All cursor operands and results obey the [[CursorZero]] invariant.
  */
sealed abstract class StringTest[+A] extends BoolExpr[A] {
  def str: CheapExpr[A]
  def start: CheapExpr[A]
  def end: Option[LocalAnonMut]

  final def inputs: List[CheapExpr[A]] = str :: positions

  /** Cursor inputs in evaluation order, excluding the subject. */
  final def positions: List[CheapExpr[A]] = this match {
    case find: StringFind[A] => start :: find.limit.toList
    case _: StringNext[A]    => start :: Nil
  }

  final def outputs: List[LocalAnonMut] = this match {
    case find: StringFind[A] => find.at.toList ::: end.toList
    case next: StringNext[A] => next.char.toList ::: end.toList
  }

  final def traverseInputs[F[_]: Applicative, B](
      f: CheapExpr[A] => F[CheapExpr[B]]
  ): F[StringTest[B]] = traverseInputs(f, identity)

  final def traverseInputs[F[_]: Applicative, B](
      f: CheapExpr[A] => F[CheapExpr[B]],
      rename: LocalAnonMut => LocalAnonMut
  ): F[StringTest[B]] = this match {
    case StringFind(mode, s, i, limit, lit, at, end) =>
      (f(s), f(i), limit.traverse(f)).mapN(
        StringFind(mode, _, _, _, lit, at.map(rename), end.map(rename))
      )
    case StringNext(mode, s, i, ch, end) =>
      (f(s), f(i)).mapN(StringNext(mode, _, _, ch.map(rename), end.map(rename)))
  }

  final def mapInputs[B](f: CheapExpr[A] => CheapExpr[B]): StringTest[B] =
    mapInputs(f, identity)

  final def mapInputs[B](
      f: CheapExpr[A] => CheapExpr[B],
      rename: LocalAnonMut => LocalAnonMut
  ): StringTest[B] = traverseInputs[Id, B](f, rename)
}

enum StringFindMode derives CanEqual {
  case Prefix, Suffix, Anywhere
}

/** Match a literal within [start, limit), optionally saving both boundaries.
  * Prefix anchors at start, Suffix at limit, Anywhere takes the first match.
  */
final case class StringFind[+A](
    mode: StringFindMode,
    str: CheapExpr[A],
    start: CheapExpr[A],
    limit: Option[CheapExpr[A]],
    literal: String,
    at: Option[LocalAnonMut],
    end: Option[LocalAnonMut]
) extends StringTest[A] {
  Require(StringCursor.isOperand(start) && limit.forall(StringCursor.isOperand))
  Require(at.isEmpty || at != end)
}

enum StringNextMode derives CanEqual {
  case Advance, RequireEnd
}

/** Read one code point. RequireEnd also checks that it is the final one. */
final case class StringNext[+A](
    mode: StringNextMode,
    str: CheapExpr[A],
    start: CheapExpr[A],
    char: Option[LocalAnonMut],
    end: Option[LocalAnonMut]
) extends StringTest[A] {
  Require(StringCursor.isOperand(start))
  Require(char.isEmpty || char != end)
}

type ExprOrBool[A] = Expr[A] | BoolExpr[A]
