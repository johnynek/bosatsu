package dev.bosatsu.matchless

import ParamDemand.{alwaysClears, runCell}
import RefreshAnonBinders.{freshIds, maxLocalAnonId, maxLocalAnonMutId}
import cats.Eval
import cats.syntax.all.*
import dev.bosatsu.Identifier.Bindable

/** Create a closure once in front of a loop, when each pass of the loop
  * would create the same closure.
  *
  * The rule. A lambda with captures allocates a closure each time it is
  * evaluated. If it is written in a loop and every capture is bound
  * outside that loop, each pass allocates an equal closure. Such a lambda
  * is bound to a fresh anonymous local in front of the loop, and the loop
  * reads the local:
  *
  * {{{
  *   (do (set! run true) (while run (... (fn [x] {:captures [y]} ...) ...)))
  *   =>
  *   (let [%n (fn [x] {:captures [y]} ...)]
  *     (do (set! run true) (while run (... %n ...))))
  * }}}
  *
  * A closure gets there in two ways. The source can say so: a lambda
  * written in the body of a `loop`, or in the function given to a fold
  * that global inlining turned into a loop. Or the typed inliner moved it:
  * TypedExprNormalization substitutes a lambda that is used once at its
  * use, also when the binding is in front of a loop and the use is inside.
  *
  * What is moved:
  *   - only a lambda with captures. One without is a static function. A
  *     capture is a local, an anonymous local or a slot of the enclosing
  *     closure, never a cell, so creating the closure reads no state that
  *     the loop writes and has no effect: it can be evaluated earlier.
  *   - only out of loops that do not bind one of its captures, and out of
  *     as many of those as possible: a closure in two nested loops that
  *     captures nothing from either is created in front of the outer one.
  *   - only from a place that the loop can evaluate more than once. The
  *     branch that ends the innermost loop around it
  *     (ParamDemand.alwaysClears) is evaluated at most once in a run of
  *     that loop, so a closure there is not moved out of that loop, and a
  *     run that does not reach the branch does not create it. A loop
  *     further out can still repeat the branch, and then the closure goes
  *     in front of that one.
  *   - never out of the body of another lambda. That body is another
  *     function, with its own slots and its own loops.
  *
  * What is not moved: a constructor applied to fields, and a call. A
  * constructor that no pass changes is almost always a constant built from
  * literals in one branch of several, and a function with ten of them
  * would allocate ten in front of the loop to use one. A call can cost
  * anything. HoistInvariantLoopLets moves the leading lets of a loop body,
  * which every pass evaluates.
  *
  * What is given up. The closure is created when the loop starts, also if
  * no pass reaches the place that reads it: at most one closure more for
  * each run of the loop, where the loop created one for each pass that
  * reached it.
  *
  * Where the binding goes. Lowering writes a loop as a run of cell binders
  * and writes that ends in the WhileExpr:
  *
  * {{{
  *   (let-mut [run result arg] (do (set! arg init) (set! run true) (while run ...) result))
  * }}}
  *
  * The binding goes in front of the cell binders and writes that lead to
  * the WhileExpr without anything else between them. They bind no name
  * that a capture can read, and IntLoop and StringLoop recognize a loop by
  * that unbroken run, so nothing is put inside it.
  *
  * A `let` between the writes is where the run starts over.
  * HoistInvariantLoopLets puts the lets that it moves there:
  *
  * {{{
  *   (do (set! arg init) (let [k (f y)] (do (set! run true) (while run ...))))
  * }}}
  *
  * A closure of the loop can capture `k`, so it is bound after `k`, in
  * front of `(set! run true)`, and not in front of `(set! arg init)`.
  *
  * When it runs. On the final form of a definition, after global inlining
  * has published the summary that callers inline. A lambda that is written
  * as the argument of a call is what lets the inliner reduce the calls
  * that the callee makes of it, and a local bound to the lambda does not
  * (GlobalInlining.isKnownDirectCalleeArgument). So the closures that
  * inlining can still remove have to stay where they are until it is done.
  */
object HoistLoopClosures {

  /** A loop of the function that is being rewritten. */
  private final class Loop[A](
      // The cell that keeps the loop running, when its condition is only a
      // test of it (ParamDemand.runCell).
      val run: Option[LocalAnonMut]
  ) {
    // The closures moved in front of this loop, the last one first.
    var moved: List[(LocalAnon, Expr[A])] = Nil
  }

  /** Where a node is in the function that is being rewritten.
    *
    * @param loops
    *   the loops around the node, innermost first, each with whether it
    *   can evaluate the node more than once in one run
    * @param depth
    *   the number of loops around the node: `loops.length`
    * @param named
    *   for each named local that is in scope at the node and bound inside
    *   a loop: the number of loops around its binder. A local bound
    *   outside every loop has no entry.
    * @param anons
    *   the same for anonymous locals
    */
  private final case class Position[A](
      loops: List[(Loop[A], Boolean)],
      depth: Int,
      named: Map[Bindable, Int],
      anons: Map[Long, Int]
  ) {
    def bind(arg: Either[LocalAnon, Bindable]): Position[A] =
      // Outside every loop there is nothing to record, and no entry to
      // shadow: the entries are made inside loops, and scope only grows on
      // the way down.
      if (depth == 0) this
      else
        arg match {
          case Right(name) => copy(named = named.updated(name, depth))
          case Left(anon)  => copy(anons = anons.updated(anon.ident, depth))
        }

    /** The number of loops around the binder of a capture. */
    def boundAt(capture: Capture): Int =
      capture match {
        case Local(name)    => named.getOrElse(name, 0)
        case LocalAnon(id)  => anons.getOrElse(id, 0)
        // A slot belongs to the closure whose body this function is.
        case ClosureSlot(_) => 0
      }

    /** For a branch at this node. A branch that always ends the innermost
      * loop is evaluated at most once in a run of it.
      */
    def branch(expr: Expr[A]): Position[A] =
      loops match {
        case (loop, true) :: rest if loop.run.exists(alwaysClears(expr, _)) =>
          copy(loops = (loop, false) :: rest)
        case _ => this
      }

    /** For the condition of `loop`, which is tested before each pass. */
    def inCondOf(loop: Loop[A]): Position[A] =
      copy(loops = (loop, true) :: loops, depth = depth + 1)

    /** For the body of `loop`. */
    def inBodyOf(loop: Loop[A], body: Expr[A]): Position[A] =
      inCondOf(loop).branch(body)

    /** The loop to move a closure with these captures in front of: the
      * outermost one that binds none of them and can evaluate this node
      * more than once.
      */
    def target(captures: List[Capture]): Option[Loop[A]] = {
      val bound = captures.foldLeft(0)((acc, c) => acc.max(boundAt(c)))
      // The loops are numbered from 1 at the outermost. A capture bound at
      // `bound` is bound inside the loops 1 to `bound`, so the candidates
      // are the `depth - bound` innermost ones.
      loops.take(depth - bound).findLast(_._2).map(_._1)
    }
  }

  private object Position {
    def top[A]: Position[A] = Position(Nil, 0, Map.empty, Map.empty)
  }

  // One step of the run that Lowering puts in front of a loop.
  private enum Step[A] {
    case Bind(cell: LocalAnonMut)
    case Write(cell: LocalAnonMut, value: Expr[A])
  }

  def hoistLoopClosures[A](root: Expr[A]): Expr[A] =
    // Most definitions have no loop, and then there is nothing to rebuild.
    if (!Expr.containsWhileExpr(root)) root
    else {
      // An id above every anonymous local and every cell of the
      // definition: the C backend gives both one namespace.
      lazy val fresh: () => Long =
        freshIds(root, maxLocalAnonId(root).max(maxLocalAnonMutId(root)) + 1L)
      var movedAny = false

      // The leading cell binders and writes of `expr`, in order, and what
      // follows them.
      def steps(expr: Expr[A]): (List[Step[A]], Expr[A]) = {
        @annotation.tailrec
        def loop(expr: Expr[A], rev: List[Step[A]]): (List[Step[A]], Expr[A]) =
          expr match {
            case LetMut(cell, in) => loop(in, Step.Bind(cell) :: rev)
            case Always(SetMut(cell, value), in) =>
              loop(in, Step.Write(cell, value) :: rev)
            case _ => (rev.reverse, expr)
          }
        loop(expr, Nil)
      }

      def block(expr: Expr[A], at: Position[A]): Eval[Expr[A]] = {
        val (before, last) = steps(expr)
        // The values written before a loop are evaluated outside it.
        val written = before.traverse {
          case Step.Write(cell, value) =>
            rewrite(value, at).map(Step.Write(cell, _): Step[A])
          case bind => Eval.now(bind)
        }
        def rebuild(before1: List[Step[A]], last1: Expr[A]): Expr[A] =
          before1.foldRight(last1) {
            case (Step.Bind(cell), in)         => LetMut(cell, in)
            case (Step.Write(cell, value), in) => Always(SetMut(cell, value), in)
          }

        last match {
          case whileExpr @ WhileExpr(cond, effect, result) =>
            val loop = new Loop[A](runCell(whileExpr))
            (
              written,
              bool(cond, at.inCondOf(loop)),
              rewrite(effect, at.inBodyOf(loop, effect))
            ).mapN { (before1, cond1, effect1) =>
              // The body has been rewritten by now, so every closure of
              // this loop is in `moved`.
              Let.bindAnons(
                loop.moved.reverse,
                rebuild(before1, WhileExpr(cond1, effect1, result))
              )
            }
          case _ =>
            (written, rewrite(last, at)).mapN(rebuild)
        }
      }

      def rewrite(expr: Expr[A], at: Position[A]): Eval[Expr[A]] = Eval.defer {
        expr match {
          case fn @ Lambda(captures, _, _, body) =>
            // The body is another function: none of these loops is one of
            // its own, and its locals are bound outside every loop of it.
            rewrite(body, Position.top).map { body1 =>
              val fn1 = fn.copy(body = body1)
              if (captures.isEmpty) fn1
              else
                at.target(captures) match {
                  case Some(loop) =>
                    val name = LocalAnon(fresh())
                    loop.moved = (name, fn1) :: loop.moved
                    movedAny = true
                    name
                  case None => fn1
                }
            }
          case LetMut(_, _) | Always(SetMut(_, _), _) | WhileExpr(_, _, _) =>
            block(expr, at)
          case App(fn, args) =>
            (rewrite(fn, at), args.traverse(rewrite(_, at))).mapN(App(_, _))
          case Let(arg, value, in) =>
            (rewrite(value, at), rewrite(in, at.bind(arg))).mapN(Let(arg, _, _))
          case If(cond, thenExpr, elseExpr) =>
            (
              bool(cond, at),
              rewrite(thenExpr, at.branch(thenExpr)),
              rewrite(elseExpr, at.branch(elseExpr))
            ).mapN(If(_, _, _))
          case SwitchVariant(on, famArities, cases, default) =>
            (
              cases.traverse { case (variant, branch) =>
                rewrite(branch, at.branch(branch)).map((variant, _))
              },
              default.traverse(branch => rewrite(branch, at.branch(branch)))
            ).mapN(SwitchVariant(on, famArities, _, _))
          case Always(cond, thenExpr) =>
            (bool(cond, at), rewrite(thenExpr, at)).mapN(Always(_, _))
          case PrevNat(of) =>
            rewrite(of, at).map(PrevNat(_))
          // These hold no lambda.
          case _: CheapExpr[A] | _: ConsExpr | _: StringSlice[A] =>
            Eval.now(expr)
        }
      }

      def bool(expr: BoolExpr[A], at: Position[A]): Eval[BoolExpr[A]] = Eval.defer {
        expr match {
          case And(left, right) =>
            (bool(left, at), bool(right, at)).mapN(And(_, _))
          case SetMut(target, value) =>
            rewrite(value, at).map(SetMut(target, _))
          case LetBool(arg, value, in) =>
            (rewrite(value, at), bool(in, at.bind(arg))).mapN(LetBool(arg, _, _))
          case LetMutBool(name, in) =>
            bool(in, at).map(LetMutBool(name, _))
          // These hold only cheap expressions, which hold no lambda.
          case Compare(_, _, _, _) | EqualsNat(_, _) |
              CheckVariantSet(_, _, _, _) | TrueConst | _: StringTest[A] =>
            Eval.now(expr)
        }
      }

      val rewritten = rewrite(root, Position.top).value
      // Keep the definition as it was when there was nothing to move.
      if (movedAny) rewritten else root
    }
}
