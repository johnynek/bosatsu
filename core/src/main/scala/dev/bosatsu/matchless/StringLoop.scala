package dev.bosatsu.matchless

import Expr.{FalseExpr, TrueExpr, UnitExpr, isTrueExpr}
import ExprTraversal.foldNodes
import dev.bosatsu.{Lit, PredefNames}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable

/** Recognize a fold over the code points of a string. The tail is only passed
  * back to the loop, so backends can iterate over the original string without
  * constructing a new suffix at each step.
  */
object StringLoop {

  /** Evaluate `input` and `seed` once, in the order given by `inputFirst`.
    * Initialize `state` to the seed. For each Unicode code point, bind `char`
    * if present and replace `state` with the value of `update`. Evaluate
    * `finish` once with the final state, even for an empty input.
    */
  final case class Fold[A](
      input: Expr[A],
      seed: Expr[A],
      inputFirst: Boolean,
      state: LocalAnonMut,
      char: Option[Bindable],
      update: Expr[A],
      finish: Expr[A]
  ) {
    def startsAtZero: Boolean = seed match {
      case Compare.intZero => true
      case _               => false
    }
  }

  /** If the update counts code points, return the predicate for incrementing
    * the count, or `TrueConst` for an unconditional increment. The predicate is
    * independent of the running count, so a backend can accumulate the count
    * separately and add it to the arbitrary-precision seed at the end.
    */
  def countWhen[A](
      state: LocalAnonMut,
      update: Expr[A]
  ): Option[BoolExpr[A]] = {
    def increments(e: Expr[A]): Boolean =
      e match {
        case App(fn, NonEmptyList(left, right :: Nil)) =>
          IntLoop.unitStep(fn, left, right) match {
            case Some((`state`, 1)) => true
            case _                  => false
          }
        case _ => false
      }

    // Moving the sum out of the loop is valid only when no step can
    // observe a partial count. Also reject writes hidden in a predicate.
    def independent(test: BoolExpr[A]): Boolean =
      foldNodes(test, true) {
        case (_, LocalAnonMut(id)) if id == state.ident => false
        case (_, SetMut(_, _) | WhileExpr(_, _, _))     => false
        case (ok, _)                                    => ok
      }

    update match {
      case If(test, yes, `state`) if increments(yes) && independent(test) =>
        Some(test)
      case _ if increments(update) => Some(TrueConst)
      case _                       => None
    }
  }

  def unapply[A](expr: Expr[A]): Option[Fold[A]] =
    expr match {
      // buildLoopExpr initializes both arguments in source order, then
      // sets the running flag. Require exactly these two loop arguments.
      case LetMut(run, LetMut(result, LetMut(a, LetMut(b, init)))) =>
        val running = isTrueExpr(run)
        init match {
          case Always(
                SetMut(`a`, first),
                Always(
                  SetMut(`b`, second),
                  Always(
                    SetMut(`run`, TrueExpr),
                    WhileExpr(`running`, body, `result`)
                  )
                )
              ) =>
            val slots = Set(run.ident, result.ident, a.ident, b.ident)
            def avoids(e: Expr[A], ids: Set[Long]): Boolean =
              foldNodes(e, true) {
                case (_, LocalAnonMut(id)) if ids(id) => false
                case (ok, _)                          => ok
              }

            body match {
              case If(
                    Compare(
                      BuiltinCompareDomain.StringDomain,
                      rest: LocalAnonMut,
                      CompareRel.Eq,
                      Literal(Lit.Str(""))
                    ),
                    Always(
                      SetMut(`run`, FalseExpr),
                      Always(SetMut(`result`, finish), UnitExpr)
                    ),
                    step
                  ) if (rest == a || rest == b) && slots.size == 4 =>
                val inputFirst = rest == a
                val (input, seed, state) =
                  if (inputFirst) (first, second, b) else (second, first, a)
                val hidden = slots - state.ident
                for {
                  part <- readStep(rest, step)
                  if avoids(first, slots) && avoids(second, slots) && avoids(
                    finish,
                    hidden
                  )
                  next <- updateArgs(a, b, part, inputFirst, hidden)
                } yield Fold(
                  input,
                  seed,
                  inputFirst,
                  state,
                  part.char,
                  next,
                  finish
                )
              case _ => None
            }
          case _ => None
        }
      case _ => None
    }

  private case class Step[A](
      char: Option[Bindable],
      tail: Bindable,
      slots: Set[Long],
      body: Expr[A]
  )

  // The empty case has already exited. Match the complete binding sequence
  // generated by matchStringParts, including the projections of Some((c,t)).
  private def readStep[A](rest: LocalAnonMut, step: Expr[A]): Option[Step[A]] =
    step match {
      case LetMut(t, Always(test, Let(Right(tail), source: LocalAnonMut, body)))
          if source == t =>
        test match {
          case LetBool(
                Left(tmp),
                App(
                  PredefGlobal(PredefNames.tail_or_empty_String),
                  NonEmptyList(`rest`, Nil)
                ),
                SetMut(`t`, value: LocalAnon)
              ) if value == tmp =>
            Some(Step(None, tail, Set(t.ident), body))
          case _ => None
        }
      case LetMut(
            c,
            LetMut(
              t,
              Always(
                test,
                Let(
                  Right(char),
                  head: LocalAnonMut,
                  Let(Right(tail), source: LocalAnonMut, body)
                )
              )
            )
          )
          if head == c && source == t && c != t && char != tail &&
            bindsCharAndTail(test, rest, c, t) =>
        Some(Step(Some(char), tail, Set(c.ident, t.ident), body))
      case _ => None
    }

  private def bindsCharAndTail[A](
      test: BoolExpr[A],
      rest: LocalAnonMut,
      c: LocalAnonMut,
      t: LocalAnonMut
  ): Boolean =
    test match {
      case LetBool(
            Left(opt),
            App(
              PredefGlobal(PredefNames.uncons_String),
              NonEmptyList(`rest`, Nil)
            ),
            bindings
          ) =>
        bindings match {
          case And(
                CheckVariantSet(`opt`, NonEmptyList(1, Nil), _, List(0, 1)),
                LetBool(
                  Left(pair),
                  GetEnumElement(`opt`, 1, 0, 1, List(0, 1)),
                  fields
                )
              ) =>
            fields match {
              case And(
                    SetMut(`c`, GetStructElement(`pair`, 0, 2)),
                    SetMut(`t`, GetStructElement(`pair`, 1, 2))
                  ) =>
                true
              case _ => false
            }
          case _ => false
        }
      case _ => false
    }

  // toWhileBody evaluates the recursive arguments into two temporaries
  // before assigning either loop slot. Discard only the copy of the tail.
  private def updateArgs[A](
      a: LocalAnonMut,
      b: LocalAnonMut,
      part: Step[A],
      inputFirst: Boolean,
      hidden: Set[Long]
  ): Option[Expr[A]] =
    part.body match {
      case Let(
            Left(x),
            first,
            Let(
              Left(y),
              second,
              Always(
                SetMut(`a`, vx: LocalAnon),
                Always(SetMut(`b`, vy: LocalAnon), UnitExpr)
              )
            )
          ) if x != y && vx == x && vy == y =>
        val (suffix, update) =
          if (inputFirst) (first, second) else (second, first)
        // The copy of the tail and both update temporaries disappear.
        // Reject even shadowed uses conservatively. This single walk also
        // checks closures, projections and reads of the hidden loop slots.
        def safe: Boolean =
          foldNodes(update, true) {
            case (_, Local(part.tail))                                 => false
            case (_, LocalAnon(id)) if inputFirst && id == x.ident     => false
            case (_, LocalAnonMut(id)) if hidden(id) || part.slots(id) => false
            case (ok, _)                                               => ok
          }
        suffix match {
          case Local(part.tail) if safe => Some(update)
          case _                        => None
        }
      case _ => None
    }
}
