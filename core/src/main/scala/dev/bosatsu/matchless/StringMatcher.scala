package dev.bosatsu.matchless

import Always.setAll
import Expr.{FalseExpr, TrueExpr, UnitExpr, isTrueExpr}
import StringFindMode.{Anywhere, Prefix, Suffix}
import StringNextMode.{Advance, RequireEnd}
import cats.{Defer, Monad}
import cats.data.NonEmptyList
import cats.implicits._
import dev.bosatsu.Lit
import dev.bosatsu.pattern.StrPart

/** Compile string patterns against one subject. Positions are opaque cursor
  * boundaries. Only a captured glob needs to materialize a substring.
  */
object StringMatcher {
  private type Dest = Option[LocalAnonMut]
  private enum Atom {
    case Text(value: String)
    case Point(out: Dest)
  }
  import Atom.{Point, Text}
  private type Run = SequencePlan.Segment[Dest, Atom]

  def apply[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      parts: List[StrPart],
      bindTargets: List[LocalAnonMut],
      onMatch: Option[F[BoolExpr[A]]],
      makeAnon: F[Long]
  ): F[BoolExpr[A]] = {
    val compact = StrPart.compact(parts, preserveSplits = onMatch.isDefined)
    val cells = bindTargets.iterator
    def output(capture: Boolean): Dest = Option.when(capture) {
      require(cells.hasNext, "missing string pattern capture")
      cells.next()
    }
    val tokens: List[Either[Dest, Atom]] = compact.map {
      case g: StrPart.Glob      => Left(output(g.capture))
      case ch: StrPart.CharPart => Right(Point(output(ch.capture)))
      case StrPart.LitStr(s)    => Right(Text(s))
    }
    require(!cells.hasNext, "unused string pattern captures")

    val monad = Monad[F]
    val newMut = makeAnon.map(LocalAnonMut(_))
    def dest(needed: Boolean): F[Dest] =
      if (needed) newMut.map(Some(_)) else monad.pure(None)

    def atEnd(pos: CheapExpr[A]): F[BoolExpr[A]] =
      makeAnon.map { id =>
        val tmp = LocalAnon(id)
        val more = StringNext(Advance, arg, pos, None, None)
        LetBool(Left(tmp), If(more, FalseExpr, TrueExpr), isTrueExpr(tmp))
      }

    // Consume a fixed run at a known position. A terminal character can
    // check the end in the same operation that decodes it.
    def exact(
        items: NonEmptyList[Atom],
        start: CheapExpr[A],
        end: Dest,
        terminal: Boolean
    ): F[BoolExpr[A]] = Defer[F].defer {
      def step(out: Dest): BoolExpr[A] = items.head match {
        case Point(ch) => StringNext(Advance, arg, start, ch, out)
        case Text(s)   => StringFind(Prefix, arg, start, None, s, None, out)
      }
      NonEmptyList.fromList(items.tail) match {
        case Some(rest) =>
          for {
            pos <- newMut
            more <- exact(rest, pos, end, terminal)
          } yield LetMutBool(pos, step(Some(pos)) && more)
        case None if !terminal => monad.pure(step(end))
        case None              =>
          items.head match {
            case Point(ch) =>
              monad.pure(StringNext(RequireEnd, arg, start, ch, None))
            case Text(_) =>
              for {
                pos <- newMut
                done <- atEnd(pos)
              } yield LetMutBool(pos, step(Some(pos)) && done)
          }
      }
    }

    // A literal jumps directly to the next candidate. A character consumes
    // one code point. In both cases a retry resumes one code point past the
    // candidate's start, so even overlapping delimiters remain visible.
    def search(
        items: NonEmptyList[Atom],
        start: CheapExpr[A],
        limit: Dest,
        needEnd: Boolean,
        terminal: Boolean,
        retry: Boolean
    )(
        continue: (CheapExpr[A], CheapExpr[A]) => F[BoolExpr[A]]
    ): F[BoolExpr[A]] =
      for {
        from <- newMut
        run <- newMut
        result <- newMut
        tmp <- makeAnon.map(LocalAnon(_))
        pos <- newMut
        literalEnd <- dest(items.head match {
          case Text(_)  => items.tail.nonEmpty || needEnd
          case Point(_) => false
        })
        first = items.head match {
          case Text(s) =>
            StringFind(Anywhere, arg, from, limit, s, Some(pos), literalEnd) &&
            StringNext(Advance, arg, pos, None, Some(from))
          case Point(ch) =>
            SetMut(pos, from) && StringNext(Advance, arg, pos, ch, Some(from))
        }
        next = literalEnd.getOrElse(from)
        end <- dest(items.tail.nonEmpty && needEnd)
        remaining <- NonEmptyList.fromList(items.tail) match {
          case Some(rest)       => exact(rest, next, end, terminal)
          case None if terminal => atEnd(next)
          case None             => monad.pure[BoolExpr[A]](TrueConst)
        }
        body <- continue(pos, end.getOrElse(next))
      } yield {
        // Without a guard the earliest complete run leaves the most room
        // for later runs. Only a guard can force us to revisit that choice.
        val attempt = if (retry) remaining && body else remaining
        val test = first && SetMut(run, TrueExpr) && attempt
        val found = setAll(List((result, TrueExpr), (run, FalseExpr)), UnitExpr)
        val step = setAll(List((run, FalseExpr)), If(test, found, UnitExpr))
        val init = setAll(
          List((from, start), (run, TrueExpr), (result, FalseExpr)),
          WhileExpr(isTrueExpr(run), step, result)
        )
        val matched = LetBool(Left(tmp), init, isTrueExpr(tmp))
        LetMutBool(
          List(from, run, result, pos) ::: literalEnd.toList ::: end.toList,
          if (retry) matched else matched && body
        )
      }

    def scan(
        runs: List[Run],
        start: CheapExpr[A],
        trailing: Dest,
        limit: Dest,
        anchored: Boolean,
        guard: Option[BoolExpr[A]],
        writes: List[SetMut[A]]
    ): F[BoolExpr[A]] = Defer[F].defer {
      runs match {
        case Nil =>
          // Delay slices until all structural tests pass.
          val all = trailing.fold(writes) { cell =>
            SetMut(cell, StringSlice(arg, start, limit)) :: writes
          }
          monad.pure(
            all.foldLeft(guard.getOrElse(TrueConst))((rest, set) => set && rest)
          )
        case head :: tail =>
          val terminal = anchored && tail.isEmpty
          val needEnd = tail.nonEmpty || trailing.isDefined
          val retry = guard.isDefined && !terminal
          def continue(
              at: CheapExpr[A],
              after: CheapExpr[A]
          ): F[BoolExpr[A]] = {
            val pending = head.glob.fold(writes) { cell =>
              SetMut(cell, StringSlice(arg, start, Some(at))) :: writes
            }
            scan(tail, after, trailing, limit, anchored, guard, pending)
          }
          head.items match {
            case NonEmptyList(Text(s), Nil) if !retry =>
              for {
                at <- dest(head.glob.isDefined)
                next <- dest(needEnd)
                body <- continue(at.getOrElse(start), next.getOrElse(start))
              } yield {
                val mode = if (terminal) Suffix else Anywhere
                val find = StringFind(mode, arg, start, limit, s, at, next)
                LetMutBool(at.toList ::: next.toList, find && body)
              }
            case items =>
              search(items, start, limit, needEnd, terminal, retry)(continue)
          }
      }
    }

    def planned(
        plan: SequencePlan[Dest, Atom],
        start: CheapExpr[A],
        guard: Option[BoolExpr[A]]
    ): F[BoolExpr[A]] = {
      val (middle, suffix) = plan.runs
      suffix match {
        // StringFind honors a limit, so a literal suffix can bound all
        // preceding literal searches. StringNext reads to the subject end.
        case Some(SequencePlan.Segment(glob, NonEmptyList(Text(s), Nil)))
            if middle.forall(_.items.forall {
              case Text(_)  => true
              case Point(_) => false
            }) =>
          for {
            stop <- dest(middle.nonEmpty || glob.isDefined)
            body <- scan(middle, start, glob, stop, false, guard, Nil)
          } yield {
            val anchored = StringFind(Suffix, arg, start, None, s, stop, None)
            LetMutBool(stop.toList, anchored && body)
          }
        case _ =>
          scan(
            plan.segments.toList,
            start,
            plan.trailingGlob.flatten,
            None,
            suffix.isDefined,
            guard,
            Nil
          )
      }
    }

    val (fixed, rest) = tokens.span(_.isRight)
    val prefix = NonEmptyList.fromList(fixed.collect { case Right(a) => a })
    def withPrefix(needEnd: Boolean)(
        body: CheapExpr[A] => F[BoolExpr[A]]
    ): F[BoolExpr[A]] = prefix match {
      case None        => body(CursorZero)
      case Some(items) =>
        for {
          pos <- dest(needEnd)
          test <- exact(items, CursorZero, pos, terminal = false)
          more <- body(pos.getOrElse(CursorZero))
        } yield LetMutBool(pos.toList, test && more)
    }

    onMatch.sequence.flatMap { guard =>
      rest match {
        case Nil =>
          val test = prefix match {
            case None => monad.pure[BoolExpr[A]](EqualsLit(arg, Lit.Str("")))
            case Some(items) => exact(items, CursorZero, None, terminal = true)
          }
          test.map(_ && guard.getOrElse(TrueConst))
        case Left(glob) :: Nil =>
          withPrefix(glob.isDefined)(
            scan(Nil, _, glob, None, false, guard, Nil)
          )
        case Left(glob) :: Right(first) :: tail =>
          val plan = SequencePlan.build(glob, first, tail)(identity)
          val (adjusted, check) = specialize(plan, guard)
          withPrefix(needEnd = true)(planned(adjusted, _, check))
        case _ =>
          throw new IllegalArgumentException("adjacent globs in string pattern")
      }
    }
  }

  // Equality on the last capture fixes the only possible split. Anchor
  // the delimiter and the value together and keep any remaining guard.
  private def specialize[A](
      plan: SequencePlan[Dest, Atom],
      guard: Option[BoolExpr[A]]
  ): (SequencePlan[Dest, Atom], Option[BoolExpr[A]]) = {
    val (test, rest) = guard match {
      case Some(And(first, more)) => (first, more)
      case _                      => (guard.getOrElse(TrueConst), TrueConst)
    }
    (plan.segments, plan.trailingGlob, test) match {
      case (
            NonEmptyList(
              SequencePlan.Segment(glob, NonEmptyList(Text(delim), Nil)),
              Nil
            ),
            Some(Some(cell)),
            LetBool(
              Right(name),
              target: LocalAnonMut,
              Compare(
                BuiltinCompareDomain.StringDomain,
                Local(read),
                CompareRel.Eq,
                lit @ Literal(Lit.Str(s))
              )
            )
          ) if name == read && cell == target =>
        val run: Run =
          SequencePlan.Segment(glob, NonEmptyList.one(Text(delim + s)))
        (
          SequencePlan(NonEmptyList.one(run), None),
          Some(SetMut(cell, lit) && rest)
        )
      case _ => (plan, guard)
    }
  }
}
