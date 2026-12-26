package dev.bosatsu.matchless

import Always.setAll
import ApplyArgs.applyArgs
import Expr.{FalseExpr, TrueExpr, UnitExpr, isTrueExpr}
import cats.{Defer, Monad}
import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Constructor
import dev.bosatsu.pattern.StrPart
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.{
  Identifier,
  Lit,
  PackageName,
  PredefName,
  PredefNames,
  StringUtil
}

import cats.implicits._

object StringMatcher {
  private val emptyStringLit: Lit = Lit.Str("")
  private val someCons = PredefNames.Some
  private val tuple2Cons = PredefName.constructor("Tuple2")

  final private case class Ctx[F[_], A](
      from: A,
      mustMatch: Boolean,
      optionSomeData: (Int, Int, List[Int]),
      tuple2Arity: Int,
      newMut: F[LocalAnonMut],
      newConst: F[LocalAnon]
  ) {
    def optionIsSome(opt: CheapExpr[A]): BoolExpr[A] = {
      val (variant, _, famArities) = optionSomeData
      CheckVariantSet.one(opt, variant, famArities)
    }

    def optionGetSome(opt: CheapExpr[A]): CheapExpr[A] = {
      val (variant, size, famArities) = optionSomeData
      GetEnumElement(opt, variant, 0, size, famArities)
    }

    def getFromTuple2(tuple: CheapExpr[A], idx: Int): CheapExpr[A] =
      GetStructElement(tuple, idx, tuple2Arity)
  }

  // Read Some's enum tag from DataRepr so string matching keeps working even if
  // predef refactors reorder Option variants (unlikely, but cheap to robustly handle).
  private def optionSomeData(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): (Int, Int, List[Int]) =
    variantOf(PackageName.PredefName, someCons) match {
      case Some(DataRepr.Enum(variant, size, famArities)) if size == 1 =>
        (variant, size, famArities)
      // $COVERAGE-OFF$
      case Some(other) =>
        throw new IllegalStateException(
          s"expected Option.Some to be Enum(_, 1, _), found: $other"
        )
      case None =>
        throw new IllegalStateException(
          "could not find Bosatsu/Predef.Some in global data types"
        )
      // $COVERAGE-ON$
    }

  // Defensive guard: Tuple2 should always be Struct(2). If this ever changes,
  // fail loudly because it would be a very surprising predef shape change.
  private def tuple2Arity(
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): Int =
    variantOf(PackageName.PredefName, tuple2Cons) match {
      case Some(DataRepr.Struct(arity)) if arity == 2 => arity
      // $COVERAGE-OFF$
      case Some(other) =>
        throw new IllegalStateException(
          s"expected Tuple2 to be Struct(2), found: $other"
        )
      case None =>
        throw new IllegalStateException(
          "could not find Bosatsu/Predef.Tuple2 in global data types"
        )
      // $COVERAGE-ON$
    }

  private def predefFn[A](from: A, name: Identifier.Name): Expr[A] =
    Global(from, PackageName.PredefName, name)

  private def call1[A](
      from: A,
      name: Identifier.Name,
      arg: Expr[A]
  ): Expr[A] =
    applyArgs(predefFn(from, name), NonEmptyList.one(arg))

  private def call2[A](
      from: A,
      name: Identifier.Name,
      arg0: Expr[A],
      arg1: Expr[A]
  ): Expr[A] =
    applyArgs(predefFn(from, name), NonEmptyList(arg0, arg1 :: Nil))

  private inline def withCheap[F[_]: Monad, A](
      inline expr: Expr[A],
      newConst: F[LocalAnon]
  )(
      inline fn: CheapExpr[A] => F[BoolExpr[A]]
  ): F[BoolExpr[A]] =
    expr match {
      case cheap: CheapExpr[A] =>
        fn(cheap)
      case _ =>
        newConst.flatMap { tmp =>
          fn(tmp).map(LetBool(Left(tmp), expr, _))
        }
    }

  private inline def withCheapExpr[F[_]: Monad, A](
      inline expr: Expr[A],
      newConst: F[LocalAnon]
  )(
      inline fn: CheapExpr[A] => F[Expr[A]]
  ): F[Expr[A]] =
    expr match {
      case cheap: CheapExpr[A] =>
        fn(cheap)
      case _ =>
        for {
          tmp <- newConst
          body <- fn(tmp)
        } yield Let(Left(tmp), expr, body)
    }

  private def withSomeTuple2[F[_]: Monad, A](
      optionExpr: Expr[A],
      ctx: Ctx[F, A]
  )(
      fn: (CheapExpr[A], CheapExpr[A]) => F[BoolExpr[A]]
  ): F[BoolExpr[A]] =
    withCheap(optionExpr, ctx.newConst) { opt =>
      val hasSome = ctx.optionIsSome(opt)
      ctx.newConst.flatMap { tuple =>
        val left = ctx.getFromTuple2(tuple, 0)
        val right = ctx.getFromTuple2(tuple, 1)
        fn(left, right).map { onSome =>
          hasSome && LetBool(Left(tuple), ctx.optionGetSome(opt), onSome)
        }
      }
    }

  private def withSomeTuple2Expr[F[_]: Monad, A](
      optionExpr: Expr[A],
      ctx: Ctx[F, A]
  )(onNone: => F[Expr[A]])(
      onSome: (CheapExpr[A], CheapExpr[A]) => F[Expr[A]]
  ): F[Expr[A]] =
    withCheapExpr(optionExpr, ctx.newConst) { opt =>
      for {
        tuple <- ctx.newConst
        left = ctx.getFromTuple2(tuple, 0)
        right = ctx.getFromTuple2(tuple, 1)
        someExpr <- onSome(left, right)
        noneExpr <- onNone
      } yield {
        val someBody = Let(Left(tuple), ctx.optionGetSome(opt), someExpr)
        If(ctx.optionIsSome(opt), someBody, noneExpr)
      }
    }

  // Whether `arg` starts with `prefix`: prefix <= arg < upper, as
  // StringUtil.prefixUpperBound explains. Each comparison stops where the
  // strings first differ, so this costs O(prefix.length) however long `arg`
  // is. partition_String instead searches all of `arg` when `prefix` is not
  // at its start, which makes a loop that strips one character at a time
  // quadratic.
  private def startsWithLit[A](
      arg: CheapExpr[A],
      prefix: String
  ): BoolExpr[A] = {
    val atLeast = Compare.literal(arg, CompareRel.Gte, Lit.Str(prefix))
    StringUtil.prefixUpperBound(prefix) match {
      case Some(upper) =>
        atLeast && Compare.literal(arg, CompareRel.Lt, Lit.Str(upper))
      case None        =>
        atLeast
    }
  }

  // When `arg` starts with `prefix`, the rest of `arg` after it. Once
  // startsWithLit passes, partition_String finds the first occurrence of
  // `prefix` at offset 0, after comparing only its bytes, so it returns
  // Some(("", rest)): we read rest without checking the variant or that the
  // left side is empty.
  private def withPrefixRest[F[_]: Monad, A](
      arg: CheapExpr[A],
      prefix: String,
      ctx: Ctx[F, A]
  )(
      onRest: CheapExpr[A] => F[BoolExpr[A]]
  ): F[BoolExpr[A]] =
    for {
      part <- ctx.newConst
      tuple <- ctx.newConst
      restCheck <- onRest(ctx.getFromTuple2(tuple, 1))
    } yield startsWithLit(arg, prefix) &&
      LetBool(
        Left(part),
        call2(ctx.from, PredefNames.partition_String, arg, Literal(Lit.Str(prefix))),
        LetBool(Left(tuple), ctx.optionGetSome(part), restCheck)
      )

  // withPrefixRest for an expression, which is `onMiss` when `arg` does not
  // start with `prefix`
  private def withPrefixRestExpr[F[_]: Monad, A](
      arg: CheapExpr[A],
      prefix: String,
      ctx: Ctx[F, A]
  )(onMiss: => F[Expr[A]])(
      onRest: CheapExpr[A] => F[Expr[A]]
  ): F[Expr[A]] =
    for {
      part <- ctx.newConst
      tuple <- ctx.newConst
      restExpr <- onRest(ctx.getFromTuple2(tuple, 1))
      missExpr <- onMiss
    } yield If(
      startsWithLit(arg, prefix),
      Let(
        Left(part),
        call2(ctx.from, PredefNames.partition_String, arg, Literal(Lit.Str(prefix))),
        Let(Left(tuple), ctx.optionGetSome(part), restExpr)
      ),
      missExpr
    )

  private type ExactStrPart = StrPart.CharPart | StrPart.LitStr

  private type StringSearchSegment = SequencePlan.Segment[StrPart.Glob, ExactStrPart]
  private type StringSearchPlan = SequencePlan[StrPart.Glob, ExactStrPart]

  private def bindAt(
      bindTargets: IndexedSeq[LocalAnonMut],
      idx: Int
  ): LocalAnonMut =
    if ((0 <= idx) && (idx < bindTargets.length)) bindTargets(idx)
    else {
      // $COVERAGE-OFF$
      throw new IllegalStateException(
        s"string match bind index out of bounds: idx=$idx, binds=${bindTargets.length}"
      )
      // $COVERAGE-ON$
    }

  private def exactBindCount(parts: NonEmptyList[ExactStrPart]): Int =
    parts.toList.count {
      case StrPart.IndexChar => true
      case _                 => false
    }

  private def buildStringSearchPlan(parts: List[StrPart]): Option[StringSearchPlan] =
    parts match {
      case (glob: StrPart.Glob) :: tail =>
        SequencePlan.build[StrPart, StrPart.Glob, ExactStrPart](glob, tail) {
          case g: StrPart.Glob => Left(g)
          case c: StrPart.CharPart => Right(c)
          case l: StrPart.LitStr => Right(l)
        }
      case _ => None
    }

  private def ifExactStringParts[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      parts: List[ExactStrPart],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  )(onMiss: => F[Expr[A]])(
      onMatch: CheapExpr[A] => F[Expr[A]]
  ): F[Expr[A]] =
    Defer[F].defer(parts match {
      case Nil =>
        onMatch(arg)
      case StrPart.LitStr(expect) :: tail =>
        withPrefixRestExpr(arg, expect, ctx)(onMiss) { right =>
          ifExactStringParts(right, tail, bindTargets, nextBind, ctx)(onMiss)(
            onMatch
          )
        }
      case (charPart: StrPart.CharPart) :: tail =>
        withSomeTuple2Expr(call1(ctx.from, PredefNames.uncons_String, arg), ctx)(onMiss)(
          (head, rest) => {
            val nextBind1 =
              if (charPart.capture) nextBind + 1 else nextBind
            ifExactStringParts(rest, tail, bindTargets, nextBind1, ctx)(onMiss)(
              onMatch
            ).map { matchedExpr =>
              if (charPart.capture) Always(SetMut(bindAt(bindTargets, nextBind), head), matchedExpr)
              else matchedExpr
            }
          }
        )
    })

  // `s` without its prefix `prefix`, such as the part of a search position
  // that a search skipped to reach a candidate: partition_String finds
  // `prefix` at offset 0 and returns the rest as its right side. It never
  // finds "", so an empty `prefix` leaves `s`. The result is a slice of
  // `s`, and the C runtime finds a `prefix` that shares bytes with `s`
  // without comparing them, so this costs O(1) there.
  private def dropPrefixExpr[F[_]: Monad, A](
      s: CheapExpr[A],
      prefix: CheapExpr[A],
      ctx: Ctx[F, A]
  ): F[Expr[A]] =
    ctx.newConst.map { part =>
      If(
        Compare.literal(prefix, CompareRel.Eq, emptyStringLit),
        s,
        Let(
          Left(part),
          call2(ctx.from, PredefNames.partition_String, s, prefix),
          ctx.getFromTuple2(ctx.optionGetSome(part), 1)
        )
      )
    }

  // `s` without its suffix `suffix`, such as what a glob that starts at `s`
  // captures before a search position `suffix`: rpartition_String finds the
  // last occurrence of `suffix`, which is at the end, and returns the rest
  // as its left side. As in dropPrefixExpr, an empty `suffix` leaves `s`,
  // and this costs O(1) in the C runtime when `suffix` shares bytes with
  // `s`.
  private def dropSuffixExpr[F[_]: Monad, A](
      s: CheapExpr[A],
      suffix: CheapExpr[A],
      ctx: Ctx[F, A]
  ): F[Expr[A]] =
    ctx.newConst.map { part =>
      If(
        Compare.literal(suffix, CompareRel.Eq, emptyStringLit),
        s,
        Let(
          Left(part),
          call2(ctx.from, PredefNames.rpartition_String, s, suffix),
          ctx.getFromTuple2(ctx.optionGetSome(part), 0)
        )
      )
    }

  // The suffix of `current` that starts at a candidate, given the part
  // `skipped` that a search for a literal skipped to reach it.
  private def withCandidate[F[_]: Monad, A](
      current: CheapExpr[A],
      skipped: CheapExpr[A],
      ctx: Ctx[F, A]
  )(fn: CheapExpr[A] => F[Expr[A]]): F[Expr[A]] =
    for {
      candidate <- ctx.newConst
      candidateExpr <- dropPrefixExpr(current, skipped, ctx)
      body <- fn(candidate)
    } yield Let(Left(candidate), candidateExpr, body)

  // What a capturing glob that starts at `arg` binds for a candidate that
  // starts `skipped` into `current`, a suffix of `arg` (at `current` itself
  // when `skipped` is None): `arg` up to the candidate. Searches compute
  // this from slices when a capture is read, so they never copy what they
  // skip.
  private def captureBefore[F[_]: Monad, A](
      capture: Boolean,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      arg: CheapExpr[A],
      current: CheapExpr[A],
      skipped: Option[CheapExpr[A]],
      ctx: Ctx[F, A]
  ): F[List[(LocalAnonMut, Expr[A])]] =
    if (!capture) Monad[F].pure(Nil)
    else {
      val prefix =
        skipped match {
          case None     => dropSuffixExpr(arg, current, ctx)
          case Some(sk) =>
            withCandidate(current, sk, ctx)(dropSuffixExpr(arg, _, ctx))
        }
      prefix.map(p => (bindAt(bindTargets, nextBind), p) :: Nil)
    }

  // Where a search for `expect` goes after a candidate that the rest of the
  // pattern misses: just past the candidate's first code point, since the
  // next candidate can overlap this one. That is `right`, the rest after
  // the candidate, when `expect` is one code point.
  private def advancePastCandidate[F[_]: Monad, A](
      current: CheapExpr[A],
      expect: String,
      skipped: CheapExpr[A],
      right: CheapExpr[A],
      ctx: Ctx[F, A]
  ): F[Expr[A]] =
    if (expect.offsetByCodePoints(0, 1) == expect.length) Monad[F].pure(right)
    else
      withCandidate(current, skipped, ctx) { candidate =>
        Monad[F].pure(call1(ctx.from, PredefNames.tail_or_empty_String, candidate))
      }

  private def advanceCurrentByOneChar[A](
      from: A,
      current: LocalAnonMut
  ): Expr[A] =
    setAll(
      (current, call1(from, PredefNames.tail_or_empty_String, current)) :: Nil,
      UnitExpr
    )

  final private case class StringSearchLoopState(
      runMut: LocalAnonMut,
      resMut: LocalAnonMut
  )

  private def matchedStringSearchExpr[A](
      state: StringSearchLoopState,
      updates: List[(LocalAnonMut, Expr[A])]
  ): Expr[A] =
    setAll(
      (state.runMut, FalseExpr) ::
        (state.resMut, TrueExpr) ::
        updates,
      UnitExpr
    )

  private def stopStringSearchExpr[A](
      state: StringSearchLoopState
  ): Expr[A] =
    setAll((state.runMut, FalseExpr) :: Nil, UnitExpr)

  private def bindGlob[A](
      glob: StrPart.Glob,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      value: Expr[A]
  ): List[(LocalAnonMut, Expr[A])] =
    if (glob.capture) (bindAt(bindTargets, nextBind), value) :: Nil
    else Nil

  private def compilePureStringSearchPlan[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      plan: StringSearchPlan,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] =
    compileStringSearchPlan(
      arg,
      plan,
      bindTargets,
      nextBind,
      ctx
    )

  private def compileLeadingStringSearchSegmentWithChars[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      segment: StringSearchSegment,
      restPlan: StringSearchPlan,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] = {
    val segmentBindStart =
      if (segment.glob.capture) nextBind + 1 else nextBind
    val afterSegmentBinds = segmentBindStart + exactBindCount(segment.items)

    for {
      runMut <- ctx.newMut
      resMut <- ctx.newMut
      currentMut <- ctx.newMut
      loopRes <- ctx.newConst
      state = StringSearchLoopState(runMut, resMut)
      prefixUpdates <- captureBefore(
        segment.glob.capture,
        bindTargets,
        nextBind,
        arg,
        currentMut,
        None,
        ctx
      )
      effect <- ifExactStringParts(
        currentMut,
        segment.items.toList,
        bindTargets,
        segmentBindStart,
        ctx
      )(Monad[F].pure(advanceCurrentByOneChar(ctx.from, currentMut)))(
        right =>
          compilePureStringSearchPlan(
            right,
            restPlan,
            bindTargets,
            afterSegmentBinds,
            ctx
          ).map { pureCheck =>
            val matched = matchedStringSearchExpr(state, prefixUpdates)
            // every later segment starts with a glob, so a remainder the
            // rest misses has no suffix the rest matches
            If(pureCheck, matched, stopStringSearchExpr(state))
          }
      )
    } yield {
      val loopEffect =
        If(
          Compare.literal(currentMut, CompareRel.Eq, emptyStringLit),
          stopStringSearchExpr(state),
          effect
        )
      val initSets =
        (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
      val searchLoop =
        setAll(initSets, WhileExpr(isTrueExpr(runMut), loopEffect, resMut))

      LetMutBool(
        runMut :: resMut :: currentMut :: Nil,
        LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
      )
    }
  }

  private def compileLeadingStringSearchSegmentWithLiteral[
      F[_]: Monad: Defer,
      A
  ](
      arg: CheapExpr[A],
      segment: StringSearchSegment,
      restPlan: StringSearchPlan,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] = {
    val expect =
      segment.items.head match {
        case StrPart.LitStr(s) => s
        case _                 =>
          throw new IllegalStateException(
            s"expected literal-led string segment: ${segment.items}"
          )
      }
    val exactTail = segment.items.tail
    val segmentBindStart =
      if (segment.glob.capture) nextBind + 1 else nextBind
    val afterSegmentBinds = segmentBindStart + exactBindCount(segment.items)

    for {
      runMut <- ctx.newMut
      resMut <- ctx.newMut
      currentMut <- ctx.newMut
      loopRes <- ctx.newConst
      state = StringSearchLoopState(runMut, resMut)
      effect <- withSomeTuple2Expr(
        call2(ctx.from, PredefNames.partition_String, currentMut, Literal(Lit.Str(expect))),
        ctx
      )(Monad[F].pure(stopStringSearchExpr(state)))(
        (left, right) =>
          for {
            advance <- advancePastCandidate(currentMut, expect, left, right, ctx)
            onCandidateMiss = setAll((currentMut, advance) :: Nil, UnitExpr)
            prefixUpdates <- captureBefore(
              segment.glob.capture,
              bindTargets,
              nextBind,
              arg,
              currentMut,
              Some(left),
              ctx
            )
            matchedExpr <- ifExactStringParts(right, exactTail, bindTargets, segmentBindStart, ctx)(Monad[F].pure(onCandidateMiss))(
              remainder =>
                compilePureStringSearchPlan(
                  remainder,
                  restPlan,
                  bindTargets,
                  afterSegmentBinds,
                  ctx
                ).map { pureCheck =>
                  val matched =
                    matchedStringSearchExpr(state, prefixUpdates)
                  If(pureCheck, matched, stopStringSearchExpr(state))
                }
            )
          } yield matchedExpr
      )
    } yield {
      val initSets =
        (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
      val searchLoop =
        setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

      LetMutBool(
        runMut :: resMut :: currentMut :: Nil,
        LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
      )
    }
  }

  private def compileLeadingStringSearchSegment[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      segment: StringSearchSegment,
      restPlan: StringSearchPlan,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] =
    segment.items.head match {
      case _: StrPart.CharPart =>
        compileLeadingStringSearchSegmentWithChars(
          arg,
          segment,
          restPlan,
          bindTargets,
          nextBind,
          ctx
        )
      case StrPart.LitStr(_)   =>
        compileLeadingStringSearchSegmentWithLiteral(
          arg,
          segment,
          restPlan,
          bindTargets,
          nextBind,
          ctx
        )
    }

  private def compileFinalStringSearchSegmentWithChars[
      F[_]: Monad: Defer,
      A
  ](
      arg: CheapExpr[A],
      segment: StringSearchSegment,
      trailingGlob: Option[StrPart.Glob],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] = {
    val segmentBindStart =
      if (segment.glob.capture) nextBind + 1 else nextBind
    val afterSegmentBinds = segmentBindStart + exactBindCount(segment.items)

    for {
      runMut <- ctx.newMut
      resMut <- ctx.newMut
      currentMut <- ctx.newMut
      loopRes <- ctx.newConst
      state = StringSearchLoopState(runMut, resMut)
      advance = advanceCurrentByOneChar(ctx.from, currentMut)
      prefixUpdates <- captureBefore(
        segment.glob.capture,
        bindTargets,
        nextBind,
        arg,
        currentMut,
        None,
        ctx
      )
      effect <- ifExactStringParts(
        currentMut,
        segment.items.toList,
        bindTargets,
        segmentBindStart,
        ctx
      )(Monad[F].pure(advance))(
        remainder =>
          Monad[F].pure {
            val matchUpdates =
              prefixUpdates ::: trailingGlob.toList.flatMap { glob =>
                bindGlob(glob, bindTargets, afterSegmentBinds, remainder)
              }
            val matched = matchedStringSearchExpr(state, matchUpdates)
            trailingGlob match {
              case Some(_) =>
                matched
              case None    =>
                If(
                  Compare.literal(remainder, CompareRel.Eq, emptyStringLit),
                  matched,
                  advance
                )
            }
          }
      )
    } yield {
      val loopEffect =
        If(
          Compare.literal(currentMut, CompareRel.Eq, emptyStringLit),
          stopStringSearchExpr(state),
          effect
        )
      val initSets =
        (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
      val searchLoop =
        setAll(initSets, WhileExpr(isTrueExpr(runMut), loopEffect, resMut))

      LetMutBool(
        runMut :: resMut :: currentMut :: Nil,
        LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
      )
    }
  }

  private def compileFinalStringSearchSegmentWithLiteral[
      F[_]: Monad: Defer,
      A
  ](
      arg: CheapExpr[A],
      segment: StringSearchSegment,
      trailingGlob: Option[StrPart.Glob],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] = {
    val expect =
      segment.items.head match {
        case StrPart.LitStr(s) => s
        case _                 =>
          throw new IllegalStateException(
            s"expected literal-led string segment: ${segment.items}"
          )
      }
    val exactTail = segment.items.tail
    val segmentBindStart =
      if (segment.glob.capture) nextBind + 1 else nextBind
    val afterSegmentBinds = segmentBindStart + exactBindCount(segment.items)

    for {
      runMut <- ctx.newMut
      resMut <- ctx.newMut
      currentMut <- ctx.newMut
      loopRes <- ctx.newConst
      state = StringSearchLoopState(runMut, resMut)
      effect <- withSomeTuple2Expr(
        call2(ctx.from, PredefNames.partition_String, currentMut, Literal(Lit.Str(expect))),
        ctx
      )(Monad[F].pure(stopStringSearchExpr(state)))(
        (left, right) =>
          for {
            advance <- advancePastCandidate(currentMut, expect, left, right, ctx)
            onCandidateMiss = setAll((currentMut, advance) :: Nil, UnitExpr)
            prefixUpdates <- captureBefore(
              segment.glob.capture,
              bindTargets,
              nextBind,
              arg,
              currentMut,
              Some(left),
              ctx
            )
            matchedExpr <- ifExactStringParts(right, exactTail, bindTargets, segmentBindStart, ctx)(Monad[F].pure(onCandidateMiss))(
              remainder =>
                Monad[F].pure {
                  val trailingUpdates =
                    trailingGlob.toList.flatMap { glob =>
                      bindGlob(glob, bindTargets, afterSegmentBinds, remainder)
                    }
                  val matched =
                    matchedStringSearchExpr(state, prefixUpdates ::: trailingUpdates)

                  trailingGlob match {
                    case Some(_) =>
                      matched
                    case None    =>
                      If(
                        Compare.literal(remainder, CompareRel.Eq, emptyStringLit),
                        matched,
                        onCandidateMiss
                      )
                  }
                }
            )
          } yield matchedExpr
      )
    } yield {
      val initSets =
        (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
      val searchLoop =
        setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

      LetMutBool(
        runMut :: resMut :: currentMut :: Nil,
        LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
      )
    }
  }

  private def compileFinalStringSearchSegment[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      segment: StringSearchSegment,
      trailingGlob: Option[StrPart.Glob],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] =
    segment.items.head match {
      case _: StrPart.CharPart =>
        compileFinalStringSearchSegmentWithChars(
          arg,
          segment,
          trailingGlob,
          bindTargets,
          nextBind,
          ctx
        )
      case StrPart.LitStr(_)   =>
        compileFinalStringSearchSegmentWithLiteral(
          arg,
          segment,
          trailingGlob,
          bindTargets,
          nextBind,
          ctx
        )
    }

  private def compileStringSearchPlan[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      plan: StringSearchPlan,
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] =
    Defer[F].defer(plan.segments match {
      case NonEmptyList(segment, Nil) =>
        compileFinalStringSearchSegment(
          arg,
          segment,
          plan.trailingGlob,
          bindTargets,
          nextBind,
          ctx
        )
      case NonEmptyList(segment, next :: tail) =>
        compileLeadingStringSearchSegment(
          arg,
          segment,
          SequencePlan(NonEmptyList(next, tail), plan.trailingGlob),
          bindTargets,
          nextBind,
          ctx
        )
    })

  private def searchStringWithCharRest[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      rest: List[StrPart],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      capture: Boolean,
      onMatch: Option[F[BoolExpr[A]]],
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] = {
    val restBind = if (capture) nextBind + 1 else nextBind

    for {
      runMut <- ctx.newMut
      resMut <- ctx.newMut
      currentMut <- ctx.newMut
      loopRes <- ctx.newConst
      restCheck <- matchStringParts(
        currentMut,
        rest,
        bindTargets,
        restBind,
        ctx,
        onMatch
      )
      prefixUpdates <- captureBefore(
        capture,
        bindTargets,
        nextBind,
        arg,
        currentMut,
        None,
        ctx
      )
    } yield {
      // A continuation can read this glob's capture, so set it before
      // checking the rest; without one, set it only on the match.
      val (check, hitUpdates) =
        if (onMatch.isEmpty) (restCheck, prefixUpdates)
        else
          (
            prefixUpdates.foldRight(restCheck) { case ((m, e), c) =>
              SetMut(m, e) && c
            },
            Nil
          )
      val onEmpty = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
      val onHit =
        setAll(
          (runMut, FalseExpr) :: (resMut, TrueExpr) :: hitUpdates,
          UnitExpr
        )

      val effect =
        If(
          Compare.literal(currentMut, CompareRel.Eq, emptyStringLit),
          onEmpty,
          If(check, onHit, advanceCurrentByOneChar(ctx.from, currentMut))
        )
      val initSets =
        (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
      val searchLoop =
        setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

      LetMutBool(
        runMut :: resMut :: currentMut :: Nil,
        LetBool(Left(loopRes), searchLoop, isTrueExpr(resMut))
      )
    }
  }

  private def searchStringWithLiteralRest[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      expect: String,
      tail2: List[StrPart],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      capture: Boolean,
      onMatch: Option[F[BoolExpr[A]]],
      ctx: Ctx[F, A]
  ): F[BoolExpr[A]] = {
    if (!capture && (tail2 == (StrPart.WildStr :: Nil))) {
      // no part here binds, so where `expect` is found can't change
      // what the continuation sees
      withCheap(
        call2(ctx.from, PredefNames.partition_String, arg, Literal(Lit.Str(expect))),
        ctx.newConst
      ) { part =>
        onMatch.getOrElse(Monad[F].pure(TrueConst)).map(ctx.optionIsSome(part) && _)
      }
    } else {
    val restBind = if (capture) nextBind + 1 else nextBind

    for {
      runMut <- ctx.newMut
      resMut <- ctx.newMut
      currentMut <- ctx.newMut
      loopRes <- ctx.newConst
      partTmp <- ctx.newConst
      tupleTmp <- ctx.newConst
      left = ctx.getFromTuple2(tupleTmp, 0)
      right = ctx.getFromTuple2(tupleTmp, 1)
      restCheck <- matchStringParts(
        right,
        tail2,
        bindTargets,
        restBind,
        ctx,
        onMatch
      )
      prefixUpdates <- captureBefore(
        capture,
        bindTargets,
        nextBind,
        arg,
        currentMut,
        Some(left),
        ctx
      )
      currentAdvance <- advancePastCandidate(currentMut, expect, left, right, ctx)
    } yield {
      // as in searchStringWithCharRest: a continuation can read this
      // glob's capture
      val (check, hitUpdates) =
        if (onMatch.isEmpty) (restCheck, prefixUpdates)
        else
          (
            prefixUpdates.foldRight(restCheck) { case ((m, e), c) =>
              SetMut(m, e) && c
            },
            Nil
          )
      val onNoCandidate = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
      val onCandidateMiss = setAll((currentMut, currentAdvance) :: Nil, UnitExpr)
      val onCandidateHit =
        setAll(
          (runMut, FalseExpr) :: (resMut, TrueExpr) :: hitUpdates,
          UnitExpr
        )
      val onSome = {
        val body = If(check, onCandidateHit, onCandidateMiss)
        Let(Left(tupleTmp), ctx.optionGetSome(partTmp), body)
      }
      val partCall =
        call2(ctx.from, PredefNames.partition_String, currentMut, Literal(Lit.Str(expect)))
      val stepExpr =
        Let(
          Left(partTmp),
          partCall,
          If(ctx.optionIsSome(partTmp), onSome, onNoCandidate)
        )
      val onEmpty = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
      val effect =
        If(
          Compare.literal(currentMut, CompareRel.Eq, emptyStringLit),
          onEmpty,
          stepExpr
        )
      val initSets =
        (runMut, TrueExpr) :: (resMut, FalseExpr) :: (currentMut, arg) :: Nil
      val searchLoop =
        setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))

      LetMutBool(
        runMut :: resMut :: currentMut :: Nil,
        LetBool(Left(loopRes), searchLoop, isTrueExpr(resMut))
      )
    }
    }
  }

  // Whether `arg` matches `parts`. Every search loop here moves on to its
  // next candidate when the rest of the pattern misses, so with `onMatch`
  // this is true for the first decomposition, left-biased, whose captures
  // make `onMatch` true, and those are the captures it leaves set.
  // `onMatch` runs at the end of the pattern, with every capture set.
  private def matchStringParts[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      parts: List[StrPart],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      ctx: Ctx[F, A],
      onMatch: Option[F[BoolExpr[A]]]
  ): F[BoolExpr[A]] =
    Defer[F].defer(parts match {
      case Nil =>
        val atEnd = Compare.literal(arg, CompareRel.Eq, emptyStringLit)
        onMatch match {
          case None    => Monad[F].pure(atEnd)
          case Some(k) => k.map(atEnd && _)
        }
      case StrPart.LitStr(expect) :: tail =>
        withPrefixRest(arg, expect, ctx) { right =>
          matchStringParts(right, tail, bindTargets, nextBind, ctx, onMatch)
        }
      case (charPart: StrPart.CharPart) :: tail =>
        val nextBindIdx =
          if (charPart.capture) nextBind + 1 else nextBind
        if (!charPart.capture && ctx.mustMatch) {
          withCheap(
            call1(ctx.from, PredefNames.tail_or_empty_String, arg),
            ctx.newConst
          ) { rest =>
            matchStringParts(rest, tail, bindTargets, nextBindIdx, ctx, onMatch)
          }
        } else {
          withSomeTuple2(call1(ctx.from, PredefNames.uncons_String, arg), ctx) {
            (head, rest) =>
              matchStringParts(rest, tail, bindTargets, nextBindIdx, ctx, onMatch).map {
                next =>
                  if (charPart.capture)
                    SetMut(bindAt(bindTargets, nextBind), head) && next
                  else next
              }
          }
        }
      case (glob: StrPart.Glob) :: tail =>
        tail match {
          case Nil =>
            val bindRest: BoolExpr[A] =
              if (glob.capture) SetMut(bindAt(bindTargets, nextBind), arg)
              else TrueConst
            onMatch match {
              case None    => Monad[F].pure(bindRest)
              case Some(k) => k.map(bindRest && _)
            }
          case (_: StrPart.CharPart) :: _ =>
            searchStringWithCharRest(
              arg,
              tail,
              bindTargets,
              nextBind,
              glob.capture,
              onMatch,
              ctx
            )
          case StrPart.LitStr(expect) :: tail2 =>
            searchStringWithLiteralRest(
              arg,
              expect,
              tail2,
              bindTargets,
              nextBind,
              glob.capture,
              onMatch,
              ctx
            )
          case (_: StrPart.Glob) :: _ =>
            // $COVERAGE-OFF$
            throw new IllegalStateException(
              s"invariant violation, adjacent string globs: $parts"
            )
          // $COVERAGE-ON$
        }
    })

  // Spike scope: literal runs with arbitrary captures, plus a guarded split.
  // Keep the original path for character runs and nested backtracking.
  private def cursorSearch[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      parts: List[StrPart],
      targets: IndexedSeq[LocalAnonMut],
      firstBind: Int,
      onMatch: Option[F[BoolExpr[A]]],
      ctx: Ctx[F, A]
  ): Option[F[BoolExpr[A]]] = {
    import StringCursor.Op
    val zero = LitInt64(0L)
    val pure = Monad[F]
    def checked(call: App[A])(next: LocalAnon => F[BoolExpr[A]]): F[BoolExpr[A]] =
      ctx.newConst.flatMap { pos =>
        val hit = Compare(BuiltinCompareDomain.Int64Domain, pos, CompareRel.Gte, zero)
        next(pos).map(body => LetBool(Left(pos), call, hit && body))
      }

    def commit(writes: List[SetMut[A]]): BoolExpr[A] =
      writes.foldLeft(TrueConst: BoolExpr[A])((rest, set) => set && rest)

    def scan(
        tail: List[StringSearchSegment],
        end: Option[StrPart.Glob],
        start: CheapExpr[A],
        idx: Int,
        writes: List[SetMut[A]],
        limit: Option[LocalAnon]
    ): F[BoolExpr[A]] = Defer[F].defer {
      tail match {
        case Nil =>
          val all = if (end.exists(_.capture)) {
            val slice = limit match {
              case None => Op.Tail.call(ctx.from, arg, start)
              case Some(stop) => Op.Slice.call(ctx.from, arg, start, stop)
            }
            SetMut(bindAt(targets, idx), slice) :: writes
          } else writes
          pure.pure(commit(all))
        case run :: rest =>
          val lit = run.items.head match {
            case StrPart.LitStr(s) => Literal(Lit.Str(s))
            case _ => sys.error("expected a literal run")
          }
          val find = limit match {
            case None => Op.Find.call(ctx.from, arg, start, lit)
            case Some(stop) => Op.FindBefore.call(ctx.from, arg, start, stop, lit)
          }
          checked(find) { pos =>
            val capture = run.glob.capture
            val updated = if (capture)
              SetMut(bindAt(targets, idx), Op.Slice.call(ctx.from, arg, start, pos)) :: writes
            else writes
            if (rest.isEmpty && !end.exists(_.capture)) pure.pure(commit(updated))
            else withCheap(Op.After.call(ctx.from, pos, lit), ctx.newConst) { from =>
              scan(rest, end, from, if (capture) idx + 1 else idx, updated, limit)
            }
          }
      }
    }

    (parts, onMatch) match {
      case ((left: StrPart.Glob) :: StrPart.LitStr(delim) :: (right: StrPart.Glob) :: Nil, Some(guard))
          if delim.nonEmpty && (left.capture || right.capture) =>
        val lit = Literal(Lit.Str(delim))
        Some(for {
          from <- ctx.newMut
          run <- ctx.newMut
          result <- ctx.newMut
          tmp <- ctx.newConst
          test <- checked(Op.Find.call(ctx.from, arg, from, lit)) { pos =>
            withCheap(Op.After.call(ctx.from, pos, lit), ctx.newConst) { next =>
              guard.map { g =>
                val rhs = if (right.capture)
                  SetMut(bindAt(targets, firstBind + (if (left.capture) 1 else 0)),
                    Op.Tail.call(ctx.from, arg, next)) && g
                else g
                val attempt = if (left.capture)
                  SetMut(bindAt(targets, firstBind), Op.Slice.call(ctx.from, arg, zero, pos)) && rhs
                else rhs
                // Record the next start before trying the guard. Rejected
                // splits resume one code point after the start, even for "aa".
                SetMut(run, TrueExpr) && SetMut(from, Op.Next.call(ctx.from, arg, pos)) && attempt
              }
            }
          }
        } yield {
          val found = setAll(List((result, TrueExpr), (run, FalseExpr)), UnitExpr)
          val step = setAll(List((run, FalseExpr)), If(test, found, UnitExpr))
          val start = Op.After.call(ctx.from, zero, Literal(emptyStringLit))
          val init = setAll(List((from, start), (run, TrueExpr), (result, FalseExpr)),
            WhileExpr(isTrueExpr(run), step, result))
          LetMutBool(List(from, run, result), LetBool(Left(tmp), init, isTrueExpr(tmp)))
        })
      case (_, None) if parts.forall {
          case _: StrPart.CharPart => false
          case _ => true
        } =>
        val (prefix, tail) = parts match {
          case StrPart.LitStr(s) :: tail => (Some(s), tail)
          case _ => (None, parts)
        }
        val plan = buildStringSearchPlan(tail)
        def remainder(start: CheapExpr[A]): F[BoolExpr[A]] =
          plan.map(_.runs) match {
            case Some((runs, Some(last))) =>
              // The final run has a unique position. Bound every earlier
              // search by its start, so two runs cannot overlap.
              last.items.head match {
                case StrPart.LitStr(lit) =>
                  checked(Op.Ends.call(ctx.from, arg, start, Literal(Lit.Str(lit)))) { stop =>
                    scan(runs, Some(last.glob), start, firstBind, Nil, Some(stop))
                  }
                case _ => sys.error("expected a terminal literal")
              }
            case Some((runs, None)) =>
              scan(runs, plan.flatMap(_.trailingGlob), start, firstBind, Nil, None)
            case None => scan(Nil, tail.collectFirst { case g: StrPart.Glob => g }, start, firstBind, Nil, None)
          }
        tail match {
          case (_: StrPart.Glob) :: _ =>
            Some(prefix match {
              case Some(s) =>
                checked(Op.Prefix.call(ctx.from, arg, zero, Literal(Lit.Str(s))))(remainder)
              case None => remainder(zero)
            })
          case _ => None
        }
      case _ => None
    }
  }

  def apply[F[_]: Monad: Defer, A](
      arg: CheapExpr[A],
      parts: List[StrPart],
      bindTargets: IndexedSeq[LocalAnonMut],
      nextBind: Int,
      mustMatch: Boolean,
      onMatch: Option[F[BoolExpr[A]]],
      makeAnon: F[Long],
      from: A,
      variantOf: (PackageName, Constructor) => Option[DataRepr]
  ): F[BoolExpr[A]] = {
    val compactPat = StrPart.compact(parts, preserveSplits = onMatch.isDefined)
    val captureCount =
      compactPat.count {
        case StrPart.IndexStr | StrPart.IndexChar => true
        case _                                    => false
      }

    if (captureCount + nextBind != bindTargets.length) {
      // $COVERAGE-OFF$
      throw new IllegalStateException(
        s"string capture count mismatch: parts=$compactPat captures=$captureCount binds=${bindTargets.length}, nextBind=$nextBind"
      )
      // $COVERAGE-ON$
    }

    val ctx = Ctx(
      from = from,
      mustMatch = mustMatch,
      optionSomeData = optionSomeData(variantOf),
      tuple2Arity = tuple2Arity(variantOf),
      newMut = makeAnon.map(LocalAnonMut(_)),
      newConst = makeAnon.map(LocalAnon(_))
    )
    val spike =
      if (StringCursor.enabled)
        cursorSearch(arg, compactPat, bindTargets, nextBind, onMatch, ctx)
      else None
    spike.getOrElse(onMatch match {
      case None =>
        buildStringSearchPlan(compactPat).filter(_.segments.tail.nonEmpty) match {
          case Some(plan) =>
            compileStringSearchPlan(arg, plan, bindTargets, nextBind, ctx)
          case None       =>
            matchStringParts(arg, compactPat, bindTargets, nextBind, ctx, None)
        }
      case Some(_) =>
        // The search plan stops a segment's search at the first candidate
        // the rest of the plan matches, which is only right when nothing
        // reads the captures. matchStringParts backtracks into every glob.
        matchStringParts(arg, compactPat, bindTargets, nextBind, ctx, onMatch)
    })
  }
}
