package dev.bosatsu.matchless

import Always.setAll
import ApplyArgs.applyArgs
import BuiltinCompareDomain.cmpBuiltinArgs
import CompareRel.{comparisonObservation, comparisonTrueVariants}
import Expr.{FalseExpr, TrueExpr, UnitExpr, always, boolFamArities, isTrueExpr}
import PatternCombinations.{product, stopAt}
import cats.{Defer, Monad, Order}
import cats.data.{Chain, NonEmptyList, OptionT, WriterT}
import dev.bosatsu.Identifier.{Bindable, Constructor}
import dev.bosatsu.pattern.StrPart
import dev.bosatsu.rankn.{DataRepr, Type}
import dev.bosatsu.{Identifier, Lit, PackageName, Pattern, PredefNames}

import cats.implicits._

private[matchless] object PatternCompiler {
  private val SwitchVariantMinCases: Int = 4
  private val LiteralTreeMinCases: Int = 4

  // Passes `arg` to `fn` if it is a cheap expression that `keepCheap`
  // accepts, else binds it to an anonymous local and passes that.
  private inline def maybeMemoWith[F[_]: Monad, A, R](
      arg: Expr[A],
      tmp: F[Long],
      inline keepCheap: CheapExpr[A] => Boolean
  )(
      inline fn: CheapExpr[A] => F[R]
  )(
      inline bind: (LocalAnon, Expr[A], R) => R
  ): F[R] =
    arg match {
      case c: CheapExpr[A] if keepCheap(c) => fn(c)
      case _                               =>
        for {
          nm <- tmp
          bound = LocalAnon(nm)
          res <- fn(bound)
        } yield bind(bound, arg, res)
    }

  private inline def maybeMemo[F[_]: Monad, A](
      arg: Expr[A],
      tmp: F[Long],
      inline keepCheap: CheapExpr[A] => Boolean
  )(inline fn: CheapExpr[A] => F[Expr[A]]): F[Expr[A]] =
    maybeMemoWith(arg, tmp, keepCheap)(fn) { (bound, inExpr, inBody) =>
      Let(bound, inExpr, inBody)
    }

  private val empty = (PackageName.PredefName, PredefNames.EmptyList)
  private val cons = (PackageName.PredefName, PredefNames.NonEmptyList)

  private def reverseFn[A](from: A) =
    Global[A](from, PackageName.PredefName, PredefNames.reverse)
}

final private[matchless] class PatternCompiler[F[_]: Monad: Defer, B: Order](
    from: B,
    variantOf: (PackageName, Constructor) => Option[DataRepr],
    makeAnon: F[Long]
) {
  import PatternCompiler._

  private type UnionMatch =
    NonEmptyList[(List[LocalAnonMut], BoolExpr[B], List[(Bindable, Expr[B])])]
  private type CandidateGuard = List[(Bindable, Expr[B])] => F[BoolExpr[B]]
  type Pat = Pattern[ResolvedCons, Type]

  def representation(pack: PackageName, name: Constructor): DataRepr =
    variantOf(pack, name).getOrElse {
      // $COVERAGE-OFF$
      throw new IllegalStateException(
        s"could not find $name in global data types"
      )
      // $COVERAGE-ON$
    }

  // A newtype has no runtime constructor. Erase its pattern before
  // selecting a match strategy, including inside other patterns.
  def resolvePattern(p: Pattern[(PackageName, Constructor), Type]): Pat =
    p.mapStruct[ResolvedCons] { case ((pack, name), params) =>
      representation(pack, name) match {
        case DataRepr.NewType =>
          params match {
            case inner :: Nil => inner
            // $COVERAGE-OFF$
            case _ =>
              throw new IllegalStateException(
                s"$name should have 1 param, found: ${params.length}"
              )
            // $COVERAGE-ON$
          }
        // $COVERAGE-OFF$
        case DataRepr.ZeroNat if params.nonEmpty =>
          throw new IllegalStateException(
            s"ZeroNat should have 0 params, found: ${params.length}"
          )
        case DataRepr.SuccNat if params.lengthCompare(1) != 0 =>
          throw new IllegalStateException(
            s"SuccNat should have 1 param, found: ${params.length}"
          )
        // $COVERAGE-ON$
        case repr: (DataRepr.Struct | DataRepr.Enum | DataRepr.Nat) =>
          Pattern.PositionalStruct(ResolvedCons(pack, name, repr), params)
      }
    }

  private def listCons(name: (PackageName, Constructor)): ResolvedCons =
    representation(name._1, name._2) match {
      case repr: DataRepr.Enum => ResolvedCons(name._1, name._2, repr)
      // $COVERAGE-OFF$
      case other =>
        throw new IllegalStateException(
          s"expected a List variant, found: $other"
        )
      // $COVERAGE-ON$
    }

  private lazy val emptyListCons: ResolvedCons = listCons(empty)
  private lazy val nonEmptyListCons: ResolvedCons = listCons(cons)

  private val wildMatch: UnionMatch = NonEmptyList((Nil, TrueConst, Nil), Nil)
  private def isWildMatch(um: UnionMatch): Boolean =
    um match {
      case NonEmptyList((Nil, TrueConst, Nil), Nil) => true
      case _                                        => false
    }

  private def retainReferencedBinds(
      in: Expr[B],
      binds: List[(Bindable, Expr[B])]
  ): List[(Bindable, Expr[B])] =
    binds.filter { case (bindable, _) =>
      Expr.referencesBindable(in, bindable)
    }

  private def applyCandidateGuard(
      cond: BoolExpr[B],
      binds: List[(Bindable, Expr[B])],
      candidateGuard: CandidateGuard
  ): F[BoolExpr[B]] =
    candidateGuard(binds).map(cond && _)

  private def applyCandidateGuardToUnionMatch(
      um: UnionMatch,
      candidateGuard: Option[CandidateGuard]
  ): F[UnionMatch] =
    candidateGuard match {
      case Some(guardFn) =>
        um.traverse { case (preLets, cond, binds) =>
          applyCandidateGuard(cond, binds, guardFn).map { guardedCond =>
            (preLets, guardedCond, binds)
          }
        }
      case None =>
        Monad[F].pure(um)
    }

  private def memoizeBinaryExpr(
      left: Expr[B],
      right: Expr[B]
  )(
      build: (CheapExpr[B], CheapExpr[B]) => Expr[B]
  ): F[Expr[B]] =
    // Binding the right operand first can move a mutable read past a write.
    maybeMemoWith(
      left,
      makeAnon,
      c => Expr.isStable(c) || !Expr.hasSideEffect(right)
    ) { leftCheap =>
      maybeMemoWith(right, makeAnon, _ => true) { rightCheap =>
        Monad[F].pure(build(leftCheap, rightCheap))
      } { (rightTmp, rightExpr, body) =>
        Let(rightTmp, rightExpr, body)
      }
    } { (leftTmp, leftExpr, body) =>
      Let(leftTmp, leftExpr, body)
    }

  def lowerBooleanCompare(
      domain: BuiltinCompareDomain,
      left: Expr[B],
      rel: CompareRel,
      right: Expr[B]
  ): F[Expr[B]] =
    memoizeBinaryExpr(left, right) { (leftCheap, rightCheap) =>
      If(Compare(domain, leftCheap, rel, rightCheap), TrueExpr, FalseExpr)
    }

  private def lowerConstantBool(value: Boolean): F[Expr[B]] =
    Monad[F].pure(if (value) TrueExpr else FalseExpr)

  private val comparisonFamArities = 0 :: 0 :: 0 :: Nil

  private def comparisonObservationFor(
      selector: CheapExpr[B],
      expr: Expr[B]
  ): Option[Either[Boolean, CompareRel]] =
    collectTrueVariants(
      expr,
      comparisonTrueVariants,
      (selector, None, comparisonFamArities)
    ).map(comparisonObservation)

  def maybeLowerComparisonObservationLet(
      arg: Either[LocalAnon, Bindable],
      value: Expr[B],
      in: Expr[B]
  ): Option[F[Expr[B]]] = {
    val selector: CheapExpr[B] =
      arg match {
        case Left(localAnon) => localAnon
        case Right(name)     => Local(name)
      }

    for {
      (domain, left, right) <- cmpBuiltinArgs(value)
      observation <- comparisonObservationFor(selector, in)
    } yield {
      observation match {
        case Left(boolValue) =>
          lowerConstantBool(boolValue)
        case Right(rel) =>
          lowerBooleanCompare(domain, left, rel, right)
      }
    }
  }

  /*
   * A simple pattern is either:
   * 1. one that has no binding what-so-ever
   * 2. a total binding to a given name
   * 3. or we return None indicating not one of these
   */
  private def maybeSimple(
      p: Pat
  ): Option[Either[Bindable, Unit]] =
    p match {
      case Pattern.WildCard   => Some(Right(()))
      case Pattern.Literal(_) =>
        // Literals are never total
        None
      case Pattern.Var(v)      => Some(Left(v))
      case Pattern.Named(v, p) =>
        maybeSimple(p) match {
          case Some(Right(_)) => Some(Left(v))
          case _              => None
        }
      case Pattern.StrPat(s) =>
        s match {
          case NonEmptyList(Pattern.StrPart.WildStr, Nil)     => Some(Right(()))
          case NonEmptyList(Pattern.StrPart.NamedStr(n), Nil) => Some(Left(n))
          case _                                              => None
        }
      case Pattern.ListPat(l) =>
        l match {
          case Pattern.ListPart.WildList :: Nil     => Some(Right(()))
          case Pattern.ListPart.NamedList(n) :: Nil => Some(Left(n))
          case _                                    => None
        }
      case Pattern.Annotation(p, _)         => maybeSimple(p)
      case Pattern.PositionalStruct(rc, ps) =>
        // Only branch-free structs with no inner names are simple
        rc.repr match {
          case DataRepr.Struct(_) =>
            ps.traverse(maybeSimple).flatMap { inners =>
              if (inners.forall(_ == Right(()))) Some(Right(()))
              else None
            }
          case _ => None
        }
      case Pattern.Union(h, t) =>
        (h :: t.toList).traverse(maybeSimple).flatMap { inners =>
          if (inners.forall(_ == Right(()))) Some(Right(()))
          else None
        }
    }

  private case class ListSearchSegment(
      glob: Pattern.ListPart.Glob,
      items: NonEmptyList[Pat]
  )

  private case class ListSearchPlan(
      segments: NonEmptyList[ListSearchSegment],
      trailingGlob: Option[Pattern.ListPart.Glob]
  )

  private case class SearchLoopState(runMut: LocalAnonMut, resMut: LocalAnonMut)

  // This is only called from the sole caller below after both
  // exactMiddleItems(right) and exactTrailingItems(right) fail.
  // That means right contains at least one interior glob, which rules out
  // one-segment shapes like [items..., trailingGlob]. So the resulting plan
  // always has at least two exact segments.
  private def buildListSearchPlan(
      glob: Pattern.ListPart.Glob,
      right: NonEmptyList[Pattern.ListPart[Pat]]
  ): ListSearchPlan = {
    var currentGlob: Pattern.ListPart.Glob = glob
    var currentItemsRev: List[Pat] = Nil
    var segmentsRev: List[ListSearchSegment] = Nil

    right.toList.foreach {
      case Pattern.ListPart.Item(p) =>
        currentItemsRev = p :: currentItemsRev
      case nextGlob: Pattern.ListPart.Glob =>
        val currentItems =
          NonEmptyList.fromList(currentItemsRev.reverse).getOrElse {
            throw new IllegalStateException(
              s"expected exact items before trailing glob in list search pattern: $right"
            )
          }
        segmentsRev =
          ListSearchSegment(currentGlob, currentItems) :: segmentsRev
        currentGlob = nextGlob
        currentItemsRev = Nil
    }

    val trailingGlob =
      NonEmptyList.fromList(currentItemsRev.reverse) match {
        case Some(lastItems) =>
          segmentsRev = ListSearchSegment(currentGlob, lastItems) :: segmentsRev
          None
        case None =>
          Some(currentGlob)
      }

    ListSearchPlan(
      NonEmptyList.fromListUnsafe(segmentsRev.reverse),
      trailingGlob
    )
  }

  private def exactTrailingItems(
      right: NonEmptyList[Pattern.ListPart[Pat]]
  ): Option[NonEmptyList[Pat]] =
    right.traverse {
      case Pattern.ListPart.Item(p) => Some(p)
      case _: Pattern.ListPart.Glob => None
    }

  private def exactMiddleItems(
      right: NonEmptyList[Pattern.ListPart[Pat]]
  ): Option[
    (
        NonEmptyList[Pat],
        Pattern.ListPart.Glob
    )
  ] =
    right.toList match {
      case init :+ (glob: Pattern.ListPart.Glob) =>
        init
          .traverse {
            case Pattern.ListPart.Item(p) => Some(p)
            case _: Pattern.ListPart.Glob => None
          }
          .flatMap { items =>
            NonEmptyList.fromList(items).map((_, glob))
          }
      case _ =>
        None
    }

  private def prepareLeftGlob(
      glob: Pattern.ListPart.Glob
  ): F[Option[(LocalAnonMut, Bindable)]] =
    glob match {
      case Pattern.ListPart.WildList =>
        Monad[F].pure(None)
      case Pattern.ListPart.NamedList(ln) =>
        makeAnon.map(nm => Some((LocalAnonMut(nm), ln)))
    }

  private def advanceListBy(
      lead: LocalAnonMut,
      ok: LocalAnonMut,
      steps: Int,
      onSuccess: Expr[B]
  ): Expr[B] =
    if (steps <= 0) onSuccess
    else {
      val next = advanceListBy(lead, ok, steps - 1, onSuccess)
      If(
        ListExpr.notNil(lead),
        setAll((lead, ListExpr.tail(lead)) :: Nil, next),
        setAll((ok, FalseExpr) :: Nil, UnitExpr)
      )
    }

  // Position lag at the unique suffix start for a fixed-width trailing
  // pattern. This avoids re-checking the exact suffix at every tail.
  private def positionTrailingExactItems(
      lag: LocalAnonMut,
      lead: LocalAnonMut,
      ok: LocalAnonMut,
      init: CheapExpr[B],
      suffixLen: Int,
      leftAcc: Option[LocalAnonMut]
  ): F[BoolExpr[B]] =
    makeAnon.map { loopResNm =>
      val loopRes = LocalAnon(loopResNm)
      val initSets =
        (lag, init) ::
          (lead, init) ::
          (ok, TrueExpr) ::
          leftAcc.toList.map { left =>
            (left, ListExpr.Nil)
          }
      val shiftUpdates =
        leftAcc.toList.map { left =>
          (left, ListExpr.cons(ListExpr.head(lag), left))
        } ::: (
          (lead, ListExpr.tail(lead)) ::
            (lag, ListExpr.tail(lag)) ::
            Nil
        )
      val shiftLoop =
        WhileExpr(
          ListExpr.notNil(lead),
          setAll(shiftUpdates, UnitExpr),
          ok
        )
      val positioned =
        setAll(
          initSets,
          advanceListBy(lead, ok, suffixLen, shiftLoop)
        )

      LetBool(Left(loopRes), positioned, isTrueExpr(ok))
    }

  private def matchFixedListWindowItems(
      itemMuts: NonEmptyList[LocalAnonMut],
      exactItems: NonEmptyList[Pat]
  ): F[UnionMatch] =
    itemMuts
      .zip(exactItems)
      .traverse { case (itemMut, pat) =>
        doesMatch(ListExpr.head(itemMut), pat, false, None, None)
      }
      .map { matchLists =>
        product(matchLists) { case ((l1, o1, b1), (l2, o2, b2)) =>
          (l1 ::: l2, o1 && o2, b1 ::: b2)
        }
      }

  private def initializeFixedListWindow(
      init: CheapExpr[B],
      itemMuts: List[LocalAnonMut],
      leadMut: LocalAnonMut,
      runMut: LocalAnonMut,
      leftAcc: Option[LocalAnonMut],
      onFailure: Expr[B],
      onSuccess: Expr[B]
  ): Expr[B] = {
    def assignWindow(
        current: CheapExpr[B],
        remaining: List[LocalAnonMut]
    ): Expr[B] =
      remaining match {
        case Nil =>
          setAll((leadMut, current) :: Nil, onSuccess)
        case itemMut :: tail =>
          If(
            ListExpr.notNil(current),
            setAll(
              (itemMut, current) :: Nil,
              assignWindow(ListExpr.tail(current), tail)
            ),
            setAll((runMut, FalseExpr) :: Nil, onFailure)
          )
      }

    val initSets =
      (runMut, TrueExpr) ::
        leftAcc.toList.map { left =>
          (left, ListExpr.Nil)
        }

    setAll(initSets, assignWindow(init, itemMuts))
  }

  private def shiftFixedListWindow(
      itemMuts: NonEmptyList[LocalAnonMut],
      leadMut: LocalAnonMut,
      leftAcc: Option[LocalAnonMut]
  ): Expr[B] = {
    val window = itemMuts.toList
    val lastMut = window.last
    val shiftItems =
      window.zip(window.drop(1)).map { case (current, next) =>
        (current, next: Expr[B])
      }
    val shiftUpdates =
      leftAcc.toList.map { left =>
        (left, ListExpr.cons(ListExpr.head(itemMuts.head), left))
      } ::: shiftItems ::: (
        (lastMut, leadMut: Expr[B]) ::
          (leadMut, ListExpr.tail(leadMut)) ::
          Nil
      )

    setAll(shiftUpdates, UnitExpr)
  }

  private def matchedExpr(state: SearchLoopState): Expr[B] =
    setAll(
      (state.runMut, FalseExpr) ::
        (state.resMut, TrueExpr) ::
        Nil,
      UnitExpr
    )

  private def stopFailExpr(state: SearchLoopState): Expr[B] =
    setAll((state.runMut, FalseExpr) :: Nil, UnitExpr)

  private def continueExpr(
      state: SearchLoopState,
      itemMuts: NonEmptyList[LocalAnonMut],
      leadMut: LocalAnonMut,
      leftAcc: Option[LocalAnonMut]
  ): Expr[B] =
    If(
      ListExpr.notNil(leadMut),
      shiftFixedListWindow(itemMuts, leadMut, leftAcc),
      stopFailExpr(state)
    )

  private def searchFixedListWindow(
      arg: CheapExpr[B],
      itemMuts: NonEmptyList[LocalAnonMut],
      leadMut: LocalAnonMut,
      check: BoolExpr[B],
      leftAcc: Option[LocalAnonMut]
  ): F[BoolExpr[B]] =
    (
      makeAnon.map(LocalAnonMut(_)),
      makeAnon.map(LocalAnonMut(_)),
      makeAnon.map(LocalAnon(_))
    ).mapN { (runMut, resMut, loopRes) =>
      val onNoCandidate = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
      val onMatch =
        setAll(
          (runMut, FalseExpr) ::
            (resMut, TrueExpr) ::
            Nil,
          UnitExpr
        )
      val onMiss =
        If(
          ListExpr.notNil(leadMut),
          shiftFixedListWindow(itemMuts, leadMut, leftAcc),
          onNoCandidate
        )
      val effect = If(check, onMatch, onMiss)
      val searchLoop =
        initializeFixedListWindow(
          arg,
          itemMuts.toList,
          leadMut,
          runMut,
          leftAcc,
          resMut,
          WhileExpr(isTrueExpr(runMut), effect, resMut)
        )
      val initSets =
        (resMut, FalseExpr) :: Nil

      LetMutBool(
        runMut :: resMut :: Nil,
        LetBool(
          Left(loopRes),
          setAll(initSets, searchLoop),
          isTrueExpr(loopRes)
        )
      )
    }

  private def searchFixedListWindowEarlyStop(
      arg: CheapExpr[B],
      itemMuts: NonEmptyList[LocalAnonMut],
      leadMut: LocalAnonMut,
      exactCheck: BoolExpr[B],
      pureCheck: BoolExpr[B],
      leftAcc: Option[LocalAnonMut]
  ): F[BoolExpr[B]] =
    (
      makeAnon.map(LocalAnonMut(_)),
      makeAnon.map(LocalAnonMut(_)),
      makeAnon.map(LocalAnon(_))
    ).mapN { (runMut, resMut, loopRes) =>
      val state = SearchLoopState(runMut, resMut)
      val effect =
        If(
          exactCheck,
          // the rest starts with a glob, so if it misses here it misses
          // at every later position too
          If(pureCheck, matchedExpr(state), stopFailExpr(state)),
          continueExpr(state, itemMuts, leadMut, leftAcc)
        )
      val searchLoop =
        initializeFixedListWindow(
          arg,
          itemMuts.toList,
          leadMut,
          runMut,
          leftAcc,
          resMut,
          WhileExpr(isTrueExpr(runMut), effect, resMut)
        )
      val initSets =
        (resMut, FalseExpr) :: Nil

      LetMutBool(
        runMut :: resMut :: Nil,
        LetBool(
          Left(loopRes),
          setAll(initSets, searchLoop),
          isTrueExpr(loopRes)
        )
      )
    }

  private def exactMiddleListSearch(
      arg: CheapExpr[B],
      leftGlob: Pattern.ListPart.Glob,
      middleItems: NonEmptyList[Pat],
      rightGlob: Pattern.ListPart.Glob,
      onMatch: Option[CandidateGuard]
  ): F[UnionMatch] = {
    val leftF = prepareLeftGlob(leftGlob)
    (
      leftF,
      middleItems.traverse(_ => makeAnon.map(LocalAnonMut(_))),
      makeAnon.map(LocalAnonMut(_))
    ).tupled.flatMap { case (optAnonLeft, itemMuts, leadMut) =>
      matchFixedListWindowItems(itemMuts, middleItems)
        .flatMap { cases =>
          cases.traverse { case (preLet, expr, binds) =>
            val letTail =
              optAnonLeft
                .map(_._1)
                .toList ::: (leadMut :: itemMuts.toList) ::: preLet
            val leftBind =
              optAnonLeft.map { case (anonLeft, ln) =>
                (
                  ln,
                  applyArgs(
                    reverseFn(from),
                    NonEmptyList.one(anonLeft)
                  )
                )
              }
            val rightBind =
              rightGlob match {
                case Pattern.ListPart.WildList =>
                  Nil
                case Pattern.ListPart.NamedList(ln) =>
                  (ln, leadMut: Expr[B]) :: Nil
              }
            val allBinds = leftBind.toList ::: binds ::: rightBind

            // the window is checked at each position in turn, so a
            // continuation that fails moves the window on
            onMatch
              .fold(Monad[F].pure(expr))(_(allBinds).map(expr && _))
              .flatMap { check =>
                searchFixedListWindow(
                  arg,
                  itemMuts,
                  leadMut,
                  check,
                  optAnonLeft.map(_._1)
                ).map { search =>
                  (letTail, search, allBinds)
                }
              }
          }
        }
    }
  }

  private def exactTrailingListSearch(
      arg: CheapExpr[B],
      glob: Pattern.ListPart.Glob,
      exactItems: NonEmptyList[Pat]
  ): F[UnionMatch] = {
    val exactPat =
      Pattern.ListPat(exactItems.toList.map(Pattern.ListPart.Item(_)))
    val leftF = prepareLeftGlob(glob)
    val anon = makeAnon.map(LocalAnonMut(_))

    for {
      optAnonLeft <- leftF
      lagMut <- anon
      leadMut <- anon
      okMut <- anon
      positioned <- positionTrailingExactItems(
        lagMut,
        leadMut,
        okMut,
        arg,
        exactItems.length,
        optAnonLeft.map(_._1)
      )
      cases <- doesMatch(lagMut, exactPat, false, None, None)
    } yield {
      cases.map { case (preLet, expr, binds) =>
        val searchLets =
          optAnonLeft.map(_._1).toList ::: (okMut :: leadMut :: lagMut :: Nil)
        val letTail = searchLets ::: preLet
        val resBind =
          optAnonLeft match {
            case Some((anonLeft, ln)) =>
              val revList =
                applyArgs(
                  reverseFn(from),
                  NonEmptyList.one(anonLeft)
                )
              (ln, revList) :: binds
            case None =>
              binds
          }

        (letTail, positioned && expr, resBind)
      }
    }
  }

  private def compileLastListSearchSegment(
      arg: CheapExpr[B],
      segment: ListSearchSegment,
      trailingGlob: Option[Pattern.ListPart.Glob]
  ): F[UnionMatch] =
    trailingGlob match {
      case Some(rightGlob) =>
        exactMiddleListSearch(
          arg,
          segment.glob,
          segment.items,
          rightGlob,
          None
        )
      case None =>
        exactTrailingListSearch(arg, segment.glob, segment.items)
    }

  private def compileLeadingListSearchSegment(
      arg: CheapExpr[B],
      segment: ListSearchSegment,
      restPlan: ListSearchPlan
  ): F[UnionMatch] = {
    val leftF = prepareLeftGlob(segment.glob)
    (
      leftF,
      segment.items.traverse(_ => makeAnon.map(LocalAnonMut(_))),
      makeAnon.map(LocalAnonMut(_))
    ).flatMapN { (optAnonLeft, itemMuts, leadMut) =>
      matchFixedListWindowItems(itemMuts, segment.items).flatMap { exactCases =>
        compilePureListSearchPlan(leadMut, restPlan).flatMap { restCases =>
          val casePairs =
            for {
              exactCase <- exactCases
              restCase <- restCases
            } yield (exactCase, restCase)

          casePairs
            .traverse {
              case (
                    (exactPreLet, exactExpr, exactBinds),
                    (restPreLet, restExpr, restBinds)
                  ) =>
                val letTail =
                  optAnonLeft
                    .map(_._1)
                    .toList ::: (leadMut :: itemMuts.toList) ::: exactPreLet ::: restPreLet
                val leftBind =
                  optAnonLeft.map { case (anonLeft, ln) =>
                    (
                      ln,
                      applyArgs(
                        reverseFn(from),
                        NonEmptyList.one(anonLeft)
                      )
                    )
                  }
                val allBinds = leftBind.toList ::: exactBinds ::: restBinds

                searchFixedListWindowEarlyStop(
                  arg,
                  itemMuts,
                  leadMut,
                  exactExpr,
                  restExpr,
                  optAnonLeft.map(_._1)
                ).map { search =>
                  (letTail, search, allBinds)
                }
            }
        }
      }
    }
  }

  private def compilePureListSearchPlan(
      arg: CheapExpr[B],
      plan: ListSearchPlan
  ): F[UnionMatch] =
    Defer[F].defer(plan.segments match {
      case NonEmptyList(segment, Nil) =>
        compileLastListSearchSegment(arg, segment, plan.trailingGlob)
      case NonEmptyList(segment, next :: tail) =>
        compileLeadingListSearchSegment(
          arg,
          segment,
          ListSearchPlan(NonEmptyList(next, tail), plan.trailingGlob)
        )
    })

  private case class InlinedStructRoot(fields: Vector[CheapExpr[B]]) {
    def toExpr: Expr[B] =
      applyArgs(
        MakeStruct(fields.length),
        NonEmptyList.fromListUnsafe(fields.toList)
      )

    def field(idx: Int, size: Int): CheapExpr[B] = {
      require((size == fields.length) && (idx >= 0) && (idx < size))
      fields(idx)
    }
  }

  // `rebound` holds the names the match's patterns bind. A field that reads
  // one is bound to an anonymous local first, so the bindings, which are
  // made in sequence, cannot capture it: in `match (0, y): case (y, b)`, b
  // is the outer y.
  private def prepareInlinedStructRoot(
      arg: Expr[B],
      rebound: Set[Bindable]
  ): F[Option[(List[(LocalAnon, Expr[B])], InlinedStructRoot)]] =
    arg match {
      case App(MakeStruct(arity), args) if args.length == arity =>
        args.toList
          .foldLeftM(
            (List.empty[(LocalAnon, Expr[B])], List.empty[CheapExpr[B]])
          ) { case ((letsRev, fieldsRev), item) =>
            item match {
              case ch: CheapExpr[B]
                  if !rebound.exists(Expr.referencesBindable(ch, _)) =>
                Monad[F].pure((letsRev, ch :: fieldsRev))
              case expr =>
                makeAnon.map { nm =>
                  val local = LocalAnon(nm)
                  ((local, expr) :: letsRev, local :: fieldsRev)
                }
            }
          }
          .map { case (letsRev, fieldsRev) =>
            Some(
              (
                letsRev.reverse,
                InlinedStructRoot(fieldsRev.reverse.toVector)
              )
            )
          }
      case _ =>
        Monad[F].pure(None)
    }

  private def bindOccurrenceValue(
      occ: CheapExpr[B],
      inlined: Option[InlinedStructRoot]
  ): Expr[B] =
    inlined match {
      case Some(root) => root.toExpr
      case None       => occ
    }

  private def projectStructOccurrence(
      occ: CheapExpr[B],
      idx: Int,
      size: Int,
      inlined: Option[InlinedStructRoot]
  ): CheapExpr[B] =
    inlined match {
      case Some(root) => root.field(idx, size)
      case None       => GetStructElement(occ, idx, size)
    }

  private def rootInlinedForOcc(
      occ: CheapExpr[B],
      rootOcc: CheapExpr[B],
      inlinedRoot: Option[InlinedStructRoot]
  ): Option[InlinedStructRoot] =
    inlinedRoot.filter { _ =>
      // An elided root is represented by the fresh LocalAnon from matchExpr.
      (occ, rootOcc) match {
        case (LocalAnon(occId), LocalAnon(rootId)) => occId == rootId
        case _                                     => false
      }
    }

  // return the check expression for the check we need to do, and the list of bindings
  // if must match is true, we know that the pattern must match, so we can potentially remove some checks
  private def doesMatch(
      arg: CheapExpr[B],
      pat: Pat,
      mustMatch: Boolean,
      rootInlined: Option[InlinedStructRoot],
      candidateGuard: Option[CandidateGuard]
  ): F[UnionMatch] = Defer[F].defer {
    def finish(result: F[UnionMatch]): F[UnionMatch] =
      result.flatMap(applyCandidateGuardToUnionMatch(_, candidateGuard))

    if (needsBacktracking(pat, candidateGuard.isDefined))
      backtrackingMatch(arg, pat, rootInlined, candidateGuard, _ => true)
    else
      pat match {
        case Pattern.WildCard =>
          // this is a total pattern
          finish(Monad[F].pure(wildMatch))
        case Pattern.Literal(lit) =>
          val cond =
            if (mustMatch) TrueConst
            else Compare.literal(arg, CompareRel.Eq, lit)
          finish(Monad[F].pure(NonEmptyList((Nil, cond, Nil), Nil)))
        case Pattern.Var(v) =>
          finish(
            Monad[F].pure(
              NonEmptyList(
                (
                  Nil,
                  TrueConst,
                  (v, bindOccurrenceValue(arg, rootInlined)) :: Nil
                ),
                Nil
              )
            )
          )
        case Pattern.Named(v, p) =>
          finish(doesMatch(arg, p, mustMatch, rootInlined, None).map(_.map {
            case (l0, cond, bs) =>
              (l0, cond, (v, bindOccurrenceValue(arg, rootInlined)) :: bs)
          }))
        case strPat @ Pattern.StrPat(items) =>
          strPat.simplify match {
            case Some(simpler) =>
              doesMatch(arg, simpler, mustMatch, rootInlined, candidateGuard)
            case None =>
              val sbinds: List[Bindable] =
                items.toList
                  .collect {
                    // that each name is distinct
                    // should be checked in the SourceConverter/TotalityChecking code
                    case Pattern.StrPart.NamedStr(n)  => n
                    case Pattern.StrPart.NamedChar(n) => n
                  }

              val pat = items.toList.map {
                case Pattern.StrPart.NamedStr(_)  => StrPart.IndexStr
                case Pattern.StrPart.NamedChar(_) => StrPart.IndexChar
                case Pattern.StrPart.WildStr      => StrPart.WildStr
                case Pattern.StrPart.WildChar     => StrPart.WildChar
                case Pattern.StrPart.LitStr(s)    => StrPart.LitStr(s)
              }

              for {
                binds <- sbinds.traverse { b =>
                  makeAnon.map(LocalAnonMut(_)).map((b, _))
                }
                ms = binds.map(_._2)
                cond <- StringMatcher(
                  arg,
                  pat,
                  ms.toIndexedSeq,
                  0,
                  mustMatch,
                  candidateGuard.map(_(binds)),
                  makeAnon,
                  from,
                  variantOf
                )
              } yield NonEmptyList.one((ms, cond, binds))
          }
        case lp @ Pattern.ListPat(_) =>
          Pattern.ListPat.toPositionalStruct(
            lp,
            emptyListCons,
            nonEmptyListCons
          ) match {
            case Right(p) =>
              // rootInlined = None: list patterns match enum constructors, not root structs.
              doesMatch(arg, p, mustMatch, None, candidateGuard)
            case Left(
                  (glob, right @ NonEmptyList(Pattern.ListPart.Item(_), _))
                ) =>
              exactMiddleItems(right) match {
                case Some((middleItems, rightGlob)) =>
                  finish(
                    exactMiddleListSearch(
                      arg,
                      glob,
                      middleItems,
                      rightGlob,
                      None
                    )
                  )
                case None =>
                  exactTrailingItems(right) match {
                    case Some(exactItems) =>
                      finish(exactTrailingListSearch(arg, glob, exactItems))
                    case None =>
                      finish(
                        compilePureListSearchPlan(
                          arg,
                          buildListSearchPlan(glob, right)
                        )
                      )
                  }
              }
            case Left(
                  (glob, right @ NonEmptyList(_: Pattern.ListPart.Glob, _))
                ) =>
              // we search on the right side, so the left will match nothing
              // this should be banned by SourceConverter/TotalityChecker because
              // it is confusing, but it can be handled

              // $COVERAGE-OFF$
              glob match {
                case Pattern.ListPart.WildList =>
                  // no binding on the let
                  doesMatch(
                    arg,
                    Pattern.ListPat(right.toList),
                    mustMatch,
                    None,
                    candidateGuard
                  )
                case Pattern.ListPart.NamedList(ln) =>
                  // bind empty to ln
                  finish(
                    doesMatch(
                      arg,
                      Pattern.ListPat(right.toList),
                      mustMatch,
                      None,
                      None
                    ).map { nel =>
                      nel.map { case (preLet, expr, binds) =>
                        (preLet, expr, (ln, ListExpr.Nil) :: binds)
                      }
                    }
                  )
              }
            // $COVERAGE-ON$
          }

        case Pattern.Annotation(p, _) =>
          // we discard types at this point
          doesMatch(arg, p, mustMatch, rootInlined, candidateGuard)
        case Pattern.PositionalStruct(rc, params) =>
          // we assume the patterns have already been optimized
          // so that useless total patterns have been replaced with _
          type Locals = Chain[(LocalAnonMut, Expr[B])]
          def asStruct(
              getter: Int => CheapExpr[B]
          ): WriterT[F, Locals, UnionMatch] = {
            // we have an and of a series of ors:
            // (m1 + m2 + m3) * (m4 + m5 + m6) ... =
            // we need to multiply them all out into a single set of ors
            def operate(
                pat: Pat,
                idx: Int
            ): WriterT[F, Locals, UnionMatch] =
              maybeSimple(pat) match {
                case Some(Right(())) =>
                  // this is a total match
                  WriterT.value(wildMatch)
                case Some(Left(v)) =>
                  // this is just an alias
                  WriterT.value(
                    NonEmptyList((Nil, TrueConst, (v, getter(idx)) :: Nil), Nil)
                  )
                case None =>
                  // we make an anonymous variable and write to that:
                  for {
                    nm <- WriterT.valueT[F, Locals, Long](makeAnon)
                    lam = LocalAnonMut(nm)
                    um <- WriterT.valueT[F, Locals, UnionMatch](
                      doesMatch(lam, pat, mustMatch, None, None)
                    )
                    // if this is a total match, we don't need to do the getter at all
                    chain =
                      if (isWildMatch(um)) Chain.empty
                      else Chain.one((lam, getter(idx)))
                    _ <- WriterT.tell[F, Locals](chain)
                  } yield um
              }

            val ands: WriterT[F, Locals, List[UnionMatch]] =
              params.zipWithIndex
                .traverse { case (pati, i) => operate(pati, i) }

            ands.map(NonEmptyList.fromList(_) match {
              case None      => wildMatch
              case Some(nel) =>
                product(nel) { case ((l1, o1, b1), (l2, o2, b2)) =>
                  (l1 ::: l2, o1 && o2, b1 ::: b2)
                }
            })
          }

          def forStruct(size: Int) =
            asStruct(pos =>
              projectStructOccurrence(arg, pos, size, rootInlined)
            ).run
              .map { case (anons, ums) =>
                ums.map { case (pre, cond, bind) =>
                  val pre1 = anons.foldLeft(pre) { case (pre, (a, _)) =>
                    a :: pre
                  }
                  // we have to set these variables before we can evaluate the condition
                  val cond1 = anons.foldLeft(cond) { case (c, (a, e)) =>
                    SetMut(a, e) && c
                  }
                  (pre1, cond1, bind)
                }
              }

          rc.repr match {
            case DataRepr.Struct(size)        => finish(forStruct(size))
            case DataRepr.Enum(vidx, size, f) =>
              // if we match the variant, then treat it as a struct
              val cv: BoolExpr[B] =
                if (mustMatch) TrueConst
                else CheckVariantSet.one(arg, vidx, f)
              asStruct(pos => GetEnumElement(arg, vidx, pos, size, f)).run
                .map { case (anons, ums) =>
                  if (isWildMatch(ums)) {
                    // we just need to check the variant
                    assert(
                      anons.isEmpty,
                      "anons must by construction always be empty on wildMatch"
                    )
                    NonEmptyList((Nil, cv, Nil), Nil)
                  } else {
                    // now we need to set up the binds if the variant is right
                    val cond1 = anons.foldLeft(cv) { case (c, (mut, expr)) =>
                      c && SetMut(mut, expr)
                    }

                    ums.map { case (pre, cond, b) =>
                      val pre1 = anons.foldLeft(pre) { case (pre, (mut, _)) =>
                        mut :: pre
                      }
                      (pre1, cond1 && cond, b)
                    }
                  }
                }
                .flatMap(applyCandidateGuardToUnionMatch(_, candidateGuard))
            case DataRepr.ZeroNat =>
              val cv: BoolExpr[B] =
                if (mustMatch) TrueConst
                else EqualsNat(arg, DataRepr.ZeroNat)
              finish(Monad[F].pure(NonEmptyList((Nil, cv, Nil), Nil)))
            case DataRepr.SuccNat =>
              params match {
                case single :: Nil =>
                  // if we match, we recur on the inner pattern and prev of current
                  val check =
                    if (mustMatch) TrueConst
                    else EqualsNat(arg, DataRepr.SuccNat)

                  val ignoreInner = single match {
                    case Pattern.WildCard => true
                    case _                => false
                  }

                  if (!ignoreInner) {
                    (
                      for {
                        nm <- makeAnon
                        loc = LocalAnonMut(nm)
                        prev = PrevNat(arg)
                        // rootInlined = None: we match the predecessor occurrence, not the root.
                        rest <- doesMatch(loc, single, mustMatch, None, None)
                      } yield rest.map { case (preLets, cond, res) =>
                        (
                          loc :: preLets,
                          check && SetMut(loc, prev) && cond,
                          res
                        )
                      }
                    ).flatMap(
                      applyCandidateGuardToUnionMatch(_, candidateGuard)
                    )
                  } else {
                    // we don't need to bind the prev
                    finish(Monad[F].pure(wildMatch.map {
                      case (preLets, cond, res) =>
                        (
                          preLets,
                          check && cond,
                          res
                        )
                    }))
                  }
                case other =>
                  // resolveCons has checked that SuccNat has one param
                  // $COVERAGE-OFF$
                  throw new IllegalStateException(
                    s"expected typechecked Nat to only have one param, found: $other in $pat"
                  )
                // $COVERAGE-ON$
              }
          }
        case Pattern.Union(h, ts) =>
          // note this list is exactly as long as h :: ts
          val unionMustMatch = NonEmptyList.fromListUnsafe(
            List.fill(ts.size)(false) ::: mustMatch :: Nil
          )
          ((h :: ts)
            .zip(unionMustMatch))
            .traverse { case (p, mm) =>
              doesMatch(arg, p, mm, rootInlined, None)
            }
            .map { nene =>
              val nel = nene.flatten
              // at the first total match, we can stop
              stopAt(nel) {
                case (_, TrueConst, _) => true
                case _                 => false
              }
            }
            .flatMap(applyCandidateGuardToUnionMatch(_, candidateGuard))
      }
  }

  // The number of unions in `p`, counting unions inside union arms.
  private def unionCount(p: Pat): Int =
    p match {
      case Pattern.Union(h, t) =>
        1 + (h :: t).toList.iterator.map(unionCount).sum
      case Pattern.Named(_, inner)         => unionCount(inner)
      case Pattern.Annotation(inner, _)    => unionCount(inner)
      case Pattern.PositionalStruct(_, ps) => ps.iterator.map(unionCount).sum
      case Pattern.ListPat(parts)          =>
        parts.iterator.map {
          case Pattern.ListPart.Item(item) => unionCount(item)
          case _: Pattern.ListPart.Glob    => 0
        }.sum
      case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
          Pattern.StrPat(_) =>
        0
    }

  // Whether doesMatch lowers `pat` with backtrackingMatch: a guard on a
  // pattern with more than one match must be able to reject one and try
  // the next, and so must the arms of a union in a list search (below).
  private def needsBacktracking(pat: Pat, guarded: Boolean): Boolean =
    if (guarded) pat.hasChoice
    else hasUnionInListSearch(pat)

  // A list search with two or more globs tries each position of its items
  // before the arms of a union in them: `[*pre, (2 | 1), *_]` on [1, 2]
  // binds pre = []. The window searches above try one arm combination at
  // all positions before the next, so such a pattern backtracks instead.
  private def hasUnionInListSearch(p: Pat): Boolean =
    p match {
      case Pattern.Union(h, t)          => (h :: t).exists(hasUnionInListSearch)
      case Pattern.Named(_, inner)      => hasUnionInListSearch(inner)
      case Pattern.Annotation(inner, _) => hasUnionInListSearch(inner)
      case Pattern.PositionalStruct(_, ps) => ps.exists(hasUnionInListSearch)
      case Pattern.ListPat(parts)          =>
        val items = parts.collect { case Pattern.ListPart.Item(item) => item }
        val globs = parts.count {
          case _: Pattern.ListPart.Glob => true
          case Pattern.ListPart.Item(_) => false
        }
        ((globs > 1) && items.exists(_.hasUnion)) ||
        items.exists(hasUnionInListSearch)
      case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
          Pattern.StrPat(_) =>
        false
    }

  // Match `pat` by backtracking (see doesMatchK): one alternative whose
  // condition is true for the first match, in Bosatsu's order, that the
  // guard accepts, with the names `keep` selects in mutable locals set to
  // that match's values. The guard sees every name.
  private def backtrackingMatch(
      arg: CheapExpr[B],
      pat: Pat,
      rootInlined: Option[InlinedStructRoot],
      candidateGuard: Option[CandidateGuard],
      keep: Bindable => Boolean
  ): F[UnionMatch] =
    pat.names
      .filter(keep)
      .traverse(name => makeAnon.map(id => (name, LocalAnonMut(id))))
      .flatMap { binderMuts =>
        val mutByName = binderMuts.toMap
        doesMatchK(
          arg,
          pat,
          rootInlined,
          { binds =>
            // the guard reads only the binds it needs, and only an
            // accepted match pays for the rest
            val setBinders =
              binds.foldRight(TrueConst: BoolExpr[B]) {
                case ((name, expr), acc) =>
                  mutByName.get(name) match {
                    case Some(mut) => SetMut(mut, expr) && acc
                    case None      => acc
                  }
              }
            candidateGuard match {
              case Some(guardFn) => guardFn(binds).map(_ && setBinders)
              case None          => Monad[F].pure(setBinders)
            }
          }
        ).map { cond =>
          NonEmptyList.one(
            (
              binderMuts.map(_._2),
              cond,
              binderMuts.map { case (name, mut) => (name, mut: Expr[B]) }
            )
          )
        }
      }

  // True when some match of `pat` against `arg` makes `onMatch` true for
  // that match's bindings, trying matches in Bosatsu's order and stopping
  // at the first that does. A list search tries each split of its leading
  // glob, shortest first, a string search each decomposition, left-biased,
  // a union each arm in turn, and a struct varies its last field fastest.
  // So when `onMatch` checks a guard, a failed guard moves on to the next
  // match, as in `xs matches [*_, x, *_] if pred(x)`.
  //
  // `onMatch` is evaluated once per path through the pattern: once per arm
  // of each union, and once per field combination of those.
  private def doesMatchK(
      arg: CheapExpr[B],
      pat: Pat,
      rootInlined: Option[InlinedStructRoot],
      onMatch: List[(Bindable, Expr[B])] => F[BoolExpr[B]]
  ): F[BoolExpr[B]] = Defer[F].defer {
    def fieldsK(
        fields: List[(CheapExpr[B], Pat)],
        acc: List[(Bindable, Expr[B])]
    ): F[BoolExpr[B]] =
      fields match {
        case Nil              => onMatch(acc)
        case (fld, p) :: rest =>
          doesMatchK(fld, p, None, binds => fieldsK(rest, acc ::: binds))
      }

    def firstOf(conds: NonEmptyList[BoolExpr[B]]): F[BoolExpr[B]] =
      conds match {
        case NonEmptyList(one, Nil) => Monad[F].pure(one)
        case _                      =>
          val tried =
            conds.init.foldRight(boolExprToExpr(conds.last)) { (cond, rest) =>
              If(cond, TrueExpr, rest)
            }
          makeAnon.map { tmp =>
            val res = LocalAnon(tmp)
            LetBool(Left(res), tried, isTrueExpr(res))
          }
      }

    // Try the rest of a list search at each split of its leading glob,
    // shortest first.
    def searchEverySplit(
        glob: Pattern.ListPart.Glob,
        right: NonEmptyList[Pattern.ListPart[Pat]]
    ): F[BoolExpr[B]] =
      (
        prepareLeftGlob(glob),
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnonMut(_)),
        makeAnon.map(LocalAnon(_))
      ).tupled.flatMap { case (leftAcc, current, runMut, resMut, loopRes) =>
        val leftBind =
          leftAcc.toList.map { case (acc, ln) =>
            (ln, applyArgs(reverseFn(from), NonEmptyList.one(acc)))
          }
        val onHit =
          setAll((runMut, FalseExpr) :: (resMut, TrueExpr) :: Nil, UnitExpr)
        val stop = setAll((runMut, FalseExpr) :: Nil, UnitExpr)
        // move one item from the rest into the glob; `current` is
        // known to be non-empty
        val advance =
          setAll(
            leftAcc.toList.map { case (acc, _) =>
              (acc, ListExpr.cons(ListExpr.head(current), acc))
            } ::: ((current, ListExpr.tail(current)) :: Nil),
            UnitExpr
          )
        val effectF: F[Expr[B]] =
          right match {
            case NonEmptyList(Pattern.ListPart.Item(first), restParts) =>
              // The rest starts with an item, so it only matches a
              // non-empty list: one check per step covers both the
              // rest's first item and moving on.
              doesMatchK(
                ListExpr.head(current),
                first,
                None,
                firstBinds =>
                  doesMatchK(
                    ListExpr.tail(current),
                    Pattern.ListPat(restParts),
                    None,
                    restBinds => onMatch(leftBind ::: firstBinds ::: restBinds)
                  )
              ).map { restCheck =>
                If(
                  ListExpr.notNil(current),
                  If(restCheck, onHit, advance),
                  stop
                )
              }
            case _ =>
              // adjacent globs, which normalization merges
              // $COVERAGE-OFF$
              doesMatchK(
                current,
                Pattern.ListPat(right.toList),
                None,
                binds => onMatch(leftBind ::: binds)
              ).map { restCheck =>
                If(
                  restCheck,
                  onHit,
                  If(ListExpr.notNil(current), advance, stop)
                )
              }
            // $COVERAGE-ON$
          }
        effectF.map { effect =>
          val initSets =
            (runMut, TrueExpr) ::
              (resMut, FalseExpr) ::
              (current, arg) ::
              leftAcc.toList.map { case (acc, _) => (acc, ListExpr.Nil) }
          val searchLoop =
            setAll(initSets, WhileExpr(isTrueExpr(runMut), effect, resMut))
          LetMutBool(
            runMut :: resMut :: current :: leftAcc.toList.map(_._1),
            LetBool(Left(loopRes), searchLoop, isTrueExpr(loopRes))
          )
        }
      }

    pat match {
      case _ if !pat.hasChoice =>
        // at most one match, which doesMatch finds
        doesMatch(arg, pat, false, rootInlined, None).flatMap { alts =>
          alts
            .traverse { case (preLets, cond, binds) =>
              onMatch(binds).map(k => LetMutBool(preLets, cond && k))
            }
            .flatMap(firstOf)
        }
      case Pattern.Annotation(inner, _) =>
        doesMatchK(arg, inner, rootInlined, onMatch)
      case Pattern.Named(name, inner) =>
        val whole = bindOccurrenceValue(arg, rootInlined)
        doesMatchK(
          arg,
          inner,
          rootInlined,
          binds => onMatch((name, whole) :: binds)
        )
      case Pattern.Union(h, t) =>
        NonEmptyList(h, t.toList)
          .traverse(doesMatchK(arg, _, rootInlined, onMatch))
          .flatMap(firstOf)
      case Pattern.PositionalStruct(rc, params) =>
        rc.repr match {
          case DataRepr.Struct(size) =>
            fieldsK(
              params.zipWithIndex.map { case (p, idx) =>
                (projectStructOccurrence(arg, idx, size, rootInlined), p)
              },
              Nil
            )
          case DataRepr.Enum(vidx, size, famArities) =>
            fieldsK(
              params.zipWithIndex.map { case (p, idx) =>
                (GetEnumElement(arg, vidx, idx, size, famArities), p)
              },
              Nil
            ).map(CheckVariantSet.one(arg, vidx, famArities) && _)
          case DataRepr.ZeroNat =>
            onMatch(Nil).map(EqualsNat(arg, DataRepr.ZeroNat) && _)
          case DataRepr.SuccNat =>
            params match {
              case single :: Nil =>
                makeAnon.flatMap { nm =>
                  val prev = LocalAnon(nm)
                  doesMatchK(prev, single, None, onMatch).map { inner =>
                    EqualsNat(arg, DataRepr.SuccNat) &&
                    LetBool(Left(prev), PrevNat(arg), inner)
                  }
                }
              case other =>
                // resolveCons has checked that SuccNat has one param
                // $COVERAGE-OFF$
                throw new IllegalStateException(
                  s"expected typechecked Nat to only have one param, found: $other in $pat"
                )
              // $COVERAGE-ON$
            }
        }
      case strPat @ Pattern.StrPat(items) =>
        strPat.simplify match {
          case Some(simpler) =>
            doesMatchK(arg, simpler, rootInlined, onMatch)
          case None =>
            val names = items.toList.collect {
              case Pattern.StrPart.NamedStr(n)  => n
              case Pattern.StrPart.NamedChar(n) => n
            }
            val parts = items.toList.map {
              case Pattern.StrPart.NamedStr(_)  => StrPart.IndexStr
              case Pattern.StrPart.NamedChar(_) => StrPart.IndexChar
              case Pattern.StrPart.WildStr      => StrPart.WildStr
              case Pattern.StrPart.WildChar     => StrPart.WildChar
              case Pattern.StrPart.LitStr(s)    => StrPart.LitStr(s)
            }
            names
              .traverse(n => makeAnon.map(id => (n, LocalAnonMut(id))))
              .flatMap { binds =>
                val muts = binds.map(_._2)
                StringMatcher(
                  arg,
                  parts,
                  muts.toIndexedSeq,
                  0,
                  false,
                  Some(onMatch(binds)),
                  makeAnon,
                  from,
                  variantOf
                ).map(LetMutBool(muts, _))
              }
        }
      case lp @ Pattern.ListPat(_) =>
        Pattern.ListPat.toPositionalStruct(
          lp,
          emptyListCons,
          nonEmptyListCons
        ) match {
          case Right(p) =>
            doesMatchK(arg, p, None, onMatch)
          case Left((glob, right)) =>
            def fixed(items: NonEmptyList[Pat]): Boolean =
              !items.exists(_.hasChoice)

            (exactTrailingItems(right), exactMiddleItems(right)) match {
              case (Some(items), _) if fixed(items) =>
                // `[*init, items...]` with fixed items has one match at most
                doesMatch(arg, lp, false, None, None).flatMap { alts =>
                  alts
                    .traverse { case (preLets, cond, binds) =>
                      onMatch(binds).map(k => LetMutBool(preLets, cond && k))
                    }
                    .flatMap(firstOf)
                }
              case (_, Some((items, rightGlob))) if fixed(items) =>
                // `[*l, items..., *r]`: a window of fixed items has one
                // match at each position, and the window search tries
                // every position
                exactMiddleListSearch(
                  arg,
                  glob,
                  items,
                  rightGlob,
                  Some(onMatch)
                )
                  .flatMap { alts =>
                    alts
                      .traverse { case (preLets, cond, _) =>
                        Monad[F].pure(LetMutBool(preLets, cond))
                      }
                      .flatMap(firstOf)
                  }
              case _ =>
                searchEverySplit(glob, right)
            }
        }
      case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) =>
        // these have no choice, the first case covers them
        // $COVERAGE-OFF$
        throw new IllegalStateException(s"unexpected choice-free pattern: $pat")
      // $COVERAGE-ON$
    }
  }

  sealed trait MatchBranchGuard
  final case class BoolMatchBranchGuard(expr: Expr[B]) extends MatchBranchGuard
  final case class ScopedMatchBranchGuard(
      arg: Expr[B],
      pattern: Pat,
      guard: Option[Expr[B]]
  ) extends MatchBranchGuard

  case class MatchBranch(
      pattern: Pat,
      guard: Option[MatchBranchGuard],
      rhs: Expr[B]
  ) {
    def boolGuard: Option[Expr[B]] =
      guard.collect { case BoolMatchBranchGuard(expr) => expr }

    def hasScopedGuard: Boolean =
      guard.exists {
        case _: ScopedMatchBranchGuard => true
        case _                         => false
      }
  }

  // The patterns of a normalized matrix row. normalizeRow peels binders
  // and annotations off each column and splits its unions, and
  // isNonOrthogonal keeps string and list searches out of the matrix.
  // A match on a Pat only knows the type argument of a struct pattern up
  // to its bound, so it is a wildcard here.
  private type HeadPat =
    Pattern.WildCard.type | Pattern.Literal |
      Pattern.PositionalStruct[ResolvedCons, ? <: Type]

  // A row in the pattern matrix: patterns for each occurrence,
  // a right-hand side, and the bindings accumulated so far.
  // pats may be empty after all columns are specialized away; in that
  // case the row is a total match for the remaining occurrences.
  // P is Pat for a row as built or specialized, and HeadPat once
  // normalizeRow has normalized it.
  private case class MatchRow[+P](
      pats: List[P],
      guard: Option[Expr[B]],
      rhs: Expr[B],
      binds: List[(Bindable, Expr[B])]
  ) {
    // Replace exactly one column's pattern with a new list of patterns.
    // We always patch with count == 1 because each column represents a
    // single occurrence; specialization removes or expands that one column.
    def patchPats[P1 >: P](colIdx: Int, pats1: List[P1]): MatchRow[P1] =
      copy(pats = pats.patch(colIdx, pats1, 1))
  }
  private object MatchRow {
    def fromBranch(branch: MatchBranch): MatchRow[Pat] =
      MatchRow(branch.pattern :: Nil, branch.boolGuard, branch.rhs, Nil)
  }

  // Head signatures represent refutable "shapes" we can branch on.
  // These correspond to Maranget's constructor/literal head cases.
  // See: https://compiler.club/compiling-pattern-matching/
  private enum HeadSig derives CanEqual {
    case EnumSig(
        ctor: ResolvedCons,
        variant: Int,
        arity: Int,
        famArities: List[Int]
    )
    case StructSig(ctor: ResolvedCons, arity: Int) extends HeadSig
    case ZeroSig extends HeadSig
    case SuccSig extends HeadSig
    case LitSig(lit: Lit)

    def projectionArity: Int =
      this match {
        case EnumSig(_, _, arity, _) => arity
        case StructSig(_, arity)     => arity
        case SuccSig                 => 1
        case LitSig(_) | ZeroSig     => 0
      }
  }
  import HeadSig.*

  // Normalize patterns to shrink the grammar into cases the matrix
  // algorithm handles (e.g., collapse simple string/list patterns, remove Annotation).
  private def normalizePattern(
      p: Pat
  ): Pat =
    p match {
      case Pattern.Annotation(p1, _) => normalizePattern(p1)
      case Pattern.Named(v, p1)      =>
        Pattern.Named(v, normalizePattern(p1))
      case Pattern.Var(_) | Pattern.WildCard | Pattern.Literal(_) => p
      case Pattern.PositionalStruct(n, ps)                        =>
        Pattern.PositionalStruct(n, ps.map(normalizePattern))
      case Pattern.Union(h, t) =>
        Pattern.Union(normalizePattern(h), t.map(normalizePattern))
      case sp @ Pattern.StrPat(_) =>
        sp.simplify match {
          case Some(p1) => normalizePattern(p1)
          case None     => sp
        }
      case lp @ Pattern.ListPat(_) =>
        Pattern.ListPat.toPositionalStruct(
          lp,
          emptyListCons,
          nonEmptyListCons
        ) match {
          case Right(p1) => normalizePattern(p1)
          case Left(_)   =>
            val parts = lp.parts.map {
              case Pattern.ListPart.Item(p1) =>
                Pattern.ListPart.Item(normalizePattern(p1))
              case g => g
            }
            Pattern.ListPat(parts)
        }
    }

  // Non-orthogonal patterns (string globs, non-trailing list globs) have
  // backtracking/search semantics and are not handled by the matrix compiler.
  private def isNonOrthogonal(
      p: Pat
  ): Boolean =
    p.isSearchPattern

  // Pull off aliases and bindings that capture the whole occurrence.
  // This keeps the matrix focused on refutable structure.
  // Return patterns are normalized and never Named/Var/Annotation.
  private def peelPattern(
      p: Pat,
      occ: CheapExpr[B],
      inlined: Option[InlinedStructRoot]
  ): (
      List[(Bindable, Expr[B])],
      HeadPat | Pattern.Union[ResolvedCons, ? <: Type]
  ) =
    p match {
      case Pattern.Named(v, inner) =>
        val (bs, core) = peelPattern(inner, occ, inlined)
        ((v, bindOccurrenceValue(occ, inlined)) :: bs, core)
      case Pattern.Var(v) =>
        ((v, bindOccurrenceValue(occ, inlined)) :: Nil, Pattern.WildCard)
      case Pattern.Annotation(inner, _) =>
        peelPattern(inner, occ, inlined)
      case Pattern.WildCard =>
        (Nil, Pattern.WildCard)
      case lit @ Pattern.Literal(_) =>
        (Nil, lit)
      case struct @ Pattern.PositionalStruct(_, _) =>
        (Nil, struct)
      case union @ Pattern.Union(_, _) =>
        (Nil, union)
      case Pattern.StrPat(_) | Pattern.ListPat(_) =>
        // normalizePattern converts orthogonal list/string patterns into
        // PositionalStruct/Literal/WildCard, and isNonOrthogonal filters out
        // the remaining list/string search patterns before matrix compilation.
        // $COVERAGE-OFF$
        throw new IllegalStateException(
          s"unexpected non-orthogonal pattern in peelPattern: $p"
        )
      // $COVERAGE-ON$
    }

  // Peel one column's pattern and split its top-level unions. Each union
  // alternative is peeled in turn, since it can carry its own binder, as in
  // `(A as y) | (B as y)`. Every returned pattern is WildCard, Literal or
  // PositionalStruct, paired with the bindings of the occurrence that
  // choosing it makes, in source order.
  private def peelAlternatives(
      p: Pat,
      occ: CheapExpr[B],
      inlined: Option[InlinedStructRoot]
  ): NonEmptyList[(List[(Bindable, Expr[B])], HeadPat)] = {
    val (binds, core) = peelPattern(p, occ, inlined)
    core match {
      case union @ Pattern.Union(_, _) =>
        Pattern.flatten(union).flatMap { alt =>
          peelAlternatives(alt, occ, inlined).map { case (altBinds, altCore) =>
            (binds ::: altBinds, altCore)
          }
        }
      case head: HeadPat =>
        NonEmptyList.one((binds, head))
    }
  }

  // Normalize a row by collapsing aliases into bindings, simplifying
  // patterns, and splitting top-level unions into one row per alternative,
  // without changing the left-to-right match semantics: the rows for the
  // earlier alternatives come first, and an earlier column varies slowest.
  // Invariant: row.pats.length == occs.length, and every returned row has
  // that length too.
  private def normalizeRow(
      row: MatchRow[Pat],
      occs: List[CheapExpr[B]],
      rootOcc: CheapExpr[B],
      inlinedRoot: Option[InlinedStructRoot]
  ): NonEmptyList[MatchRow[HeadPat]] = {
    type Choice = (List[(Bindable, Expr[B])], HeadPat)

    val columns: List[NonEmptyList[Choice]] =
      row.pats.iterator
        .zip(occs.iterator)
        .map { case (pat, occ) =>
          val maybeInlined = rootInlinedForOcc(occ, rootOcc, inlinedRoot)
          peelAlternatives(normalizePattern(pat), occ, maybeInlined)
        }
        .toList

    def expand(
        cols: List[NonEmptyList[Choice]]
    ): NonEmptyList[(List[(Bindable, Expr[B])], List[HeadPat])] =
      cols match {
        case Nil         => NonEmptyList.one((Nil, Nil))
        case col :: rest =>
          val restRows = expand(rest)
          col.flatMap { case (binds, pat) =>
            restRows.map { case (restBinds, pats) =>
              (binds ::: restBinds, pat :: pats)
            }
          }
      }

    expand(columns).map { case (binds, pats) =>
      row.copy(pats = pats, binds = row.binds ::: binds)
    }
  }

  // Drop columns that are all wildcards to keep the matrix small.
  // Invariant: every row has the same arity as occs, and that arity is
  // preserved in the returned rows/occs.
  private def dropWildColumns(
      rows: NonEmptyList[MatchRow[HeadPat]],
      occs: List[CheapExpr[B]]
  ): (NonEmptyList[MatchRow[HeadPat]], List[CheapExpr[B]]) = {
    val keepIdxs = occs.indices.filter { idx =>
      rows.exists(r => r.pats(idx) != Pattern.WildCard)
    }.toList

    if (keepIdxs.length == occs.length) (rows, occs)
    else {
      val newRows = rows.map { r =>
        val ps = keepIdxs.map(r.pats(_))
        r.copy(pats = ps)
      }
      val newOccs = keepIdxs.map(occs(_))
      (newRows, newOccs)
    }
  }

  // Compute the head signature for a refutable pattern in a column.
  private def headSig(pat: HeadPat): Option[HeadSig] =
    pat match {
      case Pattern.WildCard     => None
      case Pattern.Literal(lit) =>
        Some(LitSig(lit))
      case Pattern.PositionalStruct(rc, _) =>
        // resolveCons has checked the arity of the Nat constructors
        rc.repr match {
          case DataRepr.Enum(v, s, f) => Some(EnumSig(rc, v, s, f))
          case DataRepr.Struct(s)     => Some(StructSig(rc, s))
          case DataRepr.ZeroNat       => Some(ZeroSig)
          case DataRepr.SuccNat       => Some(SuccSig)
        }
    }

  // Stable de-duplication to keep constructor cases in source order.
  private def distinctInOrder[A](as: List[A]): List[A] = {
    val seen = scala.collection.mutable.HashSet.empty[A]
    val bldr = scala.collection.mutable.ListBuffer.empty[A]
    as.foreach { a =>
      if (!seen(a)) {
        seen.add(a): Unit
        bldr.append(a)
      }
    }
    bldr.toList
  }

  private case class ColumnScore(
      colIdx: Int,
      distinctSigs: Int,
      refutableRows: Int,
      arityPenalty: Int,
      sigs: List[HeadSig]
  )

  // Rank columns with a cheap local heuristic:
  // 1) more distinct refutable heads first,
  // 2) then columns refuting more rows,
  // 3) then lower arity expansion cost,
  // 4) then leftmost for deterministic ties.
  private def chooseColumnByScore(
      rowsNel: NonEmptyList[MatchRow[HeadPat]]
  ): (Int, List[HeadSig]) = {
    val rows = rowsNel.toList
    val colCount = rowsNel.head.pats.length

    // $COVERAGE-OFF$
    if (colCount == 0)
      throw new IllegalStateException(
        "chooseColumnByScore called with no remaining columns"
      )
    // $COVERAGE-ON$
    else {
      def scoreCol(colIdx: Int): ColumnScore = {
        val sigs = distinctInOrder(rows.mapFilter(r => headSig(r.pats(colIdx))))
        // normalizeRow + peelPattern remove Var/Named/Annotation, so at this
        // stage non-refutable patterns are exactly WildCard.
        val refutableRows = rows.count(r => r.pats(colIdx) != Pattern.WildCard)
        // We split once per distinct signature, so sum those arities as a
        // cheap proxy for added projection pressure in this column.
        val arityPenalty = sigs.iterator.map(_.projectionArity).sum
        ColumnScore(
          colIdx = colIdx,
          distinctSigs = sigs.length,
          refutableRows = refutableRows,
          arityPenalty = arityPenalty,
          sigs = sigs
        )
      }

      def better(next: ColumnScore, best: ColumnScore): Boolean = {
        import java.lang.Integer.compare

        val cmpDistinct = compare(next.distinctSigs, best.distinctSigs)
        (cmpDistinct > 0) || {
          (cmpDistinct == 0) && {
            val cmpRefutable = compare(next.refutableRows, best.refutableRows)
            (cmpRefutable > 0) || {
              (cmpRefutable == 0) && {
                val cmpPenalty =
                  compare(best.arityPenalty, next.arityPenalty)
                (cmpPenalty > 0) || {
                  (cmpPenalty == 0) &&
                  (compare(best.colIdx, next.colIdx) > 0)
                }
              }
            }
          }
        }
      }

      val best =
        (1 until colCount).iterator
          .map(scoreCol)
          .foldLeft(scoreCol(0)) { (currentBest, candidate) =>
            if (better(candidate, currentBest)) candidate else currentBest
          }

      (best.colIdx, best.sigs)
    }
  }

  // Specialize the matrix for a given head signature (constructor/literal),
  // producing the submatrix for that case.
  // Invariant: colIdx is in-bounds and each row has the same arity.
  // returns a list of rows such that result.length <= rows.length
  private def specializeRows(
      sig: HeadSig,
      rows: List[MatchRow[HeadPat]],
      colIdx: Int,
      arity: Int
  ): List[MatchRow[Pat]] = {
    lazy val wilds: List[Pat] =
      List.fill(arity)(Pattern.WildCard)

    rows.mapFilter { row =>
      val pat = row.pats(colIdx)

      pat match {
        case Pattern.WildCard     => Some(row.patchPats(colIdx, wilds))
        case Pattern.Literal(lit) =>
          sig match {
            // a row matches by runtime equality: under the test x == 0.0
            // a -0.0 row matches too, so this is not ===
            case LitSig(l) if Lit.semanticEquals(l, lit) =>
              Some(row.patchPats(colIdx, Nil))
            case _ => None
          }
        case Pattern.PositionalStruct(rc, params) =>
          // resolveCons has checked the arity of the Nat constructors
          rc.repr match {
            case DataRepr.Enum(v, s, f) =>
              sig match {
                case EnumSig(_, v1, s1, f1)
                    if (v == v1) && (s == s1) && (f == f1) =>
                  Some(row.patchPats(colIdx, params))
                case _ => None
              }
            case DataRepr.Struct(s) =>
              sig match {
                case StructSig(_, s1) if s == s1 =>
                  Some(row.patchPats(colIdx, params))
                case _ => None
              }
            case DataRepr.ZeroNat =>
              sig match {
                case ZeroSig => Some(row.patchPats(colIdx, Nil))
                case _       => None
              }
            case DataRepr.SuccNat =>
              sig match {
                case SuccSig => Some(row.patchPats(colIdx, params))
                case _       => None
              }
          }
      }
    }
  }

  private def specializedKeepOffsets(
      rows: List[MatchRow[Pat]],
      colIdx: Int,
      arity: Int
  ): List[Int] =
    (0 until arity).iterator
      .filter(i => rows.exists(_.pats(colIdx + i) != Pattern.WildCard))
      .toList

  private def trimSpecializedPats(
      pats: List[Pat],
      colIdx: Int,
      arity: Int,
      keepOffsets: List[Int]
  ): List[Pat] = {
    val prefix = pats.take(colIdx)
    val kept = keepOffsets.map(i => pats(colIdx + i))
    val suffix = pats.drop(colIdx + arity)
    prefix ::: kept ::: suffix
  }

  private def minimizeAlreadySpecializedRows(
      rows: List[MatchRow[Pat]],
      colIdx: Int,
      arity: Int
  ): (List[MatchRow[Pat]], List[Int]) = {
    val keepOffsets = specializedKeepOffsets(rows, colIdx, arity)
    if (keepOffsets.length == arity) (rows, keepOffsets)
    else {
      val trimmedRows = rows.map { row =>
        row.copy(
          pats = trimSpecializedPats(row.pats, colIdx, arity, keepOffsets)
        )
      }
      (trimmedRows, keepOffsets)
    }
  }

  private def minimizeSpecializedRows(
      sig: HeadSig,
      rows: List[MatchRow[HeadPat]],
      colIdx: Int,
      arity: Int
  ): (List[MatchRow[Pat]], List[Int]) =
    minimizeAlreadySpecializedRows(
      specializeRows(sig, rows, colIdx, arity),
      colIdx,
      arity
    )

  private type VariantSelector = (CheapExpr[B], Option[Int], List[Int])

  private def boolLiteralValue(expr: Expr[B]): Option[Boolean] =
    expr match {
      case MakeEnum(variant, 0, famArities) if famArities == boolFamArities =>
        variant match {
          case 0 => Some(false)
          case 1 => Some(true)
          case _ => None
        }
      case _ =>
        None
    }

  private def collectTrueVariants(
      expr: Expr[B],
      possible: Set[Int],
      selector: VariantSelector
  ): Option[Set[Int]] = {
    val (selectorArg, selectorSize, selectorFamArities) = selector
    boolLiteralValue(expr) match {
      case Some(true)  => Some(possible)
      case Some(false) => Some(Set.empty[Int])
      case None        =>
        expr match {
          case If(
                CheckVariantSet(arg: CheapExpr[B], expect, size, famArities),
                ifTrue,
                ifFalse
              )
              if Order[Expr[B]].eqv(arg, selectorArg) &&
                (size == selectorSize) &&
                (famArities == selectorFamArities) &&
                selectorFamArities.forall(_ == 0) =>
            val expectSet = expect.toList.toSet
            val onTrue = possible intersect expectSet
            val onFalse = possible diff expectSet
            (
              collectTrueVariants(ifTrue, onTrue, selector),
              collectTrueVariants(ifFalse, onFalse, selector)
            ).mapN(_ union _)
          case SwitchVariant(
                on: CheapExpr[B],
                famArities,
                cases,
                default
              )
              if Order[Expr[B]].eqv(on, selectorArg) &&
                (famArities == selectorFamArities) &&
                selectorFamArities.forall(_ == 0) =>
            val explicitVariants = cases.map(_._1).toList.toSet
            val explicitTrue =
              cases.toList.foldLeft(Option(Set.empty[Int])) {
                case (accOpt, (variant, branch)) if possible(variant) =>
                  (
                    accOpt,
                    collectTrueVariants(branch, Set(variant), selector)
                  ).mapN(_ union _)
                case (accOpt, _) =>
                  accOpt
              }
            val defaultPossible = possible diff explicitVariants
            val defaultTrue =
              if (defaultPossible.isEmpty) Some(Set.empty[Int])
              else
                default.flatMap(
                  collectTrueVariants(_, defaultPossible, selector)
                )
            (explicitTrue, defaultTrue).mapN(_ union _)
          case _ =>
            None
        }
    }
  }

  private def buildVariantSelectorBool(
      selector: VariantSelector,
      trueVariants: Set[Int]
  ): Option[BoolExpr[B]] = {
    val (selectorArg, selectorSize, selectorFamArities) = selector
    val allVariants = selectorFamArities.indices.toSet
    if (trueVariants.isEmpty) None
    else if (trueVariants.size == allVariants.size) Some(TrueConst)
    else
      Some(
        CheckVariantSet(
          selectorArg,
          NonEmptyList.fromListUnsafe(trueVariants.toList.sorted),
          selectorSize,
          selectorFamArities
        )
      )
  }

  private def prependSetChain(
      muts: NonEmptyList[(LocalAnonMut, Expr[B])],
      boolExpr: BoolExpr[B]
  ): BoolExpr[B] =
    muts.toList.foldRight(boolExpr) { case ((mut, value), acc) =>
      SetMut(mut, value) && acc
    }

  private def directGuardBoolExpr(expr: Expr[B]): Option[BoolExpr[B]] =
    expr match {
      case Let(arg, value, in) =>
        directGuardBoolExpr(in).map(LetBool(arg, value, _))
      case Always.SetChain(muts, in) =>
        directGuardBoolExpr(in).map(prependSetChain(muts, _))
      case If(cond, TrueExpr, FalseExpr) =>
        Some(cond)
      case _ =>
        None
    }

  private def selectorGuardToBoolExpr(expr: Expr[B]): Option[BoolExpr[B]] =
    expr match {
      case Let(arg, value, in) =>
        selectorGuardToBoolExpr(in).map(LetBool(arg, value, _))
      case Always.SetChain(muts, in) =>
        selectorGuardToBoolExpr(in).map(prependSetChain(muts, _))
      case selectorExpr @ If(cond, _, _) =>
        cond match {
          case CheckVariantSet(arg, _, size, famArities)
              if famArities.forall(_ == 0) =>
            val selector: VariantSelector = (arg, size, famArities)
            collectTrueVariants(
              selectorExpr,
              famArities.indices.toSet,
              selector
            )
              .flatMap(buildVariantSelectorBool(selector, _))
          case _ =>
            None
        }
      case selectorExpr @ SwitchVariant(on, famArities, _, _)
          if famArities.forall(_ == 0) =>
        val selector: VariantSelector = (on, None, famArities)
        collectTrueVariants(selectorExpr, famArities.indices.toSet, selector)
          .flatMap(buildVariantSelectorBool(selector, _))
      case _ =>
        None
    }

  private def guardToBoolExpr(guardExpr: Expr[B]): F[BoolExpr[B]] =
    directGuardBoolExpr(guardExpr)
      .orElse(selectorGuardToBoolExpr(guardExpr)) match {
      case Some(fastPath) =>
        Monad[F].pure(fastPath)
      case None =>
        guardExpr match {
          case cheap: CheapExpr[B] =>
            Monad[F].pure(isTrueExpr(cheap))
          case notCheap =>
            makeAnon.map { tmp =>
              val guardLocal = LocalAnon(tmp)
              LetBool(Left(guardLocal), notCheap, isTrueExpr(guardLocal))
            }
        }
    }

  final private case class ScopedGuardSetup(
      candidateGuard: CandidateGuard,
      extraPreLets: List[LocalAnonMut],
      extraBinds: List[(Bindable, Expr[B])]
  )

  private def boolExprToExpr(cond: BoolExpr[B]): Expr[B] =
    If(cond, TrueExpr, FalseExpr)

  private def bindingFreePatternBool(
      argExpr: Expr[B],
      pattern: Pat,
      mustMatch: Boolean
  ): OptionT[F, BoolExpr[B]] =
    OptionT(Defer[F].defer {
      val result: OptionT[F, BoolExpr[B]] =
        if (pattern.names.nonEmpty) OptionT.none[F, BoolExpr[B]]
        else
          argExpr match {
            case cheap: CheapExpr[B] =>
              bindingFreePatternBoolCheap(cheap, pattern, mustMatch)
            case notCheap =>
              OptionT.liftF(makeAnon.map(LocalAnon(_))).flatMap { tmp =>
                bindingFreePatternBoolCheap(tmp, pattern, mustMatch)
                  .map(LetBool(Left(tmp), notCheap, _))
              }
          }
      result.value
    })

  private def bindingFreePatternBoolCheap(
      arg: CheapExpr[B],
      pattern: Pat,
      mustMatch: Boolean
  ): OptionT[F, BoolExpr[B]] =
    OptionT(Defer[F].defer {
      val result: OptionT[F, BoolExpr[B]] =
        pattern match {
          case Pattern.WildCard =>
            OptionT.some(TrueConst)
          case Pattern.Literal(lit) =>
            OptionT.some(
              if (mustMatch) TrueConst
              else Compare.literal(arg, CompareRel.Eq, lit)
            )
          case Pattern.Annotation(p, _) =>
            bindingFreePatternBoolCheap(arg, p, mustMatch)
          case lp @ Pattern.ListPat(_) =>
            Pattern.ListPat
              .toPositionalStruct(lp, emptyListCons, nonEmptyListCons) match {
              case Right(p) =>
                bindingFreePatternBoolCheap(arg, p, mustMatch)
              case Left(_) =>
                OptionT.none
            }
          case Pattern.PositionalStruct(rc, params) =>
            rc.repr match {
              case DataRepr.Struct(size) if params.length == size =>
                params.toList.zipWithIndex
                  .traverse { case (param, idx) =>
                    bindingFreePatternBool(
                      GetStructElement(arg, idx, size),
                      param,
                      mustMatch
                    )
                  }
                  .map(_.foldLeft(TrueConst: BoolExpr[B])(_ && _))
              case DataRepr.Enum(vidx, size, famArities)
                  if params.length == size =>
                params.toList.zipWithIndex
                  .traverse { case (param, idx) =>
                    bindingFreePatternBool(
                      GetEnumElement(arg, vidx, idx, size, famArities),
                      param,
                      mustMatch
                    )
                  }
                  .map(
                    _.foldLeft(
                      if (mustMatch) TrueConst
                      else
                        CheckVariantSet.one(arg, vidx, famArities): BoolExpr[B]
                    )(_ && _)
                  )
              case DataRepr.ZeroNat if params.isEmpty =>
                OptionT.some(
                  if (mustMatch) TrueConst
                  else EqualsNat(arg, DataRepr.ZeroNat)
                )
              case DataRepr.SuccNat if params.length == 1 =>
                bindingFreePatternBool(PrevNat(arg), params.head, mustMatch)
                  .map(
                    (if (mustMatch) TrueConst
                     else EqualsNat(arg, DataRepr.SuccNat): BoolExpr[B]) && _
                  )
              case _ =>
                OptionT.none
            }
          case Pattern.StrPat(_) | Pattern.Var(_) | Pattern.Named(_, _) |
              Pattern.Union(_, _) =>
            OptionT.none
        }
      result.value
    })

  def bindingFreeMatchGuardExpr(
      argExpr: Expr[B],
      pattern: Pat,
      guardExpr: Option[Expr[B]]
  ): F[Option[Expr[B]]] =
    bindingFreePatternBool(argExpr, pattern, mustMatch = false).value.map {
      _.map { patternBool =>
        guardExpr match {
          case Some(innerGuardExpr) =>
            If(patternBool, innerGuardExpr, FalseExpr)
          case None =>
            boolExprToExpr(patternBool)
        }
      }
    }

  // True when one of `matches` matches (their conditions hold the inner
  // guard), with the names it binds stored in `binderMutByName`.
  private def scopedGuardUnionMatchToExpr(
      matches: UnionMatch,
      binderMutByName: Map[Bindable, LocalAnonMut]
  ): Expr[B] = {
    def onSuccess(innerBinds: List[(Bindable, Expr[B])]): Expr[B] = {
      val bindUpdates =
        innerBinds.flatMap { case (name, expr) =>
          binderMutByName.get(name).map(_ -> expr)
        }
      setAll(bindUpdates, TrueExpr)
    }

    def loopMatches(
        items: List[
          (List[LocalAnonMut], BoolExpr[B], List[(Bindable, Expr[B])])
        ]
    ): Expr[B] =
      items match {
        case Nil =>
          FalseExpr
        case (preLets, cond, innerBinds) :: tail =>
          LetMut.bindAll(
            preLets,
            If(cond, onSuccess(innerBinds), loopMatches(tail))
          )
      }

    loopMatches(matches.toList)
  }

  private def buildScopedGuardSetup(
      argExpr: Expr[B],
      pattern: Pat,
      guardExpr: Option[Expr[B]]
  ): F[ScopedGuardSetup] = {
    val binderNames = pattern.names
    (
      makeAnon.map(LocalAnonMut(_)),
      binderNames.traverse(name => makeAnon.map(LocalAnonMut(_)).map(name -> _))
    ).tupled.map { case (argMut, binderMuts) =>
      val binderMutByName = binderMuts.toMap
      val extraPreLets = argMut :: binderMuts.map(_._2)
      val extraBinds =
        binderMuts.map { case (name, mut) => (name, mut: Expr[B]) }

      val candidateGuard: CandidateGuard =
        (outerBinds: List[(Bindable, Expr[B])]) => {
          val scopedArg =
            Let.bindNamed(retainReferencedBinds(argExpr, outerBinds), argExpr)
          // The inner guard reads the inner names from their mutable
          // locals, so set them first. Passing it to doesMatch as the
          // inner pattern's guard lets a failed inner guard move on to
          // the inner pattern's next match.
          val innerGuard: Option[CandidateGuard] =
            guardExpr.map {
              innerGuardExpr => (innerBinds: List[(Bindable, Expr[B])]) =>
                guardToBoolExpr(
                  Let.bindNamed(
                    retainReferencedBinds(
                      innerGuardExpr,
                      outerBinds ::: extraBinds
                    ),
                    innerGuardExpr
                  )
                ).map { innerGuardBool =>
                  innerBinds.foldRight(innerGuardBool) {
                    case ((name, expr), acc) =>
                      binderMutByName.get(name) match {
                        case Some(mut) => SetMut(mut, expr) && acc
                        case None      => acc
                      }
                  }
                }
            }

          doesMatch(argMut, pattern, false, None, innerGuard).flatMap {
            innerMatches =>
              val guardExpr =
                setAll(
                  (argMut, scopedArg) :: Nil,
                  scopedGuardUnionMatchToExpr(innerMatches, binderMutByName)
                )
              guardToBoolExpr(guardExpr)
          }
        }

      ScopedGuardSetup(candidateGuard, extraPreLets, extraBinds)
    }
  }

  // Legacy ordered compiler: compile each pattern into a BoolExpr and chain
  // Ifs. This preserves the semantics of non-orthogonal patterns.
  private def matchExprOrderedCheap(
      arg: CheapExpr[B],
      branches: NonEmptyList[MatchBranch],
      rootInlined: Option[InlinedStructRoot]
  ): F[Expr[B]] = {
    def recur(
        arg: CheapExpr[B],
        branches: NonEmptyList[MatchBranch]
    ): F[Expr[B]] = Defer[F].defer {
      val head = branches.head
      // Normalize to simplify list/string patterns while preserving
      // ordered semantics for non-orthogonal matches.
      val head1 = head.copy(pattern = normalizePattern(head.pattern))
      val guardSetupF =
        head1.guard match {
          case None =>
            Monad[F].pure((Option.empty[CandidateGuard], identity[UnionMatch]))
          case Some(BoolMatchBranchGuard(guardExpr)) =>
            Monad[F].pure(
              (
                Some((binds: List[(Bindable, Expr[B])]) =>
                  guardToBoolExpr(
                    Let.bindNamed(
                      retainReferencedBinds(guardExpr, binds),
                      guardExpr
                    )
                  )
                ),
                identity[UnionMatch]
              )
            )
          case Some(ScopedMatchBranchGuard(argExpr, pattern, guardExpr)) =>
            buildScopedGuardSetup(argExpr, pattern, guardExpr).map { setup =>
              val appendScopedBinds: UnionMatch => UnionMatch =
                _.map { case (preLets, cond, binds) =>
                  (
                    preLets ::: setup.extraPreLets,
                    cond,
                    binds ::: setup.extraBinds
                  )
                }

              (Some(setup.candidateGuard), appendScopedBinds)
            }
        }

      def loop(
          cbs: NonEmptyList[
            (List[LocalAnonMut], BoolExpr[B], List[(Bindable, Expr[B])])
          ]
      ): F[Expr[B]] =
        Defer[F].defer(cbs match {
          case NonEmptyList((b0, cond, binds), others) =>
            val thisBranch =
              Let.bindNamed(retainReferencedBinds(head1.rhs, binds), head1.rhs)

            val hasFallback = others.nonEmpty || branches.tail.nonEmpty
            val resF =
              if (hasFallback) {
                lazy val fallbackF: F[Expr[B]] =
                  others match {
                    case oh :: ot =>
                      loop(NonEmptyList(oh, ot))
                    case Nil =>
                      recur(arg, NonEmptyList.fromListUnsafe(branches.tail))
                  }
                fallbackF.map { fallback =>
                  cond match {
                    case TrueConst => thisBranch
                    case _         => If(cond, thisBranch, fallback)
                  }
                }
              } else {
                // this must be total, but we still need
                // to evaluate cond since it can have side effects.
                Monad[F].pure(always(cond, thisBranch))
              }

            resF.map(LetMut.bindAll(b0, _))
        })

      val mustMatchPattern = branches.tail.isEmpty && head1.guard.isEmpty
      guardSetupF.flatMap { case (candidateGuard, appendScopedBinds) =>
        val matches =
          if (needsBacktracking(head1.pattern, candidateGuard.isDefined))
            // only the names the body reads need to outlive the match
            backtrackingMatch(
              arg,
              head1.pattern,
              rootInlined,
              candidateGuard,
              Expr.referencesBindable(head1.rhs, _)
            )
          else
            doesMatch(
              arg,
              head1.pattern,
              mustMatchPattern,
              rootInlined,
              candidateGuard
            )
        matches
          .map(appendScopedBinds)
          .flatMap(loop)
      }
    }

    recur(arg, branches)
  }

  // Compile matches with the Maranget pattern-matrix algorithm:
  // 1) Represent branches as a matrix of patterns (rows) over occurrences.
  // 2) Pick a column, branch on its head constructors/literals.
  // 3) Specialize the matrix per case, and recurse; default to wildcards.
  // This yields a shared decision tree and may add local aliases to
  // reuse projections.
  //
  // Efficiency notes: compared to the ordered chain, the matrix compiler
  // shares tests across branches and avoids re-checking the scrutinee, which
  // tends to reduce redundant work for larger matches. This approach is the
  // standard state-of-the-art in ML-family compilers, but it is not
  // globally optimal: finding the minimal decision tree is hard, and the
  // quality depends on the column-selection heuristic.
  // See: https://compiler.club/compiling-pattern-matching/
  private def matchExprMatrixCheap(
      arg: CheapExpr[B],
      branches: NonEmptyList[MatchBranch],
      inlinedRoot: Option[InlinedStructRoot]
  ): F[Expr[B]] = {
    val rows0 = branches.map(MatchRow.fromBranch)

    // Matches have already passed totality checking, so the initial matrix
    // must match. We thread this through recursive submatrices so the last
    // remaining case can skip redundant checks.
    val topMustMatch = true

    // Materialize projection occurrences once per matrix scope so recursive
    // specializations reuse the projected value instead of rebuilding nested
    // GetEnumElement/GetStructElement trees.
    def materializeOccs(
        occs: List[CheapExpr[B]]
    ): F[(List[(LocalAnon, Expr[B])], List[CheapExpr[B]])] = {
      case class State(
          letsRev: List[(LocalAnon, Expr[B])],
          seen: Map[CheapExpr[B], LocalAnon],
          occsRev: List[CheapExpr[B]]
      )

      def shouldMaterialize(occ: CheapExpr[B]): Boolean =
        occ match {
          case _: GetEnumElement[?] | _: GetStructElement[?] => true
          case _                                             => false
        }

      occs
        .foldLeftM(State(Nil, Map.empty, Nil)) { (st, occ) =>
          if (!shouldMaterialize(occ))
            Monad[F].pure(st.copy(occsRev = occ :: st.occsRev))
          else
            st.seen.get(occ) match {
              case Some(existing) =>
                Monad[F].pure(st.copy(occsRev = existing :: st.occsRev))
              case None =>
                makeAnon.map { nm =>
                  val local = LocalAnon(nm)
                  State(
                    (local, occ) :: st.letsRev,
                    st.seen.updated(occ, local),
                    local :: st.occsRev
                  )
                }
            }
        }
        .map { st =>
          (st.letsRev.reverse, st.occsRev.reverse)
        }
    }

    // Compile a pattern matrix into Matchless Expr by building a decision tree.
    // rowsIn: matrix rows (each row has a pattern per column + rhs + binds)
    // occsIn: occurrences for each column (the scrutinee/projection expression)
    // Invariants: every row has the same arity, and
    // rowsIn.forall(r => r.pats.length == occsIn.length).
    // Also, rowsIn order matches source branch order (left-to-right).
    def compileRows(
        rowsIn: NonEmptyList[MatchRow[Pat]],
        occsIn: List[CheapExpr[B]],
        mustMatch: Boolean
    ): F[Expr[B]] =
      Defer[F].defer(materializeOccs(occsIn).flatMap {
        case (occLets, occsMemoed) =>
          val expanded =
            rowsIn.flatMap(normalizeRow(_, occsMemoed, arg, inlinedRoot))
          val (rowsNel, occs) = dropWildColumns(expanded, occsMemoed)

          val compiled: F[Expr[B]] =
            rowsNel match {
              case NonEmptyList(MatchRow(p0, g0, r0, b0), tail)
                  if p0.forall(_ == Pattern.WildCard) =>
                val rhsExpr = Let.bindNamed(b0, r0)
                g0 match {
                  case None =>
                    Monad[F].pure(rhsExpr)
                  case Some(guard) =>
                    val guardExpr = Let.bindNamed(b0, guard)
                    guardToBoolExpr(guardExpr).flatMap { guardCond =>
                      NonEmptyList.fromList(tail) match {
                        case Some(tailRows) =>
                          // A guarded wildcard row does not constrain the scrutinee shape;
                          // if this matrix must match, then when the guard is false the tail
                          // must still be total.
                          compileRows(tailRows, occs, mustMatch).map {
                            fallback =>
                              If(guardCond, rhsExpr, fallback)
                          }
                        case None =>
                          // totality checking rejects this shape; keep defensive
                          // fallback behavior in case malformed TypedExpr reaches here.
                          Monad[F].pure(If(guardCond, rhsExpr, UnitExpr))
                      }
                    }
                }
              case _ =>
                val (colIdx, sigs) = chooseColumnByScore(rowsNel)
                val rows = rowsNel.toList

                val occ = occs(colIdx)

                val defaultRows =
                  NonEmptyList.fromList(
                    rows
                      .mapFilter(r =>
                        if r.pats(colIdx) == Pattern.WildCard then
                          Some(r.patchPats(colIdx, Nil))
                        else None
                      )
                  )

                val defaultOccs = occs.patch(colIdx, Nil, 1)

                // Build the Matchless condition + specialized submatrix for one case.
                def buildCase(
                    sig: HeadSig,
                    caseMustMatch: Boolean
                ): F[
                  (
                      BoolExpr[B],
                      List[LocalAnonMut],
                      List[MatchRow[Pat]],
                      List[CheapExpr[B]]
                  )
                ] =
                  sig match {
                    case EnumSig(_, v, s, f) =>
                      val (newRows, keepOffsets) =
                        minimizeSpecializedRows(sig, rows, colIdx, s)
                      val fields =
                        keepOffsets.map(i => GetEnumElement(occ, v, i, s, f))
                      val newOccs = occs.patch(colIdx, fields, 1)
                      val cond =
                        if (caseMustMatch) TrueConst
                        else CheckVariantSet.one(occ, v, f)
                      Monad[F].pure(
                        (
                          cond,
                          Nil,
                          newRows,
                          newOccs
                        )
                      )
                    case StructSig(_, s) =>
                      val (newRows, keepOffsets) =
                        minimizeSpecializedRows(sig, rows, colIdx, s)
                      val occInline =
                        rootInlinedForOcc(occ, arg, inlinedRoot)
                      val fields = keepOffsets.map(i =>
                        projectStructOccurrence(occ, i, s, occInline)
                      )
                      val newOccs = occs.patch(colIdx, fields, 1)
                      Monad[F].pure((TrueConst, Nil, newRows, newOccs))
                    case LitSig(lit) =>
                      val (newRows, _) =
                        minimizeSpecializedRows(sig, rows, colIdx, 0)
                      val newOccs = occs.patch(colIdx, Nil, 1)
                      val cond =
                        if (caseMustMatch) TrueConst
                        else Compare.literal(occ, CompareRel.Eq, lit)
                      Monad[F].pure((cond, Nil, newRows, newOccs))
                    case ZeroSig =>
                      val (newRows, _) =
                        minimizeSpecializedRows(sig, rows, colIdx, 0)
                      val newOccs = occs.patch(colIdx, Nil, 1)
                      val cond =
                        if (caseMustMatch) TrueConst
                        else EqualsNat(occ, DataRepr.ZeroNat)
                      Monad[F].pure(
                        (cond, Nil, newRows, newOccs)
                      )
                    case SuccSig =>
                      val (newRows, keepOffsets) =
                        minimizeSpecializedRows(sig, rows, colIdx, 1)
                      if (keepOffsets.nonEmpty)
                        makeAnon.map { nm =>
                          val mut = LocalAnonMut(nm)
                          val setPrev = SetMut(mut, PrevNat(occ))
                          val cond =
                            if (caseMustMatch) setPrev
                            else EqualsNat(occ, DataRepr.SuccNat) && setPrev
                          val newOccs = occs.patch(colIdx, mut :: Nil, 1)
                          (cond, mut :: Nil, newRows, newOccs)
                        }
                      else {
                        val cond =
                          if (caseMustMatch) TrueConst
                          else EqualsNat(occ, DataRepr.SuccNat)
                        Monad[F].pure(
                          (cond, Nil, newRows, occs.patch(colIdx, Nil, 1))
                        )
                      }
                  }

                enum OrderedLiteralKind derives CanEqual {
                  case IntKind, CharKind
                }

                def orderedLiteralKind(lit: Lit): Option[OrderedLiteralKind] =
                  lit match {
                    case Lit.Integer(_) => Some(OrderedLiteralKind.IntKind)
                    case Lit.Chr(_)     => Some(OrderedLiteralKind.CharKind)
                    case _              => None
                  }

                def orderedLiteralCompare(
                    kind: OrderedLiteralKind,
                    left: Lit,
                    right: Lit
                ): Int =
                  kind match {
                    case OrderedLiteralKind.IntKind =>
                      (left, right) match {
                        case (Lit.Integer(l), Lit.Integer(r)) =>
                          l.compareTo(r)
                        case _ =>
                          // $COVERAGE-OFF$
                          throw new IllegalStateException(
                            s"unexpected Int literal comparison: left=$left, right=$right"
                          )
                        // $COVERAGE-ON$
                      }
                    case OrderedLiteralKind.CharKind =>
                      (left, right) match {
                        case (l: Lit.Chr, r: Lit.Chr) =>
                          java.lang.Integer
                            .compare(l.toCodePoint, r.toCodePoint)
                        case _ =>
                          // $COVERAGE-OFF$
                          throw new IllegalStateException(
                            s"unexpected Char literal comparison: left=$left, right=$right"
                          )
                        // $COVERAGE-ON$
                      }
                  }

                def literalTreeLits(
                    sigs: List[HeadSig]
                ): Option[NonEmptyList[Lit]] =
                  if (sigs.length < LiteralTreeMinCases) None
                  else {
                    for {
                      literals <- sigs.traverse {
                        case LitSig(lit) => Some(lit)
                        case _           => None
                      }
                      nel <- NonEmptyList.fromList(literals)
                      kind <- orderedLiteralKind(nel.head)
                      if nel.forall(lit =>
                        orderedLiteralKind(lit).contains(kind)
                      )
                    } yield {
                      val sorted = nel.toList.sortWith { (left, right) =>
                        orderedLiteralCompare(kind, left, right) < 0
                      }
                      NonEmptyList.fromListUnsafe(sorted)
                    }
                  }

                // Compile cases in order, with a default branch for wildcards.
                def compileCases(
                    sigs: List[HeadSig],
                    mustMatch: Boolean
                ): F[Expr[B]] =
                  Defer[F].defer(sigs match {
                    case Nil =>
                      defaultRows match {
                        case Some(defaults) =>
                          compileRows(defaults, defaultOccs, mustMatch)
                        case None =>
                          Monad[F].pure(UnitExpr)
                      }
                    case sig :: rest =>
                      val caseMustMatch =
                        mustMatch &&
                          rest.isEmpty &&
                          defaultRows.isEmpty
                      buildCase(sig, caseMustMatch).flatMap {
                        case (cond, preLets, newRows, newOccs) =>
                          NonEmptyList.fromList(newRows) match {
                            case None => compileCases(rest, mustMatch)
                            case Some(newRowsNel) =>
                              val subMustMatch =
                                mustMatch
                              compileRows(newRowsNel, newOccs, subMustMatch)
                                .flatMap { thenExpr =>
                                  cond match {
                                    case TrueConst =>
                                      Monad[F].pure(
                                        LetMut.bindAll(preLets, thenExpr)
                                      )
                                    case _ =>
                                      val hasElse =
                                        rest.nonEmpty || defaultRows.nonEmpty

                                      val branchF: F[Expr[B]] =
                                        if (!hasElse)
                                          if (mustMatch)
                                            Monad[F]
                                              .pure(always(cond, thenExpr))
                                          else
                                            Monad[F].pure(
                                              If(cond, thenExpr, UnitExpr)
                                            )
                                        else
                                          compileCases(rest, mustMatch).map {
                                            elseExpr =>
                                              If(cond, thenExpr, elseExpr)
                                          }

                                      branchF.map(LetMut.bindAll(preLets, _))
                                  }
                                }
                          }
                      }
                  })

                def compileLiteralTreeCases(
                    sortedLits: NonEmptyList[Lit],
                    mustMatch: Boolean
                ): F[Expr[B]] = {
                  def compileLiteralCase(lit: Lit): F[(Lit, Expr[B])] = {
                    val (newRows, _) =
                      minimizeSpecializedRows(LitSig(lit), rows, colIdx, 0)
                    val newOccs = occs.patch(colIdx, Nil, 1)
                    // Sorting only changes test order; specialization by `lit`
                    // still selects the exact original rows/rhs for that literal.
                    NonEmptyList.fromList(newRows) match {
                      case Some(newRowsNel) =>
                        compileRows(newRowsNel, newOccs, mustMatch).map(
                          (lit, _)
                        )
                      case None =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected literal specialization rows for $lit in $sigs"
                        )
                      // $COVERAGE-ON$
                    }
                  }

                  def fallbackExpr: F[Expr[B]] =
                    // Wildcard rows become `defaultRows` and represent `_`.
                    // We compile those once here as the shared fallback path.
                    defaultRows match {
                      case Some(defaults) =>
                        compileRows(defaults, defaultOccs, mustMatch)
                      case None =>
                        Monad[F].pure(UnitExpr)
                    }

                  def buildTree(
                      lits: Vector[(Lit, Expr[B])],
                      fallback: Expr[B]
                  ): Expr[B] =
                    if (lits.isEmpty) fallback
                    else if (lits.length == 1) {
                      val (lit, thenExpr) = lits.head
                      If(
                        Compare.literal(occ, CompareRel.Eq, lit),
                        thenExpr,
                        fallback
                      )
                    } else {
                      // Keep the left branch as all literals <= pivot.
                      val leftSize = (lits.length + 1) / 2
                      val pivot = lits(leftSize - 1)._1
                      val leftTree = buildTree(lits.take(leftSize), fallback)
                      val rightTree = buildTree(lits.drop(leftSize), fallback)
                      If(
                        Compare.literal(occ, CompareRel.Lte, pivot),
                        leftTree,
                        rightTree
                      )
                    }

                  (sortedLits.traverse(compileLiteralCase), fallbackExpr).mapN {
                    (compiledLits, fallback) =>
                      buildTree(compiledLits.toList.toVector, fallback)
                  }
                }

                def enumSwitchData(
                    sigs: List[HeadSig]
                ): Option[(List[Int], NonEmptyList[HeadSig.EnumSig])] =
                  NonEmptyList.fromList(sigs).flatMap { nel =>
                    nel
                      .traverse {
                        case enumSig @ EnumSig(_, _, _, _) =>
                          Some(enumSig)
                        case _ =>
                          None
                      }
                      .flatMap { enumSigs =>
                        val famArities = enumSigs.head.famArities
                        if (
                          (enumSigs.length >= SwitchVariantMinCases) &&
                          enumSigs.forall(_.famArities == famArities)
                        ) Some((famArities, enumSigs))
                        else None
                      }
                  }

                def compileSwitchCases(
                    famArities: List[Int],
                    enumSigs: NonEmptyList[HeadSig.EnumSig],
                    mustMatch: Boolean
                ): F[Expr[B]] = {
                  def compileCase(
                      enumSig: HeadSig.EnumSig
                  ): F[(Int, Expr[B])] =
                    enumSig match {
                      case EnumSig(_, variant, arity, _) =>
                        val (newRows, keepOffsets) =
                          minimizeSpecializedRows(enumSig, rows, colIdx, arity)
                        val fields = keepOffsets.map(i =>
                          GetEnumElement(occ, variant, i, arity, famArities)
                        )
                        val newOccs = occs.patch(colIdx, fields, 1)

                        NonEmptyList.fromList(newRows) match {
                          case None => Monad[F].pure((variant, UnitExpr))
                          case Some(newRowsNel) =>
                            val subMustMatch = mustMatch
                            compileRows(newRowsNel, newOccs, subMustMatch).map {
                              (variant, _)
                            }
                        }
                    }

                  val hasAllVariants = enumSigs.length == famArities.length
                  val defaultExprF: F[Option[Expr[B]]] =
                    defaultRows match {
                      case Some(defaults) =>
                        compileRows(defaults, defaultOccs, mustMatch).map(
                          Some(_)
                        )
                      case None =>
                        if (!mustMatch && !hasAllVariants)
                          Monad[F].pure(Some(UnitExpr))
                        else Monad[F].pure(None)
                    }

                  (enumSigs.traverse(compileCase), defaultExprF).mapN {
                    (compiledCases, defaultExpr) =>
                      SwitchVariant(
                        occ,
                        famArities,
                        compiledCases,
                        defaultExpr
                      )
                  }
                }

                literalTreeLits(sigs) match {
                  case Some(sortedLits) =>
                    compileLiteralTreeCases(sortedLits, mustMatch)
                  case None =>
                    enumSwitchData(sigs) match {
                      case Some((famArities, enumSigs)) =>
                        compileSwitchCases(famArities, enumSigs, mustMatch)
                      case None =>
                        compileCases(sigs, mustMatch)
                    }
                }
            }

          compiled.map(Let.bindAnons(occLets, _))
      })

    compileRows(rows0, arg :: Nil, topMustMatch)
  }

  // Use the matrix compiler for an orthogonal prefix and fall back to the
  // ordered compiler for a non-orthogonal suffix (string/list search
  // semantics). A small threshold avoids overhead on tiny matches.
  private def exprWeight(expr: Expr[B]): Int = {
    def loopExpr(e: Expr[B]): Int =
      e match {
        case Lambda(captures, _, _, body) =>
          1 + captures.iterator.map(loopExpr).sum + loopExpr(body)
        case WhileExpr(cond, effectExpr, _) =>
          1 + loopBool(cond) + loopExpr(effectExpr)
        case App(fn, args) =>
          1 + loopExpr(fn) + args.iterator.map(loopExpr).sum
        case Let(_, value, in) =>
          1 + loopExpr(value) + loopExpr(in)
        case LetMut(_, in) =>
          1 + loopExpr(in)
        case If(cond, thenExpr, elseExpr) =>
          1 + loopBool(cond) + loopExpr(thenExpr) + loopExpr(elseExpr)
        case SwitchVariant(on, _, cases, default) =>
          1 + loopExpr(on) + cases.iterator.map { case (_, branch) =>
            loopExpr(branch)
          }.sum + default.fold(0)(loopExpr)
        case Always(cond, thenExpr) =>
          1 + loopBool(cond) + loopExpr(thenExpr)
        case PrevNat(of) =>
          1 + loopExpr(of)
        case _: CheapExpr[?] | MakeEnum(_, _, _) | MakeStruct(_) | ZeroNat |
            SuccNat =>
          1
      }

    def loopBool(b: BoolExpr[B]): Int =
      b match {
        case Compare(_, left, _, right) =>
          1 + loopExpr(left) + loopExpr(right)
        case EqualsNat(expr, _) =>
          1 + loopExpr(expr)
        case And(left, right) =>
          1 + loopBool(left) + loopBool(right)
        case CheckVariantSet(expr, _, _, _) =>
          1 + loopExpr(expr)
        case SetMut(_, expr) =>
          1 + loopExpr(expr)
        case LetBool(_, value, in) =>
          1 + loopExpr(value) + loopBool(in)
        case LetMutBool(_, in) =>
          1 + loopBool(in)
        case TrueConst =>
          1
      }

    loopExpr(expr)
  }

  private def isTotalFallbackPattern(
      p: Pat
  ): Boolean =
    maybeSimple(normalizePattern(p)).nonEmpty

  private def matrixFallbackMultiplicity(
      branches: NonEmptyList[MatchBranch]
  ): Int = {
    case class TaggedRow[+P](row: MatchRow[P], isFallback: Boolean)

    def dropWildColumnsTagged(
        rows: NonEmptyList[TaggedRow[HeadPat]],
        occs: List[CheapExpr[B]]
    ): (NonEmptyList[TaggedRow[HeadPat]], List[CheapExpr[B]]) = {
      val keepIdxs = occs.indices.filter { idx =>
        rows.exists(tr => tr.row.pats(idx) != Pattern.WildCard)
      }.toList

      if (keepIdxs.length == occs.length) (rows, occs)
      else {
        val newRows = rows.map { tr =>
          val ps = keepIdxs.map(tr.row.pats(_))
          tr.copy(row = tr.row.copy(pats = ps))
        }
        val newOccs = keepIdxs.map(occs(_))
        (newRows, newOccs)
      }
    }

    def specializeTaggedRows(
        sig: HeadSig,
        rows: List[TaggedRow[HeadPat]],
        colIdx: Int,
        arity: Int
    ): List[TaggedRow[Pat]] =
      rows.flatMap { tr =>
        specializeRows(sig, tr.row :: Nil, colIdx, arity)
          .map(r => TaggedRow(r, tr.isFallback))
      }

    val dummyMut: LocalAnonMut = LocalAnonMut(Long.MinValue)

    def minimizeAlreadySpecializedTaggedRows(
        rows: List[TaggedRow[Pat]],
        colIdx: Int,
        arity: Int
    ): (List[TaggedRow[Pat]], List[Int]) = {
      val keepOffsets = specializedKeepOffsets(rows.map(_.row), colIdx, arity)
      if (keepOffsets.length == arity) (rows, keepOffsets)
      else {
        val trimmedRows = rows.map { tr =>
          tr.copy(
            row = tr.row.copy(
              pats = trimSpecializedPats(
                tr.row.pats,
                colIdx,
                arity,
                keepOffsets
              )
            )
          )
        }
        (trimmedRows, keepOffsets)
      }
    }

    def minimizeSpecializedTaggedRows(
        sig: HeadSig,
        rows: List[TaggedRow[HeadPat]],
        colIdx: Int,
        arity: Int
    ): (List[TaggedRow[Pat]], List[Int]) =
      minimizeAlreadySpecializedTaggedRows(
        specializeTaggedRows(sig, rows, colIdx, arity),
        colIdx,
        arity
      )

    def specializeTaggedCase(
        sig: HeadSig,
        rows: List[TaggedRow[HeadPat]],
        occ: CheapExpr[B],
        occs: List[CheapExpr[B]],
        colIdx: Int
    ): (List[TaggedRow[Pat]], List[CheapExpr[B]]) =
      sig match {
        case EnumSig(_, v, s, f) =>
          val (newRows, keepOffsets) =
            minimizeSpecializedTaggedRows(sig, rows, colIdx, s)
          val fields = keepOffsets.map(i => GetEnumElement(occ, v, i, s, f))
          (newRows, occs.patch(colIdx, fields, 1))
        case StructSig(_, s) =>
          val (newRows, keepOffsets) =
            minimizeSpecializedTaggedRows(sig, rows, colIdx, s)
          val fields = keepOffsets.map(i => GetStructElement(occ, i, s))
          (newRows, occs.patch(colIdx, fields, 1))
        case LitSig(_) | ZeroSig =>
          val newRows = specializeTaggedRows(sig, rows, colIdx, 0)
          (newRows, occs.patch(colIdx, Nil, 1))
        case SuccSig =>
          val newRows = specializeTaggedRows(sig, rows, colIdx, 1)
          (newRows, occs.patch(colIdx, dummyMut :: Nil, 1))
      }

    def compileRowsCount(
        rowsIn: NonEmptyList[TaggedRow[Pat]],
        occsIn: List[CheapExpr[B]],
        mustMatch: Boolean
    ): Int = {
      val expanded = rowsIn.flatMap { tr =>
        normalizeRow(tr.row, occsIn, dummyMut, None)
          .map(row => tr.copy(row = row))
      }
      val (rowsNel, occs) = dropWildColumnsTagged(expanded, occsIn)

      rowsNel match {
        case NonEmptyList(TaggedRow(MatchRow(p0, g0, _, _), isFallback), tail)
            if p0.forall(_ == Pattern.WildCard) =>
          val thisLeaf = if (isFallback) 1 else 0
          g0 match {
            case None =>
              thisLeaf
            case Some(_) =>
              NonEmptyList.fromList(tail) match {
                case Some(tailRows) =>
                  thisLeaf + compileRowsCount(tailRows, occs, mustMatch = false)
                case None =>
                  thisLeaf
              }
          }
        case _ =>
          val (colIdx, sigs) = chooseColumnByScore(rowsNel.map(_.row))
          val rows = rowsNel.toList
          val occ = occs(colIdx)
          val defaultRows =
            NonEmptyList.fromList(
              rows.mapFilter { tr =>
                if (tr.row.pats(colIdx) == Pattern.WildCard)
                  Some(tr.copy(row = tr.row.patchPats(colIdx, Nil)))
                else None
              }
            )
          val defaultOccs = occs.patch(colIdx, Nil, 1)

          def compileCasesCount(
              sigs: List[HeadSig],
              mustMatch: Boolean
          ): Int =
            sigs match {
              case Nil =>
                defaultRows match {
                  case Some(defaults) =>
                    compileRowsCount(defaults, defaultOccs, mustMatch)
                  case None =>
                    0
                }
              case sig :: rest =>
                val (newRows, newOccs) =
                  specializeTaggedCase(sig, rows, occ, occs, colIdx)
                NonEmptyList.fromList(newRows) match {
                  case None             => compileCasesCount(rest, mustMatch)
                  case Some(newRowsNel) =>
                    val subMustMatch =
                      mustMatch && newRowsNel.forall(_.row.guard.isEmpty)
                    val thenCount =
                      compileRowsCount(newRowsNel, newOccs, subMustMatch)
                    val hasElse = rest.nonEmpty || defaultRows.nonEmpty
                    if (hasElse) thenCount + compileCasesCount(rest, mustMatch)
                    else thenCount
                }
            }

          compileCasesCount(sigs, mustMatch)
      }
    }

    val rows0 = branches.zipWithIndex.map { case (branch, idx) =>
      TaggedRow(MatchRow.fromBranch(branch), idx == branches.length - 1)
    }
    compileRowsCount(
      rows0,
      Local(Identifier.Name("bsts_fallback_probe")) :: Nil,
      mustMatch = true
    )
  }

  private def shouldPreferOrderedTerminalFallback(
      branches: NonEmptyList[MatchBranch]
  ): Boolean = {
    val MinRhsWeight = 20
    val hasTerminalFallback =
      branches.tail.nonEmpty &&
        branches.last.guard.isEmpty &&
        isTotalFallbackPattern(branches.last.pattern)

    hasTerminalFallback &&
    exprWeight(branches.last.rhs) >= MinRhsWeight &&
    matrixFallbackMultiplicity(branches) > 1
  }

  def matchExpr(
      arg: Expr[B],
      tmp: F[Long],
      branches: NonEmptyList[MatchBranch]
  ): F[Expr[B]] = {
    // Pattern bindings are made in sequence and read the scrutinee, so the
    // scrutinee must not read a name a pattern binds (`match t: case
    // Node(t, r)`): such a scrutinee is bound to an anonymous local first.
    lazy val rebound: Set[Bindable] =
      branches.toList.iterator.flatMap { branch =>
        branch.pattern.names.iterator ++ (branch.guard match {
          case Some(ScopedMatchBranchGuard(_, guardPat, _)) =>
            guardPat.names.iterator
          case _ =>
            Iterator.empty
        })
      }.toSet

    def bindsWholeRoot(
        p: Pat
    ): Boolean =
      p match {
        case Pattern.Var(_) | Pattern.Named(_, _) => true
        case Pattern.Annotation(inner, _)         => bindsWholeRoot(inner)
        case Pattern.Union(h, tail)               =>
          bindsWholeRoot(h) && tail.forall(bindsWholeRoot)
        case _ => false
      }

    val wholeRootBindBranches =
      branches.toList.count(branch => bindsWholeRoot(branch.pattern))

    // Heuristic: only pay the matrix setup cost if we can prune a few
    // orthogonal cases before falling back.
    val orthoThreshold = 4

    // Is p the pattern of the Predef constructor cname with no params?
    def isPredefNullary(p: Pat, cname: Constructor): Boolean =
      p match {
        case Pattern.PositionalStruct(rc, Nil) =>
          (rc.pack == PackageName.PredefName) && (rc.cons == cname)
        case _ =>
          false
      }

    def boolSelectorBranches(
        bs: NonEmptyList[MatchBranch]
    ): Option[(Expr[B], Expr[B])] = {
      val trueCons = PredefNames.True
      val falseCons = PredefNames.False

      def normalizedNoNames(
          p: Pat
      ): Option[Pat] = {
        val p1 = normalizePattern(p)
        if (p1.names.isEmpty) Some(p1)
        else None
      }

      def isTrue(p: Pat): Boolean =
        isPredefNullary(p, trueCons)

      def isFalseOrWild(
          p: Pat
      ): Boolean =
        isPredefNullary(p, falseCons) || (p == Pattern.WildCard)

      bs.toList match {
        case MatchBranch(p1, None, ifTrue) :: MatchBranch(
              p2,
              None,
              ifFalse
            ) :: Nil =>
          (normalizedNoNames(p1), normalizedNoNames(p2)) match {
            case (Some(np1), Some(np2)) if isTrue(np1) && isFalseOrWild(np2) =>
              Some((ifTrue, ifFalse))
            case (Some(np1), Some(np2))
                if isPredefNullary(np1, falseCons) && (
                  isTrue(np2) || (np2 == Pattern.WildCard)
                ) =>
              Some((ifFalse, ifTrue))
            case _ =>
              None
          }
        case _ =>
          None
      }
    }

    def comparisonSelectorBranches(
        selectorExpr: Expr[B],
        bs: NonEmptyList[MatchBranch]
    ): Option[F[Expr[B]]] = {
      val ltCons = PredefNames.LT
      val eqCons = PredefNames.EQ
      val gtCons = PredefNames.GT

      def normalizedNoNames(
          p: Pat
      ): Option[Pat] = {
        val p1 = normalizePattern(p)
        if (p1.names.isEmpty) Some(p1)
        else None
      }

      def patternVariants(
          p: Pat
      ): Option[Set[Int]] =
        p match {
          case Pattern.WildCard =>
            Some(comparisonTrueVariants)
          case _ if isPredefNullary(p, ltCons) =>
            Some(Set(0))
          case _ if isPredefNullary(p, eqCons) =>
            Some(Set(1))
          case _ if isPredefNullary(p, gtCons) =>
            Some(Set(2))
          case Pattern.Union(head, tail) =>
            (head :: tail.toList)
              .traverse(patternVariants)
              .map(_.foldLeft(Set.empty[Int])(_ union _))
          case _ =>
            None
        }

      def literalBoolValue(expr: Expr[B]): Option[Boolean] =
        expr match {
          case TrueExpr  => Some(true)
          case FalseExpr => Some(false)
          case _         => None
        }

      val trueVariantsOpt =
        bs.toList
          .foldLeft(Option((comparisonTrueVariants, Set.empty[Int]))) {
            case (accOpt, MatchBranch(pattern, None, rhs)) =>
              for {
                acc <- accOpt
                (remaining, trueVariants) = acc
                normalized <- normalizedNoNames(pattern)
                variants <- patternVariants(normalized)
                branchValue <- literalBoolValue(rhs)
              } yield {
                val covered = remaining intersect variants
                val nextTrueVariants =
                  if (branchValue) trueVariants union covered else trueVariants
                (remaining diff covered, nextTrueVariants)
              }
            case _ =>
              None
          }
          .collect {
            case (remaining, trueVariants) if remaining.isEmpty =>
              trueVariants
          }

      for {
        trueVariants <- trueVariantsOpt
        (domain, left, right) <- cmpBuiltinArgs(selectorExpr)
      } yield {
        comparisonObservation(trueVariants) match {
          case Left(value) =>
            lowerConstantBool(value)
          case Right(rel) =>
            lowerBooleanCompare(domain, left, rel, right)
        }
      }
    }

    // A guard sees a pattern's matches in backtracking order, where the
    // arms of an earlier union vary slower than those of a later one. The
    // matrix compiler splits a nested union only when it specializes that
    // column, so with two unions it tries their arms in an order its
    // column choice picks, which later branches can change. With one
    // union, or no guard, every order finds the same first match.
    def guardSeesSeveralUnions(branch: MatchBranch): Boolean =
      branch.guard.nonEmpty && (unionCount(branch.pattern) > 1)

    def maybeMatrix(
        arg: CheapExpr[B],
        branches: NonEmptyList[MatchBranch],
        rootInlined: Option[InlinedStructRoot]
    ): F[Expr[B]] =
      if (
        branches.exists(b => b.hasScopedGuard || guardSeesSeveralUnions(b)) ||
        shouldPreferOrderedTerminalFallback(branches)
      )
        matchExprOrderedCheap(arg, branches, rootInlined)
      else
        matchExprMatrixCheap(arg, branches, rootInlined)

    def compileWithCheapArg(
        arg: CheapExpr[B],
        branches: NonEmptyList[MatchBranch],
        rootInlined: Option[InlinedStructRoot]
    ): F[Expr[B]] = Defer[F].defer {
      boolSelectorBranches(branches) match {
        case Some((ifTrue, ifFalse)) =>
          guardToBoolExpr(arg).map(If(_, ifTrue, ifFalse))
        case None =>
          val (orthoPrefix, nonOrthoSuffix) =
            branches.toList.span(branch => !isNonOrthogonal(branch.pattern))
          val maybeNonOrthoSuffix = NonEmptyList.fromList(nonOrthoSuffix)

          maybeNonOrthoSuffix match {
            case None =>
              maybeMatrix(arg, branches, rootInlined)
            case Some(suffixNel) if orthoPrefix.length >= orthoThreshold =>
              matchExprOrderedCheap(arg, suffixNel, rootInlined).flatMap {
                fallbackExpr =>
                  val combinedNel = NonEmptyList.ofInitLast(
                    orthoPrefix,
                    MatchBranch(Pattern.WildCard, None, fallbackExpr)
                  )
                  compileWithCheapArg(arg, combinedNel, rootInlined)
              }
            case _ =>
              matchExprOrderedCheap(arg, branches, rootInlined)
          }
      }
    }

    val maybeBoolBranches = boolSelectorBranches(branches)
    val maybeComparisonBranches = comparisonSelectorBranches(arg, branches)

    def compileWithoutInlining: F[Expr[B]] =
      maybeBoolBranches match {
        case Some((ifTrue, ifFalse)) =>
          guardToBoolExpr(arg).map(If(_, ifTrue, ifFalse))
        case None =>
          maybeComparisonBranches.getOrElse {
            maybeMemo(
              arg,
              tmp,
              cheap => !rebound.exists(Expr.referencesBindable(cheap, _))
            ) { (arg: CheapExpr[B]) =>
              compileWithCheapArg(arg, branches, None)
            }
          }
      }

    // phase-1 policy: if multiple branches bind the whole root, keep eager root allocation
    if (
      wholeRootBindBranches > 1 || maybeBoolBranches.nonEmpty || maybeComparisonBranches.nonEmpty
    )
      compileWithoutInlining
    else {
      prepareInlinedStructRoot(arg, rebound).flatMap {
        case Some((argLets, inlinedRoot)) =>
          makeAnon
            .map(LocalAnon(_))
            .flatMap { rootOcc =>
              compileWithCheapArg(rootOcc, branches, Some(inlinedRoot))
            }
            .map(Let.bindAnons(argLets, _))
        case None =>
          compileWithoutInlining
      }
    }
  }
}
