package dev.bosatsu

/** This is a scala port of the example of Hindley Milner inference here:
  * http://dev.stephendiehl.com/fun/006_hindley_milner.html
  */

import cats.implicits._
import cats.data.NonEmptyList
import cats.Applicative
import scala.collection.immutable.SortedSet
import dev.bosatsu.rankn.Type
import dev.bosatsu.Declaration.MatchKind

import Identifier.{Bindable, Constructor}

sealed abstract class Expr[T] derives CanEqual {
  def tag: T

  /** All the free variables in this expression in order encountered and with
    * duplicates (to see how often they appear)
    */
  lazy val freeVarsDup: List[Bindable] = {
    import Expr._
    // nearly identical code to TypedExpr.freeVarsDup, bugs should be fixed in both places
    this match {
      case Generic(_, expr) =>
        expr.freeVarsDup
      case Annotation(t, _, _) =>
        t.freeVarsDup
      case Local(ident, _) =>
        ident :: Nil
      case Global(_, _, _) =>
        Nil
      case Lambda(args, res, _) =>
        val nameSet = args.toList.iterator.map(_._1).toSet
        res.freeVarsDup.filterNot(nameSet)
      case app @ App(fn, args, _) =>
        Expr.flattenApp2(app) match {
          case Some((steps, last)) =>
            var acc = last.freeVarsDup
            val rev = steps.toList.reverseIterator
            while (rev.hasNext) {
              val step = rev.next()
              acc = step.fn.freeVarsDup ::: step.arg.freeVarsDup ::: acc
            }
            acc
          case None =>
            fn.freeVarsDup ::: args.reduceMap(_.freeVarsDup)
        }
      case Let(arg, argE, in, rec, _) =>
        val argFree0 = argE.freeVarsDup
        val argFree =
          if (rec.isRecursive) {
            argFree0.filterNot(_ == arg)
          } else argFree0

        argFree ::: (in.freeVarsDup.filterNot(_ == arg))
      case Literal(_, _) =>
        Nil
      case Match(arg, branches, _) =>
        val argFree = arg.freeVarsDup

        val branchFrees = branches.toList.map { branch =>
          val outerBinds = branch.pattern.names.toSet
          val bodyBinds = branch.allBindings.toSet
          branch.guardNode match {
            case None =>
              branch.expr.freeVarsDup.filterNot(bodyBinds)
            case Some(BoolGuard(guardExpr)) =>
              val guardFree = guardExpr.freeVarsDup.filterNot(outerBinds)
              val bodyFree = branch.expr.freeVarsDup.filterNot(bodyBinds)
              guardFree ::: bodyFree
            case Some(MatchGuard(argExpr, pattern, guardOpt, _)) =>
              val innerBinds = pattern.names.toSet
              val argFree = argExpr.freeVarsDup.filterNot(outerBinds)
              val innerGuardFree =
                guardOpt.fold(Nil: List[Bindable]) { innerGuard =>
                  innerGuard.freeVarsDup.filterNot(
                    outerBinds | innerBinds
                  )
                }
              val bodyFree = branch.expr.freeVarsDup.filterNot(bodyBinds)
              argFree ::: innerGuardFree ::: bodyFree
          }
        }
        // we can only take one branch, so count the max on each branch:
        val branchFreeMax = branchFrees.zipWithIndex
          .flatMap { case (names, br) => names.map((_, br)) }
          // these groupBys are okay because we sort at the end
          .groupBy(identity) // group-by-name x branch
          .map { case ((name, branch), names) => (names.length, branch, name) }
          .groupBy(_._3) // group by just the name now
          .toList
          .flatMap { case (_, vs) =>
            val (cnt, branch, name) = vs.maxBy(_._1)
            List.fill(cnt)((branch, name))
          }
          .sorted
          .map(_._2)

        argFree ::: branchFreeMax
    }
  }

  lazy val globals: Set[Expr.Global[T]] = {
    import Expr._
    this match {
      case Generic(_, expr) =>
        expr.globals
      case Annotation(t, _, _) =>
        t.globals
      case Local(_, _)         => Set.empty
      case g @ Global(_, _, _) => Set.empty + g
      case Lambda(_, res, _)   => res.globals
      case app: App[T]         =>
        // Infix chains can be deep in either argument. Applications do
        // not bind names, so visit their leaves in function/argument order.
        var pending: List[Expr[T]] = app :: Nil
        var acc = Set.empty[Global[T]]
        while (pending.nonEmpty) {
          val current = pending.head
          pending = pending.tail
          current match {
            case App(fn, args, _) => pending = fn :: (args.toList ::: pending)
            case other            => acc = acc | other.globals
          }
        }
        acc
      case Let(_, argE, in, _, _) =>
        argE.globals | in.globals
      case Literal(_, _)           => Set.empty
      case Match(arg, branches, _) =>
        arg.globals | branches.foldMap { branch =>
          branch.foldGuardExpr(Set.empty[Expr.Global[T]]) {
            case (acc, guardExpr) => acc | guardExpr.globals
          } | branch.expr.globals
        }
    }
  }

  def replaceTag(t: T): Expr[T] = {
    import Expr._
    this match {
      case g @ Generic(_, e)       => g.copy(in = e.replaceTag(t))
      case a @ Annotation(_, _, _) => a.copy(tag = t)
      case l @ Local(_, _)         => l.copy(tag = t)
      case g @ Global(_, _, _)     => g.copy(tag = t)
      case l @ Lambda(_, _, _)     => l.copy(tag = t)
      case a @ App(_, _, _)        => a.copy(tag = t)
      case l @ Let(_, _, _, _, _)  => l.copy(tag = t)
      case l @ Literal(_, _)       => l.copy(tag = t)
      case m @ Match(_, _, _)      => m.copy(tag = t)
    }
  }

  def eraseTags: Expr[Unit] = {
    import Expr._
    this match {
      case Annotation(e, tpe, _) =>
        Annotation(e.eraseTags, tpe, ())
      case Local(ident, _) =>
        Local(ident, ())
      case Global(pack, name, _) =>
        Global(pack, name, ())
      case Generic(typeVars, in) =>
        Generic(typeVars, in.eraseTags)
      case Lambda(args, expr, _) =>
        Lambda(args, expr.eraseTags, ())
      case app @ App(fn, args, _) =>
        Expr.flattenApp2(app) match {
          case Some((steps, last)) =>
            var acc: Expr[Unit] = last.eraseTags
            val rev = steps.toList.reverseIterator
            while (rev.hasNext) {
              val step = rev.next()
              acc = App(
                step.fn.eraseTags,
                NonEmptyList.of(step.arg.eraseTags, acc),
                ()
              )
            }
            acc
          case None =>
            App(fn.eraseTags, args.map(_.eraseTags), ())
        }
      case Let(arg, expr, in, recursive, _) =>
        Let(arg, expr.eraseTags, in.eraseTags, recursive, ())
      case Literal(lit, _) =>
        Literal(lit, ())
      case m @ Match(arg, branches, _) =>
        Match(
          m.matchKind,
          arg.eraseTags,
          branches.map { b =>
            Branch.fromGuardNode(
              b.pattern,
              b.mapGuardNodeExpr(_.eraseTags),
              b.expr.eraseTags
            )(using Region.empty)
          },
          ()
        )
    }
  }

  def notFree(b: Bindable): Boolean =
    !freeVarsDup.contains(b)
}

object Expr {
  sealed abstract class Name[T] extends Expr[T]

  case class Annotation[T](expr: Expr[T], tpe: Type, tag: T) extends Expr[T]
  case class Local[T](name: Bindable, tag: T) extends Name[T]
  case class Generic[T](
      typeVars: NonEmptyList[(Type.Var.Bound, Kind)],
      in: Expr[T]
  ) extends Expr[T] {
    def tag = in.tag
  }
  case class Global[T](pack: PackageName, name: Identifier, tag: T)
      extends Name[T]
  case class App[T](fn: Expr[T], args: NonEmptyList[Expr[T]], tag: T)
      extends Expr[T]
  case class Lambda[T](
      args: NonEmptyList[(Bindable, Option[Type])],
      expr: Expr[T],
      tag: T
  ) extends Expr[T]
  case class Let[T](
      arg: Bindable,
      expr: Expr[T],
      in: Expr[T],
      recursive: RecursionKind,
      tag: T
  ) extends Expr[T] {
    def flatten
        : (NonEmptyList[(Bindable, RecursionKind, Expr[T], T)], Expr[T]) = {
      val thisLet = (arg, recursive, expr, tag)

      in match {
        case let @ Let(_, _, _, _, _) =>
          val (lets, finalIn) = let.flatten
          (thisLet :: lets, finalIn)
        case _ =>
          // this is the final let
          (NonEmptyList.one(thisLet), in)
      }
    }
  }
  case class Literal[T](lit: Lit, tag: T) extends Expr[T]
  sealed trait BranchGuard[T] {
    def foldExpr[A](init: A)(fn: (A, Expr[T]) => A): A =
      BranchGuard.foldScopedExpr(this, init)(fn, fn)
  }
  object BranchGuard {
    def foldScopedExpr[T, A](guard: BranchGuard[T], init: A)(
        outerFn: (A, Expr[T]) => A,
        innerFn: (A, Expr[T]) => A
    ): A =
      guard match {
        case BoolGuard(expr) =>
          outerFn(init, expr)
        case MatchGuard(arg, _, guardOpt, wholeGuardCheckExpr) =>
          val withArg = outerFn(init, arg)
          val withGuard = guardOpt.fold(withArg)(innerFn(withArg, _))
          wholeGuardCheckExpr.fold(withGuard)(outerFn(withGuard, _))
      }

    /** Like foldExpr, but fn sees the expressions in reverse: a MatchGuard's
      * whole-guard check, then its inner guard, then its argument. Pushing them
      * onto a stack this way leaves them to pop in foldExpr's order, the order
      * traverseType visits them.
      */
    def foldExprReverse[T, A](guard: BranchGuard[T], init: A)(
        fn: (A, Expr[T]) => A
    ): A =
      guard match {
        case BoolGuard(expr) =>
          fn(init, expr)
        case MatchGuard(arg, _, guardOpt, wholeGuardCheckExpr) =>
          val withCheck = wholeGuardCheckExpr.fold(init)(fn(init, _))
          val withGuard = guardOpt.fold(withCheck)(fn(withCheck, _))
          fn(withGuard, arg)
      }

    def iterator[T](guard: BranchGuard[T]): Iterator[Expr[T]] =
      guard match {
        case BoolGuard(expr) =>
          Iterator.single(expr)
        case MatchGuard(arg, _, guardOpt, wholeGuardCheckExpr) =>
          Iterator.single(
            arg
          ) ++ guardOpt.iterator ++ wholeGuardCheckExpr.iterator
      }

    def mapExpr[T, U](
        guard: BranchGuard[T]
    )(fn: Expr[T] => Expr[U]): BranchGuard[U] =
      mapExprScoped(guard)(fn, fn)

    def mapExprScoped[T, U](
        guard: BranchGuard[T]
    )(
        outerFn: Expr[T] => Expr[U],
        innerFn: Expr[T] => Expr[U]
    ): BranchGuard[U] =
      guard match {
        case BoolGuard(expr) =>
          BoolGuard(outerFn(expr))
        case guard @ MatchGuard(arg, pattern, guardOpt, wholeGuardCheckExpr) =>
          MatchGuard(
            outerFn(arg),
            pattern,
            guardOpt.map(innerFn),
            wholeGuardCheckExpr.map(outerFn)
          )(using guard.patternRegion)
      }

    def traverseExpr[T, U, F[_]: Applicative](
        guard: BranchGuard[T]
    )(fn: Expr[T] => F[Expr[U]]): F[BranchGuard[U]] =
      traverseExprScoped(guard)(fn, fn)

    def traverseExprScoped[T, U, F[_]: Applicative](
        guard: BranchGuard[T]
    )(
        outerFn: Expr[T] => F[Expr[U]],
        innerFn: Expr[T] => F[Expr[U]]
    ): F[BranchGuard[U]] =
      guard match {
        case BoolGuard(expr) =>
          outerFn(expr).map(BoolGuard(_))
        case guard @ MatchGuard(arg, pattern, guardOpt, wholeGuardCheckExpr) =>
          (
            outerFn(arg),
            guardOpt.traverse(innerFn),
            wholeGuardCheckExpr.traverse(outerFn)
          ).mapN { (arg1, guard1, check1) =>
            MatchGuard(arg1, pattern, guard1, check1)(using guard.patternRegion)
          }
      }

    def bindNames[T](guard: BranchGuard[T]): List[Bindable] =
      guard match {
        case BoolGuard(_)                 => Nil
        case MatchGuard(_, pattern, _, _) => pattern.names
      }

    def isEffectivelyUnguarded[T](guard: BranchGuard[T]): Boolean =
      guard match {
        case BoolGuard(_)                        => false
        case MatchGuard(_, pattern, guardOpt, _) =>
          pattern.definitelyTotal && guardOpt.isEmpty
      }

    def toExpr[T](guard: BranchGuard[T]): Expr[T] =
      guard match {
        case BoolGuard(expr) =>
          expr
        case matchGuard @ MatchGuard(arg, pattern, guardOpt, _) =>
          Match(
            arg,
            NonEmptyList.of(
              Branch(pattern, guardOpt, boolConstExpr(true, arg.tag))(using
                matchGuard.patternRegion
              ),
              Branch(Pattern.WildCard, None, boolConstExpr(false, arg.tag))(
                using matchGuard.patternRegion
              )
            ),
            arg.tag
          )
      }
  }
  final case class BoolGuard[T](expr: Expr[T]) extends BranchGuard[T]
  // A whole-guard conditional `matches`, e.g.:
  // `case branchPat if arg matches guardPat if innerGuard: body`
  // Unlike BoolGuard, `guardPat` bindings are in scope for `innerGuard` and
  // the same branch body. `wholeGuardCheckExpr` preserves any outer
  // bool-position wrapper (such as annotations) that must still typecheck at
  // the original guard site.
  final case class MatchGuard[T](
      arg: Expr[T],
      pattern: Pattern[(PackageName, Constructor), Type],
      guard: Option[Expr[T]],
      wholeGuardCheckExpr: Option[Expr[T]]
  )(using val patternRegion: Region)
      extends BranchGuard[T]

  final case class Branch[T] private (
      pattern: Pattern[(PackageName, Constructor), Type],
      guardNode: Option[BranchGuard[T]],
      expr: Expr[T]
  )(using val patternRegion: Region) {
    def guard: Option[Expr[T]] =
      guardNode.map(BranchGuard.toExpr(_))

    def foldGuardExpr[A](init: A)(fn: (A, Expr[T]) => A): A =
      guardNode match {
        case Some(guard) => guard.foldExpr(init)(fn)
        case None        => init
      }

    // foldGuardExpr in reverse, for pushing the guard expressions onto a stack
    def foldGuardExprReverse[A](init: A)(fn: (A, Expr[T]) => A): A =
      guardNode match {
        case Some(guard) => BranchGuard.foldExprReverse(guard, init)(fn)
        case None        => init
      }

    def mapGuardNodeExpr[U](
        fn: Expr[T] => Expr[U]
    ): Option[BranchGuard[U]] =
      mapGuardNodeExprScoped(fn, fn)

    def guardPattern: Option[Pattern[(PackageName, Constructor), Type]] =
      guardNode.collect { case MatchGuard(_, pattern, _, _) => pattern }

    def mapGuardNodeExprScoped[U](
        outerFn: Expr[T] => Expr[U],
        innerFn: Expr[T] => Expr[U]
    ): Option[BranchGuard[U]] =
      guardNode.map(BranchGuard.mapExprScoped(_)(outerFn, innerFn))

    def traverseGuardNodeExpr[U, F[_]: Applicative](
        fn: Expr[T] => F[Expr[U]]
    ): F[Option[BranchGuard[U]]] =
      traverseGuardNodeScoped(Applicative[F].pure(_), fn, fn)

    def traverseGuardNodeScoped[U, F[_]: Applicative](
        patternFn: Pattern[(PackageName, Constructor), Type] => F[
          Pattern[(PackageName, Constructor), Type]
        ],
        outerFn: Expr[T] => F[Expr[U]],
        innerFn: Expr[T] => F[Expr[U]]
    ): F[Option[BranchGuard[U]]] =
      guardNode.traverse {
        case BoolGuard(expr) =>
          outerFn(expr).map(BoolGuard(_))
        case guard @ MatchGuard(
              argExpr,
              pattern,
              guardExpr,
              wholeGuardCheckExpr
            ) =>
          (
            patternFn(pattern),
            outerFn(argExpr),
            guardExpr.traverse(innerFn),
            wholeGuardCheckExpr.traverse(outerFn)
          ).mapN { (pattern1, argExpr1, guardExpr1, checkExpr1) =>
            MatchGuard(argExpr1, pattern1, guardExpr1, checkExpr1)(using
              guard.patternRegion
            )
          }
      }

    def traverseGuardNodeExprScoped[U, F[_]: Applicative](
        outerFn: Expr[T] => F[Expr[U]],
        innerFn: Expr[T] => F[Expr[U]]
    ): F[Option[BranchGuard[U]]] =
      traverseGuardNodeScoped(Applicative[F].pure(_), outerFn, innerFn)

    def guardExprIterator: Iterator[Expr[T]] =
      guardNode.iterator.flatMap(BranchGuard.iterator(_))

    def guardBindings: List[Bindable] =
      guardNode.toList.flatMap(BranchGuard.bindNames(_))

    def allBindings: List[Bindable] =
      pattern.names ::: guardBindings

    def isEffectivelyUnguarded: Boolean =
      guardNode.forall(BranchGuard.isEffectivelyUnguarded(_))
  }
  object Branch {
    @scala.annotation.targetName("applyExprGuard")
    def apply[T](
        pattern: Pattern[(PackageName, Constructor), Type],
        guard: Option[Expr[T]],
        expr: Expr[T]
    )(using patternRegion: Region): Branch[T] =
      new Branch(pattern, guard.map(BoolGuard(_)), expr)

    def fromGuardNode[T](
        pattern: Pattern[(PackageName, Constructor), Type],
        guardNode: Option[BranchGuard[T]],
        expr: Expr[T]
    )(using patternRegion: Region): Branch[T] =
      new Branch(pattern, guardNode, expr)

    def unapply[T](
        branch: Branch[T]
    ): Some[
      (Pattern[(PackageName, Constructor), Type], Option[Expr[T]], Expr[T])
    ] =
      Some((branch.pattern, branch.guard, branch.expr))
  }
  final case class MatchExpr[T](
      matchKind: MatchKind,
      arg: Expr[T],
      branches: NonEmptyList[Branch[T]],
      tag: T
  ) extends Expr[T]

  type Match[T] = MatchExpr[T]
  object Match {
    def apply[T](
        arg: Expr[T],
        branches: NonEmptyList[Branch[T]],
        tag: T
    ): MatchExpr[T] =
      MatchExpr(MatchKind.Match, arg, branches, tag)

    def apply[T](
        matchKind: MatchKind,
        arg: Expr[T],
        branches: NonEmptyList[Branch[T]],
        tag: T
    ): MatchExpr[T] =
      MatchExpr(matchKind, arg, branches, tag)

    def unapply[T](
        m: MatchExpr[T]
    ): Some[(Expr[T], NonEmptyList[Branch[T]], T)] =
      Some((m.arg, m.branches, m.tag))
  }

  // Inverse of `Let.flatten`
  def lets[T](
      binds: List[(Bindable, RecursionKind, Expr[T], T)],
      in: Expr[T]
  ): Expr[T] =
    binds match {
      case Nil                  => in
      case (b, r, e, t) :: tail =>
        val res = lets(tail, in)
        Let(b, e, res, r, t)
    }

  object Annotated {
    def unapply[A](expr: Expr[A]): Option[Type] =
      expr match {
        case Annotation(_, tpe, _)           => Some(tpe)
        case Lambda(args, Annotated(res), _) =>
          args
            .traverse { case (_, ot) => ot }
            .map { argTpes =>
              Type.Fun(argTpes, res)
            }
        case Literal(lit, _)               => Some(Type.getTypeOf(lit))
        case Let(_, _, Annotated(t), _, _) => Some(t)
        case Match(_, branches, _)         =>
          branches
            .traverse(branch => unapply(branch.expr))
            .flatMap { allAnnotated =>
              if (allAnnotated.tail.forall(_ == allAnnotated.head))
                Some(allAnnotated.head)
              else None
            }
        case _ => None
      }
  }

  def forAll[A](tpeArgs: List[(Type.Var.Bound, Kind)], expr: Expr[A]): Expr[A] =
    NonEmptyList.fromList(tpeArgs) match {
      case None      => expr
      case Some(nel) =>
        expr match {
          case Annotation(expr, tpe, tag) =>
            val tpeFrees = Type.freeBoundTyVars(tpe :: Nil).toSet
            // these are the frees that are also in tpeArgs
            val freeArgs = tpeArgs.filter { case (n, _) => tpeFrees(n) }
            Annotation(forAll(tpeArgs, expr), Type.forAll(freeArgs, tpe), tag)
          case Generic(typeVars, in) =>
            Generic(nel ::: typeVars, in)
          case notAnn => Generic(nel, notAnn)
        }
    }

  def quantifyFrees[A](expr: Expr[A]): Expr[A] =
    forAll(freeBoundTyVars(expr).map((_, Kind.Type)), expr)

  /** Report all the Bindable names refered to in the given Expr. this can be
    * used to allocate names that can never shadow anything being used in the
    * expr
    */
  final def allNames[A](expr: Expr[A]): SortedSet[Bindable] =
    expr match {
      case Annotation(e, _, _)    => allNames(e)
      case Local(name, _)         => SortedSet(name)
      case Generic(_, in)         => allNames(in)
      case Global(_, _, _)        => SortedSet.empty
      case app @ App(fn, args, _) =>
        flattenApp2(app) match {
          case Some((steps, last)) =>
            var acc = allNames(last)
            val rev = steps.toList.reverseIterator
            while (rev.hasNext) {
              val step = rev.next()
              acc = allNames(step.fn) | allNames(step.arg) | acc
            }
            acc
          case None =>
            args.foldLeft(allNames(fn))((bs, e) => bs | allNames(e))
        }
      case Lambda(args, e, _) => allNames(e) ++ args.toList.iterator.map(_._1)
      case Let(arg, expr, in, _, _) => allNames(expr) | allNames(in) + arg
      case Literal(_, _)            => SortedSet.empty
      case Match(exp, branches, _)  =>
        allNames(exp) | branches.foldMap { branch =>
          val bodyNames = allNames(branch.expr) ++ branch.allBindings
          branch.guardNode match {
            case None =>
              bodyNames
            case Some(BoolGuard(guardExpr)) =>
              bodyNames | allNames(guardExpr)
            case Some(
                  MatchGuard(arg, pattern, guardOpt, wholeGuardCheckExpr)
                ) =>
              bodyNames ++ pattern.names |
                allNames(arg) |
                guardOpt.fold(SortedSet.empty[Bindable])(allNames) |
                wholeGuardCheckExpr.fold(SortedSet.empty[Bindable])(allNames)
          }
        }
    }

  implicit def hasRegion[T: HasRegion]: HasRegion[Expr[T]] =
    HasRegion.instance[Expr[T]](e => HasRegion.region(e.tag))

  /*
   * Allocate these once
   */
  private val TrueCtor = PredefNames.True
  private val FalseCtor = PredefNames.False

  private val TruePat: Pattern[(PackageName, Constructor), Type] =
    Pattern.PositionalStruct((PackageName.PredefName, TrueCtor), Nil)
  private val FalsePat: Pattern[(PackageName, Constructor), Type] =
    Pattern.PositionalStruct(
      (PackageName.PredefName, FalseCtor),
      Nil
    )

  private def boolConstExpr[T](value: Boolean, tag: T): Expr[T] =
    Global(
      PackageName.PredefName,
      if (value) TrueCtor else FalseCtor,
      tag
    )

  /** build a Match expression that is equivalent to if/else using Predef::True
    * and Predef::False
    */
  def ifExpr[T](
      cond: Expr[T],
      ifTrue: Expr[T],
      ifFalse: Expr[T],
      tag: T
  ): Expr[T] =
    Match(
      cond,
      NonEmptyList.of(
        Branch(TruePat, None, ifTrue)(using Region.empty),
        Branch(FalsePat, None, ifFalse)(using Region.empty)
      ),
      tag
    )

  /** Build an apply expression by appling these args left to right
    */
  def buildApp[A](fn: Expr[A], args: List[Expr[A]], appTag: A): Expr[A] =
    args match {
      case head :: tail => App(fn, NonEmptyList(head, tail), appTag)
      case Nil          => fn
    }

  final case class App2Step[T](fn: Expr[T], arg: Expr[T], tag: T)

  // Flatten right-deep binary application chains:
  // f0(x0, f1(x1, ... fn(xn, last)))
  // into steps [(f0, x0), (f1, x1), ...] and the final `last`.
  def flattenApp2[T](
      root: App[T]
  ): Option[(NonEmptyList[App2Step[T]], Expr[T])] = {
    val steps = List.newBuilder[App2Step[T]]
    var cursor: Expr[T] = root
    var done = false
    var valid = true
    var last: Expr[T] = root

    while (valid && !done) {
      cursor match {
        case App(fn, NonEmptyList(arg, rhs :: Nil), tag) =>
          steps += App2Step(fn, arg, tag)
          rhs match {
            case next @ App(_, NonEmptyList(_, _ :: Nil), _) =>
              cursor = next
            case _ =>
              last = rhs
              done = true
          }
        case _ =>
          valid = false
      }
    }

    if (!valid) None
    else NonEmptyList.fromList(steps.result()).map((_, last))
  }

  def rebuildApp2[T](
      steps: NonEmptyList[App2Step[T]],
      last: Expr[T]
  ): Expr[T] = {
    var res = last
    val rev = steps.toList.reverseIterator
    while (rev.hasNext) {
      val step = rev.next()
      res = App(step.fn, NonEmptyList.of(step.arg, res), step.tag)
    }
    res
  }

  // Traverse all non-bound vars
  private def traverseType[T, F[_]](expr: Expr[T], bound: Set[Type.Var.Bound])(
      fn: (Type, Set[Type.Var.Bound]) => F[Type]
  )(implicit F: Applicative[F]): F[Expr[T]] =
    expr match {
      case Annotation(e, tpe, a) =>
        (traverseType[T, F](e, bound)(fn), fn(tpe, bound))
          .mapN(Annotation(_, _, a))
      case v: Name[T]            => F.pure(v)
      case app @ App(f, args, t) =>
        flattenApp2(app) match {
          case Some((steps, last)) =>
            var acc: F[Expr[T]] = traverseType[T, F](last, bound)(fn)
            val rev = steps.toList.reverseIterator
            while (rev.hasNext) {
              val step = rev.next()
              acc = (
                traverseType[T, F](step.fn, bound)(fn),
                traverseType[T, F](step.arg, bound)(fn),
                acc
              ).mapN((fn1, arg1, rhs1) =>
                App(fn1, NonEmptyList.of(arg1, rhs1), step.tag)
              )
            }
            acc
          case None =>
            (
              traverseType[T, F](f, bound)(fn),
              args.traverse(traverseType[T, F](_, bound)(fn))
            )
              .mapN(App(_, _, t))
        }
      case Generic(bs, in) =>
        // Seems dangerous since we are hiding from fn that the Type.TyVar inside
        // matching these are not unbound
        val bound1 = bound ++ bs.toList.iterator.map(_._1)
        traverseType[T, F](in, bound1)(fn).map(Generic(bs, _))
      case Lambda(args, expr, t) =>
        (
          args.traverse { case (n, optT) =>
            optT.traverse(fn(_, bound)).map((n, _))
          },
          traverseType[T, F](expr, bound)(fn)
        ).mapN(Lambda(_, _, t))
      case Let(arg, exp, in, rec, tag) =>
        (traverseType[T, F](exp, bound)(fn), traverseType[T, F](in, bound)(fn))
          .mapN(Let(arg, _, _, rec, tag))
      case l @ Literal(_, _)             => F.pure(l)
      case m @ Match(arg, branches, tag) =>
        val argB = traverseType[T, F](arg, bound)(fn)
        type B = Branch[T]
        def branchFn(b: B): F[B] =
          (
            b.pattern.traverseType(fn(_, bound)),
            b.traverseGuardNodeScoped(
              _.traverseType(fn(_, bound)),
              traverseType[T, F](_, bound)(fn),
              traverseType[T, F](_, bound)(fn)
            ),
            traverseType[T, F](b.expr, bound)(fn)
          ).mapN { (pat, guard, expr) =>
            Branch.fromGuardNode(pat, guard, expr)(using b.patternRegion)
          }
        val branchB = branches.traverse(branchFn)
        (argB, branchB).mapN(Match(m.matchKind, _, _, tag))
    }

  private def substExpr[A](
      keys: NonEmptyList[Type.Var],
      vals: NonEmptyList[Type.Rho],
      expr: Expr[A]
  ): Expr[A] = {
    val fn = Type.substTy(keys, vals)
    traverseType[A, cats.Id](expr, Set.empty) { (t, bound) =>
      // we have to remove any of the keys that are bound
      val isBound: Type.Var => Boolean = {
        case b @ Type.Var.Bound(_) => bound(b)
        case _                     => false
      }

      if (keys.exists(isBound)) {
        val kv1 = keys.zip(vals).toList.filter { case (b, _) => !isBound(b) }
        NonEmptyList.fromList(kv1) match {
          case Some(kv1Nel) =>
            val (k1, v1) = kv1Nel.unzip
            Type.substTy(k1, v1)(t)
          case None =>
            t
        }
      } else fn(t)
    }
  }

  // Returns a distinct list of free bound type variables
  // in the order they were encountered in traversal.
  //
  // This is implemented with an explicit work stack to avoid recursive
  // expression traversal and stack overflows on large source expressions.
  def freeBoundTyVars[A](expr: Expr[A]): List[Type.Var.Bound] = {
    sealed trait Work
    case class ExprWork(expr: Expr[A], bound: Set[Type.Var.Bound]) extends Work
    case class PatternWork(
        pattern: Pattern[?, Type],
        bound: Set[Type.Var.Bound]
    ) extends Work
    case class TypeWork(tpe: Type, bound: Set[Type.Var.Bound]) extends Work

    val seen = scala.collection.mutable.Set.empty[Type.Var.Bound]
    val out = scala.collection.mutable.ListBuffer.empty[Type.Var.Bound]

    def recordType(tpe: Type, bound: Set[Type.Var.Bound]): Unit =
      Type.freeBoundTyVars(tpe :: Nil).foreach { t =>
        if (!bound(t) && !seen(t)) {
          seen += t
          out += t
        }
      }

    var stack: List[Work] = ExprWork(expr, Set.empty) :: Nil

    while (stack.nonEmpty) {
      val item = stack.head
      stack = stack.tail

      item match {
        case ExprWork(expr, bound) =>
          expr match {
            case Annotation(e, tpe, _) =>
              stack = ExprWork(e, bound) :: TypeWork(tpe, bound) :: stack
            case _: Name[A] | Literal(_, _) =>
              ()
            case App(fn, args, _) =>
              args.toList.reverseIterator.foreach { arg =>
                stack = ExprWork(arg, bound) :: stack
              }
              stack = ExprWork(fn, bound) :: stack
            case Generic(bs, in) =>
              val bound1 = bound ++ bs.toList.iterator.map(_._1)
              stack = ExprWork(in, bound1) :: stack
            case Lambda(args, in, _) =>
              stack = ExprWork(in, bound) :: stack
              args.toList.reverseIterator.foreach { case (_, optT) =>
                optT.foreach { tpe =>
                  stack = TypeWork(tpe, bound) :: stack
                }
              }
            case Let(_, argE, in, _, _) =>
              stack = ExprWork(argE, bound) :: ExprWork(in, bound) :: stack
            case Match(arg, branches, _) =>
              branches.toList.reverseIterator.foreach { branch =>
                stack = ExprWork(branch.expr, bound) :: stack
                // traverseType visits a MatchGuard's argument, then its inner
                // guard, then its whole-guard check, so the argument goes on top
                stack = branch.foldGuardExprReverse(stack) { (st, guard) =>
                  ExprWork(guard, bound) :: st
                }
                branch.guardPattern.foreach { pattern =>
                  stack = PatternWork(pattern, bound) :: stack
                }
                stack = PatternWork(branch.pattern, bound) :: stack
              }
              stack = ExprWork(arg, bound) :: stack
          }

        case PatternWork(pattern, bound) =>
          pattern match {
            case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
                Pattern.StrPat(_) =>
              ()
            case Pattern.Named(_, pat) =>
              stack = PatternWork(pat, bound) :: stack
            case Pattern.ListPat(items) =>
              items.reverseIterator.foreach {
                case Pattern.ListPart.Item(pat) =>
                  stack = PatternWork(pat, bound) :: stack
                case Pattern.ListPart.WildList |
                    Pattern.ListPart.NamedList(_) =>
                  ()
              }
            case Pattern.Annotation(pat, tpe) =>
              stack = PatternWork(pat, bound) :: TypeWork(tpe, bound) :: stack
            case Pattern.PositionalStruct(_, params) =>
              params.reverseIterator.foreach { pat =>
                stack = PatternWork(pat, bound) :: stack
              }
            case Pattern.Union(head, tail) =>
              tail.toList.reverseIterator.foreach { pat =>
                stack = PatternWork(pat, bound) :: stack
              }
              stack = PatternWork(head, bound) :: stack
          }

        case TypeWork(tpe, bound) =>
          recordType(tpe, bound)
      }
    }

    out.toList
  }

  /** Here we substitute any free bound variables with skolem variables
    *
    * This is a deviation from the paper. We are allowing a syntax like:
    *
    * def identity(x: a) -> a: x
    *
    * or:
    *
    * def foo(x: a): x
    *
    * We handle this by converting a to a skolem variable, running inference,
    * then quantifying over that skolem variable.
    */
  def skolemizeVars[F[_]: Applicative, A](
      vs: NonEmptyList[(Type.Var.Bound, Kind)],
      expr: Expr[A]
  )(
      newSkolemTyVar: (Type.Var.Bound, Kind) => F[Type.Var.Skolem]
  ): F[(NonEmptyList[Type.Var.Skolem], Expr[A])] =
    vs.traverse { case (b, k) => newSkolemTyVar(b, k) }
      .map { skVs =>
        val sksT = skVs.map(Type.TyVar(_))
        val expr1 = substExpr(vs.map(_._1), sksT, expr)
        (skVs, expr1)
      }

  private[bosatsu] def nameIterator(): Iterator[Bindable] =
    Identifier.Bindable.syntheticIterator

  private[bosatsu] def globalRefs[A](
      expr: Expr[A]
  ): Set[(PackageName, Identifier)] = {
    val out = Set.newBuilder[(PackageName, Identifier)]
    var exprStack: List[Expr[A]] = expr :: Nil
    var patternStack: List[Pattern[(PackageName, Constructor), Type]] = Nil

    while (exprStack.nonEmpty || patternStack.nonEmpty) {
      patternStack match {
        case pattern :: rest =>
          patternStack = rest
          pattern match {
            case Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
                Pattern.StrPat(_) =>
              ()
            case Pattern.Named(_, pat) =>
              patternStack = pat :: patternStack
            case Pattern.ListPat(items) =>
              items.reverseIterator.foreach {
                case Pattern.ListPart.Item(pat) =>
                  patternStack = pat :: patternStack
                case Pattern.ListPart.WildList |
                    Pattern.ListPart.NamedList(_) =>
                  ()
              }
            case Pattern.Annotation(pat, _) =>
              patternStack = pat :: patternStack
            case Pattern.PositionalStruct((pack, name), params) =>
              out += ((pack, name: Identifier))
              params.reverseIterator.foreach { pat =>
                patternStack = pat :: patternStack
              }
            case Pattern.Union(head, tail) =>
              tail.toList.reverseIterator.foreach { pat =>
                patternStack = pat :: patternStack
              }
              patternStack = head :: patternStack
          }

        case Nil =>
          exprStack match {
            case next :: rest =>
              exprStack = rest
              next match {
                case Annotation(inner, _, _) =>
                  exprStack = inner :: exprStack
                case Local(_, _) =>
                  ()
                case Generic(_, inner) =>
                  exprStack = inner :: exprStack
                case Global(pack, name, _) =>
                  out += ((pack, name))
                case App(fn, args, _) =>
                  args.toList.reverseIterator.foreach { arg =>
                    exprStack = arg :: exprStack
                  }
                  exprStack = fn :: exprStack
                case Lambda(_, inner, _) =>
                  exprStack = inner :: exprStack
                case Let(_, bound, in, _, _) =>
                  exprStack = bound :: in :: exprStack
                case Literal(_, _) =>
                  ()
                case Match(arg, branches, _) =>
                  branches.toList.reverseIterator.foreach { branch =>
                    exprStack = branch.expr :: exprStack
                    branch.guardExprIterator.foreach { guardExpr =>
                      exprStack = guardExpr :: exprStack
                    }
                    branch.guardPattern.foreach { guardPattern =>
                      patternStack = guardPattern :: patternStack
                    }
                    patternStack = branch.pattern :: patternStack
                  }
                  exprStack = arg :: exprStack
              }

            case Nil =>
              ()
          }
      }
    }

    out.result()
  }

  def buildPatternLambda[A](
      args: NonEmptyList[Pattern[(PackageName, Constructor), Type]],
      body: Expr[A],
      outer: A
  ): Expr[A] = {

    /*
     * compute this once if needed, which is why it is lazy.
     * we don't want to traverse body if it is never needed
     */
    lazy val anons = nameIterator()
      .filterNot(allNames(body) ++ args.patternNames)

    type P = Pattern[(PackageName, Constructor), Type]
    def patToArg(p: P): ((Bindable, Option[Type]), Option[P]) =
      p match {
        case Pattern.Annotation(pat, tpe) =>
          val ((b, _), p) = patToArg(pat)
          ((b, Some(tpe)), p)
        case Pattern.Var(arg) =>
          ((arg, None), None)
        case notSimple =>
          val anonBind: Bindable = anons.next()
          ((anonBind, None), Some(notSimple))
      }

    val bindArgsWithP = args.map(patToArg)
    val justArgs = bindArgsWithP.map(_._1)
    val lambdaResult = bindArgsWithP.toList.foldRight(body) {
      case (((_, _), None), body)              => body
      case (((name, _), Some(matchPat)), body) =>
        Match(
          Local(name, outer),
          NonEmptyList.one(Branch(matchPat, None, body)(using Region.empty)),
          outer
        )
    }
    Lambda(justArgs, lambdaResult, outer)
  }
}
