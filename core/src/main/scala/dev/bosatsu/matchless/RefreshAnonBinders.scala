package dev.bosatsu.matchless

import Expr.{canonicalLambda, foldApp2}
import ExprTraversal.{allLocalAnonIds, allLocalAnonMutIds}
import cats.data.NonEmptyList

import cats.implicits._

object RefreshAnonBinders {
  final private[matchless] case class AnonRenameEnv(
      // Original anonymous binder id -> fresh binder id in the rewritten tree.
      anons: Map[Long, Long],
      // Original mutable-anon binder id -> fresh binder id in the rewritten tree.
      muts: Map[Long, Long]
  )

  private[matchless] object AnonRenameEnv {
    val empty: AnonRenameEnv = AnonRenameEnv(Map.empty, Map.empty)
  }

  private[matchless] def maxLocalAnonId[A](expr: Expr[A]): Long =
    allLocalAnonIds(expr).foldLeft(-1L)(_ max _)

  private[matchless] def maxLocalAnonMutId[A](expr: Expr[A]): Long =
    allLocalAnonMutIds(expr).foldLeft(-1L)(_ max _)

  // C uses one namespace for immutable locals and mutable slots. Normally
  // first is above every ID in the tree. Only look for occupied negative IDs
  // if a decoded input forces the counter to wrap past Long.MaxValue.
  private[matchless] def freshIds[A](expr: Expr[A], first: Long): () => Long = {
    lazy val used = allLocalAnonIds(expr) ++ allLocalAnonMutIds(expr)
    var next = first
    () => {
      if (next < 0L)
        while (used(next)) next += 1
      val id = next
      next += 1
      id
    }
  }

  def refreshAnonBinders[A](expr: Expr[A]): Expr[A] =
    refreshAnonBindersFrom(
      expr,
      (maxLocalAnonId(expr) max maxLocalAnonMutId(expr)) + 1L
    )

  // Renumber the anonymous binders of `expr` in the order they are met,
  // starting from `firstId`, which no id that is free in `expr` may reach.
  // Two expressions that differ only in the ids of their own binders come
  // out equal when both start from one id.
  private[matchless] def refreshAnonBindersFrom[A](
      expr: Expr[A],
      firstId: Long
  ): Expr[A] = {
    case class RenameState(
        nextId: Long
    ) {
      def freshAnon: (LocalAnon, RenameState) = {
        val next = LocalAnon(nextId)
        (next, copy(nextId = nextId + 1L))
      }

      def freshMut: (LocalAnonMut, RenameState) = {
        val next = LocalAnonMut(nextId)
        (next, copy(nextId = nextId + 1L))
      }
    }

    def loopExpr(
        ex: Expr[A],
        env: AnonRenameEnv,
        st: RenameState
    ): (Expr[A], RenameState) =
      ex match {
        case cheap: CheapExpr[A] =>
          loopCheap(cheap, env, st)
        case Lambda(captures, recName, args, body) =>
          val captures1 = captures.map {
            case local @ LocalAnon(id) =>
              env.anons.get(id).fold(local)(LocalAnon(_))
            case other => other
          }
          val (body1, st1) = loopExpr(body, env, st)
          (canonicalLambda(Lambda(captures1, recName, args, body1)), st1)
        case WhileExpr(cond, effectExpr, result) =>
          val result1 =
            env.muts.get(result.ident).fold(result)(LocalAnonMut(_))
          val (cond1, st1) = loopBool(cond, env, st)
          val (effectExpr1, st2) = loopExpr(effectExpr, env, st1)
          (WhileExpr(cond1, effectExpr1, result1), st2)
        case app @ App(_, NonEmptyList(_, _ :: Nil)) =>
          val ((stepsRev, st1), last) =
            foldApp2(app, (List.empty[(Expr[A], Expr[A])], st)) {
              case ((acc, st0), fn, arg) =>
                val (fn1, stFn) = loopExpr(fn, env, st0)
                val (arg1, stArg) = loopExpr(arg, env, stFn)
                ((fn1, arg1) :: acc, stArg)
            }
          val (last1, st2) = loopExpr(last, env, st1)
          val result = stepsRev.foldLeft(last1) { case (tail, (fn, arg)) =>
            App(fn, NonEmptyList.of(arg, tail))
          }
          (result, st2)
        case App(fn, args) =>
          val (fn1, st1) = loopExpr(fn, env, st)
          val (args1Rev, st2) =
            args.toList.foldLeft((List.empty[Expr[A]], st1)) {
              case ((acc, stN), arg) =>
                val (arg1, stN1) = loopExpr(arg, env, stN)
                (arg1 :: acc, stN1)
            }
          (App(fn1, NonEmptyList.fromListUnsafe(args1Rev.reverse)), st2)
        case Let(arg, value, in) =>
          val (value1, st1) = loopExpr(value, env, st)
          arg match {
            case Right(_) =>
              val (in1, st2) = loopExpr(in, env, st1)
              (Let(arg, value1, in1), st2)
            case Left(anon) =>
              val (anon1, st2) = st1.freshAnon
              val env1 =
                env.copy(anons = env.anons.updated(anon.ident, anon1.ident))
              val (in1, st3) = loopExpr(in, env1, st2)
              (Let(Left(anon1), value1, in1), st3)
          }
        case LetMut(name, in) =>
          val (name1, st1) = st.freshMut
          val env1 = env.copy(muts = env.muts.updated(name.ident, name1.ident))
          val (in1, st2) = loopExpr(in, env1, st1)
          (LetMut(name1, in1), st2)
        case If(cond, thenExpr, elseExpr) =>
          val (cond1, st1) = loopBool(cond, env, st)
          val (then1, st2) = loopExpr(thenExpr, env, st1)
          val (else1, st3) = loopExpr(elseExpr, env, st2)
          (If(cond1, then1, else1), st3)
        case SwitchVariant(on, famArities, cases, default) =>
          val (on1, st1) = loopCheap(on, env, st)
          val (cases1Rev, st2) =
            cases.toList.foldLeft((List.empty[(Int, Expr[A])], st1)) {
              case ((acc, stN), (variant, branch)) =>
                val (branch1, stN1) = loopExpr(branch, env, stN)
                ((variant, branch1) :: acc, stN1)
            }
          val (default1, st3) =
            default match {
              case Some(defaultExpr) =>
                val (defaultExpr1, stN) = loopExpr(defaultExpr, env, st2)
                (Some(defaultExpr1), stN)
              case None =>
                (None, st2)
            }
          (
            SwitchVariant(
              on1,
              famArities,
              NonEmptyList.fromListUnsafe(cases1Rev.reverse),
              default1
            ),
            st3
          )
        case Always(cond, thenExpr) =>
          val (cond1, st1) = loopBool(cond, env, st)
          val (then1, st2) = loopExpr(thenExpr, env, st1)
          (Always(cond1, then1), st2)
        case v: StringSlice[A] => (v.mapInputs(loopCheap(_, env, st)._1), st)
        case PrevNat(of)       =>
          val (of1, st1) = loopExpr(of, env, st)
          (PrevNat(of1), st1)
        case MakeEnum(_, _, _) | MakeStruct(_) | SuccNat | ZeroNat =>
          (ex, st)
      }

    def loopCheap(
        ex: CheapExpr[A],
        env: AnonRenameEnv,
        st: RenameState
    ): (CheapExpr[A], RenameState) =
      ex match {
        case LocalAnon(id) =>
          (env.anons.get(id).fold(ex)(LocalAnon(_)), st)
        case LocalAnonMut(id) =>
          (env.muts.get(id).fold(ex)(LocalAnonMut(_)), st)
        case ge: GetEnumElement[?] =>
          val (arg1, st1) = loopCheap(ge.arg, env, st)
          (ge.copy(arg = arg1), st1)
        case gs: GetStructElement[?] =>
          val (arg1, st1) = loopCheap(gs.arg, env, st)
          (gs.copy(arg = arg1), st1)
        case Global(_, _, _) | Local(_) | ClosureSlot(_) | Literal(_) |
            CursorZero =>
          (ex, st)
      }

    def loopBool(
        ex: BoolExpr[A],
        env: AnonRenameEnv,
        st: RenameState
    ): (BoolExpr[A], RenameState) =
      ex match {
        case Compare(domain, left, rel, right) =>
          val (left1, st1) = loopCheap(left, env, st)
          val (right1, st2) = loopCheap(right, env, st1)
          (Compare(domain, left1, rel, right1), st2)
        case EqualsNat(arg, nat) =>
          val (arg1, st1) = loopCheap(arg, env, st)
          (EqualsNat(arg1, nat), st1)
        case And(left, right) =>
          val (left1, st1) = loopBool(left, env, st)
          val (right1, st2) = loopBool(right, env, st1)
          (And(left1, right1), st2)
        case CheckVariantSet(arg, expect, size, famArities) =>
          val (arg1, st1) = loopCheap(arg, env, st)
          (CheckVariantSet(arg1, expect, size, famArities), st1)
        case v: StringTest[A] =>
          (
            v.mapInputs(
              loopCheap(_, env, st)._1,
              m => env.muts.get(m.ident).fold(m)(LocalAnonMut(_))
            ),
            st
          )
        case SetMut(target, value) =>
          val target1 =
            env.muts.get(target.ident).fold(target)(LocalAnonMut(_))
          val (value1, st1) = loopExpr(value, env, st)
          (SetMut(target1, value1), st1)
        case LetBool(arg, value, in) =>
          val (value1, st1) = loopExpr(value, env, st)
          arg match {
            case Right(_) =>
              val (in1, st2) = loopBool(in, env, st1)
              (LetBool(arg, value1, in1), st2)
            case Left(anon) =>
              val (anon1, st2) = st1.freshAnon
              val env1 =
                env.copy(anons = env.anons.updated(anon.ident, anon1.ident))
              val (in1, st3) = loopBool(in, env1, st2)
              (LetBool(Left(anon1), value1, in1), st3)
          }
        case LetMutBool(name, in) =>
          val (name1, st1) = st.freshMut
          val env1 = env.copy(muts = env.muts.updated(name.ident, name1.ident))
          val (in1, st2) = loopBool(in, env1, st1)
          (LetMutBool(name1, in1), st2)
        case TrueConst =>
          (TrueConst, st)
      }

    loopExpr(expr, AnonRenameEnv.empty, RenameState(nextId = firstId))._1
  }
}
