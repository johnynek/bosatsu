package dev.bosatsu

import cats.{Applicative, Eq, Eval, Hash, Id, Monad, Order, Traverse}
import cats.arrow.FunctionK
import cats.data.{NonEmptyList, State}
import cats.implicits._
import dev.bosatsu.rankn.{SubtypeProof, Type}
import org.typelevel.paiges.{Doc, Document}
import scala.collection.immutable.SortedSet
import scala.util.hashing.MurmurHash3

import Declaration.MatchKind
import Identifier.{Bindable, Constructor}
import dev.bosatsu.rankn.Type.Var.Skolem

sealed abstract class TypedExpr[+T] { self: Product =>
  import TypedExpr._

  // It is really important to cache the hashcode and these large dags if
  // we use them as hash keys
  final override val hashCode: Int =
    MurmurHash3.caseClassHash(this: @unchecked)

  def tag: T

  /** For any well typed expression, i.e. one that has already gone through type
    * inference, we should be able to get a type for each expression
    */
  lazy val getType: Type =
    this match {
      case g @ Generic(_, _)     => Type.normalize(g.quantType)
      case Annotation(_, tpe, _) =>
        tpe
      case AnnotatedLambda(args, res, _) =>
        Type.Fun(args.map(_._2), res.getType)
      case Local(_, tpe, _)                                  => tpe
      case Global(_, _, tpe, _)                              => tpe
      case App(_, _, tpe, _)                                 => tpe
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (_, tail) = TypedExpr.flattenLets(let)
        tail.getType
      case Let(_, _, in, _, _) =>
        in.getType
      case Loop(_, body, _) =>
        body.getType
      case Recur(_, tpe, _) =>
        tpe
      case Literal(_, tpe, _) =>
        tpe
      case Match(_, branches, _) =>
        // all branches have the same type:
        branches.head.expr.getType
    }

  lazy val size: Int =
    this match {
      case Generic(_, g)              => g.size
      case Annotation(a, _, _)        => a.size
      case AnnotatedLambda(_, res, _) =>
        res.size
      case Local(_, _, _) | Literal(_, _, _) | Global(_, _, _, _) => 1
      case app @ App(fn, args, _, _)                              =>
        TypedExpr.flattenApp2(app) match {
          case Some((steps, last)) =>
            var acc = last.size
            val rev = steps.toList.reverseIterator
            while (rev.hasNext) {
              val step = rev.next()
              acc = step.fn.size + step.arg.size + acc
            }
            acc
          case None =>
            fn.size + args.foldMap(_.size)
        }
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        lets.foldLeft(tail.size) { case (acc, (_, rhs, _)) =>
          rhs.size + acc
        }
      case Let(_, e, in, _, _) =>
        e.size + in.size
      case Loop(args, body, _) =>
        args.foldMap(_._2.size) + body.size
      case Recur(args, _, _) =>
        args.foldMap(_.size)
      case m @ Match(_, _, _) =>
        // Add up the matches nested in last branches in a loop (see
        // lastBranchMatches), then the innermost last body.
        val levels = TypedExpr.lastBranchMatches(m)
        levels.foldLeft(levels.last.branches.last.expr.size) { (acc, level) =>
          val branches = level.branches
          // a MatchGuard counts both its argument and its inner guard
          val lastGuards =
            branches.last.foldGuardExpr(0)((acc, guardExpr) =>
              acc + guardExpr.size
            )
          val others = branches.init.foldMap { branch =>
            branch.foldGuardExpr(branch.expr.size) { (acc, guardExpr) =>
              acc + guardExpr.size
            }
          }
          acc + level.arg.size + others + lastGuards
        }
    }

  /** True when evaluating this expression runs nothing where it stands: a name
    * or a literal is a value already, and a lambda defers its body. An
    * Annotation or a Generic around one of those only changes its type, and a
    * Let of one of those in front of another only names it.
    *
    * Such an expression can move across the evaluation of another without
    * changing the order anything runs in.
    */
  final def evaluatesNothing: Boolean = {
    // todo holds the bodies of the lets whose definitions are being
    // checked, so a long chain of lets, or a deep nest of them in
    // definitions, uses no stack
    @annotation.tailrec
    def loop(e: TypedExpr[T], todo: List[TypedExpr[T]]): Boolean =
      e match {
        case AnnotatedLambda(_, _, _) | Local(_, _, _) | Global(_, _, _, _) |
            Literal(_, _, _) =>
          todo match {
            case Nil          => true
            case next :: rest => loop(next, rest)
          }
        case Annotation(in, _, _)  => loop(in, todo)
        case Generic(_, in)        => loop(in, todo)
        case Let(_, rhs, in, _, _) => loop(rhs, in :: todo)
        case App(_, _, _, _) | Loop(_, _, _) | Recur(_, _, _) |
            Match(_, _, _) =>
          false
      }

    loop(this, Nil)
  }

  // TODO: we need to make sure this parsable and maybe have a mode that has the compiler
  // emit these
  def repr: Doc = {
    def rept(t: Type): Doc = Type.fullyResolvedDocument.document(t)

    def block(d: Doc): Doc = d.nested(4).grouped

    def loop(te: TypedExpr[T]): Doc =
      te match {
        case g @ Generic(_, expr) =>
          block(
            Doc.text("(generic") + Doc.line + rept(
              g.quantType
            ) + Doc.line + loop(expr) + Doc.char(')')
          )
        case Annotation(expr, tpe, _) =>
          block(
            Doc.text("(ann") + Doc.line + rept(
              tpe
            ) + Doc.line + loop(expr) + Doc.char(')')
          )
        case AnnotatedLambda(args, res, _) =>
          block(
            Doc.text("(lambda") + Doc.line + (
              Doc.char('[') + block(
                Doc.intercalate(
                  Doc.line,
                  args.toList.map { case (arg, tpe) =>
                    Doc.text(arg.sourceCodeRepr) + Doc.line + rept(tpe)
                  }
                )
              ) + Doc.char(']')
            ) + Doc.line + loop(res) + Doc.char(')')
          )
        case Local(v, tpe, _) =>
          block(
            Doc.text("(var") + Doc.line + Doc.text(
              v.sourceCodeRepr
            ) + Doc.line + rept(tpe) + Doc.char(')')
          )
        case Global(p, v, tpe, _) =>
          val pstr = Doc.text(p.asString + "::" + v.sourceCodeRepr)
          block(
            Doc.text("(var") + Doc.line + pstr + Doc.line + rept(
              tpe
            ) + Doc.char(')')
          )
        case App(fn, args, tpe, _) =>
          val argsDoc = block(Doc.intercalate(Doc.line, args.toList.map(loop)))
          block(
            Doc.text("(ap") + Doc.line + loop(
              fn
            ) + Doc.line + argsDoc + Doc.line + rept(tpe) + Doc
              .char(')')
          )
        case Let(n, b, in, rec, _) =>
          val nm =
            if (rec.isRecursive) Doc.text("(letrec") else Doc.text("(let")
          block(
            nm + Doc.line + Doc.text(
              n.sourceCodeRepr
            ) + Doc.line + loop(b) + Doc.line + loop(in) + Doc.char(
              ')'
            )
          )
        case Loop(args, body, _) =>
          val argsDoc = block(
            Doc.intercalate(
              Doc.line,
              args.toList.map { case (n, expr) =>
                block(
                  Doc.char('[') + Doc.text(
                    n.sourceCodeRepr
                  ) + Doc.line + loop(expr) + Doc.char(']')
                )
              }
            )
          )
          block(
            Doc.text("(loop") + Doc.line + argsDoc + Doc.line + loop(
              body
            ) + Doc.char(')')
          )
        case Recur(args, tpe, _) =>
          val argsDoc = block(Doc.intercalate(Doc.line, args.toList.map(loop)))
          block(
            Doc.text("(recur") + Doc.line + argsDoc + Doc.line + rept(
              tpe
            ) + Doc.char(')')
          )
        case Literal(v, tpe, _) =>
          block(
            Doc.text("(lit") + Doc.line + Doc.text(
              v.repr
            ) + Doc.line + rept(tpe) + Doc.char(')')
          )
        case m @ Match(arg, branches, _) =>
          implicit val docType: Document[Type] =
            Document.instance(tpe => rept(tpe))
          val cpat = Pattern.compiledDocument[Type]
          def pat(p: Pattern[(PackageName, Constructor), Type]): Doc =
            cpat.document(p)

          val bstr = branches.toList.map { branch =>
            val guardDoc = branch.foldGuardExpr(Doc.empty) {
              case (_, guardExpr) => Doc.comma + Doc.line + loop(guardExpr)
            }
            block(
              Doc.char('[') + pat(
                branch.pattern
              ) + guardDoc + Doc.comma + Doc.line + loop(branch.expr) + Doc
                .char(']')
            )
          }
          block(
            Doc.text(s"(${m.matchKind.keyword}") + Doc.line + loop(arg) + block(
              Doc.hardLine +
                Doc.intercalate(Doc.hardLine, bstr)
            ) + Doc.char(')')
          )
      }

    loop(this)
  }

  def reprString: String = repr.render(80)

  /** All the free variables in this expression in order encountered and with
    * duplicates (to see how often they appear)
    */
  lazy val freeVarsDup: List[Bindable] =
    // nearly identical code to Expr.freeVarsDup, bugs should be fixed in both places
    this match {
      case Generic(_, expr) =>
        expr.freeVarsDup
      case Annotation(t, _, _) =>
        t.freeVarsDup
      case Local(ident, _, _) =>
        ident :: Nil
      case Global(_, _, _, _) =>
        Nil
      case AnnotatedLambda(args, res, _) =>
        val nameSet = args.toList.iterator.map(_._1).toSet
        res.freeVarsDup.filterNot(nameSet)
      case app @ App(fn, args, _, _) =>
        TypedExpr.flattenApp2(app) match {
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
      case Let(arg, argE, in, RecursionKind.Recursive, _) =>
        val argFree0 = argE.freeVarsDup
        val argFree = argFree0.filterNot(_ == arg)
        argFree ::: (in.freeVarsDup.filterNot(_ == arg))
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        val rev = lets.reverseIterator
        var acc = tail.freeVarsDup
        while (rev.hasNext) {
          val (arg, rhs, _) = rev.next()
          acc = rhs.freeVarsDup ::: acc.filterNot(_ == arg)
        }
        acc
      case Loop(args, body, _) =>
        val argsSet = args.iterator.map(_._1).toSet
        val argsFree = args.foldMap(_._2.freeVarsDup)
        argsFree ::: body.freeVarsDup.filterNot(argsSet)
      case Recur(args, _, _) =>
        args.reduceMap(_.freeVarsDup)
      case Literal(_, _, _) =>
        Nil
      case m @ Match(_, _, _) =>
        TypedExpr.matchFreeVarsDup(m)
    }

  /** All variables (free or bound) in this expression in order encountered and
    * with duplicates (to see how often they appear).
    *
    * This includes binders such as lambda args, let names, and pattern names.
    */
  lazy val allVarsDup: List[Bindable] =
    this match {
      case Generic(_, expr) =>
        expr.allVarsDup
      case Annotation(t, _, _) =>
        t.allVarsDup
      case Local(ident, _, _) =>
        ident :: Nil
      case Global(_, _, _, _) =>
        Nil
      case AnnotatedLambda(args, res, _) =>
        args.toList.map(_._1) ::: res.allVarsDup
      case app @ App(fn, args, _, _) =>
        TypedExpr.flattenApp2(app) match {
          case Some((steps, last)) =>
            var acc = last.allVarsDup
            val rev = steps.toList.reverseIterator
            while (rev.hasNext) {
              val step = rev.next()
              acc = step.fn.allVarsDup ::: step.arg.allVarsDup ::: acc
            }
            acc
          case None =>
            fn.allVarsDup ::: args.reduceMap(_.allVarsDup)
        }
      case Let(arg, argE, in, RecursionKind.Recursive, _) =>
        arg :: (argE.allVarsDup ::: in.allVarsDup)
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = TypedExpr.flattenLets(let)
        val rev = lets.reverseIterator
        var acc = tail.allVarsDup
        while (rev.hasNext) {
          val (arg, rhs, _) = rev.next()
          acc = arg :: (rhs.allVarsDup ::: acc)
        }
        acc
      case Loop(args, body, _) =>
        args.toList
          .map(_._1) ::: (args.foldMap(_._2.allVarsDup) ::: body.allVarsDup)
      case Recur(args, _, _) =>
        args.reduceMap(_.allVarsDup)
      case Literal(_, _, _) =>
        Nil
      case Match(arg, branches, _) =>
        val argVars = arg.allVarsDup
        val branchVars = branches.toList.flatMap { branch =>
          branch.guardNode match {
            case None =>
              branch.pattern.names ::: branch.expr.allVarsDup
            case Some(BoolGuard(guardExpr)) =>
              branch.pattern.names ::: (guardExpr.allVarsDup ::: branch.expr.allVarsDup)
            case Some(MatchGuard(argExpr, pattern, guardOpt)) =>
              val innerGuardVars =
                guardOpt.fold(Nil: List[Bindable])(_.allVarsDup)
              branch.pattern.names ::: (
                argExpr.allVarsDup ::: (
                  pattern.names ::: (innerGuardVars ::: branch.expr.allVarsDup)
                )
              )
          }
        }
        argVars ::: branchVars
    }

  def notFree(b: Bindable): Boolean =
    !freeVarsDup.contains(b)
}

object TypedExpr {
  implicit def eqTypedExpr[A](implicit eqA: Eq[A]): Eq[TypedExpr[A]] =
    new Eq[TypedExpr[A]] {
      private def eqType(left: Type, right: Type): Boolean =
        Order[Type].eqv(left, right)

      private def eqQuant(
          left: Quantification,
          right: Quantification
      ): Boolean =
        Order[Quantification].eqv(left, right)

      private def eqBindable(left: Bindable, right: Bindable): Boolean =
        Order[Bindable].eqv(left, right)

      private def eqIdentifier(left: Identifier, right: Identifier): Boolean =
        Order[Identifier].eqv(left, right)

      private def eqPackageName(
          left: PackageName,
          right: PackageName
      ): Boolean =
        Order[PackageName].eqv(left, right)

      private def eqPattern(
          left: Pattern[(PackageName, Constructor), Type],
          right: Pattern[(PackageName, Constructor), Type]
      ): Boolean =
        Order[Pattern[(PackageName, Constructor), Type]].eqv(left, right)

      private def eqNel[B](
          left: NonEmptyList[B],
          right: NonEmptyList[B]
      )(eqB: (B, B) => Boolean): Boolean = {
        val leftIt = left.iterator
        val rightIt = right.iterator
        var same = true
        while (same && leftIt.hasNext && rightIt.hasNext) {
          same = eqB(leftIt.next(), rightIt.next())
        }
        same && !leftIt.hasNext && !rightIt.hasNext
      }

      private def eqArgList(
          left: NonEmptyList[(Bindable, Type)],
          right: NonEmptyList[(Bindable, Type)]
      ): Boolean =
        eqNel(left, right) { case ((lb, lt), (rb, rt)) =>
          eqBindable(lb, rb) && eqType(lt, rt)
        }

      private def eqExprs(
          left: NonEmptyList[TypedExpr[A]],
          right: NonEmptyList[TypedExpr[A]]
      ): Boolean =
        eqNel(left, right)(loop)

      private def eqLoopArgs(
          left: NonEmptyList[(Bindable, TypedExpr[A])],
          right: NonEmptyList[(Bindable, TypedExpr[A])]
      ): Boolean =
        eqNel(left, right) { case ((lb, le), (rb, re)) =>
          eqBindable(lb, rb) && loop(le, re)
        }

      private def eqBranches(
          left: NonEmptyList[Branch[A]],
          right: NonEmptyList[Branch[A]]
      ): Boolean =
        eqNel(left, right) { case (lb, rb) =>
          def eqGuardNode(
              left: Option[BranchGuard[A]],
              right: Option[BranchGuard[A]]
          ): Boolean =
            (left, right) match {
              case (None, None)                               => true
              case (Some(BoolGuard(lg)), Some(BoolGuard(rg))) =>
                loop(lg, rg)
              case (
                    Some(MatchGuard(larg, lpattern, lguard)),
                    Some(MatchGuard(rarg, rpattern, rguard))
                  ) =>
                loop(larg, rarg) &&
                eqPattern(lpattern, rpattern) &&
                ((lguard, rguard) match {
                  case (Some(lg), Some(rg)) => loop(lg, rg)
                  case (None, None)         => true
                  case _                    => false
                })
              case _ => false
            }

          val guardsEq = eqGuardNode(lb.guardNode, rb.guardNode)
          guardsEq && eqPattern(lb.pattern, rb.pattern) && loop(
            lb.expr,
            rb.expr
          )
        }

      // Compare the common spine directly so unequal lengths never require
      // flattening the same suffix multiple times.
      @annotation.tailrec
      private def eqBinarySpine(
          left: TypedExpr[A],
          right: TypedExpr[A]
      ): Boolean =
        (left, right) match {
          case (
                App(lf, NonEmptyList(la, lt :: Nil), lr, ltag),
                App(rf, NonEmptyList(ra, rt :: Nil), rr, rtag)
              ) =>
            if (
              eqType(lr, rr) && eqA
                .eqv(ltag, rtag) && loop(lf, rf) && loop(la, ra)
            )
              eqBinarySpine(lt, rt)
            else false
          case _ =>
            loop(left, right)
        }

      private def loop(left: TypedExpr[A], right: TypedExpr[A]): Boolean =
        (left, right) match {
          case (Generic(lq, li), Generic(rq, ri)) =>
            eqQuant(lq, rq) && loop(li, ri)
          case (Annotation(lt, lc, le), Annotation(rt, rc, re)) =>
            eqType(lc, rc) &&
            Hash[SubtypeEvidence].eqv(le, re) &&
            loop(lt, rt)
          case (
                AnnotatedLambda(largs, lexpr, ltag),
                AnnotatedLambda(rargs, rexpr, rtag)
              ) =>
            eqArgList(largs, rargs) &&
            loop(lexpr, rexpr) &&
            eqA.eqv(ltag, rtag)
          case (Local(ln, lt, ltag), Local(rn, rt, rtag)) =>
            eqBindable(ln, rn) && eqType(lt, rt) && eqA.eqv(ltag, rtag)
          case (Global(lp, ln, lt, ltag), Global(rp, rn, rt, rtag)) =>
            eqPackageName(lp, rp) &&
            eqIdentifier(ln, rn) &&
            eqType(lt, rt) &&
            eqA.eqv(ltag, rtag)
          case (
                App(_, NonEmptyList(_, _ :: Nil), _, _),
                App(_, NonEmptyList(_, _ :: Nil), _, _)
              ) =>
            eqBinarySpine(left, right)
          case (App(lf, largs, lres, ltag), App(rf, rargs, rres, rtag)) =>
            eqType(lres, rres) && eqA.eqv(ltag, rtag) &&
            loop(lf, rf) && eqExprs(largs, rargs)
          case (Let(ln, le, lin, lrec, ltag), Let(rn, re, rin, rrec, rtag)) =>
            eqBindable(ln, rn) &&
            loop(le, re) &&
            loop(lin, rin) &&
            Eq[RecursionKind].eqv(lrec, rrec) &&
            eqA.eqv(ltag, rtag)
          case (Loop(largs, lbody, ltag), Loop(rargs, rbody, rtag)) =>
            eqLoopArgs(largs, rargs) &&
            loop(lbody, rbody) &&
            eqA.eqv(ltag, rtag)
          case (Recur(largs, ltype, ltag), Recur(rargs, rtype, rtag)) =>
            eqExprs(largs, rargs) &&
            eqType(ltype, rtype) &&
            eqA.eqv(ltag, rtag)
          case (Literal(llit, lt, ltag), Literal(rlit, rt, rtag)) =>
            Eq[Lit].eqv(llit, rlit) &&
            eqType(lt, rt) &&
            eqA.eqv(ltag, rtag)
          case (
                lm @ Match(larg, lbranches, ltag),
                rm @ Match(rarg, rbranches, rtag)
              ) =>
            (lm.matchKind == rm.matchKind) &&
            loop(larg, rarg) &&
            eqBranches(lbranches, rbranches) &&
            eqA.eqv(ltag, rtag)
          case _ => false
        }

      override def eqv(left: TypedExpr[A], right: TypedExpr[A]): Boolean =
        loop(left, right)
    }

  /** The binders of a Generic: one block of one quantifier, like a block of
    * Type.prefix. A forall over an exists, or an exists over a forall, is two
    * Generic nodes, one inside the other, so the order of the quantifiers is
    * the order of the nodes.
    */
  sealed abstract class Quantification {
    def vars: NonEmptyList[(Type.Var.Bound, Kind)]
    def existList: List[(Type.Var.Bound, Kind)]
    def forallList: List[(Type.Var.Bound, Kind)]

    /** One quantification for `this` over `that`, if both are the same
      * quantifier. Binders of one quantifier commute, so the merged block is
      * the same type. Binders of different quantifiers don't, and stay in
      * separate Generic nodes.
      */
    def concat(that: Quantification): Option[Quantification]

    // Return this quantification, where the vars avoid otherVars
    def unshadow(
        otherVars: Set[Type.Var.Bound]
    ): (Map[Type.Var, Type.TyVar], Quantification) =

      if (vars.exists { case (b, _) => otherVars(b) }) {
        this match {
          case Quantification.ForAll(forAll) =>
            val (m, fa) = Type.unshadow(forAll, otherVars)
            (m, Quantification.ForAll(fa))
          case Quantification.Exists(exists) =>
            val (m, ex) = Type.unshadow(exists, otherVars)
            (m, Quantification.Exists(ex))
        }
      } else (Map.empty, this)

    /** The binders `fn` keeps, if any. */
    def filter(fn: Type.Var.Bound => Boolean): Option[Quantification] =
      NonEmptyList.fromList(vars.filter { case (b, _) => fn(b) }).map { kept =>
        this match {
          case Quantification.ForAll(_) => Quantification.ForAll(kept)
          case Quantification.Exists(_) => Quantification.Exists(kept)
        }
      }

    def existsQuant(fn: ((Type.Var.Bound, Kind)) => Boolean): Boolean
  }

  object Quantification {
    case class ForAll(vars: NonEmptyList[(Type.Var.Bound, Kind)])
        extends Quantification {
      def existList: List[(Type.Var.Bound, Kind)] = Nil
      def forallList: List[(Type.Var.Bound, Kind)] = vars.toList
      def concat(that: Quantification): Option[Quantification] =
        that match {
          case ForAll(vars1) => Some(ForAll(vars ::: vars1))
          case Exists(_)     => None
        }

      def existsQuant(fn: ((Type.Var.Bound, Kind)) => Boolean): Boolean =
        vars.exists(fn)
    }
    case class Exists(vars: NonEmptyList[(Type.Var.Bound, Kind)])
        extends Quantification {
      def existList: List[(Type.Var.Bound, Kind)] = vars.toList
      def forallList: List[(Type.Var.Bound, Kind)] = Nil
      def concat(that: Quantification): Option[Quantification] =
        that match {
          case Exists(evars) => Some(Exists(vars ::: evars))
          case ForAll(_)     => None
        }

      def existsQuant(fn: ((Type.Var.Bound, Kind)) => Boolean): Boolean =
        vars.exists(fn)
    }

    implicit val quantificationOrder: Order[Quantification] =
      new Order[Quantification] {
        val nelist = Order[NonEmptyList[(Type.Var.Bound, Kind)]]

        def compare(a: Quantification, b: Quantification): Int =
          (a, b) match {
            case (ForAll(v0), ForAll(v1)) => nelist.compare(v0, v1)
            case (ForAll(_), Exists(_))   => -1
            case (Exists(_), ForAll(_))   => 1
            case (Exists(v0), Exists(v1)) => nelist.compare(v0, v1)
          }
      }
  }

  sealed abstract class Name[+A] extends TypedExpr[A] with Product

  /** What an Annotation knows about why the type of its term is a subtype of
    * the type it widens to.
    *
    * Inference records the proof it found, and TypeValidator replays it. A
    * proof stays in memory: no file stores one, so a tree that has been written
    * and read has Unrecorded evidence. Finding the proof again takes a search,
    * which only TypeValidator needs, so nothing else pays for it.
    */
  sealed abstract class SubtypeEvidence derives CanEqual {
    def proofOption: Option[SubtypeProof] =
      this match {
        case SubtypeEvidence.Proved(proof) => Some(proof)
        case SubtypeEvidence.Unrecorded    => None
      }

    def mapProof(fn: SubtypeProof => SubtypeProof): SubtypeEvidence =
      this match {
        case SubtypeEvidence.Proved(proof) => SubtypeEvidence.Proved(fn(proof))
        case SubtypeEvidence.Unrecorded    => this
      }

    def traverseProof[F[_]: Applicative](
        fn: SubtypeProof => F[SubtypeProof]
    ): F[SubtypeEvidence] =
      this match {
        case SubtypeEvidence.Proved(proof) =>
          fn(proof).map(SubtypeEvidence.Proved(_))
        case SubtypeEvidence.Unrecorded => Applicative[F].pure(this)
      }
  }
  object SubtypeEvidence {

    /** A replayable proof. Equality and hashing are structural and do not
      * recurse on the JVM stack.
      */
    final case class Proved(proof: SubtypeProof) extends SubtypeEvidence {
      override lazy val hashCode: Int = SubtypeProof.structuralHash.hash(proof)
      override def equals(that: Any): Boolean = that match {
        case other: Proved =>
          SubtypeProof.structuralHash.eqv(proof, other.proof)
        case _ => false
      }
    }
    case object Unrecorded extends SubtypeEvidence

    def apply(proof: SubtypeProof): SubtypeEvidence = Proved(proof)

    /** The two types are the same, possibly after expanding aliases. */
    val same: SubtypeEvidence = Proved(SubtypeProof.Derivation.Same)

    given Hash[SubtypeEvidence] with {
      def hash(ev: SubtypeEvidence): Int = ev.hashCode
      def eqv(a: SubtypeEvidence, b: SubtypeEvidence): Boolean = a == b
    }
  }

  /** This says that the resulting term is generic on a given param
    *
    * The paper says to add TyLam and TyApp nodes, but it never mentions what to
    * do with them
    */
  case class Generic[T](quant: Quantification, in: TypedExpr[T])
      extends TypedExpr[T] {
    lazy val quantType: Type =
      Type.quantify(quant.forallList, quant.existList, in.getType)
    def tag: T = in.tag
  }
  // Annotation really means "widen", the term has a type that is a subtype of coerce, so we are widening
  // to the given type. This happens on Locals/Globals also in their tpe
  // The evidence connects term.getType to coerce. A rewrite that changes
  // either endpoint of a recorded proof has to supply the proof for the new
  // judgment (see SubtypeProof.Derivation.Trans). TypeValidator replays a
  // recorded proof, and searches for one where none is recorded.
  case class Annotation[T](
      term: TypedExpr[T],
      coerce: Type,
      evidence: SubtypeEvidence
  ) extends TypedExpr[T] {
    def tag: T = term.tag
  }
  case class AnnotatedLambda[+T](
      args: NonEmptyList[(Bindable, Type)],
      expr: TypedExpr[T],
      tag: T
  ) extends TypedExpr[T] {

    // This makes sure the args don't shadow any of the items in freeSet
    def unshadow(freeSet: Set[Bindable]): AnnotatedLambda[T] = {
      val clashIdent =
        if (freeSet.isEmpty) Set.empty[Bindable]
        else
          args.iterator.flatMap {
            case (n, _) if freeSet(n) => n :: Nil
            case _                    => Nil
          }.toSet

      if (clashIdent.isEmpty) this
      else {
        // we have to allocate new variables
        type I = Bindable
        def inc(n: I, idx: Int): I =
          n match {
            case Identifier.Name(n) => Identifier.Name(n + idx.toString)
            case _                  => Identifier.Name("a" + idx.toString)
          }

        def alloc(
            head: (I, Type),
            tail: List[(I, Type)],
            avoid: Set[I]
        ): NonEmptyList[(I, Type)] = {
          val (ident, tpe) = head
          val ident1 =
            if (clashIdent(ident)) {
              // the following iterator is infinite and distinct, and the avoid
              // set is finite, so the get here must terminate in at most avoid.size
              // steps
              Iterator
                .from(0)
                .map(i => inc(ident, i))
                .collectFirst { case n if !avoid(n) => n }
                .get

            } else ident

          tail match {
            case Nil    => NonEmptyList.one((ident1, tpe))
            case h :: t =>
              (ident1, tpe) :: alloc(h, t, avoid + ident1)
          }
        }

        val avoids = freeSet | freeVarsSet(expr :: Nil)
        val newArgs = alloc(args.head, args.tail, avoids)
        val resSub = args.iterator
          .map(_._1)
          .zip(newArgs.iterator.map(_._1))
          .toMap

        val expr1 = substituteAll(resSub, expr)

        AnnotatedLambda(newArgs, expr1, tag)
      }
    }
  }

  case class Local[+T](name: Bindable, tpe: Type, tag: T) extends Name[T]
  case class Global[T](pack: PackageName, name: Identifier, tpe: Type, tag: T)
      extends Name[T]
  case class App[T](
      fn: TypedExpr[T],
      args: NonEmptyList[TypedExpr[T]],
      result: Type,
      tag: T
  ) extends TypedExpr[T]
  case class Let[T](
      arg: Bindable,
      expr: TypedExpr[T],
      in: TypedExpr[T],
      recursive: RecursionKind,
      tag: T
  ) extends TypedExpr[T] {
    def unshadowResult(freeSet: Set[Bindable]): Let[T] = {
      val clashIdent =
        if (freeSet(arg)) Set(arg)
        else Set.empty

      if (clashIdent.isEmpty) this
      else {
        // we have to allocate new let
        val avoids = freeSet | freeVarsSet(in :: expr :: Nil)
        type I = Bindable
        def inc(n: I, idx: Int): I =
          n match {
            case Identifier.Name(n) => Identifier.Name(n + idx.toString)
            case _                  => Identifier.Name("a" + idx.toString)
          }

        val arg1 = Iterator
          .from(0)
          .map(i => inc(arg, i))
          .collectFirst { case n if !avoids(n) => n }
          .get

        val in1 = substituteAll(Map(arg -> arg1), in)

        copy(arg = arg1, in = in1)
      }
    }

    def unshadowBoth(freeSet: Set[Bindable]): Let[T] = {
      val clashIdent =
        if (freeSet(arg)) Set(arg)
        else Set.empty

      if (clashIdent.isEmpty) this
      else {
        // we have to allocate new let
        val avoids = freeSet | freeVarsSet(in :: expr :: Nil)
        type I = Bindable
        def inc(n: I, idx: Int): I =
          n match {
            case Identifier.Name(n) => Identifier.Name(n + idx.toString)
            case _                  => Identifier.Name("a" + idx.toString)
          }

        val arg1 = Iterator
          .from(0)
          .map(i => inc(arg, i))
          .collectFirst { case n if !avoids(n) => n }
          .get

        val resSub = Map(arg -> arg1)
        val expr1 = substituteAll(resSub, expr)
        val in1 = substituteAll(resSub, in)

        copy(arg = arg1, expr = expr1, in = in1)
      }
    }
  }
  case class Loop[T](
      args: NonEmptyList[(Bindable, TypedExpr[T])],
      body: TypedExpr[T],
      tag: T
  ) extends TypedExpr[T] {
    def unshadowBody(freeSet: Set[Bindable]): Loop[T] = {
      val clashIdent =
        if (freeSet.isEmpty) Set.empty[Bindable]
        else
          args.iterator.flatMap {
            case (n, _) if freeSet(n) => n :: Nil
            case _                    => Nil
          }.toSet

      if (clashIdent.isEmpty) this
      else {
        type I = Bindable
        def inc(n: I, idx: Int): I =
          n match {
            case Identifier.Name(n) => Identifier.Name(n + idx.toString)
            case _                  => Identifier.Name("a" + idx.toString)
          }

        def alloc(
            head: (I, TypedExpr[T]),
            tail: List[(I, TypedExpr[T])],
            avoid: Set[I]
        ): NonEmptyList[(I, TypedExpr[T])] = {
          val (ident, expr) = head
          val ident1 =
            if (clashIdent(ident)) {
              Iterator
                .from(0)
                .map(i => inc(ident, i))
                .collectFirst { case n if !avoid(n) => n }
                .get
            } else ident

          tail match {
            case Nil    => NonEmptyList.one((ident1, expr))
            case h :: t =>
              (ident1, expr) :: alloc(h, t, avoid + ident1)
          }
        }

        val avoids = freeSet | freeVarsSet(body :: args.toList.map(_._2))
        val newArgs = alloc(args.head, args.tail, avoids)
        val resSub = args.iterator
          .map(_._1)
          .zip(newArgs.iterator.map(_._1))
          .toMap

        val body1 = substituteAll(resSub, body)
        Loop(newArgs, body1, tag)
      }
    }
  }
  case class Recur[T](
      args: NonEmptyList[TypedExpr[T]],
      tpe: Type,
      tag: T
  ) extends TypedExpr[T]
  // TODO, this shouldn't have a type, we know the type from Lit currently
  case class Literal[T](lit: Lit, tpe: Type, tag: T) extends TypedExpr[T]
  sealed trait BranchGuardKind
  object BranchGuardKind {
    case object Bool extends BranchGuardKind
    case object Match extends BranchGuardKind
  }

  sealed trait BranchGuard[+T]
  object BranchGuard {
    def kind[T](guard: BranchGuard[T]): BranchGuardKind =
      guard match {
        case BoolGuard(_)        => BranchGuardKind.Bool
        case MatchGuard(_, _, _) => BranchGuardKind.Match
      }

    def foldExpr[T, A](guard: BranchGuard[T], init: A)(
        fn: (A, TypedExpr[T]) => A
    ): A =
      foldScopedExpr(guard, init)(fn, fn)

    def foldScopedExpr[T, A](guard: BranchGuard[T], init: A)(
        outerFn: (A, TypedExpr[T]) => A,
        innerFn: (A, TypedExpr[T]) => A
    ): A =
      guard match {
        case BoolGuard(expr) =>
          outerFn(init, expr)
        case MatchGuard(arg, _, guardOpt) =>
          val withArg = outerFn(init, arg)
          guardOpt.fold(withArg)(innerFn(withArg, _))
      }

    /** Like foldExpr, but fn sees the expressions in reverse: a MatchGuard's
      * inner guard before its argument. Pushing them onto a stack this way
      * leaves them to pop in foldExpr's order, the order traverse visits them.
      */
    def foldExprReverse[T, A](guard: BranchGuard[T], init: A)(
        fn: (A, TypedExpr[T]) => A
    ): A =
      guard match {
        case BoolGuard(expr) =>
          fn(init, expr)
        case MatchGuard(arg, _, guardOpt) =>
          fn(guardOpt.fold(init)(fn(init, _)), arg)
      }

    def iterator[T](guard: BranchGuard[T]): Iterator[TypedExpr[T]] =
      guard match {
        case BoolGuard(expr)              => Iterator.single(expr)
        case MatchGuard(arg, _, guardOpt) =>
          Iterator.single(arg) ++ guardOpt.iterator
      }

    def mapExpr[T, U](
        guard: BranchGuard[T]
    )(fn: TypedExpr[T] => TypedExpr[U]): BranchGuard[U] =
      mapExprScoped(guard)(fn, fn)

    def mapExprScoped[T, U](
        guard: BranchGuard[T]
    )(
        outerFn: TypedExpr[T] => TypedExpr[U],
        innerFn: TypedExpr[T] => TypedExpr[U]
    ): BranchGuard[U] =
      guard match {
        case BoolGuard(expr) =>
          BoolGuard(outerFn(expr))
        case guard @ MatchGuard(arg, pattern, guardOpt) =>
          MatchGuard(
            outerFn(arg),
            pattern,
            guardOpt.map(innerFn)
          )(using guard.patternRegion)
      }

    def traverseExpr[T, U, F[_]: Applicative](
        guard: BranchGuard[T]
    )(fn: TypedExpr[T] => F[TypedExpr[U]]): F[BranchGuard[U]] =
      traverseExprScoped(guard)(fn, fn)

    def traverseExprScoped[T, U, F[_]: Applicative](
        guard: BranchGuard[T]
    )(
        outerFn: TypedExpr[T] => F[TypedExpr[U]],
        innerFn: TypedExpr[T] => F[TypedExpr[U]]
    ): F[BranchGuard[U]] =
      guard match {
        case BoolGuard(expr) =>
          outerFn(expr).map(BoolGuard(_))
        case guard @ MatchGuard(arg, pattern, guardOpt) =>
          (
            outerFn(arg),
            guardOpt.traverse(innerFn)
          ).mapN { (arg1, guard1) =>
            MatchGuard(arg1, pattern, guard1)(using guard.patternRegion)
          }
      }

    def bindNames[T](guard: BranchGuard[T]): List[Bindable] =
      guard match {
        case BoolGuard(_)              => Nil
        case MatchGuard(_, pattern, _) => pattern.names
      }

    def isEffectivelyUnguarded[T](guard: BranchGuard[T]): Boolean =
      guard match {
        case BoolGuard(_)                     => false
        case MatchGuard(_, pattern, guardOpt) =>
          pattern.definitelyTotal && guardOpt.isEmpty
      }

    def toExpr[T](guard: BranchGuard[T]): TypedExpr[T] =
      guard match {
        case BoolGuard(expr) =>
          expr
        case matchGuard @ MatchGuard(arg, pattern, guardOpt) =>
          val trueExpr =
            TypedExpr.Global(
              PackageName.PredefName,
              PredefNames.True,
              Type.BoolType,
              arg.tag
            )
          val falseExpr =
            TypedExpr.Global(
              PackageName.PredefName,
              PredefNames.False,
              Type.BoolType,
              arg.tag
            )
          Match(
            arg,
            NonEmptyList.of(
              Branch(pattern, guardOpt, trueExpr)(using
                matchGuard.patternRegion
              ),
              Branch(Pattern.WildCard, None, falseExpr)(using
                matchGuard.patternRegion
              )
            ),
            arg.tag
          )
      }
  }
  final case class BoolGuard[+T](expr: TypedExpr[T]) extends BranchGuard[T]
  final case class MatchGuard[+T](
      arg: TypedExpr[T],
      pattern: Pattern[(PackageName, Constructor), Type],
      guard: Option[TypedExpr[T]]
  )(using val patternRegion: Region)
      extends BranchGuard[T]

  final case class Branch[+T] private (
      pattern: Pattern[(PackageName, Constructor), Type],
      guardNode: Option[BranchGuard[T]],
      expr: TypedExpr[T]
  )(using val patternRegion: Region) {
    def guard: Option[TypedExpr[T]] =
      guardNode.map(BranchGuard.toExpr(_))

    // The guard helpers below are inline, with inline function arguments, so
    // a branch without a guard allocates no closures.
    inline def foldGuardExpr[A](init: A)(inline fn: (A, TypedExpr[T]) => A): A =
      guardNode match {
        case None        => init
        case Some(guard) => BranchGuard.foldExpr(guard, init)(fn)
      }

    // foldGuardExpr in reverse, for pushing the guard expressions onto a stack
    inline def foldGuardExprReverse[A](init: A)(
        inline fn: (A, TypedExpr[T]) => A
    ): A =
      guardNode match {
        case None        => init
        case Some(guard) => BranchGuard.foldExprReverse(guard, init)(fn)
      }

    inline def foldGuardExprScoped[A](init: A)(
        inline outerFn: (A, TypedExpr[T]) => A,
        inline innerFn: (A, TypedExpr[T]) => A
    ): A =
      guardNode match {
        case None        => init
        case Some(guard) =>
          BranchGuard.foldScopedExpr(guard, init)(outerFn, innerFn)
      }

    inline def mapGuardNodeExpr[T1 >: T](
        inline fn: TypedExpr[T] => TypedExpr[T1]
    ): Option[BranchGuard[T1]] =
      mapGuardNodeScoped(identity, fn, fn)

    def guardPattern: Option[Pattern[(PackageName, Constructor), Type]] =
      guardNode.collect { case MatchGuard(_, pattern, _) => pattern }

    inline def mapGuardNodeScoped[T1 >: T](
        inline patternFn: Pattern[(PackageName, Constructor), Type] => Pattern[
          (PackageName, Constructor),
          Type
        ],
        inline outerFn: TypedExpr[T] => TypedExpr[T1],
        inline innerFn: TypedExpr[T] => TypedExpr[T1]
    ): Option[BranchGuard[T1]] =
      guardNode match {
        case None =>
          None
        case Some(BoolGuard(guardExpr)) =>
          val guardExpr1 = outerFn(guardExpr)
          if (guardExpr1 eq guardExpr) guardNode
          else Some(BoolGuard(guardExpr1))
        case Some(guard @ MatchGuard(argExpr, pattern, guardExpr)) =>
          val argExpr1 = outerFn(argExpr)
          val argSame = argExpr1 eq argExpr
          val pattern1 = patternFn(pattern)
          val patternSame = pattern1 == pattern
          val (guardExpr1, innerGuardSame) =
            guardExpr match {
              case Some(innerGuard) =>
                val innerGuard1 = innerFn(innerGuard)
                if (innerGuard1 eq innerGuard) (guardExpr, true)
                else (Some(innerGuard1), false)
              case None =>
                (None, true)
            }
          if (argSame && patternSame && innerGuardSame)
            guardNode
          else
            Some(
              MatchGuard(argExpr1, pattern1, guardExpr1)(using
                guard.patternRegion
              )
            )
      }

    inline def mapGuardNodeExprScoped[T1 >: T](
        inline outerFn: TypedExpr[T] => TypedExpr[T1],
        inline innerFn: TypedExpr[T] => TypedExpr[T1]
    ): Option[BranchGuard[T1]] =
      mapGuardNodeScoped(identity, outerFn, innerFn)

    def traverseGuardNodeExpr[T1 >: T, F[_]: Applicative](
        fn: TypedExpr[T] => F[TypedExpr[T1]]
    ): F[Option[BranchGuard[T1]]] =
      traverseGuardNodeScoped(Applicative[F].pure(_), fn, fn)

    def traverseGuardNodeScoped[T1 >: T, F[_]: Applicative](
        patternFn: Pattern[(PackageName, Constructor), Type] => F[
          Pattern[(PackageName, Constructor), Type]
        ],
        outerFn: TypedExpr[T] => F[TypedExpr[T1]],
        innerFn: TypedExpr[T] => F[TypedExpr[T1]]
    ): F[Option[BranchGuard[T1]]] =
      guardNode.traverse {
        case BoolGuard(expr) =>
          outerFn(expr).map(BoolGuard(_))
        case guard @ MatchGuard(argExpr, pattern, guardExpr) =>
          (
            patternFn(pattern),
            outerFn(argExpr),
            guardExpr.traverse(innerFn)
          ).mapN { (pattern1, argExpr1, guardExpr1) =>
            MatchGuard(argExpr1, pattern1, guardExpr1)(using
              guard.patternRegion
            )
          }
      }

    def traverseGuardNodeExprScoped[T1 >: T, F[_]: Applicative](
        outerFn: TypedExpr[T] => F[TypedExpr[T1]],
        innerFn: TypedExpr[T] => F[TypedExpr[T1]]
    ): F[Option[BranchGuard[T1]]] =
      traverseGuardNodeScoped(Applicative[F].pure(_), outerFn, innerFn)

    def guardExprIterator: Iterator[TypedExpr[T]] =
      guardNode.iterator.flatMap(BranchGuard.iterator(_))

    def guardBindings: List[Bindable] =
      guardNode.toList.flatMap(BranchGuard.bindNames(_))

    def allBindings: List[Bindable] =
      pattern.names ::: guardBindings

    def isEffectivelyUnguarded: Boolean =
      guardNode.forall(BranchGuard.isEffectivelyUnguarded(_))

    private[bosatsu] def copyNode[T1 >: T](
        pattern: Pattern[(PackageName, Constructor), Type],
        guardNode: Option[BranchGuard[T1]],
        expr: TypedExpr[T1]
    )(using patternRegion: Region): Branch[T1] =
      Branch.fromGuardNode(pattern, guardNode, expr)(using patternRegion)
  }
  object Branch {
    @scala.annotation.targetName("applyTypedExprGuard")
    def apply[T](
        pattern: Pattern[(PackageName, Constructor), Type],
        guard: Option[TypedExpr[T]],
        expr: TypedExpr[T]
    )(using patternRegion: Region): Branch[T] =
      new Branch(pattern, guard.map(BoolGuard(_)), expr)

    def fromGuardNode[T](
        pattern: Pattern[(PackageName, Constructor), Type],
        guardNode: Option[BranchGuard[T]],
        expr: TypedExpr[T]
    )(using patternRegion: Region): Branch[T] =
      new Branch(pattern, guardNode, expr)

    // a zero allocation match result: pattern, guard expression and body
    final class BranchMatch[+T](val branch: Branch[T]) extends AnyVal {
      def isEmpty: false = false
      def get: BranchMatch[T] = this
      def _1: Pattern[(PackageName, Constructor), Type] = branch.pattern
      def _2: Option[TypedExpr[T]] = branch.guard
      def _3: TypedExpr[T] = branch.expr
    }

    def unapply[T](branch: Branch[T]): BranchMatch[T] = new BranchMatch(branch)

    // a zero allocation match result: pattern and body
    final class UnguardedMatch[+T](val branch: Branch[T]) extends AnyVal {
      def isEmpty: Boolean = branch.guardNode.nonEmpty
      def get: UnguardedMatch[T] = this
      def _1: Pattern[(PackageName, Constructor), Type] = branch.pattern
      def _2: TypedExpr[T] = branch.expr
    }

    /** A branch without a guard, as its pattern and body. Unlike Branch, this
      * never builds the expression of a MatchGuard.
      */
    object Unguarded {
      def unapply[T](branch: Branch[T]): UnguardedMatch[T] =
        new UnguardedMatch(branch)
    }
  }
  final case class MatchExpr[+T](
      matchKind: MatchKind = MatchKind.Match,
      arg: TypedExpr[T],
      branches: NonEmptyList[Branch[T]],
      tag: T
  ) extends TypedExpr[T]

  type Match[+T] = MatchExpr[T]
  object Match {
    def apply[T](
        arg: TypedExpr[T],
        branches: NonEmptyList[Branch[T]],
        tag: T
    ): MatchExpr[T] =
      MatchExpr(MatchKind.Match, arg, branches, tag)

    def apply[T](
        matchKind: MatchKind,
        arg: TypedExpr[T],
        branches: NonEmptyList[Branch[T]],
        tag: T
    ): MatchExpr[T] =
      MatchExpr(matchKind, arg, branches, tag)

    // a zero allocation match result: arg, branches and tag
    final class MatchMatch[+T](val m: MatchExpr[T]) extends AnyVal {
      def isEmpty: false = false
      def get: MatchMatch[T] = this
      def _1: TypedExpr[T] = m.arg
      def _2: NonEmptyList[Branch[T]] = m.branches
      def _3: T = m.tag
    }

    def unapply[T](m: MatchExpr[T]): MatchMatch[T] = new MatchMatch(m)
  }

  final case class App2Step[T](
      fn: TypedExpr[T],
      arg: TypedExpr[T],
      result: Type,
      tag: T
  )

  // Flatten right-deep binary application chains:
  // f0(x0, f1(x1, ... fn(xn, last)))
  // into steps [(f0, x0), (f1, x1), ...] and the final `last`.
  def flattenApp2[T](
      root: App[T]
  ): Option[(NonEmptyList[App2Step[T]], TypedExpr[T])] =
    flattenApp2[T](root, _ => true)

  def flattenApp2[T](
      root: App[? <: T],
      acceptFn: TypedExpr[T] => Boolean
  ): Option[(NonEmptyList[App2Step[T]], TypedExpr[T])] = {
    val steps = List.newBuilder[App2Step[T]]
    var cursor: TypedExpr[T] = root
    var collecting = true

    while (collecting) {
      cursor match {
        case App(fn, NonEmptyList(arg, rhs :: Nil), result, tag)
            if acceptFn(fn) =>
          steps += App2Step(fn, arg, result, tag)
          cursor = rhs
        case _ =>
          collecting = false
      }
    }

    NonEmptyList.fromList(steps.result()).map((_, cursor))
  }

  def rebuildApp2[T](
      steps: NonEmptyList[App2Step[T]],
      last: TypedExpr[T]
  ): TypedExpr[T] = {
    var res = last
    val rev = steps.toList.reverseIterator
    while (rev.hasNext) {
      val step = rev.next()
      res = App(step.fn, NonEmptyList.of(step.arg, res), step.result, step.tag)
    }
    res
  }

  private[bosatsu] def mapApp2[T](
      root: App[? <: T],
      acceptFn: TypedExpr[T] => Boolean
  )(
      mapExpr: TypedExpr[T] => TypedExpr[T],
      mapType: Type => Type
  ): Option[TypedExpr[T]] =
    flattenApp2(root, acceptFn).map { case (steps, last) =>
      val mappedSteps = ListUtil.mapConserveNel(steps) { step =>
        val fn = mapExpr(step.fn)
        val arg = mapExpr(step.arg)
        val result = mapType(step.result)
        if ((fn eq step.fn) && (arg eq step.arg) && (result == step.result))
          step
        else step.copy(fn = fn, arg = arg, result = result)
      }
      val mappedLast = mapExpr(last)
      if ((mappedSteps eq steps) && (mappedLast eq last)) root
      else rebuildApp2(mappedSteps, mappedLast)
    }

  private[bosatsu] def mapAppChildren[T](app: App[T])(
      mapExpr: TypedExpr[T] => TypedExpr[T]
  ): TypedExpr[T] =
    mapApp2[T](app, _ => true)(mapExpr, identity).getOrElse {
      val fn = mapExpr(app.fn)
      val args = ListUtil.mapConserveNel(app.args)(mapExpr)
      if ((fn eq app.fn) && (args eq app.args)) app
      else App(fn, args, app.result, app.tag)
    }

  private[bosatsu] def appChildrenExist[T](app: App[T])(
      predicate: TypedExpr[T] => Boolean
  ): Boolean =
    flattenApp2(app) match {
      case Some((steps, last)) =>
        steps.exists(step => predicate(step.fn) || predicate(step.arg)) ||
        predicate(last)
      case None =>
        predicate(app.fn) || app.args.exists(predicate)
    }

  private[bosatsu] def foldAppChildren[T, B](app: App[T], initial: B)(
      step: (B, TypedExpr[T]) => B
  ): B = {
    // These folds visit the leaves of an application in function then
    // argument order. Infix chains may nest on the left as well as the
    // right. Stop at every non-application so the caller handles its scope.
    @annotation.tailrec
    def loop(todo: List[TypedExpr[T]], acc: B): B =
      todo match {
        case Nil                         => acc
        case App(fn, args, _, _) :: rest =>
          loop(fn :: (args.toList ::: rest), acc)
        case child :: rest => loop(rest, step(acc, child))
      }

    loop(app :: Nil, initial)
  }

  sealed trait Domain {
    type TypeKind <: Type
    type ExprKind[+A] <: TypedExpr[A]
    type Co = FunctionK[TypedExpr, ExprKind]

    def Annotation[T](
        term: TypedExpr[T],
        coerce: TypeKind,
        evidence: SubtypeEvidence
    ): ExprKind[T]

    def App[T](
        fn: TypedExpr[T],
        args: NonEmptyList[TypedExpr[T]],
        result: TypeKind,
        tag: T
    ): ExprKind[T]
  }

  object Domain {
    val TypeDom: Domain {
      type TypeKind = Type
      type ExprKind[+A] = TypedExpr[A]
    } = new Domain {
      type TypeKind = Type
      type ExprKind[+A] = TypedExpr[A]

      def Annotation[T](
          term: TypedExpr[T],
          coerce: Type,
          evidence: SubtypeEvidence
      ): TypedExpr[T] =
        ann(term, coerce, evidence)

      def App[T](
          fn: TypedExpr[T],
          args: NonEmptyList[TypedExpr[T]],
          result: Type,
          tag: T
      ): TypedExpr[T] = TypedExpr.App(fn, args, result, tag)
    }

    val RhoDom: Domain {
      type TypeKind = Type.Rho
      type ExprKind[+A] = Rho[A]
    } = new Domain {
      type TypeKind = Type.Rho
      type ExprKind[+A] = Rho[A]

      def Annotation[T](
          term: TypedExpr[T],
          coerce: Type.Rho,
          evidence: SubtypeEvidence
      ): Rho[T] =
        annRho(term, coerce, evidence)

      def App[T](
          fn: TypedExpr[T],
          args: NonEmptyList[TypedExpr[T]],
          result: Type.Rho,
          tag: T
      ): Rho[T] =
        Rho.App(fn, args, result, tag)
    }
  }

  export RhoImpl.Rho

  /** Rho is transparent only inside this object, so a Rho built anywhere else
    * comes from one of these constructors.
    */
  object RhoImpl {

    /** A TypedExpr.Rho[A] is just a TypedExpr that is guaranteed to have
      * getType.isInstance[Type.Rho]
      */
    opaque type Rho[+A] <: TypedExpr[A] =
      TypedExpr[A] // an expression with a Rho type (no top level forall)

    object Rho {
      def substTyExpr[A](
          keys: NonEmptyList[Type.Var],
          vals: NonEmptyList[Type.Tau],
          expr: Rho[A]
      ): Rho[A] = {
        // replaceing vars with Taus can't make break Rho-ness
        val fn = Type.substTy(keys, vals)
        expr.traverseType[Id](fn)
      }

      inline def exists[A](
          nel: NonEmptyList[(Type.Var.Bound, Kind)],
          rho: Rho[A]
      ): Rho[A] =
        // adding an existential wrapper on a Rho keeps it a rho
        TypedExpr.quantVars(
          forallList = Nil,
          existList = nel.toList,
          rho
        )

      def Annotation[A](
          term: TypedExpr[A],
          coerce: Type.Rho,
          evidence: SubtypeEvidence
      ): Rho[A] =
        // the type of Annotation is coerce, which is a Rho
        TypedExpr.Annotation(term, coerce, evidence)

      def App[A](
          fn: TypedExpr[A],
          args: NonEmptyList[TypedExpr[A]],
          result: Type.Rho,
          tag: A
      ): Rho[A] =
        // the type of App is result, which is a Rho
        TypedExpr.App(fn, args, result, tag)

      def AnnotatedLambda[A](
          args: NonEmptyList[(Bindable, Type)],
          expr: TypedExpr[A],
          tag: A
      ): Rho[A] =
        // Function types are always Rho types
        TypedExpr.AnnotatedLambda(args, expr, tag)

      def Let[A](
          name: Bindable,
          rhs: TypedExpr[A],
          body: Rho[A],
          recursive: RecursionKind,
          tag: A
      ): Rho[A] =
        // if the body is Rho, this is a Let-rho
        TypedExpr.Let(name, rhs, body, recursive, tag)

      def letAllNonRec[A](
          binds: NonEmptyList[(Bindable, TypedExpr[A])],
          in: Rho[A],
          tag: A
      ): Rho[A] =
        // lets have the type of their body
        TypedExpr.letAllNonRec(binds, in, tag)

      def letAllNonRecWithTags[A](
          binds: List[(Bindable, TypedExpr[A], A)],
          in: Rho[A]
      ): Rho[A] =
        // lets have the type of their body
        TypedExpr.letAllNonRecWithTags(binds, in)

      def Loop[A](
          args: NonEmptyList[(Bindable, TypedExpr[A])],
          body: Rho[A],
          tag: A
      ): Rho[A] =
        // a Loop has the type of its body
        TypedExpr.Loop(args, body, tag)

      def Match[A](
          matchKind: MatchKind,
          arg: TypedExpr[A],
          branches: NonEmptyList[Branch[A]],
          tag: A
      ): Rho[A] =
        // if all branches are Rho this is Rho
        TypedExpr.Match(matchKind, arg, branches, tag)

      // For an expression whose type is a Type.Rho, which the caller found
      // sameAs another (see sameRho). This is trusted, not checked.
      private[TypedExpr] def trustSameAs[A](expr: TypedExpr[A]): Rho[A] = expr

      /** Whether t is a Type.Rho that is sameAs rho. sameAs compares normalized
        * types, and normalizing drops unused binders, so `forall a. Int` is
        * sameAs `Int`, but it is not a Rho: an expression of that type can't be
        * trusted as a Rho.
        *
        * A Generic's getType is normalized, so a Generic whose binders its type
        * does not use already has a Rho type and is trusted. Only a node that
        * keeps a type it was given, such as a Local or Global of a binding
        * annotated `forall a. Int`, or an Annotation to that type, can fail
        * this while sameAs holds, and its coercion then annotates it, as for
        * any instantiation of a Local. TypedExprNormalization drops an
        * annotation whose term's type is sameAs its target.
        */
      private[TypedExpr] def sameRho(t: Type, rho: Type.Rho): Boolean =
        t match {
          case r: Type.Rho => r.sameAs(rho)
          case _           => false
        }

      // Throw illegal argument exception if this isn't true,
      // should always be true by construction, but this runtime check is to detect compiler bugs
      def assertRho[A](r: TypedExpr[A]): Rho[A] =
        r.getType match {
          case _: Type.Rho => r
          case _           =>
            throw new IllegalArgumentException(
              s"type not Rho: ${r.reprString}"
            )
        }

      def zonkMeta[F[_]: Applicative, A](rho: Rho[A])(
          fn: Type.Meta => F[Option[Type.Tau]]
      ): F[Rho[A]] =
        // zonking preserves Rho-ness
        TypedExpr.zonkMeta(rho)(fn)

      extension [A](rho: Rho[A])
        /** The type of rho, which is a Type.Rho: the constructors above build
          * nodes of Rho types, and trustSameAs is only used where the type is a
          * Rho (sameRho). getType returns a Type, so this match only recovers
          * what they established.
          */
        def getRhoType: Type.Rho =
          rho.getType match {
            case r: Type.Rho => r
            // $COVERAGE-OFF$ unreachable: every Rho has a Rho type
            case _ =>
              throw new IllegalArgumentException(
                s"type not Rho: ${rho.reprString}"
              )
            // $COVERAGE-ON$
          }
    }
  }

  def letAllNonRec[T](
      binds: NonEmptyList[(Bindable, TypedExpr[T])],
      in: TypedExpr[T],
      tag: T
  ): Let[T] = {
    var res: TypedExpr[T] = in
    val rev = binds.toList.reverseIterator
    while (rev.hasNext) {
      val (n, ne) = rev.next()
      res = Let(n, ne, res, RecursionKind.NonRecursive, tag)
    }
    // NonEmptyList input guarantees at least one Let is created.
    res.asInstanceOf[Let[T]]
  }

  // Flatten only the leading non-recursive let-chain.
  // The returned tail is guaranteed not to be a non-recursive Let.
  def flattenLets[T](
      te: TypedExpr[T]
  ): (List[(Bindable, TypedExpr[T], T)], TypedExpr[T]) = {
    val lets = List.newBuilder[(Bindable, TypedExpr[T], T)]
    var cursor = te
    var keepGoing = true

    while (keepGoing) {
      cursor match {
        case Let(arg, rhs, in, RecursionKind.NonRecursive, tag) =>
          lets += ((arg, rhs, tag))
          cursor = in
        case _ =>
          keepGoing = false
      }
    }

    (lets.result(), cursor)
  }

  def letAllNonRecWithTags[T](
      binds: List[(Bindable, TypedExpr[T], T)],
      in: TypedExpr[T]
  ): TypedExpr[T] = {
    var res = in
    val rev = binds.reverseIterator
    while (rev.hasNext) {
      val (n, ne, tag) = rev.next()
      res = Let(n, ne, res, RecursionKind.NonRecursive, tag)
    }
    res
  }

  /** If we expect expr to be a lambda of the given arity, return the parameter
    * names and types and the rest of the body
    */
  def toArgsBody[A](
      arity: Int,
      expr: TypedExpr[A]
  ): Option[(NonEmptyList[(Bindable, Type)], TypedExpr[A])] =
    expr match {
      case Generic(_, e)                  => toArgsBody(arity, e)
      case Annotation(e, _, _)            => toArgsBody(arity, e)
      case AnnotatedLambda(args, expr, _) =>
        if (args.length == arity) {
          Some((args, expr))
        } else {
          None
        }
      case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
        val (lets, tail) = flattenLets(let)
        toArgsBody(arity, tail).flatMap { case (args, body0) =>
          val rev = lets.reverseIterator
          var ok = true
          var body = body0
          while (ok && rev.hasNext) {
            val (arg, rhs, letTag) = rev.next()
            if (args.exists(_._1 == arg)) ok = false
            else body = Let(arg, rhs, body, RecursionKind.NonRecursive, letTag)
          }
          if (ok) Some((args, body))
          else None
        }
      case Let(arg, e, in, r, t) =>
        toArgsBody(arity, in).flatMap { case (args, body) =>
          // if args0 don't shadow arg, we can push
          // it down
          if (args.exists(_._1 == arg)) {
            // this we shadow, so we
            // can't lift, we could alpha-rename to
            // deal with this case
            None
          } else {
            // push it down:
            Some((args, Let(arg, e, body, r, t)))
          }
        }
      case m @ Match(arg, branches, tag) =>
        val argSetO = branches.traverse { branch =>
          toArgsBody(arity, branch.expr).flatMap { case (n, b1) =>
            val nset: Bindable => Boolean = n.iterator.map(_._1).toSet
            if (branch.pattern.names.exists(nset)) {
              // this we shadow, so we
              // can't lift, we could alpha-rename to
              // deal with this case
              None
            } else {
              Some(
                (
                  n,
                  branch.copyNode(branch.pattern, branch.guardNode, b1)(using
                    branch.patternRegion
                  )
                )
              )
            }
          }
        }

        argSetO.flatMap { argSet =>
          if (argSet.map(_._1).toList.toSet.size == 1) {
            Some(
              (argSet.head._1, Match(m.matchKind, arg, argSet.map(_._2), tag))
            )
          } else {
            None
          }
        }
      case _ => None
    }

  private def sourceArgPatternsFromTag(
      tag: Declaration
  ): Option[List[Pattern.Parsed]] =
    tag match {
      case Declaration.Lambda(sourceArgs, _) =>
        Some(sourceArgs.toList)
      case Declaration.DefFn(
            DefStatement(_, _, sourceArgGroups, _, _)
          ) =>
        Some(sourceArgGroups.toList.flatMap(_.toList))
      case _ =>
        None
    }

  // Recover source argument patterns for an AnnotatedLambda when available.
  // This preserves user-written patterns for lint-style checks that should
  // reason about source-level binders, not only desugared typed arguments.
  def sourceLambdaArgs(
      te: TypedExpr[Declaration]
  ): List[Pattern.Parsed] = {
    @annotation.tailrec
    def loop(
        expr: TypedExpr[Declaration],
        outerSource: Option[List[Pattern.Parsed]]
    ): List[Pattern.Parsed] =
      expr match {
        case Generic(_, in) =>
          loop(in, outerSource.orElse(sourceArgPatternsFromTag(expr.tag)))
        case Annotation(in, _, _) =>
          loop(in, outerSource.orElse(sourceArgPatternsFromTag(expr.tag)))
        case AnnotatedLambda(args, _, tag) =>
          sourceArgPatternsFromTag(tag)
            .orElse(outerSource)
            .getOrElse(args.toList.map { case (name, _) => Pattern.Var(name) })
        case _ =>
          Nil
      }

    loop(te, None)
  }

  /** A branch guard whose expressions have been traversed into F. */
  private enum GuardF[F[_], B] {
    case NoGuard()
    case Bool(exprF: F[TypedExpr[B]])
    case Mtch(
        argF: F[TypedExpr[B]],
        pattern: Pattern[(PackageName, Constructor), Type],
        innerF: Option[F[TypedExpr[B]]],
        patternRegion: Region
    )
  }

  private object GuardF {
    // Rebuild the branch, keeping the guard pattern.
    def branch[F[_]: Applicative, B](
        pattern: Pattern[(PackageName, Constructor), Type],
        patternRegion: Region,
        guard: GuardF[F, B],
        exprF: F[TypedExpr[B]]
    ): F[Branch[B]] =
      guard match {
        case NoGuard() =>
          exprF.map(Branch.fromGuardNode(pattern, None, _)(using patternRegion))
        case Bool(guardF) =>
          (guardF, exprF).mapN { (guardExpr, expr) =>
            Branch.fromGuardNode(pattern, Some(BoolGuard(guardExpr)), expr)(
              using patternRegion
            )
          }
        case Mtch(argF, guardPattern, innerF, guardRegion) =>
          (argF, innerF.sequence, exprF).mapN { (argExpr, inner, expr) =>
            Branch.fromGuardNode(
              pattern,
              Some(MatchGuard(argExpr, guardPattern, inner)(using guardRegion)),
              expr
            )(using patternRegion)
          }
      }
  }

  private trait StackTraverseHandler[F[_], A, B, C] {
    type BranchPattern = Pattern[(PackageName, Constructor), Type]

    def childContextForGeneric(quant: Quantification, ctx: C): C
    def local(
        name: Bindable,
        tpe: Type,
        tag: A,
        ctx: C
    ): F[TypedExpr[B]]
    def global(
        pack: PackageName,
        name: Identifier,
        tpe: Type,
        tag: A,
        ctx: C
    ): F[TypedExpr[B]]
    def literal(
        lit: Lit,
        tpe: Type,
        tag: A,
        ctx: C
    ): F[TypedExpr[B]]
    def generic(
        quant: Quantification,
        exprType: Type,
        ctx: C,
        inF: F[TypedExpr[B]]
    ): F[TypedExpr[B]]
    def annotation(
        coerce: Type,
        qev: SubtypeEvidence,
        ctx: C,
        termF: F[TypedExpr[B]]
    ): F[TypedExpr[B]]
    def annotatedLambda(
        args: NonEmptyList[(Bindable, Type)],
        tag: A,
        lamType: Type,
        ctx: C,
        resF: F[TypedExpr[B]]
    ): F[TypedExpr[B]]
    def app(
        result: Type,
        tag: A,
        ctx: C,
        fnF: F[TypedExpr[B]],
        argsF: F[NonEmptyList[TypedExpr[B]]]
    ): F[TypedExpr[B]]
    def let(
        arg: Bindable,
        rec: RecursionKind,
        tag: A,
        ctx: C,
        rhsF: F[TypedExpr[B]],
        inF: F[TypedExpr[B]]
    ): F[TypedExpr[B]]
    def loop(
        args: NonEmptyList[Bindable],
        tag: A,
        ctx: C,
        argsF: F[NonEmptyList[TypedExpr[B]]],
        bodyF: F[TypedExpr[B]]
    ): F[TypedExpr[B]]
    def recur(
        result: Type,
        tag: A,
        ctx: C,
        argsF: F[NonEmptyList[TypedExpr[B]]]
    ): F[TypedExpr[B]]
    def matchBranch(
        pattern: BranchPattern,
        patternRegion: Region,
        ctx: C,
        guard: GuardF[F, B],
        exprF: F[TypedExpr[B]]
    ): F[Branch[B]]
    def mtch(
        tag: A,
        matchKind: MatchKind,
        ctx: C,
        argF: F[TypedExpr[B]],
        branchesF: F[NonEmptyList[Branch[B]]]
    ): F[TypedExpr[B]]
  }

  private def stackTraverseExpr[F[_]: Applicative, A, B, C](
      root: TypedExpr[A],
      rootCtx: C,
      handler: StackTraverseHandler[F, A, B, C]
  ): F[TypedExpr[B]] = {
    sealed trait Work
    case class Visit(expr: TypedExpr[A], ctx: C) extends Work
    case class RebuildGeneric(
        quant: Quantification,
        exprType: Type,
        ctx: C
    ) extends Work
    case class RebuildAnnotation(
        coerce: Type,
        qev: SubtypeEvidence,
        ctx: C
    ) extends Work
    case class RebuildAnnotatedLambda(
        args: NonEmptyList[(Bindable, Type)],
        tag: A,
        lamType: Type,
        ctx: C
    ) extends Work
    case class RebuildApp(result: Type, tag: A, argCount: Int, ctx: C)
        extends Work
    case class RebuildLet(
        arg: Bindable,
        rec: RecursionKind,
        tag: A,
        ctx: C
    ) extends Work
    case class RebuildLoop(
        args: NonEmptyList[Bindable],
        tag: A,
        ctx: C
    ) extends Work
    case class RebuildRecur(result: Type, tag: A, argCount: Int, ctx: C)
        extends Work
    // the original branches give the patterns and the guard shapes
    case class RebuildMatch(
        branches: NonEmptyList[Branch[A]],
        tag: A,
        matchKind: MatchKind,
        ctx: C
    ) extends Work

    var work: List[Work] = Visit(root, rootCtx) :: Nil
    var built: List[F[TypedExpr[B]]] = Nil

    def pushBuilt(expr: F[TypedExpr[B]]): Unit =
      built = expr :: built

    def popBuilt(): F[TypedExpr[B]] = {
      val h = built.head
      built = built.tail
      h
    }

    def popListReverse(cnt: Int): List[F[TypedExpr[B]]] = {
      var lst: List[F[TypedExpr[B]]] = Nil
      var idx = 0
      while (idx < cnt) {
        lst = popBuilt() :: lst
        idx = idx + 1
      }
      lst
    }

    while (work.nonEmpty) {
      work.head match {
        case Visit(expr, ctx) =>
          work = work.tail
          expr match {
            case gen @ Generic(quant, in) =>
              val childCtx = handler.childContextForGeneric(quant, ctx)
              work = Visit(in, childCtx) :: RebuildGeneric(
                quant,
                gen.getType,
                ctx
              ) :: work
            case Annotation(term, coerce, qev) =>
              work =
                Visit(term, ctx) :: RebuildAnnotation(coerce, qev, ctx) :: work
            case lam @ AnnotatedLambda(args, res, tag) =>
              work = Visit(res, ctx) :: RebuildAnnotatedLambda(
                args,
                tag,
                lam.getType,
                ctx
              ) :: work
            case Local(v, tpe, tag) =>
              pushBuilt(handler.local(v, tpe, tag, ctx))
            case Global(pack, v, tpe, tag) =>
              pushBuilt(handler.global(pack, v, tpe, tag, ctx))
            case App(fnExpr, args, tpe, tag) =>
              work = RebuildApp(tpe, tag, args.length, ctx) :: work
              val revArgs = args.toList.reverseIterator
              while (revArgs.hasNext) {
                work = Visit(revArgs.next(), ctx) :: work
              }
              work = Visit(fnExpr, ctx) :: work
            case Let(arg, rhs, in, rec, tag) =>
              work = RebuildLet(arg, rec, tag, ctx) :: work
              work = Visit(in, ctx) :: work
              work = Visit(rhs, ctx) :: work
            case Loop(args, body, tag) =>
              work = RebuildLoop(args.map(_._1), tag, ctx) :: work
              work = Visit(body, ctx) :: work
              val revArgs = args.toList.reverseIterator
              while (revArgs.hasNext) {
                val (_, argExpr) = revArgs.next()
                work = Visit(argExpr, ctx) :: work
              }
            case Recur(args, tpe, tag) =>
              work = RebuildRecur(tpe, tag, args.length, ctx) :: work
              val revArgs = args.toList.reverseIterator
              while (revArgs.hasNext) {
                work = Visit(revArgs.next(), ctx) :: work
              }
            case Literal(lit, tpe, tag) =>
              pushBuilt(handler.literal(lit, tpe, tag, ctx))
            case m @ Match(arg, branches, tag) =>
              work = RebuildMatch(branches, tag, m.matchKind, ctx) :: work
              val revBranches = branches.toList.reverseIterator
              while (revBranches.hasNext) {
                val branch = revBranches.next()
                work = Visit(branch.expr, ctx) :: work
                work = branch.foldGuardExprReverse(work) { (stack, guard) =>
                  Visit(guard, ctx) :: stack
                }
              }
              work = Visit(arg, ctx) :: work
          }
        case RebuildGeneric(quant, exprType, ctx) =>
          work = work.tail
          val inF = popBuilt()
          pushBuilt(handler.generic(quant, exprType, ctx, inF))
        case RebuildAnnotation(coerce, qev, ctx) =>
          work = work.tail
          val termF = popBuilt()
          pushBuilt(handler.annotation(coerce, qev, ctx, termF))
        case RebuildAnnotatedLambda(args, tag, lamType, ctx) =>
          work = work.tail
          val resF = popBuilt()
          pushBuilt(handler.annotatedLambda(args, tag, lamType, ctx, resF))
        case RebuildApp(result, tag, argCount, ctx) =>
          work = work.tail
          val argsF =
            popListReverse(argCount).sequence.map(args =>
              NonEmptyList.fromListUnsafe(args)
            )
          val fnF = popBuilt()
          pushBuilt(handler.app(result, tag, ctx, fnF, argsF))
        case RebuildLet(arg, rec, tag, ctx) =>
          work = work.tail
          val inF = popBuilt()
          val rhsF = popBuilt()
          pushBuilt(handler.let(arg, rec, tag, ctx, rhsF, inF))
        case RebuildLoop(args, tag, ctx) =>
          work = work.tail
          val bodyF = popBuilt()
          val argsF =
            popListReverse(args.length).sequence.map(argExprs =>
              NonEmptyList.fromListUnsafe(argExprs)
            )
          pushBuilt(handler.loop(args, tag, ctx, argsF, bodyF))
        case RebuildRecur(result, tag, argCount, ctx) =>
          work = work.tail
          val argsF =
            popListReverse(argCount).sequence.map(args =>
              NonEmptyList.fromListUnsafe(args)
            )
          pushBuilt(handler.recur(result, tag, ctx, argsF))
        case RebuildMatch(branches, tag, matchKind, ctx) =>
          work = work.tail
          val branchFsRev = List.newBuilder[F[Branch[B]]]
          val revBranches = branches.toList.reverseIterator
          while (revBranches.hasNext) {
            val branch = revBranches.next()
            val exprF = popBuilt()
            val guardF: GuardF[F, B] = branch.guardNode match {
              case None               => GuardF.NoGuard()
              case Some(BoolGuard(_)) => GuardF.Bool(popBuilt())
              case Some(guard @ MatchGuard(_, pattern, innerGuard)) =>
                val innerF = innerGuard.map(_ => popBuilt())
                val argF = popBuilt()
                GuardF.Mtch(argF, pattern, innerF, guard.patternRegion)
            }
            branchFsRev +=
              handler.matchBranch(
                branch.pattern,
                branch.patternRegion,
                ctx,
                guardF,
                exprF
              )
          }
          val argF = popBuilt()
          val branchesF =
            branchFsRev
              .result()
              .reverse
              .sequence
              .map(bs => NonEmptyList.fromListUnsafe(bs))
          pushBuilt(handler.mtch(tag, matchKind, ctx, argF, branchesF))
      }
    }

    popBuilt()
  }

  implicit class InvariantTypedExpr[A](val self: TypedExpr[A]) extends AnyVal {
    private inline def foreach[X](iter: Iterator[X])(
        inline fn: X => Unit
    ): Unit =
      while (iter.hasNext) fn(iter.next())

    // Iterate exactly the same type occurrences as traverseType would, while
    // honoring Generic shadowing, but avoid Writer/traverse allocation.
    private inline def foreachTraversedType(inline fn: Type => Unit): Unit = {
      def visitType(t: Type, shadowed: Set[Type.Var.Bound]): Unit =
        t match {
          case Type.TyVar(v: Type.Var.Bound) if shadowed(v) => ()
          case other                                        => fn(other)
        }

      def visitPattern[N](
          pat: Pattern[N, Type],
          shadowed: Set[Type.Var.Bound]
      ): Unit = {
        @annotation.tailrec
        def loop(todo: List[Pattern[N, Type]]): Unit =
          todo match {
            case Nil => ()
            case (Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
                Pattern.StrPat(_)) :: tail =>
              loop(tail)
            case Pattern.Named(_, p) :: tail =>
              loop(p :: tail)
            case Pattern.ListPat(items) :: tail =>
              val next = items.collect { case Pattern.ListPart.Item(p) => p }
              loop(next ::: tail)
            case Pattern.Annotation(p, tpe) :: tail =>
              visitType(tpe, shadowed)
              loop(p :: tail)
            case Pattern.PositionalStruct(_, params) :: tail =>
              loop(params ::: tail)
            case Pattern.Union(h, t) :: tail =>
              loop(h :: t.toList ::: tail)
          }

        loop(pat :: Nil)
      }

      def visitEvidenceTypes(
          ev: SubtypeEvidence,
          shadowed: Set[Type.Var.Bound]
      ): Unit =
        foreach(ev.proofOption.iterator.flatMap(SubtypeProof.witnesses(_))) {
          case (tpe, scope) =>
            visitType(tpe, shadowed ++ scope)
        }

      // Certificates can put an Annotation between every two Apps. Use an
      // explicit stack so mixed trees have the same bound as a plain spine.
      type Frame = (TypedExpr[A], Set[Type.Var.Bound])
      var todo: List[Frame] = (self, Set.empty[Type.Var.Bound]) :: Nil
      while (todo.nonEmpty) {
        val (te, shadowed) = todo.head
        todo = todo.tail
        def push(child: TypedExpr[A]): Unit = todo = (child, shadowed) :: todo
        te match {
          case gen @ Generic(quant, expr) =>
            val params = quant.vars
            foreach(params.iterator) { case (b, _) =>
              visitType(Type.TyVar(b), shadowed)
            }
            visitType(gen.getType, shadowed)
            todo = (expr, shadowed ++ params.iterator.map(_._1)) :: todo
          case Annotation(of, tpe, qev) =>
            visitType(tpe, shadowed)
            visitEvidenceTypes(qev, shadowed)
            push(of)
          case lam @ AnnotatedLambda(args, res, _) =>
            foreach(args.iterator) { case (_, t) => visitType(t, shadowed) }
            visitType(lam.getType, shadowed)
            push(res)
          case Local(_, tpe, _)     => visitType(tpe, shadowed)
          case Global(_, _, tpe, _) => visitType(tpe, shadowed)
          case Literal(_, tpe, _)   => visitType(tpe, shadowed)
          case App(f, args, tpe, _) =>
            visitType(tpe, shadowed)
            foreach(args.iterator)(push)
            push(f)
          case Let(_, rhs, body, _, _) =>
            push(body)
            push(rhs)
          case Loop(args, body, _) =>
            push(body)
            foreach(args.iterator) { case (_, init) => push(init) }
          case Recur(args, tpe, _) =>
            visitType(tpe, shadowed)
            foreach(args.iterator)(push)
          case Match(expr, branches, _) =>
            foreach(branches.iterator) { branch =>
              visitPattern(branch.pattern, shadowed)
              foreach(branch.guardPattern.iterator)(visitPattern(_, shadowed))
              push(branch.expr)
              foreach(branch.guardExprIterator)(push)
            }
            push(expr)
        }
      }
    }

    /** Visit the types traverseType visits, though not in the same order,
      * without rebuilding the expression.
      */
    def foreachType(fn: Type => Unit): Unit =
      foreachTraversedType(fn(_))

    def allTypes: SortedSet[Type] = {
      val acc = scala.collection.mutable.HashSet.empty[Type]
      foreachTraversedType { t =>
        acc.add(t): Unit
      }
      SortedSet.from(acc)
    }

    def allBound: SortedSet[Type.Var.Bound] = {
      val tpes = allTypes.toList
      // We need both:
      // - freeBoundTyVars: bound vars referenced free in these types
      // - tyVarBinders: bound vars introduced as forall/exists binders
      // allBound is used as an avoid-set, so include both references and binders.
      val free = Type.freeBoundTyVars(tpes).toSet
      SortedSet.from(Type.tyVarBinders(tpes) ++ free)
    }

    def freeTyVars: List[Type.Var] = {
      val acc = scala.collection.mutable.HashSet.empty[Type.Var]
      val boundCount =
        scala.collection.mutable.HashMap.empty[Type.Var.Bound, Int]

      inline def isBound(v: Type.Var.Bound): Boolean =
        boundCount.get(v) match {
          case Some(c) => c > 0
          case None    => false
        }

      def bind(v: Type.Var.Bound): Unit =
        boundCount.updateWith(v) {
          case Some(c) => Some(c + 1)
          case None    => Some(1)
        }: Unit

      inline def unbind(v: Type.Var.Bound): Unit =
        boundCount.updateWith(v) {
          case Some(1) => None
          case Some(c) => Some(c - 1)
          case None    => None
        }: Unit

      inline def record(v: Type.Var): Unit =
        v match {
          case b: Type.Var.Bound =>
            if (!isBound(b)) acc.add(b): Unit
          case sk: Type.Var.Skolem =>
            acc.add(sk): Unit
        }

      def addType(t: Type): Unit =
        Type.foreachFreeTyVar(t)(record(_))

      def addPatternTypes[N](pat: Pattern[N, Type]): Unit = {
        @annotation.tailrec
        def loop(todo: List[Pattern[N, Type]]): Unit =
          todo match {
            case Nil => ()
            case (Pattern.WildCard | Pattern.Literal(_) | Pattern.Var(_) |
                Pattern.StrPat(_)) :: tail =>
              loop(tail)
            case Pattern.Named(_, p) :: tail =>
              loop(p :: tail)
            case Pattern.ListPat(items) :: tail =>
              val next = items.collect { case Pattern.ListPart.Item(p) => p }
              loop(next ::: tail)
            case Pattern.Annotation(p, tpe) :: tail =>
              tpe match {
                case Type.TyVar(v) => record(v)
                case _             => ()
              }
              loop(p :: tail)
            case Pattern.PositionalStruct(_, params) :: tail =>
              loop(params ::: tail)
            case Pattern.Union(h, t) :: tail =>
              loop(h :: t.toList ::: tail)
          }

        loop(pat :: Nil)
      }

      def addEvidenceTypes(ev: SubtypeEvidence): Unit =
        foreach(ev.proofOption.iterator.flatMap(SubtypeProof.witnesses(_))) {
          case (tpe, scope) =>
            foreach(scope.iterator)(bind(_))
            addType(tpe)
            foreach(scope.iterator)(unbind(_))
        }

      def loopExpr(te: TypedExpr[A]): Unit =
        te match {
          case Generic(quant, expr) =>
            foreach(quant.vars.iterator) { case (b, _) =>
              bind(b)
            }
            loopExpr(expr)
            foreach(quant.vars.iterator) { case (b, _) =>
              unbind(b)
            }
          case Annotation(of, tpe, qev) =>
            loopExpr(of)
            addType(tpe)
            addEvidenceTypes(qev)
          case AnnotatedLambda(args, res, _) =>
            foreach(args.iterator) { case (_, t) =>
              addType(t)
            }
            loopExpr(res)
          case Local(_, tpe, _) =>
            addType(tpe)
          case Global(_, _, tpe, _) =>
            // this shouldn't happen but does in generated tests
            addType(tpe)
          case app @ App(f, args, tpe, _) =>
            flattenApp2(app) match {
              case Some((steps, last)) =>
                foreach(steps.iterator) { step =>
                  loopExpr(step.fn)
                  loopExpr(step.arg)
                }
                loopExpr(last)
                foreach(steps.iterator)(step => addType(step.result))
              case None =>
                loopExpr(f)
                foreach(args.iterator)(loopExpr(_))
                addType(tpe)
            }
          case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
            val (lets, tail) = flattenLets(let)
            val it = lets.iterator
            while (it.hasNext) {
              val (_, rhs, _) = it.next()
              loopExpr(rhs)
            }
            loopExpr(tail)
          case Let(_, exp, in, _, _) =>
            loopExpr(exp)
            loopExpr(in)
          case Loop(args, body, _) =>
            loopExpr(body)
            foreach(args.iterator) { case (_, expr) =>
              loopExpr(expr)
            }
          case Recur(args, tpe, _) =>
            foreach(args.iterator)(loopExpr(_))
            addType(tpe)
          case Literal(_, tpe, _) =>
            // this shouldn't happen but does in generated tests
            addType(tpe)
          case Match(expr, branches, _) =>
            // all branches have the same type:
            loopExpr(expr)
            foreach(branches.iterator) { branch =>
              addPatternTypes(branch.pattern)
              foreach(branch.guardPattern.iterator)(addPatternTypes(_))
              foreach(branch.guardExprIterator)(loopExpr(_))
              loopExpr(branch.expr)
            }
        }

      loopExpr(self)
      acc.toList.sorted
    }

    /** Traverse all the *non-shadowed* types inside the TypedExpr
      */
    def traverseType[F[_]: Applicative](
        fn: Type => F[Type]
    ): F[TypedExpr[A]] = {
      val app = Applicative[F]

      def applyFn(t: Type, shadowed: Set[Type.Var.Bound]): F[Type] =
        t match {
          case tvar @ Type.TyVar(v: Type.Var.Bound) if shadowed(v) =>
            app.pure(tvar)
          case notShadowed =>
            fn(notShadowed)
        }
      val handler =
        new StackTraverseHandler[F, A, A, Set[Type.Var.Bound]] {
          def childContextForGeneric(
              quant: Quantification,
              ctx: Set[Type.Var.Bound]
          ): Set[Type.Var.Bound] =
            ctx ++ quant.vars.iterator.map(_._1)

          def local(
              name: Bindable,
              tpe: Type,
              tag: A,
              ctx: Set[Type.Var.Bound]
          ): F[TypedExpr[A]] =
            applyFn(tpe, ctx).map(Local(name, _, tag))

          def global(
              pack: PackageName,
              name: Identifier,
              tpe: Type,
              tag: A,
              ctx: Set[Type.Var.Bound]
          ): F[TypedExpr[A]] =
            applyFn(tpe, ctx).map(Global(pack, name, _, tag))

          def literal(
              lit: Lit,
              tpe: Type,
              tag: A,
              ctx: Set[Type.Var.Bound]
          ): F[TypedExpr[A]] =
            applyFn(tpe, ctx).map(Literal(lit, _, tag))

          def generic(
              quant: Quantification,
              exprType: Type,
              ctx: Set[Type.Var.Bound],
              inF: F[TypedExpr[A]]
          ): F[TypedExpr[A]] = {
            val paramsF = quant.vars.traverse_ { case (b, _) =>
              applyFn(Type.TyVar(b), ctx)
            }
            (paramsF *> applyFn(exprType, ctx) *> inF).map(Generic(quant, _))
          }

          def annotation(
              coerce: Type,
              qev: SubtypeEvidence,
              ctx: Set[Type.Var.Bound],
              termF: F[TypedExpr[A]]
          ): F[TypedExpr[A]] = {
            val qevF = qev.traverseProof(
              SubtypeProof.traverseWitnesses(_)((t, scope) =>
                applyFn(t, ctx ++ scope)
              )
            )
            (termF, applyFn(coerce, ctx), qevF).mapN(Annotation(_, _, _))
          }

          def annotatedLambda(
              args: NonEmptyList[(Bindable, Type)],
              tag: A,
              lamType: Type,
              ctx: Set[Type.Var.Bound],
              resF: F[TypedExpr[A]]
          ): F[TypedExpr[A]] = {
            val argsF = args.traverse { case (n, t) =>
              applyFn(t, ctx).map(n -> _)
            }
            applyFn(lamType, ctx) *> (argsF, resF).mapN(
              AnnotatedLambda(_, _, tag)
            )
          }

          def app(
              result: Type,
              tag: A,
              ctx: Set[Type.Var.Bound],
              fnF: F[TypedExpr[A]],
              argsF: F[NonEmptyList[TypedExpr[A]]]
          ): F[TypedExpr[A]] =
            (fnF, argsF, applyFn(result, ctx)).mapN(App(_, _, _, tag))

          def let(
              arg: Bindable,
              rec: RecursionKind,
              tag: A,
              ctx: Set[Type.Var.Bound],
              rhsF: F[TypedExpr[A]],
              inF: F[TypedExpr[A]]
          ): F[TypedExpr[A]] =
            (rhsF, inF).mapN(Let(arg, _, _, rec, tag))

          def loop(
              args: NonEmptyList[Bindable],
              tag: A,
              ctx: Set[Type.Var.Bound],
              argsF: F[NonEmptyList[TypedExpr[A]]],
              bodyF: F[TypedExpr[A]]
          ): F[TypedExpr[A]] =
            (argsF.map(argExprs => args.zip(argExprs)), bodyF).mapN(
              Loop(_, _, tag)
            )

          def recur(
              result: Type,
              tag: A,
              ctx: Set[Type.Var.Bound],
              argsF: F[NonEmptyList[TypedExpr[A]]]
          ): F[TypedExpr[A]] =
            (argsF, applyFn(result, ctx)).mapN(Recur(_, _, tag))

          def matchBranch(
              pattern: BranchPattern,
              patternRegion: Region,
              ctx: Set[Type.Var.Bound],
              guard: GuardF[F, A],
              exprF: F[TypedExpr[A]]
          ): F[Branch[A]] = {
            def traversePat(p: BranchPattern) =
              p.traverseType[F, Type](applyFn(_, ctx))
            val patternF = traversePat(pattern)
            val guardNodeF: F[Option[BranchGuard[A]]] =
              guard match {
                case GuardF.Mtch(argF, guardPattern, innerF, guardRegion) =>
                  (
                    traversePat(guardPattern),
                    argF,
                    innerF.sequence
                  ).mapN { (guardPattern1, argExpr, inner) =>
                    Some(
                      MatchGuard(argExpr, guardPattern1, inner)(using
                        guardRegion
                      )
                    )
                  }
                case GuardF.Bool(guardF) =>
                  guardF.map(guardExpr => Some(BoolGuard(guardExpr)))
                case GuardF.NoGuard() =>
                  summon[Applicative[F]].pure(None)
              }
            (patternF, guardNodeF, exprF).mapN((pat, guard, expr) =>
              Branch.fromGuardNode(pat, guard, expr)(using patternRegion)
            )
          }

          def mtch(
              tag: A,
              matchKind: MatchKind,
              ctx: Set[Type.Var.Bound],
              argF: F[TypedExpr[A]],
              branchesF: F[NonEmptyList[Branch[A]]]
          ): F[TypedExpr[A]] =
            (argF, branchesF).mapN(Match(matchKind, _, _, tag))
        }

      stackTraverseExpr(self, Set.empty[Type.Var.Bound], handler)
    }

    /** This applies fn on all the contained types, replaces the elements, then
      * calls on the resulting. This is "bottom up"
      */
    def traverseUp[F[_]: Monad](
        fn: TypedExpr[A] => F[TypedExpr[A]]
    ): F[TypedExpr[A]] = {
      val mon = Monad[F]
      val handler = new StackTraverseHandler[F, A, A, Unit] {
        def childContextForGeneric(quant: Quantification, ctx: Unit): Unit = ()

        def local(
            name: Bindable,
            tpe: Type,
            tag: A,
            ctx: Unit
        ): F[TypedExpr[A]] =
          fn(Local(name, tpe, tag))

        def global(
            pack: PackageName,
            name: Identifier,
            tpe: Type,
            tag: A,
            ctx: Unit
        ): F[TypedExpr[A]] =
          fn(Global(pack, name, tpe, tag))

        def literal(
            lit: Lit,
            tpe: Type,
            tag: A,
            ctx: Unit
        ): F[TypedExpr[A]] =
          fn(Literal(lit, tpe, tag))

        def generic(
            quant: Quantification,
            exprType: Type,
            ctx: Unit,
            inF: F[TypedExpr[A]]
        ): F[TypedExpr[A]] =
          inF.map(Generic(quant, _)).flatMap(fn)

        def annotation(
            coerce: Type,
            qev: SubtypeEvidence,
            ctx: Unit,
            termF: F[TypedExpr[A]]
        ): F[TypedExpr[A]] =
          termF.map(Annotation(_, coerce, qev)).flatMap(fn)

        def annotatedLambda(
            args: NonEmptyList[(Bindable, Type)],
            tag: A,
            lamType: Type,
            ctx: Unit,
            resF: F[TypedExpr[A]]
        ): F[TypedExpr[A]] =
          resF.map(AnnotatedLambda(args, _, tag)).flatMap(fn)

        def app(
            result: Type,
            tag: A,
            ctx: Unit,
            fnF: F[TypedExpr[A]],
            argsF: F[NonEmptyList[TypedExpr[A]]]
        ): F[TypedExpr[A]] =
          mon
            .map2(fnF, argsF)((fn1, args1) => App(fn1, args1, result, tag))
            .flatMap(fn)

        def let(
            arg: Bindable,
            rec: RecursionKind,
            tag: A,
            ctx: Unit,
            rhsF: F[TypedExpr[A]],
            inF: F[TypedExpr[A]]
        ): F[TypedExpr[A]] =
          mon
            .map2(rhsF, inF)((rhs1, in1) => Let(arg, rhs1, in1, rec, tag))
            .flatMap(fn)

        def loop(
            args: NonEmptyList[Bindable],
            tag: A,
            ctx: Unit,
            argsF: F[NonEmptyList[TypedExpr[A]]],
            bodyF: F[TypedExpr[A]]
        ): F[TypedExpr[A]] =
          mon
            .map2(argsF.map(argExprs => args.zip(argExprs)), bodyF) {
              (args1, body1) =>
                Loop(args1, body1, tag)
            }
            .flatMap(fn)

        def recur(
            result: Type,
            tag: A,
            ctx: Unit,
            argsF: F[NonEmptyList[TypedExpr[A]]]
        ): F[TypedExpr[A]] =
          argsF.map(Recur(_, result, tag)).flatMap(fn)

        def matchBranch(
            pattern: BranchPattern,
            patternRegion: Region,
            ctx: Unit,
            guard: GuardF[F, A],
            exprF: F[TypedExpr[A]]
        ): F[Branch[A]] =
          GuardF.branch(pattern, patternRegion, guard, exprF)

        def mtch(
            tag: A,
            matchKind: MatchKind,
            ctx: Unit,
            argF: F[TypedExpr[A]],
            branchesF: F[NonEmptyList[Branch[A]]]
        ): F[TypedExpr[A]] =
          mon
            .map2(argF, branchesF)((arg1, branches1) =>
              Match(matchKind, arg1, branches1, tag)
            )
            .flatMap(fn)
      }

      stackTraverseExpr(self, (), handler)
    }

    /** Here are all the global names inside this expression
      */
    def globals: Set[(PackageName, Identifier)] =
      TypedExpr.collectGlobalRefs(self, forCodegen = false)
  }

  def zonkMeta[F[_]: Applicative, A](te: TypedExpr[A])(
      fn: Type.Meta => F[Option[Type.Tau]]
  ): F[TypedExpr[A]] =
    te.traverseType(Type.zonkMeta[F](_)(fn))

  /** quantify every meta variable that is not escaped into the outer
    * environment.
    *
    * TODO: This can probably be optimized. I think it is currently quadradic in
    * depth of the TypedExpr
    */
  def quantify[F[_]: Monad, A](
      env: Map[(Option[PackageName], Identifier), Type],
      rho: TypedExpr[A],
      readFn: Type.Meta => F[Option[Type.Tau]],
      writeFn: (Type.Meta, Type.Tau) => F[Unit]
  ): F[TypedExpr[A]] = {

    val zFn = Type.zonk(SortedSet.empty, readFn, writeFn)
    val mon = Monad[F]
    // we need to zonk before so any known metas are removed
    // some of the meta-variables may point to the same values
    def getMetaTyVars(tpes: List[Type]): F[SortedSet[Type.Meta]] =
      tpes.traverse(Type.zonkMeta[F](_)(zFn)).map { zonked =>
        Type.metaTvs(zonked)
      }

    def quantify0(
        metaList: List[Type.Meta],
        rho: TypedExpr[A]
    ): F[TypedExpr[A]] =
      NonEmptyList.fromList(metaList) match {
        case None        => mon.pure(rho)
        case Some(metas) =>
          val used: Set[Type.Var.Bound] = rho.allBound
          val aligned = Type.alignBinders(metas, used)
          val bound = aligned.traverse { case (m, n) =>
            writeFn(m, Type.Tau.tauVar(n)).as(((n, m.kind), m.existential))
          }
          // we only need to zonk after doing a write:
          // it isnot clear that zonkMeta correctly here because the existentials
          // here have been realized to Type.Var now, and and meta pointing at them should
          // become visible (no longer hidden)
          val zFn = Type.zonk(
            metas.iterator.filter(_.existential).to(SortedSet),
            readFn,
            writeFn
          )
          mon.map2(bound, zonkMeta[F, A](rho)(zFn)) { (typeArgs, r) =>
            val forAlls = typeArgs.collect { case (nk, false) => nk }
            val exists = typeArgs.collect { case (nk, true) => nk }
            quantVars(forallList = forAlls, existList = exists, r)
          }
      }

    def quantifyMetas(
        envList: => List[Type],
        metas: SortedSet[Type.Meta],
        te: TypedExpr[A]
    ): F[TypedExpr[A]] =
      if (metas.isEmpty) mon.pure(te)
      else {
        for {
          envTypeVars <- getMetaTyVars(envList)
          localMetas = metas.diff(envTypeVars)
          q <- quantify0(localMetas.toList, te)
        } yield q
      }

    def quantifyFree(env: Set[Type], te: TypedExpr[A]): F[TypedExpr[A]] = {
      inline def foreach[B](iter: Iterator[B])(inline fn: B => Unit): Unit =
        while (iter.hasNext) fn(iter.next())

      // this is lazy because we only evaluate it if there is an existential skolem
      lazy val envList = env.toList
      lazy val envExistSkols = {
        val set = scala.collection.mutable.HashSet.empty[Type.Var.Skolem]
        foreach(Type.freeTyVars(envList).iterator) {
          case ex @ Skolem(_, _, true, _) =>
            set.add(ex): Unit
          case _ =>
            ()
        }
        set
      }

      val tyVars = te.freeTyVars
      val teSkolBuilder = List.newBuilder[Type.Var.Skolem]
      val used = scala.collection.mutable.HashSet.empty[Type.Var.Bound]

      foreach(tyVars.iterator) {
        case b @ Type.Var.Bound(_) =>
          used.add(b): Unit
        case ex @ Skolem(_, _, true, _) if !envExistSkols.contains(ex) =>
          teSkolBuilder += ex
        case _ =>
          ()
      }

      val te1 = NonEmptyList.fromList(teSkolBuilder.result()) match {
        case None      => te
        case Some(nel) =>
          // A name a binder inside te has would capture the skolem there.
          // substituteTypeVar renames such a binder, but naming the skolem
          // apart from every binder keeps the tree's binders as they are.
          val inner = te.allBound
          val names = Type.alignBinders(nel, b => used.contains(b) || inner(b))
          val aligned = Map.newBuilder[Type.Var, Type]
          foreach(names.iterator) { case (v, b) =>
            aligned += ((v, Type.TyVar(b)))
          }
          val exists = List.newBuilder[(Type.Var.Bound, Kind)]
          foreach(names.iterator) { case (sk, b) =>
            exists += ((b, sk.kind))
          }

          quantVars(
            Nil,
            exists.result(),
            substituteTypeVar(te, aligned.result())
          )
      }

      getMetaTyVars(te1.allTypes.toList)
        .flatMap(quantifyMetas(envList, _, te1))
    }

    /*
     * By only quantifying the outside
     * the inside may still have some metas that don't
     * make it all the way out.
     *
     * This algorithm isn't great. It is quadratic in depth
     * because we have to do work linear in depth at each
     * level.
     */
    def deepQuantify(env: Set[Type], te: TypedExpr[A]): F[TypedExpr[A]] =
      quantifyFree(env, te).flatMap {
        case Generic(quant, in) =>
          deepQuantify(env + te.getType, in).map(Generic(quant, _))
        case Annotation(term, coerce, qev) =>
          // the proof is about the type the term has now, so a meta in
          // that type can't get a binder between the term and its proof
          deepQuantify(env + coerce + term.getType, term).map { t1 =>
            // This is `==` and not `sameAs` on purpose. `sameAs` holds
            // for `forall a, b. (a, b)` and `forall b, a. (a, b)`, which
            // are one type. But a proof above this node lists its witnesses
            // by position, in the binder order of `coerce` as written, and
            // would give them to the wrong binders of `t1.getType`. So the
            // annotation is dropped only where the two are written the
            // same, and is otherwise kept for the order it restates.
            if (t1.getType == coerce) t1 else Annotation(t1, coerce, qev)
          }
        case AnnotatedLambda(args, expr, tag) =>
          val env1 = env ++ args.iterator.map(_._2)
          deepQuantify(env1 + te.getType, expr)
            .map { e1 =>
              lambda(args, e1, tag)
            }
        case Let(arg, expr, in, rec, tag) =>
          // this introduces something into the env
          val inEnv = env + expr.getType
          val exprEnv = if (rec.isRecursive) inEnv else env
          mon.map2(
            deepQuantify(exprEnv + te.getType, expr),
            deepQuantify(inEnv + te.getType, in)
          ) { (e1, i1) =>
            Let(arg, e1, i1, rec, tag)
          }
        case app @ App(fn, args, tpe, tag) =>
          val env1 = env + te.getType
          flattenApp2(app) match {
            case Some((steps, last)) =>
              var acc: F[TypedExpr[A]] = deepQuantify(env1, last)
              val rev = steps.toList.reverseIterator
              while (rev.hasNext) {
                val step = rev.next()
                val fnF = deepQuantify(env1, step.fn)
                val argF = deepQuantify(env1, step.arg)
                acc = mon.map2(
                  fnF,
                  mon.map2(argF, acc)((arg1, rhs1) =>
                    NonEmptyList.of(arg1, rhs1)
                  )
                )((fn1, args1) => App(fn1, args1, step.result, step.tag))
              }
              acc
            case None =>
              mon.map2(
                deepQuantify(env1, fn),
                args.traverse(deepQuantify(env1, _))
              ) { (f1, a1) =>
                App(f1, a1, tpe, tag)
              }
          }
        case Loop(args, body, tag) =>
          val env1 = env + te.getType
          val bodyEnv = env1 ++ args.iterator.map(_._2.getType)
          mon.map2(
            args.traverse { case (n, expr) =>
              deepQuantify(env1, expr).map((n, _))
            },
            deepQuantify(bodyEnv, body)
          ) { (args1, body1) =>
            Loop(args1, body1, tag)
          }
        case Recur(args, tpe, tag) =>
          val env1 = env + te.getType
          args.traverse(deepQuantify(env1, _)).map(Recur(_, tpe, tag))
        case m @ Match(arg, branches, tag) =>
          /*
           * We consider the free metas of
           * arg and inside the branches
           * together. for instance,
           * matching (x: forall a. Option[a])
           *
           * match x:
           *   None: 0
           *   Some(y): 1
           *
           * would give:
           * (generic [a]
           *   (match (var x Option[a])
           *     [[None, (lit 0 Int)],
           *     [[Some(x: a), (lit 1 Int)]]))
           *
           * which has a type forall a. Int which is the same
           * as Int
           */
          val allMatchMetas: F[SortedSet[Type.Meta]] =
            getMetaTyVars(arg.getType :: branches.foldMap { branch =>
              branch.foldGuardExpr(allBranchPatternTypes(branch).toSet) {
                case (acc, guardExpr) => acc ++ guardExpr.allTypes
              }
            }.toList)

          val env1 = env + te.getType
          def handleBranch(br: Branch[A]): F[Branch[A]] = {
            val outerBranchEnv = env1 ++ patternEnvTypes(br.pattern)
            val innerBranchEnv =
              br.guardPattern match {
                case Some(pattern) => outerBranchEnv ++ patternEnvTypes(pattern)
                case None          => outerBranchEnv
              }
            mon.map2(
              br.traverseGuardNodeExprScoped(
                deepQuantify(outerBranchEnv, _),
                deepQuantify(innerBranchEnv, _)
              ),
              deepQuantify(innerBranchEnv, br.expr)
            ) { (guard, expr) =>
              br.copyNode(br.pattern, guard, expr)(using br.patternRegion)
            }
          }

          val noArg = for {
            br1 <- branches.traverse(handleBranch(_))
            ms <- allMatchMetas
            quant <- quantifyMetas(
              env1.toList,
              ms,
              Match(m.matchKind, arg, br1, tag)
            )
          } yield quant

          def finish(te: TypedExpr[A]): F[TypedExpr[A]] =
            te match {
              case m1 @ Match(arg, branches, tag) =>
                // we still need to recurse on arg
                deepQuantify(env1, arg).map(
                  Match(m1.matchKind, _, branches, tag)
                )
              case Generic(quants, expr) =>
                finish(expr).map(
                  quantVars(quants.forallList, quants.existList, _)
                )
              // $COVERAGE-OFF$
              case unreach =>
                sys.error(
                  s"Match quantification yielded neither Generic nor Match: $unreach"
                )
              // $COVERAGE-ON$
            }

          noArg.flatMap(finish)

        case nonest @ (Global(_, _, _, _) | Local(_, _, _) |
            Literal(_, _, _)) =>
          Applicative[F].pure(nonest)
      }

    deepQuantify(env.values.toSet, rho)
  }

  // How deep the direct Traverse[TypedExpr].map recurses before handing a
  // subtree to the stack-safe traverse[Id]. Keep it small: each level is two
  // frames, and before the JIT compiles them they hold every local slot of
  // map's loop (159), about 1.4 KB a level. A thread that asks for 96 KiB on
  // Linux x64 gets about 40 KiB for Java frames past the guard and shadow
  // zones, so 64 levels overflowed it whenever the stack-safety test ran
  // before the JIT compiled map (CI, Java 17); 16 levels is about 23 KB. Past
  // it, a deep subtree costs what map always did when it was traverse[Id].
  private inline val MaxDirectMapDepth = 16

  implicit val traverseTypedExpr: Traverse[TypedExpr] =
    new Traverse[TypedExpr] {
      def traverse[F[_]: Applicative, T, S](
          typedExprT: TypedExpr[T]
      )(fn: T => F[S]): F[TypedExpr[S]] = {
        val handler = new StackTraverseHandler[F, T, S, Unit] {
          def childContextForGeneric(quant: Quantification, ctx: Unit): Unit =
            ()

          def local(
              name: Bindable,
              tpe: Type,
              tag: T,
              ctx: Unit
          ): F[TypedExpr[S]] =
            fn(tag).map(Local(name, tpe, _))

          def global(
              pack: PackageName,
              name: Identifier,
              tpe: Type,
              tag: T,
              ctx: Unit
          ): F[TypedExpr[S]] =
            fn(tag).map(Global(pack, name, tpe, _))

          def literal(
              lit: Lit,
              tpe: Type,
              tag: T,
              ctx: Unit
          ): F[TypedExpr[S]] =
            fn(tag).map(Literal(lit, tpe, _))

          def generic(
              quant: Quantification,
              exprType: Type,
              ctx: Unit,
              inF: F[TypedExpr[S]]
          ): F[TypedExpr[S]] =
            inF.map(Generic(quant, _))

          def annotation(
              coerce: Type,
              qev: SubtypeEvidence,
              ctx: Unit,
              termF: F[TypedExpr[S]]
          ): F[TypedExpr[S]] =
            termF.map(Annotation(_, coerce, qev))

          def annotatedLambda(
              args: NonEmptyList[(Bindable, Type)],
              tag: T,
              lamType: Type,
              ctx: Unit,
              resF: F[TypedExpr[S]]
          ): F[TypedExpr[S]] =
            (resF, fn(tag)).mapN((res, tag1) =>
              AnnotatedLambda(args, res, tag1)
            )

          def app(
              result: Type,
              tag: T,
              ctx: Unit,
              fnF: F[TypedExpr[S]],
              argsF: F[NonEmptyList[TypedExpr[S]]]
          ): F[TypedExpr[S]] =
            (fnF, argsF, fn(tag)).mapN((fn1, args1, tag1) =>
              App(fn1, args1, result, tag1)
            )

          def let(
              arg: Bindable,
              rec: RecursionKind,
              tag: T,
              ctx: Unit,
              rhsF: F[TypedExpr[S]],
              inF: F[TypedExpr[S]]
          ): F[TypedExpr[S]] =
            (rhsF, inF, fn(tag)).mapN((rhs1, in1, tag1) =>
              Let(arg, rhs1, in1, rec, tag1)
            )

          def loop(
              args: NonEmptyList[Bindable],
              tag: T,
              ctx: Unit,
              argsF: F[NonEmptyList[TypedExpr[S]]],
              bodyF: F[TypedExpr[S]]
          ): F[TypedExpr[S]] =
            (argsF.map(argExprs => args.zip(argExprs)), bodyF, fn(tag)).mapN {
              (args1, body1, tag1) =>
                Loop(args1, body1, tag1)
            }

          def recur(
              result: Type,
              tag: T,
              ctx: Unit,
              argsF: F[NonEmptyList[TypedExpr[S]]]
          ): F[TypedExpr[S]] =
            (argsF, fn(tag)).mapN((args1, tag1) => Recur(args1, result, tag1))

          def matchBranch(
              pattern: BranchPattern,
              patternRegion: Region,
              ctx: Unit,
              guard: GuardF[F, S],
              exprF: F[TypedExpr[S]]
          ): F[Branch[S]] =
            GuardF.branch(pattern, patternRegion, guard, exprF)

          def mtch(
              tag: T,
              matchKind: MatchKind,
              ctx: Unit,
              argF: F[TypedExpr[S]],
              branchesF: F[NonEmptyList[Branch[S]]]
          ): F[TypedExpr[S]] =
            (argF, branchesF, fn(tag)).mapN((arg1, branches1, tag1) =>
              Match(matchKind, arg1, branches1, tag1)
            )
        }

        stackTraverseExpr(typedExprT, (), handler)
      }

      private def foreachTagPostOrder[A](
          root: TypedExpr[A]
      )(fn: A => Unit): Unit = {
        sealed trait Work
        case class Visit(expr: TypedExpr[A]) extends Work
        case class Emit(tag: A) extends Work

        var work: List[Work] = Visit(root) :: Nil

        while (work.nonEmpty) {
          work.head match {
            case Emit(tag) =>
              work = work.tail
              fn(tag)
            case Visit(expr) =>
              work = work.tail
              expr match {
                case Generic(_, in) =>
                  work = Visit(in) :: work
                case Annotation(term, _, _) =>
                  work = Visit(term) :: work
                case AnnotatedLambda(_, res, tag) =>
                  work = Emit(tag) :: work
                  work = Visit(res) :: work
                case n: Name[A] =>
                  work = Emit(n.tag) :: work
                case App(fnExpr, args, _, tag) =>
                  work = Emit(tag) :: work
                  val revArgs = args.toList.reverseIterator
                  while (revArgs.hasNext) {
                    work = Visit(revArgs.next()) :: work
                  }
                  work = Visit(fnExpr) :: work
                case Let(_, rhs, in, _, tag) =>
                  work = Emit(tag) :: work
                  work = Visit(in) :: work
                  work = Visit(rhs) :: work
                case Loop(args, body, tag) =>
                  work = Emit(tag) :: work
                  work = Visit(body) :: work
                  val revArgs = args.toList.reverseIterator
                  while (revArgs.hasNext) {
                    val (_, argExpr) = revArgs.next()
                    work = Visit(argExpr) :: work
                  }
                case Recur(args, _, tag) =>
                  work = Emit(tag) :: work
                  val revArgs = args.toList.reverseIterator
                  while (revArgs.hasNext) {
                    work = Visit(revArgs.next()) :: work
                  }
                case Literal(_, _, tag) =>
                  work = Emit(tag) :: work
                case Match(arg, branches, tag) =>
                  work = Emit(tag) :: work
                  val revBranches = branches.toList.reverseIterator
                  while (revBranches.hasNext) {
                    val branch = revBranches.next()
                    work = Visit(branch.expr) :: work
                    // traverse visits a MatchGuard's argument before its
                    // inner guard, so the argument goes on top
                    work = branch.foldGuardExprReverse(work) { (stack, guard) =>
                      Visit(guard) :: stack
                    }
                  }
                  work = Visit(arg) :: work
              }
          }
        }
      }

      def foldLeft[A, B](typedExprA: TypedExpr[A], b: B)(f: (B, A) => B): B =
        var acc = b
        foreachTagPostOrder(typedExprA) { a =>
          acc = f(acc, a)
        }
        acc

      def foldRight[A, B](typedExprA: TypedExpr[A], lb: Eval[B])(
          f: (A, Eval[B]) => Eval[B]
      ): Eval[B] = {
        var reverseTags: List[A] = Nil
        foreachTagPostOrder(typedExprA) { a =>
          reverseTags = a :: reverseTags
        }

        def loop(items: List[A]): Eval[B] =
          items match {
            case Nil      => lb
            case h :: rem =>
              f(h, Eval.defer(loop(rem)))
          }

        loop(reverseTags.reverse)
      }

      // This calls fn on the tags in the order traverse does: children before
      // their parent, left to right. It recurses directly, except along
      // right-deep binary App chains, left-deep App chains (through the
      // function) and non-recursive Let chains, which it walks in loops.
      // Below MaxDirectMapDepth levels of other nesting, it hands the rest of
      // the subtree to traverse[Id], which is stack safe and visits the tags
      // in the same order, so map stays stack safe on any shape.
      override def map[A, B](te: TypedExpr[A])(fn: A => B): TypedExpr[B] = {
        def loop(te: TypedExpr[A], depth: Int): TypedExpr[B] =
          if (depth >= MaxDirectMapDepth) traverse[Id, A, B](te)(fn)
          else {
            def down(child: TypedExpr[A]): TypedExpr[B] = loop(child, depth + 1)

            te match {
              case Generic(quant, in) =>
                Generic(quant, down(in))
              case Annotation(term, coerce, qev) =>
                Annotation(down(term), coerce, qev)
              case AnnotatedLambda(args, res, tag) =>
                AnnotatedLambda(args, down(res), fn(tag))
              case Local(name, tpe, tag) =>
                Local(name, tpe, fn(tag))
              case Global(pack, name, tpe, tag) =>
                Global(pack, name, tpe, fn(tag))
              case Literal(lit, tpe, tag) =>
                Literal(lit, tpe, fn(tag))
              case app @ App(_, _, _, _) =>
                flattenApp2(app) match {
                  case Some((steps, last)) =>
                    // f0(x0, f1(x1, ... last))
                    val stepList = steps.toList
                    val fnArgs =
                      stepList.map(step => (down(step.fn), down(step.arg)))
                    var acc = down(last)
                    val rev =
                      stepList.reverseIterator.zip(fnArgs.reverseIterator)
                    while (rev.hasNext) {
                      val (step, (fn1, arg1)) = rev.next()
                      acc = App(
                        fn1,
                        NonEmptyList(arg1, acc :: Nil),
                        step.result,
                        fn(step.tag)
                      )
                    }
                    acc
                  case None =>
                    // f(x0)(x1)...: collect the Apps along the function,
                    // innermost first
                    var spine: List[App[? <: A]] = Nil
                    var cursor: TypedExpr[A] = app
                    var inSpine = true
                    while (inSpine) {
                      cursor match {
                        case inner @ App(fnExpr, _, _, _) =>
                          spine = inner :: spine
                          cursor = fnExpr
                        case _ =>
                          inSpine = false
                      }
                    }
                    var acc = down(cursor)
                    val spineIter = spine.iterator
                    while (spineIter.hasNext) {
                      val inner = spineIter.next()
                      acc = App(
                        acc,
                        inner.args.map(down),
                        inner.result,
                        fn(inner.tag)
                      )
                    }
                    acc
                }
              case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
                val (lets, tail) = flattenLets(let)
                val rhss = lets.map { case (_, rhs, _) => down(rhs) }
                var acc = down(tail)
                val rev = lets.reverseIterator.zip(rhss.reverseIterator)
                while (rev.hasNext) {
                  val ((name, _, tag), rhs1) = rev.next()
                  acc =
                    Let(name, rhs1, acc, RecursionKind.NonRecursive, fn(tag))
                }
                acc
              case Let(arg, rhs, in, rec, tag) =>
                Let(arg, down(rhs), down(in), rec, fn(tag))
              case Loop(args, body, tag) =>
                Loop(
                  args.map { case (name, init) => (name, down(init)) },
                  down(body),
                  fn(tag)
                )
              case Recur(args, tpe, tag) =>
                Recur(args.map(down), tpe, fn(tag))
              case m @ Match(arg, branches, tag) =>
                val arg1 = down(arg)
                val branches1 = branches.map { branch =>
                  val guard1 =
                    branch.guardNode.map(BranchGuard.mapExpr(_)(down))
                  Branch.fromGuardNode(
                    branch.pattern,
                    guard1,
                    down(branch.expr)
                  )(using
                    branch.patternRegion
                  )
                }
                Match(m.matchKind, arg1, branches1, fn(tag))
            }
          }

        loop(te, 0)
      }
    }

  type Coerce = FunctionK[TypedExpr, TypedExpr]

  /** `evidence` proves `gen.getType <: instTpe`. When the proof only
    * instantiates every universal of gen at its root, substitute the witnesses
    * in the body, which leaves neither the Generic nor an Annotation. Any other
    * proof stays in the tree on an Annotation of gen.
    */
  def instantiateTo[A](
      gen: Generic[A],
      instTpe: Type.Rho,
      evidence: SubtypeEvidence
  ): TypedExpr.Rho[A] = {
    import SubtypeProof.Derivation.{ForallLeft, Same}

    val pushed = evidence match {
      case SubtypeEvidence.Proved(ForallLeft(ws, Same))
          if gen.quant.existList.isEmpty && ws.length == gen.quant.forallList.length =>
        // a witness can name a variable free in instTpe that a binder of
        // gen shadows
        val (rename, quant) = gen.quant.unshadow(
          Type.freeBoundTyVars(instTpe :: ws.toList).toSet
        )
        val body =
          if (rename.isEmpty) gen.in
          else substituteTypeVar(gen.in, rename)
        val vars = quant.forallList.iterator.map { case (b, _) => b: Type.Var }
        val in = substituteTypeVar(body, vars.zip(ws.iterator).toMap)
        // trusted: in's type is a Rho sameAs instTpe
        Option.when(Rho.sameRho(in.getType, instTpe))(Rho.trustSameAs(in))
      case _ => None
    }
    pushed.getOrElse(annRho(gen, instTpe, evidence))
  }

  private def allPatternTypes[N](p: Pattern[N, Type]): SortedSet[Type] =
    p.traverseType(t => Writer[SortedSet[Type], Type](SortedSet(t), t)).run._1

  private def allBranchPatternTypes[A](branch: Branch[A]): SortedSet[Type] =
    branch.guardPattern match {
      case Some(pattern) =>
        allPatternTypes(branch.pattern) | allPatternTypes(pattern)
      case None =>
        allPatternTypes(branch.pattern)
    }

  private def patternEnvTypes[N](p: Pattern[N, Type]): Set[Type] =
    Pattern.envOf(p, Map.empty)(ident => (None, ident)).values.toSet

  /** Return the list of the free vars
    */
  def freeVars[A](ts: List[TypedExpr[A]]): List[Bindable] =
    freeVarsDup(ts).distinct

  def freeVarsSet[A](ts: List[TypedExpr[A]]): SortedSet[Bindable] =
    SortedSet(freeVarsDup(ts)*)

  private def freeVarsDup[A](ts: List[TypedExpr[A]]): List[Bindable] =
    ts.flatMap(_.freeVarsDup)

  /** m, then the match that is the body of its last branch, and so on, ending
    * with the first match whose last branch body is not a match. An if/elif
    * chain normalizes to this shape, nested as deep as it has branches, so code
    * that would recurse through it walks this list instead.
    */
  private[bosatsu] def lastBranchMatches[A](
      m: Match[A]
  ): NonEmptyList[Match[A]] = {
    @annotation.tailrec
    def loop(m: Match[A], acc: List[Match[A]]): NonEmptyList[Match[A]] =
      m.branches.last.expr match {
        case next @ Match(_, _, _) => loop(next, m :: acc)
        case _                     => NonEmptyList(m, acc).reverse
      }

    loop(m, Nil)
  }

  // What a branch's guard reads, outside the names its pattern binds (and,
  // for an inner guard, the names the guard's pattern binds).
  private def guardFreeVarsDup[A](branch: Branch[A]): List[Bindable] =
    branch.guardNode match {
      case None =>
        Nil
      case Some(BoolGuard(guardExpr)) =>
        guardExpr.freeVarsDup.filterNot(branch.pattern.names.toSet)
      case Some(MatchGuard(argExpr, pattern, guardOpt)) =>
        val outerBinds = branch.pattern.names.toSet
        val innerBinds = pattern.names.toSet
        val argExprFree = argExpr.freeVarsDup.filterNot(outerBinds)
        val innerGuardFree =
          guardOpt.fold(Nil: List[Bindable]) { innerGuard =>
            innerGuard.freeVarsDup.filterNot(outerBinds | innerBinds)
          }
        argExprFree ::: innerGuardFree
    }

  // The free names of a branch whose body has free names bodyFree.
  private def branchFreeVarsDup[A](
      branch: Branch[A],
      bodyFree: List[Bindable]
  ): List[Bindable] =
    guardFreeVarsDup(branch) ::: bodyFree.filterNot(branch.allBindings.toSet)

  // Only one branch runs, so each name appears as many times as the most
  // any one branch lists it. The result is sorted by branch, then by name,
  // so it depends only on how many times each branch lists each name, never
  // on the order of a branch's list: the groupBy order decides which of
  // several branches listing a name equally often holds it, and for a name
  // that order follows the hashes of its (name, branch) keys, or, when those
  // collide, the branches in order.
  private def maxBranchFreeVarsDup(
      branchFrees: List[List[Bindable]]
  ): List[Bindable] =
    branchFrees.zipWithIndex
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

  private def addNameCounts(
      counts: Map[Bindable, Int],
      names: List[Bindable]
  ): Map[Bindable, Int] =
    names.foldLeft(counts)((acc, n) => acc.updated(n, acc.getOrElse(n, 0) + 1))

  /** The freeVarsDup of a match. For matches nested in last branches (see
    * lastBranchMatches), building each one's list would take time and space
    * quadratic in their number, since each lists the names of all those inside
    * it, and recursing would take a stack frame for each. Instead, this counts
    * the names of the inner matches from the innermost out, and gives the
    * outermost's last branch a body list with those counts, which by
    * maxBranchFreeVarsDup gives the same result.
    */
  private def matchFreeVarsDup[A](m: Match[A]): List[Bindable] = {
    def otherBranchFrees(level: Match[A]): List[List[Bindable]] =
      level.branches.init.map(b => branchFreeVarsDup(b, b.expr.freeVarsDup))

    val lastBody =
      m.branches.last.expr match {
        case next @ Match(_, _, _) =>
          // the innermost's last body is no match, so its list is direct
          val inner = lastBranchMatches(next)
          val counts = inner.init.reverseIterator.foldLeft(
            addNameCounts(Map.empty, inner.last.freeVarsDup)
          ) { (lastBodyCounts, level) =>
            // level's counts: its arg's, plus each name's most in a branch
            val last = level.branches.last
            val lastCounts =
              addNameCounts(
                lastBodyCounts -- last.allBindings,
                guardFreeVarsDup(last)
              )
            val maxCounts =
              otherBranchFrees(level).foldLeft(lastCounts) { (acc, free) =>
                addNameCounts(Map.empty, free).foldLeft(acc) {
                  case (acc, (name, cnt)) =>
                    if (acc.getOrElse(name, 0) >= cnt) acc
                    else acc.updated(name, cnt)
                }
              }
            addNameCounts(maxCounts, level.arg.freeVarsDup)
          }
          counts.iterator.flatMap { case (name, cnt) =>
            Iterator.fill(cnt)(name)
          }.toList
        case body =>
          body.freeVarsDup
      }

    m.arg.freeVarsDup ::: maxBranchFreeVarsDup(
      otherBranchFrees(m) :+ branchFreeVarsDup(m.branches.last, lastBody)
    )
  }

  /** Return the list of all vars (free or bound)
    */
  def allVars[A](ts: List[TypedExpr[A]]): List[Bindable] =
    allVarsDup(ts).distinct

  def allVarsSet[A](ts: List[TypedExpr[A]]): SortedSet[Bindable] =
    SortedSet(allVarsDup(ts)*)

  private def allVarsDup[A](ts: List[TypedExpr[A]]): List[Bindable] =
    ts.flatMap(_.allVarsDup)

  /** What `substituteAll` puts in place of a name: a new name, keeping the type
    * and tag of each `Local` it replaces, or a fixed expression.
    */
  type Substitution[A] = Bindable | TypedExpr[A]

  /** Substitute ex for ident in the expression: in
    *
    * Binders in in that would capture a free variable of ex are renamed.
    *
    * this code is very similar to Declaration.substitute if bugs are found in
    * one, consult the other
    */
  def substitute[A](
      ident: Bindable,
      ex: TypedExpr[A],
      in: TypedExpr[A]
  ): TypedExpr[A] =
    substituteAll(Map(ident -> ex), in)

  // normalize(expr) can run without the aliases in the package environment.
  // Preserve a let whose continuation binds existential names in either mode.
  private[bosatsu] def bindsExistential[A](e: TypedExpr[A]): Boolean = e match {
    case Let(
          _,
          _,
          Generic(_: Quantification.Exists, _),
          RecursionKind.NonRecursive,
          _
        ) =>
      true
    case _ => false
  }

  /** Avoid moving a strict computation into a lambda or loop, or past the
    * evaluation of an existential package.
    */
  def substituteNoLambda[A](
      table: Map[Bindable, Substitution[A]],
      in: TypedExpr[A]
  ): Option[TypedExpr[A]] = {
    val blocked = existsIn(in) {
      case AnnotatedLambda(_, _, _) | Loop(_, _, _) => true
      case e                                        => bindsExistential(e)
    }
    Option.unless(blocked)(substituteAll(table, in))
  }

  // The names free in the replacements of table, along with its keys.
  private def substitutionFreeSet[A](
      table: Map[Bindable, Substitution[A]]
  ): Set[Bindable] =
    table.foldLeft(table.keySet) { case (acc, (_, sub)) =>
      sub match {
        case name: Bindable   => acc + name
        case te: TypedExpr[A] => acc ++ te.freeVarsDup
      }
    }

  /** Replace each name in table throughout in.
    *
    * Binders in in that would capture a free name of a replacement are renamed
    * first.
    */
  def substituteAll[A](
      table: Map[Bindable, Substitution[A]],
      in: TypedExpr[A]
  ): TypedExpr[A] = {
    def loop(
        table: Map[Bindable, Substitution[A]],
        in: TypedExpr[A]
    ): TypedExpr[A] =
      // with nothing left to replace, the result would equal in
      if (table.isEmpty) in
      else
        in match {
          case Local(i, tpe, tag) =>
            table.get(i) match {
              case Some(name: Bindable)   => Local(name, tpe, tag)
              case Some(te: TypedExpr[A]) =>
                // The tree around the Local was checked, and its proofs
                // built, against tpe as it is spelled. A replacement that
                // spells the same type another way, such as without an
                // unused binder, is restated at tpe, so those proofs still
                // apply. A replacement of another type is a rewrite of an
                // ill typed tree, which is left for TypeValidator to report.
                val actual = te.getType
                if ((actual == tpe) || !actual.sameAs(tpe)) te
                else
                  Annotation(
                    te,
                    tpe,
                    SubtypeEvidence(
                      SubtypeProof.Derivation
                        .Rebase(tpe, SubtypeProof.Derivation.Same)
                    )
                  )
              case _ => in
            }
          case Global(_, _, _, _) | Literal(_, _, _) => in
          case Generic(a, expr)                      =>
            Generic(a, loop(table, expr))
          case Annotation(t, tpe, qev) =>
            Annotation(loop(table, t), tpe, qev)
          case lam @ AnnotatedLambda(args, _, _) =>
            // this is the same algorithm as python/Code.Expression.substitute
            //
            // the args here can shadow, so we have to remove any
            // items from subMap that have the same Ident
            val argsSet = args.iterator.map(_._1).toSet
            val nonShadowed = table.filterNot { case (i, _) => argsSet(i) }
            // if subFrees is empty, unshadow is a no-op.
            // but that is efficiently handled by unshadow
            val subFrees = substitutionFreeSet(nonShadowed)

            val AnnotatedLambda(args1, res1, tag1) = lam.unshadow(subFrees)
            // now we know that none of args1 shadow anything in subFrees
            // so we can just directly substitute nonShadowed on res1
            // put another way: unshadow make substitute "commute" with lambda.
            AnnotatedLambda(args1, loop(nonShadowed, res1), tag1)
          case app @ App(fn, args, tpe, tag) =>
            flattenApp2(app) match {
              case Some((steps, last)) =>
                var acc: TypedExpr[A] = loop(table, last)
                val rev = steps.toList.reverseIterator
                while (rev.hasNext) {
                  val step = rev.next()
                  acc = App(
                    loop(table, step.fn),
                    NonEmptyList.of(loop(table, step.arg), acc),
                    step.result,
                    step.tag
                  )
                }
                acc
              case None =>
                App(loop(table, fn), args.map(loop(table, _)), tpe, tag)
            }
          case let @ Let(arg, _, _, _, _) =>
            if (let.recursive.isRecursive) {
              // arg is in scope for argE and in
              // the args here can shadow, so we have to remove any
              // items from subMap that have the same Ident
              val nonShadowed = table - arg
              // if subFrees is empty, unshadow is a no-op.
              // but that is efficiently handled by unshadow
              val subFrees = substitutionFreeSet(nonShadowed)

              val Let(arg1, argE1, in1, rec1, tag1) = let.unshadowBoth(subFrees)
              // now we know that none of args1 shadow anything in subFrees
              // so we can just directly substitute nonShadowed on res1
              // put another way: unshadow make substitute "commute" with lambda.
              Let(
                arg1,
                loop(nonShadowed, argE1),
                loop(nonShadowed, in1),
                rec1,
                tag1
              )
            } else {
              // the scopes are different the binding and the result
              // the args here can shadow, so we have to remove any
              // items from subMap that have the same Ident
              val nonShadowed = table - arg
              // if subFrees is empty, unshadow is a no-op.
              // but that is efficiently handled by unshadow
              val subFrees = substitutionFreeSet(nonShadowed)

              val Let(arg1, argE1, in1, rec1, tag1) =
                let.unshadowResult(subFrees)
              // now we know that none of args1 shadow anything in subFrees
              // so we can just directly substitute nonShadowed on res1
              // put another way: unshadow make substitute "commute" with lambda.
              Let(arg1, loop(table, argE1), loop(nonShadowed, in1), rec1, tag1)
            }
          case lp @ Loop(args, _, _) =>
            val argsSet = args.iterator.map(_._1).toSet
            val nonShadowed = table.filterNot { case (i, _) => argsSet(i) }
            val subFrees = substitutionFreeSet(nonShadowed)

            val Loop(args1, body1, tag1) = lp.unshadowBody(subFrees)
            Loop(
              args1.map { case (n, expr) => (n, loop(table, expr)) },
              loop(nonShadowed, body1),
              tag1
            )
          case Recur(args, tpe, tag) =>
            Recur(args.map(loop(table, _)), tpe, tag)
          case m @ Match(arg, branches, tag) =>
            val b1 = branches.map { in =>
              val outerShadowed = in.pattern.names.toSet
              val bodyShadowed = in.allBindings.toSet
              val outerTable =
                if (outerShadowed.isEmpty) table
                else table.filterNot { case (i, _) => outerShadowed(i) }
              val bodyTable =
                if (bodyShadowed == outerShadowed) outerTable
                else table.filterNot { case (i, _) => bodyShadowed(i) }
              val branch1 =
                unshadowBranch[A](
                  substitutionFreeSet(outerTable),
                  substitutionFreeSet(bodyTable),
                  in
                )
              // `branch1` no longer captures any active substitutions in either
              // the outer guard scope or the combined guard/body scope.
              branch1.copyNode(
                branch1.pattern,
                branch1.mapGuardNodeExprScoped(
                  loop(outerTable, _),
                  loop(bodyTable, _)
                ),
                loop(bodyTable, branch1.expr)
              )(using branch1.patternRegion)
            }
            Match(m.matchKind, loop(table, arg), b1, tag)
        }

    loop(table, in)
  }

  /** Rename some of a branch pattern's names in the branch.
    *
    * A guard pattern that rebinds one of those names hides it in the inner
    * guard and the body, so those keep reading the guard pattern's name; only
    * the outer guard (a `BoolGuard`, or a `MatchGuard`'s argument) is renamed
    * throughout. The caller must pick new names that the guard pattern does not
    * bind, or the guard pattern would capture them.
    */
  private[bosatsu] def renameBranchPatternNames[A](
      branch: Branch[A],
      renames: Map[Bindable, Bindable]
  ): Branch[A] = {
    val guardNames = branch.guardBindings.toSet
    val innerRenames =
      if (guardNames.isEmpty) renames
      else renames.filterNot { case (n, _) => guardNames(n) }
    val body1 = substituteAll(innerRenames, branch.expr)
    val guard1 = branch.mapGuardNodeExprScoped(
      substituteAll(renames, _),
      substituteAll(innerRenames, _)
    )
    branch.copyNode(branch.pattern.substitute(renames), guard1, body1)(using
      branch.patternRegion
    )
  }

  private def unshadowBranch[A](
      outerFreeSet: Set[Bindable],
      innerFreeSet: Set[Bindable],
      branch: Branch[A]
  ): Branch[A] = {
    type I = Bindable

    def inc(n: I, idx: Int): I =
      n match {
        case Identifier.Name(nm) => Identifier.Name(nm + idx.toString)
        case _                   => Identifier.Name("a" + idx.toString)
      }

    def alloc(
        args: NonEmptyList[I],
        avoid: Set[I],
        clashes: Set[I]
    ): NonEmptyList[I] = {
      def loop(ident: I, tail: List[I], seen: Set[I]): NonEmptyList[I] = {
        val ident1 =
          if (clashes(ident)) {
            Iterator
              .from(0)
              .map(i => inc(ident, i))
              .collectFirst { case n if !seen(n) => n }
              .get
          } else ident

        tail match {
          case Nil    => NonEmptyList.one(ident1)
          case h :: t =>
            ident1 :: loop(h, t, seen + ident1)
        }
      }

      loop(args.head, args.tail, avoid)
    }

    def renameOuter(branch0: Branch[A]): Branch[A] =
      NonEmptyList.fromList(branch0.pattern.names) match {
        case None       => branch0
        case Some(args) =>
          val clashes =
            if (outerFreeSet.isEmpty) Set.empty[Bindable]
            else args.iterator.filter(outerFreeSet).toSet

          if (clashes.isEmpty) branch0
          else {
            val avoids =
              outerFreeSet | branch0.guardBindings.toSet |
                freeVarsSet(branch0.expr :: branch0.guardExprIterator.toList)
            val newArgs = alloc(args, avoids, clashes)
            renameBranchPatternNames(
              branch0,
              args.iterator.zip(newArgs.iterator).toMap
            )
          }
      }

    def renameInner(branch0: Branch[A]): Branch[A] =
      branch0.guardNode match {
        case Some(guard @ MatchGuard(argExpr, pattern, guardOpt)) =>
          NonEmptyList.fromList(pattern.names) match {
            case None       => branch0
            case Some(args) =>
              val clashes =
                if (innerFreeSet.isEmpty) Set.empty[Bindable]
                else args.iterator.filter(innerFreeSet).toSet

              if (clashes.isEmpty) branch0
              else {
                val avoids =
                  innerFreeSet |
                    branch0.pattern.names.toSet |
                    freeVarsSet(
                      branch0.expr :: branch0.guardExprIterator.toList
                    )
                val newArgs = alloc(args, avoids, clashes)
                val resSub = args.iterator.zip(newArgs.iterator).toMap

                val body1 = substituteAll(resSub, branch0.expr)
                val guardOpt1 = guardOpt.map(substituteAll(resSub, _))
                val pattern1 = pattern.substitute(resSub)
                val guard1 =
                  MatchGuard(argExpr, pattern1, guardOpt1)(using
                    guard.patternRegion
                  )

                branch0.copyNode(branch0.pattern, Some(guard1), body1)(using
                  branch0.patternRegion
                )
              }
          }
        case _ =>
          branch0
      }

    renameInner(renameOuter(branch))
  }

  def substituteTypeVar[A](
      typedExpr: TypedExpr[A],
      env: Map[Type.Var, Type]
  ): TypedExpr[A] =
    if (env.isEmpty) typedExpr
    else
      typedExpr match {
        case Generic(quant, expr) =>
          // we need to remove the params which are shadowed below
          val paramSet: Set[Type.Var] =
            quant.vars.toList.iterator.map(_._1).toSet
          val env1 = env.iterator.filter { case (k, _) => !paramSet(k) }.toMap
          if (env1.isEmpty) typedExpr
          else {
            // A binder named like a variable free in a substituted type
            // would capture it, so rename that binder first. The new name
            // is free in neither those types nor expr.
            val rangeFree = Type.freeBoundTyVars(env1.values.toList).toSet
            if (!quant.vars.exists { case (b, _) => rangeFree(b) })
              Generic(quant, substituteTypeVar(expr, env1))
            else {
              val freeInExpr = expr.freeTyVars.iterator.collect {
                case b: Type.Var.Bound if !paramSet(b) => b
              }.toSet
              val (renames, quant1) = quant.unshadow(rangeFree ++ freeInExpr)
              Generic(quant1, substituteTypeVar(expr, env1 ++ renames))
            }
          }
        case Annotation(of, tpe, qev) =>
          Annotation(
            substituteTypeVar(of, env),
            Type.substituteVar(tpe, env),
            qev.mapProof(SubtypeProof.substituteWitnesses(_, env))
          )
        case AnnotatedLambda(args, res, tag) =>
          AnnotatedLambda(
            args.map { case (n, tpe) =>
              (n, Type.substituteVar(tpe, env))
            },
            substituteTypeVar(res, env),
            tag
          )
        case Local(v, tpe, tag) =>
          Local(v, Type.substituteVar(tpe, env), tag)
        case Global(p, v, tpe, tag) =>
          Global(p, v, Type.substituteVar(tpe, env), tag)
        case app @ App(f, args, tpe, tag) =>
          flattenApp2(app) match {
            case Some((steps, last)) =>
              var acc: TypedExpr[A] = substituteTypeVar(last, env)
              val rev = steps.toList.reverseIterator
              while (rev.hasNext) {
                val step = rev.next()
                acc = App(
                  substituteTypeVar(step.fn, env),
                  NonEmptyList.of(substituteTypeVar(step.arg, env), acc),
                  Type.substituteVar(step.result, env),
                  step.tag
                )
              }
              acc
            case None =>
              App(
                substituteTypeVar(f, env),
                args.map(substituteTypeVar(_, env)),
                Type.substituteVar(tpe, env),
                tag
              )
          }
        case let @ Let(_, _, _, RecursionKind.NonRecursive, _) =>
          val (lets, tail) = flattenLets(let)
          var changed = false
          val rebuilt = List.newBuilder[(Bindable, TypedExpr[A], A)]
          val it = lets.iterator
          while (it.hasNext) {
            val (n, rhs, letTag) = it.next()
            val rhs1 = substituteTypeVar(rhs, env)
            if (!(rhs1 eq rhs)) changed = true
            rebuilt += ((n, rhs1, letTag))
          }
          val tail1 = substituteTypeVar(tail, env)
          if (!(tail1 eq tail)) changed = true
          if (!changed) let
          else letAllNonRecWithTags(rebuilt.result(), tail1)
        case Let(v, exp, in, rec, tag) =>
          Let(
            v,
            substituteTypeVar(exp, env),
            substituteTypeVar(in, env),
            rec,
            tag
          )
        case Loop(args, body, tag) =>
          Loop(
            args.map { case (n, expr) =>
              (n, substituteTypeVar(expr, env))
            },
            substituteTypeVar(body, env),
            tag
          )
        case Recur(args, tpe, tag) =>
          Recur(
            args.map(substituteTypeVar(_, env)),
            Type.substituteVar(tpe, env),
            tag
          )
        case Literal(lit, tpe, tag) =>
          Literal(lit, Type.substituteVar(tpe, env), tag)
        case m @ Match(expr, branches, tag) =>
          val branches1 = branches.map { branch =>
            def substPat(p: Pattern[(PackageName, Constructor), Type]) =
              p.traverseType[Id, Type](Type.substituteVar(_, env))
            val p1 = substPat(branch.pattern)
            val g1 = branch.mapGuardNodeScoped(
              substPat,
              substituteTypeVar(_, env),
              substituteTypeVar(_, env)
            )
            val t1 = substituteTypeVar(branch.expr, env)
            branch.copyNode(p1, g1, t1)(using branch.patternRegion)
          }
          val expr1 = substituteTypeVar(expr, env)
          Match(m.matchKind, expr1, branches1, tag)
      }

  private def ann[A](
      te: TypedExpr[A],
      tpe: Type,
      evidence: SubtypeEvidence
  ): TypedExpr[A] =
    if (te.getType.sameAs(tpe)) te
    else Annotation(te, tpe, evidence)

  private def annRho[A](
      te: TypedExpr[A],
      tpe: Type.Rho,
      evidence: SubtypeEvidence
  ): Rho[A] =
    // trusted: te's type is a Rho sameAs tpe
    if (Rho.sameRho(te.getType, tpe)) Rho.trustSameAs(te)
    else Rho.Annotation(te, tpe, evidence)

  private[bosatsu] def certifyRho[A](
      term: TypedExpr[A],
      target: Type.Rho,
      proof: SubtypeProof
  ): Rho[A] =
    annRho(term, target, SubtypeEvidence(proof))

  def forAll[A](
      params: NonEmptyList[(Type.Var.Bound, Kind)],
      expr: TypedExpr[A]
  ): TypedExpr[A] =
    quantVars(forallList = params.toList, Nil, expr)

  def normalizeQuantVars[A](
      q: Quantification,
      expr: TypedExpr[A]
  ): TypedExpr[A] = {
    inline def foreach[B](iter: Iterator[B])(inline fn: B => Unit): Unit =
      while (iter.hasNext) fn(iter.next())

    def toSubMap(
        pairs: Iterator[((Type.Var.Bound, Kind), Type.Var.Bound)]
    ): Map[Type.Var, Type] = {
      val bldr = Map.newBuilder[Type.Var, Type]
      foreach(pairs) { case ((b, _), b1) =>
        if (b =!= b1) bldr += ((b, Type.TyVar(b1)))
      }
      bldr.result()
    }

    def renamedVars(
        pairs: NonEmptyList[((Type.Var.Bound, Kind), Type.Var.Bound)]
    ): NonEmptyList[(Type.Var.Bound, Kind)] = {
      val ((_, hk), hb) = pairs.head
      val tail = List.newBuilder[(Type.Var.Bound, Kind)]
      foreach(pairs.tail.iterator) { case ((_, k), b) =>
        tail += ((b, k))
      }
      NonEmptyList((hb, hk), tail.result())
    }

    def quantGeneric(q0: Quantification, ex: TypedExpr[A]): TypedExpr[A] = {
      import Quantification._
      val frees = scala.collection.mutable.HashSet.empty[Type.Var.Bound]
      foreach(ex.freeTyVars.iterator) {
        case b @ Type.Var.Bound(_) =>
          frees.add(b): Unit
        case _ =>
          ()
      }

      q0.filter(frees.contains) match {
        case None     => ex
        case Some(q1) =>
          val avoid = scala.collection.mutable.HashSet.empty[Type.Var.Bound]
          foreach(ex.allBound.iterator)(b => avoid.add(b): Unit)
          foreach(q1.vars.iterator) { case (b, _) =>
            avoid.remove(b): Unit
          }

          q1 match {
            case ForAll(vars) =>
              val fa1 = Type.alignBinders(vars, avoid.contains)
              val subs = toSubMap(fa1.iterator)
              Generic(
                ForAll(renamedVars(fa1)),
                substituteTypeVar(ex, subs)
              )
            case Exists(vars) =>
              val ex1 = Type.alignBinders(vars, avoid.contains)
              val subs = toSubMap(ex1.iterator)
              Generic(
                Exists(renamedVars(ex1)),
                substituteTypeVar(ex, subs)
              )
          }
      }
    }

    expr match {
      case Generic(oldQuant, ex0) =>
        q.concat(oldQuant) match {
          case Some(q1) => normalizeQuantVars(q1, ex0)
          case None     => quantGeneric(q, expr)
        }
      case Annotation(term, tpe, _)
          if Type
            .quantify(q.forallList, q.existList, tpe)
            .sameAs(term.getType) =>
        // We not uncommonly add an annotation just to make a generic wrapper
        // that gets back to the type of term, so neither changes the type.
        //
        // No binder of q is free in the type of term, which is sameAs a type
        // that binds them all, but term can still name one below its root.
        // Inference binds a type nothing constrains this way: in
        // `run(_ -> both_of(raise_error(5), right))` the value type of
        // `raise_error(5)` is a binder around the whole application.
        // quantGeneric keeps exactly the binders term names, which leaves
        // the type as it was, and gives term itself when it names none.
        quantGeneric(q, term)
      case _ =>
        quantGeneric(q, expr)
    }
  }

  /** `expr` under `forall forallList. exists existList.`: a Generic for each
    * nonempty list, the forall outside.
    */
  def quantVars[A](
      forallList: List[(Type.Var.Bound, Kind)],
      existList: List[(Type.Var.Bound, Kind)],
      expr: TypedExpr[A]
  ): TypedExpr[A] = {
    val inner = NonEmptyList
      .fromList(existList)
      .fold(expr)(ex => Generic(Quantification.Exists(ex), expr))
    NonEmptyList
      .fromList(forallList)
      .fold(inner)(fa => Generic(Quantification.ForAll(fa), inner))
  }

  private def lambda[A](
      args: NonEmptyList[(Bindable, Type)],
      expr: TypedExpr[A],
      tag: A
  ): TypedExpr[A] =
    AnnotatedLambda(args, expr, tag)

  implicit def typedExprHasRegion[T: HasRegion]: HasRegion[TypedExpr[T]] =
    HasRegion.instance[TypedExpr[T]](e => HasRegion.region(e.tag))

  implicit def typedExprRhoHasRegion[T: HasRegion]
      : HasRegion[TypedExpr.Rho[T]] =
    HasRegion.instance[TypedExpr.Rho[T]](e => HasRegion.region(e.tag))

  // noshadow must include any free vars of args
  def liftQuantification[A](
      args: NonEmptyList[TypedExpr[A]],
      noshadow: Set[Type.Var.Bound]
  ): (Option[Quantification.ForAll], NonEmptyList[TypedExpr[A]]) = {
    val (tailQuant, tail) = NonEmptyList.fromList(args.tail) match {
      case Some(rest) =>
        val (quant, terms) = liftQuantification(rest, noshadow)
        (quant, terms.toList)
      case None => (None, Nil)
    }

    val head = args.head
    head.getType match {
      case forall: Type.ForAll =>
        val avoid =
          tailQuant.fold(noshadow)(q => noshadow ++ q.vars.iterator.map(_._1))
        val renamed = forall.unshadow(avoid)
        val witnesses = renamed.vars.map { case (name, _) =>
          Type.TyVar(name): Type
        }
        val proof = SubtypeProof.Derivation.ForallLeft(
          witnesses,
          SubtypeProof.Derivation.Same
        )
        val resultQuant = Quantification.ForAll(
          tailQuant.fold(renamed.vars)(renamed.vars ::: _.vars)
        )
        (
          Some(resultQuant),
          NonEmptyList(certifyRho(head, renamed.in, proof), tail)
        )
      case _ =>
        (tailQuant, NonEmptyList(head, tail))
    }
  }

  private[bosatsu] def existsIn[A](te: TypedExpr[A])(
      pred: TypedExpr[A] => Boolean
  ): Boolean = findIn(te)(pred).nonEmpty

  private[bosatsu] def findIn[A](te: TypedExpr[A])(
      pred: TypedExpr[A] => Boolean
  ): Option[TypedExpr[A]] = {
    @annotation.tailrec
    def loop(todo: List[TypedExpr[A]]): Option[TypedExpr[A]] =
      todo match {
        case Nil                               => None
        case next :: _ if pred(next)           => Some(next)
        case Generic(_, in) :: rest            => loop(in :: rest)
        case Annotation(in, _, _) :: rest      => loop(in :: rest)
        case AnnotatedLambda(_, in, _) :: rest => loop(in :: rest)
        case App(fn, args, _, _) :: rest   => loop(fn :: args.toList ::: rest)
        case Let(_, rhs, in, _, _) :: rest => loop(rhs :: in :: rest)
        case Loop(args, body, _) :: rest   =>
          loop(body :: args.toList.map(_._2) ::: rest)
        case Recur(args, _, _) :: rest       => loop(args.toList ::: rest)
        case Match(arg, branches, _) :: rest =>
          val children =
            branches.toList.flatMap(b => b.expr :: b.guardExprIterator.toList)
          loop(arg :: children ::: rest)
        case (Local(_, _, _) | Global(_, _, _, _) | Literal(_, _, _)) :: rest =>
          loop(rest)
      }
    loop(te :: Nil)
  }

  private def collectPatternGlobalRefs(
      pattern: Pattern[(PackageName, Constructor), Type],
      forCodegen: Boolean
  ): Set[(PackageName, Identifier)] = {
    type GlobalsWriter[X] = Writer[Set[(PackageName, Identifier)], X]
    pattern
      .traversePattern[GlobalsWriter, (PackageName, Constructor), Type](
        (name, parts) =>
          Writer(
            parts.written + name,
            Pattern.PositionalStruct(name, parts.value)
          ),
        Monad[GlobalsWriter].pure(_),
        parts => {
          // PatternCompiler accumulates a named splice in reverse order
          // when more items follow it. A trailing splice is already a tail.
          val needsReverse = forCodegen && parts.value.tails.exists {
            case Pattern.ListPart.NamedList(_) :: _ :: _ => true
            case _                                       => false
          }
          val refs =
            if (needsReverse)
              parts.written + ((
                PackageName.PredefName,
                PredefNames.reverse_List
              ))
            else parts.written
          Writer(refs, Pattern.ListPat(parts.value))
        }
      )
      .written
  }

  private def collectGlobalRefs[A](
      te: TypedExpr[A],
      forCodegen: Boolean
  ): Set[(PackageName, Identifier)] = {
    type GlobalsWriter[X] = Writer[Set[(PackageName, Identifier)], X]
    te.traverseUp[GlobalsWriter] {
      case g @ Global(p, i, _, _) =>
        Writer.tell(Set[(PackageName, Identifier)]((p, i))).as(g)
      case m @ Match(_, branches, _) =>
        Writer
          .tell(
            branches.foldMap { branch =>
              collectPatternGlobalRefs(branch.pattern, forCodegen) |
                branch.guardPattern
                  .foldMap(collectPatternGlobalRefs(_, forCodegen))
            }
          )
          .as(m)
      case notG =>
        Monad[GlobalsWriter].pure(notG)
    }.written
  }

  // Tree shaking runs before Matchless adds calls for pattern captures.
  private[bosatsu] def globalsForCodegen[A](
      te: TypedExpr[A]
  ): Set[(PackageName, Identifier)] =
    collectGlobalRefs(te, forCodegen = true)

  def usedGlobals[A](
      te: TypedExpr[A]
  ): State[Set[(PackageName, Identifier)], TypedExpr[A]] =
    State
      .modify[Set[(PackageName, Identifier)]](_ ++ te.globals)
      .as(te)
}
