package dev.bosatsu.matchless

import cats.Eval
import cats.syntax.all.*
import dev.bosatsu.Identifier.Bindable
import org.scalacheck.Gen
import SplitProducts.Binding

/** Independently rename binders and their uses in the raw trees from
  * MatchlessEdnGen. Keep the original tree shape, even for redundant lets.
  */
private[matchless] final case class AlphaRename(first: Int, anonymousLets: Boolean) {
  def expr[A](e: Expr[A]): Expr[A] = new Rename(e).empty.expr(e).value
  def bool[A](b: BoolExpr[A]): BoolExpr[A] =
    new Rename(Always(b, Expr.UnitExpr)).empty.bool(b).value

  private final class Rename[A](root: Expr[A]) {
    private val names =
      Bindable.freshPrefixedSyntheticIterator(s"alpha_$first", ExprAnalysis.allNames(root))
    private val used =
      ExprTraversal.allLocalAnonIds(root) ++ ExprTraversal.allLocalAnonMutIds(root)
    private val ids = Iterator.iterate(first.toLong)(_ + 1L).filterNot(used)

    val empty: Env = Env(Map.empty, Map.empty)

    final case class Env(
        refs: Map[Capture, Capture],
        cells: Map[LocalAnonMut, LocalAnonMut]
    ) {
      private def ref(c: Capture): Capture = refs.getOrElse(c, c)
      private def cell(m: LocalAnonMut): LocalAnonMut = cells.getOrElse(m, m)

      private def bind(b: Binding): (Binding, Env) = {
        val next: Binding =
          if (anonymousLets) Left(LocalAnon(ids.next())) else Right(names.next())
        (next, copy(refs = refs.updated(SplitProducts.ref(b), SplitProducts.ref(next))))
      }

      private def bindCell(m: LocalAnonMut): (LocalAnonMut, Env) = {
        val next = LocalAnonMut(ids.next())
        (next, copy(cells = cells.updated(m, next)))
      }

      private def cheap(e: CheapExpr[A]): Eval[CheapExpr[A]] = Eval.defer {
        e match {
          case c: Capture => Eval.now(ref(c))
          case m: LocalAnonMut => Eval.now(cell(m))
          case g: GetEnumElement[A] => cheap(g.arg).map(a => g.copy(arg = a))
          case g: GetStructElement[A] => cheap(g.arg).map(a => g.copy(arg = a))
          case _: StaticAtom[A] => Eval.now(e)
        }
      }

      def expr(e: Expr[A]): Eval[Expr[A]] = Eval.defer {
        e match {
          case c: CheapExpr[A] => cheap(c)
          case _: ConsExpr => Eval.now(e)
          case Lambda(captures, rec, args, body) =>
            // Only the captures read the enclosing environment. Bind self
            // before the parameters so a later occurrence wins on shadowing.
            val self = rec.map(_ => names.next())
            val params = args.map(_ => names.next())
            val pairs = rec.zip(self).toList ::: args.toList.zip(params.toList)
            val inner = empty.copy(refs = pairs.map((x, y) => Local(x) -> Local(y)).toMap)
            inner.expr(body).map(Lambda(captures.map(ref), self, params, _))
          case Let(name, value, in) =>
            val (key, inner) = bind(name)
            (expr(value), inner.expr(in)).mapN(Let(key, _, _))
          case LetMut(m, in) =>
            val (key, inner) = bindCell(m)
            inner.expr(in).map(LetMut(key, _))
          case App(fn, args) => (expr(fn), args.traverse(expr)).mapN(App(_, _))
          case If(cond, yes, no) => (bool(cond), expr(yes), expr(no)).mapN(If(_, _, _))
          case Always(cond, in) => (bool(cond), expr(in)).mapN(Always(_, _))
          case WhileExpr(cond, effect, result) =>
            (bool(cond), expr(effect)).mapN(WhileExpr(_, _, cell(result)))
          case SwitchVariant(on, family, cases, default) =>
            val arms = cases.traverse { case (i, branch) => expr(branch).map(i -> _) }
            (cheap(on), arms, default.traverse(expr)).mapN(SwitchVariant(_, family, _, _))
          case s: StringSlice[A] => s.traverseInputs(cheap)
          case PrevNat(of) => expr(of).map(PrevNat(_))
        }
      }

      def bool(b: BoolExpr[A]): Eval[BoolExpr[A]] = Eval.defer {
        b match {
          case LetBool(name, value, in) =>
            val (key, inner) = bind(name)
            (expr(value), inner.bool(in)).mapN(LetBool(key, _, _))
          case LetMutBool(m, in) =>
            val (key, inner) = bindCell(m)
            inner.bool(in).map(LetMutBool(key, _))
          case SetMut(m, value) => expr(value).map(SetMut(cell(m), _))
          case And(l, r) => (bool(l), bool(r)).mapN(And(_, _))
          case Compare(d, l, op, r) => (cheap(l), cheap(r)).mapN(Compare(d, _, op, _))
          case EqualsNat(arg, nat) => cheap(arg).map(EqualsNat(_, nat))
          case CheckVariantSet(arg, tags, size, family) =>
            cheap(arg).map(CheckVariantSet(_, tags, size, family))
          case s: StringTest[A] => s.traverseInputs(cheap, cell)
          case TrueConst => Eval.now(TrueConst)
        }
      }
    }
  }
}

private[matchless] object AlphaRename {
  val gen: Gen[AlphaRename] =
    for {
      first <- Gen.choose(-10000, 10000)
      anon <- Gen.oneOf(false, true)
    } yield AlphaRename(first, anon)
}
