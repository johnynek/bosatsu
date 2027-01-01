package dev.bosatsu.matchless

import Binders.Site
import dev.bosatsu.Identifier.Bindable
import org.scalacheck.Gen
import SplitProducts.Binding

/** Exercise alpha-equivalence even when renaming changes the kind of
  * an immutable let between named and anonymous.
  */
private[matchless] final case class AlphaRename(first: Int, anonymousLets: Boolean) {
  def expr[A](e: Expr[A]): Expr[A] = new Rename(e)(e)
  def bool[A](b: BoolExpr[A]): BoolExpr[A] =
    new Rename(Always(b, Expr.UnitExpr))(b)

  private final class Rename[A](root: Expr[A]) extends Binders.Rename[A] {
    private val names =
      Bindable.freshPrefixedSyntheticIterator(s"alpha_$first", ExprAnalysis.allNames(root))
    private val used =
      ExprTraversal.allLocalAnonIds(root) ++ ExprTraversal.allLocalAnonMutIds(root)
    private val ids = Iterator.iterate(first.toLong)(_ + 1L).filterNot(used)

    protected def name(n: Bindable, site: Site): Bindable = names.next()
    protected def id(i: Long): Long = ids.next()

    override protected def binding(n: Binding, site: Site): Binding =
      if (anonymousLets) Left(LocalAnon(ids.next())) else Right(names.next())
  }
}

private[matchless] object AlphaRename {
  val gen: Gen[AlphaRename] =
    for {
      first <- Gen.choose(-10000, 10000)
      anon <- Gen.oneOf(false, true)
    } yield AlphaRename(first, anon)
}
