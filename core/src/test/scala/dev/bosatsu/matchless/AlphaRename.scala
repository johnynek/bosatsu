package dev.bosatsu.matchless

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
      Bindable.prefixedSyntheticIterator(s"alpha_$first")
        .map(Name.fromBindable)
        .filterNot(ExprAnalysis.allNames(root))
    private val used =
      ExprTraversal.allLocalAnonIds(root) ++ ExprTraversal.allLocalAnonMutIds(root)
    private val ids = Iterator.iterate(first.toLong)(_ + 1L).filterNot(used)

    protected def name(n: Name): Name = names.next()
    protected def id(i: Long): Long = ids.next()

    override protected def binding(n: Binding): Binding =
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
