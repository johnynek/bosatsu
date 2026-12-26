package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, PackageName}

/** Spike: the only representation that crosses the Matchless boundary is a
  * saturated global call. Positions are internal to one string search.
  */
object StringCursor {
  private[matchless] val enabled: Boolean =
    sys.props.get("bosatsu.cursorSpike").contains("true")

  val pack: PackageName = PackageName.parts("Bosatsu", "Compiler", "StringCursor")
  enum Op(val id: String, val arity: Int) derives CanEqual {
    case Prefix extends Op("prefix", 3)
    case Find extends Op("find", 3)
    case FindBefore extends Op("find_before", 4)
    case Ends extends Op("ends", 3)
    case After extends Op("after", 2)
    case Slice extends Op("slice", 3)
    case Tail extends Op("tail", 2)
    case Next extends Op("next", 2)

    val name: Identifier.Bindable = Identifier.synthetic(id)
    def call[A](from: A, a: CheapExpr[A], b: CheapExpr[A], more: CheapExpr[A]*): App[A] = {
      require(arity == more.length + 2)
      App(Global(from, pack, name), NonEmptyList(a, b :: more.toList))
    }
  }

  private val byName = Op.values.iterator.map(op => op.name -> op).toMap

  def unapply[A](e: Expr[A]): Option[(Op, List[Expr[A]])] = e match {
    case App(Global(_, `pack`, n), args) =>
      byName.get(n).filter(_.arity == args.length).map((_, args.toList))
    case _ => None
  }

  /** The search binds a signed position and branches on the miss sentinel.
    * Backends can fuse the test and avoid materializing a dead position.
    */
  object Checked {
    def unapply[A](b: BoolExpr[A]): Option[(LocalAnon, Op, List[Expr[A]], BoolExpr[A])] =
      b match {
        case LetBool(Left(id), StringCursor(op, args), body) =>
          val (test, rest) = body match {
            case And(t, r) => (t, r)
            case t => (t, TrueConst)
          }
          test match {
            case Compare(BuiltinCompareDomain.Int64Domain, `id`, CompareRel.Gte, LitInt64(0L)) =>
              Some((id, op, args, rest))
            case _ => None
          }
        case _ => None
      }
  }
}
