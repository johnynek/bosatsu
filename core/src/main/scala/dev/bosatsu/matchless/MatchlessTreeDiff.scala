package dev.bosatsu.matchless

import cats.Eq
import dev.bosatsu.{Identifier, Lit}
import dev.bosatsu.Identifier.Bindable

/** Compare the fields at each node and queue its children. Only the exact
  * comparison for round trips needs spelling differences and diagnostic paths.
  */
private[matchless] object MatchlessTreeDiff {
  type Node[A] = ExprOrBool[A]
  private type Path = List[String]

  def eqv[A: Eq](left: Node[A], right: Node[A]): Boolean =
    mismatch(left, right, exact = false).isEmpty

  def apply[A: Eq](left: Node[A], right: Node[A]): Option[String] =
    mismatch(left, right, exact = true).map { path =>
      val location = ("root" :: path.reverse).mkString(".")
      s"different constructors or fields at $location"
    }

  // Identifier equality intentionally equates some distinct spellings.
  private def sameSpelling(a: Bindable, b: Bindable): Boolean =
    (a, b) match {
      case (Identifier.Name(x), Identifier.Name(y))             => x == y
      case (Identifier.Operator(x), Identifier.Operator(y))     => x == y
      case (Identifier.Synthetic(x), Identifier.Synthetic(y))   => x == y
      case (Identifier.Backticked(x), Identifier.Backticked(y)) => x == y
      case _                                                    => false
    }

  private def mismatch[A: Eq](
      left: Node[A],
      right: Node[A],
      exact: Boolean
  ): Option[Path] = {
    def name(a: Bindable, b: Bindable): Boolean =
      if (exact) sameSpelling(a, b) else a == b

    def binder(
        a: Either[LocalAnon, Bindable],
        b: Either[LocalAnon, Bindable]
    ): Boolean = (a, b) match {
      case (Left(x), Left(y))   => x.ident == y.ident
      case (Right(x), Right(y)) => name(x, y)
      case _                    => false
    }

    var pending: List[(Node[A], Node[A], Path)] = (left, right, Nil) :: Nil

    def compare(x: Node[A], y: Node[A], path: Path): Boolean = {
      def matches(test: PartialFunction[Node[A], Boolean]): Boolean =
        test.applyOrElse(y, _ => false)

      inline def child(inline label: String, a: Node[A], b: Node[A]): Unit =
        pending = (a, b, if (exact) label :: path else Nil) :: pending

      def children(
          label: String,
          as: List[Expr[A]],
          bs: List[Expr[A]]
      ): Boolean =
        as.length == bs.length && {
          as.lazyZip(bs).zipWithIndex.foreach { case ((a, b), i) =>
            child(s"$label[$i]", a, b)
          }
          true
        }

      // Match the left node exhaustively, including constructors with no
      // children. The right node must have the same constructor.
      x match {
        case Global(a, p, n) =>
          matches { case Global(b, q, m) =>
            Eq[A].eqv(a, b) && name(n, m) &&
            (if (exact) p.parts.toList == q.parts.toList else p == q)
          }
        case Local(a)        => matches { case Local(b) => name(a, b) }
        case LocalAnon(a)    => matches { case LocalAnon(b) => a == b }
        case LocalAnonMut(a) => matches { case LocalAnonMut(b) => a == b }
        case ClosureSlot(a)  => matches { case ClosureSlot(b) => a == b }
        case Literal(a) => matches { case Literal(b) => Lit.eqLit.eqv(a, b) }
        case _: CursorZero.type => matches { case _: CursorZero.type => true }
        case MakeStruct(a)      => matches { case MakeStruct(b) => a == b }
        case MakeEnum(t, a, f)  =>
          matches { case MakeEnum(u, b, g) =>
            t == u && a == b && f == g
          }
        case _: ZeroNat.type      => matches { case _: ZeroNat.type => true }
        case _: SuccNat.type      => matches { case _: SuccNat.type => true }
        case StringSlice(a, i, j) =>
          matches { case StringSlice(b, k, l) =>
            children("slice", a :: i :: j.toList, b :: k :: l.toList)
          }
        case StringNext(mode, a, i, ch, end) =>
          matches { case StringNext(m, b, j, c, next) =>
            mode == m && ch == c && end == next && children(
              "next",
              List(a, i),
              List(b, j)
            )
          }
        case StringFind(mode, a, i, j, lit, at, end) =>
          matches { case StringFind(m, b, k, l, other, x, y) =>
            mode == m && lit == other && at == x && end == y &&
            children("find", a :: i :: j.toList, b :: k :: l.toList)
          }
        case PrevNat(a) =>
          matches { case PrevNat(b) =>
            child("prev", a, b)
            true
          }
        case GetStructElement(a, i, n) =>
          matches { case GetStructElement(b, j, m) =>
            child("struct", a, b)
            i == j && n == m
          }
        case GetEnumElement(a, t, i, n, f) =>
          matches { case GetEnumElement(b, u, j, m, g) =>
            child("enum", a, b)
            t == u && i == j && n == m && f == g
          }
        case App(f, as) =>
          matches { case App(g, bs) =>
            child("callee", f, g)
            children("arg", as.toList, bs.toList)
          }
        case Lambda(cs, rec, as, a) =>
          matches { case Lambda(ds, self, bs, b) =>
            child("lambda.body", a, b)
            rec.toList.corresponds(self.toList)(name) &&
            as.toList.corresponds(bs.toList)(name) && children(
              "capture",
              cs,
              ds
            )
          }
        case Let(n, v, a) =>
          matches { case Let(m, w, b) =>
            child("let.body", a, b)
            child("let.value", v, w)
            binder(n, m)
          }
        case LetMut(n, a) =>
          matches { case LetMut(m, b) =>
            child("let-mut.body", a, b)
            n.ident == m.ident
          }
        case If(c, t, f) =>
          matches { case If(d, u, g) =>
            child("if.else", f, g)
            child("if.then", t, u)
            child("if.condition", c, d)
            true
          }
        case SwitchVariant(a, fam, arms, default) =>
          matches { case SwitchVariant(b, other, branches, fallback) =>
            child("case.selector", a, b)
            fam == other && arms.toList.corresponds(branches.toList) {
              case ((i, v), (j, w)) =>
                child(s"case[$i]", v, w)
                i == j
            } && children("case.default", default.toList, fallback.toList)
          }
        case Always(c, a) =>
          matches { case Always(d, b) =>
            child("always.body", a, b)
            child("always.condition", c, d)
            true
          }
        case WhileExpr(c, a, n) =>
          matches { case WhileExpr(d, b, m) =>
            child("while.effect", a, b)
            child("while.condition", c, d)
            n.ident == m.ident
          }
        case _: TrueConst.type     => matches { case _: TrueConst.type => true }
        case Compare(dom, a, r, b) =>
          matches { case Compare(other, c, s, d) =>
            child("compare.right", b, d)
            child("compare.left", a, c)
            dom == other && r == s
          }
        case EqualsNat(a, n) =>
          matches { case EqualsNat(b, m) =>
            child("nat", a, b)
            n.isZero == m.isZero
          }
        case CheckVariantSet(a, ts, n, f) =>
          matches { case CheckVariantSet(b, us, m, g) =>
            child("variant-set", a, b)
            ts.toList == us.toList && n == m && f == g
          }
        case And(a, b) =>
          matches { case And(c, d) =>
            child("and.right", b, d)
            child("and.left", a, c)
            true
          }
        case SetMut(n, a) =>
          matches { case SetMut(m, b) =>
            child("set.value", a, b)
            n.ident == m.ident
          }
        case LetBool(n, v, a) =>
          matches { case LetBool(m, w, b) =>
            child("let-bool.body", a, b)
            child("let-bool.value", v, w)
            binder(n, m)
          }
        case LetMutBool(n, a) =>
          matches { case LetMutBool(m, b) =>
            child("let-mut-bool.body", a, b)
            n.ident == m.ident
          }
      }
    }

    while (pending.nonEmpty) {
      val (a, b, path) = pending.head
      pending = pending.tail
      // Multiple tags often share the same default subtree.
      if ((a ne b) && !compare(a, b, path)) return Some(path)
    }
    None
  }
}
