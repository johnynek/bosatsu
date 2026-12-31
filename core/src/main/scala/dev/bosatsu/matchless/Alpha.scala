package dev.bosatsu.matchless

import cats.{Eq, Hash}
import dev.bosatsu.Identifier.Bindable
import scala.util.hashing.MurmurHash3

/** Equality up to renaming bound variables, including the choice between
  * named and anonymous immutable lets. Free names and IDs retain their
  * identity. Select these hashes explicitly so the structural Order remains
  * the usual Eq for Matchless.
  */
object Alpha {
  def exprHash[A: Hash]: Hash[Expr[A]] = instance[A, Expr[A]]
  def boolHash[A: Hash]: Hash[BoolExpr[A]] = instance[A, BoolExpr[A]]

  def eqv[A: Eq](left: ExprOrBool[A], right: ExprOrBool[A]): Boolean =
    preorder(left).corresponds(preorder(right)) {
      case (Global(a, p, n), Global(b, q, m)) =>
        p == q && n == m && Eq[A].eqv(a, b)
      case (a: Header, b: Header) => a == b
      case _                      => false
    }

  private def instance[A: Hash, T <: ExprOrBool[A]]: Hash[T] = new Hash[T] {
    def eqv(left: T, right: T): Boolean = Alpha.eqv[A](left, right)

    def hash(root: T): Int = {
      var h = MurmurHash3.seqSeed
      var count = 0
      preorder[A](root).foreach { node =>
        val field = node match {
          case Global(a, p, n) =>
            MurmurHash3.mix(MurmurHash3.mix(Hash[A].hash(a), p.hashCode), n.hashCode)
          case header: Header => header.hashCode
        }
        h = MurmurHash3.mix(h, field)
        count += 1
      }
      MurmurHash3.finalizeHash(h, count)
    }
  }

  private type Variable = Local | LocalAnon | LocalAnonMut

  // Nesting depth gives each live binder a level, even when a name is
  // rebound. Using the map size instead would conflate two levels after
  // shadowing. Free references have a separate representation.
  private case class Scope(depth: Int, levels: Map[Variable, Int]) {
    def bind(v: Variable): Scope = Scope(depth + 1, levels.updated(v, depth))
    def bindLet(name: Either[LocalAnon, Bindable]): Scope =
      bind(name.fold(identity, Local(_)))

    def ref(v: Variable): Header =
      levels.get(v) match {
        case Some(i) => Header.Bound(i)
        case None    => Header.Free(v)
      }
  }
  private val empty = Scope(0, Map.empty)

  // Every header determines its child count. Only Global contains an A,
  // so keep it separate and always use the supplied Eq/Hash for its origin.
  private enum Header derives CanEqual {
    case Bound(level: Int)
    case Free(variable: Variable)
    case Leaf(value: ClosureSlot | Literal | ConsExpr | CursorZero.type)
    case Fn(captures: Int, recursive: Boolean, arity: Int)
    case Call(arity: Int)
    case Bind, BindCell, BindBool, BindBoolCell
    case Loop, Branch, Assert, Prev, True, Both, Write
    case Switch(family: List[Int], tags: List[Int], hasDefault: Boolean)
    case EnumField(tag: Int, index: Int, size: Int, family: List[Int])
    case StructField(index: Int, size: Int)
    case Slice(hasEnd: Boolean)
    case Find(mode: StringFindMode, hasLimit: Boolean, lit: String, at: Boolean, end: Boolean)
    case Next(mode: StringNextMode, char: Boolean, end: Boolean)
    case Test(domain: BuiltinCompareDomain, rel: CompareRel)
    case Nat(isZero: Boolean)
    case Tags(tags: List[Int], size: Option[Int], family: List[Int])
  }

  // Stream the same normal form for hashing and comparison. Queue each
  // child with its own scope so siblings never see one another's bindings.
  private def preorder[A](root: ExprOrBool[A]): Iterator[Header | Global[A]] =
    new Iterator[Header | Global[A]] {
      private var pending: List[(ExprOrBool[A], Scope)] = (root, empty) :: Nil

      def hasNext: Boolean = pending.nonEmpty

      def next(): Header | Global[A] = {
        val (node, scope) = pending.head
        pending = pending.tail

        def push(child: ExprOrBool[A]): Unit =
          pending = (child, scope) :: pending
        def body(child: ExprOrBool[A], inner: Scope): Unit =
          pending = (child, inner) :: pending

        node match {
          case g: Global[A] => g
          case v: Variable => scope.ref(v)
          case v @ (_: ClosureSlot | _: Literal | _: ConsExpr | _: CursorZero.type) =>
            Header.Leaf(v)
          case Lambda(captures, rec, args, expr) =>
            // Captures are read here. The body starts a new frame with
            // its own slots, recursive name and parameters, in that order.
            val self = rec.fold(empty)(n => empty.bind(Local(n)))
            body(expr, args.foldLeft(self)((s, n) => s.bind(Local(n))))
            captures.reverseIterator.foreach(push)
            Header.Fn(captures.length, rec.isDefined, args.length)
          case App(fn, args) =>
            args.toList.reverseIterator.foreach(push)
            push(fn)
            Header.Call(args.length)
          case Let(name, value, in) =>
            body(in, scope.bindLet(name))
            push(value)
            Header.Bind
          case LetBool(name, value, in) =>
            body(in, scope.bindLet(name))
            push(value)
            Header.BindBool
          case LetMut(cell, in) =>
            body(in, scope.bind(cell))
            Header.BindCell
          case LetMutBool(cell, in) =>
            body(in, scope.bind(cell))
            Header.BindBoolCell
          case WhileExpr(cond, effect, result) =>
            push(result)
            push(effect)
            push(cond)
            Header.Loop
          case If(cond, yes, no) =>
            push(no)
            push(yes)
            push(cond)
            Header.Branch
          case SwitchVariant(on, family, cases, default) =>
            default.foreach(push)
            cases.toList.reverseIterator.foreach(c => push(c._2))
            push(on)
            Header.Switch(family, cases.toList.map(_._1), default.isDefined)
          case Always(cond, expr) =>
            push(expr)
            push(cond)
            Header.Assert
          case PrevNat(of) =>
            push(of)
            Header.Prev
          case GetEnumElement(arg, tag, index, size, family) =>
            push(arg)
            Header.EnumField(tag, index, size, family)
          case GetStructElement(arg, index, size) =>
            push(arg)
            Header.StructField(index, size)
          case StringSlice(s, i, j) =>
            j.foreach(push)
            push(i)
            push(s)
            Header.Slice(j.isDefined)
          case StringFind(mode, s, i, limit, lit, at, end) =>
            end.foreach(push)
            at.foreach(push)
            limit.foreach(push)
            push(i)
            push(s)
            Header.Find(mode, limit.isDefined, lit, at.isDefined, end.isDefined)
          case StringNext(mode, s, i, ch, end) =>
            end.foreach(push)
            ch.foreach(push)
            push(i)
            push(s)
            Header.Next(mode, ch.isDefined, end.isDefined)
          case Compare(domain, l, rel, r) =>
            push(r)
            push(l)
            Header.Test(domain, rel)
          case EqualsNat(arg, nat) =>
            push(arg)
            Header.Nat(nat.isZero)
          case CheckVariantSet(arg, tags, size, family) =>
            push(arg)
            Header.Tags(tags.toList, size, family)
          case And(l, r) =>
            push(r)
            push(l)
            Header.Both
          case SetMut(cell, value) =>
            push(value)
            push(cell)
            Header.Write
          case _: TrueConst.type => Header.True
        }
      }
    }
}
