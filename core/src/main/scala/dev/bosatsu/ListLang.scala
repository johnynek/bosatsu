package dev.bosatsu

import cats.{Apply, Functor, Id}
import cats.data.NonEmptyList
import Parser.{maybeSpacesAndCommentLines, spacesAndCommentLines}
import org.typelevel.paiges.{Doc, Document}
import cats.parse.{Parser => P, Parser0 => P0}

import cats.implicits._

/** Represents the list construction sublanguage A is the expression type, B is
  * the pattern type for bindings
  */
sealed abstract class ListLang[F[_], A, +B]
object ListLang {
  sealed abstract class SpliceOrItem[A] {
    def value: A

    def map[B](fn: A => B): SpliceOrItem[B]
    def traverse[F[_]: Functor, B](fn: A => F[B]): F[SpliceOrItem[B]]

  }
  object SpliceOrItem {
    case class Splice[A](value: A) extends SpliceOrItem[A] {
      def map[B](fn: A => B): Splice[B] = Splice(fn(value))
      def traverse[F[_]: Functor, B](fn: A => F[B]): F[SpliceOrItem[B]] =
        Functor[F].map(fn(value))(Splice(_))
    }
    case class Item[A](value: A) extends SpliceOrItem[A] {
      def map[B](fn: A => B): Item[B] = Item(fn(value))
      def traverse[F[_]: Functor, B](fn: A => F[B]): F[SpliceOrItem[B]] =
        Functor[F].map(fn(value))(Item(_))
    }

    def parser[A](pa: P[A]): P[SpliceOrItem[A]] =
      (P.char('*') *> pa)
        .map(Splice(_))
        .orElse(pa.map(Item(_)))

    implicit def document[A](implicit
        A: Document[A]
    ): Document[SpliceOrItem[A]] =
      Document.instance[SpliceOrItem[A]] {
        case Splice(a) => Doc.char('*') + A.document(a)
        case Item(a)   => A.document(a)
      }
  }

  case class KVPair[A](key: A, value: A) {
    def map[B](fn: A => B): KVPair[B] = KVPair(fn(key), fn(value))
    def traverse[F[_]: Apply, B](fn: A => F[B]): F[KVPair[B]] =
      Apply[F].map2(fn(key), fn(value))(KVPair(_, _))
  }

  object KVPair {
    private val sep: Doc = Doc.text(": ")

    /** The `: value` that follows a key. The space before the `:` is given
      * back if there is no `:`, so a caller can try something else after the
      * key.
      */
    def valueParser[A](p: P[A]): P[A] =
      maybeSpacesAndCommentLines.with1.soft *> P.char(
        ':'
      ) *> maybeSpacesAndCommentLines *> p

    def parser[A](p: P[A]): P[KVPair[A]] =
      (p ~ valueParser(p)).map { case (k, v) => KVPair(k, v) }

    implicit def document[A](implicit A: Document[A]): Document[KVPair[A]] =
      Document.instance[KVPair[A]] { case KVPair(k, v) =>
        A.document(k) + sep + A.document(v)
      }
  }

  case class Cons[F[_], A](items: List[F[A]]) extends ListLang[F, A, Nothing]
  case class Comprehension[F[_], A, B](
      expr: F[A],
      binding: B,
      in: A,
      filter: Option[A]
  ) extends ListLang[F, A, B]

  /** A literal with at least one element: one or more items, or a
    * comprehension. The body of a set literal is one, because `{}` is the
    * empty dictionary and no other spelling makes an empty set.
    */
  enum NonEmpty[F[_], A, +B] {
    case Items[F[_], A](items: NonEmptyList[F[A]])
        extends NonEmpty[F, A, Nothing]
    case Comp[F[_], A, B](comprehension: Comprehension[F, A, B])
        extends NonEmpty[F, A, B]

    def toListLang: ListLang[F, A, B] =
      this match {
        case Items(items)        => Cons(items.toList)
        case Comp(comprehension) => comprehension
      }
  }

  private val ws = maybeSpacesAndCommentLines
  private val comma = ws.with1.soft *> P.char(',') <* ws

  def parser[A, B](
      pa: P[A],
      psrc: P[A],
      pbind: P[B]
  ): P[ListLang[SpliceOrItem, A, B]] = {
    val body =
      nonEmptyParser(SpliceOrItem.parser(pa), psrc, pbind, comma.?.void, P.unit)
    (P.char('[') *> ws *> body.? <* ws <* P.char(']'))
      .map(_.fold[ListLang[SpliceOrItem, A, B]](Cons(Nil))(_._1))
  }

  /** What a `{ ... }` literal holds. A literal has dictionary entries or set
    * elements, never both, and `{}` is the empty dictionary.
    */
  enum Braces[A, +B] {
    case OfDict(entries: ListLang[KVPair, A, B])
    case OfSet(elements: NonEmpty[Id, A, B])
  }

  /** Parses a `{ ... }` literal and its optional trailing `..base`. The first
    * element decides the kind: a `:` after it makes a dictionary, and anything
    * else makes a set. Later elements must have the same form.
    */
  def bracesParser[A, B](
      pa: P[A],
      psrc: P[A],
      pbind: P[B]
  ): P[(Braces[A, B], Option[A])] = {
    val base = P.string("..") *> !P.char('.') *> ws *> pa <* comma.?
    val afterItems = (comma *> base.?).?.map(_.flatten)
    val afterComp = (comma *> base).?

    // The first element is parsed once and handed to whichever of these
    // matches what follows it, so choosing between a dictionary and a set
    // never parses an expression twice.
    val dictRest: P[A => (Braces[A, B], Option[A])] =
      (KVPair.valueParser(pa) ~
        listRest(KVPair.parser(pa), psrc, pbind, afterItems, afterComp))
        .map { case (value, (build, suffix)) =>
          (key: A) => (Braces.OfDict(build(KVPair(key, value))), suffix)
        }
    val setRest: P0[A => (Braces[A, B], Option[A])] =
      restParser[Id, A, B, NonEmpty[Id, A, B], Option[A]](
        pa,
        psrc,
        pbind,
        afterItems,
        afterComp
      )(
        (head, tail) => NonEmpty.Items[Id, A](NonEmptyList(head, tail)),
        comp => NonEmpty.Comp(comp)
      )
        .map { case (build, suffix) =>
          (item: A) => (Braces.OfSet(build(item)), suffix)
        }
    val body = (pa ~ dictRest.orElse(setRest)).map { case (a, fn) => fn(a) }

    (P.char('{') *> ws *> body.? <* ws <* P.char('}'))
      .map(_.getOrElse((Braces.OfDict(Cons[KVPair, A](Nil)), None)))
  }

  // A list literal with at least one element: the element, then whatever
  // listRest accepts after it.
  private def nonEmptyParser[F[_], A, B, T](
      fa: P[F[A]],
      pa: P[A],
      pbind: P[B],
      afterItems: P0[T],
      afterComp: P0[T]
  ): P[(ListLang[F, A, B], T)] =
    (fa ~ listRest(fa, pa, pbind, afterItems, afterComp))
      .map { case (head, (build, suffix)) => (build(head), suffix) }

  // restParser for a list or a dictionary, whose literal may also be empty.
  private def listRest[F[_], A, B, T](
      fa: P[F[A]],
      pa: P[A],
      pbind: P[B],
      afterItems: P0[T],
      afterComp: P0[T]
  ): P0[(F[A] => ListLang[F, A, B], T)] =
    restParser[F, A, B, ListLang[F, A, B], T](
      fa,
      pa,
      pbind,
      afterItems,
      afterComp
    )((head, tail) => Cons(head :: tail), comp => comp)

  // What may follow the first element: a comprehension over it, or more
  // elements. The result builds the whole literal from that first element,
  // so the first element is parsed only once: with `fromItems` when more
  // elements follow it, or none, and with `fromComp` for a comprehension. A
  // comma that no element follows is left for the suffix, which is how
  // `..base` comes after one.
  private def restParser[F[_], A, B, L, T](
      fa: P[F[A]],
      pa: P[A],
      pbind: P[B],
      afterItems: P0[T],
      afterComp: P0[T]
  )(
      fromItems: (F[A], List[F[A]]) => L,
      fromComp: Comprehension[F, A, B] => L
  ): P0[(F[A] => L, T)] = {
    val consTail = (comma.soft *> fa).rep0.map { tail =>
      (a: F[A]) => fromItems(a, tail)
    }

    val filterExpr = P.string("if") *> spacesAndCommentLines *> pa

    val comp =
      (
        P.string(
          "for"
        ) *> spacesAndCommentLines *> pbind <* maybeSpacesAndCommentLines,
        P.string(
          "in"
        ) *> spacesAndCommentLines *> pa <* maybeSpacesAndCommentLines,
        filterExpr.?
      )
        .mapN((b, i, f) => (e: F[A]) => fromComp(Comprehension(e, b, i, f)))

    ((spacesAndCommentLines.soft *> comp) ~ afterComp)
      .orElse(consTail ~ afterItems)
  }

  def genDocument[F[_], A, B](left: Doc, right: Doc)(implicit
      F: Document[F[A]],
      A: Document[A],
      B: Document[B]
  ): Document[ListLang[F, A, B]] =
    Document.instance[ListLang[F, A, B]] {
      case Cons(items) =>
        left + Doc.intercalate(Doc.text(", "), items.map(F.document(_))) +
          right
      case Comprehension(e, b, i, f) =>
        val filt = f match {
          case None    => Doc.empty
          case Some(e) => Doc.text(" if ") + A.document(e)
        }
        left + F.document(e) + Doc.text(" for ") +
          B.document(b) + Doc.text(" in ") +
          A.document(i) + filt +
          right
    }

  implicit def document[A, B](implicit
      A: Document[A],
      B: Document[B]
  ): Document[ListLang[SpliceOrItem, A, B]] =
    genDocument[SpliceOrItem, A, B](Doc.char('['), Doc.char(']'))

  // The closing brace of a dict or set literal, after its `..base` if any.
  private def closeBrace(update: Option[Doc]): Doc =
    update.fold(Doc.empty)(Doc.text(", ") + _) + Doc.char('}')

  def documentDict[A, B](update: Option[Doc])(implicit
      A: Document[A],
      B: Document[B]
  ): Document[ListLang[KVPair, A, B]] =
    genDocument[KVPair, A, B](Doc.char('{'), closeBrace(update))

  def documentSet[A, B](update: Option[Doc])(implicit
      A: Document[A],
      B: Document[B]
  ): Document[NonEmpty[Id, A, B]] = {
    val body =
      genDocument[Id, A, B](Doc.char('{'), closeBrace(update))(using A, A, B)
    Document.instance(set => body.document(set.toListLang))
  }
}
