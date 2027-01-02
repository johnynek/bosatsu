package dev.bosatsu.matchless

import cats.Eval
import cats.collections.HashMap
import cats.syntax.all.*
import dev.bosatsu.edn.{Edn, EdnCodec}
import dev.bosatsu.library
import org.typelevel.paiges.Doc
import scala.collection.mutable

/** The two root kinds are part of the format. In particular, a let inherits the
  * root kind of its body, but its initializers are always expressions.
  */
object MatchlessEdn {
  import Edn.*

  /** Unit needs no table. All other self-contained encodings preserve each
    * Global.from with a codec for the origin type.
    */
  sealed trait Origin[A] {
    def codec: EdnCodec[A]
  }
  object Origin {
    private[matchless] case object Unscoped extends Origin[Unit] {
      val codec: EdnCodec[Unit] = new EdnCodec[Unit] {
        def encode(a: Unit): Edn = ENil
        def decode(edn: Edn): Either[String, Unit] = edn match {
          case _: ENil.type => Right(())
          case _            => Left("expected nil for an unscoped origin")
        }
      }
    }
    final private[matchless] case class Table[A](codec: EdnCodec[A]) extends Origin[A]

    given unit: Origin[Unit] = Unscoped
    given fromCodec[A](using c: EdnCodec[A]): Origin[A] = Table(c)
    given int: Origin[Int] = Table(new EdnCodec[Int] {
      def encode(i: Int): Edn = ESymbol(i.toString)
      def decode(e: Edn): Either[String, Int] = e match {
        case ESymbol(s) => s.toIntOption.toRight(s"invalid Int origin: $s")
        case _          => Left("expected an Int origin")
      }
    })

    given scope: Origin[(library.Name, library.Version)] =
      Table(new EdnCodec[(library.Name, library.Version)] {
        def encode(a: (library.Name, library.Version)): Edn =
          EVector(List(EString(a._1.name), EString(a._2.render)))
        def decode(e: Edn): Either[String, (library.Name, library.Version)] =
          e match {
            case EVector(EString(name) :: EString(version) :: Nil) =>
              library.Version.parser
                .parseAll(version)
                .leftMap(_ => s"invalid library version: $version")
                .map(v => (library.Name(name), v))
            case _ => Left("expected [library-name version]")
          }
      })
  }

  private def codec[A, T](origin: Origin[A])(
      write: (MatchlessEncoder[A], T) => Eval[Edn],
      read: (MatchlessDecoder[A], Edn) => Eval[T]
  ): EdnCodec[T] = new EdnCodec[T] {
    override protected def layout(edn: Edn): Doc = MatchlessDoc(edn)

    def encode(value: T): Edn =
      origin match {
        case _: Origin.Unscoped.type =>
          write(new MatchlessEncoder(_ => 0), value).value
        case Origin.Table(c) =>
          // Use Edn's stack-safe Hash even for arbitrarily deep user codecs.
          // Keep insertion order separately from the hash table's iteration order.
          var indices = HashMap.empty[Edn, Int]
          val entries = List.newBuilder[Edn]
          val enc = new MatchlessEncoder[A](a => {
            val key = c.encode(a)
            indices.getOrElse(key, {
              val index = indices.size
              indices = indices.updated(key, index)
              entries += key
              index
            })
          })
          val body = write(enc, value).value
          if (indices.isEmpty) body
          else
            EList(
              List(ESymbol("with-origins"), EVector(entries.result()), body)
            )
      }

    def decode(edn: Edn): Either[String, T] =
      (origin, edn) match {
        case (
              Origin.Table(c),
              EList(ESymbol("with-origins") :: EVector(os) :: body :: Nil)
            ) if os.nonEmpty =>
          os.zipWithIndex
            .traverse { case (o, idx) =>
              c.decode(o).leftMap(err => s"origin[$idx]: $err")
            }
            .flatMap(as => MatchlessDecoder.run(as.toVector, true, body)(read))
        case (_, EList(ESymbol("with-origins") :: _)) =>
          Left("unexpected or malformed with-origins table")
        case (_: Origin.Unscoped.type, _) =>
          MatchlessDecoder.run[Unit, T](Vector(()), false, edn)(read)
        case (Origin.Table(_), _) =>
          MatchlessDecoder.run(Vector.empty[A], false, edn)(read)
      }
  }

  def exprCodec[A: Origin]: EdnCodec[Expr[A]] =
    codec(summon[Origin[A]])((enc, e) => enc.expr(e), (dec, e) => dec.expr(e))

  private[matchless] def bundleExprCodec[A: Origin](known: A => Boolean): EdnCodec[Expr[A]] =
    codec(summon[Origin[A]])((enc, e) => enc.expr(e), (dec, e) => dec.bundleExpr(e, known))

  def boolCodec[A: Origin]: EdnCodec[BoolExpr[A]] =
    codec(summon[Origin[A]])((enc, e) => enc.bool(e), (dec, e) => dec.bool(e))

  def parseExpr[A: Origin](text: String): Either[String, Expr[A]] =
    exprCodec[A].parse(text)

  def parseBool[A: Origin](text: String): Either[String, BoolExpr[A]] =
    boolCodec[A].parse(text)

  def exprDoc[A: Origin](expr: Expr[A]): Doc = exprCodec[A].toDoc(expr)
  def boolDoc[A: Origin](expr: BoolExpr[A]): Doc = boolCodec[A].toDoc(expr)

  private[bosatsu] def nameKey(name: Name): Edn =
    MatchlessEncoder.nameKey(name)

  /** For opaque origins keep one slot per occurrence. No equality or
    * serialization of user values is required.
    */
  private def indexed[A](
      write: MatchlessEncoder[A] => Eval[Edn]
  ): (Edn, Vector[A]) = {
    val origins = mutable.ArrayBuffer.empty[A]
    val body = write(new MatchlessEncoder[A](a => {
      origins += a
      origins.size - 1
    })).value
    (body, origins.toVector)
  }

  def encodeIndexed[A](e: Expr[A]): (Edn, Vector[A]) = indexed[A](_.expr(e))
  def encodeIndexed[A](b: BoolExpr[A]): (Edn, Vector[A]) = indexed[A](_.bool(b))

  def decodeIndexedExpr[A](
      body: Edn,
      origins: Vector[A]
  ): Either[String, Expr[A]] =
    MatchlessDecoder.run(origins, true, body)((d, e) => d.expr(e))

  def decodeIndexedBool[A](
      body: Edn,
      origins: Vector[A]
  ): Either[String, BoolExpr[A]] =
    MatchlessDecoder.run(origins, true, body)((d, e) => d.bool(e))
}
