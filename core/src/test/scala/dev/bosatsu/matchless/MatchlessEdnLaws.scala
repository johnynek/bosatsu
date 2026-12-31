package dev.bosatsu.matchless

import cats.Eq
import dev.bosatsu.edn.{Edn, EdnCodec}

private[bosatsu] object MatchlessEdnLaws extends munit.Assertions {
  import MatchlessTreeDiff.Node

  def difference[A: Eq](left: Node[A], right: Node[A]): Option[String] =
    MatchlessTreeDiff(left, right)

  def exact[A: Eq](actual: Node[A], expected: Node[A]): Unit =
    difference(actual, expected).foreach(msg => fail(msg))

  def exact(actual: Edn, expected: Edn): Unit =
    assert(Eq[Edn].eqv(actual, expected), "EDN values differ")

  /** Compare the actual trees first. Only render EDN to explain a failure. */
  def assertExpr[A: MatchlessEdn.Origin: Eq](
      actual: Expr[A],
      expected: Expr[A]
  )(using
      munit.Location
  ): Unit =
    difference(actual, expected).foreach { msg =>
      val obtained = MatchlessEdn.exprDoc(actual).render(80)
      val wanted = MatchlessEdn.exprDoc(expected).render(80)
      failComparison(
        s"$msg\n\nObtained\n$obtained\n\nExpected\n$wanted",
        obtained,
        wanted
      )
    }

  def read[T](result: Either[String, T]): T = result match {
    case Right(value) => value
    case Left(error)  => fail(error)
  }

  def parse(text: String): Edn = Edn.parseAll(text) match {
    case Right(value) => value
    case Left(error)  => fail(s"cannot parse $text: $error")
  }

  private def check[A: Eq, T <: Node[A]](
      tree: T,
      width: Int,
      codec: EdnCodec[T],
      parseRoot: String => Either[String, T]
  ): Unit = {
    val data = codec.encode(tree)
    val text = codec.render(tree, width)
    def error(msg: String): Nothing = fail(s"$msg at width $width\n$text")
    def decode(result: Either[String, T]): T = result.fold(error, identity)
    def sameTree(actual: T): Unit =
      difference[A](actual, tree).foreach(error)
    def sameData(actual: Edn): Unit =
      if (!Eq[Edn].eqv(actual, data)) error("EDN values differ")

    sameTree(decode(codec.decode(data)))
    val parsed = parse(text)
    sameData(parsed)
    sameData(parse(codec.render(tree, 120)))
    val decoded = decode(codec.decode(parsed))
    sameTree(decoded)
    sameData(codec.encode(decoded))
    val decodedText = decode(parseRoot(text))
    sameTree(decodedText)
    assertEquals(codec.render(decodedText, width), text)
  }

  def expr[A: MatchlessEdn.Origin: Eq](tree: Expr[A], width: Int): Unit =
    check[A, Expr[A]](
      tree,
      width,
      MatchlessEdn.exprCodec[A],
      MatchlessEdn.parseExpr[A]
    )

  def bool[A: MatchlessEdn.Origin: Eq](tree: BoolExpr[A], width: Int): Unit =
    check[A, BoolExpr[A]](
      tree,
      width,
      MatchlessEdn.boolCodec[A],
      MatchlessEdn.parseBool[A]
    )
}
