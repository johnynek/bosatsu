package dev.bosatsu.matchless

import cats.{Hash, Order}
import dev.bosatsu.{Identifier, Operators}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.edn.Edn.ESymbol
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop.forAll

private[bosatsu] object TestName {
  def apply(key: String): Name =
    Name.parse(key).getOrElse(sys.error(s"invalid Matchless key $key"))

  def unapply(name: Name): Some[String] = Some(name.asString)
}

class NameTest extends munit.ScalaCheckSuite {
  private val sourceText = Gen.oneOf(
    Arbitrary.arbitrary[String],
    Gen.oneOf("", "x", "two words", "two_words", "_tmp", "__", "nil", "true", "λ👋", "op_plus"),
    Gen.nonEmptyListOf(Gen.oneOf(Operators.multiToks)).map(_.mkString),
    for {
      prefix <- Gen.oneOf("op__", "q__", "__")
      tail <- Gen.oneOf("plus", "x", "_", "op____plus", "two_W_words")
    } yield prefix + tail
  )

  private val sourceName: Gen[Bindable] = sourceText.flatMap { s =>
    Gen.oneOf(
      Identifier.Name(s), Identifier.Operator(s), Identifier.Backticked(s), Identifier.Synthetic(s)
    )
  }

  property("Matchless keys round-trip every Bindable identity") {
    forAll(sourceName) { name =>
      val key = Name.fromBindable(name)
      assertEquals(Name.parse(key.asString), Some(key))
      val decoded = Name.decode(key)
      assertEquals(decoded, Some(name))
      assertEquals(decoded.map(Name.fromBindable), Some(key))
      MatchlessEdnLaws.exact(MatchlessEdn.nameKey(key), ESymbol(key.asString))
    }
  }

  property("direct string equality agrees with source identity including aliases") {
    forAll(sourceName, sourceName) { (left, right) =>
      val key = Name.fromBindable(left).asString
      List(
        right,
        Identifier.Backticked(left.asString),
        Identifier.Synthetic(left.asString),
        Identifier.Name(key)
      ).foreach { other =>
        assertEquals(key == Name.fromBindable(other).asString, left == other)
      }
    }
  }

  property("fresh local names remain literal keys with string ordering and hashing") {
    forAll(sourceName, sourceName, Gen.posNum[Long]) { (source, other, index) =>
      val fresh = Name.fromBindable(source).withSuffix(index)
      val key = Name.fromBindable(other)
      assertEquals(Name.parse(fresh.asString), Some(fresh))
      assertEquals(Hash[Name].hash(fresh), Hash[String].hash(fresh.asString))
      assertEquals(
        Order[Name].compare(fresh, key),
        Order[String].compare(fresh.asString, key.asString)
      )
      MatchlessEdnLaws.exact(MatchlessEdn.nameKey(fresh), ESymbol(fresh.asString))
    }
  }

  test("malformed and noncanonical keys do not decode") {
    List("op__", "op__bad", "op__plus_", "q__x", "q___", "true").foreach { text =>
      assertEquals(Name.parse(text).flatMap(Name.decode), None)
    }
    assertEquals(Name.parse("__x_").flatMap(Name.decode), None)
  }
}
