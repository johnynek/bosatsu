package dev.bosatsu.matchless

import cats.{Hash, Order}
import Name.NameOrId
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

  property("names and anonymous IDs are disjoint and fold into their own branch") {
    def branch(key: NameOrId): Either[Name, Long] =
      Name.fold[Either[Name, Long]](key)(Left(_), Right(_))

    forAll(sourceName, Arbitrary.arbitrary[Long]) { (source, id) =>
      val name = Name.fromBindable(source)
      assertEquals(Set[NameOrId](name, id).size, 2)
      assertEquals(branch(name), Left(name))
      assertEquals(branch(id), Right(id))
    }
  }

  property("fresh local names remain literal keys with string ordering and hashing") {
    forAll(sourceName, sourceName, Arbitrary.arbitrary[Long]) { (source, other, index) =>
      val stem = Name.fromBindable(source)
      val fresh = stem.withSuffix(index)
      assertEquals(fresh.splitSuffix, Some((stem, index)))
      assertEquals(fresh.nextSuffix, stem.withSuffix(index + 1L))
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

  property("splitting and reattaching a suffix preserves the exact key") {
    val keys = for {
      source <- sourceName
      tail <- Gen.oneOf(
        Gen.numStr, Gen.alphaNumStr, Gen.const("0"), Gen.const("01"),
        Gen.const("18446744073709551615"), Gen.const("18446744073709551616")
      )
    } yield TestName(Name.fromBindable(source).asString + "_" + tail)
    forAll(keys) { key =>
      key.splitSuffix match {
        case Some((stem, index)) => assertEquals(stem.withSuffix(index), key)
        case None                => assertEquals(key.nextSuffix, key.withSuffix(1L))
      }
    }
  }

  test("suffixes use the unsigned Long range and require a valid stem") {
    val x = TestName("x")
    List("x", "_1", "__1", "nil_1", "x_", "x_01", "x_1a", "x_18446744073709551616")
      .foreach { text =>
        val name = TestName(text)
        assertEquals(name.splitSuffix, None)
        assertEquals(name.nextSuffix, name.withSuffix(1L))
      }
    assertEquals(x.withSuffix(0L).nextSuffix, TestName("x_1"))
    assertEquals(x.withSuffix(Long.MaxValue).nextSuffix, TestName("x_9223372036854775808"))
    assertEquals(x.withSuffix(-1L).splitSuffix, Some((x, -1L)))
    assertEquals(x.withSuffix(-1L).nextSuffix, TestName("x_0"))
  }

  test("malformed and noncanonical keys do not decode") {
    List("op__", "op__bad", "op__plus_", "q__x", "q___", "true").foreach { text =>
      assertEquals(Name.parse(text).flatMap(Name.decode), None)
    }
    assertEquals(Name.parse("__x_").flatMap(Name.decode), None)
  }
}
