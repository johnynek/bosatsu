package dev.bosatsu

import cats.Hash
import cats.data.NonEmptyList
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll
import BosatsuInt.toBigInteger
import EqCompare.given
import rankn.Type
import Value._

class ValueTest extends munit.ScalaCheckSuite {
  import GenValue.genValue

  override def scalaCheckTestParameters =
    // PropertyCheckConfiguration(minSuccessful = 5000)
    super.scalaCheckTestParameters.withMinSuccessfulTests(500)

  // Rebuilds every struct and enum in v, so that no array is shared.
  private def copy(v: Value): Value =
    v match {
      case s: SumValue =>
        SumValue(
          s.variant,
          ProductValue.fromList(s.value.fields.toList.map(copy))
        )
      case p: ProductValue => ProductValue.fromList(p.fields.toList.map(copy))
      case other           => other
    }

  private def same(left: Value, right: Value): Boolean =
    Hash[Value].eqv(left, right)

  test("Show has the shape of the value") {
    assertEquals(
      Tuple(VInt(1), VOption.some(Str("a")), UnitValue, FnValue.identity).show,
      "ProductValue(ExternalValue(1),SumValue(1, ProductValue(ExternalValue(a)))," +
        "ProductValue(),FnValue)"
    )
    forAll(Gen.choose(0, 1024), GenValue.genProd) { (i, p) =>
      assertEquals(SumValue(i, p).show, s"SumValue($i, ${p.show})")
    }
  }

  test("values are equal, with equal hashes, if their fields are") {
    val sameFields = forAll(genValue) { v =>
      val copied = copy(v)
      assert(same(copied, v))
      assertEquals(Hash[Value].hash(copied), Hash[Value].hash(v))
    }
    val different = forAll(genValue, genValue) { (v1, v2) =>
      if (same(v1, v2)) assertEquals(v1.show, v2.show)
      assert(!same(Tuple(v1), SumValue(0, Tuple(v1))))
      assert(!same(Tuple(v1), Tuple(v1, v2)))
      assert(!same(SumValue(1, Tuple(v1)), SumValue(2, Tuple(v1))))
      assertEquals(same(Tuple(v1), Tuple(v2)), same(v1, v2))
      assertEquals(
        same(SumValue(1, Tuple(v1)), SumValue(1, Tuple(v2))),
        same(v1, v2)
      )
    }

    assert(!same(FnValue.identity, FnValue.fn1(a => a)))
    Prop.all(sameFields, different)
  }

  test("code that depends on the representation does not compile") {
    assertNoDiff(compileErrors("Hash[Value].eqv(True, False)"), "")
    assert(compileErrors("True == False").contains("cannot be compared"))
    assert(
      compileErrors("(True: Value) == (False: Value)").contains(
        "cannot be compared"
      )
    )
    assert(compileErrors("ExternalValue(new Array[Byte](1))").nonEmpty)
    assert(compileErrors("val a: Array[AnyRef] = UnitValue").contains("Found"))
    assert(compileErrors("val s: SumValue = UnitValue").contains("Found"))
    assert(compileErrors("val v: Value = Variant(0)").contains("Found"))
    assert(compileErrors("""val v: Value = "text"""").contains("Found"))
    // fields is the struct's own array
    assertNoDiff(compileErrors("ProductValue.single(True).fields(0)"), "")
    assert(
      compileErrors("ProductValue.single(True).fields(0) = False")
        .contains("update is not a member")
    )
  }

  test("each value matches the pattern for one shape") {
    forAll(genValue) { v =>
      val shapes = List(
        v match { case _: SumValue => true; case _ => false },
        v match { case _: ProductValue => true; case _ => false },
        v match { case _: FnValue => true; case _ => false },
        v match {
          case ExternalValue(_: String) | VInt(_) => true
          case _                                  => false
        }
      )
      assertEquals(shapes.count(identity), 1, v.show)
    }
  }

  test("an enum has a variant and fields however it was built") {
    forAll(Gen.choose(0, 1024), GenValue.genProd) { (i, p) =>
      val fields = p.fields.toList
      val built = List(
        Some(SumValue(i, p)),
        Some(Variant(i).tabulate(p.size)(p.get(_))),
        fields match {
          case Nil                        => Some(Variant(i)())
          case a :: Nil                   => Some(Variant(i)(a))
          case a :: b :: _ if p.size == 2 => Some(Variant(i)(a, b))
          case _                          => None
        }
      ).flatten

      built.foreach { s =>
        assertEquals(s.variant, i)
        assertEquals(s.size, p.size)
        assertEquals(s.value, p)
        assertEquals(fields.indices.toList.map(s.get(_)), fields)
      }
      assertEquals(ProductValue.tabulate(p.size)(p.get(_)), p)
    }
  }

  test("a function checks how many arguments a list has") {
    val two = NonEmptyList(VInt(1), VInt(2) :: Nil)
    val three = NonEmptyList(VInt(1), VInt(2) :: VInt(3) :: Nil)
    assertEquals(FnValue.fn2((_, b) => b)(two), VInt(2))
    assertEquals(FnValue.fn3((_, _, c) => c)(three), VInt(3))
    interceptMessage[RuntimeException]("expected 2 arguments, found: 3") {
      FnValue.fn2((a, _) => a)(three)
    }: Unit
    interceptMessage[RuntimeException]("expected 3 arguments, found: 2") {
      FnValue.fn3((a, _, _) => a)(two)
    }: Unit
    interceptMessage[RuntimeException]("expected 4 arguments, found: 3") {
      FfiCall.Fn4((a, _, _, _) => a).call(Type.IntType).applyAll(three)
    }: Unit
    interceptMessage[RuntimeException]("expected 5 arguments, found: 3") {
      FfiCall.Fn5((a, _, _, _, _) => a).call(Type.IntType).applyAll(three)
    }: Unit
  }

  test("VBool works") {
    List(true, false).foreach { b =>
      assertEquals(VBool.get(VBool(b)), b)
      assertEquals(VBool.unapply(VBool(b)), Some(b))
    }
    assertEquals(VBool.unapply(Variant(2)()), None)
    assertEquals(VBool.unapply(VOption.some(True)), None)
    assertEquals(VBool.unapply(UnitValue), None)
  }

  test("long lists don't use the stack") {
    val size = 100000
    def ints: Value = VList(List.tabulate(size)(VInt(_)))
    val list = ints
    assert(same(list, ints))
    assertEquals(Hash[Value].hash(list), Hash[Value].hash(ints))
    assert(list.show.nonEmpty)
    assertEquals(VList.unapply(list).map(_.length), Some(size))
    var sum = 0L
    VList.foreach(list)(v => sum = sum + VInt.get(v).toBigInteger.longValue)
    assertEquals(sum, size.toLong * (size - 1) / 2)
  }

  test("VOption works") {
    val propSome = forAll(genValue) { v =>
      VOption.some(v) match {
        case VOption(Some(v1)) => assertEquals(v1, v)
        case other => fail(s"expected Some(${v.show}) got ${other.show}")
      }
    }

    val propUnapply = forAll(genValue) { v =>
      VOption.unapply(v) match {
        case None       => ()
        case Some(None) =>
          assertEquals(v, VOption.none)
        case Some(Some(v1)) =>
          assertEquals(v, VOption.some(v1))
      }
    }

    assertEquals(VOption.unapply(VOption.none), Some(None))
    Prop.all(propSome, propUnapply)
  }

  test("VList works") {
    val propList = forAll(Gen.listOf(genValue)) { vs =>
      VList(vs) match {
        case VList(vs1) => assertEquals(vs1, vs)
        case other      =>
          fail(s"expected VList(${vs.map(_.show)}) got ${other.show}")
      }
    }

    val propUnapply = forAll(genValue) { v =>
      VList.unapply(v) match {
        case None      => ()
        case Some(Nil) =>
          assertEquals(v, VList.VNil)
        case Some(v1) =>
          assertEquals(v, VList(v1))
      }
    }

    assertEquals(VList.unapply(VList.VNil), Some(Nil))
    Prop.all(propList, propUnapply)
  }

  private val stringOrder: Ordering[String] =
    (left, right) => StringUtil.codePointCompare(left, right)

  val stringValue: Gen[List[(String, Value)]] =
    Gen.listOf(Gen.zip(Arbitrary.arbitrary[String], genValue))

  test("VDict round trips") {
    forAll(stringValue) { svs =>
      val dictv = VDict.fromStringKeys(svs)
      val svsDedup = svs.toMap.toList.sortBy(_._1)(using stringOrder)

      dictv match {
        case VDict(asMap) =>
          val asList = asMap.toList.map {
            case (ExternalValue(s: String), v) => (s, v)
            case (k, _)                        =>
              sys.error(s"expected a string key, found: ${k.show}")
          }
          assertEquals(asList, svsDedup)
        case other =>
          assert(false, s"${other.show} didn't match VDict")
      }
    }
  }

  test("Tuple.fromList/unapplySeq works") {
    forAll(Gen.listOf(genValue)) { vs =>
      Tuple.fromList(vs) match {
        case Tuple(items*) =>
          assertEquals(items.toList, vs)
        case notTuple =>
          assert(false, s"not tuple: ${notTuple.show}")
      }
    }
  }

  test("strOrdFn round trips correctly") {
    val ord = VDict.keyOrderingFromOrdFn(VDict.strOrdFn)

    // the above should compare keys of tuples
    forAll(stringValue) { svs =>
      val svsSorted = svs.sortBy(_._1)(using stringOrder)

      val sortByOrd =
        svs.sortBy { case (k, _) => ExternalValue(k): Value }(using ord)

      assertEquals(svsSorted, sortByOrd)
    }
  }

  property("BytesValue compares and hashes the viewed bytes, not the storage") {
    forAll { (prefix: List[Byte], view: List[Byte], other: List[Byte]) =>
      val shifted = PredefImpl.BytesValue(
        Bytes.copyFromArray((prefix ::: view).toArray),
        prefix.length,
        view.length
      )
      val exact =
        PredefImpl.BytesValue(Bytes.copyFromArray(view.toArray), 0, view.length)
      val different = PredefImpl.BytesValue(
        Bytes.copyFromArray(other.toArray),
        0,
        other.length
      )
      assert(shifted.equals(exact))
      assertEquals(shifted.hashCode, exact.hashCode)
      assertEquals(exact.hashCode, exact.data.contentHashCode)
      assertEquals(exact.equals(different), view == other)
      assert(!exact.equals(view))
    }
  }
}
