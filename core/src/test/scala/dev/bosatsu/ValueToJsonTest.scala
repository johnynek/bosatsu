package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.EqCompare.given
import dev.bosatsu.JsonEncodingError.IllTypedJson
import dev.bosatsu.rankn.Type
import java.math.BigInteger
import scala.concurrent.{Await, Promise}
import scala.concurrent.duration._
import scala.util.Try

class ValueToJsonTest extends munit.FunSuite {
  private val conv = ValueToJson(_ => None)
  private val arrayType: Type = Type.TyApply(
    Type.const(
      PackageName.parts("Bosatsu", "Array"),
      TypeName("Array")
    ),
    Type.IntType
  )
  private val bytesType: Type =
    Type.const(PackageName.parts("Bosatsu", "Bytes"), TypeName("Bytes"))

  test("char toJson reports ill-typed runtime values") {
    val toJson = conv.toJson(Type.CharType) match {
      case Right(fn) => fn
      case Left(err) => fail(s"expected Char json conversion support: $err")
    }

    toJson(Value.Str("ab")) match {
      case Left(_)     => ()
      case Right(json) =>
        fail(s"expected ill-typed Char conversion failure, got: ${json.render}")
    }
  }

  test("array toJson reports ill-typed runtime values") {
    val toJson = conv.toJson(arrayType) match {
      case Right(fn) => fn
      case Left(err) => fail(s"expected Array json conversion support: $err")
    }

    toJson(Value.UnitValue) match {
      case Left(_)     => ()
      case Right(json) =>
        fail(
          s"expected ill-typed Array conversion failure, got: ${json.render}"
        )
    }
  }

  test("array toValue reports ill-typed json values") {
    val toValue = conv.toValue(arrayType) match {
      case Right(fn) => fn
      case Left(err) => fail(s"expected Array json parsing support: $err")
    }

    toValue(Json.JString("not-an-array")) match {
      case Left(_)      => ()
      case Right(value) =>
        fail(s"expected ill-typed Array parsing failure, got: $value")
    }
  }

  test("bytes toJson renders as json integer array") {
    val toJson = conv.toJson(bytesType) match {
      case Right(fn) => fn
      case Left(err) => fail(s"expected Bytes json conversion support: $err")
    }
    val bytes = Value.ExternalValue(
      PredefImpl.BytesValue(
        Bytes.copyFromArray(Array[Byte](0.toByte, 1.toByte, 255.toByte)),
        0,
        3
      )
    )
    toJson(bytes) match {
      case Right(Json.JArray(values)) =>
        assertEquals(
          values.toList,
          List(
            Json.JNumberStr("0"),
            Json.JNumberStr("1"),
            Json.JNumberStr("255")
          )
        )
      case Right(other) =>
        fail(s"expected bytes json array, got: $other")
      case Left(err) =>
        fail(s"unexpected bytes toJson failure: $err")
    }
  }

  test("bytes toValue rejects ints outside [0,255]") {
    val toValue = conv.toValue(bytesType) match {
      case Right(fn) => fn
      case Left(err) => fail(s"expected Bytes json parsing support: $err")
    }

    val tooLarge = toValue(Json.JArray(Vector(Json.JNumberStr("256"))))
    assert(tooLarge.isLeft, tooLarge.toString)

    val negative = toValue(Json.JArray(Vector(Json.JNumberStr("-1"))))
    assert(negative.isLeft, negative.toString)
  }

  private def local(name: String): Type.TyConst =
    Type.TyConst(Type.Const.Defined(TestUtils.testPackage, TypeName(name)))

  // type checks `src` as the test package, against Predef
  private def convOf(src: String): ValueToJson =
    TestUtils.checkPackageMap(src) { pm =>
      ValueToJson { c =>
        val d = c.toDefined
        pm.toMap
          .get(d.packageName)
          .flatMap(_.types.getType(d.packageName, d.name))
      }
    }

  test("Nat-family toValue accepts only non-negative integers") {
    val nat = local("MyNat")
    val toValue = convOf("""#
enum MyNat: Z, S(prev: MyNat)
""").toValue(nat) match {
      case Right(fn) => fn
      case Left(err) => fail(s"expected MyNat json parsing support: $err")
    }

    val large = "18446744073709551616"
    List("0" -> "0", "-0" -> "0", large -> large).foreach {
      case (number, expected) =>
        toValue(Json.JNumberStr(number)) match {
          case Right(value) =>
            // The program computes the same representation.
            assertEquals(value, Value.VInt(new BigInteger(expected)))
          case Left(err) =>
            fail(s"expected MyNat value $expected, got: $err")
        }
    }

    List("-1", "1.5").foreach { number =>
      val input = Json.JNumberStr(number)
      assertEquals(toValue(input), Left(IllTypedJson(Nil, nat, input)))
    }
  }

  // The support check used to loop forever on some of these types, so run
  // it on its own thread: a regression then fails instead of hanging the
  // suite. Scala.js has no threads, so there the check runs directly. The
  // choice is made at compile time: the thread code must not reach the
  // Scala.js linker.
  private inline def within[A](limit: FiniteDuration)(inline body: => A): A =
    inline if (Platform.isJvm) {
      val result = Promise[A]()
      val run: Runnable = () => { result.complete(Try(body)); () }
      val thread = new Thread(run, "json-support")
      thread.setDaemon(true)
      thread.start()
      Await.result(result.future, limit)
    } else body

  private val fnReason = "function types are not serializable to Json"

  private val nonRegularSrc = """#
struct Wrap[x](w: x)
enum Nest[a]: N(x: Nest[(a, a)])
enum Nest2[a]: Done(a: a), More(x: Nest2[(a, a)])
struct Holder(n: Nest2[Int], f: Int -> Int, m: Nest2[String])
enum Branch[x]: BLeft(l: Branch[Wrap[x]]), BRight(r: Branch[(x, x)])
struct Ap[f: +(+* -> *), a](x: f[a])
enum ViaAp[a]: ViaZ, ViaS(x: Ap[ViaAp, Wrap[a]])
enum Grow[a]: Zero, Succ(g: Grow[List[a]])
"""

  test("non-regular types are reported as unsupported") {
    val conv = convOf(nonRegularSrc)

    List("Nest", "Nest2", "Branch", "ViaAp", "Grow").foreach { name =>
      val tpe = Type.apply1(local(name), Type.IntType)
      within(30.seconds)(conv.unsupportedIssues(tpe)) match {
        case (path, reason) :: Nil =>
          // reported where the growth starts, which is a small type
          assertEquals(path, NonEmptyList.one(tpe: Type), name)
          assert(reason.contains("non-regular"), reason)
        case other =>
          fail(s"expected one issue for $name, got: $other")
      }
      assert(within(30.seconds)(conv.supported(tpe)).isLeft, name)
      assert(within(30.seconds)(conv.toJson(tpe)).isLeft, name)
      assert(within(30.seconds)(conv.toValue(tpe)).isLeft, name)
    }
  }

  test("a non-regular type is reported once, with the other issues") {
    val conv = convOf(nonRegularSrc)
    val holder: Type = local("Holder")
    val nest2Int: Type = Type.apply1(local("Nest2"), Type.IntType)
    val fn: Type = Type.Fun(Type.IntType, Type.IntType)

    within(30.seconds)(conv.unsupportedIssues(holder)) match {
      case (path1, reason1) :: (path2, reason2) :: Nil =>
        assertEquals(path1, NonEmptyList.of(holder, nest2Int))
        assert(reason1.contains("non-regular"), reason1)
        assertEquals(path2, NonEmptyList.of(holder, fn))
        assertEquals(reason2, fnReason)
      case other =>
        fail(s"expected two issues, got: $other")
    }
  }

  private val regularSrc = """#
struct Box[a](v: a)
enum MyList[a]: MyEmpty, MyCons(head: a, tail: MyList[a])
enum Tree: Leaf, Node(children: Box[List[Tree]])
struct Fn(f: Int -> Int)
struct Outer(xs: List[Fn], again: Fn)
struct Swap[a, b](next: Option[Swap[b, a]], fst: a)
"""

  test("regular recursive types stay supported") {
    val conv = convOf(regularSrc)
    val box = local("Box")
    val myList = local("MyList")
    val tree: Type = local("Tree")

    // Box[Tree] reaches the larger Box[List[Tree]], and then nothing new
    val boxTree = Type.apply1(box, tree)
    // the same constructor nested 100 deep: each step is a smaller type
    val deepBox =
      (1 to 100).foldLeft(Type.IntType: Type)((t, _) => Type.apply1(box, t))
    val swap = Type.applyAll(local("Swap"), List(Type.IntType, Type.StrType))

    List(
      tree,
      boxTree,
      Type.apply1(myList, Type.apply1(myList, Type.IntType)),
      Type.apply1(myList, tree),
      deepBox,
      swap
    ).foreach { tpe =>
      assertEquals(within(30.seconds)(conv.unsupportedIssues(tpe)), Nil)
      assert(conv.toJson(tpe).isRight)
      assert(conv.toValue(tpe).isRight)
    }
  }

  test("unsupported regular types keep their path and reason") {
    val conv = convOf(regularSrc)
    val outer: Type = local("Outer")
    val fnStruct: Type = local("Fn")
    val fn: Type = Type.Fun(Type.IntType, Type.IntType)

    assertEquals(
      within(30.seconds)(conv.unsupportedIssues(outer)),
      List(
        (
          NonEmptyList
            .of(outer, Type.apply1(Type.ListType, fnStruct), fnStruct, fn),
          fnReason
        )
      )
    )
    assertEquals(
      within(30.seconds)(conv.unsupportedIssues(Type.apply1(local("Box"), fn))),
      List((NonEmptyList.of(Type.apply1(local("Box"), fn), fn), fnReason))
    )
  }

  test("a type shared by many fields is checked once") {
    // D60 holds two D59s, each of which holds two D58s, ...: 2^60 paths
    val src = (1 to 60)
      .map(i => s"struct D$i(a: D${i - 1}, b: D${i - 1})")
      .mkString("#\nstruct D0(x: Int)\n", "\n", "\n")
    val conv = convOf(src)
    assertEquals(within(30.seconds)(conv.unsupportedIssues(local("D60"))), Nil)

    val bad = (1 to 60)
      .map(i => s"struct D$i(a: D${i - 1}, b: D${i - 1})")
      .mkString("#\nstruct D0(x: Int -> Int)\n", "\n", "\n")
    val issues = within(30.seconds)(convOf(bad).unsupportedIssues(local("D60")))
    assertEquals(issues.map(_._2), List(fnReason))
    assertEquals(issues.map(_._1.length), List(62))
  }
}
