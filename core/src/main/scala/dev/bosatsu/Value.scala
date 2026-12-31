package dev.bosatsu

import cats.{Hash, Show}
import cats.data.NonEmptyList
import java.lang.{Double as JDouble, Long as JLong}
import java.math.BigInteger
import java.util.Arrays
import scala.annotation.tailrec
import scala.collection.immutable.SortedMap
import scala.reflect.{ClassTag, TypeTest}
import scala.util.NotGiven
import dev.bosatsu.BosatsuInt as BInt

/** A Bosatsu value, as the evaluator represents it. Nothing has a wrapper:
  *   - a struct or a tuple is an array of its fields
  *   - an enum is an array of its [[Value.Variant]], followed by the fields
  *   - a function is a [[Value.Fn]]
  *   - any other value is the object that the host uses for it, for example a
  *     String, a BosatsuInt, a boxed Double or a file handle
  *
  * Bosatsu's type checker has already checked how a program uses each value, so
  * asFn, asSum and asProduct are only casts. Use them where the Bosatsu type
  * says that a value has that shape. A pattern such as `case s: SumValue` tests
  * the shape instead.
  *
  * The type is opaque, so only this file knows the representation. There is no
  * CanEqual, so `==` does not compile: it would compare structs and enums by
  * reference. Use the Hash instance, which compares their fields.
  */
opaque type Value = AnyRef

object Value {
  import BInt.*
  type BosatsuInt = BInt.Tpe

  /** A struct or a tuple. */
  opaque type ProductValue <: Value = Array[AnyRef]

  /** A value of an enum. */
  opaque type SumValue <: Value = Array[AnyRef]

  opaque type FnValue <: Value = Fn

  extension (v: Value) {
    def asFn: FnValue = v.asInstanceOf[Fn]
    def asSum: SumValue = v.asInstanceOf[Array[AnyRef]]
    def asProduct: ProductValue = v.asInstanceOf[Array[AnyRef]]

    def applyAll(args: NonEmptyList[Value]): Value =
      v.asInstanceOf[Fn](args)

    def show: String = Show[Value].show(v)
  }

  /** The code of a function. Every call passes exactly the arguments that the
    * function takes. Most calls have one, two or three, so those don't need a
    * list.
    */
  abstract class Fn {
    def apply(args: NonEmptyList[Value]): Value
    def apply(a: Value): Value = apply(NonEmptyList(a, Nil))
    def apply(a: Value, b: Value): Value = apply(NonEmptyList(a, b :: Nil))
    def apply(a: Value, b: Value, c: Value): Value =
      apply(NonEmptyList(a, b :: c :: Nil))
  }

  object FnValue {
    def fromFn(fn: Fn): FnValue = fn

    def apply(fn: NonEmptyList[Value] => Value): FnValue =
      new Fn {
        def apply(args: NonEmptyList[Value]): Value = fn(args)
      }

    def fn1(fn: Value => Value): FnValue =
      new Fn {
        def apply(args: NonEmptyList[Value]): Value = fn(args.head)
        override def apply(a: Value): Value = fn(a)
      }

    def fn2(fn: (Value, Value) => Value): FnValue =
      new Fn {
        def apply(args: NonEmptyList[Value]): Value =
          args match {
            case NonEmptyList(a, b :: Nil) => fn(a, b)
            case _                         => wrongArity(2, args.length)
          }
        override def apply(a: Value, b: Value): Value = fn(a, b)
      }

    def fn3(fn: (Value, Value, Value) => Value): FnValue =
      new Fn {
        def apply(args: NonEmptyList[Value]): Value =
          args match {
            case NonEmptyList(a, b :: c :: Nil) => fn(a, b, c)
            case _                              => wrongArity(3, args.length)
          }
        override def apply(a: Value, b: Value, c: Value): Value = fn(a, b, c)
      }

    // The type checker rejects such calls, so this is a compiler bug.
    private[bosatsu] def wrongArity(expected: Int, found: Int): Nothing =
      sys.error(s"expected $expected arguments, found: $found")

    val identity: FnValue = fn1(a => a)

    extension (fn: FnValue) {
      def apply(args: NonEmptyList[Value]): Value = call(fn)(args)
      def apply(a: Value): Value = call(fn)(a)
      def apply(a: Value, b: Value): Value = call(fn)(a, b)
      def apply(a: Value, b: Value, c: Value): Value = call(fn)(a, b, c)
    }

    // Name the class, so that apply is its method and not the extension.
    private inline def call(fn: FnValue): Fn = fn
  }

  object ProductValue {
    def apply(a: Value, b: Value): ProductValue = {
      val result = new Array[AnyRef](2)
      result(0) = a
      result(1) = b
      result
    }

    def single(v: Value): ProductValue = {
      val result = new Array[AnyRef](1)
      result(0) = v
      result
    }

    inline def tabulate(size: Int)(inline field: Int => Value): ProductValue = {
      val result = new Array[Value](size)
      var i = 0
      while (i < size) {
        result(i) = field(i)
        i += 1
      }
      fromArray(result)
    }

    // This doesn't copy. Only tabulate may use it, which keeps no reference to
    // the array.
    private def fromArray(fields: Array[Value]): ProductValue = fields

    def fromList(vs: List[Value]): ProductValue =
      if (vs.isEmpty) UnitValue else vs.toArray[AnyRef]

    def fromNonEmptyList(vs: NonEmptyList[Value]): ProductValue =
      vs.toList.toArray[AnyRef]

    /** Matches the fields of a struct. This doesn't copy them. */
    def unapplySeq(v: Value): Option[Seq[Value]] =
      if (isProduct(v)) Some(ProductValue.fields(v.asProduct)) else None

    extension (p: ProductValue) {
      def get(idx: Int): Value = p(idx)
      def size: Int = p.length

      /** All the fields, without a copy. */
      def fields: IArray[Value] = IArray.unsafeFromArray(p)
    }
  }

  val UnitValue: ProductValue = new Array[AnyRef](0)

  /** Which variant of an enum a value is, counted from 0. A Variant is not a
    * value, so an array that starts with one is always an enum.
    */
  final class Variant private[Value] (val index: Int) {
    // Variants without fields share one value.
    private val constant: SumValue = allocate(0)

    def apply(): SumValue = constant

    def apply(a: Value): SumValue = {
      val result = allocate(1)
      result(1) = a
      result
    }

    def apply(a: Value, b: Value): SumValue = {
      val result = allocate(2)
      result(1) = a
      result(2) = b
      result
    }

    inline def tabulate(size: Int)(inline field: Int => Value): SumValue = {
      val result = allocate(size)
      var i = 0
      while (i < size) {
        result(i + 1) = field(i)
        i += 1
      }
      fromArray(result)
    }

    private def allocate(size: Int): Array[Value] = {
      val result = new Array[AnyRef](size + 1)
      result(0) = (this: @unchecked)
      result
    }

    // This doesn't copy. Only tabulate may use it, which keeps no reference to
    // the array.
    private def fromArray(result: Array[Value]): SumValue = result

    def fromProduct(fields: ProductValue): SumValue =
      if (fields.length == 0) constant
      else {
        val result = allocate(fields.length)
        System.arraycopy(fields, 0, result, 1, fields.length)
        result
      }
  }

  object Variant {
    private val cached: Array[Variant] = Array.tabulate(256)(new Variant(_))

    def apply(index: Int): Variant =
      if ((0 <= index) && (index < cached.length)) cached(index)
      else new Variant(index)
  }

  object SumValue {
    def apply(variant: Int, value: ProductValue): SumValue =
      Variant(variant).fromProduct(value)

    extension (s: SumValue) {
      def variant: Int = s(0).asInstanceOf[Variant].index

      /** The field at idx, not counting the variant. */
      def get(idx: Int): Value = s(idx + 1)

      /** The number of fields. */
      def size: Int = s.length - 1

      /** A copy of the fields. */
      def value: ProductValue =
        if (s.length == 1) UnitValue
        else Arrays.copyOfRange(s, 1, s.length)
    }
  }

  private def isSum(v: Value): Boolean =
    v match {
      case a: Array[AnyRef] => a.length > 0 && a(0).isInstanceOf[Variant]
      case _                => false
    }

  private def isProduct(v: Value): Boolean =
    v.isInstanceOf[Array[AnyRef]] && !isSum(v)

  given TypeTest[Value, SumValue] with {
    def unapply(v: Value): Option[v.type & SumValue] =
      if (isSum(v)) Some(v.asInstanceOf[v.type & SumValue]) else None
  }

  given TypeTest[Value, ProductValue] with {
    def unapply(v: Value): Option[v.type & ProductValue] =
      if (isProduct(v)) Some(v.asInstanceOf[v.type & ProductValue]) else None
  }

  given TypeTest[Value, FnValue] with {
    def unapply(v: Value): Option[v.type & FnValue] =
      if (v.isInstanceOf[Fn]) Some(v.asInstanceOf[v.type & FnValue]) else None
  }

  // An Array[Value] is an array of objects, and new Array[Value](size) only
  // needs this to compile. A Value is an AnyRef in this file, so Array(...)
  // would use this too. Don't write that here: it copies the array, and in
  // Variant it would need this object, whose own fields need a Variant.
  given ClassTag[Value] = ClassTag.AnyRef

  /** Structs and enums are equal if all their fields are, and any other values
    * are equal if the host says so. A function is only equal to itself.
    */
  given Hash[Value] with {
    // The last field is in tail position, so that long lists are no problem.
    @tailrec
    final def eqv(left: Value, right: Value): Boolean =
      (left, right) match {
        case (l: Array[AnyRef], r: Array[AnyRef]) =>
          if (l.length != r.length) false
          else if ((l eq r) || (l.length == 0)) true
          else {
            val last = l.length - 1
            if ((0 until last).forall(i => sameField(l(i), r(i))))
              eqv(l(last), r(last))
            else false
          }
        case (l: Variant, r: Variant) => l.index == r.index
        case _                        => left.equals(right)
      }

    private def sameField(left: Value, right: Value): Boolean =
      eqv(left, right)

    def hash(v: Value): Int = {
      @tailrec
      def loop(v: AnyRef, acc: Int): Int =
        v match {
          case a: Array[AnyRef] =>
            if (a.length == 0) acc * 31 + 1
            else
              loop(
                a.last,
                a.iterator.take(a.length - 1).foldLeft(acc * 31 + a.length) {
                  (acc, field) => acc * 31 + hash(field)
                }
              )
          case variant: Variant => acc * 31 + variant.index
          case other            => acc * 31 + other.hashCode
        }

      loop(v, 0)
    }
  }

  // This is for error messages and for the trace function.
  given Show[Value] with {
    def show(v: Value): String = {
      val out = new StringBuilder

      // Left is text to add. Fields wait in the list, and not on the stack, so
      // that long lists are no problem.
      @tailrec
      def loop(todo: List[Either[String, AnyRef]]): Unit =
        todo match {
          case Nil                => ()
          case Left(text) :: rest =>
            out.append(text): Unit
            loop(rest)
          case Right(v) :: rest =>
            v match {
              case Sum(s) =>
                out
                  .append("SumValue(")
                  .append(SumValue.variant(s))
                  .append(", "): Unit
                loop(Right(SumValue.value(s)) :: Left(")") :: rest)
              case a: Array[AnyRef] =>
                val fields = a.toList.flatMap(f => Left(",") :: Right(f) :: Nil)
                loop(
                  Left("ProductValue(") :: fields.drop(1) ::: Left(")") :: rest
                )
              case _: Fn => loop(Left("FnValue") :: rest)
              case host  => loop(Left(s"ExternalValue($host)") :: rest)
            }
        }

      loop(Right(v) :: Nil)
      out.toString
    }
  }

  private object Sum {
    def unapply(v: AnyRef): Option[SumValue] =
      if (isSum(v)) Some(v.asSum) else None
  }

  /** A value of a type that Bosatsu has no constructors for. */
  object ExternalValue {
    // A struct is an array, so an array of the host needs a class around it.
    def apply[A <: AnyRef](host: A)(using NotGiven[A <:< Array[?]]): Value =
      host

    /** This matches any value: use it with a pattern for the type of the host.
      */
    def unapply(v: Value): Host = new Host(v)

    final class Host(val get: Any) extends AnyVal {
      def isEmpty: false = false
    }
  }

  val False: SumValue = Variant(0)()
  val True: SumValue = Variant(1)()

  object VBool {
    def apply(b: Boolean): Value = if (b) True else False

    def unapply(v: Value): Option[Boolean] =
      v match {
        case Sum(s) if SumValue.size(s) == 0 =>
          SumValue.variant(s) match {
            case 0 => Some(false)
            case 1 => Some(true)
            case _ => None
          }
        case _ => None
      }

    /** The Boolean, for a value that has type Bool. */
    def get(v: Value): Boolean = SumValue.variant(v.asSum) == 1
  }

  object Tuple {
    def unapplySeq(v: Value): Option[Seq[Value]] =
      ProductValue.unapplySeq(v)

    def fromList(vs: List[Value]): ProductValue =
      ProductValue.fromList(vs)

    def apply(vs: Value*): ProductValue =
      ProductValue.fromList(vs.toList)
  }

  object Comparison {
    def fromInt(i: Int): Value =
      if (i < 0) LT else if (i > 0) GT else EQ

    val LT: Value = Variant(0)()
    val EQ: Value = Variant(1)()
    val GT: Value = Variant(2)()

    /** Negative, zero or positive, for a value that has type Comparison. */
    def toInt(v: Value): Int = SumValue.variant(v.asSum) - 1
  }

  def fromLit(l: Lit): Value =
    l match {
      case Lit.Str(s)     => Str(s)
      case Lit.Integer(i) => VInt(i)
      case Lit.Int64(i)   => VInt64(i)
      case c @ Lit.Chr(_) => Str(c.asStr)
      case f: Lit.Float64 => VFloat(f.toDouble)
    }

  object VInt {
    def apply(v: Int): Value = BInt.fromInt(v)
    def apply(v: BigInt): Value = apply(v.bigInteger)
    def apply(v: BigInteger): Value = BInt.fromBigInteger(v)
    def apply(v: BosatsuInt): Value = v

    def unapply(v: Value): Option[BigInteger] =
      v match {
        case BInt(v) => Some(v.toBigInteger)
        case _       => None
      }

    /** The integer, for a value that has type Int or Nat. */
    def get(v: Value): BosatsuInt = BInt.cast(v)

    val One: Value = apply(1)
    val Zero: Value = apply(0)

    def isZero(v: Value): Boolean = get(v).isZero
    def decrement(v: Value): Value = get(v).decrement
    def increment(v: Value): Value = get(v).increment
  }

  object VInt64 {
    def apply(v: Long): Value = JLong.valueOf(v)

    /** The number, for a value that has type Int64. */
    def get(v: Value): Long = v.asInstanceOf[JLong].longValue
  }

  object Str {
    def apply(str: String): Value = str

    def unapply(v: Value): Option[String] =
      v match {
        case str: String => Some(str)
        case _           => None
      }

    /** The string, for a value that has type String or Char. */
    def get(v: Value): String = v.asInstanceOf[String]
  }

  object VFloat {
    def apply(v: Double): Value = JDouble.valueOf(v)

    def unapply(v: Value): Option[Double] =
      v match {
        case v: JDouble => Some(v.doubleValue)
        case _          => None
      }

    /** The number, for a value that has type Float64. */
    def get(v: Value): Double = v.asInstanceOf[JDouble].doubleValue
  }

  object VOption {
    private val someVariant = Variant(1)
    val none: Value = Variant(0)()
    def some(v: Value): Value = someVariant(v)

    private val someNone = Some(None)

    def unapply(v: Value): Option[Option[Value]] =
      v match {
        case Sum(s) =>
          (SumValue.variant(s), SumValue.size(s)) match {
            case (0, 0) => someNone
            case (1, 1) => Some(Some(SumValue.get(s)(0)))
            case _      => None
          }
        case _ => None
      }
  }

  object VList {
    private val consVariant = Variant(1)
    val VNil: Value = Variant(0)()

    object Cons {
      def apply(head: Value, tail: Value): Value = consVariant(head, tail)

      def unapply(v: Value): Option[(Value, Value)] =
        v match {
          case Sum(s) if SumValue.variant(s) == 1 && SumValue.size(s) == 2 =>
            Some((SumValue.get(s)(0), SumValue.get(s)(1)))
          case _ => None
        }
    }

    def apply(items: List[Value]): Value =
      items.reverseIterator.foldLeft(VNil)((tail, head) => Cons(head, tail))

    /** Calls fn with each item in order, for a value that has type List. */
    @tailrec
    def foreach(list: Value)(fn: Value => Unit): Unit = {
      val s = list.asSum
      if (SumValue.size(s) > 0) {
        fn(SumValue.get(s)(0))
        foreach(SumValue.get(s)(1))(fn)
      }
    }

    def unapply(v: Value): Option[List[Value]] = {
      val items = List.newBuilder[Value]

      @tailrec
      def loop(rest: Value): Option[List[Value]] =
        rest match {
          case Cons(head, tail) =>
            items += head
            loop(tail)
          case Sum(s) if SumValue.variant(s) == 0 && SumValue.size(s) == 0 =>
            Some(items.result())
          case _ => None
        }

      loop(v)
    }
  }

  object VDict {
    def keyOrderingFromOrdFn(fn: FnValue): Ordering[Value] =
      new Ordering[Value] {
        def compare(v1: Value, v2: Value): Int =
          // these Values are keys, but we need to convert them
          // back to tuples where the values are ignored for scala
          Comparison.toInt(
            fn.asFn(ProductValue(v1, UnitValue), ProductValue(v2, UnitValue))
          )
      }

    // enum Tree: Empty, Branch(size: Int, height: Int, key: a, left: Tree[a], right: Tree[a])
    // struct Dict[k, v](ord: Order[(k, v)], tree: Tree[(k, v)])
    def unapply(v: Value): Option[SortedMap[Value, Value]] =
      v match {
        case ProductValue(ordFn: Fn, tree) =>
          given Ordering[Value] = keyOrderingFromOrdFn(ordFn)

          def treeToList(
              t: Value,
              acc: SortedMap[Value, Value]
          ): SortedMap[Value, Value] =
            SumValue.value(t.asSum) match {
              case ProductValue()                                      => acc
              case ProductValue(_, _, ProductValue(k, v), left, right) =>
                val acc1 = acc.updated(k, v)
                val acc2 = treeToList(left, acc1)
                treeToList(right, acc2)
              case other =>
                // $COVERAGE-OFF$
                sys.error(s"ill-shaped: ${Show[Value].show(other)}")
              // $COVERAGE-ON$
            }

          Some(treeToList(tree, SortedMap.empty[Value, Value]))
        // $COVERAGE-OFF$
        // we generally don't test ill-typed conversion
        case _ => None
        // $COVERAGE-ON$
      }

    private val stringKeyOrdering: Ordering[String] =
      (left, right) => StringUtil.codePointCompare(left, right)

    val strOrdFn: FnValue =
      FnValue.fn2 { (left, right) =>
        Comparison.fromInt(
          stringKeyOrdering.compare(
            Str.get(ProductValue.get(left.asProduct)(0)),
            Str.get(ProductValue.get(right.asProduct)(0))
          )
        )
      }

    def fromStringKeys(kvs: List[(String, Value)]): Value = {
      val allItems: Array[(String, Value)] = kvs.toMap.toArray
      // The tree must use the same ordering that strOrdFn uses for lookup.
      Arrays.sort(allItems, stringKeyOrdering.on(_._1))

      val empty = (0, 0, Variant(0)())

      // the size, the height and the tree
      def makeTree(start: Int, end: Int): (Int, Int, SumValue) =
        if (start >= end) empty
        else {
          val mid = start + ((end - start) / 2)
          val (k, v) = allItems(mid)
          val (lz, lh, left) = makeTree(start, mid)
          val (rz, rh, right) = makeTree(mid + 1, end)
          val z = lz + rz + 1
          val h = lh.max(rh) + 1
          (
            z,
            h,
            SumValue(
              1,
              Tuple(VInt(z), VInt(h), ProductValue(Str(k), v), left, right)
            )
          )
        }

      val (_, _, tree) = makeTree(0, allItems.length)
      ProductValue(strOrdFn, tree)
    }
  }
}
