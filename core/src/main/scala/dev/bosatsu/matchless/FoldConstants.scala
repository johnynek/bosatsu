package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.{
  Int64Intrinsics,
  Lit,
  PackageName,
  PredefImpl,
  PredefName,
  PredefNames
}
import dev.bosatsu.Int64Intrinsics.{Intrinsic, LiteralConversion}
import java.math.BigInteger

/** Inline the operand lookups at their point of use. This dispatches on
  * the primitive before resolving any bindings, without capturing a thunk
  * for each argument of every global call.
  */
private[matchless] object FoldConstants {
  private val MinValue = Name.fromBindable(Intrinsic.MinValue.name)
  private val MaxValue = Name.fromBindable(Intrinsic.MaxValue.name)
  private val Int64ToInt = Name.fromBindable(Intrinsic.Int64ToInt.name)
  private val Float64BitsToInt64 = Name.fromBindable(Intrinsic.Float64BitsToInt64.name)
  private val Int64BitsToFloat64 = Name.fromBindable(Intrinsic.Int64BitsToFloat64.name)
  private val conversions = Intrinsic.values.iterator.flatMap { i =>
    Int64Intrinsics.literalConversion(Int64Intrinsics.packageName, i.name)
      .map(Name.fromBindable(i.name) -> _)
  }.toMap
  private val charToInt = Name.fromBindable(PredefName.value("char_to_Int"))
  private val shiftLeft = Name.fromBindable(PredefName.value("shift_left_Int"))
  private val mod = Name.fromBindable(PredefName.value("mod_Int"))
  private val divMod = Name.fromBindable(PredefName.value("divmod"))

  // Bound both compiler work and the size of constants propagated to
  // callers. Repeated squaring can grow exponentially even without shifts.
  private val MaxIntBits = 4096
  // Check the magnitude before shifting. Negative counts reverse direction.
  private val MaxShiftBits = 10 // |count| <= 1023

  // The NaN that `.NaN` writes, which is also Python's float("nan").
  private val SourceNaNBits = 0x7ff8000000000000L

  /** Whether a Float64 literal with these bits has exactly these bits in
    * every backend, so that converting between the literal and its bits
    * here gives what the runtime would.
    *
    * That holds for every number, both zeros, both infinities and the NaN
    * that `.NaN` writes. Any other NaN has no source literal, and the
    * Python backend writes every NaN literal as `float("nan")`. A
    * conversion to or from such a NaN is left to the runtime, which the
    * library allows to answer with a different NaN than the bits describe.
    */
  private def literalKeepsBits(bits: Long): Boolean =
    // A NaN has an exponent of all ones and a fraction that is not zero.
    ((bits & Long.MaxValue) <= 0x7ff0000000000000L) || (bits == SourceNaNBits)

  def global[A](g: Global[A]): StaticAtom[A] =
    g match {
      case Global(_, Int64Intrinsics.packageName, MinValue) =>
        Literal(Lit.Int64(Long.MinValue))
      case Global(_, Int64Intrinsics.packageName, MaxValue) =>
        Literal(Lit.Int64(Long.MaxValue))
      case _ => g
    }

  inline def unary[A](
      pack: PackageName,
      name: Name,
      inline arg: Expr[A],
      phase: CleanupPhase
  ): Option[Expr[Nothing]] =
    if (
      phase == CleanupPhase.AfterGlobalInlining &&
      pack == PackageName.PredefName && name == charToInt
    )
      arg match {
        case Literal(c: Lit.Chr) => Some(Literal(Lit.fromInt(c.toCodePoint)))
        case _                   => None
      }
    else if (
      phase == CleanupPhase.AfterGlobalInlining &&
      pack == Int64Intrinsics.packageName && name == Int64ToInt
    )
      arg match {
        case Literal(Lit.Int64(value)) => Some(Literal(Lit(value)))
        case _                         => None
      }
    // The conversions below also fold in lowering and in ordinary local
    // cleanup. A conversion of a source literal is then a literal where it
    // is written: as an operand of a comparison it is compared directly,
    // and is not first bound to a local.
    else if (
      pack == Int64Intrinsics.packageName &&
      name == Float64BitsToInt64
    )
      arg match {
        case Literal(f: Lit.Float64) if literalKeepsBits(f.toRawLongBits) =>
          Some(Literal(Lit.Int64(f.toRawLongBits)))
        case _ => None
      }
    else if (
      pack == Int64Intrinsics.packageName &&
      name == Int64BitsToFloat64
    )
      arg match {
        case Literal(Lit.Int64(bits)) if literalKeepsBits(bits) =>
          Some(Literal(Lit.Float64.fromRawLongBits(bits)))
        case _ => None
      }
    else if (pack != Int64Intrinsics.packageName) None
    else
      conversions.get(name) match {
        case Some(convert) =>
          arg match {
            case Literal(Lit.Integer(value)) =>
              Some(convert(value) match {
                case LiteralConversion.Value(bits) => Literal(Lit.Int64(bits))
                case LiteralConversion.SomeValue(bits) =>
                  OptionExpr.some(Literal(Lit.Int64(bits)))
                case LiteralConversion.NoValue => OptionExpr.None
              })
            case _ => None
          }
        case None => None
      }

  private def bounded(value: BigInteger): Option[Expr[Nothing]] =
    Option.when(value.bitLength <= MaxIntBits)(Literal(Lit(value)))

  private type IntOp = (BigInteger, BigInteger) => Option[Expr[Nothing]]

  private val intOps = Map[Name, IntOp](
    Name.fromBindable(PredefNames.add) -> ((a, b) => bounded(a.add(b))),
    Name.fromBindable(PredefNames.sub) -> ((a, b) => bounded(a.subtract(b))),
    Name.fromBindable(PredefNames.mul) -> ((a, b) => bounded(a.multiply(b))),
    Name.fromBindable(PredefNames.div) -> ((a, b) => bounded(PredefImpl.divBigInteger(a, b))),
    mod -> ((a, b) => bounded(PredefImpl.modBigInteger(a, b))),
    divMod -> { (a, b) =>
      val (q, r) = PredefImpl.divModBigInteger(a, b)
      Option.when(q.bitLength <= MaxIntBits && r.bitLength <= MaxIntBits) {
        App(MakeStruct(2), NonEmptyList.of(Literal(Lit(q)), Literal(Lit(r))))
      }
    },
    shiftLeft -> { (a, b) =>
      if (b.abs.bitLength > MaxShiftBits) None
      else bounded(PredefImpl.shiftLeft(a, b))
    },
    Name.fromBindable(PredefNames.shift_right_Int) -> { (a, b) =>
      if (b.abs.bitLength > MaxShiftBits) None
      else bounded(PredefImpl.shiftRight(a, b))
    }
  )

  // Long arithmetic wraps. The shared helpers implement floor division,
  // division by zero and shifts outside the machine range (including -2^63).
  private val int64Ops = Map[Name, (Long, Long) => Long](
    Name.fromBindable(Intrinsic.Add.name) -> (_ + _),
    Name.fromBindable(Intrinsic.Sub.name) -> (_ - _),
    Name.fromBindable(Intrinsic.Mul.name) -> (_ * _),
    Name.fromBindable(Intrinsic.Div.name) -> PredefImpl.floorDivInt64,
    Name.fromBindable(Intrinsic.Mod.name) -> PredefImpl.floorModInt64,
    Name.fromBindable(Intrinsic.And.name) -> (_ & _),
    Name.fromBindable(Intrinsic.ShiftLeft.name) -> PredefImpl.shiftLeftInt64,
    Name.fromBindable(Intrinsic.ShiftRight.name) -> PredefImpl.shiftRightInt64,
    Name.fromBindable(Intrinsic.ShiftRightUnsigned.name) -> PredefImpl.shiftRightUnsignedInt64
  )

  inline def binary[A](
      pack: PackageName,
      name: Name,
      inline left: Expr[A],
      inline right: Expr[A]
  ): Option[Expr[Nothing]] =
    if (pack == PackageName.PredefName)
      intOps.get(name) match {
        case Some(op) =>
          (left, right) match {
            case (Literal(Lit.Integer(a)), Literal(Lit.Integer(b)))
                if a.bitLength <= MaxIntBits && b.bitLength <= MaxIntBits =>
              op(a, b)
            case _ => None
          }
        case None => None
      }
    else if (pack == Int64Intrinsics.packageName)
      int64Ops.get(name) match {
        case Some(op) =>
          (left, right) match {
            case (Literal(Lit.Int64(a)), Literal(Lit.Int64(b))) =>
              Some(Literal(Lit.Int64(op(a, b))))
            case _ => None
          }
        case None => None
      }
    else None
}
